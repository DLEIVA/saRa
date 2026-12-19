# F3-B.1. The covariance context is independent of classical residual energy.
.saraRobustReconcileResources <- function(ctx) {

    invalid <- function(reason) {
        list(status="invalid",reason=reason)
    }

    res <- ctx$resources
    comp <- res$components

    valid_count <- function(x) {
        is.numeric(x) &&
            length(x)==1L &&
            is.finite(x) &&
            x>=0 &&
            x==floor(x)
    }

    if (!is.numeric(comp) ||
        is.null(names(comp)) ||
        anyDuplicated(names(comp)) ||
        !all(is.finite(comp)) ||
        any(comp<0) ||
        !"complement_recovery" %in% names(comp))
        return(invalid("invalid_components"))

    if (!valid_count(res$byte_budget) ||
        !valid_count(res$estimated_bytes) ||
        !valid_count(res$recovery_limit))
        return(invalid("invalid_resource_metadata"))

    if (sum(comp)!=res$estimated_bytes ||
        res$estimated_bytes>res$byte_budget)
        return(invalid("inconsistent_reservation"))

    limit <- res$recovery_limit

    attempts <- if (is.null(ctx$leverage)) {
        0
    } else {
        ctx$leverage$recovery_attempts
    }

    if (!valid_count(attempts) ||
        attempts>limit)
        return(invalid("invalid_attempt_count"))

    reserved <- unname(
        comp["complement_recovery"]
    )

    if (limit==0 && reserved!=0)
        return(invalid("inconsistent_zero_limit"))

    unit <- if (limit>0) {
        reserved/limit
    } else {
        0
    }

    if (!valid_count(unit))
        return(invalid("invalid_unit_cost"))

    if (limit>0 && unit==0)
        return(invalid("invalid_zero_unit_cost"))

    # Independent reconstruction of the
    # productive per-attempt work allowance.

    if (limit>0) {

        if (!valid_count(ctx$n) ||
            !valid_count(ctx$rank) ||
            ctx$rank<=0 ||
            ctx$rank>=ctx$n ||
            !ctx$method %in% c("HC2","HC3","HC4"))
            return(invalid("invalid_recovery_domain"))

        expected_unit <-
            8*as.double(ctx$n)*
            (as.double(ctx$rank)+8)

        if (unit!=expected_unit)
            return(invalid("inconsistent_unit_cost"))
    }

    actual <- attempts*unit

    fixed <- sum(
        comp[names(comp)!="complement_recovery"]
    )

    effective <- fixed+actual
    released <- reserved-actual

    if (effective+released!=res$estimated_bytes ||
        effective>res$byte_budget ||
        released<0)
        return(invalid("invalid_reconciliation"))

    # Keep the original reservation as evidence.
    # This is a separate, post-execution view.

    effective_components <- comp

    effective_components[
        "complement_recovery"
    ] <- actual

    list(
        status="ok",
        reason="ok",
        fixed=fixed,
        unit=unit,
        reserved_attempts=limit,
        actual_attempts=attempts,
        reserved_work=reserved,
        actual_work=actual,
        released_work=released,
        estimated_bytes=effective,
        original_estimated_bytes=
            res$estimated_bytes,
        components=effective_components,
        byte_budget=res$byte_budget
    )
}


.saraRegressionRobustCovariance <- function(fit, method = "HC3", reduced = "none",
                                            byte_budget = 128 * 1024^2) {
  invalid <- function(code) .saraRegressionInvalid(code, "robust_covariance")
  choice <- function(x, choices) .saraRegressionSpecScalar(x, "s") && x %in% choices
  if (!choice(method, paste0("HC", 0:4)))
    return(invalid("invalid_robust_method"))
  if (!choice(reduced, c("none", "normalized", "original_units")))
    return(invalid("invalid_covariance_coordinates"))
  budget <- tryCatch(.saraRegressionBuilderCount(byte_budget, "resources.byte_budget"),
                     error = function(e) 0)
  if (budget < 1)
    return(invalid("invalid_resource_budget"))
  if (missing(fit) || !is.list(fit) || !.saraOlsSize(fit[["n"]]) ||
      !.saraOlsSize(fit[["p"]]) || !choice(fit[["status"]],
      c("ok", "empty_sample", "numerical_failure")) ||
      !.saraRegressionSpecScalar(fit[["code"]], "s"))
    return(invalid("invalid_fit"))
  if (fit$status != "ok")
    return(list(status = "no_fit", code = fit$code, method = method))

  n <- fit$n
  p <- fit$p
  r <- fit[["rank"]]
  if (!.saraOlsSize(r) || r > min(n, p))
    return(invalid("invalid_fit"))
  resources <- .saraRobustResources(fit, budget, reduced != "none", method)
  if (resources$status != "planned")
    return(list(status = "resource_limit", code = resources$code, method = method,
                resources = resources))
  valid <- tryCatch(.saraOlsIsFit(fit, comparison = TRUE) &&
    .saraCovarianceMetadataValid(fit) && .saraRobustResidualMetadata(fit),
    error = function(e) FALSE)
  if (!valid)
    return(invalid("invalid_fit"))

  loss <- fit$diagnostics
  geometry <- if (!.saraOlsR02ArithmeticSupported()) {
    list(reason = "unsupported_arithmetic")
  } else if (any(loss$normalization_loss) || fit$resolution$normalization_geometry_loss ||
             length(fit$resolution$normalization_query_loss)) {
    list(reason = "normalization_geometry_loss")
  } else if (r == n) {
    list(reason = NULL, method = "saturated")
  } else {
    .saraCovarianceGeometry(fit)
  }
  ctx <- list(status = "ok", code = "ok", method = method, fit = fit, resources = resources,
              n = n, rank = r, df_residual = fit$df_residual, retained = fit$retained,
              scales = fit$scales, column_names = fit$column_names,
              reference_alias = fit$reference_alias, identifiable = fit$identifiable,
              original_id = fit$original_id, geometry = geometry,
              invertibility = "not_assessed")
  if (is.null(geometry$reason)) {
    ctx <- .saraRobustPrepare(ctx)
    if (!identical(ctx$status, "ok"))
      return(ctx)
  } else {
    ctx$availability <- .saraCovarianceMissing(geometry$reason, "precision_insufficient")
  }
  # Complement recovery has completed. Charge only
  # the work actually performed, preserving the original
  # reservation and recovery limit for auditability.
  #
  # Invalid accounting must never release resources.
  if (isTRUE(ctx$availability$available)) {
    accounting <- .saraRobustReconcileResources(ctx)
    ctx$resources$complement_accounting <- accounting
    if (identical(accounting$status, "ok")) {
      ctx$resources$initial_reservation <- list(
        estimated_bytes = ctx$resources$estimated_bytes,
        components = ctx$resources$components,
        recovery_limit = ctx$resources$recovery_limit
      )
      ctx$resources$estimated_bytes <- accounting$estimated_bytes
      ctx$resources$components <- accounting$components
    }
  }

  # Reserve a separate bounded allowance
  # for the optional reduced covariance matrix.
  # Functional queries retain their own per-call budget.
  ctx$resources$posterior <- .saraRobustPosteriorReservation(
    ctx, matrix_requested = FALSE
  )
  if (reduced != "none") {
    matrix_ctx <- ctx
    matrix_ctx$resources$posterior <- .saraRobustPosteriorReservation(
      ctx, matrix_requested = TRUE,
      coordinates = reduced
    )
    ctx$resources$posterior_matrix <-
      matrix_ctx$resources$posterior
    ctx$reduced <- .saraRobustMatrix(matrix_ctx, reduced)
  }
  ctx
}

.saraRobustResources <- function(fit, budget, matrix_requested, method) {
  .saraRegressionSpecResult({
    n <- fit$n
    r <- fit$rank
    base <- .saraCovarianceResources(n, fit$p, r, budget, matrix_requested)
    if (is.null(base$estimated_bytes))
      return(base)
    cost <- .saraRegressionBuilderProduct
    add <- .saraRegressionBuilderAdd
    has_exact <- is.list(fit[["scaled"]]) && !is.null(fit$scaled[["beta_certificate"]])
    has_recovered <- is.list(fit[["residual_certificate"]]) &&
      !is.null(fit$residual_certificate[["residuals"]])
    reverification <- if (has_recovered) {
      sizes <- c(cost(c(n, fit$p)), cost(c(n, r)), cost(c(r, r)),
                 cost(c(4, Reduce(add, c(n, fit$p, r)))))
      add(cost(c(128, Reduce(add, sizes))), 65536)
    } else 0
    components <- c(geometry = base$estimated_bytes, row_records = cost(c(4096, n)),
      exact_residuals = if (has_exact) cost(c(512, n, r)) else 0,
      residual_reverification = reverification,
      reduced_axes = if (matrix_requested) cost(c(160, n, r)) else 0,
      overhead = 65536)
    fixed <- Reduce(add, components)
    # Charge each recovery for a separate scan of thin Q as a work allowance.
    # Only one row's observation-space work vectors are live at a time.
    unit <- if (method %in% c("HC2", "HC3", "HC4") && r > 0 && r < n)
      cost(c(8, n, add(r, 8))) else 0
    limit <- if (unit > 0 && fixed < budget) min(n, floor((budget - fixed) / unit)) else 0
    components <- c(components, complement_recovery = cost(c(limit, unit)))
    list(status = if (fixed <= budget) "planned" else "resource_limit",
         code = if (fixed <= budget) "ok" else "covariance_budget_exceeded",
         estimated_bytes = Reduce(add, components), byte_budget = budget,
         components = components, recovery_limit = limit)
  })
}

.saraRobustResidualMetadata <- function(fit) {
  n <- fit$n
  rows <- fit$availability[["residuals"]]
  state <- fit$resolution[["residuals"]]
  if (!.saraOlsAvailability(fit[["residuals"]], rows, n) ||
      !.saraOlsResolution(state, fit$residuals, rows) || any(is.nan(fit$residuals)))
    return(FALSE)
  saved <- fit$residual_certificate[["residuals"]]
  if (is.null(saved))
    return(TRUE)
  if (!is.list(saved) || !identical(sort(names(saved)), c("error_bound", "original_id")) ||
      !length(saved$original_id) || !.saraRegressionIds(saved$original_id) ||
      !.saraOlsVector(saved$error_bound, 1L) || saved$error_bound <= 0 ||
      !identical(typeof(saved$original_id), typeof(fit$original_id)))
    return(FALSE)
  locations <- match(saved$original_id, fit$original_id)
  !anyNA(locations) && !is.unsorted(locations, strictly = TRUE) &&
    all(rows$status[locations] == "ok" & state[locations] == "resolved" &
        fit$residuals[locations] != 0)
}

.saraRobustPrepare <- function(ctx) {
  fit <- ctx$fit
  r <- ctx$rank
  n <- ctx$n
  geometry <- ctx$geometry
  X <- fit$comparison_basis$design
  unit <- rep(r == n, n)
  ctx$outside <- rep(FALSE, n)
  ctx$disjoint <- FALSE
  if (r < n) {
    row_size <- row_axis <- integer(n)
    for (j in seq_len(r)) {
      rows <- which(X[, j] != 0)
      row_size[rows] <- row_size[rows] + 1L
      row_axis[rows] <- j
      if (length(rows) == 1L)
        unit[rows] <- TRUE
    }
    ctx$outside <- row_size == 0L
    unit <- unit | (!ctx$outside & sum(!ctx$outside) == r)
    # Disjoint column supports prove influence zeros from exact zero contrasts.
    ctx$disjoint <- all(row_size <= 1L)
    if (ctx$disjoint)
      ctx$row_axis <- row_axis
  }

  if (r > 0 && r < n) {
    upper <- .saraOlsR02Upper
    qnorm <- upper(sqrt(1 + geometry$orthogonality))
    delta <- upper(geometry$discrepancy * geometry$inverse_bound)
    mnorm <- upper(qnorm + delta)
    ctx$geometry$influence_error <- upper(delta + mnorm * geometry$inverse_gram_error)
    ctx$geometry$projector_error <- upper(delta * (qnorm + mnorm) +
      mnorm^2 * geometry$inverse_gram_error)
    ctx$geometry$row_norm <- sqrt(rowSums(geometry$Q * geometry$Q))
  }
  ctx$residual <- .saraRobustResiduals(ctx, unit)
  if (is.null(ctx$residual))
    return(.saraRegressionInvalid("invalid_residual_certificate", "robust_covariance"))
  recovery_bytes <- ctx$residual$orthogonal_recovery_bytes
  if (recovery_bytes > 0) {
    # This workspace is released before leverage and posterior recovery.
    # The residual bounds replace entries in the existing row reservation.
    ctx$resources$orthogonal_workspace <- recovery_bytes
    ctx$resources$orthogonal_peak_estimated_bytes <- ctx$resources$estimated_bytes + recovery_bytes
  }

  ctx$leverage <- if (ctx$method %in% c("HC2", "HC3", "HC4"))
    .saraRobustLeverage(ctx, unit)
  reason <- if (ctx$method == "HC1" && ctx$df_residual == 0L) {
    "no_residual_df"
  } else if (!is.null(ctx$leverage) && any(ctx$leverage$status == "invalid_geometry")) {
    "invalid_leverage_geometry"
  } else if (!is.null(ctx$leverage) && any(ctx$leverage$status == "certified_zero")) {
    "unit_leverage"
  } else if (ctx$method == "HC4" && r == 0L) {
    "zero_effective_rank"
  } else if (!is.null(ctx$leverage) && any(ctx$leverage$status == "unresolved")) {
    "leverage_complement_uncertified"
  }
  if (!is.null(reason)) {
    status <- switch(reason, leverage_complement_uncertified = "precision_insufficient",
                     invalid_leverage_geometry = "invalid_input", "not_applicable")
    ctx$availability <- .saraCovarianceMissing(reason, status)
    return(ctx)
  }
  ctx$weights <- .saraRobustWeights(ctx)
  if (is.null(ctx$weights)) {
    ctx$availability <- .saraCovarianceMissing("hc4_power_uncertified", "precision_insufficient")
    return(ctx)
  }
  ctx$availability <- list(status = "ok", reason = NA_character_, available = TRUE)
  ctx
}

# Intervals carry normalized binary mantissas and separate exponents throughout.
.saraRobustEnclose <- function(x, error, exponent = 0) {
  error <- rep_len(error, length(x))
  guard <- ifelse(error > 0, (error + 4 * .Machine$double.eps * abs(x)) *
                    (1 + 8 * .Machine$double.eps), 0)
  list(center = .saraOlsParts(x, exponent), lower = .saraOlsParts(x - guard, exponent),
       upper = .saraOlsParts(x + guard, exponent))
}

.saraRobustReplace <- function(bounds, index, replacement) {
  for (side in names(bounds)) {
    bounds[[side]]$mantissa[index] <- replacement[[side]]$mantissa
    bounds[[side]]$exponent[index] <- replacement[[side]]$exponent
  }
  bounds
}

.saraRobustSquare <- function(bounds) {
  lo <- bounds$lower
  hi <- bounds$upper
  square <- function(p, direction) {
    .saraOlsParts(p$mantissa^2 * (1 + direction * 8 * .Machine$double.eps),
                  2 * p$exponent)
  }
  a <- square(lo, -1)
  b <- square(hi, 1)
  reverse <- hi$mantissa < 0
  cross <- lo$mantissa <= 0 & hi$mantissa >= 0
  lower <- .saraRobustSelect(reverse, square(hi, -1), a)
  lower$mantissa[cross] <- lower$exponent[cross] <- 0
  far_left <- .saraRobustLess(b, square(lo, 1))
  upper <- .saraRobustSelect(reverse | (cross & far_left), square(lo, 1), b)
  list(center = square(bounds$center, 0), lower = lower, upper = upper)
}

.saraRobustSelect <- function(condition, a, b) {
  list(mantissa = ifelse(condition, a$mantissa, b$mantissa),
       exponent = ifelse(condition, a$exponent, b$exponent))
}

.saraRobustLess <- function(a, b) {
  x <- a$mantissa
  y <- b$mantissa
  ifelse(sign(x) != sign(y) | a$exponent == b$exponent, x < y,
         ifelse(x < 0, a$exponent > b$exponent, a$exponent < b$exponent))
}

.saraRobustProduct <- function(a, b, direction = 0) {
  m <- a$mantissa * b$mantissa
  .saraOlsParts(m * (1 + direction * sign(m) * 8 * .Machine$double.eps),
                a$exponent + b$exponent)
}

.saraRobustBilinear <- function(a, b) {
  extreme <- function(direction) {
    ab <- .saraRobustProduct(a$lower, b$lower, direction)
    for (pair in list(c("lower", "upper"), c("upper", "lower"), c("upper", "upper"))) {
      next_ab <- .saraRobustProduct(a[[pair[1L]]], b[[pair[2L]]], direction)
      take <- if (direction < 0) .saraRobustLess(next_ab, ab) else .saraRobustLess(ab, next_ab)
      ab <- .saraRobustSelect(take, next_ab, ab)
    }
    ab
  }
  list(center = .saraRobustProduct(a$center, b$center),
       lower = extreme(-1), upper = extreme(1))
}

.saraRobustPositiveMultiply <- function(a, b) {
  list(center = .saraRobustProduct(a$center, b$center),
       lower = .saraRobustProduct(a$lower, .saraRobustSelect(a$lower$mantissa < 0,
                                                            b$upper, b$lower), -1),
       upper = .saraRobustProduct(a$upper, .saraRobustSelect(a$upper$mantissa < 0,
                                                            b$lower, b$upper), 1))
}

.saraRobustTotal <- function(part, direction) {
  used <- part$mantissa != 0
  m <- part$mantissa[used]
  e <- part$exponent[used]
  if (any(m < 0) && any(m > 0)) {
    # Cancel on the binary expansion before choosing a common scale.
    terms <- .saraOlsCompactExpansion(m, e)
    m <- terms$mantissa
    e <- terms$exponent
  }
  if (!length(m))
    return(.saraOlsParts(0, 0))
  power <- max(e)
  scaled <- m * 2^pmax(-1022, e - power)
  scaled[e - power < -1022] <- 0
  error <- .saraOlsR02Roundoff(4 * length(m) + 16) * sum(abs(scaled)) +
    sum(e - power < -1022) * 2^-1021
  .saraOlsParts(sum(scaled) + direction * error, power)
}

.saraRobustSum <- function(bounds) {
  list(center = .saraRobustTotal(bounds$center, 0),
       lower = .saraRobustTotal(bounds$lower, -1),
       upper = .saraRobustTotal(bounds$upper, 1))
}

.saraRobustExpansionBounds <- function(terms) {
  list(center = .saraRobustTotal(terms, 0), lower = .saraRobustTotal(terms, -1),
       upper = .saraRobustTotal(terms, 1))
}

.saraRobustDisjointResiduals <- function(ctx, response, bounds, unit) {
  X <- ctx$fit$comparison_basis$design
  # In each one-column block e_i = (y_i * sum(x^2) - x_i * sum(xy)) / sum(x^2).
  # Form the numerator as an exact expansion before division.
  used <- which(!(unit | ctx$outside))
  groups <- split(seq_along(used), ctx$row_axis[used])
  intervals <- vector("list", length(used))
  for (j in names(groups)) {
    at <- groups[[j]]
    rows <- used[at]
    x <- .saraOlsParts(X[rows, as.integer(j)], 0)
    y <- lapply(response, "[", rows)
    xx <- .saraOlsProductExpansion(x, x)
    xy <- .saraOlsProductExpansion(x, y)
    reciprocal <- .saraFitMeasureRatio(.saraFitMeasurePoint(1),
                                        .saraRobustExpansionBounds(xx))
    for (i in seq_along(rows)) {
      left <- .saraOlsProductExpansion(xx, lapply(y, "[", i))
      right <- .saraOlsProductExpansion(xy, lapply(x, "[", i))
      numerator <- .saraOlsComparisonSum(left, right, -1, expansion = TRUE)
      intervals[[at[i]]] <- .saraRobustPositiveMultiply(
        .saraRobustExpansionBounds(numerator), reciprocal)
    }
  }
  for (side in names(bounds)) {
    parts <- .saraOlsJoinTerms(lapply(intervals, "[[", side))
    bounds[[side]]$mantissa[used] <- parts$mantissa
    bounds[[side]]$exponent[used] <- parts$exponent
  }
  bounds
}

.saraRobustResiduals <- function(ctx, unit) {
  fit <- ctx$fit
  n <- ctx$n
  source <- rep("verified_qr_enclosure", n)
  X <- fit$comparison_basis$design
  zero <- unit | all(fit$y == 0)
  Q <- ctx$geometry$Q
  center <- error <- numeric(n)
  response <- .saraOlsParts(fit$y, 0)
  power <- max(c(response$exponent[response$mantissa != 0], -1074))
  if (!is.null(Q)) {
    # Align in response units. Entries below the normal alignment range
    # are included in the projection error even when they round to zero.
    shift <- response$exponent - power
    kept <- response$mantissa != 0 & shift >= -1022
    working <- numeric(n)
    working[kept] <- response$mantissa[kept] * 2^shift[kept]
    fitted <- drop(Q %*% crossprod(Q, working))
    center <- working - fitted
    norm <- .saraOlsR02Norm
    g <- ctx$geometry
    q_norm <- sqrt(1 + g$orthogonality)
    # For arithmetic, use the Frobenius norm to bound products with |Q|.
    error <- .saraOlsR02Upper(
      (g$projector_error + 4 * g$roundoff * (q_norm^2 + ctx$rank + 1)) * norm(working) +
        sum(response$mantissa != 0 & !kept) * 2^-1021)
  }
  bounds <- .saraRobustEnclose(center, error, power)

  recovery_bytes <- 0
  certificate <- fit$scaled[["beta_certificate"]]
  recovered <- fit$residual_certificate[["residuals"]]
  if (!is.null(certificate)) {
    coefficients <- lapply(certificate[c("mantissa", "exponent")], "[", fit$retained)
    verified <- tryCatch(.saraOlsVerifyProjection(X, response, coefficients,
                                                 certificate$denominator),
                         error = function(e) NULL)
    if (is.null(verified))
      return(NULL)
    parts <- function(direction) .saraOlsJoinTerms(lapply(verified$residuals,
      .saraRobustTotal, direction = direction))
    numerator <- list(center = parts(0), lower = parts(-1), upper = parts(1))
    bounds <- .saraRobustPositiveMultiply(numerator,
      .saraFitMeasureRatio(.saraFitMeasurePoint(1),
                           .saraFitMeasurePoint(certificate$denominator)))
    source[] <- "verified_exact_projection"
  } else if (ctx$disjoint && ctx$rank > 0L &&
             identical(fit$resolution$method, "disjoint_support")) {
    bounds <- .saraRobustDisjointResiduals(ctx, response, bounds, unit)
    source[] <- "verified_disjoint_projection"
  } else if (identical(fit$resolution$method, "qr") && is.null(recovered)) {
    remaining <- ctx$resources$byte_budget - ctx$resources$estimated_bytes
    projection <- .saraInferenceOrthogonal(fit, remaining, ctx$geometry)
    if (!is.null(projection)) {
      residuals <- .saraInferenceOrthogonalResiduals(projection)
      candidate <- lapply(c(center = 0, lower = -1, upper = 1), function(direction)
        .saraOlsJoinTerms(lapply(residuals, .saraRobustTotal, direction = direction)))
      tighter <- !.saraRobustLess(candidate$lower, bounds$lower) &
        !.saraRobustLess(bounds$upper, candidate$upper)
      bounds <- .saraRobustReplace(bounds, tighter,
        lapply(candidate, function(p) lapply(p, `[`, tighter)))
      source[tighter] <- "exact_orthogonal_projection"
      recovery_bytes <- projection$bytes
    }
  }

  if (!is.null(recovered)) {
    rows <- match(recovered$original_id, fit$original_id)
    # Independently re-enclose the proposal around a fitted coefficient vector.
    # The archived bound alone cannot authorize a row in a modified fit.
    X_named <- X
    colnames(X_named) <- fit$column_names[fit$retained]
    work <- .saraOlsResidualWork(fit, X_named, fit$y, fit$original_id,
                                 fit$beta_reference[fit$retained], ctx$resources$byte_budget)
    source[rows] <- "recovered_fit_qr_enclosure"
    if (identical(work$status, "evaluated")) {
      radius <- .saraOlsR02Upper(work$error_bound +
                                  abs(work$center[rows] - fit$residuals[rows]))
      candidate <- .saraRobustEnclose(fit$residuals[rows], radius)
      old <- lapply(bounds, function(p) lapply(p, "[", rows))
      tighter <- !.saraRobustLess(candidate$lower, old$lower) &
        !.saraRobustLess(old$upper, candidate$upper)
      bounds <- .saraRobustReplace(bounds, rows[tighter],
        lapply(candidate, function(p) lapply(p, "[", tighter)))
      source[rows[tighter]] <- "reverified_R03_C3"
    }
  }

  bounds <- .saraRobustReplace(bounds, ctx$outside, .saraFitMeasurePoint(fit$y[ctx$outside]))
  source[ctx$outside] <- "response_outside_design"
  bounds <- .saraRobustReplace(bounds, zero, .saraFitMeasurePoint(rep(0, sum(zero))))
  source[zero] <- "structural_zero"
  lo <- bounds$lower$mantissa
  hi <- bounds$upper$mantissa
  state <- ifelse(lo == 0 & hi == 0, "certified_zero",
                  ifelse(lo <= 0 & hi >= 0, "unresolved", "enclosed"))
  list(original_id = fit$original_id, fit_status = fit$availability$residuals$status,
       fit_reason = fit$availability$residuals$reason,
       fit_resolution = fit$resolution$residuals, status = state, source = source,
       bounds = bounds, orthogonal_recovery_bytes = recovery_bytes)
}

.saraRobustLeverage <- function(ctx, unit) {
  Q <- ctx$geometry$Q
  n <- ctx$n
  geometry <- ctx$geometry
  h <- radius <- numeric(n)
  outside <- ctx$outside
  if (!is.null(Q)) {
    h <- rowSums(Q * Q)
    radius <- .saraOlsR02Upper(geometry$projector_error + geometry$roundoff * h)
  }
  h[unit] <- 1
  q <- 1 - h
  lower <- pmax(0, q - radius - 4 * .Machine$double.eps)
  upper <- pmin(1, q + radius + 4 * .Machine$double.eps)
  q[outside] <- lower[outside] <- upper[outside] <- 1
  q[unit] <- lower[unit] <- upper[unit] <- 0
  # Intersect with the mathematical [0,1] range, keeping a center in the enclosure.
  q <- pmax(lower, pmin(upper, q))
  bounds <- list(center = .saraOlsParts(q, 0), lower = .saraOlsParts(lower, 0),
                 upper = .saraOlsParts(upper, 0))
  origin <- rep("leverage_subtraction", n)
  origin[unit | outside] <- "structural"
  problem <- which(!(unit | outside) & (lower <= 0 | upper - lower > 1e-8 * q))
  count <- min(length(problem), ctx$resources$recovery_limit)
  if (count > 0) {
    for (i in problem[seq_len(count)]) {
      # Apply I - QQ' to a single observation basis vector. The norm
      # uncertainty is additive before squaring, even when 1-h rounded to zero.
      column <- drop(Q %*% Q[i, ])
      column[i] <- column[i] - 1
      norm <- .saraOlsNorm(column)
      err <- .saraOlsR02Upper(geometry$projector_error +
        geometry$roundoff * (2 + ctx$rank + norm))
      length_bounds <- .saraRobustEnclose(norm, err)
      if (length_bounds$lower$mantissa < 0)
        length_bounds$lower <- .saraOlsParts(0, 0)
      recovered <- .saraRobustSquare(length_bounds)
      method <- "residual_complement_norm"
      if (ctx$disjoint) {
        # With one active column in this block, the exact squared residual
        # norm of e_i is the share of design energy on the other rows.
        j <- ctx$row_axis[i]
        x <- ctx$fit$comparison_basis$design[, j]
        energy <- .saraRobustSquare(.saraFitMeasurePoint(x))
        others <- lapply(energy, function(p) lapply(p, "[", -i))
        recovered <- .saraFitMeasureRatio(.saraRobustSum(others), .saraRobustSum(energy))
        method <- "disjoint_residual_complement"
      }
      # Use intersection where both computations give information.
      one <- lapply(bounds, function(p) lapply(p, "[", i))
      if (.saraRobustLess(recovered$lower, one$lower))
        recovered$lower <- one$lower
      if (.saraRobustLess(one$upper, recovered$upper))
        recovered$upper <- one$upper
      if (.saraRobustLess(recovered$upper, recovered$lower)) {
        origin[i] <- "inconsistent_enclosures"
        next
      }
      if (.saraRobustLess(recovered$center, recovered$lower))
        recovered$center <- recovered$lower
      if (.saraRobustLess(recovered$upper, recovered$center))
        recovered$center <- recovered$upper
      bounds <- .saraRobustReplace(bounds, i, recovered)
      origin[i] <- method
    }
  }
  remaining <- problem[seq_along(problem) > count]
  origin[remaining] <- "recovery_budget_exhausted"
  status <- ifelse(unit, "certified_zero",
                   ifelse(bounds$lower$mantissa > 0, "certified_positive", "unresolved"))
  status[origin == "inconsistent_enclosures"] <- "invalid_geometry"
  list(original_id = ctx$original_id, status = status, source = origin,
       complement = bounds, recovery_attempts = count)
}

# Enclose q^(-delta), q in (0,1]. For log(m), m in [1,2), use 24
# terms of 2*atanh((m-1)/(m+1)); the exact tail is < 2^-75.
# Reduce exp to binary powers and sum 22 Taylor terms on |x| <= 1
# (tail < 2^-69). The guards cover rounded series evaluation, log(2),
# multiplication and reduction. No libm log/exp/pow error assumption is used.
.saraRobustHC4Power <- function(q, delta, direction) {
  logarithm <- function(t) {
    term <- t
    value <- t
    for (j in seq_len(23L)) {
      term <- term * (t * t)
      value <- value + term / (2 * j + 1)
    }
    2 * value
  }
  log_two <- logarithm(1 / 3)
  m <- q$mantissa
  e <- q$exponent
  x <- -delta * (logarithm((m - 1) / (m + 1)) + e * log_two)
  power <- floor(x / log_two)
  f <- x - power * log_two
  guard <- 1024 * .Machine$double.eps * (1 + abs(e) + abs(power))
  if (any(!is.finite(guard) | guard >= 1e-4 | abs(f) + guard > 1))
    return(NULL)
  f <- f + direction * guard
  term <- value <- rep(1, length(f))
  for (j in seq_len(22L)) {
    term <- term * f / j
    value <- value + term
  }
  active <- delta != 0 & !(m == 1 & e == 0)
  .saraOlsParts(ifelse(active, value * (1 + direction * 128 * .Machine$double.eps), 1),
                ifelse(active, power, 0))
}

.saraRobustHC4 <- function(complement, n, r) {
  # h = 1 - q is monotone. The upper and lower exponent use the opposite
  # endpoint of q, with the cap applied after directed arithmetic.
  to_exp <- function(q, direction) {
    h <- 1 - q$mantissa * 2^q$exponent
    pad <- (16 * .Machine$double.eps) * n / r
    pmax(0, pmin(4, h * (n / r) + direction * pad))
  }
  list(center = .saraRobustHC4Power(complement$center, to_exp(complement$center, 0), 0),
       lower = .saraRobustHC4Power(complement$upper, to_exp(complement$upper, -1), -1),
       upper = .saraRobustHC4Power(complement$lower, to_exp(complement$lower, 1), 1))
}

.saraRobustWeights <- function(ctx) {
  weights <- .saraRobustSquare(ctx$residual$bounds)
  if (ctx$method == "HC0" || all(weights$upper$mantissa == 0))
    return(weights)
  if (ctx$method == "HC1") {
    ratio <- .saraFitMeasureRatio(.saraFitMeasurePoint(ctx$n),
                                  .saraFitMeasurePoint(ctx$df_residual))
  } else if (ctx$method == "HC4") {
    ratio <- .saraRobustHC4(ctx$leverage$complement, ctx$n, ctx$rank)
    if (any(vapply(ratio, is.null, FALSE)))
      return(NULL)
  } else {
    q <- ctx$leverage$complement
    if (ctx$method == "HC3")
      q <- .saraRobustSquare(q)
    ratio <- .saraFitMeasureRatio(.saraFitMeasurePoint(1), q)
  }
  .saraRobustPositiveMultiply(weights, ratio)
}

.saraRobustAxis <- function(ctx, axis, contrast = NULL) {
  if (isTRUE(axis$zero) || is.null(axis$dual))
    return(axis)
  a <- axis$dual
  g <- ctx$geometry
  Q <- g$Q
  v <- drop(Q %*% a$working)
  norms <- g$row_norm
  error <- .saraOlsR02Upper(
    g$influence_error * (a$norm + a$error) + (1 + g$roundoff) * norms * a$error +
      g$roundoff * norms * a$norm)
  zero <- ctx$outside
  if (ctx$disjoint && !is.null(contrast)) {
    rows <- which(!zero)
    zero[rows] <- contrast[ctx$row_axis[rows]] == 0
  }
  v[zero] <- error[zero] <- 0
  axis$influence <- .saraRobustEnclose(v, error, a$exponent)
  if (ctx$rank == ctx$fit$p &&
      !is.null(contrast))
    axis$posterior_contrast <- contrast
  axis
}

.saraRobustFormQR <- function(ctx, left, right, quadratic) {
  zero <- isTRUE(left$zero) || isTRUE(right$zero)
  if (zero && (ctx$method == "HC0" || (ctx$method == "HC1" && ctx$df_residual > 0L)))
    return(list(interval = .saraFitMeasurePoint(0), source = "zero_functional"))
  if (!isTRUE(ctx$availability$available))
    return(list(missing = ctx$availability))
  source <- list(method = ctx$method, geometry = ctx$geometry$method,
                 weights = "scaled_row_bounds", triangular = "verified_transpose_solve")
  if (zero || all(ctx$weights$upper$mantissa == 0))
    return(list(interval = .saraFitMeasurePoint(0), source = source))
  if (is.null(left$influence) || is.null(right$influence)) {
    reason <- if (is.null(left$influence)) left$reason else right$reason
    if (is.null(reason))
      reason <- "triangular_solution_uncertified"
    return(list(missing = .saraCovarianceMissing(reason, "precision_insufficient", source)))
  }

  # Evaluate covariance of identical axes with the nonnegative square enclosure.
  a <- left$influence
  b <- right$influence
  product <- if (quadratic || identical(a, b)) .saraRobustSquare(a) else
    .saraRobustBilinear(a, b)
  list(interval = .saraRobustSum(.saraRobustPositiveMultiply(product, ctx$weights)),
       source = source)
}

.saraRobustCovarianceFunctional <- function(context, contrast, other = NULL) {
  quadratic <- is.null(other)
  if (missing(context) || !is.list(context) || is.null(context[["status"]]))
    return(.saraCovarianceResults(list(missing =
      .saraCovarianceMissing("invalid_covariance_context", "invalid_input")), quadratic))
  if (missing(contrast))
    contrast <- NULL
  if (!identical(context$status, "ok"))
    return(.saraCovarianceResults(list(missing =
      .saraCovarianceMissing(context$code, context$status)), quadratic))
  ctx <- context
  admit <- function(x) {
    # Saturation can use D63 with no thin Q or triangular workspace.
    if (identical(ctx$geometry$method, "saturated")) {
      row <- ctx
      row$geometry$reason <- "saturated"
      return(.saraCovarianceAdmit(row, x))
    }
    .saraCovarianceAdmit(ctx, x)
  }
  left <- admit(contrast)
  right <- if (quadratic) left else admit(other)
  rejected <- if (left$status != "ok") left else if (right$status != "ok") right
  if (!is.null(rejected)) {
    reason <- if (is.null(rejected$reason)) rejected$status else rejected$reason
    form <- list(missing = .saraCovarianceMissing(reason, rejected$status))
  } else {
    axis <- function(row, x) .saraRobustAxis(ctx, row,
      if (ctx$fit$row_space == "full") x[ctx$retained])
    a <- axis(left, contrast)
    b <- if (quadratic) a else axis(right, other)
    form <- .saraRobustForm(ctx, a, b, quadratic)
  }
  c(list(admission = left, other_admission = if (!quadratic) right),
    .saraCovarianceResults(form, quadratic))
}

.saraRobustReducedAxis <- function(ctx, contrast, scales = NULL) {
  if (all(contrast == 0))
    return(list(zero = TRUE))
  if (!isTRUE(ctx$availability$available) || identical(ctx$geometry$method, "saturated"))
    return(list())
  result <- .saraRobustAxis(
    ctx,
    .saraCovarianceReducedAxis(ctx, contrast, scales),
    contrast
  )
  if (is.null(scales))
    result$posterior_contrast <- NULL
  result
}

.saraRobustCovarianceReduced <- function(context, contrast, other = NULL) {
  quadratic <- is.null(other)
  if (missing(context) || !is.list(context) || is.null(context[["status"]]))
    return(.saraCovarianceResults(list(missing =
      .saraCovarianceMissing("invalid_covariance_context", "invalid_input")), quadratic))
  if (missing(contrast))
    contrast <- NULL
  ctx <- context
  if (!identical(ctx$status, "ok")) {
    form <- list(missing = .saraCovarianceMissing(ctx$code, ctx$status))
  } else if (!.saraOlsVector(contrast, ctx$rank) ||
             (!quadratic && !.saraOlsVector(other, ctx$rank))) {
    form <- list(missing = .saraCovarianceMissing("invalid_contrast", "invalid_input"))
  } else {
    a <- .saraRobustReducedAxis(ctx, contrast)
    b <- if (quadratic) a else .saraRobustReducedAxis(ctx, other)
    form <- .saraRobustForm(ctx, a, b, quadratic)
  }
  c(list(type = "reduced_particular_solution", coordinates = "normalized",
         retained = ctx$retained), .saraCovarianceResults(form, quadratic))
}

.saraRobustMatrix <- function(ctx, coordinates) {
  r <- ctx$rank
  J <- ctx$retained
  labels <- ctx$column_names[J]
  cells <- matrix(vector("list", as.double(r) * r), r, r, dimnames = list(labels, labels))
  se <- setNames(vector("list", r), labels)
  scales <- if (coordinates == "original_units") lapply(ctx$scales, "[", J)
  axes <- lapply(seq_len(r), function(j)
    .saraRobustReducedAxis(ctx, replace(numeric(r), j, 1), scales))
  for (j in seq_len(r)) {
    for (i in seq_len(j)) {
      diagonal <- i == j
      result <- .saraCovarianceResults(.saraRobustForm(ctx, axes[[i]], axes[[j]], diagonal),
                                       diagonal)
      if (diagonal)
        se[[i]] <- result$standard_error
      cells[[i, j]] <- cells[[j, i]] <- result[[1L]]
    }
  }
  values <- matrix(vapply(cells, "[[", 0, "value"), r, r, dimnames = dimnames(cells))
  list(type = "reduced_particular_solution", coordinates = coordinates,
       retained = J, cells = cells, value = values, standard_error = se)
}

# Posterior certification kernel
# Experimental kernel.
# No MPFR dependency.

.saraPosteriorDot <- function(x,y,target=0) {

    stopifnot(
        length(x)==length(y),
        all(is.finite(x)),
        all(is.finite(y)),
        length(target)==1L,
        is.finite(target)
    )

    terms <- .saraOlsProductExpansion(
        .saraOlsParts(x,0),
        .saraOlsParts(y,0)
    )

    terms <- .saraOlsComparisonSum(
        terms,
        .saraOlsParts(target,0),
        -1,
        expansion=TRUE
    )

    .saraRobustExpansionBounds(terms)
}

.saraPosteriorAbsUpper <- function(bounds) {

    parts <- function(x) {

        if (x$mantissa==0)
            return(0)

        if (x$exponent < -1022)
            return(.Machine$double.xmin)

        value <- abs(x$mantissa) *
            2^x$exponent

        if (!is.finite(value))
            return(Inf)

        if (value < .Machine$double.xmin)
            return(value+2^-1074)

        .saraOlsR02Upper(value)
    }

    max(
        parts(bounds$lower),
        parts(bounds$upper)
    )
}

.saraPosteriorPositiveSum <- function(x) {

    if (any(!is.finite(x)|x<0))
        return(Inf)

    if (!length(x)||all(x==0))
        return(0)

    g <- .saraOlsR02Roundoff(
        4*length(x)+16
    )

    value <- sum(x)*(1+g) +
        length(x)*2^-1074

    if (!is.finite(value))
        return(Inf)

    if (value < .Machine$double.xmin)
        return(value+2^-1074)

    .saraOlsR02Upper(value)
}

.saraPosteriorMatrixDefect <- function(B,H) {

    p <- nrow(H)

    stopifnot(
        identical(dim(H),c(p,p)),
        identical(dim(B),c(p,p))
    )

    errors <- matrix(0,p,p)

    for (i in seq_len(p)) {

        for (j in seq_len(p)) {

            errors[i,j] <-
                .saraPosteriorAbsUpper(
                    .saraPosteriorDot(
                        B[i,],
                        H[,j],
                        as.numeric(i==j)
                    )
                )
        }
    }

    rho <- max(
        vapply(
            seq_len(p),
            function(i)
                .saraPosteriorPositiveSum(
                    errors[i,]
                ),
            0
        )
    )

    list(
        errors=errors,
        rho=rho,
        available=is.finite(rho)&&rho<1
    )
}


# Bounded posterior geometry recovery.

.saraPosteriorDotRadius <- function(x,y,center) {

    .saraPosteriorAbsUpper(
        .saraPosteriorDot(x,y,center)
    )
}

.saraPosteriorUpperProduct <- function(x,y) {

    v <- abs(x)*abs(y)

    if (any(!is.finite(v)))
        stop("posterior product outside domain")

    upper <- .saraOlsR02Upper(v)

    tiny <- v < .Machine$double.xmin

    upper[tiny] <- v[tiny]+2^-1074

    upper <- upper+2^-1074

    if (any(!is.finite(upper)))
        stop("posterior product bound overflow")

    upper
}

.saraPosteriorGeometry <- function(X) {

    n <- nrow(X)
    p <- ncol(X)

    if (!p || !n || any(!is.finite(X)))
        return(NULL)

    maxima <- apply(abs(X),2L,max)

    if (any(maxima==0))
        return(NULL)

    exponent <- floor(log2(maxima))

    # Conservative initial domain.
    if (any(abs(exponent)>450))
        return(NULL)

    scales <- 2^exponent

    A <- sweep(X,2L,scales,"/")

    restored <- sweep(A,2L,scales,"*")

    if (any(!is.finite(A)) ||
        any(restored!=X) ||
        any(A!=0 & abs(A)<2^-450))
        return(NULL)

    H <- base::crossprod(A)

    EH <- matrix(0,p,p)

    for (i in seq_len(p)) {

        for (j in seq_len(i)) {

            EH[i,j] <- EH[j,i] <-
                .saraPosteriorDotRadius(
                    A[,i],A[,j],H[i,j]
                )
        }
    }

    B <- tryCatch(
        solve(H),
        error=function(e) NULL
    )

    if (is.null(B) ||
        any(!is.finite(B)))
        return(NULL)

    defect <- .saraPosteriorMatrixDefect(
        B,H
    )

    errors <- matrix(0,p,p)

    for (i in seq_len(p)) {

        for (j in seq_len(p)) {

            errors[i,j] <-
                .saraPosteriorPositiveSum(
                    c(
                        defect$errors[i,j],
                        .saraPosteriorUpperProduct(
                            B[i,],EH[,j]
                        )
                    )
                )
        }
    }

    rho <- max(
        vapply(
            seq_len(p),
            function(i)
                .saraPosteriorPositiveSum(
                    errors[i,]
                ),
            0
        )
    )

    if (!is.finite(rho)||rho>=1)
        return(NULL)

    list(
        A=A,H=H,EH=EH,B=B,
        scales=scales,rho=rho
    )
}

.saraPosteriorGeometrySolve <- function(g,b,eb) {

    p <- nrow(g$H)

    if (length(b)!=p ||
        length(eb)!=p ||
        any(!is.finite(b)) ||
        any(!is.finite(eb)) ||
        any(eb<0))
        return(NULL)

    z <- drop(g$B%*%b)

    if (any(!is.finite(z)))
        return(NULL)

    residual <- vapply(
        seq_len(p),
        function(i) {

            d <- .saraPosteriorDotRadius(
                g$H[i,],z,b[i]
            )

            .saraPosteriorPositiveSum(
                c(
                    d,eb[i],
                    .saraPosteriorUpperProduct(
                        g$EH[i,],z
                    )
                )
            )
        },
        0
    )

    correction <- vapply(
        seq_len(p),
        function(i)
            .saraPosteriorPositiveSum(
                .saraPosteriorUpperProduct(
                    g$B[i,],residual
                )
            ),
        0
    )

    denominator <- .saraOlsR02LowerOneMinus(
        g$rho
    )

    if (denominator<=0)
        return(NULL)

    raw <- max(correction)/denominator

    if (!is.finite(raw))
        return(NULL)

    error <- if (raw < .Machine$double.xmin)
        raw+2^-1074
    else
        .saraOlsR02Upper(raw)

    error <- error+2^-1074

    if (!is.finite(error))
        return(NULL)

    list(
        center=z,
        error=error,
        residual=residual
    )
}

.saraPosteriorApply <- function(A,z,error) {

    center <- drop(A%*%z)

    radius <- vapply(
        seq_len(nrow(A)),
        function(i) {

            .saraPosteriorPositiveSum(
                c(
                    .saraPosteriorDotRadius(
                        A[i,],z,center[i]
                    ),
                    .saraPosteriorUpperProduct(
                        abs(A[i,]),error
                    )
                )
            )
        },
        0
    )

    list(center=center,radius=radius)
}

.saraPosteriorResponse <- function(g,y) {

    maximum <- max(abs(y))

    if (!is.finite(maximum)||maximum==0)
        return(NULL)

    exponent <- floor(log2(maximum))

    if (abs(exponent)>450)
        return(NULL)

    scale <- 2^exponent

    v <- y/scale

    if (any(v*scale!=y) ||
        any(v!=0 & abs(v)<2^-450))
        return(NULL)

    A <- g$A

    b <- drop(base::crossprod(A,v))

    eb <- vapply(
        seq_len(ncol(A)),
        function(j)
            .saraPosteriorDotRadius(
                A[,j],v,b[j]
            ),
        0
    )

    z <- .saraPosteriorGeometrySolve(
        g,b,eb
    )

    if (is.null(z))
        return(NULL)

    center <- v-drop(A%*%z$center)

    radius <- vapply(
        seq_len(nrow(A)),
        function(i) {

            d <- .saraPosteriorDotRadius(
                c(A[i,],-1),
                c(z$center,v[i]),
                -center[i]
            )

            .saraPosteriorPositiveSum(
                c(
                    d,
                    .saraPosteriorUpperProduct(
                        A[i,],z$error
                    )
                )
            )
        },
        0
    )

    if (any(!is.finite(center)) ||
        any(!is.finite(radius)) ||
        any(radius<0))
        return(NULL)

    .saraRobustEnclose(
        center,radius,exponent
    )
}

# Posterior influence and complement certificates.

.saraPosteriorInfluence <- function(g,c) {

    b <- c/g$scales

    if (length(c)!=length(g$scales) ||
        any(!is.finite(c)) ||
        any(!is.finite(b)) ||
        any(b*g$scales!=c) ||
        any(b!=0 & abs(b)<2^-450) ||
        any(abs(b)>2^450))
        return(NULL)

    z <- .saraPosteriorGeometrySolve(
        g,b,rep(0,length(b))
    )

    if (is.null(z))
        return(NULL)

    v <- .saraPosteriorApply(
        g$A,z$center,z$error
    )

    if (any(!is.finite(v$center)) ||
        any(!is.finite(v$radius)))
        return(NULL)

    .saraRobustEnclose(
        v$center,v$radius
    )
}

.saraPosteriorComplement <- function(g) {

    A <- g$A

    n <- nrow(A)

    center <- radius <- numeric(n)

    for (i in seq_len(n)) {

        a <- A[i,]

        z <- .saraPosteriorGeometrySolve(
            g,a,rep(0,length(a))
        )

        if (is.null(z))
            return(NULL)

        center[i] <- 1-sum(a*z$center)

        d <- .saraPosteriorDotRadius(
            c(a,1),
            c(z$center,center[i]),
            1
        )

        radius[i] <-
            .saraPosteriorPositiveSum(
                c(
                    d,
                    .saraPosteriorUpperProduct(
                        a,z$error
                    )
                )
            )
    }

    if (any(!is.finite(center)) ||
        any(!is.finite(radius)))
        return(NULL)

    bounds <- .saraRobustEnclose(
        center,radius
    )

    zero <- .saraOlsParts(
        rep(0,n),0
    )

    one <- .saraOlsParts(
        rep(1,n),0
    )

    bounds$lower <- .saraRobustSelect(
        .saraRobustLess(bounds$lower,zero),
        zero,bounds$lower
    )

    bounds$upper <- .saraRobustSelect(
        .saraRobustLess(one,bounds$upper),
        one,bounds$upper
    )

    if (any(
        .saraRobustLess(
            bounds$upper,bounds$lower
        )
    ))
        return(NULL)

    bounds$center <- .saraRobustSelect(
        .saraRobustLess(
            bounds$center,bounds$lower
        ),
        bounds$lower,bounds$center
    )

    bounds$center <- .saraRobustSelect(
        .saraRobustLess(
            bounds$upper,bounds$center
        ),
        bounds$upper,bounds$center
    )

    bounds
}

.saraPosteriorIntersection <- function(old,new) {

    if (is.null(old) || is.null(new))
        return(NULL)

    for (field in c("center","lower","upper")) {

        a <- old[[field]]
        b <- new[[field]]

        if (is.null(a) || is.null(b) ||
            length(a$mantissa)!=length(b$mantissa) ||
            any(!is.finite(a$mantissa)) ||
            any(!is.finite(b$mantissa)) ||
            any(!is.finite(a$exponent)) ||
            any(!is.finite(b$exponent)))
            return(NULL)
    }

    result <- new

    result$lower <- .saraRobustSelect(
        .saraRobustLess(
            new$lower,old$lower
        ),
        old$lower,new$lower
    )

    result$upper <- .saraRobustSelect(
        .saraRobustLess(
            old$upper,new$upper
        ),
        old$upper,new$upper
    )

    if (any(
        .saraRobustLess(
            result$upper,result$lower
        )
    ))
        return(NULL)

    result$center <- .saraRobustSelect(
        .saraRobustLess(
            result$center,result$lower
        ),
        result$lower,result$center
    )

    result$center <- .saraRobustSelect(
        .saraRobustLess(
            result$upper,result$center
        ),
        result$upper,result$center
    )

    result
}



# F3-B.1-OBS-01: bounded posterior recovery.
# The QR result remains the default.

.saraRobustForm <- function(ctx, left, right, quadratic) {

    original <- .saraRobustFormQR(
        ctx,left,right,quadratic
    )

    if (is.null(original$interval) ||
        quadratic ||
        identical(left$influence,right$influence) ||
        is.null(left$posterior_contrast) ||
        is.null(right$posterior_contrast))
        return(original)

    report <- .saraCovarianceResults(
        original,FALSE
    )$covariance

    if (isTRUE(report$available) ||
        !identical(
            report$reason,
            "relative_uncertainty"
        ))
        return(original)

    candidate <- tryCatch(
        .saraRobustPosteriorRecover(
            ctx,left,right,original
        ),
        error=function(e) NULL
    )

    if (is.null(candidate))
        return(original)

    candidate
}

.saraRobustPosteriorUnit <- function(ctx) {

    n <- as.double(ctx$n)
    r <- as.double(ctx$rank)

    if (!isTRUE(ctx$availability$available) ||
        r != ctx$fit$p ||
        r <= 0 ||
        r >= n ||
        n > 2000 ||
        r > 16 ||
        !identical(
            ctx$geometry$method,
            "verified_retained_qr"
        ))
        return(NULL)

    # Conservative per-attempt workspace
    # and arithmetic work allowance.
    # This is not a universal R heap bound.

    workspace <- 65536 +
        512*n*r +
        4096*r*r +
        4096*n

    operations <- 16*n*r*r +
        8*r*r*r +
        32*n*r

    allowance <- workspace +
        32*operations

    list(
        workspace=workspace,
        operations=operations,
        allowance=allowance
    )
}

.saraRobustPosteriorReservation <- function(
    ctx,matrix_requested=FALSE,
    coordinates="original_units"
) {

    available <- ctx$resources$byte_budget -
        ctx$resources$estimated_bytes

    mode <- if (matrix_requested)
        "reduced_matrix"
    else
        "functional_query"

    disabled <- function(reason,attempts=0) {

        list(
            status="disabled",
            reason=reason,
            mode=mode,
            attempts=attempts,
            allowance=0,
            estimated_total=
                ctx$resources$estimated_bytes
        )
    }

    unit <- .saraRobustPosteriorUnit(ctx)

    if (is.null(unit))
        return(disabled("outside_recovery_domain"))

    if (matrix_requested &&
        coordinates!="original_units")
        return(disabled("normalized_coordinates"))

    r <- as.double(ctx$rank)

    attempts <- if (matrix_requested)
        r*(r-1)/2
    else
        1

    if (attempts<=0)
        return(disabled("no_off_diagonal_cells"))

    # One live workspace; cumulative arithmetic
    # allowance for every possible off-diagonal cell.
    allowance <- unit$workspace +
        attempts*32*unit$operations

    if (!is.finite(available) ||
        !is.finite(allowance) ||
        allowance>available)
        return(disabled(
            "posterior_budget_exceeded",
            attempts
        ))

    list(
        status="planned",
        reason="ok",
        mode=mode,
        attempts=attempts,
        workspace=unit$workspace,
        operations=attempts*unit$operations,
        allowance=allowance,
        estimated_total=
            ctx$resources$estimated_bytes+
            allowance
    )
}

.saraRobustPosteriorPlan <- function(ctx) {

    reservation <- ctx$resources$posterior

    if (is.null(reservation) ||
        !identical(reservation$status,"planned"))
        return(NULL)

    if (!is.finite(reservation$estimated_total) ||
        reservation$estimated_total >
            ctx$resources$byte_budget)
        return(NULL)

    reservation
}

.saraRobustPosteriorRecover <- function(
    ctx,left,right,original
) {

    plan <- .saraRobustPosteriorPlan(ctx)

    if (is.null(plan))
        return(NULL)

    X <- ctx$fit$comparison_basis$design

    g <- .saraPosteriorGeometry(X)

    if (is.null(g))
        return(NULL)

    # Restrict the initial production domain
    # to well-certified Gram geometry.

    if (!is.finite(g$rho) ||
        g$rho > 1e-8)
        return(NULL)

    a <- .saraPosteriorInfluence(
        g,left$posterior_contrast
    )

    b <- .saraPosteriorInfluence(
        g,right$posterior_contrast
    )

    e <- .saraPosteriorResponse(
        g,ctx$fit$y
    )

    intersect <- .saraPosteriorIntersection

    a <- intersect(left$influence,a)
    b <- intersect(right$influence,b)
    e <- intersect(ctx$residual$bounds,e)

    if (is.null(a) ||
        is.null(b) ||
        is.null(e))
        return(NULL)

    refined <- ctx

    refined$residual$bounds <- e

    if (!is.null(ctx$leverage)) {

        if (!all(
            ctx$leverage$status ==
                "certified_positive"
        ))
            return(NULL)

        q <- intersect(
            ctx$leverage$complement,
            .saraPosteriorComplement(g)
        )

        if (is.null(q) ||
            any(q$lower$mantissa <= 0))
            return(NULL)

        refined$leverage$complement <- q
    }

    weights <- .saraRobustWeights(refined)

    if (is.null(weights))
        return(NULL)

    interval <- .saraRobustSum(
        .saraRobustPositiveMultiply(
            .saraRobustBilinear(a,b),
            weights
        )
    )

    interval <- intersect(
        original$interval,interval
    )

    if (is.null(interval))
        return(NULL)

    source <- original$source

    source$recovery <-
        "verified_posterior_gram"

    source$posterior_rho <- g$rho

    source$posterior_resources <- plan

    result <- list(
        interval=interval,
        source=source
    )

    report <- .saraCovarianceResults(
        result,FALSE
    )$covariance

    if (!isTRUE(report$available))
        return(NULL)

    result
}
