# F3-A.2. The context owns the checked retained geometry. A reduced matrix,
# when requested, represents the particular solution in retained pivot order.
.saraRegressionCovariance <- function(fit, reduced = "none", byte_budget = 128 * 1024^2) {
  invalid <- function(code) .saraRegressionInvalid(code, "covariance")
  if (missing(fit) || !is.list(fit) || !.saraOlsSize(fit[["n"]]) ||
      !.saraOlsSize(fit[["p"]]) || length(fit[["status"]]) != 1L ||
      !fit$status %in% c("ok", "empty_sample", "numerical_failure") ||
      !is.character(fit[["code"]]) || length(fit$code) != 1L || is.na(fit$code))
    return(invalid("invalid_fit"))
  if (!is.character(reduced) || length(reduced) != 1L ||
      !reduced %in% c("none", "normalized", "original_units"))
    return(invalid("invalid_covariance_coordinates"))
  budget <- tryCatch(.saraRegressionBuilderCount(byte_budget, "resources.byte_budget"),
                     error = function(e) 0)
  if (budget < 1)
    return(invalid("invalid_resource_budget"))
  if (fit$status != "ok")
    return(list(status = "no_fit", code = fit$code))

  n <- fit$n
  p <- fit$p
  r <- fit[["rank"]]
  if (!.saraOlsSize(r) || r > min(n, p))
    return(invalid("invalid_fit"))
  resources <- .saraCovarianceResources(n, p, r, budget, reduced != "none")
  if (resources$status != "planned")
    return(list(status = "resource_limit", code = resources$code, resources = resources))
  valid <- tryCatch(
    .saraOlsIsFit(fit, comparison = TRUE) && .saraCovarianceMetadataValid(fit),
    error = function(e) FALSE)
  if (!valid)
    return(invalid("invalid_fit"))

  loss <- fit$diagnostics
  energy_loss <- if (length(loss$response_transform_loss)) "response_transform_loss" else
    if (length(loss$response_scaling_loss)) "response_scaling_loss" else
      if (any(loss$normalization_loss[fit$retained])) "normalization_geometry_loss"
  arithmetic <- .saraOlsR02ArithmeticSupported()
  energy <- if (fit$df_residual == 0L)
    list(report = .saraCovarianceMissing("no_residual_df", "not_applicable")) else
      if (!arithmetic) list(report = .saraCovarianceMissing("unsupported_arithmetic")) else
        if (!is.null(energy_loss)) list(report = .saraCovarianceMissing(energy_loss)) else
          tryCatch(.saraCovarianceSigma(fit, budget - resources$estimated_bytes),
                   error = function(e) list(invalid = TRUE))
  if (isTRUE(energy$invalid))
    return(invalid("invalid_residual_certificate"))
  if (!is.null(energy$recovery_bytes)) {
    resources$components["orthogonal_energy"] <- energy$recovery_bytes
    resources$estimated_bytes <- resources$estimated_bytes + energy$recovery_bytes
  }

  geometry <- if (!arithmetic) list(reason = "unsupported_arithmetic") else
    if (fit$df_residual == 0L) list(reason = "no_residual_df") else
      if (any(loss$normalization_loss) || fit$resolution$normalization_geometry_loss ||
          length(fit$resolution$normalization_query_loss))
        list(reason = "normalization_geometry_loss") else .saraCovarianceGeometry(fit)
  context <- list(
    status = "ok", code = "ok", method = "classical", fit = fit, resources = resources,
    retained = fit$retained, column_names = fit$column_names,
    reference_alias = fit$reference_alias, identifiable = fit$identifiable,
    rank = r, df_residual = fit$df_residual, scales = fit$scales,
    sigma2 = energy$report, geometry = geometry
  )
  if (reduced != "none")
    context$reduced <- .saraCovarianceMatrix(context, reduced)
  context
}

.saraCovarianceResources <- function(n, p, r, budget, reduced) {
  .saraRegressionSpecResult({
    shape <- .saraRegressionBuilderResourcePlan(
      n, p, budget, matrix_copies = 4L, include_qr = FALSE)
    if (is.null(shape$estimated_bytes))
      return(shape)
    cost <- .saraRegressionBuilderProduct
    # Validation, thin Q, residual/Gram checks, two contrast workspaces
    # and the optional matrix of per-cell records can coexist.
    query <- if (r > 0L && r < p)
      cost(c(192, p, r, min(p, 128))) else 0
    components <- c(
      validation = shape$estimated_bytes,
      thin_geometry = if (r < n) cost(c(8, 8, n, r)) else 0,
      triangular = cost(c(8, 16, r, r)),
      row_geometry = if (r < p) cost(c(8, 12, p, r)) else 0,
      query = query,
      vectors = cost(c(1024, Reduce(.saraRegressionBuilderAdd, c(n, p, r)))),
      cells = if (reduced) cost(c(4096, r, r)) else 0,
      overhead = 65536
    )
    bytes <- Reduce(.saraRegressionBuilderAdd, components)
    list(status = if (bytes <= budget) "planned" else "resource_limit",
         code = if (bytes <= budget) "ok" else "covariance_budget_exceeded",
         estimated_bytes = bytes, byte_budget = budget, components = components)
  })
}

.saraCovarianceMetadataValid <- function(fit) {
  p <- fit$p
  flags <- function(x) is.logical(x) && is.null(attributes(x)) &&
    length(x) == p && !anyNA(x)
  (is.null(fit$column_names) ||
     (is.character(fit$column_names) && length(fit$column_names) == p)) &&
    identical(fit$tolerance, 1e-7) &&
    flags(fit$reference_alias) && flags(fit$null_columns) && flags(fit$identifiable) &&
    identical(fit$reference_alias, seq_len(p) %in% fit$discarded) &&
    !any(fit$null_columns[fit$retained]) &&
    identical(fit$identifiable, .saraOlsIdentify(fit, p, fit$tolerance))
}

.saraCovarianceMissing <- function(reason, status = "not_available", source = NULL) {
  c(.saraFitMeasureValue(status = status, reason = reason,
                         resolution = if (status == "precision_insufficient")
                           "precision_insufficient" else "not_applicable"),
    list(parts = NULL, source = source))
}

.saraCovarianceReport <- function(bounds, source) {
  out <- .saraFitMeasureReport(bounds)
  center <- bounds$center
  if (out$resolution %in% c("resolved", "representation_uncertain") &&
      center$mantissa != 0) {
    relative <- function(endpoint) {
      (endpoint$mantissa / center$mantissa) * 2^(endpoint$exponent - center$exponent)
    }
    radius <- max(abs(c(relative(bounds$lower), relative(bounds$upper)) - 1))
    # The acceptance budget is applied to an independently computed enclosure.
    if (!is.finite(radius) || radius + 8 * .Machine$double.eps > 1e-6)
      out <- .saraFitMeasureValue(status = "precision_insufficient",
        reason = "relative_uncertainty", resolution = "precision_insufficient", bounds = bounds)
  }
  c(out, list(parts = center, source = source))
}

.saraCovarianceSigma <- function(fit, recovery_budget = 0) {
  rss <- .saraFitMeasureRss(fit, recovery_budget)
  if (isTRUE(rss$invalid))
    return(list(invalid = TRUE))
  state <- fit$availability$sigma2
  positive <- fit$resolution$sigma2 != "certified_zero"
  if (state$status == "not_available" ||
      (state$status == "ok" && (positive != (fit$sigma2 > 0) || fit$sigma2 < 0)) ||
      (rss$resolution == "certified_zero" && positive && is.null(rss$recovery_bytes)) ||
      (!positive && rss$resolution != "certified_zero"))
    return(list(invalid = TRUE))

  interval <- if (!is.null(rss$interval))
    .saraFitMeasureRatio(rss$interval, .saraFitMeasurePoint(fit$df_residual))
  source <- list(rss = rss$source, method = fit$resolution$method, df = fit$df_residual,
                 rss_state = rss[c("status", "reason", "resolution")],
                 sigma2_state = c(state, list(resolution = fit$resolution$sigma2)))
  if ("arithmetic_failure" %in% c(rss$reason, state$reason))
    return(list(report = .saraCovarianceMissing("residual_arithmetic_failure",
                                                "precision_insufficient", source)))
  provenance <- fit[["residual_certificate"]][["sigma2"]]
  if (!is.null(provenance)) {
    ratio <- provenance$error_bound / fit$sigma2
    if (!is.finite(ratio) || ratio >= 1)
      return(list(invalid = TRUE))
    from_sigma <- .saraFitMeasureBounds(.saraOlsParts(fit$sigma2, 0),
                                       ratio + 16 * .Machine$double.eps)
    if (!is.null(interval) &&
        (.saraOlsComparisonSum(interval$upper, from_sigma$lower, -1)$mantissa < 0 ||
         .saraOlsComparisonSum(from_sigma$upper, interval$lower, -1)$mantissa < 0))
      return(list(invalid = TRUE))
    interval <- from_sigma
    source$sigma2 <- "R03-C.3"
  }
  if (is.null(interval)) {
    reason <- if (is.na(rss$reason)) "precision_insufficient" else rss$reason
    status <- if (reason == "precision_insufficient") "precision_insufficient" else "not_available"
    return(list(report = .saraCovarianceMissing(reason, status, source)))
  }

  # A projection cannot leave more energy than the response contains.
  # Bound that energy without materializing either RSS or the response square.
  peak <- .saraOlsParts(max(abs(fit$y)), 0)
  maximum <- .saraOlsParts(peak$mantissa^2 *
    (fit$n / fit$df_residual) * (1 + 8 * .Machine$double.eps), 2 * peak$exponent)
  if (.saraOlsComparisonSum(interval$lower, maximum, -1)$mantissa > 0 ||
      !.saraCovarianceEnergyCompatible(interval, state, fit$sigma2) ||
      (!is.null(rss$interval) &&
       !.saraCovarianceEnergyCompatible(rss$interval, fit$availability$rss, fit$rss)))
    return(list(invalid = TRUE))
  report <- .saraCovarianceReport(interval, source)
  recovery_bytes <- rss$recovery_bytes
  if (identical(report$reason, "relative_uncertainty") && identical(rss$source, "F1-C")) {
    refined <- .saraInferenceNarrowEnergy(fit, rss$interval, recovery_budget)
    if (!is.null(refined)) {
      source$rss <- "exact_orthogonal_projection"
      candidate <- .saraFitMeasureRatio(refined$interval, .saraFitMeasurePoint(fit$df_residual))
      report <- .saraCovarianceReport(candidate, source)
      recovery_bytes <- refined$bytes
    }
  }
  list(report = report, recovery_bytes = recovery_bytes)
}

.saraCovarianceEnergyCompatible <- function(interval, state, value) {
  # Compare reported states on their rounded lattice. The scaled enclosure
  # can straddle a boundary while still agreeing with an inherited state.
  lo <- .saraOlsRestoreTerms(interval$lower)
  hi <- .saraOlsRestoreTerms(interval$upper)
  if (state$status == "ok")
    return(!isTRUE(lo$value > value) && !isTRUE(hi$value < value) &&
      !identical(lo$reason, "overflow") && !identical(hi$reason, "underflow"))
  if (state$status != "out_of_range")
    return(TRUE)
  state$reason %in% c(lo$reason, hi$reason)
}

.saraCovarianceGeometry <- function(fit) {
  failure <- list(reason = "geometry_uncertified")
  r <- fit$rank
  if (!r)
    return(list(reason = NULL, method = "rank_zero"))
  if (!is.finite(fit$comparison_basis$projector_bound) ||
      !is.finite(fit$resolution$row_projection_bound))
    return(failure)

  n <- fit$n
  T <- fit$triangular
  if (any(abs(T) > 2^400))
    return(failure)
  upper <- .saraOlsR02Upper
  norm <- .saraOlsR02Norm
  g <- .saraOlsR02Roundoff(8 * (as.double(n) + fit$p + r) + 64)
  K <- tryCatch(.saraOlsTriangularBound(T, g), error = function(e) Inf)
  if (!is.finite(K) || K <= 0)
    return(failure)
  K <- upper(K)
  axes <- matrix(0, n, r)
  diag(axes) <- 1
  Q <- tryCatch(qr.qy(fit$qr, axes), error = function(e) NULL)
  if (is.null(Q) || any(!is.finite(Q) | abs(Q) > 2))
    return(failure)

  delta <- numeric(r)
  design <- fit$comparison_basis$design
  J <- fit$retained
  for (j in seq_len(r)) {
    # Verify the stored column in the stored normalization, one at a time.
    x <- design[, j]
    a <- fit$scales$max_abs[J[j]]
    b <- fit$scales$l2[J[j]]
    if (max(abs(x)) != a || b < 1 ||
        b > sqrt(n) * (1 + g))
      return(failure)
    col <- (x / a) / b
    delta[j] <- norm(col - drop(Q %*% T[, j]))
  }

  qnorm <- norm(Q)
  discrepancy <- upper(norm(delta) + g * (sqrt(r) + qnorm * norm(T)))
  orthogonal <- upper(norm(crossprod(Q) - diag(r)) + g * (qnorm^2 + sqrt(r)))
  perturbation <- upper(discrepancy * K)
  # For A = X_J D_J^-1, set M = A T^-1. Bound H = M'M near I
  # without forming H or the Gram matrix of the design.
  rho <- upper(orthogonal + perturbation * (2 * sqrt(1 + orthogonal) + perturbation))
  denominator <- .saraOlsR02LowerOneMinus(rho)
  if (denominator <= 0)
    return(failure)
  inverse_gram <- upper(rho / denominator)

  row_error <- 0
  if (fit$row_space == "basis") {
    V <- fit$row_basis[fit$pivot, , drop = FALSE]
    B <- t(fit$retained_rows)
    vnorm <- norm(V)
    orth <- upper(norm(crossprod(V) - diag(r)) + g * (vnorm^2 + sqrt(r)))
    defect <- upper(norm(B - V %*% crossprod(V, B)) +
                      g * (1 + vnorm^2) * norm(B))
    if (orth >= 1)
      return(failure)
    # sigma_min(B) >= sigma_min(T). For two subspaces of the same
    # dimension the directed projector distance bounds their difference.
    row_error <- upper(K * defect + orth + fit$resolution$row_projection_bound)
  }
  if (!is.finite(row_error))
    return(failure)
  list(reason = NULL, method = "verified_retained_qr", Q = Q, inverse_bound = K,
       discrepancy = discrepancy, orthogonality = orthogonal, gram_error = rho,
       inverse_gram_error = inverse_gram, row_error = row_error, roundoff = g)
}

.saraCovarianceTransport <- function(x, scales = NULL) {
  part <- .saraOlsParts(x, 0)
  if (!is.null(scales)) {
    a <- .saraOlsParts(scales$max_abs, 0)
    b <- .saraOlsParts(scales$l2, 0)
    part <- .saraOlsParts(part$mantissa / a$mantissa / b$mantissa,
                          part$exponent - a$exponent - b$exponent)
  }
  present <- which(part$mantissa != 0)
  shift <- if (length(present)) max(part$exponent[present]) else 0
  working <- numeric(length(x))
  relative <- part$exponent[present] - shift
  normal <- pmax(relative, -1022)
  working[present] <- (part$mantissa[present] * 2^normal) * 2^(relative - normal)
  # Normal alignment is exact. Each possible subnormal rounding contributes
  # at most one smallest subnormal to the absolute error in working units.
  tail <- sum(relative < -1022) * 2^-1074
  error <- if (is.null(scales)) tail else
    .saraOlsR02Upper(4 * .Machine$double.eps * .saraOlsR02Norm(working) + tail)
  list(working = working, exponent = shift, error = error)
}

.saraCovarianceDual <- function(context, transport) {
  geom <- context$geometry
  T <- context$fit$triangular
  rhs <- transport$working
  u <- tryCatch(backsolve(T, rhs, transpose = TRUE), error = function(e) NULL)
  if (is.null(u) || any(!is.finite(u) | abs(u) > 2^400))
    return(NULL)
  norm <- .saraOlsR02Norm
  upper <- .saraOlsR02Upper
  g <- geom$roundoff
  norm_u <- norm(u)
  residual <- upper(norm(rhs - drop(crossprod(T, u))) +
                      g * (norm(rhs) + norm(T) * norm_u))
  error <- upper(geom$inverse_bound * upper(residual + transport$error))
  if (!is.finite(error) || !is.finite(norm_u) ||
      error >= max(abs(u)))
    return(NULL)
  list(working = u, exponent = transport$exponent, error = error, norm = norm_u,
       residual = residual, rhs_error = transport$error)
}

.saraCovarianceAdmit <- function(context, contrast) {
  fit <- context$fit
  if (!.saraOlsVector(contrast, fit$p))
    return(list(status = "invalid_input", reason = "invalid_contrast", estimable = NA))
  row <- .saraRegressionEstimability(fit, contrast)$rows[[1L]]
  out <- row[c("status", "estimable", "distance", "margin")]
  if (!isTRUE(row$estimable))
    return(out)
  out$zero <- all(contrast == 0)
  if (out$zero || !is.null(context$geometry$reason))
    return(out)
  geom <- context$geometry
  transport <- .saraCovarianceTransport(contrast, fit$scales)
  if (fit$row_space == "basis") {
    w <- transport$working
    wnorm <- .saraOlsR02Norm(w)
    V <- fit$row_basis
    vnorm <- .saraOlsR02Norm(V)
    # D63 admission is inherited. Verify the projection and carry its
    # error into the retained contrast, independently of the point estimate.
    projection <- .saraOlsRowProjection(w, fit)
    projection_error <- .saraOlsR02Upper(
      geom$row_error * wnorm + geom$roundoff * vnorm^2 * wnorm +
        transport$error)
    numerator <- .saraOlsR02Upper(.saraOlsR02Norm(w - projection) +
      transport$error + projection_error + geom$roundoff * (wnorm + .saraOlsR02Norm(projection)))
    denominator <- sqrt(sum(w * w)) * (1 - 4 * geom$roundoff) - 2 * transport$error
    if (row$coordinates$uses_affected || length(row$coordinates$excluded) ||
        !is.finite(numerator) || denominator <= 0 ||
        .saraOlsR02Upper(numerator / denominator) > fit$tolerance) {
      out$reason <- "contrast_projection_uncertified"
      return(out)
    }
    transport$working <- projection
    transport$error <- projection_error
  }
  transport$working <- transport$working[fit$retained]
  out$dual <- .saraCovarianceDual(context, transport)
  if (is.null(out$dual))
    out$reason <- "triangular_solution_uncertified"
  out
}

.saraCovarianceMultiply <- function(a, b) {
  product <- function(x, y, direction) {
    m <- x$mantissa * y$mantissa
    .saraOlsParts(m * (1 + sign(m) * direction * 8 * .Machine$double.eps),
                  x$exponent + y$exponent)
  }
  list(center = product(a$center, b$center, 0),
       lower = product(a$lower, if (a$lower$mantissa < 0) b$upper else b$lower, -1),
       upper = product(a$upper, if (a$upper$mantissa < 0) b$lower else b$upper, 1))
}

.saraCovarianceForm <- function(context, left, right, quadratic) {
  if (!is.null(context$geometry$reason))
    return(list(missing = .saraCovarianceMissing(context$geometry$reason,
      switch(context$geometry$reason, no_residual_df = "not_applicable",
             geometry_uncertified = "precision_insufficient", "not_available"))))
  if (is.null(context$sigma2$bounds))
    return(list(missing = context$sigma2))
  if (!isTRUE(left$zero) && is.null(left$dual))
    return(list(missing = .saraCovarianceMissing(left$reason, "precision_insufficient")))
  if (!isTRUE(right$zero) && is.null(right$dual))
    return(list(missing = .saraCovarianceMissing(right$reason, "precision_insufficient")))
  source <- list(geometry = context$geometry$method, residual = context$sigma2$source,
                 triangular = "verified_transpose_solve")
  if (isTRUE(left$zero) || isTRUE(right$zero) ||
      context$sigma2$resolution == "certified_zero")
    return(list(interval = .saraFitMeasurePoint(0), source = source))

  a <- left$dual
  b <- right$dual
  g <- context$geometry
  shift <- a$exponent + b$exponent
  terms <- .saraOlsProductExpansion(.saraOlsParts(a$working, 0),
                                     .saraOlsParts(b$working, 0))
  center <- .saraOlsTermTotal(terms)
  center <- .saraOlsParts(center$mantissa, center$exponent + shift)
  # Include both solve errors, the geometry error of the exact solutions,
  # and the final rounding of the expansion. No sign is inferred from size.
  upper <- .saraOlsR02Upper
  radius <- upper(a$error * b$norm + b$error * a$norm + a$error * b$error +
    g$inverse_gram_error * (a$norm + a$error) * (b$norm + b$error) +
    g$roundoff * a$norm * b$norm)
  if (!is.finite(radius))
    return(list(missing = .saraCovarianceMissing("form_uncertified", "precision_insufficient")))
  lower <- .saraOlsComparisonEndpoint(center, .saraOlsParts(-radius, shift), -1)
  upper <- .saraOlsComparisonEndpoint(center, .saraOlsParts(radius, shift), 1)
  if (quadratic && lower$mantissa < 0)
    lower <- .saraOlsParts(0, 0) # Nonnegativity follows from the quadratic form.
  list(interval = .saraCovarianceMultiply(list(center = center, lower = lower, upper = upper),
                                           context$sigma2$bounds),
       source = source)
}

.saraCovarianceResults <- function(form, quadratic) {
  magnitude <- if (is.null(form$interval)) form$missing else
    .saraCovarianceReport(form$interval, form$source)
  if (!quadratic)
    return(list(covariance = magnitude))
  standard_error <- if (is.null(form$interval) || form$interval$lower$mantissa < 0)
    magnitude else .saraCovarianceReport(.saraFitMeasureRoot(form$interval), form$source)
  list(variance = magnitude, standard_error = standard_error)
}

# Original-coordinate functional queries
# always pass D63 before numerical availability is considered.
.saraCovarianceFunctional <- function(context, contrast, other = NULL) {
  quadratic <- is.null(other)
  if (!identical(context$status, "ok"))
    return(.saraCovarianceResults(list(missing = .saraCovarianceMissing(context$code,
                                                                      context$status)), quadratic))
  left <- .saraCovarianceAdmit(context, contrast)
  right <- if (quadratic) left else .saraCovarianceAdmit(context, other)
  rejected <- if (left$status != "ok") left else if (right$status != "ok") right
  form <- if (!is.null(rejected)) {
    reason <- if (is.null(rejected$reason)) rejected$status else rejected$reason
    list(missing = .saraCovarianceMissing(reason, if (rejected$status == "invalid_input")
      "invalid_input" else "not_available"))
  } else if (isTRUE(left$zero) || isTRUE(right$zero)) {
    list(interval = .saraFitMeasurePoint(0), source = "zero_functional")
  } else .saraCovarianceForm(context, left, right, quadratic)
  c(list(admission = left, other_admission = if (!quadratic) right),
    .saraCovarianceResults(form, quadratic))
}

.saraCovarianceReducedAxis <- function(context, contrast, scales = NULL) {
  if (!is.null(context$geometry$reason))
    return(list())
  if (all(contrast == 0))
    return(list(zero = TRUE))
  transport <- .saraCovarianceTransport(contrast, scales)
  list(dual = .saraCovarianceDual(context, transport),
       reason = "triangular_solution_uncertified")
}

# Reduced contrasts act directly on gamma_J in retained pivot order.
.saraCovarianceReduced <- function(context, contrast, other = NULL) {
  quadratic <- is.null(other)
  form <- if (!identical(context$status, "ok")) {
    list(missing = .saraCovarianceMissing(context$code, context$status))
  } else if (!.saraOlsVector(contrast, context$rank) ||
             (!quadratic && !.saraOlsVector(other, context$rank))) {
    list(missing = .saraCovarianceMissing("invalid_contrast", "invalid_input"))
  } else {
    left <- .saraCovarianceReducedAxis(context, contrast)
    right <- if (quadratic) left else .saraCovarianceReducedAxis(context, other)
    .saraCovarianceForm(context, left, right, quadratic)
  }
  c(list(type = "reduced_particular_solution", coordinates = "normalized",
         retained = context$retained), .saraCovarianceResults(form, quadratic))
}

.saraCovarianceMatrix <- function(context, coordinates) {
  r <- context$rank
  J <- context$retained
  labels <- context$column_names[J]
  cells <- matrix(vector("list", as.double(r) * r), r, r, dimnames = list(labels, labels))
  se <- setNames(vector("list", r), labels)
  scales <- if (coordinates == "original_units") lapply(context$scales, "[", J)
  axes <- lapply(seq_len(r), function(j)
    .saraCovarianceReducedAxis(context, replace(numeric(r), j, 1), scales))
  for (j in seq_len(r)) {
    for (i in seq_len(j)) {
      diagonal <- i == j
      result <- .saraCovarianceResults(.saraCovarianceForm(context, axes[[i]], axes[[j]], diagonal),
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
