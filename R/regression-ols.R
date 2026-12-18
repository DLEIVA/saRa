# Internal OLS fit on the supplied design. Column positions and row IDs are
# always those of the caller unless a component explicitly uses pivot order.
.saraRegressionFit <- function(X, y, original_id,
                               r02_byte_budget = 0,
                               residual_byte_budget = 0) {
  if (missing(X) || !is.matrix(X) || !identical(class(X), c("matrix", "array")) ||
      !typeof(X) %in% c("integer", "double") || any(!is.finite(X)))
    return(.saraRegressionInvalid("invalid_design", "X"))
  if (missing(y) || !.saraRegressionVector(y, c("integer", "double")) ||
      any(!is.finite(y)))
    return(.saraRegressionInvalid("invalid_response", "y"))
  if (missing(original_id) || !.saraRegressionIds(original_id))
    return(.saraRegressionInvalid("invalid_ids", "original_id"))

  n <- nrow(X)
  p <- ncol(X)
  if (length(y) != n)
    return(.saraRegressionInvalid("dimension_mismatch", "y"))
  if (length(original_id) != n)
    return(.saraRegressionInvalid("dimension_mismatch", "original_id"))

  result <- list(n = n, p = p, original_id = unname(original_id), y = as.double(y),
                 column_names = colnames(X), tolerance = 1e-7)
  if (n == 0L) {
    return(c(list(status = "empty_sample", code = "empty_sample"), result, list(
      rank = 0L, df_residual = 0L, fitted = numeric(), residuals = numeric(),
      rss = NA_real_, sigma2 = NA_real_, inference_basis = list(status = "no_fit")
    )))
  }

  normalized <- .saraOlsNormalize(X)
  geometry <- tryCatch(.saraOlsGeometry(normalized, result$tolerance), error = identity)
  if (inherits(geometry, "error")) {
    return(c(list(status = "numerical_failure", code = "qr_geometry_failure",
                  detail = conditionMessage(geometry)), result))
  }

  projection <- tryCatch(.saraOlsProject(geometry, result$y), error = identity)
  if (inherits(projection, "error")) {
    return(c(list(status = "numerical_failure", code = "qr_projection_failure",
                  detail = conditionMessage(projection)), result))
  }

  fitted <- projection$fitted
  residuals <- projection$residuals
  exponent <- projection$exponent
  r <- geometry$rank
  df <- n - r
  lost <- union(projection$scaling_loss, projection$reconstruction_loss)
  recovered <- integer()
  if (length(projection$scaling_loss) && r < n) {
    # A row zero on the retained design has exactly zero fitted value.
    # Its original residual can be kept even outside the working scale.
    scaling_loss <- projection$scaling_loss
    retained_design <- X[scaling_loss, geometry$retained, drop = FALSE]
    recovered <- scaling_loss[rowSums(retained_design != 0) == 0L]
    lost <- setdiff(lost, recovered)
  }
  response_reason <- if (any(lost %in% projection$reconstruction_loss))
    "response_transform_loss" else "response_scaling_loss"
  sumsq <- .saraOlsSumSquares(projection$residual_coordinates)
  rss_parts <- .saraOlsBinary(sumsq$scale)
  rss_exponent <- 2 * (rss_parts$exponent + exponent)
  rss_mantissa <- sumsq$sum * rss_parts$mantissa^2
  rss <- .saraOlsRestore(rss_mantissa, rss_exponent)
  sigma2 <- if (df > 0L) .saraOlsRestore(rss_mantissa / df, rss_exponent) else
    list(value = NA_real_, status = "not_available", reason = "no_residual_df")

  common_scale <- max(abs(projection$y), abs(fitted), sumsq$scale)
  if (common_scale == 0)
    common_scale <- 1
  working_y <- projection$y / common_scale
  working_fit <- fitted / common_scale
  denominator <- .saraOlsNorm(working_y) + .saraOlsNorm(working_fit)
  exact_zero <- sumsq$scale == 0
  backward_error <- if (denominator == 0) 0 else
    ((sumsq$scale / common_scale) * sqrt(sumsq$sum)) / denominator
  if (exact_zero && length(recovered)) {
    # Downscaling by at most 2^123 only loses bits on tiny inputs.
    # If the working residual norm vanished, their positive RSS is too
    # small even for a subnormal double, before or after division by df.
    exact_zero <- FALSE
    rss <- sigma2 <- list(value = NA_real_, status = "out_of_range", reason = "underflow")
  } else if (exact_zero && r < n && length(lost)) {
    exact_zero <- NA
    backward_error <- NA_real_
    rss <- sigma2 <- list(value = NA_real_, status = "not_available", reason = response_reason)
  }
  perfect_tolerance <- 32 * .Machine$double.eps * max(1L, n, r)

  fitted_out <- .saraOlsRestore(fitted, exponent)
  residuals_out <- .saraOlsRestore(residuals, exponent)
  # Preserve the input exactly in the two cases with algebraic projections.
  if (r == 0L)
    residuals_out$value <- result$y
  if (r == n)
    fitted_out$value <- result$y
  fitted_out$value[recovered] <- 0
  residuals_out$value[recovered] <- result$y[recovered]
  fitted_out$status[recovered] <- residuals_out$status[recovered] <- "ok"
  fitted_out$reason[recovered] <- residuals_out$reason[recovered] <- NA_character_
  # A row erased by rescaling cannot have two known zero components if
  # its original response was nonzero.
  unresolved <- lost[r < n & fitted[lost] == 0 & residuals[lost] == 0]
  fitted_out$value[unresolved] <- residuals_out$value[unresolved] <- NA_real_
  fitted_out$status[unresolved] <- residuals_out$status[unresolved] <- "not_available"
  fitted_out$reason[unresolved] <- residuals_out$reason[unresolved] <- response_reason

  retained <- geometry$retained
  normalization_risk <- integer()
  partial <- NULL
  response_risk <- rep(FALSE, r)
  affected_rows <- rep(FALSE, n)
  affected_columns <- integer()
  if (any(normalized$loss) || length(lost)) {
    support <- X[, retained, drop = FALSE] != 0
    normalization_risk <- which(normalized$loss[retained] > 0L)
    response_support <- .saraOlsSupportLoss(support, rows = lost)
    response_risk <- response_support$columns
    original_risk <- .saraOlsSupportLoss(support, columns = normalization_risk)
    affected_rows <- original_risk$rows | response_support$rows
    affected_columns <- if (geometry$row_space == "basis" && any(normalized$loss))
      which(.saraOlsSupportLoss(X != 0, columns = which(normalized$loss > 0L))$columns) else integer()
    isolated <- colSums(support & rowSums(support) > 1L) == 0L
    columns <- retained[isolated & !response_risk]
    if (length(columns) && length(columns) < r) {
      rows <- which(rowSums(X[, columns, drop = FALSE] != 0) > 0L)
      scales <- lapply(normalized[c("max_abs", "l2")], "[", columns)
      partial <- .saraOlsResolveDisjoint(X[rows, columns, drop = FALSE],
        list(retained = seq_along(columns)), scales, result$y[rows],
        length(rows) - length(columns))
      partial$columns <- columns
      partial$rows <- rows
    }
  }
  gamma <- numeric(p)
  gamma_exponent <- exponent
  solve_error <- NULL
  solve_scaling_loss <- integer()
  if (r > 0L) {
    rhs <- projection$effects[seq_len(r)]
    # Leave additional headroom for the triangular solve without rescaling
    # the projection or its residual coordinates.
    shift <- max(0, .saraOlsBinary(max(abs(rhs)))$exponent - 900)
    rhs_scaled <- rhs / 2^shift
    solve_scaling_loss <- retained[rhs_scaled * 2^shift != rhs]
    if (length(solve_scaling_loss)) {
      unscaled <- tryCatch(backsolve(geometry$triangular, rhs), error = identity)
      if (is.numeric(unscaled) && all(is.finite(unscaled))) {
        rhs_scaled <- rhs
        shift <- 0
        solve_scaling_loss <- integer()
      }
    }
    gamma_exponent <- exponent + shift
    solution <- tryCatch(backsolve(geometry$triangular, rhs_scaled), error = identity)
    if (inherits(solution, "error")) {
      solve_error <- conditionMessage(solution)
      gamma[retained] <- NA_real_
    } else {
      gamma[retained] <- solution
    }
  }
  gamma_out <- .saraOlsRestore(gamma, gamma_exponent)
  numerator <- .saraOlsBinary(gamma)
  max_abs <- .saraOlsBinary(normalized$max_abs)
  beta <- .saraOlsRestore((numerator$mantissa / max_abs$mantissa) / normalized$l2,
                          numerator$exponent + gamma_exponent - max_abs$exponent)
  # A missing right-hand coordinate can affect its own solution and
  # earlier connected positions in the upper triangular system.
  affected <- retained %in% solve_scaling_loss
  if (any(affected)) {
    for (j in rev(seq_len(r))) {
      if (affected[j]) {
        earlier <- seq_len(j - 1L)
        affected[earlier] <- affected[earlier] | geometry$triangular[earlier, j] != 0
      }
    }
  }
  reference_loss <- retained[affected | response_risk]
  gamma_out$value[reference_loss] <- beta$value[reference_loss] <- NA_real_
  gamma_out$status[reference_loss] <- beta$status[reference_loss] <- "not_available"
  gamma_out$reason[reference_loss] <- beta$reason[reference_loss] <-
    ifelse(reference_loss %in% retained[response_risk], response_reason, "solve_scaling_loss")

  check <- .saraOlsCheckResolution(X, normalized, geometry, projection, gamma,
                                   gamma_exponent, lost, sumsq, solve_scaling_loss)
  recovered_fit <- NULL
  if ((check$refine || length(normalization_risk)) &&
      !length(lost) && !length(solve_scaling_loss)) {
    recovered_fit <- .saraOlsResolveDisjoint(X, geometry, normalized, result$y, df)
  }
  if (is.null(recovered_fit) && r > 0L && !any(normalized$loss) &&
      !length(lost) && !length(projection$scaling_loss) && !length(solve_scaling_loss) &&
      is.null(solve_error) && is.finite(check$projector_bound) && all(is.finite(gamma)) &&
      (check$rss || any(check$gamma) || any(check$fitted | check$residuals))) {
    original <- .saraOlsParts((numerator$mantissa / max_abs$mantissa) / normalized$l2,
                              numerator$exponent + gamma_exponent - max_abs$exponent)
    sigma_previous <- .saraOlsMarkUnresolved(sigma2, check$rss && df > 0L)
    recovered_fit <- .saraOlsCertifyProjection(X, retained, result$y, normalized, df,
                                               original, check$gamma_error, sigma_previous)
  }
  resolved_rss <- recovered_fit$rss_parts
  gamma_parts <- recovered_fit$gamma_parts
  if (!is.null(recovered_fit)) {
    fitted_out <- recovered_fit$fitted
    residuals_out <- recovered_fit$residuals
    gamma_out <- recovered_fit$gamma
    beta <- recovered_fit$beta
    rss <- recovered_fit$rss
    sigma2 <- recovered_fit$sigma2
    exact_zero <- recovered_fit$rss_parts$mantissa == 0
    backward_error <- recovered_fit$backward_error
    check$zero_fitted <- recovered_fit$zero_fitted
    check$zero_residuals <- recovered_fit$zero_residuals
    check$zero_gamma <- recovered_fit$zero_gamma
    check$gamma_error <- recovered_fit$gamma_error
  } else {
    if (!all(result$y == 0)) {
      if (length(normalization_risk))
        check$gamma[retained[original_risk$columns]] <- TRUE
      check$fitted <- check$fitted | (affected_rows & !check$structural)
      check$residuals <- check$residuals | (affected_rows & !check$structural)
      check$rss <- check$rss || (df > 0L && any(affected_rows & !check$structural))
    }
    fitted_out <- .saraOlsKnownRows(fitted_out, check$structural,
                                    ifelse(check$whole, result$y, 0))
    residuals_out <- .saraOlsKnownRows(residuals_out, check$structural,
                                       ifelse(check$outside, result$y, 0))
    fitted_out <- .saraOlsMarkUnresolved(fitted_out, check$fitted)
    residuals_out <- .saraOlsMarkUnresolved(residuals_out, check$residuals)
    gamma_out <- .saraOlsMarkUnresolved(gamma_out, check$gamma)
    beta <- .saraOlsMarkUnresolved(beta, check$gamma)
    if (check$zero_rss) {
      resolved_rss <- .saraOlsParts(0, 0)
      rss <- .saraOlsRestore(0, 0)
      if (df > 0L)
        sigma2 <- rss
      exact_zero <- TRUE
      backward_error <- 0
    } else if (check$rss) {
      rss <- .saraOlsMarkUnresolved(rss, TRUE)
      sigma2 <- .saraOlsMarkUnresolved(sigma2, df > 0L)
      exact_zero <- if (any(check$outside & result$y != 0)) FALSE else NA
    } else if (isTRUE(exact_zero)) {
      exact_zero <- NA
    }
    if (!is.null(partial)) {
      cols <- partial$columns
      rows <- partial$rows
      gamma_out <- .saraOlsReplaceResult(gamma_out, cols, partial$gamma)
      beta <- .saraOlsReplaceResult(beta, cols, partial$beta)
      fitted_out <- .saraOlsReplaceResult(fitted_out, rows, partial$fitted)
      residuals_out <- .saraOlsReplaceResult(residuals_out, rows, partial$residuals)
      check$zero_fitted[rows] <- partial$zero_fitted
      check$zero_residuals[rows] <- partial$zero_residuals
      check$zero_gamma[cols] <- partial$zero_gamma
      gamma_parts <- .saraOlsParts(replace(gamma, !is.finite(gamma), 0), gamma_exponent)
      gamma_parts$mantissa[cols] <- partial$gamma_parts$mantissa
      gamma_parts$exponent[cols] <- partial$gamma_parts$exponent
      check$gamma_error$mantissa[cols] <- partial$gamma_error$mantissa
      check$gamma_error$exponent[cols] <- partial$gamma_error$exponent
    }
  }

  # Quantization is separate from the QR amplitude test. Near either
  # binary64 limit compare the original energy against each lattice.
  if (df > 0L && identical(exact_zero, FALSE) &&
      (rss$status %in% c("ok", "out_of_range") || sigma2$status == "ok") &&
      (rss$status == "out_of_range" || sigma2$status == "out_of_range" ||
       isTRUE(sigma2$value <= 2 * .Machine$double.xmin) ||
       isTRUE(rss$value >= .Machine$double.xmax / 2))) {
    energy <- recovered_fit$energy
    if (is.null(energy) && all(check$structural)) {
      e <- .saraOlsParts(result$y[check$outside], 0)
      energy <- list(top = .saraOlsProductExpansion(e, e), bottom = .saraOlsParts(1, 0))
    }
    if (is.null(energy) && !length(lost) &&
        (!length(normalization_risk) || !is.null(recovered_fit)))
      energy <- .saraOlsDisjointEnergy(X[, retained, drop = FALSE], result$y)
    center <- .saraOlsParts(rss_mantissa, rss_exponent)
    rss <- .saraOlsBoundary(energy, 1, rss, center, check$relative_residual_bound)
    sigma2 <- .saraOlsBoundary(energy, df, sigma2, center, check$relative_residual_bound)
  }
  if (isTRUE(exact_zero))
    check$relative_residual_bound <- 0

  inference_status <- if (df == 0L) "no_residual_df" else
    if (is.na(exact_zero) || sigma2$status == "precision_insufficient") "precision_loss" else
      if (sigma2$status != "ok") "variance_out_of_range" else
        if (exact_zero) "zero_residual_variance" else
          if (backward_error <= perfect_tolerance) "near_perfect" else "available"

  unavailable_block <- integer()
  if (geometry$row_space == "basis" && (length(lost) || any(normalized$loss))) {
    blocked <- which(gamma_out$status == "precision_insufficient" |
                      gamma_out$reason %in% c("response_scaling_loss", "response_transform_loss"))
    unavailable_block <- which(.saraOlsSupportLoss(X != 0, columns = blocked)$columns)
  }

  # A separate block with a certified zero solution cannot receive
  # leakage from another block. Check both X and the retained rows of R.
  zero_block <- integer()
  alias_column <- NULL
  if (geometry$row_space == "basis") {
    certified <- check$zero_gamma[retained] & gamma_out$status[retained] == "ok"
    if (!all(certified) && (any(certified) || any(result$y == 0))) {
      B <- geometry$retained_rows[, order(geometry$pivot), drop = FALSE]
      support <- rbind(X != 0, B != 0)
      active <- retained[!certified]
      connected <- .saraOlsSupportLoss(support, columns = active)$columns
      # In a block with no response the exact projection is zero even
      # when the global QR budget cannot resolve its own coefficients.
      if (any(result$y == 0))
        connected <- connected & .saraOlsSupportLoss(support, rows = which(result$y != 0))$columns
      zero_block <- which(!connected)
    }
    # Keep one extra column only for the bounded null-vector refinement.
    if (p == r + 1L && r <= 4L && !any(normalized$loss) && !length(lost) &&
        !length(projection$scaling_loss) && !length(solve_scaling_loss) &&
        is.finite(check$projector_bound) && (!is.null(recovered_fit$beta_certificate) ||
          sum(rowSums(X != 0) > 0L) == r))
      alias_column <- unname(X[, geometry$discarded])
  }

  geometry$diagnostics$normalization_loss <- normalized$loss
  geometry$diagnostics$response_scaling_loss <- projection$scaling_loss
  geometry$diagnostics$response_transform_loss <- projection$reconstruction_loss
  geometry$diagnostics$response_residual_recovered <- recovered
  geometry$diagnostics$solve_scaling_loss <- solve_scaling_loss
  geometry$diagnostics["triangular_solve_error"] <- list(solve_error)
  geometry$diagnostics$relative_reconstruction_error <-
    if (denominator == 0) 0 else
      .saraOlsNorm((working_fit + residuals / common_scale) - working_y) / denominator
  fit <- c(list(status = "ok", code = "ok"), result, geometry, list(
    scales = list(max_abs = normalized$max_abs, l2 = normalized$l2),
    null_columns = normalized$null,
    reference_alias = seq_len(p) %in% geometry$discarded,
    identifiable = .saraOlsIdentify(geometry, p, result$tolerance),
    identification_status = "evaluated",
    gamma = gamma_out$value, beta_reference = beta$value,
    fitted = fitted_out$value, residuals = residuals_out$value, rss = rss$value,
    df_residual = df, sigma2 = sigma2$value,
    availability = list(gamma = gamma_out[c("status", "reason")],
                        beta_reference = beta[c("status", "reason")],
                        fitted = fitted_out[c("status", "reason")],
                        residuals = residuals_out[c("status", "reason")],
                        rss = rss[c("status", "reason")],
                        sigma2 = sigma2[c("status", "reason")]),
    inference_basis = list(
      status = inference_status, df_residual = df, sigma2 = sigma2$value,
      response_constant = all(result$y == result$y[1L]), residual_zero = exact_zero,
      practically_perfect = backward_error <= perfect_tolerance,
      backward_error = backward_error, tolerance = perfect_tolerance
    ),
    resolution = list(
      method = if (!is.null(recovered_fit$beta_certificate)) "exact_projection" else
        if (!is.null(recovered_fit)) "disjoint_support" else
        if (!is.null(partial)) "isolated_columns" else "qr",
      gamma = .saraOlsResolutionState(gamma_out, check$zero_gamma),
      beta_reference = .saraOlsResolutionState(beta, check$zero_gamma),
      fitted = .saraOlsResolutionState(fitted_out, check$zero_fitted),
      residuals = .saraOlsResolutionState(residuals_out, check$zero_residuals),
      rss = .saraOlsResolutionState(rss, isTRUE(exact_zero)),
      sigma2 = .saraOlsResolutionState(sigma2, isTRUE(exact_zero) && df > 0L),
      qr_effects_available = check$qr_effects_available,
      dual_effects = check$dual_effects,
      gamma_error = check$gamma_error,
      zero_response = all(result$y == 0), zero_query_block = zero_block,
      normalization_query_loss = affected_columns,
      unavailable_query_block = unavailable_block,
      normalization_geometry_loss = length(normalization_risk) > 0L && r < n,
      row_projection_bound = check$row_projection_bound,
      relative_residual_bound = check$relative_residual_bound
    ),
    scaled = list(response_exponent = exponent, gamma_exponent = gamma_exponent, gamma = gamma,
                  effects = projection$effects, residuals = residuals,
                  rss_scale = sumsq$scale, rss_sumsq = sumsq$sum,
                  gamma_parts = gamma_parts, beta_certificate = recovered_fit$beta_certificate,
                  alias_column = alias_column,
                  rss_parts = resolved_rss,
                  residual_parts = recovered_fit$residual_parts),
    comparison_basis = list(
      design = unname(X[, retained, drop = FALSE]),
      # Bind discarded columns to the original fit as well.
      # Membership in the retained column space is not sufficient
      # to establish identity for hierarchical contributions.
      discarded_design = if (length(geometry$discarded))
        unname(X[, geometry$discarded, drop = FALSE]) else NULL,
      projector_bound = check$projector_bound)
  ))

  if (.saraOlsSize(residual_byte_budget) && residual_byte_budget > 0 &&
      identical(fit$resolution$method, "qr") && r > 0L && df > 0L &&
      any(c(residuals_out$status, rss$status, sigma2$status) == "precision_insufficient")) {
    # The unmasked solve is a proposal even when individual coefficients
    # are unavailable. Convert from the original scaled parts once.
    proposal <- .saraOlsRestore((numerator$mantissa[retained] / max_abs$mantissa[retained]) /
                                  normalized$l2[retained],
                                numerator$exponent[retained] + gamma_exponent -
                                  max_abs$exponent[retained])
    if (all(proposal$status == "ok"))
      fit <- .saraOlsRecoverResiduals(fit, X[, retained, drop = FALSE],
                                     proposal$value, residual_byte_budget)
  }

  # R02 remains opt-in until the builder budget
  # and full numerical safeguards are validated.
  if (is.numeric(r02_byte_budget) &&
      length(r02_byte_budget) == 1L &&
      is.finite(r02_byte_budget) &&
      r02_byte_budget > 0) {

    bound <- tryCatch(
      .saraOlsR02Bind(
        fit, X,
        byte_budget = min(
          r02_byte_budget, 32 * 1024^2
        )
      ),
      error = function(e) NULL
    )

    if (!is.null(bound))
      fit$r02_bound <- bound
  }

  fit
}

.saraOlsReplaceResult <- function(result, positions, replacement) {
  for (field in names(result))
    result[[field]][positions] <- replacement[[field]]
  result
}

.saraOlsSupportLoss <- function(support, columns = integer(), rows = integer()) {
  affected <- seq_len(nrow(support)) %in% rows
  connected <- seq_len(ncol(support)) %in% columns
  repeat {
    next_rows <- affected | rowSums(support[, connected, drop = FALSE]) > 0L
    next_columns <- connected | colSums(support[next_rows, , drop = FALSE]) > 0L
    if (identical(next_columns, connected))
      return(list(columns = connected, rows = next_rows))
    affected <- next_rows
    connected <- next_columns
  }
}

.saraOlsMarkUnresolved <- function(result, unresolved) {
  affected <- unresolved & result$status != "not_available"
  result$value[affected] <- NA_real_
  result$status[affected] <- result$reason[affected] <- "precision_insufficient"
  result
}

.saraOlsKnownRows <- function(result, known, value) {
  result$value[known] <- value[known]
  result$status[known] <- "ok"
  result$reason[known] <- NA_character_
  result
}

.saraOlsResolutionState <- function(result, zero) {
  state <- rep("resolved", length(result$status))
  state[result$status == "ok" & zero] <- "certified_zero"
  state[result$status == "not_available" | result$status == "precision_insufficient" |
          result$reason %in% "arithmetic_failure"] <- "precision_insufficient"
  state[result$reason %in% "no_residual_df"] <- "not_applicable"
  state
}

.saraOlsNormalize <- function(X) {
  p <- ncol(X)
  Z <- matrix(0, nrow(X), p)
  max_abs <- l2 <- rep(1, p)
  null <- logical(p)
  loss <- integer(p)
  for (j in seq_len(p)) {
    x <- X[, j]
    peak <- max(abs(as.double(x)))
    null[j] <- peak == 0
    if (!null[j]) {
      scaled <- x / peak
      max_abs[j] <- peak
      l2[j] <- sqrt(sum(scaled^2))
      Z[, j] <- scaled / l2[j]
      # Check the two divisions separately for components in the subnormal range.
      tiny <- x != 0 & abs(Z[, j]) < .Machine$double.xmin
      if (any(tiny)) {
        before <- which(tiny & abs(scaled) < .Machine$double.xmin)
        after <- which(tiny)
        lost <- logical(length(x))
        lost[before] <- .saraOlsDivisionLoss(x[before], scaled[before], peak)
        lost[after] <- lost[after] | .saraOlsDivisionLoss(scaled[after], Z[after, j], l2[j])
        loss[j] <- sum(lost)
      }
    }
  }
  list(Z = Z, max_abs = max_abs, l2 = l2, null = null, loss = loss)
}

.saraOlsDivisionLoss <- function(original, quotient, divisor) {
  vapply(seq_along(original), function(i) {
    left <- .saraOlsBinary(original[i])
    right <- .saraOlsProductTerms(.saraOlsBinary(-quotient[i]), .saraOlsBinary(divisor))
    .saraOlsSumBinary(c(left$mantissa, right$mantissa),
                     c(left$exponent, right$exponent))$mantissa != 0
  }, logical(1L))
}

.saraOlsGeometry <- function(normalized, tolerance) {
  Z <- normalized$Z
  p <- ncol(Z)
  k <- min(dim(Z))
  decomposition <- NULL
  pivot <- seq_len(p)
  relative <- numeric(k)
  tail_norm <- 0
  retained_rows <- matrix(numeric(), 0L, p)
  if (any(!normalized$null)) {
    decomposition <- qr(Z, LAPACK = TRUE)
    pivot <- decomposition$pivot
    R <- qr.R(decomposition)
    diagonal <- abs(diag(R))
    if (any(!is.finite(diagonal)) || diagonal[1L] == 0)
      stop("Invalid pivoted QR diagonal")
    relative <- diagonal / diagonal[1L]
    rejected <- which(relative <= tolerance)
    r <- if (length(rejected)) rejected[1L] - 1L else k
    retained_rows <- R[seq_len(r), , drop = FALSE]
    tail_norm <- .saraOlsNorm(R[-seq_len(r), , drop = FALSE])
  }
  r <- nrow(retained_rows)
  keep <- seq_len(r)
  triangular <- retained_rows[, keep, drop = FALSE]
  condition <- if (r) rcond(triangular, triangular = TRUE) else NA_real_

  row_basis <- NULL
  orthogonal_error <- span_error <- 0
  if (r < p || r == 0L)
    row_basis <- matrix(0, p, r)
  if (r > 0L && r < p) {
    rows_in_order <- t(retained_rows[, order(pivot), drop = FALSE])
    # Exactly r independent rows by construction. The QR here builds a basis
    # for them and does not choose a second effective rank.
    row_basis <- qr.Q(qr(rows_in_order, LAPACK = TRUE))
    orthogonal_error <- .saraOlsNorm(crossprod(row_basis) - diag(r))
    span_error <- .saraOlsNorm(rows_in_order - row_basis %*%
                               crossprod(row_basis, rows_in_order)) /
      .saraOlsNorm(rows_in_order)
    check_tolerance <- 32 * .Machine$double.eps * max(p, r)
    if (!all(is.finite(c(orthogonal_error, span_error))) ||
        max(orthogonal_error, span_error) > check_tolerance)
      stop("Could not certify the effective row basis")
  }

  list(rank = r, pivot = pivot, retained = pivot[keep],
       discarded = pivot[seq_len(p) > r],
       qr = decomposition, triangular = triangular, retained_rows = retained_rows,
       row_basis = row_basis,
       row_space = if (r == 0L) "zero" else if (r == p) "full" else "basis",
       diagnostics = list(relative_diagonal = relative, rank_margin = relative - tolerance,
                          nonprefix_pivots = which(seq_len(k) > r & relative > tolerance),
                          discarded_r_norm = tail_norm, reciprocal_condition = condition,
                          row_orthogonality_error = orthogonal_error,
                          row_span_relative_error = span_error))
}

.saraOlsProject <- function(geometry, y) {
  n <- length(y)
  r <- geometry$rank
  if (r == 0L)
    return(list(y = y, exponent = 0, scaling_loss = integer(), reconstruction_loss = integer(),
                effects = numeric(),
                fitted = numeric(n), residuals = y, residual_coordinates = y))

  # Keep the working response within a comfortable range for Householder
  # updates. The shift is a power of two and does not center the response.
  peak <- .saraOlsBinary(max(abs(y)))$exponent
  exponent <- peak - max(-900, min(900, peak))
  working <- y / 2^exponent
  scaling_loss <- which(working * 2^exponent != y)
  if (length(scaling_loss)) {
    # The unscaled reflectors can preserve a small component alongside a
    # large one when their intermediate updates remain representable.
    unscaled <- tryCatch(.saraOlsApplyQr(geometry, y, 0, integer()), error = identity)
    if (!inherits(unscaled, "error"))
      return(unscaled)
  }
  .saraOlsApplyQr(geometry, working, exponent, scaling_loss)
}

.saraOlsApplyQr <- function(geometry, working, exponent, scaling_loss) {
  n <- length(working)
  r <- geometry$rank
  effects <- drop(qr.qty(geometry$qr, working))
  if (any(!is.finite(effects)))
    stop("Non-finite transformed response")
  if (r == n) {
    reconstructed <- drop(qr.qy(geometry$qr, effects))
    lost <- which(working != 0 & (reconstructed == 0 | !is.finite(reconstructed)))
    return(list(y = working, exponent = exponent, scaling_loss = scaling_loss, effects = effects,
                reconstruction_loss = lost, fitted = working, residuals = numeric(n),
                residual_coordinates = numeric()))
  }

  keep <- seq_len(r)
  projection <- effects
  projection[-keep] <- 0
  complement <- effects
  complement[keep] <- 0
  fitted <- drop(qr.qy(geometry$qr, projection))
  residuals <- drop(qr.qy(geometry$qr, complement))
  if (any(!is.finite(fitted)) || any(!is.finite(residuals)))
    stop("Non-finite effective projection")
  lost <- which(working != 0 & fitted == 0 & residuals == 0)
  list(y = working, exponent = exponent, scaling_loss = scaling_loss, effects = effects,
       reconstruction_loss = lost,
       fitted = fitted, residuals = residuals, residual_coordinates = effects[-keep])
}

.saraOlsSumSquares <- function(x) {
  peak <- if (length(x)) max(abs(x)) else 0
  list(scale = peak, sum = if (peak == 0) 0 else sum((x / peak)^2))
}

.saraOlsNorm <- function(x) {
  ss <- .saraOlsSumSquares(x)
  ss$scale * sqrt(ss$sum)
}

# For disjoint supports RSS = y'y - sum_j (x_j'y)^2 / (x_j'x_j).
# Use this more expensive identity only at representation boundaries.
.saraOlsDisjointEnergy <- function(A, y) {
  if (any(rowSums(A != 0) > 1L))
    return(NULL)
  response <- .saraOlsParts(y, 0)
  top <- .saraOlsProductExpansion(response, response)
  bottom <- .saraOlsParts(1, 0)
  for (j in seq_len(ncol(A))) {
    at <- which(A[, j] != 0)
    x <- .saraOlsParts(A[at, j], 0)
    s <- .saraOlsProductExpansion(x, lapply(response, "[", at))
    if (!length(s$mantissa))
      next
    d <- .saraOlsProductExpansion(x, x)
    left <- .saraOlsMultiplyExpansions(top, d)
    right <- .saraOlsMultiplyExpansions(.saraOlsMultiplyExpansions(s, s), bottom)
    top <- .saraOlsCompactExpansion(c(left$mantissa, -right$mantissa),
                                    c(left$exponent, right$exponent))
    bottom <- .saraOlsMultiplyExpansions(bottom, d)
  }
  list(top = top, bottom = bottom)
}

.saraOlsBoundary <- function(energy, divisor, result, center, radius) {
  if (is.null(energy)) {
    # Without exact terms, require agreement of the two ends on range
    # and on the quantized value when subnormal.
    endpoints <- .saraOlsRestore(center$mantissa / divisor * (1 + c(-1, 1) * radius)^2,
                                 center$exponent)
    ambiguous <- any(endpoints$status != result$status) ||
      (result$status == "ok" && result$value <= .Machine$double.xmin &&
         any(endpoints$value != result$value))
    return(.saraOlsMarkUnresolved(result, ambiguous))
  }
  bottom <- .saraOlsMultiplyExpansions(energy$bottom, .saraOlsParts(divisor, 0))
  top <- .saraOlsTermTotal(energy$top)
  den <- .saraOlsTermTotal(bottom)
  estimate <- .saraOlsParts(top$mantissa / den$mantissa, top$exponent - den$exponent)
  # Use the estimate only to locate a neighbouring cell. Determine
  # the side of every midpoint by exact cross multiplication.
  side <- function(limit) {
    rhs <- .saraOlsMultiplyExpansions(bottom, limit)
    .saraOlsSumBinary(c(energy$top$mantissa, -rhs$mantissa),
                      c(energy$top$exponent, rhs$exponent))$mantissa
  }
  if (estimate$exponent >= 1023) {
    if (side(list(mantissa = c(1, -1), exponent = c(1024, 970))) >= 0)
      return(list(value = NA_real_, status = "out_of_range", reason = "overflow"))
    if (estimate$exponent > 1023)
      return(.saraOlsRestore(.Machine$double.xmax, 0))
  }
  if (estimate$exponent <= -1022 && side(.saraOlsParts(1, -1022)) < 0) {
    k <- min(2^52 - 1, floor(estimate$mantissa * 2^(estimate$exponent + 1074)))
    while (k > 0 && side(.saraOlsParts(k, -1074)) < 0)
      k <- k - 1
    while (k < 2^52 - 1 && side(.saraOlsParts(k + 1, -1074)) >= 0)
      k <- k + 1
    direction <- side(.saraOlsParts(k + 0.5, -1074))
    rounded <- k + (direction > 0 || (direction == 0 && k %% 2 == 1))
    if (!rounded)
      return(list(value = NA_real_, status = "out_of_range", reason = "underflow"))
    return(.saraOlsRestore(rounded, -1074))
  }
  .saraOlsRestore(estimate$mantissa, estimate$exponent)
}

# Decompose into a bounded signed mantissa and its power of two. log2 can
# round the exponent of the largest double up to 1024.
.saraOlsBinary <- function(x) {
  exponent <- numeric(length(x))
  finite <- is.finite(x) & x != 0
  exponent[finite] <- pmin(1023, floor(log2(abs(x[finite]))))
  list(mantissa = x / 2^exponent, exponent = exponent)
}

.saraOlsRestore <- function(mantissa, exponent) {
  exponent <- rep_len(exponent, length(mantissa))
  exponent[which(mantissa == 0)] <- 0
  bounded <- pmax(-1022, pmin(1023, exponent))
  value <- mantissa * 2^(exponent - bounded) * 2^bounded
  reason <- rep(NA_character_, length(value))
  reason[is.infinite(value) & is.finite(mantissa)] <- "overflow"
  reason[!is.finite(mantissa)] <- "arithmetic_failure"
  reason[which(value == 0 & mantissa != 0)] <- "underflow"
  unavailable <- !is.na(reason)
  value[unavailable] <- NA_real_
  status <- rep("ok", length(value))
  status[unavailable] <- "out_of_range"
  list(value = value, status = status, reason = reason)
}

# A posteriori verification in units of the working response. The retained
# columns determine the exact target; U and T only bound distance to it.
.saraOlsCheckResolution <- function(X, normalized, geometry, projection, gamma,
                                    gamma_exponent, lost, sumsq, solve_scaling_loss) {
  n <- nrow(X)
  r <- geometry$rank
  retained <- geometry$retained
  y <- projection$y
  design <- X[, retained, drop = FALSE]
  support <- design != 0
  row_support <- rowSums(support)
  outside <- row_support == 0L
  whole <- r == n | (!outside & sum(!outside) == r)
  singleton <- colSums(support) == 1L
  whole <- whole | rowSums(support[, singleton, drop = FALSE]) > 0L
  if (r < n)
    whole[lost] <- FALSE
  zero_y <- all(y == 0) && !length(lost) && !length(projection$scaling_loss)
  structural <- r == n | ((outside | whole | zero_y) & !(seq_len(n) %in% lost))
  result <- list(gamma = rep(FALSE, ncol(X)), fitted = rep(FALSE, n),
                 residuals = rep(FALSE, n), rss = FALSE,
                 structural = structural, whole = whole, outside = outside,
                 zero_fitted = structural & (outside | zero_y | y == 0),
                 zero_residuals = structural & (whole | zero_y | y == 0),
                 zero_gamma = !(seq_len(ncol(X)) %in% retained) | zero_y,
                 qr_effects_available = TRUE, relative_residual_bound = 0, projector_bound = 0,
                 refine = FALSE, row_projection_bound = 0, dual_effects = integer(),
                 gamma_error = .saraOlsBinary(numeric(ncol(X))))
  result$zero_residuals[projection$scaling_loss[!whole[projection$scaling_loss]]] <- FALSE
  result$zero_fitted[projection$scaling_loss] <- outside[projection$scaling_loss]
  result$zero_rss <- all(result$zero_residuals)
  # A scaled sum of squares has a unit term. Account for scaling,
  # products and accumulation, then sqrt and rescaling of each norm.
  accumulation <- .saraOlsRoundoff(2 * n + 6)
  formation <- .saraOlsRoundoff(4)
  if (!result$zero_rss)
    result$relative_residual_bound <- 2 * (accumulation + formation)
  if (r == 0L || zero_y)
    return(result)

  A <- normalized$Z[, retained, drop = FALSE]
  axes <- matrix(0, n, r)
  axes[cbind(seq_len(r), seq_len(r))] <- 1
  U <- qr.qy(geometry$qr, axes)
  T <- geometry$triangular
  roundoff <- .saraOlsRoundoff(2 * max(n, r) + 12)
  u_norm <- .saraOlsNorm(U)
  a_norm <- .saraOlsNorm(A)
  minimum <- .Machine$double.xmin
  orthogonal <- .saraOlsNorm(crossprod(U) - diag(r)) + roundoff * u_norm^2
  discrepancy <- .saraOlsNorm(A - U %*% T) +
    roundoff * (a_norm + u_norm * .saraOlsNorm(T)) + minimum
  inverse_bound <- .saraOlsTriangularBound(T, roundoff)
  singular_lower <- sqrt(max(0, 1 - orthogonal)) / inverse_bound - discrepancy

  power <- .saraOlsBinary(max(abs(y), abs(projection$fitted), abs(projection$residuals)))$exponent
  unit <- 2^power
  v <- y / unit
  fitted <- projection$fitted / unit
  residuals <- projection$residuals / unit
  v_norm <- .saraOlsNorm(v)
  reference <- drop(U %*% crossprod(U, v))
  # P_U and P_A differ by at most ||(I-P_U)A|| / sigma_min(A).
  # A nonorthogonal computed U also perturbs U U' as a projector.
  projector_bound <- if (singular_lower > 0)
    discrepancy / singular_lower + orthogonal + roundoff * u_norm^2 else Inf
  result$projector_bound <- projector_bound
  projector_error <- projector_bound * v_norm + minimum
  fitted_error <- abs(fitted - reference) + projector_error
  residual_error <- abs(residuals - (v - reference)) + projector_error +
    roundoff * (abs(v) + abs(reference))
  fitted_error[structural] <- abs(fitted[structural] -
    ifelse(whole[structural], v[structural], 0))
  residual_error[structural] <- abs(residuals[structural] -
    ifelse(outside[structural], v[structural], 0))
  result$fitted <- !structural & fitted_error >= abs(fitted) / 16
  result$residuals <- !structural & residual_error >= abs(residuals) / 16

  norm_input <- residuals
  if (all(structural)) {
    # Work in residual units even if the fitted values dwarf the residuals.
    unit <- max(sumsq$scale, abs(y[outside]))
    if (unit == 0)
      unit <- 1
    norm_input <- y[outside] / unit
    projection_error <- 0
  } else {
    projection_error <- .saraOlsNorm(residual_error)
  }
  amplitude <- (sumsq$scale / unit) * sqrt(sumsq$sum)
  reconstructed <- .saraOlsNorm(norm_input)
  norm_error <- 2 * (accumulation + formation) * (amplitude + reconstructed)
  uncertainty <- (1 + roundoff) * (projection_error + abs(amplitude - reconstructed) + norm_error)
  result$rss <- !result$zero_rss && n > r && uncertainty >= amplitude / 32
  # The existing recovery of a lost response off the design already proves
  # positive RSS below the double range when every working residual is zero.
  if (amplitude == 0 && uncertainty == 0 && all(structural))
    result$rss <- FALSE
  result$relative_residual_bound <- if (amplitude > 0) uncertainty / amplitude else
    if (uncertainty == 0) 0 else Inf

  # Verify A gamma against the reference projection in a shared binary scale.
  # The residual of this equation bounds the coefficient error via sigma_min.
  g <- .saraOlsBinary(gamma[retained])
  refine_gamma <- TRUE
  if (all(is.finite(g$mantissa)) && singular_lower > 0) {
    shift <- gamma_exponent - projection$exponent
    common <- max(power, g$exponent[g$mantissa != 0] + shift)
    g_work <- g$mantissa * 2^(g$exponent + shift - common)
    reference_factor <- 2^(power - common)
    predicted <- drop(A %*% g_work)
    coefficient_error <- (.saraOlsNorm(predicted - reference * reference_factor) +
      (projector_error + minimum) * reference_factor +
      roundoff * a_norm * .saraOlsNorm(g_work) + minimum) / singular_lower
    result$gamma[retained] <- coefficient_error >= abs(g_work) / 16
    refine_gamma <- any(coefficient_error >= abs(g_work) * 1e-12)
    if (is.finite(coefficient_error)) {
      error <- .saraOlsParts(coefficient_error, common + projection$exponent)
      result$gamma_error$mantissa[retained] <- error$mantissa
      result$gamma_error$exponent[retained] <- error$exponent
    }
  } else {
    result$gamma[retained] <- TRUE
  }

  # The coordinate projector has no reflector arithmetic on its retained
  # effects when the observed effects agree with the signed input entries.
  is_coordinate <- all(colSums(support) == 1L) && all(row_support <= 1L) &&
    all(colSums(abs(U) == 1) == 1L) && all(colSums(U != 0) == 1L)
  if (is_coordinate && !length(lost)) {
    coordinate_rows <- max.col(t(abs(U)), ties.method = "first")
    for (j in seq_len(r)) {
      q <- which(support[, j])
      # A coordinate column has exact normalized magnitude one.
      target <- sign(design[q, j]) * y[q]
      candidate <- gamma[retained[j]] * 2^(gamma_exponent - projection$exponent)
      result$gamma[retained[j]] <- !is.finite(candidate) || candidate != target
      result$zero_gamma[retained[j]] <- target == 0
      if (!result$gamma[retained[j]]) {
        result$gamma_error$mantissa[retained[j]] <- 0
        result$gamma_error$exponent[retained[j]] <- 0
      }
    }
    result$qr_effects_available <- all(projection$effects[seq_len(r)] ==
      U[cbind(coordinate_rows, seq_len(r))] * y[coordinate_rows])
    refine_gamma <- any(result$gamma)
  } else {
    result$qr_effects_available <- !any(result$gamma)
  }
  result$refine <- all(row_support <= 1L) &&
    (refine_gamma || result$rss ||
       any(!structural & (fitted_error >= abs(fitted) * 1e-12 |
                           residual_error >= abs(residuals) * 1e-12)))
  if (geometry$row_space == "basis") {
    result$row_projection_bound <- if (singular_lower > 0)
      .saraOlsRowProjectionBound(normalized$Z, U, geometry, u_norm, singular_lower,
                                  projector_bound, roundoff) else Inf
  }
  if (length(solve_scaling_loss)) {
    T_support <- T != 0
    isolated <- which(rowSums(T_support) == 1L & colSums(T_support) == 1L &
                       abs(diag(T)) == 1 & singleton & colSums(U != 0) == 1L)
    result$dual_effects <- isolated[vapply(isolated, function(j) {
      row <- which(support[, j])
      row_support[row] == 1L && abs(U[row, j]) == 1 && !row %in% lost &&
        projection$effects[j] == U[row, j] * y[row]
    }, logical(1L))]
  }
  result
}

.saraOlsRowProjectionBound <- function(Z, U, geometry, u_norm, singular_lower,
                                       projector_bound, roundoff) {
  Z <- Z[, geometry$pivot, drop = FALSE]
  B <- geometry$retained_rows
  b_norm <- .saraOlsNorm(B)
  z_norm <- .saraOlsNorm(Z)
  # Compare U B with P_A Z. The retained columns of P_A Z are exactly A,
  # so its smallest positive singular value is at least sigma_min(A).
  b_error <- .saraOlsNorm(crossprod(U, Z) - B) +
    roundoff * (u_norm * z_norm + b_norm)
  effective <- (projector_bound * z_norm + u_norm * b_error) / singular_lower
  row_roundoff <- .saraOlsRoundoff(2 * max(dim(Z)) + 12)
  basis <- geometry$diagnostics$row_orthogonality_error + row_roundoff * nrow(B) +
    (geometry$diagnostics$row_span_relative_error + row_roundoff * (1 + nrow(B))) *
      b_norm / singular_lower
  effective + basis + row_roundoff
}

.saraOlsRoundoff <- function(operations) {
  product <- operations * (.Machine$double.eps / 2)
  if (product < 0.25) product / (1 - product) else Inf
}

.saraOlsTriangularBound <- function(T, roundoff) {
  # The inverse of the comparison matrix is entrywise nonnegative and
  # dominates |T^{-1}|. Validate the computed positive comparison solve.
  comparison <- -abs(T)
  diag(comparison) <- abs(diag(T))
  weights <- backsolve(comparison, rep(1, nrow(T)))
  if (any(!is.finite(weights) | weights < 0))
    return(Inf)
  lower <- drop(comparison %*% weights) -
    roundoff * drop(abs(comparison) %*% weights)
  if (any(!is.finite(lower) | lower < 0.5))
    return(Inf)
  2 * sqrt(nrow(T)) * max(weights)
}

# Product and rounding residue in bounded mantissas (Dekker splitting).
# The powers of two travel separately, so the split cannot overflow.
.saraOlsProductExpansion <- function(a, b) {
  product <- .saraOlsProductTerms(a, b)
  .saraOlsCompactExpansion(product$mantissa, product$exponent)
}

.saraOlsProductTerms <- function(a, b) {
  split <- 2^27 + 1
  a_high <- a$mantissa * split - (a$mantissa * split - a$mantissa)
  b_high <- b$mantissa * split - (b$mantissa * split - b$mantissa)
  a_low <- a$mantissa - a_high
  b_low <- b$mantissa - b_high
  product <- a$mantissa * b$mantissa
  residue <- a_low * b_low -
    (((product - a_high * b_high) - a_low * b_high) - a_high * b_low)
  exponent <- a$exponent + b$exponent
  list(mantissa = c(product, residue), exponent = rep(exponent, 2L))
}

# Try one small common odd denominator after the original dyadic proposal.
# Powers of two stay in the exponents. Keep the same zero hypotheses: a
# coefficient below the search grid cannot be promoted by this second try.
.saraOlsRationalProposal <- function(proposal, grid, coefficients) {
  active <- which(coefficients$mantissa != 0)
  if (!length(active))
    return(NULL)
  candidates <- seq(3, 1023, by = 2)
  scaled <- proposal$mantissa * 2^16
  for (j in active) {
    trial <- candidates * scaled[j]
    radius <- candidates * 2^(grid[j] - proposal$exponent[j] + 16)
    candidates <- candidates[abs(trial - round(trial)) <= pmin(0.25, radius)]
    if (!length(candidates))
      return(NULL)
  }
  d <- candidates[1L]
  numerator <- numeric(length(scaled))
  numerator[active] <- round(scaled[active] * d)
  list(coefficients = .saraOlsParts(numerator, proposal$exponent - 16), denominator = d)
}

# Verify A' (d y - A b) = 0 before dividing anything. Neither a rounded
# product nor a small residual qualifies as an empty expansion.
.saraOlsVerifyProjection <- function(A, response, coefficients, d) {
  fitted <- .saraOlsProjectionTerms(A, coefficients)
  if (d != 1) {
    scaled <- .saraOlsProductTerms(response, .saraOlsParts(d, 0))
    scaled <- lapply(scaled, matrix, ncol = 2L)
  }
  residuals <- lapply(seq_len(nrow(A)), function(i) {
    y <- if (d == 1) lapply(response, "[", i) else lapply(scaled, function(x) x[i, ])
    .saraOlsComparisonSum(y, fitted[[i]], -1, expansion = TRUE)
  })
  rows <- rep(seq_len(nrow(A)), lengths(lapply(residuals, "[[", "mantissa")))
  residual_terms <- .saraOlsJoinTerms(residuals)
  for (j in seq_len(ncol(A))) {
    dot <- .saraOlsProductExpansion(.saraOlsParts(A[rows, j], 0), residual_terms)
    if (length(dot$mantissa))
      return(NULL)
  }
  list(fitted = fitted, residuals = residuals)
}

# A division with a nonzero remainder is usable only away from the
# representation limits and within the component's resolution budget.
.saraOlsQuotientTerms <- function(numerator, divisor) {
  if (!length(numerator$mantissa))
    return(numerator)
  quotient <- .saraOlsDivideTerms(numerator, divisor)
  center <- .saraOlsTermTotal(quotient$terms)
  if (quotient$error$mantissa != 0 &&
      (center$exponent <= -1022 || center$exponent >= 1023 ||
       .saraOlsRelative(quotient$error$mantissa, quotient$error$exponent, center) >= 1/16))
    return(NULL)
  quotient$terms
}

.saraOlsCertifyProjection <- function(X, retained, y, scales, df, original, gamma_error, sigma2) {
  A <- X[, retained, drop = FALSE]
  response <- .saraOlsParts(y, 0)
  beta <- .saraOlsParts(numeric(ncol(X)), 0)
  d <- 1
  if (any(y[rowSums(A != 0) > 0L] != 0)) {
    scale <- .saraOlsParts(scales$max_abs[retained], 0)
    error <- .saraOlsParts(gamma_error$mantissa[retained] / scale$mantissa / scales$l2[retained],
                           gamma_error$exponent[retained] - scale$exponent)
    proposal <- lapply(original, "[", retained)
    grid <- pmax(proposal$exponent - 48, error$exponent + ceiling(log2(8 * error$mantissa)))
    if (any(!is.finite(proposal$mantissa) | grid > 0))
      return(NULL)
    coefficients <- .saraOlsParts(round(proposal$mantissa * 2^(proposal$exponent - grid)), grid)
    verified <- .saraOlsVerifyProjection(A, response, coefficients, d)
    if (is.null(verified)) {
      rational <- .saraOlsRationalProposal(proposal, grid, coefficients)
      if (is.null(rational))
        return(NULL)
      d <- rational$denominator
      coefficients <- rational$coefficients
      verified <- .saraOlsVerifyProjection(A, response, coefficients, d)
      if (is.null(verified))
        return(NULL)
    }
    fitted <- verified$fitted
    residuals <- verified$residuals
    beta$mantissa[retained] <- coefficients$mantissa
    beta$exponent[retained] <- coefficients$exponent
  } else {
    # A response supported entirely on rows outside A is already orthogonal.
    fitted <- rep(list(list(mantissa = numeric(), exponent = numeric())), length(y))
    residuals <- lapply(seq_along(y), function(i) {
      at <- if (y[i] == 0) integer() else i
      lapply(response, "[", at)
    })
  }

  squared <- .saraOlsJoinTerms(lapply(residuals, function(terms)
    .saraOlsMultiplyExpansions(terms, terms)))
  energy <- .saraOlsCompactExpansion(squared$mantissa, squared$exponent)
  exact_energy <- list(top = energy, bottom = .saraOlsParts(d^2, 0))
  # Square the exact residual numerators. RSS and sigma² are independent
  # divisions of the same expansion, never sums of rounded residuals.
  if (df > 0L) {
    quotient <- .saraOlsQuotientTerms(energy, .saraOlsParts(df * d^2, 0))
    if (!is.null(quotient))
      sigma2 <- .saraOlsRestoreTerms(quotient)
  }
  certificate <- c(beta, list(denominator = d))
  if (d != 1) {
    divisor <- .saraOlsParts(d, 0)
    # For single-term row numerators a single normal binary division
    # rounds the exact quotient directly. Keep the general remainder
    # check for expansions and near the representation limits.
    divide_row <- function(terms) {
      if (length(terms$mantissa) == 1L) {
        q <- .saraOlsParts(terms$mantissa / d, terms$exponent)
        if (q$exponent > -1022 && q$exponent < 1023)
          return(q)
      }
      .saraOlsQuotientTerms(terms, divisor)
    }
    fitted <- lapply(fitted, divide_row)
    residuals <- lapply(residuals, divide_row)
    energy <- .saraOlsQuotientTerms(energy, .saraOlsParts(d^2, 0))
    if (is.null(energy) || any(vapply(c(fitted, residuals), is.null, logical(1L))))
      return(NULL)
    beta <- .saraOlsParts(beta$mantissa / d, beta$exponent)
    if (any(beta$exponent <= -1022 | beta$exponent >= 1023))
      return(NULL)
  }
  rss <- .saraOlsTermTotal(energy)
  scale <- .saraOlsParts(scales$max_abs, 0)
  gamma <- .saraOlsParts(beta$mantissa * scale$mantissa * scales$l2, beta$exponent + scale$exponent)
  fitted_parts <- .saraOlsProjectionParts(fitted)
  residual_parts <- .saraOlsProjectionParts(residuals)
  peak <- max(c(response$exponent[response$mantissa != 0],
                fitted_parts$exponent[fitted_parts$mantissa != 0], -1074))
  scaled_norm <- function(parts) {
    nonzero <- parts$mantissa != 0
    .saraOlsNorm(parts$mantissa[nonzero] * 2^(parts$exponent[nonzero] - peak))
  }
  backward <- if (rss$mantissa == 0) 0 else
    scaled_norm(residual_parts) / (scaled_norm(response) + scaled_norm(fitted_parts))
  list(fitted = .saraOlsRestoreProjection(fitted), residuals = .saraOlsRestoreProjection(residuals),
       beta = .saraOlsRestore(beta$mantissa, beta$exponent),
       gamma = .saraOlsRestore(gamma$mantissa, gamma$exponent),
       rss = .saraOlsRestoreTerms(energy), sigma2 = sigma2, rss_parts = rss, energy = exact_energy,
       residual_parts = residual_parts, gamma_parts = gamma, beta_certificate = certificate,
       gamma_error = .saraOlsParts(8 * .Machine$double.eps * abs(gamma$mantissa), gamma$exponent),
       backward_error = backward, zero_fitted = fitted_parts$mantissa == 0,
       zero_residuals = residual_parts$mantissa == 0, zero_gamma = beta$mantissa == 0)
}

.saraOlsProjectionTerms <- function(A, beta) {
  products <- .saraOlsProductTerms(.saraOlsParts(as.double(A), 0),
                                  lapply(beta, rep, each = nrow(A)))
  mantissa <- matrix(products$mantissa, nrow(A))
  exponent <- matrix(products$exponent, nrow(A))
  lapply(seq_len(nrow(A)), function(i) .saraOlsCompactExpansion(mantissa[i, ], exponent[i, ]))
}

.saraOlsProjectionParts <- function(rows) {
  .saraOlsJoinTerms(lapply(rows, .saraOlsTermTotal))
}

.saraOlsRestoreProjection <- function(rows) {
  restored <- lapply(rows, .saraOlsRestoreTerms)
  list(value = vapply(restored, "[[", 0, "value"), status = vapply(restored, "[[", "", "status"),
       reason = vapply(restored, "[[", "", "reason"))
}

.saraOlsResolveDisjoint <- function(X, geometry, normalized, y, df) {
  retained <- geometry$retained
  design <- X[, retained, drop = FALSE]
  support <- design != 0
  if (any(rowSums(support) > 1L))
    return(NULL)

  response <- .saraOlsBinary(y)
  fitted <- .saraOlsBinary(numeric(length(y)))
  beta <- gamma <- .saraOlsBinary(numeric(ncol(X)))
  exact_gamma <- rep(TRUE, ncol(X))
  residuals <- response
  for (j in seq_along(retained)) {
    col <- retained[j]
    rows <- which(support[, j])
    x <- .saraOlsBinary(design[rows, j])
    yi <- lapply(response, "[", rows)
    d <- .saraOlsProductExpansion(x, x)
    s <- .saraOlsProductExpansion(x, yi)
    divisor <- .saraOlsSumBinary(d$mantissa, d$exponent)
    numerator <- .saraOlsSumBinary(s$mantissa, s$exponent)
    b <- .saraOlsParts(numerator$mantissa / divisor$mantissa,
                       numerator$exponent - divisor$exponent)
    scale <- .saraOlsBinary(normalized$max_abs[col])
    g <- .saraOlsParts(b$mantissa * scale$mantissa * normalized$l2[col],
                       b$exponent + scale$exponent)
    if (length(rows) == 1L)
      g <- .saraOlsBinary(sign(design[rows, j]) * y[rows])
    else
      exact_gamma[col] <- numerator$mantissa == 0
    beta$mantissa[col] <- b$mantissa
    beta$exponent[col] <- b$exponent
    gamma$mantissa[col] <- g$mantissa
    gamma$exponent[col] <- g$exponent
    f <- .saraOlsParts(x$mantissa * b$mantissa, x$exponent + b$exponent)
    fitted$mantissa[rows] <- f$mantissa
    fitted$exponent[rows] <- f$exponent
    for (i in seq_along(rows)) {
      # e_i = (y_i D - x_i S)/D. Keep both expansions until after
      # subtraction so cancellation of an order-one fit retains small e_i.
      left <- .saraOlsProductExpansion(d, lapply(yi, "[", i))
      right <- .saraOlsProductExpansion(s, lapply(x, "[", i))
      difference <- .saraOlsSumBinary(c(left$mantissa, -right$mantissa),
                                     c(left$exponent, right$exponent))
      e <- .saraOlsParts(difference$mantissa / divisor$mantissa,
                         difference$exponent - divisor$exponent)
      residuals$mantissa[rows[i]] <- e$mantissa
      residuals$exponent[rows[i]] <- e$exponent
    }
  }
  rss <- .saraOlsSumBinary(residuals$mantissa^2, 2 * residuals$exponent)
  sigma <- if (df > 0L) .saraOlsRestore(rss$mantissa / df, rss$exponent) else
    list(value = NA_real_, status = "not_available", reason = "no_residual_df")
  common <- max(c(response$exponent[response$mantissa != 0],
                  fitted$exponent[fitted$mantissa != 0], 0))
  scaled_norm <- function(parts) .saraOlsNorm(parts$mantissa * 2^(parts$exponent - common))
  denominator <- scaled_norm(response) + scaled_norm(fitted)
  backward_error <- if (rss$mantissa == 0 || denominator == 0) 0 else
    scaled_norm(residuals) / denominator
  list(fitted = .saraOlsRestore(fitted$mantissa, fitted$exponent),
       residuals = .saraOlsRestore(residuals$mantissa, residuals$exponent),
       gamma = .saraOlsRestore(gamma$mantissa, gamma$exponent),
       beta = .saraOlsRestore(beta$mantissa, beta$exponent),
       rss = .saraOlsRestore(rss$mantissa, rss$exponent), sigma2 = sigma,
       gamma_parts = gamma, rss_parts = rss, residual_parts = residuals,
       gamma_error = .saraOlsParts(ifelse(exact_gamma, 0,
         32 * .Machine$double.eps * abs(gamma$mantissa)), gamma$exponent),
       backward_error = backward_error,
       zero_fitted = fitted$mantissa == 0, zero_residuals = residuals$mantissa == 0,
       zero_gamma = gamma$mantissa == 0)
}
