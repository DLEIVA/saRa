# F3-A.3. All queries are in original column order and units. The scalar
# and joint inference kernels consume bounded inputs independently of the
# covariance method.

.saraRegressionCoefficient <- function(fit, coefficient, null = 0, level = 0.95,
                                       alpha = 0.05, byte_budget = 128 * 1024^2) {
  if (missing(coefficient) || !.saraOlsSize(coefficient) || coefficient < 1L)
    return(.saraRegressionInvalid("invalid_coefficient", "inference"))
  if (missing(fit))
    return(.saraRegressionInvalid("invalid_fit", "inference"))
  .saraRegressionContrast(fit, null = null, level = level, alpha = alpha,
                          byte_budget = byte_budget, coefficient = coefficient)
}

.saraRegressionContrast <- function(fit, contrast = NULL, null = 0, level = 0.95,
                                    alpha = 0.05, byte_budget = 128 * 1024^2,
                                    coefficient = NULL) {
  invalid <- function(code) .saraRegressionInvalid(code, "inference")
  if (missing(fit))
    return(invalid("invalid_fit"))
  if (!.saraOlsVector(null, 1L))
    return(invalid("invalid_null"))
  if (!.saraInferenceProbabilityInput(level) || !.saraInferenceProbabilityInput(alpha))
    return(invalid("invalid_probability_level"))
  context <- .saraInferenceContext(fit, byte_budget)
  if (context$status != "ok")
    return(context)
  if (!is.null(coefficient)) {
    if (!is.null(contrast) || !.saraOlsSize(coefficient) || coefficient < 1 ||
        coefficient > fit$p)
      return(invalid("invalid_coefficient"))
    contrast <- replace(numeric(fit$p), coefficient, 1)
  }
  if (!.saraOlsVector(contrast, fit$p))
    return(invalid("invalid_contrast"))

  covariance <- .saraCovarianceFunctional(context, contrast)
  point <- .saraInferencePoint(context, contrast, null)
  c(list(status = point$status, code = point$code, method = "classical",
         type = if (is.null(coefficient)) "contrast" else "coefficient",
         coefficient = coefficient, null = null, level = level, alpha = alpha,
         df_residual = fit$df_residual, distance = point$distance,
         estimable = point$estimable, estimate = point$estimate,
         difference = point$difference),
    covariance, .saraInferenceStudent(point, covariance$standard_error,
                                      fit$df_residual, level, alpha))
}

.saraInferenceContext <- function(fit, byte_budget, restrictions = 0L,
                                  standardization = FALSE) {
  invalid <- function(code) .saraRegressionInvalid(code, "inference")
  budget <- tryCatch(.saraRegressionBuilderCount(byte_budget, "resources.byte_budget"),
                     error = function(e) 0)
  if (budget < 1)
    return(invalid("invalid_resource_budget"))
  if (!is.list(fit) || !.saraOlsSize(fit[["n"]]) || !.saraOlsSize(fit[["p"]]))
    return(invalid("invalid_fit"))
  if (!identical(fit[["status"]], "ok"))
    return(.saraRegressionCovariance(fit, byte_budget = budget))
  if (!.saraOlsSize(fit[["rank"]]) || fit$rank > min(fit$n, fit$p))
    return(invalid("invalid_fit"))
  plan <- .saraRegressionSpecResult({
    cost <- .saraRegressionBuilderProduct
    add <- .saraRegressionBuilderAdd
    exact <- if (is.list(fit[["scaled"]]) && !is.null(fit$scaled[["beta_certificate"]]))
      cost(c(256, fit$n, fit$rank)) else 0
    extra <- Reduce(add, c(65536, exact, cost(c(1024, fit$n)),
      cost(c(4096, as.double(fit$p) + 1, max(1, restrictions))),
      cost(c(512, restrictions, restrictions)),
      if (restrictions) 1024^2 else 0,
      if (standardization) cost(c(48, fit$n, fit$p)) else 0))
    list(status = if (extra < budget) "planned" else "resource_limit",
         code = if (extra < budget) "ok" else "inference_budget_exceeded",
         estimated_bytes = extra, byte_budget = budget)
  })
  if (plan$status != "planned")
    return(plan)
  context <- .saraRegressionCovariance(fit, byte_budget = budget - plan$estimated_bytes)
  if (context$status == "ok") {
    context$inference_resources <- plan
    remaining <- budget - plan$estimated_bytes - context$resources$estimated_bytes
    if (!is.null(fit[["r02_bound"]]) && fit$row_space == "basis" &&
        !is.null(.saraOlsR02Resource(fit$n, fit$p, fit$rank, floor(remaining))))
      context$r02 <- tryCatch(.saraOlsR02Open(fit, fit[["r02_bound"]]),
                              error = function(e) NULL)
    certificate <- fit$scaled$beta_certificate
    if (!is.null(certificate) && .saraOlsR02ArithmeticSupported() &&
        is.null(tryCatch(.saraOlsVerifyProjection(fit$comparison_basis$design,
          .saraOlsParts(fit$y, 0), lapply(certificate[c("mantissa", "exponent")],
                                       "[", fit$retained), certificate$denominator),
                         error = function(e) NULL)))
      return(invalid("invalid_point_certificate"))
    # R02 gets its existing allowance first. The exact complementary
    # route is only attempted when R02 has not reserved this workspace.
    context$orthogonal_point_budget <- if (is.null(context$r02)) max(0, remaining) else 0
  }
  context
}

.saraInferenceProbabilityInput <- function(x) .saraOlsVector(x, 1L) && x > 0 && x < 1

.saraInferenceReport <- function(bounds, relative = 1e-6) {
  out <- .saraFitMeasureReport(bounds)
  center <- bounds$center
  if (center$mantissa != 0 && out$resolution %in% c("resolved", "representation_uncertain")) {
    delta <- vapply(bounds[c("lower", "upper")], function(p)
      abs((p$mantissa / center$mantissa) * 2^(p$exponent - center$exponent) - 1), 0)
    if (max(delta) + 8 * .Machine$double.eps > relative)
      return(.saraFitMeasureValue(status = "precision_insufficient", reason = "relative_uncertainty",
                                  resolution = "precision_insufficient", bounds = bounds))
  }
  out
}

.saraInferenceNegate <- function(x) .saraOlsParts(-x$mantissa, x$exponent)

.saraInferenceShift <- function(x, power) {
  lapply(x, function(p) .saraOlsParts(p$mantissa, p$exponent + power))
}

.saraInferenceAdd <- function(a, b, sign = 1) {
  if (sign < 0)
    b <- lapply(b[c("center", "upper", "lower")], .saraInferenceNegate)
  list(center = .saraOlsComparisonSum(a$center, b[[1L]]),
       lower = .saraOlsComparisonEndpoint(a$lower, b[[2L]], -1),
       upper = .saraOlsComparisonEndpoint(a$upper, b[[3L]], 1))
}

.saraInferenceEnclose <- function(center, error) {
  if (error$mantissa == 0)
    return(list(center = center, lower = center, upper = center))
  list(center = center,
       lower = .saraOlsComparisonEndpoint(center, .saraInferenceNegate(error), -1),
       upper = .saraOlsComparisonEndpoint(center, error, 1))
}

.saraInferencePositiveRatio <- function(a, b) {
  reciprocal <- .saraFitMeasureRatio(.saraFitMeasurePoint(1), b)
  .saraCovarianceMultiply(a, reciprocal)
}

.saraInferencePoint <- function(context, contrast, null) {
  fit <- context$fit
  row <- .saraOlsQueryRow(fit, contrast,
    if (fit$row_space == "basis") .saraOlsQueryDivisors(fit))
  missing <- function(reason, status)
    .saraFitMeasureMissing(reason, status)
  result <- function(status, code, estimate, difference = estimate) {
    list(status = status, code = code, estimable = row$estimable,
         distance = row$distance, estimate = estimate, difference = difference)
  }
  if (!isTRUE(row$estimable))
    return(result(row$status, row$status, missing(row$status, row$status)))
  pack <- function(bounds, difference = .saraInferenceAdd(bounds, .saraFitMeasurePoint(null), -1))
    result("ok", "ok", .saraInferenceReport(bounds), .saraInferenceReport(difference))
  if (all(contrast == 0) || isTRUE(fit$resolution$zero_response))
    return(pack(.saraFitMeasurePoint(0), .saraFitMeasurePoint(-null)))
  if (!.saraOlsR02ArithmeticSupported())
    return(result("ok", "ok", missing("unsupported_arithmetic", "not_available")))

  certificate <- fit$scaled$beta_certificate
  if (fit$row_space == "full" && !is.null(certificate)) {
    top <- .saraOlsProductExpansion(certificate, .saraOlsParts(contrast, 0))
    divisor <- .saraOlsParts(certificate$denominator, 0)
    target <- .saraOlsProductExpansion(.saraOlsParts(null, 0), divisor)
    # Subtract at the numerator before rounding the exact rational point.
    ratio <- function(numerator) {
      if (!length(numerator$mantissa))
        return(.saraFitMeasurePoint(0))
      .saraFitMeasureBounds(.saraOlsEnergyTerm(numerator, divisor)$center,
                            16 * .Machine$double.eps)
    }
    return(pack(ratio(top), ratio(.saraOlsComparisonSum(top, target, -1, expansion = TRUE))))
  }

  coordinates <- row$coordinates
  inherited <- .saraOlsPoint(fit, coordinates)
  if (isTRUE(inherited$exact_zero))
    return(pack(.saraFitMeasurePoint(0), .saraFitMeasurePoint(-null)))
  bounds <- .saraInferencePointBounds(fit, coordinates)
  exact_terms <- attr(bounds, "exact_terms")
  difference_bounds <- if (!is.null(bounds)) {
    attr(bounds, "exact_terms") <- NULL
    if (null == 0) bounds else if (is.null(exact_terms)) {
      .saraInferenceAdd(bounds, .saraFitMeasurePoint(null), -1)
    } else {
      delta <- .saraOlsComparisonSum(exact_terms, .saraOlsParts(null, 0), -1, expansion = TRUE)
      if (!length(delta$mantissa)) .saraFitMeasurePoint(0) else
        .saraFitMeasureBounds(.saraOlsTermTotal(delta), 16 * .Machine$double.eps)
    }
  }
  ordinary <- if (!is.null(bounds)) pack(bounds, difference_bounds)
  if (!is.null(ordinary) && ordinary$estimate$available && ordinary$difference$available)
    return(ordinary)
  if ((is.null(ordinary) || ordinary$estimate$resolution == "precision_insufficient") &&
      !is.null(context$r02) && !coordinates$uses_affected && !length(coordinates$excluded)) {
    recovered <- .saraOlsR02Evaluate(context$r02, contrast)
    if (!is.null(recovered))
      return(pack(.saraInferenceEnclose(.saraOlsParts(recovered$value, 0),
                                         .saraOlsParts(recovered$error_bound, 0))))
  }
  # Preserve an inherited point with no transferable enclosure, for example
  # an R01 alias refinement. It cannot certify a derived statistic.
  estimate <- if (is.null(ordinary)) .saraFitMeasureValue(inherited$value,
    inherited$status, inherited$reason, if (inherited$status == "ok") "inherited_point" else
      inherited$status) else ordinary$estimate
  difference <- if (is.null(ordinary)) missing("point_bounds_unavailable", "precision_insufficient") else
    ordinary$difference
  if (!coordinates$uses_affected && !is.null(context$orthogonal_point_budget)) {
    exact <- .saraInferenceOrthogonalPoint(fit, contrast, null, context$orthogonal_point_budget,
                                          context$geometry)
    if (!is.null(exact)) {
      resolved <- c("resolved", "certified_zero", "representation_uncertain")
      if (!estimate$available && exact$estimate$resolution %in% resolved)
        estimate <- exact$estimate
      if (!difference$available && exact$difference$resolution %in% resolved)
        difference <- exact$difference
    }
  }
  result("ok", "ok", estimate, difference)
}

.saraInferencePointBounds <- function(fit, coordinates) {
  if (coordinates$uses_affected)
    return(NULL)
  retained <- coordinates$retained
  used <- which(retained$mantissa != 0)
  if (!length(used))
    return(NULL)

  J <- fit$retained
  positions <- J[used]
  relevant <- if (fit$row_space == "full") positions else setdiff(J, coordinates$excluded)
  reasons <- fit$availability$gamma$reason[relevant]
  if (any(reasons %in% c("response_scaling_loss", "response_transform_loss",
                          "arithmetic_failure", "solve_scaling_loss")))
    return(NULL)
  gamma <- fit$scaled$gamma_parts
  if (is.null(gamma))
    gamma <- .saraOlsParts(fit$scaled$gamma, fit$scaled$gamma_exponent)
  if (any(!is.finite(gamma$mantissa[relevant])))
    return(NULL)
  errors <- fit$resolution$gamma_error
  unresolved <- relevant[reasons %in% "precision_insufficient"]
  if (length(unresolved) && (fit$row_space != "full" || fit$resolution$method != "qr" ||
      any(fit$diagnostics$normalization_loss) || length(fit$diagnostics$response_scaling_loss) ||
      length(fit$diagnostics$response_transform_loss) || length(fit$diagnostics$solve_scaling_loss) ||
      any(errors$mantissa[unresolved] <= 0)))
    return(NULL)
  active <- lapply(gamma, "[", positions)
  if (fit$row_space == "full") {
    estimate <- .saraOlsScaledPoint(fit, coordinates$query, positions, active)
    representation <- estimate$error
  } else {
    row_bound <- fit$resolution$row_projection_bound
    if (!is.finite(row_bound))
      return(NULL)
    summands <- lapply(seq_along(used), function(i)
      .saraOlsProductTerms(coordinates$retained_terms[[used[i]]], lapply(active, "[", i)))
    estimate <- list(terms = .saraOlsJoinTerms(summands))
    size <- .saraOlsSumBinary(c(abs(gamma$mantissa[relevant]), errors$mantissa[relevant]),
                              c(gamma$exponent[relevant], errors$exponent[relevant]))
    m <- coordinates$magnitude
    e <- .saraOlsComparisonSum(.saraOlsParts(row_bound * m$mantissa, m$exponent),
                               coordinates$scale_error)
    representation <- .saraOlsParts(2 * e$mantissa * size$mantissa, e$exponent + size$exponent)
  }
  local <- .saraOlsSumBinary(2 * abs(retained$mantissa[used]) * errors$mantissa[positions],
                             retained$exponent[used] + errors$exponent[positions])
  center <- .saraOlsTermTotal(estimate$terms)
  if (length(unresolved) &&
      (center$mantissa == 0 || center$exponent <= -1022 || center$exponent >= 1023))
    return(NULL)
  if (representation$mantissa == 0 && local$mantissa == 0 && center$mantissa == 0)
    return(NULL) # An arithmetic zero alone carries no exact-zero certificate.
  rounding <- .saraOlsParts(16 * .Machine$double.eps * abs(center$mantissa), center$exponent)
  error <- .saraOlsComparisonSum(.saraOlsComparisonSum(local, representation), rounding)
  bounds <- .saraInferenceEnclose(center, error)
  if (fit$row_space == "full" && representation$mantissa == 0 && local$mantissa == 0)
    attr(bounds, "exact_terms") <- estimate$terms
  bounds
}

.saraInferenceStudent <- function(point, standard_error, df, level, alpha) {
  se <- standard_error$bounds
  reason <- if (df == 0L) "no_residual_df" else if (is.null(se)) standard_error$reason else
    if (standard_error$resolution == "certified_zero") "zero_variance" else
      if (se$lower$mantissa <= 0) "variance_positivity_unresolved"
  absent <- .saraFitMeasureMissing(if (is.null(reason)) "point_bounds_unavailable" else reason,
    if (identical(reason, "zero_variance")) "degenerate" else
      if (identical(reason, "no_residual_df")) "not_applicable" else "not_available")
  interval <- list(lower = absent, upper = absent)
  t <- absent
  probability <- .saraInferenceNoTail(absent)
  if (is.null(reason)) {
    if (!is.null(point$difference$bounds)) {
      statistic <- .saraInferencePositiveRatio(point$difference$bounds, se)
      t <- .saraInferenceReport(statistic)
      probability <- .saraInferenceTail(statistic, df, alpha)
    }
    if (!is.null(point$estimate$bounds)) {
      probability_level <- (1 - level) / 2
      critical <- stats::qt(probability_level, df, lower.tail = FALSE)
      critical_bounds <- .saraFitMeasureBounds(.saraOlsParts(critical, 0), 2e-10)
      lo <- .saraInferenceTailAt(critical_bounds$lower, df)
      hi <- .saraInferenceTailAt(critical_bounds$upper, df)
      if (!is.null(lo) && !is.null(hi) &&
          .saraOlsComparisonSum(lo$lower, .saraOlsParts(log(2 * probability_level), 0), -1)$mantissa > 0 &&
          .saraOlsComparisonSum(hi$upper, .saraOlsParts(log(2 * probability_level), 0), -1)$mantissa < 0) {
        width <- .saraCovarianceMultiply(critical_bounds, se)
        interval <- list(
          lower = .saraInferenceReport(.saraInferenceAdd(point$estimate$bounds, width, -1)),
          upper = .saraInferenceReport(.saraInferenceAdd(point$estimate$bounds, width)))
      } else {
        interval <- list(lower = .saraFitMeasureMissing("quantile_uncertified"),
                         upper = .saraFitMeasureMissing("quantile_uncertified"))
      }
    }
  }
  c(list(t = t, confidence_interval = interval), probability)
}

.saraInferenceAbsBounds <- function(bounds) {
  abs_part <- function(p) .saraOlsParts(abs(p$mantissa), p$exponent)
  if (bounds$lower$mantissa >= 0)
    return(bounds)
  if (bounds$upper$mantissa <= 0)
    return(lapply(list(center = bounds$center, lower = bounds$upper,
                       upper = bounds$lower), abs_part))
  ends <- lapply(bounds[c("lower", "upper")], abs_part)
  list(center = abs_part(bounds$center), lower = .saraOlsParts(0, 0),
       upper = if (.saraOlsComparisonSum(ends$lower, ends$upper, -1)$mantissa > 0)
         ends$lower else ends$upper)
}

.saraInferenceExpPart <- function(log_value) {
  # Split log(2) so reduction error does not grow at every power-of-two step.
  power <- floor(log_value / log(2))
  .saraOlsParts(exp((log_value - power * 0.6931471803691238) -
                      power * 1.9082149292705877e-10), power)
}

.saraInferenceSmallBeta <- function(log_x, a, b) {
  x <- exp(log_x)
  if (log_x > -20 || abs(b - 1) * x > 1e-8)
    return(NULL)
  # Integrate t^(a-1) exactly and bound (1-t)^(b-1) by its two
  # endpoint values. Keep the perturbation in log units.
  beta <- lbeta(a, b)
  leading <- a * log_x - log(a) - beta
  change <- (b - 1) * log1p(-x)
  pad <- 128 * .Machine$double.eps * (1 + abs(a * log_x) + abs(log(a)) + abs(beta))
  c(center = leading + change / 2, lower = leading + min(0, change) - pad,
    upper = leading + max(0, change) + pad)
}

.saraInferenceTailAt <- function(statistic, df, q = NULL) {
  if (statistic$mantissa == 0)
    return(.saraFitMeasurePoint(0))
  log_stat <- log(statistic$mantissa) + statistic$exponent * log(2)
  log_odds <- if (is.null(q)) 2 * log_stat - log(df) else log_stat + log(q) - log(df)
  log_x <- -max(0, log_odds) - log1p(exp(-abs(log_odds)))
  log_other <- min(0, log_odds) - log1p(exp(-abs(log_odds)))
  a <- df / 2
  b <- if (is.null(q)) 0.5 else q / 2

  # At the two extremes, use the beta integral with a scaled argument.
  # This supports probabilities even when the input statistic cannot be restored.
  tiny_tail <- .saraInferenceSmallBeta(log_x, a, b)
  if (!is.null(tiny_tail))
    return(lapply(as.list(tiny_tail), .saraOlsParts, exponent = 0))
  tiny_complement <- .saraInferenceSmallBeta(log_other, b, a)
  if (!is.null(tiny_complement)) {
    complement_log <- function(x) {
      if (x > -36) return(.saraOlsParts(log1p(-exp(x)), 0))
      .saraInferenceNegate(.saraInferenceExpPart(x))
    }
    logp <- lapply(tiny_complement[c("center", "upper", "lower")], complement_log)
    # For -log(1-z), z <= value <= z/(1-z); below exp(-36)
    # that extra width is covered by the outward factors.
    logp[[2L]]$mantissa <- logp[[2L]]$mantissa * (1 + 16 * .Machine$double.eps)
    logp[[3L]]$mantissa <- logp[[3L]]$mantissa * (1 - 16 * .Machine$double.eps)
    return(setNames(logp, c("center", "lower", "upper")))
  }

  s <- .saraOlsRestoreTerms(statistic)
  if (s$status != "ok")
    return(NULL)
  direct <- if (is.null(q)) log(2) + stats::pt(s$value, df, lower.tail = FALSE, log.p = TRUE) else
    stats::pf(s$value, q, df, lower.tail = FALSE, log.p = TRUE)
  # Compute the same tail through the beta coordinates. Near one, use the
  # complementary probability in log1p to preserve a small negative log-p.
  via_beta <- if (log_odds >= 0) {
    stats::pbeta(exp(log_x), a, b, log.p = TRUE)
  } else if (direct < -0.01) {
    stats::pbeta(exp(log_other), b, a, lower.tail = FALSE, log.p = TRUE)
  } else {
    log1p(-stats::pbeta(exp(log_other), b, a))
  }
  if (!is.finite(direct) || !is.finite(via_beta) || direct > 0 || via_beta >= 0)
    return(NULL)
  pad <- 128 * .Machine$double.eps * (1 + max(abs(direct), abs(via_beta)))
  lower <- min(direct, via_beta) - pad
  upper <- min(0, max(direct, via_beta) + pad)
  list(center = .saraOlsParts(if (via_beta > -0.01) via_beta else direct, 0),
       lower = .saraOlsParts(lower, 0), upper = .saraOlsParts(upper, 0))
}

.saraInferenceNoTail <- function(missing) {
  list(p = missing, log_p = missing,
       decision = list(status = "not_available", reject = NA))
}

.saraInferenceTail <- function(statistic, df, alpha, q = NULL) {
  s <- .saraInferenceAbsBounds(statistic)
  ends <- lapply(s[c("center", "upper", "lower")], .saraInferenceTailAt, df = df, q = q)
  if (any(vapply(ends, is.null, FALSE)))
    return(.saraInferenceNoTail(.saraFitMeasureMissing("tail_unresolved")))
  log_bounds <- list(center = ends[[1L]]$center, lower = ends[[2L]]$lower,
                     upper = ends[[3L]]$upper)
  p_bounds <- lapply(log_bounds, function(part) {
    restored <- .saraOlsRestoreTerms(part)
    if (restored$status == "ok") .saraInferenceExpPart(restored$value) else .saraOlsParts(1, 0)
  })
  eps <- 16 * .Machine$double.eps
  if (log_bounds$lower$mantissa != 0)
    p_bounds$lower <- .saraOlsParts(p_bounds$lower$mantissa * (1 - eps), p_bounds$lower$exponent)
  if (log_bounds$upper$mantissa != 0 &&
      .saraOlsComparisonSum(p_bounds$upper, .saraOlsParts(1 - eps, 0), -1)$mantissa < 0)
    p_bounds$upper <- .saraOlsParts(p_bounds$upper$mantissa * (1 + eps), p_bounds$upper$exponent)
  else
    p_bounds$upper <- .saraOlsParts(1, 0)
  # Compare directly on the log scale, including when p underflows. Reject
  # only for p < alpha. An overlap with the cutoff leaves the decision open.
  cutoff <- .saraFitMeasureBounds(.saraOlsParts(log(alpha), 0), eps)
  reject <- if (.saraOlsComparisonSum(log_bounds$upper, cutoff$lower, -1)$mantissa < 0) TRUE else
    if (.saraOlsComparisonSum(log_bounds$lower, cutoff$upper, -1)$mantissa >= 0) FALSE else NA
  list(p = .saraInferenceReport(p_bounds, 1e-5), log_p = .saraInferenceReport(log_bounds, 1e-5),
       decision = list(status = if (is.na(reject)) "unresolved" else "resolved", reject = reject))
}

# Fraction-free operations on binary64 expansions certify the rank of the
# restrictions alone. The extra column undergoes the same operations.
.saraInferenceRestrictions <- function(L, null) {
  m <- nrow(L)
  p <- ncol(L)
  rows <- lapply(seq_len(m), function(i)
    lapply(c(L[i, ], null[i]), function(x) if (x != 0) .saraOlsParts(x, 0) else
      list(mantissa = numeric(), exponent = numeric())))
  active <- seq_len(m)
  keep <- integer()
  for (j in seq_len(p)) {
    present <- vapply(active, function(i) length(rows[[i]][[j]]$mantissa) > 0L, FALSE)
    if (!any(present))
      next
    i <- active[which(present)[1L]]
    keep <- c(keep, i)
    for (k in active[present & active != i]) {
      left <- rows[[i]][[j]]
      right <- rows[[k]][[j]]
      replacements <- lapply(seq.int(j + 1, p + 1), function(h)
        .saraOlsComparisonSum(.saraOlsMultiplyExpansions(left, rows[[k]][[h]]),
                              .saraOlsMultiplyExpansions(right, rows[[i]][[h]]),
                              -1, expansion = TRUE))
      if (any(lengths(lapply(replacements, "[[", "mantissa")) > 32L))
        return(list(status = "precision_insufficient", code = "restriction_elimination_limit"))
      powers <- unlist(lapply(replacements, "[[", "exponent"), use.names = FALSE)
      if (length(powers)) {
        shift <- max(powers)
        if (shift - min(powers) > 16384)
          return(list(status = "precision_insufficient", code = "restriction_elimination_limit"))
        replacements <- lapply(replacements, function(part)
          list(mantissa = part$mantissa, exponent = part$exponent - shift))
      }
      rows[[k]][seq.int(j + 1, p + 1)] <- replacements
      rows[[k]][[j]] <- list(mantissa = numeric(), exponent = numeric())
    }
    active <- active[active != i]
    if (!length(active))
      break
  }
  incompatible <- active[vapply(active, function(i) length(rows[[i]][[p + 1]]$mantissa) > 0L,
                                 FALSE)]
  list(status = if (length(incompatible)) "incompatible" else "ok",
       code = if (length(incompatible)) "incompatible_null" else "ok",
       independent = keep, redundant = setdiff(active, incompatible), incompatible = incompatible)
}

.saraRegressionJoint <- function(fit, L, null = NULL, alpha = 0.05,
                                 byte_budget = 128 * 1024^2) {
  invalid <- function(code) .saraRegressionInvalid(code, "joint_inference")
  if (missing(L) || !is.matrix(L) || !identical(class(L), c("matrix", "array")) ||
      !typeof(L) %in% c("integer", "double") || nrow(L) == 0L)
    return(invalid("invalid_restrictions"))
  if (missing(fit) || !is.list(fit) || !.saraOlsSize(fit[["p"]]))
    return(invalid("invalid_fit"))
  if (ncol(L) != fit$p || !.saraInferenceProbabilityInput(alpha) ||
      (!is.null(null) && !.saraOlsVector(null, nrow(L))))
    return(invalid("invalid_joint_input"))
  context <- .saraInferenceContext(fit, byte_budget, restrictions = nrow(L))
  if (context$status != "ok")
    return(context)
  if (any(!is.finite(L)))
    return(invalid("invalid_restrictions"))
  if (is.null(null))
    null <- numeric(nrow(L))
  df <- fit$df_residual
  base <- list(method = "classical", restrictions = nrow(L), df_residual = df, alpha = alpha)
  finish <- function(status, code, details = list(), bounds = NULL) {
    missing <- .saraFitMeasureMissing(code, status)
    statistic <- if (is.null(bounds)) missing else .saraInferenceReport(bounds, 1e-5)
    tail <- if (is.null(bounds)) .saraInferenceNoTail(missing) else
      .saraInferenceTail(bounds, df, alpha, q = details$df_restriction)
    c(list(status = status, code = code), base, details, list(f = statistic), tail)
  }
  admitted <- lapply(seq_len(nrow(L)), function(i) .saraCovarianceAdmit(context, L[i, ]))
  states <- vapply(admitted, "[[", "", "status")
  if (any(states == "not_estimable"))
    return(finish("not_estimable", "nonestimable_restriction",
                  list(rejected = which(states == "not_estimable"))))
  if (any(states != "ok") || !.saraOlsR02ArithmeticSupported())
    return(finish("precision_insufficient", "restriction_admission_unresolved"))
  reduced <- .saraInferenceRestrictions(L, null)
  if (is.null(reduced$independent))
    return(finish(reduced$status, reduced$code))
  keep <- reduced$independent
  q <- length(keep)
  details <- c(list(df_restriction = q), reduced[c("independent", "redundant", "incompatible")])
  if (reduced$status != "ok")
    return(finish(reduced$status, reduced$code, details))
  if (q == 0L || df == 0L)
    return(finish("not_applicable", if (q == 0L) "no_independent_restrictions" else
      "no_residual_df", details))
  if (q > fit$rank || context$sigma2$resolution == "certified_zero")
    return(finish("singular", if (q > fit$rank) "contrast_dimension_exceeds_rank" else
      "zero_residual_variance", details))
  if (!is.null(context$geometry$reason) || any(vapply(admitted[keep],
      function(x) is.null(x$dual), FALSE)))
    return(finish("precision_insufficient", "covariance_geometry_unresolved", details))
  sigma <- context$sigma2$bounds
  if (is.null(sigma) || sigma$lower$mantissa <= 0)
    return(finish("precision_insufficient", "residual_variance_unresolved", details))

  differences <- lapply(keep, function(i)
    .saraInferencePoint(context, L[i, ], null[i])$difference)
  duals <- lapply(admitted[keep], "[[", "dual")
  solved <- .saraInferenceClassicalJoint(context, duals, differences)
  details <- c(details, list(geometry = solved$geometry))
  if (is.null(solved$energy))
    return(finish("precision_insufficient", solved$reason, details))
  denominator <- .saraCovarianceMultiply(sigma, .saraFitMeasurePoint(q))
  finish("ok", "ok", details, .saraInferencePositiveRatio(solved$energy, denominator))
}

.saraInferenceClassicalJoint <- function(context, duals, differences) {
  q <- length(duals)
  shape <- context
  shape$sigma2 <- list(bounds = .saraFitMeasurePoint(1), resolution = "resolved",
                       source = "unit_variance_geometry")
  shifts <- numeric(q)
  axes <- lapply(seq_len(q), function(i) {
    u <- duals[[i]]
    shift <- .saraOlsParts(max(abs(u$working)), 0)$exponent
    shifts[i] <<- u$exponent + shift
    u$working <- u$working * 2^-shift
    u$norm <- u$norm * 2^-shift
    u$error <- u$error * 2^-shift
    u$exponent <- 0
    list(dual = u)
  })
  S <- E <- matrix(0, q, q)
  for (j in seq_len(q)) {
    for (i in seq_len(j)) {
      bounds <- .saraCovarianceForm(shape, axes[[i]], axes[[j]], i == j)$interval
      if (is.null(bounds))
        return(list(reason = "covariance_geometry_unresolved"))
      values <- vapply(bounds, function(p) p$mantissa * 2^p$exponent, 0)
      S[i, j] <- S[j, i] <- values[1L]
      E[i, j] <- E[j, i] <- .saraOlsR02Upper(max(abs(values[-1L] - values[1L])) +
        16 * .Machine$double.eps * max(abs(values)))
    }
  }
  .saraInferenceJointEnergy(S, E, Map(function(d, s)
    if (!is.null(d$bounds)) .saraInferenceShift(d$bounds, -s), differences, shifts))
}

# Reusable bounded solve for d' S^-1 d, with S and d in a common
# row scaling. E encloses the entrywise error of S.
.saraInferenceJointEnergy <- function(S, E, differences) {
  failure <- list(reason = "covariance_invertibility_unresolved")
  q <- nrow(S)
  U <- tryCatch(chol(S), error = function(e) NULL)
  if (is.null(U))
    return(failure)
  upper <- .saraOlsR02Upper
  norm <- .saraOlsR02Norm
  g <- .saraOlsR02Roundoff(8 * as.double(q) + 32)
  K <- tryCatch(.saraOlsTriangularBound(U, g), error = function(e) Inf)
  defect <- upper(norm(S - crossprod(U)) + norm(E) + g * (norm(S) + norm(U)^2))
  rho <- upper(upper(K)^2 * defect)
  remaining <- .saraOlsR02LowerOneMinus(rho)
  if (remaining <= 0)
    return(failure)
  geometry <- list(method = "verified_cholesky", relative_defect = rho, inverse_factor_bound = K)
  if (any(vapply(differences, is.null, FALSE)))
    return(list(reason = "restriction_point_unresolved", geometry = geometry))
  if (all(vapply(differences, function(d) d$lower$mantissa == 0 && d$upper$mantissa == 0, FALSE)))
    return(list(energy = .saraFitMeasurePoint(0), geometry = geometry))
  shift <- max(vapply(differences, function(d) max(vapply(d, function(p)
    if (p$mantissa == 0) -Inf else p$exponent, 0)), 0))
  align <- function(p) {
    restored <- .saraOlsRestoreTerms(.saraOlsParts(p$mantissa, p$exponent - shift))
    if (restored$status == "ok") restored$value else 0
  }
  d <- vapply(differences, function(bounds) align(bounds$center), 0)
  e <- vapply(differences, function(bounds) max(abs(vapply(bounds, align, 0) -
    align(bounds$center))), 0)
  z <- tryCatch(backsolve(U, d, transpose = TRUE), error = function(e) NULL)
  if (is.null(z) || any(!is.finite(z) | abs(z) > 2^400))
    return(list(reason = "restriction_solve_unresolved", geometry = geometry))
  z_norm <- norm(z)
  residual <- upper(norm(d - drop(crossprod(U, z))) +
    g * (norm(d) + norm(U) * z_norm) + norm(e) + sqrt(q) * 2^-1022)
  allowance <- upper(K * residual + g * z_norm)
  if (!is.finite(allowance))
    return(list(reason = "restriction_solve_unresolved", geometry = geometry))
  # ||z|| is rounded upward. Allow for that rounding on both sides.
  lo <- max(0, z_norm - allowance) * (1 - 8 * .Machine$double.eps)
  hi <- upper(z_norm + allowance)
  b <- list(center = .saraOlsParts(z_norm, shift), lower = .saraOlsParts(lo, shift),
            upper = .saraOlsParts(hi, shift))
  energy <- .saraCovarianceMultiply(b, b)
  energy$lower <- .saraCovarianceMultiply(
    list(center = energy$lower, lower = energy$lower, upper = energy$lower),
    .saraFitMeasureRatio(.saraFitMeasurePoint(1), .saraFitMeasurePoint(upper(1 + rho))))$lower
  energy$upper <- .saraCovarianceMultiply(
    list(center = energy$upper, lower = energy$upper, upper = energy$upper),
    .saraFitMeasureRatio(.saraFitMeasurePoint(1), .saraFitMeasurePoint(remaining)))$upper
  list(energy = energy, geometry = geometry)
}

.saraRegressionStandardized <- function(fit, model, coefficient, byte_budget = 128 * 1024^2) {
  invalid <- function(code) .saraRegressionInvalid(code, "standardization")
  if (missing(fit))
    return(invalid("invalid_fit"))
  context <- .saraInferenceContext(fit, byte_budget, standardization = TRUE)
  if (context$status != "ok")
    return(context)
  if (missing(coefficient) || !.saraOlsSize(coefficient) || coefficient < 1L ||
      coefficient > fit$p)
    return(invalid("invalid_coefficient"))
  columns <- tryCatch(.saraInferenceModelColumns(fit, model), error = function(e) NULL)
  if (is.null(columns))
    return(invalid("incompatible_model_metadata"))
  result <- function(reason, status = "not_applicable", x_sd = NULL, y_sd = NULL) {
    list(status = status, code = reason, coefficient = coefficient,
         column_id = model$column_ids[[coefficient]], predictor_sd = x_sd, response_sd = y_sd,
         standardized = .saraFitMeasureMissing(reason, status))
  }
  if (!model$intercept)
    return(result("no_intercept"))
  atoms <- columns[[coefficient]]
  if (!length(atoms))
    return(result("intercept"))
  if (length(atoms) != 1L)
    return(result("interaction"))
  atom <- atoms[[1L]]
  if (atom$family != "power" || atom$degree != 1 || !identical(atom$centered, FALSE))
    return(result("not_linear_quantitative"))
  in_interaction <- vapply(columns, function(ops) length(ops) > 1L &&
    any(vapply(ops, function(op) identical(op$variable, atom$variable), FALSE)), FALSE)
  if (any(in_interaction))
    return(result("predictor_in_interaction"))
  if (!fit$identifiable[[coefficient]])
    return(result("ambiguous_coefficient"))
  if (any(!model$component_keys %in% attr(columns, "represented")))
    return(result("component_participation_unresolved", "precision_insufficient"))
  if (fit$n < 2L)
    return(result("insufficient_sample"))
  if (!.saraOlsR02ArithmeticSupported())
    return(result("unsupported_arithmetic", "not_available"))

  # The F2 uncentered degree-one column is the quantitative predictor in
  # the validated common sample. The n-1 factors cancel in the SD ratio.
  x <- model$X[, coefficient]
  y <- fit$y
  dispersion <- function(x) .saraFitMeasureTss(x, TRUE, all(x == x[1L]))$interval
  x_ss <- dispersion(x)
  y_ss <- dispersion(y)
  sd_report <- function(s) .saraInferenceReport(.saraFitMeasureRoot(
    .saraFitMeasureRatio(s, .saraFitMeasurePoint(fit$n - 1L))))
  x_sd <- sd_report(x_ss)
  y_sd <- sd_report(y_ss)
  if (x_ss$upper$mantissa == 0 || y_ss$upper$mantissa == 0)
    return(result(if (x_ss$upper$mantissa == 0) "zero_predictor_dispersion" else
      "zero_response_dispersion", "degenerate", x_sd, y_sd))
  if (x_ss$lower$mantissa <= 0 || y_ss$lower$mantissa <= 0)
    return(result("dispersion_unresolved", "precision_insufficient", x_sd, y_sd))
  ratio <- .saraFitMeasureRoot(.saraFitMeasureRatio(x_ss, y_ss))
  point <- .saraInferencePoint(context, replace(numeric(fit$p), coefficient, 1), 0)$estimate
  standardized <- if (is.null(point$bounds))
    .saraFitMeasureMissing("point_bounds_unavailable", "precision_insufficient") else
      .saraInferenceReport(.saraCovarianceMultiply(point$bounds, ratio))
  out <- result("ok", "ok", x_sd, y_sd)
  out$scale <- .saraInferenceReport(ratio)
  out$estimate <- point
  out$standardized <- standardized
  out
}

.saraInferenceModelColumns <- function(fit, model) {
  if (!is.list(model) || !.saraOlsFlag(model[["intercept"]]) ||
      !.saraOlsMatrix(model[["X"]], fit$n, fit$p) ||
      !identical(model[["original_id"]], fit$original_id) ||
      !.saraOlsVector(model[["y"]], fit$n) ||
      !identical(as.double(model$y), fit$y, num.eq = FALSE) ||
      !is.character(model[["column_ids"]]) || anyNA(model$column_ids) ||
      anyDuplicated(model$column_ids) ||
      !identical(model$column_ids, fit$column_names) ||
      !identical(as.character(colnames(model$X)), model$column_ids) ||
      !is.list(model[["column_map"]]) ||
      !identical(as.character(names(model$column_map)), model$column_ids) ||
      !is.character(model[["component_keys"]]) || anyNA(model$component_keys) ||
      anyDuplicated(model$component_keys) ||
      !identical(unname(model$X[, fit$retained, drop = FALSE]),
                 fit$comparison_basis$design, num.eq = FALSE))
    return(NULL)

  # Contributions can retain previously aliased columns after
  # removing another component. Verify their original identity,
  # not merely their membership in the effective column space.
  discarded <- setdiff(seq_len(fit$p), fit$retained)
  if (length(discarded)) {
    if (!setequal(discarded, fit$discarded) ||
        anyDuplicated(fit$discarded) ||
        !identical(
          unname(model$X[, fit$discarded, drop = FALSE]),
          fit$comparison_basis[["discarded_design"]],
          num.eq = FALSE))
      return(NULL)
  }

  represented <- character(fit$p)
  component_positions <- integer(fit$p)
  columns <- vector("list", fit$p)
  for (i in seq_len(fit$p)) {
    column <- model$column_map[[i]]
    if (!is.list(column) || !identical(column[["column_id"]], model$column_ids[[i]]) ||
        !identical(column[["position"]], i) || !is.list(column[["operands"]]))
      return(NULL)
    if (model$intercept && i == 1L) {
      if (!identical(column[["kind"]], "intercept") || length(column$operands) ||
          !all(model$X[, i] == 1))
        return(NULL)
      next
    }
    if (!identical(column[["kind"]], "component") || !length(column$operands) ||
        length(column[["component_key"]]) != 1L ||
        !column$component_key %in% model$component_keys)
      return(NULL)
    atoms <- lapply(column$operands, function(op) {
      atom <- op[["atom"]]
      if (!is.list(atom) || !is.character(atom[["variable"]]) || length(atom$variable) != 1L ||
          is.na(atom$variable) || !identical(op[["variable"]], atom$variable) ||
          !identical(op[["family"]], atom$family) || length(atom$family) != 1L ||
          !atom$family %in% c("power", "factor", "orthogonal", "natural_spline", "b_spline") ||
          !identical(op[["basis_key"]], .saraRegressionBuilderBasisIdentity(atom)) ||
          (atom$family == "power" && (!.saraOlsSize(atom[["degree"]]) || atom$degree < 1L ||
            !.saraOlsFlag(atom[["centered"]]) || !identical(op[["basis_column"]], as.integer(atom$degree)))))
        return(NULL)
      atom
    })
    if (any(vapply(atoms, is.null, FALSE)) ||
        !identical(.saraRegressionExpansionKey(list(atoms = atoms)), column$component_key))
      return(NULL)
    position <- column[["component_column"]]
    if (!is.integer(position) || length(position) != 1L ||
        is.na(position) || position < 1L)
      return(NULL)
    represented[i] <- column$component_key
    component_positions[i] <- position
    columns[[i]] <- atoms
  }

  # F2 transfers each represented component in its
  # original column order, including aliased columns.
  active <- which(nzchar(represented))
  groups <- split(active, represented[active])
  for (group in groups) {
    if (!identical(component_positions[group],
                   seq_along(group)))
      return(NULL)
  }

  # Validate the selected operand indices against
  # the complete F2 component product. F2 orders the
  # last operand fastest and selects one column
  # for each effective power atom.
  positive_index <- function(value) {
    is.integer(value) && length(value) == 1L &&
      !is.na(value) && value >= 1L
  }

  basis_widths <- new.env(
    hash = TRUE, parent = emptyenv()
  )

  for (group in groups) {
    operands <- lapply(
      model$column_map[group],
      function(column) column$operands
    )

    k <- length(operands[[1L]])

    if (any(lengths(operands) != k))
      return(NULL)

    widths <- numeric(k)

    for (j in seq_len(k)) {
      atom <- operands[[1L]][[j]]$atom

      selected <- integer(length(group))
      basis <- integer(length(group))

      for (i in seq_along(group)) {
        op <- operands[[i]][[j]]

        if (!identical(op$atom, atom) ||
            !positive_index(op[["selected_position"]]) ||
            !positive_index(op[["basis_column"]]))
          return(NULL)

        selected[i] <- op$selected_position
        basis[i] <- op$basis_column
      }

      if (identical(atom$family, "power")) {
        if (any(selected != 1L) ||
            any(basis != atom$degree))
          return(NULL)

        widths[j] <- 1
      } else {
        if (!identical(selected, basis))
          return(NULL)

        widths[j] <- max(selected)

        # The same basis must have the same width
        # in every main effect and interaction.
        key <- operands[[1L]][[j]]$basis_key

        previous <- get0(
          key, envir = basis_widths,
          inherits = FALSE
        )

        if (!is.null(previous) &&
            previous != widths[j])
          return(NULL)

        assign(
          key, widths[j],
          envir = basis_widths
        )
      }
    }

    # Reject incomplete or inconsistent products.
    # Avoid constructing an additional product matrix.
    stride <- 1

    for (j in rev(seq_len(k))) {
      if (widths[j] > length(group) / stride)
        return(NULL)

      expected <- as.integer(
        ((seq_along(group) - 1) %/% stride) %%
          widths[j] + 1
      )

      observed <- vapply(
        operands,
        function(ops) ops[[j]]$selected_position,
        0L
      )

      if (!identical(unname(observed), expected))
        return(NULL)

      stride <- stride * widths[j]
    }

    if (stride != length(group))
      return(NULL)
  }

  attr(columns, "represented") <- unique(represented[nzchar(represented)])
  columns
}
