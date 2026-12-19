# F3-A.1. The declared intercept is part of the model, not a column label.
# model, when supplied, is a cumulative F2 model on the same fit inputs.
.saraRegressionFitMeasures <- function(fit, intercept = NULL, model = NULL,
                                       byte_budget = 128 * 1024^2) {
  invalid <- function(code) .saraRegressionInvalid(code, "fit_measures")
  if (missing(fit) || !is.list(fit) || !.saraOlsSize(fit[["n"]]) ||
      !.saraOlsSize(fit[["p"]]) || length(fit[["code"]]) != 1L ||
      length(fit[["status"]]) != 1L ||
      !fit$status %in% c("ok", "empty_sample", "numerical_failure"))
    return(invalid("invalid_fit"))
  budget <- tryCatch(.saraRegressionBuilderCount(byte_budget, "resources.byte_budget"),
                     error = function(e) NA_real_)
  if (is.na(budget) || budget < 1)
    return(invalid("invalid_resource_budget"))

  if (!is.null(model)) {
    if (!is.list(model) || !.saraOlsFlag(model[["intercept"]]) ||
        (!is.null(intercept) && !identical(intercept, model$intercept)) ||
        !.saraOlsMatrix(model[["X"]], fit$n, fit$p, finite = FALSE) ||
        !identical(model[["original_id"]], fit$original_id) ||
        !.saraOlsVector(model[["y"]], fit$n) ||
        !identical(as.double(model$y), fit$y, num.eq = FALSE) ||
        !identical(model[["column_ids"]], fit$column_names) ||
        !identical(colnames(model$X), fit$column_names))
      return(invalid("incompatible_model_metadata"))
    intercept <- model$intercept
  }
  if (!.saraOlsFlag(intercept))
    return(invalid("invalid_intercept_declaration"))

  structural <- function(value) .saraFitMeasureValue(value, resolution =
    if (value == 0) "certified_zero" else "resolved")
  fields <- c("tss", "r", "r_squared", "adjusted_r_squared", "rmse",
              "log_likelihood", "aic", "bic", "f", "p", "log_p")
  measures <- setNames(rep(list(.saraFitMeasureMissing(fit$code)), length(fields)), fields)
  measures$n <- structural(fit$n)
  out <- list(status = "ok", code = "ok", intercept = intercept,
              tss_convention = if (intercept) "centered" else "uncentered")
  if (fit$status != "ok") {
    absent <- .saraFitMeasureMissing(fit$code, "no_fit")
    measures[fields] <- list(absent)
    measures[c("rank", "df_residual", "df_total", "df_model", "parameters")] <- list(absent)
    if (fit$status == "empty_sample") {
      measures$rank <- measures$df_residual <- measures$df_total <- structural(0)
    }
    out$status <- "no_fit"
    out$code <- fit$code
    return(c(out, list(measures = measures)))
  }

  n <- fit$n
  rank <- fit[["rank"]]
  if (!.saraOlsSize(rank) || rank > min(n, fit$p) ||
      !.saraOlsSize(fit[["df_residual"]]) || fit$df_residual != n - rank)
    return(invalid("invalid_fit"))
  df <- fit$df_residual
  df_null <- as.integer(intercept)
  df_total <- n - df_null
  increment <- rank - df_null
  measures$rank <- structural(rank)
  measures$df_residual <- structural(df)
  measures$df_total <- structural(df_total)
  measures$df_model <- if (increment >= 0L) structural(increment) else
    .saraFitMeasureMissing("null_rank_exceeds_effective_rank", "not_applicable")
  measures$parameters <- structural(as.double(rank) + 1)

  # Reserve separately for validation of the packed QR and for response
  # expansions and the D65 workspace on effective columns.
  validation <- .saraRegressionBuilderResourcePlan(
    n, fit$p, budget, matrix_copies = 2L, include_qr = FALSE)
  remaining <- if (validation$status == "planned") budget - validation$estimated_bytes else 0
  resources <- .saraRegressionBuilderResourcePlan(
    n, rank + as.double(intercept) + 1, max(1, remaining), matrix_copies = 32L)
  if (resources$status != "planned") {
    measures[fields] <- list(.saraFitMeasureMissing("fit_measures_budget_exceeded", "resource_limit"))
    out$status <- "resource_limit"
    out$code <- "fit_measures_budget_exceeded"
    return(c(out, list(measures = measures, resources = resources)))
  }
  if (!isTRUE(tryCatch(.saraOlsIsFit(fit, comparison = TRUE), error = function(e) FALSE)))
    return(invalid("invalid_fit"))
  basis <- fit$comparison_basis$design

  null_axis <- NULL
  if (!is.null(model)) {
    if (!is.null(model[["column_map"]])) {
      columns <- model$column_map
      if (!is.list(columns) || !identical(names(columns), fit$column_names))
        return(invalid("incompatible_model_metadata"))
      declared <- which(vapply(columns, function(column)
        is.list(column) && identical(column[["kind"]], "intercept"), FALSE))
      if (!identical(unname(declared), seq_len(df_null)))
        return(invalid("invalid_intercept_structure"))
    }
    for (j in seq_len(rank)) {
      if (!identical(unname(model$X[, fit$retained[j]]), basis[, j], num.eq = FALSE))
        return(invalid("incompatible_model_metadata"))
    }
    if (intercept) {
      if (fit$p == 0L || !isTRUE(all(model$X[, 1L] == 1)))
        return(invalid("invalid_intercept_structure"))
      null_axis <- model$X[, 1L]
    }
  } else if (intercept) {
    constant <- vapply(seq_len(rank), function(j)
      basis[1L, j] != 0 && all(basis[, j] == basis[1L, j]), FALSE)
    if (!any(constant))
      return(invalid("invalid_intercept_structure"))
    null_axis <- basis[, which(constant)[1L]]
  }

  constant_y <- all(fit$y == fit$y[1L])
  out$diagnostics <- list(
    saturated = df == 0L, rank_zero = rank == 0L, response_constant = constant_y,
    residual_zero = fit$inference_basis$residual_zero,
    practically_perfect = fit$inference_basis$practically_perfect)
  tss <- .saraFitMeasureTss(fit$y, intercept, constant_y)
  measures$tss <- .saraFitMeasureReport(tss$interval, tss$exact)

  recovery_budget <- remaining - resources$estimated_bytes
  rss <- .saraFitMeasureRss(fit, recovery_budget)
  if (isTRUE(rss$invalid))
    return(invalid("invalid_residual_energy"))
  energy <- rss$interval
  missing_rss <- .saraFitMeasureMissing(rss$reason)

  zero <- .saraFitMeasurePoint(0)
  one <- .saraFitMeasurePoint(1)
  tss_zero <- tss$interval$upper$mantissa == 0
  rss_zero <- !is.null(energy) && energy$upper$mantissa == 0
  if (identical(rss$source, "exact_orthogonal_projection"))
    out$diagnostics$residual_zero <- rss_zero
  if (!is.null(rss$recovery_bytes))
    recovery_budget <- recovery_budget - rss$recovery_bytes
  global <- .saraFitMeasureGlobal(fit, null_axis, increment, energy, rss_zero, tss_zero,
                                  recovery_budget)
  if (!is.null(rss$recovery_bytes) || !is.null(global$recovery_bytes))
    resources$recovery_workspace_bytes <- sum(rss$recovery_bytes, global$recovery_bytes)
  cmp <- global$comparison
  gain <- if (identical(cmp$status, "ok") && identical(cmp$nesting_status, "exact") &&
              cmp$geometry_resolution %in% c("resolved", "certified_zero"))
    c(list(center = cmp$rss_increment_geometry), cmp$geometry_bounds)
  # Rank zero and a pure constant effective space share the null's energy.
  same_null <- (!intercept && rank == 0L) ||
    (intercept && rank == 1L && basis[1L, 1L] != 0 && all(basis[, 1L] == basis[1L, 1L]))
  if (tss_zero) {
    measures[c("r", "r_squared", "adjusted_r_squared")] <-
      list(.saraFitMeasureMissing("zero_tss", "degenerate"))
  } else {
    ratio <- if (same_null) one else if (!is.null(energy))
      .saraFitMeasureRatio(energy, tss$interval)
    r2 <- if (same_null) zero else if (rss_zero) one else if (!is.null(ratio))
      .saraFitMeasureComplement(ratio)
    if (!is.null(gain) && (is.null(r2) || r2$lower$mantissa <= 0))
      r2 <- .saraFitMeasureRatio(gain, tss$interval)
    adjusted <- if (df > 0L) {
      if (same_null) zero else if (rss_zero) one else if (!is.null(ratio))
        .saraFitMeasureComplement(.saraFitMeasureRatio(
          ratio, .saraFitMeasurePoint(df), multiplier = df_total))
    }
    measures$r_squared <- if (is.null(r2)) missing_rss else .saraFitMeasureReport(r2)
    measures$adjusted_r_squared <- if (df == 0L)
      .saraFitMeasureMissing("no_residual_df", "not_applicable") else if (is.null(adjusted))
        missing_rss else .saraFitMeasureReport(adjusted)
    measures$r <- if (is.null(r2)) missing_rss else if (r2$upper$mantissa < 0)
      .saraFitMeasureMissing("negative_r_squared", "not_applicable") else if (r2$lower$mantissa < 0)
        .saraFitMeasureMissing("precision_insufficient") else
          .saraFitMeasureReport(.saraFitMeasureRoot(r2))
  }

  measures$rmse <- if (df == 0L)
    .saraFitMeasureMissing("no_residual_df", "not_applicable") else if (is.null(energy))
      missing_rss else .saraFitMeasureReport(.saraFitMeasureRoot(
        .saraFitMeasureRatio(energy, .saraFitMeasurePoint(df))))
  measures[c("log_likelihood", "aic", "bic")] <- if (is.null(energy)) {
    list(missing_rss)
  } else if (rss_zero) {
    list(.saraFitMeasureMissing("zero_rss", "degenerate"))
  } else {
    .saraFitMeasureLikelihood(energy, n, measures$parameters$value)
  }

  measures[names(global$measures)] <- global$measures
  c(out, list(measures = measures, residual_energy = rss,
              comparison = cmp, resources = resources))
}

.saraFitMeasureValue <- function(value = NA_real_, status = "ok", reason = NA_character_,
                                 resolution = "resolved", bounds = NULL) {
  list(value = value, status = status, reason = reason, available = status == "ok",
       resolution = resolution, bounds = bounds)
}

.saraFitMeasureMissing <- function(reason = "precision_insufficient", status = "not_available") {
  .saraFitMeasureValue(status = status, reason = reason, resolution = reason)
}

.saraFitMeasurePoint <- function(value) {
  part <- .saraOlsParts(value, 0)
  list(center = part, lower = part, upper = part)
}

.saraFitMeasureBounds <- function(part, radius) {
  if (part$mantissa == 0)
    return(.saraFitMeasurePoint(0))
  list(center = part,
       lower = .saraOlsParts(part$mantissa * (1 - radius), part$exponent),
       upper = .saraOlsParts(part$mantissa * (1 + radius), part$exponent))
}

.saraFitMeasureReport <- function(interval, exact = NULL) {
  center <- interval$center
  if (interval$lower$mantissa <= 0 && interval$upper$mantissa >= 0) {
    if (interval$lower$mantissa == 0 && interval$upper$mantissa == 0)
      return(.saraFitMeasureValue(0, resolution = "certified_zero", bounds = interval))
    return(.saraFitMeasureValue(status = "precision_insufficient", reason = "sign_unresolved",
                                resolution = "precision_insufficient", bounds = interval))
  }
  result <- if (is.null(exact)) {
    .saraOlsRepresentInterval(center, interval)
  } else {
    .saraOlsBoundary(exact, 1, NULL, NULL, NULL)
  }
  .saraFitMeasureValue(result$value, result$status, result$reason,
                        if (identical(result$reason, "representation_uncertain"))
                          "representation_uncertain" else "resolved", interval)
}

.saraFitMeasureTss <- function(y, centered, constant) {
  if ((centered && constant) || all(y == 0))
    return(list(interval = .saraFitMeasurePoint(0)))
  y <- .saraOlsParts(y, 0)
  top <- .saraOlsProductExpansion(y, y)
  bottom <- .saraOlsParts(1, 0)
  if (centered) {
    # Keep the numerator exact through cancellation, including when
    # differences between adjacent doubles are small relative to their mean.
    bottom <- .saraOlsParts(length(y$mantissa), 0)
    total <- .saraOlsCompactExpansion(y$mantissa, y$exponent)
    top <- .saraOlsComparisonSum(.saraOlsMultiplyExpansions(top, bottom),
                                .saraOlsMultiplyExpansions(total, total),
                                -1, expansion = TRUE)
  }
  center <- .saraOlsEnergyTerm(top, bottom)$center
  list(interval = .saraFitMeasureBounds(center, 16 * .Machine$double.eps),
       exact = list(top = top, bottom = bottom))
}

.saraFitMeasureRss <- function(fit, recovery_budget = 0) {
  state <- fit$availability$rss
  provenance <- fit[["residual_certificate"]][["rss"]]
  resolved <- fit$resolution$rss
  method <- fit$resolution[["method"]]
  if (length(method) != 1L ||
      !method %in% c("qr", "isolated_columns", "exact_projection", "disjoint_support"))
    return(list(invalid = TRUE))
  result <- list(status = state$status, reason = state$reason,
                 resolution = resolved, interval = NULL, source = "F1-C")
  if (resolved == "certified_zero") {
    parts <- .saraOlsFitRssParts(fit)
    if (!isTRUE(fit$inference_basis$residual_zero) || parts$mantissa != 0)
      result$invalid <- TRUE
    else
      result$interval <- .saraFitMeasurePoint(0)
    return(result)
  }
  if (resolved != "resolved") {
    if (resolved == "precision_insufficient" && fit$df_residual > 0L &&
        identical(method, "qr") && identical(state$reason, "precision_insufficient")) {
      recovered <- .saraInferenceOrthogonalEnergy(fit, recovery_budget)
      if (!is.null(recovered)) {
        interval <- recovered$interval
        zero <- interval$upper$mantissa == 0
        report <- .saraFitMeasureReport(interval,
          list(top = recovered$exact, bottom = .saraOlsParts(1, 0)))
        return(list(status = report$status, reason = report$reason,
                    resolution = if (zero) "certified_zero" else "resolved",
                    value = report$value, interval = interval,
                    source = "exact_orthogonal_projection", recovery_bytes = recovered$bytes))
      }
    }
    return(result)
  }
  if (isTRUE(fit$inference_basis$residual_zero) ||
      (state$status == "ok" && fit$rss <= 0)) {
    result$invalid <- TRUE
    return(result)
  }

  padding <- 16 * .Machine$double.eps
  if (!is.null(provenance)) {
    center <- .saraOlsParts(fit$rss, 0)
    radius <- provenance$error_bound / fit$rss + padding
    result$source <- "R03-C.3"
  } else {
    center <- .saraOlsFitRssParts(fit)
    amplitude <- fit$resolution[["relative_residual_bound"]]
    if (!.saraOlsVector(amplitude, 1L, finite = FALSE) ||
        is.na(amplitude) || amplitude < 0 ||
        !.saraOlsValidParts(center, 1L) || center$mantissa < 0) {
      result$invalid <- TRUE
      return(result)
    }
    # The recovered projection parts come from checked expansions.
    radius <- if (method %in% c("exact_projection", "disjoint_support"))
      .saraOlsRoundoff(8 * fit$n + 32) else amplitude * (2 + amplitude)
    radius <- radius + padding
  }
  if (center$mantissa <= 0 || !is.finite(radius) || radius >= 1) {
    if (is.na(result$reason))
      result$reason <- "precision_insufficient"
    return(result)
  }
  result$interval <- .saraFitMeasureBounds(center, radius)
  if (state$status == "ok") {
    endpoints <- lapply(result$interval[c("lower", "upper")], .saraOlsRestoreTerms)
    lo <- endpoints$lower$value
    hi <- endpoints$upper$value
    if (isTRUE(lo > fit$rss) || isTRUE(hi < fit$rss))
      result$invalid <- TRUE
  }
  result
}

.saraFitMeasureRatio <- function(a, b, multiplier = 1) {
  divide <- function(x, y, direction) {
    .saraOlsParts((x$mantissa / y$mantissa * multiplier) *
                    (1 + direction * 8 * .Machine$double.eps),
                  x$exponent - y$exponent)
  }
  list(center = divide(a$center, b$center, 0),
       lower = divide(a$lower, b$upper, -1), upper = divide(a$upper, b$lower, 1))
}

.saraFitMeasureComplement <- function(interval) {
  one <- .saraOlsParts(1, 0)
  negative <- function(p) .saraOlsParts(-p$mantissa, p$exponent)
  list(center = .saraOlsComparisonSum(one, interval$center, -1),
       lower = .saraOlsComparisonEndpoint(one, negative(interval$upper), -1),
       upper = .saraOlsComparisonEndpoint(one, negative(interval$lower), 1))
}

.saraFitMeasureRoot <- function(interval) {
  root <- function(part, direction) {
    half <- floor(part$exponent / 2)
    .saraOlsParts(sqrt(part$mantissa * 2^(part$exponent - 2 * half)) *
                    (1 + direction * 8 * .Machine$double.eps), half)
  }
  list(center = root(interval$center, 0), lower = root(interval$lower, -1),
       upper = root(interval$upper, 1))
}

.saraFitMeasureLikelihood <- function(rss, n, k) {
  log_energy <- function(part) log(part$mantissa) + part$exponent * log(2)
  center <- log_energy(rss$center) - log(n) + log(2 * pi) + 1
  lo <- log_energy(rss$lower) - log(n) + log(2 * pi) + 1
  hi <- log_energy(rss$upper) - log(n) + log(2 * pi) + 1
  # Include evaluation of the elementary functions and cancellation
  # against the Gaussian constant or the information-criterion penalty.
  padding <- 32 * .Machine$double.eps *
    (abs(rss$center$exponent) + log(n) + 8)
  criterion <- function(factor, penalty) {
    endpoints <- sort(factor * c(lo - padding, hi + padding))
    guard <- 8 * .Machine$double.eps * (max(abs(endpoints)) + abs(penalty))
    .saraFitMeasureReport(list(center = .saraOlsParts(factor * center + penalty, 0),
      lower = .saraOlsParts(endpoints[1L] + penalty - guard, 0),
      upper = .saraOlsParts(endpoints[2L] + penalty + guard, 0)))
  }
  list(log_likelihood = criterion(-n / 2, 0), aic = criterion(n, 2 * k),
       bic = criterion(n, log(n) * k))
}

# F3-N11: authorization of a scaled inferential ratio.
# This does not change the original D65 permissions.
.saraFitMeasureScaledEligible <- function(cmp, fit, rss, increment) {

  eq <- function(x, y) identical(x, y)

  positive_interval <- function(x) {
    if (!is.list(x) ||
        !all(c("center", "lower", "upper") %in% names(x)))
      return(FALSE)

    valid <- vapply(
      x[c("center", "lower", "upper")],
      function(p) {
        isTRUE(.saraOlsValidParts(p, 1L)) &&
          isTRUE(p$mantissa > 0)
      },
      logical(1)
    )

    if (!all(valid))
      return(FALSE)

    # Canonical binary parts: compare exponent first,
    # then mantissa, without materialization or logarithms.
    canonical <- lapply(
      x[c("lower", "center", "upper")],
      function(p) .saraOlsParts(p$mantissa, p$exponent)
    )

    valid <- vapply(canonical, function(p) {
      isTRUE(.saraOlsValidParts(p, 1L)) &&
        isTRUE(p$mantissa >= 1 && p$mantissa < 2) &&
        isTRUE(is.finite(p$exponent)) &&
        isTRUE(p$exponent == floor(p$exponent))
    }, logical(1))

    if (!all(valid))
      return(FALSE)

    leq <- function(a, b) {
      a$exponent < b$exponent ||
        (a$exponent == b$exponent &&
           a$mantissa <= b$mantissa)
    }

    leq(canonical$lower, canonical$center) &&
      leq(canonical$center, canonical$upper)
  }

  range_only <- function(x) {
    is.list(x) &&
      eq(x$status, "out_of_range") &&
      length(x$reason) == 1L &&
      isTRUE(x$reason %in% c("overflow", "underflow"))
  }

  available_or_range <- function(x) {
    is.list(x) &&
      (eq(x$status, "ok") || range_only(x))
  }

  if (!eq(cmp$status, "ok") ||
      !eq(cmp$code, "ok") ||
      !isTRUE(cmp$nested) ||
      !eq(cmp$nesting_status, "exact") ||
      !eq(cmp$geometry_resolution, "resolved") ||
      !eq(cmp$rss_arithmetic_status, "compatible_with_budget") ||
      !eq(cmp$correction_relevance, "certified_zero"))
    return(FALSE)

  if (!isTRUE(increment > 0) ||
      !isTRUE(fit$df_residual > 0) ||
      !isTRUE(cmp$df_incremental == increment) ||
      !isTRUE(cmp$df_residual == fit$df_residual))
    return(FALSE)

  if (!identical(names(cmp$rss_resolution), c("reduced", "full")) ||
      !all(cmp$rss_resolution == "resolved"))
    return(FALSE)

  losses <- unlist(cmp$fit_losses, use.names = FALSE)

  if (!length(losses) ||
      anyNA(losses) ||
      !all(is.finite(losses)) ||
      !all(losses == 0))
    return(FALSE)

  if (!available_or_range(cmp$rss_availability$reduced) ||
      !available_or_range(cmp$rss_availability$full) ||
      !available_or_range(cmp$residual_variance_availability))
    return(FALSE)

  if (!eq(fit$inference_basis$status, "available") &&
      !eq(fit$inference_basis$status, "variance_out_of_range"))
    return(FALSE)

  if (isTRUE(fit$inference_basis$residual_zero) ||
      isTRUE(fit$inference_basis$practically_perfect))
    return(FALSE)

  # A failed original permission may be recovered only
  # when the associated obstruction is representability.
  if (!isTRUE(cmp$hierarchical_numerator_eligible)) {
    if (!range_only(list(status = cmp$delta_status,
                         reason = cmp$delta_reason)))
      return(FALSE)
  }

  if (!isTRUE(cmp$residual_denominator_available)) {
    if (!range_only(cmp$residual_variance_availability))
      return(FALSE)
  }

  gain <- c(
    list(center = cmp$rss_increment_geometry),
    cmp$geometry_bounds
  )

  positive_interval(gain) && positive_interval(rss)
}

.saraFitMeasureGlobal <- function(fit, null_axis, increment, rss, zero_rss, zero_tss,
                                  recovery_budget = 0) {
  out <- function(reason, status = "not_available", comparison = NULL) {
    missing <- .saraFitMeasureMissing(reason, status)
    list(measures = list(f = missing, p = missing, log_p = missing), comparison = comparison)
  }
  if (increment <= 0L)
    return(out("no_positive_rank_increment", "not_applicable"))
  if (fit$df_residual == 0L)
    return(out("no_residual_df", "not_applicable"))
  if (zero_rss || zero_tss)
    return(out(if (zero_rss) "zero_rss" else "zero_tss", "degenerate"))

  # Build only the canonical null on the already frozen rows and response.
  design <- if (is.null(null_axis)) matrix(numeric(), fit$n, 0L) else
    matrix(null_axis, fit$n, 1L)
  null <- .saraRegressionFit(design, fit$y, fit$original_id)
  cmp <- .saraRegressionCompare(null, fit)
  ordinary <- isTRUE(cmp$hierarchical_numerator_eligible) &&
    isTRUE(cmp$residual_denominator_available) && !is.null(rss)

  scaled <- !ordinary &&
    .saraFitMeasureScaledEligible(cmp, fit, rss, increment)

  normalization <- if (!ordinary && !scaled && identical(cmp$geometry_resolution, "resolved"))
    .saraHierarchicalNormalize(null, fit, cmp,
      c(list(center = cmp$rss_increment_geometry), cmp$geometry_bounds), recovery_budget)
  if (!ordinary && !scaled && is.null(normalization)) {
    if (!isTRUE(cmp$hierarchical_numerator_eligible))
      return(out(if (cmp$code == "ok") cmp$delta_reason else cmp$code, comparison = cmp))
    return(out("residual_denominator_unavailable", comparison = cmp))
  }

  # Record the F3 authorization in the returned copy only.
  # Original D65 fields and permissions remain unchanged.
  cmp$f3_inference_authorization <- if (scaled) "N11_scaled_ratio" else
    if (is.null(normalization)) "D65_original" else "D65_exact_response_scale"
  if (!is.null(normalization)) {
    rss <- normalization$energy
    recovery_budget <- recovery_budget - normalization$workspace_bytes
    normalization$energy <- NULL
    cmp$f3_inference_normalization <- normalization
  }

  if (cmp$geometry_resolution == "certified_zero") {
    zero <- .saraFitMeasureReport(.saraFitMeasurePoint(0))
    return(list(measures = list(f = zero, p = .saraFitMeasureReport(.saraFitMeasurePoint(1)),
                                log_p = zero), comparison = cmp))
  }
  gain <- c(list(center = cmp$rss_increment_geometry), cmp$geometry_bounds)
  ratio <- function(energy) .saraFitMeasureRatio(
    .saraFitMeasureRatio(gain, .saraFitMeasurePoint(increment)),
    .saraFitMeasureRatio(energy, .saraFitMeasurePoint(fit$df_residual)))
  f <- ratio(rss)
  statistic <- .saraInferenceReport(f, 1e-5)

  if (scaled && isTRUE(statistic$available)) {
    endpoints <- lapply(f[c("lower", "upper")],
                        .saraOlsRestoreTerms)
    values <- vapply(endpoints, function(x) x$value, numeric(1))
    valid <- all(vapply(endpoints, function(x)
      identical(x$status, "ok"), logical(1))) &&
      all(is.finite(values)) &&
      isTRUE(statistic$value > 0) &&
      isTRUE(values[1L] <= statistic$value) &&
      isTRUE(values[2L] >= statistic$value) &&
      isTRUE(max(abs(values / statistic$value - 1)) <= 1e-5)

    if (!valid)
      statistic <- .saraFitMeasureMissing("precision_insufficient")
  }

  # The upper tail is monotone on the admitted F enclosure. Its own
  # precision and representability checks are independent of those for F.
  tail <- .saraInferenceTail(f, df = fit$df_residual, alpha = 0.05, q = increment)
  recovery_bytes <- if (is.null(normalization)) 0 else normalization$workspace_bytes
  needs_precision <- function(x) !x$available &&
    x$reason %in% c("relative_uncertainty", "sign_unresolved", "tail_unresolved")
  if (needs_precision(statistic) || needs_precision(tail$p) || needs_precision(tail$log_p)) {
    recovered <- .saraInferenceNarrowEnergy(fit, rss, recovery_budget)
    if (!is.null(recovered)) {
      recovery_bytes <- recovery_bytes + recovered$bytes
      refined <- ratio(recovered$interval)
      refined_tail <- .saraInferenceTail(refined, df = fit$df_residual, alpha = 0.05, q = increment)
      for (field in c("p", "log_p")) {
        if (!tail[[field]]$available && refined_tail[[field]]$available)
          tail[[field]] <- refined_tail[[field]]
      }
      refined_f <- .saraInferenceReport(refined, 1e-5)
      if (refined_f$available && !statistic$available)
        statistic <- refined_f
    }
  }
  result <- list(measures = list(f = statistic, p = tail$p, log_p = tail$log_p), comparison = cmp)
  if (recovery_bytes > 0)
    result$recovery_bytes <- recovery_bytes
  result
}
