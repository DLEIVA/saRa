# D125: explicit planning allowances for persistent
# inference results. These are not physical RAM bounds.

.saraHierarchicalResultReserve <- function() {
  128 * 1024
}

# D125: contribution metadata grows with the
# number of observations and evaluated columns.
# These are provisional planning allowances.

.saraContributionResultReserve <- function(
    rows, columns) {

  .saraRegressionBuilderAdd(
    2 * .saraHierarchicalResultReserve(),
    .saraRegressionBuilderAdd(
      .saraRegressionBuilderMultiply(rows, 16),
      .saraRegressionBuilderMultiply(columns, 512)
    )
  )
}

.saraHierarchicalResourcePlan <- function(
    rows, columns, budget, copies,
    result_reserve =
      .saraHierarchicalResultReserve()) {

  .saraRegressionSpecResult({

    plan <- .saraRegressionBuilderResourcePlan(
      rows, columns, budget,
      matrix_copies = copies
    )

    if (is.null(plan$estimated_bytes))
      return(plan)

    workspace <- plan$estimated_bytes

    estimated <- .saraRegressionBuilderAdd(
      workspace, result_reserve
    )

    plan$workspace_bytes <- workspace
    plan$result_reserve_bytes <- result_reserve
    plan$estimated_bytes <- estimated

    if (estimated > budget)
      plan$blockers <- union(
        plan$blockers,
        "resource_byte_budget_exceeded"
      )

    plan$status <- if (length(plan$blockers))
      "resource_limit" else "planned"

    plan
  })
}

.saraHierarchicalSequencePlan <- function(
    fits, budget) {

  .saraRegressionSpecResult({

    count <- length(fits) - 1L

    reserve <- .saraHierarchicalResultReserve()

    overhead <- .saraRegressionBuilderAdd(
      4096,
      .saraRegressionBuilderMultiply(
        count, 256
      )
    )

    persistent <- 0
    peak <- overhead
    blockers <- character()

    for (i in seq_len(count)) {

      reduced <- fits[[i]]
      full <- fits[[i+1L]]

      columns <- .saraRegressionBuilderAdd(
        .saraRegressionBuilderAdd(
          reduced$p, full$p
        ),
        2
      )

      plan <- .saraHierarchicalResourcePlan(
        max(reduced$n, full$n),
        columns, budget, 40L
      )

      if (is.null(plan$estimated_bytes))
        return(plan)

      needed <- .saraRegressionBuilderAdd(
        overhead,
        .saraRegressionBuilderAdd(
          persistent, plan$estimated_bytes
        )
      )

      peak <- max(peak, needed)

      persistent <- .saraRegressionBuilderAdd(
        persistent, reserve
      )

      blockers <- union(
        blockers, plan$blockers
      )
    }

    if (peak > budget)
      blockers <- union(
        blockers,
        "aggregate_resource_budget_exceeded"
      )

    list(
      status = if (length(blockers))
        "resource_limit" else "planned",
      blockers = blockers,
      estimated_bytes = peak,
      persistent_reserve_bytes = persistent,
      overhead_bytes = overhead,
      byte_budget = budget,
      comparisons = count,
      matrix_allocated = FALSE,
      fit_authorized = FALSE
    )
  })
}


# F3-A.4: classical hierarchical inference.
# Consume D65 permissions without changing either effective fit.

.saraRegressionHierarchical <- function(
    reduced, full, intercept,
    alpha = 0.05,
    byte_budget = 128 * 1024^2) {

  invalid <- function(code)
    .saraRegressionInvalid(code, "hierarchical")

  if (!.saraOlsFlag(intercept))
    return(invalid("invalid_intercept_declaration"))

  if (!.saraOlsVector(alpha, 1L) ||
      alpha <= 0 || alpha >= 1)
    return(invalid("invalid_probability_level"))

  budget <- tryCatch(
    .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"),
    error = function(e) NA_real_
  )

  if (is.na(budget) || budget < 1)
    return(invalid("invalid_resource_budget"))

  for (fit in list(reduced, full)) {
    if (!is.list(fit) ||
        !.saraOlsSize(fit[["n"]]) ||
        !.saraOlsSize(fit[["p"]]))
      return(invalid("invalid_fit"))
  }

  fields <- c(
    "delta_rss", "delta_r_squared",
    "semipartial_r_squared",
    "partial_r_squared", "f", "p", "log_p"
  )

  absent <- function(reason, status = "not_available")
    .saraFitMeasureMissing(reason, status)

  result <- function(
      status, code, comparison = NULL,
      resources = NULL) {

    list(
      status = status,
      code = code,
      intercept = intercept,
      comparison = comparison,
      resources = resources,
      measures = setNames(
        rep(list(absent(code)), length(fields)),
        fields
      ),
      decision = list(
        status = "unresolved", reject = NA
      ),
      inference_source = "none"
    )
  }

  # Conservative admission for both fit validations
  # and D65 comparison workspaces.
  resources <- .saraHierarchicalResourcePlan(
    max(reduced$n, full$n),
    as.double(reduced$p) + full$p + 2,
    budget, 40L
  )

  if (resources$status != "planned")
    return(result(
      "resource_limit",
      "hierarchical_budget_exceeded",
      resources = resources
    ))

  valid <- function(fit)
    isTRUE(tryCatch(
      .saraOlsIsFit(fit, comparison = TRUE),
      error = function(e) FALSE
    ))

  if (!valid(reduced) || !valid(full))
    return(invalid("invalid_fit"))

  # The existing D65 workspace has priority.
  # Only the unreserved remainder can be offered
  # to the complementary exact certificate.

  base_bytes <- resources$estimated_bytes

  exact_budget <- if (
      length(base_bytes)==1L &&
      is.finite(base_bytes) &&
      base_bytes>=0 &&
      base_bytes<=budget)
    min(32*1024^2,budget-base_bytes)
  else 0

  cmp <- .saraRegressionCompare(
    reduced, full,
    exact_nesting_budget=exact_budget
  )

  certificate <- cmp$exact_nesting_certificate

  if (!is.null(certificate)) {

    exact_bytes <- if (
        identical(
          certificate$resources$status,
          "planned"
        ))
      certificate$resources$estimated_bytes
    else 0

    resources$base_estimated_bytes <- base_bytes
    resources$exact_nesting_workspace <- exact_bytes
    resources$exact_nesting_budget <- exact_budget

    resources$estimated_bytes <-
      base_bytes+exact_bytes
  }

  out <- result(
    cmp$status, cmp$code, cmp, resources
  )

  if (!identical(cmp$status, "ok") ||
      !identical(cmp$nesting_status, "exact"))
    return(out)

  # A declared intercept must belong to both
  # effective model spaces. Use the same
  # conservative constant-axis check as A.1.
  has_constant <- function(fit) {
    A <- fit$comparison_basis$design
    any(vapply(seq_len(ncol(A)), function(j)
      A[1L, j] != 0 &&
        all(A[, j] == A[1L, j]), FALSE))
  }

  if (intercept &&
      (!has_constant(reduced) ||
       !has_constant(full)))
    return(invalid("invalid_intercept_structure"))

  if (!cmp$geometry_resolution %in%
      c("resolved", "certified_zero"))
    return(out)

  gain <- c(
    list(center = cmp$rss_increment_geometry),
    cmp$geometry_bounds
  )

  zero_gain <- identical(
    cmp$geometry_resolution, "certified_zero"
  )

  if (zero_gain)
    gain <- .saraFitMeasurePoint(0)

  if (!zero_gain && gain$lower$mantissa <= 0)
    return(out)

  out$measures$delta_rss <-
    .saraFitMeasureValue(
      cmp$delta_rss,
      cmp$delta_status,
      cmp$delta_reason,
      cmp$geometry_resolution,
      gain
    )

  rr <- .saraFitMeasureRss(reduced)
  rf <- .saraFitMeasureRss(full)

  if (isTRUE(rr$invalid) || isTRUE(rf$invalid))
    return(invalid("invalid_residual_energy"))

  tss <- .saraFitMeasureTss(
    full$y, intercept,
    all(full$y == full$y[1L])
  )

  ratio <- function(denominator, reason) {

    if (is.null(denominator))
      return(absent(reason))

    if (denominator$upper$mantissa == 0)
      return(absent(reason, "degenerate"))

    if (denominator$lower$mantissa <= 0)
      return(absent("denominator_unresolved"))

    bounds <- if (zero_gain)
      .saraFitMeasurePoint(0) else
      .saraFitMeasureRatio(gain, denominator)

    .saraInferenceReport(bounds)
  }

  out$measures$delta_r_squared <- ratio(
    tss$interval, "zero_tss"
  )

  out$measures$semipartial_r_squared <-
    out$measures$delta_r_squared

  out$measures$partial_r_squared <- ratio(
    rr$interval,
    if (is.null(rr$interval))
      "reduced_rss_unavailable" else "zero_reduced_rss"
  )

  q <- cmp$df_incremental
  df <- full$df_residual

  withhold <- function(reason, status) {
    out$measures[c("f", "p", "log_p")] <-
      list(absent(reason, status))
    out
  }

  if (q <= 0L)
    return(withhold(
      "no_positive_rank_increment", "not_applicable"
    ))

  if (df <= 0L)
    return(withhold(
      "no_residual_df", "not_applicable"
    ))

  ordinary <- isTRUE(cmp$hierarchical_eligible)
  scaled <- !ordinary && .saraFitMeasureScaledEligible(cmp, full, rf$interval, q)
  normalization <- if (!ordinary && !scaled && !zero_gain)
    .saraHierarchicalNormalize(reduced, full, cmp, gain,
                               budget - resources$estimated_bytes)
  full_energy <- if (is.null(normalization)) rf$interval else normalization$energy

  if (is.null(full_energy))
    return(withhold(
      "residual_energy_unavailable", "not_available"
    ))

  if (full_energy$upper$mantissa == 0)
    return(withhold("zero_rss", "degenerate"))

  if (full_energy$lower$mantissa <= 0)
    return(withhold(
      "residual_energy_unresolved", "not_available"
    ))

  if (!ordinary && !scaled && is.null(normalization))
    return(withhold(
      "hierarchical_permission_denied",
      "not_available"
    ))

  out$inference_source <- if (scaled) "N11" else "D65"
  if (!is.null(normalization)) {
    normalization$energy <- NULL
    out$inference_normalization <- normalization
    out$resources$normalization_workspace <- normalization$workspace_bytes
    out$resources$estimated_bytes <- out$resources$estimated_bytes + normalization$workspace_bytes
  }

  f_bounds <- if (zero_gain)
    .saraFitMeasurePoint(0) else
    .saraFitMeasureRatio(
      gain, full_energy,
      multiplier = df / q
    )

  out$measures$f <-
    .saraInferenceReport(f_bounds, 1e-5)

  # A certified zero F has an exact upper tail.
  if (zero_gain) {

    out$measures$p <-
      .saraInferenceReport(.saraFitMeasurePoint(1))

    out$measures$log_p <-
      .saraInferenceReport(.saraFitMeasurePoint(0))

    out$decision <- list(
      status = "resolved", reject = FALSE
    )

  } else {

    # Tail availability is independent of the
    # binary64 materialization of the F statistic.
    tail <- .saraInferenceTail(
      f_bounds, df = df, alpha = alpha, q = q
    )

    out$measures$p <- tail$p
    out$measures$log_p <- tail$log_p
    out$decision <- tail$decision
  }

  out
}

# Reapply D65 in exactly rescaled response units on the same effective axes.
# The original comparison still governs nesting and retains its permissions.
.saraHierarchicalNormalize <- function(reduced, full, cmp, gain, byte_budget) {
  if (!identical(cmp$code, "ok") || !isTRUE(cmp$nested) ||
      cmp$correction_relevance != "certified_zero" ||
      !full$availability$sigma2$status %in% c("precision_insufficient", "out_of_range") ||
      !all(vapply(list(reduced, full), function(fit)
        fit$row_space == "full" && fit$rank > 0L && fit$rank <= 8L && fit$n <= 256L, FALSE)))
    return(NULL)

  response <- .saraOlsParts(full$y, 0)
  active <- response$mantissa != 0
  if (!any(active))
    return(NULL)
  power <- max(response$exponent[active])
  if (power == 0)
    return(NULL)
  scaled <- .saraOlsRestore(response$mantissa, response$exponent - power)
  if (any(scaled$status != "ok"))
    return(NULL)
  y <- scaled$value
  parts <- .saraOlsParts(y, 0)
  if (any(parts$mantissa != response$mantissa) ||
      any(parts$exponent[active] != response$exponent[active] - power))
    return(NULL)

  plan <- .saraHierarchicalResourcePlan(full$n, reduced$p + full$p + 2, byte_budget, 40L)
  if (plan$status != "planned")
    return(NULL)
  remaining <- byte_budget - plan$estimated_bytes
  rr <- .saraInferenceOrthogonalEnergy(reduced, remaining)
  rf <- .saraInferenceOrthogonalEnergy(full, remaining)
  if (is.null(rr) || is.null(rf) || rf$interval$lower$mantissa <= 0)
    return(NULL)
  exact_gain <- .saraOlsComparisonSum(rr$exact, rf$exact, -1, expansion = TRUE)
  if (!.saraInferenceContainsTerms(gain, exact_gain))
    return(NULL)

  fit_scaled <- function(fit) {
    X <- fit$comparison_basis$design[, order(fit$retained), drop = FALSE]
    colnames(X) <- fit$column_names
    candidate <- .saraRegressionFit(X, y, fit$original_id)
    fields <- c("n", "p", "rank", "df_residual", "retained", "discarded", "tolerance",
                "qr", "scales", "original_id", "comparison_basis")
    if (candidate$status == "ok" && identical(candidate[fields], fit[fields], num.eq = FALSE))
      candidate
  }
  r <- fit_scaled(reduced)
  f <- fit_scaled(full)
  if (is.null(r) || is.null(f))
    return(NULL)
  normalized <- .saraRegressionCompare(r, f)
  if (!isTRUE(normalized$hierarchical_eligible) || normalized$nesting_status != "exact" ||
      normalized$df_incremental != cmp$df_incremental || normalized$df_residual != cmp$df_residual ||
      normalized$geometry_resolution != "resolved" || normalized$correction_relevance != "certified_zero")
    return(NULL)

  # With A fixed and y* = 2^-power y, the two squared residual norms
  # and their difference scale by 2^(-2 power). Test that the exact
  # transported energies belong to all three normalized D65 enclosures.
  contains_scaled <- function(interval, exact) {
    exact$exponent <- exact$exponent - 2 * power
    .saraInferenceContainsTerms(interval, exact)
  }
  if (!contains_scaled(.saraFitMeasureRss(r)$interval, rr$exact) ||
      !contains_scaled(.saraFitMeasureRss(f)$interval, rf$exact) ||
      !contains_scaled(normalized$geometry_bounds, exact_gain))
    return(NULL)

  list(energy = rf$interval, response_power = power, authorization = "D65",
       workspace_bytes = plan$estimated_bytes + max(rr$bytes, rf$bytes))
}


.saraRegressionBlocks <- function(
    fits, intercept,
    alpha = 0.05,
    byte_budget = 128 * 1024^2) {

  invalid <- function(code)
    .saraRegressionInvalid(code, "blocks")

  if (!is.list(fits) || length(fits) < 2L)
    return(invalid("invalid_block_sequence"))

  if (!.saraOlsFlag(intercept))
    return(invalid(
      "invalid_intercept_declaration"
    ))

  if (!.saraOlsVector(alpha, 1L) ||
      alpha <= 0 || alpha >= 1)
    return(invalid(
      "invalid_probability_level"
    ))

  budget <- tryCatch(
    .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    ),
    error = function(e) NA_real_
  )

  if (is.na(budget) || budget < 1)
    return(invalid("invalid_resource_budget"))

  for (fit in fits) {

    if (!is.list(fit) ||
        !.saraOlsSize(fit[["n"]]) ||
        !.saraOlsSize(fit[["p"]]))
      return(invalid("invalid_fit"))
  }

  resources <- .saraHierarchicalSequencePlan(
    fits, budget
  )

  if (!identical(resources$status, "planned"))
    return(list(
      status = "resource_limit",
      code = "block_sequence_budget_exceeded",
      comparisons = NULL,
      resources = resources
    ))

  comparisons <- vector(
    "list", length(fits)-1L
  )

  reserve <- .saraHierarchicalResultReserve()

  for (i in seq_along(comparisons)) {

    remaining <- budget -
      resources$overhead_bytes -
      (i-1)*reserve

    result <- .saraRegressionHierarchical(
      fits[[i]], fits[[i+1L]],
      intercept = intercept,
      alpha = alpha,
      byte_budget = remaining
    )

    if (as.numeric(object.size(result)) >
        reserve)
      return(list(
        status = "resource_limit",
        code = "block_result_reserve_exceeded",
        comparisons = NULL,
        resources = resources
      ))

    comparisons[[i]] <- result
  }

  names(comparisons) <- paste0(
    seq_len(length(fits)-1L), "_",
    seq.int(2L, length(fits))
  )

  complete <- all(vapply(
    comparisons,
    function(x) identical(x$status, "ok"),
    FALSE
  ))

  list(
    status = if (complete) "ok" else "partial",
    code = if (complete) "ok" else
      "comparison_unavailable",
    comparisons = comparisons,
    resources = resources
  )
}

# F3-A.4: contributions based on evaluated F2 columns.
# No resampling, recoding or reevaluation of bases.

.saraRegressionContribution <- function(
    fit, model, target,
    kind = "predictor",
    alpha = 0.05,
    byte_budget = 128 * 1024^2) {

  invalid <- function(code)
    .saraRegressionInvalid(code, "contribution")

  if (!is.character(kind) ||
      length(kind) != 1L || is.na(kind) ||
      !kind %in% c("term", "predictor"))
    return(invalid("invalid_contribution_kind"))

  if (!is.character(target) ||
      length(target) != 1L ||
      is.na(target) || !nzchar(target))
    return(invalid("invalid_contribution_target"))

  if (!.saraOlsVector(alpha, 1L) ||
      alpha <= 0 || alpha >= 1)
    return(invalid("invalid_probability_level"))

  budget <- tryCatch(
    .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"),
    error = function(e) NA_real_
  )

  if (is.na(budget) || budget < 1)
    return(invalid("invalid_resource_budget"))

  if (!is.list(fit) ||
      !.saraOlsSize(fit[["n"]]) ||
      !.saraOlsSize(fit[["p"]]))
    return(invalid("invalid_fit"))

  resources <- .saraRegressionSpecResult({

    reserve <- .saraContributionResultReserve(
      fit$n, fit$p
    )

    .saraHierarchicalResourcePlan(
      fit$n,
      2 * as.double(fit$p) + 2,
      budget, 60L,
      result_reserve = reserve
    )
  })

  if (!identical(resources$status, "planned"))
    return(list(
      status = "resource_limit",
      code = "contribution_budget_exceeded",
      resources = resources
    ))

  valid <- isTRUE(tryCatch(
    .saraOlsIsFit(fit, comparison = TRUE),
    error = function(e) FALSE
  ))

  if (!valid)
    return(invalid("invalid_fit"))

  atoms <- tryCatch(
    .saraInferenceModelColumns(fit, model),
    error = function(e) NULL
  )

  if (is.null(atoms))
    return(invalid("incompatible_model_metadata"))

  represented <- attr(atoms, "represented")

  # Unrepresented components cannot be silently
  # classified as unrelated to a predictor.

  if (!setequal(represented, model$component_keys))
    return(invalid("unrepresented_components"))

  keys <- vapply(
    model$column_map,
    function(column) {
      if (identical(column$kind, "intercept"))
        return("")
      column$component_key
    },
    ""
  )

  variables <- lapply(
    atoms,
    function(a)
      vapply(a, function(x) x$variable, "")
  )

  if (kind == "term") {

    if (!target %in% represented)
      return(invalid("unknown_contribution_target"))

    remove <- which(keys == target)

  } else {

    remove <- which(vapply(
      variables,
      function(v) target %in% v,
      FALSE
    ))

    if (!length(remove))
      return(invalid("unknown_contribution_target"))
  }

  removed_components <- unique(keys[remove])

  # Every column of each selected component
  # must be removed, not only individual columns.

  remove <- which(keys %in% removed_components)

  keep <- setdiff(seq_len(fit$p), remove)

  if (!length(remove))
    return(invalid("empty_contribution"))

  if (model$intercept && !1L %in% keep)
    return(invalid("intercept_removal_forbidden"))

  # Reconstruct the reduced design exclusively
  # by subsetting the evaluated F2 matrix.

  X_reduced <- model$X[, keep, drop = FALSE]

  reduced <- tryCatch(
    .saraRegressionFit(
      X_reduced,
      model$y,
      model$original_id
    ),
    error = function(e) NULL
  )

  if (is.null(reduced) ||
      !isTRUE(tryCatch(
        .saraOlsIsFit(reduced, comparison = TRUE),
        error = function(e) FALSE
      )))
    return(invalid("reduced_fit_unavailable"))

  comparison <- .saraRegressionHierarchical(
    reduced, fit,
    intercept = model$intercept,
    alpha = alpha,
    byte_budget =
      budget - (
        resources$result_reserve_bytes -
          .saraHierarchicalResultReserve()
      )
  )

  list(
    status = comparison$status,
    code = comparison$code,
    kind = kind,
    target = target,
    removed_components = removed_components,
    retained_components =
      setdiff(represented, removed_components),
    removed_columns = model$column_ids[remove],
    retained_columns = model$column_ids[keep],
    removed_positions = remove,
    retained_positions = keep,
    original_id = model$original_id,
    df_incremental =
      comparison$comparison$df_incremental,
    measures = comparison$measures,
    decision = comparison$decision,
    inference_source = comparison$inference_source,
    comparison = comparison$comparison,
    resources = resources
  )
}
