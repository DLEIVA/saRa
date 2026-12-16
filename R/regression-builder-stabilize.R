# F2-C.3-B.2: monotone analytic sample stabilization.
# D123/D125. No OLS fitting or host authorization.

.saraRegressionBuilderHistoryReserve <- function(
    history, plan, rows) {

  # Conservative bookkeeping allowance.
  # Not a certified bound on R peak memory.

  existing <- as.double(utils::object.size(history))

  keys <- c(
    names(plan$bases),
    names(plan$components)
  )

  key_bytes <- .saraRegressionBuilderSum(
    as.double(nchar(keys, type = "bytes"))
  )

  .saraRegressionBuilderSum(c(
    .saraRegressionBuilderMultiply(existing, 2),
    .saraRegressionBuilderMultiply(rows, 32),
    .saraRegressionBuilderMultiply(
      length(keys), 256
    ),
    .saraRegressionBuilderMultiply(key_bytes, 2),
    1024
  ))
}

.saraRegressionBuilderIterationEvidence <- function(
    result, original_id) {

  # Validate evidence before allowing sample mutation.

  .saraRegressionSpecResult({

    status <- result[["status"]]

    if (!identical(
      result[["original_id"]], original_id
    ))
      .saraRegressionSpecFail(
        "iteration_id_mismatch",
        "builder.stabilization"
      )

    valid <- result[["row_valid"]]

    if (!.saraRegressionVector(valid, "logical") ||
        length(valid) != length(original_id) ||
        anyNA(valid))
      .saraRegressionSpecFail(
        "invalid_iteration_mask",
        "builder.stabilization"
      )

    removed <- original_id[!valid]

    if (!identical(
      result[["invalid_ids"]], removed
    ))
      .saraRegressionSpecFail(
        "inconsistent_iteration_exclusions",
        "builder.stabilization"
      )

    exclusions <- result[["exclusions"]]

    if (!is.data.frame(exclusions) ||
        !all(
          c("original_id", "reason",
            "kind", "key", "detail") %in%
            names(exclusions)
        ) ||
        !setequal(
          exclusions$original_id, removed
        ) ||
        anyNA(exclusions$reason) ||
        !all(
          exclusions$reason == "invalid_transform"
        ))
      .saraRegressionSpecFail(
        "invalid_exclusion_evidence",
        "builder.stabilization"
      )

    deferred <- result[["deferred_errors"]]

    if (!is.list(deferred))
      .saraRegressionSpecFail(
        "invalid_deferred_errors",
        "builder.stabilization"
      )

    consistent <- switch(
      status,

      iteration_exclusions =
        length(removed) > 0L,

      iteration_global_error =
        !length(removed) && length(deferred) > 0L,

      iteration_valid =
        !length(removed) &&
        !length(deferred) &&
        !length(result[["unavailable_components"]]),

      FALSE
    )

    if (!consistent)
      .saraRegressionSpecFail(
        "inconsistent_iteration_status",
        "builder.stabilization"
      )

    if (!identical(
      result[["fit_authorized"]], FALSE
    ))
      .saraRegressionSpecFail(
        "unexpected_fit_authorization",
        "builder.stabilization"
      )

    deferred_codes <- vapply(
      deferred,
      function(error) {

        code <- error[["code"]]

        if (is.character(code) &&
            length(code) == 1L &&
            !is.na(code))
          code
        else
          "unspecified_basis_error"
      },
      ""
    )

    list(
      status = "evidence_validated",
      keep = valid,
      removed_ids = removed,
      exclusions = exclusions,
      deferred_codes = deferred_codes,
      unavailable_components =
        result[["unavailable_components"]]
    )
  })
}

.saraRegressionBuilderStabilizeSample <- function(
    prepared,
    byte_budget,
    include_covariance = FALSE,
    evaluator = .saraRegressionBuilderEvaluateIteration) {

  .saraRegressionSpecResult({

    if (!is.list(prepared) ||
        !prepared[["status"]] %in%
          c("sample_prepared", "empty_sample"))
      .saraRegressionSpecFail(
        "invalid_prepared_sample",
        "builder.stabilization"
      )

    byte_budget <- .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    )

    if (byte_budget < 1)
      .saraRegressionSpecFail(
        "invalid_resource_budget",
        "resources.byte_budget"
      )

    if (!is.function(evaluator))
      .saraRegressionSpecFail(
        "invalid_iteration_evaluator",
        "builder.stabilization"
      )

    if (!.saraRegressionSpecScalar(
      include_covariance, "b"
    ))
      .saraRegressionSpecFail(
        "invalid_covariance_flag",
        "resources.covariance"
      )

    sample <- prepared$sample
    initial_ids <- sample$original_id
    plan <- prepared$plan

    n_initial <- length(initial_ids)

    max_evaluations <- as.double(n_initial) + 1

    evaluations <- 0

    history <- list()

    finish <- function(
        status,
        code = NULL,
        evaluation = NULL,
        diagnostic = NULL) {

      list(
        status = status,
        code = code,
        preparation = prepared,
        initial_ids = initial_ids,
        sample = sample,
        history = history,
        evaluations = evaluations,
        max_evaluations = max_evaluations,
        removed_ids = initial_ids[
          !initial_ids %in% sample$original_id
        ],
        evaluation = evaluation,
        diagnostic = diagnostic,
        execution_context_authorized = FALSE,
        fit_authorized = FALSE
      )
    }

    if (!n_initial)
      return(finish(
        "empty_sample",
        "initial_sample_empty"
      ))

    repeat {

      n <- length(sample$original_id)

      if (!n)
        return(finish(
          "empty_sample",
          "sample_exhausted"
        ))

      if (evaluations >= max_evaluations)
        return(finish(
          "internal_error",
          "stabilization_iteration_limit"
        ))

      reserve <-
        .saraRegressionBuilderHistoryReserve(
          history, plan, n
        )

      if (reserve >= byte_budget)
        return(finish(
          "resource_limit",
          "stabilization_history_budget_exceeded",
          diagnostic = list(
            history_reserve = reserve,
            byte_budget = byte_budget
          )
        ))

      available <- byte_budget - reserve

      # A fresh evaluator invocation constructs
      # new bases on the current analytic sample.

      result <- evaluator(
        plan,
        sample$data,
        sample$original_id,
        available,
        include_covariance
      )

      evaluations <- evaluations + 1

      status <- result[["status"]]

      if (!is.character(status) ||
          length(status) != 1L ||
          is.na(status))
        return(finish(
          "internal_error",
          "invalid_evaluator_result"
        ))

      # Technical failures never justify exclusions.

      if (!status %in% c(
        "iteration_valid",
        "iteration_exclusions",
        "iteration_global_error"
      ))
        return(finish(
          status,
          "stabilization_evaluation_failed",
          diagnostic = list(
            code = result[["code"]],
            stage = result[["stage"]],
            key = result[["key"]],
            resources = result[["resources"]]
          )
        ))

      evidence <-
        .saraRegressionBuilderIterationEvidence(
          result,
          sample$original_id
        )

      if (!identical(
        evidence[["status"]],
        "evidence_validated"
      ))
        return(finish(
          "internal_error",
          "stabilization_evidence_rejected",
          diagnostic = evidence
        ))

      entry <- list(
        iteration = evaluations,
        status = status,
        n_before = n,
        n_after = sum(evidence$keep),
        removed_ids = evidence$removed_ids,
        exclusions = evidence$exclusions,
        deferred_codes = evidence$deferred_codes,
        unavailable_components =
          evidence$unavailable_components,
        history_reserve = reserve,
        evaluation_budget = available
      )

      # Keep only compact evidence, never the
      # provisional basis or component matrices.

      next_history <- c(history, list(entry))

      if (as.double(
        utils::object.size(next_history)
      ) > byte_budget)
        return(finish(
          "resource_limit",
          "stabilization_history_budget_exceeded"
        ))

      history <- next_history

      rm(next_history, entry)

      if (identical(
        status, "iteration_valid"
      ))
        return(finish(
          "sample_stable",
          evaluation = result
        ))

      if (identical(
        status, "iteration_global_error"
      ))
        return(finish(
          "basis_error",
          "unresolved_global_basis_error",
          diagnostic = list(
            deferred_codes =
              evidence$deferred_codes,
            unavailable_components =
              evidence$unavailable_components
          )
        ))

      # Simultaneous exclusion, preserving order.
      # Evidence validation guarantees nonempty
      # removal and excludes readmission.

      keep <- evidence$keep

      if (sum(keep) >= n)
        return(finish(
          "internal_error",
          "nonmonotone_sample_transition"
        ))

      sample$original_id <-
        sample$original_id[keep]

      sample$data <- sample$data[
        keep, , drop = FALSE
      ]

      rownames(sample$data) <- NULL

      sample$response <- sample$response[keep]

      # Explicitly release provisional matrices
      # before constructing the next iteration.

      rm(result, evidence, keep)
    }
  })
}
