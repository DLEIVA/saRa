# F2-C.3-B.3: consolidate analytic masks and exclusions.
# Preserve historical F1-B results and D61 precedence.
# Prediction candidature is not finalized here.

.saraRegressionBuilderFinalizeSample <- function(
    stabilized,
    byte_budget) {

  .saraRegressionSpecResult({

    if (!is.list(stabilized) ||
        !isTRUE(stabilized[["status"]] %in%
          c("sample_stable", "empty_sample")))
      .saraRegressionSpecFail(
        "sample_not_finalizable",
        "builder.masks"
      )

    byte_budget <- .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    )

    if (byte_budget < 1)
      .saraRegressionSpecFail(
        "invalid_resource_budget",
        "resources.byte_budget"
      )

    prepared <- stabilized$preparation
    initial <- prepared$initial

    initial_ids <- stabilized$initial_ids
    final_ids <- stabilized$sample$original_id
    removed_ids <- stabilized$removed_ids

    history <- stabilized$history
    rows <- prepared$rows

    if (!.saraRegressionIds(initial_ids) ||
        !.saraRegressionIds(final_ids) ||
        !.saraRegressionIds(removed_ids) ||
        !identical(
          initial_ids,
          prepared$sample$original_id
        ) ||
        !identical(
          final_ids,
          initial_ids[
            !initial_ids %in% removed_ids
          ]
        ) ||
        !identical(
          removed_ids,
          initial_ids[
            !initial_ids %in% final_ids
          ]
        ))
      .saraRegressionSpecFail(
        "inconsistent_final_sample",
        "builder.masks"
      )

    # Validate that the final data are an ordered
    # subset of the original provisional sample.

    selected <- match(final_ids, initial_ids)

    expected_data <- prepared$sample$data[
      selected, , drop = FALSE
    ]

    rownames(expected_data) <- NULL

    if (!identical(
      stabilized$sample$data, expected_data
    ) ||
        !identical(
          stabilized$sample$response,
          prepared$sample$response[selected]
        ))
      .saraRegressionSpecFail(
        "inconsistent_final_data",
        "builder.masks"
      )

    # Provisional memory allowance before
    # materializing the consolidated records.

    record_count <- .saraRegressionBuilderSum(
      vapply(
        history,
        function(h) as.double(nrow(h$exclusions)),
        0
      )
    )

    reserve <- .saraRegressionBuilderSum(c(
      as.double(utils::object.size(stabilized)),
      .saraRegressionBuilderMultiply(
        nrow(rows), 256
      ),
      .saraRegressionBuilderMultiply(
        record_count, 512
      ),
      .saraRegressionBuilderMultiply(
        nrow(initial$exclusions), 256
      ),
      4096
    ))

    if (reserve > byte_budget)
      return(list(
        status = "resource_limit",
        code = "sample_metadata_budget_exceeded",
        estimated_bytes = reserve,
        byte_budget = byte_budget,
        fit_authorized = FALSE
      ))

    if (identical(stabilized$status, "sample_stable")) {

      checked <-
        .saraRegressionBuilderValidateStableEvaluation(
          stabilized
        )

      if (!identical(
        checked[["status"]],
        "stable_evaluation_validated"
      ))
        return(checked)

    } else if (!is.null(stabilized[["evaluation"]])) {

      .saraRegressionSpecFail(
        "unexpected_empty_sample_evaluation",
        "builder.stable_evaluation"
      )
    }

    # Verify the full monotone history before
    # deriving the final masks.

    current <- initial_ids
    records <- list()

    for (i in seq_along(history)) {

      h <- history[[i]]
      removed <- h$removed_ids

      if (!identical(
        as.double(h$iteration),
        as.double(i)
      ) ||
          !.saraRegressionIds(removed) ||
          !all(removed %in% current) ||
          !identical(
            removed,
            current[current %in% removed]
          ) ||
          h$n_before != length(current) ||
          h$n_after !=
            length(current) - length(removed) ||
          !setequal(
            h$exclusions$original_id,
            removed
          ))
        .saraRegressionSpecFail(
          "inconsistent_stabilization_history",
          "builder.masks.history"
        )

      if (nrow(h$exclusions)) {

        e <- h$exclusions
        e$iteration <- rep.int(
          as.integer(i), nrow(e)
        )

        records[[length(records) + 1L]] <- e
      }

      current <- current[
        !current %in% removed
      ]
    }

    if (!identical(current, final_ids))
      .saraRegressionSpecFail(
        "inconsistent_history_final_ids",
        "builder.masks.history"
      )

    transforms <- if (length(records)) {

      result <- do.call(rbind, records)

      result <- result[
        order(
          match(
            result$original_id,
            rows$original_id
          ),
          result$iteration,
          result$key,
          result$kind,
          method = "radix"
        ),
        , drop = FALSE
      ]

      rownames(result) <- NULL

      result

    } else {

      data.frame(
        original_id = initial_ids[FALSE],
        kind = character(),
        key = character(),
        reason = character(),
        detail = character(),
        iteration = integer(),
        stringsAsFactors = FALSE
      )
    }

    # Original-universe representation.

    rows$initial_primary <- rows$primary

    rows$initial_analytic_position <-
      match(rows$original_id, initial_ids)

    rows$analytic_position <-
      match(rows$original_id, final_ids)

    transformed <- rows$original_id %in%
      removed_ids

    if (any(
      transformed & rows$primary != "valid"
    ))
      .saraRegressionSpecFail(
        "invalid_transform_precedence",
        "builder.masks.primary"
      )

    rows$primary[transformed] <-
      "invalid_transform"

    # Three states: valid, invalid, not evaluated.
    rows$transform_status <- rep.int(
      "not_evaluated", nrow(rows)
    )

    rows$transform_status[
      rows$original_id %in% final_ids
    ] <- "valid"

    rows$transform_status[transformed] <-
      "invalid"

    # Runtime-order representation for masks.

    runtime_rows <- rows[
      !is.na(rows$runtime_position),
      , drop = FALSE
    ]

    runtime_rows <- runtime_rows[
      order(
        runtime_rows$runtime_position,
        method = "radix"
      ),
      , drop = FALSE
    ]

    runtime_ids <- runtime_rows$original_id

    if (length(runtime_ids) !=
        length(initial$masks$active))
      .saraRegressionSpecFail(
        "invalid_runtime_alignment",
        "builder.masks.runtime"
      )

    masks <- initial$masks

    masks$analysis_initial <-
      initial$masks$analysis

    masks$analysis <-
      runtime_ids %in% final_ids

    masks$transform_evaluated <-
      runtime_ids %in% initial_ids

    masks$transform_valid <- rep(
      NA, length(runtime_ids)
    )

    masks$transform_valid[
      runtime_ids %in% final_ids
    ] <- TRUE

    masks$transform_valid[
      runtime_ids %in% removed_ids
    ] <- FALSE

    # "valid" retains the historical input
    # completeness meaning. The definitive
    # analytic membership is masks$analysis.

    masks$prediction_potential_initial <-
      initial$masks$prediction_potential

    # Do not publish a single final prediction
    # mask: D124 requires block-specific masks.
    masks$prediction_potential <- NULL

    counts <- initial$counts

    counts$analysis_initial <-
      initial$counts$analysis

    counts$analysis <- length(final_ids)

    counts$invalid_transform <-
      length(removed_ids)

    counts$prediction_potential_initial <-
      initial$counts$prediction_potential

    counts$prediction_potential <- NULL

    categories <- c(
      "filtered",
      "invalid_predictor",
      "invalid_transform",
      "invalid_response",
      "valid"
    )

    counts$primary <- stats::setNames(
      tabulate(
        match(rows$primary, categories),
        length(categories)
      ),
      categories
    )

    if (identical(
      stabilized$sample$order_basis,
      "runtime_only"
    ))
      counts$primary["filtered"] <- NA_integer_

    # Diagnostic order follows the original
    # F1-B ordering, restricted to final rows.

    diagnostic <- initial$diagnostic

    diagnostic$runtime_positions <-
      diagnostic$runtime_positions[
        masks$analysis[
          diagnostic$runtime_positions
        ]
      ]

    # Unified exclusion table with an explicit
    # distinction between input and transform
    # provenance.

    original_exclusions <- initial$exclusions

    original_exclusions$kind <- rep.int(
      "input", nrow(original_exclusions)
    )

    original_exclusions$key <- rep(
      NA_character_, nrow(original_exclusions)
    )

    original_exclusions$iteration <- rep(
      NA_integer_, nrow(original_exclusions)
    )

    transform_exclusions <- data.frame(
      original_id = transforms$original_id,
      reason = transforms$reason,
      variable = rep(
        NA_character_, nrow(transforms)
      ),
      detail = transforms$detail,
      kind = transforms$kind,
      key = transforms$key,
      iteration = transforms$iteration,
      stringsAsFactors = FALSE
    )

    exclusions <- rbind(
      original_exclusions,
      transform_exclusions
    )

    exclusions <- exclusions[
      order(
        match(
          exclusions$original_id,
          rows$original_id
        ),
        method = "radix"
      ),
      , drop = FALSE
    ]

    rownames(exclusions) <- NULL

    list(
      status = "sample_finalized",
      sample_status = stabilized$status,
      original_id = final_ids,
      runtime_ids = runtime_ids,
      rows = rows,
      masks = masks,
      counts = counts,
      exclusions = exclusions,
      transform_exclusions = transforms,
      diagnostic = diagnostic,
      sample = stabilized$sample,
      evaluation = stabilized$evaluation,
      history = history,
      initial = initial,
      prediction_status =
        "pending_block_specific_evaluation",
      resources = list(
        estimated_bytes = reserve,
        byte_budget = byte_budget,
        estimation = "provisional_metadata_allowance"
      ),
      execution_context_authorized = FALSE,
      fit_authorized = FALSE
    )
  })
}

# Validate the numerical payload of a stable sample.
# Reused by the cumulative matrix constructor.

.saraRegressionBuilderValidateStableEvaluation <- function(
    stabilized) {

  .saraRegressionSpecResult({

    if (!identical(
      stabilized[["status"]], "sample_stable"
    ))
      .saraRegressionSpecFail(
        "sample_not_stable",
        "builder.stable_evaluation"
      )

    evaluation <- stabilized$evaluation
    ids <- stabilized$sample$original_id
    plan <- stabilized$preparation$plan

    n <- length(ids)

    if (!n ||
        !identical(
          evaluation[["status"]],
          "iteration_valid"
        ) ||
        !identical(
          evaluation[["original_id"]], ids
        ) ||
        !identical(
          evaluation[["response"]],
          stabilized$sample$response
        ) ||
        !identical(
          evaluation[["row_valid"]],
          rep(TRUE, n)
        ) ||
        length(evaluation[["invalid_ids"]]) ||
        length(evaluation[["deferred_errors"]]) ||
        length(evaluation[["unavailable_components"]]))
      .saraRegressionSpecFail(
        "invalid_stable_evaluation",
        "builder.stable_evaluation"
      )

    if (!identical(
      names(evaluation$bases),
      names(plan$bases)
    ) ||
        !identical(
          names(evaluation$components),
          names(plan$components)
        ))
      .saraRegressionSpecFail(
        "invalid_stable_component_identity",
        "builder.stable_evaluation"
      )

    validate_object <- function(
        object, width, key) {

      if (!identical(
        object[["original_id"]], ids
      ) ||
          !is.matrix(object[["matrix"]]) ||
          !is.numeric(object[["matrix"]]) ||
          nrow(object$matrix) != n ||
          ncol(object$matrix) != width ||
          any(!is.finite(object$matrix)) ||
          !identical(
            object[["row_valid"]],
            rep(TRUE, n)
          ))
        .saraRegressionSpecFail(
          "invalid_stable_numerical_object",
          "builder.stable_evaluation",
          key
        )
    }

    for (key in names(plan$bases))
      validate_object(
        evaluation$bases[[key]],
        plan$bases[[key]]$width,
        key
      )

    for (key in names(plan$components)) {

      object <- evaluation$components[[key]]
      component <- plan$components[[key]]

      validate_object(
        object, component$width, key
      )

      if (!identical(object[["key"]], key) ||
          !identical(
            object[["structural_provenance"]],
            component$provenance
          ) ||
          !identical(
            object[["operand_columns"]],
            lapply(
              component$operands,
              function(op) op$columns
            )
          ))
        .saraRegressionSpecFail(
          "invalid_stable_component_provenance",
          "builder.stable_evaluation",
          key
        )
    }

    list(
      status = "stable_evaluation_validated",
      original_id = ids,
      fit_authorized = FALSE
    )
  })
}
