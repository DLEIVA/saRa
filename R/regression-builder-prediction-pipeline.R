# F2-D.5.6: integrated pure-R prediction pipeline.
# All numerical objects are constructed internally.
# No native execution or output authorization.

.saraRegressionBuilderPredictionPipelineOnce <- function(
    model, bindings, data,
    original_id, active, byte_budget,
    original_ids = NULL,
    case_label = NULL,
    order_by = NULL,
    expansion_budget = 10000L,
    expansion_byte_budget = 128 * 1024^2,
    include_covariance = FALSE,
    enable_r02 = FALSE) {

  .saraRegressionSpecResult({

    byte_budget <- .saraRegressionBuilderCount(
      byte_budget,"resources.byte_budget"
    )

    if (byte_budget < 1)
      .saraRegressionSpecFail(
        "invalid_resource_budget",
        "resources.byte_budget"
      )

    failure <- function(stage, result) {

      list(
        status = result[["status"]],
        code = result[["code"]],
        stage = stage,
        diagnostic = result,
        host_freshness = "unverified",
        execution_context_authorized = FALSE,
        fit_authorized = FALSE,
        output_authorized = FALSE
      )
    }

    resource_failure <- function(stage) {

      list(
        status = "resource_limit",
        code = "prediction_pipeline_budget_exceeded",
        stage = stage,
        host_freshness = "unverified",
        execution_context_authorized = FALSE,
        fit_authorized = FALSE,
        output_authorized = FALSE
      )
    }

    size <- function(x) {
      as.double(utils::object.size(x))
    }

    input_reserve <- .saraRegressionBuilderSum(c(
      size(model),
      size(bindings),
      size(data),
      size(original_id),
      size(original_ids),
      size(active),
      4096
    ))

    available <- byte_budget-input_reserve

    if (available < 1)
      return(resource_failure("input"))

    captured <-
      .saraRegressionBuilderPredictionCapture(
        model = model,
        bindings = bindings,
        data = data,
        original_id = original_id,
        active = active,
        byte_budget = available,
        original_ids = original_ids,
        case_label = case_label,
        order_by = order_by,
        expansion_budget = expansion_budget,
        expansion_byte_budget =
          expansion_byte_budget,
        include_covariance =
          include_covariance
      )

    if (!identical(
      captured[["status"]],
      "prediction_input_captured"
    ))
      return(failure("capture",captured))

    if (identical(
      captured$stabilized$status,
      "empty_sample"
    ))
      return(list(
        status = "empty_sample",
        code = "empty_sample",
        stage = "capture",
        analysis_ids =
          captured$stabilized$sample$original_id,
        host_freshness = "unverified",
        execution_context_authorized = FALSE,
        fit_authorized = FALSE,
        output_authorized = FALSE
      ))

    prepared <-
      .saraRegressionBuilderOriginalProfiles(
        captured,
        available,
        include_transfer = TRUE
      )

    if (!identical(
      prepared[["status"]],
      "original_profiles_prepared"
    ))
      return(failure("profiles",prepared))

    transfer <- prepared$transfer

    if (!identical(
      transfer[["status"]],
      "transfer_prepared"
    ) ||
        !identical(
          names(transfer$models),
          names(prepared$blocks)
        ) ||
        !identical(
          transfer$original_id,
          prepared$analysis_ids
        ))
      .saraRegressionSpecFail(
        "inconsistent_pipeline_transfer",
        "builder.prediction.pipeline"
      )

    # The profiles-stage estimate already includes
    # the capture and the retained transfer.
    # Take the larger of that allowance and the
    # measured sizes of the objects still held.

    retained <- .saraRegressionBuilderSum(c(
      input_reserve,
      max(
        prepared$resources$retained_estimate,
        size(captured)+size(prepared)
      ),
      4096
    ))

    if (retained >= byte_budget)
      return(resource_failure("retained_profiles"))

    results <- list()
    ledger <- list()

    for (key in names(transfer$models)) {

      b <- transfer$models[[key]]
      profile <- prepared$blocks[[key]]

      if (!identical(
        b$original_id,
        transfer$original_id
      ) ||
          !identical(
            b$y, transfer$response
          ) ||
          !identical(
            profile$original_id,
            prepared$original_id
          ) ||
          !identical(
            profile$original_id[profile$analysis],
            transfer$original_id
          ) ||
          !identical(
            profile$profiles$column_map,
            b$column_map
          ))
        .saraRegressionSpecFail(
          "inconsistent_pipeline_block",
          "builder.prediction.pipeline",
          key
        )

      # Account for objects retained from all
      # previous stages and completed blocks.

      available <- byte_budget-retained

      if (available < 1)
        return(resource_failure(
          paste0("fit:",key)
        ))

      context <-
        .saraRegressionBuilderFitContext(
          b,available,
          enable_r02 = enable_r02
        )

      if (!identical(
        context[["status"]],
        "fit_context_prepared"
      ))
        return(failure(
          paste0("fit:",key),context
        ))

      r <-
        .saraRegressionBuilderPredictionContextRows(
          profile,b,context,available
        )

      if (!identical(
        r[["status"]],
        "prediction_rows_prepared"
      ))
        return(failure(
          paste0("evaluate:",key),r
        ))

      if (!identical(
        r$rows$original_id,
        prepared$original_id
      ) ||
          !identical(
            r$rows$original_id[r$rows$analysis],
            transfer$original_id
          ) ||
          !identical(
            r$fit_authorized,FALSE
          ) ||
          !identical(
            r$output_authorized,FALSE
          ))
        .saraRegressionSpecFail(
          "inconsistent_pipeline_results",
          "builder.prediction.pipeline",
          key
        )

      r$context_origin <- "single_internal_capture"

      results[[key]] <- r

      ledger[[key]] <- list(
        retained_before = retained,
        available_before = available,
        context_reserve =
          context$resources$reserve,
        context_preflight =
          context$resources$preflight$estimated_bytes,
        evaluation_reserve =
          r$resources$evaluation$estimated_bytes,
        metadata_reserve =
          r$resources$metadata_reserve,
        context_read_reserve =
          r$resources$context_reserve,
        result_bytes = size(r)
      )

      rm(context,r)

      retained <- .saraRegressionBuilderAdd(
        retained,
        .saraRegressionBuilderSum(c(
          size(results[[key]]),
          size(ledger[[key]]),
          1024
        ))
      )

      if (retained >= byte_budget)
        return(resource_failure(
          paste0("results:",key)
        ))

      ledger[[key]]$retained_after <- retained
    }

    list(
      status = "prediction_pipeline_prepared",
      original_id = prepared$original_id,
      analysis_ids = transfer$original_id,
      blocks = results,
      sample_metadata = transfer$sample_metadata,
      context_origin = "single_internal_capture",
      resources = list(
        byte_budget = byte_budget,
        input_reserve = input_reserve,
        profiles_reserve =
          prepared$resources$retained_estimate,
        retained_estimate = retained,
        blocks = ledger,
        estimation = "provisional_accumulated_allowance"
      ),
      host_freshness = "unverified",
      execution_context_authorized = FALSE,
      fit_authorized = FALSE,
      output_authorized = FALSE
    )
  })
}


# Optional R02 recovery must not prevent an otherwise
# viable ordinary prediction pipeline.
.saraRegressionBuilderPredictionPipeline <- function(
    model, bindings, data,
    original_id, active, byte_budget,
    original_ids = NULL,
    case_label = NULL,
    order_by = NULL,
    expansion_budget = 10000L,
    expansion_byte_budget = 128 * 1024^2,
    include_covariance = FALSE,
    enable_r02 = TRUE) {

  args <- list(
    model=model,
    bindings=bindings,
    data=data,
    original_id=original_id,
    active=active,
    byte_budget=byte_budget,
    original_ids=original_ids,
    case_label=case_label,
    order_by=order_by,
    expansion_budget=expansion_budget,
    expansion_byte_budget=expansion_byte_budget,
    include_covariance=include_covariance,
    enable_r02=enable_r02
  )

  result <- do.call(
    .saraRegressionBuilderPredictionPipelineOnce,
    args
  )

  if (isTRUE(enable_r02) &&
      identical(result[["status"]],"resource_limit")) {

    # Discard the first result before retrying.
    # No partial block results are reused.
    rm(result)

    args$enable_r02 <- FALSE

    return(do.call(
      .saraRegressionBuilderPredictionPipelineOnce,
      args
    ))
  }

  result
}
