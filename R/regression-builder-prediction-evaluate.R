# F2-D.4: evaluate constructed profiles using F1-C.
# No model fitting or native output authorization.

.saraRegressionBuilderEvaluateProfiles <- function(
    model, fit, profiles, byte_budget) {

  .saraRegressionSpecResult({

    if (!identical(
      fit[["status"]], "ok"
    ) ||
        !identical(
          profiles[["status"]],
          "profile_matrix_constructed"
        ))
      .saraRegressionSpecFail(
        "prediction_evaluation_not_ready",
        "builder.prediction.evaluate"
      )

    if (!identical(
      fit$original_id,
      model$original_id
    ) ||
        !identical(
          fit$y, model$y
        ) ||
        !identical(
          fit$column_names,
          model$column_ids
        ) ||
        fit$p != ncol(model$X))
      .saraRegressionSpecFail(
        "incompatible_prediction_fit",
        "builder.prediction.evaluate"
      )

    if (!identical(
      profiles$block, model$block
    ) ||
        !identical(
          profiles$column_ids,
          model$column_ids
        ) ||
        !identical(
          profiles$column_map,
          model$column_map
        ))
      .saraRegressionSpecFail(
        "incompatible_prediction_profiles",
        "builder.prediction.evaluate"
      )

    ids <- profiles$original_id
    valid <- profiles$row_valid
    L <- profiles$L

    if (!.saraRegressionIds(ids) ||
        !is.logical(valid) ||
        length(valid) != length(ids) ||
        anyNA(valid) ||
        !identical(
          profiles$profile_ids,
          ids[valid]
        ) ||
        !identical(
          profiles$invalid_ids,
          ids[!valid]
        ) ||
        !is.matrix(L) ||
        !is.numeric(L) ||
        nrow(L) != sum(valid) ||
        ncol(L) != fit$p ||
        !identical(
          as.character(colnames(L)),
          as.character(model$column_ids)
        ) ||
        any(!is.finite(L)))
      .saraRegressionSpecFail(
        "invalid_prediction_evaluation_alignment",
        "builder.prediction.evaluate"
      )

    byte_budget <- .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    )

    if (byte_budget < 1)
      .saraRegressionSpecFail(
        "invalid_resource_budget",
        "resources.byte_budget"
      )

    # Evaluate one row at a time to avoid retaining
    # a full matrix of F1-C query coordinates.

    reserve <- .saraRegressionBuilderSum(c(
      as.double(utils::object.size(model)),
      as.double(utils::object.size(fit)),
      as.double(utils::object.size(profiles)),
      .saraRegressionBuilderMultiply(
        length(ids), 1024
      ),
      .saraRegressionBuilderProduct(
        c(max(1, fit$p), 4096)
      ),
      4096
    ))

    if (reserve > byte_budget)
      return(list(
        status = "resource_limit",
        code = "prediction_evaluation_budget_exceeded",
        estimated_bytes = reserve,
        byte_budget = byte_budget,
        fit_authorized = FALSE,
        output_authorized = FALSE
      ))

    # Account for the optional R02 workspace
    # in addition to the retained fit and profiles.
    if (!is.null(fit[["r02_bound"]])) {

      bound <- fit[["r02_bound"]]
      extra <- bound[["estimated_bytes"]]

      if (!is.numeric(extra) ||
          length(extra) != 1L ||
          !is.finite(extra) ||
          extra <= 0 ||
          extra >= byte_budget - reserve) {

        # Keep the original evaluation available.
        # The existing reserve remains conservative.
        fit$r02_bound <- NULL

      } else {

        reserve <- .saraRegressionBuilderSum(c(
          reserve,extra
        ))
      }
    }

    n <- length(ids)

    estimable <- rep(NA, n)
    available <- rep(FALSE, n)

    value <- rep(NA_real_, n)
    distance <- rep(NA_real_, n)
    margin <- rep(NA_real_, n)

    estimation_status <- rep(
      "not_evaluated", n
    )

    value_status <- rep(
      "not_available", n
    )

    value_reason <- rep(
      "profile_not_constructible", n
    )

    value_resolution <- rep(
      "not_available", n
    )

    positions <- which(valid)

    for (j in seq_along(positions)) {

      i <- positions[[j]]

      evaluation <- .saraRegressionEvaluate(
        fit,
        L[j, , drop = FALSE]
      )

      if (!identical(
        evaluation[["status"]], "ok"
      ))
        return(list(
          status = "prediction_evaluation_failed",
          code = "f1c_profile_evaluation_failed",
          original_id = ids[[i]],
          diagnostic = evaluation,
          fit_authorized = FALSE,
          output_authorized = FALSE
        ))

      if (length(evaluation$rows) != 1L)
        .saraRegressionSpecFail(
          "invalid_f1c_profile_result",
          "builder.prediction.evaluate"
        )

      result <- evaluation$rows[[1L]]

      if (!is.logical(result$estimable) ||
          length(result$estimable) != 1L ||
          !is.character(result$status) ||
          length(result$status) != 1L ||
          !is.numeric(result$value) ||
          length(result$value) != 1L ||
          !is.character(result$value_status) ||
          length(result$value_status) != 1L ||
          !is.character(result$value_reason) ||
          length(result$value_reason) != 1L ||
          !is.character(result$value_resolution) ||
          length(result$value_resolution) != 1L)
        .saraRegressionSpecFail(
          "invalid_f1c_profile_result",
          "builder.prediction.evaluate"
        )

      estimable[i] <- result$estimable

      estimation_status[i] <- result$status

      value_status[i] <- result$value_status

      value_reason[i] <- result$value_reason

      value_resolution[i] <-
        result$value_resolution

      if (is.numeric(result$distance) &&
          length(result$distance) == 1L)
        distance[i] <- result$distance

      if (is.numeric(result$margin) &&
          length(result$margin) == 1L)
        margin[i] <- result$margin

      available[i] <-
        isTRUE(result$estimable) &&
        identical(result$value_status, "ok") &&
        is.finite(result$value)

      if (available[i])
        value[i] <- result$value

      rm(evaluation, result)
    }

    rows <- data.frame(
      original_id = ids,
      candidate = valid,
      estimable = estimable,
      available = available,
      value = value,
      estimation_status = estimation_status,
      value_status = value_status,
      value_reason = value_reason,
      value_resolution = value_resolution,
      distance = distance,
      margin = margin,
      stringsAsFactors = FALSE
    )

    list(
      status = "profiles_evaluated",
      block = model$block,
      original_id = ids,
      rows = rows,
      candidate_ids = ids[valid],
      estimable_ids = ids[
        !is.na(estimable) & estimable
      ],
      available_ids = ids[available],
      warnings = profiles$warnings,
      exclusions = profiles$exclusions,
      resources = list(
        estimated_bytes = reserve,
        byte_budget = byte_budget,
        evaluation_mode = "one_row_at_a_time",
        estimation = "provisional_allowance"
      ),
      execution_context_authorized = FALSE,
      fit_authorized = FALSE,
      output_authorized = FALSE
    )
  })
}
