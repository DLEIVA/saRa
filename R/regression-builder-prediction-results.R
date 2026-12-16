# F2-D.5: original observation prediction metadata.
# Pure R. Native output remains unauthorized.


# Transfer the engine's value and availability without
# recomputing the quantity or silently repairing its state.

.saraRegressionBuilderAnalyticQuantity <- function(
    fit, quantity, n) {

  values <- fit[[quantity]]
  availability <- fit$availability[[quantity]]
  resolution <- fit$resolution[[quantity]]

  if (!is.numeric(values) ||
      length(values) != n ||
      !is.list(availability) ||
      !is.character(availability$status) ||
      length(availability$status) != n ||
      anyNA(availability$status) ||
      !is.character(availability$reason) ||
      length(availability$reason) != n ||
      !is.character(resolution) ||
      length(resolution) != n ||
      anyNA(resolution))
    .saraRegressionSpecFail(
      "invalid_analytic_quantity",
      "builder.prediction.rows",
      quantity
    )

  status <- unname(availability$status)
  reason <- unname(availability$reason)
  resolution <- unname(resolution)
  values <- unname(values)

  available <- status == "ok"

  if (any(available != is.finite(values)) ||
      any(is.nan(values)) ||
      any(is.infinite(values)) ||
      any(available & !is.na(reason)) ||
      any(!available & is.na(reason)) ||
      any(available &
          !resolution %in% c(
            "resolved","certified_zero"
          )) ||
      any(!available &
          resolution %in% c(
            "resolved","certified_zero"
          )) ||
      any(resolution == "certified_zero" &
          (is.na(values) | values != 0)))
    .saraRegressionSpecFail(
      "inconsistent_analytic_quantity",
      "builder.prediction.rows",
      quantity
    )

  list(
    value = values,
    available = available,
    status = status,
    reason = reason,
    resolution = resolution
  )
}

.saraRegressionBuilderPredictionRows <- function(
    block, model, fit, byte_budget) {

  .saraRegressionSpecResult({

    if (!is.list(block) ||
        !identical(
          block$prediction_status,
          "pending_estimability"
        ))
      .saraRegressionSpecFail(
        "prediction_rows_not_ready",
        "builder.prediction.rows"
      )

    ids <- block$original_id
    n <- length(ids)

    masks <- list(
      block$active,
      block$analysis,
      block$input_candidate,
      block$candidate
    )

    if (!.saraRegressionIds(ids) ||
        !all(vapply(
          masks,
          function(x)
            is.logical(x) &&
            length(x) == n &&
            !anyNA(x),
          FALSE
        )) ||
        length(block$primary) != n ||
        !identical(
          block$block, model$block
        ) ||
        !identical(
          ids[block$analysis],
          model$original_id
        ) ||
        !identical(
          ids[block$candidate],
          block$candidate_ids
        ) ||
        !identical(
          block$candidate_ids,
          block$profiles$profile_ids
        ) ||
        !identical(
          ids[block$input_candidate],
          block$profiles$original_id
        ) ||
        any(block$analysis & !block$candidate) ||
        any(block$candidate & !block$input_candidate) ||
        any(block$input_candidate & !block$active))
      .saraRegressionSpecFail(
        "inconsistent_prediction_rows",
        "builder.prediction.rows"
      )

    if (!is.logical(block$transform_valid) ||
        length(block$transform_valid) != n ||
        any(!is.na(
          block$transform_valid[
            !block$input_candidate
          ]
        )) ||
        !identical(
          block$transform_valid[
            block$input_candidate
          ],
          block$profiles$row_valid
        ))
      .saraRegressionSpecFail(
        "inconsistent_prediction_transform_mask",
        "builder.prediction.rows"
      )

    byte_budget <- .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    )

    if (byte_budget < 1)
      .saraRegressionSpecFail(
        "invalid_resource_budget",
        "resources.byte_budget"
      )

    reserve <- .saraRegressionBuilderSum(c(
      as.double(utils::object.size(block)),
      .saraRegressionBuilderMultiply(n, 2048),
      4096
    ))

    if (reserve >= byte_budget)
      return(list(
        status = "resource_limit",
        code = "prediction_rows_budget_exceeded",
        fit_authorized = FALSE,
        output_authorized = FALSE
      ))

    evaluated <-
      .saraRegressionBuilderEvaluateProfiles(
        model,
        fit,
        block$profiles,
        byte_budget - reserve
      )

    if (!identical(
      evaluated[["status"]],
      "profiles_evaluated"
    ))
      return(evaluated)

    rows <- data.frame(
      original_id = ids,
      active = block$active,
      analysis = block$analysis,
      input_valid = block$input_valid,
      input_candidate = block$input_candidate,
      transform_valid = block$transform_valid,
      candidate = block$candidate,
      estimable = rep(NA, n),
      prediction_available = rep(FALSE, n),
      prediction = rep(NA_real_, n),
      prediction_status = block$primary,
      estimation_status = rep("not_evaluated", n),
      value_status = rep("not_available", n),
      value_reason = block$primary,
      value_resolution = rep("not_available", n),
      distance = rep(NA_real_, n),
      margin = rep(NA_real_, n),
      fitted_available = rep(FALSE, n),
      fitted = rep(NA_real_, n),
      fitted_status = rep("not_applicable", n),
      fitted_reason = rep("outside_analysis_sample", n),
      fitted_resolution = rep("not_applicable", n),
      residual_available = rep(FALSE, n),
      residual = rep(NA_real_, n),
      residual_status = rep("not_applicable", n),
      residual_reason = rep("outside_analysis_sample", n),
      residual_resolution = rep("not_applicable", n),
      stringsAsFactors = FALSE
    )

    e <- evaluated$rows

    pos <- match(
      e$original_id, rows$original_id
    )

    if (anyNA(pos) ||
        anyDuplicated(pos) ||
        !identical(
          rows$candidate[pos],
          e$candidate
        ))
      .saraRegressionSpecFail(
        "inconsistent_evaluated_prediction_rows",
        "builder.prediction.rows"
      )

    rows$estimable[pos] <- e$estimable
    rows$prediction_available[pos] <- e$available
    rows$prediction[pos] <- e$value

    rows$estimation_status[pos] <-
      e$estimation_status

    rows$value_status[pos] <- e$value_status
    rows$value_reason[pos] <- e$value_reason

    rows$value_resolution[pos] <-
      e$value_resolution

    rows$distance[pos] <- e$distance
    rows$margin[pos] <- e$margin

    # Preserve pre-evaluation exclusion reasons.

    invalid <- pos[!e$candidate]

    rows$value_reason[invalid] <-
      block$primary[invalid]

    constructed <- pos[e$candidate]

    rows$prediction_status[constructed] <-
      "prediction_unavailable"

    not_estimable <- pos[
      e$candidate &
        !is.na(e$estimable) &
        !e$estimable
    ]

    rows$prediction_status[not_estimable] <-
      "not_estimable"

    resolved <- pos[e$available]

    rows$prediction_status[resolved] <-
      "prediction_available"

    # Fitted values and residuals belong exclusively
    # to the common analytical sample.

    analytic <- match(
      fit$original_id, rows$original_id
    )

    k <- length(analytic)

    if (anyNA(analytic) ||
        anyDuplicated(analytic) ||
        !all(rows$analysis[analytic]) ||
        !is.numeric(fit$fitted) ||
        !is.numeric(fit$residuals) ||
        length(fit$fitted) != k ||
        length(fit$residuals) != k ||
        length(fit$resolution$fitted) != k ||
        length(fit$resolution$residuals) != k)
      .saraRegressionSpecFail(
        "invalid_analytic_result_alignment",
        "builder.prediction.rows"
      )

    fitted <-
      .saraRegressionBuilderAnalyticQuantity(
        fit,"fitted",k
      )

    residual <-
      .saraRegressionBuilderAnalyticQuantity(
        fit,"residuals",k
      )

    rows$fitted[analytic] <- fitted$value
    rows$fitted_available[analytic] <- fitted$available
    rows$fitted_status[analytic] <- fitted$status
    rows$fitted_reason[analytic] <- fitted$reason
    rows$fitted_resolution[analytic] <- fitted$resolution

    rows$residual[analytic] <- residual$value
    rows$residual_available[analytic] <- residual$available
    rows$residual_status[analytic] <- residual$status
    rows$residual_reason[analytic] <- residual$reason
    rows$residual_resolution[analytic] <- residual$resolution

    if (any(
      rows$prediction_available & !rows$candidate
    ) ||
        any(
          rows$prediction_available &
            is.na(rows$estimable)
        ) ||
        any(
          rows$prediction_available &
            !rows$estimable
        ) ||
        any(
          rows$residual_available & !rows$analysis
        ) ||
        any(
          rows$fitted_available & !rows$analysis
        ))
      .saraRegressionSpecFail(
        "inconsistent_prediction_availability",
        "builder.prediction.rows"
      )

    counts <- c(
      original = n,
      active = sum(rows$active),
      analysis = sum(rows$analysis),
      input_candidate = sum(rows$input_candidate),
      candidate = sum(rows$candidate),
      estimable = sum(rows$estimable, na.rm=TRUE),
      prediction_available =
        sum(rows$prediction_available),
      fitted_available = sum(rows$fitted_available),
      residual_available =
        sum(rows$residual_available)
    )

    list(
      status = "prediction_rows_prepared",
      block = block$block,
      original_id = ids,
      rows = rows,
      counts = counts,
      input_exclusions = block$input_exclusions,
      transform_exclusions =
        block$transform_exclusions,
      warnings = block$warnings,
      resources = list(
        metadata_reserve = reserve,
        evaluation = evaluated$resources,
        byte_budget = byte_budget
      ),
      fit_identity_status =
        "partial_identity_checked",
      host_freshness = "unverified",
      execution_context_authorized = FALSE,
      fit_authorized = FALSE,
      output_authorized = FALSE
    )
  })
}
