# F2-D.1: captured prediction universe and block candidature.
# Pure R. No host freshness or output authorization.

.saraRegressionBuilderPredictionCapture <- function(
    model, bindings, data,
    original_id, active, byte_budget,
    original_ids = NULL,
    case_label = NULL,
    order_by = NULL,
    expansion_budget = 10000L,
    expansion_byte_budget = 128 * 1024^2,
    include_covariance = FALSE) {

  .saraRegressionSpecResult({

    byte_budget <- .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    )

    if (byte_budget < 1)
      .saraRegressionSpecFail(
        "invalid_resource_budget",
        "resources.byte_budget"
      )

    if (!is.data.frame(data))
      .saraRegressionSpecFail(
        "invalid_prediction_data",
        "builder.prediction.capture"
      )

    input <- list(
      model = model,
      bindings = bindings,
      data = data,
      original_id = original_id,
      active = active,
      original_ids = original_ids,
      case_label = case_label,
      order_by = order_by,
      expansion_budget = expansion_budget,
      expansion_byte_budget =
        expansion_byte_budget,
      include_covariance = include_covariance
    )

    reserve <- .saraRegressionBuilderSum(c(
      .saraRegressionBuilderMultiply(
        as.double(utils::object.size(input)), 3
      ),
      4096
    ))

    if (reserve >= byte_budget)
      return(list(
        status = "resource_limit",
        code = "prediction_capture_budget_exceeded",
        fit_authorized = FALSE,
        output_authorized = FALSE
      ))

    snapshot <- serialize(input, NULL)

    captured <- unserialize(snapshot)

    available <- byte_budget - reserve

    prepared <- do.call(
      .saraRegressionBuilderPrepareSample,
      c(
        captured,
        list(byte_budget = available)
      )
    )

    if (!isTRUE(prepared[["status"]] %in%
        c("sample_prepared", "empty_sample")))
      return(prepared)

    stabilized <-
      .saraRegressionBuilderStabilizeSample(
        prepared,
        byte_budget = available,
        include_covariance = include_covariance
      )

    if (!isTRUE(stabilized[["status"]] %in%
        c("sample_stable", "empty_sample")))
      return(stabilized)

    list(
      status = "prediction_input_captured",
      snapshot = snapshot,
      stabilized = stabilized,
      resources = list(
        byte_budget = byte_budget,
        capture_reserve = reserve,
        remaining_bytes = available,
        estimation = "provisional_capture_allowance"
      ),
      host_freshness = "unverified",
      execution_context_authorized = FALSE,
      fit_authorized = FALSE,
      output_authorized = FALSE
    )
  })
}

.saraRegressionBuilderPredictionUniverse <- function(
    captured, byte_budget) {

  .saraRegressionSpecResult({

    if (!is.list(captured) ||
        !identical(
          captured[["status"]],
          "prediction_input_captured"
        ) ||
        !is.raw(captured[["snapshot"]]))
      .saraRegressionSpecFail(
        "invalid_prediction_capture",
        "builder.prediction.universe"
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
      as.double(utils::object.size(captured)),
      .saraRegressionBuilderMultiply(
        length(captured$snapshot), 3
      ),
      4096
    ))

    if (reserve >= byte_budget)
      return(list(
        status = "resource_limit",
        code = "prediction_universe_budget_exceeded",
        fit_authorized = FALSE,
        output_authorized = FALSE
      ))

    input <- tryCatch(
      unserialize(captured$snapshot),
      error = function(e) NULL
    )

    if (!is.list(input) ||
        !is.data.frame(input[["data"]]) ||
        !.saraRegressionIds(
          input[["original_id"]]
        ) ||
        length(input$original_id) !=
          nrow(input$data))
      .saraRegressionSpecFail(
        "invalid_prediction_snapshot",
        "builder.prediction.universe"
      )

    s <- captured$stabilized

    final <- .saraRegressionBuilderFinalizeSample(
      s, byte_budget - reserve
    )

    if (!identical(
      final[["status"]], "sample_finalized"
    ))
      return(final)

    if (!identical(
      input$original_id, final$runtime_ids
    ) ||
        !identical(
          input$active, final$masks$active
        ))
      .saraRegressionSpecFail(
        "inconsistent_prediction_context",
        "builder.prediction.universe"
      )

    # Revalidate the historical F1-B result against
    # the original captured input.

    requirements <- s$preparation$requirements
    resolved <- s$preparation$resolution

    selected <- resolved$bindings[
      requirements$required_variables
    ]

    roles <- vapply(
      selected, function(b) b$role, ""
    )

    select_names <- function(role) {

      unname(vapply(
        selected[roles == role],
        function(b) b$name,
        ""
      ))
    }

    initial <- .saraRegressionPrepare(
      data = input$data,
      response = select_names("response"),
      covariates = select_names("covariate"),
      factors = select_names("factor"),
      original_id = input$original_id,
      active = input$active,
      original_ids = input$original_ids,
      case_label = input$case_label,
      order_by = input$order_by
    )

    if (!identical(
      initial, final$initial
    ))
      .saraRegressionSpecFail(
        "inconsistent_prediction_initial_sample",
        "builder.prediction.universe"
      )

    rows <- final$rows

    runtime <- match(
      rows$original_id,
      input$original_id
    )

    active <- rep(FALSE, nrow(rows))

    present <- !is.na(runtime)

    active[present] <-
      input$active[runtime[present]]

    list(
      status = if (identical(
        s$status, "empty_sample"
      ))
        "empty_sample"
      else
        "prediction_universe_prepared",
      original_id = rows$original_id,
      runtime_ids = input$original_id,
      runtime_position = runtime,
      active = active,
      analysis = rows$original_id %in%
        final$original_id,
      data = input$data,
      rows = rows,
      plan = s$preparation$plan,
      stabilized = s,
      order_basis = s$sample$order_basis,
      sample_metadata = final,
      resources = list(
        byte_budget = byte_budget,
        capture_reserve = reserve
      ),
      host_freshness = "unverified",
      execution_context_authorized = FALSE,
      fit_authorized = FALSE,
      output_authorized = FALSE
    )
  })
}

.saraRegressionBuilderBlockRequirements <- function(
    plan) {

  .saraRegressionSpecResult({

    layout <- .saraRegressionBuilderMatrixLayout(
      plan
    )

    if (!identical(
      layout[["status"]],
      "matrix_layout_planned"
    ))
      return(layout)

    blocks <- lapply(
      layout$blocks,
      function(block) {

        keys <- character()

        for (component_key in block$prefix) {

          component <-
            plan$components[[component_key]]

          keys <- union(
            keys,
            vapply(
              component$operands,
              function(op) op$basis_key,
              ""
            )
          )
        }

        bases <- plan$bases[keys]

        variables <- unique(unname(vapply(
          bases,
          function(b) b$variable,
          ""
        )))

        columns <- unique(unname(vapply(
          bases,
          function(b) b$name,
          ""
        )))

        list(
          block = block$block,
          component_keys = block$prefix,
          basis_keys = keys,
          variables = variables,
          columns = columns,
          width = block$columns
        )
      }
    )

    list(
      status = "block_requirements_identified",
      blocks = blocks,
      fit_authorized = FALSE
    )
  })
}

.saraRegressionBuilderInitialCandidates <- function(
    universe, byte_budget) {

  .saraRegressionSpecResult({

    if (!identical(
      universe[["status"]],
      "prediction_universe_prepared"
    ))
      .saraRegressionSpecFail(
        "prediction_universe_not_ready",
        "builder.prediction.candidates"
      )

    byte_budget <- .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    )

    if (byte_budget < 1)
      .saraRegressionSpecFail(
        "invalid_resource_budget",
        "resources.byte_budget"
      )

    ids <- universe$original_id
    n <- length(ids)

    plan <- universe$plan

    reserve <- .saraRegressionBuilderSum(c(
      as.double(utils::object.size(universe)),
      .saraRegressionBuilderMultiply(
        n,
        .saraRegressionBuilderMultiply(
          max(1, length(plan$blocks)),
          256
        )
      ),
      .saraRegressionBuilderMultiply(
        as.double(utils::object.size(plan)), 2
      ),
      4096
    ))

    if (reserve > byte_budget)
      return(list(
        status = "resource_limit",
        code = "prediction_candidates_budget_exceeded",
        fit_authorized = FALSE,
        output_authorized = FALSE
      ))

    required <-
      .saraRegressionBuilderBlockRequirements(plan)

    if (!identical(
      required[["status"]],
      "block_requirements_identified"
    ))
      return(required)

    present <- !is.na(
      universe$runtime_position
    )

    results <- list()

    for (key in names(required$blocks)) {

      b <- required$blocks[[key]]

      input_valid <- rep(NA, n)

      input_valid[present] <- TRUE

      reasons <- list()

      for (basis_key in b$basis_keys) {

        basis <- plan$bases[[basis_key]]

        x <- universe$data[[basis$name]]

        if (basis$family == "factor") {

          value <- as.character(x)

          known <- !is.na(value) &
            value %in% basis$levels

          detail <- ifelse(
            is.na(value),
            "missing",
            "unknown_factor_level"
          )

        } else {

          known <- is.finite(x)

          detail <- ifelse(
            is.na(x),
            "missing",
            "nonfinite"
          )
        }

        valid <- rep(NA, n)

        valid[present] <- known[
          universe$runtime_position[present]
        ]

        input_valid[present] <-
          input_valid[present] &
            valid[present]

        invalid <- which(
          universe$active & !is.na(valid) &
            !valid
        )

        if (length(invalid)) {

          reasons[[length(reasons) + 1L]] <-
            data.frame(
              original_id = ids[invalid],
              variable = basis$name,
              reason = "invalid_predictor",
              detail = detail[
                universe$runtime_position[invalid]
              ],
              stringsAsFactors = FALSE
            )
        }
      }

      candidate <- universe$active &
        !is.na(input_valid) &
        input_valid

      excluded <- if (length(reasons)) {

        unique(do.call(rbind, reasons))

      } else {

        data.frame(
          original_id = ids[FALSE],
          variable = character(),
          reason = character(),
          detail = character(),
          stringsAsFactors = FALSE
        )
      }

      rownames(excluded) <- NULL

      primary <- rep("filtered", n)

      primary[universe$active] <-
        "invalid_predictor"

      primary[candidate] <-
        "input_candidate"

      results[[key]] <- list(
        block = key,
        requirements = b,
        original_id = ids,
        active = universe$active,
        analysis = universe$analysis,
        input_valid = input_valid,
        input_candidate = candidate,
        candidate_ids = ids[candidate],
        primary = primary,
        exclusions = excluded,
        transform_status =
          rep("not_evaluated", n),
        prediction_status =
          "pending_transform_evaluation",
        fit_authorized = FALSE,
        output_authorized = FALSE
      )
    }

    list(
      status = "initial_candidates_prepared",
      original_id = ids,
      analysis_ids =
        ids[universe$analysis],
      blocks = results,
      resources = list(
        estimated_bytes = reserve,
        byte_budget = byte_budget,
        estimation =
          "provisional_prediction_allowance"
      ),
      fit_authorized = FALSE,
      output_authorized = FALSE
    )
  })
}
