# F2-D.3: prediction matrices aligned with fitted designs.
# Pure R. No OLS or output authorization.

.saraRegressionBuilderProfileMatrix <- function(
    model, evaluated, byte_budget) {

  .saraRegressionSpecResult({

    if (!identical(
      evaluated[["status"]],
      "prediction_components_evaluated"
    ) ||
        !is.matrix(model[["X"]]))
      .saraRegressionSpecFail(
        "invalid_profile_matrix_input",
        "builder.prediction.profiles"
      )

    ids <- evaluated$original_id
    valid <- evaluated$row_valid

    if (!.saraRegressionIds(ids) ||
        !is.logical(valid) ||
        length(valid) != length(ids) ||
        anyNA(valid))
      .saraRegressionSpecFail(
        "invalid_profile_row_alignment",
        "builder.prediction.profiles"
      )

    column_ids <- model$column_ids

    p <- ncol(model$X)

    if (length(column_ids) != p ||
        anyDuplicated(column_ids) ||
        !identical(
          as.character(names(model$column_map)),
          as.character(column_ids)
        ) ||
        !identical(
          as.character(colnames(model$X)),
          as.character(column_ids)
        ))
      .saraRegressionSpecFail(
        "invalid_profile_column_alignment",
        "builder.prediction.profiles"
      )

    byte_budget <- .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    )

    if (byte_budget < 1)
      .saraRegressionSpecFail(
        "invalid_resource_budget",
        "resources.byte_budget"
      )

    resources <- .saraRegressionBuilderResourcePlan(
      rows = sum(valid),
      columns = p,
      byte_budget = byte_budget,
      matrix_copies = 2L,
      include_qr = FALSE,
      include_covariance = FALSE
    )

    if (!identical(
      resources[["status"]], "planned"
    ))
      return(resources)

    total <- .saraRegressionBuilderSum(c(
      as.double(utils::object.size(model)),
      as.double(utils::object.size(evaluated)),
      resources$estimated_bytes,
      .saraRegressionBuilderMultiply(
        length(ids), 128
      ),
      4096
    ))

    if (total > byte_budget)
      return(list(
        status = "resource_limit",
        code = "profile_matrix_budget_exceeded",
        estimated_bytes = total,
        byte_budget = byte_budget,
        fit_authorized = FALSE,
        output_authorized = FALSE
      ))

    # Validate canonical component identity.

    if (!identical(
      as.character(names(evaluated$components)),
      as.character(model$component_keys)
    ))
      .saraRegressionSpecFail(
        "inconsistent_profile_components",
        "builder.prediction.profiles"
      )

    L <- matrix(
      0,
      nrow = sum(valid),
      ncol = p
    )

    if (p > 0L)
      colnames(L) <- column_ids

    for (j in seq_len(p)) {

      column <- model$column_map[[j]]

      if (!identical(
        column$column_id,
        column_ids[[j]]
      ) ||
          column$position != j)
        .saraRegressionSpecFail(
          "invalid_profile_column_identity",
          "builder.prediction.profiles"
        )

      if (identical(
        column$kind, "intercept"
      )) {

        L[, j] <- 1

        next
      }

      key <- column$component_key

      component <- evaluated$components[[key]]

      k <- column$component_column

      if (!is.matrix(component[["matrix"]]) ||
          !identical(
            component[["original_id"]], ids
          ) ||
          nrow(component$matrix) != length(ids) ||
          length(k) != 1L ||
          is.na(k) ||
          k != floor(k) ||
          k < 1L ||
          k > ncol(component$matrix) ||
          !identical(
            component$structural_provenance,
            column$structural_provenance
          ))
        .saraRegressionSpecFail(
          "invalid_profile_component_column",
          "builder.prediction.profiles",
          key
        )

      # Verify effective operand columns against
      # the transferred numerical provenance.

      expected <- vapply(
        column$operands,
        function(op)
          op$selected_position,
        0L
      )

      actual <- as.integer(
        component$provenance[k, ]
      )

      if (!identical(actual, expected))
        .saraRegressionSpecFail(
          "inconsistent_profile_product_order",
          "builder.prediction.profiles",
          key
        )

      effective <- vapply(
        seq_along(expected),
        function(i)
          as.integer(
            component$operand_columns[[i]][
              expected[[i]]
            ]
          ),
        0L
      )

      declared <- vapply(
        column$operands,
        function(op) op$basis_column,
        0L
      )

      if (!identical(effective, declared))
        .saraRegressionSpecFail(
          "inconsistent_profile_basis_columns",
          "builder.prediction.profiles",
          key
        )

      L[, j] <- component$matrix[valid, k]
    }

    if (any(!is.finite(L)))
      .saraRegressionSpecFail(
        "nonfinite_profile_matrix",
        "builder.prediction.profiles"
      )

    list(
      status = "profile_matrix_constructed",
      block = model$block,
      original_id = ids,
      profile_ids = ids[valid],
      invalid_ids = ids[!valid],
      row_valid = valid,
      column_ids = column_ids,
      L = L,
      column_map = model$column_map,
      warnings = evaluated$warnings,
      exclusions = evaluated$exclusions,
      resources = list(
        estimated_bytes = total,
        matrix_resources = resources,
        byte_budget = byte_budget
      ),
      fit_authorized = FALSE,
      output_authorized = FALSE
    )
  })
}

.saraRegressionBuilderProfiles <- function(
    captured, block, newdata,
    original_id, byte_budget) {

  .saraRegressionSpecResult({

    if (!identical(
      captured[["status"]],
      "prediction_input_captured"
    ) ||
        !is.data.frame(newdata) ||
        !.saraRegressionIds(original_id) ||
        length(original_id) != nrow(newdata))
      .saraRegressionSpecFail(
        "invalid_new_profile_input",
        "builder.prediction.profiles"
      )

    byte_budget <- .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    )

    if (byte_budget < 1)
      .saraRegressionSpecFail(
        "invalid_resource_budget",
        "resources.byte_budget"
      )

    s <- captured$stabilized

    if (identical(s$status, "empty_sample"))
      return(list(
        status = "empty_sample",
        fit_authorized = FALSE,
        output_authorized = FALSE
      ))

    reserve <- .saraRegressionBuilderSum(c(
      as.double(utils::object.size(captured)),
      as.double(utils::object.size(newdata)),
      .saraRegressionBuilderMultiply(
        length(original_id), 128
      ),
      4096
    ))

    if (reserve >= byte_budget)
      return(list(
        status = "resource_limit",
        code = "new_profile_budget_exceeded",
        fit_authorized = FALSE,
        output_authorized = FALSE
      ))

    available <- byte_budget - reserve

    transfer <- .saraRegressionBuilderTransfer(
      s, available
    )

    if (!identical(
      transfer[["status"]],
      "transfer_prepared"
    ))
      return(transfer)

    if (!is.character(block) ||
        length(block) != 1L ||
        is.na(block) ||
        !block %in% names(transfer$models))
      .saraRegressionSpecFail(
        "unknown_prediction_block",
        "builder.prediction.profiles"
      )

    plan <- s$preparation$plan

    required <-
      .saraRegressionBuilderBlockRequirements(
        plan
      )

    if (!identical(
      required[["status"]],
      "block_requirements_identified"
    ))
      return(required)

    retained <- as.double(
      utils::object.size(transfer)
    )

    evaluated <-
      .saraRegressionBuilderEvaluatePredictionComponents(
        plan,
        transfer$fitted_parameters,
        required$blocks[[block]],
        newdata,
        original_id,
        available,
        retained_bytes = retained
      )

    if (!identical(
      evaluated[["status"]],
      "prediction_components_evaluated"
    ))
      return(evaluated)

    .saraRegressionBuilderProfileMatrix(
      transfer$models[[block]],
      evaluated,
      available
    )
  })
}

.saraRegressionBuilderOriginalProfiles <- function(
    captured, byte_budget,
    include_transfer = FALSE) {

  .saraRegressionSpecResult({

    byte_budget <- .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    )

    if (byte_budget < 1)
      .saraRegressionSpecFail(
        "invalid_resource_budget",
        "resources.byte_budget"
      )

    universe <-
      .saraRegressionBuilderPredictionUniverse(
        captured, byte_budget
      )

    if (!identical(
      universe[["status"]],
      "prediction_universe_prepared"
    ))
      return(universe)

    initial <-
      .saraRegressionBuilderInitialCandidates(
        universe, byte_budget
      )

    if (!identical(
      initial[["status"]],
      "initial_candidates_prepared"
    ))
      return(initial)

    s <- universe$stabilized
    plan <- universe$plan

    retained <- .saraRegressionBuilderSum(c(
      as.double(utils::object.size(captured)),
      as.double(utils::object.size(universe)),
      as.double(utils::object.size(initial)),
      4096
    ))

    if (retained >= byte_budget)
      return(list(
        status = "resource_limit",
        code = "original_profile_budget_exceeded",
        fit_authorized = FALSE,
        output_authorized = FALSE
      ))

    transfer <- .saraRegressionBuilderTransfer(
      s, byte_budget - retained
    )

    if (!identical(
      transfer[["status"]],
      "transfer_prepared"
    ))
      return(transfer)

    retained <- .saraRegressionBuilderAdd(
      retained,
      as.double(utils::object.size(transfer))
    )

    results <- list()

    for (key in names(initial$blocks)) {

      b <- initial$blocks[[key]]
      model <- transfer$models[[key]]

      available <- byte_budget - retained

      if (available < 1)
        return(list(
          status = "resource_limit",
          code = "original_profile_retained_limit",
          fit_authorized = FALSE,
          output_authorized = FALSE
        ))

      pos <- which(b$input_candidate)

      n <- length(pos)

      # Plan before extracting prediction data.

      resources <-
        .saraRegressionBuilderPredictionResources(
          plan,
          b$requirements,
          n,
          retained_bytes = 0,
          byte_budget = available
        )

      if (!identical(
        resources[["status"]],
        "prediction_resources_planned"
      ))
        return(resources)

      ids <- universe$original_id[pos]

      if (!n) {

        profiles <- list(
          status = "profile_matrix_constructed",
          block = key,
          original_id = ids,
          profile_ids = ids,
          invalid_ids = ids,
          row_valid = logical(),
          column_ids = model$column_ids,
          L = matrix(
            numeric(),
            nrow = 0L,
            ncol = ncol(model$X),
            dimnames = list(
              NULL, model$column_ids
            )
          ),
          column_map = model$column_map,
          warnings = data.frame(
            original_id = ids,
            variable = character(),
            basis_key = character(),
            warning = character()
          ),
          exclusions = data.frame(
            original_id = ids,
            component_key = character(),
            reason = character(),
            detail = character()
          ),
          fit_authorized = FALSE,
          output_authorized = FALSE
        )

      } else {

        d <- universe$data[
          universe$runtime_position[pos],
          b$requirements$columns,
          drop = FALSE
        ]

        evaluated <-
          .saraRegressionBuilderEvaluatePredictionComponents(
            plan,
            transfer$fitted_parameters,
            b$requirements,
            d,
            ids,
            available
          )

        if (!identical(
          evaluated[["status"]],
          "prediction_components_evaluated"
        ))
          return(evaluated)

        profiles <-
          .saraRegressionBuilderProfileMatrix(
            model,
            evaluated,
            available
          )

        if (!identical(
          profiles[["status"]],
          "profile_matrix_constructed"
        ))
          return(profiles)

        rm(evaluated, d)
      }

      # Every fitted observation must reconstruct
      # a finite row with the original column order.

      analytical <- match(
        model$original_id,
        profiles$profile_ids
      )

      if (anyNA(analytical))
        .saraRegressionSpecFail(
          "missing_analytic_profile",
          "builder.prediction.profiles",
          key
        )

      reconstructed <- profiles$L[
        analytical, , drop = FALSE
      ]

      if (!isTRUE(all.equal(
        unname(reconstructed),
        unname(model$X),
        tolerance = 1e-10
      )))
        .saraRegressionSpecFail(
          "inconsistent_analytic_profile",
          "builder.prediction.profiles",
          key
        )

      transform_valid <- rep(
        NA, length(b$original_id)
      )

      transform_valid[pos] <-
        profiles$row_valid

      candidate <- rep(
        FALSE, length(b$original_id)
      )

      candidate[pos] <- profiles$row_valid

      primary <- b$primary

      primary[pos[!profiles$row_valid]] <-
        "invalid_transform"

      primary[candidate] <-
        "profile_constructible"

      results[[key]] <- list(
        block = key,
        original_id = b$original_id,
        analysis = b$analysis,
        active = b$active,
        input_valid = b$input_valid,
        input_candidate = b$input_candidate,
        transform_valid = transform_valid,
        candidate = candidate,
        candidate_ids =
          b$original_id[candidate],
        primary = primary,
        profiles = profiles,
        input_exclusions = b$exclusions,
        transform_exclusions =
          profiles$exclusions,
        warnings = profiles$warnings,
        prediction_status =
          "pending_estimability",
        fit_authorized = FALSE,
        output_authorized = FALSE
      )

      retained <- .saraRegressionBuilderAdd(
        retained,
        as.double(utils::object.size(
          results[[key]]
        ))
      )

      if (retained > byte_budget)
        return(list(
          status = "resource_limit",
          code = "original_profile_retained_limit",
          fit_authorized = FALSE,
          output_authorized = FALSE
        ))
    }

    list(
      status = "original_profiles_prepared",
      transfer = if (isTRUE(include_transfer))
        transfer else NULL,
      original_id = universe$original_id,
      analysis_ids = initial$analysis_ids,
      blocks = results,
      resources = list(
        retained_estimate = retained,
        byte_budget = byte_budget
      ),
      host_freshness = "unverified",
      execution_context_authorized = FALSE,
      fit_authorized = FALSE,
      output_authorized = FALSE
    )
  })
}
