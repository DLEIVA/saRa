# F2-D.2: evaluate fitted bases on prediction profiles.
# No basis reestimation, OLS or output authorization.

.saraRegressionBuilderPredictionBasis <- function(
    definition, fitted, x,
    original_id, byte_budget) {

  .saraRegressionSpecResult({

    if (!.saraRegressionIds(original_id) ||
        length(x) != length(original_id))
      .saraRegressionSpecFail(
        "invalid_prediction_basis_alignment",
        "builder.prediction.basis"
      )

    evaluator <- switch(
      definition$family,
      power =
        .saraRegressionBuilderPowerEvaluate,
      orthogonal =
        .saraRegressionBuilderOrthogonalEvaluate,
      factor =
        .saraRegressionBuilderFactorEvaluate,
      natural_spline =
        .saraRegressionBuilderSplineEvaluate,
      b_spline =
        .saraRegressionBuilderSplineEvaluate,
      NULL
    )

    if (is.null(evaluator))
      .saraRegressionSpecFail(
        "unsupported_prediction_basis",
        "builder.prediction.basis"
      )

    evaluated <- evaluator(
      fitted, x, byte_budget
    )

    if (!identical(
      evaluated[["status"]], "evaluated"
    ))
      return(evaluated)

    if (!identical(evaluated$basis, fitted) ||
        !is.matrix(evaluated$matrix) ||
        nrow(evaluated$matrix) !=
          length(original_id) ||
        ncol(evaluated$matrix) !=
          definition$width ||
        !is.logical(evaluated$input_valid) ||
        length(evaluated$input_valid) !=
          length(original_id) ||
        anyNA(evaluated$input_valid))
      .saraRegressionSpecFail(
        "inconsistent_prediction_basis",
        "builder.prediction.basis"
      )

    evaluated$original_id <- original_id
    evaluated$key <- definition$key

    evaluated
  })
}

.saraRegressionBuilderPredictionOperand <- function(
    operand, evaluated, original_id) {

  .saraRegressionSpecResult({

    if (!identical(
      evaluated[["status"]], "evaluated"
    ) ||
        !identical(
          evaluated[["original_id"]],
          original_id
        ) ||
        !identical(
          evaluated[["key"]],
          operand$basis_key
        ))
      .saraRegressionSpecFail(
        "incompatible_prediction_operand",
        "builder.prediction.operand"
      )

    # Reuse the accepted selected-column contract.
    # This local adapter does not refit the basis.

    adapter <- evaluated
    adapter$status <- "basis_fitted"

    .saraRegressionBuilderSelectOperand(
      operand,
      adapter,
      original_id
    )
  })
}

.saraRegressionBuilderPredictionResources <- function(
    plan, required, rows,
    retained_bytes, byte_budget) {

  .saraRegressionSpecResult({

    rows <- .saraRegressionBuilderCount(
      rows, "resources.rows"
    )

    byte_budget <- .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    )

    retained_bytes <- .saraRegressionBuilderCount(
      retained_bytes, "resources.retained"
    )

    if (byte_budget < 1)
      .saraRegressionSpecFail(
        "invalid_resource_budget",
        "resources.byte_budget"
      )

    total <- .saraRegressionBuilderAdd(
      retained_bytes, 4096
    )

    basis_costs <- list()

    for (key in required$basis_keys) {

      b <- plan$bases[[key]]

      cost <- .saraRegressionBuilderBasisCost(
        b, rows, byte_budget
      )

      if (!identical(
        cost[["status"]], "planned"
      ))
        return(list(
          status = "resource_limit",
          code = "prediction_basis_budget_exceeded",
          diagnostic = cost,
          fit_authorized = FALSE,
          output_authorized = FALSE
        ))

      basis_costs[[key]] <- cost

      total <- .saraRegressionBuilderAdd(
        total, cost$estimated_bytes
      )
    }

    component_costs <- list()

    for (key in required$component_keys) {

      component <- plan$components[[key]]

      cost <- .saraRegressionBuilderComponentCost(
        component, rows, byte_budget
      )

      if (!identical(
        cost[["status"]], "planned"
      ))
        return(list(
          status = "resource_limit",
          code = "prediction_component_budget_exceeded",
          diagnostic = cost,
          fit_authorized = FALSE,
          output_authorized = FALSE
        ))

      component_costs[[key]] <- cost

      total <- .saraRegressionBuilderAdd(
        total, cost$estimated_bytes
      )
    }

    records <- .saraRegressionBuilderMultiply(
      rows,
      length(required$basis_keys) * 2 +
        length(required$component_keys)
    )

    key_bytes <- .saraRegressionBuilderSum(
      nchar(
        c(
          required$basis_keys,
          required$component_keys
        ),
        type = "bytes"
      )
    )

    metadata <- .saraRegressionBuilderSum(c(
      .saraRegressionBuilderMultiply(
        records, 512
      ),
      .saraRegressionBuilderMultiply(
        rows,
        .saraRegressionBuilderMultiply(
          key_bytes, 4
        )
      ),
      .saraRegressionBuilderMultiply(
        rows, 128
      )
    ))

    total <- .saraRegressionBuilderAdd(
      total, metadata
    )

    list(
      status = if (total <= byte_budget)
        "prediction_resources_planned"
      else
        "resource_limit",
      code = if (total <= byte_budget)
        "ok"
      else
        "prediction_aggregate_budget_exceeded",
      estimated_bytes = total,
      byte_budget = byte_budget,
      retained_bytes = retained_bytes,
      basis_costs = basis_costs,
      component_costs = component_costs,
      metadata_bytes = metadata,
      estimation = "conservative_sum",
      fit_authorized = FALSE,
      output_authorized = FALSE
    )
  })
}

.saraRegressionBuilderEvaluatePredictionComponents <- function(
    plan, fitted_parameters, required,
    data, original_id, byte_budget,
    retained_bytes = 0) {

  .saraRegressionSpecResult({

    if (!identical(
      plan[["status"]], "basis_planned"
    ) ||
        !is.data.frame(data) ||
        !.saraRegressionIds(original_id) ||
        nrow(data) != length(original_id))
      .saraRegressionSpecFail(
        "invalid_prediction_component_input",
        "builder.prediction.components"
      )

    if (!all(required$columns %in% names(data)) ||
        !all(required$basis_keys %in%
          names(fitted_parameters)) ||
        !all(required$basis_keys %in%
          names(plan$bases)) ||
        !all(required$component_keys %in%
          names(plan$components)))
      .saraRegressionSpecFail(
        "incomplete_prediction_requirements",
        "builder.prediction.components"
      )

    resources <-
      .saraRegressionBuilderPredictionResources(
        plan,
        required,
        nrow(data),
        retained_bytes,
        byte_budget
      )

    if (!identical(
      resources[["status"]],
      "prediction_resources_planned"
    ))
      return(resources)

    n <- nrow(data)

    available <- byte_budget - retained_bytes

    bases <- list()
    components <- list()

    warning_records <- list()
    invalid_records <- list()

    for (key in required$basis_keys) {

      b <- plan$bases[[key]]

      evaluated <-
        .saraRegressionBuilderPredictionBasis(
          b,
          fitted_parameters[[key]],
          data[[b$name]],
          original_id,
          available
        )

      if (!identical(
        evaluated[["status"]], "evaluated"
      ))
        return(evaluated)

      bases[[key]] <- evaluated

      warning_fields <- c(
        outside_analytic_range =
          "outside_analytic_range",
        outside_boundary =
          "outside_spline_boundary"
      )

      for (field in names(warning_fields)) {

        flag <- evaluated[[field]]

        if (is.null(flag))
          next

        if (!is.logical(flag) ||
            length(flag) != n ||
            anyNA(flag))
          .saraRegressionSpecFail(
            "invalid_prediction_warning_mask",
            "builder.prediction.basis",
            key
          )

        if (any(flag)) {

          warning_records[[
            length(warning_records) + 1L
          ]] <- data.frame(
            original_id = original_id[flag],
            variable = b$name,
            basis_key = key,
            warning = unname(
              warning_fields[[field]]
            ),
            stringsAsFactors = FALSE
          )
        }
      }
    }

    row_valid <- rep(TRUE, n)

    for (key in required$component_keys) {

      component <- plan$components[[key]]

      operands <- list()

      for (op in component$operands) {

        selected <-
          .saraRegressionBuilderPredictionOperand(
            op,
            bases[[op$basis_key]],
            original_id
          )

        if (!identical(
          selected[["status"]], "evaluated"
        ))
          return(selected)

        operands[[length(operands) + 1L]] <-
          selected
      }

      if (length(operands) == 1L) {

        result <- operands[[1L]]

        result$provenance <- matrix(
          seq_len(ncol(result$matrix)),
          ncol = 1L
        )

      } else {

        result <-
          .saraRegressionBuilderInteraction(
            operands, available
          )
      }

      if (!identical(
        result[["status"]], "evaluated"
      ))
        return(result)

      if (!is.matrix(result$matrix) ||
          nrow(result$matrix) != n ||
          ncol(result$matrix) !=
            component$width ||
          !is.logical(result$row_valid) ||
          length(result$row_valid) != n ||
          anyNA(result$row_valid))
        .saraRegressionSpecFail(
          "invalid_prediction_component",
          "builder.prediction.components",
          key
        )

      result$original_id <- original_id
      result$key <- key

      result$structural_provenance <-
        component$provenance

      result$operand_columns <- lapply(
        component$operands,
        function(op) op$columns
      )

      row_valid <- row_valid & result$row_valid

      invalid <- !result$row_valid

      if (any(invalid)) {

        invalid_records[[
          length(invalid_records) + 1L
        ]] <- data.frame(
          original_id = original_id[invalid],
          component_key = key,
          reason = "invalid_transform",
          detail = result$reasons[invalid],
          stringsAsFactors = FALSE
        )
      }

      components[[key]] <- result
    }

    warnings <- if (length(warning_records)) {

      unique(do.call(rbind, warning_records))

    } else {

      data.frame(
        original_id = original_id[FALSE],
        variable = character(),
        basis_key = character(),
        warning = character(),
        stringsAsFactors = FALSE
      )
    }

    exclusions <- if (length(invalid_records)) {

      unique(do.call(rbind, invalid_records))

    } else {

      data.frame(
        original_id = original_id[FALSE],
        component_key = character(),
        reason = character(),
        detail = character(),
        stringsAsFactors = FALSE
      )
    }

    rownames(warnings) <- NULL
    rownames(exclusions) <- NULL

    list(
      status = "prediction_components_evaluated",
      original_id = original_id,
      bases = bases,
      components = components,
      row_valid = unname(row_valid),
      valid_ids = original_id[row_valid],
      invalid_ids = original_id[!row_valid],
      warnings = warnings,
      exclusions = exclusions,
      resources = resources,
      fit_authorized = FALSE,
      output_authorized = FALSE
    )
  })
}
