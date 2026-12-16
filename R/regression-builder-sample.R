# F2-C.3-B.1: provisional analytic sample.
# Preserve the historical F1-B result unchanged.
# Pure R adapter; not a host execution authorization.

.saraRegressionBuilderRequiredVariables <- function(
    model) {

  index <- .saraRegressionExpansionIndex(model)

  if (!identical(
    index[["status"]], "indexed"
  ))
    return(index)

  .saraRegressionSpecResult({

    response <- names(Filter(
      function(v) v$role == "response",
      index$variables
    ))

    predictors <- character()

    # Hierarchical expansion introduces components,
    # not new original variables.
    # Do not materialize Cartesian products here.

    for (request in index$requests) {

      identified <-
        .saraRegressionExpansionIdentity(
          index, request$term
        )

      if (!identical(
        identified[["status"]], "identified"
      ))
        return(identified)

      predictors <- union(
        predictors,
        identified$variables
      )
    }

    predictors <- sort(
      as.character(predictors),
      method = "radix"
    )

    required <- sort(
      as.character(union(
        response, predictors
      )),
      method = "radix"
    )

    list(
      status = "requirements_identified",
      response = response,
      predictor_variables = predictors,
      required_variables = required,
      expansion_materialized = FALSE,
      matrix_allocated = FALSE,
      fit_authorized = FALSE
    )
  })
}

.saraRegressionBuilderPrepareSample <- function(
    model, bindings, data,
    original_id, active,
    byte_budget,
    original_ids = NULL,
    case_label = NULL,
    order_by = NULL,
    expansion_budget = 10000L,
    expansion_byte_budget = 128 * 1024^2,
    include_covariance = FALSE) {

  .saraRegressionSpecResult({

    resolved <- .saraRegressionSpecResolve(
      model, bindings, data
    )

    if (!identical(
      resolved[["status"]], "resolved"
    ) ||
        !isTRUE(resolved[["resolution_ready"]]))
      return(list(
        status = "blocked",
        code = "builder_resolution_not_ready",
        resolution = resolved,
        fit_authorized = FALSE
      ))

    required <-
      .saraRegressionBuilderRequiredVariables(
        resolved$model
      )

    if (!identical(
      required[["status"]],
      "requirements_identified"
    ))
      return(required)

    selected <- resolved$bindings[
      required$required_variables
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

    response <- select_names("response")
    covariates <- select_names("covariate")
    factors <- select_names("factor")

    # Preserve the accepted F1-B interface.
    prepared <- .saraRegressionPrepare(
      data = data,
      response = response,
      covariates = covariates,
      factors = factors,
      original_id = original_id,
      active = active,
      original_ids = original_ids,
      case_label = case_label,
      order_by = order_by
    )

    if (!prepared[["status"]] %in%
        c("ok", "empty_sample"))
      return(list(
        status = prepared[["status"]],
        code = "builder_initial_sample_failed",
        diagnostic = prepared,
        fit_authorized = FALSE
      ))

    # Keep F1-B untouched. Construct a distinct
    # F2 sample with explicit ID alignment.

    ids <- prepared$analysis$original_id
    analytic_data <- prepared$analysis$data

    order_basis <- if (is.null(original_ids))
      "runtime_only" else "original"

    if (!is.null(original_ids)) {

      position <- match(ids, original_ids)

      if (anyNA(position))
        .saraRegressionSpecFail(
          "invalid_analytic_alignment",
          "builder.sample.original_id"
        )

      i <- order(position, method = "radix")

      ids <- ids[i]

      analytic_data <- analytic_data[
        i, , drop = FALSE
      ]
    }

    rownames(analytic_data) <- NULL

    # Runtime masks retain the original F1-B order.
    # Analytic positions follow the F2 sample order.

    rows <- prepared$rows

    rows$analytic_position <- match(
      rows$original_id, ids
    )

    sample <- list(
      original_id = ids,
      data = analytic_data,
      response = unname(
        analytic_data[[response]]
      ),
      order_basis = order_basis
    )

    if (!length(ids))
      return(list(
        status = "empty_sample",
        resolution = resolved,
        requirements = required,
        initial = prepared,
        sample = sample,
        rows = rows,
        plan = NULL,
        resources = NULL,
        matrix_allocated = FALSE,
        fit_authorized = FALSE
      ))

    plan <- .saraRegressionBuilderBasisPlan(
      model = resolved$model,
      bindings = bindings,
      data = data,
      byte_budget = byte_budget,
      expansion_budget = expansion_budget,
      expansion_byte_budget =
        expansion_byte_budget,
      analytic_rows = length(ids)
    )

    if (!identical(
      plan[["status"]], "basis_planned"
    ))
      return(list(
        status = plan[["status"]],
        code = "builder_sample_plan_blocked",
        diagnostic = plan,
        initial = prepared,
        sample = sample,
        rows = rows,
        matrix_allocated = FALSE,
        fit_authorized = FALSE
      ))

    # Independent check against the effective
    # expansion, including automatic terms.

    if (!identical(
      required$required_variables,
      plan$required_variables
    ))
      .saraRegressionSpecFail(
        "inconsistent_required_variables",
        "builder.sample.requirements"
      )

    resources <-
      .saraRegressionBuilderAggregatePlan(
        plan,
        length(ids),
        byte_budget,
        include_covariance
      )

    if (!identical(
      resources[["status"]],
      "aggregate_planned"
    ))
      return(list(
        status = resources[["status"]],
        code = "builder_sample_resource_blocked",
        resources = resources,
        initial = prepared,
        sample = sample,
        rows = rows,
        matrix_allocated = FALSE,
        fit_authorized = FALSE
      ))

    list(
      status = "sample_prepared",
      resolution = resolved,
      requirements = required,
      initial = prepared,
      sample = sample,
      rows = rows,
      plan = plan,
      resources = resources,
      execution_context_authorized = FALSE,
      matrix_allocated = FALSE,
      fit_authorized = FALSE
    )
  })
}
