# F2-C.3-A.3: aggregate resource accounting.
# Conservative planning, not measured peak memory.
# No numerical matrices or model fitting.

.saraRegressionBuilderSum <- function(x) {

  Reduce(
    .saraRegressionBuilderAdd,
    unname(x),
    init = 0
  )
}

.saraRegressionBuilderBasisCost <- function(
    basis, rows, byte_budget) {

  .saraRegressionSpecResult({

    family <- basis$family
    width <- basis$width

    resources <- switch(
      family,

      power =,
      factor = {

        r <- .saraRegressionBuilderResourcePlan(
          rows = rows,
          columns = width,
          byte_budget = byte_budget,
          matrix_copies = 3L,
          include_qr = FALSE,
          include_covariance = FALSE
        )

        if (!identical(r$status, "planned"))
          return(r)

        extra <- if (family == "power") {

          .saraRegressionBuilderProduct(
            c(rows, 8, 6)
          )

        } else {

          .saraRegressionBuilderAdd(
            .saraRegressionBuilderProduct(
              c(rows, 8, 8)
            ),
            .saraRegressionBuilderProduct(
              c(length(basis$levels), 8, 4)
            )
          )
        }

        r$temporary_bytes <- extra

        r$total_basis_bytes <-
          .saraRegressionBuilderAdd(
            r$estimated_bytes,
            extra
          )

        if (r$total_basis_bytes > byte_budget)
          r$status <- "resource_limit"

        r
      },

      orthogonal = {

        .saraRegressionBuilderOrthogonalResources(
          rows,
          basis$atom$parameters$degree,
          byte_budget,
          fitting = TRUE
        )
      },

      natural_spline =,
      b_spline = {

        request <- .saraRegressionBuilderSplineRequest(
          family,
          basis$atom$parameters
        )

        .saraRegressionBuilderSplineResources(
          rows,
          request$width,
          request$degree,
          byte_budget
        )
      },

      .saraRegressionSpecFail(
        "unsupported_basis_cost",
        "builder.resources.family",
        family
      )
    )

    if (!identical(resources$status, "planned"))
      return(resources)

    retained <- .saraRegressionBuilderProduct(
      c(rows, width, 8)
    )

    # Provisional allowance for column descriptors
    # and fitted parameter metadata.
    metadata <- .saraRegressionBuilderProduct(
      c(width, 256)
    )

    # Include row masks and reasons retained in cache.
    row_metadata <- .saraRegressionBuilderProduct(
      c(rows, 64)
    )

    metadata <- .saraRegressionBuilderAdd(
      metadata,
      row_metadata
    )

    total <- .saraRegressionBuilderAdd(
      resources$total_basis_bytes,
      metadata
    )

    list(
      status = if (total <= byte_budget)
        "planned" else "resource_limit",
      family = family,
      width = width,
      retained_bytes = retained,
      metadata_bytes = metadata,
      estimated_bytes = total,
      detail = resources,
      matrix_allocated = FALSE,
      fit_authorized = FALSE
    )
  })
}

.saraRegressionBuilderComponentCost <- function(
    component, rows, byte_budget) {

  .saraRegressionSpecResult({

    width <- component$width

    operand_widths <- vapply(
      component$operands,
      function(op) op$width,
      0
    )

    selected_width <- .saraRegressionBuilderSum(
      operand_widths
    )

    selection_bytes <- .saraRegressionBuilderProduct(
      c(rows, selected_width, 8)
    )

    resources <- .saraRegressionBuilderResourcePlan(
      rows = rows,
      columns = width,
      byte_budget = byte_budget,
      matrix_copies = if (
        length(component$operands) > 1L
      ) 4L else 1L,
      include_qr = FALSE,
      include_covariance = FALSE
    )

    if (!identical(resources$status, "planned"))
      return(resources)

    temporary_bytes <- .saraRegressionBuilderProduct(
      c(rows, 8, 8)
    )

    provenance_bytes <- .saraRegressionBuilderProduct(
      c(
        width,
        length(component$operands),
        8, 4
      )
    )

    metadata_bytes <- .saraRegressionBuilderProduct(
      c(width, 256)
    )

    total <- .saraRegressionBuilderSum(
      c(
        resources$estimated_bytes,
        selection_bytes,
        temporary_bytes,
        provenance_bytes,
        metadata_bytes
      )
    )

    list(
      status = if (total <= byte_budget)
        "planned" else "resource_limit",
      width = width,
      retained_bytes = resources$matrix_bytes,
      selection_bytes = selection_bytes,
      temporary_bytes = temporary_bytes,
      provenance_bytes = provenance_bytes,
      metadata_bytes = metadata_bytes,
      estimated_bytes = total,
      matrix_allocated = FALSE,
      fit_authorized = FALSE
    )
  })
}

.saraRegressionBuilderAggregatePlan <- function(
    plan, rows, byte_budget,
    include_covariance = FALSE) {

  .saraRegressionSpecResult({

    if (!is.list(plan) ||
        !identical(plan[["status"]], "basis_planned"))
      .saraRegressionSpecFail(
        "invalid_canonical_plan",
        "builder.plan"
      )

    rows <- .saraRegressionBuilderCount(
      rows, "resources.rows"
    )

    byte_budget <- .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    )

    if (rows > plan$runtime_rows)
      .saraRegressionSpecFail(
        "invalid_analytic_row_count",
        "resources.rows"
      )

    if (byte_budget < 1)
      .saraRegressionSpecFail(
        "invalid_resource_budget",
        "resources.byte_budget"
      )

    if (!.saraRegressionSpecScalar(
      include_covariance, "b"
    ))
      .saraRegressionSpecFail(
        "invalid_covariance_flag",
        "resources.covariance"
      )

    basis_costs <- list()
    component_costs <- list()
    block_costs <- list()

    blocked <- function(stage, key, detail) {

      list(
        status = "resource_limit",
        code = "builder_aggregate_stage_limit",
        stage = stage,
        key = key,
        detail = detail,
        byte_budget = byte_budget,
        matrix_allocated = FALSE,
        fit_authorized = FALSE
      )
    }

    # Count each canonical basis exactly once.
    for (key in names(plan$bases)) {

      r <- .saraRegressionBuilderBasisCost(
        plan$bases[[key]],
        rows, byte_budget
      )

      if (identical(r$status, "resource_limit"))
        return(blocked("basis", key, r))

      if (!identical(r$status, "planned"))
        return(r)

      basis_costs[[key]] <- r
    }

    for (key in names(plan$components)) {

      r <- .saraRegressionBuilderComponentCost(
        plan$components[[key]],
        rows, byte_budget
      )

      if (identical(r$status, "resource_limit"))
        return(blocked("component", key, r))

      if (!identical(r$status, "planned"))
        return(r)

      component_costs[[key]] <- r
    }

    for (key in names(plan$blocks)) {

      r <- .saraRegressionBuilderResourcePlan(
        rows = rows,
        columns = plan$blocks[[key]]$columns,
        byte_budget = byte_budget,
        matrix_copies = 2L,
        include_qr = TRUE,
        include_covariance = include_covariance
      )

      if (identical(r$status, "resource_limit"))
        return(blocked("block", key, r))

      if (!identical(r$status, "planned"))
        return(r)

      block_costs[[key]] <- r
    }

    sum_costs <- function(costs, field) {

      .saraRegressionBuilderSum(
        vapply(
          costs,
          function(r) r[[field]],
          0
        )
      )
    }

    basis_bytes <- sum_costs(
      basis_costs, "estimated_bytes"
    )

    component_bytes <- sum_costs(
      component_costs, "estimated_bytes"
    )

    block_bytes <- sum_costs(
      block_costs, "estimated_bytes"
    )

    retained_basis_bytes <- sum_costs(
      basis_costs, "retained_bytes"
    )

    retained_component_bytes <- sum_costs(
      component_costs, "retained_bytes"
    )

    # Additional allowance for masks, row IDs,
    # response and stabilization bookkeeping.
    context_bytes <- .saraRegressionBuilderAdd(
      .saraRegressionBuilderProduct(
        c(rows, 128)
      ),
      .saraRegressionBuilderProduct(
        c(
          rows,
          length(plan$required_variables),
          16
        )
      )
    )

    # Upper bound on exclusion records per iteration.
    # One record per row and operand, plus possible
    # interaction-specific transformation failures.
    record_slots <- .saraRegressionBuilderSum(
      vapply(
        plan$components,
        function(component) {
          k <- length(component$operands)
          as.double(k + (k > 1L))
        },
        0
      )
    )

    exclusion_records <-
      .saraRegressionBuilderMultiply(
        rows, record_slots
      )

    exclusion_bytes <-
      .saraRegressionBuilderMultiply(
        exclusion_records, 256
      )

    context_bytes <- .saraRegressionBuilderAdd(
      context_bytes, exclusion_bytes
    )

    total <- .saraRegressionBuilderSum(
      c(
        basis_bytes,
        component_bytes,
        block_bytes,
        context_bytes
      )
    )

    exceeds <- total > byte_budget

    list(
      status = if (exceeds)
        "resource_limit" else "aggregate_planned",
      code = if (exceeds)
        "aggregate_resource_budget_exceeded"
      else NULL,
      stage = "aggregate",
      rows = rows,
      basis_costs = basis_costs,
      component_costs = component_costs,
      block_costs = block_costs,
      basis_bytes = basis_bytes,
      component_bytes = component_bytes,
      block_bytes = block_bytes,
      context_bytes = context_bytes,
      exclusion_records = exclusion_records,
      exclusion_bytes = exclusion_bytes,
      retained_basis_bytes = retained_basis_bytes,
      retained_component_bytes =
        retained_component_bytes,
      estimated_bytes = total,
      byte_budget = byte_budget,
      remaining_bytes = byte_budget - total,
      include_covariance = include_covariance,
      estimation = "conservative_sum",
      matrix_allocated = FALSE,
      fit_authorized = FALSE
    )
  })
}
