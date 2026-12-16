# F2-C.3-A.4: evaluate one identified analytic sample.
# No sample stabilization or OLS fitting.
# Canonical plan and aggregate resources are mandatory.

.saraRegressionBuilderFitBasis <- function(
    basis, x, byte_budget) {

  atom <- basis$atom

  switch(
    basis$family,

    power = .saraRegressionBuilderPowerFit(
      x,
      atom$degree,
      atom$centered,
      byte_budget
    ),

    orthogonal = .saraRegressionBuilderOrthogonalFit(
      x,
      atom$parameters$degree,
      byte_budget
    ),

    factor = .saraRegressionBuilderFactorFit(
      x,
      basis$levels,
      basis$reference,
      byte_budget
    ),

    natural_spline =,
    b_spline = .saraRegressionBuilderSplineFit(
      x,
      basis$family,
      atom$parameters,
      byte_budget
    ),

    .saraRegressionSpecFail(
      "unsupported_builder_basis",
      "builder.basis.family",
      basis$family
    )
  )
}

# Only sample-dependent construction failures
# can be reconsidered after justified exclusions.

.saraRegressionBuilderDeferredError <- function(
    basis, result) {

  code <- result[["code"]]

  if (is.null(code))
    return(FALSE)

  if (basis$family == "orthogonal")
    return(code %in% c(
      "insufficient_distinct_values",
      "orthogonal_construction_failed",
      "nonfinite_orthogonal_basis",
      "invalid_orthogonal_recurrence"
    ))

  if (basis$family == "power")
    return(code == "nonfinite_basis_center")

  if (basis$family %in%
      c("natural_spline", "b_spline")) {

    p <- basis$atom$parameters

    if (code == "invalid_spline_boundary")
      return(
        is.null(p[["lower"]]) &&
        is.null(p[["upper"]])
      )

    if (code == "invalid_spline_knots")
      return(
        identical(p[["mode"]], "automatic") ||
        (
          is.null(p[["lower"]]) &&
          is.null(p[["upper"]])
        )
      )

    return(code == "spline_evaluation_failed")
  }

  FALSE
}

.saraRegressionBuilderSelectOperand <- function(
    operand, fitted, original_id) {

  .saraRegressionSpecResult({

    if (!identical(
      fitted[["status"]], "basis_fitted"
    ) ||
        !identical(
          fitted[["original_id"]], original_id
        ))
      .saraRegressionSpecFail(
        "incompatible_operand_sample",
        "builder.operand"
      )

    columns <- operand$columns
    m <- fitted$matrix

    if (length(columns) != operand$width ||
        anyNA(columns) ||
        any(columns < 1L) ||
        any(columns > ncol(m)))
      .saraRegressionSpecFail(
        "invalid_operand_columns",
        "builder.operand.columns"
      )

    values <- m[, columns, drop = FALSE]

    input_valid <- fitted$input_valid

    # Validity belongs to selected columns,
    # not to unused columns of a shared basis.
    valid <- input_valid &
      rowSums(!is.finite(values)) == 0

    reasons <- rep.int(
      "valid", length(original_id)
    )

    reasons[!input_valid] <-
      "invalid_input"

    reasons[input_valid & !valid] <-
      "invalid_transform"

    list(
      status = "evaluated",
      original_id = original_id,
      matrix = values,
      row_valid = valid,
      input_valid = input_valid,
      transform_valid = valid,
      reasons = reasons,
      basis_key = operand$basis_key,
      selected_columns = columns,
      fit_authorized = FALSE
    )
  })
}

.saraRegressionBuilderEvaluateIteration <- function(
    plan, analytic_data, original_id,
    byte_budget,
    include_covariance = FALSE) {

  .saraRegressionSpecResult({

    if (!is.list(plan) ||
        !identical(
          plan[["status"]], "basis_planned"
        ))
      .saraRegressionSpecFail(
        "invalid_canonical_plan",
        "builder.plan"
      )

    if (!identical(
      class(analytic_data), "data.frame"
    ))
      .saraRegressionSpecFail(
        "invalid_analytic_data",
        "builder.data"
      )

    if (!.saraRegressionIds(original_id) ||
        length(original_id) !=
          nrow(analytic_data))
      .saraRegressionSpecFail(
        "invalid_analytic_ids",
        "builder.original_id"
      )

    original_id <- unname(original_id)

    n <- length(original_id)

    if (!n)
      return(list(
        status = "empty_sample",
        original_id = original_id,
        fit_authorized = FALSE
      ))

    required <- c(
      plan$response,
      plan$covariates,
      plan$factors
    )

    if (anyDuplicated(names(analytic_data)) ||
        !all(required %in% names(analytic_data)))
      .saraRegressionSpecFail(
        "missing_analytic_columns",
        "builder.data"
      )

    # Do not bypass the aggregate resource gate.
    resources <- .saraRegressionBuilderAggregatePlan(
      plan,
      n,
      byte_budget,
      include_covariance
    )

    if (!identical(
      resources[["status"]],
      "aggregate_planned"
    ))
      return(list(
        status = resources[["status"]],
        code = "builder_iteration_resource_blocked",
        resources = resources,
        matrix_allocated = FALSE,
        fit_authorized = FALSE
      ))

    # F1-B must supply a valid provisional sample.
    for (name in c(
      plan$response, plan$covariates
    )) {

      x <- analytic_data[[name]]

      if (!.saraRegressionBuilderNumericVector(x) ||
          any(!is.finite(x)))
        .saraRegressionSpecFail(
          "invalid_provisional_sample",
          "builder.data",
          name
        )
    }

    for (name in plan$factors) {

      x <- analytic_data[[name]]

      if (!.saraRegressionFactor(x) ||
          anyNA(x))
        .saraRegressionSpecFail(
          "invalid_provisional_sample",
          "builder.data",
          name
        )
    }

    fitted <- list()
    components <- list()
    deferred <- list()
    unavailable <- character()
    exclusions <- list()

    terminal <- function(stage, key, result) {

      list(
        status = result[["status"]],
        code = "builder_iteration_failed",
        stage = stage,
        key = key,
        diagnostic = result,
        original_id = original_id,
        resources = resources,
        fit_authorized = FALSE
      )
    }

    record_invalid <- function(
        key, kind, result) {

      invalid <- which(!result$row_valid)

      if (length(invalid))
        exclusions[[length(exclusions) + 1L]] <<-
          data.frame(
            original_id = original_id[invalid],
            kind = rep.int(kind, length(invalid)),
            key = rep.int(key, length(invalid)),
            reason = rep.int(
              "invalid_transform",
              length(invalid)
            ),
            detail = result$reasons[invalid],
            stringsAsFactors = FALSE
          )
    }

    # Construct every canonical basis once.
    # A deferred error does not prevent evaluation
    # of independent bases in the same iteration.

    for (key in names(plan$bases)) {

      basis <- plan$bases[[key]]

      r <- .saraRegressionBuilderFitBasis(
        basis,
        analytic_data[[basis$name]],
        byte_budget
      )

      if (!identical(
        r[["status"]], "basis_fitted"
      )) {

        if (.saraRegressionBuilderDeferredError(
          basis, r
        )) {

          deferred[[key]] <- r
          next
        }

        return(terminal("basis", key, r))
      }

      if (!is.matrix(r$matrix) ||
          nrow(r$matrix) != n ||
          ncol(r$matrix) != basis$width)
        .saraRegressionSpecFail(
          "inconsistent_fitted_basis_dimensions",
          "builder.basis",
          key
        )

      r$original_id <- original_id

      fitted[[key]] <- r
    }

    # Evaluate components in canonical operand order.

    for (key in names(plan$components)) {

      component <- plan$components[[key]]

      basis_keys <- vapply(
        component$operands,
        function(op) op$basis_key,
        ""
      )

      if (!all(basis_keys %in% names(fitted))) {

        unavailable <- c(unavailable, key)
        next
      }

      operands <- list()

      for (j in seq_along(
        component$operands
      )) {

        op <- component$operands[[j]]

        r <- .saraRegressionBuilderSelectOperand(
          op,
          fitted[[op$basis_key]],
          original_id
        )

        if (!identical(
          r[["status"]], "evaluated"
        ))
          return(
            terminal("operand", key, r)
          )

        operands[[j]] <- r

        # Preserve evidence even when another
        # component later fails globally.
        record_invalid(
          key,
          paste0("operand_", j),
          r
        )
      }

      if (length(operands) == 1L) {

        r <- operands[[1L]]

        r$provenance <- matrix(
          seq_len(ncol(r$matrix)),
          ncol = 1L
        )

      } else {

        r <- .saraRegressionBuilderInteraction(
          operands,
          byte_budget
        )

        if (!identical(
          r[["status"]], "evaluated"
        ))
          return(
            terminal("component", key, r)
          )

        # Only new product failures are recorded
        # here; operand failures were recorded above.
        product_failed <-
          r$input_valid & !r$row_valid

        evidence <- r
        evidence$row_valid <- !product_failed

        record_invalid(
          key, "interaction", evidence
        )
      }

      if (nrow(r$matrix) != n ||
          ncol(r$matrix) != component$width)
        .saraRegressionSpecFail(
          "inconsistent_component_dimensions",
          "builder.component",
          key
        )

      r$original_id <- original_id
      r$key <- key
      r$structural_provenance <-
        component$provenance

      r$operand_columns <- lapply(
        component$operands,
        function(op) op$columns
      )

      components[[key]] <- r
    }

    # Inspect independently available operands of
    # components blocked by a deferred basis error.

    for (key in unavailable) {

      component <- plan$components[[key]]

      for (j in seq_along(
        component$operands
      )) {

        op <- component$operands[[j]]

        if (!op$basis_key %in% names(fitted))
          next

        r <- .saraRegressionBuilderSelectOperand(
          op,
          fitted[[op$basis_key]],
          original_id
        )

        if (!identical(
          r[["status"]], "evaluated"
        ))
          return(
            terminal("operand", key, r)
          )

        record_invalid(
          key,
          paste0("operand_", j),
          r
        )
      }
    }

    exclusions <- if (length(exclusions)) {

      out <- unique(
        do.call(rbind, exclusions)
      )

      out <- out[
        order(
          match(out$original_id, original_id),
          out$key,
          out$kind,
          method = "radix"
        ),
        ,
        drop = FALSE
      ]

      rownames(out) <- NULL
      out

    } else {

      data.frame(
        original_id = original_id[FALSE],
        kind = character(),
        key = character(),
        reason = character(),
        detail = character(),
        stringsAsFactors = FALSE
      )
    }

    invalid_ids <- original_id[
      original_id %in% exclusions$original_id
    ]

    row_valid <- !original_id %in% invalid_ids

    # The caller decides whether to iterate.
    # No rows are actually removed here.

    status <- if (length(invalid_ids)) {
      "iteration_exclusions"
    } else if (length(deferred)) {
      "iteration_global_error"
    } else {
      "iteration_valid"
    }

    list(
      status = status,
      original_id = original_id,
      response = unname(
        analytic_data[[plan$response]]
      ),
      bases = fitted,
      components = components,
      row_valid = row_valid,
      invalid_ids = invalid_ids,
      exclusions = exclusions,
      deferred_errors = deferred,
      unavailable_components = unavailable,
      resources = resources,
      basis_count = length(fitted),
      component_count = length(components),
      fit_authorized = FALSE
    )
  })
}
