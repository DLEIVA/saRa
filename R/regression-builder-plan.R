# F2-C.3-A: canonical numerical basis planning.
# No numerical matrices, sample mutation or OLS fitting.
# Semantic resolution alone does not authorize execution.

.saraRegressionBuilderBasisIdentity <- function(atom) {

  identity <- atom

  # Ordinary powers share a basis by variable and
  # centering convention, not by individual exponent.
  if (identical(atom$family, "power"))
    identity$degree <- NULL

  .saraRegressionExpansionKey(identity)
}

.saraRegressionBuilderBasisPlan <- function(
    model, bindings, data,
    byte_budget,
    expansion_budget = 10000L,
    expansion_byte_budget = 128 * 1024^2,
    analytic_rows = NULL) {

  resolved <- .saraRegressionSpecResolve(
    model, bindings, data
  )

  if (!identical(resolved[["status"]], "resolved") ||
      !isTRUE(resolved[["resolution_ready"]]))
    return(list(
      status = "blocked",
      code = "builder_resolution_not_ready",
      resolution = resolved,
      matrix_allocated = FALSE,
      fit_authorized = FALSE
    ))

  .saraRegressionSpecResult({

    planning_rows <- if (is.null(analytic_rows))
      nrow(data) else analytic_rows

    planning_rows <- .saraRegressionBuilderCount(
      planning_rows, "resources.analytic_rows"
    )

    if (planning_rows > nrow(data))
      .saraRegressionSpecFail(
        "invalid_analytic_row_count",
        "resources.analytic_rows"
      )

    factor_bindings <- Filter(
      function(b) identical(b$role, "factor"),
      resolved$bindings
    )

    factor_levels <- lapply(
      factor_bindings,
      function(b) length(b$levels)
    )

    # Use the provisional analytic count when known.
    # Otherwise retain the runtime count as a
    # conservative planning assumption.
    preflight <- .saraRegressionBuilderPreflight(
      resolved$model,
      factor_levels = factor_levels,
      rows = planning_rows,
      byte_budget = byte_budget,
      expansion_budget = expansion_budget,
      expansion_byte_budget = expansion_byte_budget
    )

    if (!identical(preflight[["status"]], "planned"))
      return(list(
        status = preflight[["status"]],
        code = "builder_preflight_blocked",
        preflight = preflight,
        matrix_allocated = FALSE,
        fit_authorized = FALSE
      ))

    expansion <- preflight$expansion

    bases <- list()
    components <- list()

    for (component in expansion$components) {

      operands <- list()

      for (atom in component$product$atoms) {

        binding <- resolved$bindings[[atom$variable]]

        if (is.null(binding) ||
            !identical(binding$status, "resolved"))
          .saraRegressionSpecFail(
            "unresolved_basis_variable",
            "builder.variable",
            atom$variable
          )

        key <- .saraRegressionBuilderBasisIdentity(
          atom
        )

        width <- .saraRegressionBuilderAtomWidth(
          atom, factor_levels
        )

        if (atom$family == "power") {

          basis_width <- atom$degree

          # Exactly one effective power column.
          selection <- as.integer(atom$degree)

        } else {

          basis_width <- width

          # Full functional or categorical basis.
          selection <- seq_len(width)
        }

        if (is.null(bases[[key]])) {

          bases[[key]] <- list(
            key = key,
            family = atom$family,
            variable = atom$variable,
            column = binding$column,
            name = binding$name,
            atom = atom,
            width = basis_width,
            levels = binding$levels,
            reference = binding$reference
          )

        } else if (atom$family == "power") {

          # Enlarge a shared ordinary basis only
          # when a higher effective power is needed.
          if (basis_width > bases[[key]]$width) {

            bases[[key]]$width <- basis_width

            bases[[key]]$atom$degree <-
              atom$degree
          }
        }

        operands[[length(operands) + 1L]] <- list(
          basis_key = key,
          atom = atom,
          columns = selection,
          width = width
        )
      }

      widths <- vapply(
        operands,
        function(op) op$width,
        0
      )

      width <- .saraRegressionBuilderProduct(
        unname(widths)
      )

      expected <- preflight$exact$
        component_widths[[component$key]]

      if (!identical(
        as.double(width),
        as.double(expected)
      ))
        .saraRegressionSpecFail(
          "inconsistent_component_width",
          "builder.component",
          component$key
        )

      components[[component$key]] <- list(
        key = component$key,
        operands = operands,
        width = width,
        first = component$first,
        provenance = component$provenance
      )
    }

    blocks <- lapply(
      expansion$blocks,
      function(block) {

        widths <- vapply(
          components[block$prefix],
          function(component) component$width,
          0
        )

        columns <- Reduce(
          .saraRegressionBuilderAdd,
          unname(widths),
          init = as.double(expansion$intercept)
        )

        expected <- preflight$exact$
          blocks[[block$block]]$columns

        if (!identical(
          as.double(columns),
          as.double(expected)
        ))
          .saraRegressionSpecFail(
            "inconsistent_block_width",
            "builder.block",
            block$block
          )

        list(
          block = block$block,
          prefix = block$prefix,
          added = block$added,
          columns = columns,
          empty = block$empty,
          unchanged = block$unchanged
        )
      }
    )

    required <- resolved$bindings[
      expansion$required_variables
    ]

    roles <- vapply(
      required, function(b) b$role, ""
    )

    select_names <- function(role) {

      unname(vapply(
        required[roles == role],
        function(b) b$name,
        ""
      ))
    }

    list(
      status = "basis_planned",
      resolution = resolved,
      expansion = expansion,
      preflight = preflight,
      bases = bases,
      components = components,
      blocks = blocks,
      required_variables =
        expansion$required_variables,
      response = select_names("response"),
      covariates = select_names("covariate"),
      factors = select_names("factor"),
      factor_levels = factor_levels,
      intercept = expansion$intercept,
      runtime_rows = nrow(data),
      planning_rows = planning_rows,
      matrix_allocated = FALSE,
      fit_authorized = FALSE
    )
  })
}
