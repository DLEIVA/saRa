# F2-C: numerical resource preflight.
# No Cartesian materialization, matrices or statistical fitting.

.saraRegressionBuilderCount <- function(x, field) {
  if (!is.numeric(x) ||
      length(x) != 1L ||
      !is.null(attributes(x)) ||
      !is.finite(x) ||
      x < 0 ||
      x != floor(x) ||
      x > 2^53 - 1)
    .saraRegressionSpecFail(
      "invalid_resource_count", field
    )

  as.double(x)
}

.saraRegressionBuilderAdd <- function(a, b) {
  a <- .saraRegressionBuilderCount(a, "resources.a")
  b <- .saraRegressionBuilderCount(b, "resources.b")

  if (a > (2^53 - 1) - b)
    .saraRegressionSpecFail(
      "resource_arithmetic_capacity",
      "resources.addition",
      status = "resource_limit"
    )

  a + b
}

.saraRegressionBuilderMultiply <- function(a, b) {
  a <- .saraRegressionBuilderCount(a, "resources.a")
  b <- .saraRegressionBuilderCount(b, "resources.b")

  if (b != 0 && a > floor((2^53 - 1) / b))
    .saraRegressionSpecFail(
      "resource_arithmetic_capacity",
      "resources.multiplication",
      status = "resource_limit"
    )

  a * b
}

.saraRegressionBuilderProduct <- function(sizes) {
  if (!is.numeric(sizes) ||
      !is.null(attributes(sizes)))
    .saraRegressionSpecFail(
      "invalid_resource_dimensions",
      "resources.dimensions"
    )

  sizes <- vapply(
    sizes,
    .saraRegressionBuilderCount,
    0,
    field = "resources.dimensions"
  )

  if (any(sizes == 0))
    return(0)

  result <- 1

  for (size in sizes)
    result <- .saraRegressionBuilderMultiply(
      result, size
    )

  result
}

.saraRegressionBuilderResourcePlan <- function(
    rows, columns,
    byte_budget,
    matrix_copies = 2L,
    include_qr = TRUE,
    include_covariance = FALSE) {

  .saraRegressionSpecResult({

    n <- .saraRegressionBuilderCount(
      rows, "resources.rows"
    )

    p <- .saraRegressionBuilderCount(
      columns, "resources.columns"
    )

    budget <- .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    )

    copies <- .saraRegressionBuilderCount(
      matrix_copies, "resources.matrix_copies"
    )

    if (budget < 1 || copies < 1)
      .saraRegressionSpecFail(
        "invalid_resource_budget", "resources"
      )

    if (!.saraRegressionSpecScalar(include_qr, "b") ||
        !.saraRegressionSpecScalar(include_covariance, "b"))
      .saraRegressionSpecFail(
        "invalid_resource_options", "resources"
      )

    matrix_bytes <- .saraRegressionBuilderProduct(
      c(n, p, 8)
    )

    copies_bytes <- .saraRegressionBuilderMultiply(
      matrix_bytes, copies - 1
    )

    # Planning allowances, not measured peak RAM.
    qr_bytes <- if (include_qr)
      .saraRegressionBuilderAdd(
        matrix_bytes,
        .saraRegressionBuilderProduct(
          c(min(n, p), min(n, p), 8)
        )
      )
    else 0

    covariance_bytes <- if (include_covariance)
      .saraRegressionBuilderProduct(c(p, p, 8))
    else 0

    estimated <- Reduce(
      .saraRegressionBuilderAdd,
      c(
        matrix_bytes,
        copies_bytes,
        qr_bytes,
        covariance_bytes
      ),
      init = 0
    )

    dimensions_supported <-
      n <= .Machine$integer.max &&
      p <= .Machine$integer.max

    blockers <- c(
      if (!dimensions_supported)
        "matrix_dimension_capacity",
      if (estimated > budget)
        "resource_byte_budget_exceeded"
    )

    list(
      status = if (length(blockers))
        "resource_limit" else "planned",

      blockers = blockers,
      rows = n,
      columns = p,

      matrix_bytes = matrix_bytes,
      copies_bytes = copies_bytes,
      qr_bytes = qr_bytes,
      covariance_bytes = covariance_bytes,

      estimated_bytes = estimated,
      byte_budget = budget,

      matrix_allocated = FALSE,
      fit_authorized = FALSE
    )
  })
}

.saraRegressionBuilderInteractionPlan <- function(
    widths, rows, byte_budget,
    hierarchy = "strong",
    intercept = TRUE,
    matrix_copies = 2L,
    include_qr = TRUE,
    include_covariance = FALSE) {

  .saraRegressionSpecResult({

    if (!.saraRegressionSpecScalar(hierarchy, "s") ||
        !hierarchy %in% c("strong", "restricted") ||
        !.saraRegressionSpecScalar(intercept, "b"))
      .saraRegressionSpecFail(
        "invalid_interaction_options", "resources"
      )

    if (!is.numeric(widths) ||
        !is.null(attributes(widths)) ||
        !length(widths))
      .saraRegressionSpecFail(
        "invalid_interaction_widths", "resources.widths"
      )

    widths <- vapply(
      widths,
      .saraRegressionBuilderCount,
      0,
      field = "resources.widths"
    )

    if (any(widths < 1))
      .saraRegressionSpecFail(
        "invalid_interaction_widths", "resources.widths"
      )

    components <- if (hierarchy == "strong") {

      marginal <- vapply(
        widths,
        function(w)
          .saraRegressionBuilderAdd(w, 1),
        0
      )

      .saraRegressionBuilderProduct(marginal) - 1

    } else {

      .saraRegressionBuilderProduct(widths)
    }

    columns <- .saraRegressionBuilderAdd(
      components, as.double(intercept)
    )

    result <- .saraRegressionBuilderResourcePlan(
      rows, columns, byte_budget,
      matrix_copies,
      include_qr,
      include_covariance
    )

    result$predictor_columns <- components
    result$hierarchy <- hierarchy
    result$intercept <- intercept
    result
  })
}

# Width of an effective atom, prior to numerical evaluation.
# Spline parameter admissibility requires a separate gate.

.saraRegressionBuilderAtomWidth <- function(
    atom, factor_levels) {

  p <- atom$parameters

  width <- switch(
    atom$family,

    power = 1,

    factor = {
      k <- factor_levels[[atom$variable]]

      if (is.null(k))
        .saraRegressionSpecFail(
          "missing_factor_dimension",
          "resources.factor", atom$variable
        )

      k <- .saraRegressionBuilderCount(
        k, "resources.factor.levels"
      )

      if (k < 1)
        .saraRegressionSpecFail(
          "invalid_factor_dimension",
          "resources.factor", atom$variable
        )

      k - 1
    },

    orthogonal = p$degree,

    natural_spline =,
    b_spline = {

      intercept <- if (is.null(p$basis_intercept))
        FALSE else p$basis_intercept

      if (!.saraRegressionSpecScalar(intercept, "b"))
        .saraRegressionSpecFail(
          "invalid_basis_intercept",
          "resources.spline"
        )

      degree <- if (atom$family == "natural_spline")
        1 else if (is.null(p$degree)) 3 else p$degree

      degree <- .saraRegressionBuilderCount(
        degree, "resources.spline.degree"
      )

      if (degree < 1)
        .saraRegressionSpecFail(
          "invalid_spline_degree",
          "resources.spline"
        )

      minimum <- .saraRegressionBuilderAdd(
        degree, as.double(intercept)
      )

      if (identical(p$mode, "automatic")) {

        df <- .saraRegressionBuilderCount(
          p$df, "resources.spline.df"
        )

        # R may adjust insufficient df automatically.
        # The builder must not modify requests silently.
        if (df < minimum)
          .saraRegressionSpecFail(
            "insufficient_spline_df",
            "resources.spline.df"
          )

        df

      } else if (identical(p$mode, "manual")) {

        .saraRegressionBuilderAdd(
          length(p$knot), minimum
        )

      } else {

        .saraRegressionSpecFail(
          "invalid_spline_mode",
          "resources.spline.mode"
        )
      }
    },

    .saraRegressionSpecFail(
      "unsupported_numeric_atom",
      "resources.atom.family"
    )
  )

  .saraRegressionBuilderCount(
    width, "resources.atom.width"
  )
}

.saraRegressionBuilderComponentWidth <- function(
    component, factor_levels) {

  sizes <- vapply(
    component$product$atoms,
    .saraRegressionBuilderAtomWidth,
    0,
    factor_levels = factor_levels
  )

  .saraRegressionBuilderProduct(sizes)
}

.saraRegressionBuilderBlockPlan <- function(
    expansion, factor_levels,
    rows, byte_budget,
    matrix_copies = 2L,
    include_qr = TRUE,
    include_covariance = FALSE) {

  .saraRegressionSpecResult({

    if (!identical(expansion$status, "expanded"))
      .saraRegressionSpecFail(
        "invalid_numeric_expansion",
        "resources.expansion"
      )

    widths <- vapply(
      expansion$components,
      .saraRegressionBuilderComponentWidth,
      0,
      factor_levels = factor_levels
    )

    blocks <- list()
    aggregate_bytes <- 0
    peak_model_bytes <- 0
    blockers <- character()

    for (id in names(expansion$blocks)) {

      block <- expansion$blocks[[id]]

      if (!all(block$prefix %in% names(widths)))
        .saraRegressionSpecFail(
          "unknown_numeric_component",
          "resources.block", id
        )

      columns <- Reduce(
        .saraRegressionBuilderAdd,
        unname(widths[block$prefix]),
        init = as.double(expansion$intercept)
      )

      planned <- .saraRegressionBuilderResourcePlan(
        rows, columns, byte_budget,
        matrix_copies,
        include_qr,
        include_covariance
      )

      if (is.null(planned$estimated_bytes))
        return(planned)

      blocks[[id]] <- planned

      aggregate_bytes <- .saraRegressionBuilderAdd(
        aggregate_bytes,
        planned$estimated_bytes
      )

      peak_model_bytes <- max(
        peak_model_bytes,
        planned$estimated_bytes
      )

      blockers <- union(
        blockers, planned$blockers
      )
    }

    if (aggregate_bytes > byte_budget)
      blockers <- union(
        blockers,
        "aggregate_resource_budget_exceeded"
      )

    list(
      status = if (length(blockers))
        "resource_limit" else "planned",

      component_widths = widths,
      blocks = blocks,

      aggregate_bytes = aggregate_bytes,
      largest_model_bytes = peak_model_bytes,
      byte_budget = byte_budget,
      blockers = blockers,

      matrix_allocated = FALSE,
      fit_authorized = FALSE
    )
  })
}

# Pre-expansion upper bounds.
# Repeated requests and overlapping marginal terms may
# contribute to the bound more than once.

.saraRegressionBuilderRequestBound <- function(
    identity, factor_levels, hierarchy) {

  atoms <- if (hierarchy == "strong")
    identity$product$atoms
  else identity$source_atoms

  widths <- vapply(
    atoms,
    function(atom) {
      if (atom$family == "power")
        atom$degree
      else
        .saraRegressionBuilderAtomWidth(
          atom, factor_levels
        )
    },
    0
  )

  if (hierarchy == "strong") {

    sizes <- vapply(
      widths,
      function(w)
        .saraRegressionBuilderAdd(w, 1),
      0
    )

    .saraRegressionBuilderProduct(sizes) - 1

  } else {

    .saraRegressionBuilderProduct(widths)
  }
}

.saraRegressionBuilderPreflight <- function(
    model, factor_levels, rows,
    byte_budget,
    expansion_budget = 10000L,
    expansion_byte_budget = 128 * 1024^2,
    matrix_copies = 2L,
    include_qr = TRUE,
    include_covariance = FALSE) {

  index <- .saraRegressionExpansionIndex(model)

  if (!identical(index$status, "indexed"))
    return(index)

  .saraRegressionSpecResult({

    .saraRegressionBuilderCount(
      rows, "resources.rows"
    )

    .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    )

    blocks <- list()
    bounds <- list()
    cumulative <- as.double(index$intercept)
    aggregate <- 0

    # Identical requests do not increase the bound.
    seen <- character()

    for (bid in index$graph$blocks) {

      requests <- index$graph$requests[[bid]]

      for (rid in requests) {

        req <- index$requests[[rid]]

        identity <- .saraRegressionExpansionIdentity(
          index, req$term
        )

        if (!identical(identity$status, "identified"))
          return(identity)

        # Include source atoms: two requests with the
        # same highest power may have different
        # intrinsic expansions in restricted mode.
        signature <- .saraRegressionExpansionKey(
          list(
            product = identity$product,
            source = sort(vapply(
              identity$source_atoms,
              .saraRegressionExpansionKey,
              ""
            ), method = "radix")
          )
        )

        bound <- .saraRegressionBuilderRequestBound(
          identity, factor_levels, index$hierarchy
        )

        if (signature %in% seen) {
          increment <- 0
        } else {
          increment <- bound
          seen <- c(seen, signature)
        }

        bounds[[rid]] <- list(
          columns_upper = bound,
          added_upper = increment
        )

        cumulative <- .saraRegressionBuilderAdd(
          cumulative, increment
        )
      }

      p <- .saraRegressionBuilderResourcePlan(
        rows, cumulative, byte_budget,
        matrix_copies,
        include_qr,
        include_covariance
      )

      if (is.null(p$estimated_bytes))
        return(p)

      blocks[[bid]] <- p

      aggregate <- .saraRegressionBuilderAdd(
        aggregate, p$estimated_bytes
      )
    }

    # An upper bound alone cannot prove that the exact
    # deduplicated model exceeds the budget.
    # Only a single-request bound with distinct variables
    # is exact under the supported coding.
    single_request <- length(index$requests) == 1L

    exact_bound <- FALSE

    if (single_request) {

      req <- index$requests[[1L]]

      identity <- .saraRegressionExpansionIdentity(
        index, req$term
      )

      variables <- vapply(
        identity$source_atoms,
        function(atom) atom$variable,
        ""
      )

      exact_bound <- !anyDuplicated(variables)
    }

    exceeds <- aggregate > byte_budget ||
      any(vapply(blocks, function(p) {
        identical(p$status, "resource_limit")
      }, FALSE))

    if (exceeds && exact_bound)
      return(list(
        status = "resource_limit",
        code = "preexpansion_resource_limit",
        stage = "pre_expansion",
        upper_blocks = blocks,
        request_bounds = bounds,
        aggregate_upper_bytes = aggregate,
        exact_bound = TRUE,
        expansion = NULL,
        expansion_materialized = FALSE,
        matrix_allocated = FALSE,
        fit_authorized = FALSE
      ))

    # B.2 has its own structural expansion safeguards.
    expansion <- .saraRegressionExpansionBlocks(
      index$model,
      expansion_budget,
      expansion_byte_budget
    )

    if (!identical(expansion$status, "expanded"))
      return(list(
        status = expansion$status,
        code = expansion$code,
        stage = "structural_expansion",
        diagnostic = expansion,
        upper_blocks = blocks,
        aggregate_upper_bytes = aggregate,
        expansion = NULL,
        expansion_materialized = FALSE,
        matrix_allocated = FALSE,
        fit_authorized = FALSE
      ))

    exact <- .saraRegressionBuilderBlockPlan(
      expansion, factor_levels,
      rows, byte_budget,
      matrix_copies,
      include_qr,
      include_covariance
    )

    list(
      status = exact$status,
      stage = "exact_dimensions",
      upper_blocks = blocks,
      request_bounds = bounds,
      aggregate_upper_bytes = aggregate,
      upper_budget_exceeded = exceeds,
      expansion = expansion,
      exact = exact,
      expansion_materialized = TRUE,
      matrix_allocated = FALSE,
      fit_authorized = FALSE
    )
  })
}
