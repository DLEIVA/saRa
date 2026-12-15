# F2-C.2-D: unpenalized spline bases.
# Requested and effective parameters remain separate.
# No statistical fitting or persistent mutation.

.saraRegressionBuilderSplineKnots <- function(
    knots, boundary) {

  if (!.saraRegressionBuilderNumericVector(boundary) ||
      length(boundary) != 2L ||
      any(!is.finite(boundary)) ||
      boundary[1L] >= boundary[2L])
    .saraRegressionSpecFail(
      "invalid_spline_boundary",
      "basis.boundary"
    )

  if (!.saraRegressionBuilderNumericVector(knots) ||
      any(!is.finite(knots)) ||
      is.unsorted(knots, strictly = TRUE) ||
      any(knots <= boundary[1L]) ||
      any(knots >= boundary[2L]))
    .saraRegressionSpecFail(
      "invalid_spline_knots",
      "basis.knots"
    )

  invisible(TRUE)
}

.saraRegressionBuilderSplineRequest <- function(
    family, parameters) {

  if (!.saraRegressionSpecScalar(family, "s") ||
      !family %in% c("b_spline", "natural_spline"))
    .saraRegressionSpecFail(
      "invalid_spline_family", "basis.family"
    )

  allowed <- c(
    "mode", "df", "knot",
    "lower", "upper",
    "basis_intercept"
  )

  if (family == "b_spline")
    allowed <- c(allowed, "degree")

  if (!is.list(parameters) ||
      is.null(names(parameters)) ||
      anyNA(names(parameters)) ||
      anyDuplicated(names(parameters)) ||
      !all(names(parameters) %in% allowed))
    .saraRegressionSpecFail(
      "invalid_spline_parameters",
      "basis.parameters"
    )

  mode <- parameters[["mode"]]

  if (!.saraRegressionSpecScalar(mode, "s") ||
      !mode %in% c("automatic", "manual"))
    .saraRegressionSpecFail(
      "invalid_spline_mode", "basis.mode"
    )

  intercept <- parameters[["basis_intercept"]]

  if (is.null(intercept))
    intercept <- FALSE

  if (!.saraRegressionSpecScalar(intercept, "b"))
    .saraRegressionSpecFail(
      "invalid_basis_intercept",
      "basis.intercept"
    )

  degree <- parameters[["degree"]]

  if (is.null(degree))
    degree <- 3L

  degree <- .saraRegressionBuilderCount(
    degree, "basis.degree"
  )

  if (degree < 1 ||
      degree > .Machine$integer.max - 1)
    .saraRegressionSpecFail(
      "invalid_spline_degree", "basis.degree"
    )

  degree <- as.integer(degree)

  df <- parameters[["df"]]
  knots <- parameters[["knot"]]

  lower <- parameters[["lower"]]
  upper <- parameters[["upper"]]

  if (xor(is.null(lower), is.null(upper)))
    .saraRegressionSpecFail(
      "invalid_spline_boundary",
      "basis.boundary"
    )

  boundary <- NULL

  if (!is.null(lower)) {

    if (length(lower) != 1L ||
        length(upper) != 1L ||
        !.saraRegressionBuilderNumericVector(lower) ||
        !.saraRegressionBuilderNumericVector(upper))
      .saraRegressionSpecFail(
        "invalid_spline_boundary",
        "basis.boundary"
      )

    boundary <- c(lower, upper)
  }

  minimum <- if (family == "b_spline")
    degree else 1L

  minimum <- .saraRegressionBuilderAdd(
    minimum, as.double(intercept)
  )

  if (mode == "automatic") {

    if (is.null(df) ||
        !is.null(knots) ||
        !is.null(boundary))
      .saraRegressionSpecFail(
        "conflicting_spline_parameters",
        "basis.parameters"
      )

    df <- .saraRegressionBuilderCount(
      df, "basis.df"
    )

    if (df < minimum)
      .saraRegressionSpecFail(
        "insufficient_spline_df", "basis.df"
      )

    width <- df

  } else {

    if (!is.null(df))
      .saraRegressionSpecFail(
        "conflicting_spline_parameters",
        "basis.parameters"
      )

    if (is.null(knots))
      knots <- numeric()

    if (!.saraRegressionBuilderNumericVector(knots) ||
        any(!is.finite(knots)) ||
        is.unsorted(knots, strictly = TRUE))
      .saraRegressionSpecFail(
        "invalid_spline_knots", "basis.knots"
      )

    if (!is.null(boundary))
      .saraRegressionBuilderSplineKnots(
        knots, boundary
      )

    width <- .saraRegressionBuilderAdd(
      length(knots), minimum
    )
  }

  list(
    family = family,
    mode = mode,
    degree = degree,
    df = df,
    knots = knots,
    boundary = boundary,
    intercept = intercept,
    width = width
  )
}

.saraRegressionBuilderSplineResources <- function(
    n, width, degree, byte_budget) {

  .saraRegressionSpecResult({

    work_width <- .saraRegressionBuilderAdd(
      width,
      .saraRegressionBuilderAdd(degree, 2)
    )

    resources <- .saraRegressionBuilderResourcePlan(
      rows = n,
      columns = work_width,
      byte_budget = byte_budget,
      matrix_copies = 8L,
      include_qr = TRUE,
      include_covariance = FALSE
    )

    if (!identical(resources$status, "planned"))
      return(resources)

    extra <- .saraRegressionBuilderAdd(
      .saraRegressionBuilderProduct(c(n, 8, 8)),
      .saraRegressionBuilderProduct(
        c(work_width, 8, 8)
      )
    )

    total <- .saraRegressionBuilderAdd(
      resources$estimated_bytes,
      extra
    )

    resources$temporary_bytes <- extra
    resources$total_basis_bytes <- total

    if (total > byte_budget) {
      resources$status <- "resource_limit"

      resources$blockers <- union(
        resources$blockers,
        "basis_resource_budget_exceeded"
      )
    }

    resources
  })
}

.saraRegressionBuilderSplineCall <- function(
    family, x, degree, df, knots,
    boundary, intercept) {

  args <- list(
    x = x,
    intercept = intercept,
    Boundary.knots = boundary
  )

  if (!is.null(df))
    args$df <- df
  else
    args$knots <- knots

  if (family == "b_spline") {
    args$degree <- degree
    do.call(splines::bs, args)
  } else {
    do.call(splines::ns, args)
  }
}

.saraRegressionBuilderSplineBasis <- function(
    family, degree, knots, boundary,
    intercept, width, analytic_range) {

  .saraRegressionBuilderSplineKnots(
    knots, boundary
  )

  if (!.saraRegressionBuilderNumericVector(
        analytic_range
      ) ||
      length(analytic_range) != 2L ||
      any(!is.finite(analytic_range)) ||
      analytic_range[1L] > analytic_range[2L])
    .saraRegressionSpecFail(
      "invalid_analytic_range",
      "basis.range"
    )

  checked <- .saraRegressionBuilderSplineRequest(
    family,
    c(
      list(
        mode = "manual",
        knot = knots,
        lower = boundary[1L],
        upper = boundary[2L],
        basis_intercept = intercept
      ),
      if (family == "b_spline")
        list(degree = degree)
    )
  )

  if (checked$width != width ||
      checked$degree != degree)
    .saraRegressionSpecFail(
      "inconsistent_spline_basis",
      "basis.width"
    )

  list(
    family = family,
    degree = checked$degree,
    knots = as.double(knots),
    boundary = as.double(boundary),
    intercept = intercept,
    width = as.integer(width),
    analytic_range = as.double(analytic_range)
  )
}

.saraRegressionBuilderSplineEvaluate <- function(
    basis, x, byte_budget) {

  .saraRegressionSpecResult({

    fields <- c(
      "family", "degree", "knots",
      "boundary", "intercept", "width",
      "analytic_range"
    )

    if (!is.list(basis) ||
        !identical(names(basis), fields))
      .saraRegressionSpecFail(
        "invalid_spline_basis", "basis"
      )

    checked <- do.call(
      .saraRegressionBuilderSplineBasis,
      basis
    )

    if (!identical(checked, basis))
      .saraRegressionSpecFail(
        "inconsistent_spline_basis", "basis"
      )

    if (!.saraRegressionBuilderNumericVector(x))
      .saraRegressionSpecFail(
        "invalid_basis_input", "basis.x"
      )

    n <- length(x)
    p <- basis$width

    resources <- .saraRegressionBuilderSplineResources(
      n, p, basis$degree, byte_budget
    )

    if (!identical(resources$status, "planned"))
      return(list(
        status = resources$status,
        code = "basis_resource_limit",
        resources = resources,
        matrix = NULL,
        fit_authorized = FALSE
      ))

    input_valid <- is.finite(x)

    values <- matrix(
      NA_real_,
      nrow = n, ncol = p
    )

    colnames(values) <- paste0(
      "spline_", seq_len(p)
    )

    diagnostics <- character()

    if (any(input_valid)) {

      evaluated <- tryCatch(
        withCallingHandlers(
          .saraRegressionBuilderSplineCall(
            basis$family,
            as.double(x[input_valid]),
            basis$degree,
            df = NULL,
            knots = basis$knots,
            boundary = basis$boundary,
            intercept = basis$intercept
          ),
          warning = function(w) {
            diagnostics <<- c(
              diagnostics,
              conditionMessage(w)
            )
            invokeRestart("muffleWarning")
          }
        ),
        error = function(e) e
      )

      if (inherits(evaluated, "error"))
        return(list(
          status = "basis_error",
          code = "spline_evaluation_failed",
          detail = conditionMessage(evaluated),
          matrix = NULL,
          fit_authorized = FALSE
        ))

      if (ncol(evaluated) != p ||
          nrow(evaluated) != sum(input_valid))
        .saraRegressionSpecFail(
          "invalid_spline_dimensions",
          "basis.matrix"
        )

      values[input_valid, ] <- evaluated
    }

    finite <- is.finite(values)

    transform_valid <-
      input_valid &
      rowSums(!finite) == 0

    reasons <- rep.int("valid", n)

    reasons[!input_valid] <- "invalid_input"

    reasons[input_valid & !transform_valid] <-
      "invalid_transform"

    values[!finite] <- NA_real_

    outside_range <- input_valid & (
      x < basis$analytic_range[1L] |
      x > basis$analytic_range[2L]
    )

    outside_boundary <- input_valid & (
      x < basis$boundary[1L] |
      x > basis$boundary[2L]
    )

    list(
      status = "evaluated",
      basis = basis,
      matrix = values,
      row_valid = transform_valid,
      input_valid = input_valid,
      transform_valid = transform_valid,
      reasons = reasons,
      outside_analytic_range = outside_range,
      outside_boundary = outside_boundary,
      warnings = as.character(c(
        if (any(outside_range))
          "outside_analytic_range",
        if (any(outside_boundary))
          "outside_spline_boundary"
      )),
      diagnostics = unique(diagnostics),
      resources = resources,
      fit_authorized = FALSE
    )
  })
}

.saraRegressionBuilderSplineFit <- function(
    x, family, parameters, byte_budget) {

  .saraRegressionSpecResult({

    request <- .saraRegressionBuilderSplineRequest(
      family, parameters
    )

    if (!.saraRegressionBuilderNumericVector(x))
      .saraRegressionSpecFail(
        "invalid_basis_input", "basis.x"
      )

    if (!length(x))
      .saraRegressionSpecFail(
        "empty_basis_sample", "basis.x"
      )

    if (any(!is.finite(x)))
      .saraRegressionSpecFail(
        "invalid_basis_sample", "basis.x"
      )

    analytic_range <- range(x)

    boundary <- request$boundary

    if (is.null(boundary))
      boundary <- analytic_range

    knots <- request$knots

    if (is.null(knots))
      knots <- numeric()

    .saraRegressionBuilderSplineKnots(
      knots, boundary
    )

    resources <- .saraRegressionBuilderSplineResources(
      length(x),
      request$width,
      request$degree,
      byte_budget
    )

    if (!identical(resources$status, "planned"))
      return(list(
        status = resources$status,
        code = "basis_resource_limit",
        resources = resources,
        matrix = NULL,
        fit_authorized = FALSE
      ))

    # Resolve automatic knots explicitly. This avoids
    # silent corrections of repeated/boundary knots.

    if (request$mode == "automatic") {

      minimum <- if (family == "b_spline")
        request$degree else 1L

      knot_count <- request$width -
        minimum - as.double(request$intercept)

      knots <- if (knot_count > 0) {

        probs <- seq_len(knot_count) /
          (knot_count + 1)

        as.double(stats::quantile(
          x, probs = probs,
          names = FALSE, type = 7
        ))

      } else numeric()

      .saraRegressionBuilderSplineKnots(
        knots, boundary
      )
    }

    basis <- .saraRegressionBuilderSplineBasis(
      family,
      request$degree,
      knots,
      boundary,
      request$intercept,
      request$width,
      analytic_range
    )

    result <- .saraRegressionBuilderSplineEvaluate(
      basis, x, byte_budget
    )

    if (!identical(result$status, "evaluated"))
      return(result)

    result$status <- "basis_fitted"
    result$sample_size <- length(x)
    result$request <- request
    result$analytic_range <- analytic_range

    result
  })
}
