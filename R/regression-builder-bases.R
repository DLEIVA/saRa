# F2-C.2: numerical basis construction.
# Pure R, no fitting, persistent mutation or Output.
# Fitted basis parameters are separated from evaluation.

.saraRegressionBuilderNumericVector <- function(x) {
  .saraRegressionVector(
    x, c("integer", "double")
  )
}

.saraRegressionBuilderPowerParameters <- function(
    degree, centered, center) {

  degree <- .saraRegressionBuilderCount(
    degree, "basis.degree"
  )

  if (degree < 1 ||
      degree > .Machine$integer.max)
    .saraRegressionSpecFail(
      "invalid_power_degree",
      "basis.degree"
    )

  if (!.saraRegressionSpecScalar(centered, "b"))
    .saraRegressionSpecFail(
      "invalid_centering",
      "basis.centered"
    )

  if (!.saraRegressionBuilderNumericVector(center) ||
      length(center) != 1L ||
      !is.finite(center))
    .saraRegressionSpecFail(
      "invalid_power_center",
      "basis.center"
    )

  if (!centered && center != 0)
    .saraRegressionSpecFail(
      "inconsistent_power_center",
      "basis.center"
    )

  list(
    family = "ordinary",
    degree = as.integer(degree),
    centered = centered,
    center = as.double(center)
  )
}

.saraRegressionBuilderPowerEvaluate <- function(
    basis, x, byte_budget) {

  .saraRegressionSpecResult({

    if (!is.list(basis) ||
        !identical(
          names(basis),
          c("family", "degree", "centered", "center")
        ) ||
        !identical(basis$family, "ordinary"))
      .saraRegressionSpecFail(
        "invalid_power_basis",
        "basis"
      )

    basis <- .saraRegressionBuilderPowerParameters(
      basis$degree,
      basis$centered,
      basis$center
    )

    if (!.saraRegressionBuilderNumericVector(x))
      .saraRegressionSpecFail(
        "invalid_basis_input",
        "basis.x"
      )

    n <- length(x)
    p <- basis$degree

    # Check the output and provisional working-memory
    # allowance before allocating the numerical basis.
    resources <- .saraRegressionBuilderResourcePlan(
      rows = n,
      columns = p,
      byte_budget = byte_budget,
      matrix_copies = 3L,
      include_qr = FALSE,
      include_covariance = FALSE
    )

    if (!identical(resources$status, "planned"))
      return(list(
        status = resources$status,
        code = "basis_resource_limit",
        resources = resources,
        matrix = NULL,
        fit_authorized = FALSE
      ))

    # Account for temporary vectors separately.
    temporary_bytes <- .saraRegressionBuilderProduct(
      c(n, 8, 6)
    )

    estimated_bytes <- .saraRegressionBuilderAdd(
      resources$estimated_bytes,
      temporary_bytes
    )

    resources$temporary_bytes <- temporary_bytes
    resources$total_basis_bytes <- estimated_bytes

    if (estimated_bytes > byte_budget)
      return(list(
        status = "resource_limit",
        code = "basis_resource_budget_exceeded",
        resources = resources,
        matrix = NULL,
        fit_authorized = FALSE
      ))

    input_valid <- is.finite(x)

    v <- as.double(x) - basis$center

    center_valid <- is.finite(v)

    values <- matrix(
      NA_real_,
      nrow = n,
      ncol = p
    )

    colnames(values) <- paste0(
      "power_", seq_len(p)
    )

    for (j in seq_len(p))
      values[, j] <- v^j

    valid_cells <- is.finite(values)

    transform_valid <-
      center_valid &
      rowSums(!valid_cells) == 0

    row_valid <- input_valid & transform_valid

    # Input failures and transformation failures
    # are kept distinct.
    reasons <- rep.int("valid", n)

    reasons[!input_valid] <- "invalid_input"

    reasons[input_valid & !transform_valid] <-
      "invalid_transform"

    # Preserve the position of every observation.
    values[!valid_cells] <- NA_real_

    list(
      status = "evaluated",
      basis = basis,
      matrix = values,
      row_valid = row_valid,
      input_valid = input_valid,
      transform_valid = transform_valid,
      reasons = reasons,
      resources = resources,
      fit_authorized = FALSE
    )
  })
}

.saraRegressionBuilderPowerFit <- function(
    x, degree,
    centered = FALSE,
    byte_budget) {

  .saraRegressionSpecResult({

    if (!.saraRegressionBuilderNumericVector(x))
      .saraRegressionSpecFail(
        "invalid_basis_input",
        "basis.x"
      )

    if (!length(x))
      .saraRegressionSpecFail(
        "empty_basis_sample",
        "basis.x"
      )

    if (any(!is.finite(x)))
      .saraRegressionSpecFail(
        "invalid_basis_sample",
        "basis.x"
      )

    # Validate the request before calculating the center.
    basis <- .saraRegressionBuilderPowerParameters(
      degree, centered, 0
    )

    center <- if (centered)
      mean(x)
    else 0

    if (!is.finite(center))
      .saraRegressionSpecFail(
        "nonfinite_basis_center",
        "basis.center"
      )

    basis <- .saraRegressionBuilderPowerParameters(
      degree, centered, center
    )

    result <- .saraRegressionBuilderPowerEvaluate(
      basis, x, byte_budget
    )

    if (!identical(result$status, "evaluated"))
      return(result)

    result$status <- "basis_fitted"

    result$sample_size <- length(x)

    result$analytic_range <- range(x)

    result
  })
}

# Orthogonal polynomial bases.
# Retain the fitted recurrence for subsequent evaluation.

.saraRegressionBuilderOrthogonalDegree <- function(degree) {

  degree <- .saraRegressionBuilderCount(
    degree, "basis.degree"
  )

  if (degree < 1 ||
      degree > .Machine$integer.max - 2)
    .saraRegressionSpecFail(
      "invalid_orthogonal_degree",
      "basis.degree"
    )

  as.integer(degree)
}

.saraRegressionBuilderOrthogonalParameters <- function(
    degree, coefficients) {

  degree <- .saraRegressionBuilderOrthogonalDegree(
    degree
  )

  if (!is.list(coefficients) ||
      !identical(
        names(coefficients),
        c("alpha", "norm2")
      ) ||
      !.saraRegressionBuilderNumericVector(
        coefficients$alpha
      ) ||
      !.saraRegressionBuilderNumericVector(
        coefficients$norm2
      ) ||
      length(coefficients$alpha) != degree ||
      length(coefficients$norm2) != degree + 2 ||
      any(!is.finite(coefficients$alpha)) ||
      any(!is.finite(coefficients$norm2)) ||
      any(coefficients$norm2 <= 0))
    .saraRegressionSpecFail(
      "invalid_orthogonal_recurrence",
      "basis.coefficients"
    )

  list(
    family = "orthogonal",
    degree = degree,
    coefficients = list(
      alpha = as.double(coefficients$alpha),
      norm2 = as.double(coefficients$norm2)
    )
  )
}

.saraRegressionBuilderOrthogonalResources <- function(
    n, degree, byte_budget,
    fitting = FALSE) {

  .saraRegressionSpecResult({

    p <- .saraRegressionBuilderAdd(degree, 2)

    resources <- .saraRegressionBuilderResourcePlan(
      rows = n,
      columns = p,
      byte_budget = byte_budget,
      matrix_copies = if (fitting) 8L else 4L,
      include_qr = fitting,
      include_covariance = FALSE
    )

    if (!identical(resources$status, "planned"))
      return(resources)

    vector_bytes <- .saraRegressionBuilderProduct(
      c(n, 8, 8)
    )

    parameter_bytes <- .saraRegressionBuilderProduct(
      c(p, 8, 4)
    )

    extra <- .saraRegressionBuilderAdd(
      vector_bytes,
      parameter_bytes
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

.saraRegressionBuilderOrthogonalEvaluate <- function(
    basis, x, byte_budget) {

  .saraRegressionSpecResult({

    if (!is.list(basis) ||
        !identical(
          names(basis),
          c("family", "degree", "coefficients")
        ) ||
        !identical(basis$family, "orthogonal"))
      .saraRegressionSpecFail(
        "invalid_orthogonal_basis", "basis"
      )

    basis <- .saraRegressionBuilderOrthogonalParameters(
      basis$degree,
      basis$coefficients
    )

    if (!.saraRegressionBuilderNumericVector(x))
      .saraRegressionSpecFail(
        "invalid_basis_input", "basis.x"
      )

    n <- length(x)
    p <- basis$degree

    resources <- .saraRegressionBuilderOrthogonalResources(
      n, p, byte_budget,
      fitting = FALSE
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
      nrow = n,
      ncol = p
    )

    colnames(values) <- paste0(
      "orthogonal_", seq_len(p)
    )

    diagnostics <- character()

    if (any(input_valid)) {

      evaluated <- tryCatch(
        withCallingHandlers(
          stats::poly(
            as.double(x[input_valid]),
            degree = p,
            coefs = basis$coefficients,
            simple = TRUE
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
          code = "orthogonal_evaluation_failed",
          detail = conditionMessage(evaluated),
          matrix = NULL,
          fit_authorized = FALSE
        ))

      if (!identical(
          dim(evaluated),
          c(as.integer(sum(input_valid)), p)
        ))
        .saraRegressionSpecFail(
          "invalid_orthogonal_dimensions",
          "basis.matrix"
        )

      values[input_valid, ] <- evaluated
    }

    valid_cells <- is.finite(values)

    transform_valid <-
      input_valid &
      rowSums(!valid_cells) == 0

    row_valid <- input_valid & transform_valid

    reasons <- rep.int("valid", n)

    reasons[!input_valid] <- "invalid_input"

    reasons[input_valid & !transform_valid] <-
      "invalid_transform"

    values[!valid_cells] <- NA_real_

    list(
      status = "evaluated",
      basis = basis,
      matrix = values,
      row_valid = row_valid,
      input_valid = input_valid,
      transform_valid = transform_valid,
      reasons = reasons,
      diagnostics = unique(diagnostics),
      resources = resources,
      fit_authorized = FALSE
    )
  })
}

.saraRegressionBuilderOrthogonalFit <- function(
    x, degree, byte_budget) {

  .saraRegressionSpecResult({

    degree <- .saraRegressionBuilderOrthogonalDegree(
      degree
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

    if (degree >= length(unique(x)))
      .saraRegressionSpecFail(
        "insufficient_distinct_values",
        "basis.degree"
      )

    resources <- .saraRegressionBuilderOrthogonalResources(
      length(x), degree,
      byte_budget,
      fitting = TRUE
    )

    if (!identical(resources$status, "planned"))
      return(list(
        status = resources$status,
        code = "basis_resource_limit",
        resources = resources,
        matrix = NULL,
        fit_authorized = FALSE
      ))

    diagnostics <- character()

    fitted <- tryCatch(
      withCallingHandlers(
        stats::poly(
          as.double(x),
          degree = degree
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

    if (inherits(fitted, "error"))
      return(list(
        status = "basis_error",
        code = "orthogonal_construction_failed",
        detail = conditionMessage(fitted),
        matrix = NULL,
        fit_authorized = FALSE
      ))

    if (any(!is.finite(fitted)))
      return(list(
        status = "basis_error",
        code = "nonfinite_orthogonal_basis",
        matrix = NULL,
        fit_authorized = FALSE
      ))

    basis <- .saraRegressionBuilderOrthogonalParameters(
      degree,
      attr(fitted, "coefs", exact = TRUE)
    )

    values <- matrix(
      as.double(fitted),
      nrow = length(x),
      ncol = degree
    )

    colnames(values) <- paste0(
      "orthogonal_", seq_len(degree)
    )

    list(
      status = "basis_fitted",
      basis = basis,
      matrix = values,
      row_valid = rep.int(TRUE, length(x)),
      input_valid = rep.int(TRUE, length(x)),
      transform_valid = rep.int(TRUE, length(x)),
      reasons = rep.int("valid", length(x)),
      diagnostics = unique(diagnostics),
      resources = resources,
      sample_size = length(x),
      analytic_range = range(x),
      fit_authorized = FALSE
    )
  })
}

# Dummy coding with explicitly declared levels.
# Reference and column identities are never changed
# as a consequence of the observed sample.

.saraRegressionBuilderFactorParameters <- function(
    levels, reference) {

  if (!.saraRegressionVector(levels, "character") ||
      !length(levels) ||
      anyNA(levels) ||
      anyDuplicated(levels) ||
      any(Encoding(levels) == "bytes"))
    .saraRegressionSpecFail(
      "invalid_declared_levels",
      "basis.levels"
    )

  if (!.saraRegressionSpecScalar(reference, "s") ||
      !reference %in% levels)
    .saraRegressionSpecFail(
      "invalid_factor_reference",
      "basis.reference"
    )

  levels <- unname(enc2utf8(levels))
  reference <- unname(enc2utf8(reference))

  list(
    family = "dummy",
    levels = levels,
    reference = reference,
    columns = levels[levels != reference]
  )
}

.saraRegressionBuilderFactorInput <- function(x) {

  if (.saraRegressionFactor(x))
    return(unname(as.character(x)))

  if (.saraRegressionVector(x, "character"))
    return(unname(x))

  .saraRegressionSpecFail(
    "invalid_factor_input",
    "basis.x"
  )
}

.saraRegressionBuilderFactorEvaluate <- function(
    basis, x, byte_budget) {

  .saraRegressionSpecResult({

    if (!is.list(basis) ||
        !identical(
          names(basis),
          c(
            "family", "levels",
            "reference", "columns"
          )
        ) ||
        !identical(basis$family, "dummy"))
      .saraRegressionSpecFail(
        "invalid_factor_basis", "basis"
      )

    checked <- .saraRegressionBuilderFactorParameters(
      basis$levels,
      basis$reference
    )

    if (!identical(checked, basis))
      .saraRegressionSpecFail(
        "inconsistent_factor_basis", "basis"
      )

    x <- .saraRegressionBuilderFactorInput(x)

    n <- length(x)
    p <- length(basis$columns)

    resources <- .saraRegressionBuilderResourcePlan(
      rows = n,
      columns = p,
      byte_budget = byte_budget,
      matrix_copies = 3L,
      include_qr = FALSE,
      include_covariance = FALSE
    )

    if (!identical(resources$status, "planned"))
      return(list(
        status = resources$status,
        code = "basis_resource_limit",
        resources = resources,
        matrix = NULL,
        fit_authorized = FALSE
      ))

    temporary_bytes <- .saraRegressionBuilderAdd(
      .saraRegressionBuilderProduct(c(n, 8, 8)),
      .saraRegressionBuilderProduct(
        c(length(basis$levels), 8, 4)
      )
    )

    total <- .saraRegressionBuilderAdd(
      resources$estimated_bytes,
      temporary_bytes
    )

    resources$temporary_bytes <- temporary_bytes
    resources$total_basis_bytes <- total

    if (total > byte_budget)
      return(list(
        status = "resource_limit",
        code = "basis_resource_budget_exceeded",
        resources = resources,
        matrix = NULL,
        fit_authorized = FALSE
      ))

    missing <- is.na(x)
    known <- !missing & x %in% basis$levels

    values <- matrix(
      NA_real_,
      nrow = n,
      ncol = p
    )

    if (p > 0L) {

      colnames(values) <- paste0(
        "dummy_", seq_len(p)
      )

      for (j in seq_len(p)) {
        values[known, j] <- as.double(
          x[known] == basis$columns[[j]]
        )
      }
    }

    reasons <- rep.int("valid", n)

    reasons[missing] <- "invalid_input"

    reasons[!missing & !known] <-
      "unknown_factor_level"

    list(
      status = "evaluated",
      basis = basis,
      matrix = values,
      row_valid = known,
      input_valid = known,
      transform_valid = known,
      reasons = reasons,
      resources = resources,
      fit_authorized = FALSE
    )
  })
}

.saraRegressionBuilderFactorFit <- function(
    x, levels, reference, byte_budget) {

  .saraRegressionSpecResult({

    basis <- .saraRegressionBuilderFactorParameters(
      levels, reference
    )

    x <- .saraRegressionBuilderFactorInput(x)

    if (!length(x))
      .saraRegressionSpecFail(
        "empty_basis_sample", "basis.x"
      )

    if (anyNA(x))
      .saraRegressionSpecFail(
        "invalid_basis_sample", "basis.x"
      )

    if (any(!x %in% basis$levels))
      .saraRegressionSpecFail(
        "unknown_factor_level", "basis.x"
      )

    result <- .saraRegressionBuilderFactorEvaluate(
      basis, x, byte_budget
    )

    if (!identical(result$status, "evaluated"))
      return(result)

    observed <- basis$levels[
      basis$levels %in% x
    ]

    absent <- setdiff(
      basis$levels, observed
    )

    warnings <- c(
      if (!basis$reference %in% observed)
        "reference_not_observed",

      if (length(observed) == 1L)
        "single_observed_level",

      if (length(absent))
        "declared_levels_not_observed"
    )

    result$status <- "basis_fitted"
    result$sample_size <- length(x)
    result$observed_levels <- observed
    result$absent_levels <- absent
    result$warnings <- as.character(warnings)

    result
  })
}
