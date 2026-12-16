# F2-C.4.1: cumulative design matrices.
# Common stabilized sample; no rank reduction or OLS.
# Internal identifiers are not presentation labels.

.saraRegressionBuilderMatrixLayout <- function(plan) {

  .saraRegressionSpecResult({

    if (!is.list(plan) ||
        !identical(plan[["status"]], "basis_planned"))
      .saraRegressionSpecFail(
        "invalid_canonical_plan",
        "builder.matrices"
      )

    if (!.saraRegressionSpecScalar(
      plan[["intercept"]], "b"
    ))
      .saraRegressionSpecFail(
        "invalid_matrix_intercept",
        "builder.matrices"
      )

    previous <- character()
    blocks <- list()

    offset <- as.double(plan$intercept)

    for (key in names(plan$blocks)) {

      b <- plan$blocks[[key]]

      prefix <- as.character(b$prefix)
      added <- as.character(b$added)

      if (anyDuplicated(prefix) ||
          !all(prefix %in% names(plan$components)) ||
          !identical(
            prefix, c(previous, added)
          ))
        .saraRegressionSpecFail(
          "invalid_cumulative_prefix",
          "builder.matrices.block",
          key
        )

      widths <- vapply(
        prefix,
        function(k) {

          .saraRegressionBuilderCount(
            plan$components[[k]]$width,
            "builder.component.width"
          )
        },
        0
      )

      columns <- .saraRegressionBuilderAdd(
        offset,
        .saraRegressionBuilderSum(widths)
      )

      if (columns != b$columns)
        .saraRegressionSpecFail(
          "inconsistent_cumulative_width",
          "builder.matrices.block",
          key
        )

      if (columns > .Machine$integer.max)
        .saraRegressionSpecFail(
          "matrix_dimension_limit",
          "builder.matrices.block",
          key,
          status = "resource_limit"
        )

      blocks[[key]] <- list(
        block = key,
        prefix = prefix,
        added = added,
        columns = columns,
        empty = b$empty,
        unchanged = b$unchanged
      )

      previous <- prefix
    }

    list(
      status = "matrix_layout_planned",
      intercept = plan$intercept,
      blocks = blocks,
      component_order = previous,
      matrix_allocated = FALSE,
      fit_authorized = FALSE
    )
  })
}

.saraRegressionBuilderMatrixResources <- function(
    stabilized, layout, byte_budget) {

  .saraRegressionSpecResult({

    n <- length(
      stabilized$sample$original_id
    )

    retained <- as.double(
      utils::object.size(stabilized)
    )

    costs <- list()

    for (key in names(layout$blocks)) {

      b <- layout$blocks[[key]]

      r <- .saraRegressionBuilderResourcePlan(
        rows = n,
        columns = b$columns,
        byte_budget = byte_budget,
        matrix_copies = 2L,
        include_qr = FALSE,
        include_covariance = FALSE
      )

      if (!identical(r[["status"]], "planned"))
        return(r)

      metadata <- .saraRegressionBuilderSum(c(
        .saraRegressionBuilderMultiply(
          b$columns, 256
        ),
        .saraRegressionBuilderMultiply(
          n, 32
        ),
        1024
      ))

      r$metadata_bytes <- metadata

      r$total_bytes <- .saraRegressionBuilderAdd(
        r$estimated_bytes,
        metadata
      )

      costs[[key]] <- r
    }

    matrix_bytes <- .saraRegressionBuilderSum(
      vapply(
        costs,
        function(r) r$matrix_bytes,
        0
      )
    )

    additional_bytes <- .saraRegressionBuilderSum(
      vapply(
        costs,
        function(r) r$total_bytes,
        0
      )
    )

    total <- .saraRegressionBuilderAdd(
      retained, additional_bytes
    )

    list(
      status = if (total <= byte_budget)
        "matrix_resources_planned"
      else
        "resource_limit",
      code = if (total > byte_budget)
        "cumulative_matrix_budget_exceeded"
      else NULL,
      rows = n,
      retained_bytes = retained,
      matrix_bytes = matrix_bytes,
      additional_bytes = additional_bytes,
      estimated_bytes = total,
      byte_budget = byte_budget,
      blocks = costs,
      estimation = "conservative_sum",
      matrix_allocated = FALSE,
      fit_authorized = FALSE
    )
  })
}

.saraRegressionBuilderCumulativeMatrices <- function(
    stabilized,
    byte_budget) {

  .saraRegressionSpecResult({

    if (!is.list(stabilized) ||
        !isTRUE(stabilized[["status"]] %in%
          c("sample_stable", "empty_sample")))
      .saraRegressionSpecFail(
        "sample_not_ready_for_matrices",
        "builder.matrices"
      )

    byte_budget <- .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    )

    if (byte_budget < 1)
      .saraRegressionSpecFail(
        "invalid_resource_budget",
        "resources.byte_budget"
      )

    if (identical(
      stabilized$status, "empty_sample"
    ))
      return(list(
        status = "empty_sample",
        original_id =
          stabilized$sample$original_id,
        matrices = NULL,
        matrix_allocated = FALSE,
        fit_authorized = FALSE
      ))

    plan <- stabilized$preparation$plan

    layout <- .saraRegressionBuilderMatrixLayout(
      plan
    )

    if (!identical(
      layout[["status"]],
      "matrix_layout_planned"
    ))
      return(layout)

    resources <-
      .saraRegressionBuilderMatrixResources(
        stabilized,
        layout,
        byte_budget
      )

    if (!identical(
      resources[["status"]],
      "matrix_resources_planned"
    ))
      return(list(
        status = resources[["status"]],
        code = "cumulative_matrix_resource_blocked",
        resources = resources,
        matrix_allocated = FALSE,
        fit_authorized = FALSE
      ))

    checked <-
      .saraRegressionBuilderValidateStableEvaluation(
        stabilized
      )

    if (!identical(
      checked[["status"]],
      "stable_evaluation_validated"
    ))
      return(checked)

    ids <- stabilized$sample$original_id

    y <- stabilized$sample$response

    n <- length(ids)

    if (!is.numeric(y) ||
        length(y) != n ||
        any(!is.finite(y)))
      .saraRegressionSpecFail(
        "invalid_matrix_response",
        "builder.matrices.response"
      )

    evaluated <- stabilized$evaluation$components

    models <- list()

    for (key in names(layout$blocks)) {

      b <- layout$blocks[[key]]

      # Allocate exact dimensions only after
      # the aggregate resource gate.
      X <- matrix(
        0,
        nrow = n,
        ncol = as.integer(b$columns)
      )

      position <- 0L

      if (layout$intercept) {

        X[, 1L] <- 1
        position <- 1L
      }

      for (component_key in b$prefix) {

        component <- evaluated[[component_key]]

        width <- ncol(component$matrix)

        if (width > 0L) {

          columns <- position + seq_len(width)

          X[, columns] <- component$matrix

          position <- position + width
        }
      }

      if (position != ncol(X))
        .saraRegressionSpecFail(
          "inconsistent_matrix_assembly",
          "builder.matrices.block",
          key
        )

      column_ids <- if (ncol(X)) {

        paste0(
          "c", seq_len(ncol(X))
        )

      } else {

        character()
      }

      if (layout$intercept)
        column_ids[1L] <- "intercept"

      colnames(X) <- column_ids

      if (any(!is.finite(X)))
        .saraRegressionSpecFail(
          "nonfinite_cumulative_matrix",
          "builder.matrices.block",
          key
        )

      models[[key]] <- list(
        block = key,
        X = X,
        y = y,
        original_id = ids,
        column_ids = column_ids,
        component_keys = b$prefix,
        added_components = b$added,
        intercept = layout$intercept,
        empty = b$empty,
        unchanged = b$unchanged,
        rows = n,
        columns = ncol(X),
        fit_authorized = FALSE
      )
    }

    list(
      status = "matrices_constructed",
      original_id = ids,
      response = y,
      matrices = models,
      layout = layout,
      resources = resources,
      matrix_allocated = TRUE,
      execution_context_authorized = FALSE,
      fit_authorized = FALSE
    )
  })
}
