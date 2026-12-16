# F2-C.4.2: structural column provenance and transfer.
# No OLS fitting or host execution authorization.

.saraRegressionBuilderColumnCatalog <- function(
    stabilized, layout) {

  .saraRegressionSpecResult({

    plan <- stabilized$preparation$plan
    evaluated <- stabilized$evaluation$components

    catalog <- list()

    position <- 0L

    if (layout$intercept) {

      position <- 1L

      catalog[[position]] <- list(
        column_id = "intercept",
        position = position,
        kind = "intercept",
        component_key = NULL,
        component_column = NULL,
        first_block = names(layout$blocks)[1L],
        operands = list(),
        structural_provenance = NULL
      )
    }

    for (key in layout$component_order) {

      component <- plan$components[[key]]
      numerical <- evaluated[[key]]

      width <- ncol(numerical$matrix)
      k <- length(component$operands)

      provenance <- numerical$provenance

      if (!is.matrix(provenance) ||
          nrow(provenance) != width ||
          ncol(provenance) != k ||
          anyNA(provenance) ||
          any(!is.finite(provenance)) ||
          any(provenance != floor(provenance)))
        .saraRegressionSpecFail(
          "invalid_column_product_provenance",
          "builder.transfer",
          key
        )

      for (j in seq_len(k)) {

        if (any(provenance[, j] < 1L) ||
            any(
              provenance[, j] >
                length(
                  component$operands[[j]]$columns
                )
            ))
          .saraRegressionSpecFail(
            "invalid_column_operand_index",
            "builder.transfer",
            key
          )
      }

      # Verify exact mixed-radix product order.
      # The last operand varies fastest.

      widths <- vapply(
        component$operands,
        function(op) length(op$columns),
        0L
      )

      if (width > 0L) {

        stride <- 1

        for (j in rev(seq_len(k))) {

          expected <-
            ((seq_len(width) - 1) %/% stride) %%
              widths[[j]] + 1

          if (any(provenance[, j] != expected))
            .saraRegressionSpecFail(
              "inconsistent_column_product_order",
              "builder.transfer",
              key
            )

          stride <-
            .saraRegressionBuilderMultiply(
              stride, widths[[j]]
            )
        }
      }

      first_block <- names(layout$blocks)[
        vapply(
          layout$blocks,
          function(b) key %in% b$prefix,
          FALSE
        )
      ][1L]

      for (column in seq_len(width)) {

        position <- position + 1L

        operands <- lapply(
          seq_len(k),
          function(j) {

            op <- component$operands[[j]]

            local <- provenance[column, j]

            basis_column <- op$columns[[local]]

            basis <- plan$bases[[op$basis_key]]

            list(
              basis_key = op$basis_key,
              family = basis$family,
              variable = basis$variable,
              atom = op$atom,
              selected_position = as.integer(local),
              basis_column = as.integer(
                basis_column
              )
            )
          }
        )

        catalog[[position]] <- list(
          column_id = paste0("c", position),
          position = position,
          kind = "component",
          component_key = key,
          component_column = as.integer(column),
          first_block = first_block,
          operands = operands,
          structural_provenance =
            component$provenance
        )
      }
    }

    names(catalog) <- vapply(
      catalog,
      function(column) column$column_id,
      ""
    )

    list(
      status = "column_catalog_constructed",
      columns = catalog,
      fit_authorized = FALSE
    )
  })
}

.saraRegressionBuilderTransfer <- function(
    stabilized, byte_budget) {

  .saraRegressionSpecResult({

    byte_budget <- .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    )

    if (byte_budget < 1)
      .saraRegressionSpecFail(
        "invalid_resource_budget",
        "resources.byte_budget"
      )

    if (!is.list(stabilized) ||
        !isTRUE(stabilized[["status"]] %in%
          c("sample_stable", "empty_sample")))
      .saraRegressionSpecFail(
        "sample_not_ready_for_transfer",
        "builder.transfer"
      )

    if (identical(
      stabilized$status, "empty_sample"
    ))
      return(list(
        status = "empty_sample",
        original_id =
          stabilized$sample$original_id,
        models = NULL,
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

    # Provisional allowance before catalog creation.
    # Includes canonical key strings and provenance.

    metadata <- 4096

    for (key in names(plan$components)) {

      component <- plan$components[[key]]

      per_column <- .saraRegressionBuilderSum(c(
        512,
        as.double(utils::object.size(component)),
        .saraRegressionBuilderMultiply(
          length(component$operands), 512
        )
      ))

      metadata <- .saraRegressionBuilderAdd(
        metadata,
        .saraRegressionBuilderMultiply(
          component$width, per_column
        )
      )
    }

    if (metadata >= byte_budget)
      return(list(
        status = "resource_limit",
        code = "transfer_metadata_budget_exceeded",
        metadata_reserve = metadata,
        byte_budget = byte_budget,
        fit_authorized = FALSE
      ))

    available <- byte_budget - metadata

    # Final masks must agree with the stabilized
    # numerical sample before any transfer.

    final <- .saraRegressionBuilderFinalizeSample(
      stabilized, available
    )

    if (!identical(
      final[["status"]], "sample_finalized"
    ))
      return(final)

    # Conservative reserve for metadata retained
    # during cumulative matrix construction.

    final_reserve <- as.double(
      utils::object.size(final)
    )

    available <- available - final_reserve

    if (available < 1)
      return(list(
        status = "resource_limit",
        code = "transfer_retained_budget_exceeded",
        fit_authorized = FALSE
      ))

    built <-
      .saraRegressionBuilderCumulativeMatrices(
        stabilized, available
      )

    if (!identical(
      built[["status"]], "matrices_constructed"
    ))
      return(built)

    catalog <-
      .saraRegressionBuilderColumnCatalog(
        stabilized,
        built$layout
      )

    if (!identical(
      catalog[["status"]],
      "column_catalog_constructed"
    ))
      return(catalog)

    columns <- catalog$columns

    models <- built$matrices

    for (key in names(models)) {

      b <- models[[key]]

      ids <- b$column_ids

      if (!all(ids %in% names(columns)) ||
          !identical(
            b$original_id,
            final$original_id
          ) ||
          !identical(
            b$y, final$sample$response
          ))
        .saraRegressionSpecFail(
          "inconsistent_transfer_alignment",
          "builder.transfer",
          key
        )

      models[[key]]$column_map <- columns[ids]

      # Explicit interface for F1-C.
      # Merely carrying arguments does not authorize
      # or execute numerical model fitting.

      models[[key]]$fit_arguments <- list(
        X = b$X,
        y = b$y,
        original_id = b$original_id
      )
    }

    fitted_parameters <- lapply(
      stabilized$evaluation$bases,
      function(b) b$basis
    )

    list(
      status = "transfer_prepared",
      original_id = final$original_id,
      response = final$sample$response,
      models = models,
      column_catalog = columns,
      fitted_parameters = fitted_parameters,
      sample_metadata = final,
      resources = list(
        byte_budget = byte_budget,
        metadata_reserve = metadata,
        finalization_reserve = final_reserve,
        matrix_resources = built$resources,
        estimation = "conservative_sum"
      ),
      prediction_status =
        "pending_block_specific_evaluation",
      execution_context_authorized = FALSE,
      fit_authorized = FALSE
    )
  })
}
