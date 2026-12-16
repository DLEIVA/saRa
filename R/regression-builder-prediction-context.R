# F2-D.5.2: bind numerical fit to its complete design.
# Pure R validation context; no native execution authority.

.saraRegressionBuilderFitContext <- function(
    model, byte_budget) {

  .saraRegressionSpecResult({

    if (!is.list(model) ||
        !is.matrix(model$X) ||
        !is.numeric(model$X) ||
        any(!is.finite(model$X)) ||
        !is.numeric(model$y) ||
        any(!is.finite(model$y)) ||
        !.saraRegressionIds(model$original_id) ||
        length(model$y) != nrow(model$X) ||
        length(model$original_id) != nrow(model$X) ||
        !identical(
          colnames(model$X), model$column_ids
        ) ||
        !identical(
          names(model$column_map), model$column_ids
        ) ||
        !identical(
          model$fit_authorized, FALSE
        ) ||
        !identical(
          model$fit_arguments,
          list(
            X = model$X,
            y = model$y,
            original_id = model$original_id
          )
        ))
      .saraRegressionSpecFail(
        "invalid_prediction_fit_model",
        "builder.prediction.context"
      )

    byte_budget <- .saraRegressionBuilderCount(
      byte_budget, "resources.byte_budget"
    )

    reserve <- .saraRegressionBuilderSum(c(
      .saraRegressionBuilderMultiply(
        as.double(utils::object.size(model)), 4
      ),
      4096
    ))

    if (reserve >= byte_budget)
      return(list(
        status = "resource_limit",
        code = "fit_context_budget_exceeded",
        fit_authorized = FALSE,
        output_authorized = FALSE
      ))

    resources <- .saraRegressionBuilderResourcePlan(
      rows = nrow(model$X),
      columns = ncol(model$X),
      byte_budget = byte_budget - reserve,
      matrix_copies = 4L,
      include_qr = TRUE,
      include_covariance = FALSE
    )

    if (!identical(resources$status, "planned"))
      return(list(
        status = "resource_limit",
        code = "fit_context_budget_exceeded",
        resources = resources,
        fit_authorized = FALSE,
        output_authorized = FALSE
      ))

    frozen <- unserialize(
      serialize(model, NULL)
    )

    fit <- do.call(
      .saraRegressionFit,
      frozen$fit_arguments
    )

    if (!identical(fit$status, "ok"))
      return(list(
        status = "fit_context_unavailable",
        code = fit$code,
        fit_status = fit$status,
        fit_authorized = FALSE,
        output_authorized = FALSE
      ))

    # Verify original retained columns directly,
    # including their numerical pivot order.

    if (!identical(
      fit$comparison_basis$design,
      unname(
        frozen$X[,fit$retained,drop=FALSE]
      )
    ) ||
        !identical(
          fit$original_id, frozen$original_id
        ) ||
        !identical(
          fit$y, as.double(frozen$y)
        ) ||
        !identical(
          fit$column_names, frozen$column_ids
        ))
      .saraRegressionSpecFail(
        "fit_context_engine_mismatch",
        "builder.prediction.context"
      )

    final_reserve <- .saraRegressionBuilderSum(c(
      reserve,
      .saraRegressionBuilderMultiply(
        as.double(utils::object.size(fit)), 3
      )
    ))

    if (final_reserve >= byte_budget)
      return(list(
        status = "resource_limit",
        code = "fit_context_budget_exceeded",
        fit_authorized = FALSE,
        output_authorized = FALSE
      ))

    snapshot <- serialize(
      list(model = frozen, fit = fit),
      NULL
    )

    list(
      status = "fit_context_prepared",
      block = frozen$block,
      original_id = frozen$original_id,
      snapshot = snapshot,
      resources = list(
        preflight = resources,
        reserve = final_reserve,
        byte_budget = byte_budget,
        estimation = "provisional_context_allowance"
      ),
      provenance = "direct_pure_r_fit",
      host_freshness = "unverified",
      execution_context_authorized = FALSE,
      fit_authorized = FALSE,
      output_authorized = FALSE
    )
  })
}

.saraRegressionBuilderPredictionContextRows <- function(
    block, model, context, byte_budget) {

  .saraRegressionSpecResult({

    if (!is.list(context) ||
        !identical(
          context$status, "fit_context_prepared"
        ) ||
        !identical(
          context$provenance, "direct_pure_r_fit"
        ) ||
        !is.raw(context$snapshot) ||
        !identical(context$block,model$block) ||
        !identical(
          context$original_id, model$original_id
        ) ||
        !identical(
          context$fit_authorized, FALSE
        ) ||
        !identical(
          context$output_authorized, FALSE
        ))
      .saraRegressionSpecFail(
        "invalid_prediction_fit_context",
        "builder.prediction.context"
      )

    byte_budget <- .saraRegressionBuilderCount(
      byte_budget,"resources.byte_budget"
    )

    reserve <- .saraRegressionBuilderSum(c(
      as.double(utils::object.size(context)),
      .saraRegressionBuilderMultiply(
        length(context$snapshot),3
      ),
      4096
    ))

    if (reserve >= byte_budget)
      return(list(
        status = "resource_limit",
        code = "fit_context_read_budget_exceeded",
        fit_authorized = FALSE,
        output_authorized = FALSE
      ))

    saved <- tryCatch(
      unserialize(context$snapshot),
      error = function(e) NULL
    )

    if (!is.list(saved) ||
        !identical(
          names(saved),c("model","fit")
        ) ||
        !identical(
          saved$model, model,
          num.eq = FALSE
        ))
      .saraRegressionSpecFail(
        "fit_context_model_mismatch",
        "builder.prediction.context"
      )

    fit <- saved$fit

    if (!is.list(fit) ||
        !identical(fit$status,"ok") ||
        !is.numeric(fit$retained) ||
        anyNA(fit$retained) ||
        anyDuplicated(fit$retained) ||
        any(fit$retained < 1 |
            fit$retained > ncol(model$X)) ||
        !identical(
          fit$comparison_basis$design,
          unname(
            model$X[,fit$retained,drop=FALSE]
          )
        ))
      .saraRegressionSpecFail(
        "fit_context_engine_mismatch",
        "builder.prediction.context"
      )

    result <- .saraRegressionBuilderPredictionRows(
      block, saved$model, fit,
      byte_budget - reserve
    )

    if (!identical(
      result$status, "prediction_rows_prepared"
    ))
      return(result)

    result$fit_identity_status <-
      "complete_model_snapshot_matched"

    result$fit_provenance <-
      context$provenance

    result$resources$context_reserve <- reserve

    result
  })
}
