# F2-B.3-C: structural preview and observed-state confirmation.
# No host writes, statistical execution or authoritative receipt.

.saraRegressionSpecTransitionDiff <- function(before, after) {
  ids <- union(names(before$blocks), names(after$blocks))

  blocks <- stats::setNames(lapply(ids, function(id) {
    a <- before$blocks[[id]]$prefix
    b <- after$blocks[[id]]$prefix

    list(
      existed = id %in% names(before$blocks),
      exists = id %in% names(after$blocks),
      position_before = match(id, names(before$blocks)),
      position_after = match(id, names(after$blocks)),
      prefix_before = a,
      prefix_after = b,
      added = setdiff(b, a),
      removed = setdiff(a, b)
    )
  }), ids)

  list(
    blocks = blocks,
    components_added = setdiff(
      names(after$components), names(before$components)
    ),
    components_removed = setdiff(
      names(before$components), names(after$components)
    ),
    variables_added = setdiff(
      after$required_variables, before$required_variables
    ),
    variables_removed = setdiff(
      before$required_variables, after$required_variables
    ),
    intercept_changed = !identical(
      before$intercept, after$intercept
    ),
    hierarchy_changed = !identical(
      before$hierarchy, after$hierarchy
    ),
    warnings = after$warnings
  )
}

.saraRegressionSpecTransitionPreview <- function(
    current, candidate_model, bindings, context,
    budget = 10000L,
    byte_budget = 128 * 1024^2) {

  base <- .saraRegressionSpecDeclarationDecode(current)

  if (is.null(base$model))
    return(base)

  candidate <- .saraRegressionSpecValidate(candidate_model)

  if (is.null(candidate$model))
    return(candidate)

  .saraRegressionSpecResult({

    # Caller-provided observed context, not proof of host state.
    if (!.saraRegressionSpecList(context, named = TRUE) ||
        !length(context))
      .saraRegressionSpecFail(
        "missing_preview_context", "context"
      )

    h <- candidate$model[[1L]]

    if (!identical(h$scope, base$model[[1L]]$scope) ||
        !identical(h$revision,
          .saraRegressionSpecIncrement(
            base$model[[1L]]$revision
          )))
      .saraRegressionSpecFail(
        "invalid_transition_revision", "candidate"
      )

    op <- Filter(function(row) {
      row$kind == "operation" &&
        identical(row$operation, h$last_operation)
    }, candidate$model)[[1L]]

    # Reconstruct the entire candidate from the original base.
    rebuilt <- .saraRegressionSpecTransition(
      base$model,
      .saraRegressionSpecTransitionRecords(candidate),
      op$operation,
      op$intent,
      intercept = h$intercept,
      hierarchy = h$hierarchy,
      reason = op$reason
    )

    if (!identical(rebuilt$status, "transition_ready") ||
        !identical(rebuilt$model, candidate$model))
      .saraRegressionSpecFail(
        "transition_reconstruction_mismatch", "candidate"
      )

    encoded <- .saraRegressionSpecDeclarationEncode(
      rebuilt$model, bindings
    )

    if (is.null(encoded$declaration))
      return(encoded)

    before <- .saraRegressionExpansionBlocks(
      base$model, budget, byte_budget
    )

    if (!identical(before$status, "expanded"))
      return(before)

    after <- .saraRegressionExpansionBlocks(
      rebuilt$model, budget, byte_budget
    )

    if (!identical(after$status, "expanded"))
      return(after)

    list(
      status = "preview_ready",
      preview = list(
        base = current,
        candidate = encoded$declaration,
        context = context,
        budget = budget,
        byte_budget = byte_budget,
        changes = rebuilt$changes,
        difference = .saraRegressionSpecTransitionDiff(
          before, after
        )
      ),
      write_authorized = FALSE
    )
  })
}

.saraRegressionSpecTransitionConfirm <- function(
    preview, current, context,
    confirmed = FALSE) {

  .saraRegressionSpecResult({

    if (!.saraRegressionSpecScalar(confirmed, "b"))
      .saraRegressionSpecFail(
        "invalid_confirmation", "confirmed"
      )

    if (!confirmed)
      return(list(
        status = "confirmation_required",
        write_authorized = FALSE
      ))

    fields <- c(
      "base", "candidate", "context", "budget",
      "byte_budget", "changes", "difference"
    )

    if (!.saraRegressionSpecList(preview, named = TRUE) ||
        anyDuplicated(names(preview)) ||
        !setequal(names(preview), fields))
      .saraRegressionSpecFail(
        "invalid_transition_preview", "preview"
      )

    if (!identical(preview$base, current))
      .saraRegressionSpecFail(
        "base_changed", "current"
      )

    if (!identical(preview$context, context))
      .saraRegressionSpecFail(
        "preview_context_changed", "context"
      )

    decoded <- .saraRegressionSpecDeclarationDecode(
      preview$candidate
    )

    if (is.null(decoded$model))
      return(decoded)

    rebuilt <- .saraRegressionSpecTransitionPreview(
      current,
      decoded$model,
      decoded$bindings,
      context,
      preview$budget,
      preview$byte_budget
    )

    if (!identical(rebuilt$status, "preview_ready"))
      return(rebuilt)

    if (!identical(preview, rebuilt$preview))
      .saraRegressionSpecFail(
        "preview_reconstruction_mismatch", "preview"
      )

    list(
      status = "validated_preview",
      write_authorized = FALSE,
      committed = FALSE,
      validated_for_execution = FALSE
    )
  })
}

.saraRegressionSpecTransitionCancel <- function() {
  list(
    status = "cancelled",
    write_authorized = FALSE
  )
}
