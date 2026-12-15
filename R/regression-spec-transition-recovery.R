# Recovery creates a new revision.
# Previously retired identifiers are never reactivated.

.saraRegressionSpecTransitionRecovery <- function(
    current, previous, operation,
    intent = "restore structural declaration") {

  active <- .saraRegressionSpecDeclarationDecode(
    current
  )

  if (is.null(active$model))
    return(active)

  saved <- .saraRegressionSpecDeclarationDecode(
    previous
  )

  if (is.null(saved$model))
    return(saved)

  .saraRegressionSpecResult({

    a <- active$model[[1L]]
    b <- saved$model[[1L]]

    if (!identical(a$scope, b$scope) ||
        !identical(a$origin, b$origin))
      .saraRegressionSpecFail(
        "scope_mismatch", "recovery.previous"
      )

    if (as.integer(b$revision) >
        as.integer(a$revision))
      .saraRegressionSpecFail(
        "future_recovery_revision", "recovery.previous"
      )

    history <- function(model, revision) {
      ops <- Filter(function(row) {
        row$kind == "operation" &&
          as.integer(row$revision) <=
            as.integer(revision)
      }, model)

      ids <- .saraRegressionSpecColumn(
        ops, "operation"
      )

      events <- Filter(function(row) {
        row$kind == "event" &&
          row$operation %in% ids
      }, model)

      c(ops, events)
    }

    if (!identical(
          history(active$model, b$revision),
          history(saved$model, b$revision)))
      .saraRegressionSpecFail(
        "recovery_history_mismatch",
        "recovery.previous"
      )

    old <- .saraRegressionSpecTransitionRecords(
      active
    )

    desired <- .saraRegressionSpecTransitionRecords(
      saved
    )

    # Physical-link restoration is deliberately excluded.
    # It requires the separately authorized link workflow.
    has_links <- function(rows) {
      any(vapply(rows, function(row) {
        row$kind == "link" ||
          (row$kind == "variable" &&
           !is.null(row$link))
      }, FALSE))
    }

    if (has_links(old) || has_links(desired))
      .saraRegressionSpecFail(
        "link_recovery_required", "recovery.previous"
      )

    roots <- Filter(function(row) {
      row$kind %in% .saraRegressionSpecRoots
    }, desired)

    ids <- .saraRegressionSpecColumn(
      roots, "id"
    )

    # Any previously retired entity needs a fresh ID.
    replace <- setdiff(ids, active$graph$active)

    # Replacing a prerequisite also requires replacing
    # entities that reference it.
    if (length(replace)) {
      saved_checked <- .saraRegressionSpecValidate(
        saved$model
      )

      replace <- .saraRegressionSpecTransitionDependents(
        saved_checked, replace
      )
    }

    replace <- replace[order(
      .saraRegressionSpecDecimalKey(replace),
      method = "radix"
    )]

    allocation <- .saraRegressionSpecAllocate(
      active$model, length(replace)
    )

    if (!identical(allocation$status, "proposed"))
      return(allocation)

    mapping <- stats::setNames(ids, ids)

    mapping[replace] <- allocation$ids

    remap <- function(id) {
      if (!id %in% names(mapping))
        .saraRegressionSpecFail(
          "invalid_recovery_reference",
          "recovery.mapping", id
        )

      unname(mapping[[id]])
    }

    desired <- lapply(desired, function(row) {
      for (field in intersect(
          names(row),
          c("id", "owner", "target", "block", "term"))) {
        row[[field]] <- remap(row[[field]])
      }

      row
    })

    bindings <- lapply(saved$bindings, function(row) {
      row$variable <- remap(row$variable)
      row
    })

    reason <- paste0(
      "restore:v1;revision=", b$revision
    )

    if (length(replace))
      reason <- paste0(
        reason,
        ";replacements=",
        paste(
          paste0(replace, ":", mapping[replace]),
          collapse = ","
        )
      )

    result <- .saraRegressionSpecTransition(
      active$model,
      desired,
      operation,
      intent,
      intercept = b$intercept,
      hierarchy = b$hierarchy,
      reason = reason
    )

    if (!result$status %in%
        c("transition_ready", "unchanged"))
      return(result)

    encoded <- .saraRegressionSpecDeclarationEncode(
      result$model, bindings
    )

    if (is.null(encoded$declaration))
      return(encoded)

    result$bindings <- bindings

    result$recovery <- list(
      source_revision = b$revision,
      mapping = mapping,
      replacements = mapping[replace]
    )

    # Binding-only recovery remains the responsibility
    # of the ordinary declaration-editing workflow.
    if (identical(result$status, "unchanged") &&
        !identical(encoded$declaration, current))
      return(list(
        status = "binding_recovery_required",
        write_authorized = FALSE
      ))

    result$write_authorized <- FALSE

    result
  })
}
