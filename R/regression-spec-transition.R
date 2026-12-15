# F2-B.3-A: pure structural transitions.
# A candidate is not an authorized submission.

.saraRegressionSpecTransitionOwner <- function(rows) {
  vapply(rows, function(row) {
    if (!is.null(row$id)) row$id else row$owner
  }, "")
}

.saraRegressionSpecTransitionRecords <- function(checked) {
  rows <- Filter(function(row) {
    !row$kind %in% c("header", "operation", "event")
  }, checked$model)

  owners <- .saraRegressionSpecTransitionOwner(rows)

  unname(rows[owners %in% checked$graph$active])
}

.saraRegressionSpecTransitionGroups <- function(rows) {
  groups <- split(
    rows,
    .saraRegressionSpecTransitionOwner(rows)
  )

  lapply(groups, function(group) {
    kinds <- match(
      .saraRegressionSpecColumn(group, "kind"),
      names(.saraRegressionSpecSchema)
    )

    positions <- .saraRegressionSpecColumn(
      group, "position", 0L
    )

    unname(group[order(
      kinds, positions, method = "radix"
    )])
  })
}

.saraRegressionSpecTransition <- function(
    model, desired, operation, intent,
    intercept = NULL, hierarchy = NULL,
    reason = NULL) {

  checked <- .saraRegressionSpecValidate(model)

  if (is.null(checked$model))
    return(checked)

  .saraRegressionSpecResult({

    header <- checked$model[[1L]]

    if (!.saraRegressionSpecScalar(operation, "s") ||
        !nzchar(operation) ||
        !.saraRegressionSpecScalar(intent, "s") ||
        !nzchar(intent))
      .saraRegressionSpecFail(
        "invalid_transition_operation", "operation"
      )

    if (!is.null(reason) &&
        !.saraRegressionSpecScalar(reason, "s"))
      .saraRegressionSpecFail(
        "invalid_transition_reason", "reason"
      )

    history <- Filter(function(row) {
      row$kind %in% c("operation", "event")
    }, checked$model)

    operations <- Filter(function(row) {
      row$kind == "operation"
    }, history)

    if (operation %in% .saraRegressionSpecColumn(
          operations, "operation"))
      .saraRegressionSpecFail(
        "duplicate_operation", "operation", operation
      )

    if (!.saraRegressionSpecList(desired) ||
        length(desired) >= .saraRegressionSpecMaxRows)
      .saraRegressionSpecFail(
        "invalid_transition_records", "desired"
      )

    # Reuse the existing record-shape validator.
    desired <- .saraRegressionSpecRows(
      c(list(header), desired)
    )[-1L]

    if (any(.saraRegressionSpecColumn(desired, "kind")
            %in% c("header", "operation", "event")))
      .saraRegressionSpecFail(
        "history_in_transition_records", "desired"
      )

    roots <- Filter(function(row) {
      row$kind %in% .saraRegressionSpecRoots
    }, desired)

    ids <- .saraRegressionSpecColumn(roots, "id")

    valid_ids <- vapply(
      ids, .saraRegressionSpecDecimal, FALSE
    )

    if (any(!valid_ids | ids == "0") ||
        anyDuplicated(ids))
      .saraRegressionSpecFail(
        "invalid_transition_identifiers", "desired.id"
      )

    owners <- .saraRegressionSpecTransitionOwner(
      desired
    )

    if (any(!owners %in% ids))
      .saraRegressionSpecFail(
        "orphan_transition_record", "desired.owner"
      )

    if (any(ids %in% checked$graph$retired))
      .saraRegressionSpecFail(
        "retired_identifier_reuse", "desired.id"
      )

    active <- checked$graph$active

    created <- setdiff(ids, active)
    created <- created[order(
      .saraRegressionSpecDecimalKey(created),
      method = "radix"
    )]

    allocation <- .saraRegressionSpecAllocate(
      checked$model, length(created)
    )

    if (!identical(allocation$status, "proposed"))
      return(allocation)

    if (!identical(created, allocation$ids))
      .saraRegressionSpecFail(
        "nonsequential_allocation", "desired.id"
      )

    retired <- setdiff(active, ids)

    old <- .saraRegressionSpecTransitionGroups(
      .saraRegressionSpecTransitionRecords(checked)
    )

    new <- .saraRegressionSpecTransitionGroups(desired)

    common <- intersect(active, ids)

    root <- function(group) {
      Filter(function(row) !is.null(row$id), group)[[1L]]
    }

    updated <- character()

    for (id in common) {
      a <- root(old[[id]])
      b <- root(new[[id]])

      if (!identical(a$kind, b$kind))
        .saraRegressionSpecFail(
          "entity_kind_changed", "desired.id", id
        )

      # Conceptual identity cannot be silently repurposed.
      immutable <- switch(
        a$kind,
        variable = c("role", "link"),
        term = "family",
        request = c("term", "origin"),
        link = names(a),
        character()
      )

      for (field in immutable) {
        if (!identical(a[[field]], b[[field]]))
          .saraRegressionSpecFail(
            "immutable_entity_field",
            paste0(a$kind, ".", field), id
          )
      }

      if (a$kind == "term") {
        operands <- function(group) {
          Filter(function(row) {
            row$kind == "operand"
          }, group)
        }

        if (!identical(
              operands(old[[id]]),
              operands(new[[id]])))
          .saraRegressionSpecFail(
            "term_operands_changed", "operand", id
          )
      }

      if (!identical(old[[id]], new[[id]]))
        updated <- c(updated, id)
    }

    # Historical physical links require a dedicated
    # authorized transition, not generic structural editing.
    for (id in created) {
      row <- root(new[[id]])

      if (row$kind == "link" ||
          (row$kind == "variable" &&
           !is.null(row$link)))
        .saraRegressionSpecFail(
          "link_transition_required", "desired.id", id
        )
    }

    for (id in retired) {
      if (root(old[[id]])$kind == "link")
        .saraRegressionSpecFail(
          "link_transition_required", "desired.id", id
        )
    }

    next_header <- header

    if (!is.null(intercept))
      next_header$intercept <- intercept

    if (!is.null(hierarchy))
      next_header$hierarchy <- hierarchy

    settings_changed <- !identical(
      header, next_header
    )

    changes <- c(created, updated, retired)

    if (!length(changes) && !settings_changed)
      return(list(
        status = "unchanged",
        model = checked$model,
        write_authorized = FALSE
      ))

    revision <- .saraRegressionSpecIncrement(
      header$revision
    )

    next_header$revision <- revision
    next_header$counter <- allocation$counter
    next_header$last_operation <- operation

    op <- list(
      kind = "operation",
      operation = operation,
      prior = header$revision,
      revision = revision,
      action = if (length(changes))
        "structure" else "settings",
      intent = intent
    )

    if (!is.null(reason))
      op$reason <- reason

    change_types <- c(
      rep("create", length(created)),
      rep("update", length(updated)),
      rep("retire", length(retired))
    )

    events <- lapply(seq_along(changes), function(i) {
      list(
        kind = "event",
        operation = operation,
        position = i,
        target = changes[[i]],
        change = change_types[[i]]
      )
    })

    # Preserve all previously retired records and the
    # final records of entities retired by this transition.
    historical <- Filter(function(row) {
      !row$kind %in% c("header", "operation", "event")
    }, checked$model)

    owners <- .saraRegressionSpecTransitionOwner(
      historical
    )

    historical <- historical[
      owners %in% c(checked$graph$retired, retired)
    ]

    candidate <- c(
      list(next_header),
      desired,
      historical,
      history,
      list(op),
      events
    )

    validated <- .saraRegressionSpecValidate(candidate)

    if (is.null(validated$model))
      return(validated)

    list(
      status = "transition_ready",
      model = validated$model,
      graph = validated$graph,
      changes = list(
        created = created,
        updated = updated,
        retired = retired,
        settings = settings_changed
      ),
      operation = operation,
      write_authorized = FALSE
    )
  })
}
