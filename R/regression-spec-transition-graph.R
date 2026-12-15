# F2-B.3-B: dependency-aware structural operations.

.saraRegressionSpecTransitionDependents <- function(
    checked, ids) {

  rows <- .saraRegressionSpecTransitionRecords(checked)

  edges <- list()

  for (row in rows) {
    if (row$kind == "operand") {
      edges[[length(edges) + 1L]] <- c(
        from = row$owner, to = row$target
      )
    }

    if (row$kind == "request") {
      edges[[length(edges) + 1L]] <- c(
        from = row$id, to = row$term
      )
      edges[[length(edges) + 1L]] <- c(
        from = row$id, to = row$block
      )
    }

    if (row$kind == "link") {
      edges[[length(edges) + 1L]] <- c(
        from = row$id, to = row$variable
      )
    }

    if (row$kind == "variable" &&
        !is.null(row$link)) {
      edges[[length(edges) + 1L]] <- c(
        from = row$id, to = row$link
      )
    }
  }

  closure <- ids

  repeat {
    added <- vapply(
      Filter(function(edge) {
        edge[["to"]] %in% closure
      }, edges),
      function(edge) edge[["from"]], ""
    )

    next_ids <- union(closure, added)

    if (length(next_ids) == length(closure))
      break

    closure <- next_ids
  }

  checked$graph$active[
    checked$graph$active %in% closure
  ]
}

.saraRegressionSpecTransitionNormalize <- function(rows) {
  blocks <- which(vapply(rows, function(row) {
    row$kind == "block"
  }, FALSE))

  blocks <- blocks[order(vapply(
    rows[blocks], function(row) row$position, 0L
  ), method = "radix")]

  for (i in seq_along(blocks)) {
    j <- blocks[[i]]
    rows[[j]]$position <- i

    requests <- which(vapply(rows, function(row) {
      row$kind == "request" &&
        identical(row$block, rows[[j]]$id)
    }, FALSE))

    requests <- requests[order(vapply(
      rows[requests], function(row) row$position, 0L
    ), method = "radix")]

    for (k in seq_along(requests))
      rows[[requests[[k]]]]$position <- k
  }

  rows
}

.saraRegressionSpecTransitionRemove <- function(
    model, ids, operation, intent,
    policy = "block") {

  checked <- .saraRegressionSpecValidate(model)

  if (is.null(checked$model))
    return(checked)

  .saraRegressionSpecResult({

    if (!is.character(ids) ||
        !is.null(attributes(ids)) ||
        !length(ids) ||
        anyNA(ids) ||
        anyDuplicated(ids) ||
        !all(ids %in% checked$graph$active))
      .saraRegressionSpecFail(
        "invalid_removal_targets", "remove.ids"
      )

    if (!identical(policy, "block") &&
        !identical(policy, "cascade"))
      .saraRegressionSpecFail(
        "invalid_removal_policy", "remove.policy"
      )

    closure <- .saraRegressionSpecTransitionDependents(
      checked, ids
    )

    dependent <- setdiff(closure, ids)

    if (length(dependent) && policy == "block")
      return(list(
        status = "dependents_present",
        requested = ids,
        dependents = dependent,
        write_authorized = FALSE
      ))

    rows <- .saraRegressionSpecTransitionRecords(
      checked
    )

    owners <- .saraRegressionSpecTransitionOwner(
      rows
    )

    desired <- unname(rows[!owners %in% closure])

    desired <- .saraRegressionSpecTransitionNormalize(
      desired
    )

    result <- .saraRegressionSpecTransition(
      checked$model, desired,
      operation, intent
    )

    if (identical(result$status, "transition_ready")) {
      result$removal <- list(
        requested = ids,
        dependent = dependent,
        policy = policy
      )
    }

    result
  })
}

.saraRegressionSpecTransitionReorder <- function(
    model, blocks, operation, intent) {

  checked <- .saraRegressionSpecValidate(model)

  if (is.null(checked$model))
    return(checked)

  .saraRegressionSpecResult({

    if (!is.character(blocks) ||
        !is.null(attributes(blocks)) ||
        anyNA(blocks) ||
        anyDuplicated(blocks) ||
        !setequal(blocks, checked$graph$blocks))
      .saraRegressionSpecFail(
        "invalid_block_permutation", "blocks"
      )

    rows <- .saraRegressionSpecTransitionRecords(
      checked
    )

    for (i in seq_along(rows)) {
      if (rows[[i]]$kind == "block")
        rows[[i]]$position <- match(
          rows[[i]]$id, blocks
        )
    }

    .saraRegressionSpecTransition(
      checked$model, rows,
      operation, intent
    )
  })
}

.saraRegressionSpecTransitionMove <- function(
    model, request, block, position,
    operation, intent) {

  checked <- .saraRegressionSpecValidate(model)

  if (is.null(checked$model))
    return(checked)

  .saraRegressionSpecResult({

    rows <- .saraRegressionSpecTransitionRecords(
      checked
    )

    requests <- Filter(function(row) {
      row$kind == "request"
    }, rows)

    request_ids <- .saraRegressionSpecColumn(
      requests, "id"
    )

    if (!.saraRegressionSpecScalar(request, "s") ||
        !request %in% request_ids)
      .saraRegressionSpecFail(
        "invalid_move_request", "move.request"
      )

    if (!.saraRegressionSpecScalar(block, "s") ||
        !block %in% checked$graph$blocks)
      .saraRegressionSpecFail(
        "invalid_move_block", "move.block"
      )

    target_order <- setdiff(
      checked$graph$requests[[block]],
      request
    )

    if (!.saraRegressionSpecScalar(position, "i") ||
        position < 1L ||
        position > length(target_order) + 1L)
      .saraRegressionSpecFail(
        "invalid_move_position", "move.position"
      )

    i <- match(request, request_ids)
    moved <- requests[[i]]
    source <- moved$block

    if (identical(source, block) &&
        identical(moved$position, position))
      return(list(
        status = "unchanged",
        model = checked$model,
        write_authorized = FALSE
      ))

    history <- Filter(function(row) {
      row$kind == "event" && row$change == "create"
    }, checked$model)

    operations <- Filter(function(row) {
      row$kind == "operation"
    }, checked$model)

    born <- function(id) {
      event <- history[[match(
        id,
        .saraRegressionSpecColumn(history, "target")
      )]]

      op <- operations[[match(
        event$operation,
        .saraRegressionSpecColumn(
          operations, "operation"
        )
      )]]

      as.integer(op$revision)
    }

    replacement <- born(block) > born(request)

    new_id <- request

    if (replacement) {
      allocation <- .saraRegressionSpecAllocate(
        checked$model
      )

      if (!identical(allocation$status, "proposed"))
        return(allocation)

      new_id <- allocation$ids[[1L]]
    }

    moved$id <- new_id
    moved$block <- block

    desired <- Filter(function(row) {
      !identical(row$id, request)
    }, rows)

    desired <- c(desired, list(moved))

    target_order <- append(
      target_order,
      new_id,
      after = position - 1L
    )

    source_order <- setdiff(
      checked$graph$requests[[source]],
      request
    )

    for (j in seq_along(desired)) {
      row <- desired[[j]]

      if (row$kind != "request")
        next

      if (identical(row$block, block)) {
        desired[[j]]$position <- match(
          row$id, target_order
        )
      } else if (identical(row$block, source)) {
        desired[[j]]$position <- match(
          row$id, source_order
        )
      }
    }

    movement_reason <- paste0(
      "move:v1;request=", request,
      ";effective=", new_id,
      ";from=", source,
      ";to=", block,
      ";position=", position
    )

    result <- .saraRegressionSpecTransition(
      checked$model, desired,
      operation, intent, reason = movement_reason
    )

    if (identical(result$status, "transition_ready"))
      result$movement <- list(
        original = request,
        effective = new_id,
        from = source,
        to = block,
        position = position,
        replaced = replacement
      )

    result
  })
}
