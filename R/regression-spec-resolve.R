# Semantic resolution against the data supplied for this execution.
# No claim of historical physical column identity is made.

.saraRegressionSemanticType <- function(x) {

  if (is.factor(x) && is.null(dim(x)))
    return("factor")

  if (typeof(x) %in% c("integer", "double") &&
      is.null(dim(x)) && !is.object(x))
    return("numeric")

  if (is.character(x) &&
      is.null(dim(x)) && !is.object(x))
    return("text")

  "unsupported"
}

.saraRegressionSpecResolve <- function(
    model, bindings, data) {

  checked <- .saraRegressionSpecValidate(model)

  if (is.null(checked$model))
    return(checked)

  .saraRegressionSpecResult({

    if (!is.data.frame(data))
      .saraRegressionSpecFail(
        "invalid_dataset", "data")

    if (!.saraRegressionSpecList(bindings) ||
        length(bindings) >
          .saraRegressionSpecMaxRows)
      .saraRegressionSpecFail(
        "invalid_bindings", "bindings")

    variables <- Filter(function(row)
      row$kind == "variable" &&
        row$id %in% checked$graph$active,
      checked$model)

    ids <- .saraRegressionSpecColumn(
      variables, "id")

    names(variables) <- ids

    selected <- stats::setNames(
      rep.int("", length(ids)), ids)

    seen <- stats::setNames(
      rep.int(FALSE, length(ids)), ids)

    # Active native selectors are authoritative.
    # Historical names are never execution fallbacks.

    for (binding in bindings) {

      binding <- .saraRegressionSpecShape(
        binding,
        c(variable = "s", name = "s"),
        "binding")

      id <- binding$variable

      if (!id %in% ids)
        .saraRegressionSpecFail(
          "unknown_binding", "binding.variable", id)

      if (seen[[id]])
        .saraRegressionSpecFail(
          "duplicate_binding", "binding.variable", id)

      seen[[id]] <- TRUE
      selected[[id]] <- binding$name
    }

    records <- stats::setNames(
      vector("list", length(ids)), ids)

    dataset_names <- names(data)

    declared_levels <- Filter(function(row)
      row$kind == "level", checked$model)

    for (id in ids) {

      variable <- variables[[id]]
      name <- selected[[id]]

      record <- list(
        variable = id,
        role = variable$role,
        name = name,
        status = "pending",
        reason = "unselected",
        column = NA_integer_,
        type = NA_character_,
        levels = character(),
        ordered = FALSE,
        reference = variable$reference
      )

      if (nzchar(name)) {

        index <- which(
          !is.na(dataset_names) &
            dataset_names == name)

        if (length(index) == 0L) {

          record$reason <- "missing_column"

        } else if (length(index) > 1L) {

          record$status <- "ambiguous"
          record$reason <- "duplicate_column_name"

        } else {

          column <- data[[index]]
          type <- .saraRegressionSemanticType(column)

          record$column <- as.integer(index)
          record$type <- type

          compatible <- switch(variable$role,
            response = type == "numeric",
            covariate = type == "numeric",
            factor = type == "factor",
            case_label = type %in%
              c("numeric", "factor", "text"),
            order_by = type %in%
              c("numeric", "factor", "text"),
            FALSE
          )

          if (!compatible) {

            record$status <- "incompatible"
            record$reason <- "role_type_mismatch"

          } else {

            record$status <- "resolved"
            record$reason <- "compatible"

            if (type == "factor") {

              actual <- levels(column)
              record$levels <- actual
              record$ordered <- is.ordered(column)

              expected <- Filter(function(row)
                row$owner == id, declared_levels)

              positions <- .saraRegressionSpecColumn(
                expected, "position", 0L)

              expected <- expected[
                order(positions, method = "radix")]

              expected <- .saraRegressionSpecColumn(
                expected, "value")

              codes <- as.integer(column)

              invalid_factor <-
                is.null(actual) ||
                anyNA(actual) ||
                anyDuplicated(actual) > 0L ||
                any(codes < 1L |
                      codes > length(actual),
                    na.rm = TRUE)

              if (invalid_factor) {

                record$status <- "incompatible"
                record$reason <- "invalid_factor"

              } else if (
                  !is.null(variable$reference) &&
                  !variable$reference %in% actual) {

                record$status <- "incompatible"
                record$reason <- "reference_missing"

              } else if (
                  !is.null(variable$level_count) &&
                  !identical(
                    enc2utf8(actual),
                    enc2utf8(expected))) {

                record$status <- "incompatible"
                record$reason <- "levels_changed"
              }
            }
          }
        }
      }

      records[[id]] <- record
    }

    # Prevent distinct statistical variable identities
    # from resolving to the same effective column.
    # Auxiliary roles are deliberately excluded.

    statistical <- Filter(function(row)
      row$status == "resolved" &&
        row$role %in% c(
          "response", "covariate", "factor"),
      records)

    columns <- vapply(statistical,
      function(row) row$column, integer(1))

    duplicated_columns <- unique(
      columns[duplicated(columns)])

    for (column in duplicated_columns) {

      affected <- names(columns)[
        columns == column]

      roles <- vapply(records[affected],
        function(row) row$role, character(1))

      reason <- if ("response" %in% roles)
        "response_predictor_collision"
      else
        "duplicate_predictor_binding"

      for (id in affected) {
        records[[id]]$status <- "incompatible"
        records[[id]]$reason <- reason
      }
    }

    states <- stats::setNames(
      vapply(records, function(row)
        row$status, character(1)),
      ids)

    effective <- stats::setNames(
      vapply(records, function(row) {
        if (row$status == "resolved")
          row$column
        else
          NA_integer_
      }, integer(1)),
      ids)

    unresolved <- ids[states != "resolved"]

    # Propagate unresolved variables through term dependencies.
    # The validated graph is acyclic.

    dependencies <- checked$graph$dependencies

    blocked_terms <- character()
    unavailable <- unresolved

    repeat {

      newly_blocked <- names(dependencies)[
        vapply(dependencies, function(inputs)
          any(inputs %in% unavailable),
          logical(1))
      ]

      newly_blocked <- setdiff(
        newly_blocked, blocked_terms)

      if (!length(newly_blocked))
        break

      blocked_terms <- c(
        blocked_terms, newly_blocked)

      unavailable <- c(
        unavailable, newly_blocked)
    }

    requests <- Filter(function(row)
      row$kind == "request" &&
        row$id %in% checked$graph$active,
      checked$model)

    blocked_requests <- Filter(function(row)
      row$term %in% blocked_terms, requests)

    blocked_requests <- .saraRegressionSpecColumn(
      blocked_requests, "id")

    responses <- ids[vapply(variables,
      function(row) row$role == "response",
      logical(1))]

    list(
      status = if (length(unresolved))
        "unresolved" else "resolved",

      model = checked$model,
      graph = checked$graph,

      physical_identity = checked$links,
      semantic_states = states,
      bindings = records,
      effective_columns = effective,

      unresolved = unresolved,
      blocked_terms = blocked_terms,
      blocked_requests = blocked_requests,

      resolution_ready =
        length(responses) == 1L &&
        !length(unresolved),

      fit_authorized = FALSE
    )
  })
}
