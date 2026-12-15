# Pure execution input and provenance.
# Equality of inputs is not proof of host freshness.
# No fitting, publishing or Output is authorized here.

.saraRegressionSpecExecutionContext <- function(
    context, n) {

  if (!.saraRegressionSpecList(
        context, named = TRUE) ||
      is.null(names(context)) ||
      anyNA(names(context)) ||
      anyDuplicated(names(context)) ||
      !setequal(names(context), c(
        "evaluator", "row_ids",
        "filter_state", "filter_mask",
        "weight_state", "weights")))
    .saraRegressionSpecFail(
      "invalid_execution_context", "context")

  if (!.saraRegressionSpecScalar(
        context$evaluator, "s") ||
      !nzchar(context$evaluator))
    .saraRegressionSpecFail(
      "invalid_evaluator", "context.evaluator")

  rows <- context$row_ids

  if (!is.character(rows) ||
      !is.null(attributes(rows)) ||
      length(rows) != n ||
      anyNA(rows) ||
      any(!nzchar(rows)) ||
      anyDuplicated(rows))
    .saraRegressionSpecFail(
      "invalid_row_mapping", "context.row_ids")

  for (field in c("filter_state", "weight_state")) {

    state <- context[[field]]

    if (!.saraRegressionSpecScalar(state, "s") ||
        !state %in% c(
          "unknown", "inactive", "active"))
      .saraRegressionSpecFail(
        "invalid_context_state",
        paste0("context.", field))
  }

  mask <- context$filter_mask

  if (context$filter_state == "active") {

    if (!is.logical(mask) ||
        !is.null(attributes(mask)) ||
        length(mask) != n ||
        anyNA(mask))
      .saraRegressionSpecFail(
        "invalid_filter_mask",
        "context.filter_mask")

  } else if (!is.null(mask)) {

    .saraRegressionSpecFail(
      "unexpected_filter_mask",
      "context.filter_mask")
  }

  weights <- context$weights

  if (context$weight_state == "active") {

    if (!typeof(weights) %in%
          c("integer", "double") ||
        !is.null(attributes(weights)) ||
        length(weights) != n)
      .saraRegressionSpecFail(
        "invalid_weight_vector",
        "context.weights")

    # Record the supplied weights without applying
    # weighting or defining the estimation sample.
    # Statistical admissibility is a later gate.

  } else if (!is.null(weights)) {

    .saraRegressionSpecFail(
      "unexpected_weight_vector",
      "context.weights")
  }

  context[c(
    "evaluator", "row_ids",
    "filter_state", "filter_mask",
    "weight_state", "weights")]
}


.saraRegressionSpecExecutionPrepare <- function(
    declaration, data, context) {

  .saraRegressionSpecResult({

    if (!is.data.frame(data))
      .saraRegressionSpecFail(
        "invalid_dataset", "data")

    context <- .saraRegressionSpecExecutionContext(
      context, nrow(data))

    # Capture once and resolve against that capture.
    # The caller does not receive a host freshness token.

    input <- list(
      declaration = declaration,
      data = data,
      context = context
    )

    bytes <- serialize(input, NULL, version = 3L)

    captured <- unserialize(bytes)

    evaluated <- .saraRegressionSpecEditEvaluate(
      captured$declaration,
      captured$data
    )

    diagnostic <- evaluated$diagnostic

    ready <- isTRUE(
      diagnostic$resolution_ready)

    known_context <-
      context$filter_state != "unknown" &&
      context$weight_state != "unknown"

    resolved <- diagnostic$bindings

    effective <- if (is.null(resolved))
      list()
    else
      lapply(resolved, function(row) {
        row[c(
          "variable", "role", "name",
          "status", "column", "type",
          "levels", "ordered", "reference")]
      })

    revision <- if (is.null(diagnostic$model))
      NULL
    else
      diagnostic$model[[1L]]$revision

    provenance <- list(
      evaluator = context$evaluator,
      structural_revision = revision,
      effective_bindings = effective,
      input_rows = nrow(captured$data),
      filter_state = context$filter_state,
      weight_state = context$weight_state,
      context_known = known_context,
      sample_status = "not_established"
    )

    list(
      status = if (!ready)
        "requires_correction"
      else if (context$weight_state == "active")
        "unsupported_active_weights"
      else if (!known_context)
        "context_unverified"
      else
        "resolved_input",

      execution_blockers = c(
        if (!ready)
          "unresolved_specification",
        if (context$weight_state == "active")
          "active_weights_unsupported",
        if (!known_context)
          "context_unverified"
      ),

      snapshot = bytes,
      diagnostic = diagnostic,
      provenance = provenance,

      resolution_ready = ready,
      context_known = known_context,

      host_freshness = "unverified",

      fit_authorized = FALSE,
      export_authorized = FALSE,
      output_authorized = FALSE
    )
  })
}


.saraRegressionSpecExecutionInput <- function(
    execution) {

  .saraRegressionSpecResult({

    if (!.saraRegressionSpecList(
          execution, named = TRUE) ||
        !is.raw(execution[["snapshot"]]))
      .saraRegressionSpecFail(
        "invalid_execution", "execution")

    input <- tryCatch(
      unserialize(execution$snapshot),
      error = function(e) NULL)

    if (!.saraRegressionSpecList(
          input, named = TRUE) ||
        !identical(names(input),
          c("declaration", "data", "context")) ||
        !is.data.frame(input$data))
      .saraRegressionSpecFail(
        "invalid_execution_snapshot",
        "execution.snapshot")

    .saraRegressionSpecExecutionContext(
      input$context, nrow(input$data))

    list(
      status = "captured_input",
      input = input,
      fit_authorized = FALSE
    )
  })
}


.saraRegressionSpecExecutionCompare <- function(
    execution, declaration, data, context) {

  old <- .saraRegressionSpecExecutionInput(
    execution)

  if (is.null(old$input))
    return(old)

  current <- .saraRegressionSpecExecutionPrepare(
    declaration, data, context)

  if (is.null(current$snapshot))
    return(current)

  same <- identical(
    execution$snapshot, current$snapshot)

  list(
    status = if (same)
      "same_input" else "input_changed",

    input_equal = same,
    revalidation_required = !same,

    host_freshness = "unverified",

    fit_authorized = FALSE,
    export_authorized = FALSE,
    output_authorized = FALSE
  )
}


.saraRegressionSpecExecutionHistorical <- function(
    provenance) {

  # Reopened results do not restore execution authority.
  # No draft, live snapshot or permission is recovered.

  list(
    status = "historical",
    provenance = provenance,
    revalidation_required = TRUE,
    host_freshness = "unverified",

    fit_authorized = FALSE,
    export_authorized = FALSE,
    output_authorized = FALSE
  )
}
