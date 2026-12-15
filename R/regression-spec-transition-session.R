# Internal, temporary structural editing session.
# Not a security boundary or a native host transaction.

.saraRegressionSpecTransitionSession <- function() {

  pending <- NULL

  prepare <- function(
      current, candidate_model, bindings,
      data, context,
      budget = 10000L,
      byte_budget = 128 * 1024^2) {

    # A new attempt invalidates the previous proposal.
    pending <<- NULL

    captured <- .saraRegressionSpecExecutionPrepare(
      current, data, context
    )

    if (is.null(captured$snapshot))
      return(captured)

    if (!isTRUE(captured$context_known))
      return(list(
        status = "context_unverified",
        write_authorized = FALSE
      ))

    input <- .saraRegressionSpecExecutionInput(
      captured
    )

    if (is.null(input$input))
      return(input)

    observed <- input$input

    result <- .saraRegressionSpecTransitionPreview(
      observed$declaration,
      candidate_model,
      bindings,
      observed$context,
      budget,
      byte_budget
    )

    if (!identical(result$status, "preview_ready"))
      return(result)

    evaluated <- .saraRegressionSpecExecutionPrepare(
      result$preview$candidate,
      observed$data,
      observed$context
    )

    if (is.null(evaluated$snapshot))
      return(evaluated)

    # Internal independent copies, never restored
    # from caller-provided serialized objects.
    pending <<- list(
      execution = captured,
      token = new.env(parent = emptyenv()),
      preview = serialize(
        result$preview, NULL, version = 3L
      )
    )

    list(
      status = "preview_ready",
      proposal_id = pending$token,
      preview = result$preview,
      diagnostic = evaluated$diagnostic,
      execution_blockers = evaluated$execution_blockers,
      write_authorized = FALSE,
      fit_authorized = FALSE,
      output_authorized = FALSE,
      host_freshness = "unverified"
    )
  }

  confirm <- function(
      current, data, context,
      confirmed = FALSE, proposal_id = NULL) {

    if (is.null(pending))
      return(list(
        status = "no_pending_preview",
        write_authorized = FALSE
      ))

    if (!.saraRegressionSpecScalar(confirmed, "b"))
      return(list(
        status = "invalid",
        code = "invalid_confirmation",
        write_authorized = FALSE
      ))

    if (!confirmed)
      return(list(
        status = "confirmation_required",
        write_authorized = FALSE
      ))

    if (!identical(proposal_id, pending$token))
      return(list(
        status = "proposal_mismatch",
        write_authorized = FALSE
      ))

    saved <- pending

    # Every explicit confirmation consumes the proposal.
    pending <<- NULL

    comparison <- .saraRegressionSpecExecutionCompare(
      saved$execution,
      current, data, context
    )

    if (!identical(comparison$status, "same_input"))
      return(list(
        status = "preview_invalidated",
        diagnostic = comparison,
        write_authorized = FALSE
      ))

    p <- unserialize(saved$preview)

    result <- .saraRegressionSpecTransitionConfirm(
      p, current, p$context,
      confirmed = TRUE
    )

    if (identical(result$status, "validated_preview")) {
      result$status <- "ready_to_submit"
      result$declaration <- p$candidate
      result$write_authorized <- TRUE
      result$host_freshness <- "unverified"
      result$fit_authorized <- FALSE
      result$output_authorized <- FALSE
      result$export_authorized <- FALSE
    }

    result
  }

  cancel <- function() {
    pending <<- NULL
    .saraRegressionSpecTransitionCancel()
  }

  list(
    prepare = prepare,
    confirm = confirm,
    cancel = cancel,
    has_pending = function() !is.null(pending)
  )
}
