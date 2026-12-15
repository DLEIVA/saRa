# Pure editing operations.
# These functions do not write host options and do not
# provide a transactional commit or an authoritative receipt.

.saraRegressionSpecEditOpen <- function(current) {

  decoded <- .saraRegressionSpecDeclarationDecode(
    current)

  if (is.null(decoded$model))
    return(decoded)

  list(
    status = "editing",
    draft = list(
      base = current,
      candidate = current
    ),
    write_authorized = FALSE
  )
}


.saraRegressionSpecEditCheck <- function(draft) {

  if (!.saraRegressionSpecList(
        draft, named = TRUE) ||
      is.null(names(draft)) ||
      anyNA(names(draft)) ||
      anyDuplicated(names(draft)) ||
      !setequal(names(draft),
                c("base", "candidate")))
    .saraRegressionSpecFail(
      "invalid_draft", "draft")

  base <- .saraRegressionSpecDeclarationDecode(
    draft$base)

  if (is.null(base$model))
    .saraRegressionSpecFail(
      "invalid_draft_base", "draft.base")

  base
}


.saraRegressionSpecEditUpdate <- function(
    draft, model, bindings) {

  .saraRegressionSpecResult({

    base <- .saraRegressionSpecEditCheck(draft)

    encoded <- .saraRegressionSpecDeclarationEncode(
      model, bindings)

    if (is.null(encoded$declaration))
      return(encoded)

    updated <- .saraRegressionSpecDeclarationDecode(
      encoded$declaration)

    if (!identical(
          updated$model[[1L]]$scope,
          base$model[[1L]]$scope))
      .saraRegressionSpecFail(
        "scope_mismatch", "draft.candidate")

    # Structural transitions belong to F2-B.3.
    if (!identical(updated$model, base$model))
      .saraRegressionSpecFail(
        "structural_transition_required",
        "draft.candidate")

    list(
      status = "editing",
      draft = list(
        base = draft$base,
        candidate = encoded$declaration
      ),
      write_authorized = FALSE
    )
  })
}


.saraRegressionSpecEditCancel <- function(draft) {

  .saraRegressionSpecResult({

    .saraRegressionSpecEditCheck(draft)

    list(
      status = "cancelled",
      write_authorized = FALSE
    )
  })
}


.saraRegressionSpecEditApply <- function(
    draft, current) {

  .saraRegressionSpecResult({

    base <- .saraRegressionSpecEditCheck(draft)

    # This is an observed-base comparison only.
    # It cannot prevent a later concurrent host update.

    if (!identical(draft$base, current))
      .saraRegressionSpecFail(
        "base_changed", "current")

    decoded <- .saraRegressionSpecDeclarationDecode(
      draft$candidate)

    if (is.null(decoded$model))
      return(decoded)

    if (!identical(
          decoded$model[[1L]]$scope,
          base$model[[1L]]$scope))
      .saraRegressionSpecFail(
        "scope_mismatch", "draft.candidate")

    # Structural transitions belong to F2-B.3.
    if (!identical(decoded$model, base$model))
      .saraRegressionSpecFail(
        "structural_transition_required",
        "draft.candidate")

    canonical <- .saraRegressionSpecDeclarationEncode(
      decoded$model, decoded$bindings)

    if (is.null(canonical$declaration))
      return(canonical)

    if (identical(
          current, canonical$declaration))
      return(list(
        status = "unchanged",
        write_authorized = FALSE
      ))

    list(
      status = "ready_to_submit",
      declaration = canonical$declaration,

      # The caller may submit the proposal.
      # No host write or validation is acknowledged.

      write_authorized = TRUE,
      committed = FALSE,
      validated_for_execution = FALSE
    )
  })
}


.saraRegressionSpecEditEvaluate <- function(
    declaration, data) {

  result <- .saraRegressionSpecDeclarationResolve(
    declaration, data)

  ready <- isTRUE(result$resolution_ready)

  list(
    status = if (ready)
      "resolved_for_execution"
    else
      "requires_correction",

    diagnostic = result,
    declaration = declaration,

    # Semantic resolution is not full statistical validation.
    fit_authorized = FALSE,
    output_authorized = FALSE
  )
}


.saraRegressionSpecEditRecover <- function(
    current, previous, confirmed = FALSE) {

  .saraRegressionSpecResult({

    if (!.saraRegressionSpecScalar(confirmed, "b"))
      .saraRegressionSpecFail(
        "invalid_recovery_confirmation",
        "confirmed")

    if (!confirmed)
      return(list(
        status = "recovery_confirmation_required",
        write_authorized = FALSE
      ))

    active <- .saraRegressionSpecDeclarationDecode(
      current)

    if (is.null(active$model))
      return(active)

    saved <- .saraRegressionSpecDeclarationDecode(
      previous)

    if (is.null(saved$model))
      return(saved)

    if (!identical(
          active$model[[1L]]$scope,
          saved$model[[1L]]$scope))
      .saraRegressionSpecFail(
        "scope_mismatch", "previous")

    # Returning an older structural revision as active
    # would permit reuse of retired conceptual IDs.
    # Recovery of older graph revisions requires the
    # history-aware transitions of F2-B.3.

    if (!identical(active$model, saved$model))
      return(list(
        status = "structural_recovery_required",
        write_authorized = FALSE
      ))

    recovered <- .saraRegressionSpecEditOpen(
      current)

    recovered$draft$candidate <- previous

    .saraRegressionSpecEditApply(
      recovered$draft, current)
  })
}
