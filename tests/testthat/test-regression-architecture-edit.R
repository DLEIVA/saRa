sys.source(testthat::test_path("fixtures", "regression-spec", "model-fixture.R"),
    envir = environment())

current <- .saraRegressionSpecDeclarationEncode(model, bindings)$declaration

test_that("opening a draft does not authorize writes", {
    result <- .saraRegressionSpecEditOpen(current)
    expect_identical(result$status, "editing")
    expect_identical(result$draft$base, current)
    expect_identical(result$draft$candidate, current)
    expect_false(result$write_authorized)
})

test_that("updates remain isolated in the draft", {
    opened <- .saraRegressionSpecEditOpen(current)
    before <- serialize(current, NULL)
    changed <- bindings
    changed[[2L]]$name <- "Z"
    updated <- .saraRegressionSpecEditUpdate(opened$draft, model, changed)
    expect_identical(updated$status, "editing")
    expect_identical(updated$draft$base, current)
    expect_false(updated$write_authorized)
    expect_identical(updated$draft$candidate$bindings, changed)
    expect_identical(serialize(current, NULL), before)
})

test_that("cancel never emits a declaration", {
    opened <- .saraRegressionSpecEditOpen(current)
    changed <- bindings
    changed[[2L]]$name <- "Z"
    updated <- .saraRegressionSpecEditUpdate(opened$draft, model, changed)
    cancelled <- .saraRegressionSpecEditCancel(updated$draft)
    expect_identical(cancelled$status, "cancelled")
    expect_false(cancelled$write_authorized)
    expect_null(cancelled$declaration)
    expect_null(cancelled$draft)
})

test_that("unchanged declarations require no submission", {
    opened <- .saraRegressionSpecEditOpen(current)
    result <- .saraRegressionSpecEditApply(opened$draft, current)
    expect_identical(result$status, "unchanged")
    expect_false(result$write_authorized)
})

test_that("apply prepares a proposal, not a commit", {
    opened <- .saraRegressionSpecEditOpen(current)
    changed <- bindings
    changed[[2L]]$name <- "Z"
    updated <- .saraRegressionSpecEditUpdate(opened$draft, model, changed)
    result <- .saraRegressionSpecEditApply(updated$draft, current)
    expect_identical(result$status, "ready_to_submit")
    expect_true(result$write_authorized)
    expect_false(result$committed)
    expect_false(result$validated_for_execution)
    expect_identical(result$declaration$bindings, changed)
    expect_identical(result$declaration$envelope, current$envelope)
})

test_that("observed base changes require reopening", {
    opened <- .saraRegressionSpecEditOpen(current)
    changed <- current
    changed$bindings[[2L]]$name <- "X nueva"
    result <- .saraRegressionSpecEditApply(opened$draft, changed)
    expect_identical(result$code, "base_changed")
    expect_null(result$declaration)
    expect_false(isTRUE(result$write_authorized))
})

test_that("corrupted drafts never produce submissions", {
    opened <- .saraRegressionSpecEditOpen(current)
    damaged <- opened$draft
    damaged$candidate$envelope[[1L]]$f64 <- "3ff0000000000000"
    result <- .saraRegressionSpecEditApply(damaged, current)
    expect_identical(result$status, "invalid")
    expect_null(result$declaration)
    expect_false(isTRUE(result$write_authorized))
})

test_that("structurally valid unresolved declarations remain repairable", {
    changed <- current
    changed$bindings[[2L]]$name <- "missing"
    result <- .saraRegressionSpecEditEvaluate(changed, data)
    expect_identical(result$status, "requires_correction")
    expect_identical(result$declaration, changed)
    expect_identical(result$diagnostic$model, model)
    expect_setequal(result$diagnostic$blocked_terms, c("5", "7"))
    expect_false(result$fit_authorized)
    expect_false(result$output_authorized)
})

test_that("resolved declarations do not authorize fitting", {
    result <- .saraRegressionSpecEditEvaluate(current, data)
    expect_identical(result$status, "resolved_for_execution")
    expect_true(result$diagnostic$resolution_ready)
    expect_false(result$fit_authorized)
    expect_false(result$output_authorized)
})

test_that("recovery requires explicit confirmation", {
    changed <- current
    changed$bindings[[2L]]$name <- "missing"
    result <- .saraRegressionSpecEditRecover(changed, current)
    expect_identical(result$status, "recovery_confirmation_required")
    expect_false(result$write_authorized)
    result <- .saraRegressionSpecEditRecover(changed, current, confirmed = TRUE)
    expect_identical(result$status, "ready_to_submit")
    expect_identical(result$declaration, current)
    expect_false(result$committed)
})

test_that("structural history cannot be rolled back", {
    empty <- .saraRegressionSpecEmpty("test", "test")$model
    previous <- .saraRegressionSpecDeclarationEncode(empty, list())$declaration
    result <- .saraRegressionSpecEditRecover(current, previous, confirmed = TRUE)
    expect_identical(result$status, "structural_recovery_required")
    expect_false(result$write_authorized)
    expect_null(result$declaration)
})

test_that("unknown versions cannot be edited", {
    future <- list(transport_version = 3L, payload = "opaque")
    result <- .saraRegressionSpecEditOpen(future)
    expect_identical(result$status, "unsupported_version")
    expect_null(result$draft)
})

test_that("evaluating malformed declarations preserves payload", {
    damaged <- current
    damaged$transport_version <- 3L
    result <- .saraRegressionSpecEditEvaluate(damaged, data)
    expect_identical(result$status, "requires_correction")
    expect_identical(result$declaration, damaged)
    expect_identical(result$diagnostic$status, "unsupported_version")
    expect_false(result$fit_authorized)
})

test_that("ordinary editing cannot roll back structural history", {
    opened <- .saraRegressionSpecEditOpen(current)
    older <- .saraRegressionSpecEmpty("test", "test")$model
    result <- .saraRegressionSpecEditUpdate(opened$draft, older, list())
    expect_identical(result$code, "structural_transition_required")
    expect_null(result$declaration)
    expect_false(isTRUE(result$write_authorized))
    manipulated <- opened$draft
    manipulated$candidate <- .saraRegressionSpecDeclarationEncode(older, list())$declaration
    result <- .saraRegressionSpecEditApply(manipulated, current)
    expect_identical(result$code, "structural_transition_required")
    expect_null(result$declaration)
    expect_false(isTRUE(result$write_authorized))
})

test_that("structural changes require controlled transitions", {
    opened <- .saraRegressionSpecEditOpen(current)
    changed <- model
    changed[[1L]]$intercept <- FALSE
    result <- .saraRegressionSpecEditUpdate(opened$draft, changed, bindings)
    expect_identical(result$code, "structural_transition_required")
    expect_false(isTRUE(result$write_authorized))
})
