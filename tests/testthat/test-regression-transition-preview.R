sys.source(
  testthat::test_path(
    "fixtures", "regression-spec", "model-fixture.R"
  ),
  envir = environment()
)

preview <- .saraRegressionSpecTransitionPreview
confirm <- .saraRegressionSpecTransitionConfirm

current <- .saraRegressionSpecDeclarationEncode(
  model, bindings
)$declaration

context <- list(
  data = data,
  row_ids = 1:4,
  filter = rep(TRUE, 4L),
  weights = FALSE
)

make_candidate <- function() {
  .saraRegressionSpecTransitionRemove(
    model, "10", "op2", "remove interaction"
  )$model
}

make_preview <- function() {
  preview(
    current, make_candidate(), bindings, context
  )
}

test_that("preview exposes consequences without authorizing writes", {
  r <- make_preview()

  expect_identical(r$status, "preview_ready")
  expect_false(r$write_authorized)
  expect_identical(r$preview$base, current)

  d <- r$preview$difference

  expect_length(d$components_removed, 1L)
  expect_length(d$components_added, 0L)
  expect_length(d$blocks[["4"]]$prefix_before, 3L)
  expect_length(d$blocks[["4"]]$prefix_after, 2L)

  expect_identical(r$preview$changes$retired, "10")
})

test_that("confirmation prepares a submission but not a commit", {
  p <- make_preview()$preview
  before <- serialize(current, NULL)

  r <- confirm(p, current, context)

  expect_identical(r$status, "confirmation_required")
  expect_false(r$write_authorized)
  expect_null(r$declaration)

  r <- confirm(p, current, context, TRUE)

  expect_identical(r$status, "validated_preview")
  expect_false(r$write_authorized)
  expect_false(r$committed)
  expect_false(r$validated_for_execution)

  expect_null(r$declaration)
  expect_identical(serialize(current, NULL), before)
})

test_that("changes to the observed base invalidate confirmation", {
  p <- make_preview()$preview

  changed <- current
  changed$bindings[[2L]]$name <- "Z"

  r <- confirm(p, changed, context, TRUE)

  expect_identical(r$code, "base_changed")
  expect_null(r$declaration)
  expect_false(isTRUE(r$write_authorized))
})

test_that("changes to observed context invalidate confirmation", {
  p <- make_preview()$preview

  for (field in names(context)) {
    changed <- context

    changed[[field]] <- switch(
      field,
      data = transform(data, X = X + 1),
      row_ids = 4:1,
      filter = c(TRUE, TRUE, TRUE, FALSE),
      weights = TRUE
    )

    r <- confirm(p, current, changed, TRUE)

    expect_identical(r$code, "preview_context_changed")
    expect_null(r$declaration)
  }
})

test_that("modified preview consequences are rejected", {
  p <- make_preview()$preview

  p$difference$components_removed <- character()

  r <- confirm(p, current, context, TRUE)

  expect_identical(r$code, "preview_reconstruction_mismatch")
  expect_null(r$declaration)
})

test_that("a valid but rewritten history cannot bypass transitions", {
  candidate <- make_candidate()

  for (i in seq_along(candidate)) {
    if (candidate[[i]]$kind == "operation" &&
        candidate[[i]]$operation == "op1")
      candidate[[i]]$intent <- "rewritten history"
  }

  expect_false(is.null(
    .saraRegressionSpecValidate(candidate)$model
  ))

  r <- preview(current, candidate, bindings, context)

  expect_identical(
    r$code, "transition_reconstruction_mismatch"
  )
  expect_null(r$preview)
})

test_that("invalid budgets prevent previews", {
  r <- preview(
    current, make_candidate(), bindings, context,
    budget = 1L
  )

  expect_identical(r$status, "resource_limit")
  expect_null(r$preview)
})

test_that("cancellation does not emit a declaration", {
  r <- .saraRegressionSpecTransitionCancel()

  expect_identical(r$status, "cancelled")
  expect_false(r$write_authorized)
  expect_null(r$declaration)
})

test_that("preview requires an observed context", {
  r <- preview(
    current, make_candidate(), bindings, list()
  )

  expect_identical(r$code, "missing_preview_context")
  expect_null(r$preview)
})

test_that("persistent move provenance survives exact transport", {
  r <- .saraRegressionSpecTransitionMove(
    model, "10", "4", 1L, "op2", "move"
  )

  encoded <- .saraRegressionSpecDeclarationEncode(
    r$model, bindings
  )

  decoded <- .saraRegressionSpecDeclarationDecode(
    encoded$declaration
  )

  receipt <- .saraRegressionSpecReceipt(
    decoded$model, "test", "op2", "move"
  )

  expect_identical(
    receipt$operation$reason,
    paste0(
      "move:v1;request=10;effective=10",
      ";from=4;to=4;position=1"
    )
  )
})
