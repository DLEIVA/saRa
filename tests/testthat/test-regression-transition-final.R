sys.source(
  testthat::test_path(
    "fixtures", "regression-spec", "model-fixture.R"
  ),
  envir = environment()
)

transition <- .saraRegressionSpecTransition
remove <- .saraRegressionSpecTransitionRemove
recover <- .saraRegressionSpecTransitionRecovery
expand <- .saraRegressionExpansionBlocks

declare <- function(m, b = bindings) {
  .saraRegressionSpecDeclarationEncode(
    m, b
  )$declaration
}

original <- declare(model)

records <- function(m) {
  .saraRegressionSpecTransitionRecords(
    .saraRegressionSpecValidate(m)
  )
}

context <- list(
  evaluator = "test-evaluator-v1",
  row_ids = paste0("row-", seq_len(nrow(data))),
  filter_state = "inactive",
  filter_mask = NULL,
  weight_state = "inactive",
  weights = NULL
)

test_that("recovery restores removed blocks and their requests", {
  deleted <- remove(
    model, "4", "op2", "remove block",
    policy = "cascade"
  )

  expect_identical(deleted$status, "transition_ready")

  r <- recover(
    declare(deleted$model), original, "op3"
  )

  expect_identical(r$status, "transition_ready")

  expect_identical(
    r$recovery$replacements,
    c("4" = "11", "8" = "12",
      "9" = "13", "10" = "14")
  )

  expect_identical(r$graph$blocks, "11")

  expect_identical(
    r$graph$requests[["11"]],
    c("12", "13", "14")
  )

  expect_setequal(
    r$graph$retired,
    c("4", "8", "9", "10")
  )

  expect_setequal(
    names(expand(r$model)$components),
    names(expand(model)$components)
  )

  expect_identical(r$model[[1L]]$counter, "14")
  expect_false(r$write_authorized)
})

test_that("successive recovery never recycles identifiers", {
  a <- remove(model, "10", "op2", "delete")

  b <- recover(
    declare(a$model), original, "op3"
  )

  expect_identical(b$changes$created, "11")

  c <- remove(
    b$model, "11", "op4", "delete again"
  )

  d <- recover(
    declare(c$model), original, "op5"
  )

  expect_identical(d$status, "transition_ready")
  expect_identical(d$changes$created, "12")
  expect_setequal(d$graph$retired, c("10", "11"))
  expect_identical(d$model[[1L]]$counter, "12")
  expect_identical(d$model[[1L]]$revision, "5")
  expect_identical(
    d$graph$requests[["4"]], c("8", "9", "12")
  )
})

test_that("retired records cannot be rewritten through previews", {
  a <- remove(model, "10", "op2", "delete")

  current <- declare(a$model)

  b <- recover(current, original, "op3")

  damaged <- b$model

  for (i in seq_along(damaged)) {
    if (identical(damaged[[i]]$id, "10"))
      damaged[[i]]$origin <- "rewritten"
  }

  expect_false(is.null(
    .saraRegressionSpecValidate(damaged)$model
  ))

  r <- .saraRegressionSpecTransitionPreview(
    current, damaged, bindings, context
  )

  expect_identical(
    r$code, "transition_reconstruction_mismatch"
  )

  expect_null(r$preview)
  expect_false(isTRUE(r$write_authorized))
})

test_that("ordinary editing cannot bypass structural session gates", {
  a <- remove(model, "10", "op2", "delete")

  opened <- .saraRegressionSpecEditOpen(original)

  r <- .saraRegressionSpecEditUpdate(
    opened$draft, a$model, bindings
  )

  expect_identical(
    r$code, "structural_transition_required"
  )

  expect_false(isTRUE(r$write_authorized))

  draft <- opened$draft
  draft$candidate <- declare(a$model)

  r <- .saraRegressionSpecEditApply(
    draft, original
  )

  expect_identical(
    r$code, "structural_transition_required"
  )

  expect_false(isTRUE(r$write_authorized))
  expect_null(r$declaration)
})

test_that("reopened declarations do not restore session authority", {
  a <- remove(model, "10", "op2", "delete")

  s <- .saraRegressionSpecTransitionSession()

  p <- s$prepare(
    original, a$model, bindings, data, context
  )

  expect_identical(p$status, "preview_ready")

  reopened <- unserialize(
    serialize(p$preview$candidate, NULL)
  )

  fresh <- .saraRegressionSpecTransitionSession()

  r <- fresh$confirm(
    original, data, context, TRUE, p$proposal_id
  )

  expect_identical(r$status, "no_pending_preview")
  expect_false(r$write_authorized)
  expect_false(fresh$has_pending())

  expect_false(is.null(
    .saraRegressionSpecDeclarationDecode(
      reopened
    )$model
  ))
})

test_that("malformed observations fail without authorizing writes", {
  a <- remove(model, "10", "op2", "delete")

  s <- .saraRegressionSpecTransitionSession()

  p <- s$prepare(
    original, a$model, bindings, data, context
  )

  changed <- context
  changed$row_ids <- rep("duplicate", nrow(data))

  r <- s$confirm(
    original, data, changed, TRUE, p$proposal_id
  )

  expect_identical(r$status, "preview_invalidated")
  expect_false(r$write_authorized)
  expect_false(s$has_pending())
  expect_null(r$declaration)
})

test_that("retired entities remain intact across later transitions", {
  a <- remove(model, "10", "op2", "delete")

  rows <- records(a$model)

  for (i in seq_along(rows)) {
    if (identical(rows[[i]]$id, "4"))
      rows[[i]]$label <- "Renamed"
  }

  b <- transition(
    a$model, rows, "op3", "rename block"
  )

  expect_identical(b$status, "transition_ready")

  retired <- function(m) {
    Filter(function(row) {
      identical(row$id, "10")
    }, m)
  }

  expect_identical(
    retired(a$model), retired(b$model)
  )

  expect_identical(b$graph$retired, "10")
  expect_identical(b$model[[1L]]$counter, "10")
})
