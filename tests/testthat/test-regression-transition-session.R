sys.source(
  testthat::test_path(
    "fixtures", "regression-spec", "model-fixture.R"
  ),
  envir = environment()
)

current <- .saraRegressionSpecDeclarationEncode(
  model, bindings
)$declaration

context <- list(
  evaluator = "test-evaluator-v1",
  row_ids = paste0("row-", seq_len(nrow(data))),
  filter_state = "inactive",
  filter_mask = NULL,
  weight_state = "inactive",
  weights = NULL
)

candidate <- .saraRegressionSpecTransitionRemove(
  model, "10", "op2", "remove interaction"
)$model

session <- .saraRegressionSpecTransitionSession

prepare <- function(s, x = data, ctx = context,
                    m = candidate, b = bindings) {
  s$prepare(current, m, b, x, ctx)
}

test_that("a session confirms only its internally stored proposal", {
  s <- session()

  p <- prepare(s)

  expect_identical(p$status, "preview_ready")
  expect_true(s$has_pending())
  expect_false(p$write_authorized)

  expected <- p$preview$candidate

  # Modify the externally returned preview.
  p$preview$candidate$bindings[[2L]]$name <- "Z"
  p$preview$difference$components_removed <- character()

  r <- s$confirm(current, data, context, TRUE, p$proposal_id)

  expect_identical(r$status, "ready_to_submit")
  expect_identical(r$declaration, expected)
  expect_true(r$write_authorized)
  expect_false(r$committed)
  expect_false(r$fit_authorized)
  expect_false(r$output_authorized)
  expect_identical(r$host_freshness, "unverified")
  expect_false(s$has_pending())

  expect_identical(
    s$confirm(current, data, context, TRUE, p$proposal_id)$status,
    "no_pending_preview"
  )
})

test_that("cancellation invalidates the pending proposal", {
  s <- session()
  p <- prepare(s)

  r <- s$cancel()

  expect_identical(r$status, "cancelled")
  expect_false(s$has_pending())
  expect_false(r$write_authorized)

  r <- s$confirm(current, data, context, TRUE, p$proposal_id)

  expect_identical(r$status, "no_pending_preview")
  expect_null(r$declaration)
})

test_that("confirmation without consent preserves the proposal", {
  s <- session()
  p <- prepare(s)

  r <- s$confirm(current, data, context)

  expect_identical(r$status, "confirmation_required")
  expect_false(r$write_authorized)
  expect_true(s$has_pending())
})

test_that("changes to captured execution input invalidate proposals", {
  for (field in c(
      "data", "rows", "filter", "weights", "evaluator",
      "declaration")) {

    s <- session()
    p <- prepare(s)

    x <- data
    ctx <- context
    declaration <- current

    if (field == "data")
      x$X[1L] <- x$X[1L] + .Machine$double.eps

    if (field == "rows")
      ctx$row_ids <- rev(ctx$row_ids)

    if (field == "filter") {
      ctx$filter_state <- "active"
      ctx$filter_mask <- c(TRUE, FALSE, TRUE, TRUE)
    }

    if (field == "weights") {
      ctx$weight_state <- "active"
      ctx$weights <- c(1, 2, 1, 3)
    }

    if (field == "evaluator")
      ctx$evaluator <- "test-evaluator-v2"

    if (field == "declaration")
      declaration$bindings[[2L]]$name <- "missing"

    r <- s$confirm(declaration, x, ctx, TRUE, p$proposal_id)

    expect_identical(r$status, "preview_invalidated")
    expect_false(r$write_authorized)
    expect_null(r$declaration)
    expect_false(s$has_pending())

    expect_identical(
      s$confirm(current, data, context, TRUE, p$proposal_id)$status,
      "no_pending_preview"
    )
  }
})

test_that("unknown context cannot produce an authorized proposal", {
  for (field in c("weight_state", "filter_state")) {
    s <- session()
    changed <- context
    changed[[field]] <- "unknown"

    r <- prepare(s, ctx = changed)

    expect_identical(r$status, "context_unverified")
    expect_false(r$write_authorized)
    expect_false(s$has_pending())
  }
})

test_that("active weights remain an explicit execution blocker", {
  s <- session()

  changed <- context
  changed$weight_state <- "active"
  changed$weights <- c(1, 2, 1, 3)

  r <- prepare(s, ctx = changed)

  expect_identical(r$status, "preview_ready")

  expect_true(
    "active_weights_unsupported" %in%
      r$execution_blockers
  )

  expect_false(r$fit_authorized)

  c <- s$confirm(current, data, changed, TRUE, r$proposal_id)

  expect_identical(c$status, "ready_to_submit")
  expect_false(c$fit_authorized)
  expect_false(c$output_authorized)
})

test_that("unresolved declarations can still be repaired structurally", {
  s <- session()

  changed <- bindings
  changed[[2L]]$name <- "missing"

  r <- prepare(s, b = changed)

  expect_identical(r$status, "preview_ready")

  expect_true(
    "unresolved_specification" %in%
      r$execution_blockers
  )

  expect_false(r$fit_authorized)
})

test_that("new preview attempts invalidate older proposals", {
  s <- session()
  p <- prepare(s)

  r <- prepare(s, m = NULL)

  expect_false(s$has_pending())
  expect_false(isTRUE(r$write_authorized))

  expect_identical(
    s$confirm(current, data, context, TRUE, p$proposal_id)$status,
    "no_pending_preview"
  )
})

test_that("independent sessions do not share pending proposals", {
  a <- session()
  b <- session()

  prepare(a)
  p <- prepare(b)

  a$cancel()

  expect_false(a$has_pending())
  expect_true(b$has_pending())

  expect_identical(
    b$confirm(current, data, context, TRUE, p$proposal_id)$status,
    "ready_to_submit"
  )
})

test_that("a stale confirmation cannot accept a newer proposal", {
  s <- session()

  a <- prepare(s)

  alternative <- .saraRegressionSpecTransitionRemove(
    model, "8", "op2", "remove X request"
  )$model

  b <- prepare(s, m = alternative)

  expect_identical(a$status, "preview_ready")
  expect_identical(b$status, "preview_ready")

  expect_false(identical(
    a$proposal_id, b$proposal_id
  ))

  r <- s$confirm(
    current, data, context, TRUE, a$proposal_id
  )

  expect_identical(r$status, "proposal_mismatch")
  expect_false(r$write_authorized)
  expect_null(r$declaration)
  expect_true(s$has_pending())

  r <- s$confirm(
    current, data, context, TRUE, b$proposal_id
  )

  expect_identical(r$status, "ready_to_submit")
  expect_identical(r$declaration, b$preview$candidate)
  expect_false(s$has_pending())
})

test_that("proposal IDs cannot be exchanged between sessions", {
  a <- session()
  b <- session()

  pa <- prepare(a)
  pb <- prepare(b)

  r <- b$confirm(
    current, data, context, TRUE, pa$proposal_id
  )

  expect_identical(r$status, "proposal_mismatch")
  expect_false(r$write_authorized)
  expect_true(b$has_pending())

  r <- b$confirm(
    current, data, context, TRUE, pb$proposal_id
  )

  expect_identical(r$status, "ready_to_submit")
})

test_that("confirmation requires the original proposal identifier", {
  s <- session()
  p <- prepare(s)

  r <- s$confirm(current, data, context, TRUE)

  expect_identical(r$status, "proposal_mismatch")
  expect_false(r$write_authorized)
  expect_true(s$has_pending())

  r <- s$confirm(
    current, data, context, TRUE, p$proposal_id
  )

  expect_identical(r$status, "ready_to_submit")
})

test_that("the low-level validator does not authorize submission", {
  s <- session()
  p <- prepare(s)

  r <- .saraRegressionSpecTransitionConfirm(
    p$preview, current, context, TRUE
  )

  expect_identical(r$status, "validated_preview")
  expect_false(r$write_authorized)
  expect_null(r$declaration)
})
