sys.source(
  testthat::test_path(
    "fixtures", "regression-spec", "model-fixture.R"
  ),
  envir = environment()
)

recover <- .saraRegressionSpecTransitionRecovery
remove <- .saraRegressionSpecTransitionRemove
expand <- .saraRegressionExpansionBlocks

declare <- function(m, b = bindings) {
  .saraRegressionSpecDeclarationEncode(
    m, b
  )$declaration
}

original <- declare(model)

test_that("recovery restores retired requests with fresh IDs", {
  deleted <- remove(
    model, "10", "op2", "remove interaction"
  )

  current <- declare(deleted$model)

  r <- recover(current, original, "op3")

  expect_identical(r$status, "transition_ready")
  expect_identical(r$model[[1L]]$revision, "3")
  expect_identical(r$model[[1L]]$counter, "11")

  expect_identical(r$changes$created, "11")
  expect_true("10" %in% r$graph$retired)
  expect_false("10" %in% r$graph$active)

  expect_identical(
    r$graph$requests[["4"]], c("8", "9", "11")
  )

  expect_identical(
    r$recovery$replacements,
    c("10" = "11")
  )

  expect_setequal(
    names(expand(r$model)$components),
    names(expand(model)$components)
  )

  expect_false(r$write_authorized)
  expect_identical(r$bindings, bindings)
})

test_that("recovery remaps transitive dependencies", {
  deleted <- remove(
    model, "2", "op2", "remove X",
    policy = "cascade"
  )

  remaining <- Filter(function(row) {
    row$variable != "2"
  }, bindings)

  current <- declare(deleted$model, remaining)

  r <- recover(current, original, "op3")

  expect_identical(r$status, "transition_ready")

  expected <- c(
    "2" = "11",
    "5" = "12",
    "7" = "13",
    "8" = "14",
    "10" = "15"
  )

  expect_identical(
    r$recovery$replacements, expected
  )

  expect_setequal(
    r$graph$retired,
    c("2", "5", "7", "8", "10")
  )

  expect_identical(
    r$graph$dependencies[["12"]], "11"
  )

  expect_setequal(
    r$graph$dependencies[["13"]],
    c("12", "6")
  )

  expect_identical(
    r$graph$requests[["4"]],
    c("14", "9", "15")
  )

  expect_length(expand(r$model)$components, 3L)

  expect_true(any(vapply(
    r$bindings, function(row) {
      identical(row$variable, "11") &&
        identical(row$name, "X")
    }, FALSE
  )))

  expect_false(r$write_authorized)

  encoded <- declare(r$model, r$bindings)

  expect_false(is.null(encoded))
})

test_that("recovery preserves later history and counters", {
  deleted <- remove(
    model, "10", "op2", "remove interaction"
  )

  r <- recover(
    declare(deleted$model), original, "op3"
  )

  receipt <- .saraRegressionSpecReceipt(
    r$model, "test", "op2", "remove interaction"
  )

  expect_identical(receipt$status, "recorded")
  expect_identical(receipt$events[[1L]]$target, "10")
  expect_identical(receipt$events[[1L]]$change, "retire")

  restored <- .saraRegressionSpecReceipt(
    r$model, "test", "op3",
    "restore structural declaration"
  )

  expect_identical(restored$status, "recorded")

  expect_identical(
    restored$operation$reason,
    "restore:v1;revision=1;replacements=10:11"
  )

  decoded <- .saraRegressionSpecDeclarationDecode(
    declare(r$model, r$bindings)
  )

  expect_identical(decoded$model, r$model)
})

test_that("settings recovery generates a new revision", {
  checked <- .saraRegressionSpecValidate(model)

  changed <- .saraRegressionSpecTransition(
    model,
    .saraRegressionSpecTransitionRecords(checked),
    "op2", "change settings",
    intercept = FALSE,
    hierarchy = "restricted"
  )

  r <- recover(
    declare(changed$model), original, "op3"
  )

  expect_identical(r$status, "transition_ready")
  expect_identical(r$model[[1L]]$revision, "3")
  expect_identical(r$model[[1L]]$counter, "10")
  expect_true(r$model[[1L]]$intercept)
  expect_identical(r$model[[1L]]$hierarchy, "strong")

  expect_length(r$changes$created, 0L)
  expect_length(r$changes$retired, 0L)
})

test_that("future and divergent histories cannot be recovered", {
  deleted <- remove(
    model, "10", "op2", "remove interaction"
  )

  expect_identical(
    recover(
      original, declare(deleted$model), "op3"
    )$code,
    "future_recovery_revision"
  )

  divergent <- model

  for (i in seq_along(divergent)) {
    if (divergent[[i]]$kind == "operation")
      divergent[[i]]$intent <- "different history"
  }

  expect_identical(
    recover(
      declare(deleted$model),
      declare(divergent),
      "op3"
    )$code,
    "recovery_history_mismatch"
  )
})

test_that("recovery without changes creates no history", {
  r <- recover(original, original, "op2")

  expect_identical(r$status, "unchanged")
  expect_identical(r$model, model)
  expect_false(r$write_authorized)
})

test_that("binding-only recovery remains separate", {
  changed <- bindings
  changed[[2L]]$name <- "Z"

  r <- recover(
    declare(model, changed), original, "op2"
  )

  expect_identical(
    r$status, "binding_recovery_required"
  )

  expect_false(r$write_authorized)
})

test_that("structural recovery passes through the session gate", {
  deleted <- remove(
    model, "10", "op2", "remove interaction"
  )

  current <- declare(deleted$model)

  r <- recover(current, original, "op3")

  ctx <- list(
    evaluator = "test-evaluator-v1",
    row_ids = paste0("row-", seq_len(nrow(data))),
    filter_state = "inactive",
    filter_mask = NULL,
    weight_state = "inactive",
    weights = NULL
  )

  s <- .saraRegressionSpecTransitionSession()

  p <- s$prepare(
    current, r$model, r$bindings,
    data, ctx
  )

  expect_identical(p$status, "preview_ready")
  expect_false(p$write_authorized)

  c <- s$confirm(
    current, data, ctx,
    TRUE, p$proposal_id
  )

  expect_identical(c$status, "ready_to_submit")
  expect_false(c$committed)
  expect_false(c$fit_authorized)

  restored <- .saraRegressionSpecDeclarationDecode(
    c$declaration
  )

  expect_identical(restored$model, r$model)
})
