sys.source(
  testthat::test_path(
    "fixtures", "regression-spec", "model-fixture.R"
  ),
  envir = environment()
)

transition <- .saraRegressionSpecTransition

active_records <- function(m) {
  .saraRegressionSpecTransitionRecords(
    .saraRegressionSpecValidate(m)
  )
}

change_record <- function(rows, id, fields) {
  lapply(rows, function(row) {
    if (identical(row$id, id))
      for (field in names(fields))
        row[[field]] <- fields[[field]]
    row
  })
}

remove_records <- function(rows, ids) {
  owners <- .saraRegressionSpecTransitionOwner(rows)
  unname(rows[!owners %in% ids])
}

test_that("a no-op does not create history", {
  r <- transition(
    model, active_records(model), "op2", "no-op"
  )

  expect_identical(r$status, "unchanged")
  expect_identical(r$model, model)
  expect_false(r$write_authorized)
})

test_that("settings changes create an event-free revision", {
  before <- model

  r <- transition(
    model, active_records(model), "op2",
    "change settings",
    intercept = FALSE,
    hierarchy = "restricted"
  )

  expect_identical(r$status, "transition_ready")
  expect_identical(r$model[[1L]]$revision, "2")
  expect_identical(r$model[[1L]]$counter, "10")
  expect_false(r$model[[1L]]$intercept)
  expect_identical(r$model[[1L]]$hierarchy, "restricted")
  expect_true(r$changes$settings)
  expect_length(r$changes$created, 0L)
  expect_length(r$changes$updated, 0L)
  expect_length(r$changes$retired, 0L)
  expect_false(r$write_authorized)

  receipt <- .saraRegressionSpecReceipt(
    r$model, "test", "op2", "change settings"
  )

  expect_identical(receipt$status, "recorded")
  expect_identical(receipt$operation$action, "settings")
  expect_length(receipt$events, 0L)
  expect_identical(model, before)
})

test_that("creation generates monotonic IDs and ordered events", {
  rows <- c(active_records(model), list(
    list(kind = "block", id = "11",
         position = 2L, label = "New block"),
    list(kind = "request", id = "12",
         block = "11", term = "5",
         position = 1L, origin = "test")
  ))

  r <- transition(model, rows, "op2", "add block")

  expect_identical(r$status, "transition_ready")
  expect_identical(r$changes$created, c("11", "12"))
  expect_identical(r$model[[1L]]$counter, "12")
  expect_identical(r$model[[1L]]$revision, "2")
  expect_identical(r$graph$blocks, c("4", "11"))
  expect_identical(r$graph$requests[["11"]], "12")

  receipt <- .saraRegressionSpecReceipt(
    r$model, "test", "op2", "add block"
  )

  expect_identical(
    vapply(receipt$events, function(e) e$target, ""),
    c("11", "12")
  )

  expect_identical(
    vapply(receipt$events, function(e) e$change, ""),
    c("create", "create")
  )

  expect_false(r$write_authorized)
})

test_that("updates retain IDs and generate one event per entity", {
  rows <- change_record(
    active_records(model), "4",
    list(label = "Renamed")
  )

  rows <- change_record(
    rows, "2", list(label = "Predictor")
  )

  r <- transition(model, rows, "op2", "rename")

  expect_identical(r$status, "transition_ready")
  expect_setequal(r$changes$updated, c("2", "4"))
  expect_length(r$changes$created, 0L)
  expect_length(r$changes$retired, 0L)
  expect_identical(r$model[[1L]]$counter, "10")

  receipt <- .saraRegressionSpecReceipt(
    r$model, "test", "op2", "rename"
  )

  expect_length(receipt$events, 2L)
  expect_true(all(vapply(receipt$events, function(e) {
    e$change == "update"
  }, FALSE)))
})

test_that("retirement preserves records and never releases IDs", {
  rows <- remove_records(active_records(model), "10")

  r <- transition(model, rows, "op2", "retire request")

  expect_identical(r$status, "transition_ready")
  expect_identical(r$graph$retired, "10")
  expect_identical(r$changes$retired, "10")
  expect_identical(r$model[[1L]]$counter, "10")
  expect_identical(r$graph$requests[["4"]], c("8", "9"))

  old_request <- Filter(function(row) {
    identical(row$id, "10")
  }, model)

  retained <- Filter(function(row) {
    identical(row$id, "10")
  }, r$model)

  expect_identical(retained, old_request)

  reused <- transition(
    r$model,
    c(active_records(r$model), old_request),
    "op3", "reuse retired ID"
  )

  expect_identical(reused$code, "retired_identifier_reuse")

  next_rows <- c(active_records(r$model), list(
    list(kind = "request", id = "11",
         block = "4", term = "7",
         position = 3L, origin = "test")
  ))

  next_result <- transition(
    r$model, next_rows, "op3", "new request"
  )

  expect_identical(next_result$status, "transition_ready")
  expect_identical(next_result$graph$retired, "10")
  expect_identical(next_result$changes$created, "11")
  expect_identical(next_result$model[[1L]]$counter, "11")
  expect_identical(next_result$model[[1L]]$revision, "3")
})

test_that("retiring a required term fails without mutation", {
  before <- model

  rows <- remove_records(active_records(model), "7")

  r <- transition(model, rows, "op2", "retire dependency")

  expect_identical(r$code, "reference_lifecycle")
  expect_null(r$model)
  expect_false(isTRUE(r$write_authorized))
  expect_identical(model, before)
})

test_that("dependent records generate an owner update event", {
  rows <- active_records(model)

  for (i in seq_along(rows)) {
    if (identical(rows[[i]]$kind, "level") &&
        identical(rows[[i]]$owner, "3")) {
      rows[[i]]$value <- if (
        rows[[i]]$position == 1L
      ) "A" else "B"
    }
  }

  rows <- change_record(
    rows, "3", list(reference = "A")
  )

  r <- transition(
    model, rows, "op2", "change factor levels"
  )

  expect_identical(r$status, "transition_ready")
  expect_identical(r$changes$updated, "3")
  expect_length(r$changes$created, 0L)

  receipt <- .saraRegressionSpecReceipt(
    r$model, "test", "op2", "change factor levels"
  )

  expect_length(receipt$events, 1L)
  expect_identical(receipt$events[[1L]]$target, "3")
  expect_identical(receipt$events[[1L]]$change, "update")
})

test_that("gaps and duplicate allocations are rejected", {
  rows <- active_records(model)

  gap <- list(
    kind = "block", id = "12",
    position = 2L, label = "Gap"
  )

  r <- transition(
    model, c(rows, list(gap)), "op2", "invalid gap"
  )

  expect_identical(r$code, "nonsequential_allocation")

  gap$id <- "11"

  r <- transition(
    model, c(rows, list(gap, gap)), "op2", "duplicate"
  )

  expect_identical(r$code, "invalid_transition_identifiers")
  expect_null(r$model)
})

test_that("conceptual IDs cannot silently change meaning", {
  rows <- change_record(
    active_records(model), "2",
    list(role = "factor")
  )

  r <- transition(model, rows, "op2", "change role")

  expect_identical(r$code, "immutable_entity_field")

  rows <- change_record(
    active_records(model), "5",
    list(family = "ordinary")
  )

  r <- transition(model, rows, "op2", "change family")

  expect_identical(r$code, "immutable_entity_field")

  rows <- change_record(
    active_records(model), "8",
    list(term = "6")
  )

  r <- transition(model, rows, "op2", "change term")

  expect_identical(r$code, "immutable_entity_field")
})

test_that("history injection and duplicate operations are rejected", {
  rows <- active_records(model)

  op <- list(
    kind = "operation", operation = "fake",
    prior = "1", revision = "2",
    action = "settings", intent = "injection"
  )

  r <- transition(
    model, c(rows, list(op)), "op2", "inject"
  )

  expect_identical(r$code, "history_in_transition_records")

  r <- transition(model, rows, "op1", "duplicate")

  expect_identical(r$code, "duplicate_operation")
})

test_that("transition output is deterministic and transportable", {
  rows <- change_record(
    active_records(model), "4",
    list(label = "Renamed")
  )

  a <- transition(model, rows, "op2", "rename")
  b <- transition(model, rev(rows), "op2", "rename")

  expect_identical(a, b)

  encoded <- .saraRegressionSpecDeclarationEncode(
    a$model, bindings
  )

  expect_identical(encoded$status, "declared")

  decoded <- .saraRegressionSpecDeclarationDecode(
    encoded$declaration
  )

  expect_identical(decoded$model, a$model)
  expect_identical(decoded$graph, a$graph)
})

test_that("invalid bases and orphan records are rejected", {
  expect_identical(
    transition(NULL, list(), "op2", "invalid")$code,
    "invalid_model"
  )

  rows <- c(active_records(model), list(
    list(kind = "operand", owner = "999",
         position = 1L, target = "2")
  ))

  expect_identical(
    transition(model, rows, "op2", "orphan")$code,
    "orphan_transition_record"
  )
})
