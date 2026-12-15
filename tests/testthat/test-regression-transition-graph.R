sys.source(
  testthat::test_path(
    "fixtures", "regression-spec", "model-fixture.R"
  ),
  envir = environment()
)

remove <- .saraRegressionSpecTransitionRemove
reorder <- .saraRegressionSpecTransitionReorder
expand <- .saraRegressionExpansionBlocks
transition <- .saraRegressionSpecTransition

records <- function(m) {
  .saraRegressionSpecTransitionRecords(
    .saraRegressionSpecValidate(m)
  )
}

test_that("removing explicit requests preserves automatic dependencies", {
  a <- expand(model)

  r <- remove(
    model, c("8", "9"),
    "op2", "remove main effects"
  )

  expect_identical(r$status, "transition_ready")
  expect_setequal(r$changes$retired, c("8", "9"))
  expect_identical(r$graph$requests[["4"]], "10")

  b <- expand(r$model)

  expect_identical(b$status, "expanded")
  expect_setequal(names(a$components), names(b$components))
  expect_length(b$requests[["10"]]$automatic, 2L)
  expect_length(b$components, 3L)
  expect_false(r$write_authorized)
})

test_that("removing a request does not delete its library term", {
  r <- remove(model, "10", "op2", "remove interaction")

  expect_identical(r$status, "transition_ready")
  expect_identical(r$changes$retired, "10")
  expect_true("7" %in% r$graph$active)
  expect_length(expand(r$model)$components, 2L)
})

test_that("dependent entities block retirement by default", {
  before <- model

  r <- remove(model, "5", "op2", "remove X term")

  expect_identical(r$status, "dependents_present")
  expect_setequal(r$dependents, c("7", "8", "10"))
  expect_null(r$model)
  expect_false(r$write_authorized)
  expect_identical(model, before)
})

test_that("explicit cascade follows transitive dependencies", {
  r <- remove(
    model, "2", "op2", "remove X",
    policy = "cascade"
  )

  expect_identical(r$status, "transition_ready")

  expect_setequal(
    r$changes$retired,
    c("2", "5", "7", "8", "10")
  )

  expect_setequal(
    r$removal$dependent,
    c("5", "7", "8", "10")
  )

  expect_identical(r$graph$requests[["4"]], "9")
  expect_true("6" %in% r$graph$active)
  expect_length(expand(r$model)$components, 1L)
  expect_identical(expand(r$model)$predictor_variables, "3")

  expect_identical(r$model[[1L]]$counter, "10")
})

test_that("removal renumbers positions but keeps surviving IDs", {
  r <- remove(model, "8", "op2", "remove first")

  expect_identical(r$status, "transition_ready")
  expect_identical(r$graph$requests[["4"]], c("9", "10"))
  expect_setequal(r$changes$updated, c("9", "10"))

  requests <- Filter(function(row) {
    row$kind == "request" &&
      row$id %in% c("9", "10")
  }, r$model)

  expect_identical(
    vapply(requests, function(row) row$position, 0L),
    1:2
  )
})

test_that("empty blocks are preserved after removing requests", {
  r <- remove(
    model, c("8", "9", "10"),
    "op2", "clear block"
  )

  expect_identical(r$status, "transition_ready")
  expect_identical(r$graph$blocks, "4")

  b <- expand(r$model)

  expect_true(b$blocks[["4"]]$empty)
  expect_length(b$components, 0L)
  expect_identical(b$required_variables, "1")
})

test_that("explicit block retirement differs from clearing a block", {
  a <- remove(model, "4", "op2", "delete block")

  expect_identical(a$status, "dependents_present")
  expect_setequal(a$dependents, c("8", "9", "10"))

  b <- remove(
    model, "4", "op2", "delete block",
    policy = "cascade"
  )

  expect_identical(b$status, "transition_ready")
  expect_length(b$graph$blocks, 0L)
  expect_setequal(b$changes$retired, c("4", "8", "9", "10"))
  expect_true(all(c("5", "6", "7") %in% b$graph$active))
})

# Construct a model with a second block and a
# separate interaction request using real transitions.

two_blocks <- function() {
  rows <- Filter(function(row) {
    !identical(row$id, "10")
  }, records(model))

  rows <- c(rows, list(
    list(kind = "block", id = "11",
         position = 2L, label = "Interaction"),
    list(kind = "request", id = "12",
         block = "11", term = "7",
         position = 1L, origin = "test")
  ))

  r <- transition(model, rows, "op2", "two blocks")

  stopifnot(identical(r$status, "transition_ready"))
  r$model
}

test_that("block reordering reconstructs effective prefixes", {
  m <- two_blocks()
  a <- expand(m)

  r <- reorder(m, c("11", "4"), "op3", "swap blocks")

  expect_identical(r$status, "transition_ready")
  expect_identical(r$graph$blocks, c("11", "4"))
  expect_setequal(r$changes$updated, c("4", "11"))
  expect_length(r$changes$created, 0L)
  expect_length(r$changes$retired, 0L)

  b <- expand(r$model)

  expect_length(a$blocks[["4"]]$prefix, 2L)
  expect_length(a$blocks[["11"]]$added, 1L)

  expect_length(b$blocks[["11"]]$prefix, 3L)
  expect_true(b$blocks[["4"]]$unchanged)
  expect_setequal(names(a$components), names(b$components))

  expect_identical(r$model[[1L]]$counter, "12")
  expect_identical(r$model[[1L]]$revision, "3")
})

test_that("block removal preserves surviving block identity", {
  m <- two_blocks()

  r <- remove(
    m, "4", "op3", "delete first block",
    policy = "cascade"
  )

  expect_identical(r$status, "transition_ready")
  expect_identical(r$graph$blocks, "11")
  expect_identical(r$changes$updated, "11")

  b <- expand(r$model)

  expect_length(b$components, 3L)
  expect_length(b$requests[["12"]]$automatic, 2L)
})

test_that("invalid graph operations are blocked", {
  expect_identical(
    remove(model, "999", "op2", "unknown")$code,
    "invalid_removal_targets"
  )

  expect_identical(
    remove(model, "8", "op2", "unknown",
           policy = "unknown")$code,
    "invalid_removal_policy"
  )

  m <- two_blocks()

  for (ids in list("4", c("4", "4"), c("4", "999"))) {
    expect_identical(
      reorder(m, ids, "op3", "invalid")$code,
      "invalid_block_permutation"
    )
  }

  expect_identical(
    reorder(m, c("4", "11"), "op3", "unchanged")$status,
    "unchanged"
  )
})

move <- .saraRegressionSpecTransitionMove

test_that("requests can be reordered without replacing IDs", {
  r <- move(
    model, "10", "4", 1L,
    "op2", "move interaction first"
  )

  expect_identical(r$status, "transition_ready")
  expect_identical(
    r$graph$requests[["4"]], c("10", "8", "9")
  )

  expect_false(r$movement$replaced)
  expect_length(r$changes$created, 0L)
  expect_length(r$changes$retired, 0L)
  expect_setequal(r$changes$updated, c("8", "9", "10"))

  a <- expand(r$model)

  expect_length(a$components, 3L)
  expect_true(a$requests[["8"]]$fully_redundant)
  expect_true(a$requests[["9"]]$fully_redundant)
})

test_that("moving to a newer block replaces only the request", {
  m <- two_blocks()

  r <- move(
    m, "8", "11", 1L,
    "op3", "move X to later block"
  )

  expect_identical(r$status, "transition_ready")
  expect_true(r$movement$replaced)
  expect_identical(r$movement$original, "8")
  expect_identical(r$movement$effective, "13")

  expect_identical(r$changes$created, "13")
  expect_identical(r$changes$retired, "8")
  expect_identical(r$graph$requests[["4"]], "9")
  expect_identical(
    r$graph$requests[["11"]], c("13", "12")
  )

  expect_identical(r$model[[1L]]$counter, "13")
  expect_identical(r$graph$blocks, c("4", "11"))

  a <- expand(r$model)

  expect_identical(a$requests[["13"]]$term, "5")
  expect_length(a$components, 3L)
})

test_that("moving to an older block preserves request identity", {
  m <- two_blocks()

  r <- move(
    m, "12", "4", 2L,
    "op3", "move interaction earlier"
  )

  expect_identical(r$status, "transition_ready")
  expect_false(r$movement$replaced)

  expect_identical(
    r$graph$requests[["4"]], c("8", "12", "9")
  )

  expect_length(r$graph$requests[["11"]], 0L)
  expect_length(r$changes$created, 0L)
  expect_length(r$changes$retired, 0L)

  expect_identical(r$model[[1L]]$counter, "12")
  expect_true(expand(r$model)$blocks[["11"]]$empty)
})

test_that("restricted hierarchy permits deliberate omission", {
  r <- remove(
    model, c("8", "9"),
    "op2", "remove explicit main effects"
  )

  expect_length(expand(r$model)$components, 3L)

  s <- transition(
    r$model, records(r$model),
    "op3", "explicit restricted hierarchy",
    hierarchy = "restricted"
  )

  expect_identical(s$status, "transition_ready")

  b <- expand(s$model)

  expect_length(b$components, 1L)
  expect_length(b$requests[["10"]]$automatic, 0L)
  expect_true(
    "restricted_hierarchy" %in% b$warnings
  )

  expect_true(all(c("5", "6", "7") %in% s$graph$active))

  expect_false(s$write_authorized)
})

test_that("invalid moves do not produce candidates", {
  expect_identical(
    move(model, "999", "4", 1L,
         "op2", "invalid")$code,
    "invalid_move_request"
  )

  expect_identical(
    move(model, "8", "999", 1L,
         "op2", "invalid")$code,
    "invalid_move_block"
  )

  for (p in list(0L, 4L, 1.5, NA_integer_)) {
    expect_identical(
      move(model, "8", "4", p,
           "op2", "invalid")$code,
      "invalid_move_position"
    )
  }

  expect_identical(
    move(model, "8", "4", 1L,
         "op2", "no-op")$status,
    "unchanged"
  )
})

test_that("request replacement provenance survives transport", {
  m <- two_blocks()

  r <- move(
    m, "8", "11", 1L,
    "op3", "move X to later block"
  )

  expect_identical(r$status, "transition_ready")

  encoded <- .saraRegressionSpecDeclarationEncode(
    r$model, bindings
  )

  expect_identical(encoded$status, "declared")

  decoded <- .saraRegressionSpecDeclarationDecode(
    encoded$declaration
  )

  expect_identical(decoded$model, r$model)
  expect_true("8" %in% decoded$graph$retired)
  expect_true("13" %in% decoded$graph$active)

  receipt <- .saraRegressionSpecReceipt(
    decoded$model, "test", "op3",
    "move X to later block"
  )

  expect_identical(receipt$status, "recorded")

  expect_identical(
    receipt$operation$reason,
    paste0(
      "move:v1;request=8;effective=13",
      ";from=4;to=11;position=1"
    )
  )

  retired <- Filter(function(e) {
    e$change == "retire"
  }, receipt$events)

  created <- Filter(function(e) {
    e$change == "create"
  }, receipt$events)

  expect_length(retired, 1L)
  expect_length(created, 1L)
  expect_identical(retired[[1L]]$target, "8")
  expect_identical(created[[1L]]$target, "13")
})
