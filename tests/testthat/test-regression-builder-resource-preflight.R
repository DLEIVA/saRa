sys.source(
  testthat::test_path(
    "fixtures", "regression-spec", "model-fixture.R"
  ),
  envir = environment()
)

preflight <- .saraRegressionBuilderPreflight

make_interaction <- function(k, degree) {

  roots <- list()
  extra <- list()

  add_root <- function(kind, ...) {

    id <- as.character(length(roots) + 1L)

    roots[[length(roots) + 1L]] <<-
      c(list(kind = kind, id = id), list(...))

    id
  }

  add_extra <- function(...) {
    extra[[length(extra) + 1L]] <<- list(...)
  }

  response <- add_root(
    "variable", label = "Y", role = "response"
  )

  variables <- vapply(seq_len(k), function(i) {
    add_root(
      "variable",
      label = paste0("X", i),
      role = "covariate"
    )
  }, "")

  block <- add_root(
    "block", position = 1L, label = "Block 1"
  )

  terms <- vapply(variables, function(variable) {

    term <- add_root(
      "term", family = "ordinary"
    )

    add_extra(
      kind = "operand", owner = term,
      position = 1L, target = variable
    )

    add_extra(
      kind = "integer_parameter",
      owner = term, position = 1L,
      key = "degree",
      value = as.integer(degree)
    )

    term
  }, "")

  interaction <- add_root(
    "term", family = "interaction"
  )

  for (i in seq_along(terms))
    add_extra(
      kind = "operand",
      owner = interaction,
      position = i,
      target = terms[[i]]
    )

  request <- add_root(
    "request",
    block = block,
    term = interaction,
    position = 1L,
    origin = "test"
  )

  header <- list(
    kind = "header", version = 1L,
    scope = "resources", origin = "test",
    revision = "1",
    counter = as.character(length(roots)),
    last_operation = "op1",
    intercept = TRUE,
    hierarchy = "strong"
  )

  operation <- list(
    kind = "operation",
    operation = "op1",
    prior = "0", revision = "1",
    action = "structure",
    intent = "create resource fixture"
  )

  events <- lapply(
    seq_along(roots), function(i) {
      list(
        kind = "event", operation = "op1",
        position = i,
        target = as.character(i),
        change = "create"
      )
    }
  )

  checked <- .saraRegressionSpecValidate(
    c(
      list(header), roots, extra,
      list(operation), events
    )
  )

  if (is.null(checked$model)) {
    print(checked)
    stop("Invalid resource fixture")
  }

  checked$model
}

test_that("T55 is counted from a real structural model", {
  m <- make_interaction(3L, 3L)

  r <- preflight(
    m, list(), 1000, 1e9
  )

  expect_identical(r$status, "planned")
  expect_identical(r$stage, "exact_dimensions")

  expect_equal(
    r$upper_blocks[[1L]]$columns, 64
  )

  expect_equal(
    r$exact$blocks[[1L]]$columns, 64
  )

  expect_equal(
    r$exact$blocks[[1L]]$matrix_bytes,
    512000
  )

  expect_length(r$expansion$components, 63L)

  expect_true(r$expansion_materialized)
  expect_false(r$matrix_allocated)
  expect_false(r$fit_authorized)
})

test_that("T56 is blocked before structural expansion", {
  m <- make_interaction(6L, 8L)

  r <- preflight(
    m, list(), 10000, 1e8
  )

  expect_identical(r$status, "resource_limit")
  expect_identical(r$stage, "pre_expansion")

  expect_equal(
    r$upper_blocks[[1L]]$columns,
    531441
  )

  expect_equal(
    r$upper_blocks[[1L]]$matrix_bytes,
    42515280000
  )

  expect_true(r$exact_bound)
  expect_false(r$expansion_materialized)
  expect_true("expansion" %in% names(r))
  expect_null(r[["expansion"]])
  expect_false(r$matrix_allocated)
  expect_false(r$fit_authorized)
})

test_that("preflight protects dimensions above integer capacity", {
  m <- make_interaction(10L, 9L)

  r <- preflight(
    m, list(), 1, 1e15,
    include_qr = FALSE
  )

  expect_identical(r$status, "resource_limit")
  expect_identical(r$stage, "pre_expansion")

  expect_equal(
    r$upper_blocks[[1L]]$columns, 1e10
  )

  expect_false(r$expansion_materialized)
})

test_that("overlapping marginal terms are deduplicated exactly", {
  r <- preflight(
    model, list("3" = 2),
    100, 1e8
  )

  expect_identical(r$status, "planned")

  expect_gt(
    r$upper_blocks[[1L]]$columns,
    r$exact$blocks[[1L]]$columns
  )

  expect_equal(
    r$exact$blocks[[1L]]$columns, 4
  )

  expect_equal(
    r$exact$blocks[[1L]]$matrix_bytes, 3200
  )
})

test_that("upper bound alone does not reject redundant designs", {
  full <- preflight(
    model, list("3" = 2),
    100, 1e8
  )

  budget <- full$exact$aggregate_bytes

  expect_gt(
    full$aggregate_upper_bytes,
    budget
  )

  r <- preflight(
    model, list("3" = 2),
    100, budget
  )

  expect_identical(r$status, "planned")
  expect_true(r$upper_budget_exceeded)
  expect_true(r$expansion_materialized)
  expect_false(r$matrix_allocated)
})

test_that("exact budget still blocks after deduplication", {
  full <- preflight(
    model, list("3" = 2),
    100, 1e8
  )

  r <- preflight(
    model, list("3" = 2),
    100, full$exact$aggregate_bytes - 1
  )

  expect_identical(r$status, "resource_limit")
  expect_identical(r$stage, "exact_dimensions")
  expect_false(r$matrix_allocated)
})

test_that("structural expansion budgets remain effective", {
  r <- preflight(
    make_interaction(3L, 3L),
    list(), 100, 1e9,
    expansion_budget = 1L
  )

  expect_identical(r$status, "resource_limit")
  expect_identical(r$stage, "structural_expansion")
  expect_false(r$expansion_materialized)
  expect_false(r$matrix_allocated)
})

test_that("preflight is deterministic", {
  a <- preflight(
    model, list("3" = 2), 100, 1e8
  )

  b <- preflight(
    model, list("3" = 2), 100, 1e8
  )

  expect_identical(a, b)
})
