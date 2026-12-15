sys.source(
  testthat::test_path(
    "fixtures", "regression-spec", "model-fixture.R"
  ),
  envir = environment()
)

width <- .saraRegressionBuilderAtomWidth
plan <- .saraRegressionBuilderBlockPlan
expand <- .saraRegressionExpansionBlocks

atom <- function(family, parameters = list(),
                 variable = "2") {
  list(
    family = family,
    variable = variable,
    parameters = parameters
  )
}

test_that("ordinary and orthogonal widths are distinct", {
  expect_equal(
    width(atom("power"), list()), 1
  )

  expect_equal(
    width(
      atom("orthogonal", list(degree = 3L)),
      list()
    ), 3
  )
})

test_that("dummy dimensions preserve declared levels", {
  a <- atom("factor", variable = "3")

  expect_equal(width(a, list("3" = 3)), 2)
  expect_equal(width(a, list("3" = 2)), 1)
  expect_equal(width(a, list("3" = 1)), 0)
})

test_that("automatic spline dimensions follow requested df", {
  for (family in c("natural_spline", "b_spline")) {

    a <- atom(
      family,
      list(mode = "automatic", df = 4L)
    )

    expect_equal(width(a, list()), 4)
  }
})

test_that("manual spline dimensions reproduce T46", {
  p <- list(
    mode = "manual",
    knot = c(-0.4, 0.4),
    lower = -1,
    upper = 1
  )

  expect_equal(
    width(atom("natural_spline", p), list()), 3
  )

  expect_equal(
    width(atom("b_spline", p), list()), 5
  )

  p$basis_intercept <- TRUE

  expect_equal(
    width(atom("natural_spline", p), list()), 4
  )

  expect_equal(
    width(atom("b_spline", p), list()), 6
  )
})

test_that("invalid spline df is not silently increased", {
  a <- atom(
    "b_spline",
    list(mode = "automatic", df = 2L)
  )

  r <- .saraRegressionSpecResult(
    width(a, list())
  )

  expect_identical(
    r$code, "insufficient_spline_df"
  )
})

test_that("resource plans consume real expansion identities", {
  e <- expand(model)

  r <- plan(
    e, list("3" = 2), 100, 1e8
  )

  expect_identical(r$status, "planned")
  expect_length(r$component_widths, 3L)
  expect_true(all(r$component_widths == 1))

  expect_equal(r$blocks[["4"]]$columns, 4)
  expect_equal(
    r$blocks[["4"]]$matrix_bytes, 3200
  )

  expect_false(r$matrix_allocated)
  expect_false(r$fit_authorized)
})

test_that("factor interaction dimensions follow declared cardinality", {
  r <- plan(
    expand(model),
    list("3" = 3), 100, 1e8
  )

  expect_equal(sum(r$component_widths), 5)
  expect_equal(r$blocks[["4"]]$columns, 6)

  expect_equal(
    r$blocks[["4"]]$matrix_bytes, 4800
  )
})

test_that("missing factor dimensions block planning", {
  r <- plan(
    expand(model), list(), 100, 1e8
  )

  expect_identical(
    r$code, "missing_factor_dimension"
  )

  expect_false(isTRUE(r$fit_authorized))
})

test_that("component identities are not recounted per request", {
  e <- expand(model)

  expect_true(any(vapply(
    e$components,
    function(x) length(x$provenance) > 1L,
    FALSE
  )))

  r <- plan(
    e, list("3" = 2), 100, 1e8
  )

  expect_equal(sum(r$component_widths), 3)
  expect_equal(r$blocks[["4"]]$columns, 4)
})

test_that("accumulated blocks have distinct memory plans", {
  e <- expand(model)

  # Synthetic expansion for a two-block memory test.
  first <- e$blocks[["4"]]

  first$prefix <- first$prefix[1L]

  e$blocks <- list(
    "4" = first,
    "11" = e$blocks[["4"]]
  )

  r <- plan(
    e, list("3" = 2), 100, 1e8
  )

  expect_equal(r$blocks[["4"]]$columns, 2)
  expect_equal(r$blocks[["11"]]$columns, 4)

  costs <- vapply(
    r$blocks, function(x) x$estimated_bytes, 0
  )

  expect_equal(r$aggregate_bytes, sum(costs))
  expect_equal(r$largest_model_bytes, max(costs))

  limited <- plan(
    e, list("3" = 2), 100, max(costs)
  )

  expect_identical(
    limited$status, "resource_limit"
  )

  expect_true(
    "aggregate_resource_budget_exceeded" %in%
      limited$blockers
  )
})

test_that("numeric plans respect the intercept setting", {
  e <- expand(model)

  a <- plan(e, list("3" = 2), 100, 1e8)

  e$intercept <- FALSE

  b <- plan(e, list("3" = 2), 100, 1e8)

  expect_equal(
    a$blocks[["4"]]$columns -
      b$blocks[["4"]]$columns, 1
  )
})

test_that("insufficient memory blocks expanded models", {
  r <- plan(
    expand(model),
    list("3" = 2), 100, 1000
  )

  expect_identical(r$status, "resource_limit")
  expect_false(r$matrix_allocated)
  expect_false(r$fit_authorized)
})
