plan <- .saraRegressionBuilderResourcePlan
interaction_plan <- .saraRegressionBuilderInteractionPlan
product <- .saraRegressionBuilderProduct

test_that("T55 dimensions are calculated without allocation", {
  r <- interaction_plan(
    rep(3, 3), 1000, 1e9
  )

  expect_identical(r$status, "planned")
  expect_equal(r$predictor_columns, 63)
  expect_equal(r$columns, 64)
  expect_equal(r$matrix_bytes, 512000)
  expect_false(r$matrix_allocated)
  expect_false(r$fit_authorized)
  expect_gt(r$estimated_bytes, r$matrix_bytes)
})

test_that("T56 is blocked before Cartesian or matrix allocation", {
  r <- interaction_plan(
    rep(8, 6), 10000, 1e8
  )

  expect_identical(r$status, "resource_limit")
  expect_equal(r$columns, 531441)
  expect_equal(r$matrix_bytes, 42515280000)

  expect_true(
    "resource_byte_budget_exceeded" %in%
      r$blockers
  )

  expect_false(r$matrix_allocated)
  expect_false(r$fit_authorized)
})

test_that("dimensions beyond integer capacity are blocked", {
  r <- interaction_plan(
    rep(9, 10), 1, 1e15,
    include_qr = FALSE
  )

  expect_equal(r$columns, 1e10)
  expect_identical(r$status, "resource_limit")

  expect_true(
    "matrix_dimension_capacity" %in% r$blockers
  )

  expect_false(r$matrix_allocated)
})

test_that("arithmetic overflow is detected without integer coercion", {
  r <- interaction_plan(
    rep(100, 10), 1, 1e12
  )

  expect_identical(r$status, "resource_limit")
  expect_identical(
    r$code, "resource_arithmetic_capacity"
  )
})

test_that("restricted hierarchy counts the complete intrinsic product", {
  r <- interaction_plan(
    c(2, 3), 100, 1e8,
    hierarchy = "restricted"
  )

  expect_equal(r$predictor_columns, 6)
  expect_equal(r$columns, 7)
  expect_equal(r$matrix_bytes, 5600)
})

test_that("strong hierarchy includes all required subsets", {
  r <- interaction_plan(
    c(2, 3), 100, 1e8
  )

  expect_equal(r$predictor_columns, 11)
  expect_equal(r$columns, 12)
  expect_equal(r$matrix_bytes, 9600)
})

test_that("functional basis and factor widths multiply", {
  r <- interaction_plan(
    c(4, 2), 36, 1e8
  )

  expect_equal(r$predictor_columns, 14)
  expect_equal(r$columns, 15)
  expect_equal(r$matrix_bytes, 4320)
})

test_that("intercept inclusion is explicit", {
  a <- interaction_plan(
    c(2, 3), 100, 1e8,
    intercept = TRUE
  )

  b <- interaction_plan(
    c(2, 3), 100, 1e8,
    intercept = FALSE
  )

  expect_equal(a$columns - b$columns, 1)
  expect_equal(a$matrix_bytes - b$matrix_bytes, 800)
})

test_that("resource planning does not reject p greater than n", {
  for (p in c(3, 4, 20)) {
    r <- plan(3, p, 1e8)

    expect_identical(r$status, "planned")
    expect_equal(r$columns, p)
    expect_false(r$fit_authorized)
  }
})

test_that("zero dimensions remain valid planning quantities", {
  a <- plan(0, 10, 1e8)
  b <- plan(10, 0, 1e8)

  expect_equal(a$matrix_bytes, 0)
  expect_equal(b$matrix_bytes, 0)
  expect_identical(a$status, "planned")
  expect_identical(b$status, "planned")
})

test_that("memory terms are reported separately", {
  r <- plan(
    100, 10, 1e8,
    matrix_copies = 3L,
    include_qr = TRUE,
    include_covariance = TRUE
  )

  expect_equal(r$matrix_bytes, 8000)
  expect_equal(r$copies_bytes, 16000)
  expect_equal(r$qr_bytes, 8800)
  expect_equal(r$covariance_bytes, 800)
  expect_equal(r$estimated_bytes, 33600)
})

test_that("budget comparisons include an exact boundary", {
  r <- plan(
    100, 10, 8000,
    matrix_copies = 1L,
    include_qr = FALSE
  )

  expect_identical(r$status, "planned")

  r <- plan(
    100, 10, 7999,
    matrix_copies = 1L,
    include_qr = FALSE
  )

  expect_identical(r$status, "resource_limit")
})

test_that("invalid inputs do not produce resource plans", {
  for (bad in list(
      NA_real_, Inf, -1, 1.5,
      c(1, 2), "10", NULL)) {

    r <- plan(bad, 10, 1e8)

    expect_identical(r$code, "invalid_resource_count")
    expect_false(isTRUE(r$fit_authorized))
  }

  expect_identical(
    plan(10, 10, 0)$code,
    "invalid_resource_budget"
  )

  expect_identical(
    interaction_plan(c(2, 0), 10, 1e8)$code,
    "invalid_interaction_widths"
  )
})

test_that("checked products preserve representable counts", {
  expect_equal(product(c(9, 9, 9, 9, 9, 9)), 531441)
  expect_equal(product(c(1e8, 1e5)), 1e13)
  expect_equal(product(c(0, 1e8)), 0)
  expect_equal(product(numeric()), 1)
})
