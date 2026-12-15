fit <- .saraRegressionBuilderPowerFit
evaluate <- .saraRegressionBuilderPowerEvaluate

budget <- 1e8

test_that("T06 ordinary powers match direct calculations", {
  x <- seq(-1, 1, length.out = 36L)

  r <- fit(x, 3L, FALSE, budget)

  expect_identical(r$status, "basis_fitted")

  expect_equal(
    unname(r$matrix),
    unname(cbind(x, x^2, x^3))
  )

  expect_equal(r$basis$center, 0)
  expect_false(r$basis$centered)
  expect_true(all(r$row_valid))
  expect_false(r$fit_authorized)
})

test_that("T09 centered powers use the supplied sample mean", {
  x <- c(2, 4, 6, 8, 10)
  v <- x - mean(x)

  r <- fit(x, 3L, TRUE, budget)

  expect_identical(r$status, "basis_fitted")
  expect_equal(r$basis$center, 6)
  expect_true(r$basis$centered)

  expect_equal(
    unname(r$matrix),
    unname(cbind(v, v^2, v^3))
  )

  expect_equal(mean(r$matrix[, 1]), 0)
})

test_that("T10 ordinary powers preserve low-cardinality designs", {
  x <- rep(c(1, 2), 5)

  r <- fit(x, 3L, FALSE, budget)

  expect_identical(r$status, "basis_fitted")
  expect_equal(ncol(r$matrix), 3L)
  expect_true(all(r$row_valid))
  expect_equal(qr(cbind(1, r$matrix))$rank, 2L)
})

test_that("T41 ordinary degree four is not reduced by rank", {
  x <- rep(1:3, 4)

  r <- fit(x, 4L, FALSE, budget)

  expect_identical(r$status, "basis_fitted")

  expect_equal(
    unname(r$matrix),
    outer(x, 1:4, "^")
  )

  expect_equal(ncol(r$matrix), 4L)
  expect_equal(qr(cbind(1, r$matrix))$rank, 3L)
})

test_that("constant covariates preserve requested columns", {
  x <- rep(5, 6)

  a <- fit(x, 3L, FALSE, budget)
  b <- fit(x, 3L, TRUE, budget)

  expect_equal(a$matrix[, 1], rep(5, 6))
  expect_equal(a$matrix[, 2], rep(25, 6))
  expect_equal(a$matrix[, 3], rep(125, 6))

  expect_true(all(b$matrix == 0))
  expect_true(all(b$row_valid))
  expect_equal(ncol(b$matrix), 3L)
})

test_that("profile evaluation preserves fitted centering", {
  r <- fit(
    c(1, 2, 3, 4, 5),
    3L, TRUE, budget
  )

  newx <- c(10, 20, 30)
  v <- newx - 3

  p <- evaluate(r$basis, newx, budget)

  expect_identical(p$status, "evaluated")
  expect_identical(p$basis, r$basis)

  expect_equal(
    unname(p$matrix),
    unname(cbind(v, v^2, v^3))
  )

  expect_equal(p$basis$center, 3)
})

test_that("T32 overflow is an individual transformation failure", {
  r <- fit(
    c(1e200, 2, 3),
    2L, FALSE, budget
  )

  expect_identical(r$status, "basis_fitted")

  expect_identical(
    r$row_valid,
    c(FALSE, TRUE, TRUE)
  )

  expect_identical(
    r$reasons,
    c("invalid_transform", "valid", "valid")
  )

  expect_true(all(r$input_valid))
  expect_equal(unname(r$matrix[1, 1]), 1e200)
  expect_true(is.na(r$matrix[1, 2]))
  expect_equal(r$matrix[2:3, 2], c(4, 9))
})

test_that("nonfinite predictors differ from transformation overflow", {
  r <- fit(c(1, 2, 3), 2L, FALSE, budget)

  p <- evaluate(
    r$basis,
    c(NA_real_, Inf, NaN, 1e200, 2),
    budget
  )

  expect_identical(
    p$reasons,
    c(
      "invalid_input",
      "invalid_input",
      "invalid_input",
      "invalid_transform",
      "valid"
    )
  )

  expect_identical(
    p$row_valid,
    c(FALSE, FALSE, FALSE, FALSE, TRUE)
  )

  expect_equal(nrow(p$matrix), 5L)
  expect_equal(unname(p$matrix[5, 2]), 4)
})

test_that("subtraction overflow is detected when centering", {
  r <- fit(
    rep(1e308, 4),
    1L, TRUE, budget
  )

  expect_identical(r$status, "basis_fitted")
  expect_equal(r$basis$center, 1e308)

  p <- evaluate(
    r$basis,
    c(-1e308, 1e308),
    budget
  )

  expect_identical(
    p$reasons,
    c("invalid_transform", "valid")
  )

  expect_true(is.na(p$matrix[1, 1]))
  expect_equal(unname(p$matrix[2, 1]), 0)
})

test_that("empty profile evaluation preserves matrix dimensions", {
  r <- fit(c(1, 2, 3), 3L, FALSE, budget)

  p <- evaluate(r$basis, numeric(), budget)

  expect_identical(p$status, "evaluated")
  expect_equal(dim(p$matrix), c(0L, 3L))
  expect_length(p$row_valid, 0L)
})

test_that("invalid analytic samples are rejected globally", {
  a <- fit(numeric(), 2L, FALSE, budget)
  b <- fit(c(1, NA_real_), 2L, FALSE, budget)
  c <- fit(c(1, Inf), 2L, FALSE, budget)

  expect_identical(a$code, "empty_basis_sample")
  expect_identical(b$code, "invalid_basis_sample")
  expect_identical(c$code, "invalid_basis_sample")
})

test_that("invalid degrees and centering are rejected", {
  for (degree in list(0, -1, 1.5, Inf, NA_real_)) {

    r <- fit(c(1, 2), degree, FALSE, budget)

    expect_identical(r$status, "invalid")
  }

  r <- fit(c(1, 2), 2L, NA, budget)

  expect_identical(r$code, "invalid_centering")
})

test_that("resource limits apply before basis allocation", {
  r <- fit(
    1:100,
    100000L,
    FALSE,
    10000
  )

  expect_identical(r$status, "resource_limit")
  expect_null(r[["matrix"]])
  expect_false(r$fit_authorized)
})

test_that("temporary working memory is included in budget", {
  r <- fit(1:10, 1L, FALSE, 240)

  expect_identical(r$status, "resource_limit")

  expect_identical(
    r$code,
    "basis_resource_budget_exceeded"
  )

  expect_null(r[["matrix"]])
})

test_that("inconsistent fitted parameters are rejected", {
  r <- fit(1:5, 2L, FALSE, budget)

  r$basis$center <- 2

  p <- evaluate(r$basis, 1:5, budget)

  expect_identical(
    p$code,
    "inconsistent_power_center"
  )
})

test_that("basis fitting and evaluation are deterministic", {
  x <- c(-2, -1, 0, 1, 2)

  a <- fit(x, 4L, TRUE, budget)
  b <- fit(x, 4L, TRUE, budget)

  expect_identical(a, b)

  p <- evaluate(a$basis, x, budget)

  expect_identical(a$matrix, p$matrix)
  expect_identical(a$row_valid, p$row_valid)
})

test_that("stored basis parameters survive serialization", {
  r <- fit(1:10, 3L, TRUE, budget)

  restored <- unserialize(
    serialize(r$basis, NULL)
  )

  p <- evaluate(restored, c(20, 30), budget)
  q <- evaluate(r$basis, c(20, 30), budget)

  expect_identical(p, q)
})

test_that("T51 initial overflow allows external sample stabilization", {
  x <- c(1:5, 1e200)

  provisional <- fit(x, 2L, FALSE, budget)

  expect_identical(
    which(!provisional$row_valid),
    6L
  )

  stable <- fit(
    x[provisional$row_valid],
    2L, FALSE, budget
  )

  expect_true(all(stable$row_valid))
  expect_equal(stable$sample_size, 5L)
  expect_equal(stable$matrix[, 2], (1:5)^2)
})

test_that("power column names are deterministic", {
  r <- fit(1:5, 3L, FALSE, budget)
  p <- evaluate(r$basis, c(10, 20), budget)

  expect_identical(
    colnames(r$matrix),
    c("power_1", "power_2", "power_3")
  )

  expect_identical(
    colnames(p$matrix),
    colnames(r$matrix)
  )
})
