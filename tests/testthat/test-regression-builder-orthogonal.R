fit <- .saraRegressionBuilderOrthogonalFit
evaluate <- .saraRegressionBuilderOrthogonalEvaluate

budget <- 1e8

plain_matrix <- function(x) {
  matrix(
    as.double(x),
    nrow = nrow(x),
    ncol = ncol(x)
  )
}

test_that("T07 orthogonal basis matches stats poly", {
  x <- seq(-1, 1, length.out = 36L)

  r <- fit(x, 3L, budget)

  reference <- stats::poly(x, 3L)

  expect_identical(r$status, "basis_fitted")

  expect_equal(
    unname(r$matrix),
    plain_matrix(reference),
    tolerance = 1e-12
  )

  expect_equal(
    crossprod(unname(r$matrix)),
    diag(3),
    tolerance = 1e-12
  )

  expect_equal(
    colSums(unname(r$matrix)),
    rep(0, 3),
    tolerance = 1e-12
  )

  expect_equal(
    r$basis$coefficients,
    attr(reference, "coefs")
  )

  expect_true(all(r$row_valid))
  expect_false(r$fit_authorized)
})

test_that("T08 complete bases generate equivalent fitted values", {
  x <- seq(-2, 2, length.out = 50L)

  y <- 2 + 3*x - x^2 +
    0.1*sin(seq_along(x))

  r <- fit(x, 3L, budget)

  A <- cbind(1, x, x^2, x^3)
  B <- cbind(1, r$matrix)

  a <- lm.fit(A, y)
  b <- lm.fit(B, y)

  expect_equal(
    a$fitted.values,
    b$fitted.values,
    tolerance = 1e-10
  )

  expect_equal(a$rank, b$rank)
})

test_that("T10 and T42 impossible degrees are rejected globally", {
  a <- fit(rep(c(1, 2), 5), 3L, budget)
  b <- fit(rep(1:3, 5), 3L, budget)

  expect_identical(
    a$code, "insufficient_distinct_values"
  )

  expect_identical(
    b$code, "insufficient_distinct_values"
  )

  expect_null(a[["matrix"]])
  expect_null(b[["matrix"]])
})

test_that("T28 distinct parametrizations are not deduplicated numerically", {
  x <- seq(-1, 1, length.out = 36L)

  r <- fit(x, 3L, budget)

  X <- cbind(1, x, x^2, x^3, r$matrix)

  expect_equal(ncol(X), 7L)
  expect_equal(qr(X)$rank, 4L)
})

test_that("T34 profiles reuse the fitted recurrence", {
  x <- seq(-1, 1, length.out = 36L)

  newx <- c(-2, -0.5, 0, 0.5, 2)

  r <- fit(x, 3L, budget)
  p <- evaluate(r$basis, newx, budget)

  reference <- predict(
    stats::poly(x, 3L),
    newx
  )

  expect_identical(p$status, "evaluated")

  expect_equal(
    unname(p$matrix),
    plain_matrix(reference),
    tolerance = 1e-12
  )

  expect_identical(p$basis, r$basis)
  expect_true(all(p$row_valid))
  expect_false(p$fit_authorized)
})

test_that("evaluation reproduces the fitted basis", {
  x <- seq(-3, 3, length.out = 40L)

  r <- fit(x, 4L, budget)

  p <- evaluate(r$basis, x, budget)

  expect_equal(
    r$matrix,
    p$matrix,
    tolerance = 1e-12
  )

  expect_identical(p$basis, r$basis)
})

test_that("degrees can reach distinct cardinality minus one", {
  x <- rep(1:4, 3)

  r <- fit(x, 3L, budget)

  expect_identical(r$status, "basis_fitted")
  expect_equal(ncol(r$matrix), 3L)

  expect_equal(
    crossprod(unname(r$matrix)),
    diag(3),
    tolerance = 1e-12
  )
})

test_that("invalid profile predictors are preserved by position", {
  r <- fit(1:10, 3L, budget)

  x <- c(2, NA_real_, Inf, NaN, 5)

  p <- evaluate(r$basis, x, budget)

  expect_identical(
    p$row_valid,
    c(TRUE, FALSE, FALSE, FALSE, TRUE)
  )

  expect_identical(
    p$reasons,
    c(
      "valid",
      "invalid_input",
      "invalid_input",
      "invalid_input",
      "valid"
    )
  )

  expect_true(all(is.na(p$matrix[2:4, ])))

  expect_equal(
    nrow(p$matrix), 5L
  )
})

test_that("extreme profiles report individual numerical failures", {
  r <- fit(1:10, 3L, budget)

  p <- evaluate(
    r$basis,
    c(1e200, 3, 5),
    budget
  )

  expect_identical(p$status, "evaluated")

  expect_identical(
    p$row_valid,
    c(FALSE, TRUE, TRUE)
  )

  expect_identical(
    p$reasons,
    c("invalid_transform", "valid", "valid")
  )

  expect_true(all(p$input_valid))
})

test_that("empty profiles retain the requested width", {
  r <- fit(1:10, 3L, budget)

  p <- evaluate(
    r$basis,
    numeric(),
    budget
  )

  expect_identical(p$status, "evaluated")
  expect_identical(dim(p$matrix), c(0L, 3L))
  expect_length(p$row_valid, 0L)
})

test_that("malformed recurrence coefficients are rejected", {
  r <- fit(1:10, 3L, budget)

  b <- r$basis
  b$coefficients$alpha[1L] <- Inf

  p <- evaluate(b, 1:5, budget)

  expect_identical(
    p$code, "invalid_orthogonal_recurrence"
  )

  b <- r$basis
  b$coefficients$norm2[2L] <- 0

  p <- evaluate(b, 1:5, budget)

  expect_identical(
    p$code, "invalid_orthogonal_recurrence"
  )

  b <- r$basis
  b$coefficients$alpha <- numeric()

  p <- evaluate(b, 1:5, budget)

  expect_identical(
    p$code, "invalid_orthogonal_recurrence"
  )
})

test_that("recurrences survive serialization", {
  r <- fit(1:10, 3L, budget)

  restored <- unserialize(
    serialize(r$basis, NULL)
  )

  a <- evaluate(r$basis, c(20, 30), budget)
  b <- evaluate(restored, c(20, 30), budget)

  expect_identical(a, b)
})

test_that("orthogonal basis resource limits precede allocation", {
  r <- fit(
    1:100,
    20L,
    100
  )

  expect_identical(r$status, "resource_limit")
  expect_null(r[["matrix"]])
  expect_false(r$fit_authorized)

  r <- fit(1:10, 3L, budget)

  p <- evaluate(r$basis, 1:100, 100)

  expect_identical(p$status, "resource_limit")
  expect_null(p[["matrix"]])
})

test_that("invalid samples are not reduced silently", {
  expect_identical(
    fit(numeric(), 2L, budget)$code,
    "empty_basis_sample"
  )

  expect_identical(
    fit(c(1, 2, NA_real_), 2L, budget)$code,
    "invalid_basis_sample"
  )

  expect_identical(
    fit(c(1, 2, Inf), 2L, budget)$code,
    "invalid_basis_sample"
  )
})

test_that("invalid degrees are rejected", {
  for (degree in list(
    0, -1, 1.5, Inf, NA_real_
  )) {

    r <- fit(1:10, degree, budget)

    expect_identical(r$status, "invalid")
  }
})

test_that("T51 stable sample has independent recurrence", {
  x <- 1:5

  r <- fit(x, 2L, budget)

  expect_identical(r$status, "basis_fitted")
  expect_equal(r$sample_size, 5L)

  expect_equal(
    unname(r$matrix),
    plain_matrix(poly(x, 2L)),
    tolerance = 1e-12
  )
})

test_that("T52 global construction failure does not remove rows", {
  r <- fit(
    c(1, 2, 3, 1, 2, 3),
    3L,
    budget
  )

  expect_identical(
    r$code, "insufficient_distinct_values"
  )

  expect_null(r[["matrix"]])
  expect_null(r[["row_valid"]])
})

test_that("orthogonal columns and parameters are deterministic", {
  x <- seq(-2, 2, length.out = 25L)

  a <- fit(x, 4L, budget)
  b <- fit(x, 4L, budget)

  expect_identical(a, b)

  expect_identical(
    colnames(a$matrix),
    paste0("orthogonal_", 1:4)
  )
})

test_that("different degrees retain independently fitted parameters", {
  x <- seq(-1, 1, length.out = 30L)

  a <- fit(x, 2L, budget)
  b <- fit(x, 3L, budget)

  expect_equal(ncol(a$matrix), 2L)
  expect_equal(ncol(b$matrix), 3L)

  expect_false(identical(a$basis, b$basis))

  expect_equal(
    unname(a$matrix),
    unname(b$matrix[, 1:2]),
    tolerance = 1e-12
  )
})
