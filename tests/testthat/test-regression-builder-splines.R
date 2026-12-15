fit <- .saraRegressionBuilderSplineFit
evaluate <- .saraRegressionBuilderSplineEvaluate

budget <- 1e8
x <- seq(-1, 1, length.out = 36L)

plain <- function(m) {
  matrix(
    as.double(m),
    nrow = nrow(m),
    ncol = ncol(m)
  )
}

automatic <- list(
  mode = "automatic", df = 4L
)

manual <- list(
  mode = "manual",
  knot = c(-0.4, 0.4),
  lower = -1,
  upper = 1
)

test_that("T11 automatic B-splines match splines bs", {

  r <- fit(x, "b_spline", automatic, budget)

  reference <- splines::bs(x, df = 4L)

  expect_identical(r$status, "basis_fitted")

  expect_equal(
    plain(r$matrix), plain(reference),
    tolerance = 1e-12
  )

  expect_equal(
    r$basis$knots,
    unname(attr(reference, "knots"))
  )

  expect_equal(
    r$basis$boundary,
    attr(reference, "Boundary.knots")
  )

  expect_identical(r$basis$degree, 3L)
  expect_true(all(r$row_valid))
  expect_false(r$fit_authorized)
})

test_that("T12 automatic natural splines match splines ns", {

  r <- fit(
    x, "natural_spline", automatic, budget
  )

  reference <- splines::ns(x, df = 4L)

  expect_identical(r$status, "basis_fitted")

  expect_equal(
    plain(r$matrix), plain(reference),
    tolerance = 1e-12
  )

  expect_equal(
    r$basis$knots,
    unname(attr(reference, "knots"))
  )

  expect_equal(ncol(r$matrix), 4L)
  expect_true(all(r$row_valid))
})

test_that("T13 manual natural splines preserve knots", {

  r <- fit(
    x, "natural_spline", manual, budget
  )

  reference <- splines::ns(
    x,
    knots = c(-0.4, 0.4),
    Boundary.knots = c(-1, 1)
  )

  expect_equal(
    plain(r$matrix), plain(reference),
    tolerance = 1e-12
  )

  expect_identical(
    r$basis$knots, c(-0.4, 0.4)
  )

  expect_equal(ncol(r$matrix), 3L)
})

test_that("T46 manual B-spline width is derived", {

  r <- fit(
    x, "b_spline", manual, budget
  )

  reference <- splines::bs(
    x,
    degree = 3L,
    knots = c(-0.4, 0.4),
    Boundary.knots = c(-1, 1)
  )

  expect_equal(ncol(r$matrix), 5L)

  expect_equal(
    plain(r$matrix), plain(reference),
    tolerance = 1e-12
  )
})

test_that("basis intercept is independent of model intercept", {

  p <- manual
  p$basis_intercept <- TRUE

  a <- fit(x, "b_spline", p, budget)
  b <- fit(x, "natural_spline", p, budget)

  expect_equal(ncol(a$matrix), 6L)
  expect_equal(ncol(b$matrix), 4L)

  expect_true(a$basis$intercept)
  expect_true(b$basis$intercept)

  expect_equal(
    rowSums(plain(a$matrix)),
    rep(1, length(x)),
    tolerance = 1e-12
  )
})

test_that("automatic bases with intercept match reference", {

  p <- list(
    mode = "automatic",
    df = 5L,
    basis_intercept = TRUE
  )

  a <- fit(x, "b_spline", p, budget)
  b <- fit(x, "natural_spline", p, budget)

  expect_equal(
    plain(a$matrix),
    plain(splines::bs(
      x, df = 5L, intercept = TRUE
    )),
    tolerance = 1e-12
  )

  expect_equal(
    plain(b$matrix),
    plain(splines::ns(
      x, df = 5L, intercept = TRUE
    )),
    tolerance = 1e-12
  )
})

test_that("B-spline degree is configurable", {

  p <- list(
    mode = "automatic",
    df = 4L,
    degree = 2L
  )

  r <- fit(x, "b_spline", p, budget)

  expect_identical(r$basis$degree, 2L)

  expect_equal(
    plain(r$matrix),
    plain(splines::bs(
      x, df = 4L, degree = 2L
    )),
    tolerance = 1e-12
  )
})

test_that("T14 invalid boundaries are rejected", {

  for (boundary in list(
    c(1, -1), c(0, 0), c(-Inf, 1)
  )) {

    p <- manual
    p$lower <- boundary[1L]
    p$upper <- boundary[2L]

    r <- fit(x, "b_spline", p, budget)

    expect_identical(
      r$code, "invalid_spline_boundary"
    )
  }
})

test_that("invalid knot order and multiplicity are rejected", {

  for (knots in list(
    c(0.4, -0.4),
    c(0.4, 0.4),
    c(-1, 0.4),
    c(-0.4, 1),
    c(-2, 0),
    c(0, Inf),
    c(0, NA_real_)
  )) {

    p <- manual
    p$knot <- knots

    r <- fit(x, "natural_spline", p, budget)

    expect_identical(
      r$code, "invalid_spline_knots"
    )
  }
})

test_that("automatic repeated knots are not adjusted silently", {

  z <- c(rep(0, 12), 1, 2)

  r <- fit(
    z,
    "natural_spline",
    list(mode = "automatic", df = 4L),
    budget
  )

  expect_identical(
    r$code, "invalid_spline_knots"
  )

  expect_null(r[["matrix"]])
})

test_that("incompatible parameter sources are rejected", {

  p <- manual
  p$df <- 4L

  expect_identical(
    fit(x, "b_spline", p, budget)$code,
    "conflicting_spline_parameters"
  )

  p <- automatic
  p$knot <- 0

  expect_identical(
    fit(x, "b_spline", p, budget)$code,
    "conflicting_spline_parameters"
  )

  p <- manual
  p$upper <- NULL

  expect_identical(
    fit(x, "natural_spline", p, budget)$code,
    "invalid_spline_boundary"
  )
})

test_that("insufficient df is not increased silently", {

  r <- fit(
    x, "b_spline",
    list(mode = "automatic", df = 2L),
    budget
  )

  expect_identical(
    r$code, "insufficient_spline_df"
  )

  r <- fit(
    x, "natural_spline",
    list(
      mode = "automatic",
      df = 1L,
      basis_intercept = TRUE
    ),
    budget
  )

  expect_identical(
    r$code, "insufficient_spline_df"
  )
})

test_that("T29 distinct knot configurations remain distinct", {

  p <- manual
  p$knot <- c(-0.2, 0.5)

  a <- fit(x, "natural_spline", manual, budget)
  b <- fit(x, "natural_spline", p, budget)

  expect_false(identical(a$basis, b$basis))

  expect_false(isTRUE(all.equal(
    a$matrix, b$matrix
  )))
})

test_that("T35 new profiles reuse fitted spline parameters", {

  newx <- c(-1.5, -0.5, 0, 0.5, 1.5)

  r <- fit(x, "natural_spline", automatic, budget)

  p <- evaluate(r$basis, newx, budget)

  reference <- predict(
    splines::ns(x, df = 4L),
    newx
  )

  expect_identical(p$status, "evaluated")

  expect_equal(
    plain(p$matrix), plain(reference),
    tolerance = 1e-12
  )

  expect_identical(p$basis, r$basis)
  expect_true(all(p$row_valid))
})

test_that("T47 natural extrapolation is linear", {

  r <- fit(x, "natural_spline", automatic, budget)

  p <- evaluate(
    r$basis, c(2, 3, 4), budget
  )

  second_difference <-
    p$matrix[3L, ] -
    2*p$matrix[2L, ] +
    p$matrix[1L, ]

  expect_equal(
    unname(second_difference),
    rep(0, 4),
    tolerance = 1e-10
  )

  expect_true(all(p$outside_boundary))
  expect_true(all(p$row_valid))
})

test_that("B-spline extrapolation matches predict", {

  r <- fit(x, "b_spline", automatic, budget)

  newx <- c(-1.5, 0, 1.5)

  p <- evaluate(r$basis, newx, budget)

  reference <- suppressWarnings(
    predict(
      splines::bs(x, df = 4L),
      newx
    )
  )

  expect_equal(
    plain(p$matrix), plain(reference),
    tolerance = 1e-12
  )

  expect_identical(
    p$outside_boundary,
    c(TRUE, FALSE, TRUE)
  )
})

test_that("analytic range and boundaries are distinguished", {

  p <- manual
  p$lower <- -2
  p$upper <- 2

  r <- fit(x, "natural_spline", p, budget)

  a <- evaluate(
    r$basis,
    c(0, 1.5, 3, NA_real_),
    budget
  )

  expect_identical(
    a$outside_analytic_range,
    c(FALSE, TRUE, TRUE, FALSE)
  )

  expect_identical(
    a$outside_boundary,
    c(FALSE, FALSE, TRUE, FALSE)
  )

  expect_true(
    "outside_analytic_range" %in% a$warnings
  )

  expect_true(
    "outside_spline_boundary" %in% a$warnings
  )
})

test_that("invalid profile inputs retain their positions", {

  r <- fit(x, "natural_spline", automatic, budget)

  p <- evaluate(
    r$basis,
    c(0, NA_real_, Inf, NaN, 0.5),
    budget
  )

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
})

test_that("empty profiles retain spline width", {

  r <- fit(x, "b_spline", automatic, budget)

  p <- evaluate(r$basis, numeric(), budget)

  expect_identical(p$status, "evaluated")
  expect_identical(dim(p$matrix), c(0L, 4L))
})

test_that("invalid analytic samples are rejected globally", {

  expect_identical(
    fit(numeric(), "b_spline",
        automatic, budget)$code,
    "empty_basis_sample"
  )

  expect_identical(
    fit(c(1, NA_real_), "b_spline",
        automatic, budget)$code,
    "invalid_basis_sample"
  )

  expect_identical(
    fit(rep(1, 10), "natural_spline",
        automatic, budget)$code,
    "invalid_spline_boundary"
  )
})

test_that("spline resource checks precede matrix allocation", {

  r <- fit(
    x, "b_spline",
    list(mode = "automatic", df = 10000L),
    100
  )

  expect_identical(r$status, "resource_limit")
  expect_null(r[["matrix"]])
  expect_false(r$fit_authorized)
})

test_that("stored spline width cannot be altered", {

  r <- fit(x, "natural_spline", automatic, budget)

  b <- r$basis
  b$width <- b$width + 1L

  p <- evaluate(b, x, budget)

  expect_identical(
    p$code, "inconsistent_spline_basis"
  )
})

test_that("spline parameters survive serialization", {

  r <- fit(x, "natural_spline", manual, budget)

  restored <- unserialize(
    serialize(r$basis, NULL)
  )

  a <- evaluate(r$basis, c(-2, 0, 2), budget)
  b <- evaluate(restored, c(-2, 0, 2), budget)

  expect_identical(a, b)
})

test_that("spline fitting is deterministic", {

  a <- fit(x, "b_spline", automatic, budget)
  b <- fit(x, "b_spline", automatic, budget)

  expect_identical(a, b)

  p <- evaluate(a$basis, x, budget)

  expect_identical(a$matrix, p$matrix)
  expect_identical(a$basis, p$basis)
})
