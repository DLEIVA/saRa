interact <- .saraRegressionBuilderInteraction
power <- .saraRegressionBuilderPowerFit
ortho <- .saraRegressionBuilderOrthogonalFit
dummy <- .saraRegressionBuilderFactorFit
spline <- .saraRegressionBuilderSplineFit
cache <- .saraRegressionBuilderBasisCache

budget <- 1e8

test_that("numeric interaction matches direct products", {

  x <- 1:6
  z <- c(2, 4, 6, 8, 10, 12)

  a <- power(x, 1L, FALSE, budget)
  b <- power(z, 1L, FALSE, budget)

  r <- interact(list(a, b), budget)

  expect_identical(r$status, "evaluated")

  expect_equal(
    unname(r$matrix[, 1L]),
    x*z
  )

  expect_equal(ncol(r$matrix), 1L)
  expect_true(all(r$row_valid))
  expect_false(r$fit_authorized)
})

test_that("polynomial interactions preserve every product", {

  x <- seq(-1, 1, length.out = 12L)
  z <- rep(c(-1, 0, 1), 4)

  a <- power(x, 2L, FALSE, budget)
  b <- power(z, 3L, FALSE, budget)

  r <- interact(list(a, b), budget)

  reference <- unname(cbind(
    x*z, x*z^2, x*z^3,
    x^2*z, x^2*z^2, x^2*z^3
  ))

  expect_equal(
    unname(r$matrix), reference
  )

  expect_equal(ncol(r$matrix), 6L)

  expect_equal(
    r$provenance,
    rbind(
      c(1L, 1L),
      c(1L, 2L),
      c(1L, 3L),
      c(2L, 1L),
      c(2L, 2L),
      c(2L, 3L)
    )
  )
})

test_that("numeric by factor interactions match model matrix", {

  x <- 1:12

  f <- factor(
    rep(c("A", "B", "C"), 4),
    levels = c("A", "B", "C")
  )

  a <- power(x, 1L, FALSE, budget)

  b <- dummy(
    f, levels(f), "A", budget
  )

  r <- interact(list(a, b), budget)

  reference <- model.matrix(
    ~ x*f,
    contrasts.arg = list(
      f = contr.treatment(levels(f), base = 1L)
    )
  )

  expect_equal(
    unname(r$matrix),
    unname(reference[, c("x:fB", "x:fC")])
  )

  expect_equal(ncol(r$matrix), 2L)
  expect_true(all(r$row_valid))
})

test_that("polynomial by factor preserves complete column products", {

  x <- seq(-1, 1, length.out = 12L)
  f <- rep(c("A", "B", "C"), 4)

  a <- power(x, 2L, FALSE, budget)

  b <- dummy(
    f, c("A", "B", "C"), "A", budget
  )

  r <- interact(list(a, b), budget)

  reference <- unname(cbind(
    x*(f == "B"),
    x*(f == "C"),
    x^2*(f == "B"),
    x^2*(f == "C")
  ))

  expect_equal(
    unname(r$matrix), reference
  )

  expect_equal(ncol(r$matrix), 4L)
})

test_that("factor by factor retains absent combinations", {

  a <- dummy(
    c("A", "B", "C", "A"),
    c("A", "B", "C"),
    "A", budget
  )

  b <- dummy(
    c("D", "E", "D", "E"),
    c("D", "E", "F"),
    "D", budget
  )

  r <- interact(list(a, b), budget)

  expect_equal(ncol(r$matrix), 4L)

  expect_equal(
    unname(r$matrix),
    rbind(
      c(0, 0, 0, 0),
      c(1, 0, 0, 0),
      c(0, 0, 0, 0),
      c(0, 0, 0, 0)
    )
  )

  expect_true(all(r$row_valid))
})

test_that("orthogonal by spline interactions preserve dimensions", {

  x <- seq(-1, 1, length.out = 36L)

  a <- ortho(x, 3L, budget)

  b <- spline(
    x, "natural_spline",
    list(mode = "automatic", df = 4L),
    budget
  )

  r <- interact(list(a, b), budget)

  reference <- do.call(
    cbind,
    lapply(seq_len(3L), function(j) {
      a$matrix[, j] * b$matrix
    })
  )

  expect_equal(ncol(r$matrix), 12L)

  expect_equal(
    unname(r$matrix),
    unname(reference),
    tolerance = 1e-12
  )

  expect_true(all(r$row_valid))
})

test_that("three-way products preserve mixed-radix column order", {

  x <- 1:5
  z <- 6:10
  w <- 11:15

  a <- power(x, 2L, FALSE, budget)
  b <- power(z, 2L, FALSE, budget)
  c <- power(w, 2L, FALSE, budget)

  r <- interact(list(a, b, c), budget)

  expect_equal(ncol(r$matrix), 8L)

  expect_equal(
    unname(r$matrix[, 1L]),
    x*z*w
  )

  expect_equal(
    unname(r$matrix[, 8L]),
    x^2*z^2*w^2
  )

  expect_equal(
    unname(r$provenance[2L, ]),
    c(1L, 1L, 2L)
  )

  expect_equal(
    unname(r$provenance[5L, ]),
    c(2L, 1L, 1L)
  )
})

test_that("rank deficient products are not removed", {

  x <- rep(c(1, 2), 5)

  a <- power(x, 2L, FALSE, budget)

  r <- interact(list(a, a), budget)

  expect_equal(ncol(r$matrix), 4L)

  expect_equal(
    unname(r$matrix[, 2L]),
    unname(r$matrix[, 3L])
  )

  expect_lt(qr(r$matrix)$rank, 4L)
})

test_that("T49 mixed centering retains separate transformations", {

  x <- c(0, 1, 2, 3, 4)

  a <- power(x, 2L, FALSE, budget)
  b <- power(x, 2L, TRUE, budget)

  r <- interact(list(a, b), budget)

  v <- x - 2

  expect_equal(b$basis$center, 2)

  expect_equal(
    unname(r$matrix),
    unname(cbind(
      x*v, x*v^2, x^2*v, x^2*v^2
    ))
  )

  expect_equal(ncol(r$matrix), 4L)
})

test_that("interaction overflow invalidates only affected rows", {

  a <- power(
    c(1e200, 2, 3),
    1L, FALSE, budget
  )

  b <- power(
    c(1e200, 4, 5),
    1L, FALSE, budget
  )

  r <- interact(list(a, b), budget)

  expect_identical(
    r$row_valid,
    c(FALSE, TRUE, TRUE)
  )

  expect_identical(
    r$reasons,
    c("invalid_transform", "valid", "valid")
  )

  expect_true(is.na(r$matrix[1L, 1L]))

  expect_equal(
    unname(r$matrix[2:3, 1L]),
    c(8, 15)
  )
})

test_that("invalid operands cannot be masked by zero dummy values", {

  a <- power(
    c(1e200, 2, 3),
    2L, FALSE, budget
  )

  b <- dummy(
    c("A", "B", "A"),
    c("A", "B"),
    "A", budget
  )

  r <- interact(list(a, b), budget)

  expect_identical(
    r$row_valid,
    c(FALSE, TRUE, TRUE)
  )

  expect_identical(
    r$reasons[1L],
    "invalid_interaction_operand"
  )

  expect_true(all(is.na(r$matrix[1L, ])))
})

test_that("zero-width factors preserve row validity", {

  a <- power(1:5, 2L, FALSE, budget)

  b <- dummy(
    rep("A", 5),
    "A", "A", budget
  )

  r <- interact(list(a, b), budget)

  expect_identical(r$status, "evaluated")
  expect_equal(dim(r$matrix), c(5L, 0L))
  expect_true(all(r$row_valid))
  expect_equal(nrow(r$provenance), 0L)
})

test_that("empty profiles retain interaction width", {

  a <- power(1:5, 2L, FALSE, budget)
  b <- power(1:5, 3L, FALSE, budget)

  a <- .saraRegressionBuilderPowerEvaluate(
    a$basis, numeric(), budget
  )

  b <- .saraRegressionBuilderPowerEvaluate(
    b$basis, numeric(), budget
  )

  r <- interact(list(a, b), budget)

  expect_equal(dim(r$matrix), c(0L, 6L))
  expect_length(r$row_valid, 0L)
})

test_that("incompatible row counts are rejected", {

  a <- power(1:5, 2L, FALSE, budget)
  b <- power(1:6, 2L, FALSE, budget)

  r <- interact(list(a, b), budget)

  expect_identical(
    r$code, "incompatible_interaction_rows"
  )

  expect_null(r[["matrix"]])
})

test_that("invalid basis results are rejected", {

  a <- power(1:5, 2L, FALSE, budget)

  b <- power(1:5, 2L, FALSE, 1)

  r <- interact(list(a, b), budget)

  expect_identical(
    r$code, "invalid_interaction_basis"
  )
})

test_that("interaction resource limits precede allocation", {

  a <- power(1:20, 3L, FALSE, budget)
  b <- power(1:20, 3L, FALSE, budget)

  r <- interact(list(a, b), 100)

  expect_identical(r$status, "resource_limit")
  expect_null(r[["matrix"]])
  expect_false(r$fit_authorized)
})

test_that("interaction evaluation is deterministic", {

  a <- power(1:5, 2L, FALSE, budget)
  b <- power(1:5, 3L, TRUE, budget)

  x <- interact(list(a, b), budget)
  y <- interact(list(a, b), budget)

  expect_identical(x, y)

  expect_identical(
    colnames(x$matrix),
    paste0("interaction_", 1:6)
  )
})

test_that("identical basis keys reuse a single construction", {

  c <- cache()

  calls <- 0L

  constructor <- function() {
    calls <<- calls + 1L
    power(1:10, 2L, FALSE, budget)
  }

  a <- c$get_basis("X-power-2", constructor)

  b <- c$get_basis("X-power-2", constructor)

  expect_identical(a, b)
  expect_equal(calls, 1L)

  expect_equal(
    c$stats(),
    list(hits = 1L, misses = 1L, entries = 1L)
  )
})

test_that("different basis keys retain distinct constructions", {

  c <- cache()

  a <- c$get_basis("X-raw", function() {
    power(1:10, 2L, FALSE, budget)
  })

  b <- c$get_basis("X-centered", function() {
    power(1:10, 2L, TRUE, budget)
  })

  expect_false(identical(a$basis, b$basis))

  expect_equal(c$stats()$entries, 2L)
  expect_equal(c$stats()$hits, 0L)
})

test_that("new sample contexts never reuse fitted parameters", {

  c1 <- cache()
  c2 <- cache()

  a <- c1$get_basis("X-centered", function() {
    power(1:5, 2L, TRUE, budget)
  })

  b <- c2$get_basis("X-centered", function() {
    power(1:9, 2L, TRUE, budget)
  })

  expect_equal(a$basis$center, 3)
  expect_equal(b$basis$center, 5)

  expect_equal(c1$stats()$entries, 1L)
  expect_equal(c2$stats()$entries, 1L)
})

test_that("failed constructions are not cached", {

  c <- cache()

  a <- c$get_basis("X-power", function() {
    power(1:5, 2L, FALSE, 1)
  })

  expect_identical(a$status, "resource_limit")
  expect_equal(c$stats()$entries, 0L)

  b <- c$get_basis("X-power", function() {
    power(1:5, 2L, FALSE, budget)
  })

  expect_identical(b$status, "basis_fitted")
  expect_equal(c$stats()$entries, 1L)
  expect_equal(c$stats()$misses, 2L)
})

test_that("single-row interactions return unnamed row masks", {

  limit <- 1e8

  a <- .saraRegressionBuilderFactorFit(
    factor("b", levels = c("a", "b")),
    levels = c("a", "b"),
    reference = "a",
    byte_budget = limit
  )

  b <- .saraRegressionBuilderPowerFit(
    4,
    degree = 1L,
    centered = FALSE,
    byte_budget = limit
  )

  r <- .saraRegressionBuilderInteraction(
    list(a, b),
    byte_budget = limit
  )

  expect_identical(r$status, "evaluated")

  expect_identical(dim(r$matrix), c(1L, 1L))

  expect_equal(as.double(r$matrix), 4)

  expect_identical(r$row_valid, TRUE)
  expect_identical(r$input_valid, TRUE)
  expect_identical(r$transform_valid, TRUE)

  expect_null(names(r$row_valid))
  expect_null(names(r$input_valid))
  expect_null(names(r$transform_valid))

  expect_false(r$fit_authorized)
})
