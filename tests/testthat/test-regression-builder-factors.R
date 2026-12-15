fit <- .saraRegressionBuilderFactorFit
evaluate <- .saraRegressionBuilderFactorEvaluate

budget <- 1e8
declared <- c("A", "B", "C")

test_that("T03 dummy coding matches model matrix", {

  x <- factor(
    rep(declared, 4),
    levels = declared
  )

  r <- fit(x, declared, "A", budget)

  reference <- model.matrix(
    ~ x,
    contrasts.arg = list(
      x = contr.treatment(declared, base = 1L)
    )
  )

  expect_identical(r$status, "basis_fitted")

  expect_equal(
    unname(r$matrix),
    unname(reference[, -1L, drop = FALSE])
  )

  expect_identical(
    r$basis$columns, c("B", "C")
  )

  expect_true(all(r$row_valid))
  expect_length(r$warnings, 0L)
  expect_false(r$fit_authorized)
})

test_that("T05 changing reference preserves fitted values", {

  x <- factor(
    rep(declared, 4),
    levels = declared
  )

  y <- seq_along(x) + sin(seq_along(x))

  a <- fit(x, declared, "A", budget)
  b <- fit(x, declared, "B", budget)

  expect_identical(
    b$basis$columns, c("A", "C")
  )

  expect_equal(
    unname(b$matrix),
    unname(cbind(
      as.double(x == "A"),
      as.double(x == "C")
    ))
  )

  ma <- lm.fit(cbind(1, a$matrix), y)
  mb <- lm.fit(cbind(1, b$matrix), y)

  expect_equal(
    ma$fitted.values,
    mb$fitted.values,
    tolerance = 1e-12
  )

  expect_equal(ma$rank, mb$rank)
})

test_that("T36 declared absent levels retain zero columns", {

  x <- rep(c("A", "B"), 5)

  r <- fit(x, declared, "A", budget)

  expect_identical(r$status, "basis_fitted")
  expect_equal(ncol(r$matrix), 2L)
  expect_true(all(r$matrix[, 2L] == 0))

  expect_identical(
    r$absent_levels, "C"
  )

  p <- evaluate(
    r$basis, c("A", "B", "C", "D"), budget
  )

  expect_identical(
    p$row_valid,
    c(TRUE, TRUE, TRUE, FALSE)
  )

  expect_equal(
    unname(p$matrix[3L, ]),
    c(0, 1)
  )

  expect_identical(
    p$reasons[4L],
    "unknown_factor_level"
  )
})

test_that("T43 absent reference is never substituted", {

  x <- rep(c("B", "C"), 5)

  r <- fit(x, declared, "A", budget)

  expect_identical(r$basis$reference, "A")

  expect_identical(
    r$basis$columns, c("B", "C")
  )

  expect_true(
    "reference_not_observed" %in% r$warnings
  )

  expect_identical(r$absent_levels, "A")

  X <- cbind(1, r$matrix)

  expect_equal(ncol(X), 3L)
  expect_equal(qr(X)$rank, 2L)

  p <- evaluate(r$basis, declared, budget)

  expect_equal(
    unname(p$matrix),
    rbind(c(0, 0), c(1, 0), c(0, 1))
  )
})

test_that("T44 one observed level preserves declared coding", {

  x <- rep("B", 10)

  r <- fit(x, declared, "A", budget)

  expect_identical(r$status, "basis_fitted")

  expect_equal(ncol(r$matrix), 2L)
  expect_true(all(r$matrix[, 1L] == 1))
  expect_true(all(r$matrix[, 2L] == 0))

  expect_true(
    "single_observed_level" %in% r$warnings
  )

  expect_true(
    "reference_not_observed" %in% r$warnings
  )

  expect_equal(
    qr(cbind(1, r$matrix))$rank, 1L
  )
})

test_that("single declared level produces zero dummy columns", {

  r <- fit(
    rep("A", 5),
    "A", "A", budget
  )

  expect_identical(r$status, "basis_fitted")
  expect_identical(dim(r$matrix), c(5L, 0L))
  expect_true(all(r$row_valid))

  p <- evaluate(
    r$basis, c("A", "B", NA_character_), budget
  )

  expect_identical(dim(p$matrix), c(3L, 0L))

  expect_identical(
    p$row_valid, c(TRUE, FALSE, FALSE)
  )
})

test_that("ordinal factors use categorical dummy coding", {

  x <- ordered(
    c("low", "medium", "high"),
    levels = c("low", "medium", "high")
  )

  r <- fit(
    x, levels(x), "low", budget
  )

  expect_equal(
    unname(r$matrix),
    rbind(c(0, 0), c(1, 0), c(0, 1))
  )

  expect_identical(
    r$basis$columns, c("medium", "high")
  )
})

test_that("declared order defines deterministic columns", {

  lev <- c("C", "A", "B")

  r <- fit(
    c("A", "B", "C"),
    lev, "A", budget
  )

  expect_identical(
    r$basis$columns, c("C", "B")
  )

  expect_equal(
    unname(r$matrix),
    rbind(c(0, 0), c(0, 1), c(1, 0))
  )

  expect_identical(
    colnames(r$matrix),
    c("dummy_1", "dummy_2")
  )
})

test_that("missing and unknown levels are distinguished", {

  r <- fit(declared, declared, "A", budget)

  p <- evaluate(
    r$basis,
    c("A", NA_character_, "D", "C"),
    budget
  )

  expect_identical(
    p$reasons,
    c(
      "valid",
      "invalid_input",
      "unknown_factor_level",
      "valid"
    )
  )

  expect_true(all(is.na(p$matrix[2:3, ])))

  expect_identical(
    p$row_valid,
    c(TRUE, FALSE, FALSE, TRUE)
  )
})

test_that("empty profiles retain declared dimensions", {

  r <- fit(declared, declared, "A", budget)

  p <- evaluate(
    r$basis, character(), budget
  )

  expect_identical(p$status, "evaluated")
  expect_identical(dim(p$matrix), c(0L, 2L))
  expect_length(p$row_valid, 0L)
})

test_that("invalid level declarations are rejected", {

  for (lev in list(
    character(),
    c("A", "A"),
    c("A", NA_character_),
    1:3
  )) {

    r <- fit("A", lev, "A", budget)

    expect_identical(
      r$code, "invalid_declared_levels"
    )
  }

  expect_identical(
    fit("A", declared, "D", budget)$code,
    "invalid_factor_reference"
  )
})

test_that("invalid analytic samples are not reduced silently", {

  expect_identical(
    fit(character(), declared, "A", budget)$code,
    "empty_basis_sample"
  )

  expect_identical(
    fit(
      c("A", NA_character_),
      declared, "A", budget
    )$code,
    "invalid_basis_sample"
  )

  expect_identical(
    fit(c("A", "D"), declared, "A", budget)$code,
    "unknown_factor_level"
  )

  expect_identical(
    fit(1:3, declared, "A", budget)$code,
    "invalid_factor_input"
  )
})

test_that("malformed stored coding cannot change column order", {

  r <- fit(declared, declared, "A", budget)

  b <- r$basis
  b$columns <- rev(b$columns)

  p <- evaluate(b, declared, budget)

  expect_identical(
    p$code, "inconsistent_factor_basis"
  )
})

test_that("factor bases survive serialization", {

  r <- fit(declared, declared, "A", budget)

  restored <- unserialize(
    serialize(r$basis, NULL)
  )

  a <- evaluate(r$basis, declared, budget)
  b <- evaluate(restored, declared, budget)

  expect_identical(a, b)
  expect_identical(a$basis, r$basis)
})

test_that("resource limits apply to factor evaluation", {

  r <- fit(
    rep(declared, 100),
    declared, "A", 100
  )

  expect_identical(r$status, "resource_limit")
  expect_null(r[["matrix"]])
  expect_false(r$fit_authorized)

  r <- fit(declared, declared, "A", budget)

  p <- evaluate(r$basis, declared, 1)

  expect_identical(p$status, "resource_limit")
  expect_null(p[["matrix"]])
})

test_that("factor fitting is deterministic", {

  x <- rep(declared, 5)

  a <- fit(x, declared, "A", budget)
  b <- fit(x, declared, "A", budget)

  expect_identical(a, b)

  p <- evaluate(a$basis, x, budget)

  expect_identical(a$matrix, p$matrix)
})

test_that("unused levels do not change fitted basis identity", {

  a <- fit(
    c("A", "B", "C"),
    declared, "A", budget
  )

  b <- fit(
    c("B", "C", "B"),
    declared, "A", budget
  )

  expect_identical(a$basis, b$basis)
  expect_false(identical(
    a$observed_levels,
    b$observed_levels
  ))
})
