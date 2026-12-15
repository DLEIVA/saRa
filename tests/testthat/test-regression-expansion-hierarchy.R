power <- .saraRegressionExpansionPower
product <- .saraRegressionExpansionProduct
key <- .saraRegressionExpansionKey
expand <- .saraRegressionExpansionMarginality

identity <- function(atoms) {

  p <- product(atoms)

  list(
    status = "identified",
    term = "test",
    product = p,
    key = key(p),
    warnings = character()
  )
}

expected_keys <- function(products) {
  sort(vapply(
    products,
    function(atoms) key(product(atoms)),
    ""
  ), method = "radix")
}

actual_keys <- function(result) {
  sort(vapply(
    result$products,
    function(item) item$key,
    ""
  ), method = "radix")
}

test_that("a numerical main effect remains a single term", {

  x <- power("1")
  result <- expand(identity(list(x)))

  expect_identical(result$status, "expanded")
  expect_length(result$products, 1L)
  expect_identical(
    actual_keys(result),
    expected_keys(list(list(x)))
  )
  expect_true(result$products[[1L]]$explicit)
})

test_that("ordinary polynomial hierarchy includes lower powers", {

  x <- power("1")
  x2 <- power("1", 2)
  x3 <- power("1", 3)

  result <- expand(identity(list(x3)))

  expect_length(result$products, 3L)
  expect_identical(
    actual_keys(result),
    expected_keys(list(
      list(x), list(x2), list(x3)
    ))
  )
  expect_identical(
    vapply(result$products,
           function(item) item$explicit,
           FALSE),
    c(FALSE, FALSE, TRUE)
  )
})

test_that("two-way interaction includes both main effects", {

  x <- power("1")
  z <- power("2")

  result <- expand(identity(list(x, z)))

  expect_length(result$products, 3L)
  expect_identical(
    actual_keys(result),
    expected_keys(list(
      list(x), list(z), list(x, z)
    ))
  )
  expect_true(result$products[[3L]]$explicit)
})

test_that("three-way interaction contains all seven subsets", {

  x <- power("1")
  z <- power("2")
  w <- power("3")

  result <- expand(identity(list(x, z, w)))

  expect_length(result$products, 7L)

  expect_identical(
    actual_keys(result),
    expected_keys(list(
      list(x), list(z), list(w),
      list(x, z), list(x, w), list(z, w),
      list(x, z, w)
    ))
  )

  expect_true(result$products[[7L]]$explicit)

  expect_identical(
    result$products,
    expand(identity(list(w, x, z)))$products
  )
})

test_that("polynomial interaction contains all required products", {

  x <- power("1")
  x2 <- power("1", 2)
  z <- power("2")

  result <- expand(identity(list(x2, z)))

  expect_length(result$products, 5L)

  expect_identical(
    actual_keys(result),
    expected_keys(list(
      list(x), list(x2), list(z),
      list(x, z), list(x2, z)
    ))
  )

  expect_true(result$products[[5L]]$explicit)
})

test_that("compatible same-variable powers expand through their sum", {

  result <- expand(identity(list(
    power("1", 2),
    power("1", 3)
  )))

  expect_length(result$products, 5L)

  expect_identical(
    actual_keys(result),
    expected_keys(lapply(
      1:5, function(k) list(power("1", k))
    ))
  )

  expect_true(result$products[[5L]]$explicit)

  expect_identical(result$combinations, 6)
})

test_that("functional bases are indivisible structural units", {

  x <- power("1")

  spline <- list(
    family = "natural_spline",
    variable = "2",
    parameters = list(
      df = 4L,
      mode = "automatic"
    )
  )

  orthogonal <- list(
    family = "orthogonal",
    variable = "3",
    parameters = list(degree = 3L)
  )

  result <- expand(identity(list(spline)))

  expect_length(result$products, 1L)
  expect_identical(
    result$products[[1L]]$product$atoms,
    list(spline)
  )

  result <- expand(identity(list(x, spline)))

  expect_length(result$products, 3L)

  expect_identical(
    actual_keys(result),
    expected_keys(list(
      list(x), list(spline), list(x, spline)
    ))
  )

  result <- expand(identity(list(
    orthogonal, spline
  )))

  expect_length(result$products, 3L)

  expect_identical(
    actual_keys(result),
    expected_keys(list(
      list(orthogonal),
      list(spline),
      list(orthogonal, spline)
    ))
  )
})

test_that("factors remain complete coding units", {

  f <- list(family = "factor", variable = "2")
  x <- power("1", 2)

  result <- expand(identity(list(f, x)))

  expect_length(result$products, 5L)

  expect_identical(
    actual_keys(result),
    expected_keys(list(
      list(f),
      list(power("1")),
      list(x),
      list(f, power("1")),
      list(f, x)
    ))
  )
})

test_that("different centers and functional forms are not collapsed", {

  x <- power("1")
  xc <- power("1", 1, TRUE)

  result <- expand(identity(list(x, xc)))

  expect_length(result$products, 3L)

  expect_identical(
    actual_keys(result),
    expected_keys(list(
      list(x), list(xc), list(x, xc)
    ))
  )
})

test_that("restricted hierarchy preserves the requested product", {

  id <- identity(list(
    power("1", 2),
    power("2")
  ))

  result <- expand(id, hierarchy = "restricted")

  expect_identical(result$status, "expanded")
  expect_length(result$products, 1L)
  expect_identical(result$products[[1L]]$key, id$key)
  expect_true(result$products[[1L]]$explicit)
  expect_true(
    "restricted_hierarchy" %in% result$warnings
  )
})

test_that("resource guards run before large allocations", {

  id <- identity(list(power("1", 1000000000)))

  result <- expand(id, budget = 1000L)

  expect_identical(result$status, "resource_limit")
  expect_identical(
    result$code,
    "expansion_budget_exceeded"
  )
  expect_null(result$products)

  id <- identity(lapply(
    1:30, function(k) power(as.character(k))
  ))

  result <- expand(id, budget = 10000L)

  expect_identical(result$status, "resource_limit")
  expect_null(result$products)

  id <- identity(list(power("1", 9)))

  expect_length(
    expand(id, budget = 10L)$products,
    9L
  )

  expect_identical(
    expand(id, budget = 9L)$status,
    "resource_limit"
  )
})

test_that("invalid options produce structured diagnostics", {

  id <- identity(list(power("1")))

  expect_identical(
    expand(id, hierarchy = "unknown")$code,
    "invalid_hierarchy"
  )

  expect_identical(
    expand(id, budget = 0L)$code,
    "invalid_expansion_budget"
  )

  expect_identical(
    expand(list())$code,
    "invalid_term_identity"
  )
})

test_that("the expansion uses the validated requested model", {

  sys.source(
    testthat::test_path(
      "fixtures", "regression-spec",
      "model-fixture.R"
    ),
    envir = environment()
  )

  index <- .saraRegressionExpansionIndex(model)

  result <- .saraRegressionExpansionTerm(index, "7")

  expect_identical(result$status, "expanded")
  expect_length(result$products, 3L)
  expect_identical(index$model, model)

  expect_identical(
    .saraRegressionExpansionTerm(index, "999")$code,
    "unknown_expansion_term"
  )
})
