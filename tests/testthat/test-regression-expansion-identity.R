sys.source(
  testthat::test_path(
    "fixtures", "regression-spec", "model-fixture.R"
  ),
  envir = environment()
)

power <- .saraRegressionExpansionPower
product <- .saraRegressionExpansionProduct
key <- .saraRegressionExpansionKey

test_that("structural indexing preserves the requested model", {

  index <- .saraRegressionExpansionIndex(model)

  expect_identical(index$status, "indexed")
  expect_identical(index$model, model)
  expect_identical(index$hierarchy, "strong")
  expect_true(index$intercept)
  expect_identical(names(index$terms), c("5", "6", "7"))
  expect_identical(names(index$atoms), c("5", "6"))
  expect_identical(names(index$requests), c("8", "9", "10"))
  expect_identical(index$graph$blocks, "4")
})

test_that("original numerical and categorical identities differ", {

  index <- .saraRegressionExpansionIndex(model)

  x <- .saraRegressionExpansionIdentity(index, "5")
  f <- .saraRegressionExpansionIdentity(index, "6")
  xf <- .saraRegressionExpansionIdentity(index, "7")

  expect_identical(x$status, "identified")
  expect_identical(f$status, "identified")
  expect_identical(xf$status, "identified")

  expect_identical(x$product$atoms[[1L]], power("2"))

  expect_identical(
    f$product$atoms[[1L]],
    list(family = "factor", variable = "3")
  )

  expect_length(xf$product$atoms, 2L)
  expect_identical(xf$variables, c("2", "3"))
  expect_false(identical(x$key, f$key))
  expect_false(identical(x$key, xf$key))
  expect_length(xf$warnings, 0L)
})

test_that("product identities are independent of operand order", {

  x <- power("2", 2)
  z <- power("3")
  w <- power("4")

  expect_identical(
    product(list(x, z)),
    product(list(z, x))
  )

  expect_identical(
    product(list(x, z, w)),
    product(list(w, x, z))
  )

  expect_identical(
    key(product(list(x, z, w))),
    key(product(list(z, w, x)))
  )
})

test_that("compatible ordinary powers combine exactly", {

  x <- power("2")
  x2 <- power("2", 2)
  x3 <- power("2", 3)

  expect_identical(
    product(list(x2, x3)),
    product(list(power("2", 5)))
  )

  expect_identical(
    product(list(x, x, x)),
    product(list(x3))
  )

  expect_identical(
    product(list(x2, x3)),
    product(list(x3, x2))
  )

  expect_identical(
    product(list(
      power("2", 2, TRUE),
      power("2", 3, TRUE)
    )),
    product(list(power("2", 5, TRUE)))
  )

  expect_length(
    product(list(x, power("3")))$atoms,
    2L
  )
})

test_that("incompatible parameterizations remain separate", {

  x <- power("2")

  centered <- power("2", 1, TRUE)

  orthogonal <- list(
    family = "orthogonal",
    variable = "2",
    parameters = list(degree = 3L)
  )

  spline <- list(
    family = "natural_spline",
    variable = "2",
    parameters = list(
      df = 4L,
      mode = "automatic"
    )
  )

  expect_length(
    product(list(x, centered))$atoms,
    2L
  )

  expect_length(
    product(list(x, orthogonal))$atoms,
    2L
  )

  expect_length(
    product(list(orthogonal, spline))$atoms,
    2L
  )

  expect_length(
    product(list(spline, spline))$atoms,
    2L
  )

  expect_false(identical(
    key(product(list(x))),
    key(product(list(centered)))
  ))
})

test_that("parameter normalization preserves exact values", {

  rows <- list(
    list(
      key = "mode",
      position = 1L,
      value = "manual"
    ),
    list(
      key = "knot",
      position = 2L,
      value = 0
    ),
    list(
      key = "knot",
      position = 3L,
      value = 1 + .Machine$double.eps
    )
  )

  p <- .saraRegressionExpansionParameters(rows)

  expect_identical(
    p,
    .saraRegressionExpansionParameters(rev(rows))
  )

  expect_identical(
    p$knot,
    c(0, 1 + .Machine$double.eps)
  )

  expect_identical(p$mode, "manual")

  expect_false(identical(
    key(p),
    key(list(knot = c(0, 1), mode = "manual"))
  ))
})

test_that("ordinary centering defaults to false", {

  variable <- list(
    id = "2",
    role = "covariate"
  )

  term <- list(family = "ordinary")

  implicit <- .saraRegressionExpansionAtom(
    term, variable, list(degree = 1L)
  )

  explicit <- .saraRegressionExpansionAtom(
    term, variable,
    list(degree = 1L, centered = FALSE)
  )

  original <- .saraRegressionExpansionAtom(
    list(family = "original"),
    variable,
    list()
  )

  expect_identical(implicit, explicit)
  expect_identical(implicit, original)
  expect_identical(implicit, power("2"))
})

test_that("labels and physical record order do not define identity", {

  original <- .saraRegressionExpansionIndex(model)

  modified <- model

  for (i in seq_along(modified)) {

    if (modified[[i]]$kind == "variable")
      modified[[i]]$label <- paste0(
        "changed-", modified[[i]]$id
      )
  }

  modified <- c(modified[1L], rev(modified[-1L]))

  changed <- .saraRegressionExpansionIndex(modified)

  expect_identical(changed$status, "indexed")

  for (id in c("5", "6", "7"))
    expect_identical(
      .saraRegressionExpansionIdentity(original, id)$key,
      .saraRegressionExpansionIdentity(changed, id)$key
    )
})

test_that("invalid inputs and degree capacity are protected", {

  expect_identical(
    .saraRegressionExpansionIndex(NULL)$code,
    "invalid_model"
  )

  index <- .saraRegressionExpansionIndex(model)

  expect_identical(
    .saraRegressionExpansionIdentity(index, "999")$code,
    "unknown_expansion_term"
  )

  expect_identical(
    .saraRegressionExpansionIdentity(list(), "5")$code,
    "invalid_expansion_index"
  )

  overflow <- .saraRegressionSpecResult(
    product(list(
      power("2", .Machine$integer.max),
      power("2")
    ))
  )

  expect_identical(overflow$status, "resource_limit")
  expect_identical(
    overflow$code,
    "expansion_degree_capacity"
  )
})

test_that("empty specifications are indexable", {

  empty <- .saraRegressionSpecEmpty(
    "expansion-test", "fixture"
  )$model

  index <- .saraRegressionExpansionIndex(empty)

  expect_identical(index$status, "indexed")
  expect_length(index$terms, 0L)
  expect_length(index$atoms, 0L)
  expect_length(index$requests, 0L)
  expect_length(index$graph$blocks, 0L)
})
