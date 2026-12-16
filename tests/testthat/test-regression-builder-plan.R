sys.source(
  testthat::test_path(
    "fixtures", "regression-spec", "model-fixture.R"
  ),
  envir = environment()
)

plan <- .saraRegressionBuilderBasisPlan
identity <- .saraRegressionBuilderBasisIdentity

budget <- 1e8

# Modify an existing term without changing its ID.
# Fixtures remain subject to ordinary validation.
polynomial_model <- function(
    degree,
    family = "ordinary",
    centered = FALSE) {

  m <- make_model()

  i <- which(vapply(
    m,
    function(row) {
      identical(row[["kind"]], "term") &&
        identical(row[["id"]], "5")
    },
    FALSE
  ))

  stopifnot(length(i) == 1L)

  m[[i]]$family <- family

  m[[length(m) + 1L]] <- list(
    kind = "integer_parameter",
    owner = "5",
    position = 1L,
    key = "degree",
    value = as.integer(degree)
  )

  if (family == "ordinary" && centered)
    m[[length(m) + 1L]] <- list(
      kind = "bool_parameter",
      owner = "5",
      position = 2L,
      key = "centered",
      value = TRUE
    )

  m
}

test_that("real fixture produces a canonical numerical plan", {

  r <- plan(model, bindings, data, budget)

  expect_identical(r$status, "basis_planned")
  expect_length(r$bases, 2L)
  expect_length(r$components, 3L)
  expect_length(r$blocks, 1L)

  expect_equal(r$blocks[["4"]]$columns, 4)

  expect_identical(r$response, "Y")
  expect_identical(r$covariates, "X")
  expect_identical(r$factors, "F")

  expect_false(r$matrix_allocated)
  expect_false(r$fit_authorized)
})

test_that("factor cardinalities come from semantic resolution", {

  r <- plan(model, bindings, data, budget)

  expect_equal(
    r$factor_levels[["3"]], 2L
  )

  b <- Filter(
    function(b) b$family == "factor",
    r$bases
  )[[1L]]

  expect_identical(b$levels, c("a", "b"))
  expect_identical(b$reference, "a")
  expect_equal(b$width, 1)
  expect_equal(b$column, 3L)
})

test_that("canonical operand order follows structural expansion", {

  r <- plan(model, bindings, data, budget)

  key <- names(Filter(
    function(c) length(c$operands) == 2L,
    r$components
  ))

  expect_length(key, 1L)

  component <- r$components[[key]]

  families <- vapply(
    component$operands,
    function(op) op$atom$family,
    ""
  )

  expect_identical(
    families, c("factor", "power")
  )

  expect_equal(component$width, 1)
})

test_that("provenance and block order remain unchanged", {

  r <- plan(model, bindings, data, budget)

  expect_identical(
    names(r$components),
    names(r$expansion$components)
  )

  expect_identical(
    r$blocks[["4"]]$prefix,
    r$expansion$blocks[["4"]]$prefix
  )

  for (key in names(r$components)) {

    expect_identical(
      r$components[[key]]$provenance,
      r$expansion$components[[key]]$provenance
    )
  }
})

test_that("ordinary effective powers share one basis", {

  r <- plan(
    polynomial_model(3L),
    bindings, data, budget
  )

  expect_identical(r$status, "basis_planned")
  expect_length(r$bases, 2L)

  b <- Filter(
    function(b) b$family == "power",
    r$bases
  )[[1L]]

  expect_equal(b$width, 3)
  expect_equal(b$atom$degree, 3)
  expect_equal(r$blocks[["4"]]$columns, 8)

  expect_length(r$components, 7L)
})

test_that("each effective ordinary atom selects only its exponent", {

  r <- plan(
    polynomial_model(3L),
    bindings, data, budget
  )

  selected <- integer()
  keys <- character()

  for (component in r$components) {

    for (op in component$operands) {

      if (op$atom$family == "power") {

        expect_length(op$columns, 1L)

        expect_equal(
          op$columns,
          op$atom$degree
        )

        expect_equal(op$width, 1)

        selected <- c(selected, op$columns)
        keys <- c(keys, op$basis_key)
      }
    }
  }

  expect_equal(sort(unique(selected)), 1:3)
  expect_length(unique(keys), 1L)
})

test_that("centering conventions have independent identities", {

  a <- list(
    family = "power",
    variable = "2",
    degree = 1,
    centered = FALSE
  )

  b <- a
  b$degree <- 5

  c <- a
  c$centered <- TRUE

  expect_identical(identity(a), identity(b))
  expect_false(identical(identity(a), identity(c)))
})

test_that("centered ordinary components share their own basis", {

  r <- plan(
    polynomial_model(
      3L, centered = TRUE
    ),
    bindings, data, budget
  )

  expect_identical(r$status, "basis_planned")

  b <- Filter(
    function(b) b$family == "power",
    r$bases
  )[[1L]]

  expect_true(b$atom$centered)
  expect_equal(b$width, 3)
  expect_equal(r$blocks[["4"]]$columns, 8)
})

test_that("orthogonal atoms retain all basis columns", {

  r <- plan(
    polynomial_model(3L, "orthogonal"),
    bindings, data, budget
  )

  expect_identical(r$status, "basis_planned")
  expect_length(r$bases, 2L)
  expect_length(r$components, 3L)

  for (component in r$components) {

    for (op in component$operands) {

      if (op$atom$family == "orthogonal") {

        expect_equal(op$columns, 1:3)
        expect_equal(op$width, 3)
      }
    }
  }

  expect_equal(r$blocks[["4"]]$columns, 8)
})

test_that("functional parameters remain part of basis identity", {

  a <- list(
    family = "orthogonal",
    variable = "2",
    parameters = list(degree = 2L)
  )

  b <- a
  b$parameters$degree <- 3L

  expect_false(identical(
    identity(a), identity(b)
  ))

  a <- list(
    family = "natural_spline",
    variable = "2",
    parameters = list(
      mode = "manual",
      knot = c(-0.4, 0.4)
    )
  )

  b <- a
  b$parameters$knot <- c(-0.2, 0.5)

  expect_false(identical(
    identity(a), identity(b)
  ))
})

test_that("different variables never share basis identities", {

  a <- list(
    family = "power",
    variable = "2",
    degree = 1,
    centered = FALSE
  )

  b <- a
  b$variable <- "20"

  expect_false(identical(
    identity(a), identity(b)
  ))
})

test_that("unresolved semantic references block planning", {

  altered <- data
  altered[["X"]] <- NULL

  r <- plan(
    model, bindings, altered, budget
  )

  expect_identical(r$status, "blocked")

  expect_identical(
    r$code,
    "builder_resolution_not_ready"
  )

  expect_false(r$matrix_allocated)
  expect_false(r$fit_authorized)
})

test_that("preflight is mandatory before basis planning", {

  r <- plan(
    model, bindings, data, 1
  )

  expect_identical(r$status, "resource_limit")

  expect_identical(
    r$code, "builder_preflight_blocked"
  )

  expect_null(r[["bases"]])
  expect_false(r$matrix_allocated)
  expect_false(r$fit_authorized)
})

test_that("basis planning is deterministic", {

  a <- plan(model, bindings, data, budget)
  b <- plan(model, bindings, data, budget)

  expect_identical(a, b)
})

test_that("basis planning does not mutate input objects", {

  before <- serialize(
    list(model, bindings, data), NULL
  )

  r <- plan(model, bindings, data, budget)

  expect_identical(
    serialize(list(model, bindings, data), NULL),
    before
  )

  expect_identical(r$status, "basis_planned")
})

test_that("analytic count avoids unnecessary runtime budget rejection", {

  full <- plan(
    model, bindings, data, budget
  )

  small <- plan(
    model, bindings, data, budget,
    analytic_rows = 2L
  )

  expect_identical(small$status, "basis_planned")
  expect_equal(small$runtime_rows, nrow(data))
  expect_equal(small$planning_rows, 2)

  expect_equal(
    small$preflight$exact$blocks[["4"]]$rows,
    2
  )

  expect_lt(
    small$preflight$exact$aggregate_bytes,
    full$preflight$exact$aggregate_bytes
  )

  limit <- small$preflight$exact$aggregate_bytes

  a <- plan(
    model, bindings, data, limit
  )

  b <- plan(
    model, bindings, data, limit,
    analytic_rows = 2L
  )

  expect_identical(a$status, "resource_limit")
  expect_identical(b$status, "basis_planned")

  expect_identical(
    names(full$components),
    names(small$components)
  )
})

test_that("invalid analytic planning counts are rejected", {

  r <- plan(
    model, bindings, data, budget,
    analytic_rows = nrow(data) + 1L
  )

  expect_identical(
    r$code, "invalid_analytic_row_count"
  )

  for (n in list(-1, 1.5, Inf, NA_real_)) {

    r <- plan(
      model, bindings, data, budget,
      analytic_rows = n
    )

    expect_identical(r$status, "invalid")
  }
})
