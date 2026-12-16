sys.source(
  testthat::test_path(
    "fixtures", "regression-spec", "model-fixture.R"
  ),
  envir = environment()
)

plan <- .saraRegressionBuilderBasisPlan
aggregate_plan <- .saraRegressionBuilderAggregatePlan

budget <- 1e8

test_that("aggregate accounting uses a real canonical plan", {

  p <- plan(model, bindings, data, budget)

  r <- aggregate_plan(
    p, nrow(data), budget
  )

  expect_identical(
    r$status, "aggregate_planned"
  )

  expect_length(r$basis_costs, 2L)
  expect_length(r$component_costs, 3L)
  expect_length(r$block_costs, 1L)

  expect_gt(r$basis_bytes, 0)
  expect_gt(r$component_bytes, 0)
  expect_gt(r$block_bytes, 0)
  expect_gt(r$context_bytes, 0)

  expect_false(r$matrix_allocated)
  expect_false(r$fit_authorized)
})

test_that("aggregate total reconciles with all cost categories", {

  p <- plan(model, bindings, data, budget)

  r <- aggregate_plan(
    p, nrow(data), budget
  )

  expect_equal(
    r$estimated_bytes,
    sum(
      r$basis_bytes,
      r$component_bytes,
      r$block_bytes,
      r$context_bytes
    )
  )

  expect_equal(
    r$remaining_bytes,
    budget - r$estimated_bytes
  )

  expect_equal(
    r$basis_bytes,
    sum(vapply(
      r$basis_costs,
      function(x) x$estimated_bytes,
      0
    ))
  )

  expect_equal(
    r$component_bytes,
    sum(vapply(
      r$component_costs,
      function(x) x$estimated_bytes,
      0
    ))
  )
})

test_that("shared bases are counted only once", {

  p <- plan(model, bindings, data, budget)

  r <- aggregate_plan(
    p, nrow(data), budget
  )

  operand_count <- sum(vapply(
    p$components,
    function(x) length(x$operands),
    0L
  ))

  expect_equal(operand_count, 4L)
  expect_length(r$basis_costs, 2L)

  expect_identical(
    names(r$basis_costs),
    names(p$bases)
  )

  expect_equal(
    r$retained_basis_bytes,
    nrow(data) * 2 * 8
  )
})

test_that("individually affordable objects can exceed total budget", {

  p <- plan(model, bindings, data, budget)

  full <- aggregate_plan(
    p, nrow(data), budget
  )

  limit <- full$estimated_bytes - 1

  individual <- c(
    vapply(
      full$basis_costs,
      function(x) x$estimated_bytes,
      0
    ),
    vapply(
      full$component_costs,
      function(x) x$estimated_bytes,
      0
    ),
    vapply(
      full$block_costs,
      function(x) x$estimated_bytes,
      0
    )
  )

  expect_true(all(individual <= limit))

  r <- aggregate_plan(
    p, nrow(data), limit
  )

  expect_identical(r$status, "resource_limit")

  expect_identical(
    r$code,
    "aggregate_resource_budget_exceeded"
  )

  expect_identical(r$stage, "aggregate")
  expect_equal(r$remaining_bytes, -1)

  expect_false(r$matrix_allocated)
  expect_false(r$fit_authorized)
})

test_that("exact budget boundary is accepted", {

  p <- plan(model, bindings, data, budget)

  full <- aggregate_plan(
    p, nrow(data), budget
  )

  r <- aggregate_plan(
    p,
    nrow(data),
    full$estimated_bytes
  )

  expect_identical(
    r$status, "aggregate_planned"
  )

  expect_equal(r$remaining_bytes, 0)
})

test_that("individual resource failures are structured", {

  p <- plan(model, bindings, data, budget)

  r <- aggregate_plan(
    p, nrow(data), 1
  )

  expect_identical(r$status, "resource_limit")

  expect_identical(
    r$code,
    "builder_aggregate_stage_limit"
  )

  expect_identical(r$stage, "basis")
  expect_false(r$matrix_allocated)
  expect_false(r$fit_authorized)
})

test_that("analytic row count controls numerical costs", {

  p <- plan(model, bindings, data, budget)

  a <- aggregate_plan(
    p, nrow(data), budget
  )

  b <- aggregate_plan(
    p, 2L, budget
  )

  expect_identical(
    b$status, "aggregate_planned"
  )

  expect_equal(b$rows, 2)
  expect_lt(b$estimated_bytes, a$estimated_bytes)

  expect_equal(
    b$retained_basis_bytes,
    2 * 2 * 8
  )

  expect_identical(
    names(a$basis_costs),
    names(b$basis_costs)
  )
})

test_that("row counts cannot exceed runtime data", {

  p <- plan(model, bindings, data, budget)

  r <- aggregate_plan(
    p, nrow(data) + 1, budget
  )

  expect_identical(
    r$code, "invalid_analytic_row_count"
  )
})

test_that("covariance allocation is accounted separately", {

  p <- plan(model, bindings, data, budget)

  a <- aggregate_plan(
    p, nrow(data), budget,
    include_covariance = FALSE
  )

  b <- aggregate_plan(
    p, nrow(data), budget,
    include_covariance = TRUE
  )

  expected <- 4 * 4 * 8

  expect_equal(
    b$estimated_bytes - a$estimated_bytes,
    expected
  )

  expect_equal(
    b$block_costs[["4"]]$covariance_bytes,
    expected
  )

  expect_equal(a$basis_bytes, b$basis_bytes)
  expect_equal(
    a$component_bytes, b$component_bytes
  )
})

test_that("empty analytic samples can be planned without fitting", {

  p <- plan(model, bindings, data, budget)

  r <- aggregate_plan(p, 0, budget)

  expect_identical(
    r$status, "aggregate_planned"
  )

  expect_equal(r$rows, 0)
  expect_equal(r$retained_basis_bytes, 0)
  expect_equal(r$retained_component_bytes, 0)

  expect_false(r$fit_authorized)
})

test_that("invalid aggregate requests are rejected", {

  p <- plan(model, bindings, data, budget)

  expect_identical(
    aggregate_plan(list(), 4, budget)$code,
    "invalid_canonical_plan"
  )

  expect_identical(
    aggregate_plan(p, 4, 0)$code,
    "invalid_resource_budget"
  )

  expect_identical(
    aggregate_plan(p, 4, budget, NA)$code,
    "invalid_covariance_flag"
  )
})

test_that("aggregate planning is deterministic and immutable", {

  p <- plan(model, bindings, data, budget)

  before <- serialize(p, NULL)

  a <- aggregate_plan(
    p, nrow(data), budget
  )

  b <- aggregate_plan(
    p, nrow(data), budget
  )

  expect_identical(a, b)
  expect_identical(serialize(p, NULL), before)

  expect_identical(
    a$estimation,
    "conservative_sum"
  )
})

test_that("basis cost accounting supports all numerical families", {

  atoms <- list(
    list(
      family = "power",
      variable = "2",
      degree = 3,
      centered = FALSE
    ),
    list(
      family = "orthogonal",
      variable = "2",
      parameters = list(degree = 3L)
    ),
    list(
      family = "b_spline",
      variable = "2",
      parameters = list(
        mode = "automatic", df = 4L
      )
    ),
    list(
      family = "natural_spline",
      variable = "2",
      parameters = list(
        mode = "automatic", df = 4L
      )
    ),
    list(
      family = "factor",
      variable = "3"
    )
  )

  widths <- c(3, 3, 4, 4, 2)

  for (i in seq_along(atoms)) {

    atom <- atoms[[i]]

    b <- list(
      family = atom$family,
      atom = atom,
      width = widths[[i]],
      levels = c("A", "B", "C")
    )

    r <- .saraRegressionBuilderBasisCost(
      b, 100, budget
    )

    expect_identical(r$status, "planned")

    expect_equal(
      r$retained_bytes,
      100 * widths[[i]] * 8
    )

    expect_gte(
      r$estimated_bytes,
      r$retained_bytes
    )

    expect_false(r$matrix_allocated)
  }
})

test_that("exclusion bookkeeping contributes to aggregate costs", {

  p <- plan(model, bindings, data, budget)

  r <- aggregate_plan(
    p, nrow(data), budget
  )

  # Fixture: two single-operand components
  # and one two-operand interaction.
  expected_slots <- 1 + 1 + 2 + 1

  expect_equal(
    r$exclusion_records,
    nrow(data) * expected_slots
  )

  expect_equal(
    r$exclusion_bytes,
    r$exclusion_records * 256
  )

  expect_gte(
    r$context_bytes,
    r$exclusion_bytes
  )

  expect_equal(
    r$estimated_bytes,
    r$basis_bytes +
      r$component_bytes +
      r$block_bytes +
      r$context_bytes
  )
})

test_that("exclusion bookkeeping scales with analytic sample size", {

  p <- plan(model, bindings, data, budget)

  a <- aggregate_plan(
    p, 4L, budget
  )

  b <- aggregate_plan(
    p, 2L, budget
  )

  expect_equal(
    a$exclusion_records,
    2 * b$exclusion_records
  )

  expect_equal(
    a$exclusion_bytes,
    2 * b$exclusion_bytes
  )
})
