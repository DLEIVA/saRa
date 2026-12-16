sys.source(
  testthat::test_path(
    "fixtures", "regression-spec", "model-fixture.R"
  ),
  envir = environment()
)

plan <- .saraRegressionBuilderBasisPlan
evaluate <- .saraRegressionBuilderEvaluateIteration
select_operand <- .saraRegressionBuilderSelectOperand

budget <- 1e8

# Create polynomial variants of the real fixture.

change_term <- function(
    m, id, family, degree,
    variable = NULL,
    centered = FALSE) {

  i <- which(vapply(
    m,
    function(row)
      identical(row[["kind"]], "term") &&
      identical(row[["id"]], id),
    FALSE
  ))

  stopifnot(length(i) == 1L)

  m[[i]]$family <- family

  if (!is.null(variable)) {

    j <- which(vapply(
      m,
      function(row)
        identical(row[["kind"]], "operand") &&
        identical(row[["owner"]], id),
      FALSE
    ))

    stopifnot(length(j) == 1L)

    m[[j]]$target <- variable
  }

  m[[length(m) + 1L]] <- list(
    kind = "integer_parameter",
    owner = id,
    position = 1L,
    key = "degree",
    value = as.integer(degree)
  )

  if (centered)
    m[[length(m) + 1L]] <- list(
      kind = "bool_parameter",
      owner = id,
      position = 2L,
      key = "centered",
      value = TRUE
    )

  m
}

test_that("real fixture integrates numerical bases and components", {

  p <- plan(model, bindings, data, budget)

  ids <- seq_len(nrow(data)) + 100L

  r <- evaluate(
    p, data, ids, budget
  )

  expect_identical(
    r$status, "iteration_valid"
  )

  expect_equal(r$basis_count, 2L)
  expect_equal(r$component_count, 3L)
  expect_identical(r$original_id, ids)
  expect_true(all(r$row_valid))
  expect_length(r$invalid_ids, 0L)
  expect_length(r$deferred_errors, 0L)
  expect_false(r$fit_authorized)
})

test_that("real components equal independently calculated values", {

  p <- plan(model, bindings, data, budget)

  r <- evaluate(
    p, data, seq_len(nrow(data)), budget
  )

  for (key in names(p$components)) {

    component <- p$components[[key]]

    families <- vapply(
      component$operands,
      function(op) op$atom$family,
      ""
    )

    expected <- if (length(families) == 2L) {

      data$X * as.double(data$F == "b")

    } else if (families == "factor") {

      as.double(data$F == "b")

    } else {

      data$X
    }

    expect_equal(
      as.double(r$components[[key]]$matrix),
      as.double(expected)
    )
  }
})

test_that("component identities and provenance remain canonical", {

  p <- plan(model, bindings, data, budget)

  r <- evaluate(
    p, data, seq_len(nrow(data)), budget
  )

  expect_identical(
    names(r$components),
    names(p$components)
  )

  expect_identical(
    names(r$bases),
    names(p$bases)
  )

  for (key in names(p$components)) {

    expect_identical(
      r$components[[key]]$structural_provenance,
      p$components[[key]]$provenance
    )

    expect_equal(
      ncol(r$components[[key]]$matrix),
      p$components[[key]]$width
    )
  }
})

test_that("every numerical object preserves exact analytic IDs", {

  p <- plan(model, bindings, data, budget)

  ids <- c(104L, 102L, 107L, 101L)

  r <- evaluate(p, data, ids, budget)

  expect_identical(r$original_id, ids)

  for (b in r$bases)
    expect_identical(b$original_id, ids)

  for (component in r$components)
    expect_identical(
      component$original_id, ids
    )

  expect_equal(r$response, data$Y)
})

test_that("ordinary effective columns are not duplicated", {

  m <- change_term(
    model, "5", "ordinary", 3L
  )

  p <- plan(m, bindings, data, budget)

  r <- evaluate(
    p, data, seq_len(nrow(data)), budget
  )

  expect_identical(
    r$status, "iteration_valid"
  )

  expect_length(r$bases, 2L)
  expect_length(r$components, 7L)

  for (key in names(p$components)) {

    component <- p$components[[key]]

    if (length(component$operands) != 1L)
      next

    op <- component$operands[[1L]]

    if (op$atom$family != "power")
      next

    expect_equal(
      ncol(r$components[[key]]$matrix),
      1L
    )

    expect_equal(
      as.double(r$components[[key]]$matrix),
      as.double(data$X)^op$atom$degree
    )
  }
})

test_that("shared centered powers use one sample mean", {

  m <- change_term(
    model, "5", "ordinary", 3L,
    centered = TRUE
  )

  p <- plan(m, bindings, data, budget)

  r <- evaluate(
    p, data, seq_len(nrow(data)), budget
  )

  b <- Filter(
    function(b) b$basis$family == "ordinary",
    r$bases
  )

  expect_length(b, 1L)

  expect_equal(
    b[[1L]]$basis$center,
    mean(data$X)
  )

  expect_equal(
    as.double(b[[1L]]$matrix[, 3L]),
    (data$X - mean(data$X))^3
  )
})

test_that("unused overflowing powers do not invalidate lower powers", {

  ids <- 101:103

  b <- .saraRegressionBuilderPowerFit(
    c(1e200, 2, 3),
    2L, FALSE, budget
  )

  b$original_id <- ids

  a <- select_operand(
    list(
      columns = 1L,
      width = 1,
      basis_key = "power"
    ),
    b, ids
  )

  c <- select_operand(
    list(
      columns = 2L,
      width = 1,
      basis_key = "power"
    ),
    b, ids
  )

  expect_true(all(a$row_valid))

  expect_identical(
    c$row_valid,
    c(FALSE, TRUE, TRUE)
  )

  expect_equal(
    as.double(a$matrix[1L, 1L]),
    1e200
  )
})

test_that("equal row counts cannot bypass exact ID validation", {

  b <- .saraRegressionBuilderPowerFit(
    1:3, 2L, FALSE, budget
  )

  b$original_id <- 101:103

  r <- select_operand(
    list(
      columns = 1L,
      width = 1,
      basis_key = "power"
    ),
    b,
    c(103L, 102L, 101L)
  )

  expect_identical(
    r$code,
    "incompatible_operand_sample"
  )
})

test_that("aggregate resource gate is mandatory", {

  p <- plan(model, bindings, data, budget)

  r <- evaluate(
    p, data, seq_len(nrow(data)), 1
  )

  expect_identical(
    r$status, "resource_limit"
  )

  expect_identical(
    r$code,
    "builder_iteration_resource_blocked"
  )

  expect_false(r$matrix_allocated)
  expect_null(r[["bases"]])
  expect_false(r$fit_authorized)
})

test_that("analytic IDs must be unique and aligned", {

  p <- plan(model, bindings, data, budget)

  a <- evaluate(
    p, data, rep(101L, nrow(data)),
    budget
  )

  b <- evaluate(
    p, data, 101L, budget
  )

  expect_identical(
    a$code, "invalid_analytic_ids"
  )

  expect_identical(
    b$code, "invalid_analytic_ids"
  )
})

test_that("missing analytic columns are rejected", {

  p <- plan(model, bindings, data, budget)

  d <- data
  d$X <- NULL

  r <- evaluate(
    p, d, seq_len(nrow(d)), budget
  )

  expect_identical(
    r$code, "missing_analytic_columns"
  )
})

test_that("empty analytic samples cannot authorize fitting", {

  p <- plan(model, bindings, data, budget)

  r <- evaluate(
    p, data[FALSE, , drop = FALSE],
    integer(), budget
  )

  expect_identical(
    r$status, "empty_sample"
  )

  expect_false(r$fit_authorized)
})

test_that("T32 integrated overflow preserves original row identity", {

  m <- change_term(
    model, "5", "ordinary", 2L
  )

  d <- data
  d$X <- as.double(d$X)
  d$X[1L] <- 1e200

  p <- plan(m, bindings, d, budget)

  ids <- seq_len(nrow(d)) + 100L

  r <- evaluate(p, d, ids, budget)

  expect_identical(
    r$status, "iteration_exclusions"
  )

  expect_identical(
    r$invalid_ids, ids[1L]
  )

  expect_identical(
    r$original_id, ids
  )

  expect_true(all(
    r$exclusions$original_id == ids[1L]
  ))

  expect_true(all(
    r$exclusions$reason ==
      "invalid_transform"
  ))

  expect_false(r$fit_authorized)
})

test_that("T51 provisional global errors do not hide individual overflow", {

  m <- change_term(
    model, "5", "ordinary", 2L
  )

  m <- change_term(
    m, "6", "orthogonal", 2L,
    variable = "2"
  )

  d <- data[
    rep(1L, 6L),
    ,
    drop = FALSE
  ]

  rownames(d) <- NULL

  d$X <- c(1:5, 1e200)
  d$Y <- as.double(1:6)

  p <- plan(m, bindings, d, budget)

  expect_identical(
    p$status, "basis_planned"
  )

  r <- evaluate(
    p, d, 101:106, budget
  )

  expect_identical(
    r$status, "iteration_exclusions"
  )

  expect_identical(
    r$invalid_ids, 106L
  )

  expect_identical(
    r$original_id, 101:106
  )

  expect_false(r$fit_authorized)

  # Simulate the next iteration externally.
  # Automatic stabilization is C.3-B.

  stable <- evaluate(
    p,
    d[r$row_valid, , drop = FALSE],
    r$original_id[r$row_valid],
    budget
  )

  expect_identical(
    stable$status, "iteration_valid"
  )

  expect_identical(
    stable$original_id, 101:105
  )

  expect_length(
    stable$deferred_errors, 0L
  )

  b <- Filter(
    function(b)
      b$basis$family == "orthogonal",
    stable$bases
  )[[1L]]

  expect_equal(
    as.double(b$matrix),
    as.double(stats::poly(1:5, 2L)),
    tolerance = 1e-12
  )

  expect_identical(
    b$original_id, 101:105
  )
})

test_that("T52 global failure supplies no arbitrary exclusions", {

  m <- change_term(
    model, "5", "orthogonal", 3L
  )

  d <- data
  d$X <- rep(
    1:3, length.out = nrow(d)
  )

  p <- plan(m, bindings, d, budget)

  ids <- seq_len(nrow(d)) + 100L

  r <- evaluate(p, d, ids, budget)

  expect_identical(
    r$status, "iteration_global_error"
  )

  expect_length(r$invalid_ids, 0L)

  expect_true(all(r$row_valid))

  expect_length(r$deferred_errors, 1L)

  expect_identical(
    r$deferred_errors[[1L]]$code,
    "insufficient_distinct_values"
  )

  expect_identical(r$original_id, ids)
  expect_false(r$fit_authorized)
})

test_that("evaluation is deterministic", {

  p <- plan(model, bindings, data, budget)

  ids <- seq_len(nrow(data))

  a <- evaluate(p, data, ids, budget)
  b <- evaluate(p, data, ids, budget)

  expect_identical(a, b)
})

test_that("T51 exclusions do not depend on basis evaluation order", {

  m <- change_term(
    model, "5", "ordinary", 2L
  )

  m <- change_term(
    m, "6", "orthogonal", 2L,
    variable = "2"
  )

  d <- data[rep(1L, 6L), , drop = FALSE]

  rownames(d) <- NULL

  d$X <- c(1:5, 1e200)
  d$Y <- as.double(1:6)

  p <- plan(m, bindings, d, budget)

  a <- evaluate(p, d, 101:106, budget)

  reversed <- p

  reversed$bases <- rev(reversed$bases)
  reversed$components <- rev(reversed$components)

  b <- evaluate(
    reversed, d, 101:106, budget
  )

  expect_identical(
    a$status, "iteration_exclusions"
  )

  expect_identical(a$status, b$status)
  expect_identical(a$invalid_ids, 106L)
  expect_identical(a$invalid_ids, b$invalid_ids)
  expect_identical(a$row_valid, b$row_valid)
  expect_identical(a$exclusions, b$exclusions)

  expect_setequal(
    names(a$deferred_errors),
    names(b$deferred_errors)
  )

  expect_setequal(
    a$unavailable_components,
    b$unavailable_components
  )
})

test_that("multiple exclusion reasons survive the same iteration", {

  m <- change_term(
    model, "5", "ordinary", 3L
  )

  d <- data
  d$X <- as.double(d$X)

  d$X[1L] <- 1e200
  d$X[2L] <- -1e200

  ids <- seq_len(nrow(d)) + 100L

  p <- plan(m, bindings, d, budget)

  r <- evaluate(p, d, ids, budget)

  expect_identical(
    r$status, "iteration_exclusions"
  )

  expect_identical(
    r$invalid_ids, ids[1:2]
  )

  for (id in ids[1:2]) {

    reasons <- r$exclusions[
      r$exclusions$original_id == id,
      , drop = FALSE
    ]

    expect_gt(nrow(reasons), 1L)

    expect_gt(
      length(unique(reasons$key)), 1L
    )

    expect_true(all(
      reasons$reason == "invalid_transform"
    ))
  }

  expect_identical(
    r$original_id, ids
  )
})

test_that("static errors are not classified as sample dependent", {

  defer <- .saraRegressionBuilderDeferredError

  orthogonal <- list(
    family = "orthogonal"
  )

  expect_true(defer(
    orthogonal,
    list(code = "insufficient_distinct_values")
  ))

  expect_true(defer(
    orthogonal,
    list(code = "orthogonal_construction_failed")
  ))

  expect_false(defer(
    orthogonal,
    list(code = "basis_resource_limit")
  ))

  expect_false(defer(
    orthogonal,
    list(code = "invalid_orthogonal_degree")
  ))

  manual <- list(
    family = "natural_spline",
    atom = list(
      parameters = list(
        mode = "manual",
        knot = c(-0.4, 0.4),
        lower = -1,
        upper = 1
      )
    )
  )

  expect_false(defer(
    manual,
    list(code = "invalid_spline_boundary")
  ))

  expect_false(defer(
    manual,
    list(code = "invalid_spline_knots")
  ))

  automatic <- manual

  automatic$atom$parameters <- list(
    mode = "automatic", df = 4L
  )

  expect_true(defer(
    automatic,
    list(code = "invalid_spline_knots")
  ))

  expect_true(defer(
    automatic,
    list(code = "invalid_spline_boundary")
  ))
})

test_that("small planning counts cannot bypass actual iteration budget", {

  p <- plan(
    model, bindings, data, budget,
    analytic_rows = 1L
  )

  small <- .saraRegressionBuilderAggregatePlan(
    p, 1L, budget
  )

  large <- .saraRegressionBuilderAggregatePlan(
    p, nrow(data), budget
  )

  expect_lt(
    small$estimated_bytes,
    large$estimated_bytes
  )

  r <- evaluate(
    p, data, seq_len(nrow(data)),
    small$estimated_bytes
  )

  expect_identical(
    r$status, "resource_limit"
  )

  expect_false(r$matrix_allocated)
  expect_null(r[["bases"]])
  expect_false(r$fit_authorized)
})
