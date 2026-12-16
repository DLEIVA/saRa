sys.source(
  testthat::test_path(
    "fixtures", "regression-spec", "model-fixture.R"
  ),
  envir = environment()
)

prepare_sample <- .saraRegressionBuilderPrepareSample
requirements <- .saraRegressionBuilderRequiredVariables

budget <- 1e8

test_that("required variables are identified without expansion", {

  r <- requirements(model)

  expect_identical(
    r$status, "requirements_identified"
  )

  expect_identical(r$response, "1")

  expect_identical(
    r$predictor_variables, c("2", "3")
  )

  expect_identical(
    r$required_variables, c("1", "2", "3")
  )

  expect_false(r$expansion_materialized)
  expect_false(r$matrix_allocated)
  expect_false(r$fit_authorized)
})

test_that("provisional sample integrates F1-B and the canonical plan", {

  ids <- 101:104

  r <- prepare_sample(
    model, bindings, data,
    ids, rep(TRUE, 4L), budget
  )

  expect_identical(
    r$status, "sample_prepared"
  )

  expect_identical(
    r$sample$original_id, ids
  )

  expect_equal(r$sample$response, data$Y)

  expect_equal(r$plan$planning_rows, 4)

  expect_identical(
    r$resources$status, "aggregate_planned"
  )

  expect_equal(r$resources$rows, 4)

  expect_false(r$matrix_allocated)
  expect_false(r$fit_authorized)

  expect_false(
    r$execution_context_authorized
  )
})

test_that("historical F1-B results remain unchanged", {

  ids <- 101:104
  active <- c(TRUE, FALSE, TRUE, TRUE)

  r <- prepare_sample(
    model, bindings, data,
    ids, active, budget
  )

  reference <- .saraRegressionPrepare(
    data,
    response = "Y",
    covariates = "X",
    factors = "F",
    original_id = ids,
    active = active
  )

  expect_identical(
    r$initial, reference
  )

  expect_identical(
    r$sample$original_id,
    c(101L, 103L, 104L)
  )

  expect_identical(
    r$initial$masks$active, active
  )
})

test_that("missing predictors and response have different reasons", {

  d <- data
  d$Y[2L] <- NA_real_
  d$X[3L] <- NA_real_

  r <- prepare_sample(
    model, bindings, d,
    101:104, rep(TRUE, 4L), budget
  )

  expect_identical(
    r$status, "sample_prepared"
  )

  expect_identical(
    r$sample$original_id,
    c(101L, 104L)
  )

  expect_identical(
    r$rows$primary,
    c(
      "valid",
      "invalid_response",
      "invalid_predictor",
      "valid"
    )
  )

  expect_equal(r$plan$planning_rows, 2)

  # Missing response alone retains potential
  # candidature in the historical F1-B result.
  expect_true(
    102L %in% r$initial$candidates$original_id
  )

  expect_false(
    103L %in% r$initial$candidates$original_id
  )
})

test_that("original order is restored with explicit universe IDs", {

  ids <- c(104L, 101L, 103L, 102L)

  r <- prepare_sample(
    model, bindings, data,
    ids, rep(TRUE, 4L), budget,
    original_ids = 101:104
  )

  expect_identical(
    r$status, "sample_prepared"
  )

  expect_identical(
    r$sample$original_id,
    101:104
  )

  expect_identical(
    r$sample$order_basis, "original"
  )

  expect_equal(
    r$sample$data$X,
    data$X[match(101:104, ids)]
  )

  expect_equal(
    r$sample$response,
    data$Y[match(101:104, ids)]
  )

  expect_identical(
    r$rows$analytic_position, 1:4
  )

  # F1-B remains in its historical runtime order.
  expect_identical(
    r$initial$analysis$original_id, ids
  )
})

test_that("omitted universe rows remain filtered", {

  ids <- c(104L, 101L, 103L, 102L)

  r <- prepare_sample(
    model, bindings, data,
    ids, c(TRUE, FALSE, TRUE, TRUE),
    budget,
    original_ids = 101:105
  )

  expect_identical(
    r$sample$original_id,
    c(102L, 103L, 104L)
  )

  expect_identical(
    r$rows$original_id, 101:105
  )

  expect_identical(
    r$rows$primary,
    c(
      "filtered",
      "valid", "valid", "valid",
      "filtered"
    )
  )

  expect_identical(
    r$rows$analytic_position,
    c(NA_integer_, 1L, 2L, 3L, NA_integer_)
  )

  expect_true(
    all(c(101L, 105L) %in%
      r$initial$exclusions$original_id)
  )
})

test_that("without an original universe runtime order is retained", {

  ids <- c(104L, 101L, 103L, 102L)

  r <- prepare_sample(
    model, bindings, data,
    ids, rep(TRUE, 4L), budget
  )

  expect_identical(
    r$sample$order_basis, "runtime_only"
  )

  expect_identical(
    r$sample$original_id, ids
  )

  expect_equal(
    r$sample$response, data$Y
  )
})

test_that("empty provisional samples stop without numerical planning", {

  r <- prepare_sample(
    model, bindings, data,
    101:104, rep(FALSE, 4L), budget
  )

  expect_identical(
    r$status, "empty_sample"
  )

  expect_length(
    r$sample$original_id, 0L
  )

  expect_equal(nrow(r$sample$data), 0)

  expect_null(r[["plan"]])
  expect_null(r[["resources"]])
  expect_false(r$matrix_allocated)
  expect_false(r$fit_authorized)
})

test_that("duplicate runtime IDs are rejected by F1-B", {

  r <- prepare_sample(
    model, bindings, data,
    c(101L, 101L, 103L, 104L),
    rep(TRUE, 4L), budget
  )

  expect_identical(
    r$status, "invalid_input"
  )

  expect_identical(
    r$diagnostic$code, "invalid_ids"
  )

  expect_false(r$fit_authorized)
})

test_that("unresolved semantic references block preparation", {

  d <- data
  d$X <- NULL

  r <- prepare_sample(
    model, bindings, d,
    101:104, rep(TRUE, 4L), budget
  )

  expect_identical(r$status, "blocked")

  expect_identical(
    r$code, "builder_resolution_not_ready"
  )

  expect_false(r$fit_authorized)
})

test_that("sample resources use the actual provisional row count", {

  full <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  small <- prepare_sample(
    model, bindings, data,
    101:104,
    c(TRUE, TRUE, FALSE, FALSE),
    budget
  )

  expect_equal(full$plan$planning_rows, 4)

  expect_equal(small$plan$planning_rows, 2)

  expect_equal(small$resources$rows, 2)

  expect_lt(
    small$resources$estimated_bytes,
    full$resources$estimated_bytes
  )

  limit <- small$resources$estimated_bytes

  a <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), limit
  )

  b <- prepare_sample(
    model, bindings, data,
    101:104,
    c(TRUE, TRUE, FALSE, FALSE),
    limit
  )

  expect_identical(a$status, "resource_limit")

  expect_identical(
    b$status, "sample_prepared"
  )
})

test_that("resource failure never authorizes numerical work", {

  r <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), 1
  )

  expect_identical(
    r$status, "resource_limit"
  )

  expect_false(r$matrix_allocated)
  expect_false(r$fit_authorized)
})

test_that("preparation preserves multiple historical exclusion reasons", {

  d <- data

  d$X[1L] <- NA_real_
  d$Y[1L] <- NA_real_

  r <- prepare_sample(
    model, bindings, d,
    101:104,
    c(FALSE, TRUE, TRUE, TRUE),
    budget
  )

  reasons <- r$initial$exclusions[
    r$initial$exclusions$original_id == 101L,
    "reason"
  ]

  expect_setequal(
    reasons,
    c(
      "filtered",
      "invalid_predictor",
      "invalid_response"
    )
  )

  expect_identical(
    r$rows$primary[1L], "filtered"
  )
})

test_that("preparation is deterministic and does not mutate inputs", {

  before <- serialize(
    list(model, bindings, data), NULL
  )

  a <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  b <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  expect_identical(a, b)

  expect_identical(
    serialize(list(model, bindings, data), NULL),
    before
  )
})

make_multiblock_model <- function() {

  m <- make_model()

  m[[1L]]$counter <- "12"

  for (i in seq_along(m)) {

    row <- m[[i]]

    if (!identical(row[["kind"]], "request"))
      next

    if (row$id == "9") {

      m[[i]]$block <- "11"
      m[[i]]$position <- 1L

    } else if (row$id == "10") {

      m[[i]]$block <- "11"
      m[[i]]$position <- 2L
    }
  }

  m <- c(
    m,
    list(
      list(
        kind = "block",
        id = "11",
        position = 2L,
        label = "Block 2"
      ),
      list(
        kind = "variable",
        id = "12",
        label = "Z",
        role = "covariate"
      ),
      list(
        kind = "event",
        operation = "op1",
        position = 11L,
        target = "11",
        change = "create"
      ),
      list(
        kind = "event",
        operation = "op1",
        position = 12L,
        target = "12",
        change = "create"
      )
    )
  )

  checked <- .saraRegressionSpecValidate(m)

  if (is.null(checked[["model"]])) {

    print(checked)

    stop("Invalid multiblock fixture")
  }

  checked$model
}

test_that("later block predictors determine the common sample", {

  m <- make_multiblock_model()

  b <- c(
    bindings,
    list(list(
      variable = "12",
      name = "Z"
    ))
  )

  d <- data

  d$F[2L] <- NA
  d$Z <- c(NA_real_, 2, 3, 4)

  r <- prepare_sample(
    m, b, d,
    101:104, rep(TRUE, 4L), budget
  )

  expect_identical(
    r$status, "sample_prepared"
  )

  expect_identical(
    r$sample$original_id,
    c(101L, 103L, 104L)
  )

  expect_identical(
    r$requirements$required_variables,
    c("1", "2", "3")
  )

  expect_false(
    "12" %in%
      r$requirements$required_variables
  )

  expect_false(
    "Z" %in% names(r$sample$data)
  )

  expect_identical(
    names(r$plan$blocks),
    c("4", "11")
  )

  expect_equal(
    r$plan$blocks[["4"]]$columns, 2
  )

  expect_equal(
    r$plan$blocks[["11"]]$columns, 4
  )

  expect_equal(
    r$plan$preflight$exact$
      blocks[["4"]]$rows, 3
  )

  expect_equal(
    r$plan$preflight$exact$
      blocks[["11"]]$rows, 3
  )

  expect_identical(
    r$rows$primary,
    c(
      "valid",
      "invalid_predictor",
      "valid",
      "valid"
    )
  )

  s <- .saraRegressionBuilderStabilizeSample(
    r, budget
  )

  expect_identical(
    s$status, "sample_stable"
  )

  expect_identical(
    s$sample$original_id,
    c(101L, 103L, 104L)
  )

  for (component in s$evaluation$components)
    expect_identical(
      component$original_id,
      s$sample$original_id
    )
})

test_that("unused covariate missingness never changes the sample", {

  m <- make_multiblock_model()

  b <- c(
    bindings,
    list(list(
      variable = "12",
      name = "Z"
    ))
  )

  d <- data

  d$Z <- rep(NA_real_, nrow(d))

  a <- prepare_sample(
    m, b, d,
    101:104, rep(TRUE, 4L), budget
  )

  d$Z <- c(1, 2, 3, 4)

  z <- prepare_sample(
    m, b, d,
    101:104, rep(TRUE, 4L), budget
  )

  expect_identical(
    a$status, "sample_prepared"
  )

  expect_identical(
    z$status, "sample_prepared"
  )

  expect_identical(a$sample, z$sample)

  expect_identical(
    a$initial$masks,
    z$initial$masks
  )

  expect_identical(
    a$sample$original_id, 101:104
  )
})
