# Reuse previously validated fixture definitions.
# Do not rerun their test groups here.

fixtures <- new.env(parent = environment())

fixtures$test_that <- function(...)
  invisible(NULL)

sys.source(
  testthat::test_path(
    "test-regression-builder-matrices.R"
  ),
  envir = fixtures
)

capture <- .saraRegressionBuilderPredictionCapture
universe <- .saraRegressionBuilderPredictionUniverse
candidates <- .saraRegressionBuilderInitialCandidates
requirements <- .saraRegressionBuilderBlockRequirements

budget <- 1e8

capture_fixture <- function(
    m = fixtures$multiblock(),
    d = fixtures$marginality_data(),
    b = fixtures$bindings,
    ids = seq_len(nrow(d)) + 100L,
    active = rep(TRUE, nrow(d)),
    original_ids = ids,
    limit = budget) {

  capture(
    model = m,
    bindings = b,
    data = d,
    original_id = ids,
    active = active,
    original_ids = original_ids,
    byte_budget = limit
  )
}

prediction_fixture <- function() {

  d <- fixtures$marginality_data()

  d$F[3L] <- NA
  d$Y[7L] <- NA_real_

  active <- rep(TRUE, nrow(d))
  active[2L] <- FALSE

  capture_fixture(
    d = d,
    active = active
  )
}

test_that("prediction capture retains the original execution input", {

  c <- prediction_fixture()

  expect_identical(
    c$status,
    "prediction_input_captured"
  )

  expect_type(c$snapshot, "raw")

  input <- unserialize(c$snapshot)

  expect_equal(nrow(input$data), 18L)
  expect_identical(input$original_id, 101:118)

  expect_true(is.na(input$data$F[3L]))
  expect_true(is.na(input$data$Y[7L]))
  expect_false(input$active[2L])

  expect_identical(
    c$stabilized$status,
    "sample_stable"
  )

  expect_length(
    c$stabilized$sample$original_id, 15L
  )

  expect_false(c$fit_authorized)
  expect_false(c$output_authorized)
  expect_false(c$execution_context_authorized)
})

test_that("prediction universe preserves rows excluded from fitting", {

  c <- prediction_fixture()

  u <- universe(c, budget)

  expect_identical(
    u$status,
    "prediction_universe_prepared"
  )

  expect_identical(u$original_id, 101:118)

  expect_equal(sum(u$active), 17L)
  expect_equal(sum(u$analysis), 15L)

  expect_false(u$active[2L])

  expect_true(u$active[3L])
  expect_false(u$analysis[3L])

  expect_true(u$active[7L])
  expect_false(u$analysis[7L])

  expect_identical(
    u$original_id[u$analysis],
    c$stabilized$sample$original_id
  )

  expect_false(u$output_authorized)
})

test_that("requirements are derived from effective cumulative terms", {

  c <- prediction_fixture()

  p <- requirements(
    c$stabilized$preparation$plan
  )

  expect_identical(
    p$status,
    "block_requirements_identified"
  )

  expect_identical(
    names(p$blocks), c("4", "11")
  )

  expect_identical(
    p$blocks[["4"]]$columns,
    "X"
  )

  expect_setequal(
    p$blocks[["11"]]$columns,
    c("X", "F")
  )

  expect_length(
    p$blocks[["4"]]$basis_keys, 1L
  )

  expect_length(
    p$blocks[["11"]]$basis_keys, 2L
  )

  expect_equal(
    p$blocks[["4"]]$width, 2
  )

  expect_equal(
    p$blocks[["11"]]$width, 4
  )
})

test_that("initial candidature is specific to each cumulative block", {

  c <- prediction_fixture()

  u <- universe(c, budget)

  r <- candidates(u, budget)

  expect_identical(
    r$status,
    "initial_candidates_prepared"
  )

  a <- r$blocks[["4"]]
  b <- r$blocks[["11"]]

  expect_length(a$candidate_ids, 17L)
  expect_length(b$candidate_ids, 16L)

  expect_true(103L %in% a$candidate_ids)
  expect_false(103L %in% b$candidate_ids)

  expect_true(107L %in% a$candidate_ids)
  expect_true(107L %in% b$candidate_ids)

  expect_false(102L %in% a$candidate_ids)
  expect_false(102L %in% b$candidate_ids)

  expect_identical(a$analysis, b$analysis)

  expect_equal(sum(a$analysis), 15L)

  expect_true(all(
    b$candidate_ids %in% a$candidate_ids
  ))

  expect_identical(
    a$primary[2L], "filtered"
  )

  expect_identical(
    b$primary[3L], "invalid_predictor"
  )

  expect_identical(
    a$primary[3L], "input_candidate"
  )

  expect_false(r$output_authorized)
})

test_that("a missing response does not prevent candidature", {

  d <- fixtures$marginality_data()

  d$Y[c(1L, 3L, 7L)] <- NA_real_

  c <- capture_fixture(d = d)

  r <- candidates(
    universe(c, budget),
    budget
  )

  for (b in r$blocks) {

    expect_length(b$candidate_ids, 18L)

    expect_equal(sum(b$analysis), 15L)

    expect_true(all(
      c(101L, 103L, 107L) %in%
        b$candidate_ids
    ))
  }
})

test_that("filtered rows absent from runtime remain excluded", {

  d <- fixtures$marginality_data()

  ids <- 101:118

  keep <- ids != 104L

  c <- capture_fixture(
    d = d[keep, , drop = FALSE],
    ids = ids[keep],
    original_ids = ids
  )

  u <- universe(c, budget)

  expect_identical(u$original_id, ids)

  expect_true(
    is.na(u$runtime_position[4L])
  )

  expect_false(u$active[4L])
  expect_false(u$analysis[4L])

  r <- candidates(u, budget)

  for (b in r$blocks) {

    expect_false(
      104L %in% b$candidate_ids
    )

    expect_identical(
      b$primary[4L], "filtered"
    )

    expect_true(is.na(
      b$input_valid[4L]
    ))
  }
})

test_that("prediction universe restores original identity order", {

  d <- fixtures$marginality_data()

  ids <- 101:118

  permutation <- rev(seq_len(nrow(d)))

  c <- capture_fixture(
    d = d[permutation, , drop = FALSE],
    ids = ids[permutation],
    original_ids = ids
  )

  u <- universe(c, budget)

  expect_identical(
    u$original_id, ids
  )

  expect_identical(
    u$runtime_ids, rev(ids)
  )

  expect_identical(
    u$runtime_position,
    permutation
  )

  expect_equal(
    u$data$X[u$runtime_position],
    d$X
  )

  r <- candidates(u, budget)

  expect_identical(
    r$blocks[["4"]]$candidate_ids,
    ids
  )
})

test_that("initial candidature does not declare transformations valid", {

  c <- prediction_fixture()

  r <- candidates(
    universe(c, budget),
    budget
  )

  for (b in r$blocks) {

    expect_identical(
      b$transform_status,
      rep("not_evaluated", 18L)
    )

    expect_identical(
      b$prediction_status,
      "pending_transform_evaluation"
    )

    expect_false(b$output_authorized)
  }
})

test_that("capture is independent of subsequent caller changes", {

  d <- fixtures$marginality_data()

  c <- capture_fixture(d = d)

  before <- c$snapshot

  d$X[1L] <- 999

  d$Y[2L] <- NA_real_

  u <- universe(c, budget)

  expect_identical(c$snapshot, before)

  expect_equal(u$data$X[1L], -2)

  expect_false(is.na(u$data$Y[2L]))
})

test_that("inconsistent runtime identity is rejected", {

  c <- prediction_fixture()

  input <- unserialize(c$snapshot)

  input$original_id <- rev(input$original_id)

  c$snapshot <- serialize(input, NULL)

  r <- universe(c, budget)

  expect_identical(
    r$code,
    "inconsistent_prediction_context"
  )
})

test_that("changed historical analytic data are rejected", {

  c <- prediction_fixture()

  input <- unserialize(c$snapshot)

  input$data$X[1L] <- 123

  c$snapshot <- serialize(input, NULL)

  r <- universe(c, budget)

  expect_identical(
    r$code,
    "inconsistent_prediction_initial_sample"
  )
})

test_that("prediction capture and candidature have resource gates", {

  blocked <- capture_fixture(limit = 1)

  expect_identical(
    blocked$status, "resource_limit"
  )

  expect_identical(
    blocked$code,
    "prediction_capture_budget_exceeded"
  )

  c <- prediction_fixture()

  blocked <- universe(c, 1)

  expect_identical(
    blocked$status, "resource_limit"
  )

  expect_identical(
    blocked$code,
    "prediction_universe_budget_exceeded"
  )

  u <- universe(c, budget)

  blocked <- candidates(u, 1)

  expect_identical(
    blocked$status, "resource_limit"
  )

  expect_identical(
    blocked$code,
    "prediction_candidates_budget_exceeded"
  )

  expect_false(blocked$output_authorized)
})

test_that("empty analytic samples cannot authorize predictions", {

  d <- fixtures$marginality_data()

  c <- capture_fixture(
    d = d,
    active = rep(FALSE, nrow(d))
  )

  expect_identical(
    c$status,
    "prediction_input_captured"
  )

  u <- universe(c, budget)

  expect_identical(
    u$status, "empty_sample"
  )

  expect_equal(sum(u$analysis), 0L)
  expect_equal(sum(u$active), 0L)

  expect_false(u$fit_authorized)
  expect_false(u$output_authorized)
})

test_that("prediction candidature is deterministic and immutable", {

  c <- prediction_fixture()

  before <- serialize(c, NULL)

  u1 <- universe(c, budget)
  u2 <- universe(c, budget)

  expect_identical(u1, u2)

  a <- candidates(u1, budget)
  b <- candidates(u2, budget)

  expect_identical(a, b)

  expect_identical(
    serialize(c, NULL), before
  )
})

evaluate_components <-
  .saraRegressionBuilderEvaluatePredictionComponents

evaluate_profiles <- function(
    c, newdata, block = "4",
    ids = seq_len(nrow(newdata)) + 1000L,
    limit = budget) {

  s <- c$stabilized

  plan <- s$preparation$plan

  required <- requirements(plan)$blocks[[block]]

  parameters <- lapply(
    s$evaluation$bases,
    function(b) b$basis
  )

  evaluate_components(
    plan,
    parameters,
    required,
    newdata,
    ids,
    limit
  )
}

test_that("prediction components reuse fitted ordinary powers", {

  c <- capture_fixture(
    m = fixtures$marginality_fixture(TRUE)
  )

  d <- data.frame(
    X = c(-3, 0, 3),
    F = factor(
      c("a", "b", "b"),
      levels = c("a", "b")
    )
  )

  r <- evaluate_profiles(c, d)

  expect_identical(
    r$status,
    "prediction_components_evaluated"
  )

  expect_identical(
    r$original_id, 1001:1003
  )

  expect_true(all(r$row_valid))

  plan <- c$stabilized$preparation$plan

  key <- names(plan$bases)[
    vapply(
      plan$bases,
      function(b) b$family == "power",
      FALSE
    )
  ][1L]

  expect_equal(
    unname(r$bases[[key]]$matrix),
    cbind(d$X, d$X^2, d$X^3)
  )

  expect_identical(
    r$bases[[key]]$basis,
    c$stabilized$evaluation$bases[[key]]$basis
  )

  expect_false(r$output_authorized)
})

test_that("T34 orthogonal profiles use the original recurrence", {

  d <- fixtures$marginality_data()

  m <- fixtures$functional_fixture(
    "orthogonal",
    list(degree = 3L)
  )

  c <- capture_fixture(m = m, d = d)

  newdata <- data.frame(
    X = c(-3, -1.2, 0.3, 2.7),
    F = factor(
      rep("a", 4L),
      levels = c("a", "b")
    )
  )

  r <- evaluate_profiles(c, newdata)

  expect_identical(
    r$status,
    "prediction_components_evaluated"
  )

  reference <- stats::predict(
    stats::poly(d$X, 3L),
    newdata$X
  )

  key <- names(r$bases)[
    vapply(
      r$bases,
      function(b) b$basis$family == "orthogonal",
      FALSE
    )
  ][1L]

  expect_equal(
    unname(r$bases[[key]]$matrix),
    unname(reference),
    tolerance = 1e-10
  )

  expect_true(all(r$row_valid))

  expect_identical(
    r$bases[[key]]$basis,
    c$stabilized$evaluation$bases[[key]]$basis
  )
})

test_that("T35 spline profiles preserve knots and boundaries", {

  d <- fixtures$marginality_data()

  for (family in c(
    "natural_spline", "b_spline"
  )) {

    df <- if (family == "natural_spline")
      3L else 4L

    m <- fixtures$functional_fixture(
      family,
      list(
        mode = "automatic",
        df = df
      )
    )

    c <- capture_fixture(m = m, d = d)

    newdata <- data.frame(
      X = c(-1.7, -0.3, 0.4, 1.8),
      F = factor(
        rep("a", 4L),
        levels = c("a", "b")
      )
    )

    r <- evaluate_profiles(c, newdata)

    expect_identical(
      r$status,
      "prediction_components_evaluated"
    )

    reference <- if (family ==
      "natural_spline") {

      stats::predict(
        splines::ns(d$X, df = df),
        newdata$X
      )

    } else {

      stats::predict(
        splines::bs(d$X, df = df),
        newdata$X
      )
    }

    key <- names(r$bases)[
      vapply(
        r$bases,
        function(b) b$basis$family == family,
        FALSE
      )
    ][1L]

    expect_equal(
      as.vector(r$bases[[key]]$matrix),
      as.vector(reference),
      tolerance = 1e-10
    )

    expect_identical(
      r$bases[[key]]$basis,
      c$stabilized$evaluation$bases[[key]]$basis
    )

    expect_true(all(r$row_valid))

    expect_equal(nrow(r$warnings), 0L)
  }
})

test_that("T47 extrapolation warnings do not imply invalidity", {

  d <- fixtures$marginality_data()

  m <- fixtures$functional_fixture(
    "natural_spline",
    list(
      mode = "automatic",
      df = 3L
    )
  )

  c <- capture_fixture(m = m, d = d)

  newdata <- data.frame(
    X = c(-4, -3, -2, 2, 3, 4),
    F = factor(
      rep("a", 6L),
      levels = c("a", "b")
    )
  )

  r <- evaluate_profiles(c, newdata)

  expect_identical(
    r$status,
    "prediction_components_evaluated"
  )

  expect_true(all(r$row_valid))

  expect_equal(nrow(r$warnings), 8L)

  expect_setequal(
    r$warnings$warning,
    c(
      "outside_analytic_range",
      "outside_spline_boundary"
    )
  )

  expect_setequal(
    r$warnings$original_id,
    c(1001L, 1002L, 1005L, 1006L)
  )

  key <- names(r$bases)[
    vapply(
      r$bases,
      function(b)
        b$basis$family == "natural_spline",
      FALSE
    )
  ][1L]

  values <- r$bases[[key]]$matrix

  expect_equal(
    unname(values[1L, ] -
      2*values[2L, ] +
      values[3L, ]),
    rep(0, 3L),
    tolerance = 1e-10
  )

  expect_equal(
    unname(values[4L, ] -
      2*values[5L, ] +
      values[6L, ]),
    rep(0, 3L),
    tolerance = 1e-10
  )
})

test_that("selected columns remain valid despite unused overflow", {

  c <- capture_fixture(
    m = fixtures$marginality_fixture(TRUE)
  )

  s <- c$stabilized
  plan <- s$preparation$plan

  keys <- names(plan$bases)

  key <- keys[
    vapply(
      plan$bases,
      function(b) b$family == "power",
      FALSE
    )
  ][1L]

  b <- plan$bases[[key]]

  evaluated <-
    .saraRegressionBuilderPredictionBasis(
      b,
      s$evaluation$bases[[key]]$basis,
      c(2, 1e200),
      1001:1002,
      budget
    )

  expect_identical(
    evaluated$row_valid,
    c(TRUE, FALSE)
  )

  expect_equal(
    unname(evaluated$matrix[2L, 1L]),
    1e200
  )

  expect_identical(
    names(evaluated$matrix[2L, 1L]),
    "power_1"
  )

  expect_true(
    is.na(evaluated$matrix[2L, 2L])
  )

  selected <-
    .saraRegressionBuilderPredictionOperand(
      list(
        basis_key = key,
        columns = 1L,
        width = 1
      ),
      evaluated,
      1001:1002
    )

  expect_identical(
    selected$row_valid,
    c(TRUE, TRUE)
  )

  expect_equal(
    as.double(selected$matrix),
    c(2, 1e200)
  )

  selected2 <-
    .saraRegressionBuilderPredictionOperand(
      list(
        basis_key = key,
        columns = 2L,
        width = 1
      ),
      evaluated,
      1001:1002
    )

  expect_identical(
    selected2$row_valid,
    c(TRUE, FALSE)
  )
})

test_that("overflow produces explicit prediction exclusions", {

  c <- capture_fixture(
    m = fixtures$marginality_fixture(TRUE)
  )

  d <- data.frame(
    X = c(2, 1e200, 3),
    F = factor(
      c("a", "b", "b"),
      levels = c("a", "b")
    )
  )

  r <- evaluate_profiles(c, d)

  expect_identical(
    r$status,
    "prediction_components_evaluated"
  )

  expect_identical(
    r$row_valid,
    c(TRUE, FALSE, TRUE)
  )

  expect_identical(
    r$invalid_ids, 1002L
  )

  expect_identical(
    r$valid_ids, c(1001L, 1003L)
  )

  expect_true(
    nrow(r$exclusions) > 0L
  )

  expect_true(all(
    r$exclusions$original_id == 1002L
  ))

  expect_true(all(
    r$exclusions$reason ==
      "invalid_transform"
  ))

  expect_false(r$output_authorized)
})

test_that("T37 interaction profiles preserve canonical products", {

  c <- capture_fixture(
    m = fixtures$marginality_fixture(TRUE)
  )

  d <- data.frame(
    X = c(-1.3, 2.5, 0.4),
    F = factor(
      c("b", "a", "b"),
      levels = c("a", "b")
    )
  )

  r <- evaluate_profiles(c, d)

  plan <- c$stabilized$preparation$plan

  for (key in names(r$components)) {

    definition <- plan$components[[key]]

    result <- r$components[[key]]

    for (j in seq_len(ncol(result$matrix))) {

      expected <- rep(1, nrow(d))

      for (k in seq_along(
        definition$operands
      )) {

        op <- definition$operands[[k]]

        basis <- r$bases[[op$basis_key]]

        selected <- op$columns[
          result$provenance[j, k]
        ]

        expected <- expected *
          basis$matrix[, selected]
      }

      expect_equal(
        as.double(result$matrix[, j]),
        expected,
        tolerance = 1e-10
      )
    }
  }

  expect_true(all(r$row_valid))
})

test_that("unknown factor levels cannot construct valid profiles", {

  c <- capture_fixture(
    m = fixtures$make_model()
  )

  d <- data.frame(
    X = c(1, 2, 3),
    F = c("a", "unknown", "b")
  )

  r <- evaluate_profiles(c, d)

  expect_identical(
    r$row_valid,
    c(TRUE, FALSE, TRUE)
  )

  expect_identical(
    r$invalid_ids, 1002L
  )

  factor_key <- names(r$bases)[
    vapply(
      r$bases,
      function(b) b$basis$family == "dummy",
      FALSE
    )
  ][1L]

  expect_identical(
    r$bases[[factor_key]]$reasons[2L],
    "unknown_factor_level"
  )
})

test_that("prediction evaluation is blocked by resource limits", {

  c <- capture_fixture()

  d <- fixtures$marginality_data()

  r <- evaluate_profiles(
    c, d, limit = 1
  )

  expect_identical(
    r$status, "resource_limit"
  )

  expect_null(r[["components"]])
  expect_false(r$output_authorized)
})

test_that("prediction evaluation preserves fitted objects", {

  c <- capture_fixture()

  d <- fixtures$marginality_data()

  before <- serialize(c, NULL)

  a <- evaluate_profiles(c, d)
  b <- evaluate_profiles(c, d)

  expect_identical(a, b)

  expect_identical(
    serialize(c, NULL), before
  )
})

profiles <- .saraRegressionBuilderProfiles

original_profiles <-
  .saraRegressionBuilderOriginalProfiles

profile_matrix <-
  .saraRegressionBuilderProfileMatrix

test_that("new profiles follow the transferred column order", {

  c <- capture_fixture(
    m = fixtures$marginality_fixture(TRUE)
  )

  d <- data.frame(
    X = c(-3, 0.4, 2.5),
    F = factor(
      c("a", "b", "b"),
      levels = c("a", "b")
    )
  )

  r <- profiles(
    c, "4", d, 1001:1003, budget
  )

  expect_identical(
    r$status,
    "profile_matrix_constructed"
  )

  t <- fixtures$transfer(
    c$stabilized, budget
  )

  M <- t$models[["4"]]

  signatures <- unname(vapply(
    t$column_catalog,
    fixtures$column_signature,
    ""
  ))

  reference <- fixtures$reference_columns(d)

  expect_identical(
    r$column_ids, M$column_ids
  )

  expect_identical(
    colnames(r$L), colnames(M$X)
  )

  expect_identical(
    dim(r$L), c(3L, 8L)
  )

  expect_equal(
    unname(r$L),
    unname(reference[
      , signatures, drop = FALSE
    ]),
    tolerance = 1e-10
  )

  expect_identical(
    r$profile_ids, 1001:1003
  )

  expect_false(r$fit_authorized)
  expect_false(r$output_authorized)
})

test_that("invalid profiles are never passed as numerical rows", {

  c <- capture_fixture(
    m = fixtures$marginality_fixture(TRUE)
  )

  d <- data.frame(
    X = c(2, 1e200, 3),
    F = factor(
      c("a", "b", "b"),
      levels = c("a", "b")
    )
  )

  r <- profiles(
    c, "4", d, 1001:1003, budget
  )

  expect_identical(
    r$status,
    "profile_matrix_constructed"
  )

  expect_identical(
    r$profile_ids, c(1001L, 1003L)
  )

  expect_identical(
    r$invalid_ids, 1002L
  )

  expect_identical(
    r$row_valid,
    c(TRUE, FALSE, TRUE)
  )

  expect_equal(nrow(r$L), 2L)
  expect_true(all(is.finite(r$L)))

  expect_true(all(
    r$exclusions$original_id == 1002L
  ))
})

test_that("original profiles use block-specific candidature", {

  c <- prediction_fixture()

  r <- original_profiles(c, budget)

  expect_identical(
    r$status,
    "original_profiles_prepared"
  )

  a <- r$blocks[["4"]]
  b <- r$blocks[["11"]]

  expect_length(a$candidate_ids, 17L)
  expect_length(b$candidate_ids, 16L)

  expect_true(103L %in% a$candidate_ids)
  expect_false(103L %in% b$candidate_ids)

  expect_true(107L %in% a$candidate_ids)
  expect_true(107L %in% b$candidate_ids)

  expect_false(102L %in% a$candidate_ids)
  expect_false(102L %in% b$candidate_ids)

  expect_identical(
    a$analysis, b$analysis
  )

  expect_equal(sum(a$analysis), 15L)

  expect_identical(
    a$primary[3L],
    "profile_constructible"
  )

  expect_identical(
    b$primary[3L],
    "invalid_predictor"
  )

  expect_true(is.na(
    b$transform_valid[3L]
  ))

  expect_false(r$output_authorized)
})

test_that("every fitted observation reconstructs its design row", {

  c <- prediction_fixture()

  r <- original_profiles(c, budget)

  t <- fixtures$transfer(
    c$stabilized, budget
  )

  for (key in names(t$models)) {

    M <- t$models[[key]]
    P <- r$blocks[[key]]$profiles

    i <- match(
      M$original_id, P$profile_ids
    )

    expect_false(anyNA(i))

    expect_identical(
      colnames(P$L), colnames(M$X)
    )

    expect_equal(
      unname(P$L[i, , drop = FALSE]),
      unname(M$X),
      tolerance = 1e-10
    )

    expect_identical(
      P$profile_ids[i],
      M$original_id
    )
  }
})

test_that("original profile reconstruction preserves fitted functional bases", {

  for (family in c(
    "orthogonal",
    "natural_spline",
    "b_spline"
  )) {

    parameters <- switch(
      family,
      orthogonal = list(degree = 3L),
      natural_spline = list(
        mode = "automatic", df = 3L
      ),
      b_spline = list(
        mode = "automatic", df = 4L
      )
    )

    d <- fixtures$marginality_data()

    d$Y[2L] <- NA_real_

    c <- capture_fixture(
      m = fixtures$functional_fixture(
        family, parameters
      ),
      d = d
    )

    r <- original_profiles(c, budget)

    expect_identical(
      r$status,
      "original_profiles_prepared"
    )

    P <- r$blocks[["4"]]$profiles

    t <- fixtures$transfer(
      c$stabilized, budget
    )

    M <- t$models[["4"]]

    i <- match(
      M$original_id, P$profile_ids
    )

    expect_false(anyNA(i))

    expect_equal(
      unname(P$L[i, , drop = FALSE]),
      unname(M$X),
      tolerance = 1e-10
    )

    expect_true(
      102L %in% P$profile_ids
    )
  }
})

test_that("original profile order is independent of runtime order", {

  d <- fixtures$marginality_data()

  ids <- 101:118

  i <- rev(seq_len(nrow(d)))

  c <- capture_fixture(
    d = d[i, , drop = FALSE],
    ids = ids[i],
    original_ids = ids
  )

  r <- original_profiles(c, budget)

  expect_identical(
    r$original_id, ids
  )

  a <- r$blocks[["4"]]$profiles

  expect_identical(
    a$profile_ids, ids
  )

  expect_equal(
    unname(a$L),
    cbind(rep(1, 18L), d$X)
  )
})

test_that("filtered observations never enter profile matrices", {

  d <- fixtures$marginality_data()

  ids <- 101:118

  keep <- ids != 104L

  active <- ids[keep] != 102L

  c <- capture_fixture(
    d = d[keep, , drop = FALSE],
    ids = ids[keep],
    original_ids = ids,
    active = active
  )

  r <- original_profiles(c, budget)

  for (b in r$blocks) {

    expect_false(any(
      c(102L, 104L) %in%
        b$profiles$profile_ids
    ))

    expect_false(any(
      b$candidate[c(2L, 4L)]
    ))

    expect_true(all(is.na(
      b$transform_valid[c(2L, 4L)]
    )))
  }
})

test_that("profile construction supports disabled intercept", {

  m <- fixtures$make_model()

  m[[1L]]$intercept <- FALSE

  c <- capture_fixture(m = m)

  d <- data.frame(
    X = c(2, 3),
    F = c("a", "b")
  )

  r <- profiles(
    c, "4", d, 1001:1002, budget
  )

  expect_identical(
    r$status,
    "profile_matrix_constructed"
  )

  expect_equal(ncol(r$L), 3L)

  expect_false(
    "intercept" %in% r$column_ids
  )

  expect_equal(
    unname(r$L),
    cbind(
      c(2, 3),
      c(0, 1),
      c(0, 3)
    )
  )
})

test_that("empty subsequent blocks retain identical profiles", {

  c <- capture_fixture(
    m = fixtures$additional_block_fixture(FALSE)
  )

  r <- original_profiles(c, budget)

  expect_identical(
    r$status,
    "original_profiles_prepared"
  )

  a <- r$blocks[["4"]]$profiles
  b <- r$blocks[["11"]]$profiles

  expect_identical(a$L, b$L)

  expect_identical(
    a$column_ids, b$column_ids
  )

  expect_identical(
    a$profile_ids, b$profile_ids
  )
})

test_that("all-invalid new profiles produce a zero-row matrix", {

  c <- capture_fixture(
    m = fixtures$marginality_fixture(TRUE)
  )

  d <- data.frame(
    X = c(1e200, -1e200),
    F = c("a", "b")
  )

  r <- profiles(
    c, "4", d, 1001:1002, budget
  )

  expect_identical(
    r$status,
    "profile_matrix_constructed"
  )

  expect_identical(
    dim(r$L), c(0L, 8L)
  )

  expect_length(r$profile_ids, 0L)

  expect_identical(
    r$invalid_ids, 1001:1002
  )

  expect_false(r$output_authorized)
})

test_that("permuted profile provenance cannot reach F1-C", {

  c <- capture_fixture(
    m = fixtures$functional_fixture(
      "orthogonal",
      list(degree = 3L)
    )
  )

  d <- data.frame(
    X = c(1, 2),
    F = c("a", "b")
  )

  e <- evaluate_profiles(c, d)

  t <- fixtures$transfer(
    c$stabilized, budget
  )

  keys <- names(e$components)

  key <- keys[
    vapply(
      e$components,
      function(x)
        nrow(x$provenance) > 1L,
      FALSE
    )
  ][1L]

  e$components[[key]]$provenance <-
    e$components[[key]]$provenance[
      rev(seq_len(
        nrow(e$components[[key]]$provenance)
      )),
      , drop = FALSE
    ]

  r <- profile_matrix(
    t$models[["4"]], e, budget
  )

  expect_identical(
    r$code,
    "inconsistent_profile_product_order"
  )
})

test_that("profile construction respects resource limits", {

  c <- capture_fixture()

  d <- fixtures$marginality_data()

  a <- profiles(
    c, "4", d, 1001:1018, 1
  )

  expect_identical(
    a$status, "resource_limit"
  )

  expect_null(a[["L"]])

  b <- original_profiles(c, 1)

  expect_identical(
    b$status, "resource_limit"
  )

  expect_null(b[["blocks"]])
})

test_that("profile construction is deterministic and immutable", {

  c <- prediction_fixture()

  before <- serialize(c, NULL)

  a <- original_profiles(c, budget)
  b <- original_profiles(c, budget)

  expect_identical(a, b)

  expect_identical(
    serialize(c, NULL), before
  )

  expect_false(a$fit_authorized)
  expect_false(a$output_authorized)
})

evaluate_prediction <-
  .saraRegressionBuilderEvaluateProfiles

prediction_fit_fixture <- function(
    c, block = "4") {

  t <- fixtures$transfer(
    c$stabilized, budget
  )

  stopifnot(
    identical(t$status, "transfer_prepared")
  )

  M <- t$models[[block]]

  fit <- fixtures$fit_transferred(M)

  stopifnot(
    identical(fit$status, "ok")
  )

  list(model = M, fit = fit)
}

test_that("F1-C evaluates ordinary new prediction profiles", {

  c <- capture_fixture(
    m = fixtures$marginality_fixture(TRUE)
  )

  d <- data.frame(
    X = c(-1.3, 0.4, 2.5),
    F = c("a", "b", "b")
  )

  P <- profiles(
    c, "4", d, 1001:1003, budget
  )

  f <- prediction_fit_fixture(c)

  r <- evaluate_prediction(
    f$model, f$fit, P, budget
  )

  expect_identical(
    r$status, "profiles_evaluated"
  )

  expect_identical(
    r$rows$original_id, 1001:1003
  )

  expect_true(all(r$rows$candidate))
  expect_true(all(r$rows$estimable))
  expect_true(all(r$rows$available))

  reference <- stats::lm.fit(
    f$model$X, f$model$y
  )

  expected <- as.double(
    P$L %*% reference$coefficients
  )

  expect_equal(
    r$rows$value, expected,
    tolerance = 1e-9
  )

  expect_false(r$output_authorized)
  expect_false(r$fit_authorized)
})

test_that("analytical profiles reproduce fitted values", {

  c <- prediction_fixture()

  p <- original_profiles(c, budget)

  for (key in names(p$blocks)) {

    f <- prediction_fit_fixture(c, key)

    r <- evaluate_prediction(
      f$model,
      f$fit,
      p$blocks[[key]]$profiles,
      budget
    )

    expect_identical(
      r$status, "profiles_evaluated"
    )

    i <- match(
      f$model$original_id,
      r$rows$original_id
    )

    expect_false(anyNA(i))

    expect_true(all(
      r$rows$estimable[i]
    ))

    resolved <- is.finite(f$fit$fitted)

    expect_true(all(
      r$rows$available[i[resolved]]
    ))

    expect_equal(
      r$rows$value[i[resolved]],
      f$fit$fitted[resolved],
      tolerance = 1e-9
    )
  }
})

test_that("prediction without response remains available", {

  c <- prediction_fixture()

  p <- original_profiles(c, budget)

  for (key in names(p$blocks)) {

    f <- prediction_fit_fixture(c, key)

    r <- evaluate_prediction(
      f$model,
      f$fit,
      p$blocks[[key]]$profiles,
      budget
    )

    row <- r$rows[
      r$rows$original_id == 107L,
      , drop = FALSE
    ]

    expect_equal(nrow(row), 1L)
    expect_true(row$candidate)
    expect_true(row$estimable)
    expect_true(row$available)
    expect_true(is.finite(row$value))

    expect_false(
      107L %in% f$model$original_id
    )
  }
})

test_that("prediction from earlier block survives later missing predictor", {

  c <- prediction_fixture()

  p <- original_profiles(c, budget)

  f <- prediction_fit_fixture(c, "4")

  r <- evaluate_prediction(
    f$model,
    f$fit,
    p$blocks[["4"]]$profiles,
    budget
  )

  expect_true(
    103L %in% r$available_ids
  )

  expect_false(
    103L %in%
      p$blocks[["11"]]$candidate_ids
  )

  expect_false(
    102L %in% r$original_id
  )
})

test_that("rank deficient prediction distinguishes estimability", {

  d <- fixtures$marginality_data()

  d$X <- rep(1, nrow(d))

  d$Y <- 2 +
    3*as.double(d$F == "b") +
    seq_len(nrow(d))/100

  c <- capture_fixture(
    m = fixtures$make_model(),
    d = d
  )

  f <- prediction_fit_fixture(c)

  expect_equal(f$fit$rank, 2L)
  expect_equal(f$fit$p, 4L)

  newdata <- data.frame(
    X = c(1, 1, 2, 2),
    F = c("a", "b", "a", "b")
  )

  P <- profiles(
    c, "4", newdata,
    1001:1004, budget
  )

  r <- evaluate_prediction(
    f$model, f$fit, P, budget
  )

  expect_identical(
    r$status, "profiles_evaluated"
  )

  expect_true(all(r$rows$candidate))

  expect_identical(
    r$rows$estimable,
    c(TRUE, TRUE, FALSE, FALSE)
  )

  expect_identical(
    r$rows$available,
    c(TRUE, TRUE, FALSE, FALSE)
  )

  expect_equal(
    r$rows$value[1:2],
    c(
      mean(d$Y[d$F == "a"]),
      mean(d$Y[d$F == "b"])
    ),
    tolerance = 1e-9
  )

  expect_true(all(is.na(
    r$rows$value[3:4]
  )))

  expect_identical(
    r$rows$value_reason[3:4],
    rep("not_estimable", 2L)
  )
})

test_that("invalid transformations never receive evaluated values", {

  c <- capture_fixture(
    m = fixtures$marginality_fixture(TRUE)
  )

  d <- data.frame(
    X = c(2, 1e200, 3),
    F = c("a", "b", "b")
  )

  P <- profiles(
    c, "4", d,
    1001:1003, budget
  )

  f <- prediction_fit_fixture(c)

  r <- evaluate_prediction(
    f$model, f$fit, P, budget
  )

  expect_identical(
    r$rows$candidate,
    c(TRUE, FALSE, TRUE)
  )

  expect_true(is.na(
    r$rows$estimable[2L]
  ))

  expect_false(
    r$rows$available[2L]
  )

  expect_true(is.na(
    r$rows$value[2L]
  ))

  expect_identical(
    r$rows$estimation_status[2L],
    "not_evaluated"
  )

  expect_identical(
    r$rows$value_reason[2L],
    "profile_not_constructible"
  )

  expect_identical(
    r$candidate_ids,
    c(1001L, 1003L)
  )
})

test_that("finite spline extrapolation can be estimable and available", {

  c <- capture_fixture(
    m = fixtures$functional_fixture(
      "natural_spline",
      list(
        mode = "automatic",
        df = 3L
      )
    )
  )

  f <- prediction_fit_fixture(c)

  d <- data.frame(
    X = c(-3, 3),
    F = c("a", "b")
  )

  P <- profiles(
    c, "4", d,
    1001:1002, budget
  )

  r <- evaluate_prediction(
    f$model, f$fit, P, budget
  )

  expect_identical(
    r$status, "profiles_evaluated"
  )

  expect_true(all(r$rows$candidate))
  expect_true(all(r$rows$estimable))
  expect_true(all(r$rows$available))

  expect_setequal(
    r$warnings$warning,
    c(
      "outside_analytic_range",
      "outside_spline_boundary"
    )
  )

  expect_equal(nrow(r$warnings), 4L)

  reference <- stats::lm.fit(
    f$model$X, f$model$y
  )

  expect_equal(
    r$rows$value,
    as.double(
      P$L %*% reference$coefficients
    ),
    tolerance = 1e-9
  )
})

test_that("empty profile matrices require no numerical evaluation", {

  c <- capture_fixture(
    m = fixtures$marginality_fixture(TRUE)
  )

  d <- data.frame(
    X = c(1e200, -1e200),
    F = c("a", "b")
  )

  P <- profiles(
    c, "4", d,
    1001:1002, budget
  )

  f <- prediction_fit_fixture(c)

  r <- evaluate_prediction(
    f$model, f$fit, P, budget
  )

  expect_identical(
    r$status, "profiles_evaluated"
  )

  expect_equal(nrow(r$rows), 2L)

  expect_false(any(r$rows$candidate))
  expect_true(all(is.na(r$rows$estimable)))
  expect_false(any(r$rows$available))
  expect_true(all(is.na(r$rows$value)))
  expect_length(r$available_ids, 0L)
})

test_that("incompatible fit identity is rejected", {

  c <- prediction_fixture()

  p <- original_profiles(c, budget)

  f <- prediction_fit_fixture(c, "4")

  fit <- f$fit

  fit$original_id <- rev(
    fit$original_id
  )

  r <- evaluate_prediction(
    f$model,
    fit,
    p$blocks[["4"]]$profiles,
    budget
  )

  expect_identical(
    r$code,
    "incompatible_prediction_fit"
  )
})

test_that("profiles cannot be evaluated against another block", {

  c <- prediction_fixture()

  p <- original_profiles(c, budget)

  f <- prediction_fit_fixture(c, "4")

  r <- evaluate_prediction(
    f$model,
    f$fit,
    p$blocks[["11"]]$profiles,
    budget
  )

  expect_identical(
    r$code,
    "incompatible_prediction_profiles"
  )
})

test_that("nonfinite profiles are rejected before numerical evaluation", {

  c <- prediction_fixture()

  p <- original_profiles(c, budget)

  f <- prediction_fit_fixture(c, "4")

  P <- p$blocks[["4"]]$profiles

  P$L[1L, 2L] <- Inf

  r <- evaluate_prediction(
    f$model, f$fit, P, budget
  )

  expect_identical(
    r$code,
    "invalid_prediction_evaluation_alignment"
  )
})

test_that("prediction evaluation has a resource gate", {

  c <- prediction_fixture()

  p <- original_profiles(c, budget)

  f <- prediction_fit_fixture(c, "4")

  r <- evaluate_prediction(
    f$model,
    f$fit,
    p$blocks[["4"]]$profiles,
    1
  )

  expect_identical(
    r$status, "resource_limit"
  )

  expect_identical(
    r$code,
    "prediction_evaluation_budget_exceeded"
  )

  expect_null(r[["rows"]])
  expect_false(r$output_authorized)
})

test_that("prediction evaluation is deterministic and immutable", {

  c <- prediction_fixture()

  p <- original_profiles(c, budget)

  f <- prediction_fit_fixture(c, "4")

  P <- p$blocks[["4"]]$profiles

  before <- serialize(
    list(f, P), NULL
  )

  a <- evaluate_prediction(
    f$model, f$fit, P, budget
  )

  b <- evaluate_prediction(
    f$model, f$fit, P, budget
  )

  expect_identical(a, b)

  expect_identical(
    serialize(list(f, P), NULL),
    before
  )

  expect_false(
    a$execution_context_authorized
  )

  expect_false(a$output_authorized)
})

prediction_rows <-
  .saraRegressionBuilderPredictionRows

prediction_rows_fixture <- function(
    captured = prediction_fixture(),
    block = "4") {

  original <- original_profiles(
    captured, budget
  )

  f <- prediction_fit_fixture(
    captured, block
  )

  list(
    block = original$blocks[[block]],
    model = f$model,
    fit = f$fit
  )
}

evaluate_prediction_rows <- function(
    fixture, limit = budget) {

  prediction_rows(
    fixture$block,
    fixture$model,
    fixture$fit,
    limit
  )
}

test_that("prediction metadata covers the complete original universe", {

  f <- prediction_rows_fixture()

  r <- evaluate_prediction_rows(f)

  expect_identical(
    r$status, "prediction_rows_prepared"
  )

  expect_identical(
    r$rows$original_id, 101:118
  )

  expect_equal(nrow(r$rows), 18L)

  expect_equal(
    unname(r$counts[c(
      "original", "active", "analysis",
      "candidate"
    )]),
    c(18,17,15,17)
  )

  expect_identical(
    r$rows$analysis,
    f$block$analysis
  )

  expect_identical(
    r$rows$candidate,
    f$block$candidate
  )

  expect_false(r$output_authorized)
  expect_false(r$fit_authorized)
  expect_false(r$execution_context_authorized)
})

test_that("filtered rows remain in metadata without predictions", {

  r <- evaluate_prediction_rows(
    prediction_rows_fixture()
  )

  a <- r$rows[2L,,drop=FALSE]

  expect_identical(a$original_id,102L)
  expect_false(a$active)
  expect_false(a$analysis)
  expect_false(a$candidate)

  expect_true(is.na(a$estimable))
  expect_true(is.na(a$prediction))
  expect_true(is.na(a$fitted))
  expect_true(is.na(a$residual))

  expect_identical(
    a$prediction_status,"filtered"
  )
})

test_that("missing response permits prediction but not residuals", {

  for (key in c("4","11")) {

    f <- prediction_rows_fixture(
      block = key
    )

    r <- evaluate_prediction_rows(f)

    a <- r$rows[
      r$rows$original_id == 107L,
      ,drop=FALSE
    ]

    expect_false(a$analysis)
    expect_true(a$candidate)
    expect_true(a$estimable)
    expect_true(a$prediction_available)

    expect_true(is.finite(a$prediction))

    expect_false(a$fitted_available)
    expect_false(a$residual_available)

    expect_true(is.na(a$fitted))
    expect_true(is.na(a$residual))
  }
})

test_that("prediction metadata distinguishes block-specific exclusions", {

  a <- evaluate_prediction_rows(
    prediction_rows_fixture(block="4")
  )

  b <- evaluate_prediction_rows(
    prediction_rows_fixture(block="11")
  )

  expect_identical(
    a$rows$original_id,
    b$rows$original_id
  )

  expect_identical(
    a$rows$analysis,
    b$rows$analysis
  )

  expect_true(a$rows$candidate[3L])
  expect_false(b$rows$candidate[3L])

  expect_true(
    a$rows$prediction_available[3L]
  )

  expect_false(
    b$rows$prediction_available[3L]
  )

  expect_identical(
    b$rows$prediction_status[3L],
    "invalid_predictor"
  )

  expect_true(is.na(
    b$rows$estimable[3L]
  ))
})

test_that("fitted and residual metadata reproduce F1-C exactly", {

  for (key in c("4","11")) {

    f <- prediction_rows_fixture(
      block=key
    )

    r <- evaluate_prediction_rows(f)

    i <- match(
      f$fit$original_id,
      r$rows$original_id
    )

    expect_false(anyNA(i))

    expect_equal(
      r$rows$fitted[i],
      unname(f$fit$fitted)
    )

    expect_equal(
      r$rows$residual[i],
      unname(f$fit$residuals)
    )

    expect_identical(
      r$rows$fitted_resolution[i],
      unname(f$fit$resolution$fitted)
    )

    expect_identical(
      r$rows$residual_resolution[i],
      unname(f$fit$resolution$residuals)
    )

    expect_false(any(
      r$rows$residual_available[
        !r$rows$analysis
      ]
    ))

    expect_false(any(
      r$rows$fitted_available[
        !r$rows$analysis
      ]
    ))
  }
})

test_that("absent runtime observations remain filtered in metadata", {

  d <- fixtures$marginality_data()

  ids <- 101:118
  keep <- ids != 104L

  c <- capture_fixture(
    d = d[keep,,drop=FALSE],
    ids = ids[keep],
    original_ids = ids
  )

  r <- evaluate_prediction_rows(
    prediction_rows_fixture(c)
  )

  expect_identical(
    r$rows$original_id,ids
  )

  expect_false(r$rows$active[4L])
  expect_false(r$rows$analysis[4L])
  expect_false(r$rows$candidate[4L])

  expect_identical(
    r$rows$prediction_status[4L],
    "filtered"
  )

  expect_true(is.na(
    r$rows$prediction[4L]
  ))
})

test_that("metadata rejects inconsistent candidate masks", {

  f <- prediction_rows_fixture()

  f$block$candidate[2L] <- TRUE

  r <- evaluate_prediction_rows(f)

  expect_identical(
    r$code,
    "inconsistent_prediction_rows"
  )

  expect_null(r[["rows"]])
})

test_that("metadata rejects fabricated transform masks", {

  f <- prediction_rows_fixture()

  f$block$transform_valid[2L] <- TRUE

  r <- evaluate_prediction_rows(f)

  expect_identical(
    r$code,
    "inconsistent_prediction_transform_mask"
  )

  expect_null(r[["rows"]])
})

test_that("prediction metadata respects resource limits", {

  r <- evaluate_prediction_rows(
    prediction_rows_fixture(),
    1
  )

  expect_identical(
    r$status,"resource_limit"
  )

  expect_identical(
    r$code,
    "prediction_rows_budget_exceeded"
  )

  expect_null(r[["rows"]])

  expect_false(r$output_authorized)
})

test_that("prediction metadata is deterministic and immutable", {

  f <- prediction_rows_fixture()

  before <- serialize(f,NULL)

  a <- evaluate_prediction_rows(f)
  b <- evaluate_prediction_rows(f)

  expect_identical(a,b)

  expect_identical(
    serialize(f,NULL),before
  )

  expect_identical(
    a$fit_identity_status,
    "partial_identity_checked"
  )

  expect_identical(
    a$host_freshness,"unverified"
  )

  expect_false(a$output_authorized)
})

fit_context <-
  .saraRegressionBuilderFitContext

context_rows <-
  .saraRegressionBuilderPredictionContextRows

test_that("fit context binds the complete transferred model", {

  f <- prediction_rows_fixture()

  context <- fit_context(
    f$model,budget
  )

  expect_identical(
    context$status,"fit_context_prepared"
  )

  expect_true(is.raw(context$snapshot))

  saved <- unserialize(context$snapshot)

  expect_identical(saved$model,f$model)
  expect_identical(saved$fit,f$fit)

  expect_false(context$fit_authorized)
  expect_false(context$output_authorized)

  r <- context_rows(
    f$block,f$model,context,budget
  )

  expect_identical(
    r$status,"prediction_rows_prepared"
  )

  expect_identical(
    r$fit_identity_status,
    "complete_model_snapshot_matched"
  )

  expect_identical(
    r$rows,
    evaluate_prediction_rows(f)$rows
  )

  expect_false(r$output_authorized)
})

test_that("fit context rejects a modified design with unchanged row IDs", {

  f <- prediction_rows_fixture()

  context <- fit_context(f$model,budget)

  modified <- f$model

  modified$X[1L,2L] <-
    modified$X[1L,2L] + 0.125

  modified$fit_arguments$X <- modified$X

  r <- context_rows(
    f$block,modified,context,budget
  )

  expect_identical(
    r$code,"fit_context_model_mismatch"
  )

  expect_null(r[["rows"]])
})

test_that("fit context rejects even tiny changes in the original design", {

  f <- prediction_rows_fixture()

  context <- fit_context(f$model,budget)

  modified <- f$model

  modified$X[1L,2L] <-
    modified$X[1L,2L] + 2^-40

  modified$fit_arguments$X <- modified$X

  expect_false(identical(
    modified$X,f$model$X
  ))

  r <- context_rows(
    f$block,modified,context,budget
  )

  expect_identical(
    r$code,"fit_context_model_mismatch"
  )
})

test_that("fit context rejects changes in response", {

  f <- prediction_rows_fixture()

  context <- fit_context(f$model,budget)

  modified <- f$model

  modified$y[1L] <- modified$y[1L] + 1
  modified$fit_arguments$y <- modified$y

  r <- context_rows(
    f$block,modified,context,budget
  )

  expect_identical(
    r$code,"fit_context_model_mismatch"
  )
})

test_that("fit context rejects inconsistent transfer arguments", {

  f <- prediction_rows_fixture()

  modified <- f$model

  modified$fit_arguments$X[1L,2L] <- 99

  r <- fit_context(modified,budget)

  expect_identical(
    r$code,"invalid_prediction_fit_model"
  )

  expect_null(r[["snapshot"]])
})

test_that("fit context binds discarded columns of deficient designs", {

  d <- fixtures$marginality_data()

  d$X <- rep(1,nrow(d))

  c <- capture_fixture(d=d)

  f <- prediction_rows_fixture(
    captured=c,
    block="11"
  )

  expect_true(f$fit$rank < f$fit$p)

  context <- fit_context(f$model,budget)

  expect_identical(
    context$status,"fit_context_prepared"
  )

  original <- context_rows(
    f$block,f$model,context,budget
  )

  expect_identical(
    original$status,"prediction_rows_prepared"
  )

  discarded <- f$fit$discarded[1L]

  expect_true(
    !discarded %in% f$fit$retained
  )

  modified <- f$model

  modified$X[1L,discarded] <-
    modified$X[1L,discarded] + 1

  modified$fit_arguments$X <- modified$X

  expect_identical(
    modified$X[,f$fit$retained,drop=FALSE],
    f$model$X[,f$fit$retained,drop=FALSE]
  )

  r <- context_rows(
    f$block,modified,context,budget
  )

  expect_identical(
    r$code,"fit_context_model_mismatch"
  )

  expect_null(r[["rows"]])
})

test_that("fit context rejects cross-block substitution", {

  a <- prediction_rows_fixture(block="4")
  b <- prediction_rows_fixture(block="11")

  context <- fit_context(a$model,budget)

  r <- context_rows(
    b$block,b$model,context,budget
  )

  expect_identical(
    r$code,"invalid_prediction_fit_context"
  )
})

test_that("fit context rejects inconsistent retained design evidence", {

  f <- prediction_rows_fixture()

  context <- fit_context(f$model,budget)

  saved <- unserialize(context$snapshot)

  saved$fit$comparison_basis$design[1L,1L] <-
    saved$fit$comparison_basis$design[1L,1L] + 1

  context$snapshot <- serialize(saved,NULL)

  r <- context_rows(
    f$block,f$model,context,budget
  )

  expect_identical(
    r$code,"fit_context_engine_mismatch"
  )
})

test_that("fit context applies construction and reading budgets", {

  f <- prediction_rows_fixture()

  limited <- fit_context(f$model,1)

  expect_identical(
    limited$status,"resource_limit"
  )

  expect_null(limited[["snapshot"]])

  context <- fit_context(f$model,budget)

  limited <- context_rows(
    f$block,f$model,context,1
  )

  expect_identical(
    limited$status,"resource_limit"
  )

  expect_null(limited[["rows"]])
  expect_false(limited$output_authorized)
})

test_that("fit context is deterministic and does not mutate its inputs", {

  f <- prediction_rows_fixture()

  before <- serialize(f,NULL)

  a <- fit_context(f$model,budget)
  b <- fit_context(f$model,budget)

  expect_identical(a,b)

  saved <- serialize(a,NULL)

  r1 <- context_rows(
    f$block,f$model,a,budget
  )

  r2 <- context_rows(
    f$block,f$model,a,budget
  )

  expect_identical(r1,r2)
  expect_identical(serialize(a,NULL),saved)
  expect_identical(serialize(f,NULL),before)

  expect_identical(
    r1$host_freshness,"unverified"
  )

  expect_false(r1$execution_context_authorized)
})

test_that("fit context rejects an unreadable snapshot", {

  f <- prediction_rows_fixture()

  context <- fit_context(f$model,budget)

  context$snapshot <- as.raw(c(1,2,3))

  r <- context_rows(
    f$block,f$model,context,budget
  )

  expect_identical(
    r$code,"fit_context_model_mismatch"
  )

  expect_null(r[["rows"]])
})

# D124: contractual prediction masks T53 and T54.

d124_model <- function(quadratic = FALSE) {

  m <- list(
    list(
      kind="header", version=1L,
      scope="test", origin="test",
      revision="1",
      counter=if (quadratic) "13" else "10",
      last_operation="op1",
      intercept=TRUE,
      hierarchy="strong"
    ),
    list(
      kind="variable",id="1",
      label="Y",role="response"
    ),
    list(
      kind="variable",id="2",
      label="X",role="covariate"
    ),
    list(
      kind="variable",id="3",
      label="Z",role="covariate"
    ),
    list(
      kind="block",id="4",
      position=1L,label="M1"
    ),
    list(
      kind="term",id="5",
      family="original"
    ),
    list(
      kind="term",id="6",
      family="original"
    ),
    list(
      kind="operand",owner="5",
      position=1L,target="2"
    ),
    list(
      kind="operand",owner="6",
      position=1L,target="3"
    ),
    list(
      kind="request",id="7",
      block="4",term="5",
      position=1L,origin="test"
    ),
    list(
      kind="block",id="8",
      position=2L,label="M2"
    ),
    list(
      kind="request",id="9",
      block="8",term="6",
      position=1L,origin="test"
    )
  )

  if (quadratic) {

    m[[1L]]$counter <- "12"

    m <- c(m,list(
      list(
        kind="variable",id="10",
        label="W",role="covariate"
      ),
      list(
        kind="term",id="11",
        family="ordinary"
      ),
      list(
        kind="operand",owner="11",
        position=1L,target="10"
      ),
      list(
        kind="integer_parameter",
        owner="11",position=1L,
        key="degree",value=2L
      ),
      list(
        kind="request",id="12",
        block="8",term="11",
        position=2L,origin="test"
      )
    ))

  } else {

    m[[1L]]$counter <- "9"

  }

  m <- c(m,list(
    list(
      kind="operation",
      operation="op1",
      prior="0",revision="1",
      action="structure",
      intent="create_fixture"
    )
  ))

  ids <- as.character(
    seq_len(if (quadratic) 12L else 9L)
  )

  for (i in seq_along(ids)) {

    m <- c(m,list(
      list(
        kind="event",
        operation="op1",
        position=as.integer(i),
        target=ids[i],
        change="create"
      )
    ))
  }

  checked <- .saraRegressionSpecValidate(m)

  stopifnot(!is.null(checked$model))

  checked$model
}

d124_fixture <- function(quadratic = FALSE) {

  ids <- 101:106

  d <- data.frame(
    Y=c(3,5,8,7,11,NA_real_),
    X=c(1,2,3,4,5,1),
    Z=c(2,1,NA_real_,4,2,2)
  )

  active <- rep(TRUE,6L)

  bindings <- list(
    list(variable="1",name="Y"),
    list(variable="2",name="X"),
    list(variable="3",name="Z")
  )

  if (quadratic) {

    active[2L] <- FALSE

    d$X[4L] <- NA_real_

    d$W <- c(1,2,3,4,1e200,1)

    bindings <- c(bindings,list(
      list(variable="10",name="W")
    ))
  }

  captured <- capture_fixture(
    m=d124_model(quadratic),
    d=d,
    b=bindings,
    ids=ids,
    active=active,
    original_ids=ids
  )

  list(
    captured=captured,
    data=d,
    original_id=ids,
    active=active
  )
}

d124_evaluate <- function(fixture,block) {

  f <- prediction_rows_fixture(
    captured=fixture$captured,
    block=block
  )

  context <- fit_context(
    f$model,budget
  )

  stopifnot(
    identical(
      context$status,
      "fit_context_prepared"
    )
  )

  r <- context_rows(
    f$block,f$model,context,budget
  )

  stopifnot(
    identical(
      r$status,
      "prediction_rows_prepared"
    )
  )

  list(
    model=f$model,
    fit=f$fit,
    context=context,
    result=r,
    rows=r$rows
  )
}

test_that("T53 preserves exact common sample and block candidates", {

  f <- d124_fixture()

  a <- d124_evaluate(f,"4")
  b <- d124_evaluate(f,"8")

  expect_identical(
    a$rows$original_id,101:106
  )

  expect_identical(
    b$rows$original_id,101:106
  )

  expected <- c(101L,102L,104L,105L)

  expect_identical(
    a$model$original_id,expected
  )

  expect_identical(
    b$model$original_id,expected
  )

  expect_identical(
    a$rows$analysis,
    c(TRUE,TRUE,FALSE,TRUE,TRUE,FALSE)
  )

  expect_identical(
    a$rows$analysis,b$rows$analysis
  )

  expect_identical(
    a$rows$candidate,rep(TRUE,6L)
  )

  expect_identical(
    b$rows$candidate,
    c(TRUE,TRUE,FALSE,TRUE,TRUE,TRUE)
  )

  expect_identical(
    a$rows$original_id[a$rows$candidate],
    101:106
  )

  expect_identical(
    b$rows$original_id[b$rows$candidate],
    c(101L,102L,104L,105L,106L)
  )
})

test_that("T53 predictions agree with independent OLS references", {

  f <- d124_fixture()

  a <- d124_evaluate(f,"4")
  b <- d124_evaluate(f,"8")

  d <- f$data
  keep <- c(1L,2L,4L,5L)

  reference_a <- stats::lm(
    Y ~ X,data=d[keep,]
  )

  reference_b <- stats::lm(
    Y ~ X + Z,data=d[keep,]
  )

  p1 <- stats::predict(
    reference_a,newdata=d
  )

  p2 <- stats::predict(
    reference_b,newdata=d
  )

  expect_identical(a$fit$rank,2L)
  expect_identical(b$fit$rank,3L)

  expect_equal(
    a$rows$prediction,
    unname(p1),tolerance=1e-10
  )

  expect_equal(
    b$rows$prediction,
    unname(p2),tolerance=1e-10
  )

  expect_true(all(
    a$rows$prediction_available
  ))

  expect_identical(
    b$rows$prediction_available,
    b$rows$candidate
  )

  expect_true(is.na(
    b$rows$estimable[3L]
  ))

  expect_identical(
    b$rows$prediction_status[3L],
    "invalid_predictor"
  )
})

test_that("T53 response and predictor exclusions do not create residuals", {

  f <- d124_fixture()

  for (block in c("4","8")) {

    r <- d124_evaluate(f,block)$rows

    expect_false(any(
      r$residual_available[c(3L,6L)]
    ))

    expect_false(any(
      r$fitted_available[c(3L,6L)]
    ))

    expect_true(all(is.na(
      r$residual[c(3L,6L)]
    )))

    expect_true(all(is.na(
      r$fitted[c(3L,6L)]
    )))

    expect_true(
      r$prediction_available[6L]
    )

    expect_true(r$estimable[6L])
  }
})

test_that("T54 preserves exact masks after filtering and transformation loss", {

  f <- d124_fixture(TRUE)

  a <- d124_evaluate(f,"4")
  b <- d124_evaluate(f,"8")

  expected_analysis <-
    c(TRUE,FALSE,FALSE,FALSE,FALSE,FALSE)

  expect_identical(
    a$model$original_id,101L
  )

  expect_identical(
    b$model$original_id,101L
  )

  expect_identical(
    a$rows$analysis,expected_analysis
  )

  expect_identical(
    b$rows$analysis,expected_analysis
  )

  expect_identical(
    a$rows$input_candidate,
    c(TRUE,FALSE,TRUE,FALSE,TRUE,TRUE)
  )

  expect_identical(
    b$rows$input_candidate,
    c(TRUE,FALSE,FALSE,FALSE,TRUE,TRUE)
  )

  expect_identical(
    a$rows$candidate,
    c(TRUE,FALSE,TRUE,FALSE,TRUE,TRUE)
  )

  expect_identical(
    b$rows$candidate,
    c(TRUE,FALSE,FALSE,FALSE,FALSE,TRUE)
  )

  expect_identical(
    a$rows$transform_valid,
    c(TRUE,NA,TRUE,NA,TRUE,TRUE)
  )

  expect_identical(
    b$rows$transform_valid,
    c(TRUE,NA,NA,NA,FALSE,TRUE)
  )

  expect_identical(
    a$rows$original_id[a$rows$candidate],
    c(101L,103L,105L,106L)
  )

  expect_identical(
    b$rows$original_id[b$rows$candidate],
    c(101L,106L)
  )
})

test_that("T54 distinguishes filtered predictor and transformation exclusions", {

  f <- d124_fixture(TRUE)

  a <- d124_evaluate(f,"4")$rows
  b <- d124_evaluate(f,"8")$rows

  expect_identical(
    a$prediction_status[2L],"filtered"
  )

  expect_identical(
    b$prediction_status[2L],"filtered"
  )

  expect_identical(
    b$prediction_status[3L],
    "invalid_predictor"
  )

  expect_identical(
    a$prediction_status[4L],
    "invalid_predictor"
  )

  expect_identical(
    b$prediction_status[4L],
    "invalid_predictor"
  )

  expect_identical(
    b$prediction_status[5L],
    "invalid_transform"
  )

  expect_true(a$candidate[5L])

  expect_false(b$candidate[5L])

  expect_true(is.na(b$estimable[5L]))

  expect_true(is.na(b$prediction[5L]))

  expect_false(
    b$prediction_available[5L]
  )
})

test_that("T54 separates candidacy from estimability at rank one", {

  f <- d124_fixture(TRUE)

  a <- d124_evaluate(f,"4")
  b <- d124_evaluate(f,"8")

  expect_identical(a$fit$rank,1L)
  expect_identical(b$fit$rank,1L)

  expect_identical(a$fit$df_residual,0L)
  expect_identical(b$fit$df_residual,0L)

  expect_identical(
    a$rows$estimable,
    c(TRUE,NA,FALSE,NA,FALSE,TRUE)
  )

  expect_identical(
    b$rows$estimable,
    c(TRUE,NA,NA,NA,NA,TRUE)
  )

  expected <- c(
    TRUE,FALSE,FALSE,FALSE,FALSE,TRUE
  )

  expect_identical(
    a$rows$prediction_available,expected
  )

  expect_identical(
    b$rows$prediction_available,expected
  )

  expect_equal(
    a$rows$prediction,
    c(3,NA,NA,NA,NA,3),
    tolerance=1e-10
  )

  expect_equal(
    b$rows$prediction,
    c(3,NA,NA,NA,NA,3),
    tolerance=1e-10
  )

  expect_identical(
    a$rows$prediction_status[c(3L,5L)],
    rep("not_estimable",2L)
  )
})

test_that("T54 preserves certified residual zero in the sole fitted row", {

  f <- d124_fixture(TRUE)

  for (block in c("4","8")) {

    r <- d124_evaluate(f,block)$rows

    expected <- c(
      TRUE,FALSE,FALSE,FALSE,FALSE,FALSE
    )

    expect_identical(
      r$fitted_available,expected
    )

    expect_identical(
      r$residual_available,expected
    )

    expect_equal(
      r$fitted,c(3,rep(NA_real_,5L))
    )

    expect_equal(
      r$residual,c(0,rep(NA_real_,5L))
    )

    expect_identical(
      r$residual_resolution[1L],
      "certified_zero"
    )

    expect_true(
      r$prediction_available[6L]
    )

    expect_false(
      r$residual_available[6L]
    )
  }
})

test_that("T53 and T54 preserve order determinism and authorization barriers", {

  for (quadratic in c(FALSE,TRUE)) {

    f <- d124_fixture(quadratic)

    before <- serialize(f,NULL)

    for (block in c("4","8")) {

      a <- d124_evaluate(f,block)
      b <- d124_evaluate(f,block)

      expect_identical(a,b)

      expect_identical(
        a$rows$original_id,101:106
      )

      expect_identical(
        a$result$fit_identity_status,
        "complete_model_snapshot_matched"
      )

      expect_false(
        a$result$fit_authorized
      )

      expect_false(
        a$result$output_authorized
      )

      expect_false(
        a$result$execution_context_authorized
      )

      expect_identical(
        a$result$host_freshness,
        "unverified"
      )
    }

    expect_identical(
      serialize(f,NULL),before
    )
  }
})

# D119: preserve declared levels and evaluate
# estimability in the observed design.

prediction_factor_model <- function() {

  m <- list(
    list(
      kind="header",version=1L,
      scope="test",origin="test",
      revision="1",counter="5",
      last_operation="op1",
      intercept=TRUE,
      hierarchy="strong"
    ),
    list(
      kind="variable",id="1",
      label="Y",role="response"
    ),
    list(
      kind="variable",id="2",
      label="F",role="factor",
      reference="A",level_count=3L
    ),
    list(
      kind="level",owner="2",
      position=1L,value="A"
    ),
    list(
      kind="level",owner="2",
      position=2L,value="B"
    ),
    list(
      kind="level",owner="2",
      position=3L,value="C"
    ),
    list(
      kind="block",id="3",
      position=1L,label="M1"
    ),
    list(
      kind="term",id="4",
      family="original"
    ),
    list(
      kind="operand",owner="4",
      position=1L,target="2"
    ),
    list(
      kind="request",id="5",
      block="3",term="4",
      position=1L,origin="test"
    ),
    list(
      kind="operation",
      operation="op1",
      prior="0",revision="1",
      action="structure",
      intent="create_fixture"
    )
  )

  for (i in seq_len(5L)) {

    m <- c(m,list(
      list(
        kind="event",
        operation="op1",
        position=i,
        target=as.character(i),
        change="create"
      )
    ))
  }

  checked <- .saraRegressionSpecValidate(m)

  stopifnot(!is.null(checked$model))

  checked$model
}

prediction_factor_fixture <- function(
    observed=c("A","B","C"),
    unknown=FALSE) {

  d <- data.frame(
    Y=c(1,3,4,6,9,13),
    F=factor(
      rep(c("A","B","C"),each=2L),
      levels=c("A","B","C")
    )
  )

  d$Y[!as.character(d$F) %in% observed] <-
    NA_real_

  if (unknown) {

    d$F <- as.character(d$F)
    d$F[1L] <- "D"
    d$Y[1L] <- NA_real_

  }

  ids <- 101:106

  captured <- capture_fixture(
    m=prediction_factor_model(),
    d=d,
    b=list(
      list(variable="1",name="Y"),
      list(variable="2",name="F")
    ),
    ids=ids,
    original_ids=ids
  )

  list(
    captured=captured,
    data=d,
    original_id=ids
  )
}

prediction_factor_evaluate <- function(
    observed=c("A","B","C"),
    unknown=FALSE) {

  f <- prediction_factor_fixture(
    observed,unknown
  )

  a <- d124_evaluate(f,"3")

  a$data <- f$data

  a
}

test_that("factor prediction control preserves the three declared columns", {

  a <- prediction_factor_evaluate()

  expected <- cbind(
    1,
    rep(c(0,1,0),each=2L),
    rep(c(0,0,1),each=2L)
  )

  expect_equal(
    unname(a$model$X),
    expected
  )

  expect_identical(a$fit$p,3L)
  expect_identical(a$fit$rank,3L)

  expect_true(all(a$rows$analysis))
  expect_true(all(a$rows$candidate))
  expect_true(all(a$rows$estimable))
  expect_true(all(a$rows$prediction_available))

  expect_equal(
    a$rows$prediction,
    c(2,2,5,5,11,11),
    tolerance=1e-10
  )

  expect_equal(
    a$rows$residual,
    c(-1,1,-1,1,-2,2),
    tolerance=1e-10
  )
})

test_that("T43 retains the absent reference level in the design", {

  a <- prediction_factor_evaluate(
    c("B","C")
  )

  expect_identical(
    a$model$original_id,103:106
  )

  expect_identical(a$fit$p,3L)
  expect_identical(a$fit$rank,2L)

  expect_equal(
    unname(a$model$X),
    rbind(
      c(1,1,0),
      c(1,1,0),
      c(1,0,1),
      c(1,0,1)
    )
  )

  expect_identical(
    a$rows$analysis,
    c(FALSE,FALSE,TRUE,TRUE,TRUE,TRUE)
  )

  expect_true(all(
    a$rows$input_candidate
  ))

  expect_true(all(
    a$rows$transform_valid
  ))

  expect_true(all(
    a$rows$candidate
  ))
})

test_that("T43 predicts observed levels but not the absent reference", {

  a <- prediction_factor_evaluate(
    c("B","C")
  )

  expected <- c(
    FALSE,FALSE,TRUE,TRUE,TRUE,TRUE
  )

  expect_identical(
    a$rows$estimable,expected
  )

  expect_identical(
    a$rows$prediction_available,expected
  )

  expect_equal(
    a$rows$prediction,
    c(NA_real_,NA_real_,5,5,11,11),
    tolerance=1e-10
  )

  expect_identical(
    a$rows$prediction_status[1:2],
    rep("not_estimable",2L)
  )

  expect_true(all(is.na(
    a$rows$fitted[1:2]
  )))

  expect_true(all(is.na(
    a$rows$residual[1:2]
  )))
})

test_that("T43 predictions match independently computed group means", {

  a <- prediction_factor_evaluate(
    c("B","C")
  )

  reference <- tapply(
    a$data$Y,
    a$data$F,
    mean,
    na.rm=TRUE
  )

  expect_equal(
    a$rows$prediction[3:6],
    as.numeric(reference[c("B","B","C","C")]),
    tolerance=1e-10
  )

  expect_equal(
    a$rows$residual[3:6],
    c(-1,1,-2,2),
    tolerance=1e-10
  )

  expect_true(all(
    a$rows$residual_available[3:6]
  ))

  expect_false(any(
    a$rows$residual_available[1:2]
  ))
})

test_that("T44 preserves the complete design with only one observed level", {

  a <- prediction_factor_evaluate("B")

  expect_identical(
    a$model$original_id,103:104
  )

  expect_identical(a$fit$p,3L)
  expect_identical(a$fit$rank,1L)

  expect_equal(
    unname(a$model$X),
    rbind(c(1,1,0),c(1,1,0))
  )

  expect_true(all(
    a$rows$candidate
  ))

  expect_identical(
    a$rows$analysis,
    c(FALSE,FALSE,TRUE,TRUE,FALSE,FALSE)
  )
})

test_that("T44 only the observed level is estimable", {

  a <- prediction_factor_evaluate("B")

  expected <- c(
    FALSE,FALSE,TRUE,TRUE,FALSE,FALSE
  )

  expect_identical(
    a$rows$estimable,expected
  )

  expect_identical(
    a$rows$prediction_available,expected
  )

  expect_equal(
    a$rows$prediction,
    c(NA_real_,NA_real_,5,5,NA_real_,NA_real_),
    tolerance=1e-10
  )

  expect_identical(
    a$rows$prediction_status[!expected],
    rep("not_estimable",4L)
  )

  expect_identical(
    a$rows$residual_available,expected
  )

  expect_equal(
    a$rows$residual,
    c(NA_real_,NA_real_,-1,1,NA_real_,NA_real_),
    tolerance=1e-10
  )

  expect_false(a$result$output_authorized)
})

test_that("declared but unobserved levels differ from unknown levels", {

  # A declared level remains a valid candidate
  # even when absent from the analytical sample.

  a <- prediction_factor_evaluate(c("B","C"))

  expect_true(all(a$rows$candidate[1:2]))
  expect_false(any(a$rows$estimable[1:2]))

  expect_identical(
    a$rows$prediction_status[1:2],
    rep("not_estimable",2L)
  )

  expect_true(all(is.na(
    a$rows$prediction[1:2]
  )))

  # An incompatible binding must be blocked,
  # rather than silently dropping a new level.

  f <- prediction_factor_fixture(
    c("B","C"),
    unknown=TRUE
  )

  d <- f$data

  typed <- d

  typed$F <- factor(
    typed$F,
    levels=c("A","B","C","D")
  )

  bindings <- list(
    list(variable="1",name="Y"),
    list(variable="2",name="F")
  )

  for (data in list(d,typed)) {

    captured <- capture_fixture(
      m=prediction_factor_model(),
      d=data,
      b=bindings,
      ids=101:106,
      original_ids=101:106
    )

    expect_identical(
      captured$status,"blocked"
    )

    expect_identical(
      captured$code,
      "builder_resolution_not_ready"
    )

    expect_identical(
      captured$resolution$status,
      "unresolved"
    )

    expect_identical(
      unname(
        captured$resolution$semantic_states["2"]
      ),
      "incompatible"
    )

    expect_true(
      "2" %in% captured$resolution$unresolved
    )

    expect_false(
      captured$resolution$resolution_ready
    )

    expect_false(captured$fit_authorized)

    r <- original_profiles(
      captured,budget
    )

    expect_identical(
      r$code,"invalid_prediction_capture"
    )

    expect_null(r[["blocks"]])
  }
})

test_that("factor prediction preserves order and determinism across deficient designs", {

  for (observed in list(
    c("A","B","C"),
    c("B","C"),
    "B"
  )) {

    a <- prediction_factor_evaluate(observed)
    b <- prediction_factor_evaluate(observed)

    expect_identical(a,b)

    expect_identical(
      a$rows$original_id,101:106
    )

    expect_identical(
      a$result$fit_identity_status,
      "complete_model_snapshot_matched"
    )

    expect_false(
      a$result$fit_authorized
    )

    expect_false(
      a$result$output_authorized
    )

    expect_false(
      a$result$execution_context_authorized
    )
  }
})

# D.5.5: preserve the numerical availability
# contract of the original engine.

test_that("analytic metadata transfers original availability states", {

  for (key in c("4","11")) {

    f <- prediction_rows_fixture(block=key)

    r <- evaluate_prediction_rows(f)

    expect_identical(
      r$status,"prediction_rows_prepared"
    )

    i <- match(
      f$fit$original_id,
      r$rows$original_id
    )

    for (quantity in c("fitted","residual")) {

      field <- if (quantity=="residual")
        "residuals" else "fitted"

      a <- f$fit$availability[[field]]

      expect_identical(
        r$rows[[paste0(quantity,"_status")]][i],
        unname(a$status)
      )

      expect_identical(
        r$rows[[paste0(quantity,"_reason")]][i],
        unname(a$reason)
      )

      expect_identical(
        r$rows[[paste0(quantity,"_available")]][i],
        unname(a$status=="ok")
      )
    }
  }
})

test_that("outside-analysis rows retain explicit not-applicable states", {

  f <- prediction_rows_fixture()

  r <- evaluate_prediction_rows(f)

  i <- which(!r$rows$analysis)

  expect_true(length(i)>0L)

  for (quantity in c("fitted","residual")) {

    expect_identical(
      r$rows[[paste0(quantity,"_status")]][i],
      rep("not_applicable",length(i))
    )

    expect_identical(
      r$rows[[paste0(quantity,"_reason")]][i],
      rep("outside_analysis_sample",length(i))
    )

    expect_false(any(
      r$rows[[paste0(quantity,"_available")]][i]
    ))

    expect_true(all(is.na(
      r$rows[[quantity]][i]
    )))
  }
})

test_that("T54 preserves certified zero and original availability", {

  f <- d124_fixture(TRUE)

  for (key in c("4","8")) {

    r <- d124_evaluate(f,key)$rows

    expect_identical(
      r$residual_status[1L],"ok"
    )

    expect_true(is.na(
      r$residual_reason[1L]
    ))

    expect_identical(
      r$residual_resolution[1L],
      "certified_zero"
    )

    expect_identical(
      r$residual[1L],0
    )

    expect_true(
      r$residual_available[1L]
    )
  }
})

test_that("uncertain analytic residuals are not reconstructed from predictions", {

  c <- capture_fixture(
    m=fixtures$marginality_fixture(TRUE),
    d=fixtures$marginality_data()
  )

  f <- prediction_rows_fixture(
    captured=c,block="4"
  )

  context <- fit_context(
    f$model,budget
  )

  r <- context_rows(
    f$block,f$model,context,budget
  )

  expect_identical(
    r$status,"prediction_rows_prepared"
  )

  i <- match(
    c(105L,114L),
    r$rows$original_id
  )

  expect_true(all(
    r$rows$analysis[i]
  ))

  expect_identical(
    r$rows$residual_status[i],
    rep("precision_insufficient",2L)
  )

  expect_identical(
    r$rows$residual_resolution[i],
    rep("precision_insufficient",2L)
  )

  expect_false(any(
    r$rows$residual_available[i]
  ))

  expect_true(all(is.na(
    r$rows$residual[i]
  )))

  j <- match(
    f$fit$original_id,
    r$rows$original_id
  )

  expect_identical(
    r$rows$residual_reason[j],
    unname(f$fit$availability$residuals$reason)
  )

  expect_equal(
    r$rows$residual[j],
    unname(f$fit$residuals)
  )
})

test_that("analytic metadata rejects finite values marked unavailable", {

  f <- prediction_rows_fixture()

  f$fit$availability$residuals$status[1L] <-
    "precision_insufficient"

  f$fit$availability$residuals$reason[1L] <-
    "precision_insufficient"

  f$fit$resolution$residuals[1L] <-
    "precision_insufficient"

  r <- evaluate_prediction_rows(f)

  expect_identical(
    r$code,"inconsistent_analytic_quantity"
  )

  expect_null(r[["rows"]])
})

test_that("analytic metadata rejects missing values marked available", {

  f <- prediction_rows_fixture()

  f$fit$fitted[1L] <- NA_real_

  r <- evaluate_prediction_rows(f)

  expect_identical(
    r$code,"inconsistent_analytic_quantity"
  )

  expect_null(r[["rows"]])
})

test_that("analytic metadata rejects falsely certified zero", {

  f <- prediction_rows_fixture()

  expect_true(
    f$fit$fitted[1L] != 0
  )

  f$fit$resolution$fitted[1L] <-
    "certified_zero"

  r <- evaluate_prediction_rows(f)

  expect_identical(
    r$code,"inconsistent_analytic_quantity"
  )

  expect_null(r[["rows"]])
})

test_that("analytic metadata rejects incomplete availability evidence", {

  f <- prediction_rows_fixture()

  f$fit$availability$residuals$reason <-
    NULL

  r <- evaluate_prediction_rows(f)

  expect_identical(
    r$code,"invalid_analytic_quantity"
  )

  expect_null(r[["rows"]])
})

# D.5.6: integrated construction and provenance.

pipeline <- .saraRegressionBuilderPredictionPipeline

pipeline_fixture <- function(
    captured=prediction_fixture(),
    limit=budget) {

  input <- unserialize(captured$snapshot)

  do.call(
    pipeline,
    c(input,list(byte_budget=limit))
  )
}

test_that("integrated pipeline builds all blocks from one input", {

  r <- pipeline_fixture()

  expect_identical(
    r$status,"prediction_pipeline_prepared"
  )

  expect_identical(
    names(r$blocks),c("4","11")
  )

  expect_identical(
    r$original_id,101:118
  )

  expect_identical(
    r$analysis_ids,
    setdiff(101:118,c(102L,103L,107L))
  )

  expect_identical(
    r$context_origin,
    "single_internal_capture"
  )

  for (key in names(r$blocks)) {

    b <- r$blocks[[key]]

    expect_identical(
      b$original_id,r$original_id
    )

    expect_identical(
      b$rows$original_id[b$rows$analysis],
      r$analysis_ids
    )

    expect_identical(
      b$context_origin,
      "single_internal_capture"
    )

    expect_identical(
      b$fit_identity_status,
      "complete_model_snapshot_matched"
    )

    expect_false(b$output_authorized)
  }
})

test_that("integrated pipeline reproduces independently evaluated blocks", {

  c <- prediction_fixture()

  r <- pipeline_fixture(c)

  expect_identical(
    r$status,"prediction_pipeline_prepared"
  )

  for (key in c("4","11")) {

    f <- prediction_rows_fixture(
      captured=c,
      block=key
    )

    reference <- evaluate_prediction_rows(f)

    expect_identical(
      r$blocks[[key]]$rows,
      reference$rows
    )

    expect_identical(
      r$blocks[[key]]$counts,
      reference$counts
    )
  }
})

test_that("integrated pipeline preserves T53 and T54 results", {

  for (quadratic in c(FALSE,TRUE)) {

    f <- d124_fixture(quadratic)

    r <- pipeline_fixture(f$captured)

    expect_identical(
      r$status,"prediction_pipeline_prepared"
    )

    expect_identical(
      names(r$blocks),c("4","8")
    )

    for (key in c("4","8")) {

      reference <- d124_evaluate(f,key)

      expect_identical(
        r$blocks[[key]]$rows,
        reference$rows
      )

      expect_false(
        r$blocks[[key]]$output_authorized
      )
    }
  }
})

test_that("integrated pipeline preserves T43 and T44 estimability", {

  for (observed in list(
    c("B","C"),"B"
  )) {

    f <- prediction_factor_fixture(
      observed
    )

    r <- pipeline_fixture(f$captured)

    reference <-
      prediction_factor_evaluate(observed)

    expect_identical(
      r$status,"prediction_pipeline_prepared"
    )

    expect_identical(
      r$blocks[["3"]]$rows,
      reference$rows
    )
  }
})

test_that("integrated pipeline preserves unresolved residuals", {

  c <- capture_fixture(
    m=fixtures$marginality_fixture(TRUE),
    d=fixtures$marginality_data()
  )

  r <- pipeline_fixture(c)

  expect_identical(
    r$status,"prediction_pipeline_prepared"
  )

  rows <- r$blocks[["4"]]$rows

  i <- match(c(105L,114L),rows$original_id)

  expect_true(all(
    rows$fitted_available[i]
  ))

  expect_false(any(
    rows$residual_available[i]
  ))

  expect_true(all(is.na(
    rows$residual[i]
  )))

  expect_identical(
    rows$residual_resolution[i],
    rep("precision_insufficient",2L)
  )
})

test_that("integrated pipeline never consumes externally altered fits or profiles", {

  c <- prediction_fixture()

  before <- pipeline_fixture(c)

  f <- prediction_rows_fixture(c)

  context <- fit_context(f$model,budget)

  f$block$profiles$L[1L,2L] <-
    f$block$profiles$L[1L,2L]+1

  saved <- unserialize(context$snapshot)

  saved$fit$fitted[1L] <-
    saved$fit$fitted[1L]+1

  context$snapshot <- serialize(saved,NULL)

  # The integrated entry point receives neither
  # object and reconstructs its own fit and L.

  after <- pipeline_fixture(c)

  expect_identical(before,after)

  expect_false(
    any(c(
      "fit","context","profiles",
      "captured","stabilized"
    ) %in% names(formals(pipeline)))
  )

  expect_null(after[["context"]])
  expect_null(after[["fit"]])
})

test_that("integrated pipeline rebuilds after a change in original data", {

  c <- prediction_fixture()

  input <- unserialize(c$snapshot)

  a <- do.call(
    pipeline,
    c(input,list(byte_budget=budget))
  )

  # ID 107 lacks a response but remains
  # eligible for M1 prediction.

  input$data$X[7L] <-
    input$data$X[7L]+0.25

  b <- do.call(
    pipeline,
    c(input,list(byte_budget=budget))
  )

  expect_identical(
    a$status,"prediction_pipeline_prepared"
  )

  expect_identical(
    b$status,"prediction_pipeline_prepared"
  )

  expect_identical(
    a$analysis_ids,b$analysis_ids
  )

  expect_equal(
    a$blocks[["4"]]$rows$fitted,
    b$blocks[["4"]]$rows$fitted
  )

  expect_false(isTRUE(all.equal(
    a$blocks[["4"]]$rows$prediction[7L],
    b$blocks[["4"]]$rows$prediction[7L]
  )))

  expect_false(
    b$blocks[["4"]]$rows$residual_available[7L]
  )
})

test_that("integrated pipeline blocks incompatible factor bindings", {

  f <- prediction_factor_fixture(
    c("B","C"),unknown=TRUE
  )

  f$data$F <- factor(
    f$data$F,
    levels=c("A","B","C","D")
  )

  r <- pipeline(
    model=prediction_factor_model(),
    bindings=list(
      list(variable="1",name="Y"),
      list(variable="2",name="F")
    ),
    data=f$data,
    original_id=101:106,
    original_ids=101:106,
    active=rep(TRUE,6L),
    byte_budget=budget
  )

  expect_identical(
    r$status,"blocked"
  )

  expect_identical(
    r$stage,"capture"
  )

  expect_identical(
    r$code,"builder_resolution_not_ready"
  )

  expect_null(r[["blocks"]])
  expect_false(r$output_authorized)
})

test_that("integrated pipeline accumulates retained resource allowances", {

  r <- pipeline_fixture()

  expect_identical(
    r$status,"prediction_pipeline_prepared"
  )

  a <- r$resources$blocks[["4"]]
  b <- r$resources$blocks[["11"]]

  expect_gt(
    a$retained_after,
    a$retained_before
  )

  expect_identical(
    b$retained_before,
    a$retained_after
  )

  expect_lt(
    b$available_before,
    a$available_before
  )

  expect_lt(
    r$resources$retained_estimate,
    budget
  )

  expect_identical(
    r$resources$estimation,
    "provisional_accumulated_allowance"
  )
})

test_that("integrated pipeline rejects insufficient budgets without partial results", {

  r <- pipeline_fixture(limit=1)

  expect_identical(
    r$status,"resource_limit"
  )

  expect_null(r[["blocks"]])
  expect_false(r$output_authorized)

  r <- pipeline_fixture(limit=100000)

  expect_identical(
    r$status,"resource_limit"
  )

  expect_null(r[["blocks"]])
  expect_false(r$output_authorized)
})

test_that("integrated pipeline preserves empty sample as a no-fit result", {

  input <- unserialize(
    prediction_fixture()$snapshot
  )

  input$active[] <- FALSE

  r <- do.call(
    pipeline,
    c(input,list(byte_budget=budget))
  )

  expect_identical(
    r$status,"empty_sample"
  )

  expect_null(r[["blocks"]])
  expect_false(r$fit_authorized)
  expect_false(r$output_authorized)
})

test_that("integrated pipeline is deterministic immutable and unauthorized", {

  c <- prediction_fixture()

  before <- serialize(c,NULL)

  a <- pipeline_fixture(c)
  b <- pipeline_fixture(c)

  expect_identical(
    a$status,"prediction_pipeline_prepared"
  )

  expect_identical(a,b)

  expect_identical(
    serialize(c,NULL),before
  )

  expect_identical(
    a$host_freshness,"unverified"
  )

  expect_false(a$fit_authorized)
  expect_false(a$output_authorized)
  expect_false(a$execution_context_authorized)
})
