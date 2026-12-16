sys.source(
  testthat::test_path(
    "fixtures", "regression-spec", "model-fixture.R"
  ),
  envir = environment()
)

prepare_sample <- .saraRegressionBuilderPrepareSample
stabilize <- .saraRegressionBuilderStabilizeSample
evaluate <- .saraRegressionBuilderEvaluateIteration

budget <- 1e8

make_polynomial <- function(
    m, id, family, degree,
    variable = NULL) {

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

  m
}

# Controlled evaluator for testing loop mechanics.
# Artificial exclusions are used only in tests.

scripted_evaluator <- function(
    removals,
    provisional_error = FALSE) {

  calls <- 0L

  function(plan, d, ids, limit, covariance) {

    calls <<- calls + 1L

    r <- evaluate(
      plan, d, ids, limit, covariance
    )

    stopifnot(
      identical(r$status, "iteration_valid")
    )

    if (calls > length(removals))
      return(r)

    removed <- ids[
      ids %in% removals[[calls]]
    ]

    stopifnot(length(removed) > 0L)

    r$status <- "iteration_exclusions"

    r$row_valid <- !ids %in% removed

    r$invalid_ids <- removed

    r$exclusions <- data.frame(
      original_id = removed,
      kind = rep("controlled_test", length(removed)),
      key = rep("test", length(removed)),
      reason = rep(
        "invalid_transform", length(removed)
      ),
      detail = rep("test_only", length(removed)),
      stringsAsFactors = FALSE
    )

    if (provisional_error && calls == 1L)
      r$deferred_errors <- list(
        controlled_basis = list(
          status = "basis_error",
          code = "controlled_global_error"
        )
      )

    r
  }
}

test_that("a valid sample stabilizes in one evaluation", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  r <- stabilize(p, budget)

  expect_identical(r$status, "sample_stable")
  expect_equal(r$evaluations, 1)
  expect_length(r$history, 1L)
  expect_length(r$removed_ids, 0L)

  expect_identical(
    r$sample$original_id, 101:104
  )

  expect_identical(
    r$evaluation$status, "iteration_valid"
  )

  expect_identical(
    r$evaluation$original_id,
    r$sample$original_id
  )

  expect_equal(r$history[[1L]]$n_before, 4)
  expect_equal(r$history[[1L]]$n_after, 4)

  expect_false(r$fit_authorized)
  expect_false(r$execution_context_authorized)
})

test_that("T51 stabilizes automatically on the correct sample", {

  m <- make_polynomial(
    model, "5", "ordinary", 2L
  )

  m <- make_polynomial(
    m, "6", "orthogonal", 2L,
    variable = "2"
  )

  d <- data[rep(1L, 6L), , drop = FALSE]

  rownames(d) <- NULL

  d$X <- c(1:5, 1e200)
  d$Y <- as.double(1:6)

  p <- prepare_sample(
    m, bindings, d,
    101:106, rep(TRUE, 6L), budget
  )

  expect_identical(p$status, "sample_prepared")

  r <- stabilize(p, budget)

  expect_identical(r$status, "sample_stable")
  expect_equal(r$evaluations, 2)
  expect_length(r$history, 2L)

  expect_identical(r$initial_ids, 101:106)

  expect_identical(
    r$sample$original_id, 101:105
  )

  expect_identical(r$removed_ids, 106L)

  expect_identical(
    r$history[[1L]]$removed_ids, 106L
  )

  expect_equal(r$history[[1L]]$n_before, 6)
  expect_equal(r$history[[1L]]$n_after, 5)

  expect_equal(r$history[[2L]]$n_before, 5)
  expect_equal(r$history[[2L]]$n_after, 5)

  expect_equal(
    r$sample$response, as.double(1:5)
  )

  b <- Filter(
    function(b) b$basis$family == "orthogonal",
    r$evaluation$bases
  )[[1L]]

  expect_equal(
    as.double(b$matrix),
    as.double(stats::poly(1:5, 2L)),
    tolerance = 1e-12
  )

  expect_identical(
    b$original_id, 101:105
  )

  expect_length(
    r$evaluation$deferred_errors, 0L
  )

  expect_false(r$fit_authorized)
})

test_that("T52 terminates without arbitrary row removal", {

  m <- make_polynomial(
    model, "5", "orthogonal", 3L
  )

  d <- data
  d$X <- c(1, 2, 3, 1)

  p <- prepare_sample(
    m, bindings, d,
    101:104, rep(TRUE, 4L), budget
  )

  r <- stabilize(p, budget)

  expect_identical(r$status, "basis_error")

  expect_identical(
    r$code,
    "unresolved_global_basis_error"
  )

  expect_equal(r$evaluations, 1)
  expect_length(r$removed_ids, 0L)

  expect_identical(
    r$sample$original_id, 101:104
  )

  expect_true(
    "insufficient_distinct_values" %in%
      r$diagnostic$deferred_codes
  )

  expect_null(r[["evaluation"]])
  expect_false(r$fit_authorized)
})

test_that("multiple iterations are monotone and never readmit rows", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  scripted <- scripted_evaluator(
    list(102L, 104L)
  )

  r <- stabilize(
    p, budget, evaluator = scripted
  )

  expect_identical(r$status, "sample_stable")
  expect_equal(r$evaluations, 3)

  expect_identical(
    r$sample$original_id, c(101L, 103L)
  )

  expect_identical(
    r$removed_ids, c(102L, 104L)
  )

  expect_equal(
    vapply(r$history, function(h) h$n_before, 0),
    c(4, 3, 2)
  )

  expect_equal(
    vapply(r$history, function(h) h$n_after, 0),
    c(3, 2, 2)
  )

  expect_equal(r$max_evaluations, 5)

  expect_lte(
    r$evaluations, r$max_evaluations
  )

  expect_equal(
    r$sample$response,
    data$Y[c(1L, 3L)]
  )
})

test_that("controlled global failure can recover after evidenced removal", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  scripted <- scripted_evaluator(
    list(104L),
    provisional_error = TRUE
  )

  r <- stabilize(
    p, budget, evaluator = scripted
  )

  expect_identical(r$status, "sample_stable")
  expect_equal(r$evaluations, 2)

  expect_identical(
    r$sample$original_id, 101:103
  )

  expect_true(
    "controlled_global_error" %in%
      r$history[[1L]]$deferred_codes
  )

  expect_length(
    r$history[[2L]]$deferred_codes, 0L
  )

  expect_false(r$fit_authorized)
})

test_that("complete sample exhaustion is terminal", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  scripted <- scripted_evaluator(
    list(101:104)
  )

  r <- stabilize(
    p, budget, evaluator = scripted
  )

  expect_identical(r$status, "empty_sample")
  expect_identical(r$code, "sample_exhausted")

  expect_equal(r$evaluations, 1)

  expect_length(r$sample$original_id, 0L)
  expect_equal(nrow(r$sample$data), 0)

  expect_identical(r$removed_ids, 101:104)

  expect_null(r[["evaluation"]])
  expect_false(r$fit_authorized)
})

test_that("initial empty samples require no evaluation", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(FALSE, 4L), budget
  )

  never <- function(...)
    stop("Evaluator must not be called")

  r <- stabilize(
    p, budget, evaluator = never
  )

  expect_identical(r$status, "empty_sample")

  expect_identical(
    r$code, "initial_sample_empty"
  )

  expect_equal(r$evaluations, 0)
  expect_length(r$history, 0L)
  expect_false(r$fit_authorized)
})

test_that("technical failures never trigger row removal", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  blocked <- function(...) {

    list(
      status = "resource_limit",
      code = "controlled_resource_limit",
      invalid_ids = 104L,
      fit_authorized = FALSE
    )
  }

  r <- stabilize(
    p, budget, evaluator = blocked
  )

  expect_identical(r$status, "resource_limit")
  expect_equal(r$evaluations, 1)

  expect_identical(
    r$sample$original_id, 101:104
  )

  expect_length(r$removed_ids, 0L)
  expect_length(r$history, 0L)
  expect_null(r[["evaluation"]])
})

test_that("inconsistent IDs are rejected before sample mutation", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  invalid <- function(...) {

    r <- evaluate(...)

    r$original_id <- rev(r$original_id)

    r
  }

  r <- stabilize(
    p, budget, evaluator = invalid
  )

  expect_identical(r$status, "internal_error")

  expect_identical(
    r$diagnostic$code,
    "iteration_id_mismatch"
  )

  expect_identical(
    r$sample$original_id, 101:104
  )

  expect_length(r$removed_ids, 0L)
})

test_that("exclusion status requires actual evidenced removal", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  invalid <- function(...) {

    r <- evaluate(...)

    r$status <- "iteration_exclusions"

    r
  }

  r <- stabilize(
    p, budget, evaluator = invalid
  )

  expect_identical(r$status, "internal_error")

  expect_identical(
    r$diagnostic$code,
    "inconsistent_iteration_status"
  )

  expect_length(r$removed_ids, 0L)
  expect_equal(r$evaluations, 1)
})

test_that("history budget blocks before numerical evaluation", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  never <- function(...)
    stop("Evaluator must not be called")

  r <- stabilize(
    p, 1, evaluator = never
  )

  expect_identical(r$status, "resource_limit")

  expect_identical(
    r$code,
    "stabilization_history_budget_exceeded"
  )

  expect_equal(r$evaluations, 0)
  expect_length(r$removed_ids, 0L)
  expect_false(r$fit_authorized)
})

test_that("history contains no provisional numerical matrices", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  r <- stabilize(
    p, budget,
    evaluator = scripted_evaluator(list(102L))
  )

  contains_matrix <- function(x) {

    if (is.matrix(x))
      return(TRUE)

    if (!is.list(x))
      return(FALSE)

    any(vapply(x, contains_matrix, FALSE))
  }

  expect_false(
    contains_matrix(r$history)
  )

  expect_true(
    contains_matrix(r$evaluation$bases)
  )

  expect_gt(
    r$history[[2L]]$history_reserve, 0
  )
})

test_that("stabilization is deterministic and immutable", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  before <- serialize(p, NULL)

  a <- stabilize(p, budget)
  b <- stabilize(p, budget)

  expect_identical(a, b)
  expect_identical(serialize(p, NULL), before)
})

finalize_sample <- .saraRegressionBuilderFinalizeSample

test_that("valid samples preserve historical F1-B masks", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  s <- stabilize(p, budget)

  r <- finalize_sample(s, budget)

  expect_identical(r$status, "sample_finalized")
  expect_identical(r$sample_status, "sample_stable")
  expect_identical(r$original_id, 101:104)

  expect_identical(r$initial, p$initial)

  expect_identical(
    r$masks$analysis_initial,
    p$initial$masks$analysis
  )

  expect_identical(
    r$masks$analysis,
    p$initial$masks$analysis
  )

  expect_true(all(r$masks$transform_valid))
  expect_equal(r$counts$analysis, 4)
  expect_equal(r$counts$invalid_transform, 0)
  expect_false(r$fit_authorized)
})

test_that("T51 final masks reflect transformation exclusions", {

  m <- make_polynomial(
    model, "5", "ordinary", 2L
  )

  m <- make_polynomial(
    m, "6", "orthogonal", 2L,
    variable = "2"
  )

  d <- data[rep(1L, 6L), , drop = FALSE]

  rownames(d) <- NULL

  d$X <- c(1:5, 1e200)
  d$Y <- as.double(1:6)

  p <- prepare_sample(
    m, bindings, d,
    101:106, rep(TRUE, 6L), budget
  )

  s <- stabilize(p, budget)

  r <- finalize_sample(s, budget)

  expect_identical(r$status, "sample_finalized")
  expect_identical(r$original_id, 101:105)

  expect_identical(
    r$masks$analysis_initial,
    rep(TRUE, 6L)
  )

  expect_identical(
    r$masks$analysis,
    c(rep(TRUE, 5L), FALSE)
  )

  expect_identical(
    r$masks$transform_valid,
    c(rep(TRUE, 5L), FALSE)
  )

  expect_identical(
    r$rows$primary,
    c(rep("valid", 5L), "invalid_transform")
  )

  expect_identical(
    r$rows$analytic_position,
    c(1:5, NA_integer_)
  )

  expect_equal(r$counts$analysis_initial, 6)
  expect_equal(r$counts$analysis, 5)
  expect_equal(r$counts$invalid_transform, 1)

  expect_equal(
    unname(r$counts$primary["invalid_transform"]),
    1L
  )

  expect_true(all(
    r$transform_exclusions$original_id == 106L
  ))

  expect_true(all(
    r$transform_exclusions$iteration == 1L
  ))
})

test_that("unexamined transformations are not declared valid", {

  d <- data

  d$X[2L] <- NA_real_
  d$Y[3L] <- NA_real_

  p <- prepare_sample(
    model, bindings, d,
    101:104,
    c(FALSE, TRUE, TRUE, TRUE),
    budget
  )

  r <- finalize_sample(
    stabilize(p, budget), budget
  )

  expect_identical(
    r$original_id, 104L
  )

  expect_identical(
    r$masks$transform_evaluated,
    c(FALSE, FALSE, FALSE, TRUE)
  )

  expect_identical(
    r$masks$transform_valid,
    c(NA, NA, NA, TRUE)
  )

  expect_identical(
    r$rows$transform_status,
    c(
      "not_evaluated",
      "not_evaluated",
      "not_evaluated",
      "valid"
    )
  )

  expect_identical(
    r$rows$primary,
    c(
      "filtered",
      "invalid_predictor",
      "invalid_response",
      "valid"
    )
  )
})

test_that("D61 primary precedence and multiple reasons are preserved", {

  d <- data

  d$Y[1L] <- NA_real_
  d$X[1L] <- NA_real_

  p <- prepare_sample(
    model, bindings, d,
    101:104,
    c(FALSE, TRUE, TRUE, TRUE),
    budget
  )

  r <- finalize_sample(
    stabilize(p, budget), budget
  )

  expect_identical(
    r$rows$primary[1L], "filtered"
  )

  reasons <- r$exclusions[
    r$exclusions$original_id == 101L,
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

  expect_true(all(is.na(
    r$exclusions$iteration
  )))
})

test_that("runtime masks and original analytic order remain distinct", {

  ids <- c(104L, 101L, 103L, 102L)

  p <- prepare_sample(
    model, bindings, data,
    ids, rep(TRUE, 4L), budget,
    original_ids = 101:105
  )

  s <- stabilize(
    p, budget,
    evaluator = scripted_evaluator(list(103L))
  )

  r <- finalize_sample(s, budget)

  expect_identical(
    r$runtime_ids, ids
  )

  expect_identical(
    r$original_id,
    c(101L, 102L, 104L)
  )

  expect_identical(
    r$masks$analysis,
    c(TRUE, TRUE, FALSE, TRUE)
  )

  expect_identical(
    r$rows$analytic_position,
    c(1L, 2L, NA_integer_, 3L, NA_integer_)
  )

  expect_identical(
    r$rows$primary,
    c(
      "valid",
      "valid",
      "invalid_transform",
      "valid",
      "filtered"
    )
  )

  expect_equal(
    unname(r$counts$primary["filtered"]),
    1L
  )

  expect_equal(
    sum(r$counts$primary), 5L
  )
})

test_that("prediction candidature remains explicitly provisional", {

  d <- data
  d$Y[1L] <- NA_real_

  p <- prepare_sample(
    model, bindings, d,
    101:104, rep(TRUE, 4L), budget
  )

  r <- finalize_sample(
    stabilize(p, budget), budget
  )

  expect_identical(
    r$prediction_status,
    "pending_block_specific_evaluation"
  )

  expect_true(
    r$masks$prediction_potential_initial[1L]
  )

  expect_false(
    r$masks$analysis[1L]
  )

  expect_null(
    r$masks[["prediction_potential"]]
  )

  expect_null(
    r$counts[["prediction_potential"]]
  )
})

test_that("iteration history and exclusion provenance reconcile", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  s <- stabilize(
    p, budget,
    evaluator = scripted_evaluator(
      list(104L, 102L)
    )
  )

  r <- finalize_sample(s, budget)

  expect_identical(
    r$transform_exclusions$original_id,
    c(102L, 104L)
  )

  expect_identical(
    r$transform_exclusions$iteration,
    c(2L, 1L)
  )

  expect_identical(
    r$original_id, c(101L, 103L)
  )

  expect_equal(
    r$counts$invalid_transform, 2
  )

  expect_equal(
    r$counts$analysis, 2
  )

  expect_identical(r$history, s$history)
})

test_that("exhausted samples have no final analytic rows", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  s <- stabilize(
    p, budget,
    evaluator = scripted_evaluator(
      list(101:104)
    )
  )

  r <- finalize_sample(s, budget)

  expect_identical(r$status, "sample_finalized")

  expect_identical(
    r$sample_status, "empty_sample"
  )

  expect_length(r$original_id, 0L)
  expect_false(any(r$masks$analysis))
  expect_equal(r$counts$analysis, 0)
  expect_equal(r$counts$invalid_transform, 4)
  expect_null(r[["evaluation"]])
  expect_false(r$fit_authorized)
})

test_that("initial empty samples preserve unevaluated transformations", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(FALSE, 4L), budget
  )

  r <- finalize_sample(
    stabilize(p, budget), budget
  )

  expect_identical(r$status, "sample_finalized")
  expect_equal(r$counts$analysis, 0)
  expect_equal(r$counts$invalid_transform, 0)
  expect_true(all(is.na(r$masks$transform_valid)))
  expect_length(r$history, 0L)
  expect_equal(nrow(r$transform_exclusions), 0L)
})

test_that("global failures cannot produce definitive masks", {

  m <- make_polynomial(
    model, "5", "orthogonal", 3L
  )

  d <- data
  d$X <- c(1, 2, 3, 1)

  p <- prepare_sample(
    m, bindings, d,
    101:104, rep(TRUE, 4L), budget
  )

  s <- stabilize(p, budget)

  r <- finalize_sample(s, budget)

  expect_identical(
    r$code, "sample_not_finalizable"
  )
})

test_that("inconsistent stabilization history is rejected", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  s <- stabilize(
    p, budget,
    evaluator = scripted_evaluator(
      list(102L)
    )
  )

  s$history[[1L]]$n_after <- 4

  r <- finalize_sample(s, budget)

  expect_identical(
    r$code,
    "inconsistent_stabilization_history"
  )
})

test_that("changed final data cannot bypass ID checks", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  s <- stabilize(p, budget)

  s$sample$data$X <-
    rev(s$sample$data$X)

  r <- finalize_sample(s, budget)

  expect_identical(
    r$code, "inconsistent_final_data"
  )
})

test_that("final metadata has an explicit resource gate", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  s <- stabilize(p, budget)

  r <- finalize_sample(s, 1)

  expect_identical(
    r$status, "resource_limit"
  )

  expect_identical(
    r$code,
    "sample_metadata_budget_exceeded"
  )

  expect_false(r$fit_authorized)
})

test_that("final sample metadata is deterministic and immutable", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  s <- stabilize(p, budget)

  before <- serialize(s, NULL)

  a <- finalize_sample(s, budget)
  b <- finalize_sample(s, budget)

  expect_identical(a, b)
  expect_identical(serialize(s, NULL), before)
})

test_that("centered bases are rebuilt after genuine exclusions", {

  m <- make_polynomial(
    model, "5", "ordinary", 2L
  )

  m <- make_polynomial(
    m, "6", "ordinary", 1L,
    variable = "2"
  )

  m <- c(m, list(
    list(
      kind = "bool_parameter",
      owner = "6",
      position = 2L,
      key = "centered",
      value = TRUE
    )
  ))

  d <- data[rep(1L, 6L), , drop = FALSE]

  rownames(d) <- NULL

  d$X <- c(1:5, 1e200)
  d$Y <- as.double(1:6)

  p <- prepare_sample(
    m, bindings, d,
    101:106, rep(TRUE, 6L), budget
  )

  expect_identical(
    p$status, "sample_prepared"
  )

  r <- stabilize(p, budget)

  expect_identical(
    r$status, "sample_stable"
  )

  expect_equal(r$evaluations, 2)

  expect_identical(
    r$sample$original_id, 101:105
  )

  centered <- Filter(
    function(b) isTRUE(b$basis$centered),
    r$evaluation$bases
  )

  expect_length(centered, 1L)

  expect_equal(
    centered[[1L]]$basis$center, 3
  )

  expect_equal(
    as.double(centered[[1L]]$matrix),
    as.double(1:5 - 3)
  )

  expect_identical(
    centered[[1L]]$original_id, 101:105
  )
})

test_that("a new execution starts from the active sample", {

  m <- make_polynomial(
    model, "5", "ordinary", 2L
  )

  d <- data

  d$X[1L] <- 1e200

  first <- stabilize(
    prepare_sample(
      m, bindings, d,
      101:104, rep(TRUE, 4L), budget
    ),
    budget
  )

  expect_identical(
    first$status, "sample_stable"
  )

  expect_identical(
    first$removed_ids, 101L
  )

  # New data: the formerly invalid observation
  # must be reconsidered from scratch.

  d$X[1L] <- 1

  second <- stabilize(
    prepare_sample(
      m, bindings, d,
      101:104, rep(TRUE, 4L), budget
    ),
    budget
  )

  expect_identical(
    second$status, "sample_stable"
  )

  expect_identical(
    second$initial_ids, 101:104
  )

  expect_identical(
    second$sample$original_id, 101:104
  )

  expect_length(second$removed_ids, 0L)
  expect_equal(second$evaluations, 1)
})

test_that("terminal numerical IDs cannot be silently reordered", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  s <- stabilize(p, budget)

  key <- names(s$evaluation$components)[1L]

  s$evaluation$components[[key]]$original_id <-
    rev(s$sample$original_id)

  r <- finalize_sample(s, budget)

  expect_identical(
    r$code,
    "invalid_stable_numerical_object"
  )
})

test_that("nonfinite terminal matrices cannot be accepted", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  s <- stabilize(p, budget)

  key <- names(s$evaluation$components)[1L]

  s$evaluation$components[[key]]$matrix[1, 1] <-
    Inf

  r <- finalize_sample(s, budget)

  expect_identical(
    r$code,
    "invalid_stable_numerical_object"
  )
})

test_that("terminal component provenance is checked", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  s <- stabilize(p, budget)

  key <- names(s$evaluation$components)[1L]

  s$evaluation$components[[key]]$
    structural_provenance <- list()

  r <- finalize_sample(s, budget)

  expect_identical(
    r$code,
    "invalid_stable_component_provenance"
  )
})

test_that("terminal response must remain aligned with sample", {

  p <- prepare_sample(
    model, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  s <- stabilize(p, budget)

  s$evaluation$response <-
    rev(s$evaluation$response)

  r <- finalize_sample(s, budget)

  expect_identical(
    r$code, "invalid_stable_evaluation"
  )
})

test_that("T51 real evaluator recovers from forced basis failure", {

  m <- make_polynomial(
    model, "5", "ordinary", 2L
  )

  m <- make_polynomial(
    m, "6", "orthogonal", 2L,
    variable = "2"
  )

  d <- data[rep(1L, 6L), , drop = FALSE]

  rownames(d) <- NULL

  d$X <- c(1:5, 1e200)
  d$Y <- as.double(1:6)

  p <- prepare_sample(
    m, bindings, d,
    101:106, rep(TRUE, 6L), budget
  )

  real_fit <- .saraRegressionBuilderOrthogonalFit

  calls <- integer()

  testthat::local_mocked_bindings(

    .saraRegressionBuilderOrthogonalFit =
      function(x, degree, byte_budget) {

        calls <<- c(calls, length(x))

        if (any(abs(x) > 1e150))
          return(list(
            status = "basis_error",
            code = "orthogonal_construction_failed",
            fit_authorized = FALSE
          ))

        real_fit(x, degree, byte_budget)
      },

    .package = "saRa"
  )

  r <- stabilize(p, budget)

  expect_identical(
    r$status, "sample_stable"
  )

  expect_identical(calls, c(6L, 5L))

  expect_equal(r$evaluations, 2)

  expect_identical(
    r$removed_ids, 106L
  )

  expect_identical(
    r$sample$original_id, 101:105
  )

  expect_true(
    "orthogonal_construction_failed" %in%
      r$history[[1L]]$deferred_codes
  )

  expect_gt(
    length(
      r$history[[1L]]$unavailable_components
    ), 0L
  )

  expect_length(
    r$history[[2L]]$deferred_codes, 0L
  )

  b <- Filter(
    function(b) b$basis$family == "orthogonal",
    r$evaluation$bases
  )[[1L]]

  expect_equal(
    as.double(b$matrix),
    as.double(stats::poly(1:5, 2L)),
    tolerance = 1e-12
  )

  final <- finalize_sample(r, budget)

  expect_identical(
    final$status, "sample_finalized"
  )
})

test_that("T52 forced global failure cannot remove otherwise valid rows", {

  m <- make_polynomial(
    model, "5", "orthogonal", 2L
  )

  p <- prepare_sample(
    m, bindings, data,
    101:104, rep(TRUE, 4L), budget
  )

  testthat::local_mocked_bindings(

    .saraRegressionBuilderOrthogonalFit =
      function(x, degree, byte_budget) {

        list(
          status = "basis_error",
          code = "orthogonal_construction_failed",
          fit_authorized = FALSE
        )
      },

    .package = "saRa"
  )

  r <- stabilize(p, budget)

  expect_identical(r$status, "basis_error")

  expect_identical(
    r$code,
    "unresolved_global_basis_error"
  )

  expect_identical(
    r$sample$original_id, 101:104
  )

  expect_length(r$removed_ids, 0L)
  expect_equal(r$evaluations, 1)

  expect_false(r$fit_authorized)
})
