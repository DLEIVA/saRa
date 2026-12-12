test_that("preparation preserves typed data and one observation per ID", {
  data <- data.frame(y = c(4, 7, 8), x = 1:3,
                     f = ordered(c("b", "a", "b"), levels = c("b", "a", "c")),
                     label = c("same", "same", NA), unused = NA_real_,
                     weights = c(1L, 3L, 2L), row.names = c("3", "7", "1"))
  ids <- c(104L, 101L, 102L)
  before <- serialize(data, NULL)
  prepare <- saRa:::.saraRegressionPrepare
  result <- prepare(data, "y", "x", "f", ids, rep(TRUE, 3),
                    ids, case_label = "label")

  expect_identical(result$status, "ok")
  expect_identical(result$counts, list(
    original = 3L, runtime = 3L, active = 3L, predictors_valid = 3L,
    valid = 3L, analysis = 3L, prediction_potential = 3L,
    primary = c(filtered = 0L, invalid_predictor = 0L, invalid_transform = 0L,
                invalid_response = 0L, valid = 3L)
  ))
  expect_identical(result$masks$original, c(TRUE, TRUE, TRUE))
  expect_identical(result$masks$analysis, c(TRUE, TRUE, TRUE))
  expect_identical(result$masks$prediction_potential, c(TRUE, TRUE, TRUE))
  expect_identical(result$analysis$original_id, c(104L, 101L, 102L))
  expect_identical(result$candidates$original_id, c(104L, 101L, 102L))
  expect_identical(result$analysis$data$y, c(4, 7, 8))
  expect_identical(result$analysis$data$x, 1:3)
  expect_identical(names(result$analysis$data), c("y", "x", "f"))
  expect_identical(names(result$candidates$data), c("x", "f"))
  expect_identical(result$candidates$data$f, data$f)
  expect_identical(row.names(result$analysis$data), c("1", "2", "3"))
  expect_identical(result$rows$case_label, c("same", "same", NA_character_))
  expect_identical(result$rows$analytic_position, 1:3)
  expect_identical(result$diagnostic$runtime_positions, 1:3)
  expect_identical(result$factor_levels$f,
                   list(declared = c("b", "a", "c"), observed = c("b", "a")))
  expect_identical(nrow(result$exclusions), 0L)
  expect_identical(serialize(data, NULL), before)
  expect_identical(prepare(data, "y", "x", "f", ids, rep(TRUE, 3),
                           ids, case_label = "label"), result)
})

test_that("the supplied union fixes one sample across blocks", {
  data <- data.frame(y = c(2, 4, NA, 7, 9), x = c(1, 2, 3, 4, NA),
                     z = c(9, NA, 7, 6, 5), unused = NaN)
  prepare <- saRa:::.saraRegressionPrepare
  ids <- c("a", "b", "c", "d", "e")
  full <- prepare(data, "y", c("x", "z", "x"), character(), ids, rep(TRUE, 5), ids)
  reduced <- prepare(data, "y", "x", character(), ids, rep(TRUE, 5), ids)

  expect_identical(full$analysis$original_id, c("a", "d"))
  expect_identical(full$candidates$original_id, c("a", "c", "d"))
  expect_identical(full$analysis$data$x, c(1, 4))
  expect_identical(full$analysis$data$z, c(9, 6))
  expect_identical(names(full$analysis$data), c("y", "x", "z"))
  expect_identical(full$exclusions$variable, c("z", "y", "x"))
  expect_identical(reduced$analysis$original_id, c("a", "b", "d"))
  expect_identical(reduced$candidates$original_id, c("a", "b", "c", "d"))
})

test_that("a declared NA factor level is unavailable and auxiliary levels preserve order", {
  data <- data.frame(
    y = 1:4, f = factor(c("a", NA, "a", "a"), exclude = NULL),
    ord = ordered(c("late", "early", NA, "early"), levels = c("early", "late"))
  )
  result <- saRa:::.saraRegressionPrepare(
    data, "y", character(), "f", 1:4, rep(TRUE, 4), 1:4, order_by = "ord"
  )

  expect_identical(result$analysis$original_id, c(1L, 3L, 4L))
  expect_identical(result$exclusions,
                   data.frame(original_id = 2L, reason = "invalid_predictor",
                              variable = "f", detail = "missing"))
  expect_identical(result$factor_levels$f, list(declared = c("a", NA), observed = "a"))
  expect_identical(result$rows$diagnostic_position, c(3L, 1L, NA, 2L))
  expect_identical(result$diagnostic$runtime_positions, c(4L, 1L))
})

test_that("D61 counts each row once while preserving every exclusion", {
  data <- data.frame(y = c(NA, NA, Inf, 4, 5, 6, 7),
                     x = c(Inf, NA, 3, -Inf, NaN, 6, 7),
                     f = factor(c(NA, NA, "a", "b", "a", "b", "a"),
                                levels = c("a", "b", "c")))
  result <- saRa:::.saraRegressionPrepare(
    data, "y", "x", "f", 11:17, c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE), 11:18
  )

  expect_identical(result$masks$active, c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(result$masks$predictors_valid, c(FALSE, FALSE, TRUE, FALSE, FALSE, TRUE, TRUE))
  expect_identical(result$masks$response_valid, c(FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE))
  expect_identical(result$masks$valid, c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, TRUE))
  expect_identical(result$masks$analysis, c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE))
  expect_identical(result$masks$prediction_potential, c(FALSE, FALSE, TRUE, FALSE, FALSE, TRUE, FALSE))
  expect_identical(result$rows$primary,
    c("filtered", "invalid_predictor", "invalid_response", "invalid_predictor",
      "invalid_predictor", "valid", "filtered", "filtered"))
  expect_identical(result$counts$primary,
    c(filtered = 3L, invalid_predictor = 3L, invalid_transform = 0L,
      invalid_response = 1L, valid = 1L))
  expect_identical(result$exclusions, data.frame(
    original_id = c(11L, 11L, 11L, 11L, 12L, 12L, 12L, 13L, 14L, 15L, 17L, 18L),
    reason = c("filtered", "invalid_predictor", "invalid_predictor", "invalid_response",
               "invalid_predictor", "invalid_predictor", "invalid_response",
               "invalid_response", "invalid_predictor", "invalid_predictor",
               "filtered", "filtered"),
    variable = c(NA, "x", "f", "y", "x", "f", "y", "y", "x", "x", NA, NA),
    detail = c(NA, "non_finite", "missing", "missing", "missing", "missing", "missing",
               "non_finite", "non_finite", "non_finite", NA, NA)
  ))
  expect_identical(result$analysis$original_id, 16L)
  expect_identical(result$candidates$original_id, c(13L, 16L))
  expect_identical(as.character(result$candidates$data$f), c("a", "b"))
  expect_identical(result$factor_levels$f,
                   list(declared = c("a", "b", "c"), observed = "b"))
})

test_that("original order, runtime order and diagnostic positions remain distinct", {
  ids <- c("S", "B", "A", "Z", "Q", "T")
  universe <- c("Q", "Z", "A", "B", "R", "S", "T")
  data <- data.frame(y = 1:6, x = c(1, 1, NA, 1, 1, 1),
                     ord = c(NA, 1, 1, 2, 1, Inf),
                     row.names = c("Q", "Z", "A", "B", "R", "S"))
  args <- list(data = data, response = "y", covariates = "x", factors = character(),
               original_id = ids, active = c(TRUE, TRUE, TRUE, FALSE, TRUE, TRUE))
  prepare <- saRa:::.saraRegressionPrepare
  result <- do.call(prepare, c(args, list(original_ids = universe, order_by = "ord")))
  default_order <- do.call(prepare, c(args, list(original_ids = universe)))
  unknown <- do.call(prepare, c(args, list(order_by = "ord")))

  expect_identical(result$rows$original_id, c("Q", "Z", "A", "B", "R", "S", "T"))
  expect_identical(result$rows$original_position, 1:7)
  expect_identical(result$rows$runtime_position, c(5L, 4L, 3L, 2L, NA, 1L, 6L))
  expect_identical(result$rows$analytic_position, c(3L, NA, NA, 2L, NA, 1L, 4L))
  expect_identical(result$rows$diagnostic_position, c(1L, 4L, 2L, 3L, NA, NA, NA))
  expect_identical(result$rows$order_value, c(1, 2, 1, 1, NA, NA, Inf))
  expect_identical(result$diagnostic,
                   list(runtime_positions = c(5L, 2L), order_basis = "original"))
  expect_identical(result$analysis$original_id, c("S", "B", "Q", "T"))
  expect_identical(default_order$analysis, result$analysis)
  expect_identical(default_order$rows$diagnostic_position, 1:7)
  expect_identical(default_order$diagnostic$runtime_positions, c(5L, 2L, 1L, 6L))

  expect_null(unknown$masks$original)
  expect_identical(unknown$counts$original, NA_integer_)
  expect_identical(unknown$counts$primary[["filtered"]], NA_integer_)
  expect_identical(unknown$counts$active, 5L)
  expect_identical(unknown$rows$original_position, rep(NA_integer_, 6))
  expect_identical(unknown$rows$original_id, c("S", "B", "A", "Z", "Q", "T"))
  expect_identical(unknown$rows$primary,
                   c("valid", "valid", "invalid_predictor", "filtered", "valid", "valid"))
  expect_identical(unknown$diagnostic,
                   list(runtime_positions = c(2L, 5L), order_basis = "runtime_only"))

  expanded <- saRa:::.saraRegressionExpandRows(c(10, 20, 30, 40),
                                               c("T", "S", "B", "Q"), universe)
  expect_identical(expanded,
                   list(status = "ok", original_id = c("Q", "Z", "A", "B", "R", "S", "T"),
                        values = c(40, NA, NA, 30, NA, 20, 10)))
})

test_that("empty samples, incomplete selections and an intercept-only input are distinct", {
  prepare <- saRa:::.saraRegressionPrepare
  data <- data.frame(y = c(NA_real_, NA_real_), f = factor(c("a", "b")))
  empty <- prepare(data, "y", character(), "f", 6:7, c(TRUE, TRUE), 6:7)
  omitted <- prepare(data[FALSE, ], "y", character(), "f", integer(), logical(), 6:7)
  zero <- prepare(data[FALSE, ], "y", character(), "f", integer(), logical(), integer())
  incomplete <- prepare(data, NULL, character(), "f", 6:7, c(TRUE, TRUE), 6:7)
  single <- prepare(data.frame(y = 4L), "y", character(), character(), 9L, TRUE, 9L)

  expect_identical(empty$status, "empty_sample")
  expect_identical(empty$analysis$original_id, integer())
  expect_identical(empty$candidates$original_id, 6:7)
  expect_identical(empty$factor_levels$f, list(declared = c("a", "b"), observed = character()))
  expect_identical(empty$diagnostic$runtime_positions, integer())
  expect_identical(omitted$status, "empty_sample")
  expect_identical(omitted$rows$primary, c("filtered", "filtered"))
  expect_identical(omitted$masks$analysis, logical())
  expect_identical(zero$status, "empty_sample")
  expect_identical(zero$counts$original, 0L)
  expect_identical(zero$rows$original_id, integer())
  expect_identical(incomplete, list(status = "incomplete_selection", code = "missing_response",
                                    field = "response"))
  expect_identical(single$status, "ok")
  expect_identical(single$analysis$original_id, 9L)
  expect_identical(single$candidates$data, data.frame(row.names = 1L))
  expect_identical(saRa:::.saraRegressionExpandRows(integer(), integer(), 6:7)$values,
                   c(NA_integer_, NA_integer_))
})

test_that("invalid inputs return a contract status", {
  prepare <- saRa:::.saraRegressionPrepare
  data <- data.frame(y = 1:2, x = c(2, 3), f = factor(c("a", "b")),
                     text = c("a", "b"), mat = I(matrix(1:4, nrow = 2)),
                     aux = I(list(1, 2)))
  args <- list(data = data, response = "y", covariates = "x", factors = "f",
               original_id = 1:2, active = c(TRUE, TRUE), original_ids = 1:2)
  cases <- list(
    list("data", as.matrix(data[1:2]), "invalid_data"),
    list("data", structure(data, names = rep("x", length(data))), "invalid_columns"),
    list("data", structure(list(y = 1L, x = 1:2), class = "data.frame",
                           row.names = 1:2), "invalid_columns"),
    list("original_id", NULL, "invalid_ids"),
    list("original_id", 1L, "invalid_ids"),
    list("original_id", c(1L, 1L), "invalid_ids"),
    list("original_id", c(1L, NA), "invalid_ids"),
    list("original_id", c(1, Inf), "invalid_ids"),
    list("original_id", matrix(1:2), "invalid_ids"),
    list("original_ids", c(1L, 1L, 2L), "invalid_universe"),
    list("original_ids", 2:3, "invalid_universe"),
    list("original_ids", c("1", "2"), "invalid_universe"),
    list("active", TRUE, "invalid_activity"),
    list("active", c(TRUE, NA), "invalid_activity"),
    list("active", c(1, 0), "invalid_activity"),
    list("response", c("y", "x"), "invalid_role"),
    list("covariates", NULL, "invalid_role"),
    list("covariates", "absent", "unknown_column"),
    list("covariates", "y", "conflicting_roles"),
    list("covariates", "f", "conflicting_roles"),
    list("covariates", "mat", "invalid_quantitative"),
    list("response", "text", "invalid_quantitative"),
    list("factors", "text", "invalid_factor"),
    list("order_by", "aux", "invalid_auxiliary"),
    list("case_label", "absent", "unknown_column")
  )
  for (case in cases) {
    malformed <- args
    malformed[case[[1L]]] <- list(case[[2L]])
    result <- do.call(prepare, malformed)
    expect_identical(result$status, "invalid_input")
    expect_identical(result$code, case[[3L]])
  }
  args$covariates <- NULL
  expect_identical(do.call(prepare, args)$code, "missing_role")
  expand <- saRa:::.saraRegressionExpandRows
  expect_identical(expand(c(10, 20), c(1L, 1L), 1:2)$code, "invalid_ids")
  expect_identical(expand(c(10, 20), 1:2, c(1L, 2L, 2L))$code, "invalid_target")
  expect_identical(expand(c(10, 20), 1:2, 2:3)$code, "invalid_target")
  expect_identical(expand(c(10, 20), 1:2, NULL)$code, "invalid_target")
  expect_identical(expand(10, 1:2, 1:3)$code, "invalid_values")
})

test_that("ID maps reject bytes before matching and preserve text equivalence", {
  prepare <- saRa:::.saraRegressionPrepare
  expand <- saRa:::.saraRegressionExpandRows
  utf8 <- "\u00e9"
  latin1 <- rawToChar(as.raw(0xe9))
  Encoding(latin1) <- "latin1"
  bytes <- latin1
  Encoding(bytes) <- "bytes"
  data <- data.frame(y = 7)

  expect_identical(prepare(data, "y", character(), character(), bytes, TRUE),
                   list(status = "invalid_input", code = "invalid_ids",
                        field = "original_id", column = NULL))
  expect_identical(prepare(data, "y", character(), character(), utf8, TRUE, c(utf8, bytes)),
                   list(status = "invalid_input", code = "invalid_universe",
                        field = "original_ids", column = NULL))
  expect_identical(expand(10L, bytes, utf8),
                   list(status = "invalid_input", code = "invalid_ids",
                        field = "original_id", column = NULL))
  expect_identical(expand(10L, utf8, c(utf8, bytes)),
                   list(status = "invalid_input", code = "invalid_target",
                        field = "target_ids", column = NULL))

  result <- prepare(data, "y", character(), character(), utf8, TRUE, latin1)
  expect_identical(result$rows$runtime_position, 1L)
  expect_identical(Encoding(result$rows$original_id), "latin1")
  expect_identical(Encoding(result$analysis$original_id), "UTF-8")
  expect_identical(expand(10L, latin1, c("z", utf8))$values, c(NA_integer_, 10L))
  expect_identical(prepare(data.frame(y = 1:2), "y", character(), character(),
                           c(latin1, utf8), c(TRUE, TRUE))$code, "invalid_ids")
  expect_identical(expand(10L, latin1, c(latin1, utf8))$code, "invalid_target")
})

test_that("factor subtypes are rejected in preparation and expansion", {
  prepare <- saRa:::.saraRegressionPrepare
  expand <- saRa:::.saraRegressionExpandRows
  ordered_base <- ordered(c("b", "a"), levels = c("b", "a", "c"))
  for (value in list(factor(c("b", "a")), ordered_base)) {
    class(value) <- c("regression_test_factor", class(value))
    data <- data.frame(y = 1:2, f = value)
    expect_identical(prepare(data, "y", character(), "f", 1:2, c(TRUE, TRUE)),
                     list(status = "invalid_input", code = "invalid_factor",
                          field = "data", column = "f"))
    expect_identical(prepare(data, "y", character(), character(), 1:2,
                             c(TRUE, TRUE), order_by = "f")$code, "invalid_auxiliary")
    expect_identical(prepare(data, "y", character(), character(), 1:2,
                             c(TRUE, TRUE), case_label = "f")$code, "invalid_auxiliary")
    expect_identical(expand(value, 1:2, 1:3),
                     list(status = "invalid_input", code = "invalid_values",
                          field = "values", column = NULL))
  }
  expect_identical(expand(ordered_base, c(2L, 1L), 1:3)$values,
                   ordered(c("a", "b", NA), levels = c("b", "a", "c")))
})
