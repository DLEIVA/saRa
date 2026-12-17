.saraC3Design <- function() {
  x <- rep(c(-1, -0.5, 0.25, 1, 1.5, 2), each = 2L)
  offset <- rep(c(0.75, -0.25, 1, -1, 0.5, -0.5), each = 2L)
  cbind(intercept = 1, x = x, almost_x = x + offset * 2^-19)
}

.saraC3ContextFit <- function(X, y, ids = seq_along(y)) {
  columns <- colnames(X)
  model <- list(X = X, y = y, original_id = ids, block = "M1",
                column_ids = columns, column_map = setNames(as.list(columns), columns),
                fit_authorized = FALSE,
                fit_arguments = list(X = X, y = y, original_id = ids))
  context <- .saraRegressionBuilderFitContext(model, 1e8)
  unserialize(context$snapshot)$fit
}

test_that("the builder recovers independent energy and only certified residual rows", {
  X <- .saraC3Design()
  # Each pair has identical design rows and opposite noise, so X' r = 0
  # exactly. The zero first pair is an accidental zero in the projection.
  reference <- rep(c(1, -1), 6L) * rep(c(0, 2:6), each = 2L) * 2^-19
  y <- 1 + X[, "x"] / 2 + reference
  ids <- paste0("row-", seq_along(y))
  ordinary <- .saraRegressionFit(X, y, ids)
  fit <- .saraC3ContextFit(X, y, ids)
  rss <- sum(reference^2)

  expect_identical(fit$original_id, ids)
  expect_identical(fit$rank, 3L)
  expect_identical(fit$df_residual, 9L)
  expect_identical(which(is.na(ordinary$residuals)), 1:4)
  expect_identical(which(is.na(fit$residuals)), 1:2)
  expect_identical(fit$availability$residuals$status, c(rep("precision_insufficient", 2L),
                                                       rep("ok", 10L)))
  expect_identical(fit$availability$residuals$reason,
                   c(rep("precision_insufficient", 2L), rep(NA_character_, 10L)))
  expect_identical(fit$resolution$residuals,
                   c(rep("precision_insufficient", 2L), rep("resolved", 10L)))
  expect_identical(fit$residual_certificate$residuals$original_id, ids[3:4])
  expect_identical(fit$residuals[5:12], ordinary$residuals[5:12])
  expect_identical(sign(fit$residuals[3:12]), sign(reference[3:12]))
  expect_lt(max(abs(fit$residuals[3:12] / reference[3:12] - 1)), 1e-7)
  expect_lte(max(abs(fit$residuals[3:4] - reference[3:4])),
             fit$residual_certificate$residuals$error_bound)
  for (field in c("rss", "sigma2")) {
    target <- if (field == "rss") rss else rss / 9
    expect_identical(ordinary$availability[[field]]$status, "precision_insufficient")
    expect_identical(fit$availability[[field]], list(status = "ok", reason = NA_character_))
    expect_identical(fit$resolution[[field]], "resolved")
    expect_true(is.finite(fit[[field]]) && fit[[field]] > 0)
    expect_lt(abs(fit[[field]] / target - 1), 1e-7)
    expect_lte(abs(fit[[field]] - target), fit$residual_certificate[[field]]$error_bound)
  }
  expect_identical(fit$scaled, ordinary$scaled)
  expect_identical(fit$inference_basis, ordinary$inference_basis)
  reduced <- .saraRegressionFit(X[, 1:2], y, ids)
  expect_true(identical(.saraRegressionCompare(reduced, fit),
                        .saraRegressionCompare(reduced, ordinary), num.eq = FALSE))

  # Fit again with the pairs reordered, one pair removed, and reversed sign.
  keep <- c(11:12, 3:10)
  for (power in c(-40, 40)) {
    scale <- -2^power
    next_fit <- .saraC3ContextFit(X[keep, ], y[keep] * scale, ids[keep])
    target <- reference[keep]
    expect_identical(next_fit$original_id, ids[keep])
    expect_identical(next_fit$df_residual, 7L)
    expect_true(all(is.finite(next_fit$residuals)))
    expect_identical(sign(next_fit$residuals), -sign(target))
    expect_lt(max(abs((next_fit$residuals / scale) / target - 1)), 1e-7)
    expect_lt(abs(next_fit$rss / scale^2 / sum(target^2) - 1), 1e-7)
    expect_lt(abs(next_fit$sigma2 / scale^2 / (sum(target^2) / 7) - 1), 1e-7)
  }
})

test_that("ordinary energy wins even when C.1 recovers rows", {
  X <- .saraC3Design()
  reference <- rep(c(1, -1), 6L) * rep(1:6, each = 2L) * 2^-18
  y <- 1 + X[, "x"] / 2 + reference
  calls <- 0L
  certify <- .saraOlsResidualCertificate
  testthat::local_mocked_bindings(
    .saraOlsResidualCertificate = function(...) {
      calls <<- calls + 1L
      certify(...)
    },
    .saraOlsResidualEnergyCertificate = function(...) stop("ordinary energy is resolved")
  )
  ordinary <- .saraRegressionFit(X, y, seq_along(y))
  fit <- .saraC3ContextFit(X, y)
  expect_identical(calls, 1L)
  expect_identical(names(fit$residual_certificate), "residuals")
  expect_identical(fit$residual_certificate$residuals$original_id, 1:2)
  expect_lt(max(abs(fit$residuals / reference - 1)), 1e-7)
  for (field in c("rss", "sigma2")) {
    expect_true(identical(fit[[field]], ordinary[[field]], num.eq = FALSE))
    expect_identical(fit$availability[[field]], ordinary$availability[[field]])
    expect_identical(fit$resolution[[field]], ordinary$resolution[[field]])
  }
})

test_that("unresolved states survive a missing or incompatible certificate", {
  X <- .saraC3Design()
  y <- 1 + X[, "x"] / 2 + rep(c(1, -1), 6L) * rep(1:6, each = 2L) * 2^-19
  ordinary <- .saraRegressionFit(X, y, seq_along(y))
  certify <- .saraOlsResidualEnergyCertificate
  calls <- 0L
  testthat::local_mocked_bindings(
    .saraOlsResidualEnergyCertificate = function(...) {
      calls <<- calls + 1L
      if (calls == 1L)
        return(list(status = "unavailable", reason = "resource_limit"))
      result <- certify(...)
      result$residual$original_id <- rev(result$residual$original_id)
      result
    }
  )
  for (attempt in 1:2) {
    fit <- .saraC3ContextFit(X, y)
    expect_true(identical(fit, ordinary, num.eq = FALSE))
    expect_identical(calls, attempt)
  }
})

test_that("ordinary exact, noisy and boundary solutions bypass C.3", {
  testthat::local_mocked_bindings(
    .saraOlsResidualCertificate = function(...) stop("ordinary result"),
    .saraOlsResidualEnergyCertificate = function(...) stop("ordinary result")
  )
  X <- cbind(one = 1, x = c(-1, -1, 1, 1))
  compare <- function(X, y) {
    ordinary <- .saraRegressionFit(X, y, seq_along(y))
    fit <- .saraC3ContextFit(X, y)
    expect_true(identical(fit, ordinary, num.eq = FALSE))
    fit
  }
  noise <- c(1, -1, 1, -1)
  ordinary <- compare(X, X[, "x"] + noise)
  expect_identical(ordinary$residuals, noise)
  expect_identical(ordinary$rss, 4)
  expect_identical(ordinary$sigma2, 2)
  deficient <- compare(cbind(X, alias = X[, "x"]), X[, "x"] + noise)
  expect_identical(deficient$rank, 2L)
  expect_identical(deficient$df_residual, 2L)
  expect_identical(deficient$residuals, noise)
  expect_identical(deficient$rss, ordinary$rss)
  expect_identical(deficient$sigma2, ordinary$sigma2)
  exact <- compare(X, X[, "x"])
  expect_identical(exact$residuals, rep(0, 4L))
  expect_identical(exact$resolution$residuals, rep("certified_zero", 4L))
  expect_identical(exact$resolution$rss, "certified_zero")
  expect_identical(exact$resolution$sigma2, "certified_zero")
  saturated <- compare(X[c(1L, 3L), ], c(2, 4))
  expect_identical(saturated$residuals, c(0, 0))
  expect_identical(saturated$rss, 0)
  expect_identical(saturated$df_residual, 0L)
  expect_identical(saturated$sigma2, NA_real_)
  expect_identical(saturated$availability$sigma2,
                   list(status = "not_available", reason = "no_residual_df"))
  expect_identical(saturated$resolution$sigma2, "not_applicable")

  small <- compare(X, noise * 2^-600)
  expect_identical(small$residuals / 2^-600, noise)
  expect_identical(small$availability$rss, list(status = "out_of_range", reason = "underflow"))
  expect_identical(small$availability$sigma2, small$availability$rss)
  isolated <- cbind(one = c(1, 0, 0, 0))
  large <- compare(isolated, c(0, 2^512, 0, 0))
  expect_identical(large$residuals / 2^512, c(0, 1, 0, 0))
  expect_identical(large$availability$rss, list(status = "out_of_range", reason = "overflow"))
  expect_identical(large$availability$sigma2, list(status = "ok", reason = NA_character_))
  expect_identical(large$sigma2 / 2^1023, 2 / 3)
  half <- compare(isolated[1:3, , drop = FALSE], c(0, 2^-537, 0))
  expect_identical(half$rss, 2^-1074)
  expect_identical(half$sigma2, NA_real_)
  expect_identical(half$availability$sigma2, list(status = "out_of_range", reason = "underflow"))
})

test_that("the T50 pipeline publishes certified residuals only for analysis rows", {
  fixture <- readRDS(testthat::test_path("fixtures", "regression-spec", "R03-T50.rds"))$A0
  data <- rbind(fixture$data, fixture$data[1L, ], fixture$data[2L, ])
  extra <- seq.int(nrow(fixture$data) + 1L, nrow(data))
  data$id[extra] <- max(fixture$data$id) + seq_along(extra)
  data$y[extra[2L]] <- NA_real_
  active <- rep(TRUE, nrow(data))
  active[extra[1L]] <- FALSE
  pipeline <- .saraRegressionBuilderPredictionPipeline(
    model = fixture$model, bindings = fixture$bindings, data = data,
    original_id = data$id, original_ids = data$id, active = active, byte_budget = 1e8
  )
  expect_identical(pipeline$status, "prediction_pipeline_prepared")
  rows <- pipeline$blocks[[fixture$block]]$rows
  expect_identical(rows$original_id, data$id)
  expect_identical(rows$analysis, seq_len(nrow(data)) %in% seq_len(nrow(fixture$data)))
  expect_identical(rows$residual_available, rows$analysis)
  expect_identical(rows$residual[extra], rep(NA_real_, 2L))
  expect_true(all(rows$residual_status[rows$analysis] == "ok"))
  expect_identical(rows$residual_reason[rows$analysis], rep(NA_character_, nrow(fixture$data)))
  expected <- lm.fit(fixture$X, fixture$data$y)$residuals
  expect_identical(sign(rows$residual[rows$analysis]), sign(expected))
  expect_lt(max(abs(rows$residual[rows$analysis] / expected - 1)), 1e-6)
  expect_true(all(rows$prediction_available[rows$analysis]))
  i <- seq_len(nrow(fixture$data))
  expect_true(all(abs(rows$prediction[rows$analysis] - fixture$target[i]) <= fixture$radius[i]))
})

test_that("D65 validates the provenance of recovered T50-A0 energy", {
  f <- readRDS(testthat::test_path("fixtures", "regression-spec", "R03-T50.rds"))$A0
  captured <- .saraRegressionBuilderPredictionCapture(
    f$model, f$bindings, f$data, f$data$id, f$data$id,
    active = rep(TRUE, nrow(f$data)), byte_budget = 1e8
  )
  prepared <- .saraRegressionBuilderOriginalProfiles(captured, 1e8, include_transfer = TRUE)
  model <- prepared$transfer$models[[f$block]]
  context <- .saraRegressionBuilderFitContext(model, 1e8)
  fit <- unserialize(context$snapshot)$fit

  ordinary <- do.call(.saraRegressionFit, model$fit_arguments)
  reduced <- .saraRegressionFit(model$X[, fit$retained[1L], drop = FALSE], fit$y, fit$original_id)
  expect_identical(fit$availability$rss$status, "ok")
  expect_identical(fit$availability$sigma2$status, "ok")
  expect_identical(ordinary$availability$rss$status, "precision_insufficient")
  expect_identical(ordinary$availability$sigma2$status, "precision_insufficient")
  out <- .saraRegressionCompare(reduced, fit)
  expect_true(identical(out, .saraRegressionCompare(reduced, ordinary), num.eq = FALSE))
  expect_identical(out$status, "ok")
  expect_identical(out$hierarchical_numerator_eligible, TRUE)
  expect_identical(out$residual_denominator_available, FALSE)
  expect_identical(out$hierarchical_eligible, FALSE)

  invalid <- .saraRegressionInvalid("invalid_fit", "full")
  for (field in c("rss", "sigma2")) {
    malformed <- fit
    malformed$residual_certificate[[field]] <- 1
    expect_identical(.saraRegressionCompare(reduced, malformed), invalid, info = field)

    malformed <- fit
    malformed$residual_certificate[[field]]$status <- "ok"
    malformed$residual_certificate[[field]]$reason <- NA_character_
    expect_identical(.saraRegressionCompare(reduced, malformed), invalid, info = field)
  }
})
