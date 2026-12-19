.m4Axes <- function(n = 16L) {
  x <- rep(c(-1, -1, 1, 1), n / 4L)
  z <- rep(c(-1, 1, -1, 1), n / 4L)
  cbind(one = 1, x = x, z = z, noise = x * z)
}

.m4ExpectEnclosed <- function(result, reference, relative = 1e-6) {
  expect_true(result$available)
  expect_lte(abs(result$value / reference - 1), relative)
  restore <- function(p) p$mantissa * 2^p$exponent
  expect_lte(restore(result$bounds$lower), reference)
  expect_gte(restore(result$bounds$upper), reference)
}

test_that("M4 certifies perfect and positive residual energies on the frozen fit", {
  axes <- .m4Axes(8L)
  X <- axes[, 1:2]
  for (noise in c(0, 2^-45)) {
    y <- (2 + axes[, "x"] + noise * axes[, "z"]) * 2^450
    fit <- .saraRegressionFit(X, y, seq_along(y))
    frozen <- serialize(fit, NULL)
    measures <- .saraRegressionFitMeasures(fit, TRUE)
    contrast <- .saraRegressionContrast(fit, c(0, 1))
    robust <- .saraRegressionRobustContrast(fit, c(0, 1), method = "HC0")
    if (noise == 0) {
      expect_true(measures$diagnostics$residual_zero)
      expect_false(measures$diagnostics$saturated)
      expect_identical(measures$measures$rmse$resolution, "certified_zero")
      expect_identical(contrast$standard_error$resolution, "certified_zero")
      expect_identical(robust$standard_error$resolution, "certified_zero")
      expect_identical(measures$measures$f$reason, "zero_rss")
    } else {
      expect_false(measures$diagnostics$residual_zero)
      .m4ExpectEnclosed(measures$measures$rmse, noise * 2^450 * sqrt(8 / 6))
      .m4ExpectEnclosed(contrast$standard_error, noise * 2^450 / sqrt(6))
      .m4ExpectEnclosed(robust$standard_error, noise * 2^450 / sqrt(8))
    }
    expect_identical(serialize(fit, NULL), frozen)
  }
})

test_that("M4 subtracts the null inside the exact admitted functional", {
  axes <- .m4Axes(32L)
  X <- axes[, 1:3]
  gap <- 2^-48
  y <- 2 + axes[, "x"] + (.5 - gap) * axes[, "z"] + .25 * axes[, "noise"]
  fit <- .saraRegressionFit(X, y, seq_along(y))
  before <- serialize(fit, NULL)
  for (power in c(-600, 0, 600)) {
    query <- c(0, 1, -1) * 2^power
    null <- .5 * 2^power
    classical <- .saraRegressionContrast(fit, query, null)
    robust <- .saraRegressionRobustContrast(fit, query, null, method = "HC0")
    .m4ExpectEnclosed(classical$difference, gap * 2^power)
    .m4ExpectEnclosed(robust$difference, gap * 2^power)
    .m4ExpectEnclosed(classical$t, gap * sqrt(29 / 2) / .25)
    .m4ExpectEnclosed(robust$t, gap * sqrt(32 / 2) / .25)
  }
  alias <- .saraRegressionFit(cbind(X, X[, 3]), y, seq_along(y))
  expect_false(.saraRegressionContrast(alias, c(0, 0, 1, -1))$estimable)
  expect_identical(serialize(fit, NULL), before)
})

test_that("M4 handles variance underflow independently of SE and t", {
  axes <- .m4Axes(32L)
  y <- (2 + axes[, "x"] + .75 * axes[, "z"] + .25 * axes[, "noise"]) * 2^-550
  fit <- .saraRegressionFit(axes[, 1:3], y, seq_along(y))
  ans <- .saraRegressionContrast(fit, c(0, 1, -1))
  expect_identical(ans$variance$reason, "underflow")
  .m4ExpectEnclosed(ans$standard_error, .25 * 2^-550 * sqrt(2 / 29))
  .m4ExpectEnclosed(ans$t, sqrt(29 / 2))
})

test_that("M4 certifies tails independently of an unrepresentable global F", {
  X <- matrix(c(1, 1, 0, 0), 4, 1)
  y <- c(2^-600, 2^-600, 1, -1)
  fit <- .saraRegressionFit(X, y, seq_along(y))
  result <- .saraRegressionFitMeasures(fit, FALSE)
  expect_identical(result$comparison$f3_inference_authorization, "N11_scaled_ratio")
  expect_identical(result$measures$f$reason, "underflow")
  expect_identical(result$measures$p$value, 1)
  expect_lt(result$measures$p$bounds$lower$mantissa * 2^result$measures$p$bounds$lower$exponent, 1)
  # For t_3 and t = sqrt(3) 2^-600, log-p = -4 2^-600 / pi
  # up to a relative correction of order 2^-600.
  .m4ExpectEnclosed(result$measures$log_p, -4 * 2^-600 / pi, 1e-5)

  y <- c(2^500, 2^500, 2^-55, -2^-55)
  result <- .saraRegressionFitMeasures(.saraRegressionFit(X, y, seq_along(y)), FALSE)
  expect_identical(result$comparison$f3_inference_authorization, "D65_original")
  expect_identical(result$measures$f$reason, "overflow")
  expect_identical(result$measures$p$reason, "underflow")
  expect_true(is.na(result$measures$p$value))
  # Here x = df/(df+F) is 2^-1110 to working precision. The beta tail
  # is x^(3/2) 4/(3*pi) with a relative remainder of order x.
  .m4ExpectEnclosed(result$measures$log_p, -1665 * log(2) + log(4 / (3 * pi)), 1e-5)
})

test_that("M4 encloses near-unit Walsh tails and preserves exact unit tails", {
  axes <- .m4Axes()
  X <- axes[, 1:3]
  for (exponent in c(-20, -100)) {
    y <- 2^exponent * (axes[, "x"] + axes[, "z"]) + axes[, "noise"]
    result <- .saraRegressionFitMeasures(.saraRegressionFit(X, y, seq_along(y)), TRUE)$measures
    if (exponent == -20) {
      # For q = 2 the upper tail is (1 + 2 F / df)^(-df / 2).
      log_p <- -(13 / 2) * log1p(2 * 2^-40)
      .m4ExpectEnclosed(result$p, exp(log_p), 1e-5)
      .m4ExpectEnclosed(result$log_p, log_p, 1e-5)
      expect_false(identical(result$p$bounds$lower, result$p$bounds$upper))
    } else {
      expect_identical(result$f$resolution, "certified_zero")
      expect_identical(result$p$value, 1)
      expect_identical(result$p$bounds$lower, result$p$bounds$upper)
      expect_identical(result$log_p$resolution, "certified_zero")
    }
  }
})

test_that("M4 refines near-perfect global tails before reporting them", {
  axes <- .m4Axes()
  for (power in c(-200, 0, 200)) {
    y <- (2 + axes[, "x"] + 2^-30 * axes[, "z"]) * 2^power
    fit <- .saraRegressionFit(axes[, 1:2], y, seq_along(y))
    result <- .saraRegressionFitMeasures(fit, TRUE)$measures
    f <- 14 * 2^60
    log_p <- pbeta(1 / (1 + 2^60), 7, .5, log.p = TRUE)
    .m4ExpectEnclosed(result$f, f, 1e-5)
    .m4ExpectEnclosed(result$p, exp(log_p), 1e-5)
    .m4ExpectEnclosed(result$log_p, log_p, 1e-5)
  }
})

test_that("M4 normalization reuses D65 and rejects incompatible fits", {
  axes <- .m4Axes()
  id <- seq_len(nrow(axes))
  y <- (2 + axes[, "x"] + 2^-45 * axes[, "z"]) * 2^-900
  reduced <- .saraRegressionFit(axes[, 1, drop = FALSE], y, id)
  full <- .saraRegressionFit(axes[, 1:2], y, id)
  original <- serialize(list(reduced, full), NULL)
  result <- .saraRegressionHierarchical(reduced, full, TRUE)
  expect_identical(result$inference_source, "D65")
  expect_false(result$comparison$hierarchical_eligible)
  expect_identical(result$inference_normalization$response_power, -899)
  .m4ExpectEnclosed(result$measures$f, 14 * 2^90, 1e-5)
  expect_true(result$measures$p$available)
  expect_true(result$measures$log_p$available)
  expect_true(result$decision$reject)
  expect_identical(serialize(list(reduced, full), NULL), original)

  different <- y
  different[1] <- different[1] + 2^-905
  controls <- list(
    .saraRegressionHierarchical(reduced, .saraRegressionFit(axes[, 1:2], different, id), TRUE),
    .saraRegressionHierarchical(reduced, .saraRegressionFit(axes[, 1:2], y, rev(id)), TRUE),
    .saraRegressionHierarchical(.saraRegressionFit(axes[, c(1, 3)], y, id), full, TRUE))
  for (control in controls) {
    expect_identical(control$inference_source, "none")
    expect_false(any(vapply(control$measures[c("f", "p", "log_p")], function(x)
      isTRUE(x$available), FALSE)))
  }
})
