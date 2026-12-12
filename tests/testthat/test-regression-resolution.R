resolution_fit <- function(X, y, permutation = seq_along(y)) {
  saRa:::.saraRegressionFit(X[permutation, , drop = FALSE], y[permutation], permutation)
}

resolution_expect_value <- function(actual, expected) {
  expect_true(all(is.finite(actual)))
  expect_identical(actual[expected == 0], numeric(sum(expected == 0)))
  if (any(expected != 0))
    expect_lte(max(abs(actual[expected != 0] / expected[expected != 0] - 1)), 1e-12)
}

test_that("orthogonal residuals survive Householder roundoff (F1C4-02 A1)", {
  x <- c(1, 1, 0, 0)
  for (power in c(20, 52, 60, 300, 900)) {
    for (sgn in c(-1, 1)) {
      for (perm in list(1:4, c(4, 2, 1, 3), c(3, 1, 4, 2))) {
        y <- sgn * c(2^power, 2^power, 0, 1)
        fit <- resolution_fit(matrix(x, 4), y, perm)
        expect_identical(fit$rank, 1L)
        expect_identical(fit$df_residual, 3L)
        expect_identical(fit$original_id, perm)
        resolution_expect_value(fit$beta_reference, sgn * 2^power)
        resolution_expect_value(fit$fitted, (y * x)[perm])
        resolution_expect_value(fit$residuals, (y * (1 - x))[perm])
        resolution_expect_value(fit$rss, 1)
        resolution_expect_value(fit$sigma2, 1/3)
        expect_identical(fit$resolution$residuals[perm != 4L], rep("certified_zero", 3))
        expect_false(fit$inference_basis$residual_zero)
      }
    }
  }
})

test_that("small effects survive response cancellation (F1C4-02 A2)", {
  for (power in c(20, 52, 60, 300, 900)) {
    for (units in c(-2^20, 1, 2^-12)) {
      for (perm in list(1:3, c(3, 1, 2), 3:1)) {
        y <- c(2^power, -2^power, 1)
        fit <- resolution_fit(matrix(units, 3), y, perm)
        resolution_expect_value(fit$beta_reference, 1/(3*units))
        resolution_expect_value(fit$fitted, rep(1/3, 3))
        resolution_expect_value(fit$residuals[perm == 3L], 2/3)
        expect_identical(fit$availability$beta_reference$status, "ok")
        point <- saRa:::.saraRegressionEvaluate(fit, units)$rows[[1L]]
        resolution_expect_value(point$value, 1/3)
      }
    }
  }
})

test_that("the same selected span works beyond constant and full-rank designs", {
  x <- c(1, 2, -1, 0, 0)
  X <- cbind(x, -2*x, c(0, 0, 0, 1, 1))
  for (power in c(58, 240, 680)) {
    for (sgn in c(-1, 1)) {
      for (perm in list(1:5, c(5, 2, 4, 1, 3))) {
        a <- 2^power
        y <- sgn * c(2*a, -a, 1, a, a)
        f <- resolution_fit(X, y, perm)
        expect_identical(f$rank, 2L)
        expect_true(f$reference_alias[1L] != f$reference_alias[2L])
        expected <- sgn * c(-x[1:3]/6, a, a)
        resolution_expect_value(f$fitted, expected[perm])
        resolution_expect_value(f$residuals[perm == 3L], sgn * 5/6)
        expect_identical(f$resolution$residuals[perm %in% c(4L, 5L)], rep("certified_zero", 2))
        # The small functional relies on a numerically projected row. With
        # the large second group, leakage from this projection is unresolved.
        points <- saRa:::.saraRegressionEvaluate(f, rbind(c(1, -2, 0), c(0, 0, 1)))$rows
        expect_true(points[[1L]]$estimable)
        expect_identical(points[[1L]]$value_status, "precision_insufficient")
        expect_true(is.na(points[[1L]]$value))
        resolution_expect_value(points[[2L]]$value, sgn * a)
      }
    }
  }
})

test_that("nonzero numerator beyond double intermediates retains product residue", {
  a <- 2^525
  d <- 2^-27
  X <- matrix(a*c(1+d, 1, 0), 3)
  y <- a*c(1-d, -1, 0)
  # Exact numerator divided by a^2 is (1+d)(1-d)-1 = -d^2.
  beta <- -d^2 / (2 + 2*d + d^2)
  f <- resolution_fit(X, y)
  resolution_expect_value(f$beta_reference, beta)
  resolution_expect_value(f$fitted, drop(X*beta))
  expect_identical(f$availability$beta_reference$status, "ok")
  expect_identical(f$resolution$fitted[3], "certified_zero")
})

test_that("local residuals preserve differences below a fitted value's ULP", {
  for (power in c(-200, 0, 40, 350)) {
    a <- 2^power
    d <- a * 2^-52
    X <- matrix(c(1, 1, 1, 0), 4)
    for (perm in list(1:4, c(4, 2, 3, 1))) {
      f <- resolution_fit(X, c(a+d, a, a, 0), perm)
      resolution_expect_value(f$residuals, c(2*d/3, -d/3, -d/3, 0)[perm])
      resolution_expect_value(f$rss, 2*d*d/3)
      resolution_expect_value(f$sigma2, 2*d*d/9)
      expect_true(f$inference_basis$practically_perfect)
      expect_false(f$inference_basis$residual_zero)
      exact <- resolution_fit(X, c(a, a, a, 0), perm)
      expect_identical(exact$residuals, rep(0, 4))
      expect_identical(exact$rss, 0)
      expect_identical(exact$resolution$rss, "certified_zero")
    }
  }
})

test_that("residual energy and variance restore separately across double limits", {
  X <- matrix(c(1, 1, 0, 0), 4)
  a <- 2^930
  for (power in c(-550, -537, 510, 512)) {
    f <- resolution_fit(X, c(a, a, 0, 2^power))
    expect_identical(f$residuals, c(0, 0, 0, 2^power))
    expect_identical(f$resolution$rss, "resolved")
    expect_identical(f$resolution$sigma2, "resolved")
    if (power == -550) {
      expect_identical(f$availability$rss$reason, "underflow")
      expect_identical(f$availability$sigma2$reason, "underflow")
    } else if (power == -537) {
      expect_identical(f$rss, 2^-1074)
      expect_identical(f$availability$sigma2$reason, "underflow")
    } else if (power == 510) {
      resolution_expect_value(f$rss, 2^1020)
      resolution_expect_value(f$sigma2, 2^1020/3)
    } else {
      expect_identical(f$availability$rss$reason, "overflow")
      resolution_expect_value(f$sigma2, (2^1023/3)*2)
    }
  }
})

test_that("overlapping supports block unresolved quantities selectively", {
  X <- cbind(c(1, 1, 1, 0, 0), c(0, 1, -1, 0, 0))
  for (a in c(2^60, 2^400)) {
    y <- c(a, a, a, 1, 0)
    f <- resolution_fit(X, y)
    expect_identical(f$resolution$method, "qr")
    expect_identical(f$rank, 2L)
    resolution_expect_value(f$beta_reference[1L], a)
    expect_identical(f$availability$beta_reference$status[2L], "precision_insufficient")
    expect_true(is.na(f$beta_reference[2L]))
    resolution_expect_value(f$fitted, c(a, a, a, 0, 0))
    expect_true(all(is.na(f$residuals[1:3])))
    expect_identical(f$residuals[4:5], c(1, 0))
    expect_identical(f$resolution$residuals[4:5], c("resolved", "certified_zero"))
    expect_identical(f$availability$rss$status, "precision_insufficient")
    expect_identical(f$availability$sigma2$status, "precision_insufficient")
    expect_true(is.na(f$rss) && is.na(f$sigma2))
    expect_identical(f$inference_basis$status, "precision_loss")
    expect_false(f$inference_basis$residual_zero)
    points <- saRa:::.saraRegressionEvaluate(f, rbind(c(1, 0), c(0, 1), c(0, 0)))$rows
    resolution_expect_value(points[[1L]]$value, a)
    expect_true(points[[2L]]$estimable)
    expect_identical(points[[2L]]$value_status, "precision_insufficient")
    expect_true(is.na(points[[2L]]$value))
    expect_identical(points[[3L]]$value, 0)
    reduced <- resolution_fit(X[, 1, drop = FALSE], y)
    comparison <- saRa:::.saraRegressionCompare(reduced, f)
    expect_identical(comparison$geometry_resolution, "certified_zero")
    expect_identical(comparison$delta_rss, 0)
  }
})

test_that("routine fits remain on QR with resolved magnitudes", {
  x <- -2:2
  X <- cbind(1, x)
  errors <- c(1, -2, 2, -2, 1)
  y <- 5 + 2*x + errors
  for (perm in list(1:5, c(4, 1, 5, 2, 3))) {
    f <- resolution_fit(X, y, perm)
    expect_identical(f$resolution$method, "qr")
    resolution_expect_value(f$beta_reference, c(5, 2))
    resolution_expect_value(f$fitted, (5+2*x)[perm])
    resolution_expect_value(f$residuals, errors[perm])
    resolution_expect_value(f$rss, 14)
    resolution_expect_value(f$sigma2, 14/3)
    expect_identical(f$inference_basis$status, "available")
  }
})

test_that("a resolved aggregate does not certify unresolved residual rows", {
  a <- 2^60
  X <- cbind(c(1, 1, 1, 0, 0), c(0, 0, 1, 1, 0))
  f <- resolution_fit(X, c(a, -a, 1, 0, 0))
  # Analytically beta=(1/5,2/5), and RSS=2*a^2+2/5 rounds to 2*a^2.
  expect_identical(f$resolution$method, "qr")
  expect_identical(f$resolution$residuals[3:4], rep("precision_insufficient", 2))
  expect_true(all(is.na(f$residuals[3:4])))
  expect_identical(f$resolution$residuals[5], "certified_zero")
  resolution_expect_value(f$rss, 2*a^2)
  resolution_expect_value(f$sigma2, 2*a^2/3)
  expect_identical(f$resolution$rss, "resolved")

  zero <- resolution_fit(matrix(1, 2), c(a, -a))
  expect_identical(zero$beta_reference, 0)
  expect_identical(zero$resolution$beta_reference, "certified_zero")
  expect_false(zero$inference_basis$residual_zero)
})
