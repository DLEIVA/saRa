zero_fit <- function(X, y, ids = seq_along(y)) {
  saRa:::.saraRegressionFit(X, y, ids)
}

zero_point <- function(fit, L) {
  saRa:::.saraRegressionEvaluate(fit, L)$rows[[1L]]
}

zero_compare <- function(reduced, full) {
  saRa:::.saraRegressionCompare(reduced, full)
}

zero_design <- cbind(1, -3:4, c(2, 0, 1, 3, -1, 2, 4, 0))

test_that("exact projections recover constant and perfect responses on overlapping supports", {
  for (beta in list(c(5, 0, 0), c(2, 3, 0), c(3, -2, 4))) {
    y <- drop(zero_design %*% beta)
    for (columns in list(1:3, c(2, 3, 1), 3:1)) {
      rows <- c(7, 2, 5, 1, 8, 3, 6, 4)
      units <- c(-2^6, 2^-5, -2^12)
      X <- sweep(zero_design[rows, columns], 2, units, "*")
      fit <- zero_fit(X, y[rows], rows)
      expect_identical(fit$original_id, rows)
      expect_identical(fit$rank, 3L)
      expect_identical(fit$resolution$method, "exact_projection")
      expect_identical(fit$beta_reference, beta[columns] / units)
      expect_identical(fit$fitted, y[rows])
      expect_identical(fit$residuals, rep(0, 8))
      expect_identical(fit$rss, 0)
      expect_identical(fit$sigma2, 0)
      expect_identical(fit$resolution$rss, "certified_zero")
      expect_identical(fit$resolution$sigma2, "certified_zero")
      expect_identical(fit$resolution$residuals, rep("certified_zero", 8))
      expect_identical(fit$inference_basis$status, "zero_residual_variance")
      expect_true(fit$inference_basis$practically_perfect)
      expect_identical(fit$inference_basis$response_constant, all(beta[-1] == 0))
    }
  }
})

test_that("an exact zero incremental projection can coexist with positive residual variance", {
  X <- zero_design
  e <- c(-1, 5, -7, 3, 0, 0, 0, 0)
  expect_identical(drop(crossprod(X, e)), rep(0, 3))
  for (scale in c(0, 1, -2^-46, 2^5)) {
    y <- 2 + 3*X[, 2] + scale*e
    for (perm in list(seq_len(8), c(8, 2, 7, 3, 6, 4, 5, 1))) {
      f <- zero_fit(X[perm, ], y[perm])
      r <- zero_fit(X[perm, 1:2], y[perm])
      out <- zero_compare(r, f)
      expect_identical(f$beta_reference, c(2, 3, 0))
      expect_identical(f$residuals, scale*e[perm])
      expect_identical(f$resolution$residuals[f$residuals == 0],
                       rep("certified_zero", sum(f$residuals == 0)))
      expect_identical(f$rss, 84*scale^2)
      if (scale == 0) {
        expect_identical(f$sigma2, 0)
      } else {
        expect_lte(abs(f$sigma2/(84*scale^2/5) - 1), 1e-12)
      }
      expect_identical(f$inference_basis$residual_zero, scale == 0)
      expect_identical(f$inference_basis$practically_perfect, abs(scale) < 1e-10)
      expect_identical(out$comparison_method, "exact_projection")
      expect_identical(out$geometry_resolution, "certified_zero")
      expect_identical(out$geometry_rss, 0)
      expect_identical(out$rss_correction, 0)
      expect_identical(out$rss_difference_effective, 0)
      expect_identical(out$delta_rss, 0)
      expect_true(out$hierarchical_numerator_eligible)
      expect_identical(out$residual_denominator_available, scale != 0)
    }
  }
})

test_that("exact functional cancellation preserves nearby nonzero queries", {
  X <- zero_design[, 1:2]
  f <- zero_fit(X, drop(X %*% c(2, 3)))
  q <- zero_point(f, c(3, -2))
  expect_true(q$estimable)
  expect_identical(q$value_status, "ok")
  expect_identical(q$value_resolution, "certified_zero")
  expect_identical(q$value, 0)
  q <- zero_point(f, c(3 + 2^-40, -2))
  expect_identical(q$value_status, "ok")
  expect_identical(q$value, 2^-39)
  expect_identical(q$value_resolution, "resolved")
  q <- zero_point(f, c(3 - 2^-40, -2))
  expect_identical(q$value, -2^-39)

  mutated <- f
  mutated$scaled$beta_certificate$mantissa[1] <- 0
  expect_identical(saRa:::.saraRegressionEvaluate(mutated, c(3,-2))$code, "invalid_fit")
  expect_identical(zero_compare(f, mutated)$code, "invalid_fit")
})

test_that("rank deficient fits certify projection zeros without changing row estimability", {
  X <- cbind(zero_design, -2*zero_design[, 2])
  f <- zero_fit(X, rep(5, 8))
  expect_identical(f$rank, 3L)
  expect_identical(f$row_space, "basis")
  expect_identical(f$rss, 0)
  expect_identical(f$residuals, rep(0, 8))
  expect_identical(f$reference_alias, seq_len(4L) %in% f$discarded)
  expect_identical(f$beta_reference, c(5, 0, 0, 0))
  expect_lte(abs(zero_point(f, c(1, 0, 0, 0))$value/5 - 1), 1e-12)
  expect_false(zero_point(f, c(0, 1, 0, 0))$estimable)

  # An exact zero particular solution also gives zero on projected,
  # estimable rows of the deficient design.
  X <- rbind(X, rep(0, 4))
  f <- zero_fit(X, c(rep(0, 8), 1))
  q <- zero_point(f, X[8, ])
  expect_true(q$estimable)
  expect_identical(q$value, 0)
  expect_identical(q$value_resolution, "certified_zero")
  expect_identical(f$rss, 1)
  expect_identical(f$residuals, c(rep(0, 8), 1))
})

test_that("D71 retains both rank policies and provides all six estimable zero points", {
  for (d in c(9e-8, 1.1e-7, 1.9e-7, 3e-7)) {
    X <- cbind(c(1, 0, 0), c(1, d, 0))
    for (columns in list(1:2, 2:1)) {
      A <- X[, columns]
      f <- zero_fit(A, c(0, 0, 1))
      singular <- svd(sweep(A, 2, sqrt(colSums(A^2)), "/"), nu = 0, nv = 0)$d
      expect_identical(f$rank, if (d < 1e-7) 1L else 2L)
      expect_equal(sum(singular / singular[1] > 1e-7), if (d > 2e-7) 2L else 1L)
      q <- zero_point(f, c(0, d)[columns])
      expect_identical(q$estimable, d > 1e-7)
      if (q$estimable) {
        expect_identical(f$rss, 1)
        expect_identical(f$sigma2, 1)
        expect_identical(q$value, 0)
        expect_identical(q$value_status, "ok")
        expect_identical(q$value_resolution, "certified_zero")
      } else {
        expect_identical(q$status, "not_estimable")
      }
    }
  }
})

test_that("rounding a candidate cannot certify a small nonzero coefficient or gain as zero", {
  x <- -2:2
  X <- cbind(1, x)
  tiny <- 2^-46
  y <- 5 + tiny*x
  full <- zero_fit(X, y)
  reduced <- zero_fit(X[, 1, drop = FALSE], y)
  expect_identical(full$availability$beta_reference$status[2], "precision_insufficient")
  expect_identical(full$beta_reference[2], NA_real_)
  expect_identical(full$scaled$beta_certificate, NULL)
  out <- zero_compare(reduced, full)
  expect_identical(out$delta_rss, sum(x^2)*tiny^2)
  expect_identical(out$geometry_resolution, "resolved")
})
