comparison_fit <- function(X, y, ids = seq_along(y)) {
  saRa:::.saraRegressionFit(X, y, ids)
}

comparison_run <- function(A, C, y) {
  saRa:::.saraRegressionCompare(comparison_fit(A, y), comparison_fit(C, y))
}

comparison_part <- function(x) {
  x$mantissa * 2^x$exponent
}

comparison_expect_interval <- function(bounds, reference) {
  lower <- comparison_part(bounds$lower)
  upper <- comparison_part(bounds$upper)
  expect_lte(lower - reference, 4 * .Machine$double.eps * abs(lower))
  expect_lte(reference - upper, 4 * .Machine$double.eps * abs(upper))
}

test_that("both historical negative RSS sweeps retain the independently exact half", {
  A <- matrix(1, 4)
  C <- cbind(A, c(1, -1, 0, 0))
  settings <- expand.grid(scale = c(1e8, 1e9), a = c(0, 1, -1, 2),
                          b = c(-6, -2, 1, 7), c = c(-5, -1, 2, 8))
  responses <- lapply(seq_len(nrow(settings)), function(i) {
    p <- settings[i, ]
    c(p$a*p$scale, p$a*p$scale+1, p$b*p$scale+3, p$c*p$scale-7)
  })
  responses <- c(responses, lapply(0:10, function(i) c(1e8, 1e8+1, -2e8+i, -5e8-i)))
  raw_signs <- numeric(length(responses))
  for (i in seq_along(responses)) {
    out <- comparison_run(A, C, responses[[i]])
    raw_signs[i] <- sign(out$rss_difference_raw)
    expect_identical(out$delta_rss, 0.5)
    expect_identical(out$geometry_resolution, "resolved")
    expect_identical(out$nesting_status, "exact")
    expect_true(out$hierarchical_eligible)
    expect_identical(out$rss_negative_roundoff, out$rss_difference_scaled$mantissa < 0)
    expect_lte(out$rss_relative_discrepancy, out$relative_rss_budget)
    comparison_expect_interval(out$geometry_bounds, 0.5)
  }
  expect_true(any(raw_signs < 0))
  expect_true(any(raw_signs == 0))
  expect_true(any(raw_signs > 0))
})

test_that("positive and zero gains survive powers, permutations, aliases and proportional columns", {
  A <- matrix(1, 4)
  contrast <- c(1, -1, 0, 0)
  for (p in list(1:4, c(4, 2, 3, 1), 4:1)) {
    for (power in c(0, 12, 52, 200, 520)) {
      C <- cbind(-2^-20 * contrast, -3*A, 6*A)
      y <- 2^power * c(1, 1, 3, 3)
      out <- comparison_run(A[p, , drop = FALSE], C[p, ], y[p])
      expect_identical(out$rank_full, 2L)
      expect_identical(out$delta_rss, 0)
      expect_identical(out$geometry_resolution, "certified_zero")
      expect_identical(out$geometry_amplitude$error$mantissa, 0)
      comparison_expect_interval(out$geometry_bounds, 0)
    }
    for (contrast_value in c(2^-12, 1, -2, 7)) {
      y <- c(2^12 + contrast_value, 2^12, -3, 13)
      out <- comparison_run(A[p, , drop = FALSE], cbind(8*A, -16*contrast)[p, ], y[p])
      reference <- contrast_value^2 / 2
      expect_identical(out$delta_rss, reference)
      expect_identical(out$comparison_method, "orthogonal_expansion")
      expect_lt(comparison_part(out$geometry_amplitude$error),
                comparison_part(out$geometry_amplitude$value) / 32)
      comparison_expect_interval(out$geometry_bounds, reference)
    }
  }
  same <- comparison_run(A, -3*A, c(1, 1, 2, 3))
  expect_identical(same$delta_rss, 0)
  expect_identical(same$code, "zero_rank_increment")
  expect_false(same$hierarchical_numerator_eligible)
})

test_that("projected gain and signed effective difference are distinct for tilted models", {
  A <- matrix(c(1, 0, 9e-8, 0), 4)
  C <- diag(4)[, 1:2]
  d <- A[3, 1]
  responses <- list(c(1, 1, 0, 0), c(1, d/2, d, 1), c(1, 1, 1, 0))
  # Values from Fraction applied to the exact binary64 inputs.
  corrections <- c(8.0999999999999336e-15, -8.0999999999999999e-15, -1.7999999999999854e-7)
  differences <- c(1.000000000000008, -6.0749999999999995e-15, 0.99999981999999998)
  relevance <- c("within_gain_uncertainty", "sign_reversal", "nonzero")
  for (i in seq_along(responses)) {
    y <- responses[[i]]
    for (p in list(1:4, 4:1)) {
      out <- comparison_run(A[p, , drop = FALSE], C[p, ], y[p])
      expect_true(out$nested)
      expect_lte(abs(out$nesting_distance - d/sqrt(1+d*d)), 1e-20)
      expect_identical(out$nesting_status, "approximate")
      expect_identical(out$geometry_rss, y[2]^2)
      expect_lte(abs(out$rss_correction / corrections[i] - 1), 1e-12)
      expect_lte(abs(out$rss_difference_effective / differences[i] - 1), 1e-12)
      expect_identical(out$correction_relevance, relevance[i])
      expect_identical(out$rss_arithmetic_status, "compatible_with_budget")
      expect_false(out$rss_negative_roundoff)
      expect_identical(out$delta_rss, NA_real_)
      expect_false(out$hierarchical_eligible)
      comparison_expect_interval(out$geometry_bounds, y[2]^2)
      comparison_expect_interval(out$rss_correction_bounds, corrections[i])
      comparison_expect_interval(out$rss_difference_effective_bounds, differences[i])
    }
    A[3, 1] <- 1.1e-7
    outside <- comparison_run(A, C, y)
    expect_false(outside$nested)
    expect_identical(outside$code, "not_nested")
    expect_false(outside$hierarchical_eligible)
    A[3, 1] <- d
  }
  for (d in c(2^-50, 5e-8)) {
    out <- comparison_run(matrix(c(1, 0, 0), 3), matrix(c(1, d, 0), 3), c(1, -1, 0))
    reference <- -2*d / (1+d*d)
    expect_identical(out$geometry_resolution, "certified_zero")
    expect_identical(out$geometry_rss, 0)
    expect_identical(out$correction_relevance, "dominates_gain")
    expect_lte(abs(out$rss_difference_effective/reference - 1), 1e-12)
    comparison_expect_interval(out$rss_difference_effective_bounds, reference)
  }
})

test_that("verified QR bounds ordinary and approximate comparisons independently of raw RSS", {
  A <- matrix(1, 5)
  C <- cbind(A, 0:4, c(0, 1, 0, 2, 1))
  y <- c(5, -2, 4, 3, 9)
  out <- comparison_run(A, C, y)
  reference <- 3466/95
  expect_identical(out$comparison_method, "verified_qr")
  expect_lte(abs(out$delta_rss / reference - 1), 1e-10)
  expect_identical(out$rss_correction, 0)
  expect_true(out$hierarchical_eligible)
  comparison_expect_interval(out$geometry_bounds, reference)

  # The first three entries lie almost entirely in the reduced space.
  # The independent estimate of a zero is unsafe when the bound includes zero.
  unresolved <- comparison_run(A, C, rep(2^60, 5))
  expect_identical(unresolved$comparison_method, "verified_qr")
  expect_identical(unresolved$geometry_resolution, "precision_insufficient")
  expect_identical(unresolved$delta_rss, NA_real_)
  expect_identical(unresolved$geometry_bounds$lower$mantissa, 0)
  expect_gt(unresolved$geometry_bounds$upper$mantissa, 0)
  expect_false(unresolved$hierarchical_numerator_eligible)

  x <- c(1, 1, 0, 0, 0)
  u <- c(0, 0, 1, 1, 0)
  y <- c(3, 2, 1, -2, 4)
  out <- comparison_run(matrix(x + c(0, 0, 0, 0, 9e-8), 5), cbind(x, u), y)
  expect_true(out$nested)
  expect_identical(out$nesting_status, "unverified")
  expect_lte(abs(out$geometry_rss/0.5 - 1), 1e-10)
  expect_identical(out$rss_correction, NA_real_)
  comparison_expect_interval(out$rss_correction_bounds, -1.8000000141749927e-6)
  comparison_expect_interval(out$rss_difference_effective_bounds, 0.49999819999998585)
  expect_false(out$hierarchical_eligible)
})

test_that("binary gain distinguishes subnormals, midpoint rounding and range errors", {
  A <- matrix(numeric(), 5, 0)
  C <- diag(5)[, 1:3]
  smallest <- 2^-1074
  y <- c(2^-537, 0, 0, 1, 0)
  subnormal <- comparison_run(A, C, y)
  expect_identical(subnormal$delta_rss, smallest)
  expect_identical(subnormal$geometry_resolution, "resolved")
  expect_identical(subnormal$delta_status, "ok")
  expect_identical(subnormal$rss_difference_raw, 0)
  y[1:2] <- 2^-538
  midpoint <- comparison_run(A, C, y)
  expect_identical(midpoint$delta_reason, "underflow")
  expect_identical(midpoint$geometry_resolution, "resolved")
  expect_identical(midpoint$delta_rss, NA_real_)
  y[3] <- 2^-600
  expect_identical(comparison_run(A, C, y)$delta_rss, smallest)
  y[1] <- 2^512
  overflow <- comparison_run(A, C, y)
  expect_identical(overflow$delta_reason, "overflow")
  expect_identical(overflow$delta_status, "out_of_range")
  expect_false(overflow$hierarchical_numerator_eligible)
  expect_gt(overflow$rss_increment_geometry$mantissa, 0)

  at_limit <- comparison_run(A, matrix(c(1, 1, 1, 0, 0), 5),
                             c(sqrt(1.5)*2^-537, 0, 0, 1, 0))
  expect_identical(at_limit$geometry_resolution, "resolved")
  expect_identical(at_limit$delta_reason, "representation_uncertain")
  expect_false(at_limit$hierarchical_numerator_eligible)
})

test_that("losses stay attached to their source and recovered gains stand on their own", {
  A <- cbind(c(1, 1, 1, 0, 0), c(0, 1, -1, 0, 0))
  C <- cbind(A, c(0, 0, 0, 1, 0))
  y <- c(rep(2^60, 3), 1, 0)
  out <- comparison_run(A, C, y)
  expect_identical(out$delta_rss, 1)
  expect_identical(out$rss_arithmetic_status, "diagnostic_only")
  expect_identical(out$rss_resolution, c(reduced = "precision_insufficient",
                                        full = "precision_insufficient"))
  expect_true(out$hierarchical_numerator_eligible)
  expect_false(out$residual_denominator_available)
  expect_false(out$hierarchical_eligible)

  X <- matrix(c(2^600, 2^-600, 0), 3)
  blocked <- comparison_run(matrix(numeric(), 3, 0), X, c(0, 2^500, 0))
  expect_identical(blocked$delta_reason, "normalization_geometry_loss")
  expect_identical(blocked$fit_losses$full$normalization_loss, 1L)
  expect_identical(blocked$delta_rss, NA_real_)
  expect_false(blocked$hierarchical_eligible)

  largest <- .Machine$double.xmax
  X <- cbind(c(1, 0, 0, 0), c(1, 2e-7, 0, 0), c(0, 0, 1, 0))
  out <- comparison_run(X[, 1:2], X, c(0, 0.75 * largest, 1, 0))
  expect_identical(out$fit_losses$full$response_transform_loss, 3L)
  expect_identical(out$delta_rss, 1)
  expect_true(out$hierarchical_numerator_eligible)
  expect_false(out$residual_denominator_available)

  X <- cbind(c(1, 0, 0, 0), c(0, 1, 0, 0), c(1, 0, 2e-7, 0))
  out <- comparison_run(X[, c(1, 3)], X, c(0, 2^-1074, 0.75 * largest, 0))
  expect_identical(out$fit_losses$full$solve_scaling_loss, 2L)
  expect_identical(out$delta_reason, "underflow")
  expect_identical(out$geometry_resolution, "resolved")

  A <- matrix(numeric(), 4, 0)
  C <- diag(4)[, 1L, drop = FALSE]
  over <- comparison_run(A, C, c(1, 1e154, -1e154, 1e154))
  expect_identical(over$rss_availability$reduced$reason, "overflow")
  expect_identical(over$rss_availability$full$reason, "overflow")
  expect_identical(over$delta_rss, 1)
  expect_true(over$residual_denominator_available)
  over <- comparison_run(A, C, c(1, 1.5e154, -1.5e154, 1.5e154))
  expect_identical(over$delta_rss, 1)
  expect_false(over$residual_denominator_available)
  expect_false(over$hierarchical_eligible)
})

test_that("sample, response, rank and structural certificates are validated", {
  X <- diag(3)
  r <- comparison_fit(X[, 1L, drop = FALSE], c(1, 2, 3), letters[1:3])
  f <- comparison_fit(X[, 1:2], c(1, 2, 3), letters[1:3])
  compare <- saRa:::.saraRegressionCompare
  expect_identical(compare(f, r)$code, "negative_rank_increment")
  expect_identical(compare(r, comparison_fit(X, 1:3, 1:3))$code, "sample_mismatch")
  expect_identical(compare(r, comparison_fit(X, 3:1, letters[1:3]))$code, "response_mismatch")
  expect_false(compare(r, comparison_fit(X, 3:1, letters[1:3]))$hierarchical_eligible)
  expect_false(compare(r, comparison_fit(X[, 2:3], 1:3, letters[1:3]))$nested)
  f$comparison_basis$projector_bound <- NA_real_
  expect_identical(compare(r, f)$code, "invalid_fit")
})
