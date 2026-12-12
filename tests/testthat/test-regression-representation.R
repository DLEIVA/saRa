boundary_fit <- function(X, y) saRa:::.saraRegressionFit(X, y, seq_along(y))

test_that("residual amplitude includes formation of a rounded norm", {
  for (e in list(c(9e-8, 1), c(2^-537, 2^-600), c(2^-538, 2^-538, 2^-600))) {
    for (r in 0:1) {
      y <- c(0, e)
      f <- boundary_fit(diag(length(y))[, seq_len(r), drop = FALSE], y)
      # The least bit of the exact energy is below the centre's lattice.
      expect_gt(f$resolution$relative_residual_bound, 0)
      expect_lt(f$resolution$relative_residual_bound, 1/32)
      expect_false(f$inference_basis$residual_zero)
    }
  }
})

test_that("residual squares retain tails through separate RSS and variance ties", {
  m <- 2^-1074
  a <- 2^-537
  for (sign in c(1, -1)) for (i in -1:1) {
    # (a - ulp/2)^2 < m, a^2 = m, a^2 + 2^-1200 > m.
    b <- a * (1 - (i < 0) * 2^-53)
    tail <- (i > 0) * 2^-600
    for (reverse in c(FALSE, TRUE)) {
      run <- function(e) {
        y <- c(0, sign * e)
        p <- seq_along(y)
        if (reverse) p <- rev(p)
        boundary_fit(matrix(as.double(p == 1)), y[p])
      }
      ms <- run(c(b, tail))
      mr <- run(c(b/2, a/2, tail))
      expect_identical(ms$rss, m)
      expect_identical(ms$sigma2, if (i > 0) m else NA_real_)
      expect_identical(mr$rss, if (i > 0) m else NA_real_)
      expect_identical(mr$availability$sigma2$reason, "underflow")
      for (f in list(ms, mr)) {
        expect_identical(f$resolution$rss, "resolved")
        expect_identical(f$resolution$sigma2, "resolved")
        expect_false(f$inference_basis$residual_zero)
      }
      if (i <= 0) {
        expect_identical(ms$availability$sigma2$reason, "underflow")
        expect_identical(mr$availability$rss$reason, "underflow")
      }
      # df = 3 and E = 1.5m at the tie. RSS rounds up, E/3 down.
      third <- run(c(b + (i > 0) * a * 2^-52, a/2, a/2))
      expect_identical(third$rss, if (i < 0) m else 2*m)
      expect_identical(third$sigma2, if (i > 0) m else NA_real_)
    }
  }
  for (k in 1:4) {
    e <- c(rep(a, k), a/2, a/2, 0)
    for (tail in c(0, 2^-600)) {
      e[length(e)] <- tail
      f <- boundary_fit(matrix(0, length(e), 0), e)
      expect_identical(f$rss, (k + (k %% 2 == 1 || tail > 0)) * m)
    }
  }
  # The first two observations are fitted exactly on a separate support.
  f <- boundary_fit(matrix(c(1, 1, 0, 0, 0)), c(2^930, 2^930, a/2, a/2, 2^-600))
  expect_identical(f$rss, m)
  expect_identical(f$availability$sigma2$reason, "underflow")
  big <- boundary_fit(matrix(c(1, 0, 0)), c(0, 2^512, 0))
  expect_identical(big$availability$rss$reason, "overflow")
  expect_identical(big$sigma2, 2^1023)
})

test_that("subnormal responses separate exact zero, underflow and uncertainty", {
  for (power in c(-1074, -1073, -1072, -1024)) for (sign in c(-1, 1)) {
    h <- sign * 2^power
    for (p in list(1:3, 3:1, c(2, 1, 3))) for (positive in c(FALSE, TRUE)) {
      y <- h * c(0, 1, 2 * positive)[p]
      z <- saRa:::.saraRegressionCompare(boundary_fit(matrix(1, 3), y),
                                         boundary_fit(cbind(1, p), y))
      expect_false(z$hierarchical_eligible)
      expect_false(z$residual_denominator_available)
      expect_true(all(is.finite(unlist(z$geometry_amplitude))))
      if (positive) {
        expect_identical(z$geometry_resolution, "resolved")
        expect_identical(z$delta_reason, "underflow")
        expect_gt(z$rss_increment_geometry$mantissa, 0)
        expect_false(z$hierarchical_numerator_eligible)
      } else {
        expect_identical(z$geometry_resolution, "certified_zero")
        expect_identical(z$delta_rss, 0)
      }
    }
    # Two non-orthogonal extra columns, both centred directions odd.
    x <- -2:2
    y <- h * c(0, 0, 1, 0, 0)
    z <- saRa:::.saraRegressionCompare(boundary_fit(matrix(1, 5), y),
                                       boundary_fit(cbind(1, x+3, x^3+9), y))
    expect_identical(z$geometry_resolution, "precision_insufficient")
    expect_false(z$hierarchical_eligible)
    expect_false(z$hierarchical_numerator_eligible)
    expect_true(is.na(z$delta_rss))
  }
})

test_that("D75 distinguishes LAPACK dimensions from the D62 prefix", {
  y <- 5 + (-2:2)
  for (X in list(matrix(0, 5, 0), matrix(0, 5, 2), cbind(1, y, y),
                 cbind(1, y, y + 1e-10 * y^2), cbind(diag(5), y), cbind(1, y))) {
    f <- boundary_fit(X, y)
    if (f$rank > 0L)
      expect_identical(f$qr$rank, min(dim(X)))
    expect_identical(saRa:::.saraRegressionCompare(f, f)$code, "zero_rank_increment")
    expect_identical(saRa:::.saraRegressionEvaluate(f, numeric(ncol(X)))$status, "ok")
  }
  f <- boundary_fit(cbind(1, -2:2), y)
  bad <- function(q) {
    z <- f
    z$qr <- q
    expect_identical(saRa:::.saraRegressionCompare(z, f)$code, "invalid_fit")
    expect_identical(saRa:::.saraRegressionCompare(f, z)$code, "invalid_fit")
    expect_identical(saRa:::.saraRegressionEvaluate(z, c(1, 0))$code, "invalid_fit")
  }
  bad(NULL)
  bad(unclass(f$qr))
  for (key in names(f$qr)) {
    q <- f$qr
    q[[key]] <- NULL
    bad(q)
  }
  for (rank in list(NA_integer_, 0L, 1L, 3L, 2, 1.5, Inf, c(2L, 2L))) {
    q <- f$qr
    q$rank <- rank
    bad(q)
  }
  for (flag in list(NULL, FALSE, NA, 1)) {
    q <- f$qr
    attr(q, "useLAPACK") <- flag
    bad(q)
  }
  for (aux in list(1, c(1, Inf), c(NA_real_, 1), 1:2, c(1, -1), c(3, 1))) {
    q <- f$qr
    q$qraux <- aux
    bad(q)
  }
  for (pivot in list(2L, c(1L, 1L), rev(f$pivot), as.double(f$pivot))) {
    q <- f$qr
    q$pivot <- pivot
    bad(q)
  }
  for (matrix in list(t(f$qr$qr), matrix(1L, 5, 2), matrix(0, 5, 2))) {
    q <- f$qr
    q$qr <- matrix
    bad(q)
  }
  for (value in c(NaN, NA_real_, Inf, -Inf)) {
    q <- f$qr
    q$qr[2, 1] <- value
    bad(q)
  }
})
