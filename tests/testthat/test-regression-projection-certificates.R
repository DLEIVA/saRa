projection_fit <- function(X, y) saRa:::.saraRegressionFit(X, y, seq_along(y))
projection_points <- function(f, L) saRa:::.saraRegressionEvaluate(f, L)$rows

test_that("a rounded row projection cannot certify the particular solution's zero", {
  u <- c(1, -1, 0)
  v <- c(1, 1, 0)
  t <- 2^-51
  # The normalized null direction is (-t,-1,sqrt(1+t^2)).
  # For L = s e1 the point is -s t/(2+2t^2), even with residual e3.
  for (noise in 0:1) for (a in c(1, 2^-52, -8, 3)) {
    for (p in list(1:3, c(2, 1, 3), 3:1)) {
      X <- cbind(a*v, u, u+t*v)[, p]
      f <- projection_fit(X, u + c(0, 0, noise))
      expect_identical(f$rank, 2L)
      expect_true(f$identifiable[which(p == 1)])
      expect_identical(f$reference_alias, seq_len(3) %in% f$discarded)
      expect_identical(f$rss, as.double(noise))
      L <- rbind(c(1, 0, 0), c(2^52*a, 0, 0), c(3*a, 0, 0),
                 c(0, 1, 0), c(0, 0, 0), c(2*a, 3, 3+2*t))
      q <- projection_points(f, L[, p])
      for (j in 1:3) {
        expect_true(q[[j]]$estimable)
        ref <- -(L[j, 1]/a)*t/(2+2*t^2)
        if (q[[j]]$value_status == "ok" || (a == 1 && identical(p, 1:3))) {
          expect_identical(q[[j]]$value_resolution, "resolved")
          expect_lt(abs(q[[j]]$value/ref - 1), 1/16)
        } else {
          expect_identical(q[[j]]$value_status, "precision_insufficient")
          expect_true(is.na(q[[j]]$value))
        }
      }
      expect_false(q[[4]]$estimable)
      expect_identical(q[[5]]$value_resolution, "certified_zero")
      expect_lt(abs(q[[6]]$value - 3), 1e-12)
    }
  }
})

test_that("lost projection information blocks points without changing estimability", {
  u <- c(0, 1, 0)
  v <- c(-1, 0, 0)
  for (k in c(60, 500, 1074)) {
    f <- projection_fit(cbind(u, v, u+2^-k*v), u)
    q <- projection_points(f, c(0, 1, 0))[[1]]
    expect_true(q$estimable)
    expect_identical(q$value_status, "precision_insufficient")
    expect_true(is.na(q$value))
  }
  u <- c(3, 4, 0)
  f <- projection_fit(cbind(u, c(-4, 3, 0), u), u)
  q <- projection_points(f, c(0, 1, 0))[[1]]
  expect_identical(q$value_resolution, "certified_zero")
  expect_identical(q$value, 0)
})

test_that("changes of units preserve ordinary zeros and nearby nonzero contrasts", {
  x <- -2:2
  for (a in c(3, -3, 10, -10, 12, -12, -8, 2^-12)) for (noise in 0:1) {
    for (p in list(1:2, 2:1)) {
      rows <- c(4, 3, 5, 1, 2)
      e <- noise*c(1, -1, 0, -1, 1)
      # sum(e) = sum(x*e) = 0, sum(x^2) = 10
      y <- (5+x+e)[rows]
      f <- projection_fit(cbind(1, a*x)[rows, p], y)
      expect_identical(f$rank, 2L)
      expect_identical(f$residuals, e[rows])
      expect_identical(f$fitted, (5+x)[rows])
      expect_identical(f$rss, 4*noise)
      expect_identical(f$sigma2, 4*noise/3)
      expect_identical(f$resolution$residuals[2], "certified_zero")
      expect_identical(f$beta_reference, c(5, 1/a)[p])
      q <- projection_points(f, rbind(c(1,-5*a), c(1+2^-40,-5*a), c(0,a))[,p])
      expect_identical(q[[1]]$value_resolution, "certified_zero")
      expect_identical(q[[1]]$value, 0)
      expect_identical(q[[2]]$value, 5*2^-40)
      expect_identical(q[[3]]$value, 1)
      out <- saRa:::.saraRegressionCompare(projection_fit(matrix(1,5), y), f)
      expect_identical(out$delta_rss, 10)
    }
  }
})

test_that("equal rational means certify the shared fit, unequal means retain gain", {
  h <- rep(0:1, each = 3)
  for (offset in 0:1) for (a in c(1, -3, 10, -12)) for (p in list(1:2, 2:1)) {
    for (delta in c(0, 2^-10, -2^-10)) {
      y <- offset + c(0,0,1,0,1,0) + delta*h
      f <- projection_fit(cbind(1, a*h)[,p], y)
      q <- projection_points(f, c(0,a)[p])[[1]]
      out <- saRa:::.saraRegressionCompare(projection_fit(matrix(1,6), y), f)
      # Within-group RSS = 2*(1+1+4)/9, between-group SS = 6*(delta/2)^2.
      expect_true(q$estimable)
      expect_lt(abs(f$rss - 4/3), 1e-12)
      expect_lt(abs(f$sigma2 - 1/3), 1e-12)
      expect_true(out$residual_denominator_available)
      if (delta == 0) {
        expect_identical(f$beta_reference, c((3*offset+1)/3, 0)[p])
        expect_identical(f$resolution$beta_reference[which(p == 2)], "certified_zero")
        expect_identical(q$value, 0)
        expect_identical(q$value_resolution, "certified_zero")
        expect_identical(out$geometry_resolution, "certified_zero")
        expect_identical(out$delta_rss, 0)
      } else {
        expect_lt(abs(q$value/delta - 1), 1e-10)
        expect_lt(abs(out$delta_rss/(1.5*delta^2) - 1), 1e-10)
      }
    }
  }
})

test_that("a rational certificate requires a valid denominator and numerator", {
  f <- projection_fit(cbind(1, 3*(-2:2)), 5+(-2:2))
  for (d in list(NULL, 0, -1, Inf, 1.5, 7)) {
    z <- f
    z$scaled$beta_certificate$denominator <- d
    expect_identical(saRa:::.saraRegressionEvaluate(z, c(1,0))$code, "invalid_fit")
    expect_identical(saRa:::.saraRegressionCompare(f, z)$code, "invalid_fit")
  }
})
