cell_compare <- function(A, C, y) {
  fit <- function(X) saRa:::.saraRegressionFit(X, y, seq_along(y))
  saRa:::.saraRegressionCompare(fit(A), fit(C))
}

cell_expect <- function(out, field, value, status = "ok", reason = NA_character_) {
  prefix <- switch(field, geometry_rss = "geometry", delta_rss = "delta", field)
  expect_identical(out[[field]], value)
  expect_identical(out[[paste0(prefix, "_status")]], status)
  expect_identical(out[[paste0(prefix, "_reason")]], reason)
}

test_that("orthogonal gains round the exact quotient once, including multiple axes", {
  h <- 2^-537
  for (i in -1:1) for (multiple in c(FALSE, TRUE)) {
    x <- c(1, 1, -2, 0)
    y <- c(3*h, i*2^-620, 0, 8*h)
    C <- cbind(1, x)
    if (multiple) {
      y <- c(y, 8*h)
      C <- cbind(1, c(x, 0), c(0, 0, 0, 1, -1))
    }
    out <- cell_compare(matrix(1, length(y)), C, y)
    expect_identical(out$comparison_method, "orthogonal_expansion")
    expect_identical(out$geometry_resolution, "resolved")
    expect_identical(out$status, "ok")
    # (3 + i * 2^-83)^2 / 6 in units of minsub.
    for (field in c("geometry_rss", "delta_rss", "rss_difference_effective"))
      cell_expect(out, field, if (i < 0) 2^-1074 else 2^-1073)
    cell_expect(out, "rss_correction", 0)
    expect_identical(out$hierarchical_numerator_eligible, TRUE)
    expect_identical(out$hierarchical_eligible, out$residual_denominator_available)
  }
})

test_that("verified QR keeps resolved geometry but requires a unique subnormal cell", {
  h <- 2^-537
  run <- function(a, i) cell_compare(matrix(1, 4), cbind(1, c(2, 2, -1, 1)),
                                     c(a*h, i*2^-620, 0, 8*h))
  for (i in -1:1) {
    out <- run(3, i)
    expect_identical(out$comparison_method, "verified_qr")
    expect_identical(out$geometry_resolution, "resolved")
    expect_gt(out$rss_increment_geometry$mantissa, 0)
    ends <- vapply(out$geometry_bounds, function(z) z$mantissa * 2^(z$exponent + 1074), 0)
    expect_lt(ends[["lower"]], 1.5)
    expect_gt(ends[["upper"]], 1.5)
    expect_identical(out$status, "not_available")
    expect_identical(out$code, "representation_uncertain")
    for (field in c("geometry_rss", "delta_rss", "rss_difference_effective"))
      cell_expect(out, field, NA_real_, "not_available", "representation_uncertain")
    cell_expect(out, "rss_correction", 0)
    expect_identical(out$hierarchical_numerator_eligible, FALSE)
    expect_identical(out$hierarchical_eligible, FALSE)
  }
  one <- run(2, 0)
  expect_identical(one$comparison_method, "verified_qr")
  cell_expect(one, "delta_rss", 2^-1074)
  expect_identical(one$hierarchical_numerator_eligible, TRUE)
})

test_that("signed corrections and effective differences use their own rounding cells", {
  d <- 2^-40
  h <- 2^-537
  m <- 2^-1074
  for (i in 1:3) {
    k <- c(1 - 2^-53, 1, 1 + 2^-52)[i] / 4
    y <- h * c(1/d, -k, 1, 1)
    tilted <- matrix(c(1, d, 0, 0))
    axis <- matrix(c(1, 0, 0, 0))
    # |b| / m = (1 + 2k - d^2 k^2) / (1 + d^2).
    for (s in c(-1, 1)) {
      out <- if (s > 0) cell_compare(tilted, axis, y) else cell_compare(axis, tilted, y)
      expect_identical(out$code, "approximate_nesting")
      expect_identical(out$geometry_resolution, "certified_zero")
      cell_expect(out, "geometry_rss", 0)
      for (field in c("rss_correction", "rss_difference_effective"))
        cell_expect(out, field, s * c(m, m, 2*m)[i])
      cell_expect(out, "delta_rss", NA_real_, "not_available", "dominates_gain")
      expect_identical(out$hierarchical_numerator_eligible, FALSE)
      expect_identical(out$hierarchical_eligible, FALSE)
    }
    out <- cell_compare(tilted, cbind(axis, c(0, 0, 1, 0)), y)
    cell_expect(out, "geometry_rss", m)
    cell_expect(out, "rss_correction", c(m, m, 2*m)[i])
    cell_expect(out, "rss_difference_effective", c(2*m, 2*m, 3*m)[i])
    expect_identical(out$code, "approximate_nesting")
    expect_identical(out$hierarchical_numerator_eligible, FALSE)
    expect_identical(out$hierarchical_eligible, FALSE)
  }
})

test_that("uncertified signed intervals distinguish cells, range and ordinary values", {
  represent <- saRa:::.saraOlsRepresentInterval
  part <- saRa:::.saraOlsParts
  for (s in c(-1, 1)) {
    interval <- function(a, b) {
      ends <- sort(s * c(a, b))
      represent(part(s * ((a + b)/2), -1074),
                list(lower = part(ends[1], -1074), upper = part(ends[2], -1074)))
    }
    for (edge in c(0.5, 1.5, 2.5, 2^52 - 0.5)) {
      step <- if (edge > 3) 0.5 else 2^-50
      expect_identical(interval(edge - step, edge + step),
                       list(value = NA_real_, status = "not_available",
                            reason = "representation_uncertain"))
    }
    expect_identical(interval(1.75, 2.25),
                     list(value = s * 2^-1073, status = "ok", reason = NA_character_))
    expect_identical(interval(2^53, 2^53 + 4),
                     list(value = s * (2^53 + 2) * 2^-1074, status = "ok", reason = NA_character_))
  }
})

test_that("exact expansions decide both sides of ties from underflow to minimum normal", {
  for (s in c(-1, 1)) for (k in c(0, 1, 2, 2^52 - 1)) for (i in -1:1) {
    center <- saRa:::.saraOlsParts(s * (k + 0.5), -1074)
    terms <- saRa:::.saraOlsParts(s * c(k + 0.5, i), c(-1074, -1157))
    out <- saRa:::.saraOlsRepresentInterval(center, list(lower = center, upper = center), terms)
    rounded <- k + as.numeric(i > 0 || (i == 0 && k %% 2 == 1))
    expected <- if (rounded == 0)
      list(value = NA_real_, status = "out_of_range", reason = "underflow") else
        list(value = s * rounded * 2^-1074, status = "ok", reason = NA_character_)
    expect_identical(out, expected)
  }
})
