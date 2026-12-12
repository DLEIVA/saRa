ols_fit <- function(X, y, ids = seq_along(y)) {
  saRa:::.saraRegressionFit(X, y, ids)
}

ols_expect_scaled <- function(actual, expected, scale = max(abs(expected)),
                              tolerance = 1e-10) {
  expect_true(all(is.finite(actual)))
  expect_lte(max(abs(actual / scale - expected / scale)), tolerance)
}

test_that("OLS agrees with analytic estimates and lm.fit on regular designs", {
  x <- -3:4
  z <- c(2, 0, 1, 3, -1, 2, 4, 0)
  y <- 2 + 3*x + z + c(1, -1, 2, -2, 1, -1, 2, -2)
  designs <- list(cbind(1, x), cbind(1, x, z), cbind(x, z), matrix(1, 8, 1))
  for (X in designs) {
    fit <- ols_fit(X, y)
    ref <- lm.fit(X, y)
    expect_identical(fit$status, "ok")
    expect_identical(fit$rank, ncol(X))
    expect_identical(fit$df_residual, ref$df.residual)
    expect_identical(fit$row_space, "full")
    expect_null(fit$row_basis)
    expect_false(any(fit$reference_alias))
    expect_identical(fit$identifiable, rep(TRUE, ncol(X)))
    expect_identical(fit$identification_status, "evaluated")
    ols_expect_scaled(fit$beta_reference, ref$coefficients)
    ols_expect_scaled(fit$fitted, ref$fitted.values, max(abs(y)))
    ols_expect_scaled(fit$residuals, ref$residuals, max(abs(y)))
    ols_expect_scaled(fit$rss, sum(ref$residuals^2))
    ols_expect_scaled(fit$sigma2, sum(ref$residuals^2) / ref$df.residual)
  }
  ols_expect_scaled(ols_fit(matrix(1, 8, 1), y)$fitted, rep(mean(y), 8))
  ols_expect_scaled(ols_fit(cbind(1, x), 2 + 3*x)$beta_reference, c(2, 3))
})

test_that("exact dependencies share one effective QR and row basis after permutation", {
  x <- -3:4
  z <- c(2, 0, 1, 3, -1, 2, 4, 0)
  y <- c(3, 5, 4, 9, 8, 11, 10, 15)
  X <- cbind(I = 1, x = x, z = z, duplicate = x, extra = x + 2*z, zero = 0)
  ref <- lm.fit(X[, 1:3], y)
  for (perm in list(seq_len(6), c(5, 6, 3, 4, 1, 2))) {
    design <- X[, perm]
    fit <- ols_fit(design, y)
    expect_identical(fit$status, "ok")
    expect_identical(fit$rank, 3L)
    expect_identical(fit$df_residual, 5L)
    expect_identical(sort(fit$pivot), seq_len(6))
    expect_identical(c(fit$retained, fit$discarded), fit$pivot)
    expect_identical(fit$null_columns, perm == 6L)
    expect_identical(sum(fit$reference_alias), 3L)
    expect_true(fit$reference_alias[perm == 6L])
    expect_true(all(fit$gamma[fit$discarded] == 0))
    expect_identical(fit$identifiable, perm == 1L)
    expect_gt(fit$diagnostics$reciprocal_condition, 0)
    expect_lte(fit$diagnostics$discarded_r_norm, 1e-12)

    Q <- qr.Q(fit$qr)[, seq_len(fit$rank), drop = FALSE]
    V <- fit$row_basis
    expect_identical(dim(V), c(6L, 3L))
    expect_lte(max(abs(crossprod(V) - diag(3))), 1e-12)
    B <- fit$retained_rows[, order(fit$pivot)]
    expect_lte(max(abs(B - tcrossprod(B %*% V, V))), 1e-12)
    expect_lte(max(abs(crossprod(Q, fit$residuals))), 1e-10)
    Z <- sweep(sweep(design, 2, fit$scales$max_abs, "/"), 2, fit$scales$l2, "/")
    expect_lte(max(abs(Q %*% B - Z)), 1e-12)
    ols_expect_scaled(Q %*% B %*% fit$gamma, ref$fitted.values)
    ols_expect_scaled(design %*% fit$beta_reference, ref$fitted.values)
    ols_expect_scaled(fit$fitted, ref$fitted.values)
    ols_expect_scaled(fit$residuals + fit$fitted, y)
  }
})

test_that("the pivot prefix is strict and can disagree with normalized SVD", {
  # These bounds are fixed before executing the test. The singular ratio on
  # this fixture is approximately half of the relative second QR pivot.
  for (delta in c(0.9e-7, 1e-7, 1.1e-7, 3e-7)) {
    X <- cbind(c(1, 0, 0), c(1, delta, 0))
    fit <- ols_fit(X, c(0, 1, 0))
    expect_identical(fit$status, "ok")
    expected_qr <- if (delta <= 1e-7) 1L else 2L
    expect_identical(fit$rank, expected_qr)
    expect_identical(fit$df_residual, 3L - expected_qr)
    expect_equal(fit$diagnostics$rank_margin, fit$diagnostics$relative_diagonal - 1e-7)
    if (delta == 1e-7) {
      # Check exact equality independently of the normalization rounding.
      at_cut <- saRa:::.saraOlsGeometry(
        list(Z = diag(c(1, delta)), null = c(FALSE, FALSE)), delta
      )
      expect_identical(at_cut$diagnostics$rank_margin[2L], 0)
      expect_identical(at_cut$rank, 1L)
    }
    norm_X <- sweep(X, 2, sqrt(colSums(X^2)), "/")
    singular <- svd(norm_X, nu = 0, nv = 0)$d
    expect_identical(sum(singular / singular[1L] > 1e-7), if (delta < 3e-7) 1L else 2L)
    if (expected_qr == 2L)
      ols_expect_scaled(fit$fitted, c(0, 1, 0))
  }
})

test_that("column units can span extremes without changing an OLS fit", {
  x <- c(-3, -2, -1, 0, 1, 2, 3, 4)
  z <- c(2, 0, 1, 3, -1, 2, 4, 0)
  y <- c(3, 5, 4, 9, 8, 11, 10, 15)
  X <- cbind(1, x, z)
  ref <- lm.fit(X, y)
  for (units in list(c(1, 1e-300, -1e300), c(-1e307, 1e303, 1e-305))) {
    external <- sweep(X, 2, units, "*")
    fit <- ols_fit(external, y)
    expect_identical(fit$status, "ok")
    expect_identical(fit$rank, 3L)
    expect_identical(fit$df_residual, 5L)
    expect_identical(fit$availability$beta_reference$status, rep("ok", 3))
    expect_identical(fit$diagnostics$normalization_loss, rep(0L, 3))
    ols_expect_scaled(fit$fitted, ref$fitted.values)
    ols_expect_scaled(fit$beta_reference * units, ref$coefficients)
    ols_expect_scaled(fit$rss, sum(ref$residuals^2))
  }
})

test_that("empty, null, wide and saturated inputs have separate states", {
  for (p in c(0L, 3L)) {
    empty <- ols_fit(matrix(numeric(), 0, p), numeric(), character())
    expect_identical(empty$status, "empty_sample")
    expect_identical(empty$rank, 0L)
    expect_identical(empty$df_residual, 0L)
    expect_identical(empty$fitted, numeric())
    expect_identical(empty$residuals, numeric())
    expect_identical(empty$rss, NA_real_)
    expect_identical(empty$sigma2, NA_real_)
    expect_identical(empty$inference_basis$status, "no_fit")
    expect_identical(empty$original_id, character())

    null <- ols_fit(matrix(0, 3, p), 1:3)
    expect_identical(null$status, "ok")
    expect_identical(null$row_space, "zero")
    expect_identical(null$rank, 0L)
    expect_identical(null$df_residual, 3L)
    expect_identical(null$fitted, rep(0, 3))
    expect_identical(null$residuals, as.double(1:3))
    expect_identical(null$beta_reference, numeric(p))
    expect_identical(null$scales, list(max_abs = rep(1, p), l2 = rep(1, p)))
    expect_identical(null$null_columns, rep(TRUE, p))
    expect_identical(null$reference_alias, rep(TRUE, p))
    expect_identical(dim(null$row_basis), c(p, 0L))
    ols_expect_scaled(null$rss, 14)
    expect_identical(null$inference_basis$status, "available")
  }
  for (X in list(matrix(c(1, 2), 1), diag(3), cbind(diag(3), 1:3))) {
    y <- as.double(seq_len(nrow(X)))
    fit <- ols_fit(X, y)
    expect_identical(fit$status, "ok")
    expect_identical(fit$rank, nrow(X))
    expect_identical(fit$df_residual, 0L)
    expect_identical(fit$fitted, y)
    expect_identical(fit$residuals, numeric(length(y)))
    expect_identical(fit$rss, 0)
    expect_identical(fit$sigma2, NA_real_)
    expect_identical(fit$inference_basis$status, "no_residual_df")
    expect_true(fit$inference_basis$residual_zero)
    ols_expect_scaled(X %*% fit$beta_reference, y)
  }
  wide <- ols_fit(cbind(diag(3)[, 1:2], diag(3)[, 1:2]), c(1, 2, 3))
  expect_identical(wide$status, "ok")
  expect_identical(wide$rank, 2L)
  expect_identical(wide$df_residual, 1L)
  expect_identical(dim(wide$row_basis), c(4L, 2L))
  expect_equal(wide$residuals, c(0, 0, 3))
})

test_that("zero, nearly perfect and small resolved residuals remain distinct", {
  X <- matrix(c(1, 0), 2)
  constant <- ols_fit(X, c(2, 2))
  expect_true(constant$inference_basis$response_constant)
  expect_false(constant$inference_basis$practically_perfect)
  exact <- ols_fit(X, c(2, 0))
  zero <- ols_fit(X, c(0, 0))
  for (fit in list(exact, zero)) {
    expect_true(fit$inference_basis$residual_zero)
    expect_true(fit$inference_basis$practically_perfect)
    expect_identical(fit$inference_basis$status, "zero_residual_variance")
    expect_identical(fit$inference_basis$backward_error, 0)
    expect_identical(fit$sigma2, 0)
  }
  expect_true(zero$inference_basis$response_constant)
  expect_true(ols_fit(cbind(1, 1:8), rep(3, 8))$inference_basis$practically_perfect)
  expect_true(ols_fit(cbind(1, 1:8), 3 + 2*(1:8))$inference_basis$practically_perfect)
  for (small in c(1e-16, 1e-10)) {
    fit <- ols_fit(X, c(2, small))
    expect_false(fit$inference_basis$residual_zero)
    expect_identical(fit$inference_basis$practically_perfect, small == 1e-16)
    expect_identical(fit$inference_basis$tolerance, 64 * .Machine$double.eps)
    expect_identical(fit$residuals[2], small)
    ols_expect_scaled(fit$rss, small^2)
    ols_expect_scaled(fit$sigma2, small^2)
    ols_expect_scaled(fit$inference_basis$backward_error, small / 4)
  }
})

test_that("representability is checked for each quantity in its own units", {
  largest <- .Machine$double.xmax
  smallest <- .Machine$double.xmin * .Machine$double.eps

  exposed <- ols_fit(matrix(rep(largest, 4), 4), rep(0.75 * largest, 4))
  expect_identical(exposed$status, "ok")
  expect_identical(exposed$availability$gamma$reason, "overflow")
  expect_identical(exposed$availability$beta_reference$status, "ok")
  ols_expect_scaled(exposed$beta_reference, 0.75)
  ols_expect_scaled(exposed$fitted, exposed$y)

  tiny_design <- ols_fit(matrix(smallest, 1), 1)
  expect_identical(tiny_design$status, "ok")
  expect_identical(tiny_design$gamma, 1)
  expect_identical(tiny_design$availability$beta_reference$reason, "overflow")
  expect_identical(tiny_design$beta_reference, NA_real_)

  tiny_coef <- ols_fit(matrix(largest, 1), smallest)
  expect_identical(tiny_coef$fitted, smallest)
  expect_identical(tiny_coef$gamma, smallest)
  expect_identical(tiny_coef$availability$beta_reference$reason, "underflow")

  large_residual <- ols_fit(matrix(numeric(), 4, 0), rep(c(1e154, -1e154), 2))
  expect_identical(large_residual$availability$rss$reason, "overflow")
  expect_identical(large_residual$rss, NA_real_)
  expect_identical(large_residual$availability$sigma2$status, "ok")
  ols_expect_scaled(large_residual$sigma2, 1e308)

  small_residual <- ols_fit(matrix(numeric(), 4, 0), c(sqrt(smallest), 0, 0, 0))
  expect_identical(small_residual$rss, smallest)
  expect_identical(small_residual$availability$sigma2$reason, "underflow")
  expect_false(small_residual$inference_basis$residual_zero)

  small_rss <- ols_fit(matrix(c(1, 0), 2), c(1, smallest))
  expect_identical(small_rss$residuals, c(0, smallest))
  expect_identical(small_rss$availability$rss$reason, "underflow")
  expect_false(small_rss$inference_basis$residual_zero)
  expect_identical(small_rss$inference_basis$status, "variance_out_of_range")

  mixed <- ols_fit(matrix(c(1, 0), 2), c(2^1000, smallest))
  expect_identical(mixed$fitted, c(2^1000, 0))
  expect_identical(mixed$residuals, c(0, smallest))
  expect_identical(mixed$diagnostics$response_scaling_loss, integer())
  expect_identical(mixed$availability$rss$reason, "underflow")
  expect_false(mixed$inference_basis$residual_zero)

  recovered <- ols_fit(matrix(c(1, 1, 0), 3), c(largest, largest, smallest))
  expect_identical(recovered$status, "ok")
  expect_identical(recovered$diagnostics$response_scaling_loss, 3L)
  expect_identical(recovered$diagnostics$response_residual_recovered, 3L)
  expect_identical(recovered$availability$residuals$status[3L], "ok")
  expect_identical(recovered$residuals[3L], smallest)
  expect_false(recovered$inference_basis$residual_zero)

  lost <- ols_fit(cbind(c(1, 1, 0), c(0, 0, 1)), c(largest, largest, smallest))
  expect_identical(lost$status, "ok")
  expect_identical(lost$diagnostics$response_scaling_loss, 3L)
  expect_identical(lost$availability$residuals$reason[3L], "response_scaling_loss")
  expect_identical(lost$residuals[3L], NA_real_)
  expect_false(isTRUE(lost$inference_basis$residual_zero))

  large_projection <- ols_fit(matrix(c(1, 0.5), 2), rep(largest, 2))
  expect_identical(large_projection$status, "ok")
  expect_identical(large_projection$availability$fitted$reason, c("overflow", NA_character_))
  expect_true(all(is.finite(large_projection$residuals)))

  loss <- ols_fit(matrix(c(largest, smallest), 2), c(1, 0))
  expect_identical(loss$diagnostics$normalization_loss, 1L)
  high_range <- ols_fit(matrix(numeric(), 2, 0), rep(largest, 2))
  expect_identical(high_range$inference_basis$backward_error, 1)
  expect_false(high_range$inference_basis$practically_perfect)
})

test_that("input validation preserves the F1-B identity semantics and exact order", {
  X <- cbind(1L, c(8L, 2L, 6L))
  rownames(X) <- c("a", "b", "c")
  y <- c(second = 7L, third = 12L, first = 8L)
  ids <- c(100L, 12L, 4L)
  before <- serialize(list(X, y, ids), NULL)
  fit <- ols_fit(X, y, ids)
  expect_identical(fit$status, "ok")
  expect_identical(fit$original_id, ids)
  expect_identical(fit$y, as.double(y))
  expect_identical(serialize(list(X, y, ids), NULL), before)
  expect_identical(ols_fit(X, y, ids), fit)
  pos <- c(3, 1, 2)
  perm <- ols_fit(X[pos, ], y[pos], ids[pos])
  expect_identical(perm$original_id, ids[pos])
  ols_expect_scaled(perm$fitted[match(ids, perm$original_id)], fit$fitted)
  ols_expect_scaled(perm$residuals[match(ids, perm$original_id)], fit$residuals)

  bad_X <- list(as.data.frame(X), as.vector(X), X > 0, X + 1i, X * Inf,
                structure(X, class = c("incompatible", "matrix", "array")))
  for (bad in bad_X)
    expect_identical(ols_fit(bad, y, ids)$code, "invalid_design")
  for (bad in list(y + 1i, matrix(y, 3), as.Date(y, origin = "2000-01-01"),
                   c(1, NA, 2), c(1, Inf, 2), c(TRUE, FALSE, TRUE)))
    expect_identical(ols_fit(X, bad, ids)$code, "invalid_response")
  expect_identical(ols_fit(X, y[-1], ids)$code, "dimension_mismatch")
  expect_identical(ols_fit(X, y, ids[-1])$field, "original_id")
  for (bad in list(c(1, 1, 2), c(1, NA, 2), c(1, Inf, 2), c("", "b", "c")))
    expect_identical(ols_fit(X, y, bad)$code, "invalid_ids")
  # Compare known encodings without making the fixture locale dependent.
  utf8 <- "\u00e0"
  latin1 <- iconv(utf8, from = "UTF-8", to = "latin1")
  Encoding(latin1) <- "latin1"
  expect_identical(ols_fit(X, y, c(utf8, latin1, "other"))$code, "invalid_ids")
  bytes <- latin1
  Encoding(bytes) <- "bytes"
  expect_identical(ols_fit(X, y, c(bytes, "b", "c"))$code, "invalid_ids")
  expect_identical(ols_fit(matrix(numeric(), 0, 2), c(NA_real_), integer())$status,
                   "invalid_input")
  expect_identical(saRa:::.saraRegressionFit(X, y)$code, "invalid_ids")
})
