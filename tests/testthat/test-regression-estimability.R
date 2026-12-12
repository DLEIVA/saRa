geometry_fit <- function(X, y, ids = seq_along(y)) {
  saRa:::.saraRegressionFit(X, y, ids)
}
geometry_evaluate <- function(fit, L) saRa:::.saraRegressionEvaluate(fit, L)
geometry_compare <- function(reduced, full) saRa:::.saraRegressionCompare(reduced, full)
geometry_value <- function(fit, L) geometry_evaluate(fit, L)$rows[[1L]]$value
geometry_parts <- function(x) x$mantissa * 2^x$exponent

# Preregistered focal checks: 1e-10 for regular point/RSS differences in
# their reference scale, 1e-12 absolute for unit geometry, and 1e-8 relative
# for a resolved 1e-7 direction. The engine's cutoffs remain 1e-7, and its
# RSS compatibility budget is 64 * eps * max(1,n,r_full) times ||y||^2.
test_that("individual identification and profile estimability use the same effective row space", {
  x <- -3:4
  y <- c(3, 5, 4, 9, 8, 11, 10, 15)
  X <- cbind(I = 1, x = x, double = 2*x, zero = 0)
  fit <- geometry_fit(X, y)
  reference <- lm.fit(cbind(1, x), y)$coefficients
  queries <- rbind(diag(4), c(0, 1, 2, 0), c(1, 3, 6, 0),
                   c(1, 3, 7, 0), c(1, 3, 6, NA), c(0, 0, 0, 0))
  results <- geometry_evaluate(fit, queries)$rows
  expect_identical(fit$rank, 2L)
  expect_identical(fit$identifiable, c(TRUE, FALSE, FALSE, FALSE))
  expect_identical(vapply(results[1:4], "[[", logical(1), "estimable"), fit$identifiable)
  expect_true(any(!fit$identifiable & !fit$reference_alias))
  expect_identical(fit$identification_status, "evaluated")
  expect_equal(results[[5L]]$value, unname(reference[2L]), tolerance = 1e-10)
  expect_equal(results[[6L]]$value, sum(reference * c(1, 3)), tolerance = 1e-10)
  expect_identical(results[[7L]]$status, "not_estimable")
  expect_identical(results[[7L]]$value, NA_real_)
  expect_identical(results[[8L]]$status, "invalid_input")
  expect_identical(results[[9L]]$value, 0)
  expect_identical(results[[9L]]$distance, 0)
  expect_identical(results[[9L]]$coordinates$magnitude$mantissa, 0)
  expect_lte(results[[6L]]$distance, 1e-12)
  expect_gte(results[[7L]]$distance, 0.01)
  before <- serialize(list(fit, queries), NULL)
  expect_identical(geometry_evaluate(fit, queries)$rows, results)
  expect_identical(serialize(list(fit, queries), NULL), before)
})

test_that("tolerance-admitted functionals are evaluated on a solution-independent projection", {
  X <- cbind(c(1, 0, 0), c(1, 0, 0))
  y <- c(2, 3, 4)
  fit <- geometry_fit(X, y)
  L <- c(1, 1 + 1e-8)
  row <- geometry_evaluate(fit, L)$rows[[1L]]
  expect_true(row$estimable)
  expect_gt(row$distance, 0)
  expect_lt(row$distance, fit$tolerance)
  projected <- geometry_parts(row$coordinates$projected)
  expect_equal(projected, rep(mean(L), 2), tolerance = 1e-12)
  expect_equal(geometry_parts(row$coordinates$retained), projected[fit$retained],
               tolerance = 1e-12)
  solutions <- rbind(c(2, 0), c(0, 2), c(3, -1))
  expect_gt(diff(range(drop(solutions %*% L))), 1e-8)
  expect_equal(drop(solutions %*% projected), rep(row$value, 3), tolerance = 1e-12)

  perm <- c(2, 1)
  other <- geometry_fit(X[, perm], y)
  expect_false(identical(fit$retained, perm[other$retained]))
  expect_equal(geometry_value(other, L[perm]), row$value, tolerance = 1e-12)
  expect_false(geometry_evaluate(fit, c(1, 1 + 1e-5))$rows[[1L]]$estimable)
})

test_that("estimates transport across changes in units and invertible bases", {
  x <- -3:4
  z <- c(2, 0, 1, 3, -1, 2, 4, 0)
  X <- cbind(1, x, z)
  y <- c(3, 5, 4, 9, 8, 11, 10, 15)
  row <- c(1, 2, -3)
  ref <- sum(lm.fit(X, y)$coefficients * row)
  units <- c(1, 1e-300, -1e300)
  scaled <- geometry_fit(sweep(X, 2, units, "*"), y)
  expect_equal(geometry_value(scaled, row * units), ref, tolerance = 1e-10)
  A <- rbind(c(1, 0, 0), c(0, 1, 1), c(0, 1, -1))
  changed <- geometry_fit(X %*% A, y)
  expect_equal(geometry_value(changed, drop(row %*% A)), ref, tolerance = 1e-10)
  expect_equal(changed$fitted, scaled$fitted, tolerance = 1e-10)
  expect_true(all(changed$identifiable))
})

test_that("cutoff changes are coherent with the very same QR fit", {
  delta <- 1.1e-7
  X <- cbind(c(1, 0, 0), c(1, delta, 0))
  y <- c(0, 1, 0)
  fit <- geometry_fit(X, y)
  Z <- sweep(X, 2, sqrt(colSums(X^2)), "/")
  s <- svd(Z)$d
  expect_identical(sum(s > s[1L] * 1e-7), 1L)
  expect_identical(fit$rank, 2L)
  expect_identical(fit$row_space, "full")
  expect_equal(geometry_value(fit, c(0, delta)), 1, tolerance = 1e-8)
  expect_equal(fit$fitted, y, tolerance = 1e-12)
  X[2L, 2L] <- 0.9e-7
  truncated <- geometry_fit(X, y)
  expect_identical(truncated$rank, 1L)
  expect_identical(truncated$row_space, "basis")
  expect_false(geometry_evaluate(truncated, c(0, delta))$rows[[1L]]$estimable)
  expect_false(any(truncated$identifiable))
  expect_identical(truncated$df_residual, 2L)
})

test_that("query batches distinguish shape, invalid rows, zero direction and no fit", {
  smallest <- .Machine$double.xmin * .Machine$double.eps
  null <- geometry_fit(matrix(0, 3, 2), 1:3)
  out <- geometry_evaluate(null, rbind(c(0, 0), c(smallest, 0), c(Inf, 1), c(0, 0)))
  expect_identical(vapply(out$rows, "[[", character(1), "status"),
                   c("ok", "not_estimable", "invalid_input", "ok"))
  expect_identical(out$rows[[2L]]$distance, 1)
  expect_identical(null$identifiable, c(FALSE, FALSE))
  expect_identical(out$rows[[1L]]$value, 0)
  expect_identical(out$rows[[4L]]$value, 0)
  expect_identical(geometry_evaluate(null, 1)$code, "dimension_mismatch")
  expect_identical(geometry_evaluate(null, c(TRUE, FALSE))$code, "invalid_query")
  expect_identical(geometry_evaluate(null, matrix(numeric(), 0, 2))$rows, list())
  expect_identical(geometry_evaluate(null)$code, "invalid_query")
  empty <- geometry_fit(matrix(numeric(), 0, 2), numeric())
  expect_identical(geometry_evaluate(empty, c(0, 0))$rows[[1L]]$status, "no_fit")
  expect_identical(geometry_evaluate(empty, c(0, Inf))$rows[[1L]]$status, "invalid_input")
  no_columns <- geometry_fit(matrix(numeric(), 3, 0), 1:3)
  expect_identical(geometry_value(no_columns, numeric()), 0)
  expect_identical(geometry_evaluate(NULL, numeric())$code, "invalid_fit")
})

test_that("products can cancel outside the double range and retain small summands", {
  X <- diag(c(1e-300, 1, 1e-300))
  fit <- geometry_fit(X, c(1, 1, 1))
  result <- geometry_evaluate(fit, c(1e300, 1, -1e300))$rows[[1L]]
  expect_identical(result$value_status, "ok")
  expect_identical(result$value, 1)
  expect_identical(result$coordinates$direction[2L], 0)
  expect_gt(result$coordinates$projected$exponent[1L], 1023)
  expect_identical(result$coordinates$projected$mantissa[2L], 1)
  cancelled <- saRa:::.saraOlsRestore(0, 2200)
  expect_identical(cancelled$value, 0)
  expect_identical(cancelled$status, "ok")
  unrepresentable <- geometry_evaluate(fit, c(1e300, 0, 0))$rows[[1L]]
  expect_true(unrepresentable$estimable)
  expect_identical(unrepresentable$value_reason, "overflow")
  expect_true(all(fit$identifiable))

  largest <- .Machine$double.xmax
  smallest <- .Machine$double.xmin * .Machine$double.eps
  ordinary <- geometry_fit(matrix(2, 1), smallest)
  underflow <- geometry_evaluate(ordinary, 1)$rows[[1L]]
  expect_true(underflow$estimable)
  expect_identical(underflow$value_reason, "underflow")
  expect_identical(geometry_value(ordinary, 2), smallest)
  expect_true(ordinary$identifiable)
  expect_identical(ordinary$availability$beta_reference$reason, "underflow")
  gamma_overflow <- geometry_fit(matrix(largest, 4), rep(0.75 * largest, 4))
  expect_identical(gamma_overflow$availability$gamma$reason, "overflow")
  expect_equal(geometry_value(gamma_overflow, 1), 0.75, tolerance = 1e-12)
})

test_that("response and triangular losses do not produce falsely available zeros", {
  largest <- .Machine$double.xmax
  smallest <- .Machine$double.xmin * .Machine$double.eps
  X <- cbind(c(1, 1, 0), c(0, 0, 1))
  y <- c(largest, largest, smallest)
  fit <- geometry_fit(X, y)
  query <- geometry_evaluate(fit, c(0, 1))$rows[[1L]]
  expect_true(query$estimable)
  expect_identical(query$value_reason, "response_scaling_loss")
  expect_identical(fit$availability$beta_reference$reason[2L], "response_scaling_loss")
  expect_identical(fit$beta_reference[2L], NA_real_)
  expect_identical(geometry_value(fit, c(0, 0)), 0)
  expect_identical(geometry_compare(fit, fit)$fit_losses$full$response_scaling_loss, 3L)

  # The huge Q coordinate is swapped past a small one by a reflector.
  # The pre-F1-C.2 fit returned a false zero for the third coefficient.
  Xqr <- cbind(c(1, 0, 0, 0), c(1, 2e-7, 0, 0), c(0, 0, 1, 0))
  lost <- geometry_fit(Xqr, c(0, 0.75 * largest, 1, 0))
  expect_identical(lost$diagnostics$response_transform_loss, 3L)
  expect_identical(lost$availability$gamma$reason[3L], "response_transform_loss")
  expect_identical(lost$fitted[3L], NA_real_)
  expect_identical(geometry_evaluate(lost, c(0, 0, 1))$rows[[1L]]$value_reason,
                   "response_transform_loss")
  expect_identical(geometry_compare(lost, lost)$fit_losses$full$response_transform_loss, 3L)

  # This ordering leaves Q effects intact, while the triangular solve
  # alone needs headroom and erases its second RHS coordinate.
  Xtri <- cbind(c(1, 0, 0, 0), c(0, 1, 0, 0), c(1, 0, 2e-7, 0))
  triangle <- geometry_fit(Xtri, c(0, smallest, 0.75 * largest, 0))
  expect_identical(triangle$diagnostics$solve_scaling_loss, 2L)
  expect_identical(triangle$beta_reference[2L], NA_real_)
  expect_identical(triangle$availability$beta_reference$reason[2L], "solve_scaling_loss")
  expect_true(triangle$identifiable[2L])
  dual <- geometry_evaluate(triangle, c(0, 1, 0))$rows[[1L]]
  expect_identical(dual$value_status, "ok")
  expect_identical(dual$value, smallest)
})

test_that("model comparisons measure effective inclusion and orthogonal improvements", {
  X <- diag(4)
  y <- c(1, 3, 2, 4)
  small <- geometry_fit(X[, 1L, drop = FALSE], y)
  large <- geometry_fit(X[, 1:3], y)
  before <- serialize(list(small, large), NULL)
  info <- geometry_compare(small, large)
  expect_identical(info$status, "ok")
  expect_true(info$nested)
  expect_identical(info$df_incremental, 2L)
  expect_identical(info$df_residual, 1L)
  expect_lte(info$nesting_distance, 1e-12)
  expect_equal(info$delta_rss, 13, tolerance = 1e-10)
  expect_equal(info$rss_difference_raw, 13, tolerance = 1e-10)
  expect_equal(info$relative_rss_budget, 256 * .Machine$double.eps)
  expect_identical(serialize(list(small, large), NULL), before)

  redundant <- geometry_fit(cbind(X[, 1L], -2*X[, 1L]), y)
  duplicate <- geometry_compare(small, redundant)
  expect_identical(duplicate$code, "zero_rank_increment")
  expect_identical(duplicate$delta_rss, 0)

  disjoint <- geometry_fit(X[, 2L, drop = FALSE], y)
  expect_false(geometry_compare(small, disjoint)$nested)
  expect_identical(geometry_compare(small, disjoint)$nesting_distance, 1)
  expect_identical(geometry_compare(large, small)$code, "negative_rank_increment")
  # Equal-dimensional rotation. Neither column span nor terminology may
  # stand in for the operator-norm check.
  theta <- 2e-7
  rotated <- geometry_fit(matrix(c(1, theta, 0, 0), 4), y)
  info <- geometry_compare(small, rotated)
  expect_identical(info$code, "not_nested")
  expect_equal(info$nesting_distance / theta, 1, tolerance = 1e-8)
  two_axes <- geometry_fit(X[, 1:2], y)
  two_rotations <- geometry_fit(cbind(c(1, 0, 3e-8, 0), c(0, 1, 0, 8e-8)), y)
  expect_equal(geometry_compare(two_axes, two_rotations)$nesting_distance / 8e-8,
               1, tolerance = 1e-8)
})

test_that("D65 handles comparison compatibility, saturation and negative rounding", {
  X <- diag(3)
  y <- c(1, 2, 3)
  reduced <- geometry_fit(X[, 1L, drop = FALSE], y)
  ncol_zero <- geometry_fit(matrix(numeric(), 3, 0), y)
  saturated <- geometry_fit(X, y)
  expect_identical(geometry_compare(ncol_zero, saturated)$delta_rss, 14)
  expect_identical(geometry_compare(reduced, saturated)$residual_status, "no_residual_df")
  exact <- geometry_compare(geometry_fit(X[, 1L, drop = FALSE], c(1, 2, 0)),
                            geometry_fit(X[, 1:2], c(1, 2, 0)))
  expect_identical(exact$residual_status, "perfect_fit")
  expect_identical(exact$df_residual, 1L)
  expect_identical(exact$delta_rss, 4)
  expect_identical(geometry_compare(reduced, geometry_fit(X, y, c(3L, 2L, 1L)))$code,
                   "sample_mismatch")
  expect_identical(geometry_compare(reduced, geometry_fit(X, y, c(1L, 2L, 4L)))$code,
                   "sample_mismatch")
  expect_identical(geometry_compare(reduced, geometry_fit(X, y + 1))$code, "response_mismatch")
  expect_identical(geometry_compare(reduced, geometry_fit(matrix(numeric(), 0, 1), numeric()))$code,
                   "no_fit")

  y_neg <- c(1, -1, 0)
  a <- geometry_fit(X[, 1L, drop = FALSE], y_neg)
  b <- geometry_fit(matrix(c(1, 4 * .Machine$double.eps, 0), 3), y_neg)
  close <- geometry_compare(a, b)
  expect_true(close$nested)
  expect_false(close$rss_negative_roundoff)
  expect_lt(close$rss_difference_raw, 0)
  expect_identical(close$delta_rss, NA_real_)
  b <- geometry_fit(matrix(c(1, 5e-8, 0), 3), y_neg)
  larger <- geometry_compare(a, b)
  expect_true(larger$nested)
  expect_identical(larger$code, "approximate_nesting")
  expect_identical(larger$delta_rss, NA_real_)
})

test_that("comparison retains a resolved gain on a huge residual background", {
  largest <- .Machine$double.xmax
  smallest <- .Machine$double.xmin * .Machine$double.eps
  X <- matrix(c(1, 0, 0, 0), 4)
  X0 <- matrix(numeric(), 4, 0)
  y <- c(1, 1e154, -1e154, 1e154)
  a <- geometry_fit(X0, y)
  b <- geometry_fit(X, y)
  out <- geometry_compare(a, b)
  expect_identical(a$availability$rss$reason, "overflow")
  expect_identical(b$availability$rss$reason, "overflow")
  expect_identical(b$availability$sigma2$status, "ok")
  expect_true(is.na(out$rss_difference_raw))
  expect_identical(out$delta_rss, 1)
  expect_identical(out$delta_status, "ok")
  y_small <- c(smallest, 1, 0, 0)
  under <- geometry_compare(geometry_fit(X0, y_small), geometry_fit(X, y_small))
  expect_identical(under$delta_reason, "underflow")
  expect_gt(under$rss_increment_geometry$mantissa, 0)
  y_large <- c(largest, 0, 0, 0)
  over <- geometry_compare(geometry_fit(X0, y_large), geometry_fit(X, y_large))
  expect_identical(over$delta_reason, "overflow")
  expect_identical(over$df_incremental, 1L)
  expect_identical(over$residual_status, "perfect_fit")
})
