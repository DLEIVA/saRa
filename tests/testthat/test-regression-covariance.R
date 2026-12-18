.covFit <- function(X, y) .saraRegressionFit(X, y, seq_along(y))

.covData <- function() {
  set.seed(2026121802)
  n <- 48L
  x <- rnorm(n)
  z <- 0.65 * x + rnorm(n)
  f <- factor(rep(c("a", "b", "c"), length.out = n))
  y <- 1 + x - 0.7 * z + (f == "b") * x + rnorm(n)
  data.frame(x, z, f, y)
}

.covReference <- function(X, y) {
  dec <- svd(X)
  r <- ncol(X)
  e <- y - drop(dec$u %*% crossprod(dec$u, y))
  basis <- sweep(dec$v, 2, dec$d, "/")
  tcrossprod(basis) * sum(e * e) / (length(y) - r)
}

.covExpect <- function(actual, reference, scale = abs(reference)) {
  expect_true(actual$available)
  expect_identical(actual$status, "ok")
  expect_lte(abs(actual$value - reference), 1e-6 * scale)
  endpoints <- lapply(actual$bounds[c("lower", "upper")], function(p)
    p$mantissa * 2^p$exponent)
  expect_lte(endpoints$lower, reference)
  expect_gte(endpoints$upper, reference)
}

.covExpectMatrix <- function(context, reference) {
  J <- context$retained
  v <- reference[J, J, drop = FALSE]
  expect_identical(context$reduced$type, "reduced_particular_solution")
  expect_identical(context$reduced$coordinates, "original_units")
  expect_identical(dim(context$reduced$value), dim(v))
  for (j in seq_along(J)) {
    for (i in seq_along(J))
      .covExpect(context$reduced$cells[[i, j]], unname(v[i, j]))
    .covExpect(context$reduced$standard_error[[j]], sqrt(v[j, j]))
  }
}

test_that("I11 ordinary covariance, variance and SE agree with lm", {
  d <- .covData()
  m <- lm(y ~ x + z, d)
  X <- model.matrix(m)
  fit <- .covFit(X, d$y)
  before <- serialize(fit, NULL)
  reference_packages <- c("Rmpfr", "sandwich")
  loaded_before <- intersect(reference_packages, loadedNamespaces())
  ctx <- .saraRegressionCovariance(fit)
  expect_null(ctx$reduced)
  expect_true(all(ctx$identifiable))
  expect_identical(ctx$geometry$method, "verified_retained_qr")
  .covExpect(ctx$sigma2, sigma(m)^2)
  reference <- vcov(m)
  c <- c(1, -2, 1)
  v <- drop(crossprod(c, reference %*% c))
  out <- .saraCovarianceFunctional(ctx, c)
  .covExpect(out$variance, v)
  .covExpect(out$standard_error, sqrt(v))
  expect_true(out$admission$estimable)
  .covExpectMatrix(.saraRegressionCovariance(fit, "original_units"), reference)
  norm <- .saraRegressionCovariance(fit, "normalized")$reduced
  D <- fit$scales$max_abs[fit$retained] * fit$scales$l2[fit$retained]
  for (j in seq_along(D))
    for (i in seq_along(D))
      .covExpect(norm$cells[[i, j]], unname(reference[fit$retained[i], fit$retained[j]] * D[i] * D[j]))
  a <- c(1, 0, 0)
  b <- c(0, 0, 1)
  .covExpect(.saraCovarianceReduced(ctx, a)$variance, norm$value[1, 1])
  .covExpect(.saraCovarianceReduced(ctx, a, b)$covariance, norm$value[1, 3])
  expect_identical(intersect(reference_packages, loadedNamespaces()), loaded_before)
  expect_identical(serialize(fit, NULL), before)
})

test_that("I12 correlated covariance and signed bilinear forms agree with SVD", {
  d <- .covData()
  X <- with(d, cbind(x, x + z / 5))
  fit <- .covFit(X, d$y)
  ctx <- .saraRegressionCovariance(fit, "original_units")
  reference <- .covReference(X, d$y)
  expect_lt(reference[1, 2], 0)
  .covExpectMatrix(ctx, reference)
  c <- c(-1, 2)
  b <- c(2, 1)
  out <- .saraCovarianceFunctional(ctx, c, b)
  .covExpect(out$covariance, drop(crossprod(c, reference %*% b)))
  expect_identical(out$covariance, .saraCovarianceFunctional(ctx, b, c)$covariance)
})

test_that("I13 factor and interaction column identities follow the retained pivot", {
  d <- .covData()
  m <- lm(y ~ f * x + z, d)
  X <- model.matrix(m)
  fit <- .covFit(X, d$y)
  ctx <- .saraRegressionCovariance(fit, "original_units")
  .covExpectMatrix(ctx, vcov(m))
  expect_identical(dimnames(ctx$reduced$value), rep(list(colnames(X)[fit$retained]), 2L))
  expect_identical(ctx$column_names, colnames(X))
  expect_identical(.saraCovarianceFunctional(ctx, rep(1, ncol(X) - 1L))$variance$status,
                   "invalid_input")
})

test_that("I14 the supplied no-intercept design controls covariance", {
  d <- .covData()
  m <- lm(y ~ 0 + x + z, d)
  X <- model.matrix(m)
  colnames(X)[1] <- "(Intercept)"
  ctx <- .saraRegressionCovariance(.covFit(X, d$y), "original_units")
  .covExpectMatrix(ctx, vcov(m))
  expect_identical(ctx$df_residual, df.residual(m))
  expect_false(isTRUE(all.equal(unname(ctx$reduced$value),
    unname(vcov(lm(y ~ x + z, d))[-1, -1][ctx$retained, ctx$retained]))))
})

test_that("I15 duplicate columns permit estimable sums and reject individual pivots", {
  d <- .covData()
  X <- with(d, cbind(x, duplicate = x, z))
  fit <- .covFit(X, d$y)
  ctx <- .saraRegressionCovariance(fit, "original_units")
  reference <- .covReference(X[, c(1, 3)], d$y)
  basis <- match(fit$retained, c(1, 3))
  basis[is.na(basis)] <- 1L
  expect_identical(ctx$rank, 2L)
  expect_identical(ctx$identifiable, c(FALSE, FALSE, TRUE))
  expect_identical(sum(ctx$reference_alias), 1L)
  expect_identical(ctx$reduced$type, "reduced_particular_solution")
  expect_identical(dim(ctx$reduced$value), c(2L, 2L))
  retained_duplicate <- which(fit$retained %in% 1:2)
  part <- .saraCovarianceReduced(ctx, replace(numeric(2), retained_duplicate, 1))
  expect_identical(part$type, "reduced_particular_solution")
  expect_true(part$variance$available)
  expect_null(part$admission)
  expect_identical(.saraCovarianceReduced(ctx, c(1, 1, 0))$variance$status, "invalid_input")
  for (j in seq_along(basis))
    for (i in seq_along(basis))
      .covExpect(ctx$reduced$cells[[i, j]], reference[basis[i], basis[j]])
  out <- .saraCovarianceFunctional(ctx, c(1, 1, 0))
  .covExpect(out$variance, reference[1, 1])
  .covExpect(.saraCovarianceFunctional(ctx, c(1, 1, 0), c(0, 0, 1))$covariance,
             reference[1, 2])
  expect_identical(out$admission$distance, .saraRegressionEstimability(fit, c(1, 1, 0))$rows[[1]]$distance)
  for (j in 1:2) {
    bad <- .saraCovarianceFunctional(ctx, replace(numeric(3), j, 1))
    expect_false(bad$admission$estimable)
    expect_false(bad$standard_error$available)
    expect_identical(bad$variance$reason, "not_estimable")
  }
  # D63 admits a near-row-space contrast and evaluates the projection.
  near <- .saraCovarianceFunctional(ctx, c(1 + 1e-8, 1 - 1e-8, 0))
  expect_true(near$admission$estimable)
  expect_gt(near$admission$distance, 0)
  .covExpect(near$variance, reference[1, 1])
})

test_that("I16 zero columns preserve identifiable axes and alias metadata", {
  X <- cbind(zero = 0, x = c(2, 0, 0))
  fit <- .covFit(X, c(3, 1, -1))
  ctx <- .saraRegressionCovariance(fit, "original_units")
  expect_identical(ctx$reference_alias, c(TRUE, FALSE))
  expect_identical(ctx$identifiable, c(FALSE, TRUE))
  expect_identical(ctx$retained, 2L)
  .covExpect(ctx$reduced$cells[[1, 1]], 1/4)
  .covExpect(.saraCovarianceFunctional(ctx, c(0, 1))$standard_error, 1/2)
  expect_identical(.saraCovarianceFunctional(ctx, c(1, 0))$variance$reason, "not_estimable")
})

test_that("I17 wide designs retain the effective independent basis and estimable functions", {
  B <- cbind(c(1, 0, 1, 0, 2), c(0, 1, 1, 2, 1))
  map <- rbind(c(1, 0, 1, 2, -1, 0, 2), c(0, 1, 1, -1, 1, -2, 1))
  X <- B %*% map
  y <- c(2, 1, 0, 4, -1)
  fit <- .covFit(X, y)
  ctx <- .saraRegressionCovariance(fit, "original_units")
  expect_gt(ncol(X), nrow(X))
  expect_identical(ctx$rank, 2L)
  expect_identical(ctx$df_residual, 3L)
  expect_false(any(ctx$identifiable))
  independent <- .covReference(B, y)
  reference <- .covReference(X[, fit$retained], y)
  for (j in 1:2)
    for (i in 1:2)
      .covExpect(ctx$reduced$cells[[i, j]], reference[i, j])
  .covExpect(.saraCovarianceFunctional(ctx, map[1, ])$variance, independent[1, 1])
  .covExpect(.saraCovarianceFunctional(ctx, map[1, ], map[2, ])$covariance, independent[1, 2])
  expect_false(.saraCovarianceFunctional(ctx, c(1, rep(0, 6)))$admission$estimable)
})

test_that("I18 permutations transport both coordinates and preserve functionals", {
  d <- .covData()
  X <- model.matrix(y ~ x * f + z, d)
  perm <- c(7:4, 1:3)
  a <- .saraRegressionCovariance(.covFit(X, d$y), "original_units")
  b <- .saraRegressionCovariance(.covFit(X[, perm], d$y), "original_units")
  map <- match(perm[b$retained], a$retained)
  expect_identical(b$column_names, colnames(X)[perm])
  expect_equal(b$reduced$value, a$reduced$value[map, map], tolerance = 1e-10)
  c <- seq_len(ncol(X))
  v <- .saraCovarianceFunctional(a, c)$variance$value
  .covExpect(.saraCovarianceFunctional(b, c[perm])$variance, v)
  expect_identical(.saraCovarianceFunctional(b, matrix(c, 1))$variance$status, "invalid_input")
})

.covMpPart <- function(part, bits) Rmpfr::mpfr(part$mantissa, bits) *
  Rmpfr::mpfr(2, bits)^part$exponent

.covMpExpect <- function(actual, oracle, bits) {
  expect_true(.covMpPart(actual$bounds$lower, bits) <= oracle)
  expect_true(.covMpPart(actual$bounds$upper, bits) >= oracle)
  expect_true(abs(.covMpPart(actual$parts, bits) / oracle - 1) <= 1e-6)
}

test_that("I19 extreme predictor units transport both axes through a variance range failure", {
  # X'X of the base design is [2,1;1,2], with RSS = 2 and df = 3.
  # The errors are on rows outside its support. Var(a) = 4/9, Cov(a,b) = -2/9.
  X <- cbind(a = c(1, 0, 1, 0, 0), b = c(0, 1, 1, 0, 0))
  y <- c(0, 0, 0, 1, 1)
  units <- c(2^600, -2^-600)
  fit <- .covFit(sweep(X, 2, units, "*"), y)
  ctx <- .saraRegressionCovariance(fit, "original_units")
  at <- match(1:2, ctx$retained)
  va <- ctx$reduced$cells[[at[1], at[1]]]
  vb <- ctx$reduced$cells[[at[2], at[2]]]
  ab <- ctx$reduced$cells[[at[1], at[2]]]
  expect_identical(c(va$reason, vb$reason), c("underflow", "overflow"))
  .covExpect(ab, 2/9)
  .covExpect(.saraCovarianceFunctional(ctx, units)$variance, 4/9)

  # The response scale makes sigma2 overflow. Both axes remove it.
  rich <- .saraRegressionCovariance(.covFit(sweep(X, 2, c(2^580, 2^620), "*"),
                                            y * 2^600), "original_units")
  expect_identical(rich$sigma2$reason, "overflow")
  k <- match(1:2, rich$retained)
  .covExpect(rich$reduced$cells[[k[1], k[2]]], -2/9)

  tiny <- .saraRegressionCovariance(.covFit(sweep(X, 2, c(2^532, -2^532), "*"), y),
                                   "original_units")$reduced$cells[[1, 2]]
  expect_true(tiny$available)
  expect_gt(tiny$value, 0)
  expect_lt(tiny$value, .Machine$double.xmin)

  skip_if_not_installed("Rmpfr")
  for (bits in c(256L, 512L)) {
    two <- Rmpfr::mpfr(2, bits)
    .covMpExpect(va, (two^2 / 9) * two^-1200, bits)
    .covMpExpect(vb, (two^2 / 9) * two^1200, bits)
    .covMpExpect(ab, two / 9, bits)
    .covMpExpect(rich$reduced$cells[[k[1], k[1]]], (two^2 / 9) * two^40, bits)
    .covMpExpect(rich$reduced$cells[[k[2], k[2]]], (two^2 / 9) * two^-40, bits)
    .covMpExpect(tiny, (two / 9) * two^-1064, bits)
  }
})

test_that("I20 scaled roots survive unavailable variance in both directions", {
  exponents <- c(-600, 600)
  results <- lapply(exponents, function(exponent) {
    x <- matrix(1, 2, 1)
    x[2] <- 0
    ctx <- .saraRegressionCovariance(.covFit(x, c(0, 2^exponent)), "original_units")
    out <- .saraCovarianceFunctional(ctx, 1)
    expect_identical(out$variance$status, "out_of_range")
    expect_identical(out$variance$reason, if (exponent > 0) "overflow" else "underflow")
    expect_identical(out$variance$resolution, "resolved")
    .covExpect(out$standard_error, 2^exponent)
    expect_identical(out$standard_error, ctx$reduced$standard_error[[1]])
    out
  })
  x <- matrix(c(1, 0), 2)
  subnormal <- .saraCovarianceFunctional(
    .saraRegressionCovariance(.covFit(x, c(0, 2^-537))), 1)
  expect_identical(subnormal$variance$value, 2^-1074)
  expect_identical(subnormal$variance$resolution, "resolved")
  .covExpect(subnormal$standard_error, 2^-537)
  recovered <- .saraRegressionCovariance(.covFit(x * 2^-600, c(0, 2^-600)))
  expect_identical(recovered$sigma2$reason, "underflow")
  .covExpect(.saraCovarianceFunctional(recovered, 1)$variance, 1)

  # The real variance is exactly halfway to the smallest subnormal.
  half <- .saraCovarianceFunctional(.saraRegressionCovariance(
    .covFit(matrix(c(1, 0, 0), 3), c(0, 2^-537, 0))), 1)
  expect_false(half$variance$available)
  expect_identical(half$variance$reason, "representation_uncertain")
  .covExpect(half$standard_error, sqrt(2) * 2^-538)

  skip_if_not_installed("Rmpfr")
  for (bits in c(256L, 512L)) {
    binary <- Rmpfr::mpfr(2, bits)
    for (i in seq_along(exponents)) {
      .covMpExpect(results[[i]]$variance, binary^(2 * exponents[i]), bits)
      .covMpExpect(results[[i]]$standard_error, binary^exponents[i], bits)
    }
    .covMpExpect(half$variance, binary^-1075, bits)
  }
})

test_that("signed cancellation with an unresolved sign keeps its nonzero enclosure", {
  X <- cbind(c(1, 0, 0), c(0, 1, 0))
  ctx <- .saraRegressionCovariance(.covFit(X, c(0, 0, 1)), "original_units")
  for (delta in c(0, 2^-48)) {
    out <- .saraCovarianceFunctional(ctx, c(1, 1), c(1, -1 + delta))$covariance
    expect_false(out$available)
    expect_identical(out$reason, "sign_unresolved")
    expect_identical(out$resolution, "precision_insufficient")
    expect_true(out$bounds$lower$mantissa < 0 && out$bounds$upper$mantissa > 0)
    materialize <- function(p) p$mantissa * 2^p$exponent
    expect_lte(materialize(out$bounds$lower), delta)
    expect_gte(materialize(out$bounds$upper), delta)
    expect_lte(abs(materialize(out$parts) - delta), 1e-6 * sqrt(2 * (1 + (1 - delta)^2)))
  }
  .covExpect(.saraCovarianceFunctional(ctx, c(1, 1), c(1, -1 + 2^-16))$covariance, 2^-16)
})

test_that("degenerate and uncertified inputs preserve the distinctions between states", {
  X <- matrix(c(1, 0), 2)
  fit <- .covFit(X, c(9, 0))
  ctx <- .saraRegressionCovariance(fit)
  zero <- .saraCovarianceFunctional(ctx, 1)
  expect_identical(ctx$sigma2$resolution, "certified_zero")
  expect_identical(zero$variance$resolution, "certified_zero")
  expect_identical(zero$standard_error$value, 0)
  nearly <- .saraRegressionCovariance(.covFit(X, c(9, 2^-48)))
  expect_true(nearly$fit$inference_basis$practically_perfect)
  .covExpect(.saraCovarianceFunctional(nearly, 1)$standard_error, 2^-48)
  saturated <- .saraRegressionCovariance(.covFit(diag(2), c(1, 2)))
  expect_identical(saturated$sigma2$reason, "no_residual_df")
  expect_identical(.saraCovarianceFunctional(saturated, c(1, 0))$variance$reason, "no_residual_df")
  expect_identical(.saraCovarianceFunctional(saturated, c(0, 0))$variance$source, "zero_functional")
  no_fit <- .saraRegressionCovariance(.covFit(matrix(numeric(), 0, 2), numeric()))
  expect_identical(no_fit$status, "no_fit")
  expect_false(.saraCovarianceFunctional(no_fit, c(0, 0))$variance$available)

  for (p in 0:1) {
    rank_zero <- .saraRegressionCovariance(.covFit(matrix(0, 2, p), c(1, -1)), "normalized")
    expect_identical(rank_zero$rank, 0L)
    .covExpect(rank_zero$sigma2, 1)
    expect_identical(dim(rank_zero$reduced$value), c(0L, 0L))
    expect_identical(.saraCovarianceFunctional(rank_zero, numeric(p))$variance$resolution, "certified_zero")
  }
  uncertain <- .covFit(matrix(c(1, 1, 0, 0), 4), c(1, 1 + 2^-52, 0, 0))
  uncertain$inference_basis$residual_zero <- NA
  uncertain$availability[c("rss", "sigma2")] <- list(
    list(status = "precision_insufficient", reason = "precision_insufficient"))
  uncertain$resolution[c("rss", "sigma2")] <- list("precision_insufficient")
  uncertain$rss <- uncertain$sigma2 <- uncertain$inference_basis$sigma2 <- NA_real_
  ctx <- .saraRegressionCovariance(uncertain)
  out <- .saraCovarianceFunctional(ctx, 1)
  expect_false(ctx$sigma2$available)
  expect_false(out$variance$available)
  expect_false(out$standard_error$available)
  expect_identical(out$variance$reason, "precision_insufficient")
})

test_that("malformed states and scaled paths remain guarded without modifying the fit", {
  context <- .saraRegressionCovariance(.covFit(matrix(c(1, 0), 2), c(0, 2^600)))
  for (bad in list(Inf, NA_real_, c(0, 1), "x", list(1), matrix(1))) {
    out <- .saraCovarianceFunctional(context, bad)
    expect_identical(out$variance$status, "invalid_input")
    expect_false(out$standard_error$available)
  }
  fit <- context$fit
  corrupt <- fit
  corrupt$triangular <- matrix(c(1, 1), 2)
  expect_identical(.saraRegressionCovariance(corrupt)$code, "invalid_fit")
  corrupt <- fit
  corrupt$scaled$rss_parts <- list(mantissa = numeric(), exponent = numeric())
  expect_identical(.saraRegressionCovariance(corrupt)$code, "invalid_fit")
  corrupt <- fit
  corrupt$scaled$rss_parts <- list(mantissa = 1, exponent = 1300)
  expect_identical(.saraRegressionCovariance(corrupt)$code, "invalid_residual_certificate")
  corrupt <- fit
  corrupt$scales$max_abs <- -1
  expect_identical(.saraRegressionCovariance(corrupt)$code, "invalid_fit")
  corrupt <- fit
  corrupt$reference_alias <- TRUE
  expect_identical(.saraRegressionCovariance(corrupt)$code, "invalid_fit")
  expect_identical(.saraRegressionCovariance(list())$code, "invalid_fit")

  # A nonfinite inherited geometry bound cannot be bypassed by scaling.
  fit$comparison_basis$projector_bound <- Inf
  before <- serialize(fit, NULL)
  out <- .saraCovarianceFunctional(.saraRegressionCovariance(fit), 2^-600)
  expect_true(out$admission$estimable)
  expect_false(out$standard_error$available)
  expect_identical(out$variance$reason, "geometry_uncertified")
  expect_identical(serialize(fit, NULL), before)
  # This fit retains both pivots, but forward uncertainty remains material
  # even though its triangular residual is small.
  x <- c(1, 0, 1, 0, 0)
  z <- c(0, 1, 0, 0, 0)
  near <- .saraRegressionCovariance(.covFit(cbind(x, x + 2^-21 * z), c(0, 0, 0, 1, -1)))
  expect_identical(near$rank, 2L)
  imprecise <- .saraCovarianceFunctional(near, c(1, 0))
  expect_lt(imprecise$admission$dual$residual, 1e-6)
  expect_identical(imprecise$variance$status, "precision_insufficient")
  .covExpect(imprecise$standard_error, sqrt((2/3) * (1/2 + 2^42)))

  # Deliberately erase a component during normalization of an extreme column.
  lossy <- .covFit(matrix(c(2^900, 2^-900, 0, 0), 4), c(0, 0, 1, -1))
  expect_true(any(lossy$diagnostics$normalization_loss > 0))
  lossy_ctx <- .saraRegressionCovariance(lossy)
  expect_identical(lossy_ctx$geometry$reason, "normalization_geometry_loss")
  expect_false(.saraCovarianceFunctional(lossy_ctx, 2^900)$variance$available)

  fit <- context$fit
  fit$diagnostics$response_transform_loss <- 2L
  out <- .saraCovarianceFunctional(.saraRegressionCovariance(fit), 2^-600)
  expect_identical(out$variance$reason, "response_transform_loss")
  expect_false(out$variance$available)
})

test_that("D125 rejects before geometry or reduced cells are allocated", {
  fit <- .covFit(model.matrix(~ x + f * z, .covData()), .covData()$y)
  before <- serialize(fit, NULL)
  context <- .saraRegressionCovariance(fit)
  expect_identical(context$resources$status, "planned")
  blocked <- .saraRegressionCovariance(fit, "normalized",
                                       byte_budget = context$resources$estimated_bytes)
  expect_identical(blocked$status, "resource_limit")
  expect_gt(blocked$resources$components[["cells"]], 0)
  expect_null(blocked$geometry)
  expect_null(blocked$reduced)
  invalid_large <- list(n = .Machine$integer.max, p = .Machine$integer.max,
                        rank = .Machine$integer.max, status = "ok", code = "ok")
  expect_identical(.saraRegressionCovariance(invalid_large)$status, "resource_limit")
  expect_identical(.saraRegressionCovariance(fit, byte_budget = Inf)$code, "invalid_resource_budget")
  expect_identical(serialize(fit, NULL), before)
})

test_that("R03-C.3 energy is consumed with its provenance and validated bound", {
  x <- rep(c(-1, -0.5, 0.25, 1, 1.5, 2), each = 2L)
  offset <- rep(c(0.75, -0.25, 1, -1, 0.5, -0.5), each = 2L)
  X <- cbind(one = 1, x = x, almost_x = x + offset * 2^-19)
  e <- rep(c(1, -1), 6L) * rep(c(0, 2:6), each = 2L) * 2^-19
  y <- 1 + x / 2 + e
  ordinary <- .saraRegressionCovariance(.covFit(X, y))
  expect_false(ordinary$sigma2$available)
  fit <- .saraRegressionFit(X, y, seq_along(y), residual_byte_budget = 32 * 1024^2)
  before <- serialize(fit, NULL)
  ctx <- .saraRegressionCovariance(fit)
  expect_identical(ctx$sigma2$source$rss, "R03-C.3")
  expect_identical(ctx$sigma2$source$sigma2, "R03-C.3")
  expect_false(ctx$sigma2$available)
  expect_identical(ctx$sigma2$reason, "relative_uncertainty")
  reference <- sum(e^2) / 9
  lower <- ctx$sigma2$bounds$lower
  upper <- ctx$sigma2$bounds$upper
  expect_lte(lower$mantissa * 2^lower$exponent, reference)
  expect_gte(upper$mantissa * 2^upper$exponent, reference)
  expect_identical(serialize(fit, NULL), before)
  fit$residual_certificate$sigma2$error_bound <- -1
  expect_identical(.saraRegressionCovariance(fit)$code, "invalid_fit")
})

test_that("F3-A.2-OBS-01 preserves binary64 boundary certification", {

    exponents <- c(-537,-536,-513,-512,-511,-510,-509)

    mantissas <- c(1-2^-20,1,1+2^-20)

    for (e in exponents) {
        for (m in mantissas) {

            X <- matrix(c(1,0),2,1)
            y <- c(0,m*2^e)

            fit <- .saraRegressionFit(X,y,1:2)

            frozen <- serialize(fit,NULL)

            ctx <- .saraRegressionCovariance(fit)

            a <- .saraCovarianceFunctional(ctx,1)

            uncertain <-
                e %in% c(-513,-512) ||
                (e == -511 && m <= 1)

            expect_identical(
                isTRUE(a$variance$available),
                !uncertain
            )

            if (uncertain) {

                expect_identical(
                    a$variance$status,
                    "not_available"
                )

                expect_identical(
                    a$variance$reason,
                    "representation_uncertain"
                )

                expect_identical(
                    a$variance$resolution,
                    "representation_uncertain"
                )

                expect_true(is.na(a$variance$value))
            }

            expect_true(
                isTRUE(a$standard_error$available)
            )

            expect_true(
                abs(a$standard_error$value /
                    abs(y[2])-1) <= 1e-6
            )

            # Compare the enclosure in scaled coordinates
            # without materializing the subnormal variance.
            b <- a$variance$bounds

            ref <- m*m

            lo <- b$lower$mantissa *
                2^(b$lower$exponent-2*e)

            hi <- b$upper$mantissa *
                2^(b$upper$exponent-2*e)

            expect_true(lo <= ref && ref <= hi)

            expect_true(
                max(abs(lo/ref-1),
                    abs(hi/ref-1)) <= 1e-6
            )

            expect_identical(
                serialize(fit,NULL),
                frozen
            )
        }
    }
})
