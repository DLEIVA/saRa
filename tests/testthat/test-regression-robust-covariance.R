.robustSmokeData <- function() {
  set.seed(41245)
  n <- 48L
  x <- rnorm(n)
  z <- 0.6 * x + rnorm(n)
  f <- factor(rep(letters[1:3], length.out = n))
  y <- 1 + x - 0.4 * z + (f == "b") * x + (0.25 + abs(x)) * rnorm(n)
  data.frame(x, z, f, y)
}

.robustSmokeFit <- function(X, y, id = seq_along(y)) .saraRegressionFit(X, y, id)

.robustSmokeReference <- function(X, y, method) {
  # Independent singular vectors of a full-rank reference parametrization.
  dec <- svd(X)
  v <- dec$u %*% sweep(t(dec$v), 1L, dec$d, "/")
  e <- y - drop(dec$u %*% crossprod(dec$u, y))
  h <- rowSums(dec$u^2)
  n <- nrow(X)
  r <- ncol(X)
  omega <- e^2 * switch(method, HC0 = 1, HC1 = n / (n - r),
                         HC2 = 1 / (1 - h), HC3 = 1 / (1 - h)^2,
                         HC4 = 1 / (1 - h)^pmin(4, n * h / r))
  crossprod(v, omega * v)
}

.robustSmokeNumber <- function(part) {
  # Smoke reports only materialize endpoints when the reference is in range.
  part$mantissa * 2^part$exponent
}

.robustSmokeCheck <- function(got, expected, scale = abs(expected), label = "") {
  expect_true(got$available, info = paste(label, got$reason))
  expect_identical(got$status, "ok", info = label)
  record <- getOption("sara.f3b1.metrics")
  err <- abs(got$value - expected)
  if (is.function(record))
    record(label, got$status, got$reason, expected, got$value, scale, err,
           if (scale > 0) err / scale else NA_real_)
  expect_true(isTRUE(err <= 1e-6 * scale), info = label)
  expect_true(isTRUE(.robustSmokeNumber(got$bounds$lower) <= expected), info = label)
  expect_true(isTRUE(.robustSmokeNumber(got$bounds$upper) >= expected), info = label)
}

.robustSmokeMatrix <- function(context, reference, label) {
  reduced <- context$reduced
  expect_identical(reduced$type, "reduced_particular_solution")
  expect_identical(reduced$retained, context$retained)
  expect_identical(dim(reduced$value), dim(reference))
  for (j in seq_len(nrow(reference))) {
    for (i in seq_len(j)) {
      scale <- sqrt(reference[i, i]) * sqrt(reference[j, j])
      # For near-zero covariances the comparison scale comes from the
      # corresponding reference variances. It does not certify a zero.
      target <- if (abs(reference[i, j]) <= 1e-6 * scale) scale else abs(reference[i, j])
      .robustSmokeCheck(reduced$cells[[i, j]], reference[i, j], target,
                        paste(label, i, j))
    }
    .robustSmokeCheck(reduced$standard_error[[j]], sqrt(reference[j, j]),
                      label = paste(label, "SE", j))
  }
}

for (k in 0:4) {
  method <- paste0("HC", k)
  scenario <- paste0("I", 41 + k)
  test_that(paste(scenario, method, "agrees with sandwich and an independent SVD"), {
    d <- .robustSmokeData()
    model <- lm(y ~ x + z, d)
    X <- model.matrix(model)
    fit <- .robustSmokeFit(X, d$y)
    ctx <- .saraRegressionRobustCovariance(fit, method, "original_units")
    expect_true(ctx$availability$available, info = ctx$availability$reason)
    J <- ctx$retained
    expect_identical(ctx$method, method)
    expected <- .robustSmokeReference(X, d$y, method)
    if (requireNamespace("sandwich", quietly = TRUE)) {
      oracle <- sandwich::vcovHC(model, type = method)
      expect_equal(unname(expected), unname(oracle), tolerance = 1e-11)
      expected <- oracle
    }
    .robustSmokeMatrix(ctx, expected[J, J], paste(scenario, method))
  })
}

test_that("I46 heteroscedastic covariance preserves signed bilinear forms", {
  d <- .robustSmokeData()
  X <- model.matrix(~ x + z, d)
  fit <- .robustSmokeFit(X, d$y)
  a <- c(1, -2, 1)
  b <- c(-1, 2, 0)
  for (method in paste0("HC", 0:4)) {
    ref <- .robustSmokeReference(X, d$y, method)
    ctx <- .saraRegressionRobustCovariance(fit, method)
    expect_null(ctx$reduced)
    v <- drop(crossprod(a, ref %*% a))
    covariance <- drop(crossprod(a, ref %*% b))
    expect_lt(covariance, 0)
    out <- .saraRobustCovarianceFunctional(ctx, a)
    .robustSmokeCheck(out$variance, v, label = paste("I46", method))
    .robustSmokeCheck(out$standard_error, sqrt(v), label = paste("I46 SE", method))
    ab <- .saraRobustCovarianceFunctional(ctx, a, b)$covariance
    ba <- .saraRobustCovarianceFunctional(ctx, b, a)$covariance
    .robustSmokeCheck(ab, covariance, label = paste("I46 signed", method))
    expect_identical(ab, ba)
  }
  ctx <- .saraRegressionRobustCovariance(fit, "HC0")
  cov <- .robustSmokeReference(X, d$y, "HC0")
  b <- c(1, -cov[1, 1] / cov[1, 2], 0)
  got <- .saraRobustCovarianceFunctional(ctx, c(1, 0, 0), b)$covariance
  expect_false(got$available)
  expect_identical(got$reason, "sign_unresolved")
  expect_lte(got$bounds$lower$mantissa, 0)
  expect_gte(got$bounds$upper$mantissa, 0)
  record <- getOption("sara.f3b1.metrics")
  if (is.function(record)) {
    a <- c(1, 0, 0)
    scale <- sqrt(cov[1, 1]) * sqrt(drop(crossprod(b, cov %*% b)))
    expected <- drop(crossprod(a, cov %*% b))
    center <- .robustSmokeNumber(got$parts)
    record("I46 near-zero center", got$status, got$reason, expected, center, scale,
           abs(center - expected), abs(center - expected) / scale)
  }
})

test_that("I47 factors and interactions use the same coefficient ordering", {
  d <- .robustSmokeData()
  model <- lm(y ~ f * x + z, d)
  X <- model.matrix(model)
  fit <- .robustSmokeFit(X, d$y)
  a <- c(1, -2, 1, 3, 0, 2, -1)
  for (method in paste0("HC", 0:4)) {
    ref <- if (requireNamespace("sandwich", quietly = TRUE))
      sandwich::vcovHC(model, type = method) else .robustSmokeReference(X, d$y, method)
    ctx <- .saraRegressionRobustCovariance(fit, method)
    got <- .saraRobustCovarianceFunctional(ctx, a)$variance
    .robustSmokeCheck(got, drop(crossprod(a, ref %*% a)), label = paste("I47", method))
  }
})

test_that("I48 no-intercept reduced queries agree in normalized coordinates", {
  d <- .robustSmokeData()
  model <- lm(y ~ 0 + x + z, d)
  X <- model.matrix(model)
  fit <- .robustSmokeFit(X, d$y)
  for (method in paste0("HC", 0:4)) {
    ctx <- .saraRegressionRobustCovariance(fit, method, "normalized")
    ref <- if (requireNamespace("sandwich", quietly = TRUE))
      sandwich::vcovHC(model, type = method) else .robustSmokeReference(X, d$y, method)
    J <- ctx$retained
    scales <- fit$scales$max_abs[J] * fit$scales$l2[J]
    expected <- ref[J, J] * tcrossprod(scales)
    expect_identical(ctx$reduced$coordinates, "normalized")
    .robustSmokeCheck(.saraRobustCovarianceReduced(ctx, c(1, 0), c(0, 1))$covariance,
                      expected[1, 2], label = paste("I48", method))
    .robustSmokeCheck(.saraRobustCovarianceReduced(ctx, c(0, 1))$variance,
                      expected[2, 2], label = paste("I48", method))
  }
})

test_that("I49 rank deficiency uses D63 and effective rank for corrections", {
  d <- .robustSmokeData()
  X <- cbind(one = 1, x = d$x, alias = 2 * d$x, z = d$z)
  fit <- .robustSmokeFit(X, d$y)
  for (method in paste0("HC", 0:4)) {
    ctx <- .saraRegressionRobustCovariance(fit, method, "original_units")
    expect_equal(ctx$rank, 3)
    expect_equal(ctx$df_residual, nrow(X) - ctx$rank)
    expect_identical(dim(ctx$reduced$value), c(3L, 3L))
    ref <- .robustSmokeReference(X[, c(1, 2, 4)], d$y, method)
    got <- .saraRobustCovarianceFunctional(ctx, c(0, 1, 2, 0))
    expect_true(got$admission$estimable)
    .robustSmokeCheck(got$variance, ref[2, 2], label = paste("I49", method))
    alias <- .saraRobustCovarianceFunctional(ctx, c(0, 1, 0, 0))
    expect_identical(alias$variance$status, "not_estimable")
  }
})

test_that("I50 unit leverage blocks HC2-HC4 independently of HC0 and HC1", {
  X <- cbind(1, c(1, rep(0, 5)))
  y <- c(12, 1, 3, 0, -2, 4)
  fit <- .robustSmokeFit(X, y)
  for (method in c("HC0", "HC1")) {
    ctx <- .saraRegressionRobustCovariance(fit, method)
    expected <- sum((y[-1L] - mean(y[-1L]))^2) / 25
    if (method == "HC1")
      expected <- expected * 6 / 4
    .robustSmokeCheck(.saraRobustCovarianceFunctional(ctx, c(1, 0))$variance,
                      expected, label = paste("I50", method))
    expect_identical(ctx$residual$status[1L], "certified_zero")
  }
  for (method in c("HC2", "HC3", "HC4")) {
    ctx <- .saraRegressionRobustCovariance(fit, method)
    expect_identical(ctx$leverage$status[1L], "certified_zero")
    expect_identical(.saraRobustCovarianceFunctional(ctx, c(1, 0))$variance$reason,
                     "unit_leverage")
  }
})

test_that("I51 near-unit leverage uses a positive residual complement or a structured limit", {
  x <- c(1, rep(2^-20, 11))
  y <- c(0, seq_len(11))
  fit <- .robustSmokeFit(matrix(x), y)
  xx <- sum(x^2)
  q <- vapply(seq_along(x), function(i) sum(x[-i]^2) / xx, 0)
  e <- y - x * sum(x * y) / xx
  for (method in c("HC2", "HC3", "HC4")) {
    ctx <- .saraRegressionRobustCovariance(fit, method)
    expect_true(ctx$leverage$source[1L] %in% c("residual_complement_norm",
                                             "disjoint_residual_complement"))
    expect_identical(ctx$leverage$status[1L], "certified_positive")
    exponent <- switch(method, HC2 = 1, HC3 = 2, HC4 = pmin(4, length(x) * (1 - q)))
    expected <- sum((e * x / xx)^2 / q^exponent)
    got <- .saraRobustCovarianceFunctional(ctx, 1)$variance
    .robustSmokeCheck(got, expected, label = paste("I51", method))
  }
  tight <- .saraRegressionRobustCovariance(fit)
  used <- sum(tight$resources$components[names(tight$resources$components) !=
                                           "complement_recovery"])
  limited <- .saraRegressionRobustCovariance(fit, byte_budget = used)
  expect_equal(limited$leverage$recovery_attempts, 0)
  expect_identical(limited$leverage$source[1L], "recovery_budget_exhausted")
})

test_that("I52 scaled residual squares preserve independently representable SE", {
  d <- .robustSmokeData()
  X <- model.matrix(~ x + z, d)
  for (method in paste0("HC", 0:4)) {
    ref <- sqrt(.robustSmokeReference(X, d$y, method)[2, 2])
    for (power in c(-600, 600)) {
      fit <- .robustSmokeFit(X, d$y * 2^power)
      ctx <- .saraRegressionRobustCovariance(fit, method)
      out <- .saraRobustCovarianceFunctional(ctx, c(0, 1, 0))
      expect_identical(out$variance$status, "out_of_range")
      expect_identical(out$variance$reason, if (power < 0) "underflow" else "overflow")
      .robustSmokeCheck(out$standard_error, ref * 2^power,
                        label = paste("I52", method, power))
    }
  }
})

test_that("I53 singular robust covariance retains valid and certified zero forms", {
  X <- cbind(c(1, 1, 1, 0, 0, 0), c(0, 0, 0, 1, 1, 1))
  y <- c(0, 0, 0, 1, 0, -1)
  fit <- .robustSmokeFit(X, y)
  ctx <- .saraRegressionRobustCovariance(fit, "HC3", "original_units")
  a <- .saraRobustCovarianceFunctional(ctx, c(1, 0))$variance
  b <- .saraRobustCovarianceFunctional(ctx, c(0, 1))$variance
  ab <- .saraRobustCovarianceFunctional(ctx, c(1, 0), c(0, 1))$covariance
  expect_identical(a$resolution, "certified_zero")
  expect_identical(ab$resolution, "certified_zero")
  .robustSmokeCheck(b, 1 / 2, label = "I53 positive singular form")
  expect_identical(ctx$invertibility, "not_assessed")
})

test_that("I54 row permutation moves identities and preserves robust forms", {
  d <- .robustSmokeData()
  X <- model.matrix(~ x + z, d)
  ids <- paste0("row-", seq_len(nrow(X)))
  i <- rev(seq_len(nrow(X)))
  fit <- .robustSmokeFit(X, d$y, ids)
  permuted <- .robustSmokeFit(X[i, ], d$y[i], ids[i])
  a <- c(1, -2, 1)
  for (method in paste0("HC", 0:4)) {
    first <- .saraRegressionRobustCovariance(fit, method)
    next_ctx <- .saraRegressionRobustCovariance(permuted, method)
    expect_identical(next_ctx$residual$original_id, ids[i])
    if (method %in% c("HC2", "HC3", "HC4"))
      expect_identical(next_ctx$leverage$original_id, ids[i])
    one <- .saraRobustCovarianceFunctional(first, a)$variance
    two <- .saraRobustCovarianceFunctional(next_ctx, a)$variance
    .robustSmokeCheck(two, one$value, label = paste("I54", method))
  }
})

test_that("I55 response and predictor rescaling preserve original-unit transport", {
  d <- .robustSmokeData()
  X <- model.matrix(~ x + z, d)
  change <- c(1, 2^-200, 2^240)
  fit <- .robustSmokeFit(sweep(X, 2L, change, "*"), d$y * 2^100)
  a <- c(1, -2, 1)
  for (method in paste0("HC", 0:4)) {
    cov <- .robustSmokeReference(X, d$y, method)
    ctx <- .saraRegressionRobustCovariance(fit, method)
    got <- .saraRobustCovarianceFunctional(ctx, a * change)
    expected <- drop(crossprod(a, cov %*% a)) * 2^200
    .robustSmokeCheck(got$variance, expected, label = paste("I55", method))
    .robustSmokeCheck(got$standard_error, sqrt(expected), label = paste("I55 SE", method))
  }
})

test_that("validation, resource admission and fit immutability are explicit", {
  d <- .robustSmokeData()
  fit <- .robustSmokeFit(model.matrix(~ x + z, d), d$y)
  before <- serialize(fit, NULL)
  ctx <- .saraRegressionRobustCovariance(fit)
  expect_identical(ctx$method, "HC3")
  expect_identical(serialize(fit, NULL), before)
  expect_identical(.saraRegressionRobustCovariance(fit, "hc3")$code, "invalid_robust_method")
  expect_identical(.saraRegressionRobustCovariance(fit, reduced = "full")$code,
                   "invalid_covariance_coordinates")
  expect_identical(.saraRegressionRobustCovariance(list())$code, "invalid_fit")
  malformed <- fit
  malformed$residuals <- numeric()
  expect_identical(.saraRegressionRobustCovariance(malformed)$code, "invalid_fit")
  malformed <- fit
  malformed$residual_certificate <- list(residuals = list(original_id = -1L, error_bound = 1))
  expect_identical(.saraRegressionRobustCovariance(malformed)$code, "invalid_fit")
  forged <- fit
  forged$scaled$beta_certificate <- list(mantissa = numeric(fit$p),
                                         exponent = numeric(fit$p), denominator = 1)
  forged$beta_reference[] <- 0
  expect_identical(.saraRegressionRobustCovariance(forged, reduced = "normalized")$code,
                   "invalid_residual_certificate")
  expect_identical(.saraRobustCovarianceFunctional(ctx, c(1, NA, 1))$variance$reason,
                   "invalid_contrast")
  expect_identical(.saraRobustCovarianceFunctional(ctx)$variance$reason, "invalid_contrast")
  expect_identical(.saraRobustCovarianceReduced(NULL, 1)$variance$reason,
                   "invalid_covariance_context")
  expect_identical(.saraRobustCovarianceReduced(ctx, 1)$variance$reason, "invalid_contrast")
  for (budget in list(-1, NA_real_, Inf, 0, 1.5, 2^53)) {
    expect_identical(.saraRegressionRobustCovariance(fit, byte_budget = budget)$code,
                     "invalid_resource_budget")
  }
  expect_identical(.saraRegressionRobustCovariance(fit, byte_budget = 1)$status,
                   "resource_limit")
  expect_identical(serialize(fit, NULL), before)
})

test_that("rank zero and saturation retain only method-defined forms", {
  zero <- .robustSmokeFit(matrix(0, 3, 1), 1:3)
  for (method in paste0("HC", 0:3)) {
    ctx <- .saraRegressionRobustCovariance(zero, method, "normalized")
    expect_identical(dim(ctx$reduced$value), c(0L, 0L))
    expect_identical(.saraRobustCovarianceFunctional(ctx, 0)$variance$resolution,
                     "certified_zero")
    expect_identical(.saraRobustCovarianceFunctional(ctx, 1)$variance$status,
                     "not_estimable")
  }
  expect_identical(.saraRegressionRobustCovariance(zero, "HC4")$availability$reason,
                   "zero_effective_rank")
  saturated <- .robustSmokeFit(diag(2), c(4, -2))
  for (method in paste0("HC", 0:4)) {
    ctx <- .saraRegressionRobustCovariance(saturated, method)
    got <- .saraRobustCovarianceFunctional(ctx, c(1, 0))$variance
    expect_null(ctx$geometry$Q)
    if (method == "HC0") {
      expect_identical(got$resolution, "certified_zero")
    } else {
      expect_identical(got$reason, if (method == "HC1") "no_residual_df" else "unit_leverage")
    }
  }
})


# F3-B.1-OBS-01: permanent posterior recovery
# regressions. Frozen inputs and MPFR-derived
# reference centers; no MPFR runtime dependency.

.robustPosteriorFixtures <- function() {
  readRDS(testthat::test_path(
    "fixtures", "f3-b1-obs01.rds"
  ))
}

test_that("OBS01-P1 posterior recovery restores all audited covariances", {

  fixtures <- .robustPosteriorFixtures()

  expect_equal(
    sum(vapply(
      fixtures,
      function(x) nrow(x$targets),
      0L
    )),
    16
  )

  for (d in fixtures) {

    fit <- .robustSmokeFit(
      d$X,d$y,d$ids
    )

    frozen <- serialize(fit,NULL)

    p <- ncol(d$X)

    for (k in seq_len(nrow(d$targets))) {

      target <- d$targets[k,]

      a <- replace(numeric(p),target$i,1)

      b <- replace(numeric(p),target$j,1)

      ctx <- .saraRegressionRobustCovariance(
        fit,target$method,"original_units"
      )

      expect_true(ctx$availability$available)

      original <- .saraCovarianceResults(
        .saraRobustFormQR(
          ctx,
          .saraRobustAxis(
            ctx,.saraCovarianceAdmit(ctx,a),
            a[ctx$retained]
          ),
          .saraRobustAxis(
            ctx,.saraCovarianceAdmit(ctx,b),
            b[ctx$retained]
          ),
          FALSE
        ),
        FALSE
      )$covariance

      expect_false(original$available)

      expect_identical(
        original$reason,
        "relative_uncertainty"
      )

      got <- .saraRobustCovarianceFunctional(
        ctx,a,b
      )$covariance

      .robustSmokeCheck(
        got,target$reference,
        label=paste(
          "OBS01-P1",target$method,
          target$i,target$j
        )
      )

      expect_gte(
        .robustSmokeNumber(got$bounds$lower),
        .robustSmokeNumber(original$bounds$lower)
      )

      expect_lte(
        .robustSmokeNumber(got$bounds$upper),
        .robustSmokeNumber(original$bounds$upper)
      )

      radius <- (
        .robustSmokeNumber(got$bounds$upper)-
        .robustSmokeNumber(got$bounds$lower)
      )/2

      expect_lte(
        radius/abs(target$reference),
        1e-6
      )

      i <- match(target$i,ctx$retained)

      j <- match(target$j,ctx$retained)

      cell <- ctx$reduced$cells[[i,j]]

      .robustSmokeCheck(
        cell,target$reference
      )

      expect_identical(
        cell,
        ctx$reduced$cells[[j,i]]
      )

      expect_identical(
        serialize(fit,NULL),
        frozen
      )
    }
  }
})

test_that("OBS01-P2 denied recovery preserves the original QR result", {

  fixtures <- .robustPosteriorFixtures()

  for (d in fixtures) {

    fit <- .robustSmokeFit(
      d$X,d$y,d$ids
    )

    p <- ncol(d$X)

    for (k in seq_len(nrow(d$targets))) {

      target <- d$targets[k,]

      a <- replace(numeric(p),target$i,1)

      b <- replace(numeric(p),target$j,1)

      ctx <- .saraRegressionRobustCovariance(
        fit,target$method
      )

      ctx$resources$byte_budget <-
        ctx$resources$estimated_bytes

      ctx$resources$posterior <-
        .saraRobustPosteriorReservation(ctx)

      expect_identical(
        ctx$resources$posterior$status,
        "disabled"
      )

      left <- .saraRobustAxis(
        ctx,.saraCovarianceAdmit(ctx,a),
        a[ctx$retained]
      )

      right <- .saraRobustAxis(
        ctx,.saraCovarianceAdmit(ctx,b),
        b[ctx$retained]
      )

      original <- .saraCovarianceResults(
        .saraRobustFormQR(
          ctx,left,right,FALSE
        ),
        FALSE
      )$covariance

      frozen <- serialize(ctx,NULL)

      got <- .saraRobustCovarianceFunctional(
        ctx,a,b
      )$covariance

      expect_identical(got,original)

      expect_false(got$available)

      expect_identical(
        serialize(ctx,NULL),
        frozen
      )
    }
  }
})

test_that("OBS01-P3 arithmetic and resource boundaries are conservative", {

  tiny <- 2^-1074

  expect_gte(
    .saraPosteriorUpperProduct(tiny,0.5),
    tiny
  )

  expect_gte(
    .saraPosteriorUpperProduct(
      2^-1023,0.75
    ),
    2^-1023*0.75
  )

  expect_error(
    .saraPosteriorUpperProduct(
      .Machine$double.xmax,2
    )
  )

  expect_gte(
    .saraPosteriorPositiveSum(
      rep(tiny,8)
    ),
    8*tiny
  )

  expect_true(
    is.infinite(
      .saraPosteriorPositiveSum(
        rep(.Machine$double.xmax,2)
      )
    )
  )

  ctx <- list(
    n=64L,
    rank=4L,
    fit=list(p=4L),
    availability=list(available=TRUE),
    geometry=list(
      method="verified_retained_qr"
    ),
    resources=list(
      byte_budget=2^30,
      estimated_bytes=65536
    )
  )

  unit <- .saraRobustPosteriorUnit(ctx)

  for (matrix_requested in c(FALSE,TRUE)) {

    attempts <- if (matrix_requested) 6 else 1

    limit <- ctx$resources$estimated_bytes+
      unit$workspace+
      attempts*32*unit$operations

    for (offset in c(-1,0,1)) {

      candidate <- ctx

      candidate$resources$byte_budget <-
        limit+offset

      R <- .saraRobustPosteriorReservation(
        candidate,matrix_requested
      )

      expect_identical(
        R$status,
        if (offset<0) "disabled" else "planned"
      )

      expect_equal(R$attempts,attempts)

      expect_lte(
        R$estimated_total,
        candidate$resources$byte_budget
      )
    }
  }

  expect_null(
    .saraPosteriorIntersection(
      .saraFitMeasurePoint(1),
      .saraFitMeasurePoint(2)
    )
  )
})

test_that("OBS01-P4 posterior recovery preserves structural restrictions", {

  d <- .robustSmokeData()

  X <- model.matrix(~x+z,d)

  fit <- .robustSmokeFit(X,d$y)

  ctx <- .saraRegressionRobustCovariance(
    fit,"HC3","normalized"
  )

  expect_identical(
    ctx$resources$posterior_matrix$status,
    "disabled"
  )

  expect_identical(
    ctx$resources$posterior_matrix$reason,
    "normalized_coordinates"
  )

  zero <- .saraRobustCovarianceFunctional(
    ctx,c(0,0,0),c(1,0,0)
  )$covariance

  expect_identical(
    zero$resolution,
    "certified_zero"
  )

  a <- c(1,0,0)

  v <- .saraRobustCovarianceFunctional(
    ctx,a
  )$variance

  same <- .saraRobustCovarianceFunctional(
    ctx,a,a
  )$covariance

  expect_identical(v,same)

  deficient <- .robustSmokeFit(
    cbind(X,X[,2]),d$y
  )

  rctx <- .saraRegressionRobustCovariance(
    deficient,"HC3"
  )

  expect_identical(
    rctx$resources$posterior$status,
    "disabled"
  )

  rejected <- .saraRobustCovarianceFunctional(
    rctx,c(0,1,0,0)
  )$variance

  expect_identical(
    rejected$status,
    "not_estimable"
  )

  saturated <- .robustSmokeFit(
    diag(2),c(4,-2)
  )

  for (method in paste0("HC",0:4)) {

    sctx <- .saraRegressionRobustCovariance(
      saturated,method
    )

    expect_identical(
      sctx$resources$posterior$status,
      "disabled"
    )
  }
})


# F3-C.1-C3-B4:
# post-execution complement recovery accounting.

testthat::test_that(
  "robust complement accounting charges only completed work",
  {

    make_context <- function(attempts) {

      n <- 100
      r <- 3
      limit <- 10
      unit <- 8*n*(r+8)
      fixed <- 65536
      reserved <- limit*unit

      list(
        n=n,
        rank=r,
        method="HC3",
        resources=list(
          byte_budget=128*1024^2,
          estimated_bytes=fixed+reserved,
          recovery_limit=limit,
          components=c(
            fixed=fixed,
            complement_recovery=reserved
          )
        ),
        leverage=list(
          recovery_attempts=attempts
        )
      )
    }

    for (attempts in c(0,1,5,10)) {

      ctx <- make_context(attempts)
      before <- serialize(ctx,NULL)

      ans <- .saraRobustReconcileResources(ctx)

      testthat::expect_identical(ans$status,"ok")

      testthat::expect_equal(
        ans$actual_work,
        attempts*8800
      )

      testthat::expect_equal(
        ans$released_work,
        (10-attempts)*8800
      )

      testthat::expect_equal(
        ans$estimated_bytes,
        65536+attempts*8800
      )

      testthat::expect_equal(
        ans$estimated_bytes+ans$released_work,
        ctx$resources$estimated_bytes
      )

      testthat::expect_identical(
        serialize(ctx,NULL),before
      )
    }

    for (attempts in list(
      -1,11,1.5,Inf,NA_real_,numeric(),
      c(1,2),"2"
    )) {

      ans <- .saraRobustReconcileResources(
        make_context(attempts)
      )

      testthat::expect_identical(
        ans$status,"invalid"
      )
    }
  }
)


testthat::test_that(
  "posterior robust recovery retains bounded admission",
  {

    for (n in c(512,513,2000,2001)) {

      for (r in c(3,16,17)) {

        ctx <- list(
          n=n,
          rank=r,
          fit=list(p=r),
          availability=list(available=TRUE),
          geometry=list(
            method="verified_retained_qr"
          )
        )

        unit <- .saraRobustPosteriorUnit(ctx)

        admitted <- n<=2000 && r<=16

        testthat::expect_identical(
          !is.null(unit),admitted
        )

        if (!admitted)
          next

        ctx$resources <- list(
          estimated_bytes=65536,
          byte_budget=65536+unit$allowance
        )

        plan <- .saraRobustPosteriorReservation(ctx)

        testthat::expect_identical(
          plan$status,"planned"
        )

        testthat::expect_equal(
          plan$estimated_total,
          ctx$resources$byte_budget
        )

        ctx$resources$byte_budget <-
          ctx$resources$byte_budget-1

        plan <- .saraRobustPosteriorReservation(ctx)

        testthat::expect_identical(
          plan$reason,
          "posterior_budget_exceeded"
        )

        ctx$fit$p <- r+1

        testthat::expect_null(
          .saraRobustPosteriorUnit(ctx)
        )
      }
    }
  }
)


testthat::test_that(
  "productive robust accounting preserves actual leverage work",
  {

    n <- 24L
    i <- seq_len(n)

    X <- cbind(
      1,
      c(1,2^-25*sin(i[-1]))
    )

    y <- sin(i*1.7)+cos(i*0.3)

    fit <- .saraRegressionFit(
      X,y,paste0("row-",i)
    )

    before <- serialize(fit,NULL)

    for (method in c("HC2","HC3","HC4")) {

      ctx <- .saraRegressionRobustCovariance(
        fit,method,"none"
      )

      testthat::expect_identical(ctx$status,"ok")

      a <- ctx$resources$complement_accounting
      initial <- ctx$resources$initial_reservation

      testthat::expect_identical(a$status,"ok")

      testthat::expect_gt(
        ctx$leverage$recovery_attempts,0
      )

      testthat::expect_equal(
        a$actual_attempts,
        ctx$leverage$recovery_attempts
      )

      testthat::expect_equal(
        a$actual_work,
        a$actual_attempts*a$unit
      )

      testthat::expect_equal(
        ctx$resources$estimated_bytes,
        a$estimated_bytes
      )

      testthat::expect_equal(
        sum(ctx$resources$components),
        a$estimated_bytes
      )

      testthat::expect_equal(
        a$estimated_bytes+a$released_work,
        initial$estimated_bytes
      )

      testthat::expect_equal(
        ctx$resources$recovery_limit,
        initial$recovery_limit
      )

      testthat::expect_identical(
        serialize(fit,NULL),before
      )
    }
  }
)


testthat::test_that(
  "large ordinary robust cross covariance is certified",
  {

    n <- 1500L
    i <- seq_len(n)

    x <- seq(-1,1,length.out=n)
    z <- sin(i*1.7)

    X <- cbind(1,x,x+z/8)

    y <- drop(
      X %*% (seq_len(ncol(X))/ncol(X))
    )+(0.25+abs(x))*cos(i*2.3)

    fit <- .saraRegressionFit(
      X,y,paste0("row-",i)
    )

    before <- serialize(fit,NULL)

    a <- X[1,]
    b <- X[as.integer(n/2),]

    # Independent QR influence reference.
    qrx <- qr(X)
    Q <- qr.Q(qrx)
    R <- qr.R(qrx)

    influence <- backsolve(R,t(Q))
    influence <- influence[
      order(qrx$pivot),,
      drop=FALSE
    ]

    e <- qr.resid(qrx,y)
    h <- rowSums(Q^2)

    for (method in paste0("HC",0:4)) {

      omega <- switch(
        method,
        HC0=e^2,
        HC1=e^2*n/(n-ncol(X)),
        HC2=e^2/(1-h),
        HC3=e^2/(1-h)^2,
        HC4=e^2/(1-h)^pmin(
          4,n*h/ncol(X)
        )
      )

      V <- tcrossprod(
        sweep(
          influence,2,sqrt(omega),"*"
        )
      )

      ref <- drop(a %*% V %*% b)

      ctx <- .saraRegressionRobustCovariance(
        fit,method,"none"
      )

      mag <- .saraRobustCovarianceFunctional(
        ctx,a,b
      )$covariance

      testthat::expect_true(mag$available)

      if (isTRUE(mag$available)) {

        testthat::expect_lt(
          abs((mag$value-ref)/ref),
          1e-6
        )
      }

      testthat::expect_lte(
        ctx$resources$posterior$estimated_total,
        128*1024^2
      )

      testthat::expect_identical(
        serialize(fit,NULL),before
      )
    }
  }
)
