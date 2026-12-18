.fitMeasuresFixture <- function() {
  set.seed(20261218)
  n <- 120L
  d <- data.frame(id = 1000L + seq_len(n), x = rnorm(n), z = rnorm(n),
                  f = factor(rep(c("A", "B", "C"), length.out = n)))
  d$y <- 2 + 0.6 * d$x - 0.35 * d$z + 0.4 * (d$f == "B") -
    0.2 * (d$f == "C") + rnorm(n, sd = 0.5 + abs(d$x) / 3)
  d
}

.fitMeasuresExpect <- function(actual, expected, tolerance = 1e-8, scale = abs(expected)) {
  expect_true(actual$available)
  expect_identical(actual$status, "ok")
  expect_lte(abs(actual$value - expected), tolerance * scale)
}

.fitMeasuresCore <- function(X, y, intercept, original_id = seq_along(y)) {
  fit <- .saraRegressionFit(X, y, original_id)
  before <- serialize(fit, NULL)
  output <- .saraRegressionFitMeasures(fit, intercept)
  expect_identical(output$status, "ok")
  expect_identical(serialize(fit, NULL), before)
  output
}

test_that("I01–I04 and I08 agree with independent OLS references", {
  d <- .fitMeasuresFixture()
  d$duplicate <- d$x
  for (formula in list(y ~ x, y ~ x + z, y ~ 0 + x + z, y ~ x + z + f + duplicate)) {
    m <- lm(formula, d)
    s <- summary(m)
    intercept <- as.logical(attr(terms(m), "intercept"))
    X <- model.matrix(m)
    if (intercept)
      colnames(X)[1L] <- "unnamed-by-convention"
    else
      colnames(X)[1L] <- "(Intercept)"
    output <- .fitMeasuresCore(X, d$y, intercept, d$id)
    a <- output$measures
    expect_identical(output$tss_convention, if (intercept) "centered" else "uncentered")
    expect_equal(a$n$value, nobs(m))
    expect_equal(a$rank$value, m$rank)
    expect_equal(a$df_residual$value, df.residual(m))
    expect_equal(a$df_total$value, nobs(m) - intercept)
    expect_equal(a$df_model$value, unname(s$fstatistic["numdf"]))
    .fitMeasuresExpect(a$tss, sum((d$y - if (intercept) mean(d$y) else 0)^2))
    .fitMeasuresExpect(a$r, sqrt(s$r.squared), scale = 1)
    .fitMeasuresExpect(a$r_squared, s$r.squared, scale = 1)
    .fitMeasuresExpect(a$adjusted_r_squared, s$adj.r.squared, scale = 1)
    .fitMeasuresExpect(a$rmse, s$sigma)
    .fitMeasuresExpect(a$log_likelihood, as.double(logLik(m)))
    expect_equal(a$parameters$value, attr(logLik(m), "df"))
    .fitMeasuresExpect(a$aic, AIC(m))
    .fitMeasuresExpect(a$bic, BIC(m))
    null <- if (intercept) lm(y ~ 1, d) else lm(y ~ 0, d)
    an <- anova(null, m)
    .fitMeasuresExpect(a$f, an[["F"]][2L], 1e-5)
    .fitMeasuresExpect(a$f, unname(s$fstatistic["value"]), 1e-5)
    .fitMeasuresExpect(a$p, an[["Pr(>F)"]][2L], 1e-5)
    expect_identical(output$comparison$nesting_status, "exact")
    expect_true(output$comparison$hierarchical_numerator_eligible)
    expect_true(output$comparison$residual_denominator_available)
  }
})

test_that("I04 consumes the transferred F2 factor model without altering its sample", {
  fixture <- new.env()
  sys.source(testthat::test_path("fixtures", "regression-spec", "model-fixture.R"), fixture)
  d <- data.frame(Y = c(2, 4, NA, 7, 11, 6, 8, 3, 10),
                  X = c(1, 2, 3, 2, 4, 1, 3, 3, 4),
                  F = factor(rep(c("a", "b", "b"), 3)))
  ids <- c(19:12, 21)
  sampled <- .saraRegressionBuilderPrepareSample(
    fixture$model, fixture$bindings, d, ids, c(rep(TRUE, 8), FALSE), 1e8)
  stable <- .saraRegressionBuilderStabilizeSample(sampled, 1e8)
  built <- .saraRegressionBuilderTransfer(stable, 1e8)
  expect_identical(built$status, "transfer_prepared")
  model <- built$models[["4"]]
  context <- .saraRegressionBuilderFitContext(model, 1e8)
  fit <- unserialize(context$snapshot)$fit
  before <- serialize(fit, NULL)
  out <- .saraRegressionFitMeasures(fit, model = model)
  ref <- lm(Y ~ X * F, d[c(1:2, 4:8), ])
  expect_identical(out$status, "ok")
  expect_identical(out$tss_convention, "centered")
  expect_identical(fit$original_id, ids[c(1:2, 4:8)])
  expect_identical(fit$y, d$Y[c(1:2, 4:8)])
  expect_equal(out$measures$n$value, nobs(ref))
  expect_equal(out$measures$rank$value, ref$rank)
  .fitMeasuresExpect(out$measures$adjusted_r_squared, summary(ref)$adj.r.squared, scale = 1)
  expect_identical(serialize(fit, NULL), before)

  wrong <- model
  wrong$original_id <- rev(wrong$original_id)
  expect_identical(.saraRegressionFitMeasures(fit, model = wrong)$code, "incompatible_model_metadata")
  wrong <- model
  wrong$y[1L] <- 100
  expect_identical(.saraRegressionFitMeasures(fit, model = wrong)$code, "incompatible_model_metadata")
  wrong <- model
  wrong$X[1L, fit$retained[1L]] <- 100
  expect_identical(.saraRegressionFitMeasures(fit, model = wrong)$code, "incompatible_model_metadata")
  wrong <- model
  wrong$intercept <- FALSE
  expect_identical(.saraRegressionFitMeasures(fit, model = wrong)$code, "invalid_intercept_structure")
  wrong <- fit
  wrong$residual_certificate <- list(rss = list(error_bound = -1))
  expect_identical(.saraRegressionFitMeasures(wrong, TRUE)$code, "invalid_fit")
  expect_identical(.saraRegressionFitMeasures(fit, FALSE, model)$code, "incompatible_model_metadata")
  expect_identical(.saraRegressionFitMeasures(fit)$code, "invalid_intercept_declaration")
  expect_identical(.saraRegressionFitMeasures(fit, TRUE, byte_budget = 1)$status, "resource_limit")
})

test_that("I05–I07 distinguish the intercept-only, zero-rank and constant-response cases", {
  y <- c(1, 2, 3, 4)
  intercept <- .fitMeasuresCore(matrix(1, 4, 1), y, TRUE)$measures
  .fitMeasuresExpect(intercept$tss, 5)
  .fitMeasuresExpect(intercept$rmse, sqrt(5 / 3))
  expect_equal(intercept$r_squared$value, 0)
  expect_equal(intercept$adjusted_r_squared$value, 0)
  expect_identical(intercept$f$reason, "no_positive_rank_increment")
  expect_false(intercept$f$available)

  fit <- .saraRegressionFit(matrix(0, 4, 2), y, seq_along(y))
  output <- .saraRegressionFitMeasures(fit, FALSE)
  a <- output$measures
  expect_true(output$diagnostics$rank_zero)
  expect_equal(fit$fitted, rep(0, 4))
  expect_identical(fit$residuals, y)
  expect_equal(a$rank$value, 0)
  expect_equal(a$df_residual$value, 4)
  .fitMeasuresExpect(a$tss, 30)
  .fitMeasuresExpect(a$rmse, sqrt(30 / 4))
  expect_identical(a$r_squared$resolution, "certified_zero")
  expect_identical(a$f$reason, "no_positive_rank_increment")
  expect_identical(.saraRegressionFitMeasures(fit, TRUE)$code, "invalid_intercept_structure")
  a <- .fitMeasuresCore(cbind(intercept = 1, x = y), rep(3, 4), TRUE)$measures
  expect_identical(a$tss$resolution, "certified_zero")
  expect_identical(a$r_squared$reason, "zero_tss")
  expect_identical(a$rmse$resolution, "certified_zero")
  expect_identical(a$log_likelihood$status, "degenerate")

  a <- .fitMeasuresCore(matrix(c(1, 0, 0, 0)), rep(3, 4), FALSE)$measures
  .fitMeasuresExpect(a$tss, 36)
  .fitMeasuresExpect(a$r_squared, 0.25)

  empty <- .saraRegressionFit(matrix(numeric(), 0, 1), numeric(), integer())
  out <- .saraRegressionFitMeasures(empty, TRUE)
  expect_identical(out$status, "no_fit")
  expect_equal(out$measures$n$value, 0)
  expect_identical(out$measures$tss$reason, "empty_sample")
  expect_false(out$measures$tss$available)
})

test_that("I09 separates certified perfection, almost perfect fits, and saturation", {
  x <- rep(c(-1, 1), each = 32L)
  e <- rep(c(-1, 1), 32L)
  X <- cbind(one = 1, x = x)
  perfect <- .fitMeasuresCore(X, x, TRUE)
  expect_true(perfect$diagnostics$residual_zero)
  expect_false(perfect$diagnostics$saturated)
  expect_identical(perfect$measures$rmse$resolution, "certified_zero")
  expect_identical(perfect$measures$f$reason, "zero_rss")
  for (field in c("log_likelihood", "aic", "bic"))
    expect_identical(perfect$measures[[field]]$reason, "zero_rss")

  near <- .fitMeasuresCore(X, x + e * 2^-44, TRUE)
  expect_false(near$diagnostics$residual_zero)
  expect_true(near$diagnostics$practically_perfect)
  .fitMeasuresExpect(near$measures$rmse, 2^-44 * sqrt(64 / 62))
  expect_true(near$measures$log_likelihood$available)
  expect_true(near$measures$f$available)
  expect_identical(near$measures$p$reason, "underflow")
  expect_true(near$measures$log_p$available)
  expect_lt(near$measures$log_p$value, -745)

  saturated <- .fitMeasuresCore(cbind(one = 1, x = 1:2), c(5, 6), TRUE)
  expect_true(saturated$diagnostics$saturated)
  expect_equal(saturated$measures$r_squared$value, 1)
  for (field in c("adjusted_r_squared", "rmse", "f"))
    expect_identical(saturated$measures[[field]]$reason, "no_residual_df")

  gain_zero <- .fitMeasuresCore(X, e, TRUE)
  expect_identical(gain_zero$measures$r_squared$resolution, "certified_zero")
  expect_identical(gain_zero$measures$f$resolution, "certified_zero")
  expect_equal(gain_zero$measures$p$value, 1)
  .fitMeasuresExpect(gain_zero$measures$adjusted_r_squared, -1 / 62)

  weak <- .fitMeasuresCore(X, e + x * 2^-40, TRUE)
  .fitMeasuresExpect(weak$measures$r_squared, 2^-80)
  .fitMeasuresExpect(weak$measures$r, 2^-40)
  .fitMeasuresExpect(weak$measures$f, 62 * 2^-80, 1e-5)
})

test_that("I09 preserves D65 eligibility when the declared intercept is discarded", {
  set.seed(100)
  for (i in 1:3) {
    X <- cbind(one = 1, nearly = 1 + rnorm(8) * 1e-9, x = rnorm(8))
    y <- rnorm(8)
  }
  fit <- .saraRegressionFit(X, y, seq_along(y))
  expect_false(1L %in% fit$retained)
  model <- list(X = X, y = y, original_id = fit$original_id,
                column_ids = colnames(X), intercept = TRUE)
  output <- .saraRegressionFitMeasures(fit, model = model)
  expect_identical(output$status, "ok")
  expect_true(output$comparison$nested)
  expect_identical(output$comparison$code, "approximate_nesting")
  expect_false(output$comparison$hierarchical_numerator_eligible)
  expect_false(output$measures$f$available)

  model$y <- 1 + rep(c(-1, 1), 4) * 2^-40
  fit <- .saraRegressionFit(X, model$y, model$original_id)
  output <- .saraRegressionFitMeasures(fit, model = model)
  expect_lt(output$measures$r_squared$value, 0)
  expect_identical(output$measures$r$reason, "negative_r_squared")
  expect_false(output$measures$f$available)

  output <- .saraRegressionFitMeasures(
    .saraRegressionFit(X, X[, 2L], seq_along(y)), model = within(model, y <- X[, 2L]))
  expect_true(output$diagnostics$residual_zero)
})

test_that("I09 preserves ordinary RSS rejection and consumes only accredited R03 recovery", {
  x <- rep(c(-1, -0.5, 0.25, 1, 1.5, 2), each = 2L)
  offset <- rep(c(0.75, -0.25, 1, -1, 0.5, -0.5), each = 2L)
  X <- cbind(one = 1, x = x, almost_x = x + offset * 2^-19)
  e <- rep(c(1, -1), 6L) * rep(c(0, 2:6), each = 2L) * 2^-19
  y <- 1 + x / 2 + e
  ids <- seq_along(y)
  ordinary <- .saraRegressionFit(X, y, ids)
  a <- .saraRegressionFitMeasures(ordinary, TRUE)
  expect_identical(a$residual_energy$status, "precision_insufficient")
  expect_false(a$measures$rmse$available)
  expect_false(a$measures$log_likelihood$available)
  recovered <- .saraRegressionFit(X, y, ids, residual_byte_budget = 32 * 1024^2)
  before <- serialize(recovered, NULL)
  b <- .saraRegressionFitMeasures(recovered, TRUE)
  expect_identical(b$residual_energy$source, "R03-C.3")
  expect_lte(abs(b$measures$rmse$value / sqrt(sum(e^2) / 9) - 1), 1e-7)
  expect_true(b$measures$log_likelihood$available)
  expect_identical(b$comparison, a$comparison)
  expect_false(b$measures$f$available)
  expect_identical(serialize(recovered, NULL), before)
})

test_that("I10 retains ratios, root and log likelihood for extreme energies", {
  skip_if_not_installed("Rmpfr")
  x <- rep(c(-1, 1), each = 4)
  e <- rep(c(-1, 1), 4)
  X <- cbind(one = 1, x = x)
  mp_reference <- function(y, bits) {
    y <- Rmpfr::mpfr(y, bits)
    fitted <- sum(y) / 8 + x * sum(y * x) / 8
    rss <- sum((y - fitted)^2)
    tss <- sum((y - sum(y) / 8)^2)
    ll <- -4 * (log(2 * Rmpfr::Const("pi", bits)) + 1 + log(rss / 8))
    list(tss = tss, r = sqrt(1 - rss / tss), r_squared = 1 - rss / tss,
         adjusted_r_squared = 1 - (rss / 6) / (tss / 7),
         rmse = sqrt(rss / 6), log_likelihood = ll,
         aic = -2 * ll + 6, bic = -2 * ll + 3 * log(Rmpfr::mpfr(8, bits)))
  }
  for (power in c(-900, -550, 511, 512, 900)) {
    y <- (x + e) * 2^power
    output <- .fitMeasuresCore(X, y, TRUE)
    a <- output$measures
    coarse <- mp_reference(y, 256)
    fine <- mp_reference(y, 512)
    expect_identical(vapply(coarse, as.double, 0), vapply(fine, as.double, 0))
    reason <- if (power < 0) "underflow" else "overflow"
    expect_identical(output$residual_energy$status, "out_of_range")
    expect_identical(output$residual_energy$reason, reason)
    expect_identical(a$tss$reason, reason)
    expect_false(output$diagnostics$residual_zero)
    for (field in names(fine)) {
      if (field != "tss")
        .fitMeasuresExpect(a[[field]], as.double(fine[[field]]))
      bounds <- a[[field]]$bounds
      mp_part <- function(p) Rmpfr::mpfr(p$mantissa, 512) * Rmpfr::mpfr(2, 512)^p$exponent
      expect_true(mp_part(bounds$lower) <= fine[[field]])
      expect_true(mp_part(bounds$upper) >= fine[[field]])
    }
    .fitMeasuresExpect(a$f, 6, 1e-5)
    .fitMeasuresExpect(
      a$p, pf(6, 1, 6, lower.tail = FALSE), 1e-5
    )
    .fitMeasuresExpect(
      a$log_p,
      pf(6, 1, 6, lower.tail = FALSE, log.p = TRUE),
      1e-5
    )
    expect_identical(
      output$comparison$f3_inference_authorization,
      "N11_scaled_ratio"
    )
  }

  # D65 admits F when gain and residual variance both materialize,
  # even though TSS itself overflows.
  output <- .fitMeasuresCore(X, (x + e) * 2^510, TRUE)
  expect_identical(output$measures$tss$reason, "overflow")
  .fitMeasuresExpect(output$measures$f, 6, 1e-5)

  y <- 2^1000 * (1 + e * 2^-52)
  output <- .fitMeasuresCore(matrix(1, 8, 1), y, TRUE)
  expect_equal(output$measures$tss$bounds$center$exponent, 1899)
  expect_equal(output$measures$tss$bounds$center$mantissa, 1)

  # The smallest subnormal residual survives a fit with a huge fitted
  # value. Its square is absent as a double, but RMSE is representable.
  smallest <- 2^-1074
  output <- .fitMeasuresCore(matrix(c(1, 0), 2), c(2^1022, smallest), FALSE)
  expect_identical(output$residual_energy$reason, "underflow")
  expect_identical(output$measures$rmse$value, smallest)
  expect_equal(output$measures$r_squared$value, 1)
  expect_true(output$measures$log_likelihood$available)
  expect_false(output$diagnostics$residual_zero)
})

test_that("N11 recovers scale-invariant global inference", {

  for (n in c(16L,64L,256L)) {
    for (intercept in c(TRUE,FALSE)) {
      for (power in c(-600,-400,0,400,600)) {
        for (sign in c(-1,1)) {

          x <- rep(c(-1,-1,1,1),n/4)
          e <- rep(c(-1,1,-1,1),n/4)

          X <- if(intercept)
            cbind(one=1,x=x)
          else matrix(x,ncol=1)

          y <- sign*(2*x+e+if(intercept) 3 else 0)*2^power

          out <- .fitMeasuresCore(X,y,intercept)
          a <- out$measures

          df <- n-ncol(X)
          Fref <- 4*df
          pref <- pf(Fref,1,df,lower.tail=FALSE)

          .fitMeasuresExpect(a$f,Fref,1e-5)
          .fitMeasuresExpect(a$p,pref,1e-5)
          .fitMeasuresExpect(a$log_p,log(pref),1e-5)

          expected <- if(abs(power)==600)
            "N11_scaled_ratio" else "D65_original"

          expect_identical(
            out$comparison$f3_inference_authorization,
            expected
          )

          expect_identical(
            out$comparison$hierarchical_numerator_eligible,
            abs(power)!=600
          )

          expect_identical(
            out$comparison$residual_denominator_available,
            abs(power)!=600
          )
        }
      }
    }
  }
})

test_that("N11 rejects invalid scaled certificates", {

  x <- rep(c(-1,-1,1,1),4)
  e <- rep(c(-1,1,-1,1),4)
  X <- cbind(one=1,x=x)

  for(power in c(-600,600)) {

    fit <- .saraRegressionFit(
      X,(3+2*x+e)*2^power,seq_along(x)
    )

    out <- .saraRegressionFitMeasures(fit,TRUE)
    cmp <- out$comparison
    rss <- .saraFitMeasureRss(fit)$interval

    eligible <- function(c=cmp,r=rss,f=fit,q=1L)
      .saraFitMeasureScaledEligible(c,f,r,q)

    expect_true(eligible())

    bad <- cmp
    bad$nesting_status <- "approximate"
    expect_false(eligible(c=bad))

    bad <- cmp
    bad$nested <- FALSE
    expect_false(eligible(c=bad))

    bad <- cmp
    bad$geometry_resolution <- "precision_insufficient"
    expect_false(eligible(c=bad))

    bad <- cmp
    bad$rss_resolution["full"] <- "precision_insufficient"
    expect_false(eligible(c=bad))

    bad <- cmp
    bad$rss_arithmetic_status <- "incompatible"
    expect_false(eligible(c=bad))

    bad <- cmp
    bad$correction_relevance <- "unresolved"
    expect_false(eligible(c=bad))

    bad <- cmp
    bad$fit_losses$full$response_transform_loss <- 1L
    expect_false(eligible(c=bad))

    bad <- cmp
    bad$delta_reason <- "precision_insufficient"
    expect_false(eligible(c=bad))

    bad <- cmp
    bad$residual_variance_availability$reason <-
      "precision_insufficient"
    expect_false(eligible(c=bad))

    bad <- cmp
    bad$geometry_bounds$lower$mantissa <- -1
    expect_false(eligible(c=bad))

    bad <- cmp
    bad$df_residual <- 0L
    expect_false(eligible(c=bad))

    bad <- rss
    bad$lower$mantissa <- 0
    expect_false(eligible(r=bad))

    bad <- rss
    bad$lower$mantissa <- -1
    expect_false(eligible(r=bad))

    bad <- rss
    bad$lower <- .saraOlsParts(
      rss$center$mantissa,
      rss$center$exponent+1
    )
    expect_false(eligible(r=bad))

    bad <- rss
    bad$upper <- .saraOlsParts(
      rss$center$mantissa,
      rss$center$exponent-1
    )
    expect_false(eligible(r=bad))

    expect_false(eligible(r=NULL))
    expect_false(eligible(q=0L))

    badfit <- fit
    badfit$inference_basis$practically_perfect <- TRUE
    expect_false(eligible(f=badfit))
  }
})


test_that("N11 recovers overflow with available residual variance", {

  x <- rep(c(-1,1),each=4)
  e <- rep(c(-1,1),4)

  X <- cbind(one=1,x=x)
  y <- (x+e)*2^511

  fit <- .saraRegressionFit(X,y,seq_along(y))
  frozen <- serialize(fit,NULL)

  expect_identical(
    fit$inference_basis$status,"available"
  )

  expect_true(is.finite(fit$sigma2))
  expect_true(fit$sigma2>0)

  out <- .saraRegressionFitMeasures(fit,TRUE)
  cmp <- out$comparison

  expect_false(cmp$hierarchical_numerator_eligible)
  expect_true(cmp$residual_denominator_available)

  expect_identical(
    cmp$f3_inference_authorization,
    "N11_scaled_ratio"
  )

  .fitMeasuresExpect(out$measures$f,6,1e-5)

  .fitMeasuresExpect(
    out$measures$p,
    pf(6,1,6,lower.tail=FALSE),
    1e-5
  )

  .fitMeasuresExpect(
    out$measures$log_p,
    pf(6,1,6,lower.tail=FALSE,log.p=TRUE),
    1e-5
  )

  expect_identical(serialize(fit,NULL),frozen)
})
