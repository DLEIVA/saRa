.infFit <- function(X, y, ...) .saraRegressionFit(X, y, seq_along(y), ...)

.infReference <- function() {
  set.seed(2026121803)
  x <- rnorm(46)
  z <- 0.4 * x + rnorm(46)
  y <- 2 + 0.85 * x - 0.62 * z + rnorm(46)
  lm(y ~ x + z)
}

.infExpect <- function(actual, expected, tolerance = 1e-6) {
  expect_true(actual$available)
  expect_lte(abs(actual$value - expected), tolerance * abs(expected))
  expect_lte(actual$bounds$lower$mantissa * 2^actual$bounds$lower$exponent, expected)
  expect_gte(actual$bounds$upper$mantissa * 2^actual$bounds$upper$exponent, expected)
}

.infMpPart <- function(part, bits) Rmpfr::mpfr(part$mantissa, bits) *
  Rmpfr::mpfr(2, bits)^part$exponent

.infMpEnclosed <- function(record, oracle, bits) {
  expect_true(.infMpPart(record$bounds$lower, bits) <= oracle)
  expect_true(.infMpPart(record$bounds$upper, bits) >= oracle)
}

test_that("I21 ordinary individual inference and states match summary.lm", {
  m <- .infReference()
  fit <- .infFit(model.matrix(m), model.response(model.frame(m)))
  snapshot <- serialize(fit, NULL)
  coefficients <- summary(m)$coefficients
  for (j in seq_len(fit$p)) {
    out <- .saraRegressionCoefficient(fit, j)
    expect_identical(out$status, "ok")
    expect_true(out$estimable)
    expect_identical(out$df_residual, df.residual(m))
    .infExpect(out$estimate, coefficients[j, 1])
    .infExpect(out$variance, coefficients[j, 2]^2)
    .infExpect(out$standard_error, coefficients[j, 2])
    .infExpect(out$t, coefficients[j, 3])
    .infExpect(out$p, coefficients[j, 4], 1e-5)
    .infExpect(out$log_p, log(coefficients[j, 4]))
    expect_identical(out$decision$reject, unname(coefficients[j, 4] < 0.05))
  }
  expect_identical(serialize(fit, NULL), snapshot)
  expect_identical(.saraRegressionCoefficient(fit, 0)$code, "invalid_coefficient")
  expect_identical(.saraRegressionCoefficient(fit, NULL)$code, "invalid_coefficient")
  expect_identical(.saraRegressionContrast(fit, c(0, 1, NA))$code, "invalid_contrast")
  expect_identical(.saraRegressionContrast(fit, c(0, 1, 0), level = 1)$code,
                   "invalid_probability_level")
  expect_identical(.saraRegressionContrast(fit, c(0, 1, 0), byte_budget = 1)$status,
                   "resource_limit")
  broken <- fit
  broken$resolution$gamma_error$exponent[1] <- NA
  expect_identical(.saraRegressionCoefficient(broken, 2)$code, "invalid_fit")
  empty <- .infFit(matrix(numeric(), 0, 1), numeric())
  expect_identical(.saraRegressionCoefficient(empty, 1)$status, "no_fit")
})

test_that("I22 each confidence endpoint follows confint at 90, 95 and 99 percent", {
  m <- .infReference()
  fit <- .infFit(model.matrix(m), model.response(model.frame(m)))
  for (level in c(0.9, 0.95, 0.99)) {
    reference <- confint(m, level = level)
    for (j in seq_len(fit$p)) {
      out <- .saraRegressionCoefficient(fit, j, level = level)
      .infExpect(out$confidence_interval$lower, reference[j, 1])
      .infExpect(out$confidence_interval$upper, reference[j, 2])
    }
  }

  level <- 0.95
  critical <- qt((1 - level) / 2, 2, lower.tail = FALSE)
  fit <- .infFit(matrix(c(1, 0, 0), 3), c(critical, 1, -1))
  out <- .saraRegressionCoefficient(fit, 1, level = level)
  expect_identical(out$confidence_interval$lower$resolution, "precision_insufficient")
  expect_true(out$confidence_interval$upper$available)
  expect_true(out$t$available)
  expect_true(out$estimate$available)
})

test_that("I23 nonzero nulls, cancellation, cutoff overlap, and zero variance are distinct", {
  m <- .infReference()
  fit <- .infFit(model.matrix(m), model.response(model.frame(m)))
  delta <- unname(coef(m)[2]) - 1.75
  t <- delta / summary(m)$coefficients[2, 2]
  p <- 2 * pt(abs(t), df.residual(m), lower.tail = FALSE)
  out <- .saraRegressionCoefficient(fit, 2, null = 1.75, alpha = p)
  .infExpect(out$difference, delta)
  .infExpect(out$t, t)
  .infExpect(out$p, p, 1e-5)
  expect_identical(out$decision$status, "unresolved")
  expect_identical(out$decision$reject, NA)
  near <- .saraRegressionCoefficient(fit, 2, null = unname(coef(m)[2]))
  expect_false(near$t$available)
  expect_true(near$estimate$available)
  expect_true(near$standard_error$available)
  expect_true(near$confidence_interval$upper$available)
  expect_identical(.saraRegressionCoefficient(fit, 2, null = Inf)$code, "invalid_null")

  X <- matrix(c(1, 0, 0), 3)
  exact <- .saraRegressionCoefficient(.infFit(X, c(3, 1, -1)), 1, null = 3)
  expect_identical(exact$difference$resolution, "certified_zero")
  expect_identical(exact$t$resolution, "certified_zero")
  expect_identical(exact$p$value, 1)
  expect_identical(exact$log_p$resolution, "certified_zero")
  expect_false(exact$decision$reject)
  perfect <- .saraRegressionCoefficient(.infFit(X, c(3, 0, 0)), 1, null = 2)
  expect_identical(perfect$variance$resolution, "certified_zero")
  expect_identical(perfect$t$status, "degenerate")
  expect_false(perfect$p$available)
  expect_false(perfect$log_p$available)
  expect_false(perfect$confidence_interval$upper$available)
  saturated <- .saraRegressionCoefficient(.infFit(diag(2), c(3, 4)), 1)
  expect_true(saturated$estimate$available)
  expect_false(saturated$t$available)

  design <- cbind(1, -3:4, c(2, 0, 1, 3, -1, 2, 4, 0))
  error <- c(-1, 5, -7, 3, 0, 0, 0, 0)
  certified <- .infFit(design, 2 + 3 * design[, 2] + error)
  expect_identical(certified$resolution$method, "exact_projection")
  expect_identical(.saraRegressionContrast(certified, c(3, -2, 0))$estimate$resolution,
                   "certified_zero")
  expect_identical(.saraRegressionContrast(certified, c(3, -2, 0), null = 2^-60)$difference$value,
                   -2^-60)
  broken <- certified
  broken$scaled$beta_certificate$denominator <- 0
  expect_identical(.saraRegressionCoefficient(broken, 2)$code, "invalid_fit")
  broken <- certified
  broken$scaled$beta_certificate$mantissa <- NULL
  expect_identical(.saraRegressionCoefficient(broken, 2)$code, "invalid_fit")
})

test_that("I24 estimable contrast uses D63 projection and independent scaled magnitudes", {
  m <- .infReference()
  X <- model.matrix(m)
  y <- model.response(model.frame(m))
  fit <- .infFit(cbind(X, duplicate = X[, 2]), y, r02_byte_budget = 2e7)
  L <- c(1, -2, 0.5, -2)
  original <- L[1:3]
  point <- sum(original * coef(m))
  variance <- drop(original %*% vcov(m) %*% original)
  out <- .saraRegressionContrast(fit, L, null = -0.5)
  expect_true(out$estimable)
  expect_equal(fit$rank, 3)
  .infExpect(out$estimate, point)
  .infExpect(out$variance, variance)
  .infExpect(out$standard_error, sqrt(variance))
  .infExpect(out$t, (point + 0.5) / sqrt(variance))
  ci <- point + c(-1, 1) * qt(0.975, df.residual(m)) * sqrt(variance)
  .infExpect(out$confidence_interval$lower, ci[1])
  .infExpect(out$confidence_interval$upper, ci[2])

  X <- matrix(c(2^-600, 0, 0), 3)
  out <- .saraRegressionCoefficient(.infFit(X, c(2^400, 2^400, -2^400)), 1)
  expect_identical(out$variance$reason, "overflow")
  .infExpect(out$estimate, 2^1000)
  .infExpect(out$standard_error, 2^1000)
  .infExpect(out$t, 1)
})

test_that("I24 extreme analytical and Rmpfr tails retain log-p independently of t and p", {
  skip_if_not_installed("Rmpfr")
  X <- matrix(c(1, 0, 0), 3)
  fit <- .infFit(X, c(2^-600, 2^-600, -2^-600))
  out <- .saraRegressionCoefficient(fit, 1, null = 2^900)
  expect_identical(out$t$reason, "overflow")
  expect_identical(out$p$reason, "underflow")
  expect_true(out$log_p$available)
  expect_true(out$decision$reject)
  joint <- .saraRegressionJoint(fit, matrix(1, 1), null = 2^900)
  expect_identical(joint$f$reason, "overflow")
  expect_identical(joint$p$reason, "underflow")
  expect_true(joint$log_p$available)
  near <- .saraRegressionCoefficient(.infFit(X, c(2^-530, 1, -1)), 1)
  expect_true(near$log_p$available)
  expect_lt(near$log_p$value, 0)
  for (bits in c(256L, 512L)) {
    two <- Rmpfr::mpfr(2, bits)
    t <- two^1500 - 1
    root <- sqrt(t^2 + 2)
    p <- 2 / (root * (root + t)) # df = 2, rationalized two-sided tail
    .infMpEnclosed(out$t, -t, bits)
    .infMpEnclosed(out$variance, two^-1200, bits)
    .infMpEnclosed(out$p, p, bits)
    .infMpEnclosed(out$log_p, log(p), bits)
    .infMpEnclosed(joint$f, t^2, bits)
    .infMpEnclosed(joint$p, p, bits)
    .infMpEnclosed(joint$log_p, log(p), bits)
    small_t <- two^-530
    .infMpEnclosed(near$log_p, log1p(-small_t / sqrt(small_t^2 + 2)), bits)
  }
})

test_that("I25 an aliased retained coefficient and the null-space direction are rejected", {
  m <- .infReference()
  x <- model.matrix(m)[, 2]
  fit <- .infFit(cbind(x, x), model.response(model.frame(m)))
  expect_false(fit$identifiable[fit$retained])
  for (contrast in list(c(1, 0), c(0, 1), c(1, -1))) {
    out <- .saraRegressionContrast(fit, contrast)
    expect_identical(out$status, "not_estimable")
    expect_false(out$estimable)
    expect_false(out$estimate$available)
    expect_false(out$variance$available)
    expect_false(out$t$available)
  }
  zero <- .saraRegressionContrast(fit, c(0, 0), null = 1)
  expect_identical(zero$estimate$resolution, "certified_zero")
  expect_identical(zero$variance$resolution, "certified_zero")
  expect_false(zero$t$available)
})

test_that("I26 joint F matches car with nonzero null and independent row units", {
  skip_if_not_installed("car")
  m <- .infReference()
  fit <- .infFit(model.matrix(m), model.response(model.frame(m)))
  L <- rbind(c(0, 1, 0.25), c(1, 0, -1))
  null <- c(0.2, 1.1)
  reference <- car::linearHypothesis(m, L, rhs = null, test = "F")
  before <- serialize(fit, NULL)
  for (units in list(c(1, 1), c(-2^800, 2^-800))) {
    out <- .saraRegressionJoint(fit, L * units, null * units)
    expect_identical(out$status, "ok")
    expect_equal(out$df_restriction, reference[["Df"]][2])
    expect_equal(out$df_residual, reference[["Res.Df"]][2])
    expect_identical(out$geometry$method, "verified_cholesky")
    .infExpect(out$f, reference[["F"]][2], 1e-5)
    .infExpect(out$p, reference[["Pr(>F)"]][2], 1e-5)
    .infExpect(out$log_p, log(reference[["Pr(>F)"]][2]))
  }
  expect_identical(serialize(fit, NULL), before)
})

test_that("I26 small upper tails on the complementary beta coordinate remain available", {
  X <- rbind(diag(2), matrix(0, 202, 2))
  fit <- .infFit(X, c(1, 0, 1, -1, numeric(200)))
  out <- .saraRegressionJoint(fit, diag(2))
  expect_identical(out$status, "ok")
  .infExpect(out$f, 50.5, 1e-5)
  .infExpect(out$p, 1.5^-101, 1e-5)
  .infExpect(out$log_p, -101 * log(1.5))
  expect_true(.saraRegressionCoefficient(fit, 1)$p$available)
})

test_that("I27 exact redundant restrictions retain the reduced F and df", {
  m <- .infReference()
  fit <- .infFit(model.matrix(m), model.response(model.frame(m)))
  L <- rbind(c(0, 1, 1), c(1, 0, -1))
  null <- c(0.5, 1.25)
  reference <- .saraRegressionJoint(fit, L, null)
  extra <- rbind(L, 3 * L[1, ] - 7 * L[2, ], 0, 2^-700 * L[2, ])
  out <- .saraRegressionJoint(fit, extra, c(null, 3 * null[1] - 7 * null[2], 0, 2^-700 * null[2]))
  expect_identical(out$status, "ok")
  expect_equal(out$df_restriction, 2)
  expect_setequal(out$redundant, 3:5)
  .infExpect(out$f, reference$f$value, 1e-5)

  y <- model.response(model.frame(m))
  X <- model.matrix(m)
  alias <- .infFit(cbind(X, X[, 2]), y)
  rank_deficient <- .saraRegressionJoint(alias, rbind(c(0, 1, 0, 1), c(0, 0, 1, 0)))
  independent <- .saraRegressionJoint(fit, rbind(c(0, 1, 0), c(0, 0, 1)))
  expect_identical(rank_deficient$status, "ok")
  .infExpect(rank_deficient$f, independent$f$value, 1e-5)
})

test_that("I28 incompatible, unresolved, singular and malformed joint restrictions differ", {
  m <- .infReference()
  X <- model.matrix(m)
  y <- model.response(model.frame(m))
  fit <- .infFit(X, y)
  L <- rbind(c(0, 1, 0), c(0, 3, 0))
  out <- .saraRegressionJoint(fit, L, c(0.5, 1.5 + 2^-48))
  expect_identical(out$status, "incompatible")
  expect_identical(out$incompatible, 2L)
  expect_false(out$f$available)
  expect_identical(.saraRegressionJoint(fit, L * 0)$code, "no_independent_restrictions")
  expect_identical(.saraRegressionJoint(fit, L * 0, c(0, 1))$code, "incompatible_null")
  almost <- .saraRegressionJoint(fit, L + rbind(0, c(2^-30, 0, 0)))
  expect_identical(almost$df_restriction, 2L)
  expect_identical(almost$code, "covariance_invertibility_unresolved")
  expect_false(almost$f$available)
  singular <- .saraRegressionJoint(.infFit(matrix(c(1, 0, 0), 3), c(2, 0, 0)), matrix(1, 1))
  expect_identical(singular$status, "singular")
  expect_identical(singular$code, "zero_residual_variance")
  expect_false(singular$p$available)
  nonestimable <- .saraRegressionJoint(.infFit(cbind(X, X[, 2]), y), matrix(c(0, 0, 0, 1), 1))
  expect_identical(nonestimable$status, "not_estimable")
  expect_identical(.saraRegressionJoint(fit, L, null = 0)$code, "invalid_joint_input")
  expect_identical(.saraRegressionJoint(fit, L * NA)$code, "invalid_restrictions")
  expect_identical(.saraRegressionJoint(fit, as.vector(L))$code, "invalid_restrictions")
  expect_identical(.saraRegressionJoint(fit, L, byte_budget = 1)$status, "resource_limit")
})

.infModel <- function(data, interaction = FALSE, intercept = TRUE, degree = NULL) {
  fixture <- new.env()
  sys.source(testthat::test_path("fixtures", "regression-spec", "model-fixture.R"), fixture)
  model <- fixture$make_model()
  model[[1L]]$intercept <- intercept
  index <- function(kind, id) which(vapply(model, function(x)
    identical(x[["kind"]], kind) && identical(x[["id"]], id), FALSE))
  if (!interaction) {
    model[[index("request", "10")]]$block <- "11"
    model[[index("request", "10")]]$position <- 1L
    model[[1L]]$counter <- "11"
    model <- c(model, list(
      list(kind = "block", id = "11", position = 2L, label = "Interaction"),
      list(kind = "event", operation = "op1", position = 11L, target = "11", change = "create")))
  }
  if (!is.null(degree)) {
    model[[index("term", "5")]]$family <- "ordinary"
    model <- c(model, list(list(kind = "integer_parameter", owner = "5", position = 1L,
                                key = "degree", value = as.integer(degree))))
  }
  ids <- rev(seq_len(nrow(data))) + 100L
  prepared <- .saraRegressionBuilderPrepareSample(model, fixture$bindings, data,
    ids, seq_len(nrow(data)) != nrow(data), 1e8)
  stable <- .saraRegressionBuilderStabilizeSample(prepared, 1e8)
  transfer <- .saraRegressionBuilderTransfer(stable, 1e8)
  model <- transfer$models[["4"]]
  stopifnot(transfer$status == "transfer_prepared")
  list(model = model, fit = do.call(.saraRegressionFit, model$fit_arguments),
       data = transfer$sample_metadata$sample$data)
}

.infStandardData <- function() {
  set.seed(2026121804)
  x <- rnorm(32)
  f <- factor(rep(c("a", "b"), 16))
  d <- data.frame(Y = 1 + x + (f == "b") + rnorm(32), X = x, F = f)
  d$Y[2] <- NA
  d$X[5] <- NA
  d
}

test_that("I29 standardized slope uses the unchanged F2 common sample and certified ratio", {
  d <- .infStandardData()
  for (power in c(0, 600, -600)) {
    scaled <- d
    scaled$X <- d$X * 2^power
    scaled$Y <- d$Y * 2^-power
    input <- .infModel(scaled)
    snapshot <- serialize(input, NULL)
    reference <- lm(scale(Y * 2^power) ~ scale(X * 2^-power) + F, input$data)
    out <- .saraRegressionStandardized(input$fit, input$model, 2)
    expect_identical(out$status, "ok")
    expect_identical(out$column_id, input$model$column_ids[2])
    expect_equal(nrow(input$data), nrow(d) - 3L)
    .infExpect(out$predictor_sd, sd(input$data$X * 2^-power) * 2^power)
    .infExpect(out$response_sd, sd(input$data$Y * 2^power) * 2^-power)
    .infExpect(out$standardized, unname(coef(reference)[2]))
    if (power != 0)
      expect_identical(out$scale$reason, if (power > 0) "overflow" else "underflow")
    expect_identical(serialize(input, NULL), snapshot)
  }
})

test_that("I30 F2 exclusions, dispersion and metadata validation follow D06", {
  d <- .infStandardData()
  input <- .infModel(d)
  check <- function(input, j) .saraRegressionStandardized(input$fit, input$model, j)
  expect_identical(check(input, 1)$code, "intercept")
  expect_identical(check(input, 3)$code, "not_linear_quantitative")
  interaction <- .infModel(d, interaction = TRUE)
  expect_identical(check(interaction, 2)$code, "predictor_in_interaction")
  expect_identical(check(interaction, 4)$code, "interaction")
  expect_identical(check(.infModel(d, intercept = FALSE), 1)$code, "no_intercept")
  poly <- .infModel(d, degree = 2)
  positions <- which(vapply(poly$model$column_map, function(col) length(col$operands) == 1L &&
    identical(col$operands[[1L]]$atom$degree, 2), FALSE))
  expect_length(positions, 1)
  expect_identical(check(poly, positions)$code, "not_linear_quantitative")
  zero_y <- d
  zero_y$Y[!is.na(zero_y$Y)] <- 1
  constant <- check(.infModel(zero_y), 2)
  expect_identical(constant$code, "zero_response_dispersion")
  expect_identical(constant$response_sd$resolution, "certified_zero")
  ambiguous <- d
  ambiguous$X <- as.double(ambiguous$F == "b")
  expect_identical(check(.infModel(ambiguous), 2)$code, "ambiguous_coefficient")
  broken <- input
  broken$model$original_id <- rev(broken$model$original_id)
  expect_identical(check(broken, 2)$code, "incompatible_model_metadata")
  broken <- input
  broken$model$column_map[[2]]$operands[[1]]$variable <- "3"
  expect_identical(check(broken, 2)$code, "incompatible_model_metadata")
  broken <- input
  broken$model$X[1, 2] <- broken$model$X[1, 2] + 1
  expect_identical(check(broken, 2)$code, "incompatible_model_metadata")
  expect_identical(.saraRegressionStandardized(input$fit, input$model, 2, byte_budget = 1)$status,
                   "resource_limit")
})
