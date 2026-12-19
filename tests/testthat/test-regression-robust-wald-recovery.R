test_that("the two-restriction residual enclosure covers a perturbed Wald system", {
  S <- matrix(c(3, 1, 1, 2), 2)
  E <- matrix(c(2, 1, 1, 3) * 2^-18, 2)
  d <- c(1, -0.5)
  radius <- c(1, 2) * 2^-20
  differences <- Map(.saraRobustEnclose, d, radius)

  ordinary <- .saraInferenceJointEnergy(S, E, differences)
  ordinary$system <- list(center = S, radius = E, differences = differences)
  recovered <- .saraRobustJointVariationalEnergy(ordinary)
  expect_false(is.null(recovered))

  restore <- function(part) part$mantissa * 2^part$exponent
  interval <- vapply(recovered[c("lower", "upper")], restore, 0)
  old <- vapply(ordinary$energy[c("lower", "upper")], restore, 0)
  expect_lt(diff(interval), diff(old))

  # Every box vertex has an independent two-dimensional solution.
  signs <- as.matrix(expand.grid(rep(list(c(-1, 1)), 5)))
  energies <- apply(signs, 1L, function(sign) {
    a <- S[1, 1] + sign[1] * E[1, 1]
    b <- S[1, 2] + sign[2] * E[1, 2]
    c22 <- S[2, 2] + sign[3] * E[2, 2]
    rhs <- d + sign[4:5] * radius
    (c22 * rhs[1]^2 - 2 * b * prod(rhs) + a * rhs[2]^2) / (a * c22 - b^2)
  })
  expect_gte(min(energies), interval[1])
  expect_lte(max(energies), interval[2])

  singular <- .saraInferenceJointEnergy(matrix(1, 2, 2), E, differences)
  expect_null(.saraRobustJointVariationalEnergy(singular))
})

test_that("shared posterior recovery certifies a normal Wald probability within its budget", {
  skip_if_not_installed("sandwich")

  n <- 2000L
  x <- seq(-1, 1, length.out = n)
  z <- sin(seq_len(n) * 1.7)
  f <- factor(rep(letters[1:3], length.out = n))
  X <- model.matrix(~ x * f + z)
  p <- ncol(X)
  y <- drop(X %*% (seq_len(p) / p)) + (0.25 + abs(x)) * cos(seq_len(n) * 2.3)
  L <- diag(p)[c(1L, p), , drop = FALSE]
  null <- c(0.125, -0.25)
  fit <- .saraRegressionFit(X, y, seq_len(n))
  frozen <- serialize(fit, NULL)
  budget <- 128 * 1024^2

  ordinary <- .saraRegressionRobustJoint(fit, L, null, method = "HC3",
    byte_budget = budget)
  expect_true(ordinary$p$available)
  plan <- ordinary$posterior_resources
  expect_identical(plan$mode, "joint_shared_recovery_pass")
  expect_equal(plan$attempts, 3)
  expect_equal(plan$allowance, plan$workspace + 32 * plan$operations)
  expect_lte(plan$estimated_total, ordinary$resources$robust_budget)

  reference <- lm(y ~ X - 1)
  d <- drop(L %*% coef(reference)) - null
  V <- L %*% sandwich::vcovHC(reference, type = "HC3") %*% t(L)
  W <- drop(crossprod(d, solve(V, d)))
  p_reference <- exp(-df.residual(reference) / 2 * log1p(W / df.residual(reference)))
  probability <- ordinary$p$bounds
  restore <- function(part) part$mantissa * 2^part$exponent
  expect_gte(p_reference, restore(probability$lower))
  expect_lte(p_reference, restore(probability$upper))
  expect_lte(max(abs(vapply(probability[c("lower", "upper")], restore, 0) /
    ordinary$p$value - 1)), 1e-5)

  denied <- .saraRegressionRobustJoint(fit, L, null, method = "HC3",
    byte_budget = 2 * (plan$estimated_total - 1))
  expect_false(denied$p$available)
  expect_identical(denied$posterior_resources$reason, "posterior_budget_exceeded")
  expect_identical(denied$decision, ordinary$decision)

  redundant <- .saraRegressionRobustJoint(fit, rbind(L, colSums(L)),
    c(null, sum(null)), method = "HC3", byte_budget = 2 * plan$estimated_total)
  expect_identical(redundant$df_restriction, 2L)
  expect_equal(redundant$p, ordinary$p)
  expect_equal(redundant$posterior_resources$estimated_total, redundant$resources$robust_budget)
  expect_identical(serialize(fit, NULL), frozen)
})
