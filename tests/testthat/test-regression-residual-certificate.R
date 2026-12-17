.saraC1TestFit <- function(X, y, ids = seq_along(y), budget = 0) {
  fit <- .saraRegressionFit(X, y, ids, r02_byte_budget = budget)
  j <- fit$retained
  list(fit = fit, retained_design = X[, j, drop = FALSE],
       y = fit$y, original_id = fit$original_id,
       b = ((fit$scaled$gamma[j] * 2^fit$scaled$gamma_exponent) /
              fit$scales$max_abs[j]) / fit$scales$l2[j])
}

test_that("the isolated certificate recovers only unresolved T50 residuals", {
  fixtures <- readRDS(testthat::test_path("fixtures", "regression-spec", "R03-T50.rds"))
  for (label in names(fixtures)) {
    a <- fixtures[[label]]
    input <- .saraC1TestFit(a$X, a$data$y, a$data$id, budget = 32 * 1024^2)
    original <- serialize(input$fit, NULL, version = 3)
    predictions <- .saraRegressionEvaluate(input$fit, rbind(a$historical_L, a$new_L))
    result <- do.call(.saraOlsResidualCertificate, input)
    fit <- input$fit
    missing <- fit$availability$residuals$status == "precision_insufficient"

    expect_identical(result$status, "evaluated", info = label)
    expect_identical(fit$rank, 13L)
    expect_identical(result$original_id, a$data$id)
    expect_true(all(result$certified))
    expect_true(all(result$decision_ratio < 1))
    expect_true(result$error_bound >= result$delta + result$eta)
    expect_true(result$inverse_residual_bound <= 0.5)
    expect_identical(result$value_status == "ok", missing)
    expect_identical(result$value_status[!missing], rep("ordinary", sum(!missing)))
    expect_identical(is.na(result$value), !missing)
    expect_equal(sum(missing), c(A0 = 11L, C0 = 0L)[[label]])
    expect_identical(serialize(input$fit, NULL, version = 3), original)
    expect_identical(.saraRegressionEvaluate(fit, rbind(a$historical_L, a$new_L)), predictions)

    # A separate QR fit provides a portable smoke reference. The external
    # oracle verifies the claimed bounds using the exact retained estimand.
    reference <- lm.fit(input$retained_design, input$y)
    expect_identical(reference$rank, fit$rank)
    expect_true(all(abs(result$value[missing] - reference$residuals[missing]) <= result$error_bound))
  }
})

test_that("residual certificate identity and preflight reject stale or malformed inputs", {
  f <- readRDS(testthat::test_path("fixtures", "regression-spec", "R03-T50.rds"))$A0
  input <- .saraC1TestFit(f$X, f$data$y, f$data$id)
  call <- function(...) {
    overrides <- list(...)
    changed <- input
    changed[names(overrides)] <- overrides
    do.call(.saraOlsResidualCertificate, changed)
  }

  expected <- call()
  expect_identical(call(fit = unserialize(serialize(input$fit, NULL))), expected)
  expect_identical(call(byte_budget = expected$estimated_bytes)$reason, "resource_limit")
  expect_identical(call(byte_budget = expected$estimated_bytes + 1), expected)
  expect_identical(call(byte_budget = 1L), list(status = "unavailable", reason = "resource_limit"))
  expect_identical(call(byte_budget = Inf)$reason, "resource_limit")

  X <- input$retained_design
  changed <- X
  changed[1, 1] <- changed[1, 1] + 1
  expect_identical(call(retained_design = changed)$reason, "input_mismatch")
  expect_identical(call(retained_design = X[, rev(seq_len(ncol(X)))])$reason, "input_mismatch")
  expect_identical(call(retained_design = unname(X))$reason, "input_mismatch")
  expect_identical(call(y = input$y + 1)$reason, "input_mismatch")
  expect_identical(call(original_id = rev(input$original_id))$reason, "input_mismatch")
  expect_identical(call(fit = list(status = "ok"))$reason, "invalid_context")
  expect_identical(call(b = replace(input$b, 1, Inf))$reason, "outside_arithmetic_domain")

  malformed <- input
  malformed$fit$retained <- rev(input$fit$retained)
  expect_identical(do.call(.saraOlsResidualCertificate, malformed)$reason, "invalid_context")
  malformed <- input
  malformed$fit$residuals[is.na(malformed$fit$residuals)] <- 1
  expect_identical(do.call(.saraOlsResidualCertificate, malformed)$reason, "invalid_context")
  malformed <- input
  malformed$fit$availability$residuals$reason[is.na(malformed$fit$residuals)] <- "unknown"
  expect_identical(do.call(.saraOlsResidualCertificate, malformed)$reason, "invalid_context")
  malformed <- input
  malformed$fit$comparison_basis$design <- malformed$fit$comparison_basis$design[-1, ]
  expect_identical(do.call(.saraOlsResidualCertificate, malformed)$reason, "invalid_context")

  stale_scales <- input$fit
  stale_scales$scales$max_abs[stale_scales$retained] <-
    2 * stale_scales$scales$max_abs[stale_scales$retained]
  expect_identical(call(fit = stale_scales)$reason, "inverse_uncertified")

  i <- which(is.na(input$fit$residuals))[1L]
  outside <- input$fit
  outside$availability$residuals$status[i] <- "out_of_range"
  outside$availability$residuals$reason[i] <- "underflow"
  outside$resolution$residuals[i] <- "resolved"
  result <- call(fit = outside)
  expect_true(result$certified[i])
  expect_identical(result$value_status[i], "not_available")
  expect_identical(result$value[i], NA_real_)
})

test_that("residual certificates do not authorize inadequate proposals or zeros", {
  X <- cbind(x = c(1, 1, 0, 0, 0), z = c(0, 1, 1, 0, 0))
  y <- c(1.13, 3.271, 2.38, 0, 2^-80)
  input <- .saraC1TestFit(X, y)
  reasonable <- do.call(.saraOlsResidualCertificate, input)
  expect_identical(reasonable$certified, c(TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_identical(reasonable$value_status, rep("ordinary", length(y)))
  expect_true(all(is.na(reasonable$value)))

  # The first work residual is exactly zero for this proposal. Its exact
  # retained residual is nonzero. Row 4 genuinely has residual zero.
  input$b <- c(y[1], 0)[input$fit$retained]
  poor <- do.call(.saraOlsResidualCertificate, input)
  expect_false(any(poor$certified))
  expect_true(is.infinite(poor$decision_ratio[1]))
  expect_true(is.infinite(poor$decision_ratio[4]))
  expect_true(all(is.na(poor$value)))

  exact <- .saraC1TestFit(X, drop(X %*% c(2, 3)))
  expect_identical(do.call(.saraOlsResidualCertificate, exact)$reason, "unsupported_geometry")
  saturated <- .saraC1TestFit(diag(2), c(5, 6))
  expect_identical(do.call(.saraOlsResidualCertificate, saturated)$reason, "unsupported_geometry")
  zero_rank <- .saraC1TestFit(matrix(0, 3, 1), c(1, 2, 3))
  expect_identical(do.call(.saraOlsResidualCertificate, zero_rank)$reason, "unsupported_geometry")
})

test_that("the residual certificate respects retained rank, scale and corresponding order", {
  x <- c(1, 1, 0, 0, 0)
  z <- c(0, 1, 1, 0, 0)
  X <- cbind(x = x, z = z)
  y <- c(1.13, 3.271, 2.38, 0, 2^-80)
  full <- .saraC1TestFit(X, y)
  near <- .saraC1TestFit(cbind(X, weak = x + 2^-24 * c(0, 0, 0, 1, -1)), y)
  expect_identical(full$fit$row_space, "full")
  expect_identical(near$fit$row_space, "basis")
  expect_identical(near$fit$rank, 2L)
  expect_gt(near$fit$diagnostics$relative_diagonal[3], 0)
  expect_lt(near$fit$diagnostics$relative_diagonal[3], near$fit$tolerance)
  expect_identical(do.call(.saraOlsResidualCertificate, near)$certified,
                   c(TRUE, TRUE, TRUE, FALSE, FALSE))

  perm <- c(3L, 5L, 1L, 2L, 4L)
  reordered <- .saraC1TestFit(X[perm, 2:1], y[perm], perm)
  result <- do.call(.saraOlsResidualCertificate, reordered)
  expect_identical(result$original_id, perm)
  expect_identical(result$certified, c(TRUE, TRUE, TRUE, FALSE, FALSE)[perm])
  expect_identical(result$value_status, rep("ordinary", length(y)))
  tiny <- .saraC1TestFit(X, y * 2^-80)
  result <- do.call(.saraOlsResidualCertificate, tiny)
  expect_identical(result$certified, c(TRUE, TRUE, TRUE, FALSE, FALSE))
  expect_lt(result$error_bound, 1e-36)
})

test_that("the residual certificate rejects unsupported magnitudes and recorded loss", {
  X <- cbind(x = c(1, 1, 0, 0, 0), z = c(0, 1, 1, 0, 0))
  y <- c(1.13, 3.271, 2.38, 0, 2^-80)
  input <- .saraC1TestFit(X, y)
  for (field in c("normalization_loss", "response_scaling_loss",
                  "response_transform_loss", "solve_scaling_loss")) {
    with_loss <- input
    with_loss$fit$diagnostics[[field]][1L] <- 1L
    expect_identical(do.call(.saraOlsResidualCertificate, with_loss)$reason, "recorded_loss")
  }
  for (v in c(2^-1074, 2^-201, 2^201, .Machine$double.xmax)) {
    input$b[1] <- v
    result <- do.call(.saraOlsResidualCertificate, input)
    expect_identical(result, list(status = "unavailable", reason = "outside_arithmetic_domain"))
  }

  oversized_design <- .saraC1TestFit(X * 2^450, y)
  oversized_response <- .saraC1TestFit(X, y * 2^450)
  expect_identical(do.call(.saraOlsResidualCertificate, oversized_design)$reason,
                   "outside_arithmetic_domain")
  expect_identical(do.call(.saraOlsResidualCertificate, oversized_response)$reason,
                   "outside_arithmetic_domain")

  lost_response <- .saraC1TestFit(cbind(c(1, 1, 0), c(0, 0, 1)),
                                 c(rep(.Machine$double.xmax, 2), 2^-1074))
  expect_true(length(lost_response$fit$diagnostics$response_scaling_loss) > 0L)
  expect_identical(do.call(.saraOlsResidualCertificate, lost_response)$reason, "recorded_loss")
  lossy_X <- X
  lossy_X[1:2, 1] <- c(2^900, 2^-1074)
  lost_normalization <- .saraC1TestFit(lossy_X, y)
  expect_true(any(lost_normalization$fit$diagnostics$normalization_loss > 0L))
  expect_identical(do.call(.saraOlsResidualCertificate, lost_normalization)$reason, "recorded_loss")
})
