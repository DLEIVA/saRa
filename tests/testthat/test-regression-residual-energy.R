.saraC2TestInput <- function(X, y, ids = seq_along(y), b = NULL, budget = 0) {
  fit <- .saraRegressionFit(X, y, ids, r02_byte_budget = budget)
  j <- fit$retained
  if (is.null(b))
    b <- ((fit$scaled$gamma[j] * 2^fit$scaled$gamma_exponent) /
            fit$scales$max_abs[j]) / fit$scales$l2[j]
  list(fit = fit, retained_design = X[, j, drop = FALSE],
       y = fit$y, original_id = fit$original_id, b = b)
}

test_that("C.2 certifies T50 energy without consuming masked residual values", {
  fixtures <- readRDS(testthat::test_path("fixtures", "regression-spec", "R03-T50.rds"))
  for (label in names(fixtures)) {
    a <- fixtures[[label]]
    input <- .saraC2TestInput(a$X, a$data$y, a$data$id, budget = 32 * 1024^2)
    fit <- input$fit
    before <- serialize(fit, NULL, version = 3)
    residual <- do.call(.saraOlsResidualCertificate, input)
    L <- rbind(a$historical_L, a$new_L)
    prediction <- .saraRegressionEvaluate(fit, L)
    result <- do.call(.saraOlsResidualEnergyCertificate, input)
    reference <- lm.fit(input$retained_design, input$y)
    rss <- sum(reference$residuals^2)

    expect_identical(result$status, "evaluated", info = label)
    expect_identical(result$residual, residual)
    expect_identical(fit$rank, 13L)
    expect_identical(result$df_residual, fit$n - fit$rank)
    expect_true(all(residual$certified))
    expect_equal(sum(is.finite(residual$value)), c(A0 = 11L, C0 = 0L)[[label]])
    expect_true(result$amplitude$certified)
    expect_lt(result$amplitude$decision_ratio, 1)
    expect_gt(result$amplitude$interval[["lower"]], 0)
    expect_lt(32 * result$amplitude$error_bound, result$amplitude$work_norm[["lower"]])
    for (field in c("rss", "sigma2")) {
      item <- result[[field]]
      target <- if (field == "rss") rss else rss / result$df_residual
      expect_true(item$certified)
      expect_lt(item$decision_ratio, 1)
      expect_true(item$interval[["lower"]] <= target && target <= item$interval[["upper"]])
      expect_lte(abs(item$center - target), item$error_bound)
      expect_identical(item$status, c(A0 = "ok", C0 = "ordinary")[[label]])
      expect_identical(item$value, if (label == "A0") item$center else NA_real_)
    }

    expect_identical(serialize(fit, NULL, version = 3), before)
    expect_identical(.saraRegressionEvaluate(fit, L), prediction)
    expect_true(all(vapply(prediction$rows, function(row) row$value_status == "ok", FALSE)))
  }
})

test_that("componentwise refusal and residual energy certification are independent", {
  X <- cbind(x = c(1, 1, 1, 1, 0, 0), z = c(0, 1, 2, 3, 1, 2))
  y <- c(0x1.01ee70b198e9dp+0, 0x1.d18f6ead1b446p-1, 0x1.210386db6d55bp-3,
         -0x1.837b9dddc1eaep-1, -0x1.eaf81f5e09933p-1, -0x1.1e1f18ab0a2cp-2)
  input <- .saraC2TestInput(X, y)
  result <- do.call(.saraOlsResidualEnergyCertificate, input)
  expect_identical(input$fit$availability$residuals$status[1], "precision_insufficient")
  expect_false(result$residual$certified[1])
  expect_identical(result$residual$value[1], NA_real_)
  expect_true(result$amplitude$certified && result$rss$certified && result$sigma2$certified)
  expect_identical(result$rss$status, "ordinary")
  expect_identical(result$sigma2$status, "ordinary")

  # The variance alone has a schema-consistent missing ordinary result.
  input$fit$sigma2 <- NA_real_
  input$fit$availability$sigma2 <- list(status = "precision_insufficient", reason = "precision_insufficient")
  input$fit$resolution$sigma2 <- "precision_insufficient"
  input$fit$inference_basis$sigma2 <- NA_real_
  input$fit$inference_basis$status <- "precision_loss"
  result <- do.call(.saraOlsResidualEnergyCertificate, input)
  expect_identical(result$rss$status, "ordinary")
  expect_identical(result$rss$value, NA_real_)
  expect_identical(result$sigma2$status, "ok")
  expect_identical(result$sigma2$value, result$sigma2$center)
  expect_identical(result$residual$value[1], NA_real_)
  expect_identical(input$fit$inference_basis$status, "precision_loss")

  # A separate ordinary RSS range status must not veto an eligible variance.
  input$fit$rss <- NA_real_
  input$fit$availability$rss <- list(status = "out_of_range", reason = "overflow")
  input$fit$resolution$rss <- "resolved"
  result <- do.call(.saraOlsResidualEnergyCertificate, input)
  expect_identical(result$rss$status, "out_of_range")
  expect_identical(result$rss$reason, "overflow")
  expect_identical(result$rss$value, NA_real_)
  expect_identical(result$sigma2$status, "ok")

  # The RSS-only candidate follows the same independent precedence rule.
  rss_only <- .saraC2TestInput(X, y)
  rss_only$fit$rss <- NA_real_
  rss_only$fit$availability$rss <- list(status = "precision_insufficient", reason = "precision_insufficient")
  rss_only$fit$resolution$rss <- "precision_insufficient"
  result <- do.call(.saraOlsResidualEnergyCertificate, rss_only)
  expect_identical(result$rss$status, "ok")
  expect_identical(result$sigma2$status, "ordinary")
  expect_identical(result$sigma2$value, NA_real_)
})

test_that("an inadequate or zero work residual cannot certify residual energy", {
  X <- cbind(x = c(1, 1, 1, 1, 0, 0), z = c(0, 1, 2, 3, 1, 2))
  exact <- .saraC2TestInput(X, rep(0, nrow(X)))
  zero <- do.call(.saraOlsResidualEnergyCertificate, exact)
  expect_identical(exact$fit$rss, 0)
  expect_identical(zero$amplitude$work_norm, c(lower = 0, upper = 0))
  expect_false(zero$amplitude$certified)
  expect_identical(zero$rss$status, "ordinary")
  expect_identical(zero$rss$value, NA_real_)

  # R's product rounds y, so the exact retained residual can be nonzero
  # even though the same product subtracted from y gives all work zeros.
  b <- c(0.1, 0.2)
  input <- .saraC2TestInput(X, drop(X %*% b))
  input$b <- b[input$fit$retained]
  failed <- do.call(.saraOlsResidualEnergyCertificate, input)
  expect_identical(failed$amplitude$work_norm, c(lower = 0, upper = 0))
  expect_false(failed$amplitude$certified)
  expect_false(failed$rss$certified || failed$sigma2$certified)
  expect_true(is.na(failed$rss$value) && is.na(failed$sigma2$value))
  expect_null(failed$rss$interval)

  a <- readRDS(testthat::test_path("fixtures", "regression-spec", "R03-T50.rds"))$A0
  input <- .saraC2TestInput(a$X, a$data$y, a$data$id)
  input$b[1] <- input$b[1] + 1
  poor <- do.call(.saraOlsResidualEnergyCertificate, input)
  expect_false(any(poor$residual$certified))
  expect_false(poor$amplitude$certified)
  expect_identical(poor$rss$reason, "amplitude_uncertified")
  expect_identical(poor$sigma2$reason, "amplitude_uncertified")
  expect_true(is.na(poor$rss$value) && is.na(poor$sigma2$value))
})

test_that("C.2 preserves retained rank, ordinary zeros, and the df rule", {
  x <- c(1, 1, 0, 0, 0)
  z <- c(0, 1, 1, 0, 0)
  X <- cbind(x = x, z = z)
  y <- c(1.13, 3.271, 2.38, 0, 2^-80)
  full <- .saraC2TestInput(X, y)
  near <- .saraC2TestInput(cbind(X, weak = x + 2^-24 * c(0, 0, 0, 1, -1)), y)
  tiny <- .saraC2TestInput(X, y * 2^-80)
  expect_identical(full$fit$row_space, "full")
  expect_identical(near$fit$rank, 2L)
  expect_identical(near$fit$row_space, "basis")
  expect_gt(near$fit$diagnostics$relative_diagonal[3], 0)
  expect_lt(near$fit$diagnostics$relative_diagonal[3], near$fit$tolerance)
  reference <- do.call(.saraOlsResidualEnergyCertificate, full)
  certificate <- do.call(.saraOlsResidualEnergyCertificate, near)
  expect_identical(certificate$rss, reference$rss)
  expect_identical(certificate$sigma2, reference$sigma2)
  expect_true(reference$rss$certified && reference$sigma2$certified)
  expect_false(reference$residual$certified[4])
  small <- do.call(.saraOlsResidualEnergyCertificate, tiny)
  expect_true(small$rss$certified && small$sigma2$certified)
  expect_lt(small$rss$center, 1e-49)
  exact_fit <- .saraC2TestInput(X, drop(X %*% c(2, 3)))
  expect_identical(exact_fit$fit$resolution$rss, "certified_zero")
  expect_identical(do.call(.saraOlsResidualEnergyCertificate, exact_fit)$reason, "unsupported_geometry")

  saturated <- .saraC2TestInput(diag(2), c(5, 6))
  expect_identical(saturated$fit$df_residual, 0L)
  expect_identical(saturated$fit$rss, 0)
  expect_identical(saturated$fit$sigma2, NA_real_)
  expect_identical(saturated$fit$availability$sigma2$reason, "no_residual_df")
  expect_identical(do.call(.saraOlsResidualEnergyCertificate, saturated),
                   list(status = "unavailable", reason = "unsupported_geometry"))
})

test_that("the C.2 interior domain preserves distinct RSS and variance boundary states", {
  X <- matrix(c(1, 0, 0, 0), 4, 1)
  for (case in list(list(y = 2^512, rss = "out_of_range", sigma = "ok", reason = "overflow"),
                   list(y = 2^-537, rss = "ok", sigma = "out_of_range", reason = "underflow"),
                   list(y = 2^-538, rss = "out_of_range", sigma = "out_of_range", reason = "underflow"))) {
    input <- .saraC2TestInput(X, c(0, case$y, 0, 0), b = 0)
    expect_true(all(input$fit$availability$residuals$status == "ok"))
    expect_identical(input$fit$availability$rss$status, case$rss)
    expect_identical(input$fit$availability$sigma2$status, case$sigma)
    failed <- do.call(.saraOlsResidualEnergyCertificate, input)
    expect_identical(failed, list(status = "unavailable", reason = "outside_arithmetic_domain"))
    if (case$rss == "out_of_range") expect_identical(input$fit$availability$rss$reason, case$reason)
    if (case$sigma == "out_of_range") expect_identical(input$fit$availability$sigma2$reason, case$reason)
  }

  half <- .saraC2TestInput(X[1:3, , drop = FALSE], c(0, 2^-537, 0), b = 0)
  expect_identical(half$fit$rss, 2^-1074)
  expect_identical(half$fit$availability$sigma2$reason, "underflow")
  expect_identical(do.call(.saraOlsResidualEnergyCertificate, half)$reason,
                   "outside_arithmetic_domain")

  lossy_y <- .saraC2TestInput(cbind(c(1, 1, 0), c(0, 0, 1)),
                             c(rep(.Machine$double.xmax, 2), 2^-1074), b = c(0, 0))
  expect_identical(do.call(.saraOlsResidualEnergyCertificate, lossy_y)$reason, "recorded_loss")
  lossy_X <- cbind(x = c(2^900, 2^-1074, 0, 0, 0), z = c(0, 1, 1, 0, 0))
  loss <- .saraC2TestInput(lossy_X, c(1.13, 3.271, 2.38, 0, 2^-80))
  expect_identical(do.call(.saraOlsResidualEnergyCertificate, loss)$reason, "recorded_loss")
})

test_that("C.2 retains the C.1 resource boundary and input identity checks", {
  a <- readRDS(testthat::test_path("fixtures", "regression-spec", "R03-T50.rds"))$A0
  input <- .saraC2TestInput(a$X, a$data$y, a$data$id)
  call <- function(...) {
    overrides <- list(...)
    changed <- input
    changed[names(overrides)] <- overrides
    do.call(.saraOlsResidualEnergyCertificate, changed)
  }
  result <- call()
  reserve <- result$residual$estimated_bytes
  expect_identical(call(byte_budget = reserve + 1), result)
  for (limit in c(1, reserve - 1, reserve, Inf))
    expect_identical(call(byte_budget = limit), list(status = "unavailable", reason = "resource_limit"))

  A <- input$retained_design
  changed <- A
  changed[1, 1] <- changed[1, 1] + 1
  expect_identical(call(retained_design = changed)$reason, "input_mismatch")
  expect_identical(call(retained_design = A[, rev(seq_len(ncol(A)))])$reason, "input_mismatch")
  expect_identical(call(y = input$y + 1)$reason, "input_mismatch")
  expect_identical(call(original_id = rev(input$original_id))$reason, "input_mismatch")
  expect_identical(call(fit = list(status = "ok"))$reason, "invalid_context")
  expect_identical(call(b = replace(input$b, 1, 2^-1074))$reason, "outside_arithmetic_domain")
  malformed <- input$fit
  malformed$rss <- 1
  expect_identical(call(fit = malformed)$reason, "invalid_context")
  expect_identical(call(fit = unserialize(serialize(input$fit, NULL))), result)
})
