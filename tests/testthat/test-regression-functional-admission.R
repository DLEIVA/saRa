# The synthetic inputs and binary64 matrices come from sealed F2-E G1 T50.
# The point targets and reference radii come from the R03-A rational replay.
.saraR03T50 <- function() {
  readRDS(testthat::test_path("fixtures", "regression-spec", "R03-T50.rds"))
}

.saraR03T50Input <- function(f) {
  list(model = f$model, bindings = f$bindings, data = f$data,
       original_id = f$data$id, original_ids = f$data$id,
       active = rep(TRUE, nrow(f$data)), byte_budget = 1e8)
}

.saraExpectR03T50Predictions <- function(c3_active) {
  fixtures <- .saraR03T50()
  for (label in names(fixtures)) {
    f <- fixtures[[label]]
    input <- .saraR03T50Input(f)
    captured <- do.call(.saraRegressionBuilderPredictionCapture, input)
    prepared <- .saraRegressionBuilderOriginalProfiles(
      captured, input$byte_budget, include_transfer = TRUE)
    model <- prepared$transfer$models[[f$block]]
    observed <- prepared$blocks[[f$block]]$profiles
    context <- .saraRegressionBuilderFitContext(model, input$byte_budget)
    fit <- unserialize(context$snapshot)$fit
    ordinary_context <- .saraRegressionBuilderFitContext(model, input$byte_budget,
                                                         enable_r02 = FALSE)
    ordinary_fit <- unserialize(ordinary_context$snapshot)$fit

    expect_identical(fit$rank, 13L, info = label)
    expect_true(identical(model$X, f$X, num.eq = FALSE), info = label)
    expect_true(identical(observed$L, f$historical_L, num.eq = FALSE), info = label)
    expect_true(identical(model$X, observed$L, num.eq = FALSE), info = label)
    expected_unavailable <- c(A0 = 9L, C0 = 6L)[[label]]
    retained_na <- fit$retained[is.na(fit$gamma[fit$retained])]
    expect_length(retained_na, expected_unavailable)
    expect_true(all(fit$availability$gamma$status[retained_na] == "precision_insufficient"))
    expect_true(all(fit$resolution$gamma[retained_na] == "precision_insufficient"))
    expect_true(identical(fit[names(ordinary_fit)], ordinary_fit, num.eq = FALSE))
    expect_length(which(is.na(fit$residuals)),
                  if (c3_active) 0L else c(A0 = 11L, C0 = 0L)[[label]])

    current <- do.call(.saraRegressionBuilderPredictionPipeline, input)
    baseline <- do.call(.saraRegressionBuilderPredictionPipeline, c(input, list(enable_r02 = FALSE)))
    expect_identical(current$status, "prediction_pipeline_prepared")
    on <- current$blocks[[f$block]]
    off <- baseline$blocks[[f$block]]
    expect_identical(on$rows$original_id, f$data$id)
    expect_true(all(on$rows$estimable & on$rows$prediction_available))
    expect_false(any(off$rows$prediction_available))
    expect_true(all(off$rows$value_status == "precision_insufficient"))
    changed <- names(on$rows)[!vapply(names(on$rows), function(field)
      identical(on$rows[[field]], off$rows[[field]], num.eq = FALSE), FALSE)]
    expect_identical(changed, c("prediction_available", "prediction", "prediction_status",
                                "value_status", "value_reason", "value_resolution"))
    expect_identical(on$warnings, off$warnings)
    expect_identical(on$input_exclusions, off$input_exclusions)
    expect_identical(on$transform_exclusions, off$transform_exclusions)
    expect_false(current$fit_authorized)
    expect_false(current$output_authorized)
    expect_false(current$execution_context_authorized)

    historical <- .saraRegressionBuilderProfiles(
      captured, f$block, f$data, f$historical_ids, input$byte_budget)
    expect_true(identical(historical$L, f$historical_L, num.eq = FALSE))
    original_rows <- .saraRegressionBuilderEvaluateProfiles(
      model, fit, historical, input$byte_budget)$rows
    expect_identical(original_rows$original_id, f$historical_ids)
    expect_identical(original_rows$value, on$rows$prediction)

    new_ids <- 2000L + seq_along(f$new_x)
    profiles <- .saraRegressionBuilderProfiles(
      captured, f$block, data.frame(x = f$new_x, z = 0), new_ids, input$byte_budget)
    expect_true(identical(profiles$L, f$new_L, num.eq = FALSE))
    expect_false(any(f$new_x %in% f$data$x))
    novel <- .saraRegressionBuilderEvaluateProfiles(model, fit, profiles, input$byte_budget)
    novel_off <- .saraRegressionBuilderEvaluateProfiles(
      model, ordinary_fit, profiles, input$byte_budget)
    expect_identical(novel$status, "profiles_evaluated")
    expect_identical(novel$rows$original_id, new_ids)
    expect_true(all(novel$rows$estimable & novel$rows$available))
    expect_true(all(novel_off$rows$value_status == "precision_insufficient"))
    expect_identical(novel$warnings, novel_off$warnings)
    expect_identical(novel$exclusions, novel_off$exclusions)
    expect_identical(novel$warnings$original_id, rep(new_ids[c(1L, 11L)], 2L))
    expect_identical(novel$warnings$warning,
                     rep(c("outside_analytic_range", "outside_spline_boundary"), each = 2L))

    reopened <- unserialize(serialize(fit, NULL))
    bound <- .saraOlsR02Open(reopened, reopened$r02_bound)
    expect_identical(bound$version, "R02-context-3")
    expect_identical(reopened$r02_bound$version, "R02-bound-2")
    expect_identical(
      .saraRegressionBuilderEvaluateProfiles(model, reopened, profiles, input$byte_budget), novel)
    all_queries <- rbind(observed$L, profiles$L)
    values <- c(on$rows$prediction, novel$rows$value)
    for (i in seq_len(nrow(all_queries))) {
      certificate <- .saraOlsR02Evaluate(bound, all_queries[i, ])
      expect_identical(values[i], certificate$value, info = paste(label, i))
      expect_true(certificate$decision_ratio < 1, info = paste(label, i))
      # Account for rounding the exact rational target to binary64 in the fixture.
      error <- abs(values[i] - f$target[i]) + abs(f$target[i]) * .Machine$double.eps
      expect_true(error <= certificate$error_bound, info = paste(label, i))
      expect_true(error <= f$radius[i], info = paste(label, i))
    }

    if (c3_active) {
      prior_fit <- do.call(.saraRegressionFit,
                           c(model$fit_arguments, list(r02_byte_budget = 32 * 1024^2)))
      if (label == "A0") {
        ordinary_fields <- setdiff(names(prior_fit), c("residuals", "rss", "sigma2",
                                                      "availability", "resolution", "r02_bound"))
        expect_true(identical(fit[ordinary_fields], prior_fit[ordinary_fields], num.eq = FALSE))
        expect_setequal(names(fit$residual_certificate), c("residuals", "rss", "sigma2"))
        still_ordinary <- prior_fit$availability$residuals$status == "ok"
        expect_true(identical(fit$residuals[still_ordinary], prior_fit$residuals[still_ordinary],
                              num.eq = FALSE))
      } else {
        expect_true(identical(fit, prior_fit, num.eq = FALSE))
      }

      historical_off <- .saraRegressionBuilderEvaluateProfiles(
        model, ordinary_fit, historical, input$byte_budget)
      expect_true(all(historical_off$rows$estimable & !historical_off$rows$available))
      expect_true(all(historical_off$rows$value_status == "precision_insufficient"))
      expect_true(all(novel_off$rows$estimable & !novel_off$rows$available))
      prior_novel <- .saraRegressionBuilderEvaluateProfiles(model, prior_fit, profiles,
                                                             input$byte_budget)
      expect_true(identical(novel$rows, prior_novel$rows, num.eq = FALSE))
      expect_identical(novel$warnings, prior_novel$warnings)
      expect_identical(novel$exclusions, prior_novel$exclusions)
      expect_false(context$fit_authorized)
      expect_false(context$output_authorized)
      expect_false(context$execution_context_authorized)
    }
  }
}

test_that("R03 recovers T50 through the original and new profile entry points", {
  # Keep the R03-B prediction-only baseline for these historical checks.
  testthat::local_mocked_bindings(
    .saraOlsRecoverResiduals = function(fit, ...) fit
  )
  .saraExpectR03T50Predictions(c3_active = FALSE)
})

test_that("R03-B prediction certificates coexist with C.3 recovery on both T50 designs", {
  .saraExpectR03T50Predictions(c3_active = TRUE)
})

test_that("R03 refuses inconsistent and unsupported retained gamma states", {
  f <- .saraR03T50()$A0
  fit <- .saraRegressionFit(f$X, f$data$y, f$data$id, 32 * 1024^2)
  i <- fit$retained[is.na(fit$gamma[fit$retained])][1]
  expect_true(.saraOlsR02Eligible(fit))

  for (mutation in c("finite", "nan", "wrong_reason", "no_reason", "resolved",
                     "certified_zero", "ok_missing", "overflow", "underflow",
                     "arithmetic_failure", "response_scaling_loss",
                     "response_transform_loss", "solve_scaling_loss")) {
    changed <- fit
    if (mutation == "finite") changed$gamma[i] <- 1
    if (mutation == "nan") changed$gamma[i] <- NaN
    if (mutation == "wrong_reason") changed$availability$gamma$reason[i] <- "overflow"
    if (mutation == "no_reason") changed$availability$gamma$reason[i] <- NA_character_
    if (mutation %in% c("resolved", "certified_zero")) changed$resolution$gamma[i] <- mutation
    if (mutation == "ok_missing") {
      changed$availability$gamma$status[i] <- "ok"
      changed$availability$gamma$reason[i] <- NA_character_
      changed$resolution$gamma[i] <- "resolved"
    }
    out_of_range <- c("overflow", "underflow", "arithmetic_failure")
    unavailable <- c("response_scaling_loss", "response_transform_loss", "solve_scaling_loss")
    if (mutation %in% c(out_of_range, unavailable)) {
      changed$availability$gamma$status[i] <- if (mutation %in% out_of_range)
        "out_of_range" else "not_available"
      changed$availability$gamma$reason[i] <- mutation
      changed$resolution$gamma[i] <- if (mutation %in% out_of_range) "resolved" else "not_applicable"
      expect_true(.saraOlsIsFit(changed, comparison = TRUE), info = mutation)
    }
    expect_false(.saraOlsR02Eligible(changed), info = mutation)
    expect_null(.saraOlsR02Bind(changed, f$X))
    expect_null(.saraOlsR02Open(changed, fit$r02_bound))
  }
})

test_that("R03 keeps failed query certificates, loss cases and budgets on the ordinary path", {
  f <- .saraR03T50()$A0
  fit <- .saraRegressionFit(f$X, f$data$y, f$data$id, 32 * 1024^2)
  ordinary <- fit
  ordinary$r02_bound <- NULL
  n <- fit$n
  almost_zero <- f$X[1, ] - (fit$fitted[1] / fit$fitted[n]) * f$X[n, ]
  incompatible <- numeric(fit$p)
  incompatible[fit$discarded[1]] <- 1
  L <- rbind(almost_zero, incompatible, f$X[1, ] * 2^401, rep(0, fit$p),
             replace(f$X[1, ], 1, NA_real_))
  fallback <- .saraRegressionEvaluate(fit, L)
  expect_true(fallback$rows[[1]]$estimable)
  expect_identical(fallback$rows[[1]]$value_status, "precision_insufficient")
  expect_false(fallback$rows[[2]]$estimable)
  expect_identical(fallback$rows[[5]]$status, "invalid_input")
  expect_identical(fallback, .saraRegressionEvaluate(ordinary, L))
  expect_null(.saraOlsR02Bind(ordinary, f$X, byte_budget = 1L))
  expect_null(.saraOlsR02Open(fit, fit$r02_bound, byte_budget = fit$r02_bound$estimated_bytes))
  expect_identical(.saraRegressionFit(f$X, f$data$y, f$data$id, 1L), ordinary)

  for (diagnostic in c("normalization_loss", "response_scaling_loss",
                       "response_transform_loss", "solve_scaling_loss")) {
    with_loss <- ordinary
    with_loss$diagnostics[[diagnostic]][1] <- 1L
    expect_true(.saraOlsIsFit(with_loss, comparison = TRUE), info = diagnostic)
    expect_false(.saraOlsR02Eligible(with_loss), info = diagnostic)
  }
  lossy_X <- f$X
  lossy_X[1:2, 2] <- c(2^900, 2^-1074)
  lossy_fit <- .saraRegressionFit(lossy_X, f$data$y, f$data$id, 32 * 1024^2)
  expect_true(any(lossy_fit$diagnostics$normalization_loss > 0L))
  expect_null(lossy_fit$r02_bound)
  expect_identical(lossy_fit, .saraRegressionFit(lossy_X, f$data$y, f$data$id))

  for (y in list(f$data$y * 2^450, f$data$y * 2^-450,
                 replace(f$data$y * 2^900, 1, 2^-1074))) {
    bounded <- .saraRegressionFit(f$X, y, f$data$id, 32 * 1024^2)
    expect_null(bounded$r02_bound)
    expect_identical(bounded, .saraRegressionFit(f$X, y, f$data$id))
  }
})

test_that("R03 rejects stale fit and model identities and incompatible context versions", {
  f <- .saraR03T50()$A0
  fit <- .saraRegressionFit(f$X, f$data$y, f$data$id, 32 * 1024^2)
  changed_fits <- list(
    response = .saraRegressionFit(f$X, f$data$y + 1, f$data$id),
    design = .saraRegressionFit(f$X * 2, f$data$y, f$data$id),
    ids = .saraRegressionFit(f$X, f$data$y, rev(f$data$id)),
    order = .saraRegressionFit(f$X[, rev(seq_len(fit$p))], f$data$y, f$data$id))
  for (name in names(changed_fits)) {
    changed <- changed_fits[[name]]
    expect_true(.saraOlsR02Eligible(changed), info = name)
    expect_null(.saraOlsR02Open(changed, fit$r02_bound))
  }
  wrapper <- fit$r02_bound
  wrapper$version <- "R02-bound-1"
  expect_null(.saraOlsR02Open(fit, wrapper))
  wrapper <- fit$r02_bound
  payload <- unserialize(wrapper$snapshot)
  payload$context$version <- "R02-context-2"
  wrapper$snapshot <- wrapper$reference_bytes <- serialize(payload, NULL, version = 3)
  expect_null(.saraOlsR02Open(fit, wrapper))
  wrapper <- fit$r02_bound
  wrapper$snapshot <- wrapper$reference_bytes <- as.raw(1:10)
  expect_null(.saraOlsR02Open(fit, wrapper))

  input <- .saraR03T50Input(f)
  captured <- do.call(.saraRegressionBuilderPredictionCapture, input)
  prepared <- .saraRegressionBuilderOriginalProfiles(
    captured, input$byte_budget, include_transfer = TRUE)
  model <- prepared$transfer$models[[f$block]]
  block <- prepared$blocks[[f$block]]
  context <- .saraRegressionBuilderFitContext(model, input$byte_budget)
  model$X[1, fit$discarded[1]] <- model$X[1, fit$discarded[1]] + 1
  model$fit_arguments$X <- model$X
  opened <- .saraRegressionBuilderPredictionContextRows(block, model, context, input$byte_budget)
  expect_identical(opened$code, "fit_context_model_mismatch")
})

test_that("R03 evaluates the projected target of a near-cutoff design", {
  # The discarded direction has a small component orthogonal to the retained
  # column space. A training row therefore need not predict its retained fit.
  delta <- 2^-24
  x <- c(1, 1, 0, 0, 0)
  z <- c(0, 1, 1, 0, 0)
  weak <- c(0, 0, 0, 1, -1)
  X <- cbind(x, z, x + delta * weak)
  y <- c(1.13, 3.271, 2.38, 1.81, 0.271)
  fit <- .saraRegressionFit(X, y, seq_along(y))
  expect_identical(fit$rank, 2L)
  expect_gt(abs(qr.R(fit$qr)[3, 3]), 0)
  expect_lt(abs(qr.R(fit$qr)[3, 3] / qr.R(fit$qr)[1, 1]), fit$tolerance)

  # Force the schema-consistent missing state to exercise the newly admitted
  # route on this design without depending on incidental coefficient error.
  fit$gamma[fit$retained] <- NA_real_
  fit$availability$gamma$status[fit$retained] <- "precision_insufficient"
  fit$availability$gamma$reason[fit$retained] <- "precision_insufficient"
  fit$resolution$gamma[fit$retained] <- "precision_insufficient"
  fit$r02_bound <- .saraOlsR02Bind(fit, X)
  context <- .saraOlsR02Open(fit, fit$r02_bound)
  expect_true(is.list(context))

  # A nonzero query almost on the row space, made from training rows.
  query <- X[1, ] + 2 * X[4, ]
  ordinary <- fit
  ordinary$r02_bound <- NULL
  old <- .saraRegressionEvaluate(ordinary, query)$rows[[1]]
  new <- .saraRegressionEvaluate(fit, query)$rows[[1]]
  expect_true(old$estimable)
  expect_identical(old$value_status, "precision_insufficient")
  expect_identical(new$value_status, "ok")
  certificate <- .saraOlsR02Evaluate(context, query)

  scale <- fit$scales$max_abs * fit$scales$l2
  Z <- sweep(X, 2, scale, "/")
  A <- Z[, fit$retained, drop = FALSE]
  M <- crossprod(A, Z)
  g <- numeric(fit$p)
  g[fit$retained] <- qr.solve(A, y)
  beta <- qr.fitted(qr(t(M)), g)
  target <- sum(query / scale * beta)
  fit_combination <- fit$fitted[1] + 2 * fit$fitted[4]
  expect_gt(abs(target - fit_combination), 1e-8)
  expect_lte(abs(new$value - target), certificate$error_bound)
  expect_lt(certificate$decision_ratio, 1)

  # Construct directions just inside and outside D63 around the stored row basis.
  V <- fit$row_basis
  accepted_direction <- V[, 1]
  axis <- as.numeric(seq_len(fit$p) == fit$discarded[1])
  null_axis <- axis - drop(V %*% crossprod(V, axis))
  null_axis <- null_axis / sqrt(sum(null_axis^2))
  near_boundary <- rbind((accepted_direction + 0.99 * fit$tolerance * null_axis) * scale,
                         (accepted_direction + 1.01 * fit$tolerance * null_axis) * scale)
  classified <- .saraRegressionEstimability(ordinary, near_boundary)$rows
  values <- .saraRegressionEvaluate(fit, near_boundary)$rows
  expect_true(classified[[1]]$estimable)
  expect_false(classified[[2]]$estimable)
  expect_identical(Map(function(value, geometry) value[names(geometry)],
                       values, classified), classified)
  expect_identical(values[[2]], .saraRegressionEvaluate(ordinary, near_boundary)$rows[[2]])
})
