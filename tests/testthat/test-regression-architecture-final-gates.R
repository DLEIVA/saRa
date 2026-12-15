sys.source(testthat::test_path("fixtures", "regression-spec", "model-fixture.R"),
    envir = environment())

declaration <- .saraRegressionSpecDeclarationEncode(model, bindings)$declaration

context <- list(evaluator = "test-gates-v1", row_ids = as.character(seq_len(nrow(data))),
    filter_state = "inactive", filter_mask = NULL, weight_state = "inactive", weights = NULL)

test_that("integrated declaration takes precedence", {
    result <- .saraRegressionSpecDeclarationRead(current = declaration, current_present = TRUE,
        legacy_present = TRUE)
    expect_identical(result$status, "decoded")
    expect_identical(result$model, model)
    expect_identical(result$bindings, bindings)
})

test_that("invalid current blocks legacy fallback", {
    for (bad in list(NULL, list(), list(transport_version = 2L), c(declaration, list(extra = TRUE)))) {
        result <- .saraRegressionSpecDeclarationRead(current = bad, current_present = TRUE,
            legacy_present = TRUE)
        expect_identical(result$status, "invalid")
        expect_null(result$model)
    }
})

test_that("unknown versions remain opaque", {
    future <- list(transport_version = 3L, unknown_payload = TRUE)
    before <- serialize(future, NULL)
    result <- .saraRegressionSpecDeclarationRead(current = future, current_present = TRUE,
        legacy_present = TRUE)
    expect_identical(result$status, "unsupported_version")
    expect_null(result$model)
    expect_identical(serialize(future, NULL), before)
})

test_that("legacy requires explicit migration", {
    result <- .saraRegressionSpecDeclarationRead(legacy_present = TRUE)
    expect_identical(result$status, "migration_required")
    expect_null(result$model)
    expect_identical(.saraRegressionSpecDeclarationRead()$status, "absent")
})

test_that("active weights explicitly block execution", {
    weighted <- context
    weighted$weight_state <- "active"
    weighted$weights <- c(1, 2, 1, 3)
    result <- .saraRegressionSpecExecutionPrepare(declaration, data, weighted)
    expect_identical(result$status, "unsupported_active_weights")
    expect_true("active_weights_unsupported" %in% result$execution_blockers)
    expect_true(result$resolution_ready)
    expect_true(result$context_known)
    expect_false(result$fit_authorized)
    expect_false(result$export_authorized)
    expect_false(result$output_authorized)
})

test_that("unknown weights cannot be assumed inactive", {
    unknown <- context
    unknown$weight_state <- "unknown"
    result <- .saraRegressionSpecExecutionPrepare(declaration, data, unknown)
    expect_identical(result$status, "context_unverified")
    expect_true("context_unverified" %in% result$execution_blockers)
    expect_false(result$fit_authorized)
})

test_that("inactive weights retain the normal status", {
    result <- .saraRegressionSpecExecutionPrepare(declaration, data, context)
    expect_identical(result$status, "resolved_input")
    expect_length(result$execution_blockers, 0)
    expect_false(result$fit_authorized)
})

test_that("multiple blockers remain visible", {
    invalid <- declaration
    invalid$bindings[[2L]]$name <- "missing"
    weighted <- context
    weighted$weight_state <- "active"
    weighted$weights <- rep(1, nrow(data))
    result <- .saraRegressionSpecExecutionPrepare(invalid, data, weighted)
    expect_identical(result$status, "requires_correction")
    expect_setequal(result$execution_blockers, c("unresolved_specification", "active_weights_unsupported"))
    expect_false(result$fit_authorized)
})
