sys.source(testthat::test_path("fixtures", "regression-spec", "model-fixture.R"),
    envir = environment())

declaration <- .saraRegressionSpecDeclarationEncode(model, bindings)$declaration

context <- list(evaluator = "test-evaluator-v1", row_ids = paste0("row-", seq_len(nrow(data))),
    filter_state = "inactive", filter_mask = NULL, weight_state = "inactive", weights = NULL)

prepare <- function(d = declaration, x = data, c = context) {
    .saraRegressionSpecExecutionPrepare(d, x, c)
}

test_that("execution captures a single coherent input", {
    execution <- prepare()
    expect_identical(execution$status, "resolved_input")
    expect_true(execution$resolution_ready)
    expect_true(execution$context_known)
    captured <- .saraRegressionSpecExecutionInput(execution)
    expect_identical(captured$input$declaration, declaration)
    expect_identical(captured$input$data, data)
    expect_identical(captured$input$context, context)
    expect_false(execution$fit_authorized)
    expect_false(execution$export_authorized)
    expect_false(execution$output_authorized)
})

test_that("capture is independent of later ordinary edits", {
    modified <- data
    execution <- prepare(x = modified)
    modified$X[1L] <- 999
    captured <- .saraRegressionSpecExecutionInput(execution)
    expect_identical(captured$input$data, data)
    expect_false(identical(captured$input$data, modified))
})

test_that("same input never proves host freshness", {
    execution <- prepare()
    result <- .saraRegressionSpecExecutionCompare(execution, declaration, data, context)
    expect_identical(result$status, "same_input")
    expect_true(result$input_equal)
    expect_false(result$revalidation_required)
    expect_identical(result$host_freshness, "unverified")
    expect_false(result$fit_authorized)
    expect_false(result$export_authorized)
    expect_false(result$output_authorized)
})

test_that("even one representable value change invalidates", {
    execution <- prepare()
    modified <- data
    modified$X[1L] <- 1 + .Machine$double.eps
    result <- .saraRegressionSpecExecutionCompare(execution, declaration, modified,
        context)
    expect_identical(result$status, "input_changed")
    expect_false(result$input_equal)
    expect_true(result$revalidation_required)
})

test_that("missing values and row order change the input", {
    execution <- prepare()
    missing <- data
    missing$X[1L] <- NA_real_
    result <- .saraRegressionSpecExecutionCompare(execution, declaration, missing,
        context)
    expect_false(result$input_equal)
    reversed <- data[4:1, ]
    changed_context <- context
    changed_context$row_ids <- rev(context$row_ids)
    result <- .saraRegressionSpecExecutionCompare(execution, declaration, reversed,
        changed_context)
    expect_false(result$input_equal)
    expect_true(result$revalidation_required)
})

test_that("bindings changes invalidate the input", {
    execution <- prepare()
    changed <- declaration
    changed$bindings[[2L]]$name <- "Y"
    result <- .saraRegressionSpecExecutionCompare(execution, changed, data, context)
    expect_false(result$input_equal)
    expect_true(result$revalidation_required)
})

test_that("filter changes invalidate the input", {
    execution <- prepare()
    changed <- context
    changed$filter_state <- "active"
    changed$filter_mask <- c(TRUE, FALSE, TRUE, TRUE)
    result <- .saraRegressionSpecExecutionCompare(execution, declaration, data, changed)
    expect_false(result$input_equal)
    filtered <- prepare(c = changed)
    expect_identical(filtered$provenance$filter_state, "active")
    expect_identical(filtered$provenance$sample_status, "not_established")
})

test_that("active weights are recorded but not applied", {
    execution <- prepare()
    changed <- context
    changed$weight_state <- "active"
    changed$weights <- c(1, 2, 1, 3)
    result <- .saraRegressionSpecExecutionCompare(execution, declaration, data, changed)
    expect_false(result$input_equal)
    weighted <- prepare(c = changed)
    expect_identical(weighted$provenance$weight_state, "active")
    expect_false(weighted$fit_authorized)
    expect_false(weighted$output_authorized)
})

test_that("unknown context cannot be assumed inactive", {
    for (field in c("filter_state", "weight_state")) {
        changed <- context
        changed[[field]] <- "unknown"
        execution <- prepare(c = changed)
        expect_identical(execution$status, "context_unverified")
        expect_false(execution$context_known)
        expect_false(execution$fit_authorized)
    }
})

test_that("invalid contexts fail explicitly", {
    changed <- context
    changed$row_ids[2L] <- changed$row_ids[1L]
    expect_identical(prepare(c = changed)$code, "invalid_row_mapping")
    changed <- context
    changed$filter_state <- "active"
    changed$filter_mask <- c(TRUE, NA, TRUE, TRUE)
    expect_identical(prepare(c = changed)$code, "invalid_filter_mask")
    changed <- context
    changed$weight_state <- "active"
    changed$weights <- c(1, 2)
    expect_identical(prepare(c = changed)$code, "invalid_weight_vector")
    changed <- context
    changed$weights <- rep(1, 4)
    expect_identical(prepare(c = changed)$code, "unexpected_weight_vector")
})

test_that("evaluator changes invalidate the input", {
    execution <- prepare()
    changed <- context
    changed$evaluator <- "test-evaluator-v2"
    result <- .saraRegressionSpecExecutionCompare(execution, declaration, data, changed)
    expect_false(result$input_equal)
    expect_true(result$revalidation_required)
})

test_that("unresolved declarations retain diagnostics", {
    changed <- declaration
    changed$bindings[[2L]]$name <- "missing"
    execution <- prepare(d = changed)
    expect_identical(execution$status, "requires_correction")
    expect_false(execution$resolution_ready)
    expect_setequal(execution$diagnostic$blocked_terms, c("5", "7"))
    expect_false(execution$fit_authorized)
})

test_that("historical results never inherit permissions", {
    execution <- prepare()
    historical <- .saraRegressionSpecExecutionHistorical(execution$provenance)
    expect_identical(historical$status, "historical")
    expect_identical(historical$provenance, execution$provenance)
    expect_true(historical$revalidation_required)
    expect_null(historical$snapshot)
    expect_false(historical$fit_authorized)
    expect_false(historical$export_authorized)
    expect_false(historical$output_authorized)
})

test_that("corrupted captures fail safely", {
    execution <- prepare()
    execution$snapshot <- as.raw(c(1, 2, 3))
    result <- .saraRegressionSpecExecutionInput(execution)
    expect_identical(result$code, "invalid_execution_snapshot")
})
