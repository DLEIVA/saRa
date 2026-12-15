sys.source(testthat::test_path("fixtures", "regression-spec", "model-fixture.R"),
    envir = environment())

test_that("response and predictor cannot share a column", {
    modified <- bindings
    modified[[2L]]$name <- "Y"
    result <- .saraRegressionSpecResolve(model, modified, data)
    expect_false(result$resolution_ready)
    expect_identical(result$bindings[["1"]]$reason, "response_predictor_collision")
    expect_identical(result$bindings[["2"]]$reason, "response_predictor_collision")
    expect_setequal(result$blocked_terms, c("5", "7"))
    expect_setequal(result$blocked_requests, c("8", "10"))
    expect_false(result$fit_authorized)
    expect_identical(result$model, model)
})

test_that("multiple predictors cannot duplicate identity", {
    modified <- model
    modified[[1L]]$counter <- "11"
    modified <- c(modified, list(list(kind = "variable", id = "11", label = "Another X",
        role = "covariate"), list(kind = "event", operation = "op1", position = 11L,
        target = "11", change = "create")))
    selected <- c(bindings, list(list(variable = "11", name = "X")))
    result <- .saraRegressionSpecResolve(modified, selected, data)
    expect_false(result$resolution_ready)
    expect_identical(result$bindings[["2"]]$reason, "duplicate_predictor_binding")
    expect_identical(result$bindings[["11"]]$reason, "duplicate_predictor_binding")
    expect_identical(result$bindings[["1"]]$status, "resolved")
    expect_false(result$fit_authorized)
})

test_that("auxiliary roles may reuse predictor columns", {
    modified <- model
    modified[[1L]]$counter <- "11"
    modified <- c(modified, list(list(kind = "variable", id = "11", label = "Order",
        role = "order_by"), list(kind = "event", operation = "op1", position = 11L,
        target = "11", change = "create")))
    selected <- c(bindings, list(list(variable = "11", name = "X")))
    result <- .saraRegressionSpecResolve(modified, selected, data)
    expect_true(result$resolution_ready)
    expect_identical(result$effective_columns[["2"]], 2L)
    expect_identical(result$effective_columns[["11"]], 2L)
})

test_that("future legacy versions remain opaque", {
    envelope <- list(list(kind = "header", i1 = 2L), list(unknown_future_payload = TRUE))
    before <- serialize(envelope, NULL)
    result <- .saraRegressionSpecMigrateV1(envelope, verified = TRUE)
    expect_identical(result$status, "unsupported_version")
    expect_identical(result$field, "header.version")
    expect_null(result$envelope)
    expect_identical(serialize(envelope, NULL), before)
})
