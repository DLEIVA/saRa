sys.source(testthat::test_path("fixtures", "regression-spec", "model-fixture.R"),
    envir = environment())

test_that("exact Unicode names resolve without normalization", {
    for (name in c("Edad del participante", "变量", "género", "X (centrada)",
        "X:Y", "X^2", "X+Z")) {
        modified <- data
        names(modified)[2L] <- name
        selected <- bindings
        selected[[2L]]$name <- name
        result <- .saraRegressionSpecResolve(model, selected, modified)
        expect_true(result$resolution_ready)
        expect_identical(result$bindings[["2"]]$name, name)
        expect_identical(result$effective_columns[["2"]], 2L)
    }
})

test_that("column permutation preserves conceptual bindings", {
    modified <- data[c("F", "Y", "X")]
    result <- .saraRegressionSpecResolve(model, bindings, modified)
    expect_true(result$resolution_ready)
    expect_identical(unname(result$effective_columns), c(2L, 3L, 1L))
    expect_identical(result$model, model)
})

test_that("missing response blocks readiness", {
    modified <- data
    modified$Y <- NULL
    result <- .saraRegressionSpecResolve(model, bindings, modified)
    expect_false(result$resolution_ready)
    expect_identical(result$bindings[["1"]]$reason, "missing_column")
    expect_identical(result$semantic_states[["2"]], "resolved")
    expect_false(result$fit_authorized)
})

test_that("incompatible response blocks readiness", {
    modified <- data
    modified$Y <- factor(modified$Y)
    result <- .saraRegressionSpecResolve(model, bindings, modified)
    expect_false(result$resolution_ready)
    expect_identical(result$semantic_states[["1"]], "incompatible")
    expect_false(result$fit_authorized)
})

test_that("unobserved declared levels remain structurally valid", {
    modified <- data
    modified$F <- factor(rep("a", nrow(data)), levels = c("a", "b"))
    result <- .saraRegressionSpecResolve(model, bindings, modified)
    expect_true(result$resolution_ready)
    expect_identical(result$bindings[["3"]]$levels, c("a", "b"))
    expect_false(result$fit_authorized)
})

test_that("empty data retains metadata but cannot authorize fit", {
    result <- .saraRegressionSpecResolve(model, bindings, data[FALSE, ])
    expect_identical(result$status, "resolved")
    expect_false(result$fit_authorized)
    expect_identical(result$model, model)
})

test_that("case changes never trigger fuzzy matching", {
    modified <- data
    names(modified)[2L] <- "x"
    result <- .saraRegressionSpecResolve(model, bindings, modified)
    expect_identical(result$semantic_states[["2"]], "pending")
    expect_false(result$resolution_ready)
})

test_that("invalid bindings do not mutate inputs", {
    before_model <- serialize(model, NULL)
    before_data <- serialize(data, NULL)
    before_bindings <- serialize(bindings, NULL)
    bad <- c(bindings, bindings[1L])
    result <- .saraRegressionSpecResolve(model, bad, data)
    expect_identical(result$code, "duplicate_binding")
    expect_identical(serialize(model, NULL), before_model)
    expect_identical(serialize(data, NULL), before_data)
    expect_identical(serialize(bindings, NULL), before_bindings)
})

test_that("historical link names cannot replace active selectors", {
    historical <- model
    historical[[1L]]$counter <- "11"
    index <- which(vapply(historical, function(row) row$kind == "variable" && identical(row$id,
        "2"), logical(1)))
    historical[[index]]$link <- "11"
    historical <- c(historical, list(list(kind = "link", id = "11", variable = "2",
        name = "X", physical_id = "2", declared_type = "numeric", origin = "test",
        authorized = TRUE), list(kind = "event", operation = "op1", position = 11L,
        target = "11", change = "create")))
    checked <- .saraRegressionSpecValidate(historical)
    expect_false(is.null(checked$model))
    result <- .saraRegressionSpecResolve(historical, bindings[-2L], data)
    expect_identical(result$physical_identity[["2"]], "uncertain")
    expect_identical(result$semantic_states[["2"]], "pending")
    expect_identical(result$bindings[["2"]]$reason, "unselected")
    expect_false(result$resolution_ready)
})
