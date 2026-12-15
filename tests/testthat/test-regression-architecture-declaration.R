sys.source(testthat::test_path("fixtures", "regression-spec", "model-fixture.R"),
    envir = environment())

encoded <- .saraRegressionSpecDeclarationEncode(model, bindings)

declaration <- encoded$declaration

test_that("integrated declaration round-trips", {
    expect_identical(encoded$status, "declared")
    expect_identical(declaration$transport_version, 2L)
    decoded <- .saraRegressionSpecDeclarationDecode(declaration)
    expect_identical(decoded$status, "decoded")
    expect_identical(decoded$model, model)
    expect_identical(decoded$bindings, bindings)
    expect_identical(.saraRegressionSpecDeclarationEncode(decoded$model, decoded$bindings),
        encoded)
})

test_that("integrated resolution equals isolated R2", {
    result <- .saraRegressionSpecDeclarationResolve(declaration, data)
    reference <- .saraRegressionSpecResolve(model, bindings, data)
    expect_identical(result, reference)
    expect_true(result$resolution_ready)
    expect_false(result$fit_authorized)
})

test_that("binding order is canonical", {
    reordered <- .saraRegressionSpecDeclarationEncode(model, rev(bindings))
    expect_identical(reordered, encoded)
})

test_that("incomplete declarations remain repairable", {
    incomplete <- .saraRegressionSpecDeclarationEncode(model, bindings[-2L])
    expect_identical(incomplete$status, "declared")
    result <- .saraRegressionSpecDeclarationResolve(incomplete$declaration, data)
    expect_identical(result$status, "unresolved")
    expect_identical(result$model, model)
    expect_setequal(result$blocked_terms, c("5", "7"))
    expect_false(result$resolution_ready)
    expect_false(result$fit_authorized)
})

test_that("empty declarations are preserved", {
    empty <- .saraRegressionSpecEmpty("empty-scope", "test")$model
    stored <- .saraRegressionSpecDeclarationEncode(empty, list())
    result <- .saraRegressionSpecDeclarationResolve(stored$declaration, data)
    expect_identical(result$model, empty)
    expect_false(result$resolution_ready)
    expect_false(result$fit_authorized)
})

test_that("dataset changes never rewrite declarations", {
    before <- serialize(declaration, NULL)
    modified <- data
    modified$X <- NULL
    result <- .saraRegressionSpecDeclarationResolve(declaration, modified)
    expect_identical(result$status, "unresolved")
    expect_identical(serialize(declaration, NULL), before)
    expect_identical(result$model, model)
})

test_that("renaming updates only active bindings", {
    renamed <- declaration
    renamed$bindings[[2L]]$name <- "X nueva"
    modified <- data
    names(modified)[2L] <- "X nueva"
    result <- .saraRegressionSpecDeclarationResolve(renamed, modified)
    expect_true(result$resolution_ready)
    expect_identical(result$model, model)
    expect_identical(renamed$envelope, declaration$envelope)
    expect_identical(result$bindings[["2"]]$name, "X nueva")
})

test_that("corrupted envelope blocks resolution", {
    damaged <- declaration
    damaged$envelope[[1L]]$f64 <- "3ff0000000000000"
    result <- .saraRegressionSpecDeclarationResolve(damaged, data)
    expect_identical(result$status, "invalid")
    expect_identical(result$code, "inactive_payload")
    expect_null(result$model)
})

test_that("duplicate and unknown bindings are rejected", {
    for (bad in list(c(bindings, bindings[1L]), c(bindings, list(list(variable = "999",
        name = "X"))))) {
        result <- .saraRegressionSpecDeclarationEncode(model, bad)
        expect_identical(result$status, "invalid")
        expect_null(result$declaration)
        damaged <- declaration
        damaged$bindings <- bad
        result <- .saraRegressionSpecDeclarationDecode(damaged)
        expect_identical(result$status, "invalid")
        expect_null(result$model)
    }
})

test_that("future declarations remain opaque", {
    future <- list(transport_version = 3L, unknown_payload = list("opaque"))
    before <- serialize(future, NULL)
    result <- .saraRegressionSpecDeclarationResolve(future, data)
    expect_identical(result$status, "unsupported_version")
    expect_null(result$model)
    expect_identical(serialize(future, NULL), before)
})

test_that("incomplete or unexpected fields fail safely", {
    for (damaged in list(NULL, list(), declaration[c("transport_version", "envelope")],
        c(declaration, list(extra = TRUE)))) {
        result <- .saraRegressionSpecDeclarationDecode(damaged)
        expect_identical(result$status, "invalid")
        expect_null(result$model)
    }
})
