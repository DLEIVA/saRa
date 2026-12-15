model <- .saraRegressionSpecEmpty("scope-test", "test")$model

encoded <- .saraRegressionSpecEncodeV2(model)

current <- encoded[c("transport_version", "envelope")]

legacy <- .saraRegressionSpecEncode(model)$envelope

test_that("current transport takes precedence", {
    result <- .saraRegressionSpecReadTransport(current = current, legacy = legacy,
        current_present = TRUE, legacy_present = TRUE)
    expect_identical(result$model, model)
    expect_identical(result$status, "valid")
})

test_that("absent current requires explicit migration", {
    result <- .saraRegressionSpecReadTransport(legacy = legacy, legacy_present = TRUE)
    expect_identical(result$status, "migration_required")
    expect_null(result$model)
})

test_that("invalid current never falls back", {
    bad_cases <- list(NULL, list(), list(transport_version = "2"), list(transport_version = 2L),
        list(transport_version = 2L, envelope = list()), list(transport_version = 2L,
            envelope = current$envelope, extra = TRUE))
    for (bad in bad_cases) {
        result <- .saraRegressionSpecReadTransport(current = bad, legacy = legacy,
            current_present = TRUE, legacy_present = TRUE)
        expect_identical(result$status, "invalid")
        expect_null(result$model)
    }
})

test_that("future transport remains opaque", {
    future <- list(transport_version = 3L, unknown_payload = list("opaque"))
    before <- serialize(future, NULL)
    result <- .saraRegressionSpecReadTransport(current = future, legacy = legacy,
        current_present = TRUE, legacy_present = TRUE)
    expect_identical(result$status, "unsupported_version")
    expect_null(result$model)
    expect_identical(serialize(future, NULL), before)
})

test_that("absence and presence flags are explicit", {
    expect_identical(.saraRegressionSpecReadTransport()$status, "absent")
    for (flag in list(NA, NULL, 1L, "TRUE")) {
        result <- .saraRegressionSpecReadTransport(current_present = flag)
        expect_identical(result$code, "invalid_transport_presence")
    }
})

test_that("unknown structural version blocks fallback", {
    future <- current
    future$envelope[[1L]]$i1 <- 2L
    result <- .saraRegressionSpecReadTransport(current = future, legacy = legacy,
        current_present = TRUE, legacy_present = TRUE)
    expect_identical(result$status, "unsupported_version")
    expect_identical(result$field, "header.version")
    expect_null(result$model)
})
