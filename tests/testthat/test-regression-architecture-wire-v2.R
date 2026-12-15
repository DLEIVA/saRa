test_that("binary64 directed cases are exact", {
    cases <- c("0000000000000000", "41e0000000000000", "c1e0000000000000", "41f0000000000000",
        "3ff0000000000001", "0000000000000001", "8000000000000001", "000fffffffffffff",
        "0010000000000000", "7feffffffffffffe", "7fefffffffffffff", "ffefffffffffffff",
        "bfb999999999999a")
    for (token in cases) {
        positions <- seq.int(1L, 15L, by = 2L)
        expected <- as.raw(strtoi(substring(token, positions, positions + 1L), base = 16L))
        value <- .saraRegressionF64Decode(token)
        expect_identical(writeBin(value, raw(), size = 8L, endian = "big"), expected)
        expect_identical(.saraRegressionF64Encode(value), token)
    }
    expect_identical(.saraRegressionF64Encode(-0), "0000000000000000")
})

test_that("invalid tokens and nonfinite values fail", {
    bad <- list("", "0", "xyz", "3FF0000000000000", "8000000000000000", "7ff0000000000000",
        "fff0000000000000", "7ff8000000000000", NA_character_, 1, c("a", "b"))
    for (token in bad) expect_error(.saraRegressionF64Decode(token), class = "sara_regression_spec_error")
    for (value in list(NA_real_, NaN, Inf, -Inf, 1L)) expect_error(.saraRegressionF64Encode(value),
        class = "sara_regression_spec_error")
})

test_that("random finite binary64 values round-trip", {
    set.seed(20261215)
    tested <- 0L
    while (tested < 1024L) {
        bytes <- as.raw(sample.int(256L, 8L, replace = TRUE) - 1L)
        value <- readBin(bytes, "double", n = 1L, size = 8L, endian = "big")
        if (!is.finite(value) || value == 0)
            next
        token <- .saraRegressionF64Encode(value)
        decoded <- .saraRegressionF64Decode(token)
        expect_identical(writeBin(decoded, raw(), size = 8L, endian = "big"), bytes)
        tested <- tested + 1L
    }
})

test_that("empty specification round-trips", {
    model <- .saraRegressionSpecEmpty("scope-test", "test")$model
    encoded <- .saraRegressionSpecEncodeV2(model)
    expect_identical(encoded$transport_version, 2L)
    expect_identical(encoded$envelope[[1]]$f64, "")
    decoded <- .saraRegressionSpecDecodeV2(encoded$transport_version, encoded$envelope)
    expect_identical(decoded$model, model)
    expect_identical(.saraRegressionSpecEncodeV2(decoded$model), encoded)
})

test_that("unsupported versions are rejected", {
    result <- .saraRegressionSpecDecodeV2(3L, list())
    expect_identical(result$status, "unsupported_version")
    expect_identical(result$code, "unsupported_transport_version")
})
