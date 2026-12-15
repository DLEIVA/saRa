read_fixture <- function(case) {
    envelope <- readRDS(testthat::test_path("fixtures", "regression-spec", paste0(case,
        ".rds")))
    lapply(envelope, function(row) {
        row$n1 <- as.double(row$n1)
        row
    })
}

for (case in c("C01", "C02", "C03", "C04", "C05", "C06", "C09", "C10")) {
    test_that(paste(case, "complete canonical round-trip"), {
        original <- .saraRegressionSpecDecode(read_fixture(case))
        expect_false(is.null(original$model))
        encoded <- .saraRegressionSpecEncodeV2(original$model)
        expect_identical(encoded$transport_version, 2L)
        expect_false(is.null(encoded$envelope))
        expect_true(all(vapply(encoded$envelope, function(row) {
            "f64" %in% names(row) && !"n1" %in% names(row)
        }, logical(1))))
        decoded <- .saraRegressionSpecDecodeV2(2L, encoded$envelope)
        expect_identical(decoded$model, original$model)
        expect_identical(decoded$graph, original$graph)
        expect_identical(decoded$links, original$links)
        expect_identical(decoded$status, original$status)
        expect_identical(.saraRegressionSpecEncodeV2(decoded$model), encoded)
        cat("\n", case, ":", length(encoded$envelope), "records\n")
    })
}

test_that("extreme values survive complex envelopes", {
    original <- .saraRegressionSpecDecode(read_fixture("C06"))
    indexes <- which(vapply(original$model, function(row) row$kind == "number_parameter",
        logical(1)))
    expect_true(length(indexes) > 0L)
    values <- c(2147483648, -2147483648, 4294967296, 1 + .Machine$double.eps, .Machine$double.xmax,
        -.Machine$double.xmax, .Machine$double.xmin, .Machine$double.xmin * .Machine$double.eps,
        -0.1)
    for (value in values) {
        model <- original$model
        model[[indexes[1L]]]$value <- value
        encoded <- .saraRegressionSpecEncodeV2(model)
        expect_false(is.null(encoded$envelope))
        decoded <- .saraRegressionSpecDecodeV2(2L, encoded$envelope)
        expect_false(is.null(decoded$model))
        restored <- decoded$model[[indexes[1L]]]$value
        expect_identical(writeBin(restored, raw(), size = 8L, endian = "big"), writeBin(value,
            raw(), size = 8L, endian = "big"))
    }
})

test_that("damaged envelopes are rejected", {
    model <- .saraRegressionSpecDecode(read_fixture("C06"))$model
    base <- .saraRegressionSpecEncodeV2(model)$envelope
    index <- which(vapply(base, function(row) row$kind == "number_parameter", logical(1)))[1L]
    for (token in c("", "xyz", "7ff0000000000000", "8000000000000000")) {
        damaged <- base
        damaged[[index]]$f64 <- token
        result <- .saraRegressionSpecDecodeV2(2L, damaged)
        expect_identical(result$status, "invalid")
        expect_null(result$model)
    }
    damaged <- base
    damaged[[1L]]$f64 <- "3ff0000000000000"
    result <- .saraRegressionSpecDecodeV2(2L, damaged)
    expect_identical(result$code, "inactive_payload")
    damaged <- base
    damaged[[1L]]$f64 <- NULL
    result <- .saraRegressionSpecDecodeV2(2L, damaged)
    expect_identical(result$status, "invalid")
    expect_identical(.saraRegressionSpecDecodeV2(2L, base)$model, model)
})

test_that("future structural versions remain opaque", {
    model <- .saraRegressionSpecEmpty("scope-test", "test")$model
    encoded <- .saraRegressionSpecEncodeV2(model)
    encoded$envelope[[1L]]$i1 <- 2L
    encoded$envelope[[2L]] <- list(kind = "future-record")
    result <- .saraRegressionSpecDecodeV2(2L, encoded$envelope)
    expect_identical(result$status, "unsupported_version")
    expect_identical(result$field, "header.version")
})
