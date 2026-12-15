read_fixture <- function(case) {
    readRDS(testthat::test_path("fixtures", "regression-spec", paste0(case, ".rds")))
}

test_that("migration requires explicit authorization", {
    base <- read_fixture("C06")
    before <- serialize(base, NULL)
    result <- .saraRegressionSpecMigrateV1(base)
    expect_identical(result$status, "migration_required")
    expect_identical(result$code, "legacy_provenance_unverified")
    expect_null(result$envelope)
    expect_identical(serialize(base, NULL), before)
    for (value in list(NA, NULL, 1, "TRUE")) {
        result <- .saraRegressionSpecMigrateV1(base, verified = value)
        expect_identical(result$code, "invalid_migration_authorization")
    }
})

for (case in c("C01", "C02", "C03", "C04", "C05", "C06", "C09", "C10")) {
    test_that(paste(case, "explicit migration"), {
        base <- read_fixture(case)
        before <- serialize(base, NULL)
        normalized <- lapply(base, function(row) {
            row$n1 <- as.double(row$n1)
            row
        })
        original <- .saraRegressionSpecDecode(normalized)
        expect_false(is.null(original$model))
        migrated <- .saraRegressionSpecMigrateV1(base, verified = TRUE)
        expect_identical(migrated$transport_version, 2L)
        expect_false(is.null(migrated$envelope))
        restored <- .saraRegressionSpecDecodeV2(2L, migrated$envelope)
        expect_identical(restored, original)
        expect_identical(serialize(base, NULL), before)
    })
}

test_that("historical invalid fixtures remain rejected", {
    expected <- c(C00 = "invalid_envelope", C07 = "invalid_discriminant", C08 = "unsupported_version")
    for (case in names(expected)) {
        base <- read_fixture(case)
        before <- serialize(base, NULL)
        result <- .saraRegressionSpecMigrateV1(base, verified = TRUE)
        expect_identical(result$code, unname(expected[[case]]))
        expect_null(result$envelope)
        expect_identical(serialize(base, NULL), before)
    }
})

test_that("detectable numerical corruption is rejected", {
    base <- read_fixture("C06")
    index <- which(vapply(base, function(row) row$kind == "number_parameter", logical(1)))[1L]
    for (value in list(NA_integer_, NA_real_, Inf, -Inf, NaN, "1")) {
        damaged <- base
        damaged[[index]]$n1 <- value
        result <- .saraRegressionSpecMigrateV1(damaged, verified = TRUE)
        expect_identical(result$code, "invalid_legacy_number")
        expect_null(result$envelope)
    }
})
