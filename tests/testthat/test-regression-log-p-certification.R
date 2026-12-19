
# F3-C.1-C3-B4-R4-B-R3.
# Maintainer decisions LP-R01--LP-R07.
# log-p has its own relative objective of 1e-5.
# Other inference objectives remain unchanged.

sara_lp_test_bounds <- function(center, radius) {
    list(
        center = .saraOlsParts(center, 0),
        lower = .saraOlsParts(
            center * (1 - radius), 0
        ),
        upper = .saraOlsParts(
            center * (1 + radius), 0
        )
    )
}

sara_lp_test_legacy_tail <- function() {
    f <- .saraInferenceTail
    txt <- paste(
        deparse(body(f), width.cutoff = 500L),
        collapse = "\n"
    )
    pattern <- paste0(
        ".saraInferenceReport",
        "(log_bounds, 1e-05)"
    )
    if (!grepl(pattern, txt, fixed = TRUE)) {
        pattern <- paste0(
            ".saraInferenceReport",
            "(log_bounds, 1e-5)"
        )
    }
    stopifnot(
        grepl(pattern, txt, fixed = TRUE)
    )
    txt <- sub(
        pattern,
        ".saraInferenceReport(log_bounds)",
        txt,
        fixed = TRUE
    )
    body(f) <- parse(text = txt)[[1L]]
    f
}

test_that("LP01: generic inference objective remains 1e-6", {

    expect_equal(
        formals(.saraInferenceReport)$relative,
        1e-6
    )

    for (radius in c(
        0, 0.5e-6, 2e-6, 5e-6, 20e-6
    )) {

        for (center in c(1, 100, 1e100)) {

            bounds <- sara_lp_test_bounds(
                center, radius
            )

            generic <- .saraInferenceReport(
                bounds
            )

            explicit <- .saraInferenceReport(
                bounds, 1e-6
            )

            expect_identical(
                generic, explicit
            )

            expect_identical(
                generic$available,
                radius < 1e-6
            )
        }
    }
})

test_that("LP02: log-p certification has an independent boundary", {

    for (center in c(
        -0.01, -1, -100, -1000
    )) {

        for (radius in c(
            0.5e-6, 0.9e-6,
            1.1e-6, 5e-6,
            9.9e-6, 10.1e-6,
            20e-6
        )) {

            # Negative center requires reversed
            # multiplicative endpoints.

            bounds <- list(
                center = .saraOlsParts(
                    center, 0
                ),
                lower = .saraOlsParts(
                    center * (1 + radius), 0
                ),
                upper = .saraOlsParts(
                    center * (1 - radius), 0
                )
            )

            old <- .saraInferenceReport(
                bounds
            )

            new <- .saraInferenceReport(
                bounds, 1e-5
            )

            expect_identical(
                old$available,
                radius < 1e-6
            )

            expect_identical(
                new$available,
                radius < 1e-5
            )

            if (isTRUE(old$available)) {
                expect_identical(new, old)
            }

            if (isTRUE(new$available)) {

                expect_equal(
                    new$value,
                    center,
                    tolerance = 1e-14
                )

            } else {

                expect_identical(
                    new$reason,
                    "relative_uncertainty"
                )
            }
        }
    }
})

test_that("LP03: t and F tails preserve p and decisions", {

    legacy <- sara_lp_test_legacy_tail()

    recovered <- c(t = 0L, F = 0L)

    for (df in c(20L, 100L, 1000L, 1998L)) {

        for (q in list(NULL, 1L, 2L, 5L)) {

            for (center in c(
                0.01, 0.5, 2, 10,
                100, 1000, 10000
            )) {

                for (radius in c(
                    0, 0.5e-6, 3e-6,
                    8e-6, 30e-6
                )) {

                    bounds <- sara_lp_test_bounds(
                        center, radius
                    )

                    old <- legacy(
                        bounds, df, .05, q
                    )

                    new <- .saraInferenceTail(
                        bounds, df, .05, q
                    )

                    expect_identical(
                        new$p, old$p
                    )

                    expect_identical(
                        new$decision,
                        old$decision
                    )

                    if (isTRUE(
                        old$log_p$available
                    )) {

                        expect_identical(
                            new$log_p,
                            old$log_p
                        )
                    }

                    if (isTRUE(
                        new$log_p$available
                    )) {

                        ref <- if (is.null(q)) {

                            log(2) + stats::pt(
                                center, df,
                                lower.tail = FALSE,
                                log.p = TRUE
                            )

                        } else {

                            stats::pf(
                                center, q, df,
                                lower.tail = FALSE,
                                log.p = TRUE
                            )
                        }

                        expect_true(
                            is.finite(ref)
                        )

                        expect_lte(
                            abs(
                                (new$log_p$value -
                                    ref) / ref
                            ),
                            1e-5
                        )

                        if (!isTRUE(
                            old$log_p$available
                        )) {

                            family <- if (
                                is.null(q)
                            ) "t" else "F"

                            recovered[family] <-
                                recovered[family] + 1L
                        }
                    }
                }
            }
        }
    }

    expect_gt(recovered[["t"]], 0L)
    expect_gt(recovered[["F"]], 0L)
})

test_that("LP04: extreme tails retain independent log-p", {

    legacy <- sara_lp_test_legacy_tail()

    for (f in c(1500, 3000, 10000)) {

        for (radius in c(
            0, 2e-6, 5e-6
        )) {

            bounds <- sara_lp_test_bounds(
                f, radius
            )

            old <- legacy(
                bounds, 1998L, .05, 2L
            )

            new <- .saraInferenceTail(
                bounds, 1998L, .05, 2L
            )

            ref <- -(1998 / 2) *
                log1p(2 * f / 1998)

            expect_lt(ref, -1075 * log(2))

            expect_false(new$p$available)

            expect_true(
                new$log_p$available
            )

            expect_lte(
                abs(
                    (new$log_p$value - ref) /
                        ref
                ),
                1e-5
            )

            expect_identical(
                new$p, old$p
            )

            expect_identical(
                new$decision,
                old$decision
            )

            expect_identical(
                new$decision$status,
                "resolved"
            )

            expect_true(
                new$decision$reject
            )
        }
    }
})

test_that("LP05: decisions near alpha remain independent", {

    legacy <- sara_lp_test_legacy_tail()

    for (alpha in c(.01, .05, .10)) {

        for (df in c(20L, 100L, 1998L)) {

            for (q in list(NULL, 1L, 2L, 5L)) {

                cutoff <- if (is.null(q)) {

                    stats::qt(
                        alpha / 2, df,
                        lower.tail = FALSE
                    )

                } else {

                    stats::qf(
                        alpha, q, df,
                        lower.tail = FALSE
                    )
                }

                for (shift in c(
                    -1e-4, 0, 1e-4
                )) {

                    bounds <- sara_lp_test_bounds(
                        cutoff * (1 + shift),
                        2e-6
                    )

                    old <- legacy(
                        bounds, df, alpha, q
                    )

                    new <- .saraInferenceTail(
                        bounds, df, alpha, q
                    )

                    expect_identical(
                        new$p, old$p
                    )

                    expect_identical(
                        new$decision,
                        old$decision
                    )

                    if (shift == 0) {

                        expect_identical(
                            new$decision$status,
                            "unresolved"
                        )

                    } else {

                        expect_identical(
                            new$decision$status,
                            "resolved"
                        )

                        expect_identical(
                            new$decision$reject,
                            shift > 0
                        )
                    }
                }
            }
        }
    }
})
