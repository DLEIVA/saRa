make_model <- function() {
    roots <- list(list(kind = "variable", id = "1", label = "Y", role = "response"),
        list(kind = "variable", id = "2", label = "X", role = "covariate"), list(kind = "variable",
            id = "3", label = "F", role = "factor", reference = "a", level_count = 2L),
        list(kind = "block", id = "4", position = 1L, label = "Block 1"), list(kind = "term",
            id = "5", family = "original"), list(kind = "term", id = "6", family = "original"),
        list(kind = "term", id = "7", family = "interaction"), list(kind = "request",
            id = "8", block = "4", term = "5", position = 1L, origin = "test"), list(kind = "request",
            id = "9", block = "4", term = "6", position = 2L, origin = "test"), list(kind = "request",
            id = "10", block = "4", term = "7", position = 3L, origin = "test"))
    levels <- list(list(kind = "level", owner = "3", position = 1L, value = "a"),
        list(kind = "level", owner = "3", position = 2L, value = "b"))
    operands <- list(list(kind = "operand", owner = "5", position = 1L, target = "2"),
        list(kind = "operand", owner = "6", position = 1L, target = "3"), list(kind = "operand",
            owner = "7", position = 1L, target = "5"), list(kind = "operand", owner = "7",
            position = 2L, target = "6"))
    header <- list(kind = "header", version = 1L, scope = "test", origin = "test",
        revision = "1", counter = "10", last_operation = "op1", intercept = TRUE,
        hierarchy = "strong")
    operation <- list(kind = "operation", operation = "op1", prior = "0", revision = "1",
        action = "structure", intent = "create_fixture")
    events <- lapply(seq_len(10L), function(i) list(kind = "event", operation = "op1",
        position = i, target = as.character(i), change = "create"))
    model <- c(list(header), roots, levels, operands, list(operation), events)
    checked <- .saraRegressionSpecValidate(model)
    if (is.null(checked$model)) {
        print(checked)
        stop("Invalid test fixture")
    }
    checked$model
}

model <- make_model()

bindings <- list(list(variable = "1", name = "Y"), list(variable = "2", name = "X"),
    list(variable = "3", name = "F"))

data <- data.frame(Y = c(2, 4, 6, 8), X = c(1, 2, 3, 4), F = factor(c("a", "b", "a",
    "b"), levels = c("a", "b")))

test_that("compatible columns resolve semantically", {
    result <- .saraRegressionSpecResolve(model, bindings, data)
    expect_identical(result$status, "resolved")
    expect_true(result$resolution_ready)
    expect_false(result$fit_authorized)
    expect_identical(unname(result$semantic_states), rep("resolved", 3))
    expect_identical(unname(result$effective_columns), 1:3)
    expect_length(result$blocked_terms, 0)
    expect_length(result$blocked_requests, 0)
    expect_identical(result$model, model)
    expect_identical(result$physical_identity, .saraRegressionSpecValidate(model)$links)
})

test_that("missing columns block dependent requests", {
    modified <- data
    modified$X <- NULL
    result <- .saraRegressionSpecResolve(model, bindings, modified)
    expect_identical(result$status, "unresolved")
    expect_false(result$resolution_ready)
    expect_identical(result$bindings[["2"]]$reason, "missing_column")
    expect_setequal(result$blocked_terms, c("5", "7"))
    expect_setequal(result$blocked_requests, c("8", "10"))
    expect_identical(result$semantic_states[["3"]], "resolved")
    expect_identical(result$model, model)
    expect_false(result$fit_authorized)
})

test_that("native renaming preserves conceptual identity", {
    modified <- data
    names(modified)[2L] <- "X nueva"
    old <- .saraRegressionSpecResolve(model, bindings, modified)
    expect_identical(old$semantic_states[["2"]], "pending")
    renamed <- bindings
    renamed[[2L]]$name <- "X nueva"
    result <- .saraRegressionSpecResolve(model, renamed, modified)
    expect_true(result$resolution_ready)
    expect_identical(result$bindings[["2"]]$name, "X nueva")
    expect_identical(result$bindings[["2"]]$variable, "2")
    expect_identical(result$model, model)
})

test_that("compatible homonyms resolve without physical proof", {
    modified <- data
    modified$X <- NULL
    modified$X <- c(100, 200, 300, 400)
    result <- .saraRegressionSpecResolve(model, bindings, modified)
    expect_true(result$resolution_ready)
    expect_identical(result$effective_columns[["2"]], 3L)
    expect_identical(result$physical_identity, .saraRegressionSpecValidate(model)$links)
    expect_false(result$fit_authorized)
})

test_that("incompatible variable types are rejected", {
    for (replacement in list(letters[1:4], factor(letters[1:4]), c(TRUE, FALSE, TRUE,
        FALSE), as.Date("2026-01-01") + 0:3)) {
        modified <- data
        modified$X <- replacement
        result <- .saraRegressionSpecResolve(model, bindings, modified)
        expect_identical(result$semantic_states[["2"]], "incompatible")
        expect_identical(result$bindings[["2"]]$reason, "role_type_mismatch")
        expect_false(result$resolution_ready)
    }
})

test_that("factor level and reference changes are detected", {
    modified <- data
    modified$F <- factor(as.character(data$F), levels = c("b", "a"))
    result <- .saraRegressionSpecResolve(model, bindings, modified)
    expect_identical(result$bindings[["3"]]$reason, "levels_changed")
    expect_setequal(result$blocked_terms, c("6", "7"))
    modified$F <- factor(c("b", "c", "b", "c"), levels = c("b", "c"))
    result <- .saraRegressionSpecResolve(model, bindings, modified)
    expect_identical(result$bindings[["3"]]$reason, "reference_missing")
    modified$F <- factor(as.character(data$F), levels = c("a", "b", "c"))
    result <- .saraRegressionSpecResolve(model, bindings, modified)
    expect_identical(result$bindings[["3"]]$reason, "levels_changed")
    expect_false(result$resolution_ready)
})

test_that("ambiguous column names never resolve", {
    modified <- data
    modified$Other <- modified$X
    names(modified)[4L] <- "X"
    result <- .saraRegressionSpecResolve(model, bindings, modified)
    expect_identical(result$semantic_states[["2"]], "ambiguous")
    expect_identical(result$bindings[["2"]]$reason, "duplicate_column_name")
    expect_true(is.na(result$effective_columns[["2"]]))
    expect_false(result$resolution_ready)
})

test_that("missing active selectors do not use historical names", {
    reduced <- bindings[-2L]
    result <- .saraRegressionSpecResolve(model, reduced, data)
    expect_identical(result$semantic_states[["2"]], "pending")
    expect_identical(result$bindings[["2"]]$reason, "unselected")
    expect_false(result$resolution_ready)
})

test_that("invalid binding collections are rejected", {
    duplicated <- c(bindings, bindings[2L])
    result <- .saraRegressionSpecResolve(model, duplicated, data)
    expect_identical(result$code, "duplicate_binding")
    unknown <- c(bindings, list(list(variable = "999", name = "X")))
    result <- .saraRegressionSpecResolve(model, unknown, data)
    expect_identical(result$code, "unknown_binding")
    result <- .saraRegressionSpecResolve(model, bindings, as.matrix(data))
    expect_identical(result$code, "invalid_dataset")
})

test_that("ordinary data edits preserve the specification", {
    modified <- data
    modified$Y[1L] <- 100
    modified$X[2L] <- NA_real_
    result <- .saraRegressionSpecResolve(model, bindings, modified)
    expect_true(result$resolution_ready)
    expect_identical(result$model, model)
    expect_false(result$fit_authorized)
})

test_that("empty specification cannot authorize regression", {
    empty <- .saraRegressionSpecEmpty("empty-scope", "test")$model
    result <- .saraRegressionSpecResolve(empty, list(), data)
    expect_false(result$resolution_ready)
    expect_false(result$fit_authorized)
})
