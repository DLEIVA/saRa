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
