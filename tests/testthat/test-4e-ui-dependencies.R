read_ui_audit_yaml <- function(analysis, kind) {
    yaml::read_yaml(testthat::test_path(
        "..", "..", "jamovi", paste0(analysis, ".", kind, ".yaml")
    ))
}

find_ui_audit_control <- function(controls, name) {
    for (control in controls) {
        if (identical(control$name, name))
            return(control)
        child <- find_ui_audit_control(control$children, name)
        if (!is.null(child))
            return(child)
    }
    NULL
}

test_that("F4E-01 and result placeholders retain their literal YAML values", {
    for (analysis in c("numsummary", "ordsummary", "bivmix")) {
        options <- read_ui_audit_yaml(analysis, "a")$options
        option <- Filter(function(x) identical(x$name, "n"), options)
        expect_length(option, 1L)
        expect_identical(lapply(option, function(x) x$title), list("N"))
        ui <- read_ui_audit_yaml(analysis, "u")
        expect_identical(find_ui_audit_control(ui$children, "n")$name, "n")
    }

    cases <- list(
        umw = list(dots = c("stat[rankCorr]", "stat[fstat]"),
                   counts = c("num[1]", "num[2]")),
        wilcoxt = list(dots = "stat[rankCorrps]", counts = "num")
    )
    for (analysis in names(cases)) {
        items <- read_ui_audit_yaml(analysis, "r")$items
        columns <- do.call(c, lapply(items, function(item) item$columns))
        column_names <- vapply(columns, function(column) column$name, "")
        for (name in cases[[analysis]]$dots)
            expect_identical(columns[[match(name, column_names)]]$content, ".")
        for (name in cases[[analysis]]$counts)
            expect_identical(columns[[match(name, column_names)]]$title, "N")
    }
})

test_that("bootstrap replicates remain nested under the enabled bootstrap choice", {
    for (analysis in c("umw", "wilcoxt")) {
        suffix <- if (analysis == "wilcoxt") "ps" else ""
        ui <- read_ui_audit_yaml(analysis, "u")
        boot <- find_ui_audit_control(ui$children, "boot")
        median_plots <- sprintf("ciMedians%s || plots%s", suffix, suffix)
        expect_identical(boot$enable, paste0("(", median_plots, ")"))
        expect_identical(boot$optionName, paste0("ciMethod", suffix))
        expect_identical(boot$optionPart, "boot")
        replicates <- find_ui_audit_control(boot$children, "numR")
        expect_identical(replicates$enable, paste0("(boot && (", median_plots, "))"))
    }
})

test_that("both orientation controls bind to applicable plots and retain option parts", {
    bindings <- c(
        bivcat = "(barplot || mosaicplot)",
        bivord = "(barplot || heatmap || alluvial)"
    )
    for (analysis in names(bindings)) {
        ui <- read_ui_audit_yaml(analysis, "u")
        for (name in c("xrows", "xcols")) {
            control <- find_ui_audit_control(ui$children, name)
            expect_identical(control$enable, bindings[[analysis]])
            expect_identical(control$optionName, "xaxis")
            expect_identical(control$optionPart, name)
        }
    }
})

test_that("audited UI definitions end in LF", {
    for (analysis in c("bivcat", "discvars", "testnorm")) {
        path <- testthat::test_path(
            "..", "..", "jamovi", paste0(analysis, ".u.yaml")
        )
        bytes <- readBin(path, "raw", n = file.size(path))
        expect_identical(tail(bytes, 1L), as.raw(10L))
    }
})
