test_that("Ordinal Data follows jamovi stored scores throughout metadata changes", {
    digits <- ordered(c("0","2","9"), levels=c("0","2","9"))
    labelled <- ordered(c("low","middle","high"),levels=c("low","middle","high"))
    attr(labelled,"values") <- c(0,4,10)
    data <- data.frame(digits=digits,labelled=labelled)
    attr(data$digits,"values") <- c(0,2,9)
    configure <- function(vars) {
        options <- saRa:::ordSummaryOptions$new(vars=vars, freq=FALSE,
            n=FALSE, missing=FALSE, median=FALSE, mode=FALSE, min=FALSE,
            max=FALSE, range=TRUE, iqr=TRUE, box=TRUE)
        analysis <- saRa:::ordSummaryClass$new(options=options, analysisId="1")
        analysis$.setReadDatasetHeaderSource(function(vars) {
            variables <- as.character(unlist(vars))
            header <- data[FALSE,variables,drop=FALSE]
            for (var in variables)
                attr(header[[var]],"values") <- attr(data[[var]],"values",exact=TRUE)
            header
        })
        analysis$.setReadDatasetSource(function(vars)
            data[,as.character(unlist(vars)),drop=FALSE])
        analysis
    }
    analysis <- configure("digits")
    run <- function() {
        analysis$optionsChangedHandler("vars")
        analysis$run()
        analysis$results$indicesord
    }

    table <- run()
    expect_true(table$visible)
    expect_identical(table$getCell("stat[range]",rowNo=1)$value,"Range")
    expect_identical(table$getCell("stat[iqr]",rowNo=1)$value,"IQR")
    expect_equal(table$asDF[["digits[range]"]],9)
    expect_equal(table$asDF[["digits[iqr]"]],4.5)
    expect_true(analysis$results$plots$get("digits")$get("box")$visible)

    attr(data$digits,"values") <- NULL
    table <- run()
    expect_false(table$visible)
    expect_length(table$columns,0L)
    expect_equal(table$rowCount,0L)
    box <- analysis$results$plots$get("digits")$get("box")
    expect_false(box$visible)
    expect_null(box$state)
    expect_true(analysis$options$range)
    expect_true(analysis$options$iqr)

    analysis <- configure(c("digits","labelled"))
    table <- run()
    expect_true(table$visible)
    expect_identical(table$getCell("stat[range]",rowNo=1)$value,"Range")
    expect_identical(table$getCell("stat[iqr]",rowNo=1)$value,"IQR")
    expect_equal(table$asDF[["labelled[range]"]],10)
    expect_equal(table$asDF[["labelled[iqr]"]],5)
    expect_true(is.na(table$asDF[["digits[range]"]]))
    expect_true(is.na(table$asDF[["digits[iqr]"]]))
    expect_true(any(grepl("text categories",
        table$getCell("digits[iqr]",rowNo=1)$footnotes,fixed=TRUE)))

    attr(data$digits,"values") <- c(0,2,9)
    table <- run()
    expect_true(table$visible)
    expect_identical(table$getCell("stat[range]",rowNo=1)$value,"Range")
    expect_identical(table$getCell("stat[iqr]",rowNo=1)$value,"IQR")
    expect_equal(table$asDF[["digits[range]"]],9)
    expect_equal(table$asDF[["digits[iqr]"]],4.5)
    expect_length(table$getCell("digits[iqr]",rowNo=1)$footnotes,0L)
    expect_true(analysis$results$plots$get("digits")$get("box")$visible)
})

test_that("Plain R ordered factors retain numeric-label behavior", {
    data <- data.frame(digits=ordered(c("0","2","9"),levels=c("0","2","9")))
    result <- saRa::ordSummary(data, vars="digits", range=TRUE, iqr=TRUE)
    expect_identical(result$indicesord$getCell("stat[range]",rowNo=1)$value,"Range")
    expect_identical(result$indicesord$getCell("stat[iqr]",rowNo=1)$value,"IQR")
    expect_equal(result$indicesord$asDF[["digits[range]"]],9)
    expect_equal(result$indicesord$asDF[["digits[iqr]"]],4.5)
})

test_that("Ordinal Data populates every enabled statistic label in jamovi", {
    labels <- c(n="N", missing="Missing", median="Median", mode="Mode",
        trimean="Trimean", avquartile="Midhinge", midrange="Mid-range",
        range="Range", iqr="IQR", qd="QD", mad="MAD",
        rcv="Quartile coefficient of dispersion", ir="50% inner range",
        min="Min", max="Max", q1="Q1", q2="Q2", q3="Q3", perc1="Percentile 25",
        h1="SP50", h3="SP80", k2="K2", k3="K3")
    data <- data.frame(score=ordered(as.character(1:9), levels=as.character(1:9)))
    attr(data$score,"values") <- 1:9
    enabled <- c(setdiff(names(labels), c("ir","perc1")), "irange", "pc")
    options <- do.call(saRa:::ordSummaryOptions$new,
        c(list(vars="score", freq=FALSE, NPerc=50, pcValues="25"),
            setNames(rep(list(TRUE), length(enabled)), enabled)))
    analysis <- saRa:::ordSummaryClass$new(options=options, analysisId="1")
    analysis$.setReadDatasetHeaderSource(function(vars) {
        header <- data[FALSE,,drop=FALSE]
        attr(header$score,"values") <- attr(data$score,"values")
        header
    })
    analysis$.setReadDatasetSource(function(vars) data)
    analysis$optionsChangedHandler("vars")
    analysis$run()
    table <- analysis$results$indicesord
    for (name in names(labels))
        expect_identical(table$getCell(paste0("stat[",name,"]"),rowNo=1)$value,
            labels[[name]])
    expect_equal(table$asDF[["score[n]"]],9)
    expect_equal(table$asDF[["score[median]"]],5)
    expect_equal(table$asDF[["score[range]"]],8)
    expect_equal(table$asDF[["score[iqr]"]],4)
})
