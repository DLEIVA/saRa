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
    expect_equal(table$asDF[["labelled[range]"]],10)
    expect_equal(table$asDF[["labelled[iqr]"]],5)
    expect_true(is.na(table$asDF[["digits[range]"]]))
    expect_true(is.na(table$asDF[["digits[iqr]"]]))
    expect_true(any(grepl("text categories",
        table$getCell("digits[iqr]",rowNo=1)$footnotes,fixed=TRUE)))

    attr(data$digits,"values") <- c(0,2,9)
    table <- run()
    expect_true(table$visible)
    expect_equal(table$asDF[["digits[range]"]],9)
    expect_equal(table$asDF[["digits[iqr]"]],4.5)
    expect_length(table$getCell("digits[iqr]",rowNo=1)$footnotes,0L)
    expect_true(analysis$results$plots$get("digits")$get("box")$visible)
})

test_that("Plain R ordered factors retain numeric-label behavior", {
    data <- data.frame(digits=ordered(c("0","2","9"),levels=c("0","2","9")))
    result <- saRa::ordSummary(data, vars="digits", range=TRUE, iqr=TRUE)
    expect_equal(result$indicesord$asDF[["digits[range]"]],9)
    expect_equal(result$indicesord$asDF[["digits[iqr]"]],4.5)
})
