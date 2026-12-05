test_that("confidence text preserves small values and levels below 100%", {
    f <- saRa:::.saraConfidenceText
    expect_identical(vapply(c(-0,2.50,2.346,2.125), f, "", decimalMark="."), c("0","2.5","2.35","2.12"))
    expect_identical(f(0.00034, decimalMark=","), "3,4 × 10⁻⁴")
    expect_identical(f(99.999, decimalMark=","), "99,999")
    expect_identical(f(100, decimalMark="."), "100")
    expect_lt(as.numeric(f(100 - .Machine$double.eps * 64, decimalMark=".")), 100)
})

test_that("Wilcoxon reports achieved confidence without changing the estimator", {
    data <- data.frame(x=seq_len(8), y=seq_len(8)+0.001)
    pair <- list(i1="x", i2="y")
    output <- saRa::wilcoxT(data,pairs=list(pair),ciMediansps=TRUE,plotsps=TRUE)
    table <- output$cisMedps
    reference <- DescTools::MedianCI(data$x, method="exact")
    expect_identical(table$getColumn("cilMed[1]")$superTitle,"99.22% Confidence Interval")
    expect_identical(table$asDF[["median[1]"]], unname(reference[1]))
    expect_identical(table$asDF[["cilMed[1]"]], unname(reference[2]))
    expect_identical(table$asDF[["ciuMed[1]"]], unname(reference[3]))
    state <- output$plotsps$get(pair)$descps$state
    expect_identical(unname(attr(state,"confidence")),rep(attr(reference,"conf.level"),2))
    expect_identical(state$median,c(4.5,4.501))
})

test_that("Lorenz keeps the heading and localized reason on separate lines", {
    for (sample in list(-1:2, rep(0,4), rep(NA_real_,4))) {
        reason <- tryCatch(saRa:::.saraInequality(sample),error=conditionMessage)
        plot <- saRa:::.saraLorenzPlot(sample,"Mesura À",ggplot2::theme_minimal(),list())
        text <- ggplot2::ggplot_build(plot)$data[[1]]$label
        lines <- strsplit(text,"\n",fixed=TRUE)[[1]]
        expect_identical(lines[1],"Lorenz curve unavailable.")
        expect_identical(paste(lines[-1],collapse=" "),reason)
        expect_identical(plot$labels$title,"Mesura À")
    }
})

test_that("a missing paired sample is annotated separately from an undefined interval", {
    pair <- list(i1="x",i2="y")
    empty <- saRa::wilcoxT(data.frame(x=rep(NA_real_,8),y=1:8),
        pairs=list(pair),ciMediansps=TRUE)$cisMedps
    expect_true(is.na(empty$getCell(col="median[1]",rowKey=pair)$value))
    expect_false(is.nan(empty$getCell(col="median[1]",rowKey=pair)$value))
    expect_identical(empty$getCell(col="cilMed[1]",rowKey=pair)$footnotes,
                     "No complete observations are available for the selected variables")
    table <- jmvcore::Table$new(jmvcore::Options$new(), name="interval",
        columns=list(list(name="lower", type="number"),list(name="upper", type="number")))
    table$addRow(rowKey=1, values=list(lower=NaN,upper=NA_real_))
    table$addRow(rowKey=2, values=list(lower=-Inf,upper=Inf))
    expect_true(is.nan(table$getCell(col="lower",rowNo=1)$value))
    expect_false(is.nan(table$getCell(col="upper",rowNo=1)$value))
    expect_identical(table$getCell(col="lower",rowNo=2)$value,-Inf)
    expect_identical(table$getCell(col="upper",rowNo=2)$value,Inf)
})
