.contingencyFixture <- function(ordinal, rows=NULL, cols=NULL) {
    data <- data.frame(
        X=factor(c("B","A","B","B","A","B",NA), levels=c("B","A","Empty row"),
                 ordered=ordinal),
        Y=factor(c("Y","X","X","X","Y",NA,"Y"), levels=c("Y","X","Empty column"),
                 ordered=ordinal))
    optionClass <- if (ordinal) saRa:::bivordOptions else saRa:::bivcatOptions
    analysisClass <- if (ordinal) saRa:::bivordClass else saRa:::bivcatClass
    metrics <- c("obs", if (!ordinal) "exp", "pcRow", "pcCol", "pcTot")
    options <- do.call(optionClass$new, c(list(rows=rows, cols=cols),
        setNames(as.list(rep(FALSE, length(metrics))), metrics)))
    analysis <- analysisClass$new(options=options, analysisId="1")
    analysis$.setReadDatasetHeaderSource(function(vars)
        data[FALSE,as.character(unlist(vars)),drop=FALSE])
    analysis$.setReadDatasetSource(function(vars)
        data[,as.character(unlist(vars)),drop=FALSE])
    list(analysis=analysis, options=options, metrics=metrics)
}

.contingencyState <- function(fixture, rows=NULL, cols=NULL, enabled=character()) {
    options <- fixture$options
    for (name in c("rows","cols",fixture$metrics)) {
        option <- options$option(name)
        option$value <- switch(name, rows=rows, cols=cols, name %in% enabled)
    }
    analysis <- fixture$analysis
    analysis$optionsChangedHandler(c("rows","cols",fixture$metrics))
    analysis$run()
    analysis$results$freqs
}

.contingencyCapture <- function(table) {
    columns <- lapply(table$columns, function(column) list(
        name=column$name, title=column$title, superTitle=column$superTitle,
        type=column$type, format=column$format, visible=column$visible,
        combineBelow=column$combineBelow, sortable=column$sortable))
    rows <- lapply(table$getRows(), function(row) lapply(row, function(cell) list(
        value=cell$value, format=cell$format, sortKey=cell$sortKey,
        symbols=cell$symbols, footnotes=cell$footnotes)))
    list(name=table$name, title=table$title, visible=table$visible,
        columns=columns, keys=table$rowKeys, rows=rows,
        notes=table$notes, footnotes=table$footnotes)
}

# Used to compare the same public table properties before and after the extraction.
.contingencyMatrix <- function() {
    lapply(c(FALSE,TRUE), function(ordinal) {
        fixture <- .contingencyFixture(ordinal)
        metrics <- fixture$metrics
        choices <- c(list(character()), as.list(metrics), list(metrics, "obs"))
        selections <- list(list(NULL,NULL), list("X",NULL), list(NULL,"Y"),
                           list("X","Y"), list("Y","X"))
        lapply(selections, function(vars) {
            lapply(choices, function(enabled) {
                table <- .contingencyState(fixture, vars[[1]], vars[[2]], enabled)
                list(error=fixture$analysis$errored, table=.contingencyCapture(table))
            })
        })
    })
}

test_that("bivariate frequency tables preserve empty levels, order, and values", {
    for (ordinal in c(FALSE,TRUE)) {
        # Seed the selection before construction of the declarative ordinal results.
        fixture <- .contingencyFixture(ordinal, rows="X", cols="Y")
        table <- .contingencyState(fixture,"X","Y",fixture$metrics)
        expect_false(fixture$analysis$errored)
        expect_true(table$visible)
        expect_identical(table$rowKeys, as.list(c("B","A","Empty row",".total")))
        expect_identical(table$asDF[["X"]], c("B","A","Empty row","Total"))
        suffixes <- c("[count]", if (!ordinal) "[expected]", "[pcRow]", "[pcCol]", "[pcTot]")
        totals <- c("[count]", if (!ordinal) "[exp]", "[pcRow]", "[pcCol]", "[pcTot]")
        expect_identical(names(table$columns), c("X",paste0("type",suffixes),
            unlist(lapply(1:3, paste0, suffixes), use.names=FALSE),paste0(".total",totals)))
        expect_identical(table$getColumn("3[count]")$title, "Empty column")
        expect_identical(table$getColumn("3[count]")$superTitle, "Y")
        expect_identical(table$getColumn("2[pcRow]")$format, "pc")
        expect_equal(table$asDF[["1[count]"]], c(1,1,0,2))
        expect_equal(table$asDF[["2[count]"]], c(2,1,0,3))
        expect_equal(table$asDF[["3[count]"]], c(0,0,0,0))
        expect_equal(table$asDF[[".total[count]"]], c(3,2,0,5))
        expect_equal(table$asDF[["2[pcRow]"]], c(2/3,1/2,NaN,3/5))
        expect_equal(table$asDF[["2[pcCol]"]], c(2/3,1/3,0,1))
        expect_equal(table$asDF[["2[pcTot]"]], c(2/5,1/5,0,3/5))
        if (!ordinal) {
            expect_equal(table$asDF[["2[expected]"]], c(9/5,6/5,0,3))
            expect_equal(table$asDF[[".total[exp]"]], c(3,2,0,5))
        }

        table <- .contingencyState(fixture,"X","Y","obs")
        expect_false(table$getColumn("type[count]")$visible)
        expect_true(table$getColumn("1[count]")$visible)
        expect_false(table$getColumn("1[pcRow]")$visible)
        if (!ordinal) {
            table <- .contingencyState(fixture,"X","Y",c("obs","exp"))
            expect_true(table$getColumn("1[expected]")$visible)
            expect_false(.contingencyState(fixture,"X",NULL,fixture$metrics)$visible)
            expect_true(.contingencyState(fixture,"X","Y","obs")$visible)
        }
    }
})

test_that("bivariate tables retain the incomplete-selection layouts", {
    for (ordinal in c(FALSE,TRUE)) {
        fixture <- .contingencyFixture(ordinal)
        table <- .contingencyState(fixture,NULL,"Y")
        expect_false(fixture$analysis$errored)
        expect_identical(names(table$columns), c(".","1","2","3"))
        expect_identical(table$rowKeys, as.list(c(".",". ","Total")))
        expect_identical(table$getColumn("3")$title, "Empty column")
        expect_identical(table$getColumn("3")$type, "text")
        fixture <- .contingencyFixture(ordinal)
        table <- .contingencyState(fixture,"X",NULL)
        expect_false(fixture$analysis$errored)
        expect_identical(table$rowKeys, as.list(c("B","A","Empty row",".total")))
        expect_identical(table$getColumn("1[count]")$title, ".")
        expect_identical(table$getColumn("1[count]")$superTitle, ".")
        expect_false(table$getColumn("1[count]")$visible)
    }
})
