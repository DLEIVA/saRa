test_that("native messages use the owning analysis and retain unknown details", {

    seen <- character()

    owner <- list(options=list(translate=function(text,n=1) {
        seen <<- c(seen,text)
        paste0("translated: ",text)
    }))

    keys <- c(
        "Counts",
        "Missing",
        "Theoretical quantiles",
        "Q-Q plot unavailable.",
        "Lorenz curve unavailable.",
        "Cumulative proportion of observations",
        "Median (confidence interval unavailable)",
        "One or both groups do not contain enough observations"
    )

    translate_native <- function(key,self) {
        jmvcore::.(key)
    }

    for (key in keys)
        expect_identical(
            translate_native(key,owner),
            paste0("translated: ",key))

    expect_identical(seen,keys)

    # Real Options object uses English by default.

    expect_identical(
        translate_native(
            "Counts",
            list(options=jmvcore::Options$new())),
        "Counts")

    # Unknown external errors retain their original details.

    expect_identical(
        saRa:::.saraRankTestError(
            "External error detail",
            self=owner),
        "External error detail")

})

test_that("translated frequency output preserves data labels, keys and values", {

    owner <- list(options=list(
        translate=function(text,n=1) {
            paste0("translated: ",text)
        }
    ))

    table <- jmvcore::Table$new(
        options=jmvcore::Options$new(),
        name="frequency",
        rows=0
    )

    tables <- list(
        get=function(key) table
    )

    data <- data.frame(
        x=ordered(
            c("Missing","other","Missing",NA),
            levels=c("Missing","other")
        )
    )

    saRa:::.saraInitFrequencyTables(
        tables,
        data[FALSE,,drop=FALSE],
        "x",
        cumulative=TRUE,
        self=owner
    )

    saRa:::.saraPopulateFrequencyTables(
        tables,
        data,
        "x",
        cumulative=TRUE,
        self=owner
    )

    columns <- table$columns
    rows <- table$asDF

    expect_identical(
        names(columns),
        c("levels","counts","cumcounts","pc","cumpc")
    )

    expect_identical(
        columns$counts$title,
        "translated: Counts"
    )

    expect_identical(
        columns$pc$format,
        "pc"
    )

    expect_identical(
        columns$cumpc$format,
        "pc"
    )

    expect_identical(
        rows$levels,
        c("Missing","other","translated: Missing")
    )

    expect_equal(
        rows$counts,
        c(2,1,1)
    )

    expect_equal(
        rows$pc[1],
        2/3
    )

    expect_match(
        table$notes[["valid"]]$note,
        "^translated: Percentages"
    )

    expect_identical(
        unlist(table$rowKeys,use.names=FALSE),
        c("1","2","3")
    )
})

test_that("summary headings translate complete templates and keep column keys", {
    dictionary <- c("{percentage}% trimmed mean"="trimmed mean: {percentage}%",
                    "{percentage}% winsorized mean"="winsorized mean: {percentage}%",
                    "{percentage}% inner range"="inner range: {percentage}%")
    context <- new.env(parent=asNamespace("saRa"))
    context$self <- list(options=list(freq=FALSE, Trim=5, Win=10, NPerc=90,
        translate=function(text, n=1) {
            if (text %in% names(dictionary)) unname(dictionary[[text]]) else text
        }))
    context$private <- new.env(parent=emptyenv())
    for (name in c(".addQuantiles", ".initIndicesTableNum", ".initPlots"))
        context$private[[name]] <- function() NULL
    init <- saRa:::numSummaryClass$private_methods$.init
    environment(init) <- context
    init()
    columns <- context$private$colArgs
    title <- function(name) columns$title[match(name, columns$name)]
    expect_identical(title("trimmean"), "trimmed mean: 5%")
    expect_identical(title("winsmean"), "winsorized mean: 10%")
    expect_identical(title("ir"), "inner range: 90%")
    expect_identical(columns$name[1:5], c("n", "missing", "mean", "median", "mode"))
})

test_that("Q-Q axes and normality messages translate without changing plot data", {
    owner <- list(options=list(translate=function(text, n=1) paste0("translated: ", text)))
    data <- data.frame(x=c(1,2,3,5,8))
    plain <- saRa:::.saraQQPlot(data, "x", ggtheme=ggplot2::theme_minimal())
    marked <- saRa:::.saraQQPlot(data, "x", ggtheme=ggplot2::theme_minimal(), self=owner)
    expect_equal(marked$data, plain$data)
    expect_identical(marked$labels$x, "translated: Theoretical quantiles")
    expect_identical(marked$labels$y, "translated: Standardized values")
    expect_error(ggplot2::ggplot_build(marked), NA)
    invalid <- saRa:::.saraNormalityPlot(data.frame(x=rep(2,4)), "x",
        kind="qq", ggtheme=ggplot2::theme_minimal(), self=owner)
    note <- invalid$layers[[1]]$data$label
    expect_match(note, "translated: Q-Q plot unavailable.", fixed=TRUE)
    expect_match(note, "translated: The variable is constant", fixed=TRUE)
})

test_that("complete finite-window captions allow reordered translated values", {
    seen <- character()
    translate <- function(message) {
        seen <<- c(seen, message)
        "Outside the window: {percentage}%. Full distribution used."
    }
    distribution <- saRa:::.saraDistribution(list(cdistros="norm", mu=0, sigma=1))
    caption <- saRa:::.saraWindowCaption(distribution, c(-1, 1), FALSE, self=list(options=list(translate=function(text, n=1) translate(text))))
    expect_length(seen, 1L)
    expect_identical(seen, paste0("The graph shows a finite window; probability outside ",
        "the displayed range = {percentage}%. Calculations use the full distribution."))
    expect_match(caption, "Outside the window: 31.7%", fixed=TRUE)
})

test_that("distribution and fence guards use translated messages with stable defaults", {
    translate <- function(message) paste0("translated: ", message)
    owner <- list(options=list(translate=function(text, n=1) translate(text)))
    expect_error(saRa:::.saraDiscreteUpper(
        list(distros="poiss", lambda=-1), self=owner),
        "translated: Poisson rate must be non-negative", fixed=TRUE)
    expect_error(saRa:::.saraDistribution(
        list(cdistros="exp", rate=-1), self=owner),
        "translated: Distribution parameters must be finite", fixed=TRUE)
    expect_error(saRa:::.saraValidateFences(3, 1, self=owner),
        "translated: Fence multipliers", fixed=TRUE)
    expect_error(saRa:::.saraValidateFences(3, 1),
        "Fence multipliers must be non-negative", fixed=TRUE)
    expect_equal(saRa:::.saraDiscreteUpper(list(distros="poiss", lambda=1),
        self=owner), saRa:::.saraDiscreteUpper(list(distros="poiss", lambda=1)))
})

test_that("rank-result errors translate after normalization without changing NaN cells", {
    values <- NULL; note <- NULL
    table <- list(
        setRow=function(rowKey, value) { values <<- value },
        addFootnote=function(rowKey, column, message) { note <<- message }
    )
    result <- try(stop("not enough (non-missing) 'x' observations"), silent=TRUE)
    ok <- saRa:::.saraWriteRankResult(table, "x", "zstat", result, withP=TRUE,
        self=list(options=list(translate=function(text,n=1) paste0("translated: ",text))))
    expect_false(ok)
    expect_identical(names(values), c("stat[zstat]", "p[zstat]"))
    expect_true(all(is.nan(unlist(values))))
    expect_identical(note, "translated: One or both variables do not contain enough observations")
})


test_that("native confidence interval messages use the analysis translator", {

    seen <- character()

    owner <- list(options=list(translate=function(text, n=1) {
        seen <<- c(seen, text)
        paste0("translated: ", text)
    }))

    expect_identical(
        saRa:::.saraMedianConfidenceHeading(c(.95,.95), .95, self=owner),
        "translated: 95% Confidence Interval")

    expect_identical(
        saRa:::.saraMedianConfidenceHeading(c(.90,.95), .95, self=owner),
        "translated: Confidence Interval (level reported per group)")

    expect_identical(
        saRa:::.saraMedianConfidenceHeading(c(NA_real_,.95), .95, self=owner),
        "translated: Confidence Interval (requested level; see notes)")

    expect_identical(
        saRa:::.saraHLConfidenceHeading(.96,.99,self=owner),
        "translated: 96% Confidence Interval")

    expect_identical(
        saRa:::.saraHLConfidenceHeading(c(.96,.99),.99,self=owner),
        "translated: Confidence Interval (level reported per row)")

    expect_identical(
        saRa:::.saraHLConfidenceHeading(numeric(),.95,self=owner),
        "translated: Confidence Interval")

    expect_identical(
        saRa:::.saraHLConfidenceNote(.99,.96,self=owner),
        "translated: Requested confidence level 99% is not reachable, 96% reported instead")

    expect_null(
        saRa:::.saraHLConfidenceNote(.95,.95,self=owner))

    state <- list(
        median=c(5,6),
        lower=c(3,4),
        upper=c(7,8),
        confidence=c(.95,.95)
    )

    expect_identical(
        saRa:::.saraMedianPlotLabel(state,95,self=owner),
        "translated: Median (95% CI)")

    expect_identical(
        saRa:::.saraMWMedianPlotLabel(state,95,self=owner),
        "translated: Median (95% CI)")

    state$confidence <- c(.90,.95)

    expect_identical(
        saRa:::.saraMWMedianPlotLabel(state,95,self=owner),
        "translated: Median (confidence intervals reported in table)")

    state$lower <- c(-Inf,4)

    expect_identical(
        saRa:::.saraMWMedianPlotLabel(state,95,self=owner),
        "translated: Median (unbounded intervals; see table)")

    state$lower <- state$upper <- c(NaN,NaN)

    expect_identical(
        saRa:::.saraMedianPlotLabel(state,95,self=owner),
        "translated: Median (confidence interval unavailable)")

    expect_true("{ciWidth}% Confidence Interval" %in% seen)

    expect_true("Median ({ciWidth}% CI)" %in% seen)

    expect_true(
        "Requested confidence level {requested}% is not reachable, {reported}% reported instead" %in% seen)

})


test_that("inequality errors use native translation exactly once", {

    seen <- character()

    owner <- list(options=list(translate=function(text, n=1) {
        seen <<- c(seen, text)
        paste0("translated: ", text)
    }))

    expect_error(
        saRa:::.saraInequality(numeric(), self=owner),
        "translated: Gini and Lorenz require at least one non-missing observation",
        fixed=TRUE)

    expect_error(
        saRa:::.saraInequality(c(-1,2), self=owner),
        "translated: Gini and Lorenz require non-negative values",
        fixed=TRUE)

    expect_error(
        saRa:::.saraInequality(c(0,0), self=owner),
        "translated: Gini and Lorenz require a positive sum of values",
        fixed=TRUE)

    expect_error(
        saRa:::.saraInequality(c(1,Inf), self=owner),
        "translated: Infinite values are not supported",
        fixed=TRUE)

    expect_error(
        saRa:::.saraNumeric(factor(c("low","high")), self=owner),
        "translated: This variable has no numeric stored values",
        fixed=TRUE)

    expect_identical(seen, c(
        "Gini and Lorenz require at least one non-missing observation",
        "Gini and Lorenz require non-negative values",
        "Gini and Lorenz require a positive sum of values",
        "Infinite values are not supported",
        "This variable has no numeric stored values"
    ))

    seen <- character()

    plot <- saRa:::.saraLorenzPlot(
        c(-1,2), "Score",
        ggplot2::theme_minimal(),
        list(fill=c("grey80","grey50"),
             color=c("black","blue")),
        self=owner
    )

    label <- ggplot2::ggplot_build(plot)$data[[1L]]$label
    label <- gsub("\\s+", " ", label)

    expect_match(
        label,
        "translated: Lorenz curve unavailable.",
        fixed=TRUE)

    expect_match(
        label,
        "translated: Gini and Lorenz require non-negative values",
        fixed=TRUE)

    expect_false(grepl(
        "translated: translated:",
        label,
        fixed=TRUE))

    expect_identical(seen, c(
        "Gini and Lorenz require non-negative values",
        "Lorenz curve unavailable.\n{reason}"
    ))

})


test_that("descriptive numerical results are independent of translation", {

    seen <- character()

    owner <- list(options=list(translate=function(text, n=1) {
        seen <<- c(seen, text)
        paste0("translated: ", text)
    }))

    values <- c(1,2,4,8,16,NA_real_)

    options <- list(
        mean=TRUE, median=TRUE,
        variance=TRUE, stddev=TRUE,
        h1=TRUE, h3=TRUE
    )

    plain <- saRa:::.saraComputeNumeric(values, options)

    marked <- saRa:::.saraComputeNumeric(
        values, options, self=owner)

    expect_identical(marked, plain)

    expect_length(seen, 0L)

    expect_identical(
        saRa:::.saraInequality(values, self=owner),
        saRa:::.saraInequality(values))

    expect_identical(
        saRa:::.saraPercentileSkewness(values,.5,self=owner),
        saRa:::.saraPercentileSkewness(values,.5))

    expect_identical(
        saRa:::.saraPercentileSkewness(values,.8,self=owner),
        saRa:::.saraPercentileSkewness(values,.8))

    expect_length(seen, 0L)

})


test_that("descriptive validation translates native errors and preserves external details", {

    seen <- character()

    owner <- list(options=list(translate=function(text, n=1) {
        seen <<- c(seen, text)
        paste0("translated: ", text)
    }))

    expect_error(
        saRa:::.saraPercentileSkewness(c(1,2,3),.6,self=owner),
        "translated: Skewness coverage must be 0.5 or 0.8",
        fixed=TRUE)

    result <- saRa:::.saraComputeNumeric(
        c(1,2,3),
        list(trimmean=TRUE,irange=TRUE,pc=TRUE),
        accessors=list(
            trim=function() .6,
            inner=function() .3,
            percentiles=function() 1.2
        ),
        self=owner
    )

    errors <- attr(result,"errors")

    expect_identical(
        errors$trimmean,
        "translated: Percentage per tail must be at least 0 and less than 50")

    expect_identical(
        errors$ir,
        "translated: Inner-range coverage must be between 50 and 99 percent")

    expect_identical(
        errors$perc1,
        "translated: Percentiles must be numbers between 0 and 100")

    expect_true(all(is.nan(unlist(
        result[c("trimmean","ir","perc1")]
    ))))

    ordinal <- ordered(
        c("Low","Medium","High"),
        levels=c("Low","Medium","High")
    )

    result <- saRa:::.saraOrdinalSummary(
        ordinal,
        list(range=TRUE),
        self=owner
    )

    expect_identical(
        attr(result,"errors")$range,
        "translated: Not applicable: this statistic requires numeric values; the variable contains text categories")

    expect_true(is.nan(result$range))

    result <- saRa:::.saraComputeNumeric(
        c(1,2,3),
        list(trimmean=TRUE),
        accessors=list(
            trim=function() stop("External error detail")
        ),
        self=owner
    )

    expect_identical(
        attr(result,"errors")$trimmean,
        "External error detail")

    expect_false("External error detail" %in% seen)

})


test_that("normality errors use native translation exactly once", {

    seen <- character()

    owner <- list(options=list(translate=function(text,n=1) {
        seen <<- c(seen,text)
        paste0("translated: ",text)
    }))

    expect_error(
        saRa:::.saraNormalityTest(1,"swtest",self=owner),
        "translated: Requires at least two non-missing observations",
        fixed=TRUE)

    expect_error(
        saRa:::.saraNormalityTest(c(1,2,Inf),"swtest",self=owner),
        "translated: Infinite values are not supported",
        fixed=TRUE)

    expect_error(
        saRa:::.saraNormalityTest(rep(2,10),"swtest",self=owner),
        "translated: Requires a non-constant variable",
        fixed=TRUE)

    expect_error(
        saRa:::.saraNormalityTest(c(1,2,4,8),"unknown",self=owner),
        "translated: Unknown normality test",
        fixed=TRUE)

    expect_identical(seen,c(
        "Requires at least two non-missing observations",
        "Infinite values are not supported",
        "Requires a non-constant variable",
        "Unknown normality test"
    ))

})


test_that("normality results and external errors are independent of translation", {

    seen <- character()

    owner <- list(options=list(translate=function(text,n=1) {
        seen <<- c(seen,text)
        paste0("translated: ",text)
    }))

    x <- c(1,2,3,4,5,7,8,9,11,13,16,20)

    for (test in c("swtest","adtest","lillietest")) {

        plain <- saRa:::.saraNormalityTest(x,test)

        marked <- saRa:::.saraNormalityTest(
            x,test,self=owner)

        expect_identical(marked$statistic,plain$statistic)

        expect_identical(marked$p.value,plain$p.value)
    }

    expect_length(seen,0L)

    # External Shapiro-Wilk sample-size error.

    reference <- tryCatch(
        stats::shapiro.test(c(1,2)),
        error=conditionMessage
    )

    actual <- tryCatch(
        saRa:::.saraNormalityTest(c(1,2),"swtest",self=owner),
        error=conditionMessage
    )

    expect_identical(actual,reference)

    # External Anderson-Darling sample-size error.

    reference <- tryCatch(
        nortest::ad.test(c(1,2,3)),
        error=conditionMessage
    )

    actual <- tryCatch(
        saRa:::.saraNormalityTest(c(1,2,3),"adtest",self=owner),
        error=conditionMessage
    )

    expect_identical(actual,reference)

    expect_length(seen,0L)

})


test_that("effect-size validation translates messages at their origin", {

    seen <- character()

    context <- new.env(parent=asNamespace("saRa"))

    context$self <- list(options=list(
        cohend=FALSE,
        rbp=TRUE,
        probsup=FALSE,
        etasq=FALSE,
        omegasq=FALSE,
        kwind=FALSE,
        translate=function(text,n=1) {
            seen <<- c(seen,text)
            paste0("translated: ",text)
        }
    ))

    compute <- getFromNamespace(
        "bivmixClass","saRa"
    )$private_methods$.computeEffSIndices

    environment(compute) <- context

    # One observed group.

    result <- compute(data.frame(
        c=c(1,2,3),
        f=factor(rep("A",3))
    ))

    expect_identical(
        attr(result,"errors")$rbp,
        "translated: At least two observed groups are required")

    expect_true(is.nan(result$rbp))

    # Three observed groups.

    result <- compute(data.frame(
        c=c(1,2,3,4,5,6),
        f=factor(rep(c("A","B","C"),each=2))
    ))

    expect_identical(
        attr(result,"errors")$rbp,
        "translated: This effect size requires exactly two observed groups")

    # Two groups and an undefined Kruskal-Wallis effect size:
    # n-k equals zero.

    context$self$options$rbp <- FALSE
    context$self$options$kwind <- TRUE

    result <- compute(data.frame(
        c=c(1,2),
        f=factor(c("A","B"))
    ))

    expect_identical(
        attr(result,"errors")$kwind,
        "translated: Effect size is undefined for these data")

    expect_identical(seen,c(
        "At least two observed groups are required",
        "This effect size requires exactly two observed groups",
        "Effect size is undefined for these data"
    ))

    # Valid numerical conversion and effect size.

    seen <- character()

    context$self$options$rbp <- TRUE
    context$self$options$kwind <- FALSE

    fixture <- data.frame(
        c=c(1,2,3,5,6,7),
        f=factor(rep(c("A","B"),each=3))
    )

    result <- compute(fixture)

    expect_equal(
        result$rbp,
        stats::cor(fixture$c,as.numeric(fixture$f)))

    expect_length(seen,0L)

})


test_that("translated normality errors reach native cell footnotes", {

    seen <- character()

    opts <- list(
        vars="Score",
        groupBy=NULL,
        chisqtest=FALSE,
        kstest=FALSE,
        swtest=TRUE,
        adtest=FALSE,
        lillietest=FALSE,
        sftest=FALSE,
        cvmtest=FALSE,
        translate=function(text,n=1) {
            seen <<- c(seen,text)
            paste0("translated: ",text)
        }
    )

    table <- jmvcore::Table$new(
        options=jmvcore::Options$new(),
        name="normality",
        columns=list(
            list(name="depvar",type="text"),
            list(name="group",type="text"),
            list(name="stat[swtest]",type="number"),
            list(name="p[swtest]",type="number")
        )
    )

    context <- new.env(parent=asNamespace("saRa"))

    context$self <- list(
        options=opts,
        results=list(normtests=table),
        data=data.frame(Score=rep(2,10))
    )

    context$private <- list(
        .tests="swtest", .preparePlots=function() NULL
    )

    run <- getFromNamespace(
        "testnormClass","saRa"
    )$private_methods$.run

    environment(run) <- context

    run()

    cell <- table$getCell(
        col="stat[swtest]",
        rowKey=list(variable="Score",group="")
    )

    expect_true(is.nan(cell$value))

    expect_identical(
        unname(as.character(cell$footnotes)),
        "translated: Requires a non-constant variable")

    expect_identical(
        seen,
        "Requires a non-constant variable")

})


test_that("rank helpers translate native validation errors exactly once", {

    seen <- character()

    owner <- list(options=list(translate=function(text,n=1) {
        seen <<- c(seen,text)
        paste0("translated: ",text)
    }))

    expect_error(
        saRa:::.saraSignedRanks(c(1,Inf),c(0,0),self=owner),
        "translated: Infinite paired differences are not supported",
        fixed=TRUE)

    expect_error(
        saRa:::.saraSignedRanks(c(1,2),c(1,2),self=owner),
        "translated: All observations are tied",
        fixed=TRUE)

    expect_error(
        saRa:::.saraMWZ(c(1,2),factor(c("A","A")),self=owner),
        "translated: Requires two observed groups and finite values",
        fixed=TRUE)

    expect_error(
        saRa:::.saraMWZ(rep(2,4),factor(c("A","A","B","B")),self=owner),
        "translated: All observations are tied",
        fixed=TRUE)

    expect_identical(seen,c(
        "Infinite paired differences are not supported",
        "All observations are tied",
        "Requires two observed groups and finite values",
        "All observations are tied"
    ))

    seen <- character()

    data <- data.frame(
        dep=rep(2,6),
        group=factor(rep(c("A","B"),each=3))
    )

    result <- saRa:::.saraMWTest(
        data,"zstat",self=owner)

    expect_true(jmvcore::isError(result))

    expect_identical(
        jmvcore::extractErrorMessage(result),
        "translated: All observations are tied")

    expect_identical(seen,"All observations are tied")

    # Render the already translated error without translating again.

    values <- NULL
    note <- NULL

    table <- list(
        setRow=function(rowKey,value) {
            values <<- value
        },
        addFootnote=function(rowKey,column,message) {
            note <<- message
        }
    )

    ok <- saRa:::.saraWriteRankResult(
        table,"Score","zstat",result,
        withP=TRUE,self=owner)

    expect_false(ok)

    expect_true(all(is.nan(unlist(values))))

    expect_identical(
        note,
        "translated: All observations are tied")

    expect_identical(seen,"All observations are tied")

})


test_that("rank-error normalization preserves unknown external details", {

    seen <- character()

    owner <- list(options=list(translate=function(text,n=1) {
        seen <<- c(seen,text)
        paste0("translated: ",text)
    }))

    expect_identical(
        saRa:::.saraRankTestError(
            "not enough (non-missing) 'x' observations",
            self=owner),
        "translated: One or both variables do not contain enough observations")

    expect_identical(
        saRa:::.saraRankTestError(
            "grouping factor must have exactly 2 levels",
            self=owner),
        "translated: One or both groups do not contain enough observations")

    expect_identical(
        saRa:::.saraRankTestError(
            "data are essentially constant",self=owner),
        "translated: All observations are tied")

    expect_identical(
        saRa:::.saraRankTestError(
            "External error detail",self=owner),
        "External error detail")

    expect_identical(seen,c(
        "One or both variables do not contain enough observations",
        "One or both groups do not contain enough observations",
        "All observations are tied"
    ))

})


test_that("median confidence validation and HL notes use native translation", {

    seen <- character()

    owner <- list(options=list(translate=function(text,n=1) {
        seen <<- c(seen,text)
        paste0("translated: ",text)
    }))

    expect_error(
        saRa:::.saraExactMedianCI(c(1,2,3),conf.level=1.2,self=owner),
        "translated: Confidence level must be between zero and one",
        fixed=TRUE)

    expect_error(
        saRa:::.saraExactMedianCI(c(1,Inf),self=owner),
        "translated: Exact median confidence interval requires finite observations",
        fixed=TRUE)

    expect_error(
        saRa:::.saraBootstrapMedian(c(1,Inf),self=owner),
        "translated: Requires finite observations",
        fixed=TRUE)

    expect_error(
        saRa:::.saraMedianIntervals(
            list(A=c(1,2,3)),"unknown",.95,self=owner),
        "translated: Unknown median confidence-interval method",
        fixed=TRUE)

    result <- saRa:::.saraMedianIntervals(
        list(A=c(1,Inf)),
        "exact",.95,details=TRUE,self=owner)

    expect_identical(
        result$errors[[1L]],
        "translated: Exact median confidence interval requires finite observations")

    expect_true(all(is.nan(result$values)))

    expect_error(
        saRa:::.saraHodgesLehmann(
            c(1,2,3),c(1,2,3),paired=TRUE,self=owner),
        "translated: Hodges–Lehmann confidence interval is unavailable because all paired differences are zero.",
        fixed=TRUE)

    expect_error(
        saRa:::.saraHodgesLehmann(
            rep(2,4),
            group=factor(c("A","A","B","B")),
            self=owner),
        "translated: Hodges–Lehmann confidence interval is unavailable because all observations are tied.",
        fixed=TRUE)

    paired <- saRa:::.saraHodgesLehmann(
        5,2,paired=TRUE,details=TRUE,self=owner)

    expect_identical(
        paired$note,
        "translated: Hodges–Lehmann confidence interval is unavailable because only one complete pair is available.")

    independent <- saRa:::.saraHodgesLehmann(
        c(5,2),group=factor(c("A","B")),
        details=TRUE,self=owner)

    expect_identical(
        independent$note,
        "translated: Hodges–Lehmann confidence interval is unavailable because only one observation per group is available.")

})


test_that("median plot errors and valid rank results respect translation context", {

    seen <- character()

    owner <- list(options=list(translate=function(text,n=1) {
        seen <<- c(seen,text)
        paste0("translated: ",text)
    }))

    expect_error(
        saRa:::.saraMedianPlotData(
            c("A","B"),c(2,3),matrix(1,1,2),self=owner),
        "translated: Median plot values and confidence intervals are not aligned",
        fixed=TRUE)

    expect_error(
        saRa:::.saraMedianPlot(NULL,"Median",self=owner),
        "translated: No finite medians are available for this plot",
        fixed=TRUE)

    seen <- character()

    x <- c(1,2,4,5,7,9,10,12)
    y <- c(2,4,6,8,9,11,13,16)

    expect_identical(
        saRa:::.saraSignedRanks(x,y,self=owner),
        saRa:::.saraSignedRanks(x,y))

    expect_identical(
        saRa:::.saraExactMedianCI(x,self=owner),
        saRa:::.saraExactMedianCI(x))

    expect_length(seen,0L)

})


test_that("named confidence placeholders support reordered translations", {

    seen <- character()

    dictionary <- c(
        "{ciWidth}% Confidence Interval" =
            "Confidence interval: {ciWidth}%",

        "Median ({ciWidth}% CI)" =
            "{ciWidth}% CI for the median",

        "Requested confidence level {requested}% is not reachable, {reported}% reported instead" =
            "Reported: {reported}%; requested: {requested}%"
    )

    owner <- list(options=list(translate=function(text,n=1) {

        seen <<- c(seen,text)

        if (text %in% names(dictionary))
            return(unname(dictionary[[text]]))

        text
    }))

    # Median confidence heading.

    expect_identical(
        saRa:::.saraMedianConfidenceHeading(
            c(.95,.95),.95,self=owner),
        "Confidence interval: 95%")

    # Hodges-Lehmann confidence heading.

    expect_identical(
        saRa:::.saraHLConfidenceHeading(
            .96,.99,self=owner),
        "Confidence interval: 96%")

    # Preserve non-integer achieved confidence levels.

    expect_identical(
        saRa:::.saraMedianConfidenceHeading(
            .9375,.90,self=owner),
        "Confidence interval: 93.75%")

    expect_identical(
        saRa:::.saraHLConfidenceHeading(
            .96875,.99,self=owner),
        "Confidence interval: 96.875%")

    # Reorder requested and reported confidence levels.

    expect_identical(
        saRa:::.saraHLConfidenceNote(
            .99,.96,self=owner),
        "Reported: 96%; requested: 99%")

    expect_identical(
        saRa:::.saraHLConfidenceNote(
            .99,.96875,self=owner),
        "Reported: 96.875%; requested: 99%")

    expect_null(
        saRa:::.saraHLConfidenceNote(
            .95,.95,self=owner))

    # Reorder the confidence level in plot legends.

    state <- list(
        median=c(5,6),
        lower=c(3,4),
        upper=c(7,8),
        confidence=c(.95,.95)
    )

    expect_identical(
        saRa:::.saraMedianPlotLabel(
            state,95,self=owner),
        "95% CI for the median")

    expect_identical(
        saRa:::.saraMWMedianPlotLabel(
            state,95,self=owner),
        "95% CI for the median")

    expect_identical(
        saRa:::.saraMedianPlotLabel(
            state,97.5,self=owner),
        "97.5% CI for the median")

    # Check that translation receives complete templates,
    # never partially formatted strings.

    expect_setequal(seen,names(dictionary))

    expect_identical(
        seen,
        c(
            rep("{ciWidth}% Confidence Interval",4),
            rep(
                "Requested confidence level {requested}% is not reachable, {reported}% reported instead",
                2
            ),
            rep("Median ({ciWidth}% CI)",3)
        )
    )

})


test_that("complete distribution titles support reordered translations", {

    seen <- character()

    dictionary <- c(
        "Binomial" = "Distribución binomial",
        "Normal" = "Distribución normal",

        "{distribution}: Quantile = {quantiles}" =
            "Cuantil = {quantiles} — {distribution}",

        "{distribution}: Pr(X = {x}) = {probability}" =
            "Pr(X = {x}) = {probability} — {distribution}",

        "{distribution}: f({x}) = {density}" =
            "f({x}) = {density} — {distribution}",

        "{distribution}: Pr(X ≤ {x}) = {probability}" =
            "Pr(X ≤ {x}) = {probability} — {distribution}",

        "{distribution}: Pr(X > {x}) = {probability}" =
            "Pr(X > {x}) = {probability} — {distribution}",

        "{distribution}: Pr({lower} ≤ X ≤ {upper}) = {probability}" =
            "Pr({lower} ≤ X ≤ {upper}) = {probability} — {distribution}"
    )

    owner <- list(options=list(translate=function(text,n=1) {

        seen <<- c(seen,text)

        if (text %in% names(dictionary))
            return(unname(dictionary[[text]]))

        text
    }))

    theme <- list(
        palette="jmv",
        color=c("black","blue"),
        fill=c("grey80","grey50")
    )

    discrete_options <- list(
        distros="binom",
        binomn=10,
        binomp=.5,
        ppvalue=5,
        x1value=3,
        x2value=7,
        pqvalue=.95,
        tail="left"
    )

    continuous_options <- list(
        cdistros="norm",
        mu=0,
        sigma=1,
        contppvalue=0,
        contx1value=-1,
        contx2value=1,
        contpqvalue=.95,
        conttail="left"
    )

    number <- function(x) format(signif(x,3),trim=TRUE)

    # Reference expressions are computed independently
    # of the module's distribution helpers.

    discrete_labels <- c(
        density=paste0(
            "Pr(X = 5) = ",
            number(stats::dbinom(5,10,.5))),

        cdf=paste0(
            "Pr(X ≤ 5) = ",
            number(stats::pbinom(5,10,.5))),

        survival=paste0(
            "Pr(X > 5) = ",
            number(stats::pbinom(
                5,10,.5,lower.tail=FALSE))),

        interval=paste0(
            "Pr(3 ≤ X ≤ 7) = ",
            number(stats::pbinom(7,10,.5) -
                   stats::pbinom(2,10,.5))),

        quantile=paste0(
            "Quantile = ",
            number(stats::qbinom(.95,10,.5)))
    )

    continuous_labels <- c(
        density=paste0(
            "f(0) = ",
            number(stats::dnorm(0))),

        cdf=paste0(
            "Pr(X ≤ 0) = ",
            number(stats::pnorm(0))),

        survival=paste0(
            "Pr(X > 0) = ",
            number(stats::pnorm(
                0,lower.tail=FALSE))),

        interval=paste0(
            "Pr(-1 ≤ X ≤ 1) = ",
            number(stats::pnorm(1) -
                   stats::pnorm(-1))),

        quantile=paste0(
            "Quantile = ",
            number(stats::qnorm(.95)))
    )

    for (discrete in c(TRUE,FALSE)) {

        options <- if(discrete)
            discrete_options else continuous_options

        labels <- if(discrete)
            discrete_labels else continuous_labels

        distribution <- if(discrete)
            "Binomial" else "Normal"

        translated_distribution <- unname(
            dictionary[[distribution]]
        )

        for (kind in names(labels)) {

            plain <- saRa:::.saraDistributionPlot(
                options,kind,discrete,
                ggplot2::theme_minimal(),theme)

            translated <- saRa:::.saraDistributionPlot(
                options,kind,discrete,
                ggplot2::theme_minimal(),theme,
                self=owner)

            expected <- unname(labels[[kind]])

            # English title remains unchanged.

            expect_identical(
                plain$labels$title,
                paste0(distribution,": ",expected))

            # Complete translated title with reordered parameters.

            if (kind=="quantile")
                expected <- sub(
                    "Quantile","Cuantil",
                    expected,fixed=TRUE)

            expect_identical(
                translated$labels$title,
                paste0(
                    expected," — ",
                    translated_distribution))

            # Original plotting data remain unchanged.

            expect_identical(
                translated$data,
                plain$data)

            # Built plot layers, including shaded areas,
            # remain independent of translation.

            expect_equal(
                ggplot2::ggplot_build(translated)$data,
                ggplot2::ggplot_build(plain)$data)
        }
    }

    # All six complete templates must reach the translator.

    expect_true(all(
        names(dictionary)[-(1:2)] %in% seen
    ))

    # The former isolated title fragment is no longer used.

    expect_false("Quantile" %in% seen)

})


test_that("distribution quantile titles preserve multiple and infinite values", {

    owner <- list(options=list(
        translate=function(text,n=1) {

            if (text=="Normal")
                return("Distribución normal")

            if (text=="{distribution}: Quantile = {quantiles}")
                return("{quantiles} — {distribution}")

            text
        }
    ))

    theme <- list(
        palette="jmv",
        color=c("black","blue"),
        fill=c("grey80","grey50")
    )

    options <- list(
        cdistros="norm",
        mu=0,
        sigma=1,
        contppvalue=0,
        contx1value=-1,
        contx2value=1,
        contpqvalue=.95,
        conttail="central"
    )

    plot <- saRa:::.saraDistributionPlot(
        options,"quantile",FALSE,
        ggplot2::theme_minimal(),theme,
        self=owner)

    expect_identical(
        plot$labels$title,
        "-1.96, 1.96 — Distribución normal")

    # Infinite upper quantile.

    options$conttail <- "left"
    options$contpqvalue <- 1

    plot <- saRa:::.saraDistributionPlot(
        options,"quantile",FALSE,
        ggplot2::theme_minimal(),theme,
        self=owner)

    expect_identical(
        plot$labels$title,
        "Inf — Distribución normal")

    expect_true(all(is.finite(plot$data$x)))

    expect_match(
        plot$labels$caption,
        "Infinite quantiles are reported exactly",
        fixed=TRUE)

    # Infinite lower quantile.

    options$contpqvalue <- 0

    plot <- saRa:::.saraDistributionPlot(
        options,"quantile",FALSE,
        ggplot2::theme_minimal(),theme,
        self=owner)

    expect_identical(
        plot$labels$title,
        "-Inf — Distribución normal")

    expect_true(all(is.finite(plot$data$x)))

})


test_that("complete explanatory plot messages support reordered translations", {

    seen <- character()

    dictionary <- c(
        "Lorenz curve unavailable.\n{reason}" =
            "{reason}\nCurva de Lorenz no disponible.",

        "Q-Q plot unavailable.\n{reason}" =
            "{reason}\nGráfico Q-Q no disponible.",

        "Standardized ECDF unavailable.\n{reason}" =
            "{reason}\nGráfico ECDF no disponible.",

        "Gini and Lorenz require non-negative values" =
            "Se requieren valores no negativos.",

        "The variable is constant or its standard deviation is not finite." =
            "La variable es constante.",

        "At least two finite observations are required." =
            "Se requieren dos observaciones finitas."
    )

    owner <- list(options=list(translate=function(text,n=1) {

        seen <<- c(seen,text)

        if (text %in% names(dictionary))
            return(unname(dictionary[[text]]))

        text
    }))

    palette <- list(
        color=c("black","blue"),
        fill=c("grey80","grey50")
    )

    # --------------------------------------------------
    # Lorenz: translated reason precedes the heading.
    # --------------------------------------------------

    plot <- saRa:::.saraLorenzPlot(
        c(-1,2),
        "Score",
        ggplot2::theme_minimal(),
        palette,
        self=owner)

    label <- ggplot2::ggplot_build(plot)$data[[1L]]$label

    expect_identical(
        gsub("[[:space:]]+"," ",label),
        paste(
            "Se requieren valores no negativos.",
            "Curva de Lorenz no disponible."))

    expect_identical(seen,c(
        "Gini and Lorenz require non-negative values",
        "Lorenz curve unavailable.\n{reason}"
    ))

    expect_error(
        ggplot2::ggplotGrob(plot),NA)

    # --------------------------------------------------
    # Q-Q: constant variable.
    # --------------------------------------------------

    seen <- character()

    plot <- saRa:::.saraNormalityPlot(
        data.frame(Score=rep(2,10)),
        "Score",
        kind="qq",
        ggtheme=ggplot2::theme_minimal(),
        self=owner)

    expect_identical(
        plot$layers[[1L]]$data$label,
        "La variable es constante.\nGráfico Q-Q no disponible.")

    expect_identical(seen,c(
        "The variable is constant or its standard deviation is not finite.",
        "Q-Q plot unavailable.\n{reason}"
    ))

    expect_error(
        ggplot2::ggplotGrob(plot),NA)

    # --------------------------------------------------
    # ECDF: constant variable.
    # --------------------------------------------------

    seen <- character()

    plot <- saRa:::.saraNormalityPlot(
        data.frame(Score=rep(2,10)),
        "Score",
        kind="ecdf",
        ggtheme=ggplot2::theme_minimal(),
        self=owner)

    expect_identical(
        plot$layers[[1L]]$data$label,
        "La variable es constante.\nGráfico ECDF no disponible.")

    expect_identical(seen,c(
        "The variable is constant or its standard deviation is not finite.",
        "Standardized ECDF unavailable.\n{reason}"
    ))

    expect_error(
        ggplot2::ggplotGrob(plot),NA)

    # --------------------------------------------------
    # Q-Q: insufficient observations.
    # --------------------------------------------------

    seen <- character()

    plot <- saRa:::.saraNormalityPlot(
        data.frame(Score=c(2,NA_real_)),
        "Score",
        kind="qq",
        ggtheme=ggplot2::theme_minimal(),
        self=owner)

    expect_identical(
        plot$layers[[1L]]$data$label,
        paste0(
            "Se requieren dos observaciones finitas.",
            "\nGráfico Q-Q no disponible."))

    expect_identical(seen,c(
        "At least two finite observations are required.",
        "Q-Q plot unavailable.\n{reason}"
    ))

    expect_error(
        ggplot2::ggplotGrob(plot),NA)

})


test_that("valid plot data remain independent of explanatory translations", {

    seen <- character()

    owner <- list(options=list(translate=function(text,n=1) {

        seen <<- c(seen,text)

        paste0("translated: ",text)
    }))

    palette <- list(
        color=c("black","blue"),
        fill=c("grey80","grey50")
    )

    values <- c(1,2,4,5,7,9,10,12)

    plain <- saRa:::.saraLorenzPlot(
        values,"Score",
        ggplot2::theme_minimal(),
        palette)

    translated <- saRa:::.saraLorenzPlot(
        values,"Score",
        ggplot2::theme_minimal(),
        palette,self=owner)

    expect_identical(
        plain$data,translated$data)

    expect_equal(
        ggplot2::ggplot_build(plain)$data,
        ggplot2::ggplot_build(translated)$data)

    expect_false(any(grepl(
        "{reason}",seen,fixed=TRUE)))

    data <- data.frame(Score=values)

    for(kind in c("qq","ecdf")) {

        seen <- character()

        plain <- saRa:::.saraNormalityPlot(
            data,"Score",
            kind=kind,
            ggtheme=ggplot2::theme_minimal())

        translated <- saRa:::.saraNormalityPlot(
            data,"Score",
            kind=kind,
            ggtheme=ggplot2::theme_minimal(),
            self=owner)

        expect_identical(
            plain$data,translated$data)

        expect_equal(
            ggplot2::ggplot_build(plain)$data,
            ggplot2::ggplot_build(translated)$data)

        expect_false(any(grepl(
            "{reason}",seen,fixed=TRUE)))
    }

})


test_that("distribution probability labels preserve native table structure", {

    probabilities <- c(0,.025,.5,.975,1)

    # --------------------------------------------------
    # Continuous distribution: standard normal.
    # --------------------------------------------------

    continuous <- saRa::contvars(
        cdistros="norm",
        mu=0,
        sigma=1,
        contvaluesfunc="-1,0,1",
        contpdf=TRUE,
        contcdf=TRUE,
        contsurv=TRUE,
        contqvalues="0,0.025,0.5,0.975,1",
        conticdf=TRUE
    )

    table <- continuous$Contquantstab
    values <- table$asDF

    expect_equal(table$rowCount,5L)

    expect_true(all(
        c("contquantValues","contlTail","contrTail")
            %in% names(values)
    ))

    expect_identical(
        as.character(values$contquantValues),
        paste0("Prob = ",probabilities))

    expect_equal(
        values$contlTail,
        stats::qnorm(probabilities))

    expect_equal(
        values$contrTail,
        stats::qnorm(
            probabilities,lower.tail=FALSE))

    expect_identical(
        as.character(
            continuous$Contprobstab$asDF$contvarValues),
        c("x = -1","x = 0","x = 1"))

    # --------------------------------------------------
    # Discrete distribution: binomial.
    # --------------------------------------------------

    discrete <- saRa::discvars(
        distros="binom",
        binomn=10,
        binomp=.5,
        valuesfunc="0,5,10",
        qvalues="0,0.025,0.5,0.975,1"
    )

    table <- discrete$quantstab
    values <- table$asDF

    expect_equal(table$rowCount,5L)

    expect_true(all(
        c("quantValues","lTail","rTail")
            %in% names(values)
    ))

    expect_identical(
        as.character(values$quantValues),
        paste0("Prob = ",probabilities))

    expect_equal(
        values$lTail,
        stats::qbinom(probabilities,10,.5))

    expect_equal(
        values$rTail,
        stats::qbinom(
            probabilities,10,.5,lower.tail=FALSE))

    expect_identical(
        as.character(
            discrete$probstab$asDF$varValues),
        c("x = 0","x = 5","x = 10"))

})


test_that("native confidence notes retain formatted coverage and cell attachment", {

    data <- data.frame(
        Value=c(3,5,5,8,9,2,4,5,6,7,10,12),
        Group=factor(rep(c("A","B"),c(5,7)))
    )

    result <- suppressWarnings(saRa::umw(
        data,
        vars="Value",
        group="Group",
        ciMedians=TRUE,
        ciWidth=90
    ))

    table <- result$cisMed

    expected <- c(
        "Requested confidence level: 90%; reported confidence level: 93.75%.",
        "Requested confidence level: 90%; reported confidence level: 98.44%."
    )

    notes <- as.character(table$footnotes)

    expect_setequal(notes,expected)

    for (g in seq_len(2L)) {

        cell <- table$getCell(
            col=paste0("cilMed[",g,"]"),
            rowKey="Value")

        expect_identical(
            unname(as.character(cell$footnotes)),
            expected[g])
    }

    expect_identical(
        table$getColumn("cilMed[1]")$superTitle,
        "Confidence Interval (level reported per group)")

    # Paired Hodges-Lehmann confidence intervals.

    paired <- data.frame(
        Before=c(11,12,8,10,13,9,14,7,NA,15),
        After=rep(10,10)
    )

    result <- suppressWarnings(saRa::wilcoxT(
        paired,
        pairs=list(list(i1="Before",i2="After")),
        ciHLps=TRUE,
        ciWidthps=99
    ))

    reference <- suppressWarnings(stats::wilcox.test(
        paired$Before,
        paired$After,
        paired=TRUE,
        conf.int=TRUE,
        conf.level=.99
    ))

    achieved <- attr(reference$conf.int,"conf.level")

    table <- result$cisHLps

    expected <- saRa:::.saraHLConfidenceNote(
        .99,achieved)

    if(is.null(expected)) {

        expect_length(table$footnotes,0L)

    } else {

        expect_true(
            expected %in% as.character(table$footnotes))
    }

    expect_equal(
        as.numeric(table$asDF[[3L]]),
        unname(reference$conf.int[1L]))

    expect_equal(
        as.numeric(table$asDF[[4L]]),
        unname(reference$conf.int[2L]))

})


test_that("translated distribution tables preserve internal identifiers", {

    seen <- character()

    translator <- function(text,n=1) {

        seen <<- c(seen,text)

        dictionary <- c(
            "Normal" = "Distribución normal",
            "Binomial" = "Distribución binomial",
            "Prob = {probability}" =
                "{probability} (probabilidad)"
        )

        if(text %in% names(dictionary))
            return(unname(dictionary[[text]]))

        text
    }

    # Capture table writes using the actual analysis methods.

    capture_table <- function() {

        rows <- new.env(parent=emptyenv())

        list(
            rows=rows,
            setRow=function(rowNo,values) {
                rows[[as.character(rowNo)]] <- values
                invisible(NULL)
            },
            setNote=function(...) invisible(NULL)
        )
    }

    probabilities <- c(0,.025,.5,.975,1)

    for(discrete in c(FALSE,TRUE)) {

        seen <- character()

        info <- capture_table()
        prob <- capture_table()
        quant <- capture_table()

        context <- new.env(parent=asNamespace("saRa"))

        if(discrete) {

            opts <- list(
                distros="binom",
                binomn=10,
                binomp=.5,
                translate=translator
            )

            results <- list(
                InfoTab=info,
                probstab=prob,
                quantstab=quant
            )

            context$private <- list(
                .getProbValues=function() c(0,5,10),
                .getQuantValues=function() probabilities
            )

            class_name <- "discvarsClass"
            label_column <- "quantValues"
            left_column <- "lTail"
            right_column <- "rTail"
            variable_column <- "varValues"

            expected_left <- stats::qbinom(
                probabilities,10,.5)

            expected_right <- stats::qbinom(
                probabilities,10,.5,lower.tail=FALSE)

            expected_points <- c("x = 0","x = 5","x = 10")
            expected_distribution <- "Distribución binomial"

        } else {

            opts <- list(
                cdistros="norm",
                mu=0,
                sigma=1,
                translate=translator
            )

            results <- list(
                ContInfoTab=info,
                Contprobstab=prob,
                Contquantstab=quant
            )

            context$private <- list(
                .getcontProbValues=function() c(-1,0,1),
                .getcontQuantValues=function() probabilities
            )

            class_name <- "contvarsClass"
            label_column <- "contquantValues"
            left_column <- "contlTail"
            right_column <- "contrTail"
            variable_column <- "contvarValues"

            expected_left <- stats::qnorm(probabilities)

            expected_right <- stats::qnorm(
                probabilities,lower.tail=FALSE)

            expected_points <- c("x = -1","x = 0","x = 1")
            expected_distribution <- "Distribución normal"
        }

        context$self <- list(
            options=opts,
            results=results
        )

        run <- getFromNamespace(
            class_name,"saRa"
        )$private_methods$.run

        environment(run) <- context

        if(discrete) {

            methods <- getFromNamespace(
                class_name,"saRa"
            )$private_methods

            helpers <- c(
                ".writeDistributionInfo",
                ".writeProbabilities",
                ".computeProbabilities",
                ".writeQuantiles",
                ".computeQuantiles"
            )

            for(helper in helpers) {

                fun <- methods[[helper]]
                environment(fun) <- context

                context$private[[helper]] <- fun
            }
        }

        expect_error(run(),NA)

        expect_setequal(
            ls(quant$rows),
            as.character(seq_along(probabilities)))

        for(i in seq_along(probabilities)) {

            row <- quant$rows[[as.character(i)]]

            expect_setequal(
                names(row),
                c(label_column,left_column,right_column))

            expect_identical(
                row[[label_column]],
                paste0(
                    probabilities[i],
                    " (probabilidad)"))

            expect_equal(
                row[[left_column]],
                expected_left[i])

            expect_equal(
                row[[right_column]],
                expected_right[i])
        }

        expect_identical(
            vapply(
                as.character(1:3),
                function(i)
                    prob$rows[[i]][[variable_column]],
                character(1),
                USE.NAMES=FALSE
            ),
            expected_points)

        expect_identical(
            info$rows[["1"]]$DistributionColumn,
            expected_distribution)

        expect_equal(
            sum(seen=="Prob = {probability}"),
            length(probabilities))
    }

})


test_that("distribution validation translates complete named templates", {

    seen <- character()

    translator <- function(text,n=1) {

        seen <<- c(seen,text)

        dictionary <- c(
            "Quantile values must be between 0 and 1 ({values})." =
                "Valores incorrectos: {values}; se requiere [0,1].",

            "Quantile values must be real numbers between 0 and 1 ({values})." =
                "Valores incorrectos: {values}; se requiere [0,1].",

            "Random variable values must be non-negative integers ({values})." =
                "Valores incorrectos: {values}; se requieren enteros no negativos.",

            "Random variable value must be a non-negative number ({value})." =
                "{value}: se requiere un valor no negativo."
        )

        if(text %in% names(dictionary))
            return(unname(dictionary[[text]]))

        text
    }

    context <- new.env(parent=asNamespace("saRa"))

    context$self <- list(options=list(
        cdistros="norm",
        contqvalues="-0.1,0.5,1.2",
        translate=translator
    ))

    methods <- getFromNamespace(
        "contvarsClass","saRa"
    )$private_methods

    fun <- methods$.getcontQuantValues
    environment(fun) <- context

    expect_error(
        fun(),
        "Valores incorrectos: -0.1,1.2; se requiere [0,1].",
        fixed=TRUE)

    expect_identical(
        seen,
        "Quantile values must be between 0 and 1 ({values}).")

    # Valid values must remain unaffected by translation.

    seen <- character()

    context$self$options$contqvalues <- "1,0.5,0,0.5"

    expect_equal(
        fun(),
        c(0,.5,1))

    expect_length(seen,0L)

    # Discrete distribution quantile validation.

    seen <- character()

    context$self$options$qvalues <- "-0.1,0.5,1.2"

    methods <- getFromNamespace(
        "discvarsClass","saRa"
    )$private_methods

    fun <- methods$.getQuantValues
    environment(fun) <- context

    expect_error(
        fun(),
        "Valores incorrectos: -0.1,1.2; se requiere [0,1].",
        fixed=TRUE)

    expect_identical(
        seen,
        "Quantile values must be real numbers between 0 and 1 ({values}).")

    # Discrete random-variable values.

    seen <- character()

    context$self$options$valuesfunc <- "-1,0,2.5"

    fun <- methods$.getProbValues
    environment(fun) <- context

    expect_error(
        fun(),
        paste0(
            "Valores incorrectos: -1,2.5; ",
            "se requieren enteros no negativos."),
        fixed=TRUE)

    expect_identical(
        seen,
        "Random variable values must be non-negative integers ({values}).")

    # Continuous non-negative support.

    seen <- character()

    context$self$options$cdistros <- "exp"
    context$self$options$contppvalue <- -2

    methods <- getFromNamespace(
        "contvarsClass","saRa"
    )$private_methods

    fun <- methods$.getcontppvalue
    environment(fun) <- context

    expect_error(
        fun(),
        "-2: se requiere un valor no negativo.",
        fixed=TRUE)

    expect_identical(
        seen,
        "Random variable value must be a non-negative number ({value}).")

})


test_that("ordinal association labels support reordered variable placeholders", {

    seen <- character()

    translator <- function(text,n=1) {

        seen <<- c(seen,text)

        dictionary <- c(
            "Concordant pairs" = "Pares concordantes",
            "Discordant pairs" = "Pares discordantes",
            "Ties in {variable}" =
                "{variable}: empates",
            "Ties in {rowVariable} and {columnVariable}" =
                "Empates conjuntos: {columnVariable} y {rowVariable}"
        )

        if(text %in% names(dictionary))
            return(unname(dictionary[[text]]))

        text
    }

    indices <- c(
        "gammaGK","tauKa","tauKb","tauKc",
        "dSommerR","dSommerC","dSommerS","eWilson"
    )

    columns <- lapply(
        indices,
        function(x) list(
            name=paste0("v[",x,"]"),
            type="number")
    )

    run_analysis <- function(translate) {

        table <- jmvcore::Table$new(
            options=jmvcore::Options$new(),
            name="asocind",
            columns=columns
        )

        table$addRow(rowKey=1,values=list())

        descriptions <- new.env(parent=emptyenv())

        desc <- list(
            setRow=function(rowNo,values) {
                descriptions[[as.character(rowNo)]] <- values
                invisible(NULL)
            }
        )

        context <- new.env(parent=asNamespace("saRa"))

        opts <- c(
            list(
                rows="Severity",
                cols="Frequency",
                translate=translate
            ),
            setNames(
                as.list(rep(TRUE,length(indices))),
                indices
            )
        )

        context$self <- list(
            options=opts,
            results=list(
                asocind=table,
                desc=desc,
                freqs=list(
                    setRow=function(...) invisible(NULL))
            ),
            data=data.frame(
                Severity=ordered(c(1,1,2,2,3,3,3)),
                Frequency=ordered(c(1,2,1,2,2,3,3))
            )
        )

        run <- getFromNamespace(
            "bivordClass","saRa"
        )$private_methods$.run

        environment(run) <- context

        run()

        rows <- lapply(
            as.character(1:5),
            function(i) descriptions[[i]]
        )

        list(
            labels=vapply(rows,function(r) r$names,character(1)),
            values=vapply(rows,function(r) r$values,numeric(1)),
            association=table$asDF
        )
    }

    plain <- run_analysis(
        function(text,n=1) text)

    translated <- run_analysis(translator)

    expect_identical(
        plain$labels,
        c(
            "Concordant pairs",
            "Discordant pairs",
            "Ties in Severity",
            "Ties in Frequency",
            "Ties in Severity and Frequency"
        ))

    expect_identical(
        translated$labels,
        c(
            "Pares concordantes",
            "Pares discordantes",
            "Severity: empates",
            "Frequency: empates",
            "Empates conjuntos: Frequency y Severity"
        ))

    expect_identical(
        translated$values,
        plain$values)

    expect_equal(
        translated$association,
        plain$association)

    expect_equal(
        sum(seen=="Ties in {variable}"),2L)

    expect_equal(
        sum(seen=="Ties in {rowVariable} and {columnVariable}"),1L)

})


test_that("native Mann-Whitney confidence notes support reordered translations", {

    seen <- character()

    translator <- function(text,n=1) {

        seen <<- c(seen,text)

        dictionary <- c(
            "Requested confidence level: {requested}%; reported confidence level: {reported}%." =
                "Nivel obtenido: {reported}%; solicitado: {requested}%.",

            "Confidence Interval (level reported per group)" =
                "Intervalo de confianza (nivel por grupo)"
        )

        if(text %in% names(dictionary))
            return(unname(dictionary[[text]]))

        text
    }

    data <- data.frame(
        Value=c(3,5,5,8,9,2,4,5,6,7,10,12),
        Group=factor(rep(c("A","B"),c(5,7)))
    )

    columns <- lapply(
        c("cilMed[1]","ciuMed[1]",
          "cilMed[2]","ciuMed[2]"),
        function(name)
            list(name=name,type="number")
    )

    # Include the columns populated by the real analysis.

    columns <- c(
        columns,
        list(
            list(name="dep",type="text"),
            list(name="group[1]",type="text"),
            list(name="group[2]",type="text"),
            list(name="median[1]",type="number"),
            list(name="median[2]",type="number")
        )
    )

    table <- jmvcore::Table$new(
        options=jmvcore::Options$new(),
        name="cisMed",
        columns=columns
    )

    table$addRow(rowKey="Value",values=list())

    unused <- list(
        setRow=function(...) invisible(NULL),
        setNote=function(...) invisible(NULL)
    )

    context <- new.env(parent=asNamespace("saRa"))

    context$self <- list(

        data=data,

        options=list(
            vars="Value",
            group="Group",
            ciWidth=90,
            ciMethod="exact",
            numR=1000,
            miss="perAnalysis",
            hypothesis="different",
            ciMedians=TRUE,
            ciHL=FALSE,
            plots=FALSE,
            desc=FALSE,
            mwu=FALSE,
            zstat=FALSE,
            pSup=FALSE,
            rankCorr=FALSE,
            fstat=FALSE,
            translate=translator
        ),

        results=list(
            mwutest=unused,
            cisMed=table,
            cisHL=unused,
            desc=unused
        )
    )

    methods <- getFromNamespace(
        "umwClass","saRa"
    )$private_methods

    # Bind the actual private methods to the same mock
    # context used by .run(). This supports both the
    # original and the decomposed implementation.
    context$private <- new.env(parent=emptyenv())

    for(methodName in names(methods)) {

        method <- methods[[methodName]]

        if(is.function(method)) {

            environment(method) <- context
            context$private[[methodName]] <- method
        }
    }

    run <- context$private$.run

    expect_error(run(),NA)

    expected <- c(
        "Nivel obtenido: 93.75%; solicitado: 90%.",
        "Nivel obtenido: 98.44%; solicitado: 90%."
    )

    expect_setequal(
        as.character(table$footnotes),
        expected)

    # Each note must remain attached to its original cell.

    for(g in seq_len(2L)) {

        cell <- table$getCell(
            col=paste0("cilMed[",g,"]"),
            rowKey="Value"
        )

        expect_identical(
            unname(as.character(cell$footnotes)),
            expected[g])
    }

    # Check that all four headings remain consistent.

    for(column in c(
        "cilMed[1]","ciuMed[1]",
        "cilMed[2]","ciuMed[2]"
    )) {

        expect_identical(
            table$getColumn(column)$superTitle,
            "Intervalo de confianza (nivel por grupo)")
    }

    # Numeric interval endpoints must be unchanged.

    reference <- saRa:::.saraMedianIntervals(
        split(data$Value,data$Group),
        "exact",.90,details=TRUE
    )

    for(g in seq_len(2L)) {

        expect_equal(
            unname(table$getCell(
                col=paste0("cilMed[",g,"]"),
                rowKey="Value")$value),
            unname(reference$values[g,1]))

        expect_equal(
            unname(table$getCell(
                col=paste0("ciuMed[",g,"]"),
                rowKey="Value")$value),
            unname(reference$values[g,2]))
    }

    expect_equal(
        sum(seen==
            "Requested confidence level: {requested}%; reported confidence level: {reported}%."),
        2L)

    expect_equal(
        sum(seen==
            "Confidence Interval (level reported per group)"),
        1L)

})


test_that("paired HL tables translate mixed achieved confidence levels", {

    seen <- character()

    translator <- function(text,n=1) {

        seen <<- c(seen,text)

        dictionary <- c(

            "Requested confidence level {requested}% is not reachable, {reported}% reported instead" =
                "Nivel obtenido: {reported}%; nivel solicitado no alcanzable: {requested}%.",

            "Confidence level: {level}%" =
                "Nivel de confianza: {level}%",

            "Confidence Interval (level reported per row)" =
                "Intervalo de confianza (nivel por fila)"
        )

        if(text %in% names(dictionary))
            return(unname(dictionary[[text]]))

        text
    }

    pairs <- list(
        list(i1="Before1",i2="After1"),
        list(i1="Before2",i2="After2")
    )

    data <- data.frame(
        Before1=c(11,12,8,10,13,9,14,7,15),
        After1=rep(10,9),
        Before2=c(21,22,18,20,23,19,24,17,25),
        After2=rep(20,9)
    )

    columns <- lapply(
        c("hlestimate","cilHL","ciuHL"),
        function(name)
            list(name=name,type="number")
    )

    table <- jmvcore::Table$new(
        options=jmvcore::Options$new(),
        name="cisHLps",
        columns=columns
    )

    for(pair in pairs)
        table$addRow(rowKey=pair,values=list())

    unused <- list(
        setRow=function(...) invisible(NULL),
        setNote=function(...) invisible(NULL),
        addFootnote=function(...) invisible(NULL)
    )

    opts <- list(
        pairs=pairs,
        missps="perAnalysis",
        ciWidthps=99,
        hypothesisps="different",
        ciMediansps=FALSE,
        ciHLps=TRUE,
        plotsps=FALSE,
        descps=FALSE,
        wilcoxon=FALSE,
        zstatps=FALSE,
        rankCorrps=FALSE,
        translate=translator
    )

    option_values <- opts

    opts$get <- function(name)
        option_values[[name]]

    context <- new.env(parent=asNamespace("saRa"))

    context$self <- list(

        data=data,

        options=opts,

        results=list(
            wilcoxttest=unused,
            cisMedps=unused,
            cisHLps=table,
            descps=unused
        )
    )

    # Controlled HL results to guarantee both branches.
    # This fixture does not replace the statistical tests
    # of the actual Hodges-Lehmann estimator.

    context$.saraHodgesLehmann <- function(
        x,y,...,self=NULL
    ) {

        if(mean(y)==10) {

            return(list(
                values=c(1,-2,4),
                confidence=.99,
                note=NULL
            ))
        }

        list(
            values=c(1,-1,3),
            confidence=.96,
            note=NULL
        )
    }

    run <- getFromNamespace(
        "wilcoxTClass","saRa"
    )$private_methods$.run

    environment(run) <- context

    expect_error(run(),NA)

    expected <- c(
        "Nivel de confianza: 99%",
        "Nivel obtenido: 96%; nivel solicitado no alcanzable: 99%."
    )

    expect_setequal(
        as.character(table$footnotes),
        expected)

    for(i in seq_along(pairs)) {

        expect_identical(
            unname(as.character(table$getCell(
                col="cilHL",
                rowKey=pairs[[i]])$footnotes)),
            expected[i])
    }

    for(column in c("cilHL","ciuHL")) {

        expect_identical(
            table$getColumn(column)$superTitle,
            "Intervalo de confianza (nivel por fila)")
    }

    expect_equal(
        table$asDF$hlestimate,
        c(1,1))

    expect_equal(
        table$asDF$cilHL,
        c(-2,-1))

    expect_equal(
        table$asDF$ciuHL,
        c(4,3))

    expect_equal(
        sum(seen=="Confidence level: {level}%"),
        1L)

    expect_equal(
        sum(seen==
            "Requested confidence level {requested}% is not reachable, {reported}% reported instead"),
        1L)

    expect_equal(
        sum(seen==
            "Confidence Interval (level reported per row)"),
        1L)

})
