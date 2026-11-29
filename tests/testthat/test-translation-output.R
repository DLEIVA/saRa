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
    owner <- list(options=list(translate=function(text, n=1) paste0("translated: ", text)))
    columns <- list(); rows <- list(); notes <- list()
    table <- list(
        addColumn=function(name, title, type, format) {
            columns[[name]] <<- list(title=title, type=type, format=format)
        },
        deleteRows=function() { rows <<- list() },
        addRow=function(rowKey, values) NULL,
        setRow=function(rowNo, values) { rows[[rowNo]] <<- values },
        setNote=function(key, value) { notes[[key]] <<- value }
    )
    tables <- list(get=function(key) table)
    data <- data.frame(x=ordered(c("Missing", "other", "Missing", NA),
                                levels=c("Missing", "other")))
    saRa:::.saraInitFrequencyTables(tables, data[FALSE,,drop=FALSE], "x",
                                   cumulative=TRUE, self=owner)
    saRa:::.saraPopulateFrequencyTables(tables, data, "x",
                                       cumulative=TRUE, self=owner)
    expect_identical(names(columns), c("levels", "counts", "cumcounts", "pc", "cumpc"))
    expect_identical(columns$counts$title, "translated: Counts")
    expect_identical(columns$pc$format, "pc")
    expect_identical(columns$cumpc$format, "pc")
    expect_identical(vapply(rows, `[[`, character(1), "levels"),
                     c("Missing", "other", "translated: Missing"))
    expect_equal(vapply(rows, `[[`, numeric(1), "counts"), c(2, 1, 1))
    expect_equal(rows[[1]]$pc, 2/3)
    expect_match(notes$valid, "^translated: Percentages")
})

test_that("summary headings translate complete templates and keep column keys", {
    dictionary <- c("{}% trimmed mean"="trimmed mean: {}%",
                    "{}% winsorized mean"="winsorized mean: {}%",
                    "{}% inner range"="inner range: {}%")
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
        "Outside the window: {}%. Full distribution used."
    }
    distribution <- saRa:::.saraDistribution(list(cdistros="norm", mu=0, sigma=1))
    caption <- saRa:::.saraWindowCaption(distribution, c(-1, 1), FALSE, self=list(options=list(translate=function(text, n=1) translate(text))))
    expect_length(seen, 1L)
    expect_identical(seen, paste0("The graph shows a finite window; probability outside ",
        "the displayed range = {}%. Calculations use the full distribution."))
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

    expect_true("%s%% Confidence Interval" %in% seen)

    expect_true("Median (%s%% CI)" %in% seen)

    expect_true(
        "Requested confidence level %s%% is not reachable, %s%% reported instead" %in% seen)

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
        "Lorenz curve unavailable."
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
        .preparePlots=function() NULL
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
        "translated: Hodges-Lehmann confidence interval is unavailable because all paired differences are zero.",
        fixed=TRUE)

    expect_error(
        saRa:::.saraHodgesLehmann(
            rep(2,4),
            group=factor(c("A","A","B","B")),
            self=owner),
        "translated: Hodges-Lehmann confidence interval is unavailable because all observations are tied.",
        fixed=TRUE)

    paired <- saRa:::.saraHodgesLehmann(
        5,2,paired=TRUE,details=TRUE,self=owner)

    expect_identical(
        paired$note,
        "translated: Hodges-Lehmann confidence interval is unavailable because only one complete pair is available.")

    independent <- saRa:::.saraHodgesLehmann(
        c(5,2),group=factor(c("A","B")),
        details=TRUE,self=owner)

    expect_identical(
        independent$note,
        "translated: Hodges-Lehmann confidence interval is unavailable because only one observation per group is available.")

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
