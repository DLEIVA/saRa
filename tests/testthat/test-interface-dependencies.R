.interfaceFixture <- function() {
    data.frame(
        X=c(1,2,3,4,5,6,7,8),
        Y=c(2,4,6,8,10,12,14,16),
        Group=factor(rep(c("A","B"),each=4)),
        Alternative=factor(rep(c("C","D"),times=4))
    )
}

test_that("F4-01: incomplete mixed selections return silently", {

    data <- .interfaceFixture()

    selections <- list(
        list(vars="X",groupBy=NULL),
        list(vars=c("X","Y"),groupBy=NULL),
        list(vars=character(0),groupBy="Group")
    )

    for (selection in selections) {

        expect_no_error(
            result <- do.call(
                saRa::bivmix,
                c(
                    list(
                        data=data,
                        mean=TRUE,
                        cohend=TRUE,
                        hist=TRUE,
                        box=TRUE,
                        qq=TRUE
                    ),
                    selection
                )
            )
        )

        expect_length(result$indicesnum$columns,0L)
        expect_length(result$esindices$columns,0L)

        for (variable in selection$vars) {

            group <- result$plots$get(variable)

            expect_length(group$items,0L)
        }
    }
})

test_that("F4-01: valid grouped descriptives remain correct", {

    data <- .interfaceFixture()

    result <- saRa::bivmix(
        data,
        vars=c("X","Y"),
        groupBy="Group",
        n=TRUE,
        mean=TRUE,
        median=TRUE,
        stddev=TRUE
    )

    table <- result$indicesnum$asDF

    for (variable in c("X","Y")) {

        for (group in levels(data$Group)) {

            values <- data[[variable]][data$Group==group]

            expect_equal(
                table[[paste0(variable,"[n",group,"]")]],
                length(values)
            )

            expect_equal(
                table[[paste0(variable,"[mean",group,"]")]],
                mean(values)
            )

            expect_equal(
                table[[paste0(variable,"[median",group,"]")]],
                median(values)
            )

            expect_equal(
                table[[paste0(variable,"[stddev",group,"]")]],
                stats::sd(values)
            )
        }
    }
})

test_that("F4-01: separate grouping configurations give correct results", {

    data <- .interfaceFixture()

    first <- saRa::bivmix(
        data,vars="X",groupBy="Group",mean=TRUE
    )

    second <- saRa::bivmix(
        data,vars="X",groupBy="Alternative",mean=TRUE
    )

    recovered <- saRa::bivmix(
        data,vars="X",groupBy="Group",mean=TRUE
    )

    expect_equal(first$indicesnum$asDF[["X[meanA]"]],2.5)
    expect_equal(first$indicesnum$asDF[["X[meanB]"]],6.5)

    expect_equal(second$indicesnum$asDF[["X[meanC]"]],4)
    expect_equal(second$indicesnum$asDF[["X[meanD]"]],5)

    expect_false(
        "X[meanA]" %in% names(second$indicesnum$asDF)
    )

    expect_false(
        "X[meanB]" %in% names(second$indicesnum$asDF)
    )

    expect_equal(
        first$indicesnum$asDF,
        recovered$indicesnum$asDF
    )
})

test_that("F4-01: grouped results reflect modified observations", {

    data <- .interfaceFixture()

    first <- saRa::bivmix(
        data,vars="X",groupBy="Group",mean=TRUE
    )

    data$X[1L] <- 101

    second <- saRa::bivmix(
        data,vars="X",groupBy="Group",mean=TRUE
    )

    expect_equal(first$indicesnum$asDF[["X[meanA]"]],2.5)
    expect_equal(second$indicesnum$asDF[["X[meanA]"]],27.5)

    expect_equal(
        first$indicesnum$asDF[["X[meanB]"]],
        second$indicesnum$asDF[["X[meanB]"]]
    )
})

test_that("F4-03: stored Range is safe for text-only ordinal data", {

    data <- data.frame(
        Text=ordered(
            c("low","middle","high","low"),
            levels=c("low","middle","high")
        ),
        Numeric=ordered(
            c("0","2","9","0"),
            levels=c("0","2","9")
        )
    )

    attr(data$Numeric,"values") <- c(0,2,9)

    for (range in c(TRUE,FALSE)) {

        expect_no_error(
            result <- saRa::ordSummary(
                data,vars="Text",range=range
            )
        )

        expect_false(
            any(grepl(
                "[range]",
                names(result$indicesord$asDF),
                fixed=TRUE
            ))
        )
    }

    enabled <- saRa::ordSummary(
        data,vars="Numeric",range=TRUE
    )

    disabled <- saRa::ordSummary(
        data,vars="Numeric",range=FALSE
    )

    expect_equal(
        enabled$indicesord$asDF[["Numeric[range]"]],
        9
    )

    expect_false(
        "Numeric[range]" %in%
            names(disabled$indicesord$asDF)
    )
})


test_that("F4-01: completely empty mixed selection returns silently", {

    data <- .interfaceFixture()

    result <- tryCatch(
        saRa::bivmix(
            data,
            vars=character(0),
            groupBy=NULL,
            mean=TRUE,
            cohend=TRUE,
            hist=TRUE,
            box=TRUE,
            qq=TRUE
        ),
        error=function(e) e
    )

    if (
        inherits(result,"error") &&
        identical(
            as.character(packageVersion("jmvcore")),
            "28.3"
        ) &&
        identical(
            conditionMessage(result),
            "invalid 'row.names' length"
        )
    ) {

        # Confirm that the failure also occurs independently
        # of saRa in jmvcore's variable-selection helper.

        select <- getFromNamespace("select","jmvcore")

        upstream <- tryCatch(
            select(data,character(0)),
            error=function(e) e
        )

        if (
            inherits(upstream,"error") &&
            identical(
                conditionMessage(upstream),
                "invalid 'row.names' length"
            )
        ) {
            skip(
                paste(
                    "Known jmvcore 28.3 bug:",
                    "empty variable selection loses row count"
                )
            )
        }
    }

    expect_false(inherits(result,"error"))

    if (!inherits(result,"error")) {
        expect_length(result$indicesnum$columns,0L)
        expect_length(result$esindices$columns,0L)
    }
})


test_that("F4-01: generated results respect selection visibility", {

    configurations <- list(
        empty=list(
            vars=character(0),
            groupBy=NULL
        ),
        vars_only=list(
            vars=c("X","Y"),
            groupBy=NULL
        ),
        group_only=list(
            vars=character(0),
            groupBy="Group"
        ),
        complete=list(
            vars=c("X","Y"),
            groupBy="Group"
        )
    )

    optionsClass <- getFromNamespace(
        "bivmixOptions","saRa"
    )

    resultsClass <- getFromNamespace(
        "bivmixResults","saRa"
    )

    for (id in names(configurations)) {

        opts <- do.call(
            optionsClass$new,
            c(
                configurations[[id]],
                list(
                    mean=TRUE,
                    cohend=TRUE,
                    hist=TRUE
                )
            )
        )

        results <- resultsClass$new(options=opts)

        results$.update()

        expected <- identical(id,"complete")

        expect_identical(
            results$indicesnum$visible,expected
        )

        expect_identical(
            results$esindices$visible,expected
        )

        expect_identical(
            results$plots$visible,expected
        )
    }
})

test_that("F4-01: complete selections respect requested output types", {

    optionsClass <- getFromNamespace(
        "bivmixOptions","saRa"
    )

    resultsClass <- getFromNamespace(
        "bivmixResults","saRa"
    )

    combinations <- expand.grid(
        statistics=c(FALSE,TRUE),
        effects=c(FALSE,TRUE),
        plots=c(FALSE,TRUE)
    )

    for (i in seq_len(nrow(combinations))) {

        selected <- combinations[i,]

        opts <- optionsClass$new(
            vars=c("X","Y"),
            groupBy="Group",
            n=FALSE,
            missing=FALSE,
            mean=selected$statistics,
            median=FALSE,
            mode=FALSE,
            geommean=FALSE,
            trimean=FALSE,
            avquartile=FALSE,
            midrange=FALSE,
            trimmean=FALSE,
            winsmean=FALSE,
            variance=FALSE,
            stddev=FALSE,
            geomsd=FALSE,
            meandev=FALSE,
            cv=FALSE,
            range=FALSE,
            iqr=FALSE,
            qd=FALSE,
            mad=FALSE,
            rcv=FALSE,
            irange=FALSE,
            min=FALSE,
            max=FALSE,
            q1=FALSE,
            q2=FALSE,
            q3=FALSE,
            pc=FALSE,
            beta1=FALSE,
            gamma1=FALSE,
            h1=FALSE,
            h3=FALSE,
            beta2=FALSE,
            gamma2=FALSE,
            k2=FALSE,
            k3=FALSE,
            cohend=selected$effects,
            rbp=FALSE,
            probsup=FALSE,
            etasq=FALSE,
            omegasq=FALSE,
            kwind=FALSE,
            hist=selected$plots,
            dens=FALSE,
            norm=FALSE,
            box=FALSE,
            violin=FALSE,
            dot=FALSE,
            qq=FALSE
        )

        results <- resultsClass$new(options=opts)

        results$.update()

        expect_identical(
            results$indicesnum$visible,
            selected$statistics
        )

        expect_identical(
            results$esindices$visible,
            selected$effects
        )

        expect_identical(
            results$plots$visible,
            selected$plots
        )
    }
})
