

.i18nBivariateContext <- function(data, options=list(),
                                 results=list()) {

    context <- new.env(parent=asNamespace("saRa"))

    options$translate <- function(text, n=1)
        paste0("translated: ", text)

    context$self <- list(
        data=data,
        options=options,
        results=results
    )

    context
}


test_that("G1-01: undefined correlations have translated cell notes", {

    columns <- paste0(
        "v[",
        c("covar","pearsonR","spearmanR","tauK",
          "pearsonR2","spearmanR2","kendallR2"),
        "]"
    )

    table <- jmvcore::Table$new(
        options=jmvcore::Options$new(),
        name="asocind",
        columns=lapply(columns,function(name)
            list(name=name,type="number"))
    )

    table$addRow(rowKey=1,values=list())

    context <- .i18nBivariateContext(
        data.frame(x=1:6,y=rep(5,6)),
        list(xvar="x",yvar="y"),
        list(asocind=table)
    )

    run <- saRa:::bivnumClass$private_methods$.run

    environment(run) <- context

    expect_error(run(),NA)

    expect_equal(
        table$getCell(rowNo=1,col="v[covar]")$value,
        0
    )

    for (column in columns[-1L]) {

        cell <- table$getCell(rowNo=1,col=column)

        expect_true(is.nan(cell$value))

        expect_identical(
            as.character(cell$footnotes),
            paste0(
                "translated: Correlation is undefined ",
                "because at least one variable is constant."
            )
        )
    }

    # Recovery after editing the constant variable.

    context$self$data$y <- 1:6

    expect_error(run(),NA)

    for (column in columns[-1L]) {

        cell <- table$getCell(rowNo=1,col=column)

        expect_equal(cell$value,1)

        expect_length(cell$footnotes,0L)
    }
})


test_that("G1-02: synthetic Mann-Whitney groups are translated", {

    note <- NULL

    table <- list(
        setNote=function(key,value)
            note <<- value
    )

    ciTable <- list(
        getColumn=function(name)
            list(setSuperTitle=function(value) NULL)
    )

    context <- .i18nBivariateContext(
        data.frame(
            g=factor(rep(c("Group 1","Group 2"),each=3))
        ),
        list(
            group=NULL,
            hypothesis="different",
            numR=999,
            ciWidth=95,
            ciMedians=FALSE,
            ciMethod="exact"
        ),
        list(
            mwutest=table,
            cisMed=ciTable,
            cisHL=ciTable
        )
    )

    init <- saRa:::umwClass$private_methods$.init

    environment(init) <- context

    for (hypothesis in c(
        "different","oneGreater","twoGreater"
    )) {

        context$self$options$hypothesis <- hypothesis
        context$self$options$group <- NULL

        init()

        expect_match(
            note,"translated: Group 1",fixed=TRUE
        )

        expect_match(
            note,"translated: Group 2",fixed=TRUE
        )

        # Actual dataset labels must never be translated.

        context$self$options$group <- "g"

        init()

        expect_match(
            note,"<sub>Group 1</sub>",fixed=TRUE
        )

        expect_match(
            note,"<sub>Group 2</sub>",fixed=TRUE
        )

        expect_false(
            grepl("translated:",note,fixed=TRUE)
        )
    }
})


test_that("G1-03: contingency totals preserve keys and data labels", {

    for (className in c("bivcatClass","bivordClass")) {

        generator <- getFromNamespace(className,"saRa")

        rows <- list()

        table <- list(

            addColumn=function(...) NULL,

            addRow=function(rowKey,values) {
                rows[[length(rows)+1L]] <<- list(
                    key=rowKey,
                    values=values
                )
            }
        )

        context <- .i18nBivariateContext(

            data.frame(
                Row=ordered(c("Total","Other","Total")),
                Col=ordered(c("A","B","A"))
            ),

            list(
                rows=NULL,
                cols=NULL,
                obs=TRUE,
                exp=FALSE,
                pcRow=FALSE,
                pcCol=FALSE,
                pcTot=FALSE
            ),

            list(freqs=table)
        )

        context$private <- new.env(parent=emptyenv())

        grid <- generator$private_methods$.grid
        environment(grid) <- context
        context$private$.grid <- grid

        # Locate the frequency-table initialiser by its
        # actual use of the shared grid helper.

        methods <- generator$private_methods

        candidates <- names(methods)[vapply(
            methods,
            function(fun) {
                is.function(fun) &&
                    any(grepl(
                        "private$.grid",
                        deparse(body(fun)),
                        fixed=TRUE
                    ))
            },
            logical(1)
        )]

        expect_length(candidates,1L)

        init <- methods[[candidates[1L]]]

        environment(init) <- context

        # No row variable: synthetic Total row.

        init()

        keys <- vapply(
            rows,function(row) row$key,character(1)
        )

        expect_true("Total" %in% keys)

        index <- match("Total",keys)

        expect_identical(
            rows[[index]]$values[["."]],
            "translated: Total"
        )

        # A real category named Total must remain unchanged.

        rows <- list()

        context$self$options$rows <- "Row"
        context$self$options$cols <- "Col"

        init()

        keys <- vapply(
            rows,function(row) row$key,character(1)
        )

        expect_true("Total" %in% keys)
        expect_true(".total" %in% keys)

        expect_identical(
            rows[[match("Total",keys)]]$values[["Row"]],
            "Total"
        )

        expect_identical(
            rows[[match(".total",keys)]]$values[["Row"]],
            "translated: Total"
        )
    }
})


test_that("G1-04: ordinal plots translate frequency labels", {

    context <- .i18nBivariateContext(

        data.frame(
            Row=ordered(c("Low","High","Low","High")),
            Col=ordered(c("A","B","B","A"))
        ),

        list(
            rows="Row",
            cols="Col",
            xaxis="xcols",
            heatmap=TRUE,
            alluvial=TRUE
        )
    )

    methods <- saRa:::bivordClass$private_methods

    theme <- list(
        fill=c("grey80","steelblue"),
        color=c("black","steelblue")
    )

    for (kind in c(".heatmapObject",".alluvialObject")) {

        render <- methods[[kind]]

        environment(render) <- context

        plot <- render(
            NULL,
            ggplot2::theme_minimal(),
            theme
        )

        expect_s3_class(plot,"ggplot")

        expect_identical(
            plot$labels$fill,
            "translated: Counts"
        )

        if (kind==".alluvialObject") {

            expect_identical(
                plot$labels$y,
                "translated: Counts"
            )
        }

        expect_true("Freq" %in% names(plot$data))

        expect_equal(sum(plot$data$Freq),4)

        expect_setequal(
            as.character(plot$data$Row),
            c("Low","High")
        )

        expect_setequal(
            as.character(plot$data$Col),
            c("A","B")
        )

        expect_error(
            ggplot2::ggplotGrob(plot),NA
        )
    }
})


