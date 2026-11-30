

.i18nEdgeOwner <- function(data=NULL, options=list()) {

    options$translate <- function(text, n=1)
        paste0("translated: ", text)

    list(data=data, options=options)
}


test_that("G1-08: unavailable normality plots have no synthetic facet", {

    data <- data.frame(
        x=c(1,2,3,4,5),
        g=factor(rep(NA_character_,5))
    )

    owner <- .i18nEdgeOwner()

    for (kind in c("qq","ecdf")) {

        plot <- saRa:::.saraNormalityPlot(
            data, "x", "g",
            kind=kind,
            ggtheme=ggplot2::theme_minimal(),
            self=owner
        )

        expect_s3_class(plot,"ggplot")

        expect_error(
            ggplot2::ggplotGrob(plot), NA
        )

        built <- ggplot2::ggplot_build(plot)

        expect_s3_class(plot$facet,"FacetNull")
        expect_false("group" %in% names(built$layout$layout))

        label <- built$data[[1L]]$label

        expect_identical(
            label,
            paste0(
                "translated: ",
                "No observations with valid group ",
                "membership are available."
            )
        )
    }
})


test_that("G1-05: observed group names remain unchanged", {

    data <- data.frame(
        x=c(1,2,3,4,5,6,7,8),
        g=factor(rep(c("All","Group 1"),each=4))
    )

    for (kind in c("qq","ecdf")) {

        plot <- saRa:::.saraNormalityPlot(
            data, "x", "g",
            kind=kind,
            ggtheme=ggplot2::theme_minimal(),
            self=.i18nEdgeOwner()
        )

        built <- ggplot2::ggplot_build(plot)

        expect_setequal(
            as.character(built$layout$layout$group),
            c("All","Group 1")
        )
    }
})


test_that("G1-06: frequency conversion inherits the translator", {

    owner <- .i18nEdgeOwner()

    expect_error(
        saRa:::.saraFrequencyRows(
            factor(c("low","high")),
            numericValues=TRUE,
            self=owner
        ),
        "translated: This variable has no numeric stored values",
        fixed=TRUE
    )

    expect_error(
        saRa:::.saraFrequencyRows(
            c(1,2,Inf),
            numericValues=TRUE,
            self=owner
        ),
        "translated: Infinite values are not supported",
        fixed=TRUE
    )

    x <- c(1,2,2,3,NA)

    expect_identical(
        saRa:::.saraFrequencyRows(
            x, cumulative=TRUE,
            numericValues=TRUE,
            self=owner
        ),
        saRa:::.saraFrequencyRows(
            x, cumulative=TRUE,
            numericValues=TRUE
        )
    )

    tables <- list(
        get=function(key) list()
    )

    expect_error(
        saRa:::.saraPopulateFrequencyTables(
            tables,
            data.frame(x=c(1,2,Inf)),
            vars="x",
            numericValues=TRUE,
            self=owner
        ),
        "translated: Infinite values are not supported",
        fixed=TRUE
    )
})


.i18nHistogram <- function(
    data, groupBy=NULL,
    hist=TRUE, dens=FALSE, norm=FALSE
) {

    context <- new.env(
        parent=asNamespace("saRa")
    )

    context$self <- .i18nEdgeOwner(
        data,
        list(
            groupBy=groupBy,
            hist=hist,
            dens=dens,
            norm=norm
        )
    )

    render <- getFromNamespace(
        "testnormClass","saRa"
    )$private_methods$.histogram

    environment(render) <- context

    state <- if (is.null(groupBy)) {

        list(
            names=list(x="x"),
            labels=list(x="x")
        )

    } else {

        list(
            names=list(x="x",s1="s1"),
            labels=list(x="x",s1=groupBy)
        )
    }

    render(
        list(state=state),
        ggplot2::theme_minimal(),
        list(
            fill=c("white","#7b9ee6"),
            color="black"
        )
    )
}


.i18nHistogramLabel <- function(plot) {

    built <- ggplot2::ggplot_build(plot)

    gsub(
        "\\s+", " ",
        built$data[[1L]]$label
    )
}


test_that("G1-07: histograms explain missing observations", {

    cases <- list(
        list(
            data=data.frame(x=rep(NA_real_,5)),
            group=NULL,
            message="No finite observations are available."
        ),
        list(
            data=data.frame(
                x=rep(NA_real_,5),
                g=factor(rep("A",5))
            ),
            group="g",
            message="No finite observations are available."
        ),
        list(
            data=data.frame(
                x=1:5,
                g=factor(rep(NA_character_,5))
            ),
            group="g",
            message=paste0(
                "No observations with valid ",
                "group membership are available."
            )
        ),
        list(
            data=data.frame(x=c(Inf,-Inf,NA)),
            group=NULL,
            message="No finite observations are available."
        ),
        list(
            data=data.frame(x=numeric()),
            group=NULL,
            message="No finite observations are available."
        )
    )

    modes <- list(
        c(TRUE,FALSE,FALSE),
        c(FALSE,TRUE,FALSE),
        c(FALSE,FALSE,TRUE),
        c(TRUE,TRUE,TRUE)
    )

    for (case in cases) {

        for (mode in modes) {

            plot <- .i18nHistogram(
                case$data,
                groupBy=case$group,
                hist=mode[1L],
                dens=mode[2L],
                norm=mode[3L]
            )

            expect_s3_class(plot,"ggplot")

            expect_identical(
                .i18nHistogramLabel(plot),
                paste0("translated: ",case$message)
            )

            expect_warning(
                expect_error(
                    ggplot2::ggplotGrob(plot), NA
                ),
                NA
            )
        }
    }
})


test_that("G1-07: histograms recover after valid data are restored", {

    data <- data.frame(
        x=c(1,2,3,4,5,6,7,8),
        g=factor(rep(NA_character_,8))
    )

    unavailable <- .i18nHistogram(data,"g")

    expect_match(
        .i18nHistogramLabel(unavailable),
        "translated: No observations with valid",
        fixed=TRUE
    )

    data$g <- factor(rep(c("A","B"),each=4))

    recovered <- .i18nHistogram(data,"g")

    expect_s3_class(recovered,"ggplot")

    expect_equal(nrow(recovered$data),8L)

    expect_setequal(
        as.character(recovered$data$s1),
        c("A","B")
    )

    expect_warning(
        expect_error(
            ggplot2::ggplotGrob(recovered), NA
        ),
        NA
    )

    data$x <- rep(5,8)

    constant <- .i18nHistogram(
        data,"g",norm=TRUE
    )

    expect_match(
        constant$labels$caption,
        "translated: Normal curve omitted",
        fixed=TRUE
    )

    expect_error(
        ggplot2::ggplotGrob(constant), NA
    )
})


test_that("G1-07: histogram state exists for missing-only variables", {

    context <- new.env(
        parent=asNamespace("saRa")
    )

    state <- NULL

    image <- list(
        setState=function(value)
            state <<- value
    )

    group <- list(
        get=function(key) image
    )

    plots <- list(
        get=function(key) group
    )

    context$self <- .i18nEdgeOwner(
        data.frame(x=rep(NA_real_,5)),
        list(
            vars="x",
            groupBy=NULL,
            hist=TRUE,
            dens=FALSE,
            norm=FALSE,
            qq=FALSE,
            ecdf=FALSE
        )
    )

    context$self$results <- list(plots=plots)

    prepare <- getFromNamespace(
        "testnormClass","saRa"
    )$private_methods$.preparePlots

    environment(prepare) <- context

    prepare()

    expect_identical(
        state,
        list(
            names=list(x="x"),
            labels=list(x="x")
        )
    )
})


