.categoricalThemeFixture <- function() {
    context <- new.env(parent=asNamespace("saRa"))
    states <- new.env(parent=emptyenv())
    group <- list(get=function(name) {
        force(name)
        list(setState=function(state) assign(name, state, envir=states))
    })
    context$self <- list(options=list(vars="Category", pie=TRUE, dough=TRUE,
        lolli=TRUE, bar=TRUE, pareto=TRUE, f2p.lolli="absolutefreq", f2p.bar="absolutefreq",translate=function(text,n=1) text),
        data=data.frame(Category=factor(rep(letters[1:12], 1:12), levels=rev(letters[1:12]))),
        results=list(plots=list(get=function(name) group)))
    prepare <- saRa:::catSummaryClass$private_methods$.preparePlots
    environment(prepare) <- context
    prepare()
    context$states <- states
    context
}

.categoricalThemePlot <- function(context, method, state, ggtheme, theme) {
    fun <- saRa:::catSummaryClass$private_methods[[method]]
    environment(fun) <- context
    suppressMessages(fun(list(state=get(state, envir=context$states)), ggtheme, theme))
}

test_that("categorical plots retain supplied theme typography and backgrounds", {
    context <- .categoricalThemeFixture()
    theme <- list(fill=c("#FFF6D5", "#007A5E"), color=c("#112233", "#990044"))
    ggtheme <- ggplot2::theme_minimal(base_size=19, base_family="serif") +
        ggplot2::theme(legend.text=ggplot2::element_text(size=17),
            plot.title=ggplot2::element_text(size=25),
            axis.text=ggplot2::element_text(size=13),
            panel.background=ggplot2::element_rect(fill="#F8E8DD", colour=NA))
    methods <- c(pie=".piePlot", dough=".doughnutPlot", pareto=".paretoPlot",
                 lolli=".lolliPlot", bar=".barPlot")
    for (name in names(methods)) {
        plot <- .categoricalThemePlot(context, methods[[name]], name, ggtheme, theme)
        expect_identical(plot$data, get(name, envir=context$states)$data)
        expect_equal(ggplot2::calc_element("text", plot$theme)$size, 19)
        expect_identical(ggplot2::calc_element("text", plot$theme)$family, "serif")
        expect_equal(ggplot2::calc_element("legend.text", plot$theme)$size, 17)
        expect_equal(ggplot2::calc_element("plot.title", plot$theme)$size, 25)
        expect_identical(ggplot2::calc_element("panel.background", plot$theme)$fill, "#F8E8DD")
        if (name %in% c("pareto", "bar", "lolli"))
            expect_equal(ggplot2::calc_element("axis.text.x", plot$theme)$size, 13)
        expect_error(ggplot2::ggplotGrob(plot), NA)
    }
})

test_that("pie and doughnut palettes work beyond nine levels with real jamovi scales", {
    context <- .categoricalThemeFixture()
    # Older jmvcore versions warn in their own discrete_scale constructor.
    ggtheme <- suppressWarnings(jmvcore::theme_default(base_size=18, scale="discrete"))
    theme <- list(fill=c("#FFF6D5", "#007A5E"), color=c("#112233", "#990044"))
    for (spec in list(c(".piePlot", "pie"), c(".doughnutPlot", "dough"))) {
        plot <- .categoricalThemePlot(context, spec[1], spec[2], ggtheme, theme)
        built <- ggplot2::ggplot_build(plot)
        expected <- jmvcore::colorPalette(12, pal="jmv", type="fill")
        expect_equal(length(unique(built$data[[1]]$fill)), 12L)
        expect_setequal(built$data[[1]]$fill, expected)
        expect_false(anyNA(built$data[[1]]$fill))
        if (spec[2] == "pie") {
            expect_true(all(built$data[[2]]$colour == theme$color[1]))
            expect_equal(unique(built$data[[2]]$size), 18/ggplot2::.pt)
        } else {
            scale <- built$plot$scales$get_scales("fill")
            expect_equal(length(scale$get_labels()), 12L)
            expect_identical(as.character(scale$get_labels()), as.character(plot$data$x))
            expect_identical(built$data[[2]]$label, paste0(plot$data$pct, "%"))
            expect_equal(built$data[[2]]$x, rep(3.25, 12))
            expect_true(all(built$data[[2]]$colour == theme$color[1]))
        }
        expect_error(ggplot2::ggplotGrob(plot), NA)
    }
})

test_that("Pareto cumulative layers use the selected palette without changing counts", {
    context <- .categoricalThemeFixture()
    theme <- list(fill=c("#FFF6D5", "#007A5E"), color=c("#112233", "#990044"))
    plot <- .categoricalThemePlot(context, ".paretoPlot", "pareto",
        ggplot2::theme_minimal(), theme)
    built <- ggplot2::ggplot_build(plot)
    expect_equal(sum(plot$data$y), sum(1:12))
    expect_equal(tail(plot$data$cumulative, 1), sum(1:12))
    expect_true(all(built$data[[1]]$fill == theme$fill[2]))
    expect_true(all(built$data[[2]]$colour == theme$color[2]))
    expect_true(all(built$data[[3]]$colour == theme$color[2]))
    expect_identical(plot$labels$y, "Counts")
})

# Inspect source without evaluating branches. Keep the two original method
# bodies as roots and scan all phase 5 implementation files, including defaults.
.phase5ApiIssues <- function(expression) {
    issues <- character()
    forbidden <- c("getFromNamespace", "getNamespace", "eval", "parse")
    walk <- function(node, callable=FALSE) {
        if (rlang::is_missing(node)) return(invisible(NULL))
        if (is.call(node)) {
            operator <- node[[1L]]
            if (identical(operator, quote(`::`)) || identical(operator, quote(`:::`))) {
                package <- as.character(node[[2L]])
                member <- as.character(node[[3L]])
                label <- paste0(package, as.character(operator), member)
                public <- identical(operator, quote(`::`)) &&
                    requireNamespace(package, quietly=TRUE) &&
                    member %in% getNamespaceExports(package) &&
                    (!callable || is.function(getExportedValue(package, member)))
                if (!public || (callable && member %in% forbidden))
                    issues <<- c(issues, label)
            }
            if (is.symbol(operator) && as.character(operator) %in% forbidden)
                issues <<- c(issues, as.character(operator))
            if (length(node) == 3L && identical(operator, quote(`$`)) &&
                identical(node[[3L]], quote(.__enclos_env__)))
                issues <<- c(issues, ".__enclos_env__")
        }
        if (is.call(node)) {
            walk(node[[1L]], callable=TRUE)
            for (part in as.list(node)[-1L]) walk(part)
        } else if (is.expression(node) || is.pairlist(node)) {
            for (part in as.list(node)) walk(part)
        }
    }
    walk(expression)
    unique(issues)
}

.phase5MissingHelpers <- function(expressions, expected) {
    definitions <- vapply(expressions, function(node) {
        if (is.call(node) && identical(node[[1L]], quote(`<-`)) &&
            is.symbol(node[[2L]]) && is.call(node[[3L]]) &&
            identical(node[[3L]][[1L]], quote(`function`)))
            as.character(node[[2L]])
        else ""
    }, character(1))
    setdiff(expected, definitions)
}

test_that("namespaced calls in phase 5 implementation files use public callable exports", {
    inventory <- list(
        "bivcat.b.R"=character(),
        "bivord.b.R"=c(".saraSetOrdinalFrequencies", ".saraOrdinalAssociation",
            ".saraSetOrdinalPairs", ".saraAddOrdinalAssociationNotes", ".saraOrdinalPlotInput"),
        "catsummary.b.R"=c(".saraCategoricalCountData", ".saraCategoricalPieData",
            ".saraCategoricalDoughnutData", ".saraCategoricalParetoData"),
        "contingency-tables.R"=".saraInitContingencyTable",
        "contvars.b.R"=c(".saraSetContinuousInfo", ".saraSetContinuousProbabilities",
            ".saraSetContinuousQuantiles"),
        "distribution-plots.R"=c(".saraContinuousDistributionSpec", ".saraDistributionFunctions"),
        "wilcoxt.b.R"=c(".saraWilcoxonData", ".saraWilcoxonStatistics", ".saraWilcoxonErrorNote",
            ".saraSetWilcoxonTest", ".saraSetWilcoxonDetails", ".saraSetWilcoxonPlot",
            ".saraSetWilcoxonHLHeading")
    )
    root <- testthat::test_path("..", "..", "R")
    classes <- c("bivcat.b.R"="bivcatClass", "bivord.b.R"="bivordClass",
        "catsummary.b.R"="catSummaryClass", "contvars.b.R"="contvarsClass",
        "wilcoxt.b.R"="wilcoxTClass")
    namespace <- asNamespace("saRa")
    for (file in names(inventory)) {
        path <- file.path(root, file)
        if (file.exists(path)) {
            source <- parse(path, keep.source=FALSE)
            missing <- .phase5MissingHelpers(source, inventory[[file]])
        } else {
            # Installed-package checks can inspect the loaded functions even
            # when the original R files have been replaced by a lazyload DB.
            helpers <- mget(inventory[[file]], envir=namespace, inherits=FALSE,
                ifnotfound=list(NULL))
            missing <- names(helpers)[!vapply(helpers, is.function, logical(1))]
            methods <- if (file %in% names(classes)) {
                analysis <- get(classes[[file]], envir=namespace, inherits=FALSE)
                c(analysis$private_methods, analysis$public_methods)
            } else list()
            source <- as.expression(lapply(Filter(is.function, c(helpers, methods)),
                function(fun) as.expression(list(formals(fun), body(fun)))))
        }
        expect_length(missing, 0L)
        expect_identical(.phase5ApiIssues(source), character(), info=file)
    }
    expect_length(.phase5ApiIssues(body(saRa:::catSummaryClass$private_methods$.paretoPlot)), 0L)
    expect_length(.phase5ApiIssues(body(saRa:::wilcoxTClass$private_methods$.run)), 0L)
})

test_that("dynamic distribution lookup resolves to public stats functions", {
    families <- c("norm", "t", "chisq", "f", "exp", "unif",
        "binom", "pois", "nbinom", "geom", "hyper")
    exports <- as.vector(outer(c("d", "p", "q"), families, paste0))
    expect_true(all(exports %in% getNamespaceExports("stats")))
    expect_true(all(vapply(exports, function(name)
        is.function(getExportedValue("stats", name)), logical(1))))
})

test_that("phase 5 API audit detects hidden calls and missing helpers", {
    expect_identical(.phase5ApiIssues(quote(function(x=ggplot2::ylab.()) {
        if (FALSE) stats:::dnorm(x)
        function() stats::dnorm(x)
    })), c("ggplot2::ylab.", "stats:::dnorm"))
    expect_identical(.phase5ApiIssues(quote({
        getFromNamespace("dnorm", "stats")
        utils::getFromNamespace("dnorm", "stats")
    })), c("getFromNamespace", "utils::getFromNamespace"))
    expect_identical(.phase5MissingHelpers(expression(covered <- function() NULL),
        c("covered", "omitted")), "omitted")
})

test_that("polar charts hide explicit theme axes and keep doughnut labels in the legend", {
    context <- .categoricalThemeFixture()
    theme <- list(fill=c("#FFF6D5", "#007A5E"), color=c("#112233", "#990044"))
    ggtheme <- ggplot2::theme_classic() + ggplot2::theme(
        axis.title.x=ggplot2::element_text(), axis.title.y=ggplot2::element_text(),
        axis.text.x=ggplot2::element_text(), axis.text.y=ggplot2::element_text(),
        axis.ticks.x=ggplot2::element_line(), axis.ticks.y=ggplot2::element_line(),
        axis.line.x=ggplot2::element_line(), axis.line.y=ggplot2::element_line())
    for (spec in list(c(".piePlot", "pie"), c(".doughnutPlot", "dough"))) {
        plot <- .categoricalThemePlot(context, spec[1], spec[2], ggtheme, theme)
        for (element in c("axis.title.x", "axis.title.y", "axis.text.x", "axis.text.y",
                          "axis.ticks.x", "axis.ticks.y", "axis.line.x", "axis.line.y"))
            expect_s3_class(ggplot2::calc_element(element, plot$theme), "element_blank")
        expect_null(plot$labels$x)
        expect_null(plot$labels$y)
        expect_error(ggplot2::ggplotGrob(plot), NA)
        if (spec[2] == "dough") {
            expect_identical(plot$theme$legend.position, "right")
            expect_length(plot$layers, 2L)
        }
    }
})


test_that("polar charts respect the selected jamovi palette", {
    context <- .categoricalThemeFixture()
    palettes <- c("jmv", "spss", "hadley")

    for (pal in palettes) {
        expected <- jmvcore::colorPalette(12, pal=pal, type="fill")
        theme <- list(
            palette=pal,
            fill=c("#112233", "#CC0055"),
            color=c("#112233", "#990044"))

        for (spec in list(c(".piePlot", "pie"),
                          c(".doughnutPlot", "dough"))) {

            plot <- .categoricalThemePlot(
                context, spec[1], spec[2],
                ggplot2::theme_minimal(), theme)

            built <- ggplot2::ggplot_build(plot)
            scale <- built$plot$scales$get_scales("fill")
            colours <- scale$map(levels(plot$data$x))

            expect_identical(
                as.character(colours),
                as.character(expected))

            expect_length(colours, 12L)
            expect_false(anyNA(colours))

            expect_identical(
                plot$data,
                get(spec[2], envir=context$states)$data)

            expect_error(ggplot2::ggplotGrob(plot), NA)
        }
    }
})

test_that("polar charts default to jmv when no palette is supplied", {
    context <- .categoricalThemeFixture()
    expected <- jmvcore::colorPalette(12, pal="jmv", type="fill")

    for (fill in list(c("white", "#A6C4F0"),
                      c("#112233", "#CC0055"))) {

        theme <- list(fill=fill, color=c("#112233", "#990044"))

        for (spec in list(c(".piePlot", "pie"),
                          c(".doughnutPlot", "dough"))) {

            plot <- .categoricalThemePlot(
                context, spec[1], spec[2],
                ggplot2::theme_minimal(), theme)

            scale <- ggplot2::ggplot_build(plot)$plot$scales$get_scales("fill")

            expect_identical(
                as.character(scale$map(levels(plot$data$x))),
                as.character(expected))

            expect_error(ggplot2::ggplotGrob(plot), NA)
        }
    }
})
