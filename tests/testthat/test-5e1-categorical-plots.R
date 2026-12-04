.cat5ePlotNames <- c("pie", "dough", "lolli", "pareto", "bar")
.cat5eCallbacks <- c(".piePlot", ".doughnutPlot", ".lolliPlot", ".paretoPlot", ".barPlot")
.cat5eKeys <- c("Zéta", "Vacío", "Counts", "Missing", "Amb espais")
.cat5ePrimary <- "Sèrie A"
.cat5eSecondary <- "Segona sèrie"

.cat5eData <- function() {
    data.frame(
        check.names=FALSE,
        "Sèrie A"=factor(c(rep(.cat5eKeys, c(3, 0, 3, 1, 1)), NA, NA),
                         levels=.cat5eKeys),
        "Segona sèrie"=factor(c(rep(c("IQV", "Per què", "Percentages"), c(6, 2, 1)), NA),
                              levels=c("Percentages", "IQV", "Per què", "Mode")),
        "Sense dades"=factor(rep(NA_character_, 10), levels=c("Missing", "Nivell buit")))
}

.cat5eOptions <- function(vars, enabled=.cat5ePlotNames, ...) {
    args <- c(list(vars=vars, freq=FALSE),
              as.list(setNames(.cat5ePlotNames %in% enabled, .cat5ePlotNames)), list(...))
    do.call(saRa:::catSummaryOptions$new, args)
}

.cat5eAnalysis <- function(data, options) {
    analysis <- saRa:::catSummaryClass$new(options=options, data=data)
    stopifnot(isTRUE(analysis$run()), !analysis$errored)
    analysis
}

.cat5eImage <- function(image) {
    # These two constructor fields have no public getter in the tested R runtime.
    fields <- image$.__enclos_env__$private
    stopifnot(is.environment(fields), exists(".renderFun", fields, inherits=FALSE),
              exists(".clearWith", fields, inherits=FALSE))
    hasMode <- "mode" %in% names(image)
    constructorHasMode <- "mode" %in% names(formals(jmvcore::Image$public_methods$initialize))
    stopifnot(identical(hasMode, constructorHasMode))
    if (hasMode) {
        mode <- image$mode
        stopifnot(identical(mode, "raster"))
    } else {
        # The bundled jmvcore 2.7.12 has no raster mode field or constructor argument.
        stopifnot(identical(as.character(packageVersion("jmvcore")), "2.7.12"),
                  !exists(".mode", fields, inherits=FALSE))
        mode <- "not provided by jmvcore 2.7.12"
    }
    list(name=image$name, title=image$title, key=image$key, visible=image$visible,
         width=image$width, height=image$height, mode=mode,
         callback=fields$.renderFun, clearWith=fields$.clearWith, state=image$state)
}

.cat5eSnapshot <- function(analysis) {
    plots <- analysis$results$plots
    vars <- analysis$options$vars
    list(keys=names(plots), vars=vars, groups=setNames(lapply(vars, function(var) {
        group <- plots$get(var)
        list(title=group$title, names=names(group$items),
             images=lapply(group$items, .cat5eImage))
    }), vars))
}

.cat5eOracle <- function(images, lolliRelative=FALSE, barRelative=FALSE) {
    counts <- c(3, 0, 3, 1, 1)
    pct <- c(37.5, 0, 37.5, 12.5, 12.5)
    for (name in c("pie", "dough", "lolli", "bar")) {
        state <- images[[name]]$state
        data <- state$data
        expected <- if ((name=="lolli" && lolliRelative) || (name=="bar" && barRelative)) pct else counts
        stopifnot(is.data.frame(data), is.factor(data$x),
                  identical(levels(data$x), .cat5eKeys), identical(as.character(data$x), .cat5eKeys),
                  identical(as.numeric(data$y), expected),
                  identical(state$labels, list(x=.cat5ePrimary)))
    }
    pie <- images$pie$state$data
    dough <- images$dough$state$data
    pareto <- images$pareto$state
    stopifnot(identical(pie$label, c("3 (37.5%)", "0 (0%)", "3 (37.5%)", "1 (12.5%)", "1 (12.5%)")),
              identical(pie$pos, c(6.5, 5, 3.5, 1.5, .5)),
              identical(dough$pct, pct),
              identical(dough$labelPosition, c(1.5, 3, 4.5, 6.5, 7.5)),
              identical(as.character(pareto$data$x), .cat5eKeys[c(1, 3, 4, 5, 2)]),
              identical(as.numeric(pareto$data$cumulative), c(3, 6, 7, 8, 8)),
              identical(pareto$scaleRight, 12.5))
    invisible(TRUE)
}

.cat5eEmptyRender <- function(image, callback) {
    # The registered callback and the engine wrapper have different return
    # contracts in the bundled runtime. Neither may draw for an empty state.
    method <- saRa:::catSummaryClass$private_methods[[callback]]
    stopifnot(identical(method(image, NULL, NULL), FALSE))
    path <- tempfile(fileext=".png")
    on.exit(unlink(path))
    grDevices::png(path, width=600, height=600, type="cairo")
    result <- tryCatch(image$.render(), finally=grDevices::dev.off())
    wrapperReturnsTrue <- identical(as.character(packageVersion("jmvcore")), "2.7.12")
    stopifnot(identical(result, wrapperReturnsTrue), !file.exists(path))
}

test_that("categorical plot registration preserves the contract for selected variables", {
    data <- .cat5eData()
    vars <- c(.cat5ePrimary, .cat5eSecondary, "Sense dades")
    options <- .cat5eOptions(vars)
    analysis <- .cat5eAnalysis(data, options)
    plots <- analysis$results$plots
    expect_length(names(plots), 3L)
    for (var in vars) {
        group <- plots$get(var)
        expect_identical(names(group$items), .cat5ePlotNames)
        for (index in seq_along(.cat5ePlotNames)) {
            name <- .cat5ePlotNames[[index]]
            image <- group$get(name)
            fields <- .cat5eImage(image)
            deps <- switch(name, lolli=list("lolli", "f2p.lolli"),
                           bar=list("bar", "f2p.bar"), list(name))
            expect_identical(image$options, options)
            expect_identical(fields$name, name)
            expect_equal(c(fields$width, fields$height), c(600, 600))
            expect_identical(fields$callback, .cat5eCallbacks[[index]])
            expect_identical(fields$clearWith, deps)
            expect_identical(is.null(fields$state), var=="Sense dades")
            if (var=="Sense dades") .cat5eEmptyRender(image, fields$callback)
        }
    }

    single <- .cat5eAnalysis(data, .cat5eOptions(vars[c(2, 1)], c("bar", "dough")))
    expect_identical(names(single$results$plots$get(vars[[2]])$items), c("dough", "bar"))
    none <- .cat5eAnalysis(data, .cat5eOptions(vars[[1]], character()))
    expect_length(none$results$plots$get(vars[[1]])$items, 0L)
    initial <- .cat5eAnalysis(data.frame(), .cat5eOptions(character()))
    expect_length(names(initial$results$plots), 0L)
})

test_that("categorical chart states match independent counts and isolate variables and options", {
    data <- .cat5eData()
    for (lolli in c(FALSE, TRUE)) for (bar in c(FALSE, TRUE)) {
        frequency <- function(relative) if (relative) "relativefreq" else "absolutefreq"
        opts <- .cat5eOptions(c(.cat5ePrimary, .cat5eSecondary),
                             f2p.lolli=frequency(lolli), f2p.bar=frequency(bar))
        analysis <- .cat5eAnalysis(data, opts)
        groups <- .cat5eSnapshot(analysis)$groups
        expect_true(.cat5eOracle(groups[[.cat5ePrimary]]$images, lolli, bar))

        secondary <- groups[[.cat5eSecondary]]$images
        expect_identical(secondary$pie$state$labels$x, .cat5eSecondary)
        expect_identical(as.character(secondary$pie$state$data$x),
                         c("Percentages", "IQV", "Per què", "Mode"))
        expect_identical(as.numeric(secondary$pie$state$data$y), c(1, 6, 2, 0))
        expect_identical(secondary$lolli$state$freqtype, frequency(lolli))
        expect_identical(secondary$bar$state$freqtype, frequency(bar))
        reversed <- .cat5eAnalysis(data, .cat5eOptions(rev(opts$vars),
                                     f2p.lolli=frequency(lolli), f2p.bar=frequency(bar)))
        expect_identical(.cat5eSnapshot(reversed)$groups[[.cat5eSecondary]], groups[[.cat5eSecondary]])
        expect_identical(.cat5eSnapshot(reversed)$groups[[.cat5ePrimary]], groups[[.cat5ePrimary]])
    }
})
