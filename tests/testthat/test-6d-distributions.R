test_that("native distribution rejections preserve visibility and allow recovery", {
    cases <- list(
        list(saRa:::contvarsClass, saRa:::contvarsOptions$new(
            cdistros="tdist", tnu=1, contppdf=TRUE),
            "tnu", -1, "ContInfoTab", "contpdfplot",
            "Scale, rate and degrees of freedom must be positive", "contqvalues"),
        list(saRa:::discvarsClass, saRa:::discvarsOptions$new(ppmf=TRUE),
            "binomp", -1, "InfoTab", "pmfplot",
            "Binomial size must be a non-negative integer and probability between 0 and 1", "qvalues")
    )
    for (case in cases) {
        options <- case[[2]]
        analysis <- case[[1]]$new(options=options, analysisId="1", data=data.frame())
        visibility <- function() vapply(
            analysis$results$items,
            function(x) x$visible, logical(1))
        param <- options$option(case[[3]])
        valid <- param$value
        analysis$run()
        expect_true(analysis$results$get(case[[5]])$visible)
        expect_true(analysis$results$get(case[[6]])$visible)
        initial <- visibility()
        param$value <- case[[4]]
        analysis$optionsChangedHandler(case[[3]])
        error <- tryCatch(analysis$run(), error=identity)
        expect_identical(conditionMessage(error), case[[7]])
        expect_identical(error$code, "invalid_distribution_parameters")
        expect_identical(visibility(), initial)

        param$value <- valid
        analysis$optionsChangedHandler(case[[3]])
        analysis$run()
        expect_false(analysis$errored)
        expect_true(analysis$results$get(case[[5]])$visible)
        expect_true(analysis$results$get(case[[6]])$visible)

        expect_identical(visibility(), initial)

        quantiles <- options$option(case[[8]])
        valid_quantiles <- quantiles$value
        quantiles$value <- "2"
        analysis$optionsChangedHandler(case[[8]])
        expect_error(analysis$run(), "Quantile values must be")
        expect_identical(visibility(), initial)

        quantiles$value <- valid_quantiles
        analysis$optionsChangedHandler(case[[8]])
        analysis$run()
        expect_false(analysis$errored)
        expect_identical(visibility(), initial)
    }
})

test_that("t(1) window captions fit narrow devices with unchanged content", {
    key <- paste("The graph shows a finite window; probability outside the displayed range =",
                 "{percentage}%. Calculations use the full distribution.")
    translations <- c(
        es=paste("El gráfico muestra un intervalo finito; probabilidad fuera del intervalo",
                 "representado = {percentage}%. Los cálculos utilizan la distribución completa."),
        ca=paste("El gràfic mostra un interval finit; probabilitat fora de l'interval",
                 "representat = {percentage}%. Els càlculs utilitzen la distribució completa."))
    o <- saRa:::contvarsOptions$new(cdistros="tdist", tnu=1)
    theme <- ggplot2::theme_minimal() + ggplot2::theme(plot.caption=ggplot2::element_text(size=10))
    colors <- list(color=c("black", "blue"), palette="jmv")
    caption <- function(width, message) {
        options <- R6::R6Class(inherit=jmvcore::Options,
            public=list(translate=function(text, n=1) if (identical(text, key)) message else text))$new()
        file <- tempfile(fileext=".png")
        grDevices::png(file, width=width, height=400, res=96)
        on.exit({grDevices::dev.off(); unlink(file)}, add=TRUE)
        plot <- saRa:::.saraDistributionPlot(o, "interval", FALSE, theme, colors, self=list(options=options))
        expect_equal(
            plot$theme$plot.caption$hjust, 0)
        print(plot)
        lines <- strsplit(plot$labels$caption, "\n", fixed=TRUE)[[1]]
        widths <- vapply(lines, function(line) grid::convertWidth(grid::grobWidth(
            grid::textGrob(line, gp=grid::gpar(fontsize=10))), "in", valueOnly=TRUE), numeric(1))
        expect_true(all(widths <= width / 96 * .9))
        lines
    }
    for (message in c(key, translations)) {
        wide <- caption(900, message)
        narrow <- caption(340, message)
        expected <- sub("{percentage}", "9.03", message, fixed=TRUE)
        expect_identical(paste(wide, collapse=" "), expected)
        expect_identical(paste(narrow, collapse=" "), expected)
        expect_gt(length(narrow), length(wide))
    }
})
