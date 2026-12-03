test_that("Rebuilt Ordinal Data and Wilcoxon tables retain their localized titles", {
    titles <- list(
        en=c("Statistics", "Wilcoxon T test and effect sizes"),
        es=c("Estadísticos", "Contraste T de Wilcoxon y tamaños del efecto"),
        ca=c("Estadístics", "Contrast T de Wilcoxon i grandàries de l’efecte")
    )
    data <- data.frame(score=ordered(c("0","2","9","12"), levels=c("0","2","9","12")),
        x=c(1,3,7,10), y=c(2,5,11,15))
    pair <- list(i1="x", i2="y")

    for (locale in names(titles)) {
        messages <- setNames(titles[[locale]], titles$en)
        localizedOptions <- function(optionsClass, ...) {
            translate <- function(text, n=1) {
                if (length(text) == 1L && text %in% names(messages)) messages[[text]] else text
            }
            R6::R6Class(inherit=optionsClass, public=list(translate=translate))$new(...)
        }
        ordinalOptions <- localizedOptions(saRa:::ordSummaryOptions,
            vars="score", freq=FALSE, range=TRUE)
        ordinal <- saRa:::ordSummaryClass$new(options=ordinalOptions, analysisId="1")
        wilcoxonOptions <- localizedOptions(saRa:::wilcoxTOptions, pairs=list(pair))
        wilcoxon <- saRa:::wilcoxTClass$new(options=wilcoxonOptions, analysisId="2")
        analyses <- list(indicesord=ordinal, wilcoxttest=wilcoxon)

        for (analysis in analyses) {
            analysis$.setReadDatasetHeaderSource(function(vars) {
                header <- data[FALSE,as.character(unlist(vars)),drop=FALSE]
                if ("score" %in% names(header))
                    attr(header$score,"values") <- attr(data$score,"values",exact=TRUE)
                header
            })
            analysis$.setReadDatasetSource(function(vars)
                data[,as.character(unlist(vars)),drop=FALSE])
        }
        attr(data$score,"values") <- c(0,2,9,12)
        for (name in names(analyses)) {
            analysis <- analyses[[name]]
            original <- analysis$results$get(name)
            analysis$run()
            expect_false(analysis$errored)
            rebuilt <- analysis$results$get(name)
            expect_false(identical(original, rebuilt))
            expect_identical(rebuilt$title, titles[[locale]][[match(name, names(analyses))]])
        }

        # Exercise reinitialization in the same sessions after changing storage or pairs.
        attr(data$score,"values") <- NULL
        ordinal$optionsChangedHandler("vars")
        ordinal$run()
        expect_false(ordinal$errored)
        expect_identical(ordinal$results$indicesord$title, titles[[locale]][[1]])

        pairs <- wilcoxonOptions$option("pairs")
        pairs$value <- list()
        wilcoxon$optionsChangedHandler("pairs")
        wilcoxon$run()
        pairs$value <- list(pair)
        wilcoxon$optionsChangedHandler("pairs")
        wilcoxon$run()
        expect_false(wilcoxon$errored)
        expect_true(wilcoxon$results$wilcoxttest$visible)
        expect_identical(wilcoxon$results$wilcoxttest$title, titles[[locale]][[2]])
    }
})
