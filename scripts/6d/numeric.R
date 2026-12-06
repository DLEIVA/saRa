args <- commandArgs(TRUE)
if (identical(Sys.getenv("FLATPAK_ID"), "org.jamovi.jamovi")) {
    home <- path.expand("~")
    .libPaths(c("/app/lib/R/library", args[[3]], "/app/lib/jamovi/modules/jmv/R",
        file.path(home, "R/x86_64-pc-linux-gnu-library/4.5")))
    stopifnot(packageVersion("jmvcore") == "2.7.12")
}
cat(R.version.string, "jmvcore", as.character(packageVersion("jmvcore")), "\n")
pkgload::load_all(args[[1]], quiet=TRUE)
if (args[[4]] == "test") {
    testthat::test_file(file.path(args[[1]], "tests/testthat/test-6d-distributions.R"),
        reporter="progress", stop_on_failure=TRUE)
} else {
    capture <- function(expr) tryCatch(expr, error=function(e)
        list(message=conditionMessage(e), code=e$code, class=class(e)))
    plots <- function(options, discrete) {
        colors <- list(color=c("black", "blue"), palette="jmv")
        lapply(c("density", "cdf", "survival", "interval", "quantile"), function(kind) {
            plot <- saRa:::.saraDistributionPlot(options, kind, discrete, ggplot2::theme_minimal(), colors)
            list(data=plot$data, layers=lapply(plot$layers, function(layer) layer$data),
                title=plot$labels$title, caption=plot$labels$caption)
        })
    }
    tables <- function(result, ids) setNames(lapply(ids, function(id) result$get(id)$asDF), ids)
    continuous <- lapply(c("norm", "tdist", "chisqdist", "fdist", "exp", "unif"), function(family) {
        args <- list(cdistros=family, tnu=1, f1nu=2, f2nu=2, contvaluesfunc="0,1,10",
            contqvalues="0,0.001,0.5,0.999,1", contpqvalue=1)
        list(tables(do.call(saRa::contvars, args), c("ContInfoTab", "Contprobstab", "Contquantstab")),
             plots(do.call(saRa:::contvarsOptions$new, args), FALSE))
    })
    discrete <- lapply(c("binom", "poiss", "negbinom", "geom", "hypergeom"), function(family) {
        args <- list(distros=family, binomn=1000, binomp=.5, valuesfunc="0,1,10",
            qvalues="0,0.001,0.5,0.999,1", pqvalue=1)
        list(tables(do.call(saRa::discvars, args), c("InfoTab", "probstab", "quantstab")),
             plots(do.call(saRa:::discvarsOptions$new, args), TRUE))
    })
    errors <- list(capture(saRa::contvars(cdistros="tdist", tnu=-1)),
        capture(saRa::contvars(cdistros="unif", unifmin=1, unifmax=1)),
        capture(saRa::discvars(binomp=-1)), capture(saRa::discvars(qvalues="2")),
        capture(tables(saRa::contvars(mu=NaN), c("ContInfoTab", "Contprobstab", "Contquantstab"))),
        capture(plots(saRa:::contvarsOptions$new(mu=NaN), FALSE)))
    saveRDS(list(continuous=continuous, discrete=discrete, errors=errors), args[[2]], version=2)
}
