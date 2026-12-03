test_that("distribution parameter bounds apply only to the active family", {
    continuous <- list(
        list("norm","sigma",-1), list("tdist","tnu",-1),
        list("chisqdist","chinu",-1), list("fdist","f1nu",-1),
        list("fdist","f2nu",-1), list("exp","rate",-1)
    )
    discrete <- list(
        list("binom","binomn",-1), list("binom","binomp",-0.1),
        list("binom","binomp",1.1), list("poiss","lambda",-1),
        list("negbinom","negbinomp",-0.1), list("negbinom","negbinomp",1.1),
        list("geom","geomp",-0.1), list("geom","geomp",1.1),
        list("hypergeom","hyperm",-1), list("hypergeom","hypern",-1)
    )
    check <- function(cases, choice, otherFamily, run, opts, table, discrete=FALSE) {
        for (case in cases) {
            active <- case[[1]]
            inactive <- if (active == otherFamily[1]) otherFamily[2] else otherFamily[1]
            args <- setNames(list(inactive,case[[3]]),c(choice,case[[2]]))
            baseline <- do.call(run,setNames(list(inactive),choice))
            expect_equal(do.call(run,args)[[table]]$asDF,baseline[[table]]$asDF)
            options <- do.call(opts,args)
            expect_identical(options[[case[[2]]]],case[[3]])
            expect_error(saRa:::.saraDistribution(options,discrete=discrete),NA)
            family <- options$option(choice)
            family$value <- active
            expect_identical(options[[case[[2]]]],case[[3]])
            args[[choice]] <- active
            expect_error(do.call(run,args),"positive|non-negative|probability|counts")
            expect_error(saRa:::.saraDistribution(options,discrete=discrete),
                         "positive|non-negative|probability|counts")
        }
    }
    check(continuous,"cdistros",c("norm","tdist"),saRa::contvars,
          saRa:::contvarsOptions$new,"Contprobstab")
    check(discrete,"distros",c("poiss","binom"),saRa::discvars,
          saRa:::discvarsOptions$new,"probstab",discrete=TRUE)
    expect_error(saRa::discvars(distros="binom",binomn=0,binomp=1),NA)
    expect_error(saRa::discvars(distros="poiss",lambda=0),NA)
})
