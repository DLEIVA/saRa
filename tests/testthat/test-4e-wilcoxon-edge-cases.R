test_that("Wilcoxon listwise deletion uses only complete pairs", {
    data <- data.frame(
        x=c(1,4,2,8,5,9), y=c(3,8,2,2,9,10),
        absent=rep(NA_real_,6), a=c(NA,1,3,7,9,14), b=c(0,2,4,5,8,10)
    )
    pair <- list(i1="x", i2="y")
    other <- list(i1="a", i2="b")
    run <- function(data, pairs, policy) saRa::wilcoxT(
        data, pairs=pairs, missps=policy, descps=TRUE, ciMediansps=TRUE)
    outputs <- function(result) lapply(c("wilcoxttest","descps","cisMedps"),
        function(name) result[[name]]$asDF)

    for (policy in c("listwise","perAnalysis")) {
        reference <- outputs(run(data, list(pair), policy))
        expect_true(is.finite(reference[[1]][["stat[wilcoxon]"]][1]))
        halves <- list(list(i1="absent",i2=NULL),list(i1=NULL,i2="absent"))
        for (half in halves) {
            observed <- outputs(run(data, list(pair,half), policy))
            for (i in seq_along(reference))
                expect_equal(observed[[i]][seq_len(nrow(reference[[i]])),,drop=FALSE],
                             reference[[i]])
        }
    }

    complete <- list(pair,other)
    expect_equal(outputs(run(data,complete,"listwise")),
                 outputs(run(data[complete.cases(data[c("x","y","a","b")]),],
                             complete,"perAnalysis")))
})

test_that("Wilcoxon reinitialization clears obsolete ties on a reused result group", {
    data <- data.frame(x=1:9, four=1:9+c(0,0,0,0,1,2,3,4,5), none=10:18)
    four <- list(i1="x",i2="four")
    none <- list(i1="x",i2="none")
    options <- saRa:::wilcoxTOptions$new(pairs=list(four,none))
    analysis <- saRa:::wilcoxTClass$new(options=options)
    # Supply the same two-stage data callbacks that jamovi uses for a session.
    analysis$.setReadDatasetHeaderSource(function(vars) data[FALSE,as.character(unlist(vars)),drop=FALSE])
    analysis$.setReadDatasetSource(function(vars) data[,as.character(unlist(vars)),drop=FALSE])
    analysis$run()
    table <- analysis$results$wilcoxttest
    expect_true(any(grepl("4 pair(s)", table$footnotes, fixed=TRUE)))
    table$setNote("user", "User annotation", init=FALSE)

    change <- function(pairs) {
        pairOption <- options$option("pairs")
        pairOption$value <- pairs
        analysis$optionsChangedHandler("pairs")
        analysis$run()
        analysis$results$wilcoxttest
    }
    remaining <- change(list(none))
    expect_equal(remaining$rowCount,1L)
    expect_length(remaining$footnotes,0L)
    expect_identical(remaining$notes[["user"]]$note,"User annotation")
    empty <- change(list())
    expect_equal(empty$rowCount,0L)
    expect_length(empty$footnotes,0L)
    expect_false(empty$visible)
    restored <- change(list(four))
    expect_true(restored$visible)
    expect_equal(restored$rowCount,1L)
    expect_true(any(grepl("4 pair(s)", restored$footnotes, fixed=TRUE)))
})

test_that("Wilcoxon plot-only bootstrap uses each complete pair in order", {
    data <- data.frame(
        x=c(1:11, NA), y=c(1:11 + c(0,0,1,1,-1,2,-3,4,0,5,-2), 8),
        a=c(NA,1:11), b=c(1:10,14,18))
    pairs <- list(list(i1="x",i2="y"), list(i1="a",i2="b"))

    withr::local_seed(14031)
    expected <- lapply(pairs, function(pair) {
        variables <- c(pair$i1, pair$i2)
        samples <- data[complete.cases(data[variables]),variables,drop=FALSE]
        intervals <- saRa:::.saraMedianIntervals(samples, "boot", .90, 499)
        list(groups=variables, median=vapply(samples, median, numeric(1)),
             lower=intervals[,1], upper=intervals[,2])
    })
    expectedSeed <- .Random.seed

    set.seed(14031)
    result <- saRa::wilcoxT(data, pairs=pairs, plotsps=TRUE, ciMediansps=FALSE,
        missps="perAnalysis", ciMethodps="boot", ciWidthps=90, numR=499)
    expect_false(result$cisMedps$visible)
    expect_identical(.Random.seed, expectedSeed)
    for (i in seq_along(pairs)) {
        actual <- result$plotsps$get(key=pairs[[i]])$descps$state
        reference <- expected[[i]]
        expect_identical(as.character(actual$group), reference$groups)
        expect_identical(actual$median, unname(reference$median))
        expect_identical(actual$lower, unname(reference$lower))
        expect_identical(actual$upper, unname(reference$upper))
        expect_true(all(is.finite(actual$lower) & is.finite(actual$upper)))
    }
})

test_that("Wilcoxon keeps each median cell's numeric storage type", {
    data <- data.frame(x=1:3, y=c(.5, 2.5, 3.5))
    pair <- list(i1="x",i2="y")
    result <- saRa::wilcoxT(data, pairs=list(pair), ciMediansps=TRUE, plotsps=TRUE)
    table <- result$cisMedps
    expect_identical(table$getCell(rowKey=pair,col="median[1]")$value, 2L)
    expect_identical(table$getCell(rowKey=pair,col="median[2]")$value, 2.5)
    expect_identical(result$plotsps$get(key=pair)$descps$state$median, c(2, 2.5))
})
