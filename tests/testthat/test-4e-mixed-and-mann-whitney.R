test_that("Mixed Data leaves unused groups empty and keeps observed results", {
    data <- data.frame(score=c(1,2,4,8,7,9), group=factor(
        c(NA,NA,NA,NA,NA,NA), levels=c("A","B","C")))
    run <- function(data) saRa::bivmix(data, vars="score", groupBy="group",
        n=TRUE, mean=TRUE, geommean=TRUE, geomsd=TRUE, cohend=TRUE,
        hist=TRUE, box=TRUE, qq=TRUE)
    for (sample in list(data, data[FALSE,])) {
        result <- run(sample)
        table <- result$indicesnum$asDF
        for (group in levels(data$group)) {
            expect_equal(table[[paste0("score[n", group, "]")]], 0)
            expect_true(is.na(table[[paste0("score[mean", group, "]")]]))
        }
        expect_true(is.na(result$esindices$asDF[["score[cohend]"]]))
        expect_false(any(grepl("positive values", result$indicesnum$footnotes)))
        plots <- result$plots$get("score")
        for (name in c("hist","box","qq"))
            expect_identical(plots$get(name)$state$labels, list(x="score", s1="group"))
    }
    noLevels <- data
    noLevels$group <- factor(rep(NA_character_, nrow(data)))
    expect_error(run(noLevels), NA)
    data$group[] <- c("A","A","A","B","B","B")
    result <- run(data)
    table <- result$indicesnum$asDF
    expect_equal(table[["score[nA]"]], 3)
    expect_equal(table[["score[meanB]"]], 8)
    expect_equal(table[["score[nC]"]], 0)
    expect_true(is.finite(result$esindices$asDF[["score[cohend]"]]))
    expect_null(result$esindices$notes[["groups_score"]])
    for (name in c("hist","box","qq"))
        expect_false(is.null(result$plots$get("score")$get(name)$state))
})

test_that("Mann-Whitney direction notes follow each indicator independently", {
    data <- data.frame(score=c(1,2,4,8,7,9), group=factor(rep(c("A","B"),each=3)))
    options <- saRa:::umwOptions$new(vars="score", group="group")
    analysis <- saRa:::umwClass$new(options=options,data=data)
    for (enabled in list(c(FALSE,FALSE),c(TRUE,FALSE),c(TRUE,TRUE),
                         c(FALSE,TRUE),c(FALSE,FALSE))) {
        ps <- options$option("pSup")
        rb <- options$option("rankCorr")
        ps$value <- enabled[1]
        rb$value <- enabled[2]
        analysis$optionsChangedHandler(c("pSup","rankCorr"))
        analysis$run()
        notes <- analysis$results$mwutest$notes
        expect_null(notes[["direction"]])
        expect_identical(notes[["superiorityDirection"]]$note, if (enabled[1])
            "Probability of superiority measures group 1 relative to group 2, counting ties as one half.")
        expect_identical(notes[["rankBiserialDirection"]]$note, if (enabled[2])
            "Rank-biserial correlation follows jamovi's sign convention: negative values indicate higher values in group 1.")
    }
})
