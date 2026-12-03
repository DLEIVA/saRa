test_that("Each Mixed Data plot explains empty selections and keeps observed groups", {
    callbacks <- c(hist="histogram", dens="histogram", norm="histogram",
        box="boxPlot", violin="boxPlot", dot="boxPlot", qq="qq")
    observed <- data.frame(score=c(1,2,4,5,7,9),
        group=factor(rep(c("A","B"), each=3), levels=c("A","B","C")))
    noGroups <- observed
    noGroups$group[] <- NA
    disjoint <- observed
    disjoint$score[1:3] <- NA
    disjoint$group[4:6] <- NA
    theme <- list(fill=c("white","grey80"), color=c("black","steelblue"))
    message <- paste("No valid observations are available for the selected",
        "variable and grouping variable.")
    for (option in names(callbacks)) {
        options <- do.call(saRa:::bivmixOptions$new,
            c(list(vars="score", groupBy="group"), setNames(list(TRUE), option)))
        imageName <- c(histogram="hist", boxPlot="box", qq="qq")[[callbacks[[option]]]]
        for (data in list(noGroups, disjoint, observed[FALSE,], observed)) {
            analysis <- saRa:::bivmixClass$new(options=options, data=data)
            analysis$run()
            image <- analysis$results$plots$get("score")$get(imageName)
            render <- analysis$.__enclos_env__$private[[paste0(".", callbacks[[option]])]]
            plot <- render(image, ggplot2::theme_minimal(), theme)
            expect_s3_class(plot, "ggplot")
            expect_warning(expect_error(ggplot2::ggplotGrob(plot), NA), NA)
            if (identical(data, observed)) {
                expect_equal(nrow(plot$data), nrow(observed))
                expect_null(ggplot2::ggplot_build(plot)$data[[1]]$label)
            } else {
                label <- ggplot2::ggplot_build(plot)$data[[1]]$label
                expect_identical(gsub("\\n", " ", label), message)
            }
        }
    }
})
