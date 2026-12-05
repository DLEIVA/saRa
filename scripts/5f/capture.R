# Cumulative 5A–5C capture. The archived 5D and 5E harnesses run separately.
args <- commandArgs(TRUE)
setwd(args[[1L]])
pkgload::load_all()
fixture <- new.env()
fixture$test_that <- function(...) NULL
sys.source(args[[3L]], fixture)

tableState <- function(table) {
    value <- fixture$.contingencyCapture(table)
    value["notes"] <- list(lapply(value$notes, function(note)
        list(key=note$key, note=note$note, init=note$init)))
    value$values <- table$asDF
    value
}
frequency <- fixture$.contingencyMatrix()
for (analysis in frequency) for (selection in analysis) for (state in selection) {
    stopifnot(!state$error, is.list(state$table$columns), length(state$table$keys) > 0L)
}
for (index in seq_along(frequency)) {
    f <- fixture$.contingencyFixture(index == 2L)
    values <- fixture$.contingencyState(f, "X", "Y", f$metrics)$asDF
    stopifnot(identical(as.numeric(values[["1[count]"]]), c(1,1,0,2)),
              identical(as.numeric(values[["2[count]"]]), c(2,1,0,3)))
}

indices <- c(gammaGK=3/4, tauKa=2/5, tauKb=6/11, tauKc=4/9,
    dSommerR=6/11, dSommerC=6/11, dSommerS=6/11, eWilson=3/7)
data <- data.frame(
    X=ordered(c(1,1,1,2,2,3,NA), levels=1:4, labels=paste("Row", 1:4)),
    Y=ordered(c(1,1,2,1,2,3,2), levels=1:5, labels=paste("Column", 1:5)))
ordinal <- list()
for (orientation in c("xrows", "xcols")) {
    options <- do.call(saRa:::bivordOptions$new, c(list(rows="X", cols="Y",
        xaxis=orientation, barplot=TRUE, heatmap=TRUE, alluvial=TRUE),
        as.list(setNames(rep(TRUE, length(indices)), names(indices)))))
    analysis <- saRa:::bivordClass$new(options=options, data=data)
    analysis$run()
    output <- analysis$results
    stopifnot(identical(output$desc$asDF$values, c(7,1,4,4,1)))
    for (name in names(indices)) {
        actual <- output$asocind$getCell(col=paste0("v[",name,"]"), rowNo=1)$value
        stopifnot(isTRUE(all.equal(actual, indices[[name]], tolerance=1e-14)))
    }
    private <- analysis$.__enclos_env__$private
    layers <- lapply(c(".barPlotObject", ".heatmapObject", ".alluvialObject"), function(name) {
        plot <- private[[name]](NULL, ggplot2::theme_minimal(), list(fill=c("white","steelblue")))
        counts <- plot$data[[if (name == ".barPlotObject") "Counts" else "Freq"]]
        stopifnot(length(counts) == 20L, sum(counts) == 6L)
        built <- ggplot2::ggplot_build(plot)
        list(data=plot$data, layers=built$data, labels=as.list(plot$labels))
    })
    ordinal[[orientation]] <- list(tables=lapply(c("freqs","desc","asocind"), function(name)
        tableState(output[[name]])), layers=layers)
}

data <- data.frame(x=1:10, y=1:10+c(-4,1,2,3,5,6,7,8,9,10),
                   a=c(NA,1:9), b=1:10)
pair <- list(i1="x", i2="y")
other <- list(i1="a", i2="b")
wilcoxon <- list()
for (policy in c("listwise","perAnalysis")) for (method in c("exact","boot"))
    for (alternative in c("different","oneGreater","twoGreater")) {
        set.seed(14031)
        output <- saRa::wilcoxT(data, pairs=list(pair,other,list(i1="a", i2=NULL)),
            missps=policy, hypothesisps=alternative, rankCorrps=TRUE, ciMediansps=TRUE,
            ciHLps=TRUE, ciMethodps=method, numR=499, descps=TRUE, plotsps=TRUE)
        tested <- output$wilcoxttest$asDF
        x <- data$x
        y <- data$y
        if (policy == "listwise") {
            keep <- complete.cases(data)
            x <- x[keep]
            y <- y[keep]
        }
        delta <- x-y
        ranks <- rank(abs(delta[delta != 0]))
        expected <- sum(ranks[delta[delta != 0] > 0])
        observed <- tested[["stat[wilcoxon]"]][1L]
        stopifnot(is.finite(observed), identical(as.numeric(observed), expected))
        groups <- output$plotsps$items
        stopifnot(length(groups) >= 2L)
        plots <- lapply(groups, function(group) {
            image <- group$get("descps")
            list(name=image$name, width=image$width, height=image$height, state=image$state)
        })
        wilcoxon[[paste(policy,method,alternative)]] <- list(
            tables=lapply(c("wilcoxttest","cisMedps","cisHLps","descps"), function(name)
                tableState(output[[name]])), plots=plots, rng=.Random.seed)
    }

ns <- asNamespace("saRa")
exports <- sort(getNamespaceExports(ns))
api <- setNames(lapply(exports, function(name) {
    object <- getExportedValue(ns, name)
    if (is.function(object)) formals(object) else class(object)
}), exports)
cat(sum(unlist(lapply(frequency, lengths))), "bivariate table states,",
    length(ordinal), "ordinal orientations,", length(wilcoxon), "Wilcoxon scenarios\n")
saveRDS(list(frequency=frequency, ordinal=ordinal, wilcoxon=wilcoxon, api=api),
        args[[2L]], version=2)
