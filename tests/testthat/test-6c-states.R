test_that("selection gates hide inactive results and preserve distribution defaults", {
  d <- data.frame(x=1:8, y=c(3:8, 1:2), g=factor(rep(1:2, each=4)))
  d$o <- ordered(rep(1:2, 4))
  d$p <- ordered(rep(1:2, each=4))
  hidden <- function(result, ids) {
    for (id in ids) expect_false(result$get(id)$visible, info=id)
  }
  hidden(saRa::numSummary(data.frame(), vars=NULL, lorenz=TRUE), c("frequencies", "indicesnum", "plots"))
  hidden(saRa::ordSummary(data.frame(), vars=NULL, bar=TRUE), c("frequencies", "indicesord", "plots"))
  hidden(saRa::catSummary(data.frame(), vars=NULL, mode=TRUE, bar=TRUE), c("frequencies", "indices", "plots"))
  hidden(saRa::bivnum(d, xvar="x", yvar=NULL, scat=TRUE), c("asocind", "scat"))
  hidden(saRa::bivcat(d, rows="g", cols=NULL, mosaicplot=TRUE, barplot=TRUE),
    c("freqs", "asocind", "errorind", "mosaicplot", "barplot"))
  hidden(saRa::bivord(d, rows=NULL, cols="p", heatmap=TRUE, barplot=TRUE, alluvial=TRUE),
    c("freqs", "desc", "asocind", "heatmap", "barplot", "alluvial"))
  hidden(saRa::bivmix(d, vars="x", groupBy=NULL, hist=TRUE), c("indicesnum", "esindices", "plots"))
  hidden(saRa::testnorm(d, vars=NULL, groupBy="g", hist=TRUE), c("normtests", "plots"))
  hidden(saRa::umw(d, vars="x", group=NULL, ciMedians=TRUE, ciHL=TRUE, desc=TRUE, plots=TRUE),
    c("mwutest", "cisMed", "cisHL", "desc", "plots"))
  hidden(saRa::wilcoxT(d, pairs=list(list(i1="x", i2=NULL)), ciMediansps=TRUE,
    ciHLps=TRUE, descps=TRUE, plotsps=TRUE),
    c("wilcoxttest", "cisMedps", "cisHLps", "descps", "plotsps"))

  expect_true(saRa::bivord(d, rows="o", cols="p")$freqs$visible)
  expect_true(saRa::bivnum(d, xvar="x", yvar="y")$asocind$visible)
  expect_true(saRa::contvars()$ContInfoTab$visible)
  expect_true(saRa::discvars()$InfoTab$visible)
})

test_that("rebuilt ordinal statistics follow selection changes in jamovi", {
  data <- data.frame(score=ordered(c("low", "middle", "high"),
    levels=c("low", "middle", "high")))
  configure <- function(options) {
    analysis <- saRa:::ordSummaryClass$new(options=options, analysisId="1")
    analysis$.setReadDatasetHeaderSource(function(vars)
      data[FALSE, as.character(unlist(vars)), drop=FALSE])
    analysis$.setReadDatasetSource(function(vars)
      data[, as.character(unlist(vars)), drop=FALSE])
    analysis
  }

  run <- function(analysis) {
    analysis$run()
    expect_false(analysis$errored)
    analysis$results$indicesord
  }
  expect_hidden <- function(table) {
    expect_false(table$visible)
    expect_length(table$columns, 0)
  }
  expect_statistics <- function(table) {
    expect_true(table$visible)
    expect_equal(table$getCell("score[n]", rowNo=1)$value, 3)
    expect_identical(table$getCell("score[median]", rowNo=1)$value, "middle")
  }

  expect_hidden(run(configure(saRa:::ordSummaryOptions$new())))

  options <- saRa:::ordSummaryOptions$new(vars="score")
  selection <- options$option("vars")
  analysis <- configure(options)
  expect_statistics(run(analysis))
  selection$value <- list()
  analysis$optionsChangedHandler("vars")
  expect_hidden(run(analysis))
  selection$value <- "score"
  analysis$optionsChangedHandler("vars")
  expect_statistics(run(analysis))
})

test_that("only successful KS rows carry the estimated-parameters note", {
  d <- data.frame(x=1:8, constant=rep(1, 8))
  tests <- saRa::testnorm(d, vars=names(d), swtest=FALSE)$normtests
  cell <- function(var, col) tests$getCell(rowKey=list(variable=var, group=""), col=col)
  expect_true(is.finite(cell("x", "p[kstest]")$value))
  expect_match(cell("x", "p[kstest]")$footnotes, "parameters are estimated")
  expect_length(cell("constant", "p[kstest]")$footnotes, 0)
  expect_match(cell("constant", "stat[kstest]")$footnotes, "non-constant")
  expect_false(saRa::testnorm(d, vars="x", kstest=FALSE, swtest=FALSE)$normtests$visible)
})
