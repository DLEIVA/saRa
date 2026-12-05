# Compare values by result and column ID. Presentation text is checked separately.
args <- commandArgs(TRUE)
pkgload::load_all(args[[1L]], quiet=TRUE)
x <- c(1, 2, 2, 4, 5, 6, 8, 12)
y <- c(4, 1, 3, 2, 5, 7, 6, 8)
group <- factor(rep(c("Sèrie A", "Segona sèrie"), each=4))
data <- data.frame(check.names=FALSE, "Mesura À"=x, "Mesura Ç"=y, "Grup català"=group)
ord <- data.frame(X=ordered(x), Y=ordered(y))
cat <- data.frame(X=factor(x), Y=factor(y))
pair <- list(i1="Mesura À", i2="Mesura Ç")
numericTable <- function(table) {
    value <- table$asDF
    list(columns=names(value), values=unclass(value[vapply(value, is.numeric, logical(1))]))
}
capture <- function(result, ids) {
    setNames(lapply(ids, function(id) numericTable(result$get(id))), ids)
}
spearman <- saRa::bivnum(data, xvar="Mesura À", yvar="Mesura Ç", spearmanR2=TRUE)
mann <- saRa::umw(data, vars="Mesura À", group="Grup català", fstat=TRUE)
stopifnot(is.finite(spearman$asocind$asDF[["v[spearmanR2]"]]),
          is.finite(mann$mwutest$asDF[["stat[fstat]"]]))
result <- list(
    spearman=capture(spearman, "asocind"),
    mann=capture(mann, "mwutest"),
    nominal=capture(saRa::bivcat(cat, rows="X", cols="Y", lambdaGKab=TRUE, lambdaGKba=TRUE,
        lambdaGKsym=TRUE, tauGKab=TRUE, tauGKba=TRUE, theilab=TRUE, theilba=TRUE,
        theilsym=TRUE), c("freqs", "asocind", "errorind")),
    ordinal=capture(saRa::bivord(ord, rows="X", cols="Y", gammaGK=TRUE, dSommerR=TRUE,
        dSommerC=TRUE, dSommerS=TRUE), c("freqs", "desc", "asocind")),
    numerical=capture(saRa::numSummary(data, vars="Mesura À", h1=TRUE, h3=TRUE,
        geomsd=TRUE, box=TRUE), "indicesnum"),
    ordered=capture(saRa::ordSummary(data.frame(Score=ordered(x)), vars="Score",
        h1=TRUE, h3=TRUE, box=TRUE), "indicesord"),
    mixed=capture(saRa::bivmix(data, vars="Mesura À", groupBy="Grup català",
        h1=TRUE, h3=TRUE, geomsd=TRUE, box=TRUE), "indicesnum"),
    paired=capture(saRa::wilcoxT(data, pairs=list(pair), ciMediansps=TRUE,
        ciHLps=TRUE, descps=TRUE), c("wilcoxttest", "cisMedps", "cisHLps", "descps")),
    negative_binomial=capture(saRa::discvars(distros="negbinom"), c("InfoTab", "probstab", "quantstab"))
)
saveRDS(result, args[[2L]], version=2)
