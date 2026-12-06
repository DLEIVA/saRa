args <- commandArgs(TRUE)
pkgload::load_all(args[[1L]], quiet=TRUE)
d <- data.frame(x=1:12, y=c(3:12, 1:2),
    group=factor(rep(c("A", "B"), each=6)),
    category=factor(rep(c("C", "D"), 6)))
d$ord <- ordered(rep(1:3, 4))
d$ord2 <- ordered(rep(c(1, 2, 1, 3), each=3))
results <- function(result, ids) setNames(lapply(ids, function(id) result$get(id)$asDF), ids)
saveRDS(list(
    num=results(saRa::numSummary(d, vars="x"), "indicesnum"),
    ord=results(saRa::ordSummary(d, vars="ord"), "indicesord"),
    cat=results(saRa::catSummary(d, vars="category", mode=TRUE), "indices"),
    bivnum=results(saRa::bivnum(d, xvar="x", yvar="y"), "asocind"),
    bivcat=results(saRa::bivcat(d, rows="group", cols="category"), "freqs"),
    bivord=results(saRa::bivord(d, rows="ord", cols="ord2"), c("freqs", "desc", "asocind")),
    mixed=results(saRa::bivmix(d, vars="x", groupBy="group"), "indicesnum"),
    norm=results(saRa::testnorm(d, vars="x", groupBy="group"), "normtests"),
    mw=results(saRa::umw(d, vars="x", group="group"), "mwutest"),
    wilcox=results(saRa::wilcoxT(d, pairs=list(list(i1="x", i2="y"))), "wilcoxttest"),
    continuous=results(saRa::contvars(), c("ContInfoTab", "Contprobstab", "Contquantstab")),
    discrete=results(saRa::discvars(), c("InfoTab", "probstab", "quantstab"))
), args[[2L]], version=2)
