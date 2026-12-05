# Capture before display formatting. The added achieved-confidence attribute is
# presentation metadata; plot coordinates and all numeric cells remain comparable.
args <- commandArgs(TRUE)
pkgload::load_all(args[[1L]], quiet=TRUE)
data <- data.frame(x=seq_len(16)/1e5, y=seq_len(16)/1e5+1e-10,
    group=factor(rep(c("Sèrie A","Segona sèrie"),c(4,12))))
pair <- list(i1="x",i2="y")
resultState <- function(result, ids, plot) {
    tables <- setNames(lapply(ids,function(id) result$get(id)$asDF),ids)
    data <- plot$state
    attr(data,"confidence") <- NULL
    list(tables=tables, plot=data)
}
cases <- list()
for (method in c("exact","boot")) {
    set.seed(14031)
    mw <- saRa::umw(data,vars="x",group="group",ciMedians=TRUE,
        ciMethod=method,plots=TRUE,desc=TRUE,numR=499)
    set.seed(14031)
    wl <- saRa::wilcoxT(data,pairs=list(pair),ciMediansps=TRUE,
        ciMethodps=method,plotsps=TRUE,descps=TRUE,numR=499)
    cases[[method]] <- list(
        mann=resultState(mw,c("mwutest","cisMed","desc"),mw$plots$get("x")$desc),
        wilcoxon=resultState(wl,c("wilcoxttest","cisMedps","descps"),wl$plotsps$get(pair)$descps))
}
cases$lorenz <- saRa:::.saraInequality(data$x)
saveRDS(cases,args[[2L]],version=2)
