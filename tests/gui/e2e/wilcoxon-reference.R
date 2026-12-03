# Run with jamovi R and its DescTools/boot libraries, using the CSV made by
# make_wilcoxon_fixture(). This oracle does not load saRa.
args <- commandArgs(TRUE)
data <- read.csv(args[1])
p1 <- c("Before","After")
p2 <- c("BeforeB","AfterB")
out <- list()
capture <- function(pair, columns=pair, method="exact") {
    d <- data[complete.cases(data[columns]),pair]
    differences <- d[[1]]-d[[2]]
    level <- NULL
    note <- NULL
    if (all(differences==0)) {
        hl <- rep(NA_real_,3)
        note <- "Hodges-Lehmann confidence interval is unavailable because all paired differences are zero."
    } else if (length(differences)==1L) {
        hl <- c(differences, NA_real_, NA_real_)
        note <- "Hodges-Lehmann confidence interval is unavailable because only one complete pair is available."
    } else {
        fit <- suppressWarnings(stats::wilcox.test(d[[1]],d[[2]],paired=TRUE,conf.int=TRUE))
        hl <- unname(c(fit$estimate,fit$conf.int))
        level <- attr(fit$conf.int,"conf.level")
    }
    med <- tryCatch(lapply(d, function(x) {
        if (method=="exact")
            return(unname(suppressWarnings(DescTools::MedianCI(x,method="exact"))[2:3]))
        set.seed(104729)
        res <- boot::boot(x, function(x,i) median(x[i]), R=999)
        unname(boot::boot.ci(res,type="basic")$basic[4:5])
    }), error=function(e) list(rep(NA_real_,2),rep(NA_real_,2)))
    key <- paste(method,nrow(d),pair[1],pair[2],sep="-")
    out[[key]] <<- list(median=unname(med),hl=hl,note=note,level=level)
}
for (pair in list(p1,p2,c("Before","Equal"),c("Before","Sparse"),c("Before","Short")))
    capture(pair)
for (pair in list(p1,p2))
    for (method in c("exact","boot"))
        capture(pair,c(p1,p2),method)
jsonlite::write_json(out,args[2],auto_unbox=TRUE,na="null",null="null",digits=NA,pretty=TRUE)
