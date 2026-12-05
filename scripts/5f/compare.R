args <- commandArgs(TRUE)
stopifnot(length(args) == 2L)
reference <- readRDS(args[[1L]])
candidate <- readRDS(args[[2L]])
if (!identical(reference, candidate, num.eq=FALSE, single.NA=FALSE)) {
    print(all.equal(reference, candidate))
    stop("Strict cumulative comparison failed")
}
cat("Strict cumulative comparison passed\n")
