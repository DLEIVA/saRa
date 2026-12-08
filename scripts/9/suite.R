args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) %in% c(1L, 2L))
setwd(args[[1]])
cat(R.version.string, "jmvcore", as.character(packageVersion("jmvcore")),
    "testthat", as.character(packageVersion("testthat")), "\n")
pkgload::load_all()
testthat::set_max_fails(Inf)
# Let Python compare both complete reports with the historical signatures.
testthat::test_dir("tests/testthat", filter = if (length(args) == 2L) args[[2]],
                   reporter = "progress", stop_on_failure = FALSE)
