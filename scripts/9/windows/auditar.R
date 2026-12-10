args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 4L)
audit <- function(module, base, jmv) {
    libraries <- normalizePath(c(module, base, jmv, .Library), winslash = "/", mustWork = TRUE)
    .libPaths(libraries, include.site = FALSE)
    stopifnot(identical(tolower(.libPaths()), tolower(unique(libraries))))
    core <- normalizePath(find.package("jmvcore"), winslash = "/", mustWork = TRUE)
    stopifnot(identical(tolower(core), tolower(file.path(libraries[[2L]], "jmvcore"))))
    packages <- sort(basename(list.dirs(module, recursive = FALSE)))
    description <- read.dcf(file.path(module, "saRa", "DESCRIPTION"))
    terms <- unlist(strsplit(description[1L, intersect(c("Imports", "Depends", "LinkingTo"),
                                                     colnames(description))], ","))
    dependencies <- sub("[[:space:]]*\\(.*$", "", trimws(terms))
    packages <- unique(c(packages, setdiff(dependencies, "R")))
    stopifnot(all(c("saRa", "lmom") %in% packages))
    rows <- lapply(packages, function(pkg) {
        tryCatch({
            namespace <- loadNamespace(pkg)
            actual <- normalizePath(getNamespaceInfo(namespace, "path"), winslash = "/")
            if (dir.exists(file.path(module, pkg))) {
                stopifnot(tolower(dirname(actual)) == tolower(libraries[[1L]]))
            }
            data.frame(package = pkg, status = "PASS",
                       version = as.character(getNamespaceVersion(namespace)), path = actual,
                       error = "")
        }, error = function(error) {
            data.frame(package = pkg, status = "FAIL", version = "", path = "",
                       error = conditionMessage(error))
        })
    })
    do.call(rbind, rows)
}
result <- audit(args[[1L]], args[[2L]], args[[3L]])
write.csv(result, args[[4L]], row.names = FALSE, fileEncoding = "UTF-8")
if (any(result$status != "PASS")) quit(status = 1L)
