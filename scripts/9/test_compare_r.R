source(commandArgs(trailingOnly = TRUE)[[1]])

reject <- function(expr, expected) {
    failure <- tryCatch({ force(expr); NULL }, error = conditionMessage)
    stopifnot(is.character(failure), grepl(expected, failure, fixed = TRUE))
}

generator <- function(value = 1) {
    # Give the method the generator enclosure observed after lazy loading.
    g <- R6::R6Class("Example", parent_env = globalenv(), public = list(value = function() 1))
    method <- g$public_methods$value
    body(method) <- value
    environment(method) <- g
    g$public_methods$value <- method
    g
}
register <- function(...) NULL
compare_generator(generator(), generator(), "Example", register)
reject(compare_generator(generator(), generator(2), "Example", register),
       "Example public_methods value")
changed <- generator()
changed$classname <- "Changed"
reject(compare_generator(generator(), changed, "Example", register), "Example classname")
changed <- generator()
changed$parent_env <- new.env()
reject(compare_generator(generator(), changed, "Example", register), "Example parent_env")

namespace <- function(path) {
    list2env(list(path = path, spec = "saRa", exports = new.env(parent = baseenv()),
                 lazydata = new.env(parent = baseenv())), parent = baseenv())
}
x <- namespace("/first/saRa")
y <- namespace("/second/saRa")
paths <- c(x$path, y$path)
compare_namespace(x, y, paths, register)
reject(compare_namespace(x, y, rev(paths), register), "Unexpected namespace installation path")
y$spec <- "different"
reject(compare_namespace(x, y, paths, register), ".__NAMESPACE__. spec")
stopifnot(!equal(0, -0), !equal(function() 1, function() 2))
metadata <- function(root, stamp, version) {
    dir.create(file.path(root, "Meta"), recursive = TRUE)
    built <- paste0("R 4.5.0; ; ", stamp, " UTC; unix")
    writeLines(paste("Built:", built), file.path(root, "DESCRIPTION"))
    saveRDS(list(DESCRIPTION = c(Built = built, Version = version),
                 Built = list(Date = paste(stamp, "UTC"))), file.path(root, "Meta/package.rds"))
}
roots <- file.path(tempdir(), c("first", "second", "changed"))
metadata(roots[[1]], "2026-12-07 18:43:19", "1.0.0")
metadata(roots[[2]], "2026-12-07 18:43:36", "1.0.0")
metadata(roots[[3]], "2026-12-07 18:43:36", "1.0.1")
compare_metadata(roots[1:2])
reject(compare_metadata(roots[c(1, 3)]), "Unexpected package.rds change")
cat("10 comprobaciones focales R superadas\n")
