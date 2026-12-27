sara_test_source <- function(...) {
    explicit <- Sys.getenv("SARA_TEST_SOURCE_ROOT")
    root <- testthat::test_path("..", "..")
    candidates <- if (nzchar(explicit)) explicit else
        c(root, file.path(root, "00_pkg_src", "saRa"))
    for (candidate in candidates) {
        description <- file.path(candidate, "DESCRIPTION")
        if (!file.exists(description) ||
            !file.exists(file.path(candidate, "jamovi", "0000.yaml")))
            next
        metadata <- read.dcf(description)
        if (!identical(unname(metadata[1, "Package"]), "saRa") ||
            !identical(unname(metadata[1, "Version"]),
                       as.character(utils::packageVersion("saRa"))))
            next
        path <- file.path(candidate, ...)
        if (!file.exists(path))
            stop("Required saRa test source missing: ", path, call. = FALSE)
        return(normalizePath(path, mustWork = TRUE))
    }
    stop("Matching saRa source tree required; set SARA_TEST_SOURCE_ROOT",
         call. = FALSE)
}
