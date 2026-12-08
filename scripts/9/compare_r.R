# Compare only the saRa installation metadata and lazy-load database.
options(warn = 2)
equal <- function(x, y, ignore.environment = FALSE) {
    identical(x, y, num.eq = FALSE, single.NA = FALSE, attrib.as.set = FALSE,
              ignore.bytecode = FALSE, ignore.environment = ignore.environment,
              ignore.srcref = FALSE)
}
check <- function(ok, label) {
    if (!isTRUE(ok))
        stop(label, call. = FALSE)
}

strip_date <- function(root) {
    metadata <- readRDS(file.path(root, "Meta/package.rds"))
    date <- metadata$Built$Date
    built <- metadata$DESCRIPTION[["Built"]]
    description <- read.dcf(file.path(root, "DESCRIPTION"))[1, "Built"][[1]]
    parts <- strsplit(built, "; ", fixed = TRUE)[[1]]
    check(length(parts) == 4L && equal(built, description) && equal(parts[[3]], date) &&
          grepl("^\\d{4}-\\d\\d-\\d\\d \\d\\d:\\d\\d:\\d\\d UTC$", date) &&
          isTRUE(format(as.POSIXct(date, format = "%Y-%m-%d %H:%M:%S", tz = "UTC"),
                        "%Y-%m-%d %H:%M:%S UTC", tz = "UTC") == date),
          "Invalid or inconsistent R build timestamp")
    cat("Built.Date:", date, "\n")
    parts[[3]] <- ""
    metadata$DESCRIPTION[["Built"]] <- paste(parts, collapse = "; ")
    metadata$Built$Date <- ""
    metadata
}

compare_metadata <- function(roots) {
    check(equal(strip_date(roots[[1]]), strip_date(roots[[2]])), "Unexpected package.rds change")
}

bindings <- function(env) ls(env, all.names = TRUE, sorted = TRUE)
shape <- function(x, y, label, same_parent = TRUE) {
    check(is.environment(x) && is.environment(y), label)
    fields <- bindings(x)
    check(equal(fields, bindings(y)) && equal(attributes(x), attributes(y)) &&
          equal(environmentIsLocked(x), environmentIsLocked(y)) &&
          (!same_parent || equal(parent.env(x), parent.env(y))), label)
    for (field in fields) {
        check(!bindingIsActive(field, x) && !bindingIsActive(field, y) &&
              equal(bindingIsLocked(field, x), bindingIsLocked(field, y)),
              paste(label, field))
    }
    fields
}

compare_member <- function(a, b, x, y, label) {
    match <- equal(a, b)
    if (!match && is.function(a) && is.function(b) &&
        equal(environment(a), x) && equal(environment(b), y)) {
        match <- equal(formals(a), formals(b)) && equal(body(a), body(b)) &&
            equal(attributes(a), attributes(b)) && equal(a, b, ignore.environment = TRUE)
    }
    check(match, label)
}

compare_generator <- function(x, y, label, register) {
    register(x, y, label)
    fields <- shape(x, y, label, same_parent = FALSE)
    check(equal(class(x), "R6ClassGenerator") && equal(x$self, x) && equal(y$self, y), label)
    capsule_x <- parent.env(x)
    capsule_y <- parent.env(y)
    capsule_label <- paste(label, "R6 capsule")
    register(capsule_x, capsule_y, capsule_label)
    capsule_names <- shape(capsule_x, capsule_y, capsule_label)
    check(equal(attr(capsule_x, "name"), "R6_capsule") &&
          equal(parent.env(capsule_x), asNamespace("R6")), capsule_label)
    for (name in capsule_names)
        compare_member(capsule_x[[name]], capsule_y[[name]], capsule_x, capsule_y,
                       paste(capsule_label, name))
    for (field in setdiff(fields, "self")) {
        a <- x[[field]]
        b <- y[[field]]
        if (field %in% c("active", "public_methods", "private_methods") &&
            is.list(a) && is.list(b)) {
            check(equal(attributes(a), attributes(b)) && length(a) == length(b), paste(label, field))
            for (i in seq_along(a))
                compare_member(a[[i]], b[[i]], x, y, paste(label, field, names(a)[i]))
        } else {
            compare_member(a, b, x, y, paste(label, field))
        }
    }
}

compare_namespace <- function(x, y, paths, register) {
    label <- ".__NAMESPACE__."
    register(x, y, label)
    fields <- shape(x, y, label)
    check(equal(parent.env(x), baseenv()) &&
          equal(c(x$path, y$path), paths), "Unexpected namespace installation path")
    for (field in setdiff(fields, "path")) {
        a <- x[[field]]
        b <- y[[field]]
        if (field %in% c("exports", "lazydata")) {
            register(a, b, paste(label, field))
            names <- shape(a, b, paste(label, field))
            check(equal(parent.env(a), baseenv()), paste(label, field, "parent"))
            for (name in names)
                check(equal(a[[name]], b[[name]]), paste(label, field, name))
        } else {
            check(equal(a, b), paste(label, field))
        }
    }
}

load_index <- function(stem) {
    index <- readRDS(paste0(stem, ".rdx"))
    check(equal(names(index), c("variables", "references", "compressed")) &&
          is.list(index$variables) && is.list(index$references) &&
          !anyDuplicated(names(index$variables)) && !anyDuplicated(names(index$references)),
          "Unexpected lazy-load index layout")
    entries <- c(index$variables, index$references)
    check(all(vapply(entries, function(x) is.integer(x) && length(x) == 2L &&
                         is.null(attributes(x)) && all(x >= 0L) && x[[2]] > 0L, logical(1))),
          "Invalid lazy-load offsets")
    spans <- do.call(rbind, unname(entries))
    spans <- spans[order(spans[, 1]), , drop = FALSE]
    ends <- rowSums(spans)
    check(spans[1, 1] == 0 && all(head(ends, -1) == tail(spans[, 1], -1)) &&
          tail(ends, 1) == file.size(paste0(stem, ".rdb")), "Unindexed lazy-load bytes")
    index
}

compare_installations <- function(roots, paths) {
    cat(R.version.string, "\n")
    compare_metadata(roots)
    stems <- file.path(roots, "R/saRa")
    indices <- lapply(stems, load_index)
    a <- indices[[1]]
    b <- indices[[2]]
    check(equal(names(a$variables), names(b$variables)) &&
          equal(names(a$references), names(b$references)) &&
          equal(a$compressed, b$compressed), "Lazy-load index inventory differs")
    loaded <- lapply(stems, function(stem) {
        env <- new.env(parent = emptyenv())
        lazyLoad(stem, envir = env)
        env
    })
    objects <- bindings(loaded[[1]])
    check(equal(objects, bindings(loaded[[2]])) &&
          equal(objects, sort(names(a$variables))), "Lazy-load object inventory differs")
    left <- right <- list()
    register <- function(x, y, label) {
        i <- which(vapply(left, equal, logical(1), y = x))
        j <- which(vapply(right, equal, logical(1), y = y))
        check(equal(i, j), paste(label, "environment sharing differs"))
        if (!length(i)) {
            left <<- c(left, list(x))
            right <<- c(right, list(y))
        }
    }
    counts <- c(strict = 0L, R6 = 0L, namespace = 0L)
    for (name in objects) {
        x <- loaded[[1]][[name]]
        y <- loaded[[2]][[name]]
        if (name == ".__NAMESPACE__.") {
            compare_namespace(x, y, paths, register)
            counts[["namespace"]] <- counts[["namespace"]] + 1L
        } else if (name == ".__S3MethodsTable__.") {
            register(x, y, name)
            check(length(shape(x, y, name)) == 0L && equal(parent.env(x), baseenv()), name)
            counts[["namespace"]] <- counts[["namespace"]] + 1L
        } else if (inherits(x, "R6ClassGenerator") && inherits(y, "R6ClassGenerator")) {
            compare_generator(x, y, name, register)
            counts[["R6"]] <- counts[["R6"]] + 1L
        } else {
            check(equal(x, y), paste("Unexpected lazy-load object change:", name))
            counts[["strict"]] <- counts[["strict"]] + 1L
        }
    }
    check(length(left) == length(a$references), "Unaccounted lazy-load environment references")
    print(c(counts, environment_references = length(left)))
}

if (sys.nframe() == 0L) {
    args <- commandArgs(trailingOnly = TRUE)
    check(length(args) == 4L, "Expected two extracted roots and two build installation paths")
    compare_installations(args[1:2], args[3:4])
}
