.saraInitContingencyTable <- function(self, includeExpected=FALSE) {
    options <- self$options
    table <- self$results$freqs
    rowVar <- options$rows
    colVar <- options$cols

    labels <- c(obs=.("Observed"),
        if (includeExpected) c(exp=.("Expected")),
        pcRow=.("% within row"), pcCol=.("% within column"), pcTot=.("% of total"))
    metrics <- names(labels)
    suffixes <- c(obs="count", exp="expected", pcRow="pcRow", pcCol="pcCol", pcTot="pcTot")
    types <- c(obs="integer", exp="number", pcRow="number", pcCol="number", pcTot="number")
    formats <- c(obs="", exp="", pcRow="pc", pcCol="pc", pcTot="pc")
    enabled <- vapply(metrics, function(metric) options[[metric]], logical(1))
    visibility <- setNames(paste0("(", metrics, ")"), metrics)

    # The count label is displayed only alongside another requested measure.
    countLabelVisibility <- paste0("(obs && (",
        paste(metrics[-1L], collapse=" || "), "))")

    hasBothVariables <- !is.null(rowVar) && !is.null(colVar)

    rowColumn <- if (is.null(rowVar)) "." else rowVar
    if (hasBothVariables || !any(enabled)) {
        table$addColumn(name=rowColumn, title=rowColumn, type="text")
        if (!is.null(colVar) && !any(enabled)) {
            colLevels <- base::levels(self$data[[colVar]])
            for (i in seq_along(colLevels))
                table$addColumn(name=as.character(i), title=colLevels[[i]],
                    superTitle=colVar, type="text")
        } else {
            for (metric in metrics) {
                visible <- if (metric == "obs") countLabelVisibility else visibility[[metric]]
                table$addColumn(name=paste0("type[", suffixes[[metric]], "]"),
                    title=" ", type="text", visible=visible)
            }

            colLevels <- if (is.null(colVar)) c(".", ".") else base::levels(self$data[[colVar]])
            superTitle <- if (is.null(colVar)) "." else colVar
            for (i in seq_along(colLevels)) {
                for (metric in metrics) {
                    table$addColumn(name=paste0(i, "[", suffixes[[metric]], "]"),
                        title=colLevels[[i]], superTitle=superTitle,
                        type=types[[metric]], format=formats[[metric]],
                        visible=visibility[[metric]])
                }
            }
        }
    }

    # The nominal expected-count total uses a legacy key distinct from its body cells.
    totalSuffixes <- suffixes
    totalSuffixes[["exp"]] <- "exp"
    for (metric in metrics[enabled])
        table$addColumn(name=paste0(".total[", totalSuffixes[[metric]], "]"),
            title=.("Total"), type=types[[metric]], format=formats[[metric]])

    keys <- if (is.null(rowVar)) c(".", ". ", "Total")
            else c(base::levels(self$data[[rowVar]]), ".total")
    values <- as.list(labels)
    names(values) <- paste0("type[", suffixes[metrics], "]")
    for (key in keys) {
        values[[rowColumn]] <- if (key == ".total" || (is.null(rowVar) && key == "Total"))
            .("Total") else key
        table$addRow(rowKey=key, values=values)
    }
}
