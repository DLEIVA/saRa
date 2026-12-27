
make_compat_table <- function() {
    jmvcore::Table$new(
        options=jmvcore::Options$new(),
        name="compatibility",
        title="Original title",
        columns=list(list(name="stat",type="number"))
    )
}

make_compat_owner <- function() {
    owner <- new.env(parent=emptyenv())
    owner$registered <- NULL
    owner$translations <- character()

    owner$translate <- function(title) {
        owner$translations <- c(owner$translations,title)
        paste0("Translated: ",title)
    }

    owner$results <- list(
        add=function(table) {
            owner$registered <- table
            invisible(NULL)
        }
    )

    owner
}

test_that("footnote compatibility preserves replacement contract", {

    owner <- make_compat_owner()
    previous <- make_compat_table()
    fresh <- make_compat_table()

    previous$setNote(
        "dynamic",
        "Dynamic note",
        init=FALSE
    )

    previous$setNote(
        "initial",
        "Old initial note",
        init=TRUE
    )

    previous$addRow(
        rowKey="test",
        values=list(stat=NaN)
    )

    previous$addFootnote(
        rowKey="test",
        col="stat",
        note="Obsolete footnote"
    )

    expect_identical(
        as.character(previous$footnotes),
        "Obsolete footnote"
    )

    fresh$setVisible(FALSE)

    result <- saRa:::.saraReplaceFootnoteTable(
        owner,fresh,previous
    )

    # C01 and C02
    expect_identical(result,fresh)
    expect_identical(owner$registered,fresh)

    # C03
    expect_identical(
        result$title,
        "Translated: Original title"
    )

    expect_identical(
        owner$translations,
        "Original title"
    )

    notes <- result$notes

    keys <- vapply(
        notes,
        function(note) note$key,
        character(1)
    )

    # C04
    expect_true("dynamic" %in% keys)

    dynamic <- notes[[match("dynamic",keys)]]

    expect_identical(dynamic$note,"Dynamic note")
    expect_false(dynamic$init)

    # C05
    expect_false("initial" %in% keys)

    # C06
    expect_length(result$footnotes,0L)
    expect_equal(result$rowCount,0L)

    # C07
    expect_identical(
        as.character(previous$footnotes),
        "Obsolete footnote"
    )

    expect_equal(previous$rowCount,1L)

    expect_identical(
        previous$title,
        "Original title"
    )

    # C09
    expect_false(result$visible)
})

test_that("footnote compatibility supports replacement without previous table", {

    owner <- make_compat_owner()
    fresh <- make_compat_table()

    fresh$setVisible(TRUE)

    # C08
    result <- saRa:::.saraReplaceFootnoteTable(
        owner,fresh
    )

    expect_identical(result,fresh)
    expect_identical(owner$registered,fresh)

    expect_identical(
        result$title,
        "Translated: Original title"
    )

    expect_length(result$footnotes,0L)
    expect_true(result$visible)
})

test_that("successive table replacements do not accumulate obsolete footnotes", {

    owner <- make_compat_owner()
    previous <- make_compat_table()

    previous$setNote(
        "dynamic",
        "Persistent note",
        init=FALSE
    )

    # C10
    for (i in seq_len(3L)) {

        previous$addRow(
            rowKey="test",
            values=list(stat=NaN)
        )

        previous$addFootnote(
            rowKey="test",
            col="stat",
            note=paste("Obsolete",i)
        )

        expect_length(previous$footnotes,1L)

        fresh <- make_compat_table()

        result <- saRa:::.saraReplaceFootnoteTable(
            owner,fresh,previous
        )

        expect_identical(owner$registered,fresh)
        expect_length(result$footnotes,0L)
        expect_equal(result$rowCount,0L)

        notes <- result$notes

        keys <- vapply(
            notes,
            function(note) note$key,
            character(1)
        )

        expect_equal(sum(keys=="dynamic"),1L)

        expect_identical(
            notes[[match("dynamic",keys)]]$note,
            "Persistent note"
        )

        previous <- result
    }
})

