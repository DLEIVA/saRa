# Regression tests for non-destructive initialization
# and selective updates of frequency tables.

.frequencyUpdateFixture <- function(
    data,
    vars=names(data),
    cumulative=FALSE,
    odds=FALSE,
    numericValues=FALSE,
    owner=list(options=jmvcore::Options$new())
) {

    registry <- new.env(parent=emptyenv())

    add <- function(var) {
        registry[[var]] <- jmvcore::Table$new(
            options=jmvcore::Options$new(),
            name=var,
            rows=0
        )
    }

    for (var in vars)
        add(var)

    tables <- list(
        get=function(key) registry[[key]]
    )

    initialize <- function(data, vars=names(data)) {
        .saraInitFrequencyTables(
            tables, data, vars,
            cumulative=cumulative,
            odds=odds,
            numericValues=numericValues,
            self=owner
        )
    }

    populate <- function(data, vars=names(data)) {
        .saraPopulateFrequencyTables(
            tables, data, vars,
            cumulative=cumulative,
            odds=odds,
            numericValues=numericValues,
            self=owner
        )
    }

    update <- function(data, vars=names(data)) {
        initialize(data, vars)
        populate(data, vars)
    }

    update(data, vars)

    list(
        registry=registry,
        add=add,
        initialize=initialize,
        populate=populate,
        update=update
    )
}

.frequencyUpdateValues <- function(table) {
    values <- table$asDF
    rownames(values) <- NULL
    values
}

.frequencyUpdateSnapshot <- function(table) {
    list(
        values=.frequencyUpdateValues(table),
        columns=table$columns,
        cells=table$getRows(),
        keys=table$rowKeys,
        notes=table$notes,
        rows=table$rowCount
    )
}


test_that("Repeated frequency initialization is non-destructive", {

    cases <- list(
        list(
            x=c(1,1,2,3,NA_real_),
            cumulative=TRUE,
            odds=FALSE,
            numericValues=TRUE
        ),
        list(
            x=ordered(
                c("Low","High","Low",NA),
                levels=c("Low","Medium","High")
            ),
            cumulative=TRUE,
            odds=FALSE,
            numericValues=FALSE
        ),
        list(
            x=factor(
                c("A","A",NA),
                levels=c("A","B")
            ),
            cumulative=FALSE,
            odds=TRUE,
            numericValues=FALSE
        )
    )

    for (case in cases) {

        data <- data.frame(X=case$x)

        fixture <- .frequencyUpdateFixture(
            data,
            cumulative=case$cumulative,
            odds=case$odds,
            numericValues=case$numericValues
        )

        table <- fixture$registry[["X"]]

        before <- .frequencyUpdateSnapshot(table)

        fixture$initialize(data)

        expect_identical(
            .frequencyUpdateSnapshot(table),
            before
        )
    }
})


test_that("Identical frequency results preserve existing objects", {

    data <- data.frame(
        X=c(1,1,2,3,3,NA_real_)
    )

    fixture <- .frequencyUpdateFixture(
        data,
        cumulative=TRUE,
        numericValues=TRUE
    )

    table <- fixture$registry[["X"]]

    before <- .frequencyUpdateSnapshot(table)

    fixture$update(data)

    expect_identical(
        .frequencyUpdateSnapshot(table),
        before
    )

    # Observation order does not affect the table.

    fixture$update(
        data[c(6,5,4,3,2,1),,drop=FALSE]
    )

    expect_identical(
        .frequencyUpdateSnapshot(table),
        before
    )
})


test_that("Changed frequencies update existing cells correctly", {

    data <- data.frame(
        X=c(1,1,2,3,3,NA_real_)
    )

    fixture <- .frequencyUpdateFixture(
        data,
        cumulative=TRUE,
        numericValues=TRUE
    )

    table <- fixture$registry[["X"]]

    before <- .frequencyUpdateSnapshot(table)

    updated <- data.frame(
        X=c(1,2,2,3,3,NA_real_)
    )

    fixture$update(updated)

    after <- .frequencyUpdateSnapshot(table)

    expect_identical(
        after$values$counts,
        c(1L,2L,2L,1L)
    )

    expect_equal(
        after$values$cumcounts,
        c(1,3,5,NA_real_)
    )

    expect_equal(
        after$values$pc,
        c(.2,.4,.4,NA_real_)
    )

    expect_equal(
        after$values$cumpc,
        c(.2,.6,1,NA_real_)
    )

    expect_identical(after$columns,before$columns)
    expect_identical(after$cells,before$cells)
    expect_identical(after$keys,before$keys)
    expect_identical(after$notes,before$notes)
})


test_that("Structural changes rebuild only the frequency rows", {

    data <- data.frame(
        X=c(1,1,2,3,NA_real_)
    )

    fixture <- .frequencyUpdateFixture(
        data,
        cumulative=TRUE,
        numericValues=TRUE
    )

    table <- fixture$registry[["X"]]

    before <- .frequencyUpdateSnapshot(table)

    transitions <- list(
        c(1,2,3,4,NA_real_),
        c(1,3,4,NA_real_),
        c(2,3,5,NA_real_),
        rep(NA_real_,5),
        numeric(),
        data$X
    )

    for (x in transitions) {

        previous <- .frequencyUpdateSnapshot(table)

        updated <- data.frame(X=x)

        fixture$update(updated)

        actual <- .frequencyUpdateValues(table)

        fresh <- .frequencyUpdateFixture(
            updated,
            cumulative=TRUE,
            numericValues=TRUE
        )

        expect_identical(
            actual,
            .frequencyUpdateValues(
                fresh$registry[["X"]]
            )
        )

        expect_identical(
            table$columns,
            before$columns
        )

        expect_identical(
            table$notes,
            before$notes
        )

        expect_equal(
            sum(actual$counts),
            length(x)
        )

        if (!identical(
            previous$values$levels,
            actual$levels
        )) {
            expect_false(
                identical(
                    previous$cells,
                    table$getRows()
                )
            )
        }
    }

    expect_identical(
        .frequencyUpdateValues(table),
        before$values
    )
})


test_that("Nominal updates retain unused levels and infinite odds", {

    data <- data.frame(
        X=factor(
            c("A","B","A",NA),
            levels=c("A","B","C")
        )
    )

    fixture <- .frequencyUpdateFixture(
        data,
        odds=TRUE
    )

    table <- fixture$registry[["X"]]

    before <- .frequencyUpdateSnapshot(table)

    updated <- data.frame(
        X=factor(
            c("A","A","A",NA),
            levels=c("A","B","C")
        )
    )

    fixture$update(updated)

    actual <- .frequencyUpdateValues(table)

    expect_identical(
        actual$levels,
        c("A","B","C","Missing")
    )

    expect_identical(
        actual$counts,
        c(3L,0L,0L,1L)
    )

    expect_equal(
        actual$odds,
        c(Inf,0,0,NA_real_)
    )

    expect_identical(
        table$getRows(),
        before$cells
    )

    updated$X[] <- NA

    fixture$update(updated)

    actual <- .frequencyUpdateValues(table)

    expect_identical(
        actual$counts,
        c(0L,0L,0L,4L)
    )

    expect_true(all(is.na(actual$pc)))
    expect_true(all(is.na(actual$odds)))

    expect_identical(
        table$getRows(),
        before$cells
    )
})


test_that("Ordinal frequencies follow updated category ordering", {

    data <- data.frame(
        X=ordered(
            c("Low","Low","High",NA),
            levels=c("Low","Medium","High")
        )
    )

    fixture <- .frequencyUpdateFixture(
        data,
        cumulative=TRUE
    )

    table <- fixture$registry[["X"]]

    before <- .frequencyUpdateSnapshot(table)

    updated <- data.frame(
        X=ordered(
            c("Low","Low","High",NA),
            levels=c("High","Medium","Low")
        )
    )

    fixture$update(updated)

    actual <- .frequencyUpdateValues(table)

    expect_identical(
        actual$levels,
        c("High","Medium","Low","Missing")
    )

    expect_identical(
        actual$counts,
        c(1L,0L,2L,1L)
    )

    expect_equal(
        actual$cumcounts,
        c(1,1,3,NA_real_)
    )

    expect_equal(
        actual$cumpc,
        c(1/3,1/3,1,NA_real_)
    )

    expect_identical(
        table$columns,
        before$columns
    )

    expect_false(
        identical(
            table$getRows(),
            before$cells
        )
    )
})


test_that("Numeric updates retain distinct high-precision values", {

    x <- c(
        1,1+1e-14,1+2e-14,NA_real_
    )

    data <- data.frame(X=x)

    fixture <- .frequencyUpdateFixture(
        data,
        cumulative=TRUE,
        numericValues=TRUE
    )

    table <- fixture$registry[["X"]]

    actual <- .frequencyUpdateValues(table)

    expect_equal(table$rowCount,4)

    expect_equal(
        length(unique(head(actual$levels,-1))),
        3
    )

    expect_identical(
        actual$counts,
        rep(1L,4)
    )

    before <- .frequencyUpdateSnapshot(table)

    fixture$update(
        data.frame(X=rev(x))
    )

    expect_identical(
        .frequencyUpdateSnapshot(table),
        before
    )
})


test_that("Locale updates preserve original category labels and values", {

    locale <- new.env()
    locale$lang <- "en"

    dictionaries <- list(
        es=c(
            Missing="Perdidos",
            Levels="Niveles",
            Counts="Frecuencias"
        ),
        ca=c(
            Missing="Perduts",
            Levels="Nivells",
            Counts="Freqüències"
        )
    )

    note_key <- paste0(
        "Percentages and odds use non-missing observations. ",
        "Odds are infinite when all valid observations ",
        "belong to one category."
    )

    dictionaries$es[note_key] <- "Nota en castellano."
    dictionaries$ca[note_key] <- "Nota en català."

    translate <- function(text,n=1) {

        if (locale$lang=="en")
            return(text)

        dictionary <- dictionaries[[locale$lang]]

        if (text %in% names(dictionary))
            return(unname(dictionary[text]))

        text
    }

    owner <- list(
        options=list(translate=translate)
    )

    data <- data.frame(
        X=factor(
            c("Missing","A","A",NA),
            levels=c("Missing","A","B")
        )
    )

    fixture <- .frequencyUpdateFixture(
        data,
        odds=TRUE,
        owner=owner
    )

    table <- fixture$registry[["X"]]

    before <- .frequencyUpdateSnapshot(table)

    for (lang in c("es","ca","en","en")) {

        locale$lang <- lang

        fixture$update(data)

        actual <- .frequencyUpdateValues(table)

        expect_identical(
            head(actual$levels,-1),
            c("Missing","A","B")
        )

        expect_identical(
            tail(actual$levels,1),
            translate("Missing")
        )

        expect_identical(
            table$getColumn("levels")$title,
            translate("Levels")
        )

        expect_identical(
            table$getColumn("counts")$title,
            translate("Counts")
        )

        expect_identical(
            table$notes[["valid"]]$note,
            translate(note_key)
        )

        expect_identical(
            actual[-1],
            before$values[-1]
        )

        expect_identical(
            table$columns,
            before$columns
        )

        expect_identical(
            table$rowKeys,
            before$keys
        )

        current <- .frequencyUpdateSnapshot(table)

        fixture$update(data)

        expect_identical(
            .frequencyUpdateSnapshot(table),
            current
        )
    }
})


test_that("Frequency updates remain independent across variables", {

    data <- data.frame(
        X=c(1,1,2,3,NA_real_),
        Y=c(10,20,20,30,NA_real_),
        Z=c(-2,-1,0,1,NA_real_),
        W=c(5,5,6,6,NA_real_)
    )

    fixture <- .frequencyUpdateFixture(
        data,
        vars=c("X","Y","Z"),
        cumulative=TRUE,
        numericValues=TRUE
    )

    registry <- fixture$registry

    before_X <- .frequencyUpdateSnapshot(registry[["X"]])
    before_Y <- .frequencyUpdateSnapshot(registry[["Y"]])
    before_Z <- .frequencyUpdateSnapshot(registry[["Z"]])

    data$X <- c(1,2,2,3,NA_real_)

    fixture$update(data,c("X","Y","Z"))

    expect_identical(
        .frequencyUpdateValues(registry[["X"]])$counts,
        c(1L,2L,1L,1L)
    )

    expect_identical(
        registry[["X"]]$getRows(),
        before_X$cells
    )

    expect_identical(
        .frequencyUpdateSnapshot(registry[["Y"]]),
        before_Y
    )

    expect_identical(
        .frequencyUpdateSnapshot(registry[["Z"]]),
        before_Z
    )

    current_X <- .frequencyUpdateSnapshot(registry[["X"]])

    data$Y <- c(10,20,40,50,NA_real_)

    fixture$update(data,c("Z","Y","X"))

    expect_identical(
        .frequencyUpdateValues(registry[["Y"]])$levels,
        c("10","20","40","50","Missing")
    )

    expect_false(
        identical(
            registry[["Y"]]$getRows(),
            before_Y$cells
        )
    )

    expect_identical(
        .frequencyUpdateSnapshot(registry[["X"]]),
        current_X
    )

    expect_identical(
        .frequencyUpdateSnapshot(registry[["Z"]]),
        before_Z
    )

    # Simulate adding and removing selected array items.

    current_Y <- .frequencyUpdateSnapshot(registry[["Y"]])

    fixture$update(data,c("X","Z"))

    expect_identical(
        .frequencyUpdateSnapshot(registry[["Y"]]),
        current_Y
    )

    rm(list="Y",envir=registry)

    fixture$add("W")

    fixture$update(data,c("X","Z","W"))

    expect_identical(
        .frequencyUpdateValues(registry[["W"]])$counts,
        c(2L,2L,1L)
    )

    expect_identical(
        .frequencyUpdateSnapshot(registry[["X"]]),
        current_X
    )

    expect_identical(
        .frequencyUpdateSnapshot(registry[["Z"]]),
        before_Z
    )

    fixture$add("Y")

    fixture$update(data,c("X","Y","Z","W"))

    expect_identical(
        .frequencyUpdateValues(registry[["Y"]]),
        current_Y$values
    )
})
