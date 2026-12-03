test_that("undefined ordinal indices have notes and recover after data edits", {
  indices <- c("gammaGK", "tauKa", "tauKb", "tauKc", "dSommerR",
    "dSommerC", "dSommerS", "eWilson")
  columns <- lapply(indices, function(x)
    list(name=paste0("v[", x, "]"), type="number"))
  table <- jmvcore::Table$new(options=jmvcore::Options$new(),
    name="asocind", columns=columns)
  table$addRow(rowKey=1, values=list())
  opts <- c(list(rows="Y", cols="X", translate=function(text,n=1) text), setNames(as.list(rep(TRUE, 8)), indices))
  context <- new.env(parent=asNamespace("saRa"))
  unused <- list(setRow=function(...) invisible(NULL))
  context$self <- list(options=opts,
    results=list(asocind=table, freqs=unused, desc=unused),
    data=data.frame(X=ordered(c(1,1,1,2,2,3)), Y=ordered(rep(0,6))))
  run <- getFromNamespace("bivordClass", "saRa")$private_methods$.run
  environment(run) <- context
  cell <- function(index) table$getCell(col=paste0("v[",index,"]"), rowNo=1)
  notes <- function() as.character(table$footnotes)
  expect_error(run(), NA)
  undefined <- c("gammaGK", "tauKb", "tauKc", "dSommerC")
  for (index in indices) {
    if (index %in% undefined) {
      expect_true(is.nan(cell(index)$value))
      expect_length(cell(index)$footnotes, 1L)
    } else {
      expect_equal(cell(index)$value, 0)
      expect_length(cell(index)$footnotes, 0L)
    }
  }
  expect_length(notes(), 1L)
  expect_match(notes(), "denominator is zero")

  # Swapping the axes swaps the undefined directional Somers index.
  context$self$options$rows <- "X"
  context$self$options$cols <- "Y"
  expect_error(run(), NA)
  expect_true(is.nan(cell("dSommerR")$value))
  expect_match(cell("dSommerR")$footnotes, "denominator is zero")
  expect_equal(cell("dSommerC")$value, 0)
  expect_length(cell("dSommerC")$footnotes, 0L)

  context$self$data$Y <- ordered(c(1,1,2,2,3,3))
  expect_error(run(), NA)
  expect_length(notes(), 0L)
  for (index in indices) {
    expect_true(is.finite(cell(index)$value))
    expect_length(cell(index)$footnotes, 0L)
  }

  # One complete pair leaves every denominator zero.
  context$self$data <- data.frame(X=ordered(1), Y=ordered(1))
  expect_error(run(), NA)
  expect_length(notes(), 1L)
  expect_match(notes(), "two complete observations")
  for (index in indices) {
    expect_true(is.nan(cell(index)$value))
    expect_length(cell(index)$footnotes, 1L)
  }

  for (index in indices) context$self$options[[index]] <- FALSE
  expect_error(run(), NA)

  # All cell footnotes must disappear.
  # Table-level cache invalidation is tested separately.
  for (index in indices) {
    expect_length(cell(index)$footnotes,0L)
  }
})

test_that("ordinal pairs and indices retain precision with missing pairs and unused levels", {
  data <- data.frame(
    X=ordered(c(1,1,1,2,2,3,NA), levels=1:4),
    Y=ordered(c(1,1,2,1,2,3,2), levels=1:5))
  expected <- c(gammaGK=3/4, tauKa=2/5, tauKb=6/11, tauKc=4/9,
    dSommerR=6/11, dSommerC=6/11, dSommerS=6/11, eWilson=3/7)
  result <- do.call(saRa::bivord, c(
    list(data=data, rows="X", cols="Y"),
    setNames(as.list(rep(TRUE, length(expected))), names(expected))))

  expect_identical(result$desc$asDF$names,
    c("Concordant pairs", "Discordant pairs", "Ties in X", "Ties in Y", "Ties in X and Y"))
  expect_identical(result$desc$asDF$values, c(7, 1, 4, 4, 1))
  columns <- paste0("v[", names(expected), "]")
  for (i in seq_along(columns)) {
    cell <- result$asocind$getCell(rowNo=1, col=columns[i])
    expect_identical(cell$value, unname(expected[i]))
    expect_length(cell$footnotes, 0L)
  }
})
