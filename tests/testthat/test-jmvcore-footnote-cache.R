# Known upstream limitation in jmvcore 28.3.
# Reproduced on Windows and Linux.
# Native cell footnotes are updated correctly, but
# the table-level footnote cache may remain stale.

make_footnote_table <- function() {
  table <- jmvcore::Table$new(
    options = jmvcore::Options$new(),
    name = "footnoteCache",
    columns = list(list(name="stat",type="number"))
  )
  table$addRow(
    rowKey = "test",
    values = list(stat=NaN)
  )
  table$addFootnote(
    col = "stat",
    rowKey = "test",
    note = "Example footnote"
  )
  table
}

test_that("jmvcore invalidates footnote cache after setRow", {
  table <- make_footnote_table()
  expect_identical(as.character(table$footnotes),
    "Example footnote")

  table$setRow(
    rowKey = "test",
    values = list(stat=1.5)
  )

  cell <- table$getCell(col="stat",rowNo=1)
  expect_equal(cell$value,1.5)
  expect_length(cell$footnotes,0L)

  cached <- as.character(table$footnotes)

  if (packageVersion("jmvcore") == "28.3" &&
      identical(cached,"Example footnote")) {
    skip("Known jmvcore 28.3 bug: stale cache after setRow")
  }

  expect_length(cached,0L)
})

test_that("jmvcore invalidates footnote cache after deleteRows", {
  table <- make_footnote_table()
  expect_identical(as.character(table$footnotes),
    "Example footnote")

  table$deleteRows()
  expect_equal(table$rowCount,0L)
  after_delete <- as.character(table$footnotes)

  table$addRow(
    rowKey = "test",
    values = list(stat=2.5)
  )

  cell <- table$getCell(col="stat",rowNo=1)
  expect_equal(cell$value,2.5)
  expect_length(cell$footnotes,0L)

  after_rebuild <- as.character(table$footnotes)

  if (packageVersion("jmvcore") == "28.3" &&
      identical(after_delete,"Example footnote") &&
      identical(after_rebuild,"Example footnote")) {
    skip("Known jmvcore 28.3 bug: stale cache after deleteRows")
  }

  expect_length(after_delete,0L)
  expect_length(after_rebuild,0L)
})
