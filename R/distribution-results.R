# Keep the native analysis error and its condition, while hiding result slots
# that would otherwise reserve space for stale tables and images.
.saraDistributionInputs <- function(results, expr) {
  withCallingHandlers(expr, error=function(error) {
    for (item in results$items)
      item$setVisible(FALSE)
  })
}

.saraRestoreDistributionResults <- function(results, info, visible) {
  if (results$get(info)$visible) return()
  results$get(info)$setVisible(TRUE)
  for (id in names(visible))
    results$get(id)$setVisible(visible[[id]])
  results$setStatus("none")
}
