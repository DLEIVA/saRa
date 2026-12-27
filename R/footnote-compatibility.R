# Compatibility workaround for jamovi issue #1926.
# Reproduced with jmvcore 28.3 and bundled 2.7.12.
# Remove only after supported runtimes invalidate table footnote caches.
# Keep the existing result replacement mechanism isolated here.
.saraReplaceFootnoteTable <- function(self, fresh, previous=NULL) {
    fresh$setTitle(self$translate(fresh$title))
    if (!is.null(previous)) {
        for (note in previous$notes)
            if (!note$init)
                fresh$setNote(note$key, note$note, init=FALSE)
    }
    self$results$add(fresh)
    fresh
}
