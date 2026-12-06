.saraWrapPlotMessage <- function(message, size, fraction=.9, family="", face="plain",
                                 fallback=Inf) {
  if (!length(message) || !nzchar(message)) return(message)
  paragraphs <- strsplit(message, "\n", fixed=TRUE)[[1]]
  if (grDevices::dev.cur() == 1L) {
    if (!is.finite(fallback)) return(message)
    lines <- lapply(paragraphs, function(line)
      if (nzchar(line)) strwrap(line, width=fallback) else "")
    return(paste(unlist(lines), collapse="\n"))
  }
  width <- grDevices::dev.size("in")[1] * fraction
  style <- grid::gpar(fontsize=size, fontfamily=family, fontface=face)
  fits <- function(line) grid::convertWidth(
    grid::grobWidth(grid::textGrob(line, gp=style)), "in", valueOnly=TRUE) <= width
  wrap <- function(paragraph) {
    if (fits(paragraph)) return(paragraph)
    words <- strsplit(paragraph, "[[:blank:]]+")[[1]]
    lines <- character()
    line <- words[1]
    for (word in words[-1]) {
      candidate <- paste(line, word)
      if (fits(candidate)) {
        line <- candidate
      } else {
        lines <- c(lines, line)
        line <- word
      }
    }
    c(lines, line)
  }
  paste(unlist(lapply(paragraphs, wrap)), collapse="\n")
}

.saraPlotCaption <- function(plot, caption, fallback=Inf) {
  if (!length(caption) || !nzchar(caption)) return(plot)
  style <- ggplot2::calc_element("plot.caption", ggplot2::theme_get() + plot$theme)
  if (inherits(style, "element_blank")) return(plot)
  caption <- .saraWrapPlotMessage(caption, style$size, family=style$family,
    face=style$face, fallback=fallback)
  plot + ggplot2::labs(caption=caption) +
    ggplot2::theme(
      plot.caption.position="plot",
      plot.caption=ggplot2::element_text(hjust=0))
}
