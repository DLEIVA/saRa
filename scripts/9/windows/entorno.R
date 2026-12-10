args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L, .Platform$OS.type == "windows",
          R.version$arch == "x86_64", identical(R.version$crt, "ucrt"))
if (args[[1L]] == "compilador") {
    compiler <- system.file("node_modules", "jamovi-compiler", "index.js", package = "jmvtools")
    node <- system.file("node.exe", package = "node")
    stopifnot(nzchar(compiler), nzchar(node))
    cat(paste(getRversion(), "\n", as.character(packageVersion("jmvtools")), "\n",
              node, "\n", compiler, "\n", sep = ""))
} else if (args[[1L]] == "integrado") {
    cat(as.character(getRversion()), "\n", sep = "")
} else {
    stop("Modo de detección desconocido")
}
