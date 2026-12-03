args <- commandArgs(TRUE)
lib <- normalizePath(args[[1L]], winslash = "/", mustWork = TRUE)
library(SEMANTICA, lib.loc = lib)
stopifnot(identical(normalizePath(find.package("SEMANTICA"), winslash = "/"),
  file.path(lib, "SEMANTICA")),
  identical(as.character(packageVersion("SEMANTICA")), "0.2.1"))
exports <- sort(getNamespaceExports("SEMANTICA"), method = "radix")
stopifnot(length(exports) == 134L)
writeLines(exports, args[[2L]], useBytes = TRUE)
