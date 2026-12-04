args <- commandArgs(TRUE)
stopifnot(length(args) == 2L)
out <- args[[1L]]
description <- read.dcf(args[[2L]])
platform <- c(version = as.character(getRversion()), platform = R.version$platform,
  arch = R.version$arch, pkg_type = .Platform$pkgType, os = Sys.info()[["sysname"]],
  machine = Sys.info()[["machine"]], crt = R.version$crt)
stopifnot(platform[["version"]] == "4.5.3", platform[["platform"]] == "x86_64-w64-mingw32",
  platform[["pkg_type"]] == "win.binary", platform[["os"]] == "Windows")
write.table(data.frame(key = names(platform), value = unname(platform)),
  file.path(out, "binary-runtime.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)
inventory <- utils::installed.packages(noCache = TRUE)
inventory <- inventory[!duplicated(inventory[, "Package"]), , drop = FALSE]
required <- trimws(strsplit(gsub("\\s*\\([^)]*\\)", "", description[1L, "Imports"]), ",")[[1L]])
required <- unique(c(required, "callr", "testthat", "withr"))
stopifnot(all(required %in% inventory[, "Package"]),
  utils::packageVersion("parallelly") >= "1.37.0",
  utils::packageVersion("httr2") >= "1.0.0",
  utils::packageVersion("testthat") >= "3.0.0")
selected <- inventory[order(inventory[, "Package"]), c("Package", "Version", "Built", "LibPath"), drop = FALSE]
write.table(selected, file.path(out, "binary-dependencies.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)
