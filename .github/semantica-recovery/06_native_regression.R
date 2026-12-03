args <- commandArgs(TRUE)
stopifnot(length(args) >= 5L)
mode <- args[[1L]]
Sys.setenv(NOT_CRAN = "true")
root <- normalizePath(args[[2L]], winslash = "/", mustWork = TRUE)
library_path <- args[[3L]]
observation <- args[[4L]]
test_files <- args[-(1:4)]
stopifnot(all(file.exists(file.path(root, test_files))))
filters <- sub("^test-", "", tools::file_path_sans_ext(basename(test_files)))
filter <- paste0("^(", paste(filters, collapse = "|"), ")$")
if (mode == "installed") {
  library_path <- normalizePath(library_path, winslash = "/")
  .libPaths(c(library_path, .libPaths()))
  library(SEMANTICA, lib.loc = library_path)
  stopifnot(identical(normalizePath(find.package("SEMANTICA"), winslash = "/"),
    file.path(library_path, "SEMANTICA")))
  results <- testthat::test_dir(file.path(root, "tests", "testthat"),
    filter = filter, package = "SEMANTICA", load_package = "installed",
    reporter = "summary", stop_on_failure = TRUE, stop_on_warning = TRUE)
} else {
  stopifnot(mode == "source")
  results <- testthat::test_local(root, filter = filter, reporter = "summary",
    stop_on_failure = TRUE, stop_on_warning = TRUE)
}
report <- as.data.frame(results)
predicates <- list(all_files_exercised = setequal(unique(basename(report$file)), basename(test_files)),
  zero_test_failures = sum(report$failed, report$error) == 0L,
  zero_test_warnings = sum(report$warning) == 0L,
  zero_unclassified_skips = all(!report$skipped | (basename(report$file) == "test-live-pilot-reporting.R" &
    report$test == "the saved live pilot exposes the corrected alignment and penalty contract")))
stopifnot(all(unlist(predicates)))
contracts <- report[grepl("^CON-[0-9][0-9] ", report$test), ]
if ("test-reformulation-contracts.R" %in% basename(test_files))
  stopifnot(identical(sort(substr(contracts$test, 1L, 6L)), sprintf("CON-%02d", 1:10)),
    all(!contracts$skipped), all(contracts$failed == 0L & contracts$error == 0L & contracts$warning == 0L))
jsonlite::write_json(list(predicates = predicates, assertions = sum(report$passed),
  test_files = as.list(test_files), construction_contracts = contracts[c("test", "passed", "failed", "error", "warning", "skipped")]),
  observation, pretty = TRUE, auto_unbox = TRUE)
