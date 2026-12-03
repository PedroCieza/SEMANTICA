args <- commandArgs(TRUE)
stopifnot(length(args) == 6L)
mode <- args[[1L]]
root <- args[[2L]]
library_path <- args[[3L]]
report <- args[[4L]]
observations <- args[[5L]]
runner <- args[[6L]]
stopifnot(!file.exists(observations))
Sys.setenv(SEMANTICA_REFORMULATION_RECOVERY_OBSERVATIONS = observations)
tryCatch({
  status <- system2(file.path(R.home("bin"), "Rscript.exe"),
    shQuote(c("--vanilla", runner, mode, root, library_path, paste0(report, ".tests"),
              "tests/testthat/test-reformulation-public-restart.R")))
  stopifnot(status == 0L)
}, finally = Sys.unsetenv("SEMANTICA_REFORMULATION_RECOVERY_OBSERVATIONS"))
cases <- read.csv(observations, stringsAsFactors = FALSE)
stopifnot(identical(sort(cases$case), sprintf("REC-%02d", 1:10)))
predicates <- list(all_recovery_cases_passed = all(cases$passed),
  zero_duplicate_committed_requests = all(cases$duplicate_committed_requests == 0L),
  zero_unexpected_provider_calls = all(cases$unexpected_provider_calls == 0L),
  zero_unresolved_reservation_cost_loss = all(cases$unresolved_reservation_cost_loss == 0L))
stopifnot(all(unlist(predicates)))
jsonlite::write_json(list(predicates = predicates, cases = cases), report,
  auto_unbox = TRUE, pretty = TRUE)
