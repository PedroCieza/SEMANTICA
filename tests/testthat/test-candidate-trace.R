test_that("candidate tracing is opt-in, canonical and preserves RNG", {
  withr::local_preserve_seed()
  directory <- withr::local_tempdir()
  withr::local_options(SEMANTICA.candidate_trace_dir = NULL)
  set.seed(190); before <- .Random.seed
  v <- c(z = 1L, a = 1L, m = 0L)
  .semantica_trace_candidates("constructed", list(v))
  expect_length(list.files(directory), 0L)
  options(SEMANTICA.candidate_trace_dir = directory)
  .semantica_trace_candidates("constructed", list(v))
  .semantica_trace_candidates("proposal_scored", list(v), list(score = .4))
  expect_identical(.Random.seed, before)
  rows <- lapply(readLines(list.files(directory, full.names = TRUE)), jsonlite::fromJSON)
  expect_identical(rows[[1]]$form_key, "a|z")
  expect_identical(rows[[1]]$position_key, "1-2")
  expect_equal(rows[[2]]$score, .4)
})

test_that("trace I/O failure is observable without aborting selection", {
  path <- withr::local_tempfile(); writeLines("occupied", path)
  withr::local_options(SEMANTICA.candidate_trace_dir = path)
  expect_warning(.semantica_trace_candidates("constructed", list(c(a = 1L))),
    "Candidate trace unavailable", fixed = TRUE)
})
