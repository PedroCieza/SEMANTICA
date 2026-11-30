.guidance_warning_for_status <- function(status) {
  matches <- list()
  find <- function(node) {
    if (!is.call(node) && !is.expression(node)) return(invisible(NULL))
    if (is.call(node) && identical(node[[1L]], as.name("if")) &&
        identical(node[[2L]], quote(search_guidance_status %in% fallback_final_statuses)))
      matches[[length(matches) + 1L]] <<- node
    for (i in seq_along(node)) if (!identical(node[[i]], quote(expr = ))) find(node[[i]])
  }
  find(body(SEMANTICA::ACO_with_ESEM))
  stopifnot(length(matches) == 1L)
  scope <- list2env(list(search_guidance_status = status, run_warnings = character(),
    fallback_final_statuses = c("semantic_fallback_no_admissible_search_esem",
      "pfa_fallback_no_admissible_search_esem", "semantic_fallback_no_admissible_archive_esem",
      "pfa_fallback_no_admissible_archive_esem")), parent = baseenv())
  eval(matches[[1L]], scope)
  scope$run_warnings
}

test_that("mixed ESEM/fallback reporting makes no unsupported chronological recovery claim", {
  # The same recorded status covers success-then-failure and failure-then-success.
  warning <- .guidance_warning_for_status("esem_guided_with_checkpoint_fallbacks")
  expect_length(warning, 1L)
  expect_match(warning, "Admissible search-time ESEM fits were found", fixed = TRUE)
  expect_match(warning, "one or more checkpoints used the configured fallback", fixed = TRUE)
  expect_false(grepl("recover|later", warning, ignore.case = TRUE))
})

test_that("uninterrupted ESEM and complete fallback retain their distinct reporting", {
  expect_identical(.guidance_warning_for_status("esem_guided"), character())
  pfa <- .guidance_warning_for_status("pfa_fallback_no_admissible_archive_esem")
  semantic <- .guidance_warning_for_status("semantic_fallback_no_admissible_search_esem")
  expect_match(pfa, "explicit PFA/semantic fallback objective", fixed = TRUE)
  expect_match(semantic, "explicit semantic fallback objective", fixed = TRUE)
  expect_false(grepl("recover", paste(pfa, semantic), ignore.case = TRUE))
})
