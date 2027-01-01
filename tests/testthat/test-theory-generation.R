test_that("G01/G02/G03/G05: native requests carry the registered instructions and preserve underfill", {
  f <- fixture_theory_bank()
  spec <- .tg_validate_theory_spec(f$spec)
  binding <- .tg_build_theory_binding(spec, f$factors, f$protocol_id)
  requests <- character()
  local_mocked_bindings(.call_chat = function(session, messages, ...) {
    requests <<- c(requests, messages[[1L]]$content)
    "1. I ask for emotional reassurance when I feel distressed."
  }, .package = "SEMANTICA")
  mock <- structure(list(backend = "ollama", protocol = "ollama", chat_model = "mock"),
    class = "semantica_session")
  result <- .tg_generate_candidates(binding, mock, "Synthetic", "Synthetic wording control",
    "fixture-request", 1L)
  expect_length(requests, 2L)
  expected <- c("BEHAVIORAL INDICATOR", "RESPONSE-PROCESS HYPOTHESIS", "REQUIRED CONTENT",
    "EXCLUDED CONTENT", "PERMISSIBLE VARIATION", "RIVAL EXPLANATIONS",
    "POTENTIAL NUISANCE FEATURES", "SCORING DIRECTION", "ITEM-FAMILY INSTRUCTION")
  positions <- vapply(expected, function(s) regexpr(s, requests[1L], fixed = TRUE)[[1L]], 0L)
  expect_true(all(positions > 0L))
  expect_false(is.unsorted(positions, strictly = TRUE))
  expect_true(grepl("Emotional versus technical assistance", requests[1L], fixed = TRUE))
  expect_true(grepl("untested", requests[1L], fixed = TRUE))
  expect_identical(result$candidates$requested_indicator_id, c("I01", "I02"))
  expect_identical(result$candidates$slot_id, c("S01", "S02"))
  expect_false("content_status" %in% names(result$candidates))
  expect_identical(result$slot_results$status, rep("incomplete", 2L))
  expect_identical(result$slot_results$n_generated, c(1L, 1L))
  expect_identical(result$native_generation$items$item_text, result$candidates$item_text)
  expect_identical(result$candidates$review_key, result$review_packet$review_key)
  ordinary <- .redesign_spec(f$factors, .tg_build_native_slots(spec), spec$population,
    spec$language, spec$response_format)
  .redesign_generate(ordinary, mock, "Synthetic", "Synthetic wording control",
    "legacy-request", 1L, arm = "indicator", slot_ids = "S01")
  expect_length(requests, 3L)
  expect_true(grepl("Express emotional reassurance seeking.", requests[3L], fixed = TRUE))
  expect_false(grepl("RESPONSE-PROCESS HYPOTHESIS", requests[3L], fixed = TRUE))
})

test_that("G04: invalid theory or declared generation metadata fails before requests", {
  f <- fixture_theory_bank()
  calls <- 0L
  local_mocked_bindings(.call_chat = function(...) {
    calls <<- calls + 1L
    stop("provider should be unreachable")
  }, .package = "SEMANTICA")
  f$spec$item_families[[1L]]$instruction <- ""
  expect_error(.tg_validate_theory_spec(f$spec), "instruction")
  expect_identical(calls, 0L)
})
