test_that("C06: independent synthetic grades outrank label cosine and requested assignments", {
  f <- fixture_c06()
  result <- c06_evaluate(f)
  expect_true(c06_grades_agree(f, result))
  receipt <- Sys.getenv("SEMANTICA_THEORY_C06_RECEIPT")
  if (nzchar(receipt)) utils::write.csv(result, receipt, row.names = FALSE)
  status <- attr(result, "candidate_status")
  expect_identical(status$adjudicated_indicator_id[1:3], c("I01", "I01", "I02"))
  expect_identical(status$requested_indicator_id[3L], "I01")
  expect_true(all(status$evidence_source_type[status$assessment_available] == "synthetic_fixture"))
  expect_true(all(status$review_role[status$assessment_available] == "evaluation"))
  expect_identical(status$content_status[!status$assessment_available], rep("unreviewed", 6L))
  expect_true(all(is.na(status$adjudicated_indicator_id[!status$assessment_available])))
  for (i in seq_along(f$batches)) {
    f$batches[[i]]$construct_name_cosine <- 1 - f$batches[[i]]$construct_name_cosine
  }
  expect_identical(c06_evaluate(f), result)
})

test_that("C06: stale, missing, and ineligible evidence leave assessment unavailable", {
  f <- fixture_c06()
  result <- c06_evaluate(f)
  status <- attr(result, "candidate_status")
  stale <- f$ledger$item_id[c(6L, 12L, 15L)]
  expect_true(all(stale %in% status$item_id[!status$assessment_available]))
  f$ledger <- f$ledger[c(1L, 6L), ]
  f$ledger$review_role[1L] <- "selection"
  only_stale <- c06_evaluate(f)
  expect_identical(only_stale$assessment_availability, rep("unavailable", 3L))
  expect_identical(only_stale$supported_items, rep(0L, 3L))
  expect_identical(only_stale$conflicts, rep(0L, 3L))
  f$ledger <- fixture_c06()$ledger[1L, ]
  f$ledger$evidence_source_type <- "model"
  expect_identical(c06_evaluate(f), only_stale)
  f$ledger <- f$ledger[FALSE, ]
  expect_identical(c06_evaluate(f), only_stale)
})

test_that("C06: evaluation-only judgments are isolated from the native selection policy", {
  f <- fixture_c06()
  batch <- f$batches[[1L]]
  binding <- batch$theory_binding
  registry <- batch$candidates
  evaluation <- f$ledger[f$ledger$item_id %in% registry$item_id, ]
  checked <- .tg_validate_content_evidence(evaluation, registry, binding)
  absent <- .tg_validate_content_evidence(evaluation[FALSE, ], registry, binding)
  expect_true(any(checked$applicability$applicable))
  expect_identical(.tg_native_ratings(checked), .tg_native_ratings(absent))
  pool <- function(evidence) .tg_freeze_content_pool(binding, registry, evidence,
    attr(registry, "generation_id"))$native_content_pool
  expect_identical(pool(checked), pool(absent))
  spec <- list(selected_counts = c(SyntheticDomain = 2L, OtherDomain = 1L),
    blueprint_id = binding$blueprint_id, prepared_id = NULL)
  policy <- function(evidence) .semantica_content_policy(spec, pool(evidence))
  expect_identical(policy(checked), policy(absent))
})

test_that("C06: native generation requests carry only the registered label replacements", {
  f <- fixture_c06()
  label <- "Social Reserve"
  neutral <- "T01"
  transform <- function(text) {
    start <- regexpr(label, text, fixed = TRUE)[[1L]]
    f$runner$tg_ablation_prompt_pair(text,
      data.frame(start = start, end = start + nchar(label) - 1L, label = label), neutral)
  }
  name <- transform(label)
  description <- transform(paste("Synthetic study of", label, "for a wording control."))
  instruction <- transform(paste("Use the registered examples for", label, "in this slot."))
  mock <- structure(list(backend = "ollama", protocol = "ollama", chat_model = "mock"),
    class = "semantica_session")
  payloads <- list()
  local_mocked_bindings(.call_chat = function(session, messages, system_prompt, ...) {
    payloads[[length(payloads) + 1L]] <<- list(system = system_prompt, messages = messages, settings = list(...))
    "1. A synthetic fixture item."
  }, .semantica_perform_request = function(...) stop("Unexpected live request"), .package = "SEMANTICA")
  generate <- function(arm, id) .tg_generate_candidates(fixture_c06_binding(instruction[[arm]]), mock,
    name[[arm]], description[[arm]], id, seed = 101L)
  generate("named_prompt", "c06-named")
  expect_true(c06_grades_agree(f, c06_evaluate(f)))
  generate("anonymized_prompt", "c06-anonymized")
  generate("named_prompt", "c06-named-replay")
  expect_length(payloads, 6L)
  expect_identical(payloads[1:2], payloads[5:6])
  named <- payloads[1:2]
  anonymized <- payloads[3:4]
  expect_true(all(vapply(named, function(x) grepl(label, x$system, fixed = TRUE), FALSE)))
  expect_true(grepl(label, named[[1L]]$messages[[1L]]$content, fixed = TRUE))
  for (i in seq_along(named)) {
    masked_system <- sub(paste("Name:", label), paste("Name:", neutral),
      named[[i]]$system, fixed = TRUE)
    masked_system <- sub(description$named_prompt, description$anonymized_prompt,
      masked_system, fixed = TRUE)
    expect_identical(anonymized[[i]]$system, masked_system)
    expect_identical(anonymized[[i]]$messages[[1L]]$content,
      sub(instruction$named_prompt, instruction$anonymized_prompt, named[[i]]$messages[[1L]]$content,
        fixed = TRUE))
    serialized <- jsonlite::toJSON(anonymized[[i]], auto_unbox = TRUE)
    expect_false(grepl(label, serialized, fixed = TRUE))
    expect_false(grepl("registered-synthetic-reference", serialized, fixed = TRUE))
  }
})

test_that("M06: the same substantive oracle rejects a structurally valid cosine-only grade", {
  f <- fixture_c06()
  correct <- c06_evaluate(f)
  faulty <- c06_cosine_only(f)
  expect_true(c06_grades_agree(f, correct))
  expect_false(c06_grades_agree(f, faulty))
  actual <- attr(faulty, "candidate_status")
  expect_identical(actual$content_status[c(1L, 4L)], c("conflict", "supported"))
  expect_identical(faulty$distinct_supported_indicators[faulty$condition == "named_theory"], 1L)
})
