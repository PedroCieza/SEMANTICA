test_that("U07/C10: edited wording and drifted theory invalidate reviews without dropping records", {
  f <- fixture_theory_review()
  edited <- f$items
  edited$item_text[1L] <- sub("[.]$", "!", edited$item_text[1L])
  candidates <- .tg_candidate_registry(.redesign_review_packet(f$binding$native_spec, edited),
    f$binding, f$generation_id)
  checked <- .tg_validate_content_evidence(f$evidence, candidates, f$binding)
  expect_identical(checked$raw, f$evidence)
  expect_identical(checked$applicability$applicable, rep(c(FALSE, TRUE, TRUE, TRUE), each = 2L))
  expect_true(all(grepl("wording_hash", checked$applicability$reason[1:2], fixed = TRUE)))
  for (change in c("population", "theory_version", "intended_use")) {
    raw <- f$spec
    raw[[change]] <- paste(raw[[change]], "revised")
    binding <- .tg_build_theory_binding(.tg_validate_theory_spec(raw), f$factors, f$protocol_id)
    packet <- .redesign_review_packet(binding$native_spec, f$items)
    registry <- .tg_candidate_registry(packet, binding, f$generation_id)
    stale <- .tg_validate_content_evidence(f$evidence, registry, binding)
    expect_false(any(stale$applicability$applicable))
    expect_true(all(grepl("theory_fingerprint", stale$applicability$reason, fixed = TRUE)))
  }
})

test_that("U08/U09/U10: native aggregation keeps requested, supported and disputed content distinct", {
  f <- fixture_theory_review()
  review <- f$evidence
  review$status[1L] <- "conflict"
  review$adjudicated_indicator_id[4L] <- "I02"
  review <- review[1:6, ]
  checked <- .tg_validate_content_evidence(review, f$candidates, f$binding)
  frozen <- .tg_freeze_content_pool(f$binding, f$items, checked, f$generation_id)
  expect_s3_class(frozen$native_content_pool, "semantica_candidate_pool")
  expect_identical(frozen$content_status$content_status,
    c("ambiguous", "ambiguous", "supported", "unreviewed"))
  expect_identical(frozen$content_status$countable_support, c(FALSE, FALSE, TRUE, FALSE))
  expect_identical(frozen$content_status$requested_indicator_id, c("I01", "I01", "I02", "I02"))
  expect_identical(frozen$content_status$adjudicated_indicator_id, c(NA, NA, "I02", NA))
  expect_false(any(frozen$content_status$binding_exclusion))
})

test_that("U11/U12/C09: model, other, fixture and held-out review sources never become selection support", {
  f <- fixture_theory_review()
  reviews <- f$evidence
  reviews$evidence_source_type <- rep(c("model", "other", "synthetic_fixture", "human"), each = 2L)
  reviews$review_role[7:8] <- "evaluation"
  checked <- .tg_validate_content_evidence(reviews, f$candidates, f$binding)
  expect_identical(checked$raw$evidence_source_type, reviews$evidence_source_type)
  expect_identical(.tg_native_ratings(checked)$source, rep(c("model", "other"), each = 2L))
  frozen <- .tg_freeze_content_pool(f$binding, f$items, checked, f$generation_id)
  expect_false(any(frozen$content_status$countable_support))
  expect_identical(frozen$content_status$content_status, rep("unreviewed", 4L))
  expect_length(frozen$native_content_pool$eligible_ids, 0L)
})

test_that("U13/C08: text match does not authorize changed scoring direction", {
  f <- fixture_theory_review()
  reviews <- f$evidence
  reviews$scoring_key[1:2] <- -1L
  checked <- .tg_validate_content_evidence(reviews, f$candidates, f$binding)
  expect_true(all(checked$applicability$reason[1:2] == "scoring_key"))
  expect_false(any(.tg_native_ratings(checked)$review_key == f$candidates$review_key[[1L]]))
})

test_that("evidence ledger enforces registered criteria, unique reviewer-role records and sealing", {
  f <- fixture_theory_review()
  duplicate <- f$evidence
  duplicate$reviewer_id[2L] <- duplicate$reviewer_id[1L]
  expect_error(.tg_validate_content_evidence(duplicate, f$candidates, f$binding), "duplicate")
  reviews <- f$evidence
  reviews$exclusion_rule_id[1L] <- "I02/excluded_content/1"
  checked <- .tg_validate_content_evidence(reviews, f$candidates, f$binding)
  expect_false(checked$applicability$applicable[[1L]])
  checked$raw$status[1L] <- "conflict"
  expect_error(.tg_native_ratings(checked), "changed")
  stale <- f$items
  stale$item_text[1L] <- "Edited after the review ledger was validated."
  checked <- .tg_validate_content_evidence(f$evidence, f$candidates, f$binding)
  expect_error(.tg_freeze_content_pool(f$binding, stale, checked, f$generation_id), "candidate")
})

test_that("evidence CSV preserves exact UTF-8 wording and multiline rationale", {
  f <- fixture_theory_review()
  reviews <- f$evidence[1L, , drop = FALSE]
  reviews$rationale <- paste0("El ni\u00f1o dijo, \"s\u00ed\".\nLa reacci\u00f3n contin\u00faa.")
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  .tg_write_content_evidence(reviews, path)
  expect_identical(.tg_read_content_evidence(path), reviews)
  empty <- system.file("extdata", "content-evidence.csv", package = "SEMANTICA", mustWork = TRUE)
  expect_identical(.tg_read_content_evidence(empty), reviews[FALSE, ])
})
