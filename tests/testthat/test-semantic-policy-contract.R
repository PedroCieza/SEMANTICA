test_that("independent semantic settings preserve mutable compatibility aliases", {
  q <- semantica_quality_config()
  expect_null(q$semantic_gap_reference)
  expect_null(q$semantic_cohesion_guard)
  q$semantic_reference_policy <- "admitted_pool_lower_guard"
  p <- .semantica_resolve_semantic_policy(q$semantic_reference_policy,
    q$semantic_gap_reference, q$semantic_cohesion_guard)
  expect_identical(p$gap_reference, "admitted_pool")
  expect_identical(p$cohesion_guard, "lower_only")
  p <- .semantica_resolve_semantic_policy("candidate", "candidate", "lower_only")
  expect_identical(p$id, "candidate_lower_guard")
  p <- .semantica_resolve_semantic_policy("candidate", "admitted_pool", "two_sided")
  expect_identical(p$id, "admitted_pool_two_sided")
  expect_error(semantica_quality_config(semantic_gap_reference = "estimated_from_truth"))
  expect_error(semantica_quality_config(semantic_cohesion_guard = "automatic"))
})

test_that("native saved score fixtures retain both historical policy values", {
  fixtures <- readRDS(test_path("fixtures", "scoring-policy-controls.rds"))
  expect_length(fixtures, 7L)
  for (fixture in fixtures) for (i in seq_len(nrow(fixture$expected))) {
    x <- fixture$expected[i, ]
    ids <- fixture$forms[[x$form]]
    value <- compute_semantic_sim_index_v2(fixture$matrix[ids,ids], ids,
      fixture$assignment[ids], fixture$factors,
      within_similarity_target = fixture$target, within_similarity_band = fixture$band,
      semantic_reference = if (x$policy == "candidate") NULL else fixture$reference)
    expect_equal(as.numeric(value$sem_score), x$semantic, tolerance = 1e-12)
    score <- .semantica_compose_score(value$sem_score, x$pfa, x$esem,
      pfa_active = TRUE, pfa_weight = .5, esem_active = TRUE, esem_weight = 1/3,
      stage = "final")
    expect_equal(as.numeric(score$score), x$final, tolerance = 1e-12)
    expect_identical(value$semantic_policy$calibration_status, "not_externally_calibrated")
  }
})

test_that("the lower-only repair resolves the recorded cross-loading ranking without hiding stress", {
  fixtures <- readRDS(test_path("fixtures", "scoring-policy-controls.rds"))
  for (id in c("C0465", "P005")) for (scope in c("candidate", "admitted_pool"))
    for (guard in c("two_sided", "lower_only")) {
      fixture <- fixtures[[id]]; scores <- numeric()
      for (form in names(fixture$forms)) {
        ids <- fixture$forms[[form]]
        x <- fixture$expected[fixture$expected$form == form, ][1L, ]
        v <- compute_semantic_sim_index_v2(fixture$matrix[ids,ids], ids,
          fixture$assignment[ids], fixture$factors, within_similarity_target = fixture$target,
          within_similarity_band = fixture$band,
          semantic_reference = if (scope == "candidate") NULL else fixture$reference,
          semantic_cohesion_guard = guard)
        scores[form] <- (v$sem_score + x$pfa + x$esem)/3
      }
      if (id == "C0465") {
        good <- max(scores[c("reference", "selected_admitted_pool_lower_guard")])
        if (guard == "lower_only") expect_gt(good, scores[["selected_candidate"]]) else
          expect_lt(good, scores[["selected_candidate"]])
      } else expect_gt(max(scores[setdiff(names(scores), "reference")]), scores[["reference"]])
    }
})

test_that("score composition preserves fallback penalties and keeps missing evidence visible", {
  score <- .semantica_compose_score(.6, .8, .9, pfa_active = TRUE, pfa_weight = .5,
    esem_active = TRUE, esem_weight = 1/3, guard_penalty = .7, guard_weight = .5, stage = "search")
  expect_equal(score$score, ((2/3)*.7 + .9/3)*sqrt(.7))
  expect_equal(unname(score$weights), rep(1/3, 3L))
  expect_true(all(score$availability))
  fallback <- .semantica_compose_score(.6, NA_real_, pfa_active = TRUE, pfa_weight = .5)
  expect_equal(fallback$proposal, .6)
  expect_false(fallback$availability[["pfa"]])
  expect_true(is.na(fallback$components[["pfa"]]))
  penalized <- .semantica_compose_score(.6, NA_real_, pfa_active = TRUE, pfa_weight = .5,
    pfa_failure_policy = "penalize")
  expect_equal(penalized$proposal, .3)
  expect_error(.semantica_compose_score(.6, pfa_active = TRUE, pfa_weight = .5,
    pfa_failure_policy = "stop"), "unavailable")
  rejected <- .semantica_compose_score(.6, pfa_active = TRUE, pfa_weight = .5,
    pfa_failure_policy = "stop", pfa_unavailable = "reject")
  expect_identical(rejected$proposal, -Inf)
})
