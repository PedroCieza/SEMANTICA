test_that("C03 fixed-form archive scoring uses the native context across geometry perturbations", {
  refuse <- function(...) stop("Unexpected provider request or ESEM fit.")
  local_mocked_bindings(run_esem_on_matrix = refuse, .call_chat = refuse, .call_embed = refuse,
    .package = "SEMANTICA")
  f <- fixture_canary_C03()
  for (strength in list(c(rep(.76, 5L), .91, .33), c(rep(.76, 5L), .33, .91))) {
    out <- fixture_archive_scores(f, strength)
    expect_identical(out$native$results$native_legal, c(TRUE, TRUE))
    expect_identical(out$native$results$status, rep("native_final_evaluated", 2L))
    expect_equal(out$native$results$proposal_score, c(41 / 48, 1), tolerance = 1e-10)
    expect_equal(out$native$results$final_score, c(41 / 48, 1), tolerance = 1e-10)
    expect_false(any(out$native$results$esem_fit_started))
    expect_gt(abs(out$cosines["b1", "b3"] - out$cosines["b1", "b4"]), .40)
  }
})

test_that("native finalization reaches the internal ESEM entry with optional fits disabled", {
  f <- fixture_canary_C03()
  fits <- 0L
  local_mocked_bindings(run_esem_on_matrix = function(...) {
    fits <<- fits + 1L
    stop(structure(list(message = "Stopped at native final ESEM entry", call = NULL),
      class = c("theory_test_esem_entry", "error", "condition")))
  }, .package = "SEMANTICA")
  fixture <- fixture_archive_scores(f, c(rep(.76, 5L), .91, .33))
  expect_identical(fits, 0L)
  expect_error(ACO_with_ESEM(fixture$cosines, fixture$df, i.per.f = f$quotas,
    .content_policy = fixture$policy, run_esem_during_search = FALSE, esem_weight = 0,
    max_esem_fits = 1L, dfi_warmup_iters = 0L, dfi_mode = "heuristic_semantic", pfa_mode = "off",
    psychometric_guard_action = "report_only", elite_multicriteria_rerank = FALSE,
    final_selection_mode = "scalar", final_structure_repair = FALSE, objective_polish = FALSE,
    proposal_rescue = FALSE, retain_initial = FALSE, final_dfi_recalibrate = FALSE,
    final_dddfi = FALSE, final_equivtest = FALSE, validation_n_diagnostic = FALSE,
    semantic_n_sensitivity = FALSE, cohesion_retention = 1, preaco_min_slack = 0L,
    use_parallel = FALSE, n.cores = 1L, ants = 8L, max.iter = 1L, max_total_iter = 1L,
    verbose = FALSE, seed = 73L), class = "theory_test_esem_entry")
  expect_identical(fits, 1L)
})
