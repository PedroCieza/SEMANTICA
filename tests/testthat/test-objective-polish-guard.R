test_that("polishing retains selections when final hard guards have not been assessed", {
  ids <- paste0("g", 1:8)
  observed <- matrix(.55, 8, 8, dimnames = list(ids, ids)); diag(observed) <- 1
  run <- function(polish, requested) ACO_with_ESEM(observed,
    data.frame(item = ids, factor = "Trait"), i.per.f = c(Trait = 4L),
    ants = 2L, max.iter = 1L, max_total_iter = 1L,
    run_esem_during_search = requested, esem_weight = 0,
    semantic_esem_score_mode = "continuous_structure", dfi_warmup_iters = 0L,
    pfa_mode = "off", run_pfa_during_search = FALSE,
    psychometric_guard_action = "final_constraint",
    objective_polish = polish, objective_polish_max_evals = 2L,
    semantic_n_sensitivity = FALSE, validation_n_diagnostic = FALSE,
    final_dddfi = FALSE, final_dfi_recalibrate = FALSE, final_equivtest = FALSE,
    use_parallel = FALSE, n.cores = 1L, seed = 808L, verbose = FALSE)
  for (requested in c(FALSE, TRUE)) {
    control <- run(FALSE, requested)
    result <- run(TRUE, requested)
    expect_identical(result$best_items, control$best_items)
    expect_true(result$objective_polish$enabled)
    expect_identical(result$objective_polish$reason, "hard_guard_not_verified")
    expect_equal(result$objective_polish$evaluated, 0L)
    expect_equal(result$objective_polish$accepted, 0L)
  }
})
