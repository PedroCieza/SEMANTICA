test_that("evidence counts distinguish inactive tracks and independent stopping", {
  x <- .semantica_search_evidence(TRUE, TRUE, TRUE, 5, 6, 1, 7, 2, 2, "patience_exhausted")
  expect_false(x$active_checkpoint_minima_met)
  expect_identical(x$tracks$state, c("minimum_met", "insufficient_checkpoints"))
  expect_identical(x$termination_reason, "patience_exhausted")
  off <- .semantica_search_evidence(FALSE, FALSE, FALSE, 0, 0, 0, 0, 2, 2, "max_total_iter_reached")
  expect_true(all(is.na(off$tracks$minimum_met)))
  expect_true(all(off$tracks$state == "not_requested"))
  unavailable <- .semantica_search_evidence(FALSE, TRUE, FALSE, 0, 0, 0, 0, 2, 2, "patience_exhausted")
  expect_identical(unavailable$tracks$state[2], "requested_not_active")
})

test_that("coverage distinguishes duplicated requests and cached failures", {
  p <- list(request_indices = 1:4, keys = c("a", "b"), cached = c(TRUE, FALSE),
    jobs_started = c(FALSE, TRUE), request_to_evaluation = c(1L, 1L, 1L, 2L))
  x <- .semantica_esem_checkpoint_telemetry(p, c(FALSE, FALSE, FALSE, TRUE))
  expect_equal(x$requests, 4); expect_equal(x$unique_candidates, 2)
  expect_equal(x$coalesced_requests, 2); expect_equal(x$new_fits, 1)
  expect_equal(x$cached_failed_forms, 1); expect_equal(x$admissible_forms, 1)
  pressure <- .semantica_form_pressure(c(rep(list(c(1L, 0L)), 19), list(c(0L, 1L))), 20:1)
  expect_equal(pressure$ranked_elite_slots, 4)
  expect_equal(pressure$ranked_elite_forms, 1)
  expect_equal(pressure$largest_clone_share, .95)
  expect_equal(.semantica_form_pressure(list(), numeric())$forms, 0)
})

test_that("events derive actual solver methods and preserve rejection detail", {
  broker <- .semantica_new_evaluation_broker()
  records <- list(list(optimizer = "default", admissible = FALSE), list(optimizer = "BFGS", admissible = TRUE))
  .semantica_append_esem_event(broker, "archive", fit_result = list(converged = TRUE,
    admissible = TRUE, fit_attempt = 2L, solver_records = records))
  row <- .semantica_evaluation_snapshot(broker)$esem_events
  expect_identical(row$solver_method, "BFGS")
  expect_true(row$fallback_used); expect_equal(row$accepted_attempt, 2)
  expect_equal(row$solver_attempts_recorded, 2)
  failed <- list(converged = FALSE, admissible = FALSE,
    admissibility = list(reasons = c("not_converged", "negative_residual_variance")),
    solver_records = records[1])
  .semantica_append_esem_event(broker, "final", fit_result = failed, error = "final ESEM unavailable or inadmissible")
  row <- .semantica_evaluation_snapshot(broker)$esem_events[2, ]
  expect_match(row$reason, "negative_residual_variance", fixed = TRUE)
  expect_match(row$reason, "final ESEM unavailable", fixed = TRUE)
  expect_false(row$fallback_used); expect_true(is.na(row$accepted_attempt))
  expect_identical(names(.semantica_evaluation_snapshot(.semantica_new_evaluation_broker())$esem_events), names(row))
})

test_that("progress logging preserves RNG, completed records and unfinished starts", {
  directory <- withr::local_tempdir(); withr::local_preserve_seed()
  set.seed(20); before <- .Random.seed
  finish <- .semantica_esem_progress(list(directory = directory, stage = "archive", key = "fixed"), list(iter_max = 2000))
  finish(list(status = "accepted", solver_attempts_started = 1L, accepted_attempt = 1L))
  .semantica_esem_progress(list(directory = directory, stage = "archive", key = "unfinished"), list(iter_max = 2000))
  expect_identical(.Random.seed, before)
  records <- lapply(readLines(list.files(directory, full.names = TRUE)), jsonlite::fromJSON)
  expect_identical(vapply(records, `[[`, character(1), "event"), c("started", "finished", "started"))
  expect_identical(records[[1]]$job, records[[2]]$job)
  expect_false(identical(records[[1]]$job, records[[3]]$job))
  expect_identical(records[[3]]$candidate_key, "unfinished")
  expect_null(.semantica_esem_progress(NULL, list())(list()))
})

test_that("logging failures are observable and do not abort numerical work", {
  path <- withr::local_tempfile(); writeLines("occupied", path)
  expect_warning(finish <- .semantica_esem_progress(list(directory = path, stage = "search", key = "a"), list()),
    "progress logging unavailable", fixed = TRUE)
  expect_silent(finish(list(status = "accepted")))
})

test_that("native workers use the current continuous scorer and retain progress", {
  skip_on_cran()
  ids <- letters[1:12]; lambda <- matrix(0, 12, 2)
  lambda[1:6, 1] <- .7; lambda[7:12, 2] <- .7
  observed <- tcrossprod(lambda) + diag(.51, 12); dimnames(observed) <- list(ids, ids)
  df <- data.frame(ID = ids, Dimension = rep(c("A", "B"), each = 6), item = paste("candidate", ids))
  directory <- withr::local_tempdir()
  args <- list(cosine_sim_matrix = observed, df = df, i.per.f = c(A = 4L, B = 4L),
    ants = 4L, max.iter = 2L, max_total_iter = 2L, esem_every = 1L, esem_eval_top_k = 2L,
    max_esem_fits = 3L, esem_cadence_mode = "fixed", semantic_esem_score_mode = "continuous_balanced",
    esem_rng_policy = "candidate", dfi_warmup_iters = 0L, pfa_mode = "off", run_pfa_during_search = FALSE,
    semantic_n_sensitivity = FALSE, validation_n_diagnostic = FALSE, final_dddfi = FALSE,
    final_dfi_recalibrate = FALSE, final_equivtest = FALSE, rotation = "oblimin", seed = 246L, verbose = FALSE)
  serial <- do.call(ACO_with_ESEM, c(args, list(use_parallel = FALSE, n.cores = 1L)))
  parallel <- do.call(ACO_with_ESEM, c(args, list(use_parallel = TRUE, n.cores = 2L, evaluation_log_dir = directory)))
  expect_identical(parallel$best_items, serial$best_items)
  expect_equal(as.numeric(parallel$best_objective), as.numeric(serial$best_objective), tolerance = 1e-12)
  expect_gt(parallel$evaluation_telemetry$esem_fits_admissible, 0)
  expect_equal(NROW(parallel$search_parallel_recoveries), 0)
  expect_true(all(!is.na(parallel$evaluation_telemetry$esem_events$solver_method)))
  expect_gte(length(list.files(directory, "\\.jsonl$")), 2)
})
