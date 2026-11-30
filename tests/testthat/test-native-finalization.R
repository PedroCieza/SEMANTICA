test_that("sealed finalization writes are immutable, RNG neutral and corruption detectable", {
  directory <- withr::local_tempdir(); path <- file.path(directory, "core.rds")
  withr::local_preserve_seed(); set.seed(42); before <- .Random.seed
  value <- list(selected_items = c("a", "b"), objective = .5, state = "selection_complete")
  .semantica_checkpoint_save(value, path)
  expect_identical(before, .Random.seed)
  expect_identical(semantica_read_checkpoint(path), value)
  expect_error(.semantica_checkpoint_save(value, path), "overwrite")
  record <- readRDS(path); record$payload[10] <- as.raw(bitwXor(as.integer(record$payload[10]), 255L)); saveRDS(record, path)
  expect_error(semantica_read_checkpoint(path), "checksum")
})

test_that("diagnostic execution requires an explicit persisted context when bounded", {
  expect_identical(semantica_diagnostics_config()$semantic_n_execution, "inline")
  expect_identical(semantica_diagnostics_config()$semantic_n_max_seconds, Inf)
  for (value in list(0, -Inf, NA_real_, c(1, 2), "30"))
    expect_error(semantica_diagnostics_config(semantic_n_max_seconds = value), "positive")
  expect_error(.semantica_finalization_options("deferred", Inf, NULL), "require checkpoint_dir")
  expect_error(.semantica_finalization_options("inline", 1, NULL), "require checkpoint_dir")
  skip_if_not_installed("callr")
  expect_identical(.semantica_finalization_options("inline", 1, "saved")$execution, "isolated")
})

test_that("native anchor replay preserves aggregate results and exact RNG without refitting", {
  folder <- withr::local_tempdir(); replay <- withr::local_tempdir()
  withr::local_preserve_seed(); calls <- 0L
  score <- function(n) list(converged = TRUE, admissible = TRUE, cfi = .95, tli = .94,
    rmsea = .04, srmr = .03, ave = .4, htmt_max = .2, loading_quality = .6,
    score = n/100, structure_diagnostics = list(mean_primary_loading = .6,
      median_primary_loading = .6, primary_ge_50 = 1, q90_max_cross_loading = .1,
      correct_dominance = 1, simple_structure = 1, mean_abs_residual = .02,
      item_diagnostics = data.frame(ID = c("a", "b"), assigned_factor = c("A", "B"),
        dominant_factor = c("A", "B"), primary_loading = .6, max_cross_loading = .1)))
  local_mocked_bindings(run_esem_on_matrix = function(...) {
    calls <<- calls + 1L; stats::runif(1)
    list(fit = list(n = list(...)$n_obs), status = "accepted", solver_records = list())
  }, extract_and_score_esem = function(fit, ...) score(fit$n), .package = "SEMANTICA")
  matrix <- diag(2); dimnames(matrix) <- list(c("a", "b"), c("a", "b"))
  args <- list(syntax = "fixed", cor_matrix = matrix, factor_assignment = c(a = "A", b = "B"),
    factors = c("A", "B"), n_grid = c(10L, 20L, 30L), reference_n = 20L,
    precomputed_reference = list(n_obs = 20L, scored = score(20)), diagnostic_id = "fixture")
  set.seed(101, kind = "L'Ecuyer-CMRG")
  original <- do.call(evaluate_semantic_n_sensitivity, c(args, list(anchor_store = folder)))
  rng <- .Random.seed; expect_equal(calls, 2L)
  set.seed(101, kind = "L'Ecuyer-CMRG"); calls <- 0L
  resumed <- do.call(evaluate_semantic_n_sensitivity, c(args, list(anchor_store = replay,
    anchor_sources = .semantica_anchor_sources(folder))))
  fields <- c("grid_results", "item_long", "item_stability", "summary")
  expect_identical(original[fields], resumed[fields]); expect_identical(.Random.seed, rng)
  expect_equal(calls, 0L); expect_equal(resumed$execution$new_fit_count, 0L)
  expect_equal(resumed$execution$reused_fit_count, 2L)
  set.seed(102, kind = "L'Ecuyer-CMRG")
  expect_error(do.call(evaluate_semantic_n_sensitivity, c(args, list(anchor_store = replay,
    anchor_sources = .semantica_anchor_sources(folder)))), "identity/RNG differs")
})

test_that("a native selected core exists even when reference-N diagnostics are deferred", {
  folder <- withr::local_tempdir(); ids <- letters[1:12]
  lambda <- matrix(0, 12, 2); lambda[1:6, 1] <- .7; lambda[7:12, 2] <- .7
  observed <- tcrossprod(lambda) + diag(.51, 12); dimnames(observed) <- list(ids, ids)
  metadata <- data.frame(ID = ids, Dimension = rep(c("A", "B"), each = 6), item = paste("candidate", ids))
  result <- ACO_with_ESEM(observed, metadata, i.per.f = c(A = 4L, B = 4L),
    ants = 1L, max.iter = 1L, max_total_iter = 1L, max_esem_fits = 1L, esem_every = 1L,
    esem_eval_top_k = 1L, esem_sample_size = 300L, semantic_n_grid = c(150L, 300L, 600L),
    dfi_warmup_iters = 0L, semantic_esem_score_mode = "continuous_balanced",
    pfa_mode = "off", run_pfa_during_search = FALSE, validation_n_diagnostic = FALSE,
    final_dddfi = FALSE, final_dfi_recalibrate = FALSE, final_equivtest = FALSE,
    semantic_n_execution = "deferred", finalization_dir = folder, use_parallel = FALSE,
    n.cores = 1L, rotation = "oblimin", seed = 246L, verbose = FALSE)
  core <- semantica_read_checkpoint(result$finalization_checkpoint$core)
  expect_identical(core$selected_items, result$best_items)
  expect_identical(core$state, "selection_complete")
  expect_true(core$model_available); expect_identical(result$semantic_n_sensitivity$status, "deferred")
  request <- semantica_read_checkpoint(file.path(result$finalization_checkpoint$directory, "semantic-n-request.rds"))
  expect_identical(request$core_id, core$id)
  expect_true(is.matrix(request$arguments$cor_matrix))
})

test_that("parallel reference-N workers use current exported fitting helpers", {
  skip_on_cran()
  folder <- withr::local_tempdir(); ids <- letters[1:12]
  lambda <- matrix(0, 12, 2); lambda[1:6, 1] <- .7; lambda[7:12, 2] <- .7
  observed <- tcrossprod(lambda) + diag(.51, 12); dimnames(observed) <- list(ids, ids)
  metadata <- data.frame(ID = ids, Dimension = rep(c("A", "B"), each = 6), item = paste("candidate", ids))
  result <- ACO_with_ESEM(observed, metadata, i.per.f = c(A = 4L, B = 4L),
    ants = 2L, max.iter = 1L, max_total_iter = 1L, max_esem_fits = 2L, esem_every = 1L,
    esem_eval_top_k = 2L, esem_sample_size = 300L, semantic_n_grid = c(150L, 300L, 600L),
    dfi_warmup_iters = 0L, semantic_esem_score_mode = "continuous_balanced",
    pfa_mode = "off", run_pfa_during_search = FALSE, validation_n_diagnostic = FALSE,
    final_dddfi = FALSE, final_dfi_recalibrate = FALSE, final_equivtest = FALSE,
    finalization_dir = folder, evaluation_log_dir = file.path(folder, "progress"),
    use_parallel = TRUE, n.cores = 2L, rotation = "oblimin", seed = 246L, verbose = FALSE)
  expect_equal(result$semantic_n_sensitivity$summary$successful_fits, 3L)
  expect_equal(result$performance$resource$final_parallel_fallbacks, 0L)
  request <- semantica_read_checkpoint(file.path(result$finalization_checkpoint$directory, "semantic-n-request.rds"))
  expect_identical(request$rng_scope, "parallel_coordinator")
  expect_error(semantica_resume_diagnostics(result$finalization_checkpoint$directory), "cannot be resumed from coordinator RNG")
})
