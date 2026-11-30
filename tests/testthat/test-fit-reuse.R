test_that("fit cache replays RNG exactly and separates fitting specifications", {
  cache <- list(directory = withr::local_tempdir(), identity = "test-contract-v1")
  withr::local_preserve_seed(); set.seed(701L)
  before <- .semantica_rng_snapshot(); calls <- 0L
  fit <- function() { calls <<- calls + 1L; rnorm(5) }
  first <- .semantica_cached_fit(cache, list(rotation = "one"), fit)
  after <- .semantica_rng_snapshot(); .semantica_rng_restore(before)
  second <- .semantica_cached_fit(cache, list(rotation = "one"), fit)
  expect_identical(first$value, second$value); expect_true(second$cache_hit)
  expect_identical(.semantica_rng_snapshot(), after); expect_identical(calls, 1L)
  third <- .semantica_cached_fit(cache, list(rotation = "two"), fit, seed = 99L)
  state <- .semantica_rng_snapshot()
  fourth <- .semantica_cached_fit(cache, list(rotation = "two"), fit, seed = 99L, allow_compute = FALSE)
  expect_identical(third$value, fourth$value); expect_true(fourth$cache_hit)
  expect_identical(.semantica_rng_snapshot(), state); expect_identical(calls, 2L)
  missing <- .semantica_cached_fit(cache, list(rotation = "three"), fit, seed = 99L, allow_compute = FALSE)
  expect_false(missing$available); expect_identical(calls, 2L)
  changed <- cache; changed$identity <- "different-source-or-runtime"
  expect_false(.semantica_cached_fit(changed, list(rotation = "two"), fit, seed = 99L, allow_compute = FALSE)$available)
  withr::local_envvar(OMP_NUM_THREADS = "different-thread-policy")
  expect_false(.semantica_cached_fit(cache, list(rotation = "two"), fit, seed = 99L, allow_compute = FALSE)$available)
})

test_that("unreadable cache records are never used or silently overwritten", {
  directory <- withr::local_tempdir(); cache <- list(directory = directory, identity = "test")
  .semantica_cached_fit(cache, list(matrix = 1), function() 7, seed = 1L)
  path <- list.files(directory, full.names = TRUE); writeLines("broken cache", path)
  hash <- tools::md5sum(path)
  expect_warning(x <- .semantica_cached_fit(cache, list(matrix = 1), function() 8, seed = 1L), "recomputing")
  expect_identical(x$value, 8); expect_false(x$cache_hit)
  expect_identical(tools::md5sum(path), hash)
})

.fit_reuse_fixture <- function() {
  ids <- letters[1:12]; loads <- matrix(0, 12, 2)
  loads[1:6, 1] <- .7; loads[7:12, 2] <- .7
  matrix <- tcrossprod(loads) + diag(.51, 12); dimnames(matrix) <- list(ids, ids)
  list(cosine_sim_matrix = matrix, df = data.frame(ID = ids, Dimension = rep(c("A", "B"), each = 6)),
    i.per.f = c(A = 4L, B = 4L), solutions = list(one = ids[c(1:4, 7:10)]),
    seed = 246L, execute = TRUE, pfa_mode = "objective", pfa_weight = .5,
    esem_weight = 1/3, rotation = "oblimin", within_similarity_target = c(A = .3, B = .3))
}

test_that("native cross-policy fit reuse preserves scores/RNG and permits hits with zero new-fit allowance", {
  args <- .fit_reuse_fixture(); directory <- withr::local_tempdir(); args$fit_cache_dir <- directory
  first <- do.call(semantica_audit_solutions, args)
  expect_equal(first$esem_jobs_reserved, 1L)
  args$semantic_cohesion_guard <- "lower_only"; args$max_new_esem_fits <- 0L
  withr::local_preserve_seed(); set.seed(702L); before <- .Random.seed
  cached <- do.call(semantica_audit_solutions, args)
  expect_identical(.Random.seed, before)
  expect_true(cached$results$esem_cache_hit); expect_equal(cached$esem_jobs_reserved, 0L)
  expect_identical(cached$results$status, "native_final_evaluated")
  args$fit_cache_dir <- NULL; args$max_new_esem_fits <- 1L
  uncached <- do.call(semantica_audit_solutions, args)
  expect_equal(cached$results$final_score, uncached$results$final_score, tolerance = 1e-12)
  expect_equal(cached$results$proposal_score, uncached$results$proposal_score, tolerance = 1e-12)
  args$fit_cache_dir <- directory; args$max_new_esem_fits <- 0L
  args$pfa_weight <- .75; args$esem_weight <- .6
  changed_weights <- do.call(semantica_audit_solutions, args)
  expect_true(changed_weights$results$esem_cache_hit)
  r <- changed_weights$results
  expect_equal(r$final_score, .4 * (.25 * r$semantic + .75 * r$pfa) + .6 * r$esem, tolerance = 1e-12)
  args$seed <- 247L
  changed_seed <- do.call(semantica_audit_solutions, args)
  expect_false(changed_seed$results$esem_cache_hit)
  expect_identical(changed_seed$results$status, "final_budget_exhausted")
})

test_that("final scalar bounds preserve protected diagnostics and refuse unsupported contexts", {
  args <- .fit_reuse_fixture(); original <- .semantica_make_archive_evaluator; captured <- NULL
  local_mocked_bindings(.semantica_make_archive_evaluator = function(context) {
    captured <<- context; original(context)
  }, .package = "SEMANTICA")
  args$stage <- "proposal"; do.call(semantica_audit_solutions, args)
  captured$final_fit_pruning <- TRUE
  local_mocked_bindings(compute_pfa_diagnostics = function(...) list(available = TRUE, score = .1),
    run_esem_on_matrix = function(...) stop("protected fit reached"), .package = "SEMANTICA")
  evaluate <- original(captured)
  v <- setNames(as.integer(captured$item.vector %in% args$solutions$one), captured$item.vector)
  skipped <- evaluate(list(vec = v, incumbent = .999))
  expect_true(skipped$bound_dominated); expect_lt(skipped$upper_bound, .999)
  expect_error(evaluate(list(vec = v, incumbent = .999, protected = TRUE)), "protected fit reached")
  expect_error(do.call(semantica_audit_solutions, c(args, list(final_fit_pruning = TRUE,
    final_selection_mode = "pareto"))), "continuous")
})

test_that("calibrated predictions distinguish training evidence and expose matrix correction", {
  ids <- letters[1:3]; matrix <- matrix(c(1,.7,.7,.7,1,0,.7,0,1), 3,
    dimnames = list(ids, ids))
  model <- stats::lm(y ~ semantic, data.frame(semantic = c(0, .5, 1), y = c(-.5, .5, 1.5)))
  calibration <- structure(list(method = "linear", model = model, training_range = c(0, .8),
    validation_status = "training_fit_only_requires_independent_validation"), class = "semantica_empirical_calibration")
  expect_warning(predicted <- semantica_apply_empirical_calibration(matrix, calibration), "indefinite")
  metadata <- attr(predicted, "semantica_calibration")
  expect_false(metadata$participant_based); expect_true(metadata$trained_on_participants)
  expect_false(metadata$observed_in_current_sample); expect_lt(metadata$matrix$min_eigen_before, 0)
  expect_error(semantica_apply_empirical_calibration(matrix, calibration, "stop"), "indefinite")
  corrected <- semantica_apply_empirical_calibration(matrix, calibration, "shrink")
  info <- attr(corrected, "semantica_calibration")$matrix
  expect_gt(min(eigen(corrected, symmetric = TRUE, only.values = TRUE)$values), 0)
  expect_gt(info$identity_shrinkage, 0)
  expect_equal(info$frobenius_change, sqrt(sum((corrected - predicted)^2)), tolerance = 1e-12)
  expect_error(semantica_apply_empirical_calibration(matrix[1:2, ], calibration), "square")
})
