test_that("feasible initialization winners survive an unsuccessful main search", {
  ids <- paste0("retain", seq_len(14))
  assignment <- setNames(rep(c("A", "B"), each = 7L), ids)
  lambda <- matrix(.03, 14L, 2L)
  lambda[cbind(seq_len(14), rep(1:2, each = 7L))] <- rep(seq(.45, .85, length.out = 7L), 2L)
  observed <- tcrossprod(lambda); diag(observed) <- 1
  dimnames(observed) <- list(ids, ids)
  warm <- list(A = ids[4:7], B = ids[11:14])
  main <- list(A = ids[1:4], B = ids[8:11])
  draws <- 0L
  local_mocked_bindings(.semantica_sample_factor_items_feasible = function(items, ...) {
    draws <<- draws + 1L
    f <- unique(assignment[items])
    selected <- if (draws <= 2L) warm[[f]] else main[[f]]
    expect_true(all(selected %in% items))
    list(items = selected, used_clusters = character())
  }, .package = "SEMANTICA")
  result <- ACO_with_ESEM(observed, data.frame(item = ids, factor = unname(assignment)),
    i.per.f = c(A = 4L, B = 4L), ants = 1L, max.iter = 1L, max_total_iter = 1L,
    run_esem_during_search = FALSE, esem_weight = 0, pfa_mode = "off",
    run_pfa_during_search = FALSE, dfi_warmup_iters = 0L, cohesion_retention = 1,
    semantic_reference_policy = "admitted_pool_lower_guard",
    within_similarity_target = c(A = .3, B = .3), facet_constraint_mode = "soft",
    semantic_esem_score_mode = "continuous_balanced", psychometric_guard_action = "report_only",
    semantic_n_sensitivity = FALSE, validation_n_diagnostic = FALSE,
    final_dddfi = FALSE, final_dfi_recalibrate = FALSE, final_equivtest = FALSE,
    use_parallel = FALSE, n.cores = 1L, seed = 100L, verbose = FALSE)
  expect_setequal(result$best_items, unlist(warm, use.names = FALSE))
  expect_equal(draws, 4L)
  expect_equal(result$reproducibility$optimizer$initialization_candidates, 1L)
  expect_equal(result$reproducibility$optimizer$initialization_finalists, 1L)
  entry <- Filter(function(e) identical(e$origin, "initialization"), result$elite_archive)
  expect_length(entry, 1L)
  expect_identical(entry[[1L]]$score_type, "semantic")
  expect_equal(entry[[1L]]$iteration, 0L)
})

test_that("bounds prioritize a worse-proposal improvement and avoid subsequent fits", {
  v <- setNames(c(1L, 0L, 0L, 0L), letters[1:4])
  S <- c(a = .8, b = .7, c = .05, d = .02)
  E <- c(a = .1, b = 1, c = 1, d = 1)
  key <- function(v) names(v)[v == 1L]
  score <- function(v) list(score = .5 * (S[key(v)] + E[key(v)]))
  calls <- character()
  evaluate <- function(v) { calls <<- c(calls, key(v)); score(v) }
  screen <- function(v) list(proposal = S[key(v)],
    upper_bound = .semantica_final_upper_bound(S[key(v)], .5))
  result <- .semantica_objective_polish(v, score(v), list(A = letters[1:4]),
    list(A = c(a = 1, b = 0, c = 3, d = 2)), evaluate, function(v) TRUE,
    3L, 10, screen = screen)
  expect_identical(calls, "b")
  expect_equal(unname(result$evaluation$score), .85)
  expect_equal(result$diagnostics$screened, 3L)
  expect_equal(result$diagnostics$evaluated, 1L)
  expect_equal(result$diagnostics$bound_excluded, 2L)
  expect_equal(result$diagnostics$budget_used, 3L)
  expect_true(all(is.na(result$diagnostics$history$candidate_score[
    result$diagnostics$history$status == "bound_excluded"])))
  expect_true(result$diagnostics$neighborhood_complete)
  expect_identical(result$diagnostics$certificate_scope, "one_replacement_neighborhood_within_tolerance")
})

test_that("initialization retention preserves main-search priority on exact ties", {
  init <- list(vec = c(1L, 0L), semantic_score = .5, origin = "initialization", score_schema = "same")
  main <- list(vec = c(0L, 1L), semantic_score = .5, score_schema = "same")
  archive <- update_elite_archive(list(init), list(main), 1L, "semantic_score", "same")
  expect_identical(archive[[1L]]$vec, main$vec)
  init$semantic_score <- .6
  archive <- update_elite_archive(list(init), list(main), 1L, "semantic_score", "same")
  expect_identical(archive[[1L]]$vec, init$vec)
})

test_that("ties, unavailable evaluations and exhausted budgets retain honest status", {
  v <- setNames(c(1L, 0L, 0L), letters[1:3])
  run <- function(evaluate, max_evals, screen = function(v) list(upper_bound = .5))
    .semantica_objective_polish(v, list(score = .5), list(A = letters[1:3]), list(),
      evaluate, function(v) TRUE, max_evals, 10, screen = screen)
  calls <- 0L
  tie <- run(function(v) { calls <<- calls + 1L; list(score = .5) }, 2L)
  expect_equal(calls, 2L)
  expect_equal(tie$diagnostics$bound_excluded, 0L)
  expect_equal(tie$diagnostics$accepted, 0L)
  expect_true(tie$diagnostics$neighborhood_complete)
  limited <- run(function(v) list(score = .5), 1L)
  expect_identical(limited$diagnostics$reason, "max_evals_exhausted")
  expect_false(limited$diagnostics$neighborhood_complete)
  expect_identical(limited$diagnostics$certificate_scope, "none")
  missing <- run(function(v) list(score = NA_real_, budget_exhausted = TRUE), 2L)
  expect_equal(missing$diagnostics$unavailable, 2L)
  expect_identical(missing$diagnostics$certificate_scope, "none")
  expect_identical(missing$vector, v)
  expect_error(run(function(v) list(score = .6), 2L), "exceeds its declared upper bound")
})

test_that("screening cannot relax feasibility or manufacture a bound for unavailable proposals", {
  expect_equal(.semantica_final_upper_bound(.7, 0), .7)
  expect_equal(.semantica_final_upper_bound(.7, 1), 1)
  expect_true(is.na(.semantica_final_upper_bound(NA_real_, .5)))
  expect_true(is.na(.semantica_final_upper_bound(-Inf, .5)))
  expect_true(is.na(.semantica_final_upper_bound(.7, 2)))
  v <- setNames(c(1L, 0L, 0L), letters[1:3]); screened <- character()
  result <- .semantica_objective_polish(v, list(score = .5), list(A = letters[1:3]), list(),
    function(v) list(score = .4), function(v) v["b"] == 0L, 2L, 10,
    screen = function(v) { screened <<- c(screened, names(v)[v == 1L]); list(upper_bound = NA_real_) })
  expect_identical(screened, "c")
  expect_equal(result$diagnostics$infeasible, 1L)
  expect_equal(result$diagnostics$evaluated, 1L)
  expect_equal(result$diagnostics$bound_excluded, 0L)
})

test_that("local certificates respect numerical tolerance and pre-fit deadlines", {
  v <- setNames(c(1L, 0L), c("a", "b"))
  run <- function(gain, seconds = 10) .semantica_objective_polish(v, list(score = .5),
    list(A = names(v)), list(), function(v) list(score = .5 + gain), function(v) TRUE,
    1L, seconds, screen = function(v) list(upper_bound = 1))
  tiny <- run(1e-12)
  expect_identical(tiny$vector, v)
  expect_equal(tiny$diagnostics$accepted, 0L)
  expect_identical(tiny$diagnostics$certificate_scope, "one_replacement_neighborhood_within_tolerance")
  clear <- run(1e-6)
  expect_equal(clear$diagnostics$accepted, 1L)
  expired <- run(1e-6, .Machine$double.eps)
  expect_equal(expired$diagnostics$screened, 0L)
  expect_equal(expired$diagnostics$evaluated, 0L)
  expect_identical(expired$diagnostics$reason, "max_seconds_exhausted")
  expect_identical(expired$diagnostics$certificate_scope, "none")
})
