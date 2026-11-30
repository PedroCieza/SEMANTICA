test_that("fixed reference preserves full-pool geometry and does not use truth", {
  ids <- letters[1:12]; assignment <- setNames(rep(c("A", "B"), each = 6), ids)
  E <- matrix(0, 12, 14); E[cbind(1:12, rep(1:2, each = 6))] <- .7
  E[cbind(1:12, 3:14)] <- sqrt(.51)
  matrix <- tcrossprod(E); dimnames(matrix) <- list(ids, ids)
  ref <- .semantica_semantic_reference(matrix, assignment, c("A", "B"), ids)
  native <- .semantica_relative_semantic_components(matrix, assignment, c("A", "B"))
  fixed <- .semantica_apply_semantic_reference(native, ref)
  expect_equal(fixed$aggregate_score, native$aggregate_score)
  expect_identical(ref$admitted_ids, ids)
  expect_true(ref$available)
  expect_identical(ref$id, .semantica_semantic_reference(matrix, assignment, c("A", "B"), ids)$id)
  expect_error(.semantica_semantic_reference(matrix, assignment, "A", ids), "two domains")
})

test_that("lower-only cohesion penalizes insufficient cohesion without an upper target penalty", {
  relative <- list(factor_table = data.frame(factor = c("A", "B"), median_within = c(.8, .2)))
  old <- .semantica_relative_cohesion_guard(relative, c("A", "B"), .5, .1)
  new <- .semantica_relative_cohesion_guard(relative, c("A", "B"), .5, .1, lower_only = TRUE)
  expect_lt(old$per_factor[["A"]], 1)
  expect_equal(new$per_factor[["A"]], 1)
  expect_equal(new$per_factor[["B"]], old$per_factor[["B"]])
})

test_that("cache policy identity rejects evidence from another policy or reference", {
  cache <- new.env(parent = emptyenv())
  attr(cache, "policy_id") <- "reference-a"
  cache_set(cache, "form", list(sem_score = .4))
  expect_equal(cache_get(cache, "form")$sem_score, .4)
  attr(cache, "policy_id") <- "reference-b"
  expect_null(cache_get(cache, "form"))
})

test_that("research reference policy is explicit and legacy quality lists remain supported", {
  expect_identical(semantica_quality_config()$semantic_reference_policy, "candidate")
  expect_identical(semantica_quality_config(semantic_reference_policy =
    "admitted_pool_lower_guard")$semantic_reference_policy, "admitted_pool_lower_guard")
  expect_error(semantica_quality_config(semantic_reference_policy = "automatic_best"))
})

test_that("fixed-reference geometry is invariant to paired affine changes and retains no-signal states", {
  ids <- letters[1:8]; assignment <- setNames(rep(c("A", "B"), each = 4), ids)
  matrix <- outer(assignment, assignment, function(a, b) ifelse(a == b, .6, .2))
  diag(matrix) <- 1; dimnames(matrix) <- list(ids, ids)
  sub <- ids[c(1:3, 5:7)]
  evaluate <- function(matrix) {
    ref <- .semantica_semantic_reference(matrix, assignment, c("A", "B"), ids)
    relative <- .semantica_relative_semantic_components(matrix[sub, sub], assignment[sub], c("A", "B"))
    .semantica_apply_semantic_reference(relative, ref)
  }
  expect_equal(evaluate(matrix)$aggregate_score, evaluate(.5 * matrix + .1)$aggregate_score)
  flat <- matrix(.4, 8, 8, dimnames = list(ids, ids)); diag(flat) <- 1
  ref <- .semantica_semantic_reference(flat, assignment, c("A", "B"), ids)
  expect_false(ref$available)
  relative <- .semantica_relative_semantic_components(flat[sub, sub], assignment[sub], c("A", "B"))
  expect_false(is.finite(.semantica_apply_semantic_reference(relative, ref)$aggregate_score))
})

test_that("native reference policy agrees across serial and PSOCK evaluation", {
  skip_on_cran()
  ids <- letters[1:12]; lambda <- matrix(0, 12, 2)
  lambda[1:6, 1] <- .7; lambda[7:12, 2] <- .7
  observed <- tcrossprod(lambda) + diag(.51, 12); dimnames(observed) <- list(ids, ids)
  metadata <- data.frame(ID = ids, Dimension = rep(c("A", "B"), each = 6))
  args <- list(cosine_sim_matrix = observed, df = metadata, i.per.f = c(A = 4L, B = 4L),
    ants = 4L, max.iter = 2L, max_total_iter = 2L, esem_every = 1L, esem_eval_top_k = 2L,
    max_esem_fits = 3L, esem_cadence_mode = "fixed", semantic_esem_score_mode = "continuous_balanced",
    semantic_reference_policy = "admitted_pool_lower_guard", esem_rng_policy = "candidate",
    dfi_warmup_iters = 0L, pfa_mode = "off", run_pfa_during_search = FALSE,
    semantic_n_sensitivity = FALSE, validation_n_diagnostic = FALSE, final_dddfi = FALSE,
    final_dfi_recalibrate = FALSE, final_equivtest = FALSE, rotation = "oblimin",
    seed = 246L, verbose = FALSE)
  serial <- do.call(ACO_with_ESEM, c(args, list(use_parallel = FALSE, n.cores = 1L)))
  parallel <- do.call(ACO_with_ESEM, c(args, list(use_parallel = TRUE, n.cores = 2L)))
  expect_identical(parallel$best_items, serial$best_items)
  expect_equal(as.numeric(parallel$best_objective), as.numeric(serial$best_objective), tolerance = 1e-12)
  expect_identical(parallel$model_info$semantic_reference$id, serial$model_info$semantic_reference$id)
  expect_equal(NROW(parallel$search_parallel_recoveries), 0)
  expect_gt(parallel$evaluation_telemetry$esem_fits_admissible, 0)
})
