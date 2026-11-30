test_that("ARI has the standard chance-adjusted reference values", {
  expect_equal(.semantica_adjusted_rand_index(c(1, 1, 2, 2), c(1, 2, 1, 2))$value, -.5)
  expect_equal(.semantica_adjusted_rand_index(c(1, 1, 2, 2), rep(1, 4))$value, 0)
  expect_equal(.semantica_adjusted_rand_index(1:4, rep(1, 4))$value, 0)
})

test_that("axis assignment matches exhaustive permutations", {
  permutations <- function(x) {
    if (length(x) == 1L) return(matrix(x, 1))
    do.call(rbind, lapply(x, function(i) cbind(i, permutations(setdiff(x, i)))))
  }
  withr::local_seed(705)
  perm <- permutations(1:5)
  for (trial in 1:10) {
    scores <- matrix(runif(25), 5)
    oracle <- max(apply(perm, 1, function(p) sum(scores[cbind(1:5, p)])))
    result <- .semantica_solve_factor_assignment(scores)
    expect_equal(result$score, oracle)
    expect_true(result$unique)
  }
})

test_that("PFA uses optimal alignment and is invariant to axis permutations/signs", {
  ids <- paste0("i", 1:8)
  assignment <- setNames(rep(c("A", "B"), each = 4), ids)
  loadings <- rbind(matrix(rep(c(.65, .60), 4), 4, byrow = TRUE),
                    matrix(rep(c(.62, .10), 4), 4, byrow = TRUE))
  dimnames(loadings) <- list(ids, c("x", "y"))
  local_mocked_bindings(extract_pfa_loadings = function(...) list(
    loadings = loadings, phi = diag(2), extraction = "principal", rotation = "none"),
    .package = "SEMANTICA")
  evaluate <- function() {
    m <- diag(8); dimnames(m) <- list(ids, ids)
    compute_pfa_diagnostics(m, assignment, c("A", "B"), rotation = "none")
  }
  original <- evaluate()
  expect_equal(unname(original$factor_mapping), c(2L, 1L))
  expect_equal(original$alignment$score, 1.22)
  expect_true(original$alignment$globally_optimal)
  expect_true(original$alignment$unique)
  loadings <- sweep(loadings[, 2:1], 2, c(-1, 1), `*`)
  changed <- evaluate()
  expect_equal(changed$score, original$score)
  expect_equal(changed$item_diagnostics$primary_loading, original$item_diagnostics$primary_loading)
})

test_that("PFA ties remain ambiguous under column order and tiny perturbations", {
  ids <- paste0("i", 1:8)
  assignment <- setNames(rep(c("A", "B"), each = 4), ids)
  loadings <- matrix(.05, 8, 2, dimnames = list(ids, c("x", "y")))
  loadings[cbind(1:8, rep(1:2, each = 4))] <- .7
  local_mocked_bindings(extract_pfa_loadings = function(...) list(
    loadings = loadings, phi = diag(2), extraction = "principal", rotation = "none"),
    .package = "SEMANTICA")
  m <- diag(8); dimnames(m) <- list(ids, ids)
  for (delta in c(-1e-9, 0, 1e-9)) {
    loadings[4, ] <- c(.3 + delta, .3)
    for (columns in list(1:2, 2:1)) {
      loadings <- loadings[, columns]
      p <- compute_pfa_diagnostics(m, assignment, c("A", "B"), rotation = "none")
      expect_false(p$available)
      expect_identical(p$availability, "ambiguous")
      expect_equal(p$ambiguous_item_count, 1)
      expect_equal(p$partition_quality_score, 0)
      expect_equal(p$score, 0)
    }
  }
  tied <- .semantica_solve_factor_assignment(matrix(1, 3, 3))
  expect_false(tied$unique)
})

test_that("guards distinguish computed unresolved alignment from missing evidence", {
  x <- data.frame(ID = c("a", "b"), type = "F",
    semantica_factor_clear_mismatch = NA,
    semantica_factor_clear_mismatch_centered = NA)
  guard <- function() .semantica_preaco_guard_mask(x, content_alignment_mode = "guard")
  expect_error(guard(), class = "semantica_error_content_guard_unavailable")
  x$semantica_factor_alignment_status <- c("clear_mismatch", "alignment_unresolved")
  expect_identical(unname(guard()$pass), c(FALSE, TRUE))
  x$semantica_factor_alignment_status[2] <- "unavailable"
  x$semantica_factor_clear_mismatch <- FALSE
  x$semantica_factor_clear_mismatch_centered <- FALSE
  expect_error(guard(), class = "semantica_error_content_guard_unavailable")
})

test_that("near-exact duplicates form global groups independent of domain labels", {
  m <- matrix(c(1, 1, 1, 1), 2, dimnames = list(c("a", "b"), c("a", "b")))
  groups <- identify_duplicate_clusters(m, rownames(m), factor_assignment = c(a = "A", b = "B"))
  expect_equal(groups$n_clusters, 1)
  expect_equal(groups$n_exact_pairs, 1)
  out <- .semantica_facet_constraint_diagnostics(c("a", "b"), c(a = "A", b = "B"),
    i_per_f = c(A = 1, B = 1), mode = "soft", duplicate_cluster_id = groups$item_cluster)
  expect_false(out$passed)
  expect_match(out$reasons, "duplicate")
  joint <- .semantica_joint_pool_selection(list(A = "a", B = "b"), c(A = 1, B = 1), groups$item_cluster)
  expect_false(joint$feasible)
  expect_equal(sum(joint$unfilled_domain_slots), 1)
  expect_equal(sum(joint$unfilled_domain_slots > 0), 1)
  # This is one minimal augmentation allocation, not evidence that one domain
  # uniquely caused the shared-duplicate conflict.
  m <- diag(3); dimnames(m) <- list(c("a", "b", "c"), c("a", "b", "c"))
  m["a", "b"] <- m["b", "a"] <- 1
  metadata <- data.frame(ID = c("a", "b", "c"), type = c("A", "B", "B"))
  gate <- .semantica_preaco_pool_gate(m[1:2, 1:2], metadata[1:2, ], c(A = 1, B = 1),
    min_slack = 0L, cohesion_retention = 1, content_alignment_mode = "off", polarity_action = "off")
  expect_false(gate$feasible)
  expect_equal(sum(gate$table$recommended_additional), 1)
})

test_that("joint flow agrees with exhaustive feasible-subset enumeration", {
  withr::local_seed(704)
  ids <- letters[1:8]
  pools <- list(A = ids[1:4], B = ids[5:8])
  assignment <- setNames(rep(c("A", "B"), each = 4), ids)
  facets <- setNames(rep(c("f1", "f1", "f2", "f2"), 2), ids)
  blueprint <- list(A = c("f1", "f2"), B = c("f1", "f2"))
  for (trial in 1:20) {
    clusters <- setNames(sample(c(NA, "d1", "d2", "d3"), 8, TRUE), ids)
    for (quota in 2:3) for (mode in c("soft", "presence", "balanced")) {
      targets <- c(A = quota, B = quota)
      subsets <- expand.grid(a = seq_len(choose(4, quota)), b = seq_len(choose(4, quota)))
      aa <- combn(pools$A, quota, simplify = FALSE); bb <- combn(pools$B, quota, simplify = FALSE)
      valid <- function(selected) {
        g <- clusters[selected]; g <- g[!is.na(g)]
        if (anyDuplicated(g)) return(FALSE)
        if (mode == "soft") return(TRUE)
        all(vapply(pools, function(pool) {
          n <- table(factor(facets[intersect(selected, pool)], levels = c("f1", "f2")))
          all(n >= 1) && (mode != "balanced" || diff(range(n)) <= 1)
        }, logical(1)))
      }
      oracle <- any(vapply(seq_len(nrow(subsets)), function(i)
        valid(c(aa[[subsets$a[i]]], bb[[subsets$b[i]]])), logical(1)))
      before <- .Random.seed
      result <- .semantica_joint_pool_selection(pools, targets, clusters, facets, blueprint, mode)
      expect_identical(.Random.seed, before)
      expect_identical(result$feasible, oracle)
      if (oracle) {
        expect_length(result$items, 2 * quota)
        expect_true(valid(result$items))
        sampled <- .semantica_joint_pool_selection(pools, targets, clusters,
          facets, blueprint, mode, probs = setNames(seq_along(ids), ids))
        expect_true(sampled$feasible)
        expect_true(valid(sampled$items))
      }
    }
  }
})

test_that("stale and unversioned scores cannot enter the current objective cache", {
  cache <- new.env(parent = emptyenv())
  assign("old", list(score = 1), cache)
  expect_null(cache_get(cache, "old"))
  cache_set(cache, "new", list(score = .5))
  expect_equal(cache_get(cache, "new")$score, .5)
  value <- get("new", cache); attr(value, "objective_schema") <- "old-version"
  assign("new", value, cache)
  expect_null(cache_get(cache, "new"))
})

test_that("wide balance intervals and global duplicates match an exhaustive oracle", {
  withr::local_seed(706)
  ids <- letters[1:12]; pools <- list(A = ids[1:6], B = ids[7:12])
  facets <- setNames(rep(c("f1", "f1", "f1", "f1", "f2", "f2"), 2), ids)
  blueprint <- list(A = c("f1", "f2"), B = c("f1", "f2"))
  aa <- combn(pools$A, 4, simplify = FALSE); bb <- combn(pools$B, 4, simplify = FALSE)
  for (trial in 1:10) for (imbalance in c(0L, 2L)) {
    clusters <- setNames(sample(c(rep(NA, 5), "d1", "d2"), 12, TRUE), ids)
    valid <- function(selected) {
      g <- clusters[selected]; g <- g[!is.na(g)]
      !anyDuplicated(g) && all(vapply(pools, function(pool) {
        n <- table(factor(facets[intersect(selected, pool)], levels = c("f1", "f2")))
        all(n >= 1) && diff(range(n)) <= imbalance
      }, logical(1)))
    }
    oracle <- any(vapply(aa, function(a) any(vapply(bb, function(b) valid(c(a, b)), logical(1))), logical(1)))
    result <- .semantica_joint_pool_selection(pools, c(A = 4, B = 4), clusters,
      facets, blueprint, "balanced", max_imbalance = imbalance)
    expect_identical(result$feasible, oracle)
    if (oracle) expect_true(valid(result$items))
  }
})

test_that("weighted feasibility repair backtracks without sacrificing required domains", {
  pools <- list(A = c("a1", "a2"), B = "b1")
  clusters <- c(a1 = "shared", a2 = NA, b1 = "shared")
  weights <- c(a1 = 1e12, a2 = 1, b1 = 1)
  result <- withr::with_seed(707, .semantica_joint_pool_selection(
    pools, c(A = 1, B = 1), clusters, probs = weights))
  expect_true(result$feasible)
  expect_setequal(result$items, c("a2", "b1"))
  repeat_result <- withr::with_seed(707, .semantica_joint_pool_selection(
    pools, c(A = 1, B = 1), clusters, probs = weights))
  expect_identical(result$items, repeat_result$items)
})
