# Regression guard only: this is not a complete static effect/RNG analyzer.
test_that("direct RNG calls remain confined to reviewed stochastic code", {
  r_dir <- testthat::test_path("..", "..", "R")
  skip_if_not(dir.exists(r_dir), "R source tree is unavailable to the source-level RNG guard")

  rng_pattern <- paste0(
    "\\b(set\\.seed|sample\\.int|sample|runif|rnorm|rbeta|rgamma|",
    "rbinom|rchisq|rexp|rpois)\\s*\\("
  )
  function_pattern <- "^([.A-Za-z][.A-Za-z0-9_]*)\\s*<-\\s*function\\b"
  allowed <- c(
    "evaluation_broker.R::.semantica_with_task_seed",
    "minimal_pipeline.R::.semantica_run_resolve_seed",
    "analysis_extensions.R::.semantica_bootstrap_semantic_resampling",
    # Respondent resampling uses a registered fixed seed and restores caller RNG.
    "pool_adequacy.R::replicate_alpha",
    # The lexical scanner labels the fixed-form PFA seed with the preceding
    # mean_for helper. The actual draw is scoped by preserve_caller_rng.
    "representation_qualification.R::mean_for",
    "item_generation.R::semantica_wrap",
    "pipeline_core.R::single_rep",
    "pipeline_core.R::compute_esem_parametric_dfi_cutoffs",
    "pipeline_core.R::compute_semantic_approx_dfi_cutoffs",
    "pipeline_core.R::compute_semantic_roc_dfi_cutoffs",
    "pipeline_core.R::estimate_recommended_validation_n",
    "pipeline_core.R::sample_items_with_duplicate_guard",
    "pipeline_core.R::.semantica_sample_factor_items_feasible",
    # Intentional random priorities only when repairing an infeasible proposal;
    # the deterministic joint feasibility gate consumes no RNG.
    "selection_constraints.R::.semantica_constraint_priority_order",
    # Intentional optimizer exploration: only the requested random shortlist
    # slot consumes the caller's optimizer RNG stream. Tested below.
    "pipeline_core.R::.semantica_esem_shortlist",
    "pipeline_core.R::ACO_with_ESEM",
    # The lexical scanner attributes the subsequent legacy fit-seed draw to
    # this latest nested helper. Candidate mode derives seeds without that draw.
    "pipeline_core.R::shortlist",
    "pipeline_core.R::get_final_dfi_cluster"
  )

  observed <- character(0L)
  for (path in sort(list.files(r_dir, pattern = "\\.R$", full.names = TRUE))) {
    lines <- readLines(path, warn = FALSE)
    current <- "<top-level>"
    for (line in lines) {
      fn <- regexec(function_pattern, trimws(line), perl = TRUE)
      hit <- regmatches(trimws(line), fn)[[1L]]
      if (length(hit) >= 2L) current <- hit[[2L]]
      if (grepl(rng_pattern, line, perl = TRUE)) {
        observed <- c(observed, paste0(basename(path), "::", current))
      }
    }
  }
  observed <- unique(observed)
  unexpected <- setdiff(observed, allowed)
  missing_reviewed <- setdiff(allowed, observed)

  expect_identical(
    unexpected,
    character(0L),
    info = paste(
      "New direct RNG use requires classification as intentional stochasticity,",
      "task-local seed infrastructure, or incidental RNG before it is allowed."
    )
  )
  expect_identical(
    missing_reviewed,
    character(0L),
    info = "Update the reviewed RNG allow-list when intentional stochastic code is removed or renamed."
  )
})

test_that("fixed-form qualification restores caller RNG even when fitting fails", {
  withr::local_preserve_seed()
  set.seed(123L, kind = "L'Ecuyer-CMRG", normal.kind = "Inversion",
           sample.kind = "Rejection")
  caller_kind <- RNGkind()
  caller_seed <- .Random.seed
  local_mocked_bindings(
    compute_pfa_diagnostics = function(...) {
      expect_identical(RNGkind(), c("Mersenne-Twister", "Inversion", "Rejection"))
      stats::runif(1L)
      stop("Injected fit failure")
    },
    .package = "SEMANTICA"
  )

  ids <- letters[1:4]
  vectors <- diag(length(ids))
  rownames(vectors) <- ids
  items <- data.frame(item_id = ids, construct = rep(c("A", "B"), each = 2L),
                      context = rep(c("work", "home"), times = 2L))
  expect_error(SEMANTICA:::.redesign_cue_fit(vectors, items, list(fixed = ids)),
               "Injected fit failure")
  expect_identical(RNGkind(), caller_kind)
  expect_identical(.Random.seed, caller_seed)
})

test_that("shortlist exploration consumes RNG only for eligible requested exploration", {
  withr::local_preserve_seed()
  shortlist <- SEMANTICA:::.semantica_esem_shortlist
  scores <- c(10, 9, 8, 7, 6)
  set.seed(20261021)
  before <- .Random.seed
  expect_identical(shortlist(scores, 2L, 0L), c(1L, 2L))
  expect_identical(.Random.seed, before)

  exploratory <- shortlist(scores, 2L, 1L)
  expect_identical(exploratory[1], 1L)
  expect_true(exploratory[2] %in% 3:5)
  expect_false(identical(.Random.seed, before))
  set.seed(20261021)
  expect_identical(shortlist(scores, 2L, 1L), exploratory)

  solutions <- list(c(1, 0, 0), c(0, 1, 0), c(1, 0, 0), c(0, 0, 1), c(0, 0, 1))
  expect_identical(shortlist(scores, 2L, 1L, solutions), c(1L, 4L))
  solutions[4:5] <- solutions[1:2]
  before <- .Random.seed
  expect_identical(shortlist(scores, 2L, 1L, solutions), c(1L, 2L))
  expect_identical(.Random.seed, before)

  # Opt-in candidate policy isolates exploration from proposal randomness.
  solutions <- list(c(1, 0, 0), c(0, 1, 0), c(1, 0, 0), c(0, 0, 1), c(0, 0, 1))
  before <- .Random.seed
  selected <- SEMANTICA:::.semantica_with_task_seed(123L,
    shortlist(scores, 2L, 1L, solutions, policy = "distinct"))
  expect_identical(.Random.seed, before)
  expect_identical(selected, SEMANTICA:::.semantica_with_task_seed(123L,
    shortlist(scores, 2L, 1L, solutions, policy = "distinct")))
})
