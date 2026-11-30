# Definitions only. Sourcing does not load models, fit, or contact providers.
benchmark_hash <- function(x) {
  p <- tempfile(); on.exit(unlink(p), add = TRUE)
  saveRDS(x, p, version = 3L); unname(tools::md5sum(p))
}
benchmark_weights <- function() {
  x <- rbind(expand.grid(esem_weight = c(0, .25, .5, .75),
    pfa_weight = c(0, .25, .5, .75, 1)),
    data.frame(esem_weight = c(1/3, .5), pfa_weight = c(.5, .2)))
  x$condition_id <- sprintf("W%02d", seq_len(nrow(x)))
  x$nominal_semantic <- (1-x$esem_weight)*(1-x$pfa_weight)
  x$nominal_pfa <- (1-x$esem_weight)*x$pfa_weight; x$nominal_esem <- x$esem_weight
  x
}
benchmark_policy <- function() list(schema = "semantica-benchmark-2", seed = 20261018L,
  reference = "W22", delta_Q = .02, sensitivity_margins = c(.01, .05), alpha = .05,
  family_weighting = "equal_family_equal_instrument", missing_review = "not_assessed",
  uncertain_content = "withheld_uncertain", wall_seconds = 3600, workers = 1L,
  pilot_starts = 2L, bootstrap_reps = 2000L, min_instruments_per_family = 2L,
  precision_half_width = .02, power_difference = .05, power_target = .80,
  families = c("personality", "affect_wellbeing", "attitudes", "occupational", "motivation_self_regulation"),
  scope = "registered_reflective_self_report_tasks", final_allocation = NULL)
benchmark_models <- function() list(backend = "unsloth", chat_model = "unsloth/Qwen3.5-4B-GGUF",
  embed_backend = "unsloth_embeddings", embed_model = "nomic-ai/nomic-embed-text-v1.5-GGUF",
  api_key_env = "UNSLOTH_API_KEY", embed_api_key_env = "UNSLOTH_API_KEY",
  base_url = "http://127.0.0.1:8888", embed_base_url = "http://127.0.0.1:8888")
benchmark_with_stream <- function(state, code) {
  kind <- RNGkind(); prior <- get0(".Random.seed", .GlobalEnv, inherits = FALSE)
  on.exit({do.call(RNGkind, as.list(kind)); if (is.null(prior)) {
    if (exists(".Random.seed", .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)
  } else assign(".Random.seed", prior, .GlobalEnv)}, add = TRUE)
  RNGkind("L'Ecuyer-CMRG")
  if (length(state) == 1L) set.seed(as.integer(state)) else assign(".Random.seed", state, .GlobalEnv)
  force(code)
}
benchmark_streams <- function(n, seed) benchmark_with_stream(seed, {
  out <- vector("list", n); state <- .Random.seed
  for (i in seq_len(n)) {out[[i]] <- state; state <- parallel::nextRNGStream(state)}
  out
})
benchmark_sources <- function() tools::md5sum(c("DESCRIPTION", "NAMESPACE",
  sort(list.files("R", "\\.[Rr]$", full.names = TRUE)),
  sort(list.files("examples", "^semantica-benchmark-.*\\.R$", full.names = TRUE)),
  "examples/hexaco-simulation-config.R", "inst/benchmarks/validation-benchmark.R",
  if(file.exists("examples/semantica-benchmark-open-issues.csv")) "examples/semantica-benchmark-open-issues.csv"))
benchmark_environment <- function() {
  packages<-c("SEMANTICA","lavaan","Matrix","GPArotation","psych","callr","pkgload","parallelly","testthat")
  list(r_version=R.version.string,architecture=R.version$arch,os=Sys.info()["sysname"],
    logical_cores=parallel::detectCores(),blas=extSoftVersion()["BLAS"],
    packages=setNames(vapply(packages,function(p) if(requireNamespace(p,quietly=TRUE)) as.character(utils::packageVersion(p)) else "not_installed",character(1)),packages),
    model_server_load="not_measured; record separately for E3")
}
benchmark_package_assurance_sources <- function() tools::md5sum(c("DESCRIPTION","NAMESPACE",
  sort(list.files("R","\\.[Rr]$",full.names=TRUE)),
  "tests/testthat/test-prepared-inputs.R","tests/testthat/fixtures/benchmark-prepared-C01.rds"))
benchmark_common_arguments <- function(task, condition = "W22", engineering = FALSE) {
  selected <- task$selected_counts
  pool <- if(!is.null(task$candidate_counts)) max(task$candidate_counts) else max(table(task$items$factor))
  a <- list(scale_name = task$task_id, scale_description = task$description,
    factors = task$factors,
    item_counts = SEMANTICA::semantica_item_count_config(pool = as.integer(pool), selected = selected),
    generation = SEMANTICA::semantica_generation_config(language = task$language,
      temperature = .4, overgenerate = 1.5, pool_topup = FALSE, pool_topup_max_rounds = 0L,
      structured_output = "numbered", prompt_history = "omit", history_dedup = "lexical"),
    quality = SEMANTICA::semantica_quality_config(cohesion_retention = 1,
      content_alignment_mode = "guard", psychometric_guard_action = "final_constraint",
      final_structure_repair = TRUE, final_structure_repair_candidates_per_factor = as.integer(pool)),
    esem = SEMANTICA::semantica_esem_config(score_mode = "structure_weighted", cadence_mode = "fixed",
      rotation = if (length(task$factors) == 1L) "none" else "geomin",
      rotation_args = if (length(task$factors) == 1L) list() else list(geomin.epsilon = .5)),
    fit_calibration = SEMANTICA::semantica_fit_calibration_config(mode = "semantic_approx_dfi",
      search_reps = 150L, strategy = "fixed", bootstrap_candidates = 3L, fallback_policy = "requested_only"),
    diagnostics = SEMANTICA::semantica_diagnostics_config(final_fit = "off"),
    resources = SEMANTICA::semantica_resource_config(cpu_cores = 1L),
    compute = SEMANTICA::semantica_compute_config(retain_embeddings = TRUE),
    ants = 90L, search_patience = 50L, max_total_iter = 100L, max_esem_fits = 300L,
    esem_failure_policy = "semantic_fallback", uncalibrated_esem_policy = "fail_early",
    plots = "none", checkpoint_on_exit = TRUE, verbose = FALSE)
  w <- benchmark_weights(); row <- w[match(condition, w$condition_id), ]
  if (!condition %in% w$condition_id) stop("Unknown controlled weight condition.")
  a$esem_weight <- row$esem_weight; a$run_esem_during_search <- row$esem_weight > 0
  a$pfa <- SEMANTICA::semantica_pfa_config(mode = "objective", weight = row$pfa_weight,
    during_search = TRUE, every = 1L, rotation = if (length(task$factors) == 1L) "none" else "promax")
  if (engineering) {
    a$ants <- 4L; a$search_patience <- 4L; a$max_total_iter <- 4L; a$max_esem_fits <- 16L
  }
  a
}

# Resolve the actual public default with its native argument-construction path.
# This is a pure extractor, not a mock of execution or a production namespace patch.
benchmark_public_arguments <- function(task, seed = 1L) {
  f <- SEMANTICA::semantica_run
  e <- new.env(parent = environment(f))
  e$semantica_run_custom <- function(...) list(advanced = list(reproducibility = list()), captured_args = list(...))
  environment(f) <- e
  result <- f(task$task_id, task$description, task$factors,
    pool_items = as.integer(if(!is.null(task$candidate_counts)) max(task$candidate_counts) else max(table(task$items$factor))), selected_items = task$selected_counts,
    llm = "ollama", seed = seed, verbose = FALSE, workers = 1L, language = task$language)
  result$captured_args
}
