# Common, post-selection measurements. No model fitting or provider requests.
hexaco_reference_state <- function(result) {
  a <- result$advanced; f <- a$optimization$esem_result
  if (is.null(a)) return("not_assessed")
  if (!isTRUE(f$admissible) || !isTRUE(f$converged)) return("unavailable")
  d <- a$structural_guard$diagnostics$criteria
  fields <- c("criterion", "constraint_active", "state", "passed")
  if (!is.data.frame(d) || !all(fields %in% names(d))) return("unavailable")
  d <- d[d$criterion != "converged" & d$constraint_active %in% TRUE, , drop = FALSE]
  if (!nrow(d)) return("not_assessed")
  if (anyNA(d$state) || any(d$state == "unavailable")) return("unavailable")
  if (all(d$passed %in% TRUE)) "met" else "not_met"
}

hexaco_search_metrics <- function(opt) {
  number <- function(x) if (is.numeric(x) && length(x) == 1L && is.finite(x)) unname(x) else NA_real_
  good <- number(opt$esem_checkpoint_successes); bad <- number(opt$esem_checkpoint_failures)
  checkpoints <- good + bad
  weights <- opt$esem_search_reliability$effective_weight
  weights <- weights[is.finite(weights)]
  p <- opt$pheromone_pressure
  clones <- if (is.data.frame(p)) p$largest_clone_share else NULL
  clones <- clones[is.finite(clones)]
  crowded <- if (is.data.frame(p) && all(c("ranked_elite_forms", "ranked_elite_slots") %in% names(p)))
    p$ranked_elite_forms < p$ranked_elite_slots else NULL
  list(search_esem_checkpoints = checkpoints, search_esem_usable_checkpoints = good,
    search_esem_fallback_checkpoints = bad,
    search_esem_fallback_rate = if (is.finite(checkpoints) && checkpoints > 0) bad/checkpoints else NA_real_,
    search_esem_weight_last = if (length(weights)) tail(weights, 1L) else NA_real_,
    search_esem_admissible_candidates = number(opt$evaluation_telemetry$esem_fits_admissible),
    search_esem_unique_candidates = number(opt$evaluation_telemetry$esem_unique_candidates),
    search_pressure_updates = if (is.data.frame(p)) nrow(p) else NA_real_,
    search_clone_share_mean = if (length(clones)) mean(clones) else NA_real_,
    search_clone_share_max = if (length(clones)) max(clones) else NA_real_,
    search_crowded_elite_updates = if (length(crowded) && !anyNA(crowded)) sum(crowded) else NA_real_,
    search_final_selection_mode = if (is.null(opt$archive_selection_mode)) "unavailable" else opt$archive_selection_mode,
    search_termination_reason = if (is.null(opt$termination_reason)) "unavailable" else opt$termination_reason)
}

hexaco_continuous_metrics <- function(result) {
  a <- result$advanced; opt <- a$optimization; fit <- opt$esem_result
  number <- function(x) if (is.numeric(x) && length(x) == 1L && is.finite(x)) unname(x) else NA_real_
  components <- c(strength = NA_real_, separation = NA_real_, structure = NA_real_, reconstruction = NA_real_)
  u <- fit$continuous_utility; error <- ""
  usable <- isTRUE(fit$admissible) && isTRUE(fit$converged)
  if (usable && (is.null(u) || any(!is.finite(u$components[names(components)])))) {
    u <- tryCatch(SEMANTICA:::extract_and_score_esem(opt$esem_fit, opt$esem_cor_matrix,
      a$factor_assignment[a$best_items], unique(unname(a$factor_assignment[a$best_items])),
      score_mode = "continuous_balanced")$continuous_utility,
      error = function(e) { error <<- conditionMessage(e); NULL })
  }
  if (usable && isTRUE(u$available)) components[] <- u$components[names(components)]
  sdg <- if (usable) fit$structure_diagnostics else NULL
  coverage <- a$content_coverage; telemetry <- opt$evaluation_telemetry
  values <- c(setNames(as.list(components), paste0("common_", names(components))),
    list(common_reconstruction_raw = if (usable) number(u$reconstruction_r2) else NA_real_,
      common_reconstruction_residual_ss = if (usable) number(u$residual_ss) else NA_real_,
      common_reconstruction_baseline_ss = if (usable) number(u$baseline_ss) else NA_real_,
      common_semantic = number(a$semantic_score), common_pfa = number(a$pfa_score),
      common_mean_primary_loading = number(sdg$mean_primary_loading),
      common_mean_cross_loading = number(sdg$mean_max_cross_loading),
      common_dominance = number(sdg$correct_dominance),
      common_max_abs_factor_correlation = number(sdg$latent_cor_max),
      common_facet_coverage = number(coverage$facet_coverage),
      common_redundancy_control = number(coverage$redundancy_control),
      common_within_mean_shift = number(coverage$within_mean_abs_shift),
      common_within_dispersion_shift = number(coverage$within_dispersion_abs_shift),
      archive_esem_fits_started = number(telemetry$archive_esem_fits_started),
      final_esem_fits_started = number(telemetry$final_esem_fits_started),
      search_dfi_fits_started = number(telemetry$dfi_fits_started),
      search_solver_attempts_observed = number(telemetry$esem_solver_attempts_observed)))
  jobs <- vapply(telemetry[c("esem_fits_started", "archive_esem_fits_started", "final_esem_fits_started")], number, numeric(1L))
  values$total_esem_jobs_started <- if (length(jobs) == 3L && all(is.finite(jobs))) sum(jobs) else NA_real_
  values <- c(values, hexaco_search_metrics(opt))
  values$reference_state <- hexaco_reference_state(result)
  values$common_metrics_status <- if (nzchar(error)) "extraction_error" else
    if (!usable) "unavailable_final_esem" else if (all(is.finite(components))) "available" else "incomplete"
  values$common_metrics_error <- error
  values
}

hexaco_stored_metrics <- function(outcome) {
  if (is.null(outcome$common_metrics)) return(hexaco_continuous_metrics(outcome$result))
  values <- hexaco_continuous_metrics(NULL)
  search <- hexaco_search_metrics(outcome$result$advanced$optimization)
  values[names(search)] <- search
  stored <- outcome$common_metrics
  for (field in intersect(names(values), names(stored))) values[[field]] <- stored[[field]]
  if (!"reference_state" %in% names(stored)) values$reference_state <- hexaco_reference_state(outcome$result)
  values
}

# Raw reports are retained after selection and are not fed back into the search.
hexaco_continuous_tables <- function(result) {
  a <- result$advanced; opt <- a$optimization
  aligned <- if (isTRUE(opt$esem_result$admissible) && !is.null(opt$esem_fit)) tryCatch(
    SEMANTICA:::extract_aligned_esem_solution(opt$esem_fit, a$factor_assignment[a$best_items],
      unique(unname(a$factor_assignment[a$best_items]))), error = function(e) NULL) else NULL
  list(loadings = aligned$lambda, factor_correlations = aligned$psi,
    item_diagnostics = opt$esem_result$structure_diagnostics$item_diagnostics,
    factor_diagnostics = opt$esem_result$structure_diagnostics$factor_diagnostics,
    reference_criteria = a$structural_guard$diagnostics$criteria,
    content_coverage = a$content_coverage, matrix_repair = a$matrix_repair_diagnostics,
    search_weights = opt$esem_search_reliability, search_coverage = opt$esem_checkpoint_coverage,
    search_pressure = opt$pheromone_pressure, esem_events = opt$evaluation_telemetry$esem_events,
    interpretation = "Embedding-derived proxy outcomes; no human-correlation recovery is assessed.")
}

hexaco_common_comparisons <- function(runs, conditions, reference) {
  stopifnot(reference %in% conditions$condition_id)
  ready <- all(conditions$comparison_status == "planned_collection_complete")
  metrics <- grep("^common_", names(runs), value = TRUE)
  metrics <- metrics[vapply(runs[metrics], is.numeric, logical(1L))]
  pairs <- expand.grid(condition_id = setdiff(conditions$condition_id, reference), metric = metrics,
    stringsAsFactors = FALSE)
  rows <- lapply(seq_len(nrow(pairs)), function(i) {
    row <- pairs[i, ]; metric <- row$metric
    x <- runs[[metric]][runs$condition_id == row$condition_id]
    y <- runs[[metric]][runs$condition_id == reference]
    x <- x[is.finite(x)]; y <- y[is.finite(y)]
    data.frame(condition_id = row$condition_id, reference = reference, metric = metric,
      n_available = length(x), reference_n_available = length(y),
      mean_difference = if (length(x) && length(y)) mean(x) - mean(y) else NA_real_,
      mcse_difference = if (length(x) > 1L && length(y) > 1L)
        sqrt(stats::var(x)/length(x) + stats::var(y)/length(y)) else NA_real_,
      collection_status = if (ready) "complete_collection" else "partial_or_unresolved_collection",
      interpretation = "Available-case descriptive difference; report availability/yield separately; no universal winner.")
  })
  do.call(rbind, rows)
}
