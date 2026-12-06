# E3 research wrapper adapted from the bound candidate sample-free selector.
e3_rev2_select <- function(selection, method, caps, seed, destination, evaluator, sentinel) {
  stopifnot(identical(names(selection), c("task", "similarity")),
    method %in% c("exact", "aco", "greedy", "random"), !sentinel || method == "aco")
  task <- selection$task
  df <- transform(task$items, ID = item_id, Dimension = factor, item = item_text)
  matrix <- selection$similarity
  args <- list(cosine_sim_matrix = matrix, df = df, i.per.f = task$selected_counts,
    redundancy = SEMANTICA::semantica_redundancy_policy(), facet_constraint_mode = "presence",
    preaco_min_slack = 0L, preaco_feasibility_action = "stop", psychometric_guard_action = "report_only",
    run_esem_during_search = FALSE, esem_weight = 0, pfa_mode = "off", dfi_warmup_iters = 0L,
    dfi_mode = "heuristic_semantic", final_equivtest = FALSE, final_structure_repair = FALSE,
    final_selection_mode = "scalar", semantic_n_sensitivity = FALSE, validation_n_diagnostic = FALSE,
    use_parallel = FALSE, n.cores = 1L, seed = seed, verbose = FALSE)
  start <- proc.time()[["elapsed"]]
  if (method == "aco") {
    args$dfi_warmup_iters <- caps$warmup_passes
    trace_dir <- file.path(destination, "trace")
    withr::local_options(list(SEMANTICA.candidate_trace_dir = trace_dir))
    fit <- do.call(SEMANTICA::ACO_with_ESEM, c(args, list(ants = caps$ants,
      max.iter = caps$search_iterations, max_total_iter = caps$search_iterations, max_esem_fits = 1L)))
    ids <- fit$best_items
    telemetry <- fit$evaluation_telemetry
    search_fits <- telemetry$esem_fits_started
    final_fits <- telemetry$archive_esem_fits_started + telemetry$final_esem_fits_started
    warmup <- fit$dfi_calibration_path$warmup_telemetry
    stopifnot(is.data.frame(warmup), nrow(warmup) == caps$warmup_passes)
    native_schedule <- list(search_iterations = fit$total_iterations,
      warmup_evaluations = sum(warmup$proposals),
      warmup_evaluation_errors = sum(warmup$evaluation_errors),
      search_evaluations = fit$performance$candidate_evaluations)
    scored_keys <- character()
    archived_keys <- vapply(fit$elite_archive_items, e3_key, character(1L))
    eligible <- fit$eligible_items
    audited_legal <- NULL
    tied <- FALSE
  } else {
    forms <- e3_rev2_forms(task, caps$forms)
    audit <- do.call(SEMANTICA::semantica_audit_solutions, c(args, list(solutions = forms,
      stage = "proposal", execute = TRUE, max_forms = caps$forms, max_new_esem_fits = 0L)))
    legal <- audit$results[audit$results$native_legal, , drop = FALSE]
    if (!nrow(legal)) stop("Native admission reported no auditable legal forms.")
    if (any(!is.finite(legal$proposal_score))) stop("Observable scores are unavailable for legal forms.")
    scores <- setNames(legal$proposal_score, legal$solution_id)
    candidates <- forms[names(scores)]
    ranked <- order(-scores, names(scores), method = "radix")
    chosen <- switch(method,
      exact = names(scores)[ranked[1L]],
      random = benchmark_with_stream(benchmark_streams(1L, seed)[[1L]], sample(names(scores), 1L)),
      greedy = {
        # Deterministic coordinate improvement through legal one-item swaps.
        # Use the same native scores as the exact comparison.
        current <- names(candidates)[1L]
        for (i in seq_len(caps$iterations)) {
          neighbor <- names(candidates)[vapply(candidates, function(ids)
            length(setdiff(ids, candidates[[current]])) == 1L, logical(1L))]
          better <- neighbor[scores[neighbor] > scores[[current]]]
          if (!length(better)) break
          current <- better[order(-scores[better], better, method = "radix")[1L]]
        }
        current
      })
    ids <- candidates[[chosen]]
    tied <- method == "exact" && sum(scores == scores[[chosen]]) > 1L
    eligible <- audit$admission$eligible_items
    search_fits <- final_fits <- 0L
    native_schedule <- NULL
    scored_keys <- names(scores)
    audited_legal <- names(candidates)
    archived_keys <- character()
  }
  assignment <- setNames(task$items$factor, task$items$item_id)
  pfa <- SEMANTICA:::compute_pfa_diagnostics(matrix[ids, ids, drop = FALSE],
    assignment[ids], names(task$factors), extraction = evaluator$final_extraction,
    rotation = evaluator$rotation, min_loading = evaluator$min_loading,
    min_margin = evaluator$min_margin)
  gate <- SEMANTICA::semantica_pfa_gate(pfa)
  list(status = "completed", provisional = ids, shortlist = list(ids),
    recommended = if (!tied && identical(gate, "advance")) ids else character(),
    structural_gate = gate, unresolved_exact_tie = tied, eligible_items = eligible,
    audited_legal = audited_legal, scored_keys = scored_keys, archived_keys = archived_keys,
    trace_complete = FALSE, visited = length(scored_keys), proposal_slots = 0L,
    native_proposal_schedule = native_schedule, search_esem = search_fits, final_esem = final_fits,
    cap_breach = search_fits > caps$search_esem_jobs ||
      final_fits > caps$final_esem_jobs, seconds = proc.time()[["elapsed"]] - start)
}
