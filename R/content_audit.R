.tg_content_survival <- function(theory_spec, candidates, candidate_status, stage_membership,
    selected_ids, feasibility_evidence) {
  .tg_verify_theory_spec(theory_spec)
  run_id <- .tg_string(stage_membership$run_id, "run_id")
  ids <- candidates$item_id
  if (anyDuplicated(ids) || !identical(ids, candidate_status$item_id) ||
      anyNA(candidate_status$countable_support))
    stop("Content survival requires one status for each committed candidate.", call. = FALSE)
  known_stages <- c("generated", "reviewed", "content_eligible", "prepared", "native_guarded", "native_admitted")
  stages <- c(stage_membership[known_stages], list(selected = selected_ids))
  names(stages) <- c(known_stages, "selected")
  for (stage in stages) {
    if (!is.null(stage) && (!is.character(stage) || anyDuplicated(stage) || !all(stage %in% ids)))
      stop("Audit stage contains duplicate or unknown candidates.", call. = FALSE)
  }
  if (!is.null(stages$native_admitted) && !all(selected_ids %in% stages$native_admitted))
    stop("Selected candidates must belong to observed native admission.", call. = FALSE)
  requirements <- theory_spec$coverage_requirements
  names(requirements) <- vapply(requirements, `[[`, "", "indicator_id")
  supported <- ids[candidate_status$countable_support]
  count_stage <- function(stage, pool) {
    if (is.null(stage)) return(NA_integer_)
    sum(pool %in% stage)
  }
  index <- .tg_indicator_index(theory_spec)
  out <- lapply(names(index), function(id) {
    entry <- index[[id]]
    req <- requirements[[id]]
    generated_pool <- ids[candidates$requested_indicator_id == id]
    support_pool <- intersect(generated_pool, supported)
    requested <- sum(vapply(theory_spec$item_families, function(f)
      if (f$indicator_id == id) f$n_generate else 0L, 0L))
    generated <- count_stage(stages$generated, generated_pool)
    has_review <- !is.null(stages$reviewed)
    evaluated <- function(stage) if (has_review) count_stage(stage, support_pool) else NA_integer_
    supported_n <- evaluated(stages$reviewed)
    eligible <- evaluated(stages$content_eligible)
    # Prepared items can precede theory eligibility; only survivors count downstream.
    prepared <- if (is.null(stages$content_eligible)) NA_integer_ else
      evaluated(if (is.null(stages$prepared)) NULL else intersect(stages$prepared, stages$content_eligible))
    admitted <- evaluated(stages$native_admitted)
    selected <- evaluated(stages$selected)
    minimum <- req$minimum_selected %||% NA_integer_
    observed <- c(generated = generated, content_supported = supported_n, content_eligible = eligible,
      prepared = prepared, native_admitted = admitted, selected = selected)
    if (!is.null(stages$native_guarded))
      observed <- append(observed, c(native_guarded = evaluated(stages$native_guarded)), after = 4L)
    losses <- which(diff(c(requested, observed)) < 0)
    deficit <- if (is.na(minimum) || is.na(selected)) NA_integer_ else max(0L, minimum - selected)
    witness <- if (isTRUE(feasibility_evidence$feasible)) feasibility_evidence$items
    attainability <- if (isTRUE(deficit == 0L)) "attained" else
      if (is.na(admitted) || is.na(minimum)) "not_evaluated" else
        if (admitted < minimum) "certified_unattainable" else
          if (length(witness) && all(witness %in% stages$native_admitted) &&
              sum(support_pool %in% witness) >= minimum) "certified_attainable" else "unknown"
    data.frame(run_id = run_id, domain_id = entry$domain_id, facet_id = entry$facet_id,
      indicator_id = id, requirement = req$requirement %||% NA_character_, minimum_selected = minimum,
      n_requested = requested, n_generated_intended = generated, n_content_supported = supported_n,
      n_content_eligible_supported = eligible, n_prepared_supported = prepared,
      n_native_admitted_supported = admitted, n_selected_supported = selected,
      represented_generated = generated > 0, represented_supported = supported_n > 0,
      represented_admitted = admitted > 0, represented_selected = selected > 0,
      coverage_deficit = deficit, first_observed_loss_stage = if (length(losses))
        names(observed)[losses[[1L]]] else NA_character_, attainability_status = attainability)
  })
  do.call(rbind, out)
}

.tg_evidence_status <- function(contract, native_result, survival, diagnostic_status) {
  .tg_verify_contract_seal(contract)
  selected <- native_result$best_items %||% character()
  status <- contract$candidate_status[match(selected, contract$candidate_status$item_id), , drop = FALSE]
  if (anyNA(status$item_id)) stop("Native result contains an unregistered candidate.", call. = FALSE)
  feasibility <- diagnostic_status$feasibility %||% if (length(selected)) "feasible" else "not_evaluated"
  if (identical(feasibility, "proven_infeasible")) {
    evidence <- diagnostic_status$feasibility_evidence
    quota <- evidence$quota
    failure <- evidence$native_failure
    quota_proof <- identical(names(quota$available), names(quota$required)) &&
      isTRUE(any(quota$available < quota$required))
    native_proof <- (inherits(failure, "semantica_error_joint_constraint_infeasible") &&
      isFALSE(failure$feasibility$feasible)) ||
      (inherits(failure, "semantica_error_preaco_infeasible") &&
        isFALSE(failure$feasibility$joint_duplicate_feasible))
    if (!quota_proof && !native_proof) feasibility <- "not_evaluated"
  }
  supported <- status$item_id[status$countable_support]
  missing <- survival$indicator_id[which(survival$requirement == "mandatory" & survival$coverage_deficit > 0L)]
  conflict <- any(status$binding_exclusion | status$content_status == "conflict")
  content_status <- if (conflict) "conflicting" else if (!length(supported)) "unassessed" else
    if (length(supported) < length(selected) || any(survival$coverage_deficit > 0L, na.rm = TRUE) ||
        anyNA(survival$coverage_deficit[!is.na(survival$requirement)])) "incomplete" else "supported"
  disposition <- if (conflict) "withheld_substantive_conflict" else
    if (feasibility %in% c("blocked", "proven_infeasible")) "blocked" else
      if (!length(selected) || identical(feasibility, "search_unresolved")) "defer_feasibility_unresolved" else
        switch(content_status, unassessed = "defer_insufficient_evidence",
          incomplete = "provisional_content_incomplete", supported = "provisional_content_supported")
  spec <- contract$theory_binding$spec
  nuisances <- lapply(.tg_indicator_index(spec), function(entry) entry$indicator$potential_nuisance_features)
  list(specification = list(status = "validated", theory_fingerprint = contract$theory_fingerprint,
    unresolved_assumptions = spec$unresolved_assumptions, nuisance_hypotheses = nuisances,
    nuisance_effects = "not_established"), feasibility = list(status = feasibility),
    content = list(status = content_status, supported_items = supported,
      represented_indicators = survival$indicator_id[which(survival$represented_selected)],
      missing_required_indicators = missing),
    representation = list(status = diagnostic_status$status %||% "unavailable",
      evidence_type = "embedding_proxy", authority = "descriptive"),
    participant_evidence = "unavailable", empirical_validity = "not_established", disposition = disposition)
}

.tg_admission_trace <- function(run_id, candidates, rule_results) {
  run_id <- .tg_string(run_id, "run_id")
  at <- match(rule_results$item_id, candidates$item_id)
  if (anyNA(at)) stop("Admission trace refers to an unregistered item.", call. = FALSE)
  n <- nrow(rule_results)
  data.frame(run_id = rep(run_id, n), item_id = rule_results$item_id,
    theory_fingerprint = candidates$theory_fingerprint[at], stage = rule_results$stage,
    rule_id = rule_results$rule_id, rule_source = rule_results$rule_source,
    evidence_id = rule_results$evidence_id %||% rep(NA_character_, n),
    observed_value = rule_results$observed_value %||% rep(NA_real_, n),
    cutoff_value = rule_results$cutoff_value %||% rep(NA_real_, n),
    evaluation_status = rule_results$evaluation_status, binding = rule_results$binding,
    candidate_eligible_after_rule = rule_results$candidate_eligible_after_rule,
    reason_code = rule_results$reason_code)
}

.tg_theory_json_payload <- function(spec) {
  .tg_verify_theory_spec(spec)
  payload <- unclass(spec)
  payload$fingerprint <- NULL
  arrays <- c("response_bounds", "unresolved_assumptions", "source_ids", "relevant_contexts",
    "required_content", "excluded_content", "expected_process", "disconfirming_evidence",
    "potential_nuisance_features", "required_features", "excluded_features", "permissible_variations")
  tag_arrays <- function(value) {
    fields <- intersect(names(value), arrays)
    for (field in fields) if (!is.null(value[[field]])) value[[field]] <- I(value[[field]])
    lapply(value, function(x) if (is.list(x)) tag_arrays(x) else x)
  }
  tag_arrays(payload)
}

.tg_write_audit <- function(audit, output_dir) {
  output_dir <- .tg_string(output_dir, "audit output directory")
  if (!dir.create(output_dir, recursive = TRUE, showWarnings = FALSE))
    stop("Supply a new audit directory that can be created.", call. = FALSE)
  json <- list("theory-specification.json" = .tg_theory_json_payload(audit$theory_spec),
    "evidence-status.json" = audit$evidence_status, "terminal-status.json" = audit$terminal)
  tables <- list("candidate-provenance.csv" = audit$candidates,
    "content-evidence.csv" = audit$evidence_ledger, "content-status.csv" = audit$content_status,
    "admission-decision-trace.csv" = audit$admission_trace,
    "content-survival.csv" = audit$survival)
  outputs <- list("optimization-trace.csv" = audit$optimization_trace,
    "optimization-membership.csv" = audit$optimization_membership,
    "finalization-trace.csv" = audit$finalization_trace)
  tables <- c(tables, Filter(Negate(is.null), outputs))
  objects <- Filter(Negate(is.null), list("theory-binding.rds" = audit$theory_binding,
    "archive-forms.rds" = audit$archive_forms, "native-result.rds" = audit$native_result))
  files <- c(names(tables), names(objects), names(json))
  paths <- stats::setNames(file.path(output_dir, files), files)
  for (name in names(tables)) .tg_write_utf8_csv(tables[[name]], paths[[name]])
  for (name in names(objects)) saveRDS(objects[[name]], paths[[name]])
  for (name in names(json)) jsonlite::write_json(json[[name]], paths[[name]], pretty = TRUE,
    auto_unbox = TRUE, null = "null", na = "null")
  paths
}

.tg_form_id <- function(ids) .semantica_object_md5(sort(enc2utf8(ids), method = "radix"))

.tg_record_proposals <- function(run, stage, iteration, vectors, scores) {
  entries <- lapply(seq_along(vectors), function(i) {
    v <- vectors[[i]]
    list(ids = names(v)[v == 1L], score = scores[[i]], stage = stage,
      id = paste(stage, iteration, i, sep = "/"))
  })
  run$proposal_batches[[length(run$proposal_batches) + 1L]] <- entries
  invisible(NULL)
}

.tg_optimization_audit <- function(native_result, contract, evaluated_forms) {
  native <- native_result$advanced$optimization
  pref <- native$objective_context$content_preference
  counts <- native_result$study$selected_counts
  selected <- native_result$best_items
  archives <- native$elite_archive_items %||% list()
  retained <- vapply(archives, .tg_form_id, "")
  proposals <- unlist(evaluated_forms$proposal_batches, recursive = FALSE)
  archived <- lapply(seq_along(archives), function(i) list(ids = archives[[i]],
    score = native$elite_archive_scores[[i]], stage = "final_archive", id = paste0("archive/", i)))
  frames <- c(proposals, archived)
  if (!length(frames)) return(list())
  policy <- if (length(counts)) .semantica_content_policy(native_result$study,
    contract$native_content_pool) else NULL
  trace <- do.call(rbind, lapply(frames, function(entry) {
    tally <- if (!is.null(policy) && length(entry$ids) == policy$length &&
        !anyDuplicated(entry$ids) && is.finite(entry$score))
      .semantica_content_preference(entry$ids, policy)
    form <- .tg_form_id(entry$ids)
    data.frame(run_id = evaluated_forms$run_id, proposal_id = entry$id, stage = entry$stage,
      form_id = form, policy_id = pref$policy_id %||% NA_character_,
      content_evidence_id = contract$native_content_pool$id, form_length = length(entry$ids),
      distinct_supported_indicators = tally$distinct_indicators %||% NA_integer_,
      supported_items = tally$supported_items %||% NA_integer_, native_objective = entry$score,
      semantic_utility = NA_real_, pfa_utility = NA_real_, objective_role = "content_preference",
      archive_status = if (entry$stage == "final_archive") "retained" else
        if (is.null(native_result)) "unavailable" else
          if (form %in% retained) "retained" else "not_retained",
      fallback_status = if (is.null(native_result)) "unavailable" else "none")
  }))
  membership <- do.call(rbind, lapply(frames, function(entry)
    data.frame(run_id = rep(evaluated_forms$run_id, length(entry$ids)),
      proposal_id = rep(entry$id, length(entry$ids)), item_id = entry$ids)))
  finalization <- if (length(selected) && length(evaluated_forms$archive_input)) {
    input <- evaluated_forms$archive_input[[1L]]
    changed <- !setequal(input, selected)
    data.frame(finalization_input_form_id = .tg_form_id(input),
      finalization_output_form_id = .tg_form_id(selected), selection_changed = changed,
      governing_policy = native$archive_selection_mode,
      change_reason = if (changed) "native_content_archive_order" else "retained_archive_incumbent")
  }
  search_scores <- vapply(proposals, `[[`, 0, "score")
  finite_max <- function(x) if (any(is.finite(x))) max(x[is.finite(x)]) else NA_real_
  best_evaluated <- finite_max(search_scores)
  best_retained <- finite_max(native$elite_archive_scores %||% numeric())
  returned <- native$best_objective %||% NA_real_
  comparison <- list(best_evaluated = best_evaluated, best_retained = best_retained,
    returned = returned, global_optimum = "not_established",
    observed_archive_loss = if (is.finite(best_evaluated) && is.finite(best_retained))
      best_evaluated > best_retained + 1e-10 else NA)
  list(optimization_trace = trace, optimization_membership = membership, optimization_comparison = comparison,
    archive_forms = if (!is.null(native_result)) archives,
    finalization_trace = finalization)
}
