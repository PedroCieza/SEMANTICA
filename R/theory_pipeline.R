.tg_run_prepared <- function(contract, prepared_inputs, native_args, run_id, audit_dir) {
  .tg_validate_contract(contract, prepared_inputs)
  run_id <- .tg_string(run_id, "run_id")
  audit_dir <- .tg_string(audit_dir, "audit output directory")
  if (file.exists(audit_dir) || dir.exists(audit_dir))
    stop("Supply a new audit directory that can be created.", call. = FALSE)
  if (!is.list(native_args) || (length(native_args) &&
      (!.redesign_text(names(native_args), length(native_args)) || anyDuplicated(names(native_args)))))
    stop("Supply named native semantica_run_custom arguments.", call. = FALSE)
  blocked_args <- c("study", "prepared_inputs", "factors", "compute", "validation_data",
    "validation_ordered", "response_analysis", "content_review", "content_requirement", ".theory_run")
  allowed <- setdiff(names(formals(semantica_run_custom)), blocked_args)
  rejected <- setdiff(names(native_args), allowed)
  if (length(rejected) || !is.null(native_args$quality$reference_evidence) ||
      length(native_args$restart_seeds) > 1L)
    stop("Unregistered native arguments or evaluation evidence: ", paste(rejected, collapse = ", "),
      call. = FALSE)
  factors <- contract$theory_binding$native_spec$factors
  counts <- native_args$item_counts
  if (is.numeric(counts)) counts <- semantica_item_count_config(pool = counts)
  counts <- .semantica_merge_config(counts, semantica_item_count_config(), "item_counts")
  counts <- .semantica_selected_counts(counts$selected, factors)
  study <- .tg_native_study(contract)
  .semantica_study_spec(study, prepared_inputs, factors, counts)
  real <- identical(study$evidence_family, "real_pre_data")
  authorization <- contract$policy$real_internal_esem_authorization
  if (!is.null(authorization) && !identical(run_id, authorization$run_id))
    stop("Real internal ESEM registration does not match run_id.", call. = FALSE)

  candidates <- contract$candidate_registry
  status <- contract$candidate_status
  content <- .tg_content_eligibility(status, contract$policy)
  eligible <- content$item_id[content$content_eligible]
  prepared <- prepared_inputs$items$item_id
  spec <- contract$theory_binding$spec
  mandatory <- Filter(function(r) r$requirement == "mandatory" && r$minimum_selected > 0L,
    spec$coverage_requirements)
  observed <- new.env(parent = emptyenv())
  observed$run_id <- run_id
  observed$prepared_fingerprint <- prepared_inputs$fingerprint
  observed$eligible_ids <- intersect(prepared, eligible)
  native_result <- NULL
  if (!is.null(authorization)) observed$real_esem_contract <- contract
  dispatched <- FALSE
  feasibility <- "blocked"
  feasibility_evidence <- NULL
  reason <- NULL
  if (!.tg_native_mandatory_coverage(mandatory, spec, prepared_inputs$items, status,
      observed$eligible_ids, native_args$quality)) {
    terminal_status <- "blocked_missing_specification"
    reason <- paste("[REQUIRES HUMAN SPECIFICATION] A native feasibility configuration that enforces",
      "the registered positive mandatory indicator minima has not been established.")
  } else if (contract$policy$unsupported_item_policy == "exclude" && !any(prepared %in% eligible)) {
    terminal_status <- "blocked_missing_evidence"
    reason <- "[REQUIRES HUMAN SPECIFICATION] No prepared candidates meet the registered strict review policy."
  } else if (!contract$policy$allow_internal_esem_computation) {
    terminal_status <- "blocked_diagnostic_permission"
    reason <- paste("[REQUIRES HUMAN SPECIFICATION] Native selected-form finalization requires an internal",
      "ESEM fit even when ESEM search and optional final-fit diagnostics are off.")
  } else {
    pool_counts <- table(factor(prepared_inputs$items$factor[prepared %in% eligible],
      levels = names(counts)))
    if (any(pool_counts < counts)) {
      terminal_status <- feasibility <- "proven_infeasible"
      feasibility_evidence <- list(quota = list(
        available = stats::setNames(as.integer(pool_counts), names(counts)), required = counts))
      reason <- "The content-eligible prepared pool has fewer items than a registered domain quota."
    } else {
      # Optional refits are outside the registered internal final-fit scope.
      native_args$diagnostics <- semantica_diagnostics_config(final_fit = "off", semantic_stability = FALSE)
      native_args$fit_calibration <- semantica_fit_calibration_config(mode = "heuristic_semantic",
        warmup_iters = 0L, final_recalibrate = FALSE)
      pfa <- if (contract$policy$diagnostics == "off") "off" else "diagnostic"
      native_args$pfa <- semantica_pfa_config(mode = pfa)
      dispatched <- TRUE
      attempt <- tryCatch(do.call(semantica_run_custom, c(native_args,
        list(factors = factors, prepared_inputs = prepared_inputs, compute = prepared_inputs$compute,
          study = study, .theory_run = observed))), error = identity, interrupt = identity)
      if (inherits(attempt, "condition")) {
        reason <- conditionMessage(attempt)
        terminal_status <- .tg_native_failure_status(attempt)
        feasibility <- terminal_status
        if (identical(feasibility, "proven_infeasible"))
          feasibility_evidence <- list(native_failure = attempt)
      } else {
        native_result <- attempt
        feasibility <- "feasible"
        observed$configuration$effective_structural_authority <-
          native_result$study$proxy_settings$effective_role
        terminal_status <- if (any(status$countable_support[match(native_result$best_items, status$item_id)],
            na.rm = TRUE)) "completed_provisional" else "completed_no_supported_form"
      }
    }
  }

  reviewed <- contract$evidence_audit
  review_ids <- unique(reviewed$item_id[reviewed$selection_eligible])
  stages <- list(run_id = run_id, generated = candidates$item_id,
    reviewed = if (length(review_ids)) review_ids, content_eligible = eligible, prepared = prepared,
    native_guarded = observed$native_guarded, native_admitted = observed$native_admitted)
  survival <- .tg_content_survival(spec, candidates, status, stages, selected_ids = native_result$best_items,
    feasibility_evidence = observed$joint_feasibility %||% list())
  rule_fields <- function(stage, rule, source, evaluation, binding, after, reason_code, evidence_id) {
    data.frame(item_id = candidates$item_id, stage = rep_len(stage, nrow(candidates)),
      rule_id = rep_len(rule, nrow(candidates)), rule_source = rep_len(source, nrow(candidates)),
      evidence_id = rep_len(evidence_id, nrow(candidates)),
      evaluation_status = rep_len(evaluation, nrow(candidates)), binding = rep_len(binding, nrow(candidates)),
      candidate_eligible_after_rule = rep_len(after, nrow(candidates)),
      reason_code = rep_len(reason_code, nrow(candidates)))
  }
  content_rules <- rule_fields("content_eligible", content$content_rule_id,
    ifelse(content$content_rule_id == "native_exact_copy", "native_content_review", "theory_content"),
    ifelse(content$content_eligible, "pass", "fail"), TRUE, content$content_eligible,
    content$content_reason, contract$native_content_pool$id)
  prepared_status <- candidates$item_id %in% prepared
  prepared_rules <- rule_fields("prepared", "bound_prepared_membership", "technical_requirement",
    ifelse(prepared_status, "pass", "fail"), TRUE, content$content_eligible & prepared_status,
    ifelse(prepared_status, "in_prepared_bank", "absent_from_prepared_bank"), contract$prepared_fingerprint)
  native_rule <- function(stage, rule, source, input, output, loss_reason) {
    evaluated <- !is.null(output) & candidates$item_id %in% input
    retained <- candidates$item_id %in% output
    rule_fields(stage, rule, source,
      ifelse(evaluated, ifelse(retained, "pass", "fail"), "not_evaluated"),
      evaluated, ifelse(evaluated, retained, NA),
      ifelse(evaluated, ifelse(retained, "retained", loss_reason), "stage_not_reached"),
      NA_character_)
  }
  input_rules <- native_rule("native_guarded", "native_prepared_wrapping", "technical_requirement",
    observed$eligible_ids, observed$native_input, "absent_from_native_wrapped_bank")
  guard_rules <- native_rule("native_guarded", "native_guard_membership", "technical_requirement",
    intersect(observed$native_input, eligible), observed$native_guarded,
    if (is.null(observed$polarity_guarded)) "native_guard_loss_unresolved" else "native_polarity_guard")
  retention_rules <- native_rule("native_admitted", "native_semantic_retention", "semantic_admission",
    observed$native_guarded, observed$native_admitted, observed$retention_basis %||% "native_retention")
  admission <- .tg_admission_trace(run_id, candidates,
    rbind(content_rules, prepared_rules, input_rules, guard_rules, retention_rules))
  optimization <- .tg_optimization_audit(native_result, contract, observed)
  if (length(native_result$best_items)) {
    integrity <- tryCatch(.tg_assert_final_selection(contract, native_result, observed, admission), error = identity)
    if (inherits(integrity, "error")) {
      terminal_status <- "implementation_error"
      reason <- conditionMessage(integrity)
    }
  }
  unavailable <- c("optimization-trace.csv" = "optimization_trace",
    "optimization-membership.csv" = "optimization_membership", "archive-forms.rds" = "archive_forms",
    "finalization-trace.csv" = "finalization_trace")
  missing_files <- names(unavailable)[!unname(unavailable) %in% names(Filter(Negate(is.null), optimization))]
  if (is.null(native_result)) missing_files <- c(missing_files, "native-result.rds")
  terminal <- list(run_id = run_id, terminal_status = terminal_status, reason = reason,
    theory_fingerprint = contract$theory_fingerprint, contract_fingerprint = contract$contract_fingerprint,
    effective_configuration = observed$configuration,
    optimization_comparison = optimization$optimization_comparison,
    unavailable = missing_files)
  if (real) {
    terminal$internal_esem <- .tg_real_internal_esem_receipt(
      authorization, dispatched, native_result)
  }
  structural <- native_result$selection_decision$structure$status %||% "unavailable"
  if (terminal_status == "implementation_error") feasibility <- "blocked"
  audit <- structure(list(theory_spec = spec, theory_binding = contract$theory_binding,
    candidates = candidates, evidence_ledger = reviewed[.tg_evidence_fields()],
    content_status = status, admission_trace = admission, survival = survival,
    evidence_status = .tg_evidence_status(contract,
      if (terminal_status != "implementation_error") native_result, survival,
      list(status = structural, feasibility = feasibility,
        feasibility_evidence = feasibility_evidence)), terminal = terminal,
    effective_configuration = observed$configuration, native_result = native_result),
    class = c("semantica_theory_audit", "list"))
  audit[names(optimization)] <- optimization
  audit$paths <- .tg_write_audit(audit, audit_dir)
  list(run_id = run_id, theory_fingerprint = contract$theory_fingerprint,
    contract_fingerprint = contract$contract_fingerprint, native_result = native_result,
    audit = audit, terminal_status = terminal_status)
}

.tg_real_internal_esem_receipt <- function(authorization, dispatched, native_result) {
  telemetry <- native_result$advanced$optimization$evaluation_telemetry
  final <- telemetry$final_esem_fits_started
  execution <- if (!dispatched) "not_dispatched" else if (is.null(final)) "unavailable" else
    if (final > 0L) "attempted" else "not_attempted"
  list(scope = "descriptive_internal_semantic_proxy_esem", evidence_family = "real_pre_data",
    required_for_native_finalization = TRUE, optional_final_fit = "off",
    authorization = authorization, execution = execution, final_fits_started = final,
    archive_fits_started = telemetry$archive_esem_fits_started,
    search_fits_started = telemetry$esem_fits_started, dfi_fits_started = telemetry$dfi_fits_started,
    events = telemetry$esem_events)
}

.tg_native_mandatory_coverage <- function(requirements, spec, prepared_items, status,
    eligible_ids, quality) {
  if (!length(requirements)) return(TRUE)
  quality <- .semantica_merge_config(quality, semantica_quality_config(), "quality")
  if (!quality$facet_constraint_mode %in% c("presence", "balanced")) return(FALSE)
  indicators <- .tg_indicator_index(spec)
  all(vapply(requirements, function(rule) {
    entry <- indicators[[rule$indicator_id]]
    in_facet <- prepared_items$factor == entry$factor & prepared_items$Facet == entry$facet
    candidates <- intersect(eligible_ids, prepared_items$item_id[in_facet])
    reviews <- status[match(candidates, status$item_id), , drop = FALSE]
    # Native alignment may fall back to the factor label when facet credit is lost.
    # A facet with that label cannot certify a single-indicator credit.
    entry$facet != entry$factor && any(in_facet) &&
      rule$minimum_selected <= quality$facet_min_per_facet &&
      all(reviews$countable_support & reviews$adjudicated_indicator_id == rule$indicator_id)
  }, FALSE))
}

.tg_native_failure_status <- function(error) {
  if (inherits(error, "interrupt")) return("interrupted")
  if (inherits(error, "semantica_error_joint_constraint_infeasible") ||
      isFALSE(error$feasibility$joint_duplicate_feasible)) return("proven_infeasible")
  if (inherits(error, c("semantica_error_constraint_budget", "semantica_error_preaco_infeasible",
      "semantica_error_theory_search_unresolved"))) return("search_unresolved")
  "implementation_error"
}

.tg_assert_final_selection <- function(contract, native_result, evaluated_forms, admission_trace) {
  native <- native_result$advanced$optimization
  selected <- native_result$best_items
  fail <- function(message) stop("Theory selection integrity: ", message, call. = FALSE)
  cfg <- evaluated_forms$configuration
  if (!identical(cfg, list(effective_selection_policy = "content_first",
      effective_pfa_objective_weight = 0, effective_search_esem = FALSE,
      effective_esem_search_weight = 0, effective_final_selection_mode = "scalar",
      effective_final_structure_repair = FALSE, effective_structural_authority = "descriptive")) ||
      !identical(native$archive_selection_mode, "content_first") ||
      !identical(native$objective_context$final_score_schema, "content-first-v1"))
    fail("unexpected effective native configuration.")
  if (!identical(native_result$selection_decision$empirical_validity, "not_established"))
    fail("participant-free evidence was promoted.")
  pref <- native$objective_context$content_preference
  policy <- .semantica_content_policy(native_result$study, contract$native_content_pool)
  forbidden <- admission_trace$item_id[admission_trace$binding & admission_trace$evaluation_status == "fail"]
  eligible <- evaluated_forms$native_admitted
  if (is.null(evaluated_forms$constraints)) fail("actual native legality constraints were unavailable.")
  form_is_legal <- function(ids) {
    if (length(ids) != policy$length || anyDuplicated(ids) ||
        !all(ids %in% eligible) || any(ids %in% forbidden)) return(FALSE)
    decision <- do.call(.semantica_facet_constraint_diagnostics,
      c(list(selected_items = ids), evaluated_forms$constraints))
    isTRUE(decision$passed)
  }
  if (!form_is_legal(selected)) fail("returned item IDs violate observed admission or form length.")
  archives <- native$elite_archive_items
  scores <- native$elite_archive_scores
  if (!length(archives) || length(archives) != length(scores) ||
      !all(vapply(archives, form_is_legal, FALSE))) fail("the retained archive violates admission.")
  count <- .semantica_content_preference(selected, policy)
  selected_indicators <- unname(policy$supported_indicator[selected])
  for (rule in contract$theory_binding$spec$coverage_requirements) {
    if (rule$requirement == "mandatory" &&
        sum(selected_indicators == rule$indicator_id, na.rm = TRUE) < rule$minimum_selected)
      fail("returned form falls short of a mandatory indicator minimum.")
  }
  expected <- vapply(archives, function(ids) .semantica_content_preference(ids, policy)$score, 0)
  if (!identical(pref$policy_id, policy$id) ||
      !identical(pref$distinct_indicators, count$distinct_indicators) ||
      !identical(pref$supported_items, count$supported_items) ||
      !isTRUE(all.equal(pref$score, count$score, tolerance = 1e-10)) ||
      !isTRUE(all.equal(unname(scores), expected, tolerance = 1e-10)))
    fail("reported native scores disagree with the registered objective.")
  if (!setequal(archives[[1L]], selected) || count$score < max(expected) ||
      !isTRUE(all.equal(native$best_objective, count$score, tolerance = 1e-10)))
    fail("the returned form violates the native scalar archive decision.")
  proposals <- unlist(evaluated_forms$proposal_batches, recursive = FALSE)
  if (!length(proposals) || any(!vapply(proposals, function(entry)
      if (is.finite(entry$score)) form_is_legal(entry$ids) else
        all(entry$ids %in% eligible) && !any(entry$ids %in% forbidden), FALSE)))
    fail("proposal coverage is unavailable or an excluded item entered a proposal.")
  invisible(TRUE)
}
