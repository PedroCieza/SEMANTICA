.semantica_study_text <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
}

.semantica_study_items <- function(registry) {
  fields <- c("item_id", "item_text", "key")
  if (!is.data.frame(registry) || anyDuplicated(names(registry)) ||
      !all(fields %in% names(registry)) ||
      !is.character(registry$item_text) || !all(vapply(registry$item_text, .semantica_study_text, logical(1L))) ||
      !is.numeric(registry$key) || !all(registry$key %in% c(-1, 1)))
    stop("Supply an item registry with exact wording and numeric +1/-1 keys.", call. = FALSE)
  x <- registry[fields]
  x$item_id <- .semantica_initial_item_ids(x$item_id)
  x$item_text <- enc2utf8(x$item_text)
  x$key <- as.integer(x$key)
  rownames(x) <- NULL
  x
}

.semantica_study_rows <- function(registry, ids, texts) {
  at <- match(ids, registry$item_id)
  if (anyNA(at) || !identical(registry$item_text[at], unname(enc2utf8(texts))))
    stop("Recorded item IDs and administered wording must match the frozen form or bank.", call. = FALSE)
  x <- registry[at, , drop = FALSE]
  rownames(x) <- NULL
  x
}

.semantica_score_range <- function(range, keys) {
  if (is.null(range) && !any(keys < 0)) return(NULL)
  if (!is.numeric(range) || length(range) != 2L || any(!is.finite(range)) || range[1L] >= range[2L])
    stop("Supply the registered lower and upper response bounds for reverse coding.", call. = FALSE)
  unname(as.numeric(range))
}

.semantica_selection_decision <- function(reference) {
  complete <- isTRUE(reference$complete)
  recommended <- reference$recommended_items
  status <- if (isTRUE(reference$archive_truncated) || length(reference$assessment$errors))
    "incomplete_search" else if (length(reference$shortlist) > 1L)
      if (complete) "unresolved_tradeoff" else "observed_shortlist" else
        if (!is.null(recommended)) if (complete) "resolved" else "best_observed" else "incomplete_search"
  next_action <- switch(status,
    resolved = "Review the exact development-selected form and evaluate it on independent participant data.",
    best_observed = "Review the form and the assessed search coverage before confirming the selection.",
    unresolved_tradeoff = "Declare a substantive preference or retain the full shortlist.",
    observed_shortlist = "Review the reported tradeoffs and the limits of search coverage.",
    incomplete_search = "Inspect the assessment errors or limits before resolving the form.")
  list(status = status, provisional_items = reference$provisional_items,
    recommended_items = recommended, shortlist = reference$shortlist,
    complete = complete, structural_authority = "unqualified_descriptive",
    next_action = next_action)
}

.semantica_provisional_decision <- function(result, content) {
  ids <- result$best_items %||% character()
  reviewed <- if (!is.null(content))
    content$candidates[match(ids, content$candidates$item_id), , drop = FALSE]
  item_status <- if (is.null(content)) rep("unassessed", length(ids)) else {
    status <- reviewed$status
    status[reviewed$eligibility == "eligible"] <- "declared_supported"
    status[status == "supported"] <- "duplicate_wording"
    status[is.na(status) | status == "unreviewed"] <- "unassessed"
    status
  }
  supported <- item_status == "declared_supported"
  content_status <- if (length(ids) && all(supported)) "declared_supported" else
    if ("conflict" %in% item_status) "conflicting" else
      if ("ambiguous" %in% item_status) "ambiguous" else
        if (any(supported)) "partially_reviewed" else "unassessed"
  structure_status <- semantica_pfa_gate(result$pfa_diagnostics %||%
    result$optimization$pfa_diagnostics)
  decision <- list(status = if (length(ids)) paste0("provisional_", content_status) else "feasibility_unknown",
    provisional_items = ids, recommended_items = character(),
    feasibility = if (length(ids)) "pass" else "unknown",
    content = list(status = content_status, evidence_type = if (is.null(content))
      "unavailable" else "declared_indicator_review",
      pool_id = content$id, item_status = stats::setNames(item_status, ids),
      supported_items = ids[supported],
      supported_indicators = unique(as.character(reviewed$indicator_id[supported]))),
    structure = list(status = structure_status, evidence_type = "embedding_proxy"),
    structural_authority = "unqualified_descriptive",
    expert_content_status = "not_assessed", participant_evidence = "unavailable",
    empirical_validity = "not_established",
    next_action = "Review item wording, score keys and construct coverage before piloting.")
  preference <- result$optimization$objective_context$content_preference
  if (!is.null(preference)) {
    decision$selection_policy <- "content_first"
    decision$preference_status <- preference$status
    decision$observed_best_count <- preference$observed_best_count
    decision$shortlist <- preference$retained_best_forms
  }
  decision
}

.semantica_content_policy <- function(spec, content) {
  accepted <- if (!is.null(content))
    content$candidates[content$candidates$eligibility == "eligible", , drop = FALSE]
  indicator <- stats::setNames(as.character(accepted$indicator_id), as.character(accepted$item_id))
  .redesign_seal(list(schema = 1L, objective = "content-first-v1",
    length = sum(spec$selected_counts), blueprint_id = spec$blueprint_id,
    prepared_id = spec$prepared_id, evidence_id = content$id,
    supported_indicator = indicator), "semantica_content_policy")
}

.semantica_study_spec <- function(study, prepared, factors, counts) {
  if (is.null(study)) return(NULL)
  fields <- c("mode", "population", "intended_use", "protocol_id", "reference_evidence", "content_pool", "evidence_family",
    "response_policy", "max_htmt", "score_range", "reference_search", "provisional_reporting",
    "selection_policy")
  required <- c("mode", "population", "intended_use", "protocol_id")
  if (!is.list(study) || is.null(names(study)) || anyDuplicated(names(study)) ||
      !all(names(study) %in% fields) ||
      !all(vapply(study[required], .semantica_study_text, logical(1L))))
    stop("Declare study mode, intended population, intended use and protocol ID.", call. = FALSE)
  mode <- match.arg(study$mode, c("pre_data", "response_development"))
  selection_policy <- match.arg(study$selection_policy %||% "legacy", c("legacy", "content_first"))
  provisional_reporting <- .semantica_assert_flag(study$provisional_reporting %||% FALSE,
    "study$provisional_reporting") || selection_policy == "content_first"
  if (provisional_reporting && (mode != "pre_data" || is.null(prepared)))
    stop("Provisional reporting requires pre_data mode and prepared inputs.", call. = FALSE)
  evidence_family <- match.arg(study$evidence_family %||% "response_data",
    c("response_data", "synthetic", "real_pre_data"))
  if (identical(evidence_family, "real_pre_data") &&
      (mode != "pre_data" || selection_policy != "content_first" || is.null(prepared)))
    stop("Real pre-data provenance requires prepared content-first pre-data selection.", call. = FALSE)
  if (!is.null(prepared)) .semantica_validate_prepared(prepared, factors)
  content <- study$content_pool
  if (!is.null(content)) {
    .redesign_verify(content, "semantica_candidate_pool")
    if (!identical(content$spec$factors, factors) || !identical(content$spec$population, enc2utf8(study$population)))
      stop("The reviewed pool does not match the study blueprint or population.", call. = FALSE)
    if (provisional_reporting || content$readiness == "ready") {
      if (!provisional_reporting &&
          (is.null(prepared) || !setequal(prepared$items$item_id, content$eligible_ids)))
        stop("Prepare vectors for exactly the reviewed eligible items.", call. = FALSE)
      reviewed <- content$candidates[match(prepared$items$item_id, content$candidates$item_id), ]
      if (anyNA(reviewed$item_id) ||
          !identical(reviewed$item_text, enc2utf8(prepared$items$item_text)) ||
          !identical(reviewed$factor, prepared$items$factor) || !identical(reviewed$Facet, prepared$items$Facet))
        stop("The prepared pool differs from the reviewed wording or facet assignments.", call. = FALSE)
    }
  }
  refs <- study$reference_evidence
  if (mode == "pre_data" && !is.null(refs))
    stop("Pre-data selection cannot use participant-response reference evidence.", call. = FALSE)
  if (mode == "pre_data" && !is.null(study$reference_search))
    stop("Reference solver settings require a response-development study.", call. = FALSE)
  if (mode == "response_development" && (is.null(prepared) || is.null(refs)))
    stop("Response development requires a prepared administered item bank and registered development reference panels.", call. = FALSE)
  panels <- if (inherits(refs, "semantica_reference_evidence")) list(refs) else refs
  if (length(panels)) {
    items <- prepared$items
    keys <- lapply(panels, function(panel) {
      if (!inherits(panel, "semantica_reference_evidence") ||
          !identical(panel$source_family, evidence_family) ||
          !identical(panel$data_role, "development") || is.null(panel$item_registry))
        stop("Selection requires typed development panels in the registered evidence family.", call. = FALSE)
      .semantica_study_rows(panel$item_registry, items$item_id, items$item_text)$key
    })
    if (!all(vapply(keys, identical, logical(1L), y = keys[[1L]])))
      stop("Development panels disagree on administered score keys.", call. = FALSE)
    .semantica_reference_context(panels, stats::setNames(items$factor, items$item_id),
      names(factors), counts, constraints = NULL)
    registry <- data.frame(item_id = items$item_id, item_text = enc2utf8(items$item_text), key = keys[[1L]])
  } else registry <- NULL
  if (!is.null(content) && (provisional_reporting || content$readiness == "ready")) {
    reviewed_keys <- .semantica_study_items(data.frame(item_id = reviewed$item_id,
      item_text = reviewed$item_text, key = reviewed$scoring_key))
    if (!is.null(registry) && !identical(registry, reviewed_keys))
      stop("The reviewed and administered item keys disagree.", call. = FALSE)
    registry <- reviewed_keys
  }
  max_htmt <- study$max_htmt %||% .85
  policy <- if (!is.null(study$response_policy)) .semantica_response_policy(study$response_policy, max_htmt)
  if (mode == "response_development" && (is.null(policy) || is.null(study$max_htmt)))
    stop("Register a fixed-form response policy and explicit HTMT limit for later assessment.", call. = FALSE)
  if (!is.null(policy) && policy$reliability %in% c("point", "interval") && any(counts < 2L))
    stop("The registered standardized-alpha criterion requires at least two items per score.", call. = FALSE)
  if (!is.null(policy) && policy$reliability == "interval" && is.null(policy$bootstrap))
    stop("Register the respondent bootstrap for an interval-based study decision.", call. = FALSE)
  score_range <- .semantica_score_range(study$score_range, registry$key)
  search <- if (mode == "response_development")
    .semantica_reference_search_config(study$reference_search %||% list(solver = "aco", max_forms = 1L))
  spec <- list(schema = "semantica-study-v1", mode = mode, protocol_id = study$protocol_id, evidence_family = evidence_family,
    intended_use = study$intended_use, population = study$population,
    blueprint_id = .semantica_object_md5(factors), selected_counts = counts,
    prepared_id = prepared$fingerprint, development_panel_ids = lapply(panels, `[[`, "id"),
    development_sample_ids = unique(vapply(panels, `[[`, character(1L), "sample_id")),
    item_registry = registry, score_range = score_range, response_policy = policy,
    reference_search = search,
    content = if (!is.null(content)) list(id = content$id, status = content$readiness,
      coverage = content$coverage,
      deficits = content$coverage[content$coverage$supported < content$coverage$min_supported, ],
      review_protocol = content$protocol_id, generation_id = content$generation_id,
      reviewer_sources = sort(unique(content$ratings$source))))
  if (provisional_reporting) spec$provisional_reporting <- TRUE
  if (selection_policy == "content_first") spec$selection_policy <- selection_policy
  spec
}

.semantica_bind_validation <- function(result, responses, ids, analysis, reference) {
  spec <- analysis$assessment
  fields <- c("source_id", "population", "overlap_basis", "administered_items", "missing",
    "response_policy", "max_htmt", "score_range", "provisional_resolution")
  if (!is.list(spec) || is.null(names(spec)) || anyDuplicated(names(spec)) ||
      !all(names(spec) %in% fields) || !identical(analysis$dataset_role, "evaluation") ||
      !identical(analysis$overlap_declaration, "none") || !identical(analysis$held_out, TRUE) ||
      !all(vapply(spec[c("source_id", "population", "overlap_basis")], .semantica_study_text, logical(1L))) ||
      is.null(spec$missing))
    stop("Declare independent evaluation data, the overlap basis, population and missing-data rule.", call. = FALSE)
  if (spec$source_id %in% result$study$development_sample_ids)
    stop("The evaluation source ID was used for development selection.", call. = FALSE)
  missing <- match.arg(spec$missing, c("error", "complete_cases"))
  resolution <- spec$provisional_resolution
  if (!is.null(resolution) && !.semantica_study_text(resolution))
    stop("Supply a nonempty rationale for assessing the provisional form.", call. = FALSE)
  items <- semantica_items(result)
  if (!identical(items$item_id, ids) || anyNA(items$item_text) || anyDuplicated(ids))
    stop("The selected form cannot be matched to its frozen item metadata.", call. = FALSE)
  registry <- .semantica_study_items(spec$administered_items)
  key <- .semantica_study_rows(registry, ids, items$item_text)
  frozen <- result$study$item_registry
  if (!is.null(frozen) && !identical(key, .semantica_study_rows(frozen, ids, items$item_text)))
    stop("Scoring keys differ from the development registration.", call. = FALSE)
  study_policy <- result$study$response_policy
  policy <- if (!is.null(spec$response_policy))
    .semantica_response_policy(spec$response_policy, spec$max_htmt %||% study_policy$max_htmt %||% .85) else study_policy
  if (is.null(policy))
    stop("Supply the registered fixed-form response policy.", call. = FALSE)
  if (!is.null(study_policy) && !identical(policy, study_policy))
    stop("The response policy differs from the recorded study specification.", call. = FALSE)
  recorded_range <- result$study$score_range
  range <- .semantica_score_range(spec$score_range %||% recorded_range, key$key)
  if (!is.null(recorded_range) && !identical(range, recorded_range))
    stop("Response bounds differ from the development registration.", call. = FALSE)

  available <- .semantica_initial_item_ids(colnames(responses))
  if (!all(ids %in% available) ||
      !is.null(attr(responses, "semantica_calibration", exact = TRUE)) ||
      (nrow(responses) == length(available) && setequal(rownames(responses), available)))
    stop("Supply administered participant rows for the frozen form.", call. = FALSE)
  raw <- responses[, ids, drop = FALSE]
  n_input <- nrow(raw)
  if (missing == "complete_cases") raw <- raw[stats::complete.cases(raw), , drop = FALSE]
  rows <- .semantica_response_rows(raw, ids)
  if (!is.null(range) && any(rows < range[1L] | rows > range[2L]))
    stop("Participant responses fall outside the registered scoring range.", call. = FALSE)
  reverse <- key$key < 0
  if (any(reverse)) rows[, reverse] <- sum(range) - rows[, reverse, drop = FALSE]
  rownames(rows) <- NULL
  record <- list(schema = "semantica-independent-response-v1",
    evidence_family = if (identical(result$study$evidence_family, "synthetic")) "synthetic_responses" else "observed_responses",
    dataset_role = "evaluation",
    source_id = spec$source_id, population = spec$population, overlap_declaration = "none",
    overlap_basis = spec$overlap_basis, input_n_obs = n_input, complete_n_obs = nrow(rows),
    missing = missing, form = key, score_range = range, form_id = .semantica_object_md5(list(key, range)),
    response_fingerprint = .semantica_object_md5(rows),
    selection_status = reference$status %||% result$selection_decision$status %||% "candidate",
    provisional_resolution = resolution)
  list(rows = rows, record = record, policy = policy)
}

.semantica_scoped_structure <- function(result, prepared) {
  opt <- result$optimization
  pfa <- opt$pfa_diagnostics
  objective <- opt$objective_context
  weights <- objective$objective_schema
  list(schema = "semantica-structural-assessment-v1",
    evidence_family = "semantic_proxy", authority = "descriptive_unqualified",
    reason = "No task-scoped independent qualification is attached to this representation.",
    source = prepared$provenance %||% result$reproducibility$models,
    representation_id = prepared$representation_id,
    task = "supplied_blueprint", model_population = result$study$population,
    proxy_reference_n = result$semantic_reference_n %||% opt$esem_sample_size %||% opt$reference_n %||% NA_real_,
    participant_n = NA_integer_,
    pfa = list(status = if (isTRUE(pfa$available)) "available" else "unavailable",
      requested_extraction = opt$model_info$pfa_final_extraction,
      effective_extraction = pfa$extraction, rotation = pfa$rotation,
      numerical_disposition = pfa$structure_disposition,
      corroboration = pfa$corroboration_status),
    esem = opt$esem_state, dfi = list(mode = opt$dfi_mode, source = opt$cutoff_source),
    objective_components = objective$components,
    requested_effective_settings = result$study$proxy_settings %||% weights)
}

.semantica_scoped_resources <- function(result, prepared) {
  opt <- result$optimization
  account <- opt$evaluation_telemetry
  search <- result$reference_selection$assessment
  recorded <- !is.null(prepared)
  list(schema = "semantica-stage-resources-v1",
    preparation = list(origin = if (recorded) "recorded" else "generation",
      prepared_id = prepared$fingerprint,
      generated = if (recorded) 0L else result$generation_provenance$retained_total %||% NA_integer_,
      generation_requests = if (recorded) 0L else NA_integer_,
      embedding_requests = if (recorded) 0L else NA_integer_),
    selection = list(solver = search$solver %||% "aco", status = opt$termination_reason,
      iterations = opt$iterations %||% NA_integer_,
      reference_assessment = search,
      search_esem = account$esem_fits_started %||% NA_integer_,
      archive_esem = account$archive_esem_fits_started %||% NA_integer_,
      final_esem = account$final_esem_fits_started %||% NA_integer_,
      dfi_fits = account$dfi_fits_started %||% NA_integer_,
      search_esem_cap = account$max_esem_fits %||% NA_real_),
    fit_stages = semantica_esem_telemetry(result)$stage_summary)
}
