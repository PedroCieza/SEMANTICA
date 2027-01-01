# Public orchestration over the native governed pipeline.
semantica_run_theory <- function(stage, theory = NULL, resume = NULL,
    protocol_id = NULL, generation_id = NULL, session = NULL, seed = NULL,
    embed_session = NULL, batch_size = 12L, compute = NULL, content_evidence = NULL,
    unsupported_item_policy = NULL, selected_items = NULL, selection_seed = NULL,
    allow_internal_esem_computation = FALSE, internal_esem_authorization = NULL,
    diagnostics = "off", native_args = list(), output_dir, run_id = NULL) {
  stage <- .tg_string(stage, "stage", c("generate", "prepare", "review", "select"))
  supplied <- c(theory = !missing(theory), resume = !missing(resume),
    protocol_id = !missing(protocol_id), generation_id = !missing(generation_id),
    session = !missing(session), seed = !missing(seed), embed_session = !missing(embed_session),
    batch_size = !missing(batch_size), compute = !missing(compute),
    content_evidence = !missing(content_evidence), unsupported_item_policy = !missing(unsupported_item_policy),
    selected_items = !missing(selected_items), selection_seed = !missing(selection_seed),
    allow_internal_esem_computation = !missing(allow_internal_esem_computation),
    internal_esem_authorization = !missing(internal_esem_authorization), diagnostics = !missing(diagnostics),
    native_args = !missing(native_args), run_id = !missing(run_id))
  required <- switch(stage, generate = c("theory", "protocol_id", "generation_id", "session", "seed"),
    prepare = c("resume", "embed_session"), review = c("resume", "content_evidence"),
    select = c("resume", "unsupported_item_policy", "selected_items", "selection_seed", "run_id"))
  optional <- switch(stage, prepare = c("compute", "batch_size"),
    select = c("allow_internal_esem_computation", "internal_esem_authorization", "diagnostics", "native_args"))
  irrelevant <- setdiff(names(supplied)[supplied], c(required, optional))
  if (length(irrelevant)) stop("Arguments irrelevant to this stage: ", paste(irrelevant, collapse = ", "), call. = FALSE)
  if (any(!supplied[required])) stop("Required arguments: ", paste(required[!supplied[required]], collapse = ", "), call. = FALSE)
  if (missing(output_dir)) stop("Supply a fresh output_dir.", call. = FALSE)
  output_dir <- path.expand(.tg_string(output_dir, "output_dir"))
  if (file.exists(output_dir) || dir.exists(output_dir))
    stop("Supply a fresh output_dir.", call. = FALSE)

  known_secrets <- character()
  if (stage == "generate") {
    .tg_public_session(session, "chat")
    known_secrets <- .tg_public_secrets(session)
    protocol_id <- .tg_string(protocol_id, "protocol_id")
    generation_id <- .tg_public_id(generation_id, "generation_id")
    seed <- .tg_integer(seed, "seed")
    theory <- .tg_public_file(theory, "theory")
    submitted <- readBin(theory, "raw", n = file.info(theory)$size)
    spec <- .tg_read_theory_spec(theory)
    factors <- .tg_public_blueprint(spec)
    binding <- .tg_build_theory_binding(spec, factors, protocol_id)
    state <- list(schema_version = 1L, identity = .tg_public_identity(),
      stage_status = as.list(stats::setNames(rep("not_evaluated", 4L),
        c("generation", "preparation", "review", "selection"))),
      binding = binding, generation = NULL, prepared_inputs = NULL, frozen_pool = NULL,
      result = NULL, theory_fingerprint = binding$theory_fingerprint,
      generation_id = generation_id, protocol_id = protocol_id,
      scale = list(name = spec$construct_name,
        description = paste(vapply(spec$domains, `[[`, "", "definition"), collapse = "\n\n")),
      provenance = list(evidence_family = "real_pre_data",
        generation = list(backend = session$backend, model = session$chat_model,
          seed = seed, retry_max_tries = session$retry_max_tries,
          retry_on_failure = session$retry_on_failure)))
  } else {
    state <- .tg_public_resume(resume)
    if (stage == "prepare") {
      .tg_public_session(embed_session, "embed")
      known_secrets <- .tg_public_secrets(embed_session)
      batch_size <- .tg_integer(batch_size, "batch_size", 1L)
      compute <- if (is.null(compute)) semantica_compute_config(retain_embeddings = TRUE) else
        .tg_public_config(compute, semantica_compute_config, "semantica_compute_config")
      if (!is.null(compute$embedding_whitening))
        stop("Use compatible native compute settings without embedding whitening.", call. = FALSE)
      .semantica_prepared_items(state$generation$candidates, state$binding$native_spec$factors)
    } else if (stage == "review") {
      ledger <- if (is.null(content_evidence)) .tg_public_empty_ledger() else
        .tg_read_content_evidence(.tg_public_file(content_evidence, "content_evidence"))
    } else {
      if (!identical(state$stage_status$preparation, "completed") ||
          !identical(state$stage_status$review, "completed"))
        stop("Complete both preparation and review before selection.", call. = FALSE)
      run_id <- .tg_public_id(run_id, "run_id")
      selection_seed <- .tg_integer(selection_seed, "selection_seed")
      flag <- .semantica_assert_flag(allow_internal_esem_computation, "allow_internal_esem_computation")
      diagnostics <- .tg_string(diagnostics, "diagnostics", c("off", "report_only_pfa"))
      policy <- list(unsupported_item_policy = .tg_string(unsupported_item_policy,
        "unsupported_item_policy", c("exclude", "allow_provisional")),
        semantic_admission_policy = "preserve_native", diagnostics = diagnostics,
        allow_internal_esem_computation = flag)
      if (!is.null(internal_esem_authorization)) {
        if (!flag) stop("An authorization record requires explicit TRUE permission.", call. = FALSE)
        authorization <- .tg_public_authorization(internal_esem_authorization, state, run_id)
        policy$real_internal_esem_authorization <- authorization
      }
      missing_registration <- flag && is.null(internal_esem_authorization)
      if (missing_registration) policy$allow_internal_esem_computation <- FALSE
      args <- .tg_public_selection_args(state, selected_items, selection_seed, native_args)
      contract <- .tg_bind_contract(state$binding, state$frozen_pool, state$prepared_inputs,
        .tg_public_study(state), policy)
      state$requested_policy <- list(unsupported_item_policy = policy$unsupported_item_policy,
        semantic_admission_policy = policy$semantic_admission_policy, diagnostics = diagnostics,
        allow_internal_esem_computation = flag, registration_supplied = !missing_registration && flag,
        run_id = run_id, selection_seed = selection_seed)
    }
  }
  slot <- switch(stage, generate = "generation", prepare = "preparation", review = "review", select = "selection")
  if (!identical(state$stage_status[[slot]], "not_evaluated"))
    stop("This stage was already attempted. Resume an earlier committed state to branch.", call. = FALSE)
  state$paths <- NULL
  state$state_fingerprint <- NULL
  state$stage <- stage
  state$terminal_status <- "completed"
  state$reason <- NULL
  if (!dir.create(output_dir, recursive = TRUE, showWarnings = FALSE))
    stop("Could not reserve a fresh output_dir.", call. = FALSE)
  .tg_public_json(list(stage = stage, status = "in_progress"), file.path(output_dir, "stage-start.json"))
  perform <- function() switch(stage,
    generate = .tg_public_generate(state, session, submitted, output_dir, known_secrets),
    prepare = .tg_public_prepare(state, embed_session, batch_size, compute, output_dir, known_secrets),
    review = .tg_public_review(state, ledger, output_dir),
    select = .tg_public_select(state, contract, args, run_id, output_dir, missing_registration))
  attempt <- tryCatch(perform(), error = identity, interrupt = identity)
  if (inherits(attempt, "condition")) {
    state$terminal_status <- if (inherits(attempt, "interrupt")) "interrupted" else "implementation_error"
    state$reason <- .tg_public_redact(conditionMessage(attempt), known_secrets)
  } else state <- attempt
  state$stage_status[[slot]] <- switch(state$terminal_status, completed = "completed",
    partial = "partial", completed_provisional = "completed", completed_no_supported_form = "completed",
    implementation_error = "error", interrupted = "interrupted", "blocked")
  .tg_public_commit(state, output_dir, known_secrets)
}

.tg_public_file <- function(path, label) {
  path <- .tg_string(path, label)
  if (!file.exists(path) || dir.exists(path)) stop("Supply an existing ", label, " file.", call. = FALSE)
  path
}

.tg_public_id <- function(x, label) {
  x <- .tg_string(x, label)
  if (!grepl("^[A-Za-z0-9_.-]+$", x) || x %in% c(".", ".."))
    stop("Invalid ", label, ".", call. = FALSE)
  x
}

.tg_public_session <- function(session, role) {
  ok <- inherits(session, "semantica_session") && isTRUE(session[[paste0("has_", role)]])
  if (!ok) stop("Supply a native ", role, "-capable SEMANTICA session.", call. = FALSE)
  protocol <- .tg_string(session$protocol, "session protocol")
  if (!protocol %in% c("python_hf", "python_llamacpp"))
    .tg_string(session[[paste0(role, "_url")]], paste0(role, " endpoint"))
  .tg_string(session[[paste0(role, "_model")]], paste0(role, " model"))
  if (role == "embed")
    .semantica_embedding_policy(session$embed_model, session$embedding_task %||% "auto",
      session$embedding_instruction, session$embedding_spec)
  invisible(TRUE)
}

.tg_public_blueprint <- function(spec) {
  domain <- lapply(spec$domains, function(d) {
    facets <- lapply(d$facets, function(f) list(description = f$definition))
    names(facets) <- vapply(d$facets, `[[`, "", "native_facet")
    if (anyDuplicated(names(facets))) stop("Duplicate native facet in the theory.", call. = FALSE)
    list(description = d$definition, facets = facets)
  })
  names(domain) <- vapply(spec$domains, `[[`, "", "native_factor")
  if (anyDuplicated(names(domain))) stop("Duplicate native factor in the theory.", call. = FALSE)
  domain
}

.tg_public_config <- function(x, constructor, type) {
  if (!inherits(x, type) || !is.list(x) || anyDuplicated(names(x)) ||
      !all(names(x) %in% names(formals(constructor))))
    stop("Supply a native ", type, " object.", call. = FALSE)
  do.call(constructor, unclass(x))
}

.tg_public_study <- function(state) list(mode = "pre_data", population = state$binding$spec$population,
  intended_use = state$binding$spec$intended_use, protocol_id = state$protocol_id, evidence_family = "real_pre_data")

.tg_public_identity <- function() {
  env <- environment(semantica_run_theory)
  symbols <- c("semantica_run_theory", ".tg_read_theory_spec", ".tg_build_theory_binding",
    ".tg_generate_candidates", ".redesign_generate", ".redesign_review_packet",
    ".tg_candidate_registry", ".tg_validate_content_evidence", ".tg_freeze_content_pool",
    "semantica_embed", ".semantica_preparation_source_id", "semantica_prepare_inputs",
    ".tg_verify_prepared_binding", ".tg_bind_contract", ".tg_run_prepared",
    ".tg_verify_native_real_esem", ".tg_assert_final_selection", ".semantica_content_preference",
    "semantica_run_custom", ".semantica_factor_score_determinacy", ".semantica_search_reporting",
    "summary.semantica_theory_workflow", "print.semantica_theory_workflow", ls(env, pattern = "^[.]tg_public_", all.names = TRUE))
  code <- lapply(mget(symbols, env, inherits = FALSE), function(f) {
    f <- utils::removeSource(f)
    list(formals(f), body(f))
  })
  list(operation = "SEMANTICA-TG-PUBLIC-INTERFACE-01-FIX-03", revision = "1.1",
    package_version = as.character(getNamespaceVersion(env)),
    implementation = .semantica_object_md5(code, version = 2L))
}

.tg_public_fingerprint <- function(state) {
  payload <- unclass(state)
  payload$paths <- payload$state_fingerprint <- NULL
  .semantica_object_md5(payload, version = 2L)
}

.tg_public_stage_commitments <- function(state) {
  payload <- list(stage = state$stage, status = state$stage_status,
    terminal = state$terminal_status, reason = state$reason, scale = state$scale,
    provenance = state$provenance, binding = state$binding$id, generation = state$generation,
    prepared = state$prepared_inputs$fingerprint,
    evidence = if (!is.null(state$frozen_pool)) list(
      pool = state$frozen_pool$native_content_pool$id,
      ledger = state$frozen_pool$evidence_audit, status = state$frozen_pool$content_status),
    selection = list(requested = state$requested_policy, effective = state$effective_policy))
  lapply(payload, .semantica_object_md5, version = 2L)
}

.tg_public_resume <- function(state) {
  state <- .tg_public_verify(state)
  if (identical(state$stage, "select")) stop("A selection state is terminal.", call. = FALSE)
  if (is.null(state$generation) || !nrow(state$generation$candidates))
    stop("No committed candidates to resume.", call. = FALSE)
  state
}

.tg_public_verify <- function(state) {
  if (is.character(state)) state <- .tg_public_read_committed(state)
  if (!inherits(state, "semantica_theory_workflow") || !identical(state$schema_version, 1L) ||
      !identical(state$identity, .tg_public_identity()))
    stop("Incompatible public workflow state or implementation identity.", call. = FALSE)
  if (!identical(state$state_fingerprint, .tg_public_fingerprint(state)))
    stop("Workflow state fingerprint changed.", call. = FALSE)
  terminal <- identical(state$stage, "select")
  if (!state$stage %in% c("generate", "prepare", "review", "select") ||
      !identical(names(state$stage_status), c("generation", "preparation", "review", "selection")) ||
      !identical(state$stage_status$selection == "not_evaluated", !terminal) ||
      (!terminal && !is.null(state$result)) ||
      (terminal && (is.null(state$prepared_inputs) || is.null(state$frozen_pool))) ||
      !identical(state$stage_status$preparation == "completed", !is.null(state$prepared_inputs)) ||
      !identical(state$stage_status$review == "completed", !is.null(state$frozen_pool)))
    stop("Invalid workflow stage commitments.", call. = FALSE)
  .redesign_verify(state$binding, "semantica_theory_binding")
  .tg_verify_theory_spec(state$binding$spec)
  if (!identical(state$binding$theory_fingerprint, state$theory_fingerprint) ||
      !identical(state$binding$protocol_id, state$protocol_id))
    stop("Native theory and workflow identities differ.", call. = FALSE)
  g <- state$generation
  if (is.null(g)) {
    if (!identical(state$stage, "generate") ||
        !state$stage_status$generation %in% c("error", "interrupted"))
      stop("Invalid workflow generation state.", call. = FALSE)
  } else {
    packet <- .redesign_review_packet(state$binding$native_spec, g$native_generation$items)
    registry <- .tg_candidate_registry(packet, state$binding, state$generation_id)
    if (!identical(packet, g$review_packet) || !identical(registry, g$candidates) ||
        !identical(g$generation_id, state$generation_id) ||
        !identical(g$native_generation$run_id, state$generation_id) ||
        !identical(g$native_generation$spec_id, state$binding$native_spec$id) ||
        !identical(g$theory_fingerprint, state$theory_fingerprint))
      stop("Native generation and workflow identities differ.", call. = FALSE)
    if (!is.null(state$prepared_inputs)) {
      .semantica_validate_prepared(state$prepared_inputs, state$binding$native_spec$factors)
      if (!identical(state$prepared_inputs$items, .semantica_prepared_items(registry, state$binding$native_spec$factors)))
        stop("Prepared items differ from the committed candidate registry.", call. = FALSE)
    }
    if (!is.null(state$frozen_pool)) {
      frozen <- state$frozen_pool
      .redesign_verify(frozen$native_content_pool, "semantica_candidate_pool")
      if (!identical(frozen$candidates, registry))
        stop("Frozen evidence differs from the original generation registry.", call. = FALSE)
      evidence <- .tg_validate_content_evidence(frozen$evidence_audit[.tg_evidence_fields()], registry, state$binding)
      rebuilt <- .tg_freeze_content_pool(state$binding, g$native_generation$items, evidence, state$generation_id)
      if (!identical(rebuilt, frozen)) stop("Native review identities differ.", call. = FALSE)
      if (!is.null(state$prepared_inputs))
        .tg_verify_prepared_binding(state$prepared_inputs, state$binding, registry, frozen$native_content_pool)
    }
  }
  if (!identical(state$commitments, .tg_public_stage_commitments(state)))
    stop("Saved workflow stage commitments differ.", call. = FALSE)
  if (terminal) .tg_public_verify_selection(state)
  state
}

.tg_public_verify_selection <- function(state) {
  result <- state$result
  native <- result$native_result
  audit <- result$audit
  succeeded <- state$terminal_status %in% c("completed_provisional", "completed_no_supported_form")
  if (succeeded != !is.null(native) ||
      (!is.null(result$terminal_status) && !identical(result$terminal_status, state$terminal_status)))
    stop("Terminal native result and workflow disposition differ.", call. = FALSE)
  if (!is.null(audit$theory_binding) || succeeded) {
    if (!identical(audit$theory_binding, state$binding) ||
        !identical(audit$candidates, state$generation$candidates) ||
        !identical(audit$content_status, state$frozen_pool$content_status) ||
        !identical(audit$evidence_ledger, state$frozen_pool$evidence_audit[.tg_evidence_fields()]) ||
        !identical(audit$effective_configuration, state$effective_policy) ||
        !identical(audit$terminal$run_id, state$requested_policy$run_id) ||
        !identical(audit$terminal$theory_fingerprint, state$theory_fingerprint) ||
        !identical(audit$terminal$terminal_status, state$terminal_status) ||
        !identical(audit$terminal$contract_fingerprint, result$contract_fingerprint))
      stop("Terminal audit and native workflow identities differ.", call. = FALSE)
  }
  if (succeeded) {
    selected <- semantica_items(native)
    bank <- state$generation$candidates
    at <- match(selected$item_id, bank$item_id)
    if (!inherits(native, "semantica_run_result") || !nrow(selected) || anyNA(at) ||
        anyDuplicated(selected$item_id) ||
        !identical(selected$item_id, unname(native$best_items)) ||
        !identical(selected$item_text, bank$item_text[at]) ||
        !identical(as.integer(selected$key), bank$scoring_key[at]) ||
        !identical(.semantica_object_md5(audit$native_result, version = 2L),
          .semantica_object_md5(native, version = 2L)))
      stop("Selected native result differs from committed wording, keys or audit.", call. = FALSE)
  }
  invisible(TRUE)
}

.tg_public_authorization <- function(x, state, run_id) {
  if (is.character(x)) x <- jsonlite::read_json(.tg_public_file(x, "internal_esem_authorization"),
    simplifyVector = TRUE)
  x <- .tg_object(x, c("state_fingerprint", "registration"), "public internal ESEM authorization")
  .tg_string(x$state_fingerprint, "authorization state_fingerprint", state$state_fingerprint)
  if (!is.list(x$registration)) stop("Supply the native registration in the authorization record.", call. = FALSE)
  .tg_string(x$registration[["run_id"]], "authorization run_id", run_id)
  x$registration
}

.tg_public_selection_args <- function(state, count, seed, overrides) {
  factors <- state$binding$native_spec$factors
  if (!is.numeric(count) || !length(count) || any(!is.finite(count)) || any(count < 1) ||
      any(count != trunc(count)) || any(count > .Machine$integer.max) ||
      (length(count) > 1L && (anyDuplicated(names(count)) || !setequal(names(count), names(factors)))))
    stop("selected_items must be a positive integer or an exact named per-factor integer vector.", call. = FALSE)
  quota <- .semantica_selected_counts(count, factors)
  defaults <- list(ants = 8L, max_total_iter = 10L, search_patience = 10L, elite_k = 4L,
    resources = semantica_resource_config(cpu_cores = 1L), plots = semantica_plot_config(level = "none"),
    verbose = TRUE, console_language = "English")
  if (!is.list(overrides) || (length(overrides) &&
      (is.null(names(overrides)) || anyDuplicated(names(overrides)) || !all(names(overrides) %in% names(defaults)))))
    stop("Invalid or forbidden native_args.", call. = FALSE)
  defaults[names(overrides)] <- overrides
  for (key in c("ants", "max_total_iter", "search_patience", "elite_k"))
    defaults[[key]] <- .tg_integer(defaults[[key]], key, 1L)
  defaults$verbose <- .semantica_assert_flag(defaults$verbose, "verbose")
  defaults$console_language <- .tg_string(defaults$console_language, "console_language", c("English", "Spanish"))
  defaults$resources <- .tg_public_config(defaults$resources, semantica_resource_config, "semantica_resource_config")
  if (!identical(as.character(defaults$resources$cpu_cores), "1") &&
      !defaults$resources$cpu_cores %in% c("serial", "none", "off"))
    stop("Use serial native resource settings.", call. = FALSE)
  defaults$plots <- .tg_public_config(defaults$plots, semantica_plot_config, "semantica_plot_config")
  if (isTRUE(defaults$plots$save) || identical(defaults$plots$before_path_model, "refit"))
    stop("Plot writes and optional refits are outside this workflow scope.", call. = FALSE)
  c(defaults, list(scale_name = state$scale$name, scale_description = state$scale$description,
    item_counts = semantica_item_count_config(selected = quota),
    generation = semantica_generation_config(pool_topup = FALSE, pool_topup_min_slack = 0L),
    quality = semantica_quality_config(profile = "standard", facet_constraint_mode = "presence",
      content_alignment_mode = "guard", final_selection_mode = "scalar", final_structure_repair = FALSE,
      objective_polish = FALSE, proposal_rescue = FALSE, psychometric_guard_action = "report_only"),
    run_esem_during_search = FALSE, esem_weight = 0, seed = seed, max.iter = defaults$max_total_iter,
    checkpoint_dir = NULL, checkpoint_on_exit = FALSE))
}

.tg_public_generate <- function(state, session, submitted, out, secrets) {
  .tg_public_safe(submitted, secrets)
  writeBin(submitted, file.path(out, "theory-specification.json"))
  checkpoint <- function(slot) {
    .tg_public_safe(slot, secrets)
    path <- file.path(out, "native-slots")
    if (!dir.exists(path)) dir.create(path)
    number <- length(list.files(path)) + 1L
    .tg_public_rds(slot, file.path(path, sprintf("%06d.rds", number)))
  }
  g <- .tg_generate_candidates(state$binding, session, state$scale$name,
    state$scale$description, state$generation_id, state$provenance$generation$seed, checkpoint = checkpoint)
  .tg_public_safe(g, secrets)
  state$generation <- g
  .tg_write_utf8_csv(g$candidates, file.path(out, "candidate-provenance.csv"))
  .tg_write_utf8_csv(g$review_packet, file.path(out, "review-packet.csv"))
  .tg_write_utf8_csv(g$slot_results, file.path(out, "slot-results.csv"))
  ledger <- .tg_public_empty_ledger()
  .tg_write_content_evidence(ledger, file.path(out, "content-evidence-empty.csv"))
  worksheet <- ledger[rep(NA_integer_, nrow(g$candidates)), , drop = FALSE]
  shared <- intersect(names(worksheet), names(g$candidates))
  worksheet[shared] <- g$candidates[shared]
  worksheet$protocol_id <- rep(state$protocol_id, nrow(worksheet))
  worksheet$item_text <- g$candidates$item_text
  .tg_write_utf8_csv(worksheet, file.path(out, "review-worksheet-NOT-EVIDENCE.csv"))
  if (!nrow(g$candidates) || any(g$slot_results$n_generated < g$slot_results$n_requested)) {
    state$terminal_status <- "partial"
    state$reason <- "One or more native slots are underfilled."
  }
  state
}

.tg_public_empty_ledger <- function() {
  fields <- .tg_evidence_fields()
  ledger <- as.data.frame(stats::setNames(rep(list(character()), length(fields)), fields))
  ledger$scoring_key <- integer()
  .tg_evidence_ledger(ledger)
}

.tg_public_prepare <- function(state, session, batch_size, compute, out, secrets) {
  items <- state$generation$candidates
  factors <- state$binding$native_spec$factors
  embedded <- semantica_embed(items, session, batch_size = batch_size, cache = FALSE,
    embedding_dimension_action = "error")
  vectors <- embedded$embeddings
  if (!is.matrix(vectors) || nrow(vectors) != nrow(items) || any(!is.finite(vectors)) ||
      any(rowSums(vectors^2) <= 0) || anyDuplicated(rownames(vectors)) ||
      !setequal(rownames(vectors), items$item_id))
    stop("Native item embeddings returned invalid vectors or identities.", call. = FALSE)
  vectors <- vectors[items$item_id, , drop = FALSE]
  .tg_public_rds(vectors, file.path(out, "item-embeddings.rds"))
  aligned <- .semantica_definition_alignment(items, vectors, factors, session,
    cache = FALSE, batch_size = batch_size)
  if (!isTRUE(aligned$available) || is.null(aligned$reference_embeddings))
    stop("Native reference definition alignment is unavailable.", call. = FALSE)
  .tg_public_safe(aligned, secrets)
  .tg_public_rds(aligned, file.path(out, "definition-alignment.rds"))
  .tg_public_rds(aligned$reference_embeddings, file.path(out, "reference-embeddings.rds"))
  state$prepared_inputs <- semantica_prepare_inputs(items, vectors, factors,
    aligned$reference_embeddings, compute, provenance = list(model = session$embed_model, origin = "public theory workflow"))
  if (!is.null(state$frozen_pool)) .tg_verify_prepared_binding(state$prepared_inputs,
    state$binding, items, state$frozen_pool$native_content_pool)
  p <- .semantica_embedding_policy(session$embed_model, session$embedding_task %||% "auto",
    session$embedding_instruction, session$embedding_spec)
  state$provenance$preparation <- list(backend = session$backend, model = session$embed_model,
    batch_size = batch_size, embedding_task = session$embedding_task %||% "auto", prefix = p$prefix)
  state
}

.tg_public_review <- function(state, ledger, out) {
  g <- state$generation
  checked <- .tg_validate_content_evidence(ledger, g$candidates, state$binding)
  state$frozen_pool <- .tg_freeze_content_pool(state$binding, g$native_generation$items, checked, state$generation_id)
  if (!is.null(state$prepared_inputs)) .tg_verify_prepared_binding(state$prepared_inputs,
    state$binding, g$candidates, state$frozen_pool$native_content_pool)
  .tg_write_content_evidence(ledger, file.path(out, "content-evidence.csv"))
  .tg_write_utf8_csv(state$frozen_pool$evidence_audit, file.path(out, "content-evidence-audit.csv"))
  .tg_write_utf8_csv(state$frozen_pool$content_status, file.path(out, "content-status.csv"))
  state
}

.tg_public_select <- function(state, contract, args, run_id, out, missing_registration) {
  if (isTRUE(args$verbose)) .tg_public_print_generation_provenance(state, args$console_language)
  result <- .tg_run_prepared(contract, state$prepared_inputs, args, run_id, file.path(out, "audit"))
  state$terminal_status <- result$terminal_status
  state$reason <- result$audit$terminal$reason
  if (missing_registration && identical(state$terminal_status, "blocked_diagnostic_permission"))
    state$reason <- paste("A matching researcher-supplied internal ESEM authorization is required.", state$reason)
  state$effective_policy <- result$audit$effective_configuration
  if (state$terminal_status %in% c("completed_provisional", "completed_no_supported_form")) {
    .tg_write_utf8_csv(semantica_items(result$native_result), file.path(out, "selected-items.csv"))
  } else if (!is.null(result$native_result)) {
    result["native_result"] <- list(NULL)
    result$audit["native_result"] <- list(NULL)
  }
  state$result <- result
  state
}

.tg_public_secrets <- function(session) {
  x <- unlist(session[c("api_key", "hf_token", "extra_headers")], use.names = FALSE)
  unique(as.character(x[!is.na(x) & nzchar(x)]))
}

.tg_public_redact <- function(text, secrets) {
  for (secret in secrets) text <- gsub(secret, "[redacted]", text, fixed = TRUE)
  text
}

.tg_public_safe <- function(x, secrets) {
  if (is.environment(x) || inherits(x, "semantica_session"))
    stop("Native payload contains nonportable session state.", call. = FALSE)
  parts <- if (is.list(x)) c(unclass(x), attributes(x)) else attributes(x)
  keys <- tolower(names(parts))
  dangerous <- which(keys %in% c("api_key", "hf_token", "authorization_header", "extra_headers"))
  if (any(vapply(parts[dangerous], function(value) length(value) && any(!is.na(value) & nzchar(value)), FALSE)))
    stop("Native payload contains credential fields.", call. = FALSE)
  invisible(lapply(parts, .tg_public_safe, secrets = secrets))
  if (length(secrets)) {
    found <- if (is.character(x)) {
      any(vapply(secrets, function(secret) any(grepl(secret, x, fixed = TRUE)), FALSE))
    } else if (is.raw(x) || is.function(x)) {
      bytes <- if (is.raw(x)) x else serialize(x, NULL, version = 3L)
      any(vapply(secrets, function(secret) length(grepRaw(secret, bytes, fixed = TRUE)) > 0L, FALSE))
    } else FALSE
    if (found) stop("A native artifact contains a supplied session credential.", call. = FALSE)
  }
  invisible(TRUE)
}

.tg_public_atomic <- function(path, writer) {
  temp <- tempfile(".pending-", tmpdir = dirname(path))
  writer(temp)
  if (file.exists(path) || !file.rename(temp, path))
    stop("Could not commit ", basename(path), ".", call. = FALSE)
  invisible(path)
}

.tg_public_json <- function(x, path) .tg_public_atomic(path, function(file)
  jsonlite::write_json(x, file, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null"))

.tg_public_rds <- function(x, path) .tg_public_atomic(path, function(file) saveRDS(x, file))

.tg_public_stage_receipt <- function(state) {
  list(stage = state$stage, status = state$terminal_status, reason = state$reason,
    publication = "requires_verified_commitment",
    stage_status = state$stage_status, identity = state$identity,
    state_fingerprint = state$state_fingerprint, theory_fingerprint = state$theory_fingerprint,
    protocol_id = state$protocol_id, generation_id = state$generation_id,
    commitments = state$commitments, requested_policy = state$requested_policy,
    effective_policy = state$effective_policy, provenance = state$provenance)
}

.tg_public_artifacts <- function(state) {
  completed <- identical(state$terminal_status, "completed")
  audit <- state$result$audit
  stage <- switch(state$stage,
    generate = if (!is.null(state$generation)) c(
      "theory-specification.json", "candidate-provenance.csv", "review-packet.csv", "slot-results.csv",
      "content-evidence-empty.csv", "review-worksheet-NOT-EVIDENCE.csv",
      sprintf("native-slots/%06d.rds", seq_along(state$generation$native_generation$slots))),
    prepare = if (completed) c("item-embeddings.rds", "definition-alignment.rds", "reference-embeddings.rds"),
    review = if (completed) c("content-evidence.csv", "content-evidence-audit.csv", "content-status.csv"),
    select = if (!is.null(audit$theory_binding)) paste0("audit/", c(
      "admission-decision-trace.csv", "candidate-provenance.csv", "content-evidence.csv",
      "content-status.csv", "content-survival.csv", "theory-binding.rds",
      "theory-specification.json", "evidence-status.json", "terminal-status.json",
      if (!is.null(audit$optimization_trace)) "optimization-trace.csv",
      if (!is.null(audit$optimization_membership)) "optimization-membership.csv",
      if (!is.null(audit$archive_forms)) "archive-forms.rds",
      if (!is.null(audit$finalization_trace)) "finalization-trace.csv",
      if (!is.null(state$result$native_result)) "native-result.rds")))
  c("stage-start.json", "workflow-state.rds", "stage-receipt.json", stage,
    if (!is.null(state$result$native_result)) "selected-items.csv")
}

.tg_public_member <- function(out, member) {
  if (!grepl("^[A-Za-z0-9_][A-Za-z0-9_.-]*(/[A-Za-z0-9_][A-Za-z0-9_.-]*)*$", member))
    stop("Invalid committed artifact path: ", member, ".", call. = FALSE)
  file <- file.path(out, member)
  if (!file.exists(file) || dir.exists(file))
    stop("Missing committed artifact: ", member, ".", call. = FALSE)
  resolved <- normalizePath(file, winslash = "/", mustWork = TRUE)
  local <- function(x) if (.Platform$OS.type == "windows") tolower(x) else x
  if (!identical(local(resolved), local(file)))
    stop("Committed artifact resolves outside its declared path: ", member, ".", call. = FALSE)
  file
}

.tg_public_sha256 <- function(file) digest::digest(file = file, algo = "sha256")

.tg_public_manifest <- function(out, required) {
  path <- .tg_public_member(out, "manifest.csv")
  entries <- tryCatch(utils::read.csv(path, colClasses = "character", check.names = FALSE, row.names = NULL, fill = FALSE),
    error = function(e) stop("Malformed workflow artifact manifest.", call. = FALSE))
  if (!identical(names(entries), c("path", "sha256")) || !nrow(entries) ||
      anyNA(entries) || anyDuplicated(tolower(entries$path)) ||
      any(tolower(entries$path) %in% c("manifest.csv", "commitment.json", "publication-failure.json")) ||
      !all(grepl("^[0-9a-f]{64}$", entries$sha256)))
    stop("Malformed or ambiguous workflow artifact manifest.", call. = FALSE)
  if (!all(required %in% entries$path))
    stop("Workflow artifact manifest omits required members.", call. = FALSE)
  for (i in seq_len(nrow(entries))) {
    file <- .tg_public_member(out, entries$path[[i]])
    if (!identical(.tg_public_sha256(file), entries$sha256[[i]]))
      stop("Committed artifact hash changed: ", entries$path[[i]], ".", call. = FALSE)
  }
  entries$path
}

# The start record is historical, even when the sealed stage is terminal.
.tg_public_check_start <- function(state, out) {
  start <- .tg_public_member(out, "stage-start.json")
  record <- tryCatch(jsonlite::read_json(start, simplifyVector = FALSE),
    error = function(e) stop("Malformed workflow stage-start JSON.", call. = FALSE))
  fields <- c("stage", "status")
  if (!is.list(record) || length(record) != length(fields) ||
      anyDuplicated(names(record)) || !setequal(names(record), fields))
    stop("Missing or ambiguous workflow stage-start fields.", call. = FALSE)
  if (!identical(record$stage, state$stage) || !identical(record$status, "in_progress"))
    stop("Workflow stage-start record and sealed stage differ.", call. = FALSE)
}

.tg_public_check_receipt <- function(state, path) {
  .tg_public_check_start(state, dirname(path))
  expected <- .tg_public_stage_receipt(state)
  observed <- jsonlite::read_json(path, simplifyVector = FALSE)
  runtime <- c("runtime", "locale")
  rendered <- jsonlite::fromJSON(jsonlite::toJSON(expected, auto_unbox = TRUE, null = "null", na = "null"),
    simplifyVector = FALSE)
  if (!identical(observed[setdiff(names(observed), runtime)], rendered))
    stop("Workflow stage receipt and sealed state differ.", call. = FALSE)
}

.tg_public_read_committed <- function(path) {
  path <- .tg_string(path, "resume")
  if (!identical(basename(path), "workflow-state.rds"))
    stop("Supply workflow-state.rds in a complete committed stage directory.", call. = FALSE)
  out <- normalizePath(dirname(path), winslash = "/", mustWork = TRUE)
  if (!file.exists(file.path(out, "commitment.json")))
    stop("Missing workflow commitment marker. The saved stage is incomplete or incompatible.", call. = FALSE)
  if (file.exists(file.path(out, "publication-failure.json")))
    stop("Workflow stage is marked as incompletely published.", call. = FALSE)
  marker <- .tg_object(jsonlite::read_json(.tg_public_member(out, "commitment.json")),
    c("schema", "implementation", "state_fingerprint", "manifest_sha256"), "workflow commitment")
  if (!identical(marker$schema, "semantica-public-stage-commit-1") ||
      !identical(marker$implementation, .tg_public_identity()$implementation))
    stop("Incompatible workflow commitment or implementation identity.", call. = FALSE)
  if (!identical(marker$manifest_sha256, .tg_public_sha256(.tg_public_member(out, "manifest.csv"))))
    stop("Workflow artifact manifest hash changed.", call. = FALSE)
  files <- .tg_public_manifest(out, c("workflow-state.rds", "stage-receipt.json", "stage-start.json"))
  state <- readRDS(.tg_public_member(out, "workflow-state.rds"))
  if (!inherits(state, "semantica_theory_workflow") ||
      !identical(marker$state_fingerprint, state$state_fingerprint) ||
      !identical(state$state_fingerprint, .tg_public_fingerprint(state)))
    stop("Workflow commitment and state fingerprint differ.", call. = FALSE)
  if (!all(.tg_public_artifacts(state) %in% files))
    stop("Workflow artifact manifest omits required stage members.", call. = FALSE)
  .tg_public_check_receipt(state, file.path(out, "stage-receipt.json"))
  files <- c(files, "manifest.csv", "commitment.json")
  state$paths <- stats::setNames(file.path(out, files), files)
  state
}

.tg_public_commit <- function(state, out, secrets) {
  complete <- FALSE
  on.exit(if (!complete && !file.exists(file.path(out, "commitment.json"))) {
    # This is best-effort diagnostic evidence. Only the final marker is authoritative.
    tryCatch(.tg_public_json(list(publication = "incomplete", stage = state$stage),
      file.path(out, "publication-failure.json")), error = function(e) NULL,
      interrupt = function(e) NULL)
  }, add = TRUE)
  out <- normalizePath(out, winslash = "/", mustWork = TRUE)
  .tg_public_safe(state, secrets)
  if (!is.null(state$result$native_result)) {
    # Seal the RDS-normalized native result and audit, including shared references.
    state$result <- unserialize(serialize(state$result, NULL, version = 3L))
  }
  state$commitments <- .tg_public_stage_commitments(state)
  state$state_fingerprint <- .tg_public_fingerprint(state)
  class(state) <- c("semantica_theory_workflow", "list")
  members <- sort(c(list.files(out, all.files = TRUE, recursive = TRUE, no.. = TRUE),
    "workflow-state.rds", "stage-receipt.json"))
  if (any(grepl("(^|/)\\.pending-", members)) || anyDuplicated(tolower(members)) ||
      any(members %in% c("manifest.csv", "commitment.json", "publication-failure.json")))
    stop("Workflow stage contains abandoned or ambiguous publication files.", call. = FALSE)
  all_files <- c(members, "manifest.csv", "commitment.json")
  state$paths <- stats::setNames(file.path(out, all_files), all_files)
  .tg_public_atomic(state$paths[["workflow-state.rds"]], function(file) {
    saveRDS(state, file, version = 3L)
    saved <- readRDS(file)
    if (!identical(saved$state_fingerprint, state$state_fingerprint) ||
        !identical(saved$state_fingerprint, .tg_public_fingerprint(saved)))
      stop("Workflow state changed during RDS serialization.", call. = FALSE)
    .tg_public_verify(saved)
  })
  receipt <- c(.tg_public_stage_receipt(state), list(runtime = R.version.string, locale = Sys.getlocale()))
  .tg_public_json(receipt, state$paths[["stage-receipt.json"]])
  .tg_public_check_receipt(state, state$paths[["stage-receipt.json"]])
  .tg_public_atomic(state$paths[["manifest.csv"]], function(path)
    .tg_write_utf8_csv(data.frame(path = members, sha256 = vapply(file.path(out, members), .tg_public_sha256, "")), path))
  required <- .tg_public_artifacts(state)
  if (!identical(.tg_public_manifest(out, required), members))
    stop("Workflow artifact manifest differs from staged inventory.", call. = FALSE)
  marker <- list(schema = "semantica-public-stage-commit-1",
    implementation = state$identity$implementation, state_fingerprint = state$state_fingerprint,
    manifest_sha256 = .tg_public_sha256(state$paths[["manifest.csv"]]))
  # Last fallible publication step. The marker cannot be observed before the
  # state, receipt and manifest have been independently written and verified.
  .tg_public_atomic(state$paths[["commitment.json"]], function(path) {
    jsonlite::write_json(marker, path, auto_unbox = TRUE)
    if (!identical(jsonlite::read_json(path), marker))
      stop("Workflow commitment marker could not be verified.", call. = FALSE)
  })
  complete <- TRUE
  state
}

.tg_public_generation_provenance <- function(state) {
  slots <- state$generation$native_generation$slots
  seeds <- lapply(slots, function(slot) {
    ledger <- slot$audit$task_seed_ledger
    data.frame(slot = rep(slot$slot_id, nrow(ledger) %||% 0L),
      attempt = ledger$attempt %||% integer(),
      requested_seed = ifelse(ledger$seed_supported %||% logical(), ledger$generation_task_seed, NA_integer_))
  })
  screening <- unique(vapply(slots, function(slot) slot$audit$content_screening_status %||% "unavailable", ""))
  list(source = if (length(slots)) "native_generation_slot_records" else "unavailable",
    generation_in_current_stage = if (!identical(state$stage, "generate")) FALSE else
      if (length(slots)) TRUE else NA,
    master_seed = state$provenance$generation$seed %||% NA_integer_,
    client_backend = state$provenance$generation$backend,
    requested_model = state$provenance$generation$model,
    task_seed_requests = if (length(seeds)) do.call(rbind, seeds) else
      data.frame(slot = character(), attempt = integer(), requested_seed = integer()),
    server_seed_enforcement = "not_independently_established",
    native_content_screening = if (length(screening)) screening else "unavailable",
    substantive_reviews_applicable = if (!is.null(state$frozen_pool))
      sum(state$frozen_pool$evidence_audit$applicable & state$frozen_pool$evidence_audit$evidence_source_type == "human")
      else NA_integer_)
}

.tg_public_print_generation_provenance <- function(state, language) {
  g <- .tg_public_generation_provenance(state)
  seed <- if (is.na(g$master_seed)) "-" else as.character(g$master_seed)
  tasks <- g$task_seed_requests
  observed <- !is.na(tasks$requested_seed)
  requested <- if (any(observed)) paste(paste(tasks$slot[observed], tasks$requested_seed[observed], sep = "="),
    collapse = ", ") else "-"
  screened <- paste(g$native_content_screening, collapse = ", ")
  reviews <- if (is.na(g$substantive_reviews_applicable)) "-" else as.character(g$substantive_reviews_applicable)
  if (identical(language, "Spanish")) {
    cat(sprintf(paste0("  La etapa de seleccion usa el banco ya generado. Semilla maestra de generacion: %s\n",
      "  Semillas solicitadas por tarea: %s. Cumplimiento del servidor sin verificar.\n",
      "  Filtrado nativo de contenido: %s. Revisiones humanas declaradas aplicables: %s.\n"),
      seed, requested, screened, reviews))
  } else {
    cat(sprintf(paste0("  Selection uses the existing generation stage. Generation master seed: %s\n",
      "  Recorded task seed requests: %s. Server seed enforcement is unverified.\n",
      "  Native content screening: %s. Applicable declared human reviews: %s.\n"),
      seed, requested, screened, reviews))
  }
}

.tg_public_representation_summary <- function(state) {
  result <- state$result$native_result
  audit <- state$result$audit
  gate <- audit$evidence_status$representation
  status <- result$diagnostics$evidence_status
  semantic <- if (is.data.frame(status)) status[status$evidence == "embedding_representation", , drop = FALSE]
  sensitivity <- result$advanced$representation_stability$cosine_adjustment_sensitivity
  proxy <- audit$terminal$internal_esem
  fit <- result$advanced$optimization$esem_fit
  list(pfa_qualification = list(status = gate$status %||% "unavailable", authority = gate$authority %||% "descriptive"),
    descriptive_semantic_representation = list(status = if (!is.null(semantic) && nrow(semantic))
        semantic$raw_status[[1L]] else "unavailable",
      evidence = semantic, concentration_top_eigen_share = result$advanced$representation_stability$top_eigen_share,
      preprocessing_sensitivity = sensitivity),
    descriptive_internal_proxy_esem = list(status = if (is.null(fit)) "unavailable" else "available",
      authority = "descriptive", execution = proxy$execution %||% "unavailable",
      final_fits_started = proxy$final_fits_started, events = proxy$events),
    independent_substantive_evidence = "unavailable",
    participant_evidence = audit$evidence_status$participant_evidence %||% "unavailable",
    empirical_measurement_validity = audit$evidence_status$empirical_validity %||% "not_established")
}

summary.semantica_theory_workflow <- function(object, ...) {
  audit <- object$result$audit
  raw <- object$frozen_pool$evidence_audit
  status <- object$frozen_pool$content_status
  list(stage = object$stage, terminal_status = object$terminal_status, reason = object$reason,
    identities = list(state_fingerprint = object$state_fingerprint, protocol_id = object$protocol_id,
      theory_fingerprint = object$theory_fingerprint, generation_id = object$generation_id,
      pool_id = object$frozen_pool$native_content_pool$id,
      prepared_fingerprint = object$prepared_inputs$fingerprint),
    raw_reviews = if (!is.null(raw)) nrow(raw) else NA_integer_,
    applicable_reviews = if (!is.null(raw)) sum(raw$applicable) else NA_integer_,
    selection_reviews = if (!is.null(raw)) sum(raw$selection_eligible) else NA_integer_,
    candidate_status = if (!is.null(status)) table(status$content_status),
    countable_candidate_support = if (!is.null(status)) sum(status$countable_support) else NA_integer_,
    supported_coverage = audit$survival, evidence_status = audit$evidence_status,
    generation_provenance = .tg_public_generation_provenance(object),
    representation_evidence = .tg_public_representation_summary(object),
    internal_proxy_esem = audit$terminal$internal_esem, empirical_validity = "not_established")
}

print.semantica_theory_workflow <- function(x, ...) {
  cat("SEMANTICA theory workflow", x$stage, "-", x$terminal_status, "\n")
  if (length(x$reason)) cat(x$reason, "\n")
  if (!is.null(x$frozen_pool))
    cat("Countable supported candidates:", sum(x$frozen_pool$content_status$countable_support), "\n")
  cat("Empirical measurement validity: not established\n")
  invisible(x)
}
