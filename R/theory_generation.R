# The indicator arm sends each registered instruction through the native parser.
.tg_build_generation_instruction <- function(spec, family_id) {
  .tg_verify_theory_spec(spec)
  ids <- vapply(spec$item_families, `[[`, "", "family_id")
  family <- spec$item_families[[match(.tg_string(family_id, "family_id", ids), ids)]]
  indicator <- .tg_indicator_index(spec)[[family$indicator_id]]$indicator
  process <- indicator$response_process
  rivals <- vapply(indicator$rival_explanations, function(r)
    paste0(r$rival_id, " (", r$relationship, ") ", r$description,
      " Discrimination criterion: ", r$discrimination_criterion), "")
  paste(c("BEHAVIORAL INDICATOR", indicator$definition, indicator$behavioral_manifestation,
    paste("Registered context:", family$context_id),
    "RESPONSE-PROCESS HYPOTHESIS",
    paste("Empirical status:", process$empirical_status), process$expected_process,
    paste0("Disconfirming evidence: ", process$disconfirming_evidence, recycle0 = TRUE),
    "REQUIRED CONTENT", indicator$required_content, family$required_features,
    "EXCLUDED CONTENT", indicator$excluded_content, family$excluded_features,
    "PERMISSIBLE VARIATION", family$permissible_variations,
    "RIVAL EXPLANATIONS", rivals,
    "POTENTIAL NUISANCE FEATURES", indicator$potential_nuisance_features,
    "SCORING DIRECTION", paste(process$expected_direction, "with key", family$scoring_key),
    "ITEM-FAMILY INSTRUCTION", family$instruction), collapse = "\n")
}

.tg_generate_candidates <- function(theory_binding, session, scale_name, scale_description,
    generation_id, seed, checkpoint = NULL, recovery = NULL) {
  .redesign_verify(theory_binding, "semantica_theory_binding")
  generation_id <- .tg_string(generation_id, "generation_id")
  scale_name <- .tg_string(scale_name, "scale_name")
  scale_description <- .tg_string(scale_description, "scale_description")
  if (!inherits(session, "semantica_session"))
    stop("[REQUIRES HUMAN SPECIFICATION] Supply a registered native generation session.", call. = FALSE)
  if (!is.null(recovery)) {
    recovery <- .tg_object(recovery, c("directory", "protocol_id", "max_requests"), "native recovery")
    recovery <- .tg_fields(recovery, c("directory", "protocol_id"))
    recovery$max_requests <- .tg_integer(recovery$max_requests, "recovery max_requests", 1L)
    if (recovery$max_requests < nrow(theory_binding$native_slots))
      stop("Native recovery budget cannot cover all registered generation slots.", call. = FALSE)
  }
  spec <- theory_binding$native_spec
  generated <- .redesign_generate(spec, session, scale_name, scale_description,
    run_id = generation_id, seed = seed, arm = "indicator", checkpoint = checkpoint,
    recovery = recovery)
  packet <- .redesign_review_packet(spec, generated$items)
  slots <- do.call(rbind, lapply(generated$slots, function(record) {
    slot <- spec$slots[match(record$slot_id, spec$slots$slot_id), , drop = FALSE]
    data.frame(slot_id = record$slot_id, status = record$status,
      n_requested = slot$n_generate, n_generated = nrow(record$items))
  }))
  list(theory_fingerprint = theory_binding$theory_fingerprint, generation_id = generation_id,
    native_generation = generated, review_packet = packet,
    candidates = .tg_candidate_registry(packet, theory_binding, generation_id),
    slot_results = slots)
}
