.tg_verify_prepared_binding <- function(prepared_inputs, theory_binding, candidate_registry,
    native_content_pool) {
  .redesign_verify(theory_binding, "semantica_theory_binding")
  .redesign_verify(native_content_pool, "semantica_candidate_pool")
  native <- theory_binding$native_spec
  .semantica_validate_prepared(prepared_inputs, native$factors)
  if (!identical(native_content_pool$spec$id, native$id) ||
      !identical(native_content_pool$protocol_id, theory_binding$protocol_id))
    stop("The reviewed pool does not match the theory blueprint and protocol.", call. = FALSE)
  packet_fields <- c("item_id", "slot_id", "item_text", "factor", "Facet", "indicator_id",
    "context_id", "scoring_key", "review_key")
  registry <- .tg_candidate_registry(native_content_pool$candidates[packet_fields],
    theory_binding, native_content_pool$generation_id)
  if (!identical(registry, candidate_registry))
    stop("The candidate registry differs from the wording-bound native review.", call. = FALSE)
  items <- prepared_inputs$items
  expected <- c("item_id", "factor", "Facet", "item_text", "ID", "Dimension", "item")
  if (!identical(names(items), expected))
    stop("Prepared item metadata contains fields outside the native schema.", call. = FALSE)
  at <- match(items$item_id, registry$item_id)
  if (anyNA(at) || !identical(enc2utf8(items$item_text), registry$item_text[at]) ||
      !identical(items$factor, registry$factor[at]) || !identical(items$Facet, registry$Facet[at]))
    stop("Prepared candidate IDs, wording or factor/facet assignments differ from the reviewed registry.",
      call. = FALSE)
  invisible(TRUE)
}

.tg_validate_policy <- function(policy) {
  fields <- c("unsupported_item_policy", "semantic_admission_policy", "diagnostics",
    "allow_internal_esem_computation")
  if (is.list(policy) && !("allow_internal_esem_computation" %in% names(policy)))
    policy$allow_internal_esem_computation <- FALSE
  if ("real_internal_esem_authorization" %in% names(policy))
    fields <- c(fields, "real_internal_esem_authorization")
  policy <- .tg_object(policy, fields, "registered theory policy")
  policy$unsupported_item_policy <- .tg_string(policy$unsupported_item_policy,
    "unsupported_item_policy", c("exclude", "allow_provisional"))
  policy$semantic_admission_policy <- .tg_string(policy$semantic_admission_policy,
    "semantic_admission_policy", "preserve_native")
  policy$diagnostics <- .tg_string(policy$diagnostics, "diagnostics", c("off", "report_only_pfa"))
  policy$allow_internal_esem_computation <- .semantica_assert_flag(
    policy$allow_internal_esem_computation, "allow_internal_esem_computation")
  policy
}

.tg_bind_real_esem_authorization <- function(registration, protocol_id, theory_fingerprint,
    prepared_fingerprint, pool_id, unsupported_item_policy) {
  scope <- "descriptive_internal_semantic_proxy_esem"
  required_identity <- list(scope = scope, protocol_id = protocol_id,
    theory_fingerprint = theory_fingerprint, prepared_fingerprint = prepared_fingerprint,
    pool_id = pool_id, unsupported_item_policy = unsupported_item_policy)
  fields <- c("authorization_id", "researcher", "run_id", names(required_identity))
  registration <- .tg_object(registration, fields, "real internal ESEM registration")
  for (key in fields) {
    registration[[key]] <- .tg_string(registration[[key]], key, required_identity[[key]])
  }
  registration
}

.tg_bind_contract <- function(theory_binding, frozen_pool, prepared_inputs, native_study, policy) {
  fields <- c("native_content_pool", "candidates", "content_status", "evidence_audit")
  frozen_pool <- .tg_object(frozen_pool, fields, "frozen theory pool")
  pool <- frozen_pool$native_content_pool
  registry <- frozen_pool$candidates
  .tg_verify_prepared_binding(prepared_inputs, theory_binding, registry, pool)
  policy <- .tg_validate_policy(policy)

  audit_fields <- c(.tg_evidence_fields(), "applicable", "selection_eligible", "reason")
  audit <- frozen_pool$evidence_audit
  if (!is.data.frame(audit) || !identical(names(audit), audit_fields))
    stop("The content review audit has an invalid schema.", call. = FALSE)
  evidence <- .tg_validate_content_evidence(audit[.tg_evidence_fields()], registry, theory_binding)
  expected <- .tg_derive_candidate_status(registry, evidence, pool)
  if (!identical(expected, frozen_pool$content_status) ||
      !identical(audit[c("applicable", "selection_eligible", "reason")],
        evidence$applicability[c("applicable", "selection_eligible", "reason")]))
    stop("The content review audit or candidate status changed after freezing.", call. = FALSE)

  required <- c("mode", "population", "intended_use", "protocol_id")
  optional <- c("selection_policy", "provisional_reporting", "score_range", "evidence_family")
  if (!is.list(native_study) || is.null(names(native_study)) || anyDuplicated(names(native_study)) ||
      !all(required %in% names(native_study)))
    stop("Declare the native pre-data study and its population, intended_use and protocol_id.", call. = FALSE)
  unknown <- setdiff(names(native_study), c(required, optional))
  if (length(unknown))
    stop("Study fields forbidden in the companion contract: ", paste(unknown, collapse = ", "), call. = FALSE)
  spec <- theory_binding$spec
  identity <- list(mode = "pre_data", population = spec$population,
    intended_use = spec$intended_use, protocol_id = theory_binding$protocol_id)
  for (key in required) .tg_string(native_study[[key]], key, identity[[key]])
  if (("selection_policy" %in% names(native_study) && !identical(native_study$selection_policy, "content_first")) ||
      ("provisional_reporting" %in% names(native_study) && !isTRUE(native_study$provisional_reporting)) ||
      ("score_range" %in% names(native_study) && !identical(as.numeric(native_study$score_range), spec$response_bounds)))
    stop("The supplied study overrides the registered theory scoring or pre-data policy.", call. = FALSE)
  study <- c(identity, list(selection_policy = "content_first", provisional_reporting = TRUE,
    score_range = spec$response_bounds))
  if ("evidence_family" %in% names(native_study))
    study$evidence_family <- .tg_string(native_study$evidence_family, "evidence_family",
      c("synthetic", "response_data", "real_pre_data"))
  registered <- "real_internal_esem_authorization" %in% names(policy)
  real <- identical(study$evidence_family, "real_pre_data")
  if (registered && (!real || !policy$allow_internal_esem_computation))
    stop("Real internal ESEM registration requires explicit permission and a real pre-data study.",
      call. = FALSE)
  if (policy$allow_internal_esem_computation && real) {
    if (!identical(policy$diagnostics, "off"))
      stop("Real internal ESEM registration does not authorize optional diagnostics.", call. = FALSE)
    policy$real_internal_esem_authorization <- .tg_bind_real_esem_authorization(
      policy$real_internal_esem_authorization, study$protocol_id, spec$fingerprint,
      prepared_inputs$fingerprint, pool$id, policy$unsupported_item_policy)
  } else if (policy$allow_internal_esem_computation && !identical(study$evidence_family, "synthetic")) {
    stop("[REQUIRES HUMAN SPECIFICATION] Internal ESEM approval requires synthetic fixtures or a real pre-data registration.",
      call. = FALSE)
  }
  payload <- list(schema_version = 1L, theory_binding = theory_binding,
    theory_fingerprint = spec$fingerprint, native_content_pool = pool,
    candidate_status = expected, prepared_fingerprint = prepared_inputs$fingerprint,
    native_study = study, policy = policy, candidate_registry = registry, evidence_audit = audit)
  payload$contract_fingerprint <- .semantica_object_md5(payload)
  structure(payload, class = c("semantica_theory_contract", "list"))
}

.tg_verify_contract_seal <- function(contract) {
  payload <- unclass(contract)
  payload$contract_fingerprint <- NULL
  if (!inherits(contract, "semantica_theory_contract") || !identical(contract$schema_version, 1L) ||
      !identical(contract$contract_fingerprint, .semantica_object_md5(payload)))
    stop("Theory study contract integrity check failed.", call. = FALSE)
}

.tg_validate_contract <- function(contract, prepared_inputs) {
  .tg_verify_contract_seal(contract)
  if (!identical(prepared_inputs$fingerprint, contract$prepared_fingerprint))
    stop("Prepared-input identity differs from the registered contract.", call. = FALSE)
  .tg_verify_prepared_binding(prepared_inputs, contract$theory_binding,
    contract$candidate_registry, contract$native_content_pool)
}

.tg_verify_native_real_esem <- function(run, study, prepared_inputs) {
  contract <- if (is.environment(run)) run$real_esem_contract
  if (is.null(contract))
    stop("Native real pre-data finalization requires a bound theory registration.", call. = FALSE)
  .tg_validate_contract(contract, prepared_inputs)
  if (!identical(.tg_native_study(contract), study) ||
      !identical(contract$native_study$evidence_family, "real_pre_data") ||
      !isTRUE(contract$policy$allow_internal_esem_computation) ||
      !identical(run$run_id, contract$policy$real_internal_esem_authorization$run_id))
    stop("Native real pre-data finalization received a mismatched theory registration.", call. = FALSE)
  invisible(TRUE)
}

.tg_native_study <- function(contract) {
  .tg_verify_contract_seal(contract)
  c(contract$native_study, list(content_pool = contract$native_content_pool))
}
