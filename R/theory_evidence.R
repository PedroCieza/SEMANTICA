# Candidate identities use the exact native review packet and UTF-8 wording.
.tg_candidate_registry <- function(review_packet, theory_binding, generation_id) {
  .redesign_verify(theory_binding, "semantica_theory_binding")
  generation_id <- .tg_string(generation_id, "generation_id")
  packet <- .redesign_review_packet(theory_binding$native_spec, review_packet)
  if (!identical(packet, review_packet))
    stop("Candidate review packet differs from the native wording or slot binding.", call. = FALSE)
  at <- match(packet$slot_id, theory_binding$native_slots$slot_id)
  families <- vapply(theory_binding$spec$item_families, `[[`, "", "family_id")
  registry <- data.frame(item_id = packet$item_id, item_text = packet$item_text,
    wording_hash = vapply(packet$item_text, .semantica_object_md5, "", version = 2L,
      USE.NAMES = FALSE),
    review_key = packet$review_key, generation_id = rep(generation_id, nrow(packet)),
    theory_fingerprint = rep(theory_binding$theory_fingerprint, nrow(packet)),
    slot_id = packet$slot_id, factor = packet$factor, Facet = packet$Facet,
    requested_indicator_id = packet$indicator_id, item_family_id = families[at],
    context_id = packet$context_id, scoring_key = as.integer(packet$scoring_key))
  attr(registry, "generation_id") <- generation_id
  registry
}

.tg_evidence_fields <- function() {
  c("review_id", "item_id", "wording_hash", "theory_fingerprint", "review_key", "protocol_id",
    "requested_indicator_id", "adjudicated_indicator_id", "reviewer_id", "evidence_source_type",
    "review_role", "status", "rival_construct_id", "exclusion_rule_id", "scoring_key", "rationale")
}

.tg_evidence_ledger <- function(evidence) {
  fields <- .tg_evidence_fields()
  optional <- c("adjudicated_indicator_id", "rival_construct_id", "exclusion_rule_id")
  if (!is.data.frame(evidence) || anyDuplicated(names(evidence)) || !setequal(fields, names(evidence)))
    stop("The content evidence ledger requires the registered columns.", call. = FALSE)
  evidence <- as.data.frame(evidence[fields])
  text <- setdiff(fields, "scoring_key")
  for (field in text) {
    value <- evidence[[field]]
    observed <- if (field %in% optional) value[!is.na(value)] else value
    if (!is.character(value) || !.redesign_text(observed, length(observed)))
      stop("Invalid content evidence field: ", field, call. = FALSE)
    evidence[[field]] <- enc2utf8(value)
  }
  if (!is.numeric(evidence$scoring_key) || !all(evidence$scoring_key %in% c(-1, 1)))
    stop("Invalid content evidence scoring_key.", call. = FALSE)
  evidence$scoring_key <- as.integer(evidence$scoring_key)
  if (!all(evidence$evidence_source_type %in% c("human", "model", "other", "synthetic_fixture")) ||
      !all(evidence$review_role %in% c("selection", "evaluation")) ||
      !all(evidence$status %in% c("supported", "conflict", "ambiguous")))
    stop("Invalid content evidence source, review role or status.", call. = FALSE)
  if (anyDuplicated(evidence$review_id) ||
      anyDuplicated(evidence[c("review_key", "reviewer_id", "review_role")]))
    stop("The evidence ledger contains a duplicate review ID or reviewer judgment.", call. = FALSE)
  rownames(evidence) <- NULL
  evidence
}

.tg_read_content_evidence <- function(path) {
  fields <- stats::setNames(rep("character", length(.tg_evidence_fields())), .tg_evidence_fields())
  fields["scoring_key"] <- "integer"
  .tg_evidence_ledger(utils::read.csv(path, colClasses = fields, encoding = "UTF-8",
    na.strings = "", check.names = FALSE))
}

.tg_write_content_evidence <- function(evidence, path) {
  .tg_write_utf8_csv(.tg_evidence_ledger(evidence), path)
}

.tg_write_utf8_csv <- function(data, path) {
  quote_field <- function(x) {
    out <- enc2utf8(paste0('"', gsub('"', '""', x, fixed = TRUE), '"'))
    out[is.na(x)] <- ""
    out
  }
  cells <- lapply(data, function(col) {
    if (is.character(col)) return(quote_field(col))
    out <- as.character(col)
    out[is.na(col)] <- ""
    out
  })
  rows <- if (nrow(data)) do.call(paste, c(unname(cells), sep = ",")) else character()
  connection <- file(path, open = "wb")
  on.exit(close(connection), add = TRUE)
  writeLines(c(paste(names(data), collapse = ","), rows), connection, useBytes = TRUE)
  invisible(path)
}

.tg_validate_content_evidence <- function(evidence, candidates, theory_binding) {
  .redesign_verify(theory_binding, "semantica_theory_binding")
  packet <- .redesign_review_packet(theory_binding$native_spec, candidates)
  rebuilt <- .tg_candidate_registry(packet, theory_binding, attr(candidates, "generation_id"))
  if (!identical(rebuilt, candidates))
    stop("Candidate registry does not match the native review packet.", call. = FALSE)
  evidence <- .tg_evidence_ledger(evidence)
  at <- match(evidence$item_id, candidates$item_id)
  entry <- .tg_indicator_index(theory_binding$spec)
  reasons <- vapply(seq_len(nrow(evidence)), function(i) {
    if (is.na(at[i])) return("unknown_item_id")
    row <- evidence[i, , drop = FALSE]
    candidate <- candidates[at[i], , drop = FALSE]
    mismatches <- c("wording_hash", "theory_fingerprint", "review_key",
      "requested_indicator_id", "scoring_key")
    mismatches <- mismatches[!vapply(mismatches, function(field)
      identical(row[[field]], candidate[[field]]), FALSE)]
    if (row$protocol_id != theory_binding$protocol_id) mismatches <- c(mismatches, "protocol_id")
    if (!is.na(row$adjudicated_indicator_id) && !row$adjudicated_indicator_id %in% names(entry))
      mismatches <- c(mismatches, "adjudicated_indicator_id")
    indicator <- entry[[candidate$requested_indicator_id]]$indicator
    rivals <- vapply(indicator$rival_explanations, `[[`, "", "rival_id")
    exclusions <- if (length(indicator$excluded_content)) paste(indicator$indicator_id,
      "excluded_content", seq_along(indicator$excluded_content), sep = "/") else character()
    if (!is.na(row$rival_construct_id) && !row$rival_construct_id %in% rivals)
      mismatches <- c(mismatches, "rival_construct_id")
    if (!is.na(row$exclusion_rule_id) && !row$exclusion_rule_id %in% exclusions)
      mismatches <- c(mismatches, "exclusion_rule_id")
    paste(mismatches, collapse = ", ")
  }, "")
  applicable <- reasons == ""
  applicability <- data.frame(review_id = evidence$review_id, item_id = evidence$item_id,
    applicable = applicable, selection_eligible = applicable & evidence$review_role == "selection" &
      evidence$evidence_source_type != "synthetic_fixture",
    reason = reasons)
  .redesign_seal(list(schema = 1L, binding_id = theory_binding$id,
    candidate_id = .semantica_object_md5(candidates), raw = evidence,
    applicability = applicability), "semantica_theory_evidence")
}

.tg_native_ratings <- function(validated_evidence) {
  .redesign_verify(validated_evidence, "semantica_theory_evidence")
  reviews <- validated_evidence$raw[validated_evidence$applicability$selection_eligible, , drop = FALSE]
  review_status <- reviews$status
  unmatched <- is.na(reviews$adjudicated_indicator_id) |
    reviews$adjudicated_indicator_id != reviews$requested_indicator_id
  # An asserted match to a different construct cannot count as support here.
  review_status[review_status == "supported" & unmatched] <- "ambiguous"
  data.frame(review_key = reviews$review_key, reviewer = reviews$reviewer_id,
    source = reviews$evidence_source_type, status = review_status, rationale = reviews$rationale)
}

.tg_derive_candidate_status <- function(candidates, validated_evidence, native_content_pool) {
  .redesign_verify(validated_evidence, "semantica_theory_evidence")
  .redesign_verify(native_content_pool, "semantica_candidate_pool")
  native <- native_content_pool$candidates
  if (!identical(candidates$item_id, native$item_id) ||
      !identical(candidates$review_key, native$review_key) ||
      !identical(validated_evidence$candidate_id, .semantica_object_md5(candidates)) ||
      !identical(.tg_native_ratings(validated_evidence), native_content_pool$ratings))
    stop("The frozen ratings or candidate identities do not match.", call. = FALSE)
  reviewed <- validated_evidence$applicability
  n_reviews <- tabulate(match(reviewed$item_id[reviewed$selection_eligible], native$item_id),
    nbins = nrow(native))
  supported <- native$eligibility == "eligible"
  adjudicated <- native$indicator_id
  adjudicated[native$status != "supported"] <- NA_character_
  data.frame(item_id = native$item_id, requested_indicator_id = candidates$requested_indicator_id,
    adjudicated_indicator_id = adjudicated, content_status = native$status,
    native_eligibility = native$eligibility, applicable_review_n = n_reviews,
    countable_support = supported, binding_exclusion = native$status == "conflict",
    theory_fingerprint = candidates$theory_fingerprint)
}

.tg_freeze_content_pool <- function(theory_binding, items, evidence, generation_id) {
  .redesign_verify(theory_binding, "semantica_theory_binding")
  .redesign_verify(evidence, "semantica_theory_evidence")
  native_spec <- theory_binding$native_spec
  packet <- .redesign_review_packet(native_spec, items)
  candidates <- .tg_candidate_registry(packet, theory_binding, generation_id)
  if (!identical(evidence$binding_id, theory_binding$id) ||
      !identical(evidence$candidate_id, .semantica_object_md5(candidates)))
    stop("The validated evidence does not match the theory binding or candidate registry.", call. = FALSE)
  ratings <- .tg_native_ratings(evidence)
  pool <- .redesign_freeze_pool(native_spec, items, ratings, theory_binding$protocol_id, generation_id)
  list(native_content_pool = pool, candidates = candidates,
    content_status = .tg_derive_candidate_status(candidates, evidence, pool),
    evidence_audit = cbind(evidence$raw,
      evidence$applicability[c("applicable", "selection_eligible", "reason")]))
}
