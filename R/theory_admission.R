.tg_content_eligibility <- function(candidate_status, policy) {
  policy <- .tg_validate_policy(policy)
  status <- candidate_status$content_status
  if (!.redesign_text(candidate_status$item_id, nrow(candidate_status)) ||
      anyDuplicated(candidate_status$item_id) || !all(status %in% c(
        "supported", "conflict", "ambiguous", "unreviewed")) ||
      anyNA(candidate_status[c("binding_exclusion", "countable_support", "native_eligibility")]))
    stop("Invalid candidate content status table.", call. = FALSE)
  conflict <- status == "conflict" | candidate_status$binding_exclusion
  exact_copy <- candidate_status$native_eligibility %in% c("cross_slot_exact_copy", "within_slot_exact_copy")
  supported <- status == "supported" & candidate_status$countable_support &
    candidate_status$native_eligibility == "eligible" & !conflict
  provisional <- status %in% c("ambiguous", "unreviewed") &
    policy$unsupported_item_policy == "allow_provisional" & !conflict & !exact_copy
  eligible <- supported | provisional
  reason <- rep("support_required", length(eligible))
  reason[supported] <- "supported"
  reason[provisional] <- "provisional_evidence"
  reason[exact_copy] <- candidate_status$native_eligibility[exact_copy]
  reason[conflict] <- "substantiated_conflict"
  data.frame(item_id = candidate_status$item_id, content_status = status,
    content_eligible = eligible, countable_support = supported,
    content_rule_id = ifelse(exact_copy & !conflict, "native_exact_copy", "registered_content_eligibility"),
    content_reason = reason)
}

.tg_combine_admission <- function(content_decisions, native_rule_results) {
  ids <- content_decisions$item_id
  fields <- c("item_id", "rule_id", "rule_source", "evaluation_status", "binding")
  if (!is.data.frame(native_rule_results) || !all(fields %in% names(native_rule_results)) ||
      !all(native_rule_results$item_id %in% ids) || !is.logical(native_rule_results$binding) ||
      anyNA(native_rule_results$binding) || !all(native_rule_results$evaluation_status %in%
        c("pass", "fail", "not_evaluated", "not_applicable")))
    stop("Invalid native admission rule results.", call. = FALSE)
  content <- data.frame(item_id = ids, rule_id = content_decisions$content_rule_id,
    rule_source = ifelse(content_decisions$content_rule_id == "native_exact_copy",
      "native_content_review", "theory_content"),
    evaluation_status = ifelse(content_decisions$content_eligible, "pass", "fail"),
    binding = rep(TRUE, length(ids)), stringsAsFactors = FALSE)
  native <- native_rule_results[fields]
  excluded <- native$item_id %in% ids[!content_decisions$content_eligible]
  native$evaluation_status[excluded] <- "not_evaluated"
  native$binding[excluded] <- FALSE
  executed <- native$binding & native$evaluation_status %in% c("pass", "fail")
  native_fail <- unique(native$item_id[executed & native$evaluation_status == "fail"])
  seen <- unique(native$item_id[executed])
  native_eligible <- rep(NA, length(ids))
  native_eligible[ids %in% seen] <- !ids[ids %in% seen] %in% native_fail
  native_eligible[ids %in% native$item_id[native$binding &
    native$evaluation_status == "not_evaluated"] & !ids %in% native_fail] <- NA
  trace <- rbind(content, native)
  reason_counts <- tabulate(match(trace$item_id[trace$evaluation_status == "fail" &
    trace$binding], ids), nbins = length(ids))
  list(decisions = data.frame(item_id = ids, content_eligible = content_decisions$content_eligible,
    native_eligible = native_eligible, final_eligible = content_decisions$content_eligible & native_eligible,
    binding_reason_count = reason_counts), trace = trace)
}
