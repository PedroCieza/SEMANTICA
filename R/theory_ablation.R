# H10 evaluation for registered synthetic controls. Generation and selection
# consume their own inputs and never use the assessment returned here.
.tg_evaluate_synthetic_ablation <- function(generated_candidates, evaluation_evidence, schedule) {
  keys <- c("replication_id", "condition")
  conditions <- c("named_theory", "anonymized_theory", "minimal_label")
  valid_keys <- function(x) is.data.frame(x) && all(keys %in% names(x)) &&
    all(vapply(x[keys], .redesign_text, FALSE, n = nrow(x))) &&
    all(x$condition %in% conditions) && !anyDuplicated(x[keys])
  if (!valid_keys(schedule) || !nrow(schedule) ||
      !all(vapply(split(schedule$condition, schedule$replication_id), setequal, FALSE, y = conditions)))
    stop("Register all three ablation conditions once per replication.", call. = FALSE)
  if (!is.list(generated_candidates) || is.data.frame(generated_candidates))
    stop("Supply a list of registered ablation batches.", call. = FALSE)
  ledger <- .tg_evidence_ledger(evaluation_evidence)
  ledger <- ledger[ledger$review_role == "evaluation" &
    ledger$evidence_source_type == "synthetic_fixture", , drop = FALSE]
  order <- vapply(generated_candidates, function(batch) {
    if (!is.list(batch)) stop("Invalid ablation batch.", call. = FALSE)
    replicate <- .tg_string(batch$replication_id, "ablation replication_id")
    condition <- .tg_string(batch$condition, "ablation condition", conditions)
    .redesign_verify(batch$theory_binding, "semantica_theory_binding")
    i <- which(schedule$replication_id == replicate & schedule$condition == condition)
    if (length(i) != 1L) stop("Ablation batch is outside the registered schedule.", call. = FALSE)
    i
  }, 0L)
  if (anyDuplicated(order))
    stop("Only one ablation batch is allowed per scheduled cell.", call. = FALSE)
  ids <- unlist(lapply(generated_candidates, function(batch) batch$candidates$item_id), use.names = FALSE)
  if (anyDuplicated(ids))
    stop("Ablation item IDs must be unique across registered batches.", call. = FALSE)
  protocols <- vapply(generated_candidates, function(batch) batch$theory_binding$protocol_id, "")
  if (length(unique(protocols)) > 1L)
    stop("Use the same synthetic evaluation protocol across ablation conditions.", call. = FALSE)

  assessments <- lapply(seq_len(nrow(schedule)), function(i) {
    at <- match(i, order)
    batch <- if (!is.na(at)) generated_candidates[[at]]
    if (is.null(batch)) {
      registry <- data.frame(item_id = character(), requested_indicator_id = character())
      applicable <- ledger[FALSE, ]
    } else {
      registry <- batch$candidates
      evidence <- ledger[ledger$item_id %in% registry$item_id, , drop = FALSE]
      checked <- .tg_validate_content_evidence(evidence, registry, batch$theory_binding)
      applicable <- checked$raw[checked$applicability$applicable, , drop = FALSE]
    }
    status <- .tg_ablation_candidate_status(registry, applicable)
    n <- nrow(status)
    cbind(schedule[rep(i, n), keys, drop = FALSE], status)
  })
  summary <- do.call(rbind, lapply(seq_along(assessments), function(i) {
    rows <- assessments[[i]]
    status <- rows$content_status
    supported <- status == "supported"
    availability <- if (!any(rows$assessment_available)) "unavailable" else
      if (all(rows$assessment_available)) "complete" else "partial"
    cbind(schedule[i, keys, drop = FALSE], data.frame(supported_items = sum(supported),
      distinct_supported_indicators = length(unique(rows$adjudicated_indicator_id[supported])),
      conflicts = sum(status == "conflict"), ambiguous = sum(status == "ambiguous"),
      unreviewed = sum(status == "unreviewed"), assessment_availability = availability))
  }))
  per_item <- do.call(rbind, assessments)
  rownames(per_item) <- NULL
  attr(summary, "candidate_status") <- per_item
  summary
}

.tg_ablation_candidate_status <- function(registry, applicable) {
  ids <- registry$item_id
  reviewed <- split(seq_len(nrow(applicable)), applicable$item_id)
  judgments <- lapply(ids, function(id) {
    at <- reviewed[[id]]
    status <- unique(applicable$status[at])
    indicator <- unique(applicable$adjudicated_indicator_id[at])
    if (!length(at)) {
      status <- "unreviewed"
    } else if (length(status) != 1L ||
        (status == "supported" && (length(indicator) != 1L || is.na(indicator)))) {
      status <- "ambiguous"
    }
    list(status = status,
      indicator = if (status == "supported") indicator else NA_character_,
      n = length(at))
  })
  review_n <- vapply(judgments, `[[`, 0L, "n")
  data.frame(item_id = ids, requested_indicator_id = registry$requested_indicator_id,
    adjudicated_indicator_id = vapply(judgments, `[[`, "", "indicator"),
    content_status = vapply(judgments, `[[`, "", "status"),
    assessment_available = review_n > 0L, applicable_review_n = review_n,
    evidence_source_type = as.character(ifelse(review_n > 0L, "synthetic_fixture", NA_character_)),
    review_role = as.character(ifelse(review_n > 0L, "evaluation", NA_character_)))
}
