tg_ablation_prompt_pair <- function(prompt_text, label_spans, neutral_labels) {
  valid_text <- function(x) is.character(x) && !anyNA(x) && all(nzchar(x))
  columns <- c("start", "end", "label")
  if (!valid_text(prompt_text) || length(prompt_text) != 1L ||
      !is.data.frame(label_spans) || !identical(names(label_spans), columns) ||
      !nrow(label_spans) || !valid_text(label_spans$label) ||
      !valid_text(neutral_labels) || length(neutral_labels) != nrow(label_spans))
    stop("Supply explicitly registered spans and neutral labels.", call. = FALSE)
  positions <- c(label_spans$start, label_spans$end)
  if (!is.numeric(positions) || any(!is.finite(positions)) ||
      any(positions < 1L | positions > nchar(prompt_text) | positions != trunc(positions)) ||
      any(label_spans$end < label_spans$start))
    stop("Invalid registered character positions.", call. = FALSE)
  order <- order(label_spans$start)
  spans <- label_spans[order, ]
  labels <- neutral_labels[order]
  if (any(head(spans$end, -1L) >= tail(spans$start, -1L)) ||
      any(substring(prompt_text, spans$start, spans$end) != spans$label))
    stop("The registered label spans overlap or differ from the prompt.", call. = FALSE)
  parts <- character(2L * nrow(spans) + 1L)
  cursor <- 1L
  for (i in seq_len(nrow(spans))) {
    parts[2L * i - 1L] <- substr(prompt_text, cursor, spans$start[i] - 1L)
    parts[2L * i] <- labels[i]
    cursor <- spans$end[i] + 1L
  }
  parts[length(parts)] <- substr(prompt_text, cursor, nchar(prompt_text))
  offsets <- c(0L, head(cumsum(nchar(labels) - nchar(spans$label)), -1L))
  replacement <- data.frame(start = spans$start, end = spans$end, original_label = spans$label,
    neutral_label = labels, new_start = spans$start + offsets,
    new_end = spans$start + offsets + nchar(labels) - 1L)
  list(named_prompt = prompt_text, anonymized_prompt = paste(parts, collapse = ""),
    replacement_map = replacement)
}

tg_ablation_schedule <- function(conditions, replication_ids, seeds) {
  required <- c("named_theory", "anonymized_theory", "minimal_label")
  if (!is.character(conditions) || anyDuplicated(conditions) || !setequal(conditions, required) ||
      !is.character(replication_ids) || !length(replication_ids) || anyDuplicated(replication_ids) ||
      anyNA(replication_ids) || any(!nzchar(replication_ids)))
    stop("Register all three conditions and unique replications.", call. = FALSE)
  expected <- expand.grid(replication_id = replication_ids, condition = conditions,
    stringsAsFactors = FALSE, KEEP.OUT.ATTRS = FALSE)
  fields <- c("replication_id", "condition", "seed")
  if (!is.data.frame(seeds) || !identical(names(seeds), fields) || nrow(seeds) != nrow(expected) ||
      anyDuplicated(seeds[fields[1:2]]) || !is.numeric(seeds$seed) ||
      any(!is.finite(seeds$seed) | seeds$seed < 0 | seeds$seed > .Machine$integer.max |
        seeds$seed != trunc(seeds$seed)))
    stop("Register one valid seed per condition and replication.", call. = FALSE)
  out <- merge(expected, seeds, by = fields[1:2], sort = FALSE)
  if (nrow(out) != nrow(expected)) stop("The seed registry does not cover the schedule.", call. = FALSE)
  out$terminal_status <- "planned"
  out
}

tg_ablation_evaluate <- function(generated_candidates, evaluation_evidence, schedule) {
  # Each batch holds replication_id, condition, theory_binding, and a native
  # theory candidate registry. Only held-out synthetic fixture evidence is used.
  evaluate <- utils::getFromNamespace(".tg_evaluate_synthetic_ablation", "SEMANTICA")
  evaluate(generated_candidates, evaluation_evidence, schedule)
}
