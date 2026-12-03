# Wording-bound ratings, conservative eligibility and per-slot content coverage.

#' Prepare or review an indicator-based candidate bank
#'
#' Each slot declares an intended indicator and a minimum distinct usable yield.
#' The review packet binds ratings to exact wording and slot. Two concordant
#' declared human reviews establish content readiness for the workflow. Model
#' reviews are retained as provenance. Conflicting reviews require adjudication.
#' @param factors Substantive factors with named facets.
#' @param slots Data frame with slot_id, factor, Facet, indicator_id, context_id,
#'   instruction, scoring_key, n_generate and min_supported.
#' @param population,language,response_format Intended population, item language
#'   and response format.
#' @param items Item data with item_id, slot_id and item_text. Supply existing
#'   items for offline use.
#' @param ratings Optional data frame with review_key, reviewer, source, status
#'   and rationale. Supported statuses are supported, conflict and ambiguous.
#' @param protocol_id,generation_id Identifiers for the review protocol and
#'   recorded generation attempt or imported bank.
#' @param session Optional generation session, used only when items are absent.
#' @param scale_name,scale_description Optional generation prompt context.
#' @param seed Fixed task seed for generation. Supply a fresh generation_id
#'   for an independent pool.
#' @return With no ratings, the exact review packet and any requested generation
#'   record. With ratings, a frozen candidate bank with per-slot deficits. Pass
#'   the reviewed bank as `study$content_pool` with prepared vectors for selection.
#' @export
semantica_indicator_pool <- function(factors, slots, population, language, response_format,
    items = NULL, ratings = NULL, protocol_id, generation_id, session = NULL,
    scale_name = NULL, scale_description = NULL, seed = NULL) {
  factors <- .semantica_run_normalize_factors(factors)
  spec <- .redesign_spec(factors, slots, population, language, response_format)
  if (!.redesign_text(protocol_id, 1L) || !.redesign_text(generation_id, 1L))
    stop("Declare the review protocol and item-bank or generation ID.", call. = FALSE)
  generated <- NULL
  if (is.null(items)) {
    if (!is.null(ratings) || is.null(session) || !.redesign_text(scale_name, 1L) ||
        !.redesign_text(scale_description, 1L))
      stop("Supply existing items or a generation session and prompt context.", call. = FALSE)
    checkpoint_dir <- getOption("semantica.indicator_checkpoint_dir")
    recovery <- NULL
    if (!is.null(checkpoint_dir)) {
      cap <- getOption("semantica.indicator_max_requests", nrow(spec$slots))
      if (!.redesign_text(checkpoint_dir, 1L) || length(checkpoint_dir) != 1L ||
          !is.numeric(cap) || length(cap) != 1L || !is.finite(cap) ||
          cap < 0 || cap > nrow(spec$slots) || cap != floor(cap))
        stop("Invalid indicator checkpoint directory or request limit.", call. = FALSE)
      recovery <- list(directory = checkpoint_dir, protocol_id = protocol_id,
                       max_requests = as.integer(cap))
    }
    generated <- .redesign_generate(spec, session, scale_name, scale_description,
                                     generation_id, seed, recovery = recovery)
    items <- generated$items
  }
  if (is.null(ratings)) return(list(protocol_id = protocol_id, generation_id = generation_id,
    review_packet = .redesign_review_packet(spec, items), generation = generated))
  if (!is.null(session)) stop("Review the frozen items without a generation session.", call. = FALSE)
  .redesign_freeze_pool(spec, items, ratings, protocol_id, generation_id)
}
.redesign_review_packet <- function(spec, items) {
  .redesign_verify(spec, "semantica_measurement_spec")
  fields <- c("item_id", "slot_id", "item_text")
  if (!is.data.frame(items) || anyDuplicated(names(items)) ||
      !all(fields %in% names(items)) ||
      !all(vapply(items[fields], .redesign_text, logical(1L), n = nrow(items))) ||
      anyDuplicated(items$item_id) || !all(items$slot_id %in% spec$slots$slot_id))
    stop("Invalid candidate IDs, wording, or slot mapping.", call. = FALSE)
  x <- as.data.frame(lapply(items[fields], enc2utf8))
  slot <- spec$slots[match(x$slot_id, spec$slots$slot_id), , drop = FALSE]
  x <- cbind(x, slot[c("factor", "Facet", "indicator_id", "context_id", "scoring_key")])
  x$review_key <- vapply(seq_len(nrow(x)), function(i)
    .semantica_object_md5(list(spec$id, as.list(x[i, ])), version = 2L),
    character(1L))
  rownames(x) <- NULL
  x
}

.redesign_freeze_pool <- function(spec, items, ratings, protocol_id, generation_id) {
  x <- .redesign_review_packet(spec, items)
  fields <- c("review_key", "reviewer", "source", "status", "rationale")
  if (!.redesign_text(protocol_id, 1L) || !.redesign_text(generation_id, 1L) ||
      !is.data.frame(ratings) || anyDuplicated(names(ratings)) ||
      !all(fields %in% names(ratings)) ||
      !all(vapply(ratings[fields], .redesign_text, logical(1L), n = nrow(ratings))))
    stop("Supply well-formed ratings and protocol and generation IDs.", call. = FALSE)
  ratings <- as.data.frame(lapply(ratings[fields], enc2utf8))
  if (!all(ratings$review_key %in% x$review_key) ||
      anyDuplicated(ratings[c("review_key", "reviewer")]) ||
      !all(ratings$source %in% c("human", "model", "other")) ||
      !all(ratings$status %in% c("supported", "conflict", "ambiguous")))
    stop("Rating is stale, duplicated, or has an invalid status.", call. = FALSE)

  human <- ratings[ratings$source == "human", , drop = FALSE]
  status <- vapply(split(human$status, human$review_key), function(y) {
    if (length(y) < 2L) return("unreviewed")
    if (length(unique(y)) == 1L) y[1L] else "ambiguous"
  }, character(1L))
  x$status <- unname(status[x$review_key])
  x$status[is.na(x$status)] <- "unreviewed"
  text <- enc2utf8(x$item_text)
  ambiguous_text <- names(which(vapply(split(x$slot_id, text),
    function(y) length(unique(y)) > 1L, logical(1L))))
  eligible <- x$status == "supported" & !text %in% ambiguous_text
  distinct <- eligible & !duplicated(data.frame(slot_id = x$slot_id, text = text,
                                               eligible = eligible))
  x$eligibility <- as.character(ifelse(x$status != "supported", x$status,
    ifelse(text %in% ambiguous_text, "cross_slot_exact_copy",
      ifelse(distinct, "eligible", "within_slot_exact_copy"))))
  coverage <- spec$slots[c("slot_id", "indicator_id", "min_supported")]
  coverage$supported <- tabulate(match(x$slot_id[distinct], coverage$slot_id),
                                 nbins = nrow(coverage))
  .redesign_seal(list(schema = 1L, spec = spec, generation_id = generation_id,
    protocol_id = protocol_id, ratings = ratings, candidates = x,
    eligible_ids = x$item_id[distinct], coverage = coverage,
    supported_indicator_ids = unique(x$indicator_id[distinct]),
    readiness = if (all(coverage$supported >= coverage$min_supported))
      "ready" else "incomplete"), "semantica_candidate_pool")
}
