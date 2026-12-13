# Calls the native parser, provider and attempt-accounting path once per slot.
.redesign_generate <- function(spec, session, scale_name, scale_description,
                               run_id, seed, arm = c("facet", "indicator"),
                               slot_ids = spec$slots$slot_id, checkpoint = NULL,
                               recovery = NULL) {
  .redesign_verify(spec, "semantica_measurement_spec")
  if (!is.null(checkpoint) && !is.function(checkpoint))
    stop("Supply a checkpoint callback or NULL.", call. = FALSE)
  arm <- match.arg(arm)
  seed <- .semantica_normalize_generation_seed(seed)
  if (is.null(seed) || !.redesign_text(run_id, 1L) ||
      !grepl("^[A-Za-z0-9_.-]+$", run_id) || !length(slot_ids) ||
      !.redesign_text(slot_ids, length(slot_ids)) ||
      anyDuplicated(slot_ids) || !all(slot_ids %in% spec$slots$slot_id))
    stop("Provide a run ID, seed, and unique declared slot IDs.", call. = FALSE)

  slots <- spec$slots[match(slot_ids, spec$slots$slot_id), , drop = FALSE]
  runs <- lapply(seq_len(nrow(slots)), function(i) {
    s <- slots[i, ]
    factor <- spec$factors[[s$factor]]
    facet <- factor$facets[[s$Facet]]
    if (!is.list(facet)) facet <- list(description = facet)
    facet$n_items <- as.integer(s$n_generate)
    if (arm == "indicator")
      facet$extra_instructions <- paste(c(facet$extra_instructions, s$instruction),
                                        collapse = "\n")
    factor$facets <- stats::setNames(list(facet), s$Facet)
    task_seed <- .semantica_derive_generation_task_seed(
      seed, s$factor, s$slot_id, 1L, s$n_generate)
    if (!is.null(recovery)) {
      session$.indicator_recovery <- list(directory = recovery$directory,
        protocol_id = recovery$protocol_id, run_id = run_id, spec_id = spec$id,
        seed = seed, slot = s$slot_id, slot_index = match(s$slot_id, spec$slots$slot_id),
        max_requests = recovery$max_requests)
      session$retry_max_tries <- 1L
      session$retry_on_failure <- FALSE
    }
    result <- tryCatch(
      semantica_generate_items(session, scale_name, scale_description,
        factors = stats::setNames(list(factor), s$factor), language = spec$language,
        response_format = spec$response_format, overgenerate = 1, max_retries = 1L,
        prompt_history = "omit", retain_responses = TRUE, verbose = FALSE,
        seed = task_seed),
      semantica_error_generation_incomplete = identity
    )
    complete <- !inherits(result, "semantica_error_generation_incomplete")
    audit <- if (complete) attr(result, "semantica_generation_metadata", exact = TRUE) else
      result$generation_failure
    text <- if (complete) result$item_text else audit$retained_items %||% character()
    candidates <- data.frame(
      item_id = if (length(text)) paste(run_id, match(s$slot_id, spec$slots$slot_id),
                                      seq_along(text), sep = "/") else character(),
      slot_id = rep(s$slot_id, length(text)), item_text = enc2utf8(text))
    record <- list(spec_id = spec$id, run_id = run_id, arm = arm,
      slot_id = s$slot_id, seed = task_seed,
      status = if (complete) "completed" else "incomplete",
      items = candidates, audit = audit)
    if (!is.null(checkpoint)) .semantica_preserve_caller_rng(checkpoint(record))
    record
  })
  list(spec_id = spec$id, run_id = run_id, arm = arm, slots = runs,
       items = do.call(rbind, lapply(runs, "[[", "items")))
}
