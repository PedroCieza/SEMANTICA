# Internal, versioned study artifacts. Existing result and bundle schemas are unchanged.
.redesign_seal <- function(x, type) {
  x$id <- .semantica_object_md5(x, version = 2L)
  structure(x, class = c(type, "list"))
}

.redesign_verify <- function(x, type, schema = 1L) {
  if (!inherits(x, type) || !identical(x$schema, schema))
    stop("Unsupported artifact type or schema.", call. = FALSE)
  payload <- unclass(x)
  payload$id <- NULL
  if (!identical(.redesign_seal(payload, type)$id, x$id))
    stop("Artifact changed after construction.", call. = FALSE)
  invisible(x)
}

.redesign_text <- function(x, n) {
  is.character(x) && length(x) == n && !anyNA(x) && all(nzchar(trimws(x)))
}

.redesign_spec <- function(factors, slots, population, language, response_format) {
  fields <- c("slot_id", "factor", "Facet", "indicator_id", "context_id",
              "instruction", "scoring_key", "n_generate", "min_supported")
  if (!is.list(factors) || length(factors) < 2L ||
      !.redesign_text(names(factors), length(factors)) || anyDuplicated(names(factors)) ||
      !is.data.frame(slots) || !nrow(slots) || anyDuplicated(names(slots)) ||
      !all(fields %in% names(slots)) ||
      !all(vapply(list(population, language, response_format), .redesign_text,
                  logical(1L), n = 1L)))
    stop("Invalid blueprint, measurement metadata, or slot table.", call. = FALSE)
  slots <- as.data.frame(slots[fields])
  if (!all(vapply(slots[fields[1:6]], .redesign_text, logical(1L), n = nrow(slots))) ||
      anyDuplicated(slots$slot_id))
    stop("Slot labels must be complete and slot IDs unique.", call. = FALSE)
  slots[fields[1:6]] <- lapply(slots[fields[1:6]], enc2utf8)
  if (!is.numeric(slots$scoring_key) || anyNA(slots$scoring_key) ||
      !all(slots$scoring_key %in% c(-1, 1)))
    stop("Each slot requires a scoring key of -1 or 1.", call. = FALSE)
  counts <- slots[c("n_generate", "min_supported")]
  if (!all(vapply(counts, function(x) is.numeric(x) &&
      all(is.finite(x) & x >= 1 & x <= .Machine$integer.max & x == trunc(x)),
      logical(1L))) || any(slots$min_supported > slots$n_generate))
    stop("Invalid slot candidate counts.", call. = FALSE)
  for (f in names(factors)) {
    description <- factors[[f]]
    definitions <- if (is.list(description)) description$facets else NULL
    facets <- names(definitions)
    if (!is.list(description) || !.redesign_text(description$description, 1L) ||
        (!is.list(definitions) && !is.character(definitions)) ||
        !length(facets) || !.redesign_text(facets, length(definitions)) ||
        anyDuplicated(facets) || !setequal(slots$Facet[slots$factor == f], facets))
      stop("Each declared factor/facet requires a slot.", call. = FALSE)
  }
  indicator_map <- unique(slots[c("indicator_id", "factor", "Facet")])
  if (!all(slots$factor %in% names(factors)) || anyDuplicated(indicator_map$indicator_id))
    stop("Each indicator must belong to one declared factor and facet.", call. = FALSE)
  rownames(slots) <- NULL
  .redesign_seal(list(schema = 1L, model = "reflective", factors = factors,
    slots = slots, population = enc2utf8(population), language = enc2utf8(language),
    response_format = enc2utf8(response_format)), "semantica_measurement_spec")
}
