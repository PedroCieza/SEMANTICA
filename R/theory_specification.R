# Validation checks the registered payload and its references.
.tg_object <- function(x, fields, label) {
  if (!is.list(x) || is.data.frame(x) || is.null(names(x)) || anyDuplicated(names(x)))
    stop(label, " must be an object with unique field names.", call. = FALSE)
  missing <- setdiff(fields, names(x))
  extra <- setdiff(names(x), fields)
  if (length(missing) || length(extra))
    stop(label, " has invalid fields. Missing: ", paste(missing, collapse = ", "),
      ". Unknown: ", paste(extra, collapse = ", "), ".", call. = FALSE)
  x[fields]
}

.tg_string <- function(x, label, allowed = NULL) {
  if (!.redesign_text(x, 1L) || (!is.null(allowed) && !x %in% allowed))
    stop("Invalid ", label, ".", call. = FALSE)
  unname(enc2utf8(x))
}

.tg_integer <- function(x, label, lower = 0L, upper = .Machine$integer.max) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
      x != trunc(x) || x < lower || x > upper)
    stop("Invalid ", label, ".", call. = FALSE)
  as.integer(x)
}

.tg_array <- function(x, label, validate, minimum = 0L) {
  if (!is.list(x) || is.object(x) || !is.null(names(x)) || length(x) < minimum)
    stop("Invalid ", label, " array.", call. = FALSE)
  lapply(x, validate)
}

.tg_strings <- function(x, label, minimum = 0L) {
  if (is.character(x) && is.null(names(x))) x <- as.list(x)
  vapply(.tg_array(x, label, function(s) .tg_string(s, label), minimum), identity, "")
}

.tg_fields <- function(x, strings = character(), arrays = character()) {
  for (field in strings) x[[field]] <- .tg_string(x[[field]], field)
  for (field in arrays) x[[field]] <- .tg_strings(x[[field]], field)
  x
}

.tg_unique_ids <- function(objects, field) {
  ids <- vapply(objects, `[[`, "", field)
  if (anyDuplicated(ids)) stop("Duplicate ", field, ".", call. = FALSE)
  ids
}

.tg_indicator_index <- function(spec) {
  index <- list()
  for (domain in spec$domains) for (facet in domain$facets) for (indicator in facet$indicators) {
    index[[indicator$indicator_id]] <- list(indicator = indicator,
      domain_id = domain$domain_id, facet_id = facet$facet_id,
      factor = domain$native_factor, facet = facet$native_facet)
  }
  index
}

.tg_validate_response_process <- function(x) {
  x <- .tg_object(x, c("hypothesis_id", "expected_process", "expected_direction",
    "disconfirming_evidence", "empirical_status"), "response_process")
  x <- .tg_fields(x, "hypothesis_id", "disconfirming_evidence")
  x$expected_process <- .tg_strings(x$expected_process, "expected_process", 1L)
  x$expected_direction <- .tg_string(x$expected_direction, "expected_direction",
    c("positive", "negative", "unresolved"))
  x$empirical_status <- .tg_string(x$empirical_status, "response-process empirical_status", "untested")
  x
}

.tg_validate_indicator <- function(x) {
  text <- c("indicator_id", "definition", "behavioral_manifestation")
  arrays <- c("relevant_contexts", "required_content", "excluded_content", "potential_nuisance_features")
  x <- .tg_object(x, c(text, "source_ids", arrays, "response_process", "rival_explanations"), "indicator")
  x <- .tg_fields(x, text, arrays)
  x$source_ids <- .tg_strings(x$source_ids, "source_ids", 1L)
  x$response_process <- .tg_validate_response_process(x$response_process)
  x$rival_explanations <- .tg_array(x$rival_explanations, "rival_explanations", function(r) {
    fields <- c("rival_id", "description", "relationship", "discrimination_criterion")
    r <- .tg_fields(.tg_object(r, fields, "rival explanation"), fields)
    r$relationship <- .tg_string(r$relationship, "rival relationship",
      c("competing_construct", "construct_irrelevant_process", "permissible_overlap"))
    r
  })
  .tg_unique_ids(x$rival_explanations, "rival_id")
  x
}

.tg_validate_theory_spec <- function(spec_list) {
  text <- c("theory_id", "theory_version", "construct_name", "measurement_model_type",
    "population", "language", "intended_use", "response_format", "empirical_status")
  root <- c("schema_version", text, "theoretical_sources", "response_bounds", "domains",
    "item_families", "coverage_requirements", "unresolved_assumptions")
  x <- .tg_fields(.tg_object(spec_list, root, "theory specification"),
    text, "unresolved_assumptions")
  x$schema_version <- .tg_integer(x$schema_version, "schema_version", 1L, 1L)
  if (!identical(x$measurement_model_type, "reflective"))
    stop("[REQUIRES HUMAN SPECIFICATION] Only reflective theories are supported.", call. = FALSE)
  x$empirical_status <- .tg_string(x$empirical_status, "empirical_status", "not_established")
  x$theoretical_sources <- .tg_array(x$theoretical_sources, "theoretical_sources", function(s) {
    fields <- c("source_id", "citation", "identifier", "source_role")
    s <- .tg_fields(.tg_object(s, fields, "theoretical source"), setdiff(fields, "identifier"))
    if (!is.null(s$identifier)) s$identifier <- .tg_string(s$identifier, "source identifier")
    s
  }, 1L)
  sources <- .tg_unique_ids(x$theoretical_sources, "source_id")
  x$domains <- .tg_array(x$domains, "domains", function(d) {
    fields <- c("domain_id", "native_factor", "name", "definition")
    d <- .tg_fields(.tg_object(d, c(fields, "facets"), "domain"), fields)
    d$facets <- .tg_array(d$facets, "facets", function(f) {
      fields <- c("facet_id", "native_facet", "name", "definition")
      f <- .tg_fields(.tg_object(f, c(fields, "indicators"), "facet"), fields)
      f$indicators <- .tg_array(f$indicators, "indicators", .tg_validate_indicator)
      f
    })
    d
  }, 1L)
  .tg_unique_ids(x$domains, "domain_id")
  facets <- do.call(c, lapply(x$domains, `[[`, "facets"))
  .tg_unique_ids(facets, "facet_id")
  .tg_unique_ids(do.call(c, lapply(facets, `[[`, "indicators")), "indicator_id")
  index <- .tg_indicator_index(x)
  for (entry in index) {
    if (!all(entry$indicator$source_ids %in% sources))
      stop("Indicator refers to an undeclared source: ", entry$indicator$indicator_id, call. = FALSE)
  }
  x$item_families <- .tg_array(x$item_families, "item_families", function(f) {
    text <- c("family_id", "slot_id", "indicator_id", "context_id", "instruction")
    arrays <- c("required_features", "excluded_features", "permissible_variations")
    f <- .tg_fields(.tg_object(f, c(text, arrays, "scoring_key", "n_generate", "min_supported"),
      "item family"), text, arrays)
    indicator <- index[[f$indicator_id]]$indicator
    if (is.null(indicator)) stop("Unknown family indicator_id: ", f$indicator_id, call. = FALSE)
    if (!f$context_id %in% indicator$relevant_contexts)
      stop("Unknown indicator context_id: ", f$context_id, call. = FALSE)
    f$scoring_key <- .tg_integer(f$scoring_key, "scoring_key", -1L, 1L)
    if (f$scoring_key == 0L) stop("Invalid scoring_key.", call. = FALSE)
    direction <- if (f$scoring_key == 1L) "positive" else "negative"
    if (!identical(indicator$response_process$expected_direction, direction))
      stop("Item-family scoring key requires a matching resolved response-process direction.",
        call. = FALSE)
    f$n_generate <- .tg_integer(f$n_generate, "n_generate", 1L)
    f$min_supported <- .tg_integer(f$min_supported, "min_supported", upper = f$n_generate)
    f
  }, 1L)
  .tg_unique_ids(x$item_families, "family_id")
  .tg_unique_ids(x$item_families, "slot_id")
  keys <- vapply(x$item_families, `[[`, 0L, "scoring_key")
  bounds <- x$response_bounds
  if (is.list(bounds) && is.null(names(bounds)) && length(bounds) == 2L &&
      all(vapply(bounds, function(y) is.numeric(y) && length(y) == 1L, FALSE)))
    bounds <- unlist(bounds, use.names = FALSE)
  x["response_bounds"] <- list(.semantica_score_range(bounds, keys))
  x$coverage_requirements <- .tg_array(x$coverage_requirements, "coverage_requirements", function(r) {
    r <- .tg_object(r, c("indicator_id", "requirement", "minimum_selected"), "coverage requirement")
    r$indicator_id <- .tg_string(r$indicator_id, "coverage indicator_id", names(index))
    r$requirement <- .tg_string(r$requirement, "requirement", c("mandatory", "target"))
    r$minimum_selected <- .tg_integer(r$minimum_selected, "minimum_selected")
    r
  })
  .tg_unique_ids(x$coverage_requirements, "indicator_id")
  x$fingerprint <- .tg_theory_fingerprint(x)
  structure(x, class = c("semantica_theory_spec", "list"))
}

.tg_theory_fingerprint <- function(spec_list) {
  spec_list <- unclass(spec_list)
  spec_list$fingerprint <- NULL
  .semantica_object_md5(spec_list, version = 2L)
}

.tg_read_theory_spec <- function(path) {
  path <- .tg_string(path, "theory specification path")
  if (!file.exists(path) || dir.exists(path)) stop("Theory specification file is unavailable.", call. = FALSE)
  .tg_validate_theory_spec(jsonlite::fromJSON(path, simplifyVector = FALSE))
}

.tg_verify_theory_spec <- function(spec) {
  if (!inherits(spec, "semantica_theory_spec") ||
      !identical(spec$fingerprint, .tg_theory_fingerprint(spec)))
    stop("Theory specification is invalid or changed after validation.", call. = FALSE)
}

.tg_validate_native_mapping <- function(spec, factors) {
  .tg_verify_theory_spec(spec)
  factors <- .semantica_run_normalize_factors(factors)
  for (domain in spec$domains) {
    if (!domain$native_factor %in% names(factors))
      stop("Unknown native factor: ", domain$native_factor, call. = FALSE)
    allowed <- names(factors[[domain$native_factor]]$facets)
    for (facet in domain$facets) {
      if (!facet$native_facet %in% allowed)
        stop("Unknown native facet for factor ", domain$native_factor, ": ", facet$native_facet, call. = FALSE)
    }
  }
  invisible(TRUE)
}

.tg_build_native_slots <- function(spec) {
  .tg_verify_theory_spec(spec)
  index <- .tg_indicator_index(spec)
  do.call(rbind, lapply(spec$item_families, function(f) {
    place <- index[[f$indicator_id]]
    data.frame(slot_id = f$slot_id, factor = place$factor, Facet = place$facet,
      indicator_id = f$indicator_id, context_id = f$context_id, instruction = f$instruction,
      scoring_key = f$scoring_key, n_generate = f$n_generate, min_supported = f$min_supported)
  }))
}

.tg_build_theory_binding <- function(spec, factors, protocol_id) {
  factors <- .semantica_run_normalize_factors(factors)
  .tg_validate_native_mapping(spec, factors)
  protocol_id <- .tg_string(protocol_id, "protocol_id")
  slots <- .tg_build_native_slots(spec)
  if (length(factors) < 2L || any(slots$min_supported == 0L))
    stop("[REQUIRES HUMAN SPECIFICATION] The native measurement constructor needs two or more factors and min_supported >= 1 in every slot.", call. = FALSE)
  instructions <- slots
  instructions$instruction <- vapply(spec$item_families, function(family)
    .tg_build_generation_instruction(spec, family$family_id), "")
  native <- .redesign_spec(factors, instructions, spec$population, spec$language, spec$response_format)
  .redesign_seal(list(schema = 1L, spec = spec, theory_fingerprint = spec$fingerprint,
    blueprint_id = .semantica_object_md5(factors), native_slots = slots, native_spec = native,
    protocol_id = protocol_id), "semantica_theory_binding")
}
