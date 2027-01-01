fixture_theory_spec <- function() {
  path <- system.file("extdata", "theory-specification.json", package = "SEMANTICA",
    mustWork = TRUE)
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

fixture_canary_C03 <- function() {
  bank <- data.frame(item_id = c("a1", "a2", "a3", "b1", "b2", "b3", "b4"),
    factor = rep(c("F1", "F2"), c(3L, 4L)),
    Facet = c("home", "home", "everyday", "home", "home", "everyday", "everyday"),
    indicator_id = c("G1", "G2", "G3", "G4", "G5", "G5", "G6"))
  list(bank = bank, supported_indicator = stats::setNames(bank$indicator_id, bank$item_id),
    quotas = c(F1 = 3L, F2 = 3L), form_length = 6L,
    form_A = c("a1", "a2", "a3", "b1", "b2", "b3"),
    form_B = c("a1", "a2", "a3", "b1", "b2", "b4"))
}

fixture_theory_blueprint <- function() {
  list(SyntheticDomain = list(description = "Synthetic definition",
    facets = list(SyntheticFacet = list(description = "Synthetic facet definition"))))
}

fixture_theory_bank <- function() {
  spec <- fixture_theory_spec()
  spec$item_families[[1L]]$n_generate <- 3L
  second <- spec$domains[[1L]]
  second$domain_id <- "D02"
  second$native_factor <- "OtherDomain"
  second$facets[[1L]]$facet_id <- "F02"
  second$facets[[1L]]$native_facet <- "OtherFacet"
  second$facets[[1L]]$indicators[[1L]]$indicator_id <- "I02"
  second$facets[[1L]]$indicators[[1L]]$response_process$hypothesis_id <- "H02"
  spec$domains[[2L]] <- second
  spec$item_families[[2L]] <- utils::modifyList(spec$item_families[[1L]],
    list(family_id = "IF02", slot_id = "S02", indicator_id = "I02"))
  spec$coverage_requirements[[2L]] <- list(indicator_id = "I02",
    requirement = "target", minimum_selected = 1L)
  factors <- fixture_theory_blueprint()
  factors$OtherDomain <- list(description = "Other synthetic definition",
    facets = list(OtherFacet = list(description = "Other synthetic facet")))
  items <- data.frame(item_id = c("A", "B", "C", "D"), slot_id = rep(c("S01", "S02"), each = 2L),
    item_text = c("Solicito apoyo.", "Pido tranquilidad.", "Busco ayuda.", "Hablo con otros."))
  list(spec = spec, factors = factors, items = items, protocol_id = "fixture-protocol",
    generation_id = "fixture-generation")
}

fixture_theory_review <- function() {
  f <- fixture_theory_bank()
  f$binding <- .tg_build_theory_binding(.tg_validate_theory_spec(f$spec), f$factors, f$protocol_id)
  packet <- .redesign_review_packet(f$binding$native_spec, f$items)
  f$candidates <- .tg_candidate_registry(packet, f$binding, f$generation_id)
  f$evidence <- f$candidates[rep(seq_len(nrow(f$candidates)), each = 2L), ]
  f$evidence$review_id <- paste0("fixture-judgment-", seq_len(nrow(f$evidence)))
  f$evidence$protocol_id <- f$protocol_id
  f$evidence$adjudicated_indicator_id <- f$evidence$requested_indicator_id
  f$evidence$reviewer_id <- rep(c("simulated-reviewer-1", "simulated-reviewer-2"), nrow(f$candidates))
  # Only this test harness exercises the branch for declared human reviews.
  f$evidence$evidence_source_type <- "human"
  f$evidence$review_role <- "selection"
  f$evidence$status <- "supported"
  f$evidence$rival_construct_id <- NA_character_
  f$evidence$exclusion_rule_id <- NA_character_
  f$evidence$rationale <- "Synthetic control. No human review was obtained."
  fields <- c("review_id", "item_id", "wording_hash", "theory_fingerprint", "review_key",
    "protocol_id", "requested_indicator_id", "adjudicated_indicator_id", "reviewer_id",
    "evidence_source_type", "review_role", "status", "rival_construct_id",
    "exclusion_rule_id", "scoring_key", "rationale")
  f$evidence <- f$evidence[fields]
  rownames(f$evidence) <- NULL
  f
}

fixture_theory_contract_inputs <- function() {
  f <- fixture_theory_review()
  f$items <- rbind(f$items, data.frame(item_id = c("E", "F"), slot_id = c("S01", "S02"),
    item_text = c("Hablo del problema.", "Recuerdo situaciones.")))
  f$candidates <- .tg_candidate_registry(.redesign_review_packet(f$binding$native_spec, f$items),
    f$binding, f$generation_id)
  f$frozen <- .tg_freeze_content_pool(f$binding, f$items,
    .tg_validate_content_evidence(f$evidence, f$candidates, f$binding), f$generation_id)
  refs <- c(
    "factor::SyntheticDomain" = "SyntheticDomain. Synthetic definition. Facets: SyntheticFacet: Synthetic facet definition",
    "factor::OtherDomain" = "OtherDomain. Other synthetic definition. Facets: OtherFacet: Other synthetic facet",
    "facet::SyntheticDomain::SyntheticFacet" = "SyntheticDomain. Synthetic definition. SyntheticFacet. Synthetic facet definition",
    "facet::OtherDomain::OtherFacet" = "OtherDomain. Other synthetic definition. OtherFacet. Other synthetic facet")
  ref_vectors <- rbind(c(1, 0, 0, 0), c(0, 1, 0, 0), c(1, 0, 0, 0), c(0, 1, 0, 0))
  rownames(ref_vectors) <- names(refs)
  f$refs <- list(vectors = ref_vectors, texts = refs)
  f$vectors <- rbind(c(.8, 0, .6, 0), c(.8, 0, 0, .6), c(0, .8, .6, 0),
    c(0, .8, 0, .6), c(.8, 0, -.6, 0), c(0, .8, 0, -.6))
  rownames(f$vectors) <- f$candidates$item_id
  f$prepared <- semantica_prepare_inputs(f$candidates, f$vectors, f$factors, f$refs)
  f$study <- list(mode = "pre_data", population = f$spec$population,
    intended_use = f$spec$intended_use, protocol_id = f$protocol_id)
  f$policy <- list(unsupported_item_policy = "exclude", semantic_admission_policy = "preserve_native",
    diagnostics = "off", allow_internal_esem_computation = FALSE)
  f
}
