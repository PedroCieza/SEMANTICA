fixture_archive_scores <- function(f, strengths) {
  bank <- f$bank
  bank$item_text <- paste("Synthetic archive control item", bank$item_id)
  bank$slot_id <- paste0("slot-", bank$item_id)
  bank$Facet <- "Control"
  slots <- bank[c("slot_id", "factor", "Facet", "indicator_id")]
  slots$context_id <- "fixture"
  slots$instruction <- "Defined fixture slot."
  slots$scoring_key <- slots$n_generate <- slots$min_supported <- 1L
  factors <- list(F1 = list(description = "Control F1", facets = list(Control = "F1 facet")),
    F2 = list(description = "Control F2", facets = list(Control = "F2 facet")))
  spec <- .redesign_spec(factors, slots, "Synthetic population", "English", "Agreement")
  packet <- .redesign_review_packet(spec, bank)
  ratings <- data.frame(review_key = rep(packet$review_key, each = 2L),
    reviewer = rep(c("Simulated reviewer 1", "Simulated reviewer 2"), nrow(bank)),
    source = "human", status = "supported", rationale = "Simulated evidence for this test only.")
  pool <- .redesign_freeze_pool(spec, bank, ratings, "fixture-protocol", "fixture-bank")
  policy <- .semantica_content_policy(list(selected_counts = f$quotas,
    blueprint_id = .semantica_object_md5(factors), prepared_id = NULL), pool)
  n <- nrow(bank)
  vectors <- matrix(0, nrow = n, ncol = n + 2L)
  vectors[cbind(seq_len(n), match(bank$factor, names(f$quotas)))] <- strengths
  vectors[cbind(seq_len(n), seq_len(n) + 2L)] <- sqrt(1 - strengths^2)
  cosines <- tcrossprod(vectors)
  dimnames(cosines) <- list(bank$item_id, bank$item_id)
  df <- data.frame(ID = bank$item_id, Dimension = bank$factor, Facet = bank$Facet)
  native <- semantica_audit_solutions(cosines, df, f$quotas,
    list(A = f$form_A, B = f$form_B), stage = "both", max_new_esem_fits = 0L, execute = TRUE,
    run_esem_during_search = FALSE, esem_weight = 0, pfa_mode = "off", preaco_min_slack = 0L,
    cohesion_retention = 1, .content_policy = policy, seed = 73L)
  list(native = native, cosines = cosines, df = df, policy = policy)
}

fixture_theory_native_run <- function(bank, strengths, conflict = character(), retention = 1,
    mandatory = character()) {
  raw <- fixture_theory_spec()
  template <- raw$domains[[1L]]
  template_facet <- template$facets[[1L]]
  template_indicator <- template_facet$indicators[[1L]]
  template_family <- raw$item_families[[1L]]
  factors <- list()
  raw$domains <- raw$item_families <- raw$coverage_requirements <- list()
  factor_ids <- unique(bank$factor)
  refs <- character()
  for (factor in factor_ids) {
    factors[[factor]] <- list(description = paste("Synthetic definition", factor),
      facets = list(Control = list(description = paste("Synthetic facet", factor))))
    refs[paste0("factor::", factor)] <- paste0(factor, ". Synthetic definition ", factor,
      ". Facets: Control: Synthetic facet ", factor)
    refs[paste0("facet::", factor, "::Control")] <- paste0(factor, ". Synthetic definition ",
      factor, ". Control. Synthetic facet ", factor)
    domain <- template
    domain$domain_id <- domain$native_factor <- factor
    facet <- template_facet
    facet$facet_id <- paste0("facet-", factor)
    facet$native_facet <- "Control"
    facet$indicators <- lapply(unique(bank$indicator_id[bank$factor == factor]), function(id) {
      indicator <- template_indicator
      indicator$indicator_id <- id
      family <- template_family
      family$family_id <- family$slot_id <- family$indicator_id <- id
      family$n_generate <- sum(bank$indicator_id == id)
      raw$item_families[[id]] <<- family
      raw$coverage_requirements[[id]] <<- list(indicator_id = id,
        requirement = if (id %in% mandatory) "mandatory" else "target",
        minimum_selected = 1L)
      indicator
    })
    domain$facets <- list(facet)
    raw$domains[[factor]] <- domain
  }
  raw$domains <- unname(raw$domains)
  raw$item_families <- unname(raw$item_families)
  raw$coverage_requirements <- unname(raw$coverage_requirements)
  protocol <- "simulated-reviews-only"
  generation <- "synthetic-native-bank"
  binding <- .tg_build_theory_binding(.tg_validate_theory_spec(raw), factors, protocol)
  items <- data.frame(item_id = bank$item_id, slot_id = bank$indicator_id,
    item_text = paste("Synthetic native fixture wording", bank$item_id))
  packet <- .redesign_review_packet(binding$native_spec, items)
  candidates <- .tg_candidate_registry(packet, binding, generation)
  review <- candidates[rep(seq_len(nrow(candidates)), each = 2L), ]
  review$review_id <- paste0("simulated-judgment-", seq_len(nrow(review)))
  review$protocol_id <- protocol
  review$adjudicated_indicator_id <- review$requested_indicator_id
  review$reviewer_id <- rep(c("simulated-reviewer-1", "simulated-reviewer-2"), nrow(candidates))
  review$evidence_source_type <- "human"
  review$review_role <- "selection"
  review$status <- ifelse(review$item_id %in% conflict, "conflict", "supported")
  review$rival_construct_id <- NA_character_
  review$exclusion_rule_id <- ifelse(review$item_id %in% conflict,
    paste0(review$requested_indicator_id, "/excluded_content/1"), NA_character_)
  review$rationale <- "Simulated judgments exercising the native declared-human branch."
  evidence <- .tg_validate_content_evidence(review[.tg_evidence_fields()], candidates, binding)
  pool <- .tg_freeze_content_pool(binding, items, evidence, generation)
  n <- nrow(bank)
  vectors <- matrix(0, n, n + 2L, dimnames = list(bank$item_id, NULL))
  vectors[cbind(seq_len(n), match(bank$factor, factor_ids))] <- strengths
  vectors[cbind(seq_len(n), seq_len(n) + 2L)] <- sqrt(1 - strengths^2)
  ref_vectors <- matrix(0, length(refs), n + 2L, dimnames = list(names(refs), NULL))
  ref_vectors[cbind(seq_along(refs), rep(seq_along(factor_ids), each = 2L))] <- 1
  prepared <- semantica_prepare_inputs(candidates, vectors, factors,
    list(vectors = ref_vectors, texts = refs))
  study <- list(mode = "pre_data", population = raw$population, intended_use = raw$intended_use,
    protocol_id = protocol, evidence_family = "synthetic")
  policy <- list(unsupported_item_policy = "exclude", semantic_admission_policy = "preserve_native",
    diagnostics = "off", allow_internal_esem_computation = TRUE)
  args <- list(scale_name = "Synthetic native control", scale_description = raw$intended_use,
    item_counts = semantica_item_count_config(selected = 3L),
    generation = semantica_generation_config(pool_topup = FALSE, pool_topup_min_slack = 0L),
    quality = semantica_quality_config(cohesion_retention = retention, within_similarity_target = .64,
      semantic_objective_mode = "legacy_target_burden",
      facet_constraint_mode = if (length(mandatory)) "presence" else "soft",
      redundancy = semantica_redundancy_policy()),
    resources = semantica_resource_config(cpu_cores = 1L),
    esem = semantica_esem_config(rotation = "oblimin", bounds = "none"),
    plots = semantica_plot_config(level = "none"),
    max.iter = 1L, max_total_iter = 1L, max_esem_fits = 1L,
    ants = 28L, elite_k = 10L, seed = 73L, verbose = FALSE)
  list(binding = binding, pool = pool, prepared = prepared, study = study, policy = policy, args = args)
}
