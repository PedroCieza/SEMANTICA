test_that("report-only reliability preserves decisions and refuses unverified matrices", {
  ids <- paste0("i", 1:6)
  assignment <- setNames(rep(c("A", "B"), each = 3L), ids)
  z <- withr::with_seed(71L, {
    traits <- matrix(rnorm(800), ncol = 2L)
    noise <- matrix(rnorm(2400), ncol = 6L)
    .58 * traits[, rep(1:2, each = 3L)] + sqrt(1 - .58^2) * noise
  })
  colnames(z) <- ids
  policy <- list(reliability = "report_only")
  assess <- function(...) semantica_assess_form_adequacy(factor_assignment = assignment,
    response_policy = policy, ...)
  descriptive <- assess(responses = z, structure_disposition = "advance")
  expect_lt(descriptive$min_alpha, .70)
  expect_identical(descriptive$joint_disposition, "advance")
  expect_identical(assess(responses = z)$joint_disposition, "unavailable")
  expect_identical(assess(responses = z, structure_disposition = "advance",
    max_htmt = descriptive$htmt)$joint_disposition, "defer")
  expect_identical(assess(correlation = cor(z), structure_disposition = "advance")$joint_disposition,
    "unavailable")
  expect_error(assess(responses = cor(z)), "item matrix")
  expect_identical(semantica_assess_form_adequacy(cor(z), assignment, "advance")$joint_disposition, "defer")
  expect_identical(semantica_assess_form_adequacy(factor_assignment = assignment, responses = z,
    structure_disposition = "advance", response_policy = list(reliability = "interval", minimum = .70))$joint_disposition,
    "unavailable")
  audit <- semantica_pool_adequacy(factor_assignment = assignment, select_per_factor = c(A = 3L, B = 3L),
    max_combinations = 1L, response_policy = policy, responses = z[, rev(ids)])
  expect_identical(audit$supported_forms, 1L)
  expect_equal(audit$forms$min_alpha, descriptive$min_alpha)
  expect_equal(audit$n_obs, 400L)
})

test_that("interval boundaries and missing draws obey the registered rule", {
  fit <- list(alpha = c(A = .8, B = .75), htmt = .4, min_item_contrast = .5)
  policy <- list(reliability = "interval", minimum = .7, max_htmt = .85)
  interval <- data.frame(lower = c(.7, .77), upper = c(.85, .9))
  evaluate <- function() .semantica_response_criteria(fit, policy, interval)$disposition
  expect_identical(evaluate(), "advance")
  interval$lower[1L] <- .68
  interval$upper[1L] <- .70
  expect_identical(evaluate(), "defer")
  interval$upper[1L] <- .699
  expect_identical(evaluate(), "stop")
  interval[1L, ] <- NA_real_
  expect_identical(evaluate(), "unavailable")
})

test_that("reference exact traversal uses native legality and Pareto tolerance on 16 and 81 forms", {
  for (n in 2:3) {
    slots <- setNames(lapply(seq_len(4L), function(i) paste0(i, "_", seq_len(n))), letters[1:4])
    ids <- unlist(slots, use.names = FALSE)
    labels <- setNames(rep(c("A", "B"), each = 2L * n), ids)
    facets <- setNames(rep(names(slots), each = n), ids)
    refs <- c("rA", "rB")
    all_ids <- c(ids, refs)
    domains <- c(labels, "A", "B")
    S <- .6 * outer(domains, domains, "==") + diag(.4, length(all_ids))
    dimnames(S) <- list(all_ids, all_ids)
    evidence <- semantica_reference_evidence(list(A = "rA", B = "rB"), covariance = S,
      source = "synthetic control", method = "known answer", justification = "parity", source_family = "synthetic")
    rules <- list(item.facet.lookup = facets, facets.by.factor = list(A = c("a", "b"), B = c("c", "d")),
      duplicate_cluster_id = setNames(ids, ids), facet_constraint_mode = "presence",
      facet_min_per_facet = 1L, facet_max_imbalance = 1L)
    counts <- c(A = 2L, B = 2L)
    eligible <- split(ids, labels)
    context <- .semantica_reference_context(evidence, labels, names(eligible), counts, rules)
    choices <- .semantica_reference_exact_choices(eligible, rules, counts, n^4)
    state <- new.env()
    .semantica_reference_enumerate(state, context, choices, n^4)
    model <- .semantica_reference_result(context, state)
    expect_true(model$complete)
    expect_equal(model$assessment$traversed, n^4)
    expect_equal(model$observed_forms, n^4)
    expect_null(model$recommended_items)
    oracle <- expand.grid(slots, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
    canonical <- function(forms) sort(vapply(forms, function(x) paste(sort(x), collapse = "|"), character(1L)))
    expect_identical(canonical(model$shortlist),
      canonical(lapply(seq_len(nrow(oracle)), function(i) unname(as.character(oracle[i, ])))))
    expect_equal(model$criteria[[1L]], .semantica_reference_evaluate(context, unname(as.character(oracle[1L, ])))$criteria)
    .semantica_reference_enumerate(state, context, choices, 1L)
    truncated <- .semantica_reference_result(context, state)
    expect_false(truncated$complete)
    expect_true(truncated$archive_truncated)
    expect_null(truncated$recommended_items)
    expect_equal(truncated$assessment$full_frontier_size, n^4)
    expect_identical(.semantica_reference_exact_choices(eligible, rules, counts, n^4 - 1L)$status, "cap_exceeded")
  }
  big <- .semantica_reference_exact_choices(list(A = as.character(1:3000)),
    list(facet_constraint_mode = "soft"), c(A = 1500L), 100L)
  expect_identical(big$status, "cap_exceeded")
  expect_true(is.infinite(big$upper_bound))
})

study_prepared_fixture <- function() {
  native <- readRDS(testthat::test_path("fixtures", "benchmark-prepared-C01.rds"))
  bank <- native$selection$items
  groups <- split(seq_len(nrow(bank)), interaction(bank$factor, bank$Facet))
  bank <- bank[unlist(Map(utils::head, groups, rep(c(2L, 2L, 1L, 1L), each = 2L))), ]
  prepared <- semantica_prepare_inputs(bank, native$selection$embeddings[bank$item_id, , drop = FALSE],
    native$arguments$factors, native$selection$references, compute = native$arguments$compute)
  refs <- setNames(as.list(c("reference_a", "reference_b")), names(native$arguments$factors))
  ids <- c(bank$item_id, unlist(refs, use.names = FALSE))
  registry <- data.frame(item_id = ids, item_text = c(bank$item_text, "External A", "External B"),
    key = rep(1L, length(ids)))
  registry$key[1L] <- -1L
  groups <- match(c(bank$factor, names(refs)), names(refs))
  generate <- function(seed) withr::with_seed(seed, {
    traits <- matrix(rnorm(600), ncol = 2L)
    loading <- c(rep(c(.96, .3, .95), length.out = nrow(bank)), .98, .98)
    rows <- sweep(traits[, groups], 2L, loading, "*") +
      sweep(matrix(rnorm(300 * length(ids)), nrow = 300), 2L, sqrt(1 - loading^2), "*")
    rows <- 1L + (rows > -0.5) + (rows > 0) + (rows > 0.5)
    dimnames(rows) <- list(NULL, ids)
    rows
  })
  panel <- semantica_reference_evidence(refs, data = generate(3001L), source = "offline control",
    method = "separate reference item", justification = "known-answer engineering fixture",
    source_family = "synthetic", data_role = "development",
    sample_id = "synthetic-development", item_registry = registry)
  study <- list(mode = "response_development", protocol_id = "engineering-fixture",
    population = "Synthetic engineering control", intended_use = "Exercise workflow interfaces",
    evidence_family = "synthetic",
    reference_evidence = panel, response_policy = list(reliability = "report_only", structure = "report_only"),
    max_htmt = .85, score_range = c(1, 4), reference_search = list(solver = "auto", max_forms = 16L))
  list(native = native, bank = bank, prepared = prepared, registry = registry, study = study, generate = generate)
}

test_that("registered plan executes offline and validation binds exact wording, keys and role", {
  fixture <- study_prepared_fixture()
  prepared <- fixture$prepared
  study <- fixture$study
  options <- list(scale_name = "Registered fixture", scale_description = "Offline check",
    factors = prepared$factors, selected_items = fixture$native$arguments$item_counts$selected,
    prepared_inputs = prepared, study = study, seed = 401L, aco = "fast", workers = 1L)
  plan <- do.call(semantica_run_plan, options)
  expect_equal(plan$approximate_raw_generation_target, 0L)
  expect_identical(plan$study$mode, "response_development")
  stale <- plan
  stale$execution_spec$study$intended_use <- "changed"
  expect_error(semantica_execute(stale), "plan changed")
  expect_error(semantica_execute(plan, seed = 400L), "new registered plan")
  x <- options
  x$study$mode <- "pre_data"
  expect_error(do.call(semantica_run_plan, x), "cannot use participant")
  x <- options
  x$study$reference_evidence$data_role <- "evaluation"
  expect_error(do.call(semantica_run_plan, x), "development panels")
  forbidden <- function(...) stop("unexpected live provider or search")
  local_mocked_bindings(.call_chat = forbidden, .call_embed = forbidden,
    semantica_generate_items = forbidden, semantica_embed = forbidden, .package = "SEMANTICA")
  result <- suppressWarnings(semantica_execute(plan, verbose = FALSE))
  expect_identical(result$reference_selection$assessment$solver, "exact")
  expect_true(result$reference_selection$complete)
  expect_equal(result$reference_selection$assessment$assessed, 16L)
  items <- semantica_items(result)
  expect_identical(items$item_id, result$best_items)
  expect_equal(items$key, fixture$registry$key[match(items$item_id, fixture$registry$item_id)])
  responses <- fixture$generate(3002L)
  keyed <- responses
  responses[, fixture$registry$key == -1L] <- 5 - responses[, fixture$registry$key == -1L, drop = FALSE]
  analysis <- list(dataset_role = "evaluation", overlap_declaration = "none", held_out = TRUE,
    assessment = list(source_id = "synthetic-evaluation", population = study$population,
      overlap_basis = "Separate seeded rows", administered_items = fixture$registry,
      missing = "error", provisional_resolution = "Fixture assesses the displayed provisional form"))
  wrong <- analysis
  wrong$assessment$source_id <- "synthetic-development"
  expect_error(semantica_validate(result, responses, response_analysis = wrong), "used for development")
  wrong <- analysis
  wrong$assessment$administered_items$item_text[match(items$item_id[1L], fixture$registry$item_id)] <- "Edited"
  expect_error(semantica_validate(result, responses, response_analysis = wrong), "wording")
  wrong <- analysis
  at <- match(items$item_id[1L], fixture$registry$item_id)
  wrong$assessment$administered_items$key[at] <- -wrong$assessment$administered_items$key[at]
  expect_error(semantica_validate(result, responses, response_analysis = wrong), "Scoring keys differ")
  local_mocked_bindings(ACO_with_ESEM = forbidden, .package = "SEMANTICA")
  validated <- suppressWarnings(semantica_validate(result, responses[, rev(colnames(responses))],
    response_analysis = analysis, verbose = FALSE))
  expect_identical(semantica_items(validated), items)
  fit <- validated$response_assessment$adequacy
  expected <- semantica_assess_form_adequacy(factor_assignment = setNames(items$factor, items$item_id),
    responses = keyed, response_policy = study$response_policy)
  expect_equal(fit$alpha, expected$alpha)
  expect_equal(fit$joint_disposition, expected$joint_disposition)
  expect_equal(fit$n_obs, nrow(responses))
  expect_identical(fit$evidence_source, "synthetic_rows")
  evidence <- semantica_evidence_status(validated)
  expect_false(evidence$participant_based[evidence$evidence == "reliability"])
  expect_false(validated$scale$participant_data)
  expect_identical(summary(validated)$response_assessment, validated$response_assessment)
  prefix <- tempfile("registered-result")
  paths <- semantica_export(validated, prefix, quiet = TRUE)
  expect_true(file.exists(paths$shortlist))
  expect_true(file.exists(paths$response_assessment))
  bundle <- tempfile(fileext = ".rds")
  semantica_save_bundle(validated, bundle, write_manifest = FALSE)
  restored <- semantica_load_bundle(bundle)
  expect_identical(restored$response_assessment, validated$response_assessment)
  expect_identical(semantica_items(restored), items)
})

test_that("indicator readiness reports a review deficit before any provider work", {
  fixture <- study_prepared_fixture()
  bank <- fixture$bank
  slots <- unique(bank[c("factor", "Facet")])
  slots$slot_id <- slots$indicator_id <- paste(slots$factor, slots$Facet, sep = "/")
  slots$context_id <- "fixed"
  slots$instruction <- paste("Represent", slots$Facet, "with a distinct behavior")
  slots$scoring_key <- 1L
  slots$n_generate <- 2L
  slots$min_supported <- 1L
  bank$slot_id <- paste(bank$factor, bank$Facet, sep = "/")
  args <- list(factors = fixture$prepared$factors, slots = slots, population = "Control",
    language = "English", response_format = "Ordered responses", items = bank,
    protocol_id = "indicator-fixture", generation_id = "recorded-bank")
  packet <- do.call(semantica_indicator_pool, args)$review_packet
  good <- packet$review_key[packet$slot_id != slots$slot_id[1L]]
  ratings <- data.frame(review_key = rep(good, 2L), reviewer = rep(c("one", "two"), each = length(good)),
    source = "human", status = "supported", rationale = "Assigned indicator")
  args$ratings <- ratings
  pool <- do.call(semantica_indicator_pool, args)
  expect_identical(pool$readiness, "incomplete")
  study <- list(mode = "pre_data", protocol_id = "control-content", population = "Control",
    intended_use = "Blueprint review", content_pool = pool)
  plan <- semantica_run_plan("Content", "Review", fixture$prepared$factors, study = study, seed = 100L)
  expect_identical(plan$study$content$deficits$slot_id, slots$slot_id[1L])
  blocked <- tryCatch(semantica_execute(plan, verbose = FALSE), error = identity)
  expect_s3_class(blocked, "semantica_error_content_requirement_infeasible")
  expect_equal(nrow(blocked$candidate_items), nrow(bank))
  expect_identical(blocked$deficits$slot_id, slots$slot_id[1L])

  study$provisional_reporting <- TRUE
  expect_error(semantica_run_plan("Content", "Review", fixture$prepared$factors,
    study = study, seed = 100L), "requires pre_data mode and prepared inputs")
  forbidden <- function(...) stop("Unexpected provider request.")
  local_mocked_bindings(.call_chat = forbidden, .call_embed = forbidden,
    .semantica_perform_request = forbidden, .package = "SEMANTICA")
  run <- fixture$native$arguments
  run$prepared_inputs <- fixture$prepared
  run$compute <- fixture$prepared$compute
  run$seed <- 100L
  run$ants <- run$max_total_iter <- run$max_esem_fits <- 1L
  run$pfa <- semantica_pfa_config(mode = "off")
  without_observations <- study
  without_observations$provisional_reporting <- without_observations$content_pool <- NULL
  baseline <- do.call(semantica_run_custom, c(run, list(study = without_observations)))
  result <- do.call(semantica_run_custom, c(run, list(study = study)))
  decision <- result$selection_decision
  expect_identical(result$best_items, baseline$best_items)
  expect_identical(result$advanced$optimization$objective_context,
    baseline$advanced$optimization$objective_context)
  expect_identical(decision$status, "provisional_partially_reviewed")
  expect_identical(decision$provisional_items, baseline$best_items)
  expect_identical(decision$recommended_items, character())
  expect_identical(decision$feasibility, "pass")
  expect_identical(decision$expert_content_status, "not_assessed")
  expect_identical(decision$empirical_validity, "not_established")
  expect_identical(decision$structure$status, "unavailable")
  expect_true(any(decision$content$item_status == "unassessed"))
  expect_true(any(decision$content$item_status == "declared_supported"))
  expect_false(any(semantica_items(result)$recommended))
  expect_identical(semantica_evidence_status(result)$status[
    semantica_evidence_status(result)$evidence == "declared_indicator_review"], "partially_reviewed")
  expect_identical(result$resource_ledger$preparation$generation_requests, 0L)
  expect_identical(result$resource_ledger$preparation$embedding_requests, 0L)
  path <- tempfile(fileext = ".rds")
  semantica_save_bundle(result, path, write_manifest = FALSE)
  expect_identical(semantica_load_bundle(path)$selection_decision, decision)

  edited_args <- args
  edited_args$items$item_text[1L] <- "Different wording under the same ID"
  # The edited item is in the unreviewed slot. A new seal is valid for that
  # roster but cannot be used with the original prepared inputs.
  stale <- study
  stale$content_pool <- do.call(semantica_indicator_pool, edited_args)
  expect_error(do.call(semantica_run_custom, c(run, list(study = stale))), "wording or facet")
})

test_that("sealed reference assessment records are reused after interruption", {
  fixture <- study_prepared_fixture()
  prepared <- fixture$prepared
  items <- prepared$items
  factors <- names(prepared$factors)
  counts <- setNames(rep(4L, length(factors)), factors)
  eligible <- split(items$item_id, items$factor)
  rules <- list(item.facet.lookup = setNames(items$Facet, items$item_id),
    facets.by.factor = lapply(eligible, function(ids) unique(items$Facet[match(ids, items$item_id)])),
    facet_constraint_mode = "presence", facet_min_per_facet = 1L, facet_max_imbalance = 1L)
  context <- .semantica_reference_context(fixture$study$reference_evidence,
    setNames(items$factor, items$item_id), factors, counts, rules)
  choices <- .semantica_reference_exact_choices(eligible, rules, counts, 16L)
  expect_equal(choices$upper_bound, 16L)
  cache <- .semantica_fit_cache_context(withr::local_tempdir())
  original <- .semantica_reference_evaluate
  calls <- 0L
  interrupted <- FALSE
  local_mocked_bindings(.semantica_reference_evaluate = function(...) {
    calls <<- calls + 1L
    if (calls == 4L && !interrupted)
      signalCondition(structure(list(message = "fixture interruption", call = NULL),
        class = c("interrupt", "condition")))
    original(...)
  }, .package = "SEMANTICA")
  state <- new.env()
  tryCatch(.semantica_reference_enumerate(state, context, choices, 16L, cache = cache),
    interrupt = function(e) interrupted <<- TRUE)
  expect_true(interrupted)
  expect_equal(length(list.files(cache$directory)), 3L)
  .semantica_reference_enumerate(state, context, choices, 16L, cache = cache)
  resumed <- .semantica_reference_result(context, state)
  expect_equal(resumed$assessment$evaluations_reused, 3L)
  expect_equal(resumed$assessment$new_evaluations, 13L)
  expect_true(resumed$complete)
  .semantica_reference_enumerate(state, context, choices, 16L)
  replay <- .semantica_reference_result(context, state)
  expect_identical(resumed$criteria, replay$criteria)
  expect_identical(resumed$shortlist, replay$shortlist)
})

test_that("native ACO content priority governs proposals, archives and provisional selection", {
  fixture <- study_prepared_fixture()
  bank <- fixture$bank
  slot <- paste(bank$factor, bank$Facet, sep = "/")
  varied <- slot[duplicated(slot)][1L]
  keep <- !duplicated(slot) | slot == varied
  bank <- bank[keep, ]
  bank$slot_id <- slot[keep]
  alternative <- which(bank$slot_id == varied)
  content_id <- bank$item_id[alternative[1L]]
  geometry_id <- bank$item_id[alternative[2L]]
  factors <- fixture$prepared$factors
  counts <- fixture$native$arguments$item_counts$selected
  vectors <- fixture$native$selection$embeddings[bank$item_id, , drop = FALSE]
  vectors[,] <- 0
  strength <- rep(.8, nrow(bank))
  strength[alternative[1L]] <- .18
  vectors[cbind(seq_len(nrow(bank)), match(bank$factor, names(factors)))] <- strength
  vectors[cbind(seq_len(nrow(bank)), seq_len(nrow(bank)) + length(factors))] <- sqrt(1 - strength^2)
  compute <- fixture$prepared$compute
  prepared <- semantica_prepare_inputs(bank, vectors, factors,
    fixture$native$selection$references, compute = compute)
  slots <- unique(bank[c("slot_id", "factor", "Facet")])
  slots$indicator_id <- slots$slot_id
  slots$context_id <- "fixed"
  slots$instruction <- "Cover the declared behavior."
  slots$scoring_key <- 1L
  slots$n_generate <- 2L
  slots$min_supported <- 1L
  pool_args <- list(factors = factors, slots = slots, population = "Control",
    language = "English", response_format = "Ordered responses", items = bank,
    protocol_id = "content-first-fixture", generation_id = "recorded-candidates")
  packet <- do.call(semantica_indicator_pool, pool_args)$review_packet
  pool_args$ratings <- data.frame(review_key = packet$review_key[packet$item_id == content_id],
    reviewer = c("one", "two"), source = "human", status = "supported", rationale = "Fixture label.")
  study <- list(mode = "pre_data", protocol_id = "content-first-fixture", population = "Control",
    intended_use = "Offline engineering control", selection_policy = "content_first",
    content_pool = do.call(semantica_indicator_pool, pool_args))
  forbidden <- function(...) stop("Unexpected provider request.")
  local_mocked_bindings(.call_chat = forbidden, .call_embed = forbidden,
    .semantica_perform_request = forbidden, .package = "SEMANTICA")
  run <- fixture$native$arguments
  run$prepared_inputs <- prepared
  run$compute <- compute
  run$generation <- semantica_generation_config(pool_topup = FALSE, pool_topup_min_slack = 0L)
  run$quality <- semantica_quality_config(facet_constraint_mode = "presence",
    semantic_objective_mode = "legacy_target_burden", within_similarity_target = .64,
    cohesion_retention = 1,
    redundancy = semantica_redundancy_policy())
  run$seed <- 401L
  run$ants <- 8L
  run$max_total_iter <- run$max_esem_fits <- 1L
  run$fit_calibration$warmup_iters <- 0L
  run$resources <- semantica_resource_config(cpu_cores = 1L)
  run$diagnostics <- semantica_diagnostics_config(final_fit = "off", semantic_stability = FALSE)
  run$pfa <- semantica_pfa_config(mode = "off")
  run$study <- study
  legacy <- run
  legacy$study$content_pool <- NULL
  legacy$study$selection_policy <- NULL
  baseline <- do.call(semantica_run_custom, legacy)
  legacy$study$selection_policy <- "legacy"
  expect_identical(do.call(semantica_run_custom, legacy)$best_items, baseline$best_items)

  trace <- withr::local_tempdir()
  withr::local_options(list(SEMANTICA.candidate_trace_dir = trace))
  content <- do.call(semantica_run_custom, run)
  opt <- content$advanced$optimization
  expect_true(geometry_id %in% baseline$best_items)
  expect_true(content_id %in% content$best_items)
  expect_lt(opt$objective_context$grouped_components$semantic_content$score,
    baseline$advanced$optimization$objective_context$grouped_components$semantic_content$score)
  preference <- opt$objective_context$content_preference
  expect_identical(preference$distinct_indicators, 1L)
  expect_identical(preference$supported_items, 1L)
  expect_equal(preference$score, (sum(counts) + 2) / (sum(counts) * (sum(counts) + 2)))
  expect_false(opt$objective_context$components$semantic)
  expect_identical(opt$elite_archive_items[[1L]], content$best_items)
  expect_identical(opt$objective_context$proposal_score_schema, "content-first-v1")
  expect_identical(opt$objective_context$final_score_schema, "content-first-v1")
  expect_identical(opt$evaluation_telemetry$esem_fits_started, 0L)
  expect_equal(opt$total_iterations, 1L)
  expect_identical(content$selection_decision$structure$status, "unavailable")
  expect_identical(content$selection_decision$recommended_items, character())
  events <- lapply(unlist(lapply(list.files(trace, full.names = TRUE), readLines)), jsonlite::fromJSON)
  scored <- Filter(function(x) identical(x$event, "proposal_scored"), events)
  expect_length(scored, 2L * run$ants)
  expect_true(any(vapply(scored, function(x) x$score == 0, logical(1L))))
  expect_true(any(vapply(scored, function(x) x$score == preference$score, logical(1L))))
  expect_identical(content$resource_ledger$preparation$generation_requests, 0L)
  expect_identical(content$resource_ledger$preparation$embedding_requests, 0L)

  diagnostic <- run
  diagnostic$pfa <- semantica_pfa_config(mode = "objective", weight = .9,
    during_search = TRUE, final_extraction = "principal")
  diagnostic$run_esem_during_search <- TRUE
  diagnostic$esem_weight <- .8
  descriptive <- do.call(semantica_run_custom, diagnostic)
  expect_identical(descriptive$best_items, content$best_items)
  expect_identical(descriptive$advanced$optimization$elite_archive_scores, opt$elite_archive_scores)
  expect_true(isTRUE(descriptive$advanced$optimization$pfa_diagnostics$available))
  expect_identical(descriptive$study$proxy_settings$effective_pfa_weight, 0)
  expect_identical(descriptive$study$proxy_settings$effective_esem_weight, 0)

  fallback <- run
  pool_args$ratings$source <- "model"
  fallback$study$content_pool <- do.call(semantica_indicator_pool, pool_args)
  tied <- do.call(semantica_run_custom, fallback)
  expect_identical(tied$selection_decision$content$status, "unassessed")
  expect_identical(tied$selection_decision$preference_status, "unresolved_observed_tie")
  expect_identical(tied$selection_decision$observed_best_count, 2L)
  expect_length(tied$selection_decision$shortlist, 2L)
  expect_identical(tied$selection_decision$recommended_items, character())
  expect_false(identical(preference$cache_policy_id,
    tied$advanced$optimization$objective_context$content_preference$cache_policy_id))

  excluded <- run
  forced <- which(bank$slot_id != varied)[1L]
  excluded$quality$redundancy <- semantica_redundancy_policy(judgments = data.frame(
    item_a = content_id, item_b = bank$item_id[forced],
    text_a = bank$item_text[alternative[1L]], text_b = bank$item_text[forced],
    decision = "conflict", source = "human", reviewer = "Fixture", rationale = "Declared direct conflict"))
  constrained <- do.call(semantica_run_custom, excluded)
  expect_true(geometry_id %in% constrained$best_items)
  expect_false(content_id %in% constrained$best_items)
  expect_equal(length(constrained$best_items), sum(counts))

  stale <- run
  edited <- bank
  edited$item_text[alternative[1L]] <- "Edited wording under the same item ID."
  stale$prepared_inputs <- semantica_prepare_inputs(edited, vectors, factors,
    fixture$native$selection$references, compute = compute)
  expect_error(do.call(semantica_run_custom, stale), "wording or facet")
  path <- tempfile(fileext = ".rds")
  semantica_save_bundle(content, path, write_manifest = FALSE)
  restored <- semantica_load_bundle(path)
  expect_identical(restored$selection_decision, content$selection_decision)
  expect_identical(restored$optimization$objective_context$content_preference, preference)
})
