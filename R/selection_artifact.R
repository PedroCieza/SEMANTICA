# Provider-free selection via native prepared inputs and bounded policy.
.redesign_policy <- function(native_args, redundancy = NULL) {
  allowed <- c("ants", "max.iter", "max_total_iter", "max_esem_fits", "seed",
               "esem", "pfa", "fit_calibration", "diagnostics", "resources",
               "plots", "esem_failure_policy", "uncalibrated_esem_policy",
               "esem_weight", "run_esem_during_search")
  if (!is.list(native_args) || is.null(names(native_args)) ||
      anyDuplicated(names(native_args)) || !all(names(native_args) %in% allowed) ||
      is.null(.semantica_normalize_generation_seed(native_args$seed)))
    stop("Supply approved native options and a fixed seed.", call. = FALSE)
  native_args$seed <- .semantica_normalize_generation_seed(native_args$seed)
  native_args$max_total_iter <- .semantica_assert_positive_integer(
    native_args$max_total_iter, "max_total_iter")
  native_args$max_esem_fits <- .semantica_assert_positive_integer(
    native_args$max_esem_fits, "max_esem_fits")
  if (!is.null(redundancy) && (!inherits(redundancy, "semantica_redundancy_policy") ||
      !identical(redundancy$automatic, FALSE)))
    stop("Use a declared redundancy policy with automatic exclusions disabled.",
         call. = FALSE)
  quality <- semantica_quality_config(facet_constraint_mode = "presence",
    facet_min_per_facet = 1L, content_alignment_mode = "diagnostic",
    psychometric_guard_action = "report_only", redundancy = redundancy)
  .redesign_seal(list(schema = 1L, options = native_args, quality = quality),
                 "semantica_selection_policy")
}

.redesign_prepare <- function(pool, vectors, encoded_texts, references,
                              model, revision, preprocessing_id) {
  .redesign_verify(pool, "semantica_candidate_pool")
  if (pool$readiness != "ready" ||
      !all(vapply(list(model, revision, preprocessing_id), .redesign_text,
                  logical(1L), n = 1L)))
    stop("A ready content pool and identified encoder configuration are required.", call. = FALSE)
  items <- pool$candidates[match(pool$eligible_ids, pool$candidates$item_id), , drop = FALSE]
  if (!is.matrix(vectors) || !setequal(rownames(vectors), items$item_id) ||
      !.redesign_text(encoded_texts, nrow(items)) || anyDuplicated(names(encoded_texts)) ||
      !setequal(names(encoded_texts), items$item_id) ||
      !identical(unname(enc2utf8(encoded_texts[items$item_id])), items$item_text))
    stop("Recorded vector IDs and wording must match the eligible items.", call. = FALSE)
  inputs <- semantica_prepare_inputs(items, vectors, pool$spec$factors, references,
    provenance = list(model = model, revision = revision, origin = pool$id))
  .redesign_seal(list(schema = 1L, pool_id = pool$id,
                      preprocessing_id = preprocessing_id, inputs = inputs),
                 "semantica_recorded_representation")
}

.redesign_quota_witness <- function(pool, counts) {
  factors <- pool$spec$factors
  if (!is.numeric(counts) || anyDuplicated(names(counts)) ||
      !setequal(names(counts), names(factors)) ||
      any(!is.finite(counts) | counts < 1 | counts > .Machine$integer.max |
          counts != trunc(counts)))
    stop("Supply one positive integer quota per factor.", call. = FALSE)
  counts <- stats::setNames(as.integer(counts[names(factors)]), names(factors))
  x <- pool$candidates[match(pool$eligible_ids, pool$candidates$item_id), ]
  eligible <- split(x$item_id, factor(x$factor, levels = names(factors)))
  facet <- stats::setNames(x$Facet, x$item_id)
  fit <- .semantica_joint_pool_selection(eligible, counts,
    item_facet_lookup = facet, facets_by_factor = lapply(factors, function(f) names(f$facets)),
    mode = "presence")
  fit$counts <- counts
  fit
}

.redesign_seal_selection <- function(payload) {
  # Telemetry describes the individual run. The checksum covers it, along
  # with the selection ID and all other stored fields.
  identity <- payload
  identity$telemetry <- NULL
  payload$id <- .semantica_object_md5(identity, version = 2L)
  payload$checksum <- .semantica_object_md5(payload, version = 2L)
  structure(payload, class = c("semantica_selection_artifact", "list"))
}

.redesign_verify_selection <- function(x) {
  type <- "semantica_selection_artifact"
  schema <- if (is.list(x) && inherits(x, type)) x$schema else NULL
  if (identical(schema, 1L)) return(.redesign_verify(x, type))
  if (!identical(schema, 2L))
    stop("Unsupported artifact type or schema.", call. = FALSE)
  payload <- unclass(x)
  payload[c("id", "checksum")] <- NULL
  expected <- .redesign_seal_selection(payload)
  if (!identical(expected$id, x$id) || !identical(expected$checksum, x$checksum))
    stop("Artifact changed after construction.", call. = FALSE)
  invisible(x)
}

.redesign_select <- function(pool, counts, representation = NULL, decision = NULL,
                             policy = NULL) {
  .redesign_verify(pool, "semantica_candidate_pool")
  disposition <- function(status, witness = character(), reason = NULL, result = NULL) {
    raw <- if (is.null(result)) NULL else result$advanced
    .redesign_seal_selection(list(schema = 2L, status = status, pool_id = pool$id,
      content = pool$readiness, counts = counts, representation_id = representation$id,
      policy_id = policy$id, decision = decision, quota_witness = witness,
      selected_ids = raw$best_items %||% character(),
      factors = raw$factor_assignment,
      archive = raw$optimization$elite_archive_items,
      telemetry = raw$optimization$evaluation_telemetry,
      proxy = if (is.null(raw)) "unavailable" else semantica_pfa_gate(raw$pfa_diagnostics),
      response_status = "unavailable", reason = reason))
  }
  if (pool$readiness != "ready") return(disposition("content_incomplete"))
  witness <- .redesign_quota_witness(pool, counts)
  counts <- witness$counts
  factors <- pool$spec$factors
  if (!isTRUE(witness$feasible)) return(disposition("content_constraints_infeasible"))
  if (is.null(representation)) return(disposition("representation_unavailable", witness = witness$items))

  .redesign_verify(representation, "semantica_recorded_representation")
  if (!identical(representation$pool_id, pool$id))
    stop("Representation belongs to a different pool.", call. = FALSE)
  if (is.null(decision)) return(disposition("representation_unreviewed", witness = witness$items))
  .redesign_verify(policy, "semantica_selection_policy")
  if (!is.list(decision) || !identical(decision$representation_id, representation$id) ||
      !identical(decision$policy_id, policy$id) ||
      !is.numeric(decision$counts) || anyDuplicated(names(decision$counts)) ||
      !setequal(names(decision$counts), names(counts)) ||
      !isTRUE(all(decision$counts[names(counts)] == counts)) ||
      !.redesign_text(decision$status, 1L) ||
      !.redesign_text(decision$protocol_id, 1L) ||
      !.redesign_text(decision$evidence_id, 1L) ||
      !identical(decision$scope, "native_proxy_selection") ||
      !isTRUE(decision$status %in% c("qualified", "limited", "unqualified")))
    stop("Supply a scoped qualification decision for this representation.", call. = FALSE)
  if (decision$status != "qualified")
    return(disposition("representation_deferred", witness = witness$items))

  inputs <- representation$inputs
  args <- c(list(scale_name = "Indicator pool", scale_description = pool$spec$population,
    factors = factors, prepared_inputs = inputs, compute = inputs$compute,
    item_counts = semantica_item_count_config(selected = counts),
    quality = policy$quality, checkpoint_dir = NULL, verbose = FALSE), policy$options)
  result <- tryCatch(do.call(semantica_run_custom, args),
    semantica_error_constraint_budget = identity,
    semantica_error_preaco_infeasible = identity)
  status <- if (inherits(result, "semantica_error_constraint_budget")) "feasibility_unknown" else
    if (inherits(result, "semantica_error_preaco_infeasible")) "native_infeasible" else "candidate_returned"
  if (inherits(result, "error"))
    return(disposition(status, witness = witness$items, reason = conditionMessage(result)))

  selected <- result$advanced$best_items
  if (length(selected) != sum(counts) || anyDuplicated(selected) ||
      !all(selected %in% pool$eligible_ids))
    stop("Native selection returned an inconsistent form.", call. = FALSE)
  disposition(status, witness = witness$items, result = result)
}

.redesign_assess_response <- function(selection, pool, correlation, observed_texts,
                                     reference_id, min_alpha, max_htmt) {
  .redesign_verify_selection(selection)
  .redesign_verify(pool, "semantica_candidate_pool")
  ids <- selection$selected_ids
  items <- pool$candidates[match(ids, pool$candidates$item_id), , drop = FALSE]
  if (selection$status != "candidate_returned" || !identical(selection$pool_id, pool$id) ||
      !.redesign_text(reference_id, 1L) || !is.character(observed_texts) ||
      anyDuplicated(names(observed_texts)) || !all(ids %in% names(observed_texts)) ||
      !identical(unname(enc2utf8(observed_texts[ids])), items$item_text))
    stop("Response evidence must match the selected IDs and wording.", call. = FALSE)
  observed <- semantica_assess_form_adequacy(
    correlation = correlation, factor_assignment = stats::setNames(items$factor, ids),
    structure_disposition = selection$proxy, min_alpha = min_alpha, max_htmt = max_htmt)
  list(selection_id = selection$id, reference_id = reference_id, observed = observed)
}
