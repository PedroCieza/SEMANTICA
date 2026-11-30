# Independent full-pipeline experiment. One planned unit, one fresh-pool call.
# Run from the package root. Default: original 22 conditions, 2,200 planned units.
# Existing explicit condition tables remain supported. Default is still dry run.
# See hexaco-simulation-review.md before executing.
# Reuse the neutral scientific configuration; no dependency on public launchers.
source("examples/hexaco-continuous-outcomes.R", local = TRUE, encoding = "UTF-8")
source("examples/hexaco-execution-specification.R", local = TRUE, encoding = "UTF-8")
hexaco_runner_definitions <- function() {
  env <- new.env(parent = globalenv())
  sys.source("examples/hexaco-simulation-config.R", envir = env)
  env
}

# One authoritative table: preserve the original W01-W22 identities and weights.
hexaco_original_conditions <- function() {
  hexaco_runner_definitions()$weight_configurations()[
    c("condition_id", "esem_weight", "pfa_weight")]
}

hexaco_weight_table <- function(esem_levels = NULL, pfa_levels = NULL) {
  if (is.null(esem_levels) && is.null(pfa_levels)) return(hexaco_original_conditions())
  stopifnot(length(esem_levels) >= 1L, length(pfa_levels) >= 1L,
    is.numeric(esem_levels), is.numeric(pfa_levels),
    all(is.finite(esem_levels)), all(is.finite(pfa_levels)),
    !anyDuplicated(esem_levels), !anyDuplicated(pfa_levels),
    all(esem_levels >= 0 & esem_levels <= 1), all(pfa_levels >= 0 & pfa_levels <= 1))
  x <- expand.grid(esem_weight = esem_levels, pfa_weight = pfa_levels)
  x$condition_id <- sprintf("C%02d", seq_len(nrow(x)))
  x[c("condition_id", "esem_weight", "pfa_weight")]
}

hexaco_runner_plan <- function(conditions = hexaco_original_conditions(), seed = 20261012L) {
  required <- c("condition_id", "esem_weight", "pfa_weight")
  stopifnot(is.data.frame(conditions), nrow(conditions) >= 2L,
    all(required %in% names(conditions)), is.character(conditions$condition_id),
    !anyNA(conditions$condition_id), !anyDuplicated(conditions$condition_id),
    all(grepl("^[A-Za-z0-9_-]+$", conditions$condition_id)),
    is.numeric(conditions$esem_weight), is.numeric(conditions$pfa_weight),
    length(seed) == 1L, is.finite(seed), seed == as.integer(seed),
    seed > 0, seed < .Machine$integer.max - 100 * nrow(conditions))
  for (k in required[-1L]) {
    values <- conditions[[k]]
    if (any(!is.na(values) & (!is.finite(values) | values < 0 | values > 1))) {
      stop(k, " must be NA (unresolved) or a finite weight in [0, 1].")
    }
  }
  if (anyDuplicated(conditions$condition_id)) stop("Repeated condition IDs.")
  resolved <- stats::complete.cases(conditions[required[-1L]])
  if (anyDuplicated(conditions[resolved, required[-1L]])) stop("Repeated weight pairs.")
  n_conditions <- nrow(conditions)
  rows <- conditions[rep(seq_len(n_conditions), 100L), required]
  rows$replication <- rep(seq_len(100L), each = n_conditions)
  rows$run_id <- sprintf("%s_R%03d", rows$condition_id, rows$replication)
  rows$seed <- as.integer(seed + seq_len(nrow(rows)))
  defs <- hexaco_runner_definitions()
  rows <- defs$shuffle_blocks(rows, seed)
  rows$nominal_esem <- rows$esem_weight
  rows$nominal_pfa <- (1 - rows$esem_weight) * rows$pfa_weight
  rows$nominal_semantic <- (1 - rows$esem_weight) * (1 - rows$pfa_weight)
  rows
}

hexaco_runner_atomic <- function(path, writer) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(tmpdir = dirname(path)); backup <- paste0(path, ".bak")
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  writer(tmp)
  if (file.exists(path)) {
    if (file.exists(backup)) unlink(backup)
    if (!file.rename(path, backup)) stop("Cannot back up ", path)
  }
  if (!file.rename(tmp, path)) stop("Cannot save ", path, "; prior version is in .bak.")
  if (file.exists(backup)) unlink(backup)
  invisible(path)
}
hexaco_runner_save <- function(x, path) {
  hexaco_runner_atomic(path, function(p) saveRDS(x, p, version = 3L))
}
hexaco_runner_read <- function(path) {
  if (!file.exists(path) && file.exists(paste0(path, ".bak"))) path <- paste0(path, ".bak")
  if (!file.exists(path)) return(NULL)
  readRDS(path) # Corruption must never silently authorize another generated pool.
}
hexaco_runner_csv <- function(x, path) {
  hexaco_runner_atomic(path, function(p) utils::write.csv(x, p, row.names = FALSE, na = ""))
}

hexaco_runner_conditions <- function(conditions, output_dir) {
  if (!is.null(conditions)) return(conditions)
  table_path <- file.path(output_dir, "design", "conditions.csv")
  if (!file.exists(table_path)) return(hexaco_original_conditions())
  saved <- utils::read.csv(table_path, stringsAsFactors = FALSE,
    colClasses = c(condition_id = "character", esem_weight = "numeric", pfa_weight = "numeric"))
  frozen_path <- file.path(output_dir, "design", "specification.rds")
  frozen <- hexaco_runner_read(frozen_path)
  exact_path <- file.path(output_dir, "design", "conditions.rds")
  canonical <- hexaco_runner_read(exact_path)
  if (!is.null(frozen$plan)) {
    canonical <- frozen$plan[order(frozen$plan$seed), c("condition_id", "esem_weight", "pfa_weight")]
    canonical <- canonical[!duplicated(canonical$condition_id), ]
    rownames(canonical) <- NULL
  }
  if (is.null(canonical)) canonical <- hexaco_original_conditions()
  # write.csv() encodes numbers at 15 significant digits. Recover exact stored
  # weights only if the CSV still matches them or their precise CSV roundtrip.
  matches <- identical(names(saved), names(canonical)) &&
    identical(saved$condition_id, canonical$condition_id)
  if (matches) {
    for (k in c("esem_weight", "pfa_weight")) {
      a <- saved[[k]]; b <- canonical[[k]]
      matches <- matches && identical(is.na(a), is.na(b)) &&
        all(a[!is.na(a)] == b[!is.na(b)] |
          a[!is.na(a)] == as.numeric(sprintf("%.15g", b[!is.na(b)])))
    }
    if (matches) return(canonical)
  }
  # Upgrade only the exact untouched scaffold created by the previous runner.
  # Filled/custom/frozen tables and existing run artifacts must remain intact.
  untouched <- identical(names(saved), c("condition_id", "esem_weight", "pfa_weight")) &&
    nrow(saved) == 18L && identical(saved$condition_id, sprintf("C%02d", seq_len(18L))) &&
    all(is.na(saved$esem_weight)) && all(is.na(saved$pfa_weight))
  has_records <- length(list.files(file.path(output_dir, "runs"), recursive = TRUE,
    all.files = TRUE, no.. = TRUE)) > 0L
  if (!untouched || file.exists(frozen_path) || file.exists(paste0(frozen_path, ".bak")) || has_records) {
    return(saved)
  }
  if (dir.exists(file.path(output_dir, ".running"))) stop("Study locked; cannot upgrade its condition template.")
  backup_path <- file.path(output_dir, "design", "legacy_18_condition_template.rds")
  if (!file.exists(backup_path)) {
    preview_path <- file.path(output_dir, "design", "schedule_preview.csv")
    hexaco_runner_save(list(conditions = saved,
      schedule_preview = if (file.exists(preview_path)) readLines(preview_path, warn = FALSE) else NULL),
      backup_path)
  }
  cat("Untouched 18-condition template archived; using the original 22 conditions.\n")
  hexaco_original_conditions()
}

hexaco_runner_spec_compatible <- function(old, current) {
  if (identical(old, current)) return(TRUE)
  runner <- "examples/hexaco-simulation-runner.R"
  # Audited predecessors changed condition orchestration or result reporting.
  # All scientific arguments, weights, seeds, other sources and policies stay frozen.
  predecessor <- c("659db0604b1aaf5bc3caece873a9e2db",
    "8e7c2a37d73f1fcd6330a14306138897")
  if (is.null(old$sources) || !runner %in% names(old$sources) ||
      !runner %in% names(current$sources) ||
      !unname(old$sources[runner]) %in% predecessor) return(FALSE)
  old$sources[runner] <- current$sources[runner]
  identical(old, current)
}

# Explicit development alternatives use the package's public constructors.
# The resolved arguments are frozen; defaults and condition weights stay intact.
hexaco_runner_configure <- function(common, pipeline_configs = list()) {
  constructors <- c(compute = "semantica_compute_config",
    generation = "semantica_generation_config", quality = "semantica_quality_config",
    esem = "semantica_esem_config", fit_calibration = "semantica_fit_calibration_config",
    diagnostics = "semantica_diagnostics_config")
  if (!is.list(pipeline_configs) || (length(pipeline_configs) &&
      (is.null(names(pipeline_configs)) || anyNA(names(pipeline_configs)) ||
       anyDuplicated(names(pipeline_configs)) ||
       any(!names(pipeline_configs) %in% names(constructors))))) {
    stop("pipeline_configs must be a named list of supported configuration sections, including diagnostics.")
  }
  protected <- list(esem = c("esem_weight", "run_esem_during_search"),
    generation = c("pool_topup", "pool_topup_max_rounds"),
    quality = "final_structure_repair_candidates_per_factor")
  for (section in names(pipeline_configs)) {
    overrides <- pipeline_configs[[section]]
    if (!is.list(overrides) || (length(overrides) &&
        (is.null(names(overrides)) || anyNA(names(overrides)) ||
         any(!nzchar(names(overrides))) || anyDuplicated(names(overrides))))) {
      stop(section, " overrides must be a named list.")
    }
    constructor <- getExportedValue("SEMANTICA", constructors[[section]])
    if (any(!names(overrides) %in% names(formals(constructor)))) stop("Unknown ", section, " option.")
    if (any(names(overrides) %in% protected[[section]])) {
      stop("Protected ", section, " option: preserve condition weights, fixed-pool policy, and runner-managed repair candidate count.")
    }
    values <- as.list(common[[section]])
    values <- values[intersect(names(values), names(formals(constructor)))]
    # Replace complete fields, including structured rotation arguments and NULL.
    for (field in names(overrides)) values[field] <- overrides[field]
    common[[section]] <- do.call(constructor, values)
  }
  common
}

# Separate unavailable evidence from numerical guard penalty placeholders.
hexaco_runner_category <- function(status, error = NULL) {
  if (status %in% c("pending", "running")) return("unfinished")
  if (status == "interrupted") return("administrative_interruption")
  if (status == "accepted") return("accepted")
  if (status == "completed") return("completed_form")
  if (status == "pool_unavailable") return("pool_unavailable")
  if (status == "rejected_structure" && "semantica_error_uncalibrated_esem_final_constraint" %in% error$class) {
    return("calibration_unavailable")
  }
  if (status %in% c("rejected_output", "rejected_structure")) return("structural_rejection")
  if (status == "timed_out") return("time_budget_exhausted")
  if (status == "integrity_error") return("integrity_error")
  classes <- error$class
  message <- if (length(error$message) == 1L) error$message else ""
  if (grepl("missing value where TRUE/FALSE needed|valor ausente donde TRUE/FALSE es necesario",
      message, ignore.case = TRUE)) return("software_error")
  if (any(classes %in% c("semantica_error_integrity", "semantica_error_input",
      "semantica_error_config", "semantica_error_backend_capability"))) return("configuration_or_integrity_error")
  if ("semantica_error_preaco_infeasible" %in% classes) return("pool_infeasibility")
  if ("semantica_error_generation_incomplete" %in% classes) return("generation_incomplete")
  # Exact native shortage message: a bounded generation attempt can legitimately
  # fail to supply its target. This does not identify why the provider/parser failed.
  if (grepl("^Facet '.+' in dimension '.+': generated only [0-9]+/[0-9]+ usable items after [0-9]+ attempt\\(s\\)\\.",
      message)) return("generation_incomplete")
  if (any(grepl("^httr2_|^curl_error|^semantica_error_(provider|backend|reasoning_budget)$", classes))) {
    return("provider_error")
  }
  "unresolved_error"
}

# Check the returned contract independently of the package's acceptance flag.
# This is metadata/threshold arithmetic, not another fitting or selection pass.
hexaco_runner_acceptance <- function(result, blueprint, quality) {
  a <- result$advanced; factors <- names(blueprint)
  evidence <- hexaco_runner_evidence(result, factors)
  report_only <- identical(quality$psychometric_guard_action, "report_only")
  issues <- character()
  if (!inherits(result, "semantica_run_result") || is.null(a)) issues <- c(issues, "missing_complete_result")
  if (!isTRUE(evidence$selected_counts_valid)) issues <- c(issues, "invalid_selected_item_counts")
  if (is.na(evidence$final_esem_admissible)) issues <- c(issues, "missing_esem_admissibility")
  if (!report_only && is.na(evidence$structural_guard_passed)) issues <- c(issues, "missing_structural_guard")
  if (report_only && !identical(a$structural_guard$action, "report_only"))
    issues <- c(issues, "unexpected_guard_policy")
  if (report_only && (isTRUE(a$structural_guard$selection_active) ||
      isTRUE(a$optimization$final_structure_repair$attempted)))
    issues <- c(issues, "unexpected_reference_based_selection")
  if (!identical(a$objective_context$final_esem_admissible, a$optimization$esem_result$admissible)) {
    issues <- c(issues, "inconsistent_final_admissibility_flags")
  }
  if (isTRUE(evidence$final_esem_admissible) && !isTRUE(evidence$final_esem_converged)) {
    issues <- c(issues, "admissible_fit_without_convergence")
  }
  pool <- a$generation$items_tbl_raw
  facets_ok <- NA
  if (is.data.frame(pool) && all(c("ID", "Dimension", "Facet") %in% names(pool))) {
    selected <- pool[match(a$best_items, pool$ID), , drop = FALSE]
    facets_ok <- isTRUE(evidence$selected_counts_valid) && !anyNA(selected$ID) &&
      all(selected$Dimension == unname(a$factor_assignment[a$best_items])) &&
      all(vapply(factors, function(f) {
        facets <- names(blueprint[[f]]$facets)
        observed <- selected$Facet[selected$Dimension == f]
        !anyNA(observed) && all(observed %in% facets) &&
          all(table(factor(observed, levels = facets)) >= quality$facet_min_per_facet)
      }, logical(1L)))
    if (nrow(pool) != 240L || anyNA(pool$ID) || anyDuplicated(pool$ID) ||
        anyNA(pool$Dimension) || !all(pool$Dimension %in% factors) ||
        !all(table(factor(pool$Dimension, levels = factors)) == 40L)) {
      issues <- c(issues, "invalid_generated_pool_counts")
    }
    if (!all(vapply(factors, function(f) {
      observed <- pool$Facet[pool$Dimension == f]
      facets <- names(blueprint[[f]]$facets)
      !anyNA(observed) && all(observed %in% facets) &&
        all(table(factor(observed, levels = facets)) == 10L)
    }, logical(1L)))) issues <- c(issues, "invalid_generated_facet_counts")
  } else issues <- c(issues, "missing_generated_pool_metadata")
  if (quality$facet_constraint_mode %in% c("presence", "balanced") && !isTRUE(facets_ok)) {
    issues <- c(issues, "selected_facet_constraint_violated")
  }
  d <- a$structural_guard$diagnostics$criteria
  required <- c("criterion", "value", "threshold", "direction", "passed", "constraint_active")
  if (!report_only && isTRUE(evidence$final_esem_admissible)) {
    if (!is.data.frame(d) || !all(required %in% names(d)) || anyDuplicated(d$criterion) ||
        !all(c("loading_quality", "ave", "min_primary_loading", "primary_ge_50") %in% d$criterion)) {
      issues <- c(issues, "incomplete_guard_criteria")
    } else {
      active <- which(!is.na(d$constraint_active) & d$constraint_active)
      observed <- vapply(active, function(i) {
        if (!is.finite(d$value[i]) || is.na(d$threshold[i])) return(FALSE)
        switch(d$direction[i], ">=" = d$value[i] >= d$threshold[i],
          "<=" = d$value[i] <= d$threshold[i], "==" = d$value[i] == d$threshold[i], FALSE)
      }, logical(1L))
      if (!length(active) || anyNA(d$constraint_active) || anyNA(d$passed[active]) ||
          any(!d$direction[active] %in% c(">=", "<=", "==")) ||
          !identical(unname(d$passed[active]), observed) ||
          !identical(evidence$structural_guard_passed, all(observed))) {
        issues <- c(issues, "guard_arithmetic_inconsistent")
      }
      expected <- c(ave = quality$psychometric_guard_min_ave,
        min_primary_loading = quality$psychometric_guard_min_loading,
        primary_ge_50 = quality$psychometric_guard_min_primary_ge_50)
      for (k in names(expected)) {
        i <- match(k, d$criterion)
        if (!isTRUE(d$threshold[i] == expected[[k]])) issues <- c(issues, paste0("changed_threshold:", k))
      }
      fit <- a$optimization$esem_result
      measured <- list(loading_quality = fit$loading_quality, ave = fit$ave,
        min_primary_loading = fit$structure_diagnostics$min_primary_loading,
        primary_ge_50 = fit$structure_diagnostics$primary_ge_50)
      for (k in names(measured)) {
        value <- measured[[k]]
        if (length(value) != 1L || !is.numeric(value) || !is.finite(value) ||
            !isTRUE(all.equal(as.numeric(value), d$value[match(k, d$criterion)],
              tolerance = 1e-10, check.attributes = FALSE))) {
          issues <- c(issues, paste0("guard_value_disagrees_with_fit:", k))
        }
      }
    }
  }
  list(completed = !length(issues), report_only = report_only,
    accepted = !length(issues) && isTRUE(evidence$final_esem_converged) &&
    isTRUE(evidence$final_esem_admissible) && isTRUE(evidence$structural_guard_passed),
    integrity_issues = unique(issues), facets_valid = facets_ok)
}

# Stage facts are separate from unavailable quality measurements.
hexaco_runner_stage_evidence <- function(native, error, status, category, esem_weight, pfa_weight,
    generated_n = NA_integer_) {
  opt <- native$optimization
  calibration <- opt$dfi_calibration_path
  if (is.null(calibration)) calibration <- error$dfi_calibration_path
  pending <- status %in% c("pending", "running")
  before_search <- category %in% c("generation_incomplete", "pool_infeasibility", "calibration_unavailable")
  before_bootstrap <- category %in% c("generation_incomplete", "pool_infeasibility")
  absent <- if (pending) "not_started" else if (before_search) "not_reached" else "unverified"
  requested <- is.finite(esem_weight) && esem_weight > 0
  count <- function(x) if (is.numeric(x) && length(x) == 1L && is.finite(x)) x else NA_real_
  bootstrap <- calibration$bootstrap_esem
  continuous <- identical(calibration$search_calibration_role, "not_required_continuous_utility") ||
    isTRUE(SEMANTICA:::.semantica_continuous_score_mode(opt$model_info$semantic_esem_score_mode))
  bootstrap_state <- if (continuous) "not_required_continuous_utility" else
    if (!requested || identical(bootstrap, "not_requested")) "not_requested" else
    if (any(bootstrap %in% c("usable", "reused_shared_calibration"))) "completed_usable" else
      if (identical(bootstrap, "failed")) "attempted_failed" else absent
  calibration_state <- if (continuous) "not_required_continuous_utility" else
    if (!requested || identical(bootstrap, "not_requested")) "not_requested" else
    if (any(calibration$active_stage %in% c("semantic_approx", "semantic_roc", "esem_parametric"))) "completed_usable" else
      if (any(grepl("^failed|^degenerate$|^unusable$",
          unlist(calibration[c("semantic_approx", "semantic_roc", "esem_parametric")])))) "attempted_failed" else
        if (before_bootstrap || identical(bootstrap_state, "attempted_failed")) "not_reached" else absent
  iterations <- count(opt$total_iterations)
  main <- if (is.finite(iterations) && iterations > 0) "completed" else
    if (is.finite(iterations) || before_search) "not_reached" else absent
  search_state <- function(requested, attempts, successes) {
    if (!requested) return("not_requested")
    attempts <- count(attempts); successes <- count(successes)
    if (is.finite(attempts) && attempts > 0) {
      if (!is.finite(successes)) "attempted" else if (successes > 0) "completed_usable" else "attempted_failed"
    } else if (is.finite(attempts) || before_search) "not_reached" else absent
  }
  list(generation_state = if (!is.null(native) || isTRUE(generated_n == 240L)) "completed" else
      if (identical(category, "generation_incomplete")) "attempted_failed" else
        if (pending) "not_started" else "unverified",
    bootstrap_state = bootstrap_state, calibration_state = calibration_state,
    main_search_state = main,
    esem_search_state = search_state(requested, opt$evaluation_telemetry$esem_fits_started,
      opt$evaluation_telemetry$esem_fits_admissible),
    pfa_search_state = search_state(is.finite(pfa_weight) && pfa_weight > 0,
      opt$pfa_search_attempts, opt$pfa_search_successes),
    final_structure_state = if (!is.null(opt$esem_result)) {
      if (isTRUE(opt$esem_result$admissible)) "completed_usable" else "attempted_failed"
    } else absent)
}

hexaco_runner_evidence <- function(result, factors = names(hexaco_runner_definitions()$hexaco)) {
  scalar <- function(x, default = NA) if (is.atomic(x) && length(x) == 1L) unname(x) else default
  native <- result$advanced; opt <- native$optimization
  fit <- opt$esem_result
  assessment <- opt$esem_admissibility
  if (is.null(assessment)) assessment <- fit$admissibility
  admissible <- scalar(native$objective_context$final_esem_admissible,
    scalar(opt$esem_admissible, scalar(fit$admissible)))
  converged <- scalar(fit$converged, scalar(assessment$details$converged))
  reasons <- unique(as.character(assessment$reasons))
  items <- native$best_items
  assignments <- native$factor_assignment[items]
  counts_ok <- !is.null(native) && length(items) == 24L && !anyDuplicated(items) &&
    length(assignments) == 24L && !anyNA(assignments) && all(assignments %in% factors) &&
    all(table(factor(assignments, levels = factors)) == 4L)
  guard <- scalar(native$structural_guard$passed)
  report_only <- identical(native$structural_guard$action, "report_only")
  failure_type <- if (is.null(native)) "unavailable" else if (!counts_ok) {
    "invalid_item_counts"
  } else if (identical(admissible, FALSE)) {
    "inadmissible_final_esem"
  } else if (!report_only && identical(guard, FALSE)) {
    "structural_guard_failed"
  } else if (!isTRUE(admissible) || (!report_only && !isTRUE(guard))) "incomplete_acceptance_evidence" else "none"
  if (!counts_ok && !is.null(native)) reasons <- c(reasons, "requires_24_unique_items_and_four_per_factor")
  if (!report_only && identical(guard, FALSE)) {
    criteria <- native$structural_guard$diagnostics$criteria
    if (!is.null(criteria)) reasons <- c(reasons, paste0("guard:",
      criteria$criterion[!is.na(criteria$passed) & !criteria$passed & criteria$constraint_active]))
  }
  generation <- native$generation$generation_provenance
  list(final_esem_converged = converged, final_esem_admissible = admissible,
    structural_guard_passed = guard, selected_counts_valid = counts_ok,
    failure_type = failure_type, failure_reasons = paste(unique(reasons), collapse = "|"),
    min_residual_variance = scalar(assessment$details$min_residual_variance, NA_real_),
    generation_seed_controlled = scalar(generation$generation_seed_controlled),
    item_pool_fingerprint = scalar(generation$item_pool_fingerprint,
      scalar(result$provenance$item_pool_fingerprint, "")),
    search_guidance = scalar(native$objective_context$search_guidance_status, ""),
    repair_attempted = scalar(opt$final_structure_repair$attempted),
    repair_reason = scalar(opt$final_structure_repair$reason, ""))
}

hexaco_runner_child <- function(root, args, destination, secrets) {
  setwd(root)
  task_locale <- attr(args, "hexaco_lc_ctype", exact = TRUE)
  if (!is.null(task_locale) && !identical(Sys.setlocale("LC_CTYPE", task_locale), task_locale))
    stop("Cannot reproduce the parent's serialization locale.")
  pkgload::load_all(root, quiet = TRUE, export_all = FALSE)
  prepared_bundle <- attr(args, "hexaco_prepared_bundle", exact = TRUE)
  defs <- new.env(parent = globalenv())
  sys.source("examples/hexaco-simulation-config.R", envir = defs)
  runner <- new.env(parent = globalenv())
  sys.source("examples/hexaco-simulation-runner.R", envir = runner)
  redact <- function(x) {
    for (secret in secrets) x <- gsub(secret, "[REDACTED]", x, fixed = TRUE)
    x
  }
  scrub <- function(x) {
    if (is.character(x)) return(redact(x))
    if (is.list(x)) {
      x[] <- lapply(x, scrub) # Keep data-frame classes and diagnostic attributes.
      return(x)
    }
    x
  }
  set.seed(args$seed, kind = "L'Ecuyer-CMRG")
  expected_environment <- attr(args, "hexaco_environment", exact = TRUE)
  start <- Sys.time(); warnings <- character(); error <- NULL; trace <- character()
  result <- tryCatch(withCallingHandlers({
    if (!is.null(expected_environment)) {
      if (!identical(Sys.setlocale("LC_COLLATE", expected_environment$collation), expected_environment$collation) ||
          !identical(runner$hexaco_execution_environment(), expected_environment))
        SEMANTICA:::.semantica_abort("Child numerical environment differs from the frozen execution specification.",
          subclass = "semantica_error_config", failure_stage = "runtime_preflight")
      runner$hexaco_verify_deployment(attr(args, "hexaco_deployment"),
        list(chat_model = args$chat_model, embed_model = args$embed_model), full = FALSE)
    }
    if (!is.null(prepared_bundle))
      args$prepared_inputs <- do.call(SEMANTICA::semantica_prepare_inputs, prepared_bundle)
    do.call(SEMANTICA::semantica_run_custom, args)
  },
    warning = function(w) {
      warnings <<- c(warnings, redact(conditionMessage(w)))
      message("Warning: ", tail(warnings, 1L)); invokeRestart("muffleWarning")
    }, error = function(e) {
      # Calling handlers run before unwinding: retain function names, never
      # frame contents, arguments, credentials or model objects.
      trace <<- redact(vapply(sys.calls(), function(call)
        paste(deparse(call[[1L]]), collapse = ""), character(1L)))
    }), error = function(e) {
      details <- SEMANTICA:::.semantica_failure_details(e)
      details$condition_class <- details$message <- NULL
      error <<- scrub(c(list(class = class(e), message = conditionMessage(e),
        call = paste(deparse(conditionCall(e)), collapse = ""), trace = trace),
        details))
      NULL
    })
  acceptance <- if (!is.null(result)) tryCatch(
    runner$hexaco_runner_acceptance(result, args$factors, args$quality),
    error = function(e) list(accepted = FALSE, facets_valid = NA,
      integrity_issues = paste0("result_contract_check_failed:", redact(conditionMessage(e))))) else NULL
  status <- if (isTRUE(acceptance$report_only) && isTRUE(acceptance$completed)) "completed" else
    if (isTRUE(acceptance$accepted)) "accepted" else if (!is.null(result)) {
    if (length(acceptance$integrity_issues)) "integrity_error" else "rejected_output"
  } else if ("semantica_error_structural_guard" %in% error$class) {
    "rejected_structure"
  } else "pipeline_error"
  if (status == "integrity_error") error <- list(class = "hexaco_error_result_contract",
    message = paste(acceptance$integrity_issues, collapse = "|"), trace = trace)
  outcome <- list(status = status, seconds = as.numeric(difftime(Sys.time(), start, units = "secs")),
    error = error, warnings = unique(warnings), result = result, acceptance = acceptance,
    outcome_category = runner$hexaco_runner_category(status, error),
    evidence = runner$hexaco_runner_evidence(result),
    session = utils::sessionInfo(), ended_utc = defs$timestamp())
  outcome$common_metrics <- runner$hexaco_continuous_metrics(result)
  if (!is.null(result)) {
    tables <- runner$hexaco_continuous_tables(result)
    saveRDS(tables, file.path(dirname(destination), "structural-outcomes.rds"), version = 3L)
    for (field in c("search_weights", "search_coverage", "search_pressure", "esem_events")) {
      if (is.data.frame(tables[[field]]) && nrow(tables[[field]]))
        runner$hexaco_runner_csv(tables[[field]], file.path(dirname(destination), paste0(field, ".csv")))
    }
  }
  # Write before returning the potentially large object through callr.
  tmp <- paste0(destination, ".tmp")
  saveRDS(outcome, tmp, version = 3L)
  if (!file.rename(tmp, destination)) stop("Cannot commit child outcome.")
  invisible(NULL)
}

# Only report stored criterion values; never refit, relax or reinterpret them.
hexaco_runner_print_rejection <- function(outcome) {
  criteria <- outcome$error$guard_failure_summary$best$criteria
  if (is.null(criteria)) criteria <- outcome$result$advanced$structural_guard$diagnostics$criteria
  required <- c("criterion", "value", "threshold", "direction", "passed", "constraint_active")
  if (is.list(criteria) && !is.data.frame(criteria) && all(required %in% names(criteria))) {
    criteria <- as.data.frame(criteria, stringsAsFactors = FALSE)
  }
  if (!is.data.frame(criteria) || !all(required %in% names(criteria))) return(invisible(NULL))
  failed <- criteria[criteria$constraint_active %in% TRUE & criteria$passed %in% FALSE, , drop = FALSE]
  if (!nrow(failed)) return(invisible(NULL))
  cat("Failed active criteria (stored raw values, not normalized search scores):\n")
  for (i in seq_len(nrow(failed))) cat(sprintf("  %s: %s; required %s %s\n",
    failed$criterion[i], format(failed$value[i], digits = 5),
    failed$direction[i], format(failed$threshold[i], digits = 5)))
  invisible(failed)
}

hexaco_runner_supervise <- function(args, directory, root, redact, seconds,
                                    child = hexaco_runner_child) {
  stopifnot(length(seconds) == 1L, is.finite(seconds), seconds > 0)
  secrets <- Filter(function(x) is.character(x) && length(x) == 1L && nzchar(x),
    args$llm[c("api_key", "embed_api_key", "hf_token", "embed_hf_token")])
  destination <- file.path(directory, "outcome.rds")
  attr(args, "hexaco_lc_ctype") <- Sys.getlocale("LC_CTYPE")
  start <- proc.time()[["elapsed"]]
  file.create(file.path(directory, "progress.log"))
  process <- callr::r_bg(child,
    args = list(root = root, args = args, destination = destination, secrets = secrets),
    stdout = "|", stderr = "|", supervise = TRUE,
    user_profile = FALSE, system_profile = FALSE, windows_hide_window = TRUE,
    env = hexaco_thread_environment())
  on.exit({
    if (process$is_alive()) { process$kill_tree(); process$wait(5000L) }
    if (process$is_alive()) stop("Child termination unconfirmed; keep the study lock.")
  }, add = TRUE)
  saveRDS(list(pid = process$get_pid()), file.path(directory, "process.rds"))
  next_report <- 60; last <- "child setup"
  stream <- function() {
    lines <- redact(c(process$read_output_lines(), process$read_error_lines()))
    if (length(lines)) {
      cat(paste0(lines, "\n"), sep = "")
      cat(paste0(lines, "\n"), sep = "", file = file.path(directory, "progress.log"), append = TRUE)
      nonempty <- lines[nzchar(trimws(lines))]
      if (length(nonempty)) last <<- tail(nonempty, 1L)
    }
  }
  timed_out <- FALSE; interrupted <- FALSE
  tryCatch({
    while (process$is_alive()) {
      elapsed <- proc.time()[["elapsed"]] - start
      if (elapsed >= seconds) {
        stream(); process$kill_tree(); process$wait(5000L); timed_out <- TRUE
        if (process$is_alive()) stop("Child termination unconfirmed; keep the study lock.")
        break
      }
      process$poll_io(500L); stream()
      if (elapsed >= next_report) {
        cat(sprintf("[progress] %.0fs | %s\n", elapsed, last)); next_report <- elapsed + 60
      }
    }
    if (!timed_out) { process$poll_io(0L); stream() }
  }, interrupt = function(e) {
    interrupted <<- TRUE
    if (process$is_alive()) { process$kill_tree(); process$wait(5000L) }
    if (process$is_alive()) stop("Child termination unconfirmed; keep the study lock.")
    stream()
  })
  # An outcome already committed at the deadline takes precedence over timeout.
  outcome <- hexaco_runner_read(destination)
  if (is.null(outcome)) {
    outcome <- list(status = if (interrupted) "interrupted" else if (timed_out) "timed_out" else "process_error",
      error = list(message = if (interrupted) "Stopped by user; child termination confirmed." else
        if (timed_out) "Declared wall-time budget exhausted." else
        "Child exited without a committed outcome; inspect progress.log."), result = NULL)
  }
  outcome$seconds <- proc.time()[["elapsed"]] - start
  outcome$outcome_category <- hexaco_runner_category(outcome$status, outcome$error)
  outcome$stop_session <- interrupted
  # Commit supervisor outcomes too: timeout/interruption survive a subsequent
  # parent interruption before record.rds is updated. A finished child wins.
  hexaco_runner_save(outcome, destination)
  outcome
}

hexaco_runner_preflight <- function(common) {
  cal <- common$fit_calibration
  if (!cal$dfi_mode %in% c("semantic_approx_dfi", "semantic_roc_dfi", "esem_parametric_dfi")) {
    return(invisible(TRUE))
  }
  reps <- if (is.null(cal$esem_reps)) max(50L, min(150L, cal$reps)) else max(20L, cal$esem_reps)
  batches <- SEMANTICA:::.semantica_dfi_adaptive_batches(
    as.list(seq_len(reps)), function(jobs, first_batch = FALSE) jobs, function(results) NULL,
    enabled = identical(cal$strategy, "adaptive"), min_reps = cal$adaptive_min_reps,
    batch_reps = cal$adaptive_batch_reps, cutoff_tol = cal$adaptive_tol,
    stable_batches = cal$adaptive_stable_batches)
  if (length(batches$results) != reps) stop("Offline DFI preflight did not preserve the requested jobs.")
  invisible(TRUE) # No model fitting, generation, embedding or experimental unit.
}

hexaco_runner_protocol <- function(spec, output_dir) {
  common <- spec$common
  text <- c("# HEXACO continuous-weight experiment: version 1", "",
    sprintf("%d conditions, 100 scheduled attempts per condition; %d total attempts.",
      length(unique(spec$plan$condition_id)), nrow(spec$plan)),
    "Each attempt calls the full native pipeline once with a fresh generated pool: 240 retained candidates -> 24 selected items.",
    "Failures are retained. No replacement pools, retry-until-success or automatic whole-attempt reruns.", "",
    "Aim: semantic item selection and structural-proxy optimization; human-correlation recovery and participant validity are outside scope.",
    paste("Protocol:", spec$science$protocol_id),
    paste("Fixed ESEM utility:", common$esem$score_mode),
    paste("Generation model:", spec$models$chat_model),
    paste("Embedding model:", spec$models$embed_model),
    paste("Model artifact identity:", if (is.null(spec$deployment)) "historical_not_recorded" else spec$deployment$identity_status),
    paste("Master schedule seed:", if (is.null(spec$master_seed)) spec$science$seed else spec$master_seed,
      "(actual per-unit seeds and order are frozen in the schedule)"),
    paste("Reference-N execution / allowance:", common$diagnostics$semantic_n_execution,
      common$diagnostics$semantic_n_max_seconds, "seconds inside the whole-unit budget"),
    paste("Language:", common$generation$language),
    paste("Content wording/coverage policy:", spec$science$content_policy_id),
    paste("Generation prompt history:", common$generation$prompt_history),
    paste("Local history duplicate policy:", common$generation$history_dedup),
    paste("Cosine adjustment:", common$compute$cosine_adjustment),
    paste("DFI mode/strategy:", common$fit_calibration$dfi_mode, common$fit_calibration$strategy),
    paste("Calibration fallback policy:", common$fit_calibration$fallback_policy),
    paste("Uncalibrated ESEM policy:", common$uncalibrated_esem_policy),
    paste("Content alignment / structural guard:", common$quality$content_alignment_mode,
      common$quality$psychometric_guard_action),
    sprintf("Report-only reference values: AVE >= %g; primary loading >= %g; fraction loading >= .50 >= %g.",
      common$quality$psychometric_guard_min_ave, common$quality$psychometric_guard_min_loading,
      common$quality$psychometric_guard_min_primary_ge_50),
    sprintf("Search budget: %d ants, patience %d, at most %d iterations and %d search ESEM fits.",
      common$ants, common$search_patience, common$max_total_iter, common$max_esem_fits),
    sprintf("Overall hard wall-time budget: %.0f seconds per attempted unit.", spec$wall_seconds),
    sprintf("Repair soft budget: %.0f seconds; at most %d evaluations.",
      common$quality$final_structure_repair_max_seconds, common$quality$final_structure_repair_max_evals), "",
    "Requested E/P/S weights are a, (1-a)b, (1-a)(1-b). Native checkpoint scheduling and admissible-fit reliability adjustment remain active.",
    "PFA retains its native objective definition. Continuous ESEM utilities do not introduce a new PFA objective.",
    "Search DFI is not required. Post-selection DFI/DDDFI is off. Final structural repair and diagnostic-bonus reranking are off.",
    "Backend generation seed control is recorded, not assumed from the R seed.", "",
    "Method completion requires the returned identity, 240-item pool and 24-item/facet contract, without an integrity error.",
    "Converged/admissible final ESEM availability is reported separately. An unavailable fit supplies no observed loading or reconstruction value.",
    "Reference attainment is diagnostic only; it cannot reject forms or enter the main completion numerator.",
    "Primary scientific outcomes are common semantic separation, loading/margin structure and matrix reconstruction, with explicit availability denominators.",
    "Content/facet coverage, redundancy, raw loading maps and factor relationships, technical yield, and total cost accompany these outcomes.",
    "Structural rejection, pool infeasibility, provider failure, software/integrity error, timeout and administrative interruption are reported separately.",
    "Administrative interruption is excluded from the observed method-success denominator; it is never silently replaced.",
    "Timeouts and operational errors stay in the method-yield denominator, but their structural quality is unknown.",
    "Software/integrity or unresolved errors require investigation before condition ranking.",
    "Final-scale metrics and best-explored guard summaries occupy different columns.",
    "Common metrics use all available returned-form measurements, including unmet psychometric references; common_*_n gives the denominator.",
    "Differently defined weighted objectives are not a common quality scale. Missing diagnostics are not zero scores.",
    "Preserve the original 100 attempts per weight condition; at N=100 a binary rate has worst-case MCSE .05, before missing follow-up.",
    "A separate offline comparison crosses explicitly chosen saved pools, weights and seeds with all three utilities; it does not add main-study replications.",
    "Hard psychometric acceptance belongs to a separately allocated smaller sensitivity study, not the main collection.",
    "The planned success fraction is collection progress until all scheduled attempts have resolved.",
    "A partial/unbalanced pilot does not establish a winning configuration.", "",
    "Planning and Monte Carlo error reporting follow Morris, White & Crowther (2019), https://doi.org/10.1002/sim.8086.",
    "The utility formulas and balanced-policy choice are explicit experimental preferences, not validated psychometric targets.")
  hexaco_runner_atomic(file.path(output_dir, "design", "protocol.md"), function(p) writeLines(text, p))
}

# Primary selection evidence can survive a later diagnostic/process timeout.
# Keep it separate from full-run completion; never replace missing scores by zero.
hexaco_runner_finalization <- function(opt, directory) {
  or <- function(x, fallback) if (is.null(x)) fallback else x
  paths <- list.files(directory, "^selected-core\\.rds$", recursive = TRUE, full.names = TRUE)
  result <- list(selected_core_count = length(paths), selected_core_preserved = FALSE,
    selected_core_checkpoint = "", selected_core_model_available = NA,
    selected_core_objective = NA_real_, selected_core_esem_score = NA_real_,
    selected_core_structure = NA_real_, selected_core_reconstruction = NA_real_,
    selected_core_read_error = "", secondary_diagnostics_status = or(opt$finalization_checkpoint$semantic_n_status, "unverified"),
    secondary_diagnostics_latest_status = "not_recorded")
  chosen <- opt$finalization_checkpoint$core
  if (is.null(chosen) && length(paths) == 1L) chosen <- paths[1L]
  if (is.null(chosen) || !file.exists(chosen)) return(result)
  tryCatch({
    core <- SEMANTICA::semantica_read_checkpoint(chosen)
    number <- function(x) if (is.numeric(x) && length(x) == 1L && is.finite(x)) as.numeric(x) else NA_real_
    result$selected_core_preserved <- identical(core$state, "selection_complete")
    result$selected_core_checkpoint <- chosen; result$selected_core_model_available <- isTRUE(core$model_available)
    result$selected_core_objective <- number(core$objective)
    result$selected_core_esem_score <- number(core$scored$score)
    result$selected_core_structure <- number(core$scored$continuous_utility$components["structure"])
    result$selected_core_reconstruction <- number(core$scored$continuous_utility$components["reconstruction"])
    records <- list.files(dirname(chosen), "^(outcome|semantic-n-inline-result)\\.rds$", recursive = TRUE, full.names = TRUE)
    if (length(records)) {
      latest <- records[which.max(file.info(records)$mtime)]
      value <- SEMANTICA::semantica_read_checkpoint(latest)
      result$secondary_diagnostics_latest_status <- or(value$status, or(value$value$status, "unavailable"))
    } else if (file.exists(file.path(dirname(chosen), "semantic-n-request.rds"))) result$secondary_diagnostics_latest_status <- "request_saved"
    result
  }, error = function(e) { result$selected_core_read_error <- conditionMessage(e); result })
}

hexaco_runner_summary <- function(plan, output_dir) {
  defs <- hexaco_runner_definitions(); scalar <- defs$scalar
  frozen <- hexaco_runner_read(file.path(output_dir, "design", "specification.rds"))
  report_only <- identical(frozen$common$quality$psychometric_guard_action, "report_only")
  rows <- lapply(seq_len(nrow(plan)), function(i) {
    x <- plan[i, ]; record <- hexaco_runner_read(file.path(output_dir, "runs", x$run_id, "record.rds"))
    native <- record$outcome$result$advanced
    evidence <- hexaco_runner_evidence(record$outcome$result, factors = names(defs$hexaco))
    failure <- record$outcome$error$guard_failure_summary$best$criteria
    criteria <- native$structural_guard$diagnostics$criteria
    guard <- function(name) scalar(criteria$value[criteria$criterion == name])
    best_guard <- function(name) scalar(failure$value[failure$criterion == name])
    x$status <- scalar(record$status, "pending")
    x$summary_schema_version <- 5L
    x$outcome_category <- hexaco_runner_category(x$status, record$outcome$error)
    x$metrics_context <- if (!is.null(native)) "returned_scale" else if (!is.null(failure)) {
      "best_explored_guard_summary_only"
    } else "no_final_scale"
    x$seconds <- scalar(record$outcome$seconds)
    x$proxy_cfi <- scalar(native$fit_indices$cfi)
    x$proxy_rmsea <- scalar(native$fit_indices$rmsea)
    x$proxy_srmr <- scalar(native$fit_indices$srmr)
    if (!isTRUE(evidence$final_esem_admissible)) x[c("proxy_cfi", "proxy_rmsea", "proxy_srmr")] <- NA_real_
    x$semantic_score <- scalar(native$semantic_score)
    x$pfa_score <- scalar(native$pfa_score)
    x$ave <- if (!isTRUE(evidence$final_esem_admissible)) NA_real_ else
      scalar(native$fit_indices$ave, guard("ave"))
    x$min_primary_loading <- if (!isTRUE(evidence$final_esem_admissible)) NA_real_ else guard("min_primary_loading")
    x$primary_ge_50 <- if (!isTRUE(evidence$final_esem_admissible)) NA_real_ else guard("primary_ge_50")
    x$best_explored_guard_ave <- best_guard("ave")
    x$best_explored_guard_min_primary_loading <- best_guard("min_primary_loading")
    x$best_explored_guard_primary_ge_50 <- best_guard("primary_ge_50")
    calibration <- native$optimization$dfi_calibration_path
    if (is.null(calibration)) calibration <- record$outcome$error$dfi_calibration_path
    x$effective_esem_weight <- scalar(calibration$effective_esem_weight)
    weights <- native$optimization$esem_search_reliability$effective_weight
    weights <- weights[is.finite(weights)]
    x$search_esem_weight_min <- if (length(weights)) min(weights) else NA_real_
    x$search_esem_weight_max <- if (length(weights)) max(weights) else NA_real_
    x$calibration_stage <- scalar(calibration$active_stage, "")
    x$calibration_cutoff_source <- scalar(calibration$active_cutoff_source, "")
    telemetry <- calibration$telemetry
    x$calibration_requested_reps <- scalar(telemetry$requested_reps, scalar(calibration$requested_reps))
    x$calibration_completed_reps <- scalar(telemetry$completed_reps, scalar(calibration$parametric_completed_reps))
    x$calibration_successful_fits <- scalar(telemetry$successful_fits, scalar(calibration$parametric_successful_fits))
    x$calibration_failed_fits <- scalar(telemetry$failed_fits)
    x$calibration_execution_backend <- scalar(telemetry$execution_backend, "")
    x$calibration_stop_reason <- scalar(telemetry$stop_reason, "")
    x$search_esem_fits_started <- scalar(native$optimization$evaluation_telemetry$esem_fits_started)
    x$search_pfa_attempts <- scalar(native$optimization$pfa_search_attempts)
    x$bootstrap_usable <- if (is.null(calibration$bootstrap_esem) || calibration$bootstrap_esem == "not_requested") NA else
      calibration$bootstrap_esem %in% c("usable", "reused_shared_calibration")
    x$calibration_usable <- if (is.null(calibration$active_stage) ||
      identical(calibration$bootstrap_esem, "not_requested")) NA else
      calibration$active_stage %in% c("semantic_roc", "semantic_approx", "esem_parametric", "strict_cfa")
    repair <- native$optimization$final_structure_repair
    if (is.null(repair)) repair <- record$outcome$error$final_structure_repair
    x$repair_evaluated_swaps <- scalar(repair$evaluated_swaps)
    x$repair_accepted_swaps <- scalar(repair$accepted_swaps)
    x$repair_budget_seconds <- scalar(repair$max_seconds)
    x$repair_seconds <- scalar(repair$elapsed_seconds)
    x$error_call <- scalar(record$outcome$error$call, "")
    x$error_trace <- paste(record$outcome$error$trace, collapse = " -> ")
    x$error_class <- paste(record$outcome$error$class, collapse = "|")
    x$error_message <- scalar(record$outcome$error$message, "")
    x$error_stage <- scalar(record$outcome$error$failure_stage, "")
    x$error_http_status <- scalar(record$outcome$error$http_status)
    x$error_backend <- scalar(record$outcome$error$backend, "")
    x$error_protocol <- scalar(record$outcome$error$protocol, "")
    x$error_cause_class <- paste(record$outcome$error$cause$class, collapse = "|")
    x$generated_n <- NA_integer_; x$preaco_feasible <- NA
    x$checkpoint_read_error <- ""
    if (!x$status %in% c("pending", "running")) {
      checkpoint <- function(name) tryCatch(hexaco_runner_read(file.path(output_dir, "runs", x$run_id, name)),
        error = function(e) { x$checkpoint_read_error <<- paste(x$checkpoint_read_error, name, conditionMessage(e)); NULL })
      pool <- checkpoint("01_generated_pool.rds")
      pre <- checkpoint("03_preaco_diagnostics.rds")
      if (is.data.frame(pool$items_tbl)) x$generated_n <- nrow(pool$items_tbl)
      x$preaco_feasible <- scalar(pre$feasibility_gate$feasible)
      if (is.na(evidence$item_pool_fingerprint) || !nzchar(evidence$item_pool_fingerprint)) {
        evidence$item_pool_fingerprint <- scalar(pool$generation_provenance$item_pool_fingerprint, "")
        evidence$generation_seed_controlled <- scalar(pool$generation_provenance$generation_seed_controlled)
      }
    }
    stages <- hexaco_runner_stage_evidence(native, record$outcome$error, x$status,
      x$outcome_category, x$esem_weight, x$pfa_weight, x$generated_n)
    for (field in names(stages)) x[[field]] <- stages[[field]]
    finalization <- hexaco_runner_finalization(native$optimization, file.path(output_dir, "runs", x$run_id))
    for (field in names(finalization)) x[[field]] <- finalization[[field]]
    x$main_search_entered <- if (x$main_search_state == "completed") TRUE else
      if (x$main_search_state == "not_reached") FALSE else NA
    x$selected_facets_valid <- scalar(record$outcome$acceptance$facets_valid)
    x$integrity_issues <- paste(record$outcome$acceptance$integrity_issues, collapse = "|")
    common <- hexaco_stored_metrics(record$outcome)
    for (field in names(common)) x[[field]] <- common[[field]]
    for (field in names(evidence)) x[[field]] <- evidence[[field]]
    if (!x$status %in% c("rejected_output", "completed")) x$failure_type <- if (x$status == "accepted") "none" else x$status
    if (!nzchar(x$failure_reasons) && nzchar(x$error_message)) x$failure_reasons <- x$error_message
    x
  })
  runs <- do.call(rbind, rows)
  known_pool <- !is.na(runs$item_pool_fingerprint) & nzchar(runs$item_pool_fingerprint)
  repeats <- table(runs$item_pool_fingerprint[known_pool])
  runs$pool_fingerprint_repetitions <- NA_integer_
  runs$pool_fingerprint_repetitions[known_pool] <- as.integer(repeats[runs$item_pool_fingerprint[known_pool]])
  groups <- split(runs, runs$condition_id)
  conditions <- do.call(rbind, lapply(groups, function(x) {
    # Administrative interruption is missing follow-up, not method failure.
    finished <- !x$status %in% c("pending", "running", "interrupted"); n <- sum(finished)
    main <- report_only || any(x$status == "completed")
    successful_status <- if (main) "completed" else "accepted"
    k <- sum(x$status == successful_status); p <- if (n) k / n else NA_real_
    z <- stats::qnorm(.975); denom <- 1 + z^2 / max(n, 1L)
    center <- (p + z^2 / (2 * max(n, 1L))) / denom
    half <- z * sqrt(p * (1 - p) / max(n, 1L) + z^2 / (4 * max(n, 1L)^2)) / denom
    out <- data.frame(condition_id = x$condition_id[1L], planned = nrow(x),
      finished = n, accepted = sum(x$status == "accepted"), completed = sum(x$status == "completed"),
      successes = k, success_endpoint = if (main) "method_completion" else "legacy_guard_acceptance",
      pending = sum(x$status == "pending"),
      running = sum(x$status == "running"),
      administrative_interruptions = sum(x$status == "interrupted"),
      timed_out = sum(x$status == "timed_out"),
      software_or_integrity_errors = sum(x$outcome_category %in% c("software_error", "integrity_error",
        "configuration_or_integrity_error")),
      unresolved_errors = sum(x$outcome_category == "unresolved_error"),
      provider_failures = sum(x$outcome_category == "provider_error"),
      pool_infeasible_units = sum(x$outcome_category == "pool_infeasibility"),
      generation_incomplete_units = sum(x$outcome_category == "generation_incomplete"),
      calibration_unavailable_units = sum(x$outcome_category == "calibration_unavailable"),
      bootstrap_assessed_n = sum(!is.na(x$bootstrap_usable)),
      bootstrap_usable_n = sum(x$bootstrap_usable %in% TRUE),
      calibration_assessed_n = sum(!is.na(x$calibration_usable)),
      calibration_usable_n = sum(x$calibration_usable %in% TRUE),
      main_search_entered_n = sum(x$main_search_entered %in% TRUE),
      main_search_assessed_n = sum(!is.na(x$main_search_entered)),
      preaco_assessed_n = sum(!is.na(x$preaco_feasible)),
      preaco_feasible_n = sum(x$preaco_feasible %in% TRUE),
      rejected_structure = sum(x$status == "rejected_structure"),
      rejected_output = sum(x$status == "rejected_output"),
      inadmissible_final_esem = sum(x$status == "rejected_output" & x$failure_type == "inadmissible_final_esem"),
      guard_rejected_output = sum(x$status == "rejected_output" & x$failure_type == "structural_guard_failed"),
      scientific_rejections = sum(x$status %in% c("rejected_structure", "rejected_output")),
      operational_failures = sum(finished & !x$status %in% c("accepted", "completed", "rejected_structure", "rejected_output")),
      repeated_pool_units = sum(x$pool_fingerprint_repetitions > 1L, na.rm = TRUE),
      other_failures = sum(finished & !x$status %in% c("accepted", "completed", "rejected_structure")),
      success_fraction_planned = k / nrow(x), success_rate_observed = p,
      observed_denominator = n, observed_denominator_policy = "terminal_method_attempts_excluding_administrative_interruption",
      success_mcse_plugin = if (n) sqrt(p * (1 - p) / n) else NA_real_,
      success_mcse = if (n && k > 0L && k < n) sqrt(p * (1 - p) / n) else NA_real_,
      success_mcse_status = if (!n) "unavailable" else if (k == 0L || k == n)
        "boundary_estimate_use_interval" else "estimated",
      success_wilson_lower = max(0, center - half), success_wilson_upper = min(1, center + half))
    elapsed <- x$seconds[finished & is.finite(x$seconds)]
    rate <- function(value) if (all(is.na(value))) NA_real_ else mean(value, na.rm = TRUE)
    out$bootstrap_usable_rate <- rate(x$bootstrap_usable)
    out$calibration_usable_rate <- rate(x$calibration_usable)
    out$main_search_entry_rate <- rate(x$main_search_entered)
    out$preaco_feasibility_rate <- rate(x$preaco_feasible)
    out$usable_final_esem_n <- sum(x$final_esem_admissible %in% TRUE & x$final_esem_converged %in% TRUE)
    out$usable_final_esem_rate_terminal <- if (n) out$usable_final_esem_n / n else NA_real_
    out$reference_assessed_n <- sum(x$reference_state %in% c("met", "not_met"))
    out$reference_passed_n <- sum(x$reference_state == "met")
    out$reference_unavailable_n <- sum(x$reference_state == "unavailable")
    out$reference_pass_rate_assessed <- if (out$reference_assessed_n)
      out$reference_passed_n/out$reference_assessed_n else NA_real_
    out$completion_rate_observed <- if (n) out$completed / n else NA_real_
    out$runtime_n <- length(elapsed)
    out$runtime_mean_seconds <- if (length(elapsed)) mean(elapsed) else NA_real_
    out$runtime_median_seconds <- if (length(elapsed)) stats::median(elapsed) else NA_real_
    out$runtime_mcse_seconds <- if (length(elapsed) > 1L) stats::sd(elapsed) / sqrt(length(elapsed)) else NA_real_
    observed_cost <- x$seconds[!x$status %in% c("pending", "running") & is.finite(x$seconds)]
    out$runtime_all_terminal_observed_n <- length(observed_cost)
    out$runtime_all_terminal_observed_seconds <- if (length(observed_cost)) sum(observed_cost) else NA_real_
    out$runtime_terminal_unknown_n <- sum(!x$status %in% c("pending", "running") & !is.finite(x$seconds))
    observed_or_interrupted <- n + out$administrative_interruptions
    out$success_rate_with_interruption_lower <- if (observed_or_interrupted) k / observed_or_interrupted else NA_real_
    out$success_rate_with_interruption_upper <- if (observed_or_interrupted) {
      (k + out$administrative_interruptions) / observed_or_interrupted
    } else NA_real_
    for (metric in c("proxy_cfi", "proxy_rmsea", "proxy_srmr", "semantic_score", "pfa_score")) {
      values <- x[[metric]][x$status == successful_status & is.finite(x[[metric]])]
      out[[paste0(metric, "_n")]] <- length(values)
      out[[paste0(metric, "_mean")]] <- if (length(values)) mean(values) else NA_real_
      out[[paste0(metric, "_mcse")]] <- if (length(values) > 1L) stats::sd(values) / sqrt(length(values)) else NA_real_
      for (stat in c("n", "mean", "mcse")) out[[paste0(if (main) "completed_" else "accepted_", metric, "_", stat)]] <- out[[paste0(metric, "_", stat)]]
      returned <- x[[metric]][x$status %in% c("accepted", "completed", "rejected_output") & is.finite(x[[metric]])]
      out[[paste0("returned_", metric, "_n")]] <- length(returned)
      out[[paste0("returned_", metric, "_mean")]] <- if (length(returned)) mean(returned) else NA_real_
      out[[paste0("returned_", metric, "_mcse")]] <- if (length(returned) > 1L) stats::sd(returned) / sqrt(length(returned)) else NA_real_
    }
    cost_metrics <- c("search_esem_fits_started", "archive_esem_fits_started", "final_esem_fits_started",
      "search_dfi_fits_started", "search_solver_attempts_observed", "total_esem_jobs_started", "search_pfa_attempts")
    for (metric in unique(c(grep("^common_|^search_", names(x), value = TRUE), cost_metrics))) if (is.numeric(x[[metric]])) {
      values <- x[[metric]][is.finite(x[[metric]])]
      out[[paste0(metric, "_n")]] <- length(values)
      out[[paste0(metric, "_mean")]] <- if (length(values)) mean(values) else NA_real_
      out[[paste0(metric, "_mcse")]] <- if (length(values) > 1L) stats::sd(values)/sqrt(length(values)) else NA_real_
    }
    out$comparison_status <- if (out$software_or_integrity_errors || out$unresolved_errors ||
        any(x$common_metrics_status == "extraction_error")) {
      "requires_error_investigation"
    } else if (out$administrative_interruptions) "incomplete_administrative_followup" else
      if (n < nrow(x)) "partial_collection" else "planned_collection_complete"
    out
  }))
  hexaco_runner_csv(runs, file.path(output_dir, "runs.csv"))
  hexaco_runner_csv(conditions, file.path(output_dir, "conditions_summary.csv"))
  invisible(list(runs = runs, conditions = conditions))
}

# Rebuild analysis files from committed outcomes without launching or relabeling units.
summarize_hexaco_experiment <- function(output_dir) {
  spec <- hexaco_runner_read(file.path(output_dir, "design", "specification.rds"))
  if (is.null(spec$plan)) stop("No frozen experiment specification in output_dir.")
  lock <- file.path(output_dir, ".running")
  if (!dir.create(lock, showWarnings = FALSE)) stop("Study locked; wait for execution to finish before summarizing.")
  on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  hexaco_runner_summary(spec$plan, output_dir)
}

# Common binary outcome, never condition-specific optimization scores.
# Reference is explicitly chosen by the analyst; no automatic "winner" selection.
hexaco_success_comparisons <- function(conditions, reference) {
  stopifnot(length(reference) == 1L, !is.na(reference),
    reference %in% conditions$condition_id, !anyDuplicated(conditions$condition_id))
  if ("successes" %in% names(conditions)) conditions$accepted <- conditions$successes
  ref <- conditions[conditions$condition_id == reference, , drop = FALSE]
  others <- conditions[conditions$condition_id != reference, , drop = FALSE]
  ready <- all(conditions$comparison_status == "planned_collection_complete")
  out <- data.frame(condition_id = others$condition_id, reference = reference,
    accepted = others$accepted, attempts = others$finished,
    reference_accepted = ref$accepted, reference_attempts = ref$finished,
    success_difference = others$success_rate_observed - ref$success_rate_observed,
    p_value = NA_real_, p_holm = NA_real_,
    inference_status = if (ready) "exploratory_complete_collection" else "withheld_incomplete_or_unresolved_collection")
  if (ready) {
    out$p_value <- vapply(seq_len(nrow(others)), function(i) {
      tab <- rbind(c(others$accepted[i], others$finished[i] - others$accepted[i]),
        c(ref$accepted, ref$finished - ref$accepted))
      stats::fisher.test(tab, alternative = "two.sided")$p.value
    }, numeric(1L))
    out$p_holm <- stats::p.adjust(out$p_value, method = "holm")
  }
  out$endpoint <- if ("success_endpoint" %in% names(conditions)) conditions$success_endpoint[1L] else "legacy_guard_acceptance"
  if (identical(out$endpoint[1L], "method_completion")) {
    names(out)[names(out) == "accepted"] <- "completed"
    names(out)[names(out) == "reference_accepted"] <- "reference_completed"
  }
  out
}

# Simultaneous exact binomial rate bounds. The same simultaneous event yields
# conservative bounds for every rate difference; a unique leader may be unresolved.
hexaco_selection_evidence <- function(conditions, alpha = .05, practical_margin = 0) {
  if ("successes" %in% names(conditions)) conditions$accepted <- conditions$successes
  stopifnot(nrow(conditions) >= 2L, !anyDuplicated(conditions$condition_id),
    is.finite(alpha), alpha > 0, alpha < 1,
    is.finite(practical_margin), practical_margin >= 0, practical_margin <= 1)
  ready <- all(conditions$comparison_status == "planned_collection_complete") &&
    all(is.finite(conditions$accepted)) && all(is.finite(conditions$finished)) &&
    all(conditions$finished > 0) && all(conditions$accepted >= 0 & conditions$accepted <= conditions$finished)
  intervals <- data.frame(condition_id = conditions$condition_id, lower = NA_real_, upper = NA_real_,
    not_ruled_out_as_best = NA, separated_leader = NA,
    inference_status = if (ready) "complete_fixed_collection" else "withheld_incomplete_or_unresolved_collection")
  pairs <- utils::combn(seq_len(nrow(conditions)), 2L)
  differences <- data.frame(condition_a = conditions$condition_id[pairs[1,]],
    condition_b = conditions$condition_id[pairs[2,]], lower = NA_real_, upper = NA_real_)
  if (ready) {
    for (i in seq_len(nrow(conditions))) {
      ci <- stats::binom.test(conditions$accepted[i], conditions$finished[i],
        conf.level = 1 - alpha / nrow(conditions))$conf.int
      intervals$lower[i] <- ci[1]; intervals$upper[i] <- ci[2]
    }
    intervals$not_ruled_out_as_best <- intervals$upper >= max(intervals$lower) - practical_margin
    intervals$separated_leader <- vapply(seq_len(nrow(intervals)), function(i)
      intervals$lower[i] > max(intervals$upper[-i]) + practical_margin, logical(1))
    differences$lower <- intervals$lower[pairs[1,]] - intervals$upper[pairs[2,]]
    differences$upper <- intervals$upper[pairs[1,]] - intervals$lower[pairs[2,]]
  }
  list(conditions = intervals, differences = differences, alpha = alpha,
    practical_margin = practical_margin,
    method = "Bonferroni simultaneous Clopper-Pearson bounds; conservative rate-difference bounds",
    endpoint = if ("success_endpoint" %in% names(conditions)) conditions$success_endpoint[1L] else "legacy_guard_acceptance",
    scope = "Fixed completed collection; repeated interim selection and optional-stopping coverage are not established.")
}

compare_hexaco_experiment <- function(output_dir, reference) {
  spec <- hexaco_runner_read(file.path(output_dir, "design", "specification.rds"))
  if (is.null(spec$plan)) stop("No frozen experiment specification in output_dir.")
  lock <- file.path(output_dir, ".running")
  if (!dir.create(lock, showWarnings = FALSE)) stop("Study locked; wait for execution to finish before comparing.")
  on.exit(unlink(lock, recursive = TRUE), add = TRUE)
  summaries <- hexaco_runner_summary(spec$plan, output_dir)
  comparisons <- hexaco_success_comparisons(summaries$conditions, reference)
  hexaco_runner_csv(comparisons, file.path(output_dir, paste0("success_comparisons_vs_", reference, ".csv")))
  selection <- hexaco_selection_evidence(summaries$conditions)
  hexaco_runner_csv(selection$conditions, file.path(output_dir, "selection_evidence.csv"))
  hexaco_runner_csv(selection$differences, file.path(output_dir, "all_pair_rate_bounds.csv"))
  hexaco_runner_save(selection, file.path(output_dir, "selection_evidence.rds"))
  common <- hexaco_common_comparisons(summaries$runs, summaries$conditions, reference)
  hexaco_runner_csv(common, file.path(output_dir, paste0("common_outcome_comparisons_vs_", reference, ".csv")))
  attr(comparisons, "common_outcomes") <- common
  invisible(comparisons)
}

run_hexaco_experiment <- function(conditions = NULL, execute = FALSE,
    output_dir = "simulation_results/hexaco_continuous_weights_v2", blocks = 100L, max_runs = Inf,
    models = hexaco_runner_definitions()$model_config,
    science = hexaco_runner_definitions()$study_config,
    wall_seconds = 3600, session_minutes = Inf, seed = 20261012L,
    cpu_cores = 1L, pipeline_configs = list(), stop_on_unexpected_error = TRUE,
    deployment = NULL, require_model_identity = FALSE) {
  stopifnot(length(blocks) == 1L, is.finite(blocks), blocks == as.integer(blocks),
    blocks >= 1L, blocks <= 100L, length(max_runs) == 1L, max_runs > 0,
    is.infinite(max_runs) || max_runs == floor(max_runs),
    length(session_minutes) == 1L, session_minutes > 0,
    length(wall_seconds) == 1L, is.finite(wall_seconds), wall_seconds > 0,
    science$replications == 100L, science$pool_per_factor == 40L, science$selected_per_factor == 4L,
    is.numeric(cpu_cores), length(cpu_cores) == 1L, is.finite(cpu_cores),
    cpu_cores >= 1, cpu_cores <= .Machine$integer.max,
    cpu_cores == floor(cpu_cores), is.logical(stop_on_unexpected_error),
    length(stop_on_unexpected_error) == 1L, !is.na(stop_on_unexpected_error),
    is.logical(require_model_identity), length(require_model_identity) == 1L, !is.na(require_model_identity))
  table_path <- file.path(output_dir, "design", "conditions.csv")
  if (file.exists(file.path(output_dir, "design", "study_specification.rds")) ||
      file.exists(file.path(output_dir, "specification.rds")) ||
      length(list.files(file.path(output_dir, "runs"), pattern = "\\.rds$"))) {
    stop("Legacy collection detected; preserve it and use a new output_dir for the one-attempt protocol.")
  }
  conditions <- hexaco_runner_conditions(conditions, output_dir)
  plan <- hexaco_runner_plan(conditions, seed)
  unresolved <- anyNA(conditions[c("esem_weight", "pfa_weight")])
  selected <- which(plan$replication <= blocks)
  scope_text <- sprintf("Execution scope: %d block(s), %d scheduled units; at most %s new attempt(s) this invocation. Full design: %d units.",
    blocks, length(selected), if (is.infinite(max_runs)) "all unstarted selected" else as.character(max_runs), nrow(plan))
  cat(scope_text, "\n")
  if (!unresolved && anyDuplicated(conditions[c("esem_weight", "pfa_weight")])) stop("Repeated weight pairs.")
  if (execute && unresolved) stop("Fill all ", nrow(conditions), " explicit weight pairs before execution: ", table_path)
  if (!execute) {
    if (!requireNamespace("pkgload", quietly = TRUE)) stop("Install pkgload and SEMANTICA dependencies before preparing the specification.")
    pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
    prospective <- if (!unresolved) hexaco_runner_specification(plan, science, models,
      wall_seconds, cpu_cores, pipeline_configs, deployment, require_model_identity) else NULL
    frozen <- hexaco_runner_read(file.path(output_dir, "design", "specification.rds"))
    if (!is.null(frozen) && (!identical(frozen$plan, plan) ||
        !identical(frozen$science$protocol_id, science$protocol_id))) {
      stop("Dry-run table differs from the frozen experiment; use a new output_dir.")
    }
    preview_path <- file.path(output_dir, "design", "prospective-specification.rds")
    previous_preview <- hexaco_runner_read(preview_path)
    if (!is.null(prospective) && ((!is.null(frozen) && !identical(frozen, prospective)) ||
        (!is.null(previous_preview) && !identical(previous_preview, prospective))))
      stop("Prospective execution settings changed; use a new reviewed output_dir.")
    if (!is.null(prospective)) {
      hexaco_runner_save(prospective, preview_path)
      hexaco_runner_protocol(prospective, output_dir)
    }
    hexaco_runner_csv(conditions, table_path)
    hexaco_runner_save(conditions, file.path(output_dir, "design", "conditions.rds"))
    hexaco_runner_csv(plan, file.path(output_dir, "design", "schedule_preview.csv"))
    cat(sprintf("%d conditions x 100 planned units = %s independent calls; target 240 -> 24 items.\n",
      nrow(conditions), format(nrow(plan), big.mark = ",", scientific = FALSE, trim = TRUE)))
    if (unresolved) cat("Weight levels UNRESOLVED. Edit ", table_path, "; no model calls made.\n", sep = "")
    return(invisible(plan))
  }
  if (!requireNamespace("pkgload", quietly = TRUE) || !requireNamespace("callr", quietly = TRUE)) {
    stop("Install pkgload, callr, and SEMANTICA dependencies before execution.")
  }
  root <- normalizePath(".", winslash = "/", mustWork = TRUE)
  pkgload::load_all(root, quiet = TRUE, export_all = FALSE)
  defs <- hexaco_runner_definitions()
  spec <- hexaco_runner_specification(plan, science, models, wall_seconds, cpu_cores,
    pipeline_configs, deployment, require_model_identity)
  common <- spec$common
  hexaco_runner_preflight(common)
  if (require_model_identity && spec$deployment$identity_status != "operator_confirmed_files")
    stop("Confirm the actual model artifacts in a deployment manifest before main collection; preview remains available.")
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  output_dir <- normalizePath(output_dir, winslash = "/", mustWork = TRUE)
  lock <- file.path(output_dir, ".running")
  if (!dir.create(lock, showWarnings = FALSE)) stop("Study locked. Check that prior parent and child processes stopped before removing .running.")
  release_lock <- TRUE
  on.exit(if (release_lock) unlink(lock, recursive = TRUE), add = TRUE)
  spec_path <- file.path(output_dir, "design", "specification.rds")
  old <- hexaco_runner_read(spec_path)
  prospective <- hexaco_runner_read(file.path(output_dir, "design", "prospective-specification.rds"))
  if (!is.null(prospective) && !identical(prospective, spec))
    stop("Execution differs from the prospective specification; restore its settings or use a new output_dir.")
  if (!is.null(old) && !hexaco_runner_spec_compatible(old, spec)) {
    stop("Frozen experiment changed; restore its settings or use a new output_dir.")
  }
  if (!is.null(old) && !identical(old, spec)) {
    previous_hash <- unname(old$sources["examples/hexaco-simulation-runner.R"])
    history_name <- if (identical(previous_hash, "659db0604b1aaf5bc3caece873a9e2db")) {
      "specification_before_22_condition_support.rds"
    } else paste0("specification_before_runner_", previous_hash, ".rds")
    history_path <- file.path(output_dir, "design", history_name)
    if (!file.exists(history_path)) hexaco_runner_save(old, history_path)
    cat("Compatible predecessor specification archived; existing unit identities preserved.\n")
  }
  hexaco_runner_save(spec, spec_path)
  hexaco_runner_protocol(spec, output_dir)
  hexaco_runner_save(list(started_utc = defs$timestamp(), blocks = blocks,
    scheduled_run_ids = plan$run_id[selected], max_new_attempts = max_runs,
    session_minutes = session_minutes, stop_on_unexpected_error = stop_on_unexpected_error),
    file.path(output_dir, "sessions", paste0(format(Sys.time(), "%Y%m%dT%H%M%OS6", tz = "UTC"), "_", Sys.getpid(), ".rds")))
  runtime <- defs$model_runtime(models, output_dir) # Credentials stay out of the manifest.
  hexaco_runner_csv(conditions, file.path(output_dir, "design", "conditions.csv"))
  hexaco_runner_save(conditions, file.path(output_dir, "design", "conditions.rds"))
  hexaco_runner_csv(plan, file.path(output_dir, "design", "execution_schedule.csv"))
  on.exit(hexaco_runner_summary(plan, output_dir), add = TRUE)
  start <- proc.time()[["elapsed"]]; launched <- 0L
  for (i in selected) {
    row <- plan[i, ]; directory <- file.path(output_dir, "runs", row$run_id)
    path <- file.path(directory, "record.rds"); prior <- hexaco_runner_read(path)
    if (!is.null(prior)) {
      if (!identical(prior$row, row)) stop("Saved unit does not match frozen schedule.")
      if (identical(prior$status, "running")) {
        outcome <- hexaco_runner_read(file.path(directory, "outcome.rds"))
        if (is.null(outcome)) outcome <- list(status = "interrupted",
          error = list(message = "Prior process stopped without a committed outcome; unit preserved."))
        prior$status <- outcome$status; prior$outcome <- outcome
        hexaco_runner_save(prior, path)
      }
      category <- hexaco_runner_category(prior$status, prior$outcome$error)
      if (stop_on_unexpected_error && category %in% c("software_error", "integrity_error",
          "configuration_or_integrity_error", "unresolved_error")) {
        stop("Prior ", row$run_id, " requires investigation (", category,
          "). Its attempt is preserved; inspect its error/trace before continuing.", call. = FALSE)
      }
      next # Accepted AND failed units are terminal. Resume only unstarted units.
    }
    if (launched >= max_runs || (proc.time()[["elapsed"]] - start) / 60 >= session_minutes) break
    dir.create(directory, recursive = TRUE, showWarnings = FALSE)
    args <- utils::modifyList(common, list(llm = runtime$llm,
      chat_model = models$chat_model, embed_model = models$embed_model,
      esem_weight = row$esem_weight, run_esem_during_search = row$esem_weight > 0,
      pfa = SEMANTICA::semantica_pfa_config(mode = "objective", weight = row$pfa_weight,
        during_search = TRUE, every = 1L), checkpoint_dir = directory,
      seed = row$seed, verbose = TRUE))
    hexaco_verify_deployment(spec$deployment, models, full = FALSE)
    attr(args, "hexaco_environment") <- spec$environment
    attr(args, "hexaco_deployment") <- spec$deployment
    # Artifact-specific cache identity prevents mixing a changed deployment's vectors.
    if (nrow(spec$deployment$files)) args$llm$embedding_cache_namespace <- spec$deployment$fingerprint
    record <- list(row = row, status = "running", started_utc = defs$timestamp())
    hexaco_runner_save(record, path)
    cat(sprintf("[selected %d/%d; full %d/%d] %s | ESEM %.3f PFA %.3f\n",
      match(i, selected), length(selected), i, nrow(plan), row$run_id, row$esem_weight, row$pfa_weight))
    # Preserve the lock on an unexpected supervisor error; never risk a second live child.
    release_lock <- FALSE
    outcome <- hexaco_runner_supervise(args, directory, root, runtime$redact, wall_seconds)
    release_lock <- TRUE
    record$status <- outcome$status; record$outcome <- outcome
    hexaco_runner_save(record, path)
    launched <- launched + 1L
    cat(sprintf("%s | %.1fs\n", outcome$status, outcome$seconds))
    hexaco_runner_print_rejection(outcome)
    category <- hexaco_runner_category(outcome$status, outcome$error)
    if (identical(category, "generation_incomplete")) cat(outcome$error$message, "\n")
    if (stop_on_unexpected_error && category %in% c("software_error", "integrity_error",
        "configuration_or_integrity_error", "unresolved_error")) {
      stop("Collection stopped after ", row$run_id, " (", category,
        "). Outcome and summaries are preserved; investigate before comparing conditions.", call. = FALSE)
    }
    if (isTRUE(outcome$stop_session) || outcome$status == "interrupted") {
      cat("Session stopped; committed attempts preserved.\n")
      break
    }
    rm(args, record, outcome); invisible(gc())
  }
  invisible(NULL) # The on-exit handler commits summaries once, including on interruption.
}

if (sys.nframe() == 0L) {
  flags <- commandArgs(trailingOnly = TRUE)
  if (length(setdiff(flags, c("--execute", "--pilot", "--smoke")))) stop("Use --execute, --pilot, --smoke.")
  run_hexaco_experiment(execute = "--execute" %in% flags,
    blocks = if ("--pilot" %in% flags || "--smoke" %in% flags) 1L else 100L,
    max_runs = if ("--smoke" %in% flags) 1L else Inf)
}
