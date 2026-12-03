stage <- commandArgs(TRUE)
stopifnot(length(stage) == 1L, stage %in% c("focused", "baseline", "candidate", "presentation"))
library_dir <- normalizePath(if (stage == "baseline") "base-lib" else "candidate-lib")
.libPaths(c(library_dir, .libPaths()))
library(SEMANTICA, lib.loc = library_dir)
stopifnot(identical(normalizePath(dirname(find.package("SEMANTICA"))), library_dir),
  packageVersion("SEMANTICA") == "0.2.1")
ns <- asNamespace("SEMANTICA")
evidence <- function(name) file.path("evidence", name)
tests <- file.path("candidate", "tests", "testthat")

if (stage == "focused") {
  capture.output(sessionInfo(), find.package("SEMANTICA"), getOption("repos"),
    file = evidence("installed-identity.txt"))
  inventory <- installed.packages()
  write.csv(inventory[, c("Package", "Version", "Built")],
    evidence("dependencies.csv"), row.names = FALSE)
  tested <- testthat::test_dir(tests, filter = paste0("^(result-presentation-(v1|correction)|",
    "next-version-context-reporting|v042-summary-fit-indices-compatibility|",
    "v057-qol-surface|embedding-evidence-integrity)$"), package = "SEMANTICA",
    load_package = "installed", reporter = "summary", stop_on_failure = FALSE)
  results <- as.data.frame(tested)
  write.csv(results[setdiff(names(results), "result")], evidence("focused-counts.csv"), row.names = FALSE)
  original <- grepl("test-result-presentation-v1.R", results$file, fixed = TRUE)
  stopifnot(sum(original) == 6L, sum(results$passed[original]) == 47L, any(!original),
    !any(results$failed),
    !any(results$error), !any(results$warning), !any(results$skipped))
}

read_registered_input <- function() {
  test_root <- file.path("baseline", "tests", "testthat")
  fixture <- file.path(test_root, "fixtures", "benchmark-prepared-C01.rds")
  stopifnot(identical(digest::digest(file = fixture, algo = "sha256"),
    "c920896b1e2613bcce0c1dfcc0f80fe247e3f02b9c36b85b16d820a941ac98ab"))
  ast <- parse(file.path(test_root, "test-registered-study.R"))
  has_head <- function(expr, head) is.call(expr) && identical(expr[[1L]], as.name(head))
  helper <- Filter(function(expr) has_head(expr, "<-") &&
    identical(expr[[2L]], quote(study_prepared_fixture)), as.list(ast))
  fixture_body <- as.list(helper[[1L]][[3L]][[3L]])[-1L]
  stopifnot(length(helper) == 1L, identical(fixture_body[[5L]][[2L]], quote(prepared)))
  prep <- new.env(parent = ns)
  fixture_body[[1L]][[3L]] <- quote(readRDS(source_fixture))
  prep$source_fixture <- fixture
  metadata <- readRDS(fixture)$task
  stopifnot(identical(metadata$family_id, "synthetic"),
    identical(metadata$permitted_use, "synthetic"),
    identical(metadata$sample_provenance, "no_human_sample"),
    identical(metadata$role, "development"))
  for (expr in fixture_body[seq_len(5L)]) eval(expr, prep)
  control <- new.env(parent = ns)
  control$fixture <- list(native = prep$native, bank = prep$bank, prepared = prep$prepared)
  matching <- Filter(function(expr) has_head(expr, "test_that") && identical(expr[[2L]],
    "native ACO content priority governs proposals, archives and provisional selection"), as.list(ast))
  stopifnot(length(matching) == 1L)
  body <- as.list(matching[[1L]][[3L]])[-1L]
  for (expr in body[-1L]) {
    if (has_head(expr, "<-") && identical(expr[[2L]], quote(legacy))) break
    if (!has_head(expr, "local_mocked_bindings")) eval(expr, control)
  }
  stopifnot(identical(control$run$seed, 401L), identical(control$run$max_total_iter, 1L))
  control$run
}

provider_calls <- 0L
fit_calls <- 0L
forbid_provider <- function(...) {
  provider_calls <<- provider_calls + 1L
  stop("Unexpected provider request during offline validation.")
}
forbid_fit <- function(...) {
  fit_calls <<- fit_calls + 1L
  stop("Unexpected estimation during stored-result presentation.")
}
if (stage != "focused") {
  testthat::local_mocked_bindings(.semantica_perform_request = forbid_provider,
    .call_chat = forbid_provider, .call_embed = forbid_provider,
    .package = "SEMANTICA", .env = globalenv())
}

slice <- function(record, fields) setNames(lapply(fields, function(field) record[[field]]), fields)
if (stage %in% c("baseline", "candidate")) {
  policies <- c("legacy", "content_first")
  if (stage == "baseline") saveRDS(read_registered_input(), "prepared.rds")
  opts <- readRDS("prepared.rds")
  writeLines(digest::digest(file = "prepared.rds", algo = "sha256"),
    evidence(paste0(stage, "-prepared-sha256.txt")))
  projections <- setNames(vector("list", length(policies)), policies)
  for (policy in policies) {
    opts$study$selection_policy <- policy
    opts$study$provisional_reporting <- TRUE
    trace_dir <- tempfile()
    options(SEMANTICA.candidate_trace_dir = trace_dir)
    fit <- do.call(semantica_run_custom, opts)
    raw <- ns$.semantica_raw_result(fit)
    opt <- raw$optimization
    telemetry <- opt$evaluation_telemetry
    stopifnot(length(raw$best_items) > 0L, provider_calls == 0L, opt$total_iterations <= 1L,
      telemetry$esem_fits_started == 0L, telemetry$archive_esem_fits_started == 0L,
      telemetry$final_esem_fits_started <= 1L)
    events <- lapply(unlist(lapply(list.files(trace_dir, "[.]jsonl$", full.names = TRUE), readLines),
      use.names = FALSE), jsonlite::fromJSON)
    proposals <- sum(vapply(events, function(event) identical(event$event, "proposal_scored"), logical(1L)))
    stopifnot(proposals > 0L, proposals <= 16L)
    projections[[policy]] <- list(
      result = slice(raw, c("best_items", "selected_item_metadata", "factor_assignment",
        "selection_decision", "objective_context", "quality_status", "active_cutoffs",
        "reference_sample_size", "pfa_diagnostics", "semantic_n_sensitivity",
        "proposal_objective_score", "final_guided_objective_score", "best_objective")),
      native = slice(opt, c("eligible_items", "elite_archive_items", "elite_archive_scores",
        "effective_weights", "selection_mode", "feasibility", "dfi_cutoffs", "active_cutoffs",
        "pfa_diagnostics", "reference_sample_size", "semantic_n_sensitivity")),
      structural = slice(opt$esem_result, c("cfi", "tli", "rmsea", "srmr", "ave", "htmt_max", "tefi")),
      telemetry = slice(telemetry, c("esem_fits_started", "archive_esem_fits_started",
        "final_esem_fits_started", "dfi_stage_fits_started")),
      seed = opts$seed, proposals = proposals, providers = provider_calls)
    if (policy == "legacy") {
      if (stage == "baseline") semantica_save_bundle(fit, "legacy-bundle.rds")
      if (stage == "candidate") saveRDS(raw, "plot-input.rds")
    }
  }
  exports <- sort(getNamespaceExports("SEMANTICA"))
  if (stage == "baseline") saveRDS(list(projections = projections, exports = exports), "baseline.rds")
  if (stage == "candidate") {
    baseline <- readRDS("baseline.rds")
    rows <- lapply(policies, function(policy) {
      parts <- names(projections[[policy]])
      data.frame(policy = policy, part = parts,
        identical = vapply(parts, function(part) identical(projections[[policy]][[part]],
          baseline$projections[[policy]][[part]]), logical(1)))
    })
    comparison <- do.call(rbind, rows)
    write.csv(comparison, evidence("numerical-replay.csv"), row.names = FALSE)
    coverage <- lapply(policies, function(policy) {
      record <- projections[[policy]]
      data.frame(policy = policy, record = c("PFA", "ESEM", "DFI cutoff", "TEFI"),
        available = c(isTRUE(record$native$pfa_diagnostics$available),
          isTRUE(is.finite(record$structural$cfi)),
          any(is.finite(unlist(record$native$dfi_cutoffs))),
          isTRUE(is.finite(record$structural$tefi))))
    })
    write.csv(do.call(rbind, coverage), evidence("replay-assessment-coverage.csv"), row.names = FALSE)
    stopifnot(all(comparison$identical), identical(exports, baseline$exports))
  }
}

if (stage == "presentation") {
  internals <- c("compute_pfa_diagnostics", "run_esem_on_matrix", "safe_compute_dfi",
    "compute_dfi_by_simulation", "compute_esem_parametric_dfi_cutoffs",
    "compute_semantic_approx_dfi_cutoffs", "compute_semantic_roc_dfi_cutoffs",
    "compute_dddfi_final_cutoffs", "semantica_embed", "semantica_generate_items")
  stopifnot(all(internals %in% ls(ns, all.names = TRUE)))
  do.call(testthat::local_mocked_bindings, c(setNames(rep(list(forbid_fit), length(internals)), internals),
    list(.package = "SEMANTICA", .env = globalenv())))
  raw <- readRDS("plot-input.rds")
  # The report formatter takes the optimizer result and expects scalar cutoffs
  # even when the check marks them unavailable. Supply stored test-only sentinels.
  report_input <- raw$optimization
  for (metric in c("cfi", "tli", "rmsea", "srmr")) {
    if (is.null(report_input$active_cutoffs[[metric]])) report_input$active_cutoffs[[metric]] <- NA_real_
    if (is.null(report_input$esem_result[[metric]])) report_input$esem_result[[metric]] <- NA_real_
  }
  report_input$final_guided_objective_score <- .8
  fit <- ns$.semantica_wrap_run_result(raw)
  seed <- function() get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  before <- seed()
  compact <- capture.output(print(semantica_view(fit, "compact")))
  detailed <- capture.output(print(summary(raw)))
  phase3 <- capture.output(ns$print_semantica_phase3_summary(report_input))
  legacy_report <- capture.output(report_semantica_v2(report_input))
  dir.create(evidence("exports"))
  semantica_export(raw, prefix = evidence("exports/engineering"), quiet = TRUE)
  export_text <- readLines(evidence("exports/engineering_summary.txt"), warn = TRUE)
  writeLines(c(compact, detailed, phase3, legacy_report), evidence("console.txt"))
  labels <- vapply(list(compact, detailed, phase3, legacy_report, export_text), function(lines)
    any(grepl("Selection Objective Value", lines, fixed = TRUE)), logical(1))
  write.csv(data.frame(output = c("compact", "detailed", "phase3", "legacy", "export"),
    objective_label = labels), evidence("report-labels.csv"), row.names = FALSE)
  stopifnot(identical(seed(), before), provider_calls == 0L, fit_calls == 0L)
  original <- semantica_load_bundle("legacy-bundle.rds")
  semantica_save_bundle(fit, "candidate-bundle.rds")
  restored <- semantica_load_bundle("candidate-bundle.rds")
  stopifnot(identical(original$best_items, restored$best_items),
    identical(original$selected_item_metadata, restored$selected_item_metadata),
    identical(original$reference_sample_size, restored$reference_sample_size))
  plots <- semantica_plot_all(raw, save = TRUE, out_dir = evidence("plots"), progress = TRUE)
  manifest <- attr(plots, "semantica_plot_manifest")
  if (!is.null(manifest)) write.csv(manifest, evidence("plot-manifest.csv"), row.names = FALSE)
  failures <- attr(plots, "semantica_plot_failures")
  writeLines(as.character(failures), evidence("plot-failures.txt"))
  writeLines(c(paste("provider", provider_calls), paste("fit", fit_calls)),
    evidence("presentation-forbidden-call-counts.txt"))
  stopifnot(provider_calls == 0L, fit_calls == 0L, all(labels), length(failures) == 0L)
}
