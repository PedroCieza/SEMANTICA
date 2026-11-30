# Public full-study entry point. The supervised runner owns all experiment execution.
# For cross-construct recommendations use semantica-benchmark-study.R; see semantica-benchmark.md.
source("examples/hexaco-simulation-config.R", local = TRUE, encoding = "UTF-8")
source("examples/hexaco-simulation-runner.R", local = TRUE, encoding = "UTF-8")

read_result <- function(path) {
  if (!file.exists(path) && file.exists(paste0(path, ".bak"))) path <- paste0(path, ".bak")
  if (!file.exists(path)) return(NULL)
  readRDS(path) # Corrupt evidence must never authorize a replacement attempt.
}
save_result <- function(object, path) {
  # Same-directory rename, with a recoverable backup for Windows replacement.
  tmp <- tempfile(tmpdir = dirname(path)); backup <- paste0(path, ".bak")
  on.exit(unlink(tmp), add = TRUE)
  saveRDS(object, tmp, version = 3, compress = "gzip")
  if (file.exists(path)) {
    if (file.exists(backup)) unlink(backup)
    if (!file.rename(path, backup)) stop("Cannot back up ", path)
  }
  if (!file.rename(tmp, path)) stop("Cannot save ", path)
  if (file.exists(backup)) unlink(backup)
}
scalar <- function(x, default = NA_real_) if (is.atomic(x) && length(x) == 1L) unname(x) else default
timestamp <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
valid_scale <- function(result) {
  if (!inherits(result, "semantica_run_result")) return(FALSE)
  check <- hexaco_runner_acceptance(result, hexaco, study_arguments()$quality)
  isTRUE(check$completed)
}
summarize_result <- function(record) {
  row <- record$design_row
  raw <- if (inherits(record$result, "semantica_run_result")) record$result$advanced else record$result
  diagnostics <- tail(record$attempts, 1L)[[1L]]$diagnostics
  failure <- diagnostics$failure_details
  guard_failure <- "semantica_error_structural_guard" %in% failure$condition_class
  criteria <- if (!is.null(raw)) raw$structural_guard$diagnostics$criteria else failure$guard_failure_summary$best$criteria
  guard_value <- function(name) scalar(criteria$value[criteria$criterion == name])
  observed <- function(name) scalar(raw[[name]], scalar(diagnostics$search[[name]]))
  pool <- raw$generation$items_tbl_raw
  weights <- raw$optimization$esem_search_reliability$effective_weight
  if (is.null(weights)) weights <- diagnostics$search$weights
  weights <- weights[is.finite(weights)]
  data.frame(run_id = row$run_id, condition_id = row$condition_id, replication = row$replication,
    seed = row$seed, esem_weight = row$esem_weight, pfa_weight = row$pfa_weight,
    status = record$status, attempts = length(record$attempts),
    first_status = record$attempts[[1L]]$status,
    first_seconds = record$attempts[[1L]]$elapsed_seconds,
    recovery_attempts = sum(vapply(record$attempts, function(a) isTRUE(a$facet_recovery), logical(1L))),
    requested_candidates_total = sum(vapply(record$attempts, function(a) scalar(a$requested_total), numeric(1L))),
    raw_generation_requests_total = sum(vapply(record$attempts, function(a) scalar(a$diagnostics$raw_generation_requests), numeric(1L))),
    duplicate_text_items = scalar(diagnostics$duplicate_text_items),
    elapsed_seconds = sum(vapply(record$attempts, function(a) a$elapsed_seconds, numeric(1)), na.rm = TRUE),
    n_initial_items = if (is.data.frame(pool)) nrow(pool) else NA_integer_,
    n_final_items = if (is.null(raw)) NA_integer_ else length(raw$best_items),
    quality_status = scalar(raw$quality_status, if (guard_failure) "failed_structural_guard" else NA_character_),
    guidance_status = scalar(raw$search_guidance_status, NA_character_),
    final_esem_admissible = scalar(raw$objective_context$final_esem_admissible, NA),
    final_guard_passed = scalar(raw$structural_guard$passed, if (guard_failure) FALSE else NA),
    guard_ave = guard_value("ave"), guard_min_loading = guard_value("min_primary_loading"),
    guard_primary_ge_50 = guard_value("primary_ge_50"),
    guard_diagnostics_scope = if (!is.null(raw)) "returned_scale" else if (guard_failure) "best_archived_candidate" else NA_character_,
    esem_diagnostics_source = if (!is.null(raw)) "result" else scalar(diagnostics$search$source, NA_character_),
    esem_checkpoint_failures = scalar(raw$optimization$esem_checkpoint_failures, scalar(diagnostics$search$esem_checkpoint_failures)),
    effective_esem_weight = scalar(raw$optimization$dfi_calibration_path$effective_esem_weight),
    min_checkpoint_esem_weight = if (length(weights)) min(weights) else NA_real_,
    max_checkpoint_esem_weight = if (length(weights)) max(weights) else NA_real_,
    proxy_cfi = scalar(raw$fit_indices$cfi), proxy_rmsea = scalar(raw$fit_indices$rmsea),
    proxy_srmr = scalar(raw$fit_indices$srmr), pfa_score = scalar(raw$pfa_score),
    pfa_objective_score = scalar(raw$pfa_objective_score),
    semantic_score = scalar(raw$semantic_score),
    semantic_similarity_index = scalar(raw$semantic_similarity_reduction$semantic_similarity_index_after),
    total_iterations = scalar(raw$optimization$total_iterations),
    termination_reason = scalar(raw$optimization$termination_reason, NA_character_),
    esem_attempts = observed("esem_attempts"), esem_successes = observed("esem_successes"),
    esem_failures = observed("esem_failures"),
    pool_fingerprint = scalar(raw$generation_provenance$item_pool_fingerprint, NA_character_),
    error_message = tail(record$attempts, 1L)[[1L]]$error_message,
    stringsAsFactors = FALSE)
}

same_specification <- function(a, b) {
  # Hashes are keyed by path; their order must not depend on the R locale.
  canonical <- function(x) {
    for (k in intersect(c("sources", "package_source"), names(x))) {
      x[[k]] <- x[[k]][order(names(x[[k]]), method = "radix")]
    }
    x
  }
  identical(canonical(a), canonical(b))
}
check_specification <- function(specification, path, output_dir) {
  if (length(list.files(file.path(output_dir, "runs"))) && !same_specification(read_result(path), specification)) {
    stop("Existing runs use a different study specification (specification changed). Restore it or use a new output_dir.")
  }
  save_result(specification, path)
}
with_progress_log <- function(expr, path, redact, split = TRUE) {
  connection <- file(path, open = "wt")
  previous_sinks <- sink.number()
  on.exit({
    while (sink.number() > previous_sinks) sink()
    close(connection)
    writeLines(redact(readLines(path, warn = FALSE)), path)
  }, add = TRUE)
  sink(connection, split = split)
  force(expr)
}
checkpoint_timings <- function(stage, start, end) {
  # Checkpoint-write intervals; the first checkpoint follows generation AND embedding.
  paths <- sort(list.files(stage, pattern = "^0[1-5]_.*\\.rds$", full.names = TRUE))
  times <- c(start, as.numeric(file.info(paths)$mtime), end)
  data.frame(event = c("attempt_start", basename(paths), "attempt_end"),
    timestamp_utc = format(as.POSIXct(times, origin = "1970-01-01", tz = "UTC"),
      "%Y-%m-%d %H:%M:%OS3 UTC"),
    seconds_since_previous_event = c(0, diff(times)))
}
# Preserve observed evidence when the public pipeline rejects a final scale.
attempt_diagnostics <- function(stage, result = NULL) {
  pool <- read_result(file.path(stage, "01_generated_pool.rds"))
  ledger <- pool$generation_provenance$attempts
  if (is.null(ledger)) ledger <- result$advanced$generation_provenance$attempts
  failure <- read_result(file.path(stage, "99_incomplete_run.rds"))$failure_details
  failure$message <- NULL # The attempt already stores the redacted error message.
  path <- file.path(stage, "progress.log")
  lines <- if (file.exists(path)) readLines(path, warn = FALSE) else character()
  checkpoints <- unique(grep("^  ESEM checkpoint [0-9]+ \\|", lines, value = TRUE))
  weights <- suppressWarnings(as.numeric(sub(".*\\| ESEM_weight=([0-9.]+) \\|.*", "\\1", checkpoints)))
  counts <- regmatches(lines, regexec("admissible unique search ESEM fits: ([0-9]+)/([0-9]+)", lines))
  counts <- Filter(function(x) length(x) == 3L, counts)
  counts <- if (length(counts)) as.numeric(tail(counts, 1L)[[1L]][2:3]) else c(NA_real_, NA_real_)
  if (any(!is.finite(counts)) || counts[1] > counts[2]) counts[] <- NA_real_
  text <- pool$items_tbl$item_text
  if (is.null(text)) text <- pool$items_tbl$item
  text <- trimws(tolower(text)); text <- text[!is.na(text) & nzchar(text)]
  list(raw_generation_requests = if (length(ledger)) sum(vapply(ledger, function(x) scalar(x$requested), numeric(1L))) else NA_real_,
    duplicate_text_items = if (length(text)) sum(duplicated(text) | duplicated(text, fromLast = TRUE)) else NA_real_,
    failure_details = failure,
    search = list(source = if (length(checkpoints) || all(is.finite(counts))) "progress_log" else NA_character_,
      weights = weights[is.finite(weights)], esem_successes = counts[1], esem_attempts = counts[2],
      esem_failures = counts[2] - counts[1],
      esem_checkpoint_failures = if (length(checkpoints)) sum(grepl("\\| admissible_requests=0 \\|", checkpoints)) else NA_real_))
}
# Public configuration/condition data only; no namespace patches or hidden hooks.
run_weight_study <- function(dry_run = TRUE, blocks = 100L,
    output_dir = "simulation_results/aco_weights_continuous_v2",
    models = model_config, config = study_config, require_model_identity = TRUE, ...) {
  run_hexaco_experiment(execute = !dry_run, blocks = blocks, output_dir = output_dir,
    models = models, science = config, seed = config$seed,
    require_model_identity = require_model_identity, ...)
}

if (sys.nframe() == 0L) {
  flags <- commandArgs(trailingOnly = TRUE)
  if (length(setdiff(flags, c("--execute", "--pilot")))) stop("Supported flags: --execute, --pilot.")
  run_weight_study(dry_run = !"--execute" %in% flags,
    blocks = if ("--pilot" %in% flags) 1L else 100L)
}
