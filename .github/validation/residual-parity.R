stage <- commandArgs(TRUE)
stopifnot(length(stage) == 1L, stage %in% c("preflight", "baseline", "candidate", "compare", "render"))
library_dir <- normalizePath(if (stage == "baseline") "base-lib" else "candidate-lib")
.libPaths(c(library_dir, .libPaths()))
library(SEMANTICA, lib.loc = library_dir)
ns <- asNamespace("SEMANTICA")
stopifnot(identical(normalizePath(dirname(find.package("SEMANTICA"))), library_dir))
evidence <- function(name) file.path("evidence", name)
render_check <- Sys.getenv("SEMANTICA_RENDER_CHECK", "default")
record_directory <- Sys.getenv("SEMANTICA_EVIDENCE_INPUT", "evidence")
receipt_stage <- if (stage == "render") paste(stage, render_check, sep = "-") else stage
calls <- c(pfa_evaluations = 0L, principal_extractions = 0L, pfa_rotations = 0L,
  psych_fa = 0L, esem_fits = 0L, lavaan_sem = 0L, lavaan_cfa = 0L, provider = 0L)
bump <- function(name) function() {
  calls[[name]] <<- calls[[name]] + 1L
  if (stage == "render") {
    write_counts()
    stop("Native computation entered during stored-result rendering: ", name)
  }
}
stopifnot(all(c("eigen", "apply_pfa_loading_rotation") %in% all.names(body(ns$extract_pfa_loadings))))
trace("compute_pfa_diagnostics", where = ns, tracer = bump("pfa_evaluations"), print = FALSE)
trace("extract_pfa_loadings", where = ns, tracer = bump("principal_extractions"), print = FALSE)
trace("apply_pfa_loading_rotation", where = ns, tracer = bump("pfa_rotations"), print = FALSE)
trace("run_esem_on_matrix", where = ns, tracer = bump("esem_fits"), print = FALSE)
trace("fa", where = asNamespace("psych"), tracer = bump("psych_fa"), print = FALSE)
trace("sem", where = asNamespace("lavaan"), tracer = bump("lavaan_sem"), print = FALSE)
trace("cfa", where = asNamespace("lavaan"), tracer = bump("lavaan_cfa"), print = FALSE)
write_counts <- function() {
  write.csv(data.frame(entry = names(calls), count = as.integer(calls)),
    evidence(paste0("solver-entries-", receipt_stage, ".csv")), row.names = FALSE)
}
publish <- function(path, write) {
  temporary <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(temporary), add = TRUE)
  stopifnot(!file.exists(path))
  write(temporary)
  stopifnot(file.rename(temporary, path))
}
persist <- function(kind, value) {
  path <- evidence(paste0(kind, "-", stage, ".rds"))
  publish(path, function(target) saveRDS(value, target))
  checksum <- digest::digest(file = path, algo = "sha256")
  publish(paste0(path, ".sha256"), function(target) writeLines(checksum, target))
  write_counts()
}
read_record <- function(kind, side) {
  path <- file.path(record_directory, paste0(kind, "-", side, ".rds"))
  checksum <- paste0(path, ".sha256")
  stopifnot(file.exists(path), file.exists(checksum),
    identical(readLines(checksum), digest::digest(file = path, algo = "sha256")))
  readRDS(path)
}
populated <- function(value) {
  any(is.finite(suppressWarnings(as.numeric(unlist(value)))))
}
testthat::local_mocked_bindings(.semantica_perform_request = function(...) {
  calls[["provider"]] <<- calls[["provider"]] + 1L
  write_counts()
  stop("Live provider transmission during offline verification.")
}, .package = "SEMANTICA", .env = globalenv())

fixture_source <- file.path("baseline", "tests", "testthat", "helper-next-version-fixtures.R")
expression <- Filter(function(x) is.call(x) && identical(x[[1L]], quote(`<-`)) &&
  identical(x[[2L]], quote(make_semantica_control_fixture)), as.list(parse(fixture_source)))
stopifnot(length(expression) == 1L)
helper <- new.env(parent = baseenv())
eval(expression[[1L]], helper)
fixture <- helper$make_semantica_control_fixture("separable")
if (stage == "preflight") {
  stopifnot(dir.exists("evidence"), file.access("evidence", 2L) == 0L,
    identical(digest::digest(file = fixture_source, algo = "sha256"),
      "46ab663526006de4b528372381a8377b366059fa0ed4c41a24e127cc87bad6f5"),
    all(c("ids", "cosine", "assignment", "factors") %in% names(fixture)),
    is.matrix(fixture$cosine), identical(rownames(fixture$cosine), fixture$ids),
    "return_diagnostics" %in% names(formals(ns$run_esem_on_matrix)),
    all(c("reps", "n_cores", "n_obs") %in% names(formals(ns$compute_dfi_by_simulation))),
    "items_per_factor" %in% names(formals(ns$estimate_esem_reference_sample_size)))
  persist("synthetic-receipt-test", fixture$cosine)
  stopifnot(identical(read_record("synthetic-receipt-test", stage), fixture$cosine),
    populated(fixture$cosine), !populated(NULL), !populated(list(value = NA_real_)),
    all(calls == 0L))
  quit(save = "no")
}

if (stage == "compare") {
  base <- read_record("parity-projection", "baseline")
  current <- read_record("parity-projection", "candidate")
  stopifnot(populated(base$pfa$loadings), populated(current$pfa$loadings),
    populated(base$esem$loadings), populated(current$esem$loadings),
    populated(base$dfi$cutoffs), populated(current$dfi$cutoffs),
    populated(base$reference_n), populated(current$reference_n))
  matched <- vapply(names(current), function(name)
    identical(base[[name]], current[[name]]), logical(1))
  write.csv(data.frame(projection = names(matched), exact_match = unname(matched)),
    evidence("residual-invariance.csv"), row.names = FALSE)
  for (group in c("pfa", "esem", "dfi", "reference_n"))
    write.csv(data.frame(projection = group, exact_match = unname(matched[group])),
      evidence(paste0(group, "-comparison.csv")), row.names = FALSE)
  stopifnot(all(matched))
  quit(save = "no")
}

if (stage %in% c("baseline", "candidate")) {
  set.seed(401L)
  pfa <- ns$compute_pfa_diagnostics(fixture$cosine, fixture$assignment, fixture$factors,
    extraction = "principal", rotation = "promax")
  persist("native-pfa", pfa)
  stopifnot(identical(pfa$extraction, "principal"), identical(pfa$rotation, "promax"),
    calls[["pfa_evaluations"]] == 1L, calls[["principal_extractions"]] == 1L,
    calls[["pfa_rotations"]] == 1L, calls[["psych_fa"]] == 0L)
  stopifnot(isTRUE(pfa$available), is.matrix(pfa$loadings), nrow(pfa$loadings) == length(fixture$ids),
    is.finite(pfa$score), all(is.finite(pfa$item_diagnostics$loading_margin)))

  observed <- ns$transform_cosine_for_esem(fixture$cosine)
  syntax <- ns$build_esem_syntax_safe(fixture$ids, fixture$assignment, fixture$factors)
  solver <- ns$run_esem_on_matrix(syntax, observed, n_obs = 500L, estimator = "ML",
    rotation = "geomin", iter_max = 250L, fallback = FALSE, return_diagnostics = TRUE)
  persist("native-esem-solver", solver)
  stopifnot(inherits(solver$fit, "lavaan"), solver$solver_attempts_started > 0L)
  fit <- ns$extract_and_score_esem(solver$fit, observed_cor = observed,
    factor_assignment = fixture$assignment, factors = fixture$factors)
  persist("native-esem-scored", fit)
  loadings <- lavaan::lavInspect(solver$fit, "std")$lambda
  covariance <- lavaan::fitted(solver$fit)$cov
  phi <- lavaan::lavInspect(solver$fit, "cor.lv")
  stopifnot(isTRUE(fit$admissible), is.finite(fit$cfi), is.matrix(loadings),
    is.matrix(covariance), is.matrix(phi), all(is.finite(loadings)), all(is.finite(covariance)),
    all(is.finite(phi)))

  set.seed(271828L, kind = "L'Ecuyer-CMRG")
  dfi <- ns$compute_dfi_by_simulation(factors = c("F1", "F2"),
    items_per_factor = c(F1 = 3L, F2 = 3L), n_obs = 200L, reps = 2L, n_cores = 1L,
    verbose = FALSE, progress = FALSE)
  persist("native-dfi", dfi)
  metrics <- c("cfi", "tli", "rmsea", "srmr")
  cutoffs <- unlist(dfi[metrics])
  stopifnot(length(cutoffs) == length(metrics), all(is.finite(cutoffs)),
    dfi$telemetry$completed_reps == 2L, dfi$telemetry$successful_fits == 2L,
    calls[["esem_fits"]] == 1L, calls[["lavaan_sem"]] > 0L, calls[["lavaan_cfa"]] == 2L,
    calls[["provider"]] == 0L)
  n_record <- ns$estimate_esem_reference_sample_size(table(fixture$assignment))
  persist("native-reference-n", n_record)
  native_spec <- data.frame(criterion = metrics, threshold = unname(cutoffs),
    direction = c(">=", ">=", "<=", "<="), constraint_active = TRUE)
  criterion <- ns$.semantica_evaluate_criteria(native_spec, fit)
  stopifnot(all(criterion$state %in% c("met", "not_met")), all(is.finite(criterion$value)))
  solver$solver_records <- lapply(solver$solver_records, function(x)
    x[setdiff(names(x), "elapsed_seconds")])
  projection <- list(
    fixture = fixture,
    pfa = pfa,
    esem = list(loadings = loadings, covariance = covariance, factor_correlations = phi,
      summaries = fit[c(metrics, "ave", "htmt_max", "htmt_status", "score",
        "admissible", "admissibility", "score_decomp", "alignment", "structure_diagnostics")],
      solver = solver[setdiff(names(solver), "fit")]),
    dfi = list(cutoffs = cutoffs, telemetry = dfi$telemetry[setdiff(names(dfi$telemetry), "elapsed_seconds")]),
    reference_n = n_record, criterion = criterion, solver_entries = calls,
    exports = sort(getNamespaceExports("SEMANTICA")))
  # Random seeds, native solver entries, and both exact fixture identities remain auditable.
  dput(list(fixture_sha256 = digest::digest(file = fixture_source, algo = "sha256"),
    geometry_sha256 = digest::digest(fixture, algo = "sha256"), ids = fixture$ids,
    esem_seed = 401L, esem_syntax = syntax, esem_n = 500L, estimator = "ML", rotation = "geomin",
    dfi_seed = 271828L, dfi_rng = "L'Ecuyer-CMRG", dfi_n = 200L, dfi_reps = 2L,
    dfi_task_seeds = dfi$telemetry$task_seeds, versions = sessionInfo()),
    file = evidence(paste0("parity-configuration-", stage, ".txt")))
  persist("parity-projection", projection)
  quit(save = "no")
}

projection <- read_record("parity-projection", "candidate")
stopifnot(identical(projection$fixture, fixture))
pfa <- read_record("native-pfa", "candidate")
solver <- read_record("native-esem-solver", "candidate")
fit <- read_record("native-esem-scored", "candidate")
syntax <- ns$build_esem_syntax_safe(fixture$ids, fixture$assignment, fixture$factors)
n_record <- read_record("native-reference-n", "candidate")
cutoffs <- projection$dfi$cutoffs
criterion <- projection$criterion

# These are presentation-only stored fixtures. No selection or new fit is run here.
raw <- list(best_items = fixture$ids, factor_assignment = fixture$assignment,
  eligible_items = split(fixture$ids, fixture$assignment), esem_syntax = syntax,
  esem_fit = solver$fit, esem_result = fit, pfa_diagnostics = pfa, pfa_score = pfa$score,
  semantic_score = .7, best_objective = .7, final_guided_objective_score = .7,
  semantic_index = .4, mean_within = .6, mean_between = .2,
  loading_quality = fit$loading_quality, ave = fit$ave, htmt_max = fit$htmt_max,
  active_cutoffs = as.list(cutoffs), structural_diagnostics = list(criteria = criterion),
  reference_sample_size = n_record,
  generation = list(cosine_sim_matrix = fixture$cosine),
  model_info = list(rotation = "geomin", htmt_threshold = .85))
class(raw) <- c("semantica_full_pipeline_result", "list")
before <- calls
render <- function(input, label, width, height, which) {
  path <- evidence(label)
  plots <- semantica_plot_all(input, cosine_sim_matrix = fixture$cosine, which = which,
    save = TRUE, out_dir = path, width = width, height = height, dpi = 100)
  manifest <- attr(plots, "semantica_plot_manifest")
  saved <- manifest[!is.na(manifest$saved_path), ]
  stopifnot(!length(attr(plots, "semantica_plot_failures")),
    nrow(saved) == length(which), all(file.exists(saved$saved_path)))
  dashboard <- file.path(path, "15_summary_of_results.png")
  pixels <- rev(dim(png::readPNG(dashboard, native = TRUE))[1:2])
  inches <- c(width, max(height, width * 1.2))
  expected <- round(inches * 100)
  write.csv(data.frame(axis = c("width", "height"), expected = expected, actual = pixels),
    evidence(paste0(label, "-dimensions.csv")), row.names = FALSE)
  # Device conversion can truncate a fractional pixel before drawing.
  stopifnot(all(abs(pixels - expected) <= 1L))
  write.csv(manifest, evidence(paste0(label, "-manifest.csv")), row.names = FALSE)
}
if (render_check == "default") {
  render(raw, "default-export", 12, 8, c("summary", "dfi", "pfa", "interactive"))
}
if (render_check == "long") {
  long <- raw
  long$factor_assignment[] <- paste("Long synthetic factor label for stored-result verification", raw$factor_assignment)
  long$esem_result <- NULL
  long$esem_fit <- NULL
  long$pfa_diagnostics <- list(available = FALSE)
  long$pfa_score <- NA_real_
  long$selection_decision <- list(status = paste("Unavailable diagnostics with a long recorded disposition",
    "used to check that evidence notices remain fully visible in dashboard exports"))
  render(long, "compact-long-label", 9, 6, "summary")
}
if (render_check == "reports") {
  formatted <- capture.output(report_semantica_v2(raw))
  summary_text <- capture.output(print(summary(raw)))
  writeLines(c(formatted, summary_text), evidence("stored-report.txt"))
  htmt_lines <- grep("HTMT max|HTMT-like semantic proxy max", c(formatted, summary_text), value = TRUE)
  stopifnot(length(htmt_lines) >= 2L, all(grepl("descriptive", htmt_lines, fixed = TRUE)),
    !any(grepl("REFERENCE MET", htmt_lines, fixed = TRUE)))
  native_plot <- plot_dfi_gauges(raw)
  ix <- match(criterion$criterion, native_plot$data$criterion)
  stopifnot(identical(unname(native_plot$data$observed[ix]), criterion$value),
    identical(unname(native_plot$data$cutoff[ix]), criterion$threshold))
}
if (render_check == "paths") {
  stored_path <- function() {
    testthat::local_mocked_bindings(run_esem_on_matrix = function(...) solver$fit,
      .package = "SEMANTICA")
    plot_esem_path_diagrams(raw, fixture$cosine, before_model = "refit")
  }
  paths <- stored_path()
  stopifnot(grepl("estimated", paths$p10a$labels$title, fixed = TRUE),
    grepl("estimated", paths$p10b$labels$title, fixed = TRUE))
  ggplot2::ggsave(evidence("stored-fitted-before.png"), paths$p10a, width = 12, height = 16.8)
  ggplot2::ggsave(evidence("stored-fitted-after.png"), paths$p10b, width = 12, height = 16.8)
}
if (render_check == "remaining") {
  # Frozen display inputs only. These archive entries and history scores are
  # analytic sentinels, independent of the saved native fit and selection runs.
  patterns <- cbind(rep(1L, length(fixture$ids)),
    rep(c(1L, 0L), length.out = length(fixture$ids)),
    rep(c(0L, 0L, 1L), length.out = length(fixture$ids)))
  raw$elite_archive <- lapply(seq_len(ncol(patterns)), function(i)
    list(vec = setNames(patterns[, i], fixture$ids)))
  raw$solution_history <- list(
    list(stage = "semantic_iteration", total = .50),
    list(stage = "semantic_iteration", total = .54),
    list(stage = "esem_guided_iteration", total = .45),
    list(stage = "esem_guided_iteration", total = .48),
    list(total = NA_real_))
  raw$objective_context <- list(type = "non_scalar_reference")
  raw$semantic_n_sensitivity <- list(available = TRUE,
    grid_results = data.frame(n_obs = c(1000, 1200), cfi = c(.94, .96),
      rmsea = c(.03, .02), srmr = c(.04, .03), score = c(.71, .74),
      is_reference_n = c(FALSE, TRUE)))
  keys <- list(pheromone = "p01_pheromone", fitness = "p02_fitness",
    networks = "p03_networks", loadings = "p04_loadings_matrix",
    loading_profiles = "p05_loading_profiles", dfi = "p06_dfi_gauges",
    radar = "p07_score_radar",
    discrimination = "p08_discrimination", interactive = "p09_interactive",
    selection_frequency = "p11_selection_freq", specificity = "p12_specificity",
    reference_n = "p14_semantic_n")
  output <- evidence("remaining-exports")
  checks <- lapply(names(keys), function(selector) {
    seed_before <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
    plots <- semantica_plot_all(raw, which = selector, save = TRUE, progress = FALSE,
      out_dir = output, width = 12, height = 8, dpi = 100)
    seed_after <- get0(".Random.seed", envir = globalenv(), inherits = FALSE)
    manifest <- attr(plots, "semantica_plot_manifest")
    key <- keys[[selector]]
    plot <- plots[[key]]
    exported <- match(key, manifest$plot)
    path <- manifest$saved_path[exported]
    numerical <- TRUE
    if (!is.null(plot) && selector == "pheromone") {
      cells <- plot[[1L]]$data
      bars <- plot[[2L]]$data
      scores <- patterns[cbind(match(as.character(cells$Item), fixture$ids),
        match(as.character(cells$Archive_Entry), paste0("E", seq_len(ncol(patterns)))))]
      numerical <- identical(cells$Selected, scores) &&
        identical(cells$Is_Final, as.character(cells$Item) %in% raw$best_items) &&
        identical(unname(bars$freq), rowMeans(patterns)[match(as.character(bars$Item), fixture$ids)])
    }
    if (!is.null(plot) && selector == "selection_frequency") {
      ix <- match(as.character(plot$data$item), fixture$ids)
      numerical <- identical(unname(plot$data$freq), rowMeans(patterns)[ix]) &&
        identical(plot$data$is_final, as.character(plot$data$item) %in% raw$best_items)
    }
    if (!is.null(plot) && selector == "fitness") {
      observed <- plot$data[plot$data$Metric == "Total Score", ]
      numerical <- identical(observed$value, c(.50, .54, .45, .48)) &&
        identical(as.character(observed$Regime), rep(c("semantic", "esem_guided"), each = 2L)) &&
        nrow(plot$layers[[2L]]$data) == 0L
    }
    data.frame(selector = selector, plot_key = key,
      plot_class = paste(class(plot), collapse = "; "),
      export = if (length(path)) basename(path) else NA_character_,
      saved = length(path) == 1L && !is.na(path) && file.exists(path),
      rng_unchanged = identical(seed_before, seed_after), numerical_check = numerical,
      failures = paste(attr(plots, "semantica_plot_failures"), collapse = "; "))
  })
  checks <- do.call(rbind, checks)
  write.csv(checks, evidence("remaining-export-checks.csv"), row.names = FALSE)
  write_counts()
  stopifnot(all(checks$saved), all(checks$numerical_check), !any(nzchar(checks$failures)))

  changed_selectors <- c("pheromone", "networks", "dfi", "interactive", "selection_frequency")
  compact <- semantica_plot_all(raw, which = changed_selectors, save = TRUE,
    progress = FALSE, out_dir = evidence("compact-layout-exports"), width = 9, height = 6.4, dpi = 100)
  compact_manifest <- attr(compact, "semantica_plot_manifest")
  compact_manifest <- compact_manifest[match(unlist(keys[changed_selectors]), compact_manifest$plot), ]
  write.csv(compact_manifest, evidence("compact-layout-exports.csv"), row.names = FALSE)
  stopifnot(!length(attr(compact, "semantica_plot_failures")),
    all(compact_manifest$generated), all(file.exists(compact_manifest$saved_path)),
    inherits(compact$p01_pheromone[[1L]]$theme$axis.text.y, "element_text"),
    nzchar(compact$p11_selection_freq$labels$caption))
  widget <- plotly::plotly_build(compact$p09_interactive)
  annotation <- Filter(function(a) grepl("Evidence Boundary:", a$text, fixed = TRUE),
    widget$x$layout$annotations)
  stopifnot(length(annotation) == 1L, annotation[[1L]]$y == 0,
    annotation[[1L]]$yshift == -75, widget$x$layout$margin$b >= 105)
}
write_counts()
stopifnot(identical(calls, before))
writeLines(c("native_fitting_during_presentation=0", "provider_calls=0"),
  evidence(paste0("stored-presentation-side-effects-", render_check, ".txt")))
