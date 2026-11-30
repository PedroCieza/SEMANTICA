# Offline selection benchmark. Sourcing defines functions only; see the companion .md.
# Scientific criteria are evaluated outside the selector on hidden population truth.
.sc_with_seed <- function(seed, code) {
  kind <- RNGkind(); prior <- get0(".Random.seed", .GlobalEnv, inherits = FALSE)
  on.exit({ do.call(RNGkind, as.list(kind)); if (is.null(prior)) {
    if (exists(".Random.seed", .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)
  } else assign(".Random.seed", prior, .GlobalEnv) }, add = TRUE)
  set.seed(as.integer(seed), kind = "L'Ecuyer-CMRG"); force(code)
}
.sc_hash <- function(x) {
  path <- tempfile(); on.exit(unlink(path), add = TRUE)
  saveRDS(x, path, version = 2L); unname(tools::md5sum(path))
}
.sc_save <- function(x, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  if (file.exists(path)) stop("Refusing to overwrite evidence: ", path)
  temporary <- tempfile(tmpdir = dirname(path)); on.exit(unlink(temporary), add = TRUE)
  saveRDS(x, temporary); if (!file.rename(temporary, path)) stop("Could not commit ", path)
}
.sc_sources <- function() tools::md5sum(c("DESCRIPTION", "NAMESPACE",
  sort(list.files("R", "\\.[Rr]$", full.names = TRUE)),
  "examples/semantica-selection-calibration.R", "examples/semantica-sources-calibration.csv",
  "examples/semantica-selection-calibration.md",
  "examples/hexaco-simulation-config.R", "examples/semantica-benchmark-scenarios.R",
  "examples/semantica-benchmark-config.R"))
.sc_environment <- function() list(R = R.version.string, platform = R.version$platform,
  locale = Sys.getlocale("LC_CTYPE"), collation = Sys.getlocale("LC_COLLATE"), BLAS = extSoftVersion()["BLAS"],
  packages = vapply(c("SEMANTICA", "lavaan", "Matrix", "GPArotation", "pkgload", "callr", "testthat"),
    function(p) as.character(utils::packageVersion(p)), character(1L)))

semantica_calibration_criteria <- function() list(
  schema = "selection-calibration-criteria-v1", minimum_primary_loading = .40,
  minimum_ave = .50, maximum_htmt = .85, htmt_sensitivity = .90,
  minimum_alpha = .70, minimum_experts = 3L,
  sources = "examples/semantica-sources-calibration.csv",
  scope = "Reflective, conceptually distinct research subscales; simulated population evidence only.",
  truth_requirements = "Exact registered simple structure, local independence and content labels; these are generator recovery requirements, not universal empirical zero-cross-loading rules.",
  omega_policy = "Model-based omega is reported; COSMIN has not specified a universal omega cutoff.",
  decision_policy = "Every registered positive test must attain an independently adequate feasible form; no integrity failures; all failures retained. This is a strict finite-benchmark requirement, not a literature-derived population success-rate cutoff.")

.sc_families <- function() c("weak", "cross_loading", "duplicates", "common_direction", "misleading_semantics")
.sc_problem <- function(family, seed) .sc_with_seed(seed, {
  stopifnot(family %in% c(.sc_families(), "all_weak", "no_domain_information"))
  factors <- list(A = list(description = "Calm and composed everyday behavior",
    facets = list(Composure = list(description = "Remain composed under pressure"),
      Patience = list(description = "Respond patiently to everyday delays"))),
    B = list(description = "Organized and diligent everyday behavior",
    facets = list(Organization = list(description = "Organize tasks and possessions"),
      Diligence = list(description = "Sustain effort on everyday tasks"))))
  items <- data.frame(factor = rep(c("A", "B"), each = 6L),
    Facet = rep(c("Composure", "Patience", "Organization", "Diligence"), each = 3L),
    item_id = sprintf("i%03d", sample.int(900L, 12L)),
    item_text = paste("Synthetic statement", sample.int(9000L, 12L)), stringsAsFactors = FALSE)
  ids <- items$item_id; fi <- match(items$factor, names(factors)); slot <- rep(1:4, each = 3L)
  bad <- seq(3L, 12L, 3L)
  L <- matrix(0, 12L, 2L, dimnames = list(ids, names(factors)))
  L[cbind(1:12, fi)] <- runif(12L, .76, .84)
  content <- setNames(rep(TRUE, 12L), ids)
  if (family %in% c("weak", "common_direction", "misleading_semantics")) L[cbind(bad, fi[bad])] <- runif(4L, .18, .28)
  if (family == "cross_loading") {
    L[cbind(bad, fi[bad])] <- .30; L[cbind(bad, 3L-fi[bad])] <- .50; content[bad] <- FALSE
  }
  if (family == "misleading_semantics") content[bad] <- FALSE
  if (family == "all_weak") L[cbind(1:12, fi)] <- runif(12L, .18, .28)
  if (family == "no_domain_information") {
    L[,] <- 0; L[, 1] <- .65; content[fi == 2L] <- FALSE
  }
  Phi <- matrix(runif(1L, .10, .35), 2L, 2L, dimnames = list(names(factors), names(factors))); diag(Phi) <- 1
  shared <- L %*% Phi %*% t(L)
  Theta <- diag(1-diag(shared)); dimnames(Theta) <- list(ids, ids)
  if (family == "duplicates") for (g in split(1:12, slot)) {
    a <- g[1]; b <- g[3]; Theta[a, b] <- Theta[b, a] <- .30*sqrt(Theta[a,a]*Theta[b,b])
  }
  Sigma <- shared + Theta
  stopifnot(min(eigen(Sigma, symmetric = TRUE, only.values = TRUE)$values) > 0,
    max(abs(diag(Sigma)-1)) < 1e-10)
  # Independently perturbed semantic representation; never substitute Sigma for it.
  semL <- L
  if (family %in% c("misleading_semantics", "all_weak")) {
    semL[,] <- 0; semL[cbind(1:12, fi)] <- runif(12L, .76, .84)
    if (family == "misleading_semantics") semL[cbind(bad, fi[bad])] <- .95
  }
  vectors <- matrix(0, 12L, 32L)
  vectors[, 1:2] <- semL
  vectors[cbind(1:12, 2L+slot)] <- .15
  vectors[, 7] <- if (family == "common_direction") 1.4 else .12
  vectors[cbind(1:12, 7L+1:12)] <- sqrt(pmax(.10, 1-rowSums(semL^2)))
  vectors <- vectors + matrix(rnorm(12L*32L, sd = .015), 12L, 32L)
  if (family == "duplicates") for (g in split(1:12, slot)) vectors[g[3], ] <- vectors[g[1], ] + rnorm(32L, sd = .002)
  if (family == "no_domain_information") {
    vectors[,] <- matrix(rnorm(12L*32L, sd = .02), 12L, 32L); vectors[,7] <- 1
  }
  vectors <- vectors/sqrt(rowSums(vectors^2)); rownames(vectors) <- ids
  definitions <- new.env(parent = globalenv())
  sys.source("examples/semantica-benchmark-scenarios.R", envir = definitions)
  texts <- definitions$benchmark_reference_texts(factors)
  refs <- matrix(0, length(texts), 32L, dimnames = list(names(texts), NULL))
  for (f in names(factors)) {
    k <- match(f, names(factors)); refs[paste0("factor::", f), k] <- 1
    for (facet in names(factors[[f]]$facets)) {
      j <- match(facet, unique(items$Facet)); id <- paste0("facet::", f, "::", facet)
      refs[id, k] <- 1; refs[id, 2L+j] <- .15
    }
  }
  refs <- refs/sqrt(rowSums(refs^2))
  # Randomize source order so type/position/ID do not reveal the hidden labels.
  permutation <- sample.int(12L); items <- items[permutation, ]; rownames(items) <- NULL
  selection <- list(items = items, embeddings = vectors[items$item_id, ], factors = factors,
    reference_embeddings = list(vectors = refs, texts = texts), provenance = list(origin = "synthetic_selection_calibration"))
  truth <- list(Lambda = L, Phi = Phi, Theta = Theta, Sigma = Sigma, content = content,
    assignment = setNames(as.character(items$factor), items$item_id), family = family, seed = seed)
  list(selection = selection, truth = truth)
})

.sc_forms <- function(items) {
  groups <- split(as.character(items$item_id), paste(items$factor, items$Facet, sep = "::"))
  stopifnot(length(groups) == 4L, all(lengths(groups) == 3L))
  choices <- lapply(groups, function(x) combn(sort(x), 2L, simplify = FALSE))
  grid <- expand.grid(rep(list(1:3), 4L))
  lapply(seq_len(nrow(grid)), function(i) sort(unlist(lapply(1:4, function(j) choices[[j]][[grid[i,j]]]))))
}
.sc_population_metrics <- function(ids, truth, criteria = semantica_calibration_criteria()) {
  if (length(ids) != 8L || anyDuplicated(ids) || !all(ids %in% rownames(truth$Sigma)))
    stop("Invalid candidate identity for population evaluation.")
  L <- truth$Lambda[ids, , drop = FALSE]; S <- truth$Sigma[ids, ids]; T <- truth$Theta[ids, ids]
  assigned <- truth$assignment[ids]; k <- match(assigned, colnames(L)); primary <- L[cbind(1:8, k)]
  cross <- L[cbind(1:8, 3L-k)]
  ave <- alpha <- omega <- setNames(numeric(2L), colnames(L))
  for (f in colnames(L)) {
    ii <- which(assigned == f); m <- S[ii, ii]; n <- length(ii)
    ave[f] <- mean(primary[ii]^2/diag(m))
    alpha[f] <- n/(n-1)*(1-sum(diag(m))/sum(m))
    shared <- L[ii,,drop=FALSE] %*% truth$Phi %*% t(L[ii,,drop=FALSE])
    omega[f] <- sum(shared)/sum(m)
  }
  a <- which(assigned == colnames(L)[1]); b <- which(assigned == colnames(L)[2])
  within_a <- abs(S[a,a][lower.tri(S[a,a])]); within_b <- abs(S[b,b][lower.tri(S[b,b])])
  htmt <- mean(abs(S[a,b]))/sqrt(mean(within_a)*mean(within_b))
  # Exact recovery checks belong to this known simple-structure generator only.
  blueprint_ok <- all(primary > abs(cross)) && all(abs(cross) < 1e-10)
  local_independence <- all(abs(T[row(T) != col(T)]) < 1e-10)
  content_ok <- all(truth$content[ids])
  sufficient <- content_ok && blueprint_ok && local_independence &&
    min(primary) >= criteria$minimum_primary_loading && min(ave) >= criteria$minimum_ave &&
    min(alpha) >= criteria$minimum_alpha && is.finite(htmt) && htmt < criteria$maximum_htmt
  data.frame(min_primary = min(primary), min_ave = min(ave), min_alpha = min(alpha),
    min_omega_total = min(omega), max_htmt = htmt, intended_margin = mean(primary-abs(cross)),
    blueprint_recovered = blueprint_ok, local_independence = local_independence,
    constructed_content_correct = content_ok, adequate = sufficient,
    htmt_90_sensitivity = is.finite(htmt) && htmt < criteria$htmt_sensitivity,
    alpha_80_sensitivity = min(alpha) >= .80, alpha_90_sensitivity = min(alpha) >= .90)
}
.sc_truth_table <- function(problem) {
  forms <- .sc_forms(problem$selection$items)
  table <- do.call(rbind, lapply(forms, .sc_population_metrics, truth = problem$truth))
  table$form_key <- vapply(forms, paste, collapse = "|", character(1L))
  table$form_id <- seq_len(nrow(table)); table
}
.sc_greedy <- function(selection) {
  s <- selection; v <- s$embeddings
  refs <- s$reference_embeddings$vectors
  groups <- split(seq_len(nrow(s$items)), paste(s$items$factor, s$items$Facet))
  sort(unlist(lapply(groups, function(ii) {
    proto <- refs[paste0("facet::", s$items$factor[ii[1]], "::", s$items$Facet[ii[1]]), ]
    score <- as.vector(v[s$items$item_id[ii], , drop = FALSE] %*% proto)
    s$items$item_id[ii[order(-score, s$items$item_id[ii])[1:2]]]
  })))
}

.sc_arguments <- function(selection, output, seed, budget = "small") {
  defs <- new.env(parent = globalenv()); sys.source("examples/hexaco-simulation-config.R", envir = defs)
  args <- defs$study_arguments()
  args$scale_name <- "SEMANTICA registered selection calibration"
  args$factors <- selection$factors; args$item_counts <- SEMANTICA::semantica_item_count_config(pool = 6L, selected = 4L)
  args$quality$facet_constraint_mode <- "balanced"; args$quality$facet_min_per_facet <- 2L
  args$quality$facet_max_imbalance <- 0L
  args$esem_weight <- 1/3; args$run_esem_during_search <- TRUE
  args$pfa <- SEMANTICA::semantica_pfa_config(mode = "objective", weight = .5, during_search = TRUE, every = 1L)
  args$diagnostics$semantic_n_execution <- "deferred"
  args$diagnostics$semantic_n_max_seconds <- Inf
  if (budget == "small") {
    args$ants <- 6L; args$search_patience <- 4L; args$max_total_iter <- 8L; args$max_esem_fits <- 12L
    args$esem_every <- 2L # Exercise structural search before the eight-iteration ceiling.
  }
  args$checkpoint_dir <- output; args$seed <- as.integer(seed); args$verbose <- FALSE
  args
}
.sc_worker <- function(root, selection_path, output, seed, budget) {
  setwd(root); pkgload::load_all(root, quiet = TRUE, export_all = FALSE)
  source("examples/semantica-selection-calibration.R", local = TRUE, encoding = "UTF-8")
  # The selector receives this file only; population parameters/labels stay outside it.
  selection <- readRDS(selection_path)
  args <- .sc_arguments(selection, output, seed, budget)
  args$prepared_inputs <- do.call(SEMANTICA::semantica_prepare_inputs, selection)
  prohibited <- function(...) stop("OFFLINE CONTRACT: provider request prohibited.")
  testthat::local_mocked_bindings(semantica_connect = prohibited, .call_chat = prohibited,
    .call_embed = prohibited, .package = "SEMANTICA")
  testthat::local_mocked_bindings(req_perform = prohibited, .package = "httr2")
  started <- proc.time()[["elapsed"]]
  tryCatch({
    result <- do.call(SEMANTICA::semantica_run_custom, args)
    opt <- result$advanced$optimization
    core <- SEMANTICA::semantica_read_checkpoint(opt$finalization_checkpoint$core)
    stopifnot(identical(core$selected_items, opt$best_items))
    list(status = "completed", selected_ids = opt$best_items, result = result,
      seconds = unname(proc.time()[["elapsed"]]-started))
  }, error = function(e) list(status = "method_error", selected_ids = character(),
    error = list(class = class(e), message = conditionMessage(e)),
    seconds = unname(proc.time()[["elapsed"]]-started)))
}

.sc_plan <- function(stage, allocation_seed = if (stage == "screen") 20261026L else 20261126L) .sc_with_seed(allocation_seed, {
  if (stage == "screen") {
    pools <- data.frame(pool_id = sprintf("D%02d", 1:5), family = .sc_families(),
      pool_seed = 1001:1005, role = "development")
    rows <- pools[rep(1:5, each = 2L), ]; rows$start <- rep(1:2, 5L)
  } else {
    rows <- data.frame(pool_id = sprintf("H%02d", 1:30), family = sample(.sc_families(), 30L, replace = TRUE),
      pool_seed = 2001:2030, role = "held_out", start = 1L)
  }
  controls <- data.frame(pool_id = c("N01", "N02"), family = c("all_weak", "no_domain_information"),
    pool_seed = if (stage == "screen") 3001:3002 else 4001:4002, role = "negative_control", start = 1L)
  rows <- rbind(rows, controls); rownames(rows) <- NULL
  pool_seeds <- setNames(sample.int(100000000L, length(unique(rows$pool_id))), unique(rows$pool_id))
  rows$pool_seed <- unname(pool_seeds[rows$pool_id])
  rows$seed <- sample.int(100000000L, nrow(rows))
  rows$run_id <- paste0(rows$pool_id, "_S", rows$start); rows
})
.sc_poibin_tail <- function(k, probabilities) {
  distribution <- 1
  for (p in probabilities) distribution <- c(distribution*(1-p), 0) + c(0, distribution*p)
  sum(distribution[seq_along(distribution)-1L >= k])
}
.sc_unexpected <- function(outcome) {
  classes <- outcome$error$class
  outcome$status == "supervisor_error" ||
    any(classes %in% c("semantica_error_integrity", "semantica_error_config", "semantica_error_input")) ||
    (outcome$status == "method_error" && !"semantica_error_preaco_infeasible" %in% classes)
}
.sc_assess_outcome <- function(outcome, problem, oracle) {
  ids <- outcome$selected_ids; contract <- length(ids) == 8L && !anyDuplicated(ids) &&
    all(ids %in% problem$selection$items$item_id)
  if (contract) {
    chosen <- problem$selection$items[match(ids, problem$selection$items$item_id), ]
    contract <- all(table(paste(chosen$factor, chosen$Facet)) == 2L) &&
      length(unique(paste(chosen$factor, chosen$Facet))) == 4L
  }
  key <- if (contract) paste(sort(ids), collapse = "|") else ""
  index <- match(key, oracle$form_key)
  if (contract && is.na(index)) stop("Selected form is outside the exhaustive task universe.")
  metrics <- if (!is.na(index)) oracle[index, setdiff(names(oracle), c("form_id", "form_key")), drop = FALSE] else
    data.frame(min_primary = NA_real_, min_ave = NA_real_, min_alpha = NA_real_, min_omega_total = NA_real_,
      max_htmt = NA_real_, intended_margin = NA_real_, blueprint_recovered = NA,
      local_independence = NA, constructed_content_correct = NA, adequate = FALSE, htmt_90_sensitivity = NA)
  greedy <- match(paste(.sc_greedy(problem$selection), collapse = "|"), oracle$form_key)
  opt <- outcome$result$advanced$optimization
  cbind(data.frame(status = outcome$status, contract_valid = contract, unexpected_error = .sc_unexpected(outcome),
    oracle_adequate_forms = sum(oracle$adequate), oracle_forms = nrow(oracle),
    random_adequacy_probability = mean(oracle$adequate), greedy_adequate = oracle$adequate[greedy],
    seconds = if (is.null(outcome$seconds)) NA_real_ else outcome$seconds,
    semantic_esem_converged = isTRUE(opt$esem_result$converged),
    semantic_esem_admissible = isTRUE(opt$esem_result$admissible),
    search_esem_candidates = if (is.null(opt$evaluation_telemetry$esem_unique_candidates)) NA_real_ else opt$evaluation_telemetry$esem_unique_candidates,
    search_esem_admissible = if (is.null(opt$evaluation_telemetry$esem_fits_admissible)) NA_real_ else opt$evaluation_telemetry$esem_fits_admissible,
    error_class = paste(outcome$error$class, collapse = ";"), stringsAsFactors = FALSE), metrics)
}
.sc_report <- function(output, spec) {
  rows <- lapply(seq_len(nrow(spec$plan)), function(i) {
    row <- spec$plan[i, ]; folder <- file.path(output, "runs", row$run_id)
    path <- file.path(folder, "outcome.rds")
    if (!file.exists(path)) return(cbind(row, data.frame(status = "pending")))
    problem <- list(selection = readRDS(file.path(output, "pools", row$pool_id, "selection.rds")),
      truth = readRDS(file.path(output, "pools", row$pool_id, "truth.rds")))
    oracle <- readRDS(file.path(output, "pools", row$pool_id, "truth-oracle.rds"))
    cbind(row, .sc_assess_outcome(readRDS(path), problem, oracle))
  })
  fields <- unique(unlist(lapply(rows, names)))
  rows <- lapply(rows, function(x) { for (k in setdiff(fields, names(x))) x[[k]] <- NA; x[fields] })
  runs <- do.call(rbind, rows); rownames(runs) <- NULL
  write.csv(runs, file.path(output, "runs.csv"), row.names = FALSE, na = "")
  positive <- runs[runs$role != "negative_control", ]
  completed <- positive$status != "pending"
  by_pool <- split(positive, positive$pool_id)
  pools <- do.call(rbind, lapply(by_pool, function(x) data.frame(pool_id = x$pool_id[1], family = x$family[1],
    planned_starts = nrow(x), terminal_starts = sum(x$status != "pending"),
    all_starts_adequate = all(x$status != "pending") && all(x$adequate %in% TRUE),
    adequate_fraction = if (all(x$status != "pending")) mean(x$adequate %in% TRUE) else NA_real_)))
  write.csv(pools, file.path(output, "pools.csv"), row.names = FALSE, na = "")
  complete <- all(runs$status != "pending")
  failures <- sum(completed & !positive$adequate %in% TRUE)
  controls <- runs[runs$role == "negative_control", ]
  unexpected <- any(runs$unexpected_error %in% TRUE)
  controls_observed <- all(controls$status %in% c("completed", "method_error")) && !unexpected
  qualified <- spec$stage == "confirm" && complete && failures == 0L &&
    all(positive$oracle_adequate_forms > 0L) && all(positive$contract_valid %in% TRUE) && controls_observed
  lower <- random_p <- greedy_p <- NA_real_
  if (spec$stage == "confirm" && all(completed) && !unexpected) {
    success <- positive$adequate %in% TRUE
    lower <- unname(stats::binom.test(sum(success), length(success), alternative = "greater")$conf.int[1])
    random_p <- .sc_poibin_tail(sum(success), positive$random_adequacy_probability)
    greedy <- positive$greedy_adequate %in% TRUE
    discordant <- sum(success != greedy); wins <- sum(success & !greedy)
    greedy_p <- if (discordant) stats::binom.test(wins, discordant, p = .5, alternative = "greater")$p.value else 1
  }
  adjusted <- stats::p.adjust(c(random = random_p, greedy = greedy_p), method = "holm")
  decision <- if (!complete) "INCOMPLETE" else if (spec$stage == "screen") {
    if (failures) "DEVELOPMENT_COUNTEREXAMPLES_FOUND" else "DEVELOPMENT_CHECKS_PASSED_CONFIRMATION_REQUIRED"
  } else if (qualified) "SUPPORTED_WITHIN_REGISTERED_SYNTHETIC_BENCHMARK" else "SUFFICIENT_SELECTION_EVIDENCE_NOT_ESTABLISHED"
  if (any(controls$status != "pending" & controls$oracle_adequate_forms != 0L)) stop("Negative control generator unexpectedly contains an adequate form.")
  claim <- list(decision = decision, independent_positive_pools = nrow(pools),
    terminal_positive_attempts = sum(completed), adequate_positive_attempts = sum(completed & positive$adequate %in% TRUE),
    one_sided_95_lower_success_bound = lower, holm_adjusted_baseline_p = adjusted,
    beats_both_baselines = all(is.finite(adjusted)) && all(adjusted < .05),
    real_content_validity = "NOT_ASSESSED: constructed labels are not independent human evidence",
    real_psychometric_scale_quality = "WITHHELD: no observed independent response validation",
    unexpected_errors = unexpected, negative_controls_observed = controls_observed,
    budget = spec$budget)
  saveRDS(claim, file.path(output, "assessment.rds"))
  writeLines(c("# SEMANTICA selection calibration", "", paste("Decision:", decision), "",
    sprintf("%d/%d positive attempts terminal; %d independently adequate; %d avoidable failures observed.",
      sum(completed), nrow(positive), sum(completed & positive$adequate %in% TRUE), failures),
    sprintf("Independent positive pools: %d. Optimizer starts are nested within pools.", nrow(pools)),
    paste("Budget:", spec$budget, "; sources and inputs are frozen in specification.rds/input-hashes.rds."), "",
    "Adequacy uses hidden population parameters and constructed content labels, never semantic global fit.",
    "Primary criteria: loading >=.40, intended AVE >=.50, alpha >=.70 conditional on the registered simple structure/local independence, HTMT <.85 (.90 sensitivity).",
    "Exact simple-structure/local-independence/content recovery are requirements of this generator, not universal empirical zero-cross-loading rules.",
    "Omega is reported without inventing a COSMIN cutoff. No weighted quality composite or arbitrary near-optimality margin is used.", "",
    paste("Held-out one-sided 95% lower success bound:", format(lower)),
    paste("Holm-adjusted exact baseline tests:", paste(names(adjusted), format(adjusted), collapse = "; ")),
    "No baseline superiority claim is made for incomplete or development allocations.",
    "Qualification requires every planned positive held-out test to select an adequate feasible form, both controls to be observed, and no unexpected errors. This strict finite-test requirement is not a psychometric population success threshold.",
    "The 30 held-out pools are iid draws from the registered five-family mixture. A 30/30 result has a one-sided 95% lower bound about .905 within this mixture only.", "",
    "Real content validity: NOT ASSESSED until independent review is supplied.",
    "Real psychometric scale quality: WITHHELD without independent observed-response validation.",
    "See runs.csv for actual weak selections, unavailable fits, timeouts and errors; no terminal attempt is replaced.",
    "The current controlled policy is W21/continuous_balanced/report_only with a two-domain blueprint. It does not validate all 22 policies or six-domain scaling."),
    file.path(output, "REPORT.md"))
  invisible(claim)
}

run_semantica_selection_calibration <- function(execute = FALSE, stage = c("screen", "confirm"),
    budget = c("small", "study"), output_dir = NULL, max_runs = Inf, wall_seconds = NULL,
    allocation_seed = if (stage[1] == "screen") 20261026L else 20261126L) {
  stage <- match.arg(stage); budget <- match.arg(budget)
  stopifnot(is.logical(execute), length(execute) == 1L, !is.na(execute),
    is.numeric(max_runs), length(max_runs) == 1L, !is.na(max_runs), max_runs > 0,
    is.infinite(max_runs) || max_runs == floor(max_runs),
    is.numeric(allocation_seed), length(allocation_seed) == 1L, is.finite(allocation_seed),
    allocation_seed > 0, allocation_seed < .Machine$integer.max, allocation_seed == floor(allocation_seed))
  if (is.null(wall_seconds)) wall_seconds <- if (budget == "small") 240 else 900
  stopifnot(is.numeric(wall_seconds), length(wall_seconds) == 1L, is.finite(wall_seconds), wall_seconds > 0)
  if (!file.exists("DESCRIPTION") || read.dcf("DESCRIPTION")[1,"Package"] != "SEMANTICA") stop("Run from the package root.")
  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  if (is.null(output_dir)) output_dir <- file.path("semantica_runs", paste0("selection-calibration-", stage, "-", budget))
  if (dir.exists(file.path(output_dir, ".running"))) stop("Benchmark locked; another selector or component audit may be active.")
  root <- normalizePath(".", winslash = "/")
  plan <- .sc_plan(stage, allocation_seed)
  spec <- list(schema = "semantica-selection-calibration-v1", stage = stage, budget = budget,
    plan = plan, allocation_seed = allocation_seed, criteria = semantica_calibration_criteria(), wall_seconds = wall_seconds,
    sources = .sc_sources(), environment = .sc_environment(),
    policy = "W21 continuous_balanced, main rotation/fallback/content guard, report_only/no repair; reference-N deferred; explicit declared budget")
  path <- file.path(output_dir, "specification.rds")
  if (file.exists(path)) {
    if (!identical(readRDS(path), spec)) stop("Frozen benchmark changed; use a new output directory.")
    hashes <- readRDS(file.path(output_dir, "input-hashes.rds"))
    if (!identical(hashes, tools::md5sum(names(hashes)))) stop("Frozen input evidence changed.")
  } else {
    if (dir.exists(output_dir) && length(list.files(output_dir, all.files = TRUE, no.. = TRUE))) stop("Use an empty/new benchmark directory.")
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
    .sc_save(spec, path)
    for (id in unique(plan$pool_id)) {
      row <- plan[match(id, plan$pool_id), ]; folder <- file.path(output_dir, "pools", id)
      problem <- .sc_problem(row$family, row$pool_seed)
      oracle <- .sc_truth_table(problem)
      stopifnot(nrow(oracle) == 81L, !anyDuplicated(oracle$form_key))
      if (row$role != "negative_control" && !any(oracle$adequate)) stop("Generator lacks an adequate positive control: ", id)
      if (row$role == "negative_control" && any(oracle$adequate)) stop("Negative generator contains an adequate form.")
      .sc_save(problem$selection, file.path(folder, "selection.rds"))
      .sc_save(problem$truth, file.path(folder, "truth.rds"))
      .sc_save(oracle, file.path(folder, "truth-oracle.rds"))
    }
    files <- list.files(file.path(output_dir, "pools"), recursive = TRUE, full.names = TRUE)
    .sc_save(tools::md5sum(files), file.path(output_dir, "input-hashes.rds"))
  }
  cat(sprintf("%s benchmark: %d pools, %d scheduled attempts, 81 exact population-truth subsets/pool; no provider requests.\n",
    stage, length(unique(plan$pool_id)), nrow(plan)))
  if (!execute) { .sc_report(output_dir, spec); return(invisible(plan)) }
  lock <- file.path(output_dir, ".running")
  if (!dir.create(lock, showWarnings = FALSE)) stop("Benchmark locked; inspect prior processes before removing .running.")
  on.exit({ target <- normalizePath(lock, winslash = "/", mustWork = TRUE)
    stopifnot(dirname(target) == normalizePath(output_dir, winslash = "/"), basename(target) == ".running")
    unlink(target, recursive = TRUE) }, add = TRUE)
  launched <- 0L
  for (i in seq_len(nrow(plan))) {
    row <- plan[i, ]; folder <- file.path(output_dir, "runs", row$run_id)
    outcome_path <- file.path(folder, "outcome.rds")
    if (file.exists(outcome_path)) {
      if (.sc_unexpected(readRDS(outcome_path))) stop("Prior unexpected error requires investigation: ", row$run_id)
      next
    }
    started_path <- file.path(folder, "started.rds")
    if (file.exists(started_path)) {
      .sc_save(list(status = "administrative_interruption", selected_ids = character(), seconds = NA_real_), outcome_path)
      next
    }
    if (launched >= max_runs) break
    dir.create(folder, recursive = TRUE, showWarnings = FALSE)
    .sc_save(row, started_path)
    cat("Running", row$run_id, row$family, "\n")
    started <- proc.time()[["elapsed"]]
    outcome <- tryCatch(callr::r(.sc_worker, args = list(root = root,
      selection_path = normalizePath(file.path(output_dir, "pools", row$pool_id, "selection.rds"), winslash = "/"),
      output = normalizePath(folder, winslash = "/"), seed = row$seed, budget = budget),
      timeout = wall_seconds, supervise = TRUE, user_profile = FALSE, system_profile = FALSE,
      env = c(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1",
        VECLIB_MAXIMUM_THREADS = "1", NUMEXPR_NUM_THREADS = "1"),
      stdout = file.path(folder, "stdout.log"), stderr = file.path(folder, "stderr.log")),
      error = function(e) list(status = if (inherits(e, "callr_timeout_error")) "timed_out" else "supervisor_error",
        selected_ids = character(), error = list(class = class(e), message = conditionMessage(e)),
        seconds = unname(proc.time()[["elapsed"]]-started)))
    .sc_save(outcome, outcome_path); launched <- launched+1L
    if (.sc_unexpected(outcome)) {
      .sc_report(output_dir, spec); stop("Integrity/configuration/supervisor error retained; inspect before further execution: ", row$run_id)
    }
  }
  assessment <- .sc_report(output_dir, spec)
  cat("Decision:", assessment$decision, "\nReport:", file.path(output_dir, "REPORT.md"), "\n")
  invisible(assessment)
}

.sc_oracle_worker <- function(root, selection_path, context, folder, max_forms) {
  setwd(root); pkgload::load_all(root, quiet = TRUE, export_all = FALSE)
  source("examples/semantica-selection-calibration.R", local = TRUE, encoding = "UTF-8")
  selection <- readRDS(selection_path); forms <- .sc_forms(selection$items)
  assignment <- setNames(selection$items$factor, selection$items$item_id)
  executed <- 0L
  for (i in seq_along(forms)) {
    path <- file.path(folder, sprintf("form-%03d.rds", i))
    if (file.exists(path)) next
    if (executed >= max_forms) break
    ids <- forms[[i]]; started <- proc.time()[["elapsed"]]
    value <- .sc_with_seed(10000L+i, tryCatch({
      K <- SEMANTICA:::transform_cosine_for_esem(context$matrix[ids, ids], assignment[ids], names(selection$factors))
      syntax <- SEMANTICA:::build_esem_syntax_safe(ids, assignment[ids], names(selection$factors))
      rotation_args <- SEMANTICA:::prepare_esem_rotation_args(context$rotation, context$rotation_args,
        ids, assignment[ids], names(selection$factors))
      envelope <- SEMANTICA:::run_esem_on_matrix(syntax, K, n_obs = context$n_obs,
        rotation = context$rotation, rotation_args = rotation_args, iter_max = context$iter_max,
        bounds = context$bounds, fallback = TRUE, return_diagnostics = TRUE)
      scored <- SEMANTICA:::extract_and_score_esem(envelope$fit, K, assignment[ids], names(selection$factors),
        score_mode = "continuous_balanced")
      usable <- isTRUE(scored$converged) && isTRUE(scored$admissible) && isTRUE(scored$continuous_utility$available)
      list(status = if (usable) "available" else "unavailable", form_id = i, form_key = paste(ids, collapse = "|"),
        internal_structure_utility = if (usable) unname(scored$continuous_utility$components["structure"]) else NA_real_,
        internal_balanced_utility = if (usable) scored$score else NA_real_,
        admissible = isTRUE(scored$admissible), solver_records = envelope$solver_records)
    }, error = function(e) list(status = "fit_error", form_id = i, form_key = paste(ids, collapse = "|"),
      internal_structure_utility = NA_real_, internal_balanced_utility = NA_real_, admissible = FALSE,
      error = list(class = class(e), message = conditionMessage(e)))))
    value$seconds <- unname(proc.time()[["elapsed"]]-started)
    .sc_save(value, path); executed <- executed+1L
  }
  invisible(TRUE)
}

run_semantica_selection_oracle <- function(output_dir, pool_id = "D01", execute = FALSE,
    max_forms = Inf, wall_seconds = 1800) {
  stopifnot(is.logical(execute), length(execute) == 1L, !is.na(execute),
    is.character(pool_id), length(pool_id) == 1L, grepl("^[A-Z][0-9]{2}$", pool_id),
    is.numeric(max_forms), length(max_forms) == 1L, !is.na(max_forms), max_forms > 0,
    is.infinite(max_forms) || max_forms == floor(max_forms), is.finite(wall_seconds), wall_seconds > 0)
  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  spec <- readRDS(file.path(output_dir, "specification.rds"))
  if (!identical(spec$sources, .sc_sources()) || !identical(spec$environment, .sc_environment())) stop("Frozen benchmark source/environment changed.")
  hashes <- readRDS(file.path(output_dir, "input-hashes.rds"))
  if (!identical(hashes, tools::md5sum(names(hashes)))) stop("Frozen benchmark inputs changed.")
  if (!pool_id %in% spec$plan$pool_id) stop("Unknown pool.")
  selection_path <- file.path(output_dir, "pools", pool_id, "selection.rds")
  truth <- readRDS(file.path(output_dir, "pools", pool_id, "truth-oracle.rds"))
  cat("81 feasible subsets. This audits fixed-context ESEM utilities, not the history-dependent full ACO objective.\n")
  if (!execute) return(invisible(truth))
  candidates <- spec$plan$run_id[spec$plan$pool_id == pool_id]
  outcomes <- lapply(file.path(output_dir, "runs", candidates, "outcome.rds"),
    function(p) if (file.exists(p)) readRDS(p) else NULL)
  good <- which(vapply(outcomes, function(x) identical(x$status, "completed"), logical(1L)))
  if (!length(good)) stop("Complete one selector attempt on this pool before auditing its actual fitting context.")
  reference <- outcomes[[good[1]]]$result$advanced
  mi <- reference$optimization$model_info
  context <- list(matrix = reference$generation$cosine_sim_matrix, n_obs = mi$n_obs,
    rotation = mi$rotation, rotation_args = mi$rotation_args, bounds = mi$esem_bounds,
    iter_max = mi$full_esem_iter_max,
    interpretation = "Fixed-context ESEM component audit; conditional on this matrix and deterministic audit seeds. Not a full-policy optimizer optimum.")
  folder <- file.path(output_dir, "component-oracle", pool_id)
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  context_path <- file.path(folder, "context.rds")
  if (file.exists(context_path)) {
    if (!identical(readRDS(context_path), context)) stop("Oracle context changed.")
  } else .sc_save(context, context_path)
  lock <- file.path(output_dir, ".running")
  if (!dir.create(lock, showWarnings = FALSE)) stop("Benchmark/oracle locked.")
  on.exit({ target <- normalizePath(lock, winslash = "/", mustWork = TRUE)
    stopifnot(dirname(target) == normalizePath(output_dir, winslash = "/"), basename(target) == ".running")
    unlink(target, recursive = TRUE) }, add = TRUE)
  callr::r(.sc_oracle_worker, args = list(root = normalizePath(".", winslash = "/"),
    selection_path = normalizePath(selection_path, winslash = "/"), context = context,
    folder = normalizePath(folder, winslash = "/"), max_forms = max_forms),
    timeout = wall_seconds, supervise = TRUE, user_profile = FALSE, system_profile = FALSE,
    env = c(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1"),
    stdout = file.path(folder, "stdout.log"), stderr = file.path(folder, "stderr.log"))
  values <- lapply(list.files(folder, "^form-[0-9]+\\.rds$", full.names = TRUE), readRDS)
  results <- do.call(rbind, lapply(values, function(x) data.frame(form_id = x$form_id, form_key = x$form_key,
    status = x$status, internal_structure_utility = x$internal_structure_utility,
    internal_balanced_utility = x$internal_balanced_utility, seconds = x$seconds)))
  joined <- merge(truth, results, by = c("form_id", "form_key"), all.x = TRUE, sort = TRUE)
  write.csv(joined, file.path(folder, "component-audit.csv"), row.names = FALSE, na = "")
  positive <- joined$internal_structure_utility[joined$adequate %in% TRUE & joined$status %in% "available"]
  negative <- joined$internal_structure_utility[joined$adequate %in% FALSE & joined$status %in% "available"]
  auc <- if (length(positive) && length(negative)) mean(outer(positive, negative, ">") + .5*outer(positive, negative, "==")) else NA_real_
  summary <- list(completed_forms = nrow(results), available_forms = sum(results$status == "available"),
    exact_population_adequate_forms = sum(truth$adequate), finite_pool_ranking_auc = auc,
    full_objective_oracle = "NOT_ASSESSED: effective weights, PFA and semantic terms are history/context dependent",
    unavailable_forms = sum(results$status != "available"))
  for (field in c("internal_structure_utility", "internal_balanced_utility")) {
    available <- which(is.finite(joined[[field]]))
    top <- if (length(available)) available[joined[[field]][available] == max(joined[[field]][available])] else integer()
    summary[[paste0(field, "_top_forms_adequate")]] <- if (length(top)) all(joined$adequate[top]) else NA
  }
  saveRDS(summary, file.path(folder, "component-summary.rds")); print(summary); invisible(summary)
}

prepare_semantica_calibration_review <- function(smoke_dir, output_dir = NULL,
    expert_ids = paste0("expert_", 1:3)) {
  stopifnot(is.character(expert_ids), length(expert_ids) %in% 3:10,
    !anyNA(expert_ids), all(nzchar(expert_ids)), !anyDuplicated(expert_ids))
  root <- normalizePath(smoke_dir, winslash = "/", mustWork = TRUE)
  if (is.null(output_dir)) {
    dir.create("semantica_runs", showWarnings = FALSE)
    output_dir <- tempfile("calibration-content-review-", tmpdir = "semantica_runs")
  }
  target <- file.path(normalizePath(dirname(output_dir), winslash = "/", mustWork = TRUE), basename(output_dir))
  if (startsWith(tolower(paste0(target, "/")), tolower(paste0(root, "/")))) stop("Review output must be outside the original smoke evidence.")
  if (dir.exists(target) || file.exists(target)) stop("Use a new review directory.")
  native <- readRDS(file.path(root, "05_full_result.rds"))
  if (!is.null(native$advanced)) native <- native$advanced
  items <- native$generation$items_tbl_raw
  texts <- native$generation$content_alignment$reference_embeddings$texts
  if (is.null(texts)) stop("Original definition texts are unavailable; do not invent replacements.")
  candidates <- data.frame(item_id = items$ID, domain = items$Dimension, facet = items$Facet,
    item_text = items$item_text,
    domain_definition = unname(texts[paste0("factor::", items$Dimension)]),
    facet_definition = unname(texts[paste0("facet::", items$Dimension, "::", items$Facet)]))
  if (anyNA(candidates) || anyDuplicated(candidates$item_id)) stop("Incomplete review identities or definitions.")
  candidates <- .sc_with_seed(20261026L, candidates[sample.int(nrow(candidates)), ])
  ratings <- candidates[rep(seq_len(nrow(candidates)), times = length(expert_ids)), ]
  ratings$reviewer_id <- rep(expert_ids, each = nrow(candidates))
  ratings$relevance_1_to_4 <- NA_integer_; ratings$clarity_1_to_4 <- NA_integer_; ratings$notes <- ""
  dir.create(target, recursive = TRUE)
  .sc_save(list(items = candidates, experts = expert_ids, selected_ids = native$best_items,
    original_hashes = tools::md5sum(list.files(root, recursive = TRUE, full.names = TRUE)),
    criteria = semantica_calibration_criteria()), file.path(target, "review-manifest.rds"))
  write.csv(ratings, file.path(target, "blind-item-ratings.csv"), row.names = FALSE, na = "", fileEncoding = "UTF-8")
  write.csv(data.frame(reviewer_id = expert_ids, qualifications = "", qualified_expert = FALSE,
    blinded_to_selection = FALSE), file.path(target, "experts.csv"), row.names = FALSE)
  write.csv(data.frame(evidence = c("selected_form_coverage", "target_population_comprehensibility"),
    assessor = "", method = "", target_population = "", conclusion = "not_assessed", notes = ""),
    file.path(target, "qualitative-evidence.csv"), row.names = FALSE)
  cat("Review prepared:", target, "\nShare blind-item-ratings.csv only with item raters; selected IDs remain in the administrator manifest.\n")
  invisible(target)
}

evaluate_semantica_calibration_review <- function(output_dir) {
  manifest <- readRDS(file.path(output_dir, "review-manifest.rds"))
  if (!identical(manifest$original_hashes, tools::md5sum(names(manifest$original_hashes)))) stop("Original smoke evidence changed.")
  ratings <- read.csv(file.path(output_dir, "blind-item-ratings.csv"), stringsAsFactors = FALSE, check.names = FALSE, fileEncoding = "UTF-8")
  experts <- read.csv(file.path(output_dir, "experts.csv"), stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  qualitative <- read.csv(file.path(output_dir, "qualitative-evidence.csv"), stringsAsFactors = FALSE, fileEncoding = "UTF-8")
  required <- c("item_id", "domain", "facet", "item_text", "domain_definition", "facet_definition", "reviewer_id", "relevance_1_to_4", "clarity_1_to_4")
  if (!all(required %in% names(ratings))) stop("Review columns changed.")
  keys <- paste(ratings$reviewer_id, ratings$item_id, sep = "::")
  expected <- as.vector(outer(manifest$experts, manifest$items$item_id, paste, sep = "::"))
  if (anyDuplicated(keys) || length(keys) != length(expected) || !setequal(keys, expected)) stop("Require every registered item/expert exactly once.")
  original <- manifest$items[match(ratings$item_id, manifest$items$item_id), ]
  for (k in names(original)) if (!identical(as.character(ratings[[k]]), as.character(original[[k]]))) stop("Original item/definition changed: ", k)
  if (anyDuplicated(experts$reviewer_id) || !setequal(experts$reviewer_id, manifest$experts)) stop("Expert identities changed.")
  complete <- !anyNA(ratings[c("relevance_1_to_4", "clarity_1_to_4")]) &&
    all(experts$qualified_expert %in% TRUE) && all(experts$blinded_to_selection %in% TRUE) &&
    all(!is.na(experts$qualifications) & nzchar(trimws(experts$qualifications)))
  if (!complete) {
    status <- list(content_evidence = "NOT_ASSESSED_INCOMPLETE_INDEPENDENT_REVIEW",
      real_psychometric_quality = "WITHHELD_NO_INDEPENDENT_RESPONSE_VALIDATION")
    saveRDS(status, file.path(output_dir, "content-assessment.rds")); return(invisible(status))
  }
  for (field in c("relevance_1_to_4", "clarity_1_to_4"))
    if (!is.numeric(ratings[[field]]) || any(!ratings[[field]] %in% 1:4)) stop("Ratings must be integer 1-4: ", field)
  n <- length(manifest$experts); threshold <- if (n <= 5L) 1 else .78
  table <- do.call(rbind, lapply(split(ratings, ratings$item_id), function(x) {
    count <- sum(x$relevance_1_to_4 >= 3L); cvi <- count/n; chance <- dbinom(count, n, .5)
    data.frame(item_id = x$item_id[1], experts = n, relevance_i_cvi = cvi,
      clarity_agreement = mean(x$clarity_1_to_4 >= 3L), modified_kappa = (cvi-chance)/(1-chance),
      relevance_supported = cvi >= threshold)
  }))
  selected <- table[match(manifest$selected_ids, table$item_id), ]
  if (anyNA(selected$item_id) || !nrow(selected)) stop("Selected identities missing from independent review.")
  relevance_ok <- all(selected$relevance_supported) && mean(selected$relevance_i_cvi) >= .90
  qualitative_ok <- all(c("selected_form_coverage", "target_population_comprehensibility") %in% qualitative$evidence) &&
    !anyDuplicated(qualitative$evidence) && all(qualitative$conclusion == "sufficient") &&
    all(vapply(qualitative[c("assessor", "method", "target_population", "notes")],
      function(x) all(!is.na(x) & nzchar(trimws(x))), logical(1L)))
  status <- list(content_evidence = if (relevance_ok && qualitative_ok) "SUPPORTED_FOR_REVIEWED_FORM_BY_SUPPLIED_EVIDENCE" else
    if (!relevance_ok) "INSUFFICIENT_ITEM_RELEVANCE" else "QUALITATIVE_COVERAGE_OR_COMPREHENSIBILITY_NOT_ESTABLISHED",
    selected_s_cvi_average = mean(selected$relevance_i_cvi), minimum_i_cvi_rule = threshold,
    reviewers = n, qualitative_evidence_supported = qualitative_ok,
    provenance = "Human qualifications/blinding/qualitative conclusions supplied by administrator; not independently authenticated.",
    real_psychometric_quality = "WITHHELD_NO_INDEPENDENT_RESPONSE_VALIDATION")
  write.csv(table, file.path(output_dir, "content-item-results.csv"), row.names = FALSE)
  saveRDS(status, file.path(output_dir, "content-assessment.rds")); print(status); invisible(status)
}

if (sys.nframe() == 0L) {
  flags <- commandArgs(trailingOnly = TRUE)
  if (any(!flags %in% c("--execute", "--confirm", "--study-budget"))) stop("Supported flags: --execute, --confirm, --study-budget.")
  run_semantica_selection_calibration(execute = "--execute" %in% flags,
    stage = if ("--confirm" %in% flags) "confirm" else "screen",
    budget = if ("--study-budget" %in% flags) "study" else "small")
}
