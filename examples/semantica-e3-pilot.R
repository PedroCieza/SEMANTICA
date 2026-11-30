# Run from the SEMANTICA project root. Sourcing defines functions only.
source("examples/semantica-benchmark-scenarios.R", local = TRUE)
source("examples/semantica-benchmark-runner.R", local = TRUE)
source("examples/semantica-benchmark-evaluate.R", local = TRUE)
source("examples/semantica-e3-sample-free.R", local = TRUE)

e3_sources <- function() {
  tools::md5sum(c("DESCRIPTION", "NAMESPACE", sort(list.files("R", "[.]R$", full.names = TRUE)),
    file.path("examples", c("semantica-e3-pilot.R", "semantica-benchmark-config.R",
      "semantica-benchmark-scenarios.R", "semantica-benchmark-inputs.R", "semantica-benchmark-runner.R",
      "semantica-benchmark-evaluate.R", "semantica-e3-sample-free.R"))))
}

e3_engineering_gate <- function() {
  path <- "semantica_runs/structural-consolidation-v2/qualification-final/gate-ledger.csv"
  if (!file.exists(path)) stop("The verified engineering ledger is missing.")
  ledger <- utils::read.csv(path, stringsAsFactors = FALSE)
  ids <- c("G0", "G1", "G2", "G7")
  ledger <- ledger[ledger$claim_scope == "synthetic_matched_reference_selection" &
    ledger$gate_id %in% ids, ]
  if (nrow(ledger) != length(ids) || !setequal(ledger$gate_id, ids) ||
      anyNA(ledger[c("status", "evidence_path", "evidence_md5", "source_fingerprint")]) ||
      !all(ledger$status == "pass") || !all(file.exists(ledger$evidence_path)) ||
      !identical(unname(tools::md5sum(ledger$evidence_path)), ledger$evidence_md5))
    stop("The required engineering evidence is missing, changed, or unresolved.")
  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  files <- c("DESCRIPTION", "NAMESPACE", sort(list.files("R", pattern = "[.]R$", full.names = TRUE)))
  current <- asNamespace("SEMANTICA")$.semantica_object_md5(tools::md5sum(files))
  if (!all(ledger$source_fingerprint == current))
    stop("Engineering evidence does not match the package source. Recheck the scoped gates.")
  unname(tools::md5sum(path))
}

e3_spec <- function(smoke = FALSE) {
  engineering_ledger_hash <- if (smoke) NULL else e3_engineering_gate()
  runtime <- benchmark_environment()
  runtime$packages[["SEMANTICA"]] <- read.dcf("DESCRIPTION", fields = "Version")[1L, 1L]
  scenarios <- c("clean", "correctly_grouped_weak", "misleading_geometry", "infeasible_duplicate")
  allocation <- data.frame(scenario = rep(scenarios, each = if (smoke) 1L else 4L))
  allocation$pool_id <- sprintf("%s-%02d", if (smoke) "smoke" else "e3-pilot", seq_len(nrow(allocation)))
  allocation$aco_seed <- seq_len(nrow(allocation)) + if (smoke) 83100L else 83200L
  list(protocol_id = if (smoke) "semantica-e3-engineering-smoke-v1" else "semantica-e3-bounded-pilot-v1",
    allocation_id = if (smoke) "smoke-streams-83101" else "pilot-streams-83201",
    allocation = allocation, streams = benchmark_streams(nrow(allocation), if (smoke) 83101L else 83201L),
    methods = c("exact", "deterministic", "aco"),
    caps = list(forms = 16L, ants = 4L, iterations = 4L, warmup = 1L,
      proposals = 20L, search_esem_jobs = 0L, final_esem_jobs = 1L,
      wall_seconds_per_attempt = 120L, development_n = 240L, provider_calls = 0L),
    population = list(latent_correlation = .30, strong_loading = c(.76, .86),
      weak_loading = c(.29, .38), misleading_rival_loading = .55, reference_loading = .85,
      minimum_intended_loading = .40),
    assessment = list(grader = "benchmark_external_evaluate; all items suitable and content passed",
      summary = "Counts and paired contrasts per scenario. No pilot-level qualification threshold.",
      expected_controls = "Clean and misleading: 16 legal, one adequate. Weak: 16 legal, zero adequate. Duplicate: zero legal.",
      technical_stop = "Pause dispatch on a cap, legality, or oracle mismatch, or on an operational failure. Preserve the attempt.",
      retries = "No replacement attempts. Resume dispatches only jobs that have never started.",
      continuation = "Review failures, coverage and cost before proposing larger qualification criteria."),
    sources = e3_sources(), environment = runtime,
    engineering_ledger_hash = engineering_ledger_hash, engineering_smoke = smoke)
}

e3_register <- function(directory, smoke = FALSE, proposal = NULL) {
  spec <- if (is.null(proposal)) e3_spec(smoke) else
    e3_rev2_spec(normalizePath(proposal, winslash = "/", mustWork = TRUE), smoke)
  if (!dir.create(directory, recursive = TRUE)) stop("Use a new registration directory.")
  if (anyNA(spec$sources)) stop("Incomplete source inventory. Start in the package root.")
  path <- file.path(directory, "protocol.rds")
  benchmark_save(spec, path)
  utils::write.csv(spec$allocation, file.path(directory, "allocation.csv"), row.names = FALSE)
  utils::write.csv(data.frame(path = names(spec$sources), md5 = unname(spec$sources)),
    file.path(directory, "source-hashes.csv"), row.names = FALSE)
  jsonlite::write_json(spec[setdiff(names(spec), c("streams", "sources"))],
    file.path(directory, "protocol.json"), pretty = TRUE, auto_unbox = TRUE)
  cat("Protocol fingerprint", unname(tools::md5sum(path)), "\n")
  print(spec$allocation, row.names = FALSE)
  attempts <- nrow(spec$allocation) * length(spec$methods)
  if (identical(spec$evidence_mode, "sample_free"))
    attempts <- attempts - sum(spec$allocation$role == "sentinel") * (length(spec$methods) - 1L)
  cat(sprintf("%d scheduled pools, %d attempts, %d seconds per attempt. Zero work dispatched.\n",
    nrow(spec$allocation), attempts, spec$caps$wall_seconds_per_attempt))
  invisible(spec)
}

e3_read <- function(directory) {
  path <- file.path(directory, "protocol.rds")
  spec <- readRDS(path)
  # This launcher accepts precisely its bounded v1 allocation and source snapshot.
  expected <- if (identical(spec$evidence_mode, "sample_free"))
    e3_rev2_spec(spec$proposal, isTRUE(spec$engineering_smoke)) else e3_spec(isTRUE(spec$engineering_smoke))
  if (!identical(spec, expected))
    stop("Protocol, source, or runtime differs from the registration. Re-register under a new directory.")
  list(spec = spec, hash = unname(tools::md5sum(path)))
}

e3_approve <- function(directory, hash, maintainer, methodologist) {
  registration <- e3_read(directory)
  if (identical(registration$spec$evidence_mode, "sample_free"))
    stop("Rev2 requires the common qualification receipts; historical pilot approval does not apply.")
  if (registration$spec$engineering_smoke || !identical(registration$hash, tolower(hash)) ||
      any(!nzchar(trimws(c(maintainer, methodologist)))))
    stop("Provide the registered pilot fingerprint and both approver names.")
  approval <- list(protocol_hash = registration$hash, maintainer = maintainer,
    methodologist = methodologist, date = as.character(as.Date(Sys.time(), tz = "America/Lima")),
    scope = "bounded synthetic pilot only")
  benchmark_save(approval, file.path(directory, "approval.rds"))
  utils::write.csv(as.data.frame(approval), file.path(directory, "approval.csv"), row.names = FALSE)
  cat("Pilot authorization recorded. Nothing dispatched. Extensive launch remains on HOLD.\n")
}

e3_make_pool <- function(spec, pool_index) {
  row <- spec$allocation[pool_index, ]
  benchmark_with_stream(spec$streams[[pool_index]], {
    factors <- setNames(lapply(c("A", "B"), function(f) list(description = paste("Synthetic domain", f),
      facets = setNames(as.list(letters[1:4]), letters[1:4]))), c("A", "B"))
    items <- expand.grid(Facet = letters[1:4], factor = names(factors), stringsAsFactors = FALSE)
    items <- items[rep(seq_len(nrow(items)), times = rep(c(2L, 2L, 1L, 1L), 2L)), ]
    rownames(items) <- NULL
    items$item_id <- sprintf("i%02d", seq_len(nrow(items)))
    items$item_text <- paste("Synthetic", items$factor, items$Facet, items$item_id)
    if (row$scenario == "infeasible_duplicate") {
      clash <- items$Facet == "d"
      items$item_text[clash] <- "Synthesized forced duplicate across domains"
    }
    f <- match(items$factor, names(factors))
    p <- nrow(items)
    g <- spec$population
    weak <- if (row$scenario == "correctly_grouped_weak") rep(TRUE, p) else
      duplicated(paste(items$factor, items$Facet))
    anchors <- c("refA", "refB")
    ids <- c(items$item_id, anchors)
    L <- matrix(0, p + 2L, 2L, dimnames = list(ids, names(factors)))
    L[cbind(seq_len(p), f)] <- ifelse(weak,
      runif(p, g$weak_loading[1], g$weak_loading[2]), runif(p, g$strong_loading[1], g$strong_loading[2]))
    if (row$scenario == "misleading_geometry") L[cbind(which(weak), 3L - f[weak])] <- g$misleading_rival_loading
    L[cbind(p + 1:2, 1:2)] <- g$reference_loading
    Phi <- matrix(g$latent_correlation, 2L, 2L, dimnames = list(names(factors), names(factors)))
    diag(Phi) <- 1
    shared <- L %*% Phi %*% t(L)
    theta <- diag(1 - diag(shared))
    dimnames(theta) <- list(ids, ids)
    intended <- L[cbind(seq_len(p), f)]
    rival <- L[cbind(seq_len(p), 3L - f)]
    truth <- list(schema = "benchmark-truth-1", Sigma = shared + theta,
      Lambda = L, Phi = Phi, Theta = theta,
      truth_suitable = setNames(intended >= g$minimum_intended_loading & intended > abs(rival), items$item_id),
      scoring_keys = setNames(rep(1, p), items$item_id),
      content = setNames(rep("pass", p), items$item_id))
    # Controlled geometry remains descriptive. The alternate items in the
    # misleading scenario project more strongly onto their assigned domain.
    strength <- if (row$scenario == "misleading_geometry") ifelse(weak, .8, .5) else rep(.6, p)
    geometry <- cbind(outer(f, 1:2, "==") * strength, diag(sqrt(1 - strength^2)))
    similarity <- tcrossprod(geometry)
    dimnames(similarity) <- list(items$item_id, items$item_id)
    responses <- benchmark_truth_sample(truth, spec$caps$development_n, parallel::nextRNGSubStream(spec$streams[[pool_index]]))$responses
    task <- list(items = items, factors = factors, selected_counts = c(A = 4L, B = 4L))
    list(selection = list(task = task, similarity = similarity, development = responses,
      anchors = as.list(setNames(anchors, names(factors)))), truth = truth)
  })
}

e3_child <- function(root, selection_file, selection_md5, method, caps, seed, destination,
    evidence_mode = NULL, evaluator = NULL, sentinel = FALSE, expected_sources = NULL) {
  withr::local_envvar(c(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1"))
  setwd(root)
  if (!is.null(expected_sources) && !identical(tools::md5sum(names(expected_sources)), expected_sources))
    stop("The worker sources differ from the frozen Rev2 registration.")
  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  if (!identical(unname(tools::md5sum(selection_file)), selection_md5)) stop("Selection input integrity mismatch.")
  x <- readRDS(selection_file)
  if (identical(evidence_mode, "sample_free")) {
    source("examples/semantica-e3-pilot.R", local = TRUE, encoding = "UTF-8")
    start <- proc.time()[["elapsed"]]
    outcome <- tryCatch(e3_rev2_select(x, method, caps, seed, destination, evaluator, sentinel),
      error = function(e) list(status = if (inherits(e, "semantica_error_preaco_infeasible"))
        "infeasible" else "error", condition_class = class(e), message = conditionMessage(e),
        seconds = proc.time()[["elapsed"]] - start))
    benchmark_save(outcome, file.path(destination, "outcome.rds"))
    return(invisible(NULL))
  }
  stopifnot(setequal(names(x), c("task", "similarity", "development", "anchors")))
  panel <- SEMANTICA::semantica_reference_evidence(x$anchors, data = x$development,
    source = "Synthetic development sample", source_family = "synthetic",
    method = "Disjoint reference composites", justification = "Frozen paired solver pilot")
  df <- x$task$items
  df$ID <- df$item_id
  df$Dimension <- df$factor
  df$item <- df$item_text
  options(SEMANTICA.candidate_trace_dir = file.path(destination, "trace"))
  start <- proc.time()[["elapsed"]]
  ans <- tryCatch(SEMANTICA::ACO_with_ESEM(x$similarity, df, i.per.f = x$task$selected_counts,
    reference_evidence = panel, reference_search = list(solver = method, max_forms = caps$forms),
    redundancy = SEMANTICA::semantica_redundancy_policy(), facet_constraint_mode = "presence",
    preaco_min_slack = 0L, preaco_feasibility_action = "stop", elite_k = caps$forms,
    ants = caps$ants, max.iter = caps$iterations, max_total_iter = caps$iterations,
    dfi_warmup_iters = caps$warmup, run_esem_during_search = FALSE, esem_weight = 0,
    max_esem_fits = 1L, dfi_mode = "heuristic_semantic", final_equivtest = FALSE,
    semantic_n_sensitivity = FALSE, validation_n_diagnostic = FALSE, pfa_mode = "off",
    use_parallel = FALSE, n.cores = 1L, full_esem_iter_max = 250L, seed = seed, verbose = FALSE),
    error = identity)
  if (inherits(ans, "error")) {
    outcome <- list(status = if (inherits(ans, "semantica_error_preaco_infeasible")) "infeasible" else "error",
      message = conditionMessage(ans), condition_class = class(ans))
  } else {
    resource <- ans$evaluation_telemetry
    reference <- ans$reference_selection
    traces <- list.files(file.path(destination, "trace"), "\\.jsonl$", full.names = TRUE)
    events <- unlist(lapply(traces, readLines, warn = FALSE), use.names = FALSE)
    events <- lapply(events, jsonlite::fromJSON)
    scored <- Filter(function(x) identical(x$event, "proposal_scored"), events)
    keys <- unique(vapply(scored, function(x) if (is.null(x$form_key)) NA_character_ else x$form_key, character(1)))
    proposal_slots <- if (method == "aco") caps$ants * (caps$warmup + ans$total_iterations) else 0L
    final_jobs <- resource$archive_esem_fits_started + resource$final_esem_fits_started
    outcome <- list(status = "completed", iterations = ans$total_iterations,
      visited = reference$observed_forms, assessment = reference$assessment,
      shortlist = reference$shortlist, recommended = reference$recommended_items,
      provisional = reference$provisional_items, eligible_items = ans$eligible_items,
      decision = reference$status, scored_keys = keys[!is.na(keys)],
      trace_complete = length(scored) == proposal_slots && !anyNA(keys),
      proposal_slots = proposal_slots, search_esem = resource$esem_fits_started, final_esem = final_jobs,
      cap_breach = ans$total_iterations > caps$iterations || proposal_slots > caps$proposals ||
        isTRUE(reference$assessment$traversed > caps$forms) ||
        resource$esem_fits_started > caps$search_esem_jobs || final_jobs > caps$final_esem_jobs)
  }
  outcome$seconds <- proc.time()[["elapsed"]] - start
  asNamespace("SEMANTICA")$.semantica_checkpoint_save(outcome, file.path(destination, "sealed-result.rds"))
  # The existing supervisor commits a terminal outcome if the worker times out.
  saveRDS(outcome, file.path(destination, "outcome.tmp"))
  if (!file.rename(file.path(destination, "outcome.tmp"), file.path(destination, "outcome.rds")))
    stop("Could not commit the worker outcome.")
  invisible(NULL)
}

e3_oracle <- function(task, truth, cap) {
  groups <- split(task$items$item_id, interaction(task$items$factor, task$items$Facet, drop = TRUE))
  stopifnot(prod(lengths(groups)) <= cap)
  grid <- expand.grid(groups, KEEP.OUT.ATTRS = FALSE, stringsAsFactors = FALSE)
  forms <- lapply(seq_len(nrow(grid)), function(i) unname(unlist(grid[i, ])))
  legal <- vapply(forms, function(ids) !anyDuplicated(task$items$item_text[match(ids, task$items$item_id)]), logical(1))
  forms <- forms[legal]
  setNames(vapply(forms, function(ids) {
    benchmark_external_evaluate(list(selected_ids = ids), task, truth)$external_adequacy
  }, logical(1)), vapply(forms, e3_key, character(1)))
}

e3_key <- function(ids) paste(sort(ids, method = "radix"), collapse = "|")

e3_grade <- function(row, method, selection, truth, outcome, caps, controller_seconds) {
  oracle <- e3_oracle(selection$task, truth, caps$forms)
  returned <- vapply(outcome$shortlist, e3_key, character(1))
  scored <- oracle[intersect(names(oracle), outcome$scored_keys)]
  admitted <- vapply(strsplit(names(oracle), "|", fixed = TRUE),
    function(ids) all(ids %in% unlist(outcome$eligible_items, use.names = FALSE)), logical(1))
  completed <- identical(outcome$status, "completed")
  supported <- any(oracle)
  recommended <- length(outcome$recommended) > 0L
  evaluated <- completed || identical(outcome$status, "infeasible")
  legal <- if (completed) length(returned) > 0L && all(returned %in% names(oracle)) &&
    length(outcome$provisional) > 0L && e3_key(outcome$provisional) %in% returned &&
    (!recommended || e3_key(outcome$recommended) %in% returned) else NA
  adequate <- if (completed && legal) any(oracle[returned]) else if (evaluated) FALSE else NA
  expected_legal <- if (row$scenario == "infeasible_duplicate") 0L else caps$forms
  mismatch <- (completed && !isTRUE(legal)) || (identical(outcome$status, "infeasible") && length(oracle) > 0L) ||
    (completed && method == "exact" && (!isTRUE(outcome$assessment$assessment_complete) || outcome$visited != length(oracle))) ||
    length(oracle) != expected_legal
  expected_support <- row$scenario %in% c("clean", "misleading_geometry")
  mismatch <- mismatch || sum(oracle) != as.integer(expected_support)
  data.frame(pool_id = row$pool_id, scenario = row$scenario, method = method,
    status = outcome$status, legal_forms = length(oracle), adequate_forms = sum(oracle),
    adequate_admitted = if (completed) sum(oracle[admitted]) else NA_integer_,
    adequate_proposed = if (completed && method == "aco" && isTRUE(outcome$trace_complete)) sum(scored) else NA_integer_,
    adequate_shortlisted = if (completed && legal) sum(oracle[unique(returned)]) else NA_integer_,
    adequate_return = adequate, recommended = if (evaluated) recommended else NA,
    adequate_provisional = if (completed && legal) isTRUE(oracle[[e3_key(outcome$provisional)]]) else
      if (evaluated) FALSE else NA,
    false_advance = if (completed && recommended && legal) !isTRUE(oracle[[e3_key(outcome$recommended)]]) else
      if (evaluated) FALSE else NA,
    deferred_with_adequate_alternative = if (evaluated) supported && !recommended else NA,
    visited = if (completed) outcome$visited else NA_integer_,
    proposal_slots = if (completed) outcome$proposal_slots else NA_integer_,
    search_esem = if (completed) outcome$search_esem else NA_integer_,
    final_esem = if (completed) outcome$final_esem else NA_integer_,
    solver_seconds = outcome$seconds, controller_seconds = controller_seconds,
    protocol_breach = mismatch || isTRUE(outcome$cap_breach),
    pause = mismatch || isTRUE(outcome$cap_breach) || !evaluated)
}

e3_pool_files <- function(pool, spec, i, protocol_hash) {
  files <- file.path(pool, c("selection.rds", "truth.rds"))
  manifest <- file.path(pool, "input-manifest.rds")
  if (!file.exists(manifest)) {
    if (any(file.exists(files))) stop("Incomplete pool preparation. Preserve files and review before continuing.")
    inputs <- if (identical(spec$evidence_mode, "sample_free")) e3_rev2_make_pool(spec$allocation[i, ]) else
      e3_make_pool(spec, i)
    benchmark_save(inputs$selection, files[1])
    benchmark_save(inputs$truth, files[2])
    benchmark_save(list(protocol = protocol_hash, hashes = tools::md5sum(files)), manifest)
  }
  sealed <- readRDS(manifest)
  if (!identical(sealed$protocol, protocol_hash) || !identical(sealed$hashes, tools::md5sum(files)))
    stop("Frozen pool inputs differ from their manifest.")
  files
}

e3_run <- function(directory, max_new = 48L, smoke = FALSE, qualification_dir = NULL) {
  if (!is.finite(max_new) || max_new < 1L || max_new != floor(max_new) || max_new > 48L)
    stop("max_new must be an integer in 1..48.")
  registration <- e3_read(directory)
  spec <- registration$spec
  sample_free <- identical(spec$evidence_mode, "sample_free")
  if (!identical(spec$engineering_smoke, smoke)) stop("Use the matching run mode for the registration.")
  if (sample_free && !smoke)
    e3_rev2_preflight(registration, qualification_dir)
  if (!sample_free && !smoke) {
    approval <- file.path(directory, "approval.rds")
    if (!file.exists(approval)) stop("Pilot execution is on HOLD pending its recorded approval.")
    signed <- readRDS(approval)
    if (!identical(signed$protocol_hash, registration$hash) ||
        !identical(signed$scope, "bounded synthetic pilot only") ||
        any(!vapply(signed[c("maintainer", "methodologist")], function(x)
          is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x)), logical(1))))
      stop("Approval does not match the registered pilot.")
  }
  directory <- normalizePath(directory, winslash = "/")
  lock <- file.path(directory, "running.lock")
  if (!dir.create(lock)) stop("Run is locked. Verify any prior worker has exited before recovery.")
  on.exit({
    target <- normalizePath(lock, winslash = "/", mustWork = FALSE)
    if (identical(dirname(target), directory) && identical(basename(target), "running.lock") &&
        dir.exists(target) && !length(list.files(target, all.files = TRUE, no.. = TRUE)))
      unlink(target, recursive = TRUE)
  }, add = TRUE)
  withr::local_envvar(c(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1", MKL_NUM_THREADS = "1"))
  if (file.exists(file.path(directory, "paused.rds"))) stop("Dispatch paused after a protocol breach. Inspect the recorded attempt.")
  count <- 0L
  for (i in seq_len(nrow(spec$allocation))) {
    row <- spec$allocation[i, ]
    pool <- file.path(directory, "pools", row$pool_id)
    selection <- file.path(pool, "selection.rds")
    truth <- file.path(pool, "truth.rds")
    sentinel <- sample_free && identical(row$role, "sentinel")
    for (method in if (sentinel) "aco" else spec$methods) {
      job <- file.path(pool, method)
      grades <- file.path(job, "grade.rds")
      if (file.exists(grades)) {
        if (isTRUE(readRDS(grades)$pause)) stop("A prior paused attempt prevents further dispatch.")
        next
      }
      if (count >= max_new) return(invisible(e3_report(directory)))
      e3_pool_files(pool, spec, i, registration$hash)
      destination <- file.path(job, "outcome.rds")
      receipt <- file.path(job, "controller-receipt.rds")
      if (!file.exists(destination)) {
        started <- file.path(job, "started.rds")
        if (file.exists(started)) stop("An unfinished started attempt requires review. No retry dispatched.")
        benchmark_save(list(protocol = registration$hash, method = method, pool = row$pool_id), started)
        start <- proc.time()[["elapsed"]]
        benchmark_supervise(e3_child, list(root = normalizePath(".", winslash = "/"), selection_file = selection,
          selection_md5 = unname(tools::md5sum(selection)), method = method, caps = spec$caps,
          seed = row$aco_seed, destination = job, evidence_mode = spec$evidence_mode,
          evaluator = spec$evaluator, sentinel = sentinel,
          expected_sources = if (sample_free) spec$sources else NULL), job, spec$caps$wall_seconds_per_attempt)
        benchmark_save(list(seconds = proc.time()[["elapsed"]] - start,
          outcome_md5 = unname(tools::md5sum(destination))), receipt)
        count <- count + 1L
      }
      timing <- if (file.exists(receipt)) readRDS(receipt) else
        list(seconds = NA_real_, outcome_md5 = unname(tools::md5sum(destination)))
      if (!identical(timing$outcome_md5, unname(tools::md5sum(destination))))
        stop("Committed outcome differs from its controller receipt.")
      if (sample_free && !identical(e3_sources(), spec$sources)) {
        benchmark_save(list(status = "source_changed", pool_id = row$pool_id, method = method),
          file.path(directory, "paused.rds"))
        stop("The Rev2 sources changed before grading; the attempt is preserved.")
      }
      e3_pool_files(pool, spec, i, registration$hash)
      outcome <- readRDS(destination)
      selection_data <- readRDS(selection)
      truth_data <- readRDS(truth)
      if (sample_free) {
        exact_legal <- NULL
        if (!sentinel && method != "exact") {
          exact <- file.path(pool, "exact", "outcome.rds")
          exact_receipt <- readRDS(file.path(pool, "exact", "controller-receipt.rds"))
          if (!identical(exact_receipt$outcome_md5, unname(tools::md5sum(exact))))
            stop("The exact observable census differs from its controller receipt.")
          exact_legal <- readRDS(exact)$audited_legal
        }
        grade <- e3_rev2_grade(row, method, selection_data, truth_data, outcome, spec$caps, timing$seconds, exact_legal)
      } else {
        grade <- e3_grade(row, method, selection_data, truth_data, outcome, spec$caps, timing$seconds)
      }
      benchmark_save(grade, grades)
      if (isTRUE(grade$pause)) {
        benchmark_save(grade, file.path(directory, "paused.rds"))
        e3_report(directory)
        stop("Pilot paused on a protocol breach or operational failure. The attempt remains in the record.")
      }
    }
  }
  invisible(e3_report(directory))
}

e3_report <- function(directory) {
  spec <- readRDS(file.path(directory, "protocol.rds"))
  cells <- merge(spec$allocation[c("pool_id", "scenario")], data.frame(method = spec$methods), by = NULL)
  if (identical(spec$evidence_mode, "sample_free"))
    cells <- cells[!cells$pool_id %in% spec$allocation$pool_id[spec$allocation$role == "sentinel"] |
      cells$method == "aco", ]
  rows <- lapply(seq_len(nrow(cells)), function(i) {
    key <- cells[i, ]
    path <- file.path(directory, "pools", key$pool_id, key$method, "grade.rds")
    if (file.exists(path)) readRDS(path) else cbind(key, status = "pending")
  })
  columns <- unique(unlist(lapply(rows, names)))
  rows <- lapply(rows, function(row) {
    row[setdiff(columns, names(row))] <- NA
    row[columns]
  })
  attempts <- do.call(rbind, rows)
  utils::write.csv(attempts, file.path(directory, "attempts.csv"), row.names = FALSE)
  cat("Extensive launch remains on HOLD. Attempt status\n")
  print(with(attempts, table(status, method)))
  if (all(c("legal_forms", "adequate_return") %in% names(attempts))) {
    summary <- do.call(rbind, lapply(split(attempts, list(attempts$scenario, attempts$method), drop = TRUE), function(x) {
      data.frame(scenario = x$scenario[1], method = x$method[1], scheduled = nrow(x),
        pending = sum(x$status == "pending"), adequate_return = sum(x$adequate_return %in% TRUE),
        adequate_provisional = sum(x$adequate_provisional %in% TRUE),
        adequate_legal_pool = sum(x$adequate_forms > 0L, na.rm = TRUE),
        feasible_zero_support_pool = sum(x$legal_forms > 0L & x$adequate_forms == 0L, na.rm = TRUE),
        unavailable_return = sum(is.na(x$adequate_return) & x$status != "pending"),
        false_advance = sum(x$false_advance %in% TRUE),
        false_advance_zero_support = sum(x$false_advance %in% TRUE & x$legal_forms > 0L & x$adequate_forms == 0L, na.rm = TRUE),
        deferred_with_adequate_alternative = sum(x$deferred_with_adequate_alternative %in% TRUE),
        solver_seconds = sum(x$solver_seconds, na.rm = TRUE), controller_seconds = sum(x$controller_seconds, na.rm = TRUE))
    }))
    utils::write.csv(summary, file.path(directory, "summary.csv"), row.names = FALSE)
    metrics <- c("adequate_return", "adequate_provisional")
    exact <- attempts[attempts$method == "exact", c("pool_id", metrics)]
    pairs <- attempts[attempts$method != "exact", c("pool_id", "scenario", "method", metrics)]
    at <- match(pairs$pool_id, exact$pool_id)
    pairs$exact_adequate_return <- exact$adequate_return[at]
    pairs$paired_difference <- as.integer(pairs$adequate_return) - as.integer(pairs$exact_adequate_return)
    pairs$exact_adequate_provisional <- exact$adequate_provisional[at]
    pairs$paired_provisional_difference <- as.integer(pairs$adequate_provisional) - as.integer(pairs$exact_adequate_provisional)
    utils::write.csv(pairs, file.path(directory, "paired-contrasts.csv"), row.names = FALSE)
  }
  invisible(attempts)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(TRUE)
  if (length(args) < 2L) stop("Usage: Rscript --vanilla examples/semantica-e3-pilot.R plan|smoke|approve|run|report|rev2-plan|rev2-smoke DIRECTORY [PROPOSAL]")
  action <- args[[1L]]
  directory <- args[[2L]]
  switch(action,
    plan = e3_register(directory),
    smoke = { e3_register(directory, smoke = TRUE); e3_run(directory, smoke = TRUE) },
    `rev2-plan` = {
      if (length(args) != 3L) stop("rev2-plan requires DIRECTORY PROPOSAL.")
      e3_register(directory, proposal = args[3L])
    },
    `rev2-smoke` = {
      if (length(args) != 3L) stop("rev2-smoke requires DIRECTORY PROPOSAL.")
      e3_register(directory, smoke = TRUE, proposal = args[3L])
      e3_run(directory, smoke = TRUE)
    },
    approve = {
      if (length(args) != 5L) stop("approve requires DIRECTORY HASH MAINTAINER METHODOLOGIST")
      e3_approve(directory, args[[3L]], args[[4L]], args[[5L]])
    },
    run = e3_run(directory, max_new = if (length(args) > 2L) as.numeric(args[[3L]]) else 48L,
      qualification_dir = if (length(args) > 3L) args[[4L]] else NULL),
    report = e3_report(directory),
    stop("Unknown action. Use plan, smoke, approve, run, or report."))
}
