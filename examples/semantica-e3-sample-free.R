# Rev2 extension sourced by semantica-e3-pilot.R. The historical arm retains
# its own protocol, reference evidence and approvals.
e3_rev2_spec <- function(proposal, smoke = FALSE) {
  files <- file.path(proposal, c("proposal-bindings.json", "allocation.csv", "acceptance-policy.json"))
  hashes <- tools::md5sum(files)
  if (anyNA(hashes)) stop("The Rev2 allocation or policy is missing.")
  manifest <- jsonlite::read_json(files[1L])
  for (path in files[-1L]) {
    observed <- digest::digest(file = path, algo = "sha256")
    if (!identical(observed, manifest$artifact_sha256[[basename(path)]]))
      stop("The Rev2 proposal changed after it was bound.")
  }
  policy <- jsonlite::read_json(files[3L], simplifyVector = TRUE)$fields
  limits <- policy$max_confirmation_cases
  allocation <- read.csv(files[2L], stringsAsFactors = FALSE)
  allocation <- subset(allocation, stage == "E3")
  allocation <- data.frame(pool_id = allocation$case_id, scenario = allocation$scenario,
    role = allocation$role, aco_seed = allocation$seed, stringsAsFactors = FALSE)
  if (anyNA(allocation) || anyDuplicated(allocation$pool_id) || anyDuplicated(allocation$aco_seed) ||
      any(!grepl("^[A-Za-z0-9_-]+$", allocation$pool_id)) ||
      !setequal(allocation$scenario, policy$scenario_families$E3) ||
      sum(allocation$role == "confirmation") != limits$E3_independent_pools ||
      sum(allocation$role == "sentinel") != limits$E3_full_size_sentinels)
    stop("The proposed E3 allocation is invalid.")
  if (smoke) {
    families <- c("clean_positive", "correctly_grouped_weak_negative", "infeasible_duplicate_negative")
    allocation <- data.frame(pool_id = paste0("rev2-fixture-", seq_along(families)),
      scenario = families, role = "development", aco_seed = 98101:98103)
  }
  caps <- list(forms = 81L, ants = if (smoke) 2L else 8L,
    iterations = if (smoke) 1L else policy$max_iterations$E3, warmup = 0L,
    proposals = policy$max_proposals$E3_per_ACO_pool, search_esem_jobs = policy$max_search_fits$E3,
    final_esem_jobs = policy$max_final_fits$E3_per_native_selector_attempt,
    wall_seconds_per_attempt = policy$max_attempt_seconds$E3_selector, provider_calls = 0L)
  if (caps$ants * caps$iterations > caps$proposals || caps$search_esem_jobs != 0L)
    stop("The Rev2 policy cannot enforce the registered native search budget.")
  runtime <- benchmark_environment()
  runtime$packages[["SEMANTICA"]] <- read.dcf("DESCRIPTION", fields = "Version")[1L, 1L]
  list(protocol_id = if (smoke) "e3-rev2-engineering-fixture" else "e3-rev2-sample-free-proposal",
    evidence_mode = "sample_free", proposal = proposal, proposal_inputs = unname(hashes),
    allocation = allocation, methods = c("exact", "aco", "greedy", "random"),
    caps = caps, evaluator = policy$numerical_tolerances$PFA_candidate,
    sources = e3_sources(), environment = runtime, engineering_smoke = smoke)
}

# Check the common qualification records before even creating a worker lock.
# The launch decision for the main study is independent of this bounded E3 run.
e3_rev2_preflight <- function(registered, qualification_dir) {
  hold <- function(reason) stop("Rev2 scientific E3 is on HOLD. ", reason, call. = FALSE)
  if (is.null(qualification_dir) || !dir.exists(qualification_dir))
    hold("Supply the frozen PRE-MC registration and receipts.")
  read_record <- function(name, read) {
    path <- file.path(qualification_dir, name)
    if (!file.exists(path)) hold(paste("Missing", name))
    tryCatch(read(path), error = function(e) hold(paste("Unreadable", name)))
  }
  sha <- function(path) digest::digest(file = path, algo = "sha256")
  read_json <- function(path) jsonlite::read_json(path, simplifyVector = TRUE)
  registration <- read_record("registration.json", read_json)
  policy <- read_record("acceptance-policy.json", read_json)
  approval <- read_record("owner-approval.json", read_json)
  manifest <- file.path(registered$spec$proposal, "proposal-bindings.json")
  protocol_hash <- sha(file.path(qualification_dir, "registration.json"))
  policy_hash <- sha(file.path(qualification_dir, "acceptance-policy.json"))
  approved <- read_json(manifest)$artifact_sha256
  proposal <- file.path(registered$spec$proposal, "acceptance-policy.json")
  proposed_fields <- read_json(proposal)$fields
  # Approval and deployment identities are filled during qualification.
  # The proposed scientific design and limits must remain byte-equivalent
  # after JSON decoding, including the fixed E3 evaluator.
  design_fields <- setdiff(names(proposed_fields), c("judge_models", "review_approval", "protocol_approval"))
  if (!isTRUE(registration$frozen) || !isTRUE(policy$frozen) ||
      !isTRUE(approval$authority$bounded_rev2_scope_approved) ||
      !is.character(approval$approval_ref) || length(approval$approval_ref) != 1L ||
      is.na(approval$approval_ref) || !nzchar(approval$approval_ref) ||
      !identical(registration$approval_ref, approval$approval_ref) ||
      !identical(approval$proposal_manifest_sha256, sha(manifest)) ||
      !identical(approval$acceptance_policy_proposal_sha256, approved[["acceptance-policy.json"]]) ||
      !identical(registration$policy_hash, policy_hash) ||
      !identical(registration$confirmation$e3_plan_md5, registered$hash) ||
      !setequal(names(policy$fields), names(proposed_fields)) ||
      !identical(policy$fields[design_fields], proposed_fields[design_fields]))
    hold("The executable protocol, approved limits or E3 schedule differ.")
  source_files <- read_record("source-files.csv", function(path) read.csv(path, stringsAsFactors = FALSE))
  if (!all(c("path", "md5") %in% names(source_files)) || anyDuplicated(source_files$path) ||
      !identical(unname(tools::md5sum(source_files$path)), source_files$md5) ||
      !all(names(registered$spec$sources) %in% source_files$path))
    hold("The qualified source files are stale or incomplete.")
  hexaco <- new.env()
  source("examples/hexaco-execution-specification.R", local = hexaco, encoding = "UTF-8")
  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  source_hash <- hexaco$hexaco_deployment_fingerprint(setNames(source_files$md5, source_files$path))
  if (!identical(source_hash, registration$source_hash)) hold("The source fingerprint differs.")
  ledger <- read_record("task-ledger.csv", function(path) read.csv(path, stringsAsFactors = FALSE))
  required <- sprintf("PRE-MC-%02d", c(1L, 2L, 8:12))
  if (!all(c("task_id", "status", "source_hash", "protocol_hash", "output_paths") %in% names(ledger)) ||
      anyDuplicated(ledger$task_id) || !all(required %in% ledger$task_id))
    hold("The prerequisite task ledger is incomplete.")
  records <- ledger[match(required, ledger$task_id), ]
  if (!isTRUE(all(records$status == "PASS" & records$source_hash == source_hash &
      records$protocol_hash == protocol_hash & nzchar(records$output_paths))) ||
      !all(file.exists(file.path(qualification_dir, unlist(strsplit(records$output_paths, ";", fixed = TRUE))))))
    hold("Required qualification receipts are missing, stale, or failed.")
  receipt <- read_record("representation-receipt.rds", readRDS)
  fields <- c("scope", "model_revision", "instruction_hash", "preprocessing_hash",
    "transform_hash", "reference_corpus_hash", "evaluator_hash")
  binding <- registration$confirmation$representation
  if (!identical(receipt$status, "pass") || !identical(receipt$protocol_hash, protocol_hash) ||
      !is.list(binding) || !all(fields %in% names(binding)) ||
      any(vapply(binding[fields], is.null, logical(1L))) ||
      !identical(receipt[fields], binding[fields]) ||
      is.null(receipt$input_hash) || !length(receipt$evidence_refs))
    hold("The E1 receipt does not bind the qualified representation to this protocol.")
  invisible(TRUE)
}

e3_rev2_make_pool <- function(row) {
  stream <- benchmark_streams(1L, row$aco_seed)[[1L]]
  benchmark_with_stream(stream, {
    sentinel <- identical(row$role, "sentinel")
    k <- if (sentinel) 6L else 2L
    groups <- LETTERS[seq_len(k)]
    facets <- letters[1:4]
    factors <- setNames(lapply(groups, function(f) list(description = paste("Planted domain", f),
      facets = setNames(as.list(facets), facets))), groups)
    slots <- expand.grid(Facet = facets, factor = groups, stringsAsFactors = FALSE)
    counts <- if (sentinel) rep(10L, nrow(slots)) else rep(c(3L, 3L, 1L, 1L), k)
    items <- slots[rep(seq_len(nrow(slots)), counts), ]
    p <- nrow(items)
    ids <- sprintf("i%03d", sample.int(p))
    items$item_id <- ids
    items$item_text <- paste("Synthetic item", ids)
    f <- match(items$factor, groups)
    rival <- f %% k + 1L
    alternate <- duplicated(paste(items$factor, items$Facet))
    scenario <- row$scenario
    weak <- alternate | scenario == "correctly_grouped_weak_negative"
    loading <- ifelse(weak, runif(p, .29, .38), runif(p, .76, .86))
    L <- matrix(0, p, k, dimnames = list(ids, groups))
    L[cbind(seq_len(p), f)] <- loading
    if (scenario == "cross_loaded_positive") L[cbind(seq_len(p), rival)] <- ifelse(weak, .65, .18)
    if (scenario == "merged_negative") {
      L[,] <- 0
      L[, 1L] <- .7
    }
    if (scenario == "absent_signal_negative") L[,] <- 0
    Phi <- matrix(if (scenario == "correlated_distinct_positive") .65 else .30, k, k,
      dimnames = list(groups, groups))
    diag(Phi) <- 1
    shared <- L %*% Phi %*% t(L)
    stopifnot(all(diag(shared) < 1))
    residual <- diag(1 - diag(shared))
    dimnames(residual) <- list(ids, ids)
    intended <- L[cbind(seq_len(p), f)]
    rivals <- abs(L)
    rivals[cbind(seq_len(p), f)] <- 0
    suitable <- intended >= .40 & intended > apply(rivals, 1L, max)

    strength <- ifelse(weak, runif(p, .33, .39), runif(p, .74, .82))
    if (scenario == "misleading_geometry_positive") strength <- ifelse(weak, .93, .45)
    if (scenario == "correctly_grouped_weak_negative") strength[] <- .65
    represented <- if (scenario == "merged_negative") rep(1L, p) else f
    if (scenario == "absent_signal_negative") strength[] <- 0
    geometry <- cbind(outer(represented, seq_len(k), "==") * strength,
      diag(sqrt(1 - strength^2)))
    if (scenario == "correlated_distinct_positive") {
      geometry <- cbind(geometry, .35)
      geometry <- geometry / sqrt(rowSums(geometry^2))
    }
    if (scenario == "cross_loaded_positive") {
      geometry[cbind(seq_len(p), rival)] <- ifelse(weak, .4, .15)
      geometry <- geometry / sqrt(rowSums(geometry^2))
    }
    if (scenario == "infeasible_duplicate_negative") {
      forced <- which(items$factor %in% groups[1:2] & items$Facet == facets[4L])
      items$item_text[forced] <- "Synthetic forced cross-domain duplicate"
      geometry[forced, ] <- geometry[rep(forced[1L], length(forced)), ]
    }
    similarity <- tcrossprod(geometry)
    diag(similarity) <- 1
    dimnames(similarity) <- list(ids, ids)
    order <- sample.int(p)
    items <- items[order, ]
    rownames(items) <- NULL
    task <- list(items = items, factors = factors, selected_counts = setNames(rep(4L, k), groups))
    list(selection = list(task = task, similarity = similarity),
      truth = list(schema = "benchmark-truth-1", Lambda = L, Phi = Phi, Theta = residual,
        Sigma = shared + residual, content = setNames(rep("pass", p), ids),
        truth_suitable = setNames(suitable, ids), scoring_keys = setNames(rep(1, p), ids)))
  })
}

e3_rev2_forms <- function(task, cap) {
  groups <- split(task$items$item_id, interaction(task$items$factor, task$items$Facet, drop = TRUE))
  if (sum(log(lengths(groups))) > log(cap) + 1e-12)
    stop("The declared form census exceeds the Rev2 cap.")
  grid <- expand.grid(lapply(groups, sort, method = "radix"), KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE)
  forms <- lapply(seq_len(nrow(grid)), function(i) unname(unlist(grid[i, ])))
  setNames(forms, vapply(forms, e3_key, character(1L)))
}

e3_rev2_select <- function(selection, method, caps, seed, destination, evaluator, sentinel) {
  stopifnot(identical(names(selection), c("task", "similarity")),
    method %in% c("exact", "aco", "greedy", "random"), !sentinel || method == "aco")
  task <- selection$task
  df <- transform(task$items, ID = item_id, Dimension = factor, item = item_text)
  matrix <- selection$similarity
  args <- list(cosine_sim_matrix = matrix, df = df, i.per.f = task$selected_counts,
    redundancy = SEMANTICA::semantica_redundancy_policy(), facet_constraint_mode = "presence",
    preaco_min_slack = 0L, preaco_feasibility_action = "stop", psychometric_guard_action = "report_only",
    run_esem_during_search = FALSE, esem_weight = 0, pfa_mode = "off", dfi_warmup_iters = 0L,
    dfi_mode = "heuristic_semantic", final_equivtest = FALSE, final_structure_repair = FALSE,
    final_selection_mode = "scalar", semantic_n_sensitivity = FALSE, validation_n_diagnostic = FALSE,
    use_parallel = FALSE, n.cores = 1L, seed = seed, verbose = FALSE)
  start <- proc.time()[["elapsed"]]
  if (method == "aco") {
    trace_dir <- file.path(destination, "trace")
    withr::local_options(list(SEMANTICA.candidate_trace_dir = trace_dir))
    fit <- do.call(SEMANTICA::ACO_with_ESEM, c(args, list(ants = caps$ants,
      max.iter = caps$iterations, max_total_iter = caps$iterations, max_esem_fits = 1L)))
    ids <- fit$best_items
    telemetry <- fit$evaluation_telemetry
    search_fits <- telemetry$esem_fits_started
    final_fits <- telemetry$archive_esem_fits_started + telemetry$final_esem_fits_started
    slots <- caps$ants * fit$total_iterations
    trace <- lapply(unlist(lapply(list.files(trace_dir, "[.]jsonl$", full.names = TRUE),
      readLines, warn = FALSE), use.names = FALSE), jsonlite::fromJSON)
    scored <- Filter(function(event) identical(event$event, "proposal_scored"), trace)
    scored_keys <- unique(vapply(scored, function(event) event$form_key, character(1L)))
    archived_keys <- vapply(fit$elite_archive_items, e3_key, character(1L))
    eligible <- fit$eligible_items
    audited_legal <- NULL
    tied <- FALSE
  } else {
    forms <- e3_rev2_forms(task, caps$forms)
    audit <- do.call(SEMANTICA::semantica_audit_solutions, c(args, list(solutions = forms,
      stage = "proposal", execute = TRUE, max_forms = caps$forms, max_new_esem_fits = 0L)))
    legal <- audit$results[audit$results$native_legal, , drop = FALSE]
    if (!nrow(legal)) stop("Native admission reported no auditable legal forms.")
    if (any(!is.finite(legal$proposal_score))) stop("Observable scores are unavailable for legal forms.")
    scores <- setNames(legal$proposal_score, legal$solution_id)
    candidates <- forms[names(scores)]
    ranked <- order(-scores, names(scores), method = "radix")
    chosen <- switch(method,
      exact = names(scores)[ranked[1L]],
      random = benchmark_with_stream(benchmark_streams(1L, seed)[[1L]], sample(names(scores), 1L)),
      greedy = {
        # Deterministic coordinate improvement through legal one-item swaps.
        # Use the same native scores as the exact comparison.
        current <- names(candidates)[1L]
        for (i in seq_len(caps$iterations)) {
          neighbor <- names(candidates)[vapply(candidates, function(ids)
            length(setdiff(ids, candidates[[current]])) == 1L, logical(1L))]
          better <- neighbor[scores[neighbor] > scores[[current]]]
          if (!length(better)) break
          current <- better[order(-scores[better], better, method = "radix")[1L]]
        }
        current
      })
    ids <- candidates[[chosen]]
    tied <- method == "exact" && sum(scores == scores[[chosen]]) > 1L
    eligible <- audit$admission$eligible_items
    search_fits <- final_fits <- slots <- 0L
    scored_keys <- names(scores)
    audited_legal <- names(candidates)
    archived_keys <- character()
  }
  assignment <- setNames(task$items$factor, task$items$item_id)
  pfa <- SEMANTICA:::compute_pfa_diagnostics(matrix[ids, ids, drop = FALSE],
    assignment[ids], names(task$factors), extraction = evaluator$final_extraction,
    rotation = evaluator$rotation, min_loading = evaluator$min_loading,
    min_margin = evaluator$min_margin)
  gate <- SEMANTICA::semantica_pfa_gate(pfa)
  list(status = "completed", provisional = ids, shortlist = list(ids),
    recommended = if (!tied && identical(gate, "advance")) ids else character(),
    structural_gate = gate, unresolved_exact_tie = tied, eligible_items = eligible,
    audited_legal = audited_legal, scored_keys = scored_keys, archived_keys = archived_keys,
    trace_complete = method == "aco" && length(scored) == slots,
    visited = length(scored_keys), proposal_slots = slots, search_esem = search_fits, final_esem = final_fits,
    cap_breach = slots > caps$proposals || search_fits > caps$search_esem_jobs ||
      final_fits > caps$final_esem_jobs, seconds = proc.time()[["elapsed"]] - start)
}

e3_rev2_grade <- function(row, method, selection, truth, outcome, caps, seconds, exact_legal = NULL) {
  completed <- identical(outcome$status, "completed")
  infeasible <- identical(outcome$status, "infeasible")
  sentinel <- identical(row$role, "sentinel")
  task <- selection$task
  evaluate <- function(ids) isTRUE(benchmark_external_evaluate(list(selected_ids = ids),
    task, truth)$external_adequacy)
  oracle <- if (!sentinel) vapply(e3_rev2_forms(task, caps$forms), evaluate, logical(1L)) else NULL
  legal <- if (is.null(outcome$audited_legal)) exact_legal else outcome$audited_legal
  keys <- names(oracle)
  admitted <- vapply(strsplit(as.character(keys), "|", fixed = TRUE),
    function(ids) all(ids %in% unlist(outcome$eligible_items, use.names = FALSE)), logical(1L))
  expected_infeasible <- row$scenario == "infeasible_duplicate_negative"
  wrong <- (infeasible && !expected_infeasible) || (completed && expected_infeasible) ||
    (completed && !sentinel && !e3_key(outcome$provisional) %in% keys) ||
    (completed && !is.null(legal) && !e3_key(outcome$provisional) %in% legal) ||
    (!is.null(exact_legal) && !is.null(outcome$audited_legal) && !setequal(legal, exact_legal))
  provisional <- if (completed) evaluate(outcome$provisional) else if (infeasible) FALSE else NA
  recommended <- if (completed || infeasible) length(outcome$recommended) > 0L else NA
  data.frame(pool_id = row$pool_id, scenario = row$scenario, method = method, status = outcome$status,
    legal_forms = if (infeasible) 0L else if (is.null(legal)) NA_integer_ else length(legal),
    adequate_forms = if (is.null(legal)) NA_integer_ else sum(oracle[legal]),
    adequate_blueprint_forms = if (sentinel) NA_integer_ else sum(oracle),
    adequate_admitted = if (completed && !sentinel) sum(oracle[admitted]) else NA_integer_,
    adequate_proposed = if (isTRUE(outcome$trace_complete)) sum(oracle[intersect(keys, outcome$scored_keys)]) else NA_integer_,
    adequate_archived = if (completed && method == "aco" && !sentinel)
      sum(oracle[intersect(keys, outcome$archived_keys)]) else NA_integer_,
    adequate_shortlisted = if (completed) as.integer(provisional) else NA_integer_,
    adequate_return = provisional, adequate_provisional = provisional, recommended = recommended,
    false_advance = if (is.na(recommended)) NA else isTRUE(recommended) && !evaluate(outcome$recommended),
    deferred_with_adequate_alternative = if (completed && !is.null(legal)) any(oracle[legal]) && !recommended else NA,
    visited = if (completed) outcome$visited else NA_integer_,
    proposal_slots = if (completed) outcome$proposal_slots else NA_integer_,
    search_esem = if (completed) outcome$search_esem else NA_integer_,
    final_esem = if (completed) outcome$final_esem else NA_integer_,
    solver_seconds = outcome$seconds, controller_seconds = seconds,
    protocol_breach = wrong || isTRUE(outcome$cap_breach),
    pause = wrong || isTRUE(outcome$cap_breach) || (!completed && !infeasible))
}
