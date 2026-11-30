# Run from the SEMANTICA project root in RStudio.
# source("examples/run-semantica-fresh-content-pilot.R", encoding = "UTF-8")
# run_semantica_fresh_content_pilot()                    # Freeze; zero requests
# run_semantica_fresh_content_pilot(execute = TRUE)      # Start one fresh attempt
# run_semantica_fresh_content_pilot(execute = TRUE, max_new_runs = 2L)
# prepare_semantica_fresh_content_review()             # Offline, after all three
# score_semantica_fresh_content_review()               # After reviewers return CSVs

source("examples/hexaco-simulation-runner.R", local = TRUE, encoding = "UTF-8")

.fresh_pilot_dir <- "semantica_runs/fresh-content-pilot-v1"

.fresh_pilot_csv <- function(x, path) {
  hexaco_runner_atomic(path, function(p) utils::write.csv(
    x, p, row.names = FALSE, na = "", fileEncoding = "UTF-8"))
}

.fresh_pilot_status <- function(output_dir, plan) {
  do.call(rbind, lapply(seq_len(nrow(plan)), function(i) {
    row <- plan[i, ]
    directory <- file.path(output_dir, "runs", row$run_id)
    outcome <- hexaco_runner_read(file.path(directory, "outcome.rds"))
    row$status <- if (!is.null(outcome)) outcome$status else
      if (dir.exists(directory)) "started_outcome_unavailable" else "pending"
    row$category <- if (length(outcome$outcome_category)) outcome$outcome_category else NA_character_
    row$failure_stage <- if (length(outcome$error$failure_stage)) outcome$error$failure_stage else NA_character_
    row$seconds <- if (length(outcome$seconds)) outcome$seconds else NA_real_
    row
  }))
}

run_semantica_fresh_content_pilot <- function(execute = FALSE, max_new_runs = 1L,
    output_dir = .fresh_pilot_dir, wall_seconds = 3600, cpu_cores = 1L,
    models = hexaco_runner_definitions()$model_config, deployment = NULL) {
  stopifnot(is.logical(execute), length(execute) == 1L, !is.na(execute),
    length(max_new_runs) == 1L, max_new_runs %in% 0:3,
    length(wall_seconds) == 1L, is.finite(wall_seconds), wall_seconds > 0,
    length(cpu_cores) == 1L, is.finite(cpu_cores), cpu_cores >= 1, cpu_cores == as.integer(cpu_cores))
  defs <- hexaco_runner_definitions()
  defs$load_study()
  root <- normalizePath(".", winslash = "/", mustWork = TRUE)
  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  output_dir <- normalizePath(output_dir, winslash = "/", mustWork = TRUE)
  lock <- file.path(output_dir, ".running")
  if (!dir.create(lock, showWarnings = FALSE))
    stop("Pilot is locked. Check the previous parent and child before removing ", lock)
  release_lock <- TRUE
  on.exit(if (release_lock) unlink(lock, recursive = TRUE), add = TRUE)

  design <- hexaco_original_conditions()
  baseline <- design[design$condition_id == "W22", , drop = FALSE]
  stopifnot(nrow(baseline) == 1L)
  plan <- data.frame(run_id = sprintf("FRESH_%02d", 1:3), replication = 1:3,
    seed = 202611200L + 1:3, baseline[rep(1L, 3L), ], row.names = NULL)
  spec <- hexaco_runner_specification(plan, defs$study_config, models, wall_seconds, cpu_cores,
    pipeline_configs = list(generation = list(retain_responses = TRUE)), deployment = deployment)
  spec$sources <- c(spec$sources, tools::md5sum("examples/run-semantica-fresh-content-pilot.R"))
  spec$sources <- spec$sources[order(names(spec$sources), method = "radix")]
  spec$review <- list(seed = 202611204L, extra_per_facet_stage = 1L,
    reviewer_count = 3L, relevance_min = 3L, clarity_min = 3L)
  protocol_path <- file.path(output_dir, "protocol.rds")
  old <- hexaco_runner_read(protocol_path)
  if (!is.null(old) && !identical(old, spec))
    stop("Frozen pilot inputs or code changed. Use a new output_dir for a changed protocol.")
  if (is.null(old)) {
    hexaco_runner_save(spec, protocol_path)
    .fresh_pilot_csv(plan, file.path(output_dir, "schedule.csv"))
  }
  status <- .fresh_pilot_status(output_dir, plan)
  pending <- which(status$status == "pending")
  started <- 0L
  if (execute && max_new_runs > 0L && length(pending)) {
    if (any(status$status == "started_outcome_unavailable"))
      stop("An earlier attempt lacks an outcome. Inspect its process and checkpoints before starting another.")
    runtime <- defs$model_runtime(models, output_dir)
    hexaco_runner_preflight(spec$common)
    for (i in head(pending, max_new_runs)) {
      row <- plan[i, ]
      directory <- file.path(output_dir, "runs", row$run_id)
      args <- utils::modifyList(spec$common, list(llm = runtime$llm,
        chat_model = models$chat_model, embed_model = models$embed_model,
        esem_weight = row$esem_weight, run_esem_during_search = row$esem_weight > 0,
        pfa = SEMANTICA::semantica_pfa_config(mode = "objective", weight = row$pfa_weight,
          during_search = TRUE, every = 1L),
        checkpoint_dir = directory, seed = row$seed, verbose = TRUE))
      hexaco_verify_deployment(spec$deployment, models, full = FALSE)
      attr(args, "hexaco_environment") <- spec$environment
      attr(args, "hexaco_deployment") <- spec$deployment
      if (nrow(spec$deployment$files)) args$llm$embedding_cache_namespace <- spec$deployment$fingerprint
      if (!dir.create(directory, recursive = TRUE, showWarnings = FALSE))
        stop("Cannot reserve fresh attempt directory: ", directory)
      cat("Starting ", row$run_id, " (", row$condition_id, ", seed ", row$seed, ")\n", sep = "")
      release_lock <- FALSE
      outcome <- hexaco_runner_supervise(args, directory, root, runtime$redact, wall_seconds)
      release_lock <- TRUE
      started <- started + 1L
      if (isTRUE(outcome$stop_session)) break
    }
  }
  status <- .fresh_pilot_status(output_dir, plan)
  .fresh_pilot_csv(status, file.path(output_dir, "run-status.csv"))
  print(status, row.names = FALSE)
  cat("Attempts started: ", started, ". Deployment identity: ", spec$deployment$identity_status,
    ". Reports: ", output_dir, "\n", sep = "")
  invisible(status)
}

.fresh_pilot_item_key <- function(x) {
  paste(x$domain, x$facet, trimws(gsub("[[:space:]]+", " ", enc2utf8(x$item_text))), sep = "\r")
}

.fresh_pilot_items <- function(x) {
  if (is.null(x)) return(NULL)
  stopifnot(all(c("item_id", "factor", "Facet", "item_text") %in% names(x)))
  data.frame(item_id = x$item_id, domain = x$factor, facet = x$Facet, item_text = x$item_text)
}

.fresh_pilot_parsed <- function(meta) {
  if (is.null(meta$response_archive)) return(NULL)
  attempts <- meta$attempts
  attempt_key <- function(a) paste(a$dimension, a$facet, a$attempt, sep = "/")
  matches <- match(vapply(meta$response_archive, attempt_key, ""), vapply(attempts, attempt_key, ""))
  if (anyNA(matches))
    stop("A saved response has no matching parser diagnostics. Inspect the generation archive.")
  rows <- lapply(seq_along(matches), function(i) {
    a <- attempts[[matches[i]]]
    raw <- meta$response_archive[[i]]$raw_response
    if (is.null(raw)) return(NULL)
    parser <- if (identical(a$output_mode, "json")) SEMANTICA:::.parse_items_json else SEMANTICA:::.parse_items
    items <- suppressWarnings(parser(raw, a$requested, a$facet, raw_candidates = TRUE))
    if (length(items) != a$parsed) stop("Saved response and parser counts differ for ", attempt_key(a))
    data.frame(domain = rep(a$dimension, length(items)), facet = rep(a$facet, length(items)),
      item_text = items)
  })
  do.call(rbind, c(rows, list(data.frame(domain = character(), facet = character(), item_text = character()))))
}

.fresh_pilot_evidence <- function(directory, run_id) {
  get <- function(file) hexaco_runner_read(file.path(directory, paste0(file, ".rds")))
  outcome <- get("outcome")
  before <- get("00_generated_candidates")
  embedded <- get("01_generated_pool")
  final <- get("05_full_result")
  if (is.null(final)) final <- outcome$result
  if (!is.null(final$advanced)) final <- final$advanced
  checkpoint <- get("04_selected_result")
  gate <- get("03_preaco_diagnostics")$feasibility_gate
  failure <- outcome$error$generation_failure
  if (is.null(failure)) failure <- get("99_incomplete_run")$failure_details$generation_failure
  meta <- before$generation_provenance
  if (is.null(meta)) meta <- list(response_archive = failure$response_archive, attempts = failure$all_attempts)
  parsed <- .fresh_pilot_parsed(meta)
  retained <- .fresh_pilot_items(before$items_tbl)
  lookup <- .fresh_pilot_items(embedded$items_tbl)
  eligible_ids <- final$optimization$eligible_items
  if (is.null(eligible_ids)) eligible_ids <- gate$eligible_items
  selected_ids <- checkpoint$best_items
  if (is.null(selected_ids)) selected_ids <- final$best_items
  resolve <- function(ids) {
    if (is.null(ids)) return(NULL)
    index <- match(as.character(unlist(ids, use.names = FALSE)), lookup$item_id)
    if (is.null(lookup) || anyNA(index)) stop("Could not map eligible or selected IDs in ", run_id)
    lookup[index, , drop = FALSE]
  }
  stages <- list(parsed = parsed, retained = retained,
    eligible = resolve(eligible_ids), selected = resolve(selected_ids))
  observed <- !vapply(stages, is.null, logical(1L))
  item_cols <- c("domain", "facet", "item_text")
  items <- do.call(rbind, c(lapply(stages[observed], function(x) x[, item_cols]),
    list(data.frame(domain = character(), facet = character(), item_text = character()))))
  items <- items[!duplicated(.fresh_pilot_item_key(items)), , drop = FALSE]
  for (stage in names(stages)) items[[stage]] <- if (observed[[stage]])
    .fresh_pilot_item_key(items) %in% .fresh_pilot_item_key(stages[[stage]]) else rep(NA, nrow(items))
  items$run_id <- rep(run_id, nrow(items))
  evidence <- ifelse(observed, "observed", "unavailable")
  if (observed[["parsed"]] && is.null(before)) evidence[["parsed"]] <- "partial"
  attempted <- unique(vapply(meta$attempts, function(a) paste(a$dimension, a$facet), ""))
  list(items = items, attempted = attempted, observed = data.frame(run_id = run_id, stage = names(stages),
    evidence = evidence,
    source = c(if (is.null(before)) "generation_error_archive" else "generation_response_archive",
      "pre_embedding_checkpoint", if (is.null(final$optimization$eligible_items))
        "preaco_feasibility" else "native_aco_eligibility", "native_selection")))
}

.fresh_pilot_summary <- function(packet, ratings = NULL) {
  items <- packet$items
  if (!is.null(ratings)) items <- merge(items, ratings, by = "review_id", all.x = TRUE, sort = FALSE)
  do.call(rbind, lapply(seq_len(nrow(packet$observed)), function(i) {
    status <- packet$observed[i, ]
    do.call(rbind, lapply(seq_len(nrow(packet$blueprint)), function(j) {
      b <- packet$blueprint[j, ]
      x <- items[items$run_id == status$run_id & items$facet == b$facet &
        items$domain == b$domain & items[[status$stage]] %in% TRUE, , drop = FALSE]
      observed <- status$evidence == "observed" || (status$evidence == "partial" &&
        paste(b$domain, b$facet) %in% packet$attempted[[status$run_id]])
      data.frame(status, domain = b$domain, facet = b$facet,
        distinct_wordings = if (observed) nrow(x) else NA_integer_,
        in_review_roster = if (observed) sum(!is.na(x$review_id)) else NA_integer_,
        reviewed = if (observed && !is.null(ratings)) sum(!is.na(x$on_facet)) else NA_integer_,
        on_facet = if (observed && !is.null(ratings)) sum(x$on_facet %in% TRUE) else NA_integer_,
        on_facet_and_clear = if (observed && !is.null(ratings)) sum(x$supported %in% TRUE) else NA_integer_)
    }))
  }))
}

prepare_semantica_fresh_content_review <- function(output_dir = .fresh_pilot_dir) {
  spec <- hexaco_runner_read(file.path(output_dir, "protocol.rds"))
  if (is.null(spec)) stop("Freeze the pilot first.")
  if (dir.exists(file.path(output_dir, ".running"))) stop("Wait for the pilot process to finish.")
  status <- .fresh_pilot_status(output_dir, spec$plan)
  if (any(status$status %in% c("pending", "started_outcome_unavailable")))
    stop("Wait for a recorded outcome for all scheduled attempts before preparing the review.")
  packet_path <- file.path(output_dir, "review-key.rds")
  packet <- hexaco_runner_read(packet_path)
  if (is.null(packet)) {
    if (!identical(spec$sources, tools::md5sum(names(spec$sources))))
      stop("Use the frozen source files to parse the saved generation responses.")
    hexaco_runner_definitions()$load_study()
    parts <- lapply(spec$plan$run_id, function(id)
      .fresh_pilot_evidence(file.path(output_dir, "runs", id), id))
    items <- do.call(rbind, lapply(parts, "[[", "items"))
    observed <- do.call(rbind, lapply(parts, "[[", "observed"))
    attempted <- setNames(lapply(parts, "[[", "attempted"), spec$plan$run_id)
    factors <- spec$common$factors
    blueprint <- do.call(rbind, lapply(names(factors), function(domain) {
      f <- factors[[domain]]
      data.frame(domain = domain, facet = names(f$facets), domain_definition = f$description,
        facet_definition = vapply(f$facets, "[[", "", "description"), row.names = NULL)
    }))
    b <- match(paste(items$domain, items$facet), paste(blueprint$domain, blueprint$facet))
    if (anyNA(b)) stop("Saved items contain assignments outside the frozen blueprint.")
    stratum <- ifelse(items$eligible %in% TRUE, "eligible",
      ifelse(items$retained %in% TRUE, "retained", "parsed"))
    remaining <- which(!items$selected %in% TRUE)
    groups <- split(remaining, list(items$run_id[remaining], b[remaining], stratum[remaining]), drop = TRUE)
    index <- withr::with_seed(spec$review$seed, {
      selected <- c(which(items$selected %in% TRUE), unlist(lapply(groups, function(g)
        g[sample.int(length(g), min(length(g), spec$review$extra_per_facet_stage))]),
        use.names = FALSE))
      selected[sample.int(length(selected))]
    })
    # One rating for identical wording under the same theoretical assignment.
    keys <- .fresh_pilot_item_key(items)
    index <- index[!duplicated(keys[index])]
    ids <- sprintf("Q%04d", seq_along(index))
    items$review_id <- ids[match(keys, keys[index])]
    roster <- data.frame(review_id = ids, item_text = items$item_text[index],
      blueprint[b[index], , drop = FALSE], row.names = NULL)
    packet <- list(items = items, roster = roster, observed = observed, attempted = attempted, blueprint = blueprint,
      review = spec$review)
    hexaco_runner_save(packet, packet_path)
  }
  .fresh_pilot_csv(packet$items, file.path(output_dir, "stage-items-private.csv"))
  .fresh_pilot_csv(.fresh_pilot_summary(packet), file.path(output_dir, "facet-yield.csv"))
  dir <- file.path(output_dir, "review")
  dir.create(dir, showWarnings = FALSE)
  if (!nrow(packet$roster)) {
    message("No saved item texts are available for review. See run-status.csv and facet-yield.csv.")
    return(invisible(packet$roster))
  }
  form <- transform(packet$roster, reviewer_id = "", relevance = "", clarity = "",
    better_facet = "", note = "")
  for (i in seq_len(packet$review$reviewer_count)) {
    path <- file.path(dir, sprintf("reviewer-%d.csv", i))
    if (!file.exists(path)) .fresh_pilot_csv(form, path)
  }
  writeLines(c(
    "Give each of three independent reviewers one CSV. Keep private files with the study operator.",
    "Use UTF-8 when saving. Keep item wording, identifiers and supplied definitions as provided.",
    "Enter your unique reviewer code in the first row. Use the same code if you repeat it in other rows. Rate independently.",
    "Relevance: 1 unrelated, 2 weak or competing facet equally plausible, 3 mainly intended facet, 4 clearly intended facet.",
    "Clarity: 1 unintelligible, 2 substantial revision needed, 3 clear with minor issues, 4 clear and unambiguous.",
    "For relevance 1 or 2, use better_facet and note when you can identify a competing facet or explain the issue."
  ), file.path(dir, "INSTRUCTIONS.txt"))
  cat(nrow(form), " blinded items per reviewer. Sheets: ", dir, "\n", sep = "")
  invisible(packet$roster)
}

score_semantica_fresh_content_review <- function(output_dir = .fresh_pilot_dir) {
  packet <- hexaco_runner_read(file.path(output_dir, "review-key.rds"))
  if (is.null(packet) || !nrow(packet$roster)) stop("Prepare a nonempty review packet first.")
  paths <- file.path(output_dir, "review", sprintf("reviewer-%d.csv", seq_len(packet$review$reviewer_count)))
  reviewers <- lapply(paths, function(path) {
    status <- data.frame(sheet = basename(path), status = "missing_file",
      reviewer_codes = NA_integer_, missing_relevance = NA_integer_, missing_clarity = NA_integer_,
      invalid_relevance = NA_integer_, invalid_clarity = NA_integer_)
    if (!file.exists(path)) return(list(status = status, code = NA_character_))
    x <- utils::read.csv(path, colClasses = "character", fileEncoding = "UTF-8-BOM",
      na.strings = NULL, check.names = FALSE)
    required <- c(names(packet$roster), "reviewer_id", "relevance", "clarity", "better_facet", "note")
    if (!all(required %in% names(x)) || anyDuplicated(x$review_id) ||
        !setequal(x$review_id, packet$roster$review_id)) stop("Invalid review roster: ", path)
    x <- x[match(packet$roster$review_id, x$review_id), ]
    for (field in names(packet$roster))
      if (!identical(enc2utf8(x[[field]]), enc2utf8(packet$roster[[field]])))
        stop("Changed review wording or blueprint in ", path, ": ", field)
    code <- trimws(x$reviewer_id)
    code <- unique(code[!is.na(code) & nzchar(code)])
    status$reviewer_codes <- length(code)
    for (field in c("relevance", "clarity")) {
      x[[field]] <- trimws(x[[field]])
      missing <- is.na(x[[field]]) | !nzchar(x[[field]])
      status[[paste0("missing_", field)]] <- sum(missing)
      status[[paste0("invalid_", field)]] <- sum(!missing & !x[[field]] %in% 1:4)
    }
    status$status <- if (length(code) > 1L || status$invalid_relevance + status$invalid_clarity > 0L)
      "invalid_entries" else if (!length(code) || status$missing_relevance + status$missing_clarity > 0L)
      "pending_ratings" else "ready"
    list(status = status, code = if (length(code) == 1L) tolower(code) else NA_character_, ratings = x)
  })
  completion <- do.call(rbind, lapply(reviewers, "[[", "status"))
  codes <- vapply(reviewers, "[[", "", "code")
  repeated <- !is.na(codes) & (duplicated(codes) | duplicated(codes, fromLast = TRUE))
  completion$status[repeated] <- "duplicate_reviewer_code"
  status_path <- file.path(output_dir, "review-status.csv")
  .fresh_pilot_csv(completion, status_path)
  if (any(completion$status != "ready")) {
    print(completion, row.names = FALSE)
    message("Content scoring pending. ", sum(completion$status == "ready"), " of ", nrow(completion),
      " review sheets ready. See ", status_path, ".")
    return(invisible(list(status = "pending_review", review_status = completion)))
  }
  count <- function(field, threshold) rowSums(do.call(cbind, lapply(reviewers,
    function(x) as.integer(x$ratings[[field]]) >= threshold)))
  relevance <- count("relevance", packet$review$relevance_min)
  clarity <- count("clarity", packet$review$clarity_min)
  on_facet <- relevance == packet$review$reviewer_count
  ratings <- data.frame(review_id = packet$roster$review_id, relevance_agree = relevance,
    clarity_agree = clarity, on_facet = on_facet, supported = on_facet & clarity == packet$review$reviewer_count)
  by_facet <- .fresh_pilot_summary(packet, ratings)
  .fresh_pilot_csv(merge(packet$roster, ratings, by = "review_id"), file.path(output_dir, "item-review-results.csv"))
  .fresh_pilot_csv(by_facet, file.path(output_dir, "facet-review-results.csv"))
  cat("Scored ", nrow(ratings), " unique blinded items. Reports: ", output_dir, "\n", sep = "")
  invisible(by_facet)
}
