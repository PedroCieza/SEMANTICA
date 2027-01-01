# SEMANTICA core ACO-ESEM optimization helpers.


# Avoid R CMD check notes for dynamically referenced names
utils::globalVariables(c(
  "Item", "Archive_Entry", "Selected", "Factor", "type",
  "cfi", "rmsea", "srmr", "tli", "ave", "htmt_max",
  "eval", "value", "Metric", "best_so_far", "label",
  "observed", "cutoff", "direction", "pass", "x", "y",
  "item.vector", "factors", "list.items", "cosine_sim_matrix", "model_info", "s"
))
# =================================================================
# 0-A  SAFE FISHER-Z HELPERS
# =================================================================
fisherz <- function(r) {
  r <- pmin(pmax(r, -0.9999), 0.9999)
  atanh(r)
}

fisherz_inv <- function(z) {
  tanh(z)
}

# =================================================================
# 0-B  EXTRACT SIMILARITY SUBMATRIX
# =================================================================
extract_similarity_submatrix <- function(sim_matrix, items) {
  if (!is.matrix(sim_matrix)) {
    if (is.data.frame(sim_matrix)) {
      sim_matrix <- as.matrix(sim_matrix)
    } else {
      stop("extract_similarity_submatrix: input is not a matrix or data.frame.")
    }
  }
  rn <- rownames(sim_matrix)
  cn <- colnames(sim_matrix)
  if (is.null(rn) || is.null(cn))
    stop("extract_similarity_submatrix: matrix has no row/col names.")

  row_idx <- match(items, rn)
  col_idx <- match(items, cn)
  items_valid <- items[!is.na(row_idx) & !is.na(col_idx)]
  if (length(items_valid) < 2L)
    stop("extract_similarity_submatrix: fewer than 2 valid items found.")
  if (length(items_valid) < length(items)) {
    missing <- setdiff(items, items_valid)
    warning(sprintf("extract_similarity_submatrix: %d items not found in matrix.", length(missing)))
  }
  sim_matrix[items_valid, items_valid, drop = FALSE]
}

# =================================================================
# 0-B2  SOLUTION CACHE HELPERS
# =================================================================
.semantica_esem_shortlist <- function(scores, k, exploration_slots = 0L, solutions = NULL,
                                     policy = c("ant", "distinct")) {
  policy <- match.arg(policy)
  ranked <- order(scores, decreasing = TRUE, na.last = NA)
  ranked <- ranked[is.finite(scores[ranked])]
  if (policy == "distinct") {
    if (length(solutions) != length(scores)) stop("Distinct shortlisting requires one solution per score.")
    keys <- vapply(solutions, make_solution_key, character(1L))
    representatives <- ranked[!duplicated(keys[ranked])]
    chosen <- head(representatives, k)
    if (exploration_slots == 1L && length(chosen) && length(representatives) > length(chosen)) {
      outside <- representatives[seq.int(length(chosen) + 1L, length(representatives))]
      chosen[length(chosen)] <- outside[sample.int(length(outside), 1L)]
    }
    # The broker fits each form once, then maps its result to every eligible ant.
    return(unlist(lapply(keys[chosen], function(key) ranked[keys[ranked] == key]), use.names = FALSE))
  }
  k <- min(length(ranked), k)
  if (exploration_slots == 1L && k > 0L && length(ranked) > k) {
    outside <- ranked[seq.int(k + 1L, length(ranked))]
    if (!is.null(solutions)) {
      keys <- vapply(solutions, make_solution_key, character(1L))
      outside <- outside[!keys[outside] %in% keys[head(ranked, k)] & !duplicated(keys[outside])]
    }
    if (!length(outside)) return(head(ranked, k))
    return(c(head(ranked, k - 1L), outside[sample.int(length(outside), 1L)]))
  }
  head(ranked, k)
}

make_solution_key <- function(vec) {
  paste(which(vec == 1L), collapse = "-")
}

.semantica_esem_reliability_weight <- function(base_weight, admissible, attempted) {
  base <- suppressWarnings(as.numeric(base_weight[1L]))
  good <- suppressWarnings(as.numeric(admissible[1L]))
  total <- suppressWarnings(as.numeric(attempted[1L]))
  if (!is.finite(base)) base <- 0
  if (!is.finite(total) || total <= 0 || !is.finite(good)) return(max(0, min(1, base)))
  max(0, min(1, base)) * max(0, min(1, good / total))
}

.semantica_update_warmup_candidates <- function(archive, solutions, scores, keep = 3L) {
  keep <- max(1L, as.integer(keep[1L]))
  idx <- order(scores, decreasing = TRUE, na.last = NA)
  idx <- head(idx[is.finite(scores[idx])], keep)
  for (i in idx) {
    key <- make_solution_key(solutions[[i]])
    previous <- archive[[key]]
    if (is.null(previous) || scores[[i]] > previous$score) {
      archive[[key]] <- list(vector = solutions[[i]], score = scores[[i]])
    }
  }
  if (!length(archive)) return(archive)
  ord <- order(vapply(archive, `[[`, numeric(1L), "score"), decreasing = TRUE)
  archive[head(ord, keep)]
}

cache_get <- function(cache, key) {
  value <- if (exists(key, envir = cache, inherits = FALSE)) get(key, envir = cache)
  if (identical(attr(value, "objective_schema"),
                .semantica_decision_policy()$objective_schema_version) &&
      identical(attr(value, "policy_id"), attr(cache, "policy_id"))) value else NULL
}

cache_set <- function(cache, key, value) {
  attr(value, "objective_schema") <- .semantica_decision_policy()$objective_schema_version
  attr(value, "policy_id") <- attr(cache, "policy_id")
  assign(key, value, envir = cache, inherits = FALSE)
  invisible(NULL)
}

.semantica_history_append <- function(history_env, entry) {
  if (is.null(history_env)) return(invisible(NULL))
  n_hist <- history_env$n + 1L
  history_env$n <- n_hist
  history_env$history[[n_hist]] <- entry
  invisible(NULL)
}

# =================================================================
# 0-B3  LONG-CALCULATION PROGRESS HELPERS
# =================================================================
.semantica_progress_start <- function(total, label = NULL, enabled = TRUE) {
  total <- suppressWarnings(as.integer(total[1L]))
  if (!isTRUE(enabled) || length(total) == 0L || !is.finite(total) || total < 2L) {
    return(NULL)
  }
  if (!is.null(label) && length(label) > 0L && nzchar(as.character(label[1L]))) {
    cat(sprintf("  %s\n", as.character(label[1L])))
  }
  progress_bar <- utils::txtProgressBar(min = 0L, max = total, initial = 0L, style = 3)
  try(utils::flush.console(), silent = TRUE)
  progress_bar
}

.semantica_progress_update <- function(progress_bar, value) {
  if (!is.null(progress_bar)) {
    try(utils::setTxtProgressBar(progress_bar, value), silent = TRUE)
    try(utils::flush.console(), silent = TRUE)
  }
  invisible(NULL)
}

.semantica_progress_close <- function(progress_bar) {
  if (!is.null(progress_bar)) {
    try(close(progress_bar), silent = TRUE)
  }
  invisible(NULL)
}

.semantica_progress_lapply <- function(x, fun, progress = FALSE, label = NULL) {
  out <- vector("list", length(x))
  names(out) <- names(x)
  progress_bar <- .semantica_progress_start(length(x), label, progress)
  on.exit(.semantica_progress_close(progress_bar), add = TRUE)
  for (i in seq_along(x)) {
    out[i] <- list(fun(x[[i]]))
    .semantica_progress_update(progress_bar, i)
  }
  out
}

.semantica_progress_par_lapply <- function(cl, x, fun, progress = FALSE, label = NULL,
                                           serial_fun = fun, on_parallel_error = NULL,
                                           observer = NULL) {
  observe <- function(event) {
    if (is.function(observer)) observer(event)
    invisible(NULL)
  }
  retained <- function(ids, backend) observe(list(type = "retained", indices = ids, backend = backend))
  recovery <- function(error, ids, remaining, completed) observe(list(
    type = "recovery", stage = "dispatch", condition_classes = class(error),
    message = conditionMessage(error), indices = remaining, failing_chunk = ids,
    retained_completed_tasks = completed, serial_recovery_scheduled = TRUE))
  notify <- function(error) {
    if (is.function(on_parallel_error)) try(on_parallel_error(error), silent = TRUE)
  }
  if (!isTRUE(progress) || length(x) < 2L) {
    dispatched <- tryCatch(
      list(ok = TRUE, value = parallel::parLapplyLB(cl, x, fun)),
      error = function(e) list(ok = FALSE, error = e)
    )
    if (isTRUE(dispatched$ok)) {
      retained(seq_along(x), "parallel")
      return(dispatched$value)
    }
    recovery(dispatched$error, seq_along(x), seq_along(x), 0L)
    notify(dispatched$error)
    out <- lapply(x, serial_fun)
    retained(seq_along(x), "serial")
    return(out)
  }
  out <- vector("list", length(x))
  names(out) <- names(x)
  n_workers <- max(1L, length(cl))
  chunk_size <- max(n_workers, ceiling(length(x) / 8L))
  chunk_ids <- split(seq_along(x), ceiling(seq_along(x) / chunk_size))
  progress_bar <- .semantica_progress_start(length(x), label, TRUE)
  on.exit(.semantica_progress_close(progress_bar), add = TRUE)
  done <- 0L
  for (ids in chunk_ids) {
    if (!is.null(label)) cat(sprintf(
      "  %s: dispatching refits %d-%d/%d on %d worker(s); update follows chunk completion.\n",
      label, ids[1L], tail(ids, 1L), length(x), n_workers
    ))
    dispatched <- tryCatch(
      list(ok = TRUE, value = parallel::parLapplyLB(cl, x[ids], fun)),
      error = function(e) list(ok = FALSE, error = e)
    )
    if (!isTRUE(dispatched$ok)) {
      remaining <- seq.int(ids[1L], length(x))
      recovery(dispatched$error, ids, remaining, done)
      notify(dispatched$error)
      out[remaining] <- lapply(x[remaining], serial_fun)
      retained(remaining, "serial")
      .semantica_progress_update(progress_bar, length(x))
      return(out)
    }
    out[ids] <- dispatched$value
    retained(ids, "parallel")
    done <- done + length(ids)
    .semantica_progress_update(progress_bar, done)
  }
  out
}

.semantica_dfi_parallel_fallback <- function(error, cl, verbose, label) {
  if (isTRUE(verbose)) {
    message(sprintf(
      "%s parallel worker communication failed; retrying serially with unchanged task seeds. First error: %s",
      label %||% "[DFI]", conditionMessage(error)
    ))
  }
  .semantica_stop_cluster(cl)
  invisible(NULL)
}

.semantica_dfi_export_or_serial <- function(cl, export_env, verbose, label, observer = NULL) {
  if (is.null(cl)) return(NULL)
  ok <- tryCatch(
    {
      .semantica_cluster_export_environment(cl, export_env)
      TRUE
    },
    error = function(e) {
      if (is.function(observer)) observer(list(type = "recovery", stage = "export",
        condition_classes = class(e), message = conditionMessage(e),
        serial_recovery_scheduled = TRUE))
      .semantica_dfi_parallel_fallback(e, cl, verbose, label)
      FALSE
    }
  )
  if (isTRUE(ok)) cl else NULL
}

# Caller-owned calibration bookkeeping. Counts describe retained logical results,
# not computations whose replies might have been lost in a failed chunk.
.semantica_dfi_execution <- function(requested_workers, cl, jobs) {
  state <- new.env(parent = emptyenv())
  state$requested_workers <- requested_workers
  state$initial_backend <- if (is.null(cl)) "serial" else "parallel"
  state$jobs <- lapply(seq_along(jobs), function(i) {
    job <- jobs[[i]]
    list(replication = if (is.list(job)) job$replication %||% i else i,
         seed = if (is.list(job)) job$seed else job,
         branch = if (is.list(job)) job$kind else NULL)
  })
  state$scheduled <- 0L
  state$retained_parallel_results <- 0L
  state$retained_serial_results <- 0L
  state$recovery_events <- list()
  state$fit_diagnostics <- list()
  state
}

.semantica_dfi_execution_observer <- function(state, indices = seq_along(state$jobs)) {
  function(event) {
    if (identical(event$type, "retained")) {
      field <- paste0("retained_", event$backend, "_results")
      state[[field]] <- state[[field]] + length(event$indices)
    } else if (identical(event$type, "recovery")) {
      local_ids <- event$indices %||% seq_along(indices)
      event$tasks <- state$jobs[indices[local_ids]]
      event$failing_chunk <- if (is.null(event$failing_chunk)) NULL else indices[event$failing_chunk]
      event$indices <- indices[local_ids]
      event$retained_completed_tasks <- state$retained_parallel_results + state$retained_serial_results
      event$requested_workers <- state$requested_workers
      event$initial_backend <- state$initial_backend
      state$recovery_events[[length(state$recovery_events) + 1L]] <- event
    }
    invisible(NULL)
  }
}

.semantica_dfi_execution_snapshot <- function(state, completed = TRUE) {
  parallel_n <- state$retained_parallel_results
  serial_n <- state$retained_serial_results
  list(schema_version = "semantica-dfi-execution-1",
    requested_workers = state$requested_workers, initial_backend = state$initial_backend,
    completion_backend = if (!isTRUE(completed)) "incomplete" else if (parallel_n && serial_n) "mixed" else
      if (parallel_n) "parallel" else "serial",
    retained_parallel_results = parallel_n, retained_serial_results = serial_n,
    recovery_events = state$recovery_events)
}

.semantica_dfi_collect_batch <- function(results, state, preserve_failure = FALSE) {
  offset <- length(state$fit_diagnostics)
  lapply(seq_along(results), function(i) {
    record <- results[[i]]
    id <- offset + i
    record$fit_diagnostics$replication <- id
    state$fit_diagnostics[[as.character(id)]] <- record$fit_diagnostics
    if (isTRUE(preserve_failure) && is.null(record$value)) {
      list(failure_category = record$failure_category)
    } else record$value
  })
}

# One native task, shared by calibrations and exact-seed diagnostic replay.
# Deliberately no outer catch: unexpected programming errors remain terminal.
.semantica_dfi_esem_task <- function(seed, population, item_names, syntax, n_obs,
                                     estimator, rotation, rotation_args, iter_max,
                                     kind = NULL, bounds = "none") {
  .semantica_with_task_seed(seed, {
    diagnostics <- list(seed = seed, branch = kind, bounds = bounds, solver_attempts_started = 0L,
      accepted_attempt = NA_integer_, rejection_assessment = NULL,
      rejected_attempts = list(), solver_records = list(), reasons = character())
    finish <- function(value = NULL, category = NULL, reasons = character()) {
      diagnostics$outcome <- if (is.null(value)) "failed" else "success"
      diagnostics$reasons <- unique(c(diagnostics$reasons, reasons))
      if (is.null(value) && !length(diagnostics$reasons)) diagnostics$reasons <- "unknown"
      list(value = value, failure_category = category, fit_diagnostics = diagnostics)
    }
    sim_cor <- sample_correlation_from_population(population, n_obs)
    if (is.null(sim_cor)) return(finish(category = "sampling_failed", reasons = "sampling_failed"))
    dimnames(sim_cor) <- list(item_names, item_names)
    envelope <- run_esem_on_matrix(syntax, sim_cor, n_obs = n_obs, estimator = estimator,
      rotation = rotation, rotation_args = rotation_args, iter_max = iter_max,
      fallback = TRUE, sample_cov_rescale = TRUE, return_diagnostics = TRUE, bounds = bounds)
    for (nm in c("solver_attempts_started", "accepted_attempt", "rejection_assessment",
                 "rejected_attempts", "solver_records")) diagnostics[nm] <- envelope[nm]
    diagnostics$reasons <- unique(c(envelope$rejection_assessment$reasons,
      unlist(lapply(envelope$rejected_attempts, function(x) x$reasons), use.names = FALSE)))
    fit <- envelope$fit
    converged <- tryCatch(isTRUE(lavaan::lavInspect(fit, "converged")), error = function(e) FALSE)
    diagnostics$converged <- converged
    if (is.null(fit) || !converged) return(finish(category = "fit_failed_or_nonconverged",
      reasons = if (!is.null(fit) && !converged) "nonconvergence" else character()))
    metric_error <- NULL
    fm <- tryCatch(lavaan::fitMeasures(fit, c("cfi", "tli", "rmsea", "srmr")),
      error = function(e) { metric_error <<- conditionMessage(e); NULL })
    diagnostics$metric_error <- metric_error
    if (is.null(fm) || any(!is.finite(fm))) return(finish(category = "nonfinite_fit_metrics",
      reasons = if (is.null(fm)) "fit_metrics_unavailable" else "nonfinite_fit_metrics"))
    value <- list(cfi = as.numeric(fm["cfi"]), tli = as.numeric(fm["tli"]),
      rmsea = as.numeric(fm["rmsea"]), srmr = as.numeric(fm["srmr"]),
      fit_attempt = attr(fit, "semantica_fit_attempt") %||% NA_integer_)
    if (!is.null(kind)) value <- c(list(kind = kind), value)
    finish(value)
  })
}

.semantica_par_lapply_lb_or_serial <- function(cl, x, fun, serial_fun = fun,
                                               on_parallel_error = NULL,
                                               retry_parallel = NULL,
                                               parallel_fun = parallel::parLapplyLB) {
  if (length(x) == 0L) return(list())
  if (is.null(cl)) return(lapply(x, serial_fun))

  dispatched <- tryCatch(
    list(ok = TRUE, value = parallel_fun(cl, x, fun)),
    error = function(e) list(ok = FALSE, error = e)
  )
  if (isTRUE(dispatched$ok)) return(dispatched$value)

  if (is.function(retry_parallel)) {
    retried <- tryCatch(
      retry_parallel(dispatched$error),
      error = function(e) list(ok = FALSE, error = e)
    )
    if (is.list(retried) && isTRUE(retried$ok)) return(retried$value)
    if (is.list(retried) && inherits(retried$error, "condition")) {
      dispatched$error <- retried$error
    }
  }

  if (is.function(on_parallel_error)) {
    try(on_parallel_error(dispatched$error), silent = TRUE)
  }
  lapply(x, serial_fun)
}

.semantica_lapply_before_deadline <- function(x, fun, deadline = Inf) {
  out <- list()
  for (i in seq_along(x)) {
    if (proc.time()[["elapsed"]] >= deadline) break
    out[[length(out) + 1L]] <- fun(x[[i]])
  }
  out
}


.semantica_new_dfi_cache <- function() {
  cache <- new.env(parent = emptyenv())
  cache$entries <- list()
  cache$hits <- 0L
  cache
}

.semantica_dfi_cache_get <- function(cache, target) {
  if (is.null(cache) || is.null(cache$entries) || length(cache$entries) == 0L) return(NULL)
  for (entry in cache$entries) {
    if (identical(entry$target, target)) {
      cache$hits <- as.integer(cache$hits %||% 0L) + 1L
      out <- entry$value
      out$telemetry <- modifyList(
        out$telemetry %||% list(),
        list(cache_hit = TRUE, cache_hits = cache$hits)
      )
      return(out)
    }
  }
  NULL
}

.semantica_dfi_cache_set <- function(cache, target, value) {
  if (!is.null(cache)) {
    cache$entries[[length(cache$entries) + 1L]] <- list(target = target, value = value)
  }
  invisible(value)
}

.semantica_dfi_has_finite_cutoffs <- function(x) {
  if (is.null(x)) return(FALSE)
  vals <- suppressWarnings(as.numeric(unlist(x[c("cfi", "tli", "rmsea", "srmr")], use.names = FALSE)))
  length(vals) == 4L && all(is.finite(vals))
}

.semantica_dfi_stage_failed <- function(x) {
  !is.null(x) && isTRUE(x$calibration_failed)
}

.semantica_dfi_stage_usable <- function(x) {
  !is.null(x) &&
    !isTRUE(x$calibration_failed) &&
    !isTRUE(x$was_degenerate) &&
    .semantica_dfi_has_finite_cutoffs(x)
}

.semantica_dfi_stage_status <- function(x) {
  if (is.null(x)) return("not_attempted")
  if (isTRUE(x$calibration_failed)) {
    reason <- .semantica_dfi_failure_reason(x, fallback = "")
    if (nzchar(reason)) return(paste("failed:", reason))
    return("failed")
  }
  if (isTRUE(x$was_degenerate)) return("degenerate")
  if (.semantica_dfi_has_finite_cutoffs(x)) return("usable")
  "unusable"
}

.semantica_dfi_failure_reason <- function(x, fallback = "unavailable") {
  reason <- x$failure_reason %||% fallback
  reason <- as.character(reason[1L])
  if (!length(reason) || is.na(reason) || !nzchar(reason)) fallback else reason
}

.semantica_dfi_elapsed <- function(start_time) {
  as.numeric(proc.time()[["elapsed"]] - start_time)
}

.semantica_dfi_fit_telemetry <- function(results) {
  if (length(results) == 0L) {
    return(list(successful_first_attempt = 0L, successful_fallback_attempt = 0L,
                successful_fit_attempts = integer(0L)))
  }
  attempts <- vapply(results, function(x) {
    attempt <- suppressWarnings(as.integer(x$fit_attempt %||% NA_integer_))
    if (length(attempt) == 0L || !is.finite(attempt)) NA_integer_ else attempt[1L]
  }, integer(1L))
  attempt_table <- table(attempts[is.finite(attempts)])
  list(
    successful_first_attempt = sum(attempts == 1L, na.rm = TRUE),
    successful_fallback_attempt = sum(attempts > 1L, na.rm = TRUE),
    successful_fit_attempts = attempt_table
  )
}

.semantica_dfi_failed_result <- function(dfi_function, cutoff_calibration,
                                         failure_reason, start_time,
                                         requested_reps, completed_reps,
                                         successful_results = list(),
                                         failed_fits = NULL,
                                         n_obs = NULL, model_syntax = NULL,
                                         task_seeds = integer(0L),
                                         parallel_workers = 1L,
                                         adaptive_telemetry = NULL, execution = NULL,
                                         extra = list()) {
  requested_reps <- suppressWarnings(as.integer(requested_reps[1L]))
  completed_reps <- suppressWarnings(as.integer(completed_reps[1L]))
  if (!is.finite(requested_reps) || requested_reps < 0L) requested_reps <- 0L
  if (!is.finite(completed_reps) || completed_reps < 0L) completed_reps <- 0L
  if (is.null(failed_fits)) {
    failed_fits <- max(0L, completed_reps - length(successful_results))
  }
  failed_fits <- suppressWarnings(as.integer(failed_fits[1L]))
  if (!is.finite(failed_fits) || failed_fits < 0L) failed_fits <- 0L
  telemetry <- c(
    list(
      elapsed_seconds = .semantica_dfi_elapsed(start_time),
      cache_hit = FALSE,
      requested_reps = requested_reps,
      completed_reps = completed_reps,
      successful_fits = length(successful_results),
      failed_fits = failed_fits,
      parallel_workers = {
        pw <- suppressWarnings(as.integer(parallel_workers[1L] %||% 1L))
        if (length(pw) != 1L || !is.finite(pw) || pw < 1L) 1L else pw
      },
      task_seeds = task_seeds
    ),
    .semantica_dfi_fit_telemetry(successful_results),
    list(execution = execution,
         adaptive = adaptive_telemetry %||% list(enabled = FALSE, stopped_early = FALSE))
  )
  c(
    list(
      cfi = NA_real_,
      tli = NA_real_,
      rmsea = NA_real_,
      srmr = NA_real_,
      was_degenerate = TRUE,
      unusually_permissive = NA,
      unusually_strict = NA,
      calibration_failed = TRUE,
      usable = FALSE,
      failure_reason = as.character(failure_reason[1L]),
      dfi_function = dfi_function,
      cutoff_calibration = cutoff_calibration,
      requested_reps = requested_reps,
      successful_fits = length(successful_results),
      model_syntax = model_syntax,
      n_obs = n_obs,
      telemetry = telemetry
    ),
    extra
  )
}

.semantica_fast_lavaan_se <- function(estimator) {
  est <- toupper(as.character(estimator %||% "ML")[1L])
  if (identical(est, "ML")) "none" else NULL
}

# lavaan signals terminal model-estimation failure before rotating EFA blocks.
# Listen to that public warning contract rather than patching its namespace or
# refitting every successful model twice. Other warnings (including a failed
# rotation start) must not cancel a potentially usable fit.
.semantica_try_lavaan <- function(fit_args) {
  # The supported legacy parser avoids syntax-cache hash collisions in the
  # newer lavaan parsers. Our generated EFA/CFA syntax uses its public grammar.
  fit_args$parser <- "old"
  fit_args$warn <- TRUE
  seed_before <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  fit_error <- NULL; failure_reason <- NULL; fit_warnings <- warning_calls <- character(0L)
  marker_recovery <- FALSE
  fit <- tryCatch(withCallingHandlers(
    do.call(lavaan::sem, fit_args),
    warning = function(w) {
      msg <- conditionMessage(w)
      fit_warnings <<- c(fit_warnings, msg)
      warning_calls <<- c(warning_calls, paste(deparse(conditionCall(w)), collapse = " "))
      normalized <- tolower(gsub("[[:space:]]+", " ", msg))
      # Some lavaan versions can retry the original marker after a switched
      # marker fails. Do not interrupt that dependency-owned recovery path.
      if (grepl("switching to another marker", normalized, fixed = TRUE)) {
        marker_recovery <<- TRUE
      }
      terminal_failure <- any(vapply(c(
        "the optimizer warns that a solution has not been found",
        "model estimation failed! returning starting values"
      ), function(text) grepl(text, normalized, fixed = TRUE), logical(1L)))
      if (terminal_failure && !marker_recovery) {
        stop(structure(list(message = msg, call = NULL),
          class = c("semantica_esem_optimizer_failure", "error", "condition")))
      }
      invokeRestart("muffleWarning")
    }
  ), error = function(e) {
    fit_error <<- conditionMessage(e)
    if (inherits(e, "semantica_esem_optimizer_failure")) {
      failure_reason <<- "optimizer_nonconvergence_before_rotation"
      # A normal lavaan return restores its entry seed. An early condition
      # unwinds before that cleanup, so perform the same restoration here.
      if (is.null(seed_before)) {
        if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
          rm(".Random.seed", envir = .GlobalEnv)
        }
      } else assign(".Random.seed", seed_before, envir = .GlobalEnv)
    }
    NULL
  })
  expected_ids <- colnames(fit_args$sample.cov)
  if (!is.null(fit) && length(expected_ids) &&
      !setequal(lavaan::lavNames(fit, "ov"), expected_ids)) {
    fit <- NULL
    failure_reason <- "fitted_item_identity_mismatch"
    fit_error <- "Fitted observed-variable IDs differ from the supplied covariance matrix; fit discarded."
  }
  list(fit = fit, error = fit_error, warnings = fit_warnings, warning_calls = warning_calls,
       parser = fit_args$parser, failure_reason = failure_reason)
}

.semantica_dfi_cutoff_delta <- function(previous, current) {
  metrics <- c("cfi", "tli", "rmsea", "srmr")
  old <- suppressWarnings(as.numeric(unlist(previous[metrics], use.names = FALSE)))
  new <- suppressWarnings(as.numeric(unlist(current[metrics], use.names = FALSE)))
  if (length(old) != length(metrics) || length(new) != length(metrics) ||
      any(!is.finite(old)) || any(!is.finite(new))) {
    return(Inf)
  }
  max(abs(new - old))
}

.semantica_dfi_adaptive_batches <- function(jobs, run_batch, estimate_cutoffs,
                                            enabled = FALSE, min_reps = NULL,
                                            batch_reps = 50L, cutoff_tol = 0.002,
                                            stable_batches = 2L,
                                            allow_stability_stop = TRUE,
                                            futility_check = NULL) {
  total <- length(jobs)
  if (!isTRUE(enabled) || total == 0L) {
    return(list(
      results = run_batch(jobs, first_batch = TRUE),
      telemetry = list(
        enabled = FALSE, stopped_early = FALSE,
        requested_reps = total, completed_reps = total,
        futility_stopped = FALSE
      )
    ))
  }
  min_reps <- suppressWarnings(as.integer(min_reps[1L]))
  # NULL is the public adaptive_min_reps default: coercion yields integer(0).
  # Validate length before scalar comparisons; an empty operand of || can
  # otherwise produce NA and abort calibration before the first refit batch.
  if (length(min_reps) != 1L || !is.finite(min_reps) || min_reps < 1L) {
    min_reps <- min(total, max(200L, ceiling(total / 2L)))
  }
  min_reps <- min(total, max(1L, min_reps))
  batch_reps <- suppressWarnings(as.integer(batch_reps[1L]))
  if (length(batch_reps) != 1L || !is.finite(batch_reps) || batch_reps < 1L) {
    batch_reps <- 50L
  }
  cutoff_tol <- suppressWarnings(as.numeric(cutoff_tol[1L]))
  if (length(cutoff_tol) != 1L || !is.finite(cutoff_tol) || cutoff_tol <= 0) {
    cutoff_tol <- 0.002
  }
  stable_batches <- suppressWarnings(as.integer(stable_batches[1L]))
  if (length(stable_batches) != 1L || !is.finite(stable_batches) || stable_batches < 1L) {
    stable_batches <- 2L
  }

  results <- list()
  previous <- NULL
  stability_runs <- 0L
  checkpoints <- list()
  stop_reason <- NULL
  futility_stopped <- FALSE
  next_end <- min_reps
  first_batch <- TRUE
  repeat {
    start <- length(results) + 1L
    end <- min(total, next_end)
    if (start <= end) {
      results <- c(results, run_batch(jobs[start:end], first_batch = first_batch))
      first_batch <- FALSE
    }
    estimate <- estimate_cutoffs(results)
    delta <- if (!is.null(previous) && !is.null(estimate)) {
      .semantica_dfi_cutoff_delta(previous, estimate)
    } else {
      Inf
    }
    checkpoints[[length(checkpoints) + 1L]] <- list(
      completed_reps = length(results),
      cutoff_delta = delta,
      cutoffs = estimate
    )
    if (!is.null(estimate)) {
      stability_runs <- if (is.finite(delta) && delta <= cutoff_tol) stability_runs + 1L else 0L
      previous <- estimate
    }
    if (is.function(futility_check)) {
      futility <- tryCatch(futility_check(results, jobs), error = function(e) NULL)
      if (is.list(futility) && isTRUE(futility$stop)) {
        futility_stopped <- TRUE
        stop_reason <- futility$reason %||% "dfi futility criterion reached"
        break
      }
    }
    if (isTRUE(allow_stability_stop) && stability_runs >= stable_batches) {
      stop_reason <- "stable_cutoffs"
      break
    }
    if (length(results) >= total) break
    next_end <- min(total, length(results) + batch_reps)
  }
  list(
    results = results,
    telemetry = list(
      enabled = TRUE,
      stopped_early = length(results) < total,
      requested_reps = total,
      completed_reps = length(results),
      min_reps = min_reps,
      batch_reps = batch_reps,
      cutoff_tol = cutoff_tol,
      stable_batches = stable_batches,
      allow_stability_stop = isTRUE(allow_stability_stop),
      futility_stopped = isTRUE(futility_stopped),
      stop_reason = stop_reason,
      checkpoints = checkpoints
    )
  )
}

.semantica_bootstrap_esem_unavailable <- function(requested_esem_search, dfi_enabled,
                                                   bootstrap_params, shared_calibration = FALSE) {
  isTRUE(requested_esem_search) && isTRUE(dfi_enabled) &&
    !isTRUE(shared_calibration) && is.null(bootstrap_params)
}

.semantica_dfi_completion_message <- function(label, telemetry, requested_reps,
                                               successful_fits) {
  completed <- suppressWarnings(as.integer(telemetry$completed_reps %||% successful_fits))
  failed <- suppressWarnings(as.integer(telemetry$failed_fits %||% 0L))
  if (!is.finite(completed)) completed <- successful_fits
  if (!is.finite(failed)) failed <- 0L
  adaptive_note <- if (isTRUE(telemetry$adaptive$stopped_early)) " (adaptive stop)" else ""
  sprintf("[%s] completed refits = %d / %d requested%s | successful fits = %d | failed fits = %d",
          label, completed, requested_reps, adaptive_note, successful_fits, failed)
}

.semantica_should_skip_auto_semantic_roc <- function(dfi_mode, dfi_esem_reps,
                                                     dfi_esem_reps_supplied,
                                                     dfi_search_reps_supplied,
                                                     use_parallel,
                                                     n_items,
                                                     n_factors) {
  reps <- suppressWarnings(as.integer(dfi_esem_reps[1L]))
  n_items <- suppressWarnings(as.integer(n_items[1L]))
  n_factors <- suppressWarnings(as.integer(n_factors[1L]))
  high_dimensional <- is.finite(n_items) && n_items >= 36L &&
    is.finite(n_factors) && n_factors >= 4L
  bounded_esem_budget <- is.finite(reps) && reps <= 150L
  identical(dfi_mode, "auto") &&
    high_dimensional &&
    bounded_esem_budget &&
    (
      !isTRUE(dfi_esem_reps_supplied) ||
        isTRUE(dfi_search_reps_supplied) ||
        !isTRUE(use_parallel)
    )
}

.semantica_should_skip_auto_semantic_approx <- function(dfi_mode,
                                                        auto_skipped_semantic_roc,
                                                        use_parallel,
                                                        n_items,
                                                        n_factors) {
  n_items <- suppressWarnings(as.integer(n_items[1L]))
  n_factors <- suppressWarnings(as.integer(n_factors[1L]))
  high_dimensional <- is.finite(n_items) && n_items >= 36L &&
    is.finite(n_factors) && n_factors >= 4L
  identical(dfi_mode, "auto") &&
    isTRUE(auto_skipped_semantic_roc) &&
    high_dimensional &&
    !isTRUE(use_parallel)
}

.semantica_make_dfi_cluster <- function(n_cores) {
  plan <- semantica_resource_plan(
    n.cores = n_cores,
    use_parallel = TRUE,
    reserve.cores = 0L
  )
  if (plan$effective_workers <= 1L) return(NULL)
  cl <- .semantica_make_cluster(plan)
  initialized <- FALSE
  on.exit({
    if (!initialized) .semantica_stop_cluster(cl)
  }, add = TRUE)
  parallel::clusterEvalQ(cl, {
    suppressPackageStartupMessages({
      library(lavaan)
      library(Matrix)
    })
  })
  initialized <- TRUE
  cl
}

# =================================================================
# 0-C  DFI POPULATION SYNTAX & SIMULATION FALLBACK
# =================================================================
.semantica_dfi_default_loadings <- function(n_items, loading_pattern, mean_loading) {
  switch(
    loading_pattern,
    "uniform" = rep(mean_loading, n_items),
    "strong_anchor" = if (n_items == 1L) mean_loading else c(mean_loading + 0.10, rep(mean_loading - 0.05, n_items - 1L)),
    "varied" = if (n_items == 1L) mean_loading else if (n_items == 2L) c(mean_loading + 0.08, mean_loading - 0.05) else c(mean_loading + 0.12, rep(mean_loading, n_items - 2L), mean_loading - 0.08),
    if (n_items == 1L) mean_loading else if (n_items == 2L) c(mean_loading + 0.08, mean_loading - 0.05) else c(mean_loading + 0.12, rep(mean_loading, n_items - 2L), mean_loading - 0.08)
  )
}

.semantica_dfi_loading_profile <- function(n_items, f_key, fitted_loadings,
                                           loading_pattern, mean_loading,
                                           embed_reliability = 1.0,
                                           announce_clamp = TRUE) {
  if (!is.null(fitted_loadings) && !is.null(fitted_loadings[[f_key]])) {
    raw_loads <- suppressWarnings(as.numeric(fitted_loadings[[f_key]]))
    raw_loads <- raw_loads[is.finite(raw_loads)]
    if (length(raw_loads) == 0L) {
      raw_loads <- .semantica_dfi_default_loadings(n_items, loading_pattern, mean_loading)
    } else if (length(raw_loads) < n_items) {
      raw_loads <- rep_len(raw_loads, n_items)
    } else if (length(raw_loads) > n_items) {
      raw_loads <- raw_loads[seq_len(n_items)]
    }
  } else {
    raw_loads <- .semantica_dfi_default_loadings(n_items, loading_pattern, mean_loading)
  }

  if (embed_reliability < 1.0) {
    rho_tt_safe <- max(0.50, embed_reliability)
    if (isTRUE(announce_clamp) && rho_tt_safe != embed_reliability) {
      message(sprintf("[Fix B] embed_reliability=%.2f below floor 0.50 -- clamped to 0.50.", embed_reliability))
    }
    raw_loads <- raw_loads * sqrt(rho_tt_safe)
  }
  pmax(0.35, pmin(0.95, raw_loads))
}

.semantica_dfi_factor_correlation <- function(n_factors, fitted_factor_cors = NULL,
                                              target_factor_cors = NULL) {
  if (!is.null(fitted_factor_cors) && is.matrix(fitted_factor_cors) &&
      nrow(fitted_factor_cors) == n_factors && ncol(fitted_factor_cors) == n_factors) {
    m <- fitted_factor_cors
  } else if (!is.null(target_factor_cors)) {
    if (is.numeric(target_factor_cors) && length(target_factor_cors) == 1L) {
      m <- matrix(target_factor_cors, n_factors, n_factors)
    } else {
      m <- as.matrix(target_factor_cors)
      if (nrow(m) != n_factors || ncol(m) != n_factors) {
        m <- matrix(0.30, n_factors, n_factors)
      }
    }
  } else {
    m <- matrix(0.30, n_factors, n_factors)
  }
  m[!is.finite(m)] <- 0
  m[m > 0.90] <- 0.90
  m[m < -0.90] <- -0.90
  diag(m) <- 1.0
  m
}

stabilize_covariance_matrix <- function(x, min_eigen = 1e-8) {
  if (!is.matrix(x)) x <- as.matrix(x)
  nms <- dimnames(x)
  x <- (x + t(x)) / 2
  diag(x) <- pmax(diag(x), .Machine$double.eps)
  ev <- eigen(x, symmetric = TRUE, only.values = TRUE)$values
  if (min(ev, na.rm = TRUE) < min_eigen) {
    x <- tryCatch(
      as.matrix(Matrix::nearPD(x, corr = FALSE, keepDiag = TRUE, maxit = 1000)$mat),
      error = function(e) {
        eig <- eigen(x, symmetric = TRUE)
        eig$values <- pmax(eig$values, min_eigen)
        y <- eig$vectors %*% diag(eig$values, length(eig$values)) %*% t(eig$vectors)
        diag(y) <- pmax(diag(y), .Machine$double.eps)
        y
      }
    )
  }
  dimnames(x) <- nms
  x
}

build_population_covariance_modelbased <- function(items_per_factor,
                                                   fitted_loadings = NULL,
                                                   fitted_factor_cors = NULL,
                                                   loading_pattern = "varied",
                                                   mean_loading = 0.70,
                                                   target_factor_cors = NULL,
                                                   embed_reliability = 1.0,
                                                   residual_inflation = 0.0) {
  counts <- as.integer(items_per_factor)
  if (length(counts) == 0L || any(!is.finite(counts)) || any(counts < 1L)) return(NULL)
  n_factors <- length(counts)
  n_items_total <- sum(counts)
  fnames <- paste0("F", seq_len(n_factors))
  lookup_keys <- if (!is.null(names(items_per_factor))) names(items_per_factor) else fnames
  item_names <- paste0("x", seq_len(n_items_total))

  lambda <- matrix(0, nrow = n_items_total, ncol = n_factors,
                   dimnames = list(item_names, fnames))
  item_counter <- 1L
  for (j in seq_len(n_factors)) {
    n_items <- counts[j]
    idx <- item_counter:(item_counter + n_items - 1L)
    item_counter <- item_counter + n_items
    lambda[idx, j] <- .semantica_dfi_loading_profile(
      n_items = n_items,
      f_key = lookup_keys[j],
      fitted_loadings = fitted_loadings,
      loading_pattern = loading_pattern,
      mean_loading = mean_loading,
      embed_reliability = embed_reliability,
      announce_clamp = FALSE
    )
  }

  phi <- .semantica_dfi_factor_correlation(n_factors, fitted_factor_cors, target_factor_cors)
  dimnames(phi) <- list(fnames, fnames)
  common_var <- diag(lambda %*% phi %*% t(lambda))
  uniqueness <- pmax(0.01, (1 - common_var) + residual_inflation)
  sigma <- lambda %*% phi %*% t(lambda) + diag(uniqueness, n_items_total)
  dimnames(sigma) <- list(item_names, item_names)
  stabilize_covariance_matrix(sigma)
}

.semantica_strict_search_reps <- function(dfi_reps, dfi_esem_reps) {
  dfi_reps <- suppressWarnings(as.integer(dfi_reps[1L]))
  dfi_esem_reps <- suppressWarnings(as.integer(dfi_esem_reps[1L]))
  if (!is.finite(dfi_reps) || dfi_reps < 1L) dfi_reps <- 500L
  if (!is.finite(dfi_esem_reps) || dfi_esem_reps < 1L) dfi_esem_reps <- dfi_reps
  max(20L, min(dfi_reps, dfi_esem_reps))
}

build_population_syntax_modelbased <- function(items_per_factor,
                                               fitted_loadings    = NULL,
                                               fitted_factor_cors = NULL,
                                               loading_pattern    = "varied",
                                               mean_loading       = 0.70,
                                               target_factor_cors = NULL,
                                               embed_reliability  = 1.0,
                                               residual_inflation = 0.0,
                                               syntax_mode        = c("dfi_package", "simulation")) {
  syntax_mode <- match.arg(syntax_mode)
  counts    <- as.integer(items_per_factor)
  n_factors <- length(counts)
  fnames      <- paste0("F", seq_len(n_factors))
  lookup_keys <- if (!is.null(names(items_per_factor))) names(items_per_factor) else fnames
  factor_lines <- vector("list", n_factors)
  item_counter <- 1L

  for (j in seq_len(n_factors)) {
    n_items    <- counts[j]
    items      <- paste0("x", item_counter:(item_counter + n_items - 1L))
    item_counter <- item_counter + n_items
    f_name     <- fnames[j]
    f_key      <- lookup_keys[j]

    raw_loads <- .semantica_dfi_loading_profile(
      n_items = n_items,
      f_key = f_key,
      fitted_loadings = fitted_loadings,
      loading_pattern = loading_pattern,
      mean_loading = mean_loading,
      embed_reliability = embed_reliability,
      announce_clamp = TRUE
    )
    terms  <- paste(sprintf("%.3f*%s", raw_loads, items), collapse = " + ")

    if (syntax_mode == "simulation") {
      residual_lines <- vapply(seq_along(items), function(k) {
        theta <- max(0.01, (1 - raw_loads[k]^2) + residual_inflation)
        sprintf("%s ~~ %.4f*%s", items[k], theta, items[k])
      }, character(1L))
      factor_lines[[j]] <- c(
        paste0(f_name, " =~ ", terms),
        residual_lines,
        sprintf("%s ~~ 1*%s", f_name, f_name)
      )
    } else {
      factor_lines[[j]] <- paste0(f_name, " =~ ", terms)
    }
  }

  correlation_lines <- list()
  if (n_factors >= 2L) {
    fc_mat <- .semantica_dfi_factor_correlation(n_factors, fitted_factor_cors, target_factor_cors)
    for (a in seq_len(n_factors - 1L)) {
      for (b in (a + 1L):n_factors) {
        r <- fc_mat[a, b]
        correlation_lines[[length(correlation_lines) + 1L]] <-
          sprintf("%s ~~ %.3f*%s", fnames[a], r, fnames[b])
      }
    }
  }
  lines <- c(
    unlist(factor_lines, use.names = FALSE),
    unlist(correlation_lines, use.names = FALSE)
  )
  paste(lines, collapse = "\n")
}

compute_dfi_by_simulation <- function(factors, items_per_factor, n_obs = 1000,
                                      fitted_loadings = NULL, fitted_factor_cors = NULL,
                                      loading_pattern = "varied", mean_loading = 0.70,
                                      target_factor_cors = NULL, embed_reliability = 1.0,
                                      residual_inflation = 0.0, reps = 500,
                                      estimator = "ML", n_cores = 1, verbose = TRUE,
                                      progress = verbose,
                                      simulation_input = c("auto", "covariance", "raw")) {
  start_time <- proc.time()[["elapsed"]]
  simulation_input <- match.arg(simulation_input)
  requested_workers <- n_cores
  n_cores <- .semantica_max_workers(n_cores)
  pop_model <- build_population_syntax_modelbased(items_per_factor, fitted_loadings, fitted_factor_cors,
                                                  loading_pattern, mean_loading, target_factor_cors,
                                                  embed_reliability, residual_inflation, "simulation")
  fit_syntax <- build_population_syntax_modelbased(items_per_factor, fitted_loadings, fitted_factor_cors,
                                                   loading_pattern, mean_loading, target_factor_cors,
                                                   embed_reliability, 0.0, "dfi_package")
  estimator_norm <- toupper(as.character(estimator %||% "ML")[1L])
  use_covariance_input <- simulation_input %in% c("auto", "covariance") && identical(estimator_norm, "ML")
  pop_cov <- NULL
  if (use_covariance_input) {
    pop_cov <- build_population_covariance_modelbased(
      items_per_factor = items_per_factor,
      fitted_loadings = fitted_loadings,
      fitted_factor_cors = fitted_factor_cors,
      loading_pattern = loading_pattern,
      mean_loading = mean_loading,
      target_factor_cors = target_factor_cors,
      embed_reliability = embed_reliability,
      residual_inflation = residual_inflation
    )
    use_covariance_input <- !is.null(pop_cov)
  }
  if (simulation_input == "covariance" && !use_covariance_input && verbose) {
    message("[DFI-SIM] covariance fallback unavailable for this estimator/model; using raw-data simulation.")
  }
  if (verbose) {
    cat("\n[DFI-SIM] Population model for simulation:\n", pop_model, "\n\n")
    cat(sprintf(
      "[DFI-SIM] Simulation input: %s\n",
      if (use_covariance_input) "Wishart sample covariance" else "lavaan::simulateData raw data"
    ))
  }
  with_task_seed <- .semantica_with_task_seed
  lavaan_se <- .semantica_fast_lavaan_se(estimator)
  stabilize_covariance <- stabilize_covariance_matrix
  sample_covariance <- function(pop_cov, n_obs) {
    p <- nrow(pop_cov)
    if (p < 2L || n_obs <= p + 2L) return(NULL)
    w <- tryCatch(stats::rWishart(1L, df = n_obs - 1L, Sigma = pop_cov)[, , 1L] / (n_obs - 1L),
                  error = function(e) NULL)
    if (is.null(w)) return(NULL)
    dimnames(w) <- dimnames(pop_cov)
    stabilize_covariance(w)
  }

  single_rep <- function(seed) {
    with_task_seed(seed, {
      fit_args <- if (use_covariance_input) {
        sim_cov <- sample_covariance(pop_cov, n_obs)
        if (is.null(sim_cov)) return(NULL)
        list(
          model = fit_syntax,
          sample.cov = sim_cov,
          sample.nobs = n_obs,
          std.lv = TRUE,
          estimator = estimator,
          sample.cov.rescale = TRUE
        )
      } else {
        dat <- tryCatch(lavaan::simulateData(pop_model, sample.nobs = n_obs), error = function(e) NULL)
        if (is.null(dat)) return(NULL)
        list(model = fit_syntax, data = dat, std.lv = TRUE, estimator = estimator)
      }
      if (!is.null(lavaan_se)) fit_args$se <- lavaan_se
      fit <- tryCatch(
        suppressWarnings(do.call(lavaan::cfa, fit_args)),
        error = function(e) NULL
      )
      converged <- tryCatch(isTRUE(lavaan::lavInspect(fit, "converged")), error = function(e) FALSE)
      if (is.null(fit) || !converged) return(NULL)
      fm <- tryCatch(lavaan::fitMeasures(fit, c("cfi", "tli", "rmsea", "srmr")), error = function(e) NULL)
      if (is.null(fm)) return(NULL)
      list(cfi = as.numeric(fm["cfi"]), tli = as.numeric(fm["tli"]),
           rmsea = as.numeric(fm["rmsea"]), srmr = as.numeric(fm["srmr"]))
    })
  }

  seeds <- sample.int(.Machine$integer.max, reps)
  results <- vector("list", reps)

  cl <- NULL
  if (n_cores > 1L) cl <- .semantica_make_dfi_cluster(n_cores)
  execution <- .semantica_dfi_execution(requested_workers, cl, seeds)
  observer <- .semantica_dfi_execution_observer(execution)
  if (!is.null(cl)) {
    on.exit(.semantica_stop_cluster(cl), add = TRUE)
    results <- .semantica_progress_par_lapply(
      cl, seeds, single_rep,
      progress = progress, observer = observer,
      label = "[DFI-SIM] Fallback CFA simulation refits",
      on_parallel_error = function(error) {
        .semantica_dfi_parallel_fallback(error, cl, verbose, "[DFI-SIM]")
        cl <<- NULL
      }
    )
  } else {
    results <- .semantica_progress_lapply(
      seeds, single_rep,
      progress = progress,
      label = "[DFI-SIM] Fallback CFA simulation refits"
    )
  }

  if (execution$retained_parallel_results + execution$retained_serial_results == 0L) {
    observer(list(type = "retained", indices = seq_along(results), backend = "serial"))
  }
  good <- Filter(Negate(is.null), results)
  if (length(good) == 0L) {
    if (verbose) message("[DFI-SIM] no successful fits in simulation.")
    return(.semantica_dfi_failed_result("model-based simulation", "model-based",
      "no successful fits in simulation", start_time, reps, length(results),
      n_obs = n_obs, model_syntax = fit_syntax, task_seeds = seeds,
      parallel_workers = n_cores, execution = .semantica_dfi_execution_snapshot(execution)))
  }

  cfi_v <- vapply(good, `[[`, numeric(1), "cfi")
  tli_v <- vapply(good, `[[`, numeric(1), "tli")
  rmsea_v <- vapply(good, `[[`, numeric(1), "rmsea")
  srmr_v <- vapply(good, `[[`, numeric(1), "srmr")

  # Higher-is-better fit indices need a lower-tail cutoff so most data
  # generated from the target model pass; RMSEA/SRMR use the upper tail.
  cfi_cut <- as.numeric(quantile(cfi_v, probs = 0.05, na.rm = TRUE))
  tli_cut <- as.numeric(quantile(tli_v, probs = 0.05, na.rm = TRUE))
  rmsea_cut <- as.numeric(quantile(rmsea_v, probs = 0.95, na.rm = TRUE))
  srmr_cut <- as.numeric(quantile(srmr_v, probs = 0.95, na.rm = TRUE))

  if (verbose) {
    cat(sprintf("[DFI-SIM] successful fits = %d / %d\n", length(good), reps))
    cat(sprintf("[DFI-SIM] cutoffs: CFI >= %.4f, TLI >= %.4f, RMSEA <= %.4f, SRMR <= %.4f\n",
                cfi_cut, tli_cut, rmsea_cut, srmr_cut))
  }
  list(
    cfi = cfi_cut, tli = tli_cut, rmsea = rmsea_cut, srmr = srmr_cut,
    was_degenerate = FALSE,
    telemetry = list(
      elapsed_seconds = unname(proc.time()[["elapsed"]] - start_time),
      cache_hit = FALSE,
      requested_reps = reps,
      completed_reps = length(results),
      successful_fits = length(good),
      failed_fits = max(0L, length(results) - length(good)),
      parallel_workers = n_cores,
      simulation_input = if (use_covariance_input) "covariance" else "raw_data",
      covariance_wishart = isTRUE(use_covariance_input),
      task_seeds = seeds, execution = .semantica_dfi_execution_snapshot(execution)
    )
  )
}

# =================================================================
# 0-C-ALT & 0-C-MAIN  SAFE DFI & MAIN ENTRY
# =================================================================
select_dfi_function <- function(data_type, is_one_factor) {
  switch(data_type,
         "continuous"  = if (is_one_factor) "cfaOne" else "cfaHB",
         "categorical" = if (is_one_factor) "catOne" else "catHB",
         "likert"      = if (is_one_factor) "catOne" else "catHB",
         "nonnormal"   = if (is_one_factor) "cfaOne" else "cfaHB",
         if (is_one_factor) "cfaOne" else "cfaHB")
}

extract_cutoffs_from_dfi_result <- function(dfi, level, criterion, verbose, n_factors = 1L, items_per_factor = 3L) {
  tab <- dfi$cutoffs
  if (is.null(tab)) { if (verbose) message("DFI: cutoffs table is NULL."); return(NULL) }
  cn <- colnames(tab); rn <- rownames(tab)
  unavailable <- function(reason) list(
    cfi = NA_real_, tli = NA_real_, rmsea = NA_real_, srmr = NA_real_,
    calibration_failed = TRUE, status = "unavailable", requested_level = level,
    requested_level_status = reason, available_rows = rn, raw_cutoff_table = tab,
    failure_reason = paste("Requested dynamic reference unavailable:", reason))
  if (!all(c("SRMR", "RMSEA", "CFI") %in% cn)) { if (verbose) message("DFI: unexpected columns."); return(NULL) }

  is_decimal_cell <- function(x) {
    if (is.null(x) || length(x) == 0L) return(FALSE)
    s <- trimws(as.character(x))
    if (nchar(s) == 0L || s == "NA") return(FALSE)
    if (grepl("%", s, fixed = TRUE)) return(FALSE)
    v <- suppressWarnings(as.numeric(s))
    if (is.na(v) || !is.finite(v)) return(FALSE)
    v > 0 && v < 2
  }

  row_has_decimal_cutoffs <- function(ri) {
    is_decimal_cell(tab[ri, "CFI"]) && is_decimal_cell(tab[ri, "RMSEA"]) && is_decimal_cell(tab[ri, "SRMR"])
  }
  decimal_rows <- which(vapply(seq_len(nrow(tab)), row_has_decimal_cutoffs, logical(1L)))

  if (length(decimal_rows) == 0L) return(NULL)

  lvl_name <- paste0("Level-", level)
  target_rows <- which(tolower(trimws(rn)) == tolower(lvl_name))
  if (length(target_rows) > 0L) {
    idx <- target_rows[1L]
    if (!row_has_decimal_cutoffs(idx)) {
      # If dynamic reports NONE for the requested level, falling back to a
      # different row would silently change the user's decision rule.
      if (verbose) message("DFI: requested ", lvl_name, " cutoffs are unavailable; using fallback calibration.")
      return(unavailable("requested_level_unavailable"))
    }
  } else {
    if (verbose) message("DFI: requested ", lvl_name, " row not found; reference unavailable (request mismatch).")
    return(unavailable("request_mismatch"))
  }

  parse_decimal <- function(x) suppressWarnings(as.numeric(trimws(as.character(x))))
  cfi <- parse_decimal(tab[idx, "CFI"])
  rmsea <- parse_decimal(tab[idx, "RMSEA"])
  srmr <- parse_decimal(tab[idx, "SRMR"])
  tli <- if ("TLI" %in% cn) parse_decimal(tab[idx, "TLI"]) else NA_real_

  rescale_if_needed <- function(v, is_cfi = FALSE) { if (is.na(v) || !is.finite(v)) return(v); if (v > 2) v / 100 else v }
  cfi <- rescale_if_needed(cfi, TRUE); rmsea <- rescale_if_needed(rmsea); srmr <- rescale_if_needed(srmr); tli <- rescale_if_needed(tli, TRUE)

  if (any(!is.finite(c(srmr, rmsea, cfi)))) return(NULL)

  raw_cutoffs <- list(cfi = cfi, tli = tli, rmsea = rmsea, srmr = srmr)
  degenerate_flags <- character(0)
  if (!is.na(rmsea) && rmsea > 0.25) degenerate_flags <- c(degenerate_flags, sprintf("RMSEA = %.4f", rmsea))
  if (!is.na(srmr)  && srmr  > 0.20) degenerate_flags <- c(degenerate_flags, sprintf("SRMR = %.4f", srmr))
  if (!is.na(cfi)   && cfi   < 0.80) degenerate_flags <- c(degenerate_flags, sprintf("CFI = %.4f", cfi))

  if (length(degenerate_flags) > 0L) {
    ipf_min <- min(as.integer(items_per_factor))
    if (!is.na(rmsea) && rmsea > 0.25) rmsea <- if (ipf_min <= 3L) 0.080 else if (n_factors >= 5L) 0.065 else 0.070
    if (!is.na(srmr)  && srmr  > 0.20) srmr  <- if (ipf_min <= 3L) 0.080 else 0.065
    if (!is.na(cfi)   && cfi   < 0.80) cfi   <- if (n_factors >= 5L) 0.940 else 0.950
    if (!is.na(tli)) tli <- cfi - 0.010
  }

  list(cfi = cfi, tli = if (!is.na(tli)) tli else cfi - 0.01, rmsea = rmsea, srmr = srmr,
       raw_cutoffs = raw_cutoffs, requested_level_status = "matched",
       chosen_row = rn[idx], level = level, criterion = criterion, was_degenerate = length(degenerate_flags) > 0L)
}

safe_compute_dfi <- function(model_syntax, factors, items_per_factor, n_obs = 1000, fitted_loadings = NULL,
                             fitted_factor_cors = NULL, loading_pattern = "varied", mean_loading = 0.70,
                             target_factor_cors = NULL, embed_reliability = 1.0, residual_inflation = 0.0,
                             data_type = "continuous", estimator = NULL, reps = 500, level = 1,
                             criterion = "Sensitivity", sim_reps = 500, sim_cores = 2L,
                             verbose = TRUE, prefer_simulation = FALSE,
                             simulation_input = c("auto", "covariance", "raw")) {
  sim_cores <- .semantica_max_workers(sim_cores)
  simulation_input <- match.arg(simulation_input)
  if (is.null(estimator)) estimator <- switch(data_type, "continuous" = "ML", "categorical" = "WLSMV", "likert" = "ML", "nonnormal" = "MLR")
  dfi_fn <- select_dfi_function(data_type, length(factors) == 1L)
  if (verbose && !isTRUE(prefer_simulation)) {
    message(sprintf(
      "[DFI] Strict-CFA fallback uses dynamic::%s; that engine does not expose per-rep progress, so a progress bar is only available if SEMANTICA switches to its simulation fallback.",
      dfi_fn
    ))
  } else if (verbose && isTRUE(prefer_simulation)) {
    message("[DFI] Strict-CFA fallback is using SEMANTICA's simulation engine directly for this search-time fallback.")
  }

  dynamic_optional <- function(name, ...) {
    fn <- tryCatch(getExportedValue("dynamic", name), error = function(e) NULL)
    if (is.null(fn)) {
      if (verbose) {
        message(sprintf(
          "[dynamic] %s is unavailable in the installed 'dynamic' package; using SEMANTICA's existing simulation fallback.",
          name
        ))
      }
      return(NULL)
    }
    fn(...)
  }

  dyn_out <- NULL
  if (!isTRUE(prefer_simulation)) {
    dyn_out <- tryCatch({
      withCallingHandlers({
        switch(dfi_fn,
               "cfaHB"  = dynamic::cfaHB(model = model_syntax, n = n_obs, reps = reps, plot = FALSE, manual = TRUE, estimator = estimator),
               "cfaOne" = dynamic::cfaOne(model = model_syntax, n = n_obs, reps = reps, plot = FALSE, manual = TRUE, estimator = estimator),
               "catHB"  = dynamic_optional("catHB", model = model_syntax, n = n_obs, reps = reps, plot = FALSE, manual = TRUE, estimator = "WLSMV"),
               "catOne" = dynamic_optional("catOne", model = model_syntax, n = n_obs, reps = reps, plot = FALSE, manual = TRUE, estimator = "WLSMV"),
               stop("Unsupported dfi function: ", dfi_fn))
      }, warning = function(w) invokeRestart("muffleWarning"))
    }, error = function(e) { if (verbose) message("[dynamic] error: ", conditionMessage(e)); NULL })
  }

  dynamic_reference_diagnostics <- NULL
  if (!is.null(dyn_out) && !is.null(dyn_out$cutoffs)) {
    cut <- tryCatch(extract_cutoffs_from_dfi_result(dyn_out, level, criterion, verbose, n_factors = length(factors), items_per_factor = items_per_factor), error = function(e) NULL)
    if (isTRUE(cut$calibration_failed)) dynamic_reference_diagnostics <- cut
    if (!is.null(cut) && !isTRUE(cut$calibration_failed)) { cut$dfi_function <- dfi_fn; cut$data_type <- data_type; cut$model_syntax <- model_syntax; cut$n_obs <- n_obs; return(cut) }
  }

  if (verbose) {
    if (isTRUE(prefer_simulation)) {
      message("[DFI-SAFE] running sim-based fallback...")
    } else {
      message("[dynamic] failed or returned NULL; running sim-based fallback...")
    }
  }
  sim_cut <- compute_dfi_by_simulation(factors, items_per_factor, n_obs, fitted_loadings, fitted_factor_cors,
                                       loading_pattern, mean_loading, target_factor_cors, embed_reliability,
                                       residual_inflation, sim_reps, estimator, sim_cores, verbose,
                                       simulation_input = simulation_input)
  if (!is.null(sim_cut) && !isTRUE(sim_cut$calibration_failed)) {
    sim_input <- sim_cut$telemetry$simulation_input %||% "raw_data"
    sim_cut$dfi_function <- if (identical(sim_input, "covariance")) "Wishart sample.cov+lavaan::cfa" else "simulateData+lavaan::cfa"
    sim_cut$data_type <- data_type
    sim_cut$dynamic_reference_diagnostics <- dynamic_reference_diagnostics
    sim_cut$model_syntax <- model_syntax
    sim_cut$n_obs <- n_obs
    return(sim_cut)
  }

  if (verbose) message("[DFI-SAFE] Simulation fallback failed -- using heuristic cutoffs.")
  heuristic <- compute_heuristic_cutoffs(length(factors), items_per_factor, n_obs)
  if (isTRUE(sim_cut$calibration_failed)) {
    heuristic$simulation_failure <- sim_cut
    heuristic$telemetry <- sim_cut$telemetry
  }
  heuristic$dynamic_reference_diagnostics <- dynamic_reference_diagnostics
  heuristic
}

compute_dfi_cutoffs_from_model_spec <- function(factors, items_per_factor, n_obs = 1000, fitted_loadings = NULL,
                                                fitted_factor_cors = NULL, loading_pattern = "varied", mean_loading = 0.70,
                                                target_factor_cors = NULL, embed_reliability = 1.0, residual_inflation = 0.0,
                                                data_type = c("continuous", "categorical", "likert", "nonnormal"),
                                                original_data = NULL, estimator = NULL, reps = 500, level = 1,
                                                criterion = c("Sensitivity", "Specificity"), verbose = TRUE,
                                                loading_source_label = NULL, n_cores = 2L,
                                                prefer_simulation = FALSE,
                                                sim_reps = NULL,
                                                simulation_input = c("auto", "covariance", "raw")) {
  criterion <- match.arg(criterion); data_type <- match.arg(data_type)
  simulation_input <- match.arg(simulation_input)
  if (data_type %in% c("likert", "nonnormal") && is.null(original_data)) { if (verbose) message("DFI: falling back to 'continuous'."); data_type <- "continuous" }
  if (is.null(estimator)) estimator <- switch(data_type, "continuous" = "ML", "categorical" = "WLSMV", "likert" = "ML", "nonnormal" = "MLR")
  reps <- suppressWarnings(as.integer(reps[1L]))
  if (!is.finite(reps) || reps < 1L) reps <- 500L
  sim_reps_eff <- if (is.null(sim_reps)) {
    max(200L, min(1000L, reps * 2L))
  } else {
    sim_reps_value <- suppressWarnings(as.integer(sim_reps[1L]))
    if (!is.finite(sim_reps_value) || sim_reps_value < 1L) {
      stop("'sim_reps' must be a positive integer when supplied.")
    }
    sim_reps_value
  }

  n_factors <- length(factors)
  using_fitted <- !is.null(fitted_loadings)
  source_label <- loading_source_label %||% if (using_fitted) "ESEM-fitted" else "prior-based"
  fix_b_active <- embed_reliability < 1.0 || residual_inflation > 0.0

  if (verbose) {
    cat("\n============================================================\n COMPUTING DFI CUTOFFS -- SEMANTICA\n")
    cat(sprintf("  Factors          : %d\n  Items per factor : %s\n  Sample size (N)  : %d\n", n_factors, paste(names(items_per_factor), items_per_factor, sep="=", collapse=", "), n_obs))
    cat(sprintf("  Loading source   : %s\n", source_label))
    cat(sprintf("  Data type        : %s | Estimator: %s | Reps: %d\n", data_type, estimator, reps))
    if (isTRUE(prefer_simulation) || !identical(sim_reps_eff, reps)) {
      cat(sprintf("  Simulation reps  : %d\n", sim_reps_eff))
    }
    cat("\n")
  }

  model_syntax <- build_population_syntax_modelbased(items_per_factor, fitted_loadings, fitted_factor_cors, loading_pattern, mean_loading, target_factor_cors, embed_reliability, 0.0, "dfi_package")

  cutoffs <- safe_compute_dfi(
    model_syntax = model_syntax,
    factors = factors,
    items_per_factor = items_per_factor,
    n_obs = n_obs,
    fitted_loadings = fitted_loadings,
    fitted_factor_cors = fitted_factor_cors,
    loading_pattern = loading_pattern,
    mean_loading = mean_loading,
    target_factor_cors = target_factor_cors,
    embed_reliability = embed_reliability,
    residual_inflation = residual_inflation,
    data_type = data_type,
    estimator = estimator,
    reps = reps,
    level = level,
    criterion = criterion,
    sim_reps = sim_reps_eff,
    sim_cores = n_cores,
    verbose = verbose,
    prefer_simulation = prefer_simulation,
    simulation_input = simulation_input
  )

  if (!is.null(cutoffs)) {
    if (is.null(cutoffs$dfi_function))  cutoffs$dfi_function <- "safe_compute_dfi"
    if (is.null(cutoffs$data_type))     cutoffs$data_type    <- data_type
    cutoffs$loading_source <- source_label
    cutoffs$loading_pattern <- loading_pattern; cutoffs$mean_loading <- mean_loading
    cutoffs$embed_reliability <- embed_reliability; cutoffs$residual_inflation <- residual_inflation
    cutoffs$fix_b_active <- fix_b_active
    cutoffs$dfi_requested_reps <- reps
    cutoffs$dfi_simulation_reps <- sim_reps_eff
  }
  cutoffs
}

# =================================================================
# 0-C-ESEM  ESEM-PARAMETRIC DFI CALIBRATION
# =================================================================
stabilize_correlation_matrix <- function(x, min_eigen = 1e-5) {
  if (!is.matrix(x)) x <- as.matrix(x)
  nms <- dimnames(x)
  x <- (x + t(x)) / 2
  d <- sqrt(pmax(diag(x), .Machine$double.eps))
  x <- x / tcrossprod(d)
  x[row(x) != col(x)] <- pmin(pmax(x[row(x) != col(x)], -0.999), 0.999)
  diag(x) <- 1

  ev <- eigen(x, symmetric = TRUE, only.values = TRUE)$values
  if (min(ev, na.rm = TRUE) < min_eigen) {
    x <- tryCatch(
      as.matrix(Matrix::nearPD(x, corr = TRUE, keepDiag = TRUE, maxit = 1000)$mat),
      error = function(e) {
        eig <- eigen(x, symmetric = TRUE)
        eig$values <- pmax(eig$values, min_eigen)
        y <- eig$vectors %*% diag(eig$values, length(eig$values)) %*% t(eig$vectors)
        y / tcrossprod(sqrt(pmax(diag(y), .Machine$double.eps)))
      }
    )
    diag(x) <- 1
  }
  dimnames(x) <- nms
  x
}

sample_correlation_from_population <- function(pop_cor, n_obs) {
  p <- nrow(pop_cor)
  if (p < 2L || n_obs <= p + 2L) return(NULL)
  w <- tryCatch(stats::rWishart(1L, df = n_obs - 1L, Sigma = pop_cor)[, , 1L] / (n_obs - 1L),
                error = function(e) NULL)
  if (is.null(w)) return(NULL)
  stabilize_correlation_matrix(w)
}

dfi_tail_probability <- function(level = 1, criterion = "Sensitivity") {
  # Dynamic-fit logic is percentile based: retain most samples generated from
  # the target population model. Level 1 uses the conventional 95% retention;
  # higher levels trade some sensitivity for a less severe target-model screen.
  lvl <- suppressWarnings(as.integer(level))
  if (!is.finite(lvl) || lvl < 1L) lvl <- 1L
  base <- switch(as.character(min(lvl, 3L)), "1" = 0.05, "2" = 0.10, "3" = 0.15, 0.05)
  if (identical(tolower(criterion), "specificity")) base <- max(base, 0.10)
  base
}

make_semantic_approx_population <- function(esem_fit, observed_cor,
                                            residual_cap_quantile = 0.95,
                                            embed_reliability = 1.0,
                                            verbose = TRUE) {
  if (is.null(esem_fit) || is.null(observed_cor)) return(NULL)

  pop_cov <- tryCatch(lavaan::fitted(esem_fit)$cov, error = function(e) NULL)
  pop_cov <- .semantica_restore_lavaan_observed_names(
    pop_cov, attr(esem_fit, "semantica_lavaan_name_map", exact = TRUE)
  )
  if (is.null(pop_cov) || !is.matrix(pop_cov) || any(!is.finite(pop_cov))) {
    if (verbose) message("[SEMANTIC-DFI] Could not extract model-implied covariance.")
    return(NULL)
  }
  pop_cor <- stabilize_correlation_matrix(pop_cov)
  item_names <- rownames(pop_cor)
  if (is.null(item_names) || length(item_names) < 2L) return(NULL)

  observed_cor <- tryCatch(stabilize_correlation_matrix(observed_cor), error = function(e) NULL)
  if (is.null(observed_cor)) return(NULL)
  common <- intersect(item_names, rownames(observed_cor))
  common <- intersect(common, colnames(observed_cor))
  if (length(common) != length(item_names)) {
    if (verbose) message("[SEMANTIC-DFI] Observed and implied matrices do not align.")
    return(NULL)
  }
  pop_cor <- pop_cor[item_names, item_names, drop = FALSE]
  observed_cor <- observed_cor[item_names, item_names, drop = FALSE]

  residual <- observed_cor - pop_cor
  diag(residual) <- 0
  off <- lower.tri(residual) | upper.tri(residual)
  residual_vals <- abs(residual[off])
  residual_vals <- residual_vals[is.finite(residual_vals)]
  if (length(residual_vals) == 0L) return(NULL)

  residual_cap_quantile <- as.numeric(residual_cap_quantile)
  if (!is.finite(residual_cap_quantile) || residual_cap_quantile <= 0 || residual_cap_quantile >= 1) {
    residual_cap_quantile <- 0.95
  }
  resid_cap <- as.numeric(stats::quantile(residual_vals, residual_cap_quantile, na.rm = TRUE, names = FALSE))
  if (is.finite(resid_cap) && resid_cap > 0) {
    residual[off] <- sign(residual[off]) * pmin(abs(residual[off]), resid_cap)
  }

  reliability <- suppressWarnings(as.numeric(embed_reliability))
  if (!is.finite(reliability)) reliability <- 1.0
  reliability <- min(1.0, max(0.50, reliability))

  approx_cor <- pop_cor + residual
  if (reliability < 1.0) {
    # Optional attenuation follows the existing SEMANTICA proxy-reliability
    # logic: a less reliable embedding proxy should not imply stronger
    # population correlations than its semantic source can support.
    approx_cor[off] <- approx_cor[off] * sqrt(reliability)
  }
  approx_cor <- stabilize_correlation_matrix(approx_cor)
  dimnames(approx_cor) <- list(item_names, item_names)

  list(
    pop_cor = pop_cor,
    observed_cor = observed_cor,
    approx_cor = approx_cor,
    residual = residual,
    residual_vals = residual_vals,
    residual_cap_quantile = residual_cap_quantile,
    residual_q95 = as.numeric(stats::quantile(residual_vals, 0.95, na.rm = TRUE, names = FALSE)),
    residual_max = max(residual_vals, na.rm = TRUE),
    embed_reliability = reliability,
    item_names = item_names
  )
}

make_semantic_misspecified_population <- function(acceptable_cor, observed_cor = NULL,
                                                  factor_assignment = NULL, factors = NULL,
                                                  strength = 1.0) {
  if (is.null(acceptable_cor)) return(NULL)
  m <- as.matrix(acceptable_cor)
  item_names <- rownames(m)
  if (is.null(item_names) || length(item_names) < 2L) return(NULL)
  off <- row(m) != col(m)

  strength <- suppressWarnings(as.numeric(strength))
  if (!is.finite(strength) || strength <= 0) strength <- 1.0
  strength <- min(2.0, strength)

  if (!is.null(factor_assignment) && !is.null(factors)) {
    fa <- as.character(factor_assignment[item_names])
    same <- outer(fa, fa, "==") & off & !is.na(outer(fa, fa, "=="))
    between <- (!same) & off
    # Misspecification alternative: slightly weaker monotrait covariance and
    # stronger heterotrait covariance mimic weak indicators and factor blurring.
    m[same] <- m[same] * (1 - 0.10 * strength)
    m[between] <- m[between] + 0.04 * strength * (1 - abs(m[between]))
  }

  source_cor <- if (!is.null(observed_cor)) as.matrix(observed_cor) else m
  if (!is.null(rownames(source_cor)) && all(item_names %in% rownames(source_cor))) {
    source_cor <- source_cor[item_names, item_names, drop = FALSE]
  }
  pair_strength <- abs(source_cor)
  pair_vals <- pair_strength[lower.tri(pair_strength)]
  pair_vals <- pair_vals[is.finite(pair_vals)]
  if (length(pair_vals) > 0L) {
    top_cut <- as.numeric(stats::quantile(pair_vals, 0.95, na.rm = TRUE, names = FALSE))
    local_pairs <- off & pair_strength >= top_cut
    # Pair-specific residual covariance approximates wording/local-dependence
    # misspecification, which global ESEM loadings should not fully absorb.
    m[local_pairs] <- m[local_pairs] + 0.07 * strength * (1 - abs(m[local_pairs]))
  }

  m[off] <- pmin(pmax(m[off], -0.95), 0.95)
  diag(m) <- 1
  stabilize_correlation_matrix(m)
}

select_roc_cutoff <- function(good, bad, higher_is_better = TRUE,
                              tail_prob = 0.05,
                              criterion = "Sensitivity") {
  good <- good[is.finite(good)]
  bad <- bad[is.finite(bad)]
  if (length(good) == 0L) return(list(cutoff = NA_real_, sensitivity = NA_real_, specificity = NA_real_))
  fallback <- if (higher_is_better) {
    as.numeric(stats::quantile(good, probs = tail_prob, na.rm = TRUE, names = FALSE))
  } else {
    as.numeric(stats::quantile(good, probs = 1 - tail_prob, na.rm = TRUE, names = FALSE))
  }
  if (length(bad) == 0L) return(list(cutoff = fallback, sensitivity = 1 - tail_prob, specificity = NA_real_))

  candidates <- sort(unique(c(good, bad, fallback)))
  sensitivity <- if (higher_is_better) {
    vapply(candidates, function(cut) mean(good >= cut, na.rm = TRUE), numeric(1L))
  } else {
    vapply(candidates, function(cut) mean(good <= cut, na.rm = TRUE), numeric(1L))
  }
  specificity <- if (higher_is_better) {
    vapply(candidates, function(cut) mean(bad < cut, na.rm = TRUE), numeric(1L))
  } else {
    vapply(candidates, function(cut) mean(bad > cut, na.rm = TRUE), numeric(1L))
  }

  target <- 1 - tail_prob
  crit <- tolower(criterion)
  if (identical(crit, "specificity")) {
    ok <- specificity >= target
    score <- sensitivity
  } else if (identical(crit, "sensitivity")) {
    ok <- sensitivity >= target
    score <- specificity
  } else {
    ok <- rep(TRUE, length(candidates))
    score <- sensitivity + specificity - 1
  }
  if (!any(ok, na.rm = TRUE)) {
    ok <- rep(TRUE, length(candidates))
    score <- sensitivity + specificity - 1
  }
  idx_pool <- which(ok)
  score_pool <- score[idx_pool]
  best_score <- max(score_pool, na.rm = TRUE)
  idx_pool <- idx_pool[score_pool >= best_score - 1e-12]
  idx <- if (higher_is_better) idx_pool[which.max(candidates[idx_pool])] else idx_pool[which.min(candidates[idx_pool])]
  list(cutoff = candidates[idx], sensitivity = sensitivity[idx], specificity = specificity[idx])
}

compute_esem_parametric_dfi_cutoffs <- function(esem_fit, esem_syntax, factors, items_per_factor,
                                                n_obs = 1000, estimator = "ML",
                                                rotation = "geomin",
                                                rotation_args = list(geomin.epsilon = 0.50),
                                                reps = 100L, level = 1,
                                                criterion = "Sensitivity",
                                                n_cores = 1L, iter_max = 1000L,
                                                verbose = TRUE,
                                                progress = verbose,
                                                cache = NULL, cluster = NULL,
                                                adaptive = FALSE, adaptive_min_reps = NULL,
                                                adaptive_batch_reps = 50L,
                                                adaptive_tol = 0.002,
                                                adaptive_stable_batches = 2L, bounds = "none") {
  if (is.null(esem_fit) || is.null(esem_syntax)) return(NULL)
  start_time <- proc.time()[["elapsed"]]
  reps <- max(20L, as.integer(reps))
  requested_workers <- n_cores
  n_cores <- .semantica_max_workers(n_cores)

  pop_cov <- tryCatch(lavaan::fitted(esem_fit)$cov, error = function(e) NULL)
  pop_cov <- .semantica_restore_lavaan_observed_names(
    pop_cov, attr(esem_fit, "semantica_lavaan_name_map", exact = TRUE)
  )
  if (is.null(pop_cov) || !is.matrix(pop_cov) || any(!is.finite(pop_cov))) {
    if (verbose) message("[ESEM-DFI] Could not extract model-implied covariance.")
    return(NULL)
  }
  pop_cor <- stabilize_correlation_matrix(pop_cov)
  item_names <- rownames(pop_cor)
  if (is.null(item_names) || length(item_names) < 2L) return(NULL)

  tail_prob <- dfi_tail_probability(level, criterion)
  cache_target <- list(
    kind = "esem_parametric",
    pop_cor = pop_cor,
    syntax = esem_syntax,
    factors = factors,
    items_per_factor = items_per_factor,
    n_obs = n_obs,
    estimator = estimator, bounds = bounds,
    rotation = rotation,
    rotation_args = rotation_args,
    reps = reps,
    level = level,
    criterion = criterion,
    iter_max = iter_max,
    adaptive = isTRUE(adaptive),
    adaptive_min_reps = adaptive_min_reps,
    adaptive_batch_reps = adaptive_batch_reps,
    adaptive_tol = adaptive_tol,
    adaptive_stable_batches = adaptive_stable_batches
  )
  cached <- .semantica_dfi_cache_get(cache, cache_target)
  if (!is.null(cached)) {
    if (verbose) cat("[ESEM-DFI] Reusing identical cached DFI calibration.\n")
    return(cached)
  }
  seeds <- sample.int(.Machine$integer.max, reps)
  with_task_seed <- .semantica_with_task_seed

  single_rep <- function(seed) {
    .semantica_dfi_esem_task(seed, pop_cor, item_names, esem_syntax, n_obs,
      estimator, rotation, rotation_args, iter_max, bounds = bounds)
  }

  if (verbose) {
    cat("\n============================================================\n")
    cat(" COMPUTING DFI CUTOFFS -- ESEM-PARAMETRIC SEMANTIC PROXY\n")
    cat(sprintf("  Factors          : %d\n", length(factors)))
    cat(sprintf("  Items per factor : %s\n", paste(names(items_per_factor), items_per_factor, sep = "=", collapse = ", ")))
    cat(sprintf("  Sample size (N)  : %d | Reps: %d | Tail: %.2f\n", n_obs, reps, tail_prob))
    cat(sprintf("  Rotation         : %s | Estimator: %s\n\n", rotation, estimator))
  }

  cl <- if (is.function(cluster)) cluster() else cluster
  owns_cluster <- FALSE
  if (is.null(cl) && n_cores > 1L) {
    cl <- .semantica_make_dfi_cluster(n_cores)
    owns_cluster <- !is.null(cl)
    if (owns_cluster) on.exit(.semantica_stop_cluster(cl), add = TRUE)
  }
  execution <- .semantica_dfi_execution(requested_workers, cl, seeds)
  if (!is.null(cl)) {
    n_cores <- max(1L, length(cl))
    export_env <- new.env(parent = emptyenv())
    export_env$pop_cor <- pop_cor
    export_env$item_names <- item_names
    export_env$n_obs <- n_obs
    export_env$estimator <- estimator
    export_env$bounds <- bounds
    export_env$rotation <- rotation
    export_env$rotation_args <- rotation_args
    export_env$iter_max <- iter_max
    export_env$esem_syntax <- esem_syntax
    export_env$sample_correlation_from_population <- sample_correlation_from_population
    export_env$stabilize_correlation_matrix <- stabilize_correlation_matrix
    export_env$run_esem_on_matrix <- run_esem_on_matrix
    export_env$.semantica_esem_progress <- .semantica_esem_progress
    export_env$.semantica_solver_state <- .semantica_solver_state
    for (fn in c(
      ".semantica_dfi_esem_task", ".semantica_with_task_seed",
      "%||%", ".semantica_fast_lavaan_se", ".semantica_try_lavaan",
      "is_admissible_esem_fit", ".semantica_assess_esem_fit",
      "assess_esem_admissibility", ".semantica_safe_lav_inspect",
      ".semantica_collect_numeric", ".semantica_numeric_matrix"
    )) {
      if (exists(fn, mode = "function")) export_env[[fn]] <- get(fn)
    }
    cl <- .semantica_dfi_export_or_serial(cl, export_env, verbose, "[ESEM-DFI]",
      observer = .semantica_dfi_execution_observer(execution))
  }
  run_batch <- function(batch, first_batch = FALSE) {
    label <- if (isTRUE(first_batch)) "[ESEM-DFI] Parametric semantic-proxy refits" else NULL
    indices <- execution$scheduled + seq_along(batch)
    execution$scheduled <- execution$scheduled + length(batch)
    observer <- .semantica_dfi_execution_observer(execution, indices)
    batch_results <- if (!is.null(cl)) {
      .semantica_progress_par_lapply(
        cl, batch, single_rep, progress = progress, label = label, observer = observer,
        on_parallel_error = function(error) {
          .semantica_dfi_parallel_fallback(error, cl, verbose, "[ESEM-DFI]")
          cl <<- NULL
        }
      )
    } else {
      values <- .semantica_progress_lapply(batch, single_rep, progress = progress, label = label)
      observer(list(type = "retained", indices = seq_along(batch), backend = "serial"))
      values
    }
    .semantica_dfi_collect_batch(batch_results, execution, preserve_failure = FALSE)
  }
  estimate_cutoffs <- function(batch_results) {
    batch_good <- Filter(Negate(is.null), batch_results)
    if (length(batch_good) < 20L) return(NULL)
    list(
      cfi = as.numeric(stats::quantile(vapply(batch_good, `[[`, numeric(1L), "cfi"),
                                       probs = tail_prob, na.rm = TRUE, names = FALSE)),
      tli = as.numeric(stats::quantile(vapply(batch_good, `[[`, numeric(1L), "tli"),
                                       probs = tail_prob, na.rm = TRUE, names = FALSE)),
      rmsea = as.numeric(stats::quantile(vapply(batch_good, `[[`, numeric(1L), "rmsea"),
                                         probs = 1 - tail_prob, na.rm = TRUE, names = FALSE)),
      srmr = as.numeric(stats::quantile(vapply(batch_good, `[[`, numeric(1L), "srmr"),
                                        probs = 1 - tail_prob, na.rm = TRUE, names = FALSE))
    )
  }
  run <- .semantica_dfi_adaptive_batches(
    seeds, run_batch, estimate_cutoffs,
    enabled = adaptive,
    min_reps = adaptive_min_reps,
    batch_reps = adaptive_batch_reps,
    cutoff_tol = adaptive_tol,
    stable_batches = adaptive_stable_batches
  )
  results <- run$results

  good <- Filter(Negate(is.null), results)
  min_success <- max(20L, ceiling(length(results) * 0.40))
  if (length(good) < min_success) {
    reason <- sprintf(
      "insufficient successful ESEM-parametric DFI refits (%d/%d; minimum %d)",
      length(good), length(results), min_success
    )
    if (verbose) {
      message(sprintf("[ESEM-DFI] Only %d/%d successful fits; falling back.", length(good), reps))
    }
    failed <- .semantica_dfi_failed_result(
      dfi_function = "ESEM-parametric semantic-proxy simulation",
      cutoff_calibration = "ESEM-parametric",
      failure_reason = reason,
      start_time = start_time,
      requested_reps = reps,
      completed_reps = length(results),
      successful_results = good,
      n_obs = n_obs,
      model_syntax = esem_syntax,
      task_seeds = seeds[seq_along(results)],
      parallel_workers = n_cores,
      adaptive_telemetry = run$telemetry,
      execution = .semantica_dfi_execution_snapshot(execution),
      extra = list(data_type = "semantic_proxy_continuous",
        simulation_provenance = list(fit_diagnostics = execution$fit_diagnostics))
    )
    .semantica_dfi_cache_set(cache, cache_target, failed)
    return(failed)
  }

  cfi_v <- vapply(good, `[[`, numeric(1L), "cfi")
  tli_v <- vapply(good, `[[`, numeric(1L), "tli")
  rmsea_v <- vapply(good, `[[`, numeric(1L), "rmsea")
  srmr_v <- vapply(good, `[[`, numeric(1L), "srmr")

  cut <- list(
    cfi = as.numeric(stats::quantile(cfi_v, probs = tail_prob, na.rm = TRUE, names = FALSE)),
    tli = as.numeric(stats::quantile(tli_v, probs = tail_prob, na.rm = TRUE, names = FALSE)),
    rmsea = as.numeric(stats::quantile(rmsea_v, probs = 1 - tail_prob, na.rm = TRUE, names = FALSE)),
    srmr = as.numeric(stats::quantile(srmr_v, probs = 1 - tail_prob, na.rm = TRUE, names = FALSE)),
    was_degenerate = FALSE,
    dfi_function = "ESEM-parametric semantic-proxy simulation",
    data_type = "semantic_proxy_continuous",
    loading_source = "ESEM-implied covariance",
    cutoff_calibration = "ESEM-parametric",
    simulation_provenance = list(fit_diagnostics = execution$fit_diagnostics),
    successful_fits = length(good),
    requested_reps = reps,
    tail_probability = tail_prob,
    model_syntax = esem_syntax,
    n_obs = n_obs,
    telemetry = c(
      list(
        elapsed_seconds = .semantica_dfi_elapsed(start_time),
        cache_hit = FALSE,
        requested_reps = reps,
        completed_reps = length(results),
        successful_fits = length(good),
        failed_fits = max(0L, length(results) - length(good)),
        parallel_workers = n_cores,
        task_seeds = seeds[seq_along(results)]
      ),
      .semantica_dfi_fit_telemetry(good),
      list(adaptive = run$telemetry, execution = .semantica_dfi_execution_snapshot(execution))
    )
  )

  if (verbose) {
    cat(.semantica_dfi_completion_message(
      "ESEM-DFI", cut$telemetry, reps, length(good)
    ), "\n", sep = "")
    cat(sprintf("[ESEM-DFI] cutoffs: CFI >= %.4f, TLI >= %.4f, RMSEA <= %.4f, SRMR <= %.4f\n",
                cut$cfi, cut$tli, cut$rmsea, cut$srmr))
    cat(sprintf("[ESEM-DFI] elapsed: %.1fs | requested workers: %d | successful alternative-solver refits: %d\n",
                cut$telemetry$elapsed_seconds,
                cut$telemetry$execution$requested_workers,
                cut$telemetry$successful_fallback_attempt))
    cat(sprintf("[ESEM-DFI] execution mode: %s | dispatch recoveries: %d\n",
      cut$telemetry$execution$completion_backend, length(cut$telemetry$execution$recovery_events)))
  }
  .semantica_dfi_cache_set(cache, cache_target, cut)
  cut
}

# Distribution-free order-statistic intervals for Monte Carlo quantiles. These
# describe refit Monte Carlo uncertainty, never participant sampling uncertainty.
.semantica_dfi_quantile_intervals <- function(metrics, tail_probability, confidence = .95) {
  do.call(rbind, lapply(names(metrics), function(id) {
    x <- sort(metrics[[id]][is.finite(metrics[[id]])]); n <- length(x)
    p <- if (id %in% c("cfi", "tli")) tail_probability else 1 - tail_probability
    alpha <- (1 - confidence) / 2
    lo <- stats::qbinom(alpha, n, p)
    hi <- stats::qbinom(1 - alpha, n, p) + 1L
    data.frame(metric = id, probability = p, n_successful = n, confidence = confidence,
      lower = if (lo < 1L) -Inf else x[lo], upper = if (hi > n) Inf else x[hi],
      method = "binomial_order_statistic_conditional_Monte_Carlo")
  }))
}

compute_semantic_approx_dfi_cutoffs <- function(esem_fit, esem_syntax, factors, items_per_factor,
                                                observed_cor = NULL,
                                                n_obs = 1000, estimator = "ML",
                                                rotation = "geomin",
                                                rotation_args = list(geomin.epsilon = 0.50),
                                                reps = 100L, level = 1,
                                                criterion = "Sensitivity",
                                                n_cores = 1L, iter_max = 1000L,
                                                residual_cap_quantile = 0.95,
                                                embed_reliability = 1.0,
                                                verbose = TRUE,
                                                progress = verbose,
                                                cache = NULL, cluster = NULL,
                                                adaptive = FALSE, adaptive_min_reps = NULL,
                                                adaptive_batch_reps = 50L,
                                                adaptive_tol = 0.002,
                                                adaptive_stable_batches = 2L, bounds = "none") {
  if (is.null(esem_fit) || is.null(esem_syntax) || is.null(observed_cor)) return(NULL)
  start_time <- proc.time()[["elapsed"]]
  reps <- max(20L, as.integer(reps))
  requested_workers <- n_cores
  n_cores <- .semantica_max_workers(n_cores)

  pop_cov <- tryCatch(lavaan::fitted(esem_fit)$cov, error = function(e) NULL)
  pop_cov <- .semantica_restore_lavaan_observed_names(
    pop_cov, attr(esem_fit, "semantica_lavaan_name_map", exact = TRUE)
  )
  if (is.null(pop_cov) || !is.matrix(pop_cov) || any(!is.finite(pop_cov))) {
    if (verbose) message("[SEMANTIC-DFI] Could not extract model-implied covariance.")
    return(NULL)
  }
  raw_observed_cor <- observed_cor
  pop_cor <- stabilize_correlation_matrix(pop_cov)
  item_names <- rownames(pop_cor)
  if (is.null(item_names) || length(item_names) < 2L) return(NULL)

  observed_cor <- tryCatch(stabilize_correlation_matrix(observed_cor), error = function(e) NULL)
  if (is.null(observed_cor)) return(NULL)
  common <- intersect(item_names, rownames(observed_cor))
  common <- intersect(common, colnames(observed_cor))
  if (length(common) != length(item_names)) {
    if (verbose) message("[SEMANTIC-DFI] Observed and implied matrices do not align.")
    return(NULL)
  }
  pop_cor <- pop_cor[item_names, item_names, drop = FALSE]
  observed_cor <- observed_cor[item_names, item_names, drop = FALSE]

  # The exact ESEM-parametric DFI simulates from the fitted model alone. Here
  # we retain the warm-up ESEM residual pattern because embedding-derived item
  # correlations are semantic proxies, not a direct sample from an exact SEM
  # population. Robust capping prevents a few local-dependence pairs from
  # defining the whole approximate-fit reference distribution.
  residual <- observed_cor - pop_cor
  diag(residual) <- 0
  off <- lower.tri(residual) | upper.tri(residual)
  residual_vals <- abs(residual[off])
  residual_vals <- residual_vals[is.finite(residual_vals)]
  if (length(residual_vals) == 0L) return(NULL)
  residual_cap_quantile <- as.numeric(residual_cap_quantile)
  if (!is.finite(residual_cap_quantile) || residual_cap_quantile <= 0 || residual_cap_quantile >= 1) {
    residual_cap_quantile <- 0.95
  }
  resid_cap <- as.numeric(stats::quantile(residual_vals, residual_cap_quantile, na.rm = TRUE, names = FALSE))
  if (is.finite(resid_cap) && resid_cap > 0) {
    residual[off] <- sign(residual[off]) * pmin(abs(residual[off]), resid_cap)
  }

  reliability <- suppressWarnings(as.numeric(embed_reliability))
  if (!is.finite(reliability)) reliability <- 1.0
  reliability <- min(1.0, max(0.50, reliability))
  approx_cor <- pop_cor + residual
  if (reliability < 1.0) {
    # Reliability attenuation is optional and mirrors the existing CFA-style
    # DFI logic: lower semantic proxy reliability should not imply stronger
    # population correlations than the embedding source can support.
    approx_cor[off] <- approx_cor[off] * sqrt(reliability)
  }
  raw_approx_cor <- approx_cor
  approx_cor <- stabilize_correlation_matrix(approx_cor)
  dimnames(approx_cor) <- list(item_names, item_names)

  tail_prob <- dfi_tail_probability(level, criterion)
  cache_target <- list(
    kind = "semantic_approx",
    provenance_version = "conditional-simulation-v3",
    approx_cor = approx_cor,
    syntax = esem_syntax,
    factors = factors,
    items_per_factor = items_per_factor,
    n_obs = n_obs,
    estimator = estimator, bounds = bounds,
    rotation = rotation,
    rotation_args = rotation_args,
    reps = reps,
    level = level,
    criterion = criterion,
    iter_max = iter_max,
    residual_cap_quantile = residual_cap_quantile,
    embed_reliability = reliability,
    adaptive = isTRUE(adaptive),
    adaptive_min_reps = adaptive_min_reps,
    adaptive_batch_reps = adaptive_batch_reps,
    adaptive_tol = adaptive_tol,
    adaptive_stable_batches = adaptive_stable_batches
  )
  cached <- .semantica_dfi_cache_get(cache, cache_target)
  if (!is.null(cached)) {
    if (verbose) cat("[SEMANTIC-DFI] Reusing identical cached DFI calibration.\n")
    return(cached)
  }
  seeds <- sample.int(.Machine$integer.max, reps)
  with_task_seed <- .semantica_with_task_seed

  single_rep <- function(seed) {
    .semantica_dfi_esem_task(seed, approx_cor, item_names, esem_syntax, n_obs,
      estimator, rotation, rotation_args, iter_max, bounds = bounds)
  }

  if (verbose) {
    cat("\n============================================================\n")
    cat(" COMPUTING DFI CUTOFFS -- ESEM SEMANTIC-APPROXIMATE PROXY\n")
    cat(sprintf("  Factors          : %d\n", length(factors)))
    cat(sprintf("  Items per factor : %s\n", paste(names(items_per_factor), items_per_factor, sep = "=", collapse = ", ")))
    cat(sprintf("  Sample size (N)  : %d | Reps: %d | Tail: %.2f\n", n_obs, reps, tail_prob))
    cat(sprintf("  Rotation         : %s | Estimator: %s\n", rotation, estimator))
    cat(sprintf("  Residual cap q   : %.2f | q95 |r| = %.4f | max |r| = %.4f\n\n",
                residual_cap_quantile,
                as.numeric(stats::quantile(residual_vals, 0.95, na.rm = TRUE, names = FALSE)),
                max(residual_vals, na.rm = TRUE)))
  }

  cl <- if (is.function(cluster)) cluster() else cluster
  if (is.null(cl) && n_cores > 1L) {
    cl <- .semantica_make_dfi_cluster(n_cores)
    if (!is.null(cl)) on.exit(.semantica_stop_cluster(cl), add = TRUE)
  }
  execution <- .semantica_dfi_execution(requested_workers, cl, seeds)
  if (!is.null(cl)) {
    n_cores <- max(1L, length(cl))
    export_env <- new.env(parent = emptyenv())
    export_env$approx_cor <- approx_cor
    export_env$item_names <- item_names
    export_env$n_obs <- n_obs
    export_env$estimator <- estimator
    export_env$bounds <- bounds
    export_env$rotation <- rotation
    export_env$rotation_args <- rotation_args
    export_env$iter_max <- iter_max
    export_env$esem_syntax <- esem_syntax
    export_env$sample_correlation_from_population <- sample_correlation_from_population
    export_env$stabilize_correlation_matrix <- stabilize_correlation_matrix
    export_env$run_esem_on_matrix <- run_esem_on_matrix
    export_env$.semantica_esem_progress <- .semantica_esem_progress
    export_env$.semantica_solver_state <- .semantica_solver_state
    for (fn in c(
      ".semantica_dfi_esem_task", ".semantica_with_task_seed",
      "%||%", ".semantica_fast_lavaan_se", ".semantica_try_lavaan",
      "is_admissible_esem_fit", ".semantica_assess_esem_fit",
      "assess_esem_admissibility", ".semantica_safe_lav_inspect",
      ".semantica_collect_numeric", ".semantica_numeric_matrix"
    )) {
      if (exists(fn, mode = "function")) export_env[[fn]] <- get(fn)
    }
    cl <- .semantica_dfi_export_or_serial(cl, export_env, verbose, "[SEMANTIC-DFI]",
      observer = .semantica_dfi_execution_observer(execution))
  }
  run_batch <- function(batch, first_batch = FALSE) {
    label <- if (isTRUE(first_batch)) "[SEMANTIC-DFI] Approximate-proxy refits" else NULL
    indices <- execution$scheduled + seq_along(batch)
    execution$scheduled <- execution$scheduled + length(batch)
    observer <- .semantica_dfi_execution_observer(execution, indices)
    batch_results <- if (!is.null(cl)) {
      .semantica_progress_par_lapply(
        cl, batch, single_rep, progress = progress, label = label, observer = observer,
        on_parallel_error = function(error) {
          .semantica_dfi_parallel_fallback(error, cl, verbose, "[SEMANTIC-DFI]")
          cl <<- NULL
        }
      )
    } else {
      values <- .semantica_progress_lapply(batch, single_rep, progress = progress, label = label)
      observer(list(type = "retained", indices = seq_along(batch), backend = "serial"))
      values
    }
    .semantica_dfi_collect_batch(batch_results, execution, preserve_failure = TRUE)
  }
  estimate_cutoffs <- function(batch_results) {
    batch_good <- Filter(function(x) !is.null(x$cfi), batch_results)
    if (length(batch_good) < 20L) return(NULL)
    list(
      cfi = as.numeric(stats::quantile(vapply(batch_good, `[[`, numeric(1L), "cfi"),
                                       probs = tail_prob, na.rm = TRUE, names = FALSE)),
      tli = as.numeric(stats::quantile(vapply(batch_good, `[[`, numeric(1L), "tli"),
                                       probs = tail_prob, na.rm = TRUE, names = FALSE)),
      rmsea = as.numeric(stats::quantile(vapply(batch_good, `[[`, numeric(1L), "rmsea"),
                                         probs = 1 - tail_prob, na.rm = TRUE, names = FALSE)),
      srmr = as.numeric(stats::quantile(vapply(batch_good, `[[`, numeric(1L), "srmr"),
                                        probs = 1 - tail_prob, na.rm = TRUE, names = FALSE))
    )
  }
  run <- .semantica_dfi_adaptive_batches(
    seeds, run_batch, estimate_cutoffs,
    enabled = adaptive,
    min_reps = adaptive_min_reps,
    batch_reps = adaptive_batch_reps,
    cutoff_tol = adaptive_tol,
    stable_batches = adaptive_stable_batches
  )
  results <- run$results

  good <- Filter(function(x) !is.null(x$cfi), results)
  replication_records <- lapply(seq_along(results), function(i) {
    x <- results[[i]]
    data.frame(replication = i, seed = seeds[i],
      status = if (!is.null(x$cfi)) "success" else "failed",
      failure_category = x$failure_category %||% if (is.null(x)) "unclassified_failure" else NA_character_,
      cfi = x$cfi %||% NA_real_, tli = x$tli %||% NA_real_,
      rmsea = x$rmsea %||% NA_real_, srmr = x$srmr %||% NA_real_)
  })
  replication_records <- do.call(rbind, replication_records)
  provenance <- list(replications = replication_records,
    fit_diagnostics = execution$fit_diagnostics,
    calibration_specification = list(schema_version = "semantica-dfi-task-1",
      population = approx_cor, item_names = item_names, syntax = esem_syntax,
      n_obs = n_obs, estimator = estimator, bounds = bounds, rotation = rotation, rotation_args = rotation_args,
      iter_max = iter_max, sample_cov_rescale = TRUE, fallback = TRUE, rng_kind = RNGkind()),
    requested = reps, completed = length(results), successful = length(good),
    failure_categories = table(replication_records$failure_category, useNA = "no"),
    reference_population = approx_cor,
    raw_implied_covariance = pop_cov, raw_observed_matrix = raw_observed_cor,
    raw_approximate_population = raw_approx_cor,
    stabilization_max_absolute_change = max(abs(approx_cor - raw_approx_cor)),
    conditioning = "warm_up_candidate_and_observed_residuals",
    reference_n = n_obs, reference_n_derivation = "caller_declared_synthetic_reference_N",
    embed_reliability_assumption = reliability, quantile_type = 7L,
    uncertainty_scope = "successful_refit_distribution_conditional_on_population",
    success_fraction = length(good) / max(1L, length(results)))
  min_success <- max(20L, ceiling(length(results) * 0.40))
  if (length(good) < min_success) {
    reason <- sprintf(
      "insufficient successful semantic-approximate ESEM DFI refits (%d/%d; minimum %d)",
      length(good), length(results), min_success
    )
    if (verbose) {
      message(sprintf("[SEMANTIC-DFI] Only %d/%d successful fits; falling back.", length(good), reps))
    }
    failed <- .semantica_dfi_failed_result(
      dfi_function = "ESEM semantic-approximate residual simulation",
      cutoff_calibration = "ESEM-semantic-approximate",
      failure_reason = reason,
      start_time = start_time,
      requested_reps = reps,
      completed_reps = length(results),
      successful_results = good,
      n_obs = n_obs,
      model_syntax = esem_syntax,
      task_seeds = seeds[seq_along(results)],
      parallel_workers = n_cores,
      adaptive_telemetry = run$telemetry,
      execution = .semantica_dfi_execution_snapshot(execution),
      extra = list(
        simulation_provenance = provenance,
        data_type = "semantic_proxy_continuous",
        residual_cap_quantile = residual_cap_quantile,
        residual_q95 = as.numeric(stats::quantile(residual_vals, 0.95, na.rm = TRUE, names = FALSE)),
        residual_max = max(residual_vals, na.rm = TRUE),
        embed_reliability = reliability
      )
    )
    .semantica_dfi_cache_set(cache, cache_target, failed)
    return(failed)
  }

  cfi_v <- vapply(good, `[[`, numeric(1L), "cfi")
  tli_v <- vapply(good, `[[`, numeric(1L), "tli")
  rmsea_v <- vapply(good, `[[`, numeric(1L), "rmsea")
  srmr_v <- vapply(good, `[[`, numeric(1L), "srmr")

  cfi_cut <- as.numeric(stats::quantile(cfi_v, probs = tail_prob, na.rm = TRUE, names = FALSE))
  tli_cut <- as.numeric(stats::quantile(tli_v, probs = tail_prob, na.rm = TRUE, names = FALSE))
  rmsea_cut <- as.numeric(stats::quantile(rmsea_v, probs = 1 - tail_prob, na.rm = TRUE, names = FALSE))
  srmr_cut <- as.numeric(stats::quantile(srmr_v, probs = 1 - tail_prob, na.rm = TRUE, names = FALSE))
  unusually_permissive <- (is.finite(cfi_cut) && cfi_cut < 0.80) ||
    (is.finite(rmsea_cut) && rmsea_cut > 0.15) ||
    (is.finite(srmr_cut) && srmr_cut > 0.12)
  unusually_strict <- (is.finite(cfi_cut) && cfi_cut > 0.985) ||
    (is.finite(rmsea_cut) && rmsea_cut < 0.020) ||
    (is.finite(srmr_cut) && srmr_cut < 0.020)

  cut <- list(
    cfi = cfi_cut,
    tli = tli_cut,
    rmsea = rmsea_cut,
    srmr = srmr_cut,
    was_degenerate = unusually_permissive,
    unusually_permissive = unusually_permissive,
    unusually_strict = unusually_strict,
    dfi_function = "ESEM semantic-approximate residual simulation",
    data_type = "semantic_proxy_continuous",
    loading_source = "ESEM-implied covariance plus semantic residual structure",
    cutoff_calibration = "ESEM-semantic-approximate",
    simulation_provenance = provenance,
    quantile_uncertainty_interpretation = if (isTRUE(run$telemetry$stopped_early))
      "nominal_fixed_n_order_statistic_intervals; adaptive_stopping_coverage_not_established" else
      "fixed_replication_order_statistic_intervals_conditional_on_successful_refits",
    quantile_uncertainty = .semantica_dfi_quantile_intervals(
      data.frame(cfi = cfi_v, tli = tli_v, rmsea = rmsea_v, srmr = srmr_v), tail_prob),
    successful_fits = length(good),
    requested_reps = reps,
    tail_probability = tail_prob,
    residual_cap_quantile = residual_cap_quantile,
    residual_q95 = as.numeric(stats::quantile(residual_vals, 0.95, na.rm = TRUE, names = FALSE)),
    residual_max = max(residual_vals, na.rm = TRUE),
    embed_reliability = reliability,
    model_syntax = esem_syntax,
    n_obs = n_obs,
    note = "Approximate-fit DFI uses the warm-up semantic residual pattern as part of the population reference; it should be triangulated with loadings, AVE, HTMT, and final response-data validation.",
    telemetry = c(
      list(
        elapsed_seconds = .semantica_dfi_elapsed(start_time),
        cache_hit = FALSE,
        requested_reps = reps,
        completed_reps = length(results),
        successful_fits = length(good),
        failed_fits = max(0L, length(results) - length(good)),
        parallel_workers = n_cores,
        task_seeds = seeds[seq_along(results)]
      ),
      .semantica_dfi_fit_telemetry(good),
      list(adaptive = run$telemetry, execution = .semantica_dfi_execution_snapshot(execution))
    )
  )

  if (verbose) {
    cat(sprintf("[SEMANTIC-DFI] successful fits = %d / %d\n", length(good), reps))
    cat(sprintf("[SEMANTIC-DFI] cutoffs: CFI >= %.4f, TLI >= %.4f, RMSEA <= %.4f, SRMR <= %.4f\n",
                cut$cfi, cut$tli, cut$rmsea, cut$srmr))
    cat(sprintf("[SEMANTIC-DFI] elapsed: %.1fs | requested workers: %d | successful alternative-solver refits: %d\n",
                cut$telemetry$elapsed_seconds,
                cut$telemetry$execution$requested_workers,
                cut$telemetry$successful_fallback_attempt))
    cat(sprintf("[SEMANTIC-DFI] execution mode: %s | dispatch recoveries: %d\n",
      cut$telemetry$execution$completion_backend, length(cut$telemetry$execution$recovery_events)))
    if (isTRUE(cut$was_degenerate)) {
      cat("[SEMANTIC-DFI] cutoffs are unusually permissive; SEMANTICA will use fallback cutoffs for the search.\n")
    }
  }
  .semantica_dfi_cache_set(cache, cache_target, cut)
  cut
}

compute_semantic_roc_dfi_cutoffs <- function(esem_fit, esem_syntax, factors, items_per_factor,
                                             observed_cor = NULL, factor_assignment = NULL,
                                             n_obs = 1000, estimator = "ML",
                                             rotation = "geomin",
                                             rotation_args = list(geomin.epsilon = 0.50),
                                             reps = 100L, level = 1,
                                             criterion = "Sensitivity",
                                             n_cores = 1L, iter_max = 1000L,
                                             residual_cap_quantile = 0.95,
                                             embed_reliability = 1.0,
                                             misspec_strength = 1.0,
                                             verbose = TRUE,
                                             progress = verbose,
                                             cache = NULL, cluster = NULL,
                                             adaptive = FALSE, adaptive_min_reps = NULL,
                                             adaptive_batch_reps = 50L,
                                             adaptive_tol = 0.002,
                                             adaptive_stable_batches = 2L, bounds = "none") {
  if (is.null(esem_fit) || is.null(esem_syntax) || is.null(observed_cor)) return(NULL)
  start_time <- proc.time()[["elapsed"]]
  reps <- max(40L, as.integer(reps))
  reps_per_dist <- max(20L, ceiling(reps / 2L))
  requested_workers <- n_cores
  n_cores <- .semantica_max_workers(n_cores)

  pop <- make_semantic_approx_population(
    esem_fit = esem_fit,
    observed_cor = observed_cor,
    residual_cap_quantile = residual_cap_quantile,
    embed_reliability = embed_reliability,
    verbose = verbose
  )
  if (is.null(pop)) return(NULL)

  bad_cor <- make_semantic_misspecified_population(
    acceptable_cor = pop$approx_cor,
    observed_cor = pop$observed_cor,
    factor_assignment = factor_assignment,
    factors = factors,
    strength = misspec_strength
  )
  if (is.null(bad_cor)) return(NULL)

  item_names <- pop$item_names
  tail_prob <- dfi_tail_probability(level, criterion)
  cache_target <- list(
    kind = "semantic_roc",
    acceptable_cor = pop$approx_cor,
    misspecified_cor = bad_cor,
    syntax = esem_syntax,
    factors = factors,
    items_per_factor = items_per_factor,
    factor_assignment = factor_assignment,
    n_obs = n_obs,
    estimator = estimator, bounds = bounds,
    rotation = rotation,
    rotation_args = rotation_args,
    reps = reps,
    level = level,
    criterion = criterion,
    iter_max = iter_max,
    residual_cap_quantile = pop$residual_cap_quantile,
    embed_reliability = pop$embed_reliability,
    misspec_strength = misspec_strength,
    adaptive = isTRUE(adaptive),
    adaptive_min_reps = adaptive_min_reps,
    adaptive_batch_reps = adaptive_batch_reps,
    adaptive_tol = adaptive_tol,
    adaptive_stable_batches = adaptive_stable_batches
  )
  cached <- .semantica_dfi_cache_get(cache, cache_target)
  if (!is.null(cached)) {
    if (verbose) cat("[SEMANTIC-ROC-DFI] Reusing identical cached DFI calibration.\n")
    return(cached)
  }
  good_seeds <- sample.int(.Machine$integer.max, reps_per_dist)
  bad_seeds <- sample.int(.Machine$integer.max, reps_per_dist)
  good_jobs <- lapply(good_seeds, function(s) list(seed = s, kind = "acceptable"))
  bad_jobs <- lapply(bad_seeds, function(s) list(seed = s, kind = "misspecified"))
  jobs <- unlist(Map(function(good_job, bad_job) list(good_job, bad_job),
                     good_jobs, bad_jobs), recursive = FALSE)
  with_task_seed <- .semantica_with_task_seed

  single_job <- function(job) {
    base_cor <- if (identical(job$kind, "acceptable")) acceptable_cor else misspecified_cor
    .semantica_dfi_esem_task(job$seed, base_cor, item_names, esem_syntax, n_obs,
      estimator, rotation, rotation_args, iter_max, kind = job$kind, bounds = bounds)
  }

  if (verbose) {
    cat("\n============================================================\n")
    cat(" COMPUTING DFI CUTOFFS -- ESEM SEMANTIC-ROC PROXY\n")
    cat(sprintf("  Factors          : %d\n", length(factors)))
    cat(sprintf("  Items per factor : %s\n", paste(names(items_per_factor), items_per_factor, sep = "=", collapse = ", ")))
    cat(sprintf("  Sample size (N)  : %d | Reps/dist: %d | Tail: %.2f\n", n_obs, reps_per_dist, tail_prob))
    cat(sprintf("  Rotation         : %s | Estimator: %s | Misspec strength: %.2f\n", rotation, estimator, misspec_strength))
    cat(sprintf("  Residual cap q   : %.2f | q95 |r| = %.4f | max |r| = %.4f\n\n",
                pop$residual_cap_quantile, pop$residual_q95, pop$residual_max))
  }

  acceptable_cor <- pop$approx_cor
  misspecified_cor <- bad_cor
  cl <- if (is.function(cluster)) cluster() else cluster
  if (is.null(cl) && n_cores > 1L) {
    cl <- .semantica_make_dfi_cluster(n_cores)
    if (!is.null(cl)) on.exit(.semantica_stop_cluster(cl), add = TRUE)
  }
  execution <- .semantica_dfi_execution(requested_workers, cl, jobs)
  if (!is.null(cl)) {
    n_cores <- max(1L, length(cl))
    export_env <- new.env(parent = emptyenv())
    export_env$acceptable_cor <- acceptable_cor
    export_env$misspecified_cor <- misspecified_cor
    export_env$item_names <- item_names
    export_env$n_obs <- n_obs
    export_env$estimator <- estimator
    export_env$bounds <- bounds
    export_env$rotation <- rotation
    export_env$rotation_args <- rotation_args
    export_env$iter_max <- iter_max
    export_env$esem_syntax <- esem_syntax
    export_env$sample_correlation_from_population <- sample_correlation_from_population
    export_env$stabilize_correlation_matrix <- stabilize_correlation_matrix
    export_env$run_esem_on_matrix <- run_esem_on_matrix
    export_env$.semantica_esem_progress <- .semantica_esem_progress
    export_env$.semantica_solver_state <- .semantica_solver_state
    for (fn in c(
      ".semantica_dfi_esem_task", ".semantica_with_task_seed",
      "%||%", ".semantica_fast_lavaan_se", ".semantica_try_lavaan",
      "is_admissible_esem_fit", ".semantica_assess_esem_fit",
      "assess_esem_admissibility", ".semantica_safe_lav_inspect",
      ".semantica_collect_numeric", ".semantica_numeric_matrix"
    )) {
      if (exists(fn, mode = "function")) export_env[[fn]] <- get(fn)
    }
    cl <- .semantica_dfi_export_or_serial(cl, export_env, verbose, "[SEMANTIC-ROC-DFI]",
      observer = .semantica_dfi_execution_observer(execution))
  }
  run_batch <- function(batch, first_batch = FALSE) {
    label <- if (isTRUE(first_batch)) "[SEMANTIC-ROC-DFI] Acceptable and misspecified proxy refits" else NULL
    indices <- execution$scheduled + seq_along(batch)
    execution$scheduled <- execution$scheduled + length(batch)
    observer <- .semantica_dfi_execution_observer(execution, indices)
    batch_results <- if (!is.null(cl)) {
      .semantica_progress_par_lapply(
        cl, batch, single_job, progress = progress, label = label, observer = observer,
        on_parallel_error = function(error) {
          .semantica_dfi_parallel_fallback(error, cl, verbose, "[SEMANTIC-ROC-DFI]")
          cl <<- NULL
        }
      )
    } else {
      values <- .semantica_progress_lapply(batch, single_job, progress = progress, label = label)
      observer(list(type = "retained", indices = seq_along(batch), backend = "serial"))
      values
    }
    .semantica_dfi_collect_batch(batch_results, execution, preserve_failure = FALSE)
  }
  estimate_cutoffs <- function(batch_results) {
    batch_good <- Filter(function(x) !is.null(x) && identical(x$kind, "acceptable"), batch_results)
    batch_bad <- Filter(function(x) !is.null(x) && identical(x$kind, "misspecified"), batch_results)
    if (length(batch_good) < 20L || length(batch_bad) < 20L) return(NULL)
    gv <- function(nm) vapply(batch_good, `[[`, numeric(1L), nm)
    bv <- function(nm) vapply(batch_bad, `[[`, numeric(1L), nm)
    list(
      cfi = select_roc_cutoff(gv("cfi"), bv("cfi"), TRUE, tail_prob, criterion)$cutoff,
      tli = select_roc_cutoff(gv("tli"), bv("tli"), TRUE, tail_prob, criterion)$cutoff,
      rmsea = select_roc_cutoff(gv("rmsea"), bv("rmsea"), FALSE, tail_prob, criterion)$cutoff,
      srmr = select_roc_cutoff(gv("srmr"), bv("srmr"), FALSE, tail_prob, criterion)$cutoff
    )
  }
  roc_futility_check <- function(batch_results, all_jobs) {
    attempted_jobs <- all_jobs[seq_along(batch_results)]
    all_good <- sum(vapply(all_jobs, function(x) identical(x$kind, "acceptable"), logical(1L)))
    all_bad <- sum(vapply(all_jobs, function(x) identical(x$kind, "misspecified"), logical(1L)))
    attempted_good <- sum(vapply(attempted_jobs, function(x) identical(x$kind, "acceptable"), logical(1L)))
    attempted_bad <- sum(vapply(attempted_jobs, function(x) identical(x$kind, "misspecified"), logical(1L)))
    successful_good <- length(Filter(function(x) !is.null(x) && identical(x$kind, "acceptable"), batch_results))
    successful_bad <- length(Filter(function(x) !is.null(x) && identical(x$kind, "misspecified"), batch_results))
    remaining_good <- max(0L, all_good - attempted_good)
    remaining_bad <- max(0L, all_bad - attempted_bad)
    target_good <- max(20L, ceiling(all_good * 0.40))
    target_bad <- max(20L, ceiling(all_bad * 0.40))
    impossible_good <- successful_good + remaining_good < target_good
    impossible_bad <- successful_bad + remaining_bad < target_bad
    if (impossible_good || impossible_bad) {
      return(list(
        stop = TRUE,
        reason = sprintf(
          "semantic-ROC futility: successful acceptable %d/%d (target %d), misspecified %d/%d (target %d)",
          successful_good, all_good, target_good,
          successful_bad, all_bad, target_bad
        )
      ))
    }
    list(stop = FALSE)
  }
  roc_min_reps <- if (isTRUE(adaptive)) {
    adaptive_min_reps
  } else {
    min(length(jobs), max(40L, ceiling(length(jobs) * 0.50)))
  }
  roc_batch_reps <- if (isTRUE(adaptive)) {
    adaptive_batch_reps
  } else {
    max(20L, min(50L, ceiling(length(jobs) * 0.25)))
  }
  run <- .semantica_dfi_adaptive_batches(
    jobs, run_batch, estimate_cutoffs,
    enabled = TRUE,
    min_reps = roc_min_reps,
    batch_reps = roc_batch_reps,
    cutoff_tol = adaptive_tol,
    stable_batches = adaptive_stable_batches,
    allow_stability_stop = isTRUE(adaptive),
    futility_check = roc_futility_check
  )
  results <- run$results

  good <- Filter(function(x) !is.null(x) && identical(x$kind, "acceptable"), results)
  bad <- Filter(function(x) !is.null(x) && identical(x$kind, "misspecified"), results)
  attempted_jobs <- jobs[seq_along(results)]
  attempted_good <- sum(vapply(attempted_jobs, function(x) identical(x$kind, "acceptable"), logical(1L)))
  attempted_bad <- sum(vapply(attempted_jobs, function(x) identical(x$kind, "misspecified"), logical(1L)))
  min_good_success <- max(20L, ceiling(attempted_good * 0.40))
  min_bad_success <- max(20L, ceiling(attempted_bad * 0.40))
  if (length(good) < min_good_success || length(bad) < min_bad_success) {
    reason <- run$telemetry$stop_reason %||% sprintf(
      "insufficient successful semantic-ROC ESEM DFI refits (acceptable %d/%d minimum %d; misspecified %d/%d minimum %d)",
      length(good), attempted_good, min_good_success,
      length(bad), attempted_bad, min_bad_success
    )
    if (verbose) {
      message(sprintf(
        "[SEMANTIC-ROC-DFI] Only %d acceptable and %d misspecified successful fits; falling back.",
        length(good), length(bad)
      ))
    }
    failed <- .semantica_dfi_failed_result(
      dfi_function = "ESEM semantic-ROC approximate/misspecified simulation",
      cutoff_calibration = "ESEM-semantic-ROC",
      failure_reason = reason,
      start_time = start_time,
      requested_reps = length(jobs),
      completed_reps = length(results),
      successful_results = c(good, bad),
      n_obs = n_obs,
      model_syntax = esem_syntax,
      task_seeds = vapply(attempted_jobs, function(job) job$seed, integer(1L)),
      parallel_workers = n_cores,
      adaptive_telemetry = run$telemetry,
      execution = .semantica_dfi_execution_snapshot(execution),
      extra = list(
        simulation_provenance = list(fit_diagnostics = execution$fit_diagnostics),
        data_type = "semantic_proxy_continuous",
        loading_source = "ESEM-implied covariance plus semantic residual and misspecification alternatives",
        successful_misspecified_fits = length(bad),
        successful_acceptable_fits = length(good),
        completed_acceptable_reps = attempted_good,
        completed_misspecified_reps = attempted_bad,
        min_acceptable_success = min_good_success,
        min_misspecified_success = min_bad_success,
        reps_per_distribution = reps_per_dist,
        tail_probability = tail_prob,
        criterion = criterion,
        residual_cap_quantile = pop$residual_cap_quantile,
        residual_q95 = pop$residual_q95,
        residual_max = pop$residual_max,
        misspec_strength = misspec_strength,
        embed_reliability = pop$embed_reliability
      )
    )
    .semantica_dfi_cache_set(cache, cache_target, failed)
    return(failed)
  }

  gv <- function(nm) vapply(good, `[[`, numeric(1L), nm)
  bv <- function(nm) vapply(bad, `[[`, numeric(1L), nm)
  cfi_sel <- select_roc_cutoff(gv("cfi"), bv("cfi"), TRUE, tail_prob, criterion)
  tli_sel <- select_roc_cutoff(gv("tli"), bv("tli"), TRUE, tail_prob, criterion)
  rmsea_sel <- select_roc_cutoff(gv("rmsea"), bv("rmsea"), FALSE, tail_prob, criterion)
  srmr_sel <- select_roc_cutoff(gv("srmr"), bv("srmr"), FALSE, tail_prob, criterion)

  cfi_cut <- cfi_sel$cutoff
  tli_cut <- tli_sel$cutoff
  rmsea_cut <- rmsea_sel$cutoff
  srmr_cut <- srmr_sel$cutoff
  unusually_permissive <- (is.finite(cfi_cut) && cfi_cut < 0.80) ||
    (is.finite(rmsea_cut) && rmsea_cut > 0.15) ||
    (is.finite(srmr_cut) && srmr_cut > 0.12)
  unusually_strict <- (is.finite(cfi_cut) && cfi_cut > 0.990) ||
    (is.finite(rmsea_cut) && rmsea_cut < 0.015) ||
    (is.finite(srmr_cut) && srmr_cut < 0.015)

  cut <- list(
    cfi = cfi_cut,
    tli = tli_cut,
    rmsea = rmsea_cut,
    srmr = srmr_cut,
    was_degenerate = unusually_permissive || any(!is.finite(c(cfi_cut, tli_cut, rmsea_cut, srmr_cut))),
    unusually_permissive = unusually_permissive,
    unusually_strict = unusually_strict,
    dfi_function = "ESEM semantic-ROC approximate/misspecified simulation",
    data_type = "semantic_proxy_continuous",
    loading_source = "ESEM-implied covariance plus semantic residual and misspecification alternatives",
    cutoff_calibration = "ESEM-semantic-ROC",
    simulation_provenance = list(fit_diagnostics = execution$fit_diagnostics),
    successful_fits = length(good),
    successful_misspecified_fits = length(bad),
    requested_reps = reps,
    reps_per_distribution = reps_per_dist,
    tail_probability = tail_prob,
    criterion = criterion,
    roc = list(cfi = cfi_sel, tli = tli_sel, rmsea = rmsea_sel, srmr = srmr_sel),
    residual_cap_quantile = pop$residual_cap_quantile,
    residual_q95 = pop$residual_q95,
    residual_max = pop$residual_max,
    misspec_strength = misspec_strength,
    embed_reliability = pop$embed_reliability,
    model_syntax = esem_syntax,
    n_obs = n_obs,
    note = "Semantic-ROC DFI chooses thresholds that retain acceptable semantic-ESEM populations while separating structured misspecification alternatives.",
    telemetry = c(
      list(
        elapsed_seconds = .semantica_dfi_elapsed(start_time),
        cache_hit = FALSE,
        requested_reps = length(jobs),
        completed_reps = length(results),
        successful_fits = length(good) + length(bad),
        failed_fits = max(0L, length(results) - length(good) - length(bad)),
        completed_acceptable_reps = attempted_good,
        completed_misspecified_reps = attempted_bad,
        parallel_workers = n_cores,
        task_seeds = vapply(
          attempted_jobs, function(job) job$seed, integer(1L)
        )
      ),
      .semantica_dfi_fit_telemetry(c(good, bad)),
      list(adaptive = run$telemetry, execution = .semantica_dfi_execution_snapshot(execution))
    )
  )

  if (verbose) {
    cat(sprintf("[SEMANTIC-ROC-DFI] successful fits = acceptable %d/%d | misspecified %d/%d\n",
                length(good), reps_per_dist, length(bad), reps_per_dist))
    cat(sprintf("[SEMANTIC-ROC-DFI] cutoffs: CFI >= %.4f, TLI >= %.4f, RMSEA <= %.4f, SRMR <= %.4f\n",
                cut$cfi, cut$tli, cut$rmsea, cut$srmr))
    cat(sprintf("[SEMANTIC-ROC-DFI] sensitivity/specificity: CFI %.2f/%.2f | RMSEA %.2f/%.2f | SRMR %.2f/%.2f\n",
                cfi_sel$sensitivity, cfi_sel$specificity,
                rmsea_sel$sensitivity, rmsea_sel$specificity,
                srmr_sel$sensitivity, srmr_sel$specificity))
    cat(sprintf("[SEMANTIC-ROC-DFI] elapsed: %.1fs | requested workers: %d | successful alternative-solver refits: %d\n",
                cut$telemetry$elapsed_seconds,
                cut$telemetry$execution$requested_workers,
                cut$telemetry$successful_fallback_attempt))
    cat(sprintf("[SEMANTIC-ROC-DFI] execution mode: %s | dispatch recoveries: %d\n",
      cut$telemetry$execution$completion_backend, length(cut$telemetry$execution$recovery_events)))
    if (isTRUE(cut$was_degenerate)) {
      cat("[SEMANTIC-ROC-DFI] cutoffs are degenerate; SEMANTICA will use fallback cutoffs for the search.\n")
    }
  }
  .semantica_dfi_cache_set(cache, cache_target, cut)
  cut
}

parse_dddfi_numeric <- function(x) {
  if (is.null(x) || length(x) == 0L) return(NA_real_)
  x <- trimws(as.character(x[1L]))
  if (!nzchar(x) || toupper(x) %in% c("NONE", "NA", "N/A")) return(NA_real_)
  suppressWarnings(as.numeric(x))
}

compute_dddfi_final_cutoffs <- function(esem_fit, reps = 250L,
                                        mad_target = c("close", "fair", "mediocre"),
                                        mad_values = c(0.038, 0.050, 0.060),
                                        estimator = NULL, scale = "normal",
                                        verbose = TRUE) {
  mad_target <- match.arg(mad_target)
  if (is.null(esem_fit) || !requireNamespace("dynamic", quietly = TRUE)) return(NULL)
  reps <- max(20L, as.integer(reps))
  if (!is.numeric(mad_values) || length(mad_values) < 1L || any(!is.finite(mad_values))) {
    mad_values <- c(0.038, 0.050, 0.060)
  }

  out <- tryCatch(
    dynamic::DDDFI(
      model = esem_fit, scale = scale, reps = reps,
      estimator = estimator, MAD = mad_values,
      plot.dfi = FALSE, plot.dist = FALSE, plot.discrepancy = FALSE
    ),
    error = function(e) {
      if (verbose) message("[DDDFI] Final DDDFI failed: ", conditionMessage(e))
      NULL
    }
  )
  if (is.null(out) || is.null(out$cutoffs)) return(NULL)

  cut_mat <- as.matrix(out$cutoffs)
  row_lookup <- c(close = "Close", fair = "Fair", mediocre = "Mediocre")
  target_row <- row_lookup[[mad_target]]
  row_idx <- which(tolower(rownames(cut_mat)) == tolower(target_row))
  if (length(row_idx) == 0L) {
    row_idx <- which(tolower(rownames(cut_mat)) == "consistent")
    target_row <- "Consistent"
  }
  if (length(row_idx) == 0L) return(NULL)
  row_idx <- row_idx[1L]

  get_col <- function(pattern) {
    idx <- grep(pattern, colnames(cut_mat), ignore.case = TRUE)
    if (length(idx) == 0L) NA_integer_ else idx[1L]
  }
  cfi_col <- get_col("^CFI$")
  rmsea_col <- get_col("^RMSEA$")
  rmsea_ci_col <- get_col("90")
  mad_col <- get_col("^MAD$")
  sim_mad_col <- get_col("Sim")

  fit_df <- out$fit
  fit_value <- function(pattern) {
    if (is.null(fit_df) || !is.data.frame(fit_df)) return(NA_real_)
    idx <- grep(pattern, trimws(colnames(fit_df)), ignore.case = TRUE)
    if (length(idx) == 0L) return(NA_real_)
    parse_dddfi_numeric(fit_df[1L, idx[1L]])
  }
  exact_fit <- tryCatch(
    lavaan::fitMeasures(esem_fit, c("cfi", "rmsea", "rmsea.ci.upper", "srmr")),
    error = function(e) NULL
  )
  exact_value <- function(name, fallback = NA_real_) {
    if (is.null(exact_fit) || !name %in% names(exact_fit)) return(fallback)
    val <- suppressWarnings(as.numeric(exact_fit[[name]]))
    if (is.finite(val)) val else fallback
  }

  cfi_cut <- if (!is.na(cfi_col)) parse_dddfi_numeric(cut_mat[row_idx, cfi_col]) else NA_real_
  rmsea_cut <- if (!is.na(rmsea_col)) parse_dddfi_numeric(cut_mat[row_idx, rmsea_col]) else NA_real_
  rmsea_ci_cut <- if (!is.na(rmsea_ci_col)) parse_dddfi_numeric(cut_mat[row_idx, rmsea_ci_col]) else NA_real_
  observed <- list(
    cfi = exact_value("cfi", fit_value("^CFI$")),
    rmsea = exact_value("rmsea", fit_value("^RMSEA$")),
    rmsea_ci = exact_value("rmsea.ci.upper", fit_value("90")),
    srmr = exact_value("srmr", fit_value("SRMR"))
  )

  pass <- list(
    cfi = if (is.finite(cfi_cut) && is.finite(observed$cfi)) observed$cfi >= cfi_cut else NA,
    rmsea = if (is.finite(rmsea_cut) && is.finite(observed$rmsea)) observed$rmsea <= rmsea_cut else NA,
    rmsea_ci = if (is.finite(rmsea_ci_cut) && is.finite(observed$rmsea_ci)) observed$rmsea_ci <= rmsea_ci_cut else NA
  )
  permissive <- (is.finite(cfi_cut) && cfi_cut < 0.90) ||
    (is.finite(rmsea_cut) && rmsea_cut > 0.10)

  list(
    target = mad_target,
    target_label = target_row,
    mad = if (!is.na(mad_col)) parse_dddfi_numeric(cut_mat[row_idx, mad_col]) else NA_real_,
    simulated_mad = if (!is.na(sim_mad_col)) parse_dddfi_numeric(cut_mat[row_idx, sim_mad_col]) else NA_real_,
    cfi = cfi_cut,
    rmsea = rmsea_cut,
    rmsea_ci = rmsea_ci_cut,
    observed = observed,
    pass = pass,
    raw_cutoffs = out$cutoffs,
    fit_table = out$fit,
    indices = out$indices,
    n = out$n,
    estimator = out$estimator,
    reps = reps,
    unusually_permissive = permissive,
    cutoff_source = "DDDFI direct-discrepancy approximate-fit cutoffs",
    note = if (permissive) {
      "DDDFI cutoffs are unusually permissive for a scale-development decision rule; interpret them as an approximate-discrepancy diagnostic and triangulate with ESEM-parametric DFI, equivalence-test diagnostics, AVE, HTMT, and loading quality."
    } else {
      "DDDFI may suppress cutoffs as NONE when sensitivity is below 50%; SRMR is descriptive because DDDFI does not return an SRMR cutoff."
    }
  )
}

compute_equivtest_final_diagnostic <- function(esem_fit, verbose = TRUE) {
  if (is.null(esem_fit) || !requireNamespace("dynamic", quietly = TRUE)) return(NULL)
  warning_events <- .semantica_warning_events()
  diagnostic_error <- NULL
  out <- tryCatch(
    withCallingHandlers(dynamic::equivTest(esem_fit, plot = FALSE), warning = function(w) {
      warning_events <<- rbind(warning_events, .semantica_warning_events(conditionMessage(w),
        "final_equivtest", calls = paste(deparse(conditionCall(w)), collapse = " ")))
      invokeRestart("muffleWarning")
    }),
    error = function(e) {
      diagnostic_error <<- conditionMessage(e)
      if (verbose) message("[equivTest] Final equivalence-test diagnostic failed: ", conditionMessage(e))
      NULL
    }
  )
  cfi <- parse_dddfi_numeric(out$cfi)
  rmsea <- parse_dddfi_numeric(out$rmsea)
  finite <- c(is.finite(cfi), is.finite(rmsea))
  list(
    status = if (all(finite)) "available" else if (any(finite)) "partial" else "unavailable",
    reason = diagnostic_error %||% if (!all(finite)) "nonfinite_equivalence_statistics" else "",
    warning_events = warning_events, raw_result = out,
    cfi_t_size = cfi,
    rmsea_t_size = rmsea,
    fit_table = out$fit,
    cfi_bins = c(
      poor = out$eo_c, mediocre = out$ct_c, fair = out$ft_c,
      close = out$mf_c, excellent = out$pf_c
    ),
    rmsea_bins = c(
      excellent = out$eo_r, close = out$ct_r, fair = out$ft_r,
      mediocre = out$mf_r, poor = out$pf_r
    ),
    cutoff_source = "dynamic::equivTest adjusted fit-index equivalence diagnostic",
    note = "equivTest follows Yuan, Chan, Marcoulides, and Bentler's equivalence-testing logic; it is reported as a diagnostic companion rather than as the ACO objective."
  )
}

diagnose_esem_solution_propriety <- function(esem_fit,
                                             loading_ceiling = 1.00,
                                             residual_floor = -1e-6,
                                             boundary_loading = 0.97,
                                             boundary_residual = 0.01) {
  # Backward-compatible diagnostic wrapper around the canonical admissibility
  # assessment. `loading_ceiling` is retained in the signature, but oblique
  # standardized loadings are not rejected by a blanket magnitude threshold.
  out <- list(
    improper = FALSE,
    near_boundary = FALSE,
    max_std_loading = NA_real_,
    min_std_residual_variance = NA_real_,
    reason = character(0)
  )
  if (is.null(esem_fit)) {
    out$improper <- TRUE
    out$reason <- "missing ESEM fit"
    return(out)
  }
  assessment <- is_admissible_esem_fit(esem_fit, return_assessment = TRUE)
  std <- tryCatch(lavaan::lavInspect(esem_fit, "std"), error = function(e) NULL)
  if (is.null(std)) {
    out$improper <- TRUE
    out$reason <- "standardized solution unavailable"
    return(out)
  }
  lambda <- std$lambda
  theta <- std$theta
  if (!is.null(lambda) && is.matrix(lambda)) {
    abs_lambda <- abs(lambda)
    out$max_std_loading <- suppressWarnings(max(abs_lambda, na.rm = TRUE))
    if (is.finite(out$max_std_loading) && out$max_std_loading >= boundary_loading) {
      out$near_boundary <- TRUE
    }
  }
  if (!is.null(theta) && is.matrix(theta) && nrow(theta) == ncol(theta)) {
    resid_var <- diag(theta)
    out$min_std_residual_variance <- suppressWarnings(min(resid_var, na.rm = TRUE))
    if (is.finite(out$min_std_residual_variance) && out$min_std_residual_variance < residual_floor) {
      out$reason <- c(out$reason, sprintf("standardized residual variance < %.4g", residual_floor))
    }
    if (is.finite(out$min_std_residual_variance) && out$min_std_residual_variance <= boundary_residual) {
      out$near_boundary <- TRUE
    }
  }
  out$improper <- !isTRUE(assessment$admissible)
  if (out$improper) out$reason <- unique(c(out$reason, assessment$reasons))
  out$admissibility <- assessment
  if (length(out$reason) == 0L) out$reason <- if (out$near_boundary) "near-boundary standardized solution" else "proper standardized solution"
  out
}

# =================================================================
# 0-C-BOOTSTRAP  EXTRACT FITTED LOADINGS FROM BOOTSTRAP ESEM
# =================================================================
extract_fitted_dfi_params_esem <- function(candidate_items, factor_assignment, factors, cosine_sim_matrix,
                                           n_obs = 1000, estimator = "ML", rotation = "geomin",
                                           rotation_args = list(geomin.epsilon = 0.50), heywood_ceiling = 0.97,
                                           max_fcor = 0.90, verbose = TRUE,
                                           iter_max = 2000L, return_diagnostics = FALSE, bounds = "none") {
  esem_run <- NULL
  finish <- function(parameters = NULL, reason = NULL) {
    if (!isTRUE(return_diagnostics)) return(parameters)
    list(parameters = parameters, failure_reason = reason, solver = esem_run,
      status = if (!is.null(parameters)) "accepted" else if (!is.null(esem_run$fit))
        "parameter_extraction_failed" else esem_run$status %||% "input_rejected")
  }
  cos_sub <- tryCatch(extract_similarity_submatrix(cosine_sim_matrix, candidate_items), error = function(e) NULL)
  if (is.null(cos_sub)) { if (verbose) message("[Bootstrap ESEM] Could not extract submatrix."); return(finish(reason = "matrix_extraction_failed")) }

  esem_cor <- tryCatch(transform_cosine_for_esem(cos_sub, factor_assignment, factors), error = function(e) NULL)
  if (is.null(esem_cor)) { if (verbose) message("[Bootstrap ESEM] Correlation matrix transformation failed."); return(finish(reason = "matrix_transformation_failed")) }

  esem_syntax <- build_esem_syntax_safe(candidate_items, factor_assignment, factors)
  esem_rotation_args <- prepare_esem_rotation_args(rotation, rotation_args, candidate_items, factor_assignment, factors)
  esem_run <- run_esem_on_matrix(esem_syntax, esem_cor, n_obs, estimator, rotation,
    esem_rotation_args, iter_max = iter_max, return_diagnostics = TRUE, verbose = verbose, bounds = bounds)
  esem_fit <- esem_run$fit
  if (is.null(esem_fit)) {
    reasons <- esem_run$rejection_assessment$reasons %||% "no_admissible_fit"
    if (verbose) message("[Bootstrap ESEM] No admissible fit: ", paste(reasons, collapse = "; "), ".")
    return(finish(reason = reasons))
  }

  aligned_est <- tryCatch(
    extract_aligned_esem_solution(
      esem_fit, factor_assignment = factor_assignment, factors = factors,
      standardized = FALSE
    ),
    error = function(e) NULL
  )
  if (is.null(aligned_est)) return(finish(reason = "aligned_solution_unavailable"))
  lambda_mat <- aligned_est$lambda

  max_abs_loads <- apply(abs(lambda_mat), 1, max, na.rm = TRUE)
  propriety <- diagnose_esem_solution_propriety(
    esem_fit,
    loading_ceiling = 1.00,
    residual_floor = -1e-6,
    boundary_loading = heywood_ceiling,
    boundary_residual = 0.01
  )
  raw_boundary_flag <- any(max_abs_loads >= heywood_ceiling, na.rm = TRUE)
  if (isTRUE(propriety$improper)) {
    if (verbose) {
      message(sprintf(
        "[Bootstrap ESEM] Improper standardized solution (%s). Using fallback.",
        paste(propriety$reason, collapse = "; ")
      ))
    }
    attr(propriety, "failure_reason") <- "improper_standardized_solution"
    return(finish(reason = propriety$reason))
  }
  if (raw_boundary_flag && verbose) {
    message(sprintf(
      "[Bootstrap ESEM] High unstandardized loading flagged, but standardized solution is proper (max std loading = %.3f, min std residual variance = %.3f). Using fitted parameters.",
      propriety$max_std_loading,
      propriety$min_std_residual_variance
    ))
  } else if (isTRUE(propriety$near_boundary) && verbose) {
    message(sprintf(
      "[Bootstrap ESEM] Near-boundary standardized solution retained for DFI population (max std loading = %.3f, min std residual variance = %.3f).",
      propriety$max_std_loading,
      propriety$min_std_residual_variance
    ))
  }

  fitted_loadings <- lapply(setNames(factors, factors), function(f) {
    f_items <- names(factor_assignment[factor_assignment == f])
    f_items <- intersect(f_items, rownames(lambda_mat))
    if (length(f_items) == 0L) return(numeric(0))
    abs(lambda_mat[f_items, f, drop = TRUE])
  })

  fitted_factor_cors <- tryCatch({
    psi_mat <- aligned_est$psi
    if (is.null(psi_mat) || !is.matrix(psi_mat)) return(NULL)
    d_inv  <- diag(1 / sqrt(diag(psi_mat)), nrow(psi_mat))
    cor_lv <- d_inv %*% psi_mat %*% d_inv; diag(cor_lv) <- 1.0
    rownames(cor_lv) <- colnames(cor_lv) <- factors
    ut <- upper.tri(cor_lv); max_abs <- max(abs(cor_lv[ut]), na.rm = TRUE)
    if (max_abs >= max_fcor) {
      cor_lv[ut] <- pmin(pmax(cor_lv[ut], -(max_fcor - 0.01)), max_fcor - 0.01)
      cor_lv[lower.tri(cor_lv)] <- t(cor_lv)[lower.tri(cor_lv)]; diag(cor_lv) <- 1.0
    }
    cor_lv
  }, error = function(e) NULL)

  finish(list(
    fitted_loadings = fitted_loadings,
    fitted_factor_cors = fitted_factor_cors,
    esem_fit = esem_fit,
    esem_cor = esem_cor,
    esem_syntax = esem_syntax,
    rotation_args = esem_rotation_args,
    propriety = propriety,
    loading_source = "ESEM-fitted"
  ))
}

compute_heuristic_cutoffs <- function(n_factors, items_per_factor, n_obs = 300) {
  ipf <- min(as.integer(items_per_factor))
  base <- if (ipf <= 3L) list(cfi = 0.960, tli = 0.940, rmsea = 0.090, srmr = 0.080) else
    if (ipf <= 5L) list(cfi = 0.950, tli = 0.930, rmsea = 0.070, srmr = 0.065) else
      list(cfi = 0.930, tli = 0.910, rmsea = 0.060, srmr = 0.055)
  if (n_factors >= 5L) { base$cfi <- base$cfi - 0.015; base$rmsea <- base$rmsea + 0.005; base$srmr <- base$srmr + 0.005 }
  if (n_obs < 200L) { base$cfi <- base$cfi - 0.010; base$rmsea <- base$rmsea + 0.010 }
  base
}

# =================================================================
# 1, 2, 3  ESEM SYNTAX, COR TRANSFORMATION, SAFE RUNNER
# =================================================================
sanitize_lavaan_name <- function(x) gsub("[^A-Za-z0-9_]", "_", trimws(x))

.semantica_is_safe_lavaan_identifier <- function(x) {
  !is.na(x) & grepl("^[A-Za-z][A-Za-z0-9_]*$", x)
}

.semantica_make_lavaan_name_map <- function(selected_items, factors) {
  selected_items <- as.character(selected_items)
  factors <- as.character(factors)
  if (length(selected_items) == 0L || anyNA(selected_items) ||
      any(!nzchar(trimws(selected_items))) || anyDuplicated(selected_items)) {
    stop("ESEM item IDs must be unique, non-empty strings.", call. = FALSE)
  }
  if (length(factors) == 0L || anyNA(factors) ||
      any(!nzchar(trimws(factors))) || anyDuplicated(factors)) {
    stop("ESEM factor names must be unique, non-empty strings.", call. = FALSE)
  }

  # Preserve already-safe external item IDs whenever possible so ordinary
  # SEMANTICA output remains backward-compatible. Unsafe IDs receive a private,
  # deterministic transport name used only at the lavaan boundary.
  item_internal <- selected_items
  unsafe_item <- !.semantica_is_safe_lavaan_identifier(item_internal)
  reserved <- unique(c(selected_items[!unsafe_item], factors))
  next_unique <- function(prefix, index, used) {
    candidate <- sprintf("SEM_%s_%04d", prefix, index)
    while (candidate %in% used) {
      index <- index + 1L
      candidate <- sprintf("SEM_%s_%04d", prefix, index)
    }
    candidate
  }
  used <- reserved
  if (any(unsafe_item)) {
    for (i in which(unsafe_item)) {
      item_internal[[i]] <- next_unique("I", i, used)
      used <- c(used, item_internal[[i]])
    }
  }

  # Factors share lavaan's symbol namespace with observed variables. Preserve
  # safe factor labels only when they cannot collide with any item identifier.
  factor_internal <- factors
  factor_safe <- .semantica_is_safe_lavaan_identifier(factor_internal) &
    !factor_internal %in% item_internal
  used <- unique(c(item_internal, factor_internal[factor_safe]))
  for (i in which(!factor_safe)) {
    factor_internal[[i]] <- next_unique("F", i, used)
    used <- c(used, factor_internal[[i]])
  }

  list(
    item_to_internal = stats::setNames(item_internal, selected_items),
    internal_to_item = stats::setNames(selected_items, item_internal),
    factor_to_internal = stats::setNames(factor_internal, factors),
    internal_to_factor = stats::setNames(factors, factor_internal)
  )
}

.semantica_map_lavaan_matrix_dimnames <- function(x, name_map) {
  if (is.null(x) || !is.matrix(x) || is.null(name_map)) return(x)
  dims <- dimnames(x)
  if (is.null(dims)) return(x)
  row_map <- name_map$item_to_internal
  col_map <- name_map$factor_to_internal
  map_axis <- function(axis_names, primary_map, secondary_map = NULL) {
    if (is.null(axis_names)) return(NULL)
    out <- axis_names
    hit <- match(axis_names, names(primary_map))
    replace <- !is.na(hit)
    out[replace] <- unname(primary_map[hit[replace]])
    if (!is.null(secondary_map)) {
      hit2 <- match(out, names(secondary_map))
      replace2 <- !is.na(hit2)
      out[replace2] <- unname(secondary_map[hit2[replace2]])
    }
    out
  }
  if (length(dims) >= 1L && !is.null(dims[[1L]])) {
    dims[[1L]] <- map_axis(dims[[1L]], row_map)
  }
  if (length(dims) >= 2L && !is.null(dims[[2L]])) {
    # Rotation target columns represent factors. Prefer the factor namespace;
    # item fallback is retained only for generic square observed matrices.
    dims[[2L]] <- map_axis(dims[[2L]], col_map, row_map)
  }
  dimnames(x) <- dims
  x
}

.semantica_restore_lavaan_observed_names <- function(x, name_map) {
  if (is.null(x) || !is.matrix(x) || is.null(name_map)) return(x)
  reverse_map <- name_map$internal_to_item
  dims <- dimnames(x)
  if (is.null(dims)) return(x)
  restore_axis <- function(axis_names) {
    if (is.null(axis_names)) return(NULL)
    hit <- match(axis_names, names(reverse_map))
    replace <- !is.na(hit)
    axis_names[replace] <- unname(reverse_map[hit[replace]])
    axis_names
  }
  if (length(dims) >= 1L) dims[[1L]] <- restore_axis(dims[[1L]])
  if (length(dims) >= 2L) dims[[2L]] <- restore_axis(dims[[2L]])
  dimnames(x) <- dims
  x
}

build_esem_syntax_safe <- function(selected_items, factor_assignment, factors, block_name = "ESEM_BLOCK") {
  block_name <- sanitize_lavaan_name(block_name)
  if (!.semantica_is_safe_lavaan_identifier(block_name)) block_name <- "ESEM_BLOCK"
  name_map <- .semantica_make_lavaan_name_map(selected_items, factors)
  factors_s <- unname(name_map$factor_to_internal[as.character(factors)])
  items_s <- unname(name_map$item_to_internal[as.character(selected_items)])
  all_items_rhs <- paste(items_s, collapse = " + ")
  lines <- vapply(factors_s, function(f) sprintf('efa("%s")*%s =~ %s', block_name, f, all_items_rhs), character(1L))
  out <- paste(lines, collapse = "\n")
  attr(out, "semantica_lavaan_name_map") <- name_map
  out
}

build_esem_target_matrix <- function(selected_items, factor_assignment, factors) {
  if (is.null(selected_items) || is.null(factor_assignment) || is.null(factors)) return(NULL)
  selected_items <- as.character(selected_items)
  factors <- as.character(factors)
  name_map <- .semantica_make_lavaan_name_map(selected_items, factors)
  target <- matrix(0, nrow = length(selected_items), ncol = length(factors),
                   dimnames = list(
                     unname(name_map$item_to_internal[selected_items]),
                     unname(name_map$factor_to_internal[factors])
                   ))
  fa <- as.character(factor_assignment[selected_items])
  for (i in seq_along(selected_items)) {
    f_idx <- match(fa[[i]], factors)
    if (is.na(f_idx)) next
    # lavaan target rotation treats NA as freely estimated and numeric values
    # as rotation targets. We target cross-loadings near zero while allowing
    # the intended primary loading to rotate freely.
    target[i, f_idx] <- NA_real_
  }
  target
}

prepare_esem_rotation_args <- function(rotation, rotation_args = list(),
                                       selected_items = NULL,
                                       factor_assignment = NULL,
                                       factors = NULL) {
  if (is.null(rotation_args)) rotation_args <- list()
  if (!is.list(rotation_args)) rotation_args <- as.list(rotation_args)
  rotation_l <- tolower(rotation %||% "")
  needs_target <- rotation_l %in% c("target", "pst")
  arg_names <- tolower(names(rotation_args))
  has_target <- any(arg_names %in% c("target", "target.matrix", "target_matrix"))
  if (needs_target && !has_target) {
    target <- build_esem_target_matrix(selected_items, factor_assignment, factors)
    if (!is.null(target)) rotation_args$target <- target
  }
  if (needs_target && !is.null(selected_items) && !is.null(factors)) {
    name_map <- .semantica_make_lavaan_name_map(selected_items, factors)
    for (nm in intersect(names(rotation_args), c("target", "target.matrix", "target_matrix", "target.mask", "target_mask", "targetmask"))) {
      if (is.matrix(rotation_args[[nm]])) {
        rotation_args[[nm]] <- .semantica_map_lavaan_matrix_dimnames(rotation_args[[nm]], name_map)
      }
    }
  }
  if (identical(rotation_l, "pst")) {
    arg_names <- tolower(names(rotation_args))
    has_mask <- any(arg_names %in% c("target.mask", "target_mask", "targetmask"))
    if (!has_mask && is.matrix(rotation_args$target)) {
      # Match lavaan's target->PST convention: finite cells are active target
      # constraints and NA cells remain freely rotated.
      mask <- matrix(1, nrow = nrow(rotation_args$target), ncol = ncol(rotation_args$target),
                     dimnames = dimnames(rotation_args$target))
      mask[is.na(rotation_args$target)] <- 0
      rotation_args$target.mask <- mask
    }
  }
  rotation_args
}

transform_cosine_for_esem <- function(cos_matrix, factor_assignment = NULL, factors = NULL,
                                      material_change = 0.02) {
  if (!is.matrix(cos_matrix)) cos_matrix <- as.matrix(cos_matrix)
  material_change <- suppressWarnings(as.numeric(material_change[1L]))
  if (!is.finite(material_change) || material_change < 0) {
    stop("'material_change' must be a finite nonnegative number.", call. = FALSE)
  }
  p <- nrow(cos_matrix)
  if (p < 2L) {
    attr(cos_matrix, "semantica_matrix_repair") <- list(
      n_items = p, min_eigen_before = NA_real_, min_eigen_after = NA_real_,
      min_eigen_after_normalization = NA_real_, min_eigen_after_clipping = NA_real_,
      block_repairs = 0L, used_global_eigen_repair = FALSE, used_nearPD = FALSE,
      repair_required = FALSE, matrix_source = "raw_semantic_proxy",
      frobenius_change = 0, relative_frobenius_change = 0, max_abs_change = 0,
      mean_abs_offdiag_change = 0, offdiag_pearson = 1, offdiag_spearman = 1,
      proportion_materially_changed = 0, material_change = material_change,
      normalization_frobenius_change = 0, clipping_frobenius_change = 0,
      eigen_repair_frobenius_change = 0,
      threshold_free_primary = TRUE
    )
    return(cos_matrix)
  }
  nms <- dimnames(cos_matrix)
  raw_input <- cos_matrix
  raw_symmetric <- (raw_input + t(raw_input)) / 2
  dimnames(raw_symmetric) <- nms
  min_before <- min(eigen(raw_symmetric, symmetric = TRUE, only.values = TRUE)$values)
  normalized <- raw_symmetric
  diag(normalized) <- 1.0
  min_after_normalization <- min(eigen(normalized, symmetric = TRUE, only.values = TRUE)$values)
  clipped <- normalized
  off_original <- clipped[row(clipped) != col(clipped)]
  clipped[row(clipped) != col(clipped)] <- pmin(pmax(off_original, -0.9999), 0.9999)
  diag(clipped) <- 1.0
  min_after_clipping <- min(eigen(clipped, symmetric = TRUE, only.values = TRUE)$values)
  m <- clipped
  block_repairs <- 0L
  used_global_eigen_repair <- FALSE
  used_nearPD <- FALSE

  if (!is.null(factor_assignment) && !is.null(factors)) {
    for (f in factors) {
      f_items <- names(factor_assignment[factor_assignment == f])
      f_items <- intersect(f_items, rownames(m))
      if (length(f_items) < 2L) next
      block <- m[f_items, f_items, drop = FALSE]
      evals_b <- eigen(block, symmetric = TRUE, only.values = TRUE)$values
      if (min(evals_b) < 1e-6) {
        block_repairs <- block_repairs + 1L
        eig_b <- eigen(block, symmetric = TRUE)
        eig_b$values <- pmax(eig_b$values, 1e-4)
        block_fixed <- eig_b$vectors %*% diag(eig_b$values, length(eig_b$values)) %*% t(eig_b$vectors)
        D_inv <- diag(1 / sqrt(diag(block_fixed)), length(f_items))
        block_fixed <- D_inv %*% block_fixed %*% D_inv
        diag(block_fixed) <- 1.0
        m[f_items, f_items] <- block_fixed
      }
    }
  }

  evals <- eigen(m, symmetric = TRUE, only.values = TRUE)$values
  if (min(evals) < 1e-6) {
    used_global_eigen_repair <- TRUE
    eig <- eigen(m, symmetric = TRUE)
    eig$values <- pmax(eig$values, 1e-4)
    m_fixed <- eig$vectors %*% diag(eig$values, length(eig$values)) %*% t(eig$vectors)
    D_inv <- diag(1 / sqrt(diag(m_fixed)), p)
    m <- D_inv %*% m_fixed %*% D_inv
    diag(m) <- 1.0
    if (min(eigen(m, symmetric = TRUE, only.values = TRUE)$values) < 1e-8) {
      pd <- tryCatch(
        as.matrix(Matrix::nearPD(m, corr = TRUE, keepDiag = TRUE, do2eigen = TRUE, maxit = 1000)$mat),
        error = function(e) m
      )
      used_nearPD <- !isTRUE(all.equal(pd, m, tolerance = 1e-12))
      diag(pd) <- 1.0
      m <- pd
    }
  }
  dimnames(m) <- nms
  min_after <- min(eigen(m, symmetric = TRUE, only.values = TRUE)$values)
  delta <- m - raw_input
  normalization_delta <- normalized - raw_input
  clipping_delta <- clipped - normalized
  eigen_repair_delta <- m - clipped
  off_idx <- upper.tri(delta)
  original_off <- as.numeric(raw_input[off_idx])
  repaired_off <- as.numeric(m[off_idx])
  frobenius_change <- sqrt(sum(delta^2))
  normalization_frobenius_change <- sqrt(sum(normalization_delta^2))
  clipping_frobenius_change <- sqrt(sum(clipping_delta^2))
  eigen_repair_frobenius_change <- sqrt(sum(eigen_repair_delta^2))
  semantic_offdiag_norm <- sqrt(sum((raw_input - diag(p))^2))
  relative_frobenius_change <- if (is.finite(semantic_offdiag_norm) && semantic_offdiag_norm > sqrt(.Machine$double.eps)) {
    frobenius_change / semantic_offdiag_norm
  } else if (frobenius_change <= sqrt(.Machine$double.eps)) 0 else NA_real_
  repair_required <- block_repairs > 0L || isTRUE(used_global_eigen_repair) || isTRUE(used_nearPD) ||
    frobenius_change > sqrt(.Machine$double.eps)
  repair_info <- list(
    n_items = p,
    min_eigen_before = unname(min_before),
    min_eigen_after = unname(min_after),
    min_eigen_after_normalization = unname(min_after_normalization),
    min_eigen_after_clipping = unname(min_after_clipping),
    block_repairs = block_repairs,
    used_global_eigen_repair = used_global_eigen_repair,
    used_nearPD = used_nearPD,
    repair_required = repair_required,
    matrix_source = if (repair_required) "repaired_semantic_proxy" else "raw_semantic_proxy",
    frobenius_change = frobenius_change,
    relative_frobenius_change = relative_frobenius_change,
    max_abs_change = max(abs(delta)),
    mean_abs_offdiag_change = mean(abs(delta[off_idx])),
    normalization_frobenius_change = normalization_frobenius_change,
    clipping_frobenius_change = clipping_frobenius_change,
    eigen_repair_frobenius_change = eigen_repair_frobenius_change,
    offdiag_pearson = if (length(original_off) > 1L && stats::sd(original_off) > 0 && stats::sd(repaired_off) > 0) {
      suppressWarnings(stats::cor(original_off, repaired_off, method = "pearson"))
    } else if (isTRUE(all.equal(original_off, repaired_off, tolerance = 1e-12))) 1 else NA_real_,
    offdiag_spearman = if (length(original_off) > 1L && length(unique(original_off)) > 1L && length(unique(repaired_off)) > 1L) {
      suppressWarnings(stats::cor(original_off, repaired_off, method = "spearman"))
    } else if (isTRUE(all.equal(original_off, repaired_off, tolerance = 1e-12))) 1 else NA_real_,
    # Retained only as a backwards-compatible descriptive count. Method
    # interpretation should prefer the continuous, threshold-free quantities
    # above because no universal acceptable repair threshold is established.
    proportion_materially_changed = mean(abs(delta[off_idx]) >= material_change),
    material_change = material_change,
    threshold_free_primary = TRUE,
    interpretation = paste(
      "Repair dependence is reported continuously through relative Frobenius",
      "change and off-diagonal Pearson/Spearman preservation. The legacy",
      "material-change proportion is descriptive only and is not a pass/fail",
      "criterion. Any repaired matrix remains a semantic structural proxy."
    )
  )
  attr(m, "semantica_matrix_repair") <- repair_info
  m
}

# Backward-compatible internal alias for older code paths.
transform_cosine_for_cfa <- transform_cosine_for_esem

# =================================================================
# 3-B  SAMPLE-FREE PFA AND RMSEA-POWER REFERENCE N
# =================================================================
efa_degrees_of_freedom <- function(n_indicators, n_factors) {
  p <- as.integer(n_indicators)
  m <- as.integer(n_factors)
  if (!is.finite(p) || !is.finite(m) || p < 2L || m < 1L || p <= m) return(NA_real_)
  ((p - m)^2 - p - m) / 2
}

rmsea_power <- function(n_obs, df, rmsea_null = 0.05, rmsea_alt = 0.06,
                        alpha = 0.05) {
  n_obs <- as.numeric(n_obs)
  df <- as.numeric(df)
  rmsea_null <- as.numeric(rmsea_null)
  rmsea_alt <- as.numeric(rmsea_alt)
  alpha <- as.numeric(alpha)
  if (!is.finite(n_obs) || !is.finite(df) || n_obs <= 1L || df <= 0 ||
      !is.finite(rmsea_null) || !is.finite(rmsea_alt) ||
      rmsea_null < 0 || rmsea_alt <= rmsea_null ||
      !is.finite(alpha) || alpha <= 0 || alpha >= 1) {
    return(NA_real_)
  }
  ncp_null <- (n_obs - 1) * df * rmsea_null^2
  ncp_alt <- (n_obs - 1) * df * rmsea_alt^2
  crit <- suppressWarnings(stats::qchisq(1 - alpha, df = df, ncp = ncp_null))
  if (!is.finite(crit)) return(NA_real_)
  pow <- suppressWarnings(1 - stats::pchisq(crit, df = df, ncp = ncp_alt))
  if (!is.finite(pow)) NA_real_ else max(0, min(1, pow))
}

required_n_for_rmsea_power <- function(df, n_indicators = NULL,
                                       rmsea_null = 0.05, rmsea_alt = 0.06,
                                       power = 0.80, alpha = 0.05,
                                       min_n = NULL, max_n = Inf) {
  df <- as.numeric(df)
  power <- as.numeric(power)
  max_n_value <- if (is.null(max_n)) Inf else suppressWarnings(as.numeric(max_n[1L]))
  if (length(max_n_value) == 0L || is.na(max_n_value) || max_n_value <= 0) {
    max_n_value <- Inf
  }
  lower <- if (!is.null(min_n)) {
    max(2L, as.integer(min_n))
  } else if (!is.null(n_indicators) && is.finite(as.numeric(n_indicators))) {
    as.integer(as.numeric(n_indicators)) + 3L
  } else {
    2L
  }
  if (!is.finite(df) || df <= 0 || !is.finite(power) || power <= 0 || power >= 1) {
    return(NA_integer_)
  }
  finite_max <- is.finite(max_n_value)
  hi <- if (finite_max) {
    max(lower, max(10L, as.integer(max_n_value)))
  } else {
    max(lower, 10L)
  }
  hi_power <- rmsea_power(hi, df, rmsea_null, rmsea_alt, alpha)
  if (!finite_max) {
    integer_ceiling <- .Machine$integer.max - 1L
    while ((!is.finite(hi_power) || hi_power < power) && hi < integer_ceiling) {
      next_hi <- min(integer_ceiling, max(hi + 1L, hi * 2L))
      if (!is.finite(next_hi) || next_hi <= hi) break
      hi <- as.integer(next_hi)
      hi_power <- rmsea_power(hi, df, rmsea_null, rmsea_alt, alpha)
    }
  }
  if (!is.finite(hi_power) || hi_power < power) return(NA_integer_)
  lo <- lower
  while (lo < hi) {
    mid <- floor((lo + hi) / 2)
    mid_power <- rmsea_power(mid, df, rmsea_null, rmsea_alt, alpha)
    if (is.finite(mid_power) && mid_power >= power) hi <- mid else lo <- mid + 1L
  }
  as.integer(lo)
}

.semantica_esem_reference_n_floor <- function(n_indicators, n_factors,
                                              min_n = NULL) {
  p <- suppressWarnings(as.integer(n_indicators[1L]))
  m <- suppressWarnings(as.integer(n_factors[1L]))
  if (!is.finite(p) || p < 2L) p <- 2L
  if (!is.finite(m) || m < 1L) m <- 1L
  pd_floor <- p + 3L
  if (!is.null(min_n)) {
    user_min <- suppressWarnings(as.integer(min_n[1L]))
    if (is.finite(user_min) && user_min > 0L) {
      return(max(pd_floor, user_min))
    }
  }
  # RMSEA-power can choose very small N for high-df ESEM models. DFI refits
  # also need a reasonably stable sampled correlation matrix, so auto mode
  # combines RMSEA-power with a conservative covariance-stability floor.
  max(pd_floor, ceiling(5 * p), ceiling(40 * m))
}

estimate_esem_reference_sample_size <- function(items_per_factor, n_factors = length(items_per_factor),
                                                rmsea_null = 0.05, rmsea_alt = 0.06,
                                                power = 0.80, alpha = 0.05,
                                                min_n = NULL, max_n = Inf) {
  counts <- suppressWarnings(as.integer(items_per_factor))
  counts <- counts[is.finite(counts) & counts > 0L]
  p <- sum(counts)
  m <- as.integer(n_factors)
  df <- efa_degrees_of_freedom(p, m)
  pd_lower <- p + 3L
  lower <- .semantica_esem_reference_n_floor(p, m, min_n = min_n)
  max_n_value <- if (is.null(max_n)) Inf else suppressWarnings(as.numeric(max_n[1L]))
  if (length(max_n_value) == 0L || is.na(max_n_value) || max_n_value <= 0) {
    max_n_value <- Inf
  }
  max_n_eff <- if (is.finite(max_n_value)) {
    max(lower, max(10L, as.integer(max_n_value)))
  } else {
    Inf
  }
  n_req <- required_n_for_rmsea_power(
    df = df, n_indicators = p, rmsea_null = rmsea_null,
    rmsea_alt = rmsea_alt, power = power, alpha = alpha,
    min_n = lower, max_n = max_n_eff
  )
  power_only_n_req <- required_n_for_rmsea_power(
    df = df, n_indicators = p, rmsea_null = rmsea_null,
    rmsea_alt = rmsea_alt, power = power, alpha = alpha,
    min_n = pd_lower, max_n = max_n_eff
  )
  achieved_power <- rmsea_power(n_req, df, rmsea_null, rmsea_alt, alpha)
  max_n_power <- if (is.finite(max_n_eff)) {
    rmsea_power(max_n_eff, df, rmsea_null, rmsea_alt, alpha)
  } else {
    NA_real_
  }
  target_power_reached <- is.finite(n_req) &&
    is.finite(achieved_power) && achieved_power >= power
  underpowered_at_max_n <- !target_power_reached &&
    is.finite(max_n_eff) &&
    is.finite(df) && df > 0 &&
    is.finite(max_n_power) && is.finite(power) &&
    max_n_power < power
  note <- "Reference fit N for semantic-proxy RMSEA testing, chosen by noncentral chi-square RMSEA power analysis; this is not a response-data validation sample-size recommendation."
  method <- "MacCallum-Browne-Sugawara RMSEA power"
  if (!is.finite(df) || df <= 0) {
    n_req <- max(lower, p + 3L)
    note <- paste(
      "Model has nonpositive or unstable approximate EFA degrees of freedom;",
      "using the minimum N required to sample a positive-definite correlation matrix."
    )
    method <- "positive-definite minimum fallback"
  } else if (underpowered_at_max_n) {
    n_req <- max_n_eff
    note <- paste(
      "Requested RMSEA-power target was not reached within reference_max_n;",
      "using reference_max_n as the semantic-proxy ESEM anchor instead of",
      "falling back to the positive-definite minimum. Increase reference_max_n",
      "or set reference_max_n = Inf if a larger proxy N is desired."
    )
    method <- "reference_max_n underpowered fallback"
  } else if (is.na(n_req)) {
    n_req <- max(lower, p + 3L)
    note <- paste(
      "RMSEA-power reference N could not be estimated from the supplied inputs;",
      "using the minimum N required to sample a positive-definite correlation matrix."
    )
    method <- "positive-definite minimum fallback"
  }
  low_df <- is.finite(df) && df > 0 && df < 10
  floor_applied <- is.finite(power_only_n_req) &&
    is.finite(lower) &&
    power_only_n_req < lower &&
    identical(method, "MacCallum-Browne-Sugawara RMSEA power")
  if (floor_applied) {
    note <- paste(
      note,
      sprintf(
        "The RMSEA-power solution alone was N=%d; SEMANTICA raised the auto reference N to %d using a covariance-stability floor for ESEM/DFI refits.",
        as.integer(power_only_n_req), as.integer(lower)
      )
    )
    method <- "MacCallum-Browne-Sugawara RMSEA power with covariance-stability floor"
  }
  if (low_df) {
    note <- paste(
      note,
      "Low approximate EFA degrees of freedom can make RMSEA-power reference N sensitive;",
      "inspect semantic proxy N-sensitivity diagnostics."
    )
  }
  list(
    n_obs = as.integer(n_req),
    p = as.integer(p),
    n_factors = as.integer(m),
    df = as.numeric(df),
    rmsea_null = rmsea_null,
    rmsea_alt = rmsea_alt,
    power = power,
    alpha = alpha,
    power_only_n_obs = as.integer(power_only_n_req),
    stability_floor_n = as.integer(lower),
    stability_floor_applied = isTRUE(floor_applied),
    max_n = if (is.finite(max_n_eff)) as.integer(max_n_eff) else Inf,
    max_n_power = as.numeric(max_n_power),
    achieved_power = as.numeric(achieved_power),
    target_power_reached = isTRUE(target_power_reached),
    underpowered_at_max_n = isTRUE(underpowered_at_max_n),
    method = method,
    note = note,
    role = "semantic_proxy_fit_anchor",
    respondent_sample_size = FALSE,
    used_for = c("semantic_proxy_esem", "semantic_proxy_dfi"),
    not_for = c("response_validation", "study_sample_size_recommendation"),
    low_df_warning = low_df
  )
}

pfa_harmonic_mean <- function(x) {
  x <- as.numeric(x)
  x <- x[is.finite(x)]
  if (length(x) == 0L || any(x <= 0)) return(0)
  length(x) / sum(1 / pmax(x, 1e-6))
}

build_pfa_target_matrix <- function(items, factor_assignment, factors,
                                    primary_target = 1) {
  items <- as.character(items)
  factors <- as.character(factors)
  target <- matrix(0, nrow = length(items), ncol = length(factors),
                   dimnames = list(items, factors))
  primary_target <- suppressWarnings(as.numeric(primary_target))
  if (!is.finite(primary_target) || primary_target <= 0) primary_target <- 1
  for (item in items) {
    f <- as.character(factor_assignment[[item]])
    f_idx <- match(f, factors)
    if (!is.na(f_idx)) target[item, f_idx] <- primary_target
  }
  target
}

apply_pfa_loading_rotation <- function(loadings, rotation,
                                       target_matrix = NULL,
                                       target_random_starts = 10L) {
  rotation <- match.arg(rotation, c("promax", "target_oblique", "oblimin", "varimax", "none"))
  if (!is.matrix(loadings)) loadings <- as.matrix(loadings)
  phi <- diag(ncol(loadings))
  rotation_note <- NULL

  if (rotation == "none") {
    return(list(loadings = loadings, phi = phi, rotation = "none",
                requested_rotation = rotation, rotation_note = rotation_note))
  }
  if (rotation == "varimax") {
    rot <- tryCatch(stats::varimax(loadings), error = function(e) NULL)
    if (is.null(rot)) {
      return(list(loadings = loadings, phi = phi, rotation = "none",
                  requested_rotation = rotation, rotation_note = "Varimax rotation failed."))
    }
    loadings <- unclass(rot$loadings)
    return(list(loadings = loadings, phi = phi, rotation = "varimax",
                requested_rotation = rotation, rotation_note = rotation_note))
  }
  if (rotation == "promax") {
    rot <- tryCatch(stats::promax(loadings), error = function(e) NULL)
    if (!is.null(rot)) {
      phi <- tryCatch(solve(crossprod(rot$rotmat)), error = function(e) NULL)
      if (!is.null(phi)) {
        return(list(loadings = unclass(rot$loadings), phi = phi, rotation = "promax",
                    requested_rotation = rotation, rotation_note = rotation_note))
      }
    }
    return(list(loadings = loadings, phi = diag(ncol(loadings)), rotation = "none",
                requested_rotation = rotation, rotation_note = "Promax rotation failed."))
  }

  if (rotation == "oblimin") {
    if (requireNamespace("GPArotation", quietly = TRUE)) {
      oblimin_fn <- getExportedValue("GPArotation", "oblimin")
      rot <- tryCatch(
        suppressWarnings(oblimin_fn(
          loadings,
          randomStarts = max(0L, as.integer(target_random_starts))
        )),
        error = function(e) NULL
      )
      if (isTRUE(rot$convergence) && !is.null(rot$loadings)) {
        loadings <- as.matrix(rot$loadings)
        phi <- if (!is.null(rot$Phi) && is.matrix(rot$Phi)) rot$Phi else diag(ncol(loadings))
        rownames(phi) <- colnames(phi) <- colnames(loadings)
        rotation_note <- "Direct oblimin oblique rotation via GPArotation::oblimin."
        return(list(loadings = loadings, phi = phi, rotation = "oblimin",
                    requested_rotation = rotation, rotation_note = rotation_note))
      }
      rotation_note <- "oblimin requested but GPArotation::oblimin failed; promax fallback used."
    } else {
      rotation_note <- "oblimin requested but GPArotation is not installed; promax fallback used."
    }
    fallback <- apply_pfa_loading_rotation(loadings, "promax")
    fallback$requested_rotation <- "oblimin"
    fallback$rotation_note <- rotation_note
    return(fallback)
  }

  if (rotation == "target_oblique") {
    target_ok <- !is.null(target_matrix) &&
      is.matrix(target_matrix) &&
      nrow(target_matrix) == nrow(loadings) &&
      ncol(target_matrix) == ncol(loadings)
    if (target_ok && !is.null(rownames(loadings)) && !is.null(rownames(target_matrix))) {
      target_matrix <- target_matrix[rownames(loadings), , drop = FALSE]
    }
    if (target_ok && requireNamespace("GPArotation", quietly = TRUE)) {
      target_q <- getExportedValue("GPArotation", "targetQ")
      colnames(loadings) <- colnames(target_matrix) %||% colnames(loadings)
      rot <- tryCatch(
        suppressWarnings(target_q(
          loadings,
          Target = target_matrix,
          randomStarts = max(0L, as.integer(target_random_starts))
        )),
        error = function(e) NULL
      )
      if (!is.null(rot) && !is.null(rot$loadings)) {
        loadings <- as.matrix(rot$loadings)
        rownames(loadings) <- rownames(target_matrix)
        colnames(loadings) <- colnames(target_matrix)
        phi <- if (!is.null(rot$Phi) && is.matrix(rot$Phi)) rot$Phi else diag(ncol(loadings))
        rownames(phi) <- colnames(phi) <- colnames(loadings)
        rotation_note <- "Fully specified oblique target rotation via GPArotation::targetQ; primary targets mark intended nonzero loadings and cross-loadings target zero."
        return(list(loadings = loadings, phi = phi, rotation = "target_oblique",
                    requested_rotation = rotation, rotation_note = rotation_note))
      }
      rotation_note <- "target_oblique requested but GPArotation::targetQ failed; promax fallback used."
    } else if (!requireNamespace("GPArotation", quietly = TRUE)) {
      rotation_note <- "target_oblique requested but GPArotation is not installed; promax fallback used."
    } else {
      rotation_note <- "target_oblique requested but a compatible target matrix was unavailable; promax fallback used."
    }
    fallback <- apply_pfa_loading_rotation(loadings, "promax")
    fallback$requested_rotation <- "target_oblique"
    fallback$rotation_note <- rotation_note
    return(fallback)
  }
}

extract_pfa_loadings <- function(cor_matrix, n_factors,
                                 extraction = c("principal", "ml", "minres"),
                                 rotation = c("promax", "target_oblique", "oblimin", "varimax", "none"),
                                 target_matrix = NULL,
                                 already_transformed = FALSE) {
  extraction <- match.arg(extraction)
  rotation <- match.arg(rotation)
  if (!is.matrix(cor_matrix)) cor_matrix <- as.matrix(cor_matrix)
  p <- nrow(cor_matrix)
  if (p < 2L || n_factors < 1L || n_factors >= p) return(NULL)
  if (!isTRUE(already_transformed)) cor_matrix <- transform_cosine_for_esem(cor_matrix)

  fit <- NULL
  actual <- extraction
  fit_warnings <- character()
  if (extraction == "minres") {
    if (!requireNamespace("psych", quietly = TRUE)) {
      stop("Minimum-residual PFA requires the 'psych' package.", call. = FALSE)
    }
    fit <- tryCatch(
      withCallingHandlers(psych::fa(
        cor_matrix, nfactors = n_factors, fm = "minres", rotate = "none",
        scores = "none", smooth = FALSE
      ), warning = function(w) {
        fit_warnings <<- c(fit_warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }),
      error = function(e) NULL
    )
    if (is.null(fit) || any(!is.finite(fit$loadings))) return(NULL)
  }
  if (extraction == "ml") {
    fit <- tryCatch(
      suppressWarnings(stats::factanal(
        covmat = list(cov = cor_matrix, n.obs = NA_integer_),
        factors = n_factors,
        rotation = "none",
        control = list(maxit = 100L)
      )),
      error = function(e) NULL
    )
    if (is.null(fit)) actual <- "principal"
  }

  if (is.null(fit)) {
    eig <- eigen(cor_matrix, symmetric = TRUE)
    vals <- pmax(eig$values[seq_len(n_factors)], 0)
    loadings <- eig$vectors[, seq_len(n_factors), drop = FALSE] %*% diag(sqrt(vals), n_factors)
  } else {
    loadings <- unclass(fit$loadings)
  }
  rownames(loadings) <- rownames(cor_matrix)
  colnames(loadings) <- paste0("PFA", seq_len(n_factors))
  rot <- apply_pfa_loading_rotation(loadings, if (n_factors == 1L) "none" else rotation, target_matrix)
  loadings <- rot$loadings
  phi <- rot$phi
  rownames(loadings) <- rownames(cor_matrix)
  colnames(loadings) <- paste0("PFA", seq_len(ncol(loadings)))
  if (identical(rot$rotation, "target_oblique") && !is.null(target_matrix) && ncol(target_matrix) == ncol(loadings)) {
    colnames(loadings) <- colnames(target_matrix)
    if (is.matrix(phi) && nrow(phi) == ncol(loadings)) rownames(phi) <- colnames(phi) <- colnames(loadings)
  }
  list(loadings = loadings, phi = phi, extraction = actual, rotation = rot$rotation,
       requested_rotation = rotation, rotation_note = rot$rotation_note, fit = fit,
       fit_warnings = unique(fit_warnings))
}

.semantica_adjusted_rand_index <- function(labels_a, labels_b) {
  if (length(labels_a) != length(labels_b) || length(labels_a) < 2L) {
    return(list(value = NA_real_, reason = "partitions must contain the same two or more observations"))
  }
  ok <- !is.na(labels_a) & !is.na(labels_b)
  if (sum(ok) < 2L) return(list(value = NA_real_, reason = "too few complete partition labels"))
  if (!all(ok)) return(list(value = NA_real_, reason = "incomplete partition labels"))
  labels_a <- as.character(labels_a); labels_b <- as.character(labels_b)
  tab <- table(labels_a, labels_b)
  choose2 <- function(x) x * (x - 1) / 2
  n <- sum(tab)
  total_pairs <- choose2(n)
  if (!is.finite(total_pairs) || total_pairs <= 0) return(list(value = NA_real_, reason = "insufficient pairs"))
  index <- sum(choose2(tab))
  row_pairs <- sum(choose2(rowSums(tab)))
  col_pairs <- sum(choose2(colSums(tab)))
  expected <- row_pairs * col_pairs / total_pairs
  max_index <- 0.5 * (row_pairs + col_pairs)
  denom <- max_index - expected
  # Both partitions collapsed, or both all singletons, are identical partitions.
  if (denom == 0) return(list(value = 1, reason = NULL))
  list(value = (index - expected) / denom, reason = NULL)
}

compute_pfa_diagnostics <- function(cos_matrix, factor_assignment, factors,
                                    extraction = c("principal", "ml", "minres"),
                                    rotation = c("promax", "target_oblique", "oblimin", "varimax", "none"),
                                    min_loading = 0.40,
                                    min_margin = NULL,
                                    max_abs_loading = Inf, fit_cache = NULL) {
  extraction <- match.arg(extraction)
  rotation <- match.arg(rotation)
  if (!is.null(fit_cache)) return(.semantica_cached_fit(fit_cache,
    list(kind = "pfa", matrix = cos_matrix, assignment = factor_assignment, factors = factors,
      extraction = extraction, rotation = rotation, minimum = min_loading, margin = min_margin,
      maximum = max_abs_loading), function() compute_pfa_diagnostics(cos_matrix, factor_assignment,
      factors, extraction, rotation, min_loading, min_margin, max_abs_loading))$value)
  fail <- list(
    available = FALSE, score = 0, recovery_score = 0, factor_presence_recovery = 0,
    availability = "unavailable", alignment = NULL, ambiguous_item_count = NA_integer_,
    structure_disposition = "unavailable",
    partition_agreement_ari = NA_real_, partition_agreement_reason = "PFA diagnostics unavailable",
    salience_score = 0, clarity_score = 0,
    criterion_attainment_score = 0, continuous_salience_score = 0,
    continuous_clarity_score = 0, partition_quality_score = 0,
    max_abs_loading_observed = NA_real_, max_abs_loading_reference = NA_real_,
    boundary_loading_count = 0L, boundary_loading_rate = NA_real_,
    boundary_loading_penalty = NA_real_, unpenalized_score = 0,
    score_schema = "pfa-continuous-geometry-v3",
    extraction = extraction, rotation = rotation,
    note = "PFA diagnostics unavailable."
  )
  if (is.null(cos_matrix) || is.null(factor_assignment) || is.null(factors)) return(fail)
  items <- intersect(rownames(cos_matrix), names(factor_assignment))
  factors <- as.character(factors)
  factor_assignment <- factor_assignment[items]
  if (length(items) < length(factors) + 2L || length(factors) < 2L) {
    fail$note <- "Too few indicators for sample-free PFA."
    return(fail)
  }
  cor_matrix <- tryCatch(transform_cosine_for_esem(cos_matrix[items, items, drop = FALSE]), error = function(e) NULL)
  if (is.null(cor_matrix)) return(fail)
  target_matrix <- NULL
  if (rotation == "target_oblique") {
    target_matrix <- build_pfa_target_matrix(rownames(cor_matrix), factor_assignment, factors, primary_target = 1)
  }
  pfa <- extract_pfa_loadings(
    cor_matrix, length(factors), extraction, rotation,
    target_matrix = target_matrix, already_transformed = TRUE
  )
  if (is.null(pfa) && extraction == "ml") {
    pfa <- extract_pfa_loadings(
      cor_matrix, length(factors), "principal", rotation,
      target_matrix = target_matrix, already_transformed = TRUE
    )
  }
  if (is.null(pfa)) return(fail)

  loadings <- pfa$loadings
  abs_load <- abs(loadings)
  avg_abs <- matrix(NA_real_, nrow = length(factors), ncol = ncol(abs_load),
                    dimnames = list(factors, colnames(abs_load)))
  for (f in factors) {
    f_items <- intersect(names(factor_assignment[factor_assignment == f]), rownames(abs_load))
    if (length(f_items) > 0L) avg_abs[f, ] <- colMeans(abs_load[f_items, , drop = FALSE], na.rm = TRUE)
  }
  dominant_labels <- .semantica_unique_top_prototype(t(avg_abs), factors)
  recovered_factors <- unique(dominant_labels[!is.na(dominant_labels)])
  recovery_score <- length(recovered_factors) / length(factors)

  if (any(!is.finite(avg_abs))) return(fail)
  alignment <- .semantica_solve_factor_assignment(avg_abs)
  mapping <- stats::setNames(alignment$assignment, factors)

  # Factor axes are sign-indeterminate. Anchor each recovered PFA dimension so
  # the mean intended-factor loading is positive; this preserves the model while
  # making loading maps and PFA-derived factor correlations interpretable.
  sign_flips <- rep(1, ncol(loadings))
  names(sign_flips) <- colnames(loadings)
  for (f in factors) {
    f_col <- mapping[[f]]
    f_items <- intersect(names(factor_assignment[factor_assignment == f]), rownames(loadings))
    if (!is.finite(f_col) || is.na(f_col) || f_col < 1L || f_col > ncol(loadings) ||
        length(f_items) == 0L) {
      next
    }
    mean_signed <- mean(as.numeric(loadings[f_items, f_col, drop = TRUE]), na.rm = TRUE)
    if (is.finite(mean_signed) && mean_signed < 0) sign_flips[[f_col]] <- -1
  }
  if (any(sign_flips < 0)) {
    loadings <- sweep(loadings, 2L, sign_flips, `*`)
    if (!is.null(pfa$phi) && is.matrix(pfa$phi) &&
        nrow(pfa$phi) == length(sign_flips) && ncol(pfa$phi) == length(sign_flips)) {
      pfa$phi <- sweep(sweep(pfa$phi, 1L, sign_flips, `*`), 2L, sign_flips, `*`)
      rownames(pfa$phi) <- colnames(pfa$phi) <- colnames(loadings)
      diag(pfa$phi) <- 1
    }
    pfa$loadings <- loadings
    abs_load <- abs(loadings)
  }

  min_loading <- suppressWarnings(as.numeric(min_loading))
  if (!is.finite(min_loading) || min_loading <= 0) min_loading <- 0.40
  min_margin <- suppressWarnings(as.numeric(min_margin %||% (min_loading / 2)))
  if (!is.finite(min_margin) || min_margin <= 0) min_margin <- min_loading / 2
  max_abs_loading <- suppressWarnings(as.numeric(max_abs_loading[1L]))
  if (length(max_abs_loading) != 1L || !is.finite(max_abs_loading) ||
      max_abs_loading <= 0) {
    max_abs_loading <- Inf
  }

  item_rows <- vector("list", length(items))
  primary <- cross <- margin <- numeric(length(items))
  for (i in seq_along(items)) {
    item <- items[i]
    f <- as.character(factor_assignment[[item]])
    f_col <- if (f %in% names(mapping)) mapping[[f]] else NA_integer_
    primary[i] <- if (is.finite(f_col) && !is.na(f_col)) abs_load[item, f_col] else NA_real_
    other_cols <- setdiff(seq_len(ncol(abs_load)), f_col)
    cross[i] <- if (length(other_cols) > 0L) max(abs_load[item, other_cols], na.rm = TRUE) else 0
    if (!is.finite(cross[i])) cross[i] <- 0
    margin[i] <- primary[i] - cross[i]
    item_rows[[i]] <- data.frame(
      item = item, factor = f,
      primary_loading = primary[i],
      max_cross_loading = cross[i],
      loading_margin = margin[i],
      stringsAsFactors = FALSE
    )
  }
  item_diagnostics <- do.call(rbind, item_rows)
  dominant_component <- .semantica_unique_top_prototype(abs_load[items, , drop = FALSE], colnames(abs_load))
  partition_agreement <- .semantica_adjusted_rand_index(
    as.character(factor_assignment[items]), dominant_component
  )
  item_diagnostics$dominant_pfa_component <- unname(dominant_component[item_diagnostics$item])
  # Threshold-attainment fields are retained for interpretive continuity, but
  # they no longer define the PFA optimization score because ratios clipped at
  # one saturate as soon as every item clears a reference threshold.
  salience_score <- mean(pmin(pmax(primary / min_loading, 0), 1), na.rm = TRUE)
  clarity_score <- mean(pmin(pmax(margin / min_margin, 0), 1), na.rm = TRUE)
  if (!is.finite(salience_score)) salience_score <- 0
  if (!is.finite(clarity_score)) clarity_score <- 0
  criterion_attainment_score <- pfa_harmonic_mean(c(recovery_score, salience_score, clarity_score))

  finite_primary <- primary[is.finite(primary)]
  finite_margin <- margin[is.finite(margin)]
  mean_primary <- if (length(finite_primary) > 0L) mean(finite_primary) else NA_real_
  min_primary <- if (length(finite_primary) > 0L) min(finite_primary) else NA_real_
  mean_margin <- if (length(finite_margin) > 0L) mean(finite_margin) else NA_real_
  primary_ge_min <- if (length(finite_primary) > 0L) mean(finite_primary >= min_loading) else NA_real_
  margin_ge_min <- if (length(finite_margin) > 0L) mean(finite_margin >= min_margin) else NA_real_

  # Continuous geometry score: absolute primary loading and positive loading
  # margin already live on interpretable bounded loading scales. Factor
  # presence is conjunctively qualified by chance-adjusted item-partition
  # agreement. Missing/ambiguous evidence uses the declared failure policy.
  continuous_salience_score <- if (length(finite_primary)) {
    mean(pmin(1, pmax(0, finite_primary)))
  } else 0
  continuous_clarity_score <- if (length(finite_margin)) {
    mean(pmin(1, pmax(0, finite_margin)))
  } else 0
  ari_quality <- suppressWarnings(as.numeric(partition_agreement$value))
  partition_quality_score <- if (is.finite(ari_quality)) {
    min(recovery_score, max(0, min(1, ari_quality)))
  } else 0
  unpenalized_score <- pfa_harmonic_mean(c(
    partition_quality_score, continuous_salience_score, continuous_clarity_score
  ))
  finite_abs_load <- as.numeric(abs_load[is.finite(abs_load)])
  max_abs_loading_observed <- if (length(finite_abs_load)) max(finite_abs_load) else NA_real_
  boundary_loading_count <- if (is.finite(max_abs_loading)) {
    sum(finite_abs_load > max_abs_loading)
  } else 0L
  boundary_loading_rate <- if (length(finite_abs_load)) {
    boundary_loading_count / length(finite_abs_load)
  } else NA_real_
  boundary_loading_penalty <- 1.0
  if (is.finite(max_abs_loading) && length(finite_abs_load) && boundary_loading_count > 0L) {
    excess <- finite_abs_load[finite_abs_load > max_abs_loading] - max_abs_loading
    scale <- max(1 - max_abs_loading, 0.05)
    boundary_loading_penalty <- max(
      0.05,
      exp(-2.0 * max(excess, na.rm = TRUE) / scale) *
        (1 - 0.50 * min(1, boundary_loading_rate))
    )
  }
  score <- unpenalized_score * boundary_loading_penalty
  factor_cor_max <- if (!is.null(pfa$phi) && is.matrix(pfa$phi) && nrow(pfa$phi) > 1L) {
    max(abs(pfa$phi[lower.tri(pfa$phi)]), na.rm = TRUE)
  } else NA_real_
  if (!is.finite(factor_cor_max)) factor_cor_max <- NA_real_
  residuals <- .semantica_pfa_residuals(cor_matrix, loadings, pfa$phi)
  ambiguous <- anyNA(dominant_component) || anyNA(dominant_labels) || isFALSE(alignment$unique)
  list(
    available = !ambiguous && is.finite(ari_quality),
    structure_disposition = .semantica_pfa_disposition(
      pfa, item_diagnostics, residuals, extraction, rotation, min_loading, min_margin
    ),
    rms_offdiag = residuals$rms_offdiag,
    min_uniqueness = min(residuals$uniquenesses),
    availability = if (ambiguous) "ambiguous" else if (is.finite(ari_quality)) "observed" else "unavailable",
    score = if (ambiguous) 0 else max(0, min(1, score)),
    recovery_score = max(0, min(1, recovery_score)),
    factor_presence_recovery = max(0, min(1, recovery_score)),
    factor_presence_role = "intended_factor_presence_only",
    partition_agreement_ari = partition_agreement$value,
    partition_agreement_reason = partition_agreement$reason,
    partition_agreement_role = "primary_chance_adjusted_partition_agreement_descriptor",
    salience_score = max(0, min(1, salience_score)),
    clarity_score = max(0, min(1, clarity_score)),
    salience_score_role = "threshold_attainment_descriptor",
    clarity_score_role = "threshold_attainment_descriptor",
    criterion_attainment_score = max(0, min(1, criterion_attainment_score)),
    continuous_salience_score = max(0, min(1, continuous_salience_score)),
    continuous_clarity_score = max(0, min(1, continuous_clarity_score)),
    partition_quality_score = max(0, min(1, partition_quality_score)),
    score_schema = "pfa-continuous-geometry-v3",
    score_role = "sample_free_structural_proxy_with_discrete_partition_agreement",
    mean_primary_loading = mean_primary,
    min_primary_loading = min_primary,
    mean_loading_margin = mean_margin,
    primary_ge_min = primary_ge_min,
    margin_ge_min = margin_ge_min,
    recovered_factors = recovered_factors,
    missing_factors = setdiff(factors, recovered_factors),
    merged_or_duplicate_labels = names(which(table(dominant_labels) > 1L)),
    dominant_labels = dominant_labels,
    factor_mapping = mapping,
    alignment = alignment,
    ambiguous_item_count = sum(is.na(dominant_component)),
    avg_abs_loading_by_factor = avg_abs,
    loadings = loadings,
    factor_correlations = pfa$phi,
    factor_cor_max = factor_cor_max,
    max_abs_loading_observed = max_abs_loading_observed,
    max_abs_loading_reference = max_abs_loading,
    boundary_loading_count = as.integer(boundary_loading_count),
    boundary_loading_rate = boundary_loading_rate,
    boundary_loading_penalty = boundary_loading_penalty,
    unpenalized_score = max(0, min(1, unpenalized_score)),
    sign_flips = sign_flips,
    sign_orientation = "intended_primary_mean_positive",
    item_diagnostics = item_diagnostics,
    extraction = pfa$extraction,
    requested_extraction = extraction,
    fit_warnings = pfa$fit_warnings,
    rotation = pfa$rotation %||% rotation,
    requested_rotation = pfa$requested_rotation %||% rotation,
    rotation_note = pfa$rotation_note,
    min_loading = min_loading,
    min_margin = min_margin,
    note = paste(
      "Sample-free PFA diagnostics: loadings are extracted from the semantic cosine/correlation proxy; no response-data N or global fit test is used.",
      if (ambiguous) "PFA evidence is ambiguous; apply the configured PFA failure policy instead of interpreting its numeric score alias.",
      "recovery_score/factor_presence_recovery measures intended factor presence, not item-level classification accuracy; partition_agreement_ari separately compares intended item partitions with dominant PFA components when defined.",
      "PFA axes are sign-indeterminate; reported axes are sign-anchored so each recovered intended factor has positive mean primary loadings.",
      pfa$rotation_note %||% ""
    )
  )
}

compute_pfa_unit_diagnostics <- function(embeddings, item_metadata,
                                         factors = NULL,
                                         id_col = "ID",
                                         factor_col = "Dimension",
                                         unit_col = "Facet",
                                         extraction = "ml",
                                         rotation = "promax",
                                         min_loading = 0.40,
                                         min_margin = NULL,
                                         max_abs_loading = Inf) {
  fail <- list(
    available = FALSE, score = 0, skipped = FALSE,
    unit_structure = "unknown",
    note = "Facet/unit-level PFA unavailable."
  )
  if (is.null(embeddings) || is.null(item_metadata) || !is.matrix(embeddings)) return(fail)
  if (!all(c(id_col, factor_col, unit_col) %in% names(item_metadata))) return(fail)
  ids <- as.character(item_metadata[[id_col]])
  common <- intersect(ids, rownames(embeddings))
  if (length(common) < 4L) return(fail)
  meta <- item_metadata[match(common, ids), , drop = FALSE]
  emb <- embeddings[common, , drop = FALSE]
  f_vals <- as.character(meta[[factor_col]])
  u_vals <- as.character(meta[[unit_col]])
  u_vals[is.na(u_vals) | !nzchar(u_vals)] <- f_vals[is.na(u_vals) | !nzchar(u_vals)]
  if (is.null(factors)) {
    factors <- unique(f_vals)
  } else {
    factors <- as.character(factors)
  }
  valid_model_rows <- f_vals %in% factors
  has_declared_units <- any(
    valid_model_rows &
      !is.na(u_vals) & nzchar(u_vals) &
      !is.na(f_vals) & nzchar(f_vals) &
      !identical(unit_col, factor_col) &
      u_vals != f_vals
  )
  if (!has_declared_units) {
    fail$skipped <- TRUE
    fail$unit_structure <- "none"
    fail$note <- paste(
      "Skipped because the item metadata do not define facets/units beyond",
      "the main theoretical factors."
    )
    return(fail)
  }
  unit_ids <- paste(f_vals, u_vals, sep = "::")
  units <- unique(unit_ids)
  unit_emb <- matrix(NA_real_, nrow = length(units), ncol = ncol(emb),
                     dimnames = list(units, colnames(emb)))
  unit_factor <- character(length(units))
  unit_label <- character(length(units))
  for (i in seq_along(units)) {
    idx <- which(unit_ids == units[i])
    unit_emb[i, ] <- colMeans(emb[idx, , drop = FALSE], na.rm = TRUE)
    unit_factor[i] <- f_vals[idx[1L]]
    unit_label[i] <- u_vals[idx[1L]]
  }
  norms <- sqrt(rowSums(unit_emb^2))
  ok <- is.finite(norms) & norms > .Machine$double.eps & unit_factor %in% factors
  unit_emb <- unit_emb[ok, , drop = FALSE]
  unit_factor <- unit_factor[ok]
  unit_label <- unit_label[ok]
  if (nrow(unit_emb) < length(factors) + 2L) {
    fail$unit_structure <- "detected_but_insufficient"
    fail$note <- "Facet/unit metadata detected, but too few facet/unit embeddings are available for factor extraction."
    return(fail)
  }
  units_by_factor <- table(unit_factor)
  if (length(units_by_factor) == 0L || all(units_by_factor <= 1L)) {
    fail$unit_structure <- "detected_but_single_unit_per_factor"
    fail$note <- paste(
      "Facet/unit metadata detected, but each factor has only one usable",
      "facet/unit; facet-level factor extraction is not identified."
    )
    return(fail)
  }
  unit_emb <- unit_emb / sqrt(rowSums(unit_emb^2))
  unit_cos <- tcrossprod(unit_emb)
  unit_cos <- (unit_cos + t(unit_cos)) / 2
  unit_cos[unit_cos > 1] <- 1
  unit_cos[unit_cos < -1] <- -1
  diag(unit_cos) <- 1
  fa <- stats::setNames(unit_factor, rownames(unit_cos))
  pfa <- compute_pfa_diagnostics(
    unit_cos, fa, factors,
    extraction = extraction, rotation = rotation,
    min_loading = min_loading, min_margin = min_margin,
    max_abs_loading = max_abs_loading
  )
  pfa$unit_metadata <- data.frame(
    unit_id = rownames(unit_cos),
    factor = unit_factor,
    unit = unit_label,
    stringsAsFactors = FALSE
  )
  pfa$unit_cosine_matrix <- unit_cos
  pfa$note <- paste(
    pfa$note %||% "",
    "Unit embeddings were computed by atomic averaging of item embeddings within facets/units."
  )
  pfa
}

pfa_diagnostics_to_dfi_params <- function(pfa_diagnostics, factor_assignment, factors,
                                          min_loading = 0.35, max_loading = 0.95,
                                          max_fcor = 0.90) {
  if (is.null(pfa_diagnostics) || !isTRUE(pfa_diagnostics$available) ||
      is.null(pfa_diagnostics$loadings) || is.null(pfa_diagnostics$factor_mapping)) {
    return(NULL)
  }
  loadings <- as.matrix(pfa_diagnostics$loadings)
  mapping <- pfa_diagnostics$factor_mapping
  factors <- as.character(factors)
  fitted_loadings <- lapply(setNames(factors, factors), function(f) {
    f_items <- intersect(names(factor_assignment[factor_assignment == f]), rownames(loadings))
    col_idx <- if (f %in% names(mapping)) suppressWarnings(as.integer(mapping[[f]])) else NA_integer_
    if (length(f_items) == 0L || !is.finite(col_idx) || col_idx < 1L || col_idx > ncol(loadings)) {
      return(numeric(0))
    }
    vals <- abs(loadings[f_items, col_idx, drop = TRUE])
    vals <- pmin(pmax(vals, min_loading), max_loading)
    as.numeric(vals)
  })
  phi <- pfa_diagnostics$factor_correlations
  fitted_factor_cors <- NULL
  idx <- suppressWarnings(as.integer(mapping[factors]))
  if (!is.null(phi) && is.matrix(phi) && length(idx) == length(factors) &&
      all(is.finite(idx)) && all(idx >= 1L) && all(idx <= nrow(phi))) {
    fitted_factor_cors <- phi[idx, idx, drop = FALSE]
    fitted_factor_cors <- as.matrix(fitted_factor_cors)
    rownames(fitted_factor_cors) <- colnames(fitted_factor_cors) <- factors
    fitted_factor_cors[!is.finite(fitted_factor_cors)] <- 0
    diag(fitted_factor_cors) <- 1
    ut <- upper.tri(fitted_factor_cors)
    fitted_factor_cors[ut] <- pmin(pmax(fitted_factor_cors[ut], -(max_fcor - 0.01)), max_fcor - 0.01)
    fitted_factor_cors[lower.tri(fitted_factor_cors)] <- t(fitted_factor_cors)[lower.tri(fitted_factor_cors)]
    diag(fitted_factor_cors) <- 1
  }
  if (all(vapply(fitted_loadings, length, integer(1L)) == 0L)) return(NULL)
  list(
    fitted_loadings = fitted_loadings,
    fitted_factor_cors = fitted_factor_cors,
    pfa_diagnostics = pfa_diagnostics,
    loading_source = "PFA-informed",
    note = "DFI fallback population uses sample-free PFA loadings and factor correlations from the semantic cosine proxy."
  )
}

build_pfa_population_correlation <- function(pfa_diagnostics, factor_assignment, factors,
                                             min_uniqueness = 0.10,
                                             max_abs_loading = 0.90,
                                             max_factor_cor = 0.90) {
  if (is.null(pfa_diagnostics) || !isTRUE(pfa_diagnostics$available) ||
      is.null(pfa_diagnostics$loadings) || is.null(pfa_diagnostics$factor_mapping)) {
    return(NULL)
  }
  factors <- as.character(factors)
  loadings_raw <- as.matrix(pfa_diagnostics$loadings)
  mapping <- suppressWarnings(as.integer(pfa_diagnostics$factor_mapping[factors]))
  if (any(!is.finite(mapping)) || any(mapping < 1L) || any(mapping > ncol(loadings_raw))) return(NULL)
  lambda <- loadings_raw[, mapping, drop = FALSE]
  colnames(lambda) <- factors
  lambda[!is.finite(lambda)] <- 0
  lambda <- pmin(pmax(lambda, -max_abs_loading), max_abs_loading)
  phi <- pfa_diagnostics$factor_correlations
  if (!is.null(phi) && is.matrix(phi) && nrow(phi) >= max(mapping)) {
    phi <- phi[mapping, mapping, drop = FALSE]
  } else {
    phi <- diag(length(factors))
  }
  phi <- as.matrix(phi)
  phi[!is.finite(phi)] <- 0
  diag(phi) <- 1
  if (nrow(phi) > 1L) {
    ut <- upper.tri(phi)
    phi[ut] <- pmin(pmax(phi[ut], -(max_factor_cor - 0.01)), max_factor_cor - 0.01)
    phi[lower.tri(phi)] <- t(phi)[lower.tri(phi)]
  }
  diag(phi) <- 1
  common <- intersect(rownames(lambda), names(factor_assignment))
  lambda <- lambda[common, , drop = FALSE]
  if (nrow(lambda) < length(factors) + 2L) return(NULL)
  sigma_common <- lambda %*% phi %*% t(lambda)
  communality <- diag(sigma_common)
  over <- is.finite(communality) & communality > (1 - min_uniqueness)
  if (any(over)) {
    scale_fac <- sqrt((1 - min_uniqueness) / pmax(communality[over], .Machine$double.eps))
    lambda[over, ] <- lambda[over, , drop = FALSE] * scale_fac
    sigma_common <- lambda %*% phi %*% t(lambda)
    communality <- diag(sigma_common)
  }
  theta <- pmax(min_uniqueness, 1 - communality)
  sigma <- sigma_common
  diag(sigma) <- diag(sigma) + theta
  d <- sqrt(pmax(diag(sigma), .Machine$double.eps))
  cor_mat <- sigma / tcrossprod(d)
  cor_mat <- (cor_mat + t(cor_mat)) / 2
  diag(cor_mat) <- 1
  rownames(cor_mat) <- colnames(cor_mat) <- rownames(lambda)
  list(cor = stabilize_correlation_matrix(cor_mat), lambda = lambda, phi = phi)
}

estimate_recommended_validation_n <- function(pfa_diagnostics, factor_assignment, factors,
                                              syntax, rotation = "geomin",
                                              rotation_args = list(geomin.epsilon = 0.50),
                                              estimator = "ML",
                                              n_grid = NULL, reps = 20L,
                                              convergence_target = 0.90,
                                              max_heywood_rate = 0.05,
                                              min_recovery = 0.90,
                                              max_primary_error = 0.10,
                                              min_dominance_recovery = NULL,
                                              max_crossloading_error = NULL,
                                              max_factor_cor_error = NULL,
                                              max_n = 2000L,
                                              iter_max = 300L,
                                              seed = NULL,
                                              verbose = FALSE,
                                              progress = verbose,
                                              cluster = NULL,
                                              on_parallel_error = NULL,
                                              adaptive = FALSE,
                                              adaptive_min_reps = NULL,
                                              adaptive_batch_reps = 10L) {
  fail <- list(
    available = FALSE,
    recommended_n = NA_integer_,
    note = "Recommended validation N unavailable.",
    grid_results = NULL
  )
  pop <- build_pfa_population_correlation(pfa_diagnostics, factor_assignment, factors)
  if (is.null(pop)) {
    fail$note <- "PFA population correlation could not be constructed."
    return(fail)
  }
  p <- nrow(pop$cor)
  max_n <- max(p + 10L, as.integer(max_n))
  if (is.null(n_grid)) {
    n_grid <- unique(as.integer(round(c(
      max(150L, 10L * p),
      15L * p,
      20L * p,
      30L * p,
      40L * p,
      60L * p,
      max_n
    ))))
  }
  n_grid <- sort(unique(as.integer(n_grid[is.finite(n_grid) & n_grid > p + 5L & n_grid <= max_n])))
  if (length(n_grid) == 0L) {
    fail$note <- "Validation-N search grid is empty."
    return(fail)
  }
  reps <- max(5L, as.integer(reps))
  iter_max <- max(100L, as.integer(iter_max))
  adaptive <- isTRUE(adaptive)
  adaptive_min_reps <- suppressWarnings(as.integer(adaptive_min_reps[1L]))
  if (length(adaptive_min_reps) == 0L || !is.finite(adaptive_min_reps) || adaptive_min_reps < 1L) {
    adaptive_min_reps <- min(reps, max(5L, ceiling(reps / 2L)))
  }
  adaptive_min_reps <- min(reps, adaptive_min_reps)
  adaptive_batch_reps <- suppressWarnings(as.integer(adaptive_batch_reps[1L]))
  if (length(adaptive_batch_reps) == 0L || !is.finite(adaptive_batch_reps) || adaptive_batch_reps < 1L) adaptive_batch_reps <- 10L
  if (!is.null(seed)) {
    had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    old_seed <- if (had_seed) get(".Random.seed", envir = .GlobalEnv, inherits = FALSE) else NULL
    on.exit({
      if (had_seed) {
        assign(".Random.seed", old_seed, envir = .GlobalEnv)
      } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
        rm(".Random.seed", envir = .GlobalEnv)
      }
    }, add = TRUE)
    set.seed(seed)
  }
  task_seed_matrix <- matrix(
    sample.int(.Machine$integer.max, length(n_grid) * reps),
    nrow = length(n_grid),
    ncol = reps
  )
  factors <- as.character(factors)
  target_primary <- abs(pop$lambda[, factors, drop = FALSE])
  target_primary_vec <- vapply(rownames(target_primary), function(it) {
    f <- as.character(factor_assignment[[it]])
    if (!f %in% colnames(target_primary)) return(NA_real_)
    target_primary[it, f]
  }, numeric(1L))
  target_lambda <- abs(pop$lambda[, factors, drop = FALSE])
  optional_upper_pass <- function(value, threshold) {
    if (is.null(threshold)) return(TRUE)
    is.finite(value) && value <= as.numeric(threshold[1L])
  }
  optional_lower_pass <- function(value, threshold) {
    if (is.null(threshold)) return(TRUE)
    is.finite(value) && value >= as.numeric(threshold[1L])
  }

  validation_rep <- function(task) {
    n_obs <- as.integer(task$n_obs)
    task_seed <- as.integer(task$seed)
    .semantica_with_task_seed(task_seed, {
      s <- tryCatch(
        stats::rWishart(1L, df = n_obs - 1L, Sigma = pop$cor)[, , 1L] / (n_obs - 1L),
        error = function(e) NULL
      )
      if (is.null(s)) {
        return(list(
          converged = 0, heywood = NA_real_, recovery = NA_real_,
          primary_err = NA_real_, cross_err = NA_real_,
          factor_cor_err = NA_real_, seed = task_seed
        ))
      }
      d <- sqrt(pmax(diag(s), .Machine$double.eps))
      sample_cor <- s / tcrossprod(d)
      rownames(sample_cor) <- colnames(sample_cor) <- rownames(pop$cor)
      sample_cor <- stabilize_correlation_matrix(sample_cor)
      fit <- run_esem_on_matrix(
        syntax, sample_cor, n_obs = n_obs, estimator = estimator,
        rotation = rotation, rotation_args = rotation_args,
        iter_max = iter_max, fallback = FALSE,
        sample_cov_rescale = TRUE
      )
      converged <- !is.null(fit) && isTRUE(lavaan::lavInspect(fit, "converged"))
      if (!converged) {
        return(list(
          converged = 0, heywood = NA_real_, recovery = NA_real_,
          primary_err = NA_real_, cross_err = NA_real_,
          factor_cor_err = NA_real_, seed = task_seed
        ))
      }
      prop <- diagnose_esem_solution_propriety(fit)
      heywood <- as.numeric(isTRUE(prop$improper))
      aligned_hat <- tryCatch(
        extract_aligned_esem_solution(
          fit,
          factor_assignment = factor_assignment,
          factors = factors,
          standardized = TRUE
        ),
        error = function(e) NULL
      )
      if (is.null(aligned_hat) || is.null(aligned_hat$lambda)) {
        return(list(
          converged = 1, heywood = heywood, recovery = NA_real_,
          primary_err = NA_real_, cross_err = NA_real_,
          factor_cor_err = NA_real_, seed = task_seed
        ))
      }
      lambda_hat <- aligned_hat$lambda
      item_names <- intersect(rownames(lambda_hat), names(factor_assignment))
      factor_cols <- stats::setNames(seq_along(factors), factors)
      if (anyNA(factor_cols) || length(item_names) == 0L) {
        return(list(
          converged = 1, heywood = heywood, recovery = NA_real_,
          primary_err = NA_real_, cross_err = NA_real_,
          factor_cor_err = NA_real_, seed = task_seed
        ))
      }
      correct <- vapply(item_names, function(it) {
        intended <- as.character(factor_assignment[[it]])
        if (!intended %in% names(factor_cols)) return(FALSE)
        intended_col <- factor_cols[[intended]]
        vals <- abs(lambda_hat[it, factor_cols, drop = TRUE])
        names(vals) <- factors
        intended %in% names(vals) && which.max(vals) == match(intended, names(vals)) &&
          is.finite(intended_col)
      }, logical(1L))
      recovery <- mean(correct, na.rm = TRUE)
      fitted_primary <- vapply(item_names, function(it) {
        intended <- as.character(factor_assignment[[it]])
        if (!intended %in% names(factor_cols)) return(NA_real_)
        intended_col <- factor_cols[[intended]]
        if (!is.finite(intended_col)) return(NA_real_)
        abs(lambda_hat[it, intended_col])
      }, numeric(1L))
      primary_err <- stats::median(abs(fitted_primary - target_primary_vec[item_names]), na.rm = TRUE)
      target_items <- intersect(item_names, rownames(target_lambda))
      cross_err <- NA_real_
      if (length(target_items) > 0L) {
        fitted_abs <- abs(lambda_hat[target_items, factor_cols, drop = FALSE])
        colnames(fitted_abs) <- factors
        target_abs <- target_lambda[target_items, factors, drop = FALSE]
        cross_delta <- numeric(0L)
        for (it in target_items) {
          intended <- as.character(factor_assignment[[it]])
          other <- setdiff(factors, intended)
          if (length(other) > 0L) {
            cross_delta <- c(cross_delta, abs(fitted_abs[it, other, drop = TRUE] - target_abs[it, other, drop = TRUE]))
          }
        }
        cross_delta <- cross_delta[is.finite(cross_delta)]
        if (length(cross_delta) > 0L) cross_err <- stats::median(cross_delta)
      }
      factor_cor_err <- NA_real_
      psi_hat <- aligned_hat$psi
      if (!is.null(psi_hat) && is.matrix(psi_hat) && !is.null(pop$phi) && is.matrix(pop$phi)) {
        if (!is.null(rownames(psi_hat)) && all(factors %in% rownames(psi_hat))) {
          psi_hat <- psi_hat[factors, factors, drop = FALSE]
        }
        if (nrow(psi_hat) == length(factors) && nrow(pop$phi) == length(factors)) {
          d_psi <- sqrt(pmax(diag(psi_hat), .Machine$double.eps))
          psi_cor <- psi_hat / tcrossprod(d_psi)
          diag(psi_cor) <- 1
          phi_target <- pop$phi
          if (!is.null(rownames(phi_target)) && !is.null(colnames(phi_target)) &&
              all(factors %in% rownames(phi_target)) &&
              all(factors %in% colnames(phi_target))) {
            phi_target <- phi_target[factors, factors, drop = FALSE]
          }
          cor_delta <- abs(abs(psi_cor[lower.tri(psi_cor)]) - abs(phi_target[lower.tri(phi_target)]))
          cor_delta <- cor_delta[is.finite(cor_delta)]
          if (length(cor_delta) > 0L) factor_cor_err <- stats::median(cor_delta)
        }
      }
      list(
        converged = 1, heywood = heywood, recovery = recovery,
        primary_err = primary_err, cross_err = cross_err,
        factor_cor_err = factor_cor_err, seed = task_seed
      )
    })
  }

  summarize_validation_reps <- function(results, n_obs, requested_reps, stop_reason = NA_character_) {
    conv <- vapply(results, function(x) as.numeric(x$converged %||% NA_real_), numeric(1L))
    heywood <- vapply(results, function(x) as.numeric(x$heywood %||% NA_real_), numeric(1L))
    recovery <- vapply(results, function(x) as.numeric(x$recovery %||% NA_real_), numeric(1L))
    primary_err <- vapply(results, function(x) as.numeric(x$primary_err %||% NA_real_), numeric(1L))
    cross_err <- vapply(results, function(x) as.numeric(x$cross_err %||% NA_real_), numeric(1L))
    factor_cor_err <- vapply(results, function(x) as.numeric(x$factor_cor_err %||% NA_real_), numeric(1L))
    conv_rate <- mean(conv, na.rm = TRUE)
    hey_rate <- mean(heywood[conv == 1], na.rm = TRUE)
    rec_mean <- mean(recovery[conv == 1 & heywood == 0], na.rm = TRUE)
    err_med <- stats::median(primary_err[conv == 1 & heywood == 0], na.rm = TRUE)
    cross_med <- stats::median(cross_err[conv == 1 & heywood == 0], na.rm = TRUE)
    fcor_med <- stats::median(factor_cor_err[conv == 1 & heywood == 0], na.rm = TRUE)
    if (!is.finite(conv_rate)) conv_rate <- 0
    if (!is.finite(hey_rate)) hey_rate <- 1
    if (!is.finite(rec_mean)) rec_mean <- 0
    if (!is.finite(err_med)) err_med <- Inf
    if (!is.finite(cross_med)) cross_med <- NA_real_
    if (!is.finite(fcor_med)) fcor_med <- NA_real_
    data.frame(
      n = n_obs,
      reps = requested_reps,
      completed_reps = length(results),
      convergence_rate = conv_rate,
      heywood_rate = hey_rate,
      loading_recovery = rec_mean,
      dominance_recovery = rec_mean,
      median_primary_loading_error = err_med,
      median_cross_loading_error = cross_med,
      median_factor_correlation_error = fcor_med,
      pass = conv_rate >= convergence_target &&
        hey_rate <= max_heywood_rate &&
        rec_mean >= min_recovery &&
        err_med <= max_primary_error &&
        optional_lower_pass(rec_mean, min_dominance_recovery) &&
        optional_upper_pass(cross_med, max_crossloading_error) &&
        optional_upper_pass(fcor_med, max_factor_cor_error),
      adaptive_stop_reason = as.character(stop_reason %||% NA_character_),
      stringsAsFactors = FALSE
    )
  }

  adaptive_futility_reason <- function(results, remaining) {
    if (!length(results)) return(NA_character_)
    remaining <- max(0L, as.integer(remaining))
    conv <- vapply(results, function(x) as.numeric(x$converged %||% NA_real_), numeric(1L))
    heywood <- vapply(results, function(x) as.numeric(x$heywood %||% NA_real_), numeric(1L))
    recovery <- vapply(results, function(x) as.numeric(x$recovery %||% NA_real_), numeric(1L))
    primary_err <- vapply(results, function(x) as.numeric(x$primary_err %||% NA_real_), numeric(1L))
    cross_err <- vapply(results, function(x) as.numeric(x$cross_err %||% NA_real_), numeric(1L))
    factor_cor_err <- vapply(results, function(x) as.numeric(x$factor_cor_err %||% NA_real_), numeric(1L))

    conv_success <- sum(conv == 1, na.rm = TRUE)
    max_possible_conv <- (conv_success + remaining) / reps
    if (is.finite(max_possible_conv) && max_possible_conv < convergence_target) {
      return("convergence_target_unreachable")
    }

    converged_known <- sum(conv == 1, na.rm = TRUE)
    heywood_bad <- sum(conv == 1 & heywood == 1, na.rm = TRUE)
    min_possible_heywood <- if ((converged_known + remaining) > 0L) {
      heywood_bad / (converged_known + remaining)
    } else {
      0
    }
    if (is.finite(min_possible_heywood) && min_possible_heywood > max_heywood_rate) {
      return("heywood_rate_unreachable")
    }

    best_possible_mean <- function(values, threshold) {
      threshold <- suppressWarnings(as.numeric(threshold[1L]))
      if (!is.finite(threshold)) return(TRUE)
      values <- values[is.finite(values)]
      total_possible <- length(values) + remaining
      if (total_possible <= 0L) return(TRUE)
      (sum(values) + remaining) / total_possible >= threshold
    }
    recovery_threshold <- min_recovery
    if (!is.null(min_dominance_recovery)) {
      dom_threshold <- suppressWarnings(as.numeric(min_dominance_recovery[1L]))
      if (is.finite(dom_threshold)) recovery_threshold <- max(recovery_threshold, dom_threshold)
    }
    clean <- conv == 1 & heywood == 0
    if (!best_possible_mean(recovery[clean], recovery_threshold)) {
      return("loading_recovery_unreachable")
    }

    best_possible_median_upper <- function(values, threshold) {
      if (is.null(threshold)) return(TRUE)
      threshold <- suppressWarnings(as.numeric(threshold[1L]))
      if (!is.finite(threshold)) return(TRUE)
      values <- values[is.finite(values)]
      total_possible <- length(values) + remaining
      if (total_possible <= 0L) return(TRUE)
      sum(values > threshold, na.rm = TRUE) <= floor(total_possible / 2)
    }
    if (!best_possible_median_upper(primary_err[clean], max_primary_error)) {
      return("primary_loading_error_unreachable")
    }
    if (!best_possible_median_upper(cross_err[clean], max_crossloading_error)) {
      return("cross_loading_error_unreachable")
    }
    if (!best_possible_median_upper(factor_cor_err[clean], max_factor_cor_error)) {
      return("factor_correlation_error_unreachable")
    }

    NA_character_
  }

  run_validation_tasks <- function(tasks, label) {
    if (!is.null(cluster) && length(tasks) > 1L) {
      .semantica_progress_par_lapply(
        cluster, tasks, validation_rep, progress = progress, label = label,
        serial_fun = validation_rep,
        on_parallel_error = on_parallel_error
      )
    } else {
      .semantica_progress_lapply(tasks, validation_rep, progress = progress, label = label)
    }
  }

  grid_rows <- vector("list", length(n_grid))
  for (g in seq_along(n_grid)) {
    n_obs <- n_grid[g]
    tasks <- lapply(seq_len(reps), function(r) {
      list(n_obs = n_obs, rep = r, seed = task_seed_matrix[g, r])
    })
    results <- list()
    stop_reason <- NA_character_
    if (adaptive) {
      next_end <- adaptive_min_reps
      repeat {
        start <- length(results) + 1L
        end <- min(reps, next_end)
        if (start <= end) {
          batch <- run_validation_tasks(
            tasks[start:end],
            sprintf("[VALIDATION N] Monte Carlo ESEM refits at candidate N=%d (%d-%d/%d)",
                    n_obs, start, end, reps)
          )
          results <- c(results, batch)
        }
        remaining <- reps - length(results)
        reason <- if (length(results) >= adaptive_min_reps) {
          adaptive_futility_reason(results, remaining)
        } else {
          NA_character_
        }
        if (!is.na(reason) && nzchar(reason)) {
          stop_reason <- reason
          break
        }
        if (length(results) >= reps) break
        next_end <- min(reps, length(results) + adaptive_batch_reps)
      }
    } else {
      results <- run_validation_tasks(
        tasks,
        sprintf("[VALIDATION N] Monte Carlo ESEM refits at candidate N=%d", n_obs)
      )
    }
    grid_rows[[g]] <- summarize_validation_reps(results, n_obs, reps, stop_reason)
    if (verbose) {
      cat(sprintf("  Validation-N grid N=%d | conv=%.2f heywood=%.2f dominance=%.2f primary err=%.3f cross err=%s factor-cor err=%s\n",
                  n_obs,
                  grid_rows[[g]]$convergence_rate,
                  grid_rows[[g]]$heywood_rate,
                  grid_rows[[g]]$dominance_recovery,
                  grid_rows[[g]]$median_primary_loading_error,
                  if (is.finite(grid_rows[[g]]$median_cross_loading_error)) sprintf("%.3f", grid_rows[[g]]$median_cross_loading_error) else "NA",
                  if (is.finite(grid_rows[[g]]$median_factor_correlation_error)) sprintf("%.3f", grid_rows[[g]]$median_factor_correlation_error) else "NA"))
    }
    if (isTRUE(grid_rows[[g]]$pass)) break
  }
  grid_df <- do.call(rbind, grid_rows[!vapply(grid_rows, is.null, logical(1L))])
  pass_idx <- which(grid_df$pass)
  rec_n <- if (length(pass_idx) > 0L) grid_df$n[pass_idx[1L]] else NA_integer_
  list(
    available = TRUE,
    recommended_n = as.integer(rec_n),
    population_method = "PFA-derived population correlation plus Wishart Monte Carlo ESEM refits",
    criteria = list(
      convergence_target = convergence_target,
      max_heywood_rate = max_heywood_rate,
      min_loading_recovery = min_recovery,
      max_primary_loading_error = max_primary_error,
      min_dominance_recovery = min_dominance_recovery,
      max_cross_loading_error = max_crossloading_error,
      max_factor_correlation_error = max_factor_cor_error
    ),
    grid_results = grid_df,
    reps = reps,
    completed_reps = sum(grid_df$completed_reps, na.rm = TRUE),
    telemetry = list(
      parallel_workers = if (!is.null(cluster)) max(1L, length(cluster)) else 1L,
      adaptive = list(
        enabled = adaptive,
        min_reps = adaptive_min_reps,
        batch_reps = adaptive_batch_reps,
        stopped_early = any(grid_df$completed_reps < grid_df$reps, na.rm = TRUE),
        stop_reasons = unique(stats::na.omit(grid_df$adaptive_stop_reason))
      ),
      task_seeds = as.vector(task_seed_matrix[seq_len(nrow(grid_df)), , drop = FALSE])
    ),
    note = if (is.na(rec_n)) {
      "No candidate N met all Monte Carlo criteria within the searched grid."
    } else {
      "Recommended validation N is a response-data planning diagnostic, not the semantic-proxy reference fit N."
    }
  )
}

run_esem_on_matrix <- function(syntax, cor_matrix, n_obs = 300, estimator = "ML",
                               rotation = "geomin", rotation_args = list(geomin.epsilon = 0.50),
                               iter_max = 2000L, fallback = TRUE,
                               sample_cov_rescale = FALSE,
                               return_diagnostics = FALSE, verbose = FALSE,
                               bounds = "none", progress = NULL) {
  bounds <- match.arg(bounds, c("none", "pos.var"))
  log_finished <- if (is.null(progress$directory)) function(...) invisible(NULL) else
    .semantica_esem_progress(progress, list(rotation = rotation, iter_max = iter_max, fallback = fallback, bounds = bounds))
  last_rejection_assessment <- NULL
  rejected_attempts <- list()
  solver_records <- list()

  make_rejection_assessment <- function(reason, attempt = NA_integer_, fit = NULL) {
    assessment <- if (is.null(fit)) {
      assess_esem_admissibility(
        converged = FALSE, post_check = NA,
        lambda = NULL, theta = NULL, psi = NULL
      )
    } else {
      is_admissible_esem_fit(fit, return_assessment = TRUE)
    }
    reason <- as.character(reason %||% "esem_fit_rejected")
    assessment$reasons <- unique(c(assessment$reasons, reason))
    assessment$details$attempt <- suppressWarnings(as.integer(attempt[1L]))
    assessment$details$fit_error <- reason
    assessment
  }

  record_rejection <- function(assessment) {
    last_rejection_assessment <<- assessment
    rejected_attempts[[length(rejected_attempts) + 1L]] <<- list(
      attempt = assessment$details$attempt %||% NA_integer_,
      converged = assessment$details$converged %||% NA,
      reasons = assessment$reasons
    )
    invisible(NULL)
  }

  finish <- function(fit, solver_attempts_started) {
    result <- list(
      fit = fit,
      bounds = bounds,
      status = .semantica_solver_state(fit, solver_records, rejected_attempts),
      solver_attempts_started = as.integer(solver_attempts_started),
      accepted_attempt = if (is.null(fit)) {
        NA_integer_
      } else {
        as.integer(attr(fit, "semantica_fit_attempt") %||% NA_integer_)
      },
      rejection_assessment = if (is.null(fit)) last_rejection_assessment else NULL,
      rejected_attempts = rejected_attempts,
      solver_records = solver_records
    )
    log_finished(result)
    if (isTRUE(return_diagnostics)) result else fit
  }
  name_map <- attr(syntax, "semantica_lavaan_name_map", exact = TRUE)
  if (!is.matrix(cor_matrix)) cor_matrix <- as.matrix(cor_matrix)
  if (!is.null(name_map) && !is.null(rownames(cor_matrix)) && !is.null(colnames(cor_matrix))) {
    row_hit <- match(rownames(cor_matrix), names(name_map$item_to_internal))
    col_hit <- match(colnames(cor_matrix), names(name_map$item_to_internal))
    if (all(!is.na(row_hit)) && all(!is.na(col_hit))) {
      rownames(cor_matrix) <- unname(name_map$item_to_internal[row_hit])
      colnames(cor_matrix) <- unname(name_map$item_to_internal[col_hit])
    }
  }
  if (any(!is.finite(cor_matrix))) {
    record_rejection(make_rejection_assessment("nonfinite_correlation_matrix", 0L))
    return(finish(NULL, 0L))
  }
  if (min(eigen(cor_matrix, symmetric = TRUE, only.values = TRUE)$values) < 1e-10) {
    record_rejection(make_rejection_assessment("correlation_matrix_not_positive_definite", 0L))
    return(finish(NULL, 0L))
  }

  iter_max <- max(100L, as.integer(iter_max))
  sample_cov_rescale <- isTRUE(sample_cov_rescale)
  lavaan_se <- .semantica_fast_lavaan_se(estimator)
  tag_attempt <- function(fit, attempt, assessment = NULL) {
    attr(fit, "semantica_fit_attempt") <- as.integer(attempt)
    attr(fit, "semantica_esem_bounds") <- bounds
    if (!is.null(name_map)) attr(fit, "semantica_lavaan_name_map") <- name_map
    attr(fit, "semantica_admissibility") <- assessment %||%
      is_admissible_esem_fit(fit, return_assessment = TRUE)
    fit
  }
  fit_attempt <- function(...) {
    fit_args <- list(...)
    # lavaan only enforces variance bounds with NLMINB, including rescues.
    if (bounds != "none") { fit_args$bounds <- bounds; fit_args$optim.method <- "nlminb" }
    if (!is.null(lavaan_se) && is.null(fit_args$se)) fit_args$se <- lavaan_se
    attempt <- length(solver_records) + 1L
    if (isTRUE(verbose)) cat(sprintf(
      "  [ESEM] Solver attempt %d: %s, rotation %s, model limit %d iterations.\n",
      attempt, fit_args$optim.method %||% "default", fit_args$rotation, iter_max
    ))
    started <- proc.time()[["elapsed"]]
    out <- .semantica_try_lavaan(fit_args)
    solver_records[[attempt]] <<- list(attempt = attempt,
      rotation = fit_args$rotation, optimizer = fit_args$optim.method %||% "default", bounds = bounds,
      parser = out$parser %||% NA_character_,
      elapsed_seconds = proc.time()[["elapsed"]] - started,
      failure_reason = out$failure_reason, error = out$error, warnings = out$warnings,
      warning_calls = out$warning_calls)
    out
  }
  accept_attempt <- function(fit, attempt, fit_error = NULL, fit_warnings = character(0)) {
    warning_msg <- if (length(fit_warnings) > 0L) {
      paste(unique(fit_warnings), collapse = " | ")
    } else {
      NULL
    }
    if (is.null(fit)) {
      assessment <- make_rejection_assessment(
        fit_error %||% warning_msg %||% "lavaan_fit_failed", attempt
      )
      if (!is.null(solver_records[[attempt]]$failure_reason)) {
        assessment$reasons <- unique(c(assessment$reasons, solver_records[[attempt]]$failure_reason))
      }
      record_rejection(assessment)
      solver_records[[attempt]]$admissible <<- FALSE
      solver_records[[attempt]]$reasons <<- assessment$reasons
      if (isTRUE(verbose)) cat(sprintf("  [ESEM] Attempt %d rejected after %.2fs: %s.\n",
        attempt, solver_records[[attempt]]$elapsed_seconds,
        solver_records[[attempt]]$failure_reason %||% "lavaan_fit_failed"))
      return(NULL)
    }
    if (!is.null(name_map)) attr(fit, "semantica_lavaan_name_map") <- name_map
    converged <- tryCatch(isTRUE(lavaan::lavInspect(fit, "converged")), error = function(e) FALSE)
    assessment <- is_admissible_esem_fit(fit, return_assessment = TRUE)
    assessment$details$attempt <- suppressWarnings(as.integer(attempt[1L]))
    if (!is.null(fit_error)) assessment$details$fit_error <- fit_error
    if (!is.null(warning_msg)) assessment$details$fit_warning <- warning_msg
    solver_records[[attempt]]$admissible <<- isTRUE(converged) && isTRUE(assessment$admissible)
    solver_records[[attempt]]$reasons <<- assessment$reasons
    if (!converged || !isTRUE(assessment$admissible)) {
      record_rejection(assessment)
      if (isTRUE(verbose)) cat(sprintf("  [ESEM] Attempt %d rejected after %.2fs: %s.\n",
        attempt, solver_records[[attempt]]$elapsed_seconds, paste(assessment$reasons, collapse = ", ")))
      return(NULL)
    }
    if (isTRUE(verbose)) cat(sprintf("  [ESEM] Attempt %d accepted after %.2fs.\n",
      attempt, solver_records[[attempt]]$elapsed_seconds))
    tag_attempt(fit, attempt, assessment)
  }
  attempt1 <- fit_attempt(model = syntax, sample.cov = cor_matrix, sample.nobs = n_obs, estimator = estimator, rotation = rotation, rotation.args = rotation_args, sample.cov.rescale = sample_cov_rescale, warn = FALSE, check.post = TRUE, control = list(iter.max = iter_max))
  accepted <- accept_attempt(attempt1$fit, 1L, attempt1$error, attempt1$warnings)
  if (!is.null(accepted)) return(finish(accepted, 1L))
  if (!isTRUE(fallback)) return(finish(NULL, 1L))

  attempt2 <- fit_attempt(model = syntax, sample.cov = cor_matrix, sample.nobs = n_obs, estimator = estimator, rotation = rotation, rotation.args = rotation_args, sample.cov.rescale = sample_cov_rescale, warn = FALSE, check.post = FALSE, check.start = FALSE, optim.method = "BFGS", control = list(iter.max = iter_max))
  accepted <- accept_attempt(attempt2$fit, 2L, attempt2$error, attempt2$warnings)
  if (!is.null(accepted)) return(finish(accepted, 2L))

  # A requested no-rotation, target, or partial-target solution must not
  # silently change its scientific rotation definition during numerical
  # fallback. Only geomin/oblimin are interchangeable numerical rescue paths.
  if (!rotation %in% c("geomin", "oblimin")) return(finish(NULL, 2L))
  alt_rotation <- if (rotation == "geomin") "oblimin" else "geomin"
  attempt3 <- fit_attempt(model = syntax, sample.cov = cor_matrix, sample.nobs = n_obs, estimator = estimator, rotation = alt_rotation, sample.cov.rescale = sample_cov_rescale, warn = FALSE, check.post = FALSE, control = list(iter.max = iter_max))
  accepted <- accept_attempt(attempt3$fit, 3L, attempt3$error, attempt3$warnings)
  if (!is.null(accepted)) return(finish(accepted, 3L))
  finish(NULL, 3L)
}

.semantica_attach_esem_rejection <- function(fit_result, esem_run) {
  fit_result$solver_status <- esem_run$status
  fit_result$solver_records <- esem_run$solver_records
  assessment <- esem_run$rejection_assessment
  if (is.null(assessment)) return(fit_result)
  fit_result$admissibility <- assessment
  fit_result$converged <- isTRUE(assessment$details$converged)
  fit_result$admissible <- FALSE
  fit_result
}

run_esem_on_response_data <- function(syntax, data, selected_items,
                                      estimator = "ML",
                                      rotation = "geomin",
                                      rotation_args = list(geomin.epsilon = 0.50),
                                      ordered = NULL,
                                      iter_max = 2000L,
                                      fallback = TRUE) {
  if (is.null(data) || is.null(selected_items)) return(NULL)
  data <- as.data.frame(data)
  selected_items <- as.character(selected_items)
  if (!all(selected_items %in% names(data))) return(NULL)
  dat <- data[, selected_items, drop = FALSE]
  ordered <- .semantica_normalize_ordered_items(ordered, selected_items, dat)
  name_map <- attr(syntax, "semantica_lavaan_name_map", exact = TRUE)
  if (!is.null(name_map)) {
    mapped <- unname(name_map$item_to_internal[selected_items])
    if (length(mapped) == length(selected_items) && !anyNA(mapped)) names(dat) <- mapped
  }
  iter_max <- max(100L, as.integer(iter_max))
  if (!is.null(name_map) && !is.null(ordered)) {
    mapped_ordered <- unname(name_map$item_to_internal[ordered])
    if (!anyNA(mapped_ordered)) ordered <- mapped_ordered
  }
  estimator <- .semantica_response_estimator(estimator, ordered_items = ordered)
  lavaan_se <- .semantica_fast_lavaan_se(estimator)

  fit_args <- list(
    model = syntax, data = dat, estimator = estimator,
    rotation = rotation, rotation.args = rotation_args,
    warn = FALSE, check.post = TRUE,
    control = list(iter.max = iter_max)
  )
  if (!is.null(lavaan_se)) fit_args$se <- lavaan_se
  if (!is.null(ordered)) fit_args$ordered <- ordered
  fit <- .semantica_try_lavaan(fit_args)$fit
  tag_name_map <- function(fit) {
    if (!is.null(fit) && !is.null(name_map)) attr(fit, "semantica_lavaan_name_map") <- name_map
    fit
  }
  fit <- tag_name_map(fit)
  if (!is.null(fit) && is_admissible_esem_fit(fit)) return(fit)
  if (!isTRUE(fallback)) return(NULL)

  fit_args$check.post <- FALSE
  fit_args$check.start <- FALSE
  fit_args$optim.method <- "BFGS"
  fit2 <- .semantica_try_lavaan(fit_args)$fit
  fit2 <- tag_name_map(fit2)
  if (!is.null(fit2) && is_admissible_esem_fit(fit2)) return(fit2)

  if (!rotation %in% c("geomin", "oblimin")) return(NULL)
  fit_args$rotation <- if (rotation == "geomin") "oblimin" else "geomin"
  fit_args$rotation.args <- list()
  fit_args$optim.method <- NULL
  fit3 <- .semantica_try_lavaan(fit_args)$fit
  fit3 <- tag_name_map(fit3)
  if (!is.null(fit3) && is_admissible_esem_fit(fit3)) return(fit3)
  NULL
}

.semantica_normalize_ordered_items <- function(ordered, selected_items, data = NULL,
                                               arg = "ordered") {
  selected_items <- as.character(selected_items %||% character(0L))
  selected_items <- selected_items[nzchar(selected_items)]
  explicit <- character(0L)

  if (!is.null(ordered)) {
    if (is.logical(ordered)) {
      if (length(ordered) == 1L) {
        explicit <- if (isTRUE(ordered)) selected_items else character(0L)
      } else if (!is.null(names(ordered)) && any(nzchar(names(ordered)))) {
        explicit <- names(ordered)[which(ordered %in% TRUE)]
      } else if (length(ordered) == length(selected_items)) {
        explicit <- selected_items[which(ordered %in% TRUE)]
      } else {
        stop(sprintf(
          "'%s' must be NULL, TRUE/FALSE, selected item names, or a logical vector matching selected items.",
          arg
        ), call. = FALSE)
      }
    } else {
      explicit <- as.character(ordered)
    }
  }

  inferred <- character(0L)
  if (!is.null(data) && length(selected_items)) {
    dat <- tryCatch(as.data.frame(data), error = function(e) NULL)
    if (!is.null(dat)) {
      common <- intersect(selected_items, names(dat))
      inferred <- common[vapply(dat[common], is.ordered, logical(1L))]
    }
  }

  out <- intersect(unique(c(explicit, inferred)), selected_items)
  if (length(out)) out else NULL
}

.semantica_response_estimator <- function(estimator = "ML", data_type = "continuous",
                                          ordered_items = NULL) {
  estimator <- as.character(estimator %||% "ML")[1L]
  if (!nzchar(estimator) || is.na(estimator)) estimator <- "ML"
  ordinal_estimators <- c("WLS", "DWLS", "WLSMV", "ULS", "ULSMV", "PML")
  if (length(ordered_items %||% character(0L)) > 0L) {
    if (!toupper(estimator) %in% ordinal_estimators) return("WLSMV")
    return(estimator)
  }
  if (tolower(as.character(data_type %||% "continuous")[1L]) %in% c("categorical", "likert", "ordinal")) {
    return("WLSMV")
  }
  estimator
}

.semantica_lavaan_sample_cor <- function(fit, selected_items = NULL) {
  if (is.null(fit)) return(NULL)
  sample_stats <- tryCatch(lavaan::lavInspect(fit, "sampstat"), error = function(e) NULL)
  if (is.null(sample_stats)) return(NULL)
  pick_matrix <- function(x) {
    if (is.matrix(x)) return(x)
    if (is.list(x)) {
      for (nm in c("cov", "cor")) {
        if (is.matrix(x[[nm]])) return(x[[nm]])
      }
      for (el in x) {
        candidate <- pick_matrix(el)
        if (is.matrix(candidate)) return(candidate)
      }
    }
    NULL
  }
  out <- pick_matrix(sample_stats)
  if (is.null(out) || nrow(out) < 2L || nrow(out) != ncol(out)) return(NULL)
  if (!is.null(selected_items)) {
    selected_items <- intersect(as.character(selected_items), rownames(out))
    selected_items <- intersect(selected_items, colnames(out))
    if (length(selected_items) < 2L) return(NULL)
    out <- out[selected_items, selected_items, drop = FALSE]
  }
  d <- sqrt(pmax(diag(out), .Machine$double.eps))
  out <- out / tcrossprod(d)
  diag(out) <- 1
  out <- tryCatch(stabilize_correlation_matrix(out), error = function(e) NULL)
  if (!is.null(out)) attr(out, "semantica_response_cor_source") <- "lavaan_sample_statistics"
  out
}

compute_response_cor <- function(data, selected_items, fit = NULL, ordered = NULL) {
  tryCatch({
    data <- as.data.frame(data)
    selected_items <- intersect(as.character(selected_items), names(data))
    if (length(selected_items) < 2L) return(NULL)
    fit_cor <- .semantica_lavaan_sample_cor(fit, selected_items)
    if (!is.null(fit_cor)) return(fit_cor)
    out <- suppressWarnings(stats::cor(data[, selected_items, drop = FALSE], use = "pairwise.complete.obs"))
    if (!is.matrix(out) || any(!is.finite(out))) return(NULL)
    out <- stabilize_correlation_matrix(out)
    attr(out, "semantica_response_cor_source") <- if (length(.semantica_normalize_ordered_items(ordered, selected_items, data) %||% character(0L))) {
      "pearson_fallback_for_ordered_response_data"
    } else {
      "pearson_pairwise_response_data"
    }
    out
  }, error = function(e) NULL)
}

# =================================================================
# 4, 5, 6, 7  MANUAL SRMR, AVE, HTMT, SCORING
# =================================================================
compute_manual_srmr <- function(esem_fit, observed_cor) {
  tryCatch({
    implied <- lavaan::fitted(esem_fit)$cov
    implied <- .semantica_restore_lavaan_observed_names(
      implied, attr(esem_fit, "semantica_lavaan_name_map", exact = TRUE)
    )
    common  <- intersect(rownames(observed_cor), rownames(implied))
    if (length(common) < 2L) return(NA_real_)
    implied <- implied[common, common, drop = FALSE]
    d <- sqrt(diag(implied))
    if (any(!is.finite(d)) || any(d <= 0)) return(NA_real_)
    implied_cor <- implied / tcrossprod(d)
    diag(implied_cor) <- 1
    resid <- observed_cor[common, common, drop = FALSE] - implied_cor
    sqrt(mean(resid[lower.tri(resid)]^2))
  }, error = function(e) NA_real_)
}

compute_ave_esem <- function(esem_fit, factor_assignment, factors) {
  tryCatch({
    aligned <- extract_aligned_esem_solution(
      esem_fit, factor_assignment = factor_assignment, factors = factors,
      standardized = TRUE
    )
    lambda_mat <- aligned$lambda
    theta_mat <- aligned$theta
    factor_ave <- setNames(rep(NA_real_, length(factors)), factors)
    counts <- data.frame(factor = factors, expected = integer(length(factors)),
                         observed = integer(length(factors)), finite = integer(length(factors)))
    unclipped <- setNames(vector("list", length(factors)), factors)
    warnings <- character(0)
    for (f in factors) {
      expected <- names(factor_assignment[factor_assignment == f])
      f_items <- intersect(expected, rownames(lambda_mat))
      counts$expected[counts$factor == f] <- length(expected)
      counts$observed[counts$factor == f] <- length(f_items)
      if (!length(f_items) || !f %in% colnames(lambda_mat)) next
      dom_load <- as.numeric(lambda_mat[f_items, f, drop = TRUE])
      counts$finite[counts$factor == f] <- sum(is.finite(dom_load))
      unclipped[[f]] <- setNames(dom_load^2, f_items)
      if (any(abs(dom_load) > 1 + 1e-6, na.rm = TRUE)) {
        warnings <- c(warnings, sprintf("%s: standardized dominant loading outside [-1, 1]", f))
      }
      if (!is.null(theta_mat) && all(f_items %in% rownames(theta_mat))) {
        err <- diag(theta_mat[f_items, f_items, drop = FALSE])
        if (any(err < -1e-6, na.rm = TRUE)) {
          warnings <- c(warnings, sprintf("%s: negative standardized residual variance detected", f))
        }
      }
      # ESEM AVE is reported as a conservative dominant-loading AVE. This avoids
      # impossible AVE > 1 values from improper residual variances in rotated ESEM.
      dom_sq <- pmin(pmax(dom_load^2, 0), 1)
      factor_ave[f] <- if (length(f_items) == length(expected) && all(is.finite(dom_load))) mean(dom_sq) else NA_real_
    }
    if (length(factor_ave) == 0L) return(NA_real_)
    out <- if (all(is.finite(factor_ave))) min(factor_ave) else NA_real_
    attr(out, "factor_ave") <- factor_ave
    attr(out, "indicator_counts") <- counts
    attr(out, "unclipped_loading_squares") <- unclipped
    attr(out, "limiting_factor") <- if (is.finite(out)) names(factor_ave)[which.min(factor_ave)] else NA_character_
    attr(out, "status") <- if (is.finite(out)) "computed" else "unavailable"
    attr(out, "ave_method") <- "dominant_standardized_loading_mean_square"
    attr(out, "ave_warnings") <- unique(warnings)
    out
  }, error = function(e) NA_real_)
}

compute_htmt_esem <- function(esem_fit, factors, threshold = 0.85,
                              observed_cor = NULL, factor_assignment = NULL) {
  factors <- unique(as.character(factors %||% character(0L)))
  if (length(factors) < 2L) {
    return(list(
      max_cor = NA_real_, violations = NA_integer_, values = numeric(0L),
      method = "not_applicable_unidimensional", status = "not_applicable",
      reason = "HTMT requires at least two distinct constructs."
    ))
  }
  tryCatch({
    if (!is.null(observed_cor) && !is.null(factor_assignment)) {
      observed_cor <- as.matrix(observed_cor)
      observed_cor <- (observed_cor + t(observed_cor)) / 2
      diag(observed_cor) <- 1
      htmt_vals <- numeric(0)

      for (a in seq_len(max(0L, length(factors) - 1L))) {
        for (b in (a + 1L):length(factors)) {
          items_a <- intersect(names(factor_assignment[factor_assignment == factors[a]]), rownames(observed_cor))
          items_b <- intersect(names(factor_assignment[factor_assignment == factors[b]]), rownames(observed_cor))
          if (length(items_a) < 2L || length(items_b) < 2L) next

          heterotrait <- abs(as.vector(observed_cor[items_a, items_b, drop = FALSE]))
          monotrait_a <- abs(observed_cor[items_a, items_a, drop = FALSE][lower.tri(observed_cor[items_a, items_a, drop = FALSE])])
          monotrait_b <- abs(observed_cor[items_b, items_b, drop = FALSE][lower.tri(observed_cor[items_b, items_b, drop = FALSE])])
          denom <- sqrt(mean(monotrait_a, na.rm = TRUE) * mean(monotrait_b, na.rm = TRUE))
          htmt_vals <- c(htmt_vals, if (!is.finite(denom) || denom <= .Machine$double.eps) Inf else mean(heterotrait, na.rm = TRUE) / denom)
        }
      }

      if (length(htmt_vals) == 0L) return(list(
        # Preserve the historical multidimensional numeric contract while
        # exposing the evidence state explicitly. The unidimensional case is
        # handled before this branch and returns NA/not-applicable.
        max_cor = 0.0, violations = 0L, values = htmt_vals,
        method = "item_htmt", status = "unavailable",
        reason = "No eligible factor pair had enough indicators for HTMT."
      ))
      return(list(max_cor = max(htmt_vals, na.rm = TRUE),
                  violations = sum(htmt_vals > threshold, na.rm = TRUE),
                  values = htmt_vals, method = "item_htmt", status = "computed", reason = NULL))
    }

    # Backward-compatible fallback: this is a latent-factor correlation check,
    # not HTMT, and is only used when item-level information is unavailable.
    psi_mat <- lavaan::lavInspect(esem_fit, "est")$psi
    if (is.null(psi_mat) || !is.matrix(psi_mat)) return(list(max_cor = 1.0, violations = Inf,
      method = "latent_correlation_fallback", status = "unavailable",
      reason = "Latent factor covariance matrix unavailable."))
    d_inv  <- diag(1 / sqrt(diag(psi_mat)), nrow(psi_mat))
    cor_lv <- d_inv %*% psi_mat %*% d_inv; diag(cor_lv) <- 1.0
    ut <- upper.tri(cor_lv); cors <- abs(cor_lv[ut])
    list(max_cor = if (length(cors) > 0L) max(cors) else 0.0,
         violations = if (length(cors) > 0L) sum(cors > threshold) else 0L,
         values = cors, method = "latent_correlation_fallback",
         status = if (length(cors) > 0L) "computed" else "unavailable", reason = NULL)
  }, error = function(e) list(
    # Preserve 0.4.0's conservative multidimensional failure numerics so this
    # unidimensional extension does not alter established ACO/ESEM scoring.
    max_cor = 1.0, violations = Inf, values = numeric(0L),
    method = "failed", status = "unavailable", reason = conditionMessage(e)
  ))
}

# Score determinacy requires a fitted object with case-level observations.
.semantica_factor_score_determinacy <- function(fit, inspect = lavaan::lavInspect) {
  type <- if (inherits(fit, "lavaan")) fit@Data@data.type else NULL
  if (identical(type, "moment"))
    return(list(value = NA_real_, reason =
      "Sample-statistics-only fit: factor-score determinacy requires case-level observations."))
  if (!identical(type, "full"))
    return(list(value = NA_real_, reason = "Case-level fit data are unavailable for factor-score determinacy."))
  ans <- tryCatch(inspect(fit, "fs.det"), error = identity)
  if (inherits(ans, "error") && grepl("unknown", conditionMessage(ans), ignore.case = TRUE))
    ans <- tryCatch(inspect(fit, "fs_determinacy"), error = identity)
  if (inherits(ans, "error")) return(list(value = NA_real_, reason = conditionMessage(ans)))
  values <- as.numeric(unlist(ans, use.names = FALSE))
  values <- values[is.finite(values)]
  if (!length(values))
    return(list(value = NA_real_, reason = "The lavaan extractor returned no finite determinacy values."))
  list(value = mean(values), reason = NULL)
}

compute_esem_structure_diagnostics <- function(esem_fit, observed_cor = NULL,
                                               factor_assignment = NULL,
                                               factors = NULL,
                                               primary_min = 0.40,
                                               cross_max = 0.30) {
  empty <- list(
    n_factors = NA_integer_, dimensionality_mode = NA_character_,
    mean_primary_loading = NA_real_, median_primary_loading = NA_real_,
    min_primary_loading = NA_real_, primary_ge_40 = NA_real_,
    primary_ge_50 = NA_real_, mean_max_cross_loading = NA_real_,
    q90_max_cross_loading = NA_real_, max_cross_loading = NA_real_,
    no_large_cross_loading = NA_real_, correct_dominance = NA_real_,
    simple_structure = NA_real_, mean_salience_ratio = NA_real_,
    median_salience_ratio = NA_real_, mean_complexity = NA_real_,
    max_complexity = NA_real_, max_abs_residual = NA_real_,
    mean_abs_residual = NA_real_, q95_abs_residual = NA_real_,
    mean_residual = NA_real_, max_centered_residual = NA_real_,
    q95_centered_residual = NA_real_, max_abs_centered_residual = NA_real_,
    top_centered_residual_pairs = NULL,
    latent_cor_max = NA_real_, factor_score_determinacy = NA_real_,
    factor_score_determinacy_status = "unavailable", factor_score_determinacy_reason = "ESEM structure diagnostics unavailable",
    omega_dominant = NULL, item_diagnostics = NULL, factor_diagnostics = NULL,
    alignment = NULL,
    note = "ESEM structure diagnostics unavailable."
  )
  if (is.null(esem_fit) || is.null(factor_assignment) || is.null(factors)) return(empty)

  aligned <- tryCatch(
    extract_aligned_esem_solution(
      esem_fit, factor_assignment = factor_assignment, factors = factors,
      standardized = TRUE
    ),
    error = function(e) NULL
  )
  if (is.null(aligned)) return(empty)
  lambda_mat <- aligned$lambda
  valid_factors <- unique(as.character(factors))
  is_unidimensional <- length(valid_factors) == 1L
  factor_cols <- stats::setNames(seq_along(valid_factors), valid_factors)

  item_ids <- intersect(names(factor_assignment), rownames(lambda_mat))
  item_rows <- vector("list", length(item_ids))
  n_rows <- 0L
  for (item_id in item_ids) {
    assigned <- as.character(factor_assignment[[item_id]])
    assigned_col <- factor_cols[valid_factors == assigned]
    if (length(assigned_col) == 0L || is.na(assigned_col)) next
    loads <- as.numeric(lambda_mat[item_id, factor_cols, drop = TRUE])
    abs_loads <- abs(loads)
    primary <- abs(as.numeric(lambda_mat[item_id, assigned_col[1L], drop = TRUE]))
    cross <- abs_loads[valid_factors != assigned]
    max_cross <- if (length(cross) > 0L) max(cross, na.rm = TRUE) else NA_real_
    dominant_idx <- if (all(!is.finite(abs_loads))) NA_integer_ else which.max(abs_loads)
    dominant <- if (!is.na(dominant_idx)) valid_factors[[dominant_idx]] else NA_character_
    denom <- sum(abs_loads^4, na.rm = TRUE)
    complexity <- if (is.finite(denom) && denom > .Machine$double.eps) {
      (sum(abs_loads^2, na.rm = TRUE)^2) / denom
    } else NA_real_
    salience_ratio <- if (is_unidimensional) NA_real_ else primary / max(max_cross, .Machine$double.eps)
    issue <- character(0)
    if (!is.finite(primary) || primary < primary_min) issue <- c(issue, "weak_primary")
    if (!is_unidimensional && is.finite(max_cross) && max_cross > cross_max) issue <- c(issue, "large_cross_loading")
    if (!is_unidimensional && !identical(dominant, assigned)) issue <- c(issue, "dominant_factor_mismatch")
    n_rows <- n_rows + 1L
    item_rows[[n_rows]] <- data.frame(
      ID = item_id,
      assigned_factor = assigned,
      dominant_factor = dominant,
      primary_loading = primary,
      max_cross_loading = max_cross,
      salience_ratio = salience_ratio,
      complexity = complexity,
      simple_structure = if (is_unidimensional) {
        is.finite(primary) && primary >= primary_min
      } else {
        is.finite(primary) && primary >= primary_min &&
          is.finite(max_cross) && max_cross <= cross_max &&
          identical(dominant, assigned)
      },
      issue = if (length(issue) == 0L) "none" else paste(issue, collapse = ";"),
      stringsAsFactors = FALSE
    )
  }
  item_diag <- if (n_rows > 0L) do.call(rbind, item_rows[seq_len(n_rows)]) else NULL
  if (is.null(item_diag) || nrow(item_diag) == 0L) return(empty)

  factor_diag_safe_mean <- function(x) {
    x <- suppressWarnings(as.numeric(x))
    x <- x[is.finite(x)]
    if (length(x)) mean(x) else NA_real_
  }
  factor_diag_safe_min <- function(x) {
    x <- suppressWarnings(as.numeric(x))
    x <- x[is.finite(x)]
    if (length(x)) min(x) else NA_real_
  }
  factor_diag_safe_prop <- function(x) {
    x <- as.logical(x)
    x <- x[!is.na(x)]
    if (length(x)) mean(x) else NA_real_
  }

  factor_diag <- do.call(rbind, lapply(valid_factors, function(f) {
    z <- item_diag[item_diag$assigned_factor == f, , drop = FALSE]
    if (nrow(z) == 0L) {
      return(data.frame(
        factor = f, n_items = 0L, mean_primary_loading = NA_real_,
        min_primary_loading = NA_real_, mean_max_cross_loading = NA_real_,
        correct_dominance = NA_real_, simple_structure = NA_real_,
        stringsAsFactors = FALSE
      ))
    }
    data.frame(
      factor = f,
      n_items = nrow(z),
      mean_primary_loading = factor_diag_safe_mean(z$primary_loading),
      min_primary_loading = factor_diag_safe_min(z$primary_loading),
      mean_max_cross_loading = if (is_unidimensional) NA_real_ else factor_diag_safe_mean(z$max_cross_loading),
      correct_dominance = if (is_unidimensional) NA_real_ else factor_diag_safe_prop(z$assigned_factor == z$dominant_factor),
      simple_structure = if (is_unidimensional) NA_real_ else factor_diag_safe_prop(z$simple_structure),
      stringsAsFactors = FALSE
    )
  }))
  rownames(factor_diag) <- NULL

  residual_stats <- list(
    max_abs_residual = NA_real_, mean_abs_residual = NA_real_, q95_abs_residual = NA_real_,
    mean_residual = NA_real_, max_centered_residual = NA_real_, q95_centered_residual = NA_real_,
    max_abs_centered_residual = NA_real_, top_centered_residual_pairs = NULL
  )
  if (!is.null(observed_cor)) {
    residual_stats <- tryCatch({
      implied <- lavaan::fitted(esem_fit)$cov
      implied <- .semantica_restore_lavaan_observed_names(
        implied, attr(esem_fit, "semantica_lavaan_name_map", exact = TRUE)
      )
      common <- intersect(rownames(observed_cor), rownames(implied))
      if (length(common) >= 2L) {
        implied <- implied[common, common, drop = FALSE]
        d <- sqrt(pmax(diag(implied), .Machine$double.eps))
        implied_cor <- implied / tcrossprod(d)
        diag(implied_cor) <- 1
        resid <- observed_cor[common, common, drop = FALSE] - implied_cor
        idx <- which(lower.tri(resid), arr.ind = TRUE)
        signed_vals <- resid[lower.tri(resid)]
        keep <- is.finite(signed_vals)
        signed_vals <- signed_vals[keep]
        idx <- idx[keep, , drop = FALSE]
        if (length(signed_vals) > 0L) {
          abs_vals <- abs(signed_vals)
          mean_signed <- mean(signed_vals)
          centered <- signed_vals - mean_signed
          ord <- order(centered, decreasing = TRUE)
          top_n <- min(5L, length(ord))
          top_pairs <- if (top_n > 0L) {
            take <- ord[seq_len(top_n)]
            data.frame(
              item_i = common[idx[take, 1L]],
              item_j = common[idx[take, 2L]],
              residual = signed_vals[take],
              centered_residual = centered[take],
              stringsAsFactors = FALSE
            )
          } else NULL
          list(
            max_abs_residual = max(abs_vals),
            mean_abs_residual = mean(abs_vals),
            q95_abs_residual = as.numeric(stats::quantile(abs_vals, 0.95, na.rm = TRUE, names = FALSE)),
            mean_residual = mean_signed,
            max_centered_residual = max(centered),
            q95_centered_residual = as.numeric(stats::quantile(centered, 0.95, na.rm = TRUE, names = FALSE)),
            max_abs_centered_residual = max(abs(centered)),
            top_centered_residual_pairs = top_pairs
          )
        } else residual_stats
      } else residual_stats
    }, error = function(e) residual_stats)
  }

  latent_cor_max <- tryCatch({
    psi <- aligned$psi
    d <- sqrt(pmax(diag(psi), .Machine$double.eps))
    cor_lv <- psi / tcrossprod(d)
    vals <- abs(cor_lv[upper.tri(cor_lv)])
    if (length(vals) > 0L) max(vals, na.rm = TRUE) else NA_real_
  }, error = function(e) NA_real_)
  determinacy <- .semantica_factor_score_determinacy(esem_fit)
  factor_score_determinacy <- determinacy$value
  determinacy_reason <- determinacy$reason

  theta_diag <- tryCatch(diag(aligned$theta), error = function(e) NULL)
  omega_dominant <- NULL
  if (!is.null(theta_diag)) {
    omega_dominant <- vapply(valid_factors, function(f) {
      f_items <- intersect(names(factor_assignment[factor_assignment == f]), rownames(lambda_mat))
      f_col <- factor_cols[valid_factors == f]
      if (length(f_items) == 0L || length(f_col) == 0L) return(NA_real_)
      lam <- as.numeric(lambda_mat[f_items, f_col[1L], drop = TRUE])
      med_lam <- stats::median(lam, na.rm = TRUE)
      orient <- if (is.finite(med_lam) && med_lam < 0) -1 else 1
      lam <- lam * orient
      err <- theta_diag[f_items]
      num <- sum(lam, na.rm = TRUE)^2
      den <- num + sum(pmax(err, 0), na.rm = TRUE)
      if (!is.finite(den) || den <= .Machine$double.eps) NA_real_ else max(0, min(1, num / den))
    }, numeric(1L))
  }

  finite_salience <- item_diag$salience_ratio[is.finite(item_diag$salience_ratio)]
  list(
    n_factors = length(valid_factors),
    dimensionality_mode = if (is_unidimensional) "unidimensional" else "multidimensional",
    mean_primary_loading = mean(item_diag$primary_loading, na.rm = TRUE),
    median_primary_loading = stats::median(item_diag$primary_loading, na.rm = TRUE),
    min_primary_loading = min(item_diag$primary_loading, na.rm = TRUE),
    primary_ge_40 = mean(item_diag$primary_loading >= 0.40, na.rm = TRUE),
    primary_ge_50 = mean(item_diag$primary_loading >= 0.50, na.rm = TRUE),
    mean_max_cross_loading = if (is_unidimensional) NA_real_ else mean(item_diag$max_cross_loading, na.rm = TRUE),
    q90_max_cross_loading = if (is_unidimensional) NA_real_ else as.numeric(stats::quantile(item_diag$max_cross_loading, 0.90, na.rm = TRUE, names = FALSE)),
    max_cross_loading = if (is_unidimensional) NA_real_ else max(item_diag$max_cross_loading, na.rm = TRUE),
    no_large_cross_loading = if (is_unidimensional) NA_real_ else mean(item_diag$max_cross_loading <= cross_max, na.rm = TRUE),
    correct_dominance = if (is_unidimensional) NA_real_ else mean(item_diag$assigned_factor == item_diag$dominant_factor, na.rm = TRUE),
    simple_structure = if (is_unidimensional) NA_real_ else mean(item_diag$simple_structure, na.rm = TRUE),
    mean_salience_ratio = if (is_unidimensional || !length(finite_salience)) NA_real_ else mean(finite_salience),
    median_salience_ratio = if (is_unidimensional || !length(finite_salience)) NA_real_ else stats::median(finite_salience),
    mean_complexity = mean(item_diag$complexity, na.rm = TRUE),
    max_complexity = max(item_diag$complexity, na.rm = TRUE),
    max_abs_residual = residual_stats$max_abs_residual,
    mean_abs_residual = residual_stats$mean_abs_residual,
    q95_abs_residual = residual_stats$q95_abs_residual,
    mean_residual = residual_stats$mean_residual,
    max_centered_residual = residual_stats$max_centered_residual,
    q95_centered_residual = residual_stats$q95_centered_residual,
    max_abs_centered_residual = residual_stats$max_abs_centered_residual,
    top_centered_residual_pairs = residual_stats$top_centered_residual_pairs,
    latent_cor_max = latent_cor_max,
    factor_score_determinacy = factor_score_determinacy,
    factor_score_determinacy_status = if (is.finite(factor_score_determinacy)) "available" else "unavailable",
    factor_score_determinacy_reason = if (is.finite(factor_score_determinacy)) NULL else
      determinacy_reason %||% "The installed lavaan extractor returned no finite determinacy values.",
    omega_dominant = omega_dominant,
    item_diagnostics = item_diag,
    factor_diagnostics = factor_diag,
    alignment = aligned$diagnostics %||% list(
      mapping = aligned$mapping,
      assignment_method = aligned$assignment_method,
      globally_optimal_assignment = aligned$globally_optimal_assignment
    ),
    note = if (is_unidimensional) paste(
      "Diagnostics are computed on a one-factor semantic-proxy correlation model; they do not establish empirical unidimensionality.",
      "Cross-loading, dominance, and HTMT concepts are not used for a single factor; loading strength and residual reproduction remain informative proxy diagnostics.",
      "Centered residual summaries are descriptive local-dependence-like diagnostics and intentionally have no universal pass/fail cutoff."
    ) else paste(
      "Diagnostics are computed on the ESEM semantic-proxy correlation model; they assess factorial clarity, not observed response validity.",
      "Factor-level summaries aggregate the existing item-level loading, dominance, and simple-structure diagnostics without introducing new cutoffs."
    )
  )
}

# Shared response path: references belong to the response analysis, never to
# the semantic run. Dataset independence is declared, not inferred from source.
.semantica_validate_responses <- function(syntax, data, items, factor_assignment,
                                          factors, ordered = NULL, analysis = list()) {
  if (is.null(analysis)) analysis <- list()
  if (!is.list(analysis)) stop("response_analysis must be a list.")
  ordered_items <- .semantica_normalize_ordered_items(analysis$ordered %||% ordered, items, data)
  estimator <- .semantica_response_estimator(analysis$estimator %||% "ML",
    data_type = analysis$data_type %||% "continuous", ordered_items = ordered_items)
  rotation <- analysis$rotation %||% "geomin"
  syntax <- analysis$model %||% syntax
  rotation_args <- prepare_esem_rotation_args(rotation,
    analysis$rotation_args %||% list(geomin.epsilon = 0.50), items, factor_assignment, factors)
  cutoffs <- analysis$cutoffs
  if (!is.null(cutoffs)) {
    if (is.null(analysis$criterion_provenance) || !nzchar(analysis$criterion_provenance))
      stop("Response cutoffs require criterion_provenance.")
    if (!all(c("cfi", "tli", "rmsea", "srmr") %in% names(cutoffs)) ||
        any(!vapply(cutoffs[c("cfi", "tli", "rmsea", "srmr")], function(x)
          is.finite(.semantica_metric_scalar(x)) && x > 0, logical(1L))))
      stop("Response cutoffs must supply positive finite CFI, TLI, RMSEA and SRMR references.")
  }
  fit <- run_esem_on_response_data(syntax, data, items, estimator = estimator,
    rotation = rotation, rotation_args = rotation_args, ordered = ordered_items,
    iter_max = analysis$iter_max %||% 2000L, fallback = TRUE)
  response_cor <- compute_response_cor(data, items, fit = fit, ordered = ordered_items)
  # NA references permit metric extraction without awarding a composite score.
  references <- cutoffs %||% list(cfi = NA_real_, tli = NA_real_, rmsea = NA_real_, srmr = NA_real_)
  rr <- extract_and_score_esem(fit, response_cor, factor_assignment, factors,
    references, analysis$htmt_threshold %||% Inf, verbose_decomp = FALSE,
    score_mode = analysis$score_mode %||% "current")
  ids <- c("cfi", "tli", "rmsea", "srmr")
  spec <- data.frame(criterion = ids,
    threshold = vapply(references[ids], .semantica_metric_scalar, numeric(1L)),
    direction = c(">=", ">=", "<=", "<="), constraint_active = TRUE)
  criteria <- .semantica_evaluate_criteria(spec, rr$raw_fit_metrics %||% rr, source = "observed_responses")
  criteria$origin <- analysis$criterion_provenance %||% "unavailable_response_references"
  if (is.null(cutoffs)) {
    criteria$state <- "unavailable"; criteria$passed <- FALSE
    criteria$availability <- "unavailable_reference"
    criteria$reason <- "response references not supplied"
    rr$score <- NA_real_; rr$score_decomp <- NULL
  }
  if (!is.null(rr$score_decomp)) rr$score_decomp$criterion_specification <-
    .semantica_score_reference_spec(references, source = "observed_responses")
  # Declared response fit references authorize criterion comparisons, not the
  # semantic optimizer's composite utility coefficients or loading references.
  rr$score <- NA_real_
  rr$score_decomp <- NULL
  rr$score_status <- "unavailable_no_separately_calibrated_response_utility"
  rr$loading_quality_role <- "legacy_descriptive_utility_not_response_constraint"
  if (is.null(analysis$htmt_threshold)) {
    rr$htmt_violations <- NA_integer_
    rr$htmt_reference_exceeded <- NA
  }
  if (is.list(rr$structure_diagnostics)) {
    rr$structure_diagnostics$evidence_source <- "observed_responses"
    rr$structure_diagnostics$note <- paste("Diagnostics describe the fitted observed-response model;",
      "criterion attainment and held-out independence are recorded separately.")
  }
  if (is.list(rr$raw_fit_metrics)) rr[names(rr$raw_fit_metrics)] <- rr$raw_fit_metrics
  rr$evidence_context <- "observed_responses"
  rr$criteria <- criteria
  met <- if (is.null(cutoffs) || any(criteria$state == "unavailable")) NA else all(criteria$passed)
  fit_nobs <- tryCatch(as.numeric(lavaan::lavInspect(fit, "nobs")), error = function(e) NA_real_)
  used_nobs <- if (length(fit_nobs) && all(is.finite(fit_nobs))) sum(fit_nobs) else NA_real_
  list(fit = fit, result = rr, estimator = estimator, ordered = ordered_items,
    n_obs = used_nobs, input_n_obs = nrow(data),
    n_obs_source = if (is.finite(used_nobs)) "fitted_response_model" else "unavailable",
    model = syntax, rotation = rotation, analysis = analysis,
    active_cutoffs = cutoffs, criteria = criteria, performed = TRUE,
    converged = isTRUE(rr$converged), admissible = isTRUE(rr$admissible), criteria_met = met,
    dataset_role = analysis$dataset_role %||% "unspecified",
    overlap_declaration = analysis$overlap_declaration %||% "unknown",
    held_out = isTRUE(analysis$held_out),
    note = "Observed-response measurements; held-out independence requires a declared design and overlap checks.")
}

extract_and_score_esem <- function(esem_fit, observed_cor = NULL, factor_assignment = NULL, factors = NULL,
                                   cutoffs = list(cfi = 0.95, tli = 0.95, rmsea = 0.06, srmr = 0.08),
                                   htmt_threshold = 0.85, verbose_decomp = FALSE,
                                   score_mode = c("current", "structure_weighted", "continuous_structure", "continuous_reconstruction", "continuous_balanced"),
                                   htmt_objective_role = c("diagnostic", "penalty")) {
  score_mode <- match.arg(score_mode)
  htmt_objective_role <- match.arg(htmt_objective_role)
  policy <- .semantica_decision_policy()
  esem_policy <- policy$esem
  factors <- unique(as.character(factors %||% character(0L)))
  is_unidimensional <- length(factors) == 1L
  fail <- list(cfi = NA, tli = NA, rmsea = NA, srmr = NA, ave = NA,
               factor_ave = NULL, ave_method = NA_character_, ave_warnings = character(0),
               minimum_assigned_loading_mean_square = NA_real_, ave_status = "unavailable",
               ave_indicator_counts = NULL, ave_unclipped_loading_squares = NULL,
               ave_limiting_factor = NA_character_,
               htmt_max = NA, htmt_violations = Inf, loading_quality = 0,
               structure_diagnostics = NULL, alignment = NULL,
               converged = FALSE, admissible = FALSE,
               admissibility = NULL, score = 0, score_decomp = NULL)
  if (is.null(esem_fit)) return(fail)
  admissibility <- is_admissible_esem_fit(esem_fit, return_assessment = TRUE)
  fail$admissibility <- admissibility
  fail$converged <- isTRUE(admissibility$details$converged)
  if (!isTRUE(admissibility$admissible)) return(fail)
  aligned_solution <- tryCatch(
    extract_aligned_esem_solution(
      esem_fit, factor_assignment = factor_assignment, factors = factors,
      standardized = TRUE
    ),
    error = function(e) NULL
  )
  if (is.null(aligned_solution)) {
    fail$admissibility$admissible <- FALSE
    fail$admissibility$reasons <- unique(c(
      fail$admissibility$reasons, "factor_alignment_failed"
    ))
    return(fail)
  }

  fm <- tryCatch(lavaan::fitMeasures(esem_fit, c("cfi", "tli", "rmsea", "srmr")), error = function(e) c(cfi = NA, tli = NA, rmsea = NA, srmr = NA))
  cfi <- as.numeric(fm["cfi"]); tli <- as.numeric(fm["tli"]); rmsea <- as.numeric(fm["rmsea"]); srmr <- as.numeric(fm["srmr"])
  if ((is.na(srmr) || !is.finite(srmr)) && !is.null(observed_cor)) srmr <- compute_manual_srmr(esem_fit, observed_cor)
  raw_fit_metrics <- list(cfi = cfi, tli = tli, rmsea = rmsea, srmr = srmr)
  cfi <- max(0, min(1, if (is.na(cfi) || !is.finite(cfi)) 0 else cfi))
  tli <- max(0, min(1, if (is.na(tli) || !is.finite(tli)) 0 else tli))
  rmsea <- max(0, if (is.na(rmsea) || !is.finite(rmsea)) 1 else rmsea)
  srmr <- max(0, if (is.na(srmr) || !is.finite(srmr)) 1 else srmr)

  loading_quality_raw <- tryCatch((function() {
    lambda_mat <- aligned_solution$lambda
    if (is.null(lambda_mat) || !is.matrix(lambda_mat) || is.null(factor_assignment) || is.null(factors)) return(NA_real_)
    dom_loads <- numeric(0)
    for (f in factors) {
      f_items <- names(factor_assignment[factor_assignment == f]); f_items <- intersect(f_items, rownames(lambda_mat))
      if (length(f_items) == 0L) next
      dom_loads <- c(dom_loads, abs(lambda_mat[f_items, f, drop = TRUE]))
    }
    if (length(dom_loads) == 0L) return(NA_real_)
    lqp <- esem_policy$loading_quality
    in_range <- mean(dom_loads >= lqp$reference_lower & dom_loads <= lqp$reference_upper)
    mean_lam <- mean(dom_loads[dom_loads > 0], na.rm = TRUE)
    if (!is.finite(mean_lam)) mean_lam <- 0
    lam_qual <- 1 - abs(mean_lam - lqp$reference_center) / max(lqp$reference_center, 1e-6)
    lam_qual <- max(0, min(1, lam_qual))
    lqp$in_range_weight * in_range + lqp$centrality_weight * lam_qual
  })(), error = function(e) NA_real_)
  loading_quality <- if (is.finite(loading_quality_raw)) loading_quality_raw else 0.5

  ave <- compute_ave_esem(esem_fit, factor_assignment, factors)
  factor_ave <- attr(ave, "factor_ave", exact = TRUE)
  ave_warnings <- attr(ave, "ave_warnings", exact = TRUE)
  ave_method <- attr(ave, "ave_method", exact = TRUE)
  ave_num <- if (!is.na(ave) && is.finite(ave)) unname(as.numeric(ave)) else NA_real_
  ave_score <- if (!is.na(ave_num) && is.finite(ave_num)) min(1.0, ave_num / esem_policy$ave_reference) else 0.5
  htmt_result <- compute_htmt_esem(esem_fit, factors, htmt_threshold, observed_cor, factor_assignment)
  htmt_violations_num <- suppressWarnings(as.numeric(htmt_result$violations[1L] %||% NA_real_))
  htmt_reference_exceeded <- if (is_unidimensional || !identical(htmt_result$status, "computed")) {
    NA
  } else {
    htmt_max_num <- suppressWarnings(as.numeric(htmt_result$max_cor[1L] %||% NA_real_))
    is.finite(htmt_max_num) && is.finite(htmt_threshold) && htmt_max_num > htmt_threshold
  }
  htmt_penalty <- if (is_unidimensional || identical(htmt_objective_role, "diagnostic")) {
    # HTMT has no one-factor meaning, and in the default multidimensional mode
    # it is a descriptive semantic-overlap diagnostic rather than a validity
    # gate.  This avoids importing a fixed participant-SEM cutoff into the
    # optimization utility of an embedding-derived proxy matrix.
    NA_real_
  } else if (!identical(htmt_result$status, "computed") || !is.finite(htmt_violations_num)) {
    # Compatibility/sensitivity mode: preserve the historical conservative
    # multidimensional failure penalty only when explicitly requested.
    0.60
  } else if (htmt_violations_num > 0) {
    max(0.60, 1 - 0.15 * htmt_violations_num)
  } else 1.0
  htmt_multiplier <- if (is.na(htmt_penalty)) 1.0 else htmt_penalty
  structure_diagnostics <- compute_esem_structure_diagnostics(
    esem_fit = esem_fit,
    observed_cor = observed_cor,
    factor_assignment = factor_assignment,
    factors = factors
  )

  cfi_s <- min(1.0, cfi / cutoffs$cfi)
  rmsea_s <- min(1.0, cutoffs$rmsea / max(rmsea, 1e-6))
  srmr_s <- min(1.0, cutoffs$srmr / max(srmr, 1e-6))
  current_w <- esem_policy$current_weights
  fit_component <- current_w[["cfi"]] * cfi_s + current_w[["rmsea"]] * rmsea_s +
    current_w[["srmr"]] * srmr_s + current_w[["ave"]] * ave_score
  safe01 <- function(x, default = NA_real_) {
    x <- suppressWarnings(as.numeric(x[1L]))
    if (!is.finite(x)) default else max(0, min(1, x))
  }
  residual_structure_score <- if (!is.null(structure_diagnostics)) {
    resid <- suppressWarnings(as.numeric(structure_diagnostics$mean_abs_residual[1L]))
    if (is.finite(resid)) max(0, min(1, 1 - resid / esem_policy$residual_reference)) else NA_real_
  } else NA_real_
  structure_values <- if (is_unidimensional) {
    # With one factor, dominance/cross-loading criteria are vacuous and would
    # artificially inflate structural quality. Use only criteria that remain
    # defined: loading salience and one-factor residual reproduction.
    c(
      primary_ge_40 = safe01(structure_diagnostics$primary_ge_40 %||% NA_real_),
      primary_ge_50 = safe01(structure_diagnostics$primary_ge_50 %||% NA_real_),
      residual_reproduction = residual_structure_score
    )
  } else {
    c(
      primary_ge_40 = safe01(structure_diagnostics$primary_ge_40 %||% NA_real_),
      correct_dominance = safe01(structure_diagnostics$correct_dominance %||% NA_real_),
      simple_structure = safe01(structure_diagnostics$simple_structure %||% NA_real_),
      cross_loading_control = safe01(structure_diagnostics$no_large_cross_loading %||% NA_real_),
      residual_reproduction = residual_structure_score
    )
  }
  structure_availability <- is.finite(structure_values)
  structure_values <- structure_values[structure_availability]
  structure_component <- if (length(structure_values) > 0L) mean(structure_values) else 0.5
  base_score <- if (score_mode == "structure_weighted") {
    # Keep global fit in the score while giving semantic-proxy structure
    # diagnostics more influence than N-sensitive fit indexes.
    fit_w <- esem_policy$structure_weighted_fit
    top_w <- esem_policy$structure_weighted_top
    fit_core <- fit_w[["cfi"]] * cfi_s + fit_w[["rmsea"]] * rmsea_s + fit_w[["srmr"]] * srmr_s
    top_w[["fit"]] * fit_core + top_w[["ave"]] * ave_score + top_w[["structure"]] * structure_component
  } else {
    fit_component
  }
  score <- if (is_unidimensional) {
    base_score * loading_quality
  } else {
    base_score * loading_quality * htmt_multiplier
  }

  continuous_utility <- NULL
  if (.semantica_continuous_score_mode(score_mode)) {
    implied_cor <- if (score_mode == "continuous_structure") NULL else tryCatch({
      implied <- .semantica_restore_lavaan_observed_names(
        lavaan::fitted(esem_fit)$cov, attr(esem_fit, "semantica_lavaan_name_map", exact = TRUE))
      stats::cov2cor(implied)
    }, error = function(e) NULL)
    continuous_utility <- .semantica_continuous_utility(aligned_solution$lambda,
      factor_assignment, factors, observed_cor, implied_cor, score_mode)
    continuous_utility$fit_seed <- attr(esem_fit, "semantica_utility_fit_seed", exact = TRUE) %||% NA_integer_
    score <- if (continuous_utility$available) continuous_utility$score else NA_real_
  }

  logistic_score <- function(x, center, steepness, higher_is_better = TRUE) {
    if (higher_is_better) 1 / (1 + exp(-steepness * (x - center))) else 1 / (1 + exp(steepness * (x - center)))
  }
  cfi_logistic <- logistic_score(cfi, center = cutoffs$cfi, steepness = 30, higher_is_better = TRUE)
  rmsea_logistic <- logistic_score(rmsea, center = cutoffs$rmsea, steepness = 30, higher_is_better = FALSE)
  srmr_logistic <- logistic_score(srmr, center = cutoffs$srmr, steepness = 30, higher_is_better = FALSE)

  score_decomp <- list(cfi_s = cfi_s, rmsea_s = rmsea_s, srmr_s = srmr_s, ave_score = ave_score,
                       loading_quality = loading_quality, htmt_penalty = htmt_penalty,
                       htmt_objective_role = htmt_objective_role,
                       htmt_reference = htmt_threshold,
                       htmt_reference_exceeded = htmt_reference_exceeded,
                       htmt_status = htmt_result$status %||% NA_character_,
                       decision_policy_schema = policy$schema_version,
                       objective_schema_version = policy$objective_schema_version,
                       weight_policy_origin = policy$policy_origin,
                       criterion_specification = .semantica_score_reference_spec(cutoffs),
                       component_weights = list(
                         current = unname(policy$esem$current_weights),
                         current_names = names(policy$esem$current_weights),
                         loading_quality = c(
                           in_range = policy$esem$loading_quality$in_range_weight,
                           centrality = policy$esem$loading_quality$centrality_weight
                         ),
                         structure_weighted_fit = policy$esem$structure_weighted_fit,
                         structure_weighted_top = policy$esem$structure_weighted_top
                       ),
                       dimensionality_mode = if (is_unidimensional) "unidimensional" else "multidimensional",
                       base_score = base_score, final_score = max(0, min(1, score)),
                       score_mode = score_mode, fit_component = fit_component,
                       structure_component = structure_component,
                       structure_component_values = structure_values,
                       structure_component_availability = structure_availability,
                       structure_effective_denominator = sum(structure_availability),
                       missing_component_policy = "legacy_fit_failure_values_neutral_loading_ave_fallback_and_finite_structure_mean",
                       component_availability = c(vapply(raw_fit_metrics, is.finite, logical(1L)),
                         ave = is.finite(ave_num), loading_quality = is.finite(loading_quality_raw)),
                       utility_fallbacks = list(fit = list(
                         cfi = if (is.finite(raw_fit_metrics$cfi)) NULL else cfi,
                         tli = if (is.finite(raw_fit_metrics$tli)) NULL else tli,
                         rmsea = if (is.finite(raw_fit_metrics$rmsea)) NULL else rmsea,
                         srmr = if (is.finite(raw_fit_metrics$srmr)) NULL else srmr),
                         ave = if (is.finite(ave_num)) NULL else 0.5,
                         loading_quality = if (is.finite(loading_quality_raw)) NULL else 0.5),
                       cfi_logistic = cfi_logistic, rmsea_logistic = rmsea_logistic, srmr_logistic = srmr_logistic,
                       factor_ave = factor_ave, ave_method = ave_method, ave_warnings = ave_warnings,
                       structure_diagnostics = structure_diagnostics)

  if (!is.null(continuous_utility)) {
    score_decomp$continuous_utility <- continuous_utility
    score_decomp$criterion_specification$role <- "diagnostic"
    score_decomp$component_weights <- NULL
    score_decomp$missing_component_policy <- "required_continuous_component_unavailable_objective_NA"
    score_decomp$objective_schema_version <- continuous_utility$schema
    score_decomp$base_score <- score
    score_decomp$utility_fallbacks <- list()
    score_decomp$htmt_requested_objective_role <- htmt_objective_role
    score_decomp$htmt_objective_role <- "diagnostic"
  }
  if (verbose_decomp && is.null(continuous_utility)) {
    cat("  [ESEM SCORE DECOMPOSITION]\n")
    cat(sprintf("    CFI=%.4f rm_s=%.4f log_s=%.4f | RMSEA=%.4f rm_s=%.4f log_s=%.4f | SRMR=%.4f rm_s=%.4f log_s=%.4f\n",
                cfi, cfi_s, cfi_logistic, rmsea, rmsea_s, rmsea_logistic, srmr, srmr_s, srmr_logistic))
    if (is_unidimensional) {
      cat(sprintf("    AVE=%.4f ave_s=%.4f | LQ=%.4f | HTMT_pen=N/A | Base=%.4f | Final=%.4f\n",
                  ave_num, ave_score, loading_quality, base_score, score))
    } else {
      cat(sprintf("    AVE=%.4f ave_s=%.4f | LQ=%.4f | HTMT_pen=%.4f | Base=%.4f | Final=%.4f\n",
                  ave_num, ave_score, loading_quality, htmt_penalty, base_score, score))
    }
  }

  list(cfi = cfi, tli = tli, rmsea = rmsea, srmr = srmr, ave = ave_num,
       fit_reference_diagnostics = data.frame(
         metric = names(raw_fit_metrics),
         value = unlist(raw_fit_metrics, use.names = FALSE),
         reference = vapply(names(raw_fit_metrics), function(id) cutoffs[[id]] %||% NA_real_, numeric(1L)),
         direction = c(">=", ">=", "<=", "<="),
         met = vapply(names(raw_fit_metrics), function(id) {
           value <- raw_fit_metrics[[id]]; reference <- cutoffs[[id]] %||% NA_real_
           if (!is.finite(value) || !is.finite(reference)) return(NA)
           if (id %in% c("cfi", "tli")) value >= reference else value <= reference
         }, logical(1L)),
         role = "descriptive_reference_not_acceptance_gate"),
       raw_fit_metrics = raw_fit_metrics, raw_loading_quality = loading_quality_raw,
       minimum_assigned_loading_mean_square = ave_num,
       factor_ave = factor_ave, ave_method = ave_method, ave_warnings = ave_warnings,
       ave_indicator_counts = attr(ave, "indicator_counts"),
       ave_unclipped_loading_squares = attr(ave, "unclipped_loading_squares"),
       ave_limiting_factor = attr(ave, "limiting_factor"),
       ave_status = attr(ave, "status"),
       htmt_method = htmt_result$method,
       htmt_max = htmt_result$max_cor, htmt_violations = htmt_result$violations,
       htmt_status = htmt_result$status %||% NA_character_,
       htmt_objective_role = htmt_objective_role,
       htmt_reference_exceeded = htmt_reference_exceeded,
       dimensionality_mode = if (is_unidimensional) "unidimensional" else "multidimensional",
       loading_quality = loading_quality, structure_diagnostics = structure_diagnostics,
       alignment = aligned_solution$diagnostics %||% aligned_solution$mapping,
       continuous_utility = continuous_utility,
       objective_available = is.null(continuous_utility) || isTRUE(continuous_utility$available),
       converged = TRUE, admissible = TRUE, admissibility = admissibility,
       fit_attempt = attr(esem_fit, "semantica_fit_attempt") %||% NA_integer_,
       score = max(0, min(1, score)), score_decomp = score_decomp)
}

build_semantic_reference_n_grid <- function(reference_n_info, n_grid = NULL,
                                            multipliers = c(0.5, 1, 1.5, 2),
                                            min_n = NULL, max_n = NULL) {
  ref_n <- suppressWarnings(as.numeric(reference_n_info$used_n_obs %||% reference_n_info$n_obs))
  p <- suppressWarnings(as.numeric(reference_n_info$p %||% NA_real_))
  lower <- if (!is.null(min_n)) {
    suppressWarnings(as.integer(min_n[1L]))
  } else if (is.finite(p)) {
    as.integer(p) + 3L
  } else {
    5L
  }
  if (!is.finite(lower) || lower < 2L) lower <- 2L
  vals <- if (!is.null(n_grid)) {
    suppressWarnings(as.integer(n_grid))
  } else if (is.finite(ref_n) && ref_n > 1L) {
    suppressWarnings(as.integer(round(ref_n * as.numeric(multipliers))))
  } else {
    integer(0L)
  }
  vals <- sort(unique(vals[is.finite(vals) & vals >= lower]))
  if (!is.null(max_n)) {
    max_n <- suppressWarnings(as.numeric(max_n[1L]))
    if (is.finite(max_n)) vals <- vals[vals <= as.integer(max_n)]
  }
  if (is.finite(ref_n) && ref_n >= lower) vals <- sort(unique(c(vals, as.integer(round(ref_n)))))
  vals
}

evaluate_semantic_n_sensitivity <- function(syntax, cor_matrix, factor_assignment, factors,
                                            n_grid, estimator = "ML", rotation = "geomin",
                                            rotation_args = list(geomin.epsilon = 0.50),
                                            cutoffs = list(cfi = 0.95, tli = 0.95, rmsea = 0.06, srmr = 0.08),
                                            htmt_threshold = 0.85,
                                            score_mode = c("current", "structure_weighted", "continuous_structure", "continuous_reconstruction", "continuous_balanced"),
                                            iter_max = 800L,
                                            sample_cov_rescale = FALSE,
                                            reference_n = NULL,
                                            progress = FALSE,
                                            precomputed_reference = NULL,
                                            cluster = NULL,
                                            on_parallel_error = NULL, bounds = "none",
                                            anchor_store = NULL, anchor_sources = character(),
                                            diagnostic_id = NULL, log_dir = NULL, anchor_required = FALSE) {
  score_mode <- match.arg(score_mode)
  fail <- list(
    available = FALSE,
    n_grid = as.integer(n_grid),
    grid_results = NULL,
    item_stability = NULL,
    summary = NULL,
    note = "Semantic proxy N-sensitivity diagnostic unavailable."
  )
  if (is.null(syntax) || is.null(cor_matrix) || is.null(factor_assignment) ||
      is.null(factors) || length(n_grid) == 0L) {
    return(fail)
  }
  n_grid <- sort(unique(as.integer(n_grid[is.finite(n_grid) & n_grid > nrow(cor_matrix) + 2L])))
  if (length(n_grid) == 0L) return(fail)
  reference_n <- suppressWarnings(as.integer(reference_n[1L]))
  if (length(reference_n) == 0L || !is.finite(reference_n)) reference_n <- NA_integer_
  scalar <- function(x) {
    x <- suppressWarnings(as.numeric(x[1L]))
    if (length(x) == 0L || !is.finite(x)) NA_real_ else x
  }
  precomputed_n <- suppressWarnings(as.integer(precomputed_reference$n_obs %||% NA_integer_))
  precomputed_scored <- precomputed_reference$scored %||% NULL
  precomputed_used <- is.list(precomputed_scored) &&
    any(as.integer(n_grid) == precomputed_n)
  score_anchor <- function(n_obs) {
    if (isTRUE(identical(as.integer(n_obs), precomputed_n)) &&
        is.list(precomputed_scored)) {
      return(precomputed_scored)
    }
    envelope <- run_esem_on_matrix(
      syntax, cor_matrix, n_obs = n_obs, estimator = estimator,
      rotation = rotation, rotation_args = rotation_args,
      iter_max = iter_max, fallback = TRUE,
      sample_cov_rescale = sample_cov_rescale, return_diagnostics = TRUE, bounds = bounds,
      progress = if (is.null(log_dir)) NULL else list(directory = log_dir, stage = "semantic_n_sensitivity", key = as.character(n_obs))
    )
    scored <- extract_and_score_esem(
      envelope$fit, cor_matrix, factor_assignment, factors,
      cutoffs = cutoffs, htmt_threshold = htmt_threshold,
      score_mode = score_mode
    )
    .semantica_attach_esem_rejection(scored, envelope)
  }
  row_from_score <- function(n_obs) {
    rng_before <- if (!is.null(anchor_store)) .semantica_rng_snapshot() else NULL
    source <- unname(anchor_sources[as.character(n_obs)])
    if (length(source) && !is.na(source) && nzchar(source)) {
      cached <- semantica_read_checkpoint(source)
      if (!identical(cached$id, diagnostic_id) || !identical(cached$n_obs, as.integer(n_obs)) ||
          !identical(cached$rng_before, rng_before)) stop("Cached diagnostic anchor identity/RNG differs; no fit was reused.")
      .semantica_rng_restore(cached$rng_after)
      cached$row$cache_hit <- TRUE
      return(cached$row)
    }
    scored <- score_anchor(n_obs)
    sdg <- scored$structure_diagnostics %||% list()
    usable <- isTRUE(scored$converged) && !identical(scored$admissible, FALSE)
    grid_row <- data.frame(
      n_obs = n_obs,
      is_reference_n = is.finite(reference_n) && identical(as.integer(n_obs), reference_n),
      admissible = if (is.null(scored$admissible)) NA else isTRUE(scored$admissible),
      converged = isTRUE(scored$converged), usable = usable,
      fit_references_met = usable &&
        all(c(scalar(scored$cfi) >= cutoffs$cfi, scalar(scored$tli) >= cutoffs$tli,
              scalar(scored$rmsea) <= cutoffs$rmsea, scalar(scored$srmr) <= cutoffs$srmr)),
      cfi = scalar(scored$cfi),
      tli = scalar(scored$tli),
      rmsea = scalar(scored$rmsea),
      srmr = scalar(scored$srmr),
      ave = scalar(scored$ave),
      htmt_max = scalar(scored$htmt_max),
      loading_quality = if (!isTRUE(scored$converged) || identical(scored$admissible, FALSE)) NA_real_ else
        scalar(scored$raw_loading_quality %||% scored$loading_quality),
      score = scalar(scored$score),
      mean_primary_loading = scalar(sdg$mean_primary_loading),
      median_primary_loading = scalar(sdg$median_primary_loading),
      primary_ge_50 = scalar(sdg$primary_ge_50),
      q90_max_cross_loading = scalar(sdg$q90_max_cross_loading),
      correct_dominance = scalar(sdg$correct_dominance),
      simple_structure = scalar(sdg$simple_structure),
      mean_abs_residual = scalar(sdg$mean_abs_residual),
      stringsAsFactors = FALSE
    )
    diag_items <- sdg$item_diagnostics
    item_col <- if (!is.null(diag_items) && "item" %in% names(diag_items)) {
      "item"
    } else if (!is.null(diag_items) && "ID" %in% names(diag_items)) {
      "ID"
    } else {
      NA_character_
    }
    needed <- c("assigned_factor", "dominant_factor", "primary_loading", "max_cross_loading")
    if (!is.null(diag_items) && !is.na(item_col) && all(needed %in% names(diag_items))) {
      item_row <- data.frame(
        n_obs = n_obs,
        item = as.character(diag_items[[item_col]]),
        assigned_factor = as.character(diag_items$assigned_factor),
        dominant_factor = as.character(diag_items$dominant_factor),
        primary_loading = suppressWarnings(as.numeric(diag_items$primary_loading)),
        max_cross_loading = suppressWarnings(as.numeric(diag_items$max_cross_loading)),
        stringsAsFactors = FALSE
      )
    } else {
      item_row <- NULL
    }
    row <- list(grid = grid_row, item = item_row, cache_hit = FALSE, fit_diagnostics = list(
      n_obs = n_obs,
      reused_reference = identical(as.integer(n_obs), precomputed_n) && is.list(precomputed_scored),
      status = scored$solver_status %||% if (isTRUE(scored$converged) &&
        !identical(scored$admissible, FALSE)) "accepted" else "legacy_unavailable",
      rejection_assessment = scored$admissibility,
      solver_records = scored$solver_records %||% list()))
    if (!is.null(anchor_store)) .semantica_optional_checkpoint(list(id = diagnostic_id, n_obs = as.integer(n_obs),
      rng_before = rng_before, rng_after = .semantica_rng_snapshot(), row = row),
      file.path(anchor_store, paste0("anchor-", n_obs, ".rds")), required = anchor_required)
    row
  }
  if (!is.null(cluster) && length(n_grid) > 1L) {
    row_worker <- function(n_obs) {
      evaluator <- row_from_score
      # A source checkout may coexist with an older installed namespace.
      # Bind the same current helpers already exported for search/archive fits.
      if (exists("extract_and_score_esem", envir = .GlobalEnv, inherits = FALSE)) {
        helpers <- environment(get("extract_and_score_esem", envir = .GlobalEnv, inherits = FALSE))
        context <- new.env(parent = environment(evaluator))
        for (name in ls(helpers, all.names = TRUE)) context[[name]] <- get(name, helpers, inherits = FALSE)
        context$score_anchor <- score_anchor; environment(context$score_anchor) <- context
        environment(evaluator) <- context
      }
      evaluator(n_obs)
    }
    rows <- .semantica_par_lapply_lb_or_serial(
      cluster, as.list(n_grid), row_worker,
      serial_fun = row_from_score,
      on_parallel_error = on_parallel_error
    )
  } else {
    rows <- vector("list", length(n_grid))
    progress_bar <- .semantica_progress_start(
      length(n_grid),
      "[SEMANTIC N] Reference-N sensitivity refits",
      progress
    )
    on.exit(.semantica_progress_close(progress_bar), add = TRUE)
    for (idx in seq_along(n_grid)) {
      rows[[idx]] <- row_from_score(n_grid[idx])
      .semantica_progress_update(progress_bar, idx)
    }
  }
  grid_rows <- lapply(rows, `[[`, "grid")
  item_rows <- lapply(rows, `[[`, "item")
  grid_df <- do.call(rbind, grid_rows)
  fit_diagnostics <- stats::setNames(lapply(rows, `[[`, "fit_diagnostics"), as.character(n_grid))
  # Aggregate in the coordinator; worker exports need no new warning helpers.
  warning_events <- do.call(rbind, c(list(.semantica_warning_events()),
    lapply(fit_diagnostics, function(x) if (isTRUE(x$reused_reference)) NULL else
      .semantica_solver_warning_events(x$solver_records, "semantic_n_sensitivity", as.character(x$n_obs)))))
  item_long <- do.call(rbind, item_rows[!vapply(item_rows, is.null, logical(1L))])
  item_stability <- NULL
  if (!is.null(item_long) && nrow(item_long) > 0L) {
    items <- unique(item_long$item)
    item_stability <- do.call(rbind, lapply(items, function(item) {
      rows <- item_long[item_long$item == item, , drop = FALSE]
      primary <- rows$primary_loading[is.finite(rows$primary_loading)]
      cross <- rows$max_cross_loading[is.finite(rows$max_cross_loading)]
      dom <- rows$dominant_factor[!is.na(rows$dominant_factor) & nzchar(rows$dominant_factor)]
      dom_tab <- if (length(dom) > 0L) table(dom) else integer(0L)
      data.frame(
        item = item,
        assigned_factor = rows$assigned_factor[1L],
        successful_n = length(unique(rows$n_obs)),
        dominant_factor_agreement = if (length(dom_tab) > 0L) max(dom_tab) / sum(dom_tab) else NA_real_,
        assigned_dominance_rate = if (length(dom) > 0L) mean(dom == rows$assigned_factor[1L]) else NA_real_,
        primary_loading_min = if (length(primary) > 0L) min(primary) else NA_real_,
        primary_loading_max = if (length(primary) > 0L) max(primary) else NA_real_,
        primary_loading_range = if (length(primary) > 0L) diff(range(primary)) else NA_real_,
        max_cross_loading_range = if (length(cross) > 0L) diff(range(cross)) else NA_real_,
        stringsAsFactors = FALSE
      )
    }))
  }
  ok <- grid_df[grid_df$usable, , drop = FALSE]
  score_range <- if (nrow(ok) > 0L && any(is.finite(ok$score))) diff(range(ok$score, na.rm = TRUE)) else NA_real_
  rmsea_range <- if (nrow(ok) > 0L && any(is.finite(ok$rmsea))) diff(range(ok$rmsea, na.rm = TRUE)) else NA_real_
  is_unidimensional <- length(unique(as.character(factors))) == 1L
  dominance_floor <- if (!is_unidimensional && !is.null(item_stability) && any(is.finite(item_stability$dominant_factor_agreement))) {
    min(item_stability$dominant_factor_agreement, na.rm = TRUE)
  } else NA_real_
  primary_range_median <- if (!is.null(item_stability) && any(is.finite(item_stability$primary_loading_range))) {
    stats::median(item_stability$primary_loading_range, na.rm = TRUE)
  } else NA_real_
  list(
    available = TRUE, status = "completed",
    execution = list(new_fit_count = sum(vapply(rows, function(x) !isTRUE(x$cache_hit) && !isTRUE(x$fit_diagnostics$reused_reference), logical(1L))),
      reused_fit_count = sum(vapply(rows, function(x) isTRUE(x$cache_hit) && !isTRUE(x$fit_diagnostics$reused_reference), logical(1L))),
      reused_anchor_count = sum(vapply(rows, function(x) isTRUE(x$cache_hit), logical(1L)))),
    n_grid = n_grid,
    matrix_fingerprint = .semantica_object_md5(cor_matrix),
    model_fingerprint = .semantica_object_md5(list(syntax, estimator, rotation, rotation_args, bounds)),
    grid_policy = "declared_before_refits_no_pass_seeking",
    grid_results = grid_df,
    fit_diagnostics = fit_diagnostics,
    warning_events = warning_events,
    item_long = item_long,
    item_stability = item_stability,
    summary = list(
      successful_fits = nrow(ok),
      requested_fits = length(n_grid),
      refitted_anchors = length(n_grid) - as.integer(isTRUE(precomputed_used)),
      reused_reference_fit = isTRUE(precomputed_used),
      score_range = score_range,
      rmsea_range = rmsea_range,
      dominant_factor_agreement_floor = dominance_floor,
      median_primary_loading_range = primary_range_median,
      dimensionality_mode = if (is_unidimensional) "unidimensional" else "multidimensional",
      structurally_stable = if (is_unidimensional && is.finite(primary_range_median)) {
        # Dominant-factor agreement is vacuous with one factor; retain the
        # existing loading-range stability criterion without inventing a new
        # one-factor cutoff.
        primary_range_median <= 0.10
      } else if (is.finite(dominance_floor) && is.finite(primary_range_median)) {
        dominance_floor >= 0.80 && primary_range_median <= 0.10
      } else NA
    ),
    dimensionality_mode = if (is_unidimensional) "unidimensional" else "multidimensional",
    score_mode = score_mode,
    sample_cov_rescale = isTRUE(sample_cov_rescale),
    note = if (is_unidimensional) {
      "N-sensitivity scores the selected one-factor semantic-proxy model over reference-N anchors, reusing the already fitted reference anchor when available; dominant-factor agreement is not used because it is vacuous with one factor. This does not estimate respondent sample size."
    } else {
      "N-sensitivity scores the selected semantic-proxy ESEM over reference-N anchors, reusing the already fitted reference anchor when available; it does not estimate respondent sample size."
    }
  )
}

# =================================================================
# 8, 9, 10  SEMANTIC INDEX, DUPLICATE CHECK, DIVERSITY FILTER
# =================================================================
estimate_within_similarity_targets <- function(
    list_items, cosine_sim_matrix, factors, within_similarity_target = NULL,
    redundancy_threshold = 0.85, within_similarity_band = 0.08,
    method = c("nonredundant_median", "legacy_q40")) {
  method <- match.arg(method)
  redundancy_threshold <- as.numeric(redundancy_threshold[1L])
  within_similarity_band <- as.numeric(within_similarity_band[1L])
  if (!is.finite(redundancy_threshold) || redundancy_threshold <= -1 || redundancy_threshold > 1) {
    stop("'redundancy_threshold' must be finite and in (-1, 1].")
  }
  if (!is.finite(within_similarity_band) || within_similarity_band < 0 || within_similarity_band >= 2) {
    stop("'within_similarity_band' must be finite and in [0, 2).")
  }

  if (!is.null(within_similarity_target)) {
    target <- within_similarity_target
    if (length(target) == 1L) {
      target <- stats::setNames(rep(as.numeric(target), length(factors)), factors)
    }
    if (!is.null(names(target)) && any(nzchar(names(target)))) {
      target <- as.numeric(target[factors])
    } else {
      target <- as.numeric(rep_len(target, length(factors)))
    }
    names(target) <- factors
    if (any(!is.finite(target)) || any(target < -1 | target > 1)) {
      stop("'within_similarity_target' must contain finite cosine-scale values between -1 and 1.")
    }
    attr(target, "method") <- "user_supplied"
    attr(target, "source") <- stats::setNames(rep("user_supplied", length(factors)), factors)
    return(target)
  }

  target <- stats::setNames(rep(NA_real_, length(factors)), factors)
  source <- stats::setNames(rep(NA_character_, length(factors)), factors)
  for (f in factors) {
    f_items <- intersect(list_items[[f]], rownames(cosine_sim_matrix))
    if (length(f_items) < 2L) next
    block <- cosine_sim_matrix[f_items, f_items, drop = FALSE]
    sims <- block[lower.tri(block)]
    sims <- sims[is.finite(sims)]
    if (!length(sims)) next

    if (identical(method, "legacy_q40")) {
      target[f] <- as.numeric(stats::quantile(
        sims, probs = 0.40, na.rm = TRUE, names = FALSE
      ))
      target[f] <- min(max(target[f], 0.25), 0.55)
      source[f] <- "legacy_q40_clamped_0.25_0.55"
      next
    }

    # The default target is the typical *nonredundant* within-factor relation
    # in the user's own pool/model. This keeps the target on the geometry of
    # the configured embedding model instead of imposing a universal .55 cap.
    nonredundant <- sims[sims < redundancy_threshold]
    if (length(nonredundant) >= 2L) {
      target[f] <- stats::median(nonredundant, na.rm = TRUE)
      source[f] <- "median_nonredundant_within_pool"
    } else if (length(nonredundant) == 1L) {
      target[f] <- nonredundant[1L]
      source[f] <- "single_nonredundant_within_pair"
    } else {
      # If every within-factor pair already exceeds the declared redundancy
      # threshold, the pool itself provides no nonredundant target. Pull the
      # target just inside the user/profile-defined redundancy boundary using
      # the configured tolerance band rather than a model-invariant constant.
      target[f] <- redundancy_threshold - max(within_similarity_band / 2, sqrt(.Machine$double.eps))
      source[f] <- "redundancy_boundary_fallback"
    }
    target[f] <- min(1, max(-1, target[f]))
  }

  # Factors with too few usable pairs borrow the median target from factors
  # that were estimable. Only if none are estimable do we fall back to a
  # conservative value derived from the declared redundancy boundary.
  missing <- !is.finite(target)
  if (any(missing)) {
    available <- target[is.finite(target)]
    fallback <- if (length(available)) {
      stats::median(available)
    } else {
      redundancy_threshold - max(within_similarity_band / 2, sqrt(.Machine$double.eps))
    }
    target[missing] <- min(1, max(-1, fallback))
    source[missing] <- if (length(available)) "borrowed_pool_median" else "redundancy_boundary_fallback"
  }
  attr(target, "method") <- method
  attr(target, "source") <- source
  target
}

# Robust target-centered loss used only when comparative between-factor evidence
# is unavailable. The transition point is the already-declared cohesion band,
# so this adds no free tuning parameter: deviations are quadratic near the
# target and linear beyond the band. The returned loss remains on the original
# cosine-similarity scale.
.semantica_huber_target_loss <- function(observed, target, delta) {
  observed <- suppressWarnings(as.numeric(observed[1L]))
  target <- suppressWarnings(as.numeric(target[1L]))
  delta <- suppressWarnings(as.numeric(delta[1L]))
  if (!is.finite(observed) || !is.finite(target)) return(NA_real_)
  if (!is.finite(delta) || delta <= 0) delta <- sqrt(.Machine$double.eps)
  d <- abs(observed - target)
  if (d <= delta) 0.5 * d^2 / delta else d - 0.5 * delta
}

# Resolve the expensive ESEM checkpoint cadence. Advanced/full-pipeline use
# remains adaptive by default for backward compatibility. The casual fast
# preset can request an exact fixed cadence; standard and full use the same
# entropy-responsive schedule to allocate structural checks where search
# uncertainty remains highest.
.semantica_resolve_esem_interval <- function(esem_every, pheromone_entropy,
                                              mode = c("adaptive", "fixed")) {
  mode <- match.arg(mode)
  esem_every <- .semantica_assert_positive_integer(
    esem_every, "esem_every", condition_class = "semantica_error_input"
  )
  if (identical(mode, "fixed")) return(esem_every)
  ph <- suppressWarnings(as.numeric(pheromone_entropy[1L]))
  if (!is.finite(ph)) ph <- 1
  as.integer(max(1L, floor(esem_every / 2L), as.integer(round(esem_every * ph))))
}

# Progress-only numeric formatting. Preserve familiar fixed decimals for ordinary
# values, but use scientific notation for nonzero values that would otherwise
# round to zero and obscure objective resolution. This never changes scoring.
# Presentation only. The configured cadence is not a fit-event count.
.semantica_search_reporting <- function(content_first, search_esem, search_pfa,
    fast_esem = FALSE, stage = NULL, interval = NULL) {
  objective <- if (content_first) "content-first utility" else if (search_esem) {
    if (fast_esem) "fast ESEM search; full final evaluation" else "full ESEM search and final evaluation"
  } else if (search_pfa) "semantic+PFA" else "semantic-only"
  list(objective = objective, stage = if (content_first) "content-first" else stage,
    cadence = if (search_esem) paste("ESEM search cadence:", interval) else "ESEM search: off",
    final_scope = if (content_first)
      "Preserve the content-first archive decision; required internal selected-form ESEM is post-selection and descriptive."
    else NULL)
}

.semantica_format_progress_number <- function(x, digits = 4L) {
  x <- suppressWarnings(as.numeric(x[1L]))
  digits <- suppressWarnings(as.integer(digits[1L]))
  if (!is.finite(x)) return("NA")
  if (!is.finite(digits) || digits < 1L) digits <- 4L
  threshold <- 10^(-digits)
  if (x != 0 && abs(x) < threshold) {
    formatC(x, format = "e", digits = max(2L, digits - 1L))
  } else {
    formatC(x, format = "f", digits = digits)
  }
}

.compute_semantic_sim_index_legacy <- function(sim_matrix, selected_items, factor_assignment, factors,
                                          redundancy_threshold = 0.85, sigmoid_center = 0.15,
                                          sigmoid_steepness = 10, within_similarity_target = NULL,
                                          within_similarity_band = 0.08,
                                          within_similarity_weight = 1.15,
                                          between_similarity_weight = 1.00,
                                          expected_factor_relations = NULL,
                                          nomological_weight = 0) {
  within_blocks <- vector("list", length(factors))
  between_blocks <- vector("list", length(factors))
  within_losses <- numeric(0L)
  within_factor_losses <- numeric(0L)
  within_factor_means <- numeric(0L)
  within_factor_q90 <- numeric(0L)
  n_within <- 0L
  n_between <- 0L
  safe_fz <- function(x) fisherz(pmin(pmax(x, -0.9999), 0.9999))
  target_for <- function(f) {
    if (is.null(within_similarity_target)) return(0.35)
    if (!is.null(names(within_similarity_target)) && f %in% names(within_similarity_target)) {
      val <- as.numeric(within_similarity_target[[f]])
    } else {
      val <- as.numeric(within_similarity_target[1L])
    }
    if (!is.finite(val)) 0.35 else val
  }
  within_similarity_band <- as.numeric(within_similarity_band)
  if (!is.finite(within_similarity_band) || within_similarity_band <= 0) within_similarity_band <- 0.08
  is_unidimensional <- length(factors) == 1L

  for (f in factors) {
    f_items <- names(factor_assignment[factor_assignment == f])
    if (length(f_items) < 2L) next
    sub <- sim_matrix[f_items, f_items, drop = FALSE]; lt <- sub[lower.tri(sub)]
    n_within <- n_within + 1L
    within_blocks[[n_within]] <- lt

    f_mean <- if (length(lt) > 0L) fisherz_inv(mean(safe_fz(lt))) else 0
    f_q90 <- if (length(lt) > 0L) as.numeric(stats::quantile(lt, 0.90, na.rm = TRUE, names = FALSE)) else 0
    target <- target_for(f)
    low_edge <- target - within_similarity_band
    high_edge <- min(redundancy_threshold, target + within_similarity_band)
    low_coherence_loss <- max(0, low_edge - f_mean)
    high_redundancy_loss <- max(0, f_mean - high_edge)
    q90_redundancy_loss <- max(0, f_q90 - min(redundancy_threshold, high_edge + within_similarity_band))
    if (is_unidimensional) {
      # A one-factor model has no between-factor discrimination term. A flat
      # acceptable band would therefore make many candidate forms exactly tied.
      # Use a Huber target loss centred on the empirically estimated
      # non-redundant target: this supplies ranking resolution without turning
      # cohesion into a quantity to maximize. The existing band is the Huber
      # transition point, and q90 still guards distributional redundancy.
      target_center_loss <- .semantica_huber_target_loss(
        observed = f_mean, target = target, delta = within_similarity_band
      )
      f_loss <- target_center_loss + 0.5 * q90_redundancy_loss
    } else {
      # Preserve the established multidimensional band-violation objective.
      f_loss <- 2.0 * low_coherence_loss + high_redundancy_loss + 0.5 * q90_redundancy_loss
    }
    within_losses <- c(within_losses, f_loss)
    within_factor_losses[f] <- f_loss
    within_factor_means[f] <- f_mean
    within_factor_q90[f] <- f_q90

    other_items <- setdiff(selected_items, f_items)
    if (length(other_items) > 0L) {
      cross <- sim_matrix[f_items, other_items, drop = FALSE]
      n_between <- n_between + 1L
      between_blocks[[n_between]] <- as.vector(cross)
    }
  }
  within_sims <- if (n_within > 0L) unlist(within_blocks[seq_len(n_within)], use.names = FALSE) else numeric(0L)
  between_sims <- if (n_between > 0L) unlist(between_blocks[seq_len(n_between)], use.names = FALSE) else numeric(0L)
  mean_within <- if (length(within_sims) > 0L) fisherz_inv(mean(safe_fz(within_sims))) else NA_real_
  mean_between <- if (length(between_sims) > 0L) fisherz_inv(mean(safe_fz(between_sims))) else NA_real_
  q_within <- if (length(within_sims) > 0L) as.numeric(stats::quantile(within_sims, 0.90, na.rm = TRUE, names = FALSE)) else NA_real_
  q_between <- if (length(between_sims) > 0L) as.numeric(stats::quantile(between_sims, 0.90, na.rm = TRUE, names = FALSE)) else NA_real_

  # Within-factor similarity is treated as a target band, not a quantity to
  # minimize without bound. This keeps item wording nonredundant while preserving
  # enough monotrait coherence for reflective scale development.
  within_burden <- if (length(within_losses) > 0L) {
    0.70 * mean(within_losses, na.rm = TRUE) + 0.30 * max(within_losses, na.rm = TRUE)
  } else 0
  between_burden <- if (length(between_sims) > 0L) 0.70 * mean_between + 0.30 * q_between else NA_real_
  # Normalize only by evidence components that actually exist. In a one-factor
  # model there is no between-factor term; dividing by a dormant between-factor
  # weight would artificially make the semantic loss look smaller.
  active_within <- length(within_sims) > 0L
  active_between <- length(between_sims) > 0L
  active_weight <- (if (active_within) within_similarity_weight else 0) +
    (if (active_between) between_similarity_weight else 0)
  if (!is.finite(active_weight) || active_weight <= 0) active_weight <- 1
  similarity_index <- (
    (if (active_within) within_similarity_weight * within_burden else 0) +
      (if (active_between) between_similarity_weight * between_burden else 0)
  ) / active_weight

  # Optional theory-alignment term. Expected relations are interpreted
  # in the semantic-similarity domain, not as empirical latent-factor
  # correlations. A non-zero weight is an explicit hypothesis that requires
  # external calibration before substantive interpretation.
  observed_factor_relations <- matrix(NA_real_, length(factors), length(factors),
                                      dimnames = list(factors, factors))
  diag(observed_factor_relations) <- 1
  if (length(factors) >= 2L) {
    for (ii in seq_len(length(factors) - 1L)) {
      for (jj in (ii + 1L):length(factors)) {
        a <- names(factor_assignment[factor_assignment == factors[ii]])
        b <- names(factor_assignment[factor_assignment == factors[jj]])
        if (length(a) == 0L || length(b) == 0L) next
        vals <- as.vector(sim_matrix[a, b, drop = FALSE])
        vals <- vals[is.finite(vals)]
        if (length(vals) == 0L) next
        v <- fisherz_inv(mean(safe_fz(vals)))
        observed_factor_relations[ii, jj] <- v
        observed_factor_relations[jj, ii] <- v
      }
    }
  }
  nomological_loss <- NA_real_
  nomological_weight <- suppressWarnings(as.numeric(nomological_weight[1L]))
  if (!is.finite(nomological_weight)) nomological_weight <- 0
  nomological_weight <- max(0, min(1, nomological_weight))
  if (!is.null(expected_factor_relations) && nomological_weight > 0) {
    er <- tryCatch(as.matrix(expected_factor_relations), error = function(e) NULL)
    if (!is.null(er)) {
      if (!is.null(rownames(er)) && !is.null(colnames(er)) &&
          all(factors %in% rownames(er)) && all(factors %in% colnames(er))) {
        er <- er[factors, factors, drop = FALSE]
      } else if (!all(dim(er) == c(length(factors), length(factors)))) {
        er <- NULL
      }
    }
    if (!is.null(er)) {
      idx <- upper.tri(er) & is.finite(er) & is.finite(observed_factor_relations)
      if (any(idx)) {
        # Absolute deviation is bounded to [0, 2] and rescaled to [0, 1].
        nomological_loss <- mean(pmin(abs(observed_factor_relations[idx] - er[idx]), 2) / 2)
        similarity_index <- (1 - nomological_weight) * similarity_index +
          nomological_weight * nomological_loss
      }
    }
  }

  max_within <- if (length(within_sims) > 0L) max(within_sims, na.rm = TRUE) else NA_real_
  max_between <- if (length(between_sims) > 0L) max(between_sims, na.rm = TRUE) else NA_real_
  redundancy_penalty <- 0
  if (length(within_sims) > 0L && max_within > redundancy_threshold) {
    redundancy_penalty <- redundancy_penalty + (max_within - redundancy_threshold) * 2.5
  }
  if (length(between_sims) > 0L && max_between > redundancy_threshold) {
    redundancy_penalty <- redundancy_penalty + (max_between - redundancy_threshold) * 2.5
  }

  raw_index <- similarity_index + redundancy_penalty
  z <- sigmoid_steepness * (raw_index - sigmoid_center)
  z <- pmin(pmax(z, -60), 60)
  sigmoid_score <- 1 / (1 + exp(z))
  list(
    sem_score = sigmoid_score,
    discrimination = -similarity_index,
    similarity_index = similarity_index,
    mean_within = mean_within,
    mean_between = mean_between,
    q90_within = q_within,
    q90_between = q_between,
    within_target = within_similarity_target,
    within_target_band = within_similarity_band,
    within_target_loss = within_burden,
    within_factor_target_loss = within_factor_losses,
    within_factor_means = within_factor_means,
    within_factor_q90 = within_factor_q90,
    within_target_loss_mode = if (is_unidimensional) "huber_target_centered" else "band_violation",
    max_within = max_within,
    max_between = max_between,
    redundancy_penalty = redundancy_penalty,
    observed_factor_relations = observed_factor_relations,
    expected_factor_relations = expected_factor_relations,
    nomological_loss = nomological_loss,
    nomological_weight = nomological_weight,
    evidence_components = c(within = active_within, between = active_between),
    dimensionality_mode = if (length(factors) == 1L) "unidimensional" else "multidimensional",
    raw_index = raw_index
  )
}


.semantica_robust_relative_gap <- function(within, between) {
  within <- as.numeric(within); between <- as.numeric(between)
  within <- within[is.finite(within)]; between <- between[is.finite(between)]
  fail <- list(
    stochastic_superiority = NA_real_, rank_component = NA_real_,
    median_within = NA_real_, median_between = NA_real_, median_gap = NA_real_,
    robust_scale = NA_real_, standardized_gap = NA_real_, gap_component = NA_real_,
    conservative_score = NA_real_
  )
  if (!length(within) || !length(between)) return(fail)
  A <- .semantica_stochastic_superiority_vectors(within, between)
  med_w <- stats::median(within); med_b <- stats::median(between)
  gap <- med_w - med_b
  all_vals <- c(within, between)
  scale <- suppressWarnings(stats::IQR(all_vals, na.rm = TRUE, type = 8))
  if (!is.finite(scale) || scale <= sqrt(.Machine$double.eps)) {
    scale <- suppressWarnings(stats::mad(all_vals, center = stats::median(all_vals), constant = 1, na.rm = TRUE))
  }
  if (!is.finite(scale) || scale <= sqrt(.Machine$double.eps)) {
    rr <- range(all_vals, na.rm = TRUE)
    scale <- diff(rr)
  }
  if (!is.finite(scale) || scale <= sqrt(.Machine$double.eps)) scale <- NA_real_
  z_gap <- if (is.finite(scale)) gap / scale else if (is.finite(gap) && abs(gap) <= sqrt(.Machine$double.eps)) 0 else NA_real_
  rank_component <- if (is.finite(A)) max(0, min(1, 2 * (A - 0.5))) else NA_real_
  positive_gap <- if (is.finite(z_gap)) max(0, z_gap) else NA_real_
  # A one-robust-spread separation maps to 0.5 and larger separations approach
  # one asymptotically. This transform is dimensionless and introduces no
  # embedding-model-specific cosine cutoff.
  gap_component <- if (is.finite(positive_gap)) positive_gap / (1 + positive_gap) else NA_real_
  conservative <- if (is.finite(rank_component) && is.finite(gap_component)) {
    min(rank_component, gap_component)
  } else NA_real_
  list(
    stochastic_superiority = A,
    rank_component = rank_component,
    median_within = med_w,
    median_between = med_b,
    median_gap = gap,
    robust_scale = scale,
    standardized_gap = z_gap,
    gap_component = gap_component,
    conservative_score = conservative
  )
}

.semantica_relative_semantic_components <- function(sim_matrix, factor_assignment, factors,
    comparison_reference = NULL) {
  pv <- .semantica_semantic_pair_vectors(sim_matrix, factor_assignment)
  global <- if (is.null(comparison_reference)) .semantica_robust_relative_gap(pv$within, pv$between) else
    .semantica_fixed_comparison_gap(pv$within, comparison_reference$between_reference$global, comparison_reference$global)
  factor_rows <- lapply(factors, function(f) {
    own <- names(factor_assignment[factor_assignment == f])
    other <- names(factor_assignment[factor_assignment != f])
    within <- numeric(0L)
    if (length(own) >= 2L) {
      block <- sim_matrix[own, own, drop = FALSE]
      within <- block[lower.tri(block)]
    }
    between <- if (length(own) && length(other)) as.numeric(sim_matrix[own, other, drop = FALSE]) else numeric(0L)
    z <- if (is.null(comparison_reference)) .semantica_robust_relative_gap(within, between) else
      .semantica_fixed_comparison_gap(within, comparison_reference$between_reference$by_factor[[f]],
        comparison_reference$factor_table[match(f, comparison_reference$factor_table$factor), ])
    data.frame(
      factor = f,
      stochastic_superiority = z$stochastic_superiority,
      rank_component = z$rank_component,
      median_within = z$median_within,
      median_between = z$median_between,
      median_gap = z$median_gap,
      robust_scale = z$robust_scale,
      standardized_gap = z$standardized_gap,
      gap_component = z$gap_component,
      relative_score = z$conservative_score,
      stringsAsFactors = FALSE
    )
  })
  factor_table <- do.call(rbind, factor_rows)
  factor_scores <- factor_table$relative_score[is.finite(factor_table$relative_score)]
  weakest <- if (length(factor_scores)) min(factor_scores) else NA_real_
  aggregate <- if (is.finite(global$conservative_score) && is.finite(weakest)) {
    # A conservative conjunctive rule avoids an arbitrary compensatory weight:
    # the scale cannot score above either its global separation or its weakest
    # intended factor's separation.
    min(global$conservative_score, weakest)
  } else global$conservative_score
  list(global = global, factor_table = factor_table,
       weakest_factor_score = weakest, aggregate_score = aggregate)
}

.semantica_relative_cohesion_guard <- function(relative, factors,
                                                within_similarity_target = NULL,
                                                within_similarity_band = 0.08,
                                                lower_only = FALSE) {
  # In the relative semantic objective, adaptive raw-cosine targets are a
  # *guard* rather than a quality definition.  Compute that guard directly on
  # each factor's median within-factor similarity so that a common additive
  # shift in the representation and its declared target leaves the guard
  # unchanged.  Redundancy is handled separately by the duplicate penalty,
  # avoiding reintroduction of a provider-specific absolute cosine threshold.
  band <- suppressWarnings(as.numeric(within_similarity_band[1L]))
  if (!is.finite(band) || band <= 0) band <- 0.08
  tab <- relative$factor_table
  if (is.null(tab) || !nrow(tab) || is.null(within_similarity_target)) {
    return(list(overall = 1, per_factor = stats::setNames(rep(1, length(factors)), factors),
                loss = stats::setNames(rep(0, length(factors)), factors)))
  }

  target_for <- function(f) {
    if (!is.null(names(within_similarity_target)) && f %in% names(within_similarity_target)) {
      val <- suppressWarnings(as.numeric(within_similarity_target[[f]]))
    } else {
      val <- suppressWarnings(as.numeric(within_similarity_target[1L]))
    }
    if (is.finite(val)) val else NA_real_
  }

  guards <- losses <- stats::setNames(rep(1, length(factors)), factors)
  losses[] <- 0
  for (f in factors) {
    row <- tab[tab$factor == f, , drop = FALSE]
    observed <- if (nrow(row)) suppressWarnings(as.numeric(row$median_within[1L])) else NA_real_
    target <- target_for(f)
    if (!is.finite(observed) || !is.finite(target)) next
    loss <- max(0, (if (lower_only) target - observed else abs(observed - target)) - band)
    losses[[f]] <- loss
    guards[[f]] <- 1 / (1 + loss / band)
  }
  finite_guards <- guards[is.finite(guards)]
  list(
    overall = if (length(finite_guards)) min(finite_guards) else 1,
    per_factor = guards,
    loss = losses
  )
}

compute_semantic_sim_index_v2 <- function(sim_matrix, selected_items, factor_assignment, factors,
                                          redundancy_threshold = 0.85, sigmoid_center = 0.15,
                                          sigmoid_steepness = 10, within_similarity_target = NULL,
                                          within_similarity_band = 0.08,
                                          within_similarity_weight = 1.15,
                                          between_similarity_weight = 1.00,
                                          expected_factor_relations = NULL,
                                          nomological_weight = 0,
                                          semantic_objective_mode = c("relative_conservative", "legacy_target_burden"),
                                          semantic_reference = NULL, semantic_cohesion_guard = NULL) {
  semantic_objective_mode <- match.arg(semantic_objective_mode)
  semantic_policy <- .semantica_resolve_semantic_policy(
    gap_reference = if (is.null(semantic_reference)) "candidate" else
      semantic_reference$gap_reference %||% "admitted_pool",
    cohesion_guard = semantic_cohesion_guard %||%
      if (is.null(semantic_reference)) "two_sided" else "lower_only")
  if ((semantic_policy$gap_reference != "candidate" || semantic_policy$cohesion_guard != "two_sided") &&
      (length(factors) < 2L || semantic_objective_mode != "relative_conservative"))
    stop("Independent semantic policies require at least two domains and relative_conservative scoring.")
  legacy <- .compute_semantic_sim_index_legacy(
    sim_matrix = sim_matrix,
    selected_items = selected_items,
    factor_assignment = factor_assignment,
    factors = factors,
    redundancy_threshold = redundancy_threshold,
    sigmoid_center = sigmoid_center,
    sigmoid_steepness = sigmoid_steepness,
    within_similarity_target = within_similarity_target,
    within_similarity_band = within_similarity_band,
    within_similarity_weight = within_similarity_weight,
    between_similarity_weight = between_similarity_weight,
    expected_factor_relations = expected_factor_relations,
    nomological_weight = nomological_weight
  )
  is_unidimensional <- length(factors) == 1L || !isTRUE(legacy$evidence_components[["between"]])
  if (is_unidimensional || identical(semantic_objective_mode, "legacy_target_burden")) {
    legacy$semantic_objective_mode <- if (is_unidimensional) "target_centered_unidimensional" else "legacy_target_burden"
    legacy$relative_discrimination_score <- NA_real_
    legacy$relative_discrimination <- NULL
    legacy$legacy_similarity_index <- legacy$similarity_index
    return(legacy)
  }

  relative <- .semantica_relative_semantic_components(sim_matrix, factor_assignment, factors)
  if (!is.null(semantic_reference))
    relative <- .semantica_apply_semantic_reference(relative, semantic_reference, sim_matrix, factor_assignment)
  core <- relative$aggregate_score
  if (!is.finite(core)) core <- 0
  cohesion <- .semantica_relative_cohesion_guard(
    relative = relative,
    factors = factors,
    within_similarity_target = within_similarity_target,
    within_similarity_band = within_similarity_band,
    lower_only = semantic_policy$cohesion_guard == "lower_only"
  )
  cohesion_guard <- cohesion$overall

  nomological_guard <- 1
  if (is.finite(legacy$nomological_loss %||% NA_real_) &&
      is.finite(legacy$nomological_weight %||% NA_real_) && legacy$nomological_weight > 0) {
    nomological_guard <- max(0, 1 - legacy$nomological_weight * legacy$nomological_loss)
  }
  sem_score <- max(0, min(1, core * cohesion_guard * nomological_guard))

  legacy$legacy_sem_score <- legacy$sem_score
  legacy$legacy_similarity_index <- legacy$similarity_index
  legacy$semantic_objective_mode <- "relative_conservative"
  legacy$sem_score <- sem_score
  legacy$relative_discrimination_score <- core
  legacy$relative_discrimination <- relative
  legacy$signed_guidance <- .semantica_signed_guidance(relative)
  if (!is.null(semantic_reference)) {
    legacy$semantic_reference_id <- semantic_reference$id
  }
  legacy$semantic_reference_policy <- semantic_policy$id
  legacy$semantic_policy <- semantic_policy
  legacy$semantic_evidence_available <- is.finite(relative$aggregate_score)
  legacy$stochastic_superiority <- relative$global$stochastic_superiority
  legacy$robust_median_gap <- relative$global$median_gap
  legacy$robust_gap_scale <- relative$global$robust_scale
  legacy$standardized_robust_gap <- relative$global$standardized_gap
  legacy$rank_discrimination_component <- relative$global$rank_component
  legacy$gap_discrimination_component <- relative$global$gap_component
  legacy$weakest_factor_relative_score <- relative$weakest_factor_score
  legacy$cohesion_guard <- cohesion_guard
  legacy$cohesion_guard_by_factor <- cohesion$per_factor
  legacy$relative_within_target_loss <- cohesion$loss
  legacy$nomological_guard <- nomological_guard
  # Compatibility loss orientation: lower is better. The raw adaptive-target
  # burden is retained separately above and no longer defines multidimensional
  # semantic quality.
  legacy$similarity_index <- 1 - sem_score
  legacy$discrimination <- sem_score
  legacy$raw_index <- 1 - sem_score
  legacy$within_target_role <- "cohesion_guard_not_primary_quality"
  legacy
}

mean_semantic_similarity_by_factor <- function(cos_mat, items, factor_assignment, factors,
                                               type = c("within", "between")) {
  type <- match.arg(type)
  if (is.null(cos_mat) || is.null(items) || is.null(factor_assignment)) return(NA_real_)
  items <- intersect(as.character(items), rownames(cos_mat))
  if (length(items) == 0L) return(NA_real_)
  factor_assignment <- factor_assignment[intersect(names(factor_assignment), items)]
  factors <- factors[factors %in% unique(factor_assignment)]
  if (length(factors) == 0L) return(NA_real_)

  sim_blocks <- vector("list", length(factors) * max(1L, length(factors)))
  n_blocks <- 0L
  if (type == "within") {
    for (f in factors) {
      f_items <- intersect(names(factor_assignment[factor_assignment == f]), items)
      if (length(f_items) < 2L) next
      sub <- cos_mat[f_items, f_items, drop = FALSE]
      n_blocks <- n_blocks + 1L
      sim_blocks[[n_blocks]] <- sub[lower.tri(sub)]
    }
  } else if (length(factors) >= 2L) {
    for (i in seq_len(length(factors) - 1L)) {
      for (j in (i + 1L):length(factors)) {
        i_items <- intersect(names(factor_assignment[factor_assignment == factors[i]]), items)
        j_items <- intersect(names(factor_assignment[factor_assignment == factors[j]]), items)
        if (length(i_items) == 0L || length(j_items) == 0L) next
        n_blocks <- n_blocks + 1L
        sim_blocks[[n_blocks]] <- as.vector(cos_mat[i_items, j_items, drop = FALSE])
      }
    }
  }
  if (n_blocks == 0L) return(NA_real_)
  sims <- unlist(sim_blocks[seq_len(n_blocks)], use.names = FALSE)
  sims <- sims[is.finite(sims)]
  if (length(sims) == 0L) return(NA_real_)
  mean(sims)
}

compute_semantic_similarity_reduction_summary <- function(cos_mat, pool_items,
                                                          pool_factor_assignment,
                                                          selected_items,
                                                          selected_factor_assignment,
                                                          factors,
                                                          within_similarity_target = NULL,
                                                          within_similarity_band = 0.08) {
  within_before <- mean_semantic_similarity_by_factor(
    cos_mat, pool_items, pool_factor_assignment, factors, "within"
  )
  within_after <- mean_semantic_similarity_by_factor(
    cos_mat, selected_items, selected_factor_assignment, factors, "within"
  )
  between_before <- mean_semantic_similarity_by_factor(
    cos_mat, pool_items, pool_factor_assignment, factors, "between"
  )
  between_after <- mean_semantic_similarity_by_factor(
    cos_mat, selected_items, selected_factor_assignment, factors, "between"
  )
  absolute_reduction <- if (!is.na(within_before) && !is.na(within_after)) within_before - within_after else NA_real_
  percent_reduction <- if (!is.na(absolute_reduction) && !is.na(within_before) && within_before > 0) {
    100 * absolute_reduction / within_before
  } else NA_real_
  between_reduction <- if (!is.na(between_before) && !is.na(between_after)) between_before - between_after else NA_real_
  dimensionality_mode <- if (length(unique(as.character(factors))) == 1L) "unidimensional" else "multidimensional"
  index_before <- if (identical(dimensionality_mode, "unidimensional")) within_before else mean(c(within_before, between_before), na.rm = TRUE)
  index_after <- if (identical(dimensionality_mode, "unidimensional")) within_after else mean(c(within_after, between_after), na.rm = TRUE)
  index_reduction <- index_before - index_after
  if (!is.finite(index_before)) index_before <- NA_real_
  if (!is.finite(index_after)) index_after <- NA_real_
  if (!is.finite(index_reduction)) index_reduction <- NA_real_
  target_value <- NA_real_
  if (!is.null(within_similarity_target)) {
    target_values <- if (!is.null(names(within_similarity_target))) {
      as.numeric(within_similarity_target[intersect(factors, names(within_similarity_target))])
    } else {
      as.numeric(within_similarity_target)
    }
    target_values <- target_values[is.finite(target_values)]
    if (length(target_values) > 0L) target_value <- mean(target_values)
  }
  within_target_deviation_before <- if (is.finite(target_value) && is.finite(within_before)) abs(within_before - target_value) else NA_real_
  within_target_deviation_after <- if (is.finite(target_value) && is.finite(within_after)) abs(within_after - target_value) else NA_real_
  within_target_improvement <- if (is.finite(within_target_deviation_before) && is.finite(within_target_deviation_after)) {
    within_target_deviation_before - within_target_deviation_after
  } else NA_real_
  target_band_status <- if (is.finite(target_value) && is.finite(within_after)) {
    if (abs(within_after - target_value) <= within_similarity_band) "inside target band" else "outside target band"
  } else NA_character_
  separation_gap_before <- if (identical(dimensionality_mode, "multidimensional") && is.finite(within_before) && is.finite(between_before)) {
    within_before - between_before
  } else NA_real_
  separation_gap_after <- if (identical(dimensionality_mode, "multidimensional") && is.finite(within_after) && is.finite(between_after)) {
    within_after - between_after
  } else NA_real_
  separation_gap_change <- if (is.finite(separation_gap_before) && is.finite(separation_gap_after)) {
    separation_gap_after - separation_gap_before
  } else NA_real_
  interpretation <- if (identical(dimensionality_mode, "unidimensional")) {
    if (!is.na(target_band_status)) {
      paste0("One-factor cohesion is ", target_band_status, "; between-factor separation is not applicable.")
    } else {
      "One-factor cohesion is reported descriptively; between-factor separation is not applicable."
    }
  } else if (is.finite(separation_gap_change)) {
    direction <- if (separation_gap_change > 0) "improved" else if (separation_gap_change < 0) "weakened" else "was unchanged"
    guard_txt <- if (!is.na(target_band_status)) paste0("; within-factor cohesion remained ", target_band_status) else ""
    paste0("Relative within-versus-between semantic separation ", direction, guard_txt, ".")
  } else {
    "Relative semantic separation could not be computed from the available items."
  }
  list(
    dimensionality_mode = dimensionality_mode,
    within_factor_before = within_before,
    within_factor_after = within_after,
    within_factor_change = if (!is.na(within_before) && !is.na(within_after)) within_after - within_before else NA_real_,
    between_factor_before = between_before,
    between_factor_after = between_after,
    between_factor_change = if (!is.na(between_before) && !is.na(between_after)) between_after - between_before else NA_real_,
    absolute_reduction = absolute_reduction,
    percent_reduction = percent_reduction,
    percent_change = if (!is.na(absolute_reduction) && !is.na(within_before) && within_before > 0) {
      -100 * absolute_reduction / within_before
    } else NA_real_,
    between_absolute_reduction = between_reduction,
    semantic_similarity_index_before = index_before,
    semantic_similarity_index_after = index_after,
    semantic_similarity_index_reduction = index_reduction,
    semantic_similarity_index_change = index_after - index_before,
    separation_gap_before = separation_gap_before,
    separation_gap_after = separation_gap_after,
    separation_gap_change = separation_gap_change,
    within_similarity_target = target_value,
    within_similarity_band = within_similarity_band,
    within_target_deviation_before = within_target_deviation_before,
    within_target_deviation_after = within_target_deviation_after,
    within_target_improvement = within_target_improvement,
    target_band_status = target_band_status,
    interpretation = interpretation
  )
}

print_semantic_similarity_reduction_summary <- function(metrics, prefix = "  ",
                                                        heading = TRUE) {
  if (is.null(metrics)) return(invisible(FALSE))
  scalar <- function(x) {
    if (is.null(x) || length(x) == 0L) return(NA_real_)
    out <- suppressWarnings(as.numeric(x[1L]))
    if (length(out) == 0L) NA_real_ else out
  }
  fmt <- function(x) {
    x <- scalar(x)
    if (is.finite(x)) sprintf("%.4f", x) else "NA"
  }
  signed_value <- function(primary, legacy_reduction = NULL) {
    val <- scalar(primary)
    if (is.finite(val)) return(val)
    legacy <- scalar(legacy_reduction)
    if (is.finite(legacy)) -legacy else NA_real_
  }
  pct_change <- signed_value(metrics$percent_change, metrics$percent_reduction)
  signed <- function(x) {
    x <- scalar(x)
    if (is.finite(x)) sprintf("%+.4f", x) else "NA"
  }
  signed_pct <- function(x) {
    x <- scalar(x)
    if (is.finite(x)) sprintf("%+.2f%%", x) else "NA"
  }
  if (isTRUE(heading)) cat("\n[SEMANTICA] Semantic Similarity Change Summary:\n")
  cat(sprintf("%sWithin-factor : %s -> %s | change = %s",
              prefix, fmt(metrics$within_factor_before), fmt(metrics$within_factor_after),
              signed(signed_value(metrics$within_factor_change, metrics$absolute_reduction))))
  if (is.finite(pct_change)) cat(sprintf(" (%s)", signed_pct(pct_change)))
  cat("\n")
  if (is.finite(scalar(metrics$within_similarity_target))) {
    cat(sprintf("%sWithin target : %.4f +/- %.4f | deviation %s -> %s | %s\n",
                prefix,
                scalar(metrics$within_similarity_target),
                scalar(metrics$within_similarity_band),
                fmt(metrics$within_target_deviation_before),
                fmt(metrics$within_target_deviation_after),
                metrics$target_band_status %||% "target status unavailable"))
  }
  if (identical(metrics$dimensionality_mode %||% "", "unidimensional")) {
    cat(sprintf("%sBetween-factor: not applicable (single intended factor)\n", prefix))
    cat(sprintf("%sWithin-only index: %s -> %s | change = %s\n",
                prefix, fmt(metrics$semantic_similarity_index_before),
                fmt(metrics$semantic_similarity_index_after),
                signed(signed_value(metrics$semantic_similarity_index_change, metrics$semantic_similarity_index_reduction))))
  } else {
    cat(sprintf("%sBetween-factor: %s -> %s | change = %s\n",
                prefix, fmt(metrics$between_factor_before), fmt(metrics$between_factor_after),
                signed(signed_value(metrics$between_factor_change, metrics$between_absolute_reduction))))
    if (is.finite(scalar(metrics$separation_gap_before)) && is.finite(scalar(metrics$separation_gap_after))) {
      cat(sprintf("%sSeparation gap: %s -> %s | change = %+.4f\n",
                  prefix, fmt(metrics$separation_gap_before), fmt(metrics$separation_gap_after),
                  scalar(metrics$separation_gap_change)))
    }
    cat(sprintf("%sComposite index: %s -> %s | change = %s\n",
                prefix, fmt(metrics$semantic_similarity_index_before),
                fmt(metrics$semantic_similarity_index_after),
                signed(signed_value(metrics$semantic_similarity_index_change, metrics$semantic_similarity_index_reduction))))
  }
  cat(sprintf("%sInterpretation: %s\n", prefix, metrics$interpretation %||% "NA"))
  invisible(TRUE)
}

print_semantica_phase3_summary <- function(result, digits = 4L) {
  if (!is.null(result$reference_selection)) cat("Reference selection: ", result$reference_selection$status,
    "; development point estimates. best_items is provisional when unresolved.\n", sep = "")
  scalar <- function(x) {
    if (is.null(x) || length(x) == 0L) return(NA_real_)
    tryCatch({
      val <- suppressWarnings(as.numeric(x[1L]))
      if (length(val) == 0L) NA_real_ else val
    }, error = function(e) NA_real_)
  }
  num <- function(x) {
    val <- scalar(x)
    if (is.finite(val)) sprintf(paste0("%.", digits, "f"), val) else "NA"
  }
  cut <- function(x) {
    val <- scalar(x)
    if (is.finite(val)) sprintf("%.3f", val) else "NA"
  }
  pct <- function(x) {
    val <- scalar(x)
    if (is.finite(val)) sprintf("%.1f%%", 100 * val) else "NA"
  }
  whole <- function(x, fallback = 0L) {
    val <- scalar(x)
    if (is.finite(val)) as.integer(round(val)) else as.integer(fallback)
  }
  text <- function(x, fallback = "unknown") {
    if (is.null(x) || length(x) == 0L || is.na(x[1L]) || !nzchar(as.character(x[1L]))) {
      fallback
    } else {
      as.character(x[1L])
    }
  }
  metric_status <- function(value, cutoff, direction) {
    .semantica_proxy_reference_status(
      scalar(value), scalar(cutoff),
      direction = if (identical(direction, ">=")) "higher" else "lower"
    )
  }
  fit_line <- function(label, value, cutoff, direction) {
    cat(sprintf("  %-13s = %s (%s %s) [%s]\n",
                label, num(value), direction, cut(cutoff),
                metric_status(value, cutoff, direction)))
  }
  summary_section <- function(title, note = NULL) {
    cat(sprintf("\n  %s\n", title))
    if (!is.null(note) && length(note) > 0L && nzchar(as.character(note[1L]))) {
      cat(sprintf("  Note: %s\n", as.character(note[1L])))
    }
  }

  cr <- result$esem_result %||% list()
  ac <- result$active_cutoffs %||% list()
  fit_reference_directions <- c(cfi = ">=", tli = ">=", rmsea = "<=", srmr = "<=")
  active_fit_references_met <- isTRUE(cr$admissible) && all(vapply(
    names(fit_reference_directions), function(metric) {
      direction <- fit_reference_directions[[metric]]
      value <- scalar(cr[[metric]])
      cutoff <- scalar(ac[[metric]])
      is.finite(value) && is.finite(cutoff) &&
        if (identical(direction, ">=")) value >= cutoff else value <= cutoff
    }, logical(1L)
  ))
  attempts <- whole(result$esem_attempts)
  failures <- whole(result$esem_failures)
  successes <- whole(result$esem_successes, max(0L, attempts - failures))
  assignment <- result$factor_assignment %||% character(0)
  factors <- unique(as.character(unname(assignment)))
  factors <- factors[!is.na(factors) & nzchar(factors)]
  is_unidimensional <- length(factors) == 1L ||
    identical(result$dimensionality_mode %||% "", "unidimensional")

  cat("\n-- FINAL RESULTS SUMMARY ----------------------------------\n")
  cat("  Read by section: selected scale, final fit checks, structural quality, semantic selection, then stability/planning diagnostics.\n")
  summary_section(
    "1. Selected scale and ACO search",
    "The selected items below are the final solution used by all following diagnostics."
  )
  cat("\n  ACO search outcome\n")
  cat(sprintf("  Iterations        : %d\n", whole(result$total_iterations)))
  cat(sprintf("  Unique search ESEM fits: %d / %d admissible\n", successes, attempts))
  cat(sprintf("  Elite archive     : %d solutions\n", length(result$elite_archive %||% list())))
  cat(sprintf("  Search guidance   : %s\n", text(result$search_guidance_status, "legacy/unknown")))
  tracks <- result$search_evidence$tracks
  if (is.data.frame(tracks)) for (i in which(tracks$active))
    cat(sprintf("  %s checkpoints: %d/%d successful; archive-stop minimum %d [%s]; stop=%s\n",
      tracks$track[i], tracks$successful_checkpoints[i], tracks$attempted_checkpoints[i],
      tracks$minimum_for_archive_stop[i], tracks$state[i], result$search_evidence$termination_reason))
  pressure <- result$pheromone_pressure
  if (is.data.frame(pressure) && nrow(pressure))
    cat(sprintf("  Ranked-elite clone crowding: %d/%d updates (distinct forms below ant slots).\n",
      sum(pressure$ranked_elite_forms < pressure$ranked_elite_slots), nrow(pressure)))
  er <- result$esem_search_reliability
  if (is.data.frame(er) && nrow(er) > 0L) {
    last_er <- er[nrow(er), , drop = FALSE]
    cat(sprintf(
      "  ESEM admissibility: %d / %d admissible | cumulative rate %.3f | runtime weight %.3f (configured %.3f)\n",
      as.integer(last_er$admissible[[1L]]), as.integer(last_er$attempted[[1L]]),
      last_er$admissibility_rate[[1L]], last_er$effective_weight[[1L]],
      last_er$base_weight[[1L]]
    ))
  }
  cat(sprintf("  Optimization util.: %s\n", num(result$best_objective)))
  if (!is.null(result$objective_context)) {
    cat(sprintf("  Objective regime  : %s (optimization utility, not universal quality)\n",
                text(result$objective_context$evidence_regime, "unknown")))
  }
  cat(sprintf("  Selected solution : %d items across %d %s\n",
              length(result$best_items %||% character(0)), length(factors),
              if (length(factors) == 1L) "factor" else "factors"))
  if (!is.null(result$proxy_quality)) {
    cat(sprintf("  Legacy proxy status: %s\n", text(result$proxy_quality$status, "unknown")))
    if (identical(result$proxy_quality$status, "proxy_guards_passed") &&
        is.null(result$final_dddfi_cutoffs) && !active_fit_references_met) {
      cat("  Global-fit context : structural guards passed; one or more active fit references are not met (see Section 2).\n")
    }
    reasons <- result$proxy_quality$reasons %||% character(0L)
    if (length(reasons) > 0L && !identical(result$proxy_quality$status, "proxy_guards_passed")) {
      cat(sprintf("  Reference concerns: %s\n", paste(head(reasons, 3L), collapse = "; ")))
      if (length(reasons) > 3L) cat(sprintf("                      ... plus %d more\n", length(reasons) - 3L))
    }
  }
  vd <- result$evidence_profile$validity_dimensions %||% NULL
  if (is.list(vd)) {
    cat(sprintf("  Structural proxy evidence: %s\n", text(vd$structural$status, "not established")))
    cat(sprintf("  Content evidence   : %s\n", text(vd$content$status, "not established")))
    cat("  Overall inference  : dimensions are reported separately; no global validity verdict is inferred from sample-free proxies.\n")
  }

  cat("\n  Selected factorial solution\n")
  if (length(factors) == 0L) {
    cat("  No factor assignment is available for the selected items.\n")
  } else {
    for (factor in factors) {
      idx <- which(as.character(unname(assignment)) == factor)
      f_items <- names(assignment)[idx]
      if (is.null(f_items) || length(f_items) == 0L || any(!nzchar(f_items))) {
        f_items <- (result$best_items %||% character(0))[idx]
      }
      cat(sprintf("  %-18s : %s\n", factor, paste(f_items, collapse = ", ")))
    }
  }

  summary_section(
    "2. Final ESEM fit and cutoff checks",
    "Fit checks refer to the final semantic-proxy ESEM unless a response-data validation result is shown later."
  )
  cat("\n  Global fit against the active cutoff reference\n")
  if (!isTRUE(cr$admissible)) {
    ad <- cr$admissibility %||% list()
    reasons <- ad$reasons %||% character(0L)
    reason_txt <- if (length(reasons) > 0L) {
      paste(reasons, collapse = ", ")
    } else {
      "no admissible ESEM solution was returned"
    }
    if (isTRUE(ad$details$converged)) {
      cat("  Final ESEM fit converged but was rejected as inadmissible; fit indices are unavailable.\n")
    } else {
      cat("  Final ESEM fit did not converge to an admissible solution; fit indices are unavailable.\n")
    }
    cat(sprintf("  ESEM rejection   : %s\n", reason_txt))
  } else if (!is.null(result$final_dddfi_cutoffs)) {
    dd <- result$final_dddfi_cutoffs
    obs <- dd$observed %||% list()
    cat(sprintf("  Fit reference     : DDDFI %s MAD approximate-fit diagnostic\n",
                text(dd$target_label, "selected")))
    fit_line("CFI", obs$cfi %||% cr$cfi, dd$cfi, ">=")
    fit_line("RMSEA", obs$rmsea %||% cr$rmsea, dd$rmsea, "<=")
    fit_line("RMSEA 90% UL", obs$rmsea_ci, dd$rmsea_ci, "<=")
    cat(sprintf("  %-13s = %s (descriptive; DDDFI has no SRMR cutoff)\n",
                "SRMR", num(cr$srmr)))
    if (!is.finite(scalar(dd$cfi)) || !is.finite(scalar(dd$rmsea))) {
      cat("  DDDFI note        : one or more cutoffs were suppressed because sensitivity was below 50%.\n")
    } else if (isTRUE(dd$unusually_permissive)) {
      cat("  DDDFI note        : cutoffs are unusually permissive; triangulate with the other diagnostics.\n")
    }
    cat(sprintf("  Search reference  : CFI >= %s | RMSEA <= %s | SRMR <= %s\n",
                cut(ac$cfi), cut(ac$rmsea), cut(ac$srmr)))
  } else {
    cat("  Fit reference     : active search/DFI cutoffs\n")
    fit_line("CFI", cr$cfi, ac$cfi, ">=")
    fit_line("TLI", cr$tli, ac$tli, ">=")
    fit_line("RMSEA", cr$rmsea, ac$rmsea, "<=")
    fit_line("SRMR", cr$srmr, ac$srmr, "<=")
  }
  if (isTRUE(cr$admissible)) {
    score_decomp <- cr$score_decomp %||% list()
    score_mode <- text(score_decomp$score_mode, "current")
    score_label <- if (identical(score_mode, "structure_weighted")) {
      "Structure-weighted ESEM proxy score"
    } else {
      "ESEM proxy score"
    }
    cat(sprintf("  %-31s: %s\n", score_label, num(cr$score)))
    component_vals <- c(
      CFI = scalar(score_decomp$cfi_s), RMSEA = scalar(score_decomp$rmsea_s),
      SRMR = scalar(score_decomp$srmr_s), AVE = scalar(score_decomp$ave_score),
      loading = scalar(score_decomp$loading_quality), HTMT = scalar(score_decomp$htmt_penalty)
    )
    if (!is.null(score_decomp$continuous_utility)) component_vals <- score_decomp$continuous_utility$components
    component_vals <- component_vals[is.finite(component_vals)]
    if (length(component_vals)) {
      cat(sprintf(
        "  Score components (scaled)       : %s\n",
        paste(sprintf("%s=%.3f", names(component_vals), component_vals), collapse = " | ")
      ))
    }
  }
  cat(sprintf("  DFI mode          : %s\n", text(result$dfi_mode)))
  cat(sprintf("  Cutoff source     : %s\n", text(result$cutoff_source)))
  if (!is.null(result$search_cutoff_source) &&
      !identical(result$cutoff_source, result$search_cutoff_source)) {
    cat(sprintf("  Search source     : %s\n", text(result$search_cutoff_source)))
  }

  summary_section(
    if (is_unidimensional) "3. One-factor structure and cohesion" else "3. Factorial structure, convergent evidence, and discrimination",
    if (is_unidimensional) {
      "These diagnostics describe a one-factor semantic-proxy model. They screen loading strength and residual structure but do not establish empirical unidimensionality."
    } else {
      "These diagnostics describe loading clarity and semantic-proxy construct separation."
    }
  )
  cat("\n  Factorial-structure diagnostics\n")
  sdg <- cr$structure_diagnostics %||% result$structure_diagnostics
  if (is.null(sdg)) {
    cat("  Final ESEM structure diagnostics are unavailable.\n")
  } else {
    cat(sprintf("  Dominant loadings : mean %s | median %s | min %s\n",
                num(sdg$mean_primary_loading), num(sdg$median_primary_loading),
                num(sdg$min_primary_loading)))
    cat(sprintf("  Primary >= .40/.50: %s / %s\n",
                pct(sdg$primary_ge_40), pct(sdg$primary_ge_50)))
    if (!is_unidimensional) {
      cat(sprintf("  Correct dominance : %s | simple structure: %s\n",
                  pct(sdg$correct_dominance), pct(sdg$simple_structure)))
      cat(sprintf("  Cross-loadings    : mean %s | q90 %s | max %s\n",
                  num(sdg$mean_max_cross_loading), num(sdg$q90_max_cross_loading),
                  num(sdg$max_cross_loading)))
    }
    cat(sprintf("  Complexity        : mean %s | max %s\n",
                num(sdg$mean_complexity), num(sdg$max_complexity)))
    cat(sprintf("  Residual |r|      : mean %s | q95 %s | max %s\n",
                num(sdg$mean_abs_residual), num(sdg$q95_abs_residual),
                num(sdg$max_abs_residual)))
    if (is_unidimensional && is.finite(scalar(sdg$max_abs_centered_residual))) {
      cat(sprintf("  Centered residual : max |r| %s (descriptive; no universal cutoff)\n",
                  num(sdg$max_abs_centered_residual)))
    }
    if (!is_unidimensional) {
      cat(sprintf("  Latent |r| max    : %s\n", num(sdg$latent_cor_max)))
      cat(sprintf("  Score determinacy: %s\n", num(sdg$factor_score_determinacy)))
    } else {
      cat(sprintf("  Factor determinacy: %s\n", num(sdg$factor_score_determinacy)))
    }
    if (!is.finite(scalar(sdg$factor_score_determinacy)) && !is.null(sdg$factor_score_determinacy_reason))
      cat(sprintf("  Determinacy unavailable: %s\n", gsub("[\r\n]+[[:space:]]*", " ", sdg$factor_score_determinacy_reason)))
  }
  if (isTRUE(cr$converged)) {
    cat(sprintf("\n  %s\n", if (is_unidimensional) "One-factor convergent diagnostics" else "Convergent and discriminant diagnostics"))
    cat(sprintf("  AVE (dominant)    : %s (%s)\n",
                num(cr$ave),
                if (!is.null(result$response_validation)) {
                  "compare with the response-data benchmark"
                } else {
                  "semantic-proxy descriptive index"
                }))
    if (is_unidimensional) {
      cat("  HTMT              : not applicable (single intended factor)\n")
      ud <- result$unidimensional_diagnostics %||% list()
      if (is.finite(scalar(ud$eigenvalue_ratio_1_to_2)) || is.finite(scalar(ud$first_eigenvalue_share))) {
        cat(sprintf("  Eigen dominance   : first/second %s | first positive-eigen share %s (descriptive)\n",
                    num(ud$eigenvalue_ratio_1_to_2), num(ud$first_eigenvalue_share)))
      }
    } else if (identical(result$model_info$htmt_objective_role %||% "diagnostic", "penalty")) {
      fit_line("HTMT max", cr$htmt_max, result$model_info$htmt_threshold, "<=")
    } else {
      cat(sprintf("  %-13s = %s (descriptive semantic-overlap proxy; reference %.3f does not affect the default objective)\n",
                  "HTMT max", num(cr$htmt_max), scalar(result$model_info$htmt_threshold)))
    }
  }
  factor_ave <- result$factor_ave %||% cr$factor_ave
  if (!is.null(factor_ave) && length(factor_ave) > 0L) {
    factor_labels <- names(factor_ave)
    if (is.null(factor_labels) || any(!nzchar(factor_labels))) {
      factor_labels <- paste("Factor", seq_along(factor_ave))
    }
    cat("  Factor AVE        : ")
    cat(paste(sprintf("%s=%s", factor_labels, vapply(factor_ave, num, character(1L))),
              collapse = " | "))
    cat("\n")
  }

  summary_section(
    "4. Semantic selection diagnostics",
    if (is_unidimensional) {
      "These metrics summarize one-factor semantic cohesion and redundancy change after selection; between-factor discrimination is not applicable."
    } else {
      "These metrics summarize semantic cohesion, discrimination, and redundancy change after selection."
    }
  )
  cat(sprintf("  Scores            : semantic %s | proposal objective %s | final objective %s\n",
              num(result$semantic_score), num(result$proposal_objective_score),
              num(result$best_objective)))
  if (is_unidimensional) {
    cat(sprintf("  Semantic loss     : %s (lower=better) | mean within %s | mean between not applicable\n",
                num(result$semantic_index), num(result$mean_within)))
  } else {
    cat(sprintf("  Semantic loss     : %s (lower=better) | mean within %s | mean between %s\n",
                num(result$semantic_index), num(result$mean_within),
                num(result$mean_between)))
  }
  print_semantic_similarity_reduction_summary(
    result$semantic_similarity_reduction,
    prefix = "  ",
    heading = FALSE
  )
  coverage <- result$content_coverage %||% NULL
  if (is.list(coverage)) {
    cat(sprintf(
      "  Content coverage  : facet %.3f | redundancy control %.3f | |mean shift| %.3f | |dispersion shift| %.3f\n",
      scalar(coverage$facet_coverage), scalar(coverage$redundancy_control),
      scalar(coverage$within_mean_abs_shift), scalar(coverage$within_dispersion_abs_shift)
    ))
    cat("  Coverage role     : pool-relative descriptive evidence; no universal semantic-coverage cutoff applied.\n")
  }
  ph <- result$pool_health
  sensitivity_cols <- c(
    "factor", "alignment_preprocessing_disagreement_rate",
    "robust_content_exclusion_rate", "within_similarity_target", "within_target_source"
  )
  if (is.data.frame(ph) && all(sensitivity_cols %in% names(ph))) {
    cat("  Factor representation sensitivity (descriptive):\n")
    for (ii in seq_len(nrow(ph))) {
      cat(sprintf(
        "    %-24s preprocessing disagreement %5.1f%% | robust exclusion %5.1f%% | within target %.3f (%s)\n",
        as.character(ph$factor[[ii]]),
        100 * ph$alignment_preprocessing_disagreement_rate[[ii]],
        100 * ph$robust_content_exclusion_rate[[ii]],
        ph$within_similarity_target[[ii]],
        as.character(ph$within_target_source[[ii]])
      ))
    }
  }

  summary_section(
    "5. Sample-free companion structure diagnostic",
    if (is_unidimensional) {
      "PFA partition recovery is not applicable to a single intended factor; one-factor ESEM/loading/residual/eigen diagnostics provide the structural proxy instead."
    } else {
      "PFA is a semantic-proxy companion diagnostic; it is not response-data validation."
    }
  )
  pfa <- result$pfa_diagnostics
  if (is_unidimensional) {
    cat("  Sample-free PFA   : not applicable (single intended factor; no partition to recover)\n")
  } else if (!is.null(pfa)) {
    if (isTRUE(pfa$available)) {
      cat(sprintf("  Sample-free PFA   : continuous score %s | partition %s | primary %s | margin %s\n",
                  num(pfa$score), num(pfa$partition_quality_score %||% pfa$recovery_score),
                  num(pfa$continuous_salience_score %||% pfa$mean_primary_loading),
                  num(pfa$continuous_clarity_score %||% pfa$mean_loading_margin)))
      cat(sprintf("  Criterion attainment: factor-presence %s | loading-ref %s | margin-ref %s (descriptor; not the optimization score)\n",
                  num(pfa$recovery_score), num(pfa$salience_score), num(pfa$clarity_score)))
      cat(sprintf("  PFA loadings      : mean primary %s | mean margin %s | %s / %s\n",
                  num(pfa$mean_primary_loading), num(pfa$mean_loading_margin),
                  text(pfa$extraction, "unknown extraction"),
                  text(pfa$rotation, "unknown rotation")))
      if (is.finite(scalar(result$model_info$pfa_max_abs_loading))) {
        boundary_n <- suppressWarnings(as.integer(pfa$boundary_loading_count %||% NA_integer_))
        if (length(boundary_n) == 1L && !is.na(boundary_n)) {
          cat(sprintf(
            "  PFA stability     : %s (%d loading(s) above configured ceiling %.3f)\n",
            if (boundary_n > 0L) "boundary-loading concern" else "within configured loading ceiling",
            boundary_n, scalar(result$model_info$pfa_max_abs_loading)
          ))
        } else {
          cat("  PFA stability     : boundary-loading count unavailable\n")
        }
      }
      cat(sprintf("  PFA role          : %s\n",
                  if (isTRUE(result$model_info$run_pfa_during_search)) {
                    sprintf(
                      "selection objective every %d iteration(s); objective extraction is stored separately",
                      result$model_info$pfa_every %||% 1L
                    )
                  } else if (identical(result$model_info$pfa_mode, "objective")) {
                    "final objective/report only; search-time PFA was disabled"
                  } else {
                    "descriptive diagnostic only; not used to select items"
                  }))
      if (!is.null(result$pfa_search_iterations)) {
        cat(sprintf("  Search-time PFA   : %d iteration(s), %d / %d available proposal diagnostics\n",
                    result$pfa_search_iterations %||% 0L,
                    result$pfa_search_successes %||% 0L,
                    result$pfa_search_attempts %||% 0L))
      }
      if (length(pfa$missing_factors %||% character(0)) > 0L) {
        cat(sprintf("  Unrepresented PFA labels: %s\n",
                    paste(pfa$missing_factors, collapse = ", ")))
      }
    } else {
      cat(sprintf("  Sample-free PFA   : unavailable (%s)\n",
                  text(pfa$note, "diagnostic failed")))
    }
  } else {
    cat("  Sample-free PFA   : not available in this result object.\n")
  }
  summary_section(
    "6. Stability, planning, and response-validation companions",
    "Proxy reference-N stability and recommended validation N answer different questions."
  )
  resamp <- result$semantic_resampling_stability %||%
    result$semantic_pair_perturbation_stability$resampling %||% NULL
  if (is.list(resamp) && identical(resamp$status %||% "", "computed")) {
    bi <- resamp$pair_bootstrap %||% list()
    ai <- bi$stochastic_superiority_interval %||% c(lower = NA_real_, median = NA_real_, upper = NA_real_)
    gi <- bi$median_gap_interval %||% c(lower = NA_real_, median = NA_real_, upper = NA_real_)
    jr <- resamp$item_jackknife$stochastic_superiority_range %||% c(min = NA_real_, max = NA_real_, range = NA_real_)
    if (is_unidimensional) {
      wi <- bi$within_median_interval %||% c(lower = NA_real_, median = NA_real_, upper = NA_real_)
      cat(sprintf("  Semantic resampling: within-median bootstrap 95%% sensitivity interval [%s, %s]; item-jackknife range %s\n",
                  num(wi[["lower"]]), num(wi[["upper"]]),
                  num(resamp$item_jackknife$within_median_range[["range"]])))
    } else {
      cat(sprintf("  Semantic resampling: A bootstrap 95%% sensitivity interval [%s, %s] | median-gap interval [%s, %s]\n",
                  num(ai[["lower"]]), num(ai[["upper"]]), num(gi[["lower"]]), num(gi[["upper"]])))
      cat(sprintf("  Item jackknife    : stochastic-superiority range %s (descriptive; no universal stability cutoff)\n",
                  num(jr[["range"]])))
    }
    cat("  Resampling note   : pair similarities share items; intervals describe sensitivity of this semantic representation, not respondent sampling uncertainty.\n")
  }
  representation <- result$representation_stability %||% list()
  sensitivity <- representation$cosine_adjustment_sensitivity %||% list()
  if (isTRUE(sensitivity$available)) {
    cat(sprintf("  Representation sensitivity: raw-vs-mean-centered r=%s | top %.1f%% pair J=%s\n",
                num(sensitivity$offdiag_correlation),
                100 * scalar(sensitivity$top_pair_fraction %||% 0.05),
                num(sensitivity$top_pair_jaccard)))
    cat("  Representation note: reported descriptively; SEMANTICA does not automatically switch cosine preprocessing.\n")
  }
  if (!is.null(result$recommended_validation_n)) {
    rvn <- result$recommended_validation_n
    completed_reps <- suppressWarnings(as.integer(
      rvn$completed_reps %||% sum(rvn$grid_results$completed_reps, na.rm = TRUE)
    ))
    requested_reps <- suppressWarnings(as.integer(
      if (!is.null(rvn$grid_results)) sum(rvn$grid_results$reps, na.rm = TRUE) else rvn$reps
    ))
    if (length(completed_reps) != 1L) completed_reps <- NA_integer_
    if (length(requested_reps) != 1L) requested_reps <- NA_integer_
    validation_work <- if (is.finite(completed_reps) && is.finite(requested_reps) && requested_reps > 0L) {
      sprintf(" | completed %d/%d Monte Carlo fits", completed_reps, requested_reps)
    } else {
      ""
    }
    adaptive_note <- ""
    if (isTRUE(rvn$telemetry$adaptive$stopped_early)) {
      reasons <- rvn$telemetry$adaptive$stop_reasons %||% character(0L)
      reasons <- reasons[nzchar(reasons)]
      adaptive_note <- sprintf(
        " | adaptive stop%s",
        if (length(reasons)) paste0(": ", paste(unique(reasons), collapse = ", ")) else ""
      )
    }
    if (isTRUE(rvn$available) && is.finite(scalar(rvn$recommended_n))) {
      cat(sprintf("  Validation N      : %d recommended (%d reps/candidate%s%s)\n",
                  whole(rvn$recommended_n), whole(rvn$reps), validation_work, adaptive_note))
    } else if (isTRUE(rvn$skipped)) {
      cat(sprintf("  Validation N      : skipped (%s)\n",
                  text(rvn$note, "base semantic-proxy ESEM was inadmissible")))
    } else {
      cat(sprintf("  Validation N      : unavailable (%s%s%s)\n",
                  text(rvn$note, "criteria not met"), validation_work, adaptive_note))
    }
  }
  sns <- result$semantic_n_sensitivity
  if (!is.null(sns)) {
    if (isTRUE(sns$available)) {
      sm <- sns$summary %||% list()
      cat(sprintf("  Proxy N anchors   : %s | refits %d / %d succeeded\n",
                  paste(sns$n_grid, collapse = ", "),
                  whole(sm$successful_fits), whole(sm$requested_fits)))
      if (!is.null(sm$structurally_stable) && !is.na(sm$structurally_stable)) {
        if (is_unidimensional) {
          cat(sprintf("  Proxy N structure : %s | median primary-loading range %s\n",
                      if (isTRUE(sm$structurally_stable)) "stable" else "changed",
                      num(sm$median_primary_loading_range)))
        } else {
          cat(sprintf("  Proxy N structure : %s | component agreement across N %s | median primary range %s\n",
                      if (isTRUE(sm$structurally_stable)) "stable" else "changed",
                      num(sm$dominant_factor_agreement_floor),
                      num(sm$median_primary_loading_range)))
        }
      }
    } else {
      cat(sprintf("  Proxy N anchors   : unavailable (%s)\n",
                  text(sns$note, "diagnostic failed")))
    }
  }
  if (!is.null(result$final_equivtest_diagnostic)) {
    eq <- result$final_equivtest_diagnostic
    cat(sprintf("  EquivTest T-size  : CFI %s | RMSEA %s | %s%s\n",
                num(eq$cfi_t_size), num(eq$rmsea_t_size), eq$status %||% "legacy",
                if (nzchar(eq$reason %||% "")) paste0(" (", eq$reason, ")") else ""))
  }
  if (!is.null(result$response_validation) &&
      !is.null(result$response_validation$result) &&
      isTRUE(result$response_validation$result$converged)) {
    rv <- result$response_validation$result
    if (is_unidimensional) {
      cat(sprintf("  Response one-factor fit: CFI %s | RMSEA %s | SRMR %s | AVE %s | HTMT not applicable\n",
                  num(rv$cfi), num(rv$rmsea), num(rv$srmr), num(rv$ave)))
    } else {
      cat(sprintf("  Response ESEM fit : CFI %s | RMSEA %s | SRMR %s | AVE %s | HTMT %s\n",
                  num(rv$cfi), num(rv$rmsea), num(rv$srmr), num(rv$ave),
                  num(rv$htmt_max)))
    }
  }
  timing <- result$performance$timing %||% list()
  final_seconds <- suppressWarnings(as.numeric(timing$finalization_seconds %||% NA_real_))
  if (length(final_seconds) == 1L && is.finite(final_seconds)) {
    cat(sprintf("  Finalization time: %ss", num(final_seconds)))
    breakdown <- timing$finalization_breakdown_seconds %||% list()
    breakdown_raw <- suppressWarnings(unlist(breakdown, recursive = FALSE, use.names = TRUE))
    breakdown <- suppressWarnings(as.numeric(breakdown_raw))
    names(breakdown) <- names(breakdown_raw)
    breakdown <- breakdown[is.finite(breakdown)]
    if (length(breakdown) > 0L) {
      breakdown <- sort(breakdown, decreasing = TRUE)
      shown <- head(breakdown, 4L)
      cat(sprintf(" | largest stages: %s",
                  paste(sprintf("%s %ss", names(shown), vapply(shown, num, character(1L))), collapse = "; ")))
    }
    cat("\n")
  }

  warnings <- result$summary$warnings
  has_warnings <- !is.null(warnings) && length(warnings) > 0L &&
    !all(is.na(warnings)) && !identical(warnings, "none")
  summary_section("7. Warnings")
  if (has_warnings) {
    for (warning_text in warnings) cat(sprintf("  [!] %s\n", warning_text))
  } else {
    cat("  No run warnings were recorded.\n")
  }

  if (!is.null(result$esem_syntax)) {
    summary_section(
      "8. Final ESEM syntax",
      if (is_unidimensional) {
        "The single factor loads on the full selected indicator set; no factor rotation is applied."
      } else {
        "Each ESEM factor loads on the full selected indicator set before rotation."
      }
    )
    cat(result$esem_syntax, "\n")
  }
  cat("-----------------------------------------------------------\n\n")
  invisible(result)
}

check_near_duplicates <- function(selected_items, sim_matrix, threshold = 0.90) {
  if (length(selected_items) < 2L) return(FALSE)
  sub <- sim_matrix[selected_items, selected_items, drop = FALSE]
  ut <- upper.tri(sub); any(sub[ut] > threshold, na.rm = TRUE)
}

identify_duplicate_clusters <- function(sim_matrix, items, threshold = 0.90,
                                        exact_threshold = 0.9995,
                                        factor_assignment = NULL,
                                        topological_overlap_threshold = 0.65) {
  items <- intersect(as.character(items), rownames(sim_matrix))
  fail <- list(item_cluster = stats::setNames(rep(NA_character_, length(items)), items),
               clusters = list(), n_clusters = 0L, n_items_clustered = 0L,
               n_exact_pairs = 0L, threshold = threshold,
               exact_threshold = exact_threshold,
               topological_overlap_threshold = topological_overlap_threshold,
               method = "weighted_topological_overlap_graph")
  if (length(items) < 2L) return(fail)
  sub <- sim_matrix[items, items, drop = FALSE]
  topological_overlap_threshold <- suppressWarnings(as.numeric(topological_overlap_threshold[1L]))
  if (!is.finite(topological_overlap_threshold) || topological_overlap_threshold < 0 ||
      topological_overlap_threshold > 1) {
    stop("'topological_overlap_threshold' must be a finite number in [0, 1].", call. = FALSE)
  }
  # UVA-inspired redundancy graph. Direct semantic proximity is necessary but
  # not sufficient: a pair is grouped only when it also has substantially
  # overlapping local information (weighted topological overlap), except for
  # near-exact duplicates which are always grouped. This avoids transitive
  # cosine chains collapsing otherwise distinct local information.
  adjacency <- pmax(as.matrix(sub), 0)
  adjacency[!is.finite(adjacency)] <- 0
  diag(adjacency) <- 0
  strength <- rowSums(adjacency)
  weighted_topological_overlap <- function(i, j) {
    aij <- adjacency[i, j]
    numerator <- sum(adjacency[i, ] * adjacency[j, ]) + aij
    denominator <- min(strength[i], strength[j]) + 1 - aij
    if (!is.finite(denominator) || denominator <= .Machine$double.eps) return(0)
    max(0, min(1, numerator / denominator))
  }
  fa <- NULL
  if (!is.null(factor_assignment)) {
    fa <- as.character(factor_assignment[items])
    names(fa) <- items
  }
  parent <- seq_along(items)
  find_root <- function(x) {
    while (parent[x] != x) {
      parent[x] <<- parent[parent[x]]
      x <- parent[x]
    }
    x
  }
  union_root <- function(a, b) {
    ra <- find_root(a); rb <- find_root(b)
    if (ra != rb) parent[rb] <<- ra
  }
  neighbor_pairs <- which(upper.tri(sub) & sub >= min(threshold, exact_threshold), arr.ind = TRUE)
  if (nrow(neighbor_pairs) == 0L) return(fail)
  accepted_pairs <- matrix(integer(0L), ncol = 2L)
  if (nrow(neighbor_pairs) > 0L) {
    keep <- logical(nrow(neighbor_pairs))
    for (k in seq_len(nrow(neighbor_pairs))) {
      i <- neighbor_pairs[k, 1L]; j <- neighbor_pairs[k, 2L]
      direct <- sub[i, j]
      if (direct < exact_threshold && !is.null(fa) && !identical(fa[[i]], fa[[j]])) next
      overlap <- weighted_topological_overlap(i, j)
      keep[k] <- is.finite(direct) &&
        (direct >= exact_threshold || overlap >= topological_overlap_threshold)
    }
    accepted_pairs <- neighbor_pairs[keep, , drop = FALSE]
  }
  if (nrow(accepted_pairs) == 0L) return(fail)
  for (k in seq_len(nrow(accepted_pairs))) {
    union_root(accepted_pairs[k, 1L], accepted_pairs[k, 2L])
  }
  roots <- vapply(seq_along(items), find_root, integer(1L))
  split_items <- split(items, roots)
  clusters <- split_items[vapply(split_items, length, integer(1L)) >= 2L]
  if (length(clusters) == 0L) return(fail)
  cluster_ids <- paste0("dup", seq_along(clusters))
  item_cluster <- stats::setNames(rep(NA_character_, length(items)), items)
  for (i in seq_along(clusters)) item_cluster[clusters[[i]]] <- cluster_ids[i]
  exact_pairs <- which(upper.tri(sub) & sub >= exact_threshold, arr.ind = TRUE)
  list(
    item_cluster = item_cluster,
    clusters = stats::setNames(clusters, cluster_ids),
    n_clusters = length(clusters),
    n_items_clustered = sum(!is.na(item_cluster)),
    n_exact_pairs = nrow(exact_pairs),
    threshold = threshold,
    exact_threshold = exact_threshold,
    topological_overlap_threshold = topological_overlap_threshold,
    method = "weighted_topological_overlap_graph"
  )
}

sample_items_with_duplicate_guard <- function(items, n_pick, probs = NULL,
                                              duplicate_cluster_id = NULL,
                                              used_clusters = character(0)) {
  items <- as.character(items)
  n_pick <- as.integer(n_pick)
  if (length(items) == 0L || n_pick <= 0L) {
    return(list(items = character(0), used_clusters = used_clusters))
  }
  if (is.null(probs) || length(probs) != length(items)) probs <- rep(1, length(items))
  probs <- as.numeric(probs)
  probs[!is.finite(probs) | probs < 0] <- 0
  if (sum(probs) <= 0) probs <- rep(1, length(items))
  names(probs) <- items
  selected <- character(0)
  used_clusters <- unique(as.character(used_clusters))
  for (k in seq_len(min(n_pick, length(items)))) {
    remaining <- setdiff(items, selected)
    if (length(remaining) == 0L) break
    if (inherits(duplicate_cluster_id, "semantica_pair_constraints")) {
      candidates <- setdiff(remaining, c(used_clusters,
        unlist(duplicate_cluster_id$neighbors[used_clusters], use.names = FALSE)))
      if (!length(candidates)) break
    } else if (!is.null(duplicate_cluster_id)) {
      cid <- duplicate_cluster_id[remaining]
      ok_cluster <- is.na(cid) | !nzchar(cid) | !(cid %in% used_clusters)
      candidates <- remaining[ok_cluster]
      # Never silently broaden a declared duplicate guard. The pre-ACO gate
      # guarantees enough independent units for feasible pools; if a caller
      # bypasses that gate, return an incomplete draw so the candidate is
      # rejected rather than selecting a known redundant item.
      if (length(candidates) == 0L) break
    } else {
      candidates <- remaining
    }
    p <- probs[candidates]
    if (sum(p, na.rm = TRUE) <= 0) p <- rep(1, length(candidates))
    p <- p / sum(p)
    pick <- sample(candidates, size = 1L, prob = p)
    selected <- c(selected, pick)
    if (inherits(duplicate_cluster_id, "semantica_pair_constraints")) {
      used_clusters <- unique(c(used_clusters, pick))
    } else if (!is.null(duplicate_cluster_id)) {
      cid_pick <- duplicate_cluster_id[[pick]]
      if (!is.na(cid_pick) && nzchar(cid_pick)) used_clusters <- unique(c(used_clusters, cid_pick))
    }
  }
  list(items = selected, used_clusters = used_clusters)
}

# Draw a factor's items while preserving the declared facet blueprint. The
# pre-ACO gate establishes that the pool can satisfy this blueprint; this
# helper makes that invariant true for individual warm-up and ACO proposals.
# It returns an incomplete draw if the duplicate guard blocks a required facet:
# silently relaxing either hard constraint would create a rejected candidate.
.semantica_sample_factor_items_feasible <- function(
    items, n_pick, probs = NULL, duplicate_cluster_id = NULL,
    used_clusters = character(0), item_facet_lookup = NULL,
    declared_facets = NULL, mode = c("soft", "presence", "balanced"),
    min_per_facet = 1L, max_imbalance = 1L) {
  mode <- match.arg(mode)
  items <- unique(as.character(items))
  n_pick <- suppressWarnings(as.integer(n_pick[1L]))
  if (!length(items) || !is.finite(n_pick) || n_pick <= 0L) {
    return(list(items = character(0L), used_clusters = unique(as.character(used_clusters))))
  }
  if (is.null(probs) || length(probs) != length(items)) probs <- rep(1, length(items))
  probs <- as.numeric(probs)
  probs[!is.finite(probs) | probs < 0] <- 0
  names(probs) <- items

  declared_facets <- unique(as.character(declared_facets %||% character(0L)))
  declared_facets <- declared_facets[!is.na(declared_facets) & nzchar(trimws(declared_facets))]
  if (identical(mode, "soft") || is.null(item_facet_lookup) || !length(declared_facets)) {
    return(sample_items_with_duplicate_guard(
      items, n_pick, probs, duplicate_cluster_id, used_clusters
    ))
  }
  min_per_facet <- suppressWarnings(as.integer(min_per_facet[1L]))
  max_imbalance <- suppressWarnings(as.integer(max_imbalance[1L]))
  if (!is.finite(min_per_facet) || min_per_facet < 1L ||
      !is.finite(max_imbalance) || max_imbalance < 0L) {
    stop("Invalid hard facet-sampling configuration.", call. = FALSE)
  }

  facet_of <- as.character(item_facet_lookup[items])
  names(facet_of) <- items
  facet_items <- lapply(declared_facets, function(f) items[facet_of[items] == f])
  names(facet_items) <- declared_facets
  capacities <- vapply(facet_items, length, integer(1L))
  quotas <- rep(min_per_facet, length(declared_facets))
  names(quotas) <- declared_facets
  if (identical(mode, "balanced")) {
    bases <- seq.int(min_per_facet, n_pick)
    feasible_bases <- bases[vapply(bases, function(base) {
      upper <- pmin(capacities, base + max_imbalance)
      all(capacities >= base) && sum(rep(base, length(capacities))) <= n_pick &&
        sum(upper) >= n_pick
    }, logical(1L))]
    if (!length(feasible_bases)) {
      return(list(items = character(0L), used_clusters = unique(as.character(used_clusters))))
    }
    # Randomizing feasible baselines retains ACO exploration without changing
    # the configured balance bound.
    base <- feasible_bases[sample.int(length(feasible_bases), size = 1L)]
    quotas[] <- base
    upper <- pmin(capacities, base + max_imbalance)
    while (sum(quotas) < n_pick) {
      can_add <- names(quotas)[quotas < upper]
      if (!length(can_add)) break
      facet_mass <- vapply(can_add, function(f) sum(probs[facet_items[[f]]]), numeric(1L))
      if (sum(facet_mass) <= 0) facet_mass <- rep(1, length(can_add))
      add_to <- sample(can_add, size = 1L, prob = facet_mass)
      quotas[[add_to]] <- quotas[[add_to]] + 1L
    }
  }
  if (sum(quotas) > n_pick || any(capacities < quotas)) {
    return(list(items = character(0L), used_clusters = unique(as.character(used_clusters))))
  }

  selected <- character(0L)
  used <- unique(as.character(used_clusters))
  # Satisfy tight quotas first when duplicate clusters cross facet labels.
  order_facets <- names(sort(capacities - quotas, decreasing = FALSE))
  for (f in order_facets) {
    draw <- sample_items_with_duplicate_guard(
      facet_items[[f]], quotas[[f]], probs[facet_items[[f]]], duplicate_cluster_id, used
    )
    selected <- c(selected, draw$items)
    used <- draw$used_clusters
    if (length(draw$items) != quotas[[f]]) return(list(items = selected, used_clusters = used))
  }
  if (length(selected) < n_pick) {
    # Presence mode has no maximum quota; fill only after all required facets.
    fill <- sample_items_with_duplicate_guard(
      setdiff(items, selected), n_pick - length(selected),
      probs[setdiff(items, selected)], duplicate_cluster_id, used
    )
    selected <- c(selected, fill$items)
    used <- fill$used_clusters
  }
  list(items = selected, used_clusters = used)
}

compute_duplicate_penalty <- function(selected_items, factor_assignment, factors, sim_matrix, threshold = 0.90,
                                      constraints = NULL) {
  if (inherits(constraints, "semantica_pair_constraints"))
    return(as.numeric(!.semantica_duplicate_conflict(selected_items, constraints)))
  selected_items <- intersect(selected_items, rownames(sim_matrix))
  if (length(selected_items) < 2L) return(1.0)
  sub <- sim_matrix[selected_items, selected_items, drop = FALSE]
  pair_sims <- as.numeric(sub[upper.tri(sub)])
  pair_sims <- pair_sims[is.finite(pair_sims)]
  if (length(pair_sims) == 0L) return(1.0)
  excess <- pmax(pair_sims - threshold, 0)
  if (!any(excess > 0)) return(1.0)

  # A near-duplicate is a graded content-redundancy problem, not a switch.
  # Penalize both how far the worst pair exceeds the threshold and how many
  # flagged pairs occur, without overwhelming factorial/content evidence.
  scale <- max(1 - threshold, .Machine$double.eps)
  severity <- max(excess) / scale
  prevalence <- sum(excess > 0) / max(1, length(selected_items))
  burden <- max(0, severity + prevalence)
  max(0.05, 1 / (1 + burden))
}

compute_facet_coverage_multiplier <- function(selected_items, factor_assignment, item_facet_lookup = NULL,
                                              facets_by_factor = NULL, i_per_f = NULL,
                                              weight = 0.15) {
  weight <- as.numeric(weight)
  if (!is.finite(weight) || weight <= 0 || is.null(item_facet_lookup)) return(1.0)
  weight <- min(1.0, weight)
  factors <- unique(as.character(factor_assignment))
  coverage <- numeric(0L)
  for (f in factors) {
    f_items <- intersect(names(factor_assignment[factor_assignment == f]), selected_items)
    if (length(f_items) == 0L) next
    selected_facets <- unique(item_facet_lookup[f_items])
    selected_facets <- selected_facets[!is.na(selected_facets) & nzchar(selected_facets)]
    available_facets <- if (!is.null(facets_by_factor) && !is.null(facets_by_factor[[f]])) {
      facets_by_factor[[f]]
    } else {
      selected_facets
    }
    available_facets <- unique(available_facets[!is.na(available_facets) & nzchar(available_facets)])
    n_target <- if (!is.null(i_per_f) && f %in% names(i_per_f)) as.integer(i_per_f[[f]]) else length(f_items)
    max_possible <- max(1L, min(length(available_facets), n_target, length(f_items)))
    coverage <- c(coverage, min(1.0, length(selected_facets) / max_possible))
  }
  if (length(coverage) == 0L) return(1.0)
  multiplier <- (1 - weight) + weight * mean(coverage, na.rm = TRUE)
  attr(multiplier, "coverage") <- mean(coverage, na.rm = TRUE)
  multiplier
}


.semantica_facet_constraint_diagnostics <- function(
    selected_items,
    factor_assignment,
    item_facet_lookup = NULL,
    facets_by_factor = NULL,
    i_per_f = NULL,
    mode = c("soft", "presence", "balanced"),
    min_per_facet = 1L,
    max_imbalance = 1L,
    duplicate_cluster_id = NULL) {
  mode <- match.arg(mode)
  if (is.null(names(factor_assignment))) names(factor_assignment) <- selected_items
  if (.semantica_duplicate_conflict(selected_items, duplicate_cluster_id)) {
    return(list(active = TRUE, mode = mode, passed = FALSE, table = data.frame(),
      reasons = "duplicate_cluster_violation"))
  }
  if (!is.null(i_per_f)) {
    counts <- table(factor(factor_assignment[selected_items], levels = names(i_per_f)))
    if (length(selected_items) != sum(i_per_f) || any(as.integer(counts) != i_per_f)) {
      return(list(active = TRUE, mode = mode, passed = FALSE, table = data.frame(),
        reasons = "factor_cardinality_violation"))
    }
  }
  min_per_facet <- suppressWarnings(as.integer(min_per_facet[1L]))
  max_imbalance <- suppressWarnings(as.integer(max_imbalance[1L]))
  if (!is.finite(min_per_facet) || min_per_facet < 0L) min_per_facet <- 1L
  if (!is.finite(max_imbalance) || max_imbalance < 0L) max_imbalance <- 1L

  inactive <- identical(mode, "soft") || is.null(item_facet_lookup) ||
    is.null(facets_by_factor) || !length(facets_by_factor)
  if (inactive) {
    return(list(
      active = FALSE,
      mode = mode,
      passed = TRUE,
      table = data.frame(),
      reasons = character(0L)
    ))
  }

  selected_items <- as.character(selected_items)
  factor_names <- names(factor_assignment)
  factor_assignment <- as.character(factor_assignment)
  if (is.null(factor_names) || length(factor_names) != length(factor_assignment)) {
    factor_names <- selected_items
  }
  names(factor_assignment) <- factor_names
  factors <- intersect(unique(factor_assignment), names(facets_by_factor))
  rows <- lapply(factors, function(f) {
    f_items <- selected_items[factor_assignment[selected_items] == f]
    available <- unique(as.character(facets_by_factor[[f]] %||% character(0L)))
    available <- available[!is.na(available) & nzchar(trimws(available))]
    if (!length(available)) {
      return(data.frame(
        factor = f, facet = NA_character_, selected_n = length(f_items),
        facet_n = NA_integer_, min_required = 0L, max_allowed = NA_integer_,
        presence_pass = TRUE, balance_pass = TRUE, stringsAsFactors = FALSE
      ))
    }
    selected_facets <- as.character(item_facet_lookup[f_items])
    counts <- table(factor(selected_facets, levels = available), useNA = "no")
    n_target <- if (!is.null(i_per_f) && f %in% names(i_per_f)) {
      as.integer(i_per_f[[f]])
    } else {
      length(f_items)
    }
    min_required <- rep(min_per_facet, length(available))
    observed_counts <- as.integer(counts)
    max_allowed <- if (identical(mode, "balanced") && length(observed_counts)) {
      rep(min(observed_counts) + max_imbalance, length(available))
    } else {
      rep(Inf, length(available))
    }
    data.frame(
      factor = f,
      facet = available,
      selected_n = length(f_items),
      facet_n = as.integer(counts),
      min_required = as.integer(min_required),
      max_allowed = as.numeric(max_allowed),
      presence_pass = observed_counts >= as.integer(min_required),
      balance_pass = if (identical(mode, "balanced")) {
        (max(observed_counts) - min(observed_counts) <= max_imbalance) &
          observed_counts <= max_allowed & sum(observed_counts) == length(f_items)
      } else {
        TRUE
      },
      stringsAsFactors = FALSE
    )
  })
  tab <- if (length(rows)) do.call(rbind, rows) else data.frame()
  if (!nrow(tab)) {
    return(list(active = FALSE, mode = mode, passed = TRUE, table = tab, reasons = character(0L)))
  }
  row_pass <- tab$presence_pass & tab$balance_pass
  bad <- tab[!row_pass, , drop = FALSE]
  reasons <- if (nrow(bad)) {
    unique(vapply(seq_len(nrow(bad)), function(i) {
      z <- bad[i, , drop = FALSE]
      sprintf(
        "%s/%s: selected=%d, required>=%d%s",
        z$factor, z$facet, z$facet_n, z$min_required,
        if (identical(mode, "balanced") && is.finite(z$max_allowed)) {
          sprintf(", allowed<=%d", as.integer(z$max_allowed))
        } else ""
      )
    }, character(1L)))
  } else character(0L)

  list(
    active = TRUE,
    mode = mode,
    passed = all(row_pass),
    table = tab,
    reasons = reasons
  )
}


.semantica_facet_pool_feasibility <- function(
    eligible_items,
    item_facet_lookup = NULL,
    facets_by_factor = NULL,
    i_per_f = NULL,
    mode = c("soft", "presence", "balanced"),
    min_per_facet = 1L,
    max_imbalance = 1L) {
  mode <- match.arg(mode)
  if (identical(mode, "soft") || is.null(item_facet_lookup) ||
      is.null(facets_by_factor) || is.null(i_per_f)) {
    return(list(active = FALSE, feasible = TRUE, table = data.frame(), reasons = character(0L)))
  }
  factors <- intersect(names(i_per_f), names(facets_by_factor))
  rows <- lapply(factors, function(f) {
    facets <- unique(as.character(facets_by_factor[[f]] %||% character(0L)))
    facets <- facets[!is.na(facets) & nzchar(trimws(facets))]
    items <- as.character(eligible_items[[f]] %||% character(0L))
    target <- as.integer(i_per_f[[f]])
    if (!length(facets)) {
      return(data.frame(
        factor = f, facet = NA_character_, eligible_n = length(items),
        min_required = 0L, max_allowed = Inf, factor_feasible = TRUE,
        stringsAsFactors = FALSE
      ))
    }
    counts <- table(factor(as.character(item_facet_lookup[items]), levels = facets), useNA = "no")
    available_counts <- as.integer(counts)
    mins <- rep(as.integer(min_per_facet), length(facets))
    per_facet_ok <- available_counts >= mins
    if (identical(mode, "balanced")) {
      min_candidates <- seq.int(
        from = as.integer(min_per_facet),
        to = max(as.integer(min_per_facet), floor(target / length(facets)))
      )
      balance_feasible <- any(vapply(min_candidates, function(m) {
        lower <- pmax(mins, m)
        upper <- pmin(available_counts, m + as.integer(max_imbalance))
        all(upper >= lower) && sum(lower) <= target && sum(upper) >= target
      }, logical(1L)))
      maxs <- rep(NA_real_, length(facets))
      capacity_ok <- balance_feasible
    } else {
      maxs <- rep(Inf, length(facets))
      capacity_ok <- sum(pmin(available_counts, maxs)) >= target
    }
    factor_feasible <- all(per_facet_ok) &&
      sum(mins) <= target &&
      capacity_ok &&
      length(items) >= target
    data.frame(
      factor = f,
      facet = facets,
      eligible_n = as.integer(counts),
      min_required = as.integer(mins),
      max_allowed = as.numeric(maxs),
      factor_feasible = factor_feasible,
      stringsAsFactors = FALSE
    )
  })
  tab <- if (length(rows)) do.call(rbind, rows) else data.frame()
  if (!nrow(tab)) {
    return(list(active = FALSE, feasible = TRUE, table = tab, reasons = character(0L)))
  }
  factor_ok <- tapply(tab$factor_feasible, tab$factor, all)
  bad_f <- names(factor_ok)[!factor_ok]
  reasons <- vapply(bad_f, function(f) {
    z <- tab[tab$factor == f, , drop = FALSE]
    deficits <- z[z$eligible_n < z$min_required, , drop = FALSE]
    if (nrow(deficits)) {
      paste0(
        f, ": insufficient eligible items for ",
        paste(sprintf("%s (%d<%d)", deficits$facet, deficits$eligible_n, deficits$min_required), collapse = ", ")
      )
    } else {
      paste0(f, ": eligible facet capacities cannot satisfy the ", mode, " blueprint")
    }
  }, character(1L))
  list(
    active = TRUE,
    feasible = all(factor_ok),
    table = tab,
    reasons = reasons
  )
}


.semantica_within_pair_stats <- function(items, cosine_sim_matrix) {
  items <- intersect(as.character(items), rownames(cosine_sim_matrix))
  if (length(items) < 2L) {
    return(c(mean = NA_real_, sd = NA_real_, n_pairs = 0))
  }
  block <- cosine_sim_matrix[items, items, drop = FALSE]
  values <- as.numeric(block[lower.tri(block)])
  values <- values[is.finite(values)]
  if (!length(values)) {
    return(c(mean = NA_real_, sd = NA_real_, n_pairs = 0))
  }
  c(
    mean = mean(values),
    sd = if (length(values) > 1L) stats::sd(values) else 0,
    n_pairs = length(values)
  )
}

# Content coverage is evaluated relative to the actual ACO-eligible item pool.
# Mean and dispersion of within-factor similarities are retained separately so
# the optimizer does not equate broader coverage with indiscriminately lower
# similarity or rely on a universal embedding threshold.
.semantica_content_coverage_profile <- function(selected_items, selected_factor_assignment,
                                                pool_items_by_factor, cosine_sim_matrix,
                                                facet_coverage = NA_real_,
                                                duplicate_penalty = NA_real_) {
  factors <- intersect(
    names(pool_items_by_factor),
    unique(as.character(selected_factor_assignment))
  )
  rows <- lapply(factors, function(f) {
    selected <- names(selected_factor_assignment)[
      as.character(selected_factor_assignment) == f
    ]
    pool <- pool_items_by_factor[[f]] %||% character(0L)
    pool_stats <- .semantica_within_pair_stats(pool, cosine_sim_matrix)
    selected_stats <- .semantica_within_pair_stats(selected, cosine_sim_matrix)
    data.frame(
      factor = f,
      pool_mean = unname(pool_stats[["mean"]]),
      selected_mean = unname(selected_stats[["mean"]]),
      mean_shift = unname(selected_stats[["mean"]] - pool_stats[["mean"]]),
      pool_sd = unname(pool_stats[["sd"]]),
      selected_sd = unname(selected_stats[["sd"]]),
      sd_shift = unname(selected_stats[["sd"]] - pool_stats[["sd"]]),
      pool_pairs = as.integer(pool_stats[["n_pairs"]]),
      selected_pairs = as.integer(selected_stats[["n_pairs"]]),
      stringsAsFactors = FALSE
    )
  })
  by_factor <- if (length(rows)) do.call(rbind, rows) else data.frame(
    factor = character(0L), pool_mean = numeric(0L), selected_mean = numeric(0L),
    mean_shift = numeric(0L), pool_sd = numeric(0L), selected_sd = numeric(0L),
    sd_shift = numeric(0L), pool_pairs = integer(0L), selected_pairs = integer(0L),
    stringsAsFactors = FALSE
  )
  mean_abs_shift <- if (nrow(by_factor) && any(is.finite(by_factor$mean_shift))) {
    mean(abs(by_factor$mean_shift[is.finite(by_factor$mean_shift)]))
  } else NA_real_
  sd_abs_shift <- if (nrow(by_factor) && any(is.finite(by_factor$sd_shift))) {
    mean(abs(by_factor$sd_shift[is.finite(by_factor$sd_shift)]))
  } else NA_real_

  list(
    facet_coverage = suppressWarnings(as.numeric(facet_coverage[1L])),
    redundancy_control = suppressWarnings(as.numeric(duplicate_penalty[1L])),
    within_mean_abs_shift = mean_abs_shift,
    within_dispersion_abs_shift = sd_abs_shift,
    mean_preservation = if (is.finite(mean_abs_shift)) -mean_abs_shift else NA_real_,
    dispersion_preservation = if (is.finite(sd_abs_shift)) -sd_abs_shift else NA_real_,
    by_factor = by_factor,
    pool_scope = "aco_eligible_candidate_pool_after_guards_and_cohesion_filter",
    interpretation = paste(
      "Coverage diagnostics compare the selected form with the eligible item pool.",
      "Mean and dispersion preservation are reported separately; no universal",
      "semantic-similarity cutoff is imposed."
    )
  )
}

.semantica_lower_guard_multiplier <- function(value, threshold, floor = 0.05) {
  value <- suppressWarnings(as.numeric(value[1L]))
  threshold <- suppressWarnings(as.numeric(threshold[1L]))
  if (!is.finite(value) || !is.finite(threshold) || threshold <= 0) return(1.0)
  if (value >= threshold) 1.0 else max(floor, value / max(threshold, 1e-6))
}

.semantica_upper_guard_multiplier <- function(value, threshold, floor = 0.05) {
  value <- suppressWarnings(as.numeric(value[1L]))
  threshold <- suppressWarnings(as.numeric(threshold[1L]))
  if (!is.finite(value) || !is.finite(threshold)) return(1.0)
  if (value <= threshold) return(1.0)
  scale <- max(1 - threshold, 0.05)
  max(floor, exp(-2.0 * (value - threshold) / scale))
}

compute_psychometric_guard_penalty <- function(fit_result, min_loading_quality = 0.35,
                                               min_ave = 0.30,
                                               min_primary_loading = 0.40,
                                               min_primary_prop_ge_50 = 0.70,
                                               min_simple_structure = NULL,
                                               min_correct_dominance = NULL,
                                               max_cross_loading = NULL,
                                               htmt_guard_threshold = Inf,
                                               pfa_result = NULL,
                                               pfa_max_abs_loading = Inf,
                                               ave_warning_action = c("penalty", "final_constraint"),
                                               warning_penalty = 0.85,
                                               guard_action = c("penalty", "final_constraint", "report_only")) {
  guard_action <- match.arg(guard_action)
  ave_warning_action <- match.arg(ave_warning_action)
  if (!is.finite(.semantica_metric_scalar(warning_penalty)))
    stop("warning_penalty must be one finite numeric value.", call. = FALSE)
  lower <- list(loading_quality = min_loading_quality, ave = min_ave,
                min_primary_loading = min_primary_loading,
                primary_ge_50 = min_primary_prop_ge_50,
                simple_structure = min_simple_structure,
                correct_dominance = min_correct_dominance)
  upper <- list(max_cross_loading = max_cross_loading, htmt_max = htmt_guard_threshold,
                pfa_max_abs_loading = pfa_max_abs_loading)
  thresholds <- c(lower, upper)
  threshold <- vapply(thresholds, .semantica_metric_scalar, numeric(1L))
  # NULL and infinite bounds explicitly disable criteria. Malformed bounds fail
  # at configuration resolution rather than disappearing from the evidence table.
  for (id in names(thresholds)) {
    x <- thresholds[[id]]
    if (!is.null(x) && (!is.numeric(x) || length(x) != 1L || is.na(x)))
      stop(sprintf("Invalid scalar guard threshold: %s", id), call. = FALSE)
  }
  direction <- c(rep(">=", length(lower)), rep("<=", length(upper)))
  active <- is.finite(threshold) & (direction != ">=" | threshold > 0)
  spec <- data.frame(criterion = names(thresholds), threshold = unname(threshold),
                     direction = direction, constraint_active = active,
                     stringsAsFactors = FALSE)
  spec <- rbind(data.frame(criterion = "converged", threshold = 1,
    direction = "==", constraint_active = TRUE), spec,
    data.frame(criterion = "ave_warnings", threshold = 0, direction = "==",
      constraint_active = identical(ave_warning_action, "final_constraint")))
  sdg <- fit_result$structure_diagnostics
  pfa_peak <- pfa_result$max_abs_loading_observed
  if (isTRUE(pfa_result$available) && !is.finite(.semantica_metric_scalar(pfa_peak)) &&
      is.matrix(pfa_result$loadings)) pfa_peak <- max(abs(pfa_result$loadings))
  if (!isTRUE(pfa_result$available)) pfa_peak <- NA_real_
  measurements <- list(loading_quality = if ("raw_loading_quality" %in% names(fit_result)) fit_result$raw_loading_quality else fit_result$loading_quality, ave = fit_result$ave,
    min_primary_loading = sdg$min_primary_loading, primary_ge_50 = sdg$primary_ge_50,
    simple_structure = sdg$simple_structure, correct_dominance = sdg$correct_dominance,
    max_cross_loading = sdg$max_cross_loading, htmt_max = fit_result$htmt_max,
    pfa_max_abs_loading = pfa_peak)
  measurements$ave_warnings <- if (is.null(fit_result$ave_warnings)) NA_real_ else
    as.numeric(length(fit_result$ave_warnings))
  conv_measurement <- fit_result$converged
  measurements$converged <- if (is.logical(conv_measurement) &&
    length(conv_measurement) == 1L && !is.na(conv_measurement)) as.numeric(conv_measurement) else NA_real_
  statuses <- list(htmt_max = fit_result$htmt_status)
  if (!isTRUE(fit_result$converged) || identical(fit_result$admissible, FALSE)) {
    # Keep penalty aliases, but do not label failed-fit placeholders as measurements.
    esem_metrics <- setdiff(names(measurements), c("converged", "pfa_max_abs_loading"))
    statuses[esem_metrics] <- rep(list("unavailable"), length(esem_metrics))
  }
  criteria_df <- .semantica_evaluate_criteria(spec, measurements,
    statuses = statuses,
    role = ifelse(spec$criterion == "converged", "numerical_admissibility",
      if (guard_action == "final_constraint") "final_constraint" else "optimization_utility"))
  criteria_df$multiplier <- vapply(seq_len(nrow(criteria_df)), function(i) {
    r <- criteria_df[i, ]
    if (r$criterion == "ave_warnings" && is.finite(r$value) && r$value > 0)
      return(warning_penalty)
    if (r$state %in% c("inactive", "not_applicable")) return(1)
    if (r$state == "unavailable") return(0.05)
    if (r$direction == "==") return(if (r$passed) 1 else 0.05)
    if (r$direction == ">=") .semantica_lower_guard_multiplier(r$value, r$threshold)
    else .semantica_upper_guard_multiplier(r$value, r$threshold)
  }, numeric(1L))
  criteria_df$role[criteria_df$criterion == "ave_warnings"] <-
    if (ave_warning_action == "final_constraint") "final_constraint" else "optimization_utility"
  if (guard_action == "report_only") {
    criteria_df$role[criteria_df$constraint_active & criteria_df$criterion != "converged"] <- "diagnostic"
    criteria_df$multiplier[] <- 1
  }
  resolved_configuration <- list(criteria = criteria_df[, c("criterion", "threshold",
    "direction", "constraint_active", "role", "evidence_source", "policy_version")],
    guard_action = guard_action, ave_warning_action = ave_warning_action,
    warning_penalty = warning_penalty, missing_required_multiplier = .05)
  criteria_df$resolved_configuration_hash <- .semantica_criterion_config_hash(resolved_configuration)
  converged <- isTRUE(fit_result$converged)
  penalty <- if (converged) prod(criteria_df$multiplier) else 0.05
  out <- if (guard_action == "report_only") 1 else max(0.05, min(1, penalty))
  attr(out, "diagnostics") <- list(
    passed = converged && all(criteria_df$passed), converged = converged,
    criteria = criteria_df, penalty = out, ave_warning_action = ave_warning_action,
    guard_action = guard_action,
    resolved_configuration_hash = unique(criteria_df$resolved_configuration_hash)[1L],
    missing_data_policy = if (guard_action == "report_only") "unavailable_reported_without_selection_penalty" else "required_unavailable_blocks_acceptance_multiplier_0.05",
    policy_version = "legacy-integrity-v2",
    resolved_configuration = resolved_configuration,
    note = paste("Threshold-relative semantic-proxy decision utilities; unavailable",
                 "evidence is distinct from an observed failure. No participant validity claim.")
  )
  out
}

# Constraint violation is intentionally separate from the scalar guard penalty.
# A hard final guard still rejects any nonzero violation, but a bounded repair
# needs to distinguish candidates that are moving toward feasibility from those
# that are merely different ways of failing the same screen.
.semantica_guard_violation <- function(diagnostics = NULL) {
  criteria <- diagnostics$criteria %||% NULL
  empty <- data.frame(
    criterion = character(0L), value = numeric(0L), threshold = numeric(0L),
    direction = character(0L), passed = logical(0L), constraint_active = logical(0L),
    violation = numeric(0L), stringsAsFactors = FALSE
  )
  if (!is.data.frame(criteria) || !nrow(criteria)) {
    return(list(
      passed = isTRUE(diagnostics$passed), n_failed = Inf,
      total = if (isTRUE(diagnostics$passed)) 0 else Inf,
      max = if (isTRUE(diagnostics$passed)) 0 else Inf,
      criteria = empty,
      note = "No criterion table was available to quantify guard violation."
    ))
  }
  active <- criteria$constraint_active %||% rep(TRUE, nrow(criteria))
  active <- as.logical(active)
  active[is.na(active)] <- TRUE
  value <- suppressWarnings(as.numeric(criteria$value))
  threshold <- suppressWarnings(as.numeric(criteria$threshold))
  direction <- as.character(criteria$direction)
  violation <- numeric(nrow(criteria))
  for (i in seq_len(nrow(criteria))) {
    if (!isTRUE(active[[i]])) next
    state <- if ("state" %in% names(criteria)) criteria$state[[i]] else ""
    if (identical(state, "not_applicable")) next
    if (identical(state, "unavailable")) { violation[[i]] <- 1; next }
    if (!is.finite(value[[i]]) || !is.finite(threshold[[i]])) {
      # An inactive upper bound is represented by Inf; every other non-finite
      # active criterion is an unresolved constraint rather than a free pass.
      if (identical(direction[[i]], "<=") && is.infinite(threshold[[i]]) && threshold[[i]] > 0) next
      violation[[i]] <- 1
    } else if (identical(direction[[i]], ">=")) {
      violation[[i]] <- max(0, (threshold[[i]] - value[[i]]) / max(abs(threshold[[i]]), 0.05))
    } else if (identical(direction[[i]], "<=")) {
      violation[[i]] <- max(0, (value[[i]] - threshold[[i]]) / max(1 - threshold[[i]], 0.05))
    } else if (identical(direction[[i]], "==")) {
      violation[[i]] <- if (isTRUE(criteria$passed[[i]])) 0 else 1
    } else {
      violation[[i]] <- if (isTRUE(criteria$passed[[i]])) 0 else 1
    }
  }
  out <- data.frame(
    criterion = as.character(criteria$criterion), value = value, threshold = threshold,
    direction = direction, passed = as.logical(criteria$passed),
    constraint_active = active, violation = violation,
    stringsAsFactors = FALSE
  )
  failed <- active & (!isTRUE(diagnostics$passed) | violation > 0) & violation > 0
  list(
    passed = !any(failed),
    n_failed = as.integer(sum(failed)),
    total = sum(violation[active], na.rm = TRUE),
    max = if (any(active)) max(violation[active], na.rm = TRUE) else 0,
    criteria = out,
    note = paste(
      "Normalized violations preserve the analyst-declared guardrails for",
      "feasibility-first comparison; they do not alter thresholds or loadings."
    )
  )
}

.semantica_compare_guard_feasibility <- function(candidate, incumbent,
                                                  tolerance = 1e-12) {
  cand <- candidate$guard_violation %||% .semantica_guard_violation(candidate$guard_diagnostics)
  inc <- incumbent$guard_violation %||% .semantica_guard_violation(incumbent$guard_diagnostics)
  if (isTRUE(cand$passed) != isTRUE(inc$passed)) return(isTRUE(cand$passed))
  if (isTRUE(cand$passed)) return(NA)
  cand_key <- c(cand$n_failed, cand$total, cand$max)
  inc_key <- c(inc$n_failed, inc$total, inc$max)
  for (i in seq_along(cand_key)) {
    if (is.finite(cand_key[[i]]) && !is.finite(inc_key[[i]])) return(TRUE)
    if (!is.finite(cand_key[[i]]) && is.finite(inc_key[[i]])) return(FALSE)
    if (is.finite(cand_key[[i]]) && is.finite(inc_key[[i]]) &&
        abs(cand_key[[i]] - inc_key[[i]]) > tolerance) {
      return(cand_key[[i]] < inc_key[[i]])
    }
  }
  FALSE
}

.semantica_guard_failure_summary <- function(evaluations = list()) {
  evaluations <- Filter(Negate(is.null), evaluations)
  if (!length(evaluations)) {
    return(list(n_candidates = 0L, best_index = NA_integer_, best = NULL,
                failed_criteria = data.frame()))
  }
  violations <- lapply(evaluations, function(x) {
    x$guard_violation %||% .semantica_guard_violation(x$guard_diagnostics)
  })
  passed <- vapply(violations, function(x) isTRUE(x$passed), logical(1L))
  n_failed <- vapply(violations, function(x) as.numeric(x$n_failed %||% Inf), numeric(1L))
  total <- vapply(violations, function(x) as.numeric(x$total %||% Inf), numeric(1L))
  maximum <- vapply(violations, function(x) as.numeric(x$max %||% Inf), numeric(1L))
  proposal <- vapply(evaluations, function(x) {
    value <- suppressWarnings(as.numeric(x$proposal_score %||% -Inf))
    if (length(value) == 1L && is.finite(value)) value else -Inf
  }, numeric(1L))
  best_index <- order(!passed, n_failed, total, maximum, -proposal, na.last = TRUE)[[1L]]
  criteria_rows <- lapply(seq_along(violations), function(i) {
    z <- violations[[i]]$criteria
    if (!is.data.frame(z) || !nrow(z)) return(NULL)
    z$archive_index <- i
    z
  })
  criteria <- do.call(rbind, Filter(Negate(is.null), criteria_rows))
  failed_criteria <- if (!is.null(criteria) && nrow(criteria)) {
    z <- criteria[criteria$constraint_active & criteria$violation > 0, , drop = FALSE]
    if (nrow(z)) {
      counts <- stats::aggregate(
        z$archive_index, by = list(criterion = z$criterion), FUN = length
      )
      names(counts)[[2L]] <- "failed_candidates"
      severity <- stats::aggregate(z$violation, by = list(criterion = z$criterion), FUN = min)
      names(severity)[[2L]] <- "best_normalized_violation"
      merge(counts, severity, by = "criterion", sort = FALSE)
    } else data.frame(criterion = character(), failed_candidates = integer(), best_normalized_violation = numeric())
  } else data.frame(criterion = character(), failed_candidates = integer(), best_normalized_violation = numeric())
  list(
    n_candidates = length(evaluations),
    best_index = best_index,
    best = violations[[best_index]],
    failed_criteria = failed_criteria
  )
}


.semantica_guard_failure_reasons <- function(diagnostics) {
  criteria <- diagnostics$criteria %||% NULL
  if (!is.data.frame(criteria) || !nrow(criteria)) return(character(0L))
  active <- criteria$constraint_active %||% rep(TRUE, nrow(criteria))
  active <- as.logical(active)
  active[is.na(active)] <- TRUE
  failed <- criteria[active & !is.na(criteria$passed) & !criteria$passed, , drop = FALSE]
  if (!nrow(failed)) return(character(0L))
  labels <- c(
    converged = "ESEM convergence",
    loading_quality = "loading-quality index",
    ave = "AVE",
    min_primary_loading = "minimum primary loading",
    primary_ge_50 = "primary loadings >= .50 proportion",
    simple_structure = "simple-structure proportion",
    correct_dominance = "correct-dominance proportion",
    max_cross_loading = "maximum cross-loading",
    htmt_max = "HTMT-like overlap",
    pfa_max_abs_loading = "maximum absolute PFA loading",
    ave_warnings = "AVE warning count"
  )
  vapply(seq_len(nrow(failed)), function(i) {
    row <- failed[i, , drop = FALSE]
    key <- as.character(row$criterion[[1L]])
    label <- unname(labels[key])
    if (!length(label) || is.na(label) || !nzchar(label)) label <- gsub("_", " ", key)
    value <- suppressWarnings(as.numeric(row$value[[1L]]))
    threshold <- suppressWarnings(as.numeric(row$threshold[[1L]]))
    direction <- as.character(row$direction[[1L]])
    if ("state" %in% names(row) && identical(row$state[[1L]], "unavailable")) {
      return(sprintf("%s unavailable: %s", label, row$reason[[1L]]))
    }
    if (is.finite(value) && is.finite(threshold) && direction %in% c(">=", "<=")) {
      sprintf("%s %.3f %s %.3f", label, value, if (direction == ">=") "<" else ">", threshold)
    } else if (is.finite(value) && is.finite(threshold) && identical(direction, "==")) {
      sprintf("%s %.3f did not meet %.3f", label, value, threshold)
    } else {
      sprintf("%s did not meet its configured reference", label)
    }
  }, character(1L), USE.NAMES = FALSE)
}

.semantica_proxy_validity_dimensions <- function(structural_diagnostics,
                                                content_coverage,
                                                operational_feasible = TRUE,
                                                participant_response_available = FALSE,
                                                nomological_proxy_available = FALSE,
                                                representation_note = NULL,
                                                content_alignment_available = NA) {
  structural_available <- is.list(structural_diagnostics) &&
    is.data.frame(structural_diagnostics$criteria)
  structural_status <- if (!structural_available) {
    "not_established"
  } else if (isTRUE(structural_diagnostics$passed)) {
    "configured_references_met"
  } else {
    "configured_references_not_met"
  }
  list(
    operational = list(
      status = if (isTRUE(operational_feasible)) "feasible" else "infeasible"
    ),
    content = list(
      status = if (!is.list(content_coverage)) {
        "not_established"
      } else if (identical(content_alignment_available, FALSE)) {
        "partial_proxy_alignment_unavailable"
      } else {
        "descriptive_proxy_available"
      },
      profile = content_coverage,
      definition_alignment = if (isTRUE(content_alignment_available)) {
        "available"
      } else if (identical(content_alignment_available, FALSE)) {
        "unavailable"
      } else {
        "not_requested_or_unknown"
      },
      note = paste(
        "Content evidence is pool-relative and descriptive. Facet coverage, redundancy,",
        "and semantic breadth are reported separately from item-to-definition alignment;",
        "an unavailable alignment diagnostic is not treated as available evidence."
      )
    ),
    structural = list(
      status = structural_status,
      evidence_basis = "sample_free_embedding_proxy",
      guard = structural_diagnostics,
      participant_response_validation_available = isTRUE(participant_response_available),
      reasons = .semantica_guard_failure_reasons(structural_diagnostics %||% list()),
      note = paste(
        "Sample-free structural proxy references describe one screening dimension and do not",
        "establish or invalidate the overall psychological construct representation."
      )
    ),
    nomological = list(
      status = if (nomological_proxy_available) "semantic_theory_proxy_only" else "not_empirically_tested"
    ),
    criterion = list(status = "not_observed"),
    robustness = list(
      status = "descriptive",
      note = representation_note %||% "Representation robustness is reported separately from validity conclusions."
    ),
    overall_interpretation = paste(
      "SEMANTICA reports a multidimensional proxy-evidence profile rather than",
      "treating structural fit or simple structure as a global validity verdict."
    )
  )
}

.semantica_item_relative_profiles <- function(items_by_factor, cosine_sim_matrix, factors,
                                             within_similarity_target = NULL,
                                             within_similarity_band = 0.08) {
  all_items <- unique(unlist(items_by_factor[factors], use.names = FALSE))
  all_items <- intersect(all_items, rownames(cosine_sim_matrix))
  profiles <- list()
  band <- suppressWarnings(as.numeric(within_similarity_band[1L]))
  if (!is.finite(band) || band <= 0) band <- 0.08
  for (f in factors) {
    f_items <- intersect(items_by_factor[[f]], all_items)
    other_items <- setdiff(all_items, f_items)
    if (length(f_items) == 0L) {
      profiles[[f]] <- data.frame()
      next
    }
    target <- if (!is.null(within_similarity_target) && f %in% names(within_similarity_target)) {
      suppressWarnings(as.numeric(within_similarity_target[[f]]))
    } else NA_real_
    rows <- lapply(f_items, function(item) {
      own <- setdiff(f_items, item)
      within <- if (length(own) > 0L) as.numeric(cosine_sim_matrix[item, own, drop = TRUE]) else numeric(0L)
      between <- if (length(other_items) > 0L) as.numeric(cosine_sim_matrix[item, other_items, drop = TRUE]) else numeric(0L)
      within <- within[is.finite(within)]
      between <- between[is.finite(between)]
      rel <- .semantica_robust_relative_gap(within, between)
      cohesion <- if (length(within) > 0L) stats::median(within, na.rm = TRUE) else NA_real_
      target_loss <- if (is.finite(target) && is.finite(cohesion)) {
        max(0, abs(cohesion - target) - band)
      } else 0
      # The same declared target band used by the scale objective serves only
      # as a soft cohesion/redundancy guard.  No additional cosine threshold or
      # provider-specific calibration constant is introduced here.
      cohesion_guard <- 1 / (1 + target_loss / band)
      relative_score <- suppressWarnings(as.numeric(rel$conservative_score))
      if (!is.finite(relative_score)) relative_score <- 0
      data.frame(
        item = item,
        relative_score = relative_score,
        guarded_relative_score = relative_score * cohesion_guard,
        stochastic_superiority = rel$stochastic_superiority,
        median_gap = rel$median_gap,
        standardized_gap = rel$standardized_gap,
        cohesion = cohesion,
        cohesion_guard = cohesion_guard,
        stringsAsFactors = FALSE
      )
    })
    profiles[[f]] <- do.call(rbind, rows)
  }
  profiles
}

compute_eligible_items <- function(list_items, cosine_sim_matrix, factors, i_per_f,
                                   cohesion_retention = 0.75, cohesion_floor_abs = 0.15,
                                   within_similarity_target = NULL,
                                   within_similarity_band = 0.08,
                                   semantic_objective_mode = c("relative_conservative", "legacy_target_burden"),
                                   content_alignment_margin = NULL) {
  semantic_objective_mode <- match.arg(semantic_objective_mode)
  cohesion_retention <- suppressWarnings(as.numeric(cohesion_retention[1L]))
  if (!is.finite(cohesion_retention)) cohesion_retention <- 0.75
  cohesion_retention <- min(1, max(0, cohesion_retention))
  eligible <- list()
  use_relative <- identical(semantic_objective_mode, "relative_conservative") && length(factors) > 1L
  relative_profiles <- if (use_relative) {
    .semantica_item_relative_profiles(
      list_items, cosine_sim_matrix, factors,
      within_similarity_target = within_similarity_target,
      within_similarity_band = within_similarity_band
    )
  } else NULL

  for (f in factors) {
    f_items <- list_items[[f]]
    if (length(f_items) <= i_per_f[f]) { eligible[[f]] <- f_items; next }
    f_valid <- intersect(f_items, rownames(cosine_sim_matrix))
    if (length(f_valid) < 2L) { eligible[[f]] <- f_items; next }

    if (use_relative) {
      prof <- relative_profiles[[f]]
      prof <- prof[match(f_valid, prof$item), , drop = FALSE]
      score <- prof$guarded_relative_score
      score[!is.finite(score)] <- -Inf
      finite_score <- score[is.finite(score)]
      if (length(finite_score) > 0L) {
        score_cut <- stats::quantile(
          finite_score, probs = 1 - cohesion_retention,
          na.rm = TRUE, names = FALSE, type = 8
        )
        keep <- f_valid[score >= score_cut]
      } else keep <- character(0L)
      # Preserve the package's established search-freedom safeguard.  If the
      # retention fraction yields too few candidates, replenish by relative
      # discrimination rather than by an absolute cosine target.
      keep_n <- min(length(f_valid), max(i_per_f[f] * 3L, i_per_f[f] + 3L, 4L))
      if (length(keep) < keep_n) {
        align <- if (!is.null(content_alignment_margin)) {
          suppressWarnings(as.numeric(content_alignment_margin[f_valid]))
        } else rep(NA_real_, length(f_valid))
        # Construct-definition margin is a lexicographic tie-breaker, not a
        # weighted substitute for the within-vs-between semantic objective.
        align_ord <- align; align_ord[!is.finite(align_ord)] <- -Inf
        ord <- order(score, align_ord, prof$stochastic_superiority, prof$median_gap,
                     decreasing = TRUE, na.last = TRUE)
        keep <- f_valid[ord[seq_len(keep_n)]]
      }
      eligible[[f]] <- unique(keep)
      next
    }

    # Exact legacy behavior is retained for one-factor scales and for the
    # explicit legacy semantic objective mode.
    block <- cosine_sim_matrix[f_valid, f_valid, drop = FALSE]
    diag(block) <- NA_real_
    cohesion <- rowMeans(block, na.rm = TRUE)
    target <- if (!is.null(within_similarity_target) && f %in% names(within_similarity_target)) within_similarity_target[[f]] else 0.35
    target <- if (is.finite(target)) as.numeric(target) else 0.35
    dev <- abs(cohesion - target)
    dev_cut <- stats::quantile(dev, cohesion_retention, na.rm = TRUE, names = FALSE)
    keep <- f_valid[dev <= dev_cut]
    keep_n <- min(length(f_valid), max(i_per_f[f] * 3L, i_per_f[f] + 3L, 4L))
    if (length(keep) < keep_n) {
      keep <- f_valid[order(dev, cohesion, decreasing = FALSE)][seq_len(keep_n)]
    }
    eligible[[f]] <- keep
  }
  attr(eligible, "selection_basis") <- if (use_relative) {
    "relative_within_between_discrimination_with_target_guard"
  } else "legacy_nearest_within_target"
  eligible
}

compute_item_heuristics <- function(eligible_items, cosine_sim_matrix, factors,
                                    within_similarity_target = NULL,
                                    within_similarity_band = 0.08,
                                    semantic_objective_mode = c("relative_conservative", "legacy_target_burden"),
                                    content_alignment_margin = NULL) {
  semantic_objective_mode <- match.arg(semantic_objective_mode)
  heuristics <- list()
  use_relative <- identical(semantic_objective_mode, "relative_conservative") && length(factors) > 1L
  relative_profiles <- if (use_relative) {
    .semantica_item_relative_profiles(
      eligible_items, cosine_sim_matrix, factors,
      within_similarity_target = within_similarity_target,
      within_similarity_band = within_similarity_band
    )
  } else NULL

  for (f in factors) {
    f_items <- eligible_items[[f]]
    if (length(f_items) < 2L) { heuristics[[f]] <- setNames(rep(1.0, length(f_items)), f_items); next }
    f_valid <- intersect(f_items, rownames(cosine_sim_matrix))
    if (length(f_valid) < 2L) { heuristics[[f]] <- setNames(rep(1.0, length(f_valid)), f_valid); next }

    if (use_relative) {
      prof <- relative_profiles[[f]]
      prof <- prof[match(f_valid, prof$item), , drop = FALSE]
      score <- prof$guarded_relative_score
      score[!is.finite(score)] <- 0
      n <- length(score)
      # A rank-normalized heuristic keeps ACO proposal pressure comparable
      # across embedding backends without introducing a raw-cosine scale.
      # Construct-definition margin is strictly lexicographic: it can break an
      # exact relative-score tie, but can never overturn a better semantic
      # discrimination score or contribute an arbitrary weighted increment.
      align <- if (!is.null(content_alignment_margin)) {
        suppressWarnings(as.numeric(content_alignment_margin[f_valid]))
      } else rep(NA_real_, n)
      align_ord <- align; align_ord[!is.finite(align_ord)] <- -Inf
      if (n <= 1L) {
        h_vals <- rep(1.0, n)
      } else {
        ord <- order(-score, -align_ord, na.last = TRUE)
        dense_rank <- integer(n)
        rank_id <- 1L
        dense_rank[ord[1L]] <- rank_id
        if (n > 1L) {
          for (jj in 2:n) {
            prev <- ord[jj - 1L]; cur <- ord[jj]
            same_score <- abs(score[cur] - score[prev]) <= 1e-12
            same_align <- identical(align_ord[cur], align_ord[prev]) ||
              (is.finite(align_ord[cur]) && is.finite(align_ord[prev]) &&
                 abs(align_ord[cur] - align_ord[prev]) <= 1e-12)
            if (!(same_score && same_align)) rank_id <- rank_id + 1L
            dense_rank[cur] <- rank_id
          }
        }
        if (rank_id <= 1L) {
          h_vals <- rep(1.0, n)
        } else {
          h_vals <- 0.1 + 0.9 * (rank_id - dense_rank) / (rank_id - 1L)
          h_vals[!is.finite(h_vals)] <- 0.1
        }
      }
      heuristics[[f]] <- stats::setNames(h_vals, f_valid)
      next
    }

    block <- cosine_sim_matrix[f_valid, f_valid, drop = FALSE]
    diag(block) <- NA_real_
    cohesion <- rowMeans(block, na.rm = TRUE)
    target <- if (!is.null(within_similarity_target) && f %in% names(within_similarity_target)) within_similarity_target[[f]] else 0.35
    target <- if (is.finite(target)) as.numeric(target) else 0.35
    dev <- abs(cohesion - target)
    dev_range <- max(dev) - min(dev)
    h_vals <- if (dev_range > 1e-6) 0.1 + 0.9 * (max(dev) - dev) / dev_range else rep(1.0, length(dev))
    low_outlier <- cohesion < (target - within_similarity_band)
    h_vals[low_outlier] <- h_vals[low_outlier] * 0.70
    heuristics[[f]] <- stats::setNames(h_vals, f_valid)
  }
  attr(heuristics, "selection_basis") <- if (use_relative) {
    "ranked_relative_within_between_discrimination_with_target_guard"
  } else "legacy_nearest_within_target"
  heuristics
}

# =================================================================
# 11, 11-B, 11-C  FIT FUNCTION, PHEROMONE ENTROPY & UPDATE
# =================================================================
compute_pheromone_entropy <- function(pheromone) {
  p <- pheromone[, "selected"]; p <- p / sum(p); p <- p[p > 0]
  H <- -sum(p * log(p)); H_max <- log(length(p))
  if (H_max < 1e-10) return(0); H / H_max
}

update_pheromone <- function(pheromone, ant_solutions, objectives, rho, ants,
                             mode = c("top_elite", "best_ant", "top_elite_distinct")) {
  mode <- match.arg(mode)
  n_scored <- min(length(ant_solutions), length(objectives))
  if (n_scored < 1L) return(pheromone)
  ant_solutions <- ant_solutions[seq_len(n_scored)]
  objectives <- objectives[seq_len(n_scored)]
  pheromone <- pheromone * (1 - rho)
  add_deposit <- function(v, dep) {
    idx <- cbind(seq_along(v), ifelse(v == 1L, 2L, 1L))
    pheromone[idx] <<- pheromone[idx] + dep
  }
  if (mode == "best_ant") {
    best_idx <- which.max(objectives); v <- ant_solutions[[best_idx]]
    add_deposit(v, 1.0)
  } else {
    if (mode == "top_elite_distinct") {
      ranked <- order(objectives, decreasing = TRUE, na.last = NA)
      ranked <- ranked[is.finite(objectives[ranked])]
      keys <- vapply(ant_solutions, solution_signature, character(1L))
      ranked <- ranked[!duplicated(keys[ranked])]
      ant_solutions <- ant_solutions[ranked]; objectives <- objectives[ranked]
      n_scored <- length(ranked)
      if (!n_scored) {
        pheromone[] <- pmax(0.01, pmin(50, pheromone))
        return(pheromone)
      }
    }
    top_k <- min(n_scored, max(1L, floor(n_scored * 0.20)))
    top_ix <- order(objectives, decreasing = TRUE)[seq_len(top_k)]
    top_objs <- objectives[top_ix]; top_range <- max(top_objs) - min(top_objs)
    top_objs_norm <- if (top_range > 1e-6) (top_objs - min(top_objs)) / top_range else rep(1.0, length(top_objs))
    deposited_sigs <- character(0)
    for (ki in seq_along(top_ix)) {
      k <- top_ix[ki]; dep <- max(top_objs_norm[ki], 0.01); v <- ant_solutions[[k]]
      sig <- paste(sort(which(v == 1L)), collapse = "-")
      if (sig %in% deposited_sigs) next
      deposited_sigs <- c(deposited_sigs, sig)
      add_deposit(v, dep)
    }
  }
  pheromone[] <- pmax(pheromone, 0.01); pheromone[] <- pmin(pheromone, 50.0)
  pheromone
}

solution_signature <- function(vec) paste(sort(which(vec == 1L)), collapse = "-")

update_elite_archive <- function(archive, entries, elite_k,
                                 rank_field = "obj", score_schema = NULL) {
  entries <- Filter(Negate(is.null), entries)
  .semantica_trace_candidates("archive_considered", lapply(entries, `[[`, "vec"),
    list(track = rank_field))
  if (length(entries) == 0L) return(archive)
  combined <- c(archive, entries)
  if (!is.null(score_schema)) {
    schema_ok <- vapply(combined, function(e) {
      identical(as.character(e$score_schema %||% NA_character_), as.character(score_schema))
    }, logical(1L))
    combined <- combined[schema_ok]
  }
  if (length(combined) == 0L) return(list())
  scores <- vapply(combined, function(e) {
    value <- suppressWarnings(as.numeric(e[[rank_field]] %||% -Inf))
    if (length(value) != 1L || !is.finite(value)) -Inf else value
  }, numeric(1L))
  # Initialization must not displace an equally ranked main-search entry,
  # including an injected supported-content witness.
  initialization <- vapply(combined, function(e) identical(e$origin, "initialization"), logical(1L))
  ord <- order(-scores, initialization)
  combined <- combined[ord]
  sig <- vapply(combined, function(e) solution_signature(e$vec), character(1L))
  combined <- combined[!duplicated(sig)]
  retained <- combined[seq_len(min(length(combined), as.integer(elite_k)))]
  .semantica_trace_candidates("archive_retained", lapply(retained, `[[`, "vec"),
    list(track = rank_field))
  if (!is.null(getOption("SEMANTICA.candidate_trace_dir"))) {
    removed <- Filter(function(e) !solution_signature(e$vec) %in%
      vapply(retained, function(x) solution_signature(x$vec), character(1L)), archive)
    .semantica_trace_candidates("archive_evicted", lapply(removed, `[[`, "vec"),
      list(track = rank_field))
  }
  retained
}

.semantica_update_guard_archive <- function(archive, entries, elite_k) {
  entries <- Filter(Negate(is.null), entries)
  combined <- c(archive, entries)
  if (!length(combined)) return(list())
  diagnostics <- lapply(combined, function(entry) {
    entry$guard_violation %||% .semantica_guard_violation(entry$guard_diagnostics)
  })
  passed <- vapply(diagnostics, function(x) isTRUE(x$passed), logical(1L))
  n_failed <- vapply(diagnostics, function(x) as.numeric(x$n_failed %||% Inf), numeric(1L))
  total <- vapply(diagnostics, function(x) as.numeric(x$total %||% Inf), numeric(1L))
  maximum <- vapply(diagnostics, function(x) as.numeric(x$max %||% Inf), numeric(1L))
  proposal <- vapply(combined, function(entry) {
    value <- suppressWarnings(as.numeric(entry$proposal_score %||% -Inf))
    if (length(value) == 1L && is.finite(value)) value else -Inf
  }, numeric(1L))
  # Feasible candidates come first. Infeasible candidates remain ordered by
  # transparent constraint violation, with the existing proposal utility only
  # breaking exact ties.
  ord <- order(!passed, n_failed, total, maximum, -proposal, na.last = TRUE)
  combined <- combined[ord]
  sig <- vapply(combined, function(e) solution_signature(e$vec), character(1L))
  combined <- combined[!duplicated(sig)]
  combined[seq_len(min(length(combined), as.integer(elite_k)))]
}

.semantica_pareto_front <- function(metrics) {
  metrics <- as.data.frame(metrics, stringsAsFactors = FALSE)
  if (!nrow(metrics)) return(integer(0L))
  keep_cols <- vapply(metrics, function(x) any(is.finite(suppressWarnings(as.numeric(x)))), logical(1L))
  metrics <- metrics[, keep_cols, drop = FALSE]
  if (!ncol(metrics)) return(seq_len(nrow(metrics)))
  mat <- as.matrix(data.frame(lapply(metrics, function(x) {
    z <- suppressWarnings(as.numeric(x))
    z[!is.finite(z)] <- -Inf
    z
  }), check.names = FALSE))
  nondominated <- rep(TRUE, nrow(mat))
  for (i in seq_len(nrow(mat))) {
    if (!nondominated[[i]]) next
    for (j in seq_len(nrow(mat))) {
      if (i == j) next
      if (all(mat[j, ] >= mat[i, ]) && any(mat[j, ] > mat[i, ])) {
        nondominated[[i]] <- FALSE
        break
      }
    }
  }
  which(nondominated)
}

.semantica_selection_objectives <- function(evaluation) {
  safe_num <- function(x, default = NA_real_) {
    x <- suppressWarnings(as.numeric(x %||% default))
    if (length(x) != 1L || !is.finite(x)) default else x
  }
  coverage <- evaluation$content_coverage %||% list()
  guard_diag <- evaluation$guard_diagnostics %||% list()
  guard_attainment <- safe_num(evaluation$guard_penalty)
  if (!is.finite(guard_attainment)) {
    guard_attainment <- if (isTRUE(guard_diag$passed)) 1 else if (identical(guard_diag$passed, FALSE)) 0 else NA_real_
  }
  c(
    semantic_separation = safe_num(evaluation$sem_score),
    content_facet_coverage = safe_num(coverage$facet_coverage, safe_num(evaluation$facet_coverage, 1)),
    content_redundancy_control = safe_num(coverage$redundancy_control, safe_num(evaluation$duplicate_penalty, 1)),
    content_mean_preservation = safe_num(coverage$mean_preservation),
    content_dispersion_preservation = safe_num(coverage$dispersion_preservation),
    structural_guard_attainment = guard_attainment,
    esem_fit = safe_num(evaluation$esem_result$score),
    scalar_score = safe_num(evaluation$score, -Inf)
  )
}

.semantica_archive_pareto_metrics <- function(evaluations) {
  rows <- lapply(seq_along(evaluations), function(i) {
    evaluation <- evaluations[[i]]
    objectives <- .semantica_selection_objectives(evaluation)
    sdg <- evaluation$esem_result$structure_diagnostics %||% list()
    primary_loading_quality <- suppressWarnings(as.numeric(sdg$min_primary_loading %||% NA_real_))
    cross_loading <- suppressWarnings(as.numeric(sdg$max_cross_loading %||% NA_real_))
    data.frame(
      archive_index = i,
      as.list(objectives),
      # Backward-compatible descriptive aliases retained in the archive table;
      # they no longer define a separate structural-first Pareto hierarchy.
      primary_loading_quality = if (length(primary_loading_quality) == 1L && is.finite(primary_loading_quality)) primary_loading_quality else NA_real_,
      cross_loading_control = if (length(cross_loading) == 1L && is.finite(cross_loading)) -cross_loading else NA_real_,
      factor_coverage = objectives[["content_facet_coverage"]],
      redundancy_control = objectives[["content_redundancy_control"]],
      guard_passed = isTRUE(evaluation$guard_diagnostics$passed %||% FALSE),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  })
  if (length(rows)) do.call(rbind, rows) else data.frame()
}

.semantica_choose_pareto_archive <- function(evaluations) {
  metrics <- .semantica_archive_pareto_metrics(evaluations)
  if (!nrow(metrics)) return(list(index = NA_integer_, front = integer(0L), metrics = metrics))
  objective_cols <- c(
    "semantic_separation", "content_facet_coverage", "content_redundancy_control",
    "content_mean_preservation", "content_dispersion_preservation",
    "structural_guard_attainment", "esem_fit"
  )
  front <- .semantica_pareto_front(metrics[, objective_cols, drop = FALSE])
  if (!length(front)) front <- seq_len(nrow(metrics))
  z <- metrics[front, , drop = FALSE]
  # Pareto dominance defines the scientifically defensible portfolio.  A single
  # compatibility choice is still required by the legacy API, so among
  # nondominated candidates use the already configured scalar decision utility;
  # do not introduce a second, structural-first hierarchy with new weights.
  ord <- order(-z$scalar_score, z$archive_index, na.last = TRUE)
  list(index = z$archive_index[ord[[1L]]], front = front, metrics = metrics)
}

.semantica_new_archive_state <- function() {
  list(last_signature = NULL, stable_count = 0L, updates = 0L)
}

.semantica_update_archive_state <- function(state, archive) {
  sig <- if (length(archive) == 0L) {
    ""
  } else {
    paste(vapply(archive, function(e) solution_signature(e$vec), character(1L)), collapse = "|")
  }
  unchanged <- !is.null(state$last_signature) && identical(sig, state$last_signature)
  state$stable_count <- if (unchanged) state$stable_count + 1L else 0L
  state$last_signature <- sig
  state$updates <- state$updates + 1L
  state
}

.semantica_stratified_finalists <- function(archives, active_tracks, budget) {
  active_tracks <- intersect(active_tracks, names(archives))
  budget <- as.integer(budget[1L])
  if (!length(active_tracks) || !is.finite(budget) || budget < 1L) return(list())

  # Prefer the most structurally informed track first within each round, while
  # reserving representation from every active evidence track. No scores from
  # different schemas are compared at this stage.
  priority <- c("guard", "esem", "pfa", "semantic")
  tracks <- c(intersect(priority, active_tracks), setdiff(active_tracks, priority))
  pos <- stats::setNames(rep(1L, length(tracks)), tracks)
  finalists <- list()
  sig_to_index <- new.env(parent = emptyenv(), hash = TRUE)

  while (length(finalists) < budget) {
    added_this_round <- FALSE
    for (track in tracks) {
      archive <- archives[[track]] %||% list()
      while (pos[[track]] <= length(archive)) {
        entry <- archive[[pos[[track]]]]
        pos[[track]] <- pos[[track]] + 1L
        sig <- solution_signature(entry$vec)
        if (exists(sig, envir = sig_to_index, inherits = FALSE)) {
          idx <- get(sig, envir = sig_to_index, inherits = FALSE)
          finalists[[idx]]$source_tracks <- unique(c(finalists[[idx]]$source_tracks, track))
          next
        }
        entry$source_tracks <- track
        finalists[[length(finalists) + 1L]] <- entry
        assign(sig, length(finalists), envir = sig_to_index)
        added_this_round <- TRUE
        break
      }
      if (length(finalists) >= budget) break
    }
    if (!added_this_round) break
  }
  finalists
}

fit.function.v2 <- function(selected_vector, run_esem_now = FALSE, effective_esem_weight = 0.50,
                            run_pfa_now = NULL,
                            solution_cache = NULL, solution_history_env = NULL,
                            verbose_decomp = FALSE, return_payload = FALSE,
                            force_full_esem = FALSE, force_esem_refit = FALSE) {
  caller <- parent.frame()
  get_ctx <- function(name) {
    if (exists(name, envir = caller, inherits = TRUE)) {
      get(name, envir = caller, inherits = TRUE)
    } else {
      stop("fit.function.v2: missing ACO context object '", name, "'.")
    }
  }
  get_ctx_optional <- function(name, default = NULL) {
    if (exists(name, envir = caller, inherits = TRUE)) get(name, envir = caller, inherits = TRUE) else default
  }

  item.vector <- get_ctx("item.vector")
  cosine_sim_matrix <- get_ctx("cosine_sim_matrix")
  list.items <- get_ctx("list.items")
  factors <- get_ctx("factors")
  model_info <- get_ctx("model_info")
  item.factor.lookup <- get_ctx_optional("item.factor.lookup")
  item.facet.lookup <- get_ctx_optional("item.facet.lookup")
  facets.by.factor <- get_ctx_optional("facets.by.factor")
  i.per.f <- get_ctx_optional("i.per.f")
  duplicate_cluster_id <- get_ctx_optional("duplicate_cluster_id")
  pfa_objective_active <- (model_info$pfa_mode %||% "off") == "objective" &&
    (model_info$pfa_weight %||% 0) > 0
  if (is.null(run_pfa_now)) run_pfa_now <- pfa_objective_active
  run_pfa_now <- isTRUE(run_pfa_now) && pfa_objective_active
  pfa_guard_active <- is.finite(model_info$pfa_max_abs_loading %||% Inf) &&
    (model_info$pfa_mode %||% "off") != "off"
  run_pfa_eval_now <- run_pfa_now || (isTRUE(run_esem_now) && pfa_guard_active)
  pfa_weight_eff <- max(0, min(1, model_info$pfa_weight %||% 0))
  pfa_failure_policy <- model_info$pfa_failure_policy %||% "semantic_fallback"
  score_with_optional_pfa <- function(sem_score, pfa_score) {
    .semantica_compose_score(sem_score, pfa_score, pfa_active = run_pfa_now,
      pfa_weight = pfa_weight_eff, pfa_failure_policy = pfa_failure_policy,
      stage = "proposal")$proposal
  }

  selected_items <- item.vector[selected_vector == 1L]
  n_selected     <- length(selected_items)
  if (!is.null(item.factor.lookup)) {
    factor_assignment <- item.factor.lookup[selected_items]
    names(factor_assignment) <- selected_items
    factor_idx <- match(factor_assignment, factors)
    items_in_factor <- tabulate(factor_idx, nbins = length(factors))
    names(items_in_factor) <- factors
  } else {
    factor_assignment <- character(n_selected); names(factor_assignment) <- selected_items
    items_in_factor <- integer(length(factors)); names(items_in_factor) <- factors
    for (f_idx in seq_along(factors)) {
      f_name <- factors[f_idx]; mask <- selected_items %in% list.items[[f_idx]]
      factor_assignment[mask] <- f_name; items_in_factor[f_idx] <- sum(mask)
    }
  }
  if (any(items_in_factor < 2L)) return(-Inf)

  facet_constraint <- .semantica_facet_constraint_diagnostics(
    selected_items = selected_items,
    factor_assignment = factor_assignment,
    item_facet_lookup = item.facet.lookup,
    facets_by_factor = facets.by.factor,
    i_per_f = i.per.f,
    mode = model_info$facet_constraint_mode %||% "soft",
    min_per_facet = model_info$facet_min_per_facet %||% 1L,
    max_imbalance = model_info$facet_max_imbalance %||% 1L,
    duplicate_cluster_id = duplicate_cluster_id
  )
  if (isTRUE(facet_constraint$active) && !isTRUE(facet_constraint$passed)) {
    if (isTRUE(return_payload)) {
      return(list(
        score = -Inf,
        key = make_solution_key(selected_vector),
        cache_entry = list(facet_constraint = facet_constraint),
        error = "facet_constraint_violation"
      ))
    }
    return(-Inf)
  }

  cache_key <- make_solution_key(selected_vector)
  content_policy <- model_info$content_policy
  if (!is.null(content_policy)) {
    cached <- if (!is.null(solution_cache)) cache_get(solution_cache, cache_key)
    if (identical(cached$content_policy_id, content_policy$id)) return(cached$search_score)
    preference <- .semantica_content_preference(selected_items, content_policy)
    if (!is.null(solution_cache)) cache_set(solution_cache, cache_key,
      list(search_score = preference$score, total_score = preference$score,
        content_policy_id = content_policy$id))
    if (!is.null(solution_history_env)) .semantica_history_append(solution_history_env,
      list(key = cache_key, search_score = preference$score, total = preference$score))
    return(preference$score)
  }
  cached <- NULL
  if (!is.null(solution_cache)) {
    cached <- cache_get(solution_cache, cache_key)
    if (!is.null(cached) && !run_esem_now) {
      cached_sem <- cached$sem_score
      cached_pfa <- cached$pfa_score
      if (!run_pfa_now && !is.null(cached_sem) && is.finite(cached_sem)) {
        return(cached_sem)
      }
      if (run_pfa_now && !is.null(cached_sem) && is.finite(cached_sem) &&
          !is.null(cached$pfa_result)) {
        return(score_with_optional_pfa(cached_sem, cached_pfa))
      }
    }
    if (!is.null(cached) && run_esem_now && !isTRUE(force_esem_refit) && !is.null(cached$esem_score)) {
      # Recompute the mixture from cached components under the declared
      # objective weight; this keeps all guided solutions comparable.
      cached_sem <- cached$sem_score
      cached_pfa <- cached$pfa_score
      if (!run_pfa_eval_now || !is.null(cached$pfa_result)) {
        guard_penalty <- cached$guard_penalty
        if (is.null(guard_penalty) || !is.finite(guard_penalty)) guard_penalty <- 1.0
        if (isTRUE(model_info$enforce_search_guard_screen) &&
            !isTRUE((cached$guard_diagnostics %||% list())$passed)) return(-Inf)
        guard_weight <- model_info$psychometric_guard_weight %||% 0.50
        base_score <- if (!is.null(cached_sem) && is.finite(cached_sem)) {
          score_with_optional_pfa(cached_sem, cached_pfa)
        } else {
          cached$search_score %||% cached$sem_score
        }
        return(.semantica_mix_esem(base_score, cached$esem_score,
          effective_esem_weight, guard_penalty, guard_weight))
      }
    }
  }

  cos_sub <- tryCatch(extract_similarity_submatrix(cosine_sim_matrix, selected_items), error = function(e) NULL)
  if (is.null(cos_sub)) return(-Inf)

  use_cached_search <- run_esem_now &&
    !is.null(cached) &&
    !is.null(cached$sem_score) &&
    is.finite(cached$sem_score) &&
    (!run_pfa_eval_now || !is.null(cached$pfa_result))
  if (use_cached_search) {
    sem_score <- cached$sem_score
    pfa_result <- cached$pfa_result
    pfa_score <- cached$pfa_score %||% NA_real_
    search_score <- score_with_optional_pfa(sem_score, pfa_score)
  } else {
    dup_penalty <- compute_duplicate_penalty(selected_items, factor_assignment, factors, cos_sub,
      model_info$dup_threshold, duplicate_cluster_id)
    facet_multiplier <- compute_facet_coverage_multiplier(
      selected_items, factor_assignment, item.facet.lookup, facets.by.factor, i.per.f,
      weight = model_info$facet_coverage_weight %||% 0.15
    )
    sem_result <- compute_semantic_sim_index_v2(
      cos_sub, selected_items, factor_assignment, factors,
      model_info$redundancy_threshold, model_info$sigmoid_center, model_info$sigmoid_steepness,
      within_similarity_target = model_info$within_similarity_target,
      within_similarity_band = model_info$within_similarity_band %||% 0.08,
      expected_factor_relations = model_info$expected_factor_relations,
      nomological_weight = model_info$nomological_weight %||% 0,
      semantic_objective_mode = model_info$semantic_objective_mode %||% "relative_conservative",
      semantic_reference = model_info$semantic_reference,
      semantic_cohesion_guard = model_info$semantic_cohesion_guard
    )
    sem_score <- sem_result$sem_score * dup_penalty * facet_multiplier
    pfa_result <- cached$pfa_result
    pfa_score <- cached$pfa_score %||% NA_real_
    search_score <- sem_score
    if (run_pfa_eval_now) {
      pfa_result <- compute_pfa_diagnostics(
        cos_sub, factor_assignment, factors,
        extraction = model_info$pfa_extraction %||% "principal",
        rotation = model_info$pfa_rotation %||% "promax",
        min_loading = model_info$pfa_min_loading %||% 0.40,
        min_margin = model_info$pfa_min_margin,
        max_abs_loading = model_info$pfa_max_abs_loading %||% Inf,
        fit_cache = model_info$fit_cache
      )
      pfa_score <- if (isTRUE(pfa_result$available)) pfa_result$score else NA_real_
      search_score <- score_with_optional_pfa(sem_score, pfa_score)
    }
  }

  if (!run_esem_now) {
    total_score <- search_score
    if (!is.null(solution_cache)) {
      cache_set(solution_cache, cache_key, modifyList(cached %||% list(), list(
        sem_score = sem_score, pfa_score = pfa_score,
        proposal_guidance = sem_result$signed_guidance,
        pfa_result = pfa_result, search_score = search_score,
        total_score = total_score
      )))
      if (!is.null(model_info$reference_context)) {
        entry <- cache_get(solution_cache, cache_key)
        entry$reference <- .semantica_reference_evaluate(model_info$reference_context, selected_items)
        cache_set(solution_cache, cache_key, entry)
      }
    }
    if (!is.null(solution_history_env)) {
      .semantica_history_append(solution_history_env, list(
        key = cache_key, sem_score = sem_score, pfa_score = pfa_score,
        search_score = search_score, esem_score = NA_real_, total = total_score
      ))
    }
    return(total_score)
  }

  if (!isTRUE(force_esem_refit) && !is.null(cached) && !is.null(cached$esem_score)) {
    guard_penalty <- cached$guard_penalty
    if (is.null(guard_penalty) || !is.finite(guard_penalty)) guard_penalty <- 1.0
    if (isTRUE(model_info$enforce_search_guard_screen) &&
        !isTRUE((cached$guard_diagnostics %||% list())$passed)) return(-Inf)
    guard_weight <- model_info$psychometric_guard_weight %||% 0.50
    total_score <- .semantica_mix_esem(search_score, cached$esem_score,
      effective_esem_weight, guard_penalty, guard_weight)
    cache_entry <- modifyList(cached, list(
      sem_score = sem_score, pfa_score = pfa_score, pfa_result = pfa_result,
      search_score = search_score, total_score = total_score
    ))
    if (!is.null(solution_cache)) cache_set(solution_cache, cache_key, cache_entry)
    if (isTRUE(return_payload)) {
      return(list(score = total_score, key = cache_key, cache_entry = cache_entry,
                  error = if (!is.null(cached$fit_result) &&
                    isTRUE(cached$fit_result$converged) &&
                    isTRUE(cached$fit_result$admissible)) {
                    NA_character_
                  } else {
                    .semantica_esem_failure_message(cache_entry)
                  }))
    }
    return(total_score)
  }

  esem_cor <- transform_cosine_for_esem(cos_sub, factor_assignment, factors)
  if (is.null(esem_cor)) {
    total_score <- search_score * (1 - effective_esem_weight)
    cache_entry <- modifyList(cached %||% list(), list(
      sem_score = sem_score, pfa_score = pfa_score, pfa_result = pfa_result,
      search_score = search_score, esem_score = 0, total_score = total_score,
      esem_evaluated = TRUE, esem_fit_started = FALSE,
      fit_result = list(
        converged = FALSE, admissible = FALSE,
        admissibility = list(
          admissible = FALSE,
          reasons = "esem_correlation_transformation_failed"
        )
      )
    ))
    if (!is.null(solution_cache)) cache_set(solution_cache, cache_key, cache_entry)
    if (isTRUE(return_payload)) {
      return(list(score = total_score, key = cache_key, cache_entry = cache_entry,
                  error = "ESEM correlation transformation failed."))
    }
    return(total_score)
  }

  esem_syntax <- build_esem_syntax_safe(selected_items, factor_assignment, factors)
  esem_rotation_args <- prepare_esem_rotation_args(
    model_info$rotation, model_info$rotation_args,
    selected_items, factor_assignment, factors
  )
  esem_run <- run_esem_on_matrix(
    esem_syntax, esem_cor, model_info$n_obs, model_info$estimator,
    model_info$rotation, esem_rotation_args,
    iter_max = if (isTRUE(force_full_esem)) {
      model_info$full_esem_iter_max %||% 2000L
    } else {
      model_info$fast_esem_iter_max %||% 500L
    },
    fallback = isTRUE(force_full_esem) || !isTRUE(model_info$fast_esem),
    return_diagnostics = TRUE, bounds = model_info$esem_bounds %||% "none",
    progress = list(directory = model_info$evaluation_log_dir,
      stage = if (isTRUE(force_full_esem)) "search_full_retry" else "search", key = cache_key)
  )
  esem_fit <- esem_run$fit
  fit_result <- extract_and_score_esem(
    esem_fit, esem_cor, factor_assignment, factors,
    model_info$active_cutoffs, model_info$htmt_threshold, verbose_decomp,
    score_mode = model_info$semantic_esem_score_mode %||% "current",
    htmt_objective_role = model_info$htmt_objective_role %||% "diagnostic"
  )
  fit_result <- .semantica_attach_esem_rejection(fit_result, esem_run)

  esem_score <- fit_result$score
  guard_penalty <- compute_psychometric_guard_penalty(
    fit_result,
    min_ave = model_info$psychometric_guard_min_ave %||% 0.30,
    min_primary_loading = model_info$psychometric_guard_min_loading %||% 0.40,
    min_primary_prop_ge_50 = model_info$psychometric_guard_min_primary_ge_50 %||% 0.70,
    min_simple_structure = model_info$psychometric_guard_min_simple_structure,
    min_correct_dominance = model_info$psychometric_guard_min_dominance,
    max_cross_loading = model_info$psychometric_guard_max_cross_loading,
    htmt_guard_threshold = if (isTRUE(model_info$psychometric_guard_include_htmt)) model_info$htmt_threshold else Inf,
    pfa_result = pfa_result,
    pfa_max_abs_loading = model_info$pfa_max_abs_loading %||% Inf,
    ave_warning_action = model_info$psychometric_guard_ave_warning_action %||% "penalty",
    guard_action = model_info$psychometric_guard_action %||% "penalty"
  )
  guard_diagnostics <- attr(guard_penalty, "diagnostics", exact = TRUE)
  guard_violation <- .semantica_guard_violation(guard_diagnostics)
  guard_weight <- model_info$psychometric_guard_weight %||% 0.50
  total_score <- .semantica_mix_esem(search_score, esem_score,
    effective_esem_weight, guard_penalty, guard_weight)
  cache_entry <- modifyList(cached %||% list(), list(
    sem_score = sem_score, pfa_score = pfa_score, pfa_result = pfa_result,
    search_score = search_score, esem_score = esem_score,
    guard_penalty = guard_penalty, guard_diagnostics = guard_diagnostics,
    guard_violation = guard_violation,
    total_score = total_score,
    esem_evaluated = TRUE, esem_fit_started = TRUE,
    fit_attempt = fit_result$fit_attempt %||%
      esem_run$accepted_attempt %||% NA_integer_,
    solver_attempts_started = esem_run$solver_attempts_started %||% 0L,
    fit_result = fit_result
  ))
  if (!is.null(solution_cache)) cache_set(solution_cache, cache_key, cache_entry)
  if (isTRUE(model_info$enforce_search_guard_screen) && !isTRUE(guard_diagnostics$passed)) {
    return(-Inf)
  }
  if (!is.null(solution_history_env)) {
    .semantica_history_append(solution_history_env, list(
      key = cache_key, sem_score = sem_score, pfa_score = pfa_score,
      search_score = search_score, esem_score = esem_score,
      guard_penalty = guard_penalty, total = total_score
    ))
  }
  if (isTRUE(return_payload)) {
    return(list(score = total_score, key = cache_key, cache_entry = cache_entry,
                error = if (isTRUE(fit_result$converged) && isTRUE(fit_result$admissible)) NA_character_ else .semantica_esem_failure_message(cache_entry)))
  }
  total_score
}

.semantica_esem_failure_reasons <- function(cache_entry = NULL, fallback = NULL) {
  fit_result <- cache_entry$fit_result %||% list()
  admissibility <- fit_result$admissibility %||% list()
  reasons <- admissibility$reasons %||%
    fit_result$rejection_reasons %||%
    cache_entry$rejection_reasons %||%
    fallback %||%
    character(0L)
  reasons <- unique(as.character(unlist(reasons, use.names = FALSE)))
  reasons[!is.na(reasons) & nzchar(reasons)]
}

.semantica_esem_failure_message <- function(cache_entry = NULL,
                                            fallback = "ESEM model did not return an admissible scored solution.") {
  reasons <- .semantica_esem_failure_reasons(cache_entry)
  if (length(reasons) == 0L) return(fallback)
  paste0("ESEM model did not return an admissible scored solution: ",
         paste(reasons, collapse = ", "))
}

.semantica_esem_failure_summary <- function(payloads) {
  reasons <- unlist(lapply(payloads, function(payload) {
    payload <- payload %||% list()
    .semantica_esem_failure_reasons(
      payload$cache_entry,
      fallback = payload$error %||% "unknown_esem_failure"
    )
  }), use.names = FALSE)
  reasons <- reasons[!is.na(reasons) & nzchar(reasons)]
  if (length(reasons) == 0L) return(list(counts = integer(0L), text = ""))
  counts <- sort(table(reasons), decreasing = TRUE)
  text <- paste(sprintf("%s=%d", names(counts), as.integer(counts)), collapse = "; ")
  list(counts = counts, text = text)
}

.semantica_evaluate_esem_worker <- function(task) {
  v <- task$vector
  started <- proc.time()[["elapsed"]]
  # PSOCK serializes task functions by namespace name. Resolve the coordinator's
  # exported implementation rather than an older installed scorer on the worker.
  evaluator <- get0("fit.function.v2", envir = .GlobalEnv, inherits = FALSE, ifnotfound = fit.function.v2)
  task_scope <- get0(".semantica_with_task_seed", envir = .GlobalEnv, inherits = FALSE,
    ifnotfound = .semantica_with_task_seed)
  tryCatch({
    payload <- task_scope(
      task$seed,
      evaluator(
        v,
        run_esem_now = TRUE,
        effective_esem_weight = task$effective_esem_weight,
        run_pfa_now = task$run_pfa_now,
        solution_cache = NULL,
        solution_history_env = NULL,
        return_payload = TRUE,
        force_full_esem = isTRUE(task$force_full_esem),
        force_esem_refit = isTRUE(task$force_esem_refit)
      )
    )
    converged <- !is.null(payload$cache_entry$fit_result) &&
      isTRUE(payload$cache_entry$fit_result$converged)
    admissible <- converged && isTRUE(payload$cache_entry$fit_result$admissible)
    if (!is.finite(payload$score) || !admissible) {
      payload$score <- NA_real_
      if (is.null(payload$error) || is.na(payload$error)) {
        payload$error <- .semantica_esem_failure_message(payload$cache_entry)
      }
    }
    payload$elapsed_seconds <- proc.time()[["elapsed"]] - started
    payload
  }, error = function(e) {
    list(score = NA_real_, key = make_solution_key(v), cache_entry = NULL,
         error = conditionMessage(e), elapsed_seconds = proc.time()[["elapsed"]] - started)
  })
}

# =================================================================
# 11-D  EVAPORATION CONTROL (SEMANTICA >= 0.3.0)
# =================================================================
#' Configure ACO pheromone evaporation
#'
#' Defines the pheromone-memory schedule independently from search stopping
#' patience. This separation is important for interpretable sensitivity tests:
#' changing how long SEMANTICA waits before stopping must not silently alter the
#' optimizer trajectory before that stopping point.
#'
#' @param mode `"adaptive"` (default) or `"fixed"`.
#' @param rho_start,rho_end Finite evaporation rates in `(0, 1)` used by the
#'   adaptive schedule. The rate changes linearly with iteration progress.
#' @param horizon Optional positive integer iteration horizon for the adaptive
#'   schedule. `NULL` resolves to finite `max_total_iter` when available and to
#'   50 iterations otherwise. It never depends on search patience.
#' @param rho Fixed evaporation rate in `(0, 1)` when `mode = "fixed"`.
#'
#' @return A validated `semantica_evaporation_config` list.
#' @export
semantica_evaporation_config <- function(
    mode = c("adaptive", "fixed"),
    rho_start = 0.35,
    rho_end = 0.10,
    horizon = NULL,
    rho = 0.05) {
  mode <- match.arg(mode)
  assert_rate <- function(x, name) {
    x <- suppressWarnings(as.numeric(x[1L]))
    if (length(x) != 1L || !is.finite(x) || x <= 0 || x >= 1) {
      stop("'", name, "' must be one finite number strictly between 0 and 1.", call. = FALSE)
    }
    x
  }
  rho_start <- assert_rate(rho_start, "rho_start")
  rho_end <- assert_rate(rho_end, "rho_end")
  rho <- assert_rate(rho, "rho")
  if (!is.null(horizon)) {
    horizon <- .semantica_assert_positive_integer(
      horizon, "horizon", condition_class = "semantica_error_input"
    )
  }
  structure(
    list(
      mode = mode,
      rho_start = rho_start,
      rho_end = rho_end,
      horizon = horizon,
      rho = rho
    ),
    class = c("semantica_evaporation_config", "list")
  )
}

.semantica_resolve_evaporation <- function(evaporation, max_total_iter,
                                            fixed_evaporation = NULL) {
  legacy_fixed <- !is.null(fixed_evaporation)
  if (legacy_fixed) {
    fixed_evaporation <- suppressWarnings(as.numeric(fixed_evaporation[1L]))
    if (length(fixed_evaporation) != 1L || !is.finite(fixed_evaporation) ||
        fixed_evaporation <= 0 || fixed_evaporation >= 1) {
      stop("'fixed_evaporation' must be NULL or one finite number strictly between 0 and 1.", call. = FALSE)
    }
    if (!is.null(evaporation)) {
      warning(
        "Both 'evaporation' and legacy 'fixed_evaporation' were supplied; ",
        "'fixed_evaporation' takes precedence for backward compatibility.",
        call. = FALSE
      )
    }
    cfg <- semantica_evaporation_config(mode = "fixed", rho = fixed_evaporation)
    cfg$source <- "legacy_fixed_evaporation"
    cfg$resolved_horizon <- NA_integer_
    return(cfg)
  }

  if (is.null(evaporation)) evaporation <- semantica_evaporation_config()
  if (!is.list(evaporation)) {
    stop("'evaporation' must be NULL or a semantica_evaporation_config/list.", call. = FALSE)
  }
  cfg <- do.call(
    semantica_evaporation_config,
    evaporation[intersect(names(evaporation), c("mode", "rho_start", "rho_end", "horizon", "rho"))]
  )
  cfg$source <- "evaporation_config"
  if (identical(cfg$mode, "adaptive")) {
    cfg$resolved_horizon <- if (!is.null(cfg$horizon)) {
      as.integer(cfg$horizon)
    } else if (is.finite(max_total_iter)) {
      as.integer(max_total_iter)
    } else {
      50L
    }
  } else {
    cfg$resolved_horizon <- NA_integer_
  }
  cfg
}

.semantica_evaporation_rho <- function(config, iteration) {
  if (identical(config$mode, "fixed")) return(as.numeric(config$rho))
  horizon <- max(1L, as.integer(config$resolved_horizon))
  progress <- min(1, max(0, as.numeric(iteration) / horizon))
  as.numeric(config$rho_start + progress * (config$rho_end - config$rho_start))
}

.semantica_constrained_search_space <- function(candidate_counts, selected_counts) {
  candidate_names <- names(candidate_counts)
  selected_names <- names(selected_counts)
  if (is.null(candidate_names) || is.null(selected_names)) {
    stop("Search-space counts must be named by factor.", call. = FALSE)
  }
  candidate_counts <- as.numeric(candidate_counts)
  selected_counts <- as.numeric(selected_counts)
  names(candidate_counts) <- candidate_names
  names(selected_counts) <- selected_names
  factors <- intersect(names(selected_counts), names(candidate_counts))
  candidate_counts <- candidate_counts[factors]
  selected_counts <- selected_counts[factors]
  impossible <- !is.finite(candidate_counts) | !is.finite(selected_counts) |
    selected_counts < 0 | candidate_counts < selected_counts
  log_by_factor <- rep(NA_real_, length(factors))
  log_by_factor[!impossible] <- lchoose(candidate_counts[!impossible], selected_counts[!impossible])
  log_total <- if (any(impossible)) Inf else sum(log_by_factor)
  log10_total <- if (is.finite(log_total)) log_total / log(10) else Inf
  exact_limit_log <- log(2^53) # largest integer range exactly representable by an R double
  total_exact <- if (is.finite(log_total) && log_total <= exact_limit_log) {
    round(exp(log_total))
  } else NA_real_
  total_approx <- if (is.finite(log_total) && log_total <= log(.Machine$double.xmax)) exp(log_total) else Inf
  by_factor <- data.frame(
    factor = factors,
    candidates = as.integer(candidate_counts),
    selected = as.integer(selected_counts),
    log10_combinations = log_by_factor / log(10),
    stringsAsFactors = FALSE
  )
  list(
    feasible = !any(impossible),
    by_factor = by_factor,
    log_total = log_total,
    log10_total = log10_total,
    total_combinations_exact = total_exact,
    total_combinations_approx = total_approx,
    exact_integer_representable = is.finite(log_total) && log_total <= exact_limit_log,
    interpretation = paste(
      "The constrained fixed-cardinality search space is the product of",
      "choose(n_f, k_f) across factors. SEMANTICA reports its size but does not",
      "claim that a fixed ACO budget covers a constant fraction of differently sized spaces."
    )
  )
}

.semantica_assess_esem_search_feasibility <- function(cosine_sim_matrix,
                                                      factor_assignment,
                                                      factors,
                                                      i.per.f,
                                                      pool_health = NULL,
                                                      duplicate_feasibility = NULL,
                                                      run_esem_during_search = TRUE) {
  if (!isTRUE(run_esem_during_search)) {
    return(list(
      available = TRUE, status = "not_requested", risk = "none",
      reasons = character(0L),
      note = "ESEM search was not requested; feasibility preflight is informational only."
    ))
  }
  diagnostics <- tryCatch(
    .cosine_diagnostics(cosine_sim_matrix, factor_assignment),
    error = function(e) list(error = conditionMessage(e))
  )
  reasons <- character(0L)
  risk_points <- 0L
  n_factors <- length(factors)
  eff_rank <- suppressWarnings(as.numeric(diagnostics$effective_rank %||% NA_real_))
  top_eigen <- suppressWarnings(as.numeric(diagnostics$top_eigen_share %||% NA_real_))
  common_direction <- suppressWarnings(as.numeric(diagnostics$common_direction_strength %||% NA_real_))
  if (is.finite(eff_rank) && eff_rank < n_factors) {
    reasons <- c(reasons, sprintf("effective rank %.2f is below requested factor count %d", eff_rank, n_factors))
    risk_points <- risk_points + 2L
  } else if (is.finite(eff_rank) && eff_rank < 1.5 * n_factors) {
    reasons <- c(reasons, sprintf("effective rank %.2f is close to requested factor count %d", eff_rank, n_factors))
    risk_points <- risk_points + 1L
  }
  if (is.finite(top_eigen) && top_eigen >= 0.75) {
    reasons <- c(reasons, sprintf("top eigen share %.3f indicates concentrated semantic geometry", top_eigen))
    risk_points <- risk_points + 1L
  }
  if (is.finite(common_direction) && common_direction >= 0.85) {
    reasons <- c(reasons, sprintf("common direction %.3f indicates highly shared embedding direction", common_direction))
    risk_points <- risk_points + 1L
  }
  if (is.data.frame(duplicate_feasibility) && nrow(duplicate_feasibility) > 0L) {
    infeasible_dup <- !duplicate_feasibility$feasible
    infeasible_dup[is.na(infeasible_dup)] <- FALSE
    if (any(infeasible_dup)) {
      bad <- duplicate_feasibility$factor[infeasible_dup]
      reasons <- c(reasons, sprintf("duplicate guard infeasible for factor(s): %s", paste(bad, collapse = ", ")))
      risk_points <- risk_points + 2L
    }
  }
  if (is.data.frame(pool_health) && nrow(pool_health) > 0L) {
    high_pressure <- pool_health$selection_pressure_eligible >= 1
    high_pressure[is.na(high_pressure)] <- FALSE
    if (any(high_pressure)) {
      reasons <- c(reasons, sprintf(
        "no semantic-eligible pool slack for factor(s): %s",
        paste(pool_health$factor[high_pressure], collapse = ", ")
      ))
      risk_points <- risk_points + 2L
    }
    moderate_pressure <- pool_health$selection_pressure_eligible >= 0.85 &
      pool_health$selection_pressure_eligible < 1
    moderate_pressure[is.na(moderate_pressure)] <- FALSE
    if (any(moderate_pressure)) {
      reasons <- c(reasons, sprintf(
        "thin semantic-eligible pool slack for factor(s): %s",
        paste(pool_health$factor[moderate_pressure], collapse = ", ")
      ))
      risk_points <- risk_points + 1L
    }
    constrained <- pool_health$operational_status %in%
      c("content_constrained", "duplicate_constraint_infeasible")
    constrained[is.na(constrained)] <- FALSE
    if (any(constrained)) {
      reasons <- c(reasons, sprintf(
        "operationally constrained pool(s): %s",
        paste(pool_health$factor[constrained], collapse = ", ")
      ))
      risk_points <- risk_points + 1L
    }
  }
  risk <- if (risk_points >= 3L) "high" else if (risk_points >= 1L) "moderate" else "low"
  top_up_recommendation <- NULL
  if (is.data.frame(pool_health) &&
      all(c("factor", "cohesion_eligible", "selected_target") %in% names(pool_health))) {
    min_slack <- 2L
    needed <- pmax(
      0L,
      as.integer(pool_health$selected_target) + min_slack -
        as.integer(pool_health$cohesion_eligible)
    )
    top_up_recommendation <- data.frame(
      factor = pool_health$factor,
      current_eligible = as.integer(pool_health$cohesion_eligible),
      selected_target = as.integer(pool_health$selected_target),
      minimum_slack = min_slack,
      recommended_additional_eligible = needed,
      stringsAsFactors = FALSE
    )
    top_up_recommendation <- top_up_recommendation[
      top_up_recommendation$recommended_additional_eligible > 0L,
      ,
      drop = FALSE
    ]
  }
  list(
    available = TRUE,
    status = paste0("esem_risk_", risk),
    risk = risk,
    reasons = unique(reasons),
    recommended_action = if (!is.null(top_up_recommendation) && nrow(top_up_recommendation) > 0L) {
      "generate_more_candidates_before_relaxing_guards"
    } else if (identical(risk, "high")) {
      "inspect_representation_and_candidate_pool_before_fail_fast_esem"
    } else {
      "proceed_with_configured_search"
    },
    top_up_recommendation = top_up_recommendation,
    effective_rank = eff_rank,
    requested_factors = n_factors,
    top_eigen_share = top_eigen,
    common_direction_strength = common_direction,
    note = paste(
      "This preflight is an operational ESEM-risk diagnostic, not a construct-validity judgment.",
      "It does not alter embeddings, item eligibility, fit cutoffs, or ACO scores."
    )
  )
}

# Shared guard policy used by generation top-up and ACO. The relaxation ladder
# is intentionally narrow: after a strict recovery attempt, wording/forbidden-
# concept conflicts may be relaxed, but robust construct mismatch and polarity
# remain hard. Keeping this logic in one helper prevents top-up and ACO from
# evaluating the same pool under different rules.
.semantica_preaco_guard_mask <- function(
    df, item_ids = NULL,
    content_alignment_mode = c("diagnostic", "guard", "off"),
    polarity_action = c("diagnostic", "guard", "off"),
    relaxation_level = "strict") {
  content_alignment_mode <- match.arg(content_alignment_mode)
  polarity_action <- match.arg(polarity_action)
  x <- as.data.frame(df, stringsAsFactors = FALSE)
  if (is.null(item_ids)) {
    id_col <- intersect(c("ID", "item_id", "id", "item_name", "Item", "item"), names(x))
    if (!length(id_col)) stop("Cannot find item identifier column for pre-ACO guard policy.", call. = FALSE)
    item_ids <- as.character(x[[id_col[[1L]]]])
  }
  if (length(item_ids) != nrow(x)) {
    stop("'item_ids' must have one value per row of 'df'.", call. = FALSE)
  }
  factor_col <- intersect(c("type", "Type", "factor", "Factor", "dimension", "Dimension", "scale", "Scale"), names(x))
  if (!length(factor_col)) stop("Cannot find factor-assignment column for pre-ACO guard policy.", call. = FALSE)
  item_factors <- as.character(x[[factor_col[[1L]]]])
  factor_names <- unique(item_factors[!is.na(item_factors) & nzchar(trimws(item_factors))])
  policy_input <- relaxation_level
  if (length(policy_input) > 1L && !is.null(names(policy_input))) {
    missing_policy <- setdiff(factor_names, names(policy_input))
    if (length(missing_policy)) {
      stop(sprintf(
        "'relaxation_level' has no policy for factor(s): %s.",
        paste(missing_policy, collapse = ", ")
      ), call. = FALSE)
    }
    policy_input <- policy_input[factor_names]
  }
  policy <- .semantica_normalize_relaxation_policy(
    policy_input, factor_names, arg = "relaxation_level"
  )
  item_policy <- unname(policy[item_factors])

  content_pass <- rep(TRUE, nrow(x))
  if (identical(content_alignment_mode, "guard")) {
    column <- function(name, logical = TRUE) {
      value <- x[[name]] %||% rep(NA, nrow(x))
      if (logical) as.logical(value) else as.character(value)
    }
    raw <- column("semantica_factor_clear_mismatch")
    centered <- column("semantica_factor_clear_mismatch_centered")
    st <- column("semantica_factor_alignment_status", FALSE)
    ok <- column("semantica_factor_aligned")
    aggregate <- column("semantica_content_guard_pass")
    robust_known <- !is.na(raw) & !is.na(centered)
    explicitly_unavailable <- !is.na(st) & st == "unavailable"
    robust_known[explicitly_unavailable] <- FALSE
    ok[explicitly_unavailable] <- aggregate[explicitly_unavailable] <- NA
    status_known <- st %in% c("aligned", "ambiguous", "tied", "alignment_unresolved", "clear_mismatch")
    observed <- robust_known | status_known | !is.na(ok) | !is.na(aggregate)
    if (!all(observed)) {
      cond <- structure(
        list(
          message = paste(
            "content_alignment_mode='guard' requires computed definition-alignment",
            "evidence for every candidate, but alignment evidence is unavailable. The pre-ACO",
            "guard is fail-closed; rerun representation/content alignment or use",
            "content_alignment_mode='diagnostic'/'off' explicitly."
          ),
          call = NULL,
          content_alignment_mode = "guard",
          available_columns = names(x),
          unavailable_items = item_ids[!observed]
        ),
        class = c(
          "semantica_error_content_guard_unavailable",
          "semantica_error_preaco_infeasible",
          "error",
          "condition"
        )
      )
      stop(cond)
    }
    # Robust clear mismatch remains hard under every recovery policy.
    mismatch <- ifelse(robust_known, raw & centered,
      ifelse(status_known, st == "clear_mismatch", !is.na(ok) & !ok))
    content_pass <- !mismatch

    # alignment_unresolved is a factor-level calibration state, not item-level
    # invalidity. It is retained in diagnostics and may trigger one bounded
    # top-up refresh, but only robust construct mismatch removes an item here.

    # The consolidated robust content guard also captures wording/content
    # exclusions that may not have a dedicated conflict column. Enforce it only
    # for strict factors; relaxed factors still remain subject to the explicit
    # mismatch, unresolved-alignment, and polarity guards above/below.
    strict_rows <- item_policy == "strict"
    strict_rows[is.na(strict_rows)] <- TRUE
    if ("semantica_content_guard_pass" %in% names(x)) {
      guard_ok <- aggregate
      guard_ok[is.na(guard_ok)] <- TRUE
      has_factor_detail <- robust_known | status_known
      has_exclusion_detail <- !is.na(column("semantica_exclusion_conflict"))
      # A relaxed policy may ignore the consolidated guard only when the newer
      # detailed columns let us continue enforcing non-relaxable factor failures.
      # Legacy pools with only the aggregate guard therefore remain fail-closed.
      enforce_aggregate <- strict_rows | !(has_factor_detail & has_exclusion_detail)
      content_pass <- content_pass & !(enforce_aggregate & !guard_ok)
    }

    # Forbidden-concept conflicts may be relaxed only for factors whose own
    # recovery policy advanced to that rung; strict factors remain untouched.
    if (all(c("semantica_exclusion_conflict", "semantica_exclusion_conflict_centered") %in% names(x))) {
      excluded <- as.logical(x$semantica_exclusion_conflict) &
        as.logical(x$semantica_exclusion_conflict_centered)
      # Empty centered columns cannot erase an observed legacy conflict.
      missing_centered <- is.na(x$semantica_exclusion_conflict_centered)
      excluded[missing_centered] <- as.logical(x$semantica_exclusion_conflict[missing_centered])
      excluded[is.na(excluded)] <- FALSE
      content_pass <- content_pass & !(strict_rows & excluded)
    } else if ("semantica_exclusion_conflict" %in% names(x)) {
      excluded <- as.logical(x$semantica_exclusion_conflict)
      excluded[is.na(excluded)] <- FALSE
      content_pass <- content_pass & !(strict_rows & excluded)
    }
  }

  polarity_pass <- rep(TRUE, nrow(x))
  if (identical(polarity_action, "guard") && "semantica_polarity_flag" %in% names(x)) {
    pf <- as.logical(x$semantica_polarity_flag)
    polarity_pass <- is.na(pf) | !pf
  }

  pass <- content_pass & polarity_pass
  names(pass) <- names(content_pass) <- names(polarity_pass) <- item_ids
  list(
    pass = pass,
    content_pass = content_pass,
    polarity_pass = polarity_pass,
    relaxation_level = policy,
    relaxed_forbidden_conflicts = any(policy == "wording_forbidden_relaxed"),
    relaxed_factors = names(policy)[policy == "wording_forbidden_relaxed"]
  )
}

# Hard operational gate used both by generation top-up and ACO. Unlike the
# historical feasibility-aware guards inside ACO, this helper never silently
# restores excluded candidates merely to make a requested cardinality possible.
# It asks whether the candidate pool is genuinely large enough to search.
.semantica_preaco_pool_gate <- function(cosine_sim_matrix, df, i.per.f,
                                        min_slack = 2L,
                                        cohesion_retention = 0.75,
                                        within_similarity_target = NULL,
                                        within_similarity_band = 0.08,
                                        semantic_objective_mode = c("relative_conservative", "legacy_target_burden"),
                                        redundancy_threshold = 0.85,
                                        dup_threshold = 0.90,
                                        content_alignment_mode = c("diagnostic", "guard", "off"),
                                        polarity_action = c("diagnostic", "guard", "off"),
                                        relaxation_level = "strict", redundancy = NULL,
                                        redundancy_data = NULL) {
  semantic_objective_mode <- match.arg(semantic_objective_mode)
  content_alignment_mode <- match.arg(content_alignment_mode)
  polarity_action <- match.arg(polarity_action)
  min_slack <- suppressWarnings(as.integer(min_slack[1L]))
  if (!is.finite(min_slack) || min_slack < 0L) {
    stop("'min_slack' must be a non-negative integer.", call. = FALSE)
  }
  if (is.data.frame(cosine_sim_matrix)) cosine_sim_matrix <- as.matrix(cosine_sim_matrix)
  if (inherits(cosine_sim_matrix, "Matrix")) cosine_sim_matrix <- as.matrix(cosine_sim_matrix)
  if (!is.matrix(cosine_sim_matrix) || nrow(cosine_sim_matrix) != ncol(cosine_sim_matrix)) {
    stop("'cosine_sim_matrix' must be a square matrix.", call. = FALSE)
  }
  if (is.null(df) || !is.data.frame(df)) df <- as.data.frame(df, stringsAsFactors = FALSE)
  id_col <- intersect(c("ID", "item_id", "id", "item_name", "Item", "item"), names(df))
  if (!length(id_col)) stop("Cannot find item identifier column for pre-ACO feasibility gate.", call. = FALSE)
  id_col <- id_col[[1L]]
  type_col <- intersect(c("type", "Type", "factor", "Factor", "dimension", "Dimension", "scale", "Scale"), names(df))
  if (!length(type_col)) stop("Cannot find factor-assignment column for pre-ACO feasibility gate.", call. = FALSE)
  type_col <- type_col[[1L]]
  item_ids <- as.character(df[[id_col]])
  item_types <- as.character(df[[type_col]])
  i.per.f <- .semantica_validate_i_per_f(i.per.f)
  factors <- names(i.per.f)
  relaxation_level <- .semantica_normalize_relaxation_policy(
    relaxation_level, factors, arg = "relaxation_level"
  )

  lists <- lapply(stats::setNames(factors, factors), function(f) {
    intersect(item_ids[item_types == f], rownames(cosine_sim_matrix))
  })
  guard_policy <- .semantica_preaco_guard_mask(
    df = df,
    item_ids = item_ids,
    content_alignment_mode = content_alignment_mode,
    polarity_action = polarity_action,
    relaxation_level = relaxation_level
  )
  strict_guard_pass <- guard_policy$pass
  for (f in factors) {
    lists[[f]] <- intersect(lists[[f]], item_ids[strict_guard_pass])
  }

  content_alignment_margin <- NULL
  if ("semantica_factor_margin" %in% names(df)) {
    vals <- suppressWarnings(as.numeric(df$semantica_factor_margin))
    content_alignment_margin <- stats::setNames(vals, item_ids)
  }
  targets <- estimate_within_similarity_targets(
    lists, cosine_sim_matrix, factors, within_similarity_target,
    redundancy_threshold = redundancy_threshold,
    within_similarity_band = within_similarity_band,
    method = "nonredundant_median"
  )
  eligible <- compute_eligible_items(
    lists, cosine_sim_matrix, factors, i.per.f,
    cohesion_retention = cohesion_retention,
    cohesion_floor_abs = 0.15,
    within_similarity_target = targets,
    within_similarity_band = within_similarity_band,
    semantic_objective_mode = semantic_objective_mode,
    content_alignment_margin = content_alignment_margin
  )
  eligible_vector <- unique(unlist(eligible, use.names = FALSE))
  eligible_assignment <- stats::setNames(
    rep(factors, vapply(eligible[factors], length, integer(1L))),
    unlist(eligible[factors], use.names = FALSE)
  )
  redundancy_graph <- .semantica_duplicate_evidence(
    cosine_sim_matrix, eligible_vector,
    threshold = dup_threshold,
    assignment = eligible_assignment, redundancy = redundancy, data = redundancy_data %||% df
  )
  cid <- redundancy_graph$item_cluster
  joint <- .semantica_joint_pool_selection(eligible, i.per.f, cid)
  alignment_unresolved <- stats::setNames(rep(0L, length(factors)), factors)
  if (identical(content_alignment_mode, "guard") &&
      "semantica_factor_alignment_status" %in% names(df)) {
    st <- as.character(df$semantica_factor_alignment_status)
    in_matrix <- item_ids %in% rownames(cosine_sim_matrix)
    alignment_unresolved <- stats::setNames(vapply(factors, function(f) {
      sum(in_matrix & item_types == f & st == "alignment_unresolved", na.rm = TRUE)
    }, integer(1L)), factors)
  }
  rows <- lapply(factors, function(f) {
    ids <- eligible[[f]] %||% character(0L)
    independent_units <- .semantica_duplicate_units(ids, cid)
    selected <- as.integer(i.per.f[[f]])
    required <- selected + min_slack
    slack_deficit <- max(0L, required - length(ids))
    duplicate_deficit <- if (is.na(independent_units)) 0L else max(0L, selected - independent_units)
    alignment_deficit <- 0L
    data.frame(
      factor = f,
      guarded_n = length(lists[[f]]),
      eligible_n = length(ids),
      selected_n = selected,
      min_slack = min_slack,
      required_with_slack = required,
      independent_duplicate_units = independent_units,
      eligible_slack_deficit = slack_deficit,
      duplicate_unit_deficit = duplicate_deficit,
      alignment_unresolved_n = as.integer(alignment_unresolved[[f]]),
      alignment_recovery_deficit = alignment_deficit,
      recommended_additional = max(slack_deficit, duplicate_deficit),
      feasible = slack_deficit == 0L && duplicate_deficit == 0L,
      stringsAsFactors = FALSE
    )
  })
  table <- do.call(rbind, rows)
  table$joint_duplicate_unfilled <- unname(joint$unfilled_domain_slots[table$factor])
  table$feasible <- table$feasible & table$joint_duplicate_unfilled == 0L
  table$recommended_additional <- pmax(table$recommended_additional, table$joint_duplicate_unfilled)
  rownames(table) <- NULL
  list(
    feasible = all(table$feasible) && joint$feasible,
    table = table,
    weak_factors = table$factor[!table$feasible],
    eligible_items = eligible,
    guard_lists = lists,
    guard_policy = guard_policy,
    redundancy_graph = redundancy_graph,
    joint_duplicate_feasible = joint$feasible,
    joint_deficit_allocation = joint$deficit_allocation %||% "one_maximum_matching_not_a_unique_domain_attribution",
    relaxation_level = relaxation_level,
    invariant = paste(
      "eligible_n >= selected_n + min_slack AND",
      if (inherits(cid, "semantica_pair_constraints")) "direct_pair_constraints_admit_requested_counts" else
        "independent_duplicate_units >= selected_n"
    )
  )
}


# =================================================================
# 12  ACO_with_ESEM -- MAIN EXPORTED FUNCTION
# =================================================================
.semantica_dfi_search_weight_adjustment <- function(parametric_cutoffs, current_esem_weight,
                                                    configured_esem_weight = current_esem_weight,
                                                    active_stage = NULL, requested_mode = NULL,
                                                    esem_search_requested = configured_esem_weight > 0) {
  telemetry <- parametric_cutoffs$telemetry %||% NULL
  completed <- suppressWarnings(as.numeric(telemetry$completed_reps %||% NA_real_))
  successes <- suppressWarnings(as.numeric(telemetry$successful_fits %||% NA_real_))
  success_rate <- if (is.finite(completed) && completed > 0 && is.finite(successes)) {
    successes / completed
  } else {
    NA_real_
  }
  configured <- suppressWarnings(as.numeric(configured_esem_weight[1L]))
  current <- suppressWarnings(as.numeric(current_esem_weight[1L]))
  if (!is.finite(configured)) configured <- 0
  if (!is.finite(current)) current <- configured

  # DFI is model-tailored evidence. For automatic or requested ESEM calibration, a strict-CFA or generic
  # heuristic fallback is retained for diagnostics but is not allowed to drive
  # an ESEM-guided search. This avoids inventing an arbitrary partial weight for
  # a calibration that does not match the model being optimized.
  model_matched <- is.null(active_stage) || active_stage %in% c(
    "semantic_roc", "semantic_approx", "esem_parametric"
  )
  requires_esem_calibration <- isTRUE(esem_search_requested) && requested_mode %in% c(
    "auto", "semantic_roc_dfi", "semantic_approx_dfi", "esem_parametric_dfi"
  )
  disable_for_mismatch <- isTRUE(requires_esem_calibration) && !isTRUE(model_matched)
  effective <- if (disable_for_mismatch) 0 else current
  list(
    success_rate = success_rate,
    configured_weight = configured,
    pre_calibration_weight = current,
    effective_weight = effective,
    cap_applied = disable_for_mismatch,
    search_confidence = if (!isTRUE(esem_search_requested)) {
      "esem_search_not_requested"
    } else if (disable_for_mismatch) {
      "esem_search_disabled_no_model_matched_dfi"
    } else if (isTRUE(model_matched)) {
      "model_matched_esem_calibration"
    } else {
      "explicit_non_esem_calibration"
    },
    note = if (disable_for_mismatch) sprintf(
      "Requested ESEM calibration (%s) yielded no model-matched cutoffs; ESEM-guided search is disabled.",
      requested_mode) else NULL,
    active_stage = active_stage %||% NA_character_,
    requested_mode = requested_mode %||% NA_character_
  )
}

# A strict final ESEM guard cannot be optimized by a search that has disabled
# ESEM evaluation because DFI calibration was unavailable. "guard_screen" uses
# only already-declared guardrails; it does not manufacture DFI fit cutoffs.
.semantica_resolve_uncalibrated_esem_policy <- function(
    policy = c("fail_early", "guard_screen", "semantic_fallback"),
    dfi_weight_cap_applied = FALSE, esem_search_requested = FALSE,
    psychometric_guard_action = c("penalty", "final_constraint", "report_only")) {
  policy <- match.arg(policy)
  psychometric_guard_action <- match.arg(psychometric_guard_action)
  active <- isTRUE(dfi_weight_cap_applied) && isTRUE(esem_search_requested) &&
    identical(psychometric_guard_action, "final_constraint")
  list(
    requested = policy, active = active,
    action = if (!active) "not_applicable" else policy,
    fail_early = active && identical(policy, "fail_early"),
    run_guard_screen = active && identical(policy, "guard_screen"),
    note = if (!active) {
      "No uncalibrated-ESEM/final-constraint conflict was active."
    } else if (identical(policy, "fail_early")) {
      "Stopped before semantic-only search because final ESEM guardrails are hard constraints."
    } else if (identical(policy, "guard_screen")) {
      "Search-time ESEM screens only the declared guardrails; DFI scoring remains disabled."
    } else {
      "Semantic/PFA search continues by explicit request; final ESEM guardrails may reject all archived candidates."
    }
  )
}

# A structural repair can only start from a candidate with an admissible ESEM
# solution. When all final guard scores are -Inf, choose the least-violating
# candidate first; semantic/PFA utility breaks only exact feasibility ties.
.semantica_guard_repair_seed <- function(archive_evaluations) {
  if (!length(archive_evaluations)) return(NULL)
  proposal <- vapply(archive_evaluations, function(x) {
    value <- suppressWarnings(as.numeric(x$proposal_score %||% -Inf))
    if (length(value) == 1L && is.finite(value)) value else -Inf
  }, numeric(1L))
  admissible <- vapply(archive_evaluations, function(x) {
    isTRUE((x$esem_result %||% list())$converged) &&
      isTRUE((x$esem_result %||% list())$admissible)
  }, logical(1L))
  candidates <- which(admissible & is.finite(proposal))
  if (!length(candidates)) return(NULL)
  violations <- lapply(archive_evaluations[candidates], function(x) {
    x$guard_violation %||% .semantica_guard_violation(x$guard_diagnostics)
  })
  passed <- vapply(violations, function(x) isTRUE(x$passed), logical(1L))
  n_failed <- vapply(violations, function(x) as.numeric(x$n_failed %||% Inf), numeric(1L))
  total <- vapply(violations, function(x) as.numeric(x$total %||% Inf), numeric(1L))
  maximum <- vapply(violations, function(x) as.numeric(x$max %||% Inf), numeric(1L))
  candidates <- candidates[order(!passed, n_failed, total, maximum, -proposal[candidates], na.last = TRUE)]
  index <- candidates[[1L]]
  list(index = index, proposal_score = proposal[[index]], candidates = candidates)
}


#' Ant Colony Optimization for Full-ESEM Scale Construction
#'
#' Performs exploratory item-subset selection for a target factor structure using
#' semantic similarity and full exploratory structural equation modeling (ESEM).
#' Search-time ESEM, PFA, and DFI diagnostics are sample-free proxies derived
#' from item embeddings. Optional response data add a separate final validation
#' fit; they do not change the proxy basis of the search.
#'
#' @details
#' The search constructs fixed-cardinality subsets from factor-labeled metadata:
#' the requested counts in `i.per.f` are enforced, while semantic, facet, PFA,
#' proxy-ESEM, loading, HTMT, and guard criteria are otherwise scored or softly
#' penalized according to the selected options. Factor membership is not inferred
#' or reassigned. The default `pfa_mode = "diagnostic"` reports PFA diagnostics
#' without adding them to the search objective.
#'
#' Search-time ESEM fits embedding-derived correlation matrices. In SEMANTICA
#' 0.3.0, search patience and pheromone evaporation are independent:
#' `search_patience` controls non-improvement/stagnation stopping, legacy
#' `max.iter` is its compatibility alias, `max_total_iter` is an optional hard
#' iteration ceiling, and `evaporation` controls pheromone memory. `max_esem_fits`
#' limits unique search-time ESEM candidate jobs admitted to execution. Cache
#' hits and coalesced duplicate requests do not consume that budget.
#' DFI calibration, solver fallback attempts, final archive/full refits, and
#' diagnostics are reported separately and can add fits outside that limit.
#' Treat the selected form as exploratory and confirm it with participant response
#' data; semantic similarity and proxy ESEM/PFA do not establish construct validity.
#'
#' @param cosine_sim_matrix Square symmetric matrix of cosine similarities.
#' @param df Dataframe with item metadata (`item`/`type` or `factor` columns).
#' @param model_type Currently unused placeholder for backward compatibility.
#' @param i.per.f Named integer vector of items per factor.
#' @param ants Number of ants in the colony.
#' @param max.iter Deprecated compatibility alias for `search_patience`. It no
#'   longer affects pheromone evaporation.
#' @param search_patience Optional positive integer non-improvement/stagnation
#'   patience. `NULL` resolves to `max.iter` for backward compatibility.
#' @param max_total_iter Optional hard total-iteration ceiling. `NULL`
#'   preserves the legacy patience-only stopping behavior; use a positive
#'   integer to impose a resource budget.
#' @param evaporation Pheromone-memory configuration from
#'   [semantica_evaporation_config()]. The default adaptive schedule depends on
#'   iteration progress, never on search patience.
#' @param max_esem_fits Optional ceiling for unique search-time ESEM candidate
#'   jobs admitted to execution. Cache hits and duplicate requests are not
#'   charged. DFI calibration, solver fallback attempts, archive/full refits,
#'   and final diagnostics are separately reported. `NULL` imposes no separate
#'   search-job ceiling.
#' @param esem_every Base interval for ESEM evaluations during ACO search.
#' @param esem_cadence_mode `"adaptive"` preserves entropy-responsive checkpoint
#'   scheduling; `"fixed"` evaluates ESEM exactly every `esem_every` iterations.
#' @param run_esem_during_search Logical; if `FALSE`, ACO selection uses semantic
#'   and, when configured, PFA criteria without search-time ESEM; ESEM is then run
#'   only for final diagnostics.
#' @param esem_weight Weight for the ESEM component in the objective function.
#'   In `dfi_mode = "auto"`, ESEM-guided search is disabled when no
#'   model-matched ESEM DFI calibration is usable; strict-CFA fallback cutoffs
#'   remain diagnostic rather than being treated as ESEM calibration. During
#'   an active ESEM search, checkpoint influence is attenuated by the cumulative
#'   proportion of admissible search-time ESEM fits; archived ESEM scores retain
#'   the canonical configured weight for cross-checkpoint comparability.
#' @param esem_failure_policy Behavior when an ESEM-guided search checkpoint
#'   produces no usable ESEM solutions. `"stop"` terminates rather than select
#'   without ESEM evidence. `"semantic_fallback"` uses semantic/PFA scoring for
#'   that checkpoint, records the fallback, and continues attempting ESEM at
#'   later checkpoints. Before final non-ESEM fallback, archived candidates are
#'   each given a full-ESEM refit opportunity.
#' @param esem_sample_size Sample size for DFI simulation and ESEM estimation.
#'   `"auto"` chooses a non-arbitrary reference N by RMSEA power analysis for
#'   detecting approximate misfit (`reference_rmsea_poor`) against close fit
#'   (`reference_rmsea_close`), with a covariance-stability floor for ESEM/DFI
#'   refits when RMSEA power alone would choose a very small high-df proxy N.
#' @param esem_exploration_slots Reserve 0 (default) or 1 existing shortlist slots
#'   for a seeded random finite candidate outside the top cheap-score shortlist.
#'   Does not increase the shortlist size or search-fit ceiling.
#' @param esem_shortlist_policy,esem_rng_policy See `shortlist_policy` and
#'   `rng_policy` in [semantica_esem_config()]. Defaults preserve legacy behavior.
#' @param objective_polish,objective_polish_max_evals,objective_polish_max_seconds
#'   Optional bounded objective-based final local search; see
#'   [semantica_quality_config()]. Its evaluations are separate from search jobs.
#'   With `final_fit_pruning`, the candidate budget counts distinct native
#'   proposal screens, including bound exclusions. Competitive replacements
#'   are evaluated in upper-bound order. Completion diagnostics distinguish a
#'   checked one-replacement neighborhood from a budget-limited search.
#' @param initial_items Optional item IDs or [semantica_source_nomination()]
#'   replacing one first-iteration proposal under ordinary scoring.
#' @param retain_initial Replace the last final archive slot with the scored
#'   initial form if absent. Uses ordinary final assessment.
#' @param proposal_rescue,proposal_rescue_max_evals,proposal_rescue_max_seconds,proposal_rescue_allow_fit
#'   Optional bounded proposal pass after baseline selection; see
#'   [semantica_quality_config()]. Scalar quality and the original candidate remain
#'   protected. Scalar improvement has priority; signed ties are explored only
#'   after a complete scalar neighborhood and with the remaining budget.
#' @param esem_eval_top_k Number of semantically best ants to evaluate with ESEM
#'   during ESEM iterations. `NULL` uses a conservative adaptive subset.
#' @param fast_esem Use a faster single-pass ESEM fit during ACO search. Final
#'   archive and final clean fits still use full ESEM fitting.
#' @param fast_esem_iter_max Iteration cap for fast ACO ESEM fits.
#' @param full_esem_iter_max Iteration cap for full final/archive ESEM fits.
#' @param esem_bounds Native semantic-proxy variance bounds: `"none"` (default)
#'   or `"pos.var"`. See [semantica_esem_config()] for boundary interpretation
#'   and calibration restrictions. Requires `final_dddfi = FALSE`.
#' @param elite_k Number of solutions to retain in the elite archive.
#' @param rotation Rotation method for ESEM. In addition to exploratory rotations
#'   such as `"geomin"` and `"oblimin"`, `"target"` and partial-target `"pst"`
#'   are supported when an intended factor map is available.
#' @param rotation_args Named list passed to `lavaan::sem(rotation.args)`. For
#'   target/partial-target rotation, a user-supplied `target` matrix is preserved;
#'   otherwise SEMANTICA constructs a zero-cross-loading target with intended
#'   primary loadings left free. For explicit `rotation = "pst"`, a missing
#'   `target.mask` is derived from finite versus `NA` target cells.
#' @param data_type Data type for DFI (`"continuous"`, `"categorical"`, etc.).
#' @param original_data Original dataset (required for `likert`/`nonnormal` DFI).
#' @param target_loadings Target mean loading for DFI population model.
#' @param target_factor_cors Target factor correlation matrix for DFI.
#' @param dfi_reps Replications for DFI simulation.
#' @param dfi_level DFI cutoff level.
#' @param dfi_criterion DFI criterion (`"Sensitivity"`, `"Specificity"`).
#' @param dfi_mode Cutoff calibration mode. `"auto"` first tries semantic-ROC
#'   ESEM DFI, then semantic-approximate ESEM DFI, then exact ESEM-parametric
#'   DFI. A strict CFA-style simulation may still be computed as a fallback
#'   diagnostic, but it is not substituted as the calibration for ESEM-guided
#'   search. `"semantic_roc_dfi"` calibrates cutoffs
#'   using acceptable and intentionally misspecified semantic-ESEM proxy
#'   populations. `"semantic_approx_dfi"` calibrates an ESEM approximate-fit
#'   population from the warm-up semantic residual structure. `"esem_parametric_dfi"`
#'   uses exact-H0 ESEM-parametric calibration, `"strict_cfa_dfi"` preserves the
#'   earlier CFA-style dynamic-fit calibration, and `"heuristic_semantic"` skips
#'   DFI simulation during search. For high-dimensional `"auto"` runs with a
#'   bounded ESEM-DFI budget, SEMANTICA may skip the semantic-ROC prepass.
#'   Bootstrap ESEM is attempted on up to three distinct high-scoring warm-up
#'   subsets before SEMANTICA concludes that model-matched ESEM calibration is
#'   unavailable and continues with diagnostic fallbacks;
#'   explicitly requesting `"semantic_roc_dfi"` preserves the ROC attempt.
#' @param dfi_bootstrap_candidates Maximum distinct semantic-ranked warm-up forms
#'   considered for bootstrap calibration. Defaults to three; failed forms are retained.
#' @param dfi_esem_reps Replications for ESEM DFI calibration. `NULL` uses a
#'   bounded value derived from `dfi_reps` to avoid excessive ESEM refits.
#' @param dfi_search_reps Optional explicit replication budget for search-time
#'   ESEM DFI calibration. When non-`NULL`, this overrides `dfi_esem_reps`;
#'   `final_dfi_reps` separately controls optional final recalibration.
#' @param dfi_roc_misspec_strength Strength of the structured misspecification
#'   alternatives used by `"semantic_roc_dfi"`.
#' @param dfi_esem_strategy ESEM DFI simulation strategy. `"fixed"` preserves
#'   the fixed replication budget; `"adaptive"` can stop opt-in batched ESEM DFI
#'   calibration only after simulated cutoffs stay within `dfi_adaptive_tol`.
#' @param dfi_adaptive_min_reps,dfi_adaptive_batch_reps,dfi_adaptive_tol,dfi_adaptive_stable_batches
#'   Opt-in adaptive ESEM DFI controls. `NULL` minimum reps uses a conservative
#'   floor relative to the requested ESEM DFI replication budget.
#' @param dfi_fallback_policy DFI fallback policy. `"conservative"` preserves
#'   SEMANTICA's ordered fallback calibration ladder; `"requested_only"` avoids
#'   extra ESEM DFI fallback calibrations for explicitly requested non-`"auto"`
#'   modes if their requested DFI calibration is unusable.
#' @param final_dfi_recalibrate Logical; if `TRUE`, recalibrate the selected
#'   semantic-proxy ESEM after ACO using the active ESEM DFI mode and fallback
#'   policy. The default is `FALSE` so final reporting uses the DFI cutoffs that
#'   guided the ACO search.
#' @param final_dfi_reps Optional replication count for final recalibration.
#'   `NULL` reuses `dfi_esem_reps`.
#' @param final_dddfi Logical; compute `dynamic::DDDFI()` for the final ESEM
#'   solution as an approximate-fit diagnostic. The default is `FALSE` so final
#'   reporting compares the selected solution to the DFI cutoffs already used by
#'   the search unless DDDFI is explicitly requested.
#' @param final_dddfi_reps Replications for final DDDFI.
#' @param final_dddfi_mad_target Which DDDFI MAD benchmark to use in the final
#'   verbose comparison (`"close"`, `"fair"`, or `"mediocre"`).
#' @param final_equivtest Logical; compute `dynamic::equivTest()` as a final
#'   equivalence-testing companion diagnostic when available.
#' @param loading_pattern Loading pattern for DFI fallback (`"varied"`, `"uniform"`).
#' @param embed_reliability Spearman attenuation factor (Fix B).
#' @param residual_inflation Residual inflation for DFI (Fix B).
#' @param dfi_warmup_iters Warm-up iterations before DFI calibration.
#' @param redundancy_threshold Semantic redundancy threshold.
#' @param dup_threshold Near-duplicate detection threshold.
#' @param htmt_threshold Descriptive reference for the HTMT-like semantic proxy.
#' @param htmt_objective_role Whether HTMT-like semantic overlap is diagnostic
#'   only (default) or enters the scalar proxy objective as a legacy penalty.
#' @param cohesion_quantile Deprecated inverse form of `cohesion_retention`.
#'   When supplied, retention is computed as `1 - cohesion_quantile`.
#' @param cohesion_retention Proportion of generated items nearest their
#'   factor's within-similarity target retained as ACO candidates before the
#'   minimum-pool safeguard is applied. Higher values retain broader content.
#' @param preaco_min_slack Nonnegative integer number of semantic-eligible
#'   same-factor alternatives required beyond the selected count before ACO may
#'   start. The hard invariant also requires at least `selected_n` independent
#'   network-redundancy units per factor.
#' @param preaco_feasibility_action Action when the hard pool invariant fails.
#'   `"stop"` (default) aborts before ACO; `"warn"` is retained only for
#'   compatibility/diagnostic tests and should not be used to bypass pool repair.
#' @param preaco_relaxation_level Effective content-guard policy inherited from
#'   factor-pool recovery. Supply one value for all factors or a named value per
#'   factor. `"strict"` retains calibrated forbidden-concept and robust construct-
#'   mismatch exclusions. `"wording_forbidden_relaxed"` relaxes only forbidden-
#'   concept conflicts for the named recovered factor(s); robust construct
#'   mismatch and polarity remain hard. Unresolved factor-alignment calibration
#'   is diagnostic after one bounded top-up refresh rather than an item-level
#'   exclusion. Direct ACO calls default to `"strict"`.
#' @param within_similarity_target Target within-factor semantic similarity.
#'   `NULL` estimates a dimension-specific target from the generated item pool.
#' @param within_similarity_band Tolerance around `within_similarity_target`.
#' @param semantic_objective_mode Multidimensional semantic objective.
#'   `"relative_conservative"` uses stochastic superiority plus a robust
#'   within-between median-gap score and treats the adaptive within target as a
#'   cohesion guard. `"legacy_target_burden"` reproduces the 0.4.x scoring
#'   regime. One-factor models always retain target-centered scoring because
#'   between-factor discrimination is not defined.
#' @param expected_factor_relations Optional theory-specified factor-relation matrix interpreted in the semantic-similarity domain, not as empirical latent correlations.
#' @param semantic_reference_policy `"candidate"` retains existing scoring.
#'   The opt-in research policy `"admitted_pool_lower_guard"` freezes robust
#'   gap scales from the admitted pool and uses a lower-only cohesion guard.
#'   It requires multidimensional `"relative_conservative"` scoring and records
#'   its reference in model, objective and checkpoint metadata. Independent
#'   calibration remains necessary.
#'   `"admitted_pool_fixed_comparison"` additionally freezes global and per-domain
#'   between-domain comparison distributions for ranks and median gaps. A domain's
#'   base separation then depends on its own selection and the fixed reference.
#'   Candidate-relative overlap remains diagnostic. Neither policy corrects
#'   misleading representations or establishes participant validation.
#' @param semantic_gap_reference Optional `"candidate"`, `"admitted_pool"`
#'   (fixed scales), or `"admitted_pool_fixed_comparison"` (fixed scales and
#'   comparisons) override, independent of the cohesion guard. NULL inherits the alias.
#' @param semantic_cohesion_guard Optional `"two_sided"` or `"lower_only"` override.
#'   NULL inherits the policy alias. Neither independent setting certifies calibration.
#' @param .scoring_audit Internal fixed-form request; use [semantica_audit_solutions()].
#' @param .content_policy Internal wording-bound policy from a registered pre-data run.
#' @param .theory_run Internal admission and trace state for a registered theory run.
#' @param reference_search Optional registered reference solver and form cap.
#'   Most users should set these in the study specification to [semantica_run()].
#' @param redundancy Optional [semantica_redundancy_policy()]. NULL preserves
#'   historical duplicate handling; an explicit policy enforces direct pair
#'   conflicts and retains pair evidence in `duplicate_clusters$pair_evidence`.
#' @param reference_evidence Optional object or list from [semantica_reference_evidence()].
#'   Primary reference vectors govern the bounded archive, pheromone deposits and
#'   final eligibility; sensitivity panels are descriptive. Point comparisons are
#'   developmental and do not supply calibrated confidence or final validation.
#'   Proxy search fits, scalar fit pruning and loading-based repair are disabled
#'   in this mode. Requested polish/rescue uses a reference walk without factor
#'   fits (the rescue budget takes precedence if both are requested). Final proxy
#'   models are companion diagnostics. Inspect `reference_selection`; `best_items`
#'   is only a provisional carrier when the reference shortlist is unresolved.
#' @param content_review Optional sheet from [semantica_content_review()] or a
#'   callback receiving current item metadata and returning that sheet. Conflicts
#'   are excluded without relaxation. A feasible supported-content form is injected
#'   into the first search iteration and protected in final evaluation (at most one
#'   additional finalist). Missing/ambiguous review is reported separately.
#' @param content_requirement `"none"` keeps existing review admission;
#'   `"declared_supported"` restricts eligibility to supplied supported judgments.
#'   Missing support or infeasible domain/facet/global duplicate constraints
#'   produce an explicit unmet-requirement error; uncertain items are not restored.
#'   Content support does not establish response-based validity.
#' @param fit_cache_dir Optional directory for sealed, input/source/RNG-specific
#'   PFA and final ESEM fits. Scores are recomputed under the current policy.
#' @param final_fit_pruning FALSE by default. In continuous scalar report-only
#'   contexts without repair/reranking, skip final fits whose exact upper bound
#'   cannot beat an evaluated incumbent. Content witnesses remain protected.
#'   Also supports bounded `objective_polish` under the same scalar rule.
#' @param nomological_weight Optional weight between 0 and 1 for matching `expected_factor_relations`; defaults to zero and requires an explicit validation rationale before use.
#' @param content_alignment_mode Content-definition selection policy.
#'   `"diagnostic"` (default) reports alignment without restricting candidates;
#'   `"guard"` excludes only pool-relative clear factor mismatches or explicit
#'   exclusion conflicts when enough alternatives remain; `"off"` disables it.
#'   Facet ambiguity is retained as soft evidence rather than a hard exclusion.
#' @param polarity_action Wording-polarity selection policy. `"guard"` excludes
#'   flagged wording only when the requested factor size remains feasible;
#'   `"diagnostic"` (default) reports flags and `"off"` disables guarding.
#' @param within_target_method Automatic cohesion-target estimator when
#'   `within_similarity_target = NULL`: `"nonredundant_median"` (default) uses
#'   nonredundant within-factor similarities from the current pool/model;
#'   `"legacy_q40"` reproduces the older 0.25--0.55-clamped rule.
#' @param validation_n_on_inadmissible When validation-N planning is requested
#'   and the selected semantic-proxy ESEM is inadmissible, `"skip"` (default)
#'   avoids a misleading sample-size calculation; `"run"` forces the legacy
#'   PFA-informed sensitivity exercise.
#' @param facet_coverage_weight Soft weight rewarding coverage of distinct facets
#'   within each dimension after any hard facet blueprint is satisfied.
#' @param facet_constraint_mode Hard content-blueprint behavior: `"soft"` keeps
#'   legacy weighting only; `"presence"` requires every declared facet to be
#'   represented; `"balanced"` additionally constrains within-factor facet-count
#'   imbalance.
#' @param facet_min_per_facet Minimum selected items required for every declared
#'   facet under a hard facet constraint.
#' @param facet_max_imbalance Maximum allowed difference between the most- and
#'   least-represented facets under `"balanced"`.
#' @param psychometric_guard_weight Soft search penalty/diagnostic strength for
#'   ESEM solutions with weak loadings, very low AVE, high HTMT, or improper
#'   standardized parameters.
#' @param psychometric_guard_action `"penalty"` retains the soft-search behavior;
#'   `"final_constraint"` also requires archived final candidates to pass the
#'   declared guardrails and returns a machine-readable no-solution condition
#'   when none do.
#'   `"report_only"` retains reference diagnostics without a guard penalty,
#'   guard-based rejection, diagnostic bonus reranking, or structural repair.
#'   Numerical admissibility remains required for an active ESEM objective.
#' @param uncalibrated_esem_policy Handling when automatic or explicitly requested ESEM DFI calibration
#'   disables ESEM scoring while final guardrails are hard constraints:
#'   `"fail_early"` (default), `"guard_screen"`, or explicit
#'   `"semantic_fallback"`.
#' @param psychometric_guard_min_ave,psychometric_guard_min_loading,psychometric_guard_min_primary_ge_50
#'   Minimum sample-free proxy-structure diagnostics used by the soft psychometric guard.
#' @param psychometric_guard_min_simple_structure,psychometric_guard_min_dominance,psychometric_guard_max_cross_loading
#'   Optional ESEM structure guard thresholds. `NULL` keeps the legacy soft
#'   guard unchanged; finite values penalize weak simple structure, weak
#'   intended-factor dominance, or large cross-loadings without changing the
#'   fitted loadings themselves.
#' @param psychometric_guard_include_htmt Logical or `NULL`. `NULL` keeps the
#'   legacy behavior where HTMT enters the guard only when
#'   `htmt_objective_role = "penalty"`; `TRUE` lets high HTMT affect the guard
#'   even when HTMT remains separately reported as a diagnostic tile.
#' @param psychometric_guard_ave_warning_action Whether AVE-computation
#'   warnings remain a soft penalty (default) or become an explicit final
#'   admissibility constraint.
#' @param pfa_mode Sample-free pseudo-factor-analysis mode. `"diagnostic"`
#' @param pfa_failure_policy Behavior when objective-mode PFA is unavailable for
#'   a candidate: `"semantic_fallback"` (default) preserves its semantic score,
#'   `"penalize"` uses a zero PFA component for backward-compatible penalization,
#'   and `"stop"` rejects the candidate and aborts a checkpoint if none are usable.
#'   (the default) reports PFA diagnostics without adding them to the ACO
#'   objective, `"objective"` includes PFA simple-structure diagnostics in the
#'   ACO objective, and `"off"` disables them.
#' @param pfa_weight Weight for the PFA component in the semantic/PFA part of
#'   the ACO objective. The ESEM weight is applied after this composite is formed.
#' @param run_pfa_during_search Logical; when `pfa_mode = "objective"`, allow
#'   sample-free PFA diagnostics to enter ACO proposal scoring during search.
#'   Set to `FALSE` to keep PFA for final/diagnostic reporting only.
#' @param pfa_every Positive integer interval for PFA-guided ACO proposal
#'   scoring. The default `1L` preserves the previous objective-mode behavior;
#'   for example, `pfa_every = 10L` runs PFA-guided proposal scoring every tenth
#'   ACO iteration.
#' @param pfa_extraction Extraction used for ACO PFA scoring (`"principal"` is
#'   fast and sample-free, `"ml"` uses covariance-matrix ML, and `"minres"`
#'   uses minimum residual extraction via the psych package).
#' @param pfa_final_extraction Extraction used for final reported PFA diagnostics.
#' @param pfa_rotation Rotation for PFA diagnostics. `"target_oblique"` uses
#'   fully specified oblique target rotation when `GPArotation` is available;
#'   `"oblimin"` uses direct oblimin via `GPArotation`; `"promax"` is an
#'   uninformed oblique fallback, `"varimax"` is orthogonal, and `"none"` is
#'   unrotated.
#' @param pfa_min_loading,pfa_min_margin Simple-structure thresholds for PFA.
#'   `pfa_min_margin = NULL` uses half of `pfa_min_loading`.
#' @param pfa_max_abs_loading Maximum acceptable absolute PFA loading before a
#'   sample-free boundary-loading penalty is applied. The default `Inf`
#'   preserves historical behavior.
#' @param reference_rmsea_close,reference_rmsea_poor,reference_power,reference_alpha
#'   RMSEA-power settings used when `esem_sample_size = "auto"`.
#' @param reference_max_n Optional maximum reference N searched by the
#'   RMSEA-power solver. The default `Inf` lets `"auto"` use the calculated
#'   RMSEA-power solution after applying the ESEM/DFI covariance-stability
#'   floor. Set a finite value to impose a computational ceiling; if the
#'   requested target is not reachable within that ceiling, the ceiling itself
#'   is used as the semantic-proxy ESEM anchor rather than a very small
#'   positive-definite fallback.
#' @param semantic_n_sensitivity Logical; refit the final selected semantic-proxy
#'   ESEM over nearby reference-N anchors and report fit/structure stability.
#' @param semantic_n_grid Optional integer grid for semantic proxy N-sensitivity.
#'   `NULL` derives the grid from the chosen semantic reference N.
#' @param semantic_n_multipliers Multipliers applied to the reference N when
#'   `semantic_n_grid = NULL`.
#' @param semantic_n_iter_max Iteration cap for final semantic proxy
#'   N-sensitivity refits.
#' @param semantic_n_execution Reference-N execution: `"inline"` preserves the
#'   existing backend; `"isolated"` uses a separate serial process; `"deferred"`
#'   saves the request for [semantica_resume_diagnostics()].
#' @param semantic_n_max_seconds Positive wall allowance or `Inf` (default).
#'   A finite allowance implies isolated execution, including process startup.
#'   Isolated/deferred execution requires `finalization_dir`; isolated execution
#'   needs optional `callr` (`pkgload` too for a source checkout).
#' @param finalization_dir Optional parent directory for unique immutable selected
#'   cores and diagnostic records. Selection is saved before secondary diagnostics;
#'   unavailable models are explicitly flagged. Inline serial anchors can be
#'   resumed with recorded RNG; inline parallel diagnostics cannot be replayed
#'   from coordinator RNG. Use isolated/deferred mode for resumable parallel searches.
#' @param semantic_esem_score_mode ESEM score mode. `"current"` preserves the
#'   existing fit-index-weighted score; `"structure_weighted"` gives semantic
#'   factorial-structure diagnostics more weight.
#'   Experimental `"continuous_structure"`, `"continuous_reconstruction"`, and
#'   `"continuous_balanced"` use continuous loading structure, off-diagonal
#'   reconstruction improvement over identity, or their harmonic combination.
#'   See [continuous_structural_utility]. Search DFI and legacy diagnostic bonus
#'   reranking are not used by these modes. Omitted guard action and final
#'   selection resolve to `"report_only"` and `"scalar"` for continuous modes.
#' @param validation_n_diagnostic Logical; estimate a response-data planning N
#'   from a PFA-derived population using fast Wishart Monte Carlo ESEM refits.
#' @param validation_n_reps Number of Monte Carlo replications per candidate N.
#' @param validation_n_grid Optional integer grid of candidate validation sample
#'   sizes. `NULL` uses an adaptive indicators-per-N grid.
#' @param validation_n_max Maximum candidate N for the validation-N diagnostic.
#' @param validation_n_convergence,validation_n_max_heywood,validation_n_min_recovery,validation_n_max_loading_error
#'   Monte Carlo criteria for the recommended validation N.
#' @param validation_n_min_dominance,validation_n_max_cross_error,validation_n_max_factor_cor_error
#'   Optional extra response-data planning criteria for dominance recovery,
#'   cross-loading recovery, and factor-correlation recovery. `NULL` reports
#'   the metric without using it to pass/fail the candidate N.
#' @param final_selection_mode Final archive selection rule. `"pareto"` (default)
#'   retains non-dominated admissible finalists across semantic separation,
#'   primary loading quality, cross-loading control, factor coverage, redundancy,
#'   and ESEM fit, then applies transparent structural priorities. `"scalar"`
#'   preserves legacy scalar final ranking.
#' @param elite_multicriteria_rerank Logical; apply the scalar final ESEM
#'   diagnostic rerank/quality bonus to the elite archive. This is a
#'   multicriteria decision-utility rerank, not Pareto dominance or a
#'   multiobjective ACO archive. `NULL` resolves to `TRUE` unless the deprecated
#'   compatibility alias is supplied.
#' @param elite_pareto_rerank Deprecated compatibility alias for
#'   `elite_multicriteria_rerank`. Supplying it emits a deprecation warning;
#'   do not supply both arguments.
#' @param final_structure_repair Logical; after archive reranking, try a limited
#'   same-factor item-swap pass guided by already computed ESEM/PFA structural
#'   diagnostics. Failing hard guards use feasibility before utility; otherwise
#'   swaps must improve the declared objective.
#' @param final_structure_repair_max_swaps,final_structure_repair_candidates_per_factor,final_structure_repair_min_delta
#'   Limits for the optional final repair pass: accepted swap count, candidate
#'   facet-feasible replacements inspected per factor, and minimum objective
#'   improvement. Risk-ranked targets with no legal move are skipped. Exact-fit
#'   shortlists interleave surrogate-ranked proposals across affected factors.
#' @param final_structure_repair_max_seconds,final_structure_repair_max_evals
#'   Exact-fit launch-time and evaluation budgets for final repair. With a
#'   finite seconds budget, SEMANTICA checks the deadline before each expensive
#'   fit and launches those fits sequentially; an already-running fit is allowed
#'   to finish, so actual elapsed time can exceed the deadline by at most that
#'   in-flight fit. Defaults are 60 seconds and 20 exact evaluations; `Inf`
#'   explicitly removes a budget.
#' @param final_structure_repair_prefilter_top_k Optional cheap surrogate
#'   batch size before full ESEM objective evaluation. If a batch has no
#'   preferred move, the next untested batch is examined within the same fit/time
#'   budgets. The default is 10; `Inf` evaluates all generated proposals at once.
#'   Diagnostics retain per-round coverage, cache use, phase and stopping reason.
#' @param final_structure_repair_auto_skip_infeasible Skip final repair when
#'   pool-health diagnostics show no semantic-eligible same-factor replacement
#'   slack or infeasible duplicate constraints.
#' @param validation_data Optional item-response dataset for a separate final
#'   response-data validation fit using the selected items. It does not turn
#'   search-time proxy diagnostics into proof of construct validity.
#' @param response_analysis Optional separately declared response-analysis list: estimator,
#'   ordered, data_type, model, rotation, rotation_args, iter_max, cutoffs,
#'   criterion_provenance, dataset_role, overlap_declaration, held_out.
#'   Without response cutoffs, raw diagnostics are extracted without cutoff assessment.
#'   Response fit references do not import the semantic optimizer's composite utility.
#' @param validation_ordered Optional ordered item names for ordinal response-data
#'   validation.
#' @param sigmoid_center Sigmoid center for semantic scoring.
#' @param sigmoid_steepness Sigmoid steepness for semantic scoring.
#' @param heuristic_beta Heuristic influence in ACO probability.
#' @param archive_stable_window Stable semantic-archive updates required before
#'   semantic stabilization can contribute to early stopping. This is a search
#'   heuristic, not evidence of global optimality.
#' @param structural_archive_stable_window Stable successful PFA/ESEM archive
#'   updates required for each active structural evidence track.
#' @param min_successful_pfa_checkpoints,min_successful_esem_checkpoints Minimum
#'   successful structural checkpoints required before archive-based early
#'   stopping is eligible. These counts refer to evidence-bearing checkpoints,
#'   not raw iterations.
#' @param pheromone_update Pheromone update mode (`"top_elite"`, `"best_ant"`,
#'   or opt-in `"top_elite_distinct"`); see [semantica_run_custom()].
#' @param fixed_evaporation Fixed evaporation rate (NULL = adaptive).
#' @param debug_mode Simplified debug settings.
#' @param keep_solution_history Record evaluation history. Retained for
#'   backward compatibility; `FALSE` forces `history_mode = "none"`.
#' @param history_mode History retention policy. `"full"` preserves the legacy
#'   candidate-level evaluation history, `"summary"` stores one compact row per
#'   ACO iteration for lighter plotting and diagnostics, and `"none"` retains
#'   no history.
#' @param evaluation_log_dir Optional directory for per-process JSONL ESEM job
#'   start/finish records. Records contain candidate keys and solver diagnostics,
#'   not item text or fitted objects. A killed writer can leave an incomplete
#'   last line. Logging never changes candidate ranking or numerical acceptance.
#' @param use_parallel Enable parallel processing.
#' @param n.cores Requested number of parallel workers, or `"auto"`. Explicit
#'   numeric requests are bounded by the CPU allocation visible to R and
#'   `max.cores`; automatic mode also applies `reserve.cores`.
#' @param reserve.cores Nonnegative number of cores retained for the operating
#'   system/user only when `n.cores = "auto"`.
#' @param max.cores Optional user ceiling on effective workers.
#' @param memory_aware Whether automatic PSOCK worker planning should cap
#'   workers using the measured memory budget. Explicit numeric worker requests
#'   remain user-authoritative.
#' @param seed Optional master seed. Ant construction remains serial, while
#'   expensive task seeds are generated before dispatch so worker scheduling
#'   does not determine random-number streams.
#' @param verbose Print progress.
#' @param ... Additional arguments (unused).
#'
#' @section Side effects:
#' Consumes R RNG state intentionally for ACO search and enabled simulation/
#' sensitivity procedures, may create parallel workers, and performs CPU-based
#' ESEM/PFA/DFI computation. It does not perform provider network I/O.
#'
#' @section Reproducibility:
#' Use `seed` for repeatable stochastic execution. The result records the master
#' seed, task-level seeds, RNG kind, resource decisions, and evaluation telemetry.
#' Parallel and serial execution remain subject to the documented algorithmic
#' seed ledger rather than incidental cache/plot RNG use.
#'
#' @return A named list containing `best_items`, `esem_fit`, `dfi_cutoffs`,
#'   a unique `elite_archive`, psychometric indices, diagnostic metadata, and
#'   `selected_items_detail` when item text is available in `df`. Objective
#'   transparency fields include `proposal_objective_score`,
#'   `final_guided_objective_score`, `search_guidance_status`, and
#'   `objective_context`; the latter records the evidence regime and explicitly
#'   marks the objective as an optimization utility rather than a universal
#'   quality score. `selection_semantic_context` retains candidate-pool versus
#'   selected semantic discrimination/gap values, while
#'   `factor_semantic_diagnostics` exposes local factor separation.
#'   `candidate_counts` and ESEM attempt/success/failure telemetry are also
#'   returned. Quality and
#'   execution metadata are returned in `esem_alignment`,
#'   `esem_admissibility`, `semantic_pair_perturbation_stability`,
#'   `resource_plan`, `performance`, `evaluation_telemetry`, and
#'   `reproducibility`; `split_half_stability` remains a compatibility alias.
#'   `search_objective_score` is retained as a backward-compatible alias for
#'   `proposal_objective_score`.
#'
#' @references
#' Asparouhov, T., & Muthen, B. (2009). Exploratory structural equation
#' modeling. \emph{Structural Equation Modeling, 16}(3), 397-438.
#' \doi{10.1080/10705510903008204}
#'
#' Clark, L. A., & Watson, D. (2019). Constructing validity: New developments
#' in creating objective measuring instruments. \emph{Psychological
#' Assessment, 31}(12), 1412-1427. \doi{10.1037/pas0000626}
#'
#' Dorigo, M., & Stutzle, T. (2004). \emph{Ant Colony Optimization}. MIT Press.
#'
#' @export
#' @examples
#' \dontrun{
#' # See vignette("function-reference", package = "SEMANTICA") for an
#' # offline construction of the prepared object called `wrapped`.
#' result <- ACO_with_ESEM(
#'   cosine_sim_matrix = wrapped$cosine_sim_matrix,
#'   df = wrapped$df,
#'   i.per.f = c(Clarity = 3L, Flexibility = 3L),
#'   ants = 40L,
#'   max.iter = 20L,
#'   run_esem_during_search = FALSE,
#'   dfi_mode = "heuristic_semantic",
#'   pfa_mode = "diagnostic",
#'   use_parallel = FALSE,
#'   verbose = FALSE
#' )
#' }
ACO_with_ESEM <- function(
    cosine_sim_matrix, df = NULL, model_type = "correlated", i.per.f,
    ants = 90, max.iter = 50, search_patience = NULL,
    esem_every = 10, run_esem_during_search = TRUE,
    max_total_iter = NULL, max_esem_fits = NULL, evaporation = NULL,
    esem_weight = 0.50, esem_failure_policy = c("stop", "semantic_fallback"),
    esem_sample_size = "auto", elite_k = 10,
    esem_eval_top_k = NULL, fast_esem = TRUE, fast_esem_iter_max = 500L,
    full_esem_iter_max = 2000L,
    rotation = "geomin", rotation_args = list(geomin.epsilon = 0.50),
    data_type = "continuous", original_data = NULL, target_loadings = 0.70,
    target_factor_cors = NULL,
    dfi_reps = 500, dfi_level = 1, dfi_criterion = "Sensitivity",
    dfi_mode = c(
      "auto", "semantic_roc_dfi", "semantic_approx_dfi",
      "esem_parametric_dfi", "strict_cfa_dfi", "heuristic_semantic"
    ),
    dfi_esem_reps = NULL, dfi_search_reps = NULL,
    final_dfi_recalibrate = FALSE, final_dfi_reps = NULL,
    dfi_roc_misspec_strength = 1.0,
    dfi_esem_strategy = c("fixed", "adaptive"),
    dfi_adaptive_min_reps = NULL, dfi_adaptive_batch_reps = 50L,
    dfi_adaptive_tol = 0.002, dfi_adaptive_stable_batches = 2L,
    dfi_fallback_policy = c("conservative", "requested_only"),
    final_dddfi = FALSE, final_dddfi_reps = 250L,
    final_dddfi_mad_target = c("close", "fair", "mediocre"),
    final_equivtest = TRUE,
    loading_pattern = "varied",
    embed_reliability = 1.0, residual_inflation = 0.0, dfi_warmup_iters = 5L,
    redundancy_threshold = 0.85, dup_threshold = 0.90, htmt_threshold = 0.85,
    cohesion_quantile = NULL, cohesion_retention = 0.75,
    preaco_min_slack = 2L,
    preaco_feasibility_action = c("stop", "warn"),
    within_similarity_target = NULL, within_similarity_band = 0.08,
    semantic_objective_mode = c("relative_conservative", "legacy_target_burden"),
    expected_factor_relations = NULL, nomological_weight = 0,
    facet_coverage_weight = 0.15,
    facet_constraint_mode = c("soft", "presence", "balanced"),
    facet_min_per_facet = 1L,
    facet_max_imbalance = 1L,
    psychometric_guard_weight = 0.50,
    psychometric_guard_action = c("penalty", "final_constraint", "report_only"),
    uncalibrated_esem_policy = c("fail_early", "guard_screen", "semantic_fallback"),
    psychometric_guard_min_ave = 0.30,
    psychometric_guard_min_loading = 0.40,
    psychometric_guard_min_primary_ge_50 = 0.70,
    psychometric_guard_min_simple_structure = NULL,
    psychometric_guard_min_dominance = NULL,
    psychometric_guard_max_cross_loading = NULL,
    psychometric_guard_include_htmt = NULL,
    psychometric_guard_ave_warning_action = c("penalty", "final_constraint"),
    pfa_mode = c("diagnostic", "objective", "off"),
    pfa_weight = 0.20,
    pfa_failure_policy = c("semantic_fallback", "penalize", "stop"),
    run_pfa_during_search = TRUE,
    pfa_every = 1L,
    pfa_extraction = c("principal", "ml", "minres"),
    pfa_final_extraction = c("ml", "principal", "minres"),
    pfa_rotation = c("promax", "target_oblique", "oblimin", "varimax", "none"),
    pfa_min_loading = psychometric_guard_min_loading,
    pfa_min_margin = NULL,
    pfa_max_abs_loading = Inf,
    reference_rmsea_close = 0.05,
    reference_rmsea_poor = 0.06,
    reference_power = 0.80,
    reference_alpha = 0.05,
    reference_max_n = Inf,
    semantic_n_sensitivity = TRUE,
    semantic_n_grid = NULL,
    semantic_n_multipliers = c(0.5, 1, 1.5, 2),
    semantic_n_iter_max = 800L,
    semantic_esem_score_mode = c("current", "structure_weighted", "continuous_structure", "continuous_reconstruction", "continuous_balanced"),
    validation_n_diagnostic = FALSE,
    validation_n_reps = 20L,
    validation_n_grid = NULL,
    validation_n_max = 2000L,
    validation_n_convergence = 0.90,
    validation_n_max_heywood = 0.05,
    validation_n_min_recovery = 0.90,
    validation_n_max_loading_error = 0.10,
    validation_n_min_dominance = NULL,
    validation_n_max_cross_error = NULL,
    validation_n_max_factor_cor_error = NULL,
    sigmoid_center = 0.15, sigmoid_steepness = 10,
    final_selection_mode = c("pareto", "scalar"),
    elite_pareto_rerank = NULL,
    final_structure_repair = FALSE,
    final_structure_repair_max_swaps = 6L,
    final_structure_repair_candidates_per_factor = 6L,
    final_structure_repair_min_delta = 1e-6,
    final_structure_repair_max_seconds = 60,
    final_structure_repair_max_evals = 20L,
    final_structure_repair_prefilter_top_k = 10L,
    final_structure_repair_auto_skip_infeasible = TRUE,
    validation_data = NULL, validation_ordered = NULL, response_analysis = NULL,
    heuristic_beta = 0.50, archive_stable_window = 8L,
    structural_archive_stable_window = 2L,
    min_successful_pfa_checkpoints = 2L,
    min_successful_esem_checkpoints = 2L,
    pheromone_update = c("top_elite", "best_ant", "top_elite_distinct"),
    fixed_evaporation = NULL, debug_mode = FALSE, keep_solution_history = TRUE,
    history_mode = c("full", "summary", "none"),
    use_parallel = TRUE, n.cores = 2L, reserve.cores = 1L,
    max.cores = NULL, memory_aware = TRUE, seed = NULL, verbose = TRUE,
    content_alignment_mode = c("diagnostic", "guard", "off"),
    polarity_action = c("diagnostic", "guard", "off"),
    within_target_method = c("nonredundant_median", "legacy_q40"),
    validation_n_on_inadmissible = c("skip", "run"),
    esem_cadence_mode = c("adaptive", "fixed"),
    htmt_objective_role = c("diagnostic", "penalty"),
    elite_multicriteria_rerank = NULL,
    preaco_relaxation_level = c("strict", "wording_forbidden_relaxed"),
    dfi_bootstrap_candidates = 3L, esem_bounds = "none", esem_exploration_slots = 0L,
    esem_shortlist_policy = c("ant", "distinct"), esem_rng_policy = c("legacy", "candidate"),
    objective_polish = FALSE, objective_polish_max_evals = 20L,
    objective_polish_max_seconds = 60, evaluation_log_dir = NULL,
    finalization_dir = NULL, semantic_n_execution = c("inline", "isolated", "deferred"),
    semantic_n_max_seconds = Inf,
    semantic_reference_policy = c("candidate", "admitted_pool_lower_guard", "admitted_pool_fixed_comparison"),
    semantic_gap_reference = NULL, semantic_cohesion_guard = NULL,
    .scoring_audit = NULL, content_review = NULL, fit_cache_dir = NULL,
    final_fit_pruning = FALSE, content_requirement = c("none", "declared_supported"),
    proposal_rescue = FALSE, proposal_rescue_max_evals = 20L,
    proposal_rescue_max_seconds = 60, proposal_rescue_allow_fit = FALSE,
    reference_evidence = NULL, redundancy = NULL, initial_items = NULL, retain_initial = FALSE,
    reference_search = NULL, ..., .content_policy = NULL, .theory_run = NULL) {

  if (!is.null(reference_search)) {
    reference_search <- .semantica_reference_search_config(reference_search)
    if (is.null(reference_evidence) || !is.null(.scoring_audit) || !is.null(initial_items) ||
        isTRUE(objective_polish) || isTRUE(proposal_rescue) || isTRUE(final_structure_repair))
      stop("Registered reference search requires reference panels and excludes audit, nomination and repair options.", call. = FALSE)
  }

  redundancy <- .semantica_redundancy_policy(redundancy)
  initial_items <- .semantica_initial_input(initial_items)
  retain_initial <- .semantica_assert_flag(retain_initial, "retain_initial")
  if (retain_initial && !is.null(reference_evidence))
    stop("Initial proposal retention requires the ordinary scoring archive.", call. = FALSE)
  semantic_reference_policy <- match.arg(semantic_reference_policy)
  content_requirement <- match.arg(content_requirement)
  semantic_policy <- .semantica_resolve_semantic_policy(semantic_reference_policy,
    semantic_gap_reference, semantic_cohesion_guard)
  semantic_gap_reference <- semantic_policy$gap_reference
  semantic_cohesion_guard <- semantic_policy$cohesion_guard
  final_fit_pruning <- .semantica_assert_flag(final_fit_pruning, "final_fit_pruning")
  fit_cache <- .semantica_fit_cache_context(fit_cache_dir)
  if (!is.null(.scoring_audit) &&
      (!.semantica_continuous_score_mode(semantic_esem_score_mode) ||
       !identical(psychometric_guard_action[1L], "report_only") ||
       !identical(final_selection_mode[1L], "scalar") ||
       isTRUE(elite_multicriteria_rerank) || isTRUE(final_structure_repair) || isTRUE(objective_polish) || isTRUE(proposal_rescue)))
    stop("Native fixed-form audits support continuous, report-only scoring without reranking or repair.")
  semantic_n_options <- .semantica_finalization_options(match.arg(semantic_n_execution), semantic_n_max_seconds, finalization_dir)
  semantic_n_execution <- semantic_n_options$execution
  esem_shortlist_policy <- match.arg(esem_shortlist_policy)
  if (!is.null(evaluation_log_dir) && (!is.character(evaluation_log_dir) || length(evaluation_log_dir) != 1L ||
      is.na(evaluation_log_dir) || !nzchar(evaluation_log_dir))) stop("'evaluation_log_dir' must be NULL or one nonempty path.")
  esem_rng_policy <- match.arg(esem_rng_policy)
  objective_polish <- .semantica_assert_flag(objective_polish, "objective_polish")
  objective_polish_max_evals <- .semantica_assert_positive_integer(objective_polish_max_evals, "objective_polish_max_evals")
  objective_polish_max_seconds <- .semantica_assert_positive_scalar(objective_polish_max_seconds, "objective_polish_max_seconds")
  proposal_rescue <- .semantica_assert_flag(proposal_rescue, "proposal_rescue")
  proposal_rescue_allow_fit <- .semantica_assert_flag(proposal_rescue_allow_fit, "proposal_rescue_allow_fit")
  proposal_rescue_max_evals <- .semantica_assert_positive_integer(proposal_rescue_max_evals, "proposal_rescue_max_evals")
  proposal_rescue_max_seconds <- .semantica_assert_positive_scalar(proposal_rescue_max_seconds, "proposal_rescue_max_seconds")

  if (length(esem_exploration_slots) != 1L || is.na(esem_exploration_slots) || !esem_exploration_slots %in% c(0, 1)) stop("esem_exploration_slots must be 0 or 1.")

  execution_call <- sys.call()
  runtime_warning_events <- .semantica_warning_events()
  withCallingHandlers({
  if (debug_mode) { pheromone_update <- "best_ant"; fixed_evaporation <- 0.05; archive_stable_window <- 3L; verbose <- TRUE }
  pheromone_update <- match.arg(pheromone_update)
  esem_failure_policy <- match.arg(esem_failure_policy)
  dfi_mode <- match.arg(dfi_mode)
  esem_bounds <- .semantica_validate_esem_bounds(esem_bounds, dfi_mode, final_dddfi)
  dfi_esem_reps_supplied <- !is.null(dfi_esem_reps)
  dfi_search_reps_supplied <- !is.null(dfi_search_reps)
  dfi_esem_strategy <- match.arg(dfi_esem_strategy)
  dfi_bootstrap_candidates <- .semantica_assert_positive_integer(dfi_bootstrap_candidates, "dfi_bootstrap_candidates")
  dfi_fallback_policy <- match.arg(dfi_fallback_policy)
  final_dddfi_mad_target <- match.arg(final_dddfi_mad_target)
  pfa_mode <- match.arg(pfa_mode)
  pfa_failure_policy <- match.arg(pfa_failure_policy)
  pfa_extraction <- match.arg(pfa_extraction)
  pfa_final_extraction <- match.arg(pfa_final_extraction)
  pfa_rotation <- match.arg(pfa_rotation)
  semantic_esem_score_mode <- match.arg(semantic_esem_score_mode)
  continuous_scoring <- .semantica_continuous_score_mode(semantic_esem_score_mode)
  if (missing(psychometric_guard_action) && continuous_scoring) psychometric_guard_action <- "report_only"
  if (missing(final_selection_mode) && continuous_scoring) final_selection_mode <- "scalar"
  esem_cadence_mode <- match.arg(esem_cadence_mode)
  history_mode <- match.arg(history_mode)
  content_alignment_mode <- match.arg(content_alignment_mode)
  polarity_action <- match.arg(polarity_action)
  preaco_feasibility_action <- match.arg(preaco_feasibility_action)
  if (missing(preaco_relaxation_level)) preaco_relaxation_level <- "strict"
  within_target_method <- match.arg(within_target_method)
  semantic_objective_mode <- match.arg(semantic_objective_mode)
  htmt_objective_role <- match.arg(htmt_objective_role)
  validation_n_on_inadmissible <- match.arg(validation_n_on_inadmissible)
  final_selection_mode <- match.arg(final_selection_mode)
  facet_constraint_mode <- match.arg(facet_constraint_mode)
  psychometric_guard_action <- match.arg(psychometric_guard_action)
  psychometric_guard_ave_warning_action <- match.arg(psychometric_guard_ave_warning_action)
  uncalibrated_esem_policy <- match.arg(uncalibrated_esem_policy)
  facet_min_per_facet <- suppressWarnings(as.integer(facet_min_per_facet[1L]))
  facet_max_imbalance <- suppressWarnings(as.integer(facet_max_imbalance[1L]))
  if (length(facet_min_per_facet) != 1L || !is.finite(facet_min_per_facet) ||
      facet_min_per_facet < 1L) {
    stop("'facet_min_per_facet' must be a positive integer.", call. = FALSE)
  }
  if (length(facet_max_imbalance) != 1L || !is.finite(facet_max_imbalance) ||
      facet_max_imbalance < 0L) {
    stop("'facet_max_imbalance' must be a non-negative integer.", call. = FALSE)
  }
  preaco_min_slack <- suppressWarnings(as.integer(preaco_min_slack[1L]))
  if (length(preaco_min_slack) != 1L || !is.finite(preaco_min_slack) || preaco_min_slack < 0L) {
    stop("'preaco_min_slack' must be a non-negative integer.", call. = FALSE)
  }
  if (!is.null(elite_multicriteria_rerank) && !is.null(elite_pareto_rerank)) {
    stop("Supply only 'elite_multicriteria_rerank'; 'elite_pareto_rerank' is a deprecated compatibility alias.", call. = FALSE)
  }
  if (is.null(elite_multicriteria_rerank)) {
    elite_multicriteria_rerank <- if (is.null(elite_pareto_rerank)) TRUE else elite_pareto_rerank
  }
  elite_multicriteria_rerank <- .semantica_assert_flag(elite_multicriteria_rerank, "elite_multicriteria_rerank")
  if (!is.null(elite_pareto_rerank)) {
    warning("'elite_pareto_rerank' is deprecated because the procedure is scalar multicriteria reranking, not Pareto dominance; use 'elite_multicriteria_rerank'.", call. = FALSE)
  }
  nomological_weight <- suppressWarnings(as.numeric(nomological_weight[1L]))
  if (length(nomological_weight) != 1L || !is.finite(nomological_weight) || nomological_weight < 0 || nomological_weight > 1) {
    stop("'nomological_weight' must be a finite number in [0, 1].")
  }
  if (nomological_weight > 0 && is.null(expected_factor_relations)) {
    warning("'nomological_weight' > 0 but no 'expected_factor_relations' were supplied; the nomological term will be inactive.", call. = FALSE)
  }
  if (!isTRUE(keep_solution_history)) history_mode <- "none"
  dots <- list(...)
  search_calibration <- dots$search_calibration %||% NULL
  if (!is.null(search_calibration) &&
      (!is.list(search_calibration) || is.null(search_calibration$active_cutoffs))) {
    stop("'search_calibration' must be NULL or a recorded search calibration.", call. = FALSE)
  }
  if (!is.null(dots$cfa_every)) esem_every <- dots$cfa_every
  if (!is.null(dots$cfa_weight)) esem_weight <- dots$cfa_weight
  if (!is.null(dots$cfa_sample_size)) esem_sample_size <- dots$cfa_sample_size
  if (!is.null(.content_policy)) {
    .redesign_verify(.content_policy, "semantica_content_policy")
    if (run_esem_during_search || esem_weight != 0 ||
        (pfa_mode == "objective" && pfa_weight > 0) ||
        psychometric_guard_action != "report_only" || final_selection_mode != "scalar" ||
        isTRUE(elite_multicriteria_rerank) || final_structure_repair ||
        objective_polish || proposal_rescue || retain_initial || !is.null(reference_evidence))
      stop("Content-first ACO requires diagnostic structural settings and scalar finalization.")
  }
  if (!is.null(.theory_run)) {
    if (is.null(.content_policy) || !is.environment(.theory_run))
      stop("Theory admission requires a registered content-first run.", call. = FALSE)
    .theory_run$configuration <- list(effective_selection_policy = "content_first",
      effective_pfa_objective_weight = pfa_weight, effective_search_esem = run_esem_during_search,
      effective_esem_search_weight = esem_weight, effective_final_selection_mode = final_selection_mode,
      effective_final_structure_repair = final_structure_repair)
  }
  # Validate controls that directly define ACO/search cadence before any RNG or
  # resource side effect. Compatibility aliases resolve into the same contract.
  esem_every <- .semantica_assert_positive_integer(
    esem_every, "esem_every", condition_class = "semantica_error_input"
  )
  ants <- .semantica_assert_positive_integer(
    ants, "ants", condition_class = "semantica_error_input"
  )
  max_iter_explicit <- !missing(max.iter)
  max.iter <- .semantica_assert_positive_integer(
    max.iter, "max.iter", condition_class = "semantica_error_input"
  )
  if (is.null(search_patience)) {
    search_patience <- max.iter
  } else {
    search_patience <- .semantica_assert_positive_integer(
      search_patience, "search_patience", condition_class = "semantica_error_input"
    )
    if (isTRUE(max_iter_explicit) && !identical(as.integer(max.iter), as.integer(search_patience))) {
      warning(
        "Both 'search_patience' and legacy 'max.iter' were supplied with different values; ",
        "'search_patience' controls stopping and 'max.iter' is ignored.",
        call. = FALSE
      )
    }
  }
  archive_stable_window <- .semantica_assert_positive_integer(
    archive_stable_window, "archive_stable_window", condition_class = "semantica_error_input"
  )
  structural_archive_stable_window <- .semantica_assert_positive_integer(
    structural_archive_stable_window, "structural_archive_stable_window",
    condition_class = "semantica_error_input"
  )
  min_successful_pfa_checkpoints <- .semantica_assert_positive_integer(
    min_successful_pfa_checkpoints, "min_successful_pfa_checkpoints",
    condition_class = "semantica_error_input"
  )
  min_successful_esem_checkpoints <- .semantica_assert_positive_integer(
    min_successful_esem_checkpoints, "min_successful_esem_checkpoints",
    condition_class = "semantica_error_input"
  )
  aco_start_time <- proc.time()[["elapsed"]]
  if (!is.null(seed)) {
    seed <- suppressWarnings(as.integer(seed[1L]))
    if (length(seed) != 1L || !is.finite(seed) || seed < 0L) {
      stop("'seed' must be NULL or one nonnegative integer.")
    }
    set.seed(seed)
  }
  rng_kind_initial <- RNGkind()
  rng_state_initial <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
    get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  } else {
    NULL
  }
  candidate_master_seed <- if (esem_rng_policy == "candidate" || objective_polish) {
    seed %||% .semantica_preserve_caller_rng(sample.int(.Machine$integer.max, 1L))
  } else NULL
  memory_aware <- .semantica_assert_flag(memory_aware, "memory_aware")
  resource_plan <- semantica_resource_plan(
    n.cores = n.cores,
    use_parallel = use_parallel,
    reserve.cores = reserve.cores,
    max.cores = max.cores,
    memory_aware = memory_aware
  )
  requested_n_cores <- resource_plan$requested_workers
  n.cores <- resource_plan$effective_workers
  use_parallel <- isTRUE(use_parallel) && n.cores > 1L
  if (isTRUE(verbose)) {
    cat("\n[SEMANTICA] Resolved resource plan before ACO/ESEM execution:\n")
    print(resource_plan)
  }
  pfa_every <- suppressWarnings(as.integer(pfa_every[1L]))
  if (length(pfa_every) != 1L || !is.finite(pfa_every) || pfa_every < 1L) {
    stop("'pfa_every' must be a positive integer.")
  }
  if (is.null(max_total_iter)) {
    max_total_iter <- Inf
  } else {
    max_total_iter <- suppressWarnings(as.numeric(max_total_iter[1L]))
    if (length(max_total_iter) != 1L || is.na(max_total_iter) ||
        (is.infinite(max_total_iter) && max_total_iter < 0) ||
        (!is.infinite(max_total_iter) && (!is.finite(max_total_iter) || max_total_iter < 1L))) {
      stop("'max_total_iter' must be NULL, Inf, or a positive integer.")
    }
    if (is.finite(max_total_iter)) max_total_iter <- as.integer(max_total_iter)
  }
  evaporation_resolved <- .semantica_resolve_evaporation(
    evaporation = evaporation,
    max_total_iter = max_total_iter,
    fixed_evaporation = fixed_evaporation
  )
  if (is.null(max_esem_fits)) {
    max_esem_fits <- Inf
  } else {
    max_esem_fits <- suppressWarnings(as.numeric(max_esem_fits[1L]))
    if (length(max_esem_fits) != 1L || is.na(max_esem_fits) ||
        (is.infinite(max_esem_fits) && max_esem_fits < 0) ||
        (!is.infinite(max_esem_fits) && (!is.finite(max_esem_fits) || max_esem_fits < 1L))) {
      stop("'max_esem_fits' must be NULL, Inf, or a positive integer.")
    }
    if (is.finite(max_esem_fits)) max_esem_fits <- as.integer(max_esem_fits)
  }
  esem_weight <- as.numeric(esem_weight)
  if (length(esem_weight) != 1L || is.na(esem_weight) || esem_weight < 0 || esem_weight > 1) {
    stop("'esem_weight' must be a single number between 0 and 1.")
  }
  configured_esem_weight <- esem_weight
  run_esem_during_search <- isTRUE(run_esem_during_search) && esem_weight > 0
  if (!is.null(reference_evidence)) {
    run_esem_during_search <- FALSE
    run_pfa_during_search <- FALSE
    final_fit_pruning <- FALSE
  }
  esem_search_requested <- run_esem_during_search
  if (!is.null(cohesion_quantile)) {
    cohesion_quantile <- suppressWarnings(as.numeric(cohesion_quantile[1L]))
    if (!is.finite(cohesion_quantile) || cohesion_quantile < 0 || cohesion_quantile > 1) {
      stop("'cohesion_quantile' must be NULL or a number between 0 and 1.")
    }
    cohesion_retention <- 1 - cohesion_quantile
    warning(
      "'cohesion_quantile' is deprecated because its direction is counterintuitive; ",
      "use 'cohesion_retention = ", sprintf("%.3f", cohesion_retention),
      "' to retain the same candidate proportion.",
      call. = FALSE
    )
  }
  cohesion_retention <- suppressWarnings(as.numeric(cohesion_retention[1L]))
  if (!is.finite(cohesion_retention) || cohesion_retention <= 0 || cohesion_retention > 1) {
    stop("'cohesion_retention' must be a number greater than 0 and no greater than 1.")
  }
  if (!is.null(dfi_search_reps)) {
    dfi_search_reps <- suppressWarnings(as.integer(dfi_search_reps[1L]))
    if (!is.finite(dfi_search_reps) || dfi_search_reps < 1L) {
      stop("'dfi_search_reps' must be NULL or a positive replication count.")
    }
    dfi_esem_reps <- max(20L, dfi_search_reps)
  } else if (!is.null(dfi_esem_reps)) {
    dfi_esem_reps <- suppressWarnings(as.integer(dfi_esem_reps[1L]))
    if (!is.finite(dfi_esem_reps) || dfi_esem_reps < 1L) {
      stop("'dfi_esem_reps' must be NULL or a positive replication count.")
    }
    dfi_esem_reps <- max(20L, dfi_esem_reps)
  } else {
    # ESEM-parametric DFI is much more expensive than CFA-style DFI because
    # each replication refits a rotated ESEM model. Cap the automatic default,
    # while allowing authors to request more precision explicitly.
    dfi_esem_reps <- max(50L, min(150L, as.integer(dfi_reps)))
  }
  dfi_adaptive_batch_reps <- suppressWarnings(as.integer(dfi_adaptive_batch_reps[1L]))
  if (length(dfi_adaptive_batch_reps) != 1L ||
      !is.finite(dfi_adaptive_batch_reps) || dfi_adaptive_batch_reps < 1L) {
    stop("'dfi_adaptive_batch_reps' must be a positive replication count.")
  }
  dfi_adaptive_tol <- suppressWarnings(as.numeric(dfi_adaptive_tol[1L]))
  if (length(dfi_adaptive_tol) != 1L || !is.finite(dfi_adaptive_tol) || dfi_adaptive_tol <= 0) {
    stop("'dfi_adaptive_tol' must be a positive numeric cutoff tolerance.")
  }
  dfi_adaptive_stable_batches <- suppressWarnings(as.integer(dfi_adaptive_stable_batches[1L]))
  if (length(dfi_adaptive_stable_batches) != 1L ||
      !is.finite(dfi_adaptive_stable_batches) || dfi_adaptive_stable_batches < 1L) {
    stop("'dfi_adaptive_stable_batches' must be a positive integer.")
  }
  if (!is.null(dfi_adaptive_min_reps)) {
    dfi_adaptive_min_reps <- suppressWarnings(as.integer(dfi_adaptive_min_reps[1L]))
    if (length(dfi_adaptive_min_reps) != 1L ||
        !is.finite(dfi_adaptive_min_reps) || dfi_adaptive_min_reps < 1L) {
      stop("'dfi_adaptive_min_reps' must be NULL or a positive replication count.")
    }
  }
  final_dfi_recalibrate <- isTRUE(final_dfi_recalibrate)
  if (!is.null(final_dfi_reps)) {
    final_dfi_reps <- suppressWarnings(as.integer(final_dfi_reps[1L]))
    if (!is.finite(final_dfi_reps) || final_dfi_reps < 1L) {
      stop("'final_dfi_reps' must be NULL or a positive replication count.")
    }
    final_dfi_reps <- max(20L, final_dfi_reps)
  } else {
    final_dfi_reps <- dfi_esem_reps
  }
  final_dddfi <- isTRUE(final_dddfi)
  final_equivtest <- isTRUE(final_equivtest)
  final_dddfi_reps <- max(20L, as.integer(final_dddfi_reps))
  fast_esem_iter_max <- max(100L, as.integer(fast_esem_iter_max))
  full_esem_iter_max <- max(fast_esem_iter_max, as.integer(full_esem_iter_max))
  within_similarity_band <- as.numeric(within_similarity_band)
  if (length(within_similarity_band) != 1L || is.na(within_similarity_band) || within_similarity_band <= 0) {
    stop("'within_similarity_band' must be a positive number.")
  }
  facet_coverage_weight <- as.numeric(facet_coverage_weight)
  if (length(facet_coverage_weight) != 1L || is.na(facet_coverage_weight) || facet_coverage_weight < 0 || facet_coverage_weight > 1) {
    stop("'facet_coverage_weight' must be a single number between 0 and 1.")
  }
  psychometric_guard_weight <- as.numeric(psychometric_guard_weight)
  if (length(psychometric_guard_weight) != 1L || is.na(psychometric_guard_weight) || psychometric_guard_weight < 0 || psychometric_guard_weight > 1) {
    stop("'psychometric_guard_weight' must be a single number between 0 and 1.")
  }
  psychometric_guard_min_ave <- as.numeric(psychometric_guard_min_ave)
  if (length(psychometric_guard_min_ave) != 1L || is.na(psychometric_guard_min_ave) || psychometric_guard_min_ave < 0 || psychometric_guard_min_ave > 1) {
    stop("'psychometric_guard_min_ave' must be a single number between 0 and 1.")
  }
  psychometric_guard_min_loading <- as.numeric(psychometric_guard_min_loading)
  if (length(psychometric_guard_min_loading) != 1L || is.na(psychometric_guard_min_loading) || psychometric_guard_min_loading < 0 || psychometric_guard_min_loading > 1) {
    stop("'psychometric_guard_min_loading' must be a single number between 0 and 1.")
  }
  psychometric_guard_min_primary_ge_50 <- as.numeric(psychometric_guard_min_primary_ge_50)
  if (length(psychometric_guard_min_primary_ge_50) != 1L || is.na(psychometric_guard_min_primary_ge_50) || psychometric_guard_min_primary_ge_50 < 0 || psychometric_guard_min_primary_ge_50 > 1) {
    stop("'psychometric_guard_min_primary_ge_50' must be a single number between 0 and 1.")
  }
  validate_optional_probability <- function(value, arg_name) {
    if (is.null(value)) return(NULL)
    value <- suppressWarnings(as.numeric(value[1L]))
    if (length(value) != 1L || is.na(value) || !is.finite(value) || value < 0 || value > 1) {
      stop(sprintf("'%s' must be NULL or a single number between 0 and 1.", arg_name), call. = FALSE)
    }
    value
  }
  psychometric_guard_min_simple_structure <- validate_optional_probability(
    psychometric_guard_min_simple_structure, "psychometric_guard_min_simple_structure"
  )
  psychometric_guard_min_dominance <- validate_optional_probability(
    psychometric_guard_min_dominance, "psychometric_guard_min_dominance"
  )
  psychometric_guard_max_cross_loading <- validate_optional_probability(
    psychometric_guard_max_cross_loading, "psychometric_guard_max_cross_loading"
  )
  psychometric_guard_include_htmt <- if (is.null(psychometric_guard_include_htmt)) {
    identical(htmt_objective_role, "penalty")
  } else {
    .semantica_assert_flag(psychometric_guard_include_htmt, "psychometric_guard_include_htmt")
  }
  pfa_weight <- as.numeric(pfa_weight)
  if (length(pfa_weight) != 1L || is.na(pfa_weight) || pfa_weight < 0 || pfa_weight > 1) {
    stop("'pfa_weight' must be a single number between 0 and 1.")
  }
  if (pfa_mode != "objective") pfa_weight <- 0
  run_pfa_during_search <- isTRUE(run_pfa_during_search) &&
    pfa_mode == "objective" && pfa_weight > 0
  pfa_min_loading <- as.numeric(pfa_min_loading)
  if (length(pfa_min_loading) != 1L || is.na(pfa_min_loading) || pfa_min_loading <= 0 || pfa_min_loading > 1) {
    stop("'pfa_min_loading' must be a single number in (0, 1].")
  }
  if (!is.null(pfa_min_margin)) {
    pfa_min_margin <- as.numeric(pfa_min_margin)
    if (length(pfa_min_margin) != 1L || is.na(pfa_min_margin) || pfa_min_margin <= 0 || pfa_min_margin > 1) {
      stop("'pfa_min_margin' must be NULL or a single number in (0, 1].")
    }
  }
  pfa_max_abs_loading <- suppressWarnings(as.numeric(pfa_max_abs_loading[1L]))
  if (length(pfa_max_abs_loading) != 1L || is.na(pfa_max_abs_loading) || pfa_max_abs_loading <= 0) {
    stop("'pfa_max_abs_loading' must be a positive number or Inf.", call. = FALSE)
  }
  final_structure_repair <- .semantica_assert_flag(final_structure_repair, "final_structure_repair")
  final_structure_repair_max_swaps <- .semantica_assert_positive_integer(
    final_structure_repair_max_swaps, "final_structure_repair_max_swaps",
    condition_class = "semantica_error_input"
  )
  final_structure_repair_candidates_per_factor <- .semantica_assert_positive_integer(
    final_structure_repair_candidates_per_factor, "final_structure_repair_candidates_per_factor",
    condition_class = "semantica_error_input"
  )
  final_structure_repair_min_delta <- .semantica_assert_positive_scalar(
    final_structure_repair_min_delta, "final_structure_repair_min_delta",
    condition_class = "semantica_error_input"
  )
  .repair_budget <- function(value, arg_name) {
    value <- suppressWarnings(as.numeric(value[1L]))
    if (length(value) != 1L || is.na(value) || value <= 0 ||
        (!is.finite(value) && !is.infinite(value))) {
      .semantica_validation_error(
        arg_name, "a positive number or Inf", value,
        condition_class = "semantica_error_input"
      )
    }
    value
  }
  final_structure_repair_max_seconds <- .repair_budget(
    final_structure_repair_max_seconds, "final_structure_repair_max_seconds"
  )
  final_structure_repair_max_evals <- .repair_budget(
    final_structure_repair_max_evals, "final_structure_repair_max_evals"
  )
  final_structure_repair_prefilter_top_k <- .repair_budget(
    final_structure_repair_prefilter_top_k, "final_structure_repair_prefilter_top_k"
  )
  final_structure_repair_auto_skip_infeasible <- .semantica_assert_flag(
    final_structure_repair_auto_skip_infeasible,
    "final_structure_repair_auto_skip_infeasible"
  )
  utility_policy_requested <- list(guard_weight = psychometric_guard_weight,
    final_structure_repair = final_structure_repair, elite_multicriteria_rerank = elite_multicriteria_rerank)
  if (psychometric_guard_action == "report_only") {
    psychometric_guard_weight <- 0
    final_structure_repair <- FALSE
  }
  if (continuous_scoring || psychometric_guard_action == "report_only") elite_multicriteria_rerank <- FALSE
  if (final_fit_pruning && (!continuous_scoring || psychometric_guard_action != "report_only" ||
      final_selection_mode != "scalar" || elite_multicriteria_rerank || final_structure_repair))
    stop("Final fit pruning requires continuous scalar report-only scoring without repair or reranking.", call. = FALSE)
  reference_rmsea_close <- as.numeric(reference_rmsea_close)
  reference_rmsea_poor <- as.numeric(reference_rmsea_poor)
  reference_power <- as.numeric(reference_power)
  reference_alpha <- as.numeric(reference_alpha)
  reference_max_n_value <- if (is.null(reference_max_n)) {
    Inf
  } else {
    suppressWarnings(as.numeric(reference_max_n[1L]))
  }
  if (length(reference_max_n_value) == 0L ||
      is.na(reference_max_n_value) ||
      reference_max_n_value <= 0) {
    reference_max_n_value <- Inf
  }
  reference_max_n <- if (is.finite(reference_max_n_value)) {
    max(50L, as.integer(reference_max_n_value))
  } else {
    Inf
  }
  semantic_n_sensitivity <- isTRUE(semantic_n_sensitivity)
  semantic_n_iter_max <- max(100L, as.integer(semantic_n_iter_max))
  semantic_n_multipliers <- sort(unique(as.numeric(semantic_n_multipliers)))
  semantic_n_multipliers <- semantic_n_multipliers[is.finite(semantic_n_multipliers) & semantic_n_multipliers > 0]
  if (length(semantic_n_multipliers) == 0L) semantic_n_multipliers <- c(0.5, 1, 1.5, 2)
  if (!is.null(semantic_n_grid)) {
    semantic_n_grid <- sort(unique(as.integer(semantic_n_grid)))
    semantic_n_grid <- semantic_n_grid[is.finite(semantic_n_grid) & semantic_n_grid > 0L]
    if (length(semantic_n_grid) == 0L) semantic_n_grid <- NULL
  }
  validation_n_diagnostic <- isTRUE(validation_n_diagnostic)
  validation_n_reps <- max(5L, as.integer(validation_n_reps))
  validation_n_max <- max(100L, as.integer(validation_n_max))
  validation_n_convergence <- as.numeric(validation_n_convergence)
  validation_n_max_heywood <- as.numeric(validation_n_max_heywood)
  validation_n_min_recovery <- as.numeric(validation_n_min_recovery)
  validation_n_max_loading_error <- as.numeric(validation_n_max_loading_error)
  if (!is.finite(reference_rmsea_close) || !is.finite(reference_rmsea_poor) ||
      reference_rmsea_close < 0 || reference_rmsea_poor <= reference_rmsea_close) {
    stop("'reference_rmsea_close' must be >= 0 and smaller than 'reference_rmsea_poor'.")
  }
  if (!is.finite(reference_power) || reference_power <= 0 || reference_power >= 1) {
    stop("'reference_power' must be a probability between 0 and 1.")
  }
  if (!is.finite(reference_alpha) || reference_alpha <= 0 || reference_alpha >= 1) {
    stop("'reference_alpha' must be a probability between 0 and 1.")
  }
  if (!is.finite(validation_n_convergence) || validation_n_convergence <= 0 || validation_n_convergence > 1 ||
      !is.finite(validation_n_max_heywood) || validation_n_max_heywood < 0 || validation_n_max_heywood >= 1 ||
      !is.finite(validation_n_min_recovery) || validation_n_min_recovery <= 0 || validation_n_min_recovery > 1 ||
      !is.finite(validation_n_max_loading_error) || validation_n_max_loading_error <= 0 || validation_n_max_loading_error > 1) {
    stop("Validation-N diagnostic criteria must be finite probabilities/error thresholds in valid ranges.")
  }
  optional_validation_values <- list(
    validation_n_min_dominance = validation_n_min_dominance,
    validation_n_max_cross_error = validation_n_max_cross_error,
    validation_n_max_factor_cor_error = validation_n_max_factor_cor_error
  )
  for (nm in names(optional_validation_values)) {
    val <- optional_validation_values[[nm]]
    if (!is.null(val)) {
      val <- suppressWarnings(as.numeric(val[1L]))
      if (!is.finite(val) || val < 0 || val > 1) {
        stop(sprintf("'%s' must be NULL or a finite number between 0 and 1.", nm))
      }
      assign(nm, val)
    }
  }
  if (!is.null(validation_n_grid)) {
    validation_n_grid <- sort(unique(as.integer(validation_n_grid)))
    validation_n_grid <- validation_n_grid[is.finite(validation_n_grid) & validation_n_grid > 0L]
    if (length(validation_n_grid) == 0L) validation_n_grid <- NULL
  }
  dfi_roc_misspec_strength <- as.numeric(dfi_roc_misspec_strength)
  if (length(dfi_roc_misspec_strength) != 1L || is.na(dfi_roc_misspec_strength) || dfi_roc_misspec_strength <= 0) {
    stop("'dfi_roc_misspec_strength' must be a positive number.")
  }
  dfi_roc_misspec_strength <- min(2.0, dfi_roc_misspec_strength)

  if (is.data.frame(cosine_sim_matrix)) cosine_sim_matrix <- as.matrix(cosine_sim_matrix)
  if (inherits(cosine_sim_matrix, "Matrix")) cosine_sim_matrix <- as.matrix(cosine_sim_matrix)
  storage.mode(cosine_sim_matrix) <- "double"
  if (!is.matrix(cosine_sim_matrix) || length(dim(cosine_sim_matrix)) != 2L) stop("cosine_sim_matrix must be a matrix.")
  if (nrow(cosine_sim_matrix) != ncol(cosine_sim_matrix)) stop("cosine_sim_matrix must be square.")
  if (is.null(rownames(cosine_sim_matrix)) || is.null(colnames(cosine_sim_matrix))) stop("cosine_sim_matrix must have rownames and colnames.")

  if (is.null(df)) stop("'df' (item metadata dataframe) is required.")
  id_col <- NULL
  # Prefer explicit identifier columns over `item`, which often contains item
  # wording in generated metadata and would not match the cosine matrix names.
  for (cc in c("ID", "item_id", "id", "item_name", "Item", "item")) { if (cc %in% colnames(df)) { id_col <- cc; break } }
  item_ids <- if (!is.null(id_col)) as.character(df[[id_col]]) else rownames(df)
  if (anyNA(item_ids) || any(!nzchar(trimws(item_ids)))) stop("Item IDs in 'df' must be non-missing and non-empty.")
  if (anyDuplicated(item_ids)) stop("Item IDs in 'df' must be unique.")
  .semantica_source_nomination_check(initial_items, item_ids, df)

  type_col <- NULL
  for (cc in c("type", "Type", "factor", "Factor", "dimension", "Dimension", "scale", "Scale")) { if (cc %in% colnames(df)) { type_col <- cc; break } }
  if (is.null(type_col)) stop("Cannot find factor-assignment column in 'df'.")
  item_types <- as.character(df[[type_col]])

  facet_col <- NULL
  for (cc in c("Facet", "facet", "subfacet", "domain", "Domain")) { if (cc %in% colnames(df)) { facet_col <- cc; break } }
  item_facets_all <- if (!is.null(facet_col)) as.character(df[[facet_col]]) else item_types

  if (missing(i.per.f)) stop("'i.per.f' must be a named integer vector.")
  i.per.f <- .semantica_validate_i_per_f(i.per.f)
  factors <- names(i.per.f); n_factors <- length(factors)
  preaco_relaxation_level <- .semantica_normalize_relaxation_policy(
    preaco_relaxation_level, factors, arg = "preaco_relaxation_level"
  )
  dfi_total_items <- sum(as.integer(i.per.f), na.rm = TRUE)
  dfi_auto_skipped_semantic_roc <- .semantica_should_skip_auto_semantic_roc(
    dfi_mode = dfi_mode,
    dfi_esem_reps = dfi_esem_reps,
    dfi_esem_reps_supplied = dfi_esem_reps_supplied,
    dfi_search_reps_supplied = dfi_search_reps_supplied,
    use_parallel = use_parallel,
    n_items = dfi_total_items,
    n_factors = n_factors
  )
  dfi_auto_skipped_semantic_approx <- .semantica_should_skip_auto_semantic_approx(
    dfi_mode = dfi_mode,
    auto_skipped_semantic_roc = dfi_auto_skipped_semantic_roc,
    use_parallel = use_parallel,
    n_items = dfi_total_items,
    n_factors = n_factors
  )
  dfi_auto_skip_reason <- NULL
  if (isTRUE(dfi_auto_skipped_semantic_roc)) {
    dfi_auto_skip_reason <- sprintf(
      "high-dimensional ESEM auto calibration with bounded ESEM-DFI budget (%d items, %d factors, %d reps)",
      dfi_total_items, n_factors, dfi_esem_reps
    )
    if (isTRUE(verbose)) {
      message(
        "[DFI] Auto calibration: skipping semantic-ROC prepass for ",
        dfi_auto_skip_reason,
        if (isTRUE(dfi_auto_skipped_semantic_approx)) {
          "; serial high-dimensional auto mode will go directly to ESEM-parametric DFI. "
        } else {
          "; semantic-approximate ESEM DFI will be tried if bootstrap ESEM succeeds, otherwise SEMANTICA will continue the documented fallback ladder. "
        },
        "Set dfi_mode = 'semantic_roc_dfi' to force ROC."
      )
    }
  }
  if (is.null(esem_eval_top_k)) {
    esem_eval_top_k_eff <- min(as.integer(ants), max(as.integer(elite_k), ceiling(as.integer(ants) * 0.35)))
  } else {
    if (length(esem_eval_top_k) != 1L || is.na(esem_eval_top_k)) {
      stop("'esem_eval_top_k' must be NULL, Inf, or a positive integer.")
    }
    if (is.infinite(esem_eval_top_k)) {
      esem_eval_top_k_eff <- as.integer(ants)
    } else {
      esem_eval_top_k <- suppressWarnings(as.integer(esem_eval_top_k))
      esem_eval_top_k_eff <- max(1L, min(as.integer(ants), esem_eval_top_k))
    }
  }
  missing_f <- setdiff(factors, unique(item_types))
  if (length(missing_f) > 0L) stop("Factors not found in df: ", paste(missing_f, collapse = ", "))

  list.items <- lapply(setNames(factors, factors), function(f) intersect(item_ids[item_types == f], rownames(cosine_sim_matrix)))
  generated_counts <- vapply(list.items, length, integer(1L))
  generated_search_space <- .semantica_constrained_search_space(generated_counts, i.per.f)
  if (!is.null(.theory_run)) list.items <- lapply(list.items, intersect, y = .theory_run$eligible_ids)
  content_review <- .semantica_resolve_content_review(content_review, df)
  list.items <- .semantica_content_admission(list.items, content_review, i.per.f, content_requirement)
  review_admitted_ids <- unlist(list.items, use.names = FALSE)

  # Apply the exact same effective guard policy that the pre-ACO gate uses.
  # Default fail-closed mode never restores excluded items merely to satisfy
  # cardinality. The historical broaden-on-shortage behavior is retained only
  # for the explicit compatibility action `preaco_feasibility_action = "warn"`.
  guard_audit <- list()
  apply_policy_guard <- function(lists, eligible_ids, label) {
    audit <- list()
    if (is.null(eligible_ids)) return(list(lists = lists, audit = audit))
    for (f in factors) {
      before <- length(lists[[f]])
      candidate <- intersect(lists[[f]], eligible_ids)
      enforce <- !identical(preaco_feasibility_action, "warn") ||
        length(candidate) >= i.per.f[[f]]
      if (enforce) {
        lists[[f]] <- candidate
      } else if (verbose) {
        warning(sprintf("%s guard not enforced for factor '%s' in compatibility warn mode: only %d eligible candidate(s) for a target of %d; retaining the broader pool.",
                        label, f, length(candidate), i.per.f[[f]]), call.=FALSE)
      }
      audit[[f]] <- list(
        before = before, eligible = length(candidate), after = length(lists[[f]]),
        enforced = enforce, relaxation_level = preaco_relaxation_level[[f]]
      )
    }
    list(lists = lists, audit = audit)
  }
  if (identical(content_alignment_mode, "guard")) {
    content_policy <- .semantica_preaco_guard_mask(
      df = df, item_ids = item_ids,
      content_alignment_mode = content_alignment_mode,
      polarity_action = "off",
      relaxation_level = preaco_relaxation_level
    )
    aligned_ids <- item_ids[content_policy$pass]
    tmp_guard <- apply_policy_guard(list.items, aligned_ids, "Construct-alignment")
    list.items <- tmp_guard$lists
    guard_audit$content_alignment <- tmp_guard$audit
    relaxed_factors <- names(preaco_relaxation_level)[
      preaco_relaxation_level == "wording_forbidden_relaxed"
    ]
    guard_audit$content_alignment_rule <- if (!length(relaxed_factors)) {
      paste(
        "Pool-relative robust guard: robust construct mismatch and calibrated",
        "forbidden-concept conflicts are excluded; ambiguity and unresolved calibration remain diagnostic."
      )
    } else {
      paste0(
        "Factor-specific recovery policy: forbidden-concept conflicts are relaxed only for ",
        paste(relaxed_factors, collapse = ", "),
        "; robust construct mismatch and polarity remain hard; unresolved alignment remains diagnostic after one bounded refresh."
      )
    }
  }
  if (identical(polarity_action, "guard") && "semantica_polarity_flag" %in% names(df)) {
    polarity_policy <- .semantica_preaco_guard_mask(
      df = df, item_ids = item_ids,
      content_alignment_mode = "off",
      polarity_action = polarity_action,
      relaxation_level = preaco_relaxation_level
    )
    safe_ids <- item_ids[polarity_policy$pass]
    tmp_guard <- apply_policy_guard(list.items, safe_ids, "Polarity")
    list.items <- tmp_guard$lists; guard_audit$polarity <- tmp_guard$audit
    if (!is.null(.theory_run)) .theory_run$polarity_guarded <- unlist(list.items, use.names = FALSE)
  }
  guard_audit$effective_constraint_level <- preaco_relaxation_level
  guarded_counts <- vapply(list.items, length, integer(1L))
  eligible_search_space <- .semantica_constrained_search_space(guarded_counts, i.per.f)
  item.vector <- unlist(list.items, use.names = FALSE)
  if (!is.null(.theory_run)) .theory_run$native_guarded <- item.vector
  item.factor.lookup <- stats::setNames(
    rep(factors, vapply(list.items, length, integer(1L))),
    item.vector
  )
  item.facet.lookup <- stats::setNames(item_facets_all[match(item.vector, item_ids)], item.vector)
  # Facet labels keep coverage credit through ordinary ambiguity. Only a clear
  # pool-relative facet mismatch removes facet credit; this avoids turning tiny
  # top-rank differences between neighboring facets into hard coverage losses.
  if ("semantica_facet_clear_mismatch" %in% names(df)) {
    facet_diag <- df$semantica_facet_clear_mismatch[match(item.vector, item_ids)]
    facet_misaligned <- !is.na(facet_diag) & as.logical(facet_diag)
    item.facet.lookup[facet_misaligned] <- item.factor.lookup[names(item.facet.lookup)[facet_misaligned]]
  } else if ("semantica_facet_aligned" %in% names(df)) {
    # Backward-compatible fallback for metadata produced before 0.2.7.
    facet_diag <- df$semantica_facet_aligned[match(item.vector, item_ids)]
    facet_misaligned <- !is.na(facet_diag) & !as.logical(facet_diag)
    item.facet.lookup[facet_misaligned] <- item.factor.lookup[names(item.facet.lookup)[facet_misaligned]]
  }
  bad_facet <- is.na(item.facet.lookup) | !nzchar(item.facet.lookup)
  bad_facet[is.na(bad_facet)] <- TRUE
  item.facet.lookup[bad_facet] <- item.factor.lookup[names(item.facet.lookup)[bad_facet]]
  # Hard facet constraints and soft coverage both reference the declared item
  # metadata, not the post-alignment fallback labels. A clear facet mismatch may
  # remove an item's facet credit, but it must not redefine the construct's
  # required facet universe.
  facets.by.factor <- lapply(setNames(factors, factors), function(f) {
    f_facets <- unique(item_facets_all[item_types == f])
    f_facets[!is.na(f_facets) & nzchar(trimws(f_facets))]
  })
  n_items <- length(item.vector)
  if (!all(item.vector %in% rownames(cosine_sim_matrix))) stop("Some items from df not found in cosine_sim_matrix.")
  if (any(vapply(list.items, length, integer(1L)) < i.per.f[factors])) stop("Not enough items for at least one factor.")
  duplicate_clusters <- .semantica_duplicate_evidence(
    cosine_sim_matrix, item.vector,
    threshold = dup_threshold,
    assignment = item.factor.lookup, redundancy = redundancy, data = df
  )
  duplicate_cluster_id <- duplicate_clusters$item_cluster
  duplicate_guard_infeasible <- FALSE
  duplicate_feasibility <- do.call(rbind, lapply(factors, function(f) {
    f_items <- list.items[[f]]
    independent_units <- .semantica_duplicate_units(f_items, duplicate_cluster_id)
    requested <- as.integer(i.per.f[[f]])
    feasible <- is.na(independent_units) || independent_units >= requested
    data.frame(
      factor = f,
      eligible_items = length(f_items),
      requested_selected = requested,
      independent_duplicate_units = independent_units,
      feasible = feasible,
      status = if (is.na(independent_units)) "requires_joint_check" else if (feasible) "feasible" else "infeasible",
      stringsAsFactors = FALSE
    )
  }))
  rownames(duplicate_feasibility) <- NULL
  duplicate_guard_infeasible <- any(!duplicate_feasibility$feasible)

  reference_n_info <- estimate_esem_reference_sample_size(
    items_per_factor = i.per.f,
    n_factors = n_factors,
    rmsea_null = reference_rmsea_close,
    rmsea_alt = reference_rmsea_poor,
    power = reference_power,
    alpha = reference_alpha,
    min_n = NULL,
    max_n = reference_max_n
  )
  sample_size_auto <- is.null(esem_sample_size) ||
    (length(esem_sample_size) == 1L && is.character(esem_sample_size) &&
       tolower(esem_sample_size) %in% c("auto", "adaptive", "rmsea_power")) ||
    (length(esem_sample_size) == 1L && is.numeric(esem_sample_size) && is.na(esem_sample_size))
  if (sample_size_auto) {
    esem_sample_size <- reference_n_info$n_obs
  } else {
    esem_sample_size <- suppressWarnings(as.integer(esem_sample_size[[1L]]))
    if (is.na(esem_sample_size) || esem_sample_size <= reference_n_info$p + 2L) {
      stop("'esem_sample_size' must be 'auto' or an integer greater than the number of selected indicators + 2.")
    }
  }
  reference_n_info$used_n_obs <- as.integer(esem_sample_size)
  reference_n_info$auto <- isTRUE(sample_size_auto)

  if (verbose) { cat("\n============================================================\nPHASE 0 -- ITEM COHESION PRE-FILTER\n============================================================\n") }
  if (verbose) {
    cat(sprintf("  Semantic-proxy reference N for RMSEA-power fit sensitivity: %d (%s; df=%.1f, RMSEA %.3f vs %.3f, power %.2f)\n",
                esem_sample_size,
                if (isTRUE(reference_n_info$auto)) reference_n_info$method else "user supplied",
                reference_n_info$df,
                reference_n_info$rmsea_null,
                reference_n_info$rmsea_alt,
                reference_n_info$power))
    cat("  Reference N role : fit/DFI anchor for the embedding-derived correlation proxy; not a respondent validation sample size.\n")
    if (isTRUE(reference_n_info$stability_floor_applied)) {
      cat(sprintf(
        "  Reference N note : RMSEA-power alone suggested N=%d; covariance-stability floor raised the ESEM/DFI anchor to N=%d.\n",
        reference_n_info$power_only_n_obs,
        reference_n_info$stability_floor_n
      ))
    }
    if (isTRUE(reference_n_info$underpowered_at_max_n)) {
      cat("  Reference N note : target power was not reached within reference_max_n; using the ceiling as the proxy ESEM anchor.\n")
    }
    if (isTRUE(reference_n_info$low_df_warning)) {
      cat("  Reference N note : low approximate EFA df; inspect semantic proxy N-sensitivity diagnostics.\n")
    }
    if (inherits(duplicate_cluster_id, "semantica_pair_constraints")) {
      cat(sprintf("  Duplicate policy: experimental direct pairs; %d conflicts; automatic=%s\n",
        sum(duplicate_clusters$pair_evidence$pairs$hard_conflict),
        duplicate_cluster_id$automatic))
    } else if (duplicate_clusters$n_clusters > 0L) {
      cat(sprintf("  Duplicate clusters: %d clusters / %d items at cosine >= %.3f%s\n",
                  duplicate_clusters$n_clusters,
                  duplicate_clusters$n_items_clustered,
                  duplicate_clusters$threshold,
                  if (duplicate_clusters$n_exact_pairs > 0L) sprintf(" (%d near-exact pairs)", duplicate_clusters$n_exact_pairs) else ""))
      if (isTRUE(duplicate_guard_infeasible)) {
        bad_dup <- duplicate_feasibility$factor[!duplicate_feasibility$feasible]
        cat(sprintf(
          "  Duplicate guard: infeasible for %s; joint feasibility will be checked before search.\n",
          paste(bad_dup, collapse = ", ")
        ))
      }
    }
  }
  within_similarity_target_eff <- estimate_within_similarity_targets(
    list.items, cosine_sim_matrix, factors, within_similarity_target,
    redundancy_threshold = redundancy_threshold,
    within_similarity_band = within_similarity_band,
    method = within_target_method
  )
  content_alignment_margin <- NULL
  if ("semantica_factor_margin" %in% names(df)) {
    vals <- suppressWarnings(as.numeric(df$semantica_factor_margin))
    content_alignment_margin <- stats::setNames(vals, item_ids)
  }
  eligible.items <- compute_eligible_items(
    list.items, cosine_sim_matrix, factors, i.per.f, cohesion_retention, 0.15,
    within_similarity_target_eff, within_similarity_band,
    semantic_objective_mode = semantic_objective_mode,
    content_alignment_margin = content_alignment_margin
  )
  if (!is.null(.theory_run)) {
    .theory_run$native_admitted <- unlist(eligible.items, use.names = FALSE)
    .theory_run$retention_basis <- attr(eligible.items, "selection_basis", exact = TRUE)
  }
  facet_pool_feasibility <- .semantica_facet_pool_feasibility(
    eligible_items = eligible.items,
    item_facet_lookup = item.facet.lookup,
    facets_by_factor = facets.by.factor,
    i_per_f = i.per.f,
    mode = facet_constraint_mode,
    min_per_facet = facet_min_per_facet,
    max_imbalance = facet_max_imbalance
  )
  if (!isTRUE(facet_pool_feasibility$feasible)) {
    detail <- paste(facet_pool_feasibility$reasons, collapse = "; ")
    cond <- structure(
      list(
        message = paste0(
          "Facet blueprint infeasible before ACO under facet_constraint_mode='",
          facet_constraint_mode, "'. ", detail,
          ". Generate/recover facet-specific candidates or relax the facet constraint explicitly."
        ),
        call = NULL,
        facet_constraint_mode = facet_constraint_mode,
        feasibility = facet_pool_feasibility, content_requirement = content_requirement
      ),
      class = c(
        if (content_requirement == "declared_supported") "semantica_error_content_requirement_infeasible",
        "semantica_error_facet_constraint_infeasible",
        "semantica_error_preaco_infeasible",
        "error",
        "condition"
      )
    )
    stop(cond)
  }
  semantic_reference <- NULL
  if (semantic_gap_reference != "candidate" || semantic_cohesion_guard != "two_sided") {
    if (length(factors) < 2L || !identical(semantic_objective_mode, "relative_conservative"))
      stop("Independent semantic policies require at least two domains and relative_conservative scoring.")
  }
  if (semantic_gap_reference != "candidate") {
    if (!identical(semantic_objective_mode, "relative_conservative"))
      stop("The admitted-pool semantic policy requires semantic_objective_mode='relative_conservative'.")
    semantic_reference <- .semantica_semantic_reference(cosine_sim_matrix,
      item.factor.lookup, factors, unlist(eligible.items, use.names = FALSE),
      comparison = if (semantic_gap_reference == "admitted_pool_fixed_comparison") "fixed" else "candidate")
  }
  item_heuristics <- compute_item_heuristics(
    eligible.items, cosine_sim_matrix, factors,
    within_similarity_target_eff, within_similarity_band,
    semantic_objective_mode = semantic_objective_mode,
    content_alignment_margin = content_alignment_margin
  )
  reference_context <- .semantica_reference_context(reference_evidence, item.factor.lookup,
    factors, i.per.f, list(item.facet.lookup = item.facet.lookup, facets.by.factor = facets.by.factor,
      facet_constraint_mode = facet_constraint_mode, facet_min_per_facet = facet_min_per_facet,
      facet_max_imbalance = facet_max_imbalance, duplicate_cluster_id = duplicate_cluster_id))
  reference_state <- if (!is.null(reference_context)) list2env(list(entries = list(),
    seen = new.env(hash = TRUE, parent = emptyenv()), observed = 0L, truncated = FALSE, changed = FALSE)) else NULL
  reference_selection <- NULL
  joint_selection <- function(probs = NULL) .semantica_joint_pool_selection(
    eligible.items, i.per.f, duplicate_cluster_id, item.facet.lookup,
    facets.by.factor, facet_constraint_mode, facet_min_per_facet,
    facet_max_imbalance, probs)
  joint_feasibility <- joint_selection()
  if (!is.null(.theory_run)) {
    .theory_run$joint_feasibility <- joint_feasibility
    .theory_run$constraints <- list(factor_assignment = item.factor.lookup,
      item_facet_lookup = item.facet.lookup, facets_by_factor = facets.by.factor, i_per_f = i.per.f,
      mode = facet_constraint_mode, min_per_facet = facet_min_per_facet,
      max_imbalance = facet_max_imbalance, duplicate_cluster_id = duplicate_cluster_id)
  }
  if (!isTRUE(joint_feasibility$feasible)) {
    stop(structure(list(message = paste(
      "Joint domain/facet quotas and global duplicate constraints are infeasible before ACO.",
      "Recover independent candidates or explicitly revise the blueprint."), call = NULL,
      feasibility = joint_feasibility, available = lengths(eligible.items), required = i.per.f,
      content_requirement = content_requirement),
      class = c("semantica_error_joint_constraint_infeasible",
        if (content_requirement == "declared_supported") "semantica_error_content_requirement_infeasible",
        "semantica_error_preaco_infeasible", "error", "condition")))
  }
  if (inherits(duplicate_cluster_id, "semantica_pair_constraints"))
    duplicate_feasibility$status <- "feasible_joint_pair_constraints"
  sampling_constraint_repairs <- 0L
  draw_solution <- function() {
    selected <- used <- character(0L)
    masses <- numeric(0L)
    for (f in factors) {
      ids <- eligible.items[[f]]
      eta <- item_heuristics[[f]][ids]
      if (length(eta) != length(ids)) eta <- rep(1, length(ids))
      probs <- pmax(pheromone[ids, "selected"] * eta^heuristic_beta, 1e-9)
      names(probs) <- ids
      masses <- c(masses, probs)
      picked <- .semantica_sample_factor_items_feasible(ids, i.per.f[[f]], probs,
        duplicate_cluster_id, used, item.facet.lookup, facets.by.factor[[f]],
        facet_constraint_mode, facet_min_per_facet, facet_max_imbalance)
      selected <- c(selected, picked$items); used <- picked$used_clusters
    }
    valid <- .semantica_facet_constraint_diagnostics(selected, item.factor.lookup[selected],
      item.facet.lookup, facets.by.factor, i.per.f, facet_constraint_mode,
      facet_min_per_facet, facet_max_imbalance, duplicate_cluster_id)
    if (!isTRUE(valid$passed)) {
      sampling_constraint_repairs <<- sampling_constraint_repairs + 1L
      selected <- joint_selection(masses)$items
    }
    vector <- stats::setNames(as.integer(item.vector %in% selected), item.vector)
    .semantica_trace_candidates("constructed", list(vector))
    vector
  }
  if (verbose) {
    retention_basis <- attr(eligible.items, "selection_basis") %||% "unknown"
    cat(sprintf("  Candidate retention: %.1f%% semantic pool retained before minimum-pool safeguard (%s)\n",
                100 * cohesion_retention, retention_basis))
    cat(sprintf("  Automatic within-target method: %s (%s)\n",
                attr(within_similarity_target_eff, "method") %||% within_target_method,
                if (identical(semantic_objective_mode, "relative_conservative") && length(factors) > 1L) {
                  "cohesion guard; not primary multidimensional quality"
                } else "active target-centered objective"))
    for (f in factors) {
      cat(sprintf(
        "  %-28s: %d generated -> %d after quality guards -> %d semantic-eligible -> %d selected target\n",
        f, generated_counts[[f]], guarded_counts[[f]],
        length(eligible.items[[f]]), i.per.f[[f]]
      ))
    }
  }
  candidate_counts <- data.frame(
    factor = factors,
    generated = as.integer(generated_counts[factors]),
    after_quality_guards = as.integer(guarded_counts[factors]),
    eligible = vapply(eligible.items[factors], length, integer(1L)),
    selected_target = as.integer(i.per.f[factors]),
    stringsAsFactors = FALSE
  )
  safe_ratio <- function(num, den) {
    out <- rep(NA_real_, length(num))
    ok <- is.finite(num) & is.finite(den) & den > 0
    out[ok] <- num[ok] / den[ok]
    out
  }
  candidate_counts$guard_retention <- safe_ratio(
    candidate_counts$after_quality_guards, candidate_counts$generated
  )
  candidate_counts$semantic_retention_after_guard <- safe_ratio(
    candidate_counts$eligible, candidate_counts$after_quality_guards
  )
  candidate_counts$selection_pressure_after_guard <- safe_ratio(
    candidate_counts$selected_target, candidate_counts$after_quality_guards
  )
  candidate_counts$selection_pressure_eligible <- safe_ratio(
    candidate_counts$selected_target, candidate_counts$eligible
  )
  guard_audit$pressure <- candidate_counts
  guard_audit$pressure_note <- paste(
    "Guard-retention and selection-pressure ratios are descriptive capacity diagnostics only;",
    "they do not alter ACO weights, semantic scores, or validity conclusions."
  )

  # Decompose decisions already made by the robust content guard. This table is
  # provenance only and does not introduce an additional exclusion criterion.
  flag_col <- function(name) {
    if (!name %in% names(df)) return(rep(FALSE, length(item_ids)))
    x <- df[[name]]
    !is.na(x) & as.logical(x)
  }
  robust_factor_conflict_all <- flag_col("semantica_factor_clear_mismatch") &
    flag_col("semantica_factor_clear_mismatch_centered")
  robust_forbidden_conflict_all <- flag_col("semantica_exclusion_conflict") &
    flag_col("semantica_exclusion_conflict_centered")
  robust_any_conflict_all <- robust_factor_conflict_all | robust_forbidden_conflict_all
  raw_any_conflict_all <- flag_col("semantica_factor_clear_mismatch") |
    flag_col("semantica_exclusion_conflict")
  retained_by_sensitivity_all <- raw_any_conflict_all & !robust_any_conflict_all
  reason_table <- data.frame(
    item_id = item_ids, factor = item_types,
    robust_factor_mismatch = robust_factor_conflict_all,
    robust_forbidden_conflict = robust_forbidden_conflict_all,
    robust_both = robust_factor_conflict_all & robust_forbidden_conflict_all,
    raw_conflict_retained_by_sensitivity = retained_by_sensitivity_all,
    stringsAsFactors = FALSE
  )
  guard_audit$content_exclusion_reasons <- reason_table[
    robust_any_conflict_all | retained_by_sensitivity_all, , drop = FALSE
  ]
  guard_audit$content_exclusion_reason_note <- paste(
    "Reason counts decompose the already-applied robust content guard into",
    "factor-definition mismatch and analyst-specified forbidden-concept conflict;",
    "overlap is reported explicitly and is not double-counted in total exclusions."
  )

  # Pool-health context distinguishes a constrained candidate pool from an
  # optimizer failure. These labels describe operational selection capacity;
  # they are not construct-validity judgments and use no model-specific cutoff.
  pool_health <- do.call(rbind, lapply(factors, function(f) {
    ii <- which(as.character(df[[type_col]]) == f)
    f_status <- if ("semantica_factor_alignment_status" %in% names(df)) {
      as.character(df$semantica_factor_alignment_status[ii])
    } else rep(NA_character_, length(ii))
    facet_status <- if ("semantica_facet_alignment_status" %in% names(df)) {
      as.character(df$semantica_facet_alignment_status[ii])
    } else rep(NA_character_, length(ii))
    dup_row <- duplicate_feasibility[duplicate_feasibility$factor == f, , drop = FALSE]
    alignment_available <- any(!is.na(f_status) & nzchar(f_status))
    facet_alignment_available <- any(!is.na(facet_status) & nzchar(facet_status))
    aligned_n <- if (alignment_available) sum(f_status == "aligned", na.rm = TRUE) else NA_integer_
    ambiguous_n <- if (alignment_available) sum(f_status == "ambiguous", na.rm = TRUE) else NA_integer_
    unresolved_n <- if (alignment_available) sum(f_status == "alignment_unresolved", na.rm = TRUE) else NA_integer_
    mismatch_n <- if (alignment_available) sum(f_status == "clear_mismatch", na.rm = TRUE) else NA_integer_
    facet_ambiguous_n <- if (facet_alignment_available) sum(facet_status == "ambiguous", na.rm = TRUE) else NA_integer_
    facet_mismatch_n <- if (facet_alignment_available) sum(facet_status == "clear_mismatch", na.rm = TRUE) else NA_integer_
    guard_sensitivity <- if ("semantica_content_guard_sensitivity" %in% names(df)) {
      as.character(df$semantica_content_guard_sensitivity[ii])
    } else rep(NA_character_, length(ii))
    raw_exclusion_retained_n <- sum(
      guard_sensitivity == "raw_exclusion_not_robust_to_centering_retained", na.rm = TRUE
    )
    robust_exclusion_n <- sum(
      guard_sensitivity == "raw_exclusion_confirmed_by_centering", na.rm = TRUE
    )
    f_reason <- reason_table[ii, , drop = FALSE]
    robust_factor_n <- sum(f_reason$robust_factor_mismatch, na.rm = TRUE)
    robust_forbidden_n <- sum(f_reason$robust_forbidden_conflict, na.rm = TRUE)
    robust_both_n <- sum(f_reason$robust_both, na.rm = TRUE)
    requested <- as.integer(i.per.f[[f]])
    dup_feasible <- if (nrow(dup_row)) isTRUE(dup_row$feasible[[1L]]) else TRUE
    status <- if (!dup_feasible) {
      "duplicate_constraint_infeasible"
    } else if (guarded_counts[[f]] < requested || length(eligible.items[[f]]) < requested) {
      "content_constrained"
    } else if (!alignment_available) {
      "alignment_diagnostic_unavailable"
    } else if (is.finite(unresolved_n) && unresolved_n > 0L) {
      "adequate_capacity_with_unresolved_alignment"
    } else if (identical(preaco_relaxation_level[[f]], "wording_forbidden_relaxed") &&
               robust_forbidden_n > 0L) {
      "adequate_capacity_with_relaxed_forbidden_conflicts"
    } else if (mismatch_n > 0L || robust_exclusion_n > 0L ||
               (facet_alignment_available && facet_mismatch_n > 0L)) {
      "content_mixed"
    } else if (ambiguous_n > 0L ||
               (facet_alignment_available && facet_ambiguous_n > 0L)) {
      "adequate_capacity_with_ambiguity"
    } else {
      "adequate_capacity"
    }
    data.frame(
      factor = f,
      generated = as.integer(generated_counts[[f]]),
      after_quality_guards = as.integer(guarded_counts[[f]]),
      cohesion_eligible = length(eligible.items[[f]]),
      selected_target = requested,
      factor_aligned = aligned_n,
      factor_ambiguous = ambiguous_n,
      factor_alignment_unresolved = unresolved_n,
      factor_clear_mismatch = mismatch_n,
      raw_exclusion_retained_by_sensitivity = raw_exclusion_retained_n,
      robust_content_exclusions = robust_exclusion_n,
      robust_factor_mismatch_exclusions = robust_factor_n,
      robust_forbidden_conflict_exclusions = robust_forbidden_n,
      robust_both_exclusions = robust_both_n,
      alignment_preprocessing_disagreement_rate = if (length(ii)) raw_exclusion_retained_n / length(ii) else NA_real_,
      robust_content_exclusion_rate = if (length(ii)) robust_exclusion_n / length(ii) else NA_real_,
      within_similarity_target = as.numeric(within_similarity_target_eff[[f]]),
      within_target_source = as.character((attr(within_similarity_target_eff, "source") %||% setNames(rep(NA_character_, length(factors)), factors))[[f]]),
      facet_ambiguous = facet_ambiguous_n,
      facet_clear_mismatch = facet_mismatch_n,
      duplicate_independent_units = if (nrow(dup_row)) dup_row$independent_duplicate_units[[1L]] else length(list.items[[f]]),
      duplicate_constraint_feasible = dup_feasible,
      guard_retention = if (generated_counts[[f]] > 0L) guarded_counts[[f]] / generated_counts[[f]] else NA_real_,
      selection_pressure_after_guard = if (guarded_counts[[f]] > 0L) requested / guarded_counts[[f]] else NA_real_,
      selection_pressure_eligible = if (length(eligible.items[[f]]) > 0L) requested / length(eligible.items[[f]]) else NA_real_,
      operational_status = status,
      stringsAsFactors = FALSE
    )
  }))
  rownames(pool_health) <- NULL
  if (verbose) {
    cat("  Pool health (operational, not validity):\n")
    for (rr in seq_len(nrow(pool_health))) {
      z <- pool_health[rr, , drop = FALSE]
      cat(sprintf(
        "    %-26s: %s | aligned %d, ambiguous %d, unresolved %d, mismatch %d | independent duplicate units %d/%d required\n",
        z$factor, z$operational_status, z$factor_aligned, z$factor_ambiguous,
        z$factor_alignment_unresolved, z$factor_clear_mismatch, z$duplicate_independent_units, z$selected_target
      ))
      cat(sprintf(
        "      guard retention %.1f%% | select %.1f%% of post-guard pool (%.1f%% of semantic-eligible pool)\n",
        100 * z$guard_retention,
        100 * z$selection_pressure_after_guard,
        100 * z$selection_pressure_eligible
      ))
      if (z$raw_exclusion_retained_by_sensitivity > 0L || z$robust_content_exclusions > 0L) {
        cat(sprintf(
          paste0(
            "      alignment sensitivity: %d raw exclusion(s) retained after preprocessing disagreement; ",
            "%d robust exclusion(s) confirmed [factor mismatch=%d, forbidden conflict=%d, both=%d]\n"
          ),
          z$raw_exclusion_retained_by_sensitivity, z$robust_content_exclusions,
          z$robust_factor_mismatch_exclusions, z$robust_forbidden_conflict_exclusions,
          z$robust_both_exclusions
        ))
      }
      cat(sprintf(
        "      representation: preprocessing disagreement %.1f%% | robust exclusion %.1f%% | within target %.3f (%s)\n",
        100 * z$alignment_preprocessing_disagreement_rate,
        100 * z$robust_content_exclusion_rate,
        z$within_similarity_target, z$within_target_source
      ))
    }
  }
  preaco_feasibility_gate <- .semantica_preaco_pool_gate(
    cosine_sim_matrix = cosine_sim_matrix,
    df = if (is.null(content_review)) df else df[item_ids %in% review_admitted_ids, , drop = FALSE],
    i.per.f = i.per.f,
    min_slack = preaco_min_slack,
    cohesion_retention = cohesion_retention,
    within_similarity_target = within_similarity_target_eff,
    within_similarity_band = within_similarity_band,
    semantic_objective_mode = semantic_objective_mode,
    redundancy_threshold = redundancy_threshold,
    dup_threshold = dup_threshold,
    content_alignment_mode = content_alignment_mode,
    polarity_action = polarity_action,
    relaxation_level = preaco_relaxation_level, redundancy = redundancy
  )
  if (!isTRUE(preaco_feasibility_gate$feasible)) {
    bad <- preaco_feasibility_gate$table[!preaco_feasibility_gate$table$feasible, , drop = FALSE]
    detail <- paste(vapply(seq_len(nrow(bad)), function(i) {
      sprintf(
        "%s: eligible=%d, selected=%d, required_with_slack=%d, independent_duplicate_units=%d, alignment_unresolved=%d",
        bad$factor[[i]], bad$eligible_n[[i]], bad$selected_n[[i]],
        bad$required_with_slack[[i]], bad$independent_duplicate_units[[i]],
        bad$alignment_unresolved_n[[i]] %||% 0L
      )
    }, character(1L)), collapse = "; ")
    gate_message <- paste0(
      "Pre-ACO candidate-pool feasibility invariant failed (",
      preaco_feasibility_gate$invariant, "). ", detail,
      ". Generate additional candidates for the weak factor(s) before ACO; ",
      "do not silently broaden validity guards or rely on final repair."
    )
    if (content_requirement == "declared_supported") stop(structure(list(
      message = gate_message, call = NULL, content_requirement = content_requirement,
      feasibility = preaco_feasibility_gate), class = c("semantica_error_content_requirement_infeasible",
        "semantica_error_preaco_infeasible", "error", "condition")))
    if (identical(preaco_feasibility_action, "stop")) {
      stop(gate_message, call. = FALSE)
    }
    warning(gate_message, call. = FALSE)
  }
  esem_search_feasibility <- .semantica_assess_esem_search_feasibility(
    cosine_sim_matrix = cosine_sim_matrix,
    factor_assignment = item.factor.lookup,
    factors = factors,
    i.per.f = i.per.f,
    pool_health = pool_health,
    duplicate_feasibility = duplicate_feasibility,
    run_esem_during_search = run_esem_during_search
  )
  if (verbose && run_esem_during_search && !identical(esem_search_feasibility$risk, "low")) {
    cat(sprintf(
      "  ESEM feasibility preflight: %s risk (%s)\n",
      esem_search_feasibility$risk,
      paste(esem_search_feasibility$reasons, collapse = "; ")
    ))
  }
  repair_infeasible_factors <- character(0L)
  repair_infeasible_reasons <- character(0L)
  if (is.data.frame(pool_health) && nrow(pool_health) > 0L) {
    no_slack <- pool_health$selection_pressure_eligible >= 1
    no_slack[is.na(no_slack)] <- FALSE
    if (any(no_slack)) {
      repair_infeasible_factors <- c(repair_infeasible_factors, pool_health$factor[no_slack])
      repair_infeasible_reasons <- c(repair_infeasible_reasons, sprintf(
        "no semantic-eligible replacement slack for factor(s): %s",
        paste(pool_health$factor[no_slack], collapse = ", ")
      ))
    }
    dup_bad <- !pool_health$duplicate_constraint_feasible
    dup_bad[is.na(dup_bad)] <- FALSE
    if (any(dup_bad)) {
      repair_infeasible_factors <- c(repair_infeasible_factors, pool_health$factor[dup_bad])
      repair_infeasible_reasons <- c(repair_infeasible_reasons, sprintf(
        "duplicate constraint infeasible for factor(s): %s",
        paste(pool_health$factor[dup_bad], collapse = ", ")
      ))
    }
  }
  repair_infeasible_factors <- unique(repair_infeasible_factors)

  solution_cache <- new.env(hash = TRUE, parent = emptyenv())
  attr(solution_cache, "policy_id") <- .semantica_object_md5(list(
    objective = .semantica_decision_policy()$objective_schema_version,
    pool = .semantica_object_md5(cosine_sim_matrix), reference = semantic_reference,
    admission = list(items = item.vector, eligible = eligible.items, clusters = duplicate_cluster_id),
    content_review = content_review,
    settings = mget(c("semantic_objective_mode", "within_similarity_target_eff",
      "semantic_gap_reference", "semantic_cohesion_guard",
      "within_similarity_band", "redundancy_threshold", "dup_threshold",
      "expected_factor_relations", "nomological_weight", "facet_coverage_weight",
      "pfa_mode", "pfa_weight", "pfa_failure_policy", "pfa_extraction", "pfa_rotation",
      "pfa_min_loading", "pfa_min_margin", "pfa_max_abs_loading", "esem_bounds",
      "rotation", "rotation_args", "data_type", "esem_sample_size",
      "semantic_esem_score_mode", "htmt_objective_role"), envir = environment())))
  solution_history_env <- if (history_mode != "none") {
    e <- new.env(hash = FALSE, parent = emptyenv())
    e$n <- 0L
    e$history <- list()
    e
  } else NULL
  if (!is.null(reference_context)) attr(solution_cache, "policy_id") <- .semantica_object_md5(
    list(attr(solution_cache, "policy_id"), reference_context$id))
  if (!is.null(.content_policy)) attr(solution_cache, "policy_id") <- .semantica_object_md5(
    list(attr(solution_cache, "policy_id"), .content_policy$id))
  pheromone <- matrix(1.0, nrow = n_items, ncol = 2L, dimnames = list(item.vector, c("not_selected", "selected")))

  heuristic_cutoffs <- compute_heuristic_cutoffs(n_factors, i.per.f, esem_sample_size)
  calibration_rng_state <- dots$calibration_rng_state %||% NULL
  calibration_rng_restore <- NULL
  if (!is.null(calibration_rng_state)) {
    if (!is.integer(calibration_rng_state) || length(calibration_rng_state) != 7L ||
        anyNA(calibration_rng_state) || calibration_rng_state[1L] %% 100L != 7L)
      stop("'calibration_rng_state' must be a seven-integer L'Ecuyer-CMRG RNG state.")
    calibration_rng_restore <- list(kind = RNGkind(), state = get(".Random.seed", .GlobalEnv))
    on.exit(if (!is.null(calibration_rng_restore)) {
      do.call(RNGkind, as.list(calibration_rng_restore$kind))
      assign(".Random.seed", calibration_rng_restore$state, .GlobalEnv)
    }, add = TRUE)
    RNGkind("L'Ecuyer-CMRG")
    assign(".Random.seed", calibration_rng_state, .GlobalEnv)
  }
  dfi_enabled <- !identical(dfi_mode, "heuristic_semantic") && !continuous_scoring
  shared_search_calibration <- !is.null(search_calibration)
  dfi_bootstrap_requested <- run_esem_during_search && dfi_enabled && !shared_search_calibration
  if (verbose) {
    phase1_label <- if (!is.null(.content_policy)) {
      "CONTENT-FIRST INITIALIZATION"
    } else if (shared_search_calibration) {
      "SHARED DFI SEARCH CALIBRATION (REUSED)"
    } else if (dfi_bootstrap_requested) {
      "DFI CUTOFFS (ESEM-FITTED, TWO-PASS)"
    } else if (run_esem_during_search) {
      "SEMANTIC WARM-UP (DFI DISABLED; ESEM SEARCH ENABLED)"
    } else {
      "SEMANTIC-ONLY WARM-UP (ESEM DISABLED DURING SEARCH)"
    }
    cat(sprintf("\nPHASE 1 -- %s\nInitialization passes: %d (requested warm-up %d) | Rotation: %s\n",
      phase1_label, max(1L, as.integer(dfi_warmup_iters)), dfi_warmup_iters, rotation))
  }

  model_info_warmup <- list(esem_bounds = esem_bounds,
    model_type = model_type, n_obs = esem_sample_size,
    estimator = switch(data_type, "categorical" = "WLSMV", "nonnormal" = "MLR", "ML"),
    data_type = data_type, esem_weight = esem_weight, dfi_mode = dfi_mode,
    active_cutoffs = heuristic_cutoffs, cutoff_source = "Heuristic (warm-up)",
    redundancy_threshold = redundancy_threshold, dup_threshold = dup_threshold,
    htmt_threshold = htmt_threshold, htmt_objective_role = htmt_objective_role, within_similarity_target = within_similarity_target_eff,
    within_similarity_band = within_similarity_band,
    semantic_objective_mode = semantic_objective_mode,
    semantic_reference = semantic_reference,
    semantic_reference_policy = semantic_reference_policy,
    semantic_gap_reference = semantic_gap_reference,
    semantic_cohesion_guard = semantic_cohesion_guard,
    semantic_policy = semantic_policy, fit_cache = fit_cache,
    within_target_method = attr(within_similarity_target_eff, "method") %||% within_target_method,
    within_target_source = attr(within_similarity_target_eff, "source"),
    expected_factor_relations = expected_factor_relations,
    nomological_weight = nomological_weight, content_alignment_mode = content_alignment_mode,
    polarity_action = polarity_action,
    preaco_relaxation_level = preaco_relaxation_level,
    facet_coverage_weight = facet_coverage_weight,
    facet_constraint_mode = facet_constraint_mode,
    facet_min_per_facet = facet_min_per_facet,
    facet_max_imbalance = facet_max_imbalance,
    psychometric_guard_weight = psychometric_guard_weight,
    psychometric_guard_action = psychometric_guard_action,
    psychometric_guard_min_ave = psychometric_guard_min_ave,
    psychometric_guard_min_loading = psychometric_guard_min_loading,
    psychometric_guard_min_primary_ge_50 = psychometric_guard_min_primary_ge_50,
    psychometric_guard_min_simple_structure = psychometric_guard_min_simple_structure,
    psychometric_guard_min_dominance = psychometric_guard_min_dominance,
    psychometric_guard_max_cross_loading = psychometric_guard_max_cross_loading,
    psychometric_guard_include_htmt = psychometric_guard_include_htmt,
    psychometric_guard_ave_warning_action = psychometric_guard_ave_warning_action,
    pfa_mode = pfa_mode, pfa_weight = pfa_weight,
    pfa_failure_policy = pfa_failure_policy,
    run_pfa_during_search = run_pfa_during_search, pfa_every = pfa_every,
    pfa_extraction = pfa_extraction,
    pfa_final_extraction = pfa_final_extraction, pfa_rotation = pfa_rotation,
    pfa_min_loading = pfa_min_loading, pfa_min_margin = pfa_min_margin,
    pfa_max_abs_loading = pfa_max_abs_loading,
    semantic_esem_score_mode = semantic_esem_score_mode,
    cohesion_retention = cohesion_retention,
    esem_failure_policy = esem_failure_policy,
    reference_n = reference_n_info,
    semantic_n_sensitivity = semantic_n_sensitivity,
    semantic_n_grid = semantic_n_grid,
    semantic_n_multipliers = semantic_n_multipliers,
    semantic_n_iter_max = semantic_n_iter_max,
    validation_n_diagnostic = validation_n_diagnostic,
    validation_n_reps = validation_n_reps,
    validation_n_grid = validation_n_grid,
    validation_n_max = validation_n_max,
    validation_n_convergence = validation_n_convergence,
    validation_n_max_heywood = validation_n_max_heywood,
    validation_n_min_recovery = validation_n_min_recovery,
    validation_n_max_loading_error = validation_n_max_loading_error,
    validation_n_min_dominance = validation_n_min_dominance,
    validation_n_max_cross_error = validation_n_max_cross_error,
    validation_n_max_factor_cor_error = validation_n_max_factor_cor_error,
    sigmoid_center = sigmoid_center, sigmoid_steepness = sigmoid_steepness,
    rotation = rotation, rotation_args = rotation_args, fast_esem = fast_esem,
    fast_esem_iter_max = fast_esem_iter_max, full_esem_iter_max = full_esem_iter_max,
    max_total_iter = max_total_iter, max_esem_fits = max_esem_fits,
    final_structure_repair = final_structure_repair,
    final_structure_repair_max_swaps = final_structure_repair_max_swaps,
    final_structure_repair_candidates_per_factor = final_structure_repair_candidates_per_factor,
    final_structure_repair_min_delta = final_structure_repair_min_delta,
    history_mode = history_mode
  )
  model_info <- model_info_warmup
  model_info$content_policy <- .content_policy
  model_info$reference_context <- reference_context
  model_info$evaluation_log_dir <- evaluation_log_dir
  model_info$fit_cache <- fit_cache
  content_witness <- .semantica_content_witness(content_review, eligible.items, i.per.f,
    duplicate_cluster_id, item.facet.lookup, facets.by.factor, facet_constraint_mode,
    facet_min_per_facet, facet_max_imbalance)
  witness_vector <- if (length(content_witness$items)) stats::setNames(
    as.integer(item.vector %in% content_witness$items), item.vector) else NULL
  initial_proposal <- .semantica_resolve_initial_proposal(initial_items,
    if (!is.null(witness_vector) && ants == 1L) 0L else ants,
    eligible.items, item.factor.lookup, i.per.f, duplicate_cluster_id,
    item.facet.lookup, facets.by.factor, facet_constraint_mode, facet_min_per_facet,
    facet_max_imbalance)
  if (!is.null(.scoring_audit)) {
    audit_context <- .semantica_archive_context(environment(), overrides = list(
      active_cutoffs = heuristic_cutoffs, model_info = model_info,
      requested_esem_search = esem_search_requested))
    audit_context$list.items <- list.items
    return(.semantica_run_solution_audit(audit_context, .scoring_audit))
  }
  reference_solver <- "aco"
  if (!is.null(reference_search)) {
    choices <- .semantica_reference_exact_choices(eligible.items, reference_context$constraints, i.per.f,
      if (reference_search$solver %in% c("auto", "exact")) reference_search$max_forms else 1L)
    reference_solver <- reference_search$solver
    if (reference_solver == "auto")
      reference_solver <- if (choices$status == "cap_exceeded") "aco" else "exact"
    if (reference_solver == "exact" && choices$status == "cap_exceeded")
      stop(structure(list(message = "Exact reference search exceeds the registered form cap.",
        call = NULL, stage = "reference_search", upper_bound = choices$upper_bound,
        cap = reference_search$max_forms, status = "budget_exhausted"),
        class = c("semantica_error_reference_budget", "error", "condition")))
    if (reference_solver == "aco") reference_state$assessment <- list(solver = "aco",
      upper_bound = choices$upper_bound, assessment_complete = FALSE) else {
      witness <- if (reference_solver == "deterministic") joint_feasibility$items
      .semantica_reference_enumerate(reference_state, reference_context, choices, elite_k,
        witness, cache = fit_cache)
      if (!length(reference_state$entries)) .semantica_reference_result(reference_context, reference_state)
    }
  }
  warmup_best_obj <- -Inf; warmup_best_vector <- NULL

  warmup_candidates <- list()
  warmup_steps <- if (reference_solver == "aco") max(1L, as.integer(dfi_warmup_iters)) else 0L
  warmup_telemetry <- vector("list", warmup_steps)
  for (wu_iter in seq_len(warmup_steps)) {
    wu_solutions <- lapply(seq_len(ants), function(a) draw_solution())
    .semantica_reference_observe(reference_state, reference_context, wu_solutions, elite_k)
    wu_evaluations <- lapply(wu_solutions, function(v) tryCatch(
      list(score = fit.function.v2(
        v, run_esem_now = FALSE, effective_esem_weight = 0,
        run_pfa_now = run_pfa_during_search && (wu_iter %% pfa_every == 0L),
        solution_cache = solution_cache,
        solution_history_env = if (history_mode == "full") solution_history_env else NULL
      ), error = NA_character_),
      error = function(e) list(score = NA_real_, error = conditionMessage(e))
    ))
    wu_objs_raw <- vapply(wu_evaluations, function(x) {
      value <- suppressWarnings(as.numeric(x$score %||% NA_real_))
      if (length(value) == 1L) value else NA_real_
    }, numeric(1L))
    if (!is.null(.theory_run)) .tg_record_proposals(.theory_run, "warmup", wu_iter,
      wu_solutions, wu_objs_raw)
    if (!is.null(getOption("SEMANTICA.candidate_trace_dir")))
      for (i in seq_along(wu_solutions)) .semantica_trace_candidates("proposal_scored",
      wu_solutions[i], list(phase = "warmup", iteration = wu_iter, score = wu_objs_raw[i]))
    warmup_telemetry[[wu_iter]] <- data.frame(
      iteration = wu_iter,
      proposals = length(wu_solutions),
      finite_scores = sum(is.finite(wu_objs_raw)),
      negative_infinite_scores = sum(is.infinite(wu_objs_raw) & wu_objs_raw < 0),
      evaluation_errors = sum(!is.na(vapply(wu_evaluations, `[[`, character(1L), "error"))),
      stringsAsFactors = FALSE
    )
    wu_objs <- wu_objs_raw
    wu_objs[is.na(wu_objs)] <- -1e6
    # Bootstrap candidates are ranked on the same semantic component even when
    # warm-up PFA is evaluated only at its configured cadence. This avoids
    # comparing mixed semantic-only and PFA-guided objective scales.
    wu_sem_scores <- vapply(wu_solutions, function(v) {
      entry <- cache_get(solution_cache, make_solution_key(v)) %||% list()
      score <- if (is.null(.content_policy)) entry$sem_score else entry$search_score
      score <- suppressWarnings(as.numeric(score %||% NA_real_))
      if (length(score) == 1L && is.finite(score)) score else -Inf
    }, numeric(1L))
    warmup_candidates <- .semantica_update_warmup_candidates(
      warmup_candidates, wu_solutions, wu_sem_scores, keep = dfi_bootstrap_candidates
    )
    best_wu_idx <- which.max(wu_objs)
    if (wu_objs[best_wu_idx] > warmup_best_obj) { warmup_best_obj <- wu_objs[best_wu_idx]; warmup_best_vector <- wu_solutions[[best_wu_idx]] }
    if (!is.null(reference_context)) {
      pheromone <- .semantica_reference_pheromone(pheromone, reference_state$entries, .30)
    } else {
    pheromone <- pheromone * (1 - 0.30)
    top_k_wu <- max(1L, floor(ants * 0.20))
    for (k in order(wu_objs, decreasing = TRUE)[seq_len(top_k_wu)]) {
      v <- wu_solutions[[k]]
      idx <- cbind(seq_along(v), ifelse(v == 1L, 2L, 1L))
      pheromone[idx] <- pheromone[idx] + 1.0
    }
    pheromone[] <- pmax(pmin(pheromone, 50.0), 0.01)
    }
    if (verbose) cat(sprintf("  Initialization %2d/%2d | best %s: %.4f\n",
      wu_iter, max(1L, as.integer(dfi_warmup_iters)),
      if (is.null(.content_policy)) "semantic objective" else "content-first utility", warmup_best_obj))
  }
  warmup_telemetry <- if (warmup_steps > 0L) do.call(rbind, warmup_telemetry) else data.frame()
  warmup_all_infeasible <- nrow(warmup_telemetry) > 0L &&
    all(warmup_telemetry$finite_scores == 0L)
  if (isTRUE(warmup_all_infeasible) && verbose) {
    message(
      "[WARM-UP] Every proposal was infeasible or errored. Inspect warmup_telemetry ",
      "and the facet/duplicate pool diagnostics before interpreting DFI calibration."
    )
  }

  bootstrap_params <- NULL
  pfa_dfi_params <- NULL
  dfi_population_params <- NULL
  dfi_loading_source <- if (dfi_bootstrap_requested) {
    "prior-based"
  } else {
    "not-used"
  }
  if (shared_search_calibration && !identical(search_calibration$esem_bounds %||% "none", esem_bounds))
    stop("Shared search calibration uses a different ESEM bounds policy.", call. = FALSE)
  if (shared_search_calibration && !identical(
      search_calibration$semantic_esem_score_mode %||% "current", semantic_esem_score_mode))
    stop("Shared search calibration uses a different ESEM utility policy.", call. = FALSE)
  if (shared_search_calibration) {
    dfi_loading_source <- search_calibration$dfi_loading_source %||% dfi_loading_source
  }
  warmup_esem_items <- NULL
  warmup_esem_fa <- NULL
  bootstrap_esem_attempts <- 0L
  bootstrap_esem_records <- list()
  if (dfi_bootstrap_requested && length(warmup_candidates)) {
    for (candidate in warmup_candidates) {
      bootstrap_esem_attempts <- bootstrap_esem_attempts + 1L
      wu_items <- item.vector[candidate$vector == 1L]
      wu_fa <- item.factor.lookup[wu_items]
      if (verbose) cat(sprintf(
        "\n  Step 1B -- bootstrap ESEM candidate %d/%d on %d items\n",
        bootstrap_esem_attempts, length(warmup_candidates), length(wu_items)
      ))
      bootstrap_rng_state <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
      bootstrap_rng_kind <- RNGkind()
      bootstrap_run <- extract_fitted_dfi_params_esem(
        wu_items, wu_fa, factors, cosine_sim_matrix, esem_sample_size,
        model_info_warmup$estimator, rotation, rotation_args, 0.97, 0.90, verbose,
        iter_max = model_info_warmup$full_esem_iter_max, return_diagnostics = TRUE, bounds = esem_bounds
      )
      candidate_params <- bootstrap_run$parameters
      bootstrap_esem_records[[bootstrap_esem_attempts]] <- list(
        candidate = bootstrap_esem_attempts, items = wu_items,
        rng_kind = bootstrap_rng_kind, rng_state = bootstrap_rng_state,
        accepted = !is.null(candidate_params), failure_reason = bootstrap_run$failure_reason,
        solver = bootstrap_run$solver)
      # Calibration telemetry retains solver metadata, not a second fitted model.
      bootstrap_esem_records[[bootstrap_esem_attempts]]$solver$fit <- NULL
      if (!is.null(candidate_params)) {
        bootstrap_params <- candidate_params
        warmup_esem_items <- wu_items
        warmup_esem_fa <- wu_fa
        warmup_best_vector <- candidate$vector
        dfi_population_params <- bootstrap_params
        dfi_loading_source <- "ESEM-fitted"
        break
      }
    }
    if (is.null(bootstrap_params)) {
      # PFA fallback uses the strongest semantic warm-up candidate only after
      # the bounded set of distinct ESEM bootstrap candidates has failed.
      candidate <- warmup_candidates[[1L]]
      wu_items <- item.vector[candidate$vector == 1L]
      wu_fa <- item.factor.lookup[wu_items]
      warmup_esem_items <- wu_items
      warmup_esem_fa <- wu_fa
      pfa_warmup <- tryCatch(
        compute_pfa_diagnostics(
          extract_similarity_submatrix(cosine_sim_matrix, wu_items),
          wu_fa, factors,
          extraction = pfa_extraction,
          rotation = pfa_rotation,
          min_loading = pfa_min_loading,
          min_margin = pfa_min_margin,
          max_abs_loading = pfa_max_abs_loading
        ),
        error = function(e) NULL
      )
      pfa_dfi_params <- pfa_diagnostics_to_dfi_params(
        pfa_warmup, wu_fa, factors,
        min_loading = 0.35, max_loading = 0.95, max_fcor = 0.90
      )
      if (!is.null(pfa_dfi_params)) {
        dfi_population_params <- pfa_dfi_params
        dfi_loading_source <- "PFA-informed"
        if (verbose) message("  [DFI] All bootstrap ESEM candidates failed -- using PFA-informed loadings/factor correlations for fallback diagnostics.")
      } else if (verbose) {
        message("  [DFI] All bootstrap ESEM candidates failed -- PFA fallback unavailable; using prior-based loadings if fallback diagnostics are needed.")
      }
    }
  }

  strict_dfi_cutoffs <- NULL
  semantic_roc_cutoffs <- NULL
  semantic_approx_cutoffs <- NULL
  esem_parametric_cutoffs <- NULL
  dfi_cutoffs <- NULL
  dfi_calibration_cache <- .semantica_new_dfi_cache()
  dfi_n_cores <- function() {
    if (use_parallel && n.cores > 1L) as.integer(n.cores) else 1L
  }
  search_dfi_cl <- NULL
  get_search_dfi_cluster <- function() {
    if (is.null(search_dfi_cl) && dfi_n_cores() > 1L) {
      search_dfi_cl <<- .semantica_make_dfi_cluster(dfi_n_cores())
    }
    search_dfi_cl
  }
  on.exit({
    if (!is.null(search_dfi_cl)) .semantica_stop_cluster(search_dfi_cl)
  }, add = TRUE)

  if (dfi_enabled && !shared_search_calibration && run_esem_during_search && dfi_mode %in% c("auto", "semantic_roc_dfi") && !isTRUE(dfi_auto_skipped_semantic_roc) && !is.null(bootstrap_params$esem_fit)) {
    warmup_syntax <- if (!is.null(bootstrap_params$esem_syntax)) {
      bootstrap_params$esem_syntax
    } else {
      build_esem_syntax_safe(warmup_esem_items, warmup_esem_fa, factors)
    }
    warmup_observed_cor <- bootstrap_params$esem_cor
    warmup_rotation_args <- bootstrap_params$rotation_args %||%
      prepare_esem_rotation_args(rotation, rotation_args, warmup_esem_items, warmup_esem_fa, factors)
    semantic_roc_cutoffs <- compute_semantic_roc_dfi_cutoffs(
      esem_fit = bootstrap_params$esem_fit,
      esem_syntax = warmup_syntax,
      factors = factors,
      items_per_factor = i.per.f,
      observed_cor = warmup_observed_cor,
      factor_assignment = warmup_esem_fa,
      n_obs = esem_sample_size,
      estimator = model_info_warmup$estimator,
      rotation = rotation,
      rotation_args = warmup_rotation_args,
      reps = dfi_esem_reps,
      level = dfi_level,
      criterion = dfi_criterion,
      n_cores = dfi_n_cores(),
      iter_max = min(full_esem_iter_max, 1200L),
      embed_reliability = embed_reliability,
      misspec_strength = dfi_roc_misspec_strength,
      verbose = verbose,
      progress = verbose,
      cache = dfi_calibration_cache,
      cluster = get_search_dfi_cluster,
      adaptive = identical(dfi_esem_strategy, "adaptive"),
      adaptive_min_reps = dfi_adaptive_min_reps,
      adaptive_batch_reps = dfi_adaptive_batch_reps,
      adaptive_tol = dfi_adaptive_tol,
      adaptive_stable_batches = dfi_adaptive_stable_batches, bounds = esem_bounds
    )
  }

  if (
    dfi_enabled && !shared_search_calibration && run_esem_during_search &&
    dfi_mode %in% c("auto", "semantic_roc_dfi", "semantic_approx_dfi") &&
    !isTRUE(dfi_auto_skipped_semantic_approx) &&
    !is.null(bootstrap_params$esem_fit) &&
    (is.null(semantic_roc_cutoffs) || isTRUE(semantic_roc_cutoffs$was_degenerate)) &&
    (identical(dfi_fallback_policy, "conservative") ||
       dfi_mode %in% c("auto", "semantic_approx_dfi"))
  ) {
    warmup_syntax <- if (!is.null(bootstrap_params$esem_syntax)) {
      bootstrap_params$esem_syntax
    } else {
      build_esem_syntax_safe(warmup_esem_items, warmup_esem_fa, factors)
    }
    warmup_observed_cor <- bootstrap_params$esem_cor
    warmup_rotation_args <- bootstrap_params$rotation_args %||%
      prepare_esem_rotation_args(rotation, rotation_args, warmup_esem_items, warmup_esem_fa, factors)
    semantic_approx_cutoffs <- compute_semantic_approx_dfi_cutoffs(
      esem_fit = bootstrap_params$esem_fit,
      esem_syntax = warmup_syntax,
      factors = factors,
      items_per_factor = i.per.f,
      observed_cor = warmup_observed_cor,
      n_obs = esem_sample_size,
      estimator = model_info_warmup$estimator,
      rotation = rotation,
      rotation_args = warmup_rotation_args,
      reps = dfi_esem_reps,
      level = dfi_level,
      criterion = dfi_criterion,
      n_cores = dfi_n_cores(),
      iter_max = min(full_esem_iter_max, 1200L),
      embed_reliability = embed_reliability,
      verbose = verbose,
      progress = verbose,
      cache = dfi_calibration_cache,
      cluster = get_search_dfi_cluster,
      adaptive = identical(dfi_esem_strategy, "adaptive"),
      adaptive_min_reps = dfi_adaptive_min_reps,
      adaptive_batch_reps = dfi_adaptive_batch_reps,
      adaptive_tol = dfi_adaptive_tol,
      adaptive_stable_batches = dfi_adaptive_stable_batches, bounds = esem_bounds
    )
  }

  need_exact_esem_dfi <- dfi_enabled && !shared_search_calibration && run_esem_during_search &&
    dfi_mode %in% c("auto", "semantic_roc_dfi", "semantic_approx_dfi", "esem_parametric_dfi") &&
    !is.null(bootstrap_params$esem_fit) &&
    (
      dfi_mode == "esem_parametric_dfi" ||
        (
          (identical(dfi_fallback_policy, "conservative") || dfi_mode == "auto") &&
          (is.null(semantic_roc_cutoffs) || isTRUE(semantic_roc_cutoffs$was_degenerate)) &&
            (is.null(semantic_approx_cutoffs) || isTRUE(semantic_approx_cutoffs$was_degenerate))
        )
    )
  if (need_exact_esem_dfi) {
    warmup_syntax <- if (!is.null(bootstrap_params$esem_syntax)) {
      bootstrap_params$esem_syntax
    } else {
      build_esem_syntax_safe(warmup_esem_items, warmup_esem_fa, factors)
    }
    warmup_rotation_args <- bootstrap_params$rotation_args %||%
      prepare_esem_rotation_args(rotation, rotation_args, warmup_esem_items, warmup_esem_fa, factors)
    esem_parametric_cutoffs <- compute_esem_parametric_dfi_cutoffs(
      esem_fit = bootstrap_params$esem_fit,
      esem_syntax = warmup_syntax,
      factors = factors,
      items_per_factor = i.per.f,
      n_obs = esem_sample_size,
      estimator = model_info_warmup$estimator,
      rotation = rotation,
      rotation_args = warmup_rotation_args,
      reps = dfi_esem_reps,
      level = dfi_level,
      criterion = dfi_criterion,
      n_cores = dfi_n_cores(),
      iter_max = min(full_esem_iter_max, 1200L),
      verbose = verbose,
      progress = verbose,
      cache = dfi_calibration_cache,
      cluster = get_search_dfi_cluster,
      adaptive = identical(dfi_esem_strategy, "adaptive"),
      adaptive_min_reps = dfi_adaptive_min_reps,
      adaptive_batch_reps = dfi_adaptive_batch_reps,
      adaptive_tol = dfi_adaptive_tol,
      adaptive_stable_batches = dfi_adaptive_stable_batches, bounds = esem_bounds
    )
  }
  if (!is.null(search_dfi_cl)) {
    .semantica_stop_cluster(search_dfi_cl)
    search_dfi_cl <- NULL
  }

  if (dfi_enabled && !shared_search_calibration && run_esem_during_search && dfi_mode == "strict_cfa_dfi") {
    strict_dfi_cutoffs <- compute_dfi_cutoffs_from_model_spec(
      factors, i.per.f, esem_sample_size,
      if (!is.null(dfi_population_params)) dfi_population_params$fitted_loadings else NULL,
      if (!is.null(dfi_population_params)) dfi_population_params$fitted_factor_cors else NULL,
      loading_pattern, target_loadings, target_factor_cors, embed_reliability,
      residual_inflation, data_type, original_data, NULL, dfi_reps, dfi_level,
      dfi_criterion, verbose, dfi_loading_source,
      n_cores = dfi_n_cores()
    )
  }

  strict_search_reps <- .semantica_strict_search_reps(dfi_reps, dfi_esem_reps)
  if (dfi_enabled && esem_bounds == "none" &&
    !shared_search_calibration && run_esem_during_search &&
    dfi_mode == "auto" &&
    (is.null(semantic_roc_cutoffs) || isTRUE(semantic_roc_cutoffs$was_degenerate)) &&
    (is.null(semantic_approx_cutoffs) || isTRUE(semantic_approx_cutoffs$was_degenerate)) &&
    !.semantica_dfi_stage_usable(esem_parametric_cutoffs)
  ) {
    strict_dfi_cutoffs <- compute_dfi_cutoffs_from_model_spec(
      factors, i.per.f, esem_sample_size,
      if (!is.null(dfi_population_params)) dfi_population_params$fitted_loadings else NULL,
      if (!is.null(dfi_population_params)) dfi_population_params$fitted_factor_cors else NULL,
      loading_pattern, target_loadings, target_factor_cors, embed_reliability,
      residual_inflation, data_type, original_data, NULL, strict_search_reps, dfi_level,
      dfi_criterion, verbose, dfi_loading_source,
      n_cores = dfi_n_cores(),
      prefer_simulation = TRUE,
      sim_reps = strict_search_reps,
      simulation_input = "auto"
    )
    if (!is.null(strict_dfi_cutoffs)) {
      strict_dfi_cutoffs$cutoff_calibration <- paste("strict-CFA search fallback", dfi_loading_source)
    }
  }

  if (dfi_enabled && esem_bounds == "none" &&
    !shared_search_calibration && run_esem_during_search &&
    !(dfi_mode %in% c("heuristic_semantic", "strict_cfa_dfi")) &&
    !.semantica_dfi_stage_usable(semantic_roc_cutoffs) &&
    !.semantica_dfi_stage_usable(semantic_approx_cutoffs) &&
    !.semantica_dfi_stage_usable(esem_parametric_cutoffs) &&
    is.null(strict_dfi_cutoffs) &&
    (identical(dfi_fallback_policy, "conservative") || dfi_mode == "auto")
  ) {
    strict_dfi_cutoffs <- compute_dfi_cutoffs_from_model_spec(
      factors, i.per.f, esem_sample_size,
      if (!is.null(dfi_population_params)) dfi_population_params$fitted_loadings else NULL,
      if (!is.null(dfi_population_params)) dfi_population_params$fitted_factor_cors else NULL,
      loading_pattern, target_loadings, target_factor_cors, embed_reliability,
      residual_inflation, data_type, original_data, NULL,
      strict_search_reps,
      dfi_level, dfi_criterion, verbose, dfi_loading_source,
      n_cores = dfi_n_cores(),
      prefer_simulation = TRUE,
      sim_reps = strict_search_reps,
      simulation_input = "auto"
    )
    if (!is.null(strict_dfi_cutoffs)) {
      strict_dfi_cutoffs$cutoff_calibration <- paste("strict-CFA search fallback", dfi_loading_source)
    }
  }

  if (shared_search_calibration) {
    strict_dfi_cutoffs <- search_calibration$strict_dfi_cutoffs %||% NULL
    semantic_roc_cutoffs <- search_calibration$semantic_roc_cutoffs %||% NULL
    semantic_approx_cutoffs <- search_calibration$semantic_approx_cutoffs %||% NULL
    esem_parametric_cutoffs <- search_calibration$esem_parametric_cutoffs %||% NULL
    dfi_cutoffs <- search_calibration$dfi_cutoffs %||% NULL
  }
  for (candidate in list(semantic_roc_cutoffs, semantic_approx_cutoffs, esem_parametric_cutoffs, strict_dfi_cutoffs)) {
    if (is.null(dfi_cutoffs) && .semantica_dfi_stage_usable(candidate)) {
      dfi_cutoffs <- candidate
    }
  }
  esem_matched_cutoffs <- Filter(.semantica_dfi_stage_usable, list(
    semantic_roc_cutoffs, semantic_approx_cutoffs, esem_parametric_cutoffs
  ))
  auto_strict_diagnostic_only <- identical(dfi_mode, "auto") &&
    !length(esem_matched_cutoffs) && .semantica_dfi_stage_usable(strict_dfi_cutoffs)
  active_cutoffs <- if (auto_strict_diagnostic_only || dfi_mode == "heuristic_semantic") {
    heuristic_cutoffs
  } else if (.semantica_dfi_stage_usable(dfi_cutoffs)) {
    dfi_cutoffs
  } else {
    heuristic_cutoffs
  }
  cutoff_source <- if (!run_esem_during_search) {
    "Heuristic (semantic-only ACO search)"
  } else if (auto_strict_diagnostic_only) {
    "Heuristic ESEM reference (model-matched DFI unavailable; strict-CFA DFI retained as diagnostic only)"
  } else if (dfi_mode == "heuristic_semantic") {
    "Heuristic (DFI disabled by dfi_mode)"
  } else if (!is.null(semantic_roc_cutoffs) && identical(active_cutoffs, semantic_roc_cutoffs)) {
    sprintf("DFI (ESEM semantic-ROC proxy, %s)", semantic_roc_cutoffs$dfi_function)
  } else if (!is.null(semantic_approx_cutoffs) && identical(active_cutoffs, semantic_approx_cutoffs)) {
    sprintf("DFI (ESEM semantic-approximate proxy, %s)", semantic_approx_cutoffs$dfi_function)
  } else if (!is.null(esem_parametric_cutoffs) && identical(active_cutoffs, esem_parametric_cutoffs)) {
    sprintf("DFI (ESEM-parametric semantic proxy, %s)", esem_parametric_cutoffs$dfi_function)
  } else if (!is.null(strict_dfi_cutoffs) && identical(active_cutoffs, strict_dfi_cutoffs)) {
    sprintf("DFI (strict CFA-style, %s loadings, %s)", dfi_loading_source, strict_dfi_cutoffs$dfi_function)
  } else {
    "Heuristic (DFI failed)"
  }
  if (shared_search_calibration) {
    active_cutoffs <- search_calibration$active_cutoffs
    cutoff_source <- search_calibration$cutoff_source %||% cutoff_source
  }
  search_active_cutoffs <- active_cutoffs
  search_cutoff_source <- cutoff_source
  active_cutoff_stage <- if (!run_esem_during_search || dfi_mode == "heuristic_semantic") {
    "heuristic"
  } else if (!is.null(semantic_roc_cutoffs) && identical(active_cutoffs, semantic_roc_cutoffs)) {
    "semantic_roc"
  } else if (!is.null(semantic_approx_cutoffs) && identical(active_cutoffs, semantic_approx_cutoffs)) {
    "semantic_approx"
  } else if (!is.null(esem_parametric_cutoffs) && identical(active_cutoffs, esem_parametric_cutoffs)) {
    "esem_parametric"
  } else if (!is.null(strict_dfi_cutoffs) && identical(active_cutoffs, strict_dfi_cutoffs)) {
    "strict_cfa"
  } else {
    "heuristic"
  }
  if (shared_search_calibration) {
    active_cutoff_stage <- search_calibration$active_cutoff_stage %||% active_cutoff_stage
  }
  dfi_calibration_path <- list(
    requested_mode = dfi_mode,
    fallback_policy = dfi_fallback_policy,
    auto_semantic_roc = if (isTRUE(dfi_auto_skipped_semantic_roc)) {
      "skipped_auto_bounded_budget"
    } else {
      .semantica_dfi_stage_status(semantic_roc_cutoffs)
    },
    auto_semantic_approx = if (isTRUE(dfi_auto_skipped_semantic_approx)) {
      "skipped_auto_serial_high_dimensional"
    } else {
      .semantica_dfi_stage_status(semantic_approx_cutoffs)
    },
    auto_skip_reason = dfi_auto_skip_reason,
    bootstrap_esem = if (shared_search_calibration) {
      "reused_shared_calibration"
    } else if (!run_esem_during_search || !dfi_enabled) {
      "not_requested"
    } else if (!is.null(bootstrap_params$esem_fit)) {
      "usable"
    } else {
      "failed"
    },
    bootstrap_esem_attempts = bootstrap_esem_attempts,
    bootstrap_esem_records = bootstrap_esem_records,
    bootstrap_policy = list(candidate_limit = dfi_bootstrap_candidates,
      ranking = "semantic_component", candidate_keys = names(warmup_candidates),
      stop_reason = if (!dfi_bootstrap_requested) "not_requested" else if (!is.null(bootstrap_params))
        "usable_candidate_found" else "candidate_budget_exhausted"),
    warmup_telemetry = warmup_telemetry,
    warmup_all_infeasible = warmup_all_infeasible,
    strict_cfa_diagnostic_only = isTRUE(auto_strict_diagnostic_only),
    population_loading_source = dfi_loading_source,
    pfa_population_fallback = identical(dfi_loading_source, "PFA-informed"),
    semantic_roc = .semantica_dfi_stage_status(semantic_roc_cutoffs),
    semantic_approx = .semantica_dfi_stage_status(semantic_approx_cutoffs),
    esem_parametric = .semantica_dfi_stage_status(esem_parametric_cutoffs),
    strict_cfa = .semantica_dfi_stage_status(strict_dfi_cutoffs),
    active_stage = active_cutoff_stage,
    active_cutoff_source = cutoff_source,
    shared_across_restarts = shared_search_calibration,
    calibration_id = search_calibration$calibration_id %||% NA_character_,
    telemetry = .semantica_calibration_telemetry(active_cutoffs, active_cutoff_stage)
  )
  dfi_calibration_path$warning_events <- do.call(rbind, c(list(.semantica_warning_events()),
    lapply(seq_along(bootstrap_esem_records), function(i) .semantica_solver_warning_events(
      bootstrap_esem_records[[i]]$solver$solver_records, "bootstrap", as.character(i)))))
  dfi_calibration_path$requested_reps <- dfi_calibration_path$telemetry$requested_reps
  dfi_calibration_path$actual_simulation_reps <- dfi_calibration_path$telemetry$completed_reps

  dfi_weight_policy <- .semantica_dfi_search_weight_adjustment(
    esem_parametric_cutoffs,
    current_esem_weight = esem_weight,
    configured_esem_weight = configured_esem_weight,
    active_stage = active_cutoff_stage,
    requested_mode = if (continuous_scoring) "heuristic_semantic" else dfi_mode,
    esem_search_requested = esem_search_requested
  )
  parametric_telemetry <- esem_parametric_cutoffs$telemetry %||% NULL
  parametric_completed <- suppressWarnings(as.numeric(parametric_telemetry$completed_reps %||% NA_real_))
  parametric_successes <- suppressWarnings(as.numeric(parametric_telemetry$successful_fits %||% NA_real_))
  parametric_success_rate <- dfi_weight_policy$success_rate
  dfi_weight_cap_applied <- isTRUE(dfi_weight_policy$cap_applied)
  esem_weight <- dfi_weight_policy$effective_weight
  uncalibrated_esem_resolution <- .semantica_resolve_uncalibrated_esem_policy(
    policy = uncalibrated_esem_policy,
    dfi_weight_cap_applied = dfi_weight_cap_applied,
    esem_search_requested = esem_search_requested,
    psychometric_guard_action = psychometric_guard_action
  )
  if (isTRUE(uncalibrated_esem_resolution$fail_early)) {
    cond <- structure(
      list(
        message = paste(
          "No model-matched ESEM DFI calibration was available, so ESEM-guided",
          "search was disabled. The declared psychometric_guard_action='final_constraint'",
          "would otherwise evaluate a semantic/PFA-only archive against a hard ESEM",
          "screen at the end. Use uncalibrated_esem_policy='guard_screen' to screen",
          "the guardrails during search, or explicitly request 'semantic_fallback'."
        ),
        call = NULL,
        dfi_calibration_path = dfi_calibration_path,
        psychometric_guard_action = psychometric_guard_action,
        uncalibrated_esem_policy = uncalibrated_esem_policy
      ),
      class = c(
        "semantica_error_uncalibrated_esem_final_constraint",
        "semantica_error_structural_guard", "error", "condition"
      )
    )
    stop(cond)
  }
  if (isTRUE(dfi_weight_cap_applied) && verbose) {
    message("[DFI] ", dfi_weight_policy$note)
  }
  dfi_calibration_path$parametric_success_rate <- parametric_success_rate
  dfi_calibration_path$parametric_completed_reps <- parametric_completed
  dfi_calibration_path$parametric_successful_fits <- parametric_successes
  dfi_calibration_path$search_confidence <- dfi_weight_policy$search_confidence
  dfi_calibration_path$search_calibration_role <- if (continuous_scoring) "not_required_continuous_utility" else "fit_reference_utility"
  if (continuous_scoring) {
    cutoff_source <- search_cutoff_source <- "Descriptive heuristic references; continuous utility does not use cutoffs"
    active_cutoff_stage <- "not_required_continuous_utility"
    dfi_calibration_path$active_stage <- active_cutoff_stage
    dfi_calibration_path$active_cutoff_source <- cutoff_source
    dfi_calibration_path$search_confidence <- "continuous_utility_no_fit_calibration_required"
  }
  dfi_calibration_path$configured_esem_weight <- configured_esem_weight
  dfi_calibration_path$pre_calibration_esem_weight <- dfi_weight_policy$pre_calibration_weight
  dfi_calibration_path$effective_esem_weight <- esem_weight
  dfi_calibration_path$esem_weight_cap_applied <- dfi_weight_cap_applied
  dfi_calibration_path$weight_policy <- dfi_weight_policy$search_confidence
  dfi_calibration_path$uncalibrated_esem_policy <- uncalibrated_esem_resolution
  calibration_id <- if (shared_search_calibration) {
    search_calibration$calibration_id
  } else {
    .semantica_object_md5(.semantica_canonicalize_config(list(
      active_cutoffs = search_active_cutoffs,
      cutoff_source = search_cutoff_source,
      active_cutoff_stage = active_cutoff_stage,
      dfi_mode = dfi_mode,
      semantic_esem_score_mode = semantic_esem_score_mode,
      dfi_esem_reps = dfi_esem_reps,
      estimator = model_info_warmup$estimator,
      esem_bounds = esem_bounds,
      n_obs = esem_sample_size,
      rotation = rotation,
      rotation_args = rotation_args
    )))
  }
  search_calibration_record <- list(esem_bounds = esem_bounds,
    semantic_esem_score_mode = semantic_esem_score_mode,
    calibration_id = calibration_id,
    active_cutoffs = search_active_cutoffs,
    cutoff_source = search_cutoff_source,
    active_cutoff_stage = active_cutoff_stage,
    dfi_cutoffs = dfi_cutoffs,
    strict_dfi_cutoffs = strict_dfi_cutoffs,
    semantic_roc_cutoffs = semantic_roc_cutoffs,
    semantic_approx_cutoffs = semantic_approx_cutoffs,
    esem_parametric_cutoffs = esem_parametric_cutoffs,
    dfi_loading_source = dfi_loading_source
  )
  dfi_calibration_path$calibration_id <- calibration_id
  dfi_calibration_path$esem_bounds <- esem_bounds
  dfi_calibration_path$strict_cfa_supported <- identical(esem_bounds, "none")
  run_esem_during_search <- if (isTRUE(uncalibrated_esem_resolution$run_guard_screen)) {
    TRUE
  } else {
    run_esem_during_search && esem_weight > 0
  }

  model_info <- list(esem_bounds = esem_bounds, evaluation_log_dir = evaluation_log_dir,
    model_type = model_type, n_obs = esem_sample_size,
    estimator = switch(data_type, "categorical" = "WLSMV", "nonnormal" = "MLR", "ML"),
    data_type = data_type, esem_weight = esem_weight,
    configured_esem_weight = configured_esem_weight,
    esem_search_requested = esem_search_requested,
    run_esem_during_search = run_esem_during_search,
    uncalibrated_esem_policy = uncalibrated_esem_resolution,
    enforce_search_guard_screen = isTRUE(uncalibrated_esem_resolution$run_guard_screen),
    dfi_mode = dfi_mode,
    dfi_loading_source = dfi_loading_source,
    dfi_search_reps = dfi_esem_reps,
    dfi_auto_skipped_semantic_roc = dfi_auto_skipped_semantic_roc,
    dfi_auto_skipped_semantic_approx = dfi_auto_skipped_semantic_approx,
    dfi_auto_skip_reason = dfi_auto_skip_reason,
    dfi_calibration_path = dfi_calibration_path,
    final_dfi_recalibrate = final_dfi_recalibrate,
    final_dfi_reps = final_dfi_reps,
    dfi_roc_misspec_strength = dfi_roc_misspec_strength,
    dfi_esem_strategy = dfi_esem_strategy,
    dfi_adaptive_min_reps = dfi_adaptive_min_reps,
    dfi_adaptive_batch_reps = dfi_adaptive_batch_reps,
    dfi_adaptive_tol = dfi_adaptive_tol,
    dfi_adaptive_stable_batches = dfi_adaptive_stable_batches,
    dfi_fallback_policy = dfi_fallback_policy,
    active_cutoffs = active_cutoffs, cutoff_source = cutoff_source,
    redundancy_threshold = redundancy_threshold, dup_threshold = dup_threshold,
    htmt_threshold = htmt_threshold, htmt_objective_role = htmt_objective_role, within_similarity_target = within_similarity_target_eff,
    within_similarity_band = within_similarity_band,
    semantic_objective_mode = semantic_objective_mode,
    semantic_reference = semantic_reference,
    semantic_reference_policy = semantic_reference_policy,
    semantic_gap_reference = semantic_gap_reference,
    semantic_cohesion_guard = semantic_cohesion_guard,
    semantic_policy = semantic_policy, fit_cache = fit_cache,
    within_target_method = attr(within_similarity_target_eff, "method") %||% within_target_method,
    within_target_source = attr(within_similarity_target_eff, "source"),
    expected_factor_relations = expected_factor_relations,
    nomological_weight = nomological_weight, content_alignment_mode = content_alignment_mode,
    polarity_action = polarity_action,
    preaco_relaxation_level = preaco_relaxation_level,
    facet_coverage_weight = facet_coverage_weight,
    psychometric_guard_weight = psychometric_guard_weight,
    psychometric_guard_min_ave = psychometric_guard_min_ave,
    psychometric_guard_min_loading = psychometric_guard_min_loading,
    psychometric_guard_min_primary_ge_50 = psychometric_guard_min_primary_ge_50,
    psychometric_guard_min_simple_structure = psychometric_guard_min_simple_structure,
    psychometric_guard_min_dominance = psychometric_guard_min_dominance,
    psychometric_guard_max_cross_loading = psychometric_guard_max_cross_loading,
    psychometric_guard_include_htmt = psychometric_guard_include_htmt,
    psychometric_guard_ave_warning_action = psychometric_guard_ave_warning_action,
    pfa_mode = pfa_mode, pfa_weight = pfa_weight,
    pfa_failure_policy = pfa_failure_policy,
    run_pfa_during_search = run_pfa_during_search, pfa_every = pfa_every,
    pfa_extraction = pfa_extraction,
    pfa_final_extraction = pfa_final_extraction, pfa_rotation = pfa_rotation,
    pfa_min_loading = pfa_min_loading, pfa_min_margin = pfa_min_margin,
    pfa_max_abs_loading = pfa_max_abs_loading,
    semantic_esem_score_mode = semantic_esem_score_mode,
    cohesion_retention = cohesion_retention,
    esem_failure_policy = esem_failure_policy,
    reference_n = reference_n_info,
    validation_n_diagnostic = validation_n_diagnostic,
    validation_n_reps = validation_n_reps,
    validation_n_grid = validation_n_grid,
    validation_n_max = validation_n_max,
    validation_n_convergence = validation_n_convergence,
    validation_n_max_heywood = validation_n_max_heywood,
    validation_n_min_recovery = validation_n_min_recovery,
    validation_n_max_loading_error = validation_n_max_loading_error,
    sigmoid_center = sigmoid_center, sigmoid_steepness = sigmoid_steepness,
    rotation = rotation, rotation_args = rotation_args, fast_esem = fast_esem,
    fast_esem_iter_max = fast_esem_iter_max, full_esem_iter_max = full_esem_iter_max,
    max_total_iter = max_total_iter, max_esem_fits = max_esem_fits,
    final_structure_repair = final_structure_repair,
    final_structure_repair_max_swaps = final_structure_repair_max_swaps,
    final_structure_repair_candidates_per_factor = final_structure_repair_candidates_per_factor,
    final_structure_repair_min_delta = final_structure_repair_min_delta,
    history_mode = history_mode
  )

  calibration_rng_exit <- if (!is.null(calibration_rng_state)) get(".Random.seed", .GlobalEnv) else NULL
  if (!is.null(calibration_rng_restore)) {
    do.call(RNGkind, as.list(calibration_rng_restore$kind))
    assign(".Random.seed", calibration_rng_restore$state, .GlobalEnv)
    calibration_rng_restore <- NULL
  }
  if (verbose) {
    report <- .semantica_search_reporting(!is.null(.content_policy), run_esem_during_search,
      run_pfa_during_search, fast_esem)
    cutoff_label <- if (is.null(.content_policy)) cutoff_source else "Descriptive heuristic reference"
    cat(sprintf("\nPHASE 2 -- ACO OPTIMIZATION (%s)\n  Cutoffs: %s | CFI >=%.3f RMSEA <=%.3f SRMR <=%.3f\n",
      report$objective, cutoff_label, active_cutoffs$cfi, active_cutoffs$rmsea, active_cutoffs$srmr))
    if (!is.null(report$final_scope)) cat("  ", report$final_scope, "\n", sep = "")
    cat(sprintf("  Ants: %d | Max patience: %d | ESEM search: %s | ESEM weight: %.0f%% | ESEM ants/iter: %d | Cores: %d\n", ants, search_patience, if (run_esem_during_search) "on" else "off", esem_weight * 100, esem_eval_top_k_eff, if (use_parallel && n.cores > 1L) n.cores else 1L))
    if (run_esem_during_search) {
      if (identical(esem_cadence_mode, "fixed")) {
        cat(sprintf("  ESEM cadence: fixed | every %d iteration(s)\n", esem_every))
      } else {
        cat(sprintf("  ESEM cadence: adaptive | base interval %d iteration(s), entropy-adjusted during search\n", esem_every))
      }
    }
    if (run_pfa_during_search) {
      cat(sprintf("  PFA search: on | PFA weight: %.0f%% | PFA every: %d iteration(s)\n",
                  pfa_weight * 100, pfa_every))
    } else {
      cat(sprintf("  PFA search: off | PFA weight: %.0f%% | PFA cadence: not applicable\n",
                  pfa_weight * 100))
    }
    cat(sprintf("  Resource budget : total iterations <= %s | search ESEM candidate jobs <= %s | history=%s\n",
                if (is.infinite(max_total_iter)) "Inf" else as.character(max_total_iter),
                if (is.infinite(max_esem_fits)) "Inf" else as.character(max_esem_fits),
                history_mode))
    cat(sprintf("  Within-targets : %s | band=%.3f | facet weight=%.2f | guard weight=%.2f\n", paste(names(within_similarity_target_eff), sprintf("%.3f", within_similarity_target_eff), sep = "=", collapse = ", "), within_similarity_band, facet_coverage_weight, psychometric_guard_weight))
    cat(sprintf(
      "  Hard constraints: facets=%s (min/facet=%d, max imbalance=%d) | final psychometric guard=%s\n",
      facet_constraint_mode, facet_min_per_facet, facet_max_imbalance,
      psychometric_guard_action
    ))
  }

  cl <- NULL
  stop_search_cluster <- function() {
    if (!is.null(cl)) {
      .semantica_stop_cluster(cl)
      cl <<- NULL
    }
    invisible(NULL)
  }
  on.exit(stop_search_cluster(), add = TRUE)
  search_parallel_fallbacks <- list()
  search_parallel_recoveries <- list()
  esem_full_retry_records <- list()
  record_search_parallel_fallback <- function(error, n_tasks) {
    message <- conditionMessage(error)
    iter <- if (exists("iteration", inherits = TRUE)) iteration else NA_integer_
    n_tasks_int <- suppressWarnings(as.integer(n_tasks[1L]))
    if (!length(n_tasks_int) || is.na(n_tasks_int) || n_tasks_int < 0L) n_tasks_int <- 0L
    search_parallel_fallbacks[[length(search_parallel_fallbacks) + 1L]] <<- list(
      iteration = suppressWarnings(as.integer(iter[1L])),
      n_tasks = n_tasks_int,
      message = message
    )
    if (isTRUE(verbose)) {
      if (n_tasks_int > 0L) {
        cat(sprintf(
          "  Search-time ESEM parallel dispatch failed; retrying %d candidate job(s) serially with unchanged task seeds. First error: %s\n",
          n_tasks_int, message
        ))
      } else {
        cat(sprintf(
          "  Search-time ESEM parallel setup failed; continuing with serial ESEM evaluation. First error: %s\n",
          message
        ))
      }
    }
    stop_search_cluster()
    invisible(NULL)
  }
  create_search_cluster <- function() {
    new_cl <- NULL
    tryCatch({
      new_cl <- .semantica_make_cluster(resource_plan)
      parallel::clusterEvalQ(new_cl, {
        suppressPackageStartupMessages({ library(lavaan); library(Matrix) })
      })
      export_env <- new.env(parent = emptyenv())
      export_env$cosine_sim_matrix <- cosine_sim_matrix[item.vector, item.vector, drop = FALSE]
      export_env$list.items <- list.items
      export_env$eligible.items <- eligible.items
      export_env$factors <- factors
      export_env$i.per.f <- i.per.f
      export_env$item.vector <- item.vector
      export_env$model_info <- model_info
      export_env$item.factor.lookup <- item.factor.lookup
      export_env$item.facet.lookup <- item.facet.lookup
      export_env$facets.by.factor <- facets.by.factor
      export_env$duplicate_cluster_id <- duplicate_cluster_id
      export_env$.SEMANTICA_DECISION_POLICY <- .semantica_decision_policy()
      fns <- c(
        ".semantica_decision_policy", ".semantica_metric_scalar",
        ".semantica_continuous_score_mode", ".semantica_continuous_utility",
        ".semantica_utility_fit_seed",
        ".semantica_evaluate_criteria", ".semantica_criterion_config_hash",
        ".semantica_score_reference_spec", ".semantica_object_md5",
        ".semantica_lower_guard_multiplier", ".semantica_upper_guard_multiplier",
        "%||%", ".semantica_fast_lavaan_se", ".semantica_try_lavaan",
        "fit.function.v2", ".semantica_evaluate_esem_worker",
        ".semantica_esem_failure_reasons", ".semantica_esem_failure_message",
        ".semantica_esem_failure_summary",
        ".semantica_with_task_seed", "build_esem_syntax_safe",
        ".semantica_cached_fit", ".semantica_rng_snapshot", ".semantica_rng_restore",
        ".semantica_checkpoint_save", "semantica_read_checkpoint", ".semantica_bytes_md5",
        "build_esem_target_matrix", "prepare_esem_rotation_args",
        ".semantica_is_safe_lavaan_identifier", ".semantica_make_lavaan_name_map",
        ".semantica_map_lavaan_matrix_dimnames", ".semantica_restore_lavaan_observed_names",
        "sanitize_lavaan_name", "extract_similarity_submatrix",
        "compute_semantic_sim_index_v2", "compute_manual_srmr",
        ".semantica_apply_semantic_reference", ".semantica_relative_semantic_components", ".semantica_fixed_comparison_gap",
        ".semantica_signed_guidance",
        ".semantica_resolve_semantic_policy", ".semantica_compose_score", ".semantica_mix_esem",
        ".semantica_reference_evaluate",
        ".semantica_semantic_pair_vectors", ".semantica_robust_relative_gap",
        ".semantica_stochastic_superiority_vectors", ".semantica_relative_cohesion_guard",
        "transform_cosine_for_esem", "stabilize_correlation_matrix",
        "run_esem_on_matrix", ".semantica_esem_progress", ".semantica_solver_state", "diagnose_esem_solution_propriety",
        ".semantica_attach_esem_rejection", "extract_and_score_esem",
        "compute_ave_esem", "compute_htmt_esem",
        "compute_esem_structure_diagnostics", ".semantica_factor_score_determinacy",
        "compute_duplicate_penalty",
        ".semantica_duplicate_conflict",
        "compute_facet_coverage_multiplier", "compute_psychometric_guard_penalty",
        "compute_pfa_diagnostics", "extract_pfa_loadings",
        "build_pfa_target_matrix", "apply_pfa_loading_rotation",
        "pfa_harmonic_mean", "efa_degrees_of_freedom",
        ".semantica_adjusted_rand_index", ".semantica_unique_top_prototype",
        ".semantica_facet_constraint_diagnostics", ".semantica_content_coverage_profile",
        "check_near_duplicates", "fisherz", "fisherz_inv",
        "make_solution_key", "is_admissible_esem_fit",
        ".semantica_assess_esem_fit", "assess_esem_admissibility",
        ".semantica_safe_lav_inspect", ".semantica_collect_numeric",
        ".semantica_numeric_matrix", "extract_aligned_esem_solution",
        "align_esem_to_intended_structure", ".semantica_solve_factor_assignment",
        ".semantica_large_factor_assignment", ".semantica_lexicographically_less"
      )
      if (!is.null(.content_policy)) fns <- c(fns, ".semantica_content_preference")
      for (fn in fns) if (exists(fn, mode = "function")) export_env[[fn]] <- get(fn)
      .semantica_cluster_export_environment(new_cl, export_env)
      new_cl
    }, error = function(e) {
      if (!is.null(new_cl) && !.semantica_stop_cluster(new_cl)) {
        .semantica_kill_cluster_nodes(new_cl)
        .semantica_reap_stale_pools()
      }
      stop(e)
    })
  }

  if (use_parallel && n.cores > 1L) {
    setup <- tryCatch(create_search_cluster(), error = identity)
    if (inherits(setup, "error") &&
        grepl("error (reading from|writing to) connection|invalid connection|ignoring SIGPIPE signal",
              conditionMessage(setup))) {
      # No jobs have been dispatched. Rebuild once before falling back to serial
      # evaluation. The pool registry still blocks overlapping workers.
      setup <- tryCatch(create_search_cluster(), error = identity)
    }
    if (inherits(setup, "error")) {
      record_search_parallel_fallback(setup, 0L)
    } else {
      cl <- setup
    }
  }

  model_info$reference_context <- reference_context
  requested_esem_search <- esem_search_requested
  model_info$content_policy <- .content_policy
  model_info$fit_cache <- fit_cache
  requested_pfa_search <- isTRUE(run_pfa_during_search) &&
    identical(pfa_mode, "objective") && pfa_weight > 0
  semantic_score_schema <- if (identical(semantic_objective_mode, "relative_conservative") && length(factors) > 1L) {
    if (is.null(semantic_reference)) "semantic-relative-v2" else semantic_reference$schema
  } else "semantic-v1"
  proposal_schema <- .content_policy$objective %||% semantic_score_schema
  proposal_rank_field <- if (is.null(.content_policy)) "semantic_score" else "proposal_score"
  pfa_score_schema <- "pfa-proposal-v3"
  esem_score_schema <- if (continuous_scoring) paste0("esem-", semantic_esem_score_mode, "-v1") else "esem-guided-v1"
  objective_schema <- list(
    version = "SEMANTICA-objective-v5",
    schema = .semantica_decision_policy()$objective_schema_version,
    hard_constraints = "joint_domain_facet_global_duplicate_v1",
    utility_policy = list(requested = utility_policy_requested,
      effective = list(guard_weight = psychometric_guard_weight, final_fit_pruning = final_fit_pruning,
        final_structure_repair = final_structure_repair, elite_multicriteria_rerank = elite_multicriteria_rerank),
      continuous_utility_schema = if (continuous_scoring) "semantica-continuous-utility-v1" else NULL),
    semantic = list(active = is.null(.content_policy), score_schema = semantic_score_schema, mode = semantic_objective_mode,
      reference_policy = semantic_reference_policy, reference = semantic_reference,
      resolved_policy = semantic_policy,
      content_review_id = if (!is.null(content_review)) .semantica_object_md5(content_review) else NULL,
      cache_policy_id = attr(solution_cache, "policy_id")),
    pfa = list(
      active = requested_pfa_search, mode = pfa_mode, weight = pfa_weight,
      every = pfa_every, failure_policy = pfa_failure_policy,
      extraction = pfa_extraction, final_extraction = pfa_final_extraction,
      rotation = pfa_rotation, alignment = "shared_maximum_weight_assignment",
      ambiguous_evidence = "unavailable_apply_declared_failure_policy",
      score_schema = if (requested_pfa_search) pfa_score_schema else NA_character_
    ),
    esem = list(
      active = run_esem_during_search, requested = requested_esem_search,
      weight = esem_weight, every = esem_every,
      failure_policy = esem_failure_policy,
      runtime_weight_policy = if (run_esem_during_search) "cumulative_admissible_fit_fraction" else "inactive",
      score_schema = if (run_esem_during_search) esem_score_schema else NA_character_,
      score_mode = semantic_esem_score_mode
    ),
    psychometric_guard = list(weight = psychometric_guard_weight, action = psychometric_guard_action),
    evidence_grouping = list(
      semantic_content = list(
        source_family = "embedding_semantic",
        components = "semantic"
      ),
      proxy_structure = list(
        source_family = "embedding_semantic",
        components = c(if (requested_pfa_search) "pfa" else NULL, if (run_esem_during_search) "esem" else NULL),
        dependency = "shared_embedding_representation"
      ),
      independence_upgrade = list(
        status = "not_established_by_same_embedding_representation",
        requires = "held_out_empirical_calibration"
      )
    ),
    weight_policy = .semantica_decision_policy()$policy_origin,
    htmt_objective_role = htmt_objective_role,
    finalist_policy = "evidence_stratified_then_canonical_rerank",
    cross_schema_raw_score_comparison = FALSE
  )
  search_guidance_status <- if (run_esem_during_search) {
    "esem_guided"
  } else if (requested_pfa_search) {
    "pfa_guided"
  } else {
    "semantic_only_requested"
  }
  esem_error_log <- character(0)
  if (!is.null(reference_context)) objective_schema$reference <- list(id = reference_context$id,
    selection = "primary_reference_vectors_before_geometry", uncertainty = "development_point_estimates",
    pheromone_weight_role = "equal_front_membership_not_a_quality_score")
  esem_successes <- 0L
  esem_checkpoint_successes <- 0L
  esem_checkpoint_failures <- 0L
  esem_had_temporary_fallback <- FALSE
  esem_search_reliability_history <- list()
  esem_coverage <- list(); pheromone_pressure <- list()
  evaluation_broker <- .semantica_new_evaluation_broker(max_esem_fits)
  esem_task_seed_records <- list()
  candidate_evaluations <- 0L
  esem_search_seconds <- 0
  best_stage_obj <- list(semantic = -Inf, pfa_guided = -Inf, esem_guided = -Inf)
  best_vector <- NULL
  patience <- 0L; iteration <- 0L; run_counter <- 0L; esem_attempts <- 0L; esem_failures <- 0L
  pfa_search_iterations <- 0L; pfa_search_attempts <- 0L; pfa_search_successes <- 0L
  pfa_checkpoint_successes <- 0L
  recent_tops <- list(semantic = numeric(0), pfa_guided = numeric(0), esem_guided = numeric(0))
  stagnation_window <- 10L
  elite_archives <- list(semantic = list(), pfa = list(), esem = list(), guard = list())
  initialization_entries <- Filter(Negate(is.null), lapply(warmup_candidates, function(candidate) {
    cached <- cache_get(solution_cache, make_solution_key(candidate$vector)) %||% list()
    if (!is.finite(candidate$score) || !is.finite(cached$search_score %||% -Inf)) return(NULL)
    list(vec = candidate$vector,
      semantic_score = if (is.null(.content_policy)) candidate$score else NA_real_,
      proposal_score = cached$search_score, iteration = 0L, origin = "initialization",
      score_type = if (is.null(.content_policy)) "semantic" else "content_first",
      score_schema = proposal_schema)
  }))
  elite_archives$semantic <- update_elite_archive(list(), initialization_entries, elite_k,
    rank_field = proposal_rank_field, score_schema = proposal_schema)
  archive_states <- list(
    semantic = .semantica_new_archive_state(),
    pfa = .semantica_new_archive_state(),
    esem = .semantica_new_archive_state(),
    guard = .semantica_new_archive_state()
  )
  termination_reason <- switch(reference_solver, exact = "reference_exact_completed",
    deterministic = "reference_deterministic_completed", "patience_exhausted")
  search_started <- proc.time()[["elapsed"]]

  while (reference_solver == "aco" && patience < search_patience && iteration < max_total_iter) {
    if (run_esem_during_search && is.finite(max_esem_fits) &&
        evaluation_broker$esem_fits_started >= max_esem_fits &&
        sum(vapply(elite_archives, length, integer(1L))) > 0L) {
      termination_reason <- "max_esem_fits_reached"
      break
    }
    iteration <- iteration + 1L
    ph_entropy <- compute_pheromone_entropy(pheromone)
    esem_interval <- .semantica_resolve_esem_interval(
      esem_every = esem_every, pheromone_entropy = ph_entropy, mode = esem_cadence_mode
    )
    do_esem <- run_esem_during_search && (iteration %% esem_interval == 0L)
    do_pfa <- requested_pfa_search && (iteration %% pfa_every == 0L)
    # Elite entries must be comparable across checkpoints; apply the declared
    # ESEM weight whenever a solution is scored by ESEM.
    effective_esem_weight <- if (!do_esem) 0 else esem_weight
    rho <- .semantica_evaporation_rho(evaporation_resolved, iteration)

    ant_solutions <- lapply(seq_len(ants), function(a) draw_solution())
    if (iteration == 1L && !is.null(witness_vector)) ant_solutions[[1L]] <- witness_vector
    if (iteration == 1L && identical(initial_proposal$status, "ready")) {
      initial_proposal$status <- "injected"
      ant_solutions[[initial_proposal$slot]] <- stats::setNames(
        as.integer(item.vector %in% initial_proposal$items), item.vector)
    }
    .semantica_reference_observe(reference_state, reference_context, ant_solutions, elite_k)

    eval_sem_fn <- function(v) tryCatch(
      fit.function.v2(v, run_esem_now = FALSE, effective_esem_weight = 0,
                      run_pfa_now = do_pfa,
                      solution_cache = solution_cache,
                      solution_history_env = if (history_mode == "full") solution_history_env else NULL),
      error = function(e) NA_real_
    )
    proposal_objectives <- vapply(ant_solutions, eval_sem_fn, numeric(1L))
    if (iteration == 1L && identical(initial_proposal$status, "injected")) {
      initial_proposal$proposal_score <- proposal_objectives[initial_proposal$slot]
    }
    if (!is.null(.theory_run)) .tg_record_proposals(.theory_run, "search", iteration,
      ant_solutions, proposal_objectives)
    if (!is.null(getOption("SEMANTICA.candidate_trace_dir")))
      for (i in seq_along(ant_solutions)) .semantica_trace_candidates("proposal_scored",
      ant_solutions[i], list(phase = "search", iteration = iteration, score = proposal_objectives[i]))
    candidate_evaluations <- candidate_evaluations + length(ant_solutions)
    if (do_pfa && identical(pfa_failure_policy, "stop") &&
        !any(is.finite(proposal_objectives))) {
      stop(
        "Objective-mode PFA was unavailable for every candidate at a required PFA checkpoint.",
        call. = FALSE
      )
    }
    if (do_pfa) {
      pfa_search_iterations <- pfa_search_iterations + 1L
      pfa_search_attempts <- pfa_search_attempts + length(ant_solutions)
      pfa_search_successes <- pfa_search_successes + sum(vapply(ant_solutions, function(v) {
        entry <- cache_get(solution_cache, make_solution_key(v))
        isTRUE(entry$pfa_result$available)
      }, logical(1L)))
    }
    score_stage <- if (do_pfa) "pfa_guided" else "semantic"
    scored_solutions <- ant_solutions
    scored_objectives <- proposal_objectives

    # Evidence-stratified archives: stage-specific scores never compete directly.
    semantic_entries <- lapply(seq_along(ant_solutions), function(i) {
      entry <- cache_get(solution_cache, make_solution_key(ant_solutions[[i]])) %||% list()
      list(
        vec = ant_solutions[[i]],
        semantic_score = entry$sem_score %||% -Inf,
        proposal_score = entry$search_score %||% proposal_objectives[i],
        iteration = iteration,
        score_type = if (is.null(.content_policy)) "semantic" else "content_first",
        score_schema = proposal_schema
      )
    })
    elite_archives$semantic <- update_elite_archive(
      elite_archives$semantic, semantic_entries, elite_k,
      rank_field = proposal_rank_field, score_schema = proposal_schema
    )
    archive_states$semantic <- .semantica_update_archive_state(
      archive_states$semantic, elite_archives$semantic
    )

    if (do_pfa) {
      pfa_entries <- Filter(Negate(is.null), lapply(seq_along(ant_solutions), function(i) {
        entry <- cache_get(solution_cache, make_solution_key(ant_solutions[[i]])) %||% list()
        if (!isTRUE(entry$pfa_result$available) || !is.finite(entry$search_score %||% NA_real_)) return(NULL)
        list(
          vec = ant_solutions[[i]],
          semantic_score = entry$sem_score %||% NA_real_,
          pfa_score = entry$pfa_score %||% NA_real_,
          proposal_score = entry$search_score,
          iteration = iteration,
          score_type = "pfa_guided",
          score_schema = pfa_score_schema
        )
      }))
      if (length(pfa_entries) > 0L) {
        pfa_checkpoint_successes <- pfa_checkpoint_successes + 1L
        elite_archives$pfa <- update_elite_archive(
          elite_archives$pfa, pfa_entries, elite_k,
          rank_field = "proposal_score", score_schema = pfa_score_schema
        )
        archive_states$pfa <- .semantica_update_archive_state(
          archive_states$pfa, elite_archives$pfa
        )
      }
    }

    esem_failed <- 0L
    if (do_esem) {
        checkpoint_started <- proc.time()[["elapsed"]]
        shortlist <- function() .semantica_esem_shortlist(proposal_objectives,
          esem_eval_top_k_eff, esem_exploration_slots, ant_solutions, policy = esem_shortlist_policy)
        esem_candidates <- if (esem_rng_policy == "candidate") {
          .semantica_with_task_seed(.semantica_utility_fit_seed(candidate_master_seed,
            as.character(iteration), stage = "shortlist_exploration"), shortlist())
        } else shortlist()
        .semantica_trace_candidates("shortlisted", ant_solutions[esem_candidates],
          list(phase = "search", iteration = iteration))
        if (length(esem_candidates) > 0L) {
          batch_plan <- .semantica_plan_esem_batch(
            evaluation_broker,
            candidate_indices = esem_candidates,
            vectors = ant_solutions,
            cache = solution_cache
          )
          evaluation_candidates <- batch_plan$indices
          for (i in seq_along(evaluation_candidates)) .semantica_trace_candidates(
            if (batch_plan$cached[i]) "esem_cache_hit" else "esem_job_reserved",
            ant_solutions[evaluation_candidates[i]], list(phase = "search", iteration = iteration))
          if (length(evaluation_candidates) == 0L) {
            termination_reason <- "max_esem_fits_reached"
            break
          }
          task_seeds <- rep.int(NA_integer_, length(evaluation_candidates))
          if (any(batch_plan$jobs_started)) {
            task_seeds[batch_plan$jobs_started] <- if (esem_rng_policy == "candidate") {
              vapply(batch_plan$indices[batch_plan$jobs_started], function(i)
                .semantica_utility_fit_seed(candidate_master_seed,
                  item.vector[ant_solutions[[i]] == 1L], stage = "search_fit"), integer(1L))
            } else sample.int(
              .Machine$integer.max,
              sum(batch_plan$jobs_started)
            )
            seeded_positions <- which(batch_plan$jobs_started)
            esem_task_seed_records[[length(esem_task_seed_records) + 1L]] <-
              data.frame(
                iteration = rep.int(iteration, length(seeded_positions)),
                candidate_key = batch_plan$keys[seeded_positions],
                seed = task_seeds[seeded_positions],
                stringsAsFactors = FALSE
              )
          }
        eval_esem_payload <- function(v, task_seed = NA_integer_,
                                      force_full_esem = FALSE,
                                      force_esem_refit = FALSE) {
          started <- proc.time()[["elapsed"]]
          tryCatch({
            key <- make_solution_key(v)
            evaluate <- function() fit.function.v2(
                v, run_esem_now = TRUE, effective_esem_weight = effective_esem_weight,
                run_pfa_now = requested_pfa_search,
                solution_cache = solution_cache, solution_history_env = NULL,
                force_full_esem = force_full_esem,
                force_esem_refit = force_esem_refit
              )
            score <- if (is.finite(task_seed)) {
              .semantica_with_task_seed(task_seed, evaluate())
            } else {
              evaluate()
            }
            cache_entry <- cache_get(solution_cache, key)
            converged <- !is.null(cache_entry$fit_result) && isTRUE(cache_entry$fit_result$converged)
            admissible <- converged && isTRUE(cache_entry$fit_result$admissible)
            if (!is.finite(score) || !admissible) {
              return(list(score = NA_real_, key = key, cache_entry = cache_entry,
                          error = .semantica_esem_failure_message(cache_entry),
                          elapsed_seconds = proc.time()[["elapsed"]] - started))
            }
            list(score = score, key = key, cache_entry = cache_entry, error = NA_character_,
                 elapsed_seconds = proc.time()[["elapsed"]] - started)
          }, error = function(e) {
            list(score = NA_real_, key = make_solution_key(v), cache_entry = NULL,
                 error = conditionMessage(e), elapsed_seconds = proc.time()[["elapsed"]] - started)
          })
        }
        evaluation_payloads <- vector("list", length(evaluation_candidates))
        cached_positions <- which(batch_plan$cached)
        for (position in cached_positions) {
          evaluation_payloads[[position]] <- eval_esem_payload(
            ant_solutions[[evaluation_candidates[position]]]
          )
        }
        job_positions <- which(batch_plan$jobs_started)
        if (length(job_positions) > 0L && !is.null(cl)) {
          tasks <- lapply(job_positions, function(position) {
            list(
              vector = ant_solutions[[evaluation_candidates[position]]],
              effective_esem_weight = effective_esem_weight,
              run_pfa_now = requested_pfa_search,
              seed = task_seeds[position]
            )
          })
          evaluation_payloads[job_positions] <- .semantica_par_lapply_lb_or_serial(
            cl, tasks, .semantica_evaluate_esem_worker,
            serial_fun = function(task) {
              eval_esem_payload(task$vector, task_seed = task$seed)
            },
            retry_parallel = function(error) {
              # Ordinary candidate/model failures are caught inside the worker.
              # Therefore an error escaping parLapplyLB is a dispatch/cluster
              # failure regardless of the locale-specific condition message.
              first_message <- conditionMessage(error)
              stop_search_cluster()
              rebuilt <- tryCatch({
                cl <<- create_search_cluster()
                TRUE
              }, error = function(rebuild_error) {
                cl <<- NULL
                rebuild_error
              })
              if (!isTRUE(rebuilt)) {
                search_parallel_recoveries[[length(search_parallel_recoveries) + 1L]] <<- list(
                  iteration = suppressWarnings(as.integer(iteration)),
                  n_tasks = as.integer(length(tasks)),
                  first_message = first_message,
                  recovered = FALSE,
                  retry_message = conditionMessage(rebuilt)
                )
                return(list(ok = FALSE, error = rebuilt))
              }
              retry_dispatch <- tryCatch(
                list(ok = TRUE, value = parallel::parLapplyLB(cl, tasks, .semantica_evaluate_esem_worker)),
                error = function(retry_error) list(ok = FALSE, error = retry_error)
              )
              search_parallel_recoveries[[length(search_parallel_recoveries) + 1L]] <<- list(
                iteration = suppressWarnings(as.integer(iteration)),
                n_tasks = as.integer(length(tasks)),
                first_message = first_message,
                recovered = isTRUE(retry_dispatch$ok),
                retry_message = if (isTRUE(retry_dispatch$ok)) NA_character_ else conditionMessage(retry_dispatch$error)
              )
              if (isTRUE(retry_dispatch$ok) && isTRUE(verbose)) {
                cat(sprintf(
                  "  Search-time ESEM PSOCK connection recovered after one cluster rebuild; parallel evaluation resumed for %d candidate job(s).\n",
                  length(tasks)
                ))
              }
              retry_dispatch
            },
            on_parallel_error = function(error) {
              record_search_parallel_fallback(error, length(tasks))
            }
          )
        } else if (length(job_positions) > 0L) {
          for (position in job_positions) {
            evaluation_payloads[[position]] <- eval_esem_payload(
              ant_solutions[[evaluation_candidates[position]]],
              task_seed = task_seeds[position]
            )
          }
        }
        for (payload in evaluation_payloads) {
          if (!is.null(payload$key) && !is.null(payload$cache_entry)) {
            cache_set(solution_cache, payload$key, payload$cache_entry)
          }
        }
        .semantica_record_esem_payloads(
          evaluation_broker, evaluation_payloads, batch_plan$jobs_started,
          keys = batch_plan$keys, cached = batch_plan$cached,
          coalesced_requests = max(0L, length(batch_plan$request_keys) - length(batch_plan$keys)),
          stage = "search"
        )
        initial_request_scores <- vapply(
          evaluation_payloads[batch_plan$request_to_evaluation],
          function(x) x$score,
          numeric(1L)
        )
        if (
          identical(esem_failure_policy, "stop") &&
          isTRUE(model_info$fast_esem) &&
          length(initial_request_scores) > 0L &&
          !any(is.finite(initial_request_scores))
        ) {
          retry_positions <- which(!vapply(
            evaluation_payloads, function(x) is.finite(x$score), logical(1L)
          ))
          retry_payloads <- vector("list", length(retry_positions))
          for (rp_i in seq_along(retry_positions)) {
            position <- retry_positions[[rp_i]]
            retry_payloads[[rp_i]] <- eval_esem_payload(
              ant_solutions[[evaluation_candidates[position]]],
              task_seed = task_seeds[position],
              force_full_esem = TRUE,
              force_esem_refit = TRUE
            )
          }
          for (payload in retry_payloads) {
            if (!is.null(payload$key) && !is.null(payload$cache_entry)) {
              cache_set(solution_cache, payload$key, payload$cache_entry)
            }
          }
          .semantica_record_esem_retry_payloads(
            evaluation_broker,
            retry_payloads,
            keys = batch_plan$keys[retry_positions],
            stage = "search_full_retry"
          )
          recovered <- sum(vapply(retry_payloads, function(x) is.finite(x$score), logical(1L)))
          esem_full_retry_records[[length(esem_full_retry_records) + 1L]] <- list(
            iteration = iteration,
            attempted = length(retry_payloads),
            recovered = recovered
          )
          evaluation_payloads[retry_positions] <- retry_payloads
          if (isTRUE(verbose)) {
            cat(sprintf(
              "  ESEM full-solver retry after all fast search fits failed: recovered %d/%d candidate(s).\n",
              recovered, length(retry_payloads)
            ))
          }
        }
        evaluation_now <- .semantica_evaluation_snapshot(evaluation_broker)
        esem_attempts <- evaluation_now$esem_fits_started
        esem_successes <- evaluation_now$esem_fits_admissible
        esem_failures <- evaluation_now$esem_fits_failed
        evaluation_ok <- vapply(
          evaluation_payloads, function(x) is.finite(x$score), logical(1L)
        )
        esem_failed <- sum(!evaluation_ok & batch_plan$jobs_started)

        # Fan each unique evaluation back to every original ant request. This
        # preserves the optimizer's duplicate-ant weighting while still doing
        # at most one expensive fit for each canonical candidate key.
        esem_candidates <- batch_plan$request_indices
        esem_payloads <- evaluation_payloads[batch_plan$request_to_evaluation]
        canonical_esem_vals <- vapply(esem_payloads, function(x) x$score, numeric(1L))
        esem_vals <- canonical_esem_vals
        search_reliability <- if (esem_attempts > 0L) esem_successes / esem_attempts else 1
        checkpoint_esem_weight <- .semantica_esem_reliability_weight(
          esem_weight, esem_successes, esem_attempts
        )
        ok_canonical <- is.finite(canonical_esem_vals)
        if (any(ok_canonical) && checkpoint_esem_weight < esem_weight) {
          for (ii in which(ok_canonical)) {
            v <- ant_solutions[[esem_candidates[[ii]]]]
            esem_vals[[ii]] <- fit.function.v2(
              v, run_esem_now = TRUE, effective_esem_weight = checkpoint_esem_weight,
              run_pfa_now = requested_pfa_search, solution_cache = solution_cache,
              solution_history_env = NULL
            )
          }
        }
        esem_search_reliability_history[[length(esem_search_reliability_history) + 1L]] <- data.frame(
          iteration = iteration, attempted = esem_attempts, admissible = esem_successes,
          admissibility_rate = search_reliability, base_weight = esem_weight,
          effective_weight = checkpoint_esem_weight, stringsAsFactors = FALSE
        )
        errors_now <- vapply(
          evaluation_payloads,
          function(x) x$error %||% NA_character_,
          character(1L)
        )
        errors_now <- errors_now[!is.na(errors_now) & nzchar(errors_now)]
        if (length(errors_now) > 0L) esem_error_log <- unique(c(esem_error_log, errors_now))
        ok_esem <- is.finite(esem_vals)
        checkpoint_elapsed <- proc.time()[["elapsed"]] - checkpoint_started
        esem_search_seconds <- esem_search_seconds + checkpoint_elapsed
        checkpoint_counts <- .semantica_esem_checkpoint_telemetry(batch_plan, ok_esem)
        esem_coverage[[length(esem_coverage) + 1L]] <- cbind(iteration = iteration, as.data.frame(checkpoint_counts))
        if (verbose) {
          cat(sprintf(
            paste0(
              "  ESEM checkpoint %d | requests=%d | unique=%d | workers=%d | ",
              "cache_hits=%d | coalesced=%d | new_fits=%d | admissible_requests=%d | ESEM_weight=%.3f | elapsed=%.1fs\n"
            ),
            iteration, checkpoint_counts$requests, checkpoint_counts$unique_candidates,
            if (is.null(cl)) 1L else length(cl),
            checkpoint_counts$cache_hits, checkpoint_counts$coalesced_requests,
            checkpoint_counts$new_fits, checkpoint_counts$admissible_requests,
            checkpoint_esem_weight, checkpoint_elapsed
          ))
          cat(sprintf("    Form coverage: %d distinct requested; %d cached failed; %d new fits.\n",
            checkpoint_counts$unique_candidates, checkpoint_counts$cached_failed_forms, checkpoint_counts$new_fits))
        }
        if (!is.null(solution_history_env) && history_mode == "full") {
          for (i in seq_along(esem_payloads)) {
            payload <- esem_payloads[[i]]
            entry <- payload$cache_entry %||% list()
            .semantica_history_append(solution_history_env, list(
              key = payload$key,
              sem_score = entry$sem_score %||% NA_real_,
              pfa_score = entry$pfa_score %||% NA_real_,
              search_score = entry$search_score %||% proposal_objectives[esem_candidates[i]],
              esem_score = if (ok_esem[i]) entry$esem_score %||% NA_real_ else NA_real_,
              guard_penalty = entry$guard_penalty %||% NA_real_,
              total = if (ok_esem[i]) payload$score else NA_real_,
              stage = "esem_guided",
              converged = ok_esem[i],
              error = payload$error
            ))
          }
        }
        if (any(ok_esem)) {
          esem_checkpoint_successes <- esem_checkpoint_successes + 1L
          score_stage <- "esem_guided"
          search_guidance_status <- if (isTRUE(esem_had_temporary_fallback)) {
            "esem_guided_with_checkpoint_fallbacks"
          } else {
            "esem_guided"
          }
          successful_ix <- esem_candidates[ok_esem]
          scored_solutions <- ant_solutions[successful_ix]
          scored_objectives <- esem_vals[ok_esem]
          esem_entries <- lapply(seq_along(successful_ix), function(i) {
            cache_entry <- cache_get(
              solution_cache, make_solution_key(ant_solutions[[successful_ix[i]]])
            ) %||% list()
            list(
              vec = ant_solutions[[successful_ix[i]]],
              semantic_score = cache_entry$sem_score %||% NA_real_,
              pfa_score = cache_entry$pfa_score %||% NA_real_,
              proposal_score = cache_entry$search_score %||% -Inf,
              esem_score = cache_entry$esem_score %||% NA_real_,
              guard_penalty = cache_entry$guard_penalty %||% NA_real_,
              esem_guided_score = canonical_esem_vals[ok_esem][i],
              runtime_guided_score = scored_objectives[i],
              runtime_esem_weight = checkpoint_esem_weight,
              iteration = iteration,
              score_type = "esem_guided",
              score_schema = esem_score_schema
            )
          })
          elite_archives$esem <- update_elite_archive(
            elite_archives$esem, esem_entries, elite_k,
            rank_field = "esem_guided_score", score_schema = esem_score_schema
          )
          archive_states$esem <- .semantica_update_archive_state(
            archive_states$esem, elite_archives$esem
          )
          if (identical(psychometric_guard_action, "final_constraint")) {
            guard_entries <- lapply(seq_along(successful_ix), function(i) {
              cache_entry <- cache_get(
                solution_cache, make_solution_key(ant_solutions[[successful_ix[i]]])
              ) %||% list()
              list(
                vec = ant_solutions[[successful_ix[i]]],
                proposal_score = cache_entry$search_score %||% -Inf,
                guard_penalty = cache_entry$guard_penalty %||% NA_real_,
                guard_diagnostics = cache_entry$guard_diagnostics %||% NULL,
                guard_violation = cache_entry$guard_violation %||% NULL,
                iteration = iteration,
                score_type = "guard_feasibility",
                score_schema = "guard-feasibility-v1"
              )
            })
            elite_archives$guard <- .semantica_update_guard_archive(
              elite_archives$guard, guard_entries, elite_k
            )
            archive_states$guard <- .semantica_update_archive_state(
              archive_states$guard, elite_archives$guard
            )
          }
        } else if (identical(esem_failure_policy, "stop")) {
          first_error <- if (length(esem_error_log) > 0L) esem_error_log[1L] else "no converged ESEM solution"
          failure_summary <- .semantica_esem_failure_summary(evaluation_payloads)$text
          if (nzchar(failure_summary)) {
            first_error <- paste0(first_error, " Failure summary: ", failure_summary)
          }
          stop(sprintf(
            "Search-time ESEM failed for all %d candidate solutions at iteration %d. First failure: %s. No ESEM-guided ACO result was produced.",
            length(esem_candidates), iteration, first_error
          ))
        } else {
          # `semantic_fallback` is checkpoint-local: score this iteration using
          # semantic/PFA evidence but keep ESEM enabled for later, genuinely new
          # candidates. A single failed checkpoint is not evidence that every
          # future candidate will be inadmissible.
          esem_checkpoint_failures <- esem_checkpoint_failures + 1L
          esem_had_temporary_fallback <- TRUE
          search_guidance_status <- if (requested_pfa_search) {
            "pfa_checkpoint_fallback"
          } else {
            "semantic_checkpoint_fallback"
          }
          score_stage <- if (do_pfa && requested_pfa_search) "pfa_guided" else "semantic"
          scored_solutions <- ant_solutions
          scored_objectives <- proposal_objectives
        }
      }
    }

    if (!is.null(reference_context) && length(reference_state$entries)) {
      scored_solutions <- lapply(reference_state$entries, `[[`, "vec")
      scored_objectives <- rep(1, length(scored_solutions))
      score_stage <- "reference"
    }
    n_failed <- sum(!is.finite(scored_objectives))
    if (do_esem) esem_failures <- evaluation_broker$esem_fits_failed
    scored_objectives[!is.finite(scored_objectives)] <- -1e6

    best_ant_idx <- which.max(scored_objectives)
    best_ant_obj <- scored_objectives[best_ant_idx]
    best_ant_vec <- scored_solutions[[best_ant_idx]]
    if (!is.null(solution_history_env) && history_mode == "summary") {
      best_entry <- cache_get(solution_cache, make_solution_key(best_ant_vec)) %||% list()
      .semantica_history_append(solution_history_env, list(
        key = make_solution_key(best_ant_vec),
        sem_score = best_entry$sem_score %||% NA_real_,
        pfa_score = best_entry$pfa_score %||% NA_real_,
        search_score = best_entry$search_score %||% NA_real_,
        esem_score = best_entry$esem_score %||% NA_real_,
        guard_penalty = best_entry$guard_penalty %||% NA_real_,
        total = best_ant_obj,
        stage = paste0(score_stage, "_iteration"),
        converged = if (identical(score_stage, "esem_guided")) is.finite(best_entry$esem_score %||% NA_real_) else NA,
        iteration = iteration
      ))
    }
    run_counter <- run_counter + 1L
    benchmark <- best_stage_obj[[score_stage]] %||% -Inf
    improved <- best_ant_obj > benchmark
    if (!is.null(reference_context)) improved <- reference_state$changed
    if (improved) {
      best_stage_obj[[score_stage]] <- best_ant_obj
      if (identical(score_stage, "esem_guided") || !requested_esem_search) {
        best_vector <- best_ant_vec
      }
      if (verbose) {
        sel_items <- item.vector[best_ant_vec == 1L]
        cos_sub <- tryCatch(extract_similarity_submatrix(cosine_sim_matrix, sel_items), error = function(e) NULL)
        sem_idx <- if (!is.null(cos_sub)) {
          fa <- item.factor.lookup[sel_items]
          compute_semantic_sim_index_v2(
            cos_sub, sel_items, fa, factors,
            model_info$redundancy_threshold, model_info$sigmoid_center, model_info$sigmoid_steepness,
            within_similarity_target = model_info$within_similarity_target,
            within_similarity_band = model_info$within_similarity_band,
            expected_factor_relations = model_info$expected_factor_relations,
            nomological_weight = model_info$nomological_weight %||% 0,
            semantic_objective_mode = model_info$semantic_objective_mode %||% "relative_conservative",
            semantic_reference = model_info$semantic_reference,
            semantic_cohesion_guard = model_info$semantic_cohesion_guard
          )$raw_index
        } else NA_real_
        cached_best <- cache_get(solution_cache, make_solution_key(best_ant_vec))
        label_obj <- best_stage_obj[[score_stage]]
        semraw_text <- if (!is.na(sem_idx)) {
          .semantica_format_progress_number(sem_idx, digits = 4L)
        } else {
          "NA"
        }
        cat(sprintf("Run %3d | * NEW %s BEST * | Score: %.4f | SemLoss (lower=better): %s | rho=%.3f | H=%.3f\n",
                    run_counter, toupper(.semantica_search_reporting(!is.null(.content_policy),
                      run_esem_during_search, run_pfa_during_search, stage = score_stage)$stage), label_obj,
                    semraw_text, rho, ph_entropy))
        if (!is.null(cached_best) && !is.null(cached_best$fit_result) && !is.null(cached_best$fit_result$score_decomp)) {
          d <- cached_best$fit_result$score_decomp
          if (!is.null(d$continuous_utility)) {
            cat(sprintf("         Sem=%.4f | Utility=%s | ESEM_score=%.4f\n",
              cached_best$sem_score, d$score_mode, d$final_score))
          } else if (identical(d$dimensionality_mode %||% "", "unidimensional")) {
            cat(sprintf("         Sem=%.4f | CFI_s=%.3f | RMSEA_s=%.3f | SRMR_s=%.3f | AVE_s=%.3f | LQ=%.3f | HTMT_pen=N/A | ESEM_score=%.4f\n", cached_best$sem_score, d$cfi_s, d$rmsea_s, d$srmr_s, d$ave_score, d$loading_quality, d$final_score))
          } else {
            cat(sprintf("         Sem=%.4f | CFI_s=%.3f | RMSEA_s=%.3f | SRMR_s=%.3f | AVE_s=%.3f | LQ=%.3f | HTMT_pen=%.3f | ESEM_score=%.4f\n", cached_best$sem_score, d$cfi_s, d$rmsea_s, d$srmr_s, d$ave_score, d$loading_quality, d$htmt_penalty, d$final_score))
          }
        }
      }
    } else if (verbose && iteration %% 5L == 0L) {
      report <- .semantica_search_reporting(!is.null(.content_policy), run_esem_during_search,
        run_pfa_during_search, stage = score_stage, interval = esem_interval)
      cat(sprintf("Run %3d | Stage: %-11s | Best: %.4f | Pat: %d/%d | rho=%.3f | H=%.3f | %s | Fail: %d/%d\n",
                  run_counter, report$stage, best_ant_obj, patience, search_patience,
                  rho, ph_entropy, report$cadence, n_failed, length(scored_objectives)))
    }

    pheromone <- if (!is.null(reference_context)) .semantica_reference_pheromone(
      pheromone, reference_state$entries, rho) else update_pheromone(pheromone,
        scored_solutions, scored_objectives, rho, length(scored_solutions), pheromone_update)
    pheromone_pressure[[length(pheromone_pressure) + 1L]] <- cbind(iteration = iteration,
      .semantica_form_pressure(scored_solutions, scored_objectives))
    valid_obj <- scored_objectives[scored_objectives > -1e5]
    top5_mean <- if (length(valid_obj) >= 5L) mean(sort(valid_obj, decreasing = TRUE)[1:5]) else mean(valid_obj)
    recent_tops[[score_stage]] <- c(recent_tops[[score_stage]], top5_mean)
    if (length(recent_tops[[score_stage]]) > stagnation_window) {
      recent_tops[[score_stage]] <- tail(recent_tops[[score_stage]], stagnation_window)
    }
    stagnated <- (length(recent_tops[[score_stage]]) >= stagnation_window) &&
      (diff(range(recent_tops[[score_stage]])) < 0.001)
    if (!is.null(reference_context)) stagnated <- FALSE

    if (!improved || stagnated) patience <- patience + 1L else patience <- 0L

    semantic_ready <- archive_states$semantic$stable_count >= archive_stable_window
    pfa_ready <- !requested_pfa_search || (
      pfa_checkpoint_successes >= min_successful_pfa_checkpoints &&
        archive_states$pfa$stable_count >= structural_archive_stable_window
    )
    esem_ready <- !run_esem_during_search || (
      esem_checkpoint_successes >= min_successful_esem_checkpoints &&
        archive_states$esem$stable_count >= structural_archive_stable_window
    )
    if (is.null(reference_context) && semantic_ready && pfa_ready && esem_ready) {
      termination_reason <- "evidence_archives_stable"
      if (verbose) {
        cat(sprintf(
          paste0(
            "\n  [STOP] Eligible evidence archives stabilized: semantic=%d; ",
            "PFA=%d/%d checkpoints; ESEM=%d/%d checkpoints. ",
            "Terminated by stability heuristic; global optimality is not established.\n"
          ),
          archive_states$semantic$stable_count,
          pfa_checkpoint_successes, min_successful_pfa_checkpoints,
          esem_checkpoint_successes, min_successful_esem_checkpoints
        ))
      }
      break
    }
  }
  if (identical(termination_reason, "patience_exhausted") && iteration >= max_total_iter && patience < search_patience) {
    termination_reason <- "max_total_iter_reached"
    if (verbose) cat(sprintf("\n  [STOP] Reached the hard ACO iteration ceiling (%s).\n", as.character(max_total_iter)))
  } else if (identical(termination_reason, "patience_exhausted") && patience >= search_patience) {
    if (verbose) {
      cat(sprintf(
        "\n  [STOP] Search patience exhausted (%d/%d) after %d iteration(s); global optimality is not established.\n",
        patience, search_patience, iteration
      ))
    }
  }
  aco_search_seconds <- proc.time()[["elapsed"]] - search_started
  search_evidence <- .semantica_search_evidence(requested_pfa_search, requested_esem_search, run_esem_during_search,
    pfa_checkpoint_successes, pfa_search_iterations, esem_checkpoint_successes,
    esem_checkpoint_successes + esem_checkpoint_failures,
    min_successful_pfa_checkpoints, min_successful_esem_checkpoints, termination_reason)
  esem_coverage <- if (length(esem_coverage)) do.call(rbind, esem_coverage) else data.frame()
  pheromone_pressure <- if (length(pheromone_pressure)) do.call(rbind, pheromone_pressure) else data.frame()
  finalization_started <- proc.time()[["elapsed"]]
  final_timing <- list()
  final_parallel_fallbacks <- list()
  .record_final_timing <- function(name, expr) {
    started <- proc.time()[["elapsed"]]
    on.exit({
      final_timing[[name]] <<- (final_timing[[name]] %||% 0) +
        (proc.time()[["elapsed"]] - started)
    }, add = TRUE)
    force(expr)
  }
  record_final_parallel_fallback <- function(stage, error, n_tasks) {
    message <- conditionMessage(error)
    final_parallel_fallbacks[[length(final_parallel_fallbacks) + 1L]] <<- list(
      stage = stage,
      n_tasks = suppressWarnings(as.integer(n_tasks[1L])),
      message = message
    )
    if (isTRUE(verbose)) {
      cat(sprintf(
        "  Final %s parallel dispatch failed; retrying %d task(s) serially. First error: %s\n",
        stage, as.integer(n_tasks[1L]), message
      ))
    }
    stop_search_cluster()
    invisible(NULL)
  }

  active_archive_tracks <- c(
    if (identical(psychometric_guard_action, "final_constraint")) "guard" else character(0L),
    "semantic",
    if (requested_pfa_search) "pfa" else character(0L),
    if (run_esem_during_search) "esem" else character(0L)
  )
  elite_archive <- .semantica_stratified_finalists(
    elite_archives, active_archive_tracks, budget = elite_k
  )
  if (retain_initial && length(elite_archive) && identical(initial_proposal$status, "injected") &&
      is.finite(initial_proposal$proposal_score) &&
      !any(vapply(elite_archive, function(e)
        setequal(item.vector[e$vec == 1L], initial_proposal$items), logical(1L)))) {
    last <- length(elite_archive)
    initial_proposal$displaced_items <- item.vector[elite_archive[[last]]$vec == 1L]
    elite_archive[[last]] <- list(
      vec = stats::setNames(as.integer(item.vector %in% initial_proposal$items), item.vector),
      iteration = 1L, score_type = "initial_proposal", source_tracks = "initial_proposal"
    )
  }
  if (!is.null(reference_context)) elite_archive <- reference_state$entries
  if (!is.null(witness_vector)) {
    index <- which(vapply(elite_archive, function(e)
      identical(make_solution_key(e$vec), make_solution_key(witness_vector)), logical(1L)))
    if (!length(index)) {
      elite_archive[[length(elite_archive) + 1L]] <- list(vec = witness_vector,
        iteration = 1L, score_type = "content_witness", source_tracks = "content_review")
      index <- length(elite_archive)
    }
    elite_archive[[index[1L]]]$protected <- TRUE
  }

  if (length(elite_archive) == 0L) {
    if (!is.null(.theory_run)) .semantica_abort(
      "No comparable elite solutions were available within the registered search budget.",
      subclass = "semantica_error_theory_search_unresolved")
    stop("No comparable elite solutions were available for final evaluation. Increase the search budget or inspect ESEM checkpoint failures.")
  }
  if (!is.null(.theory_run)) .theory_run$archive_input <- lapply(elite_archive,
    function(entry) item.vector[entry$vec == 1L])

  if (!is.null(.content_policy)) {
    search_guidance_status <- "content_first"
  } else if (run_esem_during_search) {
    search_guidance_status <- if (esem_successes > 0L) {
      if (esem_checkpoint_failures > 0L) "esem_guided_with_checkpoint_fallbacks" else "esem_guided"
    } else if (requested_pfa_search) {
      "pfa_fallback_no_admissible_search_esem"
    } else {
      "semantic_fallback_no_admissible_search_esem"
    }
  } else if (requested_esem_search && requested_pfa_search) {
    search_guidance_status <- "pfa_guided_esem_calibration_unavailable"
  } else if (requested_esem_search) {
    search_guidance_status <- "semantic_only_esem_calibration_unavailable"
  } else if (requested_pfa_search) {
    search_guidance_status <- "pfa_guided"
  } else {
    search_guidance_status <- "semantic_only_requested"
  }

  if (verbose) {
    cat("\n============================================================\n")
    cat("PHASE 3 -- FINAL EVALUATION\n")
    cat("============================================================\n")
    cat(sprintf("  Finalizing %d unique evidence-stratified candidates from %d iterations; admissible unique search ESEM fits: %d/%d.\n",
                length(elite_archive), iteration, esem_attempts - esem_failures,
                esem_attempts))
    cat(sprintf(
      "  Archive tracks    : guard=%d | semantic=%d | PFA=%d | ESEM=%d\n",
      length(elite_archives$guard),
      length(elite_archives$semantic), length(elite_archives$pfa), length(elite_archives$esem)
    ))
    cat(sprintf("  Search guidance   : %s\n", search_guidance_status))
    for (i in which(search_evidence$tracks$active)) {
      track <- search_evidence$tracks[i, ]
      cat(sprintf("  %s evidence: %d/%d successful checkpoints; archive-stop minimum %d [%s].\n",
        track$track, track$successful_checkpoints, track$attempted_checkpoints,
        track$minimum_for_archive_stop, track$state))
    }
    if (!is.null(.content_policy)) {
      cat("  Final phase order: content-first archive decision, then descriptive selected-form internal ESEM.\n")
    } else if (requested_esem_search && esem_weight > 0) {
      cat("  Final phase order: full-ESEM refit each archived candidate; use admissible ESEM-guided reranking when available, otherwise apply the explicitly requested semantic/PFA fallback.\n")
    } else {
      cat("  Final phase order: rerank archived candidates with the active semantic/PFA objective, then run requested post-selection diagnostics.\n")
    }
  }

  .evaluate_archive_solution <- .semantica_make_archive_evaluator(
    .semantica_archive_context(environment()))

  # Evaluate each archived candidate at most once. Full ESEM refits are one of
  # the most expensive finalization steps; retaining their payloads avoids a
  # duplicate refit when fallback selection later chooses an inadmissible
  # candidate by its semantic/PFA proposal score.
  .evaluate_archive_worker <- function(entry) {
    # Local closures serialize their namespace by name. Resolve helpers through
    # the current worker exports even when its installed package is older.
    evaluator <- .evaluate_archive_solution
    context <- new.env(parent = environment(evaluator))
    helpers <- environment(get("extract_and_score_esem", envir = .GlobalEnv, inherits = FALSE))
    for (name in ls(helpers, all.names = TRUE)) context[[name]] <- get(name, helpers, inherits = FALSE)
    environment(evaluator) <- context
    evaluator(entry)
  }
  archive_evaluations <- .record_final_timing("archive_refit_seconds", {
    if (final_fit_pruning) {
      incumbent <- -Inf
      lapply(elite_archive, function(entry) {
        entry$incumbent <- incumbent
        value <- .evaluate_archive_solution(entry)
        if (is.finite(value$score)) incumbent <<- max(incumbent, value$score)
        value
      })
    } else if (!is.null(cl) && length(elite_archive) > 1L) {
      .semantica_par_lapply_lb_or_serial(
        cl, elite_archive, .evaluate_archive_worker,
        serial_fun = .evaluate_archive_solution,
        on_parallel_error = function(error) {
          record_final_parallel_fallback("archive-refit", error, length(elite_archive))
        }
      )
  } else {
      lapply(elite_archive, .evaluate_archive_solution)
    }
  })
  .record_archive_evaluation <- function(evaluated) {
    if (isTRUE(evaluated$archive_esem_fit_started)) {
      .semantica_record_archive_esem_fit(evaluation_broker)
    }
    event <- evaluated$archive_esem_event
    if (!is.null(event)) {
      .semantica_append_esem_event(
        evaluation_broker, stage = event$stage,
        candidate_key = event$candidate_key, cache_hit = event$cache_hit,
        elapsed_seconds = event$elapsed_seconds, fit_result = event$fit_result,
        error = event$error, fallback_used = event$fallback_used
      )
    }
    evaluated$archive_esem_fit_started <- NULL
    evaluated$archive_esem_event <- NULL
    evaluated
  }
  archive_evaluations <- lapply(archive_evaluations, .record_archive_evaluation)
  archive_final_scores <- vapply(archive_evaluations, function(evaluated) {
    evaluated$score %||% -Inf
  }, numeric(1L))

  archive_selection_mode <- if (!is.null(.content_policy)) {
    "content_first"
  } else if (!requested_esem_search || esem_weight <= 0) {
    if (pfa_mode == "objective" && pfa_weight > 0) "pfa_semantic_guided" else "semantic_only"
  } else {
    if (identical(final_selection_mode, "pareto")) "pareto_esem_guided" else "esem_guided"
  }
  pareto_archive <- NULL
  hard_guard_repair_pending <- FALSE
  if (!any(is.finite(archive_final_scores))) {
    if (identical(psychometric_guard_action, "final_constraint")) {
      repair_seed <- if (isTRUE(final_structure_repair)) {
        .semantica_guard_repair_seed(archive_evaluations)
      } else NULL
      if (!is.null(repair_seed)) {
        # Preserve every archived candidate for diagnostics, but place the best
        # admissible guard-failing seed first for the bounded repair pass.
        ord_final <- c(repair_seed$index, setdiff(seq_along(elite_archive), repair_seed$index))
        elite_archive <- elite_archive[ord_final]
        archive_evaluations <- archive_evaluations[ord_final]
        archive_final_scores <- archive_final_scores[ord_final]
        best_archive_idx <- 1L
        best_archive_evaluation <- archive_evaluations[[best_archive_idx]]
        hard_guard_repair_pending <- TRUE
        archive_selection_mode <- "guard_repair_pending"
        search_guidance_status <- archive_selection_mode
      } else {
        failed_guards <- lapply(archive_evaluations, function(x) x$guard_diagnostics %||% NULL)
        guard_failure_summary <- .semantica_guard_failure_summary(archive_evaluations)
        best_violation <- guard_failure_summary$best %||% list()
        cond <- structure(
          list(
            message = paste(
              "No archived candidate satisfied the declared final psychometric",
              "guardrails, and no admissible full-ESEM archive candidate was",
              "available as a bounded repair seed. Inspect the archived fit,",
              "content and pool diagnostics before changing the design.",
              sprintf(
                "Best archived candidate: %d active criterion violation(s), total normalized violation %s.",
                as.integer(best_violation$n_failed %||% NA_integer_),
                if (is.finite(best_violation$total %||% NA_real_)) sprintf("%.3f", best_violation$total) else "unavailable"
              )
            ),
            call = NULL,
            psychometric_guard_action = psychometric_guard_action,
            guard_diagnostics = failed_guards,
            guard_failure_summary = guard_failure_summary,
            archive_evaluations = archive_evaluations,
            archive_item_ids = lapply(elite_archive, function(entry) item.vector[entry$vec == 1L]),
            archive_factor_assignment = item.factor.lookup,
            dfi_calibration_path = dfi_calibration_path,
            failure_stage = "structural_guard",
            evaluation_telemetry = .semantica_evaluation_snapshot(evaluation_broker),
            esem_error_log = esem_error_log,
            termination_reason = termination_reason, total_iterations = iteration,
            max_total_iter = max_total_iter, max_esem_fits = max_esem_fits,
            search_parallel_recoveries = search_parallel_recoveries,
            search_parallel_fallbacks = search_parallel_fallbacks,
            final_parallel_fallbacks = final_parallel_fallbacks
          ),
          class = c(
            "semantica_error_no_admissible_solution",
            "semantica_error_structural_guard", "error", "condition"
          )
        )
        stop(cond)
      }
    } else if (identical(esem_failure_policy, "stop")) {
      stop(
        paste(
          "No archived solution produced an admissible full-ESEM refit for",
          "final ESEM-guided selection. Inadmissible fits were excluded."
        ),
        call. = FALSE
      )
    }
    if (!hard_guard_repair_pending) {
      # Explicit fallback: all archived candidates were given a full ESEM chance.
      # Select the strongest semantic/PFA proposal and reuse that candidate's
      # already-computed inadmissible ESEM payload for transparent diagnostics.
      proposal_scores <- vapply(archive_evaluations, function(x) {
        value <- suppressWarnings(as.numeric(x$proposal_score %||% -Inf))
        if (length(value) != 1L || !is.finite(value)) -Inf else value
      }, numeric(1L))
      if (!any(is.finite(proposal_scores))) {
        stop("No archived solution had a finite semantic/PFA proposal score.", call. = FALSE)
      }
      ord_final <- order(proposal_scores, decreasing = TRUE, na.last = TRUE)
      elite_archive <- elite_archive[ord_final]
      archive_evaluations <- archive_evaluations[ord_final]
      archive_final_scores <- proposal_scores[ord_final]
      best_archive_idx <- 1L
      best_archive_evaluation <- archive_evaluations[[best_archive_idx]]
      archive_selection_mode <- if (requested_pfa_search) {
        "pfa_fallback_no_admissible_archive_esem"
      } else {
        "semantic_fallback_no_admissible_archive_esem"
      }
      search_guidance_status <- archive_selection_mode
    }
  } else {
    finite_idx <- which(is.finite(archive_final_scores))
    if (identical(final_selection_mode, "pareto") && requested_esem_search && esem_weight > 0) {
      pareto_choice <- .semantica_choose_pareto_archive(archive_evaluations[finite_idx])
      chosen_original <- finite_idx[[pareto_choice$index]]
      front_original <- finite_idx[pareto_choice$front]
      pareto_archive <- pareto_choice$metrics
      pareto_archive$archive_index <- finite_idx[pareto_archive$archive_index]
      pareto_archive$pareto_front <- pareto_archive$archive_index %in% front_original
      pareto_archive$selected <- pareto_archive$archive_index == chosen_original
      pareto_archive$selection_policy <- paste(
        "Pareto front over semantic separation, facet coverage, redundancy control,",
        "pool-relative preservation of within-factor similarity mean/dispersion,",
        "continuous structural-guard attainment, and ESEM fit.",
        "The legacy single choice among nondominated candidates uses the already configured",
        "scalar decision utility; the full Pareto portfolio is retained for inspection."
      )
      scalar_order <- order(archive_final_scores, decreasing = TRUE, na.last = TRUE)
      ord_final <- c(chosen_original, setdiff(scalar_order, chosen_original))
      elite_archive <- elite_archive[ord_final]
      archive_evaluations <- archive_evaluations[ord_final]
      archive_final_scores <- archive_final_scores[ord_final]
      # Keep diagnostic archive indices aligned to the reordered finalist list.
      remap <- match(pareto_archive$archive_index, ord_final)
      pareto_archive$archive_index <- remap
      best_archive_idx <- 1L
      best_archive_evaluation <- archive_evaluations[[best_archive_idx]]
      archive_selection_mode <- "pareto_esem_guided"
    } else {
      ord_final <- order(archive_final_scores, decreasing = TRUE, na.last = TRUE)
      elite_archive <- elite_archive[ord_final]
      archive_evaluations <- archive_evaluations[ord_final]
      archive_final_scores <- archive_final_scores[ord_final]
      best_archive_idx <- 1L
      best_archive_evaluation <- archive_evaluations[[best_archive_idx]]
    }
  }

  empty_repair_swaps <- data.frame(
    step = integer(),
    factor = character(),
    removed_item = character(),
    added_item = character(),
    previous_score = numeric(),
    new_score = numeric(),
    delta = numeric(),
    previous_guard_violation = numeric(),
    new_guard_violation = numeric(),
    guard_violation_delta = numeric(),
    stringsAsFactors = FALSE
  )
  final_structure_repair_diagnostics <- list(
    enabled = final_structure_repair,
    attempted = FALSE,
    accepted_swaps = 0L,
    evaluated_swaps = 0L,
    max_seconds = final_structure_repair_max_seconds,
    max_evals = final_structure_repair_max_evals,
    prefilter_top_k = final_structure_repair_prefilter_top_k,
    surrogate_policy = paste(
      "loading_risk + cross_loading_risk + PFA_margin_risk + semantic_heuristic_gain;",
      "interleave surrogate-ranked proposals across structurally deficient factors; widen stalled exact-fit batches within existing budgets"
    ),
    candidate_policy = "facet-feasible replacements before heuristic cap; active guard targets; interleave factors and selected-item targets",
    feasible_proposals = 0L,
    targets_without_feasible_swaps = 0L,
    prefilter_discarded = 0L,
    budget_discarded = 0L,
    scope = "Bounded proposal search; failure does not establish pool-wide infeasibility.",
    auto_skip_infeasible = final_structure_repair_auto_skip_infeasible,
    infeasible_factors = repair_infeasible_factors,
    time_budget_exhausted = FALSE,
    eval_budget_exhausted = FALSE,
    swap_limit_reached = FALSE,
    rounds = data.frame(),
    swaps = empty_repair_swaps,
    reason = if (final_structure_repair) "not_attempted" else "disabled"
  )

  .rank_repair_targets <- function(evaluation, current_vector) {
    selected <- item.vector[current_vector == 1L]
    item_diag <- evaluation$esem_result$structure_diagnostics$item_diagnostics %||% NULL
    if (!is.data.frame(item_diag) || !nrow(item_diag)) {
      return(structure(character(0), reason = "missing_item_structure_diagnostics"))
    }
    item_diag <- item_diag[item_diag$ID %in% selected, , drop = FALSE]
    if (!nrow(item_diag)) {
      return(structure(character(0), reason = "selected_items_missing_from_structure_diagnostics"))
    }
    primary <- suppressWarnings(as.numeric(item_diag$primary_loading))
    cross <- suppressWarnings(as.numeric(item_diag$max_cross_loading))
    primary_floor <- psychometric_guard_min_loading %||% 0.40
    cross_limit <- psychometric_guard_max_cross_loading %||% 0.30
    risk <- rep(0, nrow(item_diag))
    risk <- risk + pmax(primary_floor - primary, 0, na.rm = FALSE) /
      max(primary_floor, .Machine$double.eps)
    if (is.finite(cross_limit)) {
      risk <- risk + pmax(cross - cross_limit, 0, na.rm = FALSE) /
        max(1 - cross_limit, 0.05)
    }
    simple <- item_diag$simple_structure
    risk <- risk + ifelse(is.na(simple), 0, ifelse(simple, 0, 1))
    dominant_mismatch <- !is.na(item_diag$dominant_factor) &
      !is.na(item_diag$assigned_factor) &
      item_diag$dominant_factor != item_diag$assigned_factor
    risk <- risk + ifelse(dominant_mismatch, 1, 0)
    if (is.finite(pfa_max_abs_loading) &&
        isTRUE(evaluation$pfa_result$available) &&
        is.matrix(evaluation$pfa_result$loadings)) {
      pfa_load <- abs(evaluation$pfa_result$loadings)
      common <- intersect(item_diag$ID, rownames(pfa_load))
      if (length(common)) {
        pfa_peak <- apply(pfa_load[common, , drop = FALSE], 1L, max, na.rm = TRUE)
        pfa_excess <- pmax(pfa_peak - pfa_max_abs_loading, 0) /
          max(1 - pfa_max_abs_loading, 0.05)
        risk[match(common, item_diag$ID)] <- risk[match(common, item_diag$ID)] + pfa_excess
      }
    }
    risk[!is.finite(risk)] <- 0
    guard_failed <- isFALSE(evaluation$guard_diagnostics$passed %||% TRUE)
    guard_violation <- evaluation$guard_violation %||%
      .semantica_guard_violation(evaluation$guard_diagnostics)
    failed_criteria <- guard_violation$criteria %||% data.frame()
    global_loading_failure <- is.data.frame(failed_criteria) && nrow(failed_criteria) && any(
      failed_criteria$constraint_active & failed_criteria$violation > 0 &
        failed_criteria$criterion %in% c(
          "ave", "loading_quality", "min_primary_loading", "primary_ge_50"
        )
    )
    if (guard_failed && global_loading_failure) {
      # Use the resolved failed criteria, not unrelated descriptive risks.
      # A joint factor fit can improve by replacing ANY item in a deficient
      # factor, including one whose individual loading already passes.
      failed <- failed_criteria[which(failed_criteria$constraint_active &
        failed_criteria$violation > 0), , drop = FALSE]
      targets <- rep(FALSE, nrow(item_diag))
      for (i in seq_len(nrow(failed))) {
        threshold <- failed$threshold[[i]]
        affected <- switch(failed$criterion[[i]],
          ave = {
            fa <- evaluation$esem_result$factor_ave
            if (length(fa) && !is.null(names(fa)) && all(is.finite(fa)))
              item_diag$assigned_factor %in% names(fa)[fa < threshold]
            else rep(TRUE, nrow(item_diag))
          },
          loading_quality = rep(TRUE, nrow(item_diag)),
          min_primary_loading = primary < threshold,
          primary_ge_50 = primary < 0.50,
          max_cross_loading = cross > threshold,
          simple_structure = !item_diag$simple_structure,
          correct_dominance = dominant_mismatch,
          # Non-local constraints (e.g. HTMT) cannot identify a single item.
          rep(TRUE, nrow(item_diag)))
        affected[is.na(affected)] <- FALSE
        targets <- targets | item_diag$assigned_factor %in%
          item_diag$assigned_factor[affected]
      }
      risk <- ifelse(targets & is.finite(primary), 1 + pmax(0, 1 - primary), 0)
    }
    if (!any(risk > 1e-12)) {
      return(structure(character(0), reason = if (!guard_failed) "no_repair_needed" else
        "no_item_level_target_for_remaining_guard"))
    }
    item_diag$risk <- risk
    item_diag <- item_diag[item_diag$risk > 1e-12, , drop = FALSE]
    if (!nrow(item_diag)) {
      return(structure(character(0), reason = "no_item_level_target_for_remaining_guard"))
    }
    # Keep fallback targets: a factor's worst item may have no legal replacement.
    item_diag$ID[order(-item_diag$risk, item_diag$ID)]
  }

  .repair_candidates_for <- function(current_vector, factor_name, remove_item) {
    selected <- item.vector[current_vector == 1L]
    candidates <- setdiff(eligible.items[[factor_name]] %||% character(0), selected)
    candidates <- intersect(candidates, item.vector)
    if (!length(candidates) || !remove_item %in% selected) return(character(0))
    # Use the actual credited facets and declared constraint, including presence,
    # balance and lost facet credit. A factor-wide cap must not hide legal moves.
    candidates <- candidates[vapply(candidates, function(add_item) {
      ids <- c(setdiff(selected, remove_item), add_item)
      constraint <- .semantica_facet_constraint_diagnostics(ids, item.factor.lookup[ids],
        item.facet.lookup, facets.by.factor, i.per.f, facet_constraint_mode,
        facet_min_per_facet, facet_max_imbalance, duplicate_cluster_id)
      !isTRUE(constraint$active) || isTRUE(constraint$passed)
    }, logical(1L))]
    h <- item_heuristics[[factor_name]]
    hvals <- if (!is.null(h) && length(h)) suppressWarnings(as.numeric(h[candidates])) else rep(NA_real_, length(candidates))
    hvals[!is.finite(hvals)] <- 0
    candidates <- candidates[order(-hvals, candidates)]
    head(candidates, final_structure_repair_candidates_per_factor)
  }

  .repair_surrogate_score <- function(remove_item, add_item, factor_name, evaluation) {
    # Cheap, no-refit surrogate used only to rank swap proposals before the
    # bounded exact ESEM stage. Higher values indicate more promising swaps.
    h <- item_heuristics[[factor_name]] %||% numeric(0L)
    h_add <- suppressWarnings(as.numeric(h[add_item] %||% NA_real_))
    h_remove <- suppressWarnings(as.numeric(h[remove_item] %||% NA_real_))
    if (!is.finite(h_add)) h_add <- 0
    if (!is.finite(h_remove)) h_remove <- 0
    semantic_gain <- h_add - h_remove

    loading_risk <- 0
    cross_loading_risk <- 0
    item_diag <- evaluation$esem_result$structure_diagnostics$item_diagnostics %||% NULL
    if (is.data.frame(item_diag) && nrow(item_diag)) {
      row <- item_diag[item_diag$ID == remove_item, , drop = FALSE]
      if (nrow(row)) {
        primary <- suppressWarnings(as.numeric(row$primary_loading[[1L]]))
        cross <- suppressWarnings(as.numeric(row$max_cross_loading[[1L]]))
        if (is.finite(primary)) {
          loading_risk <- loading_risk + pmax(psychometric_guard_min_loading - primary, 0) /
            max(psychometric_guard_min_loading, 0.05)
        }
        cross_limit <- psychometric_guard_max_cross_loading %||% 0.30
        if (is.finite(cross) && is.finite(cross_limit)) {
          cross_loading_risk <- pmax(cross - cross_limit, 0) /
            max(1 - cross_limit, 0.05)
        }
      }
    }

    pfa_margin_risk <- 0
    pfa <- evaluation$pfa_result %||% NULL
    if (isTRUE(pfa$available) && is.matrix(pfa$loadings) && remove_item %in% rownames(pfa$loadings)) {
      vals <- abs(as.numeric(pfa$loadings[remove_item, , drop = TRUE]))
      vals <- vals[is.finite(vals)]
      if (length(vals)) {
        ord <- sort(vals, decreasing = TRUE)
        margin <- ord[[1L]] - if (length(ord) > 1L) ord[[2L]] else 0
        target_margin <- pfa_min_margin %||% 0.10
        pfa_margin_risk <- pmax(target_margin - margin, 0) / max(target_margin, 0.05)
        if (is.finite(pfa_max_abs_loading)) {
          pfa_margin_risk <- pfa_margin_risk +
            pmax(ord[[1L]] - pfa_max_abs_loading, 0) /
            max(1 - pfa_max_abs_loading, 0.05)
        }
      }
    }
    loading_risk + cross_loading_risk + pfa_margin_risk + semantic_gain
  }

  .repair_proposal_order <- function(tasks) {
    proxy <- vapply(tasks, `[[`, numeric(1L), "proxy_score")
    factors <- vapply(tasks, `[[`, character(1L), "factor")
    targets <- vapply(tasks, function(x) x$removed_item %||% x$factor, character(1L))
    target_depth <- integer(length(tasks))
    for (indices in split(seq_along(tasks), targets)) {
      target_depth[indices[order(-proxy[indices], indices)]] <- seq_along(indices)
    }
    depth <- integer(length(tasks))
    for (indices in split(seq_along(tasks), factors)) {
      depth[indices[order(target_depth[indices], -proxy[indices], indices)]] <- seq_along(indices)
    }
    # Apply both shortlist and remaining-fit limits to this order. A larger
    # budget advances within each factor instead of repeatedly starving others.
    order(depth, -proxy, seq_along(tasks))
  }

  if (final_structure_repair && is.null(reference_context)) {
    .record_final_timing("final_structure_repair_seconds", {
    repair_allowed <- requested_esem_search &&
      (esem_weight > 0 || isTRUE(model_info$enforce_search_guard_screen)) &&
      is.finite(best_archive_evaluation$proposal_score %||% NA_real_) &&
      isTRUE(best_archive_evaluation$esem_result$converged) &&
      isTRUE(best_archive_evaluation$esem_result$admissible)
    if (!requested_esem_search ||
        (esem_weight <= 0 && !isTRUE(model_info$enforce_search_guard_screen))) {
      final_structure_repair_diagnostics$reason <- "requires_esem_guided_selection"
    } else if (isTRUE(final_structure_repair_auto_skip_infeasible) &&
               length(repair_infeasible_factors) > 0L) {
      final_structure_repair_diagnostics$reason <- "pool_infeasible_no_repair_capacity"
      final_structure_repair_diagnostics$note <- paste(repair_infeasible_reasons, collapse = "; ")
    } else if (!repair_allowed) {
      final_structure_repair_diagnostics$reason <- "requires_admissible_esem_guided_archive_solution"
    } else {
      final_structure_repair_diagnostics$attempted <- TRUE
      repair_started_at <- proc.time()[["elapsed"]]
      repair_deadline <- if (is.finite(final_structure_repair_max_seconds)) {
        repair_started_at + final_structure_repair_max_seconds
      } else Inf
      repair_cache <- new.env(hash = TRUE, parent = emptyenv())
      for (i in seq_along(archive_evaluations)) {
        key <- paste(which(elite_archive[[i]]$vec == 1L), collapse = ",")
        assign(key, archive_evaluations[[i]], envir = repair_cache)
      }
      repair_evaluated_swaps <- 0L
      repair_key <- function(candidate_vector) {
        paste(which(candidate_vector == 1L), collapse = ",")
      }
      repair_eval_raw <- function(task) {
        .evaluate_archive_solution(list(vec = task$vector))
      }
      repair_eval_many <- function(tasks) {
        if (!length(tasks)) return(list())
        keys <- vapply(tasks, `[[`, character(1L), "key")
        out <- vector("list", length(tasks))
        missing_positions <- integer(0L)
        for (pos in seq_along(tasks)) {
          key <- keys[[pos]]
          if (exists(key, envir = repair_cache, inherits = FALSE)) {
            out[[pos]] <- get(key, envir = repair_cache, inherits = FALSE)
          } else {
            missing_positions <- c(missing_positions, pos)
          }
        }
        if (length(missing_positions)) {
          unique_missing <- missing_positions[!duplicated(keys[missing_positions])]
          eval_tasks <- tasks[unique_missing]
          if (is.finite(repair_deadline)) {
            raw <- .semantica_lapply_before_deadline(eval_tasks, repair_eval_raw, repair_deadline)
            launched <- length(raw)
            if (launched < length(eval_tasks)) {
              eval_tasks <- head(eval_tasks, launched)
              unique_missing <- head(unique_missing, launched)
              final_structure_repair_diagnostics$time_budget_exhausted <<- TRUE
            }
          } else {
            raw <- if (!is.null(cl) && length(eval_tasks) > 1L) {
              .semantica_par_lapply_lb_or_serial(
                cl, eval_tasks, repair_eval_raw,
                serial_fun = repair_eval_raw,
                on_parallel_error = function(error) {
                  record_final_parallel_fallback("structure-repair", error, length(eval_tasks))
                }
              )
            } else {
              lapply(eval_tasks, repair_eval_raw)
            }
          }
          if (is.finite(repair_deadline) && proc.time()[["elapsed"]] >= repair_deadline) {
            final_structure_repair_diagnostics$time_budget_exhausted <<- TRUE
          }
          evaluated <- lapply(raw, .record_archive_evaluation)
          for (j in seq_along(unique_missing)) {
            pos <- unique_missing[[j]]
            key <- keys[[pos]]
            assign(key, evaluated[[j]], envir = repair_cache)
            out[[pos]] <- evaluated[[j]]
          }
          repair_evaluated_swaps <<- repair_evaluated_swaps + length(eval_tasks)
          for (pos in missing_positions) {
            if (is.null(out[[pos]]) && exists(keys[[pos]], envir = repair_cache, inherits = FALSE)) {
              out[[pos]] <- get(keys[[pos]], envir = repair_cache, inherits = FALSE)
            }
          }
        }
        out
      }
      current_vector <- elite_archive[[best_archive_idx]]$vec
      current_score <- archive_final_scores[best_archive_idx]
      current_evaluation <- best_archive_evaluation
      repair_utility <- function(evaluation) {
        score <- suppressWarnings(as.numeric(evaluation$score %||% NA_real_))
        if (length(score) == 1L && is.finite(score)) return(score)
        proposal <- suppressWarnings(as.numeric(evaluation$proposal_score %||% NA_real_))
        if (length(proposal) == 1L && is.finite(proposal)) return(proposal)
        -Inf
      }
      repair_violation <- function(evaluation) {
        evaluation$guard_violation %||% .semantica_guard_violation(evaluation$guard_diagnostics)
      }
      .repair_search_round <- function(step_tasks) {
        step_tasks <- step_tasks[.repair_proposal_order(step_tasks)]
        available <- length(step_tasks)
        cursor <- tested <- cached <- batches <- 0L
        best_rank <- NA_integer_
        step_best <- NULL
        fits_before <- repair_evaluated_swaps
        current_total <- repair_violation(current_evaluation)$total
        best_total <- current_total
        stop_reason <- "proposal_list_exhausted"
        while (cursor < available) {
          if (proc.time()[["elapsed"]] >= repair_deadline) {
            stop_reason <- "max_seconds_exhausted"
            break
          }
          remaining <- floor(final_structure_repair_max_evals) - repair_evaluated_swaps
          if (remaining <= 0) {
            stop_reason <- "max_evals_exhausted"
            break
          }
          batch_size <- min(available - cursor, floor(final_structure_repair_prefilter_top_k))
          if (batch_size < 1L) {
            stop_reason <- "empty_prefilter"
            break
          }
          indices <- seq.int(cursor + 1L, cursor + batch_size)
          batch <- step_tasks[indices]
          keys <- vapply(batch, `[[`, character(1L), "key")
          in_cache <- vapply(keys, exists, logical(1L), envir = repair_cache, inherits = FALSE)
          needs_fit <- !in_cache & !duplicated(keys)
          # Cached forms (including duplicates in a batch) do not consume fits.
          keep <- which(cumsum(needs_fit) <= remaining)
          batch <- batch[keep]
          batches <- batches + 1L
          step_evaluations <- repair_eval_many(batch)
          observed <- !vapply(step_evaluations, is.null, logical(1L))
          tested <- tested + sum(observed)
          cached <- cached + sum(observed & !needs_fit[keep])
          # Compare only this batch, retaining the established preference rules.
          for (task_idx in seq_along(batch)) {
            evaluated <- step_evaluations[[task_idx]]
            if (is.null(evaluated)) next
            candidate_score <- suppressWarnings(as.numeric(evaluated$score %||% -Inf))
            candidate_utility <- repair_utility(evaluated)
            candidate_violation <- repair_violation(evaluated)
            current_violation <- repair_violation(current_evaluation)
            hard_guard_active <- isTRUE(hard_guard_repair_pending)
            if (!hard_guard_active && (length(candidate_score) != 1L || !is.finite(candidate_score))) next
            delta <- candidate_utility - current_repair_utility
            feasibility_preference <- if (hard_guard_active) {
              .semantica_compare_guard_feasibility(evaluated, current_evaluation)
            } else NA
            preferred_to_current <- if (!is.na(feasibility_preference)) {
              isTRUE(feasibility_preference)
            } else if (identical(final_selection_mode, "pareto")) {
              identical(.semantica_choose_pareto_archive(list(current_evaluation, evaluated))$index, 2L)
            } else {
              delta > final_structure_repair_min_delta
            }
            step_feasibility_preference <- if (is.null(step_best) || !hard_guard_active) {
              NA
            } else {
              .semantica_compare_guard_feasibility(evaluated, step_best$evaluation)
            }
            preferred_to_step_best <- if (is.null(step_best)) {
              TRUE
            } else if (!is.na(step_feasibility_preference)) {
              isTRUE(step_feasibility_preference)
            } else if (identical(final_selection_mode, "pareto")) {
              identical(.semantica_choose_pareto_archive(list(step_best$evaluation, evaluated))$index, 2L)
            } else {
              candidate_utility > step_best$utility
            }
            if (isTRUE(preferred_to_current) && isTRUE(preferred_to_step_best)) {
              best_rank <- cursor + task_idx
              step_best <- list(
                vector = batch[[task_idx]]$vector,
                evaluation = evaluated,
                score = candidate_score,
                utility = candidate_utility,
                delta = delta,
                guard_violation = candidate_violation,
                factor = batch[[task_idx]]$factor,
                removed_item = batch[[task_idx]]$removed_item,
                added_item = batch[[task_idx]]$added_item
              )
            }
          }
          totals <- vapply(step_evaluations[observed], function(x) repair_violation(x)$total, numeric(1L))
          best_total <- min(c(best_total, totals), na.rm = TRUE)
          cursor <- cursor + length(batch)
          if (!is.null(step_best)) {
            stop_reason <- "preferred_move_found"
            break
          }
          if (isTRUE(final_structure_repair_diagnostics$time_budget_exhausted)) {
            stop_reason <- "max_seconds_exhausted"
            break
          }
        }
        list(best = step_best, reason = stop_reason, record = data.frame(
          phase = if (isTRUE(hard_guard_repair_pending) &&
                      !isTRUE(repair_violation(current_evaluation)$passed)) "feasibility" else "refinement",
          available = available, considered = cursor, tested = tested, cached = cached,
          exact_evals = repair_evaluated_swaps - fits_before, batches = batches,
          untested = available - tested, best_rank = best_rank,
          best_observed_deficit_change = current_total - best_total,
          stop_reason = stop_reason, stringsAsFactors = FALSE))
      }
      current_repair_utility <- repair_utility(current_evaluation)
      swap_rows <- round_rows <- list()
      last_reason <- "no_structurally_weak_selected_items"
      for (repair_step in seq_len(final_structure_repair_max_swaps)) {
        if (proc.time()[["elapsed"]] >= repair_deadline) {
          final_structure_repair_diagnostics$time_budget_exhausted <- TRUE
          last_reason <- "max_seconds_exhausted"
          break
        }
        if (is.finite(final_structure_repair_max_evals) &&
            repair_evaluated_swaps >= floor(final_structure_repair_max_evals)) {
          final_structure_repair_diagnostics$eval_budget_exhausted <- TRUE
          last_reason <- "max_evals_exhausted"
          break
        }
        targets <- .rank_repair_targets(current_evaluation, current_vector)
        if (!length(targets)) {
          last_reason <- attr(targets, "reason", exact = TRUE) %||%
            "no_structurally_weak_selected_items"
          break
        }
        step_best <- NULL
        step_tasks <- list()
        for (remove_item in targets) {
          factor_name <- as.character(item.factor.lookup[remove_item])
          if (!length(factor_name) || is.na(factor_name) || !nzchar(factor_name)) next
          candidates <- .repair_candidates_for(current_vector, factor_name, remove_item)
          if (!length(candidates)) {
            final_structure_repair_diagnostics$targets_without_feasible_swaps <-
              final_structure_repair_diagnostics$targets_without_feasible_swaps + 1L
            next
          }
          remove_idx <- match(remove_item, item.vector)
          if (!is.finite(remove_idx) || is.na(remove_idx)) next
          for (add_item in candidates) {
            add_idx <- match(add_item, item.vector)
            if (!is.finite(add_idx) || is.na(add_idx)) next
            proxy_score <- .repair_surrogate_score(
              remove_item, add_item, factor_name, current_evaluation
            )
            candidate_vector <- current_vector
            candidate_vector[remove_idx] <- 0L
            candidate_vector[add_idx] <- 1L
            step_tasks[[length(step_tasks) + 1L]] <- list(
              vector = candidate_vector,
              key = repair_key(candidate_vector),
              factor = factor_name,
              removed_item = remove_item,
              added_item = add_item,
              proxy_score = proxy_score
            )
          }
        }
        final_structure_repair_diagnostics$feasible_proposals <-
          final_structure_repair_diagnostics$feasible_proposals + length(step_tasks)
        if (!length(step_tasks)) {
          last_reason <- "no_facet_feasible_same_factor_swap"
          break
        }
        round <- .repair_search_round(step_tasks)
        step_best <- round$best
        round_rows[[length(round_rows) + 1L]] <- cbind(step = repair_step, round$record)
        untested <- round$record$untested
        if (identical(round$reason, "preferred_move_found")) {
          final_structure_repair_diagnostics$prefilter_discarded <-
            final_structure_repair_diagnostics$prefilter_discarded + untested
        }
        if (identical(round$reason, "max_evals_exhausted")) {
          final_structure_repair_diagnostics$budget_discarded <-
            final_structure_repair_diagnostics$budget_discarded + untested
          final_structure_repair_diagnostics$eval_budget_exhausted <- TRUE
        }
        if (identical(round$reason, "max_seconds_exhausted")) {
          final_structure_repair_diagnostics$time_budget_exhausted <- TRUE
        }
        if (is.null(step_best) && isTRUE(final_structure_repair_diagnostics$time_budget_exhausted)) {
          last_reason <- "max_seconds_exhausted"
          break
        }
        if (is.null(step_best) && isTRUE(final_structure_repair_diagnostics$eval_budget_exhausted)) {
          last_reason <- "max_evals_exhausted"
          break
        }
        if (is.null(step_best)) {
          last_reason <- if (identical(round$reason, "empty_prefilter")) {
            "empty_prefilter"
          } else if (isTRUE(hard_guard_repair_pending) &&
                             !isTRUE(repair_violation(current_evaluation)$passed)) {
            "no_guard_violation_reducing_same_factor_swap"
          } else if (identical(final_selection_mode, "pareto")) {
            "no_pareto_preferred_same_factor_swap"
          } else {
            "no_objective_improving_same_factor_swap"
          }
          break
        }
        swap_rows[[length(swap_rows) + 1L]] <- data.frame(
          step = repair_step,
          factor = step_best$factor,
          removed_item = step_best$removed_item,
          added_item = step_best$added_item,
          previous_score = current_score,
          new_score = step_best$score,
          delta = step_best$delta,
          previous_guard_violation = repair_violation(current_evaluation)$total,
          new_guard_violation = step_best$guard_violation$total,
          guard_violation_delta = repair_violation(current_evaluation)$total - step_best$guard_violation$total,
          stringsAsFactors = FALSE
        )
        current_vector <- step_best$vector
        current_evaluation <- step_best$evaluation
        current_score <- step_best$score
        current_repair_utility <- step_best$utility
        last_reason <- if (isTRUE(hard_guard_repair_pending) &&
                           !isTRUE(step_best$guard_violation$passed)) {
          "accepted_guard_violation_reducing_same_factor_swaps"
        } else if (identical(final_selection_mode, "pareto")) {
          "accepted_pareto_preferred_same_factor_swaps"
        } else {
          "accepted_objective_improving_same_factor_swaps"
        }
      }
      final_structure_repair_diagnostics$swap_limit_reached <-
        length(swap_rows) >= final_structure_repair_max_swaps
      final_structure_repair_diagnostics$eval_budget_exhausted <-
        is.finite(final_structure_repair_max_evals) &&
        repair_evaluated_swaps >= floor(final_structure_repair_max_evals)
      final_structure_repair_diagnostics$time_budget_exhausted <-
        isTRUE(final_structure_repair_diagnostics$time_budget_exhausted) ||
        proc.time()[["elapsed"]] >= repair_deadline
      # Report the actual exhausted limit even if the last move attained feasibility.
      last_reason <- if (isTRUE(final_structure_repair_diagnostics$time_budget_exhausted)) {
        "max_seconds_exhausted"
      } else if (isTRUE(final_structure_repair_diagnostics$eval_budget_exhausted)) {
        "max_evals_exhausted"
      } else if (isTRUE(final_structure_repair_diagnostics$swap_limit_reached)) {
        "max_swaps_exhausted"
      } else last_reason
      final_structure_repair_diagnostics$rounds <- if (length(round_rows)) {
        do.call(rbind, round_rows)
      } else data.frame()
      final_structure_repair_diagnostics$accepted_swaps <- length(swap_rows)
      final_structure_repair_diagnostics$evaluated_swaps <- repair_evaluated_swaps
      final_structure_repair_diagnostics$elapsed_seconds <- proc.time()[["elapsed"]] - repair_started_at
      final_structure_repair_diagnostics$swaps <- if (length(swap_rows)) {
        do.call(rbind, swap_rows)
      } else {
        empty_repair_swaps
      }
      final_structure_repair_diagnostics$reason <- last_reason
      if (length(swap_rows)) {
        best_archive_evaluation <- current_evaluation
        best_archive_idx <- 1L
        elite_archive <- c(
          list(list(
            vec = current_vector,
            iteration = iteration,
            score_type = "final_structure_repair",
            score_schema = if (identical(final_selection_mode, "pareto")) "pareto-final-repair-v1" else "esem-guided-final-repair-v1"
          )),
          elite_archive
        )
        archive_evaluations <- c(list(best_archive_evaluation), archive_evaluations)
        archive_final_scores <- c(current_score, archive_final_scores)
      }
    }
    if (verbose) {
      cat(sprintf(
        "  Final structure repair: %s | accepted %d swap(s) after %d evaluated candidate swap(s).\n",
        final_structure_repair_diagnostics$reason,
        final_structure_repair_diagnostics$accepted_swaps,
        final_structure_repair_diagnostics$evaluated_swaps
      ))
    }
    })
  }

  if (isTRUE(hard_guard_repair_pending) &&
      !is.finite(archive_final_scores[best_archive_idx] %||% -Inf)) {
    failed_guards <- lapply(archive_evaluations, function(x) x$guard_diagnostics %||% NULL)
    guard_failure_summary <- .semantica_guard_failure_summary(archive_evaluations)
    best_violation <- guard_failure_summary$best %||% list()
    cond <- structure(
      list(
        message = paste(
          "No archived candidate satisfied the declared final psychometric",
          "guardrails, and bounded final structure repair did not recover a",
          "guard-passing candidate. Inspect the archived fit, content and pool",
          "diagnostics before changing the design.",
          sprintf(
            "Best explored candidate: %d active criterion violation(s), total normalized violation %s.",
            as.integer(best_violation$n_failed %||% NA_integer_),
            if (is.finite(best_violation$total %||% NA_real_)) sprintf("%.3f", best_violation$total) else "unavailable"
          )
        ),
        call = NULL,
        psychometric_guard_action = psychometric_guard_action,
        guard_diagnostics = failed_guards,
        guard_failure_summary = guard_failure_summary,
        archive_evaluations = archive_evaluations,
        final_structure_repair = final_structure_repair_diagnostics,
        archive_item_ids = lapply(elite_archive, function(entry) item.vector[entry$vec == 1L]),
        archive_factor_assignment = item.factor.lookup,
        dfi_calibration_path = dfi_calibration_path,
        failure_stage = "structural_guard",
        evaluation_telemetry = .semantica_evaluation_snapshot(evaluation_broker),
        esem_error_log = esem_error_log,
        termination_reason = termination_reason, total_iterations = iteration,
        max_total_iter = max_total_iter, max_esem_fits = max_esem_fits,
        search_parallel_recoveries = search_parallel_recoveries,
        search_parallel_fallbacks = search_parallel_fallbacks,
        final_parallel_fallbacks = final_parallel_fallbacks
      ),
      class = c(
        "semantica_error_no_admissible_solution",
        "semantica_error_structural_guard", "error", "condition"
      )
    )
    stop(cond)
  }

  objective_polish_diagnostics <- list(enabled = objective_polish, reason = "disabled",
    evaluated = 0L, accepted = 0L, screened = 0L, bound_excluded = 0L,
    neighborhood_complete = FALSE, certificate_scope = "none", max_evals = objective_polish_max_evals,
    max_seconds = objective_polish_max_seconds)
  if (objective_polish && is.null(reference_context)) {
    # A semantic fallback after all ESEM fits fail has no comparable full
    # objective incumbent. Keep that explicit fallback rather than mixing scores.
    if (!is.finite(best_archive_evaluation$score %||% -Inf)) {
      objective_polish_diagnostics$reason <- "no_finite_full_objective"
    } else if (psychometric_guard_action == "final_constraint" &&
               !isTRUE(best_archive_evaluation$guard_diagnostics$passed)) {
      objective_polish_diagnostics$reason <- "hard_guard_not_verified"
    } else {
      polish_cache <- new.env(parent = emptyenv())
      for (i in seq_along(elite_archive)) assign(make_solution_key(elite_archive[[i]]$vec),
        archive_evaluations[[i]], polish_cache)
      polish_cache_hits <- polish_fit_cache_hits <- polish_fits <- 0L
      evaluate_polish <- function(v) {
        key <- make_solution_key(v)
        if (exists(key, polish_cache, inherits = FALSE)) {
          polish_cache_hits <<- polish_cache_hits + 1L
          return(get(key, polish_cache, inherits = FALSE))
        }
        raw <- .evaluate_archive_solution(list(vec = v))
        polish_fit_cache_hits <<- polish_fit_cache_hits + as.integer(isTRUE(raw$archive_esem_cache_hit))
        polish_fits <<- polish_fits + as.integer(isTRUE(raw$archive_esem_fit_started))
        evaluated <- .record_archive_evaluation(raw)
        assign(key, evaluated, polish_cache)
        evaluated
      }
      feasible_polish <- function(v) {
        ids <- item.vector[v == 1L]
        if (.semantica_duplicate_conflict(ids, duplicate_cluster_id)) return(FALSE)
        facet <- .semantica_facet_constraint_diagnostics(ids, item.factor.lookup[ids],
          item.facet.lookup, facets.by.factor, i.per.f, facet_constraint_mode,
          facet_min_per_facet, facet_max_imbalance)
        !isTRUE(facet$active) || isTRUE(facet$passed)
      }
      prefer_polish <- if (final_selection_mode == "pareto" && requested_esem_search && esem_weight > 0) {
        portfolio <- archive_evaluations[is.finite(archive_final_scores)]
        function(a, b) identical(.semantica_choose_pareto_archive(
          c(portfolio, list(a, b)))$index, length(portfolio) + 2L)
      } else NULL
      screen_polish <- if (final_fit_pruning) function(v) {
        proposal <- .evaluate_archive_solution(list(vec = v, proposal_only = TRUE))$proposal_score
        list(proposal = proposal, upper_bound = .semantica_final_upper_bound(proposal,
          if (requested_esem_search) esem_weight else 0))
      } else NULL
      polished <- .record_final_timing("objective_polish_seconds", {
        .semantica_objective_polish(elite_archive[[best_archive_idx]]$vec,
          best_archive_evaluation, eligible.items, item_heuristics, evaluate_polish,
          feasible_polish, objective_polish_max_evals, objective_polish_max_seconds, prefer_polish,
          screen = screen_polish)
      })
      objective_polish_diagnostics <- polished$diagnostics
      objective_polish_diagnostics$utility_before <- best_archive_evaluation$esem_result$continuous_utility
      objective_polish_diagnostics$utility_after <- polished$evaluation$esem_result$continuous_utility
      objective_polish_diagnostics$cache_hits <- polish_cache_hits
      objective_polish_diagnostics$raw_fit_cache_hits <- polish_fit_cache_hits
      objective_polish_diagnostics$esem_fits <- polish_fits
      if (polished$diagnostics$accepted > 0L) {
        best_archive_evaluation <- polished$evaluation
        elite_archive <- c(list(list(vec = polished$vector, iteration = iteration,
          score_type = "objective_polish", score_schema = "objective-polish-v1")), elite_archive)
        archive_evaluations <- c(list(best_archive_evaluation), archive_evaluations)
        archive_final_scores <- c(best_archive_evaluation$score, archive_final_scores)
        best_archive_idx <- 1L
        if (!is.null(pareto_archive)) {
          finite <- which(is.finite(archive_final_scores))
          choice <- .semantica_choose_pareto_archive(archive_evaluations[finite])
          policy <- pareto_archive$selection_policy[1L]
          pareto_archive <- choice$metrics
          pareto_archive$pareto_front <- pareto_archive$archive_index %in% choice$front
          pareto_archive$archive_index <- finite[pareto_archive$archive_index]
          pareto_archive$selected <- pareto_archive$archive_index == 1L
          pareto_archive$selection_policy <- policy
        }
      }
    }
    if (verbose) cat(sprintf("  Objective polish: %s | %d accepted / %d evaluated.\n",
      objective_polish_diagnostics$reason, objective_polish_diagnostics$accepted,
      objective_polish_diagnostics$evaluated))
  }

  proposal_rescue_diagnostics <- list(enabled = proposal_rescue, reason = "disabled", selected = FALSE,
    esem_fits = 0L, certificate_scope = "none")
  rescue_proposals <- list()
  if (proposal_rescue && is.null(reference_context)) {
    proposal_rescue_diagnostics$reason <- if (!is.finite(best_archive_evaluation$score %||% -Inf))
      "no_finite_full_objective" else if (final_selection_mode != "scalar" || elite_multicriteria_rerank)
      "requires_scalar_final_selection" else if ((pfa_mode == "objective" && pfa_weight > 0) ||
        (pfa_mode != "off" && is.finite(pfa_max_abs_loading))) "pfa_requires_fits" else
      if (psychometric_guard_action == "final_constraint" && !isTRUE(best_archive_evaluation$guard_diagnostics$passed))
        "hard_guard_not_verified" else "ready"
    if (proposal_rescue_diagnostics$reason == "ready") {
      screen_rescue <- function(v) {
        r <- .evaluate_archive_solution(list(vec = v, proposal_only = TRUE))
        rescue_proposals[[make_solution_key(v)]] <<- list(search_score = r$proposal_score,
          proposal_guidance = r$proposal_guidance)
        r
      }
      feasible_rescue <- function(v) {
        ids <- item.vector[v == 1L]
        isTRUE(.semantica_facet_constraint_diagnostics(ids, item.factor.lookup[ids],
          item.facet.lookup, facets.by.factor, i.per.f, facet_constraint_mode,
          facet_min_per_facet, facet_max_imbalance, duplicate_cluster_id)$passed)
      }
      final_rescue <- function(v, allow_fit) {
        key <- make_solution_key(v)
        index <- which(vapply(elite_archive, function(e) make_solution_key(e$vec) == key, logical(1L)))
        if (length(index) && is.finite(archive_final_scores[index[1L]])) return(archive_evaluations[[index[1L]]])
        .evaluate_archive_solution(list(vec = v, allow_new_fit = allow_fit,
          incumbent = best_archive_evaluation$score))
      }
      rescued <- .record_final_timing("proposal_rescue_seconds", {
        .semantica_run_proposal_rescue(elite_archive[[best_archive_idx]]$vec, best_archive_evaluation,
          eligible.items, item_heuristics, screen_rescue, final_rescue, feasible_rescue,
          proposal_rescue_max_evals, proposal_rescue_max_seconds, proposal_rescue_allow_fit)
      })
      proposal_rescue_diagnostics <- rescued$diagnostics
      if (!is.null(rescued$evaluation)) {
        evaluated <- .record_archive_evaluation(rescued$evaluation)
        if (is.finite(evaluated$score)) {
          elite_archive <- c(elite_archive, list(list(vec = rescued$vector, iteration = iteration,
            score_type = "proposal_rescue", score_schema = rescued$diagnostics$schema)))
          archive_evaluations <- c(archive_evaluations, list(evaluated))
          archive_final_scores <- c(archive_final_scores, evaluated$score)
          if (isTRUE(rescued$diagnostics$selected)) {
            best_archive_idx <- length(elite_archive)
            best_archive_evaluation <- evaluated
            objective_polish_diagnostics$baseline_certificate_scope <- objective_polish_diagnostics$certificate_scope
            objective_polish_diagnostics$certificate_scope <- "none"
          }
        }
      }
    }
  }
  proposal_entries <- as.list(solution_cache)
  proposal_entries[names(rescue_proposals)] <- rescue_proposals
  proposal_diagnostics <- .semantica_proposal_summary(
    vapply(proposal_entries, function(e) e$search_score %||% e$sem_score %||% NA_real_, numeric(1L)),
    lapply(proposal_entries, function(e) e$proposal_guidance))
  if (proposal_rescue && verbose) cat(sprintf("  Proposal rescue: %s | final selection improved: %s | extra ESEM jobs: %d.\n",
    proposal_rescue_diagnostics$reason, proposal_rescue_diagnostics$selected, proposal_rescue_diagnostics$esem_fits))

  if (!is.null(reference_context)) {
    if (proposal_rescue || objective_polish) {
      refinement <- .semantica_reference_refine(reference_state, reference_context, eligible.items,
        item_heuristics, if (proposal_rescue) proposal_rescue_max_evals else objective_polish_max_evals,
        if (proposal_rescue) proposal_rescue_max_seconds else objective_polish_max_seconds, elite_k)
      refinement$reason <- paste0("reference_", refinement$reason)
      refinement$esem_fits <- 0L
      if (proposal_rescue) proposal_rescue_diagnostics <- c(list(enabled = TRUE,
        selected = refinement$accepted > 0L, schema = "reference-rescue-v1"), refinement) else
        objective_polish_diagnostics <- refinement
    }
    reference_selection <- .semantica_reference_result(reference_context, reference_state)
    if (final_structure_repair) final_structure_repair_diagnostics$reason <- "reference_policy_no_proxy_loading_repair"
    elite_archive <- reference_state$entries
    archive_evaluations <- lapply(elite_archive, .evaluate_archive_solution)
    archive_final_scores <- vapply(archive_evaluations, `[[`, numeric(1), "score")
    best_archive_idx <- 1L; best_archive_evaluation <- archive_evaluations[[1L]]
    pareto_archive <- NULL; archive_selection_mode <- reference_selection$status
    search_guidance_status <- "reference_guided_development"
  }
  best_vector <- elite_archive[[best_archive_idx]]$vec
  best_items <- item.vector[best_vector == 1L]
  if (identical(initial_proposal$status, "injected")) {
    initial_proposal$archived <- any(vapply(elite_archive, function(e)
      setequal(item.vector[e$vec == 1L], initial_proposal$items), logical(1L)))
    initial_proposal$selected <- setequal(best_items, initial_proposal$items)
  }
  factor_assignment <- item.factor.lookup[best_items]
  if (!is.null(witness_vector)) {
    index <- which(vapply(elite_archive, function(e)
      identical(make_solution_key(e$vec), make_solution_key(witness_vector)), logical(1L)))
    content_witness$final_score <- if (length(index)) archive_final_scores[index[1L]] else NA_real_
    if (length(index)) {
      evaluated <- archive_evaluations[[index[1L]]]
      content_witness$evaluation <- list(score_composition = evaluated$score_composition,
        rejection_reason = evaluated$rejection_reason, esem_cache_hit = isTRUE(evaluated$archive_esem_cache_hit))
    }
    content_witness$comparison_scope <- paste("Scalar utility under", archive_selection_mode,
      "selection; a positive gap can reflect declared Pareto or guard tradeoffs.")
    content_witness$objective_gap_lower_bound <- if (is.finite(content_witness$final_score))
      max(0, content_witness$final_score - archive_final_scores[best_archive_idx]) else NA_real_
  }
  content_review_result <- .semantica_content_review_result(content_review, eligible.items, best_items, content_witness,
    content_requirement)

  # Selection is now final. Preserve it before companion fits or secondary
  # diagnostics; unavailable ESEM payloads remain explicitly unavailable.
  text_field <- intersect(c("item_text", "text", "wording", "item"), names(df))
  selected_core <- list(schema = "semantica-selected-core-v1", state = "selection_complete",
    selected_items = best_items, factor_assignment = factor_assignment,
    items = data.frame(item_id = best_items, factor = unname(factor_assignment),
      facet = unname(item.facet.lookup[best_items]),
      item_text = if (length(text_field)) as.character(df[[text_field[1L]]][match(best_items, item_ids)]) else NA_character_),
    objective = archive_final_scores[[best_archive_idx]], objective_schema = objective_schema,
    content_review = content_review_result,
    fit = best_archive_evaluation$esem_fit, scored = best_archive_evaluation$esem_result,
    cor = best_archive_evaluation$esem_cor, model_available = isTRUE(best_archive_evaluation$esem_result$admissible))
  selected_core$id <- .semantica_object_md5(selected_core[c("selected_items", "factor_assignment", "objective", "objective_schema", "cor")])
  if (!is.null(reference_selection)) selected_core$reference_selection <- reference_selection
  finalization_path <- .semantica_begin_finalization(finalization_dir, selected_core, semantic_n_execution != "inline")
  finalization_checkpoint <- list(directory = finalization_path,
    core = if (!is.null(finalization_path)) file.path(finalization_path, "selected-core.rds") else NULL,
    selection_status = "completed", semantic_n_status = if (semantic_n_sensitivity) "not_attempted" else "not_requested")

  cos_sub_best <- extract_similarity_submatrix(cosine_sim_matrix, best_items)
  .semantica_trace_candidates("final_selected",
    list(stats::setNames(as.integer(item.vector %in% best_items), item.vector)))
  sem_final <- compute_semantic_sim_index_v2(
    cos_sub_best, best_items, factor_assignment, factors, redundancy_threshold, sigmoid_center, sigmoid_steepness,
    within_similarity_target = within_similarity_target_eff,
    within_similarity_band = within_similarity_band,
    expected_factor_relations = expected_factor_relations,
    nomological_weight = nomological_weight,
    semantic_objective_mode = semantic_objective_mode,
    semantic_reference = semantic_reference,
    semantic_cohesion_guard = semantic_cohesion_guard
  )
  final_dup_penalty <- compute_duplicate_penalty(best_items, factor_assignment, factors, cos_sub_best,
    dup_threshold, duplicate_cluster_id)
  final_facet_multiplier <- compute_facet_coverage_multiplier(
    best_items, factor_assignment, item.facet.lookup, facets.by.factor, i.per.f, facet_coverage_weight
  )
  final_facet_coverage <- attr(final_facet_multiplier, "coverage", exact = TRUE)
  if (is.null(final_facet_coverage) || !is.finite(final_facet_coverage)) final_facet_coverage <- NA_real_
  final_semantic_objective_score <- sem_final$sem_score * final_dup_penalty * final_facet_multiplier
  final_pfa_diagnostics <- NULL
  final_pfa_score <- NA_real_
  final_pfa_objective_diagnostics <- NULL
  final_pfa_objective_score <- NA_real_
  final_search_objective_score <- if (is.null(.content_policy)) final_semantic_objective_score else
    best_archive_evaluation$proposal_score
  if (pfa_mode == "objective" && pfa_weight > 0) {
    final_pfa_objective_diagnostics <- compute_pfa_diagnostics(
      cos_sub_best, factor_assignment, factors,
      extraction = pfa_extraction,
      rotation = pfa_rotation,
      min_loading = pfa_min_loading,
      min_margin = pfa_min_margin,
      max_abs_loading = pfa_max_abs_loading
    )
    final_pfa_objective_score <- if (isTRUE(final_pfa_objective_diagnostics$available)) {
      final_pfa_objective_diagnostics$score
    } else {
      NA_real_
    }
    final_search_objective_score <- .semantica_compose_score(
      final_semantic_objective_score, final_pfa_objective_score,
      pfa_active = TRUE, pfa_weight = pfa_weight,
      pfa_failure_policy = pfa_failure_policy, pfa_unavailable = "na", stage = "final")$proposal
  }
  if (pfa_mode == "objective" && pfa_weight > 0 &&
      identical(pfa_extraction, pfa_final_extraction)) {
    final_pfa_diagnostics <- final_pfa_objective_diagnostics
    final_pfa_score <- final_pfa_objective_score
  } else if (pfa_mode != "off") {
    final_pfa_diagnostics <- compute_pfa_diagnostics(
      cos_sub_best, factor_assignment, factors,
      extraction = pfa_final_extraction,
      rotation = pfa_rotation,
      min_loading = pfa_min_loading,
      min_margin = pfa_min_margin,
      max_abs_loading = pfa_max_abs_loading
    )
    final_pfa_score <- if (isTRUE(final_pfa_diagnostics$available)) final_pfa_diagnostics$score else NA_real_
  }

  final_syntax <- build_esem_syntax_safe(best_items, factor_assignment, factors)
  if (!is.null(final_pfa_diagnostics)) {
    final_pfa_diagnostics$input_geometry_id <- .semantica_structure_geometry_id(cos_sub_best)
    final_pfa_diagnostics$corroboration_status <-
      .semantica_corroboration_status(final_pfa_diagnostics$structure_disposition)
  }
  final_esem_cor <- best_archive_evaluation$esem_cor %||%
    transform_cosine_for_esem(cos_sub_best, factor_assignment, factors)
  final_esem_fit <- NULL
  final_dfi_cutoffs <- NULL
  final_dddfi_cutoffs <- NULL
  final_equivtest_diagnostic <- NULL
  semantic_n_sensitivity_result <- NULL
  recommended_validation_n <- NULL
  response_validation <- NULL
  final_active_cutoffs <- active_cutoffs
  final_cutoff_source <- cutoff_source
  final_esem_run <- NULL
  final_unconstrained_diagnostic <- NULL
  final_esem_result <- list(converged = FALSE, score = 0, cfi = NA, tli = NA, rmsea = NA, srmr = NA,
                            ave = NA, htmt_max = NA, htmt_violations = Inf,
                            loading_quality = 0, score_decomp = NULL)
  if (!is.null(final_esem_cor)) {
    final_rotation_args <- prepare_esem_rotation_args(rotation, rotation_args, best_items, factor_assignment, factors)
    if (!is.null(best_archive_evaluation$esem_fit)) {
      if (verbose) cat("\n  [FINAL MODEL] Reusing the selected archive solution's full ESEM fit...\n")
      final_esem_fit <- best_archive_evaluation$esem_fit
      final_rotation_args <- best_archive_evaluation$rotation_args %||% final_rotation_args
    } else {
      if (verbose) cat("\n  [FINAL MODEL] Fitting the selected semantic-proxy ESEM...\n")
      .semantica_record_final_esem_fit(evaluation_broker)
      final_esem_started <- proc.time()[["elapsed"]]
      final_esem_run <- run_esem_on_matrix(
        final_syntax, final_esem_cor, esem_sample_size, model_info$estimator, rotation, final_rotation_args,
        iter_max = full_esem_iter_max, fallback = TRUE,
        return_diagnostics = TRUE, bounds = esem_bounds,
        progress = list(directory = evaluation_log_dir, stage = "final", key = .semantica_object_md5(sort(best_items)))
      )
      final_esem_fit <- final_esem_run$fit
    }

    # Final DFI recalibration is a post-selection diagnostic: it calibrates
    # reporting cutoffs to the exact selected full-ESEM solution, consistent
    # with dynamic-fit logic. It is intentionally not used to rerank the archive,
    # which would make the search objective depend on a post-hoc target.
    if (
      final_dfi_recalibrate &&
      requested_esem_search &&
      dfi_mode %in% c("auto", "semantic_roc_dfi", "semantic_approx_dfi", "esem_parametric_dfi") &&
      !is.null(final_esem_fit) &&
      isTRUE(lavaan::lavInspect(final_esem_fit, "converged"))
    ) {
      if (verbose) cat("\n  [FINAL DFI] Recalibrating cutoff diagnostics for the selected ESEM...\n")
      final_dfi_started <- proc.time()[["elapsed"]]
      final_rotation_args <- prepare_esem_rotation_args(rotation, rotation_args, best_items, factor_assignment, factors)
      final_dfi_cl <- NULL
      get_final_dfi_cluster <- function() {
        if (is.null(final_dfi_cl) && dfi_n_cores() > 1L) {
          final_dfi_cl <<- .semantica_make_dfi_cluster(dfi_n_cores())
        }
        final_dfi_cl
      }
      on.exit({
        if (!is.null(final_dfi_cl)) .semantica_stop_cluster(final_dfi_cl)
      }, add = TRUE)
      if (dfi_mode %in% c("auto", "semantic_roc_dfi")) {
        final_dfi_cutoffs <- compute_semantic_roc_dfi_cutoffs(
          esem_fit = final_esem_fit,
          esem_syntax = final_syntax,
          factors = factors,
          items_per_factor = i.per.f,
          observed_cor = final_esem_cor,
          factor_assignment = factor_assignment,
          n_obs = esem_sample_size,
          estimator = model_info$estimator,
          rotation = rotation,
          rotation_args = final_rotation_args,
          reps = final_dfi_reps,
          level = dfi_level,
          criterion = dfi_criterion,
          n_cores = dfi_n_cores(),
          iter_max = min(full_esem_iter_max, 1200L),
          embed_reliability = embed_reliability,
          misspec_strength = dfi_roc_misspec_strength,
          verbose = FALSE,
          progress = verbose,
          cache = dfi_calibration_cache,
          cluster = get_final_dfi_cluster,
          adaptive = identical(dfi_esem_strategy, "adaptive"),
          adaptive_min_reps = dfi_adaptive_min_reps,
          adaptive_batch_reps = dfi_adaptive_batch_reps,
          adaptive_tol = dfi_adaptive_tol,
          adaptive_stable_batches = dfi_adaptive_stable_batches, bounds = esem_bounds
        )
      }
      if ((is.null(final_dfi_cutoffs) || isTRUE(final_dfi_cutoffs$was_degenerate)) &&
          dfi_mode %in% c("auto", "semantic_roc_dfi", "semantic_approx_dfi") &&
          (identical(dfi_fallback_policy, "conservative") ||
             dfi_mode %in% c("auto", "semantic_approx_dfi"))) {
        final_dfi_cutoffs <- compute_semantic_approx_dfi_cutoffs(
          esem_fit = final_esem_fit,
          esem_syntax = final_syntax,
          factors = factors,
          items_per_factor = i.per.f,
          observed_cor = final_esem_cor,
          n_obs = esem_sample_size,
          estimator = model_info$estimator,
          rotation = rotation,
          rotation_args = final_rotation_args,
          reps = final_dfi_reps,
          level = dfi_level,
          criterion = dfi_criterion,
          n_cores = dfi_n_cores(),
          iter_max = min(full_esem_iter_max, 1200L),
          embed_reliability = embed_reliability,
          verbose = FALSE,
          progress = verbose,
          cache = dfi_calibration_cache,
          cluster = get_final_dfi_cluster,
          adaptive = identical(dfi_esem_strategy, "adaptive"),
          adaptive_min_reps = dfi_adaptive_min_reps,
          adaptive_batch_reps = dfi_adaptive_batch_reps,
          adaptive_tol = dfi_adaptive_tol,
          adaptive_stable_batches = dfi_adaptive_stable_batches, bounds = esem_bounds
        )
      }
      need_final_exact_esem_dfi <- dfi_mode == "esem_parametric_dfi" ||
        (
          (identical(dfi_fallback_policy, "conservative") || dfi_mode == "auto") &&
            (is.null(final_dfi_cutoffs) || isTRUE(final_dfi_cutoffs$was_degenerate))
        )
      if (need_final_exact_esem_dfi) {
        final_dfi_cutoffs <- compute_esem_parametric_dfi_cutoffs(
          esem_fit = final_esem_fit,
          esem_syntax = final_syntax,
          factors = factors,
          items_per_factor = i.per.f,
          n_obs = esem_sample_size,
          estimator = model_info$estimator,
          rotation = rotation,
          rotation_args = final_rotation_args,
          reps = final_dfi_reps,
          level = dfi_level,
          criterion = dfi_criterion,
          n_cores = dfi_n_cores(),
          iter_max = min(full_esem_iter_max, 1200L),
          verbose = FALSE,
          progress = verbose,
          cache = dfi_calibration_cache,
          cluster = get_final_dfi_cluster,
          adaptive = identical(dfi_esem_strategy, "adaptive"),
          adaptive_min_reps = dfi_adaptive_min_reps,
          adaptive_batch_reps = dfi_adaptive_batch_reps,
          adaptive_tol = dfi_adaptive_tol,
          adaptive_stable_batches = dfi_adaptive_stable_batches, bounds = esem_bounds
        )
      }
      if (!is.null(final_dfi_cl)) {
        .semantica_stop_cluster(final_dfi_cl)
        final_dfi_cl <- NULL
      }
      if (.semantica_dfi_stage_usable(final_dfi_cutoffs)) {
        final_active_cutoffs <- final_dfi_cutoffs
        final_cutoff_source <- if (identical(final_dfi_cutoffs$cutoff_calibration, "ESEM-semantic-ROC")) {
          sprintf("DFI (final ESEM semantic-ROC proxy, %s)", final_dfi_cutoffs$dfi_function)
        } else if (identical(final_dfi_cutoffs$cutoff_calibration, "ESEM-semantic-approximate")) {
          sprintf("DFI (final ESEM semantic-approximate proxy, %s)", final_dfi_cutoffs$dfi_function)
        } else {
          sprintf("DFI (final ESEM-parametric semantic proxy, %s)", final_dfi_cutoffs$dfi_function)
        }
      }
      final_timing$final_dfi_seconds <- (final_timing$final_dfi_seconds %||% 0) +
        (proc.time()[["elapsed"]] - final_dfi_started)
    }

    final_esem_result <- extract_and_score_esem(
      final_esem_fit, final_esem_cor, factor_assignment, factors,
      final_active_cutoffs, htmt_threshold, verbose_decomp = FALSE,
      score_mode = semantic_esem_score_mode,
      htmt_objective_role = htmt_objective_role
    )
    if (!is.null(final_esem_run)) {
      final_esem_result <- .semantica_attach_esem_rejection(
        final_esem_result, final_esem_run
      )
    } else if (!is.null(best_archive_evaluation$esem_result$admissibility)) {
      # When finalization reuses an archive fit, preserve the solver/admissibility
      # assessment that was already attached during the archive evaluation.
      # Re-extracting fit indices alone can otherwise lose the precise rejection
      # reasons that justified the fallback decision.
      final_esem_result$admissibility <- best_archive_evaluation$esem_result$admissibility
      final_esem_result$converged <- isTRUE(best_archive_evaluation$esem_result$converged)
      final_esem_result$admissible <- isTRUE(best_archive_evaluation$esem_result$admissible)
      final_esem_result$solver_status <- best_archive_evaluation$esem_result$solver_status
      final_esem_result$solver_records <- best_archive_evaluation$esem_result$solver_records
    }

    if (!is.null(final_esem_run)) {
      .semantica_append_esem_event(
        evaluation_broker, stage = "final",
        candidate_key = .semantica_object_md5(sort(best_items)), cache_hit = FALSE,
        elapsed_seconds = if (exists("final_esem_started", inherits = FALSE)) proc.time()[["elapsed"]] - final_esem_started else NA_real_,
        fit_result = final_esem_result,
        error = if (isTRUE(final_esem_result$converged) && isTRUE(final_esem_result$admissible)) NA_character_ else "final ESEM unavailable or inadmissible",
        fallback_used = final_esem_run$fallback_used %||% NA
      )
    }

    if (esem_bounds != "none") {
      # Post-selection only: preserve unconstrained evidence without changing
      # rankings, the constrained fit, or the caller's random stream.
      diagnostic_started <- proc.time()[["elapsed"]]
      .semantica_record_final_esem_fit(evaluation_broker)
      diagnostic_run <- .semantica_preserve_caller_rng(run_esem_on_matrix(
        final_syntax, final_esem_cor, esem_sample_size, model_info$estimator,
        rotation, final_rotation_args, iter_max = full_esem_iter_max,
        fallback = FALSE, return_diagnostics = TRUE, bounds = "none"))
      assessment <- if (is.null(diagnostic_run$fit)) diagnostic_run$rejection_assessment else
        is_admissible_esem_fit(diagnostic_run$fit, return_assessment = TRUE)
      final_unconstrained_diagnostic <- list(bounds = "none", status = diagnostic_run$status,
        converged = isTRUE(assessment$details$converged), admissible = isTRUE(assessment$admissible),
        admissibility = assessment, solver_records = diagnostic_run$solver_records,
        note = "Post-selection diagnostic only; never used for ranking or acceptance.")
      final_timing$unconstrained_diagnostic_seconds <- proc.time()[["elapsed"]] - diagnostic_started
      .semantica_append_esem_event(evaluation_broker, stage = "unconstrained_diagnostic",
        elapsed_seconds = final_timing$unconstrained_diagnostic_seconds,
        fit_result = final_unconstrained_diagnostic)
    }

    if (semantic_n_sensitivity) {
      semantic_n_grid_eff <- build_semantic_reference_n_grid(
        reference_n_info,
        n_grid = semantic_n_grid,
        multipliers = semantic_n_multipliers,
        min_n = nrow(final_esem_cor) + 3L,
        max_n = reference_max_n
      )
      if (verbose) {
        cat(sprintf("\n  [PROXY N STABILITY] Refitting selected semantic-proxy ESEM over reference-N anchors: %s\n",
                    if (length(semantic_n_grid_eff) > 0L) paste(semantic_n_grid_eff, collapse = ", ") else "unavailable"))
      }
      semantic_n_reference_anchor <- suppressWarnings(as.integer(
        reference_n_info$used_n_obs %||% reference_n_info$n_obs
      ))
      semantic_n_reuses_reference <- is.list(final_esem_result) &&
        length(semantic_n_grid_eff) > 0L &&
        any(as.integer(semantic_n_grid_eff) == semantic_n_reference_anchor)
      semantic_n_refit_count <- max(
        0L,
        length(semantic_n_grid_eff) - as.integer(semantic_n_reuses_reference)
      )
      semantic_n_arguments <- list(
        syntax = final_syntax,
        cor_matrix = final_esem_cor,
        factor_assignment = factor_assignment,
        factors = factors,
        n_grid = semantic_n_grid_eff,
        estimator = model_info$estimator,
        rotation = rotation,
        rotation_args = final_rotation_args,
        cutoffs = final_active_cutoffs,
        htmt_threshold = htmt_threshold,
        score_mode = semantic_esem_score_mode,
        iter_max = min(full_esem_iter_max, semantic_n_iter_max),
        sample_cov_rescale = FALSE,
        reference_n = semantic_n_reference_anchor,
        progress = verbose,
        precomputed_reference = if (isTRUE(semantic_n_reuses_reference)) list(
          n_obs = semantic_n_reference_anchor,
          scored = final_esem_result
        ) else NULL,
        bounds = esem_bounds)
      request <- list(schema = "semantica-semantic-n-request-v1", core_id = selected_core$id,
        arguments = semantic_n_arguments, fit = final_esem_fit,
        rng = .semantica_rng_snapshot(), source = .semantica_finalization_source(),
        environment = .semantica_finalization_environment(),
        rng_scope = if (semantic_n_execution == "inline" && !is.null(cl)) "parallel_coordinator" else "serial")
      request$id <- .semantica_object_md5(request[c("arguments", "rng", "source", "environment", "rng_scope")])
      request_saved <- !is.null(finalization_path) && .semantica_optional_checkpoint(request,
        file.path(finalization_path, "semantic-n-request.rds"), required = semantic_n_execution != "inline")
      semantic_n_sensitivity_result <- .record_final_timing("semantic_n_sensitivity_seconds", {
        if (semantic_n_execution == "deferred") {
          list(available = FALSE, status = "deferred", n_grid = semantic_n_grid_eff, summary = NULL,
            note = "Reference-N diagnostics deferred; selected core and diagnostic request are preserved.")
        } else if (semantic_n_execution == "isolated") {
          evaluated <- .semantica_run_semantic_n(finalization_path, semantic_n_max_seconds)
          if (!is.null(attr(evaluated, "semantica_rng_after"))) .semantica_rng_restore(attr(evaluated, "semantica_rng_after"))
          attr(evaluated, "semantica_rng_after") <- NULL
          evaluated
        } else {
          semantic_n_arguments$cluster <- cl
          semantic_n_arguments$on_parallel_error <- function(error) record_final_parallel_fallback("semantic-n-sensitivity", error, length(semantic_n_grid_eff))
          semantic_n_arguments$anchor_store <- if (is.null(cl) && request_saved) file.path(finalization_path, "inline-anchors") else NULL
          semantic_n_arguments$diagnostic_id <- request$id
          semantic_n_arguments$log_dir <- evaluation_log_dir
          evaluated <- do.call(evaluate_semantic_n_sensitivity, semantic_n_arguments)
          evaluated$execution$backend <- if (is.null(cl)) "inline_serial" else "inline_parallel"
          if (request_saved) .semantica_optional_checkpoint(list(value = evaluated, rng = .semantica_rng_snapshot()), file.path(finalization_path, "semantic-n-inline-result.rds"))
          evaluated
        }
      })
      finalization_checkpoint$semantic_n_status <- semantic_n_sensitivity_result$status %||% "unavailable"
      .semantica_record_final_esem_fit(evaluation_broker,
        semantic_n_sensitivity_result$execution$new_fit_count %||%
          semantic_n_sensitivity_result$execution$recorded_fits_started %||%
            if (isTRUE(semantic_n_sensitivity_result$available)) semantic_n_refit_count else 0L)
    }

    if (!is.null(validation_data)) {
      response_validation <- .record_final_timing(
        "response_validation_seconds",
        {
          .semantica_record_final_esem_fit(evaluation_broker)
          .semantica_validate_responses(final_syntax, validation_data, best_items,
            factor_assignment, factors, ordered = validation_ordered,
            analysis = response_analysis)
        }
      )
    }

    if (
      final_dddfi &&
      !is.null(final_esem_fit) &&
      isTRUE(lavaan::lavInspect(final_esem_fit, "converged"))
    ) {
      if (verbose) cat("\n  [FINAL DDDFI] Computing direct-discrepancy approximate-fit cutoffs...\n")
      final_dddfi_cutoffs <- .record_final_timing(
        "final_dddfi_seconds",
        compute_dddfi_final_cutoffs(
          esem_fit = final_esem_fit,
          reps = final_dddfi_reps,
          mad_target = final_dddfi_mad_target,
          estimator = model_info$estimator,
          scale = "normal",
          verbose = FALSE
        )
      )
    }
    if (
      final_equivtest &&
      !is.null(final_esem_fit) &&
      isTRUE(lavaan::lavInspect(final_esem_fit, "converged"))
    ) {
      final_equivtest_diagnostic <- .record_final_timing(
        "final_equivtest_seconds",
        compute_equivtest_final_diagnostic(
          final_esem_fit, verbose = FALSE
        )
      )
    }
    if (validation_n_diagnostic && !is.null(final_pfa_diagnostics) &&
        isTRUE(final_pfa_diagnostics$available)) {
      proxy_inadmissible <- requested_esem_search && !isTRUE(final_esem_result$admissible)
      if (proxy_inadmissible && identical(validation_n_on_inadmissible, "skip")) {
        recommended_validation_n <- list(
          available = FALSE, skipped = TRUE, recommended_n = NA_integer_,
          reason = "base_semantic_proxy_esem_inadmissible",
          note = paste(
            "Validation-N planning was skipped because the selected semantic-proxy",
            "ESEM was inadmissible. Increase N cannot repair a structurally",
            "inadmissible proxy model; set validation_planning_on_inadmissible",
            "= 'run' only for a deliberate legacy sensitivity analysis."
          )
        )
        if (verbose) {
          cat("\n  [VALIDATION N] Skipped: selected semantic-proxy ESEM is inadmissible; sample-size planning would be misleading.\n")
        }
      } else {
        if (verbose) cat("\n  [VALIDATION N] Estimating PFA-informed response-data planning N...\n")
        validation_grid_eff <- validation_n_grid
        if (is.null(validation_grid_eff)) {
          validation_grid_eff <- unique(as.integer(round(c(
            reference_n_info$used_n_obs %||% reference_n_info$n_obs,
            1.5 * (reference_n_info$used_n_obs %||% reference_n_info$n_obs),
            2.0 * (reference_n_info$used_n_obs %||% reference_n_info$n_obs),
            3.0 * (reference_n_info$used_n_obs %||% reference_n_info$n_obs),
            validation_n_max
          ))))
        }
        recommended_validation_n <- .record_final_timing(
          "validation_n_seconds",
          estimate_recommended_validation_n(
            final_pfa_diagnostics,
            factor_assignment,
            factors,
            syntax = final_syntax,
            rotation = rotation,
            rotation_args = final_rotation_args,
            estimator = model_info$estimator,
            n_grid = validation_grid_eff,
            reps = validation_n_reps,
            convergence_target = validation_n_convergence,
            max_heywood_rate = validation_n_max_heywood,
            min_recovery = validation_n_min_recovery,
            max_primary_error = validation_n_max_loading_error,
            min_dominance_recovery = validation_n_min_dominance,
            max_crossloading_error = validation_n_max_cross_error,
            max_factor_cor_error = validation_n_max_factor_cor_error,
            max_n = validation_n_max,
            iter_max = min(full_esem_iter_max, 400L),
            seed = NULL,
            verbose = FALSE,
            progress = verbose,
            cluster = cl,
            on_parallel_error = function(error) {
              record_final_parallel_fallback(
                "validation-n", error,
                length(validation_grid_eff) * as.integer(validation_n_reps)
              )
            },
            adaptive = TRUE,
            adaptive_min_reps = min(validation_n_reps, max(5L, ceiling(validation_n_reps / 2L))),
            adaptive_batch_reps = min(10L, validation_n_reps)
          )
        )
        validation_fits_completed <- suppressWarnings(as.integer(
          recommended_validation_n$completed_reps %||%
            sum(recommended_validation_n$grid_results$completed_reps, na.rm = TRUE)
        ))
        if (length(validation_fits_completed) == 1L &&
            is.finite(validation_fits_completed) &&
            validation_fits_completed > 0L) {
          .semantica_record_final_esem_fit(
            evaluation_broker,
            validation_fits_completed
          )
        }
      }
    }
  }

  semantic_similarity_reduction <- compute_semantic_similarity_reduction_summary(
    cos_mat = cosine_sim_matrix,
    pool_items = item.vector,
    pool_factor_assignment = item.factor.lookup,
    selected_items = best_items,
    selected_factor_assignment = factor_assignment,
    factors = factors,
    within_similarity_target = within_similarity_target_eff,
    within_similarity_band = within_similarity_band
  )

  final_content_coverage <- .semantica_content_coverage_profile(
    best_items, factor_assignment, eligible.items, cosine_sim_matrix,
    facet_coverage = final_facet_coverage, duplicate_penalty = final_dup_penalty
  )

  semantic_perturbation_seed <- sample.int(.Machine$integer.max, 1L)
  semantic_resampling_stability <- .record_final_timing(
    "semantic_resampling_seconds",
    tryCatch(
      semantica_semantic_resampling_stability(
        similarity_matrix = cos_sub_best,
        factor_assignment = factor_assignment,
        reps = 1000L,
        seed = semantic_perturbation_seed
      ),
      error = function(e) list(
        status = "unavailable",
        error = conditionMessage(e),
        seed = semantic_perturbation_seed,
        evidence_family = "embedding_semantic",
        participant_based = FALSE,
        note = "Semantic resampling sensitivity could not be computed."
      )
    )
  )

  # Backward-compatible aliases remain present so serialized-result consumers do
  # not fail, but the legacy random half-pair zeroing rule and its uncalibrated
  # 0.10 stable/unstable boundary are no longer used for new analyses.
  semantic_pair_perturbation_stability <- list(
    sem_half_A = NA_real_, sem_half_B = NA_real_, difference = NA_real_,
    stable = NA, classification = "superseded_by_resampling_sensitivity",
    heuristic_threshold = NA_real_, threshold_status = "retired_legacy_heuristic",
    seed = semantic_perturbation_seed,
    method = "stratified_pair_bootstrap_and_item_jackknife",
    resampling = semantic_resampling_stability
  )
  split_half_stability <- semantic_pair_perturbation_stability

  solution_history_list <- if (!is.null(solution_history_env) && solution_history_env$n > 0L) head(solution_history_env$history, solution_history_env$n) else NULL

  search_parallel_fallback_records <- if (length(search_parallel_fallbacks) > 0L) {
    data.frame(
      iteration = vapply(search_parallel_fallbacks, function(x) x$iteration %||% NA_integer_, integer(1L)),
      n_tasks = vapply(search_parallel_fallbacks, function(x) x$n_tasks %||% NA_integer_, integer(1L)),
      message = vapply(search_parallel_fallbacks, function(x) x$message %||% NA_character_, character(1L)),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      iteration = integer(0L), n_tasks = integer(0L),
      message = character(0L), stringsAsFactors = FALSE
    )
  }
  search_parallel_recovery_records <- if (length(search_parallel_recoveries) > 0L) {
    data.frame(
      iteration = vapply(search_parallel_recoveries, function(x) x$iteration %||% NA_integer_, integer(1L)),
      n_tasks = vapply(search_parallel_recoveries, function(x) x$n_tasks %||% NA_integer_, integer(1L)),
      first_message = vapply(search_parallel_recoveries, function(x) x$first_message %||% NA_character_, character(1L)),
      recovered = vapply(search_parallel_recoveries, function(x) isTRUE(x$recovered), logical(1L)),
      retry_message = vapply(search_parallel_recoveries, function(x) x$retry_message %||% NA_character_, character(1L)),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      iteration = integer(0L), n_tasks = integer(0L),
      first_message = character(0L), recovered = logical(0L),
      retry_message = character(0L), stringsAsFactors = FALSE
    )
  }
  final_parallel_fallback_records <- if (length(final_parallel_fallbacks) > 0L) {
    data.frame(
      stage = vapply(final_parallel_fallbacks, function(x) x$stage %||% NA_character_, character(1L)),
      n_tasks = vapply(final_parallel_fallbacks, function(x) x$n_tasks %||% NA_integer_, integer(1L)),
      message = vapply(final_parallel_fallbacks, function(x) x$message %||% NA_character_, character(1L)),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      stage = character(0L), n_tasks = integer(0L),
      message = character(0L), stringsAsFactors = FALSE
    )
  }
  esem_full_retry_records_df <- if (length(esem_full_retry_records) > 0L) {
    data.frame(
      iteration = vapply(esem_full_retry_records, function(x) x$iteration %||% NA_integer_, integer(1L)),
      attempted = vapply(esem_full_retry_records, function(x) x$attempted %||% NA_integer_, integer(1L)),
      recovered = vapply(esem_full_retry_records, function(x) x$recovered %||% NA_integer_, integer(1L)),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      iteration = integer(0L), attempted = integer(0L),
      recovered = integer(0L), stringsAsFactors = FALSE
    )
  }

  run_warnings <- character(0)
  if (isTRUE(final_esem_result$admissibility$details$variance_boundary))
    run_warnings <- c(run_warnings, "Semantic-proxy ESEM has a residual variance at the zero boundary; this is not evidence of perfect psychological reliability.")
  warning_events <- rbind(evaluation_broker$warning_events %||% .semantica_warning_events(), runtime_warning_events)
  for (i in seq_along(bootstrap_esem_records)) warning_events <- rbind(warning_events,
    .semantica_solver_warning_events(bootstrap_esem_records[[i]]$solver$solver_records,
      "bootstrap", as.character(i)))
  calibration_objects <- list(semantic_roc = semantic_roc_cutoffs, semantic_approx = semantic_approx_cutoffs,
    esem_parametric = esem_parametric_cutoffs, final_dfi = final_dfi_cutoffs)
  for (stage in names(calibration_objects)) {
    records <- calibration_objects[[stage]]$simulation_provenance$fit_diagnostics
    for (i in seq_along(records)) warning_events <- rbind(warning_events,
      .semantica_solver_warning_events(records[[i]]$solver_records, stage, as.character(i)))
  }
  warning_events <- rbind(warning_events,
    semantic_n_sensitivity_result$warning_events %||% .semantica_warning_events(),
    final_equivtest_diagnostic$warning_events %||% .semantica_warning_events())
  if (nrow(warning_events)) run_warnings <- unique(c(run_warnings,
    paste0(warning_events$stage, ": ", warning_events$message)))
  fit_refs <- final_esem_result$fit_reference_diagnostics
  if (!is.null(fit_refs) && any(!fit_refs$met | is.na(fit_refs$met)))
    run_warnings <- c(run_warnings, paste0("Global semantic-proxy fit references not met or unavailable: ",
      paste(fit_refs$metric[is.na(fit_refs$met) | !fit_refs$met], collapse = ", "),
      ". These references are separate from the structural acceptance guards."))
  proxy_quality_reasons <- character(0L)
  if (length(repair_infeasible_reasons) > 0L) {
    proxy_quality_reasons <- c(proxy_quality_reasons, repair_infeasible_reasons)
  }
  if (identical(final_structure_repair_diagnostics$reason, "pool_infeasible_no_repair_capacity")) {
    run_warnings <- c(run_warnings, sprintf(
      "Final structure repair skipped because the pool has no meaningful same-factor repair capacity: %s",
      final_structure_repair_diagnostics$note %||% paste(repair_infeasible_reasons, collapse = "; ")
    ))
  }
  if (isTRUE(final_structure_repair_diagnostics$time_budget_exhausted)) {
    run_warnings <- c(run_warnings, sprintf(
      paste0(
        "Final structure repair stopped launching new exact fits at the %.2fs deadline; ",
        "actual elapsed %.2fs can exceed the deadline by at most the in-flight fit"
      ),
      final_structure_repair_max_seconds,
      final_structure_repair_diagnostics$elapsed_seconds %||% NA_real_
    ))
  }
  if (isTRUE(final_structure_repair_diagnostics$eval_budget_exhausted)) {
    run_warnings <- c(run_warnings, sprintf(
      "Final structure repair reached the %.0f-evaluation budget",
      final_structure_repair_max_evals
    ))
  }
  if (nrow(search_parallel_fallback_records) > 0L) {
    first_parallel_error <- search_parallel_fallback_records$message[[1L]]
    if (is.na(first_parallel_error) || !nzchar(first_parallel_error)) {
      first_parallel_error <- "parallel worker communication failed"
    }
    parallel_fallback_tasks <- search_parallel_fallback_records$n_tasks
    parallel_setup_fallbacks <- sum(!is.finite(parallel_fallback_tasks) | parallel_fallback_tasks <= 0L, na.rm = TRUE)
    parallel_dispatch_fallbacks <- sum(is.finite(parallel_fallback_tasks) & parallel_fallback_tasks > 0L, na.rm = TRUE)
    parallel_dispatch_tasks <- sum(parallel_fallback_tasks[is.finite(parallel_fallback_tasks) & parallel_fallback_tasks > 0L], na.rm = TRUE)
    parallel_parts <- character(0L)
    if (parallel_setup_fallbacks > 0L) {
      parallel_parts <- c(parallel_parts, sprintf(
        "parallel setup failed %d time(s); ESEM evaluation continued serially",
        parallel_setup_fallbacks
      ))
    }
    if (parallel_dispatch_fallbacks > 0L) {
      parallel_parts <- c(parallel_parts, sprintf(
        "parallel dispatch failed %d time(s); %d candidate job(s) were retried serially with unchanged task seeds",
        parallel_dispatch_fallbacks,
        parallel_dispatch_tasks
      ))
    }
    run_warnings <- c(run_warnings, sprintf(
      "Search-time ESEM %s. First error: %s",
      paste(parallel_parts, collapse = "; "),
      first_parallel_error
    ))
  }
  if (nrow(esem_full_retry_records_df) > 0L) {
    run_warnings <- c(run_warnings, sprintf(
      "Search-time fast ESEM failed completely at %d checkpoint(s); full-solver retry recovered %d of %d candidate fit(s)",
      nrow(esem_full_retry_records_df),
      sum(esem_full_retry_records_df$recovered, na.rm = TRUE),
      sum(esem_full_retry_records_df$attempted, na.rm = TRUE)
    ))
  }
  if (requested_esem_search && identical(esem_search_feasibility$risk, "high")) {
    run_warnings <- c(run_warnings, sprintf(
      "ESEM search feasibility preflight flagged high operational risk: %s",
      paste(esem_search_feasibility$reasons, collapse = "; ")
    ))
  }
  if (!is.null(dfi_cutoffs) && isTRUE(dfi_cutoffs$was_degenerate)) run_warnings <- c(run_warnings, "DFI cutoffs degenerate -- heuristics used")
  if (.semantica_bootstrap_esem_unavailable(
    requested_esem_search, dfi_enabled, bootstrap_params, shared_search_calibration
  )) {
    run_warnings <- c(run_warnings, sprintf("Bootstrap ESEM failed -- %s fallback", dfi_loading_source))
  }
  if (requested_esem_search && isTRUE(dfi_auto_skipped_semantic_roc)) {
    run_warnings <- c(run_warnings, sprintf(
      "Semantic-ROC ESEM DFI skipped by auto calibration for %s; active search cutoffs: %s",
      dfi_auto_skip_reason,
      cutoff_source
    ))
    if (isTRUE(dfi_auto_skipped_semantic_approx)) {
      run_warnings <- c(run_warnings, sprintf(
        "Semantic-approximate ESEM DFI skipped by serial high-dimensional auto calibration; active search cutoffs: %s",
        cutoff_source
      ))
    }
  } else if (requested_esem_search && dfi_mode %in% c("auto", "semantic_roc_dfi") &&
             .semantica_dfi_stage_failed(semantic_roc_cutoffs)) {
    run_warnings <- c(run_warnings, sprintf(
      "Semantic-ROC ESEM DFI unavailable (%s) -- fallback cutoffs used",
      .semantica_dfi_failure_reason(semantic_roc_cutoffs)
    ))
  } else if (requested_esem_search && dfi_mode %in% c("auto", "semantic_roc_dfi") && is.null(semantic_roc_cutoffs)) {
    run_warnings <- c(run_warnings, "Semantic-ROC ESEM DFI unavailable -- fallback cutoffs used")
  }
  if (!.semantica_dfi_stage_failed(semantic_roc_cutoffs) &&
      !is.null(semantic_roc_cutoffs) && isTRUE(semantic_roc_cutoffs$was_degenerate)) {
    run_warnings <- c(run_warnings, "Semantic-ROC ESEM DFI cutoffs degenerate -- fallback cutoffs used")
  }
  if (requested_esem_search &&
      dfi_mode %in% c("auto", "semantic_roc_dfi", "semantic_approx_dfi") &&
      !isTRUE(dfi_auto_skipped_semantic_approx) &&
      !.semantica_dfi_stage_usable(semantic_approx_cutoffs) &&
      !.semantica_dfi_stage_usable(semantic_roc_cutoffs)) {
    if (.semantica_dfi_stage_failed(semantic_approx_cutoffs)) {
      run_warnings <- c(run_warnings, sprintf(
        "Semantic-approximate ESEM DFI unavailable (%s) -- fallback cutoffs used",
        .semantica_dfi_failure_reason(semantic_approx_cutoffs)
      ))
    } else if (is.null(semantic_approx_cutoffs)) {
      run_warnings <- c(run_warnings, "Semantic-approximate ESEM DFI unavailable -- fallback cutoffs used")
    }
  }
  if (!.semantica_dfi_stage_failed(semantic_approx_cutoffs) &&
      !is.null(semantic_approx_cutoffs) && isTRUE(semantic_approx_cutoffs$was_degenerate)) {
    run_warnings <- c(run_warnings, "Semantic-approximate ESEM DFI cutoffs unusually permissive -- fallback cutoffs used")
  }
  if (requested_esem_search && identical(dfi_mode, "auto") &&
      identical(dfi_fallback_policy, "requested_only") &&
      !active_cutoff_stage %in% c("semantic_roc", "semantic_approx", "esem_parametric")) {
    run_warnings <- c(run_warnings, sprintf(
      "DFI mode 'auto' used its internal calibration ladder despite fallback_policy = 'requested_only'; active search cutoffs: %s",
      cutoff_source
    ))
  }
  if (requested_esem_search &&
      dfi_mode %in% c("auto", "semantic_roc_dfi", "semantic_approx_dfi", "esem_parametric_dfi") &&
      !.semantica_dfi_stage_usable(esem_parametric_cutoffs) &&
      !.semantica_dfi_stage_usable(semantic_approx_cutoffs) &&
      !.semantica_dfi_stage_usable(semantic_roc_cutoffs)) {
    if (.semantica_dfi_stage_failed(esem_parametric_cutoffs)) {
      run_warnings <- c(run_warnings, sprintf(
        "ESEM-parametric DFI unavailable (%s) -- fallback cutoffs used",
        .semantica_dfi_failure_reason(esem_parametric_cutoffs)
      ))
    } else if (is.null(esem_parametric_cutoffs)) {
      run_warnings <- c(run_warnings, "ESEM-parametric DFI unavailable -- fallback cutoffs used")
    }
  }
  if (isTRUE(dfi_weight_cap_applied)) {
    run_warnings <- c(run_warnings, dfi_weight_policy$note)
  }
  if (final_dfi_recalibrate && requested_esem_search &&
      dfi_mode %in% c("auto", "semantic_roc_dfi", "semantic_approx_dfi", "esem_parametric_dfi") &&
      !.semantica_dfi_stage_usable(final_dfi_cutoffs)) {
    if (.semantica_dfi_stage_failed(final_dfi_cutoffs)) {
      run_warnings <- c(run_warnings, sprintf(
        "Final ESEM DFI recalibration unavailable (%s) -- search cutoffs reported",
        .semantica_dfi_failure_reason(final_dfi_cutoffs)
      ))
    } else if (is.null(final_dfi_cutoffs)) {
      run_warnings <- c(run_warnings, "Final ESEM DFI recalibration unavailable -- search cutoffs reported")
    }
  }
  if (final_dddfi && is.null(final_dddfi_cutoffs)) {
    run_warnings <- c(run_warnings, "Final DDDFI unavailable -- ESEM-parametric cutoffs reported")
  }
  if (final_equivtest && (is.null(final_equivtest_diagnostic) ||
      !identical(final_equivtest_diagnostic$status, "available"))) {
    run_warnings <- c(run_warnings, "Final dynamic equivalence-test diagnostic unavailable")
  }
  if (!isTRUE(final_esem_result$admissible)) {
    final_reasons <- final_esem_result$admissibility$reasons %||%
      "no admissible ESEM solution"
    run_warnings <- c(run_warnings, sprintf(
      "Final ESEM diagnostics unavailable -- %s",
      paste(final_reasons, collapse = ", ")
    ))
  }
  if (validation_n_diagnostic && !is.null(recommended_validation_n) &&
      isTRUE(recommended_validation_n$skipped)) {
    run_warnings <- c(
      run_warnings,
      "Validation-N planning was intentionally skipped because the selected semantic-proxy ESEM was inadmissible"
    )
  } else if (validation_n_diagnostic && (is.null(recommended_validation_n) ||
      !isTRUE(recommended_validation_n$available) ||
      !is.finite(recommended_validation_n$recommended_n))) {
    run_warnings <- c(run_warnings, "Recommended validation-N diagnostic unavailable or no candidate N met criteria")
  }
  if (semantic_n_sensitivity && (is.null(semantic_n_sensitivity_result) ||
      !isTRUE(semantic_n_sensitivity_result$available))) {
    run_warnings <- c(run_warnings, "Semantic proxy N-sensitivity diagnostic unavailable")
  }
  if (!is.null(semantic_n_sensitivity_result) &&
      isTRUE(semantic_n_sensitivity_result$available) &&
      identical(semantic_n_sensitivity_result$summary$structurally_stable, FALSE)) {
    run_warnings <- c(run_warnings, "Selected semantic-proxy ESEM structure changed across reference-N anchors")
  }
  if (!is.null(final_pfa_diagnostics) && !isTRUE(final_pfa_diagnostics$available)) {
    run_warnings <- c(run_warnings, sprintf("Sample-free PFA unavailable -- %s", final_pfa_diagnostics$note %||% "diagnostic failed"))
  }
  if (duplicate_clusters$n_clusters > 0L && isTRUE(duplicate_guard_infeasible)) {
    run_warnings <- c(run_warnings, sprintf(
      "Duplicate-cluster guard infeasible for factor(s): %s; duplicate penalty remained active",
      paste(duplicate_feasibility$factor[!duplicate_feasibility$feasible], collapse = ", ")
    ))
  }
  if (!is.null(final_pfa_diagnostics) && isTRUE(final_pfa_diagnostics$available) &&
      length(final_pfa_diagnostics$missing_factors) > 0L) {
    run_warnings <- c(run_warnings, sprintf(
      "Companion PFA (%s) has no distinct dominant component assigned to: %s. This is an extraction-specific semantic-proxy descriptor.",
      final_pfa_diagnostics$extraction %||% "unspecified extraction", paste(final_pfa_diagnostics$missing_factors, collapse = ", ")
    ))
  }
  if (!is.null(final_pfa_diagnostics) && isTRUE(final_pfa_diagnostics$available) &&
      is.finite(pfa_max_abs_loading) &&
      (final_pfa_diagnostics$boundary_loading_count %||% 0L) > 0L) {
    run_warnings <- c(run_warnings, sprintf(
      "Sample-free PFA found %d loading(s) above the configured ceiling %.3f; interpret the PFA map as structurally unstable.",
      as.integer(final_pfa_diagnostics$boundary_loading_count),
      pfa_max_abs_loading
    ))
  }
  final_guard_penalty <- compute_psychometric_guard_penalty(
    final_esem_result,
    min_ave = psychometric_guard_min_ave,
    min_primary_loading = psychometric_guard_min_loading,
    min_primary_prop_ge_50 = psychometric_guard_min_primary_ge_50,
    min_simple_structure = psychometric_guard_min_simple_structure,
    min_correct_dominance = psychometric_guard_min_dominance,
    max_cross_loading = psychometric_guard_max_cross_loading,
    htmt_guard_threshold = if (isTRUE(psychometric_guard_include_htmt)) htmt_threshold else Inf,
    pfa_result = final_pfa_diagnostics,
    pfa_max_abs_loading = pfa_max_abs_loading,
    ave_warning_action = psychometric_guard_ave_warning_action,
    guard_action = psychometric_guard_action
  )
  final_guard_diagnostics <- attr(final_guard_penalty, "diagnostics", exact = TRUE) %||% list()
  final_guard_violation <- .semantica_guard_violation(final_guard_diagnostics)
  structure_flags <- .semantica_guard_failure_reasons(final_guard_diagnostics)

  if (!isTRUE(final_esem_result$admissible)) {
    proxy_quality_reasons <- c(
      proxy_quality_reasons,
      "final semantic-proxy ESEM inadmissible or unavailable"
    )
  } else if (length(structure_flags)) {
    proxy_quality_reasons <- c(proxy_quality_reasons, structure_flags)
    run_warnings <- c(run_warnings, sprintf(
      "Final sample-free structural references not met: %s.",
      paste(structure_flags, collapse = "; ")
    ))
  }
  if (isTRUE(final_esem_result$admissible) &&
      !isTRUE(psychometric_guard_include_htmt) &&
      is.finite(final_esem_result$htmt_max %||% NA_real_) &&
      final_esem_result$htmt_max > htmt_threshold) {
    run_warnings <- c(run_warnings, sprintf(
      "Final HTMT-like overlap %.3f exceeds the %.3f reference but HTMT was diagnostic-only for the objective.",
      final_esem_result$htmt_max, htmt_threshold
    ))
  }
  if (run_esem_during_search && esem_failures > 0L) {
    run_warnings <- c(run_warnings, sprintf(
      "Search-time ESEM scoring failed for %d of %d unique fitted candidates",
      esem_failures, esem_attempts
    ))
  }
  fallback_final_statuses <- c(
    "semantic_fallback_no_admissible_search_esem",
    "pfa_fallback_no_admissible_search_esem",
    "semantic_fallback_no_admissible_archive_esem",
    "pfa_fallback_no_admissible_archive_esem"
  )
  if (search_guidance_status %in% fallback_final_statuses) {
    run_warnings <- c(
      run_warnings,
      if (grepl("^pfa_", search_guidance_status)) {
        "No admissible search/archive ESEM solution was found; final selection used the explicit PFA/semantic fallback objective"
      } else {
        "No admissible search/archive ESEM solution was found; final selection used the explicit semantic fallback objective"
      }
    )
  } else if (identical(search_guidance_status, "esem_guided_with_checkpoint_fallbacks")) {
    run_warnings <- c(
      run_warnings,
      "Admissible search-time ESEM fits were found; one or more checkpoints used the configured fallback"
    )
  }

  proxy_quality_status <- if (length(repair_infeasible_reasons) > 0L) {
    "failed_pool_feasibility"
  } else if (!isTRUE(final_esem_result$admissible)) {
    "proxy_evidence_incomplete"
  } else if (psychometric_guard_action == "report_only") {
    "proxy_references_reported"
  } else if (!isTRUE(final_guard_diagnostics$passed)) {
    "failed_structural_guard"
  } else if (length(run_warnings) > 0L) {
    "proxy_warnings"
  } else {
    "proxy_guards_passed"
  }
  proxy_quality <- list(
    status = proxy_quality_status,
    reasons = unique(proxy_quality_reasons),
    participant_based = FALSE,
    note = paste(
      "Backward-compatible summary status derived from the multidimensional proxy-evidence profile.",
      "A structural-reference failure is not treated as a global construct-validity verdict;",
      "participant-response validation remains separate."
    ),
    structural_guard = final_guard_diagnostics,
    structural_guard_violation = final_guard_violation,
    global_validity_interpretation = "not_inferred_from_sample_free_proxy_diagnostics"
  )
  structural_guard <- list(
    action = psychometric_guard_action,
    selection_active = psychometric_guard_action != "report_only",
    passed = isTRUE(final_guard_diagnostics$passed),
    diagnostics = final_guard_diagnostics,
    violation = final_guard_violation
  )
  eligible_for_participant_validation <- if (psychometric_guard_action == "report_only") {
    NA
  } else proxy_quality_status %in% c(
    "proxy_guards_passed", "proxy_warnings"
  ) && isTRUE(preaco_feasibility_gate$feasible) &&
    isTRUE(final_esem_result$admissible) && isTRUE(final_guard_diagnostics$passed)
  validation_status <- if (is.na(eligible_for_participant_validation)) {
    "not_assessed_report_only"
  } else if (eligible_for_participant_validation) {
    "eligible_for_participant_validation"
  } else {
    "not_eligible_for_participant_validation"
  }

  dfi_stage_results <- list(
    search_semantic_roc = semantic_roc_cutoffs,
    search_semantic_approx = semantic_approx_cutoffs,
    search_esem_parametric = esem_parametric_cutoffs,
    search_strict = strict_dfi_cutoffs,
    final_recalibration = final_dfi_cutoffs,
    final_dddfi = final_dddfi_cutoffs
  )
  dfi_stage_fits <- vapply(dfi_stage_results, function(x) {
    telemetry <- x$telemetry %||% NULL
    if (is.null(telemetry) || isTRUE(telemetry$cache_hit)) return(0L)
    n <- suppressWarnings(as.integer(telemetry$completed_reps %||% 0L))
    if (length(n) != 1L || !is.finite(n) || n < 0L) 0L else n
  }, integer(1L))
  evaluation_broker$dfi_fits_started <- sum(dfi_stage_fits)
  dfi_elapsed_seconds <- sum(vapply(dfi_stage_results, function(x) {
    value <- suppressWarnings(as.numeric(x$telemetry$elapsed_seconds %||% 0))
    if (length(value) != 1L || !is.finite(value) || value < 0) 0 else value
  }, numeric(1L)))
  dfi_uninstrumented_stages <- names(dfi_stage_results)[vapply(
    dfi_stage_results,
    function(x) !is.null(x) && is.null(x$telemetry),
    logical(1L)
  )]

  evaluation_telemetry <- .semantica_evaluation_snapshot(evaluation_broker)
  evaluation_telemetry$dfi_stage_fits_started <- dfi_stage_fits
  evaluation_telemetry$dfi_uninstrumented_stages <- dfi_uninstrumented_stages
  evaluation_telemetry$dfi_accounting_note <- paste(
    "DFI counts cover SEMANTICA simulation jobs that expose telemetry;",
    "third-party dynamic/DDD-FI internals may not expose individual fit starts."
  )
  esem_attempts <- evaluation_telemetry$esem_fits_started
  esem_successes <- evaluation_telemetry$esem_fits_admissible
  esem_failures <- evaluation_telemetry$esem_fits_failed
  esem_search_reliability <- if (length(esem_search_reliability_history)) {
    do.call(rbind, esem_search_reliability_history)
  } else {
    data.frame(
      iteration = integer(0L), attempted = integer(0L), admissible = integer(0L),
      admissibility_rate = numeric(0L), base_weight = numeric(0L),
      effective_weight = numeric(0L), stringsAsFactors = FALSE
    )
  }

  safe_version <- function(package) {
    # Read installed metadata without loading optional namespaces. Some optional
    # accelerators (notably torch) initialize native runtimes during namespace
    # loading; reproducibility metadata must never trigger that side effect.
    desc <- tryCatch(
      utils::packageDescription(package, fields = "Version"),
      error = function(e) NA_character_
    )
    value <- suppressWarnings(as.character(desc[[1L]] %||% desc))
    if (!length(value) || is.na(value) || !nzchar(value)) NA_character_ else value
  }
  reproducibility_metadata <- list(
    semantica_version = safe_version("SEMANTICA"),
    r_version = R.version.string,
    package_versions = list(
      lavaan = safe_version("lavaan"),
      Matrix = safe_version("Matrix"),
      dynamic = safe_version("dynamic"),
      parallelly = safe_version("parallelly"),
      torch = safe_version("torch")
    ),
    rng_kind = rng_kind_initial,
    master_seed = seed,
    initial_rng_state = rng_state_initial,
    calibration_rng_entry_state = calibration_rng_state,
    calibration_rng_exit_state = calibration_rng_exit,
    semantic_pair_perturbation_seed = semantic_perturbation_seed,
    search_esem_task_seeds = if (length(esem_task_seed_records) > 0L) {
      do.call(rbind, esem_task_seed_records)
    } else {
      data.frame(
        iteration = integer(0L), candidate_key = character(0L),
        seed = integer(0L), stringsAsFactors = FALSE
      )
    },
    search_esem_parallel_fallbacks = search_parallel_fallback_records,
    search_esem_parallel_recoveries = search_parallel_recovery_records,
    final_parallel_fallbacks = final_parallel_fallback_records,
    dfi_task_seeds = lapply(dfi_stage_results, function(stage) {
      stage$telemetry$task_seeds %||% integer(0L)
    }),
    effective_workers = n.cores,
    requested_workers = requested_n_cores,
    optimizer = list(
      ants = ants, search_patience = search_patience, max_patience = search_patience,
      legacy_max_iter = max.iter, max_total_iter = max_total_iter,
      max_esem_fits = max_esem_fits, esem_every = esem_every, esem_cadence_mode = esem_cadence_mode,
      esem_eval_top_k = esem_eval_top_k_eff,
      esem_exploration_slots = esem_exploration_slots,
      esem_shortlist_policy = esem_shortlist_policy, esem_rng_policy = esem_rng_policy,
      candidate_master_seed = candidate_master_seed,
      objective_polish = objective_polish_diagnostics,
      proposal_rescue = proposal_rescue_diagnostics, proposal_diagnostics = proposal_diagnostics,
      esem_search_requested = requested_esem_search,
      run_esem_during_search = run_esem_during_search,
      esem_search_reliability = esem_search_reliability,
      pfa_mode = pfa_mode, pfa_failure_policy = pfa_failure_policy,
      pfa_every = pfa_every,
      archive_stable_window = archive_stable_window,
      structural_archive_stable_window = structural_archive_stable_window,
      min_successful_pfa_checkpoints = min_successful_pfa_checkpoints,
      min_successful_esem_checkpoints = min_successful_esem_checkpoints,
      evidence_archive_sizes = vapply(elite_archives, length, integer(1L)),
      initialization_candidates = length(initialization_entries),
      initialization_finalists = sum(vapply(elite_archive, function(e)
        identical(e$origin, "initialization"), logical(1L))),
      finalist_budget = elite_k,
      finalist_count = length(elite_archive),
      finalist_source_tracks = lapply(elite_archive, function(e) e$source_tracks %||% e$score_type %||% NA_character_),
      objective_schema = objective_schema,
      pheromone_update = pheromone_update,
      evaporation = evaporation_resolved,
      fixed_evaporation = fixed_evaporation
    ),
    semantic_proxy = list(
      reference_n = reference_n_info,
      cosine_adjustment = NA_character_,
      dfi_mode = dfi_mode
    )
  )
  finalization_seconds <- proc.time()[["elapsed"]] - finalization_started
  resource_telemetry <- .semantica_resource_telemetry(
    resource_plan,
    elapsed_seconds = proc.time()[["elapsed"]] - aco_start_time
  )
  resource_telemetry$workers_created <- if (use_parallel) n.cores else 0L
  resource_telemetry$search_esem_parallel_fallbacks <- nrow(search_parallel_fallback_records)
  resource_telemetry$search_esem_parallel_recovery_attempts <- nrow(search_parallel_recovery_records)
  resource_telemetry$search_esem_parallel_recoveries <- sum(search_parallel_recovery_records$recovered, na.rm = TRUE)
  search_parallel_tasks <- search_parallel_fallback_records$n_tasks
  resource_telemetry$search_esem_parallel_setup_fallbacks <- sum(
    !is.finite(search_parallel_tasks) | search_parallel_tasks <= 0L,
    na.rm = TRUE
  )
  resource_telemetry$search_esem_parallel_dispatch_fallbacks <- sum(
    is.finite(search_parallel_tasks) & search_parallel_tasks > 0L,
    na.rm = TRUE
  )
  resource_telemetry$search_esem_parallel_fallback_tasks <- sum(
    search_parallel_tasks[is.finite(search_parallel_tasks) & search_parallel_tasks > 0L],
    na.rm = TRUE
  )
  resource_telemetry$search_esem_parallel_fallback_messages <- unique(
    search_parallel_fallback_records$message[
      !is.na(search_parallel_fallback_records$message) &
        nzchar(search_parallel_fallback_records$message)
    ]
  )
  resource_telemetry$final_parallel_fallbacks <- nrow(final_parallel_fallback_records)
  resource_telemetry$final_parallel_fallback_tasks <- sum(
    final_parallel_fallback_records$n_tasks,
    na.rm = TRUE
  )
  resource_telemetry$final_parallel_fallback_messages <- unique(
    final_parallel_fallback_records$message[
      !is.na(final_parallel_fallback_records$message) &
        nzchar(final_parallel_fallback_records$message)
    ]
  )
  resource_telemetry$search_esem_full_retry_checkpoints <- nrow(esem_full_retry_records_df)
  resource_telemetry$search_esem_full_retry_attempts <- sum(
    esem_full_retry_records_df$attempted,
    na.rm = TRUE
  )
  resource_telemetry$search_esem_full_retry_recovered <- sum(
    esem_full_retry_records_df$recovered,
    na.rm = TRUE
  )
  performance <- list(
    resource = resource_telemetry,
    compute = list(
      requested_device = "cpu",
      resolved_device = "cpu",
      note = "lavaan, DFI, PFA, and ACO execution remain CPU-based."
    ),
    timing = list(
      warmup_and_search_dfi_seconds = unname(search_started - aco_start_time),
      aco_search_seconds = unname(aco_search_seconds),
      esem_search_seconds = unname(esem_search_seconds),
      dfi_reported_seconds = unname(dfi_elapsed_seconds),
      finalization_seconds = unname(finalization_seconds),
      finalization_breakdown_seconds = final_timing,
      total_seconds = unname(proc.time()[["elapsed"]] - aco_start_time)
    ),
    evaluations = evaluation_telemetry,
    candidate_evaluations = candidate_evaluations,
    iterations = iteration
  )

  pfa_esem_discrepancy <- semantica_pfa_esem_discrepancy(
    final_pfa_diagnostics, final_esem_result
  )
  final_esem_state <- semantica_esem_state(
    requested = TRUE, attempted = TRUE, esem_result = final_esem_result,
    failure_reason = final_esem_result$admissibility$reasons %||% NULL,
    fallback_policy = esem_failure_policy, stage = "final"
  )

  selection_semantic_context <- tryCatch(
    semantica_selection_context(
      cosine_sim_matrix[item.vector, item.vector, drop = FALSE],
      item.factor.lookup[item.vector],
      best_items
    ),
    error = function(e) list(
      status = "unavailable", reason = conditionMessage(e),
      selection_conditioned = TRUE, participant_based = FALSE
    )
  )
  if (is.list(selection_semantic_context) && identical(selection_semantic_context$status %||% "", "computed")) {
    selection_semantic_context$pool_scope <- "aco_eligible_candidate_pool_after_guards"
  }
  factor_semantic_diagnostics <- selection_semantic_context$selected_factor_diagnostics %||% NULL
  dimensionality_mode <- if (length(unique(as.character(factors))) == 1L) "unidimensional" else "multidimensional"
  unidimensional_diagnostics <- if (identical(dimensionality_mode, "unidimensional")) {
    .semantica_unidimensional_proxy_diagnostics(
      final_esem_result, final_esem_cor, selection_semantic_context
    )
  } else NULL

  # Typed evidence records keep "not obtained" distinct from an observed poor
  # value. They are reporting/provenance metadata and do not modify scoring.
  selection_context_record <- if (identical(selection_semantic_context$status %||% "", "computed")) {
    .semantica_evidence_record(
      "computed", value = selection_semantic_context, participant_based = FALSE,
      selection_conditioned = TRUE,
      evidence_scope = "aco_eligible_candidate_pool_and_selected_set"
    )
  } else {
    .semantica_evidence_record(
      "unavailable", value = selection_semantic_context,
      reason = selection_semantic_context$reason %||% "selection semantic context unavailable",
      participant_based = FALSE, selection_conditioned = TRUE,
      evidence_scope = "aco_eligible_candidate_pool_and_selected_set"
    )
  }
  pfa_record <- if (identical(pfa_mode, "off")) {
    .semantica_evidence_record(
      "not_requested",
      reason = if (identical(dimensionality_mode, "unidimensional")) {
        "PFA factor-recovery/partition diagnostics are not applicable to a one-factor model."
      } else NULL,
      participant_based = FALSE, selection_conditioned = TRUE,
      evidence_scope = "selected semantic proxy"
    )
  } else if (isTRUE(final_pfa_diagnostics$available)) {
    .semantica_evidence_record(
      "computed", value = final_pfa_diagnostics, participant_based = FALSE,
      selection_conditioned = TRUE, evidence_scope = "selected semantic proxy"
    )
  } else if (identical(pfa_failure_policy, "semantic_fallback")) {
    .semantica_evidence_record(
      "fallback", value = final_pfa_diagnostics,
      reason = final_pfa_diagnostics$note %||% "PFA unavailable; semantic fallback used where needed",
      participant_based = FALSE, selection_conditioned = TRUE,
      evidence_scope = "selected semantic proxy"
    )
  } else {
    .semantica_evidence_record(
      "unavailable", value = final_pfa_diagnostics,
      reason = final_pfa_diagnostics$note %||% "PFA unavailable",
      participant_based = FALSE, selection_conditioned = TRUE,
      evidence_scope = "selected semantic proxy"
    )
  }
  esem_record <- if (isTRUE(final_esem_result$admissible)) {
    .semantica_evidence_record(
      "computed", value = final_esem_state, participant_based = FALSE,
      selection_conditioned = TRUE, evidence_scope = "selected semantic proxy"
    )
  } else if (grepl("fallback", archive_selection_mode %||% "", fixed = TRUE)) {
    .semantica_evidence_record(
      "fallback", value = final_esem_state,
      reason = paste(final_esem_result$admissibility$reasons %||% "final ESEM inadmissible", collapse = ", "),
      participant_based = FALSE, selection_conditioned = TRUE,
      evidence_scope = "selected semantic proxy"
    )
  } else {
    .semantica_evidence_record(
      "unavailable", value = final_esem_state,
      reason = paste(final_esem_result$admissibility$reasons %||% "final ESEM unavailable", collapse = ", "),
      participant_based = FALSE, selection_conditioned = TRUE,
      evidence_scope = "selected semantic proxy"
    )
  }
  unidimensional_record <- if (identical(dimensionality_mode, "unidimensional")) {
    if (identical(unidimensional_diagnostics$status %||% "", "computed")) {
      .semantica_evidence_record(
        "computed", value = unidimensional_diagnostics, participant_based = FALSE,
        selection_conditioned = TRUE, evidence_scope = "selected one-factor semantic proxy"
      )
    } else {
      .semantica_evidence_record(
        "unavailable", value = unidimensional_diagnostics,
        reason = "One-factor structural proxy diagnostics were unavailable.",
        participant_based = FALSE, selection_conditioned = TRUE,
        evidence_scope = "selected one-factor semantic proxy"
      )
    }
  } else NULL
  evidence_records <- list(
    selection_semantic_context = selection_context_record,
    pfa = pfa_record,
    esem = esem_record,
    unidimensional_structure = unidimensional_record
  )

  nominal_proposals_drawn <- as.numeric(ants) * as.numeric(iteration)
  eligible_total_exact <- eligible_search_space$total_combinations_exact %||% NA_real_
  eligible_search_space$aco_effort <- list(
    iterations_completed = as.integer(iteration),
    ants_per_iteration = as.integer(ants),
    nominal_proposals_drawn = nominal_proposals_drawn,
    nominal_proposal_to_space_ratio = if (is.finite(eligible_total_exact) && eligible_total_exact > 0) {
      nominal_proposals_drawn / eligible_total_exact
    } else NA_real_,
    unique_space_coverage_not_claimed = TRUE,
    note = paste(
      "Nominal proposals are not unique search-space coverage because ACO can",
      "revisit candidate forms. The ratio is descriptive only and does not",
      "establish optimization adequacy or global optimality."
    )
  )

  objective_evidence_regime <- archive_selection_mode
  pfa_component_used <- identical(pfa_mode, "objective") && pfa_weight > 0 &&
    (is.finite(final_pfa_objective_score) || identical(pfa_failure_policy, "penalize"))

  # Headline evidence accounting is source-family based rather than metric-count
  # based. Semantic discrimination, PFA, ESEM, HTMT-like overlap, and semantic
  # DFI are intentionally grouped because they are transformations of the same
  # embedding-derived representation and therefore are not independent
  # validation replications.
  participant_response_available <- !is.null(response_validation) &&
    !is.null(response_validation$result)
  validity_dimensions <- .semantica_proxy_validity_dimensions(
    structural_diagnostics = final_guard_diagnostics,
    content_coverage = final_content_coverage,
    operational_feasible = isTRUE(preaco_feasibility_gate$feasible),
    participant_response_available = participant_response_available,
    nomological_proxy_available = !is.null(expected_factor_relations) &&
      is.finite(nomological_weight) && nomological_weight > 0,
    representation_note = paste(
      "Semantic/PFA/ESEM diagnostics share the same embedding representation;",
      "preprocessing sensitivity and resampling diagnostics should be interpreted",
      "as robustness evidence rather than independent validation."
    ),
    content_alignment_available = if (identical(content_alignment_mode, "off")) {
      NA
    } else {
      any(c(
        "semantica_factor_alignment_status",
        "semantica_factor_aligned",
        "semantica_content_guard_pass"
      ) %in% names(df))
    }
  )
  evidence_profile <- list(
    schema = .semantica_decision_policy()$evidence_schema_version,
    source_families = data.frame(
      family = c("theory_constraints", "embedding_semantic_structural", "participant_response"),
      status = c(
        "available",
        "available",
        if (participant_response_available) "available" else "not_supplied"
      ),
      independent_of_embedding = c(TRUE, FALSE, TRUE),
      selection_conditioned = c(FALSE, TRUE, participant_response_available),
      stringsAsFactors = FALSE
    ),
    embedding_subdiagnostics = c(
      "semantic_discrimination", "content_alignment", "pfa_proxy",
      "esem_proxy", "htmt_like_proxy", "semantic_dfi_when_enabled"
    ),
    analysis_source_family_count = 2L + as.integer(participant_response_available),
    independent_empirical_evidence_family_count = as.integer(participant_response_available),
    participant_response_family_available = participant_response_available,
    validity_dimensions = validity_dimensions,
    overall_interpretation = validity_dimensions$overall_interpretation,
    selection_conditioned = TRUE,
    dfi_evidence_role = "secondary_semantic_proxy_cutoff_sensitivity_not_independent_evidence",
    reference_n_role = "proxy_fit_sensitivity_anchor_not_observed_or_recommended_participant_sample_size",
    dependency_note = paste(
      "Embedding-derived semantic, PFA, ESEM, HTMT-like, and DFI quantities are",
      "subdiagnostics of one source family, not independent confirmations."
    ),
    interpretation = if (participant_response_available) {
      paste(
        "Independent participant-response evidence was supplied in addition to",
        "the embedding-semantic family; keep their inferential roles separate."
      )
    } else {
      paste(
        "The selected form is supported by theory constraints and one",
        "embedding-derived evidence family only; no participant-response evidence",
        "was supplied to this run."
      )
    }
  )

  objective_context <- list(
    value = archive_final_scores[best_archive_idx],
    type = "optimization_utility",
    decision_policy = .semantica_policy_metadata(),
    selection_mode = archive_selection_mode,
    search_guidance_status = search_guidance_status,
    evidence_regime = objective_evidence_regime,
    search_calibration_id = search_calibration_record$calibration_id,
    objective_schema = objective_schema,
    components = list(
      semantic = is.null(.content_policy),
      pfa = pfa_component_used,
      esem = objective_evidence_regime %in% c("esem_guided", "pareto_esem_guided") && esem_weight > 0
    ),
    evidence_families = list(
      embedding_semantic = c(
        "semantic",
        if (pfa_component_used) "pfa" else NULL,
        if (objective_evidence_regime %in% c("esem_guided", "pareto_esem_guided") && esem_weight > 0) "esem" else NULL
      )
    ),
    evidence_dependency_note = paste(
      "Semantic discrimination, sample-free PFA, and semantic-proxy ESEM are different analyses of",
      "the same embedding-derived representation. Their agreement is not independent validation."
    ),
    independence_upgrade = list(
      status = "not_established_by_same_embedding_representation",
      requires = "held_out_empirical_calibration"
    ),
    grouped_components = list(
      semantic_content = list(
        score = final_semantic_objective_score,
        source_family = "embedding_semantic",
        role = "construct_alignment_discrimination_redundancy_coverage"
      ),
      proxy_structure = list(
        pfa_score = final_pfa_objective_score,
        esem_score = final_esem_result$score %||% NA_real_,
        source_family = "embedding_semantic",
        role = "structural_regularization_same_representation",
        aggregation = "existing_configurable_weights_not_claimed_as_independent_evidence"
      )
    ),
    proxy_quality = proxy_quality,
    weight_policy = .semantica_decision_policy()$policy_origin,
    threshold_policy = .semantica_decision_policy()$semantic_thresholds$provenance,
    htmt_objective_role = htmt_objective_role,
    psychometric_guard = list(
      weight = psychometric_guard_weight,
      min_ave = psychometric_guard_min_ave,
      min_loading = psychometric_guard_min_loading,
      min_primary_ge_50 = psychometric_guard_min_primary_ge_50,
      min_simple_structure = psychometric_guard_min_simple_structure,
      min_dominance = psychometric_guard_min_dominance,
      max_cross_loading = psychometric_guard_max_cross_loading,
      include_htmt = psychometric_guard_include_htmt,
      ave_warning_action = psychometric_guard_ave_warning_action,
      pfa_max_abs_loading = pfa_max_abs_loading
    ),
    objective_polish = objective_polish_diagnostics,
    proposal_rescue = proposal_rescue_diagnostics, proposal_diagnostics = proposal_diagnostics,
    final_structure_repair = final_structure_repair_diagnostics,
    dfi_evidence_role = "secondary_semantic_proxy_cutoff_sensitivity_not_independent_evidence",
    reference_n_role = "proxy_fit_sensitivity_anchor_not_observed_or_recommended_participant_sample_size",
    factor_relation_policy = if (!is.null(expected_factor_relations) && is.finite(nomological_weight) && nomological_weight > 0) {
      "declared_expected_factor_relations_included_in_semantic_utility"
    } else {
      "default_relative_separation_policy_no_claim_of_construct_ontological_independence"
    },
    proposal_score_schema = if (pfa_component_used) pfa_score_schema else proposal_schema,
    final_score_schema = if (objective_evidence_regime %in% c("esem_guided", "pareto_esem_guided")) {
      if (identical(final_selection_mode, "pareto")) {
        "final-esem-pareto-v2"
      } else if (isTRUE(elite_multicriteria_rerank)) {
        "final-esem-multicriteria-rerank-v2"
      } else {
        esem_score_schema
      }
    } else {
      if (pfa_component_used) pfa_score_schema else semantic_score_schema
    },
    final_esem_admissible = isTRUE(final_esem_result$admissible),
    universal_quality_score = FALSE,
    cross_run_comparability = "conditional",
    comparison_scope = paste(
      "Compare objective magnitudes only when the objective definition, weights, candidate-pool construction,",
      "and evidence regime are held fixed. Fallback and ESEM-guided objectives are not universal scale-quality scores."
    ),
    participant_based = FALSE
  )
  if (!is.null(.content_policy)) {
    score <- best_archive_evaluation$score
    observed_best <- sum(vapply(proposal_entries, function(entry)
      identical(entry$content_policy_id, .content_policy$id) &&
        isTRUE(entry$search_score == score), logical(1L)))
    retained_best <- lapply(which(archive_final_scores == score), function(i)
      item.vector[elite_archive[[i]]$vec == 1L])
    objective_context$content_preference <- c(best_archive_evaluation$content_preference, list(
      schema = proposal_schema, policy_id = .content_policy$id,
      cache_policy_id = attr(solution_cache, "policy_id"),
      evidence_id = .content_policy$evidence_id,
      status = if (observed_best > 1L) "unresolved_observed_tie" else "best_observed",
      observed_best_count = observed_best, retained_best_forms = retained_best))
    objective_context$components$content <- TRUE
    objective_context$evidence_families <- list(declared_indicator_review = "content")
    objective_context$grouped_components$semantic_content$role <- "descriptive"
    objective_context$grouped_components$proxy_structure$role <- "descriptive"
    objective_context$factor_relation_policy <- "descriptive_only"
    objective_context$final_score_schema <- proposal_schema
  }

  compact_summary <- list(best_items = best_items, factor_assignment = factor_assignment, esem_syntax = final_syntax,
                          cfi = final_esem_result$cfi, rmsea = final_esem_result$rmsea, srmr = final_esem_result$srmr,
                          ave = final_esem_result$ave, factor_ave = final_esem_result$factor_ave,
                          htmt_max = final_esem_result$htmt_max,
                          dimensionality_mode = dimensionality_mode,
                          unidimensional_diagnostics = unidimensional_diagnostics,
                          structure_diagnostics = final_esem_result$structure_diagnostics,
                          semantic_score = sem_final$sem_score, semantic_objective_score = final_semantic_objective_score,
                          search_objective_score = final_search_objective_score,
                          proposal_objective_score = final_search_objective_score,
                          final_guided_objective_score = archive_final_scores[best_archive_idx],
                          pfa_score = final_pfa_score,
                          pfa_objective_score = final_pfa_objective_score,
                          pfa_objective_diagnostics = final_pfa_objective_diagnostics,
                          pfa_recovery_score = final_pfa_diagnostics$recovery_score %||% NA_real_,
                          pfa_salience_score = final_pfa_diagnostics$salience_score %||% NA_real_,
                          pfa_clarity_score = final_pfa_diagnostics$clarity_score %||% NA_real_,
                          pfa_boundary_loading_count = final_pfa_diagnostics$boundary_loading_count %||% NA_integer_,
                          pfa_boundary_loading_penalty = final_pfa_diagnostics$boundary_loading_penalty %||% NA_real_,
                          pfa_partition_agreement_ari = final_pfa_diagnostics$partition_agreement_ari %||% NA_real_,
                          pfa_esem_discrepancy = pfa_esem_discrepancy,
                          esem_state = final_esem_state,
                          raw_sem_index = sem_final$raw_index,
                          selection_semantic_context = selection_semantic_context,
                          factor_semantic_diagnostics = factor_semantic_diagnostics,
                          objective_context = objective_context,
                          evidence_profile = evidence_profile,
                          evidence_records = evidence_records,
                          proxy_quality = proxy_quality,
                          quality_status = proxy_quality$status,
                          content_review = content_review_result,
                          policy_qualification = list(status = semantic_policy$calibration_status,
                            semantic_policy = semantic_policy$id,
                            evidence_scope = "representation_geometry_only",
                            interpretation = "Ranking utility is not a success probability; participant validation is reported separately."),
                  validation_status = validation_status,
                  eligible_for_participant_validation = eligible_for_participant_validation,
                  structural_guard = structural_guard,
                          best_objective = archive_final_scores[best_archive_idx], cutoff_source = final_cutoff_source,
                          search_cutoff_source = search_cutoff_source,
                          reference_sample_size = reference_n_info,
                          semantic_n_sensitivity = if (!is.null(semantic_n_sensitivity_result)) semantic_n_sensitivity_result$summary else NULL,
                          dddfi_cutoffs = final_dddfi_cutoffs,
                          equivtest_diagnostic = final_equivtest_diagnostic,
                          response_validation = if (!is.null(response_validation)) response_validation$result else NULL,
                          recommended_validation_n = recommended_validation_n,
                          semantic_similarity_reduction = semantic_similarity_reduction,
                          content_coverage = final_content_coverage,
                          selection_objectives = .semantica_selection_objectives(best_archive_evaluation),
                          candidate_counts = candidate_counts,
                          search_space = list(generated = generated_search_space, eligible = eligible_search_space),
                          pool_health = pool_health,
                          cohesion_retention = cohesion_retention,
                          within_target_method = attr(within_similarity_target_eff, "method") %||% within_target_method,
                          archive_selection_mode = archive_selection_mode,
                          pareto_archive = pareto_archive,
                          objective_polish = objective_polish_diagnostics,
                          proposal_rescue = proposal_rescue_diagnostics, proposal_diagnostics = proposal_diagnostics,
                          final_structure_repair = final_structure_repair_diagnostics,
                          esem_search_feasibility = esem_search_feasibility,
                          esem_checkpoint_successes = esem_checkpoint_successes,
                          esem_checkpoint_failures = esem_checkpoint_failures,
                          esem_search_reliability = esem_search_reliability,
                  esem_admissibility_adaptation = list(
                    policy = "cumulative_admissible_fit_fraction",
                    history = esem_search_reliability,
                    note = "Algorithmic weight attenuation; not statistical measurement reliability"),
                          esem_full_retries = esem_full_retry_records_df,
                          search_parallel_recoveries = search_parallel_recovery_records,
                          preaco_feasibility_gate = preaco_feasibility_gate,
                          search_guidance_status = search_guidance_status,
                          termination_reason = termination_reason,
                          total_iterations = iteration,
                          max_total_iter = max_total_iter,
                          max_esem_fits = max_esem_fits,
                          run_pfa_during_search = run_pfa_during_search,
                          pfa_every = pfa_every,
                          pfa_search_iterations = pfa_search_iterations,
                          pfa_search_attempts = pfa_search_attempts,
                          pfa_search_successes = pfa_search_successes,
                          history_mode = history_mode,
                           esem_attempts = esem_attempts,
                           esem_successes = esem_successes,
                           esem_failures = esem_failures,
                           evaluation_telemetry = evaluation_telemetry,
                           performance = performance,
                           duplicate_clusters = duplicate_clusters,
                           duplicate_feasibility = duplicate_feasibility,
                          dfi_mode = dfi_mode,
                          dfi_loading_source = dfi_loading_source,
                          dfi_calibration_path = dfi_calibration_path,
                           semantic_pair_perturbation_stable = semantic_pair_perturbation_stability$stable,
                           split_half_stable = split_half_stability$stable,
                           warnings = if (length(run_warnings) > 0L) run_warnings else "none")

  # ---- Build detailed selected items table ----
  selected_items_detail <- NULL
  selected_item_metadata <- NULL
  text_col <- intersect(c("item_text", "text", "wording", "item_wording", "label"), names(df))
  if (length(text_col) > 0L) {
    # Use the ACO input metadata, not full-pipeline objects that are out of scope here.
    key_values <- if (!is.null(id_col)) as.character(df[[id_col]]) else rownames(df)
    txt_map <- setNames(as.character(df[[text_col[1L]]]), key_values)
    selected_items_detail <- data.frame(
      item_id   = best_items,
      factor    = unname(factor_assignment[best_items]),
      item_text = unname(txt_map[best_items]),
      stringsAsFactors = FALSE
    )
  }
  if (exists("semantica_standardize_item_metadata", mode = "function")) {
    selected_item_metadata <- tryCatch({
      meta_all <- semantica_standardize_item_metadata(
        df,
        id_col = if (!is.null(id_col)) id_col else NULL,
        dimension_col = type_col,
        item_col = if (length(text_col) > 0L) text_col[1L] else NULL
      )
      idx <- match(best_items, meta_all$ID)
      if (anyNA(idx)) stop("Selected item IDs are missing from metadata.")
      meta_all[idx, c("ID", "Dimension", "Facet", "item"), drop = FALSE]
    }, error = function(e) NULL)
  }

  result <- list(best_items = best_items, factor_assignment = factor_assignment,
                 selected_items_detail = selected_items_detail, selected_item_metadata = selected_item_metadata,
                 best_objective = archive_final_scores[best_archive_idx],
                 objective_context = objective_context,
                 evidence_profile = evidence_profile,
                 evidence_records = evidence_records,
                 proxy_quality = proxy_quality,
                 quality_status = proxy_quality$status,
                 content_review = content_review_result,
                 policy_qualification = list(status = semantic_policy$calibration_status,
                   semantic_policy = semantic_policy$id, evidence_scope = "representation_geometry_only",
                   interpretation = "Ranking utility is not a success probability; participant validation is reported separately."),
                  validation_status = validation_status,
                  eligible_for_participant_validation = eligible_for_participant_validation,
                  structural_guard = structural_guard,
                 dimensionality_mode = dimensionality_mode,
                 unidimensional_diagnostics = unidimensional_diagnostics,
                 selection_semantic_context = selection_semantic_context,
                 factor_semantic_diagnostics = factor_semantic_diagnostics,
                 finalization_checkpoint = finalization_checkpoint,
                 esem_syntax = final_syntax, esem_fit = final_esem_fit,
                 esem_result = final_esem_result,
                 esem_state = final_esem_state,
                 semantic_index = sem_final$raw_index, semantic_score = sem_final$sem_score,
                 semantic_objective_score = final_semantic_objective_score,
                 search_objective_score = final_search_objective_score,
                 proposal_objective_score = final_search_objective_score,
                 final_guided_objective_score = archive_final_scores[best_archive_idx],
                 pfa_score = final_pfa_score,
                 pfa_diagnostics = final_pfa_diagnostics,
                 pfa_esem_discrepancy = pfa_esem_discrepancy,
                 pfa_objective_score = final_pfa_objective_score,
                 pfa_objective_diagnostics = final_pfa_objective_diagnostics,
                 pfa_boundary_loading_count = final_pfa_diagnostics$boundary_loading_count %||% NA_integer_,
                 pfa_boundary_loading_penalty = final_pfa_diagnostics$boundary_loading_penalty %||% NA_real_,
                 mean_within = sem_final$mean_within, mean_between = sem_final$mean_between,
                 q90_within = sem_final$q90_within, q90_between = sem_final$q90_between,
                 within_similarity_target = within_similarity_target_eff,
                 within_target_loss = sem_final$within_target_loss,
                 within_factor_target_loss = sem_final$within_factor_target_loss,
                 duplicate_penalty = final_dup_penalty,
                 facet_coverage = final_facet_coverage,
                 facet_coverage_multiplier = final_facet_multiplier,
                 redundancy_penalty = sem_final$redundancy_penalty,
                 ave = final_esem_result$ave, factor_ave = final_esem_result$factor_ave,
                 ave_method = final_esem_result$ave_method, ave_warnings = final_esem_result$ave_warnings,
                 minimum_assigned_loading_mean_square = final_esem_result$minimum_assigned_loading_mean_square,
                 ave_indicator_counts = final_esem_result$ave_indicator_counts,
                 ave_limiting_factor = final_esem_result$ave_limiting_factor,
                 ave_status = final_esem_result$ave_status,
                 htmt_max = final_esem_result$htmt_max, htmt_violations = final_esem_result$htmt_violations,
                  loading_quality = final_esem_result$loading_quality,
                  esem_admissible = final_esem_result$admissible %||% FALSE,
                  esem_admissibility = final_esem_result$admissibility,
                  esem_unconstrained_diagnostic = final_unconstrained_diagnostic,
                  esem_alignment = final_esem_result$alignment,
                  structure_diagnostics = final_esem_result$structure_diagnostics,
                 item_structure_diagnostics = final_esem_result$structure_diagnostics$item_diagnostics %||% NULL,
                 dfi_cutoffs = dfi_cutoffs, heuristic_cutoffs = heuristic_cutoffs,
                 strict_dfi_cutoffs = strict_dfi_cutoffs, semantic_roc_cutoffs = semantic_roc_cutoffs,
                 semantic_approx_cutoffs = semantic_approx_cutoffs,
                 esem_parametric_cutoffs = esem_parametric_cutoffs,
                 final_dfi_cutoffs = final_dfi_cutoffs, final_dddfi_cutoffs = final_dddfi_cutoffs,
                 final_equivtest_diagnostic = final_equivtest_diagnostic,
                 warning_events = warning_events,
                 response_validation = response_validation,
                 active_cutoffs = final_active_cutoffs, cutoff_source = final_cutoff_source,
                 search_active_cutoffs = search_active_cutoffs, search_cutoff_source = search_cutoff_source,
                 search_calibration = search_calibration_record,
                 dfi_mode = dfi_mode, final_dfi_recalibrate = final_dfi_recalibrate,
                 dfi_calibration_path = dfi_calibration_path,
                 reference_sample_size = reference_n_info,
                 semantic_reference_n = reference_n_info,
                 semantic_n_sensitivity = semantic_n_sensitivity_result,
                 recommended_validation_n = recommended_validation_n,
                 bootstrap_esem_params = bootstrap_params,
                 pfa_dfi_params = pfa_dfi_params,
                 dfi_population_params = dfi_population_params,
                 dfi_loading_source = dfi_loading_source,
                 embed_reliability = embed_reliability, residual_inflation = residual_inflation,
                 elite_archive = elite_archive,
                 elite_archive_items = lapply(elite_archive, function(entry) item.vector[entry$vec == 1L]),
                 initial_proposal = initial_proposal,
                 evidence_archives = elite_archives,
                 evidence_archive_states = archive_states,
                 objective_schema = objective_schema,
                 decision_policy = .semantica_policy_metadata(),
                 elite_archive_scores = archive_final_scores, total_iterations = iteration,
                 termination_reason = termination_reason,
                 max_total_iter = max_total_iter, max_esem_fits = max_esem_fits,
                 run_pfa_during_search = run_pfa_during_search,
                 pfa_every = pfa_every,
                 pfa_search_iterations = pfa_search_iterations,
                 pfa_search_attempts = pfa_search_attempts,
                 pfa_search_successes = pfa_search_successes,
                 history_mode = history_mode,
                  esem_attempts = esem_attempts, esem_successes = esem_successes,
                  esem_failures = esem_failures, esem_error_log = esem_error_log,
                  esem_search_reliability = esem_search_reliability,
                  esem_admissibility_adaptation = list(
                    policy = "cumulative_admissible_fit_fraction",
                    history = esem_search_reliability,
                    note = "Algorithmic weight attenuation; not statistical measurement reliability"),
                  evaluation_telemetry = evaluation_telemetry,
                  resource_plan = resource_plan,
                  performance = performance,
                  reproducibility = reproducibility_metadata,
                 pheromone = pheromone, model_info = model_info, eligible_items = eligible.items,
                 selection_guard_audit = guard_audit,
                 candidate_counts = candidate_counts,
                 search_space = list(generated = generated_search_space, eligible = eligible_search_space),
                 pool_health = pool_health,
                 cohesion_retention = cohesion_retention,
                 within_target_method = attr(within_similarity_target_eff, "method") %||% within_target_method,
                 within_target_source = attr(within_similarity_target_eff, "source"),
                 archive_selection_mode = archive_selection_mode,
                 pareto_archive = pareto_archive,
                 objective_polish = objective_polish_diagnostics,
                 proposal_rescue = proposal_rescue_diagnostics, proposal_diagnostics = proposal_diagnostics,
                 final_structure_repair = final_structure_repair_diagnostics,
                 esem_search_feasibility = esem_search_feasibility,
                 esem_checkpoint_successes = esem_checkpoint_successes,
                 esem_checkpoint_failures = esem_checkpoint_failures,
                 search_esem_full_retries = esem_full_retry_records_df,
                 search_parallel_recoveries = search_parallel_recovery_records,
                 preaco_feasibility_gate = preaco_feasibility_gate,
                 search_guidance_status = search_guidance_status,
                 search_evidence = search_evidence, esem_checkpoint_coverage = esem_coverage,
                 pheromone_pressure = pheromone_pressure,
                 duplicate_clusters = duplicate_clusters, duplicate_cluster_id = duplicate_cluster_id,
                 duplicate_feasibility = duplicate_feasibility,
                 sampling_constraints = list(policy = if (inherits(duplicate_cluster_id, "semantica_pair_constraints"))
                   "joint_domain_facet_direct_pair_v1" else "joint_domain_facet_global_duplicate_v1",
                   feasible = TRUE, proposal_repairs = sampling_constraint_repairs,
                   repair_method = "feasibility_conditioned_weighted_priorities"),
                  esem_cor_matrix = final_esem_cor,
                  semantic_similarity_reduction = semantic_similarity_reduction,
                  content_coverage = final_content_coverage,
                  selection_objectives = .semantica_selection_objectives(best_archive_evaluation),
                  semantic_pair_perturbation_stability = semantic_pair_perturbation_stability,
                  semantic_resampling_stability = semantic_resampling_stability,
                  split_half_stability = split_half_stability,
                  solution_history = solution_history_list, summary = compact_summary)
  if (!is.null(reference_selection)) {
    result$reference_selection <- reference_selection
    result$evidence_profile$selection_policy <- "primary_reference_vectors_before_geometry"
    result$evidence_profile$geometry_score_role <- "descriptive_not_used_to_resolve_reference_tradeoffs"
    result$evidence_profile$evidence_regime <- "reference_guided_development"
    result$evidence_profile$components <- list(reference = TRUE, semantic = FALSE, pfa = FALSE, esem = FALSE)
    result$evidence_profile$participant_based <- any(vapply(reference_selection$provenance,
      function(p) p$role == "primary" && p$source_family == "response_data", logical(1)))
    result$summary$reference_selection <- reference_selection
  }
  class(result) <- c("semantica_result", "list")
  if (verbose) print_semantica_phase3_summary(result)
  result
  }, warning = function(w) {
    runtime_warning_events <<- rbind(runtime_warning_events,
      .semantica_warning_events(conditionMessage(w), "runtime",
        calls = paste(deparse(conditionCall(w)), collapse = " ")))
  }, error = function(e) {
    # Keep direct validation errors compact after installing a calling handler.
    # Preserve dependency calls and every custom condition class/detail.
    call <- conditionCall(e)
    if (is.call(call) && identical(call[[1L]], quote(withCallingHandlers))) {
      e$call <- execution_call
      stop(e)
    }
  })
}

# =================================================================
# 13-B  MULTI-SEED WRAPPER
# =================================================================
#' Run ACO_with_ESEM across multiple random seeds
#'
#' @param seeds Integer vector of seeds.
#' @param cosine_sim_matrix,df,i.per.f Passed to ACO_with_ESEM.
#' @param verbose_seeds Print seed-level progress.
#' @param x A `semantica_multi_seed_result` or its summary, as appropriate for the S3 method.
#' @param object A `semantica_multi_seed_result` passed to `summary()`.
#' @param ... Additional arguments passed to `ACO_with_ESEM()` by the runner; S3 presentation methods currently ignore additional arguments.
#' @return A `semantica_multi_seed_result` list with consensus items, item frequencies, seed-level optimization
#'   utilities and their evidence-regime comparability metadata, ESEM-scoring
#'   telemetry, a selection matrix, and pairwise Jaccard agreement across
#'   successful seeds.
#' @export
#' @examples
#' \dontrun{
#' multi <- run_multi_seed_semantica(
#'   seeds = 1:3,
#'   cosine_sim_matrix = wrapped$cosine_sim_matrix,
#'   df = wrapped$df,
#'   i.per.f = c(Clarity = 3L, Flexibility = 3L),
#'   ants = 30L,
#'   max.iter = 10L,
#'   use_parallel = FALSE,
#'   verbose = FALSE
#' )
#' }
run_multi_seed_semantica <- function(seeds = 1:5, cosine_sim_matrix, df, i.per.f, verbose_seeds = TRUE, ...) {
  seeds <- as.integer(seeds)
  if (length(seeds) == 0L || any(!is.finite(seeds) | seeds < 0L)) {
    stop("'seeds' must contain nonnegative integers.")
  }
  dots <- list(...)
  if (!is.null(dots$reference_evidence))
    stop("Reference selection requires ACO_with_ESEM() directly; scalar multi-seed summaries cannot combine reference frontiers.")
  if ("seed" %in% names(dots)) {
    warning(
      "The per-run 'seed' argument is controlled by 'seeds' and was ignored.",
      call. = FALSE
    )
    dots$seed <- NULL
  }
  n_seeds <- length(seeds); all_results <- vector("list", n_seeds)
  for (s_idx in seq_along(seeds)) {
    seed <- seeds[s_idx]
    if (verbose_seeds) cat(sprintf("\nMULTI-SEED RUN %d/%d (seed = %d)\n", s_idx, n_seeds, seed))
    all_results[[s_idx]] <- tryCatch(
      do.call(
        ACO_with_ESEM,
        c(
          list(
            cosine_sim_matrix = cosine_sim_matrix,
            df = df,
            i.per.f = i.per.f,
            seed = seed
          ),
          dots
        )
      ),
      error = function(e) {
        message(sprintf("[Seed %d] ACO failed: %s", seed, conditionMessage(e)))
        NULL
      }
    )
  }
  valid <- Filter(Negate(is.null), all_results); n_ok <- length(valid)
  if (n_ok == 0L) { warning("All seeds failed. Returning NULL."); return(NULL) }

  all_selected <- unlist(lapply(valid, function(r) r$best_items))
  item_freq <- sort(table(all_selected), decreasing = TRUE)
  score_dist <- vapply(valid, function(r) r$best_objective, numeric(1L))
  proposal_dist <- vapply(valid, function(r) r$proposal_objective_score %||% r$search_objective_score %||% NA_real_, numeric(1L))
  normalize_objective_regime <- function(r) {
    regime <- r$objective_context$evidence_regime %||% r$search_guidance_status %||% "legacy_unknown"
    if (identical(regime, "semantic_only_requested")) regime <- "semantic_only"
    if (identical(regime, "pfa_guided")) regime <- "pfa_semantic_guided"
    regime
  }
  objective_regimes <- vapply(valid, normalize_objective_regime, character(1L))
  objective_regime_consistent <- length(unique(objective_regimes)) == 1L
  successful_seeds <- seeds[!vapply(all_results, is.null, logical(1L))]
  universe <- sort(unique(all_selected))
  selection_matrix <- vapply(
    valid,
    function(r) as.integer(universe %in% r$best_items),
    integer(length(universe))
  )
  rownames(selection_matrix) <- universe
  colnames(selection_matrix) <- paste0("seed_", successful_seeds)
  pairwise_jaccard <- if (n_ok >= 2L) {
    seed_pairs <- utils::combn(seq_len(n_ok), 2L)
    vals <- apply(seed_pairs, 2L, function(idx) {
      a <- valid[[idx[1L]]]$best_items
      b <- valid[[idx[2L]]]$best_items
      length(intersect(a, b)) / length(union(a, b))
    })
    names(vals) <- apply(seed_pairs, 2L, function(idx) {
      paste(colnames(selection_matrix)[idx], collapse = "_vs_")
    })
    vals
  } else {
    numeric(0L)
  }
  esem_telemetry <- data.frame(
    seed = successful_seeds,
    guidance = vapply(valid, function(r) r$search_guidance_status %||% "legacy/unknown", character(1L)),
    objective_regime = objective_regimes,
    attempted = vapply(valid, function(r) as.integer(r$esem_attempts %||% 0L), integer(1L)),
    succeeded = vapply(valid, function(r) as.integer(r$esem_successes %||% ((r$esem_attempts %||% 0L) - (r$esem_failures %||% 0L))), integer(1L)),
    failed = vapply(valid, function(r) as.integer(r$esem_failures %||% 0L), integer(1L)),
    final_objective = score_dist,
    proposal_objective = proposal_dist,
    stringsAsFactors = FALSE
  )
  majority_threshold <- ceiling(n_ok / 2)
  consensus_items <- names(item_freq[item_freq >= majority_threshold])

  # Equifinality summaries: expose how many distinct best-found item sets occur
  # without treating the modal set as a global optimum. Item order is ignored.
  solution_keys <- vapply(valid, function(r) {
    paste(sort(unique(as.character(r$best_items %||% character()))), collapse = "\r")
  }, character(1L))
  unique_solution_keys <- unique(solution_keys)
  unique_solutions <- lapply(unique_solution_keys, function(key) {
    if (!nzchar(key)) character() else strsplit(key, "\r", fixed = TRUE)[[1L]]
  })
  names(unique_solutions) <- paste0("solution_", seq_along(unique_solutions))
  objective_dispersion <- list(
    sd = if (length(score_dist) > 1L) stats::sd(score_dist) else 0,
    iqr = if (length(score_dist) > 1L) stats::IQR(score_dist) else 0,
    range = if (length(score_dist)) diff(range(score_dist)) else NA_real_,
    min = if (length(score_dist)) min(score_dist) else NA_real_,
    median = if (length(score_dist)) stats::median(score_dist) else NA_real_,
    max = if (length(score_dist)) max(score_dist) else NA_real_
  )

  # Factor-specific inclusion frequency is derived only from explicit factor
  # assignments attached to successful results; no factor labels are inferred.
  factor_frequency_rows <- list()
  ff_idx <- 0L
  for (r in valid) {
    assignment <- r$factor_assignment %||% NULL
    if (is.null(assignment) || is.null(names(assignment))) next
    selected <- intersect(as.character(r$best_items %||% character()), names(assignment))
    for (id in selected) {
      ff_idx <- ff_idx + 1L
      factor_frequency_rows[[ff_idx]] <- data.frame(
        item_id = id, factor = as.character(assignment[[id]]), stringsAsFactors = FALSE
      )
    }
  }
  factor_inclusion_frequency <- if (length(factor_frequency_rows)) {
    ff <- do.call(rbind, factor_frequency_rows)
    counts <- stats::aggregate(rep(1L, nrow(ff)), by = list(item_id = ff$item_id, factor = ff$factor), FUN = sum)
    names(counts)[[3L]] <- "count"
    counts$frequency <- counts$count / n_ok
    counts[order(counts$factor, -counts$frequency, counts$item_id), , drop = FALSE]
  } else {
    data.frame(item_id = character(), factor = character(), count = integer(), frequency = numeric(), stringsAsFactors = FALSE)
  }

  objective_comparability <- list(
    comparable_across_seeds = objective_regime_consistent,
    evidence_regimes = stats::setNames(objective_regimes, successful_seeds),
    note = if (objective_regime_consistent) {
      paste(
        "Optimization-utility dispersion is descriptively comparable across these seeds because the recorded evidence regime is constant.",
        "Interpretation still assumes the same objective definition, weights, and candidate-pool construction."
      )
    } else {
      paste(
        "Optimization-utility magnitudes span different evidence regimes and should not be interpreted as a common cross-seed quality scale.",
        "Use item-set stability and regime-specific diagnostics instead."
      )
    }
  )

  stability_scope <- "optimizer_only_frozen_item_pool_and_similarity_matrix"
  stability_note <- paste(
    "This diagnostic varies only the ACO seed while holding the candidate item",
    "pool and supplied similarity matrix fixed. It does not estimate LLM generation,",
    "embedding-model, representation, or end-to-end pipeline stochasticity."
  )

  if (verbose_seeds) {
    cat(sprintf("\n  Seeds run      : %d / %d succeeded\n", n_ok, n_seeds))
    cat("  Stability scope : optimizer-only, frozen item pool and similarity matrix\n")
    cat(sprintf("  Optimization util.: min=%.4f | median=%.4f | max=%.4f\n", min(score_dist), median(score_dist), max(score_dist)))
    if (!objective_regime_consistent) {
      cat(sprintf("  Utility regimes : %s\n", paste(unique(objective_regimes), collapse = ", ")))
      cat("  [!] Cross-seed utility magnitudes are not on one evidence regime; do not read their dispersion as a universal quality scale.\n")
    }
    if (any(is.finite(proposal_dist))) {
      cat(sprintf("  Proposal obj.  : min=%.4f | median=%.4f | max=%.4f\n",
                  min(proposal_dist, na.rm = TRUE), median(proposal_dist, na.rm = TRUE),
                  max(proposal_dist, na.rm = TRUE)))
    }
    if (length(pairwise_jaccard) > 0L) {
      cat(sprintf("  Item agreement : pairwise Jaccard median=%.3f | min=%.3f\n",
                  median(pairwise_jaccard), min(pairwise_jaccard)))
    }
    cat(sprintf("  ESEM scoring   : %d / %d attempted solutions succeeded\n",
                sum(esem_telemetry$succeeded), sum(esem_telemetry$attempted)))
    cat("\n  Item selection frequencies:\n")
    for (nm in names(item_freq)) cat(sprintf("    %-20s: %d / %d runs (%.0f%%)\n", nm, item_freq[nm], n_ok, 100 * item_freq[nm] / n_ok))
    cat(sprintf("\n  Consensus items (>= %d/%d runs): %s\n", majority_threshold, n_ok, if (length(consensus_items) > 0L) paste(consensus_items, collapse = ", ") else "(none)"))
  }
  out <- list(
    item_frequencies = item_freq,
    score_distribution = score_dist,
    proposal_score_distribution = proposal_dist,
    consensus_items = consensus_items,
    selection_matrix = selection_matrix,
    pairwise_jaccard = pairwise_jaccard,
    mean_pairwise_jaccard = if (length(pairwise_jaccard) > 0L) mean(pairwise_jaccard) else NA_real_,
    n_unique_solutions = length(unique_solutions),
    unique_solutions = unique_solutions,
    objective_dispersion = objective_dispersion,
    objective_comparability = objective_comparability,
    factor_inclusion_frequency = factor_inclusion_frequency,
    esem_telemetry = esem_telemetry,
    requested_seeds = seeds,
    successful_seeds = successful_seeds,
    stability_scope = stability_scope,
    stability_note = stability_note,
    reproducibility = list(
      rng_kind = RNGkind(),
      master_seeds = seeds,
      successful_seeds = successful_seeds,
      optimizer_argument_names = names(dots)
    ),
    n_successful = n_ok,
    all_results = all_results
  )
  class(out) <- c("semantica_multi_seed_result", "list")
  out
}

# =================================================================
# 14, 15, 16  REPORTING & INSPECTION UTILITIES
# =================================================================
#' Print a SEMANTICA results report
#' @param result Output from ACO_with_ESEM.
#' @param digits Decimal places for formatting.
#' @return Invisibly returns `result`.
#' @export
#' @examples
#' \dontrun{
#' report_semantica_v2(result, digits = 3L)
#' }
report_semantica_v2 <- function(result, digits = 4) {
  is_unidimensional <- identical(result$dimensionality_mode %||% "", "unidimensional") ||
    length(unique(result$factor_assignment %||% character(0))) == 1L
  cat("\n===========================================================-\n")
  cat("|          SEMANTICA -- RESULTS REPORT (full-ESEM)           |\n")
  cat("============================================================\n\n")
  cat("-- SELECTED ITEMS ------------------------------------------\n")
  for (f in unique(result$factor_assignment)) {
    f_items <- names(result$factor_assignment[result$factor_assignment == f])
    cat(sprintf("  %-28s: %s\n", f, paste(f_items, collapse = ", ")))
  }
  esem_syn <- result$esem_syntax
  cat("\n-- FINAL ESEM SYNTAX -------------------------------------\n", esem_syn, "\n")
  cat("\n-- SEMANTIC-PROXY FIT vs REFERENCE VALUES ----------------\n")
  cat("  Reference comparisons are screening anchors, not participant-data validity PASS/FAIL tests.\n")
  cr <- result$esem_result; ac <- result$active_cutoffs
  es_state <- result$esem_state %||% NULL
  if (!is.null(es_state)) {
    cat(sprintf("  ESEM technical state : %s\n", es_state$technical_state %||% "unavailable"))
    if (identical(es_state$variance_state, "boundary")) cat("  ESEM variance state  : zero boundary (not an interior solution)\n")
    cat(sprintf("  ESEM structural qual.: %s\n", es_state$structural_quality %||% "not_assessed"))
    if (identical(es_state$structural_quality %||% "", "admissible_but_structurally_mixed")) {
      cat("  [!] ESEM is technically admissible but structurally mixed; do not read admissibility as clean intended structure.\n")
    }
  }
  fmt_line <- function(name, val, cutoff, direction = " >= ") {
    reference_status <- .semantica_proxy_reference_status(
      val, cutoff, direction = if (direction == " >= ") "higher" else "lower"
    )
    cutoff_txt <- if (is.na(cutoff)) "unavailable" else sprintf("%.3f", cutoff)
    cat(sprintf("  %-8s = %s  (%s %s)  [%s]\n", name, if (is.na(val)) "  NA   " else sprintf("%.4f", val), direction, cutoff_txt, reference_status))
  }
  if (!is.null(result$final_dddfi_cutoffs)) {
    dd <- result$final_dddfi_cutoffs
    cat(sprintf("  DDDFI target     : %s MAD (approximate-fit diagnostic)\n", dd$target_label))
    fmt_line("CFI", dd$observed$cfi, dd$cfi, " >= ")
    fmt_line("RMSEA", dd$observed$rmsea, dd$rmsea, " <= ")
    fmt_line("RMSEA90", dd$observed$rmsea_ci, dd$rmsea_ci, " <= ")
    cat(sprintf("  SRMR     = %.4f  (descriptive; no DDDFI SRMR cutoff)\n", cr$srmr))
    cat(sprintf("  Search reference : CFI >= %.3f | RMSEA <= %.3f | SRMR <= %.3f\n", ac$cfi, ac$rmsea, ac$srmr))
  } else {
    fmt_line("CFI", cr$cfi, ac$cfi, " >= "); fmt_line("TLI", cr$tli, ac$tli, " >= ")
    fmt_line("RMSEA", cr$rmsea, ac$rmsea, " <= "); fmt_line("SRMR", cr$srmr, ac$srmr, " <= ")
  }
  cat(sprintf("  DFI mode         : %s\n", result$dfi_mode %||% "unknown"))
  cat(sprintf("  Cutoff source    : %s\n", result$cutoff_source))
  cat(sprintf("  DFI loading src  : %s\n", result$dfi_loading_source %||% "unknown"))
  cat(sprintf("  Search guidance  : %s\n", result$search_guidance_status %||% "legacy/unknown"))
  fix_b <- !is.null(result$embed_reliability) && result$embed_reliability < 1.0
  cat(sprintf("  Fix B (attenuat.): %s\n", if (fix_b) sprintf("ACTIVE (rho_tt=%.2f, delta=%.2f)", result$embed_reliability, result$residual_inflation) else "disabled"))
  ref_n <- result$reference_sample_size %||% result$model_info$reference_n
  if (!is.null(ref_n)) {
    cat(sprintf("  Proxy reference N: %d for RMSEA-power semantic fit sensitivity (%s; df=%.1f, RMSEA %.3f vs %.3f, power %.2f)\n",
                ref_n$used_n_obs %||% ref_n$n_obs,
                if (isTRUE(ref_n$auto)) ref_n$method %||% "auto RMSEA-power" else ref_n$method %||% "user supplied",
                ref_n$df %||% NA_real_,
                ref_n$rmsea_null %||% NA_real_,
                ref_n$rmsea_alt %||% NA_real_,
                ref_n$power %||% NA_real_))
    cat("  Proxy N role     : embedding-correlation fit/DFI anchor; not a respondent validation N.\n")
    if (isTRUE(ref_n$stability_floor_applied)) {
      cat(sprintf(
        "  Proxy N note     : RMSEA-power alone suggested N=%d; covariance-stability floor used N=%d.\n",
        ref_n$power_only_n_obs,
        ref_n$stability_floor_n
      ))
    }
    if (isTRUE(ref_n$low_df_warning)) cat("  Proxy N note     : low approximate EFA df; read N-sensitivity with care.\n")
  }
  if (!is.null(result$semantic_n_sensitivity) && isTRUE(result$semantic_n_sensitivity$available)) {
    sns <- result$semantic_n_sensitivity
    sm <- sns$summary %||% list()
    cat(sprintf("  Proxy N grid     : %s | anchors %d/%d succeeded | refits %d%s\n",
                paste(sns$n_grid, collapse = ", "),
                sm$successful_fits %||% 0L,
                sm$requested_fits %||% length(sns$n_grid),
                sm$refitted_anchors %||% sm$requested_fits %||% length(sns$n_grid),
                if (isTRUE(sm$reused_reference_fit)) " (reference anchor reused)" else ""))
    if (!is.null(sm$structurally_stable) && !is.na(sm$structurally_stable)) {
      if (is_unidimensional) {
        cat(sprintf("  Proxy N structure: %s | median primary range=%s (one-factor proxy)\n",
                    if (isTRUE(sm$structurally_stable)) "stable across anchors" else "changed across anchors",
                    if (is.finite(sm$median_primary_loading_range)) sprintf("%.3f", sm$median_primary_loading_range) else "NA"))
      } else {
        cat(sprintf("  Proxy N structure: %s | dominance floor=%s | median primary range=%s\n",
                    if (isTRUE(sm$structurally_stable)) "stable across anchors" else "changed across anchors",
                    if (is.finite(sm$dominant_factor_agreement_floor)) sprintf("%.3f", sm$dominant_factor_agreement_floor) else "NA",
                    if (is.finite(sm$median_primary_loading_range)) sprintf("%.3f", sm$median_primary_loading_range) else "NA"))
      }
    }
  }
  if (!is.null(result$recommended_validation_n)) {
    rvn <- result$recommended_validation_n
    if (isTRUE(rvn$available) && is.finite(rvn$recommended_n)) {
      cat(sprintf("  Recommended validation N: %d (PFA-informed Monte Carlo planning diagnostic)\n", rvn$recommended_n))
    }
  }
  if (!is.null(result$response_validation) && !is.null(result$response_validation$result)) {
    rv <- result$response_validation$result
    if (isTRUE(rv$converged)) {
      cat(sprintf("  Response-data fit: CFI=%.4f | RMSEA=%.4f | SRMR=%.4f | AVE=%.4f\n",
                  rv$cfi, rv$rmsea, rv$srmr, rv$ave))
    }
  }
  if (!is.null(cr$score_decomp)) {
    cat("\n-- SCORE DECOMPOSITION -----------------------------------\n")
    d <- cr$score_decomp
    if (!is.null(d$continuous_utility)) {
      cat(sprintf("  Continuous utility: %s\n", d$score_mode))
      z <- d$continuous_utility$components
      for (name in names(z)) cat(sprintf("  %-18s: %.4f\n", name, z[[name]]))
      cat(sprintf("  Final ESEM score  : %.4f\n", d$final_score))
    } else {
    cat(sprintf("  CFI ratio score  : %.4f  | logistic: %.4f\n", d$cfi_s, d$cfi_logistic))
    cat(sprintf("  RMSEA ratio score: %.4f  | logistic: %.4f\n", d$rmsea_s, d$rmsea_logistic))
    cat(sprintf("  SRMR ratio score : %.4f  | logistic: %.4f\n", d$srmr_s, d$srmr_logistic))
    cat(sprintf("  AVE score (dom.) : %.4f\n", d$ave_score))
    if (!is.null(d$score_mode)) cat(sprintf("  Score mode       : %s\n", d$score_mode))
    if (!is.null(d$structure_component)) cat(sprintf("  Structure comp.  : %.4f\n", d$structure_component))
    cat(sprintf("  Loading quality  : %.4f\n", d$loading_quality))
    if (is_unidimensional) {
      cat("  HTMT penalty     : N/A (one-factor model)\n")
    } else {
      cat(sprintf("  HTMT penalty     : %.4f\n", d$htmt_penalty))
    }
    cat(sprintf("  Base score       : %.4f\n", d$base_score))
    cat(sprintf("  Final ESEM score : %.4f\n", d$final_score))
    }
  }
  cat("\n-- VALIDITY CRITERIA -------------------------------------\n")
  if (!is.null(result$response_validation) && !is.null(result$response_validation$result)) {
    fmt_line("AVE (dom.)", result$ave, 0.50, " >= ")
  } else {
    cat(sprintf("  AVE (dom.)  = %s  (semantic-proxy descriptive; .50 is a response-data benchmark)\n",
                if (is.na(result$ave)) "  NA   " else sprintf("%.4f", result$ave)))
    if (!is.na(result$ave) && result$ave < 0.50) {
      if (is_unidimensional) {
        cat("  AVE note    : below the conventional response-data benchmark; interpret with one-factor loadings, residual reproduction, eigen dominance, and later participant-data validation.\n")
      } else {
        cat("  AVE note    : below conventional response-data AVE; interpret with PFA recovery, loading dominance, HTMT, and later response-data validation.\n")
      }
    }
  }
  if (!is.null(result$factor_ave) && length(result$factor_ave) > 0L) {
    cat("  Factor AVE (dominant ESEM loadings):\n")
    for (nm in names(result$factor_ave)) cat(sprintf("    %-28s %.4f\n", nm, result$factor_ave[[nm]]))
  }
  if (!is.null(result$ave_warnings) && length(result$ave_warnings) > 0L) {
    cat("  AVE diagnostics:\n")
    for (w in result$ave_warnings) cat(sprintf("    [!] %s\n", w))
  }
  if (is_unidimensional) {
    cat("  HTMT max        : N/A (requires at least two constructs)\n")
    cat("  HTMT violations : N/A\n")
  } else {
    fmt_line("HTMT max", result$htmt_max, result$model_info$htmt_threshold, " <= ")
    cat(sprintf("  HTMT violations: %d\n", if (is.infinite(result$htmt_violations)) 999L else as.integer(result$htmt_violations)))
  }
  cat(sprintf("  Loading quality (dominant): %.4f\n", result$loading_quality))
  if (!is.null(result$structure_diagnostics)) {
    sdg <- result$structure_diagnostics
    pct <- function(x) if (is.finite(x)) sprintf("%.1f%%", 100 * x) else "NA"
    num <- function(x) if (is.finite(x)) sprintf("%.4f", x) else "NA"
    cat("  ESEM structure diagnostics:\n")
    cat(sprintf("    Dominant loading mean/median/min: %s / %s / %s\n",
                num(sdg$mean_primary_loading), num(sdg$median_primary_loading), num(sdg$min_primary_loading)))
    if (is_unidimensional) {
      cat("    Comparative dominance/cross-loadings: N/A (one-factor model)\n")
      cat(sprintf("    Residual |r| mean/q95/max      : %s / %s / %s\n",
                  num(sdg$mean_abs_residual), num(sdg$q95_abs_residual), num(sdg$max_abs_residual)))
      cat(sprintf("    Centered residual max |.|      : %s\n", num(sdg$max_abs_centered_residual)))
    } else {
      cat(sprintf("    Correct dominant factor        : %s\n", pct(sdg$correct_dominance)))
      cat(sprintf("    Simple-structure items         : %s\n", pct(sdg$simple_structure)))
      cat(sprintf("    Max cross-loading mean/q90/max : %s / %s / %s\n",
                  num(sdg$mean_max_cross_loading), num(sdg$q90_max_cross_loading), num(sdg$max_cross_loading)))
      cat(sprintf("    Item complexity mean/max       : %s / %s\n",
                  num(sdg$mean_complexity), num(sdg$max_complexity)))
      cat(sprintf("    Residual |r| mean/q95/max      : %s / %s / %s\n",
                  num(sdg$mean_abs_residual), num(sdg$q95_abs_residual), num(sdg$max_abs_residual)))
      fd <- sdg$factor_diagnostics %||% NULL
      if (is.data.frame(fd) && nrow(fd) > 0L && any(is.finite(fd$simple_structure))) {
        z <- fd[is.finite(fd$simple_structure), , drop = FALSE]
        weak <- z[which.min(z$simple_structure), , drop = FALSE]
        cat(sprintf("    Weakest intended factor         : %s | dominance %s | simple structure %s\n",
                    weak$factor[[1L]], pct(weak$correct_dominance[[1L]]), pct(weak$simple_structure[[1L]])))
      }
    }
  }
  cat("\n-- SEMANTIC PROPERTIES -----------------------------------\n")
  cat(sprintf("  Sigmoid sem. score : %.4f\n", result$semantic_score))
  if (!is.null(result$semantic_objective_score)) cat(sprintf("  Semantic objective : %.4f\n", result$semantic_objective_score))
  if (!is.null(result$proposal_objective_score)) cat(sprintf("  Proposal utility   : %.4f\n", result$proposal_objective_score))
  if (!is.null(result$final_guided_objective_score)) cat(sprintf("  Guided utility     : %.4f\n", result$final_guided_objective_score))
  cat(sprintf("  Raw similarity idx : %.4f\n", result$semantic_index))
  cat(sprintf("  Mean within-factor : %.4f\n", result$mean_within))
  if (is_unidimensional) {
    cat("  Mean between-factor: N/A (one-factor model)\n")
  } else {
    cat(sprintf("  Mean between-factor: %.4f\n", result$mean_between))
  }
  sel_ctx <- result$selection_semantic_context %||% NULL
  if (!is.null(sel_ctx)) {
    if (is.finite(sel_ctx$pool$estimate %||% NA_real_)) {
      cat(sprintf("  Pool superiority A : %.4f\n", sel_ctx$pool$estimate))
    }
    if (is.finite(sel_ctx$selected$estimate %||% NA_real_)) {
      cat(sprintf("  Selected A          : %.4f (post-selection descriptive)\n", sel_ctx$selected$estimate))
    }
    if (is.finite(sel_ctx$stochastic_superiority_gain %||% NA_real_)) {
      cat(sprintf("  Selection change A : %+.4f\n", sel_ctx$stochastic_superiority_gain))
    }
    factor_sem <- sel_ctx$selected_factor_diagnostics %||% result$factor_semantic_diagnostics %||% NULL
    if (is.data.frame(factor_sem) && nrow(factor_sem) > 0L && any(is.finite(factor_sem$gap))) {
      z <- factor_sem[is.finite(factor_sem$gap), , drop = FALSE]
      weak <- z[which.min(z$gap), , drop = FALSE]
      cat(sprintf("  Weakest factor     : %s | gap %+.4f | A %s\n",
                  weak$factor[[1L]], weak$gap[[1L]],
                  if (is.finite(weak$stochastic_superiority[[1L]])) sprintf("%.4f", weak$stochastic_superiority[[1L]]) else "NA"))
    }
  }
  if (!is.null(result$q90_within)) cat(sprintf("  Q90 within-factor  : %.4f\n", result$q90_within))
  if (!is.null(result$q90_between)) cat(sprintf("  Q90 between-factor : %.4f\n", result$q90_between))
  if (!is.null(result$within_target_loss)) cat(sprintf("  Within target loss : %.4f\n", result$within_target_loss))
  if (!is.null(result$duplicate_penalty)) cat(sprintf("  Duplicate penalty  : %.4f\n", result$duplicate_penalty))
  if (!is.null(result$facet_coverage) && is.finite(result$facet_coverage)) cat(sprintf("  Facet coverage     : %.4f\n", result$facet_coverage))
  cat(sprintf("  Redundancy penalty : %.4f\n", result$redundancy_penalty))
  stab <- result$semantic_pair_perturbation_stability %||%
    result$split_half_stability
  if (!is.null(stab)) {
    if (!is.na(stab$stable)) cat(sprintf(
      "  Pair-perturbation heuristic: diff=%.4f [%s; boundary %.2f, uncalibrated]\n",
      stab$difference,
      if (isTRUE(stab$stable)) "HEURISTICALLY STABLE" else "HEURISTICALLY UNSTABLE",
      stab$heuristic_threshold %||% 0.10
    ))
  }
  if (is_unidimensional) {
    cat("\n-- SAMPLE-FREE PFA DIAGNOSTICS --------------------------\n")
    cat("  not applicable: partition/factor-recovery PFA requires at least two intended factors.\n")
  } else if (!is.null(result$pfa_diagnostics)) {
    pfa <- result$pfa_diagnostics
    cat("\n-- SAMPLE-FREE PFA DIAGNOSTICS --------------------------\n")
    if (isTRUE(pfa$available)) {
      cat(sprintf("  PFA score          : %.4f\n", pfa$score))
      cat(sprintf("  PFA role           : %s\n",
                  if (isTRUE(result$model_info$run_pfa_during_search)) {
                    sprintf("selection objective every %d iteration(s)", result$model_info$pfa_every %||% 1L)
                  } else if (identical(result$model_info$pfa_mode, "objective")) {
                    "final objective only"
                  } else {
                    "descriptive only"
                  }))
      if (!is.null(result$pfa_search_iterations)) {
        cat(sprintf("  Search-time PFA    : %d iteration(s), %d / %d available proposal diagnostics\n",
                    result$pfa_search_iterations %||% 0L,
                    result$pfa_search_successes %||% 0L,
                    result$pfa_search_attempts %||% 0L))
      }
      if (!is.null(result$pfa_objective_score) && is.finite(result$pfa_objective_score)) {
        cat(sprintf("  Objective PFA score: %.4f (%s extraction)\n",
                    result$pfa_objective_score, result$model_info$pfa_extraction %||% "search"))
      }
      if (is.finite(pfa$partition_agreement_ari %||% NA_real_)) {
        cat(sprintf("  Partition agreement ARI : %.4f (chance-adjusted)\n", pfa$partition_agreement_ari))
      }
      cat(sprintf("  Continuous PFA geometry: partition %.4f | primary %.4f | margin %.4f\n",
                  pfa$partition_quality_score %||% pfa$recovery_score,
                  pfa$continuous_salience_score %||% pfa$mean_primary_loading,
                  pfa$continuous_clarity_score %||% pfa$mean_loading_margin))
      cat(sprintf("  Threshold attainment   : presence %.4f | loading-ref %.4f | margin-ref %.4f (descriptive)\n",
                  pfa$recovery_score, pfa$salience_score, pfa$clarity_score))
      cat("  Presence note      : factor presence alone is not item-level partition accuracy; finite ARI now qualifies the continuous partition component.\n")
      cat(sprintf("  Mean primary/margin: %.4f / %.4f\n",
                  pfa$mean_primary_loading, pfa$mean_loading_margin))
      cat(sprintf("  Extraction/rotation: %s / %s\n", pfa$extraction, pfa$rotation))
      if (length(pfa$missing_factors) > 0L) {
        cat(sprintf("  Unrepresented PFA labels: %s\n", paste(pfa$missing_factors, collapse = ", ")))
      }
    } else {
      cat(sprintf("  unavailable: %s\n", pfa$note %||% "diagnostic failed"))
    }
  }
  cat("\n-- ACO METADATA ------------------------------------------\n")
  cat(sprintf("  Total iterations   : %d\n", result$total_iterations))
  esem_att <- result$esem_attempts; esem_fai <- result$esem_failures
  if (is.null(esem_att)) esem_att <- 0L
  if (is.null(esem_fai)) esem_fai <- 0L
  esem_ok <- result$esem_successes %||% (esem_att - esem_fai)
  cat(sprintf("  ESEM successes     : %d / %d\n", esem_ok, esem_att))
  cat(sprintf("  Elite archive size : %d\n", length(result$elite_archive)))
  cat(sprintf("  Optimization util. : %.4f\n", result$best_objective))
  if (!is.null(result$objective_context)) {
    cat(sprintf("  Objective regime   : %s\n", result$objective_context$evidence_regime %||% "unknown"))
    if (grepl("fallback", result$objective_context$evidence_regime %||% "", fixed = TRUE)) {
      cat("  [!] Fallback objective: do not compare as an ESEM-guided scale-quality score.\n")
    }
  }
  if (inherits(result$duplicate_cluster_id, "semantica_pair_constraints")) {
    cat(sprintf("  Direct conflicts   : %d (experimental; automatic=%s)\n",
      sum(result$duplicate_clusters$pair_evidence$pairs$hard_conflict),
      result$duplicate_cluster_id$automatic))
  } else if (!is.null(result$duplicate_clusters) && result$duplicate_clusters$n_clusters > 0L) {
    cat(sprintf("  Duplicate clusters : %d clusters / %d items guarded\n",
                result$duplicate_clusters$n_clusters,
                result$duplicate_clusters$n_items_clustered))
  }
  if (!is.null(result$summary$warnings) && !identical(result$summary$warnings, "none")) {
    cat("\n-- WARNINGS --------------------------------------------\n")
    for (w in result$summary$warnings) cat(sprintf("  [!] %s\n", w))
  }
  cat("-----------------------------------------------------------\n\n")
  invisible(result)
}

#' Inspect elite archive solutions
#' @param result Output from ACO_with_ESEM.
#' @param top_n Number of top solutions to display.
#' @return Invisibly returns the elite archive list.
#' @export
#' @examples
#' \dontrun{
#' inspect_elite_archive(result, top_n = 5L)
#' }
inspect_elite_archive <- function(result, top_n = 5) {
  archive <- result$elite_archive; scores <- result$elite_archive_scores
  cat(sprintf("\n-- TOP-%d ELITE SOLUTIONS ----------------------------\n", min(top_n, length(archive))))
  for (i in seq_len(min(top_n, length(archive)))) {
    entry <- archive[[i]]
    cat(sprintf("\n  [%d]  Final score: %.4f  (ACO iter: %d; %s)\n",
                i, scores[i], entry$iteration,
                entry$score_type %||% if (isTRUE(entry$do_esem)) "ESEM-scored" else "semantic"))
  }
  invisible(archive)
}

#' Inspect solution evaluation history
#' @param result Output from ACO_with_ESEM.
#' @param top_n Number of top solutions to display.
#' @param sort_by Column to sort by ("total", "sem_score", "pfa_score",
#'   "search_score", "esem_score").
#' @return Invisibly returns a data frame with all solution-history rows.
#' @export
#' @examples
#' \dontrun{
#' inspect_solution_history(result, top_n = 10L, sort_by = "total")
#' }
inspect_solution_history <- function(result, top_n = 10, sort_by = "total") {
  hist <- result$solution_history
  if (is.null(hist) || length(hist) == 0L) { cat("No solution history recorded (keep_solution_history=FALSE).\n"); return(invisible(NULL)) }
  df_hist <- data.frame(key = vapply(hist, `[[`, character(1L), "key"),
                        sem_score = vapply(hist, function(x) if (is.na(x$sem_score)) NA_real_ else x$sem_score, numeric(1L)),
                        pfa_score = vapply(hist, function(x) if (is.null(x$pfa_score) || is.na(x$pfa_score)) NA_real_ else x$pfa_score, numeric(1L)),
                        search_score = vapply(hist, function(x) if (is.null(x$search_score) || is.na(x$search_score)) NA_real_ else x$search_score, numeric(1L)),
                        esem_score = vapply(hist, function(x) if (is.null(x$esem_score) || is.na(x$esem_score)) NA_real_ else x$esem_score, numeric(1L)),
                        total = vapply(hist, function(x) x$total %||% NA_real_, numeric(1L)),
                        stage = vapply(hist, function(x) x$stage %||% "proposal", character(1L)),
                        converged = vapply(hist, function(x) isTRUE(x$converged), logical(1L)),
                        stringsAsFactors = FALSE)
  ord <- switch(sort_by,
                "total" = order(df_hist$total, decreasing = TRUE),
                "sem_score" = order(df_hist$sem_score, decreasing = TRUE),
                "pfa_score" = order(df_hist$pfa_score, decreasing = TRUE, na.last = TRUE),
                "search_score" = order(df_hist$search_score, decreasing = TRUE, na.last = TRUE),
                "esem_score" = order(df_hist$esem_score, decreasing = TRUE, na.last = TRUE),
                seq_len(nrow(df_hist)))
  df_top <- df_hist[ord[seq_len(min(top_n, nrow(df_hist)))], ]
  cat(sprintf("\n-- TOP-%d EVALUATED SOLUTIONS (sorted by %s) --------\n", nrow(df_top), sort_by))
  cat(sprintf("  Total unique solutions: %d\n\n", nrow(df_hist)))
  cat(sprintf("  %-42s  %7s  %7s  %7s  %7s  %7s\n", "Key", "Sem", "PFA", "Search", "ESEM", "Total"))
  cat(sprintf("  %s\n", strrep("-", 96)))
  for (i in seq_len(nrow(df_top))) {
    row <- df_top[i, ]
    cat(sprintf("  %-42s  %7.4f  %7s  %7s  %7s  %7.4f\n",
                substr(row$key, 1L, 42L),
                row$sem_score,
                if (is.na(row$pfa_score)) "  NA   " else sprintf("%.4f", row$pfa_score),
                if (is.na(row$search_score)) "  NA   " else sprintf("%.4f", row$search_score),
                if (is.na(row$esem_score)) "  NA   " else sprintf("%.4f", row$esem_score),
                row$total))
  }
  invisible(df_hist)
}
