args <- commandArgs(TRUE)
stopifnot(length(args) == 4L)
mode <- match.arg(args[[1L]], c("smoke", "source", "installed", "fallback", "isolated-n", "study-settings"))
candidate <- normalizePath(args[[2L]], winslash = "/", mustWork = TRUE)
library_path <- normalizePath(args[[3L]], winslash = "/", mustWork = TRUE)
out <- normalizePath(args[[4L]], winslash = "/", mustWork = TRUE)
events <- file.path(out, "diagnostic-events.jsonl")
stopifnot(!file.exists(events))
started <- proc.time()[["elapsed"]]
# Keep the first condition durable before the fallback handler gets it.
record <- function(stage, ...) {
  line <- jsonlite::toJSON(list(stage = stage, elapsed_seconds = proc.time()[["elapsed"]] - started,
    data = list(...)), auto_unbox = TRUE, null = "null", na = "null")
  cat(line, "\n", sep = "", file = events, append = TRUE)
}
observe <- function(stage, expr) {
  withCallingHandlers(expr, error = function(e) {
    call <- conditionCall(e)
    record("exception", operation = stage, classes = class(e), message = conditionMessage(e),
      call = if (is.null(call)) NULL else paste(deparse(call), collapse = "\n"),
      stack = lapply(sys.calls(), function(expr) paste(deparse(expr), collapse = "\n")))
  })
}
worker_identity <- function() {
  dependencies <- c("SEMANTICA", "parallelly", "Matrix", "lavaan", "pkgload", "testthat")
  loaded <- "SEMANTICA" %in% loadedNamespaces()
  versions <- lapply(dependencies, function(package) {
    path <- find.package(package, quiet = TRUE)
    if (!length(path)) return(NULL)
    list(path = normalizePath(path, winslash = "/"),
         version = unname(read.dcf(file.path(path, "DESCRIPTION"), fields = "Version")[1L, 1L]))
  })
  list(pid = Sys.getpid(), r = R.version.string, libraries = .libPaths(), rng_kind = RNGkind(),
    packages = stats::setNames(versions, dependencies), semantica_loaded = loaded,
    namespace_path = if (loaded) normalizePath(getNamespaceInfo(asNamespace("SEMANTICA"), "path"),
      winslash = "/") else NULL)
}
environment(worker_identity) <- baseenv()
worker_log <- file.path(out, "worker-stdout-stderr.log")
if (mode == "smoke") {
  (function() {
    cluster <- observe("loopback-create", parallelly::makeClusterPSOCK(2L, outfile = worker_log, timeout = 60))
    on.exit(parallel::stopCluster(cluster), add = TRUE)
    workers <- observe("loopback-rpc", parallel::clusterCall(cluster, worker_identity))
    pids <- vapply(workers, function(x) x$pid, integer(1L))
    stopifnot(length(unique(pids)) == 2L, !Sys.getpid() %in% pids)
    record("loopback-workers", workers = workers)
  })()
  record("terminal", passed = TRUE, mode = mode)
  quit(save = "no")
}

.libPaths(c(library_path, .libPaths()))
Sys.setenv(R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep), NOT_CRAN = "true")
library(testthat)
if (mode == "source") {
  observe("source-load-all", pkgload::load_all(candidate, quiet = TRUE))
} else {
  library("SEMANTICA", lib.loc = library_path, character.only = TRUE)
  stopifnot(identical(normalizePath(find.package("SEMANTICA"), winslash = "/"),
    file.path(library_path, "SEMANTICA")))
}
record("coordinator", mode = mode, identity = worker_identity())
inventory <- utils::installed.packages(noCache = TRUE)[, c("Package", "Version", "LibPath"), drop = FALSE]
inventory <- inventory[inventory[, "Package"] != "SEMANTICA", , drop = FALSE]
utils::write.table(inventory[do.call(order, as.data.frame(inventory)), ], row.names = FALSE,
  file = file.path(out, "dependency-inventory.tsv"), sep = "\t", quote = FALSE)
namespace <- asNamespace("SEMANTICA")
expected_package <- file.path(library_path, "SEMANTICA")
observe_worker <- function(task) {
  instrumented <- function(input) {
    withCallingHandlers(original(input), error = function(e) {
      cat("SEMANTICA_DIAGNOSTIC_WORKER_EXCEPTION", Sys.getpid(), "\n")
      dput(list(classes = class(e), message = conditionMessage(e),
        call = conditionCall(e), stack = sys.calls()))
      utils::flush.console()
    })
  }
  bindings <- new.env(parent = baseenv())
  bindings$original <- task
  environment(instrumented) <- bindings
  instrumented
}
mode_test <- function(which) {
  file <- file.path(candidate, "tests", "testthat", "test-native-finalization.R")
  title <- "parallel reference-N workers use current exported fitting helpers"
  expressions <- Filter(function(expr) is.call(expr) && identical(expr[[1L]], as.name("test_that")) &&
    identical(expr[[2L]], title), as.list(parse(file, encoding = "UTF-8")))
  stopifnot(length(expressions) == 1L)
  test <- expressions[[1L]]
  statements <- as.list(test[[3L]])
  at <- which(vapply(statements, function(expr) is.call(expr) &&
    identical(expr[[1L]], as.name("<-")) && identical(expr[[2L]], as.name("result")), logical(1L)))
  stopifnot(length(at) == 1L)
  test[[3L]] <- as.call(append(statements, list(quote(capture_result(result))), after = at))
  current_cluster <- NULL
  validated_pids <- integer()
  expected_pids <- integer()
  check_workers <- function(stage, cluster) {
    workers <- observe(stage, parallel::clusterCall(cluster, worker_identity))
    record(stage, workers = workers)
    if (which == "installed") {
      for (worker in workers) {
        if (worker$semantica_loaded &&
            !identical(worker$namespace_path, expected_package))
          stop("Installed PSOCK worker resolved a different SEMANTICA namespace.")
        if (worker$semantica_loaded) validated_pids <<- union(validated_pids, worker$pid)
      }
    }
    workers
  }
  make <- get(".semantica_make_cluster", namespace)
  export <- get(".semantica_cluster_export_environment", namespace)
  dispatch <- get(".semantica_par_lapply_lb_or_serial", namespace)
  make_psock <- get("makeClusterPSOCK", asNamespace("parallelly"))
  cluster_call <- get("clusterCall", asNamespace("parallel"))
  testthat::local_mocked_bindings(clusterCall = function(cl, fun, ...)
    observe("worker-initialization-rpc", cluster_call(cl, fun, ...)), .package = "parallel")
  testthat::local_mocked_bindings(makeClusterPSOCK = function(...)
    observe("makeClusterPSOCK", make_psock(...)), .package = "parallelly")
  testthat::local_mocked_bindings(
    .semantica_make_cluster = function(resource_plan, ...) {
      current_cluster <<- observe("native-cluster-initialization", make(resource_plan, ..., outfile = worker_log))
      if (!is.null(current_cluster))
        expected_pids <<- union(expected_pids, vapply(check_workers("worker-started", current_cluster),
          function(x) x$pid, integer(1L)))
      current_cluster
    },
    .semantica_cluster_export_environment = function(cluster, envir) {
      value <- observe("native-worker-export", export(cluster, envir))
      if (!is.null(cluster)) check_workers("worker-export-complete", cluster)
      value
    },
    .semantica_par_lapply_lb_or_serial = function(cl, x, fun, serial_fun = fun,
        on_parallel_error = NULL, retry_parallel = NULL, parallel_fun = parallel::parLapplyLB) {
      result <- dispatch(cl, x, fun, serial_fun, on_parallel_error, retry_parallel,
        parallel_fun = function(cluster, tasks, task) {
          value <- observe("parallel-dispatch-before-fallback",
            parallel_fun(cluster, tasks, observe_worker(task)))
          check_workers("worker-task-complete", cluster)
          value
        })
      result
    }, .package = "SEMANTICA")
  capture_result <- function(result) {
    checkpoint <- file.path(result$finalization_checkpoint$directory, "semantic-n-request.rds")
    request <- semantica_read_checkpoint(checkpoint)
    record("reference-n-result", rng_scope = request$rng_scope,
      n_successful = result$semantic_n_sensitivity$summary$successful_fits,
      effective_backend = result$semantic_n_sensitivity$execution$backend,
      resource = result$performance$resource[c("final_parallel_fallbacks", "effective_workers", "requested_workers")],
      search_fallbacks = result$reproducibility$search_esem_parallel_fallbacks,
      final_fallbacks = result$reproducibility$final_parallel_fallbacks,
      requested_workers = result$reproducibility$requested_workers,
      effective_workers = result$reproducibility$effective_workers,
      requested_rng_kind = request$rng$kind,
      requested_rng_sha256 = digest::digest(request$rng, algo = "sha256"),
      checkpoint_sha256 = digest::digest(file = checkpoint, algo = "sha256"),
      installed_worker_pids_verified = validated_pids,
      observed_worker_pids = expected_pids)
  }
  test_that <- testthat::test_that
  result <- tryCatch({
    reporter <- testthat::ListReporter$new()
    testthat::with_reporter(reporter, {
      reporter$start_file(basename(file))
      eval(test)
      reporter$end_file()
    })
    checks <- as.data.frame(reporter$get_results())
    stopifnot(nrow(checks) == 1L)
    record("original-assertions", passed = checks$passed, failed = checks$failed,
      errors = checks$error, warnings = checks$warning, skipped = checks$skipped,
      messages = vapply(checks$result[[1L]], conditionMessage, character(1L)))
    stopifnot(!checks$skipped, checks$passed >= 4L,
      checks$failed == 0L, !checks$error, checks$warning == 0L)
    if (which == "installed") {
      stopifnot(length(expected_pids) == 2L, setequal(expected_pids, validated_pids))
    }
    TRUE
  }, error = function(e) {
    record("assertion-or-worker-identity-failed", classes = class(e), message = conditionMessage(e))
    FALSE
  })
  record("terminal", passed = result, mode = which)
  result
}

if (mode %in% c("source", "installed")) {
  quit(save = "no", status = if (mode_test(mode)) 0L else 1L)
}

if (mode == "study-settings") {
  setwd(candidate)
  definitions <- new.env()
  sys.source("examples/hexaco-simulation-config.R", envir = definitions)
  arguments <- definitions$study_arguments()
  weights <- definitions$weight_configurations()
  arms <- weights[match(c("W01", "W22"), weights$condition_id), ]
  native <- get(".semantica_resource_args", namespace)(arguments$resources)
  pfa <- lapply(arms$pfa_weight, function(weight)
    semantica_pfa_config(mode = "objective", weight = weight, during_search = TRUE, every = 1L))
  stopifnot(identical(arms$condition_id, c("W01", "W22")),
    identical(arms$esem_weight, c(0, .5)), identical(arms$pfa_weight, c(0, .2)),
    identical(arms$nominal_semantic, c(1, .4)),
    identical(arms$nominal_esem, c(0, .5)), identical(arms$nominal_pfa, c(0, .1)),
    identical(as.integer(native$n.cores), 1L), identical(native$use_parallel, FALSE),
    identical(arguments$diagnostics$semantic_n_execution, "isolated"),
    identical(as.numeric(arguments$diagnostics$semantic_n_max_seconds), 30),
    identical(arguments$quality$final_selection_mode, "scalar"),
    identical(arguments$quality$psychometric_guard_action, "report_only"),
    identical(arguments$esem$score_mode, "continuous_balanced"))
  record("prospective-study-settings", weights = arms, esem_search = arms$esem_weight > 0,
    pfa = pfa, native = native, diagnostics = arguments$diagnostics,
    selection = arguments$quality$final_selection_mode, utility = arguments$esem$score_mode)
  record("terminal", passed = TRUE, mode = mode)
  quit(save = "no")
}

if (mode == "isolated-n") {
  file <- file.path(candidate, "tests", "testthat", "test-native-finalization.R")
  title <- "a native selected core exists even when reference-N diagnostics are deferred"
  expressions <- Filter(function(expr) is.call(expr) && identical(expr[[1L]], as.name("test_that")) &&
    identical(expr[[2L]], title), as.list(parse(file, encoding = "UTF-8")))
  stopifnot(length(expressions) == 1L)
  trial <- expressions[[1L]]
  statements <- c(as.list(trial[[3L]]), list(quote({
    snapshot <- get(".semantica_rng_snapshot", namespace)
    before <- snapshot()
    directory <- result$finalization_checkpoint$directory
    selected_before <- digest::digest(file = result$finalization_checkpoint$core, algo = "sha256")
    stopifnot(identical(request$rng_scope, "serial"),
              identical(request$source, get(".semantica_finalization_source", namespace)()))
    resumed <- observe("isolated-reference-n-child", semantica_resume_diagnostics(directory, max_seconds = 30))
    for (log in c("stdout.log", "stderr.log")) {
      path <- file.path(resumed$execution$attempt_dir, log)
      if (file.exists(path)) stopifnot(file.copy(path, file.path(out, paste0("child-", log))))
    }
    record("isolated-reference-n-child", rng_scope = request$rng_scope,
      status = resumed$status, execution = resumed$execution,
      requested_workers = result$reproducibility$requested_workers,
      effective_workers = result$reproducibility$effective_workers)
    stopifnot(identical(resumed$status, "completed"), identical(snapshot(), before),
      identical(selected_before, digest::digest(file = result$finalization_checkpoint$core, algo = "sha256")),
      !dir.exists(file.path(directory, ".diagnostics-running")))
  })))
  trial[[3L]] <- as.call(statements)
  test_that <- testthat::test_that
  eval(trial)
  record("terminal", passed = TRUE, mode = mode)
  quit(save = "no")
}

(function() {
  cluster <- observe("control-create", parallelly::makeClusterPSOCK(2L, outfile = worker_log, timeout = 60))
  on.exit(parallel::stopCluster(cluster), add = TRUE)
  worker <- function(x) {
    cat("Injected control task ", x, "\n", sep = "")
    utils::flush.console()
    if (x == 2L) stop("SEMANTICA_DIAGNOSTIC_INJECTED_WORKER_FAILURE")
    list(task = x, source = "parallel-partial")
  }
  environment(worker) <- baseenv()
  set.seed(246L)
  snapshot <- get(".semantica_rng_snapshot", namespace)
  before <- snapshot()
  observed <- integer()
  failure <- NULL
  serial_fun <- function(x) {
    observed <<- c(observed, x)
    list(task = x, source = "serial", draw = SEMANTICA:::.semantica_with_task_seed(246L + x, runif(1L)))
  }
  tasks <- list(1L, 2L)
  output <- SEMANTICA:::.semantica_par_lapply_lb_or_serial(cluster, tasks, worker,
    serial_fun = serial_fun, on_parallel_error = function(e) failure <<- e,
    parallel_fun = function(cl, task, fun)
      observe("injected-worker-before-fallback", parallel::parLapplyLB(cl, task, observe_worker(fun))))
  expected <- lapply(tasks, function(x)
    SEMANTICA:::.semantica_with_task_seed(246L + x, runif(1L)))
  stopifnot(inherits(failure, "condition"),
    grepl("SEMANTICA_DIAGNOSTIC_INJECTED_WORKER_FAILURE", conditionMessage(failure), fixed = TRUE),
    identical(observed, unlist(tasks, use.names = FALSE)),
    all(vapply(output, function(x) identical(x$source, "serial"), logical(1L))),
    identical(lapply(output, function(x) x$draw), expected),
    identical(snapshot(), before))
  parallel::stopCluster(cluster)
  on.exit(NULL)
  started_tasks <- grep("^Injected control task [12]$", readLines(worker_log, warn = FALSE), value = TRUE)
  stopifnot(identical(sort(started_tasks), paste("Injected control task", 1:2)))
  record("injected-fallback", requested_backend = "parallel", effective_backend = "serial",
    task_slots_submitted = length(tasks), worker_tasks_started = length(started_tasks),
    failed_task = 2L, native_retry_dispatches = 0L,
    serial_tasks = observed, partial_results_adopted = 0L, caller_rng_preserved = TRUE)
})()
record("terminal", passed = TRUE, mode = mode)
