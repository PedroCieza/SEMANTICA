args <- commandArgs(TRUE)
stopifnot(length(args) >= 4L)
mode <- args[[1L]]
candidate <- args[[2L]]
lib <- args[[3L]]
out <- args[[4L]]
.libPaths(c(lib, Sys.getenv("R_LIBS_USER"), .Library), include.site = FALSE)
stopifnot(as.character(getRversion()) == "4.5.3", R.version$platform == "x86_64-w64-mingw32",
  identical(R.version$crt, "ucrt"), identical(Sys.getlocale("LC_CTYPE"), "C"))
namespace_path <- function(pkg) {
  stopifnot(isNamespaceLoaded(pkg))
  path <- normalizePath(find.package(pkg), winslash = "/", mustWork = TRUE)
  locations <- file.path(.libPaths(), pkg)
  locations <- locations[file.exists(file.path(locations, "DESCRIPTION"))]
  locations <- unique(normalizePath(locations, winslash = "/", mustWork = TRUE))
  if (length(path) != 1L || length(locations) != 1L || !identical(path, locations)) {
    stop("Missing, shadowed or ambiguous namespace: ", pkg)
  }
  path
}

record_backend <- function() {
  # The same operation loads the numerical backend for startup and installed workers.
  mat <- matrix(c(2, 1, 1, 3), 2L)
  stopifnot(all(mat %*% diag(2L) == mat))
  pid <- Sys.getpid()
  threads <- c("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS",
    "OMP_DYNAMIC", "MKL_DYNAMIC", "BLIS_NUM_THREADS", "VECLIB_MAXIMUM_THREADS")
  fields <- c(pid = as.character(pid), platform = R.version$platform, crt = R.version$crt,
    r_version = as.character(getRversion()), raw_blas = extSoftVersion()[["BLAS"]],
    raw_lapack_library = La_library(), lapack_version = La_version(),
    matprod = getOption("matprod"), Sys.getenv(threads))
  stopifnot(!anyNA(fields), !any(grepl("[\t\r\n]", fields)))
  writeLines(paste(names(fields), fields, sep = "\t"), file.path(out, "runtime-fields.tsv"))
  result <- system2(Sys.getenv("E3_OBSERVER_PYTHON"), c("-I", "-B",
    shQuote(Sys.getenv("E3_MODULE_INSPECTOR"), type = "cmd"), as.character(pid),
    shQuote(R.home(), type = "cmd"), shQuote(out, type = "cmd")), stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(result, "status"))) {
    stop("Live numerical verification failed: ", paste(result, collapse = " "))
  }
}

if (mode == "startup") {
  stopifnot(identical(namespace_path("base"),
    normalizePath(file.path(.Library, "base"), winslash = "/", mustWork = TRUE)))
  invisible(loadNamespace("stats"))
  stopifnot(identical(namespace_path("stats"),
    normalizePath(file.path(.Library, "stats"), winslash = "/", mustWork = TRUE)))
  record_backend()
  writeLines('{"namespace_paths_verified":true}', file.path(out, "observation.json"))
  quit(save = "no", status = 0L)
}

ns <- asNamespace("SEMANTICA")
stopifnot(identical(namespace_path("SEMANTICA"),
  normalizePath(file.path(lib, "SEMANTICA"), winslash = "/", mustWork = TRUE)))
setwd(candidate)
source("examples/semantica-e3-pilot.R", local = TRUE)
RNGkind("L'Ecuyer-CMRG", "Inversion", "Rejection")
record_backend()

packet <- dirname(Sys.getenv("E3_MODULE_INSPECTOR"))
source(file.path(packet, "e3-selector.R"), local = TRUE)
aco_budget <- jsonlite::read_json(file.path(packet, "aco-budget.json"))
caps <- c(list(forms = 81L, iterations = 10L, search_esem_jobs = 0L, final_esem_jobs = 1L), aco_budget)
evaluator <- list(final_extraction = "ml", rotation = "promax", min_loading = .4, min_margin = .2)
emit <- function(value) jsonlite::write_json(value, file.path(out, "observation.json"),
  auto_unbox = TRUE, digits = NA, pretty = TRUE, null = "null", na = "null")
must_reject <- function(expr) stopifnot(inherits(try(force(expr), silent = TRUE), "try-error"))

# Enumerate factor-level subsets independently of e3_rev2_forms and of the native audit.
# Counts equal the number of required facets, so presence implies one item per facet.
independent_census <- function(task) {
  items <- task$items
  stopifnot(!anyNA(items[c("item_id", "item_text", "factor", "Facet")]),
    !anyDuplicated(items$item_id), identical(sort(unique(items$factor)), sort(names(task$factors))))
  per_factor <- lapply(names(task$factors), function(f) {
    part <- items[items$factor == f, ]
    facets <- names(task$factors[[f]]$facets)
    n <- task$selected_counts[[f]]
    stopifnot(n == length(facets), setequal(part$Facet, facets), choose(nrow(part), n) <= 256)
    combos <- combn(seq_len(nrow(part)), n, simplify = FALSE)
    lapply(Filter(function(i) setequal(part$Facet[i], facets), combos),
      function(i) part$item_id[i])
  })
  stopifnot(prod(lengths(per_factor)) <= caps$forms)
  forms <- Reduce(function(left, right) unlist(lapply(left, function(x)
    lapply(right, function(y) c(x, y))), recursive = FALSE), per_factor)
  normalized <- setNames(trimws(gsub("[[:space:]]+", " ", enc2utf8(items$item_text))), items$item_id)
  keys <- vapply(forms, e3_key, character(1))
  stopifnot(!anyDuplicated(keys), all(unlist(forms, use.names = FALSE) %in% items$item_id))
  legal <- vapply(forms, function(ids) !anyDuplicated(normalized[ids]), logical(1))
  list(forms = setNames(forms, keys), legal = keys[legal],
    subset_checks = sum(vapply(names(task$factors), function(f)
      choose(sum(items$factor == f), task$selected_counts[[f]]), numeric(1))))
}

bind_native <- function(selection, census) {
  task <- selection$task
  stopifnot(setequal(names(e3_rev2_forms(task, caps$forms)), names(census$forms)))
  audit <- tryCatch(SEMANTICA::semantica_audit_solutions(selection$similarity,
    transform(task$items, ID = item_id, Dimension = factor, item = item_text),
    task$selected_counts, census$forms, stage = "proposal", max_forms = caps$forms,
    max_new_esem_fits = 0L, execute = TRUE, seed = 1L,
    redundancy = SEMANTICA::semantica_redundancy_policy(), facet_constraint_mode = "presence",
    preaco_min_slack = 0L, preaco_feasibility_action = "stop",
    psychometric_guard_action = "report_only", run_esem_during_search = FALSE, esem_weight = 0,
    pfa_mode = "off", dfi_warmup_iters = 0L, dfi_mode = "heuristic_semantic",
    final_equivtest = FALSE, final_structure_repair = FALSE, final_selection_mode = "scalar",
    semantic_n_sensitivity = FALSE, validation_n_diagnostic = FALSE,
    use_parallel = FALSE, n.cores = 1L, verbose = FALSE),
    semantica_error_preaco_infeasible = identity)
  if (inherits(audit, "semantica_error_preaco_infeasible")) {
    stopifnot(!length(census$legal))
    return(list(keys = character(), scores = numeric(), native_proof = conditionMessage(audit)))
  }
  rows <- audit$results
  stopifnot(length(census$legal) > 0L, !anyDuplicated(rows$solution_id),
    setequal(rows$solution_id, names(census$forms)), !anyNA(rows$native_legal))
  legal <- rows[rows$native_legal, , drop = FALSE]
  stopifnot(setequal(legal$solution_id, census$legal), all(is.finite(legal$proposal_score)))
  list(keys = legal$solution_id, scores = setNames(legal$proposal_score, legal$solution_id),
    native_proof = "full_native_audit_agrees")
}

read_row <- function(path) {
  row <- jsonlite::read_json(path, simplifyVector = TRUE)
  list(role = "development", scenario = row$scenario, aco_seed = as.integer(row$pool_seed))
}
truth_flags <- function(census, pool) {
  setTimeLimit(elapsed = 30, transient = TRUE)
  on.exit(setTimeLimit(cpu = Inf, elapsed = Inf, transient = FALSE))
  vapply(census$forms[census$legal], function(ids) {
    result <- benchmark_external_evaluate(list(selected_ids = ids), pool$selection$task, pool$truth)
    stopifnot(identical(result$status, "completed"), is.logical(result$external_adequacy),
      !is.na(result$external_adequacy))
    result$external_adequacy
  }, logical(1))
}

# These are optimizer/backend entries. Native ESEM fit-request telemetry remains separate.
solver_entry_limit <- 2L
solver_tracker <- function(directory) {
  tracker <- new.env(parent = emptyenv())
  tracker$counts <- c(pfa = 0L, lavaan_optimizer = 0L)
  tracker$entries <- 0L
  tracker$enter <- function(kind) {
    tracker$entries <- tracker$entries + 1L
    count <- tracker$counts[[kind]] + 1L
    tracker$counts[[kind]] <- count
    blocked <- count > solver_entry_limit
    cat(sprintf("%d\t%s\t%d\t%s\n", tracker$entries, kind, count,
      if (blocked) "blocked" else "entered"),
      file = file.path(directory, "solver-entries.log"), append = TRUE)
    if (blocked) {
      message <- paste("Registered solver-entry budget exhausted:", kind, count)
      writeLines(message, file.path(directory, "solver-cap-violation.txt"))
      signalCondition(structure(list(message = message, backend = kind),
        class = c("e3_solver_cap", "condition")))
      stop(message, call. = FALSE)
    }
  }
  options(semantica.optional_e3 = tracker)
  tracker
}

watch_solvers <- function(directory) {
  lavaan <- loadNamespace("lavaan")
  stopifnot(identical(utils::packageDescription("lavaan", fields = "Version"), "0.7-3"))
  targets <- list(pfa = c(package = "stats", symbol = "factanal"),
    lavaan_optimizer = c(package = "lavaan", symbol = "lav_model_est"))
  for (target in targets) {
    ns <- asNamespace(target[["package"]])
    stopifnot(is.function(get0(target[["symbol"]], envir = ns, inherits = FALSE)))
  }
  for (kind in names(targets)) {
    target <- targets[[kind]]
    entry <- substitute(getOption("semantica.optional_e3")$enter(KIND), list(KIND = kind))
    trace(target[["symbol"]], tracer = entry, where = asNamespace(target[["package"]]), print = FALSE)
  }
  solver_tracker(directory)
}

enforce_solver_cap <- function(expr) {
  tryCatch(expr, e3_solver_cap = function(e) stop(conditionMessage(e), call. = FALSE))
}

qualify_solver_counters <- function(directory) {
  dir.create(directory)
  tracker <- watch_solvers(directory)
  ids <- paste0("i", 1:8)
  intended <- setNames(rep(c("A", "B"), each = 4L), ids)
  loadings <- cbind(c(.78, .74, .70, .66, rep(0, 4L)), c(rep(0, 4L), .79, .75, .71, .67))
  correlation <- loadings %*% matrix(c(1, .25, .25, 1), 2L) %*% t(loadings)
  diag(correlation) <- 1
  dimnames(correlation) <- list(ids, ids)
  syntax <- ns$build_esem_syntax_safe(ids, intended, c("A", "B"))
  calls <- list(
    pfa = function() ns$compute_pfa_diagnostics(correlation, intended, c("A", "B"),
      extraction = "ml", rotation = "promax"),
    lavaan_optimizer = function() {
      result <- ns$run_esem_on_matrix(syntax, correlation, n_obs = 300L, estimator = "ML",
        fallback = FALSE, return_diagnostics = TRUE)
      stopifnot(result$solver_attempts_started == 1L)
    })
  for (kind in names(calls)) {
    fit <- calls[[kind]]
    enforce_solver_cap(fit())
    stopifnot(tracker$counts[[kind]] >= 1L)
    if (tracker$counts[[kind]] < solver_entry_limit) enforce_solver_cap(fit())
    stopifnot(tracker$counts[[kind]] == solver_entry_limit)
    blocked <- tryCatch(
      tryCatch({fit(); FALSE}, error = function(e) FALSE),
      e3_solver_cap = function(e) identical(e$backend, kind))
    stopifnot(blocked, tracker$counts[[kind]] == solver_entry_limit + 1L)
  }
  entries <- utils::read.delim(file.path(directory, "solver-entries.log"), header = FALSE,
    col.names = c("entry", "backend", "ordinal", "status"))
  stopifnot(identical(entries$entry, seq_len(6L)))
  for (kind in names(calls)) {
    rows <- entries[entries$backend == kind, ]
    stopifnot(identical(rows$ordinal, 1:3), identical(rows$status, c("entered", "entered", "blocked")))
  }
  list(lavaan_version = "0.7-3", entries = entries, survived_ordinary_error_handler = TRUE)
}

grade_field <- function(result, name) {
  if (!name %in% names(result)) stop("Missing grading field: ", name)
  result[[name]]
}

grade_keys <- function(value, name) {
  # Unsimplified JSON keeps [] distinct from null and from a named object.
  scalar <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  if (scalar(value)) return(value)
  if (!is.list(value) || !is.null(names(value)) || !all(vapply(value, scalar, logical(1L)))) {
    stop("Malformed candidate collection: ", name)
  }
  keys <- vapply(value, identity, character(1L))
  if (anyDuplicated(keys)) stop("Duplicate identifiers in ", name)
  keys
}

grade_selection <- function(result, flags, method) {
  if (!is.list(result) || is.null(names(result)) || anyDuplicated(names(result))) {
    stop("Selector outcome is not a unique-key object")
  }
  status <- grade_field(result, "status")
  if (!is.character(status) || length(status) != 1L ||
      !status %in% c("completed", "native_infeasible", "timeout")) stop("Unsupported terminal selector status")
  if (status != "completed") {
    if (status == "native_infeasible" && length(flags)) stop("Infeasibility contradicts independent legal census")
    return(list(status = status, adequacy = if (status == "native_infeasible") FALSE else NULL,
      advance = if (status == "native_infeasible") FALSE else NULL,
      false_advance = if (status == "native_infeasible") FALSE else NULL,
      assessment_available = NULL, regret = NULL, adequate_scored = NULL, adequate_archived = NULL,
      proposal_accounting = result$proposal_accounting, solver_entries = result$solver_entries))
  }
  scored <- grade_keys(grade_field(result, "scored_keys"), "scored_keys")
  archived <- grade_keys(grade_field(result, "archived_keys"), "archived_keys")
  provisional <- grade_keys(grade_field(result, "provisional"), "provisional")
  recommended <- grade_keys(grade_field(result, "recommended"), "recommended")
  shortlist <- grade_field(result, "shortlist")
  if (!is.list(shortlist) || !is.null(names(shortlist)) || !length(shortlist)) stop("Malformed shortlist")
  short_keys <- vapply(shortlist, function(form) e3_key(grade_keys(form, "shortlist")), character(1L))
  key <- e3_key(provisional)
  legal <- names(flags)
  if (!length(provisional) || !length(scored) || !key %in% short_keys ||
      !all(c(scored, archived, short_keys) %in% legal)) stop("Unknown or incomplete candidate evidence")
  if (length(recommended) && !identical(e3_key(recommended), key)) stop("Recommendation differs from provisional form")
  tie <- grade_field(result, "unresolved_exact_tie")
  available <- grade_field(result, "assessment_available")
  scalar_logical <- function(x) is.logical(x) && length(x) == 1L && !is.na(x)
  if (!scalar_logical(tie) || !scalar_logical(available) ||
      (length(recommended) && (tie || !available))) stop("Invalid tie, recommendation or assessment state")
  regret <- grade_field(result, "observable_regret")
  if (!is.numeric(regret) || length(regret) != 1L || !is.finite(regret)) stop("Missing or invalid observable regret")
  if (method == "aco") {
    accounting <- grade_field(result, "proposal_accounting")
    if (!isTRUE(accounting$trace_complete) || !identical(accounting$disposition, "complete")) {
      stop("Incomplete completed ACO trace")
    }
  } else {
    audited <- grade_keys(grade_field(result, "audited_legal"), "audited_legal")
    if (!setequal(audited, legal) || !setequal(scored, legal) || length(archived)) {
      stop("Finite-census selector evidence disagrees with independent legal census")
    }
  }
  list(status = status, adequacy = flags[[key]], advance = length(recommended) > 0L,
    false_advance = length(recommended) > 0L && !flags[[key]], assessment_available = available, regret = regret,
    adequate_scored = sum(flags[scored]), adequate_archived = sum(flags[archived]),
    proposal_accounting = result$proposal_accounting, solver_entries = result$solver_entries,
    native_search_esem_requests = result$search_esem, native_final_esem_requests = result$final_esem)
}

grade_interface_controls <- function() {
  parse <- function(text) jsonlite::fromJSON(text, simplifyVector = FALSE)
  flags <- c("a|b" = TRUE, "a|c" = FALSE)
  baseline <- parse('{"status":"completed","provisional":["a","b"],"shortlist":[["a","b"]],"recommended":[],"scored_keys":["a|b","a|c"],"archived_keys":[],"audited_legal":["a|b","a|c"],"unresolved_exact_tie":true,"assessment_available":true,"observable_regret":0}')
  exact <- grade_selection(baseline, flags, "exact")
  stopifnot(exact$adequacy, !exact$advance, exact$adequate_archived == 0L, exact$adequate_scored == 1L)
  aco <- baseline
  aco$unresolved_exact_tie <- FALSE
  aco$scored_keys <- parse('"a|c"')
  aco$archived_keys <- parse('["a|c"]')
  aco$provisional <- parse('["a","c"]')
  aco$shortlist <- list(aco$provisional)
  aco$recommended <- aco$provisional
  aco$proposal_accounting <- list(disposition = "complete", trace_complete = TRUE)
  negative <- grade_selection(aco, flags, "aco")
  stopifnot(!negative$adequacy, negative$false_advance, negative$adequate_archived == 0L)
  multi <- aco
  multi$archived_keys <- parse('["a|b","a|c"]')
  stopifnot(grade_selection(multi, flags, "aco")$adequate_archived == 1L)
  unavailable <- baseline
  unavailable$assessment_available <- FALSE
  unavailable$unresolved_exact_tie <- FALSE
  unavailable <- grade_selection(unavailable, flags, "greedy")
  stopifnot(!unavailable$assessment_available, unavailable$adequacy)
  infeasible <- grade_selection(parse('{"status":"native_infeasible"}'), logical(), "aco")
  timeout <- grade_selection(parse('{"status":"timeout"}'), flags, "random")
  stopifnot(identical(infeasible$adequacy, FALSE), is.null(infeasible$assessment_available),
    is.null(timeout$adequacy), is.null(timeout$regret))
  rejects <- function(record) must_reject(grade_selection(record, flags, "aco"))
  missing <- aco; missing$archived_keys <- NULL; rejects(missing)
  for (bad in c('null', '{}', '[null]', '[1]', '[["a|b"]]', '"unknown"')) {
    invalid <- aco; invalid["archived_keys"] <- list(parse(bad)); rejects(invalid)
  }
  invalid <- aco; invalid$proposal_accounting$trace_complete <- FALSE; rejects(invalid)
  invalid <- aco; invalid$recommended <- parse('["a","b"]'); rejects(invalid)
  invalid <- aco; invalid$provisional <- parse('["a","z"]'); rejects(invalid)
  invalid <- aco; invalid$observable_regret <- NULL; rejects(invalid)
  invalid <- aco; invalid$status <- "error"; rejects(invalid)
  must_reject(grade_selection(parse('{"status":"native_infeasible"}'), flags, "aco"))
  list(exact = exact, aco = negative, greedy = unavailable, random = timeout, native_infeasible = infeasible)
}

if (mode == "identity") {
  dynamic <- loadNamespace("dynamic")
  stopifnot(all(c("cfaHB", "cfaOne", "DDDFI", "equivTest") %in% getNamespaceExports(dynamic)))
  control <- e3_rev2_make_pool(list(role = "development", scenario = "clean_positive", aco_seed = 192803011L))
  # The generator's native E3 boundary consumes a similarity matrix. Seal exactly
  # that input, and verify independent RDS reading in the next fresh worker.
  input <- control$selection
  saveRDS(input, file.path(out, "identity.rds"), version = 3L)
  saveRDS(ns$.semantica_object_md5(input), file.path(out, "identity-seal.rds"), version = 3L)
  inventory <- utils::installed.packages(noCache = TRUE)[, c("Package", "Version", "Built", "LibPath")]
  utils::write.table(inventory, file.path(out, "dependencies.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)
  packages <- sort(loadedNamespaces())
  locations <- setNames(lapply(packages, namespace_path), packages)
  emit(list(exports = sort(getNamespaceExports(ns)), version = as.character(getRversion()),
    platform = R.version$platform, crt = R.version$crt, locale = Sys.getlocale(),
    encoding = infoRDS(file.path(out, "identity.rds"))$native_encoding,
    rds = infoRDS(file.path(out, "identity.rds"))$version,
    blas = extSoftVersion()[["BLAS"]], rng = RNGkind(),
    distribution_library = normalizePath(.Library, winslash = "/", mustWork = TRUE),
    loaded_namespace_paths = locations))
} else if (mode == "numerical-control") {
  fixtures <- args[-seq_len(4L)]
  checks <- file.path(out, "numerical-fixtures")
  dir.create(checks)
  stopifnot(length(fixtures) > 0L, !anyDuplicated(basename(fixtures)),
    all(file.copy(file.path(candidate, fixtures), checks)))
  Sys.setenv(NOT_CRAN = "true")
  library(SEMANTICA, lib.loc = lib)
  result <- as.data.frame(testthat::test_dir(checks, package = "SEMANTICA",
    load_package = "installed", load_helpers = FALSE, reporter = "summary",
    stop_on_failure = TRUE, stop_on_warning = TRUE))
  files <- sort(unique(basename(result$file)))
  stopifnot(setequal(files, basename(fixtures)), all(result$failed == 0L),
    all(!result$error), all(!result$skipped), all(result$warning == 0L))
  counts <- tapply(result$passed, basename(result$file), sum)
  stopifnot(all(counts > 0L))
  emit(list(files = as.list(files), assertions_by_file = as.list(counts)))
} else if (mode == "dfi-control") {
  dynamic <- loadNamespace("dynamic")
  location <- namespace_path("dynamic")
  stopifnot(identical(location, normalizePath(file.path(Sys.getenv("R_LIBS_USER"), "dynamic"),
    winslash = "/", mustWork = TRUE)),
    all(c("cfaHB", "cfaOne", "DDDFI", "equivTest") %in% getNamespaceExports(dynamic)))
  fixture <- file.path(out, "test-dfi-failure-telemetry.R")
  stopifnot(file.copy(file.path(candidate, "tests", "testthat", basename(fixture)), fixture))
  controls <- c("DFI failed calibration records are counted but unusable" = 7L,
    "DFI adaptive batching can stop on futility without accepting cutoffs" = 4L,
    "strict search fallback respects the ESEM search calibration budget" = 3L)
  results <- lapply(names(controls), function(label) {
    result <- as.data.frame(testthat::test_file(fixture, desc = label, reporter = "summary"))
    stopifnot(nrow(result) == 1L, identical(result$test, label),
      result$failed == 0L, !result$error, !result$skipped, result$warning == 0L,
      result$passed == controls[[label]])
    list(test = label, passed = result$passed)
  })
  emit(list(controls = results, namespace = location,
    version = as.character(getNamespaceVersion(dynamic)), exports = sort(getNamespaceExports(dynamic))))
} else if (mode == "probe") {
  solver_proof <- withr::with_preserve_seed(qualify_solver_counters(file.path(out, "solver-control")))
  original <- readRDS(file.path(args[[5L]], "identity.rds"))
  seal <- readRDS(file.path(args[[5L]], "identity-seal.rds"))
  verify <- function(input) stopifnot(identical(ns$.semantica_object_md5(input), seal))
  verify(original)
  changed <- original
  changed$task$items$item_text[[1L]] <- "changed"
  must_reject(verify(changed))
  changed <- original
  changed$similarity[1L, 2L] <- changed$similarity[1L, 2L] + 1 / 128
  must_reject(verify(changed))
  changed <- original
  changed$similarity <- changed$similarity[-1L, , drop = FALSE]
  must_reject(verify(changed))
  for (scenario in c("clean_positive", "correctly_grouped_weak_negative", "infeasible_duplicate_negative")) {
    row <- list(role = "development", scenario = scenario, aco_seed = 192803011L)
    pool <- e3_rev2_make_pool(row)
    census <- independent_census(pool$selection$task)
    native <- bind_native(pool$selection, census)
    truth <- truth_flags(census, pool)
    stopifnot(length(census$legal) == if (scenario == "infeasible_duplicate_negative") 0L else 81L,
      sum(truth) == as.integer(scenario == "clean_positive"))
    if (length(native$keys)) {
      pick <- benchmark_with_stream(benchmark_streams(1L, 193000001L)[[1L]], sample(native$keys, 1L))
      stopifnot(length(pick) == 1L, pick %in% census$legal)
      if (scenario == "clean_positive") {
        setwd(out)
        tracker <- solver_tracker(out)
        result <- enforce_solver_cap(e3_rev2_select(pool$selection, "random", caps, 193000001L,
          out, evaluator, FALSE))
        expected <- benchmark_with_stream(benchmark_streams(1L, 193000001L)[[1L]],
          sample(result$audited_legal, 1L))
        stopifnot(identical(result$status, "completed"),
          identical(e3_key(result$provisional), expected), setequal(result$audited_legal, census$legal),
          all(tracker$counts <= solver_entry_limit))
      }
      invalid <- pool$selection$task
      invalid$items$item_id[[2L]] <- invalid$items$item_id[[1L]]
      must_reject(independent_census(invalid))
    }
  }
  emit(list(fresh_process_identity = TRUE, mutations_rejected = TRUE, known_census = TRUE,
    solver_instrumentation = solver_proof))
} else if (mode == "pool") {
  row <- read_row(args[[5L]])
  setwd(out)
  tracker <- watch_solvers(out)
  pool <- e3_rev2_make_pool(row)
  census <- independent_census(pool$selection$task)
  native <- enforce_solver_cap(bind_native(pool$selection, census))
  flags <- truth_flags(census, pool)
  stopifnot(length(census$legal) == if (row$scenario == "infeasible_duplicate_negative") 0L else 81L,
    sum(flags) == as.integer(row$scenario == "clean_positive"), tracker$entries == 0L)
  saveRDS(list(selection = pool$selection, native = native), file.path(out, "input.rds"), version = 3L)
  emit(list(legal = length(census$legal), adequate = sum(flags), forms = length(census$forms),
    independent_subset_checks = census$subset_checks, native_proof = native$native_proof))
} else if (mode == "select") {
  input <- readRDS(args[[5L]])
  method <- args[[6L]]
  seed <- as.integer(args[[7L]])
  setwd(out)
  tracker <- watch_solvers(out)
  result <- enforce_solver_cap(tryCatch(
    e3_rev2_select(input$selection, method, caps, seed, out, evaluator, FALSE),
    semantica_error_preaco_infeasible = function(e) list(status = "native_infeasible",
      reason = conditionMessage(e))))
  stopifnot(all(tracker$counts <= solver_entry_limit))
  result$solver_entries <- as.list(tracker$counts)
  if (result$status == "completed") {
    key <- e3_key(result$provisional)
    stopifnot(key %in% input$native$keys, !isTRUE(result$cap_breach),
      method == "aco" || setequal(result$audited_legal, input$native$keys))
    if (method == "random") {
      keys <- result$audited_legal
      stopifnot(!anyDuplicated(keys), identical(key, benchmark_with_stream(
        benchmark_streams(1L, seed)[[1L]], sample(keys, 1L))))
    }
    result$observable_regret <- max(input$native$scores) - input$native$scores[[key]]
    result$assessment_available <- !identical(result$structural_gate, "unavailable")
    result$census_keys_scored <- if (method == "aco") 0L else length(result$audited_legal)
  } else stopifnot(!length(input$native$keys), identical(result$status, "native_infeasible"))
  emit(result)
} else if (mode == "grade") {
  pool <- e3_rev2_make_pool(read_row(args[[5L]]))
  input <- readRDS(args[[6L]])
  stopifnot(identical(pool$selection, input$selection))
  census <- independent_census(pool$selection$task)
  flags <- truth_flags(census, pool)
  methods <- c("exact", "aco", "greedy", "random")
  stopifnot(length(args) %in% c(10L, 11L))
  selected <- lapply(args[7:10], jsonlite::read_json, simplifyVector = FALSE)
  records <- setNames(Map(function(result, method) grade_selection(result, flags, method),
    selected, methods), methods)
  report <- list(legal = length(flags), adequate = sum(flags), results = records)
  if (length(args) == 11L) {
    stopifnot(identical(args[[11L]], "regression"))
    # In the planted development fixture, only the one form with all strong
    # indicators is adequate. Derive that key independently of the grader.
    oracle_key <- e3_key(names(pool$truth$truth_suitable)[pool$truth$truth_suitable])
    stopifnot(length(flags) == 81L, sum(flags) == 1L, oracle_key %in% names(flags))
    for (method in methods) {
      raw <- selected[[match(method, methods)]]
      observed <- records[[method]]
      ids <- unlist(raw$provisional, use.names = FALSE)
      proposed <- unlist(raw$scored_keys, use.names = FALSE)
      archived <- unlist(raw$archived_keys, use.names = FALSE)
      stopifnot(observed$adequacy == setequal(ids, strsplit(oracle_key, "|", fixed = TRUE)[[1L]]),
        observed$adequate_scored == as.integer(oracle_key %in% proposed),
        observed$adequate_archived == as.integer(oracle_key %in% archived),
        !observed$advance, !observed$false_advance, observed$assessment_available)
    }
    report$interface_controls <- grade_interface_controls()
  }
  emit(report)
} else stop("Unknown research worker mode.")
