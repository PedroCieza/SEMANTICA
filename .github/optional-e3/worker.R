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

caps <- list(forms = 81L, ants = 8L, iterations = 10L, proposals = 80L,
  search_esem_jobs = 0L, final_esem_jobs = 1L)
evaluator <- list(final_extraction = "ml", rotation = "promax", min_loading = .4, min_margin = .2)
emit <- function(value) jsonlite::write_json(value, file.path(out, "observation.json"),
  auto_unbox = TRUE, digits = NA, pretty = TRUE, null = "null")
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

# Reserve actual solver entries before entering a backend. Preserve individual entries even
# when a controller stops the process. Count ESEM entry wrappers separately from lavaan().
watch_solvers <- function() {
  tracker <- new.env(parent = emptyenv())
  tracker$counts <- c(pfa = 0L, esem = 0L)
  tracker$entries <- 0L
  options(semantica.optional_e3 = tracker)
  mark <- function(kind) {
    entry <- substitute(local({
      tracker <- getOption("semantica.optional_e3")
      tracker$entries <- tracker$entries + 1L
      i <- if (KIND == "factanal") "pfa" else "esem"
      tracker$counts[[i]] <- tracker$counts[[i]] + 1L
      cat(tracker$entries, KIND, file = "solver-entries.log", sep = "\t", append = TRUE)
      cat("\n", file = "solver-entries.log", append = TRUE)
      if (tracker$counts[[i]] > 2L) stop("Registered solver-entry budget exhausted.")
    }), list(KIND = kind))
    pkg <- if (kind == "factanal") "stats" else "lavaan"
    trace(kind, tracer = entry, where = asNamespace(pkg), print = FALSE)
  }
  mark("factanal")
  mark("lav_model_estimate")
  tracker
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
        tracker <- watch_solvers()
        result <- e3_rev2_select(pool$selection, "random", caps, 193000001L, out, evaluator, FALSE)
        expected <- benchmark_with_stream(benchmark_streams(1L, 193000001L)[[1L]],
          sample(result$audited_legal, 1L))
        stopifnot(identical(result$status, "completed"),
          identical(e3_key(result$provisional), expected), setequal(result$audited_legal, census$legal),
          all(tracker$counts <= 2L))
      }
      invalid <- pool$selection$task
      invalid$items$item_id[[2L]] <- invalid$items$item_id[[1L]]
      must_reject(independent_census(invalid))
    }
  }
  emit(list(fresh_process_identity = TRUE, mutations_rejected = TRUE, known_census = TRUE))
} else if (mode == "pool") {
  row <- read_row(args[[5L]])
  setwd(out)
  tracker <- watch_solvers()
  pool <- e3_rev2_make_pool(row)
  census <- independent_census(pool$selection$task)
  native <- bind_native(pool$selection, census)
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
  tracker <- watch_solvers()
  result <- tryCatch(e3_rev2_select(input$selection, method, caps, seed, out, evaluator, FALSE),
    semantica_error_preaco_infeasible = function(e) list(status = "native_infeasible",
      reason = conditionMessage(e)))
  stopifnot(all(tracker$counts <= 2L))
  result$solver_entries <- as.list(tracker$counts)
  if (result$status == "completed") {
    key <- e3_key(result$provisional)
    stopifnot(key %in% input$native$keys, !isTRUE(result$cap_breach),
      if (method == "aco") result$proposal_slots <= 80L else
        setequal(result$audited_legal, input$native$keys))
    if (method == "random") {
      keys <- result$audited_legal
      stopifnot(!anyDuplicated(keys), identical(key, benchmark_with_stream(
        benchmark_streams(1L, seed)[[1L]], sample(keys, 1L))))
    }
    if (method == "aco") {
      lines <- unlist(lapply(list.files("trace", "[.]jsonl$", full.names = TRUE), readLines,
        warn = FALSE), use.names = FALSE)
      result$proposal_events <- sum(vapply(lines, function(line)
        identical(jsonlite::fromJSON(line)$event, "proposal_scored"), logical(1)))
      stopifnot(result$proposal_events <= caps$proposals)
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
  records <- lapply(args[-seq_len(6L)], function(path) {
    result <- jsonlite::read_json(path, simplifyVector = TRUE)
    if (result$status != "completed") return(list(status = result$status,
      adequacy = if (result$status == "native_infeasible") FALSE else NA))
    key <- e3_key(result$provisional)
    stopifnot(key %in% names(flags))
    list(status = result$status, adequacy = flags[[key]],
      advance = length(result$recommended) > 0L,
      false_advance = length(result$recommended) > 0L && !flags[[key]],
    assessment_available = result$assessment_available, regret = result$observable_regret,
      adequate_scored = sum(flags[intersect(names(flags), result$scored_keys)]),
      adequate_archived = sum(flags[intersect(names(flags), result$archived_keys)]))
  })
  names(records) <- c("exact", "aco", "greedy", "random")
  emit(list(legal = length(flags), adequate = sum(flags), results = records))
} else stop("Unknown research worker mode.")
