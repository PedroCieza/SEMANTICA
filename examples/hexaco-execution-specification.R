# Shared, provider-free execution contracts for previews, children and resumes.
hexaco_thread_environment <- function() c(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1",
  MKL_NUM_THREADS = "1", VECLIB_MAXIMUM_THREADS = "1", NUMEXPR_NUM_THREADS = "1")

hexaco_execution_environment <- function() {
  value <- SEMANTICA:::.semantica_finalization_environment()
  packages <- c("SEMANTICA", "lavaan", "Matrix", "GPArotation", "dynamic", "httr2", "jsonlite",
    "parallelly", "callr", "processx", "pkgload", "reticulate")
  value$packages <- vapply(packages, function(package)
    as.character(utils::packageVersion(package)), character(1L))
  value$collation <- Sys.getlocale("LC_COLLATE")
  value$numeric_locale <- Sys.getlocale("LC_NUMERIC")
  value$rng_kind <- RNGkind()
  value$threads <- Sys.getenv(names(hexaco_thread_environment()), unset = "")
  value
}

hexaco_deployment_fingerprint <- function(value) {
  utf8 <- function(x) {
    if (is.character(x)) x <- enc2utf8(x)
    if (is.list(x)) x[] <- lapply(x, utf8)
    if (!is.null(names(x))) names(x) <- enc2utf8(names(x))
    x
  }
  # Version 2 omits the process-native encoding header; normalize character data
  # so a saved deployment manifest can be verified from another session/locale.
  SEMANTICA:::.semantica_bytes_md5(serialize(utf8(value), NULL, version = 2L))
}

hexaco_model_deployment <- function(models, artifacts = NULL, metadata = list(), confirmed = FALSE) {
  if (!is.logical(confirmed) || length(confirmed) != 1L || is.na(confirmed)) stop("confirmed must be TRUE/FALSE.")
  fields <- c("server", "server_version", "chat_quantization", "embedding_precision", "deployment_id")
  if (!is.list(metadata) || (length(metadata) && (is.null(names(metadata)) ||
      anyDuplicated(names(metadata)) || any(!names(metadata) %in% fields))) ||
      !all(vapply(metadata, function(x) is.character(x) && length(x) == 1L && !is.na(x), logical(1L))))
    stop("Supply only named, nonsecret deployment metadata: ", paste(fields, collapse = ", "))
  files <- data.frame(role = character(), path = character(), bytes = numeric(),
    modified = numeric(), md5 = character())
  if (!is.null(artifacts)) {
    if (!is.character(artifacts) || !setequal(names(artifacts), c("chat", "embedding")) ||
        length(artifacts) != 2L || anyNA(artifacts) || any(!file.exists(artifacts)))
      stop("Supply existing named chat and embedding artifact paths.")
    paths <- normalizePath(artifacts[c("chat", "embedding")], winslash = "/", mustWork = TRUE)
    info <- file.info(paths)
    if (any(info$isdir) || any(!is.finite(info$size)) || any(info$size <= 0)) stop("Model artifacts must be nonempty files.")
    files <- data.frame(role = c("chat", "embedding"), path = unname(paths), bytes = info$size,
      modified = as.numeric(info$mtime), md5 = unname(tools::md5sum(paths)))
  }
  if (confirmed && !nrow(files)) stop("Confirm the actual model artifact files, not aliases alone.")
  value <- list(schema = "hexaco-deployment-v1", models = models[c("chat_model", "embed_model")],
    identity_status = if (confirmed) "operator_confirmed_files" else if (nrow(files))
      "files_hashed_server_unverified" else "unverified_aliases",
    files = files, metadata = metadata, checksum_purpose = "accidental_drift_detection_not_server_attestation")
  value$fingerprint <- hexaco_deployment_fingerprint(value)
  value
}

hexaco_verify_deployment <- function(deployment, models, full = TRUE) {
  value <- deployment; value$fingerprint <- NULL
  if (!identical(deployment$schema, "hexaco-deployment-v1") ||
      !identical(deployment$models, models[c("chat_model", "embed_model")]) ||
      !identical(deployment$fingerprint, hexaco_deployment_fingerprint(value)))
    stop("Deployment manifest identity changed; use a new reviewed collection.")
  files <- deployment$files
  if (nrow(files)) {
    info <- file.info(files$path)
    if (anyNA(info$size) || !identical(unname(info$size), files$bytes) ||
        !identical(unname(as.numeric(info$mtime)), files$modified) ||
        (full && !identical(unname(tools::md5sum(files$path)), files$md5)))
      stop("Model artifacts changed; restore the deployment or use a new reviewed collection/cache namespace.")
  }
  invisible(TRUE)
}

hexaco_runner_specification <- function(plan, science, models, wall_seconds, cpu_cores,
    pipeline_configs = list(), deployment = NULL, require_model_identity = FALSE) {
  defs <- hexaco_runner_definitions()
  # Persist routing and credential-variable names, never literal credentials.
  if (!is.list(models) || is.null(names(models)) || anyNA(names(models)) ||
      anyDuplicated(names(models)) || any(!names(models) %in% names(defs$model_config)))
    stop("Use only the declared model configuration fields; supply credentials through environment variables.")
  missing <- defs$model_issues(models)
  if (length(missing)) stop("Fill model placeholders before preparing the specification: ", paste(missing, collapse = ", "))
  for (field in intersect(c("base_url", "embed_base_url"), names(models))) {
    url <- models[[field]]
    if (!is.null(url) && (!is.character(url) || length(url) != 1L || is.na(url) ||
        grepl("[?#]|^[A-Za-z][A-Za-z0-9+.-]*://[^/]*@", url)))
      stop("Use endpoint URLs without embedded credentials, query parameters or fragments.")
  }
  common <- hexaco_runner_configure(defs$study_arguments(science), pipeline_configs)
  common$quality$final_structure_repair_candidates_per_factor <- science$pool_per_factor
  if (!identical(common$quality$psychometric_guard_action, "report_only") ||
      isTRUE(common$quality$final_structure_repair) || !identical(common$quality$final_selection_mode, "scalar") ||
      !identical(common$esem$score_mode, science$esem_utility))
    stop("The main continuous-weight study requires its declared utility, report-only guards, scalar selection and no repair; use a separate sensitivity protocol.")
  common$resources <- SEMANTICA::semantica_resource_config(cpu_cores = as.integer(cpu_cores))
  environment <- SEMANTICA:::.semantica_preserve_caller_rng({
    RNGkind("L'Ecuyer-CMRG", "Inversion", "Rejection")
    hexaco_execution_environment()
  })
  environment$threads <- hexaco_thread_environment()
  if (is.null(deployment)) deployment <- hexaco_model_deployment(models)
  hexaco_verify_deployment(deployment, models, full = TRUE)
  sources <- c("DESCRIPTION", "NAMESPACE", sort(list.files("R", "\\.[Rr]$", full.names = TRUE)),
    "examples/hexaco-simulation-config.R", "examples/hexaco-simulation-runner.R",
    "examples/hexaco-execution-specification.R", "examples/hexaco-continuous-outcomes.R",
    "examples/hexaco-aco-weight-study.R", "examples/hexaco-continuous-study-check.R",
    "examples/semantica-benchmark-config.R")
  list(schema = "hexaco-execution-v2", plan = plan, master_seed = as.integer(min(plan$seed) - 1L),
    science = science, models = models, common = common,
    require_model_identity = require_model_identity,
    wall_seconds = wall_seconds, execution_locale = environment$locale, environment = environment,
    deployment = deployment, sources = tools::md5sum(sources),
    policy = "one fresh-pool call per planned unit; failures retained; no automatic reruns")
}
