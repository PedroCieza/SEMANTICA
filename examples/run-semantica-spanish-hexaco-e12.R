# Run from the project root. Sourcing this file performs no analysis.
.hx_script <- "examples/run-semantica-spanish-hexaco-e12.R"
.hx_read <- function(path, ...)
  utils::read.csv(path, check.names = FALSE, fileEncoding = "UTF-8-BOM", ...)
.hx_hash <- function(path) {
  if (!file.exists(path) || dir.exists(path)) stop("Missing input file: ", path)
  digest::digest(file = path, algo = "sha256")
}
.hx_write <- function(x, path) {
  if (file.exists(path)) stop("Refusing to overwrite ", path)
  tmp <- tempfile(tmpdir = dirname(path))
  on.exit(unlink(tmp))
  utils::write.csv(x, tmp, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  if (!file.rename(tmp, path)) stop("Cannot commit ", path)
}
.hx_snapshot <- function() {
  files <- c(.hx_script, "examples/test-semantica-domain-encoder.R", "DESCRIPTION", "NAMESPACE",
    sort(list.files("R", pattern = "[.]R$", full.names = TRUE)))
  list(files = vapply(files, .hx_hash, ""), R = R.version.string, platform = R.version$platform,
    BLAS = extSoftVersion()["BLAS"],
    fits = vapply(c("psych", "GPArotation"), function(pkg) as.character(utils::packageVersion(pkg)), ""))
}
.hx_save <- function(x, path)
  asNamespace("SEMANTICA")$.semantica_checkpoint_save(x, path)
.hx_saved <- function(run, name) SEMANTICA::semantica_read_checkpoint(file.path(run, name))
.hx_id <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x))
.hx_items <- function(run) .hx_read(file.path(run, "survey-items.csv"), stringsAsFactors = FALSE)
.hx_lock <- function(run) {
  lock <- file.path(normalizePath(run, winslash = "/", mustWork = TRUE), ".running")
  if (!dir.create(lock, showWarnings = FALSE)) stop("Study directory is missing or in use.")
  lock
}
.hx_unlock <- function(lock) {
  resolved <- normalizePath(lock, winslash = "/", mustWork = FALSE)
  if (identical(resolved, lock) && dir.exists(lock) &&
      !length(list.files(lock, all.files = TRUE, no.. = TRUE)))
    unlink(lock, recursive = TRUE)
}

prepare_spanish_hexaco_e12 <- function(run, version = c("romero", "belloch"),
    source = "semantica_runs/qualification-e12-sources-v1") {
  version <- match.arg(version)
  stem <- file.path(source, paste0("hexaco-", version))
  audit <- jsonlite::read_json("examples/semantica-e12-source-audit.json")$hexaco100_es$files
  converted <- c(romero = "9bf36ebb898e70415c4f6dbdc5d1d2a28fac884aceccbcae8f1375fe81cd9468",
    belloch = "324d06be61863be8d9da22fac209371306ddea2369e687e89fd8b85462890d9a")
  key_pdf <- file.path(source, "hexaco-scoring-100.pdf")
  fingerprints <- c(form = .hx_hash(paste0(stem, ".doc")),
    converted = .hx_hash(paste0(stem, ".docx")), key = .hx_hash(key_pdf))
  if (!identical(unname(fingerprints), c(audit[[paste0("hexaco-", version, ".doc")]],
      converted[[version]], audit[["hexaco-scoring-100.pdf"]])))
    stop("Official source or audited conversion differs.")
  # Read only the verified converted Word file. The numbered table is the item roster.
  con <- unz(paste0(stem, ".docx"), "word/document.xml", open = "rb")
  on.exit(close(con))
  rows <- xml2::xml_find_all(xml2::read_xml(readBin(con, "raw", n = 1000000L)),
    ".//*[local-name()='tr']")
  cells <- lapply(rows, function(row) vapply(xml2::xml_find_all(row, "./*[local-name()='tc']"),
    function(cell) paste(xml2::xml_text(xml2::xml_find_all(cell, ".//*[local-name()='t']")),
      collapse = ""), ""))
  if (length(cells) != 100L || !all(lengths(cells) == 3L)) stop("Unexpected Word form layout.")
  number <- as.integer(vapply(cells, `[`, "", 1L))
  key_file <- "semantica_runs/qualification-e12-source-audit-v1/hexaco100_es-columns.csv"
  key <- .hx_read(key_file, stringsAsFactors = FALSE)
  if (!identical(.hx_hash(key_file), "68e0a468ecd3f239486e44342b1116f7be2ca42c7c4484f96e305861a99906a7") ||
      !identical(number, 1:100) || !identical(key$item_number, number))
    stop("The audited HEXACO item numbering or key map differs.")
  items <- data.frame(item_id = key$column, item_number = number, domain = key$domain,
    facet = key$facet, key = key$wording_key, primary = key$six_domain_panel == "True",
    item_text = trimws(vapply(cells, `[`, "", 3L)), export_column = key$column)
  anchors <- data.frame(value = 1:5, label = if (version == "romero")
    c("completamente en desacuerdo", "en desacuerdo", "neutral (ni de acuerdo ni en desacuerdo)",
      "de acuerdo", "completamente de acuerdo") else
    c("Muy en desacuerdo", "En desacuerdo", "Neutral (ni de acuerdo ni en desacuerdo)",
      "De acuerdo", "Totalmente de acuerdo"))
  if (!dir.create(run, recursive = TRUE)) stop("Use a new study directory.")
  .hx_write(items, file.path(run, "survey-items.csv"))
  .hx_write(anchors, file.path(run, "survey-anchors.csv"))
  columns <- c("respondent_id", "survey_version", items$export_column)
  template <- as.data.frame(stats::setNames(rep(list(character()), length(columns)), columns))
  .hx_write(template, file.path(run, "response-export-template.csv"))
  form <- list(version = paste0("hexaco100-es-", version), fingerprints = fingerprints,
    items_sha256 = .hx_hash(file.path(run, "survey-items.csv")),
    anchors_sha256 = .hx_hash(file.path(run, "survey-anchors.csv")))
  .hx_save(form, file.path(run, "form.rds"))
  config <- list(population = NULL, precision_rationale = NULL, overlap_audit = NULL,
    maintainer = NULL, methodologist = NULL, survey_version = NULL,
    min_per_split = 565L, split_seed = 261128L, alpha_min = NULL,
    weak_gap = NULL, boundary_width = NULL, max_htmt = NULL,
    bootstrap_reps = 1000L, bootstrap_seed = 261129L, confidence = .95,
    primary = list(model = NULL, revision = NULL), alternate = NULL)
  jsonlite::write_json(config, file.path(run, "protocol-to-review.json"), pretty = TRUE,
    auto_unbox = TRUE, null = "null")
  invisible(form)
}

register_spanish_hexaco_e12 <- function(run, config, survey_items, survey_anchors) {
  lock <- .hx_lock(run)
  on.exit(.hx_unlock(lock))
  form <- .hx_saved(run, "form.rds")
  items <- .hx_items(run)
  if (!identical(.hx_hash(file.path(run, "survey-items.csv")), form$items_sha256) ||
      !identical(.hx_hash(file.path(run, "survey-anchors.csv")), form$anchors_sha256))
    stop("The prepared form has changed.")
  submitted <- .hx_read(survey_items, stringsAsFactors = FALSE)
  if (anyDuplicated(names(submitted)) ||
      !all(c("item_id", "item_text", "export_column") %in% names(submitted)) ||
      !identical(submitted$item_id, items$item_id) ||
      !identical(enc2utf8(submitted$item_text), enc2utf8(items$item_text)) ||
      anyNA(submitted$export_column) || any(!nzchar(submitted$export_column)) ||
      anyDuplicated(submitted$export_column) ||
      any(submitted$export_column %in% c("respondent_id", "survey_version")))
    stop("The fielded item manifest must retain exact wording and order and unique export columns.")
  if (!identical(.hx_read(survey_anchors, stringsAsFactors = FALSE),
      .hx_read(file.path(run, "survey-anchors.csv"), stringsAsFactors = FALSE)))
    stop("The fielded response anchors differ from the official form.")
  items$export_column <- submitted$export_column
  spec <- jsonlite::read_json(config)
  fields <- c("population", "precision_rationale", "overlap_audit", "maintainer",
    "methodologist", "survey_version")
  if (!all(vapply(fields, function(n) .hx_id(spec[[n]]), logical(1))))
    stop("Complete the population, precision, overlap, survey version and approval fields.")
  for (name in c("primary", if (!is.null(spec$alternate)) "alternate")) {
    if (!.hx_id(spec[[name]]$model) || !.hx_id(spec[[name]]$revision))
      stop("Register each encoder and its exact artifact revision.")
  }
  if (!is.null(spec$alternate) && identical(spec$primary$model, spec$alternate$model))
    stop("The alternate encoder must be independently identified.")
  number <- function(name, min, max, integer = FALSE) {
    x <- spec[[name]]
    if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < min || x > max ||
        (integer && x != floor(x))) stop("Invalid registered ", name)
    x
  }
  for (name in c("split_seed", "bootstrap_seed")) number(name, 1, .Machine$integer.max, TRUE)
  number("min_per_split", 20, .Machine$integer.max, TRUE)
  number("bootstrap_reps", 200, 10000, TRUE)
  number("confidence", .8, .999)
  alpha <- number("alpha_min", .01, .99)
  number("weak_gap", .001, alpha)
  number("boundary_width", .001, .25)
  number("max_htmt", .01, 1)
  .hx_save(list(spec = spec, form = form, items = items, snapshot = .hx_snapshot(),
    fielded_item_manifest_sha256 = .hx_hash(survey_items),
    fielded_anchor_manifest_sha256 = .hx_hash(survey_anchors), config_sha256 = .hx_hash(config)),
    file.path(run, "protocol.rds"))
}

.hx_protocol <- function(run) {
  p <- .hx_saved(run, "protocol.rds")
  if (!identical(p$snapshot, .hx_snapshot())) stop("Registered source or fitting environment changed.")
  p
}
.hx_with_seed <- function(seed, code) {
  asNamespace("SEMANTICA")$.semantica_preserve_caller_rng({
    set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
    force(code)
  })
}

split_spanish_hexaco_e12 <- function(run, response_export, sealed_holdout) {
  lock <- .hx_lock(run)
  on.exit(.hx_unlock(lock))
  p <- .hx_protocol(run)
  allocation <- file.path(run, "allocation.rds")
  development <- file.path(run, "development.csv")
  if (any(file.exists(c(allocation, development, sealed_holdout))))
    stop("Allocation outputs already exist. Keep them intact.")
  holdout_dir <- normalizePath(dirname(sealed_holdout), winslash = "/", mustWork = TRUE)
  study_dir <- normalizePath(run, winslash = "/", mustWork = TRUE)
  if (startsWith(paste0(tolower(holdout_dir), "/"), paste0(tolower(study_dir), "/")))
    stop("Place the sealed holdout outside the study directory.")
  required <- c("respondent_id", "survey_version", p$items$export_column)
  header <- names(.hx_read(response_export, nrows = 0L))
  if (anyDuplicated(header) || !all(required %in% header))
    stop("The survey export is missing registered metadata or item columns.")
  raw <- .hx_read(response_export, colClasses = ifelse(header %in% required, "character", "NULL"))
  if (!nrow(raw) || anyNA(raw$respondent_id) || any(!nzchar(trimws(raw$respondent_id))) ||
      any(raw$respondent_id != trimws(raw$respondent_id)) || anyDuplicated(raw$respondent_id) ||
      anyNA(raw$survey_version) || !all(raw$survey_version == p$spec$survey_version))
    stop("Require unique pseudonymous respondent IDs and one registered survey version.")
  x <- raw[p$items$export_column]
  names(x) <- p$items$item_id
  if (any(!is.na(as.matrix(x)) & !as.matrix(x) %in% as.character(1:5)))
    stop("Use raw integer response codes 1–5. Empty or NA denotes missing.")
  kept <- which(stats::complete.cases(x[p$items$item_id[p$items$primary]]))
  kept <- kept[order(raw$respondent_id[kept], method = "radix")]
  n <- length(kept)
  if (n %/% 2L < p$spec$min_per_split) stop("Too few complete records for both registered splits.")
  train <- .hx_with_seed(p$spec$split_seed, sort(sample.int(n, n %/% 2L)))
  hold <- setdiff(seq_len(n), train)
  out <- cbind(raw["respondent_id"], x)[kept, , drop = FALSE]
  written <- character()
  on.exit(if (!file.exists(allocation)) file.remove(written), add = TRUE)
  .hx_write(out[hold, , drop = FALSE], sealed_holdout)
  written <- c(written, sealed_holdout)
  .hx_write(out[train, , drop = FALSE], development)
  written <- c(written, development)
  .hx_save(list(protocol = .hx_hash(file.path(run, "protocol.rds")),
    development = .hx_hash(development), holdout = .hx_hash(sealed_holdout),
    n_total = nrow(raw), n_excluded_missing_primary_items = nrow(raw) - n,
    n_development = length(train), n_holdout = length(hold)), allocation)
}

.hx_read_split <- function(path, items) {
  x <- .hx_read(path, colClasses = c(respondent_id = "character"))
  selected <- items[items$primary, ]
  y <- as.matrix(x[selected$item_id])
  stopifnot(is.numeric(y), all(y %in% 1:5), !anyNA(x$respondent_id), !anyDuplicated(x$respondent_id))
  reverse <- selected$key == -1L
  y[, reverse] <- 6 - y[, reverse, drop = FALSE]
  list(id = x$respondent_id, y = y)
}
.hx_pairs <- c(H = "E", E = "X", X = "A", A = "C", C = "O", O = "H")
.hx_metrics <- function(matrix, assignment) {
  ids <- names(assignment)
  if (!all(is.finite(matrix[ids, ids, drop = FALSE])))
    return(list(alpha = stats::setNames(rep(NA_real_, length(unique(assignment))), unique(assignment)),
      min_alpha = NA_real_, htmt = NA_real_, min_item_contrast = NA_real_))
  asNamespace("SEMANTICA")$.semantica_response_metrics(matrix, assignment)
}
.hx_roles <- c("strong", "weak", "near_boundary", "wrong_blueprint")

.hx_development <- function(matrix, items, spec) {
  items <- items[items$primary, ]
  item_key <- stats::setNames(items$key, items$item_id)
  combinations <- lapply(split(items, items$domain), function(domain) {
    grid <- expand.grid(split(domain$item_id, domain$facet), KEEP.OUT.ATTRS = FALSE)
    lapply(seq_len(nrow(grid)), function(i) as.character(unlist(grid[i, ], use.names = FALSE)))
  })
  alpha <- lapply(combinations, function(forms)
    vapply(forms, function(ids) .hx_metrics(matrix, stats::setNames(rep("A", 4L), ids))$min_alpha, 0))
  lapply(names(.hx_pairs), function(target) {
    anchor <- .hx_pairs[[target]]
    if (!any(is.finite(alpha[[anchor]]))) return(stats::setNames(vector("list", 4L), .hx_roles))
    anchor_items <- combinations[[anchor]][[which.max(alpha[[anchor]])]]
    sets <- lapply(combinations[[target]], function(ids) stats::setNames(
      rep(c(target, anchor), each = 4L), c(ids, anchor_items)))
    metrics <- lapply(sets, function(x) .hx_metrics(matrix, x))
    focal <- alpha[[target]]
    structure <- vapply(metrics, function(x) isTRUE(x$htmt < spec$max_htmt && x$min_item_contrast > 0), TRUE)
    support <- structure & vapply(metrics, function(x) isTRUE(x$min_alpha >= spec$alpha_min), TRUE)
    if (!any(support)) return(stats::setNames(vector("list", 4L), .hx_roles))
    strong <- sets[[which.max(replace(focal, !support, -Inf))]]
    mismatch <- vapply(sets, function(x) sum(item_key[names(x)] != item_key[names(strong)]), 0L)
    pick <- function(ok, preference) {
      idx <- which(ok)
      if (!length(idx)) return(NULL)
      sets[[idx[order(mismatch[idx], preference[idx], idx)[1L]]]]
    }
    weak <- pick(structure & focal <= spec$alpha_min - spec$weak_gap, focal)
    delta <- abs(focal - spec$alpha_min)
    near <- pick(structure & delta <= spec$boundary_width &
      !vapply(sets, function(x) identical(x, strong) || identical(x, weak), TRUE), delta)
    swap <- which(outer(item_key[names(strong)[1:4]], item_key[names(strong)[5:8]], "=="),
      arr.ind = TRUE)
    indices <- if (nrow(swap)) c(swap[1L, 1L], 4L + swap[1L, 2L]) else c(1L, 5L)
    wrong <- strong
    wrong[indices] <- rev(wrong[indices])
    if (!isTRUE(.hx_metrics(matrix, wrong)$min_item_contrast < 0)) wrong <- NULL
    list(strong = strong, weak = weak, near_boundary = near, wrong_blueprint = wrong)
  })
}

develop_spanish_hexaco_e12 <- function(run) {
  lock <- .hx_lock(run)
  on.exit(.hx_unlock(lock))
  p <- .hx_protocol(run)
  a <- .hx_saved(run, "allocation.rds")
  path <- file.path(run, "development.csv")
  if (!identical(a$protocol, .hx_hash(file.path(run, "protocol.rds"))) ||
      !identical(a$development, .hx_hash(path))) stop("Frozen development allocation changed.")
  y <- .hx_read_split(path, p$items)$y
  controls <- stats::setNames(.hx_development(suppressWarnings(stats::cor(y)), p$items, p$spec),
    names(.hx_pairs))
  checked <- lapply(controls, function(block) !vapply(block, is.null, TRUE))
  status <- if (all(unlist(checked))) "controls_frozen" else "hold_insufficient_development_controls"
  .hx_save(list(status = status, allocation = .hx_hash(file.path(run, "allocation.rds")),
    controls = controls, coverage = checked), file.path(run, "controls.rds"))
  inventory <- data.frame(target = names(checked), anchor = unname(.hx_pairs),
    do.call(rbind, checked), row.names = NULL)
  .hx_write(inventory, file.path(run, "control-inventory.csv"))
  print(inventory, row.names = FALSE)
  message(status)
}

encode_spanish_hexaco_e12 <- function(run, role = c("primary", "alternate"), python = NULL) {
  lock <- .hx_lock(run)
  on.exit(.hx_unlock(lock))
  role <- match.arg(role)
  p <- .hx_protocol(run)
  model <- p$spec[[role]]
  if (is.null(model)) stop("Encoder role is not registered.")
  if (is.null(python)) python <- Sys.getenv("RETICULATE_PYTHON")
  if (!.hx_id(python) || !file.exists(python) || dir.exists(python))
    stop("Supply a local Python executable with the encoder dependencies and artifact cached.")
  output <- file.path(run, paste0(role, "-view.rds"))
  if (file.exists(output)) stop("The encoder view is already frozen.")
  withr::local_envvar(c(HF_HUB_OFFLINE = "1", TRANSFORMERS_OFFLINE = "1", UV_OFFLINE = "1"))
  helper <- new.env()
  sys.source("examples/test-semantica-domain-encoder.R", envir = helper)
  items <- p$items[p$items$primary, ]
  vectors <- helper$.domain_encoder_vectors(items$item_text, model$model, model$revision,
    download = FALSE, python = python)
  rownames(vectors) <- items$item_id
  .hx_save(SEMANTICA::semantica_embedding_view(vectors, stats::setNames(items$item_text, items$item_id),
    model$model, model$revision), output)
}

predict_spanish_hexaco_e12 <- function(run) {
  lock <- .hx_lock(run)
  on.exit(.hx_unlock(lock))
  p <- .hx_protocol(run)
  path <- file.path(run, "predictions.rds")
  if (file.exists(path)) stop("The predictions are already frozen.")
  a <- .hx_saved(run, "allocation.rds")
  c <- .hx_saved(run, "controls.rds")
  if (!identical(a$protocol, .hx_hash(file.path(run, "protocol.rds"))) ||
      !identical(c$allocation, .hx_hash(file.path(run, "allocation.rds"))) ||
      c$status != "controls_frozen") stop("No complete frozen development control panel.")
  ns <- asNamespace("SEMANTICA")
  items <- p$items[p$items$primary, ]
  roles <- c("primary", if (!is.null(p$spec$alternate)) "alternate")
  files <- file.path(run, paste0(roles, "-view.rds"))
  views <- stats::setNames(lapply(roles, function(role) {
    v <- .hx_saved(run, paste0(role, "-view.rds"))
    if (!inherits(v, "semantica_embedding_view") ||
        !identical(v$id, ns$.semantica_object_md5(unclass(v)[names(v) != "id"])) ||
        !identical(v$model, p$spec[[role]]$model) ||
        !identical(v$revision, p$spec[[role]]$revision) ||
        !identical(enc2utf8(unname(v$item_texts[items$item_id])), enc2utf8(items$item_text)) ||
        !identical(rownames(v$matrix), items$item_id) || !identical(colnames(v$matrix), items$item_id))
      stop("Embedding identity, item order or wording differs from the registration.")
    v$matrix
  }), roles)
  score <- function(x) {
    ids <- names(x)
    geometry <- lapply(views, function(m) m[ids, ids])
    fits <- lapply(geometry, function(m) ns$compute_pfa_diagnostics(m, x, unique(x),
      extraction = "ml", rotation = "promax", min_loading = .40, min_margin = .20))
    grades <- vapply(fits, SEMANTICA::semantica_pfa_gate, "")
    same_view <- length(geometry) == 2L && identical(ns$.semantica_structure_geometry_id(geometry[[1L]]),
      ns$.semantica_structure_geometry_id(geometry[[2L]]))
    decision <- if (length(grades) == 1L) grades[[1L]] else
      ns$.semantica_corroboration_status(grades[[1L]], if (!same_view) grades[[2L]])
    list(advance = decision %in% c("advance", "supported_by_both"), decision = decision,
      views = grades, rank_score = if (isTRUE(fits$primary$available) &&
        is.finite(fits$primary$score)) fits$primary$score else NA_real_, diagnostics = fits)
  }
  predictions <- lapply(c$controls, function(block) lapply(block, score))
  .hx_save(list(controls = .hx_hash(file.path(run, "controls.rds")),
    view_hashes = vapply(files, .hx_hash, ""), predictions = predictions,
    aco_searches = 0L, esem_jobs = 0L), path)
}

.hx_reference <- function(y, assignment, target, role, spec, resamples) {
  x <- y[, names(assignment), drop = FALSE]
  metrics <- function(data) {
    m <- .hx_metrics(suppressWarnings(stats::cor(data)), assignment)
    c(focal_alpha = unname(m$alpha[target]), anchor_alpha = unname(m$alpha[setdiff(names(m$alpha), target)]),
      htmt = m$htmt, contrast = m$min_item_contrast)
  }
  point <- metrics(x)
  draws <- vapply(resamples, function(i) metrics(x[i, , drop = FALSE]), point)
  tail <- (1 - spec$confidence) / 2
  intervals <- t(apply(draws, 1L, function(v) {
    v <- v[is.finite(v)]
    if (length(v) < ceiling(.95 * length(resamples))) return(c(NA_real_, NA_real_))
    stats::quantile(v, c(tail, 1-tail), names = FALSE)
  }))
  colnames(intervals) <- c("lower", "upper")
  lower <- intervals[, "lower"]
  upper <- intervals[, "upper"]
  valid <- all(is.finite(point)) && all(is.finite(intervals))
  grouped <- valid && lower["contrast"] > 0 && upper["htmt"] < spec$max_htmt
  adequate <- grouped && all(lower[c("focal_alpha", "anchor_alpha")] >= spec$alpha_min)
  weak <- grouped && lower["anchor_alpha"] >= spec$alpha_min &&
    upper["focal_alpha"] < spec$alpha_min - spec$weak_gap
  boundary <- grouped && lower["anchor_alpha"] >= spec$alpha_min &&
    lower["focal_alpha"] <= spec$alpha_min && upper["focal_alpha"] >= spec$alpha_min
  wrong <- valid && upper["contrast"] < 0
  confirmed <- switch(role, strong = adequate, weak = weak, near_boundary = boundary,
    wrong_blueprint = wrong)
  list(status = if (!valid) "unavailable" else if (confirmed) "confirmed" else "expected_role_not_confirmed",
    point = point, intervals = intervals)
}

grade_spanish_hexaco_e12 <- function(run, sealed_holdout) {
  lock <- .hx_lock(run)
  on.exit(.hx_unlock(lock))
  if (!file.exists(file.path(run, "predictions.rds")))
    stop("Freeze SEMANTICA predictions before providing the holdout.")
  p <- .hx_protocol(run)
  a <- .hx_saved(run, "allocation.rds")
  c <- .hx_saved(run, "controls.rds")
  f <- .hx_saved(run, "predictions.rds")
  result_path <- file.path(run, "result.rds")
  if (!identical(a$protocol, .hx_hash(file.path(run, "protocol.rds"))) ||
      !identical(c$allocation, .hx_hash(file.path(run, "allocation.rds"))) ||
      !identical(f$controls, .hx_hash(file.path(run, "controls.rds"))) ||
      !identical(a$development, .hx_hash(file.path(run, "development.csv"))) ||
      !identical(a$holdout, .hx_hash(sealed_holdout))) stop("Frozen study or holdout hashes differ.")
  if (file.exists(result_path)) {
    result <- SEMANTICA::semantica_read_checkpoint(result_path)
    if (!identical(result$prediction_hash, .hx_hash(file.path(run, "predictions.rds"))))
      stop("Saved results were graded against different predictions.")
    .hx_write_results(result, run)
    message(result$status)
    return(invisible(result))
  }
  hold <- .hx_read_split(sealed_holdout, p$items)
  development_ids <- .hx_read(file.path(run, "development.csv"),
    colClasses = c(respondent_id = "character"))$respondent_id
  if (length(intersect(development_ids, hold$id)) || nrow(hold$y) != a$n_holdout)
    stop("Holdout membership overlaps development or differs from the frozen split.")
  resamples <- .hx_with_seed(p$spec$bootstrap_seed, replicate(p$spec$bootstrap_reps,
    sample.int(nrow(hold$y), replace = TRUE), simplify = FALSE))
  references <- lapply(names(c$controls), function(target) {
    block <- c$controls[[target]]
    stats::setNames(lapply(names(block), function(role)
      .hx_reference(hold$y, block[[role]], target, role, p$spec, resamples)), names(block))
  })
  names(references) <- names(c$controls)
  rows <- do.call(rbind, lapply(names(references), function(target)
    do.call(rbind, lapply(.hx_roles, function(role) {
      ref <- references[[target]][[role]]
      pred <- f$predictions[[target]][[role]]
      values <- c(ref$point, stats::setNames(ref$intervals[, 1L], paste0(names(ref$point), "_lower")),
        stats::setNames(ref$intervals[, 2L], paste0(names(ref$point), "_upper")))
      data.frame(target = target, anchor = .hx_pairs[[target]], role = role,
        items = paste(names(c$controls[[target]][[role]]), collapse = "|"),
        assignments = paste(unname(c$controls[[target]][[role]]), collapse = "|"),
        response_status = ref$status, proxy = pred$decision, advanced = pred$advance,
        rank_score = pred$rank_score, as.list(values))
    }))))
  strong <- rows[rows$role == "strong", ]
  weak <- rows[rows$role == "weak", ]
  required <- rows$role %in% c("strong", "weak", "wrong_blueprint")
  ranked <- sum(strong$rank_score > weak$rank_score, na.rm = TRUE)
  false <- sum(rows$advanced & rows$role %in% c("weak", "wrong_blueprint") &
    rows$response_status == "confirmed")
  status <- if (!all(rows$response_status[required] == "confirmed")) "hold_reference_coverage" else
    if (ranked >= 5L && sum(strong$advanced) >= 5L && false == 0L) "spanish_hexaco_panel_pass" else
      "hold_proxy_screen_failed"
  result <- list(status = status, prediction_hash = .hx_hash(file.path(run, "predictions.rds")),
    n_holdout = nrow(hold$y), ranked = ranked,
    strong_advanced = sum(strong$advanced), false_advances = false, results = rows,
    references = references, extensive_monte_carlo = "HOLD")
  .hx_save(result, result_path)
  .hx_write_results(result, run)
  message(status)
  invisible(result)
}

.hx_write_results <- function(result, run) {
  forms <- file.path(run, "qualification-results.csv")
  decision <- file.path(run, "decision.csv")
  if (!file.exists(forms)) .hx_write(result$results, forms)
  if (!file.exists(decision)) .hx_write(as.data.frame(result[c("status", "n_holdout", "ranked",
    "strong_advanced", "false_advances", "extensive_monte_carlo")]), decision)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  routes <- c(prepare = "prepare", register = "register", split = "split", develop = "develop",
    encode = "encode", predict = "predict", grade = "grade")
  if (!length(args) || !args[1L] %in% names(routes)) {
    cat(paste(
      "prepare RUN [romero|belloch]",
      "register RUN CONFIG.json FIELDED_ITEMS.csv FIELDED_ANCHORS.csv",
      "split RUN RAW_RESPONSES.csv SEALED_HOLDOUT.csv",
      "develop RUN",
      "encode RUN [primary|alternate] [PYTHON_EXE]",
      "predict RUN",
      "grade RUN SEALED_HOLDOUT.csv", sep = "\n"), "\n")
    quit(status = if (length(args)) 2L else 0L)
  }
  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  do.call(get(paste0(routes[[args[1L]]], "_spanish_hexaco_e12")), as.list(args[-1L]))
}
