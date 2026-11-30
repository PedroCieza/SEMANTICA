# Run from the project root. Freeze, encode the independent reference, then score.
if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]])
  Sys.setlocale("LC_CTYPE", ".UTF-8")
source("examples/run-semantica-hexaco-encoder-followup.R", local = TRUE, encoding = "UTF-8")

.white_original <- "semantica_runs/spanish-hexaco-public-encoder-followup-v1"
.white_reference <- "examples/calibration/spanish-bfi2-items.csv"
.white_bfi_archive <- "simulation_results/spanish_bfi2_calibration_v1"
.white_runner <- "examples/run-semantica-hexaco-whitening.R"

freeze_hexaco_whitening <- function(run) {
  prior <- .hx_saved(.white_original, "frozen.rds")
  old <- prior$registration
  previous <- .hx_saved(.white_original, "results.rds")
  model_names <- names(old$models)
  vector_files <- file.path(.white_original, paste0(model_names, "-embedding.rds"))
  prior_files <- file.path(.white_original, c("registration.json", "frozen.rds", "controls.csv",
    "wire-plan.json", "results.rds", "summary.csv", "forms.csv", "geometry.csv"))
  stopifnot(identical(old$plan_sha256, .hx_hash(file.path(.white_original, "wire-plan.json"))),
    identical(old$controls_sha256, .hx_hash(file.path(.white_original, "controls.csv"))),
    identical(previous$input_sha256, setNames(vapply(vector_files, .hx_hash, ""), model_names)))
  archived_items <- file.path(.white_bfi_archive, "items.csv")
  archive_pdf <- file.path(.white_bfi_archive, "reference/spanish-bfi2-form.pdf")
  stopifnot(identical(.hx_hash(archive_pdf),
    "7f7037e3af7a270c853de1d5412f60fa4553c359348671193fcd55ae31555730"))
  bfi <- .hx_read(.white_reference)
  archival <- .hx_read(archived_items)
  fields <- c("item_id", "item_number", "stem", "fragment")
  stopifnot(identical(bfi[fields], archival[fields]), identical(bfi$item_number, 1:60))
  text <- paste(trimws(bfi$stem), trimws(bfi$fragment))
  canonical <- function(x) tolower(gsub("[[:space:][:punct:]]+", "", enc2utf8(x)))
  stopifnot(!anyDuplicated(canonical(text)),
    !any(canonical(c(text, bfi$fragment)) %in% canonical(prior$plan$bge)))
  ref <- data.frame(item_id = bfi$item_id, bge = text,
    qwen = paste0("Instruct: ", old$qwen_instruction, "\nQuery: ", text))
  if (!dir.create(run, recursive = TRUE)) stop("Use a new whitening replay directory.")
  wire <- file.path(run, "reference-wire-plan.json")
  jsonlite::write_json(ref, wire, pretty = TRUE, dataframe = "rows", auto_unbox = TRUE)
  files <- unique(c(.white_runner, "examples/run-semantica-hexaco-encoder-followup.R",
    "examples/run-semantica-hexaco-public-fixed-text.R", names(.hx_snapshot()$files),
    prior_files, vector_files, .white_reference, archived_items, archive_pdf))
  s <- list(scope = "Development replay on frozen Spanish HEXACO encoder panel",
    experiment = "Frozen reference centering and full-rank spectral shrinkage versus raw cosine",
    reference = list(id = "bfi2-gallardo-pujol-spanish-60-stem-and-fragment-v1", n = nrow(ref),
      source = "https://www.colby.edu/wp-content/uploads/2022/07/bfi2-form-spanish.pdf",
      inputs = "Join archived Spanish stem and item fragment with a space; use wording only.",
      overlap = "Distinct instrument; no normalized exact target wording matches."),
    arms = list(raw = "No reference transform", reference_center = 1, ridge_whitening = 2),
    condition_rule = "Ridge equals one third of the leading reference covariance eigenvalue; linear condition number at most 2.",
    controls = old[c("extraction", "rotation", "min_loading", "min_margin",
      "positive_min_per_translation", "wrong_advance_max_per_translation")],
    preservation = "Bidirectional retrieval of the same official item across translations, among all 24 items.",
    responses_opened = FALSE, aco_searches = 0L, esem_jobs = 0L, monte_carlo = "HOLD",
    reference_wire_sha256 = .hx_hash(wire), inputs = vapply(files, .hx_hash, ""))
  jsonlite::write_json(s, file.path(run, "registration.json"), pretty = TRUE, auto_unbox = TRUE)
  .hx_save(list(registration = s, target = prior, reference_wire = ref), file.path(run, "frozen.rds"))
  cat("Frozen", nrow(ref), "reference items, both encoder configurations, and the original controls.\n")
}

.white_verify <- function(run) {
  p <- .hx_saved(run, "frozen.rds")
  s <- p$registration
  stopifnot(identical(s$inputs, vapply(names(s$inputs), .hx_hash, "")),
    identical(s$reference_wire_sha256, .hx_hash(file.path(run, "reference-wire-plan.json"))))
  p
}

embed_hexaco_whitening_reference <- function(run, base) {
  stopifnot(grepl("^http://127[.]0[.]0[.]1:[0-9]+$", base))
  p <- .white_verify(run)
  old <- p$target$registration
  stopifnot(identical(old$models, .followup_assets()),
    identical(.followup_http(base, "version")$version, old$ollama_version))
  tags <- .followup_http(base, "tags")$models
  for (name in names(old$models)) {
    model <- old$models[[name]]
    path <- file.path(run, paste0(name, "-reference.rds"))
    if (file.exists(path)) {
      saved <- .hx_saved(run, basename(path))
      stopifnot(identical(saved$wire_sha256, p$registration$reference_wire_sha256),
        identical(saved$model_digest, model$manifest_sha256))
      next
    }
    matched <- Filter(function(x) identical(x$name, model$tag), tags)
    stopifnot(length(matched) == 1L, identical(matched[[1L]]$digest, model$manifest_sha256))
    rows <- seq_len(nrow(p$reference_wire))
    batches <- split(rows, (rows - 1L) %/% old$batch_size)
    results <- lapply(batches, function(i) {
      response <- .followup_http(base, "embed", list(model = model$tag, input = p$reference_wire[[name]][i],
        options = old$options, truncate = old$truncate, keep_alive = "2m"), timeout = 120)
      stopifnot(identical(response$model, model$tag), length(response$embeddings) == length(i),
        all(lengths(response$embeddings) == old$dimensions[[name]]))
      list(vectors = do.call(rbind, lapply(response$embeddings, unlist, use.names = FALSE)),
        metadata = response[setdiff(names(response), "embeddings")])
    })
    v <- do.call(rbind, lapply(results, `[[`, "vectors"))
    stopifnot(all(is.finite(v)), all(rowSums(v^2) > 0))
    .hx_save(list(vectors = v, model_digest = model$manifest_sha256,
      wire_sha256 = p$registration$reference_wire_sha256,
      requests = lapply(results, `[[`, "metadata")), path)
    cat("Embedded", nrow(v), "reference items with", model$tag, "\n")
  }
}

score_hexaco_whitening <- function(run) {
  p <- .white_verify(run)
  old <- p$target$registration
  s <- p$registration
  ns <- asNamespace("SEMANTICA")
  versions <- unique(p$target$plan$translation)
  names_models <- names(old$models)
  files <- file.path(run, c("geometry.csv", "forms.csv", "summary.csv", "preservation.csv", "results.rds"))
  stopifnot(!any(file.exists(files)))
  arm_names <- names(s$arms)
  fits <- views <- setNames(vector("list", length(names_models)), names_models)
  for (name in names_models) {
    model <- old$models[[name]]
    ref <- .hx_saved(run, paste0(name, "-reference.rds"))
    target <- .hx_saved(.white_original, paste0(name, "-embedding.rds"))
    stopifnot(identical(ref$model_digest, model$manifest_sha256),
      identical(ref$wire_sha256, s$reference_wire_sha256),
      identical(target$model_digest, model$manifest_sha256), identical(target$plan_sha256, old$plan_sha256))
    config <- c(old[c("ollama_version", "options", "truncate")], list(model = model$manifest_sha256,
      dimension = old$dimensions[[name]], instruction = if (name == "qwen") old$qwen_instruction else "verbatim"))
    import <- function(matrix, items) {
      SEMANTICA::semantica_import_embeddings(matrix, items, embedding_ids = items$item_id,
        normalize = TRUE, provider = "ollama", model = model$tag, model_version = model$manifest_sha256,
        instruction = config$instruction, provenance = list(encoder_config_id = digest::digest(config, algo = "sha256")))
    }
    reference <- import(ref$vectors, p$reference_wire["item_id"])
    fits[[name]] <- lapply(s$arms[arm_names[-1L]], function(limit) {
      SEMANTICA::semantica_fit_embedding_whitening(reference, s$reference$id, max_condition = limit)
    })
    views[[name]] <- setNames(lapply(versions, function(version) {
      i <- which(p$target$plan$translation == version)
      ids <- p$target$plan$item_id[i]
      controls <- p$target$controls[match(ids, p$target$controls$item_id), ]
      items <- data.frame(item_id = ids, factor = controls$intended_domain)
      raw <- import(target$vectors[i, , drop = FALSE], items)
      c(list(raw = raw), lapply(fits[[name]], function(fit) SEMANTICA::semantica_apply_embedding_whitening(raw, fit)))
    }), versions)
  }
  scalar <- function(x) if (length(x) == 1L && is.finite(x)) x else NA_real_
  measure <- function(cosine, x) {
    assignment <- setNames(x$assigned_domain, x$item_id)
    fit <- suppressWarnings(ns$compute_pfa_diagnostics(cosine, assignment, unique(assignment),
      extraction = old$extraction, rotation = old$rotation, min_loading = old$min_loading, min_margin = old$min_margin))
    ari <- scalar(fit$partition_agreement_ari)
    key_ari <- if (isTRUE(fit$available)) scalar(ns$.semantica_adjusted_rand_index(
      as.character(x$wording_key[match(fit$item_diagnostics$item, x$item_id)]),
      fit$item_diagnostics$dominant_pfa_component)$value) else NA_real_
    data.frame(ari = ari, exact = abs(ari - 1) < 1e-12, key_ari = key_ari,
      strict_decision = SEMANTICA::semantica_pfa_gate(fit), effective_extraction = fit$extraction,
      min_loading = scalar(fit$min_primary_loading),
      min_margin = if (length(fit$item_diagnostics$loading_margin)) min(fit$item_diagnostics$loading_margin) else NA_real_)
  }
  conditions <- expand.grid(encoder = names_models, translation = versions, arm = arm_names, stringsAsFactors = FALSE)
  controls <- split(p$target$controls, list(p$target$controls$block, p$target$controls$role), drop = TRUE)
  records <- lapply(seq_len(nrow(conditions)), function(i) {
    k <- conditions[i, ]
    view <- views[[k$encoder]][[k$translation]][[k$arm]]
    cosine <- SEMANTICA::semantica_wrap(view, compute_cosine_sensitivity = FALSE, verbose = FALSE)$cosine_sim_matrix
    forms <- geometry <- list()
    for (j in seq_along(controls)) {
      x <- controls[[j]]
      m <- cosine[x$item_id, x$item_id]
      key <- cbind(k, block = x$block[1L], role = x$role[1L])
      forms[[j]] <- cbind(key, measure(m, x))
      if (x$role[1L] == "correct_blueprint") {
        geometry[[j]] <- cbind(key, .followup_geometry(m, x$intended_domain, x$wording_key))
      }
    }
    f <- do.call(rbind, forms)
    g <- do.call(rbind, geometry)
    pos <- subset(f, role == "correct_blueprint")
    neg <- subset(f, role == "wrong_blueprint")
    stopifnot(nrow(pos) == 6L, nrow(neg) == 6L, nrow(g) == 6L)
    exact <- sum(pos$exact %in% TRUE)
    wrong <- sum(neg$strict_decision == "advance")
    summary <- cbind(k, data.frame(mean_cosine = mean(cosine[upper.tri(cosine)]),
      mean_domain_gap = mean(g$domain_gap), mean_key_gap = mean(g$key_gap),
      domain_unique_best = sum(g$domain_rank == 1L & g$domain_top_ties == 1L),
      key_beats_domain = sum(g$key_beats_domain), mean_ari = mean(pos$ari, na.rm = TRUE), exact_correct = exact,
      mean_min_margin = mean(pos$min_margin, na.rm = TRUE), correct_advances = sum(pos$strict_decision == "advance"),
      wrong_advances = wrong, unavailable = sum(f$strict_decision == "unavailable"),
      passes_e1_screen = exact >= old$positive_min_per_translation &&
        wrong <= old$wrong_advance_max_per_translation && all(neg$strict_decision != "unavailable")))
    list(forms = f, geometry = g, summary = summary)
  })
  forms <- do.call(rbind, lapply(records, `[[`, "forms"))
  geometry <- do.call(rbind, lapply(records, `[[`, "geometry"))
  summary <- do.call(rbind, lapply(records, `[[`, "summary"))
  previous <- .hx_saved(.white_original, "results.rds")
  verify_raw <- function(current, archived) {
    id <- c("encoder", "translation", "block", "role")
    raw <- subset(current, arm == "raw", select = -arm)
    fields <- intersect(names(raw), names(archived))
    align <- function(x) x[do.call(order, x[id]), fields]
    stopifnot(isTRUE(all.equal(align(raw), align(archived), tolerance = 1e-8, check.attributes = FALSE)))
  }
  verify_raw(forms, previous$forms)
  verify_raw(geometry, previous$geometry)
  preservation <- do.call(rbind, lapply(names_models, function(name) {
    do.call(rbind, lapply(arm_names, function(arm) {
      a <- views[[name]][[versions[1L]]][[arm]]$embeddings
      b <- views[[name]][[versions[2L]]][[arm]]$embeddings
      stopifnot(identical(rownames(a), rownames(b)))
      cross <- tcrossprod(a, b)
      rank <- c(1L + rowSums(cross > diag(cross) + 1e-12), 1L + rowSums(t(cross) > diag(cross) + 1e-12))
      data.frame(encoder = name, arm = arm, n = length(rank), top1 = sum(rank == 1L),
        mean_reciprocal_rank = mean(1 / rank), mean_matched_cosine = mean(diag(cross)))
    }))
  }))
  .hx_write(geometry, files[1L])
  .hx_write(forms, files[2L])
  .hx_write(summary, files[3L])
  .hx_write(preservation, files[4L])
  .hx_save(list(forms = forms, geometry = geometry, summary = summary, preservation = preservation,
    transformations = fits, reference_vector_sha256 = setNames(vapply(file.path(run,
      paste0(names_models, "-reference.rds")), .hx_hash, ""), names_models),
    raw_replay_verified = TRUE, monte_carlo = "HOLD"), files[5L])
  print(summary, row.names = FALSE)
  print(preservation, row.names = FALSE)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  if (length(args) == 2L && args[1L] == "freeze") freeze_hexaco_whitening(args[2L]) else
    if (length(args) == 3L && args[1L] == "embed") embed_hexaco_whitening_reference(args[2L], args[3L]) else
      if (length(args) == 2L && args[1L] == "score") score_hexaco_whitening(args[2L]) else
        stop("Use freeze RUN, embed RUN http://127.0.0.1:PORT, or score RUN.")
}
