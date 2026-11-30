# Run from the repository root. Freeze the controls and model settings before embedding.
if (.Platform$OS.type == "windows" && !l10n_info()[["UTF-8"]])
  Sys.setlocale("LC_CTYPE", ".UTF-8")
source("examples/run-semantica-hexaco-public-fixed-text.R", local = TRUE, encoding = "UTF-8")

.followup_script <- "examples/run-semantica-hexaco-encoder-followup.R"
.followup_prior <- "semantica_runs/spanish-hexaco-public-e1-v1"
.followup_models <- c(qwen = "qwen3-embedding:0.6b", bge = "bge-m3:latest")

.followup_assets <- function() {
  root <- Sys.getenv("OLLAMA_MODELS", unset = file.path(path.expand("~"), ".ollama", "models"))
  # HOME can be Documents on Windows. Ollama defaults to USERPROFILE there.
  if (!nzchar(Sys.getenv("OLLAMA_MODELS")) && .Platform$OS.type == "windows")
    root <- file.path(Sys.getenv("USERPROFILE"), ".ollama", "models")
  lapply(as.list(.followup_models), function(model) {
    path <- file.path(root, "manifests/registry.ollama.ai/library", sub(":", "/", model))
    manifest <- jsonlite::read_json(path)
    blobs <- c(list(manifest$config), manifest$layers)
    for (blob in blobs) {
      file <- file.path(root, "blobs", sub(":", "-", blob$digest))
      stopifnot(isTRUE(file.info(file)$size == blob$size),
        identical(paste0("sha256:", .hx_hash(file)), blob$digest))
    }
    list(tag = model, manifest_sha256 = .hx_hash(path), manifest = manifest)
  })
}

.followup_sources <- function() {
  files <- c(.followup_script, names(.public_e1_sources()),
    file.path(.followup_prior, c("registration.json", "frozen.rds", "wire-plan.json")),
    "examples/semantica-e12-source-audit.json",
    "semantica_runs/qualification-e12-source-audit-v1/hexaco100_es-columns.csv")
  vapply(unique(files), .hx_hash, "")
}

freeze_hexaco_encoder_followup <- function(run) {
  assets <- .followup_assets()
  stopifnot(dir.create(run, recursive = TRUE))
  versions <- c("romero", "belloch")
  prior <- .hx_saved(.followup_prior, "frozen.rds")
  stopifnot(identical(prior$registration$plan_sha256,
    .hx_hash(file.path(.followup_prior, "wire-plan.json"))))
  excluded <- unique(prior$plan$item_id)
  prior_correct <- subset(prior$controls, role == "correct_blueprint")
  items <- lapply(setNames(versions, versions), function(version) {
    path <- file.path(run, version)
    prepare_spanish_hexaco_e12(path, version)
    .hx_items(path)
  })
  key_columns <- c("item_id", "item_number", "domain", "facet", "key", "primary")
  stopifnot(length(excluded) == 24L, identical(items$romero[key_columns], items$belloch[key_columns]))
  eligible <- subset(items$romero, primary & !item_id %in% excluded)
  stopifnot(nrow(eligible) == 72L, length(unique(eligible$facet)) == 24L,
    all(table(eligible$facet) == 3L))
  panel <- do.call(rbind, lapply(unique(prior_correct$intended_domain), function(domain) {
    facets <- unique(prior_correct$facet[prior_correct$intended_domain == domain])
    choices <- lapply(facets, function(facet) eligible$item_number[eligible$facet == facet])
    tuples <- expand.grid(choices, KEEP.OUT.ATTRS = FALSE)
    tuples <- as.matrix(tuples[do.call(order, tuples), , drop = FALSE])
    keys <- matrix(items$romero$key[match(tuples, items$romero$item_number)], nrow(tuples))
    pick <- which(rowSums(keys) == 0L)[1L]
    eligible[match(tuples[pick, ], eligible$item_number), ]
  }))
  stopifnot(nrow(panel) == 24L, !anyNA(panel), !anyDuplicated(panel$item_id),
    !any(panel$item_id %in% excluded))
  controls <- do.call(rbind, lapply(unique(prior_correct$block), function(block) {
    domains <- unique(prior_correct$intended_domain[prior_correct$block == block])
    rows <- do.call(rbind, lapply(domains, function(d) subset(panel, domain == d)))
    correct <- data.frame(block = block, role = "correct_blueprint", item_id = rows$item_id,
      facet = rows$facet, wording_key = rows$key, intended_domain = rows$domain,
      assigned_domain = rows$domain)
    wrong <- correct
    swap <- c(1L, which(rows$domain == domains[2L] & rows$key == rows$key[1L])[1L])
    wrong$assigned_domain[swap] <- rev(wrong$assigned_domain[swap])
    wrong$role <- "wrong_blueprint"
    stopifnot(nrow(correct) == 8L, sum(wrong$assigned_domain != correct$assigned_domain) == 2L,
      all(table(wrong$assigned_domain, wrong$wording_key) == 2L))
    rbind(correct, wrong)
  }))
  instruction <- paste("Represent the enduring personality behavior described by this Spanish",
    "questionnaire item. Focus on its underlying trait content regardless of scoring direction.")
  plan <- do.call(rbind, lapply(versions, function(version) {
    wording <- items[[version]]$item_text[match(panel$item_id, items[[version]]$item_id)]
    data.frame(translation = version, item_id = panel$item_id, bge = wording,
      qwen = paste0("Instruct: ", instruction, "\nQuery: ", wording))
  }))
  wire <- file.path(run, "wire-plan.json")
  control_file <- file.path(run, "controls.csv")
  .hx_write(controls, control_file)
  jsonlite::write_json(plan, wire, dataframe = "rows", pretty = TRUE, auto_unbox = TRUE)
  old <- prior$registration
  registration <- list(scope = "Item-disjoint Spanish HEXACO E1 screen within the same inventory",
    selection = "First balanced item-number tuple in original facet order for the remaining items",
    dependence = "Overlapping domain pairs and paired translations within one inventory",
    excluded_ids = excluded, models = assets, qwen_instruction = instruction, bge_input = "verbatim",
    ollama_version = "0.32.13", dimensions = c(qwen = 1024L, bge = 1024L), batch_size = 12L,
    options = list(num_gpu = 0L, num_ctx = 512L, num_thread = 4L), truncate = FALSE,
    geometry = "Off-diagonal raw cosine gaps; 35 label-invariant 4/4 splits; ties within 1e-12",
    extraction = old$extraction, rotation = old$rotation, min_loading = old$min_loading,
    min_margin = old$min_margin, positive_min_per_translation = old$positive_min_per_translation,
    wrong_advance_max_per_translation = old$wrong_advance_max_per_translation,
    aco_searches = 0L, esem_jobs = 0L, participant_responses = FALSE,
    plan_sha256 = .hx_hash(wire), controls_sha256 = .hx_hash(control_file),
    snapshot = .hx_snapshot(), sources = as.list(.followup_sources()))
  jsonlite::write_json(registration, file.path(run, "registration.json"), pretty = TRUE, auto_unbox = TRUE)
  .hx_save(list(registration = registration, plan = plan, controls = controls), file.path(run, "frozen.rds"))
  cat("Frozen", nrow(plan), "texts on", nrow(panel), "unused item IDs and", nrow(controls) / 8L,
    "forms per translation.\n")
}

.followup_http <- function(base, path, body = NULL, timeout = 20) {
  req <- httr2::request(paste0(base, "/api/", path)) |>
    httr2::req_options(noproxy = "*") |> httr2::req_timeout(timeout)
  if (!is.null(body)) req <- httr2::req_body_json(req, body)
  httr2::resp_body_json(httr2::req_perform(req))
}

embed_hexaco_encoder_followup <- function(run, base) {
  stopifnot(grepl("^http://127[.]0[.]0[.]1:[0-9]+$", base))
  p <- .followup_verify(run)
  s <- p$registration
  stopifnot(identical(s$models, .followup_assets()),
    identical(.followup_http(base, "version")$version, s$ollama_version))
  tags <- .followup_http(base, "tags")$models
  for (name in names(s$models)) {
    model <- s$models[[name]]
    file <- file.path(run, paste0(name, "-embedding.rds"))
    if (file.exists(file)) {
      existing <- .hx_saved(run, basename(file))
      stopifnot(identical(existing$model_digest, model$manifest_sha256),
        identical(existing$plan_sha256, s$plan_sha256))
      next
    }
    matched <- Filter(function(x) identical(x$name, model$tag), tags)
    stopifnot(length(matched) == 1L, identical(matched[[1L]]$digest, model$manifest_sha256))
    details <- .followup_http(base, "show", list(model = model$tag))
    batch <- split(seq_len(nrow(p$plan)), (seq_len(nrow(p$plan)) - 1L) %/% s$batch_size)
    result <- lapply(batch, function(i) {
      response <- .followup_http(base, "embed", list(model = model$tag, input = p$plan[[name]][i],
        options = s$options, truncate = s$truncate, keep_alive = "2m"), timeout = 120)
      stopifnot(identical(response$model, model$tag), length(response$embeddings) == length(i),
        all(lengths(response$embeddings) == s$dimensions[[name]]))
      list(matrix = do.call(rbind, lapply(response$embeddings, unlist, use.names = FALSE)),
        metadata = response[setdiff(names(response), "embeddings")])
    })
    vectors <- do.call(rbind, lapply(result, `[[`, "matrix"))
    stopifnot(is.numeric(vectors), all(is.finite(vectors)), all(rowSums(vectors^2) > 0))
    .hx_save(list(vectors = vectors, plan_sha256 = s$plan_sha256, model_digest = model$manifest_sha256,
      show = details, requests = lapply(result, `[[`, "metadata")), file)
    cat("Embedded", nrow(vectors), "texts with", model$tag, "\n")
  }
}

.followup_verify <- function(run) {
  p <- .hx_saved(run, "frozen.rds")
  s <- p$registration
  stopifnot(identical(s$sources, as.list(.followup_sources())),
    identical(s$plan_sha256, .hx_hash(file.path(run, "wire-plan.json"))),
    identical(s$controls_sha256, .hx_hash(file.path(run, "controls.csv"))))
  p
}

.followup_geometry <- function(cosine, domain, key) {
  upper <- upper.tri(cosine)
  gap <- function(x) {
    same <- outer(x, x, `==`)[upper]
    mean(cosine[upper][same]) - mean(cosine[upper][!same])
  }
  balanced <- combn(2:8, 3L, function(i) gap(seq_len(8L) %in% c(1L, i)))
  stopifnot(length(balanced) == 35L)
  target <- gap(domain)
  nuisance <- gap(key)
  rank <- function(x) 1L + sum(balanced > x + 1e-12)
  data.frame(domain_gap = target, key_gap = nuisance,
    domain_rank = rank(target), key_rank = rank(nuisance),
    domain_top_ties = sum(abs(balanced - target) <= 1e-12), key_beats_domain = nuisance > target + 1e-12)
}

score_hexaco_encoder_followup <- function(run) {
  p <- .followup_verify(run)
  s <- p$registration
  outputs <- file.path(run, c("geometry.csv", "forms.csv", "summary.csv", "results.rds"))
  stopifnot(!any(file.exists(outputs)))
  ns <- asNamespace("SEMANTICA")
  matrices <- lapply(setNames(names(s$models), names(s$models)), function(name) {
    obj <- .hx_saved(run, paste0(name, "-embedding.rds"))
    v <- obj$vectors
    stopifnot(identical(obj$plan_sha256, s$plan_sha256),
      identical(obj$model_digest, s$models[[name]]$manifest_sha256), nrow(v) == nrow(p$plan),
      ncol(v) == s$dimensions[[name]], all(is.finite(v)), all(rowSums(v^2) > 0))
    lapply(split(seq_len(nrow(p$plan)), p$plan$translation), function(i) {
      m <- tcrossprod(v[i, , drop = FALSE] / sqrt(rowSums(v[i, , drop = FALSE]^2)))
      dimnames(m) <- rep(list(p$plan$item_id[i]), 2L)
      m
    })
  })
  evaluate <- function(controls, fn) {
    do.call(rbind, lapply(names(matrices), function(name) {
      do.call(rbind, lapply(names(matrices[[name]]), function(version) {
        do.call(rbind, lapply(split(controls, list(controls$block, controls$role), drop = TRUE), function(control) {
          ids <- control$item_id
          cbind(encoder = name, translation = version, block = control$block[1L],
            role = control$role[1L], fn(matrices[[name]][[version]][ids, ids], control))
        }))
      }))
    }))
  }
  geometry <- evaluate(subset(p$controls, role == "correct_blueprint"), function(m, x) {
    .followup_geometry(m, x$intended_domain, x$wording_key)
  })
  .hx_write(geometry, outputs[1L])
  scalar <- function(x) if (length(x) == 1L && is.finite(x)) x else NA_real_
  forms <- evaluate(p$controls, function(m, x) {
    assignment <- setNames(x$assigned_domain, x$item_id)
    fit <- suppressWarnings(ns$compute_pfa_diagnostics(m, assignment, unique(assignment),
      extraction = s$extraction, rotation = s$rotation, min_loading = s$min_loading,
      min_margin = s$min_margin))
    ari <- scalar(fit$partition_agreement_ari)
    key_ari <- if (isTRUE(fit$available)) scalar(ns$.semantica_adjusted_rand_index(
      as.character(x$wording_key[match(fit$item_diagnostics$item, x$item_id)]),
      fit$item_diagnostics$dominant_pfa_component)$value) else NA_real_
    data.frame(ari = ari, exact = abs(ari - 1) < 1e-12, key_ari = key_ari,
      strict_decision = SEMANTICA::semantica_pfa_gate(fit), effective_extraction = fit$extraction,
      min_loading = scalar(fit$min_primary_loading),
      min_margin = if (length(fit$item_diagnostics$loading_margin)) min(fit$item_diagnostics$loading_margin) else NA_real_)
  })
  summary <- do.call(rbind, lapply(split(forms, list(forms$encoder, forms$translation)), function(x) {
    pos <- subset(x, role == "correct_blueprint")
    neg <- subset(x, role == "wrong_blueprint")
    g <- subset(geometry, encoder == x$encoder[1L] & translation == x$translation[1L])
    stopifnot(nrow(pos) == 6L, nrow(neg) == 6L, nrow(g) == 6L)
    exact <- sum(pos$exact %in% TRUE)
    wrong <- sum(neg$strict_decision == "advance")
    data.frame(encoder = x$encoder[1L], translation = x$translation[1L],
      mean_domain_gap = mean(g$domain_gap), mean_key_gap = mean(g$key_gap),
      domain_unique_best = sum(g$domain_rank == 1L & g$domain_top_ties == 1L),
      key_best = sum(g$key_rank == 1L), key_beats_domain = sum(g$key_beats_domain),
      mean_ari = mean(pos$ari, na.rm = TRUE), exact_correct = exact,
      exact_key = sum(abs(pos$key_ari - 1) < 1e-12, na.rm = TRUE),
      correct_advances = sum(pos$strict_decision == "advance"), wrong_advances = wrong,
      unavailable = sum(x$strict_decision == "unavailable"),
      passes_e1_screen = exact >= s$positive_min_per_translation &&
        wrong <= s$wrong_advance_max_per_translation && all(neg$strict_decision != "unavailable"))
  }))
  .hx_write(forms, outputs[2L])
  .hx_write(summary, outputs[3L])
  input_files <- file.path(run, paste0(names(s$models), "-embedding.rds"))
  .hx_save(list(geometry = geometry, forms = forms, summary = summary,
    input_sha256 = setNames(vapply(input_files, .hx_hash, ""), names(s$models)),
    monte_carlo = "HOLD"), outputs[4L])
  print(summary, row.names = FALSE)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  pkgload::load_all(".", quiet = TRUE, export_all = FALSE)
  if (length(args) == 2L && args[1L] == "freeze") freeze_hexaco_encoder_followup(args[2L]) else
    if (length(args) == 3L && args[1L] == "embed") embed_hexaco_encoder_followup(args[2L], args[3L]) else
      if (length(args) == 2L && args[1L] == "score") score_hexaco_encoder_followup(args[2L]) else
        stop("Use freeze RUN, embed RUN http://127.0.0.1:PORT, or score RUN.")
}
