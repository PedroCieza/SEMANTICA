test_that("regularized whitening preserves dimensions on a rank-deficient reference", {
  reference <- rbind(c(1, 0, 0, 0), c(0, 1, 0, 0), c(-1, 0, 0, 0))
  target <- rbind(c(1, 1, 0, 0), c(1, -1, 2, 0), c(1, 0, 0, 2),
    c(0, 1, 1, 1), c(-1, 1, 0, 2), c(0, -1, 1, 0))
  import <- function(x, prefix, revision = "r1", instruction = "clustering") {
    ids <- paste0(prefix, seq_len(nrow(x)))
    semantica_import_embeddings(x, data.frame(item_id = ids, factor = rep(c("A", "B"),
      each = 3L, length.out = nrow(x))), embedding_ids = ids, model = "test",
      model_version = revision, instruction = instruction)
  }
  raw <- import(target, "item")
  ref <- import(reference, "ref")
  fit <- semantica_fit_embedding_whitening(ref, "reference-v1")
  output <- semantica_apply_embedding_whitening(raw, fit)

  covariance <- stats::cov(reference)
  eigen <- eigen(covariance, symmetric = TRUE)
  ridge <- max(eigen$values) / 3
  full <- sweep(eigen$vectors, 2L, sqrt(ridge / (eigen$values + ridge)), "*") %*% t(eigen$vectors)
  expected <- sweep(target / sqrt(rowSums(target^2)), 2L, colMeans(reference), "-") %*% full
  expected <- expected / sqrt(rowSums(expected^2))
  expect_equal(unname(output$embeddings), expected, tolerance = 1e-12)
  expect_equal(ncol(output$embeddings), ncol(raw$embeddings))
  expect_identical(output$items_tbl, raw$items_tbl)
  expect_equal(unname(raw$embeddings), target)
  wrapped <- semantica_wrap(output, compute_cosine_sensitivity = FALSE, verbose = FALSE)
  expect_equal(wrapped$cosine_sim_matrix, tcrossprod(output$embeddings), tolerance = 1e-12)
  expect_identical(wrapped$embedding_diagnostics$representation_provenance$embedding_whitening$id, fit$id)

  centering <- semantica_fit_embedding_whitening(ref, "reference-v1", max_condition = 1)
  centered <- sweep(target / sqrt(rowSums(target^2)), 2L, colMeans(reference), "-")
  expect_equal(unname(semantica_apply_embedding_whitening(raw, centering)$embeddings),
    centered / sqrt(rowSums(centered^2)), tolerance = 1e-12)
  expect_error(semantica_apply_embedding_whitening(import(target, "item", "r2"), fit), "differs")
  expect_error(semantica_apply_embedding_whitening(import(target, "item", instruction = "search"), fit), "differs")
  expect_error(semantica_apply_embedding_whitening(output, fit), "original encoder vectors")
  replay <- unserialize(serialize(fit, NULL))
  expect_identical(semantica_apply_embedding_whitening(raw, replay), output)
  replay$weights[1] <- 1
  expect_error(semantica_apply_embedding_whitening(raw, replay), "changed after fitting")
})

test_that("the opt-in Ollama contract reaches item and definition embeddings", {
  vectors <- rbind(c(1, 0, 0, 0), c(0, 1, 0, 0), c(-1, 0, 0, 0),
    c(1, 1, 1, 0), c(1, 0, 1, 1), c(1, 1, 0, 1),
    c(0, 1, 1, 0), c(0, 1, 0, 1), c(0, 1, 1, 1))
  items <- data.frame(item_id = paste0("i", 1:6), factor = rep(c("A", "B"), each = 3L),
    item_text = paste("fixture", 4:9), stringsAsFactors = FALSE)
  reference <- data.frame(item_id = paste0("r", 1:3), item_text = paste("fixture", 1:3))
  calls <- list()
  local_mocked_bindings(.semantica_perform_request = function(session, url, body, stage) {
    calls[[length(calls) + 1L]] <<- body
    picked <- match(unlist(body$input), paste("fixture", 1:9))
    embeddings <- lapply(picked, function(i) if (is.na(i)) c(1, 0, 0, 1) else vectors[i, ])
    httr2::response(status_code = 200L, headers = list(`content-type` = "application/json"),
      body = charToRaw(jsonlite::toJSON(list(embeddings = embeddings), auto_unbox = TRUE)))
  }, semantica_generate_items = function(...) items, .package = "SEMANTICA")
  opts <- list(num_gpu = 0L, num_ctx = 512L, num_thread = 4L)
  spec <- semantica_embedding_spec(model_revision = "pinned-fixture", expected_dimension = 4L,
    ollama_options = opts, ollama_truncate = FALSE)
  connect <- function(spec) semantica_connect(backend = "ollama", embed_model = "bge-m3:latest",
    embedding_spec = spec, preflight = FALSE, verbose = FALSE)
  session <- connect(spec)
  raw_ref <- semantica_embed(reference, session, cache = FALSE, verbose = FALSE)
  whitening <- semantica_fit_embedding_whitening(raw_ref, "fixture-ref")
  use_pipeline <- function(spec, fit = NULL, retain = TRUE) semantica_pipeline(
    backend = "ollama", embed_model = "bge-m3:latest", preflight = FALSE,
    scale_name = "fixture", scale_description = "fixture",
    factors = list(A = list(description = "first group"), B = list(description = "second group")),
    embedding_spec = spec, embedding_whitening = fit, embedding_cache = FALSE, pool_topup = FALSE,
    retain_embeddings = retain, compute_cosine_sensitivity = FALSE, verbose = FALSE)
  raw <- use_pipeline(spec)
  whitened <- use_pipeline(spec, whitening)
  expect_identical(semantica_compute_config(embedding_whitening = whitening)$embedding_whitening, whitening)
  expect_equal(whitened$cosine_sim_matrix,
    tcrossprod(semantica_apply_embedding_whitening(raw$embed_result, whitening)$embeddings))
  expect_identical(whitened$raw_embed_result$embeddings, raw$embed_result$embeddings)
  expect_identical(whitened$embedding_diagnostics$representation_provenance$embedding_whitening$id, whitening$id)
  expect_equal(whitened$content_alignment$reference_embeddings$vectors,
    semantica_apply_embedding_whitening(semantica_embed(
      data.frame(item_id = c("factor::A", "factor::B"), item_text = c("A. first group", "B. second group")),
      session, cache = FALSE, verbose = FALSE), whitening)$embeddings)
  expect_true(all(vapply(calls, function(body) identical(body$truncate, FALSE) &&
    identical(body$options[names(opts)], opts), logical(1L))))
  expect_null(use_pipeline(spec, whitening, FALSE)$raw_embed_result$embeddings)
  expect_null(raw$raw_embed_result)
  changed <- semantica_embedding_spec(model_revision = "pinned-fixture", expected_dimension = 4L,
    ollama_options = list(num_gpu = 0L, num_ctx = 1024L, num_thread = 4L), ollama_truncate = FALSE)
  expect_false(identical(.semantica_text_cache_key("fixture", session),
    .semantica_text_cache_key("fixture", connect(changed))))
  expect_error(use_pipeline(changed, whitening), "configuration differs")
})
