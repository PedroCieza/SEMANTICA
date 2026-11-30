failure_session <- function(protocol = "openai_compat") structure(list(backend = "custom", protocol = protocol,
  embed_url = "http://offline.invalid/v1/embeddings", chat_url = "http://offline.invalid/v1/chat/completions",
  embed_model = "fixture", embed_dim = 2L, chat_model = "fixture"), class = "semantica_session")
failure_response <- function(status, body = list()) httr2::response(status_code = as.integer(status),
  headers = list(`content-type` = "application/json"),
  body = charToRaw(jsonlite::toJSON(body, auto_unbox = TRUE)))

test_that("embedding context preserves provider classes and safe cause fields", {
  session <- failure_session(); session$api_key <- "audit-secret"
  local_mocked_bindings(.call_embed = function(...) stop(errorCondition(
    "transport audit-secret at https://user:password@example.test/path?token=secret",
    class = c("httr2_failure", "httr2_error"))), .package = "SEMANTICA")
  e <- tryCatch(semantica_embed(data.frame(item_id = "a", item_text = "item"),
    session, cache = FALSE, verbose = FALSE), error = identity)
  expect_s3_class(e, "semantica_error_provider")
  expect_s3_class(e, "httr2_failure")
  expect_identical(e$batch, 1L); expect_identical(e$failure_stage, "embedding")
  expect_match(conditionMessage(e), "Embedding batch 1 failed", fixed = TRUE)
  expect_false(grepl("audit-secret|password|token=secret", paste(conditionMessage(e), e$cause$message)))
  details <- .semantica_failure_details(e)
  expect_identical(details$cause$class, c("httr2_failure", "httr2_error", "error", "condition"))
  expect_false(any(c("request", "response", "session", "parent") %in% names(details)))
})

test_that("HTTP service errors and permanent configuration errors remain distinct", {
  session <- failure_session()
  for (status in c(408L, 425L, 429L, 500L, 503L)) {
    e <- tryCatch(.semantica_check_http(failure_response(status), session, "embedding", "API error"), error = identity)
    expect_s3_class(e, "semantica_error_provider"); expect_identical(e$http_status, status)
    expect_false(inherits(e, "semantica_error_config"))
  }
  for (status in c(400L, 401L, 403L, 404L, 422L)) {
    e <- tryCatch(.semantica_check_http(failure_response(status), session, "embedding", "API error"), error = identity)
    expect_s3_class(e, "semantica_error_config"); expect_identical(e$http_status, status)
    expect_false(inherits(e, "semantica_error_provider"))
  }
})

test_that("embedding backends retain bounded legacy fallback and validate responses", {
  calls <- 0L
  local_mocked_bindings(.semantica_perform_request = function(session, url, body, stage) {
    calls <<- calls + 1L
    if (calls == 1L) failure_response(404L) else failure_response(200L, list(embedding = c(1, 2)))
  }, .package = "SEMANTICA")
  session <- failure_session("ollama"); session$embed_url <- "http://offline.invalid/api/embed"
  expect_identical(.call_embed(session, c("a", "b")), rbind(c(1, 2), c(1, 2)))
  expect_identical(calls, 3L)
})

test_that("valid OpenAI-compatible embeddings preserve row order and numerical values", {
  local_mocked_bindings(.semantica_perform_request = function(...) failure_response(200L,
    list(data = list(list(index = 1L, embedding = c(3, 4)), list(index = 0L, embedding = c(1, 2))))),
    .package = "SEMANTICA")
  withr::local_preserve_seed(); set.seed(42); before <- .Random.seed
  x <- semantica_embed(data.frame(item_id = c("a", "b"), item_text = c("one", "two")),
    failure_session(), normalize = FALSE, cache = FALSE, verbose = FALSE)
  expect_equal(unname(x$embeddings), rbind(c(1, 2), c(3, 4)))
  expect_identical(rownames(x$embeddings), c("a", "b")); expect_identical(before, .Random.seed)
})

test_that("malformed JSON and incompatible embedding rows are integrity failures", {
  response <- httr2::response(status_code = 200L, headers = list(`content-type` = "application/json"), body = charToRaw("{broken"))
  expect_error(.semantica_response_json(response, failure_session(), "embedding"), class = "semantica_error_integrity")
  for (rows in list(list(c(1, 2), 3:6), list(numeric()), list(c(NA_real_, 1))))
    expect_error(.semantica_bind_embedding_rows(rows), class = "semantica_error_integrity")
  local_mocked_bindings(.call_embed = function(...) stop("unexpected implementation failure"), .package = "SEMANTICA")
  e <- tryCatch(semantica_embed(data.frame(item_id = "a", item_text = "item"),
    failure_session(), cache = FALSE, verbose = FALSE), error = identity)
  expect_false(inherits(e, "semantica_error_provider"))
  expect_match(conditionMessage(e), "unexpected implementation failure")
})

test_that("ambiguous response indexes and zero vectors cannot corrupt the embedding cache", {
  for (data in list(list(list(index = 0L, embedding = c(1, 2)), list(index = 0L, embedding = c(3, 4))),
      list(list(index = 0L, embedding = c(1, 2)), list(embedding = c(3, 4))))) {
    local_mocked_bindings(.semantica_perform_request = function(...) failure_response(200L, list(data = data)), .package = "SEMANTICA")
    expect_error(.call_embed(failure_session(), c("a", "b")), class = "semantica_error_integrity")
  }
  writes <- 0L
  local_mocked_bindings(.call_embed = function(...) matrix(0, 1, 2),
    .semantica_embedding_cache_set = function(...) writes <<- writes + 1L, .package = "SEMANTICA")
  expect_error(semantica_embed(data.frame(item_id = "a", item_text = "item"), failure_session(),
    cache = TRUE, cache_dir = withr::local_tempdir(), verbose = FALSE), class = "semantica_error_integrity")
  expect_identical(writes, 0L)
})

test_that("required definition-embedding outages keep provider classification", {
  items <- data.frame(item_id = letters[1:4], factor = "A", item_text = paste("Item", 1:4))
  local_mocked_bindings(semantica_connect = function(...) failure_session(),
    semantica_generate_items = function(...) items,
    semantica_embed = function(...) list(embeddings = matrix(1, 4, 2, dimnames = list(letters[1:4], NULL))),
    .semantica_definition_alignment = function(...) .semantica_abort("Service unavailable",
      subclass = "semantica_error_provider", http_status = 503L, failure_stage = "embedding"),
    .package = "SEMANTICA")
  expect_error(semantica_pipeline(backend = "ollama", scale_name = "Test", scale_description = "Test",
    factors = list(A = list(description = "A")), content_alignment = TRUE,
    pool_topup_content_alignment_mode = "guard", pool_topup = FALSE, verbose = FALSE),
    class = "semantica_error_provider")
})

test_that("generation configuration failures stop without retrying invalid requests", {
  calls <- 0L
  local_mocked_bindings(.call_chat = function(...) {
    calls <<- calls + 1L
    .semantica_abort("Invalid credentials", subclass = "semantica_error_config", http_status = 401L)
  }, .package = "SEMANTICA")
  expect_error(semantica_generate_items(failure_session(), scale_name = "Test", scale_description = "Test",
    factors = list(A = "A"), n_per_factor = 3L, verbose = FALSE), class = "semantica_error_config")
  expect_identical(calls, 1L)
})

failure_pool <- function() {
  ids <- letters[1:12]
  df <- data.frame(ID = ids, item = ids, factor = rep(c("A", "B"), each = 6),
    item_text = paste("Synthetic", ids))
  list(df = df, items_tbl = df, items_tbl_raw = df,
    cosine_sim_matrix = matrix(1, 12, 12, dimnames = list(ids, ids)),
    embed_result = list(embeddings = matrix(1, 12, 2)))
}
failure_pipeline <- function(folder) semantica_run_custom(scale_name = "Offline", scale_description = "Offline",
  factors = list(A = list(description = "A"), B = list(description = "B")),
  llm = semantica_llm_config(backend = "ollama", embed_backend = "ollama"),
  chat_model = "offline", embed_model = "offline", item_counts = semantica_item_count_config(pool = 6L, selected = 3L),
  quality = semantica_quality_config(content_alignment_mode = "off", polarity_screen = FALSE, polarity_action = "off"),
  checkpoint_dir = folder, plots = "none", verbose = FALSE)

test_that("real public infeasibility retains typed evidence in both checkpoints", {
  local_mocked_bindings(semantica_pipeline = function(...) failure_pool(),
    ACO_with_ESEM = function(...) stop("ACO must not run"), .package = "SEMANTICA")
  folder <- withr::local_tempdir()
  e <- tryCatch(failure_pipeline(folder), error = identity)
  expect_s3_class(e, "semantica_error_preaco_infeasible")
  expect_identical(e$feasibility$feasible, FALSE)
  expect_identical(e$failure_stage, "preaco")
  incomplete <- readRDS(file.path(folder, "99_incomplete_run.rds"))
  gate <- readRDS(file.path(folder, "03_preaco_diagnostics.rds"))
  expect_identical(incomplete$failure_details$feasibility, gate$feasibility_gate)
})

test_that("a feasibility calculation error is never ordinary pool infeasibility", {
  local_mocked_bindings(semantica_pipeline = function(...) failure_pool(),
    .semantica_preaco_pool_gate = function(...) stop("calculation broke"), .package = "SEMANTICA")
  folder <- withr::local_tempdir()
  e <- tryCatch(failure_pipeline(folder), error = identity)
  expect_s3_class(e, "semantica_error_integrity")
  expect_false(inherits(e, "semantica_error_preaco_infeasible"))
  expect_match(e$cause$message, "calculation broke")
  gate <- readRDS(file.path(folder, "03_preaco_diagnostics.rds"))$feasibility_gate
  expect_true(is.na(gate$feasible)); expect_identical(gate$status, "calculation_error")
  expect_identical(readRDS(file.path(folder, "99_incomplete_run.rds"))$failure_details$cause, e$cause)
})
