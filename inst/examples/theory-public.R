# Provider-free: inspect the existing native synthetic JSON schema example.
theory_example <- function() {
  path <- system.file("extdata", "theory-specification.json", package = "SEMANTICA", mustWork = TRUE)
  jsonlite::fromJSON(path, simplifyVector = FALSE)
}

# Nonexecuting reference for an ordinary authorized study. Supply the local
# Unsloth sessions before calling. Use semantica_connect() for native chat.
# For embedding, associate a semantica_backend_spec(protocol = "openai_compat",
# can_chat = FALSE, can_embed = TRUE) with your local Studio embeddings URL.
# Switch loaded models between generation and preparation when needed.
theory_workflow_example <- function(theory_json, chat_session, embed_session,
    evidence_csv = NULL) {
  pool <- SEMANTICA::semantica_run_theory("generate", theory = theory_json,
    protocol_id = "reviewed-v1", generation_id = "pool-001", session = chat_session,
    seed = 2026L, output_dir = "study/generation")
  prepared <- SEMANTICA::semantica_run_theory("prepare", resume = pool,
    embed_session = embed_session, output_dir = "study/preparation")
  SEMANTICA::semantica_run_theory("review", resume = prepared,
    content_evidence = evidence_csv, output_dir = "study/review")
}

# Construct the public record only after the researcher has authorized the exact
# state, study and run. Pass genuine identity and authorization reference.
theory_authorization_record <- function(reviewed, researcher, authorization_id, run_id, policy) {
  ids <- summary(reviewed)$identities
  list(state_fingerprint = ids$state_fingerprint, registration = list(
    researcher = researcher, authorization_id = authorization_id, run_id = run_id,
    scope = "descriptive_internal_semantic_proxy_esem", protocol_id = ids$protocol_id,
    theory_fingerprint = ids$theory_fingerprint, prepared_fingerprint = ids$prepared_fingerprint,
    pool_id = ids$pool_id, unsupported_item_policy = policy))
}

# With an empty evidence ledger, allow_provisional permits otherwise eligible
# items and reports zero supported content. Use exclude for strict eligibility.
theory_select_example <- function(reviewed, genuine_registration_path, policy, count, run_id) {
  SEMANTICA::semantica_run_theory("select", resume = reviewed,
    unsupported_item_policy = policy, selected_items = count, selection_seed = 2027L,
    run_id = run_id, allow_internal_esem_computation = TRUE,
    internal_esem_authorization = genuine_registration_path, output_dir = "study/selection")
}

# Provider-free known-answer check using a matching FIX-03 generated fixture.
# Use its complete committed stage directory. This runs only native review.
# No mock setup or private API is required to inspect the empty-ledger result.
theory_fixture_no_review <- function(fixture_state, output_dir) {
  reviewed <- SEMANTICA::semantica_run_theory("review", resume = fixture_state,
    content_evidence = NULL, output_dir = output_dir)
  stopifnot(identical(reviewed$terminal_status, "completed"),
    identical(summary(reviewed)$raw_reviews, 0L),
    identical(summary(reviewed)$countable_candidate_support, 0L))
  reviewed
}

# Local Unsloth setup, illustrated only. Invoke these helpers with the server,
# key and aliases registered for your own run. Their definitions do not connect.
local_theory_chat <- function(origin, key, chat_model) {
  SEMANTICA::semantica_connect(backend = "unsloth", base_url = origin,
    api_key = key, chat_model = chat_model, purpose = "chat")
}
local_theory_embed <- function(origin, key, embed_model, dimension) {
  native <- SEMANTICA::semantica_backend_spec(protocol = "openai_compat",
    label = "Local Unsloth embeddings", embed_url = paste0(origin, "/v1/embeddings"),
    can_chat = FALSE, can_embed = TRUE, supports_batch_embeddings = TRUE,
    embed_dim = dimension, auth_header = "Bearer")
  SEMANTICA::semantica_connect(backend = "unsloth_local_embed", api_key = key,
    base_url = origin, backend_spec = native, embed_model = embed_model, purpose = "embed")
}

# After the applicable model switch and separate evidence authorization:
# reviewed <- theory_workflow_example("your-theory.json", chat_session, embed_session, "evidence.csv")
# reviewed <- theory_workflow_example("your-theory.json", chat_session, embed_session, NULL)
# A path-based next stage verifies the complete saved stage. Copy the whole
# review directory, including commitment.json, when relocating it.
# reviewed <- readRDS("study/review/workflow-state.rds")  # trusted object inspection
# print(reviewed)
# summary(reviewed)
# registration <- theory_authorization_record(reviewed, researcher, approval_id, "form-001", "allow_provisional")
# jsonlite::write_json(registration, "approval.json", auto_unbox = TRUE)
# selected <- theory_select_example(reviewed, "approval.json", "allow_provisional", 3L, "form-001")
# items <- SEMANTICA::semantica_items(selected$result$native_result)
# utils::write.csv(items, "selected-form.csv", row.names = FALSE, fileEncoding = "UTF-8")

# saved <- readRDS(selected$paths[["workflow-state.rds"]])  # ordinary trusted-object inspection
# Keep the complete committed directory with saved workflows.
# SEMANTICA::semantica_items(saved$result$native_result)
# summary(saved)
