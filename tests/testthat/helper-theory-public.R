# All banks and judgments here are simulations used only for software testing.
public_native_fixture <- function() {
  bank <- fixture_canary_C03()$bank
  bank <- rbind(bank, data.frame(item_id = "conflict", factor = "F2",
    Facet = "home", indicator_id = "G7"))
  fixture_theory_native_run(bank, rep(.8, nrow(bank)), conflict = "conflict")
}
public_direct_args <- function(x) {
  spec <- x$binding$spec
  list(scale_name = spec$construct_name, scale_description = paste(vapply(spec$domains,
      `[[`, "", "definition"), collapse = "\n\n"),
    item_counts = semantica_item_count_config(selected = c(F1 = 3L, F2 = 3L)),
    generation = semantica_generation_config(pool_topup = FALSE, pool_topup_min_slack = 0L),
    quality = semantica_quality_config(profile = "standard", facet_constraint_mode = "presence",
      content_alignment_mode = "guard", final_selection_mode = "scalar", final_structure_repair = FALSE,
      objective_polish = FALSE, proposal_rescue = FALSE, psychometric_guard_action = "report_only"),
    resources = semantica_resource_config(cpu_cores = 1L),
    plots = semantica_plot_config(level = "none"),
    run_esem_during_search = FALSE, esem_weight = 0, seed = 73L, max.iter = 2L,
    checkpoint_dir = NULL, checkpoint_on_exit = FALSE,
    max_total_iter = 2L, search_patience = 2L, ants = 8L, elite_k = 4L,
    verbose = FALSE, console_language = "English")
}
public_fixture_state <- function(x, prepared = x$prepared, frozen = x$pool) {
  w <- x$pool$candidates
  packet <- x$pool$native_content_pool$candidates
  items <- packet[c("item_id", "slot_id", "item_text")]
  packet <- .redesign_review_packet(x$binding$native_spec, items)
  stage <- if (is.null(frozen) && is.null(prepared)) "generate" else if (is.null(frozen)) "prepare" else "review"
  s <- list(schema_version = 1L, identity = .tg_public_identity(), stage = stage,
    terminal_status = "completed",
    stage_status = list(generation = "completed",
      preparation = if (is.null(prepared)) "not_evaluated" else "completed",
      review = if (is.null(frozen)) "not_evaluated" else "completed", selection = "not_evaluated"),
    binding = x$binding, generation = list(theory_fingerprint = x$binding$theory_fingerprint,
      generation_id = x$pool$native_content_pool$generation_id,
      native_generation = list(items = items, run_id = x$pool$native_content_pool$generation_id, spec_id = x$binding$native_spec$id), candidates = w, review_packet = packet),
    prepared_inputs = prepared, frozen_pool = frozen, result = NULL,
    protocol_id = x$binding$protocol_id, generation_id = x$pool$native_content_pool$generation_id,
    theory_fingerprint = x$binding$theory_fingerprint,
    scale = list(name = x$binding$spec$construct_name, description = paste(vapply(x$binding$spec$domains,
      `[[`, "", "definition"), collapse = "\n\n")),
    provenance = list(evidence_family = "test_fixture"))
  s$commitments <- .tg_public_stage_commitments(s)
  s$state_fingerprint <- .tg_public_fingerprint(s)
  structure(s, class = c("semantica_theory_workflow", "list"))
}
public_auth <- function(s, id, policy) {
  list(state_fingerprint = s$state_fingerprint, registration = list(
    authorization_id = "fictional-approval-test-only", researcher = "Fixture only", run_id = id,
    scope = "descriptive_internal_semantic_proxy_esem", protocol_id = s$protocol_id,
    theory_fingerprint = s$theory_fingerprint, prepared_fingerprint = s$prepared_inputs$fingerprint,
    pool_id = s$frozen_pool$native_content_pool$id, unsupported_item_policy = policy))
}
public_select <- function(s, out, id, policy, ...) {
  SEMANTICA::semantica_run_theory("select", resume = s, selected_items = 3L, selection_seed = 73L,
    run_id = id, unsupported_item_policy = policy, output_dir = out,
    native_args = list(max_total_iter = 2L, search_patience = 2L, verbose = FALSE), ...)
}

# Native session creation without preflight. All external calls are intercepted.
public_mock_session <- function(role) {
  semantica_connect(backend = "ollama", base_url = "http://127.0.0.1:1",
    chat_model = "fixture-chat", embed_model = "fixture-embed", purpose = role,
    embedding_task = "none", preflight = FALSE, retry_max_tries = 1L,
    retry_on_failure = FALSE, verbose = FALSE)
}

public_theory_file <- function(spec, path) {
  jsonlite::write_json(.tg_theory_json_payload(spec), path,
    auto_unbox = TRUE, pretty = TRUE, null = "null")
  parsed <- .tg_read_theory_spec(path)
  stopifnot(identical(spec$fingerprint, parsed$fingerprint))
  path
}

# Distinct test-only surface forms prevent the native near-copy filter from
# collapsing two slots assigned to the same simulated indicator.
public_fixture_wording <- function(ids) {
  sentences <- c(a1="I check the kitchen clock before dawn.",
    a2="During hikes I mark interesting stones on a sketch map.",
    a3="When folding towels I arrange them by their longest edge.",
    b1="I often sketch a bird that lands near my window.",
    b2="In noisy rooms I step outside to listen for traffic.",
    b3="When snacks are shared I pick the smallest plum first.",
    b4="After a bus ride I keep the ticket in my jacket.",
    conflict="When shelving books I leave space for a dictionary.")
  stopifnot(all(ids %in% names(sentences)))
  paste("Synthetic native fixture wording",ids,unname(sentences[ids]))
}

public_fixture_workflow <- function(root, f) {
  stopifnot(dir.create(root))
  run <- SEMANTICA::semantica_run_theory
  slots <- f$binding$native_slots$slot_id
  packet <- f$pool$native_content_pool$candidates
  packet$item_text <- public_fixture_wording(packet$item_id)
  chat <- list()
  embeds <- list()
  local_mocked_bindings(
    .call_chat = function(session, messages, ...) {
      next_slot <- length(chat) + 1L
      stopifnot(next_slot <= length(slots))
      chat[[next_slot]] <<- messages
      wording <- packet$item_text[packet$slot_id == slots[[next_slot]]]
      paste(paste0(seq_along(wording), ". ", wording), collapse = "\n")
    },
    .call_embed = function(session, texts) {
      embeds[[length(embeds) + 1L]] <<- texts
      at <- match(texts, packet$item_text)
      if (!anyNA(at)) return(f$prepared$embeddings[packet$item_id[at], , drop = FALSE])
      ref <- match(texts, unname(f$prepared$reference_embeddings$texts))
      stopifnot(!anyNA(ref))
      f$prepared$reference_embeddings$vectors[ref, , drop = FALSE]
    }, .package = "SEMANTICA")
  # The older known-answer adapter supplies an independent named blueprint.
  # Make the fixture JSON carry those exact test definitions before generation.
  json <- .tg_theory_json_payload(f$binding$spec)
  for (i in seq_along(json$domains)) {
    domain <- json$domains[[i]]
    native <- f$binding$native_spec$factors[[domain$native_factor]]
    domain$definition <- native$description
    for (j in seq_along(domain$facets)) {
      name <- domain$facets[[j]]$native_facet
      domain$facets[[j]]$definition <- native$facets[[name]]$description
    }
    json$domains[[i]] <- domain
  }
  path <- file.path(root,"input.json")
  jsonlite::write_json(json,path,auto_unbox=TRUE,null="null")
  stopifnot(inherits(.tg_read_theory_spec(path),"semantica_theory_spec"))
  g <- run("generate", theory = path, protocol_id = f$binding$protocol_id, generation_id = "public-fixture",
    session = public_mock_session("chat"), seed = 31L, output_dir = file.path(root,"generate"))
  if (g$terminal_status != "completed") {
    target <- Sys.getenv("SEMANTICA_PUBLIC_FORM_RECEIPT", unset = root)
    saveRDS(g,file.path(target,"generation-failure-state.rds"))
    jsonlite::write_json(list(status=g$terminal_status,reason=g$reason,slots=g$generation$slot_results,
      requests=chat),file.path(target,"generation-failure.json"),auto_unbox=TRUE,pretty=TRUE,null="null")
    stop("Native fixture generation: ",g$terminal_status," / ",g$reason)
  }
  stopifnot(identical(g$generation$slot_results$n_generated, f$binding$native_slots$n_generate),
    length(chat) == length(slots), setequal(g$generation$candidates$item_text, packet$item_text))
  expect_true(all(vapply(chat, function(messages)
    grepl("RESPONSE-PROCESS HYPOTHESIS", messages[[1L]]$content, fixed = TRUE), FALSE)))
  before <- length(embeds)
  p <- run("prepare", resume = g$paths[["workflow-state.rds"]], embed_session = public_mock_session("embed"),
    output_dir = file.path(root,"prepare"), compute = f$prepared$compute)
  if (p$terminal_status != "completed") {
    target <- Sys.getenv("SEMANTICA_PUBLIC_FORM_RECEIPT", unset = root)
    saveRDS(p,file.path(target,"preparation-failure-state.rds"))
    jsonlite::write_json(list(status=p$terminal_status,reason=p$reason,requests=embeds),
      file.path(target,"preparation-failure.json"),auto_unbox=TRUE,pretty=TRUE)
    stop("Native fixture preparation: ",p$terminal_status," / ",p$reason)
  }
  stopifnot(inherits(p$prepared_inputs,"semantica_prepared_inputs"))
  expect_identical(length(embeds)-before, 4L)
  expect_identical(rownames(p$prepared_inputs$embeddings), g$generation$candidates$item_id)
  expect_identical(p$prepared_inputs$compute, f$prepared$compute)
  expect_true(all(is.finite(p$prepared_inputs$embeddings) & !is.na(p$prepared_inputs$embeddings)))
  expect_true(all(rowSums(p$prepared_inputs$embeddings^2) > 0))
  expect_equal(ncol(p$prepared_inputs$embeddings), ncol(f$prepared$embeddings))
  refs <- p$prepared_inputs$reference_embeddings
  target <- f$prepared$reference_embeddings
  expect_setequal(names(refs$texts),names(target$texts))
  expect_identical(refs$texts[names(target$texts)],target$texts)
  expect_equal(refs$vectors[rownames(target$vectors),,drop=FALSE],target$vectors,tolerance=1e-12)
  expect_true(.semantica_validate_prepared(p$prepared_inputs))
  original <- f$pool$evidence_audit[.tg_evidence_fields()]
  # Map the same simulated judgments to the generated immutable identities by wording.
  at <- match(public_fixture_wording(original$item_id), g$generation$candidates$item_text)
  stopifnot(!anyNA(at))
  candidate <- g$generation$candidates[at, , drop = FALSE]
  for (name in intersect(names(candidate), names(original))) original[[name]] <- candidate[[name]]
  original$rationale[1L] <- paste0("Simulated fixture: Caf",intToUtf8(233L), " \"quote\"\nsecond line")
  ledger <- file.path(root,"fixture-ledger.csv")
  .tg_write_content_evidence(original,ledger)
  expect_identical(.tg_read_content_evidence(ledger)$rationale, original$rationale)
  calls <- length(embeds)
  s <- run("review", resume = p, content_evidence = ledger,output_dir = file.path(root,"supported"))
  prior <- run("review",resume = g,content_evidence = ledger,output_dir = file.path(root,"review-first"))
  empty <- run("review", resume = p,content_evidence = NULL,output_dir = file.path(root,"empty"))
  stopifnot(s$terminal_status == "completed", prior$terminal_status == "completed",
    empty$terminal_status == "completed", all(empty$frozen_pool$content_status$content_status=="unreviewed"))
  expect_identical(length(embeds),calls)
  second <- run("prepare",resume = prior,embed_session = public_mock_session("embed"),
    output_dir = file.path(root,"prepare-second"),compute = f$prepared$compute)
  stopifnot(second$terminal_status == "completed",inherits(second$prepared_inputs,"semantica_prepared_inputs"))
  expect_identical(length(embeds)-calls,4L)
  expect_identical(second$prepared_inputs,p$prepared_inputs)
  expect_identical(second$frozen_pool,s$frozen_pool)
  expect_identical(s$prepared_inputs,p$prepared_inputs)
  expect_equal(sum(s$frozen_pool$content_status$countable_support),7)
  expect_equal(sum(s$frozen_pool$content_status$binding_exclusion),1)
  if (nzchar(Sys.getenv("SEMANTICA_PUBLIC_FORM_RECEIPT")))
    jsonlite::write_json(list(native_chat=chat, native_embedding=embeds, slots=g$generation$slot_results),
      file.path(Sys.getenv("SEMANTICA_PUBLIC_FORM_RECEIPT"), "full-workflow-mock-requests.json"),
      auto_unbox=TRUE,pretty=TRUE,null="null")
  list(generated=g, prepared=p, supported=s, empty=empty, review_first=prior)
}
