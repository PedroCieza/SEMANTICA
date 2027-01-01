test_that("P03 exact stages and select-only authorization fail before external work", {
  run <- SEMANTICA::semantica_run_theory
  dest <- file.path(withr::local_tempdir(), "new")
  expect_error(run("gen", output_dir = dest), "stage")
  expect_error(run("generate", resume = NULL, output_dir = dest), "resume")
  expect_error(run("review", internal_esem_authorization = NULL, output_dir = dest), "internal_esem_authorization")
  expect_error(run("generate", output_dir = dest), "Required arguments")
  f <- fixture_theory_bank()
  theory <- public_theory_file(.tg_validate_theory_spec(f$spec), tempfile(fileext = ".json"))
  expect_error(run("generate", theory = theory, protocol_id = "fixture",
    generation_id = "fixture", session = public_mock_session("chat"), seed = 1L,
    output_dir = dirname(dest)), "fresh")
  expect_false(file.exists(dest))
})

test_that("P04 P05 P08 public generation commits native partial output and worksheet", {
  f <- fixture_theory_bank()
  root <- withr::local_tempdir()
  path <- file.path(root, "theory.json")
  public_theory_file(.tg_validate_theory_spec(f$spec), path)
  requests <- list()
  local_mocked_bindings(.call_chat = function(session, messages, ...) {
    requests[[length(requests) + 1L]] <<- messages
    "1. I ask for emotional reassurance when I feel distressed."
  }, .package = "SEMANTICA")
  session <- public_mock_session("chat")
  out <- file.path(root, "generate")
  x <- SEMANTICA::semantica_run_theory("generate", theory = path, protocol_id = f$protocol_id,
    generation_id = "test-only", session = session, seed = 1L, output_dir = out)
  expect_s3_class(x, "semantica_theory_workflow")
  expect_length(requests, 2L)
  expect_identical(x$generation$slot_results$n_generated, c(1L, 1L))
  expect_identical(x$generation$slot_results$status, rep("incomplete", 2L))
  for (header in c("BEHAVIORAL INDICATOR", "RESPONSE-PROCESS HYPOTHESIS", "REQUIRED CONTENT",
      "EXCLUDED CONTENT", "RIVAL EXPLANATIONS", "SCORING DIRECTION"))
    expect_true(grepl(header, requests[[1L]][[1L]]$content, fixed = TRUE))
  expect_true(file.exists(file.path(out, "review-worksheet-NOT-EVIDENCE.csv")))
  expect_true(file.exists(file.path(out, "workflow-state.rds")))
  expect_identical(nrow(.tg_read_content_evidence(file.path(out, "content-evidence-empty.csv"))), 0L)
  reviewed <- SEMANTICA::semantica_run_theory("review", resume = file.path(out, "workflow-state.rds"),
    content_evidence = NULL, output_dir = file.path(root, "review"))
  expect_identical(reviewed$generation, x$generation)
  expect_false(any(reviewed$frozen_pool$content_status$countable_support))
  expect_error(SEMANTICA::semantica_run_theory("review", resume = reviewed,
    content_evidence = NULL, output_dir = file.path(root, "again")), "already")
  x$generation$candidates$item_text[1L] <- "stale"
  expect_error(SEMANTICA::semantica_run_theory("review", resume = x,
    content_evidence = NULL, output_dir = file.path(root, "stale")), "fingerprint")
  receipt <- Sys.getenv("SEMANTICA_PUBLIC_MOCK_RECEIPT")
  if (nzchar(receipt)) jsonlite::write_json(requests, receipt, auto_unbox = TRUE)
})

test_that("P04 native theory failures and exact blueprint definitions", {
  f <- fixture_theory_bank()
  root <- withr::local_tempdir()
  path <- file.path(root, "theory.json")
  spec <- .tg_validate_theory_spec(f$spec)
  blueprint <- .tg_public_blueprint(spec)
  expect_identical(blueprint[[1L]]$description, f$spec$domains[[1L]]$definition)
  public_theory_file(spec, path)
  raw <- .tg_theory_json_payload(.tg_read_theory_spec(path))
  raw$item_families[[1L]]$min_supported <- 0L
  jsonlite::write_json(raw, path, auto_unbox = TRUE, null = "null")
  session <- public_mock_session("chat")
  expect_error(SEMANTICA::semantica_run_theory("generate", theory = path, protocol_id = "test",
    generation_id = "test", seed = 1L, session = session, output_dir = file.path(root, "invalid")),
    "min_supported|slot")
  invalid <- function(theory, pattern) {
    jsonlite::write_json(theory,path,auto_unbox=TRUE,null="null")
    expect_error(SEMANTICA::semantica_run_theory("generate",theory=path,protocol_id="test",
      generation_id="test",seed=1L,session=session,output_dir=file.path(root,"invalid")),pattern)
  }
  wrong <- .tg_theory_json_payload(spec)
  wrong$domains[[1L]]$facets[[1L]]$indicators[[1L]]$response_process$expected_direction <- "unresolved"
  invalid(wrong,"Item-family scoring key requires a matching resolved response-process direction")
  wrong <- .tg_theory_json_payload(spec)
  wrong$item_families[[1L]]$indicator_id <- "U99"
  invalid(wrong,"indicator_id")
})

test_that("P07 P09 P10 genuine native preparation and both stage orders", {
  f <- public_native_fixture()
  root <- withr::local_tempdir()
  wf <- public_fixture_workflow(file.path(root,"fixture"), f)
  run <- SEMANTICA::semantica_run_theory
  expect_true(file.exists(wf$prepared$paths[["reference-embeddings.rds"]]))
  expect_error(run("prepare", resume = wf$review_first, embed_session = public_mock_session("embed"),
    output_dir = dirname(wf$review_first$paths[["workflow-state.rds"]])), "fresh")
  expect_error(public_select(wf$review_first, file.path(root,"no-preparation"), "not-ready", "exclude"), "both")
  expect_error(run("review", resume=wf$generated,
    content_evidence=wf$generated$paths[["review-worksheet-NOT-EVIDENCE.csv"]],
    output_dir=file.path(root,"worksheet-rejected")), "registered columns")
})

test_that("P11 P12 P13 real-pre-data registration stays deny-by-default and identity-bound", {
  f <- public_native_fixture()
  root <- withr::local_tempdir()
  s <- public_fixture_state(f, frozen = NULL)
  s <- SEMANTICA::semantica_run_theory("review", resume = s, content_evidence = NULL,
    output_dir = file.path(root, "empty"))
  strict <- public_select(s, file.path(root, "strict"), "strict", "exclude")
  expect_identical(strict$terminal_status, "blocked_missing_evidence")
  blocked <- public_select(s, file.path(root, "false"), "false", "allow_provisional")
  expect_identical(blocked$terminal_status, "blocked_diagnostic_permission")
  expect_null(blocked$result$native_result)
  absent <- public_select(s, file.path(root, "absent"), "absent", "allow_provisional",
    allow_internal_esem_computation = TRUE)
  expect_identical(absent$terminal_status, "blocked_diagnostic_permission")
  expect_match(absent$reason, "researcher-supplied")
  auth <- public_auth(s, "binding-test", "allow_provisional")
  dest <- file.path(root, "bad")
  expect_error(public_select(s, dest, "binding-test", "allow_provisional", internal_esem_authorization = auth),
    "explicit TRUE")
  attempt <- function(x) public_select(s, dest, "binding-test", "allow_provisional",
    allow_internal_esem_computation = TRUE, internal_esem_authorization = x)
  expect_error(attempt(list(registration = auth$registration)), "state_fingerprint")
  obsolete <- auth
  obsolete$state_fingerprint <- "another-state"
  expect_error(attempt(obsolete), "state_fingerprint")
  for (field in c("run_id", "pool_id", "prepared_fingerprint", "theory_fingerprint", "protocol_id",
       "unsupported_item_policy", "scope")) {
    wrong <- auth
    wrong$registration[[field]] <- "mismatched"
    expect_error(attempt(wrong), field)
  }
  missing_person <- auth
  missing_person$registration$researcher <- NULL
  expect_error(attempt(missing_person), "researcher")
  for (args in list(list(esem_weight=.5),stats::setNames(list(2L,3L),c("ants","ants"))))
    expect_error(SEMANTICA::semantica_run_theory("select",resume=s,selected_items=3L,
      selection_seed=1L,run_id="bad-override",unsupported_item_policy="allow_provisional",
      native_args=args,output_dir=dest),"forbidden native_args")
  expect_error(SEMANTICA::semantica_run_theory("select",resume=s,selected_items=3.5,
    selection_seed=1L,run_id="bad-quota",unsupported_item_policy="allow_provisional",
    output_dir=dest),"selected_items")
  expect_false(file.exists(dest))
  expect_identical(summary(s)$countable_candidate_support, 0L)
  expect_identical(summary(s)$empirical_validity, "not_established")
  expect_identical(summary(blocked)$evidence_status$representation$status, "unavailable")
  expect_null(summary(blocked)$internal_proxy_esem$final_fits_started)
  expect_true(any(grepl("blocked_diagnostic_permission",capture.output(print(blocked)),fixed=TRUE)))
})

test_that("P17 quota proof and wrapper-only failure forwarding do not publish a form", {
  f <- public_native_fixture()
  s <- public_fixture_state(f)
  root <- withr::local_tempdir()
  id <- "quota-test"
  auth <- public_auth(s, id, "exclude")
  real <- SEMANTICA::semantica_run_theory("select", resume = s,
    selected_items = 9L, selection_seed = 1L, run_id = id,
    unsupported_item_policy = "exclude", allow_internal_esem_computation = TRUE,
    internal_esem_authorization = auth, output_dir = file.path(root,"quota"))
  expect_identical(real$terminal_status, "proven_infeasible")
  expect_identical(real$result$audit$evidence_status$disposition, "blocked")
  expect_null(real$result$native_result)
  for (status in c("search_unresolved", "interrupted", "implementation_error")) {
    local_mocked_bindings(.tg_run_prepared = function(...) list(terminal_status = status,
      native_result = if (status == "implementation_error") list(best_items = "test-only"),
      audit = list(terminal = list(reason = "injected wrapper control"), native_result = list(best_items = "test-only"))),
      .package = "SEMANTICA")
    # This fixture freezes the identity after instrumenting the forwarding boundary.
    s <- public_fixture_state(f)
    out <- public_select(s, file.path(root,status), status, "exclude", allow_internal_esem_computation = TRUE,
      internal_esem_authorization = public_auth(s,status,"exclude"))
    expect_identical(out$terminal_status, status)
    expect_null(out$result$native_result)
    expect_false("selected-items.csv" %in% names(out$paths))
  }
})

test_that("P06 resealing a public shell cannot change native identities or stage commitments", {
  f <- public_native_fixture()
  root <- withr::local_tempdir()
  w <- public_fixture_workflow(file.path(root,"integrity"),f)
  erase <- function(s) {s$state_fingerprint <- .tg_public_fingerprint(s); s}
  run <- function(s) SEMANTICA::semantica_run_theory("review",resume=erase(s),
    content_evidence=NULL, output_dir=file.path(root,"denied"))
  bad <- w$generated
  bad$generation$candidates$item_text[1L] <- "Different wording"
  expect_error(run(bad), "Native generation")
  bad <- w$generated
  bad$generation$native_generation$items$slot_id[1L] <- bad$generation$native_generation$items$slot_id[2L]
  expect_error(run(bad), "Native generation")
  bad <- w$generated
  bad$generation$review_packet$scoring_key[1L] <- -bad$generation$review_packet$scoring_key[1L]
  expect_error(run(bad), "Native generation")
  bad <- w$generated
  bad$binding$spec$definition <- "Different"
  expect_error(run(bad), "changed")
  bad <- w$prepared
  bad$prepared_inputs$items$item_id[1L] <- "Other identity"
  expect_error(run(bad), "changed")
  for (original in list(w$supported,w$review_first)) {
    bad <- original
    bad$frozen_pool$candidates$item_text[1L] <- "Other bank"
    expect_error(run(bad), "original generation registry")
    bad <- original
    bad$frozen_pool$evidence_audit$rationale[1L] <- "Changed rationale"
    expect_error(run(bad), "Native review identities")
    bad <- original
    bad$frozen_pool <- w$empty$frozen_pool
    expect_error(run(bad), "stage commitments")
    bad <- original
    bad$stage_status$review <- "not_evaluated"
    expect_error(run(bad), "stage commitments")
  }
  bad <- w$generated
  bad$identity$implementation <- "another-derivative"
  expect_error(run(bad), "implementation identity")
  expect_false(file.exists(file.path(root,"denied")))
})

test_that("P07 transport faults stop preparation and invalid metadata dispatches no vectors", {
  f <- public_native_fixture()
  source <- public_fixture_state(f,prepared=NULL,frozen=NULL)
  root <- withr::local_tempdir()
  session <- public_mock_session("embed")
  run <- function(id, session) SEMANTICA::semantica_run_theory("prepare",resume=source,
    embed_session=session,output_dir=file.path(root,id))
  calls <- 0L
  fault <- "zero"
  local_mocked_bindings(.call_embed = function(session,texts) {
    calls <<- calls+1L
    if (fault == "zero") return(matrix(0,length(texts),ncol(f$prepared$embeddings)))
    at <- match(texts, f$pool$candidates$item_text)
    if (!anyNA(at)) return(f$prepared$embeddings[at,,drop=FALSE])
    if (fault == "reference") stop("Fixture reference endpoint unavailable")
    matrix(1,length(texts),ncol(f$prepared$embeddings)+1L)
  },.package="SEMANTICA")
  invalid <- session
  invalid$embed_url <- NULL
  expect_error(run("bad-session",invalid),"endpoint")
  invalid <- session
  invalid$embedding_task <- "raw"
  expect_error(run("bad-task",invalid),"Unsupported embedding task")
  expect_identical(calls,0L)
  for (id in c("zero","reference","dimension")) {
    fault <- id
    result <- run(id,session)
    expect_identical(result$terminal_status,"implementation_error")
    expect_null(result$prepared_inputs)
    expect_true(file.exists(result$paths[["stage-receipt.json"]]))
  }
  expect_equal(calls,5L)
})

test_that("P17 actual mandatory-minimum gate blocks an unenforceable requirement", {
  f <- fixture_canary_C03()
  input <- fixture_theory_native_run(f$bank,rep(.76,nrow(f$bank)),mandatory="G1")
  s <- public_fixture_state(input)
  result <- public_select(s,file.path(withr::local_tempdir(),"out"),"mandatory","exclude")
  expect_identical(result$terminal_status,"blocked_missing_specification")
  expect_null(result$result$native_result)
})


test_that("credential guards cover attributes and closure bytes", {
  secret <- "public-fixture-sensitive-value"
  attr_payload <- structure(list(), metadata = list(api_key = secret))
  expect_error(.tg_public_safe(attr_payload, character()), "credential fields")
  expect_error(.tg_public_safe(structure("ok", metadata = secret), secret), "session credential")
  holder <- eval(parse(text = "function() value", keep.source = FALSE),
    list2env(list(value = secret), parent = baseenv()))
  expect_error(.tg_public_safe(holder, secret), "session credential")
})
