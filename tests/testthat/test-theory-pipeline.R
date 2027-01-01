test_that("native final ESEM boundary creates a blocked receipt before native selection", {
  f <- fixture_theory_contract_inputs()
  contract <- .tg_bind_contract(f$binding, f$frozen, f$prepared, f$study, f$policy)
  native_calls <- 0L
  probe <- function(...) {
    native_calls <<- native_calls + 1L
    stop("Native run was unexpectedly called.")
  }
  formals(probe) <- formals(semantica_run_custom)
  local_mocked_bindings(semantica_run_custom = probe, .package = "SEMANTICA")
  dest <- file.path(withr::local_tempdir(), "run")
  args <- list(scale_name = "Fixture", scale_description = "Provider-free test",
    item_counts = semantica_item_count_config(selected = 3L))
  observed <- .tg_run_prepared(contract, f$prepared, args, "fixture-run", dest)
  expect_identical(native_calls, 0L)
  expect_identical(observed$terminal_status, "blocked_diagnostic_permission")
  expect_null(observed$native_result)
  expect_s3_class(observed$audit, "semantica_theory_audit")
  expect_identical(observed$audit$evidence_status$empirical_validity, "not_established")
  receipt <- jsonlite::read_json(file.path(dest, "terminal-status.json"), simplifyVector = TRUE)
  expect_identical(receipt$terminal_status, "blocked_diagnostic_permission")
  expect_true("native-result.rds" %in% receipt$unavailable)
  expect_true(file.exists(file.path(dest, "candidate-provenance.csv")))
  expect_identical(.tg_read_theory_spec(file.path(dest, "theory-specification.json"))$fingerprint,
    contract$theory_fingerprint)
  expect_error(.tg_run_prepared(contract, f$prepared, args, "fixture-run", dest),
    "new audit directory")
})

test_that("the preflight rejects overrides before attempting native selection", {
  f <- fixture_theory_contract_inputs()
  contract <- .tg_bind_contract(f$binding, f$frozen, f$prepared, f$study, f$policy)
  args <- list(validation_data = "forbidden fixture", study = list())
  dest <- file.path(withr::local_tempdir(), "run")
  expect_error(.tg_run_prepared(contract, f$prepared, args, "fixture-run", dest),
    "validation_data")
  expect_false(dir.exists(dest))
})

test_that("C01-D/C12: native prepared selection enforces substantive exclusions and records semantic loss", {
  refuse <- function(...) stop("Unexpected provider request")
  local_mocked_bindings(.call_chat = refuse, .call_embed = refuse,
    .semantica_perform_request = refuse, .package = "SEMANTICA")
  f <- fixture_canary_C03()
  extra <- data.frame(item_id = c("conflict", "low", paste0("extra", 1:7)), factor = "F1",
    Facet = "Control", indicator_id = c("conflict", "low", rep("G1", 7L)))
  bank <- rbind(f$bank, extra)
  strengths <- c(rep(.8, 7L), .96, .23, seq(.77, .83, length.out = 7L))
  x <- fixture_theory_native_run(bank, strengths, conflict = "conflict", retention = .1)
  contract <- .tg_bind_contract(x$binding, x$pool, x$prepared, x$study, x$policy)
  result <- .tg_run_prepared(contract, x$prepared, x$args, "native-conflict",
    file.path(withr::local_tempdir(), "receipt"))
  expect_identical(result$terminal_status, "completed_provisional")
  expect_true(any(result$audit$optimization_trace$stage == "search"))
  expect_false("conflict" %in% result$audit$optimization_membership$item_id)
  expect_false("conflict" %in% result$native_result$best_items)
  status <- result$audit$content_status
  expect_true(status$countable_support[status$item_id == "low"])
  trace <- result$audit$admission_trace
  expect_true(any(trace$item_id == "conflict" & trace$reason_code == "substantiated_conflict"))
  expect_true(any(trace$item_id == "low" & trace$stage == "native_admitted" &
    trace$evaluation_status == "fail" & is.na(trace$cutoff_value)))
  expect_identical(result$native_result$advanced$optimization$evaluation_telemetry$final_esem_fits_started, 1L)
  expect_identical(result$audit$evidence_status$empirical_validity, "not_established")
})

test_that("C03-C/D: the real retained archive and finalization preserve content-first under perturbed geometry", {
  refuse <- function(...) stop("Unexpected provider request")
  local_mocked_bindings(.call_chat = refuse, .call_embed = refuse,
    .semantica_perform_request = refuse, .package = "SEMANTICA")
  f <- fixture_canary_C03()
  for (i in 1:2) {
    relative <- if (i == 1L) c(.91, .33) else c(.33, .91)
    setup <- fixture_theory_native_run(f$bank, c(rep(.76, 5L), relative))
    setup$args$quality$initial_items <- f$form_A
    x <- .tg_bind_contract(setup$binding, setup$pool, setup$prepared, setup$study, setup$policy)
    run <- .tg_run_prepared(x, setup$prepared, setup$args, paste0("C03-", i),
      file.path(withr::local_tempdir(), paste0("archive-", i)))
    expect_identical(run$terminal_status, "completed_provisional")
    final <- run$native_result$best_items
    retained <- run$native_result$advanced$optimization$elite_archive_items
    expect_true(any(vapply(retained, setequal, FALSE, y = f$form_A)))
    expect_true(any(vapply(retained, setequal, FALSE, y = f$form_B)))
    expect_identical(oracle_content_preference(final, f$supported_indicator, f$form_length)$normalized_score, 1)
    expect_identical(run$audit$effective_configuration$effective_final_selection_mode, "scalar")
    expect_equal(run$audit$effective_configuration$effective_esem_search_weight, 0)
    expect_identical(run$audit$effective_configuration$effective_structural_authority, "descriptive")
  }
})

test_that("C03/M03: a geometry override in native finalization is detected and the real result is retained", {
  refuse <- function(...) stop("Unexpected provider request")
  f <- fixture_canary_C03()
  setup <- fixture_theory_native_run(f$bank, c(rep(.76, 5L), .91, .33))
  setup$args$quality$initial_items <- f$form_A
  contract <- .tg_bind_contract(setup$binding, setup$pool, setup$prepared, setup$study, setup$policy)
  original <- .semantica_make_archive_evaluator
  local_mocked_bindings(.call_chat = refuse, .call_embed = refuse,
    .semantica_make_archive_evaluator = function(context) {
      evaluate <- original(context)
      function(entry) {
        result <- evaluate(entry)
        if (is.finite(result$score) && !is.null(context$model_info$content_policy)) {
          ids <- context$item.vector[entry$vec == 1L]
          result$score <- if (setequal(ids, f$form_A)) .99 else .62
        }
        result
      }
    }, .package = "SEMANTICA")
  result <- .tg_run_prepared(contract, setup$prepared, setup$args, "C03-mutation",
    file.path(withr::local_tempdir(), "receipt"))
  expect_identical(result$terminal_status, "implementation_error")
  expect_setequal(result$native_result$best_items, f$form_A)
  expect_match(result$audit$terminal$reason, "native scores disagree")
})

test_that("C13: exact pair infeasibility and bounded failure have distinct native receipts", {
  refuse <- function(...) stop("Unexpected provider or ESEM execution")
  local_mocked_bindings(.call_chat = refuse, .call_embed = refuse, run_esem_on_matrix = refuse,
    .package = "SEMANTICA")
  f <- fixture_canary_C03()
  setup <- fixture_theory_native_run(f$bank, rep(.76, nrow(f$bank)))
  contract <- .tg_bind_contract(setup$binding, setup$pool, setup$prepared, setup$study, setup$policy)
  conflict <- data.frame(item_a = "a1", item_b = "a2",
    text_a = "Synthetic native fixture wording a1", text_b = "Synthetic native fixture wording a2",
    decision = "conflict", source = "human", reviewer = "simulated-reviewer",
    rationale = "Simulated pair forbids two items required by the F1 quota.")
  args <- setup$args
  args$quality$redundancy <- semantica_redundancy_policy(judgments = conflict, max_nodes = 1L)
  exhausted <- .tg_run_prepared(contract, setup$prepared, args, "pair-limit",
    file.path(withr::local_tempdir(), "receipt"))
  expect_identical(exhausted$terminal_status, "search_unresolved")
  expect_identical(exhausted$audit$evidence_status$feasibility$status, "search_unresolved")
  args$quality$redundancy <- semantica_redundancy_policy(judgments = conflict, max_nodes = 10L)
  exact <- .tg_run_prepared(contract, setup$prepared, args, "pair-exact",
    file.path(withr::local_tempdir(), "receipt"))
  expect_identical(exact$terminal_status, "proven_infeasible")
  expect_identical(exact$audit$evidence_status$feasibility$status, "proven_infeasible")
})

test_that("a mandatory indicator is enforced only when native facet minima entail it", {
  refuse <- function(...) stop("Unexpected provider request")
  local_mocked_bindings(.call_chat = refuse, .call_embed = refuse,
    .semantica_perform_request = refuse, .package = "SEMANTICA")
  f <- fixture_canary_C03()
  bank <- f$bank
  run <- function(bank, id) {
    setup <- fixture_theory_native_run(bank, rep(.76, nrow(bank)), mandatory = "G1")
    contract <- .tg_bind_contract(setup$binding, setup$pool, setup$prepared, setup$study, setup$policy)
    .tg_run_prepared(contract, setup$prepared, setup$args, id,
      file.path(withr::local_tempdir(), id))
  }
  unavailable <- run(bank, "unbound-mandatory")
  expect_identical(unavailable$terminal_status, "blocked_missing_specification")
  expect_null(unavailable$native_result)
  bank$indicator_id[bank$factor == "F1"] <- "G1"
  supported <- run(bank, "native-mandatory")
  expect_identical(supported$terminal_status, "completed_provisional")
  rows <- supported$audit$survival
  expect_identical(rows$n_selected_supported[rows$indicator_id == "G1"], 3L)
  expect_identical(rows$attainability_status[rows$indicator_id == "G1"], "attained")
})
