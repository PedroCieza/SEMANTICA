test_that("real pre-data finalization requires a matching registration and preserves missing evidence", {
  refuse <- function(...) stop("Unexpected provider request")
  local_mocked_bindings(.call_chat = refuse, .call_embed = refuse,
    .semantica_perform_request = refuse, .package = "SEMANTICA")
  bank <- fixture_canary_C03()$bank
  # A test-only bank exercises the real-pre-data interface. It supplies no reviewer evidence.
  x <- fixture_theory_native_run(bank, rep(.8, nrow(bank)))
  pool <- x$pool$native_content_pool
  items <- pool$candidates[c("item_id", "slot_id", "item_text")]
  ledger <- x$pool$evidence_audit[integer(), .tg_evidence_fields()]
  evidence <- .tg_validate_content_evidence(ledger, x$pool$candidates, x$binding)
  frozen <- .tg_freeze_content_pool(x$binding, items, evidence, pool$generation_id)
  x$study$evidence_family <- "real_pre_data"
  x$policy$unsupported_item_policy <- "allow_provisional"
  x$policy$allow_internal_esem_computation <- NULL
  bind <- function(policy) .tg_bind_contract(x$binding, frozen, x$prepared, x$study, policy)
  dest <- withr::local_tempdir()
  x$args$checkpoint_dir <- NULL
  x$args$checkpoint_on_exit <- FALSE
  run <- function(policy, id) .tg_run_prepared(bind(policy), x$prepared, x$args, id,
    file.path(dest, id))
  blocked <- run(x$policy, "blocked")
  expect_identical(blocked$terminal_status, "blocked_diagnostic_permission")
  expect_null(blocked$native_result)

  policy <- x$policy
  policy$allow_internal_esem_computation <- TRUE
  expect_error(bind(policy), "registration")
  policy$real_internal_esem_authorization <- list(
    authorization_id = "test-only-01", researcher = "Test fixture",
    scope = "descriptive_internal_semantic_proxy_esem", run_id = "authorized",
    protocol_id = x$binding$protocol_id, theory_fingerprint = x$binding$spec$fingerprint,
    prepared_fingerprint = x$prepared$fingerprint, pool_id = frozen$native_content_pool$id,
    unsupported_item_policy = "allow_provisional")
  stale <- policy
  stale$real_internal_esem_authorization$prepared_fingerprint <- "stale"
  expect_error(bind(stale), "prepared_fingerprint")
  expect_error(run(policy, "wrong-run"), "run_id")
  expect_false(dir.exists(file.path(dest, "wrong-run")))
  expect_error(do.call(semantica_run_custom, c(x$args, list(
    factors = x$prepared$factors, prepared_inputs = x$prepared,
    study = .tg_native_study(bind(policy))))), "registration")
  strict <- policy
  strict$unsupported_item_policy <- "exclude"
  strict$real_internal_esem_authorization$run_id <- "strict"
  strict$real_internal_esem_authorization$unsupported_item_policy <- "exclude"
  excluded <- run(strict, "strict")
  expect_identical(excluded$terminal_status, "blocked_missing_evidence")
  expect_null(excluded$native_result)
  expect_identical(excluded$audit$terminal$internal_esem$execution, "not_dispatched")

  result <- run(policy, "authorized")
  expect_identical(result$terminal_status, "completed_no_supported_form")
  expect_identical(result$native_result$study$evidence_family, "real_pre_data")
  expect_equal(nrow(result$audit$evidence_ledger), 0L)
  expect_true(all(result$audit$content_status$content_status == "unreviewed"))
  expect_false(any(result$audit$content_status$countable_support))
  expect_length(result$audit$evidence_status$content$supported_items, 0L)
  expect_length(result$audit$evidence_status$content$represented_indicators, 0L)
  expect_identical(result$audit$evidence_status$disposition, "defer_insufficient_evidence")
  expect_identical(result$audit$evidence_status$participant_evidence, "unavailable")
  expect_identical(result$audit$evidence_status$empirical_validity, "not_established")
  opt <- result$native_result$advanced$optimization
  expect_equal(opt$best_objective, 0)
  expect_equal(result$audit$effective_configuration$effective_pfa_objective_weight, 0)
  expect_false(result$audit$effective_configuration$effective_search_esem)
  expect_false(result$audit$effective_configuration$effective_final_structure_repair)
  expect_setequal(result$native_result$best_items, opt$elite_archive_items[[1L]])
  receipt <- jsonlite::read_json(file.path(dest, "authorized", "terminal-status.json"))
  expect_identical(receipt$internal_esem$authorization$authorization_id, "test-only-01")
  expect_identical(receipt$internal_esem$execution, "attempted")
  expect_equal(receipt$internal_esem$final_fits_started, 1L)
  expect_equal(receipt$internal_esem$archive_fits_started, 0L)
  expect_equal(receipt$internal_esem$search_fits_started, 0L)
  expect_equal(receipt$internal_esem$dfi_fits_started, 0L)
  expect_identical(receipt$internal_esem$events[[1L]]$stage, "final")
})
