test_that("C13: feasibility evidence, terminal status and audit disposition agree", {
  refuse <- function(...) stop("Unexpected live provider request")
  classify <- .tg_native_failure_status
  failure <- NULL
  local_mocked_bindings(.call_chat = refuse, .call_embed = refuse, .semantica_perform_request = refuse,
    .tg_native_failure_status = function(error) {
      failure <<- error
      classify(error)
    }, .package = "SEMANTICA")
  f <- fixture_canary_C03()
  setup <- fixture_theory_native_run(f$bank, rep(.76, nrow(f$bank)))
  bind <- function(policy) .tg_bind_contract(setup$binding, setup$pool, setup$prepared, setup$study, policy)
  contract <- bind(setup$policy)
  conflict <- data.frame(item_a = "a1", item_b = "a2",
    text_a = "Synthetic native fixture wording a1", text_b = "Synthetic native fixture wording a2",
    decision = "conflict", source = "human", reviewer = "simulated-reviewer",
    rationale = "Simulated pair forbids two items required by the F1 quota.")
  forms <- oracle_theory_forms(f$bank, f$quotas)
  expect_true(length(forms) > 0L)
  expect_length(Filter(function(ids) !all(c("a1", "a2") %in% ids), forms), 0L)

  folder <- withr::local_tempdir()
  run <- function(id, args, bound = contract) {
    result <- .tg_run_prepared(bound, setup$prepared, args, id, file.path(folder, id))
    summary <- jsonlite::read_json(result$audit$paths[["evidence-status.json"]], simplifyVector = TRUE)
    terminal <- jsonlite::read_json(result$audit$paths[["terminal-status.json"]], simplifyVector = TRUE)
    expect_identical(summary$feasibility$status, result$audit$evidence_status$feasibility$status)
    expect_identical(summary$disposition, result$audit$evidence_status$disposition)
    expect_identical(terminal$terminal_status, result$terminal_status)
    result
  }
  args <- setup$args
  args$quality$redundancy <- semantica_redundancy_policy(judgments = conflict, max_nodes = 10L)
  exact <- run("exact-pair-proof", args)
  expect_identical(failure$feasibility$joint_duplicate_feasible, FALSE)
  args$quality$redundancy <- semantica_redundancy_policy(judgments = conflict, max_nodes = 1L)
  bounded <- run("bounded-pair-search", args)
  expect_s3_class(failure, "semantica_error_constraint_budget")
  expect_null(failure$feasibility$joint_duplicate_feasible)
  quota_args <- setup$args
  quota_args$item_counts <- semantica_item_count_config(selected = c(F1 = 4L, F2 = 3L))
  expect_equal(sum(setup$prepared$items$factor == "F1"), 3L)
  quota <- run("exact-quota-proof", quota_args)
  expect_match(quota$audit$terminal$reason, "fewer items than a registered domain quota", fixed = TRUE)
  positive <- run("legal-selection", setup$args)
  expect_true(any(vapply(forms, setequal, FALSE, y = positive$native_result$best_items)))
  policy <- setup$policy
  policy$allow_internal_esem_computation <- FALSE
  missing <- run("unassessed", setup$args, bind(policy))
  expect_null(missing$native_result)
  expect_null(missing$audit$terminal$effective_configuration)
  bare <- .tg_evidence_status(contract, NULL, exact$audit$survival,
    list(feasibility = "proven_infeasible"))

  rows <- rbind(do.call(rbind, lapply(list(exact, bounded, quota, positive, missing), function(x)
    data.frame(case = x$run_id, terminal_status = x$terminal_status,
      feasibility = x$audit$evidence_status$feasibility$status,
      disposition = x$audit$evidence_status$disposition))),
    data.frame(case = "unsubstantiated-proof-label", terminal_status = NA_character_,
      feasibility = bare$feasibility$status, disposition = bare$disposition))
  path <- Sys.getenv("SEMANTICA_REPORTING_CONTRACT_RECEIPT")
  if (nzchar(path)) utils::write.csv(rows, path, row.names = FALSE)

  expect_identical(rows$terminal_status, c("proven_infeasible", "search_unresolved", "proven_infeasible",
    "completed_provisional", "blocked_diagnostic_permission", NA_character_))
  expect_identical(rows$feasibility, c("proven_infeasible", "search_unresolved", "proven_infeasible",
    "feasible", "blocked", "not_evaluated"))
  expect_identical(rows$disposition, c("blocked", "defer_feasibility_unresolved", "blocked",
    "provisional_content_supported", "blocked", "defer_feasibility_unresolved"))
})
