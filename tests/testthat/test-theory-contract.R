test_that("prepared binding checks exact wording, pool seal and preparation identity", {
  f <- fixture_theory_contract_inputs()
  p <- f$prepared
  expect_true(.tg_verify_prepared_binding(p, f$binding, f$candidates, f$frozen$native_content_pool))
  changed <- f$candidates
  changed$item_text[1L] <- "Edited before preparation."
  stale <- semantica_prepare_inputs(changed, f$vectors, f$factors, f$refs)
  expect_error(.tg_verify_prepared_binding(stale, f$binding, f$candidates,
    f$frozen$native_content_pool), "wording")
  changed <- f$candidates
  changed$scoring_key[1L] <- -1L
  expect_error(.tg_verify_prepared_binding(p, f$binding, changed,
    f$frozen$native_content_pool), "candidate")
  contract <- .tg_bind_contract(f$binding, f$frozen, p, f$study, f$policy)
  expect_s3_class(contract, "semantica_theory_contract")
  expect_true(.tg_validate_contract(contract, p))
  expect_identical(.tg_native_study(contract)$selection_policy, "content_first")
  expect_true(.tg_native_study(contract)$provisional_reporting)
  fresh <- semantica_prepare_inputs(f$candidates, f$vectors, f$factors, f$refs,
    provenance = list(origin = "a new sealed preparation"))
  expect_error(.tg_validate_contract(contract, fresh), "identity")
  contract$candidate_status$countable_support[1L] <- FALSE
  expect_error(.tg_validate_contract(contract, p), "integrity")
})

test_that("companion registration fails closed on leaked evidence and missing scientific choices", {
  f <- fixture_theory_contract_inputs()
  study <- f$study
  study$reference_evidence <- "simulated held-out evidence"
  expect_error(.tg_bind_contract(f$binding, f$frozen, f$prepared, study, f$policy),
    "reference_evidence")
  policy <- f$policy
  policy$unsupported_item_policy <- NULL
  expect_error(.tg_bind_contract(f$binding, f$frozen, f$prepared, f$study, policy),
    "unsupported_item_policy")
  f$frozen$content_status$countable_support[1L] <- FALSE
  expect_error(.tg_bind_contract(f$binding, f$frozen, f$prepared, f$study, f$policy),
    "review")
})

test_that("internal ESEM authorization applies only to explicitly synthetic studies", {
  f <- fixture_theory_contract_inputs()
  f$policy$allow_internal_esem_computation <- TRUE
  expect_error(.tg_bind_contract(f$binding, f$frozen, f$prepared, f$study, f$policy),
    "synthetic fixtures")
  f$study$evidence_family <- "synthetic"
  accepted <- .tg_bind_contract(f$binding, f$frozen, f$prepared, f$study, f$policy)
  expect_true(accepted$policy$allow_internal_esem_computation)
})
