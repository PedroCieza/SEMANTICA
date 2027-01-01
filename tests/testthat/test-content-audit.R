test_that("C02/C12: survival counts the entire committed bank and attributes each first loss", {
  f <- fixture_theory_contract_inputs()
  status <- f$frozen$content_status
  status$countable_support[status$item_id == "C"] <- FALSE
  status$countable_support[status$item_id == "D"] <- FALSE
  stages <- list(run_id = "case-1", generated = LETTERS[1:6], reviewed = LETTERS[1:4],
    content_eligible = c("A", "B"), prepared = LETTERS[1:6], native_admitted = "A")
  out <- .tg_content_survival(f$binding$spec, f$candidates, status, stages, "A",
    list(status = "feasible"))
  expect_identical(out$n_generated_intended, c(3L, 3L))
  expect_identical(out$n_content_supported, c(2L, 0L))
  expect_identical(out$n_native_admitted_supported, c(1L, 0L))
  expect_identical(out$n_selected_supported, c(1L, 0L))
  expect_identical(out$coverage_deficit, c(0L, 1L))
  expect_identical(out$first_observed_loss_stage, c("content_supported", "content_supported"))
  stages$reviewed <- NULL
  out <- .tg_content_survival(f$binding$spec, f$candidates, status, stages, NULL, list())
  expect_identical(out$n_content_supported, c(NA_integer_, NA_integer_))
  expect_identical(out$n_selected_supported, c(NA_integer_, NA_integer_))
})

test_that("C04/C07/C11/C13/C14: outcome dimensions support provisional progress and uncertainty", {
  f <- fixture_theory_contract_inputs()
  contract <- .tg_bind_contract(f$binding, f$frozen, f$prepared, f$study, f$policy)
  stages <- list(run_id = "case-2", generated = LETTERS[1:6], reviewed = LETTERS[1:4],
    content_eligible = LETTERS[1:5], prepared = LETTERS[1:6], native_admitted = LETTERS[1:5])
  positive <- .tg_content_survival(f$binding$spec, f$candidates, f$frozen$content_status,
    stages, c("A", "C"), list(status = "feasible"))
  report <- .tg_evidence_status(contract, list(best_items = c("A", "C")), positive,
    list(status = "favorable", feasibility = "feasible"))
  expect_identical(report$disposition, "provisional_content_supported")
  expect_identical(report$empirical_validity, "not_established")
  expect_identical(report$representation$authority, "descriptive")
  expect_identical(report$participant_evidence, "unavailable")
  incomplete <- .tg_content_survival(f$binding$spec, f$candidates, f$frozen$content_status,
    stages, c("A", "E"), list(status = "feasible"))
  report <- .tg_evidence_status(contract, list(best_items = c("A", "E")), incomplete,
    list(status = "favorable", feasibility = "feasible"))
  expect_identical(report$content$status, "incomplete")
  expect_identical(report$representation$status, "favorable")
  expect_identical(report$disposition, "provisional_content_incomplete")
  report <- .tg_evidence_status(contract, NULL, incomplete,
    list(status = "off", feasibility = "search_unresolved"))
  expect_identical(report$feasibility$status, "search_unresolved")
  expect_identical(report$disposition, "defer_feasibility_unresolved")
})

test_that("C02 and C12: nominal coverage and stage losses reconcile across the committed indicator bank", {
  fixture <- function(n) {
    raw <- fixture_theory_spec()
    indicator <- raw$domains[[1L]]$facets[[1L]]$indicators[[1L]]
    facet <- raw$domains[[1L]]$facets[[1L]]
    family <- raw$item_families[[1L]]
    ids <- sprintf("I%02d", seq_len(n))
    raw$domains[[1L]]$facets <- lapply(seq_along(ids), function(i) {
      facet$facet_id <- facet$native_facet <- paste0("F", i)
      indicator$indicator_id <- ids[i]
      facet$indicators <- list(indicator)
      facet
    })
    raw$item_families <- lapply(ids, function(id) {
      family$family_id <- family$slot_id <- family$indicator_id <- id
      family$n_generate <- 1L
      family
    })
    raw$coverage_requirements <- lapply(ids, function(id)
      list(indicator_id = id, requirement = "target", minimum_selected = 1L))
    list(spec = .tg_validate_theory_spec(raw), candidates = data.frame(item_id = ids,
      requested_indicator_id = ids), ids = ids)
  }
  f <- fixture(4L)
  ids <- f$ids
  status <- data.frame(item_id = ids, countable_support = c(TRUE, TRUE, FALSE, FALSE))
  stages <- list(run_id = "C02", generated = ids, reviewed = ids, content_eligible = ids,
    prepared = ids, native_admitted = ids)
  four <- .tg_content_survival(f$spec, f$candidates, status, stages, ids, list())
  expect_equal(length(unique(four$facet_id[four$represented_generated])), 4L)
  expect_equal(sum(four$represented_selected), 2L)
  expect_equal(sum(four$coverage_deficit), 2L)

  f <- fixture(8L)
  ids <- f$ids
  status <- data.frame(item_id = ids, countable_support = seq_along(ids) <= 7L)
  stages <- list(run_id = "C12", generated = ids, reviewed = ids, content_eligible = ids,
    prepared = ids, native_guarded = ids[1:6], native_admitted = ids[1:5])
  eight <- .tg_content_survival(f$spec, f$candidates, status, stages, ids[1:4],
    list(feasible = TRUE, items = ids[1:5]))
  expect_identical(vapply(eight[c("represented_generated", "represented_supported",
    "represented_admitted", "represented_selected")], sum, 0L), c(
      represented_generated = 8L, represented_supported = 7L,
      represented_admitted = 5L, represented_selected = 4L))
  expect_identical(eight$first_observed_loss_stage[5:8],
    c("selected", "native_admitted", "native_guarded", "content_supported"))
  expect_identical(eight$attainability_status[5:7],
    c("certified_attainable", "certified_unattainable", "certified_unattainable"))
})

test_that("C04/C11: distinct planted mechanisms with identical observables yield identical limits", {
  f <- fixture_theory_contract_inputs()
  contract <- .tg_bind_contract(f$binding, f$frozen, f$prepared, f$study, f$policy)
  admissible <- LETTERS[1:4]
  stages <- list(run_id = "matched-observables", generated = LETTERS[1:6],
    reviewed = admissible, content_eligible = admissible, prepared = LETTERS[1:6],
    native_admitted = admissible)
  planted <- list(list(loading_process = "target", nuisance_loading = 0),
    list(loading_process = "competing", nuisance_loading = .9))
  worlds <- lapply(planted, function(hidden) list(observed = list(
    contract = contract, native_result = list(best_items = c("A", "C")),
    survival = .tg_content_survival(f$binding$spec, f$candidates, f$frozen$content_status,
      stages, c("A", "C"), list()), diagnostic_status = list(status = "favorable")),
    hidden = hidden))
  expect_false(identical(worlds[[1L]]$hidden, worlds[[2L]]$hidden))
  observations <- lapply(worlds, function(world) do.call(.tg_evidence_status, world$observed))
  expect_identical(observations[[1L]], observations[[2L]])
  expect_identical(observations[[1L]]$empirical_validity, "not_established")
  expect_identical(observations[[2L]]$specification$nuisance_effects, "not_established")
})
