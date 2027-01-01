test_that("U01: blueprint mappings must exist in their declared factor", {
  raw <- fixture_theory_spec()
  factors <- fixture_theory_blueprint()
  expect_true(.tg_validate_native_mapping(.tg_validate_theory_spec(raw), factors))
  raw$domains[[1L]]$facets[[1L]]$native_facet <- "AbsentFacet"
  expect_error(.tg_validate_native_mapping(.tg_validate_theory_spec(raw), factors), "facet")
})

test_that("U02: response processes and schema fields are mandatory", {
  raw <- fixture_theory_spec()
  raw$domains[[1L]]$facets[[1L]]$indicators[[1L]]$response_process <- NULL
  expect_error(.tg_validate_theory_spec(raw), "response_process")
  raw <- fixture_theory_spec()
  raw$extra <- "unknown"
  expect_error(.tg_validate_theory_spec(raw), "extra")
  raw <- fixture_theory_spec()
  raw$schema_version <- 2L
  expect_error(.tg_validate_theory_spec(raw), "schema_version")
})

test_that("U03: scientific fields change the fingerprint and field order does not", {
  raw <- fixture_theory_spec()
  original <- .tg_validate_theory_spec(raw)
  expect_s3_class(original, "semantica_theory_spec")
  expect_identical(.tg_theory_fingerprint(original), original$fingerprint)
  expect_identical(.tg_validate_theory_spec(raw[rev(names(raw))])$fingerprint, original$fingerprint)
  for (field in c("definition", "behavioral_manifestation")) {
    changed <- raw
    changed$domains[[1L]]$facets[[1L]]$indicators[[1L]][[field]] <- "Changed scientific content."
    expect_false(identical(.tg_validate_theory_spec(changed)$fingerprint, original$fingerprint))
  }
  original$population <- "Changed population"
  expect_error(.tg_build_native_slots(original), "changed")
})

test_that("U04: duplicate identifiers and invalid references or directions are rejected", {
  raw <- fixture_theory_spec()
  duplicate <- raw
  duplicate$item_families[[2L]] <- raw$item_families[[1L]]
  expect_error(.tg_validate_theory_spec(duplicate), "family_id")
  wrong <- raw
  wrong$item_families[[1L]]$context_id <- "OTHER"
  expect_error(.tg_validate_theory_spec(wrong), "context")
  wrong <- raw
  wrong$domains[[1L]]$facets[[1L]]$indicators[[1L]]$source_ids <- list("MISSING")
  expect_error(.tg_validate_theory_spec(wrong), "source")
  wrong <- raw
  wrong$domains[[1L]]$facets[[1L]]$indicators[[1L]]$response_process$expected_direction <- "unresolved"
  expect_error(.tg_validate_theory_spec(wrong), "direction")
  wrong <- raw
  wrong$item_families[[1L]]$scoring_key <- -1L
  expect_error(.tg_validate_theory_spec(wrong), "direction")
})

test_that("U05: fixture imports with explicit unresolved assumptions and native slot types", {
  path <- system.file("extdata", "theory-specification.json", package = "SEMANTICA",
    mustWork = TRUE)
  spec <- .tg_read_theory_spec(path)
  expect_identical(spec$unresolved_assumptions, "The proposed response mechanism is untested.")
  expect_identical(spec$empirical_status, "not_established")
  expect_identical(.tg_build_native_slots(spec), data.frame(
    slot_id = "S01", factor = "SyntheticDomain", Facet = "SyntheticFacet",
    indicator_id = "I01", context_id = "CTX01", instruction = "Express emotional reassurance seeking.",
    scoring_key = 1L, n_generate = 4L, min_supported = 1L))
})

test_that("U06: numerical allocations and native incompatibilities fail explicitly", {
  f <- fixture_theory_bank()
  bad <- f$spec
  bad$item_families[[1L]]$min_supported <- 5L
  expect_error(.tg_validate_theory_spec(bad), "min_supported")
  bad <- f$spec
  bad$item_families[[1L]]$n_generate <- 1.5
  expect_error(.tg_validate_theory_spec(bad), "n_generate")
  valid <- .tg_build_theory_binding(.tg_validate_theory_spec(f$spec), f$factors, f$protocol_id)
  expect_s3_class(valid, "semantica_theory_binding")
  expect_s3_class(valid$native_spec, "semantica_measurement_spec")
  expect_identical(valid$protocol_id, f$protocol_id)
  f$spec$item_families[[1L]]$min_supported <- 0L
  spec <- .tg_validate_theory_spec(f$spec)
  expect_identical(.tg_build_native_slots(spec)$min_supported[[1L]], 0L)
  expect_error(.tg_build_theory_binding(spec, f$factors, f$protocol_id), "native.*min_supported")
})
