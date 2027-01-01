test_that("committed workflow checks stage-start semantics even when its hashes match", {
  state <- public_fixture_state(public_native_fixture(), frozen = NULL)
  out <- file.path(withr::local_tempdir(), "review")
  saved <- SEMANTICA::semantica_run_theory("review", resume = state,
    content_evidence = NULL, output_dir = out)
  path <- saved$paths[["workflow-state.rds"]]
  expect_identical(.tg_public_verify(path)$stage, "review")

  start <- file.path(out, "stage-start.json")
  jsonlite::write_json(list(stage = "prepare", status = "in_progress"), start, auto_unbox = TRUE)
  manifest_path <- file.path(out, "manifest.csv")
  manifest <- utils::read.csv(manifest_path, stringsAsFactors = FALSE)
  manifest$sha256[manifest$path == "stage-start.json"] <- .tg_public_sha256(start)
  .tg_write_utf8_csv(manifest, manifest_path)
  marker_path <- file.path(out, "commitment.json")
  marker <- jsonlite::read_json(marker_path)
  marker$manifest_sha256 <- .tg_public_sha256(manifest_path)
  jsonlite::write_json(marker, marker_path, auto_unbox = TRUE)

  expect_error(.tg_public_verify(path), "Workflow stage-start record and sealed stage differ.", fixed = TRUE)
})

test_that("staged RDS with a native protocol contradiction cannot be committed", {
  state <- public_fixture_state(public_native_fixture())
  state$protocol_id <- "intentional-fixture-contradiction"
  out <- withr::local_tempdir()
  .tg_public_json(list(stage = state$stage, status = "in_progress"),
    file.path(out, "stage-start.json"))
  expect_error(.tg_public_commit(state, out, character()),
    "Native theory and workflow identities differ.", fixed = TRUE)
  expect_false(file.exists(file.path(out, "commitment.json")))
  expect_false(file.exists(file.path(out, "workflow-state.rds")))
})
