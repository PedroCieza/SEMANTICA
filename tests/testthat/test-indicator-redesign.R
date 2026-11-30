.indicator_fixture <- function() {
  native <- readRDS(test_path("fixtures", "benchmark-prepared-C01.rds"))
  items <- native$selection$items
  slots <- unique(items[c("factor", "Facet")])
  slots$slot_id <- paste(slots$factor, slots$Facet, sep = "-")
  slots$indicator_id <- slots$slot_id
  slots$context_id <- "everyday"
  slots$instruction <- "Describe the prespecified behavior."
  slots$scoring_key <- 1L
  slots$n_generate <- 2L
  slots$min_supported <- 1L
  spec <- .redesign_spec(native$task$factors, slots, "Adults", "Spanish", "Frequency")
  items$slot_id <- paste(items$factor, items$Facet, sep = "-")
  packet <- .redesign_review_packet(spec, items)
  ratings <- data.frame(
    review_key = rep(packet$review_key, 2L),
    reviewer = rep(c("reviewer-1", "reviewer-2"), each = nrow(items)),
    source = "human", status = "supported", rationale = "Synthetic fixture."
  )
  list(native = native, spec = spec, items = items, packet = packet, ratings = ratings)
}

test_that("review binding survives serialization and exposes disagreement and duplicates", {
  x <- .indicator_fixture()
  ratings <- x$ratings
  first <- which(ratings$review_key == x$packet$review_key[1L])
  ratings$status[first[1L]] <- "conflict"
  second <- ratings$review_key == x$packet$review_key[2L]
  ratings$source[second] <- "model"
  pool <- .redesign_freeze_pool(x$spec, x$items, ratings, "rubric", "generation")
  expect_identical(pool$readiness, "ready")
  expect_identical(pool$candidates$status[1:2], c("ambiguous", "unreviewed"))
  expect_false(any(x$items$item_id[1:2] %in% pool$eligible_ids))
  path <- tempfile()
  saveRDS(pool, path)
  expect_identical(.redesign_verify(readRDS(path), "semantica_candidate_pool"), pool)
  pool$candidates$item_text[1L] <- "Edited"
  expect_error(.redesign_verify(pool, "semantica_candidate_pool"), "changed")
  expect_error(.redesign_freeze_pool(x$spec, pool$candidates, ratings, "rubric", "generation"),
               "stale")

  items <- x$items
  row <- which(items$slot_id != items$slot_id[1L])[1L]
  items$item_text[row] <- items$item_text[1L]
  changed <- .redesign_review_packet(x$spec, items)$review_key[row]
  ratings <- x$ratings
  ratings$review_key[ratings$review_key == x$packet$review_key[row]] <- changed
  duplicate_pool <- .redesign_freeze_pool(x$spec, items, ratings, "rubric", "generation")
  expect_identical(duplicate_pool$candidates$eligibility[c(1L, row)],
                   rep("cross_slot_exact_copy", 2L))
  none <- .redesign_freeze_pool(x$spec, items[FALSE, ], ratings[FALSE, ], "rubric", "empty")
  expect_identical(.redesign_select(none, c(F01 = 4L, F02 = 4L))$status, "content_incomplete")
})

test_that("indicator generation preserves native accounting and checkpoints incomplete slots", {
  x <- .indicator_fixture()
  state <- new.env(parent = emptyenv())
  state$requests <- character()
  state$checkpoints <- list()
  local_mocked_bindings(
    .call_chat = function(session, messages, ...) {
      state$requests <- c(state$requests, messages[[1L]]$content)
      if (length(state$requests) == 2L) stop("synthetic provider failure")
      paste("1. I check the calendar before scheduling an appointment.",
            "2. When a deadline approaches, I write down separate milestones.", sep = "\n")
    },
    .package = "SEMANTICA"
  )
  session <- structure(list(backend = "ollama", protocol = "ollama", chat_model = "mock"),
                       class = "semantica_session")
  generated <- .redesign_generate(x$spec, session, "Synthetic", "Test generation",
    run_id = "run-1", seed = 1L, arm = "indicator", slot_ids = x$spec$slots$slot_id[1:2],
    checkpoint = function(record) {
      state$checkpoints[[record$slot_id]] <- record
    })
  expect_length(state$requests, 2L)
  expect_true(all(grepl("prespecified behavior", state$requests, fixed = TRUE)))
  expect_identical(vapply(generated$slots, `[[`, character(1L), "status"),
                   c("completed", "incomplete"))
  expect_identical(unname(state$checkpoints), generated$slots)
  expect_equal(nrow(generated$items), 2L)
  expect_length(generated$slots[[2L]]$audit$response_archive, 1L)
})

test_that("selection identities are stable while integrity covers diagnostic telemetry", {
  payload <- list(schema = 2L, status = "candidate_returned", pool_id = "pool",
    selected_ids = c("item1", "item2"),
    telemetry = list(events = data.frame(elapsed_seconds = 0.1)))
  first <- .redesign_seal_selection(payload)
  payload$telemetry <- list(events = data.frame(elapsed_seconds = 0.2),
    extra_diagnostic = "runtime context")
  replay <- .redesign_seal_selection(payload)
  expect_identical(replay$id, first$id)
  expect_false(identical(replay$checksum, first$checksum))
  expect_identical(.redesign_verify_selection(replay), replay)

  tampered <- first
  tampered$telemetry <- replay$telemetry
  expect_error(.redesign_verify_selection(tampered), "changed")
  payload$selected_ids <- c("item1", "item3")
  expect_false(identical(.redesign_seal_selection(payload)$id, first$id))
})

test_that("qualified selection uses prepared inputs and keeps response evidence separate", {
  x <- .indicator_fixture()
  pool <- .redesign_freeze_pool(x$spec, x$items, x$ratings, "rubric", "generation")
  counts <- x$native$arguments$item_counts$selected
  expect_identical(.redesign_select(pool, counts)$status, "representation_unavailable")
  expect_identical(.redesign_select(pool, counts - 1L)$status, "content_constraints_infeasible")

  vectors <- x$native$selection$embeddings
  wording <- stats::setNames(x$items$item_text, x$items$item_id)
  refs <- x$native$selection$references
  stale <- wording
  stale[1L] <- "Edited"
  expect_error(.redesign_prepare(pool, vectors, stale, refs, "recorded", "v1", "cosine"),
               "wording")
  repr <- .redesign_prepare(pool, vectors, wording, refs, "recorded", "v1", "cosine")
  expect_false("indicator_id" %in% names(repr$inputs$items))
  opts <- x$native$arguments[c("ants", "max_total_iter", "max_esem_fits", "esem", "pfa",
    "fit_calibration", "diagnostics", "esem_failure_policy", "uncalibrated_esem_policy",
    "esem_weight", "run_esem_during_search", "plots")]
  opts$seed <- 401L
  opts$resources <- semantica_resource_config(cpu_cores = 1L)
  policy <- .redesign_policy(opts)
  decision <- list(representation_id = repr$id, policy_id = policy$id, counts = counts,
    protocol_id = "qualification", evidence_id = "synthetic-fixture",
    scope = "native_proxy_selection", status = "limited")
  expect_identical(.redesign_select(pool, counts, repr, decision, policy)$status,
                   "representation_deferred")
  altered <- decision
  altered$policy_id <- "other policy"
  expect_error(.redesign_select(pool, counts, repr, altered, policy), "scoped")

  local_mocked_bindings(
    .call_chat = function(...) stop("Unexpected chat request"),
    semantica_embed = function(...) stop("Unexpected embedding request"),
    .package = "SEMANTICA"
  )
  decision$status <- "qualified"
  result <- .redesign_select(pool, counts, repr, decision, policy)
  expect_identical(result$status, "candidate_returned")
  expect_length(result$selected_ids, sum(counts))
  expect_identical(result$response_status, "unavailable")
  correlation <- diag(length(result$selected_ids))
  dimnames(correlation) <- rep(list(result$selected_ids), 2L)
  score <- .redesign_assess_response(result, pool, correlation, wording, "reference", .70, .85)
  expect_identical(score$selection_id, result$id)
  expect_identical(score$observed$evidence_source, "declared_response_correlations")
  expect_identical(result$response_status, "unavailable")

  legacy_payload <- unclass(result)
  legacy_payload[c("id", "checksum")] <- NULL
  legacy_payload$schema <- 1L
  legacy <- .redesign_seal(legacy_payload, "semantica_selection_artifact")
  legacy_score <- .redesign_assess_response(legacy, pool, correlation, wording, "reference", .70, .85)
  expect_identical(legacy_score$selection_id, legacy$id)
  expect_identical(legacy_score$observed, score$observed)
})
