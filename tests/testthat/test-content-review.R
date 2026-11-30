.content_fixture <- function() {
  ids <- letters[1:12]; loads <- matrix(0, 12, 2)
  loads[1:6, 1] <- .7; loads[7:12, 2] <- .7
  matrix <- tcrossprod(loads) + diag(.51, 12); dimnames(matrix) <- list(ids, ids)
  texts <- c("I finish tasks", "I keep commitments", "I follow plans", "I check my work",
    "I discuss organization", "I leave tasks unfinished", "I seek company", "I enjoy conversation",
    "I introduce myself", "I join group activities", "I discuss sociability", "I prefer solitude")
  metadata <- data.frame(ID = ids, Dimension = rep(c("A", "B"), each = 6), item_text = texts)
  review <- semantica_content_review(metadata, reviewer = "panel", rubric = "behavior-v1", source = "human")
  support <- c(1:4, 7:10); review$status[support] <- "supported"
  review$rationale[support] <- "Directly describes the intended behavior"
  list(matrix = matrix, metadata = metadata, counts = c(A = 4L, B = 4L), review = review,
    forms = list(supported = ids[support], other = ids[c(2:5, 8:11)]))
}

test_that("declared support is an optional hard requirement, not an inferred judgment", {
  f <- .content_fixture()
  forbidden <- function(...) stop("unexpected fit or draw")
  local_mocked_bindings(run_esem_on_matrix = forbidden, compute_pfa_diagnostics = forbidden,
    .semantica_sample_factor_items_feasible = forbidden, .package = "SEMANTICA")
  args <- list(cosine_sim_matrix = f$matrix, df = f$metadata, i.per.f = f$counts,
    solutions = f$forms, stage = "proposal", execute = TRUE, preaco_min_slack = 0L,
    content_review = f$review, content_requirement = "declared_supported")
  x <- do.call(semantica_audit_solutions, args)
  expect_identical(x$results$native_legal, c(TRUE, FALSE))
  expect_setequal(unlist(x$admission$eligible_items), f$forms$supported)
  expect_identical(x$content_review$requirement, "declared_supported")
  missing <- args; missing$content_review <- NULL
  e <- tryCatch(do.call(semantica_audit_solutions, missing), error = identity)
  expect_s3_class(e, "semantica_error_content_requirement_infeasible")
  expect_equal(unname(e$shortfall), c(4L, 4L))
  partial <- args; partial$content_review <- f$review[-1, ]
  expect_error(do.call(semantica_audit_solutions, partial),
    class = "semantica_error_content_requirement_infeasible")
  args$content_requirement <- "none"
  expect_true(all(do.call(semantica_audit_solutions, args)$results$native_legal))
})

test_that("the public pipeline rejects missing required review before generation", {
  f <- readRDS(test_path("fixtures", "benchmark-prepared-C01.rds"))
  local_mocked_bindings(.semantica_execute_pipeline = function(...) stop("Generation reached"),
    .package = "SEMANTICA")
  args <- f$arguments; args$content_requirement <- "declared_supported"
  args$checkpoint_dir <- NULL; args$verbose <- FALSE
  expect_error(do.call(semantica_run_custom, args), class = "semantica_error_content_requirement_infeasible")
})

test_that("support filtering cannot redefine facets or bypass global duplicate constraints", {
  f <- .content_fixture(); f$metadata$Facet <- rep(c("one", "two"), 6)
  review <- semantica_content_review(f$metadata, "panel", "v1", "human")
  review$status[seq(1, 12, 2)] <- "supported"; review$rationale <- "Declared behavior"
  expect_error(semantica_audit_solutions(f$matrix, f$metadata, c(A = 2L, B = 2L),
    list(example = c("a", "b", "g", "h")), stage = "proposal", execute = TRUE,
    content_review = review, content_requirement = "declared_supported", preaco_min_slack = 0L,
    facet_constraint_mode = "presence"), class = "semantica_error_content_requirement_infeasible")
  f$matrix["a", "g"] <- f$matrix["g", "a"] <- 1
  expect_error(semantica_audit_solutions(f$matrix, f$metadata[, names(f$metadata) != "Facet"], f$counts,
    f$forms, stage = "proposal", execute = TRUE, content_review = f$review,
    content_requirement = "declared_supported", preaco_min_slack = 0L),
    class = "semantica_error_content_requirement_infeasible")
})

test_that("review sheets bind identities and meaning while allowing CSV order and partial review", {
  f <- .content_fixture(); resolve <- .semantica_resolve_content_review
  x <- f$review[1:3, rev(names(f$review))]
  actual <- resolve(x, f$metadata)
  expect_equal(sum(actual$status == "supported"), 3L)
  expect_equal(sum(actual$status == "unreviewed"), 9L)
  for (field in c("item_text", "factor", "facet")) {
    changed <- f$review; changed[[field]][1] <- "changed"
    expect_error(resolve(changed, f$metadata), "changed")
  }
  changed <- f$review; changed$item_id[1] <- "unknown"
  expect_error(resolve(changed, f$metadata), "IDs")
  changed <- f$review; changed$status[1] <- "valid"
  expect_error(resolve(changed, f$metadata), "statuses")
  changed <- f$review; changed$rationale[1] <- ""
  expect_error(resolve(changed, f$metadata), "rationale")
  expect_error(resolve(f$review[, names(f$review) != "rationale"], f$metadata), "sheet")
  expect_error(semantica_content_review(f$metadata[, 1:2]), "actual wording")
  changed <- f$review; changed$scoring_key[1] <- "-1"
  expect_identical(resolve(changed, f$metadata)$status, f$review$status)
  changed$scoring_key[1] <- "reverse"
  expect_error(resolve(changed, f$metadata), "scoring_key")
  path <- tempfile(fileext = ".csv"); withr::defer(unlink(path))
  write.csv(semantica_content_review(f$metadata), path, row.names = FALSE)
  expect_identical(resolve(read.csv(path), f$metadata)$status, rep("unreviewed", 12L))
  write.csv(f$review, path, row.names = FALSE)
  expect_identical(resolve(read.csv(path), f$metadata)$status, f$review$status)
})

test_that("review callbacks see wording metadata only and preserve the caller RNG", {
  f <- .content_fixture(); f$metadata$hidden_truth <- FALSE
  withr::local_preserve_seed(); set.seed(601L); before <- .Random.seed
  calls <- 0L
  callback <- function(items) {
    calls <<- calls + 1L
    expect_identical(names(items), c("item_id", "item_text", "factor", "facet"))
    runif(10); f$review
  }
  x <- .semantica_resolve_content_review(callback, f$metadata)
  expect_identical(.Random.seed, before); expect_identical(calls, 1L)
  expect_identical(x$status, f$review$status)
})

test_that("native admission never restores content conflicts, including compatibility mode", {
  f <- .content_fixture()
  f$review$status[5] <- "conflict"; f$review$rationale[5] <- "Discussion topic is not behavior"
  x <- semantica_audit_solutions(f$matrix, f$metadata, f$counts, f$forms,
    stage = "proposal", execute = TRUE, content_review = f$review, seed = 246L, preaco_min_slack = 0L)
  expect_true(x$results$native_legal[1]); expect_false(x$results$native_legal[2])
  expect_false("e" %in% unlist(x$admission$eligible_items))
  expect_identical(x$content_review$witness$status, "proposal_only")
  expect_setequal(x$content_review$witness$items, f$forms$supported)
  f$review$status[1:3] <- "conflict"; f$review$rationale[1:3] <- "Confirmed mismatch"
  expect_error(semantica_audit_solutions(f$matrix, f$metadata, f$counts, f$forms,
    execute = TRUE, content_review = f$review, preaco_feasibility_action = "warn"),
    class = "semantica_error_content_review_infeasible")
})

test_that("unreviewed or ambiguous evidence changes qualification rather than inventing a score", {
  f <- .content_fixture()
  baseline <- semantica_audit_solutions(f$matrix, f$metadata, f$counts, f$forms,
    stage = "proposal", execute = TRUE, seed = 246L)
  review <- semantica_content_review(f$metadata)
  x <- semantica_audit_solutions(f$matrix, f$metadata, f$counts, f$forms,
    stage = "proposal", execute = TRUE, seed = 246L, content_review = review)
  expect_equal(x$results$proposal_score, baseline$results$proposal_score, tolerance = 1e-12)
  expect_identical(x$admission$eligible_items, baseline$admission$eligible_items)
  expect_true(all(x$results$content_review_status == "review_required"))
  expect_identical(x$content_review$witness$status, "insufficient_supported_items")
})

test_that("supported witness satisfies joint facet and global duplicate constraints without RNG", {
  f <- .content_fixture(); f$metadata$Facet <- rep(c("one", "two"), 6)
  f$review <- semantica_content_review(f$metadata, "panel", "v1", "human")
  f$review$status <- "supported"; f$review$rationale <- "Reviewed behavior"
  cluster <- setNames(rep(NA_character_, 12), f$metadata$ID); cluster[c("a", "g")] <- "same"
  withr::local_preserve_seed(); set.seed(602L); before <- .Random.seed
  x <- .semantica_content_witness(f$review, split(f$metadata$ID, f$metadata$Dimension),
    f$counts, cluster, setNames(f$metadata$Facet, f$metadata$ID),
    list(A = c("one", "two"), B = c("one", "two")), "balanced", 1L, 0L)
  expect_identical(.Random.seed, before)
  expect_length(x$items, 8L); expect_lte(sum(c("a", "g") %in% x$items), 1L)
  expect_equal(as.integer(table(f$metadata$Facet[match(x$items, f$metadata$ID)])), c(4L, 4L))
})

test_that("native ACO retains the witness and exposes incomplete content review honestly", {
  f <- .content_fixture()
  args <- list(cosine_sim_matrix = f$matrix, df = f$metadata, i.per.f = f$counts,
    semantic_esem_score_mode = "continuous_balanced", dfi_mode = "heuristic_semantic",
    psychometric_guard_action = "report_only", elite_multicriteria_rerank = FALSE,
    final_structure_repair = FALSE, dfi_warmup_iters = 0L, semantic_n_sensitivity = FALSE,
    validation_n_diagnostic = FALSE, final_dfi_recalibrate = FALSE, final_dddfi = FALSE,
    final_equivtest = FALSE, use_parallel = FALSE, verbose = FALSE, seed = 246L,
    ants = 1L, max.iter = 1L, max_total_iter = 1L, max_esem_fits = 1L,
    content_review = f$review, rotation = "oblimin")
  x <- do.call(ACO_with_ESEM, args)
  expect_setequal(x$content_review$witness$items, f$forms$supported)
  expect_true(is.finite(x$content_review$witness$final_score))
  expect_equal(x$content_review$witness$objective_gap_lower_bound, 0)
  expect_true(any(vapply(x$elite_archive, function(e) isTRUE(e$protected), logical(1))))
  # Retained initialization candidates can beat the protected witness. The
  # selected form must keep its actual review status, not inherit the witness's.
  selected_review <- f$review$status[match(x$best_items, f$review$item_id)]
  expect_gte(x$objective_context$value, x$content_review$witness$final_score)
  expect_identical(x$content_review$status, if (all(selected_review == "supported"))
    "selected_content_supported" else "content_review_required")
  item_review <- semantica_item_review(x)
  expect_identical(item_review$item_id, x$best_items)
  expect_identical(item_review$review_status, selected_review)
  expect_identical(x$policy_qualification$status, "not_externally_calibrated")
  evidence <- semantica_evidence_status(x)
  expect_false(evidence$participant_based[evidence$evidence == "declared_item_content_review"])
  f$review$status[1] <- "ambiguous"
  state <- .semantica_content_review_result(f$review, x$optimization$eligible_items %||% list(), f$forms$supported)
  expect_identical(state$status, "content_review_required")
})

test_that("the public custom pipeline resolves a review callback once before ACO", {
  f <- readRDS(test_path("fixtures", "benchmark-prepared-C01.rds"))
  p <- semantica_prepare_inputs(f$selection$items, f$selection$embeddings,
    f$task$factors, f$selection$references)
  calls <- 0L; captured <- NULL
  callback <- function(items) { calls <<- calls + 1L; semantica_content_review(items) }
  local_mocked_bindings(ACO_with_ESEM = function(..., content_review = NULL) {
    captured <<- content_review; stop("review received")
  }, .package = "SEMANTICA")
  args <- f$arguments; args$prepared_inputs <- p; args$content_review <- callback
  args$checkpoint_dir <- NULL; args$verbose <- FALSE
  expect_error(do.call(semantica_run_custom, args), "review received")
  expect_identical(calls, 1L); expect_s3_class(captured, "data.frame")
})

test_that("semantic contrast checks retain reversals, ties and unavailable evidence", {
  vectors <- rbind(task = c(1, 0), behavior = c(.9, .1), topic = c(0, 1))
  contrasts <- data.frame(anchor = rep("task", 4),
    closer = c("behavior", "topic", "behavior", "missing"),
    farther = c("topic", "behavior", "behavior", "topic"),
    capability = "behavior versus topic")
  x <- semantica_check_semantic_contrasts(vectors, contrasts)
  expect_identical(x$status, c("expected_order", "reversed_order", "numerical_tie", "unavailable"))
  expect_identical(x$capability, contrasts$capability)
  expect_true(is.na(x$margin[4]))
  expect_match(attr(x, "evidence_scope"), "not participant validation")
  expect_error(semantica_check_semantic_contrasts(vectors * 0, contrasts), "non-zero")
  expect_error(semantica_check_semantic_contrasts(vectors, contrasts[, -1]), "require")
})

test_that("the simple interface forwards the review without requesting providers", {
  captured <- NULL
  local_mocked_bindings(semantica_run_custom = function(...) {
    captured <<- list(...); stop("configuration captured")
  }, .package = "SEMANTICA")
  review <- function(items) semantica_content_review(items)
  expect_error(semantica_run("Example", "Behavioral traits", list(A = "Persistence", B = "Sociability"),
    llm = list(backend = "ollama", chat_model = "chat", embed_model = "embed"),
    verbose = FALSE, content_review = review), "configuration captured")
  expect_identical(captured$content_review, review)
})
