test_that("facet label values ignore item names while mismatches and ties remain distinct", {
  items <- data.frame(item_id = c("a1", "a2", "b1", "b2", "wrong", "tie"),
    factor = "A", Facet = c("Alpha", "Alpha", "Beta", "Beta", "Alpha", "Alpha"),
    item_text = paste("Synthetic wording", 1:6))
  E <- rbind(a1 = c(1, 0), a2 = c(.9, .1), b1 = c(0, 1), b2 = c(.1, .9),
    wrong = c(0, 1), tie = c(1, 1))
  blueprint <- list(A = list(description = "Domain A", facets = list(
    Alpha = list(description = "First facet"), Beta = list(description = "Second facet"))))
  local_mocked_bindings(semantica_embed = function(x, ...) {
    ids <- x$ref_id
    vectors <- if (all(grepl("^factor::", ids))) matrix(c(1, 1), 1) else diag(2)
    rownames(vectors) <- ids
    list(embeddings = vectors)
  }, .package = "SEMANTICA")
  out <- .semantica_definition_alignment(items, E, blueprint, embed_session = list(), cache = FALSE)$table
  expect_identical(out$semantica_facet_aligned, c(TRUE, TRUE, TRUE, TRUE, FALSE, NA))
  expect_equal(out$semantica_top_facet[1:5], c("Alpha", "Alpha", "Beta", "Beta", "Beta"))
  expect_true(is.na(out$semantica_top_facet[6]))
  expect_true(out$semantica_facet_clear_mismatch[5])
})

test_that("cheap result summaries expose structured failures independently of process completion", {
  env <- new.env(parent = globalenv())
  helper <- test_path("..", "..", "inst", "examples", "semantica-redundancy-cheap-summary.R")
  if (!file.exists(helper))
    helper <- system.file("examples", "semantica-redundancy-cheap-summary.R", package = "SEMANTICA", mustWork = TRUE)
  sys.source(helper, envir = env)
  result <- list(best_items = letters[1:4], semantic_score = .2, semantic_index = .8,
    sampling_constraints = list(feasible = TRUE), duplicate_cluster_id = setNames(rep(NA_character_, 4), letters[1:4]),
    esem_result = list(converged = FALSE, admissible = FALSE, solver_status = "converged_inadmissible",
      solver_records = list(list(), list(), list())),
    evaluation_telemetry = list(warning_events = data.frame(message = c("first", "third"))))
  summary <- env$.src_result_diagnostics(result)
  expect_identical(summary$companion_fit_state, "no_admissible_solution")
  expect_false(summary$selected_fit_converged)
  expect_equal(summary$solver_attempts, 3L)
  expect_equal(summary$structured_solver_warning_count, 2L)
  expect_true(summary$sampling_constraints_passed)
  expect_false(summary$automatic_exclusions)
  expect_equal(summary$semantic_loss_lower_is_better, 1 - summary$semantic_score)
  result$esem_result$converged <- result$esem_result$admissible <- TRUE
  expect_identical(env$.src_result_diagnostics(result)$companion_fit_state, "admissible")
})
