.presentation_fixture <- function() {
  ids <- c("i2", "i1")
  structure(list(
    best_items = ids,
    selected_item_metadata = data.frame(ID = ids, Dimension = c("B", "A"),
      item = c("Synthetic wording two", "Synthetic wording one")),
    factor_assignment = c(i2 = "B", i1 = "A"),
    best_objective = .9,
    optimization = list(best_items = ids, best_objective = .8,
      proposal_objective_score = 0, search_objective_score = -2,
      final_guided_objective_score = NA_real_, pheromone_pressure = data.frame(iteration = 1L)),
    solution_history = list(list(stage = "semantic_iteration", sem_score = .2, total = .3)),
    run_config = list(interface = "semantica_run")),
    class = c("semantica_full_pipeline_result", "list"))
}

test_that("presentation aliases leave canonical and legacy results intact", {
  raw <- .presentation_fixture()
  before <- serialize(raw, NULL)
  fit <- .semantica_wrap_run_result(raw)
  expect_identical(names(fit), c("scale", "items", "diagnostics", "plots", "provenance", "advanced"))
  expect_identical(names(fit$diagnostics), c("review_flags", "fit_indices", "factor_review",
    "evidence_status", "presentation"))
  expect_identical(fit$advanced, raw)
  expect_identical(serialize(raw, NULL), before)
  expect_identical(semantica_view(fit, "raw"), raw)
  expect_identical(semantica_diagnostics(fit), semantica_diagnostics(raw))
  expect_identical(names(semantica_diagnostics(fit)),
    c("items", "factors", "representation", "selection", "esem", "pfa", "aco", "participant", "performance"))
  view <- fit$diagnostics$presentation$optimization
  expect_identical(view$best_recorded_objective_value, .8)
  expect_identical(view$selection_objective_value, NA_real_)
  expect_identical(view$proposal_objective_value, 0)
  expect_identical(view$search_objective_value, -2)
  expect_identical(view$search_concentration_diagnostics, raw$optimization$pheromone_pressure)
  expect_identical(fit[["optimization"]], raw$optimization)
  fit[["optimization"]] <- list(best_objective = Inf)
  expect_identical(fit$diagnostics$presentation$optimization$best_recorded_objective_value, Inf)
  expect_null(fit$diagnostics$presentation$optimization$proposal_objective_value)
})

test_that("compact output derives presentation for older facades", {
  old <- .semantica_wrap_run_result(.presentation_fixture())
  class_old <- class(old)
  old <- unclass(old)
  old$diagnostics$presentation <- NULL
  class(old) <- class_old
  out <- capture.output(print(semantica_view(old, "compact")))
  expect_true(any(grepl("Best recorded Selection Objective Value: 0.8000", out, fixed = TRUE)))
  expect_true(any(grepl("not reliability or validity coefficients", out, fixed = TRUE)))
  expect_null(old$diagnostics$presentation)
  p <- plot_fitness_evolution(old$advanced)
  expect_identical(p$labels$title, "Progress of the ACO Selection Search")
  expect_match(p$labels$subtitle, "Evidence Boundary:", fixed = TRUE)
  expect_false(any(vapply(p$layers, function(x) identical(x$aes_params$shape, 18), logical(1L))))
})

test_that("PFA plot strings from the baseline are preserved", {
  raw <- .presentation_fixture()
  raw$pfa_diagnostics <- list(available = TRUE, score = .8, recovery_score = .9,
    salience_score = .7, clarity_score = .6, extraction = "ml", rotation = "promax",
    loadings = matrix(c(.7, .1, .1, .7), nrow = 2,
      dimnames = list(raw$best_items, c("PF1", "PF2"))))
  p <- plot_pfa_diagnostics(raw)
  expect_identical(p$labels$title, "Sample-Free PFA Loading Map")
  expect_identical(p$labels$x, "Extracted PFA dimension")
  expect_identical(p$scales$get_scales("fill")$name, "PFA loading")
  expect_identical(p$labels$caption,
    "SEMANTICA | cosine-derived semantic correlation proxy | ml extraction, promax rotation")
  expect_true(startsWith(p$labels$subtitle,
    "Score 0.800 | recovery 0.900 | salience 0.700 | clarity 0.600\nEvidence Boundary:"))
})

test_that("response provenance and missing states remain distinct", {
  raw <- .presentation_fixture()
  read <- function(raw) .semantica_wrap_run_result(raw)$diagnostics$presentation
  expect_identical(read(raw)$participant_evidence$source, "not_assessed")
  raw$optimization$response_validation <- list(result = list())
  expect_identical(read(raw)$participant_evidence$source, "unknown")
  raw$response_assessment <- list(evidence_family = "synthetic_responses")
  expect_identical(read(raw)$participant_evidence$source, "synthetic")
  expect_null(read(raw)$participant_evidence$assessment)
  expect_identical(read(raw)$synthetic_evidence$assessment$evidence_family, "synthetic_responses")
  # Mock the native provenance token only. No participant rows or fits.
  raw$response_assessment$evidence_family <- "observed_responses"
  expect_identical(read(raw)$participant_evidence$source, "participant")
  expect_match(.semantica_present_state_v1("unavailable", "Metric"), "could not be assessed")
  expect_match(.semantica_present_state_v1("inactive", "Metric"), "is descriptive")
  expect_match(.semantica_present_state_v1("unknown", "Metric"), "not established")
})

test_that("objective components preserve values and leave missing readings unavailable", {
  p <- plot_score_radar(list(esem_result = list(score_decomp = list(
    cfi_s = 1.2, rmsea_s = -1, srmr_s = 0, ave_score = Inf))))
  expect_identical(p$data$score, c(1.2, -1, 0, NA_real_, NA_real_, NA_real_))
  expect_identical(p$data$score_label, c("1.200", "-1.000", "0.000", rep("Unavailable", 3L)))
})

test_that("stored result presentation never enters generation or estimation", {
  attempted <- 0L
  forbid <- function(...) {
    attempted <<- attempted + 1L
    stop("Unexpected computation from a stored-result view")
  }
  local_mocked_bindings(semantica_embed = forbid, semantica_generate_items = forbid,
    compute_pfa_diagnostics = forbid, run_esem_on_matrix = forbid, .package = "SEMANTICA")
  raw <- .presentation_fixture()
  raw$esem_result <- list(cfi = .96, ave = .24, htmt_max = 0, htmt_status = "unavailable")
  raw$active_cutoffs <- list(ave = .30)
  fit <- .semantica_wrap_run_result(raw)
  before <- get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  expect_s3_class(semantica_view(fit, "compact"), "semantica_result_view")
  expect_true(length(capture.output(print(semantica_view(fit, "compact")))) > 0L)
  plot <- plot_dfi_gauges(raw)
  expect_identical(plot$data$cutoff[plot$data$metric == "AVE"], .30)
  expect_true(is.na(plot$data$pass[plot$data$metric == "AVE"]))
  expect_true(is.na(plot$data$observed[plot$data$metric == "HTMT"]))
  expect_no_error(ggplot2::ggplot_build(plot))
  ids <- c("A1", "A2", "B1", "B2")
  raw$best_items <- ids
  raw$factor_assignment <- c(A1 = "A", A2 = "A", B1 = "B", B2 = "B")
  raw$eligible_items <- list(A = ids[1:2], B = ids[3:4])
  cosines <- matrix(.1, 4L, 4L, dimnames = list(ids, ids))
  diag(cosines) <- 1
  paths <- plot_esem_path_diagrams(raw, cosines, before_model = "proxy")
  expect_identical(paths$p10a$labels$title, "Candidate-pool semantic organization (descriptive proxy)")
  expect_identical(paths$p10b$labels$title, "Selected-form structural diagram unavailable")
  expect_identical(attempted, 0L)
  expect_identical(get0(".Random.seed", envir = .GlobalEnv, inherits = FALSE), before)
})
