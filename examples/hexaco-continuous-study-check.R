# Prepare a reviewable protocol without generation, embeddings or model fitting.
source("examples/hexaco-aco-weight-study.R", local = TRUE, encoding = "UTF-8")

hexaco_continuous_study_check <- function(output_dir = "simulation_results/aco_weights_continuous_v2", ...) {
  load_study()
  common <- study_arguments()
  stopifnot(identical(common$esem$score_mode, "continuous_balanced"),
    identical(common$quality$psychometric_guard_action, "report_only"),
    identical(common$quality$final_selection_mode, "scalar"),
    !common$quality$final_structure_repair,
    identical(common$fit_calibration$dfi_mode, "heuristic_semantic"),
    common$resources$cpu_cores == 1L)
  if (file.exists(file.path(output_dir, "design", "specification.rds")))
    stop("This helper prepares a NEW prospective directory; use the study runner to inspect/resume a frozen collection.")
  plan <- run_weight_study(output_dir = output_dir, ...)
  spec <- hexaco_runner_read(file.path(output_dir, "design", "prospective-specification.rds"))
  cat("Continuous study design checks passed. Read design/protocol.md. No experimental unit started.\n")
  invisible(spec)
}
