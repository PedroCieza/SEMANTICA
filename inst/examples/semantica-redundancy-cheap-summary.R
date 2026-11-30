# Shared reporting helper for the offline redundancy audit and its package test.
.src_result_diagnostics <- function(result) {
  fit <- result$esem_result
  events <- result$evaluation_telemetry$warning_events
  data.frame(selected_n = length(result$best_items),
    sampling_constraints_passed = isTRUE(result$sampling_constraints$feasible),
    semantic_score = result$semantic_score, semantic_loss_lower_is_better = result$semantic_index,
    companion_fit_state = if (is.null(fit)) "not_available" else if (isTRUE(fit$admissible))
      "admissible" else "no_admissible_solution",
    selected_fit_converged = isTRUE(fit$converged),
    solver_status = if (is.null(fit$solver_status)) "unavailable" else fit$solver_status,
    solver_attempts = length(fit$solver_records),
    structured_solver_warning_count = if (is.null(events)) NA_integer_ else nrow(events),
    automatic_exclusions = inherits(result$duplicate_cluster_id, "semantica_pair_constraints") &&
      isTRUE(result$duplicate_cluster_id$automatic))
}
