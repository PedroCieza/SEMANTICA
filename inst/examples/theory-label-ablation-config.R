tg_ablation_dry_run_config <- function() {
  conditions <- c("named_theory", "anonymized_theory", "minimal_label")
  list(conditions = conditions, replication_ids = "fixture-1",
    seeds = data.frame(replication_id = "fixture-1", condition = conditions,
      seed = c(101L, 102L, 103L)), scope = "synthetic_schedule")
}
