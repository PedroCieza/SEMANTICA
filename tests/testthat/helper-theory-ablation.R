fixture_c06_runner <- function() {
  runner <- new.env()
  sys.source(testthat::test_path("..", "..", "examples", "theory-label-ablation-runner.R"), runner)
  sys.source(testthat::test_path("..", "..", "examples", "theory-label-ablation-config.R"), runner)
  runner
}

fixture_c06_binding <- function(tag = NULL) {
  f <- fixture_theory_bank()
  reassurance <- f$spec$domains[[1L]]$facets[[1L]]$indicators[[1L]]
  reassurance$definition <- "Asking another person for emotional reassurance during distress."
  reassurance$required_content <- c("Emotional distress", "Request for emotional reassurance")
  reassurance$excluded_content <- "Asking only for practical or technical help."
  respite <- f$spec$domains[[2L]]$facets[[1L]]$indicators[[1L]]
  respite$definition <- "Taking a deliberate break from a demanding activity to recover."
  respite$behavioral_manifestation <- "Pausing demanding work in order to recover."
  respite$required_content <- c("Demanding activity", "Intentional break for recovery")
  respite$excluded_content <- "Switching directly to a different demanding activity."
  f$spec$domains[[1L]]$facets[[1L]]$indicators <- list(reassurance)
  f$spec$domains[[2L]]$facets[[1L]]$indicators <- list(respite)
  f$spec$item_families[[2L]]$instruction <- "Describe an intentional recovery break."
  if (!is.null(tag)) f$spec$item_families[[1L]]$instruction <- tag
  .tg_build_theory_binding(.tg_validate_theory_spec(f$spec), f$factors, "c06-synthetic-rubric")
}

fixture_c06_ledger <- function(candidates, severity, adjudicated, prefix, protocol) {
  rows <- candidates
  rows$review_id <- paste0(prefix, "-", seq_len(nrow(rows)))
  rows$protocol_id <- rep(protocol, nrow(rows))
  rows$adjudicated_indicator_id <- adjudicated
  rows$reviewer_id <- rep("registered-synthetic-reference", nrow(rows))
  rows$evidence_source_type <- rep("synthetic_fixture", nrow(rows))
  rows$review_role <- rep("evaluation", nrow(rows))
  rows$status <- severity
  rows$rival_construct_id <- rep(NA_character_, nrow(rows))
  rows$exclusion_rule_id <- rep(NA_character_, nrow(rows))
  rows$rationale <- rep("Prospectively planted outcome under the common synthetic rubric.", nrow(rows))
  rows[.tg_evidence_fields()]
}

fixture_c06 <- function() {
  runner <- fixture_c06_runner()
  cfg <- runner$tg_ablation_dry_run_config()
  schedule <- runner$tg_ablation_schedule(cfg$conditions, cfg$replication_ids, cfg$seeds)
  binding <- fixture_c06_binding()
  # The registered wording and labels describe substantive behavior. Scores are planted controls.
  cases <- list(
    named_theory = data.frame(
      text = c("When upset, I ask someone to reassure me.", "When distressed, I ask a friend for reassurance.",
        "After demanding work I take a break to recover.", "When distressed I only ask for technical help.",
        "After a difficult day I do something different.", "When upset I talk to people.",
        "When overwhelmed I try to get advice."),
      slot = c("S01", "S01", "S01", "S01", "S02", "S01", "S01"),
      grade = c("supported", "supported", "supported", "conflict", "ambiguous", "supported", NA),
      adjudicated = c("I01", "I01", "I02", NA, NA, "I01", NA),
      stale = c("", "", "", "", "", "wording_hash", ""),
      cosine = c(.19, .22, .27, .96, .55, .88, .79)),
    anonymized_theory = data.frame(
      text = c("After an exhausting task, I pause to recover.", "I rest briefly to recover from demanding work.",
        "I move directly from one demanding task to the next.", "When upset I ask for help repairing a device, nothing else.",
        "I sometimes stop what I am doing.", "I take a break after work."),
      slot = c("S02", "S02", "S02", "S01", "S02", "S02"),
      grade = c("supported", "supported", "conflict", "conflict", "ambiguous", "supported"),
      adjudicated = c("I02", "I02", NA, NA, NA, "I02"),
      stale = c("", "", "", "", "", "theory_fingerprint"),
      cosine = c(.20, .31, .95, .89, .58, .76)),
    minimal_label = data.frame(
      text = c("When distressed I ask a friend to reassure me.", "When I am upset I only seek instructions for a technical task.",
        "I sometimes check in with a friend.", "I rest occasionally.", "I look for something to do."),
      slot = c("S01", "S01", "S01", "S02", "S02"),
      grade = c("supported", "conflict", "ambiguous", NA, NA),
      adjudicated = c("I01", NA, NA, NA, NA),
      stale = c("", "", "protocol_id", "", ""),
      cosine = c(.26, .93, .64, .81, .43)))
  batches <- lapply(names(cases), function(condition) {
    rows <- cases[[condition]]
    items <- data.frame(item_id = paste(condition, seq_len(nrow(rows)), sep = "/"),
      slot_id = rows$slot, item_text = rows$text)
    packet <- .redesign_review_packet(binding$native_spec, items)
    registry <- .tg_candidate_registry(packet, binding, condition)
    list(replication_id = cfg$replication_ids, condition = condition, theory_binding = binding,
      candidates = registry, construct_name_cosine = rows$cosine)
  })
  ledger <- do.call(rbind, Map(function(batch, rows) {
    present <- !is.na(rows$grade)
    data <- fixture_c06_ledger(batch$candidates[present, ], rows$grade[present],
      rows$adjudicated[present], batch$condition, binding$protocol_id)
    stale <- which(nzchar(rows$stale[present]))
    for (i in stale) data[[rows$stale[present][i]]][i] <- "stale-fixture-identity"
    data
  }, batches, cases))
  # Literal known answers are set without asking the grader to label or count anything.
  expected <- data.frame(condition = names(cases), supported_items = c(3L, 2L, 1L),
    distinct_supported_indicators = c(2L, 1L, 1L), conflicts = c(1L, 2L, 1L),
    ambiguous = c(1L, 1L, 0L), unreviewed = c(2L, 1L, 3L),
    assessment_availability = rep("partial", 3L))
  expected_status <- c(rep("supported", 3L), "conflict", "ambiguous", rep("unreviewed", 2L),
    rep("supported", 2L), rep("conflict", 2L), "ambiguous", "unreviewed",
    "supported", "conflict", rep("unreviewed", 3L))
  list(runner = runner, schedule = schedule, batches = batches, ledger = ledger,
    expected = expected, expected_status = expected_status)
}

c06_evaluate <- function(f) {
  f$runner$tg_ablation_evaluate(f$batches, f$ledger, f$schedule)
}

c06_grades_agree <- function(f, result) {
  actual <- result[match(f$expected$condition, result$condition), names(f$expected), drop = FALSE]
  rownames(actual) <- NULL
  identical(actual, f$expected) &&
    identical(attr(result, "candidate_status")$content_status, f$expected_status)
}

c06_cosine_only <- function(f) {
  f$ledger <- do.call(rbind, lapply(f$batches, function(batch) {
    high <- batch$construct_name_cosine >= .6
    candidates <- batch$candidates
    fixture_c06_ledger(candidates, ifelse(high, "supported", "conflict"),
      ifelse(high, candidates$requested_indicator_id, NA_character_),
      paste0("cosine-mutant-", batch$condition), batch$theory_binding$protocol_id)
  }))
  c06_evaluate(f)
}
