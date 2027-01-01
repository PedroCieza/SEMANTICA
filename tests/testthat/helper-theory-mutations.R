run_theory_mutation_check <- function(mutation_id, fixture, production_function,
    mutant_function, assertion_function, describe = function(value) "") {
  original <- production_function(fixture)
  baseline <- assertion_function(original)
  altered <- mutant_function(fixture)
  detected <- identical(assertion_function(altered), FALSE)
  data.frame(mutation_id = mutation_id, baseline_passed = identical(baseline, TRUE),
    mutant_executed = TRUE, mutant_detected = detected, failure_matches_expected = detected,
    status = if (identical(baseline, TRUE) && detected) "detected" else "failed",
    baseline_observation = describe(original), mutant_observation = describe(altered))
}

# Edit one expression in a private function copy. A changed implementation must
# rebind the mutation rather than accidentally testing an unmodified function.
mutate_theory_expression <- function(fun, target, replacement) {
  count <- 0L
  edit <- function(expr) {
    if (missing(expr)) return(quote(expr = ))
    if (identical(expr, target)) {
      count <<- count + 1L
      return(replacement)
    }
    if (!is.call(expr)) return(expr)
    as.call(lapply(as.list(expr), edit))
  }
  body(fun) <- edit(body(fun))
  stopifnot(count == 1L)
  fun
}

fixture_theory_mutations <- function() {
  f <- fixture_theory_contract_inputs()
  contract <- .tg_bind_contract(f$binding, f$frozen, f$prepared, f$study, f$policy)
  stages <- list(run_id = "mutation-fixture", generated = f$candidates$item_id, reviewed = LETTERS[1:5],
    content_eligible = LETTERS[1:5], prepared = f$candidates$item_id, native_admitted = LETTERS[1:5])
  survival <- function(x) .tg_content_survival(contract$theory_binding$spec, x$candidates,
    x$status, x$stages, x$selected, list())
  audit <- list(candidates = f$candidates, status = f$frozen$content_status, stages = stages,
    selected = c("A", "C"))
  report <- function(x) {
    result <- if (!is.null(x$selected)) list(best_items = x$selected)
    .tg_evidence_status(contract, result, survival(x),
      list(status = "favorable", feasibility = x$feasibility))
  }
  content <- function(x) .tg_content_eligibility(x, f$policy)
  conflict <- f$frozen$content_status
  conflict$binding_exclusion[2L] <- TRUE
  conflict$content_status[2L] <- conflict$native_eligibility[2L] <- "conflict"
  conflict$countable_support[2L] <- FALSE
  eligibility <- list(status = conflict, similarity = c(A = .74, B = .98, C = .70,
    D = .72, E = .55, F = .50))
  nominal <- audit
  nominal$status$countable_support[4L] <- FALSE
  provisional <- audit
  provisional$selected <- c("A", "E")
  unresolved <- audit
  unresolved$selected <- NULL
  unresolved$feasibility <- "search_unresolved"
  objective_fixture <- fixture_canary_C03()
  preference <- function(x) .semantica_content_preference(x$form,
    list(length = x$form_length, supported_indicator = x$supported_indicator))
  objective_fixture$form <- objective_fixture$form_B
  redundant <- objective_fixture
  redundant$form <- redundant$form_A
  redundant$supported_indicator <- stats::setNames(rep(c("G1", "G2"), each = 3L), redundant$form)
  validate <- function(x) .tg_validate_content_evidence(x, f$candidates, f$binding)
  polarity <- f$evidence
  polarity$scoring_key[1L] <- -1L
  # Control geometry deliberately suggests the opposite of the registered +1 key.
  signed_cosine <- -.82
  comparison <- quote(identical(row[[field]], candidate[[field]]))
  infer_from_cosine <- mutate_theory_expression(.tg_validate_content_evidence, comparison,
    substitute(if (field == "scoring_key") identical(row[[field]], if (cosine < 0) -1L else 1L)
      else comparison, list(cosine = signed_cosine, comparison = comparison)))
  stale <- f$evidence
  stale$wording_hash[1L] <- "superseded-wording"
  stale$theory_fingerprint[1L] <- "superseded-theory"
  stale$wording_hash[2L] <- "superseded-wording"
  stale$theory_fingerprint[3L] <- "superseded-theory"
  skip_fingerprints <- mutate_theory_expression(.tg_validate_content_evidence, comparison,
    substitute(field %in% c("wording_hash", "theory_fingerprint") || comparison,
      list(comparison = comparison)))
  pair_fixture <- fixture_canary_C03()
  neighbor <- stats::setNames(rep(list(character()), nrow(pair_fixture$bank)), pair_fixture$bank$item_id)
  neighbor$a1 <- "a2"
  neighbor$a2 <- "a1"
  pair_constraint <- structure(list(neighbors = neighbor, max_nodes = 1L),
    class = "semantica_pair_constraints")
  exhausted <- tryCatch(.semantica_joint_pool_selection(
    split(pair_fixture$bank$item_id, pair_fixture$bank$factor), pair_fixture$quotas,
    duplicate_cluster_id = pair_constraint), semantica_error_constraint_budget = identity)
  stopifnot(inherits(exhausted, "semantica_error_constraint_budget"),
    identical(exhausted$status, "unknown"))
  unresolved$condition <- exhausted
  classify_and_report <- function(x, classifier) {
    x$feasibility <- classifier(x$condition)
    out <- report(x)
    out$classified_feasibility <- x$feasibility
    out
  }
  exhaustion_is_proof <- mutate_theory_expression(.tg_native_failure_status,
    quote(if (inherits(error, "interrupt")) return("interrupted")),
    quote({
      if (inherits(error, "interrupt")) return("interrupted")
      if (inherits(error, "semantica_error_constraint_budget")) return("proven_infeasible")
    }))
  model <- f$evidence[1:2, ]
  model$evidence_source_type <- "model"
  ratings <- function(x) .tg_native_ratings(validate(x))
  list(
    M01 = list(eligibility, function(x) content(x$status), function(x) {
      out <- content(x$status)
      out$content_eligible <- unname(x$similarity[out$item_id]) >= .70
      out
    }, function(out) identical(out$content_eligible[1:2], c(TRUE, FALSE))),
    M02 = list(nominal, survival, function(x) {
      x$status$countable_support <- rep(TRUE, nrow(x$status))
      survival(x)
    }, function(out) identical(out$n_content_supported, c(2L, 1L))),
    M03 = list(objective_fixture, preference, function(x) {
      list(score = if (identical(x$form, x$form_A)) .99 else .62)
    }, function(out) isTRUE(all.equal(out$score, 1, tolerance = 1e-10))),
    M04 = list(audit, report, function(x) {
      out <- report(x)
      if (out$representation$status == "favorable") out$empirical_validity <- "established"
      out
    }, function(out) identical(out$empirical_validity, "not_established")),
    M05 = list(redundant, preference, function(x) {
      out <- preference(x)
      out$distinct_indicators <- out$supported_items
      out
    }, function(out) identical(out$distinct_indicators, 2L)),
    M06 = local({
      fixture <- fixture_c06()
      list(fixture, c06_evaluate, c06_cosine_only, function(out) c06_grades_agree(fixture, out))
    }),
    M07 = list(provisional, report, function(x) {
      out <- report(x)
      if (out$representation$status == "favorable") out$content$status <- "supported"
      out
    }, function(out) identical(out$content$status, "incomplete") &&
      identical(out$representation$status, "favorable")),
    M08 = list(polarity, validate, function(x) infer_from_cosine(x, f$candidates, f$binding),
      function(out) identical(out$applicability$applicable[1:2], c(FALSE, TRUE)) &&
        identical(out$applicability$reason[1:2], c("scoring_key", "")),
      function(out) paste(sprintf("key %d applicable=%s", out$raw$scoring_key[1:2],
        out$applicability$applicable[1:2]), collapse = ", ")),
    M09 = list(model, ratings, function(x) {
      x$evidence_source_type <- "human"
      ratings(x)
    }, function(out) identical(out$source, c("model", "model"))),
    M10 = list(stale, validate, function(x) skip_fingerprints(x, f$candidates, f$binding),
      function(out) identical(out$raw, stale) &&
        identical(out$applicability$applicable[1:4], c(FALSE, FALSE, FALSE, TRUE)) &&
        identical(out$applicability$reason[1:3],
          c("wording_hash, theory_fingerprint", "wording_hash", "theory_fingerprint")),
      function(out) paste("applicability for both stale, wording stale, theory stale, current =",
        paste(out$applicability$applicable[1:4], collapse = "/"))),
    M11 = list(audit, report, function(x) {
      out <- report(x)
      out$specification$nuisance_effects <- "absent"
      out
    }, function(out) length(out$specification$nuisance_hypotheses) > 0L &&
      identical(out$specification$nuisance_effects, "not_established")),
    M12 = list(audit, survival, function(x) {
      kept <- x$stages$native_admitted
      x$candidates <- x$candidates[x$candidates$item_id %in% kept, ]
      x$status <- x$status[x$status$item_id %in% kept, ]
      x$stages[-1L] <- lapply(x$stages[-1L], intersect, y = kept)
      survival(x)
    }, function(out) identical(out$n_generated_intended, c(3L, 3L))),
    M13 = list(unresolved, function(x) classify_and_report(x, .tg_native_failure_status),
      function(x) classify_and_report(x, exhaustion_is_proof),
      function(out) identical(out$classified_feasibility, "search_unresolved") &&
        identical(out$feasibility$status, "search_unresolved") &&
        identical(out$disposition, "defer_feasibility_unresolved"),
      function(out) paste(out$classified_feasibility, out$feasibility$status, out$disposition, sep = " / ")),
    M14 = list(audit, report, function(x) {
      out <- report(x)
      out$disposition <- "defer_insufficient_evidence"
      out
    }, function(out) identical(out$disposition, "provisional_content_supported"))
  )
}
