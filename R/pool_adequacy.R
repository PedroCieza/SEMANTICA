# Visit complete forms in deterministic factor-stratified order.
.semantica_visit_factor_forms <- function(choices, visit, depth = 1L, selected = character()) {
  if (depth > length(choices)) return(visit(selected))
  for (pick in choices[[depth]])
    .semantica_visit_factor_forms(choices, visit, depth + 1L, c(selected, pick))
  invisible(NULL)
}

.semantica_standardized_alpha <- function(variances, counts) {
  alpha <- stats::setNames(rep(NA_real_, length(counts)), names(counts))
  available <- is.finite(variances) & variances > 0 & counts > 1L
  alpha[available] <- counts[available] / (counts[available] - 1) *
    (1 - counts[available] / variances[available])
  alpha
}

# Measures on trait-keyed responses, independent of their use as criteria.
.semantica_response_metrics <- function(correlation, assignment) {
  ids <- names(assignment)
  groups <- split(ids, assignment)
  x <- correlation[ids, ids, drop = FALSE]
  variances <- vapply(groups, function(g) sum(x[g, g, drop = FALSE]), numeric(1L))
  alpha <- .semantica_standardized_alpha(variances, lengths(groups))
  positive <- is.finite(variances) & variances > 0
  within <- vapply(groups, function(g) {
    s <- x[g, g, drop = FALSE]
    mean(abs(s[upper.tri(s)]))
  }, numeric(1L))
  htmt <- if (length(groups) > 1L && all(is.finite(within) & within > 0)) max(utils::combn(names(groups), 2L, FUN = function(pair)
    mean(abs(x[groups[[pair[1L]]], groups[[pair[2L]]], drop = FALSE])) /
      sqrt(prod(within[pair])))) else NA_real_
  contrast <- if (length(groups) > 1L && all(lengths(groups) > 1L) && all(positive)) min(vapply(ids, function(i) {
    f <- assignment[[i]]
    rest <- setdiff(groups[[f]], i)
    v <- sum(x[rest, rest, drop = FALSE])
    if (v <= 0) return(NA_real_)
    rivals <- groups[names(groups) != f]
    competing <- vapply(rivals, function(g) abs(sum(x[i, g])) /
      sqrt(variances[[assignment[[g[1L]]]]]), numeric(1L))
    sum(x[i, rest]) / sqrt(v) - max(competing)
  }, numeric(1L))) else NA_real_
  list(alpha = alpha, min_alpha = min(alpha), htmt = htmt,
    min_item_contrast = contrast)
}

.semantica_response_form <- function(correlation, assignment, min_alpha, max_htmt) {
  fit <- .semantica_response_metrics(correlation, assignment)
  decision <- .semantica_response_criteria(fit,
    list(reliability = "point", minimum = min_alpha, max_htmt = max_htmt))
  fit$supported <- switch(decision$disposition, advance = TRUE, defer = FALSE, NA)
  fit
}

.semantica_adequacy_thresholds <- function(min_alpha, max_htmt) {
  if (!is.numeric(min_alpha) || length(min_alpha) != 1L || !is.finite(min_alpha) ||
      min_alpha < 0 || min_alpha > 1 || !is.numeric(max_htmt) || length(max_htmt) != 1L ||
      !is.finite(max_htmt) || max_htmt <= 0)
    stop("Supply min_alpha in [0, 1] and a positive finite max_htmt.", call. = FALSE)
}

.semantica_response_policy <- function(policy, max_htmt) {
  fields <- c("reliability", "minimum", "structure", "bootstrap")
  if (!is.list(policy) || is.null(names(policy)) || anyDuplicated(names(policy)) ||
      !all(names(policy) %in% fields) || is.null(policy$reliability))
    stop("Supply a named response_policy with an explicit reliability role.", call. = FALSE)
  reliability <- match.arg(policy$reliability, c("report_only", "not_assessed", "point", "interval"))
  structure <- match.arg(policy$structure %||% "required", c("required", "report_only"))
  required <- reliability %in% c("point", "interval")
  if (required == is.null(policy$minimum))
    stop("Supply a reliability minimum only for a point or interval criterion.", call. = FALSE)
  .semantica_adequacy_thresholds(policy$minimum %||% 0, max_htmt)
  bootstrap <- policy$bootstrap
  if (!is.null(bootstrap)) {
    required_fields <- c("reps", "seed", "confidence_level", "minimum_valid_fraction")
    if (!is.list(bootstrap) || anyDuplicated(names(bootstrap)) ||
        !setequal(names(bootstrap), required_fields) || reliability %in% c("point", "not_assessed"))
      stop("Register bootstrap reps, seed, confidence_level and minimum_valid_fraction for report_only or interval.", call. = FALSE)
    bootstrap <- bootstrap[required_fields]
    bootstrap$reps <- .semantica_assert_positive_integer(bootstrap$reps, "bootstrap reps")
    bootstrap$seed <- .semantica_assert_positive_integer(bootstrap$seed, "bootstrap seed")
    level <- .semantica_metric_scalar(bootstrap$confidence_level)
    fraction <- .semantica_metric_scalar(bootstrap$minimum_valid_fraction)
    if (bootstrap$reps < 2L || !isTRUE(level > 0 && level < 1) || !isTRUE(fraction > 0 && fraction <= 1))
      stop("Bootstrap requires at least two draws, a confidence level in (0, 1) and a valid fraction in (0, 1].", call. = FALSE)
  }
  list(schema = "semantica-response-policy-v1", reliability = reliability, minimum = policy$minimum,
    max_htmt = max_htmt, structure = structure, bootstrap = bootstrap,
    estimator = if (reliability == "not_assessed") NULL else "standardized_alpha")
}

.semantica_response_criteria <- function(fit, policy, intervals = NULL, separation = TRUE) {
  reliability <- switch(policy$reliability,
    report_only = "inactive",
    not_assessed = "inactive",
    point = if (any(fit$alpha < policy$minimum, na.rm = TRUE)) "defer" else
      if (all(is.finite(fit$alpha))) "advance" else "unavailable",
    interval = if (is.null(intervals)) "unavailable" else
      if (any(intervals$upper < policy$minimum, na.rm = TRUE)) "stop" else
        if (anyNA(intervals$lower)) "unavailable" else
          if (all(intervals$lower >= policy$minimum)) "advance" else "defer")
  htmt <- if (!separation) "not_applicable" else if (!is.finite(fit$htmt)) "unavailable" else
    if (fit$htmt < policy$max_htmt) "advance" else "defer"
  contrast <- if (!separation) "not_applicable" else if (!is.finite(fit$min_item_contrast)) "unavailable" else
    if (fit$min_item_contrast > 0) "advance" else "defer"
  states <- c(reliability = reliability, htmt = htmt, item_contrast = contrast)
  list(states = states, disposition = .semantica_response_disposition(states))
}

.semantica_response_disposition <- function(states) {
  blocking <- c("stop", "defer", "unavailable")
  first <- match(TRUE, blocking %in% states)
  if (!is.na(first)) return(blocking[[first]])
  if ("advance" %in% states) "advance" else "unavailable"
}

.semantica_response_rows <- function(responses, ids) {
  if (!(is.matrix(responses) || is.data.frame(responses)) ||
      !is.null(attr(responses, "semantica_calibration", exact = TRUE)))
    stop("Supply participant rows, with selected item IDs as columns.", call. = FALSE)
  columns <- .semantica_initial_item_ids(colnames(responses))
  if (is.null(columns) || !all(ids %in% columns) ||
      (nrow(responses) == length(columns) && setequal(rownames(responses), columns)))
    stop("Participant rows must cover every selected item ID and must not be an item matrix.", call. = FALSE)
  rows <- as.matrix(responses[, ids, drop = FALSE])
  if (!is.numeric(rows) || any(!is.finite(rows)) || nrow(rows) < 2L)
    stop("Supply at least two complete, finite numeric participant rows for the selected items.", call. = FALSE)
  rows
}

.semantica_alpha_intervals <- function(rows, assignment, bootstrap) {
  groups <- split(names(assignment), assignment)
  counts <- lengths(groups)
  replicate_alpha <- function() {
    sample <- sample.int(nrow(rows), replace = TRUE)
    variance <- vapply(groups, function(ids) {
      score <- rowSums(scale(rows[sample, ids, drop = FALSE]))
      stats::var(score)
    }, numeric(1L))
    .semantica_standardized_alpha(variance, counts)
  }
  draws <- .semantica_preserve_caller_rng({
    RNGkind("Mersenne-Twister", "Inversion", "Rejection")
    .semantica_with_task_seed(bootstrap$seed, replicate(bootstrap$reps, replicate_alpha()))
  })
  draws <- matrix(draws, nrow = length(groups))
  valid <- rowSums(is.finite(draws))
  tail <- (1 - bootstrap$confidence_level) / 2
  intervals <- t(vapply(seq_along(groups), function(i) {
    if (valid[i] < max(2, ceiling(bootstrap$minimum_valid_fraction * bootstrap$reps)))
      return(c(NA_real_, NA_real_))
    stats::quantile(draws[i, is.finite(draws[i, ])], c(tail, 1 - tail), names = FALSE)
  }, numeric(2L)))
  data.frame(factor = names(groups), lower = intervals[, 1L], upper = intervals[, 2L],
    valid_draws = valid, planned_draws = bootstrap$reps, method = "respondent_percentile",
    status = ifelse(is.finite(intervals[, 1L]), "available", "insufficient_valid_draws"))
}

.semantica_assess_response_policy <- function(correlation, responses, assignment, structure, policy) {
  ids <- .semantica_initial_item_ids(names(assignment))
  if (!length(ids)) stop("Supply a factor assignment named by item ID.", call. = FALSE)
  counts <- table(assignment)
  if (any(counts < 2L) && policy$reliability %in% c("point", "interval"))
    stop("A standardized-alpha criterion requires at least two items in every domain.", call. = FALSE)
  if (!is.null(correlation) && !is.null(responses))
    stop("Supply either correlation or responses, never both.", call. = FALSE)
  rows <- if (!is.null(responses)) .semantica_response_rows(responses, ids)
  source <- if (!is.null(rows)) "declared_participant_rows" else
    if (!is.null(attr(correlation, "semantica_calibration", exact = TRUE))) "calibrated_prediction" else
      if (!is.null(correlation)) "unverified_correlation" else "unavailable"
  matrix <- if (!is.null(rows)) suppressWarnings(stats::cor(rows)) else
    if (!is.null(correlation)) .semantica_adequacy_matrix(correlation)
  if (!is.null(matrix) && !all(ids %in% rownames(matrix)))
    stop("The response matrix must cover every selected item ID.", call. = FALSE)
  fit <- if (!is.null(matrix)) .semantica_response_metrics(matrix, assignment) else
    list(alpha = stats::setNames(rep(NA_real_, length(counts)), names(counts)),
      min_alpha = NA_real_, htmt = NA_real_, min_item_contrast = NA_real_)
  if (policy$reliability == "not_assessed") {
    fit$alpha[] <- NA_real_
    fit$min_alpha <- NA_real_
  }
  intervals <- if (!is.null(rows) && !is.null(policy$bootstrap))
    .semantica_alpha_intervals(rows, assignment, policy$bootstrap)
  decision <- .semantica_response_criteria(fit, policy, intervals, separation = length(counts) > 1L)
  if (is.null(rows)) {
    decision$states[decision$states %in% c("advance", "defer", "stop")] <- "unavailable"
    decision$disposition <- "unavailable"
  }
  joint <- .semantica_response_disposition(c(decision$disposition,
    if (policy$structure == "required") structure else "inactive"))
  list(response_status = switch(decision$disposition, advance = "supported", stop = "unsupported",
    defer = "unsupported", "unavailable"), evidence_source = source,
    structure_disposition = structure, joint_disposition = joint, response_policy = policy,
    criteria = decision$states, response_disposition = decision$disposition,
    n_obs = if (is.null(rows)) NA_integer_ else nrow(rows), intervals = intervals,
    uncertainty_reason = if (policy$reliability == "not_assessed") "reliability_not_assessed" else
      if (is.null(rows)) "participant_rows_unavailable" else
        if (is.null(policy$bootstrap)) "bootstrap_not_registered" else NULL,
    alpha = fit$alpha, min_alpha = fit$min_alpha, htmt = fit$htmt,
    min_item_contrast = fit$min_item_contrast,
    supported = switch(decision$disposition, advance = TRUE, stop = FALSE, defer = FALSE, NA))
}

.semantica_adequacy_matrix <- function(correlation) {
  m <- as.matrix(correlation)
  ids <- .semantica_initial_item_ids(rownames(m))
  if (!is.numeric(m) || is.null(ids) || length(ids) < 2L || ncol(m) != length(ids) ||
      anyDuplicated(colnames(m)) || !setequal(ids, colnames(m)) || any(!is.finite(m)))
    stop("Supply a finite response correlation matrix with unique matching item IDs.", call. = FALSE)
  m <- m[ids, ids, drop = FALSE]
  if (!isSymmetric(m, tol = 1e-8) || any(abs(diag(m) - 1) > 1e-8) ||
      any(abs(m) > 1 + 1e-8) ||
      min(eigen(m, symmetric = TRUE, only.values = TRUE)$values) < -1e-8)
    stop("The response correlation matrix must be positive semidefinite with unit diagonal.", call. = FALSE)
  m
}

.semantica_adequacy_assignment <- function(assignment, ids) {
  .semantica_initial_item_ids(names(assignment))
  if (!is.character(assignment) || !all(ids %in% names(assignment)) ||
      anyNA(assignment[ids]) || any(!nzchar(trimws(assignment[ids]))))
    stop("Supply a factor assignment named by each item ID.", call. = FALSE)
}

#' Assess scale adequacy for a fixed form
#'
#' Evaluate the proposed form against trait-keyed participant-response
#' correlations. The response criteria are separate from the PFA disposition.
#' For a calibrated prediction from [semantica_apply_empirical_calibration()],
#' the same criteria are reported as exploratory predictions. A prediction
#' alone cannot yield a joint advance.
#' @param correlation Named, trait-keyed response correlation matrix covering
#'   the selected items. May include additional items. Use `NULL` when
#'   response evidence is unavailable.
#' @param factor_assignment Character vector of intended factors, named by
#'   selected item ID. Supply at least two items in each of at least two factors.
#' @param structure_disposition Recorded PFA decision for the same form,
#'   either `"advance"`, `"defer"`, or `"unavailable"`.
#' @param min_alpha Minimum standardized alpha in each domain.
#' @param max_htmt Exclusive upper limit for absolute HTMT.
#' @param response_policy Optional named list with `reliability` equal to
#'   `"report_only"`, `"not_assessed"`, `"point"`, or `"interval"`.
#'   Point and interval criteria require an explicit `minimum`. Set
#'   `structure = "report_only"` to omit the correspondence requirement.
#'   Optional `bootstrap` fields are `reps`, `seed`, `confidence_level`
#'   and `minimum_valid_fraction`. The estimator is standardized alpha for
#'   equally weighted standardized items. Bare correlations in this route
#'   can provide descriptions only. Omit the policy for the historical
#'   caller-declared correlation and point-cutoff behavior.
#' @param responses Optional numeric, complete, trait-keyed participant rows
#'   for the explicit policy. Columns are matched by item ID. Supply
#'   responses or correlation, never both.
#' @return A list with the response criterion status, the structure and joint
#'   dispositions, per-factor alpha, maximum HTMT, and the minimum signed
#'   intended-versus-rival item contrast. The contrast must be positive.
#' @export
semantica_assess_form_adequacy <- function(correlation = NULL, factor_assignment,
    structure_disposition = c("unavailable", "advance", "defer"),
    min_alpha = .70, max_htmt = .85, response_policy = NULL, responses = NULL) {
  structure_disposition <- match.arg(structure_disposition)
  ids <- names(factor_assignment)
  .semantica_adequacy_assignment(factor_assignment, ids)
  counts <- table(factor_assignment)
  if (!is.null(response_policy)) {
    if (!missing(min_alpha))
      stop("Put the reliability minimum in response_policy when declaring a policy.", call. = FALSE)
    policy <- .semantica_response_policy(response_policy, max_htmt)
    return(.semantica_assess_response_policy(correlation, responses, factor_assignment,
      structure_disposition, policy))
  }
  if (!is.null(responses)) stop("Response rows require an explicit response_policy.", call. = FALSE)
  .semantica_adequacy_thresholds(min_alpha, max_htmt)
  if (length(counts) < 2L || any(counts < 2L) || is.null(ids))
    stop("Supply at least two named items in each of at least two factors.", call. = FALSE)
  fit <- list(alpha = stats::setNames(rep(NA_real_, length(counts)), names(counts)),
    min_alpha = NA_real_, htmt = NA_real_, min_item_contrast = NA_real_, supported = NA)
  source <- "unavailable"
  if (!is.null(correlation)) {
    predicted <- !is.null(attr(correlation, "semantica_calibration", exact = TRUE))
    m <- .semantica_adequacy_matrix(correlation)
    if (!all(ids %in% rownames(m))) stop("The response matrix must cover every selected item ID.", call. = FALSE)
    fit <- .semantica_response_form(m, factor_assignment, min_alpha, max_htmt)
    source <- if (predicted) "calibrated_prediction" else "declared_response_correlations"
  }
  status <- if (isTRUE(fit$supported)) "supported" else
    if (identical(fit$supported, FALSE)) "unsupported" else "unavailable"
  joint <- if (structure_disposition == "defer" ||
      (source == "declared_response_correlations" && status == "unsupported")) "defer" else
    if (structure_disposition == "advance" && source == "declared_response_correlations" &&
      status == "supported") "advance" else "unavailable"
  c(list(response_status = status, evidence_source = source,
    structure_disposition = structure_disposition, joint_disposition = joint,
    criteria = c(min_alpha = min_alpha, max_htmt = max_htmt, min_item_contrast_exclusive = 0)), fit)
}

#' Audit response-supported forms in a small candidate pool
#'
#' Enumerates fixed-length forms against a caller-supplied, independently
#' obtained response correlation matrix. Compare support before and after
#' declared feasibility constraints. Use held-out responses for evaluation
#' only and keep them separate from proposal selection.
#' @param correlation Trait-keyed participant response correlation matrix
#'   with matching item IDs on both axes and unit diagonal.
#' @param factor_assignment Character vector of factor labels named by item ID.
#' @param select_per_factor Named integer counts of at least two items for
#'   each of at least two declared factors.
#' @param max_combinations Positive whole-number cap on complete forms. The
#'   audit returns a budget status before enumerating if the cap is exceeded.
#' @param eligible_items Optional item IDs to consider before enumeration.
#' @param feasible Optional function of selected IDs returning TRUE or FALSE.
#'   Use this to apply the same duplicate, facet, or other constraints as selection.
#' @param min_alpha Minimum standardized alpha in every domain.
#' @param max_htmt Exclusive upper limit for the maximum absolute-correlation HTMT.
#' @param response_policy,responses As in [semantica_assess_form_adequacy()].
#'   Supply trait-keyed participant rows for an explicit point or report-only
#'   census. Interval and bootstrap policies belong in fixed-form assessment.
#' @return A list with the audit status, form counts, per-factor alpha ceilings
#'   before the feasibility callback, and metrics and item IDs for each form.
#' @export
semantica_pool_adequacy <- function(correlation = NULL, factor_assignment, select_per_factor,
    max_combinations, eligible_items = NULL, feasible = NULL,
    min_alpha = .70, max_htmt = .85, response_policy = NULL, responses = NULL) {
  cap <- .semantica_assert_positive_integer(max_combinations, "max_combinations")
  policy <- NULL
  if (!is.null(response_policy)) {
    if (!missing(min_alpha) || !is.null(correlation) || is.null(responses))
      stop("An explicit pool policy requires participant rows and policy settings.", call. = FALSE)
    policy <- .semantica_response_policy(response_policy, max_htmt)
    if (policy$reliability == "interval" || !is.null(policy$bootstrap))
      stop("Use fixed-form assessment for interval or bootstrap policies.", call. = FALSE)
    rows <- .semantica_response_rows(responses, colnames(responses))
    correlation <- stats::cor(rows)
  } else {
    if (!is.null(responses)) stop("Response rows require an explicit response_policy.", call. = FALSE)
    .semantica_adequacy_thresholds(min_alpha, max_htmt)
  }
  if (!is.null(feasible) && !is.function(feasible))
    stop("'feasible' must be a function of item IDs.", call. = FALSE)
  m <- .semantica_adequacy_matrix(correlation)
  ids <- rownames(m)
  .semantica_adequacy_assignment(factor_assignment, ids)
  factors <- .semantica_initial_item_ids(names(select_per_factor))
  counts <- .semantica_assert_positive_integer_vector(select_per_factor, "select_per_factor")
  if (length(factors) < 2L || any(counts < 2L))
    stop("Supply named counts of at least two items for each of at least two factors.", call. = FALSE)
  eligible <- .semantica_initial_item_ids(eligible_items) %||% ids
  if (!all(eligible %in% ids)) stop("Eligible item IDs must occur in the matrix.", call. = FALSE)
  groups <- lapply(factors, function(f) eligible[factor_assignment[eligible] == f])
  sizes <- lengths(groups)
  total <- if (any(sizes < counts)) 0 else prod(choose(sizes, counts))
  per_factor <- data.frame(factor = factors, eligible_items = sizes, selected_items = counts,
    max_alpha_before_constraints = NA_real_, row.names = NULL)
  out <- list(status = "no_feasible_forms", combinations = total, evaluated_forms = 0L,
    feasible_forms = 0L, supported_before_constraints = 0L, supported_forms = 0L,
    unresolved_feasible_forms = 0L, factors = per_factor, forms = NULL)
  if (!is.null(policy)) {
    out$response_policy <- policy
    out$evidence_source <- "declared_participant_rows"
    out$n_obs <- nrow(rows)
  }
  if (total == 0) return(out)
  if (total > cap) {
    out$status <- "budget_exceeded"
    out[c("feasible_forms", "supported_before_constraints", "supported_forms",
      "unresolved_feasible_forms")] <- NA_integer_
    return(out)
  }
  choices <- Map(function(g, n) utils::combn(g, n, simplify = FALSE), groups, counts)
  rows <- vector("list", total)
  evaluated <- 0L
  max_alpha <- stats::setNames(rep(-Inf, length(factors)), factors)
  .semantica_visit_factor_forms(choices, function(selected) {
    allowed <- if (is.null(feasible)) TRUE else feasible(selected)
    if (!is.logical(allowed) || length(allowed) != 1L || is.na(allowed))
      stop("'feasible' must return a single TRUE or FALSE.", call. = FALSE)
    fit <- if (is.null(policy)) .semantica_response_form(m, factor_assignment[selected], min_alpha, max_htmt) else {
      metrics <- .semantica_response_metrics(m, factor_assignment[selected])
      decision <- .semantica_response_criteria(metrics, policy)
      metrics$supported <- switch(decision$disposition, advance = TRUE, defer = FALSE, NA)
      if (policy$reliability == "not_assessed") {
        metrics$alpha[] <- NA_real_
        metrics$min_alpha <- NA_real_
      }
      metrics
    }
    available <- names(fit$alpha)[is.finite(fit$alpha)]
    max_alpha[available] <<- pmax(max_alpha[available], fit$alpha[available])
    evaluated <<- evaluated + 1L
    rows[[evaluated]] <<- data.frame(feasible = allowed, supported = fit$supported,
      min_alpha = fit$min_alpha, htmt = fit$htmt, min_item_contrast = fit$min_item_contrast,
      items = I(list(selected)))
  })
  audit <- do.call(rbind, rows)
  max_alpha[!is.finite(max_alpha)] <- NA_real_
  out$factors$max_alpha_before_constraints <- unname(max_alpha)
  out$evaluated_forms <- evaluated
  out$feasible_forms <- sum(audit$feasible)
  out$supported_before_constraints <- sum(audit$supported %in% TRUE)
  out$supported_forms <- sum(audit$feasible & audit$supported %in% TRUE)
  out$unresolved_feasible_forms <- sum(audit$feasible & is.na(audit$supported))
  if (out$supported_forms > 0L) out$status <- "supported_forms_available" else
    if (out$unresolved_feasible_forms > 0L) out$status <- "response_evidence_unavailable" else
      if (out$feasible_forms > 0L) out$status <- "no_supported_forms"
  out$forms <- audit
  out
}
