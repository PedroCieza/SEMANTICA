reformulation_content_fixture <- function() {
  ids <- letters[1:8]
  assignment <- stats::setNames(rep(c("A", "B"), each = 4L), ids)
  matrix <- diag(length(ids))
  dimnames(matrix) <- list(ids, ids)
  spec <- list(selected_counts = c(A = 2L, B = 2L), blueprint_id = "blueprint", prepared_id = "prepared")
  content <- list(id = "synthetic", candidates = data.frame(item_id = ids,
    eligibility = c(rep("eligible", 5L), "unqualified", "unqualified", "unqualified"),
    status = c(rep("supported", 5L), rep("unreviewed", 3L)),
    indicator_id = c("I", "I", "I", "J", "K", "L", "M", "N")))
  policy <- .semantica_content_policy(spec, content)
  context <- list2env(list(item.vector = ids, cosine_sim_matrix = matrix,
    list.items = split(ids, assignment), factors = c("A", "B"),
    item.factor.lookup = assignment, i.per.f = spec$selected_counts,
    model_info = list(content_policy = policy, pfa_mode = "report_only")),
    parent = asNamespace("SEMANTICA"))
  score <- function(items) {
    context$selected <- as.integer(ids %in% items)
    eval(quote(fit.function.v2(selected)), context)
  }
  list(ids = ids, context = context, score = score, content = content, spec = spec)
}
test_that("CON-01 native constraints precede content scoring", {
  x <- reformulation_content_fixture()
  form <- c("a", "d", "e", "h")
  expect_true(is.finite(x$score(form)))
  x$context$duplicate_cluster_id <- stats::setNames(c("dup", NA, NA, NA, "dup", NA, NA, NA), x$ids)
  expect_identical(x$score(form), -Inf)
  expect_identical(x$score(c("a", "b", "c", "d")), -Inf)
})
test_that("CON-02 content ranking orders indicators then supported items", {
  x <- reformulation_content_fixture()
  expect_gt(x$score(c("a","d","e","f")), x$score(c("a","b","e","f")))
  expect_gt(x$score(c("a","d","e","f")), x$score(c("a","d","f","h")))
  policy <- .semantica_content_policy(list(selected_counts = 3L, blueprint_id = "b", prepared_id = "p"),
    x$content)
  expect_gt(.semantica_content_preference(c("a","d","h"), policy)$score,
    .semantica_content_preference(c("a","b","c"), policy)$score)
})
test_that("CON-03 diagnostic geometry does not change content ranking", {
  x <- reformulation_content_fixture()
  form <- c("a","d","e","f")
  before <- x$score(form)
  x$context$cosine_sim_matrix[1L, 4L] <- x$context$cosine_sim_matrix[4L, 1L] <- .75
  expect_identical(x$score(form), before)
})
test_that("CON-04 wording changes invalidate applicable support", {
  factors <- list(
    Planning = list(description = "Plan ahead.", facets = list(Schedule = "Scheduling.")),
    Checking = list(description = "Verify plans.", facets = list(Review = "Reviewing.")))
  slots <- data.frame(slot_id = c("schedule", "review"), factor = c("Planning", "Checking"),
    Facet = c("Schedule", "Review"), indicator_id = c("schedule", "review"),
    context_id = "mock", instruction = c("Describe planning.", "Describe checking."),
    scoring_key = 1L, n_generate = 1L, min_supported = 1L)
  inputs <- list(factors = factors, slots = slots, population = "Synthetic", language = "English",
    response_format = "Frequency", protocol_id = "test", generation_id = "fixed")
  items <- data.frame(item_id = "i", slot_id = "schedule", item_text = "I make a schedule.")
  packet <- do.call(semantica_indicator_pool, c(inputs, list(items = items)))$review_packet
  ratings <- data.frame(review_key = packet$review_key, reviewer = c("a","b"),
    source = "human", status = "supported", rationale = "Synthetic")
  valid <- do.call(semantica_indicator_pool, c(inputs, list(items = items, ratings = ratings)))
  expect_identical(valid$eligible_ids, "i")
  items$item_text <- "I keep a schedule."
  expect_error(do.call(semantica_indicator_pool, c(inputs, list(items = items, ratings = ratings))), "stale")
})
test_that("CON-05 missing and unqualified review never counts as support", {
  x <- reformulation_content_fixture()
  policy <- .semantica_content_policy(x$spec, x$content)
  expect_identical(.semantica_content_preference(c("f","g","h","unknown"), policy)$supported_items, 0L)
})
test_that("CON-06 provisional reports retain unfavorable structural findings", {
  result <- list(best_items = c("a","d"), pfa_diagnostics = list(structure_disposition = "defer"))
  expect_identical(.semantica_provisional_decision(result, NULL)$structure$status, "defer")
})
test_that("CON-07 provisional reports cannot recommend items", {
  x <- reformulation_content_fixture()
  result <- list(best_items = c("a","d"), pfa_diagnostics = list(structure_disposition = "advance"))
  decision <- .semantica_provisional_decision(result, x$content)
  expect_identical(decision$structure$status, "advance")
  expect_identical(decision$recommended_items, character())
  expect_identical(decision$content$status, "declared_supported")
})
test_that("CON-08 native structural scoring policies still compose their scores", {
  plain <- .semantica_compose_score(.4, pfa = .8, pfa_active = TRUE, pfa_weight = .5)
  expect_equal(plain$proposal, .6)
  fitted <- .semantica_compose_score(.4, pfa = .8, pfa_active = TRUE, pfa_weight = .5,
    esem = .9, esem_active = TRUE, esem_weight = .5, stage = "final")
  expect_equal(fitted$score, .75)
})
test_that("CON-09 registered indicator signature and opt-in defaults are preserved", {
  expect_identical(names(formals(semantica_indicator_pool)), c("factors", "slots", "population",
    "language", "response_format", "items", "ratings", "protocol_id", "generation_id",
    "session", "scale_name", "scale_description", "seed"))
  expect_null(formals(semantica_indicator_pool)$items)
  expect_null(formals(semantica_indicator_pool)$session)
  expect_null(getOption("semantica.indicator_checkpoint_dir"))
})
test_that("CON-10 tied content scores have no structural tie-break", {
  x <- reformulation_content_fixture()
  one <- c("a","d","e","f")
  two <- c("b","d","e","h")
  x$context$cosine_sim_matrix[1L, 4L] <- x$context$cosine_sim_matrix[4L, 1L] <- .75
  expect_identical(x$score(one), x$score(two))
})
