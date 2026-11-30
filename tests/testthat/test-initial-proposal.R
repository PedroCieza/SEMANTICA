test_that("an initial proposal respects native admission, facet and duplicate limits", {
  eligible <- list(A = letters[1:4], B = letters[5:8])
  assignment <- setNames(rep(c("A", "B"), each = 4L), letters[1:8])
  facets <- setNames(rep(c("x", "x", "y", "y"), 2L), letters[1:8])
  by_factor <- list(A = c("x", "y"), B = c("x", "y"))
  counts <- c(A = 2L, B = 2L)
  valid <- c("a", "c", "e", "g")
  propose <- function(ids, slot = 4L, clusters = NULL) .semantica_initial_proposal(ids, slot,
    eligible, assignment, counts, clusters, facets, by_factor, "balanced", 1L, 0L)
  expect_null(propose(NULL))
  expect_identical(propose(valid)$status, "ready")
  expect_identical(propose(valid, 0L)$status, "slot_unavailable")
  expect_identical(propose(c("a", "b", "e", "g"))$status, "infeasible")
  expect_identical(propose(c("a", "c", "e", "j"))$status, "infeasible")
  expect_identical(propose(c("a", "c", "e"))$status, "infeasible")
  expect_identical(propose(valid, clusters = c(a = "duplicate", c = "duplicate"))$status, "infeasible")
  expect_error(semantica_quality_config(initial_items = c("a", "a")), "unique")
})

test_that("a nomination binds exact wording and can fall back inside the same slot", {
  ids <- letters[1:8]
  wording <- setNames(paste("Item", ids), ids)
  metadata <- data.frame(item_text = unname(wording))
  nominee <- semantica_source_nomination(c("a", "b", "e", "g"), wording, "frozen test",
    "synthetic", fallback_items = c("a", "c", "e", "g"))
  expect_identical(semantica_quality_config(initial_items = nominee)$initial_items, nominee)
  expect_silent(.semantica_source_nomination_check(nominee, ids, metadata))
  metadata$item_text[1L] <- "Changed wording"
  expect_error(.semantica_source_nomination_check(nominee, ids, metadata), "wording")
  resolved <- .semantica_resolve_initial_proposal(nominee, 4L,
    list(A = ids[1:4], B = ids[5:8]), setNames(rep(c("A", "B"), each = 4L), ids),
    c(A = 2L, B = 2L), NULL, setNames(rep(c("x", "x", "y", "y"), 2L), ids),
    list(A = c("x", "y"), B = c("x", "y")), "balanced", 1L, 0L)
  expect_identical(resolved$nomination$source_status, "infeasible")
  expect_identical(resolved$nomination$attempted, "fallback")
  expect_identical(resolved$items, nominee$fallback_items)
  expect_identical(resolved$slot, 4L)
  nominee$source <- "changed"
  expect_error(semantica_quality_config(initial_items = nominee), "changed after construction")
})
