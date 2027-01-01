test_that("C01-A/B: substantive eligibility governs semantic decoys and responds to evidence", {
  f <- fixture_theory_contract_inputs()
  status <- f$frozen$content_status[1:4, ]
  status$content_status[2:3] <- c("conflict", "ambiguous")
  status$native_eligibility[2:3] <- c("conflict", "ambiguous")
  status$countable_support[2:3] <- FALSE
  status$binding_exclusion[2L] <- TRUE
  status$adjudicated_indicator_id[2:3] <- NA_character_
  original <- .tg_content_eligibility(status, f$policy)
  expect_identical(original$content_eligible, c(TRUE, FALSE, FALSE, TRUE))
  exploratory <- f$policy
  exploratory$unsupported_item_policy <- "allow_provisional"
  expect_identical(.tg_content_eligibility(status, exploratory)$content_eligible,
    c(TRUE, FALSE, TRUE, TRUE))
  expect_identical(.tg_content_eligibility(status, exploratory)$countable_support,
    c(TRUE, FALSE, FALSE, TRUE))
  status[2L, ] <- f$frozen$content_status[2L, ]
  expect_true(.tg_content_eligibility(status, f$policy)$content_eligible[2L])
})

test_that("C01-C: the decision trace distinguishes actual native losses from earlier exclusions", {
  f <- fixture_theory_contract_inputs()
  status <- f$frozen$content_status[1:4, ]
  status$content_status[2L] <- "conflict"
  status$native_eligibility[2L] <- "conflict"
  status$countable_support[2L] <- FALSE
  status$binding_exclusion[2L] <- TRUE
  decisions <- .tg_content_eligibility(status, f$policy)
  native <- data.frame(item_id = c("A", "B", "D"), rule_id = "synthetic-native-retention",
    rule_source = "semantic_admission", evaluation_status = c("pass", "pass", "fail"),
    binding = TRUE)
  combined <- .tg_combine_admission(decisions, native)
  expect_identical(combined$decisions$final_eligible, c(TRUE, FALSE, NA, FALSE))
  expect_identical(combined$decisions$binding_reason_count, c(0L, 1L, 0L, 1L))
  b <- combined$trace[combined$trace$item_id == "B", ]
  expect_identical(b$evaluation_status, c("fail", "not_evaluated"))
  expect_identical(b$binding, c(TRUE, FALSE))
  d <- combined$trace[combined$trace$item_id == "D", ]
  expect_identical(d$rule_source, c("theory_content", "semantic_admission"))
  expect_identical(d$evaluation_status, c("pass", "fail"))
})
