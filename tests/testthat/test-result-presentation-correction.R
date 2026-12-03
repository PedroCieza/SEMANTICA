test_that("HTMT views use recorded criterion states and preserve the metric", {
  make_result <- function(state = NULL, active = FALSE, value = .7, status = NULL) {
    list(best_items = c("a", "b"), factor_assignment = c(a = "A", b = "B"),
      esem_result = list(htmt_max = value, htmt_status = status),
      model_info = list(htmt_threshold = .85),
      structural_diagnostics = list(criteria = if (!is.null(state))
        data.frame(criterion = "htmt_max", value = value, threshold = .6,
          direction = "<=", constraint_active = active, state = state)))
  }
  examples <- list(
    list(make_result(), "inactive", "0.700 (descriptive)", NA),
    list(make_result("inactive"), "inactive", "0.700 (descriptive)", NA),
    list(make_result("met", value = .5, active = TRUE), "met", "[REFERENCE MET]", TRUE),
    list(make_result("not_met", active = TRUE), "not_met", "[REFERENCE NOT MET]", FALSE),
    list(make_result("met"), "inactive", "0.700 (descriptive)", NA),
    list(make_result("met", active = TRUE, value = 0, status = "unavailable"),
      "unavailable", "Unavailable", NA),
    list(make_result(value = NA_real_), "unassessed", "Unassessed", NA),
    list(make_result(status = "not_applicable"), "not_applicable", "Not applicable", NA)
  )
  for (example in examples) {
    result <- example[[1L]]
    saved <- serialize(result, NULL)
    record <- .semantica_present_htmt_v1(result)
    expect_identical(record$state, example[[2L]])
    expect_match(.semantica_present_htmt_text_v1(record, 3L), example[[3L]], fixed = TRUE)
    plot <- plot_dfi_gauges(result)
    htmt <- plot$data[plot$data$criterion == "htmt_max", ]
    expect_identical(htmt$pass, example[[4L]])
    expect_identical(htmt$observed, record$value)
    expect_identical(serialize(result, NULL), saved)
  }
})
