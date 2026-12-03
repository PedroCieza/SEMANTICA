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


test_that("legacy named fit metrics and saved results retain exact HTMT evidence", {
  original <- presentation_export_fixture()
  export_directory <- withr::local_tempdir()
  original_export <- semantica_export(original, prefix = file.path(export_directory, "original"),
    quiet = TRUE)
  expect_true(all(file.exists(unlist(original_export[c("selected_items", "summary", "config")]))))
  raw <- original
  raw$fit_indices <- c(raw$fit_indices, htmt_max = .72)
  expect_identical(semantica_items(raw, details = TRUE), semantica_items(original, details = TRUE))
  vector_report <- .semantica_present_htmt_v1(raw)
  expect_identical(vector_report$value, .72)
  expect_identical(vector_report$state, "inactive")
  expect_true(is.na(vector_report$threshold))

  list_raw <- raw
  list_raw$fit_indices <- as.list(raw$fit_indices)
  expect_identical(.semantica_present_htmt_v1(list_raw), vector_report)
  missing <- raw
  missing$fit_indices <- c(cfi = .96, htmt_max_legacy = .72)
  expect_identical(.semantica_present_htmt_v1(missing)$state, "unassessed")
  missing$fit_indices <- c(cfi = .96, htmt_max = NA_real_)
  expect_true(is.na(.semantica_present_htmt_v1(missing)$value))
  unavailable <- raw
  unavailable$htmt_status <- "unavailable"
  expect_identical(.semantica_present_htmt_v1(unavailable)$state, "unavailable")
  expect_true(is.na(.semantica_present_htmt_v1(unavailable)$value))

  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path), add = TRUE)
  saveRDS(raw, path)
  loaded <- semantica_load_bundle(path)
  expect_identical(loaded$fit_indices, raw$fit_indices)
  expect_match(paste(capture.output(print(summary(loaded))), collapse = "\n"),
    "0.720 (descriptive)", fixed = TRUE)
  expect_identical(loaded$selected_item_metadata, original$selected_item_metadata)
  exported <- semantica_export(loaded, prefix = file.path(export_directory, "legacy"), quiet = TRUE)
  expect_identical(readLines(exported$selected_items), readLines(original_export$selected_items))
  report <- paste(readLines(exported$summary), collapse = "\n")
  expect_match(report, "0.720 (descriptive)", fixed = TRUE)
  expect_false(grepl("REFERENCE MET", report, fixed = TRUE))
})
