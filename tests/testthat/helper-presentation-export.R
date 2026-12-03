presentation_export_fixture <- function() {
  structure(list(
    best_items = c("i1", "i2"),
    selected_item_metadata = data.frame(
      ID = c("i1", "i2"), Dimension = c("A", "B"),
      item = c("One", "Two"), stringsAsFactors = FALSE
    ),
    fit_indices = c(cfi = NA_real_, rmsea = NA_real_, srmr = NA_real_),
    reproducibility = list(resolved_config = list(generation = list(language = "English")))
  ), class = c("semantica_full_pipeline_result", "list"))
}
