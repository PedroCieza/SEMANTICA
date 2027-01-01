oracle_content_preference <- function(ids, supported_indicator, form_length) {
  stopifnot(length(ids) == form_length, !anyDuplicated(ids))
  represented <- unname(supported_indicator[ids])
  n_supported <- sum(!is.na(represented))
  n_indicators <- length(unique(stats::na.omit(represented)))
  raw <- (form_length + 1L) * n_indicators + n_supported
  list(distinct_indicators = n_indicators, supported_items = n_supported,
    unnormalized_score = raw, normalized_score = raw / (form_length * (form_length + 2L)))
}

oracle_theory_forms <- function(bank, quotas, excluded = character(), minimum_facets = integer()) {
  bank <- bank[!bank$item_id %in% excluded, , drop = FALSE]
  form_length <- sum(quotas)
  if (nrow(bank) < form_length) return(list())
  legal <- function(ids) {
    rows <- bank[match(ids, bank$item_id), , drop = FALSE]
    by_factor <- table(factor(rows$factor, levels = names(quotas)))
    by_facet <- table(factor(rows$Facet, levels = names(minimum_facets)))
    all(by_factor == quotas) && all(by_facet >= minimum_facets)
  }
  Filter(legal, utils::combn(bank$item_id, form_length, simplify = FALSE))
}
