# Fixed-form construct/context comparison on recorded vectors.
.redesign_cue_fit <- function(vectors, items, forms, seed = 2411L) {
  fields <- c("item_id", "construct", "context")
  if (!is.data.frame(items) || anyDuplicated(names(items)) || !all(fields %in% names(items)) ||
      !all(vapply(items[fields], .redesign_text, logical(1L), n = nrow(items))) ||
      anyDuplicated(items$item_id) || !is.list(forms) || !length(forms) ||
      !.redesign_text(names(forms), length(forms)) || anyDuplicated(names(forms)) ||
      !is.matrix(vectors) || !is.numeric(vectors) || !ncol(vectors) ||
      is.null(rownames(vectors)) || anyDuplicated(rownames(vectors)))
    stop("Supply identified forms, labels, and recorded vectors.", call. = FALSE)

  out <- lapply(forms, function(ids) {
    if (!.redesign_text(ids, length(ids)) || length(ids) < 4L || anyDuplicated(ids) ||
        !all(ids %in% items$item_id) || !all(ids %in% rownames(vectors)))
      stop("Form membership does not match the labels and vectors.", call. = FALSE)
    form <- items[match(ids, items$item_id), , drop = FALSE]
    trait <- stats::setNames(form$construct, ids)
    if (length(unique(trait)) != 2L)
      stop("The cue fixture requires two constructs.", call. = FALSE)
    v <- vectors[ids, , drop = FALSE]
    norms <- sqrt(rowSums(v^2))
    if (any(!is.finite(norms) | norms <= 0))
      stop("Vectors must be finite and nonzero.", call. = FALSE)
    S <- tcrossprod(v / norms)
    same_trait <- outer(trait, trait, "==")
    same_context <- outer(form$context, form$context, "==")
    within <- upper.tri(S)
    mean_for <- function(index) if (any(index)) mean(S[index]) else NA_real_
    trait_cos <- mean_for(within & same_trait & !same_context)
    context_cos <- mean_for(within & same_context & !same_trait)
    fit <- .semantica_preserve_caller_rng({
      set.seed(seed, kind = "Mersenne-Twister", normal.kind = "Inversion",
               sample.kind = "Rejection")
      compute_pfa_diagnostics(S, trait, unique(trait), extraction = "ml",
                              rotation = "promax", min_loading = .40, min_margin = .20)
    })
    d <- fit$item_diagnostics
    group <- if (is.null(d)) rep(NA_character_, length(ids)) else
      stats::setNames(d$dominant_pfa_component, d$item)[ids]
    weakest <- function(x) if (length(x) && all(is.finite(x))) min(x) else NA_real_
    data.frame(
      trait_cos = trait_cos, context_cos = context_cos, gap = trait_cos - context_cos,
      construct_ari = .semantica_adjusted_rand_index(unname(trait), group)$value,
      scenario_ari = .semantica_adjusted_rand_index(form$context, group)$value,
      weakest_loading = weakest(d$primary_loading), weakest_margin = weakest(d$loading_margin),
      disposition = semantica_pfa_gate(fit))
  })
  data.frame(form_id = names(forms), do.call(rbind, out), row.names = NULL)
}
