.semantica_whitening_encoder <- function(result) {
  provenance <- result$representation_provenance %||%
    result$embedding_diagnostics$representation_provenance %||% list()
  if (!is.null(provenance$embedding_whitening) || !is.null(provenance$anchor_profile)) {
    stop("Whitening requires original encoder vectors.", call. = FALSE)
  }
  model <- provenance$model %||% result$embed_model
  revision <- provenance$model_revision %||% provenance$model_version
  known <- function(value) {
    is.character(value) && length(value) == 1L && !is.na(value) &&
      nzchar(trimws(value)) && tolower(trimws(value)) != "unknown"
  }
  if (!known(model) || !known(revision)) {
    stop("Whitening requires a recorded encoder model and pinned revision.", call. = FALSE)
  }
  fields <- c("provider", "task", "analysis_intent", "provider_task", "instruction",
    "instruction_applied", "instruction_fingerprint", "pooling", "quantization",
    "model_precision", "encoder_config_id")
  settings <- stats::setNames(lapply(fields, function(field) provenance[[field]]), fields)
  c(list(model = model, revision = revision, dimension = ncol(result$embeddings),
    feature_names = colnames(result$embeddings)), settings)
}

.semantica_whitening_unit_rows <- function(x) {
  norms <- sqrt(rowSums(x^2))
  if (any(!is.finite(norms) | norms <= .Machine$double.eps)) {
    stop("Whitening requires finite, nonzero row norms.", call. = FALSE)
  }
  x / norms
}

#' Fit experimental regularized whitening on reference embeddings
#'
#' Fits a centered, ridge-regularized inverse square root of the reference
#' covariance. All directions are retained, including those outside the
#' estimated covariance span. The input rows are L2 normalized first. Choose
#' a reference pool independent of the intended evaluation before comparing
#' outcomes. A fitted object applies to its recorded encoder configuration.
#' External encoders can record additional settings as `encoder_config_id`
#' in the provenance passed to [semantica_import_embeddings()].
#'
#' @param reference Result of [semantica_embed()] or [semantica_import_embeddings()]
#'   with at least three reference vectors and a pinned encoder revision.
#' @param reference_id Nonempty identifier for the reference pool and version.
#' @param max_condition Upper bound on the linear transform's condition number.
#'   The default value is 2. A value of 1 applies reference centering alone.
#' @return A `semantica_embedding_whitening` object with fit parameters and provenance.
#' @export
semantica_fit_embedding_whitening <- function(reference, reference_id, max_condition = 2) {
  if (!is.character(reference_id) || length(reference_id) != 1L || is.na(reference_id) ||
      !nzchar(trimws(reference_id))) {
    stop("Provide a nonempty 'reference_id'.", call. = FALSE)
  }
  if (!is.numeric(max_condition) || length(max_condition) != 1L || !is.finite(max_condition) ||
      max_condition < 1 || max_condition > 1 / sqrt(.Machine$double.eps)) {
    stop("'max_condition' must be at least 1 and at most 1 / sqrt(machine epsilon).", call. = FALSE)
  }
  encoder <- .semantica_whitening_encoder(reference)
  x <- .semantica_whitening_unit_rows(.semantica_validate_embedding_matrix(reference$embeddings))
  if (nrow(x) < 3L) stop("Whitening requires at least three reference vectors.", call. = FALSE)
  center <- colMeans(x)
  centered <- sweep(x, 2L, center, "-")
  # A global scaling cancels in cosine. In units of the ridge, the inverse
  # square root is identity off the covariance span and has weights in [1/k, 1].
  decomposition <- svd(centered, nu = 0L, nv = min(nrow(x) - 1L, ncol(x)))
  largest <- decomposition$d[1L]
  if (largest <= sqrt(.Machine$double.eps)) {
    stop("Reference embeddings have no usable directional variation.", call. = FALSE)
  }
  keep <- seq_along(decomposition$d) <= ncol(decomposition$v) &
    decomposition$d > largest * .Machine$double.eps * max(dim(x))
  components <- which(keep)
  weights <- 1 / sqrt(1 + (max_condition^2 - 1) * (decomposition$d[components] / largest)^2)
  value <- list(method = "ridge_whitening", version = 1L, encoder = encoder,
    reference_id = reference_id, reference_n = nrow(x),
    reference_sha256 = digest::digest(x, algo = "sha256"), max_condition = max_condition,
    center = center, basis = decomposition$v[, components, drop = FALSE], weights = weights)
  value$id <- .semantica_object_md5(value)
  structure(value, class = "semantica_embedding_whitening")
}

.semantica_validate_whitening <- function(whitening) {
  if (!inherits(whitening, "semantica_embedding_whitening"))
    stop("Use a fitted 'semantica_embedding_whitening' object.", call. = FALSE)
  value <- unclass(whitening)
  if (is.null(value$id) || !identical(value$id, .semantica_object_md5(value[names(value) != "id"])))
    stop("The fitted whitening object changed after fitting.", call. = FALSE)
}

#' Apply a fitted experimental embedding whitening transform
#'
#' Applies the frozen reference transform and L2 normalizes the resulting rows.
#' Retain the original embedding result for direct comparison. The whitened
#' view shares its encoder with the original and has its own similarity scale.
#'
#' @param embed_result Result of [semantica_embed()] or [semantica_import_embeddings()].
#' @param whitening Fitted object from [semantica_fit_embedding_whitening()].
#' @param id_col Item identifier column in `embed_result$items_tbl`.
#' @return A `semantica_embedding_result` suitable for [semantica_wrap()].
#' @export
semantica_apply_embedding_whitening <- function(embed_result, whitening, id_col = "item_id") {
  .semantica_validate_whitening(whitening)
  encoder <- .semantica_whitening_encoder(embed_result)
  if (!identical(encoder, whitening$encoder)) {
    stop("Embedding encoder configuration differs from the whitening reference.", call. = FALSE)
  }
  x <- .semantica_whitening_unit_rows(.semantica_validate_embedding_matrix(embed_result$embeddings))
  centered <- sweep(x, 2L, whitening$center, "-")
  offsets <- sweep(centered %*% whitening$basis, 2L, whitening$weights - 1, "*")
  transformed <- centered + tcrossprod(offsets, whitening$basis)
  provenance <- embed_result$representation_provenance %||%
    embed_result$embedding_diagnostics$representation_provenance %||% list()
  record <- whitening[c("method", "version", "id", "reference_id", "reference_n",
    "reference_sha256", "max_condition")]
  semantica_import_embeddings(transformed, embed_result$items_tbl, id_col = id_col,
    normalize = TRUE, provider = encoder$provider %||% "external", model = encoder$model,
    model_version = encoder$revision, task = encoder$task %||% encoder$analysis_intent,
    instruction = encoder$instruction, source = provenance$source,
    provenance = list(representation = "regularized_whitening", embedding_whitening = record,
      encoder_provenance = provenance))
}
