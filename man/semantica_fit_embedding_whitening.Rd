\name{semantica_fit_embedding_whitening}
\alias{semantica_fit_embedding_whitening}
\alias{semantica_apply_embedding_whitening}
\title{Fit and apply experimental regularized embedding whitening}
\usage{
semantica_fit_embedding_whitening(reference, reference_id, max_condition = 2)

semantica_apply_embedding_whitening(embed_result, whitening, id_col = "item_id")
}
\arguments{
\item{reference}{A result of \code{\link{semantica_embed}} or
\code{\link{semantica_import_embeddings}} with at least three reference
vectors and a pinned encoder revision.}
\item{reference_id}{Nonempty identifier for the reference pool and version.}
\item{max_condition}{Upper bound on the linear transform's condition number.
The default is 2. A value of 1 applies reference centering alone.}
\item{embed_result}{A result from the same encoder configuration as the
reference. External encoders can record additional configuration as
\code{encoder_config_id} in their import provenance.}
\item{whitening}{A fitted \code{semantica_embedding_whitening} object.}
\item{id_col}{Item identifier column in the embedding result's item table.}
}
\description{
Fits a ridge-regularized inverse square root of the reference covariance,
after normalizing its rows and subtracting the reference mean. All directions
are retained. The apply function uses the frozen fit and normalizes the
transformed rows for cosine similarity.
}
\details{
Choose an independent reference pool before comparing outcomes, and retain
the original encoder vectors as a baseline. The whitened representation has
its own similarity scale and shares its encoder evidence with the raw view.
Qualification requires testing on held-out items and controls.
}
\value{
The fit function returns a \code{semantica_embedding_whitening} object with
the fit parameters and reference provenance. The apply function returns a
\code{semantica_embedding_result} with whitening provenance for
\code{\link{semantica_wrap}}.
}
\seealso{\code{\link{semantica_import_embeddings}}, \code{\link{semantica_wrap}}}
