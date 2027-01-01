\name{semantica_run_theory}
\alias{semantica_run_theory}
\title{Run one stage of theory-governed construction}
\usage{
semantica_run_theory(
  stage, theory = NULL, resume = NULL, protocol_id = NULL,
  generation_id = NULL, session = NULL, seed = NULL, embed_session = NULL,
  batch_size = 12L, compute = NULL, content_evidence = NULL,
  unsupported_item_policy = NULL, selected_items = NULL, selection_seed = NULL,
  allow_internal_esem_computation = FALSE, internal_esem_authorization = NULL,
  diagnostics = "off", native_args = list(), output_dir, run_id = NULL
)
}
\arguments{
\item{stage}{One exact stage: generate, prepare, review or select.}
\item{theory}{Path to a native schema-v1 theory JSON, for generation.}
\item{resume}{A trusted previous workflow object, or the path to workflow-state.rds in its complete compatible committed stage directory.}
\item{protocol_id,generation_id,session,seed}{Generation protocol and pool IDs, native chat session and explicit seed.}
\item{embed_session,batch_size,compute}{Native embedding session, batch size and optional native compute configuration. NULL uses native CPU preparation defaults and retains embeddings.}
\item{content_evidence}{Explicit CSV path or NULL for the typed empty ledger, during review.}
\item{unsupported_item_policy}{Selection policy, exclude or allow_provisional.}
\item{selected_items,selection_seed,run_id}{Selection quota, explicit seed and fresh run ID. A nonscalar quota must name the exact factors.}
\item{allow_internal_esem_computation}{Explicit logical permission request. Default FALSE.}
\item{internal_esem_authorization}{Select-only researcher-supplied list or JSON path. Supply the reviewed state fingerprint and native registration. See the installed example for the record layout.}
\item{diagnostics}{Select-only native diagnostic policy. Authorized real-input selection requires off.}
\item{native_args}{Optional named ants, max_total_iter, search_patience, elite_k, resources, plots, verbose or console_language. Use serial resources. New output writes and optional refits through plotting are disabled.}
\item{output_dir}{Fresh output directory.}
}
\value{A sealed \code{semantica_theory_workflow} with committed stages, native objects and audit paths. For a successful selection use \code{semantica_items(result$result$native_result)}. Read the trusted \file{workflow-state.rds} with \code{readRDS()} and inspect it with the same accessor or \code{summary()}. The committed selection is terminal. A resume request verifies the state seal before rejecting the stage change. Use the same implementation for workflow states. The seal checks integrity and conveys no researcher authorization.}
\description{Uses prior theory to constrain native generation and wording-bound review to establish substantive evidence. Native content-first selection and semantic admission remain in force.}
\details{
Call generate first. Prepare and review can run in either order, followed by select. Resume trusted saved stages through \file{workflow-state.rds} with the full stage directory. The last atomically published file, \file{commitment.json}, binds the manifest and sealed state. The manifest includes the RDS, stage receipt and required stage artifacts. A receipt written earlier describes the stage outcome conditional on its final commitment. If publication fails, the surviving files are incomplete and cannot be resumed by path. Move or copy the entire directory to relocate it. Native objects are independently checked against their original generation identities. Trusted in-memory workflows use object and native identity checks independently of presentation paths. Reading an isolated trusted RDS for ordinary inspection does not verify a saved-stage commitment. This interface does not deserialize untrusted RDS or authenticate researcher authority. Workflows saved by earlier isolated development implementations require their original compatible installation. The installed example includes a provider-free empty-ledger known-answer check for the supplied synthetic verification state.

Complete the 16-field ledger from the native empty template using genuine judgments, retaining review key, wording hash, protocol, indicator and scoring identities. The worksheet includes wording for editing and is not importable as evidence. Use UTF-8 CSV with CSV-quoted commas, quotes and line breaks. Leave only optional fields blank. Preserve selection and evaluation roles. Review exports remain private and are not blinded packets.

The verified native path allows two applicable concordant declared human reviews to support an item. Strict eligibility excludes unsupported items. An explicit empty ledger stays unreviewed. With provisional eligibility a legal form may be selected with zero support and zero content-first objective. Native admission can exclude supported items on independent technical and semantic criteria. The objective adds no geometry tie-breaker. Internal selected-form ESEM is descriptive and does not determine the selected form. Permission for that computation is separate from content evidence and leaves empirical measurement validity not established.

For real selection, \code{summary(reviewed)$identities} shows the state and native identities needed for the authorization record. Obtain the actual researcher authorization reference and identity. Set the native scope to \code{descriptive_internal_semantic_proxy_esem}. Permission binds to the declared run and cannot be transferred to another run. Use a fresh run ID. Uniqueness across separate output directories is caller-managed. A denied request or another native block is reported without a success claim.

Call stages with only their applicable arguments. States are tied to the installed implementation and the R serialization environment. Changes to candidate, theory, evidence or embeddings invalidate applicable checks. Resume never regenerates items. The generation provenance reports recorded client model aliases, the recorded master seed, task seed requests and screening separately from declared human review. Provider enforcement and exact server model-file or quantization identity require separate runtime evidence. Summary fields distinguish PFA qualification from descriptive representation and preprocessing diagnostics, descriptive internal ESEM execution, substantive and participant evidence, and empirical validity. Native session transport retries remain as configured in the supplied session. The wrapper adds no retry or top-up. For sequential Unsloth Studio workflows, switch from the configured local chat model to the local embedding model between stages. An OpenAI-compatible local embedding protocol does not require cloud inference.
}
\examples{
# Provider-free lookup. This is an existing synthetic theory schema example.
system.file("extdata", "theory-specification.json", package = "SEMANTICA")
system.file("examples", "theory-public.R", package = "SEMANTICA")
\dontrun{
pool <- semantica_run_theory("generate", theory = "my-theory.json",
  protocol_id = "reviewed-v1", generation_id = "pool-001", session = chat_session,
  seed = 2026L, output_dir = "study/generation")
prepared <- semantica_run_theory("prepare", resume = pool, embed_session = embed_session,
  output_dir = "study/preparation")
reviewed <- semantica_run_theory("review", resume = prepared, content_evidence = NULL,
  output_dir = "study/review")
result <- semantica_run_theory("select", resume = reviewed,
  unsupported_item_policy = "allow_provisional", selected_items = 3L,
  selection_seed = 2027L, run_id = "form-001", allow_internal_esem_computation = TRUE,
  internal_esem_authorization = "researcher-registration.json", output_dir = "study/selection")
summary(result)
}
}
