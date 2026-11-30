source("examples/semantica-benchmark-config.R",local=TRUE)
benchmark_save <- function(value,path) {
  dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
  tmp <- tempfile(tmpdir=dirname(path)); on.exit(if(file.exists(tmp)) unlink(tmp),add=TRUE)
  saveRDS(value,tmp,version=3)
  if (file.exists(path)) {
    old <- readRDS(path)
    if (!identical(old,value)) stop("Immutable artifact already exists with different content: ",path)
    return(invisible(path))
  }
  if (!file.rename(tmp,path)) stop("Cannot commit ",path)
  invisible(path)
}
benchmark_commit <- function(value,path) {
  dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
  tmp <- tempfile(tmpdir=dirname(path)); backup <- paste0(path,".bak")
  on.exit(if(file.exists(tmp)) unlink(tmp),add=TRUE); saveRDS(value,tmp,version=3)
  if (file.exists(path)) {
    if (file.exists(backup)) stop("Unresolved backup: ",backup)
    if (!file.rename(path,backup)) stop("Cannot back up record.")
  }
  if (!file.rename(tmp,path)) stop("Cannot commit record; prior version retained.")
  if (file.exists(backup)) unlink(backup)
  invisible(path)
}
benchmark_prepare_problem <- function(problem,output_dir,compute=SEMANTICA::semantica_compute_config(retain_embeddings=TRUE)) {
  provenance<-problem$selection$provenance
  if(is.null(provenance) && "E1" %in% problem$task$experiment_eligibility)
    provenance<-list(origin="synthetic_generator",model="analytic-geometric-proxy",revision="1",content_policy="task_blueprint")
  if(is.null(provenance)) stop("Recorded banks require actual embedding provenance.")
  p <- SEMANTICA::semantica_prepare_inputs(problem$selection$items,problem$selection$embeddings,
    problem$task$factors,problem$selection$references,compute=compute,
    provenance=provenance)
  benchmark_save(p,file.path(output_dir,"selection_input.rds"))
  benchmark_save(problem$evaluation,file.path(output_dir,"evaluation_reference.rds"))
  # A selector receives only this sanitized task, never a reference filename/payload.
  selection_task <- problem$task[c("task_id","description","factors","items","selected_counts","language","scoring_keys")]
  selection_task$items <- p$items[c("item_id","factor","Facet","item_text")]
  selection_task$scoring_keys <- selection_task$scoring_keys[p$items$item_id]
  benchmark_save(selection_task,file.path(output_dir,"selection_task.rds"))
  benchmark_save(list(pool_id=p$pool_id,representation_id=p$representation_id,
    prepared_hash=benchmark_hash(p),evaluation_hash=benchmark_hash(problem$evaluation),
    task_hash=benchmark_hash(selection_task)),file.path(output_dir,"manifest.rds"))
  invisible(list(pool_id=p$pool_id,representation_id=p$representation_id,path=normalizePath(output_dir,winslash="/")))
}
benchmark_bank_problem <- function(task,embeddings,references,responses,content_review) {
  required <- unique(c(task$items$item_id,unlist(task$anchor_ids),unlist(task$criterion_ids)))
  if (!all(required %in% colnames(responses)) || !is.data.frame(content_review) ||
      !all(c("item_id","status") %in% names(content_review)) || anyDuplicated(content_review$item_id))
    stop("Complete independent responses and adjudicated content identities are required.")
  if (!all(required %in% names(task$scoring_keys))) stop("Candidate and reference scoring keys are required.")
  rule <- task$preprocessing$missing_rule
  if (is.null(rule) || !rule %in% c("complete_case_all_registered_items","no_missing")) stop("Prespecify an implemented missing-data rule.")
  rows <- if (rule=="complete_case_all_registered_items") which(stats::complete.cases(responses[,required,drop=FALSE])) else seq_len(nrow(responses))
  if (length(rows)<5L || anyNA(responses[rows,required,drop=FALSE])) stop("Unresolved or insufficient response sample.")
  list(task=task,selection=list(items=task$items,embeddings=embeddings,references=references,provenance=task$embedding_provenance),
    evaluation=list(schema="benchmark-response-1",responses=responses,analysis_rows=rows,anchor_ids=task$anchor_ids,
      criterion_ids=task$criterion_ids,scoring_keys=task$scoring_keys,
      factor_assignment=setNames(task$items$factor,task$items$item_id),
      content=setNames(content_review$status,content_review$item_id),response_analysis=task$response_analysis,
      missing_data=task$preprocessing,respondent_group=task$respondent_group))
}
