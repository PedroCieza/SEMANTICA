source("examples/semantica-benchmark-config.R",local=TRUE)
benchmark_selection_contract <- function(ids,task) {
  x <- task$items[match(ids,task$items$item_id),,drop=FALSE]
  if (!length(ids) || anyNA(x$item_id) || anyDuplicated(ids) || length(ids)!=sum(task$selected_counts)) return(FALSE)
  all(vapply(names(task$factors),function(f) {
    y <- x[x$factor==f,,drop=FALSE]; facets <- names(task$factors[[f]]$facets)
    nrow(y)==task$selected_counts[f] && (!length(facets) || all(facets %in% y$Facet))
  },logical(1)))
}
benchmark_response_fit <- function(ids,task,reference,data) {
  a <- reference$response_analysis
  if (is.null(a$estimator) || is.null(a$model_type) || !a$model_type %in% c("cfa","esem"))
    stop("Prespecify response estimator and model_type (cfa/esem).")
  safe <- sprintf("v%04d",seq_along(ids)); names(safe) <- ids
  z <- data[,ids,drop=FALSE]; names(z) <- safe
  fa <- task$items$factor[match(ids,task$items$item_id)]
  factors <- names(task$factors)
  syntax <- paste(vapply(seq_along(factors),function(k) {
    prefix <- if (a$model_type=="esem" && length(factors)>1L) 'efa("external")*' else ""
    vars <- if (nzchar(prefix)) safe else safe[fa==factors[k]]
    paste0(prefix,"F",k," =~ ",paste(vars,collapse=" + "))
  },character(1)),collapse="\n")
  args <- list(model=syntax,data=z,estimator=a$estimator,se="none")
  if (isTRUE(a$ordered)) args$ordered <- colnames(z)
  if (a$model_type=="esem" && length(factors)>1L) {
    if (is.null(a$rotation)) stop("Prespecify external ESEM rotation.")
    args$rotation <- a$rotation; args$rotation.args <- a$rotation_args %||% list()
  }
  warnings <- character()
  fit <- withCallingHandlers(do.call(lavaan::cfa,args),warning=function(w) {
    warnings <<- c(warnings,conditionMessage(w)); invokeRestart("muffleWarning")})
  converged <- isTRUE(lavaan::lavInspect(fit,"converged"))
  est <- if (converged) lavaan::lavInspect(fit,"est") else NULL
  proper <- converged && all(vapply(c("theta","psi"),function(k) {
    m <- est[[k]]; is.matrix(m) && all(is.finite(m)) && min(eigen(m,symmetric=TRUE,only.values=TRUE)$values)>= -1e-6
  },logical(1)))
  metrics <- if (converged) tryCatch(lavaan::fitMeasures(fit,c("cfi","tli","rmsea","srmr")),error=function(e) rep(NA_real_,4)) else setNames(rep(NA_real_,4),c("cfi","tli","rmsea","srmr"))
  criteria <- a$criteria
  adequacy <- NA
  if (is.list(criteria) && length(criteria)) {
    decisions <- vapply(names(criteria),function(k) {
      v <- metrics[k]; rule <- criteria[[k]]
      if (length(v)!=1L || !is.finite(v) || is.null(rule$threshold) || !is.finite(rule$threshold)) return(NA)
      if (identical(rule$direction,">=")) v>=rule$threshold else if (identical(rule$direction,"<=")) v<=rule$threshold else stop("Invalid response criterion direction.")
    },logical(1))
    adequacy <- if (!proper) FALSE else if (anyNA(decisions)) NA else all(decisions)
  }
  list(converged=converged,admissible=proper,criteria_met=adequacy,metrics=metrics,
    actual_n=nrow(z),warnings=warnings,syntax=syntax,fit=fit,estimator=a$estimator)
}
`%||%` <- function(x,y) if(is.null(x)) y else x
benchmark_external_evaluate <- function(outcome,task,reference) {
  if(isFALSE(outcome$source_integrity))
    return(list(status="not_assessed",Q=NA_real_,reason="source_integrity_failed",external_adequacy=NA))
  if (identical(outcome$status,"administrative_interruption"))
    return(list(status="not_assessed",Q=NA_real_,raw_fidelity=NA_real_,reason="administrative_interruption",external_adequacy=NA))
  if (!is.null(outcome$error) && !length(outcome$selected_ids))
    return(list(status="completed",Q=0,raw_fidelity=NA_real_,reason="terminal_method_failure",external_adequacy=NA))
  ids <- outcome$selected_ids
  if (!benchmark_selection_contract(ids,task))
    return(list(status="completed",Q=0,raw_fidelity=NA_real_,reason="count_or_facet_violation",external_adequacy=FALSE))
  content <- reference$content[ids]
  if (length(content)!=length(ids) || anyNA(content) || any(!content %in% c("pass","fail","uncertain")))
    return(list(status="not_assessed",Q=NA_real_,reason="missing_adjudicated_content",external_adequacy=NA))
  content_state <- if(any(content=="fail")) "failed" else if(any(content=="uncertain")) "withheld_uncertain" else "passed"
  fa <- task$items$factor[match(ids,task$items$item_id)]; factors <- names(task$factors)
  keys <- reference$scoring_keys[ids]
  if (anyNA(keys) || any(!keys %in% c(-1,1))) stop("Missing selection scoring keys.")
  fit <- NULL
  if (identical(reference$schema,"benchmark-truth-1")) {
    fidelity <- setNames(vapply(factors,function(f) {
      ii <- ids[fa==f]; w <- keys[ii]
      v <- as.numeric(crossprod(w,reference$Sigma[ii,ii,drop=FALSE] %*% w))
      cv <- as.numeric(crossprod(w,reference$Lambda[ii,,drop=FALSE] %*% reference$Phi[,f]))
      cv/sqrt(v*reference$Phi[f,f])
    },numeric(1)),factors)
    proper <- all(reference$truth_suitable[ids])
    if (is.na(proper)) stop("Incomplete population truth labels.")
    adequacy <- proper && content_state=="passed"
  } else if (identical(reference$schema,"benchmark-response-1")) {
    data <- reference$responses
    if (!is.null(reference$analysis_rows)) data <- data[reference$analysis_rows,,drop=FALSE]
    required_columns <- unique(c(task$items$item_id,unlist(reference$anchor_ids),unlist(reference$criterion_ids)))
    if (anyNA(data[,required_columns,drop=FALSE]) || nrow(data)<5L) stop("Response preprocessing/sample specification unresolved.")
    fidelity <- setNames(vapply(factors,function(f) {
      ii <- ids[fa==f]; anchor <- reference$anchor_ids[[f]]
      if (!length(anchor)) anchor <- reference$criterion_ids[[f]]
      if (!length(anchor) || length(intersect(ids,anchor))) stop("Missing or overlapping independent anchors.")
      ak <- reference$scoring_keys[anchor]
      if (anyNA(ak)) stop("Anchor scoring keys unavailable.")
      short <- as.numeric(as.matrix(data[,ii,drop=FALSE]) %*% keys[ii])/length(ii)
      target <- as.numeric(as.matrix(data[,anchor,drop=FALSE]) %*% ak)/length(anchor)
      as.numeric(stats::cor(short,target))
    },numeric(1)),factors)
    fit <- benchmark_response_fit(ids,task,reference,data)
    proper <- fit$admissible; adequacy <- if(content_state!="passed") FALSE else fit$criteria_met
  } else stop("Unknown external reference schema.")
  if (any(!is.finite(fidelity))) stop("External fidelity is unavailable; do not substitute zero.")
  list(status="completed",Q=if(content_state=="passed" && proper) max(0,min(fidelity)) else 0,
    Q_uncertain_content_usable=if(content_state %in% c("passed","withheld_uncertain") && proper) max(0,min(fidelity)) else 0,
    raw_fidelity=min(fidelity),factor_fidelity=fidelity,content_status=content_state,
    independent_admissibility=proper,external_adequacy=adequacy,response_fit=fit,
    reason=if(content_state!="passed") content_state else if(!proper) "independent_structure_failed" else "evaluated")
}
benchmark_evaluate_committed <- function(run_dir,task,reference_file) {
  selection_path <- file.path(run_dir,"outcome.rds")
  if (!file.exists(selection_path)) stop("Commit the selection outcome before evaluation.")
  outcome <- readRDS(selection_path); reference <- readRDS(reference_file)
  key <- benchmark_hash(list(outcome,task,benchmark_hash(reference),body(benchmark_external_evaluate),body(benchmark_response_fit),body(benchmark_selection_contract)))
  p <- file.path(run_dir,"external_evaluation.rds")
  if (file.exists(p)) {
    old <- readRDS(p); if(!identical(old$key,key)) stop("External evaluator/reference changed; retain prior evidence.")
    return(old$value)
  }
  value <- tryCatch(benchmark_external_evaluate(outcome,task,reference),error=function(e)
    list(status="evaluation_error",Q=NA_real_,reason=conditionMessage(e),external_adequacy=NA))
  benchmark_save(list(key=key,value=value),p)
  value
}
benchmark_exhaustive_oracle <- function(problem,max_subsets=10000L) {
  task <- problem$task
  # This oracle is intentionally restricted to one-per-facet problems.
  groups <- split(task$items$item_id,paste(task$items$factor,task$items$Facet))
  if (sum(task$selected_counts)!=length(groups)) stop("Oracle requires one item per facet.")
  n <- prod(lengths(groups)); if(n>max_subsets) stop("Exact oracle search-space cap exceeded.")
  grid <- expand.grid(groups,stringsAsFactors=FALSE)
  q <- vapply(seq_len(nrow(grid)),function(i) benchmark_external_evaluate(
    list(selected_ids=as.character(unlist(grid[i,]))),task,problem$evaluation)$Q,numeric(1))
  list(best_Q=max(q),selected_ids=as.character(unlist(grid[which.max(q),])),evaluated=n,global_within_declared_space=TRUE)
}
benchmark_finite_truth_evaluate <- function(outcome,task,reference,sample,response_analysis) {
  if(!identical(sample$schema,"benchmark-finite-population-sample-1") || !identical(sample$population_hash,benchmark_hash(reference))) stop("Finite sample/population identity mismatch.")
  if(!benchmark_selection_contract(outcome$selected_ids,task)) return(list(status="completed",Q=0,actual_n=sample$actual_n,reason="selection_contract_failed"))
  ids<-outcome$selected_ids;assignment<-setNames(task$items$factor,task$items$item_id)
  fidelity<-vapply(names(task$factors),function(f) {
    ii<-ids[assignment[ids]==f]
    score<-as.numeric(as.matrix(sample$responses[ii]) %*% reference$scoring_keys[ii])/length(ii)
    as.numeric(stats::cor(score,sample$latent[,f]))
  },numeric(1))
  fit_reference<-reference;fit_reference$response_analysis<-response_analysis
  fit<-benchmark_response_fit(ids,task,fit_reference,sample$responses)
  usable<-all(reference$content[ids]=="pass") && all(reference$truth_suitable[ids]) && fit$admissible
  list(status="completed",Q=if(usable) max(0,min(fidelity)) else 0,raw_fidelity=min(fidelity),
    factor_fidelity=fidelity,response_fit=fit,actual_n=sample$actual_n,
    endpoint="finite-sample secondary validation; not an additional selection replication")
}
