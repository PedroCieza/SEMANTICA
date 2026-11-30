# Final qualification for the DECLARED study. Sourcing makes no provider calls.
.ssr <- new.env(parent = globalenv())
sys.source("examples/hexaco-simulation-runner.R", envir = .ssr)

.ssr$hash <- function(x) SEMANTICA:::.semantica_bytes_md5(serialize(x,NULL,version=2L))
.ssr$save <- function(x,path) {
  dir.create(dirname(path),recursive=TRUE,showWarnings=FALSE)
  if(file.exists(path)) stop("Refusing to overwrite evidence: ",path)
  tmp <- tempfile(tmpdir=dirname(path)); on.exit(unlink(tmp),add=TRUE)
  saveRDS(x,tmp,version=3L); if(!file.rename(tmp,path)) stop("Could not commit ",path)
}
.ssr$read <- function(path) if(file.exists(path)) readRDS(path) else NULL
.ssr$hashes <- function(h) {
  if(!identical(h,tools::md5sum(names(h)))) stop("Frozen source/evidence changed; preserve this collection and investigate.")
  invisible(TRUE)
}
.ssr$bind <- function(rows) {
  rows <- Filter(Negate(is.null),rows); if(!length(rows)) return(data.frame())
  columns <- unique(unlist(lapply(rows,names)))
  do.call(rbind,lapply(rows,function(x) { for(k in setdiff(columns,names(x))) x[[k]] <- NA; x[columns] }))
}
.ssr$count <- function(x) {
  stopifnot(is.numeric(x),length(x)==1L,!is.na(x),x>=0,is.infinite(x)||x==floor(x)); invisible(x)
}
.ssr$outside <- function(path,protected) {
  parent <- dirname(path); suffix <- basename(path)
  while(!dir.exists(parent)) {
    next_parent <- dirname(parent)
    if(identical(next_parent,parent)) stop("Cannot resolve output parent.")
    suffix <- file.path(basename(parent),suffix); parent <- next_parent
  }
  target <- gsub("\\\\","/",file.path(normalizePath(parent,winslash="/",mustWork=TRUE),suffix))
  parts <- strsplit(target,"/",fixed=TRUE)[[1]]; canonical <- character()
  for(part in parts) {
    if(part==".") next
    if(part=="..") { if(length(canonical)<=1L) stop("Invalid output traversal."); canonical <- head(canonical,-1L) } else canonical <- c(canonical,part)
  }
  target <- paste(canonical,collapse="/")
  for(p in protected) if(startsWith(tolower(paste0(target,"/")),tolower(paste0(normalizePath(p,winslash="/",mustWork=TRUE),"/"))))
    stop("Readiness output must be outside original evidence and the main collection.")
  dir.create(dirname(target),recursive=TRUE,showWarnings=FALSE); target
}
.ssr$unlock <- function(lock,output) {
  path <- normalizePath(lock,winslash="/",mustWork=TRUE)
  stopifnot(dirname(path)==normalizePath(output,winslash="/"),basename(path)==".running")
  unlink(path,recursive=TRUE)
}
.ssr$locale <- function(main,code) {
  before <- c(LC_CTYPE=Sys.getlocale("LC_CTYPE"),LC_COLLATE=Sys.getlocale("LC_COLLATE"))
  on.exit(for(k in names(before)) invisible(Sys.setlocale(k,before[[k]])),add=TRUE)
  values <- c(LC_CTYPE=main$execution_locale,LC_COLLATE=main$environment$collation)
  for(k in names(values)) if(!identical(Sys.setlocale(k,values[[k]]),values[[k]])) stop("Frozen locale is unavailable: ",values[[k]])
  force(code)
}
.ssr$sources <- function(main) c(main$sources,tools::md5sum(c(
  "examples/semantica-study-readiness.R","examples/semantica-study-readiness.md",
  "examples/test-semantica-study-readiness.R","examples/hexaco-continuous-study-design.md")))
.ssr$main <- function(directory) {
  p <- file.path(directory,"design/prospective-specification.rds")
  x <- readRDS(p); .ssr$hashes(x$sources)
  stopifnot(identical(x$schema,"hexaco-execution-v2"),nrow(x$plan)==2200L,
    !anyDuplicated(x$plan$run_id),!anyDuplicated(x$plan$seed),all(table(x$plan$condition_id)==100L),
    identical(x$science$esem_utility,"continuous_balanced"),x$science$pool_per_factor==40L,
    x$science$selected_per_factor==4L,x$common$ants==90L,x$common$search_patience==50L,
    x$common$max_total_iter==100L,x$common$max_esem_fits==300L,x$wall_seconds==3600,
    identical(x$common$quality$psychometric_guard_action,"report_only"),
    identical(x$common$quality$final_selection_mode,"scalar"),!x$common$quality$final_structure_repair,
    identical(x$common$diagnostics$semantic_n_execution,"isolated"),x$common$diagnostics$semantic_n_max_seconds==30)
  stopifnot(isTRUE(x$require_model_identity),identical(x$deployment$identity_status,"operator_confirmed_files"))
  weights <- .ssr$hexaco_original_conditions()
  first <- x$plan[x$plan$replication==1L,,drop=FALSE]
  j <- match(first$condition_id,weights$condition_id)
  stopifnot(nrow(first)==22L,!anyNA(j),!anyDuplicated(j),
    identical(first$esem_weight,weights$esem_weight[j]),identical(first$pfa_weight,weights$pfa_weight[j]))
  x
}
.ssr$pool <- function(bundle,main) {
  p <- readRDS(bundle); if(!is.null(p$pool)) p <- p$pool
  required <- c("items","embeddings","factors","reference_embeddings")
  if(!all(required %in% names(p))) stop("Saved pool lacks complete prepared-input components.")
  item <- p$items; factors <- main$common$factors
  stopifnot(is.data.frame(item),nrow(item)==240L,all(c("item_id","factor","Facet","item_text") %in% names(item)),
    !anyNA(item$item_id),!anyDuplicated(item$item_id),is.matrix(p$embeddings),
    nrow(p$embeddings)==240L,ncol(p$embeddings)==768L,all(is.finite(p$embeddings)),
    identical(rownames(p$embeddings),item$item_id),all(rowSums(p$embeddings^2)>0))
  for(f in names(factors)) {
    ii <- item$factor==f; facets <- names(factors[[f]]$facets)
    stopifnot(sum(ii)==40L,all(table(factor(item$Facet[ii],levels=facets))==10L),all(item$Facet[ii] %in% facets))
  }
  refs <- p$reference_embeddings
  ids <- c(paste0("factor::",names(factors)),unlist(lapply(names(factors),function(f)
    paste0("facet::",f,"::",names(factors[[f]]$facets))),use.names=FALSE))
  stopifnot(is.matrix(refs$vectors),ncol(refs$vectors)==768L,all(is.finite(refs$vectors)),
    !anyDuplicated(rownames(refs$vectors)),all(ids %in% rownames(refs$vectors)),
    all(rowSums(refs$vectors^2)>0),is.character(refs$texts),all(ids %in% names(refs$texts)))
  # Require the exact declared theory/compute context; never silently substitute
  # new definitions or representations to obtain a more favorable result.
  if(!identical(p$factors,factors) || !identical(p$compute,main$common$compute))
    stop("Saved pool theory/compute context differs from the frozen study; choose a matching bundle.")
  p
}
.ssr$review <- function(calibration_dir,main) {
  path <- file.path(calibration_dir,"specification.rds"); spec <- readRDS(path)
  .ssr$hashes(spec$sources); .ssr$hashes(spec$source_evidence)
  .ssr$hashes(readRDS(file.path(calibration_dir,"input-hashes.rds")))
  table <- read.csv(file.path(calibration_dir,"fair-alignment.csv"),stringsAsFactors=FALSE)
  blocked <- table[table$raw_adequate_forms>0 & table$native_legal_adequate_forms==0 &
    grepl("native_duplicate_clusters",table$adequate_form_exclusions),,drop=FALSE]
  records <- list(); evidence <- c(path,file.path(calibration_dir,c("input-hashes.rds","fair-alignment.csv","fixed-context-policies.csv")))
  for(i in seq_len(nrow(blocked))) {
    id <- blocked$case_id[i]; folder <- file.path(calibration_dir,"pools",id)
    reference_path <- file.path(folder,"reference.rds")
    reference <- readRDS(reference_path); opt <- reference$result$advanced$optimization
    captured <- reference$diagnostic$context; matrix <- captured$values$cosine_sim_matrix
    threshold <- opt$duplicate_clusters$threshold
    recomputed <- SEMANTICA:::identify_duplicate_clusters(matrix,captured$values$item.vector,
      threshold=threshold,exact_threshold=max(.9995,threshold),factor_assignment=captured$values$item.factor.lookup)
    same <- identical(recomputed$item_cluster,captured$extra$duplicate_cluster_id)
    records[[length(records)+1L]] <- data.frame(finding=paste0("duplicate_exclusion_",id),
      policy_reproduced=same,classification=if(same) "declared_semantic_redundancy_proxy_limitation" else "unresolved_implementation_disagreement",
      detail=paste("Raw population-adequate form is excluded by the recorded semantic duplicate rule at threshold",threshold,
        "; this does not establish that real item wording was wrongly classified."))
    evidence <- c(evidence,reference_path)
  }
  policies <- read.csv(file.path(calibration_dir,"fixed-context-policies.csv"),stringsAsFactors=FALSE)
  w21 <- policies[policies$condition_id=="W21",,drop=FALSE]
  records[[length(records)+1L]] <- data.frame(finding="W21_population_ranking_conflict",policy_reproduced=nrow(w21)==5L&&all(w21$native_context_reproduced),
    classification="documented_objective_tradeoff",
    detail="Native scalar scores reproduced in the preceding audit. Hidden synthetic response adequacy and embedding-proxy utility are different targets; all 22 declared weights remain in the study.")
  records[[length(records)+1L]] <- data.frame(finding="calibration_scope",policy_reproduced=TRUE,
    classification="declared_scope_boundary",
    detail="Readiness concerns semantic selection and structural proxies. Human response recovery, real content validity and a universally strong scale are not established.")
  list(records=.ssr$bind(records),evidence=tools::md5sum(unique(evidence)))
}
.ssr$arguments <- function(spec,row,folder) {
  args <- spec$main$common
  args$llm <- NULL; args$chat_model <- spec$main$models$chat_model; args$embed_model <- spec$main$models$embed_model
  args$esem_weight <- row$esem_weight; args$run_esem_during_search <- row$esem_weight>0
  args$pfa <- SEMANTICA::semantica_pfa_config(mode="objective",weight=row$pfa_weight,during_search=TRUE,every=1L)
  args$checkpoint_dir <- folder; args$seed <- row$seed; args$verbose <- TRUE
  attr(args,"hexaco_environment") <- spec$main$environment
  attr(args,"hexaco_deployment") <- spec$main$deployment
  attr(args,"hexaco_prepared_bundle") <- readRDS(file.path(spec$output_dir,"pool.rds"))
  args
}
.ssr$native_settings <- function(frame) {
  fields <- c("ants","search_patience","max_total_iter","max_esem_fits","esem_every","esem_cadence_mode",
    "esem_weight","pfa_weight","pfa_mode","pfa_every","pfa_failure_policy","dfi_mode","semantic_esem_score_mode",
    "psychometric_guard_action","final_structure_repair","final_selection_mode","elite_multicriteria_rerank",
    "objective_polish","dup_threshold","facet_constraint_mode","facet_min_per_facet")
  if(!all(vapply(fields,exists,logical(1L),envir=frame,inherits=FALSE))) stop("Native audit fields changed.")
  x <- mget(fields,frame,inherits=FALSE)
  x$matrix_hash <- .ssr$hash(get("cosine_sim_matrix",frame,inherits=FALSE))
  x$item_vector_hash <- .ssr$hash(get("item.vector",frame,inherits=FALSE))
  x
}
.ssr$child <- function(root,args,destination,secrets) {
  setwd(root); source("examples/semantica-study-readiness.R",local=TRUE,encoding="UTF-8")
  child <- .ssr$hexaco_runner_child
  # Exactly one audited loader expression is extended in a private copy. The
  # entire existing runner, fitting, finalization and exception logic is retained.
  original <- quote(pkgload::load_all(root, quiet = TRUE, export_all = FALSE))
  replacement <- quote({
    pkgload::load_all(root,quiet=TRUE,export_all=FALSE)
    prohibited <- function(...) {
      path <- file.path(dirname(destination),"offline-contract-violation.rds")
      if(!file.exists(path)) .ssr$save(list(provider_entrypoint_attempted=TRUE),path)
      stop("OFFLINE CONTRACT: provider request prohibited.")
    }
    native_run <- SEMANTICA::semantica_run_custom
    native_heuristic <- SEMANTICA:::compute_item_heuristics
    observed_run <- function(...) {
      call <- list(...)
      fields <- c("seed","ants","search_patience","max_total_iter","max_esem_fits","esem_weight",
        "run_esem_during_search","pfa","esem","quality","diagnostics","fit_calibration","resources")
      .ssr$save(call[fields],file.path(dirname(destination),"public-call.rds"))
      do.call(native_run,call)
    }
    observed_heuristic <- function(...) {
      before <- get0(".Random.seed",.GlobalEnv,inherits=FALSE)
      settings <- .ssr$native_settings(parent.frame())
      .ssr$save(settings,file.path(dirname(destination),"native-settings.rds"))
      if(!identical(before,get0(".Random.seed",.GlobalEnv,inherits=FALSE))) stop("Readiness observer changed RNG.")
      native_heuristic(...)
    }
    testthat::local_mocked_bindings(semantica_run_custom=observed_run,compute_item_heuristics=observed_heuristic,
      semantica_connect=prohibited,.call_chat=prohibited,.call_embed=prohibited,.package="SEMANTICA")
    testthat::local_mocked_bindings(req_perform=prohibited,.package="httr2")
  })
  hits <- 0L
  walk <- function(x) {
    if(identical(x,original)) { hits <<- hits+1L; return(replacement) }
    if(is.call(x)||is.expression(x)) for(i in seq_along(x))
      if(!identical(x[[i]],quote(expr=))) x[i] <- list(walk(x[[i]]))
    x
  }
  body(child) <- walk(body(child))
  if(hits!=1L) stop("Runner loader contract changed; offline adapter refused.")
  environment(child) <- environment()
  child(root,args,destination,secrets)
}

.ssr$audit <- function(spec,row,folder,outcome) {
  checks <- list()
  add <- function(name,passed,detail="",required=TRUE) checks[[length(checks)+1L]] <<-
    data.frame(check=name,passed=isTRUE(passed),required=required,detail=detail)
  equal <- function(a,b) isTRUE(all.equal(a,b,tolerance=1e-8,check.attributes=FALSE))
  expected <- .ssr$arguments(spec,row,folder)
  call <- .ssr$read(file.path(folder,"public-call.rds"))
  add("public_call_observed",!is.null(call))
  add("offline_provider_contract",!file.exists(file.path(folder,"offline-contract-violation.rds")))
  if(!is.null(call)) for(k in names(call)) add(paste0("public:",k),identical(call[[k]],expected[[k]]))
  settings <- .ssr$read(file.path(folder,"native-settings.rds"))
  if(!is.null(settings)) {
    wanted <- list(ants=expected$ants,search_patience=expected$search_patience,
      max_total_iter=expected$max_total_iter,max_esem_fits=expected$max_esem_fits,
      esem_weight=row$esem_weight,pfa_weight=row$pfa_weight,pfa_mode="objective",pfa_every=1L,
      esem_every=if(is.null(expected$esem$esem_every)) eval(formals(SEMANTICA:::ACO_with_ESEM)$esem_every) else expected$esem$esem_every,
      esem_cadence_mode=expected$esem$cadence_mode,
      dfi_mode=expected$fit_calibration$dfi_mode,semantic_esem_score_mode=expected$esem$score_mode,
      psychometric_guard_action="report_only",final_structure_repair=FALSE,final_selection_mode="scalar",
      elite_multicriteria_rerank=FALSE,objective_polish=FALSE,dup_threshold=expected$quality$dup_threshold,
      facet_constraint_mode=expected$quality$facet_constraint_mode,facet_min_per_facet=expected$quality$facet_min_per_facet)
    for(k in names(wanted)) if(!is.null(wanted[[k]])) add(paste0("native:",k),equal(settings[[k]],wanted[[k]]))
  }
  category <- .ssr$hexaco_runner_category(outcome$status,outcome$error)
  unexpected <- category %in% c("software_error","integrity_error","configuration_or_integrity_error","unresolved_error","provider_error","generation_incomplete")
  add("recognized_offline_outcome",!unexpected,category)
  add("no_administrative_interruption",!outcome$status %in% c("interrupted","administrative_interruption"))
  native <- outcome$result$advanced; opt <- native$optimization
  finalization <- .ssr$hexaco_runner_finalization(opt,folder)
  if(!is.null(outcome$result)) {
    add("native_presearch_settings_observed",!is.null(settings))
    contract <- .ssr$hexaco_runner_acceptance(outcome$result,spec$main$common$factors,spec$main$common$quality)
    add("returned_contract",isTRUE(contract$completed)&&!length(contract$integrity_issues),paste(contract$integrity_issues,collapse=";"))
    raw <- native$generation$items_tbl_raw; pool <- readRDS(file.path(spec$output_dir,"pool.rds"))
    j <- match(pool$items$item_id,raw$ID)
    add("original_pool_identity",nrow(raw)==240L&&!anyNA(j)&&!anyDuplicated(raw$ID)&&
      identical(as.character(raw$Dimension[j]),as.character(pool$items$factor))&&
      identical(as.character(raw$Facet[j]),as.character(pool$items$Facet))&&
      identical(as.character(raw$item_text[j]),as.character(pool$items$item_text)))
    add("selected_core_preserved",isTRUE(finalization$selected_core_preserved)&&!nzchar(finalization$selected_core_read_error))
    core <- tryCatch(SEMANTICA::semantica_read_checkpoint(opt$finalization_checkpoint$core),error=function(e) NULL)
    add("selected_core_identity",!is.null(core)&&identical(core$selected_items,native$best_items))
    add("selected_core_objective",!is.null(core)&&equal(core$objective,opt$best_objective))
    rp <- opt$reproducibility
    add("optimizer_seed",identical(as.integer(rp$master_seed),as.integer(row$seed)))
    initial <- SEMANTICA:::.semantica_preserve_caller_rng({
      do.call(RNGkind,as.list(spec$main$environment$rng_kind)); set.seed(row$seed)
      get(".Random.seed",.GlobalEnv,inherits=FALSE)
    })
    add("initial_rng_state",identical(initial,rp$initial_rng_state))
    add("initial_rng_kind",identical(rp$rng_kind,spec$main$environment$rng_kind))
    add("single_worker",identical(as.integer(rp$effective_workers),1L))
    add("iteration_budget",is.numeric(opt$total_iterations)&&opt$total_iterations<=expected$max_total_iter)
    telemetry <- opt$evaluation_telemetry
    jobs <- telemetry$esem_fits_started
    add("search_fit_budget",is.numeric(jobs)&&length(jobs)==1L&&jobs<=expected$max_esem_fits)
    if(row$esem_weight==0) add("inactive_search_esem",identical(as.numeric(jobs),0))
    add("reported_objective_identity",equal(opt$best_objective,native$objective_context$value)&&
      equal(opt$best_objective,opt$final_guided_objective_score))
    add("common_metric_extraction",is.character(outcome$common_metrics$common_metrics_status)&&
      !identical(outcome$common_metrics$common_metrics_status,"extraction_error"))
    sem <- as.numeric(opt$semantic_objective_score); pfa <- opt$pfa_objective_score
    proposal <- sem
    if(row$pfa_weight>0) {
      if(length(pfa)==1L&&is.finite(pfa)) proposal <- (1-row$pfa_weight)*sem+row$pfa_weight*pfa else {
        policy <- rp$optimizer$pfa_failure_policy
        if(identical(policy,"penalize")) proposal <- (1-row$pfa_weight)*sem else
          if(!identical(policy,"semantic_fallback")) proposal <- -Inf
      }
    }
    add("proposal_arithmetic",equal(proposal,as.numeric(opt$proposal_objective_score)))
    esem_used <- isTRUE(native$objective_context$components$esem)
    total <- if(esem_used) (1-row$esem_weight)*proposal+row$esem_weight*opt$esem_result$score else proposal
    add("final_scalar_arithmetic",equal(as.numeric(opt$best_objective),as.numeric(total)))
    if(esem_used) add("used_esem_is_admissible",isTRUE(opt$esem_result$converged)&&isTRUE(opt$esem_result$admissible))
    weights <- opt$esem_search_reliability
    if(is.data.frame(weights)&&nrow(weights)) {
      calculated <- row$esem_weight*weights$admissible/weights$attempted
      calculated[weights$attempted<=0] <- row$esem_weight
      add("effective_weight_arithmetic",equal(weights$effective_weight,calculated))
    }
    add("reference_n_request_retained",file.exists(file.path(opt$finalization_checkpoint$directory,"semantic-n-request.rds")))
  } else if(!is.null(settings)) {
    add("terminal_without_form_is_explicit",!outcome$status %in% c("completed","accepted"))
  }
  list(checks=.ssr$bind(checks),settings=settings,category=category,finalization=finalization)
}
.ssr$check <- function(output) {
  spec <- readRDS(file.path(output,"specification.rds"))
  .ssr$hashes(spec$sources); .ssr$hashes(spec$source_evidence)
  .ssr$hashes(readRDS(file.path(output,"input-hashes.rds")))
  current <- .ssr$main(spec$main_dir)
  if(!identical(spec$main,current)) stop("The declared main specification changed.")
  spec
}
.ssr$report <- function(output,spec) {
  rows <- list(); all_checks <- list(); matrices <- character()
  for(i in seq_len(nrow(spec$plan))) {
    row <- spec$plan[i, ]; folder <- file.path(output,"runs",row$run_id)
    outcome <- .ssr$read(file.path(folder,"outcome.rds"))
    if(is.null(outcome)) next
    audit <- .ssr$audit(spec,row,folder,outcome)
    check <- audit$checks; check$run_id <- row$run_id; all_checks[[length(all_checks)+1L]] <- check
    if(!is.null(audit$settings)) matrices <- c(matrices,audit$settings$matrix_hash)
    opt <- outcome$result$advanced$optimization; reliability <- opt$esem_search_reliability
    number <- function(x) if(is.numeric(x)&&length(x)==1L) as.numeric(x) else NA_real_
    success <- number(opt$esem_checkpoint_successes); fallback <- number(opt$esem_checkpoint_failures)
    f <- audit$finalization
    boolean <- function(x) if(is.logical(x)&&length(x)==1L) x else NA
    base_row <- data.frame(condition_id=row$condition_id,run_id=row$run_id,
      esem_weight=row$esem_weight,pfa_weight=row$pfa_weight,status=outcome$status,category=audit$category,
      seconds=number(outcome$seconds),checks_passed=all(check$passed[check$required]),
      native_settings_available=!is.null(audit$settings),selected_items=if(!is.null(outcome$result)) length(outcome$result$advanced$best_items) else NA_integer_,
      final_converged=boolean(opt$esem_result$converged),final_admissible=boolean(opt$esem_result$admissible),
      iterations=number(opt$total_iterations),search_esem_jobs=number(opt$evaluation_telemetry$esem_fits_started),
      search_pfa_attempts=number(opt$pfa_search_attempts),successful_esem_checkpoints=success,
      fallback_esem_checkpoints=fallback,fallback_fraction=if(is.finite(success+fallback)&&success+fallback>0) fallback/(success+fallback) else NA_real_,
      last_effective_esem_weight=if(is.data.frame(reliability)&&nrow(reliability)) tail(reliability$effective_weight,1) else NA_real_,
      core_preserved=f$selected_core_preserved,reference_n_status=f$secondary_diagnostics_latest_status,
      error=paste(outcome$error$message,collapse=";"),stringsAsFactors=FALSE)
    metrics <- .ssr$hexaco_stored_metrics(outcome)
    extra <- metrics[setdiff(names(metrics),names(base_row))]
    rows[[length(rows)+1L]] <- cbind(base_row,as.data.frame(extra,stringsAsFactors=FALSE))
  }
  rows <- .ssr$bind(rows); checks <- .ssr$bind(all_checks)
  utils::write.csv(rows,file.path(output,"qualification.csv"),row.names=FALSE,na="")
  utils::write.csv(checks,file.path(output,"checks.csv"),row.names=FALSE,na="")
  review <- readRDS(file.path(output,"finding-review.rds"))
  complete <- nrow(rows)==22L
  integrity <- (!nrow(rows)||all(rows$checks_passed))&&all(review$policy_reproduced)&&length(unique(matrices))<=1L
  decision <- if(!integrity) "REQUIRES_IMPLEMENTATION_REVIEW" else if(!complete) "INCOMPLETE" else
    if(!length(matrices)) "NATIVE_EXECUTION_UNVERIFIED" else "QUALIFIED_FOR_MONITORED_STUDY_WITH_DECLARED_LIMITATIONS"
  assessment <- list(decision=decision,complete=complete,attempted=nrow(rows),planned=22L,
    checks_passed=integrity,matrix_contexts=length(unique(matrices)),
    scope="Computational qualification of the declared 22-policy embedding-proxy study; no human-response or universally strong-scale calibration claim.")
  saveRDS(assessment,file.path(output,"assessment.rds"))
  tab <- function(x) if(nrow(x)) paste(capture.output(print(x,row.names=FALSE)),collapse="\n") else "No offline attempt started."
  writeLines(c("# Final SEMANTICA study readiness","",paste("Decision:",decision),"",
    sprintf("%d/22 offline policies accounted for. One fixed historical 240 x 768 pool; 240 -> 24 target. No generation/embedding calls.",nrow(rows)),"",
    "Budgets and diagnostics are copied from the prospective main specification: 90 ants, patience 50, 100 iterations, 300 admitted search ESEM jobs, 3,600-second whole-call wall and isolated reference-N diagnostics with their separate 30-second allowance inside that wall.","",
    "## Known-findings review","","```",tab(review),"```","",
    "## Condition coverage","","```",tab(rows),"```","",
    "checks.csv records actual public-call and resolved native settings, pool/selection identity, selected-core preservation, seed/RNG, fitting budgets, scalar arithmetic and reliability attenuation. All observed native matrix hashes must agree. Unavailable stages remain unavailable, never zero-filled as quality.","",
    "The original synthetic response-quality failures remain valid development evidence. A correctly applied semantic duplicate policy can exclude a latent-response-adequate form; that alone is not proof of a programming error or real-content validity. The declared main question compares all W01-W22 policies; no winning weight or replacement selector is chosen here.","",
    "Known numerical or time-budget terminal outcomes remain in the denominator. Unknown, configuration, integrity or observer errors block readiness; administrative interruption does not become a replacement attempt. Missing final stages are reported as a coverage limitation. Low loading/AVE, high overlap and unmet psychometric references do not fail this report-only readiness gate.","",
    "Qualification permits freezing a separate readiness release and starting the original first randomized main block. It does not estimate reliability across independently generated pools, validate the utility against respondents, or certify high-quality psychometric scales. The main study must report technical yield, structural outcomes, effective weights, fallback and cost.","",
    "The offline shared pool does not count toward the 2,200 fresh-pool main attempts. No live attempt is launched by the offline runner. The explicit first-block function is separately gated by a verified readiness release."),file.path(output,"REPORT.md"),useBytes=TRUE)
  assessment
}

run_semantica_study_readiness <- function(execute=FALSE,max_runs=1,
    output_dir="semantica_runs/study-readiness",
    main_dir="simulation_results/aco_weights_continuous_ready_20261026",
    pool_bundle="audit-verification/monte-carlo-readiness-fixes-20261025/validation-inputs.rds",
    calibration_dir="semantica_runs/objective-calibration-development",conditions=NULL) {
  stopifnot(is.logical(execute),length(execute)==1L,!is.na(execute)); .ssr$count(max_runs)
  pkgload::load_all(".",quiet=TRUE,export_all=FALSE)
  main_dir <- normalizePath(main_dir,winslash="/",mustWork=TRUE); main <- .ssr$main(main_dir)
  output <- .ssr$outside(output_dir,c(main_dir,dirname(pool_bundle),calibration_dir))
  if(dir.exists(file.path(output,".running"))) stop("Readiness assessment is locked.")
  lock_state <- new.env(parent=emptyenv()); lock_state$acquired <- FALSE; lock_state$release <- TRUE
  on.exit(if(lock_state$acquired&&lock_state$release) .ssr$unlock(lock_state$path,output),add=TRUE)
  .ssr$locale(main,{
    pool <- .ssr$pool(pool_bundle,main); review <- .ssr$review(calibration_dir,main)
    reference_path <- file.path(dirname(pool_bundle),"pilots/W21/outcome.rds")
    reference <- readRDS(reference_path)
    seed <- reference$result$advanced$optimization$reproducibility$master_seed
    if(length(seed)!=1L||!is.finite(seed)) stop("Saved full-budget pilot does not supply a recorded seed.")
    plan <- main$plan[main$plan$replication==1L,,drop=FALSE]
    plan$main_run_id <- plan$run_id; plan$run_id <- paste0("OFFLINE_",plan$condition_id)
    plan$main_seed <- plan$seed; plan$seed <- as.integer(seed)
    evidence <- c(tools::md5sum(c(normalizePath(pool_bundle,winslash="/"),reference_path,
      file.path(main_dir,"design/prospective-specification.rds"))),review$evidence)
    spec <- list(schema="semantica-study-readiness-v1",main=main,main_dir=main_dir,plan=plan,
      output_dir=output,sources=.ssr$sources(main),source_evidence=evidence,
      seed_role="Same recorded full-budget pilot seed for all offline policies; original main seeds/order unchanged.")
    path <- file.path(output,"specification.rds")
    if(file.exists(path)) {
      if(!identical(readRDS(path),spec)) stop("Readiness specification changed; use a new output directory.")
      .ssr$check(output)
    } else {
      if(dir.exists(output)&&length(list.files(output,all.files=TRUE,no..=TRUE))) stop("Use an empty/new readiness directory.")
      .ssr$save(spec,path); .ssr$save(pool,file.path(output,"pool.rds"))
      .ssr$save(review$records,file.path(output,"finding-review.rds"))
      .ssr$save(tools::md5sum(file.path(output,c("pool.rds","finding-review.rds"))),file.path(output,"input-hashes.rds"))
    }
    if(!is.null(conditions)&&(!is.character(conditions)||anyDuplicated(conditions)||!all(conditions %in% plan$condition_id)))
      stop("conditions must select existing W01-W22 rows; all 22 remain required for qualification.")
    cat("Readiness: 22 frozen offline policies, full study budget, fixed 240-item pool; no provider requests.\n")
    if(execute) {
      lock <- file.path(output,".running")
      if(!dir.create(lock,showWarnings=FALSE)) stop("Readiness assessment locked.")
      lock_state$path <- lock; lock_state$acquired <- TRUE
      .ssr$save(list(started_utc=format(Sys.time(),"%Y-%m-%dT%H:%M:%SZ",tz="UTC"),
        condition_filter=conditions,max_new_attempts=max_runs,required_conditions=plan$condition_id),
        tempfile("session-",tmpdir={p <- file.path(output,"sessions"); dir.create(p,showWarnings=FALSE); p},fileext=".rds"))
      launched <- 0L
      for(i in seq_len(nrow(plan))) {
        row <- plan[i, ]; if(!is.null(conditions)&&!row$condition_id %in% conditions) next
        folder <- file.path(output,"runs",row$run_id); destination <- file.path(folder,"outcome.rds")
        outcome <- .ssr$read(destination)
        if(!is.null(outcome)) {
          audit <- .ssr$audit(spec,row,folder,outcome)
          if(!all(audit$checks$passed[audit$checks$required])) stop("Prior attempt needs review: ",row$run_id)
          next
        }
        if(file.exists(file.path(folder,"started.rds"))) {
          .ssr$save(list(status="interrupted",result=NULL,seconds=NA_real_,
            error=list(message="Previously started offline attempt has no committed outcome; retained without replacement.")),destination)
          .ssr$report(output,spec); stop("Administrative interruption retained; inspect before continuing.")
        }
        if(launched>=max_runs) break
        .ssr$save(row,file.path(folder,"started.rds"))
        args <- .ssr$arguments(spec,row,folder)
        cat("Running",row$run_id,"| ESEM",row$esem_weight,"PFA",row$pfa_weight,"| whole-call limit",main$wall_seconds,"seconds\n")
        lock_state$release <- FALSE
        outcome <- .ssr$hexaco_runner_supervise(args,folder,normalizePath(".",winslash="/"),identity,
          main$wall_seconds,child=.ssr$child)
        lock_state$release <- TRUE; launched <- launched+1L
        audit <- .ssr$audit(spec,row,folder,outcome)
        .ssr$save(audit$checks,file.path(folder,"verification.rds"))
        assessment <- .ssr$report(output,spec)
        cat(row$condition_id,outcome$status,"| readiness:",assessment$decision,"\n")
        if(!all(audit$checks$passed[audit$checks$required])) stop("Offline execution checks failed; evidence retained: ",folder)
        if(isTRUE(outcome$stop_session)) break
      }
    }
    assessment <- .ssr$report(output,spec)
    cat("Decision:",assessment$decision,"\nReport:",file.path(output,"REPORT.md"),"\n")
    invisible(assessment)
  })
}

.ssr$recompute_main <- function(main) {
  # The existing runner owns execution. Verify that its current constructor
  # recreates the exact prospective specification before any credential lookup.
  value <- .ssr$hexaco_runner_specification(main$plan,main$science,main$models,
    main$wall_seconds,main$common$resources$cpu_cores,
    deployment=main$deployment,require_model_identity=main$require_model_identity)
  if(!identical(value,main)) stop("Current main-runner defaults do not reproduce the frozen prospective specification.")
  value
}
freeze_semantica_study_readiness <- function(readiness_dir="semantica_runs/study-readiness") {
  pkgload::load_all(".",quiet=TRUE,export_all=FALSE)
  output <- normalizePath(readiness_dir,winslash="/",mustWork=TRUE)
  if(dir.exists(file.path(output,".running"))) stop("Readiness assessment is running.")
  spec <- .ssr$check(output)
  .ssr$locale(spec$main,{
    assessment <- .ssr$report(output,spec)
    if(!identical(assessment$decision,"QUALIFIED_FOR_MONITORED_STUDY_WITH_DECLARED_LIMITATIONS"))
      stop("No readiness release: ",assessment$decision,". Complete/investigate the registered 22-condition assessment.")
    .ssr$recompute_main(spec$main) # Includes a full checksum verification of model artifacts.
    paths <- c(file.path(output,c("specification.rds","input-hashes.rds","pool.rds","finding-review.rds")),
      list.files(file.path(output,"runs"),"^(outcome|verification|public-call|native-settings|selected-core|semantic-n-request)\\.rds$",recursive=TRUE,full.names=TRUE))
    hashes <- tools::md5sum(unique(paths))
    release <- list(schema="semantica-study-readiness-release-v1",decision=assessment$decision,
      source_version=as.character(utils::packageVersion("SEMANTICA")),sources=spec$sources,evidence=hashes,
      main_spec_hash=tools::md5sum(file.path(spec$main_dir,"design/prospective-specification.rds")),
      deployment_fingerprint=spec$main$deployment$fingerprint,scope=assessment$scope,
      collection_policy="Original 22 x 100 scheduled attempts; frozen settings; failures retained without replacement; no condition winner chosen.")
    path <- file.path(output,"readiness-release.rds")
    if(file.exists(path)) {
      if(!identical(readRDS(path),release)) stop("The prior readiness release changed; preserve it and investigate.")
    } else .ssr$save(release,path)
    cat("Readiness release frozen:",path,"\nNo live attempt started.\n")
    invisible(release)
  })
}
.ssr$first_block_report <- function(spec) {
  plan <- spec$main$plan[spec$main$plan$replication==1L,,drop=FALSE]
  rows <- lapply(seq_len(nrow(plan)),function(i) {
    row <- plan[i, ]; record <- .ssr$read(file.path(spec$main_dir,"runs",row$run_id,"record.rds"))
    if(!is.null(record)&&!identical(record$row,row)) stop("Main record identity differs from its scheduled attempt.")
    status <- if(is.null(record)) "pending" else record$status
    data.frame(run_id=row$run_id,condition_id=row$condition_id,seed=row$seed,status=status,
      category=.ssr$hexaco_runner_category(status,record$outcome$error),
      seconds=if(is.numeric(record$outcome$seconds)) record$outcome$seconds else NA_real_)
  })
  rows <- do.call(rbind,rows)
  utils::write.csv(rows,file.path(spec$output_dir,"first-main-block.csv"),row.names=FALSE,na="")
  categories <- rows$category; complete <- !any(categories=="unfinished")
  decision <- if(any(categories %in% c("software_error","integrity_error","configuration_or_integrity_error","unresolved_error")))
    "FIRST_BLOCK_REQUIRES_INVESTIGATION" else if(any(categories=="administrative_interruption"))
      "FIRST_BLOCK_ADMINISTRATIVE_FOLLOWUP" else if(complete) "FIRST_BLOCK_ACCOUNTED_REVIEW_AVAILABILITY_AND_COST" else "FIRST_BLOCK_INCOMPLETE"
  writeLines(c("# First scheduled main block","",paste("Decision:",decision),"",
    paste(capture.output(print(rows,row.names=FALSE)),collapse="\n"),"",
    "This is replication block 1 of the original 2,200-attempt schedule. Every started failure remains terminal. Before expanding, review native runs.csv/conditions_summary.csv for technical availability, structural outcomes, effective weights, fallbacks and runtime. The script does not expand beyond this block or automatically declare performance adequate."),
    file.path(spec$output_dir,"FIRST-BLOCK.md"),useBytes=TRUE)
  cat("First-block decision:",decision,"\n")
  invisible(rows)
}
run_semantica_first_study_block <- function(readiness_dir="semantica_runs/study-readiness",
    execute=FALSE,max_runs=1,session_minutes=Inf) {
  stopifnot(is.logical(execute),length(execute)==1L,!is.na(execute),
    is.numeric(session_minutes),length(session_minutes)==1L,!is.na(session_minutes),session_minutes>0)
  .ssr$count(max_runs)
  pkgload::load_all(".",quiet=TRUE,export_all=FALSE)
  output <- normalizePath(readiness_dir,winslash="/",mustWork=TRUE)
  spec <- .ssr$check(output)
  if(!execute) return(invisible(.ssr$first_block_report(spec)))
  if(max_runs==0) return(invisible(.ssr$first_block_report(spec)))
  release <- .ssr$read(file.path(output,"readiness-release.rds"))
  if(is.null(release)) stop("Freeze a qualified readiness release before enabling provider calls.")
  .ssr$hashes(release$sources); .ssr$hashes(release$evidence); .ssr$hashes(release$main_spec_hash)
  .ssr$locale(spec$main,{
    .ssr$recompute_main(spec$main)
    # Verify the exact resolved .running target before delegating to the existing
    # runner, which removes that lock when its supervised child is confirmed dead.
    main_path <- normalizePath(spec$main_dir,winslash="/",mustWork=TRUE)
    if(dir.exists(file.path(main_path,".running"))) stop("Main study is already running/locked.")
    lock_target <- file.path(main_path,".running")
    stopifnot(dirname(lock_target)==main_path,basename(lock_target)==".running")
    tryCatch(.ssr$run_hexaco_experiment(execute=TRUE,output_dir=main_path,blocks=1L,max_runs=max_runs,
      models=spec$main$models,science=spec$main$science,seed=spec$main$master_seed,
      wall_seconds=spec$main$wall_seconds,cpu_cores=spec$main$common$resources$cpu_cores,
      session_minutes=session_minutes,stop_on_unexpected_error=TRUE,
      deployment=spec$main$deployment,require_model_identity=spec$main$require_model_identity),
      finally=.ssr$first_block_report(spec))
  })
  invisible(NULL)
}
