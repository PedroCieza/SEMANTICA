source("examples/semantica-benchmark-config.R",local=TRUE)
source("examples/semantica-benchmark-inputs.R",local=TRUE)
benchmark_failure_category <- function(error) {
  classes<-error$class;message<-error$message
  if (identical(error$details$failure_stage, "structural_guard")) return("scientific_rejection")
  if(any(classes %in% c("semantica_error_generation_incomplete","semantica_error_candidate_validation","semantica_error_content_guard_unavailable"))) return("preparation_failure")
  if(any(grepl("^semantica_error_.*(provider|http|connection|rate_limit|authentication)",classes))) return("provider_error")
  if(any(grepl("^semantica_error_.*(dfi|calibration|structural|infeasible)",classes)) ||
      grepl("^Candidate-pool recovery was exhausted before ACO",message)) return("scientific_rejection")
  "unresolved_software_error"
}
benchmark_plan <- function(instances,conditions=benchmark_weights()$condition_id,starts=2L,
    seed=benchmark_policy()$seed,phase="development",outer_fold=NA_integer_) {
  required <- c("experiment","family_id","task_id","pool_id","representation_id","input_dir")
  if (!is.data.frame(instances) || !all(required %in% names(instances)) || anyNA(instances[required]) ||
      anyDuplicated(instances[c("experiment","task_id","pool_id","representation_id")]) ||
      !nrow(instances) || !length(conditions) || anyNA(conditions) ||
      !is.numeric(starts) || length(starts)!=1L || !is.finite(starts) || starts<1 || starts!=floor(starts) || anyDuplicated(conditions)) stop("Invalid instance/condition/start design.")
  allowed <- c(benchmark_weights()$condition_id,"D_public_standard","B_random_single","B_greedy_semantic")
  if (!all(conditions %in% allowed)) stop("Unknown benchmark policy.")
  x <- expand.grid(instance=seq_len(nrow(instances)),condition_id=conditions,start_id=seq_len(starts),stringsAsFactors=FALSE)
  rows <- cbind(instances[x$instance,,drop=FALSE],x[c("condition_id","start_id")]); rownames(rows)<-NULL
  rows$phase <- phase; rows$outer_fold <- outer_fold
  rows$run_id <- vapply(seq_len(nrow(rows)),function(i) paste0(rows$experiment[i],"_",
    substr(benchmark_hash(as.list(rows[i,c("task_id","pool_id","representation_id","phase","outer_fold") ])),1,12),"_",
    rows$condition_id[i],"_",sprintf("%03d",rows$start_id[i])),character(1))
  streams <- benchmark_streams(nrow(rows)+1L,seed)
  rows$stream <- I(streams[seq_len(nrow(rows))])
  rows$calibration_stream <- I(lapply(rows$stream,parallel::nextRNGSubStream))
  rows$evaluation_stream <- I(lapply(rows$calibration_stream,parallel::nextRNGSubStream))
  rows$seed <- vapply(rows$stream,function(s) benchmark_with_stream(s,sample.int(.Machine$integer.max-1L,1)),integer(1))
  # Stable stream identities precede within-instance/start condition randomization.
  order <- benchmark_with_stream(tail(streams,1)[[1]],unlist(lapply(split(seq_len(nrow(rows)),
    paste(rows$task_id,rows$pool_id,rows$start_id)),function(i) i[sample.int(length(i))]),use.names=FALSE))
  rows <- rows[order,,drop=FALSE]; rownames(rows)<-NULL; rows$execution_order <- seq_len(nrow(rows))
  if (anyDuplicated(rows$run_id)) stop("Duplicate scheduled run identities.")
  rows
}
benchmark_uniform_factor <- function(items,target,facets) {
  groups<-if(length(facets)) setNames(lapply(facets,function(g) items$item_id[items$Facet==g]),facets) else list(all=items$item_id)
  minimum<-if(length(facets)) 1L else 0L
  if(target<minimum*length(groups) || target>nrow(items) || any(lengths(groups)<minimum)) stop("Infeasible form count/facet targets.")
  logsum<-function(z) {m<-max(z);if(!is.finite(m)) -Inf else m+log(sum(exp(z-m)))}
  # Number of feasible subsets, in log space, by processed facets and total size.
  dp<-matrix(-Inf,length(groups)+1L,target+1L);dp[1,1]<-0
  for(j in seq_along(groups)) for(r in 0:target) {
    ks<-seq.int(0L,min(length(groups[[j]]),r));ks<-ks[ks>=minimum]
    if(length(ks)) dp[j+1L,r+1L]<-logsum(lchoose(length(groups[[j]]),ks)+dp[j,r-ks+1L])
  }
  if(!is.finite(dp[nrow(dp),target+1L])) stop("No feasible subset.")
  ids<-character();remaining<-target
  for(j in rev(seq_along(groups))) {
    ks<-seq.int(0L,min(length(groups[[j]]),remaining));ks<-ks[ks>=minimum]
    logweights<-lchoose(length(groups[[j]]),ks)+dp[j,remaining-ks+1L]
    probability<-exp(logweights-max(logweights));k<-ks[sample.int(length(ks),1L,prob=probability)]
    ids<-c(ids,groups[[j]][sample.int(length(groups[[j]]),k)]);remaining<-remaining-k
  }
  ids
}
benchmark_sample_form <- function(task,sim=NULL,greedy=FALSE,max_evaluations=300L) {
  selected <- character()
  for (f in names(task$factors)) {
    x <- task$items[task$items$factor==f,,drop=FALSE]; facets <- names(task$factors[[f]]$facets)
    selected <- c(selected,benchmark_uniform_factor(x,task$selected_counts[f],facets))
  }
  evaluations <- 0L
  score <- function(ids) {
    evaluations <<- evaluations+1L
    assignment <- setNames(task$items$factor,task$items$item_id)
    SEMANTICA:::compute_semantic_sim_index_v2(sim[ids,ids,drop=FALSE],ids,assignment[ids],names(task$factors),
      semantic_objective_mode="relative_conservative")$sem_score
  }
  if (greedy) {
    current <- score(selected)
    for (iteration in 1:4) {
      changed <- FALSE
      for (i in seq_along(selected)) {
        item <- task$items[match(selected[i],task$items$item_id),]
        candidates <- sort(task$items$item_id[task$items$factor==item$factor & task$items$Facet==item$Facet])
        for (id in setdiff(candidates,selected)) {
          if(evaluations>=max_evaluations) break
          proposed <- selected; proposed[i] <- id; v <- score(proposed)
          if (is.finite(v) && v>current+1e-12) {selected<-proposed; current<-v; changed<-TRUE}
        }
      }
      if (!changed || evaluations>=max_evaluations) break
    }
  }
  list(selected_ids=selected,evaluation_cost=evaluations,method=if(greedy) "B_greedy_semantic" else "B_random_single")
}
benchmark_run_child <- function(root,selection_file,task_file,condition,seed,stream,destination,engineering,calibration_stream=NULL,expected_sources=NULL) {
  setwd(root); pkgload::load_all(".",quiet=TRUE,export_all=FALSE)
  source("examples/semantica-benchmark-runner.R",local=TRUE)
  entry_sources<-benchmark_sources()
  if(!is.null(expected_sources) && !identical(entry_sources,expected_sources)) stop("Sources changed before child execution.")
  task <- readRDS(task_file); prepared <- readRDS(selection_file)
  warnings <- character(); started <- proc.time()[["elapsed"]]
  outcome <- tryCatch(withCallingHandlers(benchmark_with_stream(stream, {
    if (startsWith(condition,"B_")) {
      x <- benchmark_sample_form(task,tcrossprod(prepared$embeddings),greedy=condition=="B_greedy_semantic")
      list(status="completed",selected_ids=x$selected_ids,result=NULL,native_acceptance=NA,
        actual_evaluation_cost=x$evaluation_cost,calibration_state="not_requested")
    } else {
      args <- if(condition=="D_public_standard") benchmark_public_arguments(task,seed) else benchmark_common_arguments(task,condition,engineering)
      args$prepared_inputs <- prepared; args$seed <- seed; args$checkpoint_dir <- file.path(destination,"checkpoints")
      args$calibration_rng_state <- calibration_stream
      if(is.null(args$compute)) args$compute <- prepared$compute
      result <- do.call(SEMANTICA::semantica_run_custom,args)
      a <- result$advanced
      accepted <- isTRUE(a$objective_context$final_esem_admissible) && isTRUE(a$structural_guard$passed) &&
        benchmark_selection_contract_local(a$best_items,task)
      list(status="completed",selected_ids=a$best_items,result=result,native_acceptance=accepted,
        warnings=a$optimization$summary$warnings,
        actual_evaluation_cost=a$optimization$evaluation_telemetry,
        calibration=a$optimization$dfi_calibration_path,
        repair=a$optimization$final_structure_repair,resolved_arguments=args[setdiff(names(args),c("prepared_inputs","llm"))])
    }
  }),warning=function(w) {warnings <<- c(warnings,conditionMessage(w)); invokeRestart("muffleWarning")}),
    error=function(e) list(status="method_failure",selected_ids=character(),native_acceptance=FALSE,
      error=list(class=class(e),message=conditionMessage(e),details=SEMANTICA:::.semantica_failure_details(e))))
  outcome$seconds <- proc.time()[["elapsed"]]-started; outcome$warnings<-unique(c(warnings,outcome$warnings))
  if(identical(outcome$status,"method_failure")) outcome$failure_category<-benchmark_failure_category(outcome$error)
  outcome$engineering_only <- engineering
  outcome$runtime_environment <- benchmark_environment()
  outcome$source_manifest <- entry_sources
  outcome$source_integrity <- identical(entry_sources,benchmark_sources())
  benchmark_save(outcome,file.path(destination,"outcome.rds"))
  invisible(NULL)
}
benchmark_selection_contract_local <- function(ids,task) {
  x <- task$items[match(ids,task$items$item_id),,drop=FALSE]
  length(ids)==sum(task$selected_counts) && !anyDuplicated(ids) && !anyNA(x$item_id) &&
    all(vapply(names(task$factors),function(f) sum(x$factor==f)==task$selected_counts[f] &&
      all(names(task$factors[[f]]$facets) %in% x$Facet[x$factor==f]),logical(1)))
}
benchmark_supervise <- function(fun,args,directory,wall_seconds) {
  if(!is.finite(wall_seconds) || wall_seconds<=0) stop("A finite positive wall deadline is required.")
  dir.create(directory,recursive=TRUE,showWarnings=FALSE)
  process <- callr::r_bg(fun,args=args,stdout=file.path(directory,"stdout.log"),stderr=file.path(directory,"stderr.log"),
    supervise=TRUE,user_profile=FALSE,system_profile=FALSE,windows_hide_window=TRUE)
  on.exit({if(process$is_alive()) {process$kill_tree();process$wait(5000)}
    if(process$is_alive()) stop("Child termination unconfirmed; retain lock.")},add=TRUE)
  benchmark_save(list(pid=process$get_pid()),file.path(directory,"process.rds"))
  start<-proc.time()[["elapsed"]]; stopped<-NULL; next_report<-60
  tryCatch(while(process$is_alive()) {
    elapsed<-proc.time()[["elapsed"]]-start
    if(elapsed>=wall_seconds) {stopped<-"timed_out";process$kill_tree();process$wait(5000);break}
    process$poll_io(250L)
    if(elapsed>=next_report) {cat(sprintf("Benchmark child: %.0fs / %.0fs\n",elapsed,wall_seconds));next_report<-elapsed+60}
  },interrupt=function(e) {stopped<<-"administrative_interruption";process$kill_tree();process$wait(5000)})
  p<-file.path(directory,"outcome.rds")
  if(file.exists(p)) return(readRDS(p))
  if(is.null(stopped)) stopped<-"process_error"
  x<-list(status=stopped,selected_ids=character(),native_acceptance=NA,
    error=list(class=stopped,message="Child ended without committed selection outcome."),seconds=proc.time()[["elapsed"]]-start)
  benchmark_save(x,p);x
}
benchmark_execute_plan <- function(plan,output_dir,execute=FALSE,wall_seconds=3600,max_new=Inf,engineering=FALSE) {
  cat(nrow(plan),"scheduled optimizer calls; ceiling",wall_seconds,"seconds each.\n")
  if(!execute) return(invisible(plan))
  dir.create(output_dir,recursive=TRUE,showWarnings=FALSE)
  root<-normalizePath(".",winslash="/"); absolute<-normalizePath(output_dir,winslash="/")
  lock<-file.path(absolute,".running")
  if(!dir.create(lock,showWarnings=FALSE)) stop("Study locked; verify prior parent/child termination.")
  release<-TRUE
  on.exit(if(release) {stopifnot(dirname(lock)==absolute,basename(lock)==".running");unlink(lock,recursive=TRUE)},add=TRUE)
  frozen_sources<-benchmark_sources()
  benchmark_save(list(plan=plan,sources=frozen_sources,environment=benchmark_environment(),wall_seconds=wall_seconds,engineering=engineering),file.path(output_dir,"specification.rds"))
  launched<-0L
  for(i in seq_len(nrow(plan))) {
    if(!identical(frozen_sources,benchmark_sources())) stop("Sources changed during collection; retain attempts and use a new version.")
    row<-plan[i,,drop=FALSE]; directory<-file.path(absolute,"runs",row$run_id); record<-file.path(directory,"record.rds")
    if(file.exists(record)) {
      prior<-readRDS(record)
      if(!identical(prior$row,row)) stop("Prior run differs from frozen plan.")
      if(prior$status=="running") {
        p<-file.path(directory,"outcome.rds")
        outcome<-if(file.exists(p)) readRDS(p) else list(status="administrative_interruption",selected_ids=character(),native_acceptance=NA,error=list(message="Uncommitted prior attempt preserved."))
        if(!file.exists(p)) benchmark_save(outcome,p)
        prior$status<-outcome$status;benchmark_commit(prior,record)
      }
      next
    }
    if(launched>=max_new) break
    dir.create(directory,recursive=TRUE,showWarnings=FALSE)
    benchmark_save(list(row=row,status="running"),record)
    input<-normalizePath(row$input_dir,winslash="/",mustWork=TRUE)
    # Intentionally pass only selection filenames; evaluation reference is not a child argument.
    release<-FALSE
    outcome<-benchmark_supervise(benchmark_run_child,list(root=root,selection_file=file.path(input,"selection_input.rds"),
      task_file=file.path(input,"selection_task.rds"),condition=row$condition_id,seed=row$seed,
      stream=row$stream[[1]],calibration_stream=row$calibration_stream[[1]],destination=directory,engineering=engineering,
      expected_sources=frozen_sources),directory,wall_seconds)
    release<-TRUE
    benchmark_commit(list(row=row,status=outcome$status),record);launched<-launched+1L
    if(isFALSE(outcome$source_integrity) || !identical(frozen_sources,benchmark_sources())) stop("Sources changed during the recorded run; investigate before any further collection.")
    if(outcome$status %in% c("process_error","administrative_interruption") ||
        identical(outcome$failure_category,"unresolved_software_error")) {
      warning("Collection stopped for investigation; no recorded attempt will be replaced.")
      break
    }
  }
  invisible(plan)
}
