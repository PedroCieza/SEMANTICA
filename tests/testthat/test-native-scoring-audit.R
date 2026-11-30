.audit_fixture <- function() {
  ids <- letters[1:12]; L <- matrix(0, 12, 2)
  L[1:6,1] <- .7; L[7:12,2] <- .7
  matrix <- tcrossprod(L) + diag(.51,12); dimnames(matrix) <- list(ids,ids)
  list(matrix = matrix, df = data.frame(ID = ids, Dimension = rep(c("A","B"),each=6)),
    counts = c(A=4L,B=4L), forms = list(one=ids[c(1:4,7:10)],two=ids[c(2:5,8:11)]))
}

test_that("the relative gap maps identical block-pattern alternatives to 0.5", {
  for (within in c(.25, .65^2, .75)) {
    result <- .semantica_robust_relative_gap(rep(within, 12L), numeric(16L))
    expect_identical(result$median_gap, result$robust_scale)
    expect_identical(result$standardized_gap, 1)
    expect_identical(result$rank_component, 1)
    expect_identical(result$conservative_score, .5)
  }
})

test_that("native content score cache recomputes the same candidate under changed evidence", {
  fixture <- .audit_fixture()
  ids <- rownames(fixture$matrix)
  assignments <- setNames(fixture$df$Dimension, ids)
  selected <- fixture$forms$one
  spec <- list(selected_counts = fixture$counts, blueprint_id = "blueprint",
    prepared_id = "prepared-input-matrix-and-wording")
  content <- list(id = "declared-first", candidates = data.frame(
    eligibility = "eligible", indicator_id = c("shared", "shared", "shared"),
    item_id = selected[1:3]))
  alternate <- content
  alternate$id <- "declared-second"
  alternate$candidates <- alternate$candidates[1:2, ]
  alternate$candidates$indicator_id <- c("first", "second")
  first <- .semantica_content_policy(spec, content)
  second <- .semantica_content_policy(spec, alternate)
  expect_false(identical(first$id, second$id))
  for (field in c("prepared_id", "blueprint_id")) {
    changed <- spec
    changed[[field]] <- "changed"
    expect_false(identical(first$id, .semantica_content_policy(changed, content)$id))
  }
  first_score <- .semantica_content_preference(selected, first)$score
  second_score <- .semantica_content_preference(selected, second)$score
  expect_gt(second_score, first_score)
  cache <- new.env(parent = emptyenv())
  attr(cache, "policy_id") <- "test-same-form-cache"
  ctx <- list2env(list(item.vector = ids, cosine_sim_matrix = fixture$matrix,
    list.items = split(ids, assignments), factors = names(fixture$counts),
    item.factor.lookup = assignments, i.per.f = fixture$counts,
    model_info = list(content_policy = first), cache = cache,
    vector = setNames(as.integer(ids %in% selected), ids)), parent = asNamespace("SEMANTICA"))
  key <- make_solution_key(ctx$vector)
  expect_identical(eval(quote(fit.function.v2(vector, solution_cache = cache)), ctx), first_score)
  expect_identical(cache_get(cache, key)$content_policy_id, first$id)
  ctx$model_info$content_policy <- second
  expect_identical(eval(quote(fit.function.v2(vector, solution_cache = cache)), ctx), second_score)
  expect_identical(cache_get(cache, key)$content_policy_id, second$id)
  expect_identical(eval(quote(fit.function.v2(vector, solution_cache = cache)), ctx), second_score)
  attr(cache, "policy_id") <- "different-effective-policy"
  expect_null(cache_get(cache, key))
})

test_that("audit preview performs no work and invalid requests fail before execution", {
  f <- .audit_fixture(); directory <- file.path(withr::local_tempdir(), "preview")
  local_mocked_bindings(ACO_with_ESEM = function(...) stop("ACO must not be called"), .package="SEMANTICA")
  x <- semantica_audit_solutions(f$matrix,f$df,f$counts,f$forms,output_dir=directory)
  expect_equal(x$fits_executed,0L); expect_false(dir.exists(directory))
  expect_error(semantica_audit_solutions(f$matrix,f$df,f$counts,f$forms,max_forms=1L))
  expect_error(semantica_audit_solutions(f$matrix,f$df,f$counts,list(c("a","a"))))
  expect_error(semantica_audit_solutions(f$matrix,f$df,f$counts,f$forms,max_new_esem_fits=-1))
  expect_error(semantica_audit_solutions(f$matrix,f$df,f$counts,f$forms,
    semantic_gap_referennce="admitted_pool"),"unknown settings")
})

test_that("proposal audits use native scoring without sampling ants or calling providers/ESEM", {
  f <- .audit_fixture(); withr::local_preserve_seed(); set.seed(321); before <- .Random.seed
  prohibit <- function(...) stop("Forbidden work")
  local_mocked_bindings(run_esem_on_matrix=prohibit,.semantica_sample_factor_items_feasible=prohibit,
    semantica_connect=prohibit,.call_chat=prohibit,.call_embed=prohibit,.package="SEMANTICA")
  f$forms$unknown <- c("not_an_item", f$forms$one[-1L])
  x <- semantica_audit_solutions(f$matrix,f$df,f$counts,f$forms,stage="proposal",execute=TRUE,
    seed=246L,pfa_mode="objective",pfa_weight=.5,
    semantic_gap_reference="candidate",semantic_cohesion_guard="lower_only")
  expect_identical(.Random.seed,before)
  expect_equal(x$new_search_jobs,0L); expect_equal(x$esem_jobs_reserved,0L)
  expect_true(all(is.finite(x$results$proposal_score[1:2])))
  expect_true(all(is.na(x$results$final_score)))
  expect_false(x$results$native_legal[3L])
  expect_identical(x$semantic_policy$id,"candidate_lower_guard")
  expect_identical(x$qualification,"not_externally_calibrated")
})

test_that("final audit budget is enforced before fitting and sealed output cannot be overwritten", {
  f <- .audit_fixture(); prohibit <- function(...) stop("No fit budget")
  local_mocked_bindings(run_esem_on_matrix=prohibit,.package="SEMANTICA")
  directory <- file.path(withr::local_tempdir(),"audit")
  x <- semantica_audit_solutions(f$matrix,f$df,f$counts,f$forms,execute=TRUE,
    max_new_esem_fits=0L,seed=246L,output_dir=directory)
  expect_true(all(x$results$status=="final_budget_exhausted"))
  expect_equal(x$esem_jobs_reserved,0L)
  sealed <- semantica_read_checkpoint(file.path(directory,"audit.rds"))
  expect_equal(sealed$results,x$results)
  expect_true(file.exists(file.path(directory,"forms","form-001-started.rds")))
  expect_true(file.exists(file.path(directory,"forms","form-002-outcome.rds")))
  expect_equal(nrow(read.csv(file.path(directory,"progress.csv"))),2L)
  expect_error(semantica_audit_solutions(f$matrix,f$df,f$counts,f$forms,execute=TRUE,
    output_dir=directory),"new output")
})

test_that("native final evaluator agrees between a real bounded ACO run and a no-search audit", {
  f <- .audit_fixture()
  args <- list(cosine_sim_matrix=f$matrix,df=f$df,i.per.f=f$counts,
    semantic_esem_score_mode="continuous_balanced",dfi_mode="heuristic_semantic",
    psychometric_guard_action="report_only",elite_multicriteria_rerank=FALSE,
    final_selection_mode="scalar",final_structure_repair=FALSE,objective_polish=FALSE,
    dfi_warmup_iters=0L,semantic_n_sensitivity=FALSE,validation_n_diagnostic=FALSE,
    final_dfi_recalibrate=FALSE,final_dddfi=FALSE,final_equivtest=FALSE,
    use_parallel=FALSE,n.cores=1L,verbose=FALSE,seed=246L,
    pfa_mode="objective",pfa_weight=.5,esem_weight=1/3,rotation="oblimin",
    semantic_gap_reference="admitted_pool",semantic_cohesion_guard="two_sided")
  native <- do.call(ACO_with_ESEM,c(args,list(ants=2L,max.iter=1L,max_total_iter=1L,max_esem_fits=1L)))
  withr::local_preserve_seed();set.seed(322);before<-.Random.seed
  audited <- do.call(semantica_audit_solutions,c(args,list(solutions=list(selected=native$best_items,
    other=f$forms$one),max_new_esem_fits=1L,execute=TRUE)))
  expect_identical(.Random.seed,before)
  expect_equal(audited$results$final_score[1L],as.numeric(native$best_objective),tolerance=1e-10)
  expect_equal(audited$results$proposal_score[1L],as.numeric(native$proposal_objective_score),tolerance=1e-10)
  expect_identical(audited$results$status[2L],"final_budget_exhausted")
  expect_equal(audited$esem_jobs_reserved,1L)
  expect_equal(as.numeric(audited$evaluations$selected$final$score_composition$score),
    audited$results$final_score[1L],tolerance=1e-12)
  expect_identical(native$objective_schema$semantic$resolved_policy$id,"admitted_pool_two_sided")
  expect_identical(native$policy_qualification$status,"not_externally_calibrated")
})

test_that("unsupported final contexts are refused without fitting", {
  f <- .audit_fixture()
  expect_error(semantica_audit_solutions(f$matrix,f$df,f$counts,f$forms,execute=TRUE,
    elite_multicriteria_rerank=TRUE),"support continuous")
  expect_error(semantica_audit_solutions(f$matrix,f$df,f$counts,f$forms,execute=TRUE,
    semantic_esem_score_mode="current"),"support continuous")
  expect_error(semantica_audit_solutions(f$matrix,f$df,f$counts,f$forms,execute=TRUE,
    final_selection_mode="pareto"),"support continuous")
})

test_that("active content guards fail closed and the audit retains the setup error", {
  f <- .audit_fixture(); directory <- file.path(withr::local_tempdir(),"missing-content")
  prohibit <- function(...) stop("No fitting should occur")
  local_mocked_bindings(run_esem_on_matrix=prohibit,.package="SEMANTICA")
  expect_error(semantica_audit_solutions(f$matrix,f$df,f$counts,f$forms,execute=TRUE,
    content_alignment_mode="guard",output_dir=directory),class="semantica_error_content_guard_unavailable")
  error <- semantica_read_checkpoint(file.path(directory,"error.rds"))
  expect_identical(error$status,"audit_execution_error")
  expect_true("semantica_error_content_guard_unavailable" %in% error$error_class)
})

test_that("custom pipeline forwards independent settings without resolving stale alias defaults", {
  captured <- NULL
  local_mocked_bindings(.semantica_execute_pipeline=function(...) {
    captured <<- list(...); stop("captured configuration")
  },.package="SEMANTICA")
  expect_error(semantica_run_custom("fixture","fixture",list(A="a",B="b"),
    quality=semantica_quality_config(semantic_gap_reference="candidate",semantic_cohesion_guard="lower_only"),
    checkpoint_dir=NULL,verbose=FALSE),"captured configuration")
  expect_identical(captured$semantic_gap_reference,"candidate")
  expect_identical(captured$semantic_cohesion_guard,"lower_only")
})

test_that("interrupted audits retain a started form and preserve caller RNG without replacement", {
  f <- .audit_fixture(); directory <- file.path(withr::local_tempdir(),"interrupted")
  local_mocked_bindings(.semantica_make_archive_evaluator=function(context) function(entry)
    stop(structure(list(message="fixture interrupt",call=NULL),class=c("interrupt","condition"))),
    .package="SEMANTICA")
  withr::local_preserve_seed();set.seed(323);before<-.Random.seed
  condition <- tryCatch(semantica_audit_solutions(f$matrix,f$df,f$counts,f$forms,
    execute=TRUE,seed=246L,output_dir=directory),interrupt=identity,error=identity)
  expect_true(inherits(condition,"interrupt"))
  expect_identical(.Random.seed,before)
  expect_true(file.exists(file.path(directory,"forms","form-001-started.rds")))
  expect_false(file.exists(file.path(directory,"forms","form-001-outcome.rds")))
  expect_false(file.exists(file.path(directory,"forms","form-002-started.rds")))
  state <- semantica_read_checkpoint(file.path(directory,"interrupted.rds"))
  expect_identical(state$status,"audit_interrupted")
})
