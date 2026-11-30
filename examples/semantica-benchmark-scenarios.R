source("examples/semantica-benchmark-config.R", local = TRUE)
benchmark_truth_sample <- function(reference,n,seed) benchmark_with_stream(seed, {
  if(!identical(reference$schema,"benchmark-truth-1") || n<5L || n!=floor(n)) stop("Require registered population truth and integer actual N.")
  K<-ncol(reference$Lambda);p<-nrow(reference$Lambda)
  latent<-matrix(rnorm(n*K),n,K) %*% chol(reference$Phi)
  residual<-matrix(rnorm(n*p),n,p) %*% chol(reference$Theta)
  response<-latent %*% t(reference$Lambda)+residual
  colnames(latent)<-colnames(reference$Lambda);colnames(response)<-rownames(reference$Lambda)
  list(schema="benchmark-finite-population-sample-1",actual_n=n,latent=latent,
    responses=as.data.frame(response),population_hash=benchmark_hash(reference),seed=seed)
})
benchmark_scenarios <- function() {
  x <- expand.grid(K=c(2L,4L,6L), loading=c(.55,.75), correlation=c(.1,.4,.7))
  x$scenario_id <- sprintf("C%02d",seq_len(nrow(x))); x$stress <- "none"
  z <- data.frame(K=rep(4L,12L),loading=.75,correlation=.4,
    scenario_id=sprintf("S%02d",1:12),stress=c("single_factor","weak_loading","cross_loading",
      "duplicates","residual_dependence","common_direction","semantic_swap","semantic_noise",
      "small_pool","unequal_pool","infeasible_facet","correlated_cross_loading"))
  z$K[1] <- 1L; z$loading[2] <- .35; z$correlation[12] <- .85
  rbind(x,z)
}
benchmark_reference_texts <- function(factors) {
  texts <- character()
  for (f in names(factors)) {
    d <- vapply(factors[[f]]$facets,`[[`,character(1),"description")
    texts[paste0("factor::",f)] <- paste(paste(f,factors[[f]]$description,sep=". "),
      paste("Facets:",paste(paste0(names(d),": ",d),collapse="; ")),sep=". ")
    texts[paste0("facet::",f,"::",names(d))] <- paste(f,factors[[f]]$description,names(d),d,sep=". ")
  }
  texts
}
benchmark_simulate_problem <- function(scenario, seed = 1L) benchmark_with_stream(seed, {
  if (is.character(scenario)) scenario <- benchmark_scenarios()[match(scenario,benchmark_scenarios()$scenario_id),]
  if (nrow(scenario)!=1L || anyNA(scenario)) stop("One valid scenario is required.")
  K <- scenario$K; fn <- sprintf("F%02d",seq_len(K)); facets <- paste0("facet",1:4)
  factors <- setNames(lapply(fn,function(f) list(description=paste("Synthetic content",f),
    facets=setNames(lapply(facets,function(g) list(description=paste("Synthetic manifestation",g))),facets))),fn)
  sizes <- if (scenario$stress=="small_pool") rep(3L,4) else if (scenario$stress=="unequal_pool") c(3L,5L,8L,10L) else rep(10L,4)
  items <- do.call(rbind,lapply(fn,function(f) do.call(rbind,lapply(seq_along(facets),function(j)
    data.frame(factor=f,Facet=facets[j],within=seq_len(sizes[j]))))))
  rownames(items) <- NULL; p <- nrow(items)
  items$item_id <- sprintf("%s_i%03d",scenario$scenario_id,seq_len(p))
  items$item_text <- paste("Synthetic statement",items$factor,items$Facet,items$within)
  ids <- items$item_id; fi <- match(items$factor,fn); facet_i <- match(items$Facet,facets)
  Lambda <- matrix(0,p,K,dimnames=list(ids,fn)); Lambda[cbind(seq_len(p),fi)] <- scenario$loading
  Phi <- matrix(scenario$correlation,K,K,dimnames=list(fn,fn)); diag(Phi) <- 1
  if (scenario$stress %in% c("cross_loading","correlated_cross_loading")) {
    bad <- sample(seq_len(p),floor(p/4)); Lambda[cbind(bad,fi[bad] %% K+1L)] <- .2
  }
  suitable <- rep(TRUE,p)
  if (scenario$stress=="infeasible_facet") {
    bad <- which(fi==1L & facet_i==1L); Lambda[bad,] <- 0
    Lambda[cbind(bad,rep(2L,length(bad)))] <- scenario$loading; suitable[bad] <- FALSE
  }
  shared <- Lambda %*% Phi %*% t(Lambda)
  if (any(diag(shared)>=1)) stop("Invalid generator: negative residual variance.")
  Theta <- diag(1-diag(shared)); dimnames(Theta) <- list(ids,ids)
  if (scenario$stress=="residual_dependence") for (g in split(seq_len(p),paste(fi,facet_i))) {
    a <- g[seq.int(1L,length(g)-1L,2L)]; b <- a+1L
    for (j in seq_along(a)) Theta[a[j],b[j]] <- Theta[b[j],a[j]] <- .2*sqrt(Theta[a[j],a[j]]*Theta[b[j],b[j]])
  }
  Sigma <- shared+Theta; dimnames(Sigma) <- list(ids,ids)
  if (min(eigen(Sigma,symmetric=TRUE,only.values=TRUE)$values)<=0) stop("Invalid population; truth is never silently repaired.")
  d <- 512L; B <- qr.Q(qr(matrix(rnorm(d*(5*K+9)),d,5*K+9)))
  factor_basis <- B[,seq_len(K),drop=FALSE]
  facet_basis <- B[,K+seq_len(4*K),drop=FALSE]
  content_fi <- fi
  if (scenario$stress=="semantic_swap") { bad <- sample(seq_len(p),floor(p/4)); content_fi[bad] <- fi[bad] %% K+1L }
  gamma <- if (scenario$stress=="common_direction") 2 else .25
  sigma <- if (scenario$stress=="semantic_noise") 2 else 1
  emb <- t(factor_basis[,content_fi,drop=FALSE])+.25*t(facet_basis[,(fi-1L)*4L+facet_i,drop=FALSE])+
    matrix(gamma*B[,5*K+1L],p,d,byrow=TRUE)+
    .1*t(B[,5*K+1L+sample.int(8L,p,replace=TRUE),drop=FALSE])+matrix(rnorm(p*d,sd=sigma/sqrt(d)),p,d)
  if (scenario$stress=="duplicates") {
    groups <- split(seq_len(p),paste(fi,facet_i)); pairs <- do.call(rbind,lapply(groups,function(g) c(g[1],g[2])))
    # One pair per 10-candidate facet occupies 20%; add disjoint pairs to reach 25%.
    need <- floor(p/8L)
    extra <- do.call(rbind,lapply(groups,function(g) c(g[3],g[4])))
    if (nrow(pairs)<need) pairs <- rbind(pairs,extra[seq_len(need-nrow(pairs)),,drop=FALSE])
    pairs <- pairs[seq_len(need),,drop=FALSE]
    for (j in seq_len(nrow(pairs))) emb[pairs[j,2],] <- emb[pairs[j,1],]+rnorm(d,sd=.01/sqrt(d))
  }
  emb <- emb/sqrt(rowSums(emb^2)); rownames(emb) <- ids
  texts <- benchmark_reference_texts(factors)
  refs <- matrix(0,length(texts),d,dimnames=list(names(texts),NULL))
  for (k in seq_len(K)) {
    refs[paste0("factor::",fn[k]),] <- factor_basis[,k]+.0625*rowSums(facet_basis[,(k-1)*4+1:4,drop=FALSE])
    for (j in 1:4) refs[paste0("facet::",fn[k],"::",facets[j]),] <- factor_basis[,k]+.25*facet_basis[,(k-1)*4+j]
  }
  refs <- refs/sqrt(rowSums(refs^2))
  task <- list(task_id=paste0(scenario$scenario_id,"_",benchmark_hash(seed)),family_id="synthetic",
    instrument_id=scenario$scenario_id,task_version="1",language="Spanish",response_format="5-point Likert",
    population="known_synthetic_population",experiment_eligibility="E1",description="Controlled population and independently distorted semantic proxy",
    factors=factors,items=items[c("item_id","factor","Facet","item_text")],selected_counts=setNames(rep(4L,K),fn),
    scoring_keys=setNames(rep(1,p),ids),anchor_ids=list(),source_url="synthetic:registered-generator",
    data_version="1",permitted_use="synthetic",sample_provenance="no_human_sample",raw_data_hash=benchmark_hash(Sigma),
    preprocessing="none",canonical_item_ids=paste0(scenario$scenario_id,"::",ids),paraphrase_groups=paste0(scenario$scenario_id,"::",ids),
    instrument_group=scenario$scenario_id,respondent_group="no_respondents",independence_status="declared_disjoint",
    response_analysis=list(estimator="ML",rotation="none",criteria=list()),evaluator_version="1",role="development",split_group=scenario$scenario_id)
  primary <- Lambda[cbind(seq_len(p),fi)]
  dominant <- vapply(seq_len(p),function(i) K==1L || abs(primary[i])>max(abs(Lambda[i,-fi[i]])),logical(1))
  list(task=task,selection=list(items=task$items,embeddings=emb,
    references=list(vectors=refs,texts=texts)),
    evaluation=list(schema="benchmark-truth-1",Sigma=Sigma,Lambda=Lambda,Phi=Phi,Theta=Theta,
      content=setNames(ifelse(suitable,"pass","fail"),ids),
      truth_suitable=setNames(suitable & primary>=.4 & dominant,ids),
      scoring_keys=task$scoring_keys,factor_assignment=setNames(items$factor,ids),
      scenario=as.list(scenario),reference_source="known_latent_population"),
    generation=list(scenario=as.list(scenario),seed=seed,realized_eigenvalues=eigen(tcrossprod(emb),symmetric=TRUE,only.values=TRUE)$values))
})
