# Multigroup extension, separate from the validated two-group planners.
# Search sample proportions w_g=n_g/N directly on the simplex.
# Reference fitting uses positive integer group sizes. Pairwise exchanges
# and directions toward feasible vertices are numerical search steps.
# No global optimality certificate is asserted. The original q bounds remain
# recruitment-domain constraints, not search coordinates.

.mg_costs <- function(costs,G) {
  if(!is.numeric(costs)||length(costs)!=G||any(!is.finite(costs))||any(costs<=0))
    stop("Specify one positive unit cost per group.")
  as.numeric(costs)
}
.mg_expand <- function(x,G,name,minimum,integer=FALSE) {
  if(length(x)==1L)x <- rep(x,G)
  if(!is.numeric(x)||length(x)!=G||any(!is.finite(x))||any(x<minimum)||
     (integer&&any(x!=floor(x))))stop(paste("Invalid",name))
  as.numeric(x)
}
.mg_project_start <- function(q,lower) {
  slack <- max(0,1-sum(lower))
  if(is.null(q))return(lower+slack/length(lower))
  if(!is.numeric(q)||length(q)!=length(lower)||any(!is.finite(q))||any(q<0)||sum(q)<=0)
    stop("Invalid starting cost shares.")
  q <- q/sum(q)
  y <- pmax(q-lower,0)
  if(sum(y)<=0)y <- rep(1,length(lower))
  lower+slack*y/sum(y)
}
.mg_q_to_w <- function(q,cst) (q/cst)/sum(q/cst)

optimize_ratio_multigroup <- function(model_pop_list,model_ana_list,
    unit_costs=rep(1,length(model_pop_list)), q_lower=.005,
    N_ref=100000L,mesh_start=.20,mesh_tol=.001,max_evaluations=300L,
    start_q=NULL,rel_tol=1e-8,iter_max=2000,h1_tol=1e-7,
    show_progress=FALSE) {
  .validate_population_specifications(model_pop_list)
  .validate_analysis_models(model_ana_list)
  G <- length(model_pop_list)
  if(G<2L)stop("At least two groups required.")
  cst <- .mg_costs(unit_costs,G)
  lower <- .mg_expand(q_lower,G,"q_lower",1e-10)
  if(sum(lower)>1+1e-10)stop("Cost-share lower bounds exceed one.")
  if(sum(lower)>1)lower <- lower/sum(lower)
  if(!is.numeric(N_ref)||length(N_ref)!=1L||!is.finite(N_ref)||
     N_ref!=floor(N_ref)||N_ref<2*G||N_ref>.Machine$integer.max)stop("Invalid N_ref.")
  if(!is.numeric(mesh_start)||length(mesh_start)!=1L||!is.finite(mesh_start)||
     !is.numeric(mesh_tol)||length(mesh_tol)!=1L||!is.finite(mesh_tol)||
     mesh_tol<=0||mesh_start<mesh_tol||mesh_start>1)stop("Invalid mesh control.")
  if(!is.numeric(max_evaluations)||length(max_evaluations)!=1L||
     !is.finite(max_evaluations)||max_evaluations<1||
     max_evaluations!=floor(max_evaluations))stop("Invalid evaluation cap.")
  if(!is.numeric(h1_tol)||length(h1_tol)!=1L||!is.finite(h1_tol)||h1_tol<0)
    stop("Invalid H1 tolerance.")
  pop <- prepare_pop_models(model_pop_list)
  cache <- new.env(parent=emptyenv()); rows <- list(); common_df <- NULL
  limit <- FALSE
  # q_g >= lower_g is equivalent to A %*% w >= 0. Retain the
  # existing feasible domain, but take all search steps in w.
  A <- diag(cst,nrow=G)-outer(lower,cst)
  vertices <- t(vapply(seq_len(G),function(i) {
    v <- lower; v[i] <- v[i]+max(0,1-sum(lower))
    .mg_q_to_w(v,cst)
  },numeric(G)))
  fit_w <- function(w) {
    if(any(w< -1e-10)||abs(sum(w)-1)>1e-9||
       any(drop(A%*%w)< -1e-9*max(cst)))stop("Invalid internal sample-share vector.")
    w <- w/sum(w)
    q <- cst*w/sum(cst*w)
    nr <- .reference_n(w,N_ref,min_ref_n=2L)
    key <- paste(nr,collapse=":")
    if(exists(key,cache,inherits=FALSE))return(get(key,cache,inherits=FALSE))
    if(length(rows)>=max_evaluations){limit <<- TRUE;return(NA_real_)}
    z <- ncp_MGSEM(pop,model_ana_list,nr, rel_tol=rel_tol,iter_max=iter_max)
    if(z$status!="ok")stop(paste("Reference population fitting failed:",z$status,z$message))
    if(!is.finite(z$F_H1)||abs(z$F_H1)>h1_tol)
      stop("Multigroup planning requires correct H1 population fit for integer frontier search.")
    if(is.null(common_df))common_df <<- z$df
    if(z$df!=common_df)stop("LRT df changed across reference allocations.")
    qr <- cst*nr/sum(cst*nr); wr <- nr/sum(nr)
    eta <- z$ncp/sum(cst*nr)
    if(!is.finite(eta)||eta<0)stop("Invalid discrepancy per cost.")
    rows[[length(rows)+1L]] <<- data.frame(
      as.list(setNames(w,paste0("w",seq_len(G)))),
      as.list(setNames(q,paste0("q",seq_len(G)))),
      as.list(setNames(qr,paste0("q_used",seq_len(G)))),
      as.list(setNames(wr,paste0("w_used",seq_len(G)))),
      as.list(setNames(nr,paste0("n_ref",seq_len(G)))),
      eta=eta,deltaF=z$deltaF,df=z$df,F_H1=z$F_H1,
      reference_error=max(abs(w-wr)))
    assign(key,eta,cache)
    if(show_progress&&length(rows)%%20L==0L)
      cat(sprintf("Multigroup reference: %d fits, eta=%.9g\n",length(rows),eta))
    eta
  }
  # Preserve the historical start_q argument; only initialization uses
  # its conversion. All trial moves below use sample-share coordinates.
  w <- if(is.null(start_q)) colMeans(vertices) else
    .mg_q_to_w(.mg_project_start(start_q,lower),cst)
  val <- fit_w(w)
  mesh <- mesh_start; moves <- 0L; scans <- 0L
  if(sum(lower)<1-1e-12)repeat {
    scans <- scans+1L; best_w <- w; best_eta <- val
    try_direction <- function(d,cap=Inf) {
      if(limit||max(abs(d))<=1e-12)return(invisible(NULL))
      d <- d/max(abs(d))
      slack <- pmax(0,drop(A%*%w)); change <- drop(A%*%d)
      dec <- change < -1e-12*max(cst)
      step <- min(mesh,cap,if(any(dec))min(slack[dec]/(-change[dec]))else Inf,
                  if(any(d<0))min(w[d<0]/(-d[d<0]))else Inf)
      if(step<=1e-12)return(invisible(NULL))
      candidate <- w+step*d
      y <- fit_w(candidate)
      if(!is.na(y)&&y>best_eta+1e-10+1e-8*abs(best_eta)) {
        best_eta <<- y; best_w <<- candidate
      }
      invisible(NULL)
    }
    for(i in seq_len(G)) {
      for(j in setdiff(seq_len(G),i)) {
        d <- numeric(G); d[i] <- -1; d[j] <- 1
        try_direction(d)
        if(limit)break
      }
      if(limit)break
    }
    # At active bounds, pairwise moves alone can be blocked. Directions
    # to the feasible vertices supplement them without searching in q.
    if(!limit && any(drop(A%*%w)<=1e-9*max(cst)))
      for(i in seq_len(G)) {
        d <- vertices[i,]-w; try_direction(d,max(abs(d)))
        if(limit)break
      }
    if(best_eta>val) {w <- best_w;val <- best_eta;moves <- moves+1L}
    else {
      if(mesh<=mesh_tol)break
      mesh <- max(mesh_tol,mesh/2)
    }
    if(limit)break
  }
  all <- do.call(rbind,rows)
  # Recover the actual reference allocation associated with the accepted
  # requested w even when an earlier request hit the same cached lattice point.
  q <- cst*w/sum(cst*w)
  nr <- .reference_n(w,N_ref,min_ref_n=2L)
  wused <- nr/sum(nr); qused <- cst*nr/sum(cst*nr)
  list(q=as.numeric(q),w=as.numeric(w),q_used=qused,w_used=wused,
       n_ref=nr,eta=val,df=common_df,unit_costs=cst,q_lower=lower,N_ref=N_ref,
       all=all,diagnostics=list(status=if(limit)"evaluation_limit"else "mesh_stationary",
         evaluations=nrow(all),search_coordinate="w",mesh=mesh,moves=moves,scans=scans,
         active_lower=which(q-lower<=mesh_tol+1e-10),
         max_reference_error=max(all$reference_error),
         max_H1=max(abs(all$F_H1)),global_optimality_certified=FALSE))
}

# Continuous planning handles actual minimum sample sizes separately.
# Fixed budget: q_g >= c_g*m_g/B. For target power, first use the
# common unconstrained ratio; if absolute bounds bind, use a bounded
# approximate outer cost bisection with warm-started inner mesh search.
continuous_multigroup <- function(model_pop_list,model_ana_list,unit_costs,
    budget=NULL,target_power=NULL,alpha=.05,min_n=10L,q_floor=.005,
    N_ref=100000L,mesh_start=.20,mesh_tol=.001,max_evaluations=300L,
    max_budget_iter=12L,cost_tol=.005,rel_tol=1e-8,iter_max=2000,h1_tol=1e-7,
    show_progress=FALSE) {
  if(is.null(budget)==is.null(target_power))stop("Specify exactly one planning objective.")
  .validate_alpha(alpha)
  .validate_population_specifications(model_pop_list);.validate_analysis_models(model_ana_list)
  G <- length(model_pop_list);cst <- .mg_costs(unit_costs,G)
  minimum <- .mg_expand(min_n,G,"min_n",2,TRUE)
  floorq <- .mg_expand(q_floor,G,"q_floor",1e-10)
  if(sum(floorq)>=1)stop("q_floor must sum to less than one.")
  if(!is.numeric(max_budget_iter)||length(max_budget_iter)!=1L||
     !is.finite(max_budget_iter)||max_budget_iter<1||
     max_budget_iter!=floor(max_budget_iter)||!is.numeric(cost_tol)||
     length(cost_tol)!=1L||!is.finite(cost_tol)||cost_tol<=0)
    stop("Invalid outer cost search limits.")
  pop <- prepare_pop_models(model_pop_list)
  fits <- list()
  run <- function(lower,start=NULL) {
    x <- optimize_ratio_multigroup(pop,model_ana_list,cst,lower,N_ref,
           mesh_start,mesh_tol,max_evaluations,start,rel_tol,iter_max,h1_tol,show_progress)
    fits[[length(fits)+1L]] <<- x
    x
  }
  lower_at <- function(B)pmax(floorq,cst*minimum/B)
  budget_mode <- !is.null(budget); bracket <- NULL
  constrained <- FALSE
  if(budget_mode) {
    if(!is.numeric(budget)||length(budget)!=1L||!is.finite(budget)||budget<=0)
      stop("Budget must be positive.")
    low <- lower_at(budget)
    if(sum(low)>1+1e-10)stop("Budget cannot cover minimum sample sizes and q_floor.")
    r <- run(low); B <- budget
    constrained <- any(low>floorq+1e-10)
    lambda <- B*r$eta
  } else {
    r0 <- run(floorq)
    lambda <- ncp_from_power(target_power,r0$df,alpha)
    if(lambda<=0)stop("For multigroup planning, target_power must exceed alpha; otherwise min_n suffices.")
    if(r0$eta<=0)stop("No positive NCP per cost in searched region.")
    B0 <- lambda/r0$eta; B <- B0; r <- r0
    if(any(B0*r0$q/cst<minimum-1e-8)) {
      constrained <- TRUE
      # eta/domain approximated: this is an estimated cost bracket, not
      # a rigorous lower bound on the exact design optimum.
      lo <- max(sum(cst*minimum),B0)
      hi <- max(lo,max(cst*minimum/r0$q),B0)*(1+1e-6)
      feasible_at <- function(B,start=NULL) {
        low <- lower_at(B)
        if(sum(low)>1+1e-10)return(NULL)
        run(low,start)
      }
      upper <- feasible_at(hi,r0$q)
      expand <- 0L
      while(is.null(upper)||hi*upper$eta<lambda) {
        expand <- expand+1L
        if(expand>8L)stop("Could not bracket target cost.")
        hi <- hi*1.25;upper <- feasible_at(hi,r0$q)
      }
      # If the approximate initial lower endpoint is feasible, keep it.
      lower_fit <- feasible_at(lo,upper$q)
      if(!is.null(lower_fit)&&lo*lower_fit$eta>=lambda) {
        hi <- lo;upper <- lower_fit
      } else for(it in seq_len(max_budget_iter)) {
        if(hi-lo<=max(.1,cost_tol*hi))break
        mid <- (hi+lo)/2
        z <- feasible_at(mid,upper$q)
        if(!is.null(z)&&mid*z$eta>=lambda){hi <- mid;upper <- z}else lo <- mid
      }
      B <- hi;r <- upper;bracket <- c(lo,hi)
    }
  }
  n <- B*r$w/sum(cst*r$w)
  list(problem=if(budget_mode)"fixed_budget"else "target_power",
       cost=B,n=n,q=r$q,w=n/sum(n),ncp=B*r$eta,df=r$df,
       power=power_from_ncp(B*r$eta,r$df,alpha),
       target_power=if(budget_mode)NA_real_ else target_power,
       alpha=alpha,unit_costs=cst,min_n=minimum,q_floor=floorq,ratio=r,
       ratio_history=fits,diagnostics=list(
         reference_evaluations=sum(vapply(fits,function(x)x$diagnostics$evaluations,0L)),
         inner_runs=length(fits),absolute_bounds_in_domain=constrained,
         constrained_target=!budget_mode&&constrained,cost_bracket=bracket,
         any_evaluation_limit=any(vapply(fits,function(x)x$diagnostics$status=="evaluation_limit",TRUE)),
         global_optimality_certified=FALSE))
}

# Local integer frontier: enumerate nearby values for the first G-1
# groups. For the last group, use the largest affordable size (budget)
# or smallest size meeting target after incumbent-cost pruning. Every
# evaluated design uses the actual positive integer sizes; bounds
# are enforced. This search grows with G and has a candidate cap.
refine_integer_multigroup <- function(model_pop_list,model_ana_list,continuous,
    radius=2L,max_radius=4L,max_candidates=1500L,max_n=1000000L,
    rel_tol=1e-8,iter_max=2000,h1_tol=1e-7,show_progress=FALSE) {
  pop <- prepare_pop_models(model_pop_list);G <- length(pop)
  .validate_analysis_models(model_ana_list)
  cst <- .mg_costs(continuous$unit_costs,G)
  minimum <- .mg_expand(continuous$min_n,G,"min_n",2,TRUE)
  if(any(!is.finite(continuous$n))||length(continuous$n)!=G||any(continuous$n<minimum-1e-6))
    stop("Continuous solution violates minimum sizes.")
  if(!is.numeric(radius)||length(radius)!=1L||!is.finite(radius)||radius<1||radius!=floor(radius)||
    !is.numeric(max_radius)||length(max_radius)!=1L||!is.finite(max_radius)||
    max_radius<radius||max_radius!=floor(max_radius)||
    !is.numeric(max_candidates)||length(max_candidates)!=1L||!is.finite(max_candidates)||
    max_candidates<1||max_candidates!=floor(max_candidates))stop("Invalid integer search controls.")
  max_n <- .mg_expand(max_n,G,"max_n",2,TRUE)
  if(any(max_n<minimum))stop("max_n below minimum.")
  budget_mode <- identical(continuous$problem,"fixed_budget")
  if(!budget_mode&&!identical(continuous$problem,"target_power"))stop("Unknown planning mode.")
  B <- if(budget_mode)continuous$cost else Inf
  target <- continuous$target_power
  alpha <- continuous$alpha
  .validate_alpha(alpha)
  center <- continuous$n
  nc <- paste0("n",seq_len(G))
  cache <- new.env(parent=emptyenv()); seen <- new.env(parent=emptyenv())
  rows <- list(); incumbent <- NULL;bad <- 0L;visited <- 0L;cap_hit <- FALSE
  fit_n <- function(n) {
    cost <- sum(cst*n)
    if(any(n<minimum)||(!budget_mode&&any(n>max_n))||(budget_mode&&cost>B))
      stop("Attempted invalid integer allocation.")
    key <- paste(n,collapse=":")
    if(exists(key,cache,inherits=FALSE))return(get(key,cache,inherits=FALSE))
    z <- tryCatch(ncp_MGSEM(pop,model_ana_list,n, rel_tol=rel_tol,iter_max=iter_max),
        error=function(e).ncp_failure(n,"error",conditionMessage(e)))
    status <- z$status
    if(status=="ok"&&z$df!=continuous$df)status <- "df_mismatch"
    if(status=="ok"&&(!is.finite(z$F_H1)||abs(z$F_H1)>h1_tol))status <- "H1_population_misfit"
    p <- if(status=="ok")power_from_ncp(z$ncp,z$df,alpha)else NA_real_
    feasible <- is.finite(p)&&(budget_mode||p>=target)
    a <- data.frame(as.list(setNames(n,nc)),cost_used=cost,power=p,ncp=z$ncp,
         df=z$df,feasible=feasible,fit_status=status,message=z$message,F_H1=z$F_H1)
    rows[[length(rows)+1L]] <<- a;assign(key,a,cache)
    if(status!="ok")bad <<- bad+1L
    if(feasible){
      best <- is.null(incumbent)||(if(budget_mode)
          a$ncp>incumbent$ncp||(a$ncp==incumbent$ncp&&a$cost_used<incumbent$cost_used)
        else a$cost_used<incumbent$cost_used||
          (a$cost_used==incumbent$cost_used&&a$ncp>incumbent$ncp))
      if(best)incumbent <<- a
    }
    a
  }
  affordable <- function(prefix,cap) {
    spent <- sum(cst[-G]*prefix)
    n <- floor((cap-spent)/cst[G])
    if(sum(cst*c(prefix,n))>cap)n <- n-1
    if(sum(cst*c(prefix,n+1))<=cap)n <- n+1
    n
  }
  # Target planning needs an actually feasible seed (not a rounded
  # approximate reference power). Increase all sizes proportionally
  # if necessary. If the cap prevents this, flag, do not claim success.
  if(!budget_mode){
    n <- pmax(minimum,pmin(max_n,ceiling(center)))
    for(it in seq_len(20L)){
      a <- fit_n(n)
      if(a$fit_status!="ok"||a$feasible)break
      nn <- pmin(max_n,pmax(n+1,ceiling(n*1.05)))
      if(all(nn==n))break
      n <- nn
    }
  }
  solve_prefix <- function(x){
    if(budget_mode){
      last <- affordable(x,B)
      if(last>=minimum[G])fit_n(c(x,last))
      return(invisible(NULL))
    }
    cap <- min(max_n[G],affordable(x,incumbent$cost_used))
    if(cap<minimum[G])return(invisible(NULL))
    a <- fit_n(c(x,cap))
    if(a$fit_status!="ok"||!a$feasible||cap==minimum[G])return(invisible(NULL))
    hi <- cap;jump <- 1
    repeat{
      lo <- max(minimum[G],hi-jump)
      z <- fit_n(c(x,lo))
      if(z$fit_status!="ok")return(invisible(NULL))
      if(!z$feasible)break
      hi <- lo
      if(hi==minimum[G])return(invisible(NULL))
      jump <- min(max_n[G],2*jump)
    }
    while(hi-lo>1){
      mid <- floor((hi+lo)/2)
      z <- fit_n(c(x,mid))
      if(z$fit_status!="ok")return(invisible(NULL))
      if(z$feasible)hi <- mid else lo <- mid
    }
    invisible(NULL)
  }
  rad <- radius;edge <- TRUE
  if(bad==0L&&(budget_mode||!is.null(incumbent)))repeat{
    lo <- pmax(minimum[-G],floor(center[-G])-rad)
    hi <- pmax(lo,ceiling(center[-G])+rad)
    if(!budget_mode)hi <- pmin(hi,max_n[-G])
    if(any(hi<lo)||prod(hi-lo+1)>max_candidates){
      cap_hit <- TRUE;break
    }
    grid <- expand.grid(lapply(seq_len(G-1L),function(i)seq(lo[i],hi[i])),
                       KEEP.OUT.ATTRS=FALSE)
    d <- rowSums(abs(sweep(as.matrix(grid),2,center[-G])))
    for(ix in order(d)){
      x <- as.numeric(unlist(grid[ix,,drop=FALSE],use.names=FALSE));key <- paste(x,collapse=":")
      if(exists(key,seen,inherits=FALSE))next
      if(visited>=max_candidates){cap_hit <- TRUE;break}
      assign(key,TRUE,seen);visited <- visited+1L
      solve_prefix(x)
      if(bad>0L)break
    }
    if(!is.null(incumbent)){
      bx <- as.numeric(unlist(incumbent[1,nc[-G],drop=FALSE],use.names=FALSE))
      edge <- any(bx>=hi & (budget_mode|hi<max_n[-G]))||
        any(bx<=lo&lo>minimum[-G])||any(bx<lo|bx>hi)
    }
    if(show_progress)cat(sprintf("Multigroup local radius=%d: %d fits, %d prefixes\n",rad,length(rows),visited))
    if(bad>0L||cap_hit||(!edge&&!is.null(incumbent))||rad>=max_radius)break
    rad <- min(max_radius,2*rad)
  }
  all <- if(length(rows))do.call(rbind,rows)else data.frame()
  best <- if(is.null(incumbent))all[0,,drop=FALSE]else incumbent
  status <- if(!nrow(best))"no_feasible_candidate"else
    if(bad>0L||cap_hit||edge)"review"else "local_solution"
  list(best=best,all=all,continuous=continuous,
       diagnostics=list(status=status,evaluations=nrow(all),failed_fits=bad,
        prefixes=visited,final_radius=rad,artificial_window_edge=edge,candidate_cap_hit=cap_hit,
        continuous_status=continuous$ratio$diagnostics$status,
        global_optimality_certified=FALSE))
}

# Public multigroup planning entry point. The original plan_* functions
# remain unchanged for two-group callers.
plan_multigroup <- function(model_pop_list,model_ana_list,
    unit_costs=rep(1,length(model_pop_list)),budget=NULL,target_power=NULL,
    alpha=.05,min_n=10L,q_floor=.005,N_ref=100000L,mesh_start=.20,mesh_tol=.001,
    max_evaluations=300L,max_budget_iter=12L,cost_tol=.005,
    radius=2L,max_radius=4L,max_candidates=1500L,max_n=1000000L,
    rel_tol=1e-8,iter_max=2000,h1_tol=1e-7,show_progress=TRUE) {
  cont <- continuous_multigroup(model_pop_list,model_ana_list,unit_costs,budget,target_power,
      alpha,min_n,q_floor,N_ref,mesh_start,mesh_tol,max_evaluations,max_budget_iter,
      cost_tol,rel_tol,iter_max,h1_tol,show_progress)
  out <- refine_integer_multigroup(model_pop_list,model_ana_list,cont,radius,max_radius,
      max_candidates,max_n,rel_tol,iter_max,h1_tol,show_progress)
  out$ratio <- cont$ratio
  out$planning <- cont$problem
  out$diagnostics$reference_evaluations <- cont$diagnostics$reference_evaluations
  out$diagnostics$integer_evaluations <- out$diagnostics$evaluations
  out$diagnostics$total_evaluations <- out$diagnostics$reference_evaluations+out$diagnostics$integer_evaluations
  if(cont$diagnostics$any_evaluation_limit&&out$diagnostics$status=="local_solution")
    out$diagnostics$status <- "review_reference_limit"
  out
}
