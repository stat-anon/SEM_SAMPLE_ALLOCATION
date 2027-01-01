# Fast two-group planning, kept separate from the validated
# Phase 2/3 ratio implementation for a direct comparison.
#
# Search sample proportions w directly: eta(w)=DeltaF(w)/(c'w).
# Reference fits and a small set of anchors provide a numerical profile.
# Observed shape checks are diagnostic only, not global optimality proofs.

.fast_ratio_signature <- function(pop,ana,cst,w1_range,N_ref,ratio_tol,
                                  rel_tol,iter_max,h1_tol) {
  list(pop=pop,ana=ana,costs=as.numeric(cst),w1_range=as.numeric(w1_range),
       N_ref=as.numeric(N_ref),ratio_tol=ratio_tol,
       rel_tol=rel_tol,iter_max=as.numeric(iter_max),h1_tol=h1_tol,
       search_coordinate="sample_share", covariance_rescaled=TRUE)
}

optimize_ratio_fast_2group <- function(model_pop_list,model_ana_list,
                                     unit_costs=c(1,1),w1_range=c(.01,.99),
                                     N_ref=100000L,ratio_tol=1e-4,
                                     rel_tol=1e-8,iter_max=2000,h1_tol=1e-7,
                                     show_progress=FALSE, ncp_evaluator=ncp_MGSEM) {
  .validate_population_specifications(model_pop_list)
  .validate_analysis_models(model_ana_list)
  if(length(model_pop_list)!=2L) stop("Two groups required.")
  cst <- .ratio_costs(unit_costs)
  if(!is.numeric(w1_range)||length(w1_range)!=2L||
     any(!is.finite(w1_range))||w1_range[1]<=0||w1_range[2]>=1||
     w1_range[2]<=w1_range[1]) stop("w1_range must be inside (0,1).")
  if(!is.numeric(N_ref)||length(N_ref)!=1L||!is.finite(N_ref)||
     N_ref!=floor(N_ref)||N_ref<4||N_ref>.Machine$integer.max)
    stop("N_ref must be a feasible integer.")
  if(!is.numeric(ratio_tol)||length(ratio_tol)!=1L||!is.finite(ratio_tol)||
     ratio_tol<=0||ratio_tol>=.1) stop("ratio_tol must be in (0,.1).")
  if(!is.numeric(h1_tol)||length(h1_tol)!=1L||!is.finite(h1_tol)||h1_tol<0)
    stop("h1_tol must be nonnegative.")
  lo <- max(2,ceiling(N_ref*w1_range[1]-1e-9))
  hi <- min(N_ref-2,floor(N_ref*w1_range[2]+1e-9))
  if(hi<=lo) stop("Increase N_ref or widen w1_range.")
  pop <- prepare_pop_models(model_pop_list)
  q_of_w <- function(w) cst[1]*w/(cst[1]*w+cst[2]*(1-w))
  wlim <- c(lo,hi)/N_ref
  cache <- new.env(parent=emptyenv()); rows <- list(); common_df <- NULL
  fit_k <- function(k) {
    k <- max(lo,min(hi,round(k))); key <- as.character(k)
    if(exists(key,cache,inherits=FALSE)) return(get(key,cache,inherits=FALSE))
    n <- c(k,N_ref-k); w <- n/N_ref
    z <- ncp_evaluator(pop,model_ana_list,n,
                   rel_tol=rel_tol,iter_max=iter_max)
    if(z$status!="ok") stop(sprintf("Fast ratio fit at w1=%.8f failed: %s",w[1],z$message))
    if(!is.finite(z$F_H1)||abs(z$F_H1)>h1_tol)
      stop("Ratio planning requires correct H1 population fit for the integer frontier search.")
    if(is.null(common_df)) common_df <<- z$df
    if(z$df!=common_df) stop("LRT df changed across proportions.")
    eta <- z$deltaF/sum(cst*w)
    if(!is.finite(eta)||eta<0) stop("Invalid normalized discrepancy.")
    rows[[length(rows)+1L]] <<- data.frame(n1_ref=n[1],n2_ref=n[2],
      w1=w[1],w2=w[2],q1=q_of_w(w[1]),deltaF=z$deltaF,eta=eta,df=z$df,F_H1=z$F_H1)
    assign(key,eta,cache)
    if(show_progress) cat(sprintf("Ratio eval %d: w1=%.6f, eta=%.9g\n",
                                   length(rows),w[1],eta))
    eta
  }
  objective <- function(w) fit_k(N_ref*w)
  # Five sample-share anchors; refine the full interval numerically.
  # Cache by actual integer reference allocations.
  anchors <- sort(unique(round(seq(lo,hi,length.out=5L))))
  invisible(vapply(anchors,fit_k,numeric(1)))
  op <- stats::optimize(objective,interval=wlim,maximum=TRUE,tol=ratio_tol)
  k0 <- round(N_ref*op$maximum)
  # Verify adjacent reference lattice points.
  invisible(vapply(unique(pmax(lo,pmin(hi,c(k0-1,k0,k0+1)))),fit_k,numeric(1)))
  all <- do.call(rbind,rows); all <- all[order(all$w1),,drop=FALSE]
  best <- all[which.max(all$eta),,drop=FALSE]; rownames(best) <- NULL
  profile <- all[match(anchors,all$n1_ref),,drop=FALSE]
  # A valley between higher observed values flags a potentially
  # non-unimodal numerical profile. No shape is assumed to be proven.
  violation <- max(pmin(cummax(all$eta),rev(cummax(rev(all$eta))))-all$eta)
  tol <- 1e-9+1e-5*max(all$eta)
  list(best=best,all=all,profile=profile,unit_costs=cst,N_ref=N_ref,
       domain=c(lo,hi)/N_ref,
       signature=if(identical(ncp_evaluator,ncp_MGSEM))
         .fast_ratio_signature(pop,model_ana_list,cst,w1_range,N_ref,
                              ratio_tol,rel_tol,iter_max,h1_tol) else NULL,
       diagnostics=list(evaluations=nrow(all),method="sample_share",search_coordinate="w",
         boundary=best$n1_ref %in% c(lo,hi),H1_max_F=max(abs(all$F_H1)),
         profile_valley=violation,profile_review=violation>tol,
         reference_step=1/N_ref,ratio_tol=ratio_tol,global_optimality_certified=FALSE))
}

# Fast local refinement. For a fixed budget, monotonically increasing NCP
# in n2 means only the maximum affordable n2 can be optimal at a given n1.
# At target power, first obtain an ACTUALLY feasible integer incumbent.
# Then evaluate the largest affordable n2 under its cost, for each n1.
# If it fails the target, no smaller n2 can improve that incumbent. If it
# succeeds, search backward to the smallest feasible integer n2.
# Requires correct H1 and fixed df, checked on every evaluated design.
refine_integer_fast_2group <- function(model_pop_list,model_ana_list,continuous,
                                    n1_range=c(20,2000),min_n=c(2L,2L),
                                    max_n2=1000000L,radius=3L,max_radius=12L,
                                    rel_tol=1e-8,iter_max=2000,h1_tol=1e-7,
                                    show_progress=FALSE, ncp_evaluator=ncp_MGSEM) {
  pop <- prepare_pop_models(model_pop_list)
  .validate_analysis_models(model_ana_list)
  if(length(pop)!=2L) stop("Two groups required.")
  bounds <- .population_integer_bounds(n1_range,min_n,max_n2)
  cst <- .ratio_costs(continuous$unit_costs); alpha <- continuous$alpha
  .validate_alpha(alpha)
  if(!is.numeric(radius)||length(radius)!=1L||!is.finite(radius)||
     radius<1||radius!=floor(radius)||!is.numeric(max_radius)||
     length(max_radius)!=1L||!is.finite(max_radius)||
     max_radius<radius||max_radius!=floor(max_radius)) stop("Invalid search radii.")
  budget_mode <- identical(continuous$problem,"fixed_budget")
  if(!budget_mode&&!identical(continuous$problem,"target_power")) stop("Unknown planning mode.")
  budget <- if(budget_mode) continuous$cost else Inf
  target <- continuous$target_power
  center <- continuous$n
  if(length(center)!=2L||any(!is.finite(center))||any(center<0)) stop("Invalid continuous solution.")
  if(budget_mode) {
    bounds[2] <- min(bounds[2],floor((budget-cst[2]*min_n[2])/cst[1]))
    if(bounds[2]+1<=n1_range[2]&&.affordable_n2(bounds[2]+1,cst,budget)>=min_n[2])
      bounds[2] <- bounds[2]+1
    if(bounds[2]>=bounds[1]&&.affordable_n2(bounds[2],cst,budget)<min_n[2])
      bounds[2] <- bounds[2]-1
    if(bounds[1]>bounds[2]) stop("No affordable allocation.")
  }
  cache <- new.env(parent=emptyenv()); rows <- list(); visited <- integer()
  incumbent <- NULL; seed_ok <- budget_mode; bad <- 0L
  fit_one <- function(n1,n2) {
    cost <- sum(cst*c(n1,n2))
    if(n1<bounds[1]||n1>bounds[2]||n2<min_n[2]||
       (budget_mode&&cost>budget)||(!budget_mode&&n2>max_n2))
      stop("Internal error: attempted out-of-bounds integer allocation.")
    key <- paste(n1,n2,sep=":")
    if(exists(key,cache,inherits=FALSE)) return(get(key,cache,inherits=FALSE))
    z <- tryCatch(ncp_evaluator(pop,model_ana_list,c(n1,n2),
                            rel_tol=rel_tol,iter_max=iter_max),
                  error=function(e).ncp_failure(c(n1,n2),"error",conditionMessage(e)))
    status <- z$status
    if(status=="ok"&&z$df!=continuous$df) status <- "df_mismatch"
    if(status=="ok"&&(!is.finite(z$F_H1)||abs(z$F_H1)>h1_tol))
      status <- "H1_population_misfit"
    p <- if(status=="ok") power_from_ncp(z$ncp,z$df,alpha) else NA_real_
    feasible <- is.finite(p)&&(budget_mode||p>=target)
    row <- data.frame(n1=n1,n2=n2,cost_used=cost,power=p,ncp=z$ncp,df=z$df,
                      feasible=feasible,fit_status=status,message=z$message,F_H1=z$F_H1)
    rows[[length(rows)+1L]] <<- row; assign(key,row,cache)
    if(status!="ok") bad <<- bad+1L
    if(feasible) {
      better <- is.null(incumbent) ||
        (if(budget_mode)
           row$ncp>incumbent$ncp || (row$ncp==incumbent$ncp&&row$cost_used<incumbent$cost_used)
         else row$cost_used<incumbent$cost_used ||
           (row$cost_used==incumbent$cost_used&&row$ncp>incumbent$ncp))
      if(better) incumbent <<- row
    }
    row
  }
  if(!budget_mode) {
    n1 <- max(bounds[1],min(bounds[2],ceiling(center[1])))
    n2 <- max(min_n[2],min(max_n2,ceiling(center[2])))
    jump <- 1
    repeat {
      z <- fit_one(n1,n2)
      if(z$fit_status!="ok") break
      if(z$feasible) {seed_ok <- TRUE; break}
      if(n2>=max_n2) break
      n2 <- min(max_n2,n2+jump); jump <- min(max_n2,2*jump)
    }
  }
  # Use only the n1 window. For the target problem the cap uses a feasible
  # incumbent's actual cost; pruning never treats an untested point as fitted.
  solve_n1 <- function(n1) {
    if(budget_mode) {
      n2 <- .affordable_n2(n1,cst,budget)
      if(n2>=min_n[2]) fit_one(n1,n2)
      return(invisible(NULL))
    }
    cap <- min(max_n2,.affordable_n2(n1,cst,incumbent$cost_used))
    if(cap<min_n[2]) return(invisible(NULL))
    z <- fit_one(n1,cap)
    if(z$fit_status!="ok"||!z$feasible||cap==min_n[2]) return(invisible(NULL))
    hi <- cap; jump <- 1
    repeat {
      lo <- max(min_n[2],hi-jump)
      z <- fit_one(n1,lo)
      if(z$fit_status!="ok") return(invisible(NULL))
      if(!z$feasible) break
      hi <- lo
      if(hi==min_n[2]) return(invisible(NULL))
      jump <- min(max_n2,2*jump)
    }
    while(hi-lo>1) {
      mid <- floor((hi+lo)/2)
      z <- fit_one(n1,mid)
      if(z$fit_status!="ok") return(invisible(NULL))
      if(z$feasible) hi <- mid else lo <- mid
    }
    # Both bracket endpoints were evaluated at their actual sizes.
    invisible(NULL)
  }
  rad <- radius; edge <- TRUE
  if(seed_ok&&bad==0L) repeat {
    lo <- max(bounds[1],floor(center[1])-rad)
    hi <- min(bounds[2],ceiling(center[1])+rad)
    if(lo>hi) break
    candidates <- setdiff(seq(lo,hi),visited)
    candidates <- candidates[order(abs(candidates-center[1]),candidates)]
    for(n1 in candidates) {
      solve_n1(n1); visited <- c(visited,n1)
      if(bad>0L) break
    }
    if(!is.null(incumbent))
      edge <- (incumbent$n1==lo&&lo>bounds[1])||(incumbent$n1==hi&&hi<bounds[2])
    if(show_progress) cat(sprintf("Fast integer radius=%d: %d NCP evaluations, %d n1 points\n",
                                   rad,length(rows),length(visited)))
    if(bad>0L||(!edge&&!is.null(incumbent))||rad>=max_radius) break
    rad <- min(max_radius,2L*rad)
  }
  all <- if(length(rows)) do.call(rbind,rows) else data.frame()
  if(nrow(all)) all <- all[order(all$n1,all$n2),,drop=FALSE]
  best <- if(is.null(incumbent)) all[0,,drop=FALSE] else incumbent
  status <- if(!nrow(best)) "no_feasible_candidate_in_window" else
    if(bad>0L||edge||!seed_ok) "review" else "local_solution"
  list(best=best,all=all,profile=NULL,continuous=continuous,
       diagnostics=list(status=status,evaluations=nrow(all),failed_fits=bad,
        visited_n1=length(visited),final_radius=rad,artificial_window_edge=edge,
        target_seed_feasible=seed_ok,n1_bounds=bounds,global_optimality_certified=FALSE))
}

# Planner adapter with optional ratio reuse. Model moments and analysis
# strings, costs and numerical settings are verified before reusing.
.plan_fast_ratio_population <- function(pop,ana,unit_costs,alpha,budget,target_power,
                                        n1_range,min_n,max_n2,w1_range,N_ref,ratio_tol,
                                        radius,max_radius,rel_tol,iter_max,h1_tol,
                                        show_progress,fallback,ratio_fit=NULL) {
  t0 <- proc.time()[["elapsed"]]
  bound <- .population_integer_bounds(n1_range,min_n,max_n2)
  cst <- .ratio_costs(unit_costs)
  pop <- prepare_pop_models(pop)
  signature <- .fast_ratio_signature(pop,ana,cst,w1_range,N_ref,ratio_tol,rel_tol,iter_max,h1_tol)
  reused <- !is.null(ratio_fit)
  if(reused) {
    if(!isTRUE(all.equal(ratio_fit$signature,signature,tolerance=0)))
      stop("ratio_fit does not match model, costs or numerical settings.")
    ratio <- ratio_fit
  } else ratio <- optimize_ratio_fast_2group(pop,ana,cst,w1_range,N_ref,ratio_tol,
                                             rel_tol,iter_max,h1_tol,show_progress)
  ratio_n <- if(reused) 0L else ratio$diagnostics$evaluations
  # A material observed valley triggers the broader grid-based search.
  if(isTRUE(ratio$diagnostics$profile_review)) {
    if(!fallback) stop("Sample-share profile requires review.")
    out <- .plan_ratio_population(pop,ana,cst,alpha,budget,target_power,n1_range,min_n,
      max_n2,w1_range,N_ref,21L,radius,max_radius,rel_tol,iter_max,h1_tol,show_progress,TRUE)
    out$diagnostics$evaluations <- out$diagnostics$evaluations+ratio_n
    out$diagnostics$fast_ratio_evaluations <- ratio_n
    out$diagnostics$method <- "ratio_fast_then_ratio"
    out$diagnostics$fallback_reason <- "profile_review"
    out$diagnostics$fast_ratio_reused <- reused
    out$fast_ratio <- ratio
    return(out)
  }
  cont <- continuous_allocation_2group(ratio,budget,target_power,alpha)
  active <- cont$n[1]<bound[1]||cont$n[1]>bound[2]||cont$n[2]<min_n[2]||
    (is.null(budget)&&cont$n[2]>max_n2)
  reason <- if(active) "absolute_sample_bound" else
    if(ratio$diagnostics$boundary) "reference_domain_boundary" else ""
  local <- NULL
  if(!nzchar(reason)) {
    local <- refine_integer_fast_2group(pop,ana,cont,n1_range,min_n,max_n2,radius,
                                      max_radius,rel_tol,iter_max,h1_tol,show_progress)
    if(local$diagnostics$status!="local_solution") reason <- paste0("fast_local_",local$diagnostics$status)
  }
  local_n <- if(is.null(local)) 0L else local$diagnostics$evaluations
  if(nzchar(reason)&&fallback) {
    if(show_progress) cat("Fast ratio fallback:",reason,"\n")
    out <- population_frontier_search(pop,ana,cst,alpha,budget,target_power,
                                n1_range,min_n,max_n2,search="exhaustive",
                                rel_tol=rel_tol,iter_max=iter_max,h1_tol=h1_tol,
                                show_progress=show_progress)
    out$diagnostics$frontier_evaluations <- out$diagnostics$evaluations
    out$diagnostics$evaluations <- out$diagnostics$evaluations+ratio_n+local_n
    out$diagnostics$failed_fits <- out$diagnostics$failed_fits+
      (if(is.null(local)) 0L else local$diagnostics$failed_fits)
    out$diagnostics$method <- "ratio_fast_then_exhaustive"
  } else {
    out <- if(is.null(local))
      list(best=data.frame(),all=data.frame(),diagnostics=list(failed_fits=0L)) else local
    if(nzchar(reason)) out$diagnostics$status <- "review"
    out$diagnostics$evaluations <- ratio_n+local_n
    out$diagnostics$method <- "ratio_fast"
  }
  out$continuous <- cont; out$ratio <- ratio; out$ratio_profile <- ratio$profile
  out$local <- local
  out$diagnostics$ratio_evaluations <- ratio_n
  out$diagnostics$integer_evaluations <- local_n
  out$diagnostics$fallback_reason <- reason
  out$diagnostics$fast_ratio_reused <- reused
  out$diagnostics$elapsed_seconds <- proc.time()[["elapsed"]]-t0
  out
}
