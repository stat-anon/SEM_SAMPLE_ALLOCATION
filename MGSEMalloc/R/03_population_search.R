# Two-group integer frontier search. Retains the original
# adaptive grid idea or enumerates all feasible integer n1 values.
# H1 must fit the population (F_H1 approximately zero); under this
# condition the optimized population LRT discrepancy is nondecreasing
# in either group sample size. This justifies the frontier search:
# maximum affordable n2 (budget), minimum feasible n2 (target).
# Never substitute a neighboring n2's power after a fitting failure.

.population_integer_bounds <- function(n1_range, min_n, max_n2 = 1000000L) {
  if (!is.numeric(n1_range) || length(n1_range)!=2L ||
      any(!is.finite(n1_range)) || any(n1_range!=floor(n1_range)) ||
      n1_range[1]<1 || n1_range[2]<n1_range[1])
    stop("n1_range must be an inclusive integer interval.")
  if (!is.numeric(min_n) || length(min_n)!=2L || any(!is.finite(min_n)) ||
      any(min_n<2) || any(min_n!=floor(min_n)))
    stop("min_n must contain two integers >=2.")
  if (!is.numeric(max_n2) || length(max_n2)!=1L || !is.finite(max_n2) ||
      max_n2!=floor(max_n2) || max_n2<min_n[2])
    stop("max_n2 must be an integer >= min_n[2].")
  lo <- max(n1_range[1],min_n[1]); hi <- n1_range[2]
  if (lo>hi) stop("No feasible n1 in the requested interval.")
  c(lo,hi)
}

.affordable_n2 <- function(n1, cst, budget) {
  n2 <- floor((budget-cst[1]*n1)/cst[2])
  # correct possible floating-point floor error, without exceeding budget
  if (cst[1]*n1+cst[2]*n2>budget) n2 <- n2-1
  if (cst[1]*n1+cst[2]*(n2+1)<=budget) n2 <- n2+1
  n2
}

population_frontier_search <- function(model_pop_list, model_ana_list,
                                      unit_costs=c(1,1), alpha=.05,
                                      budget=NULL, target_power=NULL,
                                      n1_range=c(20,2000), min_n=c(2L,2L),
                                      max_n2=1000000L,
                                      search=c("adaptive","exhaustive"),
                                      step_sizes=c(200,50,10,3,1),
                                      rel_tol=1e-8, iter_max=2000,
                                      h1_tol=1e-7, show_progress=TRUE, power_evaluator=NULL) {
  search <- match.arg(search)
  cst <- .ratio_costs(unit_costs); .validate_alpha(alpha)
  .validate_population_specifications(model_pop_list)
  .validate_analysis_models(model_ana_list)
  if(length(model_pop_list)!=2L) stop("Two groups required.")
  if(is.null(budget)==is.null(target_power))
    stop("Specify exactly one planning objective.")
  if(!is.numeric(h1_tol)||length(h1_tol)!=1L||!is.finite(h1_tol)||h1_tol<0)
    stop("h1_tol must be nonnegative.")
  bound <- .population_integer_bounds(n1_range,min_n,max_n2)
  budget_mode <- !is.null(budget)
  if (budget_mode) {
    if (!is.numeric(budget)||length(budget)!=1L||!is.finite(budget)||budget<=0)
      stop("budget must be positive.")
    bound[2] <- min(bound[2],floor((budget-cst[2]*min_n[2])/cst[1]))
    if (bound[2]+1<=n1_range[2] &&
        .affordable_n2(bound[2]+1,cst,budget)>=min_n[2]) bound[2] <- bound[2]+1
    if (bound[2]>=bound[1] &&
        .affordable_n2(bound[2],cst,budget)<min_n[2]) bound[2] <- bound[2]-1
    if (bound[1]>bound[2]) stop("No budget-feasible allocation.")
  } else if (!is.numeric(target_power)||length(target_power)!=1L||
             !is.finite(target_power)||target_power<=0||target_power>=1)
    stop("target_power must be in (0,1).")
  if (!is.numeric(step_sizes)||!length(step_sizes)||any(!is.finite(step_sizes))||
      any(step_sizes<1)||any(step_sizes!=floor(step_sizes))) stop("Invalid step_sizes.")
  steps <- sort(unique(c(step_sizes,1)),decreasing=TRUE)
  pop <- prepare_pop_models(model_pop_list)
  cache <- new.env(parent=emptyenv()); all_rows <- list(); frontier <- list()
  common_df <- NULL; warm <- NULL
  fit_one <- function(n1,n2) {
    key <- paste(n1,n2,sep=":")
    if(exists(key,cache,inherits=FALSE)) return(get(key,cache,inherits=FALSE))
    z <- tryCatch(
      if(is.null(power_evaluator)) ncp_MGSEM(pop,model_ana_list,c(n1,n2), rel_tol=rel_tol,iter_max=iter_max)
      else power_evaluator(pop,model_ana_list,c(n1,n2),alpha=alpha,
        rel_tol=rel_tol,iter_max=iter_max),
                  error=function(e) .ncp_failure(c(n1,n2),"error",conditionMessage(e)))
    status <- z$status
    if (status=="ok") {
      if(is.null(common_df)) common_df <<- z$df
      if(z$df!=common_df) status <- "df_mismatch"
      if(!is.finite(z$F_H1)||abs(z$F_H1)>h1_tol) status <- "H1_population_misfit"
    }
    p <- if(status!="ok") NA_real_ else if(is.null(power_evaluator))
      power_from_ncp(z$ncp,z$df,alpha) else z$power
    if(status=="ok" && (!is.finite(p)||p<0||p>1)) {
      status <- "invalid_power"; p <- NA_real_
    }
    feasible <- is.finite(p) && (budget_mode || p>=target_power)
    row <- data.frame(n1=n1,n2=n2,cost_used=sum(cst*c(n1,n2)),power=p,
                      ncp=z$ncp,df=z$df,feasible=feasible,fit_status=status,
                      message=z$message,F_H1=z$F_H1, stringsAsFactors=FALSE)
    all_rows[[length(all_rows)+1L]] <<- row
    assign(key,row,cache)
    row
  }
  failure_row <- function(n1,status) data.frame(n1=n1,n2=NA_real_,cost_used=NA_real_,
    power=NA_real_,ncp=NA_real_,df=NA_real_,feasible=FALSE,fit_status=status,
    message="",F_H1=NA_real_, stringsAsFactors=FALSE)
  # Warm-started, exponentially expanding bracket, followed by exact integer
  # bisection. A failed evaluation is a REVIEW row, not a monotonic sign.
  target_frontier <- function(n1) {
    low_limit <- min_n[2]; high_limit <- max_n2
    start <- if(is.null(warm)) min(high_limit,max(low_limit,1000)) else
      min(high_limit,max(low_limit,warm))
    a <- fit_one(n1,start)
    if(a$fit_status!="ok") return(failure_row(n1,a$fit_status))
    if(a$feasible) {
      hi <- start
      if(hi==low_limit) {warm <<- hi; return(a)}
      jump <- 1
      repeat {
        lo <- max(low_limit,hi-jump)
        b <- fit_one(n1,lo)
        if(b$fit_status!="ok") return(failure_row(n1,b$fit_status))
        if(!b$feasible) break
        hi <- lo
        if(hi==low_limit) {warm <<- hi; return(b)}
        jump <- min(high_limit,2*jump)
      }
    } else {
      lo <- start
      if(lo==high_limit) {warm <<- high_limit; return(failure_row(n1,"target_not_reached_within_cap"))}
      jump <- if(is.null(warm)) max(1,start) else 1
      repeat {
        hi <- min(high_limit,lo+jump)
        b <- fit_one(n1,hi)
        if(b$fit_status!="ok") return(failure_row(n1,b$fit_status))
        if(b$feasible) break
        lo <- hi
        if(lo==high_limit) {warm <<- high_limit; return(failure_row(n1,"target_not_reached_within_cap"))}
        jump <- min(high_limit,2*jump)
      }
    }
    while(hi-lo>1) {
      mid <- floor((lo+hi)/2)
      b <- fit_one(n1,mid)
      if(b$fit_status!="ok") return(failure_row(n1,b$fit_status))
      if(b$feasible) hi <- mid else lo <- mid
    }
    b <- fit_one(n1,hi); a <- fit_one(n1,hi-1)
    if(b$fit_status!="ok"||a$fit_status!="ok"||!b$feasible||a$feasible)
      return(failure_row(n1,"invalid_bracket"))
    warm <<- hi
    b
  }
  evaluate_n1 <- function(n1) {
    key <- as.character(n1)
    if(!is.null(frontier[[key]])) return(invisible(NULL))
    z <- if (budget_mode) fit_one(n1,.affordable_n2(n1,cst,budget)) else target_frontier(n1)
    frontier[[key]] <<- z
    if(show_progress && (length(frontier)%%25L==0L||length(frontier)==1L))
      cat(sprintf("%s: n1=%d, %d frontier points, %d %s evaluations\n",
                  search,n1,length(frontier),length(all_rows),
                  if(is.null(power_evaluator)) "NCP" else "power"))
  }
  choose <- function(a) {
    good <- a[a$feasible & a$fit_status=="ok",,drop=FALSE]
    if(!nrow(good)) return(good)
    objective <- if(is.null(power_evaluator)) good$ncp else good$power
    ix <- if(budget_mode) order(-objective,good$cost_used,good$n1) else
      order(good$cost_used,-objective,good$n1)
    good[ix[1L],,drop=FALSE]
  }
  if(search=="exhaustive") {
    for(n1 in seq(bound[1],bound[2])) evaluate_n1(n1)
  } else {
    window <- bound
    for(step in steps) {
      for(n1 in sort(unique(c(seq(window[1],window[2],by=step),window[2]))))
        evaluate_n1(n1)
      best <- choose(do.call(rbind,frontier))
      if(nrow(best)) window <- c(max(bound[1],best$n1-step),min(bound[2],best$n1+step))
      else window <- bound
    }
  }
  prof <- do.call(rbind,frontier); prof <- prof[order(prof$n1),,drop=FALSE]
  actual <- do.call(rbind,all_rows); actual <- actual[order(actual$n1,actual$n2),,drop=FALSE]
  best <- choose(prof)
  failed <- sum(actual$fit_status!="ok")
  unresolved <- sum(!prof$fit_status %in% c("ok","target_not_reached_within_cap"))
  capped <- sum(prof$fit_status=="target_not_reached_within_cap")
  # H1 numerical fit + monotonicity assumption + exhaustive n1 may support
  # optimality inside the stated bounds/cap, but never claim it after a failure.
  status <- if(!nrow(best)) "no_feasible_candidate" else
    if(failed||unresolved) "review" else if(search=="exhaustive") "exhaustive_frontier" else "adaptive_frontier"
  list(best=best,all=actual,profile=prof,
       diagnostics=list(status=status,method=paste0("population_",search),
         evaluations=nrow(actual),frontier_points=nrow(prof),failed_fits=failed,
         unresolved_n1=unresolved,capped_n1=capped,n1_bounds=bound,
         max_n2=if(budget_mode) NA_real_ else max_n2,
         conditional_integer_optimum=search=="exhaustive"&&failed==0&&unresolved==0&&nrow(best)>0&&
           (is.null(power_evaluator)||best$power<1),
         saturated_power_ties=if(is.null(power_evaluator)||!nrow(best)) NA_integer_ else
           sum(prof$fit_status=="ok" & prof$feasible & prof$power==1,na.rm=TRUE),
         global_optimality_certified=FALSE))
}
