.plan_ratio_population <- function(pop,ana,unit_costs,alpha,budget,target_power,
                                   n1_range,min_n,max_n2,w1_range,N_ref,grid_n,
                                   radius,max_radius,rel_tol,iter_max,h1_tol,
                                   show_progress,fallback) {
  bound <- .population_integer_bounds(n1_range,min_n,max_n2)
  t0 <- proc.time()[["elapsed"]]
  ratio <- optimize_ratio_2group(pop,ana,unit_costs,w1_range,N_ref,grid_n,
                                 rel_tol,iter_max,show_progress)
  cont <- continuous_allocation_2group(ratio,budget=budget,target_power=target_power,alpha=alpha)
  # If the unrestricted solution violates an absolute sample-size bound
  # or hits the reference domain, don't pretend it solves the constrained
  # problem. Use an explicit frontier search when fallback is enabled.
  constraint_active <- cont$n[1]<bound[1] || cont$n[1]>bound[2] ||
    cont$n[2]<min_n[2] || (is.null(budget)&&cont$n[2]>max_n2)
  fallback_reason <- if(constraint_active) "absolute_sample_bound" else
    if(ratio$diagnostics$boundary) "reference_domain_boundary" else
    if(ratio$diagnostics$H1_max_F>h1_tol) "H1_population_misfit" else ""
  if(fallback_reason=="H1_population_misfit")
    stop("H1 population misfit: planning assumes correctly specified H1.")
  local <- NULL
  if(!nzchar(fallback_reason)) {
    local <- refine_integer_2group(pop,ana,cont,min_n,radius,max_radius,
                                    rel_tol,iter_max,show_progress,n1_range=bound)
    # max_n2 is a target-power search cap. If it would be active, do not
    # accept out-of-cap candidates; the fallback solves the bounded frontier.
    if(is.null(budget) && nrow(local$all) && any(local$all$n2>max_n2))
      fallback_reason <- "target_n2_cap"
    else if(local$diagnostics$status!="local_solution")
      fallback_reason <- paste0("local_",local$diagnostics$status)
  }
  ratio_n <- ratio$diagnostics$evaluations
  local_n <- if(is.null(local)) 0L else local$diagnostics$evaluations
  if(nzchar(fallback_reason) && fallback) {
    if(show_progress) cat("Ratio fallback:",fallback_reason,"\n")
    out <- population_frontier_search(pop,ana,unit_costs,alpha,budget,target_power,
                                       n1_range,min_n,max_n2,search="exhaustive",
                                       rel_tol=rel_tol,iter_max=iter_max,h1_tol=h1_tol,
                                       show_progress=show_progress)
    out$diagnostics$frontier_evaluations <- out$diagnostics$evaluations
    out$diagnostics$frontier_failed_fits <- out$diagnostics$failed_fits
    out$diagnostics$evaluations <- out$diagnostics$evaluations+ratio_n+local_n
    out$diagnostics$failed_fits <- out$diagnostics$failed_fits +
      (if(is.null(local)) 0L else local$diagnostics$failed_fits)
    out$diagnostics$method <- "ratio_then_exhaustive"
  } else if(nzchar(fallback_reason)) {
    # No unverified constrained allocation should be presented as best.
    if(is.null(local))
      local <- list(best=data.frame(),all=data.frame(),diagnostics=list(
        evaluations=0L,failed_fits=0L,global_optimality_certified=FALSE))
    out <- local
    if(constraint_active||fallback_reason=="target_n2_cap") out$best <- out$best[0,,drop=FALSE]
    out$diagnostics$status <- "review"
    out$diagnostics$evaluations <- ratio_n+local_n
    out$diagnostics$method <- "ratio"
    out$profile <- NULL
  } else {
    out <- local
    out$diagnostics$evaluations <- ratio_n+local_n
    out$diagnostics$method <- "ratio"
    out$profile <- NULL
  }
  out$continuous <- cont
  out$ratio <- ratio
  out$ratio_profile <- ratio$profile
  out$local <- local
  out$diagnostics$ratio_evaluations <- ratio_n
  out$diagnostics$integer_evaluations <- local_n
  out$diagnostics$fallback_reason <- fallback_reason
  out$diagnostics$elapsed_seconds <- proc.time()[["elapsed"]]-t0
  out
}

plan_fixed_budget <- function(model_pop_list,model_ana_list,
                              budget,unit_costs=c(1,1),alpha=.05,
                              n1_range=c(20,2000),
                              search=c("adaptive","exhaustive","ratio","ratio_fast"),
                              step_sizes=c(200,50,10,3,1),
                              show_progress=TRUE,
                              min_n=c(2L,2L),
                              w1_range=c(.01,.99),N_ref=100000L,grid_n=21L,
                              radius=3L,max_radius=12L,
                              rel_tol=1e-8,iter_max=2000,h1_tol=1e-7,
                              fallback=TRUE,ratio_tol=1e-4,ratio_fit=NULL) {
  search <- match.arg(search)
  if(!is.null(ratio_fit)&&search!="ratio_fast") stop("ratio_fit is only for ratio_fast.")
  if(!is.numeric(budget)||length(budget)!=1L||!is.finite(budget)||budget<=0)
    stop("budget must be positive.")
  if(search %in% c("ratio","ratio_fast")) {
    .validate_alpha(alpha)
    .validate_population_specifications(model_pop_list)
    .validate_analysis_models(model_ana_list)
    if(length(model_pop_list)!=2L) stop("Two groups required.")
    cst <- .ratio_costs(unit_costs)
    b <- .population_integer_bounds(n1_range,min_n)
    if(sum(cst*c(b[1],min_n[2]))>budget) stop("No budget-feasible allocation.")
    out <- if(search=="ratio_fast") {
      .plan_fast_ratio_population(prepare_pop_models(model_pop_list),model_ana_list,
        unit_costs,alpha,budget,NULL,n1_range,min_n,1000000L,w1_range,N_ref,ratio_tol,
        radius,max_radius,rel_tol,iter_max,h1_tol,show_progress,fallback,ratio_fit)
    } else {
      .plan_ratio_population(prepare_pop_models(model_pop_list),model_ana_list,
        unit_costs,alpha,budget,NULL,n1_range,min_n,1000000L,w1_range,N_ref,grid_n,
        radius,max_radius,rel_tol,iter_max,h1_tol,show_progress,fallback)
    }
  } else {
    out <- population_frontier_search(model_pop_list,model_ana_list,unit_costs,alpha,
      budget=budget,n1_range=n1_range,min_n=min_n,search=search,step_sizes=step_sizes,
      rel_tol=rel_tol,iter_max=iter_max,h1_tol=h1_tol,show_progress=show_progress)
  }
  out$planning <- "fixed_budget"
  out$settings <- list(budget=budget,unit_costs=unit_costs,alpha=alpha,
    n1_range=n1_range,search=search,step_sizes=step_sizes)
  out$settings$min_n <- min_n
  out
}

plan_target_power <- function(model_pop_list,model_ana_list,
                              target_power=.80,unit_costs=c(1,1),alpha=.05,
                              n1_range=c(20,2000),
                              search=c("adaptive","exhaustive","ratio","ratio_fast"),
                              step_sizes=c(200,50,10,3,1),
                              show_progress=TRUE,
                              min_n=c(2L,2L),max_n2=1000000L,
                              w1_range=c(.01,.99),N_ref=100000L,grid_n=21L,
                              radius=3L,max_radius=12L,
                              rel_tol=1e-8,iter_max=2000,h1_tol=1e-7,
                              fallback=TRUE,ratio_tol=1e-4,ratio_fit=NULL) {
  search <- match.arg(search)
  if(!is.null(ratio_fit)&&search!="ratio_fast") stop("ratio_fit is only for ratio_fast.")
  if(!is.numeric(target_power)||length(target_power)!=1L||
     !is.finite(target_power)||target_power<=0||target_power>=1)
    stop("target_power must lie between 0 and 1.")
  if(search %in% c("ratio","ratio_fast")) {
    .validate_alpha(alpha)
    .validate_population_specifications(model_pop_list)
    .validate_analysis_models(model_ana_list)
    if(length(model_pop_list)!=2L) stop("Two groups required.")
    out <- if(search=="ratio_fast") {
      .plan_fast_ratio_population(prepare_pop_models(model_pop_list),model_ana_list,
        unit_costs,alpha,NULL,target_power,n1_range,min_n,max_n2,w1_range,N_ref,ratio_tol,
        radius,max_radius,rel_tol,iter_max,h1_tol,show_progress,fallback,ratio_fit)
    } else {
      .plan_ratio_population(prepare_pop_models(model_pop_list),model_ana_list,
        unit_costs,alpha,NULL,target_power,n1_range,min_n,max_n2,w1_range,N_ref,grid_n,
        radius,max_radius,rel_tol,iter_max,h1_tol,show_progress,fallback)
    }
  } else {
    out <- population_frontier_search(model_pop_list,model_ana_list,unit_costs,alpha,
      target_power=target_power,n1_range=n1_range,min_n=min_n,max_n2=max_n2,
      search=search,step_sizes=step_sizes,rel_tol=rel_tol,iter_max=iter_max,
      h1_tol=h1_tol,show_progress=show_progress)
  }
  out$planning <- "target_power"
  out$settings <- list(target_power=target_power,unit_costs=unit_costs,alpha=alpha,
    n1_range=n1_range,search=search,step_sizes=step_sizes)
  out$settings$min_n <- min_n
  out$settings$max_n2 <- max_n2
  out
}

# Shared lavaan evaluator for reproducing the covariance-rescaled analyses.
rescaled_search_ncp <- function(pop, ana, n, rel_tol = 1e-4, iter_max = 2000) {
  ncp_MGSEM(pop, ana, n, rel_tol = rel_tol, iter_max = iter_max)
}

rescaled_search_power <- function(pop, ana, n, alpha = .05,
                                rel_tol = 1e-4, iter_max = 2000) {
  fit <- rescaled_search_ncp(pop, ana, n, rel_tol, iter_max)
  fit$power <- if (fit$status == "ok") power_from_ncp(fit$ncp, fit$df, alpha) else NA_real_
  fit
}

plan_with_rescaled_covariance <- function(pop, ana, unit_costs, search,
                                   budget = NULL, target_power = NULL,
                                   n1_range = c(20L, 2000L), min_n,
                                   max_n2 = 1000000L,
                                   step_sizes = c(200L, 50L, 10L, 3L, 1L),
                                   alpha = .05, N_ref = 100000L,
                                   show_progress = FALSE, h1_tol = 1e-7) {
  search <- match.arg(search, c("ratio_fast", "adaptive", "exhaustive"))
  if (search != "ratio_fast") {
    result <- population_frontier_search(
      pop, ana, unit_costs, alpha, budget = budget, target_power = target_power,
      n1_range = n1_range, min_n = min_n, max_n2 = max_n2,
      search = search, step_sizes = step_sizes, rel_tol = 1e-4,
      h1_tol = h1_tol, show_progress = show_progress,
      power_evaluator = rescaled_search_power
    )
    result$diagnostics$method <- search
    return(result)
  }

  bounds <- .population_integer_bounds(n1_range, min_n, max_n2)
  ratio <- optimize_ratio_fast_2group(
    pop, ana, unit_costs, N_ref = N_ref, rel_tol = 1e-4, h1_tol = h1_tol,
    show_progress = show_progress, ncp_evaluator = rescaled_search_ncp
  )
  if (ratio$diagnostics$profile_review || ratio$diagnostics$boundary)
    stop("The reference allocation needs review before local refinement.")

  # With covariance rescaling the normalized NCP can vary with total N.
  # The reference calculation only places the seed. Candidate powers are
  # recomputed at their actual integer sizes with the same evaluator.
  seed <- continuous_allocation_2group(ratio, budget, target_power, alpha)
  n1_max <- bounds[2]
  if (!is.null(budget)) {
    n1_max <- min(n1_max, floor((budget - unit_costs[2] * min_n[2]) / unit_costs[1]))
  }
  if (seed$n[1] < bounds[1] || seed$n[1] > n1_max ||
      seed$n[2] < min_n[2] || (is.null(budget) && seed$n[2] > max_n2))
    stop("The ratio seed is outside the recruitment bounds.")

  local <- refine_integer_fast_2group(
    pop, ana, seed, n1_range = n1_range, min_n = min_n, max_n2 = max_n2,
    rel_tol = 1e-4, h1_tol = h1_tol, show_progress = show_progress,
    ncp_evaluator = rescaled_search_ncp
  )
  result <- local
  result$ratio <- ratio
  result$local <- local
  result$diagnostics$method <- search
  result$diagnostics$ratio_evaluations <- nrow(ratio$all)
  result$diagnostics$integer_evaluations <- nrow(local$all)
  result$diagnostics$evaluations <- nrow(ratio$all) + nrow(local$all)
  result
}
