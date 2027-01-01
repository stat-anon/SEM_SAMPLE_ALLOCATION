# Unified revised interface. Lower-level functions retain historical argument
# meanings and defaults for exact reproduction.
# engine: lavaan | semPower | SSpower; search: ratio | adaptive | exhaustive.
# Native semPower NCP/power are diagnostic only. No cross-engine fallback.

.mgsem_engine_env <- function(engine,root,h1_tol) {
  if (identical(engine,"SSpower")) .mgsem_make_SSpower(root,h1_tol)
  else .mgsem_make_ncp_engine(engine,root)
}

.mgsem_fit_power <- function(e,engine,pop,ana,n,alpha,rel_tol,iter_max,h1_tol) {
  z <- tryCatch(
    if(engine=="SSpower") e$power_eval(pop,ana,n,alpha,rel_tol,iter_max)
    else e$ncp_MGSEM(pop,ana,n,rel_tol=rel_tol,iter_max=iter_max),
    error=function(err) e$.ncp_failure(n,"error",conditionMessage(err)))
  z$engine <- engine
  z$alpha <- alpha
  z$native_diagnostic <- NULL
  if(z$status=="ok") {
    if(!is.finite(z$F_H1)||abs(z$F_H1)>h1_tol) {
      z$status <- "H1_population_misfit"
      z$message <- "H1 discrepancy exceeds tolerance."
    }
    if(engine!="SSpower") z$power <- e$power_from_ncp(z$ncp,z$df,alpha)
    if(!is.finite(z$power)||z$power<0||z$power>1) {
      z$status <- "invalid_power"
      z$message <- "Invalid population power."
    }
    if(engine=="semPower"&&!is.null(z$semPower_native_ncp)) {
      z$native_diagnostic <- list(
        ncp=z$semPower_native_ncp,
        power=e$power_from_ncp(z$semPower_native_ncp,z$df,alpha),alpha=alpha,
        scaling="n_g-1 at the fitted population model",used_for_optimization=FALSE)
    }
  }
  if(z$status!="ok") z$power <- NA_real_
  z
}

# Evaluate one specified design, with engine-specific diagnostics.
allocation_power <- function(model_pop_list,model_ana_list,n,alpha=.05,
                              engine=c("lavaan","semPower","SSpower"),
                              rel_tol=1e-4,iter_max=2000,
                              h1_tol=1e-7,root=NULL) {
  engine <- match.arg(engine)
  .validate_alpha(alpha)
  if(!is.numeric(h1_tol)||length(h1_tol)!=1L||!is.finite(h1_tol)||h1_tol<0)
    stop("h1_tol must be nonnegative.")
  e <- .mgsem_engine_env(engine,root,h1_tol)
  .mgsem_fit_power(e,engine,model_pop_list,model_ana_list,n,alpha,rel_tol,iter_max,
                   h1_tol)
}

# Exactly one of budget and target_power; ... holds solver-specific arguments.
# The new interface accepts ratio_fast as a compatibility alias for ratio.
# Old plan_fixed_budget and plan_target_power keep their old search meanings.
plan_allocation <- function(model_pop_list,model_ana_list,budget=NULL,target_power=NULL,
                            unit_costs=rep(1,length(model_pop_list)),alpha=.05,
                            engine=c("lavaan","semPower","SSpower"),
                            search=c("ratio","adaptive","exhaustive"),
                            min_n=NULL,rel_tol=1e-4,iter_max=2000,h1_tol=1e-7,
                            show_progress=TRUE,root=NULL,...,plot_grid=0L) {
  engine <- match.arg(engine)
  if(length(search)==1L&&identical(search,"ratio_fast")) search <- "ratio"
  search <- match.arg(search)
  .validate_alpha(alpha)
  .validate_population_specifications(model_pop_list)
  .validate_analysis_models(model_ana_list)
  G <- length(model_pop_list)
  if(is.null(budget)==is.null(target_power))
    stop("Specify exactly one of budget and target_power.",call.=FALSE)
  if(!is.null(budget)&&(!is.numeric(budget)||length(budget)!=1L||!is.finite(budget)||budget<=0))
    stop("budget must be positive.",call.=FALSE)
  if(!is.null(target_power)&&(!is.numeric(target_power)||length(target_power)!=1L||
     !is.finite(target_power)||target_power<=0||target_power>=1))
    stop("target_power must be strictly between 0 and 1.",call.=FALSE)
  if(!is.numeric(unit_costs)||length(unit_costs)!=G||any(!is.finite(unit_costs))||any(unit_costs<=0))
    stop("Provide one positive unit cost per group.",call.=FALSE)
  if(!is.numeric(h1_tol)||length(h1_tol)!=1L||!is.finite(h1_tol)||h1_tol<0)
    stop("h1_tol must be nonnegative.",call.=FALSE)
  if(is.null(min_n)) min_n <- if(G==2L) rep(2L,G) else rep(10L,G)
  if(length(min_n)==1L) min_n <- rep(min_n,G)
  if(!is.numeric(min_n)||length(min_n)!=G||any(!is.finite(min_n))||
     any(min_n<2)||any(min_n!=floor(min_n)))
    stop("min_n must be integers >= 2 (one per group or a scalar).",call.=FALSE)
  if(engine=="SSpower"&&(search=="ratio"||G!=2L))
    stop("SSpower planning supports two-group adaptive/exhaustive only; use lavaan or semPower for Ratio-Based Search.",call.=FALSE)
  if(G>2L&&search!="ratio")
    stop("Multiple-group planning currently supports Ratio-Based Search only.",call.=FALSE)
  if(!is.numeric(plot_grid)||length(plot_grid)!=1L||!is.finite(plot_grid)||
     plot_grid!=floor(plot_grid)||plot_grid<0||plot_grid==1L||plot_grid>10000)
    stop("plot_grid must be 0 or an integer from 2 to 10000.",call.=FALSE)
  if(plot_grid>0L && (G!=2L || search!="ratio"))
    stop("plot_grid is available for two-group Ratio-Based Search only.",call.=FALSE)
  extra <- list(...)
  if(length(extra)&&(is.null(names(extra))||any(!nzchar(names(extra)))||anyDuplicated(names(extra))))
    stop("Give distinct names to all solver-specific arguments.",call.=FALSE)
  if ("scaling" %in% names(extra))
    stop("The scaling argument has been removed.", call. = FALSE)
  if ("power_evaluator" %in% names(extra))
    stop("External power evaluators are not supported.", call. = FALSE)
  ratio_fit <- extra$ratio_fit
  extra$ratio_fit <- NULL
  can_reuse_ratio <- G == 2L && engine == "lavaan" &&
    search == "ratio"
  if (!is.null(ratio_fit)) {
    if (!can_reuse_ratio || !is.list(ratio_fit) || !identical(ratio_fit$engine, engine) ||
        is.null(ratio_fit$signature))
      stop("Use a reusable_ratio from a two-group lavaan ratio plan.",
           call. = FALSE)
    extra$ratio_fit <- ratio_fit
  }

  e <- .mgsem_engine_env(engine,root,h1_tol)
  pop <- e$prepare_pop_models(model_pop_list)
  base_args <- list(model_pop_list=pop,model_ana_list=model_ana_list,
      unit_costs=unit_costs,alpha=alpha,min_n=min_n,rel_tol=rel_tol,
      iter_max=iter_max,h1_tol=h1_tol,show_progress=show_progress)
  mode <- if(is.null(budget)) "target_power" else "fixed_budget"
  objective <- if(is.null(budget)) list(target_power=target_power) else list(budget=budget)
  if(G>2L) {
    out <- do.call(e$plan_multigroup,c(base_args,objective,extra))
  } else if(search !="ratio") {
    evaluator <- function(pop, ana, n, alpha, rel_tol, iter_max)
      .mgsem_fit_power(e,engine,pop,ana,n,alpha,rel_tol,iter_max,h1_tol)
    out <- do.call(e$population_frontier_search,c(base_args,objective,
                   list(search=search,power_evaluator=evaluator),extra))
    out$planning <- mode
    out$diagnostics$method <- search
    out$diagnostics$direct_power <- engine=="SSpower"
  } else {
    internal_search <- if(search=="ratio") "ratio_fast" else search
    out <- do.call(e[[paste0("plan_",mode)]],c(base_args,objective,
                   list(search=internal_search),extra))
  }
  # Preserve actual internal method and fallback, but name the requested
  # method consistently in the new public interface.
  d <- out$diagnostics
  d$engine <- engine; d$search <- search
  d$implementation_method <- d$method
  if(!is.null(d$method)) {
    d$method <- switch(d$method,ratio_fast="ratio",ratio_fast_then_ratio="ratio_grid_fallback",
        ratio_fast_then_exhaustive="ratio_then_exhaustive",
        population_adaptive="adaptive",population_exhaustive="exhaustive",d$method)
  } else d$method <- search
  out$diagnostics <- d
  if (can_reuse_ratio) {
    fit <- if (is.null(out$fast_ratio)) out$ratio else out$fast_ratio
    if (!is.null(fit$signature)) {
      fit$engine <- engine
      out$reusable_ratio <- fit
    }
  }
  if(is.null(out$settings)) out$settings <- list()
  out$settings$engine <- engine; out$settings$search <- search
  out$settings$unit_costs <- unit_costs
  out$settings$alpha <- alpha; out$settings$min_n <- min_n
  if (G == 2L && is.null(out$settings$n1_range)) {
    out$settings$n1_range <- if (is.null(extra$n1_range)) c(20L, 2000L) else extra$n1_range
    if (is.null(budget))
      out$settings$max_n2 <- if (is.null(extra$max_n2)) 1000000L else extra$max_n2
  }
  out$settings["budget"] <- list(budget)
  out$settings["target_power"] <- list(target_power)
  out$settings$group_count <- G
  # Recheck selected integer design with same engine and alpha. Keep failed
  # design as review_candidate, not as a feasible answer.
  if(!is.null(out$best)&&nrow(out$best)==1L) {
    n <- as.numeric(unlist(out$best[1,paste0("n",seq_len(G))],use.names=FALSE))
    z <- .mgsem_fit_power(e,engine,pop,model_ana_list,n,alpha,
                          rel_tol,iter_max,h1_tol)
    cost <- sum(unit_costs*n)
    out$selected_fit <- z
    feasible <- isTRUE(z$status=="ok"&&all(is.finite(n))&&all(n==floor(n))&&
      all(n>=min_n)&&is.finite(cost)&&
      (if(is.null(budget)) z$power>=target_power else cost<=budget))
    out$diagnostics$selected_recheck_pass <- feasible
    out$diagnostics$selected_recheck <- 1L
    if(feasible) {
      out$best$cost_used <- cost; out$best$power <- z$power
      out$best$ncp <- z$ncp; out$best$df <- z$df; out$best$F_H1 <- z$F_H1
      if(!is.null(z$native_diagnostic)) {
        out$best$native_ncp_diagnostic <- z$native_diagnostic$ncp
        out$best$native_power_diagnostic <- z$native_diagnostic$power
      }
    } else {
      out$review_candidate <- out$best
      out$review_candidate$feasible <- FALSE
      out$best <- out$best[0,,drop=FALSE]
      out$diagnostics$status <- "review_selected_recheck"
      if(!is.null(out$diagnostics$conditional_integer_optimum)) out$diagnostics$conditional_integer_optimum <- FALSE
      out$diagnostics$global_optimality_certified <- FALSE
    }
  } else {
    out$diagnostics$selected_recheck_pass <- FALSE
    out$diagnostics$selected_recheck <- 0L
  }
  if(plot_grid>0L) {
    out$ratio_plot <- tryCatch(
      .evaluate_ratio_plot_grid(out$ratio,e$ncp_MGSEM,pop,model_ana_list,
                                plot_grid,rel_tol,iter_max,h1_tol,show_progress),
      error=function(err) {
        warning("Optional ratio plot grid failed: ",conditionMessage(err),
                "; using the original ratio evaluations.",call.=FALSE)
        list(all=NULL,diagnostics=list(error=conditionMessage(err),
                                      used_for_optimization=FALSE))
      })
    if(isTRUE(out$ratio_plot$diagnostics$higher_eta_observed))
      warning("Plot grid observed a higher eta; review the selected design with direct search.",call.=FALSE)
  }
  out
}
