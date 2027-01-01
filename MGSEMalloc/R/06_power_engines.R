# Power engine adapters using the original covariance rescaling.
# Promoted from the validated semPower and SSpower experiments.
# Optional dependencies load only when requested.
.sp_num <- function(x) as.numeric(unlist(x, use.names = FALSE))

# Normalize matrix/vector classes, NOT the numerical population moments.
# Strictly align rows, columns and means by variable names.
.sp_plain_moments <- function(S, mu, target=NULL) {
  if (!is.matrix(S) || !is.numeric(S) || nrow(S)!=ncol(S) ||
      !is.numeric(mu) || length(mu)!=nrow(S))
    stop("Invalid covariance or mean dimensions.")
  rn <- rownames(S); cn <- colnames(S); mn <- names(mu)
  if (is.null(cn) || is.null(rn) || anyDuplicated(cn) || anyDuplicated(rn) ||
      !setequal(rn,cn))
    stop("Covariance must have matching, unique row and column names.")
  if (is.null(target)) target <- cn
  if (!setequal(target,cn)) stop("Moment variable mismatch.")
  if (!is.null(mn)) {
    if (anyDuplicated(mn) || !setequal(mn,target)) stop("Mean variable mismatch.")
    mu <- mu[match(target,mn)]
  } else {
    # For an unnamed vector, use the accompanying covariance column order.
    mu <- mu[match(target,cn)]
  }
  S <- S[match(target,rn),match(target,cn),drop=FALSE]
  S <- matrix(as.numeric(S),nrow=length(target),ncol=length(target),
              dimnames=list(target,target))
  mu <- setNames(as.numeric(mu),target)
  if (any(!is.finite(c(S,mu)))) stop("Nonfinite population/implied moments.")
  list(cov=S,mean=mu)
}

.sp_group_F <- function(S, mu, Shat, muhat) {
  p <- .sp_plain_moments(S,mu)
  h <- .sp_plain_moments(Shat,muhat,target=colnames(p$cov))
  C0 <- chol(p$cov); C1 <- chol(h$cov)
  P <- chol2inv(C1)
  d <- p$mean-h$mean
  2 * (sum(log(diag(C1))) - sum(log(diag(C0)))) +
    sum(P * p$cov) + drop(crossprod(d, P %*% d)) - nrow(p$cov)
}

.mgsem_semPower_ncp <- function(model_pop_list, model_ana_list, n,
                               rel_tol=1e-4, iter_max=2000) {
  .validate_population_specifications(model_pop_list)
  .validate_analysis_models(model_ana_list)
  .validate_sample_sizes(n, length(model_pop_list))
  if (any(n < 2)) stop("semPower requires n >= 2 in each group.")
  if (!is.finite(rel_tol) || rel_tol <= 0 || !is.finite(iter_max) || iter_max <= 0)
    stop("Invalid lavaan control.")
  if (!requireNamespace("semPower", quietly=TRUE))
    stop("Install semPower before requesting this engine.")
  pop <- prepare_pop_models(model_pop_list)
  # Preserve variable names but discard lavaan.matrix.symmetric/vector classes.
  pop <- lapply(pop,function(g) .sp_plain_moments(g$cov,g$mean))
  G <- length(n); N <- sum(n); warnings <- character()
  # semPower also uses Sigma to evaluate discrepancies. Transform the
  # input once and disable further rescaling so both steps use the same moments.
  for (g in seq_len(G)) pop[[g]]$cov <- pop[[g]]$cov * ((n[g]-1)/n[g])
  fail <- function(e) {
    z <- .ncp_failure(n, "semPower_error", conditionMessage(e))
    z$engine <- "semPower"; z$warnings <- paste(warnings, collapse=" | ")
    # semPower 2.1.x ordering code may drop 1x1 matrix dimensions. Do not
    # patch its namespace, substitute a different model, or silently fall back.
    if (all(vapply(pop,function(g) nrow(g$cov)==1L,FALSE)) &&
        grepl("row/col names",conditionMessage(e),fixed=TRUE)) {
      z$status <- "semPower_single_variable_unsupported"
      z$message <- paste("Single-observed-variable semPower interface limitation;",
                         conditionMessage(e))
    }
    z
  }
  tryCatch({
    opts <- list(sample.nobs=as.list(as.integer(n)),
                 likelihood="normal", sample.cov.rescale=FALSE,
                 meanstructure=TRUE, se="none", information="expected",
                 test="standard", control=list(rel.tol=rel_tol, iter.max=iter_max))
    a <- withCallingHandlers(
      semPower::semPower.powerLav(
        type="post-hoc", Sigma=lapply(pop, function(g) g$cov),
        mu=lapply(pop, function(g) g$mean), modelH0=model_ana_list[[1]],
        modelH1=model_ana_list[[2]], fitH1model=TRUE, fittingFunction="ML",
        N=as.list(as.integer(n)), alpha=.05, simulatedPower=FALSE,
        lavOptions=opts, lavOptionsH1=opts),
      warning=function(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      })
    # Post-hoc N is the requested vector; it is not the actual fitted nobs.
    if (!identical(.sp_num(a[["N"]]), as.numeric(n)))
      stop("semPower returned unexpected N.")
    df <- .sp_num(a[["df"]])
    dF <- .sp_num(a[["fmin.g"]])
    if (length(df)!=1L || !is.finite(df) || df <= 0 ||
        length(dF)!=G || any(!is.finite(dF)))
      stop("Missing/invalid semPower df or group-specific discrepancy.")
    native_ncp <- .sp_num(if (is.null(a[["impliedNCP"]])) a[["ncp"]] else a[["impliedNCP"]])
    native_power <- .sp_num(if (is.null(a[["impliedPower"]])) a[["power"]] else a[["impliedPower"]])
    expected_native <- sum((n-1)*dF)
    if (length(native_ncp)!=1L || !is.finite(native_ncp) || native_ncp < 0 ||
        abs(native_ncp-expected_native)>1e-7*max(1,abs(expected_native)))
      stop("Native NCP does not match expected per-group (n_g-1) scaling.")
    if (length(native_power)!=1L || !is.finite(native_power) ||
        abs(native_power-power_from_ncp(native_ncp,df,.05))>1e-6)
      stop("Unexpected native semPower power.")
    # H0 moments are returned, H1 moments are not. Infer H1 F by subtraction.
    mats <- list(a[["Sigma"]],a[["mu"]],a[["SigmaHat"]],a[["muHat"]])
    if (any(vapply(mats, length, 0L)!=G))
      stop("Missing multigroup moments.")
    # Verify that the population moments returned by semPower match the input.
    F0 <- vapply(seq_len(G), function(g) {
      p <- pop[[g]]
      r <- .sp_plain_moments(mats[[1]][[g]],mats[[2]][[g]],
                             target=colnames(p$cov))
      # Compare numerical values after name alignment, independent of class.
      dc <- max(abs(p$cov-r$cov))
      dm <- max(abs(p$mean-r$mean))
      if (!isTRUE(all.equal(as.numeric(p$cov),as.numeric(r$cov),tolerance=1e-10)) ||
          !isTRUE(all.equal(as.numeric(p$mean),as.numeric(r$mean),tolerance=1e-10)))
        stop(sprintf("Population moment mismatch, group %d: max covariance diff=%.12g; max mean diff=%.12g",
                     g,dc,dm))
      .sp_group_F(mats[[1]][[g]],mats[[2]][[g]],mats[[3]][[g]],mats[[4]][[g]])
    }, 0.0)
    F1 <- F0-dF
    if (any(F0 < -1e-7) || any(F1 < -1e-7)) stop("Invalid inferred fit discrepancies.")
    ncp_raw <- sum(n*dF)
    if (ncp_raw < -1e-7*max(1,sum(n*abs(F0)),sum(n*abs(F1))))
      stop("Materially negative normal-ML NCP.")
    ncp <- max(0,ncp_raw)
    list(status="ok", message="", n=n,N=N,w=n/N,ncp=ncp,ncp_raw=ncp_raw,
         df=df,deltaF=ncp/N,F_H0=sum(n*pmax(0,F0))/N,F_H1=sum(n*pmax(0,F1))/N,
         engine="semPower",warnings=paste(warnings,collapse=" | "),
         semPower_native_ncp=native_ncp,semPower_native_power_at_alpha05=native_power,
         semPower_group_deltaF=dF, F_H1_inferred=TRUE)
  }, error=fail)
}

# Packaged source: isolate copies of the exact core closures in a child
# of the package namespace, instead of sourcing files from a caller's directory.
.mgsem_core_symbols <- c(
  ".validate_population_model", ".validate_population_specifications",
  ".validate_population_moments", ".validate_analysis_models",
  ".validate_sample_sizes", ".validate_allocation_weights", ".validate_alpha",
  ".validate_planning_inputs", "lower2full", "extract_pop_model", "prepare_pop_models",
  "power_from_ncp", "ncp_from_power", ".ncp_failure", "ncp_MGSEM", "power_MGSEM",
  ".reference_n", "discrepancy_MGSEM", "find_n2_given_power", "find_n2_given_budget",
  "find_best_min_cost", "find_best_max_power", "grid_search_max_power",
  "grid_search_min_cost", "adaptive_step_max_power", "adaptive_step_min_cost",
  ".ratio_costs", "optimize_ratio_2group", "continuous_allocation_2group",
  "refine_integer_2group", ".population_integer_bounds", ".affordable_n2",
  "population_frontier_search", ".fast_ratio_signature", "optimize_ratio_fast_2group",
  "refine_integer_fast_2group", ".plan_fast_ratio_population", ".mg_costs",
  ".mg_expand", ".mg_project_start", ".mg_q_to_w", "optimize_ratio_multigroup",
  "continuous_multigroup", "refine_integer_multigroup", "plan_multigroup",
  ".plan_ratio_population", "plan_fixed_budget", "plan_target_power",
  "plot_allocation_diagnostics", "plot_ratio_diagnostics"
)
.mgsem_make_ncp_engine <- function(engine=c("lavaan","semPower"), root=NULL) {
  engine <- match.arg(engine)
  if (!is.null(root)) stop("The installed package does not accept a project root.",call.=FALSE)
  if (!requireNamespace("lavaan",quietly=TRUE)) stop("lavaan is required.")
  if (engine=="semPower" && !requireNamespace("semPower",quietly=TRUE))
    stop("Install semPower first.")
  ns <- asNamespace("MGSEMalloc")
  e <- new.env(parent=ns)
  for (nm in .mgsem_core_symbols) {
    fn <- get(nm,envir=ns,inherits=FALSE)
    stopifnot(is.function(fn))
    environment(fn) <- e
    assign(nm,fn,envir=e)
  }
  if (engine=="semPower") {
    e$.sp_num <- .sp_num; e$.sp_plain_moments <- .sp_plain_moments
    group_F <- .sp_group_F; environment(group_F) <- e; e$.sp_group_F <- group_F
    fn <- .mgsem_semPower_ncp; environment(fn) <- e; e$ncp_MGSEM <- fn
  }
  e
}


.mgsem_make_SSpower <- function(root=NULL, h1_tol=1e-7) {
  if(!requireNamespace("semTools",quietly=TRUE)) stop("Install semTools first.")
  e <- .mgsem_make_ncp_engine("lavaan",root)
  baseline <- e$ncp_MGSEM
  state <- new.env(parent=emptyenv())
  state$key <- NULL; state$ref <- NULL; state$calls <- 0L
  e$SSpower_call_count <- function() state$calls

  e$power_eval <- function(model_pop_list,model_ana_list,n,alpha=.05,
                           rel_tol=1e-8,iter_max=2000) {
    e$.validate_alpha(alpha)
    e$.validate_population_specifications(model_pop_list)
    e$.validate_analysis_models(model_ana_list)
    e$.validate_sample_sizes(n,length(model_pop_list))
    if(any(n<2L)) stop("All group sizes must be at least 2.")
    N <- sum(n); warnings <- character()
    failed <- function(status,message) {
      z <- e$.ncp_failure(n,status,message)
      z$engine <- "SSpower"; z$power <- NA_real_
      z$warnings <- paste(unique(warnings),collapse=" | ")
      z
    }
    tryCatch({
      pop <- e$prepare_pop_models(model_pop_list)
      pop <- lapply(pop,function(g) .sp_plain_moments(g$cov,g$mean))
      key <- list(pop=pop,ana=model_ana_list,rel_tol=rel_tol,iter_max=iter_max)
      # nparam is the H0-H1 df difference. Determine it ONCE per case using
      # an independent fit; do not derive the objective from this fit.
      if(!identical(state$key,key)) {
        ref <- baseline(pop,model_ana_list,rep(100L,length(n)),
                        rel_tol=rel_tol,iter_max=iter_max)
        if(ref$status!="ok")
          return(failed("SSpower_preflight_error",ref$message))
        if(!is.finite(ref$F_H1)||abs(ref$F_H1)>h1_tol)
          return(failed("H1_population_misfit","SSpower requires an exactly fitting population H1."))
        state$key <- key; state$ref <- ref
      }
      df <- state$ref$df
      if(!is.finite(df)||df<=0||df!=round(df))
        return(failed("invalid_df","SSpower requires a positive integer nparam."))
      opts <- list(meanstructure=TRUE,sample.cov.rescale=TRUE,
                   likelihood="normal",estimator="ML",se="none",information="expected",
                   test="standard",control=list(rel.tol=rel_tol,iter.max=iter_max))
      covs <- lapply(pop,function(g) g$cov)
      means <- lapply(pop,function(g) g$mean)
      collect <- function(w) {
        warnings <<- c(warnings,conditionMessage(w)); invokeRestart("muffleWarning")
      }
      # SSpower compares H0 against saturation, not against our explicit H1.
      # Check actual H1 at EVERY evaluated integer design (not a fake zero).
      fit1 <- withCallingHandlers(do.call(lavaan::sem,
        c(list(model=model_ana_list[[2]],sample.cov=covs,sample.mean=means,
               sample.nobs=as.integer(n)),opts)),warning=collect)
      if(!isTRUE(lavaan::lavInspect(fit1,"converged")))
        return(failed("nonconvergence_H1","H1 failed to converge."))
      if(!identical(as.numeric(unlist(lavaan::lavInspect(fit1,"nobs"))),as.numeric(n)))
        return(failed("nobs_mismatch","H1 fitted group sizes differ from request."))
      F1 <- unname(lavaan::fitMeasures(fit1,"chisq")/N)
      if(length(F1)!=1L||!is.finite(F1)||abs(F1)>h1_tol)
        return(failed("H1_population_misfit","H1 discrepancy exceeds tolerance."))
      state$calls <- state$calls+1L
      p <- withCallingHandlers(as.numeric(do.call(semTools::SSpower,
        c(list(powerModel=model_ana_list[[1]],n=as.integer(n),nparam=df,
               mu=means,Sigma=covs,fun="sem",alpha=alpha),opts))),warning=collect)
      if(length(p)!=1L||!is.finite(p)||p<0||p>1)
        return(failed("SSpower_invalid_power","Nonfinite or invalid returned power."))
      if(any(grepl("did not converge|not converge|not converged|failed to converge|negative variance|negative variances|not positive definite",warnings,ignore.case=TRUE)))
        return(failed("SSpower_fit_warning",paste(unique(warnings),collapse=" | ")))
      # NA NCP is intentional: never invent NCP or invert saturated power.
      list(status="ok",message="",n=n,N=N,w=n/N,ncp=NA_real_,
           df=df,deltaF=NA_real_,F_H0=NA_real_,F_H1=F1,
           engine="SSpower",power=p,df_from_preflight=TRUE,
           warnings=paste(unique(warnings),collapse=" | "))
    }, error=function(err) failed("SSpower_error",conditionMessage(err)))
  }
  # Prevent calling a ratio search with the wrong backend.
  e$ncp_MGSEM <- function(...) stop("SSpower is power-only; use adaptive or exhaustive, not Ratio-Based Search.")
  e
}


