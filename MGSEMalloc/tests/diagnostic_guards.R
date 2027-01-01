# Quick plot-only regression: run from GITHUB root with
# source("MGSEMalloc/tests/diagnostic_guards.R")
# R CMD check also runs the test against the installed package namespace.
stopifnot(requireNamespace("ggplot2", quietly = TRUE),
          requireNamespace("patchwork", quietly = TRUE))

run_diagnostic_guard_tests <- function(plot_allocation, plot_ratio, label) {
  expect_error <- function(expr, text) {
    err <- tryCatch({ force(expr); NULL }, error = identity)
    stopifnot(inherits(err, "error"),
              grepl(text, conditionMessage(err), fixed = TRUE))
  }
  guard <- "two-group designs only (G = 2)"
  frontier <- data.frame(n1 = c(10L, 12L), n2 = c(20L, 18L),
                         power = c(.72, .75), cost_used = c(30, 30))
  ratios <- data.frame(w1 = c(.33, .40), w2 = c(.67, .60),
                       eta = c(.020, .022))
  res2 <- list(all = frontier, profile = frontier, best = frontier[2L, ],
               planning = "fixed_budget",
               settings = list(group_count = 2L,
                               budget = 30, unit_costs = c(1, 1)),
               ratio = list(all = ratios, best = ratios[2L, ],
                            unit_costs = c(1, 1)))
  # Both current and earlier two-group results must produce valid plots.
  earlier_result <- res2
  earlier_result$settings <- NULL
  earlier_result$profile <- NULL
  for (res in list(res2, earlier_result)) {
    stopifnot(inherits(plot_allocation(res), "patchwork"))
    invisible(patchwork::patchworkGrob(plot_allocation(res)))
    invisible(ggplot2::ggplot_build(plot_ratio(res)))
  }
  limits <- c(10, 11)
  y_limits <- list(c(15, 25), c(.65, .80), c(28, 32))
  linear <- plot_allocation(res2, x_n1_lim = limits)
  log_plot <- plot_allocation(
    res2, x_scale = "log10", x_n1_lim = limits, y_n2_lim = y_limits[[1L]],
    y_power_lim = y_limits[[2L]], y_cost_lim = y_limits[[3L]]
  )
  for (i in seq_along(y_limits)) {
    panel <- log_plot[[i]]
    stopifnot(identical(linear[[i]]$coordinates$limits$x, limits),
              identical(panel$coordinates$limits$x, limits),
              identical(panel$coordinates$limits$y, y_limits[[i]]),
              isTRUE(all.equal(ggplot2::layer_data(linear[[i]], 1L)$x,
                               as.numeric(frontier$n1))),
              isTRUE(all.equal(ggplot2::layer_data(panel, 1L)$x,
                               log10(frontier$n1))))
  }
  expect_error(plot_allocation(res2, x_n1_lim = c(12, 10)), "x_n1_lim must")
  expect_error(plot_allocation(res2, x_scale = "log10", x_n1_lim = c(0, 12)),
               "Log10 scaling requires positive")
  # Check public metadata, lower-level integer/reference fields, group vectors,
  # and any higher group number, even if a stale metadata value says G = 2.
  integer3 <- res2
  integer3$settings <- NULL
  integer3$all$n3 <- c(11L, 13L)
  ratio3 <- list(ratio = list(all = data.frame(
    w_used1 = .2, w_used2 = .3, w_used3 = .5, eta = .02)))
  inconsistent <- res2
  inconsistent$all$n10 <- c(5L, 5L)
  for (res in list(list(settings = list(group_count = 3L)), integer3,
                   ratio3, list(continuous = list(n = c(20, 20, 20))),
                   inconsistent, list(settings = list(group_count = 1L)))) {
    expect_error(plot_allocation(res), guard)
    expect_error(plot_ratio(res), guard)
  }
  # Preserve distinct messages when a two-group result lacks the relevant data.
  no_frontier <- res2
  no_frontier$profile <- NULL
  stopifnot(inherits(plot_allocation(no_frontier, profile_type="integer"), "patchwork"))
  no_ratio <- res2
  no_ratio$ratio <- NULL
  expect_error(plot_ratio(no_ratio), "No ratio search results.")
  malformed_ratio <- res2
  malformed_ratio$ratio$all$w1 <- NULL
  expect_error(plot_ratio(malformed_ratio), "must contain w1 and eta")
  cat("PASS: diagnostic guards and two-group plots (", label, ")\n", sep = "")
}

# Algebra-only profile regression and mocked grid evaluation; no SEM fits.
run_ratio_profile_tests <- function(e, label) {
  getfn <- function(name) get(name,envir=e,inherits=FALSE)
  profile <- getfn("ratio_allocation_profile")
  grid <- getfn(".evaluate_ratio_plot_grid")
  plot_allocation <- getfn("plot_allocation_diagnostics")
  plot_ratio <- getfn("plot_ratio_diagnostics")
  ncp_fun <- getfn("ncp_from_power")
  power_fun <- getfn("power_from_ncp")
  costs <- c(3,1)
  eta <- function(w) .001 + .008*w*(1-w)
  n1 <- c(20,80); w <- n1/100
  refs <- data.frame(n1_ref=n1,n2_ref=100-n1,w1=w,w2=1-w,
    deltaF=eta(w)*(costs[1]*w+costs[2]*(1-w)),
    eta=eta(w),df=1,F_H1=0)
  ratio <- list(all=refs,best=refs[1L,,drop=FALSE],
                unit_costs=costs,N_ref=100,domain=c(.2,.8))
  chosen <- data.frame(n1=423L,n2=731L,cost_used=2000,power=.73)
  res <- list(all=chosen,best=chosen,profile=NULL,ratio=ratio,
    settings=list(group_count=2L,unit_costs=costs,
                  alpha=.05,budget=2000,min_n=c(10,10),n1_range=c(20,2000)),
    planning="fixed_budget")
  calls <- numeric()
  evaluator <- function(pop,ana,n,rel_tol,iter_max) {
    stopifnot(sum(n)==100)
    calls <<- c(calls,n[1])
    if(n[1]==65) return(list(status="mock_failure",message="test gap"))
    w <- n[1]/sum(n)
    list(status="ok",message="",df=1,F_H1=0,
         deltaF=eta(w)*sum(costs*(n/sum(n))))
  }
  original <- res
  diagnostic <- grid(ratio,evaluator,NULL,NULL,5L,1e-8,2000,1e-7)
  stopifnot(identical(calls,c(35,50,65)),
    diagnostic$diagnostics$additional_evaluations==3L,
    diagnostic$diagnostics$additional_failed_fits==1L,
    diagnostic$diagnostics$higher_eta_observed,
    identical(diagnostic$diagnostics$used_for_optimization,FALSE),
    NROW(diagnostic$all)==5L,
    identical(res,original))
  res$ratio_plot <- diagnostic
  b <- profile(res)
  good <- b[b$valid,,drop=FALSE]
  stopifnot(nrow(good)==4,
    all(abs(good$n1*3+good$n2-2000)<1e-8),
    all(abs(good$n1/(good$n1+good$n2)-good$w1)<1e-10),
    all(abs(good$ncp-2000*good$eta)<1e-10),
    all(abs(good$power-power_fun(good$ncp,1,.05))<1e-12),
    !b$valid[b$w1==.65],
    attr(b,"same_objective"), length(unique(good$segment))==2L)
  t <- profile(res,target_power=.8)
  good <- t[t$valid,,drop=FALSE]
  stopifnot(all(abs(good$power-.8)<1e-8),
    all(abs(good$cost_used*good$eta-ncp_fun(.8,1,.05))<1e-8),
    all(abs(good$n1*3+good$n2-good$cost_used)<1e-8),
    !attr(t,"same_objective"), attr(t,"mode")=="fixed_power")
  b2 <- profile(res,budget=3000)
  stopifnot(all(abs(b2$n1[b2$valid]-1.5*b$n1[b$valid])<1e-8),
            !attr(b2,"same_objective"))
  # Explicit zero-information target point and recruitment-bound flag.
  zero <- res
  zero$ratio_plot$all$eta[1] <- 0
  stopifnot(!profile(zero,target_power=.8)$valid[1])
  bounded <- res
  bounded$settings$n1_range <- c(500,600)
  q <- profile(bounded)
  stopifnot(any(!q$within_bounds[q$valid]))
  bad <- res; bad$settings$group_count <- 3L
  err <- tryCatch(profile(bad),error=identity)
  stopifnot(inherits(err,"error"),grepl("two-group designs only",conditionMessage(err),fixed=TRUE))
  # Both profiles should render with actual integer marker only at its objective.
  for (obj in list(plot_allocation(res),
                   plot_allocation(res,target_power=.8,profile_type="continuous"),
                   plot_allocation(res,budget=3000,profile_type="continuous"))) {
    stopifnot(inherits(obj,"patchwork"))
    invisible(patchwork::patchworkGrob(obj))
  }
  extreme <- res
  extreme$ratio_plot$all$eta[1L] <- 1e-8
  extreme_profile <- profile(extreme, target_power = .8)
  n1 <- extreme_profile$n1[extreme_profile$valid]
  stopifnot(max(n1) > 1e5)
  zoomed <- plot_allocation(
    extreme, target_power = .8, x_scale = "log10", x_n1_lim = c(100, 2000),
    show_band = TRUE, include_n2_panel = FALSE
  )
  stopifnot(isTRUE(all.equal(max(ggplot2::layer_data(zoomed[[1L]], 1L)$x),
                            log10(max(n1)))))
  invisible(patchwork::patchworkGrob(zoomed))
  invisible(ggplot2::ggplot_build(plot_ratio(res)))
  stopifnot(identical(res$best,chosen),identical(res$ratio,ratio))
  cat("PASS: ratio profiles, grid reuse, fit gaps, bounds, and plots (",label,")\n",sep="")
}

# When called directly from GITHUB, test both revised source copies without
# installing the package. In R CMD check, use the installed package namespace.
if (file.exists("MGSEMalloc/R/05_visualization.R")) {
  paths <- c("R/05_visualization.R", "MGSEMalloc/R/05_visualization.R")
  for (path in paths[file.exists(paths)]) {
    e <- new.env(parent = globalenv())
    source_r <- dirname(path)
    sys.source(file.path(source_r,"00_validation.R"),envir=e,keep.source=FALSE)
    sys.source(file.path(source_r,"01_power_engine.R"),envir=e,keep.source=FALSE)
    sys.source(path, envir = e, keep.source = FALSE)
    run_diagnostic_guard_tests(e$plot_allocation_diagnostics,
                               e$plot_ratio_diagnostics, path)
    run_ratio_profile_tests(e,path)
  }
} else {
  ns <- asNamespace("MGSEMalloc")
  run_diagnostic_guard_tests(
    get("plot_allocation_diagnostics", envir = ns, inherits = FALSE),
    get("plot_ratio_diagnostics", envir = ns, inherits = FALSE),
    "installed package")
  run_ratio_profile_tests(ns,"installed package")
}
