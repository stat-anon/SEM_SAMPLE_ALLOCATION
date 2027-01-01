# Demo 3: joint factor-loading constraints (Figure 4)
# The data for Figure 4 are written to Demo3_Figure4_data.csv.
library(stringr)
library(MGSEMalloc)
library(ggplot2)

# Population-model template; the six nonreference loadings are replaced below.
modelpop <- '
f1 =~ 1*x1 + a1*x2 + a2*x3
f2 =~ 1*x4 + a3*x5 + a4*x6
f3 =~ 1*x7 + a5*x8 + a6*x9
x1~~.6*x1; x2~~.6*x2; x3~~.6*x3
x4~~.6*x4; x5~~.6*x5; x6~~.6*x6
x7~~.6*x7; x8~~.6*x8; x9~~.6*x9
x1~0*1; x2~1*1; x3~1*1
x4~0*1; x5~1*1; x6~1*1
x7~0*1; x8~1*1; x9~1*1
f1~~1*f1; f1~0*1
f2~~1*f2; f2~0*1
f3~~1*f3; f3~0*1

# covariances among factors (kept equal across groups)
f1~~.5*f2
f1~~.5*f3
f2~~.5*f3
'


# -- Helper: replace a1..a6 with numeric strings (e.g., "0.500")
replace_a <- function(model, vals, vals_fmt) {
  repl <- setNames(paste0(vals_fmt), names(vals))
  model_new <- str_replace_all(model, repl)
  return(model_new)
}


# -- Group 1 population: loadings = .50 for placeholders
vals <- rep(.5, 6); names(vals) <- paste0("a", 1:6)
vals_fmt   <- formatC(vals, digits = 3, format = "f")
modelpop1  <- replace_a(modelpop, vals, vals_fmt)

# -- Group 2 baseline (not used directly below; we vary it in the loop)
vals <- rep(.6, 6); names(vals) <- paste0("a", 1:6)
vals_fmt   <- formatC(vals, digits = 3, format = "f")
modelpop2  <- replace_a(modelpop, vals, vals_fmt)

# -- Pack population lists (Σ, μ will be built from model text by the engine)
model_pop_list <- list(list(), list())
model_pop_list[[1]]$model <- modelpop1
model_pop_list[[2]]$model <- modelpop2  # will be overwritten per condition below

# -- Analysis models:
#    model1: metric invariance (equal loadings across groups)
#    model2: free loadings across groups (alternative)
model1 <- '
f1 =~ x1 + c(a2,a2)*x2 + c(a3,a3)*x3
f2 =~ x4 + c(a5,a5)*x5 + c(a6,a6)*x6
f3 =~ x7 + c(a8,a8)*x8 + c(a9,a9)*x9
'
model2 <- '
f1 =~ x1 + c(a2,b2)*x2 + c(a3,b3)*x3
f2 =~ x4 + c(a5,b5)*x5 + c(a6,b6)*x6
f3 =~ x7 + c(a8,b8)*x8 + c(a9,b9)*x9
'
model_ana_list <- list(model1, model2)

# Output folder. The batch runner can supply a shared folder.
outdir <- getOption("mgsem.demo.output")
if (is.null(outdir)) {
  run_id <- paste("Demo3", format(Sys.time(), "%Y%m%d_%H%M%S"), Sys.getpid(), sep = "_")
  outdir <- here::here("reproduction", "output", run_id)
}
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
outdir <- normalizePath(outdir, winslash = "/", mustWork = TRUE)

write_results <- function(x, path) {
  old <- options(digits=17)
  on.exit(options(old))
  write.csv(x, path, row.names=FALSE, na="")
}

# Fixed-budget allocations for each loading contrast
# ---------------------------------------------------------------------
# Group 1 stays at .50. Group 2 varies from .60 to .80 by .05.
# The ratio search is reused across budgets within each contrast.
budgets <- seq(400,1600,by=100)
search <- Sys.getenv("MGSEM_DEMO_SEARCH", "ratio")
if (search == "ratio_fast") search <- "ratio"
search <- match.arg(search, c("ratio", "adaptive", "exhaustive"))
alpha <- .05
n1_range <- c(20L, 2000L)
min_n <- c(10L, 10L)
rows <- list()
for(condition in 1:5) {
  lambda <- .60+(condition-1L)*.05
  vals <- rep(lambda,6)
  names(vals) <- paste0("a",1:6)
  model_pop_list[[2]]$model <- replace_a(modelpop,vals,formatC(vals,digits=3,format="f"))
  previous_ratio <- NULL
  for(B in budgets) {
    run_label <- paste0("Demo3_loading", condition, "_budget", B)
    cat(sprintf("\n[%s] %s\n", format(Sys.time(), "%H:%M:%S"), run_label))
    flush.console()
    start <- proc.time()[["elapsed"]]
    plan_args <- list(model_pop_list = model_pop_list, model_ana_list = model_ana_list,
                      budget = B, unit_costs = c(1, 1),
                      engine = "lavaan", search = search,
                      alpha = alpha, n1_range = n1_range, min_n = min_n,
                      show_progress = FALSE)
    # Only pass the optional argument if a previous plan supplied reusable fits.
    if (!is.null(previous_ratio)) plan_args$ratio_fit <- previous_ratio
    fit <- do.call(MGSEMalloc::plan_allocation, plan_args)
    elapsed <- proc.time()[["elapsed"]] - start
    previous_ratio <- fit[["reusable_ratio"]]
    # Save the plan and record its selected, rechecked integer allocation.
    saveRDS(fit, file.path(outdir, paste0(run_label, ".rds")))
    a <- fit$best
    d <- fit$diagnostics
    if (is.null(a) || nrow(a) != 1L ||
        !d$status %in% c("local_solution", "adaptive_frontier", "exhaustive_frontier") ||
        !isTRUE(d$selected_recheck_pass) || !isTRUE(d$failed_fits == 0L) ||
        !isTRUE(a$feasible) || a$fit_status != "ok")
      stop(run_label, ": no verified feasible result; see saved RDS.")
    stopifnot(a$df == 6L, a$n1 > n1_range[1], a$n1 < n1_range[2])
    cont <- fit$continuous
    plan_budget <- fit$settings$budget
    plan_target <- fit$settings$target_power
    result <- data.frame(
      n1 = a$n1, n2 = a$n2, ratio_n2_n1 = a$n2 / a$n1,
      cost = a$cost_used, power = a$power, ncp = a$ncp, df = a$df, F_H1 = a$F_H1,
      budget = if (is.null(plan_budget)) NA_real_ else plan_budget,
      target = if (is.null(plan_target)) NA_real_ else plan_target,
      continuous_n1 = if (is.null(cont)) NA_real_ else cont$n[1],
      continuous_n2 = if (is.null(cont)) NA_real_ else cont$n[2],
      continuous_ratio_n2_n1 = if (is.null(cont)) NA_real_ else cont$n[2] / cont$n[1],
      method_requested = fit$settings$search, method_actual = d$implementation_method,
      status = d$status, evaluations = d$evaluations, failed_fits = d$failed_fits,
      elapsed_seconds = elapsed, ratio_reused = isTRUE(d$fast_ratio_reused),
      fallback_reason = if (is.null(d$fallback_reason)) "" else d$fallback_reason,
      constraint_check = "PASS", stringsAsFactors = FALSE)
    print(result[, c("n1", "n2", "cost", "power", "method_actual", "constraint_check")],
          row.names = FALSE, digits = 10)
    flush.console()
    rows[[length(rows)+1L]] <- data.frame(
      loading_g1=.50,loading_g2=lambda,condition=condition,B=B,result,
      ratio_n1_n2=result$n1/result$n2)
    write_results(do.call(rbind,rows),file.path(outdir,"Demo3_Figure4_data.csv"))
  }
}
df <- do.call(rbind,rows)
stopifnot(nrow(df)==65L,all(df$cost<=df$B),all(df$constraint_check=="PASS"))

# Figure 4: achieved power and allocation ratios
# ---------------------------------------------------------------------
df$combo <- factor(df$condition, levels = 1:5,
                   labels = paste0(".50 vs ", sub("^0", "", sprintf("%.2f", seq(.60, .80, .05)))))
grayscale <- theme_bw(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "grey90", linewidth = .25),
        legend.key.width = grid::unit(11, "mm"))
legend_title <- "Loadings (Group 1 vs Group 2)"
figure_scales <- function(p) {
  p + scale_linetype_manual(values = c("solid", "longdash", "dashed", "dotdash", "twodash"),
                            name = legend_title) +
    scale_shape_manual(values = c(16, 17, 15, 3, 18), name = legend_title) +
    scale_x_continuous(breaks = seq(400, 1600, 200)) + grayscale
}
p_power <- ggplot(df, aes(B, power, linetype = combo, shape = combo)) +
  geom_hline(yintercept = .80, linetype = "dotted", colour = "grey50") +
  geom_line(linewidth = .65) + geom_point(size = 1.8) +
  scale_y_continuous(breaks = seq(0, 1, .2)) +
  coord_cartesian(ylim = c(0, 1.02)) +
  labs(x = NULL, y = "Power")

# Lines show the continuous ratios. Points show the selected integers.
# For direct searches, the lines connect the selected integer ratios.
p_ratio <- ggplot(df, aes(B, ratio_n2_n1, linetype = combo, shape = combo)) +
  geom_hline(yintercept = 1, linetype = "dotted", colour = "grey50") +
  geom_point(size = 1.8, show.legend = FALSE) +
  labs(x = "Budget", y = expression(n[2]/n[1]))
if (all(is.finite(df$continuous_ratio_n2_n1))) {
  p_ratio <- p_ratio + geom_line(aes(y = continuous_ratio_n2_n1), linewidth = .65,
                               show.legend = FALSE)
} else {
  p_ratio <- p_ratio + geom_line(linewidth = .65, show.legend = FALSE)
}
p_power <- figure_scales(p_power) +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
figure4 <- patchwork::wrap_plots(p_power, figure_scales(p_ratio),
                                ncol = 1, guides = "collect") &
  theme(legend.position = "bottom") &
  guides(linetype = guide_legend(nrow = 1, title.position = "top"),
         shape = guide_legend(nrow = 1, title.position = "top"))
if (interactive()) print(figure4)
if (Sys.getenv("MGSEM_SAVE_PLOTS", unset = "0") == "1") {
  ggsave(file.path(outdir, "Figure4_Grayscale.pdf"), plot = figure4,
         width = 8.4, height = 5.4, units = "in", device = "pdf", bg = "white")
  ggsave(file.path(outdir, "Figure4_Grayscale.png"), plot = figure4,
         width = 8.4, height = 5.4, units = "in", dpi = 600, bg = "white")
}
# Record loaded versions if package metadata on disk is unavailable.
session_log <- tryCatch(capture.output(utils::sessionInfo()),
                        warning = identity, error = identity)
if (inherits(session_log, "condition")) {
  versions <- vapply(sort(loadedNamespaces()), function(pkg) {
    paste(pkg, as.character(getNamespaceVersion(pkg)))
  }, character(1L))
  session_log <- c(R.version.string, paste("Platform:", R.version$platform),
                   paste("Full sessionInfo unavailable:", conditionMessage(session_log)),
                   "Loaded namespaces:", versions)
}
writeLines(session_log, file.path(outdir, "Demo3_sessionInfo.txt"), useBytes = TRUE)
writeLines("PASS", file.path(outdir, "Demo3_complete.txt"), useBytes = TRUE)
cat(sprintf("\n[%s] Demo3 completed: %s\n", format(Sys.time(), "%H:%M:%S"), outdir))
flush.console()
