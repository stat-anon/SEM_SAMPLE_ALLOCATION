# Demo 2: structural path coefficients and measurement quality
# Reproduces Table 3 and Figure 3.
library(MGSEMalloc)
library(ggplot2)

# Population models
# ---------------------------------------------------------------------
# Structural path: Group 1 = .40, Group 2 = .60.
# Measurement quality varies across the three conditions.

modelpop1 <- '
f1 =~ 1*x1+1*x2+1*x3
f2 =~ 1*x4+1*x5+1*x6
x1~~.6*x1
x2~~.6*x2
x3~~.6*x3
x4~~.6*x4
x5~~.6*x5
x6~~.6*x6
x1~0*1
x2~1*1
x3~1*1
x4~0*1
x5~1*1
x6~1*1
f1~~1*f1
f1~0*1
f2~.4*f1
f2~~.84*f2'

modelpop2 <- '
f1 =~ 1*x1+1*x2+1*x3
f2 =~ 1*x4+1*x5+1*x6
x1~~.6*x1
x2~~.6*x2
x3~~.6*x3
x4~~.6*x4
x5~~.6*x5
x6~~.6*x6
x1~0*1
x2~1*1
x3~1*1
x4~0*1
x5~1*1
x6~1*1
f1~~1*f1
f1~0*1
f2~.6*f1
f2~~.64*f2'

modelpop3 <- modelpop1

modelpop4 <- '
f1 =~ 1*x1+1*x2+1*x3
f2 =~ 1*x4+1*x5+1*x6
x1~~.3*x1
x2~~.3*x2
x3~~.3*x3
x4~~.3*x4
x5~~.3*x5
x6~~.3*x6
x1~0*1
x2~1*1
x3~1*1
x4~0*1
x5~1*1
x6~1*1
f1~~1*f1
f1~0*1
f2~.6*f1
f2~~.64*f2'

modelpop5 <- '
f1 =~ 1*x1+1*x2+1*x3
f2 =~ 1*x4+1*x5+1*x6
x1~~.3*x1
x2~~.3*x2
x3~~.3*x3
x4~~.3*x4
x5~~.3*x5
x6~~.3*x6
x1~0*1
x2~1*1
x3~1*1
x4~0*1
x5~1*1
x6~1*1
f1~~1*f1
f1~0*1
f2~.4*f1
f2~~.84*f2'

modelpop6 <- '
f1 =~ 1*x1+1*x2+1*x3
f2 =~ 1*x4+1*x5+1*x6
x1~~.3*x1
x2~~.3*x2
x3~~.3*x3
x4~~.3*x4
x5~~.3*x5
x6~~.3*x6
x1~0*1
x2~1*1
x3~1*1
x4~0*1
x5~1*1
x6~1*1
f1~~1*f1
f1~0*1
f2~.6*f1
f2~~.64*f2'

# H0 constrains the structural path across groups; H1 allows it to differ.
model1 <- '
f1 =~ x1 + c(a2,a2)*x2 + c(a3,a3)*x3
f2 =~ x4 + c(a5,a5)*x5 + c(a6,a6)*x6
x1~0*1
x4~0*1
f2~c(b1,b1)*f1
'

model2 <- '
f1 =~ x1 + c(a2,a2)*x2 + c(a3,a3)*x3
f2 =~ x4 + c(a5,a5)*x5 + c(a6,a6)*x6
x1~0*1
x4~0*1
f2~c(b1,b2)*f1
'

ana <- list(model1, model2)

conditions <- list(
  "Equal higher residual variance" = c("modelpop1", "modelpop2"),
  "Group 2 lower residual variance" = c("modelpop3", "modelpop4"),
  "Equal lower residual variance" = c("modelpop5", "modelpop6")
)
models <- mget(paste0("modelpop", 1:6))

# Compute the population moments once for reuse across the profile grid.
moments <- lapply(models, function(model) {
  fit <- lavaan::sem(model, sample.nobs = 10000, meanstructure = TRUE)
  lavaan::lavInspect(fit, "implied")[c("cov", "mean")]
})
populations <- lapply(conditions, function(pair) unname(moments[pair]))

# Output folder. The batch runner can supply a shared folder.
outdir <- getOption("mgsem.demo.output")
if (is.null(outdir)) {
  run_id <- paste("Demo2", format(Sys.time(), "%Y%m%d_%H%M%S"), Sys.getpid(), sep = "_")
  outdir <- here::here("reproduction", "output", run_id)
}
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
outdir <- normalizePath(outdir, winslash = "/", mustWork = TRUE)

write_results <- function(x, path) {
  old <- options(digits=17)
  on.exit(options(old))
  write.csv(x, path, row.names=FALSE, na="")
}

# Table 3: optimal target-power allocations
# ---------------------------------------------------------------------
cost_ratios <- c(1, 2, 3)
target <- .80
search <- Sys.getenv("MGSEM_DEMO_SEARCH", "ratio")
if (search == "ratio_fast") search <- "ratio"
search <- match.arg(search, c("ratio", "adaptive", "exhaustive"))
alpha <- .05
n1_range <- c(20L, 2000L)
min_n <- c(10L, 10L)
rows <- list()
equal_cost_plans <- list()
for(nm in names(conditions)) {
  pop <- populations[[nm]]
  label <- match(nm,names(conditions))
  for(r in cost_ratios) {
    run_label <- paste0("Demo2_condition", label, "_cost", r)
    cat(sprintf("\n[%s] %s\n", format(Sys.time(), "%H:%M:%S"), run_label))
    flush.console()
    start <- proc.time()[["elapsed"]]
    fit <- plan_allocation(pop, ana, target_power = target, unit_costs = c(r, 1),
                           engine = "lavaan", search = search,
                           alpha = alpha, n1_range = n1_range, min_n = min_n,
                           max_n2 = 1000000L, show_progress = FALSE)
    elapsed <- proc.time()[["elapsed"]] - start
    # Save the plan and record its selected, rechecked integer allocation.
    saveRDS(fit, file.path(outdir, paste0(run_label, ".rds")))
    a <- fit$best
    d <- fit$diagnostics
    if (is.null(a) || nrow(a) != 1L ||
        !d$status %in% c("local_solution", "adaptive_frontier", "exhaustive_frontier") ||
        !isTRUE(d$selected_recheck_pass) || !isTRUE(d$failed_fits == 0L) ||
        !isTRUE(a$feasible) || a$fit_status != "ok")
      stop(run_label, ": no verified feasible result; see saved RDS.")
    stopifnot(a$df == 1L, a$n1 > n1_range[1], a$n1 < n1_range[2])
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
    if (r == 1) equal_cost_plans[[nm]] <- fit
    rows[[length(rows)+1L]] <- data.frame(
      measurement=nm,cost_ratio=paste0(r,":1"),result,
      total_n=result$n1+result$n2,allocation_ratio_n1_n2=result$n1/result$n2)
    write_results(do.call(rbind,rows),file.path(outdir,"Demo2_Table3.csv"))
  }
}
tab <- do.call(rbind,rows)
stopifnot(nrow(tab)==9L,all(tab$power>=target))
print(tab[,c("measurement","cost_ratio","n1","n2","cost","power","total_n")],
      row.names=FALSE,digits=9)

# Figure 3: target-power frontier and corresponding cost curves
# ---------------------------------------------------------------------
# The curves use a regular grid, separate from the points evaluated in search.
df_test <- 1L
N_ref <- 100000L
w1_grid <- seq(.05, .95, by = .01)
profiles <- list()
for(nm in names(conditions)) {
  pop <- populations[[nm]]
  label <- match(nm,names(conditions))
  ref <- lapply(seq_along(w1_grid), function(i) {
    if (i == 1L || i %% 10L == 0L || i == length(w1_grid)) {
      cat(sprintf("\n[%s] Demo2 condition %d profile %d/%d\n",
                  format(Sys.time(), "%H:%M:%S"), label, i, length(w1_grid)))
      flush.console()
    }
    n1_ref <- round(N_ref * w1_grid[i])
    n_ref <- c(n1_ref, N_ref - n1_ref)
    fit <- allocation_power(pop, ana, n_ref, alpha = alpha,
                            engine = "lavaan")
    if (fit$status != "ok" || fit$df != df_test || !is.finite(fit$ncp) || fit$ncp <= 0)
      stop(sprintf("Demo2: invalid profile fit at w1 = %.2f (%s).",
                   w1_grid[i], fit$status))
    data.frame(w1 = n_ref[1] / N_ref, w2 = n_ref[2] / N_ref,
               n1_ref = n_ref[1], n2_ref = n_ref[2],
               deltaF = fit$ncp / N_ref, df = fit$df, F_H1 = fit$F_H1)
  })
  front <- do.call(rbind, ref)
  # The independent grid supplies the plotting references. With equal unit
  # costs, noncentrality per unit cost equals discrepancy per participant.
  profile_plan <- equal_cost_plans[[nm]]
  profile_plan$ratio_plot <- list(all = transform(front, eta = deltaF))
  curve <- MGSEMalloc::ratio_allocation_profile(profile_plan, target_power = target)
  stopifnot(all(curve$valid), identical(curve$w1, front$w1))
  front$n1 <- curve$n1
  front$n2 <- curve$n2
  front$cost <- curve$cost_used
  front$power <- curve$power
  front$measurement <- nm
  front$cost_31 <- 3*front$n1+front$n2
  front$cost_21 <- 2*front$n1+front$n2
  profiles[[length(profiles)+1L]] <- front
  write_results(do.call(rbind,profiles),file.path(outdir,"Demo2_Figure3_profile.csv"))
}
frontier <- do.call(rbind,profiles)
# Retain the three panels. Lines are continuous reference approximations;
# points come from actual integer solutions, not from the display grid.
lev <- names(conditions)
frontier$measurement <- factor(frontier$measurement,levels=lev)
tab$measurement <- factor(tab$measurement,levels=lev)
window <- range(c(270,800,tab$n1))
frontier <- frontier[frontier$n1>=window[1]&frontier$n1<=window[2],]
short <- c("Both .60", "Group 1 .60, Group 2 .30", "Both .30")
grayscale <- theme_bw(base_size = 11) +
  theme(panel.grid.minor = element_blank(),
        panel.grid.major = element_line(colour = "grey90", linewidth = .25),
        legend.key.width = grid::unit(12, "mm"),
        plot.title = element_text(face = "plain", size = 11))
scales <- function(p) {
  p + scale_linetype_manual(values = c("solid", "longdash", "dotted"),
                            labels = short, name = "Indicator residual variance") +
    scale_shape_manual(values = c(16, 17, 15), guide = "none") + grayscale
}
# The display focuses on the allocations near the selected integer designs.
# The complete reference profiles are retained in the CSV output.
p_frontier <- ggplot(frontier, aes(n1, n2, linetype = measurement)) +
  geom_line(linewidth = .65) +
  geom_point(data = tab[tab$cost_ratio != "1:1", ],
             aes(n1, n2, shape = measurement), size = 2, inherit.aes = FALSE) +
  coord_cartesian(xlim = window, ylim = c(0, 1800)) +
  labs(x = expression(n[1]), y = expression(n[2]), title = "Target-power frontier")
p_cost <- function(r, variable, title, limits) {
  ggplot(frontier, aes(n1, .data[[variable]], linetype = measurement)) +
    geom_line(linewidth = .65, show.legend = FALSE) +
    geom_point(data = tab[tab$cost_ratio == paste0(r, ":1"), ],
               aes(n1, cost, shape = measurement), inherit.aes = FALSE, size = 2.4) +
    coord_cartesian(xlim = window, ylim = limits) +
    labs(x = expression(n[1]), y = "Cost", title = title)
}
p_cost_31 <- p_cost(3, "cost_31", "Costs 3:1", c(1200, 2850))
p_cost_21 <- p_cost(2, "cost_21", "Costs 2:1", c(950, 2500))
figure3 <- patchwork::wrap_plots(scales(p_frontier), scales(p_cost_31), scales(p_cost_21),
                                ncol = 3, guides = "collect") &
  theme(legend.position = "bottom") &
  guides(linetype = guide_legend(nrow = 1, title.position = "top"))
if (interactive()) print(figure3)
if (Sys.getenv("MGSEM_SAVE_PLOTS", unset = "0") == "1") {
  ggsave(file.path(outdir,"Figure3_Grayscale.pdf"),plot=figure3,
         width=8.4,height=4.3,units="in",device="pdf",bg="white")
  ggsave(file.path(outdir,"Figure3_Grayscale.png"),plot=figure3,
         width=8.4,height=4.3,units="in",dpi=600,bg="white")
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
writeLines(session_log, file.path(outdir, "Demo2_sessionInfo.txt"), useBytes = TRUE)
writeLines("PASS", file.path(outdir, "Demo2_complete.txt"), useBytes = TRUE)
cat(sprintf("\n[%s] Demo2 completed: %s\n", format(Sys.time(), "%H:%M:%S"), outdir))
flush.console()
