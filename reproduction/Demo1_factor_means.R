# Demo 1: latent factor means
# Run from the project root to reproduce Table 2 and Figures 1-2.
library(MGSEMalloc)

# Define the two population models; Group 2 differs only in the latent mean.
modelpop1 <- '
f1 =~ 1*x1+1*x2+1*x3+1*x4+1*x5
x1~~.6*x1; x2~~.6*x2; x3~~.6*x3; x4~~.6*x4; x5~~.6*x5
x1~0*1; x2~1*1; x3~1*1; x4~1*1; x5~1*1
f1~~1*f1; f1~0*1'
modelpop2 <- sub("f1~0\\*1", "f1~0.2*1", modelpop1)

# H0 constrains the latent mean across groups; H1 frees the group means.
H0 <- '
f1 =~ x1 + c(a2,a2)*x2 + c(a3,a3)*x3 + c(a4,a4)*x4 + c(a5,a5)*x5
x1~0*1
f1~c(m1,m1)*1'
H1 <- sub("c\\(m1,m1\\)", "c(m1,m2)", H0)

# Assemble population and analysis models for the planning functions.
pop <- list(list(model=modelpop1), list(model=modelpop2))
ana <- list(H0, H1)

# Main manuscript condition: Group 1 costs three times Group 2.
B <- 2000
target <- .80
alpha <- .05
unit_costs <- c(3, 1)
min_n <- c(10L, 10L)
budget_bounds <- c(200L, 650L)
target_bounds <- c(400L, 800L)
budget_steps <- c(50L, 20L, 3L, 1L)
target_steps <- c(100L, 30L, 10L, 3L, 1L)

fixed_budget_fit <- plan_allocation(
  pop, ana, unit_costs = unit_costs, engine = "lavaan", search = "adaptive", budget = B,
  n1_range = budget_bounds, min_n = min_n, step_sizes = budget_steps,
  alpha = alpha, show_progress = TRUE
)
target_power_fit <- plan_allocation(
  pop, ana, unit_costs = unit_costs, engine = "lavaan", search = "adaptive", target_power = target,
  n1_range = target_bounds, min_n = min_n, step_sizes = target_steps,
  alpha = alpha, show_progress = TRUE
)
print(fixed_budget_fit$best, row.names = FALSE)
print(target_power_fit$best, row.names = FALSE)

# Output folder
outdir <- getOption("mgsem.demo.output")
if (is.null(outdir)) {
  run_id <- paste("Demo1", format(Sys.time(), "%Y%m%d_%H%M%S"), Sys.getpid(), sep = "_")
  outdir <- here::here("reproduction", "output", run_id)
}
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
outdir <- normalizePath(outdir, winslash = "/", mustWork = TRUE)
save_plots <- Sys.getenv("MGSEM_SAVE_PLOTS", unset = "0") == "1"

# Table 2: cost sensitivity with equal-allocation benchmarks
# ---------------------------------------------------------------------
# Evaluate equal allocation using the same power calculation as the searches.
equal_power <- function(n) {
  fit <- allocation_power(pop, ana, c(n, n), alpha = alpha,
                          engine = "lavaan")
  stopifnot(fit$status == "ok", fit$df == 1L, is.finite(fit$power))
  fit$power
}

equal_budget <- function(costs, budget) {
  n <- floor(budget / sum(costs))
  list(n = n, power = equal_power(n), cost = sum(costs) * n)
}

equal_target_n <- function(target, lower = 20L, upper = 5000L) {
  lo <- lower
  hi <- lower
  while (equal_power(hi) < target) {
    if (hi == upper) stop("Equal allocation cannot meet the target within the search bound.")
    hi <- min(2L * hi, upper)
  }
  while (lo < hi) {
    mid <- floor((lo + hi) / 2)
    if (equal_power(mid) >= target) hi <- mid else lo <- mid + 1L
  }
  lo
}

cost_ratios <- c(1, 2, 3, 5, 10)
n_equal <- equal_target_n(target)
p_equal <- equal_power(n_equal)
rows <- list()
for (r in cost_ratios) {
  costs <- c(r,1)
  # Hold the power calculation fixed across both planning problems.
  fb <- plan_allocation(pop, ana, budget = B, unit_costs = costs,
                        engine = "lavaan", search = "adaptive",
                        show_progress = FALSE)
  tp <- plan_allocation(pop, ana, target_power = target, unit_costs = costs,
                        engine = "lavaan", search = "adaptive",
                        show_progress = FALSE)
  stopifnot(nrow(fb$best) == 1L, nrow(tp$best) == 1L,
            isTRUE(fb$diagnostics$selected_recheck_pass),
            isTRUE(tp$diagnostics$selected_recheck_pass))
  b <- fb$best
  t <- tp$best
  be <- equal_budget(costs, B)
  te <- list(n = n_equal, power = p_equal, cost = sum(costs) * n_equal)
  stopifnot(b$df == 1L, t$df == 1L, b$cost_used <= B, t$power >= target,
            be$cost <= B, te$power >= target,
            b$power + 1e-8 >= be$power, t$cost_used <= te$cost)

  selected <- rbind(b, t)
  rows[[length(rows) + 1L]] <- data.frame(
    cost_ratio = paste0(r, ":1"),
    planning = c("Fixed budget", "Target power"),
    n1 = selected$n1, n2 = selected$n2, ratio_n2_n1 = selected$n2 / selected$n1,
    cost = selected$cost_used, power = selected$power, ncp = selected$ncp,
    df = selected$df, F_H1 = selected$F_H1,
    method_actual = c(fb$diagnostics$method, tp$diagnostics$method),
    constraint_check = "PASS",
    equal_n1 = c(be$n, te$n), equal_n2 = c(be$n, te$n),
    equal_cost = c(be$cost, te$cost), equal_power = c(be$power, te$power),
    power_gain = c(b$power - be$power, NA_real_),
    power_gain_pct = c(100 * (b$power - be$power) / be$power, NA_real_),
    cost_saving = c(NA_real_, te$cost - t$cost_used),
    cost_saving_pct = c(NA_real_, 100 * (te$cost - t$cost_used) / te$cost)
  )
  write.csv(do.call(rbind, rows), file.path(outdir, "Demo1_Table2.csv"),
            row.names = FALSE, na = "")
}
tab <- do.call(rbind,rows)
stopifnot(nrow(tab)==10L,all(tab$constraint_check=="PASS"))
print(tab[,c("cost_ratio","planning","n1","n2","cost","power","equal_power",
             "power_gain_pct","cost_saving_pct")],row.names=FALSE,digits=9)

# Compare the three fixed-budget searches
# ---------------------------------------------------------------------
# Reuse the fixed-budget adaptive search above.
ratio_fit <- plan_allocation(
  pop, ana, unit_costs = unit_costs, engine = "lavaan", search = "ratio", budget = B,
  n1_range = budget_bounds, min_n = min_n,
  alpha = alpha, N_ref = 100000L, show_progress = TRUE
)
exhaustive_fit <- plan_allocation(
  pop, ana, unit_costs = unit_costs, engine = "lavaan", search = "exhaustive", budget = B,
  n1_range = budget_bounds, min_n = min_n, step_sizes = budget_steps,
  alpha = alpha, show_progress = TRUE
)
# Record the allocations evaluated for Figures 1 and 2.
# ---------------------------------------------------------------------
record_demo1_search <- function(result, bounds, costs, min_n, alpha,
                                budget = NULL, target = NULL) {
  info <- result$diagnostics
  # Use the implementation label for the original trace and CSV identifiers.
  method <- if (is.null(info$implementation_method)) info$method else
    info$implementation_method
  planning <- if (is.null(target)) "Fixed budget" else "Target power"
  best <- result$best
  evaluations <- result$all
  is_ratio <- method == "ratio_fast"
  expected <- switch(method, ratio_fast = "local_solution",
                     adaptive = "adaptive_frontier", exhaustive = "exhaustive_frontier")
  if (!identical(info$status, expected) || !isTRUE(info$failed_fits == 0L) ||
      nrow(best) != 1L || !isTRUE(best$feasible) || best$fit_status != "ok" ||
      identical(info$selected_recheck_pass, FALSE)) {
    stop("Demo1 ", planning, " / ", method, " did not complete as specified. ",
         "Actual method: ", method, "; status: ", info$status, call. = FALSE)
  }
  points <- if (is_ratio) result$local$all else result$profile
  references <- if (is_ratio) result$ratio$all else NULL
  stopifnot(nrow(points) > 0L,
            nrow(evaluations) + NROW(references) == info$evaluations,
            all(evaluations$fit_status == "ok"),
            all(points$fit_status == "ok" & points$feasible),
            !anyDuplicated(points$n1),
            all(evaluations$n1 >= bounds[1] & evaluations$n1 <= bounds[2]),
            all(evaluations$n1 >= min_n[1] & evaluations$n2 >= min_n[2]),
            all(evaluations$cost_used == costs[1]*evaluations$n1 + costs[2]*evaluations$n2),
            any(points$n1 == best$n1 & points$n2 == best$n2))
  if (is_ratio) {
    stopifnot(NROW(references) == info$ratio_evaluations,
              nrow(evaluations) == info$integer_evaluations)
  }
  if (is.null(target)) {
    stopifnot(all(evaluations$cost_used <= budget),
              all(points$n2 == floor((budget - costs[1]*points$n1)/costs[2])))
    if (method == "exhaustive") {
      stopifnot(identical(as.integer(sort(points$n1)), seq.int(bounds[1], bounds[2])))
    }
  } else {
    # Confirm the adjacent integer below each plotted target-power solution.
    above_minimum <- points$n2 > min_n[2]
    previous <- points[above_minimum, c("n1", "n2"), drop = FALSE]
    previous$n2 <- previous$n2 - 1L
    tested <- merge(previous, evaluations, by = c("n1", "n2"))
    stopifnot(all(points$power >= target),
              setequal(points$n1, evaluations$n1),
              nrow(tested) == nrow(previous), all(tested$power < target))
  }

  summary <- data.frame(
    planning = planning, method = method, actual_method = method,
    status = info$status, n1_min = bounds[1], n1_max = bounds[2],
    min_group1 = min_n[1], min_group2 = min_n[2],
    unit_cost_group1 = costs[1], unit_cost_group2 = costs[2], alpha = alpha,
    budget = if (is.null(budget)) NA_real_ else budget,
    target = if (is.null(target)) NA_real_ else target,
    n1 = best$n1, n2 = best$n2, cost = best$cost_used, power = best$power,
    reference_evaluations = NROW(references), integer_evaluations = nrow(evaluations),
    total_evaluations = info$evaluations, plotted_points = nrow(points)
  )
  label_rows <- function(x) data.frame(planning = planning, method = method, x)
  list(summary = summary, points = label_rows(points),
       evaluations = label_rows(evaluations), references = references)
}

fixed_budget <- record_demo1_search(fixed_budget_fit, budget_bounds, unit_costs,
                                    min_n, alpha, budget = B)
target_power <- record_demo1_search(target_power_fit, target_bounds, unit_costs,
                                    min_n, alpha, target = target)

profile <- rbind(fixed_budget$points, target_power$points)
profile$cost <- profile$cost_used
write.csv(profile, file.path(outdir, "Demo1_Figure1_profile.csv"), row.names = FALSE, na = "")

budget_ratio <- record_demo1_search(ratio_fit, budget_bounds, unit_costs,
                                    min_n, alpha, budget = B)
budget_exhaustive <- record_demo1_search(exhaustive_fit, budget_bounds, unit_costs,
                                         min_n, alpha, budget = B)
runs <- list(budget_ratio, fixed_budget, budget_exhaustive, target_power)
collect <- function(field) do.call(rbind, lapply(runs, "[[", field))
summary <- collect("summary")
is_budget <- summary$planning == "Fixed budget"
exhaustive <- budget_exhaustive$summary
summary$same_as_exhaustive <- NA
summary$same_as_exhaustive[is_budget] <-
  summary$n1[is_budget] == exhaustive$n1 & summary$n2[is_budget] == exhaustive$n2
summary$evaluations_relative_to_exhaustive <- NA_real_
summary$evaluations_relative_to_exhaustive[is_budget] <-
  summary$total_evaluations[is_budget] / exhaustive$total_evaluations

table2_case <- tab[tab$cost_ratio == "3:1", ]
table2_case <- table2_case[match(summary$planning, table2_case$planning), ]
summary$same_as_table2 <- summary$n1 == table2_case$n1 & summary$n2 == table2_case$n2
write.csv(summary, file.path(outdir, "Demo1_Search_Summary.csv"), row.names = FALSE, na = "")
write.csv(collect("points"), file.path(outdir, "Demo1_Search_Points.csv"), row.names = FALSE, na = "")
write.csv(collect("evaluations"), file.path(outdir, "Demo1_Search_Evaluations.csv"), row.names = FALSE, na = "")
write.csv(budget_ratio$references, file.path(outdir, "Demo1_Search_Ratio_Reference.csv"), row.names = FALSE, na = "")

selected <- summary[summary$method == "adaptive", ]
write.csv(data.frame(cost_ratio = "3:1", selected),
          file.path(outdir, "Demo1_Figure1_integer.csv"), row.names = FALSE, na = "")

# Draw the two grayscale figures from the recorded allocations.
# ---------------------------------------------------------------------
.example1_plot_theme <- function() {
  ggplot2::theme_bw(base_size = 12) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "grey90", linewidth = .25),
      axis.text = ggplot2::element_text(size = 11),
      plot.title = ggplot2::element_text(face = "plain", size = 12),
      plot.subtitle = ggplot2::element_text(size = 9, colour = "grey25")
    )
}

make_example1_comparison <- function(trace, selections, reference) {
  budget_results <- selections[selections$planning == "Fixed budget", ]
  budget_trace <- trace[trace$planning == "Fixed budget", ]
  fixed_design <- budget_results[budget_results$method == "adaptive", ]
  budget_window <- c(fixed_design$n1_min, fixed_design$n1_max)
  methods <- c("ratio_fast", "adaptive", "exhaustive")
  comparison <- setNames(lapply(methods, function(method) {
    budget_trace[budget_trace$method == method, ]
  }), c("Ratio-based", "Adaptive", "Exhaustive"))
  stopifnot(nrow(budget_results) == length(methods), setequal(budget_results$method, methods),
            all(vapply(comparison, nrow, integer(1)) ==
                budget_results$plotted_points[match(methods, budget_results$method)]))

  theme_print <- .example1_plot_theme()
  # Keep the integer allocations on shared axes. The inset uses the
  # reference proportions and the objective evaluated by the ratio search.
  ratio_row <- budget_results[budget_results$method == "ratio_fast", ]
  stopifnot(nrow(reference) > 0L, nrow(reference) == ratio_row$reference_evaluations,
            all(is.finite(reference$w1) & reference$w1 > 0 & reference$w1 < 1),
            all(is.finite(reference$eta)), !anyDuplicated(reference$w1))
  reference <- reference[order(reference$w1), ]
  best_reference <- reference[which.max(reference$eta), ]
  integer_counts <- vapply(comparison, nrow, integer(1))
  panel_labels <- sprintf("%s (%d integer evaluations)", names(comparison), integer_counts)
  panel_labels[1] <- sprintf("Ratio-based (%d reference + %d integer evaluations)",
                             nrow(reference), integer_counts[1])
  budget_trace$panel <- factor(budget_trace$method, levels = methods,
                               labels = panel_labels)
  budget_results$panel <- factor(budget_results$method, levels = methods,
                                 labels = panel_labels)
  exhaustive_n1 <- budget_results$n1[budget_results$method == "exhaustive"]
  figure2 <- ggplot2::ggplot(budget_trace, ggplot2::aes(n1, power)) +
    ggplot2::geom_vline(xintercept = exhaustive_n1, colour = "grey45",
                       linewidth = .42, linetype = "dashed") +
    ggplot2::geom_point(ggplot2::aes(size = method), colour = "grey35") +
    ggplot2::scale_size_manual(values = c(ratio_fast = 1.35, adaptive = 1.35,
                                         exhaustive = .62), guide = "none") +
    ggplot2::geom_point(data = budget_results, shape = 21, size = 2.8, stroke = .4,
                        fill = "black", colour = "white") +
    ggplot2::facet_wrap(ggplot2::vars(panel), ncol = 1) +
    ggplot2::scale_x_continuous(breaks = c(200, 300, 400, 500, 600, 650)) +
    ggplot2::scale_y_continuous(breaks = c(.20, .40, .60, .80)) +
    ggplot2::coord_cartesian(xlim = budget_window, ylim = c(.15, .82)) +
    ggplot2::labs(x = expression(n[1]), y = "Power") +
    theme_print +
    ggplot2::theme(strip.background = ggplot2::element_blank(),
                   strip.text = ggplot2::element_text(hjust = 0, size = 11))

  ratio_inset <- ggplot2::ggplot(reference, ggplot2::aes(w1, eta)) +
    ggplot2::geom_point(shape = 21, fill = "white", size = 1.5, stroke = .35) +
    ggplot2::geom_point(data = best_reference, size = 1.8, colour = "black") +
    ggplot2::scale_x_continuous(breaks = c(0, .5, 1), limits = c(0, 1)) +
    ggplot2::scale_y_continuous(n.breaks = 4) +
    ggplot2::labs(title = "Proportion search", x = expression(w[1]),
                  y = expression(eta(w[1]))) +
    ggplot2::theme_bw(base_size = 9) +
    ggplot2::theme(
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "grey90", linewidth = .2),
      plot.background = ggplot2::element_rect(fill = "white", colour = "grey65",
                                               linewidth = .3),
      axis.text = ggplot2::element_text(size = 8),
      plot.title = ggplot2::element_text(size = 9),
      plot.margin = ggplot2::margin(2, 4, 2, 4)
    )
  figure2 <- figure2 + patchwork::inset_element(
    ratio_inset, left = .64, bottom = .745, right = .97, top = .94,
    align_to = "full"
  )

  figure2
}

# Figure 1: use the evaluated integer frontier for each planning problem.

p1 <- MGSEMalloc::plot_allocation_diagnostics(
  fixed_budget_fit, mode = "fixed_budget", budget = B,
  x_n1_lim = budget_bounds, y_power_lim = c(.15, .85), y_cost_lim = c(1930, 2940),
  title = sprintf("Fixed budget (%s)", format(B, big.mark = ","))
)
p2 <- MGSEMalloc::plot_allocation_diagnostics(
  target_power_fit, mode = "fixed_power", target_power = target,
  x_n1_lim = target_bounds, y_power_lim = c(.15, .85), y_cost_lim = c(1930, 2940),
  title = sprintf("Target power (%s)", sub("^0", "", sprintf("%.2f", target)))
)
figure1 <- (p1 | p2) & .example1_plot_theme()
if (interactive()) print(figure1)
if (save_plots) {
  for (ext in c("pdf", "png")) {
    ggplot2::ggsave(file.path(outdir, paste0("Figure1_Grayscale.", ext)),
                   figure1, width = 7.3, height = 7.5, units = "in",
                   dpi = 600, bg = "white")
  }
}

# Figure 2: comparison of fixed-budget searches.
figure2 <- make_example1_comparison(collect("points"), summary, budget_ratio$references)
if (interactive()) print(figure2)
if (save_plots) {
  for (ext in c("pdf", "png")) {
    ggplot2::ggsave(file.path(outdir, paste0("Figure2_Search_Comparison_Grayscale.", ext)),
                   figure2, width = 5.6, height = 5.8, units = "in",
                   dpi = 600, bg = "white")
  }
}

print(summary[, c("planning", "method", "n1", "n2", "cost", "power",
                  "reference_evaluations", "integer_evaluations", "total_evaluations",
                  "plotted_points", "same_as_exhaustive", "same_as_table2")],
      row.names = FALSE, digits = 9)
if (all(summary$same_as_exhaustive[is_budget])) {
  cat("PASS: The three fixed-budget methods selected the same integer allocation.\n")
} else {
  cat("REVIEW: The fixed-budget selections differ. Inspect Demo1_Search_Summary.csv.\n")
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
writeLines(session_log, file.path(outdir, "Demo1_sessionInfo.txt"), useBytes = TRUE)
writeLines("PASS", file.path(outdir, "Demo1_complete.txt"))
cat("\nOutput folder:", outdir, "\n")
