# Demo 3: joint factor-loading constraints
# Load packages required for the manuscript demonstration and Figure 3.
library(lavaan)
library(dplyr)
library(stringr)
library(ggplot2)
library(patchwork)
library(here)


# Load the sample-allocation planning functions.
source(here("R", "99_run_all.R"))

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


# -- Sweep loading-contrast conditions for Group 2
#    Group 1 stays at .50; Group 2 varies from .60 to .80 by .05 (5 conditions)
results <- list(); idx <- 1
for (condition in 1:5) {
  lambda   <- .60 + (condition - 1) * .05
  vals     <- rep(lambda, 6); names(vals) <- paste0("a", 1:6)
  vals_fmt <- formatC(vals, digits = 3, format = "f")
  modelpop2temp <- replace_a(modelpop, vals, vals_fmt)
  model_pop_list[[2]]$model <- modelpop2temp

  # -- For each total budget B, locate the power-maximizing allocation (n1, n2)
  for (B in seq(400, 1600, 100)) {
    rsttemp <- plan_fixed_budget(
      model_pop_list  = model_pop_list,
      model_ana_list  = model_ana_list,
      unit_costs      = c(1, 1),
      budget          = B,
      alpha           = .05,
      n1_range        = c(10, 2000),
      step_sizes      = c(400, 100, 50, 25, 5, 1),
      show_progress   = FALSE
    )
    best <- as.data.frame(rsttemp$best)
    best$condition <- condition
    results[[idx]] <- best
    idx <- idx + 1
  }
}




# -- Bind and save results for plotting
# Combine and save all loading-contrast and budget conditions.
rst <- bind_rows(results)



# Figure 3
df <- rst
if (!"combo" %in% names(df) && "condition" %in% names(df)) {
  df <- df %>% mutate(combo = condition)
}


# Rename cost_used -> B (total budget) and label the five loading contrasts
df <- df %>%
  rename(B = cost_used) %>%
  mutate(
    combo = factor(
      combo, levels = 1:5,
      labels = c(
        "loadings .50 vs .60",
        "loadings .50 vs .65",
        "loadings .50 vs .70",
        "loadings .50 vs .75",
        "loadings .50 vs .80"
      )
    ),
    ratio = n2 / n1
  )


# Line types and shapes for visual separation across contrasts
lt_vals <- c("solid", "longdash", "dashed", "dotdash", "twodash")
sh_vals <- c(16, 17, 15, 3, 18)


# (Top) Achieved power vs Budget (with 0.80 reference line)
p1 <- ggplot(df, aes(x = B, y = power, linetype = combo, shape = combo)) +
  geom_line(color = "black", linewidth = 0.6) +
  geom_point(color = "black", size = 2, alpha = 0.5) +
  geom_hline(yintercept = 0.80, linetype = "dashed", linewidth = 0.6, color = "black") +
  labs(
    title = "Power vs Budget",
    x = NULL, y = NULL, linetype = "condition", shape = "condition"
  ) +
  scale_y_continuous(limits = c(0.2, 1.00)) +
  scale_x_continuous(limits = c(400, 1600),
                     breaks = seq(400, 1600, 200)) +
  scale_linetype_manual(values = lt_vals) +
  scale_shape_manual(values = sh_vals) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank())


# (Bottom) Optimal sample-size ratio n2/n1 vs Budget
p2 <- ggplot(df, aes(x = B, y = ratio, linetype = combo, shape = combo)) +
  geom_line(color = "black", linewidth = 0.6) +
  geom_point(color = "black", size = 2, alpha = 0.5) +
  labs(
    title = "Optimal allocation ratio (n2 / n1) vs Budget",
    x = "Budget", y = NULL, linetype = "condition", shape = "condition"
  ) +
  scale_y_continuous(limits = c(0.5, 0.9)) +
  scale_x_continuous(limits = c(400, 1600),
                     breaks = seq(400, 1600, 200)) +
  scale_linetype_manual(values = lt_vals) +
  scale_shape_manual(values = sh_vals) +
  theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank())

# Assemble panels and collect legend on the right
(p1 / p2) +
  plot_layout(heights = c(1, 1.2), guides = "collect") &
  theme(legend.position = "right")