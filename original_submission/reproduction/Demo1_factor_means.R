
# Demo 1: latent factor means 
# Load packages required for the manuscript demonstration and Figure 1.
library(lavaan)
library(ggplot2)
library(patchwork)

library(here)
# Load the sample-allocation planning functions.
source(here("R", "99_run_all.R"))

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
fixed_budget <- plan_fixed_budget(pop, ana, budget=2000, unit_costs=c(3,1),
                                  n1_range=c(200,650), step_sizes=c(50,20,3,1))
target_power <- plan_target_power(pop, ana, target_power=.80, unit_costs=c(3,1),
                                  n1_range=c(400,800), step_sizes=c(100,30,10,3,1))
fixed_budget$best
target_power$best

# Figure 1 diagnostics for the 3:1 condition.
p1 <- plot_allocation_diagnostics(fixed_budget, mode="fixed_budget", budget=2000,
                                  include_n2_panel=TRUE)
p2 <- plot_allocation_diagnostics(target_power, mode="fixed_power", target_power=.80,
                                  include_n2_panel=TRUE)
p1 | p2






# Cost-ratio sensitivity used in Table 2.
# ============================================================
# Cost sensitivity with equal-allocation benchmarks
#
# Fixed-budget planning:
#   Compare optimal allocation with equal allocation under
#   the same total budget -> power gain.
#
# Target-power planning:
#   Compare optimal allocation with equal allocation at the
#   same target power -> cost saving.
# ============================================================

cost_ratios <- c(1, 2, 3, 5, 10)
budget <- 2000
target_power_value <- .80


# ------------------------------------------------------------
# Helper: equal allocation under a fixed budget
#
# Find the largest integer n such that
#   (c1 + c2) * n <= budget
# and evaluate power at n1 = n2 = n.
# ------------------------------------------------------------

equal_fixed_budget <- function(costs, budget) {

  n_equal <- floor(budget / sum(costs))

  pw <- power_MGSEM(
    model_pop_list = pop,
    model_ana_list = ana,
    n = c(n_equal, n_equal)
  )

  data.frame(
    equal_n1 = n_equal,
    equal_n2 = n_equal,
    equal_power = pw,
    equal_cost = sum(costs) * n_equal
  )
}


# ------------------------------------------------------------
# Helper: equal allocation under target-power planning
#
# Find the smallest integer n such that
#   Power(n, n) >= target_power_value.
# ------------------------------------------------------------

equal_target_power <- function(costs,
                               target_power = .80,
                               lower = 20,
                               upper = 5000) {

  # First find an upper bound that attains target power.
  hi <- lower

  repeat {

    pw_hi <- power_MGSEM(
      model_pop_list = pop,
      model_ana_list = ana,
      n = c(hi, hi)
    )

    if (pw_hi >= target_power) break

    hi <- hi * 2

    if (hi > upper) {
      stop("Target power was not reached within the search bound.")
    }
  }

  lo <- lower

  # Integer bisection for the smallest equal group size
  # attaining the target power.
  while (lo < hi) {

    mid <- floor((lo + hi) / 2)

    pw_mid <- power_MGSEM(
      model_pop_list = pop,
      model_ana_list = ana,
      n = c(mid, mid)
    )

    if (pw_mid >= target_power) {
      hi <- mid
    } else {
      lo <- mid + 1
    }
  }

  n_equal <- lo

  pw_equal <- power_MGSEM(
    model_pop_list = pop,
    model_ana_list = ana,
    n = c(n_equal, n_equal)
  )

  data.frame(
    equal_n1 = n_equal,
    equal_n2 = n_equal,
    equal_power = pw_equal,
    equal_cost = sum(costs) * n_equal
  )
}


# ------------------------------------------------------------
# Run all cost conditions
# ------------------------------------------------------------

table2 <- do.call(
  rbind,
  lapply(cost_ratios, function(r) {

    costs <- c(r, 1)


    # ========================================================
    # 1. Fixed-budget planning
    # ========================================================

    fb <- plan_fixed_budget(
      pop, ana,
      budget = budget,
      unit_costs = costs,
      n1_range = c(20, 2000),
      show_progress = FALSE
    )

    fb_equal <- equal_fixed_budget(
      costs = costs,
      budget = budget
    )

    fb_row <- data.frame(
      cost_ratio = paste0(r, ":1"),
      planning = "Fixed budget",

      optimal_n1 = fb$best$n1,
      optimal_n2 = fb$best$n2,
      optimal_ratio = fb$best$n2 / fb$best$n1,
      optimal_power = fb$best$power,
      optimal_cost = fb$best$cost,

      equal_n1 = fb_equal$equal_n1,
      equal_n2 = fb_equal$equal_n2,
      equal_power = fb_equal$equal_power,
      equal_cost = fb_equal$equal_cost,

      # Absolute and relative gain in power
      power_gain = fb$best$power - fb_equal$equal_power,
      power_gain_pct =
        100 * (fb$best$power - fb_equal$equal_power) /
        fb_equal$equal_power,

      cost_saving = NA_real_,
      cost_saving_pct = NA_real_
    )


    # ========================================================
    # 2. Target-power planning
    # ========================================================

    tp <- plan_target_power(
      pop, ana,
      target_power = target_power_value,
      unit_costs = costs,
      n1_range = c(20, 2000),
      show_progress = FALSE
    )

    tp_equal <- equal_target_power(
      costs = costs,
      target_power = target_power_value
    )

    tp_row <- data.frame(
      cost_ratio = paste0(r, ":1"),
      planning = "Target power",

      optimal_n1 = tp$best$n1,
      optimal_n2 = tp$best$n2,
      optimal_ratio = tp$best$n2 / tp$best$n1,
      optimal_power = tp$best$power,
      optimal_cost = tp$best$cost,

      equal_n1 = tp_equal$equal_n1,
      equal_n2 = tp_equal$equal_n2,
      equal_power = tp_equal$equal_power,
      equal_cost = tp_equal$equal_cost,

      power_gain = NA_real_,
      power_gain_pct = NA_real_,

      # Absolute and percentage reduction in sampling cost
      cost_saving =
        tp_equal$equal_cost - tp$best$cost,

      cost_saving_pct =
        100 * (tp_equal$equal_cost - tp$best$cost) /
        tp_equal$equal_cost
    )

    rbind(fb_row, tp_row)
  })
)


# Display complete results
print(table2)