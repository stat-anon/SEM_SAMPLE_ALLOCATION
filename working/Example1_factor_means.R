# Example 1: latent factor means
# Run after installing MGSEMalloc.
library(MGSEMalloc)
library(patchwork)

# Group 1 population model
model_pop1 <- '
  # Measurement model
  f1 =~ 1*x1 + 1*x2 + 1*x3 + 1*x4 + 1*x5


  # Residual variances
  x1 ~~ .6*x1
  x2 ~~ .6*x2
  x3 ~~ .6*x3
  x4 ~~ .6*x4
  x5 ~~ .6*x5


  # Indicator intercepts and latent distribution
  x1 ~ 0*1
  x2 ~ 1*1
  x3 ~ 1*1
  x4 ~ 1*1
  x5 ~ 1*1
  f1 ~~ 1*f1
  f1 ~ 0*1
'


# Group 2 differs only in the latent mean (.20 instead of 0).
model_pop2 <- sub("f1 ~ 0\\*1", "f1 ~ 0.2*1", model_pop1)


# Analysis models
# H0 constrains the latent mean to equality across groups.
# H1 allows the latent means to differ across groups.
model_H0 <- '
  f1 =~ x1 + c(a2,a2)*x2 + c(a3,a3)*x3 + c(a4,a4)*x4 + c(a5,a5)*x5
  x1 ~ 0*1
  f1 ~ c(m1,m1)*1
'
model_H1 <-  '
  f1 =~ x1 + c(a2,a2)*x2 + c(a3,a3)*x3 + c(a4,a4)*x4 + c(a5,a5)*x5
  x1 ~ 0*1
  f1 ~ c(m1,m2)*1
'


# Assemble the population and analysis models for the planning functions.
model_pop_list <- list(list(model = model_pop1), list(model = model_pop2))
model_ana_list <- list(model_H0, model_H1)


# Group 1 costs three times Group 2.
# Solve both the fixed-budget and target-power planning problems.
fixed_budget <- MGSEMalloc::plan_allocation(
  model_pop_list, model_ana_list,
  budget = 2000,
  unit_costs = c(3, 1),
  n1_range = c(200, 650),
  search = "ratio")


target_power <- MGSEMalloc::plan_allocation(
  model_pop_list, model_ana_list,
  target_power = .80,
  unit_costs = c(3, 1),
  n1_range = c(400, 800),
  search = "ratio")


# Compare ratio-based and adaptive search under the same budget.
fixed_budget_adaptive <- MGSEMalloc::plan_allocation(
  model_pop_list, model_ana_list,
  budget = 2000,
  unit_costs = c(3, 1),
  n1_range = c(200, 650),
  search = "adaptive")


# Compare the fixed-budget results, then report the target-power plan.
print(list(ratio = fixed_budget$best, adaptive = fixed_budget_adaptive$best))
print(target_power$best)
# Inspect each result's $diagnostics for the method used and search status.


# Plot diagnostics for the two ratio-based plans.
p1 <- MGSEMalloc::plot_allocation_diagnostics(fixed_budget)
p2 <- MGSEMalloc::plot_allocation_diagnostics(target_power)
diagnostic_plot <- p1 | p2
if (interactive()) print(diagnostic_plot)
