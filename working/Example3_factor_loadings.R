# Example 3: joint factor-loading constraints
# Run after installing MGSEMalloc.
library(MGSEMalloc)

# Population models for the example condition:
# Group 1 loadings = .50; Group 2 loadings = .70.


model_pop1 <- '
  # Measurement model
  f1 =~ 1*x1 + .5*x2 + .5*x3
  f2 =~ 1*x4 + .5*x5 + .5*x6
  f3 =~ 1*x7 + .5*x8 + .5*x9

  # Residual variances
  x1 ~~ .6*x1
  x2 ~~ .6*x2
  x3 ~~ .6*x3
  x4 ~~ .6*x4
  x5 ~~ .6*x5
  x6 ~~ .6*x6
  x7 ~~ .6*x7
  x8 ~~ .6*x8
  x9 ~~ .6*x9

  # Indicator intercepts
  x1 ~ 0*1
  x2 ~ 1*1
  x3 ~ 1*1
  x4 ~ 0*1
  x5 ~ 1*1
  x6 ~ 1*1
  x7 ~ 0*1
  x8 ~ 1*1
  x9 ~ 1*1

  # Factor variances, means, and covariances
  f1 ~~ 1*f1
  f2 ~~ 1*f2
  f3 ~~ 1*f3
  f1 ~ 0*1
  f2 ~ 0*1
  f3 ~ 0*1
  f1 ~~ .5*f2
  f1 ~~ .5*f3
  f2 ~~ .5*f3
'

model_pop2 <- '
  # Measurement model
  f1 =~ 1*x1 + .7*x2 + .7*x3
  f2 =~ 1*x4 + .7*x5 + .7*x6
  f3 =~ 1*x7 + .7*x8 + .7*x9

  # Residual variances
  x1 ~~ .6*x1
  x2 ~~ .6*x2
  x3 ~~ .6*x3
  x4 ~~ .6*x4
  x5 ~~ .6*x5
  x6 ~~ .6*x6
  x7 ~~ .6*x7
  x8 ~~ .6*x8
  x9 ~~ .6*x9

  # Indicator intercepts
  x1 ~ 0*1
  x2 ~ 1*1
  x3 ~ 1*1
  x4 ~ 0*1
  x5 ~ 1*1
  x6 ~ 1*1
  x7 ~ 0*1
  x8 ~ 1*1
  x9 ~ 1*1

  # Factor variances, means, and covariances
  f1 ~~ 1*f1
  f2 ~~ 1*f2
  f3 ~~ 1*f3
  f1 ~ 0*1
  f2 ~ 0*1
  f3 ~ 0*1
  f1 ~~ .5*f2
  f1 ~~ .5*f3
  f2 ~~ .5*f3
'


# Analysis models:
# H0 constrains the six nonreference loadings to equality across groups.
# H1 allows the six loadings to differ across groups.

model_H0 <- '
  f1 =~ x1 + c(a2,a2)*x2 + c(a3,a3)*x3
  f2 =~ x4 + c(a5,a5)*x5 + c(a6,a6)*x6
  f3 =~ x7 + c(a8,a8)*x8 + c(a9,a9)*x9
'

model_H1 <- '
  f1 =~ x1 + c(a2,b2)*x2 + c(a3,b3)*x3
  f2 =~ x4 + c(a5,b5)*x5 + c(a6,b6)*x6
  f3 =~ x7 + c(a8,b8)*x8 + c(a9,b9)*x9
'


# Assemble the population and analysis models for the planning functions.
model_pop_list <- list(list(model = model_pop1), list(model = model_pop2))
model_ana_list <- list(model_H0, model_H1)


# Example planning condition: equal unit costs and a total budget of 1,000.
# Find the allocation that maximizes power under the fixed budget.
fixed_budget <- MGSEMalloc::plan_allocation(
  model_pop_list, model_ana_list,
  unit_costs = c(1, 1),
  budget = 1000,
  alpha = .05,
  n1_range = c(10, 1000),
  search = "ratio"
)


# Print the selected allocation. See fixed_budget$diagnostics for search details.
print(fixed_budget$best)

diagnostic_plot <- MGSEMalloc::plot_allocation_diagnostics(fixed_budget)
if (interactive()) print(diagnostic_plot)



#########################################################################
# Optional: compare with exhaustive search under the same budget and bounds.
# Warning: exhaustive search can be very time-consuming for a wide n1_range.

#fixed_budget_exhaustive <- MGSEMalloc::plan_allocation(
#  model_pop_list, model_ana_list,
#  unit_costs = c(1, 1),
#  budget = 1000,
#  alpha = .05,
#  n1_range = c(10, 1000),
#  search = "exhaustive"
#)

#print(list(ratio = fixed_budget$best, exhaustive = fixed_budget_exhaustive$best))

#exhaustive_plot <- MGSEMalloc::plot_allocation_diagnostics(fixed_budget_exhaustive)
#if (interactive()) print(exhaustive_plot)
