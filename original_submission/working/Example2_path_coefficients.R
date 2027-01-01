# Example 2: structural path coefficients 
# Load packages used by this example.
library(lavaan)
library(ggplot2)
library(here)
library(patchwork)

# Load the sample-allocation planning functions.
source(here("R", "99_run_all.R"))


# Group 1 population model: structural path = .40
model_pop1 <- '
  # Measurement model
  f1 =~ 1*x1 + 1*x2 + 1*x3
  f2 =~ 1*x4 + 1*x5 + 1*x6


  # Residual variances
  x1 ~~ .6*x1
  x2 ~~ .6*x2
  x3 ~~ .6*x3
  x4 ~~ .6*x4
  x5 ~~ .6*x5
  x6 ~~ .6*x6


  # Intercepts and latent distribution
  x1 ~ 0*1
  x2 ~ 1*1
  x3 ~ 1*1
  x4 ~ 0*1
  x5 ~ 1*1
  x6 ~ 1*1
  f1 ~~ 1*f1
  f1 ~ 0*1


  # Structural model
  f2 ~ .4*f1
  f2 ~~ .84*f2
'


# Group 2 population model: structural path = .60
model_pop2 <- '
  # Measurement model
  f1 =~ 1*x1 + 1*x2 + 1*x3
  f2 =~ 1*x4 + 1*x5 + 1*x6


  # Residual variances
  x1 ~~ .6*x1
  x2 ~~ .6*x2
  x3 ~~ .6*x3
  x4 ~~ .6*x4
  x5 ~~ .6*x5
  x6 ~~ .6*x6


  # Intercepts and latent distribution
  x1 ~ 0*1
  x2 ~ 1*1
  x3 ~ 1*1
  x4 ~ 0*1
  x5 ~ 1*1
  x6 ~ 1*1
  f1 ~~ 1*f1
  f1 ~ 0*1


  # Structural model
  f2 ~ .6*f1
  f2 ~~ .64*f2
'


# Analysis models
# H0 constrains the structural path to equality across groups.
# H1 allows the structural paths to differ across groups.

model_H0 <- '
  f1 =~ x1 + c(a2,a2)*x2 + c(a3,a3)*x3
  f2 =~ x4 + c(a5,a5)*x5 + c(a6,a6)*x6
  x1 ~ 0*1
  x4 ~ 0*1
  f2 ~ c(b1,b1)*f1
'

model_H1 <- '
  f1 =~ x1 + c(a2,a2)*x2 + c(a3,a3)*x3
  f2 =~ x4 + c(a5,a5)*x5 + c(a6,a6)*x6
  x1 ~ 0*1
  x4 ~ 0*1
  f2 ~ c(b1,b2)*f1
'


# Assemble the population and analysis models for the planning functions.
model_pop_list <- list(list(model = model_pop1), list(model = model_pop2))
model_ana_list <- list(model_H0, model_H1)


# Example planning condition: Group 1 costs twice Group 2.
# Find the minimum-cost allocation that achieves power = .80.
target_power <- plan_target_power(
  model_pop_list, model_ana_list,
  target_power = .80,
  unit_costs = c(2, 1),
  n1_range = c(300, 800)
)


# Display the optimal allocation and inspect the search diagnostics.
target_power$best


plot_allocation_diagnostics(
  target_power, mode = "fixed_power", target_power = .80
)