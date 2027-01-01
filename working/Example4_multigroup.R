# Example 4: testing latent mean equality across three groups.
# Run after installing MGSEMalloc.
library(MGSEMalloc)

# Population model: all three groups have the same measurement model.
model_pop_common <- '
  f1 =~ 1*x1 + 1*x2 + 1*x3
  f2 =~ 1*x4 + 1*x5 + 1*x6

  # Indicator residual variances and intercepts
  x1 ~~ .6*x1
  x2 ~~ .6*x2
  x3 ~~ .6*x3
  x4 ~~ .6*x4
  x5 ~~ .6*x5
  x6 ~~ .6*x6
  x1 ~ 0*1
  x2 ~ 0*1
  x3 ~ 0*1
  x4 ~ 0*1
  x5 ~ 0*1
  x6 ~ 0*1

  # Factor variances and covariance
  f1 ~~ 1*f1
  f2 ~~ 1*f2
  f1 ~~ 0*f2
'

# The groups differ only in their factor means (f1, f2).
model_pop1 <- paste(model_pop_common, "f1 ~ -0.20*1", "f2 ~ 0*1", sep = "\n")
model_pop2 <- paste(
  model_pop_common, "f1 ~ 0*1",
  sprintf("f2 ~ %.17g*1", 0.20 * sqrt(3)),
  sep = "\n"
)
model_pop3 <- paste(model_pop_common, "f1 ~ 0.20*1", "f2 ~ 0*1", sep = "\n")

# Analysis models: both constrain loadings and intercepts across groups.
# H0 tests equality of both latent means across all three groups.
model_H0 <- '
  f1 =~ x1 + c(a2,a2,a2)*x2 + c(a3,a3,a3)*x3
  f2 =~ x4 + c(a5,a5,a5)*x5 + c(a6,a6,a6)*x6
  x1 ~ 0*1
  x4 ~ 0*1
  x2 ~ c(i2,i2,i2)*1
  x3 ~ c(i3,i3,i3)*1
  x5 ~ c(i5,i5,i5)*1
  x6 ~ c(i6,i6,i6)*1
  f1 ~ c(m1,m1,m1)*1
  f2 ~ c(m2,m2,m2)*1
'

# H1 allows the latent means to differ across groups.
model_H1 <- '
  f1 =~ x1 + c(a2,a2,a2)*x2 + c(a3,a3,a3)*x3
  f2 =~ x4 + c(a5,a5,a5)*x5 + c(a6,a6,a6)*x6
  x1 ~ 0*1
  x4 ~ 0*1
  x2 ~ c(i2,i2,i2)*1
  x3 ~ c(i3,i3,i3)*1
  x5 ~ c(i5,i5,i5)*1
  x6 ~ c(i6,i6,i6)*1
  f1 ~ c(m1a,m1b,m1c)*1
  f2 ~ c(m2a,m2b,m2c)*1
'

# Assemble the population and analysis models for the planning functions.
model_pop_list <- list(
  list(model = model_pop1),
  list(model = model_pop2),
  list(model = model_pop3)
)
model_ana_list <- list(model_H0, model_H1)

# Edit these settings to match the recruitment plan.
unit_costs <- c(1, 1, 1)
min_n <- 10L  # Illustrative minimum per group.
engine <- "lavaan"  # "semPower" is also supported for multigroup planning.

# Search for a high-power allocation within the budget.
cat("\nFixed-budget planning\n")
fixed_budget <- MGSEMalloc::plan_allocation(
  model_pop_list, model_ana_list,
  budget = 300, unit_costs = unit_costs, min_n = min_n,
  engine = engine, search = "ratio", show_progress = FALSE
)
print(fixed_budget$best)

# Search for a low-cost allocation with power of at least .80.
cat("\nTarget-power planning\n")
target_power <- MGSEMalloc::plan_allocation(
  model_pop_list, model_ana_list,
  target_power = .80, unit_costs = unit_costs, min_n = min_n,
  engine = engine, search = "ratio", show_progress = FALSE
)
print(target_power$best)

# Inspect fixed_budget$diagnostics or target_power$diagnostics for search details.
# See reproduction/Demo4_multigroup.R for the full manuscript example.
