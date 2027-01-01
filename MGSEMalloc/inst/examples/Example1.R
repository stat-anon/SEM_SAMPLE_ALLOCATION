# Example 1: two-group latent means, cost ratio 3:1.
# Run after installing MGSEMalloc; any working directory is allowed.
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

# Choose engine: "lavaan", "semPower", or "SSpower".
# For SSpower choose "adaptive" or "exhaustive" (only power is available).
engine <- "lavaan"
method <- "ratio"
costs <- c(3,1)
fixed_budget <- plan_allocation(
  pop, ana, budget=2000, unit_costs=costs, alpha=.05,
  engine=engine, search=method,
  n1_range=c(20L,2000L), min_n=c(10L,10L))
target_power <- plan_allocation(
  pop, ana, target_power=.80, unit_costs=costs, alpha=.05,
  engine=engine, search=method,
  n1_range=c(20L,2000L), min_n=c(10L,10L))

# Inspect status, actual integer allocation and feasibility.
print(fixed_budget$diagnostics)
print(target_power$diagnostics)
print(fixed_budget$best)
print(target_power$best)
stopifnot(nrow(fixed_budget$best)==1L, nrow(target_power$best)==1L,
          fixed_budget$diagnostics$status %in%
            c("local_solution","adaptive_frontier","exhaustive_frontier"),
          target_power$diagnostics$status %in%
            c("local_solution","adaptive_frontier","exhaustive_frontier"),
          fixed_budget$diagnostics$failed_fits==0,
          target_power$diagnostics$failed_fits==0,
          fixed_budget$best$cost_used<=2000,
          target_power$best$power>=.80)
# A local solution is not a certificate of global integer optimality.
