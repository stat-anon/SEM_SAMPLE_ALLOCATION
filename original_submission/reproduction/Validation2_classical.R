# Validation 2: recovery of classical two-sample allocation ratios
# Load packages and the sample-allocation planning functions.
library(lavaan)
library(here)
source(here("R", "99_run_all.R"))

# Define the two-sample mean-comparison models used as the classical special case.
p1 <- 'x1~0*1; x1~~1*x1'
p2_equal <- 'x1~0.2*1; x1~~1*x1'
p2_sd2 <- 'x1~0.2*1; x1~~4*x1'
H0 <- 'x1~c(a1,a1)*1; x1~~c(v1,v2)*x1'
H1 <- 'x1~c(a1,a2)*1; x1~~c(v1,v2)*x1'
ana <- list(H0,H1)

# Cross equal/unequal variances with equal/unequal unit costs.
# The expected values are the classical optimal n2/n1 allocation ratios.
conds <- list(
  list(cost=c(1,1), p2=p2_equal, expected=1),
  list(cost=c(4,1), p2=p2_equal, expected=2),
  list(cost=c(1,1), p2=p2_sd2, expected=2),
  list(cost=c(4,1), p2=p2_sd2, expected=4)
)

# Recover the optimal ratio numerically for each condition.
out <- do.call(rbind, lapply(seq_along(conds), function(i) {
  z <- conds[[i]]
  res <- plan_target_power(list(list(model=p1),list(model=z$p2)), ana,
                           target_power=.80, unit_costs=z$cost,
                           n1_range=c(20,2000), show_progress=FALSE)
  data.frame(condition=i, n1=res$best$n1, n2=res$best$n2,
             ratio_n2_n1=res$best$n2/res$best$n1,
             theoretical_ratio=z$expected)
}))
print(out)