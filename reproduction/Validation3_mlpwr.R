# Validation 3: comparison with simulation-based optimization in mlpwr
# This analysis is computationally intensive.
# Load packages for analytical planning and simulation-based optimization.
library(lavaan)
library(mlpwr)
library(MASS)
library(here)


# Load the sample-allocation planning functions.
source(here("R", "99_run_all.R"))

# Use the latent-mean example as the common comparison condition.
modelpop1 <- '
f1 =~ 1*x1+1*x2+1*x3+1*x4+1*x5
x1~~.6*x1; x2~~.6*x2; x3~~.6*x3; x4~~.6*x4; x5~~.6*x5
x1~0*1; x2~1*1; x3~1*1; x4~1*1; x5~1*1
f1~~1*f1; f1~0*1'

modelpop2 <- sub("f1~0\\*1", "f1~0.2*1", modelpop1)
H0 <- 'f1 =~ x1+c(a2,a2)*x2+c(a3,a3)*x3+c(a4,a4)*x4+c(a5,a5)*x5; x1~0*1; f1~c(m1,m1)*1'
H1 <- sub("c\\(m1,m1\\)", "c(m1,m2)", H0)
pop <- prepare_pop_models(list(list(model=modelpop1),list(model=modelpop2)))

# Obtain the optimal allocation using the proposed analytical procedure.
t0 <- Sys.time()
rst_analytical <- plan_target_power(
  model_pop_list = pop,
  model_ana_list = list(H0, H1),
  target_power = .80,
  unit_costs = c(3, 1),
  n1_range = c(400, 700)
)
show(t1 <- Sys.time() - t0)
rst_analytical


# Simulation function supplied to mlpwr: return whether H0 is rejected.
simfun <- function(n1,n2) {
  n1 <- as.integer(n1); n2 <- as.integer(n2)
  d1 <- MASS::mvrnorm(n1, mu=pop[[1]]$mean, Sigma=pop[[1]]$cov)
  d2 <- MASS::mvrnorm(n2, mu=pop[[2]]$mean, Sigma=pop[[2]]$cov)
  dat <- rbind(data.frame(d1, group=1L), data.frame(d2, group=2L))
  fit0 <- try(lavaan::sem(H0, data=dat, group="group", meanstructure=TRUE), silent=TRUE)
  fit1 <- try(lavaan::sem(H1, data=dat, group="group", meanstructure=TRUE), silent=TRUE)
  if (inherits(fit0,"try-error") || inherits(fit1,"try-error")) return(FALSE)
  lr <- try(lavaan::lavTestLRT(fit0,fit1), silent=TRUE)
  if (inherits(lr,"try-error")) return(FALSE)
  p <- lr[2,"Pr(>Chisq)"]
  is.finite(p) && p < .05
}

# Define the 3:1 sampling-cost function and run mlpwr's design search.
costfun <- function(n1,n2) 3*n1+n2
set.seed(20260518)

t0 <- Sys.time()
res <- mlpwr::find.design(simfun=simfun,
                          boundaries=list(n1=c(400,700), n2=c(600,1000)),
                          power=.80, costfun=costfun, evaluations=4000)
show(t1 <- Sys.time() - t0)
summary(res)

# Compare mlpwr's selected design with analytical power.
nn <- unlist(res$final$design[c("n1","n2")])
power_MGSEM(pop, list(H0,H1), n=nn)

