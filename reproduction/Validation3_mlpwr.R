# Validation 3: comparison with simulation-based optimization in mlpwr
# This analysis is computationally intensive.
# Load packages for analytical planning and simulation-based optimization.
library(MGSEMalloc)
library(lavaan)
library(mlpwr)
library(MASS)
library(here)

# Use the latent-mean example as the common comparison condition.
modelpop1 <- '
f1 =~ 1*x1+1*x2+1*x3+1*x4+1*x5
x1~~.6*x1; x2~~.6*x2; x3~~.6*x3; x4~~.6*x4; x5~~.6*x5
x1~0*1; x2~1*1; x3~1*1; x4~1*1; x5~1*1
f1~~1*f1; f1~0*1'

modelpop2 <- sub("f1~0\\*1", "f1~0.2*1", modelpop1)
H0 <- 'f1 =~ x1+c(a2,a2)*x2+c(a3,a3)*x3+c(a4,a4)*x4+c(a5,a5)*x5; x1~0*1; f1~c(m1,m1)*1'
H1 <- sub("c\\(m1,m1\\)", "c(m1,m2)", H0)
ana <- list(H0, H1)

# Obtain the Gaussian population moments used by the simulation and analytical fits.
pop <- lapply(list(modelpop1, modelpop2), function(model) {
  fit <- lavaan::sem(model, sample.nobs = 10000L, meanstructure = TRUE)
  moments <- lavaan::lavInspect(fit, "implied")
  list(cov = moments$cov, mean = moments$mean)
})

# Use the same target, unit costs and recruitment bounds for all searches.
target <- .80
alpha <- .05
costs <- c(3, 1)
n1_bounds <- c(400L, 700L)
n2_bounds <- c(600L, 1000L)
min_n <- c(n1_bounds[1], n2_bounds[1])

analytical_row <- function(result, label, seconds) {
  best <- result$best
  method <- result$diagnostics$search
  expected_status <- if (method == "ratio") "local_solution" else paste0(method, "_frontier")
  stopifnot(nrow(best) == 1L, result$diagnostics$selected_recheck_pass,
            identical(result$diagnostics$status, expected_status),
            result$diagnostics$failed_fits == 0, best$power >= target,
            best$n1 >= n1_bounds[1], best$n1 <= n1_bounds[2],
            best$n2 >= n2_bounds[1], best$n2 <= n2_bounds[2])
  data.frame(method = label, n1 = best$n1, n2 = best$n2,
             cost = best$cost_used, estimated_power = NA_real_,
             analytical_power = best$power, seconds = seconds,
             evaluations = result$diagnostics$evaluations,
             evaluation_type = "Analytical power evaluations")
}

# Find a target-power allocation using adaptive search.
t0 <- Sys.time()
adaptive <- MGSEMalloc::plan_allocation(
  pop, ana, target_power = target, unit_costs = costs, alpha = alpha,
  engine = "lavaan", search = "adaptive",
  n1_range = n1_bounds, min_n = min_n, max_n2 = n2_bounds[2],
  show_progress = FALSE
)
rst_analytical <- analytical_row(
  adaptive, "Adaptive", as.numeric(difftime(Sys.time(), t0, units = "secs"))
)
print(rst_analytical, row.names = FALSE)

# Simulation function supplied to mlpwr: return whether H0 is rejected.
simulation_calls <- 0L
simfun <- function(n1,n2) {
  simulation_calls <<- simulation_calls + 1L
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
  is.finite(p) && p < alpha
}

# Define the 3:1 sampling-cost function and run mlpwr's design search.
costfun <- function(n1,n2) costs[1] * n1 + costs[2] * n2
set.seed(20260518)

t0 <- Sys.time()
res <- mlpwr::find.design(simfun=simfun,
                          boundaries = list(n1 = as.numeric(n1_bounds), n2 = as.numeric(n2_bounds)),
                          power = target, costfun = costfun, evaluations = 4000)
mlpwr_seconds <- as.numeric(difftime(Sys.time(),t0,units="secs"))
summary(res)

# Compare mlpwr's selected design with analytical power.
nn <- unlist(res$final$design[c("n1","n2")])
stopifnot(length(nn) == 2L, all(is.finite(nn)))
mlpwr_fit <- MGSEMalloc::allocation_power(
  pop, ana, n = nn, alpha = alpha, engine = "lavaan"
)
stopifnot(mlpwr_fit$status == "ok", is.finite(mlpwr_fit$power))
mlpwr_power <- mlpwr_fit$power
estimated_power <- as.numeric(res$final$power)
if(length(estimated_power)!=1L) estimated_power <- NA_real_
mlpwr_row <- data.frame(method="mlpwr",n1=nn[1],n2=nn[2],
                        cost=costfun(nn[1],nn[2]),
                        estimated_power=estimated_power,
                        analytical_power=mlpwr_power,seconds=mlpwr_seconds,
                        evaluations=simulation_calls,
                        evaluation_type="Simulation replications")

# Evaluate ratio-based and exhaustive search on the same planning problem.
t0 <- Sys.time()
ratio <- MGSEMalloc::plan_allocation(
  pop, ana, target_power = target, unit_costs = costs, alpha = alpha,
  engine = "lavaan", search = "ratio",
  n1_range = n1_bounds, min_n = min_n, max_n2 = n2_bounds[2], N_ref = 100000L,
  show_progress = FALSE
)
rst_ratio <- analytical_row(
  ratio, "Ratio-based", as.numeric(difftime(Sys.time(), t0, units = "secs"))
)

t0 <- Sys.time()
exhaustive <- MGSEMalloc::plan_allocation(
  pop, ana, target_power = target, unit_costs = costs, alpha = alpha,
  engine = "lavaan", search = "exhaustive",
  n1_range = n1_bounds, min_n = min_n, max_n2 = n2_bounds[2],
  show_progress = FALSE
)
rst_exhaustive <- analytical_row(
  exhaustive, "Exhaustive", as.numeric(difftime(Sys.time(), t0, units = "secs"))
)

comparison <- rbind(rst_ratio, rst_analytical, rst_exhaustive, mlpwr_row)
print(comparison,row.names=FALSE)

# Save the results from this run without overwriting previous outputs.
outdir <- tempfile("Validation3_", tmpdir=here("reproduction", "output"))
stopifnot(dir.create(outdir, recursive=TRUE))
write.csv(comparison, file.path(outdir, "Validation3_comparison.csv"), row.names=FALSE)
writeLines(capture.output(sessionInfo()), file.path(outdir, "sessionInfo.txt"))
cat("\nOutput folder:", outdir, "\n")
