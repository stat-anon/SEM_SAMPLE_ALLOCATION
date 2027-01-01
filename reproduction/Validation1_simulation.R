# Validation 1: comparison of analytical and Monte Carlo power estimates
# Proposed analytical method, semTools::SSpower, semPower, and simsem Monte Carlo.

library(MGSEMalloc)
library(lavaan)
library(semTools)
library(semPower)
library(simsem)
library(here)

# Common settings.
R <- 1000
alpha <- .05
seed <- 20260920

# ============================================================
# Population and analysis models
# ============================================================

# Group-specific population models used by the proposed method and semPower.
modelpop1 <- '
f1 =~ 1*x1+1*x2+1*x3+1*x4+1*x5
x1~~.6*x1; x2~~.6*x2; x3~~.6*x3; x4~~.6*x4; x5~~.6*x5
x1~0*1; x2~1*1; x3~1*1; x4~1*1; x5~1*1
f1~~1*f1; f1~0*1'

modelpop2 <- sub("f1~0\\*1", "f1~0.2*1", modelpop1)

# Restricted and unrestricted analysis models for the chi-square difference test.
H0 <- '
f1 =~ x1 + c(a2,a2)*x2 + c(a3,a3)*x3 + c(a4,a4)*x4 + c(a5,a5)*x5
x1~0*1
f1~c(m1,m1)*1'

H1 <- sub("c\\(m1,m1\\)", "c(m1,m2)", H0)

pop <- list(list(model=modelpop1), list(model=modelpop2))
ana <- list(H0,H1)

# Extract the moments required by the direct semPower comparison.
pop_moments <- lapply(pop, function(group) {
  fit <- lavaan::sem(group$model, sample.nobs = 10000L, meanstructure = TRUE)
  lavaan::lavInspect(fit, "implied")
})
pop_cov <- lapply(pop_moments, `[[`, "cov")
pop_mean <- lapply(pop_moments, `[[`, "mean")

# A single multigroup population model used by SSpower and simsem.
modelpop_mg <- '
f1 =~ c(1,1)*x1 + c(1,1)*x2 + c(1,1)*x3 + c(1,1)*x4 + c(1,1)*x5
x1 ~~ c(.6,.6)*x1
x2 ~~ c(.6,.6)*x2
x3 ~~ c(.6,.6)*x3
x4 ~~ c(.6,.6)*x4
x5 ~~ c(.6,.6)*x5
x1 ~ c(0,0)*1
x2 ~ c(1,1)*1
x3 ~ c(1,1)*1
x4 ~ c(1,1)*1
x5 ~ c(1,1)*1
f1 ~~ c(1,1)*f1
f1 ~ c(0,.20)*1
'

# ============================================================
# semTools::SSpower
# ============================================================

# The power model contains one invalid restriction: equality of latent means.
sspower_power <- function(n1,n2,alpha=.05) {
  as.numeric(
    semTools::SSpower(
      powerModel=H0,
      popModel=modelpop_mg,
      n=c(n1,n2),
      nparam=1,
      alpha=alpha
    )
  )
}

# ============================================================
# semPower
# ============================================================

sempower_fit <- function(n1,n2,alpha=.05,...) {
  semPower::semPower.powerLav(
    type="post-hoc",
    Sigma=pop_cov,
    mu=pop_mean,
    modelH0=H0,
    modelH1=H1,
    fitH1model=TRUE,
    alpha=alpha,
    N=list(n1,n2),
    ...
  )
}

sempower_power <- function(sp) {
  if (!is.null(sp$power)) return(as.numeric(sp$power))
  if (!is.null(sp$impliedPower)) return(as.numeric(sp$impliedPower))
  stop("Could not locate achieved power in semPower output. Available fields: ",
       paste(names(sp),collapse=", "))
}

# ============================================================
# simsem Monte Carlo
# ============================================================

# For each generated data set, fit H0 and H1 and conduct the likelihood-ratio
# chi-square difference test. The p-value is returned as the coefficient so
# simsem stores it across replications.
LRTfun <- function(data) {
  fit0 <- try(
    lavaan::sem(H0, data=data, group="group", meanstructure=TRUE, se="none"),
    silent=TRUE
  )
  fit1 <- try(
    lavaan::sem(H1, data=data, group="group", meanstructure=TRUE, se="none"),
    silent=TRUE
  )

  failed <- inherits(fit0,"try-error") ||
            inherits(fit1,"try-error") ||
            !lavaan::lavInspect(fit0,"converged") ||
            !lavaan::lavInspect(fit1,"converged")

  if (failed) {
    return(list(
      coef=c(pvalue=NA_real_),
      se=c(pvalue=NA_real_),
      converged=FALSE
    ))
  }

  lr <- try(lavaan::lavTestLRT(fit0,fit1),silent=TRUE)
  if (inherits(lr,"try-error")) {
    return(list(
      coef=c(pvalue=NA_real_),
      se=c(pvalue=NA_real_),
      converged=FALSE
    ))
  }

  list(
    coef=c(pvalue=as.numeric(lr[2,"Pr(>Chisq)"])),
    se=c(pvalue=NA_real_),
    converged=TRUE
  )
}

simsem_power <- function(n1,n2,R=1000,alpha=.05,seed=20260920) {
  out <- simsem::sim(
    nRep=R,
    model=LRTfun,
    n=list(n1,n2),
    generate=modelpop_mg,
    group="group",
    seed=seed,
    completeRep=FALSE,
    stopOnError=FALSE
  )

  est <- coef(out)
  pvalue <- as.numeric(est[,"pvalue"])
  valid <- is.finite(pvalue)
  n_valid <- sum(valid)

  if (n_valid == 0L) {
    return(c(simsem_power=NA_real_,mc_se=NA_real_,n_valid=0))
  }

  power <- mean(pvalue[valid] < alpha)

  c(
    simsem_power=power,
    mc_se=sqrt(power*(1-power)/n_valid),
    n_valid=n_valid
  )
}

# ============================================================
# Allocation conditions and comparison
# ============================================================

# Hold total N = 1200 constant while varying allocation.
allocations <- data.frame(
  n1=seq(300,900,100),
  n2=seq(900,300,-100)
)

results <- do.call(rbind,lapply(seq_len(nrow(allocations)),function(i) {
  n1 <- allocations$n1[i]
  n2 <- allocations$n2[i]

  cat(sprintf("\nAllocation %d/%d: n1=%d, n2=%d\n",
              i,nrow(allocations),n1,n2))

  n <- c(n1,n2)
  proposed <- MGSEMalloc::allocation_power(
    pop, ana, n, alpha = alpha, engine = "lavaan", rel_tol = 1e-4
  )
  stopifnot(proposed$status == "ok")
  sspower <- sspower_power(n1,n2,alpha=alpha)
  sempower <- sempower_power(sempower_fit(n1,n2,alpha=alpha))
  fit_options <- list(sample.nobs = as.list(n), likelihood = "normal",
                      sample.cov.rescale = FALSE, meanstructure = TRUE,
                      se = "none", test = "standard",
                      control = list(rel.tol = 1e-4, iter.max = 2000))
  weighted <- sempower_fit(n1,n2,alpha=alpha,
                           lavOptions=fit_options,lavOptionsH1=fit_options)

  # Additional check for weighted semPower: compare NCPs using n_g for both methods.
  discrepancies <- as.numeric(unlist(weighted$fmin.g))
  stopifnot(length(discrepancies)==length(n),all(is.finite(discrepancies)))
  ncp_ng <- sum(n*discrepancies)
  stopifnot(is.finite(ncp_ng), ncp_ng >= 0)
  # Independent unrescaled lavaan fits are a validation benchmark only.
  # The package's single analysis convention is used in the Proposed column.
  fit_reference <- function(model) lavaan::sem(
    model, sample.cov = pop_cov, sample.mean = pop_mean, sample.nobs = n,
    meanstructure = TRUE, estimator = "ML", likelihood = "normal",
    sample.cov.rescale = FALSE, se = "none", test = "standard",
    control = list(rel.tol = 1e-4, iter.max = 2000)
  )
  reference_h0 <- fit_reference(ana[[1L]])
  reference_h1 <- fit_reference(ana[[2L]])
  stopifnot(lavaan::lavInspect(reference_h0, "converged"),
            lavaan::lavInspect(reference_h1, "converged"))
  reference_lrt <- lavaan::lavTestLRT(reference_h0, reference_h1)
  reference_df <- as.numeric(reference_lrt[2L, "Df diff"])
  reference_ncp <- as.numeric(reference_lrt[2L, "Chisq diff"])
  stopifnot(weighted$df == reference_df, is.finite(reference_ncp),
            reference_ncp >= 0)
  critical <- stats::qchisq(1 - alpha, df = reference_df)

  simulated <- simsem_power(n1,n2,R=R,alpha=alpha,seed=seed+i-1L)

  data.frame(
    n1=n1,
    n2=n2,
    proposed_power=proposed$power,
    SSpower_power=sspower,
    semPower_power=sempower,
    semPower_weighted=sempower_power(weighted),
    semPower_ncp_at_ng=ncp_ng,
    population_ncp=reference_ncp,
    semPower_power_at_ng=stats::pchisq(critical, df = reference_df,
                                       ncp = ncp_ng, lower.tail = FALSE),
    population_power=stats::pchisq(critical, df = reference_df,
                                   ncp = reference_ncp, lower.tail = FALSE),
    simsem_power=unname(simulated["simsem_power"]),
    mc_se=unname(simulated["mc_se"]),
    difference_SSpower=sspower-proposed$power,
    difference_semPower=sempower-proposed$power,
    difference_simsem=unname(simulated["simsem_power"])-proposed$power,
    n_valid=unname(simulated["n_valid"])
  )
}))

# Table 1 and the additional n_g scaling check.
print(results)

cat("\nMaximum absolute difference: SSpower vs proposed = ",
    max(abs(results$difference_SSpower),na.rm=TRUE),"\n",sep="")
cat("Maximum absolute difference: semPower vs proposed = ",
    max(abs(results$difference_semPower),na.rm=TRUE),"\n",sep="")
cat("Maximum absolute difference: simsem vs proposed = ",
    max(abs(results$difference_simsem),na.rm=TRUE),"\n",sep="")

cat("\nMaximum absolute NCP difference under n_g scaling: ",
    max(abs(results$semPower_ncp_at_ng-results$population_ncp)), "\n", sep="")

# Save the results from this run without overwriting previous outputs.
outdir <- tempfile("Validation1_", tmpdir=here("reproduction", "output"))
stopifnot(dir.create(outdir, recursive=TRUE))
write.csv(results, file.path(outdir, "Validation1_simulation.csv"), row.names=FALSE)
writeLines(capture.output(sessionInfo()), file.path(outdir, "sessionInfo.txt"))
cat("\nOutput folder:", outdir, "\n")
