# Demo 4: three-group comparison of latent factor means (Table 4)
# Only the pattern of the latent-mean differences changes across scenarios.
# Omnibus equality of both factor means across 3 groups (expected df=4).
# Use the population covariance and means; H0/H1 both estimate nuisance
# parameters, impose metric/scalar equality, and allow group-specific
# residual/latent covariance structures.
library(MGSEMalloc)
root <- here::here()
outdir <- file.path(root,"reproduction","output")
dir.create(outdir,recursive=TRUE,showWarnings=FALSE)

# Population and analysis models
# ---------------------------------------------------------------------
make_latent_case <- function(a,h){
  mus <- rbind(c(-a,0),c(0,h),c(a,0))
  nm <- paste0("x",seq_len(6))
  Lambda <- rbind(matrix(rep(c(1,0),each=3),ncol=2),
                  matrix(rep(c(0,1),each=3),ncol=2))
  # The first three indicators measure factor 1; last three factor 2.
  stopifnot(all(Lambda[,1]==c(1,1,1,0,0,0)),all(Lambda[,2]==c(0,0,0,1,1,1)))
  S <- Lambda%*%t(Lambda)+.6*diag(6);dimnames(S) <- list(nm,nm)
  pop <- lapply(seq_len(3),function(i) list(mean=setNames(drop(Lambda%*%mus[i,]),nm),cov=S))
  common <- paste(
     "f1 =~ x1 + c(a2,a2,a2)*x2 + c(a3,a3,a3)*x3",
     "f2 =~ x4 + c(a5,a5,a5)*x5 + c(a6,a6,a6)*x6",
     "x1~0*1; x4~0*1",
     "x2~c(i2,i2,i2)*1; x3~c(i3,i3,i3)*1",
     "x5~c(i5,i5,i5)*1; x6~c(i6,i6,i6)*1",sep="\n")
  H0 <- paste(common,"f1~c(m1,m1,m1)*1; f2~c(m2,m2,m2)*1",sep="\n")
  H1 <- paste(common,"f1~c(m1a,m1b,m1c)*1; f2~c(m2a,m2b,m2c)*1",sep="\n")
  list(pop=pop,ana=list(H0,H1),mus=mus)
}

# Table 4, Panel A: fixed-budget allocations
# ---------------------------------------------------------------------
a <- .06
B <- 3000
minimum_n <- 200L
cases <- list(interior=make_latent_case(a,sqrt(3)*a),
              near_boundary=make_latent_case(a,.066),
              boundary=make_latent_case(a,0))
checks <- list()
record <- function(test,pass,detail=""){
  checks[[length(checks)+1L]] <<- data.frame(test=test,status=if(isTRUE(pass))"PASS"else "REVIEW",detail=detail)
  cat(sprintf("%-52s %s %s\n",test,tail(checks,1)[[1]]$status,detail))
}
run_case <- function(nm,z,minimum){
  cat("\n--- Demo 4:",nm,"min=",minimum,"---\n")
  p <- plan_allocation(z$pop, z$ana, budget = B, min_n = minimum,
                       engine = "lavaan", search = "ratio",
                       q_floor = .005, mesh_tol = .001)
  equal <- allocation_power(z$pop, z$ana, rep(B/3, 3),
                            engine = "lavaan")
  b <- p$best;dg <- p$diagnostics
  record(paste(nm,"valid omnibus design"),
          nrow(b)==1L&&b$cost_used<=B&&all(unlist(b[1,c("n1","n2","n3")])>=minimum)&&
             equal$status=="ok"&&b$df==4&&dg$failed_fits==0&&b$ncp>=equal$ncp-1e-7&&
             dg$status=="local_solution",dg$status)
  stopifnot(nrow(b) == 1L, isTRUE(dg$selected_recheck_pass))
  data.frame(planning = "Fixed budget", case = nm, min_n = minimum,
             budget = B, target_power = NA_real_, n1 = b$n1, n2 = b$n2, n3 = b$n3,
             cost = b$cost_used, ncp_equal = equal$ncp, power_equal = equal$power,
             ncp = b$ncp, power = b$power, df = b$df, q2 = p$continuous$q[2])
}
# Evaluate the three cases with the common recruitment minimum.
fixed <- lapply(names(cases), function(nm) run_case(nm, cases[[nm]], minimum_n))
fixed[[4L]] <- run_case("boundary_min300", cases$boundary, 300L)
fixed <- do.call(rbind, fixed)

# Additional checks for the three-group examples
# ---------------------------------------------------------------------
# The reference budget makes 2/1000 smaller than the numerical floor.
# Only the reference ratio is used for this limiting case.
guard_plan <- plan_allocation(cases$boundary$pop, cases$boundary$ana, budget = 1000,
                              min_n = 2L, engine = "lavaan", search = "ratio", q_floor = .005, mesh_tol = .001)
guard <- guard_plan$ratio
record("Boundary solution approaches positive numerical floor",
       guard$q[2]<=.008&&guard$diagnostics$status=="mesh_stationary",
       sprintf("middle cost share %.6f; numerical floor .005",guard$q[2]))
middle_share <- setNames(fixed$q2, fixed$case)
record("Interior vs boundary: middle group responds to geometry",
       middle_share[["interior"]] > .20 &&
       fixed$n2[fixed$case == "near_boundary"] > minimum_n &&
       fixed$n2[fixed$case == "boundary"] == minimum_n &&
       fixed$n2[fixed$case == "boundary_min300"] == 300L,
       sprintf("q2 interior=%.5f; boundary=%.5f; with min300=%.5f",
               middle_share[["interior"]], middle_share[["boundary"]],
               middle_share[["boundary_min300"]]))

# Table 4, Panel B: target-power allocation for the interior case
targ <- plan_allocation(cases$interior$pop, cases$interior$ana, target_power = .80,
                        min_n = minimum_n, engine = "lavaan", search = "ratio", q_floor = .005)
b <- targ$best
stopifnot(nrow(b) == 1L, isTRUE(targ$diagnostics$selected_recheck_pass))
record("Interior target power .80",
       b$power >= .80 && b$df == 4 && targ$diagnostics$failed_fits == 0 &&
       targ$diagnostics$status == "local_solution",
       sprintf("cost %.2f; power %.8f", b$cost_used, b$power))
target <- data.frame(planning = "Target power", case = "interior", min_n = minimum_n,
                     budget = NA_real_, target_power = .80,
                     n1 = b$n1, n2 = b$n2, n3 = b$n3, cost = b$cost_used,
                     ncp_equal = NA_real_, power_equal = NA_real_,
                     ncp = b$ncp, power = b$power, df = b$df)

# Both panels of Table 4 are written to a single CSV.
fixed$q2 <- NULL
tab <- rbind(fixed, target)
stopifnot(nrow(tab) == 5L)
write.csv(tab, file.path(outdir, "Demo4_Table4.csv"), row.names = FALSE, na = "")
print(tab, row.names = FALSE, digits = 9)
# Record loaded versions if package metadata on disk is unavailable.
session_log <- tryCatch(capture.output(utils::sessionInfo()),
                        warning = identity, error = identity)
if (inherits(session_log, "condition")) {
  versions <- vapply(sort(loadedNamespaces()), function(pkg) {
    paste(pkg, as.character(getNamespaceVersion(pkg)))
  }, character(1L))
  session_log <- c(R.version.string, paste("Platform:", R.version$platform),
                   paste("Full sessionInfo unavailable:", conditionMessage(session_log)),
                   "Loaded namespaces:", versions)
}
writeLines(session_log, file.path(outdir, "Demo4_multigroup_sessionInfo.txt"), useBytes = TRUE)
cat("\nDemo 4 checks:\n");print(table(do.call(rbind,checks)$status))
cat("Output:",outdir,"\n")
