# Example 4: three-group, two-factor omnibus equality test.
# Run after installing MGSEMalloc; any working directory is allowed.
library(MGSEMalloc)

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

a <- .2
interior <- make_latent_case(a,sqrt(3)*a)
costs <- c(1,1,1)
engine <- "lavaan" # or "semPower"; multigroup planning uses Ratio-Based Search
# Omnibus LRT (df=4), not a collection of pairwise tests.
# The minimum of ten per group illustrates a sample-size constraint;
# it is not a generally recommended minimum.
fixed_budget <- plan_allocation(
  interior$pop, interior$ana, unit_costs=costs, budget=300, engine=engine, search="ratio",
  min_n=10L, q_floor=.005, mesh_tol=.001)
target_power <- plan_allocation(
  interior$pop, interior$ana, unit_costs=costs, target_power=.80, engine=engine, search="ratio",
  min_n=10L, q_floor=.005, mesh_tol=.001)

print(fixed_budget$diagnostics)
print(target_power$diagnostics)
print(fixed_budget$best)
print(target_power$best)
stopifnot(nrow(fixed_budget$best)==1L, nrow(target_power$best)==1L,
          fixed_budget$diagnostics$status=="local_solution",
          target_power$diagnostics$status=="local_solution",
          fixed_budget$diagnostics$failed_fits==0,
          target_power$diagnostics$failed_fits==0,
          fixed_budget$best$df==4L, target_power$best$df==4L,
          all(unlist(fixed_budget$best[1,c("n1","n2","n3")])>=10),
          all(unlist(target_power$best[1,c("n1","n2","n3")])>=10),
          fixed_budget$best$cost_used<=300,
          target_power$best$power>=.80)
# Finite mesh/reference fitting and local integer search are approximate.
