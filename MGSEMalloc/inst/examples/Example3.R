# Example 3: joint test of six loading constraints (.50 vs .60), budget 1000.
library(MGSEMalloc)

  make_joint_case <- function() {
    # Example 3: six jointly tested loadings, .50 vs .60.
    nm <- paste0("x",1:9)
    pop <- lapply(c(.5,.6),function(a) {
      L <- matrix(0,9,3)
      for (i in 1:3) L[(3*i-2):(3*i),i] <- c(1,a,a)
      Phi <- matrix(.5,3,3); diag(Phi) <- 1
      S <- L%*%Phi%*%t(L)+.6*diag(9); dimnames(S) <- list(nm,nm)
      list(cov=S,mean=setNames(rep(c(0,1,1),3),nm))
    })
    H0 <- paste("f1 =~ x1 + c(a2,a2)*x2 + c(a3,a3)*x3",
                "f2 =~ x4 + c(a5,a5)*x5 + c(a6,a6)*x6",
                "f3 =~ x7 + c(a8,a8)*x8 + c(a9,a9)*x9",sep="\n")
    H1 <- paste("f1 =~ x1 + c(a2,b2)*x2 + c(a3,b3)*x3",
                "f2 =~ x4 + c(a5,b5)*x5 + c(a6,b6)*x6",
                "f3 =~ x7 + c(a8,b8)*x8 + c(a9,b9)*x9",sep="\n")
    list(pop=pop,ana=list(H0,H1))
  }

case <- make_joint_case()
result <- plan_allocation(case$pop,case$ana,budget=1000,unit_costs=c(1,1),
                          engine="lavaan",search="ratio",min_n=c(10L,10L),
                          n1_range=c(20L,2000L))
print(result$best)
stopifnot(nrow(result$best)==1L,result$diagnostics$selected_recheck_pass,
          result$best$df==6L,result$best$cost_used<=1000)
