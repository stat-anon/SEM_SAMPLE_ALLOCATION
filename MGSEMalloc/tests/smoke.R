library(MGSEMalloc)
stopifnot(setequal(getNamespaceExports("MGSEMalloc"),
                   c("allocation_power", "plan_allocation",
                     "plot_ratio_diagnostics", "plot_allocation_diagnostics",
                     "ratio_allocation_profile")))
S <- diag(2)
dimnames(S) <- list(c("x1","x2"),c("x1","x2"))
pop <- list(list(cov=S,mean=c(x1=0,x2=0)),
            list(cov=S,mean=c(x1=.6,x2=0)))
covs <- "x1~~1*x1; x2~~1*x2; x1~~0*x2"
h0 <- paste("x1~c(m,m)*1; x2~c(a,b)*1",covs,sep="\n")
h1 <- paste("x1~c(m1,m2)*1; x2~c(a,b)*1",covs,sep="\n")
ana <- list(h0,h1)
a <- allocation_power(pop,ana,c(28L,28L),h1_tol=.01)
expected_ncp <- 28*28/56*.6^2
expected_power <- pchisq(qchisq(.95,1),1,ncp=expected_ncp,lower.tail=FALSE)
stopifnot(a$status=="ok",abs(a$ncp-expected_ncp)<1e-6,
          abs(a$power-expected_power)<1e-6)
stopifnot(inherits(try(plan_allocation(pop,ana,budget=56,target_power=.6),
                       silent=TRUE),"try-error"))
stopifnot(inherits(try(plan_allocation(pop,ana,budget=56,engine="SSpower"),
                       silent=TRUE),"try-error"))
budget <- plan_allocation(pop,ana,budget=56,search="exhaustive",min_n=10L,
                          n1_range=c(27L,29L),h1_tol=.01,show_progress=FALSE)
stopifnot(nrow(budget$best)==1L,budget$diagnostics$selected_recheck_pass,
          budget$best$cost_used<=56,abs(budget$best$power-expected_power)<1e-6)

# The public interface must reproduce the original integer search and power.
# Fixed population variances have a small H1 discrepancy after rescaling.
lavaan_engine <- getFromNamespace(".mgsem_make_ncp_engine", "MGSEMalloc")("lavaan")
public_plan <- plan_allocation(pop, ana, budget = 56, search = "exhaustive", n1_range = c(27L, 29L),
                          h1_tol = .01, show_progress = FALSE)
reference <- lavaan_engine$plan_fixed_budget(
  pop, ana, budget = 56, search = "exhaustive",
  n1_range = c(27L, 29L), h1_tol = .01, show_progress = FALSE
)
stopifnot(isTRUE(public_plan$diagnostics$selected_recheck_pass),
          !"scaling" %in% names(public_plan$settings),
          !"scaling" %in% names(public_plan$diagnostics),
          nrow(public_plan$best) == 1L,
          identical(public_plan$best[c("n1", "n2")], reference$best[c("n1", "n2")]),
          isTRUE(all.equal(public_plan$best$power, reference$best$power, tolerance = 1e-10)))
fixed_fit <- allocation_power(pop, ana, c(public_plan$best$n1, public_plan$best$n2), h1_tol = .01)
stopifnot(fixed_fit$status == "ok", !"scaling" %in% names(fixed_fit),
          identical(fixed_fit$power, public_plan$selected_fit$power),
          inherits(try(plan_allocation(pop, ana, budget = 56, scaling = TRUE),
                       silent = TRUE), "try-error"))

# A compact regression for the bounded search used by Validation 3.
# Use free group variances so H1 fits after covariance rescaling.
free_covs <- "x1~~c(v1,v2)*x1; x2~~c(w1,w2)*x2; x1~~0*x2"
ana_bounded <- list(paste("x1~c(m,m)*1; x2~c(a,b)*1", free_covs, sep = "\n"),
                    paste("x1~c(m1,m2)*1; x2~c(a,b)*1", free_covs, sep = "\n"))
for (method in c("ratio", "adaptive", "exhaustive")) {
  extra <- if (method == "ratio") list(N_ref = 1000L) else list()
  result <- do.call(plan_allocation, c(
    list(model_pop_list = pop, model_ana_list = ana_bounded,
         target_power = .50, search = method,
         min_n = 20L, n1_range = c(21L, 25L), max_n2 = 28L,
         show_progress = FALSE), extra))
  best <- result$best
  stopifnot(nrow(best) == 1L, isTRUE(result$diagnostics$selected_recheck_pass),
            identical(result$diagnostics$method, method),
            best$n1 >= 21L, best$n1 <= 25L, best$n2 >= 20L, best$n2 <= 28L,
            best$power >= .50)
  check <- allocation_power(pop, ana_bounded, c(best$n1, best$n2))
  stopifnot(check$status == "ok",
            isTRUE(all.equal(best$power, check$power, tolerance = 1e-10)))
}

# Reuse only the continuous reference fit when changing the budget.
first <- plan_allocation(pop, ana_bounded, budget = 56, N_ref = 1000L,
                         min_n = 10L, show_progress = FALSE)
stopifnot(isTRUE(first$diagnostics$selected_recheck_pass),
          !is.null(first$reusable_ratio))
second <- plan_allocation(pop, ana_bounded, budget = 60, N_ref = 1000L,
                          min_n = 10L, ratio_fit = first$reusable_ratio,
                          show_progress = FALSE)
stopifnot(isTRUE(second$diagnostics$selected_recheck_pass),
          isTRUE(second$diagnostics$fast_ratio_reused),
          second$diagnostics$ratio_evaluations == 0L,
          second$best$n1 == 30L, second$best$n2 == 30L)
changed_cost <- try(plan_allocation(pop, ana_bounded, budget = 60, N_ref = 1000L,
                                    unit_costs = c(2, 1), ratio_fit = first$reusable_ratio,
                                    show_progress = FALSE), silent = TRUE)
stopifnot(inherits(changed_cost, "try-error"),
          grepl("does not match", as.character(changed_cost), fixed = TRUE))
