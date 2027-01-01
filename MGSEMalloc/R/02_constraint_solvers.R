############  Constraint solvers  #######################################
# Translate each planning constraint into the corresponding Group 2 sample size.


# ============================================================
# Fixed-power solver: minimal n2 for a given n1 (target power)
# Purpose: solve for the smallest integer n2 such that power(n1, n2) ≥ target,
#   using auto-bracketing and integer bisection; then verify the exact endpoints.
# Notes: f(n2) = power − target is monotone in n2; failed evaluations are not treated as feasible; includes a search cap.
# ============================================================
find_n2_given_power <- function(model_pop_list, model_ana_list, n1,
                                n2min, n2max,
                                alpha = .05, target_power = .80,
                                max_iter = 1000,
                                c_up = 1.5, c_down = 1.5,
                                max_expand = 20,
                                max_n2_cap = 1e6) {
  f_raw <- function(n2) {
    p <- power_MGSEM(model_pop_list, model_ana_list, n = c(n1, n2), alpha)
    if (is.na(p)) return(NA_real_)
    p - target_power
  }


  # Never use a neighboring allocation's power as the sign at n2.
  # A failed fit cannot establish feasibility or a bisection bound.
  fail <- function(status, expands = 0L, iters = 0L)
    list(n2 = NA_integer_, power = NA_real_, status = status,
         expands = expands, iters = iters)
  final <- function(n2, expands, iters) {
    p <- power_MGSEM(model_pop_list, model_ana_list, c(n1, n2), alpha)
    if (length(p) != 1L || !is.finite(p) || p < target_power)
      return(fail("target_not_met_on_final_check", expands, iters))
    list(n2 = as.integer(n2), power = p, status = "ok",
         expands = expands, iters = iters)
  }

  a0 <- max(1L, as.integer(n2min))
  b0 <- max(a0 + 1L, as.integer(n2max))
  b_cap <- as.integer(min(max_n2_cap, max(b0 * 100, 1e5)))
  if (b_cap < 1L) return(fail("invalid_cap"))
  a <- min(a0, b_cap); b <- min(b0, b_cap)
  fa <- f_raw(a); fb <- if (b == a) fa else f_raw(b)
  if (!is.finite(fa) || !is.finite(fb)) return(fail("fit_failed"))

  # Establish a strictly infeasible lower endpoint and a feasible upper
  # endpoint. An exactly attained target is feasible.
  expand_count <- 0L
  while (fa >= 0 && a > 1L && expand_count < max_expand) {
    b <- a; fb <- fa
    a <- max(1L, min(a - 1L, floor(a / c_down)))
    fa <- f_raw(a)
    expand_count <- expand_count + 1L
    if (!is.finite(fa)) return(fail("fit_failed", expand_count))
  }
  if (a == 1L && fa >= 0) return(final(a, expand_count, 0L))
  while (fb < 0 && b < b_cap && expand_count < max_expand) {
    a <- b; fa <- fb
    b <- min(b_cap, max(b + 1L, ceiling(b * c_up)))
    fb <- f_raw(b)
    expand_count <- expand_count + 1L
    if (!is.finite(fb)) return(fail("fit_failed", expand_count))
  }
  if (!(fa < 0 && fb >= 0)) return(fail("no_bracket", expand_count))

  iter <- 0L
  while (b - a > 1L && iter < max_iter) {
    iter <- iter + 1L
    mid <- floor((a + b) / 2)
    fmid <- f_raw(mid)
    if (!is.finite(fmid)) return(fail("fit_failed", expand_count, iter))
    if (fmid >= 0) { b <- mid; fb <- fmid } else { a <- mid; fa <- fmid }
  }
  if (b - a > 1L) return(fail("iteration_limit", expand_count, iter))

  # Verify both exact integer endpoints, not rounded/near-target values.
  prev <- f_raw(b - 1L)
  if (!is.finite(prev) || prev >= 0)
    return(fail("invalid_final_bracket", expand_count, iter))
  final(b, expand_count, iter)
}


# ============================================================
# Fixed-budget constraint: derive n2 and used cost for a given n1
# Purpose: enforce unit_costs · (n1, n2) ≤ budget via a closed-form
#   linear relation; returns integer n2 and the corresponding total cost.
# ============================================================

find_n2_given_budget <- function(n1, unit_costs = c(1, 1), budget) {
  stopifnot(length(unit_costs) == 2, all(unit_costs > 0), n1 >= 0)
  n2 <- floor((budget - n1 * unit_costs[1]) / unit_costs[2])
  # Correct floating-point floor error, then enforce the original cap.
  cost <- function(n2) n1 * unit_costs[1] + n2 * unit_costs[2]
  if (n2 >= 0 && cost(n2) > budget) n2 <- n2 - 1L
  if (cost(n2 + 1L) <= budget) n2 <- n2 + 1L
  if (n2 < 0 || cost(n2) > budget)
    return(list(n2 = NA_integer_, cost_used = NA_real_))
  list(n2 = n2, cost_used = cost(n2))
}