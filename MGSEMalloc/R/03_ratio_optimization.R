# Phase 2: two-group allocation using population-scaled discrepancy.
# Independent of the original adaptive and exhaustive routines.
# A continuous proportion is evaluated on an integer reference grid.
# Requires 00_validation.R and 01_power_engine.R.

.ratio_costs <- function(unit_costs) {
  if (!is.numeric(unit_costs) || length(unit_costs) != 2L ||
      any(!is.finite(unit_costs)) || any(unit_costs <= 0))
    stop("unit_costs must contain two finite positive values.", call. = FALSE)
  as.numeric(unit_costs)
}

# Optimize eta(w) = DeltaF(w) / (c'w), w=(w1,1-w1).
# Grid + bracketed scalar optimization; the finite reference resolution
# makes this an approximation, not a certificate of global optimality.
# The domain excludes zero group weights. Its endpoints are evaluated.
optimize_ratio_2group <- function(model_pop_list, model_ana_list,
                                  unit_costs = c(1, 1),
                                  w1_range = c(.01, .99),
                                  N_ref = 100000L, grid_n = 21L,
                                  rel_tol = 1e-8, iter_max = 2000,
                                  show_progress = FALSE) {
  .validate_population_specifications(model_pop_list)
  .validate_analysis_models(model_ana_list)
  if (length(model_pop_list) != 2L)
    stop("This ratio solver is for two groups.", call. = FALSE)
  cst <- .ratio_costs(unit_costs)
  if (!is.numeric(w1_range) || length(w1_range) != 2L ||
      any(!is.finite(w1_range)) || w1_range[1] <= 0 ||
      w1_range[2] >= 1 || w1_range[2] <= w1_range[1])
    stop("w1_range must be an increasing interval within (0,1).", call. = FALSE)
  if (!is.numeric(N_ref) || length(N_ref) != 1L || !is.finite(N_ref) ||
      N_ref != floor(N_ref) || N_ref < 4 || N_ref > .Machine$integer.max)
    stop("N_ref must be a feasible positive integer.", call. = FALSE)
  if (!is.numeric(grid_n) || length(grid_n) != 1L || !is.finite(grid_n) ||
      grid_n != floor(grid_n) || grid_n < 3)
    stop("grid_n must be an integer >= 3.", call. = FALSE)
  # Work with feasible integer reference indices so the actual proportion
  # never falls outside the user's specified domain.
  lo <- max(2, ceiling(N_ref * w1_range[1] - 1e-9))
  hi <- min(N_ref - 2, floor(N_ref * w1_range[2] + 1e-9))
  if (hi <= lo) stop("Increase N_ref or widen w1_range.", call. = FALSE)
  pop <- prepare_pop_models(model_pop_list)
  cache <- new.env(parent = emptyenv())
  rows <- list()
  common_df <- NULL

  objective <- function(k) {
    i <- max(lo, min(hi, round(k)))
    key <- as.character(i)
    if (exists(key, envir = cache, inherits = FALSE))
      return(get(key, envir = cache, inherits = FALSE))
    n <- c(i, N_ref - i)
    w <- n / N_ref
    z <- ncp_MGSEM(pop, model_ana_list, n, rel_tol = rel_tol, iter_max = iter_max)
    if (z$status != "ok")
      stop(sprintf("Reference fit failed at w1=%.8f (%s): %s",
                   w[1], z$status, z$message), call. = FALSE)
    if (is.null(common_df)) common_df <<- z$df
    if (z$df != common_df)
      stop("LRT degrees of freedom changed across allocations.", call. = FALSE)
    eta <- z$deltaF / sum(cst * w)
    if (!is.finite(eta) || eta < 0)
      stop("Invalid NCP per unit cost.", call. = FALSE)
    rows[[length(rows) + 1L]] <<- data.frame(
      n1_ref = n[1], n2_ref = n[2], w1 = w[1], w2 = w[2],
      deltaF = z$deltaF, eta = eta, df = z$df, F_H1 = z$F_H1)
    assign(key, eta, envir = cache)
    if (show_progress)
      cat(sprintf("Ratio eval %d: w1=%.6f eta=%.9g\n", length(rows), w[1], eta))
    eta
  }

  grid <- sort(unique(round(seq(lo, hi, length.out = grid_n))))
  vals <- vapply(grid, objective, numeric(1))
  # Local maxima on coarse grid. Always refine the best coarse interval;
  # flat adjacent maxima are represented by the first member of each run.
  peaks <- which(vals >= c(-Inf, head(vals, -1)) &
                   vals >= c(tail(vals, -1), -Inf))
  if (length(peaks) > 1L) {
    peaks <- peaks[c(TRUE, diff(peaks) > 1L)]
  }
  peaks <- sort(unique(c(peaks, which.max(vals))))
  for (j in peaks) {
    a <- grid[max(1L, j - 1L)]
    b <- grid[min(length(grid), j + 1L)]
    if (b > a) {
      op <- stats::optimize(objective, interval = c(a, b),
                            maximum = TRUE, tol = .25)
      # Optimize sees a rounded staircase; explicitly examine adjacent
      # reference indices rather than reporting an unevaluated point.
      for (k in seq(max(a, round(op$maximum) - 3),
                    min(b, round(op$maximum) + 3))) objective(k)
    }
  }
  all <- do.call(rbind, rows)
  all <- all[order(all$w1), , drop = FALSE]
  best <- all[which.max(all$eta), , drop = FALSE]
  rownames(best) <- NULL
  profile <- all[match(grid, all$n1_ref), , drop = FALSE]
  # Numerical flatness and boundary flags are diagnostics, not proof.
  local <- if (nrow(profile) >= 3L) diff(sign(diff(profile$eta))) else numeric()
  list(best = best, all = all, profile = profile, unit_costs = cst,
       N_ref = N_ref, domain = c(lo, hi) / N_ref,
       diagnostics = list(evaluations = nrow(all),
                          coarse_peaks = length(peaks),
                          coarse_nonunimodal = any(local > 0),
                          boundary = best$n1_ref %in% c(lo, hi),
                          H1_max_F = max(abs(all$F_H1)),
                          reference_step = 1 / N_ref,
                          global_optimality_certified = FALSE))
}

# Derive both continuous planning problems from the SAME ratio result.
# Absolute group sample constraints and integrality are not imposed here.
continuous_allocation_2group <- function(ratio, budget = NULL,
                                         target_power = NULL, alpha = .05) {
  .validate_alpha(alpha)
  if (is.null(budget) == is.null(target_power))
    stop("Specify exactly one of budget and target_power.", call. = FALSE)
  cst <- .ratio_costs(ratio$unit_costs)
  r <- ratio$best
  if (!is.data.frame(r) || nrow(r) != 1L ||
      !is.finite(r$eta) || r$eta < 0)
    stop("Invalid optimize_ratio_2group result.", call. = FALSE)
  w <- c(r$w1, r$w2)
  if (!is.null(budget)) {
    if (!is.numeric(budget) || length(budget) != 1L ||
        !is.finite(budget) || budget <= 0)
      stop("budget must be a finite positive scalar.", call. = FALSE)
    cost <- budget
    ncp <- cost * r$eta
    target <- NA_real_
    problem <- "fixed_budget"
  } else {
    ncp <- ncp_from_power(target_power, r$df, alpha)
    if (ncp > 0 && r$eta <= 0)
      stop("No positive discrepancy in the searched ratio domain.", call. = FALSE)
    cost <- if (ncp == 0) 0 else ncp / r$eta
    target <- target_power
    problem <- "target_power"
  }
  N <- cost / sum(cst * w)
  list(problem = problem, n = N * w, N = N, w = w,
       cost = cost, ncp = ncp, power = power_from_ncp(ncp, r$df, alpha),
       target_power = target, df = r$df, alpha = alpha,
       unit_costs = cst, eta = r$eta, deltaF = r$deltaF,
       N_ref = ratio$N_ref,
       reference_boundary = ratio$diagnostics$boundary)
}

# Evaluate actual integer designs around a continuous candidate.
# No monotonicity of either sample size is assumed: both are varied.
# Every candidate is re-fitted at its ACTUAL integer sample sizes.
# A bounded search is not a certificate of global integer optimality.
# If absolute minimum sample sizes bind at the continuous candidate,
# recenter at the budget-feasible lower bound (if possible) and flag
# that the lower-bound-constrained continuous problem was not solved.
refine_integer_2group <- function(model_pop_list, model_ana_list,
                                   continuous, min_n = c(2L, 2L),
                                   radius = 3L, max_radius = 12L,
                                   rel_tol = 1e-8, iter_max = 2000,
                                   show_progress = FALSE,
                                   n1_range = NULL) {
  .validate_population_specifications(model_pop_list)
  .validate_analysis_models(model_ana_list)
  if (length(model_pop_list) != 2L)
    stop("This integer refinement is for two groups.", call. = FALSE)
  if (!is.numeric(min_n) || length(min_n) != 2L ||
      any(!is.finite(min_n)) || any(min_n != floor(min_n)) || any(min_n < 2))
    stop("min_n must contain two integers >= 2.", call. = FALSE)
  if (is.null(n1_range)) n1_range <- c(min_n[1], Inf)
  if (!is.numeric(n1_range) || length(n1_range) != 2L ||
      anyNA(n1_range) || !is.finite(n1_range[1]) || n1_range[1] < 1 ||
      n1_range[2] < n1_range[1] ||
      any(n1_range[is.finite(n1_range)] != floor(n1_range[is.finite(n1_range)])))
    stop("n1_range must be an inclusive integer interval.", call. = FALSE)
  min_n[1] <- max(min_n[1], n1_range[1])
  if (min_n[1] > n1_range[2])
    stop("No feasible group-1 sample size.", call. = FALSE)
  if (!is.numeric(radius) || length(radius) != 1L || !is.finite(radius) ||
      radius < 1 || radius != floor(radius) ||
      !is.numeric(max_radius) || length(max_radius) != 1L ||
      !is.finite(max_radius) || max_radius < radius ||
      max_radius != floor(max_radius))
    stop("Require integer 1 <= radius <= max_radius.", call. = FALSE)
  cst <- .ratio_costs(continuous$unit_costs)
  alpha <- continuous$alpha
  .validate_alpha(alpha)
  budget_mode <- identical(continuous$problem, "fixed_budget")
  if (!budget_mode && !identical(continuous$problem, "target_power"))
    stop("Unknown continuous planning problem.", call. = FALSE)
  target <- continuous$target_power
  center <- continuous$n
  if (length(center) != 2L || any(!is.finite(center)) || any(center < 0))
    stop("Invalid continuous sample sizes.", call. = FALSE)
  bound_active <- any(center < min_n) || center[1] > n1_range[2]
  if (budget_mode) {
    budget <- continuous$cost
    if (budget < sum(cst * min_n))
      stop("Budget cannot cover the minimum group sizes.", call. = FALSE)
    if (bound_active) {
      # Clamp n1 to the budget-feasible continuous interval and use the
      # remaining budget for n2; this is a search seed, not a solved optimum.
      center[1] <- max(min_n[1],
                       min(center[1], n1_range[2], (budget - cst[2]*min_n[2])/cst[1]))
      center[2] <- (budget - cst[1]*center[1])/cst[2]
    }
  } else {
    center <- pmax(center, min_n)
    center[1] <- min(center[1], n1_range[2])
  }
  pop <- prepare_pop_models(model_pop_list)
  cache <- new.env(parent = emptyenv())
  rows <- list()
  eval_one <- function(n1, n2) {
    cost <- sum(cst * c(n1,n2))
    if (budget_mode && cost > budget) return(invisible(NULL))
    key <- paste(n1, n2, sep = ":")
    if (exists(key, envir = cache, inherits = FALSE)) return(invisible(NULL))
    z <- ncp_MGSEM(pop, model_ana_list, c(n1,n2), rel_tol = rel_tol, iter_max = iter_max)
    same_df <- z$status == "ok" && z$df == continuous$df
    p <- if (same_df) power_from_ncp(z$ncp, z$df, alpha) else NA_real_
    feasible <- same_df && (budget_mode || p >= target)
    status <- if (z$status == "ok" && !same_df) "df_mismatch" else z$status
    rows[[length(rows) + 1L]] <<- data.frame(
      n1=n1, n2=n2, cost_used=cost, power=p, ncp=z$ncp,
      df=z$df, feasible=feasible, fit_status=status, message=z$message)
    assign(key, TRUE, envir = cache)
    invisible(NULL)
  }
  rad <- radius
  repeat {
    low <- pmax(min_n, floor(center) - rad)
    high <- pmax(min_n, ceiling(center) + rad)
    high[1] <- min(high[1], n1_range[2])
    for (n1 in seq(low[1], high[1])) for (n2 in seq(low[2], high[2]))
      eval_one(n1, n2)
    all <- if (length(rows)) do.call(rbind, rows) else data.frame()
    good <- if (nrow(all)) all[all$feasible, , drop = FALSE] else all
    if (nrow(good)) {
      # Rank by NCP in the budget problem, since power can round to 1.
      ix <- if (budget_mode) order(-good$ncp, good$cost_used, good$n1) else
        order(good$cost_used, -good$ncp, good$n1)
      best <- good[ix[1L], , drop = FALSE]
      bn <- c(best$n1, best$n2)
      edge <- any(bn >= high & c(high[1] < n1_range[2], TRUE)) ||
        any(bn <= low & low > min_n)
    } else {
      best <- good
      edge <- TRUE
    }
    if (show_progress)
      cat(sprintf("Integer radius=%d: %d fits, %d feasible\n", rad, nrow(all), nrow(good)))
    if ((!edge && nrow(best)) || rad >= max_radius) break
    rad <- min(max_radius, 2L * rad)
  }
  if (nrow(all)) all <- all[order(all$n1, all$n2), , drop = FALSE]
  failed <- if (nrow(all)) sum(all$fit_status != "ok") else 0L
  status <- if (!nrow(best)) "no_feasible_candidate_in_window" else
    if (edge || failed > 0 || bound_active) "review" else "local_solution"
  list(best = best, all = all, continuous = continuous,
       diagnostics = list(status = status, evaluations = nrow(all),
                          failed_fits = failed, final_radius = rad,
                          artificial_window_edge = edge,
                          min_n_active_in_continuous = bound_active,
                          min_n = min_n, n1_range = n1_range, search_center = center,
                          global_optimality_certified = FALSE))
}
