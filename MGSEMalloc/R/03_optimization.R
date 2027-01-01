############  Optimization engine  #######################################
# Search over feasible Group 1 sample sizes and retain the best allocation.


# Internal helper: choose the minimum-cost feasible allocation.
find_best_min_cost <- function(df) {
  if (!nrow(df)) return(df)
  ok <- is.finite(df$cost_used) & !is.na(df$power)
  if (!any(ok)) return(df[0, , drop = FALSE])
  x <- df[ok, , drop = FALSE]
  x[order(x$cost_used, -x$power, seq_len(nrow(x)))[1], , drop = FALSE]
}


# Internal helper: choose the maximum-power feasible allocation.
find_best_max_power <- function(df) {
  if (!nrow(df)) return(df)
  ok <- is.finite(df$cost_used) & !is.na(df$power)
  if (!any(ok)) return(df[0, , drop = FALSE])
  x <- df[ok, , drop = FALSE]
  x[order(-x$power, x$cost_used, seq_len(nrow(x)))[1], , drop = FALSE]
}


# Internal grid evaluator for fixed-budget planning.
grid_search_max_power <- function(n1s, model_pop_list, model_ana_list,
                                  unit_costs = c(1, 1), budget = 1000,
                                  alpha = .05, show_progress = FALSE,
                                  progress_callback = NULL) {
  results <- data.frame(n1 = as.integer(n1s), n2 = NA_integer_,
                        cost_used = NA_real_, power = NA_real_)
  pb <- if (show_progress && is.null(progress_callback))
    progress::progress_bar$new(total = length(n1s), format = " grid [:bar] :percent") else NULL


  for (i in seq_along(n1s)) {
    n1 <- as.integer(n1s[i])
    b <- find_n2_given_budget(n1, unit_costs, budget)
    p <- if (!is.na(b$n2) && b$n2 >= 1L &&
             is.finite(b$cost_used) && b$cost_used <= budget)
      power_MGSEM(model_pop_list, model_ana_list, c(n1, b$n2), alpha) else NA_real_
    results[i, ] <- c(n1, b$n2, b$cost_used, p)
    if (!is.null(progress_callback)) progress_callback() else if (!is.null(pb)) pb$tick()
  }
  list(all = results, best = find_best_max_power(results))
}


# Internal grid evaluator for target-power planning.
grid_search_min_cost <- function(n1s, model_pop_list, model_ana_list,
                                 unit_costs = c(1, 1), target_power = .80,
                                 alpha = .05, warm_start_n2 = NULL,
                                 n2min_start = 20L, n2max_start = 10000L,
                                 show_progress = FALSE,
                                 progress_callback = NULL) {
  n1s <- sort(unique(as.integer(n1s)))
  last_n2 <- warm_start_n2
  rows <- vector("list", length(n1s))
  pb <- if (show_progress && is.null(progress_callback))
    progress::progress_bar$new(total = length(n1s), format = " grid [:bar] :percent") else NULL


  for (i in seq_along(n1s)) {
    n1 <- n1s[i]
    if (is.null(last_n2)) {
      lo <- n2min_start; hi <- n2max_start
    } else {
      lo <- max(1L, floor(last_n2 * .6))
      hi <- max(lo + 1L, ceiling(last_n2 * 1.4))
    }
    z <- find_n2_given_power(model_pop_list, model_ana_list, n1,
                             n2min = lo, n2max = hi,
                             alpha = alpha, target_power = target_power)
    if (identical(z$status, "ok") && is.finite(z$power) && z$power >= target_power) {
      last_n2 <- z$n2
      rows[[i]] <- data.frame(n1 = n1, n2 = z$n2, power = z$power,
                              cost_used = n1 * unit_costs[1] + z$n2 * unit_costs[2])
    } else {
      rows[[i]] <- data.frame(n1 = n1, n2 = NA_integer_, power = NA_real_, cost_used = NA_real_)
    }
    if (!is.null(progress_callback)) progress_callback() else if (!is.null(pb)) pb$tick()
  }
  all_df <- do.call(rbind, rows)
  list(all = all_df, best = find_best_min_cost(all_df), warm_start_n2 = last_n2)
}


# Internal adaptive search for fixed-budget planning.
adaptive_step_max_power <- function(initial_range, step_sizes,
                                    model_pop_list, model_ana_list,
                                    unit_costs = c(1, 1), budget = 1000,
                                    alpha = .05, show_progress = TRUE) {
  initial_range <- as.integer(initial_range)
  steps <- sort(unique(as.integer(step_sizes)), decreasing = TRUE)
  if (tail(steps, 1) != 1L) steps <- c(steps, 1L)
  all_results <- data.frame()
  tried <- integer()
  lo <- initial_range[1]; hi <- initial_range[2]


  # Refine the search around the current best n1 as the step size decreases.
  for (step in steps) {
    n1s <- setdiff(seq(lo, hi, by = step), tried)
    if (!length(n1s)) next
    pb <- if (show_progress) progress::progress_bar$new(
      total = length(n1s), format = sprintf(" fixed-budget step=%d [:bar] :percent", step)) else NULL
    z <- grid_search_max_power(n1s, model_pop_list, model_ana_list,
                               unit_costs, budget, alpha,
                               progress_callback = if (!is.null(pb)) function() pb$tick() else NULL)
    all_results <- dplyr::bind_rows(all_results, z$all) |>
      dplyr::distinct(n1, .keep_all = TRUE)
    tried <- c(tried, n1s)
    best <- find_best_max_power(all_results)
    if (nrow(best)) {
      lo <- max(initial_range[1], best$n1 - step)
      hi <- min(initial_range[2], best$n1 + step)
    } else {
      # No valid candidate yet: retain the full search range rather than
      # centering the next refinement step on an arbitrary invalid row.
      lo <- initial_range[1]
      hi <- initial_range[2]
    }
  }
  list(all = dplyr::arrange(all_results, n1), best = find_best_max_power(all_results))
}


# Internal adaptive search for target-power planning.
adaptive_step_min_cost <- function(model_pop_list, model_ana_list,
                                   unit_costs = c(1, 1), target_power = .80,
                                   alpha = .05, initial_range = c(100, 1000),
                                   step_sizes = c(100, 30, 10, 3, 1),
                                   show_progress = TRUE) {
  initial_range <- as.integer(initial_range)
  steps <- sort(unique(as.integer(step_sizes)), decreasing = TRUE)
  if (tail(steps, 1) != 1L) steps <- c(steps, 1L)
  all_results <- data.frame()
  tried <- integer(); warm_n2 <- NULL
  lo <- initial_range[1]; hi <- initial_range[2]


  for (step in steps) {
    n1s <- setdiff(seq(lo, hi, by = step), tried)
    if (!length(n1s)) next
    pb <- if (show_progress) progress::progress_bar$new(
      total = length(n1s), format = sprintf(" target-power step=%d [:bar] :percent", step)) else NULL
    z <- grid_search_min_cost(n1s, model_pop_list, model_ana_list,
                              unit_costs, target_power, alpha,
                              warm_start_n2 = warm_n2,
                              progress_callback = if (!is.null(pb)) function() pb$tick() else NULL)
    all_results <- dplyr::bind_rows(all_results, z$all) |>
      dplyr::distinct(n1, .keep_all = TRUE)
    tried <- c(tried, n1s); warm_n2 <- z$warm_start_n2
    best <- find_best_min_cost(all_results)
    if (nrow(best)) {
      lo <- max(initial_range[1], best$n1 - step)
      hi <- min(initial_range[2], best$n1 + step)
    } else {
      # No feasible candidate yet: retain the full search range rather than
      # centering the next refinement step on an arbitrary invalid row.
      lo <- initial_range[1]
      hi <- initial_range[2]
    }
  }
  list(all = dplyr::arrange(all_results, n1), best = find_best_min_cost(all_results))
}