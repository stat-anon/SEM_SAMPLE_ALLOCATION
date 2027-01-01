############  User-facing planning functions  ############################


#' Fixed-budget sample allocation for two-group MGSEM
#'
#' Maximizes analytical power subject to c1*n1 + c2*n2 <= budget.
#' Returns the selected allocation in $best and all evaluated allocations in $all.

plan_fixed_budget <- function(model_pop_list, model_ana_list,
                              budget, unit_costs = c(1, 1), alpha = .05,
                              n1_range = c(20, 2000),
                              search = c("adaptive", "exhaustive"),
                              step_sizes = c(200, 50, 10, 3, 1),
                              show_progress = TRUE) {
  .validate_planning_inputs(model_pop_list, model_ana_list, unit_costs, n1_range, alpha)
  if (!is.finite(budget) || budget <= 0) stop("budget must be positive.")
  search <- match.arg(search)
  pop <- prepare_pop_models(model_pop_list)
  out <- if (search == "adaptive") {
    adaptive_step_max_power(n1_range, step_sizes, pop, model_ana_list,
                            unit_costs, budget, alpha, show_progress)
  } else {
    grid_search_max_power(seq.int(n1_range[1], n1_range[2]), pop, model_ana_list,
                          unit_costs, budget, alpha, show_progress)
  }
  out$planning <- "fixed_budget"
  out$settings <- list(budget = budget, unit_costs = unit_costs, alpha = alpha,
                       n1_range = n1_range, search = search, step_sizes = step_sizes)
  out
}


#' Target-power sample allocation for two-group MGSEM
#'
#' Minimizes c1*n1 + c2*n2 subject to analytical power >= target_power.
#' Returns the selected allocation in $best and all evaluated allocations in $all.
plan_target_power <- function(model_pop_list, model_ana_list,
                              target_power = .80, unit_costs = c(1, 1), alpha = .05,
                              n1_range = c(20, 2000),
                              search = c("adaptive", "exhaustive"),
                              step_sizes = c(200, 50, 10, 3, 1),
                              show_progress = TRUE) {
  .validate_planning_inputs(model_pop_list, model_ana_list, unit_costs, n1_range, alpha)
  if (!is.finite(target_power) || target_power <= 0 || target_power >= 1)
    stop("target_power must lie between 0 and 1.")
  search <- match.arg(search)
  pop <- prepare_pop_models(model_pop_list)
  out <- if (search == "adaptive") {
    adaptive_step_min_cost(pop, model_ana_list, unit_costs, target_power,
                           alpha, n1_range, step_sizes, show_progress)
  } else {
    grid_search_min_cost(seq.int(n1_range[1], n1_range[2]), pop, model_ana_list,
                         unit_costs, target_power, alpha, show_progress = show_progress)
  }
  out$planning <- "target_power"
  out$settings <- list(target_power = target_power, unit_costs = unit_costs, alpha = alpha,
                       n1_range = n1_range, search = search, step_sizes = step_sizes)
  out
}