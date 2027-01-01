############  Internal validation  #######################################
# Input checks used by the power and planning functions.
# These functions validate model syntax, population moments, sample sizes, and planning arguments.


.validate_population_model <- function(model_text, group = NULL) {
  label <- if (is.null(group)) "Population model" else paste0("Population model for Group ", group)
  if (!is.character(model_text) || length(model_text) != 1L || !nzchar(trimws(model_text)))
    stop(label, " must be a non-empty lavaan model string.", call. = FALSE)


  pt <- tryCatch(
    lavaan::lavaanify(model_text, meanstructure = TRUE, fixed.x = FALSE, auto = TRUE),
    error = function(e) stop(label, " cannot be parsed by lavaan: ", conditionMessage(e), call. = FALSE)
  )
  free <- pt[pt$free > 0L, , drop = FALSE]
  if (nrow(free)) {
    term <- paste0(free$lhs, " ", free$op, " ", free$rhs)
    term <- unique(term)
    stop(label, " contains free parameter(s). All population parameters must be assigned numerical values.\n",
         "Please check: ", paste(term, collapse = ", "), call. = FALSE)
  }
  invisible(TRUE)
}


# Validate population specifications for two or more groups.
.validate_population_specifications <- function(model_pop_list) {
  if (!is.list(model_pop_list) || length(model_pop_list) < 2L)
    stop("model_pop_list must contain at least two group specifications.", call. = FALSE)


  for (i in seq_along(model_pop_list)) {
    pop <- model_pop_list[[i]]
    if (!is.list(pop))
      stop("model_pop_list[[", i, "]] must be a list.", call. = FALSE)


    has_moments <- !is.null(pop$mean) && !is.null(pop$cov)
    has_model <- !is.null(pop$model)
    if (!has_moments && !has_model)
      stop("model_pop_list[[", i, "]] must provide either both 'mean' and 'cov', or a fully specified 'model'.", call. = FALSE)


    if (has_model && !has_moments) .validate_population_model(pop$model, i)
    if (has_moments) .validate_population_moments(pop$mean, pop$cov, i)
  }
  invisible(TRUE)
}


# Validate directly supplied population means and covariance matrices.
.validate_population_moments <- function(mean, cov, group = NULL) {
  label <- if (is.null(group)) "Population moments" else paste0("Population moments for Group ", group)
  if (!is.numeric(mean) || !length(mean) || any(!is.finite(mean)))
    stop(label, ": mean must be a finite numeric vector.", call. = FALSE)
  if (!is.matrix(cov) || !is.numeric(cov) || nrow(cov) != ncol(cov) ||
      nrow(cov) != length(mean) || any(!is.finite(cov)))
    stop(label, ": covariance matrix must be finite, square, and match the mean vector.", call. = FALSE)
  if (!isTRUE(all.equal(cov, t(cov), tolerance = 1e-8)))
    stop(label, ": covariance matrix must be symmetric.", call. = FALSE)
  if (min(eigen(cov, symmetric = TRUE, only.values = TRUE)$values) <= 0)
    stop(label, ": covariance matrix must be positive definite.", call. = FALSE)
  invisible(TRUE)
}


# Validate the H0 and H1 analysis-model specifications.
.validate_analysis_models <- function(model_ana_list) {
  if (!is.list(model_ana_list) || length(model_ana_list) != 2L)
    stop("model_ana_list must contain exactly two models: H0 and H1.", call. = FALSE)
  ok <- vapply(model_ana_list, function(x) is.character(x) && length(x) == 1L && nzchar(trimws(x)), logical(1))
  if (!all(ok)) stop("H0 and H1 must be non-empty lavaan model strings.", call. = FALSE)
  invisible(TRUE)
}


# Require positive integer sample sizes and one value per population group.
.validate_sample_sizes <- function(n, groups = NULL) {
  if (!is.numeric(n) || length(n) < 2L || any(!is.finite(n)) ||
      any(n <= 0) || any(n != floor(n)))
    stop("n must contain positive integer sample sizes for at least two groups.", call. = FALSE)
  if (!is.null(groups) && length(n) != groups)
    stop("Length of n must equal the number of population groups.", call. = FALSE)
  invisible(TRUE)
}

# Zero weights do not define the same full multigroup LRT.
.validate_allocation_weights <- function(w, groups, sum_tol = 1e-8) {
  if (!is.numeric(w) || length(w) != groups || any(!is.finite(w)) ||
      any(w <= 0) || abs(sum(w) - 1) > sum_tol)
    stop("w must contain strictly positive group proportions summing to 1.", call. = FALSE)
  invisible(TRUE)
}

# Require a conventional probability value for the Type I error rate.
.validate_alpha <- function(alpha) {
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) || alpha <= 0 || alpha >= 1)
    stop("alpha must lie between 0 and 1.", call. = FALSE)
  invisible(TRUE)
}


# Validate inputs shared by the user-facing planning functions.
.validate_planning_inputs <- function(model_pop_list, model_ana_list, unit_costs, n1_range, alpha = .05) {
  .validate_population_specifications(model_pop_list)
  .validate_analysis_models(model_ana_list)
  .validate_alpha(alpha)
  # Phase 1: the original planning solver still requires two groups.
  if (length(model_pop_list) != 2L)
    stop("The current planning search is limited to two groups; the power engine supports more groups.", call. = FALSE)
  if (length(unit_costs) != 2L || any(!is.finite(unit_costs)) || any(unit_costs <= 0))
    stop("unit_costs must contain two positive values.", call. = FALSE)
  if (length(n1_range) != 2L || any(!is.finite(n1_range)) ||
      n1_range[1] < 1 || n1_range[2] <= n1_range[1])
    stop("n1_range must be c(min, max) with 1 <= min < max.", call. = FALSE)
  invisible(TRUE)
}
