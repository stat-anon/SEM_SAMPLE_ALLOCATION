############  Power engine  #######################################


# ============================================================
# Population generator (SEM → population moments Σ, μ)
# Purpose: derive the implied population covariance and mean from
#   a specified lavaan model—inputs for LRT-based, parameter-specification
#   power analysis in two-group SEM.
# Note: expands lavaan’s lower-triangular storage to a full, named Σ.
# ============================================================

# Convert lavaan-style row-wise lower-triangular storage to a full symmetric matrix.
# For example, c(1, 2, 3, 4, 5, 6) represents rows
# (1), (2, 3), and (4, 5, 6) of the lower triangle.
lower2full <- function(x) {
  p <- (sqrt(8 * length(x) + 1) - 1) / 2

  if (p != floor(p)) {
    stop("Length of x is not a valid lower-triangular matrix size.", call. = FALSE)
  }

  p <- as.integer(p)
  M <- matrix(0, p, p)

  k <- 1L
  for (i in seq_len(p)) {
    for (j in seq_len(i)) {
      M[i, j] <- x[k]
      M[j, i] <- x[k]
      k <- k + 1L
    }
  }

  M
}


extract_pop_model <- function(model_text, group = NULL) {
  .validate_population_model(model_text, group)
  fit <- tryCatch(
    sem(model_text, sample.nobs = 10000, meanstructure = TRUE),
    error = function(e) stop("Failed to generate population moments",
                             if (!is.null(group)) paste0(" for Group ", group) else "",
                             ": ", conditionMessage(e), call. = FALSE)
  )
  cov_mat <- fitted(fit)$cov
  mean_vec <- fitted(fit)$mean


  # Handle lavaan's lower-triangular storage
  if (is.vector(cov_mat)) {
    cov_mat <- lower2full(cov_mat)
    varnames <- names(mean_vec)
    dimnames(cov_mat) <- list(varnames, varnames)
  }
  list(cov = cov_mat, mean = mean_vec)
}




# Convert model-text population specifications to reusable population moments.
prepare_pop_models <- function(model_pop_list) {
  .validate_population_specifications(model_pop_list)
  lapply(seq_along(model_pop_list), function(i) {
    pop <- model_pop_list[[i]]
    if (is.null(pop$mean) || is.null(pop$cov)) {
      if (is.null(pop$model)) stop("model_pop_list[[", i, "]] missing 'mean/cov' and 'model'")
      stat <- extract_pop_model(pop$model, i)
      pop$mean <- stat$mean
      pop$cov  <- stat$cov
      pop$model <- NULL  # model is no longer needed after this point
    }
    pop
  })
}



# ============================================================
# LRT-based power engine for two-group SEM (nested models)
# Purpose: given population moments (Σ, μ) per group and two analysis
#   models (null with cross-group constraints vs. alternative), compute
#   a priori power at level α via the noncentral χ² from lavTestLRT.
# Notes: builds Σ/μ from model text if missing; returns NA on fit errors.
# ============================================================




power_MGSEM <- function(model_pop_list, model_ana_list, n, alpha = .05,
                        rel_tol = 1e-4, iter_max = 2000) {
  .validate_population_specifications(model_pop_list)
  .validate_analysis_models(model_ana_list)
  .validate_sample_sizes(n)
  .validate_alpha(alpha)
  model_pop_list <- prepare_pop_models(model_pop_list)

  # Extract group-specific moments for fitting the analysis models.
  means <- lapply(model_pop_list, `[[`, "mean")
  covs  <- lapply(model_pop_list, `[[`, "cov")

  # Lighter control settings: extremely strict convergence is unnecessary
  lav_control <- list(rel.tol = rel_tol, iter.max = iter_max)

  # Use lighter settings for both H0 and H1: no SEs or unnecessary information-matrix calculations
  fit_1 <- tryCatch(
    sem(
      model         = model_ana_list[[1]],
      sample.cov    = covs,
      sample.mean   = means,
      sample.nobs   = n,
      meanstructure = TRUE,
      se            = "none",         # do not compute standard errors
      information   = "expected",     # no need to use observed/first-order information
      test          = "standard",     # standard chi-square test is sufficient
      control       = lav_control,
      do.fit        = TRUE
    ),
    error = function(e) e
  )


  fit_2 <- tryCatch(
    sem(
      model         = model_ana_list[[2]],
      sample.cov    = covs,
      sample.mean   = means,
      sample.nobs   = n,
      meanstructure = TRUE,
      se            = "none",
      information   = "expected",
      test          = "standard",
      control       = lav_control,
      do.fit        = TRUE
    ),
    error = function(e) e
  )

  if (inherits(fit_1, "error") || inherits(fit_2, "error")) return(NA_real_)


  # Compare H0 and H1 to obtain the noncentrality parameter and df difference.
  lrt <- lavTestLRT(fit_1, fit_2)


  # The lavaan LRT difference statistics are typically in row 2, using columns "Chisq diff" and "Df diff"
  ncp     <- lrt[2, "Chisq diff"]
  df_diff <- lrt[2, "Df diff"]

  # Convert the noncentral chi-square distribution to achieved power.
  1 - pchisq(qchisq(1 - alpha, df_diff), df = df_diff, ncp = ncp)
}