############  Power engine  #######################################


# ============================================================
# Population generator (SEM → population moments Σ, μ)
# Purpose: derive the implied population covariance and mean from
#   a specified lavaan model—inputs for LRT-based, parameter-specification
#   power analysis in two or more groups.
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
    lavaan::sem(model_text, sample.nobs = 10000, meanstructure = TRUE),
    error = function(e) stop("Failed to generate population moments",
                             if (!is.null(group)) paste0(" for Group ", group) else "",
                             ": ", conditionMessage(e), call. = FALSE)
  )
  # lavaan uses an S4 fitted object; avoid stats::fitted() S3 dispatch.
  implied <- lavaan::lavInspect(fit, "implied")
  cov_mat <- implied$cov
  mean_vec <- implied$mean
  if (is.null(cov_mat) || is.null(mean_vec)) {
    stop("lavaan did not return the implied covariance and mean",
         if (!is.null(group)) paste0(" for Group ", group) else "",
         ".", call. = FALSE)
  }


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





# Use the covariance rescaling convention of the original analysis.
# The LRT is normal-theory ML; H0 and H1 must be nested.

power_from_ncp <- function(ncp, df, alpha = .05) {
  .validate_alpha(alpha)
  if (!is.numeric(ncp) || !length(ncp) || any(!is.finite(ncp)) || any(ncp < 0))
    stop("ncp must contain finite nonnegative values.", call. = FALSE)
  if (!is.numeric(df) || length(df) != 1L || !is.finite(df) || df <= 0)
    stop("df must be a finite positive scalar.", call. = FALSE)
  stats::pchisq(stats::qchisq(1 - alpha, df), df = df, ncp = ncp,
                lower.tail = FALSE)
}

# A target <= alpha is already met at NCP = 0.
ncp_from_power <- function(target_power, df, alpha = .05,
                           tol = 1e-9, max_ncp = 1e6) {
  .validate_alpha(alpha)
  if (!is.numeric(target_power) || length(target_power) != 1L ||
      !is.finite(target_power) || target_power <= 0 || target_power >= 1)
    stop("target_power must lie strictly between 0 and 1.", call. = FALSE)
  if (!is.numeric(tol) || length(tol) != 1L || !is.finite(tol) || tol <= 0 ||
      !is.numeric(max_ncp) || length(max_ncp) != 1L ||
      !is.finite(max_ncp) || max_ncp <= 0)
    stop("tol and max_ncp must be positive finite scalars.", call. = FALSE)
  power_from_ncp(0, df, alpha)
  if (target_power <= alpha) return(0)
  f <- function(x) power_from_ncp(x, df, alpha) - target_power
  hi <- min(1, max_ncp)
  while (f(hi) < 0 && hi < max_ncp) hi <- min(2 * hi, max_ncp)
  if (!is.finite(f(hi)) || f(hi) < 0)
    stop("No NCP bracket found below max_ncp.", call. = FALSE)
  stats::uniroot(f, interval = c(0, hi), tol = tol)$root
}

# A failed fit must not be mistaken for a valid zero-discrepancy design.
.ncp_failure <- function(n, status, message) {
  list(status = status, message = message, n = n, N = sum(n),
       w = n / sum(n), ncp = NA_real_, df = NA_real_,
       deltaF = NA_real_, F_H0 = NA_real_, F_H1 = NA_real_)
}

# Fit the nested models using the original lavaan covariance rescaling.
ncp_MGSEM <- function(model_pop_list, model_ana_list, n,
                     rel_tol = 1e-4, iter_max = 2000) {
  .validate_population_specifications(model_pop_list)
  .validate_analysis_models(model_ana_list)
  .validate_sample_sizes(n, length(model_pop_list))
  if (!is.numeric(rel_tol) || length(rel_tol) != 1L ||
      !is.finite(rel_tol) || rel_tol <= 0 ||
      !is.numeric(iter_max) || length(iter_max) != 1L ||
      !is.finite(iter_max) || iter_max <= 0)
    stop("rel_tol and iter_max must be positive finite scalars.", call. = FALSE)
  pop <- prepare_pop_models(model_pop_list)
  means <- lapply(pop, function(z) z$mean)
  covs <- lapply(pop, function(z) z$cov)
  lav_control <- list(rel.tol = rel_tol, iter.max = iter_max)

  fit_one <- function(model) {
    args <- list(model = model, sample.cov = covs,
                 sample.mean = means, sample.nobs = n,
                 meanstructure = TRUE, se = "none",
                 information = "expected", test = "standard",
                 control = lav_control, do.fit = TRUE,
                 estimator = "ML", likelihood = "normal", sample.cov.rescale = TRUE)
    tryCatch(do.call(lavaan::sem, args), error = function(e) e)
  }
  f0 <- fit_one(model_ana_list[[1]])
  f1 <- fit_one(model_ana_list[[2]])
  fail <- function(status, message) .ncp_failure(n, status, message)
  if (inherits(f0, "error"))
    return(fail("fit_H0_error", conditionMessage(f0)))
  if (inherits(f1, "error"))
    return(fail("fit_H1_error", conditionMessage(f1)))
  if (!isTRUE(lavaan::lavInspect(f0, "converged")) ||
      !isTRUE(lavaan::lavInspect(f1, "converged")))
    return(fail("nonconvergence", "H0 or H1 did not converge."))

  # Validate actual group sizes and the ordering of the nested models.
  actual_n0 <- as.numeric(unlist(lavaan::lavInspect(f0, "nobs")))
  actual_n1 <- as.numeric(unlist(lavaan::lavInspect(f1, "nobs")))
  if (!isTRUE(all.equal(actual_n0, as.numeric(n), tolerance = 0)) ||
      !isTRUE(all.equal(actual_n1, as.numeric(n), tolerance = 0)))
    return(fail("nobs_mismatch", "Fitted sample sizes differ from the request."))

  fm <- tryCatch(list(lavaan::fitMeasures(f0, c("chisq", "df")),
                      lavaan::fitMeasures(f1, c("chisq", "df"))),
                 error = function(e) e)
  if (inherits(fm, "error")) return(fail("fit_measures_error", conditionMessage(fm)))
  if (any(!is.finite(c(fm[[1]], fm[[2]]))) ||
      !all(c("df", "chisq") %in% names(fm[[1]])) ||
      !all(c("df", "chisq") %in% names(fm[[2]])))
    return(fail("invalid_fit_measures", "Non-finite or missing fit measures."))
  df_diff <- unname(fm[[1]]["df"] - fm[[2]]["df"])
  if (!is.finite(df_diff) || df_diff <= 0)
    return(fail("invalid_df", "H0 must have higher df than H1."))

  lrt <- tryCatch(lavaan::lavTestLRT(f0, f1), error = function(e) e)
  if (inherits(lrt, "error")) return(fail("lrt_error", conditionMessage(lrt)))
  if (nrow(lrt) < 2L || !all(c("Chisq diff", "Df diff") %in% names(lrt)))
    return(fail("invalid_lrt", "LRT difference columns are unavailable."))
  ncp_raw <- as.numeric(lrt[2L, "Chisq diff"])
  df_lrt <- as.numeric(lrt[2L, "Df diff"])
  if (!is.finite(ncp_raw) || !is.finite(df_lrt) || df_lrt != df_diff)
    return(fail("invalid_lrt", "Non-finite LRT or inconsistent df."))
  # Allow numerical roundoff, not a materially negative LRT.
  ncp_tol <- 1e-7 * max(1, abs(fm[[1]]["chisq"]), abs(fm[[2]]["chisq"]))
  if (ncp_raw < -ncp_tol)
    return(fail("negative_ncp", "Materially negative LRT; check nesting and fitting."))
  ncp <- max(0, ncp_raw)
  N <- sum(n)
  list(status = "ok", message = "", n = n, N = N, w = n / N,
       ncp = ncp, ncp_raw = ncp_raw, df = df_diff,
       deltaF = ncp / N,
       F_H0 = unname(fm[[1]]["chisq"] / N),
       F_H1 = unname(fm[[2]]["chisq"] / N))
}

power_MGSEM <- function(model_pop_list, model_ana_list, n, alpha = .05,
                        rel_tol = 1e-4, iter_max = 2000) {
  .validate_alpha(alpha)
  z <- ncp_MGSEM(model_pop_list, model_ana_list, n,
                  rel_tol = rel_tol, iter_max = iter_max)
  if (z$status != "ok") return(NA_real_)
  power_from_ncp(z$ncp, z$df, alpha)
}

# Largest-remainder integer reference allocation. Report the actual weights,
# rather than assume arbitrary positive real sample.nobs are supported.
.reference_n <- function(w, N_ref = 100000L, min_ref_n = 2L) {
  .validate_allocation_weights(w, length(w))
  if (!is.numeric(N_ref) || length(N_ref) != 1L || !is.finite(N_ref) ||
      N_ref != floor(N_ref) || N_ref > .Machine$integer.max ||
      !is.numeric(min_ref_n) || length(min_ref_n) != 1L ||
      !is.finite(min_ref_n) || min_ref_n < 2 || min_ref_n != floor(min_ref_n) ||
      N_ref < length(w) * min_ref_n)
    stop("Specify a feasible integer N_ref and min_ref_n >= 2.", call. = FALSE)
  w <- w / sum(w)
  q <- N_ref * w
  n <- floor(q)
  left <- as.integer(N_ref - sum(n))
  if (left > 0L) {
    ix <- order(q - n, decreasing = TRUE, method = "radix")[seq_len(left)]
    n[ix] <- n[ix] + 1
  }
  if (any(n < min_ref_n))
    stop("A reference group is too small; increase N_ref or restrict weights away from zero.", call. = FALSE)
  as.integer(n)
}

# deltaF refers to w_used, which may differ slightly from w_requested.
# N_ref sensitivity must be assessed before using it as an optimization oracle.
discrepancy_MGSEM <- function(model_pop_list, model_ana_list, w,
                              N_ref = 100000L, min_ref_n = 2L,
                              rel_tol = 1e-8, iter_max = 2000) {
  .validate_population_specifications(model_pop_list)
  .validate_analysis_models(model_ana_list)
  .validate_allocation_weights(w, length(model_pop_list))
  n_ref <- .reference_n(w, N_ref, min_ref_n)
  z <- ncp_MGSEM(model_pop_list, model_ana_list, n_ref,
                  rel_tol = rel_tol, iter_max = iter_max)
  z$w_requested <- as.numeric(w / sum(w))
  z$w_used <- n_ref / sum(n_ref)
  z$n_ref <- n_ref
  z$weight_error <- max(abs(z$w_requested - z$w_used))
  z$N_ref <- sum(n_ref)
  z
}
