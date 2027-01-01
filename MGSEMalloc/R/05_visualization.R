############  Visualization  #######################################
# Diagnostic plots for the allocations evaluated during the planning search.


# The existing line diagnostics describe a one-dimensional, two-group search.
# The public planner records group_count; older/lower-level results may instead
# carry only group-size columns, reference-share columns, or group vectors.
.check_two_group_diagnostic <- function(res, caller) {
  if (!is.list(res)) stop("A planning result is required.", call. = FALSE)
  settings <- res[["settings"]]
  if (!is.list(settings)) settings <- list()
  ratio <- res[["ratio"]]
  if (!is.list(ratio)) ratio <- list()
  plot_ratio <- res[["ratio_plot"]]
  if (!is.list(plot_ratio)) plot_ratio <- list()
  continuous <- res[["continuous"]]
  if (!is.list(continuous)) continuous <- list()
  tables <- list(res[["all"]], res[["best"]], res[["profile"]],
                 ratio[["all"]], ratio[["best"]], plot_ratio[["all"]])
  cols <- unlist(lapply(tables, names), use.names = FALSE)
  group_vectors <- list(settings[["unit_costs"]], continuous[["n"]],
                        ratio[["unit_costs"]], ratio[["w_used"]], ratio[["q"]])
  count <- settings[["group_count"]]
  if ((!is.null(count) && !isTRUE(count == 2L)) ||
      any(lengths(group_vectors) > 2L) ||
      any(grepl("^(n|w|q|w_used|q_used|n_ref)([3-9]|[1-9][0-9]+)$", cols))) {
    stop(caller, "() is available for two-group designs only (G = 2).",
         call. = FALSE)
  }
  invisible(TRUE)
}

# Optional reference-grid evaluations are diagnostic only: do not modify
# the optimizer's ratio table, selected allocation, or search counts.
.ratio_plot_references <- function(res) {
  if (is.list(res[["ratio_plot"]]) && NROW(res$ratio_plot$all))
    return(res$ratio_plot$all)
  if (is.list(res[["ratio"]])) return(res$ratio$all)
  NULL
}

.evaluate_ratio_plot_grid <- function(ratio, evaluator, pop, ana, grid_n,
                                      rel_tol, iter_max, h1_tol,
                                      show_progress = FALSE) {
  fields <- c("n1_ref","n2_ref","w1","w2","deltaF","eta","df","F_H1")
  if (!is.list(ratio) || !is.data.frame(ratio$all) ||
      !all(fields %in% names(ratio$all)) || !NROW(ratio$all))
    stop("Missing reference-ratio evaluations.")
  ref <- ratio$all[, fields, drop = FALSE]
  N <- ratio$N_ref
  cst <- ratio$unit_costs
  domain <- ratio$domain
  df <- unique(ref$df)
  if (length(N) != 1L || !is.finite(N) || N < 4 || N != floor(N) ||
      length(cst) != 2L || any(!is.finite(cst)) || any(cst <= 0) ||
      length(domain) != 2L || any(!is.finite(domain)) ||
      domain[1] <= 0 || domain[2] >= 1 || domain[1] >= domain[2] ||
      length(df) != 1L || !is.finite(df) || df <= 0 ||
      any(!is.finite(ref$F_H1)) || any(abs(ref$F_H1) > h1_tol) ||
      any(!is.finite(ref$eta)) || any(ref$eta < 0))
    stop("Invalid reference-ratio data for plotting.")
  grid <- sort(unique(round(seq(round(N * domain[1]), round(N * domain[2]),
                                length.out = grid_n))))
  grid <- grid[grid >= 2 & grid <= N - 2]
  ref$fit_status <- "ok"
  ref$message <- ""
  add <- setdiff(grid, ref$n1_ref)
  rows <- lapply(add, function(k) {
    n <- c(k, N-k); w <- n/N
    z <- tryCatch(evaluator(pop, ana, n, rel_tol = rel_tol, iter_max = iter_max),
                  error = function(err) list(status = "error",
                                             message = conditionMessage(err)))
    status <- if (is.character(z$status) && length(z$status) == 1L)
      z$status else "invalid_fit"
    message <- if (is.character(z$message) && length(z$message) == 1L)
      z$message else ""
    if (identical(status,"ok") &&
        !isTRUE(length(z$df) == 1L && is.finite(z$df) && z$df == df &&
                length(z$F_H1) == 1L && is.finite(z$F_H1) &&
                abs(z$F_H1) <= h1_tol && length(z$deltaF) == 1L &&
                is.finite(z$deltaF) && z$deltaF >= 0)) {
      status <- "reference_review"
      message <- "Invalid discrepancy, H1 fit, or degrees of freedom."
    }
    ok <- identical(status,"ok")
    if (show_progress)
      cat(sprintf("Plot reference: w1=%.6f (%s)\n",w[1],status))
    data.frame(n1_ref=n[1], n2_ref=n[2], w1=w[1], w2=w[2],
               deltaF=if(ok) z$deltaF else NA_real_,
               eta=if(ok) z$deltaF / sum(cst*w) else NA_real_,
               df=df, F_H1=if(ok) z$F_H1 else NA_real_,
               fit_status=status, message=message, stringsAsFactors=FALSE)
  })
  all <- if (length(rows)) rbind(ref, do.call(rbind, rows)) else ref
  all <- all[order(all$w1),,drop=FALSE]
  rownames(all) <- NULL
  tol <- 1e-9 + 1e-5*max(ref$eta)
  list(all=all, diagnostics=list(
    grid_requested=grid_n, distinct_grid_points=length(grid),
    additional_evaluations=length(add),
    additional_failed_fits=sum(all$fit_status != "ok"),
    higher_eta_observed=max(all$eta,na.rm=TRUE) > max(ref$eta)+tol,
    used_for_optimization=FALSE))
}

# Derive continuous allocations at evaluated ratios. No additional SEM fits.
# The displayed curve is not an integer frontier; absolute bounds are flagged
# rather than silently replacing the proportional solution.
ratio_allocation_profile <- function(res, budget=NULL, target_power=NULL,
                                     alpha=NULL) {
  .check_two_group_diagnostic(res, "ratio_allocation_profile")
  ref <- .ratio_plot_references(res)
  if (!is.data.frame(ref) || !nrow(ref) ||
      !all(c("w1","eta","df") %in% names(ref)))
    stop("Ratio results must contain w1, eta and df.",call.=FALSE)
  s <- res[["settings"]]; if (!is.list(s)) s <- list()
  cst <- res$ratio$unit_costs
  if (is.null(cst)) cst <- s$unit_costs
  if (!is.numeric(cst) || length(cst)!=2L ||
      any(!is.finite(cst)) || any(cst<=0))
    stop("Two positive unit costs are required.",call.=FALSE)
  if (is.null(alpha)) alpha <- if(!is.null(s$alpha)) s$alpha else .05
  .validate_alpha(alpha)
  if (is.null(budget) && is.null(target_power)) {
    budget <- s$budget; target_power <- s$target_power
  }
  if (is.null(budget)==is.null(target_power))
    stop("Specify exactly one of budget and target_power.",call.=FALSE)
  mode <- if(is.null(budget)) "fixed_power" else "fixed_budget"
  if (mode=="fixed_budget" &&
      (!is.numeric(budget)||length(budget)!=1L||!is.finite(budget)||budget<=0))
    stop("budget must be positive.",call.=FALSE)
  if (mode=="fixed_power" &&
      (!is.numeric(target_power)||length(target_power)!=1L||
       !is.finite(target_power)||target_power<=alpha||target_power>=1))
    stop("Continuous target-power profiles require alpha < target_power < 1.",
         call.=FALSE)
  ref <- ref[order(ref$w1),,drop=FALSE]
  ok <- is.finite(ref$w1) & ref$w1>0 & ref$w1<1 &
        is.finite(ref$eta) & ref$eta>=0 &
        is.finite(ref$df) & ref$df>0
  if ("fit_status" %in% names(ref))
    ok <- ok & !is.na(ref$fit_status) & ref$fit_status=="ok"
  dfs <- unique(ref$df[ok])
  if(length(dfs)!=1L) stop("Ratio profiles require one common positive df.",call.=FALSE)
  df <- dfs[1]
  if(mode=="fixed_power") ok <- ok & ref$eta>0
  n <- nrow(ref)
  cost <- ncp <- power <- size1 <- size2 <- rep(NA_real_,n)
  if(mode=="fixed_budget") {
    cost[ok] <- budget
    ncp[ok] <- budget*ref$eta[ok]
  } else {
    ncp[ok] <- ncp_from_power(target_power,df,alpha)
    cost[ok] <- ncp[ok]/ref$eta[ok]
  }
  ok <- ok & is.finite(cost) & is.finite(ncp)
  if(any(ok)) {
    N <- cost[ok]/(cst[1]*ref$w1[ok]+cst[2]*(1-ref$w1[ok]))
    size1[ok] <- N*ref$w1[ok]
    size2[ok] <- N*(1-ref$w1[ok])
    power[ok] <- power_from_ncp(ncp[ok],df,alpha)
  }
  ok <- ok & is.finite(size1) & is.finite(size2) & is.finite(power)
  min_n <- s$min_n
  if(is.null(min_n)) min_n <- c(2,2)
  if(length(min_n)==1L) min_n <- rep(min_n,2L)
  tol <- 1e-8
  bounds <- ok & size1>=min_n[1]-tol & size2>=min_n[2]-tol
  if(length(s$n1_range)==2L)
    bounds <- bounds & size1>=s$n1_range[1]-tol & size1<=s$n1_range[2]+tol
  if(mode=="fixed_power" && length(s$max_n2)==1L)
    bounds <- bounds & size2<=s$max_n2+tol
  # Retain gaps so failed fits and zero-eta target designs cannot be joined
  # as if the missing part of the curve had been evaluated.
  out <- data.frame(w1=ref$w1, eta=ref$eta, n1=size1, n2=size2,
                    power=power, cost_used=cost, ncp=ncp, df=ref$df,
                    within_bounds=bounds, valid=ok, segment=cumsum(!ok))
  attr(out,"mode") <- mode
  attr(out,"budget") <- budget
  attr(out,"target_power") <- target_power
  attr(out,"alpha") <- alpha
  same <- function(a,b) isTRUE(all.equal(a,b,tolerance=1e-12))
  attr(out,"same_objective") <-
    (if(mode=="fixed_budget") is.null(s$target_power) && same(budget,s$budget)
     else is.null(s$budget) && same(target_power,s$target_power)) &&
    same(alpha,if(is.null(s$alpha)) .05 else s$alpha)
  out
}

# ============================================================
# Visualization: allocation diagnostics for planning modes
# Purpose: given search results (res$all, res$best), render compact
#   diagnostics for fixed-power or fixed-budget planning:
#   (optional) n2 vs n1, power vs n1, and total cost vs n1,
#   auto-detecting mode when set to "auto" and highlighting the selected design.
# ============================================================
plot_allocation_diagnostics <- function(
  res,
  mode = c("auto", "fixed_power", "fixed_budget"),
  target_power = NULL,
  budget = NULL,
  tol_power = 1e-3,
  label_best = TRUE,
  show_points = TRUE,      # show all evaluated allocations as small points
  title = NULL,
  show_band = FALSE,
  band_alpha = 0.06,
  band_fill  = "grey85",
  include_n2_panel = TRUE,   # add n2 vs n1 panel at the top
  y_n2_lim    = NULL,         # e.g., c(0, 1800)
  y_power_lim = NULL,         # optional manual override
  y_cost_lim  = NULL,         # optional manual override
  profile_type = c("auto", "integer", "continuous"),
  x_scale = c("linear", "log10"),
  x_n1_lim = NULL
) {
  .check_two_group_diagnostic(res, "plot_allocation_diagnostics")
  stopifnot(is.list(res))
  mode <- match.arg(mode)
  profile_type <- match.arg(profile_type)
  x_scale <- match.arg(x_scale)
  if (!is.null(x_n1_lim) &&
      (!is.numeric(x_n1_lim) || length(x_n1_lim) != 2L ||
       any(!is.finite(x_n1_lim)) || x_n1_lim[1L] >= x_n1_lim[2L])) {
    stop("x_n1_lim must contain two increasing finite sample sizes.", call. = FALSE)
  }
  refs <- .ratio_plot_references(res)
  has_ratio <- is.data.frame(refs) && NROW(refs) &&
    all(c("w1","eta","df") %in% names(refs))
  continuous <- profile_type=="continuous" ||
    (profile_type=="auto" && is.null(res$profile) && has_ratio)
  if (continuous) {
    df <- ratio_allocation_profile(res,budget,target_power)
    plot_mode <- attr(df,"mode")
    if(mode!="auto" && mode!=plot_mode)
      stop("mode does not match the continuous planning objective.",call.=FALSE)
    mode <- plot_mode
    budget <- attr(df,"budget"); target_power <- attr(df,"target_power")
    same_objective <- attr(df,"same_objective")
    df <- df[df$valid & stats::complete.cases(df[,c("n1","n2","power","cost_used")]),,drop=FALSE]
    # already ordered by proportion; retain fractional group sizes.
  } else {
    if (is.null(res$all)) stop("No integer allocation results to plot.",call.=FALSE)
    if (mode == "auto" && isTRUE(res$planning %in% c("fixed_budget", "target_power")))
      mode <- if (identical(res$planning, "fixed_budget")) "fixed_budget" else "fixed_power"
    if (is.null(budget)) budget <- res$settings$budget
    if (is.null(target_power)) target_power <- res$settings$target_power
    df <- if (is.null(res$profile)) res$all else res$profile
    df <- df[stats::complete.cases(df[, c("n1","power","cost_used")]), , drop = FALSE]
    df$n1 <- as.integer(df$n1)
    df <- df[order(df$n1), , drop = FALSE]
  }
  if (!nrow(df)) stop("No finite allocation profile to plot.", call. = FALSE)

  # auto-detect mode
  if (mode == "auto") {
    uniq_cost <- unique(df$cost_used)
    if (length(uniq_cost) == 1L) {
      mode <- "fixed_budget"
      budget <- if (is.null(budget)) uniq_cost[1] else budget
    } else {
      mode <- "fixed_power"
      if (is.null(target_power)) target_power <- stats::median(df$power, na.rm = TRUE)
    }
  }
  if (mode == "fixed_budget" && is.null(budget)) {
    uc <- unique(df$cost_used); budget <- if (length(uc)) uc[1] else NA_real_
  }
  if (mode == "fixed_power" && is.null(target_power)) {
    target_power <- stats::median(df$power, na.rm = TRUE)
  }


  # Prevent constraint panels from visually magnifying trivial deviations.
  # Manual limits, when supplied, always take precedence.
  if (is.null(y_power_lim) && mode == "fixed_power") {
    power_range <- range(df$power, na.rm = TRUE)
    y_power_lim <- c(
      max(0, min(target_power - .01, power_range[1])),
      min(1, max(target_power + .01, power_range[2]))
    )
  }
  if (is.null(y_cost_lim) && mode == "fixed_budget") {
    cost_range <- range(df$cost_used, na.rm = TRUE)
    margin <- .01 * budget
    y_cost_lim <- c(
      max(0, min(budget - margin, cost_range[1])),
      max(budget + margin, cost_range[2])
    )
  }


  # best row: a continuous profile never substitutes its own maximum for
  # the actual integer design; suppress the marker for a different objective.
  if (continuous) {
    if (same_objective && NROW(res$best) &&
        all(c("n1","n2","power","cost_used") %in% names(res$best))) {
      best <- res$best[1,c("n1","n2","power","cost_used"),drop=FALSE]
    } else {
      best <- df[0,c("n1","n2","power","cost_used"),drop=FALSE]
      label_best <- FALSE
    }
  } else if (!is.null(res$best) && NROW(res$best) &&
             all(c("n1","power","cost_used") %in% names(res$best))) {
    best <- res$best[1, intersect(c("n1","power","cost_used","n2"), names(res$best)), drop = FALSE]
  } else {
    ridx <- if (mode == "fixed_budget") which.max(df$power) else which.min(df$cost_used)
    best <- df[ridx, intersect(c("n1","power","cost_used","n2"), names(df)), drop = FALSE]
  }

  if (x_scale == "log10") {
    n1 <- c(df$n1, if (label_best) best$n1, x_n1_lim)
    if (any(!is.finite(n1) | n1 <= 0)) {
      stop("Log10 scaling requires positive, finite Group 1 sizes and x_n1_lim.",
           call. = FALSE)
    }
  }

  # Order continuous paths by proportion and break at failed reference fits.
  line_layer <- function() {
    if(continuous) ggplot2::geom_path(ggplot2::aes(group=segment),colour="grey45")
    else ggplot2::geom_line()
  }
  points_layer <- function() {
    if(!show_points) return(NULL)
    if(continuous) ggplot2::geom_point(ggplot2::aes(shape=within_bounds),size=1.5)
    else ggplot2::geom_point(size=1)
  }
  shape_scale <- function() {
    if(continuous && show_points)
      ggplot2::scale_shape_manual(values=c("TRUE"=1,"FALSE"=4),guide="none")
    else NULL
  }
  set_axes <- function(plot, y_lim) {
    if (x_scale == "log10") {
      plot <- plot + ggplot2::scale_x_log10(
        labels = function(x) format(x, scientific = FALSE, trim = TRUE, big.mark = ",")
      ) + ggplot2::labs(x = "n1 (log10 scale)")
    }
    if (!is.null(x_n1_lim) || !is.null(y_lim)) {
      plot <- plot + ggplot2::coord_cartesian(xlim = x_n1_lim, ylim = y_lim)
    }
    plot
  }

  # (A) n2 vs n1 (optional)
  p_n2 <- NULL
  if (include_n2_panel && "n2" %in% names(df)) {
    p_n2 <- ggplot2::ggplot(df, ggplot2::aes(n1, n2)) +
      line_layer() + points_layer() + shape_scale() +
      { if (label_best && "n2" %in% names(best)) ggplot2::geom_point(data = best, ggplot2::aes(n1, n2), size = 2.5) else NULL } +
      ggplot2::labs(x = "n1", y = "n2") +
      ggplot2::theme_minimal(base_size = 11)
    p_n2 <- set_axes(p_n2, y_n2_lim)
  }


  # (B) power vs n1
  p_power <- ggplot2::ggplot(df, ggplot2::aes(n1, power)) +
    line_layer() + points_layer() + shape_scale()
  if (mode == "fixed_power") {
    if (show_band) {
      band_lower <- target_power - tol_power
      band_upper <- target_power + tol_power
      if (x_scale == "log10") {
        # Draw across the panel without sending infinite x bounds to log10().
        p_power <- p_power + ggplot2::annotation_custom(
          grid::rectGrob(gp = grid::gpar(col = NA, fill = band_fill, alpha = band_alpha)),
          ymin = band_lower, ymax = band_upper
        )
      } else {
        p_power <- p_power + ggplot2::annotate(
          "rect", xmin = -Inf, xmax = Inf, ymin = band_lower, ymax = band_upper,
          alpha = band_alpha, fill = band_fill
        )
      }
    }
    p_power <- p_power + ggplot2::geom_hline(yintercept = target_power, linetype = 2)
  }
  if (label_best) p_power <- p_power + ggplot2::geom_point(data = best, ggplot2::aes(n1, power), size = 2.5)
  p_power <- p_power + ggplot2::labs(x = "n1", y = "Power") + ggplot2::theme_minimal(base_size = 11)
  p_power <- set_axes(p_power, y_power_lim)


  # (C) cost vs n1
  p_cost <- ggplot2::ggplot(df, ggplot2::aes(n1, cost_used)) +
    line_layer() + points_layer() + shape_scale() +
    { if (mode == "fixed_budget") ggplot2::geom_hline(yintercept = budget, linetype = 2) else NULL } +
    { if (label_best) ggplot2::geom_point(data = best, ggplot2::aes(n1, cost_used), size = 2.5) else NULL } +
    ggplot2::labs(x = "n1", y = "Total cost") +
    ggplot2::theme_minimal(base_size = 11)
  p_cost <- set_axes(p_cost, y_cost_lim)

  # Title placement
  if (is.null(title)) {
    title <- if (mode == "fixed_budget") "Diagnostics (fixed budget)" else "Diagnostics (fixed power)"
  }
  if(continuous) {
    title <- paste0(title, " - continuous ratio profile")
    cap <- "Grey line: continuous approximation."
    if(show_points) cap <- paste(cap,"Open/cross: within/outside bounds.")
    if(label_best) cap <- paste(cap,"Filled: selected integer design.")
    p_cost <- p_cost + ggplot2::labs(caption=cap)
  }
  if (!is.null(p_n2)) p_n2 <- p_n2 + ggplot2::ggtitle(title) else p_power <- p_power + ggplot2::ggtitle(title)

  # Assemble
  if (include_n2_panel && !is.null(p_n2)) {
    patchwork::wrap_plots(p_n2, p_power, p_cost, ncol = 1)
  } else {
    patchwork::wrap_plots(p_power, p_cost, ncol = 1)
  }
}

# Ratio-specific diagnostics: discrepancy per cost over the evaluated reference
# grid. Do not connect actual integer candidates as a one-dimensional frontier.
plot_ratio_diagnostics <- function(res, base_size=13) {
  .check_two_group_diagnostic(res, "plot_ratio_diagnostics")
  refs <- .ratio_plot_references(res)
  if (!is.data.frame(refs) || !NROW(refs))
    stop("No ratio search results.", call. = FALSE)
  if (!all(c("w1", "eta") %in% names(refs)))
    stop("Two-group ratio results must contain w1 and eta.", call. = FALSE)
  refs <- refs[order(refs$w1),,drop=FALSE]
  plot <- ggplot2::ggplot(refs, ggplot2::aes(w1,eta)) +
    ggplot2::geom_line(colour="grey50",na.rm=TRUE) +
    ggplot2::geom_point(shape=1,size=1.5,na.rm=TRUE) +
    ggplot2::labs(x="Group 1 proportion",y="NCP per unit cost") +
    ggplot2::theme_minimal(base_size=base_size)
  if (NROW(res$ratio$best))
    plot <- plot + ggplot2::geom_point(data=res$ratio$best,colour="black",size=3)
  plot
}
