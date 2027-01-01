\name{plan_allocation}
\alias{plan_allocation}
\title{Plan feasible integer sample allocations}
\description{Maximize analytical power under a sampling budget, or minimize sampling cost subject to a target power, using nested normal-theory ML models.}
\usage{
plan_allocation(model_pop_list, model_ana_list, budget = NULL,
                target_power = NULL,
                unit_costs = rep(1, length(model_pop_list)), alpha = .05,
                engine = c("lavaan", "semPower", "SSpower"),
                search = c("ratio", "adaptive", "exhaustive"),
                min_n = NULL,
                rel_tol = 1e-4, iter_max = 2000, h1_tol = 1e-7,
                show_progress = TRUE, root = NULL, ..., plot_grid = 0L)
}
\arguments{
\item{model_pop_list}{Group-specific population specifications, in group order; see \code{\link{allocation_power}}.}
\item{model_ana_list}{Two nested lavaan syntax strings, restricted H0 followed by less restricted H1. H1 must fit the specified population.}
\item{budget}{Positive total sampling cost ceiling. Supply exactly one of budget and target_power; supplying both or neither is an error.}
\item{target_power}{Required power, strictly between zero and one. Multigroup planning additionally requires target power above alpha.}
\item{unit_costs}{Positive per-participant costs, in the same order as the population models. Defaults to equal unit costs.}
\item{alpha}{Significance level.}
\item{engine}{Power engine; lavaan (default), semPower, or SSpower. The latter two require semPower and semTools, respectively.}
\item{search}{Ratio (default), adaptive, or exhaustive. The name \code{ratio_fast} is accepted as an alias for \code{ratio}.}
\item{min_n}{Integer minimum per group (at least two), or a common scalar minimum. Defaults to two per group for two groups and ten for more than two. These are computational bounds, not recommendations for estimation.}
\item{rel_tol, iter_max, h1_tol}{Relative fitting tolerance, iteration limit
and tolerance for H1 fit discrepancy, respectively.}
\item{show_progress}{Report search progress.}
\item{root}{Compatibility argument; leave NULL in the installed package.}
\item{...}{Named solver-specific controls described below. Use only controls applicable to the selected method.}
\item{plot_grid}{Zero (default), or an integer from 2 to 10000. Adds evenly spaced reference proportions for two-group ratio diagnostics only, reusing existing fits where possible. Does not change optimization.}
}
\details{For two groups, lavaan and semPower support all three search methods. SSpower supports adaptive and exhaustive only. For more than two groups, use ratio with lavaan or semPower for an omnibus LRT, not simultaneous pairwise tests. Engines are never automatically substituted.

The analysis uses the original normal-ML covariance rescaling convention. Ratio
search uses a reference-size fit to guide local integer refinement. Each integer
candidate is fitted at its actual group sizes.

Adaptive search examines a coarse-to-fine integer frontier. Exhaustive search evaluates the entire specified integer frontier, conditional on monotonicity and successful fitting. Ratio and adaptive results need not be globally optimal over integers. The selected design is rechecked using actual group sizes and the requested engine.}
\section{Two-group controls passed through ...}{
\describe{
\item{\code{n1_range = c(20, 2000)}}{Inclusive search bounds for group 1, subject to min_n and budget feasibility. Applies to all two-group methods.}
\item{\code{max_n2 = 1000000L}}{Upper search cap for group 2 in target-power planning.}
\item{\code{step_sizes = c(200, 50, 10, 3, 1)}}{Positive integer step sizes for adaptive search; a unit step is included.}
\item{\code{w1_range = c(.01, .99)}}{Reference interval for the group-1 sample proportion, strictly inside (0,1); ratio only.}
\item{\code{N_ref = 100000L}}{Total integer reference sample size for ratio fitting. Not the recommended study sample size.}
\item{\code{ratio_tol = 1e-4}}{Scalar ratio optimization tolerance; ratio only.}
\item{\code{ratio_fit = NULL}}{For two-group ratio search with the lavaan
engine, pass \code{previous_plan$reusable_ratio}
to reuse the reference fits. The population and analysis models, unit
costs, and reference and fitting controls must match. The budget or
target power can change. The new design still undergoes integer search
and a feasibility recheck.}
\item{\code{radius = 3L}, \code{max_radius = 12L}}{Initial and maximum local integer search radii for ratio search.}
\item{\code{fallback = TRUE}}{Permit the two-group ratio method to use a more extensive search when its diagnostics require it. Inspect the actual method and fallback reason.}
\item{\code{grid_n = 21L}}{Grid control accepted by the lavaan/semPower two-group wrappers for earlier scripts; not used by the principal ratio_fast route. Use plot_grid for diagnostic plots.}
}}
\section{Multigroup ratio controls passed through ...}{
\describe{
\item{\code{q_floor = .005}}{Positive lower bound on reference cost shares (scalar or vector); their sum must be less than one. Not a minimum sample proportion.}
\item{\code{N_ref = 100000L}}{Total integer reference sample size.}
\item{\code{mesh_start = .20}, \code{mesh_tol = .001}}{Initial and terminal mesh step sizes for the proportional search.}
\item{\code{max_evaluations = 300L}}{Reference evaluation cap per inner optimization.}
\item{\code{max_budget_iter = 12L}, \code{cost_tol = .005}}{Iteration cap and relative cost tolerance for the outer target-cost search when minimum sizes bind.}
\item{\code{radius = 2L}, \code{max_radius = 4L}}{Initial and maximum integer refinement radii.}
\item{\code{max_candidates = 1500L}}{Cap on local integer prefix candidates.}
\item{\code{max_n = 1000000L}}{Per-group upper search cap in target-power integer refinement; scalar or vector.}
}
Finite reference and integer search limits do not establish global optimality.}
\value{A list. \code{best} contains the selected feasible integer design when available; \code{all} contains evaluated integer designs, and \code{profile}
contains the integer frontier when available. \code{ratio$all} contains
reference evaluations. \code{continuous$n} gives the continuous group sizes,
and \code{continuous$q} gives the cost shares for multigroup ratio search.
For ratio-based searches that refine locally, \code{local$all} contains the
local integer evaluations when available. \code{reusable_ratio} is supplied
when reference fits can be passed to a new plan using \code{ratio_fit}. \code{diagnostics} records search status, actual method
(\code{implementation_method}), evaluation counts and final recheck
(\code{selected_recheck_pass}). \code{settings} records planning inputs; \code{selected_fit} contains the final power evaluation when performed. A failed recheck retains the candidate separately as \code{review_candidate}. Positive plot_grid adds \code{ratio_plot} diagnostics. Check status and feasibility before interpreting results.}
\seealso{\code{\link{allocation_power}}, \code{\link{plot_ratio_diagnostics}}}
\examples{
\dontrun{
source(system.file("examples", "Example1.R", package = "MGSEMalloc"))
fixed_budget$best
fixed_budget$diagnostics
}
}
