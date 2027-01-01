\name{plot_ratio_diagnostics}
\alias{plot_ratio_diagnostics}
\alias{plot_allocation_diagnostics}
\alias{ratio_allocation_profile}
\title{Two-group allocation and ratio diagnostics}
\description{Plot estimated noncentrality per unit cost at evaluated reference
ratios, plot allocation frontiers, or derive a continuous allocation profile
from previously evaluated ratios without additional model fitting.}
\usage{
plot_ratio_diagnostics(res, base_size = 13)

plot_allocation_diagnostics(
  res, mode = c("auto", "fixed_power", "fixed_budget"),
  target_power = NULL, budget = NULL, tol_power = 1e-3,
  label_best = TRUE, show_points = TRUE, title = NULL,
  show_band = FALSE, band_alpha = 0.06, band_fill = "grey85",
  include_n2_panel = TRUE, y_n2_lim = NULL, y_power_lim = NULL,
  y_cost_lim = NULL, profile_type = c("auto", "integer", "continuous"),
  x_scale = c("linear", "log10"), x_n1_lim = NULL
)

ratio_allocation_profile(res, budget = NULL, target_power = NULL,
                         alpha = NULL)
}
\arguments{
  \item{res}{A two-group planning result from \code{\link{plan_allocation}}.
    For a continuous profile, the reference table must record the group-1
    proportions, noncentrality per cost, and a common degrees of freedom.}
  \item{base_size}{Base text size in the ratio diagnostic plot.}
  \item{mode}{Planning mode; by default inferred from the result.}
  \item{budget, target_power}{Planning objective. By default use the recorded
    objective. For a continuous profile, supply one alternative objective
    to reuse the reference table; target power must be greater than alpha.}
  \item{alpha}{Significance level of the derived continuous profile, defaulting to
    the recorded planning level.}
  \item{tol_power}{Half-width of an optional target-power band.}
  \item{label_best}{Mark the selected integer design. For a continuous
    profile, the marker is suppressed if the objective differs from the
    original or no selected integer design is available.}
  \item{show_points}{Show evaluated allocation points.}
  \item{title}{Optional plot title.}
  \item{show_band, band_alpha, band_fill}{Optional target-power band
    visibility, transparency, and fill.}
  \item{include_n2_panel}{Show the group-2 sample size panel.}
  \item{y_n2_lim, y_power_lim, y_cost_lim}{Optional panel y-axis limits.}
  \item{profile_type}{Auto uses the evaluated integer frontier when present,
    otherwise the continuous ratio profile. Select integer or continuous
    explicitly to override.}
  \item{x_scale}{Scale for Group 1 sample size on all panels.
    \code{"linear"} is the default. \code{"log10"} uses a base-10
    logarithmic scale with labels in original sample-size units.
    The plotted Group 1 sizes and any x-axis limits must be positive
    and finite on the logarithmic scale.}
  \item{x_n1_lim}{Two increasing finite Group 1 sample sizes defining the
    displayed x-axis range for all panels. Supply limits in original
    sample-size units for either scale. Zooming preserves the plotted
    data and the selected allocation.}
}
\details{The continuous profile uses the evaluated reference proportions and
noncentrality per unit cost. A fixed budget determines noncentrality, whereas
target power determines noncentrality and therefore the implied cost.
These profiles are approximate because the noncentrality per unit cost
is evaluated at the reference sample size. The selected integer design
is evaluated at its actual sample sizes.
The optional \code{plot_grid} argument to \code{\link{plan_allocation}}
adds reference evaluations, without modifying the selected design or search
evaluation counts. These additional evaluations are used for plotting only.
Continuous group sizes are not rounded. Open circles indicate continuous
allocations within recorded recruitment bounds; crosses indicate allocations
outside those bounds. Failed fits and zero-information target-power points
are gaps, not finite feasible designs. The filled point is the actual selected
integer allocation, only for the original planning objective. For direct
search, plotted points are the evaluated integer frontier, not necessarily
the complete frontier in adaptive search. All functions reject multigroup
planning results; no diagnostic plot certifies global optimality.}
\value{\code{plot_ratio_diagnostics} returns a ggplot object.
\code{plot_allocation_diagnostics} returns a patchwork object.
\code{ratio_allocation_profile} returns a data frame with continuous
group sizes, power, cost, noncentrality, validity and recruitment-bound
flags, plus the planning objective as attributes.}
\seealso{\code{\link{plan_allocation}}}
\examples{
\dontrun{
source(system.file("examples", "Example1.R", package = "MGSEMalloc"))
plot_ratio_diagnostics(fixed_budget)
plot_allocation_diagnostics(fixed_budget)
# Reuse the same ratio table with a different planning objective.
ratio_allocation_profile(fixed_budget, target_power = .80)
plot_allocation_diagnostics(fixed_budget, target_power = .80,
                            profile_type = "continuous")
plot_allocation_diagnostics(target_power, x_scale = "log10")
plot_allocation_diagnostics(target_power, x_n1_lim = c(400, 1000))
}
}
