# MGSEMalloc

Anonymous peer-review package (0.1.0). Not a public CRAN release.

## Install

Install the package dependencies, including `knitr` for the HTML vignette.
Build the package from the project root:

```sh
R CMD build MGSEMalloc
R CMD check --no-manual MGSEMalloc_0.1.0.tar.gz
```

```r
install.packages("MGSEMalloc_0.1.0.tar.gz", repos = NULL, type = "source")
library(MGSEMalloc)
```

## Quick start

Run the installed latent-mean example from any working directory.
`system.file()` locates the example inside the installed package:

```r
source(system.file("examples", "Example1.R", package = "MGSEMalloc"))
```

`pop` is a list of population specifications in group order (lavaan syntax or named means and covariance matrices). `ana` contains the restricted H0 and less restricted H1 syntax, in that order. H1 must fit the specified population. Costs follow the population group order.

```r
b <- plan_allocation(pop, ana, budget = 2000, unit_costs = c(3, 1))
p <- plan_allocation(pop, ana, target_power = .80, unit_costs = c(3, 1))
b$best
b$diagnostics
p$best
allocation_power(pop, ana, n = c(400, 800))
```

Supply exactly one of `budget` and `target_power`. Both or neither produces an error. Check the selected integer design and diagnostics; a local solution is not a global integer optimality certificate. The default group-1 search range is 20–2000 for two groups; set `n1_range` and `min_n` to suit the study.

| Engine | ratio (default) | adaptive | exhaustive |
|---|---|---|---|
| lavaan (default) | 2+ groups | 2 groups | 2 groups |
| semPower | 2+ groups | 2 groups | 2 groups |
| SSpower (semTools) | Not supported | 2 groups | 2 groups |

Install optional semPower or semTools only when needed. No automatic engine substitution occurs. The multigroup extension targets an omnibus LRT, not pairwise power.

## Diagnostics

```r
r <- plan_allocation(pop, ana, budget = 2000, unit_costs = c(3, 1),
                     search = "ratio", plot_grid = 21L)
plot_ratio_diagnostics(r)
plot_allocation_diagnostics(r)
ratio_allocation_profile(r, target_power = .80)
```

The additional reference grid is diagnostic only; it does not change the optimizer. Plots are two-group only. Use `print()` for stored plots in scripts and `ggplot2::ggsave()` to save them. Continuous profiles are not integer frontiers.

## Examples and help

```r
help(package = "MGSEMalloc")
?plan_allocation
?allocation_power
?plot_ratio_diagnostics
?plot_allocation_diagnostics
?ratio_allocation_profile
browseVignettes("MGSEMalloc")
```

Installed examples: `Example1.R` (latent means), `Example2.R` (structural paths), `Example3.R` (joint loading constraints), `Example4.R` (three-group omnibus test). Run each with `source(system.file("examples", "Example2.R", package = "MGSEMalloc"))`, changing the filename as needed.

## Reproduction and verification

The installed examples use the package directly. Full manuscript
reproduction uses the scripts in the source checkout, described in the
project README. To run the installed-package regression:

```r
source(system.file("examples", "Validate_package.R", package = "MGSEMalloc"))
```

The regression uses all three engines and writes `checks.csv`,
`planning.csv`, and `sessionInfo.txt`.
