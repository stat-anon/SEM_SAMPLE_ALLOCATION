# Sample allocation in two-group SEM


R code accompanying **Optimal Sample Allocation in Two-Group Structural Equation Modeling: An Analytical Power Approach**.


## What the code does


The code treats the two group sample sizes as design variables. For each candidate allocation, the constrained MGSEM is fitted to the population moments using the candidate group sizes, and power is obtained from the likelihood-ratio noncentral chi-square distribution.


Two user-facing planning functions are provided:


- `plan_fixed_budget()`: maximize power subject to a total sampling budget.
- `plan_target_power()`: minimize sampling cost subject to a target power.


`power_MGSEM()` evaluates analytical power for a specified allocation.


## Installation


After downloading or cloning the repository, run `working/run_once.R` once. It checks for and installs any packages required by the working examples that are not already installed.


To reproduce all manuscript demonstrations and validation analyses, run `reproduction/run_once_reproduction.R` first, even if `working/run_once.R` has already been run. The reproduction scripts require additional packages used for validation and comparison, including `semPower`, `mlpwr`, and `semTools`.


The analysis scripts themselves load the packages they need but do not install packages.


## Working with the code


Download or clone the complete repository and retain its directory structure. The `R/` directory contains the computational engine and normally does not need to be modified. The `working/` directory contains single-scenario runnable examples intended as templates for users. Users can run these scripts directly or copy the closest example and modify it for their own study. The `reproduction/` directory contains the broader demonstration and validation analyses used to reproduce and evaluate the results reported in the manuscript.


Each working script loads the packages it needs and uses `here()` to locate the functions in `R/`. The core functions are loaded through `R/99_run_all.R`. No manual `setwd()` is required.


## Minimal workflow


Specify two population models, an H0 model and a nested H1 model, then call a planning function:


```r
pop <- list(list(model = group1_population),
            list(model = group2_population))
ana <- list(H0, H1)


result <- plan_target_power(
  model_pop_list = pop,
  model_ana_list = ana,
  target_power = .80,
  unit_costs = c(3, 1),
  n1_range = c(400, 800)
)


result$best
```


The returned `$best` row gives `n1`, `n2`, analytical power, and total sampling cost. `$all` contains the allocations evaluated by the search.


For fixed-budget planning, use `plan_fixed_budget()` and provide `budget` instead of `target_power`.


## Repository structure


- `R/`: analytical power engine, constraint solvers, optimization engine, planning interface, and plotting functions.
- `working/`: user examples plus `run_once.R` for one-time installation of their required packages.
- `reproduction/`: manuscript demonstrations and validation analyses plus `run_once_reproduction.R` for their additional dependencies.


The search algorithm is an implementation device rather than the statistical method itself. The planning functions use an adaptive coarse-to-fine integer search by default. To evaluate every integer value of `n1` within `n1_range`, set `search = "exhaustive"`. Advanced users may also modify the search range and adaptive step sequence.