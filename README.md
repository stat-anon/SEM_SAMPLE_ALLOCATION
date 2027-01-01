# Optimal sample allocation in structural equation modeling

R software and reproduction scripts for the revised manuscript on sample
allocation in two-group SEM and its extension to multiple groups.

| Task | Start here |
| --- | --- |
| Install and use the R package | [Source package download](downloads/MGSEMalloc_0.1.0.tar.gz) and [package guide](MGSEMalloc/README.md) |
| Run the four editable examples | [working/](working/) |
| Reproduce the manuscript figures, tables, and validation | [Reproduction scripts](reproduction/) and [review source ZIP](downloads/SEM_SAMPLE_ALLOCATION_review_source.zip) |
| Check selected tables and figures | [Reference results](reference_results/) |
| Consult the original submission | [Original submission snapshot](https://github.com/stat-anon/SEM_SAMPLE_ALLOCATION/tree/061f89f00e22e751e6547cb8b0e25c39b8e8e5d5) |

## Install and check MGSEMalloc

The full build and check requires `lavaan`, `dplyr`, `progress`,
`ggplot2`, `patchwork`, `semPower`, `semTools`, and `knitr`.
From a fresh R session in the project root, run:

```r
source("Build_and_Check_Package.R")
```

This builds the package, runs `R CMD check`, installs the package in an isolated
library, and runs the installed examples and regression checks. The script
reports its output folder under `reproduction/output/`. To install into your
usual R library, select the [prebuilt source package](downloads/MGSEMalloc_0.1.0.tar.gz)
or the archive produced by the build script:

```r
install.packages(file.choose(), repos = NULL, type = "source")
library(MGSEMalloc)
help(package = "MGSEMalloc")
browseVignettes("MGSEMalloc")
```

The [package README](MGSEMalloc/README.md) covers dependencies, engine and
search combinations, and the five public functions. The HTML vignette uses
`knitr` and walks through the installed examples.

## Run the working examples

The editable examples use the installed MGSEMalloc package. To install it
directly from the checkout, run `source("working/run_once.R")` once from the
project root in a fresh R session. If MGSEMalloc is already installed,
open any example and run it in R. From the checkout you can also run:

```r
source("working/Example1_factor_means.R")
source("working/Example2_path_coefficients.R")
source("working/Example3_factor_loadings.R")
source("working/Example4_multigroup.R")
```

All four start with ratio-based search. Example 1 compares ratio and adaptive
search under the same budget. Example 3 includes an optional exhaustive
comparison. Example 4 illustrates a three-group omnibus test using a single
teaching scenario. Use `reproduction/Demo4_multigroup.R` for all scenarios and
settings reported in Table 4. Diagnostic plots for two groups appear in an
interactive R graphics device.

The package also includes examples you can run from any working directory:

```r
source(system.file("examples", "Example1.R", package = "MGSEMalloc"))
```

## Reproduce the revised manuscript

Run `source("reproduction/run_once_reproduction.R")` once to install the
reproduction dependencies. Open a fresh R session in the project root, which
contains `.here` and the `MGSEMalloc/` source directory. The scripts write
their outputs under `reproduction/output/`. See the [revision history](CHANGELOG.md).

### Validation 1–3

Install MGSEMalloc from the current checkout before running the validations
from the project root. All three use the installed package's documented
functions. Validation 1 uses simsem for the Monte Carlo benchmark.
Validation 2 checks the classical ratios. Validation 3 times ratio-based,
adaptive, exhaustive and mlpwr searches under the same recruitment bounds.

```r
source("reproduction/Validation1_simulation.R")
source("reproduction/Validation2_classical.R")
source("reproduction/Validation3_mlpwr.R")
```

Each script writes a separate results folder under `reproduction/output/`. The timing comparison is in `Validation3_comparison.csv`.

### Examples 1–4

Install MGSEMalloc from the current checkout as described above. From the
project root, run each demo directly to produce its manuscript results.
Each script contains the model specifications and computes the data for
its own tables and figures.

```r
source("reproduction/Demo1_factor_means.R")
source("reproduction/Demo2_path_coefficients.R")
source("reproduction/Demo3_factor_loadings.R")
source("reproduction/Demo4_multigroup.R")
```

Figures appear in interactive R. To save the PDF and PNG files in the
same run, execute `Sys.setenv(MGSEM_SAVE_PLOTS = "1")` before running the demos.

| Script | Manuscript output |
| --- | --- |
| Validation 1 | Table 1 |
| Demo 1 | Table 2 and Figures 1–2 |
| Demo 2 | Table 3 and Figure 3 |
| Demo 3 | Figure 4 |
| Demo 4 | Table 4 |

Results are written under `reproduction/output/`.
Example 4 writes directly to that folder. Save its previous results before
rerunning the example if you need to compare runs.

## Original submission

Download the [original submission snapshot](https://github.com/stat-anon/SEM_SAMPLE_ALLOCATION/tree/061f89f00e22e751e6547cb8b0e25c39b8e8e5d5)
and follow its own README to run it as a separate R project.
