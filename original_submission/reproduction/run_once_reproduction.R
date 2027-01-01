# Run this script once before reproducing the manuscript analyses.
# It installs all packages required by the Demo and Validation scripts.




# Packages required to reproduce all Demo and Validation scripts.
packages <- c(
  "lavaan",
  "here",
  "ggplot2",
  "patchwork",
  "stringr",
  "dplyr",
  "semPower",
  "mlpwr",
  "MASS",
  "semTools",
  "simsem"
)




# Identify packages that are not already installed.
missing_packages <- packages[
  !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
]




# Install only the missing packages.
if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}