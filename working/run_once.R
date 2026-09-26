# Run this script once after downloading the repository.
# It installs the packages required by the working examples.


# Packages required by the user-facing examples and diagnostic plots.
packages <- c(
  "lavaan",
  "here",
  "ggplot2",
  "patchwork",
  "stringr"
)




# Identify packages that are not already installed.
missing_packages <- packages[
  !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
]




# Install only the missing packages.
if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}