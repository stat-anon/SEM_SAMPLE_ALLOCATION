# Install MGSEMalloc for the working examples from the project root.
(function() {
  package_dir <- file.path(getwd(), "MGSEMalloc")
  if (!file.exists(file.path(package_dir, "DESCRIPTION")))
    stop("Run from the project root, or install the MGSEMalloc source archive.", call. = FALSE)
  if (isNamespaceLoaded("MGSEMalloc"))
    stop("Start a fresh R session before reinstalling MGSEMalloc.", call. = FALSE)

  dependencies <- c("lavaan", "dplyr", "progress", "ggplot2", "patchwork")
  missing <- dependencies[!vapply(dependencies, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing)) install.packages(missing)

  r <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "R.exe" else "R")
  status <- system2(r, c("CMD", "INSTALL", "-l", shQuote(.libPaths()[1L]), shQuote(package_dir)))
  if (!identical(as.integer(status), 0L))
    stop("MGSEMalloc installation failed. See the R CMD INSTALL output.", call. = FALSE)
})()
