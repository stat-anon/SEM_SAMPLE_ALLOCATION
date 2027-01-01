# Run from the revised GITHUB root in a fresh R session.
# Builds a private source tarball, checks it, installs into an isolated
# library, and reruns installed-package examples and the 34-point regression.
(function() {
  root <- normalizePath(getwd(),winslash="/",mustWork=TRUE)
  src <- file.path(root,"MGSEMalloc")
  stopifnot(file.exists(file.path(src,"DESCRIPTION")))
  required <- c("lavaan","dplyr","progress","ggplot2","patchwork",
                "semPower","semTools","knitr")
  missing <- required[!vapply(required,requireNamespace,logical(1),quietly=TRUE)]
  if(length(missing)) stop("Install required build and validation dependencies first: ",
                            paste(missing,collapse=", "))
  stamp <- paste0(format(Sys.time(),"%Y%m%d_%H%M%S"),"_",Sys.getpid())
  out <- file.path(root,"reproduction","output",paste0("package_build_",stamp))
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  lib <- file.path(out,"test_library"); dir.create(lib)
  out <- normalizePath(out,winslash="/",mustWork=TRUE)
  lib <- normalizePath(lib,winslash="/",mustWork=TRUE)
  old <- getwd(); on.exit(setwd(old),add=TRUE); setwd(out)
  r <- file.path(R.home("bin"),if(.Platform$OS.type=="windows") "R.exe" else "R")
  rs <- file.path(R.home("bin"),if(.Platform$OS.type=="windows") "Rscript.exe" else "Rscript")
  if(!file.exists(r)||!file.exists(rs)) stop("R command-line tools not found.")
  run_cmd <- function(exe,args,label) {
    cat("\n=== ",label," ===\n",sep=""); flush.console()
    status <- system2(exe,args=args)
    if(!identical(as.integer(status),0L))
      stop(label," returned exit status ",status,"; inspect ",out)
  }
  run_cmd(r,c("CMD","build",shQuote(src)),"R CMD build")
  tar <- file.path(out,"MGSEMalloc_0.1.0.tar.gz")
  stopifnot(file.exists(tar))
  run_cmd(r,c("CMD","check","--no-manual",shQuote(tar)),"R CMD check")
  if(!file.exists(file.path(out,"MGSEMalloc.Rcheck","00check.log")))
    stop("Check log missing.")
  install.packages(tar,repos=NULL,type="source",lib=lib)
  if(!file.exists(file.path(lib,"MGSEMalloc","DESCRIPTION")))
    stop("The isolated-library installation did not complete.")
  runner <- file.path(out,"Run_Installed_Validation.R")
  writeLines(c(
    "args <- commandArgs(TRUE); lib <- args[1]; out <- args[2]",
    ".libPaths(c(lib,.libPaths())); library(MGSEMalloc,lib.loc=lib)",
    "stopifnot(as.character(packageVersion('MGSEMalloc'))=='0.1.0')",
    "work <- tempfile('mgsemalloc-installed-')",
    "stopifnot(dir.create(work)); setwd(work)",
    "Sys.setenv(MGSEM_PACKAGE_VALIDATION_DIR=out)",
    "for(i in 1:4) {",
    "  cat('\n=== Installed Example ',i,' ===\n',sep='')",
    "  source(system.file('examples',paste0('Example',i,'.R'),package='MGSEMalloc'),",
    "         local=new.env(parent=globalenv()))",
    "}",
    "source(system.file('examples','Validate_package.R',package='MGSEMalloc'))"
  ),runner)
  # The installed examples run in a temporary directory outside the checkout.
  run_cmd(rs,c("--vanilla",shQuote(runner),shQuote(lib),shQuote(out)),
          "Installed-package examples and full regression")
  cat("\nPackage build and installed regression completed. Inspect 00check.log ",
      "for warnings and notes before release.\nOutput folder: ",out,"\n",sep="")
})()
