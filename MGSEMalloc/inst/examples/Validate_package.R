# Installed-package regression adapted from the validated source-interface check.
# source(system.file("examples", "Validate_package.R", package="MGSEMalloc"))
(function() {
  library(MGSEMalloc)
  prepare_pop_models <- getFromNamespace("prepare_pop_models","MGSEMalloc")
  power_from_ncp <- getFromNamespace("power_from_ncp","MGSEMalloc")
  root <- Sys.getenv("MGSEM_PACKAGE_VALIDATION_DIR",unset=getwd())
  outdir <- file.path(root,paste0("package_interface_",format(Sys.time(),"%Y%m%d_%H%M%S"),"_",Sys.getpid()))
  dir.create(outdir,recursive=TRUE,showWarnings=FALSE)
  cat("Engine interface output: ",outdir,"\n")
  checks <- list(); rows <- list()
  record <- function(test,pass,detail="") {
    status <- if(isTRUE(pass)) "PASS" else "REVIEW"
    checks[[length(checks)+1L]] <<- data.frame(test=test,status=status,detail=detail)
    cat(sprintf("%-58s %s %s\n",test,status,detail)); flush.console()
    write.csv(do.call(rbind,checks),file.path(outdir,"checks.csv"),row.names=FALSE)
  }
  get <- function(z,key,default=NA) if(is.null(z[[key]])) default else z[[key]]
  near <- function(a,b,tol=1e-6) isTRUE(is.finite(a)&&is.finite(b)&&abs(a-b)<=tol)
  for(pkg in c("lavaan","semPower","semTools"))
    if(!requireNamespace(pkg,quietly=TRUE)) stop("Install ",pkg," before this full regression.")
  writeLines(capture.output(sessionInfo()),file.path(outdir,"sessionInfo.txt"))
  make_moments <- function(mu) {
    nm <- paste0("x", seq_along(mu))
    S <- diag(length(mu)); dimnames(S) <- list(nm, nm)
    list(mean = stats::setNames(mu, nm), cov = S)
  }
  make_known_mean_case <- function(mus) {
    G <- length(mus)
    p <- length(mus[[1]])
    labels <- function(x) paste0("c(", paste(x, collapse = ","), ")")
    vars <- paste0("x", seq_len(p))
    cov_lines <- paste(vars, "~~", vars, sep = "")
    if (p > 1L) {
      cov_lines <- c(cov_lines, apply(combn(vars, 2), 2, function(x)
        paste0(x[1], "~~0*", x[2])))
    }
    h0 <- vapply(seq_len(p), function(k)
      paste0(vars[k], "~", labels(rep(paste0("m", k), G)), "*1"), "")
    h1 <- vapply(seq_len(p), function(k)
      paste0(vars[k], "~", labels(paste0("m", k, letters[seq_len(G)])), "*1"), "")
    list(pop = lapply(mus, make_moments),
         ana = list(paste(c(h0, cov_lines), collapse = "\n"),
                    paste(c(h1, cov_lines), collapse = "\n")),
         mus = do.call(rbind, mus))
  }
  
  # 3. The latent mean model from the original manuscript, for 2 and 3 groups.
  make_cfa_case <- function(mus) {
    G <- length(mus)
    pop_model <- function(m) paste0(
      "f1 =~ 1*x1+1*x2+1*x3+1*x4+1*x5\n",
      "x1~~.6*x1; x2~~.6*x2; x3~~.6*x3; x4~~.6*x4; x5~~.6*x5\n",
      "x1~0*1; x2~1*1; x3~1*1; x4~1*1; x5~1*1\n",
      "f1~~1*f1; f1~", format(m, scientific = FALSE, trim = TRUE), "*1")
    eq <- function(x) paste0("c(", paste(rep(x, G), collapse = ","), ")")
    m <- paste0("c(", paste0("m", seq_len(G), collapse = ","), ")")
    common <- paste0("f1 =~ x1", paste0("+", vapply(2:5, function(k)
      paste0(eq(paste0("a", k)), "*x", k), ""), collapse = ""), "\nx1~0*1\n")
    list(pop = prepare_pop_models(lapply(mus, function(x) list(model = pop_model(x)))),
         ana = list(paste0(common, "f1~", eq("m1"), "*1"),
                    paste0(common, "f1~", m, "*1")),
         mus = NULL)
  }
  
  # Test the actual Example 4 multivariate latent-mean model as well.
  make_latent_case <- function(a,h){
    mus <- rbind(c(-a,0),c(0,h),c(a,0))
    nm <- paste0("x",seq_len(6))
    Lambda <- rbind(matrix(rep(c(1,0),each=3),ncol=2),
                    matrix(rep(c(0,1),each=3),ncol=2))
    # The first three indicators measure factor 1; last three factor 2.
    stopifnot(all(Lambda[,1]==c(1,1,1,0,0,0)),all(Lambda[,2]==c(0,0,0,1,1,1)))
    S <- Lambda%*%t(Lambda)+.6*diag(6);dimnames(S) <- list(nm,nm)
    pop <- lapply(seq_len(3),function(i) list(mean=setNames(drop(Lambda%*%mus[i,]),nm),cov=S))
    common <- paste(
       "f1 =~ x1 + c(a2,a2,a2)*x2 + c(a3,a3,a3)*x3",
       "f2 =~ x4 + c(a5,a5,a5)*x5 + c(a6,a6,a6)*x6",
       "x1~0*1; x4~0*1",
       "x2~c(i2,i2,i2)*1; x3~c(i3,i3,i3)*1",
       "x5~c(i5,i5,i5)*1; x6~c(i6,i6,i6)*1",sep="\n")
    H0 <- paste(common,"f1~c(m1,m1,m1)*1; f2~c(m2,m2,m2)*1",sep="\n")
    H1 <- paste(common,"f1~c(m1a,m1b,m1c)*1; f2~c(m2a,m2b,m2c)*1",sep="\n")
    list(pop=pop,ana=list(H0,H1),mus=mus)
  }
  
  make_joint_case <- function() {
    # Example 3: six jointly tested loadings, .50 vs .60.
    nm <- paste0("x",1:9)
    pop <- lapply(c(.5,.6),function(a) {
      L <- matrix(0,9,3)
      for (i in 1:3) L[(3*i-2):(3*i),i] <- c(1,a,a)
      Phi <- matrix(.5,3,3); diag(Phi) <- 1
      S <- L%*%Phi%*%t(L)+.6*diag(9); dimnames(S) <- list(nm,nm)
      list(cov=S,mean=setNames(rep(c(0,1,1),3),nm))
    })
    H0 <- paste("f1 =~ x1 + c(a2,a2)*x2 + c(a3,a3)*x3",
                "f2 =~ x4 + c(a5,a5)*x5 + c(a6,a6)*x6",
                "f3 =~ x7 + c(a8,a8)*x8 + c(a9,a9)*x9",sep="\n")
    H1 <- paste("f1 =~ x1 + c(a2,b2)*x2 + c(a3,b3)*x3",
                "f2 =~ x4 + c(a5,b5)*x5 + c(a6,b6)*x6",
                "f3 =~ x7 + c(a8,b8)*x8 + c(a9,b9)*x9",sep="\n")
    list(pop=pop,ana=list(H0,H1))
  }
  # semPower's ordering helper may drop dimensions for a 1x1 covariance.
  # Keep the original univariate case as a diagnostic; validate a genuine
  # two-variable, one-restriction model with the same analytical NCP.
  make_known_df1 <- function(effect=.2) {
    z <- make_known_mean_case(list(c(0,0),c(effect,0)))
    z$ana[[1]] <- sub("c(m2,m2)","c(m2a,m2b)",z$ana[[1]],fixed=TRUE)
    z
  }
  cases <- list(known_2=make_known_df1(),
                latent_2=make_cfa_case(c(0,.2)),
                known_3=make_known_mean_case(list(c(-.2,0),c(0,.25),c(.2,0))),
                latent_3=make_latent_case(.2,sqrt(3)*.2),
                joint_2=make_joint_case())
  cases$latent_3$mus <- NULL
  # Unsupported combinations, including native planning, must fail explicitly.
  case <- cases$latent_2
  expect_error <- function(name,expr) record(name,inherits(try(force(expr),silent=TRUE),"try-error"))
  expect_error("SSpower ratio rejected",plan_allocation(case$pop,case$ana,budget=2000,engine="SSpower"))
  expect_error("retired scaling argument rejected",plan_allocation(case$pop,case$ana,budget=2000,engine="semPower",scaling="population"))
  expect_error("multiple-group adaptive rejected",plan_allocation(cases$latent_3$pop,cases$latent_3$ana,
       budget=300,search="adaptive"))
  expect_error("multiple-group SSpower planning rejected",plan_allocation(cases$latent_3$pop,cases$latent_3$ana,
       budget=300,engine="SSpower",search="exhaustive"))
  expect_error("two objectives rejected",plan_allocation(case$pop,case$ana,budget=2000,target_power=.8))
  expect_error("cross-engine cached ratio rejected",plan_allocation(case$pop,case$ana,budget=2000,ratio_fit=list()))

  # Fixed designs: NCP and power common scale, no invented SSpower NCP.
  for(nm in names(cases)) {
    ca <- cases[[nm]]; n <- if(length(ca$pop)==2) c(100,300) else c(100,200,300)
    l <- allocation_power(ca$pop,ca$ana,n,engine="lavaan")
    p <- allocation_power(ca$pop,ca$ana,n,engine="semPower")
    s <- allocation_power(ca$pop,ca$ana,n,engine="SSpower")
    record(paste("Fixed design",nm),l$status=="ok"&&p$status=="ok"&&s$status=="ok"&&
       near(l$power,p$power)&&near(l$power,s$power)&&near(l$ncp,p$ncp)&&
       is.na(s$ncp)&&!is.null(p$native_diagnostic)&&!p$native_diagnostic$used_for_optimization,
       sprintf("power %.8f / %.8f / %.8f",l$power,p$power,s$power))
  }
  # Diagnostic must use the requested alpha (not just .05).
  p <- allocation_power(case$pop,case$ana,c(498,858),engine="semPower",alpha=.01)
  record("native diagnostic alpha=.01",p$status=="ok"&&near(p$native_diagnostic$alpha,.01)&&
           near(p$native_diagnostic$power,power_from_ncp(p$native_diagnostic$ncp,p$df,.01)))
  # These two designs highlight that the native diagnostic does not decide feasibility.
  p <- allocation_power(case$pop,case$ana,c(498,858),engine="semPower")
  record("Example1 target native not used",p$status=="ok"&&near(p$power,power_from_ncp(p$ncp,p$df,.05))&&
           !p$native_diagnostic$used_for_optimization)

  run <- function(label,case,engine,search,kwargs,expected_cost=NULL,expected_power=NULL) {
    cat("\n",label," / ",engine," / ",search,"\n",sep=""); flush.console()
    elapsed <- system.time(a <- tryCatch(do.call(plan_allocation,c(
      list(model_pop_list=case$pop,model_ana_list=case$ana,engine=engine,search=search),kwargs)),
      error=function(e)e))[["elapsed"]]
    if(inherits(a,"error")) {
      record(paste(label,engine,search),FALSE,conditionMessage(a)); return(invisible(NULL))
    }
    if(is.null(a$best)||nrow(a$best)!=1L) {
      record(paste(label,engine,search),FALSE,paste("No selected row:",a$diagnostics$status));return(invisible(NULL))
    }
    b <- a$best; n <- as.numeric(unlist(b[1,paste0("n",seq_along(case$pop))],use.names=FALSE))
    power <- b$power; cost <- b$cost_used
    ok <- isTRUE(a$diagnostics$selected_recheck_pass)&&
      isTRUE(a$diagnostics$failed_fits==0)&&
      a$diagnostics$status %in% c("local_solution","adaptive_frontier","exhaustive_frontier")&&
      (if(is.null(kwargs$budget)) power>=kwargs$target_power else cost<=kwargs$budget)&&
      all(n>=kwargs$min_n)&&all(n==floor(n))&&
      identical(a$settings$engine,engine)&&
      identical(a$settings$search,if(search=="ratio_fast") "ratio" else search)&&
      (if(engine=="SSpower") is.na(b$ncp) else is.finite(b$ncp))&&
      (if(engine=="semPower") !is.null(b$native_power_diagnostic) else is.null(b$native_power_diagnostic))
    if(!is.null(expected_cost)) ok <- ok&&near(cost,expected_cost,1e-8)
    if(!is.null(expected_power)) ok <- ok&&near(power,expected_power,2e-6)
    rows[[length(rows)+1L]] <<- data.frame(test=label,engine=engine,search=search,
      actual_search=a$settings$search,n=paste(n,collapse=":"),cost=cost,power=power,
      native_power_diagnostic=get(b,"native_power_diagnostic",NA_real_),status=a$diagnostics$status,
      feasible=ok,recheck=a$diagnostics$selected_recheck_pass,seconds=elapsed)
    write.csv(do.call(rbind,rows),file.path(outdir,"planning.csv"),row.names=FALSE)
    record(paste(label,engine,search),ok,sprintf("%s; cost=%.8g; power=%.8f",paste(n,collapse=":"),cost,power))
    invisible(a)
  }
  # Ratio-based Ex. 1 against validated output. Old alias, same formal route.
  c1 <- list(unit_costs=c(3,1),min_n=c(10L,10L),n1_range=c(20L,2000L),show_progress=FALSE)
  for(e in c("lavaan","semPower")) {
    run("Example1 budget",case,e,"ratio",c(c1,list(budget=2000)),2000,.73446468)
    run("Example1 target",case,e,"ratio",c(c1,list(target_power=.80)))
  }
  run("Alias",case,"lavaan","ratio_fast",c(c1,list(budget=2000)),2000,.73446468)

  # Compact shared frontier regression (no expensive full-domain reruns).
  small <- make_known_df1(.6)
  c2 <- list(unit_costs=c(1,1),min_n=c(10L,10L),n1_range=c(23L,32L),show_progress=FALSE,
             step_sizes=c(5L,2L,1L))
  for(e in c("lavaan","semPower","SSpower")) for(method in c("adaptive","exhaustive")) {
    run("Known budget",small,e,method,c(c2,list(budget=56)),56,.60852875)
    run("Known target",small,e,method,c(c2,list(target_power=.60,max_n2=100L)),55,.60093447)
  }
  # Three-group ratio-based tests; set to 0 to temporarily skip.
  {
    ca <- cases$latent_3
    c3 <- list(unit_costs=c(1,1,1),min_n=rep(10L,3),q_floor=.005,mesh_tol=.001,show_progress=FALSE)
    for(e in c("lavaan","semPower")) {
      run("Example4 budget",ca,e,"ratio",c(c3,list(budget=300)),300)
      run("Example4 target",ca,e,"ratio",c(c3,list(target_power=.80)))
    }
  }
  cat("\nSummary:\n");print(table(vapply(checks,function(x) x$status,"")))
  cat("Output folder:",outdir,"\n")
  stopifnot(length(checks)==34L, all(vapply(checks,function(x) x$status,"")=="PASS"))
})()
