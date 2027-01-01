# Validation 2: recovery of classical two-sample allocation ratios
library(MGSEMalloc)
library(here)

# Define the two-sample mean-comparison models used as the classical special case.
p1 <- 'x1~0*1; x1~~1*x1'
p2_equal <- 'x1~0.2*1; x1~~1*x1'
p2_sd2 <- 'x1~0.2*1; x1~~4*x1'
H0 <- 'x1~c(a1,a1)*1; x1~~c(v1,v2)*x1'
H1 <- 'x1~c(a1,a2)*1; x1~~c(v1,v2)*x1'
ana <- list(H0,H1)

# Cross equal/unequal variances with equal/unequal unit costs.
# The expected values are the classical optimal n2/n1 allocation ratios.
conds <- list(
  list(cost=c(1,1), p2=p2_equal, expected=1),
  list(cost=c(4,1), p2=p2_equal, expected=2),
  list(cost=c(1,1), p2=p2_sd2, expected=2),
  list(cost=c(4,1), p2=p2_sd2, expected=4)
)

# Recover the theoretical allocation ratios using adaptive search.
out <- do.call(rbind, lapply(seq_along(conds), function(i) {
  z <- conds[[i]]
  res <- MGSEMalloc::plan_allocation(
    list(list(model = p1), list(model = z$p2)), ana,
    target_power = .80, unit_costs = z$cost, n1_range = c(20L, 2000L),
    engine = "lavaan", search = "adaptive", show_progress = FALSE
  )
  stopifnot(nrow(res$best) == 1L, res$diagnostics$selected_recheck_pass,
            res$best$power >= .80)
  data.frame(condition=i, n1=res$best$n1, n2=res$best$n2,
             ratio_n2_n1=res$best$n2/res$best$n1,
             theoretical_ratio=z$expected)
}))
print(out)

# Save the results from this run without overwriting previous outputs.
outdir <- tempfile("Validation2_", tmpdir=here("reproduction", "output"))
stopifnot(dir.create(outdir, recursive=TRUE))
write.csv(out, file.path(outdir, "Validation2_classical.csv"), row.names=FALSE)
writeLines(capture.output(sessionInfo()), file.path(outdir, "sessionInfo.txt"))
cat("\nOutput folder:", outdir, "\n")
