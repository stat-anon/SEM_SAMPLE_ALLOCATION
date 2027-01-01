# Example 2: one original structural-path scenario (equal residual variance).
library(MGSEMalloc)

modelpop1 <- '
f1 =~ 1*x1+1*x2+1*x3
f2 =~ 1*x4+1*x5+1*x6
x1~~.6*x1
x2~~.6*x2
x3~~.6*x3
x4~~.6*x4
x5~~.6*x5
x6~~.6*x6
x1~0*1
x2~1*1
x3~1*1
x4~0*1
x5~1*1
x6~1*1
f1~~1*f1
f1~0*1
f2~.4*f1
f2~~.84*f2'

modelpop2 <- '
f1 =~ 1*x1+1*x2+1*x3
f2 =~ 1*x4+1*x5+1*x6
x1~~.6*x1
x2~~.6*x2
x3~~.6*x3
x4~~.6*x4
x5~~.6*x5
x6~~.6*x6
x1~0*1
x2~1*1
x3~1*1
x4~0*1
x5~1*1
x6~1*1
f1~~1*f1
f1~0*1
f2~.6*f1
f2~~.64*f2'

model1 <- '
f1 =~ x1 + c(a2,a2)*x2 + c(a3,a3)*x3
f2 =~ x4 + c(a5,a5)*x5 + c(a6,a6)*x6
x1~0*1
x4~0*1
f2~c(b1,b1)*f1
'

model2 <- '
f1 =~ x1 + c(a2,a2)*x2 + c(a3,a3)*x3
f2 =~ x4 + c(a5,a5)*x5 + c(a6,a6)*x6
x1~0*1
x4~0*1
f2~c(b1,b2)*f1
'

ana <- list(model1, model2)


pop <- list(list(model=modelpop1),list(model=modelpop2))
result <- plan_allocation(pop,ana,target_power=.80,unit_costs=c(3,1),
                          engine="lavaan",search="ratio",
                          min_n=c(10L,10L),n1_range=c(20L,2000L))
print(result$best)
stopifnot(nrow(result$best)==1L,result$diagnostics$selected_recheck_pass,
          result$best$df==1L,result$best$power>=.80)
