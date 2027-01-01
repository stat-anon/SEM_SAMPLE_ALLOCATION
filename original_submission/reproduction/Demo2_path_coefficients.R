
# Demo 2: structural path coefficients and measurement quality — manuscript reproduction
# Reproduces Table 3 and Figure 2.
# Figure 2 uses the target-power (.80) frontier across candidate n1 values.
# The plotted frontier is for visualization; the marked minima come from the
# formal target-power optimization used for Table 3.

library(lavaan)
library(dplyr)
library(ggplot2)
library(patchwork)
library(here)

# Load the sample-allocation planning functions.
source(here("R", "99_run_all.R"))

# ---------------------------------------------------------------------
# Population models
# ---------------------------------------------------------------------
# Structural path: Group 1 = .40, Group 2 = .60.
# Measurement quality varies across the three conditions.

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

modelpop3 <- modelpop1

modelpop4 <- '
f1 =~ 1*x1+1*x2+1*x3
f2 =~ 1*x4+1*x5+1*x6
x1~~.3*x1
x2~~.3*x2
x3~~.3*x3
x4~~.3*x4
x5~~.3*x5
x6~~.3*x6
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

modelpop5 <- '
f1 =~ 1*x1+1*x2+1*x3
f2 =~ 1*x4+1*x5+1*x6
x1~~.3*x1
x2~~.3*x2
x3~~.3*x3
x4~~.3*x4
x5~~.3*x5
x6~~.3*x6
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

modelpop6 <- '
f1 =~ 1*x1+1*x2+1*x3
f2 =~ 1*x4+1*x5+1*x6
x1~~.3*x1
x2~~.3*x2
x3~~.3*x3
x4~~.3*x4
x5~~.3*x5
x6~~.3*x6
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

# H0 constrains the structural path across groups; H1 allows it to differ.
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

conditions <- list(
  "Equal higher residual variance" = c("modelpop1", "modelpop2"),
  "Group 2 lower residual variance" = c("modelpop3", "modelpop4"),
  "Equal lower residual variance" = c("modelpop5", "modelpop6")
)
models <- mget(paste0("modelpop", 1:6))

# ---------------------------------------------------------------------
# Table 3: optimal target-power allocations
# ---------------------------------------------------------------------
# Evaluate the three sampling-cost ratios reported in the manuscript.
cost_ratios <- c(1, 2, 3)
results <- list()
k <- 1L

for (nm in names(conditions)) {
  pair <- conditions[[nm]]
  pop <- list(list(model = models[[pair[1]]]),
              list(model = models[[pair[2]]]))

  for (r in cost_ratios) {
    z <- plan_target_power(
      pop, ana,
      target_power = .80,
      unit_costs = c(r, 1),
      n1_range = c(270, 800),
      step_sizes = c(100, 30, 10, 3, 1),
      show_progress = FALSE
    )

    results[[k]] <- data.frame(
      measurement = nm,
      cost_ratio = paste0(r, ":1"),
      n1 = z$best$n1,
      n2 = z$best$n2,
      allocation_ratio_n1_n2 = z$best$n1 / z$best$n2,
      power = z$best$power,
      total_cost = z$best$cost_used
    )
    k <- k + 1L
  }
}

rst_demo2 <- bind_rows(results)
print(rst_demo2)


# ---------------------------------------------------------------------
# Figure 2: target-power frontier and corresponding cost curves
# ---------------------------------------------------------------------
# For plotting, evaluate a regular grid of n1 values. For each n1,
# find the smallest integer n2 that attains target power = .80.
# This produces the iso-power frontier independently of the sampling-cost ratio.

n1_grid <- seq(270, 800, by = 10)
frontier_rows <- list()
k <- 1L

for (nm in names(conditions)) {
  pair <- conditions[[nm]]
  pop <- prepare_pop_models(
    list(list(model = models[[pair[1]]]),
         list(model = models[[pair[2]]]))
  )

  last_n2 <- NULL

  for (n1 in n1_grid) {
    if (is.null(last_n2)) {
      lo <- 20L
      hi <- 2000L
    } else {
      lo <- max(1L, floor(last_n2 * .6))
      hi <- max(lo + 1L, ceiling(last_n2 * 1.4))
    }

    z <- find_n2_given_power(
      pop, ana, n1 = n1,
      n2min = lo, n2max = hi,
      target_power = .80, alpha = .05
    )

    if (identical(z$status, "ok")) {
      last_n2 <- z$n2
      frontier_rows[[k]] <- data.frame(
        measurement = nm,
        n1 = n1,
        n2 = z$n2,
        power = z$power
      )
      k <- k + 1L
    }
  }
}

frontier <- bind_rows(frontier_rows) %>%
  mutate(
    measurement = factor(
      measurement,
      levels = c(
        "Equal higher residual variance",
        "Group 2 lower residual variance",
        "Equal lower residual variance"
      )
    ),
    cost_31 = 3 * n1 + n2,
    cost_21 = 2 * n1 + n2
  )

# Use the formal optimization results—not the plotting grid—to mark the minima.
opt_31 <- rst_demo2 %>%
  filter(cost_ratio == "3:1") %>%
  mutate(measurement = factor(measurement, levels = levels(frontier$measurement)))

opt_21 <- rst_demo2 %>%
  filter(cost_ratio == "2:1") %>%
  mutate(measurement = factor(measurement, levels = levels(frontier$measurement)))

# Panel A: combinations of n1 and n2 attaining power = .80.
p_frontier <- ggplot(
  frontier,
  aes(x = n1, y = n2, linetype = measurement)
) +
  geom_line(linewidth = .7) +
  labs(
    title = "n2 vs n1",
    x = expression(n[1]),
    y = expression(n[2]),
    linetype = "Measurement condition"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none")


# Panel B: total cost along the same frontier when c1:c2 = 3:1.
p_cost_31 <- ggplot(
  frontier,
  aes(x = n1, y = cost_31, linetype = measurement)
) +
  geom_line(linewidth = .7) +
  geom_point(
    data = opt_31,
    aes(x = n1, y = total_cost),
    inherit.aes = FALSE,
    size = 2.5
  ) +
  geom_vline(
    data = opt_31,
    aes(xintercept = n1),
    linetype = "dashed",
    linewidth = .4
  ) +
  labs(
    title = "Cost vs n1 (C1=3, C2=1)",
    x = expression(n[1]),
    y = "Total cost",
    linetype = "Measurement condition"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none")

# Panel C: total cost along the same frontier when c1:c2 = 2:1.
p_cost_21 <- ggplot(
  frontier,
  aes(x = n1, y = cost_21, linetype = measurement)
) +
  geom_line(linewidth = .7) +
  geom_point(
    data = opt_21,
    aes(x = n1, y = total_cost),
    inherit.aes = FALSE,
    size = 2.5
  ) +
  geom_vline(
    data = opt_21,
    aes(xintercept = n1),
    linetype = "dashed",
    linewidth = .4
  ) +
  labs(
    title = "Cost vs n1 (C1=2, C2=1)",
    x = expression(n[1]),
    y = "Total cost",
    linetype = "Measurement condition"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none")

# Assemble Figure 2 and collect a single legend.
figure2 <- (p_frontier | p_cost_31 | p_cost_21) +
  plot_layout(guides = "collect") &
  theme(legend.position = "bottom")

print(figure2)

