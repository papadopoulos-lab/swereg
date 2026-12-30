# Plot cumulative risk and the numbers at risk

The curve shows cumulative incidence with death as a competing event. A
count is the number of distinct persons at risk at the supplied week.

## Usage

``` r
tteplan_risk_plot(data, labels, title = NULL, ylim = NULL)
```

## Arguments

- data:

  One panel with columns `arm`, `week`, `risk` and `at_risk`. Supply
  risk as a probability and one row per arm and week. A curve without
  week zero starts at zero risk without an extra count. The optional
  columns `horizon_reportable_weeks` and `follow_up` mark the withheld
  period in weeks.

- labels:

  A character vector of arm labels named by arm, in legend order.

- title:

  Optional panel title.

- ylim:

  Optional limits on the probability scale.

## Value

A patchwork plot with a risk table.

## See also

[TTEPlan](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md),
[`vignette("tte-workflow")`](https://papadopoulos-lab.github.io/swereg/articles/tte-workflow.md).

Other tte_plan:
[`registrystudy_load()`](https://papadopoulos-lab.github.io/swereg/reference/registrystudy_load.md),
[`tte_s0_flags()`](https://papadopoulos-lab.github.io/swereg/reference/tte_s0_flags.md),
[`tte_stage()`](https://papadopoulos-lab.github.io/swereg/reference/tte_stage.md),
[`tteplan_flow_diagram()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_flow_diagram.md),
[`tteplan_forest_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_forest_plot.md),
[`tteplan_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_load.md),
[`tteplan_locate_and_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_locate_and_load.md),
[`tteplan_table1()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_table1.md)

## Examples

``` r
arms <- c(C = "Control", A = "First", B = "Second")
d <- data.frame(
  arm = rep(names(arms), each = 2), week = c(4, 9),
  risk = c(0.05, 0.08, 0.03, 0.04, 0.04, 0.07),
  at_risk = c(51, 48, 37, 33, 42, 39)
)
q <- tteplan_risk_plot(d, arms)
```
