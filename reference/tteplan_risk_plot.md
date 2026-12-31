# Plot cumulative risk and the numbers at risk

The curve shows cumulative incidence with death as a competing event. A
count is the number of distinct persons at risk at a tick of the time
axis.

## Usage

``` r
tteplan_risk_plot(data, labels = NULL, title = NULL, ylim = NULL)
```

## Arguments

- data:

  The data of
  [`tteplan_risk_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_risk_data.md),
  or one panel with columns `arm`, `week`, `risk` and `at_risk`. Supply
  risk as a probability and one row per arm and week. A curve without
  week zero starts at zero risk without an extra count. The optional
  columns `horizon_reportable_weeks` and `follow_up` mark the withheld
  period in weeks. The optional column `same_until_week` states until
  which week all arms follow the same strategy. Several values in the
  optional column `panel` give one panel each, below each other.

- labels:

  A character vector of arm labels named by arm, in legend order. The
  default uses `arm_name` and `arm_order` of the data.

- title:

  Optional title.

- ylim:

  Optional limits on the probability scale.

## Value

A patchwork plot with a risk table.

## Details

The axis shows weeks for a follow-up under one year, months under two
years and years from then on. A year has 52 weeks. A tick without a
supplied week has no count. If the column `every_stop` is `TRUE`, the
data hold each week in which the count can change, and such a tick takes
the count of the next supplied week.
[`tteplan_risk_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_risk_data.md)
sets that column.

## See also

[TTEPlan](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md),
[`vignette("tte-workflow")`](https://papadopoulos-lab.github.io/swereg/articles/tte-workflow.md).

Other tte_plan:
[`registrystudy_load()`](https://papadopoulos-lab.github.io/swereg/reference/registrystudy_load.md),
[`tte_s0_flags()`](https://papadopoulos-lab.github.io/swereg/reference/tte_s0_flags.md),
[`tte_stage()`](https://papadopoulos-lab.github.io/swereg/reference/tte_stage.md),
[`tteplan_check_documents()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_check_documents.md),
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
