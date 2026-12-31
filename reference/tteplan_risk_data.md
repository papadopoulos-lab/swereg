# Get cumulative risks and the numbers at risk

The data hold one row per emulated trial, estimand, arm and week. The
risk is missing after the reportable horizon of the minimum-events rule.

## Usage

``` r
tteplan_risk_data(
  results,
  enrollments = NULL,
  outcomes = NULL,
  follow_up = NULL,
  estimand = NULL,
  weights = "truncated",
  age_group = NULL,
  labels = NULL
)
```

## Arguments

- results:

  The results object that `$export_tables()` wrote to `results.qs2`, or
  a
  [TTEPlan](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md).

- enrollments, outcomes, estimand:

  Enrollment ids, outcome variables and `"pp"` or `"itt"`. Each
  combination is one panel of the figure. The defaults come from
  `study$primary_result`.

- follow_up:

  The follow-up in weeks. The default is that of `study$primary_result`.

- weights:

  `"truncated"` or `"untruncated"`.

- age_group:

  An age group of the trial grid, if several trials differ in it.

- labels:

  A named vector, enrollment id = label of the comparison.

## Value

A data.table with `panel`, the selection, `arm`, `arm_name`,
`reference`, `arm_order`, `week`, `risk` and `at_risk`. `at_risk` counts
distinct persons. `horizon_reportable_weeks` and `follow_up` mark the
withheld period. For clone-censor-weight, the arms with a minimum have
the decision of their contrast against the comparator, and
`same_until_week` says until when they are the same. `every_stop` says
that the weeks are all stop times of the analysis.

## See also

[`tteplan_risk_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_risk_plot.md),
[`vignette("tte-exhibits")`](https://papadopoulos-lab.github.io/swereg/articles/tte-exhibits.md).

Other tte_exhibits:
[`tteplan_adherence_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_data.md),
[`tteplan_adherence_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_table.md),
[`tteplan_estimates_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_data.md),
[`tteplan_estimates_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_table.md),
[`tteplan_feasibility_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_feasibility_data.md),
[`tteplan_feasibility_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_feasibility_table.md),
[`tteplan_flow_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_flow_data.md),
[`tteplan_flow_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_flow_plot.md),
[`tteplan_not_estimated_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_not_estimated_data.md),
[`tteplan_protocol_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_protocol_data.md),
[`tteplan_protocol_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_protocol_table.md),
[`tteplan_select_ett()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_select_ett.md),
[`tteplan_table1_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_table1_data.md),
[`tteplan_variables_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_variables_data.md),
[`tteplan_variables_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_variables_table.md)

## Examples

``` r
if (FALSE) { # \dontrun{
results <- qs2::qs_read("results/v001/results.qs2")
tteplan_risk_plot(tteplan_risk_data(results, estimand = c("pp", "itt")))
} # }
```
