# Get the comparisons that were not estimated

The data hold one row per trial of the grid without a reported risk
difference, with the reason. A comparison that is exempt from the
minimum-events rule appears only with `judge_exempt = TRUE`.

## Usage

``` r
tteplan_not_estimated_data(
  results,
  enrollments = NULL,
  outcomes = NULL,
  follow_up = NULL,
  estimand = NULL,
  weights = "truncated",
  labels = NULL,
  judge_exempt = FALSE,
  rate_per = 10000
)
```

## Arguments

- results:

  The results object that `$export_tables()` wrote to `results.qs2`, or
  a
  [TTEPlan](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md).

- enrollments, outcomes, follow_up, estimand:

  Values to keep. The default keeps every trial of the grid and every
  stored estimand.

- weights:

  `"truncated"`, `"untruncated"` or both.

- labels:

  A named vector, enrollment id = label of the comparison.

- judge_exempt:

  Whether to withhold an exempt comparison that fails the minimum-events
  rule, and each of its subgroup levels that fails it.

- rate_per:

  The person-years in the base of the rates.

## Value

A data.table with the columns of
[`tteplan_estimates_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_data.md).
`status` is `"withheld"`, `"not estimable"` or `"not computed"`, and
`reason` explains it. The table has no rows if every trial has an
estimate.

## See also

[`tteplan_estimates_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_table.md),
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
[`tteplan_protocol_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_protocol_data.md),
[`tteplan_protocol_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_protocol_table.md),
[`tteplan_risk_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_risk_data.md),
[`tteplan_select_ett()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_select_ett.md),
[`tteplan_table1_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_table1_data.md),
[`tteplan_variables_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_variables_data.md),
[`tteplan_variables_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_variables_table.md)

## Examples

``` r
if (FALSE) { # \dontrun{
results <- qs2::qs_read("results/v001/results.qs2")
tteplan_estimates_table(tteplan_not_estimated_data(results))
} # }
```
