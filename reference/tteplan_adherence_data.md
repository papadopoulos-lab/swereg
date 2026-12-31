# Get protocol adherence by week

The data hold one row per comparison, arm and week, with the unweighted
counts of person-trials.

## Usage

``` r
tteplan_adherence_data(
  results,
  enrollments = NULL,
  weeks = NULL,
  labels = NULL
)
```

## Arguments

- results:

  The results object that `$export_tables()` wrote to `results.qs2`, or
  a
  [TTEPlan](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md).

- enrollments:

  Enrollment ids. The default takes every enrollment with stored counts.

- weeks:

  The weeks. The default takes weeks 13 and 26 and each multiple of 52,
  up to the last stored week.

- labels:

  A named vector, enrollment id = label of the comparison.

## Value

A data.table with `label`, the arm, `week`, `n_observed`,
`n_on_protocol` and `percent`, the percentage on protocol.

## See also

[`tteplan_adherence_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_table.md),
[`vignette("tte-exhibits")`](https://papadopoulos-lab.github.io/swereg/articles/tte-exhibits.md).

Other tte_exhibits:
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
[`tteplan_risk_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_risk_data.md),
[`tteplan_select_ett()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_select_ett.md),
[`tteplan_table1_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_table1_data.md),
[`tteplan_variables_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_variables_data.md),
[`tteplan_variables_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_variables_table.md)

## Examples

``` r
if (FALSE) { # \dontrun{
results <- qs2::qs_read("results/v001/results.qs2")
tteplan_adherence_table(tteplan_adherence_data(results))
} # }
```
