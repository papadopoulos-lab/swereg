# Get the decisions of the minimum-events rule by year

The data hold one row per trial, estimand, follow-up window and arm. An
exempt comparison has the decision that the rule would make. For
clone-censor-weight, `pass` is the decision that `$s3_analyze()` uses
for the contrast up to the end of the window. `reason` says when another
follow-up or an arm of the contrast decides.

## Usage

``` r
tteplan_feasibility_data(
  results,
  enrollments = NULL,
  outcomes = NULL,
  follow_up = NULL,
  estimand = NULL,
  labels = NULL
)
```

## Arguments

- results:

  The results object that `$export_tables()` wrote to `results.qs2`, or
  a
  [TTEPlan](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md).

- enrollments, outcomes, follow_up, estimand:

  The trials. The defaults take every enrollment that reports the
  outcome and the follow-up of `study$primary_result`, and every stored
  estimand.

- labels:

  A named vector, enrollment id = label of the comparison.

## Value

A data.table with `label`, the selection, the arm, `window_lo` and
`window_hi` in weeks, `events_expected`, `threshold`, `pass` and
`exempt`. With `follow_up` and without `enrollments`, a comparison
without a requested follow-up has one row with `planned = FALSE`. The
function stops if no comparison has the follow-up, or a requested
outcome.

## See also

[`tteplan_feasibility_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_feasibility_table.md),
[`vignette("tte-reporting")`](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.md),
[`vignette("tte-exhibits")`](https://papadopoulos-lab.github.io/swereg/articles/tte-exhibits.md).

Other tte_exhibits:
[`tteplan_adherence_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_data.md),
[`tteplan_adherence_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_table.md),
[`tteplan_estimates_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_data.md),
[`tteplan_estimates_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_table.md),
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
tteplan_feasibility_table(tteplan_feasibility_data(results))
} # }
```
