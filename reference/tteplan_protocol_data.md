# Get the target trial protocol

The data hold the seven components of `$get_protocol_table()` for one
emulated trial.

## Usage

``` r
tteplan_protocol_data(
  results,
  enrollment = NULL,
  outcome = NULL,
  follow_up = NULL,
  age_group = NULL
)
```

## Arguments

- results:

  The results object that `$export_tables()` wrote to `results.qs2`, or
  a
  [TTEPlan](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md).

- enrollment, outcome:

  The enrollment id and the outcome variable.

- follow_up:

  The follow-up in weeks.

- age_group:

  An age group of the trial grid, if several trials differ in it.

## Value

A data.table with `component`, `specification` and `emulation`. The last
two are list columns with one element per line, because
[`writeit::block()`](https://www.rwhite.no/writeit/reference/block.html)
refuses a text column that holds a formatted number.

## See also

[`tteplan_protocol_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_protocol_table.md),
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
tteplan_protocol_table(tteplan_protocol_data(results))
} # }
```
