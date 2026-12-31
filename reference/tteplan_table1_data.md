# Get baseline characteristics as numbers

The data hold one row per characteristic, level, weighting and arm. The
numbers have the decimals of the stored table.

## Usage

``` r
tteplan_table1_data(results, enrollment = NULL, weighting = "after")
```

## Arguments

- results:

  The results object that `$export_tables()` wrote to `results.qs2`, or
  a
  [TTEPlan](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md).

- enrollment:

  The enrollment id. The default is that of `study$primary_result`.

- weighting:

  `"after"`, `"before"` or both. `"after"` uses the truncated treatment
  weights.

## Value

A data.table. `column` is the column of the skeleton and `variable` the
name in the specification. `cell` names the numbers of a row: `count`,
`percent`, `mean`, `sd`, `median`, `q1`, `q3`, `min` and `max`. `arm` is
`"overall"` or an arm, and `arm_name`, `reference` and `arm_order`
describe it. `smd` compares the arm with the reference arm. A computed
confounder has one row, `"Yes"`, for the persons with the condition. The
last row names the conditions that the rare-condition rule excluded. For
clone-censor-weight, the table compares the persons who start treatment
with the comparators, and the last row says why.

## See also

[`tteplan_table1()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_table1.md),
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
[`tteplan_risk_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_risk_data.md),
[`tteplan_select_ett()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_select_ett.md),
[`tteplan_variables_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_variables_data.md),
[`tteplan_variables_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_variables_table.md)

## Examples

``` r
if (FALSE) { # \dontrun{
results <- qs2::qs_read("results/v001/results.qs2")
tteplan_table1(tteplan_table1_data(results, weighting = c("before", "after")))
} # }
```
