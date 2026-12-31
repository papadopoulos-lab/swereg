# Select one emulated trial

The selection defaults to `study$primary_result` of the specification.

## Usage

``` r
tteplan_select_ett(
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

The one matching row of the trial grid. The function stops unless
exactly one trial matches.

## See also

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
[`tteplan_table1_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_table1_data.md),
[`tteplan_variables_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_variables_data.md),
[`tteplan_variables_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_variables_table.md)

## Examples

``` r
results <- list(
  spec = list(study = list(primary_result = list(
    enrollment = "01", outcome = "osd_stroke", weeks = 52
  ))),
  ett = data.frame(
    ett_id = c("ETT00001", "ETT00002"), enrollment_id = "01",
    outcome_var = "osd_stroke", follow_up = c(52, 104)
  )
)
tteplan_select_ett(results)$ett_id
#> [1] "ETT00001"
```
