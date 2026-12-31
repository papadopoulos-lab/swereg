# Get stored estimates for a forest plot or a table

The data hold one row per comparison, outcome, follow-up, estimand,
weighting and contrast. The comparisons and outcomes default to those of
`study$reporting`, and the other choices to `study$primary_result`.

## Usage

``` r
tteplan_estimates_data(
  results,
  enrollments = NULL,
  outcomes = NULL,
  follow_up = NULL,
  estimand = NULL,
  weights = "truncated",
  age_group = NULL,
  roles = c("main", "negative_control"),
  rows = NULL,
  labels = NULL,
  group_by = NULL,
  subgroups = FALSE,
  withheld = c("keep", "drop"),
  judge_exempt = FALSE,
  rate_per = 10000
)
```

## Arguments

- results:

  The results object that `$export_tables()` wrote to `results.qs2`, or
  a
  [TTEPlan](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md).

- enrollments, outcomes:

  Enrollment ids and outcome variables, in display order.

- follow_up:

  Follow-up times in weeks.

- estimand, weights:

  `"pp"` or `"itt"`, and `"truncated"` or `"untruncated"`. Each MAY hold
  both values.

- age_group:

  An age group of the trial grid, if several trials differ in it.

- roles:

  The roles in `study$reporting$comparisons` that the default
  comparisons have, in display order.

- rows:

  A data.frame with one row per estimate, for rows that differ in
  several choices. Its columns are any of `label`, `group`,
  `enrollment`, `outcome`, `follow_up`, `estimand`, `weights` and
  `age_group`. An absent column takes the value of
  `study$primary_result`.

- labels:

  A named vector, enrollment id = label of the comparison.

- group_by:

  The heading above the rows: `"comparison"`, `"outcome"`, `"follow_up"`
  or `"none"`. The default is `"comparison"` for several comparisons and
  outcomes. With `rows`, the default is `"none"`, and the column `group`
  replaces this argument.

- subgroups:

  Whether to add the stored subgroup levels below each comparison.

- withheld:

  `"keep"`, or `"drop"` to leave out what the minimum-events rule
  withheld.

- judge_exempt:

  Whether to withhold an exempt comparison that fails the minimum-events
  rule, and each of its subgroup levels that fails it.

- rate_per:

  The person-years in the base of the rates.

## Value

A data.table with the labels, the selection, `arm`, `reference_arm`, the
events, person-years and rates, and the estimates. `status` is
`"estimated"`, `"withheld"` or `"not estimable"`, and `reason` explains
the last two. With clone-censor-weight, a trial has one row for each arm
against the comparator and, with `secondary = TRUE`, for each pair of
minima. `analysis` is `"all_periods"`, or `"full_follow_up"` for the
entry periods that allow the whole follow-up. If all entry periods allow
it and the reporting decisions of both analyses are the same, the second
analysis is left out. The table and the forest plot then say so in a
note. A withheld estimate is missing. The function stops if a selected
row has no stored estimate, and names it.

## See also

[`tteplan_forest_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_forest_plot.md),
[`tteplan_estimates_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_table.md),
[`tteplan_not_estimated_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_not_estimated_data.md),
[`vignette("tte-exhibits")`](https://papadopoulos-lab.github.io/swereg/articles/tte-exhibits.md).

Other tte_exhibits:
[`tteplan_adherence_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_data.md),
[`tteplan_adherence_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_table.md),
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
tteplan_forest_plot(tteplan_estimates_data(results))
tteplan_forest_plot(tteplan_estimates_data(results, rows = data.frame(
  label = c("Per protocol", "Intention to treat", "Untruncated weights"),
  estimand = c("pp", "itt", "pp"),
  weights = c("truncated", "truncated", "untruncated")
)))
} # }
```
