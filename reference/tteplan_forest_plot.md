# Plot risk differences and risk ratios

The forest plot draws the risk difference per 10,000 persons with its
interval, for a landscape page. The observed events of each arm, the
risk difference and the risk ratio stand beside it as text.

## Usage

``` r
tteplan_forest_plot(
  data,
  title = NULL,
  label_format = NULL,
  desc_header = NULL,
  role_headers = NULL,
  conf_level = NULL
)
```

## Arguments

- data:

  The data of
  [`tteplan_estimates_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_data.md),
  or a data frame with one row per contrast, in plot order. Use rows of
  `TTEPlan$get_estimates()` for one estimand and weighting. Supply
  `enrollment_name`, `outcome_name`, `follow_up` in weeks,
  `intervention_name` and `comparator_name`. Supply
  `events_unweighted_int`, `py_int`, `rate_int` and their `_cmp`
  counterparts. A dash marks a missing count. The estimates are `rd` (a
  probability difference), `rd_lo`, `rd_hi`, `rr`, `rr_lo` and `rr_hi`.
  The stored decisions are `interval_status`, `rr_status` and
  `horizon_status`. The optional column `group_label` sets the group
  headings. If a group has several pairs of arm names, each row label
  names its pair. A trial identifier MAY occur in several contrasts. The
  optional column `label` holds the text of each row, so one plot can
  show several estimands or weightings.

- title:

  Optional title.

- label_format:

  Optional label template, for example
  `"{outcome_name} ({follow_up}w)"`. A named vector sets the template by
  `ett_id`.

- desc_header:

  Optional heading for the labels.

- role_headers:

  Optional named vector of headings for `outcome_role` within groups.

- conf_level:

  Confidence level of the intervals. The default uses the stored
  `conf_level`, or 0.95 if absent.

## Value

A patchwork plot. Its attribute `figure_size` holds the width and the
height in inches. Save the plot at that size.

## Details

The figure is 10 inches wide, and its smallest text has 8.5 points. With
clone-censor-weight only, it is 8.4 inches wide, and shows the risk in
each arm in place of the events. The function sets the height from the
rows, and long labels take several lines. About 25 rows of one line fit
on a landscape page.

One rule sets the decimals of all risk differences. They have one
decimal if the largest absolute value in the figure is under 10, and
none otherwise.

The text below the axis says which arm each side favours. It counts an
event as a harm, so a lower risk favours an arm. A withheld or not
estimable row has text and no mark.

[`tteplan_estimates_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_table.md)
has the person-years, the rates and the number needed to treat.

## See also

[TTEPlan](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md),
[`vignette("tte-workflow")`](https://papadopoulos-lab.github.io/swereg/articles/tte-workflow.md).

Other tte_plan:
[`registrystudy_load()`](https://papadopoulos-lab.github.io/swereg/reference/registrystudy_load.md),
[`tte_s0_flags()`](https://papadopoulos-lab.github.io/swereg/reference/tte_s0_flags.md),
[`tte_stage()`](https://papadopoulos-lab.github.io/swereg/reference/tte_stage.md),
[`tteplan_check_documents()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_check_documents.md),
[`tteplan_flow_diagram()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_flow_diagram.md),
[`tteplan_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_load.md),
[`tteplan_locate_and_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_locate_and_load.md),
[`tteplan_risk_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_risk_plot.md),
[`tteplan_table1()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_table1.md)

## Examples

``` r
d <- data.frame(
  enrollment_name = "Treatment", outcome_name = "Admission", follow_up = 52,
  intervention_name = "Treated", comparator_name = "Untreated",
  events_unweighted_int = 15, py_int = 992, rate_int = 1503,
  events_unweighted_cmp = 20, py_cmp = 989, rate_cmp = 2045,
  rd = -0.005, rd_lo = -0.017, rd_hi = 0.007,
  rr = 0.75, rr_lo = 0.39, rr_hi = 1.46,
  interval_status = "spans null", rr_status = "ok",
  horizon_status = "all windows pass"
)
q <- tteplan_forest_plot(d)
attr(q, "figure_size")
#>  width height 
#> 10.000  1.874 
```
