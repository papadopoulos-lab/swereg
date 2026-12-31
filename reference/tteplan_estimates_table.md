# Format estimates as a table

The cells have the text of
[`tteplan_forest_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_forest_plot.md).
For clone-censor-weight, the table shows the risk in each arm in place
of the events, person-years and rates.

## Usage

``` r
tteplan_estimates_table(data, label_header = "Analysis", rate_per = NULL)
```

## Arguments

- data:

  The data of
  [`tteplan_estimates_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_data.md)
  or
  [`tteplan_not_estimated_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_not_estimated_data.md).

- label_header:

  The heading of the column with the labels.

- rate_per:

  The person-years in the base of the rates. The default is that of the
  data.

## Value

A data.table for display. The column `Reason` appears if a row has no
estimate.

## See also

[`vignette("tte-exhibits")`](https://papadopoulos-lab.github.io/swereg/articles/tte-exhibits.md).

Other tte_exhibits:
[`tteplan_adherence_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_data.md),
[`tteplan_adherence_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_table.md),
[`tteplan_estimates_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_data.md),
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
d <- data.frame(
  label = c("Per protocol", "Intention to treat"), group_label = NA,
  intervention_name = "Drug X", comparator_name = "No drug X",
  events_unweighted_int = c(15, 18), py_int = c(992, 1200),
  rate_int = c(151, 150), events_unweighted_cmp = c(20, 22),
  py_cmp = c(989, 1190), rate_cmp = c(202, 185), rate_per = 10000,
  rd = c(-0.005, NA), rd_lo = c(-0.009, NA), rd_hi = c(-0.001, NA),
  rr = c(0.75, NA), rr_lo = c(0.6, NA), rr_hi = c(0.95, NA),
  interval_status = "ok", rr_status = "ok",
  horizon_status = c("all windows pass", "below minimum-events rule: week 52"),
  status = c("estimated", "withheld"),
  reason = c("", "below minimum-events rule: week 52")
)
tteplan_estimates_table(d)
#>              Analysis Drug X: events / person-years / rate per 10,000
#>                <char>                                          <char>
#> 1:       Per protocol                               15 / 992 / 151.00
#> 2: Intention to treat                             18 / 1,200 / 150.00
#>    No drug X: events / person-years / rate per 10,000
#>                                                <char>
#> 1:                                  20 / 989 / 202.00
#> 2:                                22 / 1,190 / 185.00
#>    Risk difference per 10,000 (95% CI) Risk ratio (95% CI)
#>                                 <char>              <char>
#> 1:           -50.00 (-90.00 to -10.00) 0.75 (0.60 to 0.95)
#> 2:      Withheld (minimum-events rule)                  NE
#>    Number needed to treat                             Reason
#>                    <char>                             <char>
#> 1:                                                          
#> 2:                     NE below minimum-events rule: week 52
```
