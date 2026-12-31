# Format the decisions of the minimum-events rule as a table

Format the decisions of the minimum-events rule as a table

## Usage

``` r
tteplan_feasibility_table(data)
```

## Arguments

- data:

  The data of
  [`tteplan_feasibility_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_feasibility_data.md).

## Value

A data.table for display.

## See also

[`vignette("tte-exhibits")`](https://papadopoulos-lab.github.io/swereg/articles/tte-exhibits.md).

Other tte_exhibits:
[`tteplan_adherence_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_data.md),
[`tteplan_adherence_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_table.md),
[`tteplan_estimates_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_data.md),
[`tteplan_estimates_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_table.md),
[`tteplan_feasibility_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_feasibility_data.md),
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
tteplan_feasibility_table(data.frame(
  label = "Drug X vs no drug X", estimand = "pp", window_lo = 0,
  window_hi = 52, arm_name = c("Drug X", "No drug X"),
  events_expected = c(4.2, 8.4), threshold = 5, pass = FALSE, exempt = FALSE
))
#>             Comparison     Estimand   Weeks       Arm Expected events
#>                 <char>       <char>  <char>    <char>          <char>
#> 1: Drug X vs no drug X per-protocol 0 to 52    Drug X             4.2
#> 2: Drug X vs no drug X per-protocol 0 to 52 No drug X             8.4
#>    Events needed Rule met
#>           <char>   <char>
#> 1:             5       No
#> 2:             5       No
```
