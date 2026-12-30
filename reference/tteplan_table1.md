# Format baseline characteristics by arm

The table copies the stored cells in the supplied order. The variable
name appears once per block and weighting.

## Usage

``` r
tteplan_table1(data, labels)
```

## Arguments

- data:

  Baseline cells with `variable`, `level`, `overall`, `weighting` and
  one column per arm identifier. Select one enrollment, imputation and
  variant before the call. Supply `smd_stored` and `smd_numeric` to show
  standardized mean differences.

- labels:

  A character vector of arm labels named by column, in table order. Arm
  labels MUST differ from the other table headings.

## Value

A data.table with formatted cells. The weighting column appears when the
panel includes multiple weightings.

## See also

[TTEPlan](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md),
[`vignette("tte-workflow")`](https://papadopoulos-lab.github.io/swereg/articles/tte-workflow.md).

Other tte_plan:
[`registrystudy_load()`](https://papadopoulos-lab.github.io/swereg/reference/registrystudy_load.md),
[`tte_s0_flags()`](https://papadopoulos-lab.github.io/swereg/reference/tte_s0_flags.md),
[`tte_stage()`](https://papadopoulos-lab.github.io/swereg/reference/tte_stage.md),
[`tteplan_flow_diagram()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_flow_diagram.md),
[`tteplan_forest_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_forest_plot.md),
[`tteplan_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_load.md),
[`tteplan_locate_and_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_locate_and_load.md),
[`tteplan_risk_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_risk_plot.md)

## Examples

``` r
arms <- c(C = "Control", A = "First", B = "Second")
d <- data.frame(
  variable = "Age", level = c("Under 60", "60 or older"), weighting = "none",
  overall = c(40, 50), C = c(10, 15), A = c(12, 18), B = c(18, 17)
)
tteplan_table1(d, arms)
#>    Variable       Level Overall Control  First Second
#>      <char>      <char>  <char>  <char> <char> <char>
#> 1:      Age    Under 60      40      10     12     18
#> 2:          60 or older      50      15     18     17
```
