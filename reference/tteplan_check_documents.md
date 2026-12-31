# Check the study documents before a run

The function makes the checks that `$write_documents()` makes before it
writes a document. It reads the texts of `study`, the reporting choices
and `document_sources`. Call it in s0, because the documents come after
hours of computation.

## Usage

``` r
tteplan_check_documents(plan)
```

## Arguments

- plan:

  A
  [TTEPlan](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md)
  from
  [`tteplan_from_spec_and_registrystudy()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_from_spec_and_registrystudy.md).

## Value

`plan`, invisibly. The function stops at the first problem and names it.

## See also

[`vignette("tte-methods-sap")`](https://papadopoulos-lab.github.io/swereg/articles/tte-methods-sap.md).

Other tte_plan:
[`registrystudy_load()`](https://papadopoulos-lab.github.io/swereg/reference/registrystudy_load.md),
[`tte_s0_flags()`](https://papadopoulos-lab.github.io/swereg/reference/tte_s0_flags.md),
[`tte_stage()`](https://papadopoulos-lab.github.io/swereg/reference/tte_stage.md),
[`tteplan_flow_diagram()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_flow_diagram.md),
[`tteplan_forest_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_forest_plot.md),
[`tteplan_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_load.md),
[`tteplan_locate_and_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_locate_and_load.md),
[`tteplan_risk_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_risk_plot.md),
[`tteplan_table1()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_table1.md)

## Examples

``` r
if (FALSE) { # \dontrun{
plan <- tteplan_from_spec_and_registrystudy(
  study = study,
  candidate_dir_spec = "specs",
  candidate_dir_tteplan = "plan",
  candidate_dir_results = "results",
  spec_version = "v001",
  document_sources = sources
)
tteplan_check_documents(plan)
} # }
```
