# Write the OSF preregistration text that a spec determines

Writes the text of each field of the OSF Preregistration form whose
content the study specification and swereg fix: the design, the
sampling, the treatment strategies, the outcomes, the confounders, the
eligibility criteria, the analysis, the minimum-events rule and the code
list. Each fact appears in one field. The other fields point to it as
`'Field/Subheading'`.

## Usage

``` r
tteplan_osf_text(
  spec_path,
  code_registry = NULL,
  people = c("person", "persons")
)
```

## Arguments

- spec_path:

  Character(1), the path of the spec YAML. The function reads it with
  [`tteplan_read_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_read_spec.md).

- code_registry:

  The code registry that resolves each variable to its codes, as in
  [`tteplan_excel_spec_summary()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_excel_spec_summary.md):
  `NULL`, a
  [RegistryStudy](https://papadopoulos-lab.github.io/swereg/reference/RegistryStudy.md),
  or a `data.table` with the columns of `RegistryStudy$summary_table()`.
  With `NULL`, every code cell of the code list reads `not resolved`.

- people:

  Character(2), the singular and plural noun for a study participant,
  for example `c("woman", "women")`.

## Value

A named character vector. Each element is the Markdown text of one
field, and the names are the OSF field headings: `Study design`,
`Sample size`, `Measured variables/Exposures`,
`Measured variables/Outcomes`, `Measured variables/Baseline covariates`,
`Statistical models`, `Transformations`, `Inference criteria`,
`Data inclusion and exclusion`, `Missing data`, `Other planned analysis`
and `Code list`. `Inference criteria` states the minimum-events rule
from `min_expected_events_per_arm_per_year`.

The text is made to be pasted into the OSF website, which shows plain
text. Each list item is one line that starts with a hyphen. The text has
no numbered list and no table. The code list prints a code without the
`^` that starts it.

## Details

The function reads the spec and the code registry only. It reads no
skeleton, rawbatch or registry data file, so it runs before s0. The
width of the enrollment period and the administrative censoring week
come from the spec keys `period_width` and
`admin_censoring_isoyearweek`. Every spec entry appears in the text: no
criterion, confounder or outcome is left out. An exclusion entry whose
name starts with "No " is printed as an inclusion criterion, because the
name states what a person in the study has.

The text uses the `name` of each criterion, confounder and outcome and
the `arms` of each treatment. It excludes private descriptions. The
function cannot verify exposure build records. Use
[TTEPlan](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md)`$write_documents()`
for the complete form. An age range and an ISO-year range are written
from their `min` and `max`, the values that run, and not from their
`name`. The categories of each confounder are data values, so they
appear in the code list only.

Fields that the spec cannot answer are left to the author: the title,
the research question and the primary result, the foreknowledge of the
data, the data sources and the study population, and the ethics
approval.

## See also

[`tteplan_excel_spec_summary()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_excel_spec_summary.md),
[`vignette("tte-choice")`](https://papadopoulos-lab.github.io/swereg/articles/tte-choice.md),
[`vignette("tte-weights")`](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.md)

Other tte_spec:
[`tteplan_apply_derived_confounders()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_apply_derived_confounders.md),
[`tteplan_apply_exclusions()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_apply_exclusions.md),
[`tteplan_excel_spec_summary()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_excel_spec_summary.md),
[`tteplan_from_spec_and_registrystudy()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_from_spec_and_registrystudy.md),
[`tteplan_read_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_read_spec.md),
[`tteplan_validate_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_validate_spec.md)

## Examples

``` r
spec_dir <- tempfile()
dir.create(spec_dir)
spec_path <- file.path(spec_dir, "spec_v001.yaml")
writeLines(
  c(
    "study:",
    "  title: Example study",
    "  implementation:",
    "    project_prefix: example",
    "    version: v001",
    "inclusion_criteria:",
    "  isoyears: [2010, 2020]",
    "exclusion_criteria:",
    "  - name: Prior oophorectomy",
    "    implementation:",
    "      source_variable: os_oophorectomy",
    "      window: lifetime_before_baseline",
    "confounders:",
    "  - name: Age",
    "    implementation:",
    "      variable: rd_age_continuous",
    "outcomes:",
    "  - name: Outcome",
    "    implementation:",
    "      variable: osd_outcome",
    "follow_up:",
    "  - {label: 1 year, weeks: 52}",
    "min_expected_events_per_arm_per_year: 5",
    "period_width: 4",
    "admin_censoring_isoyearweek: '2025-01'",
    "death_var: rd_death_any_cause",
    "enrollments:",
    "  - id: '01'",
    "    name: A vs B",
    "    observed_var: {sentinel: row_presence}",
    "    intervention_tolerance_weeks: 0",
    "    comparator_tolerance_weeks: 0",
    "    additional_inclusion:",
    "      - {name: Age 50-59, type: age_range, min: 50, max: 59}",
    "    treatment:",
    "      arms: {intervention: A, comparator: B}",
    "      implementation:",
    "        variable: rd_tx",
    "        intervention_value: a",
    "        comparator_value: b",
    "        comparator_to_intervention_ratio: 2",
    "        seed: 1"
  ),
  spec_path
)
osf <- tteplan_osf_text(spec_path)
cat(osf[["Data inclusion and exclusion"]])
#> Each criterion is assessed in each week of the enrollment period. Look-back windows are counted in calendar weeks before the week assessed, and do not include that week. 'At any time before baseline' means from the start of the data.
#> 
#> The inclusion criteria are:
#> 
#> - Trial entry in ISO years 2010 to 2020.
#> - Age 50 to 59 years.
#> 
#> The exclusion criteria are:
#> 
#> - Prior oophorectomy, at any time before baseline.
#> 
#> Comparison 1 (A versus B) has no new-user criterion, so persons with earlier use of the intervention strategy can enter it.
#> 
#> No person is excluded for an extreme value of a measured variable. Extreme weights are truncated, as described under 'Statistical models'.
unlink(spec_dir, recursive = TRUE)
```
