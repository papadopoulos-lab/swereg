# swereg

**swereg** builds longitudinal person-week skeletons from Swedish healthcare
registry data (NPR, LMED, DORS, LISA, cancer and quality registries), then
runs target trial emulation (TTE) on them. TTE has two designs: sequential
trials, and clone-censor-weight for the effect of treatment duration. A four-phase pipeline (framework,
trim, codes, randvars) gives each phase its own fingerprint-based
invalidation. An edit to one code entry re-applies that entry, every derived
entry that reads it, and every randvars step.

## Installation

```r
# install.packages("pak")
pak::pak("papadopoulos-lab/swereg")
```

`TTEPlan$export_tables()` draws CONSORT flowcharts with Graphviz. That path
needs `DiagrammeR`, `DiagrammeRsvg` and `rsvg`, plus the system librsvg
library (`librsvg2-dev` on Debian and Ubuntu). Without them the workbook
falls back to a text-table CONSORT.

Study documents use the [reporting choices](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#the-study-question-and-reporting-choices) and `document_sources`. Install Pandoc to check study field lengths and write Word files. A saved plan can write Markdown without Pandoc.

## Quick start

```r
library(data.table)
data("fake_person_ids", package = "swereg")
data("fake_diagnoses", package = "swereg")

skeleton <- swereg::create_skeleton(
  ids = fake_person_ids[1:100],
  isoyear_min = 2020,
  isoyearweek_max = "2022-52"
)

swereg::make_lowercase_names(fake_diagnoses, date_columns = "indatum")
swereg::add_diagnoses(
  skeleton,
  fake_diagnoses[lopnr %in% fake_person_ids[1:100]],
  id_name = "lopnr",
  codes = list(diabetes = c("E10", "E11"))
)

head(skeleton)
```

## Which function do I want?

| Task | Function |
|---|---|
| Build a person-week time grid by hand | `create_skeleton()` |
| Normalize column names and parse Swedish dates | `make_lowercase_names()` |
| Attach baseline or annual data | `add_onetime()`, `add_annual()` |
| Attach diagnoses, operations, prescriptions, deaths | `add_diagnoses()`, `add_operations()`, `add_rx()`, `add_cods()` |
| Capture a value at a first occurrence | `make_rowind_first_occurrence()` |
| Run the batched production pipeline | `RegistryStudy$process_skeletons()` |
| Build a TTE plan from a spec YAML | `tteplan_from_spec_and_registrystudy()` |
| Compare minimum durations of treatment | [`design: clone_censor_weight`](https://papadopoulos-lab.github.io/swereg/articles/tte-clone-censor-weight.html) in the spec |
| Run enrollment and baseline IPW | `TTEPlan$s1_generate_enrollments_and_ipw()` |
| Run per-protocol censoring and IPCW | `TTEPlan$s2_generate_analysis_files_and_ipcw_pp()` |
| Estimate rates, risk differences, risk ratios and cumulative incidence | `TTEEnrollment$rates()`, `$risk_difference()`, `$survival_curve(scale = "cumulative_failure")` |
| Make the figures and tables of a study | [Figures and tables of a study](https://papadopoulos-lab.github.io/swereg/articles/tte-exhibits.html) |
| Set the worker count for one pipeline stage | `default_n_workers()` |

## Two acronyms, two meanings

TTE names the method, and it is the prefix on `TTEPlan`, `TTEDesign` and
`TTEEnrollment`. One emulated target trial (ETT) is one cell of the plan
grid: one outcome, one follow-up duration, one enrollment. ETT is always
countable. Write "one ETT" or "12 ETTs".

## Documentation

Full reference, vignettes and release notes:
https://papadopoulos-lab.github.io/swereg/

Start with these vignettes, in this order. The site lists the rest.

1. [Create and analyse a skeleton](https://papadopoulos-lab.github.io/swereg/articles/skeleton-concept.html) covers the person-week grid, manual workflow and survival analysis.
2. [R6 class overview](https://papadopoulos-lab.github.io/swereg/articles/r6-class-overview.html) introduces the six classes.
3. [Skeleton pipeline](https://papadopoulos-lab.github.io/swereg/articles/skeleton-pipeline.html) explains the four phases and incremental rebuilds.
4. [TTE workflow](https://papadopoulos-lab.github.io/swereg/articles/tte-workflow.html) takes a study from YAML to estimates. See [TTE terms](https://papadopoulos-lab.github.io/swereg/articles/tte-nomenclature.html) for definitions.

At the R console use `vignette("skeleton-concept")`, `vignette("r6-class-overview")`, `vignette("skeleton-pipeline")`, `vignette("tte-workflow")` and `vignette("tte-nomenclature")`.

The writeit guide [Writing a manuscript](https://www.rwhite.no/writeit/articles/writing-a-manuscript.html) explains how to use results in a paper. The [guide to blocks](https://www.rwhite.no/writeit/articles/set-up-the-files.html) explains how to check that counts sum to a total.

## Citation

```
Papadopoulos Lab (2026). swereg: longitudinal skeletons and target
trial emulation for Swedish registry data. R package.
https://github.com/papadopoulos-lab/swereg
```
