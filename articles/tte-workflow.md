# TTE workflow

Run a target trial emulation (TTE) from [skeleton
files](https://papadopoulos-lab.github.io/swereg/articles/skeleton-pipeline.md)
to per-protocol (PP) and intention-to-treat (ITT) estimates. Start with
[method
choice](https://papadopoulos-lab.github.io/swereg/articles/tte-choice.md)
and [qualification at time
zero](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#qualification-at-time-zero).
See
[Terms](https://papadopoulos-lab.github.io/swereg/articles/tte-nomenclature.md)
for classes, columns and file names.

One enrollment can serve several outcomes and horizons. Each combination
is an emulated target trial (ETT). For example, changing the outcome
changes the analysis files but reuses the imputed enrollment.

![Stage s1 writes the raw and imputed enrollments. Stage s2 reads the
imputed file and writes the two analysis panels. Stage s3 stores results
in the plan for export.](tte-workflow_files/figure-html/stages-1.png)

Figure 1. Main files for enrollment 01 and ETT00001. A plus sign marks
the optional feasibility check and the export.

## The spec YAML

Save this example as `spec_v001.yaml`. The clinical team can review the
decisions that the code reads.
[`tteplan_read_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_read_spec.md)
returns a nested list and rejects undeclared
[keys](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#every-declared-key-path).

This new-user example compares statin initiation with no initiation at
ages 40 to 75. Primary prevention here excludes previous myocardial
infarction or stroke. The study requires a prior LDL measurement and
excludes anyone with recorded statin use or initiation in an earlier
week. Compare the sequential trials of [Hernan et al. (2008) and Danaei
et
al. (2013)](https://papadopoulos-lab.github.io/swereg/articles/tte-comparison.html#the-papers).

``` yaml
study:
  title: "Statins for primary prevention of cardiovascular events"
  principal_investigator: "..."
  description: "..."
  implementation:
    project_prefix: "statins_primary_prevention"
    version: "v001"

inclusion_criteria:
  isoyears: [2010, 2023]
  criteria:
    - name: "Prior LDL cholesterol measurement"
      rationale: "Primary prevention decisions need a recorded lipid panel"
      type: has_event
      implementation:
        source_variable: lab_ldl
        window: lifetime_before_baseline

exclusion_criteria:
  - name: "Prior myocardial infarction (ICD-10 I21-I24)"
    rationale: "Primary prevention cohort: no prior CVD events"
    implementation:
      source_variable: osd_i21_to_i24
      window: "lifetime_before_baseline"
      computed: true

  - name: "Prior stroke (ICD-10 I60-I61, I63)"
    rationale: "Primary prevention cohort: no prior CVD events"
    implementation:
      source_variable: osd_i60_i61_i63
      window: "lifetime_before_baseline"
      computed: true

  - name: "Prior statin use (ATC C10AA)"
    rationale: "New-user design: no prior statin use"
    implementation:
      source_variable: rx_c10aa
      window: "lifetime_before_baseline"
      computed: true

  - name: "Prior statin initiation"
    rationale: "A later initiation cannot start a new-user trial"
    implementation:
      type: no_prior_value
      source_variable: rd_statin_status
      value: initiated
      window: lifetime_before_baseline

confounders:
  - name: "Age (continuous)"
    implementation:
      variable: rd_age_continuous

  - name: "Sex"
    implementation:
      variable: ri_sex

  - name: "Diabetes in past year (ICD-10 E10-E14)"
    implementation:
      source_variable: osd_e10_to_e14
      window: 52
      computed: true

  - name: "Hypertension in past year (ICD-10 I10-I15)"
    implementation:
      source_variable: osd_hypertension
      window: 52
      computed: true

outcomes:
  - name: "Myocardial infarction (I21-I24)"
    implementation:
      variable: osd_i21_to_i24

  - name: "Stroke (I60, I61, I63)"
    implementation:
      variable: osd_i60_i61_i63

follow_up:
  - { label: "1 year",  weeks: 52 }
  - { label: "3 years", weeks: 156 }
  - { label: "5 years", weeks: 260 }

min_expected_events_per_arm_per_year: 5    # number >= 0
period_width: 4                            # weeks per enrollment period
admin_censoring_isoyearweek: "2025-01"     # last ISO week of follow-up
death_var: rd_death_any_cause              # TRUE in the week of death

enrollments:
  - id: "01"
    name: "Statin initiation vs none, age 40-75"
    family: "Main"
    observed_var:
      sentinel: row_presence
    intervention_tolerance_weeks: 0
    comparator_tolerance_weeks: 0
    additional_inclusion:
      - type: age_range
        min: 40
        max: 75
        implementation:
          variable: rd_age_continuous
    treatment:
      arms:
        intervention: "Statin initiation"
        comparator:   "No statin"
      implementation:
        comparator_to_intervention_ratio: 5
        variable: rd_statin_status
        intervention_value: initiated
        comparator_value: not_initiated
        seed: 4
```

- `family` groups
  [enrollments](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#the-enrollment-family)
  on the Results and Sensitivity sheets. The treatment block gives the
  two values of `rd_statin_status`, the sampling ratio and seed.
- The
  [washout](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#washout)
  checks `rd_statin_status` for any earlier `initiated` value. The first
  initiation can qualify. A later one cannot, even if `rx_c10aa` shows
  no use. The separate `rx_c10aa` exclusion covers earlier use without
  recorded initiation. Neither rule counts the current week.
- For exclusions, clinicians review `name` and `rationale`. The
  implementation names the source column and
  [window](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#the-windows).
  An infarction excludes for prior history only. A lookback of `104`
  covers the previous 104 weeks. A future infarction is an
  [outcome](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#an-exclusion-on-an-outcome-variable).
  A non-outcome condition relevant regardless of timing can instead
  exclude on the whole record.
- `rd_age_continuous` already exists. The [computed
  confounders](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#confounder-entries)
  use rolling windows like exclusions. For diabetes the derived
  indicator is TRUE if no record of diabetes occurs in the preceding 52
  weeks.
- To compare durations of treatment, give an enrollment the design
  [clone_censor_weight](https://papadopoulos-lab.github.io/swereg/articles/tte-clone-censor-weight.html#what-a-study-writes).
  The stages below have the same calls.
- Check
  [observation](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#the-keys-every-enrollment-must-declare)
  and the [death
  column](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#the-death-column)
  before use.

## s0. Build the plan

The project examples require an existing `RegistryStudy` with the named
columns. Substitute your directories. Resolve any findings before you
create the plan.

### Document sources

For documents, complete the [study
fields](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#the-study-question-and-reporting-choices)
and supply this list at s0. The study supplies the public text and the
table of variable definitions.

``` r
sources <- list(
  registers = register_description,
  dates = dates_of_coverage,
  population = covered_population,
  reused_identifiers = rule_for_reused_identifiers,
  variables = definitions
)
```

Each text field MUST contain one nonempty string. `variables` is a data
frame with these character columns.

- `variable` gives the exact skeleton column name once.
- `label` gives the display name.
- `source` identifies the register.
- `definition` describes the measurement or derivation.
- `codes` gives the registry code list, or `NA_character_` for a
  variable without codes. Codes MUST agree with the code registry.

Include treatment, observation, death, outcomes, eligibility, washouts,
confounders and subgroups. Include `isoyear` and each input to a
combined outcome or computed confounder. Omit generated columns and the
`row_presence` sentinel. The plan takes the window and comparison of
each use from the specification.

For PRE2DUP treatment or washout columns, use these additional fields.
Omit those columns from `variables`.

``` r
sources$exposure <- mht::describe_lmed_v20261218(columns, pre2dup_categories)
sources$exposure_build <- build_record
```

Pass the unmodified description of the exact selected columns. The
independent record from the data build MUST contain these fields.

- `classifier` is `"add_lmed_v20261218"`.
- `package_version` is the exact version string from the build.
- `pre2dup_categories` is the set of categories from the build.
- `columns` lists the columns from the build. It MAY include unused
  columns.

The classifier, version and category set MUST agree with the
description. The installed version cannot establish the version of the
build.

### Create the plan

``` r
library(data.table)
spec_path <- "/path/to/spec/spec_v001.yaml"
swereg::tteplan_check_spec(spec_path)
study <- swereg::registrystudy_load("/path/to/meta")
plan <- swereg::tteplan_from_spec_and_registrystudy(
  study = study,
  candidate_dir_spec = dirname(spec_path),
  candidate_dir_tteplan = "/path/to/plans/my_study",
  candidate_dir_results = "/path/to/results",
  spec_version = "v001",
  project_id = "my_study",
  document_sources = sources
)
plan$ett[, .(ett_id, enrollment_id, outcome_var, follow_up, file_analysis)]
plan$save()
```

Expect six ETTs. The first three cover infarction at 52, 156 and 260
weeks. The next three cover stroke. `project_id` overrides the filename
prefix. The first PP file is `my_study_analysis_ETT00001.qs2`.

s0 reads the YAML and code registry. It validates the first skeleton
batch, or announces that it skips validation if the first file is
absent. Validation can stop or warn. It checks these inputs.

- Column presence, including outcome names. The outcome check reads no
  outcome values.
- Treatment, washout and categorical confounder values. Messages can
  give prevalent-user week counts or unlisted categories.
- Observation and death column types, and missing weekly death
  indicators.

The plan retains `document_sources` across save, load and specification
reload. You MAY omit the list for computation alone. Direct and
automatic writers stop before they change documents if study fields or
sources are missing or inconsistent.

Before continuing, choose [when to
register](https://papadopoulos-lab.github.io/swereg/articles/tte-methods-sap.html#when-to-register).
Save the plan after each direct stage call. The separate [Slurm
commands](#running-a-stage-under-slurm-tte_stage) save it automatically.

## s1. Enroll and estimate treatment weights

``` r
plan$s1_generate_enrollments_and_ipw(n_workers = 4L)
plan$save()
```

The first loop shares work across ETTs with the same `enrollment_id`.
The plan supplies one `TTEDesign` per enrollment. The workers use
subprocesses.

1.  s1a reads each skeleton batch and records eligible candidates,
    attrition and a cache. Batches run in parallel.
    [`tteplan_apply_exclusions()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_apply_exclusions.md)
    checks ISO years, global inclusion, additional inclusion, global
    exclusion and additional exclusion [in
    order](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#eligibility-criteria).
    Computed columns follow the rules of
    [`tteplan_apply_derived_confounders()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_apply_derived_confounders.md).
2.  s1b applies any [rare-condition
    rule](https://papadopoulos-lab.github.io/swereg/articles/tte-methods-sap.html#the-rare-condition-rule).
3.  s1c pools candidates across batches for each enrollment. It uses the
    [arm
    classification](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#assignment-procedures)
    and [comparator
    draw](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#comparator-draw)
    and saves counts. Sampling can reduce computation compared with full
    cloning. See the
    [comparison](https://papadopoulos-lab.github.io/swereg/articles/tte-comparison.html#enrollment-and-trial-construction).
4.  s1d builds trial panels from cached data and selected ids, in
    parallel across enrollments and batches.
5.  s1e combines panels with
    [`tteenrollment_rbind()`](https://papadopoulos-lab.github.io/swereg/reference/tteenrollment_rbind.md),
    one enrollment at a time. It writes `file_raw` before imputation and
    `file_imp` after weighting.

### Inspect an enrollment

These calls show the individual `TTEEnrollment` operations. In this
separate example, four people initiate and eight do not. Each
contributes one eligible week and two weeks of follow-up. A 2:1 draw
uses all eight comparators. The study pipeline uses its own pooled draw.

``` r
library(data.table)
person_week_data <- CJ(id = 1:12, isoyearweek = c("2020-01", "2020-02", "2020-03"))
person_week_data[, `:=`(
  eligible = isoyearweek == "2020-01", exposed = id <= 4,
  age = 50 + id %% 4L, outcome = FALSE
)]
my_design <- swereg::TTEDesign$new(
  treatment_var = "exposed", time_treatment_var = "exposed",
  eligible_var = "eligible", observed_var = list(sentinel = "row_presence"),
  outcome_vars = "outcome", confounder_vars = "age",
  follow_up_time = 2L, period_width = 1L
)
enrollment <- swereg::TTEEnrollment$new(
  data = person_week_data, design = my_design, ratio = 2
)
enrollment$enrollment_stage
#> [1] "enrolled"
entry_confounder_cols <- paste0(".tte_entry__", my_design$confounder_vars)
enrollment$s1_impute_confounders(confounder_vars = entry_confounder_cols)
enrollment$s1b_fill_followup_confounders()
enrollment$s2_ipw()
enrollment$s3_truncate_weights()
enrollment$data[tstart == 0, .N, by = exposed]
#>    exposed     N
#>     <lgcl> <int>
#> 1:    TRUE     4
#> 2:   FALSE     8
stopifnot(uniqueN(enrollment$data$id) == 12L)
```

Passing `ratio` calls the private enrollment method. Expect `"enrolled"`
before any numbered step. The panel uses `tstart` and `tstop` and splits
at [confounder
changes](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#confounder-changes).

The default `impute_fn` draws one hot-deck value per missing recruitment
snapshot. The fill carries observed values forward. See [missing
data](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#missing-data).
A custom function MUST fit only baseline rows and impute only the
supplied snapshot columns.

The default [treatment
model](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#treatment-weights)
gives stabilised weights by logistic regression on confounders and
enrollment period. The pipeline truncates at the 1st and 99th
percentiles.

Audit the raw and imputed files with
[`tteenrollment_fill_summary()`](https://papadopoulos-lab.github.io/swereg/reference/tteenrollment_fill_summary.md).
It compares aggregates and counts filled rows and person-trials by
confounder. The imputed enrollment stores `$fill_summary`. Both fill
counts and treatment truncation use the reported follow-up range.

## s2. Prepare both panels

``` r
plan$s2_generate_analysis_files_and_ipcw_pp()
plan$save()
```

The second loop uses one worker by default. Increase `n_workers` to
process ETTs in parallel. Each worker reads `file_imp` and calls
`$s4_prepare_for_analysis()` for each estimand. The active outcome
becomes `event`.

Follow-up stops at the earliest of the outcome event, death, loss to
follow-up, the administrative end of study and the horizon. Death
without the outcome is a competing event. PP also stops at [protocol
deviation](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#protocol-deviation).

- `file_analysis` holds the PP panel with [censoring
  weights](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#censoring-weights)
  for loss, deviation while observed and deviation at time zero. It
  retains each factor and their product. The combined weight
  `analysis_weight_pp` remains intact. The copy
  `analysis_weight_pp_trunc` uses the 1st and 99th percentiles.
- `file_analysis_itt` holds the ITT panel without censoring weights.

The specification workbook describes [calendar
time](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#time-terms)
as follows.

> Adjusted for in the treatment model and the time-zero censoring model
> through a term in the trial: a natural spline for 4 or more trials, a
> factor for 2 or 3 trials, and no term for 1 trial. Also adjusted for
> in the denominators of the loss and deviation censoring models,
> through a term in the calendar period of follow-up. In the treatment
> model and the time-zero censoring model, a factor or a linear term
> replaces a spline that cannot be fitted.

### Feasibility after s2: `$s3_feasibility()`

Use feasibility before s3 to select comparisons and horizons for
registration. It reads the same analysis files, weights, horizons and
threshold as s3. The same code applies the [minimum-events
rule](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#minimum-events-rule)
without estimating effects. See [what the verdict
reveals](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#planning-and-feasibility).

``` r
plan$s3_feasibility(n_workers = 4L)
plan$save()
plan$write_documents("feasibility")
```

Inspect `plan$feasibility` and `feasibility.xlsx` in `plan$dir_results`.
The workbook has eight required sheets and two conditional sheets in
this order.

1.  **Study Specification** gives the design, variables and codes.
2.  **Arm sizes** sums eligible person-trials by arm over trials per
    enrollment. Compare the available and requested ratios and the
    numbers drawn. Red and a console message mean fewer eligible
    comparators than intervention person-trials. Even 1:1 is impossible.
    Consider reversing the arms in a new specification if the question
    permits it. Yellow means a comparator pool still short of target
    despite at least as many comparators. Check availability within
    periods too.
3.  **Coverage (whole dataset)** gives each column’s role and number of
    people from the `$process_skeletons()` summary. Red means zero
    people. Check the delivery and codes. A candidate below `min_n` here
    guarantees exclusion. Zero means the exclusion removes nobody.
4.  **Coverage (ETT)** flags three problems in red. Within enrollment, a
    criterion removes nobody or an arm lacks a baseline confounder
    level. Check persons removed and baseline person-trials by arm.
    Within an ETT the outcome passes no cut. Otherwise read the largest
    passing cut.
5.  **Attrition by arm** gives person-trials remaining and removed per
    comparison, arm and eligibility step.
6.  **Rare conditions by comparison** appears with
    `rare_condition_rule`. Each candidate has an s1 decision (adjusted
    or excluded) and each comparison’s smaller baseline count of people
    across arms. The last row counts candidates below `min_n`.
7.  **Minimum events** colour codes the largest passing PP cut per
    comparison, outcome and follow-up year, including all preceding
    years.
8.  **Longest reportable** gives horizons by outcome and threshold. Read
    [alternative
    cuts](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#planning-and-feasibility)
    without rerunning. Both sheets show
    [exemptions](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#the-minimum-events-exemption)
    and [subgroup
    levels](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#the-subgroups-key).
9.  **Table 1 (filterable)** combines unweighted baseline summaries
    across comparisons with an autofilter.
10. **Protocol adherence** appears when any enrollment has an adherence
    table. See [counts and
    percentages](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#protocol-adherence).

Both horizon sheets use whole-dataset coverage. An outcome with zero
people has blank black cells. A comparison name turns grey for any
inclusion, exclusion or confounder column with zero people. Counts of 1
to 4 count as present.

## s3. Analyse and export

``` r
plan$s3_analyze()
plan$results_summary()
plan$save()
plan$get_estimates()
plan$export_tables()
```

s3 checks run stamps and stores results in the plan. Read [Risks, RD and
RR](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.md) for
estimation. The risk difference is the risk in the intervention arm
minus the risk in the comparator arm. The risk ratio divides the first
risk by the second. Both intervals use bootstrap samples of persons.

Export writes `results.qs2`, `feasibility.xlsx`, `tables.xlsx` and
[study
documents](https://papadopoulos-lab.github.io/swereg/articles/tte-methods-sap.html#the-files-that-swereg-writes).
The feasibility sheets stay in `feasibility.xlsx`. The sheets in
`tables.xlsx` are Overview, Specification, Flow, Table 1, Results,
Subgroups, Sensitivity and Data checks.

### Inspect one analysis file

For a direct PP calculation, take the first ETT. Use `x_` for grid
values to distinguish them from data columns. Each estimator takes the
weight column first. The panel already identifies the outcome.

``` r
i <- 1L
x_ett_id <- plan$ett$ett_id[i]
x_outcome <- plan$ett$outcome_var[i]
x_file_analysis <- file.path(plan$dir_tteplan, plan$ett$file_analysis[i])
enrollment <- swereg::qs2_read(x_file_analysis)
enrollment$rates(weight_col = "analysis_weight_pp_trunc")
rd_result <- enrollment$risk_difference(weight_col = "analysis_weight_pp_trunc")
enrollment$survival_curve(weight_col = "analysis_weight_pp_trunc")
```

Inspect arm [rates and
units](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#counts-and-rates),
horizon contrasts and cumulative incidence by arm and stop time. Loop
over `seq_len(nrow(plan$ett))` for this grid and label outputs by
`x_ett_id` and `x_outcome`. Direct calls bypass the study reporting
rule.

### Effect modification by a baseline subgroup

For [subgroup
inference](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#heterogeneity-and-subgroups),
choose a categorical confounder with at least two levels. The statin
example uses `ri_sex`.

``` r
enrollment$rd_by_subgroup(
  weight_col = "analysis_weight_pp_trunc",
  subgroup_var = "ri_sex",
  seed = 1
)
```

Inspect risks and contrasts by level. A joint Wald test assesses whether
the risk differences are equal across levels. Read `em_pvalue` and
`em_status` for the p-value or reason for withholding. To include both
estimands in the pipeline, declare
[subgroups](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#the-subgroups-key)
before s0 and inspect `plan$get_subgroups()` after s3.

### Running a stage under Slurm: `tte_stage()`

Use one script per job. This s1 example loads `tteplan.qs2` from the
first existing directory.

``` r
# s1.R, submitted as its own Slurm job
swereg::tte_stage(
  "s1",
  dir_tteplan = c(
    "/mnt/share/plans/my_study",
    "/local/plans/my_study"
  ),
  n_workers = 6L
)
```

Choose `"s1"`, `"s2"`, `"feasibility"` or `"s3"`. Both s1 and s3 print
TARGET after saving. s3 also prints the results summary before saving.
Feasibility writes the study documents after saving. See
[`?tte_stage`](https://papadopoulos-lab.github.io/swereg/reference/tte_stage.md)
for the full sequence. s3 saves the plan but requires a separate export.

Name every argument in `...`. The methods differ in argument order.
Positional forwarding could silently bind the wrong parameter. Unknown
names fail before a network read.

For project `s0_init.R` scripts,
[`tte_s0_flags()`](https://papadopoulos-lab.github.io/swereg/reference/tte_s0_flags.md)
accepts `--check` or `--feasibility`. It rejects both together and
unknown arguments.

### The TARGET checklist

`plan$print_target_checklist()` maps the specification to the 21 items
of [Cashin et al. (2025)](https://doi.org/10.1001/jama.2025.13350).
Complete the marked narrative items and submit the reviewed checklist as
a manuscript supplement. It documents reporting completeness. It cannot
validate the analysis.

### Reproducibility via provenance

s0 and s1 each call `study$assert_skeletons_consistent()` before use.
The check stops if `identity_hash` differs across batches or from the
current study pipeline. Setting `check_skeletons = FALSE` skips that
call. Editing `ICD10_CODES` and rebuilding some batches could then mix
old and new results silently.

The plan references the skeletons. Each `pipeline_hash()` covers the
framework, trim, phase order, randvars sequence and code fingerprints.
The order lists framework, codes and randvars. Phase 1b trims the fresh
base before codes. `Skeleton$trim_fn_hash` records it separately. Commit
each `spec_vNNN.yaml` and use `git log` to trace changes between runs.

### Stored enrollments and plans

Saved R6 objects retain their original methods. An older schema can
therefore fit different [time
terms](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#time-terms)
without warning. Before enrollment schema 10, each interval used the
confounders of its first week.
[`qs2_read()`](https://papadopoulos-lab.github.io/swereg/reference/qs2_read.md)
refuses enrollments below schema 11 and plans below schema 8. Rebuild
the plan with s0, then rerun s1, s2 and s3.

See
[`?TTEPlan`](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md),
[`?TTEEnrollment`](https://papadopoulos-lab.github.io/swereg/reference/TTEEnrollment.md),
[`?TTEDesign`](https://papadopoulos-lab.github.io/swereg/reference/TTEDesign.md),
[Comparison with papers and
packages](https://papadopoulos-lab.github.io/swereg/articles/tte-comparison.html)
and
[Validation](https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html).
