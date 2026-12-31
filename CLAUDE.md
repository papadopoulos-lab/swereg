# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## Communication Style
Do not oversell capabilities (e.g., static parsing of R files). When the user pushes back on a claim or design critique, seriously re-evaluate rather than defending the initial position. Treat pushback as signal that the first answer was likely wrong.

## Project overview

**swereg** is an R package for manipulating and analyzing Swedish healthcare registry data in epidemiological research. It creates longitudinal data skeletons with ISO year-week structure and integrates multiple Swedish health registries (NPR, LMED, Cause of Death). The package is optimized for gender dysphoria research but works for general registry analysis.

## Development commands

### Core development workflow
```r
# Load package functions during development
devtools::load_all(".")

# Generate documentation
devtools::document()

# Check package integrity (includes tests, examples, documentation)
devtools::check()

# Alternative: Use R CMD check (more comprehensive, CRAN-style)
R CMD check .

# Build and install
devtools::build()
devtools::install()
```

### Testing and development scripts
```r
# Generate fake data (run once or when data structure changes)
source("dev/generate_fake_data.R")

# Regenerate the validation evidence (see the table below for the run time)
# R_MAX_VSIZE=20G Rscript dev/generate_validation_evidence.R --max-workers=16

# Load required libraries for manual testing
library(data.table)
devtools::load_all(".")
```

## How long the checks take

Measured on uppsala (6 cores, R 4.5.2) in October 2026. testthat runs the
test files in parallel processes (`Config/testthat/parallel` in
`DESCRIPTION`). `TESTTHAT_CPUS` sets the number of processes, and
`TESTTHAT_PARALLEL=FALSE` runs the files in one process.

| Check | How to run it | Time |
|:--|:--|:--|
| One test file | `testthat::test_file()` after `pkgload::load_all(".")` | `test-vignette-claims.R`: 0.8 s, and 6 s with the package load |
| Fast validation tier | `tests/testthat/test-validation-fast.R` | 389 to 394 s for 4 cells (2026-10-09), with `TESTTHAT_CPUS=1` and with `TESTTHAT_CPUS=2`. The load average was 8.0 to 11.3 on 6 cores while a Slurm reclean ran. |
| Full suite, parallel | `NOT_CRAN=true TESTTHAT_CPUS=4`, then `testthat::test_local(".")` | 1,157 s for 8,112 passing expectations with 4 processes (2026-10-11), while another project's test suite ran on the same machine. 744 s for 7,473 expectations on 2026-10-08, with a load average of 1.45 to 4.44. |
| Full suite, serial (measured before the suite ran in parallel) | `NOT_CRAN=true`, every `tests/testthat/test*.R` through `testthat::test_file()` | 2,236 s for 7,395 expectations (phase 5d); 2,624 s for 7,454 expectations while `R CMD check` ran |
| `R CMD check --no-manual --as-cran` (measured with serial tests) | `R CMD build .` (75 s), then check the tarball with `NOT_CRAN=true` | 1,847 s including the build (2026-10-08); the tests take 27 min of it in elapsed time (33 min of CPU), the fast tier included |
| Full validation tier | `SWEREG_RUN_VALIDATION=true`, `tests/testthat/test-validation-full.R` | 2,388 s with 4 workers: 707 s for the bias cells, 541 to 578 s for each of the 3 RD coverage cells |
| The other opt-in files | `test-tte_coverage.R` and `test-tte_stress_matrix.R`, same variable | 961 s and 418 s, measured while other jobs ran |
| Evidence regeneration | `R_MAX_VSIZE=20G Rscript dev/generate_validation_evidence.R --max-workers=16` | 346 min on bench (20 cores, 2026-12-25), as four calls with `--parts`: 35 min for `0,1,2,3,4`, 150 min for `6`, 117 min for `5` and 44 min for `7`. One worker needs about 1.2 GB. Part 7 needs about 27 GB. Part 6 needs the comparison packages in `~/.cache/swereg-validation-lib`. |

The risk difference tests compare the reference calculations with independent event simulations. Run `Rscript dev/simulate_rd_truths.R` from the package root to regenerate `tests/testthat/fixtures/rd-simulated.csv`. The script needs no swereg estimator. The plan tests standardise to the enrolled person-trials in each panel.

Run the checks that match the change:

- **Documentation or reporting only** (vignettes, roxygen, `NEWS.md`,
  generated prose): run the test files of the change, then `R CMD check`
  before you push.
- For a [validation claim](#validation-evidence), run `tests/testthat/test-vignette-claims.R` in a checkout and under `R CMD check`.
- **An estimator change**, that is, any file in `.VAL_ESTIMATOR_FILES` of
  `tests/testthat/helper-tte_validation.R`: run the test files of the change
  and the fast tier while you work, and the full suite before you commit.
  Before a release, regenerate the evidence and run the full tier. The
  always-on `test-validation-evidence-version.R` fails while
  `$meta$estimator_hash` differs from the source.
- **A comment-only edit to an estimator file**: no regeneration.
  `val_estimator_hash()` hashes the parsed code of each file, so an edit to
  comments, roxygen, whitespace or blank lines leaves the hash unchanged.
- **A version bump**: no regeneration. The evidence stands until the parsed
  code of an estimator file changes.

## Validation evidence

The website articles `tte-validation` and `tte-comparison` read `vignettes/tte-validation-evidence.rds`. After an estimator change, run `dev/generate_validation_evidence.R` and commit the new evidence with the change. The script uses the same simulation, reference and fit helpers as the tests in `tests/testthat/`.

| Comparison | Test file | When it runs |
|---|---|---|
| TrialEmulation and swereg | `test-tte_validation_matrix.R` | CI |
| Stress scenarios | `test-tte_stress_matrix.R` | Fast subset in CI, full set with `SWEREG_RUN_VALIDATION=true` |
| Plan results | `test-tteplan_truth_matrix.R` | Smaller samples in CI, full factorial with `SWEREG_RUN_PLAN_MATRIX=true` |
| Coverage calibration | `test-tte_coverage.R` | `SWEREG_RUN_VALIDATION=true` |
| Exact risks | `test-validation-fast.R` | CI, inside `R CMD check` |
| Exact risks and coverage | `test-validation-full.R` | `SWEREG_RUN_VALIDATION=true` |

The workflow `.github/workflows/validation.yml` sets both variables. It runs weekly, on `v*` tags and on demand.

- `test-validation-evidence-version.R` compares the stored estimator hash with the MD5 of the parsed estimator source.
- `test-validation-packages.R` checks the package comparisons against the stored evidence.
- `test-vignette-claims.R` recalculates the values in `vignettes/validation-claims.R` at each horizon, including under `R CMD check`. In a checkout it also checks the executable claims in both website articles. A contradiction stops the article build.

### Evidence for clone-censor-weight

The article `tte-clone-censor-weight` reads `vignettes/tte-ccw-evidence.rds` and `vignettes/tte-ccw-evidence-scale.rds`. `dev/ccw_evidence.md` states the criteria, and `dev/ccw_evidence_scale_plan.md` the runs by number of outcomes.

- `Rscript dev/check_ccw_evidence.R` is the gate. It passes only when the misses are exactly the 18 of `CCW_ACCEPTED`. Do not change a criterion or that list without a decision of the maintainer.
- The gate and `test-ccw-evidence.R` fail when the parsed code of `R/tte_ccw_*.R`, of a file in `.VAL_ESTIMATOR_FILES` or of the simulation helper changes. Run `dev/generate_ccw_evidence.R` again then. The plan estimates 6.7 hours on 10 cores.

## Architecture and data flow

### Two-step workflow pattern
swereg follows a two-step approach:

1. **Create the skeleton**: Build the time grid, integrate raw registry data, and derive analysis-ready variables
2. **Analyse the skeleton**: Collapse to the right granularity (e.g., weekly → yearly) and run analyses

### Core pattern: longitudinal skeleton + sequential data integration
1. **Skeleton Creation**: `create_skeleton()` builds time-structured framework with individual IDs and ISO weeks
2. **Sequential Data Addition**: Use specialized functions to add different data types
3. **data.table Optimization**: All operations use data.table for efficient processing of large datasets

### Key integration functions (in typical order of use)
- `add_onetime()` - Baseline/demographic data (one record per person)
- `add_annual()` - Annual data for specific years (e.g., socioeconomic status)
- `add_diagnoses()` - NPR diagnosis data with ICD-10 codes (hospital visits)
- `add_operations()` - Surgical procedure codes from NPR
- `add_rx()` - LMED prescription data with ATC codes and treatment periods
- `add_cods()` - Cause of death information

### Swedish registry context
- **NPR** (National Patient Register): Specialist healthcare (inpatient `sv` and outpatient `ov`)
- **LMED** (Prescribed Drug Register): Prescription medications with ATC codes
- **SCB** (Statistics Sweden): Demographics and socioeconomic data
- **Cause of Death Register**: Mortality data with ICD-10 codes
- Uses `cstime` package for Swedish ISO time standards

## Critical data processing rules

### Always apply make_lowercase_names() with date cleaning
**ESSENTIAL**: All imported data must be processed with `swereg::make_lowercase_names()` before use. Its `date_columns` argument converts the named columns to Date:

```r
# Read data
data <- fread("file.txt")  # or haven::read_sas() etc.

# REQUIRED: Apply lowercase transformation with date cleaning.
# Name the date columns in lowercase: an uppercase name warns.
swereg::make_lowercase_names(data, date_columns = "indatum")

# The data is now safe to use with swereg functions. `indatum` is a Date.
swereg::add_diagnoses(skeleton, data, id_name = "lopnr", ...)
```

This transforms column names like `LopNr` → `lopnr`, `ATC` → `atc`, `INDATUM` → `indatum`, and converts specified date columns to Date class.

### Swedish date parsing
Swedish registry dates come in different precision levels. The `make_lowercase_names()` function with `date_columns` parameter handles:

```r
# Apply make_lowercase_names with date parsing
swereg::make_lowercase_names(data, date_columns = "indatum")

# Custom defaults for missing date parts
swereg::make_lowercase_names(data, date_columns = "indatum", 
                            default_month_day = "0101", default_day = "01")
```

**Date format handling:**
- **4 characters (YYYY)**: Year only → adds July 1st by default
- **6 characters (YYYYMM)**: Year-month → adds 15th by default  
- **8 characters (YYYYMMDD)**: Full date → uses as-is
- **Special cases**: "0000" → "0701", "00" → "15"

### Expected column names after make_lowercase_names()
- **Person IDs**: `lopnr` (SCB), `lopnr` (NPR after transformation), `p444_lopnr_personnr` (LMED)
- **Dates**: `indatum` (admission), `utdatum` (discharge), `edatum` (prescription), `dodsdat` (death)
- **Note**: Date columns are converted to Date class in place when date_columns parameter is used
- **Diagnosis codes**: `hdia` (main), `dia1`, `dia2`, etc. (secondary), `ekod1`, etc. (external causes)
- **Operation codes**: `op1`, `op2`, etc.
- **Prescription codes**: `atc` (drug code), `fddd` (treatment duration)

### Reserve column slots before a write into a caller's table

- A NEW write into a caller's data.table MUST call `.ensure_dt_alloc()`
  (`R/dt_alloc.R`). Size it by the columns held at once, temporaries included.
- **A function that may add columns MUST return the table, and every holder of
  that table MUST assign the return.** The rebind is a convenience and it fails
  on an expression such as `identity(sk)`, because there is no binding to write
  to. The return value is the only route the columns have there.
- The rebind reaches the IMMEDIATE caller only, so a helper that wraps such a
  call MUST reserve the slots itself or return the table.
- Two slot figures, both in `R/dt_alloc.R`. A SKELETON gets
  `.DT_ALLOC_SPARE_SLOTS`, which is 4096. Every other data.table gets
  `.DT_ALLOC_NESTED_SLOTS`, which is 1024. A plan holds many small tables and
  each free slot costs 16 bytes, used or not. Do not read
  `options(datatable.alloccol)`.
- **State the applier's guarantee in exactly these three parts.** Every
  column the entry declares is present. The four structural columns satisfy
  `identical()`, attributes included. No pre-existing column is dropped, and none is replaced
  by a new vector. **Do not write "in-place mutation is enforced".** A
  registered function holds a reference to the skeleton and can write into an
  existing vector, and nothing sees that.
- `.validate_columns_kept()` (`R/validation_helpers.R`) decides replacement by
  COLUMN address, never by header address. `setalloccol()` moves the header
  and keeps every column vector. An entry MAY replace a column it declares,
  because registration makes ownership unique.
- **The four structural columns are compared by VALUE, once per entry.** A
  `:=` that keeps the column type writes into the existing vector, so neither
  the row count nor the address moves. One snapshot is cheap relative to a
  code entry.
- **`register_codes()` and `register_derived_codes()` check two things.**
  Every group an entry names MUST be in `group_names`. No column an entry
  generates MAY be generated by another entry.
- **A group with no rawbatch row still calls `fn`, with the zero-row table.**
  `save_rawbatch()` writes a file per group per batch, and
  `payload_for_batch()` yields a zero-row slice when no person matches.
  `.entry_columns(reg)` MUST be present once an entry has run, because
  `$apply_code_entry()` records the entry straight afterwards.
- **A failed entry leaves its partial writes on the in-memory skeleton.**
  There is nothing to roll back to. `$process_skeletons()` never writes that
  batch and halts the run, so no partial batch reaches disk.
- Why the rule exists, and how to reproduce the failure it prevents:
  `vignettes/custom-add-functions.Rmd`, section "Column-slot headroom".
- The registry path is pinned by `tests/testthat/test-dt-alloc-registry.R`.

## Package data for development

The package includes synthetic Swedish registry data for development and examples:
- `fake_demographics` - SCB demographics (`lopnr`, `fodelseman`, `DodDatum`)
- `fake_annual_family` - SCB annual family data (`lopnr`, `FamTyp`)
- `fake_diagnoses` - Combined diagnoses with SOURCE column (inpatient/outpatient/cancer)
- `fake_prescriptions` - LMED prescription data (37 columns)
- `fake_cod` - Cause of death registry data
- `fake_person_ids` - Reference list of person identifiers

Load with: `data("fake_demographics")` etc.

**Note**: These are synthetic datasets designed to replicate the structure and characteristics of real Swedish registry data while maintaining confidentiality and privacy.

## Code patterns

### Typical analysis workflow
```r
# 1. Create skeleton: annual rows to 2000, weekly rows 2001-01..2020-53
skeleton <- create_skeleton(ids, isoyear_min = 2001, isoyearweek_max = "2020-53")

# 2. Add baseline data
demographics <- fread("demographics.csv")
swereg::make_lowercase_names(demographics, date_columns = "FodelseMan")
add_onetime(skeleton, demographics, "lopnr")

# 3. Add longitudinal data
hospital_data <- haven::read_sas("hospital.sas7bdat")
swereg::make_lowercase_names(hospital_data, date_columns = "INDATUM")
add_diagnoses(skeleton, hospital_data, "lopnr", diags = list(
  "depression" = c("^F32", "^F33"),
  "anxiety" = c("^F40", "^F41")
))

# 3b. Optional: Track diagnoses by source (inpatient/outpatient) separately
# Filter the dataset before calling add_diagnoses() for source-specific tracking
inpatient_data <- hospital_data[source == "inpatient"]
add_diagnoses(skeleton, inpatient_data, "lopnr", diags = list(
  "depression_inpatient" = c("^F32", "^F33")
))
outpatient_data <- hospital_data[source == "outpatient"]
add_diagnoses(skeleton, outpatient_data, "lopnr", diags = list(
  "depression_outpatient" = c("^F32", "^F33")
))

# 4. Add prescriptions
prescriptions <- fread("prescriptions.txt")
swereg::make_lowercase_names(prescriptions, date_columns = "EDATUM")
add_rx(skeleton, prescriptions, "lopnr", drugs = list(
  "antidepressants" = c("^N06A")
))

# 5. Create row-independent (ri_*) variables from first occurrences
# Age at first depression diagnosis
make_rowind_first_occurrence(skeleton,
                            condition = "depression == TRUE",
                            value_var = "age",
                            new_var = "ri_age_first_depression")

# Year of first antidepressant prescription
make_rowind_first_occurrence(skeleton,
                            condition = "antidepressants == TRUE",
                            value_var = "isoyear",
                            new_var = "ri_isoyear_first_antidep")
```

### Pattern matching for medical codes
- **Literal prefixes**: `add_*` matches via `startsWith()` on literal prefixes (no regex). Write `"F640"` for any code beginning with F640. Do NOT prefix with `^` -- that is a regex anchor and will never match under `startsWith()`. No check warns about it.
- **Bracket expansion**: Bracket / character-class / range patterns are accepted directly. `expand_code_list()` in `R/expand_codes.R` expands them before the match: `"I2[0-5]"` -> `c("I20","I21","I22","I23","I24","I25")`; `"FN[ABCDEGW][0-9][0-9]"`; `"!302[A-Z]"`. Multiple bracket groups in one pattern produce the Cartesian product.
- **Exclusions**: Use `!` prefix to exclude (e.g., `"!F640"`).
- **Multiple patterns**: Combine in vectors (e.g., `c("F640", "F648", "F649")`).
- **Historical codes**: ICD-9 uses `[A-Z]` suffixes, ICD-8 uses comma delimiters.

## Data Variable Types and Transformations

### Understanding rd_ (row-dependent) vs ri_ (row-independent) variables

In longitudinal registry data analysis with swereg, every derived variable
is classified into two fundamental shapes, distinguished by a short name
prefix:

- **`rd_`** (row-dependent): Variables that can change over time for a person
- **`ri_`** (row-independent): Variables that are fixed per person

This distinction is crucial for effective analysis: many phase-3 randvars
steps convert `rd_` variables into `ri_` variables by capturing a value at
a specific moment (e.g., age at first diagnosis).

### Examples of Variable Types

**Row-dependent (`rd_*`) Variables:**
- `rd_education`: Education level (can improve over time)
- `rd_income_inflation_adjusted`: Annual income (changes yearly)
- `rd_age_continuous`: Continuous age (increases each week)
- `rd_civil_status`: Can change on marriage, divorce, bereavement
- `f64_diag`: Had diagnosis this week (TRUE/FALSE by time period, produced
  by a phase-2 code registration)

**Row-independent (`ri_*`) Variables:**
- `ri_age_first_dx`: Age at first diagnosis (fixed once occurred)
- `ri_isoyear_first_dx`: Year of first diagnosis (historical fact)
- `ri_birthcountry`: Birth country (never changes)
- `ri_register_tag`: Person's role in study (case, control, etc.)
- `ri_age_death`: Age at death (fixed once occurred)

### Helper Function: make_rowind_first_occurrence()

The `make_rowind_first_occurrence()` function simplifies the common
pattern of creating `ri_*` variables from the first occurrence of a
condition:

```r
# Year of first F64 diagnosis
make_rowind_first_occurrence(skeleton,
                            condition = "f64_diag == TRUE",
                            value_var = "isoyear",
                            new_var = "ri_isoyear_first_f64")

# More complex condition
make_rowind_first_occurrence(skeleton,
                            condition = "f64_diag == TRUE & ri_is_amab == FALSE",
                            value_var = "rd_age_continuous",
                            new_var = "ri_age_first_f64_afab")
```

**Function features:**
- Automatically handles temp variable creation and cleanup
- Uses `first_non_na()` for robust aggregation across all variable types
- Includes comprehensive input validation and clear error messages
- Works with any condition that can be evaluated in data.table syntax

### Common rd_ → ri_ transformation patterns

```r
# Manual pattern (traditional approach)
skeleton[condition_is_true, temp := value_to_capture]
skeleton[, new_ri_var := first_non_na(temp), by = .(id)]
skeleton[, temp := NULL]

# Helper function pattern (recommended)
make_rowind_first_occurrence(skeleton, "condition_is_true", "value_to_capture", "new_ri_var")
```

### Integration with swereg workflow

The `rd_`/`ri_` concept maps onto the `RegistryStudy$process_skeletons()`
pipeline. That pipeline runs four numbered phases, and phase 1b writes no
`rd_` or `ri_` column:

1. **Phase 1 -- framework**: produces the base time grid and
   structural censoring. Usually includes `rd_age_continuous`.
2. **Phase 1b -- trim**: the one declared place that may delete skeleton
   rows. It runs on a fresh base only.
3. **Phase 2 -- codes**: produces code-derived columns (`os_*`,
   `osd_*`, `rx_*`, `op_*`) that are de-facto row-dependent.
4. **Phase 3 -- randvars**: the heavy lifting for `rd_` -> `ri_`
   transformations. Typical randvars steps add both time-varying
   LISA demographics (`rd_education`, `rd_income_inflation_adjusted`,
   `rd_civil_status`) and row-independent first-occurrence variables
   (`ri_age_first_dx`, `ri_isoyear_first_dx`).

`.PHASE_ORDER` holds three names and `Skeleton$trim_fn_hash` pins the trim
separately, so the order carries three entries while the pipeline runs four
phases. See "Refactoring: what breaks silently".

### Naming conventions

- Use `rd_*` prefix for time-varying variables
- Use `ri_*` prefix for time-invariant variables
- Be descriptive: `ri_age_first_e11` not `ri_age`
- Include context: `ri_isoyear_first_diagnosis` not `ri_year`

### Best Practices

**Always validate `ri_*` variables:**
```r
# Check that ri_* variables are actually row-independent
skeleton[, .(unique_values = uniqueN(ri_age_first_e11)), by = .(id)]
# Should return 1 for all persons (all rows have same value)
```

**For detailed examples and patterns**, see the variable types vignette:
```r
vignette("skeleton-concept", package = "swereg")
```

## TTE (Target Trial Emulation) system

### Spec-driven configuration
`tteplan_read_spec()` parses a YAML study specification. Required top-level sections: `study`, `enrollments`, `outcomes`, `follow_up`, `min_expected_events_per_arm_per_year`, `period_width`, `admin_censoring_isoyearweek`, `death_var`. Optional: `inclusion_criteria`, `exclusion_criteria`, `confounders`, `open_questions`, `rare_condition_rule`, `standing_methods`, `subgroups`, `target_trial`. Every other key is refused, and the message lists the keys its
context accepts. A retired key name gets that message too.

**Do not keep compatibility code for a retired spec key or an old plan format.** When a key is
renamed, the old name is refused as an unknown key, and no migration message names the new
one. A plan that an older swereg built is refused by `tteplan_load()`, and the fix is to rerun
s0. swereg 27.3.12 removed the last such shims: the `legacy` key class, the plan-load rename of
`horizon_rule` and `sparse_rule`, the 27.2.14 status prefix and the `$reload_spec()` fallback
for plans without the design keys. Record a rename in `NEWS.md` under "Breaking changes"
instead.

Key spec structure:
- **study**: title, PI, `description`, `implementation.project_prefix`
- **inclusion_criteria.isoyears**: `[start, end]` — global ISO year range filter
- **exclusion_criteria**: list with `name` and an `implementation` block. `implementation.source_variable` names one skeleton column or a list of them. `implementation.window` is `"lifetime_before_baseline"`, `"lifetime_before_and_after_baseline"`, a number of weeks, or `"N year(s)"`. A washout declares `implementation.type`, `no_prior_value` or `only_prior_value`. `tteplan_read_spec()` refuses `lifetime_before_and_after_baseline` on an outcome variable, because that window reads the weeks after time zero
- **min_expected_events_per_arm_per_year**: the minimum-events rule, one number of at least 0. An arm fails a 52-week follow-up year when its expected events under the null fall below that number. One failed year up to the horizon withholds the risk difference, risk ratio and number needed to treat of that estimand (`R/tte_horizon_rule.R`)
- **period_width**: the width in weeks of the enrollment period and of each follow-up interval, one integer of at least 1. It sets `plan$period_width`
- **admin_censoring_isoyearweek**: the administrative censoring week, one string `"YYYY-WW"` with a week from 01 to 53. Follow-up includes that week. It sets `plan$global_max_isoyearweek`
- **death_var**: the skeleton column that is `TRUE` in the week of death from any cause, one column name. A death without the outcome is a competing event, so each risk is a cumulative incidence. The risk difference is then a total effect, which includes an effect through death (`R/tte_risk_curve.R`)
- **enrollments**: each MAY set `family`, a display label for the Summary sheet. When one enrollment sets it, every enrollment MUST set it. Each has `id`, `observed_var`, `intervention_tolerance_weeks`, `comparator_tolerance_weeks`, `treatment`, `additional_inclusion` (e.g. age range) and `additional_exclusion`. `treatment.implementation` holds `variable`, `intervention_value`, `comparator_value`, `comparator_to_intervention_ratio` and `seed`
- **enrollments, `design`**: `sequential` (the default) or `clone_censor_weight`. The second MUST have `treatment.regimes`, one entry for each duration arm, with `min_weeks` and an optional `id` and `name`. `min_weeks` counts from the week in which treatment starts. Both tolerances MUST be 0. A sequential enrollment MUST NOT have `regimes` (`R/tteplan_spec_ccw.R`)

### What a spec rule computes: `.TTE_SPEC_RULE_FORMS`

`.TTE_SPEC_SCHEMA` lists the keys a spec may carry. `R/tteplan_spec_forms.R` lists
what a rule built from them computes: every rule form, every window form, and
what no rule can express. `vignette("tte-spec-schema")`, section "What each rule
computes", renders all of it from that file, and runs each worked case through
the real reader and compiler.

- **A change that adds, removes or alters a rule form, a window form or a
  limit MUST change `R/tteplan_spec_forms.R` in the same commit.** That covers a
  new rule type, a new case of `.tte_apply_eligibility_batch()`, a new window
  string, a new block that accepts a rule, and a change to what a column holds.
- `tests/testthat/test-tteplan-spec-forms.R` fails when a reader type or an
  evaluator case has no form, when an example is refused in a block its form
  names, when a worked case gives another result, and when the vignette stops
  reading the registry. It cannot see a new limit, so add one by hand to
  `.TTE_SPEC_NOT_EXPRESSIBLE`.
- **Never write a rule's behaviour into the vignette as prose.** Add it to the
  form's fields, so the test checks it and the vignette prints it.
- Answer "can the spec do X?" from that vignette section, not from memory.

### Key TTE functions, one per file

- `tteplan_read_spec(path)` in `R/tteplan_read_spec.R`: parses and validates the YAML, converts windows to weeks
- `tteplan_apply_exclusions(skeleton, spec, enrollment_spec)` in `R/tteplan_apply_exclusions.R`: applies the isoyear filter from `spec$inclusion_criteria$isoyears`, then the global `inclusion_criteria$criteria`, the enrollment's `additional_inclusion`, the global `exclusion_criteria`, and the enrollment's `additional_exclusion`
- `tteplan_apply_derived_confounders(skeleton, spec)` in `R/tteplan_apply_derived_confounders.R`: computes rolling-window indicators for `computed: true` confounders
- `tteplan_validate_spec(spec, skeleton)` in `R/tteplan_validate_spec.R`: checks the spec's columns, treatment values and subgroups against one skeleton batch. It warns on soft issues, stops on hard issues, then runs the prevalent-user check
- `tteplan_from_spec_and_registrystudy(study, candidate_dir_spec, candidate_dir_tteplan, candidate_dir_results, spec_version, ...)` in `R/tteplan_from_spec.R`: this is s0. It reads `spec_<spec_version>.yaml` from the first existing `candidate_dir_spec`, and creates a TTEPlan with the full ETT grid. `study` is a `RegistryStudy`

### R6 classes

Each class is defined in one file and extended with `Class$set()` in siblings.

- **TTEDesign** (`R/r6_ttedesign.R`): holds `confounder_vars`, `time_treatment_var`, `eligible_var`
- **TTEEnrollment** (`R/r6_tteenrollment.R`): data plus design, lifecycle stages `pre_enrollment` -> `enrolled` -> `analysis_ready`. Five public methods carry step-number prefixes: `$s1_impute_confounders()`, `$s2_ipw()` and `$s3_truncate_weights()` in `R/r6_tteenrollment_weighting.R`, `$s1b_fill_followup_confounders()` in `R/tteenrollment_fill.R`, and `$s4_prepare_for_analysis()` in `R/r6_tteenrollment.R`. `$s4_prepare_for_analysis()` calls the private `s5_prepare_outcome()` and, for the per-protocol estimand, the private `s6_ipcw_pp()`. A panel row ends where a confounder changes (`R/tte_split_rows.R`), so one follow-up interval can have several rows. They share `period_id`, and code MUST NOT assume one row per interval
- **TTEPlan** (`R/r6_tteplan.R`): ETT grid. The three pipeline methods `$s1_generate_enrollments_and_ipw()`, `$s2_generate_analysis_files_and_ipcw_pp()` and `$s3_analyze()` live in `R/r6_tteplan_pipeline.R`

## Production workflow pattern

### RegistryStudy pipeline
For production-scale pipelines, use the `RegistryStudy` R6 class which handles
rawbatch creation, skeleton processing (framework, trim, codes, randvars),
and incremental rebuilds. See `vignette("skeleton-pipeline")` for details.

### Production example scripts
The `example/` directory contains production-style workflow implementations:
- `example/R_generic_v002/` - Helper functions for batched processing
- `example/Run_generic_v002.R` - Main production workflow script
- Individual project scripts showing real-world usage patterns

**Key principles:**
- **Batch processing**: Split individuals into groups via `RegistryStudy$set_ids()`
- **Incremental rebuilds**: Only changed pipeline steps re-run
- **Memory management**: Rawbatch files keep large datasets out of RAM during skeleton processing

## Key dependencies

**Imports**: `DESCRIPTION` holds the list. The core ones are batchit, data.table, cstime, qs2, R6, mgcv, openxlsx and yaml.
**Development**: devtools, usethis, testthat
**Note**: The package uses the base pipe `|>`, not magrittr `%>%` (requires R ≥ 4.1)

## Version control and release management

### REQUIRED: version updates
Whenever code is updated, **BOTH** of the following must be done:

**A) Update the version in `DESCRIPTION`. The scheme is `YY.M.D`, a two-digit-year CalVer that
runs AHEAD of the calendar.**

**Read this before you bump. Never derive a version from today's date.** swereg started on
`YY.M.D`: `26.6.22` was minted on 2026-06-22. It drifted ahead, because a second release on one
day bumps past the published number rather than reuse it. `26.8.7` through `26.8.11` were all
minted on 2026-08-03. Today's date is therefore BEHIND the version, so a date-derived bump is a
downgrade.

To bump:

1. Read the current `Version:` line from `DESCRIPTION`. Never hardcode a version in `CLAUDE.md`
   or in a brief.
2. Increment the third component by one. The month MAY roll early instead, and it has:
   `26.8.21` became `26.9.0` on 2026-08-15, and `26.9.2` became `26.10.0` the same day.
3. Verify with `package_version()` that the new version is greater than the old one. That is the
   one hard requirement. A check by eye does not meet it.

A version that decreases is a silent downgrade, and R then refuses to install it.

```r
old <- package_version(read.dcf("DESCRIPTION")[1, "Version"])
new <- package_version("<the version you are about to write>")
new > old   # MUST be TRUE
```

The sibling packages in the `cs*` family use `YYYY.M.D`, with a four-digit year. **Do not carry
their scheme here, and do not carry this one there.** Mixing them is a silent downgrade:
`package_version("26.8.6") > package_version("2026.8.3")` is FALSE.

**B) Update NEWS.md with changes:**
```markdown
# swereg YY.M.D

## Bug Fixes
* Fixed issue with...

## New Features  
* Added function for...

## Documentation
* Updated vignette for...
```

### Version format rules
- Use `YY.M.D` format (e.g., `25.1.5` not `25.01.05`)
- Remove all leading zeroes from month and day
- Update both DESCRIPTION and NEWS.md simultaneously
- Document all user-facing changes in NEWS.md

### Git configuration requirements
Before working with this repository, ensure git is properly configured:

```bash
# Required identity configuration
git config --global user.email "hello@rwhite.no"
git config --global user.name "Richard Aubrey White"

# Required signing configuration for security
git config --global commit.gpgsign true
git config --global gpg.format ssh
git config --global user.signingkey ~/.ssh/id_ed25519.pub

# Required merge behavior
git config --global pull.rebase false
```

**Note**: Adjust the SSH key path if working in a different environment. The signing key should point to the public SSH key file.

### Git commit message format
**REQUIRED**: All commit messages must follow this format (NO Claude/AI attribution):

```
Brief description of changes

- Bullet point of change 1
- Bullet point of change 2  
- Bullet point of change 3
```

**NEVER include**:
- Claude/AI attribution
- "Generated with Claude Code" 
- "Co-Authored-By: Claude"
- Any mention of AI assistance

**Guidelines**:
- Use standard commit message format: "Add feature X", "Fix bug in Y", "Update documentation"
- Focus on what was changed, not who/what made the change
- Example: "Add fake Swedish registry datasets" (not "Claude added fake datasets")
- All commits must be signed (configured above)

## GitHub actions and documentation

### Automated pkgdown documentation
The repository includes GitHub Actions that automatically:
- Build pkgdown documentation on every push to main/master
- Deploy to GitHub Pages at: `https://papadopoulos-lab.github.io/swereg/`
- Include all vignettes, function documentation, and news updates

### Setup requirements (one-time)
1. **Enable GitHub Pages**: Go to Settings > Pages > Source: "GitHub Actions"
2. **Permissions**: Ensure Actions have write permissions (Settings > Actions > General)
3. **Branch Protection**: Configure main/master branch as default

### Local pkgdown development
```r
# Install pkgdown if not already installed
install.packages("pkgdown")

# Build site locally to preview
pkgdown::build_site()

# Open in browser
pkgdown::preview_site()
```

The site automatically includes:
- Function reference with examples
- Vignettes as "Articles" 
- News/changelog from NEWS.md
- Automatic linking between functions

## Vignettes structure

The package vignettes follow a progressive learning structure:

### Manual workflow and classes
- `vignette("skeleton-concept")` covers the person-week grid, variable types, registry data, aggregation and survival analysis.
- `vignette("r6-class-overview")` describes the R6 classes.

### Skeleton add functions
- **Built-in add functions**: `vignette("builtin-add-functions")`
- **Custom add functions**: `vignette("custom-add-functions")`

### Pipeline (production)
- **Skeleton pipeline**: `vignette("skeleton-pipeline")` - R6-based RegistryStudy with incremental rebuilds
- **Caching and resume**: `vignette("caching-and-resume")` - what invalidates what
- **TTE workflow**: `vignette("tte-workflow")` - Target trial emulation workflow

### Target trial emulation reference
- `vignette("tte-spec-schema")`: the specification schema
- `vignette("tte-eligibility")` covers eligibility, arm assignment, qualification and the comparator draw.
- `vignette("tte-follow-up")` covers intervals, outcomes, ties and censoring.
- `vignette("tte-matched-sets")` covers repeated copies and clustering.
- `vignette("tte-nomenclature")`: nomenclature
- `vignette("tte-choice")` covers method choice.
- `vignette("tte-clone-censor-weight")` covers the design for treatment duration, and its simulations.
- `vignette("tte-weights")` covers treatment and censoring weights, time terms and missing data.
- `vignette("tte-risks")` covers estimands, assumptions, risk estimation and inference.
- `vignette("tte-reporting")` covers the minimum-events rule and adherence counts.
- [Validation](https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html) and [Comparison with papers and packages](https://papadopoulos-lab.github.io/swereg/articles/tte-comparison.html) appear only on the website.
- `vignette("tte-methods-sap")` covers preregistration, the OSF form, the SAP, manuscript methods and the generated study documents.

### Generated study documents
- `TTEPlan$write_documents()` writes `osf_autogenerated`, `sap_autogenerated`, `methods_autogenerated` and `results_autogenerated`. `R/tteplan_documents.R` holds the step, and `R/tteplan_documents_<name>.R` each text.
- Edit shared methods in `inst/templates/paragraphs.md`. Write the present tense first, as in `{{is|was}}`.
- Read the censoring settings with `.doc_ipcw_settings()`. Each s3 result carries its settings. Before s3, the plan holds them with the s2 run stamp.
- Use `<!-- use name -->` in `sap.md` and `methods.md`. The article `tte-methods-sap` gives the commands to inspect the installed template and references.
- `.doc_table_widths()` sets the column widths of every table from its content, as dashes of the separator line. `inst/templates/table-widths.lua` gives them to pandoc, whose CommonMark reader ignores them, and puts an empty paragraph before and after each table. The "Table" style of `inst/templates/reference.docx` sets a 9-point font and every border.
- `.sap_images()` adds the timeline and the flow diagram after `.doc_fill()`. The flow uses the first reported comparison. Keep the Markdown images beside the SAP.
- The headings of `sap.md` follow the list "What each study SAP states" of `tte-methods-sap`. `test-documents-sap.R` compares them.

## Function documentation improvements

Exported functions carry:
- **@family tags**: Functions grouped by purpose (data_integration, skeleton_creation, data_preprocessing)
- **@seealso sections**: Cross-references to related functions and vignettes
- **Runnable examples**: All examples use synthetic data included in the package
- **Comprehensive parameter documentation**: Clear descriptions of expected inputs and outputs
- **Academic tone**: Professional, objective language appropriate for scientific software
- **Better return value descriptions**: Explicit documentation of side effects and modifications

## CRAN submission preparation

### Critical requirements checklist
Before CRAN submission, always verify:

1. **Remove non-portable files**: Delete Synology-specific `@eaDir` directories
2. **URL consistency**: Ensure DESCRIPTION and .onAttach use same GitHub organization URLs
3. **Test coverage**: Add comprehensive tests with testthat (aim for >80% coverage)
4. **Runnable examples**: Convert all `\dontrun{}` to executable examples using fake data
5. **LICENSE year**: Update to current year
6. **Clean inst/ directory**: Only keep files referenced by package functions
7. **Dependencies**: Use `@importFrom` or verify cstime:: usage is documented

### CRAN check workflow
```r
# Standard package check
devtools::check()

# REQUIRED: CRAN compliance check
R CMD check . --as-cran

# Only run rhub when explicitly requested (requires manual review)
# rhub::rhub_check()
```

## Package organization best practices

### Conceptual function separation
Organize functions by conceptual purpose, not just technical similarity:

- **Data transformation** (`R/data_transformations.R`): functions that change data meaning or structure, such as `make_rowind_first_occurrence`
- **Column helpers** (`R/helper_functions.R`): the `first_non_na` and `min_with_infinite_as_na` family
- **One file per exported workflow function**: `R/create_skeleton.R`, `R/add_onetime.R`, `R/add_annual.R`, `R/add_diagnoses_and_operations.R`, `R/add_rx.R`, `R/make_lowercase_names.R`, `R/parse_swedish_date.R`

### Dual formatting systems approach
When creating packages that may serve different audiences (local vs international), consider implementing dual formatting systems:

- **Separate by use case**: Group functions by intended audience rather than technical similarity
- **Consistent API patterns**: Use parallel naming (`format_*_as_local` vs `format_*_as_international`) 
- **Internal helper functions**: Create shared internal functions with `@noRd` to avoid namespace clutter
- **Comprehensive testing**: Include comparison tests that verify differences between formatting systems
- **Clear documentation**: Use vignettes to demonstrate differences with side-by-side examples

**Example application to swereg**: If implementing output formatting for Swedish research (domestic) vs international publication, separate functions would improve discoverability and prevent formatting errors in different contexts.

### pkgdown structure principles
```yaml
# Group by conceptual purpose in _pkgdown.yml
- title: Data transformation
  desc: Functions for transforming data structure and creating derived variables
- contents:
  - make_rowind_first_occurrence

- title: Utility functions  
  desc: Helper functions for data processing
- contents:
  - make_lowercase_names
  - parse_swedish_date
```

## Refactoring: what breaks silently

A refactor can break each invariant below with no error and no warning. Read the named file
before you change it. Some of these carry a pinning test and some do not. Read the subsection
rather than assume. Invariants 1, 2, 4 and 7 name their tests. Invariant 8 names the test files
that pin parts of the generated text.

Every item names a file and a symbol, checked against the tree on 2026-10-11.

### 1. Hash a function only after `utils::removeSource()`

`.hash_function()` in `R/code_identity.R` runs `fn <- utils::removeSource(fn)` before it calls
`digest::digest()`. `body(fn)` carries a srcref when R parses the function with
`keep.source = TRUE`, and carries none under `Rscript`. So one unchanged function gives two
digests across the two sessions, and every batch rebuilds.

The `R-CMD-check` job of the shared pptemplate workflow sets `R_KEEP_PKG_SOURCE: yes`. So CI
matches an interactive session, and both differ from a plain `Rscript` run.

`tests/testthat/test-registrystudy.R` pins it, under the label
`a function's hash does not depend on keep.source`.

### 2. `.fingerprint_entry()` reads `fn` with `[[`, never `$`

`.fingerprint_entry()` in `R/code_identity.R` reads `reg[["fn"]]`. `$` does partial name
matching on a list. A derived code entry carries `fn_args` and no `fn`, so `reg$fn` resolves to
`fn_args`, and the fingerprint hashes the wrong object without stopping. Any dynamic field
access in the fingerprint path MUST use `[[`.

`tests/testthat/test-code_identity.R` pins the guard, under the label
`.fingerprint_entry stops on an entry with fn_args but no fn`.

### 3. `.PHASE_ORDER` holds three names on purpose

`.PHASE_ORDER` in `R/code_identity.R` is `c("framework", "codes", "randvars")`. The trim is
phase 1b, and `Skeleton$trim_fn_hash` pins it separately, so it stays out of the order. The
pipeline runs four numbered phases: 1 framework, 1b trim, 2 codes, 3 randvars.

A skeleton written before the `phase_order` field existed reads `NULL`. It MUST NOT compare
equal to the current order. The answer there is a full rebuild, never a replay.

### 4. The trim runs inside the rebuild block deliberately

`.process_one_batch()` in `R/pipeline_batch_workers.R` calls `study$trim_fn()` inside the
rebuild block. The gate above that block rebuilds whenever the trim identity changes, so the
trim only ever sees a fresh base.

Move that call outside the block and an unrelated code-registry edit re-runs the trim on data it
already trimmed. A trim that is not a pure predicate filter then deletes more rows on every such
edit, with no error.

`tests/testthat/test-trim-phase.R` pins the placement, under the label
`an unrelated edit does not re-run the trim on trimmed data`.

### 5. Five schema constants, all independent

| Constant | Value | File |
|---|---|---|
| `.REGISTRY_STUDY_SCHEMA_VERSION` | `7L` | `R/r6_registrystudy.R` |
| `.SKELETON_SCHEMA_VERSION` | `1L` | `R/r6_skeleton.R` |
| `.TTE_DESIGN_SCHEMA_VERSION` | `3L` | `R/r6_tteenrollment.R` |
| `.TTE_ENROLLMENT_SCHEMA_VERSION` | `11L` | `R/r6_tteenrollment.R` |
| `.TTE_PLAN_SCHEMA_VERSION` | `8L` | `R/r6_tteplan.R` |

Bump only the constant whose stored shape or meaning changed. The study version and the
skeleton version never merge. `.REGISTRY_STUDY_SCHEMA_VERSION` and
`.TTE_ENROLLMENT_SCHEMA_VERSION` were both `7L` until 27.3.26 by coincidence, so never move two
constants together.

### 6. `add_rx()` reads the skeleton's row set

`add_rx()` in `R/add_rx.R` derives `weekly_isoyearweek` from the skeleton it is handed. It then
marks only the `(id, isoyearweek)` pairs that `skel_pts` already holds. Its output therefore
depends on which rows exist when it runs, and row deletion has one declared home for that
reason. Check any change to phase ordering against `add_rx()`, and not against the hashes alone.

### 7. Every output uses the same stored risk differences and risk ratios

The `rd_by_subgroup` item of s3 stores the minimum-events decisions for each subgroup level in `sgrule_<variable>_<estimand>`.

`tests/testthat/test-no-rate-ratio.R` builds the plan through every stage. It checks the public interface, stored results, sheets, plots and documents for retired terms. It compares the retained values with the fixture from 27.3.49. Keep this fixture unchanged for #80.

`tests/testthat/test-forest-rd-results.R` compares the forest layers and the changed workbook cells with the estimates in that fixture. It uses the stored s3 inputs in `forest-input.qs2`. The feasibility records omit the weighted events of subgroup levels. The test reads these totals from `forest-events.csv`, calculated separately from the synthetic s2 panels.

### 8. Generated manuscript prose carries methods claims no test reads

`.plan_print_target_checklist()` in `R/tteplan_reporting.R` generates the TARGET checklist
methods text. `.build_consort_dot()` in `R/consort.R` generates the CONSORT diagram node labels.
Both reach a paper.

**Review generated prose by generating it.** Build a small plan. Print the checklist and the
labels. Read the sentences. The `paste0()` that builds them does not show you the sentence a
reader gets. A wrong sentence there is a false methods claim, produced automatically.

Five test files pin parts of the generated text:

- `tests/testthat/test-comparator-draw-naming.R` pins the assignment sentences of items 6c and 7c.
- `tests/testthat/test-tte_spec.R` pins the Item 8 attrition counts.
- `tests/testthat/test-cohort_flow.R` pins the CONSORT box labels.
- `tests/testthat/test-target-checklist-prose.R` pins the Causal contrasts sentences of items 6f
  and 7, which `.TTE_ESTIMANDS` drives.
- `tests/testthat/test-sparse-report.R` and `tests/testthat/test-spec-summary-rule-and-models.R`
  pin the rare-condition rule texts and the sentences that name the models the adjustment set
  enters.

A design word is a claim about the whole pipeline. Matching, stratification, weighting and
censoring each oblige something downstream. Check the obligation rather than re-read the step
that names it.

### 9. Three test-suite shapes to watch while you move code

**A test that reads the source tree skips under `R CMD check`.** Tests run from a built tarball
there, so the source tree is absent and the `skip_if()` fires. The file is then red locally and
green in CI. A current instance:

- `tests/testthat/test-batch_lockdown.R`, through
  `skip_if_not(dir.exists(r_dir), "R/ sources not present (installed package?)")`.

**Never match a short digit pattern against printed output.** `$print_spec_summary()` prints a
clock in `%H:%M:%S`. A clock holds `3:1` when the hour ends in 3 and the minute starts with 1,
as in `13:15:00`. It also holds `3:1` when the minute ends in 3 and the second starts with 1, as
in `00:23:10`. `1:3` follows the same two rules with the digits swapped. An enumeration of all
86400 clock values of a day gives 3210 matches in each direction, or 3.72%.

`tests/testthat/test-comparator-ratio-direction.R` matched a ratio with `fixed = TRUE` and was
flaky at that rate. The positive assertion failed worse: a clock alone satisfied it, so a
reversed ratio passed on any of those 3210 values. Commit `1199f2d` fixed it with the
digit-boundary matcher `.crd_ratio_hits()`.

**A green local suite is not a green CI run.** CI runs the package from the installed tarball,
and `pkgload::load_all()` runs it from source. Issue #11 records that shape.

swereg's own git history records one instance. Commit `12579f41` (2026-07-18) reports that
`R CMD check` on CI failed. Every dispatched item resolved to "a DIFFERENT code version". The
parent ran the installed package with no srcref, and the worker ran `load_all()` with one. That
commit message states that local tests missed it, because both ends called `load_all()`
symmetrically. It is the same srcref defect invariant 1 covers.

## Documentation standards

### Vignette title formatting
Use sentence case for all vignette titles and subtitles:
- ✅ "Variable types: rowdep vs rowind"
- ❌ "Variable Types: Rowdep vs Rowind"
- ✅ "Understanding the concept"
- ❌ "Understanding The Concept"

### Function documentation requirements
- Use `@family` tags for logical grouping
- Include `@seealso` references to related functions
- Provide runnable examples using package fake data
- Document side effects explicitly for functions that modify by reference

## Common issues and solutions

1. **Column name errors**: Always use `make_lowercase_names()` after reading data
2. **Missing cstime functions**: Install cstime package for Swedish time standards
3. **Large dataset memory**: Use data.table operations and avoid copying large datasets
4. **Date format issues**: Ensure dates are in Date class, not character
5. **ID mismatches**: Check that ID columns match between skeleton and data after name transformation
6. **CRAN submission failures**: Review checklist above and run `R CMD check . --as-cran`
7. **Vignette build errors**: Ensure all referenced columns exist in fake data examples
