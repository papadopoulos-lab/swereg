# TTEPlan class for trial generation planning

Bundles the ETT grid, skeleton file paths, and design column names into
a single object using a builder pattern. Create an empty plan with
`TTEPlan$new()`, then add ETTs one at a time with `$add_one_ett()`.
Supports `plan[[i]]` to extract the i-th enrollment spec for interactive
testing.

Design parameters (confounder_vars, person_id_var, treatment_var, etc.)
are stored per-ETT in the `ett` data.table, allowing different ETTs to
use different confounders or design columns. Within an enrollment_id
(same follow_up + age_group), design params must match.

## Computed properties

- max_follow_up:

  (read-only) The maximum `follow_up` across all ETTs. Used by
  `$enrollment_spec()` to set `design$follow_up_time` so that enrollment
  covers the longest follow-up per enrollment group. Returns `NA` when
  no ETTs have been added.

## Methods

- `$add_one_ett(...)`:

  Add one ETT row to the plan. Returns `invisible(self)`.

- `$save(dir)`:

  Save the plan to disk as `.qs2`. Returns `invisible(path)`.

- `$enrollment_spec(i)`:

  Extract the i-th enrollment spec as a list with design, age_range,
  etc.

- `$s1_generate_enrollments_and_ipw(...)`:

  Run Loop 1: skeleton files to trial panels + IPW.

- `$s2_generate_analysis_files_and_ipcw_pp(...)`:

  Run Loop 2: per-ETT IPCW-PP + analysis file generation.

- `$write_documents(stage)`:

  Write the study documents of one stage, such as the OSF
  preregistration form, from the stored plan. Returns the paths.

## The interval convention

Time zero is a landmark: the first week after the end of the enrollment
period. A person enters the trial only if they reach that week under
observation and have no enrollment outcome inside the enrollment period.
An outcome before the enrollment period excludes the person only where
an eligibility criterion says so. Follow-up starts there.

Every interval is `[tstart, tstop)`. The stop is exclusive. The person
leaves the risk set at `tstop`, and the row holds no part of that week.

Every duration is `tstop - tstart`. It never adds one. Three complete
four-week follow-up intervals span `[0, 12)`. That is 12 person-weeks,
and the intervals bill 4, 4 and 4. The inclusive convention bills 5, 5
and 5.

Every `weeks_to_*` column is a boundary on the same scale, counted from
time zero at week 0. `weeks_to_event`, `weeks_to_death`,
`weeks_to_protocol_deviation`, `weeks_to_loss`, `weeks_to_admin_end`,
`weeks_to_record_end` and `weeks_to_observation_gap` each name the first
week the person no longer contributes. A `weeks_to_record_end` of 9
means the person held follow-up weeks 1 to 9 and bills 9 person-weeks.

The `+ 1` belongs to the inclusive convention, where weeks 1 through 4
is `4 - 1 + 1 = 4`. Both are correct arithmetic. The two differ in
whether the stop belongs to the interval. A mix of them makes a silently
wrong denominator, so swereg MUST read every stop as exclusive.

One place adds a week, and it converts a calendar reading into a stop.
`admin_censor_isoyearweek` names the last week under study, and
[`difftime()`](https://rdrr.io/r/base/difftime.html) returns the whole
weeks between that week and the time-zero week. The stop is one week
later, because the person holds the whole of the administrative week.

`tests/testthat/test-interval-convention.R` pins `weeks_to_event`,
`weeks_to_protocol_deviation`, `weeks_to_loss`, `weeks_to_admin_end` and
`weeks_to_record_end`. `tests/testthat/test-competing-death.R` pins
`weeks_to_death`.

## See also

[`qs2_read()`](https://papadopoulos-lab.github.io/swereg/reference/qs2_read.md)
to load from disk

Other tte_classes:
[`TTEDesign`](https://papadopoulos-lab.github.io/swereg/reference/TTEDesign.md),
[`TTEEnrollment`](https://papadopoulos-lab.github.io/swereg/reference/TTEEnrollment.md)

## Public fields

- `project_prefix`:

  Character, string used for file naming.

- `ett`:

  NULL or a data.table with per-ETT columns. The column `s1_run_id`
  holds the id of the s1 run whose files s2 last wrote the analysis
  files from. It is absent before the first s2, and `NA` while s2 writes
  or after an s2 that failed. A later s1 run does not change it. s3
  refuses an ETT whose value differs from the current `s1_run_id` of the
  plan. The column `s2_run_id` holds the id of the s2 run that wrote the
  analysis files. It follows the same rules as `s1_run_id`, and it
  changes on every s2 run. s3 copies it into each result it stores. The
  logical column `feasibility_horizon` is `TRUE` on each horizon-only
  ETT, and `FALSE` on every other ETT. The spec key
  `feasibility_follow_up_weeks` adds a horizon-only ETT. The grid also
  adds one at the next whole year of a follow-up that is not a whole
  number of years. It adds none where the enrollment already has an ETT
  of that length.
  [`tteplan_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_load.md)
  gives a plan saved without the column the value `FALSE` on every ETT.

- `skeleton_files`:

  Character vector of skeleton file paths.

- `global_max_isoyearweek`:

  Admin censoring boundary.
  [`tteplan_from_spec_and_registrystudy()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_from_spec_and_registrystudy.md)
  sets it from the spec key `admin_censoring_isoyearweek`.

- `spec`:

  Parsed study spec (from
  [`tteplan_read_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_read_spec.md)),
  or NULL.

- `expected_skeleton_file_count`:

  Expected number of skeleton files, or NULL.

- `code_registry`:

  data.table from
  [RegistryStudy](https://papadopoulos-lab.github.io/swereg/reference/RegistryStudy.md)`$summary_table()`,
  or NULL.

- `document_sources`:

  The register and variable descriptions from
  [`tteplan_from_spec_and_registrystudy()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_from_spec_and_registrystudy.md),
  or `NULL` for computation alone.

- `expected_n_ids`:

  The number of distinct persons across all batches, or NULL. On a
  matched-set study these are the persons of the roster, not the
  skeleton IDs.

- `created_at`:

  POSIXct. When this plan was created.

- `registry_study_created_at`:

  POSIXct or NULL. When the source RegistryStudy was created.

- `skeleton_created_at`:

  POSIXct or NULL. When skeleton files were created (from first file's
  attribute).

- `period_width`:

  Integer, the width in weeks of the enrollment period (default: 4L).
  The same width sets each follow-up interval.
  [`tteplan_from_spec_and_registrystudy()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_from_spec_and_registrystudy.md)
  sets it from the spec key `period_width`.

- `enrollment_counts`:

  Named list of per-enrollment TARGET Item 8 data. Each element is a
  list with:

  attrition

  :   Long-format data.table (enrollment_period_id, criterion,
      n_persons, n_person_trials, n_intervention, n_comparator) showing
      cumulative attrition at each eligibility step. Includes a
      `"before_exclusions"` row with pre-filtering counts.

  matching

  :   data.table (enrollment_period_id, n_intervention_total,
      n_comparator_total, n_intervention_enrolled,
      n_comparator_enrolled).

- `output_dir`:

  Character. Directory where enrollment/analysis files are stored.

- `results_enrollment`:

  Named list of per-enrollment analysis results (keyed by
  enrollment_id).

- `results_ett`:

  Named list of per-ETT analysis results (keyed by ett_id).

- `spec_reloaded_at`:

  POSIXct or NULL. When `$reload_spec()` was last called to refresh
  cosmetic labels.

- `spec_reload_skipped_diffs`:

  Character vector of structural spec differences that `$reload_spec()`
  chose not to apply, or NULL.

- `sparse_decision`:

  The frozen decision of the spec's `rare_condition_rule`, or NULL when
  the spec has none or s1 has not run. s1b writes it. Read it through
  `$get_sparse_decision()`. It is a data.table with one row per
  candidate, in the order of `rare_condition_rule$candidates`:

  variable, label

  :   The computed confounder and its name.

  `n_<enrollment>_intervention`, `n_<enrollment>_comparator`

  :   The count of persons who hold the condition at baseline, per
      driving enrollment and arm. A person holds it when one of her
      eligible person-trials in that arm holds it at the recruiting
      week. The same person can count in both arms.

  smallest, smallest_enrollment, smallest_arm

  :   The smallest of those counts, and the enrollment and arm that hold
      it.

  threshold, decided_by

  :   `min_n`, and the driving enrollments.

  decision

  :   `"excluded"` when `smallest` is below `threshold`, and
      `"adjusted"` otherwise.

  decided_at

  :   When s1b ran.

  The decision is made from baseline counts in the eligible population,
  before the comparator draw and without follow-up outcomes.

- `sparse_counts`:

  The s1b counts of every enrollment, or NULL: one row per enrollment,
  candidate and arm, with `n_persons`, the persons who hold the
  condition at baseline among the eligible person-trials of that arm.
  The decision reads the driving enrollments only. The Rare conditions
  by comparison sheet of `feasibility.xlsx` shows every enrollment.

- `sparse_rule_hash`:

  The hash of the `rare_condition_rule` that made `sparse_decision`, or
  NULL. s1c, s2 and s3 stop when the hash of the rule in `spec` differs
  from it. `$export()`, `$export_tables()` and
  `$print_target_checklist()` stop on that difference too, when the plan
  holds a decision or a stored result. `$excel_spec_summary()` and
  `$print_spec_summary()` then show the rule as not decided yet.

- `s1_run_id`:

  The id of the last s1 run when that run completed, and NULL otherwise.
  The id is a digest of `sparse_decision` and `sparse_rule_hash`, then a
  token unique to the run. s1 sets it to NULL after its input checks,
  and drops `results_enrollment` and `results_ett` at the same point. s1
  sets the id after s1e writes every output. s2 and s3 stop unless the
  id matches the current decision. s2 copies the id into the `s1_run_id`
  column of `ett`, and s3 into each result it stores. `$export()`,
  `$export_tables()` and `$print_target_checklist()` stop when a stored
  result carries another id.

- `feasibility`:

  The result of `$s3_feasibility()`, or NULL when it has not run. It
  holds the decision of the minimum-events rule for each ETT and
  estimand, with the weighted person-years of each arm and window. It
  holds no event count, rate or expected events. `$s3_analyze()` does
  not read it. `$s1_generate_enrollments_and_ipw()` and
  `$s2_generate_analysis_files_and_ipcw_pp()` set it to NULL.

- `skeleton_summary`:

  The skeleton summary that s1 froze when it started, or NULL. A list of
  `columns` (the per-column person counts of `RegistryStudy$summary`),
  `built_at` and `swereg_version`. The Coverage (whole dataset) sheet of
  `feasibility.xlsx` reads it, so the counts describe the skeleton the
  ETTs were built from even after a reclean.

- `spec_version`:

  Character. Spec version tag (e.g. `"v003"`) that selects the YAML
  filename and the results sub-directory.

- `dir_tteplan_cp`:

  [CandidatePath](https://papadopoulos-lab.github.io/swereg/reference/CandidatePath.md)
  for the directory where `tteplan.qs2` and its companion
  enrollment/analysis files live.

- `dir_spec_cp`:

  [CandidatePath](https://papadopoulos-lab.github.io/swereg/reference/CandidatePath.md)
  for the directory containing the spec YAML (`spec_vXXX.yaml`).

- `dir_results_cp`:

  [CandidatePath](https://papadopoulos-lab.github.io/swereg/reference/CandidatePath.md)
  for the results base directory. `dir_results` (active binding) appends
  `spec_version` to this.

- `registrystudy`:

  Embedded
  [RegistryStudy](https://papadopoulos-lab.github.io/swereg/reference/RegistryStudy.md)
  R6 object. Owns the rawbatch and skeleton directory candidates;
  accessed via `plan$data_skeleton` and `plan$data_rawbatch`.

- `n_skeleton_files_limit`:

  Optional integer. When non-NULL,
  [`tteplan_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_load.md)
  caps `self$skeleton_files` to this many entries after refreshing them
  from `self$registrystudy`. Used for dev configs that only want a
  subset of skeletons.

## Active bindings

- `max_follow_up`:

  (read-only) Maximum follow_up across all ETTs.

- `dir_tteplan`:

  (read-only) Directory where `tteplan.qs2` is saved, resolved from
  `self$dir_tteplan_cp` on the current host.

- `dir_spec`:

  (read-only) Directory containing the spec YAML, resolved from
  `self$dir_spec_cp`.

- `dir_results_base`:

  (read-only) Results base directory, resolved from
  `self$dir_results_cp`. `dir_results` appends `spec_version`.

- `dir_results`:

  (read-only) Results directory with version suffix:
  `file.path(self$dir_results_base, self$spec_version)`.

- `tteplan`:

  (read-only) Full path to `tteplan.qs2`.

- `spec_path`:

  (read-only) Full path to the spec YAML (`spec_vXXX.yaml`) selected by
  `self$spec_version`.

- `spec_xlsx`:

  (read-only) Full path to `spec_<version>.xlsx` inside
  `self$dir_results`, where `<version>` is `self$spec_version`.

- `tables_xlsx`:

  (read-only) Full path to `tables.xlsx` inside `self$dir_results`.

- `data_skeleton`:

  (read-only) Delegates to `self$registrystudy$data_skeleton_dir`.

- `data_rawbatch`:

  (read-only) Delegates to `self$registrystudy$data_rawbatch_dir`.

## Methods

### Public methods

- [`TTEPlan$print_target_checklist()`](#method-TTEPlan-print_target_checklist)

- [`TTEPlan$write_documents()`](#method-TTEPlan-write_documents)

- [`TTEPlan$export_tables()`](#method-TTEPlan-export_tables)

- [`TTEPlan$export()`](#method-TTEPlan-export)

- [`TTEPlan$s3_feasibility()`](#method-TTEPlan-s3_feasibility)

- [`TTEPlan$s1_generate_enrollments_and_ipw()`](#method-TTEPlan-s1_generate_enrollments_and_ipw)

- [`TTEPlan$s2_generate_analysis_files_and_ipcw_pp()`](#method-TTEPlan-s2_generate_analysis_files_and_ipcw_pp)

- [`TTEPlan$s3_analyze()`](#method-TTEPlan-s3_analyze)

- [`TTEPlan$print()`](#method-TTEPlan-print)

- [`TTEPlan$print_spec_summary()`](#method-TTEPlan-print_spec_summary)

- [`TTEPlan$results_summary()`](#method-TTEPlan-results_summary)

- [`TTEPlan$get_estimates()`](#method-TTEPlan-get_estimates)

- [`TTEPlan$get_curves()`](#method-TTEPlan-get_curves)

- [`TTEPlan$get_baselines()`](#method-TTEPlan-get_baselines)

- [`TTEPlan$get_adherence()`](#method-TTEPlan-get_adherence)

- [`TTEPlan$get_attrition()`](#method-TTEPlan-get_attrition)

- [`TTEPlan$get_matching()`](#method-TTEPlan-get_matching)

- [`TTEPlan$get_subgroups()`](#method-TTEPlan-get_subgroups)

- [`TTEPlan$get_horizon_windows()`](#method-TTEPlan-get_horizon_windows)

- [`TTEPlan$get_protocol_table()`](#method-TTEPlan-get_protocol_table)

- [`TTEPlan$recompute_baselines()`](#method-TTEPlan-recompute_baselines)

- [`TTEPlan$slurm_job()`](#method-TTEPlan-slurm_job)

- [`TTEPlan$add_one_ett()`](#method-TTEPlan-add_one_ett)

- [`TTEPlan$enrollment_spec()`](#method-TTEPlan-enrollment_spec)

- [`TTEPlan$excel_spec_summary()`](#method-TTEPlan-excel_spec_summary)

- [`TTEPlan$reload_spec()`](#method-TTEPlan-reload_spec)

- [`TTEPlan$new()`](#method-TTEPlan-initialize)

- [`TTEPlan$check_version()`](#method-TTEPlan-check_version)

- [`TTEPlan$get_sparse_decision()`](#method-TTEPlan-get_sparse_decision)

- [`TTEPlan$save()`](#method-TTEPlan-save)

- [`TTEPlan$clone()`](#method-TTEPlan-clone)

------------------------------------------------------------------------

### `TTEPlan$print_target_checklist()`

Print a TARGET-aligned reporting checklist.

Generates a self-contained document following the TARGET Statement
(Cashin et al., JAMA 2025) 21-item checklist for transparent reporting
of target trial emulations. Each item includes the full TARGET
description, auto-filled content from the swereg spec where available,
and `[FILL IN]` placeholders for PI completion.

Item 6h states the minimum-events rule from
`spec$min_expected_events_per_arm_per_year`. The method stops, and names
`$s3_analyze()`, when a stored result was judged with another value.

#### Usage

    TTEPlan$print_target_checklist()

#### Returns

`invisible(NULL)`

------------------------------------------------------------------------

### `TTEPlan$write_documents()`

Write the study documents of one stage from the stored plan. No stage
runs again, so the method works on a plan that an earlier run saved.

#### Usage

    TTEPlan$write_documents(stage = c("feasibility", "results"))

#### Arguments

- `stage`:

  Character(1), `"feasibility"` (default) or `"results"`. The stage
  `"feasibility"` stops when `self$feasibility` is `NULL`, and
  `"results"` stops when the plan holds no result of `$s3_analyze()`.

#### Details

The method writes to `self$dir_results`. Every file name ends with
`_autogenerated`, because the next run of the same spec version writes
over the file. Edit a copy without that suffix.

The stage `"feasibility"` writes three documents. Their decisions of the
minimum-events rule come from `self$feasibility`.

- `osf_autogenerated.docx`, the OSF Preregistration form.

- `sap_autogenerated.docx`, the statistical analysis plan (SAP). It has
  one section for each item of the SAP checklist in
  [`vignette("tte-methods-sap")`](https://papadopoulos-lab.github.io/swereg/articles/tte-methods-sap.md).
  One table shows all eligibility steps by comparison. A matrix
  identifies each criterion and confounder. The SAP shows the study
  variables, data sources and selected exposure categories. It holds no
  person-years, event count or estimate.

- `methods_autogenerated.docx`, the manuscript methods from the
  installed template with the values of the study. It holds no
  person-years, event count or estimate.

The stage `"results"` writes two documents. Their decisions of the
minimum-events rule come from the stored results of `$s3_analyze()`.

- `results_autogenerated.docx`, the results section of a manuscript. It
  gives the effect estimates with the rounding of `tables.xlsx`, and
  rates per 10,000 person-years. It names each estimate that the rule
  withholds, and each result that s3 could not compute, with the stored
  reason. A risk difference without an interval reads "not reported".
  The risk difference for death reads "no such deaths" if nobody died
  without the outcome, and "no such deaths in one arm" if only one arm
  has none.

- `methods_autogenerated.docx`, written again.

The stage also writes `osf_autogenerated.docx` and
`sap_autogenerated.docx`, each only when the directory holds no Word
file and no Markdown file of that name. It never replaces or removes
one.

The documents describe the design of each comparison. In a study with
the sequential design and clone-censor-weight, a paragraph on one design
starts with its name. The results of clone-censor-weight are the risk in
each arm and one row for each contrast.

The SAP shows a timeline for each distinct schedule. Its flow diagram
shows persons and person-trials through enrollment for the first
reported comparison. Without DiagrammeR, DiagrammeRsvg or rsvg, the SAP
omits the flow diagram and gives one message. The Markdown version links
to PNG files in the same directory.

Supply the question, background, registration and reporting choices in
`study`. Supply the register and variable descriptions in
`document_sources`. For PRE2DUP, also supply the exposure evidence and
build record. The SAP includes the exposure methods, cited references
and fictional example. The OSF form and SAP each give the registration
statement once. Methods describe the planned analysis at feasibility.
Results give the primary estimate and the baseline summary for its
comparison. Each document identifies omitted comparisons and outcomes.

Reading or reloading the study fields requires Pandoc to check word
limits. A saved plan can still write Markdown without Pandoc.

The documents print the names and labels of the spec, and the codes of
the outcomes. They print no `description`, `rationale` or `target_trial`
text, because such a text can be an internal note. Comparisons with the
same arm labels are named by the `name` of their enrollment.

The `pandoc` program makes the Word file. Without `pandoc` on the
`PATH`, the method gives one warning and writes the Markdown text to a
file of the same name that ends with `.md`.

`tte_stage("feasibility", ...)` writes the feasibility documents after
it saves the plan, and `$export_tables()` writes the results documents.
Each writer checks study fields and `document_sources` before it changes
any document. Invalid inputs stop the call. A document that cannot be
written stops a direct call, and `$export_tables()` after its other
files. `tte_stage("feasibility", ...)` gives a warning.
[`tteplan_check_documents()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_check_documents.md)
finds such a document in s0.

#### Returns

Character vector, the paths of the files written.

------------------------------------------------------------------------

### `TTEPlan$export_tables()`

Export analysis results to an Excel workbook.

Requires `self$results_enrollment` and `self$results_ett` to be
populated (run `$s3_analyze()` first).

If the cached baseline tables were produced by an older version of
`swereg` (when Table 1 was a `tableone` object), they are automatically
refreshed in-process via `$recompute_baselines()` using the analysis
files in `output_dir`.

The results workbook has these sheets in order.

- Overview:

  The settings, versions and names of the PNG and PDF files beside the
  workbook.

- Specification:

  The selected trial protocol, treatment definitions, enrollments and
  emulated trials.

- Flow:

  Attrition and enrollment by comparison. The sheet distinguishes
  persons from person-trials.

- Table 1:

  Baseline characteristics before and after weighting for the selected
  enrollment.

- Results:

  The per-protocol (PP) and intention-to-treat (ITT) estimates with
  truncated weights.

- Subgroups:

  Risk differences (RDs), risk ratios (RRs) and effect modification for
  both estimands. The whole comparison shows the joint test of equal
  RDs. Each level shows the difference in RDs and the ratio of RRs
  relative to the reference level.

- Sensitivity:

  PP and ITT estimates with untruncated weights.

- Flow by arm, Results by arm:

  Only for a plan with the design `clone_censor_weight`. The reasons why
  person-trials leave each arm, and the risk in each arm with the
  contrasts. The other result sheets hold the sequential enrollments.

- Data checks:

  Missing data, skipped analyses and baseline diagnostics for each
  comparison.

Results and Sensitivity identify each row by trial, outcome, follow-up,
estimand and arm pair. Both sheets show arm risks, the RD per 10,000,
the RR, the signed number needed to treat and its direction. They also
show competing death risks, the death RD per 10,000, observed events,
person-years and weighted rates. The confidence level applies to the
lower and upper bounds. The PP rows show the percentage of ITT
person-years retained in each arm. The Family column appears when the
specification assigns a family. The workbook contains no embedded
figures. Use `$export()` for forest plots.

A withheld estimate reads `NE`. The status columns explain why. The
events and person-years remain visible. The method stops if the stored
minimum-events threshold differs from
`min_expected_events_per_arm_per_year` in the specification. Run
`$s3_analyze()` again in that case.

The method writes the feasibility sheets to a separate
`feasibility.xlsx` beside the results workbook. The `Minimum events` and
`Longest reportable` sheets hold one row per comparison, for the
per-protocol estimand. One row per subgroup level follows the row of its
comparison, and its cells come from the record of that level. A
person-trial with no subgroup value belongs to no level.
`Minimum events` has one column per outcome and whole follow-up year.
Each cell is the largest cut, of 1, 2, 3, 4, 5, 10 and 20, at which the
estimate still passes the minimum-events rule. `Longest reportable` has
one column per outcome and threshold, and each cell is the longest
horizon that the threshold reports. Its column for the threshold of the
spec reads the stored verdict of the rule. A failed estimate is withheld
unless its comparison is exempt, and an exempt comparison ends with
` (exempt)`. The intention-to-treat estimand follows the per-protocol
decision. `$get_horizon_windows()` returns the year-by-year detail.

The `Arm sizes` sheet adds one row per subgroup level below each
enrollment, with the enrolled person-trials of that level per arm at
baseline. The level `missing` counts the person-trials with no value.

The year columns run from 1 to the longest follow-up of all ETTs, in
whole years of 52 weeks. A follow-up that is not a whole number of years
gets no column. A year with an ETT of exactly that follow-up shows the
decision of that ETT. Another year shows the decision up to that year of
the shortest longer ETT. A year that no ETT of the row reaches is empty.

The two sheets and the `Coverage (ETT)` sheet show a horizon-only ETT.
The spec key `feasibility_follow_up_weeks` adds one, and a follow-up
that is not a whole number of years adds one at its next whole year. Its
years get columns. The `ett` field of `results.qs2` holds it. The other
tables of `results.qs2` and `$get_horizon_windows()` leave it out.

The `Protocol adherence` sheet follows `Table 1 (filterable)`. It holds
one row per comparison and arm, with `N (ITT)`, `N (PP)` and `%` from
`$get_adherence()`. It shows weeks 13 and 26 and every multiple of 52 up
to the last stored week. An enrollment without an adherence table gets
no row. When no enrollment has one, the method omits this sheet.

The method also writes `results.qs2` to the directory of the workbook. A
manuscript reads that file, and needs no plan for these fields. It is a
named list of 24 fields:

- `estimates`:

  `$get_estimates()`.

- `curves`:

  `$get_curves()`, with the `horizon_status` of the estimate.

- `subgroups`:

  `$get_subgroups()`.

- `baselines`:

  `$get_baselines()`.

- `attrition`:

  `$get_attrition()`.

- `enrollments`:

  One row per enrollment: `enrollment_id`, `enrollment_name`,
  `intervention_name`, `comparator_name`, and the per-protocol
  person-trials of each arm, `n_baseline_intervention` and
  `n_baseline_comparator`.

- `adherence`:

  `$get_adherence()`.

- `horizons`:

  `$get_horizon_windows()`.

- `spec_version`:

  The specification version of the plan.

- `swereg_version`:

  The swereg version that wrote the file.

- `swereg_version_computing`:

  A list with `s2` and `s3`, the swereg versions stamped on the stored
  results.

- `s1_run_id`, `s2_run_id`:

  The s1 run id of the plan, and the distinct s2 run ids of its ETTs.

- `matching`:

  `$get_matching()`.

- `sparse_decision`:

  `$get_sparse_decision()`, NULL when the plan holds none.

- `spec`:

  The parsed spec of the plan, `$spec`.

- `ett`:

  The ETT grid `$ett` with its horizon-only ETTs, without the columns
  `file_raw`, `file_imp`, `file_analysis` and `file_analysis_itt`.

- `protocol_table`:

  `$get_protocol_table()` for the emulated trial of the `Specification`
  sheet, NULL for a plan without a spec or without a reported ETT.

- `design`:

  A list with the `period_width` and the `global_max_isoyearweek` of the
  plan.

- `arms`:

  Two rows per enrollment: `enrollment_id`, `arm`, `arm_name` and
  `reference`. `arm` is a factor with the levels `comparator` and
  `intervention`. `reference` is `TRUE` for the comparator.

- `variables`:

  One row per variable and use, from `document_sources`, NULL when the
  plan has no valid sources.

- `censoring_settings`:

  The settings of the censoring models of each reported ETT, as a
  sentence.

- `subgroup_windows`:

  The weighted person-years of each subgroup level by window and arm,
  with the computed decision of the minimum-events rule: `withheld` and
  `reportable_weeks`.

- `manifest`:

  The provenance of the file, which
  [`writeit::write_results()`](https://www.rwhite.no/writeit/reference/write_results.html)
  writes.

A plan with the design `clone_censor_weight` adds two fields. `leaving`
counts the person-trials that leave each arm, by reason, and `persons`
holds the counts of the sheet `Persons by arm`. `arms` then has one row
for each arm, with `order` and `same_until_week`. The rows of this
design have `analysis` in `estimates`, `curves` and `horizons`, and
`arm`, `reference_arm` and `secondary` in `estimates`.

The file holds no estimate that the minimum-events rule withholds. The
risks, the contrasts and the risk difference for death are then missing
in `estimates`, beside the status. The risks in `curves` are missing
after the last reportable week. The plan keeps these numbers.

The manifest holds the fields of
[`writeit::write_results()`](https://www.rwhite.no/writeit/reference/write_results.html).
Its `packages` are the packages of the export. These fields come from
the plan:

- `source_md5`:

  The md5 of the spec file at the export. Its name is the path relative
  to the study folder, as `specs/spec_v001.yaml`. The study folder is
  the parent of the folder that holds the spec. For a plan built in
  code, the value is the digest of `$spec`, under the name
  `spec (in memory)`.

- `data_files`:

  The `file`, `size` and `mtime` of each analysis file and raw file that
  `$s3_analyze()` or a baseline refresh read. `mtime` is in seconds
  since 1970-01-01 UTC. `file` has no directory.

- `spec_md5_s3`, `spec_digest_s3`:

  The md5 of the spec file, and the digest of the spec object, when
  `$s3_analyze()` ran.

- `spec_digest`:

  The digest of the `spec` field:
  `digest::digest(spec, algo = "md5", serializeVersion = 2L)`.

- `packages_s3`:

  The package versions of the s3 workers.

- `packages_skeleton`:

  The package versions of each build step of the skeletons, as s1 froze
  them. Each element holds `batches` and `packages`. NULL when the
  skeleton summary has none.

The spec values MAY differ. `$reload_spec()` skips a structural change,
and a script can edit `$spec` after s3.

The method stops when a stored result has no provenance stamps, as a
result from before swereg 27.3.48. It also stops when two results saw a
file with two sizes or modification times. Run `$s3_analyze()` again in
both cases.

The file holds no person-level data. No table has a person or
person-trial identifier, and no table has a row per person or per
person-trial.

Last, the method writes the results documents of `$write_documents()` to
`self$dir_results`, whatever `path` is. It replaces
`results_autogenerated.docx` and `methods_autogenerated.docx`. It writes
`osf_autogenerated.docx` and `sap_autogenerated.docx` only when the
directory holds none. Invalid document inputs stop the call before any
document changes. When a document cannot be written, the method stops
after it has written every other file, and names the document.

#### Usage

    TTEPlan$export_tables(
      path = NULL,
      table1_enrollment = NULL,
      protocol_ett_id = NULL,
      output_dir = NULL
    )

#### Arguments

- `path`:

  File path for the output `.xlsx` file.

- `table1_enrollment`:

  Enrollment ID for Table 1 (main baseline table). Default: the
  enrollment with the most baseline observations. An id that is not an
  analysed enrollment stops with an error that lists the analysed ids.

- `protocol_ett_id`:

  Optional character(1) ETT id. The `Specification` sheet describes this
  one emulated trial. An id the plan does not hold raises a warning and
  falls back. When `NULL` (default), the sheet describes the first ETT
  of the Table 1 enrollment, and otherwise the first ETT in the grid.

- `output_dir`:

  Optional directory holding the cached `.qs2` files. Used by the lazy
  `recompute_baselines()` refresh. Defaults to `self$output_dir`.

------------------------------------------------------------------------

### `TTEPlan$export()`

Produce an ORDERED set of exhibits (figures and/or tables) from a
manifest and write them to `dir` with two-digit order prefixes, so the
manifest order becomes the exhibit numbering. This is the single
programmatic entry point: a project declares its exhibit set once and
hands it over; other projects reuse the same driver with a different
manifest. Each spec's `type` routes it to a producer:

- figures:

  `"survival"` (weighted risk curve for one ETT cell, one image per
  estimand), `"forest"` (forest plot over a named `exposures` set, one
  image per estimand), and `"consort"` (CONSORT flow diagram for an
  enrollment).

- tables:

  `"table1"` (baseline characteristics for an enrollment, written as
  CSV).

Full per-type fields are documented on the `.plan_export_figure()` and
`.plan_export_table()` producers in `R/tteplan_export_figure.R`.

`"survival"` draws the risk of the outcome, with death as a competing
event. A y-axis window is meaningless until it says which scale it is
measured on, so `ylim` requires a companion `ylim_scale`.
`"cumulative_failure"` is the risk. `"survival"` is 1 minus the risk,
the share without the outcome. A window on the second scale is
translated onto the plotted one: `c(0.95, 1)` becomes `c(0, 0.05)`. An
undeclared window is an error, because applied as given it can clip the
whole curve out of view with no warning.

`"forest"` uses
[`tteplan_forest_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_forest_plot.md)
to draw the signed risk difference per 10,000 people with its interval.
It shows the observed events of both arms and the risk ratio with its
interval as text. The figure includes each stored subgroup level.
`tables.xlsx` has the person-years, the rates and the number needed to
treat. If a group holds several pairs of arm names, each row label names
its pair.

The minimum-events rule applies to both figures. A `"survival"` curve
stops at the reportable horizon. A grey band labelled "Not estimable"
covers the rest of the follow-up. A withheld forest result names the
rule and has no point or interval. The method stops when the threshold
in the spec differs from the one that `$s3_analyze()` used.

The `n_boot`, `seed` and `conf_level` fields are inert and warn.
`$s3_analyze()` fixes `n_boot` and `seed`. It reads the confidence level
from `study$implementation$conf_level`, so a study sets its level once
and every result and header carries it. A figure that could restate the
level would print a label the numbers do not have.

#### Usage

    TTEPlan$export(manifest, dir = NULL)

#### Arguments

- `manifest`:

  A non-empty list of exhibit specs. Every spec needs a `type`; other
  fields depend on the type. Optional `label` (filename stem) and
  `title`.

- `dir`:

  Output directory. Defaults to `self$dir_results`.

#### Returns

Character vector of all written paths (invisibly).

------------------------------------------------------------------------

### `TTEPlan$s3_feasibility()`

Decide after s2 which ETTs and estimands pass the minimum-events rule,
and to which horizon. The method fits no outcome model, and
`self$feasibility` holds no event count, rate or expected events.

#### Usage

    TTEPlan$s3_feasibility(
      n_workers = default_n_workers("feasibility"),
      output_dir = NULL,
      swereg_dev_path = NULL
    )

#### Arguments

- `n_workers`:

  Integer \>= 1. The number of concurrent worker subprocesses. Each
  worker reads one analysis file. The default reads
  `default_n_workers("feasibility")`.

- `output_dir`:

  Optional directory of the analysis files. If `NULL` (default), the
  method uses `self$dir_tteplan`, then the legacy `self$output_dir`.

- `swereg_dev_path`:

  Path to a local swereg source tree for the workers, or `NULL`.

#### Details

The method reads the analysis files that s2 wrote. It resolves the file,
the weight column, the follow-up and the rule of each estimand with the
same code as `$s3_analyze()`. It then calls the same window computation
and decision. `reportable_weeks`, `withheld` and `status` are therefore
the values that `$s3_analyze()` stores in `horizon_pp` and
`horizon_itt`.

The worker subprocess computes the expected events, because the decision
needs them. It drops `events_weighted`, `rate_pooled` and
`events_expected` before it returns. The method stores the result in
`self$feasibility`. Each window keeps `window_lo`, `window_hi`, `arm`,
`py_weighted` and `pass`.

The decision depends on the observed events, through the pooled rate.
Neither `self$feasibility` nor `feasibility.xlsx` holds an event count,
a rate or expected events after time zero by arm, or an effect estimate.
The Coverage (whole dataset) sheet counts the persons with each outcome
column in the whole skeleton, before eligibility and blind to arm. The
record keeps `max_passing_cut`: the largest cut of a coarse grid at
which the estimand passes. The Attrition by arm sheet keeps the
eligibility counts by arm, including people excluded for an outcome
event before time zero.

The intention-to-treat record of each ETT takes the decision of its
per-protocol record, as in `$s3_analyze()`. Some ETTs have a follow-up
that is not a whole number of years. The per-protocol record of such an
ETT first takes the decision of the ETT at the next whole year.

The method writes `feasibility.xlsx` to `self$dir_results`, the
directory of `$export_tables()`. `$export_tables()` also writes it, from
the s3 results. The feasibility sheets appear only in
`feasibility.xlsx`, in this order.

- Study Specification:

  The study design, the variables and their ICD-10 and ATC codes.

- Arm sizes:

  One row per enrollment: the person-trials eligible for each arm,
  summed over trials, the comparator-to-intervention ratio they give,
  the ratio the spec asks for, and the person-trials the comparator draw
  took. `Flag` reads
  `Comparator rarer than intervention: consider reversing the arms` when
  fewer person-trials are eligible for the comparator than for the
  intervention, and `Comparator pool short of the target ratio` when the
  comparator pool is larger but cannot fill the ratio. One row per
  subgroup level follows the row of its enrollment. It shows the
  enrolled person-trials of that level per arm at baseline in the s1 raw
  file. The level `missing` counts the person-trials with no value. The
  eligible and ratio cells of a level row read `n/a`. The sheet holds no
  outcome.

- Coverage (whole dataset):

  One row per skeleton column that the spec reads, with its role:
  outcome, inclusion, exclusion, confounder, rare-condition candidate or
  treatment level. The persons with the column come from the skeleton
  summary of `$process_skeletons()`, over every person and week and
  blind to arm. A column with 0 persons is flagged as not in the data. A
  rare-condition candidate held by fewer than `min_n` persons in the
  whole dataset is marked as a certain exclusion.

- Coverage (ETT):

  Per enrollment: the persons each eligibility criterion removed,
  flagged when it removes nobody, and the person-trials of each
  confounder level per arm at baseline, flagged when an arm holds none.
  Per ETT: the largest cut of the minimum-events rule that the outcome
  passes, flagged when it passes none.

- Attrition by arm:

  One column per comparison and arm: the person-trials left after each
  eligibility step, and removed by it, before the comparator draw.

- Rare conditions by comparison:

  One row per candidate of the rare-condition rule. `Decision` holds the
  decision of s1: adjusted or excluded. For each condition, the column
  of each comparison gives the lower of the two arm counts of persons
  with that condition at baseline. The sheet is absent when the spec has
  no `rare_condition_rule`.

- Minimum events:

  One row per comparison, and one column per outcome and whole follow-up
  year. Each cell is the largest cut of 1, 2, 3, 4, 5, 10 and 20 at
  which the per-protocol estimate passes the rule. The comparison of an
  exempt enrollment ends with ` (exempt)`. One row per subgroup level
  follows the row of its comparison, labelled
  `<comparison> | <subgroup name>: <level>`. Its cells come from the
  record of that level.

- Longest reportable:

  The same rows, and one column per outcome and threshold, at 5, 10, 20
  and the threshold of the spec. Each cell is the longest horizon up to
  which every year passes the threshold. The column of the spec
  threshold reads the stored verdict of the rule.

- Table 1 (filterable):

  The unweighted baseline table of every enrollment, in one table with
  an autofilter. `File` reads `s1 (unimputed)` for the s1 raw file,
  before imputation, and `s2 (imputed)` for the smallest s2 analysis
  file of the enrollment.

- Protocol adherence:

  One row per comparison and arm. `N (ITT)` counts the person-trials
  still observed and `N (PP)` those still on protocol. `%` is 100 x N
  (PP) / N (ITT). The sheet shows weeks 13 and 26 and every multiple of
  52 up to the last stored week. The counts are unweighted and come from
  the s1 raw file. The sheet is absent when no enrollment has an
  adherence table.

An ETT with the design `clone_censor_weight` has one decision for each
contrast and analysis, and those rows replace the row of its comparison.
The sheet `Persons by arm` counts the persons who start treatment, who
reach each minimum and who remain in each arm at the end of each year,
with the effective number of persons. These counts need no outcome.
Between s1 and s2, the method writes this sheet only, and leaves
`self$feasibility` as it is.

The method stops when the spec has no
`min_expected_events_per_arm_per_year`. It also stops unless s1
completed and s2 wrote every analysis file after that s1 run.

#### Returns

The plan, invisibly. `self$feasibility` is a list:

- records:

  A list keyed by ETT id, then by estimand (`pp`, `itt`). Each record
  holds `rule`, `weight_col`, `follow_up`, `windows`,
  `reportable_weeks`, `withheld`, `fail_lo`, `fail_hi`, `fail_arm`,
  `status`, `max_passing_cut`, `exempt` and `by_year`. `by_year` holds
  one row per follow-up year: `year`, `reportable` and
  `max_passing_cut`, the decision up to the end of that year. It holds
  no expected events. `exempt` is `TRUE` when the spec sets
  `minimum_events_rule_exempt: true` on the enrollment of the ETT.
  `withheld` then still holds the verdict of the rule, and
  `$s3_analyze()` will withhold none of the estimates. The `itt` record
  also holds `decided_by = "pp"`. When the ETT has subgroup variables,
  the `pp` record holds `subgroups`: a list by subgroup variable, then
  by level, of the record of that level. Rows with no subgroup value
  belong to no level. A clone-censor-weight ETT has `ccw` in place of
  `pp` and `itt`: the record of each contrast, by analysis.

- persons:

  The counts of the sheet `Persons by arm`, for a plan with
  clone-censor-weight.

- s1_run_id:

  The s1 run of the analysis files.

- swereg_version:

  The swereg version that ran the method.

- computed_at:

  When the method ran.

------------------------------------------------------------------------

### `TTEPlan$s1_generate_enrollments_and_ipw()`

Loop 1: Create trial panels from skeleton files and compute IPW.

Uses a two-pass pipeline to fix a cross-batch comparator-ratio
imbalance. Requires `self$spec` to be set (e.g., via
[`tteplan_from_spec_and_registrystudy()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_from_spec_and_registrystudy.md)).

1.  **Pass 1a (scout)**: Lightweight parallel pass that reads each
    skeleton file, applies exclusions and treatment, and returns
    eligible `(person_id, enrollment_period_id, intervention)` tuples.
    No confounders or enrollment.

2.  **Centralized comparator draw**: Combines all tuples from all
    batches, then per `enrollment_period_id` keeps all intervention and
    samples `ratio * n_intervention` comparator globally. Stores counts
    on `self$enrollment_counts` for TARGET Item 8 reporting.

3.  **Pass 1b (full enrollment)**: Parallel pass that re-reads each
    skeleton file with full processing (exclusions + confounders +
    treatment), then enrolls using the pre-drawn IDs (skipping the
    per-batch draw). Produces panel-expanded TTEEnrollment objects.

For an enrollment with the design `clone_censor_weight`, s1 also writes
the weekly panel, one row for each woman-trial and week, to
`ccw_panel_<imputed file>`.

#### Usage

    TTEPlan$s1_generate_enrollments_and_ipw(
      output_dir = NULL,
      impute_fn = tteenrollment_impute_confounders,
      stabilize = TRUE,
      n_workers = default_n_workers("s1"),
      swereg_dev_path = NULL,
      work_root = NULL,
      check_skeletons = TRUE
    )

#### Arguments

- `output_dir`:

  Optional directory override for output files. If `NULL` (default),
  uses `self$dir_tteplan`.

- `impute_fn`:

  Imputation callback or NULL (default:
  [tteenrollment_impute_confounders](https://papadopoulos-lab.github.io/swereg/reference/tteenrollment_impute_confounders.md)).
  swereg calls it with the panel and with the `.tte_entry__` snapshot
  names, not with the plain confounder names. It MUST impute only the
  columns it is given. A custom `impute_fn` MUST fit on the baseline
  rows only (`tstart == 0`), as the default does. s1 can build panels to
  the feasibility horizon, and a fit on all panel rows would let those
  weeks change the reported estimates.

- `stabilize`:

  Logical, stabilize IPW (default: TRUE).

- `n_workers`:

  Integer, concurrent subprocesses. Default
  [default_n_workers](https://papadopoulos-lab.github.io/swereg/reference/default_n_workers.md)`("s1")`
  (1 unless `SWEREG_N_WORKERS_S1` is set).

- `swereg_dev_path`:

  Path to local swereg dev copy, or NULL.

- `work_root`:

  Absolute path to a scratch root, or `NULL` (default). A leading `~`
  expands. The directory MUST already exist: s1 refuses a root it cannot
  find, and creates none. s1 works in `{root}/s1_work_{project_prefix}`,
  one flat directory per project. s1 first deletes every entry directly
  under `{root}` whose modification time is older than 14 days. Age is
  the only rule: the sweep deletes a dotfile like any other entry, and
  no keep-marker file protects one. `NULL` keeps
  `{data_meta_dir}/s1_work/{project_prefix}` and sweeps nothing.

- `check_skeletons`:

  Logical (default `TRUE`). Assert that the skeleton files this stage is
  about to read are one generation, and that generation is the one the
  embedded
  [RegistryStudy](https://papadopoulos-lab.github.io/swereg/reference/RegistryStudy.md)
  describes. This is the definitive gate: the check in
  [`tteplan_from_spec_and_registrystudy()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_from_spec_and_registrystudy.md)
  ran when the plan was built, and the store can change before s1 runs.
  `FALSE` skips it.

------------------------------------------------------------------------

### `TTEPlan$s2_generate_analysis_files_and_ipcw_pp()`

Loop 2: Per-ETT IPCW-PP calculation and analysis file generation. For
each ETT, loads the imputed enrollment file, calls
`$s4_prepare_for_analysis()` (outcome + IPCW-PP + weight combination +
truncation), and saves the analysis-ready file.

s2 rewrites the analysis files of every ETT, so it drops the stored s3
results before it writes. It stamps each ETT with a new s2 run id in the
`s2_run_id` column of `$ett`. s3 copies that id into each result it
stores. `$export()`, `$export_tables()` and `$print_target_checklist()`
refuse a stored result whose s2 run id is not the current one of its
ETT.

For an enrollment with the design `clone_censor_weight`, s2 reads the
weekly panel of s1 and fits the weights. It stores one weight for each
woman, week and arm. There is one fit for each outcome, on the longest
follow-up, and every shorter horizon reads its weights. A horizon-only
ETT that is longer than each reported ETT gets a fit of its own. Each
worker limits R to 12 GB for vectors. The arguments on censoring models
do not apply to this design.

#### Usage

    TTEPlan$s2_generate_analysis_files_and_ipcw_pp(
      output_dir = NULL,
      estimate_ipcw_pp_separately_by_treatment = TRUE,
      estimate_ipcw_pp_with_gam = TRUE,
      n_workers = 1L,
      swereg_dev_path = NULL
    )

#### Arguments

- `output_dir`:

  Optional directory override containing imp files and where analysis
  files are saved. If `NULL` (default), uses `self$dir_tteplan`.

- `estimate_ipcw_pp_separately_by_treatment`:

  `TRUE`. `FALSE` stops: one model of both arms would hold no term for
  the treatment. s2 records the value on each per-protocol analysis file
  and on the plan for the study documents.

- `estimate_ipcw_pp_with_gam`:

  Logical, use GAM for IPCW-PP estimation (default: TRUE). s2 records it
  in the same way.

- `n_workers`:

  Integer, concurrent subprocesses (default: 1L).

- `swereg_dev_path`:

  Path to local swereg dev copy, or NULL.

------------------------------------------------------------------------

### `TTEPlan$s3_analyze()`

Loop 3: Compute all analysis results and store on the plan.

For each enrollment: loads one analysis file and the raw file, computes
baseline characteristics (raw, unweighted, IPW, IPW truncated). For each
ETT, the method computes rates with truncated and untruncated weights.
It estimates subgroup risks and contrasts with truncated weights.

Every ETT also gets the ABSOLUTE scale, and nothing switches it off.
Four estimand and weight combinations carry it:

- per-protocol on `analysis_weight_pp_trunc`, stored under
  `rd_pp_trunc`;

- per-protocol on `analysis_weight_pp`, stored under `rd_pp`;

- intention-to-treat on `ipw_trunc`, stored under `rd_itt`;

- intention-to-treat on `ipw`, stored under `rd_itt_untrunc`.

Each stores one summary row at the end of follow-up, with `rd`, `rd_lo`,
`rd_hi`, `nnt`, `nnt_lo`, `nnt_hi`, `nnt_direction` and
`interval_status`. It also holds the risk of the outcome in each arm,
the risk ratio, and the risk difference for death without the outcome.
Each also stores the full curve, one row per stop time, under
`rd_curve_pp_trunc`, `rd_curve_pp`, `rd_curve_itt` or
`rd_curve_itt_untrunc`, with the risks of each arm beside the risk
difference and the risk ratio. Death is a competing event in every risk.
The rates on `ipw` are stored under `rates_itt_untrunc`.

The curve also carries `n_persons_at_risk_comparator` and
`n_persons_at_risk_intervention`. Each is a head count of distinct
people in that arm at that stop time. It is the count a numbers-at-risk
row reports. The figure reads it rather than opening the analysis file
again.

The bootstrap runs at 500 replicates with seed 1. Both are fixed here.
The confidence level is a STUDY property, read from
`spec$study$implementation$conf_level` and defaulting to 0.95. All three
are recorded on every stored risk-difference row. The export path
formats those numbers and never recomputes them.

The minimum-events rule. The RD item on the truncated weight of each
estimand also cuts follow-up into 52-week windows. In each window it
computes the expected events of each arm under the null. They are the
pooled weighted rate of both arms times the weighted person-years of
that arm. A window passes when both arms reach
`spec$min_expected_events_per_arm_per_year`. When a window fails, the
method withholds the estimates of that estimand. It sets these to `NA`:

- the risk differences, the risk ratios and the numbers needed to treat

- the subgroup contrasts and joint tests

Their `interval_status`, `rr_status` and `horizon_status` then read
`"below minimum-events rule: <arm> arm, weeks <lo>-<hi>"`, which names
the first failing window. Events, person-years, rates and the risk
curves stay. The risk difference for death stays too, because the rule
judges the outcome only. The record is stored as `horizon_pp` and
`horizon_itt`, and `$get_horizon_windows()` returns its window table.
Which windows pass depends on the observed events, through the pooled
rate.

The RD items on the untruncated weights, `analysis_weight_pp` and `ipw`,
compute no windows. The per-protocol decision is the decision on
`analysis_weight_pp_trunc`, and `horizon_itt` takes that decision. The
stored record of an estimand withholds the estimates of both its
weights.

An enrollment that sets `minimum_events_rule_exempt: true` is exempt.
The method computes and stores the decision of its ETTs as for any ETT,
and withholds none of their estimates. Their `horizon_status` reads
`"exempt from minimum-events rule"`.

A feasibility-horizon ETT, one with `feasibility_horizon = TRUE` in
`$ett`, gets one work item per estimand. Each item computes the horizon
record of its estimand through the same `.tte_horizon_record()` call as
the RD item on the truncated weight. The intention-to-treat record then
takes the per-protocol decision. The method stores no estimate for the
ETT: no summary, rate, ratio, risk difference, number needed to treat,
risk curve or subgroup result. The enrollment loop reads an analysis
file of a reported ETT.

The method stops when the spec has no
`min_expected_events_per_arm_per_year`. It also stops when an ETT of the
run has no horizon decision for an estimand.

Cost. Each risk difference is its own work item, so it is its own worker
process with its own read of the analysis file. That is four reads per
ETT, or 2,160 reads on a 540-ETT grid. The items were measured on a
synthetic panel of 50,000 person-trials. Each time is the mean CPU time
of 3 runs, and each bootstrap has 500 replicates. The bootstrap on `ipw`
took 3.96 s. The 11 items of an ETT without subgroups took 40.74 s, so
that bootstrap is 9.7% of the compute. The three items on `ipw` add
32.7% to the compute of the other 8 items. The file reads are not in
these numbers.

Each stored result carries the provenance that `$export_tables()` copies
into the manifest of `results.qs2`:

- `spec_md5_s3`, the md5 of the spec file, and `spec_digest_s3`, the md5
  digest of the spec object that s3 used;

- `data_files`, the `file`, `size` and `mtime` of each analysis file and
  raw file that its workers read;

- `packages_s3`, the package versions of its workers.

The method stops when the spec file of the plan is not there.

An ETT with the design `clone_censor_weight` has other slots. `ccw`
holds the risk of each arm in each week (`risks`), and each minimum
duration against the comparator (`contrasts`). Contrasts between two
minima have `secondary = TRUE`. `kind` is `weight_trunc` for the primary
weights and `weight` for the untruncated weights. `analysis` is
`all_periods`, or `full_follow_up` for the entry periods that allow the
whole follow-up. The weights stay fixed in the bootstrap. `horizon_ccw`
holds the minimum-events record of each contrast, by `analysis`. The
rule judges each contrast on its own two arms and its own persons. A
contrast of two minima is also withheld when one of its arms is withheld
against the comparator, because the other RDs would give it back. This
design has no subgroup or intention-to-treat analysis.

Results are stored in `self$results_enrollment` and `self$results_ett`.
Every targeted result is recomputed on each call (no skip cache). Use
`plan$save()` to persist.

The log names every ETT with a missing risk difference. One more line
names every ETT whose risk difference has no interval, when there is
one. An arm without an event gives no interval.

#### Usage

    TTEPlan$s3_analyze(
      enrollment_ids = NULL,
      ett_ids = NULL,
      output_dir = NULL,
      swereg_dev_path = NULL,
      n_workers = default_n_workers("s3")
    )

#### Arguments

- `enrollment_ids`:

  Character vector of enrollment IDs to analyze, or `NULL` (default) for
  all.

- `ett_ids`:

  Character vector of ETT IDs to analyze, or `NULL` (default) for all.

- `output_dir`:

  Optional directory override. If `NULL` (default), uses
  `self$dir_tteplan` (falls back to the legacy `self$output_dir` for
  plans created before the CandidatePath migration).

- `swereg_dev_path`:

  Path to local swereg dev copy, or NULL.

- `n_workers`:

  Integer \>= 1 (default `1L`). Number of concurrent worker subprocesses
  for both the enrollment loop and the per-ETT loop. Each worker reads
  its own analysis file fresh, so peak RAM scales linearly with
  `n_workers`; on machines with multi-GB analysis files, set this
  conservatively. CPU threads per worker are auto-partitioned as
  `floor(detectCores() / n_workers)`.

------------------------------------------------------------------------

### `TTEPlan$print()`

Print the TTEPlan object.

The ETT grid it prints holds the reported ETTs. A horizon-only ETT is
not printed. The spec key `feasibility_follow_up_weeks` adds one, and a
follow-up that is not a whole number of years adds one at its next whole
year. When the plan holds N \> 0 of them, the ETT count line ends with
`+ N feasibility-horizon ETT(s)`.

#### Usage

    TTEPlan$print(...)

#### Arguments

- `...`:

  Ignored.

------------------------------------------------------------------------

### `TTEPlan$print_spec_summary()`

Print a target trial specification summary. Console-friendly summary
derived from the study specification stored on this plan. When
`$code_registry` is available, variable names are shown in red and
matched code details in blue (ANSI colors). A spec with a
`rare_condition_rule` also prints the rare-condition rule: `min_n`, the
driving enrollments, the candidates and the decision. Before s1 the
decision reads `not decided yet (s1 has not run)`. A stored decision
prints only when the rule in `$spec` still hashes to `$sparse_rule_hash`
and s1 completed for it. Otherwise the decision reads
`not decided yet (s1 has not completed for this rule)`. It also prints
the minimum-events rule, `min_expected_events_per_arm_per_year`: the
minimum number of expected events per arm in each follow-up year. A
follow-up that is not a whole number of years takes the verdict of the
rule at the next whole year. The summary prints that year under the
follow-up, and names the horizon-only ETT.

#### Usage

    TTEPlan$print_spec_summary()

#### Returns

`invisible(NULL)`

------------------------------------------------------------------------

### `TTEPlan$results_summary()`

Print a diagnostic summary of stored results.

Shows one row per ETT with enrollment, event count, and the status of
the stored rates and risk difference. Both estimates refer to the
per-protocol estimand with truncated weights.

This method reads `self$results_ett` directly, and it is the one
DIAGNOSTIC exception to the rule that every consumer reads an accessor.
A tool that reports ABSENCE cannot read through an interface that hides
absence. The accessors report a missing slot and a skipped slot the same
way, as absent rows or as `NA`. They expose no skip envelope and no
failure reason. This method prints exactly three states. `"NULL"` names
a slot the plan does not hold. `"SKIP: <reason>"` names a worker that
failed. `"OK"` names a stored result.

It reports on the CACHE and never on a number. A caller that wants the
numbers calls `$get_estimates()`. A feasibility-horizon ETT gets no row,
as in `$get_estimates()`.

#### Usage

    TTEPlan$results_summary()

------------------------------------------------------------------------

### `TTEPlan$get_estimates()`

Every stored effect estimate, as one flat table.

One row per emulated trial, estimand and weighting.

`estimand` and `weights` are two columns, not one. `estimand` reads
`"pp"` or `"itt"`. `weights` reads `"truncated"` or `"untruncated"` and
names the weight of the estimate. Four combinations occur: each estimand
with each weight. The intention-to-treat estimates use the baseline
inverse-probability weight, `ipw_trunc` truncated and `ipw` untruncated.

A combination gets a row if the plan holds its rates or risk
differences. A complete grid has four rows per emulated trial.

The method computes nothing. It reads `plan$results_ett`, and it joins
the labels from `plan$ett` and `plan$spec`. A slot the plan does not
carry gives `NA` in that slot's columns. The method MUST NOT fill the
gap from a neighbouring slot.

Every number is unformatted. `rd` is a proportion.

Six sibling methods return the other stored results in the same shape:
`$get_curves()`, `$get_baselines()`, `$get_attrition()`,
`$get_matching()`, `$get_subgroups()` and `$get_horizon_windows()`. Each
takes no argument, and each computes nothing.

A horizon-only ETT gets no row from this method, `$get_curves()`,
`$get_subgroups()` or `$get_horizon_windows()`. The spec key
`feasibility_follow_up_weeks` adds one, and a follow-up that is not a
whole number of years adds one at its next whole year. s3 stores its two
horizon records and no estimate. The Minimum events sheets of
`$export_tables()` are the only output that shows its decision.

`horizon_reportable_weeks` and `horizon_status` READ the decision of the
minimum-events rule that `$s3_analyze()` stored for the estimand. Both
weightings of an estimand share one decision. A `horizon_status` that
starts with `"below minimum-events rule"` marks a withheld estimand. Its
risk difference, risk ratio and number needed to treat are `NA`, and
`interval_status` and `rr_status` hold the same text. The risks and the
risk difference for death stay, because the rule judges the outcome
only. A result stored before the rule gives `NA` in both columns.

An ETT of an enrollment that sets `minimum_events_rule_exempt: true` has
the `horizon_status` `"exempt from minimum-events rule"`. Its estimates
are reported, and `horizon_reportable_weeks` is its follow-up, whatever
the rule decided. `$get_horizon_windows()` keeps the computed decision.

The number needed to treat carries its interval. `nnt` is the point
estimate, and `nnt_lo` and `nnt_hi` are the bounds `$s3_analyze()`
stored. Both bounds are `NA` where `interval_status` reads
`"spans null"`, because the reciprocal of an interval that contains zero
is not an interval. A consumer MUST NOT invert `rd_lo` and `rd_hi`
itself, and MUST NOT print `nnt` alone where the bounds are missing.

`n_trials_int` and `n_trials_cmp` count the person-trials of each arm in
the analysis file of that estimand. On an intention-to-treat row they
are the intention-to-treat analysis set, which the CONSORT flow reads.
`n_trials_deviated_time_zero_int` and `n_trials_deviated_time_zero_cmp`
count the person-trials of each arm that a deviation at time zero
removed from the per-protocol analysis file. They are `NA` on an
intention-to-treat row and on a result stored before 27.3.17.

The last twelve columns hold the risks at the end of follow-up, with
death as a competing event. `risk_int` and `risk_cmp` are the risks of
the outcome, and `rd` is `risk_int - risk_cmp`. `rr`, `rr_lo` and
`rr_hi` are the risk ratio and its interval. `rr_status` is `"ok"` or
says why a value is missing. `risk_death_int` and `risk_death_cmp` are
the risks of death without the outcome. `rd_death`, `rd_death_lo` and
`rd_death_hi` are their difference and its interval, and
`rd_death_status` reads as `interval_status` does. When death is the
outcome, these values are `NA`, and the status says so. All intervals
come from the same bootstrap replicates. A result stored before these
columns existed gives `NA`.

#### Usage

    TTEPlan$get_estimates()

#### Returns

A data.table with 56 columns. The identifiers come first, then the
weighted counts and the person-trials of each arm. The risk difference,
number needed to treat and risk ratio follow. `n_boot`, `seed` and
`conf_level` record what produced the risk-difference interval.

------------------------------------------------------------------------

### `TTEPlan$get_curves()`

Every stored risk curve, as one flat table.

One row per emulated trial, estimand, weighting, arm and stop time.
`follow_up_interval` holds the stop time, in weeks from time zero, of
the rows the curve was evaluated at. `$s3_analyze()` stores one wide
curve per estimand and weight, with the columns of each arm side by
side. Each estimand has two curves. Per-protocol stores them under
`rd_curve_pp_trunc` and `rd_curve_pp`, and intention-to-treat under
`rd_curve_itt` and `rd_curve_itt_untrunc`. This method returns one row
per arm instead.

`risk` is the risk of the outcome, with death as a competing event.
`risk_death` is the risk of death without the outcome. The share alive
without the outcome is `1 - risk - risk_death`, and `1 - risk` when
death is the outcome. `surv` is `1 - risk`. It counts people who died
without the outcome, so it is not survival. When death is the outcome,
`risk_death` is `NA`.

The table carries the numbers at risk beside the risks.
`n_persons_at_risk` is an unweighted count of distinct people, per arm
per stop time. `$s3_analyze()` stores it and this method melts it. A
risk table reports people, so it cannot be derived from `risk`, which is
a weighted probability.

A curve stored before a column existed gives `NA` in it. A consumer that
draws a risk table MUST check for missing values first. It MUST refuse
to draw. A row of missing counts looks like a drawn risk table.

#### Usage

    TTEPlan$get_curves()

#### Returns

A data.table with columns `ett_id`, `estimand`, `weights`, `arm`,
`follow_up_interval`, `surv`, `n_persons_at_risk`, `risk` and
`risk_death`.

------------------------------------------------------------------------

### `TTEPlan$get_baselines()`

Every stored baseline panel, as one flat table.

One row per enrollment, panel and table row. Three columns identify the
panel. `imputation` reads `"raw"` or `"imputed"`. `weighting` reads
`"none"`, `"ipw"` or `"ipw_trunc"`. `variant` reads `"main"` or
`"supplementary"`. Five combinations occur.

The `"raw"` panel needs a separate pre-imputation file. The table holds
no `"raw"` rows when the plan holds no such panel. The method MUST NOT
present another panel under that name.

`overall`, `comparator` and `intervention` are display strings, such as
`"12.3 (4.5)"` or `"120 (8.1%)"`. The producer stores them that way.
`smd_numeric` is the unrounded standardized mean difference.

`variable` repeats on every row of its block. The stored panel prints
the name once and indents its levels under it, so `variable` is blank
there. A renderer that wants that indent MUST blank the repeat itself.

`n_baseline` counts the person-trials of the per-protocol analysis set.
A person-trial that deviates from its assigned strategy at time zero has
no per-protocol follow-up, so `n_baseline` does not count it. The
intention-to-treat analysis keeps it, and the time-zero censoring factor
`ipcw_pp_time_zero` is fitted on it. The CONSORT diagram shows these
person-trials in a censoring box above the per-protocol analysis set. It
counts them as the intention-to-treat set of `$get_estimates()` minus
`n_baseline`.

#### Usage

    TTEPlan$get_baselines()

#### Returns

A data.table. `n_baseline`, `n_baseline_intervention` and
`n_baseline_comparator` repeat that enrollment's counts on every row.

------------------------------------------------------------------------

### `TTEPlan$get_adherence()`

The stored protocol adherence counts, as one flat table.

One row per enrollment, arm and week. `n_observed` counts the
person-trials of the arm still under observation at the week, which is
the intention-to-treat count. `n_on_protocol` counts those of them still
on protocol, which is the per-protocol count. `share` is
`n_on_protocol / n_observed`, and it is `NA` when `n_observed` is 0.

`$s3_analyze()` and `$recompute_baselines()` store the counts. They
compute them from the raw enrollment file, before any outcome. The
counts are unweighted. The weeks run from 1 to the last follow-up week
of the raw panel, so they MAY pass the longest reported follow-up.

An enrollment whose stored result holds no table gets no row. That is
the case when the raw file was absent, or when the raw panel lacks a
boundary column the count needs.

#### Usage

    TTEPlan$get_adherence()

#### Returns

A data.table with columns `enrollment_id`, `arm`, `week`, `n_observed`,
`n_on_protocol` and `share`. `arm` reads `"intervention"` or
`"comparator"`.

------------------------------------------------------------------------

### `TTEPlan$get_attrition()`

The stored eligibility cascade, as one flat table.

One row per enrollment and stored row, in pipeline order. Counts are
remaining-after-step.

`$s1_generate_enrollments_and_ipw()` stores one row per trial and
criterion, plus ONE GLOBAL ROW per criterion. The global row carries the
true overall count of distinct people. This method returns EVERY STORED
ROW. `enrollment_period_id` is `NA` on a global row and the trial on a
per-trial row, so the caller filters on that column.

The method returns the stored rows and nothing else. It does not sum the
per-trial rows. It does not create a global row for a criterion that has
none. A criterion with per-trial rows and no global row therefore yields
per-trial rows and no global row.

Collapsing to one row per criterion is a RENDERER's decision, and
`.attrition_overall()` makes it. That renderer reads the global rows and
nothing else. It returns NULL when one criterion carries no global row,
and the Flow sheet records the absence. The export omits the CONSORT
diagram. This method makes no such decision. It returns every stored
row, and the renderer needs the per-trial rows to see a criterion that
has only those.

`step_order` is the position of the criterion in stored order, so every
row of one criterion carries the same value. `step_name` is the stored
identifier of the criterion. For the rare-condition rule it holds the
name of the confounder in the specification, which can start with "No ".
The column `step_label` of the Flow sheet has the name for a reader.

The table holds the ELIGIBILITY CASCADE only. It holds no
comparator-draw step and no analysis step, because
`$s1_generate_enrollments_and_ipw()` stores neither as a step.
`.build_cohort_flow()` builds those two rows and derives the per-step
change columns. Building a row is a renderer's job, so this method calls
that builder nowhere.

The table carries no step KIND, because nothing stores one. The first
stored criterion is the cohort start and every later one is an
exclusion. A consumer labels them from `step_order`, and this method
decides nothing.

#### Usage

    TTEPlan$get_attrition()

#### Returns

A data.table with columns `enrollment_id`, `enrollment_period_id`,
`step_order`, `step_name`, `n_persons`, `n_person_trials`,
`n_arm_intervention` and `n_arm_comparator`.

------------------------------------------------------------------------

### `TTEPlan$get_matching()`

The stored comparator-draw counts, as one flat table.

One row per enrollment and trial. `$s1_generate_enrollments_and_ipw()`
stores it that way. `n_intervention_total` and `n_comparator_total`
count every person-trial that was eligible for an arm.
`n_intervention_enrolled` and `n_comparator_enrolled` count the
person-trials the draw took. The per-protocol `n_baseline` of
`$get_baselines()` is smaller by two groups. The person-trials that
deviate from the assigned strategy at time zero stay in the
intention-to-treat analysis. A trial that enters at or after the
administrative end of follow-up is in neither analysis. The CONSORT
diagram shows each group as its own step.

This is a SIXTH method rather than four more columns on
`$get_attrition()`. The comparator-draw table has one row per enrollment
and trial. The attrition table has one row per enrollment, trial and
criterion. Joining them would repeat one comparator-draw count on every
criterion row, and report a grain that neither producer stored.

The method computes nothing. It does not sum across trials, and it
derives no enrolment ratio. `.build_cohort_flow()` sums the enrolled
counts to build its comparator-draw step, and that sum is a renderer's.

An enrollment that stored no comparator-draw table gets NO ROW.

#### Usage

    TTEPlan$get_matching()

#### Returns

A data.table with columns `enrollment_id`, `enrollment_period_id`,
`n_intervention_total`, `n_comparator_total`, `n_intervention_enrolled`
and `n_comparator_enrolled`.

------------------------------------------------------------------------

### `TTEPlan$get_subgroups()`

Every stored stratified estimate, as one flat table.

Each row describes one trial, estimand, weighting, subgroup variable and
level. A skipped subgroup result gives no rows. The method stops when a
stored result lacks a per-level decision.

The rows hold the numbers that `$rd_by_subgroup()` describes, at the end
of follow-up. `em_rd_statistic`, `em_rd_df`, `em_rd_pvalue` and
`em_rd_status` are the Wald test of the risk differences, on the
additive scale. They repeat on every row of a result. A level that fails
the minimum-events rule has no risk, no risk difference, no risk ratio
and no contrast, and its statuses say so. The test is then withheld. The
persons, the events and the balance stay.

#### Usage

    TTEPlan$get_subgroups()

#### Returns

A data.table with `ett_id`, `estimand`, `weights`, `subgroup_var`,
`subgroup_level` and `horizon_status`. The arm totals are `persons_int`,
`persons_cmp`, `events_int` and `events_cmp`. The estimates are
`risk_int`, `risk_cmp`, `rd`, `rd_lo`, `rd_hi`, `interval_status`, `rr`,
`rr_lo`, `rr_hi` and `rr_status`. The contrasts are `rd_diff`,
`rd_diff_lo`, `rd_diff_hi`, `rd_diff_status`, `rr_ratio`, `rr_ratio_lo`,
`rr_ratio_hi` and `rr_ratio_status`. The joint test gives
`em_rd_statistic`, `em_rd_df`, `em_rd_pvalue` and `em_rd_status`. The
remaining fields are `smd_max`, `smd_max_variable`,
`person_trials_missing`, `n_boot`, `seed` and `conf_level`.

------------------------------------------------------------------------

### `TTEPlan$get_horizon_windows()`

Every stored window of the minimum-events rule, as one flat table.

One row per emulated trial, estimand, follow-up window and arm. A window
is 52 weeks wide, and the last window ends at the follow-up of the ETT.
`py_weighted` and `events_weighted` are the weighted person-years and
events of the arm in the window. `rate_pooled` is the weighted events of
both arms over the weighted person-years of both arms. `events_expected`
is `rate_pooled` times `py_weighted`, the expected events under the
null. `pass` is the decision of the window: both arms reach
`min_expected_events_per_arm_per_year`.

Each row repeats the record it came from: `weight_col`,
`min_expected_events_per_arm_per_year`, `horizon_reportable_weeks` and
`horizon_status`. The method computes nothing. A result stored before
the rule gives no rows.

The table is the diagnostic of the rule. For an ETT of an enrollment
that sets `minimum_events_rule_exempt: true`, `pass` and
`horizon_reportable_weeks` still hold the computed decision, and
`horizon_status` reads `"exempt from minimum-events rule"`. The rule
withholds none of its estimates. `$get_estimates()` gives the reporting
horizon, which is then the follow-up of the ETT.

A feasibility-horizon ETT gets no row. Its decision shows only in the
Minimum events sheets.

#### Usage

    TTEPlan$get_horizon_windows()

#### Returns

A data.table with columns `ett_id`, `estimand`, `weight_col`,
`min_expected_events_per_arm_per_year`, `window_lo`, `window_hi`, `arm`,
`py_weighted`, `events_weighted`, `rate_pooled`, `events_expected`,
`pass`, `horizon_reportable_weeks` and `horizon_status`.

------------------------------------------------------------------------

### `TTEPlan$get_protocol_table()`

The target trial protocol table of one emulated trial.

The table has seven rows, one per protocol component in the order of
Dickerman et al., Table S1. Its three columns are `Protocol component`,
`Target trial specification` and `Target trial emulation`.

`$export_tables()` puts the table on the Specification sheet.
`$excel_spec_summary()` puts it on the Target trial protocol sheet. Both
sheets add a title and a note above it.

The specification column holds the clinical fields of the spec and the
prose under `target_trial`. The emulation column states the rules of the
`implementation` blocks. In it, each variable, criterion and exposure
level shows as its `name` or arm label in the spec. A variable that the
spec does not name shows as its column name.

The method reads `plan$spec` and `plan$ett`, and the rare-condition
decision when the plan holds one. It works from s0 on. It gives default
censoring settings only when the plan has no current s2 stamp, stored s3
result or feasibility result. Otherwise it uses the chosen ETT's s3
result, or its current s2 settings if that ETT has no result. Missing
settings appear as "not recorded", including those absent from an
existing result.

#### Usage

    TTEPlan$get_protocol_table(ett_id = NULL)

#### Arguments

- `ett_id`:

  Character(1), the emulated trial the table documents. `NULL` takes the
  first ETT in the grid. A feasibility-horizon ETT is not in the grid
  this method reads, so its id stops as an unknown id.

#### Returns

A data.table with 7 rows and 3 character columns.

------------------------------------------------------------------------

### `TTEPlan$recompute_baselines()`

Recompute baseline characteristic tables in-process.

Reads each enrollment's smallest analysis file (and the raw file when
present) from disk and re-runs the new `swereg_table1` engine. The file
is one of a reported ETT, never one of a feasibility-horizon ETT. Used
to refresh stale results after upgrading swereg, without re-running the
full `$s3_analyze()` pipeline.

This is a PRODUCER, and the read is s3's. It calls
`.s3_enrollment_worker()`, the same worker `$s3_analyze()` calls, and it
stores what the worker returns. No renderer in the export path opens an
analysis file.

The method skips an enrollment whose cached panels are current and whose
result holds the name `adherence`. The panel rule is
`.baseline_panel_is_stale()`, the one `$export_tables()` uses. Each
present panel MUST be a `swereg_table1` and MUST carry `smd_numeric`. A
result holding no panel at all is not stale. A result without the name
`adherence` is recomputed, also when its panels are current. A stored
`adherence = NULL` holds the name, so it causes no recompute.
`enrollment_ids` names which enrollments to consider, and the same rules
then decide each one.

`force = TRUE` skips the staleness test and recomputes every named
enrollment. It changes nothing else. The method still reads the stored
result, and it still carries forward every field the worker does not
return. Use it when the worker changed and the panel schema did not.

The method reports on one line how many enrollments it recomputed and
how many it skipped. The method warns when an enrollment it decides to
recompute has no analysis file on disk. That enrollment counts as
neither. A skipped enrollment never reaches that check, so a current
enrollment raises no warning about a missing file.

The method stops when an ETT of a named enrollment does not carry the s2
stamp of the current s1 run, as `$s3_analyze()` does. Its analysis files
then do not come from the current s1 run. A recomputed panel takes the
s1 and s2 run stamps of the analysis file it reads.

`$export_tables()` calls this method on its own when a stored panel is
stale. It also calls it when a stored result holds no name `adherence`
and the raw file of that enrollment is in the output directory. Call it
yourself when you want the refresh to be a visible step. The lazy path
costs minutes. Whether it runs at all depends on what a cached plan
happens to hold.

#### Usage

    TTEPlan$recompute_baselines(
      output_dir = NULL,
      enrollment_ids = NULL,
      force = FALSE
    )

#### Arguments

- `output_dir`:

  Optional directory holding the `.qs2` files. Defaults to
  `self$output_dir`.

- `enrollment_ids`:

  Optional character vector. If NULL, refreshes every enrollment in
  `self$results_enrollment`.

- `force`:

  Logical. `TRUE` skips the staleness test and recomputes every named
  enrollment. It still carries forward every field the worker does not
  return. Defaults to `FALSE`.

#### Returns

`invisible(self)`.

------------------------------------------------------------------------

### `TTEPlan$slurm_job()`

Describe one Slurm job that runs one pipeline stage. The job body is a
single `Rscript` call to
[`tte_stage()`](https://papadopoulos-lab.github.io/swereg/reference/tte_stage.md),
and this method writes nothing.

The job name is derived, not passed: it is
`paste0(self$project_prefix, "_", stage)`. That is what keeps job names
unique across the projects that share one queue.

Every argument this method forwards reaches the script as a literal, so
`impute_fn` is absent from it. A function has no literal that a job
script can carry. Set `impute_fn` in the project's own stage script, or
call
[`tte_stage()`](https://papadopoulos-lab.github.io/swereg/reference/tte_stage.md)
directly.

#### Usage

    TTEPlan$slurm_job(
      stage,
      n_workers = .slurm_job_workers(stage),
      cpus = n_workers,
      mem = "95G",
      time,
      requeue = NULL,
      exclusive = TRUE,
      enrollment_ids = NULL,
      ett_ids = NULL,
      stabilize = NULL,
      estimate_ipcw_pp_with_gam = NULL,
      estimate_ipcw_pp_separately_by_treatment = NULL,
      work_root = NULL
    )

#### Arguments

- `stage`:

  One of `"s1"`, `"s2"`, `"s3"` or `"feasibility"`.

- `n_workers`:

  Worker count for the stage, forwarded to
  [`tte_stage()`](https://papadopoulos-lab.github.io/swereg/reference/tte_stage.md)
  as a named argument. The default is per stage:
  `default_n_workers("s1")` for `"s1"`, `1L` for `"s2"`,
  `default_n_workers("s3")` for `"s3"`, and
  `default_n_workers("feasibility")` for `"feasibility"`.

- `cpus`:

  Cores the job asks Slurm for. Defaults to `n_workers`.

- `mem`:

  Memory request in Slurm's own notation. Defaults to `"95G"`.

- `time`:

  Wall-clock limit, as `HH:MM:SS` or `D-HH:MM:SS`. There is no default,
  because a job that outlives its stage costs a queue slot.

- `requeue`:

  Logical(1), or `NULL` for the per-stage default. `TRUE` asks Slurm to
  requeue the job after a node failure. `NULL` gives `FALSE` for `"s1"`
  and `TRUE` for the other three stages. s1 deletes its own work
  directory at the start of every run, so a requeued s1 destroys the
  work the failed run had already done. The other stages delete nothing
  at start.

- `exclusive`:

  Logical(1). `TRUE` asks for the whole node.

- `enrollment_ids`:

  Character vector of enrollment ids for `"s3"`, or `NULL` to leave the
  stage default. Forwarded to
  [`tte_stage()`](https://papadopoulos-lab.github.io/swereg/reference/tte_stage.md)
  by name.

- `ett_ids`:

  Character vector of ETT ids for `"s3"`, or `NULL` to leave the stage
  default. Forwarded to
  [`tte_stage()`](https://papadopoulos-lab.github.io/swereg/reference/tte_stage.md)
  by name.

- `stabilize`:

  Logical(1) for `"s1"`, or `NULL` to leave the stage default. Forwarded
  to
  [`tte_stage()`](https://papadopoulos-lab.github.io/swereg/reference/tte_stage.md)
  by name.

- `estimate_ipcw_pp_with_gam`:

  Logical(1) for `"s2"`, or `NULL` to leave the stage default. Forwarded
  to
  [`tte_stage()`](https://papadopoulos-lab.github.io/swereg/reference/tte_stage.md)
  by name.

- `estimate_ipcw_pp_separately_by_treatment`:

  `TRUE` for `"s2"`, or `NULL` to leave the stage default. Forwarded to
  [`tte_stage()`](https://papadopoulos-lab.github.io/swereg/reference/tte_stage.md)
  by name.

- `work_root`:

  Scratch root for `"s1"`, or `NULL` to leave the stage default.
  Forwarded to
  [`tte_stage()`](https://papadopoulos-lab.github.io/swereg/reference/tte_stage.md)
  by name. The path reaches the script as the literal the caller gave.
  It names a directory on the compute node, so nothing normalises it
  here. That directory MUST exist on the compute node when the job runs.

#### Returns

An object of class `slurm_it`, from
[`batchit::slurm_it()`](https://papadopoulos-lab.github.io/batchit/reference/slurm_it.html).

------------------------------------------------------------------------

### `TTEPlan$add_one_ett()`

Add one ETT to the plan.

TTE (target trial emulation) names the method and the class prefix. An
ETT (emulated target trial) names one cell of the grid: one outcome x
one follow_up x one enrollment_id, and one row of `$ett`. ETT is always
countable. Write "one ETT" or "12 ETTs", never "the ETT approach".

ETTs sharing an enrollment_id use the same trial panels (same comparator
draw, same age group, same confounders). They differ only in outcome
and/or follow-up duration. This avoids redundant re-enrollment for each
outcome/follow-up combo.

#### Usage

    TTEPlan$add_one_ett(
      enrollment_id,
      outcome_var,
      outcome_name,
      follow_up,
      confounder_vars,
      subgroup_vars = NULL,
      time_treatment_var,
      eligible_var,
      observed_var = NULL,
      intervention_tolerance_weeks = 0L,
      comparator_tolerance_weeks = 0L,
      argset = list(),
      feasibility_horizon = FALSE,
      death_var = NULL
    )

#### Arguments

- `enrollment_id`:

  Character, enrollment group identifier (e.g., "01").

- `outcome_var`:

  Character, name of the outcome column.

- `outcome_name`:

  Character, short human-readable outcome label (used in forest plot
  rows and Table S11).

- `follow_up`:

  Integer, follow-up duration in weeks.

- `confounder_vars`:

  Character vector of confounder column names.

- `subgroup_vars`:

  Character vector or NULL, baseline subgroup columns for
  effect-modification analyses (default: NULL).

- `time_treatment_var`:

  Character or NULL, time-varying treatment column.

- `eligible_var`:

  Character or NULL, eligibility column.

- `observed_var`:

  The observation encoding, or NULL. Give a list with exactly one of
  `column` and `sentinel`. See the observation contract section of
  [`tteplan_read_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_read_spec.md).

- `intervention_tolerance_weeks`:

  Integer, the tolerance in weeks for the intervention arm (default:
  0L).

- `comparator_tolerance_weeks`:

  Integer, the tolerance in weeks for the comparator arm (default: 0L).

- `argset`:

  Named list with age_group, age_min, age_max (and optional
  person_id_var, outcome_description).

- `feasibility_horizon`:

  Logical(1), `FALSE` by default. `TRUE` marks a feasibility-horizon
  ETT. s2 builds it as any other ETT, s3 computes only the
  minimum-events rule for it, and only the Minimum events sheets show
  it. The spec key `feasibility_follow_up_weeks` adds these ETTs. The
  grid also adds one at the next whole year of a follow-up that is not a
  whole number of years. It adds none where the enrollment already has
  an ETT of that length. See
  [`tteplan_read_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_read_spec.md).

- `death_var`:

  Character or NULL, the logical column that is `TRUE` in the week of
  death (default: NULL). Every ETT of one enrollment MUST have the same
  value. An enrollment without `observed_var` places a death by
  interval, and not by week. See
  [TTEDesign](https://papadopoulos-lab.github.io/swereg/reference/TTEDesign.md).

------------------------------------------------------------------------

### `TTEPlan$enrollment_spec()`

Extract enrollment spec for the i-th enrollment_id group.

#### Usage

    TTEPlan$enrollment_spec(i = 1L)

#### Arguments

- `i`:

  Integer index (1-based).

#### Returns

A list with:

- design:

  A
  [TTEDesign](https://papadopoulos-lab.github.io/swereg/reference/TTEDesign.md)
  object with column mappings. It carries the observation encoding and
  both arm tolerances that the spec declared for this enrollment, and
  the death column of the spec.

- enrollment_id:

  Character, the enrollment group ID

- age_range:

  Numeric vector of length 2: c(min, max)

- n_threads:

  Integer, number of data.table threads to use

- treatment_impl:

  List with variable, intervention_value, comparator_value (present when
  plan was built from a spec)

- comparator_to_intervention_ratio:

  Numeric. The draw takes this many times a trial's count of
  intervention individuals, capped at the comparators that trial holds.
  Present when the plan was built from a spec.

- seed:

  Integer. It makes the comparator draw reproducible. Present when the
  plan was built from a spec.

- reported_follow_up_time:

  Integer, the longest follow-up of the reported ETTs of the enrollment,
  in weeks. Present only when the enrollment holds a horizon-only ETT:
  the feasibility horizon, or the whole year that decides a part-year
  horizon. `design$follow_up_time` then covers the horizon-only ETTs
  too.

------------------------------------------------------------------------

### `TTEPlan$excel_spec_summary()`

Export the study specification to a standalone Excel file.

Writes the preregistration sheets of the plan. The Study Specification
sheet summarises the spec (design, follow-up, criteria, confounders, the
minimum-events rule, outcomes, enrollments) with ICD-10/ATC code
annotations from the code registry. The Target trial protocol sheet
documents one ETT. The Rare conditions sheet is written only when the
plan holds a current sparse decision: the rule in `$spec` still hashes
to `$sparse_rule_hash`, and s1 completed for it. Without one, the Study
Specification sheet reads the rule as not decided yet. The workbook is
available from s0. For the same plan state, Study Specification matches
the sheet in `feasibility.xlsx`. For the same `protocol_ett_id`, Target
trial protocol matches the protocol on the Specification sheet in
`tables.xlsx`. The first describes censoring for all reported ETTs. The
second describes censoring for the selected ETT. See
`$get_protocol_table()` for the source of these settings. The export
reports rare conditions by comparison.

#### Usage

    TTEPlan$excel_spec_summary(path = NULL, protocol_ett_id = NULL)

#### Arguments

- `path`:

  Optional output path override. If `NULL` (default), writes to
  `self$spec_xlsx` (that is, `spec_<version>.xlsx` inside
  `self$dir_results`, where `<version>` is `self$spec_version`).

- `protocol_ett_id`:

  Optional ETT id that the Target trial protocol sheet documents. `NULL`
  (default) takes the first ETT of the grid. An id the plan does not
  hold warns and falls back to the first ETT.

#### Returns

`invisible(self)`

------------------------------------------------------------------------

### `TTEPlan$reload_spec()`

Refresh cosmetic spec fields (enrollment names, treatment arm labels,
outcome names, ETT descriptions) on a cached plan without re-running the
upstream pipeline.

The reload checks the study text and reporting choices against the saved
design before updating them. Outcome labels follow the combined
variable.

It also copies `min_expected_events_per_arm_per_year`, the threshold of
the minimum-events rule. A changed threshold needs no rerun of s1 or s2.
The writers stop until `$s3_analyze()` reruns.

It also copies `study$primary_result`. If the plan holds results, a
change of the primary result warns and gives the old and the new value.

Structural fields (confounders, exclusion criteria, follow-up windows,
comparator-draw parameters, the design of an enrollment, the minimum
duration of an arm, etc.) are *not* applied - they would invalidate the
cached results. The differences are surfaced via a loud warning and
recorded in `self$spec_reload_skipped_diffs`. The two design keys,
`period_width` and `admin_censoring_isoyearweek`, are structural fields.
[`tteplan_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_load.md)
refuses a plan built before swereg 27.3.10, whose stored spec lacks
them.

The reload stops when an enrollment has another `design` than in the
plan. Build a new plan then. s1 would otherwise run the design of the
old spec.

#### Usage

    TTEPlan$reload_spec(spec_path = NULL, quiet = FALSE)

#### Arguments

- `spec_path`:

  Optional path to a `.yaml` study spec file. If `NULL` (default), uses
  `self$spec_path` (resolved from `dir_spec_cp` +
  `filename_spec(spec_version)`).

- `quiet`:

  Logical, suppress the success message (default FALSE).

#### Returns

`invisible(self)`.

------------------------------------------------------------------------

### `TTEPlan$new()`

Create a new TTEPlan object.

#### Usage

    TTEPlan$new(project_prefix, skeleton_files, global_max_isoyearweek, ett = NULL)

#### Arguments

- `project_prefix`:

  Character, string used for file naming.

- `skeleton_files`:

  Character vector of skeleton file paths.

- `global_max_isoyearweek`:

  Administrative censoring boundary (isoyearweek string).

- `ett`:

  NULL or a data.table with per-ETT columns including design params.

------------------------------------------------------------------------

### `TTEPlan$check_version()`

Check if this object's schema version matches the current class version.
Errors if the object was saved with an older schema.

#### Usage

    TTEPlan$check_version()

#### Returns

`invisible(TRUE)` if versions match. Errors otherwise with an actionable
migration message.

------------------------------------------------------------------------

### `TTEPlan$get_sparse_decision()`

Read the frozen decision of the spec's `rare_condition_rule`.

#### Usage

    TTEPlan$get_sparse_decision()

#### Returns

A copy of the `sparse_decision` field, or NULL when the spec has no
`rare_condition_rule` or s1 has not run. `label` names the condition
that the counts refer to: "Prior stroke" for a confounder named "No
prior stroke".

------------------------------------------------------------------------

### `TTEPlan$save()`

Save the plan to disk as `tteplan.qs2`.

Writes to `self$tteplan` by default – that is, `tteplan.qs2` inside the
directory resolved from `self$dir_tteplan_cp`. Supply `dir` to override
the destination (deprecated; used only by in-flight scripts that don't
yet have a `dir_tteplan_cp`).

Captures the destination path FIRST, then invalidates every
[CandidatePath](https://papadopoulos-lab.github.io/swereg/reference/CandidatePath.md)
on the plan (and on its embedded
[RegistryStudy](https://papadopoulos-lab.github.io/swereg/reference/RegistryStudy.md))
so the on-disk file never carries the saving host's resolved paths.
Reload with
[`tteplan_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_load.md).

#### Usage

    TTEPlan$save(dir = NULL)

#### Arguments

- `dir`:

  Optional destination directory override. If `NULL` (default), writes
  to `self$tteplan`.

#### Returns

Invisibly returns the file path.

------------------------------------------------------------------------

### `TTEPlan$clone()`

The objects of this class are cloneable with this method.

#### Usage

    TTEPlan$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.

## Examples

``` r
if (FALSE) { # \dontrun{
plan <- TTEPlan$new(
  project_prefix = "myproject",
  skeleton_files = skeleton_files,
  global_max_isoyearweek = "2023-52"
)
plan$add_one_ett(
  outcome_var = "death",
  outcome_name = "Death",
  follow_up = 52,
  confounder_vars = c("age", "education"),
  time_treatment_var = "rd_intervention",
  eligible_var = "eligible",
  argset = list(age_group = "50_60", age_min = 50, age_max = 60)
)

# Extract first enrollment spec for interactive testing
enrollment_spec <- plan[[1]]
enrollment_spec$design
enrollment_spec$age_range
} # }
```
