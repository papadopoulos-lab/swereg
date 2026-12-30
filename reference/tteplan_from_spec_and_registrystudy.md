# Create a TTEPlan from a study specification

Builds a
[TTEPlan](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md)
with a full ETT grid (enrollments x outcomes x follow-up) from the
parsed study specification and a pre-loaded
[RegistryStudy](https://papadopoulos-lab.github.io/swereg/reference/RegistryStudy.md).
Also stores each enrollment's treatment implementation details in the
ETT data.table so they are available via `plan[[i]]$treatment_impl`.

## Usage

``` r
tteplan_from_spec_and_registrystudy(
  study,
  candidate_dir_spec,
  candidate_dir_tteplan,
  candidate_dir_results,
  spec_version = NULL,
  project_id = NULL,
  n_skeleton_files = NULL,
  check_skeletons = TRUE,
  document_sources = NULL
)
```

## Arguments

- study:

  A
  [RegistryStudy](https://papadopoulos-lab.github.io/swereg/reference/RegistryStudy.md)
  R6 object, typically loaded via
  [`registrystudy_load()`](https://papadopoulos-lab.github.io/swereg/reference/registrystudy_load.md).
  Owns the rawbatch and skeleton path candidates. A list MAY stand in
  for it, as the package tests do. The list MUST carry `skeleton_files`.
  Without a `work_root`, s1 reads `data_meta_dir` from it for its work
  directory. A list has no `$assert_skeletons_consistent()`, so pass
  `check_skeletons = FALSE` here and to
  `$s1_generate_enrollments_and_ipw()`. When the first file exists and
  is named `skeleton_<n>.qs2`, the list also needs `$load_skeleton()`.

- candidate_dir_spec:

  Character vector of candidate directories that contain the spec YAML
  `spec_vXXX.yaml`. The first existing directory is used to locate the
  spec.

- candidate_dir_tteplan:

  Character vector of candidate directories where `tteplan.qs2` lives
  (or will be created by `plan$save()`).

- candidate_dir_results:

  Character vector of candidate directories for the results BASE
  directory (without the version suffix – the plan appends
  `spec_version` internally).

- spec_version:

  Optional character scalar like `"v003"` selecting the spec YAML. When
  `NULL`, read from `spec$study$implementation$version`.

- project_id:

  Optional character scalar for display/logging. When `NULL`, read from
  `spec$study$implementation$project_prefix`.

- n_skeleton_files:

  Optional integer: if not NULL, only the first `n_skeleton_files` files
  are used (for faster dev iterations). Stored on the plan as
  `n_skeleton_files_limit` so
  [`tteplan_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_load.md)
  can re-apply it after a host transfer.

- check_skeletons:

  Logical (default `TRUE`). Run
  [RegistryStudy](https://papadopoulos-lab.github.io/swereg/reference/RegistryStudy.md)`$assert_skeletons_consistent()`
  before reading any skeleton, so a half-rebuilt or stale skeleton store
  stops here rather than flowing into a TTE plan. It scans every sidecar
  in the skeleton directory, which on a large store is minutes over a
  network mount. Pass `FALSE` only for a dev iteration you do not intend
  to trust, typically alongside `n_skeleton_files`.

- document_sources:

  A list of register and variable descriptions. See
  [`vignette("tte-workflow")`](https://papadopoulos-lab.github.io/swereg/articles/tte-workflow.md)
  for the fields and the separate exposure build record. `NULL` permits
  computation. The document writers stop without these sources.

## Value

A
[TTEPlan](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md)
object with the full ETT grid, embedded `registrystudy`, and
CandidatePath fields populated.

## Details

It carries each enrollment's observation encoding and both arm
tolerances from the spec into the ETT data.table. `plan[[i]]$design`
reads them back onto a
[TTEDesign](https://papadopoulos-lab.github.io/swereg/reference/TTEDesign.md).
See the observation contract section of
[`tteplan_read_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_read_spec.md).

Directory-resolution fields (`dir_tteplan_cp`, `dir_spec_cp`,
`dir_results_cp`) are stored on the plan as
[CandidatePath](https://papadopoulos-lab.github.io/swereg/reference/CandidatePath.md)
instances. Stage scripts (`s1.R`, `s2.R`, `s3.R`, `s4_export.R`) can
then re-load the plan on any host with
[`tteplan_locate_and_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_locate_and_load.md)
and call `plan$save()`, `plan$s1_generate_enrollments_and_ipw()`, etc.
without re-specifying any paths.

The plan takes `period_width` and `global_max_isoyearweek` from the spec
keys `period_width` and `admin_censoring_isoyearweek`. See the design
keys section of
[`tteplan_read_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_read_spec.md).
The function does not compare the week with the skeleton.

When the first skeleton file exists, the function loads it and runs
[`tteplan_validate_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_validate_spec.md)
on it. When the file does not exist, the function gives the message
`prevalent-user check skipped: no skeleton loaded`.

## See also

[`registrystudy_load()`](https://papadopoulos-lab.github.io/swereg/reference/registrystudy_load.md),
[`tteplan_locate_and_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_locate_and_load.md)

Other tte_spec:
[`tteplan_apply_derived_confounders()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_apply_derived_confounders.md),
[`tteplan_apply_exclusions()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_apply_exclusions.md),
[`tteplan_excel_spec_summary()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_excel_spec_summary.md),
[`tteplan_osf_text()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_osf_text.md),
[`tteplan_read_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_read_spec.md),
[`tteplan_validate_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_validate_spec.md)
