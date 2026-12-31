# Package index

## Core functions

Main functions for creating and manipulating longitudinal skeletons

- [`create_skeleton()`](https://papadopoulos-lab.github.io/swereg/reference/create_skeleton.md)
  : Create longitudinal data skeleton
- [`add_onetime()`](https://papadopoulos-lab.github.io/swereg/reference/add_onetime.md)
  : Add one-time data to skeleton
- [`add_annual()`](https://papadopoulos-lab.github.io/swereg/reference/add_annual.md)
  : Add annual data to skeleton

## Medical data integration

Functions for adding medical registry data

- [`add_diagnoses()`](https://papadopoulos-lab.github.io/swereg/reference/add_diagnoses.md)
  : Add diagnosis data to skeleton
- [`add_operations()`](https://papadopoulos-lab.github.io/swereg/reference/add_operations.md)
  : Add surgical operation data to skeleton
- [`add_cancer_without_morphology()`](https://papadopoulos-lab.github.io/swereg/reference/add_cancer_without_morphology.md)
  : Add cancer diagnoses by topography (site only, ignoring morphology)
- [`add_rx()`](https://papadopoulos-lab.github.io/swereg/reference/add_rx.md)
  : Add prescription drug data to skeleton
- [`add_rxpre2dup()`](https://papadopoulos-lab.github.io/swereg/reference/add_rxpre2dup.md)
  : Add PRE2DUP drug use periods to skeleton
- [`rxpre2dup_read_design()`](https://papadopoulos-lab.github.io/swereg/reference/rxpre2dup_read_design.md)
  : Read a PRE2DUP package design file
- [`add_cods()`](https://papadopoulos-lab.github.io/swereg/reference/add_cods.md)
  : Add cause of death data to skeleton
- [`add_quality_registry()`](https://papadopoulos-lab.github.io/swereg/reference/add_quality_registry.md)
  : Add quality registry data to skeleton

## Charlson comorbidity index

Charlson code lists and the Charlson score from strictly prior diagnoses

- [`charlson_codes()`](https://papadopoulos-lab.github.io/swereg/reference/charlson_codes.md)
  : Charlson comorbidity code lists
- [`charlson_codes_absent()`](https://papadopoulos-lab.github.io/swereg/reference/charlson_codes_absent.md)
  : Charlson codes that no observed diagnosis matches
- [`add_charlson()`](https://papadopoulos-lab.github.io/swereg/reference/add_charlson.md)
  : Add a Charlson comorbidity score to a skeleton

## Data transformation

Functions for transforming data structure and creating derived variables

- [`make_rowind_first_occurrence()`](https://papadopoulos-lab.github.io/swereg/reference/make_rowind_first_occurrence.md)
  : Transform a row-dependent variable to a row-independent variable
  using first occurrence

## Survival analysis

Helper functions for time-to-event and survival analysis

- [`steps_to_first()`](https://papadopoulos-lab.github.io/swereg/reference/steps_to_first.md)
  : Calculate steps until first TRUE in a forward window
- [`any_events_prior_to()`](https://papadopoulos-lab.github.io/swereg/reference/any_events_prior_to.md)
  : Check for any TRUE values in a prior calendar window

## Target trial emulation

Functions and classes for causal inference using target trial emulation
methodology

- [`TTEDesign`](https://papadopoulos-lab.github.io/swereg/reference/TTEDesign.md)
  : TTEDesign class for target trial emulation

- [`TTEPlan`](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md)
  : TTEPlan class for trial generation planning

- [`TTEEnrollment`](https://papadopoulos-lab.github.io/swereg/reference/TTEEnrollment.md)
  : TTEEnrollment class for target trial emulation

- [`tte_stage()`](https://papadopoulos-lab.github.io/swereg/reference/tte_stage.md)
  : Run one target trial emulation pipeline stage

- [`tte_s0_flags()`](https://papadopoulos-lab.github.io/swereg/reference/tte_s0_flags.md)
  :

  Read the command-line flags of a project's `s0_init.R`

- [`tteplan_adherence_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_data.md)
  : Get protocol adherence by week

- [`tteplan_adherence_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_adherence_table.md)
  : Format protocol adherence as a table

- [`tteplan_apply_derived_confounders()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_apply_derived_confounders.md)
  : Compute derived confounder columns from a study spec

- [`tteplan_apply_exclusions()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_apply_exclusions.md)
  : Apply exclusion criteria from a study spec to a skeleton

- [`tteplan_check_documents()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_check_documents.md)
  : Check the study documents before a run

- [`tteplan_check_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_check_spec.md)
  : Check a YAML study specification and list every problem

- [`tteplan_estimates_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_data.md)
  : Get stored estimates for a forest plot or a table

- [`tteplan_estimates_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_estimates_table.md)
  : Format estimates as a table

- [`tteplan_excel_spec_summary()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_excel_spec_summary.md)
  : Write the specification workbook from a spec, without a plan

- [`tteplan_feasibility_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_feasibility_data.md)
  : Get the decisions of the minimum-events rule by year

- [`tteplan_feasibility_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_feasibility_table.md)
  : Format the decisions of the minimum-events rule as a table

- [`tteplan_flow_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_flow_data.md)
  : Get the flow of persons and person-trials

- [`tteplan_flow_diagram()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_flow_diagram.md)
  : Draw the flow of persons and person-trials

- [`tteplan_flow_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_flow_plot.md)
  : Draw the flow of persons and person-trials as a grob

- [`tteplan_forest_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_forest_plot.md)
  : Plot risk differences and risk ratios

- [`tteplan_from_spec_and_registrystudy()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_from_spec_and_registrystudy.md)
  : Create a TTEPlan from a study specification

- [`tteplan_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_load.md)
  : Load a TTEPlan from disk with the current class definition

- [`tteplan_locate_and_load()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_locate_and_load.md)
  : Locate and load a TTEPlan from candidate directories

- [`tteplan_not_estimated_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_not_estimated_data.md)
  : Get the comparisons that were not estimated

- [`tteplan_osf_text()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_osf_text.md)
  : Write the OSF preregistration text that a spec determines

- [`tteplan_protocol_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_protocol_data.md)
  : Get the target trial protocol

- [`tteplan_protocol_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_protocol_table.md)
  : Format the target trial protocol as a table

- [`tteplan_read_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_read_spec.md)
  : Read and validate a YAML study specification

- [`tteplan_risk_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_risk_data.md)
  : Get cumulative risks and the numbers at risk

- [`tteplan_risk_plot()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_risk_plot.md)
  : Plot cumulative risk and the numbers at risk

- [`tteplan_select_ett()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_select_ett.md)
  : Select one emulated trial

- [`tteplan_table1()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_table1.md)
  : Format baseline characteristics by arm

- [`tteplan_table1_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_table1_data.md)
  : Get baseline characteristics as numbers

- [`tteplan_validate_spec()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_validate_spec.md)
  : Validate spec variables against skeleton data

- [`tteplan_variables_data()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_variables_data.md)
  : Get the study variables

- [`tteplan_variables_table()`](https://papadopoulos-lab.github.io/swereg/reference/tteplan_variables_table.md)
  : Format the study variables as a table

- [`tteenrollment_fill_aggregates()`](https://papadopoulos-lab.github.io/swereg/reference/tteenrollment_fill_aggregates.md)
  : Count the missing follow-up confounder values of a trial panel

- [`tteenrollment_fill_followup_confounders()`](https://papadopoulos-lab.github.io/swereg/reference/tteenrollment_fill_followup_confounders.md)
  : Carry the last observed confounder value forward through follow-up

- [`tteenrollment_fill_summary()`](https://papadopoulos-lab.github.io/swereg/reference/tteenrollment_fill_summary.md)
  : Report what the follow-up confounder fill changed

- [`tteenrollment_impute_confounders()`](https://papadopoulos-lab.github.io/swereg/reference/tteenrollment_impute_confounders.md)
  : Impute missing confounders by sampling from observed values

- [`tteenrollment_rates_combine()`](https://papadopoulos-lab.github.io/swereg/reference/tteenrollment_rates_combine.md)
  : Combine and format multiple rates outputs into a publication-ready
  table

- [`tteenrollment_rbind()`](https://papadopoulos-lab.github.io/swereg/reference/tteenrollment_rbind.md)
  : Combine multiple enrollment objects

- [`skeleton_eligible_age_range()`](https://papadopoulos-lab.github.io/swereg/reference/skeleton_eligible_age_range.md)
  : Check eligibility based on age range

- [`skeleton_eligible_combine()`](https://papadopoulos-lab.github.io/swereg/reference/skeleton_eligible_combine.md)
  : Combine multiple eligibility criteria

- [`skeleton_eligible_isoyears()`](https://papadopoulos-lab.github.io/swereg/reference/skeleton_eligible_isoyears.md)
  : Check eligibility based on ISO years

- [`skeleton_eligible_no_events_in_window_excluding_wk0()`](https://papadopoulos-lab.github.io/swereg/reference/skeleton_eligible_no_events_in_window_excluding_wk0.md)
  : Check eligibility based on no events in prior window (excluding
  baseline week)

- [`skeleton_eligible_no_events_lifetime_before_and_after_baseline()`](https://papadopoulos-lab.github.io/swereg/reference/skeleton_eligible_no_events_lifetime_before_and_after_baseline.md)
  : Check eligibility based on no events ever (person-level, before and
  after baseline)

- [`skeleton_eligible_no_observation_in_window_excluding_wk0()`](https://papadopoulos-lab.github.io/swereg/reference/skeleton_eligible_no_observation_in_window_excluding_wk0.md)
  : Check eligibility based on no observation of a specific value
  (excluding baseline week)

## Parallel processing

Progress handlers and worker-count helpers for parallel batch processing

- [`setup_progress_handlers()`](https://papadopoulos-lab.github.io/swereg/reference/setup_progress_handlers.md)
  : Install a progressr handler for interactive R and for job logs
- [`default_n_workers()`](https://papadopoulos-lab.github.io/swereg/reference/default_n_workers.md)
  : Resolve the default number of parallel workers for a pipeline stage

## Skeleton pipeline

RegistryStudy + Skeleton R6 classes and functions for batched skeleton
processing

- [`RegistryStudy`](https://papadopoulos-lab.github.io/swereg/reference/RegistryStudy.md)
  : RegistryStudy: Unified R6 class for skeleton pipeline
- [`Skeleton`](https://papadopoulos-lab.github.io/swereg/reference/Skeleton.md)
  : Skeleton: per-batch time grid + derived columns with provenance
- [`registrystudy_load()`](https://papadopoulos-lab.github.io/swereg/reference/registrystudy_load.md)
  : Locate and load a RegistryStudy from candidate metadata directories
- [`create_skeleton()`](https://papadopoulos-lab.github.io/swereg/reference/create_skeleton.md)
  : Create longitudinal data skeleton
- [`validate_skeleton_structure()`](https://papadopoulos-lab.github.io/swereg/reference/validate_skeleton_structure.md)
  : Validate skeleton structure

## Multi-host path resolution

CandidatePath R6 class + helpers for resolving directories that live at
different locations on different hosts

- [`CandidatePath`](https://papadopoulos-lab.github.io/swereg/reference/CandidatePath.md)
  : CandidatePath: a directory with multiple candidate locations
- [`first_existing_path()`](https://papadopoulos-lab.github.io/swereg/reference/first_existing_path.md)
  : First candidate path that exists
- [`invalidate_candidate_paths()`](https://papadopoulos-lab.github.io/swereg/reference/invalidate_candidate_paths.md)
  : Invalidate every CandidatePath cache inside an R6 object

## Utility functions

Helper functions for data processing

- [`fread_raw()`](https://papadopoulos-lab.github.io/swereg/reference/fread_raw.md)
  : Read a raw registry file with fread, then lowercase names
- [`qs2_read()`](https://papadopoulos-lab.github.io/swereg/reference/qs2_read.md)
  : Read a standard-format qs2 file
- [`qs2_write_atomic()`](https://papadopoulos-lab.github.io/swereg/reference/qs2_write_atomic.md)
  : Atomically write an object to a qs2 file
- [`make_lowercase_names()`](https://papadopoulos-lab.github.io/swereg/reference/make_lowercase_names.md)
  : Convert column names to lowercase and optionally clean date columns
- [`parse_swedish_date()`](https://papadopoulos-lab.github.io/swereg/reference/parse_swedish_date.md)
  : Parse Swedish registry dates
- [`first_non_na()`](https://papadopoulos-lab.github.io/swereg/reference/first_non_na.md)
  : Get first non-NA value from vector
- [`last_non_na()`](https://papadopoulos-lab.github.io/swereg/reference/last_non_na.md)
  : Get last non-NA value from vector
- [`min_with_infinite_as_na()`](https://papadopoulos-lab.github.io/swereg/reference/min_with_infinite_as_na.md)
  : Calculate minimum while treating infinite values as NA
- [`max_with_infinite_as_na()`](https://papadopoulos-lab.github.io/swereg/reference/max_with_infinite_as_na.md)
  : Calculate maximum while treating infinite values as NA
- [`as_logical_min_with_infinite_as_na()`](https://papadopoulos-lab.github.io/swereg/reference/as_logical_min_with_infinite_as_na.md)
  : Convert minimum to logical while treating infinite values as NA
- [`as_logical_max_with_infinite_as_na()`](https://papadopoulos-lab.github.io/swereg/reference/as_logical_max_with_infinite_as_na.md)
  : Convert maximum to logical while treating infinite values as NA

## Datasets

Synthetic registry data for development and examples, and the ATC-level
parameters of PRE2DUP

- [`fake_person_ids`](https://papadopoulos-lab.github.io/swereg/reference/fake_data.md)
  [`fake_demographics`](https://papadopoulos-lab.github.io/swereg/reference/fake_data.md)
  [`fake_annual_family`](https://papadopoulos-lab.github.io/swereg/reference/fake_data.md)
  [`fake_diagnoses`](https://papadopoulos-lab.github.io/swereg/reference/fake_data.md)
  [`fake_prescriptions`](https://papadopoulos-lab.github.io/swereg/reference/fake_data.md)
  [`fake_cod`](https://papadopoulos-lab.github.io/swereg/reference/fake_data.md)
  : Fake Swedish Registry Datasets
- [`pre2dup_atc_parameters`](https://papadopoulos-lab.github.io/swereg/reference/pre2dup_atc_parameters.md)
  : ATC-level parameters of PRE2DUP
