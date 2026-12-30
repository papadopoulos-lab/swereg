# =============================================================================
# TTEPlan R6 class
# =============================================================================
# This file holds the class definition, its fields, the lifecycle methods and
# the path active bindings. Seven sibling files carry the rest of the class
# through $set():
#
#   r6_tteplan_print.R      print() and print_spec_summary()
#   r6_tteplan_checklist.R  print_target_checklist()
#   r6_tteplan_spec.R       the spec and ETT-grid methods
#   r6_tteplan_pipeline.R   s1, s2 and s3
#   r6_tteplan_results.R    the stored-result accessors
#   r6_tteplan_export.R     export_tables() and export(). The two exhibit
#                           producers are in tteplan_export_figure.R.
#   r6_tteplan_documents.R  write_documents(). The text of each document is
#                           in the tteplan_documents*.R files.
#
# The standalone helpers and the spec functions moved to the tteplan_*.R files.
# =============================================================================

.TTE_PLAN_SCHEMA_VERSION <- 8L

# On-disk filename constants. The directory is the scope; the filename is
# the role. See "stub-free filenames" in the refactor plan.
FILENAME_TTEPLAN <- "tteplan.qs2"
filename_spec_xlsx <- function(version) sprintf("spec_%s.xlsx", version)
FILENAME_TABLES_XLSX <- "tables.xlsx"

filename_spec <- function(version) sprintf("spec_%s.yaml", version)

#' TTEPlan class for trial generation planning
#'
#' Bundles the ETT grid, skeleton file paths, and design column names into a
#' single object using a builder pattern. Create an empty plan with
#' `TTEPlan$new()`, then add ETTs one at a time with `$add_one_ett()`.
#' Supports `plan[[i]]` to extract the i-th enrollment spec for
#' interactive testing.
#'
#' Design parameters (confounder_vars, person_id_var, treatment_var, etc.) are
#' stored per-ETT in the `ett` data.table, allowing different ETTs to use
#' different confounders or design columns. Within an enrollment_id (same
#' follow_up + age_group), design params must match.
#'
#' @param project_prefix Character, string used for file naming.
#' @param ett NULL or a data.table with per-ETT columns including design params.
#' @param skeleton_files Character vector of skeleton file paths.
#' @param global_max_isoyearweek Administrative censoring boundary (isoyearweek string).
#'
#' @section Computed properties:
#' \describe{
#'   \item{max_follow_up}{(read-only) The maximum `follow_up` across all ETTs.
#'     Used by `$enrollment_spec()` to set `design$follow_up_time` so that
#'     enrollment covers the longest follow-up per enrollment group.
#'     Returns `NA` when no ETTs have been added.}
#' }
#'
#' @inheritSection TTEDesign The interval convention
#'
#' @section Methods:
#' \describe{
#'   \item{`$add_one_ett(...)`}{Add one ETT row to the plan. Returns `invisible(self)`.}
#'   \item{`$save(dir)`}{Save the plan to disk as `.qs2`. Returns `invisible(path)`.}
#'   \item{`$enrollment_spec(i)`}{Extract the i-th enrollment spec as a list with design, age_range, etc.}
#'   \item{`$s1_generate_enrollments_and_ipw(...)`}{Run Loop 1: skeleton files to trial panels + IPW.}
#'   \item{`$s2_generate_analysis_files_and_ipcw_pp(...)`}{Run Loop 2: per-ETT IPCW-PP + analysis file generation.}
#'   \item{`$write_documents(stage)`}{Write the study documents of one stage, such as the OSF preregistration form, from the stored plan. Returns the paths.}
#' }
#'
#' @examples
#' \dontrun{
#' plan <- TTEPlan$new(
#'   project_prefix = "myproject",
#'   skeleton_files = skeleton_files,
#'   global_max_isoyearweek = "2023-52"
#' )
#' plan$add_one_ett(
#'   outcome_var = "death",
#'   outcome_name = "Death",
#'   follow_up = 52,
#'   confounder_vars = c("age", "education"),
#'   time_treatment_var = "rd_intervention",
#'   eligible_var = "eligible",
#'   argset = list(age_group = "50_60", age_min = 50, age_max = 60)
#' )
#'
#' # Extract first enrollment spec for interactive testing
#' enrollment_spec <- plan[[1]]
#' enrollment_spec$design
#' enrollment_spec$age_range
#' }
#'
#' @family tte_classes
#' @seealso [qs2_read()] to load from disk
#' @export
TTEPlan <- R6::R6Class(
  "TTEPlan",
  lock_objects = FALSE,
  public = list(
    #' @field project_prefix Character, string used for file naming.
    project_prefix = NULL,
    #' @field ett NULL or a data.table with per-ETT columns. The column
    #'   `s1_run_id` holds the id of the s1 run whose files s2 last wrote
    #'   the analysis files from. It is absent before the first s2, and `NA`
    #'   while s2 writes or after an s2 that failed. A later s1 run does not
    #'   change it. s3 refuses an ETT whose value differs from the current
    #'   `s1_run_id` of the plan. The column `s2_run_id` holds the id of the
    #'   s2 run that wrote the analysis files. It follows the same rules as
    #'   `s1_run_id`, and it changes on every s2 run. s3 copies it into each
    #'   result it stores. The logical column `feasibility_horizon` is `TRUE`
    #'   on each horizon-only ETT, and `FALSE` on every other ETT. The spec
    #'   key `feasibility_follow_up_weeks` adds a horizon-only ETT. The grid
    #'   also adds one at the next whole year of a follow-up that is not a
    #'   whole number of years. It adds none where the enrollment already has
    #'   an ETT of that length.
    #'   [tteplan_load()] gives a plan saved without the column the value
    #'   `FALSE` on every ETT.
    ett = NULL,
    #' @field skeleton_files Character vector of skeleton file paths.
    skeleton_files = NULL,
    #' @field global_max_isoyearweek Admin censoring boundary.
    #'   [tteplan_from_spec_and_registrystudy()] sets it from the spec key
    #'   `admin_censoring_isoyearweek`.
    global_max_isoyearweek = NULL,
    #' @field spec Parsed study spec (from [tteplan_read_spec()]), or NULL.
    spec = NULL,
    #' @field expected_skeleton_file_count Expected number of skeleton files, or NULL.
    expected_skeleton_file_count = NULL,
    #' @field code_registry data.table from [RegistryStudy]`$summary_table()`, or NULL.
    code_registry = NULL,

    #' @field document_sources The register and variable descriptions from
    #'   [tteplan_from_spec_and_registrystudy()], or `NULL` for computation alone.
    document_sources = NULL,
    #' @field expected_n_ids The number of distinct persons across all
    #'   batches, or NULL. On a matched-set study these are the persons of
    #'   the roster, not the skeleton IDs.
    expected_n_ids = NULL,
    #' @field created_at POSIXct. When this plan was created.
    created_at = NULL,
    #' @field registry_study_created_at POSIXct or NULL. When the source RegistryStudy was created.
    registry_study_created_at = NULL,
    #' @field skeleton_created_at POSIXct or NULL. When skeleton files were created (from first file's attribute).
    skeleton_created_at = NULL,
    #' @field period_width Integer, the width in weeks of the enrollment period
    #'   (default: 4L). The same width sets each follow-up interval.
    #'   [tteplan_from_spec_and_registrystudy()] sets it from the spec key
    #'   `period_width`.
    period_width = 4L,
    #' @field enrollment_counts Named list of per-enrollment TARGET Item 8 data.
    #'   Each element is a list with:
    #'   \describe{
    #'     \item{attrition}{Long-format data.table (enrollment_period_id,
    #'       criterion, n_persons, n_person_trials, n_intervention,
    #'       n_comparator) showing cumulative attrition at each eligibility
    #'       step. Includes a \code{"before_exclusions"} row with
    #'       pre-filtering counts.}
    #'     \item{matching}{data.table (enrollment_period_id,
    #'       n_intervention_total, n_comparator_total, n_intervention_enrolled,
    #'       n_comparator_enrolled).}
    #'   }
    enrollment_counts = NULL,
    #' @field output_dir Character. Directory where enrollment/analysis files are stored.
    output_dir = NULL,
    #' @field results_enrollment Named list of per-enrollment analysis results (keyed by enrollment_id).
    results_enrollment = NULL,
    #' @field results_ett Named list of per-ETT analysis results (keyed by ett_id).
    results_ett = NULL,
    #' @field spec_reloaded_at POSIXct or NULL. When `$reload_spec()` was last
    #'   called to refresh cosmetic labels.
    spec_reloaded_at = NULL,
    #' @field spec_reload_skipped_diffs Character vector of structural spec
    #'   differences that `$reload_spec()` chose not to apply, or NULL.
    spec_reload_skipped_diffs = NULL,
    #' @field sparse_decision The frozen decision of the spec's
    #'   `rare_condition_rule`, or NULL when the spec has none or s1 has not
    #'   run. s1b writes it. Read it through `$get_sparse_decision()`. It is a
    #'   data.table with one row per candidate, in the order of
    #'   `rare_condition_rule$candidates`:
    #'   \describe{
    #'     \item{variable, label}{The computed confounder and its name.}
    #'     \item{`n_<enrollment>_intervention`, `n_<enrollment>_comparator`}{The
    #'       count of persons who hold the condition at baseline, per driving
    #'       enrollment and arm. A person holds it when one of her eligible
    #'       person-trials in that arm holds it at the recruiting week. `r .doc_paragraph("both_arms")`}
    #'     \item{smallest, smallest_enrollment, smallest_arm}{The smallest of
    #'       those counts, and the enrollment and arm that hold it.}
    #'     \item{threshold, decided_by}{`min_n`, and the driving enrollments.}
    #'     \item{decision}{`"excluded"` when `smallest` is below `threshold`,
    #'       and `"adjusted"` otherwise.}
    #'     \item{decided_at}{When s1b ran.}
    #'   }
    #'   The decision is made from baseline counts in the eligible
    #'   population, before the comparator draw and without follow-up
    #'   outcomes.
    sparse_decision = NULL,
    #' @field sparse_counts The s1b counts of every enrollment, or NULL: one
    #'   row per enrollment, candidate and arm, with `n_persons`, the persons
    #'   who hold the condition at baseline among the eligible person-trials
    #'   of that arm. The decision reads the driving enrollments only. The
    #'   Rare conditions by comparison sheet of `feasibility.xlsx` shows every
    #'   enrollment.
    sparse_counts = NULL,
    #' @field sparse_rule_hash The hash of the `rare_condition_rule` that made
    #'   `sparse_decision`, or NULL. s1c, s2 and s3 stop when the hash of the
    #'   rule in `spec` differs from it. `$export()`, `$export_tables()` and
    #'   `$print_target_checklist()` stop on that difference too, when the
    #'   plan holds a decision or a stored result. `$excel_spec_summary()` and
    #'   `$print_spec_summary()` then show the rule as not decided yet.
    sparse_rule_hash = NULL,
    #' @field s1_run_id The id of the last s1 run when that run completed,
    #'   and NULL otherwise.
    #'   The id is a digest of `sparse_decision` and `sparse_rule_hash`, then
    #'   a token unique to the run. s1 sets it to NULL after its input checks,
    #'   and drops `results_enrollment` and `results_ett` at the same point.
    #'   s1 sets the id after s1e writes every output. s2 and s3 stop unless
    #'   the id matches the current decision. s2 copies the id into the
    #'   `s1_run_id` column of `ett`, and s3 into each result it stores.
    #'   `$export()`, `$export_tables()` and `$print_target_checklist()` stop
    #'   when a stored result carries another id.
    s1_run_id = NULL,
    #' @field feasibility The result of `$s3_feasibility()`, or NULL when it
    #'   has not run. It holds the decision of the minimum-events rule for
    #'   each ETT and estimand, with the weighted person-years of each arm and
    #'   window. It holds no event count, rate or expected events.
    #'   `$s3_analyze()` does not read it. `$s1_generate_enrollments_and_ipw()`
    #'   and `$s2_generate_analysis_files_and_ipcw_pp()` set it to NULL.
    feasibility = NULL,
    #' @field skeleton_summary The skeleton summary that s1 froze when it
    #'   started, or NULL. A list of `columns` (the per-column person counts
    #'   of `RegistryStudy$summary`), `built_at` and `swereg_version`. The
    #'   Coverage (whole dataset) sheet of `feasibility.xlsx` reads it, so the
    #'   counts describe the skeleton the ETTs were built from even after a
    #'   reclean.
    skeleton_summary = NULL,

    # --- Directory candidates and embedded study ---

    #' @field spec_version Character. Spec version tag (e.g. `"v003"`) that
    #'   selects the YAML filename and the results sub-directory.
    spec_version = NULL,

    #' @field dir_tteplan_cp [CandidatePath] for the directory where
    #'   `tteplan.qs2` and its companion enrollment/analysis files live.
    dir_tteplan_cp = NULL,

    #' @field dir_spec_cp [CandidatePath] for the directory containing the
    #'   spec YAML (`spec_vXXX.yaml`).
    dir_spec_cp = NULL,

    #' @field dir_results_cp [CandidatePath] for the results base directory.
    #'   `dir_results` (active binding) appends `spec_version` to this.
    dir_results_cp = NULL,

    #' @field registrystudy Embedded [RegistryStudy] R6 object. Owns the
    #'   rawbatch and skeleton directory candidates; accessed via
    #'   `plan$data_skeleton` and `plan$data_rawbatch`.
    registrystudy = NULL,

    #' @field n_skeleton_files_limit Optional integer. When non-NULL,
    #'   `tteplan_load()` caps `self$skeleton_files` to this many entries
    #'   after refreshing them from `self$registrystudy`. Used for dev
    #'   configs that only want a subset of skeletons.
    n_skeleton_files_limit = NULL,

    #' @description Create a new TTEPlan object.
    initialize = function(
      project_prefix,
      skeleton_files,
      global_max_isoyearweek,
      ett = NULL
    ) {
      .tte_plan_check_new(project_prefix, skeleton_files, ett)

      self$project_prefix <- project_prefix
      self$skeleton_files <- skeleton_files
      self$global_max_isoyearweek <- global_max_isoyearweek
      self$ett <- ett
      self$created_at <- Sys.time()

      return(private$.schema_version <- .TTE_PLAN_SCHEMA_VERSION)
    },

    #' @description Check if this object's schema version matches the current
    #' class version. Errors if the object was saved with an older schema.
    #' @return `invisible(TRUE)` if versions match. Errors otherwise with an
    #'   actionable migration message.
    check_version = function() {
      current <- .TTE_PLAN_SCHEMA_VERSION
      saved <- private$.schema_version %||% 0L
      if (saved < current) {
        stop(
          class(self)[1],
          " on disk has schema version ",
          saved,
          " but this swereg requires version ",
          current,
          ".\n",
          "Regenerate by re-running the project's s0_init.R (or the old ",
          "1_generate.R equivalent) against the new tteplan_from_spec_and_registrystudy() ",
          "signature, and update any on-disk filenames via dev/rename_r6_files.sh.",
          call. = FALSE
        )
      }
      return(invisible(TRUE))
    },

    #' @description Read the frozen decision of the spec's
    #'   `rare_condition_rule`.
    #' @return A copy of the `sparse_decision` field, or NULL when the spec has
    #'   no `rare_condition_rule` or s1 has not run. `label` names the condition
    #'   that the counts refer to: "Prior stroke" for a confounder named
    #'   "No prior stroke".
    get_sparse_decision = function() {
      if (is.null(self$sparse_decision)) {
        return(NULL)
      }
      d <- data.table::copy(self$sparse_decision)
      label <- .tte_sparse_label(self, d$variable, d$label)
      data.table::set(d, j = "label", value = label)
      return(d)
    },

    #' @description Save the plan to disk as `tteplan.qs2`.
    #'
    #' Writes to `self$tteplan` by default -- that is, `tteplan.qs2` inside
    #' the directory resolved from `self$dir_tteplan_cp`. Supply `dir` to
    #' override the destination (deprecated; used only by in-flight scripts
    #' that don't yet have a `dir_tteplan_cp`).
    #'
    #' Captures the destination path FIRST, then invalidates every
    #' [CandidatePath] on the plan (and on its embedded [RegistryStudy]) so
    #' the on-disk file never carries the saving host's resolved paths.
    #' Reload with [tteplan_load()].
    #'
    #' @param dir Optional destination directory override. If `NULL` (default),
    #'   writes to `self$tteplan`.
    #' @return Invisibly returns the file path.
    save = function(dir = NULL) {
      if (is.null(dir)) {
        # Standard path: use the active binding (resolves dir_tteplan_cp).
        dest <- self$tteplan
      } else {
        # Deprecated override: legacy filename used project_prefix; new files
        # always use FILENAME_TTEPLAN regardless.
        dest <- file.path(dir, FILENAME_TTEPLAN)
      }
      invalidate_candidate_paths(self)
      qs2_write_atomic(self, dest, nthreads = .safe_n_cores())
      return(invisible(dest))
    }
  ),
  active = list(
    #' @field max_follow_up (read-only) Maximum follow_up across all ETTs.
    max_follow_up = function() {
      if (is.null(self$ett) || nrow(self$ett) == 0) {
        return(NA_integer_)
      }
      return(as.integer(max(self$ett$follow_up)))
    },

    #' @field dir_tteplan (read-only) Directory where `tteplan.qs2` is saved,
    #'   resolved from `self$dir_tteplan_cp` on the current host.
    dir_tteplan = function() {
      if (is.null(self$dir_tteplan_cp)) {
        stop(
          "TTEPlan has no dir_tteplan_cp -- was it created with the new tteplan_from_spec_and_registrystudy() signature?",
          call. = FALSE
        )
      }
      return(self$dir_tteplan_cp$resolve())
    },

    #' @field dir_spec (read-only) Directory containing the spec YAML,
    #'   resolved from `self$dir_spec_cp`.
    dir_spec = function() {
      if (is.null(self$dir_spec_cp)) {
        stop("TTEPlan has no dir_spec_cp", call. = FALSE)
      }
      return(self$dir_spec_cp$resolve())
    },

    #' @field dir_results_base (read-only) Results base directory, resolved
    #'   from `self$dir_results_cp`. `dir_results` appends `spec_version`.
    dir_results_base = function() {
      if (is.null(self$dir_results_cp)) {
        stop("TTEPlan has no dir_results_cp", call. = FALSE)
      }
      return(self$dir_results_cp$resolve())
    },

    #' @field dir_results (read-only) Results directory with version suffix:
    #'   `file.path(self$dir_results_base, self$spec_version)`.
    dir_results = function() {
      return(file.path(self$dir_results_base, self$spec_version))
    },

    #' @field tteplan (read-only) Full path to `tteplan.qs2`.
    tteplan = function() {
      return(file.path(self$dir_tteplan, FILENAME_TTEPLAN))
    },

    #' @field spec_path (read-only) Full path to the spec YAML
    #'   (`spec_vXXX.yaml`) selected by `self$spec_version`.
    spec_path = function() {
      return(file.path(self$dir_spec, filename_spec(self$spec_version)))
    },

    #' @field spec_xlsx (read-only) Full path to `spec_<version>.xlsx`
    #'   inside `self$dir_results`, where `<version>` is `self$spec_version`.
    spec_xlsx = function() {
      return(file.path(self$dir_results, filename_spec_xlsx(self$spec_version)))
    },

    #' @field tables_xlsx (read-only) Full path to `tables.xlsx` inside
    #'   `self$dir_results`.
    tables_xlsx = function() {
      return(file.path(self$dir_results, FILENAME_TABLES_XLSX))
    },

    #' @field data_skeleton (read-only) Delegates to
    #'   `self$registrystudy$data_skeleton_dir`.
    data_skeleton = function() {
      if (is.null(self$registrystudy)) {
        stop("TTEPlan has no embedded registrystudy", call. = FALSE)
      }
      return(self$registrystudy$data_skeleton_dir)
    },

    #' @field data_rawbatch (read-only) Delegates to
    #'   `self$registrystudy$data_rawbatch_dir`.
    data_rawbatch = function() {
      if (is.null(self$registrystudy)) {
        stop("TTEPlan has no embedded registrystudy", call. = FALSE)
      }
      return(self$registrystudy$data_rawbatch_dir)
    }
  ),

  private = list(
    .schema_version = NULL
  )
)


#' Check the arguments of `TTEPlan$new()`
#'
#' Stops when `project_prefix` is not of length 1, when `skeleton_files` is
#' empty, or when `ett` is not `NULL` and not a data.table. A non-empty `ett`
#' MUST hold the eight columns that the plan reads.
#'
#' @param project_prefix,skeleton_files,ett The arguments of `$new()`.
#' @return `NULL`, invisibly.
#' @noRd
.tte_plan_check_new <- function(project_prefix, skeleton_files, ett) {
  if (length(project_prefix) != 1) {
    stop("project_prefix must be length 1", call. = FALSE)
  }
  if (length(skeleton_files) == 0) {
    stop("skeleton_files cannot be empty", call. = FALSE)
  }
  if (!is.null(ett)) {
    if (!data.table::is.data.table(ett)) {
      stop("ett must be a data.table or NULL", call. = FALSE)
    }
    if (nrow(ett) > 0) {
      required_cols <- c(
        "enrollment_id",
        "outcome_var",
        "follow_up",
        "age_min",
        "age_max",
        "confounder_vars",
        "person_id_var",
        "treatment_var"
      )
      missing <- setdiff(required_cols, names(ett))
      if (length(missing) > 0) {
        stop(
          paste(
            "ett missing required columns:",
            paste(missing, collapse = ", ")
          ),
          call. = FALSE
        )
      }
    }
  }
  return(invisible(NULL))
}


#' The ETTs a plan reports
#'
#' A horizon-only ETT holds `feasibility_horizon = TRUE` in `plan$ett`. The
#' spec key `feasibility_follow_up_weeks` adds one. A follow-up that is not a
#' whole number of years adds one at its next whole year. s3 computes only
#' the minimum-events rule for it. Every reporting consumer of
#' `plan$ett` reads the rows this function returns. The Minimum events sheets
#' and `$s3_feasibility()` read `plan$ett` itself, so they show the
#' feasibility horizon.
#'
#' @param plan A `TTEPlan`, or a list with the element `ett`.
#' @return `plan$ett` without its feasibility-horizon ETTs. It is `plan$ett`
#'   itself when `plan$ett` is `NULL`, has no `feasibility_horizon` column, or
#'   holds no feasibility-horizon ETT. A plan without the column reports
#'   every ETT.
#' @noRd
.plan_ett_reported <- function(plan) {
  ett <- plan$ett
  if (is.null(ett) || !"feasibility_horizon" %in% names(ett)) {
    return(ett)
  }
  keep <- !(ett[["feasibility_horizon"]] %in% TRUE)
  if (all(keep)) {
    return(ett)
  }
  return(ett[keep])
}


#' The ids of the feasibility-horizon ETTs of a plan
#'
#' The ETT ids of `plan$ett` that `.plan_ett_reported()` drops. A consumer
#' that iterates over stored results by ETT id removes these ids.
#'
#' @param plan A `TTEPlan`, or a list with the element `ett`.
#' @return A character vector, empty when the plan holds no
#'   feasibility-horizon ETT.
#' @noRd
.plan_ett_feasibility_ids <- function(plan) {
  ett <- plan$ett
  if (is.null(ett) || !"ett_id" %in% names(ett)) {
    return(character(0))
  }
  return(setdiff(
    as.character(ett$ett_id),
    as.character(.plan_ett_reported(plan)$ett_id)
  ))
}


#' Whether one ETT of a grid gets the horizon records and nothing else
#'
#' `$s3_analyze()` calls it for each ETT it runs. A feasibility-horizon ETT
#' gets one horizon item per estimand and no estimate. The test file
#' test-s3-feasibility.R requires that the body of `$s3_analyze()` never
#' names the feasibility step, so the column is read here.
#'
#' @param ett The ETT grid, or a subset of its rows.
#' @param i Integer(1), the row of `ett`.
#' @return `TRUE` when the row holds `feasibility_horizon = TRUE`, and
#'   `FALSE` otherwise, also when `ett` has no such column.
#' @noRd
.tte_ett_horizon_only <- function(ett, i) {
  return(
    "feasibility_horizon" %in%
      names(ett) &&
      isTRUE(ett[["feasibility_horizon"]][i])
  )
}
