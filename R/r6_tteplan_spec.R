# These TTEPlan methods read and change the study specification. They cover
# the ETT grid, one enrollment's spec, the spec workbook, and the reload.

#' @include r6_tteplan.R
#' @description Add one ETT to the plan.
#'
#' TTE (target trial emulation) names the method and the class prefix. An
#' ETT (emulated target trial) names one cell of the grid: one outcome x
#' one follow_up x one enrollment_id, and one row of `$ett`. ETT is always
#' countable. Write "one ETT" or "12 ETTs", never "the ETT approach".
#'
#' ETTs sharing an enrollment_id use the same trial panels
#' (same comparator draw, same age group, same confounders). They differ only
#' in outcome and/or follow-up duration. This avoids redundant
#' re-enrollment for each outcome/follow-up combo.
#'
#' @param enrollment_id Character, enrollment group identifier (e.g., "01").
#' @param outcome_var Character, name of the outcome column.
#' @param outcome_name Character, short human-readable outcome label
#'   (used in forest plot rows and Table S11).
#' @param follow_up Integer, follow-up duration in weeks.
#' @param confounder_vars Character vector of confounder column names.
#' @param subgroup_vars Character vector or NULL, baseline subgroup columns
#'   for effect-modification analyses (default: NULL).
#' @param time_treatment_var Character or NULL, time-varying treatment column.
#' @param eligible_var Character or NULL, eligibility column.
#' @param observed_var The observation encoding, or NULL. Give a list with
#'   exactly one of `column` and `sentinel`. See the observation contract
#'   section of [tteplan_read_spec()].
#' @param intervention_tolerance_weeks Integer, the tolerance in weeks for
#'   the intervention arm (default: 0L).
#' @param comparator_tolerance_weeks Integer, the tolerance in weeks for
#'   the comparator arm (default: 0L).
#' @param argset Named list with age_group, age_min, age_max (and optional
#'   person_id_var, outcome_description).
#' @param feasibility_horizon Logical(1), `FALSE` by default. `TRUE` marks a
#'   feasibility-horizon ETT. s2 builds it as any other ETT, s3 computes only
#'   the minimum-events rule for it, and only the Minimum events sheets show
#'   it. The spec key `feasibility_follow_up_weeks` adds these ETTs. The grid
#'   also adds one at the next whole year of a follow-up that is not a whole
#'   number of years. It adds none where the enrollment already has an ETT of
#'   that length. See [tteplan_read_spec()].
#' @param death_var Character or NULL, the logical column that is `TRUE` in the
#'   week of death (default: NULL). Every ETT of one enrollment MUST have the
#'   same value.
#'   An enrollment without `observed_var` places a death by interval, and not
#'   by week. See [TTEDesign].
TTEPlan$set(
  "public",
  "add_one_ett",
  function(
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
  ) {
    .ett_check_feasibility_horizon(feasibility_horizon)
    outcome_description <- argset$outcome_description %||% NA_character_
    outcome_role <- argset$outcome_role %||% NA_character_
    age_group <- argset$age_group
    age_min <- argset$age_min
    age_max <- argset$age_max
    .ett_check_age(age_group, age_min, age_max)
    person_id_var <- if (!is.null(argset$person_id_var)) {
      argset$person_id_var
    } else {
      "id"
    }
    treatment_var <- "baseline_intervention"

    tv_intervention <- if (is.null(time_treatment_var)) {
      NA_character_
    } else {
      time_treatment_var
    }
    elig <- if (is.null(eligible_var)) NA_character_ else eligible_var
    observed_var <- .tte_observed_var(observed_var, "observed_var")
    .design_check_death_var(death_var)
    death_name <- death_var %||% NA_character_
    intervention_tolerance_weeks <- .tte_tolerance_weeks(
      intervention_tolerance_weeks,
      "intervention_tolerance_weeks"
    )
    comparator_tolerance_weeks <- .tte_tolerance_weeks(
      comparator_tolerance_weeks,
      "comparator_tolerance_weeks"
    )

    # Validate: if this enrollment_id already exists, design params must match
    .ett_check_design(
      self$ett,
      enrollment_id = enrollment_id,
      person_id_var = person_id_var,
      treatment_var = treatment_var,
      tv_intervention = tv_intervention,
      elig = elig,
      confounder_vars = confounder_vars,
      observed_var = observed_var,
      death_name = death_name,
      intervention_tolerance_weeks = intervention_tolerance_weeks,
      comparator_tolerance_weeks = comparator_tolerance_weeks
    )

    ett_num <- if (is.null(self$ett)) 1L else nrow(self$ett) + 1L
    ett_id <- paste0("ETT", sprintf("%05d", ett_num))
    description <- .format_ett_description(
      ett_id = ett_id,
      enrollment_id = enrollment_id,
      outcome_name = outcome_name,
      follow_up = follow_up,
      age_group = age_group
    )
    prefix <- self$project_prefix
    file_raw <- paste0(prefix, "_raw_", enrollment_id, ".qs2")
    file_imp <- paste0(prefix, "_imp_", enrollment_id, ".qs2")
    file_analysis <- paste0(prefix, "_analysis_", ett_id, ".qs2")
    file_analysis_itt <- paste0(prefix, "_analysis_itt_", ett_id, ".qs2")

    new_row <- data.table::data.table(
      enrollment_id = enrollment_id,
      ett_id = ett_id,
      age_group = age_group,
      age_min = age_min,
      age_max = age_max,
      follow_up = follow_up,
      outcome_var = outcome_var,
      outcome_name = outcome_name,
      outcome_description = outcome_description,
      outcome_role = outcome_role,
      description = description,
      file_raw = file_raw,
      file_imp = file_imp,
      file_analysis = file_analysis,
      file_analysis_itt = file_analysis_itt,
      confounder_vars = list(confounder_vars),
      subgroup_vars = list(subgroup_vars),
      person_id_var = person_id_var,
      treatment_var = treatment_var,
      time_treatment_var = tv_intervention,
      eligible_var = elig,
      observed_var = list(observed_var),
      death_var = death_name,
      intervention_tolerance_weeks = intervention_tolerance_weeks,
      comparator_tolerance_weeks = comparator_tolerance_weeks,
      feasibility_horizon = feasibility_horizon
    )

    if (is.null(self$ett)) {
      self$ett <- new_row
    } else {
      self$ett <- data.table::rbindlist(
        list(self$ett, new_row),
        use.names = TRUE,
        fill = TRUE
      )
    }
    return(invisible(self))
  }
)

#' Stop unless `feasibility_horizon` is `TRUE` or `FALSE`
#'
#' @param feasibility_horizon The argument of `$add_one_ett()`.
#' @return `invisible(NULL)`.
#' @noRd
.ett_check_feasibility_horizon <- function(feasibility_horizon) {
  if (
    !is.logical(feasibility_horizon) ||
      length(feasibility_horizon) != 1L ||
      is.na(feasibility_horizon)
  ) {
    stop("feasibility_horizon must be TRUE or FALSE", call. = FALSE)
  }
  return(invisible(NULL))
}


#' Stop unless the age values of the argset are all present
#'
#' @param age_group,age_min,age_max The `argset` values of `$add_one_ett()`.
#' @return `invisible(NULL)`.
#' @noRd
.ett_check_age <- function(age_group, age_min, age_max) {
  if (is.null(age_group) || is.null(age_min) || is.null(age_max)) {
    stop(
      "argset must contain 'age_group', 'age_min', and 'age_max'",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}


#' Stop unless a new ETT has the design of its enrollment
#'
#' Compares the new ETT with the first ETT of the same `enrollment_id`. A grid
#' without that enrollment passes.
#'
#' @param ett The ETT grid of the plan, or `NULL`.
#' @param enrollment_id The enrollment of the new ETT.
#' @param person_id_var,treatment_var,tv_intervention,elig,confounder_vars The
#'   design of the new ETT, as the ETT row stores it.
#' @param observed_var,death_name,intervention_tolerance_weeks,comparator_tolerance_weeks
#'   The design values that a grid MAY hold no column for.
#' @return `invisible(NULL)`.
#' @noRd
.ett_check_design <- function(
  ett,
  enrollment_id,
  person_id_var,
  treatment_var,
  tv_intervention,
  elig,
  confounder_vars,
  observed_var,
  death_name,
  intervention_tolerance_weeks,
  comparator_tolerance_weeks
) {
  if (is.null(ett) || nrow(ett) == 0) {
    return(invisible(NULL))
  }
  rows_match <- ett$enrollment_id == enrollment_id
  existing <- ett[rows_match]
  if (nrow(existing) == 0) {
    return(invisible(NULL))
  }
  first <- existing[1]
  if (first$person_id_var != person_id_var) {
    .ett_stop_mismatch("person_id_var", enrollment_id)
  }
  if (first$treatment_var != treatment_var) {
    .ett_stop_mismatch("treatment_var", enrollment_id)
  }
  if (.ett_optional_differs(first$time_treatment_var, tv_intervention)) {
    .ett_stop_mismatch("time_treatment_var", enrollment_id)
  }
  if (.ett_optional_differs(first$eligible_var, elig)) {
    .ett_stop_mismatch("eligible_var", enrollment_id)
  }
  if (!identical(first$confounder_vars[[1]], confounder_vars)) {
    .ett_stop_mismatch("confounder_vars", enrollment_id)
  }
  if (
    .ett_column_differs(
      existing,
      "observed_var",
      first$observed_var[[1]],
      observed_var
    )
  ) {
    .ett_stop_mismatch("observed_var", enrollment_id)
  }
  # A grid without the column knows no death, so it reads as NA.
  if (.ett_optional_differs(.ett_death_name(first), death_name)) {
    .ett_stop_mismatch("death_var", enrollment_id)
  }
  .ett_check_tolerances(
    existing,
    enrollment_id,
    intervention_tolerance_weeks,
    comparator_tolerance_weeks
  )
  return(invisible(NULL))
}


#' Stop unless a new ETT has the two tolerances of its enrollment
#'
#' @param existing The ETTs of the enrollment, at least one.
#' @param enrollment_id The enrollment of the new ETT.
#' @param intervention_tolerance_weeks,comparator_tolerance_weeks The
#'   tolerances of the new ETT.
#' @return `invisible(NULL)`.
#' @noRd
.ett_check_tolerances <- function(
  existing,
  enrollment_id,
  intervention_tolerance_weeks,
  comparator_tolerance_weeks
) {
  first <- existing[1]
  if (
    .ett_column_differs(
      existing,
      "intervention_tolerance_weeks",
      first$intervention_tolerance_weeks,
      intervention_tolerance_weeks
    )
  ) {
    .ett_stop_mismatch("intervention_tolerance_weeks", enrollment_id)
  }
  if (
    .ett_column_differs(
      existing,
      "comparator_tolerance_weeks",
      first$comparator_tolerance_weeks,
      comparator_tolerance_weeks
    )
  ) {
    .ett_stop_mismatch("comparator_tolerance_weeks", enrollment_id)
  }
  return(invisible(NULL))
}


#' Report whether an optional column name differs
#'
#' @param first The value the enrollment holds, or `NA`.
#' @param new The value of the new ETT, or `NA`.
#' @return `TRUE` when one is `NA` and the other is not, or when they differ.
#' @noRd
.ett_optional_differs <- function(first, new) {
  return(
    !identical(is.na(first), is.na(new)) ||
      (!is.na(first) && first != new)
  )
}


#' The death column that one ETT names
#'
#' @param ett_row One row of `$ett`.
#' @return The name, or `NA` when the row names none or the grid lacks the
#'   column.
#' @noRd
.ett_death_name <- function(ett_row) {
  if (!"death_var" %in% names(ett_row)) {
    return(NA_character_)
  }
  return(as.character(ett_row[["death_var"]])[1L])
}


#' Report whether a value differs in a column that a grid MAY lack
#'
#' @param existing The ETTs of the enrollment.
#' @param field The name of the column.
#' @param stored The value the enrollment holds. It is evaluated only when the
#'   column exists.
#' @param new The value of the new ETT.
#' @return `TRUE` when the column exists and the values differ.
#' @noRd
.ett_column_differs <- function(existing, field, stored, new) {
  return(field %in% names(existing) && !identical(stored, new))
}


#' Stop on a design value that differs within an enrollment
#'
#' @param field The name of the design value.
#' @param enrollment_id The enrollment.
#' @return Nothing. It always stops.
#' @noRd
.ett_stop_mismatch <- function(field, enrollment_id) {
  stop(
    field,
    " mismatch within enrollment_id ",
    enrollment_id,
    call. = FALSE
  )
}


#' @description Extract enrollment spec for the i-th enrollment_id group.
#'
#' @param i Integer index (1-based).
#' @return A list with:
#'   \describe{
#'     \item{design}{A [TTEDesign] object with column mappings. It carries
#'       the observation encoding and both arm tolerances that the spec
#'       declared for this enrollment, and the death column of the spec.}
#'     \item{enrollment_id}{Character, the enrollment group ID}
#'     \item{age_range}{Numeric vector of length 2: c(min, max)}
#'     \item{n_threads}{Integer, number of data.table threads to use}
#'     \item{treatment_impl}{List with variable, intervention_value, comparator_value
#'       (present when plan was built from a spec)}
#'     \item{comparator_to_intervention_ratio}{Numeric. The draw takes
#'       this many times a trial's count of intervention individuals,
#'       capped at the comparators that trial holds. Present when the
#'       plan was built from a spec.}
#'     \item{seed}{Integer. It makes the comparator draw reproducible.
#'       Present when the plan was built from a spec.}
#'     \item{reported_follow_up_time}{Integer, the longest follow-up of the
#'       reported ETTs of the enrollment, in weeks. Present only when the
#'       enrollment holds a horizon-only ETT: the feasibility horizon, or the
#'       whole year that decides a part-year horizon. `design$follow_up_time`
#'       then covers the horizon-only ETTs too.}
#'   }
TTEPlan$set("public", "enrollment_spec", function(i = 1L) {
  enrollment_ids <- unique(self$ett$enrollment_id)
  eid <- enrollment_ids[i]
  rows <- self$ett[self$ett$enrollment_id == eid]
  first <- rows[1]

  x_person_id <- first$person_id_var
  x_time_treatment <- first$time_treatment_var
  if (is.na(x_time_treatment)) {
    x_time_treatment <- NULL
  }
  x_eligible <- first$eligible_var
  if (is.na(x_eligible)) {
    x_eligible <- NULL
  }
  # A plan saved before the observation contract has no such column, so
  # read it defensively. A missing column means "not declared", which is
  # what a pre-landmark plan meant.
  x_observed <- if ("observed_var" %in% names(self$ett)) {
    first$observed_var[[1]]
  } else {
    NULL
  }
  x_death <- .ett_death_name(first)
  if (is.na(x_death)) {
    x_death <- NULL
  }
  x_tol_intervention <- if (
    "intervention_tolerance_weeks" %in% names(self$ett)
  ) {
    first$intervention_tolerance_weeks
  } else {
    0L
  }
  x_tol_comparator <- if ("comparator_tolerance_weeks" %in% names(self$ett)) {
    first$comparator_tolerance_weeks
  } else {
    0L
  }

  result <- list(
    design = TTEDesign$new(
      person_id_var = x_person_id,
      treatment_var = first$treatment_var,
      time_treatment_var = x_time_treatment,
      eligible_var = x_eligible,
      observed_var = x_observed,
      death_var = x_death,
      intervention_tolerance_weeks = x_tol_intervention,
      comparator_tolerance_weeks = x_tol_comparator,
      outcome_vars = rows$outcome_var,
      confounder_vars = first$confounder_vars[[1]],
      subgroup_vars = if ("subgroup_vars" %in% names(self$ett)) {
        first$subgroup_vars[[1]]
      } else {
        NULL
      },
      follow_up_time = as.integer(max(rows$follow_up)),
      admin_censor_isoyearweek = self$global_max_isoyearweek,
      period_width = self$period_width
    ),
    enrollment_id = eid,
    age_range = c(first$age_min, first$age_max),
    n_threads = .safe_n_cores()
  )

  # Pass through spec-derived fields if present in ETT
  if ("treatment_impl" %in% names(self$ett)) {
    result$treatment_impl <- first$treatment_impl[[1]]
  }
  if ("comparator_to_intervention_ratio" %in% names(self$ett)) {
    result$comparator_to_intervention_ratio <- first$comparator_to_intervention_ratio
  }
  if ("seed" %in% names(self$ett)) {
    result$seed <- first$seed
  }
  # With a horizon-only ETT, `follow_up_time` covers it, so s1 enrolls
  # past the longest reported follow-up. s1e truncates the weights and counts
  # the fill over the rows the reported ETTs reach, so it needs that length.
  horizon_only <- "feasibility_horizon" %in%
    names(rows) &&
    any(rows$feasibility_horizon %in% TRUE)
  if (horizon_only) {
    reported <- rows$follow_up[!(rows$feasibility_horizon %in% TRUE)]
    result$reported_follow_up_time <- as.integer(max(reported))
  }

  return(result)
})

#' @description Export the study specification to a standalone Excel file.
#'
#' Writes the preregistration sheets of the plan. The Study Specification
#' sheet summarises the spec (design, follow-up, criteria, confounders, the
#' minimum-events rule, outcomes, enrollments) with ICD-10/ATC code
#' annotations from the code registry. The
#' Target trial protocol sheet documents one ETT. The Rare conditions sheet
#' is written only when the plan holds a current sparse decision: the rule in
#' `$spec` still hashes to `$sparse_rule_hash`, and s1 completed for it.
#' Without one, the Study Specification sheet reads the rule as not decided
#' yet.
#' The workbook is available from s0.
#' For the same plan state, Study Specification matches the sheet in `feasibility.xlsx`.
#' For the same `protocol_ett_id`, Target trial protocol matches the protocol on the Specification sheet in `tables.xlsx`.
#' The first describes censoring for all reported ETTs. The second describes censoring for the selected ETT.
#' See `$get_protocol_table()` for the source of these settings.
#' The export reports rare conditions by comparison.
#'
#' @param path Optional output path override. If `NULL` (default), writes
#'   to `self$spec_xlsx` (that is, `spec_<version>.xlsx` inside
#'   `self$dir_results`, where `<version>` is `self$spec_version`).
#' @param protocol_ett_id Optional ETT id that the Target trial protocol
#'   sheet documents. `NULL` (default) takes the first ETT of the grid. An id
#'   the plan does not hold warns and falls back to the first ETT.
#' @return `invisible(self)`
TTEPlan$set(
  "public",
  "excel_spec_summary",
  function(path = NULL, protocol_ett_id = NULL) {
    return(.plan_excel_spec_summary(self, path, protocol_ett_id))
  }
)

#' @description Refresh cosmetic spec fields (enrollment names, treatment
#' arm labels, outcome names, ETT descriptions) on a cached plan without
#' re-running the upstream pipeline.
#'
#' The reload checks the study text and reporting choices against the saved
#' design before updating them. Outcome labels follow the combined variable.
#'
#' It also copies `min_expected_events_per_arm_per_year`, the threshold of the
#' minimum-events rule. A changed threshold needs no rerun of s1 or s2. The
#' writers stop until `$s3_analyze()` reruns.
#'
#' It also copies `study$primary_result`. If the plan holds results, a change
#' of the primary result warns and gives the old and the new value.
#'
#' Structural fields (confounders, exclusion criteria, follow-up windows,
#' comparator-draw parameters, the design of an enrollment, the minimum
#' duration of an arm, etc.) are *not* applied - they would invalidate
#' the cached results. The differences are surfaced via a loud warning
#' and recorded in `self$spec_reload_skipped_diffs`. The two design keys,
#' `period_width` and `admin_censoring_isoyearweek`, are structural fields.
#' [tteplan_load()] refuses a plan built before swereg 27.3.10, whose stored
#' spec lacks them.
#'
#' The reload stops when an enrollment has another `design` than in the plan.
#' Build a new plan then. s1 would otherwise run the design of the old spec.
#'
#' @param spec_path Optional path to a `.yaml` study spec file. If `NULL`
#'   (default), uses `self$spec_path` (resolved from `dir_spec_cp` +
#'   `filename_spec(spec_version)`).
#' @param quiet Logical, suppress the success message (default FALSE).
#' @return `invisible(self)`.
TTEPlan$set("public", "reload_spec", function(spec_path = NULL, quiet = FALSE) {
  if (is.null(self$spec)) {
    stop("This plan has no existing spec to reload against.", call. = FALSE)
  }
  if (is.null(spec_path)) {
    spec_path <- self$spec_path
  }
  old_spec <- self$spec
  new_spec <- tteplan_read_spec(spec_path)
  .ds_assert_same_design(old_spec, new_spec)
  diffs <- .diff_specs(old_spec, new_spec)
  if (length(diffs$structural) > 0L) {
    warning(
      "Spec has structural changes that were NOT applied (cached results ",
      "are still bound to the old definitions):\n  ",
      paste(diffs$structural, collapse = "\n  "),
      call. = FALSE
    )
    self$spec_reload_skipped_diffs <- diffs$structural
  } else {
    self$spec_reload_skipped_diffs <- NULL
  }
  .apply_cosmetic_spec_updates(self, new_spec)
  self$spec_reloaded_at <- Sys.time()
  n_cosm <- length(diffs$cosmetic)
  # The order of the keys has no meaning.
  by_name <- function(x) return(x[sort(as.character(names(x)))])
  old_primary <- old_spec$study$primary_result
  new_primary <- new_spec$study$primary_result
  if (
    length(.plan_analysed_ett_ids(self)) > 0L &&
      !identical(by_name(old_primary), by_name(new_primary))
  ) {
    n_cosm <- n_cosm - 1L
    warning(
      "study$primary_result changed after the results were computed:\n  old: ",
      .ds_show_fields(old_primary),
      "\n  new: ",
      .ds_show_fields(new_primary),
      call. = FALSE
    )
  }
  if (!quiet) {
    message(
      "Spec reloaded: ",
      n_cosm,
      " cosmetic field(s) updated. Call $export_tables() to regenerate ",
      "the workbook with the new labels."
    )
  }
  return(invisible(self))
})
