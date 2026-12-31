# =============================================================================
# Spec functions (called by TTEPlan methods and Loop 1 workers)
# =============================================================================

# =============================================================================
# tteplan_read_spec
# =============================================================================

#' Read and validate a YAML study specification
#'
#' Parses a YAML study specification file, converts human-readable windows
#' (e.g., "lifetime_before_baseline", "3 years") to weeks, and validates that all required
#' fields are present.
#'
#' @param spec_path Path to the YAML specification file.
#' @return A nested list representing the parsed specification, with
#'   `window_weeks` fields added to exclusion criteria and confounders.
#'
#' @details
#' Study documents use the background, research question, primary result,
#' reporting choices and registration answers under `study`. The reader
#' checks supplied choices against the design. See the study example in
#' `vignette("tte-spec-schema")`.
#'
#' Window conversion rules:
#' \itemize{
#'   \item `"lifetime_before_baseline"` -> `Inf`
#'   \item A bare number -> that many weeks. A fraction is truncated, so
#'     `12.5` reads as 12
#'   \item `"N year"` or `"N years"`, with N a whole number -> `N * 52`
#'   \item `"lifetime_before_and_after_baseline"` is not converted. Only an
#'     exclusion criterion that is not a washout accepts it
#' }
#' Any other window is refused, `"52 weeks"` and `"6 months"` among them.
#' `vignette("tte-spec-schema")`, section "What each rule computes", gives
#' every rule form, every window form and what no rule can express.
#'
#' Validation checks:
#' \itemize{
#'   \item Required sections: study, enrollments, outcomes, follow_up,
#'     min_expected_events_per_arm_per_year, period_width,
#'     admin_censoring_isoyearweek and death_var
#'   \item `death_var` MUST be one column name
#'   \item `min_expected_events_per_arm_per_year` MUST be one finite number of
#'     at least 0
#'   \item `study$implementation$project_prefix` must exist
#'   \item Each entry in `inclusion_criteria$criteria` must declare
#'     `implementation$source_variable`, and must generate an eligibility
#'     column name no earlier entry generates. It declares `type: "has_event"`
#'     as its own key, or a washout type under `implementation`
#'   \item A washout declares `implementation$type`, and the two types are
#'     `no_prior_value` and `only_prior_value`
#'   \item Each exclusion criterion must have `implementation$source_variable`
#'   \item An exclusion criterion MUST NOT have the window
#'     `lifetime_before_and_after_baseline` on a variable of an outcome. That
#'     window reads the weeks after time zero, so the criterion selects on
#'     the follow-up outcome. The rule covers the global
#'     `exclusion_criteria` and each enrollment's `additional_exclusion`
#'   \item An exclusion criterion with a washout type MUST NOT have the
#'     window `lifetime_before_and_after_baseline`. That window reads the
#'     weeks after time zero, so a washout cannot use it. Use
#'     `lifetime_before_baseline`. The rule covers the global
#'     `exclusion_criteria` and each enrollment's `additional_exclusion`
#'   \item Each outcome must have `implementation$variable`
#'   \item Each enrollment must have `id`, `treatment$implementation$variable`
#'     and `treatment$implementation$seed`
#'   \item Each `id` MUST be one non-empty character string or one number.
#'     YAML reads an unquoted `01` as the number 1, so `"01"` and `01` are
#'     two different ids. The error names the position of each enrollment
#'     with a missing or bad `id`
#'   \item Each enrollment MUST have its own `id`. The error names each
#'     repeated id and the positions of the enrollments that carry it
#'   \item An enrollment MAY set `family`, one non-empty character string.
#'     When one enrollment sets it, every enrollment MUST set it
#'   \item An enrollment MAY set `minimum_events_rule_exempt`, one logical
#'     (`true` or `false`). An enrollment without the key is not exempt. The
#'     error names the enrollment id of a value that is not one logical.
#'     The specification exempts an enrollment from the minimum-events rule
#'     with `true`. s3 still computes the rule for its ETTs, and the Minimum
#'     events sheets show that verdict. The rule then withholds none of its
#'     estimates
#'   \item The spec MAY set the top-level key `feasibility_follow_up_weeks`,
#'     one positive whole number of weeks. A logical, a string, `NA`, 0, a
#'     fraction and a value of length other than 1 stop, and the error names
#'     the key. The value MAY be longer than every `follow_up` horizon of an
#'     enrollment. The ETT grid then gets one more follow-up of that length
#'     for that enrollment and every outcome. s2 builds these feasibility-horizon
#'     ETTs as any other ETT. s3 computes only the minimum-events rule for
#'     them, and only the Minimum events sheets show them. s1 enrolls each enrollment to the
#'     feasibility horizon. It truncates `ipw` and counts the fill over the
#'     rows up to the longest reported follow-up, as it does without the
#'     key. A value that is not longer than every `follow_up`
#'     horizon of an enrollment adds no ETT to that enrollment
#'   \item A `follow_up` entry MAY set `only_enrollments`, a list of
#'     enrollment ids. The horizon then applies only to those enrollments,
#'     and an entry without the key applies to every enrollment. A single id
#'     is a list of one. An empty list, an element that is not a string, a
#'     repeated id and an id that names no enrollment stop. The error names
#'     the follow-up label and the bad value
#'   \item A `follow_up` that is not a whole number of years takes the
#'     minimum-events decision of the next whole year of the same enrollment
#'     and outcome. When the enrollment has no follow-up of that length, the
#'     ETT grid adds one, and s3 computes only the rule for it
#'   \item Computed confounders must have `implementation$source_variable`
#' }
#'
#' `open_questions` MUST be a list of integers from 1 to 2147483647, the
#' GitHub issue numbers of the study repository, for example
#' `open_questions: [12, 15]`. Every number is one open question, and the
#' warning names each one as `#12`. Any other entry stops the read. A single
#' value such as `open_questions: 12` stops the read: write `[12]`. The retired
#' block form with `question`, `status` and `resolution` stops the read too.
#'
#' @section The observation contract:
#'
#' An enrollment states how the data records that a person was under
#' observation in a week. It is a flat key on the enrollment, `observed_var`,
#' and it takes exactly one of two forms.
#'
#' \preformatted{
#' observed_var: {column: rd_observed}      # a real logical person-week column
#' observed_var: {sentinel: row_presence}   # the skeleton is trimmed
#' }
#'
#' The `row_presence` sentinel asserts that the caller already deleted every
#' unobserved person-week. A row then exists if and only if the person was
#' observed that week. Use it when the skeleton already deletes every
#' person-week the person was not under observation. The production skeleton
#' is one example. It deletes every person-week up to and including first
#' immigration, every person-week on or after emigration, and every
#' person-week after death. It keeps the death week itself. A real `observed`
#' column there would hold `TRUE` on every retained row. It could not
#' represent an absent week. Row presence as a silent proxy stays forbidden.
#' The sentinel is what makes the assumption explicit and testable.
#'
#' Two flat sibling keys carry the arm tolerances:
#' `intervention_tolerance_weeks` and `comparator_tolerance_weeks`. Each MUST
#' be a whole number of at least 0. Each defaults to 0.
#'
#' Every enrollment MUST declare `observed_var`. There is no exemption for an
#' older spec. A spec that cannot say who was under observation carries the
#' immortal-time defect silently. It looks exactly like a spec that can.
#' To migrate a spec, copy it to a new version and add the key to every
#' enrollment. Never edit a released spec version: that version is the record
#' of what produced a run.
#'
#' The function rejects a declaration that gives both `column` and `sentinel`,
#' a declaration that gives neither, and a sentinel name swereg does not know.
#' It cannot check that a named column exists and is logical, because it reads
#' no data. [tteplan_validate_spec()] runs that check against the skeleton.
#'
#' @section The rare_condition_rule:
#'
#' A spec MAY declare one `rare_condition_rule` block. It turns a rare
#' baseline condition into an exclusion criterion of the whole study.
#'
#' \preformatted{
#' rare_condition_rule:
#'   min_n: 100
#'   decided_by: ["03"]
#'   candidates: [rd_no_osd_i63_everbefore]
#' }
#'
#' - `min_n` MUST be one whole number from 1 to 2147483647, the largest R
#'   integer.
#' - `decided_by` MUST name one or more enrollments of the spec. Quote every
#'   id: YAML reads an unquoted `01` as the integer 1, and the parser refuses
#'   it.
#' - Each entry of `candidates` MUST be the `implementation$variable` of a
#'   confounder with `computed: true`.
#'
#' s1 counts the persons who hold each candidate condition at baseline, per
#' arm, in each driving enrollment. A person counts once per arm when any of
#' her eligible person-trials in that arm holds the condition at its
#' recruiting week. A condition whose smallest count is below `min_n` is
#' excluded in every enrollment, and leaves every confounder set. Exclusion is
#' per person-trial: s1 drops a person-trial when the condition holds at that
#' trial's own recruiting week. Every other candidate stays a confounder. The
#' rule is `r .doc_paragraph("rare_basis")`. [TTEPlan] stores the
#' decision in its `sparse_decision` field.
#'
#' @section The minimum-events rule:
#'
#' Every spec MUST declare the flat key
#' `min_expected_events_per_arm_per_year`.
#'
#' \preformatted{
#' min_expected_events_per_arm_per_year: 5
#' }
#'
#' The value is the minimum number of expected events per arm in each
#' follow-up year. s3 computes the expected events under the null: the pooled
#' weighted rate of both arms times the weighted person-years of the arm. The
#' value MUST be one finite number of at least 0. The function refuses a
#' missing key, an empty value and a mapping. `$reload_spec()` copies a
#' changed value onto a cached plan, because the value does not change who is
#' enrolled or how swereg weights them.
#'
#' @section The design keys:
#'
#' Every spec MUST declare two flat top-level keys. They are design choices of
#' the study, so the spec holds them and no function argument does.
#'
#' \preformatted{
#' period_width: 4
#' admin_censoring_isoyearweek: "2025-01"
#' }
#'
#' - `period_width` is the width in weeks of the enrollment period. The same
#'   width sets each follow-up interval. It MUST be one whole number from 1
#'   to 2147483647, the largest R integer. The function returns it as an
#'   integer.
#' - `admin_censoring_isoyearweek` is the administrative censoring week, as
#'   `YYYY-WW` with the week from 01 to 53. Follow-up includes that week.
#'
#' A spec without one or both keys stops with one message. The message names
#' both keys, states which keys are missing and shows an example. A bad value
#' stops with the same form of message. [tteplan_from_spec_and_registrystudy()]
#' reads both values from the spec, and it does not compare the week with the
#' skeleton. `standing_methods$admin_censoring` MAY still describe the rule in
#' prose. swereg does not read it.
#'
#' @section The design of an enrollment:
#'
#' An enrollment MAY set `design`. The value is `sequential`, the default, or
#' `clone_censor_weight`. The second design compares treatment for at least a
#' minimum duration with the comparator arm. It MUST have
#' `treatment$regimes`, one entry for each minimum.
#'
#' \preformatted{
#' design: clone_censor_weight
#' treatment:
#'   regimes:
#'     - {id: min52, name: "At least 52 weeks", min_weeks: 52}
#'     - {id: min260, name: "At least 260 weeks", min_weeks: 260}
#' }
#'
#' `min_weeks` counts from the week in which treatment starts. The function
#' orders the arms by it. An arm without `id` or `name` gets one from its
#' minimum.
#'
#' The function refuses this design in six cases:
#' - `regimes` is missing, or a `min_weeks` is not one positive whole number.
#' - Two regimes have the same `min_weeks`.
#' - Two arms have the same `id` or `name`. The comparator arm counts: its id is
#'   `never`, and its name is `treatment$arms$comparator`.
#' - A tolerance of the enrollment is above 0.
#' - `study$primary_result` asks for the estimand `itt` of the enrollment.
#' - A confounder variable has one of the names that the design uses itself:
#'   `r paste0("\x60", .TTE_CCW_WEEK_COLS, "\x60", collapse = ", ")`.
#'
#' A sequential enrollment MUST NOT have `regimes`.
#'
#' One plan can hold both designs, and each stage runs both.
#'
#' @section The death column:
#'
#' Every spec MUST declare the flat top-level key `death_var`. It names one
#' skeleton column that is `TRUE` in the week of death. The skeleton MUST keep
#' the row of that week, because swereg finds no death in a week without a row.
#'
#' \preformatted{
#' death_var: rd_death_any_cause
#' }
#'
#' swereg reads a death in a week without the outcome as a competing event, and
#' not as loss to follow-up. `$s4_prepare_for_analysis()` gives the order of
#' two stops in one week. The key covers death from any cause, also when an
#' outcome is death from one cause.
#'
#' The function cannot check the column, because it reads no data.
#' [tteplan_validate_spec()] checks the first skeleton file, and s1 checks
#' every file. The column MUST be logical, and it MUST NOT hold a missing
#' value outside the rows where `is_isoyear` is `TRUE`.
#'
#' @seealso [tteplan_check_spec()], which reports every problem as a row and
#'   does not stop.
#' @family tte_spec
#' @export
tteplan_read_spec <- function(spec_path) {
  return(.tte_read_spec(spec_path))
}


#' Read and validate a specification
#'
#' The body of [tteplan_read_spec()].
#'
#' @param spec_path Path to the YAML specification file.
#' @return The parsed specification, as from [tteplan_read_spec()].
#' @noRd
.tte_read_spec <- function(spec_path) {
  spec <- .tte_spec_load_yaml(spec_path)

  # The key gate. It reads the specification as written. swereg writes derived
  # keys back into the specification below (`window_weeks`,
  # `source_variable_combined`, `variable_combined`, and the two-field
  # `observed_var`), and the schema names none of them. The schema describes
  # the input, so the gate MUST run before any normalisation.
  # `open_questions` first, so the retired block form gets a message that
  # names the new form, and not one finding per unknown key.
  .tte_spec_check_open_questions(spec, spec_path)
  .tte_spec_check_keys(spec, spec_path)

  spec <- .tte_spec_check_required(spec)
  spec <- .tte_check_horizon_rule(spec)

  # Normalize the global inclusion criteria. `inclusion_criteria` is a fixed
  # container, so a strict-key validator can name every legal path inside it.
  spec <- .tte_normalize_global_inclusion(spec)
  spec <- .tte_spec_normalize_exclusions(spec)
  spec <- .tte_spec_normalize_outcomes(spec)
  spec <- .tte_spec_normalize_enrollments(spec)
  spec <- .tte_spec_normalize_confounders(spec)
  spec <- .tte_spec_normalize_subgroups(spec)

  # The rare_condition_rule reads the variable names derived above, so it is
  # checked after the confounders.
  spec <- .tte_check_sparse_rule(spec)
  spec <- .tte_spec_check_last(spec)
  .tte_validate_study(spec)
  .tte_spec_warn_open_questions(spec)

  return(spec)
}

#' Stop with a message built from pieces
#'
#' The pieces go to [stop()] one by one, so a piece of length two reads as it
#' did when the reader called [stop()] directly.
#'
#' @param parts List, the pieces that name the entry.
#' @param ... The rest of the message.
#' @return Does not return.
#' @noRd
.tte_spec_stop <- function(parts, ...) {
  return(do.call(stop, c(parts, list(...), list(call. = FALSE))))
}

#' Read a spec file as UTF-8 and parse its YAML
#'
#' The function reads the spec as raw bytes and decodes them as UTF-8,
#' whatever the session locale. Under a non-UTF-8 locale, such as
#' `LC_CTYPE=C` in a cron run, `yaml::read_yaml()` truncates the YAML at the
#' first non-ASCII byte. The v008 spec lost statin arms 16-18 of an
#' 18-enrollment grid that way, at an em dash in a comment. Only a readLines
#' warning showed it. `readBin()` bypasses `readLines()`, and `validUTF8()`
#' then stops on a file that is not UTF-8.
#'
#' @param spec_path Path to the YAML specification file.
#' @return The parsed specification, as written.
#' @noRd
.tte_spec_load_yaml <- function(spec_path) {
  if (!file.exists(spec_path)) {
    stop("Spec file not found: ", spec_path, call. = FALSE)
  }
  fsize <- file.info(spec_path)$size
  if (is.na(fsize)) {
    stop(
      "Cannot determine the size of the spec file: ",
      spec_path,
      call. = FALSE
    )
  }
  spec_bytes <- readBin(spec_path, "raw", n = fsize)
  if (
    length(spec_bytes) >= 3L &&
      identical(spec_bytes[1:3], as.raw(c(0xEF, 0xBB, 0xBF)))
  ) {
    spec_bytes <- spec_bytes[-(1:3)] # strip a UTF-8 BOM (some Windows editors add one)
  }
  spec_txt <- rawToChar(spec_bytes)
  if (!validUTF8(spec_txt)) {
    stop(
      "Spec file is not valid UTF-8 (re-save it as UTF-8): ",
      spec_path,
      call. = FALSE
    )
  }
  Encoding(spec_txt) <- "UTF-8"
  return(yaml::yaml.load(spec_txt))
}

#' Check the required sections and the project prefix of a spec
#'
#' @param spec The parsed specification.
#' @return `spec`, with `period_width` as an integer.
#' @noRd
.tte_spec_check_required <- function(spec) {
  required_sections <- c(
    "study",
    "enrollments",
    "outcomes",
    "follow_up",
    "min_expected_events_per_arm_per_year",
    "period_width",
    "admin_censoring_isoyearweek"
  )
  missing <- setdiff(required_sections, names(spec))
  # A missing or bad design key stops with one message that names both keys.
  design_problems <- .tte_design_key_problems(
    spec,
    intersect(.TTE_DESIGN_KEYS, missing)
  )
  if (length(design_problems) > 0L) {
    stop(.tte_design_keys_message(design_problems), call. = FALSE)
  }
  spec[["period_width"]] <- as.integer(spec[["period_width"]])
  # `death_var` has a message of its own, below.
  missing <- setdiff(missing, .TTE_DESIGN_KEYS)
  if (length(missing) > 0) {
    stop(
      "Missing required sections in spec: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }

  death_problem <- .tte_death_var_problem(spec)
  if (length(death_problem) > 0L) {
    stop(.tte_death_var_message(death_problem), call. = FALSE)
  }

  # Validate study has implementation$project_prefix
  if (is.null(spec$study$implementation$project_prefix)) {
    stop("study$implementation$project_prefix is required", call. = FALSE)
  }
  return(spec)
}

#' Validate and convert the global exclusion criteria of a spec
#'
#' @param spec The parsed specification.
#' @return `spec`, with each source variable normalised and each window in
#'   weeks.
#' @noRd
.tte_spec_normalize_exclusions <- function(spec) {
  for (i in seq_along(spec$exclusion_criteria)) {
    ec <- spec$exclusion_criteria[[i]]
    parts <- list("exclusion_criteria[", i, "] '", ec$name, "'")

    if (is.null(ec$implementation$source_variable)) {
      .tte_spec_stop(parts, " is missing implementation$source_variable")
    }

    .tte_check_washout_type(ec$implementation, do.call(paste0, parts))

    spec$exclusion_criteria[[i]]$implementation <- .tte_spec_exclusion_impl(
      ec$implementation,
      parts
    )
  }
  return(spec)
}

#' Normalise the implementation of one exclusion entry
#'
#' The source variable MAY be a YAML list for a multi-source entry. A
#' person-level window, `lifetime_before_and_after_baseline`, needs no
#' conversion, and a washout type MUST NOT use it. Every other window becomes
#' `window_weeks`.
#'
#' @param impl The `implementation` list of the entry, as written.
#' @param parts List, the pieces that name the entry in an error.
#' @return The normalised implementation list.
#' @noRd
.tte_spec_exclusion_impl <- function(impl, parts) {
  out <- .normalize_source_variable(impl)
  if (identical(impl$window, "lifetime_before_and_after_baseline")) {
    # `.tte_exclusion_rule()` tests this window first, so it would drop a
    # washout type without a message.
    if (isTRUE(impl$type %in% .TTE_WASHOUT_TYPES)) {
      stop(
        .tte_washout_window_message(do.call(paste0, parts), impl$type),
        call. = FALSE
      )
    }
    return(out)
  }
  if (is.null(impl$window)) {
    .tte_spec_stop(parts, " is missing implementation$window")
  }
  out$window_weeks <- .convert_window(impl$window)
  return(out)
}

#' Validate and normalise the outcomes of a spec
#'
#' @param spec The parsed specification.
#' @return `spec`, with each outcome variable a character vector and its
#'   combined name.
#' @noRd
.tte_spec_normalize_outcomes <- function(spec) {
  for (i in seq_along(spec$outcomes)) {
    if (is.null(spec$outcomes[[i]]$implementation$variable)) {
      stop(
        "outcomes[",
        i,
        "] '",
        spec$outcomes[[i]]$name,
        "' is missing implementation$variable",
        call. = FALSE
      )
    }
    # Normalize variable (may be a YAML list for multi-source outcomes)
    v <- spec$outcomes[[i]]$implementation$variable
    if ("reporting" %in% names(spec$study) && !.tte_study_strings(v)) {
      stop(
        "outcomes[",
        i,
        "].implementation.variable MUST contain column names.",
        call. = FALSE
      )
    }
    if (is.list(v)) {
      v <- unlist(v)
    }
    spec$outcomes[[i]]$implementation$variable <- as.character(v)
    spec$outcomes[[i]]$implementation$variable_combined <-
      paste(spec$outcomes[[i]]$implementation$variable, collapse = "__")
  }
  return(spec)
}

#' Validate and normalise the enrollments of a spec
#'
#' @param spec The parsed specification.
#' @return `spec`, with each enrollment normalised.
#' @noRd
.tte_spec_normalize_enrollments <- function(spec) {
  # The eligibility column names the global inclusion criteria generate. A
  # per-enrollment `has_event` entry that generates one of these collides with
  # it: both write the same column, and the enrollment's eligibility cascade
  # then lists that column twice.
  global_inclusion_cols <- .tte_global_inclusion_col_names(spec)

  # Every later message and lookup reads the id, so a missing id, or an id
  # that is not one value, stops here first.
  id_value_rows <- .tte_check_spec_enrollment_id_values(spec)
  if (length(id_value_rows) > 0L) {
    stop(.tte_enrollment_id_message(id_value_rows), call. = FALSE)
  }
  for (i in seq_along(spec$enrollments)) {
    spec <- .tte_spec_normalize_enrollment(spec, i, global_inclusion_cols)
  }
  return(spec)
}

#' Validate and normalise one enrollment of a spec
#'
#' Every check reads the enrollment as written, and every result goes into
#' `spec`.
#'
#' @param spec The parsed specification.
#' @param i Integer(1), the enrollment.
#' @param global_inclusion_cols Character vector, the eligibility columns of
#'   the global inclusion criteria.
#' @return `spec`, with enrollment `i` normalised.
#' @noRd
.tte_spec_normalize_enrollment <- function(spec, i, global_inclusion_cols) {
  enr <- spec$enrollments[[i]]
  who <- list("enrollments[", i, "] '", enr$name %||% enr$id, "'")

  # The observation contract. Every enrollment MUST state how observation is
  # encoded. There is no exemption for an older spec. A spec that cannot say
  # who was under observation carries the immortal-time defect silently. It
  # looks exactly like one that can.
  if (is.null(enr$observed_var)) {
    .tte_spec_stop(
      who,
      " is missing 'observed_var'. Every enrollment MUST state how ",
      "observation is encoded: `observed_var: {column: <name>}` for a real ",
      "logical column, or `observed_var: {sentinel: row_presence}` for a ",
      "trimmed skeleton. Copy the spec to a new version and add the key ",
      "to every enrollment. Never edit a released spec version."
    )
  }
  spec$enrollments[[i]]$observed_var <- .tte_observed_var(
    enr$observed_var,
    paste0("enrollments[", i, "]$observed_var")
  )
  spec$enrollments[[i]]$intervention_tolerance_weeks <- .tte_tolerance_weeks(
    enr$intervention_tolerance_weeks,
    paste0("enrollments[", i, "]$intervention_tolerance_weeks")
  )
  spec$enrollments[[i]]$comparator_tolerance_weeks <- .tte_tolerance_weeks(
    enr$comparator_tolerance_weeks,
    paste0("enrollments[", i, "]$comparator_tolerance_weeks")
  )
  .tte_spec_check_treatment(enr, who)

  for (j in seq_along(enr$additional_exclusion)) {
    ae <- enr$additional_exclusion[[j]]
    parts <- c(who, list(" additional_exclusion[", j, "] '", ae$name, "'"))
    if (is.null(ae$implementation$source_variable)) {
      .tte_spec_stop(parts, " is missing implementation$source_variable")
    }
    .tte_check_washout_type(ae$implementation, do.call(paste0, parts))
    spec$enrollments[[i]]$additional_exclusion[[j]]$implementation <-
      .tte_spec_exclusion_impl(ae$implementation, parts)
  }

  if (!is.null(enr$additional_inclusion)) {
    spec$enrollments[[i]]$additional_inclusion <-
      .tte_spec_normalize_additional_inclusion(
        enr,
        who,
        spec[["inclusion_criteria"]][["isoyears"]],
        global_inclusion_cols
      )
  }
  return(spec)
}

#' Check the treatment implementation of one enrollment
#'
#' @param enr One enrollment, as written.
#' @param who List, the pieces that name the enrollment in an error.
#' @return `NULL`, invisibly. It stops on the first missing key.
#' @noRd
.tte_spec_check_treatment <- function(enr, who) {
  # `[[` is exact; `$` would partial-match a longer key. The comparator draw
  # needs a seed to be reproducible.
  tx_impl <- enr$treatment$implementation
  if (is.null(tx_impl$variable)) {
    .tte_spec_stop(who, " is missing treatment$implementation$variable")
  }
  for (key in c("comparator_to_intervention_ratio", "seed")) {
    if (is.null(tx_impl[[key]])) {
      .tte_spec_stop(who, " is missing treatment$implementation$", key)
    }
  }
  return(invisible(NULL))
}

#' Normalise the additional inclusion entries of one enrollment
#'
#' The entries that name a source variable are normalised. `age_range` and
#' `isoyear_range` name none, so they need neither the combined name nor the
#' window conversion.
#'
#' @param enr One enrollment, as written.
#' @param who List, the pieces that name the enrollment in an error.
#' @param global_isoyears The global `inclusion_criteria$isoyears`.
#' @param global_inclusion_cols Character vector, the eligibility columns of
#'   the global inclusion criteria.
#' @return The `additional_inclusion` list, normalised.
#' @noRd
.tte_spec_normalize_additional_inclusion <- function(
  enr,
  who,
  global_isoyears,
  global_inclusion_cols
) {
  out <- enr$additional_inclusion
  n_isoyear_range <- 0L
  n_age_range <- 0L
  for (j in seq_along(enr$additional_inclusion)) {
    ai <- enr$additional_inclusion[[j]]
    entry <- list(
      " additional_inclusion[",
      j,
      "] '",
      ai$name %||% "unnamed",
      "'"
    )
    label <- do.call(paste0, c(who, entry))
    at <- c(list("enrollment '", enr$id, "'"), entry)
    ai_type <- .tte_inclusion_entry_type(
      ai,
      label,
      .TTE_INCLUSION_OUTER_TYPES
    )
    if (identical(ai_type, "age_range")) {
      # Every age_range writes the one column `eligible_age`, so a second
      # entry would overwrite the first and the first would never apply.
      n_age_range <- n_age_range + 1L
      if (n_age_range > 1L) {
        .tte_spec_stop(
          at,
          " is the second age_range entry of this enrollment. An ",
          "enrollment takes one age_range. Merge the entries into one."
        )
      }
      next
    }
    if (identical(ai_type, "isoyear_range")) {
      n_isoyear_range <- n_isoyear_range + 1L
      .tte_check_isoyear_range(
        ai,
        do.call(paste0, at),
        n_isoyear_range,
        global_isoyears
      )
      next
    }
    impl <- .tte_normalize_inclusion_impl(ai$implementation, label)
    out[[j]]$implementation <- impl
    .tte_spec_check_inclusion_collision(
      label,
      .tte_eligible_col_name(ai_type, impl),
      global_inclusion_cols
    )
  }
  return(out)
}

#' Stop when an enrollment's inclusion entry repeats a global column
#'
#' @param label Character(1), the entry as the error names it.
#' @param ai_col Character(1), the eligibility column of the entry.
#' @param global_inclusion_cols Character vector, the eligibility columns of
#'   the global inclusion criteria.
#' @return `NULL`, invisibly.
#' @noRd
.tte_spec_check_inclusion_collision <- function(
  label,
  ai_col,
  global_inclusion_cols
) {
  if (ai_col %in% global_inclusion_cols) {
    stop(
      label,
      " generates the eligibility column '",
      ai_col,
      "', which a global inclusion criterion already generates. A ",
      "global criterion already applies to every enrollment. Delete ",
      "the enrollment's copy, or give it a different window.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

#' Convert the confounder windows and validate the computed confounders
#'
#' @param spec The parsed specification.
#' @return `spec`, with each window in weeks, and the derived variable name of
#'   each computed confounder.
#' @noRd
.tte_spec_normalize_confounders <- function(spec) {
  for (i in seq_along(spec$confounders)) {
    conf <- spec$confounders[[i]]
    if (!is.null(conf$implementation$window)) {
      spec$confounders[[i]]$implementation$window_weeks <-
        .convert_window(conf$implementation$window)
    }
    if (!isTRUE(conf$implementation$computed)) {
      next
    }
    if (is.null(conf$implementation$source_variable)) {
      stop(
        "confounders[",
        i,
        "] '",
        conf$name,
        "' is computed but missing implementation$source_variable",
        call. = FALSE
      )
    }
    if (is.null(conf$implementation$window)) {
      stop(
        "confounders[",
        i,
        "] '",
        conf$name,
        "' is computed but missing implementation$window",
        call. = FALSE
      )
    }

    # Normalize source_variable (may be a YAML list for multi-source)
    spec$confounders[[i]]$implementation <-
      .normalize_source_variable(spec$confounders[[i]]$implementation)

    # Auto-derive variable name from source_variable_combined + window
    spec$confounders[[i]]$implementation$variable <- paste0(
      "rd_no_",
      spec$confounders[[i]]$implementation$source_variable_combined,
      "_",
      .window_label(spec$confounders[[i]]$implementation$window_weeks)
    )
  }
  return(spec)
}

#' Validate and normalise the subgroups of a spec
#'
#' Subgroups are optional categorical effect modifiers. Each has an
#' `implementation$variable` that MUST also be a confounder, which
#' [tteplan_validate_spec()] checks against the skeleton and the confounder
#' list.
#'
#' @param spec The parsed specification.
#' @return `spec`, with each subgroup variable a character vector.
#' @noRd
.tte_spec_normalize_subgroups <- function(spec) {
  for (i in seq_along(spec$subgroups)) {
    if (is.null(spec$subgroups[[i]]$implementation$variable)) {
      stop(
        "subgroups[",
        i,
        "] (",
        spec$subgroups[[i]]$name %||% "unnamed",
        ") is missing implementation$variable",
        call. = FALSE
      )
    }
    spec$subgroups[[i]]$implementation$variable <-
      as.character(spec$subgroups[[i]]$implementation$variable)
  }
  return(spec)
}

#' The checks that run last on a spec, in their fixed order
#'
#' An exclusion on an outcome variable that reads the weeks after time zero
#' selects on the follow-up outcome. `tteplan_check_spec()` relies on the
#' order of the checks, which run last:
#'
#' 1. the outcome-selecting exclusion check
#' 2. the family check
#' 3. the exemption check
#' 4. the feasibility horizon check
#' 5. the only_enrollments check
#' 6. the clone-censor-weight check
#' 7. the enrollment id check
#'
#' @param spec The parsed specification.
#' @return `spec`, with `feasibility_follow_up_weeks` as an integer and the
#'   regimes normalised.
#' @noRd
.tte_spec_check_last <- function(spec) {
  checks <- list(
    list(.tte_outcome_selecting_exclusions, .tte_outcome_selecting_message),
    list(.tte_enrollment_family_problems, .tte_enrollment_family_message),
    list(.tte_enrollment_exempt_problems, .tte_enrollment_exempt_message),
    list(
      .tte_feasibility_follow_up_problems,
      .tte_feasibility_follow_up_message
    ),
    list(
      .tte_follow_up_only_enrollments_problems,
      .tte_only_enrollments_message
    ),
    list(.tte_ccw_problems, .tte_ccw_message)
  )
  for (ck in checks) {
    found <- ck[[1L]](spec)
    if (length(found) > 0L) {
      stop(ck[[2L]](found), call. = FALSE)
    }
  }
  if (!is.null(spec[["feasibility_follow_up_weeks"]])) {
    spec[["feasibility_follow_up_weeks"]] <- as.integer(
      spec[["feasibility_follow_up_weeks"]]
    )
  }
  # `$reload_spec()` and the Summary sheet look an enrollment up by its id, and
  # take the first match. A repeated id hides every later enrollment.
  id_rows <- .tte_check_spec_enrollment_ids(spec)
  if (length(id_rows) > 0L) {
    stop(.tte_enrollment_id_message(id_rows), call. = FALSE)
  }
  return(.tte_spec_normalize_regimes(spec))
}

#' Warn about the open questions of a spec
#'
#' `open_questions` holds GitHub issue numbers, and
#' `.tte_spec_check_open_questions()` checked them. Each number is one open
#' question.
#'
#' @param spec The parsed specification.
#' @return `NULL`, invisibly.
#' @noRd
.tte_spec_warn_open_questions <- function(spec) {
  oq <- unlist(spec[["open_questions"]])
  if (length(oq) == 0L) {
    return(invisible(NULL))
  }
  warning(
    length(oq),
    " open question(s) in spec: ",
    paste0("#", format(oq, scientific = FALSE, trim = TRUE), collapse = ", "),
    call. = FALSE
  )
  return(invisible(NULL))
}


#' The two top-level design keys that every spec MUST declare
#' @noRd
.TTE_DESIGN_KEYS <- c("period_width", "admin_censoring_isoyearweek")

#' The pattern of `admin_censoring_isoyearweek`
#'
#' A four-digit ISO year, a hyphen, and an ISO week from 01 to 53.
#' @noRd
.TTE_ISOYEARWEEK_PATTERN <- "^[0-9]{4}-(0[1-9]|[1-4][0-9]|5[0-3])$"


#' List the problems of the two design keys of a parsed specification
#'
#' [tteplan_read_spec()] and [tteplan_check_spec()] both call it, so the two
#' report the same message.
#'
#' @param spec The parsed specification.
#' @param missing Character vector, the design keys the spec does not
#'   declare.
#' @return A character vector with one sentence for each problem. It is empty
#'   when both keys are present and valid.
#' @noRd
.tte_design_key_problems <- function(spec, missing) {
  out <- paste0(missing, " is missing.", recycle0 = TRUE)
  if ("period_width" %in% names(spec)) {
    out <- c(out, .tte_period_width_problem(spec[["period_width"]]))
  }
  if ("admin_censoring_isoyearweek" %in% names(spec)) {
    out <- c(
      out,
      .tte_admin_censoring_problem(spec[["admin_censoring_isoyearweek"]])
    )
  }
  return(out)
}

# The value `v` of a design key, as a problem sentence shows it.
.tte_design_key_show <- function(v) {
  if (is.null(v)) {
    return("no value")
  }
  if (is.list(v)) {
    return("a list")
  }
  if (is.character(v)) {
    return(paste0("\"", v, "\"", collapse = ", "))
  }
  return(paste(format(v), collapse = ", "))
}

# The problem of the `period_width` value `v`, or an empty vector.
.tte_period_width_problem <- function(v) {
  whole <- is.numeric(v) &&
    length(v) == 1L &&
    is.finite(v) &&
    v == round(v) &&
    v <= .Machine$integer.max
  if (!whole) {
    return(paste0(
      "period_width MUST be one whole number of weeks. It holds: ",
      .tte_design_key_show(v),
      "."
    ))
  } else if (v < 1) {
    return(paste0(
      "period_width MUST be at least 1. It holds: ",
      .tte_design_key_show(v),
      "."
    ))
  }
  return(character())
}

# The problem of the `admin_censoring_isoyearweek` value `v`, or an empty
# vector.
.tte_admin_censoring_problem <- function(v) {
  ok <- is.character(v) &&
    length(v) == 1L &&
    !is.na(v) &&
    grepl(.TTE_ISOYEARWEEK_PATTERN, v)
  if (!ok) {
    return(paste0(
      "admin_censoring_isoyearweek MUST be one string YYYY-WW, with the ",
      "week from 01 to 53. It holds: ",
      .tte_design_key_show(v),
      "."
    ))
  }
  return(character())
}


#' The message for the problems of the two design keys
#'
#' @param problems Character vector from `.tte_design_key_problems()`.
#' @return A character scalar that names both keys, lists each problem and
#'   ends with a one-line example.
#' @noRd
.tte_design_keys_message <- function(problems) {
  return(paste0(
    "The spec MUST declare both top-level design keys, period_width and ",
    "admin_censoring_isoyearweek.\n  ",
    paste(problems, collapse = "\n  "),
    "\nFor example: period_width: 4 and admin_censoring_isoyearweek: ",
    "\"2025-01\"."
  ))
}


#' State what is wrong with the key `death_var` of a specification
#'
#' [tteplan_read_spec()], [tteplan_check_spec()] and
#' [tteplan_validate_spec()] all call it.
#'
#' @param spec The parsed specification.
#' @return A sentence, or an empty character vector when the key holds one
#'   column name.
#' @noRd
.tte_death_var_problem <- function(spec) {
  if (!"death_var" %in% names(spec)) {
    return("death_var is missing.")
  }
  value <- spec[["death_var"]]
  if (.tte_observed_is_name(value)) {
    return(character())
  }
  return(paste0(
    "death_var MUST be one column name. It holds: ",
    .tte_design_key_show(value),
    "."
  ))
}


#' The message for a missing or bad `death_var`
#'
#' @param problem The sentence of `.tte_death_var_problem()`.
#' @return A string that ends with the line to add to the spec.
#' @noRd
.tte_death_var_message <- function(problem) {
  return(paste0(
    "The spec MUST declare the top-level key death_var, the logical skeleton ",
    "column that is TRUE in the week of death.\n  ",
    problem,
    "\nAdd this line to a new version of the spec, with the column name of ",
    "your skeleton:\ndeath_var: rd_death_any_cause"
  ))
}


#' Derive the eligibility column name of a `has_event` criterion
#'
#' The one implementation of that name. A global inclusion criterion and a
#' per-enrollment `additional_inclusion` entry both generate it, and
#' [tteplan_apply_exclusions()] reads it back to build the column. A second
#' spelling of the rule would let the read-time collision check guard a name
#' the skeleton never carries.
#'
#' @param impl An implementation list, after `.normalize_source_variable()` and
#'   the `window_weeks` conversion.
#' @return A single string.
#' @noRd
.tte_has_event_col_name <- function(impl) {
  return(paste0(
    "eligible_has_",
    impl$source_variable_combined,
    "_",
    .window_label(impl$window_weeks)
  ))
}


#' Refuse an `isoyear_range` entry that cannot restrict an enrollment
#'
#' The entry MUST declare `min` and `max` as whole numbers, with `min` not
#' above `max`. The range MUST lie inside the global
#' `inclusion_criteria$isoyears`, because every week outside that range is
#' already ineligible. An enrollment MUST declare at most one `isoyear_range`.
#'
#' @param ai One `additional_inclusion` entry of type `isoyear_range`.
#' @param label The entry's label, for the error message. It names the
#'   enrollment id and the entry.
#' @param n_seen The count of `isoyear_range` entries in this enrollment, up
#'   to and including `ai`.
#' @param global_isoyears The global `inclusion_criteria$isoyears`.
#' @return `invisible(NULL)`, called for the error.
#' @noRd
.tte_check_isoyear_range <- function(ai, label, n_seen, global_isoyears) {
  if (n_seen > 1L) {
    stop(
      label,
      " is the second isoyear_range entry of this enrollment. An enrollment ",
      "takes one isoyear_range. Merge the entries into one.",
      call. = FALSE
    )
  }
  # `[[` is exact. `$min` would partial-match a longer key.
  bounds <- list(min = ai[["min"]], max = ai[["max"]])
  for (key in names(bounds)) {
    .tte_check_isoyear_bound(bounds[[key]], key, label)
  }
  if (bounds$min > bounds$max) {
    stop(
      label,
      " has min ",
      bounds$min,
      " above max ",
      bounds$max,
      ". Write the earlier ISO year in min.",
      call. = FALSE
    )
  }
  .tte_check_isoyear_inside(bounds, label, global_isoyears)
  return(invisible(NULL))
}


#' Refuse an `isoyear_range` bound that is not one whole number
#'
#' @param x The value of the bound.
#' @param key `"min"` or `"max"`.
#' @param label The entry's label, for the error message.
#' @return `invisible(NULL)`, called for the error.
#' @noRd
.tte_check_isoyear_bound <- function(x, key, label) {
  if (is.null(x)) {
    stop(label, " is missing '", key, "'.", call. = FALSE)
  }
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x != round(x)) {
    stop(
      label,
      " has ",
      key,
      " '",
      paste(x, collapse = ", "),
      "'. ",
      key,
      " MUST be one whole number, an ISO year such as 2008.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}


#' Refuse an `isoyear_range` that is not inside the global ISO years
#'
#' @param bounds A list of the whole numbers `min` and `max`.
#' @param label The entry's label, for the error message.
#' @param global_isoyears The global `inclusion_criteria$isoyears`.
#' @return `invisible(NULL)`, called for the error.
#' @noRd
.tte_check_isoyear_inside <- function(bounds, label, global_isoyears) {
  if (
    length(global_isoyears) != 2L ||
      bounds$min < global_isoyears[1] ||
      bounds$max > global_isoyears[2]
  ) {
    stop(
      label,
      " has the range ",
      bounds$min,
      " to ",
      bounds$max,
      ", which is not inside inclusion_criteria$isoyears (",
      paste(global_isoyears %||% "<missing>", collapse = " to "),
      "). Every week outside that global range is already ineligible.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}


#' The rule type of one criterion entry
#'
#' An inclusion entry declares `has_event`, `age_range` or `isoyear_range` as
#' its own `type`. A washout declares `no_prior_value` or `only_prior_value` under
#' `implementation`. This reader dispatches on whichever one the entry carries.
#'
#' @param entry One criterion entry of a specification.
#' @return A single string, or `NULL` when the entry declares no type at all.
#' @noRd
.tte_entry_type <- function(entry) {
  # `[[` is exact. `$type` would partial-match another key of the entry.
  return(entry[["type"]] %||% entry[["implementation"]][["type"]])
}


#' The rule type of one inclusion entry, checked
#'
#' @param entry One entry of `inclusion_criteria$criteria` or of an
#'   enrollment's `additional_inclusion`.
#' @param label The entry's label, for the error message.
#' @param outer_types The outer types this container accepts.
#' @return A single string.
#' @noRd
.tte_inclusion_entry_type <- function(entry, label, outer_types) {
  outer <- entry[["type"]]
  inner <- entry[["implementation"]][["type"]]
  if (!is.null(outer) && !is.null(inner)) {
    stop(
      label,
      " has type '",
      outer,
      "' and implementation type '",
      inner,
      "'. Declare one of the two, and delete the other.",
      call. = FALSE
    )
  }
  if (!is.null(inner)) {
    .tte_check_washout_type(entry[["implementation"]], label)
    return(inner)
  }
  if (is.null(outer) || !outer %in% outer_types) {
    stop(
      label,
      " has type '",
      outer %||% "<missing>",
      "'. The types this container accepts are ",
      .tte_quoted_list(outer_types),
      " on the criterion, or ",
      .tte_quoted_list(.TTE_WASHOUT_TYPES),
      " under implementation.",
      call. = FALSE
    )
  }
  return(outer)
}


#' Refuse an implementation type swereg does not read
#'
#' An entry with no `implementation$type` is not a washout, and this function
#' accepts it. `no_prior_intervention` was the old name of `no_prior_value`,
#' and it reaches this error.
#'
#' @param impl An implementation list.
#' @param label The entry's label, for the error message.
#' @return `invisible(NULL)`, called for the error.
#' @noRd
.tte_check_washout_type <- function(impl, label) {
  type <- impl[["type"]]
  if (is.null(type) || type %in% .TTE_WASHOUT_TYPES) {
    return(invisible(NULL))
  }
  stop(
    label,
    " has implementation type '",
    type,
    "'. The washout types swereg reads are ",
    .tte_quoted_list(.TTE_WASHOUT_TYPES),
    ".",
    call. = FALSE
  )
}


#' Quote each element of a character vector and join them for a message
#'
#' @param x A character vector.
#' @return A single string.
#' @noRd
.tte_quoted_list <- function(x) {
  return(paste0("'", x, "'", collapse = " and "))
}


#' Normalize one inclusion entry's implementation block
#'
#' It fills `source_variable_combined` and `window_weeks`, which the eligibility
#' compiler, the s1a projection and every renderer read. A missing `window`
#' means `lifetime_before_baseline`.
#'
#' @param impl The entry's implementation list.
#' @param label The entry's label, for the error message.
#' @return The implementation list, normalized.
#' @noRd
.tte_normalize_inclusion_impl <- function(impl, label) {
  if (is.null(impl[["source_variable"]])) {
    stop(label, " is missing implementation$source_variable", call. = FALSE)
  }
  impl <- .normalize_source_variable(impl)
  impl$window_weeks <- .convert_window(
    impl[["window"]] %||% "lifetime_before_baseline"
  )
  return(impl)
}


#' Derive the eligibility column name of a washout
#'
#' `no_prior_value` keeps the `eligible_no_` prefix the exclusion compiler has
#' always used. `only_prior_value` takes `eligible_only_`, so one skeleton can
#' carry both rules on one source variable and one window.
#'
#' @param impl An implementation list, after `.normalize_source_variable()` and
#'   the `window_weeks` conversion.
#' @return A single string.
#' @noRd
.tte_washout_col_name <- function(impl) {
  prefix <- if (identical(impl[["type"]], "only_prior_value")) {
    "eligible_only_"
  } else {
    "eligible_no_"
  }
  return(paste0(
    prefix,
    impl$source_variable_combined,
    "_",
    .window_label(impl$window_weeks)
  ))
}


#' Derive the eligibility column name of one `isoyear_range` entry
#'
#' `tteplan_apply_exclusions()` writes this column and `.tte_inclusion_labels()`
#' labels it, so both MUST read the name from here.
#'
#' @param ai One `additional_inclusion` entry of type `isoyear_range`.
#' @return A single string, `eligible_isoyears_<min>_<max>`.
#' @noRd
.tte_isoyear_range_col_name <- function(ai) {
  return(sprintf(
    "eligible_isoyears_%d_%d",
    as.integer(ai[["min"]]),
    as.integer(ai[["max"]])
  ))
}


#' Derive the eligibility column name of one criterion
#'
#' @param type The entry's rule type, from `.tte_entry_type()`.
#' @param impl An implementation list, after `.normalize_source_variable()` and
#'   the `window_weeks` conversion.
#' @return A single string.
#' @noRd
.tte_eligible_col_name <- function(type, impl) {
  if (identical(type, "has_event")) {
    return(.tte_has_event_col_name(impl))
  }
  return(.tte_washout_col_name(impl))
}


#' Plain-language text for one washout rule
#'
#' The one wording of each rule. The CONSORT label, the protocol sheet and the
#' TARGET checklist all read it, so a reader meets one sentence per rule and
#' not three.
#'
#' `only_prior_value` keeps a person-week whose prior weeks hold no observation
#' at all. "No prior X other than Y" is therefore true of a person with no
#' prior observation.
#'
#' The `"rule"` voice states the condition a person-week MUST meet to stay. The
#' `"failure"` voice states what the dropped person-weeks had. An exclusion
#' list counts the failures, so it uses the failure voice: "Prior X equal to
#' Y" under "Meeting exclusion criteria".
#'
#' @param impl An implementation list.
#' @param voice `"rule"` (default) or `"failure"`.
#' @return A single string, or `NULL` when the implementation is not a washout.
#' @noRd
.tte_washout_prose <- function(impl, voice = c("rule", "failure")) {
  voice <- match.arg(voice)
  type <- impl[["type"]]
  if (!isTRUE(type %in% .TTE_WASHOUT_TYPES)) {
    return(NULL)
  }
  sv <- impl[["source_variable_combined"]] %||%
    paste(as.character(unlist(impl[["source_variable"]])), collapse = "__")
  relation <- if (identical(type, "only_prior_value")) {
    " other than "
  } else {
    " equal to "
  }
  lead <- if (identical(voice, "failure")) "Prior " else "No prior "
  return(paste0(lead, sv, relation, impl[["value"]]))
}


#' The name of an exclusion step, in the voice of the people it removes
#'
#' An exclusion step counts the persons who failed the rule. A spec name that
#' states the rule, "No earlier statin", therefore prints as "Earlier statin".
#'
#' @param name The `name` of the spec entry, or `NULL`.
#' @return A string, or `NULL` when `name` is `NULL`.
#' @noRd
.tte_failure_name <- function(name) {
  if (is.null(name) || !startsWith(name, "No ")) {
    return(name)
  }
  rest <- substring(name, 4L)
  return(paste0(toupper(substr(rest, 1L, 1L)), substring(rest, 2L)))
}


#' The reader's name of each confounder variable
#'
#' Two confounders with one name would share a Love plot row, so a repeated
#' name is left out and those variables keep their own names.
#'
#' @param spec The parsed specification list.
#' @return A character vector of confounder names, named by variable.
#' @noRd
.tte_confounder_labels <- function(spec) {
  out <- character()
  for (conf in (.tte_reader_spec(spec)[["confounders"]] %||% list())) {
    variable <- conf[["implementation"]][["variable"]]
    if (!is.null(variable) && !is.null(conf[["name"]])) {
      out[[variable]] <- conf[["name"]]
    }
  }
  return(out[!out %in% out[duplicated(out)]])
}


#' The eligibility column names the global inclusion criteria generate
#'
#' Call it after `.tte_normalize_global_inclusion()`. It reads `window_weeks`
#' and `source_variable_combined`, and both are absent before that.
#'
#' @param spec The parsed specification list.
#' @return A character vector, empty when the container holds no `criteria`.
#' @noRd
.tte_global_inclusion_col_names <- function(spec) {
  criteria <- spec[["inclusion_criteria"]][["criteria"]] %||% list()
  return(vapply(
    criteria,
    function(ic) {
      return(
        .tte_eligible_col_name(.tte_entry_type(ic), ic[["implementation"]])
      )
    },
    character(1)
  ))
}


#' Normalize the global inclusion criteria container
#'
#' `inclusion_criteria` holds an `isoyears` pair and a `criteria` list. Each
#' entry in `criteria` MUST declare `type: has_event` as its own key, or a
#' washout type under `implementation`. The container accepts no other type. A
#' criterion that names a type swereg does not know is an error. A criterion
#' that swereg reads and ignores never restricts the study population, and it
#' looks exactly like one that does.
#'
#' Each entry is normalized the same way a per-enrollment inclusion entry is:
#' `source_variable` gains `source_variable_combined`, and `window` gains
#' `window_weeks`. A missing `window` means `lifetime_before_baseline`.
#'
#' Two criteria that share a source variable and a window generate the same
#' eligibility column name. That is one criterion written twice, so it is an
#' error here rather than a silent overwrite in the skeleton.
#'
#' @param spec The parsed specification list.
#' @return The specification list, with each criterion's `implementation`
#'   normalized.
#' @noRd
.tte_normalize_global_inclusion <- function(spec) {
  # `[[` is exact. `$` partial-matches, and this key comes from a user's YAML.
  criteria <- spec[["inclusion_criteria"]][["criteria"]]
  if (is.null(criteria)) {
    return(spec)
  }

  col_names <- character(0)
  for (j in seq_along(criteria)) {
    ic <- criteria[[j]]
    label <- paste0("inclusion_criteria$criteria[", j, "]")
    if (!is.list(ic)) {
      stop(
        label,
        " is not a mapping. Write `criteria` as a list of criterion objects, ",
        "each with `name`, `type` and `implementation`.",
        call. = FALSE
      )
    }
    label <- paste0(label, " '", ic[["name"]] %||% "unnamed", "'")

    ic_type <- .tte_inclusion_entry_type(ic, label, "has_event")
    impl <- .tte_normalize_inclusion_impl(ic[["implementation"]], label)
    col_name <- .tte_eligible_col_name(ic_type, impl)
    if (col_name %in% col_names) {
      stop(
        label,
        " generates the eligibility column '",
        col_name,
        "', which an earlier criterion already generates. Two criteria that ",
        "share a source variable and a window are one criterion. Give them ",
        "different windows, or delete one.",
        call. = FALSE
      )
    }
    col_names <- c(col_names, col_name)
    spec[["inclusion_criteria"]][["criteria"]][[j]][["implementation"]] <- impl
  }
  return(spec)
}


#' Convert a window value to weeks
#'
#' @param window Numeric weeks, or character: "lifetime_before_baseline",
#'   "N year", "N years".
#' @return Numeric: `Inf` for lifetime_before_baseline, integer weeks otherwise.
#' @noRd
.convert_window <- function(window) {
  if (identical(window, "lifetime_before_baseline")) {
    return(Inf)
  }
  if (is.numeric(window)) {
    return(as.integer(window))
  }

  # Legacy string support
  m <- regmatches(window, regexec("^(\\d+)\\s+years?$", window))[[1]]
  if (length(m) == 2) {
    return(as.integer(m[2]) * 52L)
  }

  stop(
    "Cannot parse window: '",
    window,
    "'. Expected 'lifetime_before_baseline', numeric weeks, or 'N year(s)'.",
    call. = FALSE
  )
}
