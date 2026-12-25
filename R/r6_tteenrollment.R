# =============================================================================
# TTEEnrollment R6 class, and the two enrollment-side schema versions
# =============================================================================

.TTE_DESIGN_SCHEMA_VERSION <- 3L
.TTE_ENROLLMENT_SCHEMA_VERSION <- 10L

# =============================================================================
# TTEEnrollment: Enrollment data with design and state (R6 class)
# =============================================================================
# Object-oriented trial container with public methods for the TTE workflow.
# Enrollment (enroll), outcome prep (s5_prepare_outcome), IPCW (s6_ipcw_pp), and
# weight combination (combine_weights) are private implementation details.
# Mutating methods return invisible(self) for $-chaining.
#
# The step number in a public method name gives the execution order:
#   0.  initialize / print: construction (calls private enroll) and display
#   1.  $s1_impute_confounders(): fill missing baseline confounders
#   1b. $s1b_fill_followup_confounders(): carry follow-up confounders forward
#   2.  $s2_ipw(): inverse probability of treatment weights
#   3.  $s3_truncate_weights(): clip extreme weights
#   4.  $s4_prepare_for_analysis(): calls private s5_prepare_outcome, then
#       private s6_ipcw_pp when the estimand is "pp"
#   5.  extract / summary / table1 / weight_summary / check_version: data
#       access and diagnostics
#   6.  rates / irr / irr_by_subgroup / heterogeneity_test /
#       effect_modification_test / survival_curve / risk_difference /
#       rd_by_subgroup: estimates
#
# The standalone helpers moved to tteenrollment_combine.R. This file holds the
# fields, the private .schema_version and the active binding. Every method is
# added with $set() in another file:
#   r6_tteenrollment_init.R: initialize
#   r6_tteenrollment_access.R: print, check_version, extract, summary, table1
#   r6_tteenrollment_enroll.R: private enroll
#   r6_tteenrollment_outcome.R: s4_prepare_for_analysis, private
#     s5_prepare_outcome
#   r6_tteenrollment_weighting.R: the weight members
#   r6_tteenrollment_estimation.R: the estimate members
#   tteenrollment_fill.R: $s1b_fill_followup_confounders()
# =============================================================================

#' TTEEnrollment class for target trial emulation
#'
#' Holds the enrollment data, design specification, and workflow state. Methods
#' modify in-place and return `invisible(self)` for `$`-chaining.
#' R6 reference semantics mean `trial$data[, := ...]` modifies the data.table
#' in-place without copy-on-write overhead.
#'
#' @param data A data.table containing the trial data.
#' @param design A [TTEDesign] object specifying column mappings.
#' @param data_level Character, either "person_week" for pre-panel data or
#'   "trial" for post-panel data. Determines which methods can be applied.
#' @param steps_completed Character vector of completed workflow steps.
#' @param active_outcome Character or NULL, the current outcome for IPCW-PP analysis.
#' @param weight_cols Character vector of weight column names created.
#' @param ratio Numeric or NULL. If provided, automatically enrolls participants
#'   (sampling comparison group and creating trial panels). Only valid for
#'   person_week data. The Baseline treatment section states the rule that
#'   decides the arm of each candidate person-trial.
#' @param seed Integer or NULL. Random seed for enrollment reproducibility.
#' @param extra_cols Character vector or NULL. Extra columns to include in
#'   trial panels during enrollment.
#'
#' @details
#' The `data_level` property controls which methods are available:
#' - `"person_week"`: Data has one row per person per time unit. Pass `ratio`
#'   to the constructor to enroll and transition to trial level.
#' - `"trial"`: Data has been expanded to trial panels, one row per
#'   person-trial interval. Methods
#'   `$s2_ipw()`, `$s4_prepare_for_analysis()`, and `$s3_truncate_weights()` require this level.
#'
#' Enrollment (the comparator draw + panel expansion) transitions data from "person_week"
#' to "trial" level and is triggered by passing `ratio` to the constructor.
#'
#' @section Baseline treatment:
#' The input is a person-week skeleton, so eligibility and treatment status are
#' assessed weekly. `period_width` groups consecutive weeks into enrollment
#' periods, and each enrollment period opens one trial.
#'
#' swereg reads only the weeks of an enrollment period that are eligible and
#' hold `TRUE` or `FALSE` in the treatment column. It drops every other week of
#' the enrollment period first, and then applies three rules.
#' \itemize{
#'   \item A person is an initiator when at least one week it reads holds
#'     `TRUE`.
#'   \item A person is a comparator when every week it reads holds `FALSE`.
#'   \item A candidate person-trial with no such week is ineligible, and
#'     enters neither arm.
#' }
#'
#' The drop comes first, so an `NA` week does not stop a comparator
#' classification. An enrollment period of `FALSE`, `NA`, `FALSE`, `FALSE`
#' gives a comparator.
#'
#' Follow-up starts at time zero, which the interval convention section below
#' defines. The panel therefore starts one follow-up interval after the
#' enrollment period, and the enrollment period carries no follow-up.
#' `enrollment_period_id` names the trial and `period_id` names the calendar
#' period of the follow-up interval.
#'
#' Each confounder reaches the panel twice. The `.tte_entry__<v>` column holds
#' its value at the recruiting week, and `<v>` holds the time-updated value of
#' the row. `$s2_ipw()` and `$table1()` read the entry column. A row covers one
#' follow-up interval of `period_width` weeks, and it ends earlier where a
#' confounder changes. So `<v>` holds in every week of its row. The rows of one
#' interval share `period_id` and `trial_week`.
#' `$s1b_fill_followup_confounders()` fills a missing `<v>` from the last
#' observed value of the same person-trial. See
#' `vignette("tte-methodology")`, section 1.8.7, for the full rule and
#' `vignette("tte-nomenclature")` for the trade-off between bias and statistical
#' power.
#'
#' @section Weeks without a record:
#' With `observed_var` in the design, follow-up stops at the first week in which the
#' person is not observed. A person of `enrolled_ids` who is not observed at time
#' zero has no follow-up.
#'
#' Without `observed_var`, swereg does not know why a week is absent. Follow-up
#' goes on to the last record of the person. A week without a record then takes the
#' last observed value of each confounder, from the recruiting week on. An interval
#' without any record between time zero and the last record gets a row too. It holds
#' no outcome and no death, and its treatment is that of the last record before it.
#' So `tstart` always counts the calendar weeks from time zero.
#'
#' `enrolled_ids` can lack `recruit_week_index`. The panel then has no
#' `.tte_entry__<v>` column, and values are carried forward from the first week of
#' the enrollment period. Each row then holds the carried value from the start,
#' because the fill needs that column. The model of a deviation at time zero reads the last value
#' before time zero, and never a follow-up value. When that value is missing,
#' `$s4_prepare_for_analysis()` stops if the model is needed, as for each missing
#' confounder. `$s2_ipw()` and `$table1()` read the first row of the panel then, so
#' supply `recruit_week_index`.
#'
#' A panel that swereg did not enroll keeps its rows as they are. Without the
#' snapshot columns, each baseline model reads its first row.
#'
#' @section Reserved names:
#' swereg writes these columns, so no column of the study MAY have one of these
#' names: `isoyearweek` (apart from the ISO week itself), `period_id`,
#' `enrollment_period_id`, `recruit_week_index`,
#' `candidate_treatment`, `baseline_tx`, `trial_week`, `tstart`, `tstop` and
#' `person_weeks`. Every name that starts with `.tte_` is reserved too.
#'
#' @inheritSection TTEDesign The interval convention
#'
#' @section Methods:
#' **Mutating (return `invisible(self)` for chaining, step-numbered for execution order):**
#' \describe{
#'   \item{`$s1_impute_confounders(confounder_vars, seed)`}{Step 1: Impute missing confounders}
#'   \item{`$s1b_fill_followup_confounders()`}{Step 1b: Carry the last observed confounder value forward through follow-up}
#'   \item{`$s2_ipw(stabilize)`}{Step 2: Calculate inverse probability of treatment weights}
#'   \item{`$s3_truncate_weights(weight_cols, lower, upper, suffix)`}{Step 3: Truncate extreme weights}
#'   \item{`$s4_prepare_for_analysis(outcome, follow_up, ...)`}{Step 4: Prepare outcome data and calculate IPCW-PP in one step}
#' }
#'
#' **Non-mutating (return data):**
#' \describe{
#'   \item{`$extract()`}{Return the data.table}
#'   \item{`$summary(pretty)`}{Return summary statistics}
#'   \item{`$weight_summary()`}{Print weight distribution diagnostics}
#'   \item{`$table1(ipw_col)`}{Generate baseline characteristics table}
#'   \item{`$rates(weight_col)`}{Calculate events, person-years, and rates}
#'   \item{`$irr(weight_col)`}{Fit Poisson models and extract IRR}
#'   \item{`$survival_curve(weight_col, save_path, title)`}{Weighted risk of the outcome over follow-up, with death as a competing event (ITT via baseline IPW, or PP via a time-varying `analysis_weight_pp_trunc`)}
#'   \item{`$risk_difference(weight_col, n_boot, seed, conf_level)`}{Risks, signed risk difference and risk ratio at each distinct stop time, with percentile bootstrap intervals resampled at the person level}
#' }
#'
#' **Active bindings:**
#' \describe{
#'   \item{`$enrollment_stage`}{Derived lifecycle stage: `"pre_enrollment"`, `"enrolled"`, or `"analysis_ready"`}
#' }
#'
#' @examples
#' \dontrun{
#' design <- TTEDesign$new(
#'   person_id_var = "id",
#'   treatment_var = "intervention",
#'   outcome_vars = "death",
#'   confounder_vars = c("age", "sex"),
#'   follow_up_time = 52L,
#'   eligible_var = "eligible"
#' )
#'
#' # Enroll via constructor (by enrollment period), then $-chain
#' enrollment <- TTEEnrollment$new(my_skeleton, design,
#'   ratio = 2, seed = 4, extra_cols = "isoyearweek"
#' )
#' enrollment$
#'   s2_ipw()$
#'   s4_prepare_for_analysis(outcome = "death", estimate_ipcw_pp_with_gam = TRUE)
#' }
#'
#' @family tte_classes
#' @seealso [TTEDesign] for design class.
#'   `vignette("tte-nomenclature")` for the enrollment period vocabulary.
#' @export
TTEEnrollment <- R6::R6Class(
  "TTEEnrollment",
  public = list(
    #' @field data A data.table with trial data.
    data = NULL,
    #' @field design A TTEDesign R6 object.
    design = NULL,
    #' @field data_level Character, "person_week" or "trial".
    data_level = "trial",
    #' @field steps_completed Character vector of completed workflow steps.
    steps_completed = character(),
    #' @field active_outcome Character or NULL, current outcome for IPCW-PP.
    active_outcome = NULL,
    #' @field weight_cols Character vector of weight column names.
    weight_cols = character(),
    #' @field estimand Character or NULL. Set to "pp" or "itt" once an analysis
    #'   dataset is prepared; governs which weights are valid in `$irr()`.
    #'   NULL (legacy / unprepared) is treated as per-protocol.
    estimand = NULL,
    #' @field landmark_attrition A data.table or NULL. It reports why the
    #'   time-zero qualification dropped each candidate person-trial, by
    #'   criterion and by arm. Its columns are `enrollment_period_id`,
    #'   `criterion`, `n_persons`, `n_person_trials`, `n_intervention` and
    #'   `n_comparator`. The row with `enrollment_period_id = NA` covers the
    #'   whole cohort. The three criteria are `landmark_candidates`,
    #'   `landmark_observed` and `landmark_event_free`, and each count is
    #'   cumulative. `landmark_event_free` keeps a candidate with no outcome
    #'   inside its enrollment period. An earlier outcome does not drop it
    #'   there. It stays `NULL`
    #'   when the design declares no `observed_var`, and when the caller
    #'   supplies `enrolled_ids` from the two-pass pipeline.
    landmark_attrition = NULL,
    #' @field confounders_before_time_zero A data.table or NULL. It holds one row
    #'   for each enrolled person-trial: the identifier, and each confounder in
    #'   the last week before time zero. A missing value takes the last observed
    #'   value from the recruiting week on. The model of a deviation at time zero
    #'   reads it, and the recruiting week where the value is missing. It is `NULL`
    #'   on a panel that swereg did not enroll. The model then reads the recruiting
    #'   week, or the first row without a snapshot.
    confounders_before_time_zero = NULL,
    #' @field split_report A data.table or NULL. It has one row for each
    #'   confounder, and it counts the panel rows at enrollment. `rows_before`
    #'   is the number of follow-up intervals, and `rows_after` the number of
    #'   rows after all splits. `rows_split` counts the intervals in which the
    #'   confounder changes, and `splits` its changes inside an interval. Two
    #'   confounders that change in the same week share one split, and each counts
    #'   it. It is `NULL` on a panel that swereg did not enroll.
    split_report = NULL,
    #' @field fill_summary A data.table or NULL. It holds the table
    #'   [tteenrollment_fill_summary()] returns, which reports what
    #'   `$s1b_fill_followup_confounders()` filled in each confounder column.
    #'   It stays `NULL` until a caller assigns it.
    fill_summary = NULL,
    #' @field ps_fit A data.table or NULL. It holds one row of diagnostics
    #'   from the propensity model `$s2_ipw()` fits: `n_fit`, `rank`,
    #'   `converged`, `n_boundary`, `n_dropped_na_snapshot` and `period_term`.
    #'   `period_term` is the term for the enrollment period in that model, and
    #'   `""` for none. It stays `NULL` until `$s2_ipw()` runs.
    ps_fit = NULL,
    #' @field period_balance A data.table or NULL. It holds the balance of the
    #'   enrollment period between the arms, in one row with the columns
    #'   `unweighted`, `ipw` and `ipw_trunc`. Each value is the larger absolute
    #'   standardised mean difference of `enrollment_period_id` and of its
    #'   square, centred on the mean period of the person-trials. The square
    #'   shows a difference in spread between arms with the same mean. s1 computes it from the final weights, after the last
    #'   truncation. It stays `NULL` on an enrollment that s1 did not build.
    period_balance = NULL,
    #' @field ipcw_formulas A list or NULL. It records the three censoring
    #'   models of each stratum, keyed by the stratum label, such as
    #'   `"the intervention arm"`. Each stratum holds one element per cause:
    #'   `loss`, `deviation` and `time_zero`. A fitted cause is
    #'   `list(fitted = TRUE, denominator = , numerator = )`, which holds the
    #'   two formulas. A cause that fits no model is
    #'   `list(fitted = FALSE, reason = )`, and its factor is 1. It stays
    #'   `NULL` until the per-protocol censoring weights are estimated.
    ipcw_formulas = NULL,
    #' @field time_zero_deviation A data.table or NULL. `s5_prepare_outcome()`
    #'   writes it for the per-protocol estimand. It holds one row for each
    #'   person-trial with a known arm whose follow-up no other stop ends at
    #'   time zero. Its columns are the identifier, the
    #'   arm, `enrollment_period_id` when the panel has it, each confounder in
    #'   the last week before time zero, and `deviation_time_zero`. That column is 1 when a deviation stops
    #'   follow-up at time zero, so the person-trial keeps no row. The
    #'   time-zero censoring model fits on this table. It is `NULL` for the
    #'   intention-to-treat estimand.
    time_zero_deviation = NULL,
    #' @field swereg_version_s2 Character or NULL. It holds the swereg
    #'   version that ran s2 on this object. s3 calls the methods of this
    #'   object, so that version's estimators compute its results. It stays
    #'   `NULL` until s2 writes the analysis file.
    swereg_version_s2 = NULL,
    #' @field ipcw_pp_options A list or NULL. It holds the two settings that
    #'   s2 passed to the per-protocol censoring models of this object:
    #'   `estimate_ipcw_pp_with_gam` and
    #'   `estimate_ipcw_pp_separately_by_treatment`. Item 6h of the TARGET
    #'   checklist states them. It stays `NULL` on an intention-to-treat
    #'   object, and until s2 writes a per-protocol analysis file.
    ipcw_pp_options = NULL
    # =========================================================================
    # Mutating methods — ordered by workflow execution sequence
    # =========================================================================
    # Other files add every method with $set(), and the header of this file
    # names them. This comment stays in the class body, because
    # test-validation-estimator-hash.R edits it.
  ),

  private = list(
    .schema_version = NULL
  ),

  active = list(
    #' @field enrollment_stage Derived lifecycle stage (read-only).
    #' Returns `"pre_enrollment"` when `data_level == "person_week"`,
    #' `"analysis_ready"` when `s5_prepare_outcome` has been run,
    #' or `"enrolled"` otherwise.
    enrollment_stage = function() {
      if (self$data_level == "person_week") {
        return("pre_enrollment")
      }
      if ("prepare_outcome" %in% self$steps_completed) {
        return("analysis_ready")
      }
      return("enrolled")
    }
  )
)
