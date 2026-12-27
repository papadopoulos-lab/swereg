# These TTEPlan methods read the results that Loop 3 stored. One of them
# recomputes the baseline tables in process.

#' @include r6_tteplan.R
#' @description Print a diagnostic summary of stored results.
#'
#' Shows one row per ETT with enrollment, event count, and the status of the
#' stored rate ratio, rates and risk difference. All three are those of the
#' per-protocol estimand with truncated weights.
#'
#' This method reads `self$results_ett` directly, and it is the one
#' DIAGNOSTIC exception to the rule that every consumer reads an accessor.
#' A tool that reports ABSENCE cannot read through an interface that hides
#' absence. The accessors report a missing slot and a skipped slot the same
#' way, as absent rows or as `NA`. They expose no skip envelope and no
#' failure reason. This method prints exactly three states. `"NULL"` names
#' a slot the plan does not hold. `"SKIP: <reason>"` names a worker that
#' failed. `"OK"` names a stored result.
#'
#' It reports on the CACHE and never on a number. A caller that wants the
#' numbers calls `$get_estimates()`. A feasibility-horizon ETT gets no row,
#' as in `$get_estimates()`.
TTEPlan$set("public", "results_summary", function() {
  return(.plan_results_summary(self))
})

#' @description Every stored effect estimate, as one flat table.
#'
#' One row per emulated trial, estimand and weighting.
#'
#' `estimand` and `weights` are two columns, not one. `estimand` reads
#' `"pp"` or `"itt"`. `weights` reads `"truncated"` or `"untruncated"` and
#' names the weight of the estimate. Four combinations occur: each estimand
#' with each weight. The intention-to-treat estimates use the baseline
#' inverse-probability weight, `ipw_trunc` truncated and `ipw` untruncated.
#'
#' Four rows per emulated trial is an UPPER BOUND, not a promise. A
#' combination gets a row when the plan holds at least one of its rates,
#' incidence rate ratio and risk-difference slots. A combination the plan
#' holds nothing for gets no row. So a complete 540-trial grid returns 2,160
#' rows, and a partial one returns fewer. A result that swereg 27.3.14 or
#' earlier stored has no intention-to-treat untruncated row.
#'
#' The method computes nothing. It reads `plan$results_ett`, and it joins
#' the labels from `plan$ett` and `plan$spec`. A slot the plan does not
#' carry gives `NA` in that slot's columns. The method MUST NOT fill the
#' gap from a neighbouring slot.
#'
#' `irr_estimable` is READ, not decided. `$s3_analyze()` decides it beside
#' the ratio and stores it. A result stored before that column existed gives
#' `NA`, and the method MUST NOT apply the rule to fill the gap.
#'
#' Every number is a bare number. `irr_pvalue` is a probability, not
#' `"<0.001"`. `rd` is a proportion, not a rate per 10,000. The consumer
#' formats it.
#'
#' Six sibling methods return the other stored results in the same shape:
#' `$get_curves()`, `$get_baselines()`, `$get_attrition()`,
#' `$get_matching()`, `$get_subgroups()` and `$get_horizon_windows()`. Each
#' takes no argument, and each computes nothing.
#'
#' A horizon-only ETT gets no row from this method,
#' `$get_curves()`, `$get_subgroups()` or `$get_horizon_windows()`. The spec
#' key `feasibility_follow_up_weeks` adds one, and a follow-up that is not a
#' whole number of years adds one at its next whole year. s3
#' stores its two horizon records and no estimate. The Minimum events sheets
#' of `$export_tables()` are the only output that shows its decision.
#'
#' `horizon_reportable_weeks` and `horizon_status` READ the decision of the
#' minimum-events rule that `$s3_analyze()` stored for the estimand. Both
#' weightings of an estimand share one decision. A
#' `horizon_status` that starts with `"below minimum-events rule"` marks a
#' withheld estimand. Its ratios, risk difference and number needed to treat are
#' `NA`, and `interval_status` and `rr_status` hold the same text. The risks and
#' the risk difference for death stay, because the rule judges the outcome only. A result stored before the
#' rule gives `NA` in both columns.
#'
#' An ETT of an enrollment that sets `minimum_events_rule_exempt: true` has
#' the `horizon_status` `"exempt from minimum-events rule"`. Its estimates
#' are reported, and `horizon_reportable_weeks` is its follow-up, whatever
#' the rule decided. `$get_horizon_windows()` keeps the computed decision.
#'
#' The number needed to treat carries its interval. `nnt` is the point
#' estimate, and `nnt_lo` and `nnt_hi` are the bounds `$s3_analyze()`
#' stored. Both bounds are `NA` where `interval_status` reads
#' `"spans null"`, because the reciprocal of an interval that contains zero
#' is not an interval. A consumer MUST NOT invert `rd_lo` and `rd_hi`
#' itself, and MUST NOT print `nnt` alone where the bounds are missing.
#'
#' `n_trials_int` and `n_trials_cmp` count the person-trials of each arm in
#' the analysis file of that estimand. On an intention-to-treat row they are
#' the intention-to-treat analysis set, which the CONSORT flow reads.
#' `n_trials_deviated_time_zero_int` and `n_trials_deviated_time_zero_cmp`
#' count the person-trials of each arm that a deviation at time zero removed
#' from the per-protocol analysis file. They are `NA` on an
#' intention-to-treat row and on a result stored before 27.3.17.
#'
#' The last twelve columns hold the risks at the end of follow-up, with death as
#' a competing event. `risk_int` and `risk_cmp` are the risks of the outcome, and
#' `rd` is `risk_int - risk_cmp`. `rr`, `rr_lo` and `rr_hi` are the risk ratio
#' and its interval. `rr_status` is `"ok"` or says why a value is missing.
#' `risk_death_int` and `risk_death_cmp` are the risks of death without the
#' outcome. `rd_death`, `rd_death_lo` and `rd_death_hi` are their difference and
#' its interval, and `rd_death_status` reads as `interval_status` does. All
#' intervals come from the same bootstrap replicates. A result stored before
#' these columns existed gives `NA`.
#'
#' @return A data.table with 63 columns. The identifiers come first, then
#'   the weighted counts and the person-trials of each arm. The incidence rate
#'   ratio follows, then the risk difference and the number needed to treat.
#'   `n_boot`, `seed` and `conf_level` record what produced the
#'   risk-difference interval.
TTEPlan$set("public", "get_estimates", function() {
  return(.acc_estimates(self))
})

#' @description Every stored risk curve, as one flat table.
#'
#' One row per emulated trial, estimand, weighting, arm and stop time.
#' `follow_up_interval` holds the stop time, in weeks from time zero, of the
#' rows the curve was evaluated at.
#' `$s3_analyze()` stores one wide curve per estimand and weight, with
#' the columns of each arm side by side. Each estimand has two curves. Per-protocol
#' stores them under `rd_curve_pp_trunc` and `rd_curve_pp`, and
#' intention-to-treat under `rd_curve_itt` and `rd_curve_itt_untrunc`. This
#' method returns one row per arm instead.
#'
#' `risk` is the risk of the outcome, with death as a competing event.
#' `risk_death` is the risk of death without the outcome. The share alive without
#' the outcome is `1 - risk - risk_death`. `surv` is `1 - risk`. It counts people
#' who died without the outcome, so it is not survival.
#'
#' The table carries the numbers at risk beside the risks. `n_persons_at_risk` is
#' an unweighted count of distinct people, per arm per stop time.
#' `$s3_analyze()` stores it and this method melts it. A risk table reports
#' people, so it cannot be derived from `risk`, which is a weighted probability.
#'
#' A curve stored before a column existed gives `NA` in it. A consumer that
#' draws a risk table MUST check for missing values first. It MUST refuse to
#' draw. A row of missing counts looks like a drawn risk table.
#'
#' @return A data.table with columns `ett_id`, `estimand`, `weights`,
#'   `arm`, `follow_up_interval`, `surv`, `n_persons_at_risk`, `risk` and
#'   `risk_death`.
TTEPlan$set("public", "get_curves", function() {
  return(.acc_curves(self))
})

#' @description Every stored baseline panel, as one flat table.
#'
#' One row per enrollment, panel and table row. Three columns identify the
#' panel. `imputation` reads `"raw"` or `"imputed"`. `weighting` reads
#' `"none"`, `"ipw"` or `"ipw_trunc"`. `variant` reads `"main"` or
#' `"supplementary"`. Five combinations occur.
#'
#' The `"raw"` panel needs a separate pre-imputation file. The table holds
#' no `"raw"` rows when the plan holds no such panel. The method MUST NOT
#' present another panel under that name.
#'
#' `overall`, `comparator` and `intervention` are display strings, such as
#' `"12.3 (4.5)"` or `"120 (8.1%)"`. The producer stores them that way.
#' `smd_numeric` is the unrounded standardized mean difference.
#'
#' `variable` repeats on every row of its block. The stored panel prints
#' the name once and indents its levels under it, so `variable` is blank
#' there. A renderer that wants that indent MUST blank the repeat itself.
#'
#' `n_baseline` counts the person-trials of the per-protocol analysis set.
#' A person-trial that deviates from its assigned strategy at time zero has
#' no per-protocol follow-up, so `n_baseline` does not count it. The
#' intention-to-treat analysis keeps it, and the time-zero censoring factor
#' `ipcw_pp_time_zero` is fitted on it. The CONSORT diagram shows these
#' person-trials in a censoring box above the per-protocol analysis set. It
#' counts them as the intention-to-treat set of `$get_estimates()` minus
#' `n_baseline`.
#'
#' @return A data.table. `n_baseline`, `n_baseline_intervention` and
#'   `n_baseline_comparator` repeat that enrollment's counts on every row.
TTEPlan$set("public", "get_baselines", function() {
  return(.acc_baselines(self))
})

#' @description The stored protocol adherence counts, as one flat table.
#'
#' One row per enrollment, arm and week. `n_observed` counts the
#' person-trials of the arm still under observation at the week, which is
#' the intention-to-treat count. `n_on_protocol` counts those of them still
#' on protocol, which is the per-protocol count. `share` is
#' `n_on_protocol / n_observed`, and it is `NA` when `n_observed` is 0.
#'
#' `$s3_analyze()` and `$recompute_baselines()` store the counts. They
#' compute them from the raw enrollment file, before any outcome. The counts
#' are unweighted. The weeks run from 1 to the last follow-up week of the
#' raw panel, so they MAY pass the longest reported follow-up.
#'
#' An enrollment whose stored result holds no table gets no row. That is the
#' case when the raw file was absent, or when the raw panel lacks a boundary
#' column the count needs.
#'
#' @return A data.table with columns `enrollment_id`, `arm`, `week`,
#'   `n_observed`, `n_on_protocol` and `share`. `arm` reads `"intervention"`
#'   or `"comparator"`.
TTEPlan$set("public", "get_adherence", function() {
  return(.acc_adherence(self))
})

#' @description The stored eligibility cascade, as one flat table.
#'
#' One row per enrollment and stored row, in pipeline order. Counts are
#' remaining-after-step.
#'
#' `$s1_generate_enrollments_and_ipw()` stores one row per trial and
#' criterion, plus ONE GLOBAL ROW per criterion. The global row carries the
#' true overall count of distinct people. This method returns EVERY STORED
#' ROW. `enrollment_period_id` is `NA` on a global row and the trial on a
#' per-trial row, so the caller filters on that column.
#'
#' The method returns the stored rows and nothing else. It does not sum the
#' per-trial rows. It does not create a global row for a criterion that has
#' none. A criterion with per-trial rows and no global row therefore yields
#' per-trial rows and no global row.
#'
#' Collapsing to one row per criterion is a RENDERER's decision, and
#' `.attrition_overall()` makes it. That renderer reads the global rows and
#' nothing else. It returns NULL when one criterion carries no global row,
#' and the enrollment then gets no attrition sheet and no CONSORT diagram.
#' This method makes no such decision. It returns every stored row, and the
#' renderer needs the per-trial rows to see a criterion that has only
#' those.
#'
#' `step_order` is the position of the criterion in stored order, so every
#' row of one criterion carries the same value.
#'
#' The table holds the ELIGIBILITY CASCADE only. It holds no comparator-draw step
#' and no analysis step, because `$s1_generate_enrollments_and_ipw()` stores
#' neither as a step. `.build_cohort_flow()` builds those two rows and
#' derives the per-step change columns. Building a row is a renderer's job,
#' so this method calls that builder nowhere.
#'
#' The table carries no step KIND, because nothing stores one. The first
#' stored criterion is the cohort start and every later one is an exclusion.
#' A consumer labels them from `step_order`, and this method decides
#' nothing.
#'
#' @return A data.table with columns `enrollment_id`, `enrollment_period_id`,
#'   `step_order`, `step_name`, `n_persons`, `n_person_trials`,
#'   `n_arm_intervention` and `n_arm_comparator`.
TTEPlan$set("public", "get_attrition", function() {
  return(.acc_attrition(self))
})

#' @description The stored comparator-draw counts, as one flat table.
#'
#' One row per enrollment and trial.
#' `$s1_generate_enrollments_and_ipw()` stores it that way.
#' `n_intervention_total` and `n_comparator_total` count every person-trial
#' that was eligible for an arm. `n_intervention_enrolled` and
#' `n_comparator_enrolled` count the person-trials the draw took. The
#' per-protocol `n_baseline` of `$get_baselines()` is smaller by two groups.
#' The person-trials that deviate from the assigned strategy at time zero stay
#' in the intention-to-treat analysis. A trial that enters at or after the
#' administrative end of follow-up is in neither analysis. The CONSORT diagram
#' shows each group as its own step.
#'
#' This is a SIXTH method rather than four more columns on
#' `$get_attrition()`. The comparator-draw table has one row per enrollment and
#' trial. The attrition table has one row per enrollment, trial and
#' criterion. Joining them would repeat one comparator-draw count on every
#' criterion row, and report a grain that neither producer stored.
#'
#' The method computes nothing. It does not sum across trials, and it
#' derives no enrolment ratio. `.build_cohort_flow()` sums the enrolled
#' counts to build its comparator-draw step, and that sum is a renderer's.
#'
#' An enrollment that stored no comparator-draw table gets NO ROW.
#'
#' @return A data.table with columns `enrollment_id`, `enrollment_period_id`,
#'   `n_intervention_total`, `n_comparator_total`,
#'   `n_intervention_enrolled` and `n_comparator_enrolled`.
TTEPlan$set("public", "get_matching", function() {
  return(.acc_matching(self))
})

#' @description Every stored stratified estimate, as one flat table.
#'
#' The column `measure` separates two families of rows. `"irr"` marks the rate
#' ratios, which come first. `"rd"` marks the risk differences of
#' `$rd_by_subgroup()`. Each family has one row per emulated trial, estimand,
#' weighting, subgroup variable and subgroup level. In the `"irr"` rows,
#' `subgroup_level` reads `"all"` on the whole-cohort row, and the level label on
#' every other row. The `"rd"` rows have no `"all"` row. The columns of the other
#' family are `NA`.
#'
#' `subgroup_var` is part of the KEY, not a label. One emulated trial MAY
#' carry several subgroup variables, and each one has its own `"all"` row.
#'
#' TWO p-values, and they answer different questions.
#' \itemize{
#'   \item `irr_pvalue` is the stratum's own p-value. Is this stratum's rate
#'     ratio distinguishable from the null?
#'   \item `em_pvalue` is the interaction test. Do the strata differ from
#'     each other?
#' }
#' A consumer that renders one where the other belongs reports a different
#' finding. The two never share a name.
#'
#' `em_pvalue`, `ratio_of_irrs`, `ratio_lo` and `ratio_hi` come from the
#' interaction test that `$s3_analyze()` stores. Each is one number for the
#' whole stratified result, so each repeats on every row of that result. A
#' renderer that wants them once shows them on the `"all"` row.
#'
#' `ratio_of_irrs` is the ratio of the two stratum rate ratios. It is `NA`
#' unless the subgroup variable has exactly two levels.
#'
#' The method reads the UNION of two stored families. `$s3_analyze()`
#' dispatches the stratified rate ratios and the interaction test as
#' separate work items, in separate subprocesses, so either can fail alone.
#' Four states occur.
#' \itemize{
#'   \item Both stored. Full rows.
#'   \item Stratified only. One row per stored level, with all four
#'     interaction columns `NA`.
#'   \item Interaction only. ONE row, with `subgroup_level` reading `"all"`
#'     and the four stratum columns `NA`. No stored table names the levels,
#'     so the method MUST NOT invent a stratum row.
#'   \item Neither stored. No rows, even when the specification names the
#'     variable.
#' }
#' A skipped stratified result reads as absent.
#'
#' `$s3_analyze()` judges each subgroup level by the minimum-events rule on
#' its own, with its own pooled rate. A level that fails has `NA` in `irr`,
#' `irr_lo`, `irr_hi` and `irr_pvalue`. When any level fails, the four
#' interaction columns are `NA` on every row of that result. The `"all"` row
#' follows the rule of the whole emulated trial only.
#'
#' `horizon_status` is the status of the rule. A level row carries the
#' status of its own level. The `"all"` row carries the status of the
#' interaction test, which is one of these:
#' \itemize{
#'   \item the status of the whole trial, when the trial is withheld;
#'   \item a status that starts with "below minimum-events rule" and names
#'     the failing levels, when a level fails;
#'   \item "all windows pass", when no level fails;
#'   \item "exempt from minimum-events rule", when the enrollment is exempt.
#' }
#'
#' The method stops when a stored result holds no per-level decision, as a
#' result from before the per-level rule does. Rerun `$s3_analyze()`.
#'
#' Coverage. Study 002 runs no stratified analysis, so this method is
#' tested against a fixture. Other studies in the fleet do configure
#' subgroups, so treat the schema as production.
#'
#' The `"rd"` rows hold the numbers that `$rd_by_subgroup()` describes, at the end
#' of follow-up. `em_rd_statistic`, `em_rd_df`, `em_rd_pvalue` and `em_rd_status`
#' are the Wald test of the risk differences, on the additive scale. They repeat
#' on every row of a result. A level that fails the minimum-events rule has no
#' risk, no risk difference, no risk ratio and no contrast, and its statuses say
#' so. The test is then withheld. The persons, the events and the balance stay.
#'
#' @return A data.table with 48 columns. The first 15 are `ett_id`, `estimand`,
#'   `weights`, `subgroup_var`, `subgroup_level`, `strata_stored`, `irr`,
#'   `irr_lo`, `irr_hi`, `irr_pvalue`, `em_pvalue`, `ratio_of_irrs`, `ratio_lo`,
#'   `ratio_hi` and `horizon_status`. Then come `measure`, `persons_int`,
#'   `persons_cmp`, `events_int`, `events_cmp`, `risk_int`, `risk_cmp`, `rd`,
#'   `rd_lo`, `rd_hi`, `interval_status`, `rr`, `rr_lo`, `rr_hi`, `rr_status`,
#'   `rd_diff`, `rd_diff_lo`, `rd_diff_hi`, `rd_diff_status`, `rr_ratio`,
#'   `rr_ratio_lo`, `rr_ratio_hi`, `rr_ratio_status`, `em_rd_statistic`,
#'   `em_rd_df`, `em_rd_pvalue`, `em_rd_status`, `smd_max`, `smd_max_variable`,
#'   `person_trials_missing`, `n_boot`, `seed` and `conf_level`.
TTEPlan$set("public", "get_subgroups", function() {
  return(.acc_subgroups(self))
})

#' @description Every stored window of the minimum-events rule, as one flat
#' table.
#'
#' One row per emulated trial, estimand, follow-up window and arm. A window
#' is 52 weeks wide, and the last window ends at the follow-up of the ETT.
#' `py_weighted` and `events_weighted` are the weighted person-years and
#' events of the arm in the window. `rate_pooled` is the weighted events of
#' both arms over the weighted person-years of both arms. `events_expected`
#' is `rate_pooled` times `py_weighted`, the expected events under the null.
#' `pass` is the decision of the window: both arms reach
#' `min_expected_events_per_arm_per_year`.
#'
#' Each row repeats the record it came from: `weight_col`,
#' `min_expected_events_per_arm_per_year`, `horizon_reportable_weeks` and
#' `horizon_status`.
#' The method computes nothing. A result stored before the rule gives no
#' rows.
#'
#' The table is the diagnostic of the rule. For an ETT of an enrollment that
#' sets `minimum_events_rule_exempt: true`, `pass` and
#' `horizon_reportable_weeks` still hold the computed decision, and
#' `horizon_status` reads `"exempt from minimum-events rule"`. The rule
#' withholds none of its estimates. `$get_estimates()` gives the reporting
#' horizon, which is then the follow-up of the ETT.
#'
#' A feasibility-horizon ETT gets no row. Its decision shows only in the
#' Minimum events sheets.
#'
#' @return A data.table with columns `ett_id`, `estimand`, `weight_col`,
#'   `min_expected_events_per_arm_per_year`, `window_lo`, `window_hi`, `arm`,
#'   `py_weighted`, `events_weighted`, `rate_pooled`, `events_expected`, `pass`,
#'   `horizon_reportable_weeks` and `horizon_status`.
TTEPlan$set("public", "get_horizon_windows", function() {
  return(.acc_horizon_windows(self))
})

#' @description The target trial protocol table of one emulated trial.
#'
#' The table has seven rows, one per protocol component in the order of
#' Dickerman et al., Table S1. Its three columns are
#' `Protocol component`, `Target trial specification` and
#' `Target trial emulation`.
#'
#' It is the table that the "Target trial protocol" sheet of
#' `$export_tables()` and `$excel_spec_summary()` holds, built by the same
#' two calls. The sheet adds a title row and a note row above it.
#'
#' The specification column holds the clinical fields of the spec and the
#' prose under `target_trial`. The emulation column states the rules of the
#' `implementation` blocks. In it, each variable, criterion and exposure
#' level shows as its `name` or arm label in the spec. A variable that the
#' spec does not name shows as its column name.
#'
#' The method reads `plan$spec` and `plan$ett`, and the rare-condition
#' decision when the plan holds one. It reads no s2 or s3 result, so it
#' works from s0 on.
#'
#' @param ett_id Character(1), the emulated trial the table documents.
#'   `NULL` takes the first ETT in the grid. A feasibility-horizon ETT is
#'   not in the grid this method reads, so its id stops as an unknown id.
#' @return A data.table with 7 rows and 3 character columns.
TTEPlan$set("public", "get_protocol_table", function(ett_id = NULL) {
  return(.build_protocol_table(self$spec, .protocol_context(self, ett_id)))
})

#' @description Recompute baseline characteristic tables in-process.
#'
#' Reads each enrollment's smallest analysis file (and the raw file when
#' present) from disk and re-runs the new `swereg_table1` engine. The file
#' is one of a reported ETT, never one of a feasibility-horizon ETT. Used to
#' refresh stale results after upgrading swereg, without re-running the
#' full `$s3_analyze()` pipeline.
#'
#' This is a PRODUCER, and the read is s3's. It calls
#' `.s3_enrollment_worker()`, the same worker `$s3_analyze()` calls, and it
#' stores what the worker returns. No renderer in the export path opens an
#' analysis file.
#'
#' The method skips an enrollment whose cached panels are current and whose
#' result holds the name `adherence`. The panel rule is
#' `.baseline_panel_is_stale()`, the one `$export_tables()` uses. Each
#' present panel MUST be a `swereg_table1` and MUST carry `smd_numeric`. A
#' result holding no panel at all is not stale. A result without the name
#' `adherence` is recomputed, also when its panels are current. A stored
#' `adherence = NULL` holds the name, so it causes no recompute.
#' `enrollment_ids` names which enrollments to consider, and the same rules
#' then decide each one.
#'
#' `force = TRUE` skips the staleness test and recomputes every named
#' enrollment. It changes nothing else. The method still reads the stored
#' result, and it still carries forward every field the worker does not
#' return. Use it when the worker changed and the panel schema did not.
#'
#' The method reports on one line how many enrollments it recomputed and how
#' many it skipped. The method warns when an enrollment it decides to
#' recompute has no analysis file on disk. That enrollment counts as neither.
#' A skipped enrollment never reaches that check, so a current enrollment
#' raises no warning about a missing file.
#'
#' The method stops when an ETT of a named enrollment does not carry the s2
#' stamp of the current s1 run, as `$s3_analyze()` does. Its analysis files
#' then do not come from the current s1 run. A recomputed panel takes the s1
#' and s2 run stamps of the analysis file it reads.
#'
#' `$export_tables()` calls this method on its own when a stored panel is
#' stale. It also calls it when a stored result holds no name `adherence`
#' and the raw file of that enrollment is in the output directory. Call it
#' yourself when you want the refresh to be a visible step.
#' The lazy path costs minutes. Whether it runs at all depends on what a
#' cached plan happens to hold.
#'
#' @param output_dir Optional directory holding the `.qs2` files. Defaults
#'   to `self$output_dir`.
#' @param enrollment_ids Optional character vector. If NULL, refreshes
#'   every enrollment in `self$results_enrollment`.
#' @param force Logical. `TRUE` skips the staleness test and recomputes every
#'   named enrollment. It still carries forward every field the worker does
#'   not return. Defaults to `FALSE`.
#' @return `invisible(self)`.
TTEPlan$set(
  "public",
  "recompute_baselines",
  function(output_dir = NULL, enrollment_ids = NULL, force = FALSE) {
    output_dir <- .rb_output_dir(self, output_dir)
    if (
      is.null(self$results_enrollment) ||
        length(self$results_enrollment) == 0L
    ) {
      stop("No enrollment results to refresh.", call. = FALSE)
    }
    if (is.null(enrollment_ids)) {
      enrollment_ids <- names(self$results_enrollment)
    }
    ett <- self$ett
    # The method reads the analysis files of these ETTs. Each MUST carry the
    # s2 stamp of the current s1 run, as s3 requires.
    .tte_assert_s2_current(
      self,
      "recompute_baselines()",
      ett$ett_id[ett$enrollment_id %in% enrollment_ids]
    )
    # The file it reads is one of a reported ETT, as in `$s3_analyze()`.
    ett <- .plan_ett_reported(self)
    n_recomputed <- 0L
    n_skipped <- 0L
    for (eid in enrollment_ids) {
      prev <- self$results_enrollment[[eid]]
      # One staleness rule, and `.baseline_panel_is_stale()` is it.
      # `$export_tables()` already calls that helper before it calls this
      # method. A second rule here would disagree with the one caller that
      # documents the skip. The helper tests the SCHEMA of every present
      # panel. A values test such as "smd_numeric is wholly non-NA" would
      # recompute a valid panel forever. A fresh `swereg_table1` carries NA
      # there for N rows, sum-of-weights rows, continuation levels and
      # missing rows.
      # A result stored before the adherence table existed holds no name
      # `adherence`, and it is recomputed too. A stored `adherence = NULL`
      # is present, so it does not count. `.baseline_panel_is_stale()` stays
      # the panel rule, unchanged.
      if (.rb_panel_current(prev, force)) {
        n_skipped <- n_skipped + 1L
        next
      }
      new_result <- .rb_new_result(self, eid, prev, ett, output_dir)
      if (is.null(new_result)) {
        next
      }
      self$results_enrollment[[eid]] <- new_result
      n_recomputed <- n_recomputed + 1L
    }
    message(
      "Baseline panels: recomputed ",
      n_recomputed,
      ", skipped ",
      n_skipped,
      " already current."
    )
    return(invisible(self))
  }
)


#' The directory of the analysis files of `$recompute_baselines()`
#'
#' @param self The plan.
#' @param output_dir The argument of the method, or `NULL` for
#'   `self$output_dir`.
#' @return The directory. Stops when neither one is set.
#' @noRd
.rb_output_dir <- function(self, output_dir) {
  if (is.null(output_dir)) {
    output_dir <- self$output_dir
  }
  if (is.null(output_dir)) {
    stop("output_dir is not set. Pass it as an argument.", call. = FALSE)
  }
  return(output_dir)
}


#' Whether `$recompute_baselines()` skips the stored result of an enrollment
#'
#' The result is current when `force` is `FALSE`, its baseline panel is not
#' stale, and it holds the adherence table.
#'
#' @param prev The stored result of the enrollment, or `NULL`.
#' @param force The `force` argument of the method.
#' @return `TRUE` when the method skips the enrollment.
#' @noRd
.rb_panel_current <- function(prev, force) {
  return(
    !force &&
      !.baseline_panel_is_stale(prev) &&
      !.tte_adherence_missing(prev)
  )
}


#' The refreshed baseline result of one enrollment in `$recompute_baselines()`
#'
#' Runs the s3 enrollment worker on the smallest analysis file of the
#' enrollment. The result keeps every field of `prev` that the worker did not
#' return. It takes the stamps of this version and of the s1 and s2 runs. Its
#' `data_files` and `packages_s3` hold those of `prev` and of this worker.
#'
#' @param self The plan.
#' @param eid The enrollment id.
#' @param prev The stored result of the enrollment, or `NULL`.
#' @param ett The reported ETTs of the plan.
#' @param output_dir The directory of the analysis files.
#' @return The new result, or `NULL` when the enrollment has no reported ETT
#'   or no analysis file on disk. The second case warns.
#' @noRd
.rb_new_result <- function(self, eid, prev, ett, output_dir) {
  enr_rows <- ett[ett$enrollment_id == eid]
  if (nrow(enr_rows) == 0L) {
    return(NULL)
  }
  analysis_files <- file.path(output_dir, enr_rows$file_analysis)
  present <- file.exists(analysis_files)
  if (!any(present)) {
    warning(
      "No analysis files found on disk for enrollment ",
      eid,
      call. = FALSE
    )
    return(NULL)
  }
  analysis_files <- analysis_files[present]
  sizes <- file.size(analysis_files)
  smallest <- which.min(sizes)
  analysis_path <- analysis_files[smallest]
  raw_path <- file.path(output_dir, enr_rows$file_raw[1])
  new_result <- .s3_enrollment_worker(
    analysis_path = analysis_path,
    raw_path = raw_path,
    enrollment_id = eid,
    n_threads = data.table::getDTthreads(),
    arm_labels = .lookup_arm_labels(self$spec, eid)
  )
  # Carry forward every field the worker did not return. The key is
  # ABSENCE from `new_result`, not `NA` in it. `fill_summary` is the field
  # this protects. s1 measures it and the s3 worker never sees it.
  # `$export_tables()` reads it for the "Table S1 Missing data" sheet.
  if (!is.null(prev)) {
    for (k in setdiff(names(prev), names(new_result))) {
      new_result[[k]] <- prev[[k]]
    }
  }
  # The carried fields come from the files that s3 read, and the new ones from
  # the files that the worker read here. The result names both sets. The two
  # spec stamps are carried: only s3 sets them.
  new_result <- .s3_merge_stamps(new_result, prev)
  # This version ran the recompute, so it replaces the carried s3 stamp.
  # `swereg_version_s2` comes back from the worker, read off the file.
  # A stamp carried forward keeps every version it holds, in the form s3
  # stores.
  if (!is.null(new_result[["swereg_version_s2"]])) {
    new_result[["swereg_version_s2"]] <- .s2_version_union(
      new_result[["swereg_version_s2"]]
    )
  }
  new_result[["swereg_version_s3"]] <- as.character(utils::packageVersion(
    "swereg"
  ))
  # The panel now comes from the analysis file of the current s1 and s2
  # runs, so it takes their stamps, as s3 sets them.
  new_result[["s1_run_id"]] <- self$s1_run_id
  new_result[["s2_run_id"]] <- .tte_s2_run_of(enr_rows[present][smallest])
  return(new_result)
}
