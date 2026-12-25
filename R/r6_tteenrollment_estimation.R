# TTEEnrollment methods that produce an estimate from the weighted panel:
# rates, incidence rate ratios, risk curves and risk differences. Every
# method here is a one-call delegate. The bodies are plain functions in
# R/tte_estimation.R.

#' @include r6_tteenrollment.R
#' @description Calculate events, person-years, and rates by treatment group.
#' @param weight_col Character, required. Column name for weights.
#' @return A data.table with events, person-years, and rates.
TTEEnrollment$set("public", "rates", function(weight_col) {
  return(.tte_est_rates(self, weight_col))
})

#' @description Fit weighted Poisson regression and extract incidence rate ratios.
#'
#' Uses `survey::svyglm()` with `quasipoisson` family and person-level
#' clustering (`ids = ~person_id_var`) for robust standard errors. This
#' accounts for within-person correlation across repeated trial entries
#' (Hernan 2008, Danaei 2013).
#'
#' **IRR vs HR**: For rare events (typical in registry-based TTE studies),
#' the incidence rate ratio from Poisson regression approximates the hazard
#' ratio from Cox regression (Thompson 1977). The Poisson model has a term in
#' the time since time zero, read at the interval start (`tstart`). That term
#' models the baseline event rate over follow-up. It is analogous to Cox's
#' nonparametric baseline hazard and to Danaei et al.'s "month of follow-up
#' and its squared terms" in pooled logistic regression.
#'
#' **Computational choice**: `quasipoisson` accounts for overdispersion
#' from survey weights, and `svyglm` scales to large registry datasets
#' (unlike `survey::svycoxph()`). This is computationally equivalent to
#' the pooled logistic approach used by Danaei et al. (2013).
#'
#' **Trial adjustment**: The model also has a term in the trial,
#' `enrollment_period_id`, the calendar period at time zero (Caniglia 2023,
#' Danaei 2013). Each time term counts the distinct values in the fitted
#' rows. It is `splines::ns(x, df = 3)` from 4 values, `factor(x)` for 2 or 3
#' values, and no term for 1 value.
#'
#' **Estimand (marginal)**: confounding is removed by the supplied `weights`,
#' not by adjusting for confounders in this model, so the coefficient is a
#' *marginal* (population-average) incidence rate ratio, standardized over
#' the covariate distribution. This contrasts with covariate-adjusted
#' outcome regressions (e.g. `TrialEmulation`'s pooled logistic), which
#' target a *conditional* effect. The two coincide for the (collapsible)
#' rate ratio but differ for the (non-collapsible) odds ratio. See
#' `vignette("tte-methodology")`, section 3.7, "Marginal versus conditional
#' estimands".
#'
#' @param weight_col Character, required. Column name for weights.
#' @param conf_level Numeric in (0, 1), the level of the Wald interval of the
#'   IRR. Default 0.95.
#' @return A data.table with IRR estimates and confidence intervals.
TTEEnrollment$set("public", "irr", function(weight_col, conf_level = 0.95) {
  return(.tte_est_irr(self, weight_col, conf_level))
})

#' @description Test for heterogeneity of treatment effects across trials.
#'
#' Fits a model with a treatment x trial interaction and returns the Wald test
#' p-value. The trial is `enrollment_period_id`, the calendar period at time
#' zero. This tests whether the treatment effect varies across the trials
#' (Hernan 2008, Danaei 2013). The interaction is with
#' `splines::ns(enrollment_period_id, df = min(3, n - 1))`, where `n` is the
#' number of trials. The model also has a term in the time since time zero
#' (`tstart`).
#'
#' @param weight_col Character, required. Column name for weights.
#' @return A list with `p_value` (Wald test), `n_trials` (unique trials),
#'   and `interaction_coefs` (data.table of interaction coefficients).
TTEEnrollment$set("public", "heterogeneity_test", function(weight_col) {
  return(.tte_est_heterogeneity_test(self, weight_col))
})

#' @description Test whether the treatment effect is modified by a
#' categorical baseline subgroup variable.
#'
#' Fits one combined model with a `treatment x factor(subgroup_var)`
#' interaction and runs a Wald test on the interaction terms. This is the
#' correct test for "do the stratum-specific IRRs differ" -- NOT comparing
#' the per-stratum confidence intervals. For a binary subgroup the single
#' interaction coefficient satisfies `exp(coef) = IRR(other) / IRR(ref)`,
#' where `ref` is the first factor level.
#'
#' The subgroup variable should be a confounder (in the PS / IPCW models)
#' so the marginal weights remain valid within each stratum.
#'
#' The model has the same time terms as `$irr()`: the time since time zero
#' (`tstart`) and the trial (`enrollment_period_id`).
#'
#' @param weight_col Character, required. Column name for weights.
#' @param subgroup_var Character, required. A categorical baseline column.
#' @param conf_level Numeric in (0, 1), the level of the Wald interval of
#'   `ratio_of_irrs`. Default 0.95.
#' @return A list with `p_value` (Wald test), `subgroup_var`, `n_levels`,
#'   `interaction_coefs` (data.table), and, for a binary subgroup,
#'   `ratio_of_irrs = exp(beta)` with `ratio_lower` / `ratio_upper`
#'   (NA for multi-level subgroups).
TTEEnrollment$set(
  "public",
  "effect_modification_test",
  function(weight_col, subgroup_var, conf_level = 0.95) {
    return(.tte_est_effect_modification_test(
      self,
      weight_col,
      subgroup_var,
      conf_level
    ))
  }
)

#' @description Stratified IRRs within each level of a baseline subgroup.
#'
#' Returns one table with an `"all"` row (= `irr()`) plus one row per
#' subgroup level, each fit on that stratum's rows via the shared
#' estimation core. The effect-modification test p-value (and, for a binary
#' subgroup, the ratio of stratum IRRs) is attached as an attribute.
#' Strata with no events or only one treatment arm degrade to NA with a
#' warning; NA-subgroup rows are dropped (count attached as an attribute).
#' Each fit has the same time terms as `$irr()`.
#'
#' @param weight_col Character, required. Column name for weights.
#' @param subgroup_var Character, required. A categorical baseline column.
#' @param conf_level Numeric in (0, 1), the level of the Wald interval of
#'   each IRR. Default 0.95.
#' @return A data.table with columns `level, IRR, IRR_lower, IRR_upper,
#'   IRR_pvalue, warn, events_intervention, events_comparator,
#'   model_formula`, with attributes `em_pvalue`, `ratio_of_irrs`, and
#'   `n_na_subgroup`. `model_formula` is the formula of the fit of that row,
#'   as one string. It is `NA` when no fit produced the row.
TTEEnrollment$set(
  "public",
  "irr_by_subgroup",
  function(weight_col, subgroup_var, conf_level = 0.95) {
    return(.tte_est_irr_by_subgroup(self, weight_col, subgroup_var, conf_level))
  }
)

#' @description Weighted risk of the outcome over follow-up, with death as a
#' competing event.
#'
#' The method computes two weighted hazards per arm and stop time. `h_Y(t)` is
#' `sum(w * event)` over the rows that stop at `t`, divided by `sum(w)` over
#' every row that SPANS `t`. A row spans `t` when `tstart < t <= tstop`. `h_D(t)`
#' is the same ratio for `event_death`. `S(0) = 1`, and the risk of the outcome is
#' `F(t) = F(t-1) + S(t-1) h_Y(t)`, with
#' `S(t) = S(t-1) (1 - h_Y(t) - h_D(t))`. This is the weighted Aalen-Johansen
#' estimator, and `$risk_difference()` uses the same recursion.
#'
#' The weight MAY vary over time. Pass a baseline IPW column for the
#' intention-to-treat curve, or a per-protocol weight, such as
#' `"analysis_weight_pp_trunc"`, for the per-protocol curve. `$rates()` and
#' `$irr()` apply the weight to the same rows.
#'
#' `risk` is the share of people who had the outcome by `t`. `risk_death` is the
#' share who died without it. `surv` is `1 - risk`. It counts people who died
#' without the outcome, so it is not survival. The share alive without the
#' outcome is `1 - risk - risk_death`.
#'
#' A design without `death_var` knows no death. Its panel counts a death as loss
#' of observation, and `risk_death` is then 0.
#'
#' Where an arm holds nobody at risk, both hazards are `NA` and the curve carries
#' its latest value forward.
#' @param weight_col Character, required. Weight column (time-varying allowed).
#' @param save_path Character or NULL. If specified, saves the plot.
#' @param title Character or NULL. Plot title (left-aligned to the whole plot).
#' @param subtitle Character or NULL. Plot subtitle under the title.
#' @param ylim Numeric length-2 or NULL. y-axis zoom (e.g. `c(0.95, 1)`) via
#'   `coord_cartesian`, so steps outside the range are clipped, not dropped.
#'   `NULL` (default) auto-scales -- which for a rare outcome zooms near 100%
#'   and can visually exaggerate small absolute differences; set an explicit,
#'   pre-specified range for publication figures.
#' @param arm_labels Named character/list with `intervention` and
#'   `comparator` (e.g. from `.lookup_arm_labels()`), used for the legend
#'   labels. `NULL` (default) falls back to "Intervention"/"Comparator".
#' @param scale Character, y scale of the saved plot. `"survival"`
#'   (default) plots `surv`, the share without the outcome, starting at 1.
#'   `"cumulative_failure"` plots the risk, starting at 0. Ignored when
#'   `save_path` is NULL, since no plot is built.
#' @return A data.table with columns `treatment_var`, `tstop`, `events`
#'   (weighted), `at_risk` (weighted), `n_persons_at_risk`, `hazard`, `surv`,
#'   `events_death` (weighted), `hazard_death`, `risk` and `risk_death`
#'   (invisibly if `save_path` is specified; a `group` column is also added
#'   when plotting).
#'
#'   `at_risk` and `n_persons_at_risk` answer different questions and both
#'   are returned. `at_risk` is the weighted risk set, `sum(w)`, and is the
#'   denominator of the hazard. `n_persons_at_risk` is an unweighted count
#'   of distinct people, taken over `design$person_id_var`, and is the
#'   number a risk table under a risk curve reports. It is not a row
#'   count: the panel holds one row per person-trial interval and a person
#'   contributes several sequential trials, so rows exceed people.
#'   `$rates()` reports the same idea at whole-arm grain under the name
#'   `n_persons`; the two names differ because the grain differs.
TTEEnrollment$set(
  "public",
  "survival_curve",
  function(
    weight_col,
    save_path = NULL,
    title = NULL,
    subtitle = NULL,
    ylim = NULL,
    arm_labels = NULL,
    scale = c("survival", "cumulative_failure")
  ) {
    return(.tte_est_survival_curve(
      self,
      weight_col,
      save_path,
      title,
      subtitle,
      ylim,
      arm_labels,
      scale
    ))
  }
)

#' @description The risk of the outcome in each arm, the risk difference and the
#' risk ratio at each stop time. The intervals are percentile intervals of a
#' person-level bootstrap.
#'
#' Death without the outcome is a competing event, and the two risks are the ones
#' `$survival_curve()` returns. The risk difference is therefore a total effect:
#' it includes an effect of the intervention through death. The method also
#' returns the risk of death without the outcome in each arm, and its risk
#' difference, so that a reader sees both effects. The risk difference for death
#' does not measure how much of the other one goes through death. All intervals
#' come from the same replicates.
#'
#' The sign convention is fixed:
#'
#' `RD(t) = Risk_intervention(t) - Risk_comparator(t)`.
#'
#' The returned `rd` is signed. A protective intervention gives a negative
#' risk difference; that minus sign is the result and is never removed.
#' Two risks that differ by less than 1e-12 are equal, because rounding alone can
#' separate them. Their difference is set to 0, and it has no direction and no
#' number needed to treat.
#'
#' The bootstrap resamples PERSONS, not person-trials and not rows. A woman
#' contributes several sequential trials that share her baseline covariates
#' and can carry the same outcome event, so her trials are not exchangeable;
#' the person is the cluster. One multiplicity vector is drawn per replicate
#' and applied to both arms, because a woman can be a comparator in an early
#' trial and an initiator in a later one, and a separate draw per arm would
#' discard the covariance between the two arms and bias the interval while
#' leaving the point estimate untouched.
#'
#' A replicate that draws no person for an arm, or that empties a stop time,
#' yields `NA` at that stop time and every later one. The percentile
#' step drops those.
#'
#' A zero-event arm gets no interval. When either arm has no
#' positive-weight event through a horizon, `rd_lo` and `rd_hi` are `NA`
#' there and `interval_status` reads `"zero-event arm"`. An ordinary
#' empirical bootstrap cannot produce an event the sample does not hold, so
#' every replicate assigns that arm a failure risk of exactly zero. The
#' percentiles then describe the other arm alone, which is
#' anti-conservative, and more replicates do not repair it. The condition is
#' evaluated per horizon and per arm, on the events up to and including that
#' stop time.
#'
#' The risk ratio is the intervention risk divided by the comparator risk. A
#' replicate with a comparator risk of 0 and an intervention risk above 0 has an
#' infinite ratio, and it stays in the percentiles. A replicate with a risk of 0
#' in both arms, or with nobody at risk in an arm, has no ratio and is left out.
#' @param weight_col Character, required. Weight column (time-varying
#'   allowed), as in `$survival_curve()`.
#' @param n_boot Integer, number of bootstrap replicates (default 500).
#' @param seed Integer or NULL. When given, the draw is reproducible; the
#'   caller's random stream is restored afterwards.
#' @param conf_level Numeric in (0, 1), percentile interval level
#'   (default 0.95).
#' @return A data.table with one row per distinct stop time of the panel rows,
#'   and columns `tstop`
#'   (named after `design$tstop_var`), `surv_comparator`, `surv_intervention`,
#'   `rd`, `rd_lo`, `rd_hi`, `interval_status`, `nnt`, `nnt_lo`, `nnt_hi`,
#'   `nnt_direction`, `n_persons_with_event_comparator`,
#'   `n_persons_with_event_intervention`, `n_persons_at_risk_comparator`,
#'   `n_persons_at_risk_intervention`, `risk_comparator`, `risk_intervention`,
#'   `rr`, `rr_lo`, `rr_hi`, `rr_status`, `risk_death_comparator`,
#'   `risk_death_intervention`, `rd_death`, `rd_death_lo`, `rd_death_hi` and
#'   `rd_death_status`.
#'
#'   `surv_comparator` and `surv_intervention` are 1 minus the risk of the
#'   outcome. They count people who died without the outcome.
#'
#'   `rr_status` is one of these:
#'   \itemize{
#'     \item `"ok"`: the ratio and its interval exist. The interval can contain
#'       1.
#'     \item `"no event in either arm"`, `"no event in the comparator arm"` or
#'       `"no event in the intervention arm"`: no ratio and no interval, because
#'       that risk is 0.
#'     \item `"too few replicates with a ratio"`: no interval, because more than
#'       5% of the replicates have no ratio.
#'     \item `"no finite interval"`: no interval, because a bound is infinite.
#'   }
#'
#'   `rd_death_status` reads `"ok"`, `"spans null"` or `"zero-death arm"`. The
#'   last one means that an arm has no weighted death without the outcome
#'   through that stop time, so `rd_death` has no interval.
#'
#'   `interval_status` takes one of three values. `"ok"` means the interval
#'   is estimable and strictly excludes the null. `"spans null"` means the
#'   interval is estimable and contains the null. `"zero-event arm"` means
#'   there is no interval. A reader can therefore separate an interval that
#'   spans the null from one that does not exist.
#'
#'   `nnt` is the signed number needed to treat, `-1/rd`. `nnt_direction`
#'   reads `"benefit"`, `"harm"` or `NA_character_`, and it is the stored
#'   decision every formatter reads. No formatter re-derives the direction
#'   from a sign, so a figure and a results sheet cannot disagree about one
#'   stop time.
#'
#'   The two event columns count distinct PEOPLE who had the outcome at or
#'   before that stop time, in that arm. They are deliberately not row
#'   counts and not person-trial counts: the panel holds one row per
#'   person-trial interval, and one woman can carry the event in two of her
#'   sequential trials, which is one person who had the outcome. `$rates()` and
#'   `$summary()` report the event ROW count instead, and on real data the two
#'   numbers differ.
#'
#'   The attributes `rd_boot`, `rr_boot` and `rd_death_boot` hold the replicates
#'   that the intervals were read off. Each has `n_boot` rows and one column per
#'   stop time. The attributes `conf_level` and `n_boot` hold the two settings.
TTEEnrollment$set(
  "public",
  "risk_difference",
  function(
    weight_col,
    n_boot = 500L,
    seed = NULL,
    conf_level = 0.95
  ) {
    return(.tte_est_risk_difference(self, weight_col, n_boot, seed, conf_level))
  }
)

#' @description Risk differences and risk ratios within each level of a baseline
#' subgroup, and a test whether the risk difference differs between the levels.
#'
#' Each estimate is that of `$risk_difference()` on the rows of the level, at the
#' end of follow-up. The level is the one at the recruiting week. A
#' person-trial with a missing level is left out, and
#' `person_trials_missing` counts it.
#'
#' One bootstrap draw of persons serves every level. A person can be in one level
#' in an early trial and in another level in a later one. She then has the same
#' count in both.
#'
#' The first level is the reference. The contrasts are the difference between the
#' risk differences and the ratio of the risk ratios, each with a percentile
#' interval. The test is one Wald test of the K - 1 differences between the risk
#' differences of K levels. It uses their covariance over the replicates and a
#' chi-squared distribution with K - 1 degrees of freedom. It tests effect
#' modification on the additive scale. The ratio of the risk ratios is on the
#' multiplicative scale, it is secondary, and it has no test. Two risk
#' differences that differ by less than 1e-12 are equal, and their difference is
#' 0.
#'
#' The subgroup variable should be a confounder of the design, so that the
#' weights are valid within each level.
#'
#' The method does not apply the minimum-events rule. `$s3_analyze()` applies it,
#' because the rule is a property of the study.
#' @param weight_col Character, required. Weight column (time-varying
#'   allowed), as in `$risk_difference()`.
#' @param subgroup_var Character, required. A categorical baseline column with at
#'   least two levels in the data. An empty string is a level, and only `NA` is a
#'   missing one. Some names are reserved, so do not give the column one of them:
#'   the result columns listed below, `event`, `event_death`,
#'   `enrollment_period_id`, a name that starts with `.tte_entry__`, and the
#'   names of the other design columns. The columns of `$risk_difference()` and of
#'   `TTEPlan$get_subgroups()` are reserved too.
#' @param n_boot Integer, number of bootstrap replicates (default 500).
#' @param seed Integer or NULL. When given, the draw is reproducible, and the
#'   method restores the random stream of the caller.
#' @param conf_level Numeric in (0, 1), percentile interval level
#'   (default 0.95).
#' @return A data.table with one row per level, in sorted order:
#'   \itemize{
#'     \item `level`: the level as text.
#'     \item `persons_intervention`, `persons_comparator`: the distinct people of
#'       the level in each arm.
#'     \item `events_intervention`, `events_comparator`: the unweighted count of
#'       person-trials with the outcome.
#'     \item `risk_intervention`, `risk_comparator`, `rd`, `rd_lo`, `rd_hi`, `rr`,
#'       `rr_lo`, `rr_hi`: as in `$risk_difference()`.
#'     \item `interval_status`, `rr_status`: as in `$risk_difference()`. A level
#'       with one arm has no estimate, and both read `"no person in the
#'       intervention arm"` or `"no person in the comparator arm"`.
#'     \item `smd_max`, `smd_max_variable`: the largest absolute weighted
#'       standardised mean difference between the arms at time zero, and its
#'       variable. The variables are the confounders and `enrollment_period_id`.
#'       The value is `Inf` for a variable that separates the arms without any
#'       spread.
#'     \item `rd_diff`, `rd_diff_lo`, `rd_diff_hi`: `rd` of the level minus `rd` of
#'       the first level.
#'     \item `rr_ratio`, `rr_ratio_lo`, `rr_ratio_hi`: `rr` of the level divided by
#'       `rr` of the first level.
#'     \item `rd_diff_status`, `rr_ratio_status`: `"reference level"` on the first
#'       row. `"ok"` means that the interval exists, and it can contain the null.
#'       Any other value says why there is no interval.
#'     \item `em_statistic`, `em_df`, `em_pvalue`, `em_status`: the Wald test, the
#'       same on every row. `em_status` is `"ok"`, or it says why the test is
#'       withheld.
#'     \item `person_trials_missing`: the count of person-trials with a missing
#'       level, the same on every row.
#'   }
#'
#'   The test is withheld in four cases:
#'   \itemize{
#'     \item a level has one arm only;
#'     \item a level has an arm without a weighted event;
#'     \item a difference is not finite in more than 5% of the replicates, and
#'       the status is `"too few replicates with a difference"`;
#'     \item the covariance is not of full rank, and the status says so.
#'   }
#'
#'   The attributes `rd_boot` and `rr_boot` hold the replicates, one row per
#'   replicate and one column per level. `rd_diff_boot` and `rr_ratio_boot` hold
#'   those of the contrasts, and `rd_diff_cov` the covariance of the test.
TTEEnrollment$set(
  "public",
  "rd_by_subgroup",
  function(
    weight_col,
    subgroup_var,
    n_boot = 500L,
    seed = NULL,
    conf_level = 0.95
  ) {
    return(.tte_est_rd_by_subgroup(
      self,
      weight_col,
      subgroup_var,
      n_boot,
      seed,
      conf_level
    ))
  }
)
