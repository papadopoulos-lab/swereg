# TTEEnrollment class for target trial emulation

Holds the enrollment data, design specification, and workflow state.
Methods modify in-place and return `invisible(self)` for `$`-chaining.
R6 reference semantics mean `trial$data[, := ...]` modifies the
data.table in-place without copy-on-write overhead.

## Details

The `data_level` property controls which methods are available:

- `"person_week"`: Data has one row per person per time unit. Pass
  `ratio` to the constructor to enroll and transition to trial level.

- `"trial"`: Data has been expanded to trial panels, one row per
  person-trial interval. Methods `$s2_ipw()`,
  `$s4_prepare_for_analysis()`, and `$s3_truncate_weights()` require
  this level.

Enrollment (the comparator draw + panel expansion) transitions data from
"person_week" to "trial" level and is triggered by passing `ratio` to
the constructor.

## Baseline treatment

The input is a person-week skeleton, so eligibility and treatment status
are assessed weekly. `period_width` groups consecutive weeks into
enrollment periods, and each enrollment period opens one trial.

swereg reads only the weeks of an enrollment period that are eligible
and hold `TRUE` or `FALSE` in the treatment column. It drops every other
week of the enrollment period first, and then applies three rules.

- A person is an initiator when at least one week it reads holds `TRUE`.

- A person is a comparator when every week it reads holds `FALSE`.

- A candidate person-trial with no such week is ineligible, and enters
  neither arm.

The drop comes first, so an `NA` week does not stop a comparator
classification. An enrollment period of `FALSE`, `NA`, `FALSE`, `FALSE`
gives a comparator.

Follow-up starts at time zero, which the interval convention section
below defines. The panel therefore starts one follow-up interval after
the enrollment period, and the enrollment period carries no follow-up.
`enrollment_period_id` names the trial and `period_id` names the
calendar period of the follow-up interval.

Each confounder reaches the panel twice. The `.tte_entry__<v>` column
holds its value at the recruiting week, and `<v>` holds the time-updated
value of the row. `$s2_ipw()` and `$table1()` read the entry column. A
row covers one follow-up interval of `period_width` weeks, and it ends
earlier where a confounder changes. So `<v>` holds in every week of its
row. The rows of one interval share `period_id` and `trial_week`.
`$s1b_fill_followup_confounders()` fills a missing `<v>` from the last
observed value of the same person-trial. See
[`vignette("tte-methodology")`](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.md),
section 1.8.7, for the full rule and
[`vignette("tte-nomenclature")`](https://papadopoulos-lab.github.io/swereg/articles/tte-nomenclature.md)
for the trade-off between bias and statistical power.

## Weeks without a record

With `observed_var` in the design, follow-up stops at the first week in
which the person is not observed. A person of `enrolled_ids` who is not
observed at time zero has no follow-up.

Without `observed_var`, swereg does not know why a week is absent.
Follow-up goes on to the last record of the person. A week without a
record then takes the last observed value of each confounder, from the
recruiting week on. An interval without any record between time zero and
the last record gets a row too. It holds no outcome and no death, and
its treatment is that of the last record before it. So `tstart` always
counts the calendar weeks from time zero.

`enrolled_ids` can lack `recruit_week_index`. The panel then has no
`.tte_entry__<v>` column, and values are carried forward from the first
week of the enrollment period. Each row then holds the carried value
from the start, because the fill needs that column. The model of a
deviation at time zero reads the last value before time zero, and never
a follow-up value. When that value is missing,
`$s4_prepare_for_analysis()` stops if the model is needed, as for each
missing confounder. `$s2_ipw()` and `$table1()` read the first row of
the panel then, so supply `recruit_week_index`.

A panel that swereg did not enroll keeps its rows as they are. Without
the snapshot columns, each baseline model reads its first row.

## Reserved names

swereg writes these columns, so no column of the study MAY have one of
these names: `isoyearweek` (apart from the ISO week itself),
`period_id`, `enrollment_period_id`, `recruit_week_index`,
`candidate_treatment`, `baseline_tx`, `trial_week`, `tstart`, `tstop`
and `person_weeks`. Every name that starts with `.tte_` is reserved too.

## Methods

**Mutating (return `invisible(self)` for chaining, step-numbered for
execution order):**

- `$s1_impute_confounders(confounder_vars, seed)`:

  Step 1: Impute missing confounders

- `$s1b_fill_followup_confounders()`:

  Step 1b: Carry the last observed confounder value forward through
  follow-up

- `$s2_ipw(stabilize)`:

  Step 2: Calculate inverse probability of treatment weights

- `$s3_truncate_weights(weight_cols, lower, upper, suffix)`:

  Step 3: Truncate extreme weights

- `$s4_prepare_for_analysis(outcome, follow_up, ...)`:

  Step 4: Prepare outcome data and calculate IPCW-PP in one step

**Non-mutating (return data):**

- `$extract()`:

  Return the data.table

- `$summary(pretty)`:

  Return summary statistics

- `$weight_summary()`:

  Print weight distribution diagnostics

- `$table1(ipw_col)`:

  Generate baseline characteristics table

- `$rates(weight_col)`:

  Calculate events, person-years, and rates

- `$irr(weight_col)`:

  Fit Poisson models and extract IRR

- `$survival_curve(weight_col, save_path, title)`:

  Weighted risk of the outcome over follow-up, with death as a competing
  event (ITT via baseline IPW, or PP via a time-varying
  `analysis_weight_pp_trunc`)

- `$risk_difference(weight_col, n_boot, seed, conf_level)`:

  Risks, signed risk difference and risk ratio at each distinct stop
  time, with percentile bootstrap intervals resampled at the person
  level

**Active bindings:**

- `$enrollment_stage`:

  Derived lifecycle stage: `"pre_enrollment"`, `"enrolled"`, or
  `"analysis_ready"`

## The interval convention

Time zero is a landmark: the first week after the enrollment period
closes. A person enters the trial only if they reach that week under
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

[TTEDesign](https://papadopoulos-lab.github.io/swereg/reference/TTEDesign.md)
for design class.
[`vignette("tte-nomenclature")`](https://papadopoulos-lab.github.io/swereg/articles/tte-nomenclature.md)
for the enrollment period vocabulary.

Other tte_classes:
[`TTEDesign`](https://papadopoulos-lab.github.io/swereg/reference/TTEDesign.md),
[`TTEPlan`](https://papadopoulos-lab.github.io/swereg/reference/TTEPlan.md)

## Public fields

- `data`:

  A data.table with trial data.

- `design`:

  A TTEDesign R6 object.

- `data_level`:

  Character, "person_week" or "trial".

- `steps_completed`:

  Character vector of completed workflow steps.

- `active_outcome`:

  Character or NULL, current outcome for IPCW-PP.

- `weight_cols`:

  Character vector of weight column names.

- `estimand`:

  Character or NULL. Set to "pp" or "itt" once an analysis dataset is
  prepared; governs which weights are valid in `$irr()`. NULL (legacy /
  unprepared) is treated as per-protocol.

- `landmark_attrition`:

  A data.table or NULL. It reports why the time-zero qualification
  dropped each candidate person-trial, by criterion and by arm. Its
  columns are `enrollment_period_id`, `criterion`, `n_persons`,
  `n_person_trials`, `n_intervention` and `n_comparator`. The row with
  `enrollment_period_id = NA` covers the whole cohort. The three
  criteria are `landmark_candidates`, `landmark_observed` and
  `landmark_event_free`, and each count is cumulative.
  `landmark_event_free` keeps a candidate with no outcome inside its
  enrollment period. An earlier outcome does not drop it there. It stays
  `NULL` when the design declares no `observed_var`, and when the caller
  supplies `enrolled_ids` from the two-pass pipeline.

- `confounders_before_time_zero`:

  A data.table or NULL. It holds one row for each enrolled person-trial:
  the identifier, and each confounder in the last week before time zero.
  A missing value takes the last observed value from the recruiting week
  on. The model of a deviation at time zero reads it, and the recruiting
  week where the value is missing. It is `NULL` on a panel that swereg
  did not enroll. The model then reads the recruiting week, or the first
  row without a snapshot.

- `split_report`:

  A data.table or NULL. It has one row for each confounder, and it
  counts the panel rows at enrollment. `rows_before` is the number of
  follow-up intervals, and `rows_after` the number of rows after all
  splits. `rows_split` counts the intervals in which the confounder
  changes, and `splits` its changes inside an interval. Two confounders
  that change in the same week share one split, and each counts it. It
  is `NULL` on a panel that swereg did not enroll.

- `fill_summary`:

  A data.table or NULL. It holds the table
  [`tteenrollment_fill_summary()`](https://papadopoulos-lab.github.io/swereg/reference/tteenrollment_fill_summary.md)
  returns, which reports what `$s1b_fill_followup_confounders()` filled
  in each confounder column. It stays `NULL` until a caller assigns it.

- `ps_fit`:

  A data.table or NULL. It holds one row of diagnostics from the
  propensity model `$s2_ipw()` fits: `n_fit`, `rank`, `converged`,
  `n_boundary`, `n_dropped_na_snapshot` and `period_term`. `period_term`
  is the term for the enrollment period in that model, and `""` for
  none. It stays `NULL` until `$s2_ipw()` runs.

- `period_balance`:

  A data.table or NULL. It holds the balance of the enrollment period
  between the arms, in one row with the columns `unweighted`, `ipw` and
  `ipw_trunc`. Each value is the larger absolute standardised mean
  difference of `enrollment_period_id` and of its square, centred on the
  mean period of the person-trials. The square shows a difference in
  spread between arms with the same mean. s1 computes it from the final
  weights, after the last truncation. It stays `NULL` on an enrollment
  that s1 did not build.

- `ipcw_formulas`:

  A list or NULL. It records the three censoring models of each stratum,
  keyed by the stratum label, such as `"the intervention arm"`. Each
  stratum holds one element per cause: `loss`, `deviation` and
  `time_zero`. A fitted cause is
  `list(fitted = TRUE, denominator = , numerator = )`, which holds the
  two formulas. A cause that fits no model is
  `list(fitted = FALSE, reason = )`, and its factor is 1. It stays
  `NULL` until the per-protocol censoring weights are estimated.

- `time_zero_deviation`:

  A data.table or NULL. `s5_prepare_outcome()` writes it for the
  per-protocol estimand. It holds one row for each person-trial with a
  known arm whose follow-up no other stop ends at time zero. Its columns
  are the identifier, the arm, `enrollment_period_id` when the panel has
  it, each confounder in the last week before time zero, and
  `deviation_time_zero`. That column is 1 when a deviation stops
  follow-up at time zero, so the person-trial keeps no row. The
  time-zero censoring model fits on this table. It is `NULL` for the
  intention-to-treat estimand.

- `swereg_version_s2`:

  Character or NULL. It holds the swereg version that ran s2 on this
  object. s3 calls the methods of this object, so that version's
  estimators compute its results. It stays `NULL` until s2 writes the
  analysis file.

- `ipcw_pp_options`:

  A list or NULL. It holds the two settings that s2 passed to the
  per-protocol censoring models of this object:
  `estimate_ipcw_pp_with_gam` and
  `estimate_ipcw_pp_separately_by_treatment`. Item 6h of the TARGET
  checklist states them. It stays `NULL` on an intention-to-treat
  object, and until s2 writes a per-protocol analysis file.

## Active bindings

- `enrollment_stage`:

  Derived lifecycle stage (read-only). Returns `"pre_enrollment"` when
  `data_level == "person_week"`, `"analysis_ready"` when
  `s5_prepare_outcome` has been run, or `"enrolled"` otherwise.

## Methods

### Public methods

- [`TTEEnrollment$print()`](#method-TTEEnrollment-print)

- [`TTEEnrollment$check_version()`](#method-TTEEnrollment-check_version)

- [`TTEEnrollment$extract()`](#method-TTEEnrollment-extract)

- [`TTEEnrollment$summary()`](#method-TTEEnrollment-summary)

- [`TTEEnrollment$table1()`](#method-TTEEnrollment-table1)

- [`TTEEnrollment$rates()`](#method-TTEEnrollment-rates)

- [`TTEEnrollment$irr()`](#method-TTEEnrollment-irr)

- [`TTEEnrollment$heterogeneity_test()`](#method-TTEEnrollment-heterogeneity_test)

- [`TTEEnrollment$effect_modification_test()`](#method-TTEEnrollment-effect_modification_test)

- [`TTEEnrollment$irr_by_subgroup()`](#method-TTEEnrollment-irr_by_subgroup)

- [`TTEEnrollment$survival_curve()`](#method-TTEEnrollment-survival_curve)

- [`TTEEnrollment$risk_difference()`](#method-TTEEnrollment-risk_difference)

- [`TTEEnrollment$rd_by_subgroup()`](#method-TTEEnrollment-rd_by_subgroup)

- [`TTEEnrollment$new()`](#method-TTEEnrollment-initialize)

- [`TTEEnrollment$s4_prepare_for_analysis()`](#method-TTEEnrollment-s4_prepare_for_analysis)

- [`TTEEnrollment$s1_impute_confounders()`](#method-TTEEnrollment-s1_impute_confounders)

- [`TTEEnrollment$s2_ipw()`](#method-TTEEnrollment-s2_ipw)

- [`TTEEnrollment$s3_truncate_weights()`](#method-TTEEnrollment-s3_truncate_weights)

- [`TTEEnrollment$weight_summary()`](#method-TTEEnrollment-weight_summary)

- [`TTEEnrollment$s1b_fill_followup_confounders()`](#method-TTEEnrollment-s1b_fill_followup_confounders)

- [`TTEEnrollment$clone()`](#method-TTEEnrollment-clone)

------------------------------------------------------------------------

### `TTEEnrollment$print()`

Print the TTEEnrollment object.

#### Usage

    TTEEnrollment$print(...)

#### Arguments

- `...`:

  Ignored.

------------------------------------------------------------------------

### `TTEEnrollment$check_version()`

Check this object's schema version against the current class version. It
stops when the object carries an older schema.

#### Usage

    TTEEnrollment$check_version()

#### Details

`.TTE_ENROLLMENT_SCHEMA_VERSION` is `10L`. It rises when a stored field
changes meaning, or when a reader needs a new field. Schema 4 stores the
fill summary in `fill_summary` and the propensity-model diagnostics in
`ps_fit`. Schema 5 names the panel column `enrollment_period_id`. Schema
6 names the calendar period of each row `period_id`. Schema 7 carries
the rare-condition rule. In schema 8, an outcome excludes a candidate
person-trial only when it falls inside the enrollment period. In schema
9, the treatment model and the time-zero deviation model hold a term for
the enrollment period, and `weeks_to_death` holds the week of death when
the design names `death_var`. In schema 10, a row ends where a
confounder changes, and the time-zero deviation model reads
`confounders_before_time_zero`.
[`qs2_read()`](https://papadopoulos-lab.github.io/swereg/reference/qs2_read.md)
refuses every enrollment below schema 10 before this check runs. The
check refuses the same objects.

#### Returns

`invisible(TRUE)` when the versions match. It stops otherwise.

------------------------------------------------------------------------

### `TTEEnrollment$extract()`

Extract the data.table from the trial object.

#### Usage

    TTEEnrollment$extract()

#### Returns

A data.table with the processed trial data.

------------------------------------------------------------------------

### `TTEEnrollment$summary()`

Summarize trial data statistics.

#### Usage

    TTEEnrollment$summary(pretty = FALSE)

#### Arguments

- `pretty`:

  Logical, default FALSE. If TRUE, prints formatted output.

#### Details

After `$s4_prepare_for_analysis()`, the list also counts, for each arm,
the person-trials that stopped at a competing death and at loss of
observation. The deaths are `NA` when the design names no `death_var`,
because no death is then known. All four counts are `NA` before that
step.

#### Returns

If `pretty = FALSE`, a list with summary stats. If TRUE, prints
formatted output and invisibly returns the list.

------------------------------------------------------------------------

### `TTEEnrollment$table1()`

Generate baseline characteristics table.

Returns a long-format `data.table` with one row per categorical level
plus three rows per continuous variable: mean (SD), median (Q1, Q3) and
range (min, max). See `.swereg_table1()` for the layout. The result has
S3 class `c("swereg_table1", "data.table", "data.frame")`.

A weighted median is the first distinct value at which the cumulative
normalised weight reaches 0.5, after the values are sorted. Where that
cumulative weight equals 0.5, the median is the mean of that value and
the next distinct value. Q1 and Q3 use 0.25 and 0.75. An unweighted
panel uses equal weights, which gives
[`stats::median()`](https://rdrr.io/r/stats/median.html) and `type = 2`
of [`stats::quantile()`](https://rdrr.io/r/stats/quantile.html). The
range reads the rows with a positive weight.

#### Usage

    TTEEnrollment$table1(
      ipw_col = NULL,
      arm_labels = NULL,
      include_smd = TRUE,
      show_missing = c("when_present", "always", "none")
    )

#### Arguments

- `ipw_col`:

  Character or NULL. If specified, the table is weighted by `ipw_col`.

- `arm_labels`:

  Optional named character vector
  `c(comparator = "...", intervention = "...")` used as column headers
  in place of the raw treatment values.

- `include_smd`:

  Logical, whether to emit an SMD column (default `TRUE`).

- `show_missing`:

  One of `"when_present"` (default: emit a Missing row only for
  variables with any missingness), `"always"` (emit a Missing row for
  every variable, even when zero), or `"none"` (suppress Missing rows
  entirely).

#### Returns

A `data.table` with class `swereg_table1`.

------------------------------------------------------------------------

### `TTEEnrollment$rates()`

Calculate events, person-years, and rates by treatment group.

#### Usage

    TTEEnrollment$rates(weight_col)

#### Arguments

- `weight_col`:

  Character, required. Column name for weights.

#### Returns

A data.table with events, person-years, and rates.

------------------------------------------------------------------------

### `TTEEnrollment$irr()`

Fit weighted Poisson regression and extract incidence rate ratios.

Uses [`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html)
with `quasipoisson` family and person-level clustering
(`ids = ~person_id_var`) for robust standard errors. This accounts for
within-person correlation across repeated trial entries (Hernan 2008,
Danaei 2013).

**IRR vs HR**: For rare events (typical in registry-based TTE studies),
the incidence rate ratio from Poisson regression approximates the hazard
ratio from Cox regression (Thompson 1977). The Poisson model has a term
in the time since time zero, read at the interval start (`tstart`). That
term models the baseline event rate over follow-up. It is analogous to
Cox's nonparametric baseline hazard and to Danaei et al.'s "month of
follow-up and its squared terms" in pooled logistic regression.

**Computational choice**: `quasipoisson` accounts for overdispersion
from survey weights, and `svyglm` scales to large registry datasets
(unlike
[`survey::svycoxph()`](https://rdrr.io/pkg/survey/man/svycoxph.html)).
This is computationally equivalent to the pooled logistic approach used
by Danaei et al. (2013).

**Trial adjustment**: The model also has a term in the trial,
`enrollment_period_id`, the calendar period at time zero (Caniglia 2023,
Danaei 2013). Each time term counts the distinct values in the fitted
rows. It is `splines::ns(x, df = 3)` from 4 values, `factor(x)` for 2 or
3 values, and no term for 1 value.

**Estimand (marginal)**: confounding is removed by the supplied
`weights`, not by adjusting for confounders in this model, so the
coefficient is a *marginal* (population-average) incidence rate ratio,
standardized over the covariate distribution. This contrasts with
covariate-adjusted outcome regressions (e.g. `TrialEmulation`'s pooled
logistic), which target a *conditional* effect. The two coincide for the
(collapsible) rate ratio but differ for the (non-collapsible) odds
ratio. See
[`vignette("tte-methodology")`](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.md),
section 3.7, "Marginal versus conditional estimands".

#### Usage

    TTEEnrollment$irr(weight_col, conf_level = 0.95)

#### Arguments

- `weight_col`:

  Character, required. Column name for weights.

- `conf_level`:

  Numeric in (0, 1), the level of the Wald interval of the IRR. Default
  0.95.

#### Returns

A data.table with IRR estimates and confidence intervals.

------------------------------------------------------------------------

### `TTEEnrollment$heterogeneity_test()`

Test for heterogeneity of treatment effects across trials.

Fits a model with a treatment x trial interaction and returns the Wald
test p-value. The trial is `enrollment_period_id`, the calendar period
at time zero. This tests whether the treatment effect varies across the
trials (Hernan 2008, Danaei 2013). The interaction is with
`splines::ns(enrollment_period_id, df = min(3, n - 1))`, where `n` is
the number of trials. The model also has a term in the time since time
zero (`tstart`).

#### Usage

    TTEEnrollment$heterogeneity_test(weight_col)

#### Arguments

- `weight_col`:

  Character, required. Column name for weights.

#### Returns

A list with `p_value` (Wald test), `n_trials` (unique trials), and
`interaction_coefs` (data.table of interaction coefficients).

------------------------------------------------------------------------

### `TTEEnrollment$effect_modification_test()`

Test whether the treatment effect is modified by a categorical baseline
subgroup variable.

Fits one combined model with a `treatment x factor(subgroup_var)`
interaction and runs a Wald test on the interaction terms. This is the
correct test for "do the stratum-specific IRRs differ" – NOT comparing
the per-stratum confidence intervals. For a binary subgroup the single
interaction coefficient satisfies `exp(coef) = IRR(other) / IRR(ref)`,
where `ref` is the first factor level.

The subgroup variable should be a confounder (in the PS / IPCW models)
so the marginal weights remain valid within each stratum.

The model has the same time terms as `$irr()`: the time since time zero
(`tstart`) and the trial (`enrollment_period_id`).

#### Usage

    TTEEnrollment$effect_modification_test(
      weight_col,
      subgroup_var,
      conf_level = 0.95
    )

#### Arguments

- `weight_col`:

  Character, required. Column name for weights.

- `subgroup_var`:

  Character, required. A categorical baseline column.

- `conf_level`:

  Numeric in (0, 1), the level of the Wald interval of `ratio_of_irrs`.
  Default 0.95.

#### Returns

A list with `p_value` (Wald test), `subgroup_var`, `n_levels`,
`interaction_coefs` (data.table), and, for a binary subgroup,
`ratio_of_irrs = exp(beta)` with `ratio_lower` / `ratio_upper` (NA for
multi-level subgroups).

------------------------------------------------------------------------

### `TTEEnrollment$irr_by_subgroup()`

Stratified IRRs within each level of a baseline subgroup.

Returns one table with an `"all"` row (= `irr()`) plus one row per
subgroup level, each fit on that stratum's rows via the shared
estimation core. The effect-modification test p-value (and, for a binary
subgroup, the ratio of stratum IRRs) is attached as an attribute. Strata
with no events or only one treatment arm degrade to NA with a warning;
NA-subgroup rows are dropped (count attached as an attribute). Each fit
has the same time terms as `$irr()`.

#### Usage

    TTEEnrollment$irr_by_subgroup(weight_col, subgroup_var, conf_level = 0.95)

#### Arguments

- `weight_col`:

  Character, required. Column name for weights.

- `subgroup_var`:

  Character, required. A categorical baseline column.

- `conf_level`:

  Numeric in (0, 1), the level of the Wald interval of each IRR. Default
  0.95.

#### Returns

A data.table with columns
`level, IRR, IRR_lower, IRR_upper, IRR_pvalue, warn, events_intervention, events_comparator, model_formula`,
with attributes `em_pvalue`, `ratio_of_irrs`, and `n_na_subgroup`.
`model_formula` is the formula of the fit of that row, as one string. It
is `NA` when no fit produced the row.

------------------------------------------------------------------------

### `TTEEnrollment$survival_curve()`

Weighted risk of the outcome over follow-up, with death as a competing
event.

The method computes two weighted hazards per arm and stop time. `h_Y(t)`
is `sum(w * event)` over the rows that stop at `t`, divided by `sum(w)`
over every row that SPANS `t`. A row spans `t` when
`tstart < t <= tstop`. `h_D(t)` is the same ratio for `event_death`.
`S(0) = 1`, and the risk of the outcome is
`F(t) = F(t-1) + S(t-1) h_Y(t)`, with
`S(t) = S(t-1) (1 - h_Y(t) - h_D(t))`. This is the weighted
Aalen-Johansen estimator, and `$risk_difference()` uses the same
recursion.

The weight MAY vary over time. Pass a baseline IPW column for the
intention-to-treat curve, or a per-protocol weight, such as
`"analysis_weight_pp_trunc"`, for the per-protocol curve. `$rates()` and
`$irr()` apply the weight to the same rows.

`risk` is the share of people who had the outcome by `t`. `risk_death`
is the share who died without it. `surv` is `1 - risk`. It counts people
who died without the outcome, so it is not survival. The share alive
without the outcome is `1 - risk - risk_death`.

A design without `death_var` knows no death. Its panel counts a death as
loss of observation, and `risk_death` is then 0.

Where an arm holds nobody at risk, both hazards are `NA` and the curve
carries its latest value forward.

#### Usage

    TTEEnrollment$survival_curve(
      weight_col,
      save_path = NULL,
      title = NULL,
      subtitle = NULL,
      ylim = NULL,
      arm_labels = NULL,
      scale = c("survival", "cumulative_failure")
    )

#### Arguments

- `weight_col`:

  Character, required. Weight column (time-varying allowed).

- `save_path`:

  Character or NULL. If specified, saves the plot.

- `title`:

  Character or NULL. Plot title (left-aligned to the whole plot).

- `subtitle`:

  Character or NULL. Plot subtitle under the title.

- `ylim`:

  Numeric length-2 or NULL. y-axis zoom (e.g. `c(0.95, 1)`) via
  `coord_cartesian`, so steps outside the range are clipped, not
  dropped. `NULL` (default) auto-scales – which for a rare outcome zooms
  near 100% and can visually exaggerate small absolute differences; set
  an explicit, pre-specified range for publication figures.

- `arm_labels`:

  Named character/list with `intervention` and `comparator` (e.g. from
  `.lookup_arm_labels()`), used for the legend labels. `NULL` (default)
  falls back to "Intervention"/"Comparator".

- `scale`:

  Character, y scale of the saved plot. `"survival"` (default) plots
  `surv`, the share without the outcome, starting at 1.
  `"cumulative_failure"` plots the risk, starting at 0. Ignored when
  `save_path` is NULL, since no plot is built.

#### Returns

A data.table with columns `treatment_var`, `tstop`, `events` (weighted),
`at_risk` (weighted), `n_persons_at_risk`, `hazard`, `surv`,
`events_death` (weighted), `hazard_death`, `risk` and `risk_death`
(invisibly if `save_path` is specified; a `group` column is also added
when plotting).

`at_risk` and `n_persons_at_risk` answer different questions and both
are returned. `at_risk` is the weighted risk set, `sum(w)`, and is the
denominator of the hazard. `n_persons_at_risk` is an unweighted count of
distinct people, taken over `design$person_id_var`, and is the number a
risk table under a risk curve reports. It is not a row count: the panel
holds one row per person-trial interval and a person contributes several
sequential trials, so rows exceed people. `$rates()` reports the same
idea at whole-arm grain under the name `n_persons`; the two names differ
because the grain differs.

------------------------------------------------------------------------

### `TTEEnrollment$risk_difference()`

The risk of the outcome in each arm, the risk difference and the risk
ratio at each stop time. The intervals are percentile intervals of a
person-level bootstrap.

Death without the outcome is a competing event, and the two risks are
the ones `$survival_curve()` returns. The risk difference is therefore a
total effect: it includes an effect of the intervention through death.
The method also returns the risk of death without the outcome in each
arm, and its risk difference, so that a reader sees both effects. The
risk difference for death does not measure how much of the other one
goes through death. All intervals come from the same replicates.

The sign convention is fixed:

`RD(t) = Risk_intervention(t) - Risk_comparator(t)`.

The returned `rd` is signed. A protective intervention gives a negative
risk difference; that minus sign is the result and is never removed. Two
risks that differ by less than 1e-12 are equal, because rounding alone
can separate them. Their difference is set to 0, and it has no direction
and no number needed to treat.

The bootstrap resamples PERSONS, not person-trials and not rows. A woman
contributes several sequential trials that share her baseline covariates
and can carry the same outcome event, so her trials are not
exchangeable; the person is the cluster. One multiplicity vector is
drawn per replicate and applied to both arms, because a woman can be a
comparator in an early trial and an initiator in a later one, and a
separate draw per arm would discard the covariance between the two arms
and bias the interval while leaving the point estimate untouched.

A replicate that draws no person for an arm, or that empties a stop
time, yields `NA` at that stop time and every later one. The percentile
step drops those.

A zero-event arm gets no interval. When either arm has no
positive-weight event through a horizon, `rd_lo` and `rd_hi` are `NA`
there and `interval_status` reads `"zero-event arm"`. An ordinary
empirical bootstrap cannot produce an event the sample does not hold, so
every replicate assigns that arm a failure risk of exactly zero. The
percentiles then describe the other arm alone, which is
anti-conservative, and more replicates do not repair it. The condition
is evaluated per horizon and per arm, on the events up to and including
that stop time.

The risk ratio is the intervention risk divided by the comparator risk.
A replicate with a comparator risk of 0 and an intervention risk above 0
has an infinite ratio, and it stays in the percentiles. A replicate with
a risk of 0 in both arms, or with nobody at risk in an arm, has no ratio
and is left out.

#### Usage

    TTEEnrollment$risk_difference(
      weight_col,
      n_boot = 500L,
      seed = NULL,
      conf_level = 0.95
    )

#### Arguments

- `weight_col`:

  Character, required. Weight column (time-varying allowed), as in
  `$survival_curve()`.

- `n_boot`:

  Integer, number of bootstrap replicates (default 500).

- `seed`:

  Integer or NULL. When given, the draw is reproducible; the caller's
  random stream is restored afterwards.

- `conf_level`:

  Numeric in (0, 1), percentile interval level (default 0.95).

#### Returns

A data.table with one row per distinct stop time of the panel rows, and
columns `tstop` (named after `design$tstop_var`), `surv_comparator`,
`surv_intervention`, `rd`, `rd_lo`, `rd_hi`, `interval_status`, `nnt`,
`nnt_lo`, `nnt_hi`, `nnt_direction`, `n_persons_with_event_comparator`,
`n_persons_with_event_intervention`, `n_persons_at_risk_comparator`,
`n_persons_at_risk_intervention`, `risk_comparator`,
`risk_intervention`, `rr`, `rr_lo`, `rr_hi`, `rr_status`,
`risk_death_comparator`, `risk_death_intervention`, `rd_death`,
`rd_death_lo`, `rd_death_hi` and `rd_death_status`.

`surv_comparator` and `surv_intervention` are 1 minus the risk of the
outcome. They count people who died without the outcome.

`rr_status` is one of these:

- `"ok"`: the ratio and its interval exist. The interval can contain 1.

- `"no event in either arm"`, `"no event in the comparator arm"` or
  `"no event in the intervention arm"`: no ratio and no interval,
  because that risk is 0.

- `"too few replicates with a ratio"`: no interval, because more than 5%
  of the replicates have no ratio.

- `"no finite interval"`: no interval, because a bound is infinite.

`rd_death_status` reads `"ok"`, `"spans null"` or `"zero-death arm"`.
The last one means that an arm has no weighted death without the outcome
through that stop time, so `rd_death` has no interval.

`interval_status` takes one of three values. `"ok"` means the interval
is estimable and strictly excludes the null. `"spans null"` means the
interval is estimable and contains the null. `"zero-event arm"` means
there is no interval. A reader can therefore separate an interval that
spans the null from one that does not exist.

`nnt` is the signed number needed to treat, `-1/rd`. `nnt_direction`
reads `"benefit"`, `"harm"` or `NA_character_`, and it is the stored
decision every formatter reads. No formatter re-derives the direction
from a sign, so a figure and a results sheet cannot disagree about one
stop time.

The two event columns count distinct PEOPLE who had the outcome at or
before that stop time, in that arm. They are deliberately not row counts
and not person-trial counts: the panel holds one row per person-trial
interval, and one woman can carry the event in two of her sequential
trials, which is one person who had the outcome. `$rates()` and
`$summary()` report the event ROW count instead, and on real data the
two numbers differ.

The attributes `rd_boot`, `rr_boot` and `rd_death_boot` hold the
replicates that the intervals were read off. Each has `n_boot` rows and
one column per stop time. The attributes `conf_level` and `n_boot` hold
the two settings.

------------------------------------------------------------------------

### `TTEEnrollment$rd_by_subgroup()`

Risk differences and risk ratios within each level of a baseline
subgroup, and a test whether the risk difference differs between the
levels.

Each estimate is that of `$risk_difference()` on the rows of the level,
at the end of follow-up. The level is the one at the recruiting week. A
person-trial with a missing level is left out, and
`person_trials_missing` counts it.

One bootstrap draw of persons serves every level. A person can be in one
level in an early trial and in another level in a later one. She then
has the same count in both.

The first level is the reference. The contrasts are the difference
between the risk differences and the ratio of the risk ratios, each with
a percentile interval. The test is one Wald test of the K - 1
differences between the risk differences of K levels. It uses their
covariance over the replicates and a chi-squared distribution with K - 1
degrees of freedom. It tests effect modification on the additive scale.
The ratio of the risk ratios is on the multiplicative scale, it is
secondary, and it has no test. Two risk differences that differ by less
than 1e-12 are equal, and their difference is 0.

The subgroup variable should be a confounder of the design, so that the
weights are valid within each level.

The method does not apply the minimum-events rule. `$s3_analyze()`
applies it, because the rule is a property of the study.

#### Usage

    TTEEnrollment$rd_by_subgroup(
      weight_col,
      subgroup_var,
      n_boot = 500L,
      seed = NULL,
      conf_level = 0.95
    )

#### Arguments

- `weight_col`:

  Character, required. Weight column (time-varying allowed), as in
  `$risk_difference()`.

- `subgroup_var`:

  Character, required. A categorical baseline column with at least two
  levels in the data. An empty string is a level, and only `NA` is a
  missing one. Some names are reserved, so do not give the column one of
  them: the result columns listed below, `event`, `event_death`,
  `enrollment_period_id`, a name that starts with `.tte_entry__`, and
  the names of the other design columns. The columns of
  `$risk_difference()` and of `TTEPlan$get_subgroups()` are reserved
  too.

- `n_boot`:

  Integer, number of bootstrap replicates (default 500).

- `seed`:

  Integer or NULL. When given, the draw is reproducible, and the method
  restores the random stream of the caller.

- `conf_level`:

  Numeric in (0, 1), percentile interval level (default 0.95).

#### Returns

A data.table with one row per level, in sorted order:

- `level`: the level as text.

- `persons_intervention`, `persons_comparator`: the distinct people of
  the level in each arm.

- `events_intervention`, `events_comparator`: the unweighted count of
  person-trials with the outcome.

- `risk_intervention`, `risk_comparator`, `rd`, `rd_lo`, `rd_hi`, `rr`,
  `rr_lo`, `rr_hi`: as in `$risk_difference()`.

- `interval_status`, `rr_status`: as in `$risk_difference()`. A level
  with one arm has no estimate, and both read
  `"no person in the intervention arm"` or
  `"no person in the comparator arm"`.

- `smd_max`, `smd_max_variable`: the largest absolute weighted
  standardised mean difference between the arms at time zero, and its
  variable. The variables are the confounders and
  `enrollment_period_id`. The value is `Inf` for a variable that
  separates the arms without any spread.

- `rd_diff`, `rd_diff_lo`, `rd_diff_hi`: `rd` of the level minus `rd` of
  the first level.

- `rr_ratio`, `rr_ratio_lo`, `rr_ratio_hi`: `rr` of the level divided by
  `rr` of the first level.

- `rd_diff_status`, `rr_ratio_status`: `"reference level"` on the first
  row. `"ok"` means that the interval exists, and it can contain the
  null. Any other value says why there is no interval.

- `em_statistic`, `em_df`, `em_pvalue`, `em_status`: the Wald test, the
  same on every row. `em_status` is `"ok"`, or it says why the test is
  withheld.

- `person_trials_missing`: the count of person-trials with a missing
  level, the same on every row.

The test is withheld in four cases:

- a level has one arm only;

- a level has an arm without a weighted event;

- a difference is not finite in more than 5% of the replicates, and the
  status is `"too few replicates with a difference"`;

- the covariance is not of full rank, and the status says so.

The attributes `rd_boot` and `rr_boot` hold the replicates, one row per
replicate and one column per level. `rd_diff_boot` and `rr_ratio_boot`
hold those of the contrasts, and `rd_diff_cov` the covariance of the
test.

------------------------------------------------------------------------

### `TTEEnrollment$new()`

Create a new TTEEnrollment object.

#### Usage

    TTEEnrollment$new(
      data,
      design,
      data_level = NULL,
      steps_completed = character(),
      active_outcome = NULL,
      weight_cols = character(),
      ratio = NULL,
      seed = NULL,
      extra_cols = NULL,
      enrolled_ids = NULL,
      own_data = FALSE
    )

#### Arguments

- `data`:

  A data.table containing the trial data. A copy is made automatically
  to avoid modifying the caller's data.

- `design`:

  A
  [TTEDesign](https://papadopoulos-lab.github.io/swereg/reference/TTEDesign.md)
  object specifying column mappings.

- `data_level`:

  Character or NULL. If NULL (default), auto-detects based on which
  identifier column exists in data. "person_week" for pre-panel data
  (requires person_id_var), "trial" for post-panel data (requires
  id_var).

- `steps_completed`:

  Character vector of completed workflow steps.

- `active_outcome`:

  Character or NULL, the current outcome for IPCW-PP analysis.

- `weight_cols`:

  Character vector of weight column names created.

- `ratio`:

  Numeric or NULL. If provided, automatically enrolls participants
  (sampling comparison group and creating trial panels). Only valid for
  person_week data. The Baseline treatment section of TTEEnrollment
  states the rule that decides the arm of each candidate person-trial.

- `seed`:

  Integer or NULL. Random seed for enrollment reproducibility.

- `extra_cols`:

  Character vector or NULL. Extra columns to include in trial panels
  during enrollment.

- `enrolled_ids`:

  data.table or NULL. Pre-drawn enrollment IDs from the two-pass
  pipeline. When provided, enrollment skips the comparator draw and uses
  these IDs directly. It MUST carry the trial of each person-trial in
  `enrollment_period_id`.

- `own_data`:

  Logical. If TRUE, takes ownership of the data.table without copying
  it. Use only when the caller will not reuse the data.

------------------------------------------------------------------------

### `TTEEnrollment$s4_prepare_for_analysis()`

Step 4: Prepare the outcome/analysis dataset for one estimand. For
`estimand = "pp"` (default) this calls `$s5_prepare_outcome()` then
`$s6_ipcw_pp()`. For `estimand = "itt"` it calls `$s5_prepare_outcome()`
in ITT mode, which never censors at treatment switching. ITT follow-up
stops at the first absent week after time zero, as PP follow-up does. An
outcome at or after that week is never counted, under either estimand.
ITT skips IPCW, because baseline IPW alone is the valid ITT weight. This
is the recommended way to prepare an enrollment for analysis.

The censoring row stays in `self$data`, and it carries only the exposure
before its boundary. `s5_prepare_outcome()` clips that row at the exact
censoring week, and sets `person_weeks` to the clipped width. The
deviated regime therefore contributes no person-time and no outcome, so
the row cannot attribute a post-deviation outcome to the baseline
treatment. The row keeps every valid week it holds.

Per-protocol follow-up stops at the start of the first discordant week
beyond tolerance, as it stops at the first absent week. That week is not
adherent follow-up, so an outcome in it or later does not count. On a
tie the other boundary labels the stop. An outcome in the week before
the deviation counts, and the row is not censored. A gap or a record end
at the same week is loss. A planned end at the same week is complete
follow-up.

A death stops follow-up under both estimands when the design names
`death_var`. swereg compares the stops in exact weeks. When two are
equal, the order is: the outcome, the death, the administrative or
requested end, loss, deviation. A death that stops follow-up without the
outcome is a competing event. The last row of that person-trial has
`event_death` 1, `event` 0, `censor_loss` 0 and `censor_deviation` 0. A
deviation stops at the start of its week, so a deviation in the week of
death comes before the death. `event_death` is 0 on every row when
`death_var` is NULL, and when the outcome is death from any cause.

The per-protocol censoring weight `ipcw_pp` is the product of three
factors. By default each is fitted in each arm.

- `ipcw_pp_loss` comes from a loss model fitted on the rows without an
  outcome or a competing death. Loss is observed after both events of a
  row.

- `ipcw_pp_deviation` comes from a deviation model fitted on the rows
  without an outcome or a competing death that were not lost. A person
  who is not observed cannot be seen to deviate.

- `ipcw_pp_time_zero` comes from a logistic model of a deviation at time
  zero on the confounders in the last week before time zero and the
  enrollment period. It is fitted on every person-trial in
  `$time_zero_deviation`, including those that keep no row.

The columns `censor_loss` and `censor_deviation` mark the rows that each
row-level cause censors.

#### Usage

    TTEEnrollment$s4_prepare_for_analysis(
      outcome,
      follow_up = NULL,
      estimand = c("pp", "itt"),
      estimate_ipcw_pp_separately_by_treatment = TRUE,
      estimate_ipcw_pp_with_gam = TRUE,
      censoring_var = NULL
    )

#### Arguments

- `outcome`:

  Character scalar. Must be one of `design$outcome_vars`.

- `follow_up`:

  Optional integer. Overrides `design$follow_up_time`.

- `estimand`:

  Character, `"pp"` (per-protocol, default) or `"itt"`
  (intention-to-treat). ITT keeps follow-up through treatment switching,
  and it censors at the first absent week after time zero. It uses
  baseline IPW only (no IPCW); analyse it with
  `$irr(weight_col = "ipw_trunc")`.

- `estimate_ipcw_pp_separately_by_treatment`:

  Logical, default TRUE.

- `estimate_ipcw_pp_with_gam`:

  Logical, default TRUE.

- `censoring_var`:

  `NULL` or `"censor_this_period"`. Any other value stops. The
  per-protocol weights fit one model per cause, and they read
  `censor_loss` and `censor_deviation`, which `s5_prepare_outcome()`
  writes.

------------------------------------------------------------------------

### `TTEEnrollment$s1_impute_confounders()`

Step 1: Impute missing confounders by sampling from observed values.

#### Usage

    TTEEnrollment$s1_impute_confounders(confounder_vars, seed = 4L)

#### Arguments

- `confounder_vars`:

  Character vector of confounder column names to impute.

- `seed`:

  Integer seed for reproducibility (default: 4L).

------------------------------------------------------------------------

### `TTEEnrollment$s2_ipw()`

Step 2: Calculates inverse probability of treatment weights.

Estimates the propensity score P(A=1 \| L_baseline, enrollment period)
via logistic regression on baseline rows only, then computes stabilized
(or unstabilized) IPW. This addresses **baseline** confounding for the
per-protocol analysis pipeline.

The model also holds a term for the enrollment period,
`enrollment_period_id`. The term is a natural spline with 3 degrees of
freedom for 4 or more distinct enrollment periods, and a factor for 2 or
3. The spline cannot be fitted when both of its interior knots, at the
tertiles, are at the first or at the last enrollment period. The term is
then a factor for 4 to 9 enrollment periods, and linear for 10 or more.
The count reads only the rows that the fit uses. A panel with one
enrollment period, or without the column, takes no term.
`$ps_fit$period_term` holds the term, and `""` for none.

Note: This does NOT estimate time-varying treatment weights for
as-treated analysis (Danaei 2013, Section 4.3). As-treated analysis is
not currently implemented.

Robust standard errors for within-person correlation are handled
downstream by `survey::svydesign(ids = ~person_id_var)` in `$irr()`
(Hernan 2008, Danaei 2013).

`$ps_fit` also records `n_dropped_na_snapshot`, the person-trials the
fit leaves out for a missing confounder. The period term, its knots and
the fit read only the rows that stay. The method prints a message when
the count is above zero.

The method stops when a character or factor confounder has fewer than 2
levels on the rows the fit uses. The error names the enrollment, the
model and each such confounder.

#### Usage

    TTEEnrollment$s2_ipw(stabilize = TRUE)

#### Arguments

- `stabilize`:

  Logical, default TRUE.

------------------------------------------------------------------------

### `TTEEnrollment$s3_truncate_weights()`

Step 3: Truncates extreme weights at specified quantiles.

#### Usage

    TTEEnrollment$s3_truncate_weights(
      weight_cols = NULL,
      lower = 0.01,
      upper = 0.99,
      suffix = "_trunc"
    )

#### Arguments

- `weight_cols`:

  Character vector or NULL.

- `lower`:

  Numeric, default 0.01.

- `upper`:

  Numeric, default 0.99.

- `suffix`:

  Character, default "\_trunc".

------------------------------------------------------------------------

### `TTEEnrollment$weight_summary()`

Print weight distribution diagnostics.

#### Usage

    TTEEnrollment$weight_summary()

------------------------------------------------------------------------

### `TTEEnrollment$s1b_fill_followup_confounders()`

Step 1b: Fill the follow-up confounders by carrying the last observed
value forward from the entry-window snapshot.

#### Usage

    TTEEnrollment$s1b_fill_followup_confounders()

------------------------------------------------------------------------

### `TTEEnrollment$clone()`

The objects of this class are cloneable with this method.

#### Usage

    TTEEnrollment$clone(deep = FALSE)

#### Arguments

- `deep`:

  Whether to make a deep clone.

## Examples

``` r
if (FALSE) { # \dontrun{
design <- TTEDesign$new(
  person_id_var = "id",
  treatment_var = "intervention",
  outcome_vars = "death",
  confounder_vars = c("age", "sex"),
  follow_up_time = 52L,
  eligible_var = "eligible"
)

# Enroll via constructor (by enrollment period), then $-chain
enrollment <- TTEEnrollment$new(my_skeleton, design,
  ratio = 2, seed = 4, extra_cols = "isoyearweek"
)
enrollment$
  s2_ipw()$
  s4_prepare_for_analysis(outcome = "death", estimate_ipcw_pp_with_gam = TRUE)
} # }
```
