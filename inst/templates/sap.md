## Title

`[title]`

## Registration

`[registration]`

## Version and date

This is version `[spec_version]` of the statistical analysis plan, dated `[run_date]`.

## Contributors and roles

`[contributors]`

## Background and objectives

`[background]`

`[question]`

`[primary]`

## Data sources

`[data_sources]`

## Target trial protocol

We emulate a sequence of target trials<!-- document one_comparison: of `[intervention]` versus `[comparator]`--><!-- document several_comparisons: in each of `[n_comparisons]` comparisons--> for `[outcome_count]` (Hernán et al. 2008; Hernán and Robins 2016; Cashin et al. 2025). The table below gives the protocol of the target trial and its emulation. The sections that follow give the details.

<!-- document several_comparisons:
The comparisons are:

`[comparison_list]`
-->

| Component | Target trial | Emulation |
|---|---|---|
| Eligibility criteria | Persons who meet the inclusion criteria and none of the exclusion criteria | The same criteria, assessed in register data in every week of the enrollment period. Persons must also be under observation at time zero and have had no study outcome during the enrollment period |
| Treatment strategies | <!-- document one_comparison:`[intervention]` and `[comparator]`--><!-- document several_comparisons:The intervention and the comparator of each comparison--> | The same strategies, identified from the weekly treatment status |
| Assignment | Random assignment to one of the two strategies, without blinding | Assignment to the strategy that the person was on during the enrollment period. Assignment is assumed to be random given the confounders |
| Outcomes | `[outcome_names]` | The same outcomes, as recorded in the registers |
| Follow-up | From assignment until the earliest of the outcome, death, loss to follow-up, the administrative end of study and the horizon | From time zero, the first week after the end of the enrollment period, until the earliest of the same events |
| Causal contrasts | Intention-to-treat effect and per-protocol effect | Observational analogues of both effects |
| Statistical analysis | Comparison of the arms as assigned, and comparison under adherence with adjustment for the determinants of deviation and loss to follow-up | The same analyses, with inverse probability of treatment weights in both and inverse probability of censoring weights in the per-protocol analysis |

## Eligibility criteria and treatment strategies

Persons can become eligible at many calendar times, so we emulate a sequence of trials (Hernán et al. 2008; Danaei et al. 2013; Caniglia et al. 2023). Each trial has an enrollment period of `[width]` weeks, and a new enrollment period starts every `[width]` weeks.<!-- document wide_period: We use enrollment periods of `[width]` weeks instead of 1 week to reduce the number of trials and the computation.--> The trials are numbered in calendar order, and this number is called the trial index. A person can enter several trials, and each entry is counted as a person-trial. The data are weekly, and all eligibility criteria are assessed in every week of the enrollment period. Look-back windows are counted in calendar weeks before the week assessed, and do not include that week.

<!-- document inclusion:
The inclusion criteria are:

`[inclusion_list]`
-->

<!-- document exclusion:
The exclusion criteria are:

`[exclusion_list]`
-->

<!-- document rare_excluded_one:
Persons with the characteristic below are also excluded from all comparisons, because fewer than `[min_n]` persons in the smaller arm of `[decided_by]` had it at baseline.-->
<!-- document rare_excluded_several:
Persons with any of the characteristics below are also excluded from all comparisons, because fewer than `[min_n]` persons in the smaller arm of `[decided_by]` had each of them at baseline.-->

<!-- document rare_excluded:
`[excluded_list]`
-->

<!-- document rare_none_one:
The confounder below is adjusted for. It would have been an exclusion criterion if fewer than `[min_n]` persons in the smaller arm of `[decided_by]` had had it at baseline.

`[kept_list]`
-->

<!-- document rare_none_several:
The confounders below are adjusted for. Each of them would have been an exclusion criterion if fewer than `[min_n]` persons in the smaller arm of `[decided_by]` had had it at baseline.

`[kept_list]`
-->

<!-- begin washout --><!-- begin every_washout -->We apply<!-- end every_washout --><!-- document some_washouts:In `[washout_comparisons]`, we apply--> a new-user criterion, under which a week is ineligible if the person has used `[intervention]` <!-- document finite_look_back:in the preceding `[washout]`--><!-- document lifetime_look_back:at any earlier time--><!-- document several_look_backs:during the look-back period before that week-->.<!-- document merged_washouts: `[other_washout_list]`--><!-- begin lifetime_washout --> With a lifetime washout, a person can start treatment in at most one trial<!-- document several_comparisons: of such a comparison-->. Earlier use of `[intervention]` can be identified only from the start of the data (`[data_start]`), so the lifetime look-back is shortest in the first trial and becomes longer with calendar time.<!-- end lifetime_washout --><!-- document finite_washout: With a finite washout, a person can start treatment again in a later trial after `[washout]` without treatment.--><!-- end washout -->

<!-- document look_back_list:
The look-back period of this criterion is:

`[look_back_list]`
-->

<!-- document other_washouts:
`[other_washout_list]`
-->

In each comparison, the intervention is named first and the comparator second. The weekly treatment status is determined as follows: `[treatment_status]`

## Assignment

Persons are assigned to an arm based on the weeks of the enrollment period in which they are eligible and are on one of the two treatment strategies. They are assigned to the intervention arm if they are on `[intervention]` in at least one of these weeks, and to the comparator arm if they are on `[comparator]` in all of them. Persons without any such week are not eligible for that trial.

All eligible intervention person-trials are enrolled. To limit the computation, we select comparators by incidence density sampling within each trial<!-- document one_ratio:, at a ratio of `[k]`:1--> and with a fixed random seed. The number of comparator person-trials sampled is <!-- document one_ratio:`[k_times]`--><!-- document several_ratios:a fixed multiple of--> the number of intervention person-trials in that trial, or all eligible comparator person-trials if there are fewer. Sampling is stratified by enrollment period and by no other variable. No matched sets are formed, and none are used in the analysis.

<!-- document several_ratios:
The ratio of comparator to intervention person-trials is:

`[ratio_list]`
-->

## Flow of persons and person-trials

<!-- document one_comparison:The table below gives--><!-- document several_comparisons:The tables below give--> the number of persons and person-trials that remain after each eligibility step, over all trials. The steps are applied in the order shown. A person is counted once in the column of persons, even if the person enters several trials. The last two columns give the person-trials of the intervention arm and of the comparator arm. Before any criterion is applied, person-trials without a week on the intervention are counted in the comparator arm.

`[flow_tables]`

The next table gives the number of eligible and enrolled person-trials in each arm, summed over the trials<!-- document several_comparisons: of the comparison-->. Eligible person-trials are those that meet all criteria, before comparators are sampled, and enrolled person-trials are those that are included after sampling.

| Comparison | Arm | Eligible person-trials | Enrolled person-trials |
|---|---|---:|---:|
`[arm_table]`

## Follow-up

Time zero is a landmark, defined as the first week after the end of the enrollment period. Persons enter the trial only if they are still under observation at time zero and have had none of the study outcomes during the enrollment period. The enrollment period therefore contributes no follow-up and no immortal time (Hernán and Robins 2016; Caniglia et al. 2023). Persons with an outcome before the enrollment period are excluded only if this is an eligibility criterion.

Follow-up ends at the earliest of `[outcome]`, death, loss of observation, the administrative end of study (`[end]`) and the horizon<!-- document one_horizon: of `[horizon]`-->.<!-- document several_horizons: The horizons are `[horizon_names]`.--> Loss of observation is defined as the first week after time zero in which the person is not under observation, either because of a gap or because the record has ended. No tolerance is applied to gaps in observation, and outcomes in that week or later are not counted. The end of follow-up is determined to the week.

<!-- document horizon_list:
The horizons of each comparison are:

`[horizon_list]`
-->

In the per-protocol analysis, follow-up also ends at deviation from the assigned treatment, defined as <!-- document one_tolerance:more than `[tolerance]` consecutive weeks--><!-- document zero_tolerance:any week--><!-- document several_tolerances:more consecutive weeks than the tolerance of the arm--> off that treatment.<!-- document arm_tolerances: The tolerance is `[intervention_tolerance]` weeks in the intervention arm and `[comparator_tolerance]` weeks in the comparator arm.--> Weeks with missing treatment status are counted as weeks off the assigned treatment. Follow-up ends at the start of the first week <!-- document some_tolerance:beyond the tolerance--><!-- document zero_tolerance:off the assigned treatment-->, and outcomes in that week or later are not counted (Danaei et al. 2013). In the intention-to-treat analysis, deviation does not end follow-up.

<!-- document tolerance_list:
The tolerance is:

`[tolerance_list]`
-->

For the analysis, follow-up is divided into intervals of `[width]` weeks from time zero. The last interval of a person-trial ends in the week in which follow-up ends.

## Outcomes

The outcomes are:

`[outcome_list]`

<!-- document outcome_codes:Each code includes all codes that start with it.--><!-- document outcome_codes_minus: Codes that start with ! are excluded from the codes listed before them.-->

<!-- document primary_outcome:
The primary outcome is `[primary_outcome]`.
-->

The first occurrence of an outcome at or after time zero is counted. Each comparison is analysed separately for each outcome and each horizon<!-- document horizon_list: that applies to it-->. Death without the outcome is a competing event, and loss of observation is treated as censoring. The risk of an outcome is its cumulative incidence, so a person who dies without the outcome never has it.

## Causal contrasts and identifying assumptions

We consider two estimands (Danaei et al. 2013). The observational analogue of the intention-to-treat effect compares the arms as assigned, regardless of later changes in treatment. The per-protocol effect compares <!-- document one_comparison:sustained `[intervention]` with sustained `[comparator]`--><!-- document several_comparisons:sustained adherence to the intervention with sustained adherence to the comparator-->. Both effects are conditional on being under observation at time zero of each trial and on having no study outcome during the enrollment period.

For both estimands, we report marginal incidence rate ratios (IRRs), together with weighted event counts and rates per `[denominator]` person-years in each arm. We also report the risk difference at the end of follow-up per `[denominator]` persons, and the corresponding number needed to treat for benefit (NNTB) or for harm (NNTH) (Altman 1998). The risk difference is the total effect of the treatment on the outcome. The total effect includes an effect through death, because a treatment that changes mortality also changes how many persons can have the outcome.

Identification relies on consistency, positivity and no unmeasured confounding of treatment assignment given the confounders. The intention-to-treat analysis uses no censoring weights, and therefore also assumes that loss of observation is independent of the outcome. For the per-protocol effect, identification also relies on the inclusion of the common causes of deviation, loss of observation and the outcome in the models for the censoring weights, and on positivity of continued adherence.

To describe adherence, we report the percentage of person-trials in each arm that are still on the assigned treatment, among those still under observation, at weeks 13 and 26 and at every multiple of 52 weeks.

## Weights

<!-- document confounders:
The confounders are:

`[confounder_list]`
-->

In the formulas below, $m$ is the trial, $A_m$ is the assigned arm (1 for the intervention and 0 for the comparator), and $L_{m,0}$ is the vector of confounders at the recruiting week. The recruiting week is the first week of the enrollment period in which the person is eligible and on one of the two treatment strategies. The index of the person is omitted.

We adjust for the confounders using stabilised inverse probability of treatment weights (Hernán et al. 2008). The treatment weights are estimated with a logistic regression of the assigned arm on the confounders, as main effects, and the trial index:

$$
\mathrm{logit}\,\Pr(A_m = 1 \mid L_{m,0}, m) = \gamma_0 + \gamma^\top L_{m,0} + f^{A}(m)
$$

Here $f^{A}$ is a function of the trial index. The model is fitted once to all trials pooled and separately for each comparison. With $\hat{p}_m$ as the fitted probability and $\bar{p}$ as the proportion of person-trials in the intervention arm, the treatment weight is

$$
SW^{A}_m = A_m \frac{\bar{p}}{\hat{p}_m} + (1 - A_m) \frac{1 - \bar{p}}{1 - \hat{p}_m}
$$

The weights standardise both arms to the distribution of the confounders and the trial index in the enrolled person-trials, which are all intervention person-trials and the sampled comparator person-trials of each trial. Both estimands are therefore marginal effects in that population, which differs from the population of all eligible persons and from the treated population.

For the per-protocol effect, we also use stabilised inverse probability of censoring weights, estimated separately in each arm. The censoring weight is the product of three factors, one each for loss of observation, deviation during follow-up and deviation at time zero. Follow-up is divided into intervals. An interval ends early when the value of a confounder differs from the week before, and a new one starts in that week. The confounders are therefore constant within each interval. A deviation at the start of a week is modelled with their values up to the week before. Values recorded in the week of the deviation itself are not used, because weekly data do not show which came first. The model for loss of observation is fitted to the intervals without an outcome or a death. The model for deviation during follow-up is fitted to the intervals without an outcome, a death or loss of observation. Both are discrete-time generalised additive models with a complementary log-log link. For loss of observation or deviation $r$ in interval $j$ of arm $a$, the model is

$$
\mathrm{cloglog}\,\Pr(C^{r}_{m,j} = 1 \mid A_m = a) = s^{r}_{a}(u_{m,j}) + g^{r}_{a}(c_{m,j}) + \alpha^{r\top}_{a} L_{m,j} + \log \Delta_{m,j}
$$

where $u_{m,j}$ is the time since time zero at the start of the interval, $c_{m,j}$ is the calendar period of follow-up, $L_{m,j}$ is the vector of the values of the confounders in the interval, and $\Delta_{m,j}$ is the length of the interval in weeks (Danaei et al. 2013). The numerator models include only the time since time zero. Deviation at time zero is modelled with a logistic regression on the confounders in the last week before time zero and the trial index. This model is fitted to all person-trials, including those without any follow-up because of a deviation at time zero, and its numerator is the proportion of person-trials that deviate at time zero.

The censoring weight of interval $k$ is

$$
SW^{C}_{m,k} = \frac{1 - \bar{d}_a}{1 - \hat{d}_m} \prod_{j=0}^{k-1} \frac{\bar{q}^{L}_{a}(j)}{\hat{q}^{L}_{m,j}} \prod_{j=0}^{k-1} \frac{\bar{q}^{D}_{a}(j)}{\hat{q}^{D}_{m,j}}
$$

where $\hat{d}_m$ is the fitted probability of deviation at time zero and $\bar{d}_a$ is its numerator. The fitted probabilities of remaining free of loss of observation ($L$) and of deviation ($D$) in an interval are $\hat{q}^{L}_{m,j}$ and $\hat{q}^{D}_{m,j}$, and $\bar{q}^{L}_{a}(j)$ and $\bar{q}^{D}_{a}(j)$ are their numerators. The product ends at the interval before $k$. If no person-trial is censored for one of the three reasons, the corresponding factor is 1.

The per-protocol analysis is weighted by the product of the treatment weight and the censoring weight, and the intention-to-treat analysis by the treatment weight. The weights are truncated at the 1st and 99th percentiles, so that a weight outside this range is set to the nearer of the two percentiles (Cole and Hernán 2008). The percentiles of the per-protocol weight are calculated over all intervals of one comparison, outcome and horizon, in both arms and all trials. The intention-to-treat weight is truncated once per comparison.

We assess the balance of the confounders between the arms with standardised mean differences, before weighting and with the truncated treatment weights.

## Models

The outcome model is a weighted quasi-Poisson marginal structural model of the event indicator $Y_{m,j}$ on the assigned arm, with log person-time as the offset (Danaei et al. 2013; Su et al. 2024):

$$
\log \mathrm{E}(Y_{m,j}) = \beta_0 + \beta_1 A_m + h(u_{m,j}) + f(m) + \log(T_{m,j})
$$

Here $T_{m,j}$ is the person-time of the interval, $h$ is a function of the time since time zero at the start of the interval, and $f$ is a function of the trial index. No confounders are included in this model. The exponentiated coefficient of the arm, $\exp(\beta_1)$, is the estimate of the marginal IRR, pooled across trials.

The form of each time term depends on the number of distinct values in the data to which the model is fitted:

| Number of distinct values | Models for loss of observation and deviation during follow-up | Outcome model, treatment model and model for deviation at time zero |
|---|---|---|
| 10 or more | Penalised spline | Natural cubic spline with 3 degrees of freedom |
| 4 to 9 | Natural cubic spline with 3 degrees of freedom | Natural cubic spline with 3 degrees of freedom |
| 2 or 3 | Factor | Factor |
| 1 | No term | No term |

The two interior knots of a natural cubic spline are the tertiles of the data to which the model is fitted. In the treatment model and the model for deviation at time zero, the spline cannot be used if both knots are at the first trial or both are at the last trial. The trial index is then included as a factor if there are 4 to 9 trials, and as a linear term if there are 10 or more.

Calendar time is included as the calendar period in the models for loss of observation and deviation during follow-up. It is included as the trial index in the outcome model, the treatment model and the model for deviation at time zero.

When events are rare, the IRR approximates the marginal hazard ratio (Thompson 1977). Because persons contribute several observations within and across trials, confidence intervals are based on survey-linearised (sandwich) standard errors clustered on the person (Hernán et al. 2008; Danaei et al. 2013).

The risk in each arm is estimated with a weighted Aalen-Johansen estimator on the weekly grid of stop times. Death is a competing event, and the weights are those of the IRR. The risk difference is the risk in the intervention arm minus the risk in the comparator arm. Its confidence interval is the percentile interval of `[n_boot]` bootstrap replicates. In each replicate, persons and not person-trials are resampled, and the same resample is used for both arms. The weights are not re-estimated in the bootstrap.

Confidence intervals are not reported at times by which either arm has no weighted event. The number needed to treat is the negative reciprocal of the risk difference, so positive values indicate benefit. Its confidence interval is reported only when the interval of the risk difference excludes zero.

## Minimum-events rule

<!-- begin rule -->Effect estimates are reported only if at least `[m]` events are expected in each arm in each year of follow-up (the minimum-events rule). The expected number of events of an arm in a 52-week year is calculated under the null hypothesis, as its weighted person-time multiplied by the pooled weighted event rate of both arms. If either arm has fewer expected events in any year up to the horizon, we do not report the IRR, risk difference or number needed to treat<!-- document exempt:, except in an exempt comparison-->. The rule is applied to the per-protocol analysis with truncated weights, and the decision also applies to the intention-to-treat analysis and to the analyses with untruncated weights. Whether a year meets the rule depends on the observed events, because they determine the pooled event rate.<!-- document part_year: If the horizon is not a whole number of years, the estimate is reported only if the estimate at the next whole year meets the rule.--><!-- end rule -->

<!-- document rule_off:
The minimum number of expected events per arm in each year of follow-up is set to 0, so no estimates are withheld.
-->

<!-- document exempt:
`[exempt_list]`
-->

<!-- document withheld:
The estimates below do not meet the rule and are not reported. The longest reportable horizon is the longest horizon at which the estimate meets the rule for that comparison and outcome.

`[withheld_list]`
-->

<!-- document not_reported:
`[not_reported_list_sap]`
-->

<!-- document none_withheld:
No estimates are withheld.
-->

<!-- document subgroups_withheld:
This refers to the estimates in all persons of a comparison. In subgroup analyses, the rule is also applied to each level of the subgroup.
-->

## Estimation framework, confidence level and multiplicity

The aim of the analysis is to estimate the effects and their precision. No hypothesis of superiority, equivalence or non-inferiority is tested, and no threshold for statistical significance is set. All confidence intervals are two-sided `[conf_level]`% intervals. No correction is made for multiple comparisons, outcomes or horizons.

## Missing data

Missing confounder values at the recruiting week are imputed once, with a hot-deck draw from the observed values of that confounder. A later missing weekly value takes the last observed value of the same person from the recruiting week on, before follow-up is divided into intervals. The confidence intervals do not account for the uncertainty of the imputation. Weeks with missing treatment status are not used for assignment, and during follow-up they are counted as weeks off the assigned treatment. The number of missing values of each confounder at the recruiting week is reported.

## Subgroups

<!-- document subgroups:
We assess effect modification by `[subgroups]` with Wald tests of the interaction between treatment and subgroup, and estimate the IRR within each subgroup level. Both are done for the per-protocol and the intention-to-treat analyses. Observations with a missing subgroup value are not included in the analyses of that subgroup.

Within each subgroup level, we also estimate the risk in each arm, the risk difference and the risk ratio at each horizon, for both analyses. One joint Wald test assesses whether the risk difference is the same in all levels of a subgroup, on the additive scale. It tests the differences between the risk difference of each level and that of the first level, with their covariance over the bootstrap replicates. All levels use the same resamples of persons. The ratio of the risk ratios of two levels is a secondary measure, on the multiplicative scale. It is reported with a confidence interval and without a test.
-->

<!-- document subgroups_withheld:
The minimum-events rule is applied to each subgroup level. A level that the rule withholds has no IRR, risk, risk difference or risk ratio. The comparisons with that level and both tests of effect modification of its subgroup are then withheld too.
-->

<!-- document no_subgroups:
No subgroup analyses are planned.
-->

## Sensitivity analyses

As a sensitivity analysis, we repeat the per-protocol and the intention-to-treat analyses with untruncated weights (Cole and Hernán 2008). A difference between the truncated and untruncated estimates of an estimand is taken to indicate unstable weights.

## Negative control exposures

We use `[nce]` as a negative control exposure, which is an exposure that shares the confounding of `[intervention]` but is not expected to affect `[outcome]`. The trials of the negative control exposure have their own population and eligibility criteria, and the same weights and analysis as the trials of `[intervention]`. They therefore test whether the design and the confounders control this type of confounding, although not in the same persons. An association of the negative control exposure with `[outcome]` may indicate residual confounding or other bias.

## Software

The analyses are done in R with the swereg package, version `[swereg_version]`, which is used for the trial emulation, the weighting and the estimation. The models for loss of observation and deviation during follow-up are fitted with the mgcv package, and the outcome model with the survey package. The swereg package has been validated against simulated data with known true effects and against the TrialEmulation package (Su et al. 2024).
