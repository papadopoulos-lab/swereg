<!-- paragraph trial_design -->
We {{emulate|emulated}} sequential target trials<!-- begin one_comparison --> of `[intervention]` versus `[comparator]`<!-- end one_comparison --><!-- document several_comparisons: across `[n_comparisons]` comparisons--> for <!-- begin article -->`[outcome]`<!-- end article --><!-- document always:`[outcome_count]`--> (Hernán et al. 2008; Hernán and Robins 2016; Cashin et al. 2025).

<!-- paragraph protocol -->
| Component | Target trial | Emulation |
|---|---|---|
<!-- use protocol_eligibility -->
| Treatment strategies | <!-- document one_comparison:`[intervention]` and `[comparator]`--><!-- document several_comparisons:The intervention and the comparator of each comparison--> | The same strategies, identified from the weekly treatment status |
| Assignment | Random assignment to one of the two strategies, without blinding | Assignment to the strategy that the person was on during the enrollment period. Assignment is assumed to be random given the confounders |
<!-- use protocol_outcomes -->
| Follow-up | From assignment until the earliest of the outcome, death, loss to follow-up, the administrative end of study and the horizon | From time zero, <!-- use time_zero_week -->, until the earliest of the same events |
| Causal contrasts | Intention-to-treat effect of the strategies as assigned, and per-protocol effect of the strategies as sustained | Observational analogues of both effects |
| Statistical analysis | Comparison of the arms as assigned, and comparison under adherence with adjustment for the determinants of deviation and loss to follow-up | The same analyses, with inverse probability of treatment weights in both and inverse probability of censoring weights in the per-protocol analysis |

<!-- paragraph protocol_outcomes -->
| Outcomes | `[outcome_names]` | The same outcomes, as recorded in the registers |

<!-- paragraph protocol_eligibility -->
| Eligibility criteria | Persons who meet the inclusion criteria and none of the exclusion criteria | Weekly register assessments. Persons must be under observation at time zero and free of study outcomes during the enrollment period<!-- document omitted_outcomes:, including `[omitted_in_cell]`--> |

<!-- paragraph comparisons -->
The study {{has|had}} these comparisons:

<!-- paragraph outcomes -->
The following {{counts|counted}} as an outcome:

<!-- paragraph eligibility -->
One trial {{starts|started}} in each consecutive `[width]`-week enrollment period. We {{assess|assessed}} eligibility weekly (Danaei et al. 2013).

<!-- paragraph rare_criterion -->
If <!-- use rare_minimum --> {{have|had}} a candidate characteristic at baseline, everyone with it {{is|was}} excluded from every comparison.

<!-- paragraph rare_excluded -->
This rule {{excludes|excluded}} people with:

<!-- paragraph rare_kept -->
This rule {{excludes|excluded}} nobody.

<!-- paragraph washout -->
<!-- begin washout -->The new-user criterion<!-- document some_washouts: in `[washout_comparisons]`--> {{excludes|excluded}} <!-- document lifetime_look_back:prior -->use of `[intervention]`<!-- begin finite_look_back --> in the preceding `[washout]`<!-- end finite_look_back --><!-- document several_look_backs: during the look-back period-->.<!-- begin lifetime_washout --> A lifetime look-back {{starts|started}} with the records (`[data_start]`).<!-- end lifetime_washout --><!-- end washout --><!-- document table_washouts: The eligibility table gives the criteria on earlier treatment`[table_comparisons]`.--><!-- document open_entry: People with earlier use of the intervention {{can|could}} enter`[open_comparisons]`.-->

<!-- paragraph assignment -->
Assignment {{uses|used}} the eligible weeks of the enrollment period on either strategy. We {{assign|assigned}} people to the intervention arm if they {{are|were}} <!-- use assignment_rule -->

<!-- paragraph no_matches -->
No matched sets {{are|were}} formed

<!-- paragraph comparator_draw -->
All intervention person-trials {{enter|entered}}. Within each trial, we {{draw|drew}} comparators by seeded incidence density sampling<!-- begin one_ratio -->, up to `[k]`:1<!-- end one_ratio -->.

<!-- paragraph time_zero -->
Time zero {{is|was}} a landmark, <!-- use time_zero_week -->. Entry {{requires|required}} observation in that week and no study outcome during the enrollment period<!-- document omitted_outcomes:, including `[omitted_outcomes]`--> (Caniglia et al. 2023).

<!-- paragraph competing_death -->
<!-- begin competing --><!-- use death_event -->, so the risk difference {{is|was}} a <!-- use through_death -->.<!-- end competing --><!-- document death: <!-- use no_competing_death -->-->

<!-- paragraph no_competing_death -->
When death {{is|was}} the outcome, it {{has|had}} no competing event.

<!-- paragraph first_occurrence -->
Each analysis counts the first outcome from time zero.

<!-- paragraph follow_up -->
Follow-up {{ends|ended}} at the earliest of `[outcome]`,<!-- begin competing --> death,<!-- end competing --> loss to follow-up, the administrative end (`[end]`) and the horizon<!-- begin one_horizon --> of `[horizon]`<!-- end one_horizon -->.<!-- document several_horizons: The horizons {{are|were}} `[horizon_names]`.-->

<!-- paragraph deviation -->
In the per-protocol analysis, we {{censor|censored}} a person in the first week off the assigned strategy<!-- document some_tolerance: beyond the tolerance-->.<!-- begin arm_tolerances --> The tolerance {{is|was}} `[intervention_tolerance]` consecutive weeks in the intervention arm and `[comparator_tolerance]` in the comparator arm.<!-- end arm_tolerances --> <!-- use missing_status -->

<!-- paragraph missing_status -->
A week with missing treatment status {{counts|counted}} as off the strategy.

<!-- paragraph follow_up_intervals -->
Follow-up {{is|was}} divided into intervals of `[width]` weeks from time zero.

<!-- paragraph outcome_codes -->
<!-- document outcome_codes:A code includes all codes that start with it.--><!-- document outcome_codes_minus: A code after `[code_mark]` is excluded.-->

<!-- paragraph estimands -->
The intention-to-treat analysis {{compares|compared}} the strategies as assigned. The per-protocol analysis {{compares|compared}} sustained <!-- begin one_comparison -->`[intervention]` with sustained `[comparator]`<!-- end one_comparison --><!-- document several_comparisons:strategies-->.

<!-- paragraph effects -->
Both analyses {{estimate|estimated}} the risk difference per `[denominator]` persons, the risk ratio<!-- begin competing -->,<!-- end competing --><!-- document no_competing: and--> the number needed to treat (NNT) (Altman 1998)<!-- begin competing --> and the risk difference for death without the outcome<!-- end competing -->. For the per-protocol analysis with truncated weights, we {{report|reported}} observed events and weighted rates per `[denominator]` person-years by arm.

<!-- paragraph adherence -->
We assess adherence among those observed at weeks 13 and 26 and at multiples of 52.

<!-- paragraph identification -->
Both analyses {{assume|assumed}} <!-- use assumptions -->

<!-- paragraph assumptions -->
consistency, positivity, exchangeability given the `[confounders]`, the same risk late in follow-up whether people entered early or late, and no treatment effect on reaching time zero.

<!-- paragraph independent_loss -->
Intention-to-treat {{assumes|assumed}} loss independent of the outcome.

<!-- paragraph identification_pp -->
The per-protocol analysis {{requires|required}} exchangeable censoring

<!-- paragraph continued_adherence -->
 and positivity of adherence.

<!-- paragraph treatment_weights -->
Stabilised treatment weights <!-- use treatment_model --> `[confounders]` and the trial index (calendar time)

<!-- paragraph standardisation -->
Risks {{are|were}} standardised to the enrolled person-trials.

<!-- paragraph treatment_fit -->
, separately in each comparison.

<!-- paragraph skipped_cause -->
If no person-trial in a group is censored for a given cause, its factor is one and no model is fitted.

<!-- paragraph planned_censoring -->
With the default settings, s2 will fit the censoring models `[arms]`. It will use `[models]` for loss to follow-up and deviation during follow-up.

<!-- paragraph censoring_weights -->
The per-protocol analysis {{uses|used}} censoring weights for <!-- use censoring_causes -->. `[censoring_settings]`

<!-- paragraph confounder_change -->
<!-- use early_change -->, and a new one {{starts|started}} in that week. <!-- use values_before --> Values recorded in the week of the deviation itself <!-- use same_week -->

<!-- paragraph time_zero_model -->
The model for deviation at time zero {{is|was}} a logistic regression on the confounders in the last week before time zero and the trial index.

<!-- paragraph discrete_time -->
The loss and deviation models {{include|included}} the updated confounders, <!-- use follow_up_terms -->.

<!-- paragraph truncation -->
We {{truncate|truncated}} the <!-- use truncated_product -->, at the <!-- use truncation_limits --> (Cole and Hernán 2008).

<!-- paragraph balance -->
We {{assess|assessed}} balance with standardised differences.

<!-- paragraph time_terms -->
The form of each time term depends on the number of distinct values in the fitted data:

| Number of distinct values | Models for loss to follow-up and deviation during follow-up | Treatment model and model for deviation at time zero |
|---|---|---|
| 10 or more | Penalised spline for an additive model, otherwise as in the next column | Natural cubic spline with 3 degrees of freedom, or a linear term if the spline cannot be fitted |
| 4 to 9 | As in the next column | Natural cubic spline with 3 degrees of freedom, or a factor if the spline cannot be fitted |
| 2 or 3 | Factor | Factor |
| 1 | No term | No term |

<!-- paragraph risk -->
We {{estimate|estimated}} the risk in each arm with the weighted Aalen-Johansen estimator. The `[conf_level]`% confidence intervals (CIs) {{are|were}} percentile intervals from <!-- use replicates --> of persons, with fixed weights.

<!-- paragraph nnt -->
<!-- use interval_events --><!-- begin sequential --> The NNT {{is|was}} <!-- use nnt_definition -->, reported only if the CI of the risk difference {{excludes|excluded}} zero.<!-- end sequential -->

<!-- paragraph interval_events -->
We {{report|reported}} a CI only if both arms {{have|had}} weighted events.

<!-- paragraph minimum_events -->
<!-- begin rule -->Each arm<!-- document exempt:, unless exempt,--> {{needs|needed}} at least `[m]` expected events in each 52-week year of follow-up. Under the null, the expected events of an arm {{are|were}} <!-- use null_rate --> If a year up to the horizon {{fails|failed}}, the risks<!-- begin nnt -->, risk contrasts and NNT<!-- end nnt --><!-- document no_nnt: and risk contrasts--> {{are|were}} withheld and marked NE.

<!-- paragraph rule_estimands -->
<!-- begin sequential -->The decision for the per-protocol analysis with truncated weights {{applies|applied}} to intention-to-treat and untruncated weights.<!-- end sequential -->

<!-- paragraph part_year -->
If a horizon {{is|was}} not a whole number of years, the next whole year {{must|had to}} pass.

<!-- paragraph observed_events -->
Whether a year {{passes|passed}} <!-- use observed_rate -->

<!-- paragraph rule_off -->
No minimum-events rule {{applies|was applied}}.

<!-- paragraph withheld -->
The following estimates {{are|were}} withheld:

<!-- paragraph none_withheld -->
No estimates {{are|were}} withheld

<!-- paragraph none_withheld_overall -->
No overall estimates {{are|were}} withheld

<!-- paragraph overall -->
This refers to the estimates in all persons of a comparison.

<!-- paragraph rule_levels -->
The rule {{is|was}} also applied to each subgroup level.

<!-- paragraph confidence -->
We report two-sided `[conf_level]`% confidence intervals. <!-- use multiplicity -->

<!-- paragraph imputation -->
A missing confounder value at baseline {{is|was}} replaced by one random draw from the observed values (hot-deck imputation). <!-- use last_observed -->.

<!-- paragraph missing_values -->
Weeks with missing treatment status do not determine assignment.

<!-- paragraph effect_modification -->
We {{assess|assessed}} effect modification by `[subgroups]` on the risk difference scale

<!-- paragraph missing_subgroup -->
Observations with a missing subgroup value are not included in the analyses of that subgroup.

<!-- paragraph subgroup_risk -->
Within each level of `[subgroups]`, we {{estimate|estimated}} <!-- use subgroup_estimates -->

<!-- paragraph subgroup_test -->
<!-- use joint_test --> It {{tests|tested}} the <!-- use level_comparison -->, with their covariance over the bootstrap replicates.

<!-- paragraph subgroup_ratio -->
<!-- use relative_modification --> {{is|was}} a secondary measure, on the multiplicative scale. We {{report|reported}} any available CI without testing.

<!-- paragraph subgroup_rule -->
The minimum-events rule also {{applies|applied}} to each level. If it {{withholds|withheld}} a level, its comparisons with other levels and the joint test {{are|were}} withheld too.

<!-- paragraph no_subgroups -->
No comparison of effects between subgroups is planned.

<!-- paragraph sensitivity -->
<!-- begin sequential -->We {{repeat|repeated}} both analyses with untruncated weights.<!-- end sequential --><!-- document ccw:<!-- use ccw_sensitivity -->--><!-- document sensitivity_comparisons: <!-- use sensitivity_comparisons -->-->

<!-- paragraph negative_control -->
As a negative control, we {{analyse|analysed}} `[nce]` with the same methods.

<!-- paragraph software -->
We {{use|used}} R and the package swereg<!-- document always:, version `[swereg_version]`-->. <!-- begin sequential --><!-- use coverage_sequential --><!-- end sequential -->

<!-- paragraph coverage_sequential -->
In 200 [simulated data sets](https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#coverage-calibration) per setting, 92% to 98% of its 95% confidence intervals contained the exact risk difference.

<!-- paragraph landmark -->
<!-- use entry --> <!-- use prior_outcome -->

<!-- paragraph rare_basis -->
decided from baseline counts in the eligible population, before the comparator draw and without follow-up outcomes

<!-- paragraph adjustment_models -->
The adjustment set enters the treatment model and the per-protocol censoring models. The treatment model and the time-zero censoring model add the trial index. The loss and deviation censoring models add <!-- use follow_up_terms -->.

<!-- paragraph rare_count -->
A person {{counts|counted}} once in an arm when any of her eligible person-trials in that arm {{holds|held}} the condition at its recruiting-week confounder snapshot. <!-- use both_arms -->

<!-- paragraph rare_threshold -->
<!-- use rare_candidate --> of `[driving]` <!-- use exclusion_rule -->

<!-- paragraph rare_design -->
A pre-specified rare-condition rule {{is|was}} {{declared|applied}}, with a threshold of `[min_n]` persons. The rule {{will be|was}} <!-- use rare_basis -->. The counts {{will be|were}} of eligible persons per arm in `[driving]`: `[drivers]`.

<!-- paragraph rare_decision -->
<!-- use rare_candidate --> {{will become|became}} an exclusion criterion of every comparison. Every other candidate {{will stay|stayed}} a confounder.

<!-- paragraph rare_inherit -->
The comparisons that {{do|did}} not drive the rule {{will inherit|inherited}} its decision and the adjustment set of `[driving]`.

<!-- paragraph rare_protocol_excluded -->
These exclusions come from the pre-specified rare-condition rule. A condition held by fewer than `[min_n]` persons in at least one arm of `[driving]` <!-- use exclusion_rule -->

<!-- paragraph rare_protocol_kept -->
The pre-specified rare-condition rule excluded no condition. Each candidate was held by at least `[min_n]` persons at baseline in every arm of `[driving]`, so every candidate stayed a confounder.

<!-- paragraph rare_protocol_design -->
A randomised trial would fix these criteria in advance; the emulation sets them for feasibility.

<!-- paragraph target_enrolled -->
Every intervention individual entered its trial.

<!-- paragraph target_adjustment -->
Inverse probability weighting then adjusted for confounding by the remaining measured confounders, taken at the recruiting week, and by the enrollment period.

<!-- paragraph target_missing -->
Missing entry value: single imputation by the plan's impute_fn; the default performs one hot-deck draw via $s1_impute_confounders().
Missing follow-up value: carried forward from the last observed value via $s1b_fill_followup_confounders().
Counts of filled rows and person-trials per enrollment: tteenrollment_fill_summary().

<!-- paragraph target_draw_size -->
In enrollment %s, the draw took %s <!-- use draw_multiple -->.

<!-- paragraph target_period -->
Each sequential trial was one enrollment period of `[width]`. The sampling was stratified by trial, and not by week. The entry weeks of two individuals in one trial therefore differed by up to `[wait]``[unit]`<!-- use draw_stratum -->

<!-- paragraph target_week -->
Each sequential trial was one entry week, so the sampling was stratified by week. <!-- use draw_stratum -->

<!-- paragraph target_pairing -->
The draw took one sample per trial. It attached no comparator individual to an intervention individual, so it formed no matched set. No later step conditions on one. <!-- use repeat_person -->

<!-- paragraph target_seed -->
The draw ran from a stated seed.

<!-- paragraph target_draw -->
Comparator individuals entered by <!-- use draw_method -->.

<!-- paragraph target_cap -->
Where a trial held fewer comparator individuals than that, the draw took all of them.

<!-- paragraph target_follow_up -->
<!-- use follow_up_start --> <!-- use stopping_events --> the administrative end of the data, and the end of the follow-up horizon. <!-- use target_deviation_stop --> first week beyond the arm's tolerance. <!-- use target_no_time -->.

<!-- paragraph target_pp -->
The per-protocol estimand censors an individual when <!-- use target_off_strategy --> exceeds the arm's tolerance. A missing treatment status counts as off the strategy. It weights by the inverse probability of remaining uncensored. This adjusts for the potential informativeness of that censoring (Hernán and Robins, 2016; Danaei et al., 2013).

<!-- paragraph target_itt -->
The intention-to-treat estimand keeps an individual in the assigned arm for the whole of follow-up. It weights by the baseline inverse probability of treatment alone.

<!-- paragraph target_treatment -->
Treatment weights were estimated using stabilized inverse probability weights derived from a logistic regression model for the probability of treatment assignment conditional on measured baseline confounders and the enrollment period, fitted on baseline rows only.

<!-- paragraph target_censoring -->
Per-protocol follow-up was censored at protocol deviation, a run of discordant weeks longer than the arm's tolerance, and at loss to follow-up. Inverse probability of censoring weights adjusted for informative censoring. The estimator follows Hernán and Robins (2016) and Danaei et al. (2013). <!-- use skipped_cause --> The censoring weight was the product of three factors.

<!-- paragraph target_loss -->
The first factor came from a model for loss to follow-up, fitted on the follow-up intervals without an outcome event or a death. The second factor came from a model for protocol deviation, fitted on the intervals without an outcome event or a death that were not lost to follow-up. Both were complementary log-log models with a person-time offset.

<!-- paragraph target_change -->
Each included the most recently updated confounder values and two time terms: the time since time zero, and the calendar period of follow-up. A follow-up interval ended early when a confounder value differed from the week before, and a new one started in that week. A deviation at the start of a week was therefore modelled with the confounder values up to the week before. Values recorded in the week of the deviation <!-- use same_week -->

<!-- paragraph target_time_terms -->
In a generalized additive model, a time term was a smooth function when it had 10 or more distinct values in the model's data. Otherwise, with 4 or more distinct values it was a natural cubic spline with 3 degrees of freedom. If this spline could not be fitted, a factor or a linear term replaced it. With 2 or 3 it was a categorical term, and with one value it was omitted.

<!-- paragraph target_time_zero_model -->
The numerator of each of these two factors came from a second model that included the time since time zero and the same log interval length offset. The third factor came from a logistic model for a deviation at time zero, conditional on the confounders in the last week before time zero and the enrollment period. Where fitted, it used every person-trial of the arm, including those whose deviation at time zero left them no follow-up. Its numerator was the proportion of those person-trials that did not deviate at time zero. The deviation model was fitted only on intervals not lost to follow-up. The product of the three modelled uncensoring probabilities was therefore the joint probability of remaining uncensored.

<!-- paragraph target_truncation -->
To reduce the influence of near-violations of the positivity assumption, the treatment weight was truncated at the <!-- use truncation_limits --> for the intention-to-treat analysis. For the per-protocol analysis, the product of the untruncated treatment weight and the censoring weight was truncated at the same percentiles.

<!-- paragraph target_effects -->
The absolute effect was <!-- use risk_difference --> <!-- use target_risk -->

<!-- paragraph target_risk -->
The relative effect was the ratio of those risks. The risk was the weighted cumulative incidence of the outcome, from the Aalen-Johansen estimator. Loss to follow-up censored follow-up.<!-- begin competing --> <!-- use death_event -->, so the risk difference was a total effect, which includes an effect of the treatment through death.<!-- end competing --><!-- document death: <!-- use no_competing_death -->-->

<!-- paragraph target_bootstrap -->
<!-- use target_interval --> The number needed to treat {{is|was}} <!-- use nnt_definition -->, reported as the number needed to treat for benefit or for harm according to its sign.

<!-- paragraph target_interval -->
The `[conf_level]`% confidence interval of the risk difference was the percentile interval of <!-- use replicates --> that resampled persons, not person-trials.

<!-- paragraph target_assignment -->
Arm assignment within a period used only the weeks in which the person was eligible and on one of the two protocol arms. A person entered the intervention arm if at least one of those weeks was on the intervention treatment. A person entered the comparator arm if all of those weeks were on the comparator treatment. A person with no such week was ineligible for that period's trial and entered neither arm. Follow-up started at time zero.

<!-- paragraph target_width -->
The enrollment period width, `[width]`, determines the granularity of sequential trial entry. A narrower period shortens the wait between the recruiting week and time zero, at the cost of fewer eligible individuals per trial. No grace period was implemented. The period provides slack for the timing of initiation at enrollment only.

<!-- paragraph target_deviation -->
Per-protocol follow-up stopped at the <!-- use target_tolerance --> A missing treatment status counted as off the strategy.

<!-- paragraph target_stops -->
Follow-up (6d): <!-- use follow_up_start --> <!-- use stopping_events --> administrative censoring, or the pre-specified maximum follow-up duration. <!-- use target_deviation_stop --> <!-- use target_tolerance --> <!-- use target_no_time -->, and the censoring weights included it (6h).

<!-- paragraph target_imputation -->
Missing baseline confounder values were singly imputed at trial entry by the plan's impute_fn; the default is a single hot-deck draw from the observed distribution of that confounder. A later missing weekly value was carried forward from the last observed value of the same person, from the recruiting week on. A person-trial kept its imputed entry value until the first week with an observed value. The count of filled rows and person-trials was reported per enrollment by tteenrollment_fill_summary().

<!-- paragraph target_analysis -->
Analysis (6h): The analysis followed the two-stage weighting approach described in items 6c and 6f. It combined baseline inverse probability of treatment weights with censoring weights for the per-protocol estimand (Hernán and Robins, 2016; Danaei et al., 2013). The censoring weight had one factor each for loss to follow-up, protocol deviation and deviation at time zero.

<!-- paragraph target_alternative -->
The alternative keeps every eligible non-initiator and adjusts with inverse probability weighting alone (Danaei et al., 2013).

<!-- paragraph target_computation -->
The draw bounds the computation for a large registry dataset.

<!-- paragraph target_weighting -->
Inverse probability weighting on <!-- use adjustment_week --> then adjusted for confounding.

<!-- paragraph draw_stratum -->
The draw read no other variable.

<!-- paragraph follow_up_start -->
Follow-up started at time zero. <!-- use landmark -->

<!-- paragraph spec_calendar -->
Adjusted for in the treatment model and the time-zero censoring model through a term in the trial: a natural spline for 4 or more trials, a factor for 2 or 3 trials, and no term for 1 trial. Also adjusted for in the denominators of the loss and deviation censoring models, through a term in the calendar period of follow-up. In each model, <!-- use spline_replacement --> a natural spline that cannot be fitted.

<!-- paragraph protocol_draw -->
Comparator draw: <!-- use draw_method -->

<!-- paragraph protocol_pairing -->
Comparator pairing: none, so no matched set exists and no later step conditions on one

<!-- paragraph protocol_adjustment -->
Confounding adjustment: inverse probability weighting on <!-- use adjustment_week -->

<!-- paragraph protocol_ratio -->
Relative effect: risk ratio at the end of follow-up

<!-- paragraph protocol_draw_size -->
Comparator draw size: `[ratio]` <!-- use draw_multiple -->, capped at the comparators that trial holds

<!-- paragraph protocol_follow_up -->
<!-- use stopping_events --> the administrative end of the data and the horizon. Per-protocol follow-up also stops at protocol deviation

<!-- paragraph protocol_treatment -->
Treatment weights: stabilized inverse probability weights from a logistic model with a term for the enrollment period, fitted on the baseline rows

<!-- paragraph protocol_censoring -->
Censoring weights (per-protocol): inverse probability of censoring weights from three models, one each for loss to follow-up, protocol deviation and protocol deviation at time zero. `[censoring_settings]` <!-- use skipped_cause --> The time-zero model also holds a term for the enrollment period

<!-- paragraph protocol_truncation -->
Truncation: the <!-- use truncated_product -->, at the <!-- use truncation_limits -->

<!-- paragraph protocol_effect -->
Absolute scale: risk difference<!-- begin competing -->, with death without the outcome as a competing event,<!-- end competing --> and a percentile interval from <!-- use boot_person --> persons.<!-- begin competing --> It is a <!-- use through_death --><!-- end competing --><!-- document death: <!-- use no_competing_death -->-->

<!-- paragraph protocol_minimum -->
<!-- use protocol_threshold -->, computed under the null as the <!-- use protocol_expected -->

<!-- paragraph protocol_rule_off -->
<!-- use protocol_threshold -->, so no estimate is withheld. The expected events are computed under the null as the <!-- use protocol_expected -->

<!-- paragraph protocol_subgroup_rule -->
. Its subgroup estimates and joint tests read NE too`[exception]`. The estimates for a subgroup level also read NE when that level fails the rule`[exception]`. The joint test of equal risk differences reads NE when any level fails`[exception]`

<!-- paragraph protocol_withheld -->
. Follow-up years are `[weeks]` weeks from time zero. When any year up to the horizon fails, `[exception]`<!-- use risk_contrasts --> read NE

<!-- paragraph protocol_threshold -->
Minimum-events rule: at least <!-- use threshold -->

<!-- paragraph protocol_expected -->
pooled weighted event rate of both arms times the weighted person-years of the arm

<!-- paragraph draw_method -->
incidence density sampling within each sequential trial

<!-- paragraph target_minimum -->
A prespecified reporting rule, the minimum-events rule, required at least <!-- use threshold -->

<!-- paragraph target_null -->
The expected events of an arm in a year were computed under the null: <!-- use null_rate -->

<!-- paragraph target_year -->
<!-- use year_rule -->

<!-- paragraph target_withheld -->
When any year failed the rule, `[exception]`<!-- use risk_contrasts --> were withheld.

<!-- paragraph target_subgroup_rule -->
The subgroup estimates and joint tests were withheld too. A subgroup level that failed the rule lost its estimates. The joint test was withheld when any level failed.

<!-- paragraph target_reporting -->
Events, person-time and rates were still reported. <!-- use target_rule_limits -->

<!-- paragraph target_rule_limits -->
Which years passed depended on the observed events, through the pooled rate. The rule was a reporting rule and did not guarantee precision or coverage.

<!-- paragraph osf_withheld -->
The estimates below are withheld. The longest reportable horizon is the longest horizon at which the estimate passes the rule for that comparison and outcome.

<!-- paragraph osf_tolerance -->
In `[comparison]`, the tolerance is `[intervention_tolerance]` in the intervention arm and `[comparator_tolerance]` in the comparator arm.

<!-- paragraph osf_design -->
The study emulates a sequence of target trials in register data. Calendar time `[years]` is divided into consecutive enrollment periods of `[width]` weeks, and one trial starts in each enrollment period`[comparisons]`. Eligibility is assessed in every week, and a `[person]` can enter more than one trial.

<!-- paragraph osf_treatment -->
Each `[person]` is assigned to a treatment strategy based on treatment during the enrollment period, as described under 'Measured variables/Exposures'.

<!-- paragraph osf_time_zero -->
Time zero is <!-- use time_zero_week --> in both arms. Only `[persons]` who are still under observation at time zero, and who have none of the outcomes listed under 'Measured variables/Outcomes'`[omitted]` during the enrollment period, enter the trial. A `[person]` with an outcome before the enrollment period is excluded only if this is an eligibility criterion.

<!-- paragraph osf_follow_up -->
Follow-up starts at time zero and ends at the first of the following: the outcome; death; loss to follow-up, defined as the first week after time zero without observation; `[admin]`; and the end of the analysis horizon.<!-- begin competing --> <!-- use death_event -->, and not censoring.<!-- end competing --><!-- document death: <!-- use no_competing_death -->--> The horizons are `[horizons]`.`[scope]`

<!-- paragraph osf_deviation -->
Under the per-protocol estimand, follow-up also ends at deviation, defined as the first week off the assigned strategy beyond the tolerance of the arm. Weeks with a missing treatment value are counted as weeks off the assigned strategy. Under the intention-to-treat estimand, <!-- use itt_deviation -->

<!-- paragraph osf_zero_tolerance -->
The tolerance is 0 weeks in all arms, so any week off the assigned strategy is a deviation.

<!-- paragraph osf_draw -->
In each comparison and each trial, every eligible `[person]` in the intervention arm is enrolled. Comparators are sampled at random within each trial from the eligible `[persons]` in the comparator arm: `[ratio]`, or all of them if there are fewer. <!-- use no_matches -->, and none are used in the analysis.

<!-- paragraph osf_size -->
A `[person]` can enter several trials, so the number of person-trials can exceed the number of `[persons]`. The number of person-trials in each comparison depends on the data and on this sampling.

<!-- paragraph osf_assignment -->
Assignment is based on the weeks <!-- use osf_eligible_weeks -->. A `[person]` is assigned to the intervention arm if <!-- use assignment_rule --> A `[person]` without any such week does not enter that trial. Because eligibility is assessed week by week, a treatment started earlier in the enrollment period can make a later week ineligible.

<!-- paragraph osf_rare_covariate -->
A rare confounder can become an exclusion criterion instead, by the rule under 'Data inclusion and exclusion'.

<!-- paragraph osf_rare_condition -->
A rare condition can become an exclusion criterion instead of a confounder, by the rule under 'Data inclusion and exclusion'.

<!-- paragraph osf_recruiting -->
Each confounder is measured at the recruiting week, defined as the first week <!-- use osf_eligible_weeks -->.

<!-- paragraph osf_weights -->
The `[estimands]` effects are estimated. <!-- use osf_treatment_weights --> <!-- use osf_censoring --> <!-- use osf_change --> <!-- use osf_time_zero_model --> <!-- use osf_truncation -->

<!-- paragraph osf_effects -->
The effects are the risk difference and risk ratio at the end of each horizon. The weighted Aalen-Johansen estimator<!-- begin competing --> treats death without the outcome as a competing event. The risk difference is therefore a <!-- use through_death --><!-- end competing --><!-- document no_competing: gives the risks-->. <!-- use osf_bootstrap -->

<!-- paragraph osf_balance -->
Confounder balance is reported as standardized mean differences before and after weighting, together with the distribution of the weights.

<!-- paragraph osf_intervals -->
Follow-up is split into intervals of `[width]` weeks from time zero. An interval ends early where a confounder changes. The <!-- use follow_up_models --> include the log length of each interval as an offset. The treatment model and the model for deviation at time zero are logistic regressions with one observation per person-trial.

<!-- paragraph osf_covariates -->
Confounders are included in the weight models as main effects, without interactions or splines. Numeric confounders are included as one linear term, binary confounders as one term, and categorical confounders as indicator variables with the first level as the reference.

<!-- paragraph osf_time_terms -->
The time since time zero, the trial and calendar time are each included as a spline, as a factor, or not at all, depending on the number of distinct values, as described under Time terms in Weights (`[url]`). If a natural spline cannot be fitted, <!-- use spline_replacement --> it.

<!-- paragraph osf_minimum -->
`[intro]` requires at least <!-- use threshold -->

<!-- paragraph osf_null -->
The expected events of an arm in a year are calculated under the null hypothesis, as <!-- use null_rate -->

<!-- paragraph osf_year -->
. <!-- use year_rule -->

<!-- paragraph osf_reportable -->
The reportable horizon is the end of the last year before the first year that fails.

<!-- paragraph osf_withheld_estimates -->
When any year up to the horizon fails the rule,`[exception]` <!-- use risk_contrasts --> are withheld and marked NE.

<!-- paragraph osf_subgroup_rule -->
Its subgroup estimates and joint tests are withheld too. A level that fails the rule has no risk, risk difference or risk ratio. The joint test of equal risk differences is then withheld.

<!-- paragraph osf_reporting -->
Events, person-time and rates are still reported, and the risk curve up to the longest reportable horizon.

<!-- paragraph osf_estimands -->
The rule is applied to the per-protocol estimate. The intention-to-treat estimate is reported if, and only if, the per-protocol estimate is reported, and to the same horizon.

<!-- paragraph osf_observed -->
Whether a year passes <!-- use observed_rate -->

<!-- paragraph osf_rare_covariates -->
`[which]` <!-- use rare_covariate --> in every arm of `[drivers]` have it at baseline. Otherwise `[persons]` who have it are excluded from every comparison. This is <!-- use rare_basis -->.

`[candidates]`

<!-- paragraph osf_rare_conditions -->
Each <!-- use rare_covariate --> have the condition at baseline in every arm of `[drivers]`. Otherwise `[persons]` with the condition are excluded from every comparison. This is <!-- use rare_basis -->.

`[candidates]`

<!-- paragraph osf_sensitivity -->
The per-protocol and the intention-to-treat analyses are each repeated with untruncated weights, and the results are reported together with those for truncated weights.

<!-- paragraph osf_subgroups -->
Subgroup analyses estimate the risk difference and the risk ratio within each level of `[subgroups]`.

<!-- paragraph osf_subgroup_risk -->
Within each level, the subgroup analyses estimate <!-- use subgroup_estimates -->. <!-- use subgroup_test --> <!-- use subgroup_ratio -->

<!-- paragraph osf_imputation -->
A missing confounder value at the recruiting week is replaced by one value drawn at random from the observed values of that confounder (single hot-deck imputation). <!-- use last_observed -->. Weeks with a missing treatment value are not used for assignment in the enrollment period, and during follow-up they are handled as described under 'Study design'. See Missing data in Weights (`[url]`).

<!-- paragraph osf_imputation_counts -->
The number of missing values of each baseline confounder will be reported before imputation.

<!-- paragraph threshold -->
`[m]` expected events per arm in each year of follow-up

<!-- paragraph null_rate -->
its weighted person-time multiplied by the pooled weighted event rate of both arms.

<!-- paragraph rare_covariate -->
confounder below is adjusted for only if at least `[min_n]` `[persons]`

<!-- paragraph risk_contrasts -->
the risk difference, risk ratio and number needed to treat

<!-- paragraph ccw_risk_contrasts -->
the risks, risk difference and risk ratio

<!-- paragraph time_zero_week -->
the first week after the end of the enrollment period

<!-- paragraph truncation_lower -->
1st

<!-- paragraph truncation_upper -->
99th

<!-- paragraph truncation_limits -->
<!-- use truncation_lower --> and <!-- use truncation_upper --> percentiles

<!-- paragraph truncation_short -->
<!-- use truncation_lower -->/<!-- use truncation_upper --> percentiles

<!-- paragraph censoring_causes -->
loss to follow-up, deviation during follow-up and deviation at time zero

<!-- paragraph subgroup_estimates -->
the risk difference and risk ratio at each horizon

<!-- paragraph draw_multiple -->
times that trial's count of intervention individuals

<!-- paragraph trial_fit -->
fitted once to all trials pooled and separately for each comparison.

<!-- paragraph adjustment_week -->
the confounders taken at the recruiting week and on the enrollment period

<!-- paragraph censoring_risk -->
the intervals without an outcome or a death.

<!-- paragraph deviation_risk -->
the intervals without an outcome, a death or loss to follow-up.

<!-- paragraph osf_truncation -->
The <!-- use truncated_product -->, are truncated at the <!-- use truncation_limits -->.

<!-- paragraph osf_time_zero_model -->
The model for deviation at time zero uses the confounder values in the last week before time zero and the trial.

<!-- paragraph osf_change -->
Follow-up is divided into intervals. <!-- use early_change -->. The first two models use the confounder values in each interval, together with the time since time zero and calendar time. A deviation at the start of a week is therefore modelled with the values up to the week before, and not with values recorded in the same week.

<!-- paragraph osf_censoring -->
The per-protocol analysis also uses stabilized inverse probability of censoring weights, estimated with three models, for <!-- use censoring_causes -->. `[censoring_settings]` <!-- use skipped_cause -->

<!-- paragraph osf_treatment_weights -->
Stabilized inverse probability of treatment weights <!-- use treatment_model --> the confounder values at the recruiting week and the trial.

<!-- paragraph osf_bootstrap -->
Percentile intervals use <!-- use boot_person --> `[persons]`. Each reported effect has a `[conf_level]`% confidence interval, if one can be computed.

<!-- paragraph boot_person -->
<!-- use replicates --> that resample

<!-- paragraph through_death -->
total effect, which includes an effect through death

<!-- paragraph stopping_events -->
Follow-up {{stops|ended}} at the earliest of the outcome event, death, loss to follow-up,

<!-- paragraph target_deviation_stop -->
Per-protocol follow-up also ended at protocol deviation, at the start of the

<!-- paragraph target_no_time -->
A person-trial whose deviation fell at time zero contributed no per-protocol follow-up

<!-- paragraph entry -->
<!-- use landmark_week --> A person enters the trial only if they reach that week under observation and have no enrollment outcome inside the enrollment period.

<!-- paragraph prior_outcome -->
An outcome before the enrollment period excludes the person only where an eligibility criterion says so.

<!-- paragraph article_calendar -->
swereg schedules one trial per enrollment period. The specification MUST set `period_width` to a whole number of weeks, at least 1. `TTEDesign$new()` defaults to 4 weeks. The same width sets the planned follow-up intervals.

<!-- paragraph article_eligibility -->
swereg assesses eligibility each week. It applies the study range of ISO years, global inclusion criteria, enrollment-specific inclusion criteria, global exclusions and enrollment-specific exclusions, in that order.

<!-- paragraph article_ranges -->
Each enrollment can add at most one age range and one range of ISO years. Its years MUST fall within the study range. If an enrollment period crosses a year boundary, only weeks in range can recruit. Follow-up can continue beyond that range.

<!-- paragraph article_lookback -->
A look-back window ends before the current week. It counts calendar ISO weeks, including weeks without a record. An annual record covers every ISO week of its year. A lifetime look-back includes all earlier weeks.

<!-- paragraph article_washout -->
The protocol defines new use. A finite washout excludes a week while the preceding window contains the specified treatment value. A lifetime washout checks the entire earlier history for that value. It defines a never-user at entry. Once treatment starts, that person cannot enter a later trial.

<!-- paragraph article_prevalent -->
Without a washout, otherwise eligible prevalent users can enter the intervention arm in successive trials. After they stop treatment, they can enter as comparators.

<!-- paragraph article_qualification -->
The check includes every occurrence of every outcome in `design$outcome_vars`, even when the analysis concerns only one outcome. One enrollment supplies the same person-trials for all its outcomes.

<!-- paragraph article_adjustment -->
Inverse probability of treatment weighting adjusts the drawn sample for the enrollment period and the confounders at recruitment. Sampling limits computation on large registries but can cost precision.

<!-- paragraph article_outcomes -->
The protocol names a primary outcome. Each outcome is a weekly indicator. swereg analyses each combination of enrollment, outcome and horizon separately.

<!-- paragraph article_confounders -->
Splitting an interval changes no count of outcomes, deaths, losses, deviations, persons, person-trials or person-weeks. A row `[a, b)` holds the same values in weeks `a` through `b - 1`.

<!-- paragraph article_duration -->
A row covers `[tstart, tstop)`. The stop excludes the week that starts there. The duration `person_weeks = tstop - tstart` MUST NOT include an extra week.

<!-- paragraph article_stops -->
`$s4_prepare_for_analysis()` keeps the rows before the stop and drops later rows. Its private method `s5_prepare_outcome()` shortens the last contributing row to the exact stop. That row records the event or censoring and contributes person-time only before the boundary.

<!-- paragraph article_strategy -->
The intention-to-treat analogue compares the arms as assigned, regardless of subsequent treatment. The per-protocol analysis compares sustained strategies and uses censoring weights to adjust for selection.

<!-- paragraph article_censor_time -->
During follow-up the loss and deviation models use updated confounders, the start of the row and its calendar period. The time-zero model uses the last week before time zero from `$confounders_before_time_zero`.

<!-- paragraph article_lag -->
No censoring model includes lagged treatment. Given the same model inputs, repeated nonadherence over several months looks like a first lapse. The model uses one row for up to `period_width` weeks. An outcome late in a row takes the weight at the start of that row.

<!-- paragraph article_missing_treatment -->
A missing treatment value drops that week from arm assignment. It does not prevent comparator assignment in another eligible week. Both `no_prior_value` and `only_prior_value` ignore missing treatment values in earlier weeks.

<!-- paragraph article_recruit -->
The recruiting week is the first eligible week with an arm value. swereg reads baseline confounders there in both arms. Recruitment can precede initiation if an eligible comparator week comes first.

<!-- paragraph article_assignment -->
swereg first keeps the eligible weeks with an arm value in the enrollment period. <!-- use drop_untreated -->. One retained week on the intervention assigns the person to that arm. If all retained weeks have the comparator value, swereg assigns the person to the comparator arm.

<!-- paragraph article_draw -->
All intervention person-trials that remain after the eligibility, landmark and rare-condition checks enter the trial. The draw <!-- use period_multiple --> remaining intervention person-trials as its target, rounded to a whole number. If fewer comparators remain, swereg takes all of them.

<!-- paragraph article_draw_order -->
<!-- use seeded_sampling --> without replacement. It is <!-- use period_sampling --> The draw <!-- use draw_variables -->. It attaches no comparator to an intervention person-trial, <!-- use no_match_conditioning -->

<!-- paragraph article_landmark -->
<!-- use earlier_outcome --> <!-- use time_zero_event --> <!-- use immortal_time -->.

<!-- paragraph article_intervals -->
Each enrolled person-trial is split into follow-up intervals of the same width as the enrollment period. Their number is the horizon divided by the width, rounded up. The first interval opens at time zero, and the last one ends at the horizon. Follow-up time counts weeks from time zero.

<!-- paragraph article_change -->
Each interval contributes one row until a confounder changes. A change from the preceding week starts a new row in the week of the change. Both rows keep the same `period_id`.

<!-- paragraph stop_outcome -->
First outcome at or after time zero

<!-- paragraph stop_death -->
Death without the outcome

<!-- paragraph stop_loss -->
First week without observation after time zero, including a gap or the end of the record

<!-- paragraph stop_deviation -->
Protocol deviation under the per-protocol estimand only

<!-- paragraph stop_end -->
End of the administrative week

<!-- paragraph stop_horizon -->
End of the requested follow-up

<!-- paragraph article_competing_death -->
After qualification, the recorded death still counts if observation ends at death, even if that week alone lacks observation. If observation stops earlier, follow-up ends at that loss and the later death does not count. With all-cause mortality as the outcome, there is no competing death.

<!-- paragraph article_deviation -->
A deviation stops per-protocol follow-up <!-- use first_off_week --> tolerance of the arm. <!-- use outcome_at_deviation --> or later does not count, even in the same interval.

<!-- paragraph article_gap -->
A gap is a week without observation between two observed weeks. Both estimands stop at the start of the first absent week. No tolerance applies. An outcome in that week or later never counts, even in the same interval.

<!-- paragraph tie_outcome -->
Count the outcome. The row has no censoring.

<!-- paragraph tie_death -->
Count a death without the outcome as a competing event. The row has no censoring.

<!-- paragraph tie_horizon -->
The administrative end or the horizon completes follow-up. A <!-- use no_later_censoring -->.

<!-- paragraph tie_loss -->
Label the stop as loss, <!-- use loss_tie -->

<!-- paragraph tie_deviation -->
A deviation stops per-protocol follow-up at the start of its week. It precedes a death in that week and prevents it from counting.

<!-- paragraph article_week -->
Each stop is exact to the week, even inside an interval. A trial whose time zero falls after the administrative week contributes no follow-up.

<!-- paragraph article_discordance -->
swereg reads `time_treatment_var` each week. A week is discordant if the treatment differs from the assigned strategy, including a value outside both arms. <!-- use missing_discordant -->

<!-- paragraph article_tolerance -->
Each arm allows `k` consecutive discordant weeks. A concordant week resets the count. Week `k + 1` of a run of consecutive discordant weeks marks a deviation.

<!-- paragraph article_itt -->
Only weeks from time zero contribute to the run. An absent week breaks it. A treatment deviation never stops follow-up under the intention-to-treat analogue.

<!-- paragraph article_death -->
The risk of an outcome is its cumulative incidence. <!-- use death_event -->, and loss to follow-up censors follow-up.

<!-- paragraph article_total -->
A person who dies without the outcome never has it, and stays in the denominator. The risk difference is therefore a total effect, and it includes an effect of the intervention through death.

<!-- paragraph article_treatment -->
The baseline row of each person-trial is its first follow-up row, at follow-up week 0. A logistic regression of assigned arm uses these rows. It includes confounders at the recruiting week as main effects and a term for trial.

<!-- paragraph article_censoring -->
swereg fits a separate model for each cause in each arm. The index $a$ denotes the arm. <!-- use skipped_cause --> Each fit uses the risk set for its cause.

<!-- paragraph article_loss -->
Loss is observed at the end of a row, after the outcome or the death of that row. The loss model fits on the rows without an outcome and without a competing death.

<!-- paragraph article_protocol_deviation -->
A deviation is observed at the start of the next row, and a person who is lost cannot be seen to deviate. The deviation model fits on the rows of the loss model that were not lost.

<!-- paragraph article_time_zero_model -->
The time-zero model fits on every person-trial under follow-up at time zero, including those that deviate there and keep no row.

<!-- paragraph article_link -->
The loss and deviation models during follow-up use a complementary log-log link in discrete time with log row length as an offset. By default they are generalised additive models. Setting `estimate_ipcw_pp_with_gam = FALSE` selects generalised linear models.

<!-- paragraph article_truncation -->
Weights below the <!-- use truncation_lower --> percentile take the value of the <!-- use truncation_lower --> percentile. Weights above the <!-- use truncation_upper --> percentile take the value of the <!-- use truncation_upper --> percentile. Truncation removes no row. The percentiles use all panel rows, pooled over arms and trials. ITT truncates the treatment weight once per enrollment before outcome preparation. PP truncates the product for each comparison, outcome and follow-up, so extreme components can offset each other.

<!-- paragraph article_truncation_fixed -->
with 0.01 and 0.99 fixed in the code.

<!-- paragraph article_bootstrap -->
The RD interval is a percentile interval from a person-level (cluster) bootstrap with `[n_boot]` replicates and seed 1. Each analysis runs four bootstraps with the same replicate count and seed. Each replicate draws $N$ persons with replacement. Each person brings all their person-trials. One resample serves both arms.

<!-- paragraph article_refit -->
The bootstrap keeps the estimated weights fixed. It refits neither treatment nor censoring models.

<!-- paragraph article_minimum -->
The rule uses successive 52-week years from time zero.

<!-- paragraph article_threshold -->
A year passes if $E_{0,y}$ and $E_{1,y}$ both reach the threshold. <!-- use osf_reportable -->

<!-- paragraph article_rule -->
The per-protocol (PP) decision uses the truncated product weight. It applies to both weights of each estimand. The intention-to-treat (ITT) analysis thus has the same decision and reportable horizon as PP. Untruncated weights never determine reporting.

<!-- paragraph article_imputation -->
A missing confounder value at the recruiting week is singly imputed. The default draws one hot-deck value from the observed values, under a fixed seed.

<!-- paragraph article_fill -->
A later missing weekly value takes the last observed weekly value of the same person, from the recruiting week on. This happens before the rows are split, so a change from observed to missing starts no new row.

<!-- paragraph article_subgroups -->
At the end of follow-up, the pipeline estimates risks, RD and RR for each level under both estimands. It applies the weighted risk estimator to person-trials in that level. <!-- use level_week --> swereg reports the number of person-trials with a missing level.

<!-- paragraph article_joint_test -->
The test of effect modification on the absolute scale asks whether the risk difference is the same in every level. It is one Wald test of the ${K}-1$ <!-- use level_comparison -->.

<!-- paragraph article_ratio -->
<!-- use relative_modification --> measures effect modification on the multiplicative scale. It is secondary. It has a percentile interval if one can be computed, and no test.

<!-- paragraph article_resampling -->
All levels share one bootstrap draw of persons.

<!-- paragraph article_subgroup_rule -->
The minimum-events rule withholds the comparison or a level.

<!-- paragraph article_time_terms -->
The loss and deviation numerators use one axis, the time since time zero, with the same log interval length offset. The treatment-weight model and the time-zero model use only the trial axis.

<!-- paragraph article_fallback -->
Each natural spline has one more rule. Its two interior knots are the tertiles of the time variable over the fitted rows. The spline cannot be fitted when both knots are at the first value, or both at the last. This happens when about two thirds of the rows or more have that value. The term is then a factor for 4 to 9 distinct values, and a linear term for 10 or more.

<!-- paragraph article_grace -->
The enrollment period allows initiation at different times before follow-up. A grace period would allow initiation after assignment without a deviation. The sequential design has neither a grace period nor cloning. [Clone-censor-weight](tte-clone-censor-weight.html) has clones.

<!-- paragraph timing_boundary -->
The earliest boundary ends follow-up. If boundaries coincide, apply the following rules in order.

<!-- paragraph timing_censoring -->
The per-protocol censoring weight accounts for loss, deviation during follow-up and deviation at time zero. The first two models use the shortened rows. The third uses `$time_zero_deviation`, including person-trials that retain no row.

<!-- paragraph term_year -->
The windows are $(0,52]$, $(52,104]$ and so on. In whole weeks these are weeks 1 to 52, weeks 53 to 104 and so on.

<!-- paragraph term_expected -->
Under the null of no treatment effect, expected events equal the pooled weighted rate across both arms times the weighted person-years of the arm.

<!-- paragraph term_reportable -->
The reportable horizon is zero if the first year fails. If no year fails, it is the full follow-up of the analysis.

<!-- paragraph repeat_person -->
A person can be an intervention individual in one trial and a comparator individual in another.

<!-- paragraph workflow_effects -->
The risk difference is <!-- use risk_difference --> The risk ratio divides the first risk by the second. Both intervals use bootstrap samples of persons.

<!-- paragraph workflow_subgroups -->
A joint Wald test assesses whether the risk differences are equal across levels.

<!-- paragraph registration_rare -->
Each candidate confounder held by fewer than `min_n` persons in at least one arm of the driving comparisons <!-- use exclusion_rule --> The other candidates stay confounders.

<!-- paragraph registration_null -->
Use the same null hypothesis as for the minimum-events rule, with one external rate for both arms.

<!-- paragraph registration_rule -->
At s3, the pooled rate uses observed events from both arms. Whether a year passes therefore depends on the outcomes. <!-- use reporting_rule -->

<!-- paragraph registration_missing -->
include a single hot-deck imputation of a missing confounder value at entry.

<!-- paragraph loss_tie -->
because a person who is not observed cannot be seen to deviate.

<!-- paragraph risk_difference -->
the risk in the intervention arm minus the risk in the comparator arm.

<!-- paragraph exclusion_rule -->
becomes an exclusion criterion of every comparison.

<!-- paragraph drop_untreated -->
A candidate person-trial with no such week is ineligible for that trial

<!-- paragraph longest_horizon -->
The longest reportable horizon is the longest horizon at which the estimate {{meets|met}} the rule for that comparison and outcome.

<!-- paragraph multiplicity -->
No correction {{is|was}} made for multiple comparisons, outcomes or horizons.

<!-- paragraph year_rule -->
Follow-up {{is|was}} {{divided|cut}} into years of `[weeks]` weeks from time zero. If a horizon {{is|was}} not a whole number of years, its estimate {{is|was}} reported when the estimate at the next whole year {{passes|passed}} the rule.

<!-- paragraph reporting_rule -->
The rule is a prespecified reporting rule.

<!-- paragraph osf_criteria -->
Each criterion is assessed in each week of the enrollment period. Look-back windows are counted in calendar weeks <!-- use earlier_weeks -->. 'At any time before baseline' means from the start of the data.

<!-- paragraph earlier_weeks -->
before the week assessed, and do not include that week

<!-- paragraph landmark_week -->
Time zero is a landmark: <!-- use time_zero_week -->.

<!-- paragraph earlier_outcome -->
The window of that criterion sets how far back it reads.

<!-- paragraph time_zero_event -->
An outcome in the time-zero week is a follow-up event.

<!-- paragraph both_arms -->
The same person {{can|could}} count in both arms.

<!-- paragraph level_week -->
The level is the one at the recruiting week.

<!-- paragraph missing_discordant -->
`NA` is discordant in both arms.

<!-- paragraph allowed_weeks -->
A tolerance is the number of CONSECUTIVE discordant assessments an arm allows. A concordant assessment resets the run.

<!-- paragraph overview_draw -->
The comparator draw takes comparator individuals by incidence density sampling within each enrollment period. It <!-- use period_multiple --> intervention individuals, or every remaining comparator when the enrollment period holds fewer. The draw is seeded and stratified by the enrollment period. It <!-- use draw_variables -->, and it forms no matched set.

<!-- paragraph draw_variables -->
reads no other variable

<!-- paragraph seeded_sampling -->
The draw is seeded incidence density sampling

<!-- paragraph assignment_rule -->
on `[intervention]` in at least one of these weeks, and to the comparator arm if <!-- begin plural -->they {{are|were}} <!-- end plural -->on `[comparator]` in all of them.

<!-- paragraph itt_deviation -->
deviation {{does|did}} not end follow-up.

<!-- paragraph early_change -->
An interval {{ends|ended}} early when the value of a confounder {{differs|differed}} from the week before

<!-- paragraph treatment_model -->
{{are|were}} estimated by logistic regression of the assigned arm on

<!-- paragraph follow_up_terms -->
the time since time zero and the calendar period of follow-up

<!-- paragraph spline_replacement -->
a factor or a linear term replaces

<!-- paragraph death_event -->
Death without the outcome {{is|was}} a competing event

<!-- paragraph replicates -->
`[n_boot]` bootstrap replicates

<!-- paragraph last_observed -->
A later missing weekly value {{takes|was replaced by}} the last observed value of the same `[person]` from the recruiting week on

<!-- paragraph rare_minimum -->
fewer than `[min_n]` persons in at least one arm of `[decided_by]`

<!-- paragraph spec_change -->
An interval ends early where a confounder changes, so a deviation is modelled with the confounders up to the week before it.

<!-- paragraph spec_censoring -->
Three censoring models. `[censoring_settings]` <!-- use skipped_cause --> <!-- use spec_change --> Loss: fitted on the intervals without an outcome or a competing death. Deviation: fitted on those intervals that were not lost. Deviation at time zero: a logistic model fitted on every person-trial, including those that deviate at time zero and have no follow-up.

<!-- paragraph osf_eligible_weeks -->
of the enrollment period in which the `[person]` is eligible and on one of the two compared strategies

<!-- paragraph truncated_product -->
intention-to-treat weight, and the per-protocol product of the treatment and censoring weights

<!-- paragraph target_off_strategy -->
the run of consecutive weeks off the assigned strategy

<!-- paragraph target_tolerance -->
week in which <!-- use target_off_strategy --> exceeded the arm's tolerance.

<!-- paragraph observed_rate -->
the rule {{depends|depended}} on the observed events, because they {{determine|determined}} the pooled event rate.

<!-- paragraph nnt_definition -->
the negative reciprocal of the risk difference as a proportion

<!-- paragraph rare_candidate -->
A candidate condition held by fewer than `[min_n]` persons in at least one arm

<!-- paragraph immortal_time -->
Enrollment {{contributes|contributed}} neither follow-up nor immortal time

<!-- paragraph period_sampling -->
stratified by the `period_width`-week enrollment period, and not by the week.

<!-- paragraph period_multiple -->
takes `comparator_to_intervention_ratio` times that period's count of

<!-- paragraph level_comparison -->
differences between the risk difference of each level and that of the first level

<!-- paragraph relative_modification -->
The ratio of the risk ratios of two levels

<!-- paragraph first_off_week -->
at the start of the first discordant week beyond the

<!-- paragraph outcome_at_deviation -->
That week is not per-protocol follow-up, so an outcome in it

<!-- paragraph follow_up_models -->
models for loss to follow-up and deviation during follow-up

<!-- paragraph same_week -->
{{are|were}} not used, because weekly data do not show which came first.

<!-- paragraph no_match_conditioning -->
so it forms no matched set, and no later step conditions on one.

<!-- paragraph no_later_censoring -->
loss or a deviation on the same week does not censor

<!-- paragraph osf_categories -->
The categories of `[confounders]` are listed under 'Code list'.

<!-- paragraph osf_no_washout -->
`[scope]` has no new-user criterion, so `[persons]` with earlier use of the intervention strategy can enter it.

<!-- paragraph osf_no_washouts -->
`[scope]` have no new-user criterion, so `[persons]` with earlier use of the intervention strategy can enter them.

<!-- paragraph values_before -->
A deviation at the start of a week {{is|was}} modelled with the confounder values up to the week before.

<!-- paragraph censoring_sets -->
The loss model {{uses|used}} the intervals without an outcome or a death. The deviation model {{uses|used}} the intervals without an outcome, a death or loss to follow-up.

<!-- paragraph primary_analysis -->
The primary analysis {{compares|compared}} `[contrast]` for the outcome `[primary_outcome]`. It {{estimates|estimated}} the `[estimand]` risk difference at `[primary_horizon]`, with `[weights]` weights.

<!-- paragraph sensitivity_comparisons -->
We also {{analyse|analysed}} `[sensitivity_comparisons]` with the same methods.

<!-- paragraph loss_week -->
An outcome {{does|did}} not count from the first unobserved week onwards.

<!-- paragraph omission -->
This document omits `[omitted]`.

<!-- paragraph joint_test -->
One joint Wald test of effect modification {{assesses|assessed}} whether the risk difference {{is|was}} the same in all levels of a subgroup.

<!-- paragraph methods_articles -->
The swereg articles [Follow-up](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html), [Weights](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html) and [Risks](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html) give the rules and formulas.

<!-- paragraph design_names -->
The sequential design {{is|was}} used in `[sequential_comparisons]`, and the clone-censor-weight design in `[ccw_comparisons]`. A paragraph that starts with the name of a design, and a table directly after such a name, apply to that design only. All other text applies to both designs.

<!-- paragraph ccw_design -->
The clone-censor-weight design {{compares|compared}} minimum durations of treatment with the comparator strategy (Hernán 2018). Each duration arm {{asks|asked}} people to start treatment and continue for at least the stated time. After that, treatment {{follows|followed}} its usual pattern. The arms {{are|were}}:

<!-- paragraph ccw_protocol -->
| Component | Target trial | Emulation |
|---|---|---|
<!-- use protocol_eligibility -->
| Treatment strategies | Start treatment and continue for at least the minimum duration of the arm, or follow the comparator strategy | The same strategies, identified from the weekly treatment status |
| Assignment | Random assignment to one of the strategies, without blinding | A person who starts treatment counts in every duration arm. Other people count in the comparator arm |
<!-- use protocol_outcomes -->
| Follow-up | From assignment until the earliest of the outcome, death, loss to follow-up, the administrative end of study and the horizon | From time zero until the same events, or until the person leaves the arm |
| Causal contrasts | Per-protocol effect of each minimum duration against the comparator | Observational analogue of this effect |
| Statistical analysis | Comparison of the arms with adjustment for the determinants of stopping, starting and loss to follow-up | The same analysis, with inverse probability weights |

<!-- paragraph ccw_clones -->
The intervention arm {{holds|held}} the starters. Each starter {{counts|counted}} in every duration arm, until a stop {{comes|came}} too early. The enrollment table {{counts|counted}} each starter once per trial, and the arm-specific tables {{count|counted}} each starter in every duration arm.

<!-- paragraph ccw_deviation -->
A starter {{leaves|left}} a duration arm in the first week off treatment, if that week {{comes|came}} before the minimum duration of the arm. The duration {{counts|counted}} from the first eligible week on treatment, which {{is|was}} always before time zero. People who {{stop|stopped}} before time zero and before the minimum {{give|gave}} no follow-up in that arm. A later stop {{does|did}} not end follow-up, and a restart {{does|did}} not undo an early stop. A comparator {{leaves|left}} in the first week off the comparator strategy. In the same week, loss {{comes|came}} before a stop. From the week of leaving, neither an outcome nor a death {{counts|counted}} in that arm. <!-- use missing_status -->

<!-- paragraph ccw_same_strategy -->
The duration arms {{follow|followed}} the same strategy and {{have|had}} equal risks until `[same_until]`, because nobody {{can|could}} complete the shortest minimum duration before then.

<!-- paragraph ccw_weekly -->
The analysis {{uses|used}} one record for each week of follow-up.

<!-- paragraph ccw_late -->
The late risks {{describe|described}} all enrolled people, but {{rest|rested}} on the earlier entry periods, because the last ones {{can|could}} have a shorter follow-up.

<!-- paragraph ccw_late_any -->
The risks {{describe|described}} all enrolled people, also late in follow-up. If the last entry periods {{have|had}} a shorter follow-up, the late risks {{rest|rested}} on people from the earlier entry periods.

<!-- paragraph ccw_second -->
A second analysis {{keeps|kept}} only the entry periods that {{allow|allowed}} the full follow-up.

<!-- paragraph ccw_second_same -->
Every entry period {{allows|allowed}} the full follow-up to every horizon, so no second analysis of such periods {{is|was}} needed.

<!-- paragraph ccw_estimand -->
The analysis {{is|was}} per protocol. It {{describes|described}} the eligible and sampled people who reached time zero without a study outcome. Starting treatment means a start within the enrollment period, in the weeks when people with the same characteristics did start.

<!-- paragraph ccw_effects -->
We {{compare|compared}} each duration arm with the comparator by the risk difference per `[denominator]` persons and the risk ratio.<!-- begin competing --> We also {{estimate|estimated}} the risk difference for death without the outcome.<!-- end competing --> This design {{has|had}} no intention-to-treat analysis, rates or NNT.

<!-- paragraph ccw_secondary -->
Contrasts between durations {{are|were}} secondary.

<!-- paragraph ccw_identification -->
The analysis {{assumes|assumed}} <!-- use assumptions --> The `[confounders]` {{must|had to}} explain who starts treatment, when they start, who stops and who is lost to follow-up.

<!-- paragraph ccw_weights -->
Weekly weights {{adjust|adjusted}} for stops before the minimum duration, for starts in the comparator arm, and for loss to follow-up. For each week, we {{multiply|multiplied}} the weight by the share of people who stayed, divided by the modelled probability of staying. For continuing treatment, this share {{is|was}} one before time zero and from the earliest possible completion of the arm's minimum. The weight of a week {{includes|included}} every decision up to the one that set that week, also those before time zero. After the minimum duration, the weight for stopping {{stays|stayed}} fixed, but the weight for loss can still change.

<!-- paragraph ccw_models -->
For each comparison and outcome, four logistic models {{give|gave}} these probabilities. They {{are|were}} for the end of the first course, the start of treatment among comparators, and the loss of starters and of comparators. Each model {{includes|included}} the `[confounders]`, calendar time, and the time since the start of treatment or since time zero. We {{fit|fitted}} the models before cloning. The loss model for starters {{uses|used}} the follow-up of the shortest arm.

<!-- paragraph ccw_model_details -->
That loss model {{includes|included}} whether starters {{are|were}} in the first course, off treatment or treated again. <!-- use ccw_values_before --> <!-- use skipped_cause -->

<!-- paragraph ccw_values_before -->
Each of these events {{is|was}} modelled with the confounder values up to the week before.

<!-- paragraph ccw_time_terms -->
The four weekly models {{are|were}} generalised additive models and {{follow|followed}} the column on loss to follow-up. With 10 or more treated weeks, the model for the end of the first course also {{has|had}} a random effect for each treated week.

<!-- paragraph ccw_truncation -->
We {{truncate|truncated}} the product of all weights in each arm and week, at the <!-- use truncation_limits --> (Cole and Hernán 2008).

<!-- paragraph ccw_bootstrap -->
Each resampled person {{brings|brought}} all their person-trials in every arm.

<!-- paragraph ccw_rule -->
The rule {{applies|applied}} to each contrast with its own two arms, separately in each analysis. The decision for truncated weights also {{applies|applied}} to untruncated weights. If a duration arm {{is|was}} withheld against the comparator arm, its contrasts with other durations {{are|were}} withheld too.

<!-- paragraph ccw_no_subgroups -->
This design {{has|had}} no subgroup analysis.

<!-- paragraph ccw_sensitivity -->
We {{repeat|repeated}} the analysis with untruncated weights.

<!-- paragraph ccw_coverage -->
In `[coverage_sets]` sets of [simulated studies](https://papadopoulos-lab.github.io/swereg/articles/tte-clone-censor-weight.html#what-the-simulations-showed), the 95% confidence intervals held the true risk difference in `[coverage_low]`% to `[coverage_high]`% of the studies, except for the longest arm with a rare outcome.

<!-- paragraph ccw_article -->
The swereg article [Clone-censor-weight](https://papadopoulos-lab.github.io/swereg/articles/tte-clone-censor-weight.html) explains this design.

<!-- paragraph ccw_reference -->
- Hernán MA. How to estimate the effect of treatment duration on survival outcomes using observational data. *BMJ* 2018;360:k182. DOI 10.1136/bmj.k182.

<!-- paragraph ccw_results_note -->
The table gives the risk in each arm and the contrasts between arms, at the end of follow-up. Risks and risk differences are given per `[denominator]` persons. Each contrast compares the first arm that it names with the second.

<!-- paragraph ccw_results_second -->
The next table keeps only the entry periods that allowed the full follow-up to the horizon.

<!-- paragraph ccw_target_strategies -->
A duration arm requires a start of treatment within the enrollment period, and treatment for at least the minimum duration of the arm.

<!-- paragraph ccw_target_adjustment -->
The adjustment set enters the treatment model, which adds the trial index, and the four weekly models for stopping, starting and loss to follow-up.

<!-- paragraph ccw_target_follow_up -->
<!-- use follow_up_start --> <!-- use stopping_events --> the administrative end of the data, and the end of the follow-up horizon.

<!-- paragraph ccw_target_interval -->
The `[conf_level]`% confidence intervals were percentile intervals from `[n_boot]` bootstrap samples of persons, with the weights kept fixed.

<!-- paragraph ccw_target_effect -->
The absolute effect was the risk in a duration arm minus the risk in the comparator arm or in a shorter duration arm.

<!-- paragraph protocol_ccw_follow_up -->
<!-- use stopping_events --> the administrative end of the data and the horizon.

<!-- paragraph osf_design_names -->
The sequential design is used in `[sequential_comparisons]`, and the clone-censor-weight design in `[ccw_comparisons]`. A paragraph that starts with the name of a design applies to that design only. All other text applies to both designs.

<!-- paragraph osf_ccw_design -->
The clone-censor-weight design compares minimum durations of treatment with the comparator strategy. Each duration arm, an arm with a minimum duration, asks people to start treatment and to continue for at least the stated time. After that, treatment follows its usual pattern. The arms are:

<!-- paragraph osf_ccw_truncation -->
The product of all weights is truncated in each arm and week, at the <!-- use truncation_limits -->.

<!-- paragraph osf_ccw_coverage -->
In `[coverage_sets]` sets of simulated studies, the 95% confidence intervals held the true risk difference in `[coverage_low]`% to `[coverage_high]`% of the studies, except for the longest arm with a rare outcome. The swereg article on this design is at `[url]`.

<!-- paragraph osf_ccw_effects -->
The analysis is per protocol. Each duration arm is compared with the comparator arm. This design has no intention-to-treat analysis, no rates and no number needed to treat.

<!-- paragraph osf_ccw_time_terms -->
Each time term of the four weekly models is a smooth function when it has 10 or more distinct values. With 4 to 9 values it is a natural cubic spline with 3 degrees of freedom. It is a factor with 2 or 3 values, and absent with one. With 10 or more treated weeks, the model for the end of the first course also has a random effect for each treated week. The treatment model has a natural cubic spline of the trial for 4 or more trials. It has a factor for 2 or 3 trials, and no term for one. If a natural cubic spline cannot be fitted, <!-- use spline_replacement --> it.

<!-- paragraph osf_ccw_reporting -->
The risk curve is still reported up to the longest reportable horizon.

<!-- paragraph osf_ccw_models -->
The four weekly models are logistic regressions with one observation per person-trial and week. The treatment model is a logistic regression with one observation per person-trial.
