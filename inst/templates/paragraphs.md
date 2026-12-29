<!-- paragraph trial_design -->
We {{emulate|emulated}} a sequence of target trials<!-- begin one_comparison --> of `[intervention]` versus `[comparator]`<!-- end one_comparison --><!-- document several_comparisons: in each of `[n_comparisons]` comparisons--> for <!-- begin article -->`[outcome]`<!-- end article --><!-- document always:`[outcome_count]`--> (Hernán et al. 2008; Hernán and Robins 2016; Cashin et al. 2025).

<!-- paragraph protocol_intro -->
The table below gives the protocol of the target trial and its emulation. The sections that follow give the details.

<!-- paragraph protocol -->
| Component | Target trial | Emulation |
|---|---|---|
| Eligibility criteria | Persons who meet the inclusion criteria and none of the exclusion criteria | The same criteria, assessed in register data in every week of the enrollment period. Persons must also be under observation at time zero and have had no study outcome during the enrollment period |
| Treatment strategies | <!-- document one_comparison:`[intervention]` and `[comparator]`--><!-- document several_comparisons:The intervention and the comparator of each comparison--> | The same strategies, identified from the weekly treatment status |
| Assignment | Random assignment to one of the two strategies, without blinding | Assignment to the strategy that the person was on during the enrollment period. Assignment is assumed to be random given the confounders |
| Outcomes | `[outcome_names]` | The same outcomes, as recorded in the registers |
| Follow-up | From assignment until the earliest of the outcome, death, loss to follow-up, the administrative end of study and the horizon | From time zero, <!-- use time_zero_week -->, until the earliest of the same events |
| Causal contrasts | Intention-to-treat effect and per-protocol effect | Observational analogues of both effects |
| Statistical analysis | Comparison of the arms as assigned, and comparison under adherence with adjustment for the determinants of deviation and loss to follow-up | The same analyses, with inverse probability of treatment weights in both and inverse probability of censoring weights in the per-protocol analysis |

<!-- paragraph comparisons -->
The comparisons {{are|were}}:

<!-- paragraph inclusion -->
The inclusion criteria {{are|were}}:

<!-- paragraph exclusion -->
The exclusion criteria {{are|were}}:

<!-- paragraph look_back -->
The look-back period of this criterion {{is|was}}:

<!-- paragraph sampling_ratio -->
The ratio of comparator to intervention person-trials {{is|was}}:

<!-- paragraph horizons -->
The horizons of each comparison {{are|were}}:

<!-- paragraph tolerance -->
The tolerance {{is|was}}:

<!-- paragraph outcomes -->
The outcomes {{are|were}}:

<!-- paragraph confounders -->
The confounders {{are|were}}:

<!-- paragraph eligibility -->
Persons {{can|could}} become eligible at many calendar times, so we {{emulate|emulated}} a sequence of trials (Hernán et al. 2008; Danaei et al. 2013; Caniglia et al. 2023). Each trial {{has|had}} an enrollment period of `[width]` weeks, and a new enrollment period {{starts|started}} every `[width]` weeks.<!-- begin wide_period --> We {{use|used}} enrollment periods of `[width]` weeks instead of 1 week to reduce the number of trials and the computation.<!-- end wide_period --> The trials {{are|were}} numbered in calendar order, and this number is called the trial index. A person {{can|could}} enter several trials, and each entry {{is|was}} counted as a person-trial. The data {{are|were}} weekly, and all eligibility criteria {{are|were}} assessed in every week of the enrollment period. Look-back windows {{are|were}} counted in calendar weeks<!-- document sap: <!-- use earlier_weeks -->-->.<!-- begin article --> A comparison could have additional eligibility criteria, including a range of calendar years for trial entry.<!-- end article -->

<!-- paragraph rare_excluded -->
Persons with the characteristic below {{are also|were}} excluded from all comparisons, because <!-- use rare_minimum --> had it at baseline.

<!-- paragraph rare_excluded_many -->
Persons with any of the characteristics below {{are also|were}} excluded from all comparisons, because <!-- use rare_minimum --> had each of them at baseline.

<!-- paragraph rare_kept -->
The confounder below {{is|was}} adjusted for. It would have been an exclusion criterion if <!-- use rare_minimum --> had had it at baseline.

<!-- paragraph rare_kept_many -->
The confounders below {{are|were}} adjusted for. Each of them would have been an exclusion criterion if <!-- use rare_minimum --> had had it at baseline.

<!-- paragraph washout -->
<!-- begin washout --><!-- begin every_washout -->We {{apply|applied}}<!-- end every_washout --><!-- document some_washouts:In `[washout_comparisons]`, we {{apply|applied}}--> a new-user criterion, under which a week {{is|was}} ineligible if the person {{has|had}} used `[intervention]` <!-- begin finite_look_back -->in the preceding `[washout]`<!-- end finite_look_back --><!-- document lifetime_look_back:at any earlier time--><!-- document several_look_backs:during the look-back period before that week-->.<!-- document merged_washouts: `[other_washout_list]`--><!-- begin lifetime_washout --> With a lifetime washout, a person {{can|could}} start treatment in at most one trial<!-- document several_comparisons: of such a comparison-->. Earlier use of `[intervention]` {{can|could}} be identified only from the start of the data (`[data_start]`), so the lifetime look-back {{is|was}} shortest in the first trial and {{becomes|became}} longer with calendar time.<!-- end lifetime_washout --><!-- begin finite_washout --> With a finite washout, a person {{can|could}} start treatment again in a later trial after `[washout]` without treatment.<!-- end finite_washout --><!-- end washout -->

<!-- paragraph treatment_status -->
In each comparison, the intervention is named first and the comparator second. The weekly treatment status is determined as follows: `[treatment_status]`

<!-- paragraph assignment -->
Persons {{are|were}} assigned to an arm based on the weeks of the enrollment period in which they {{are|were}} eligible and {{are|were}} on one of the two treatment strategies. They {{are|were}} assigned to the intervention arm if they {{are|were}} <!-- use assignment_rule --> Persons without any such week {{are|were}} not eligible for that trial.

<!-- paragraph no_matches -->
No matched sets {{are|were}} formed, and none {{are|were}} used in the analysis.

<!-- paragraph comparator_draw -->
All eligible intervention person-trials {{are|were}} enrolled. To limit the computation, we {{select|selected}} comparators by incidence density sampling within each trial<!-- begin one_ratio -->, at a ratio of `[k]`:1<!-- end one_ratio --> and with a fixed random seed. The number of comparator person-trials sampled {{is|was}} <!-- begin article -->`[k]` times<!-- end article --><!-- document one_ratio:`[k_times]`--><!-- document several_ratios:a fixed multiple of--> the number of intervention person-trials in that trial, or all eligible comparator person-trials if there {{are|were}} fewer. Sampling {{is|was}} stratified by enrollment period and by no other variable. <!-- use no_matches -->

<!-- paragraph time_zero -->
Time zero {{is|was}} a landmark, defined as <!-- use time_zero_week -->. Persons {{enter|entered}} the trial only if they {{are|were}} still under observation at time zero and {{have had|had}} none of the study outcomes during the enrollment period. <!-- use immortal_time --> (Hernán and Robins 2016; Caniglia et al. 2023). Persons with an outcome before the enrollment period {{are|were}} excluded only if this {{is|was}} an eligibility criterion.

<!-- paragraph competing_death -->
<!-- use death_event -->, and loss to follow-up {{is|was}} treated as censoring. The risk of an outcome {{is|was}} its cumulative incidence, so a person who {{dies|died}} without the outcome never {{has|had}} it.

<!-- paragraph first_occurrence -->
The first occurrence of an outcome at or after time zero is counted. Each comparison is analysed separately for each outcome and each horizon<!-- document horizon_list: that applies to it-->.

<!-- paragraph follow_up -->
Follow-up {{ends|ended}} at the earliest of `[outcome]`, death, loss to follow-up, the administrative end of study (`[end]`) and the horizon<!-- begin one_horizon --> of `[horizon]`<!-- end one_horizon -->.<!-- document several_horizons: The horizons {{are|were}} `[horizon_names]`.--> Loss to follow-up {{is|was}} defined as the first week after time zero in which the person {{is|was}} not under observation, either because of a gap or because the record {{has|had}} ended. No tolerance {{is|was}} applied to gaps in observation, and outcomes in that week or later {{are|were}} not counted. The end of follow-up {{is|was}} determined to the week.

<!-- paragraph deviation -->
In the per-protocol analysis, follow-up also {{ends|ended}} at deviation from the assigned treatment, defined as <!-- begin one_tolerance -->more than `[tolerance]` consecutive weeks<!-- end one_tolerance --><!-- document zero_tolerance:any week--><!-- document several_tolerances:more consecutive weeks than the tolerance of the arm--> off that treatment.<!-- document arm_tolerances: The tolerance {{is|was}} `[intervention_tolerance]` weeks in the intervention arm and `[comparator_tolerance]` weeks in the comparator arm.--> Weeks with missing treatment status {{are|were}} counted as weeks off the assigned treatment. Follow-up {{ends|ended}} at the start of the first week <!-- begin some_tolerance -->beyond the tolerance<!-- end some_tolerance --><!-- document zero_tolerance:off the assigned treatment-->, and <!-- begin article -->`[outcome]` events<!-- end article --><!-- document always:outcomes--> in that week or later {{are|were}} not counted (Danaei et al. 2013). In the intention-to-treat analysis, <!-- use itt_deviation -->

<!-- paragraph follow_up_intervals -->
For the analysis, follow-up is divided into intervals of `[width]` weeks from time zero. The last interval of a person-trial ends in the week in which follow-up ends.

<!-- paragraph outcome_codes -->
<!-- document outcome_codes:Each code {{includes|included}} all codes that start with it.--><!-- document outcome_codes_minus: Codes that start with ! {{are|were}} excluded from the codes listed before them.-->

<!-- paragraph estimands -->
We {{consider|considered}} two estimands (Danaei et al. 2013). The observational analogue of the intention-to-treat effect {{compares|compared}} the arms as assigned, regardless of later changes in treatment. The per-protocol effect {{compares|compared}} <!-- begin one_comparison -->sustained `[intervention]` with sustained `[comparator]`<!-- end one_comparison --><!-- document several_comparisons:sustained adherence to the intervention with sustained adherence to the comparator-->. Both effects {{are|were}} conditional on being under observation at time zero of each trial and on having no study outcome during the enrollment period.

<!-- paragraph effects -->
The results text gives observed event counts and weighted rates per `[denominator]` person-years in each arm of the per-protocol analysis. Each person-trial {{contributes|contributed}} at most one event. The rates in the results text use truncated weights. We {{store|stored}} rates for both estimands from weighted events and weighted person-years. For both estimands, we {{report|reported}} the risk difference per `[denominator]` persons and the risk ratio at the end of follow-up. We {{report|reported}} the number needed to treat for benefit (NNTB) or for harm (NNTH) (Altman 1998). We also {{estimate|estimated}} the risk difference for death without the outcome. The risk difference for the outcome {{is|was}} the total effect of the treatment on the outcome. The total effect includes an effect through death, because a treatment that changes mortality also changes how many persons can have the outcome.

<!-- paragraph adherence -->
To describe adherence, we report the percentage of person-trials in each arm that are still on the assigned treatment, among those still under observation, at weeks 13 and 26 and at every multiple of 52 weeks.

<!-- paragraph identification -->
Identification {{relies|relied}} on consistency, positivity and no unmeasured confounding of treatment assignment given `[confounders]`.

<!-- paragraph independent_loss -->
The intention-to-treat analysis {{uses|used}} no censoring weights. It {{assumes|assumed}} that loss to follow-up {{is|was}} independent of the outcome.

<!-- paragraph identification_pp -->
For the per-protocol effect, {{identification|it}} also {{relies|relied}} on the inclusion of the common causes of deviation, loss to follow-up and the outcome in the models for the censoring weights

<!-- paragraph continued_adherence -->
, and on positivity of continued adherence.

<!-- paragraph weight_notation -->
In the formulas below, $m$ is the trial, $A_m$ is the assigned arm (1 for the intervention and 0 for the comparator), and $L_{m,0}$ is the vector of confounders at the recruiting week. The recruiting week is the first week of the enrollment period in which the person is eligible and on one of the two treatment strategies. The index of the person is omitted.

<!-- paragraph treatment_weights -->
We {{adjust|adjusted}} for `[confounders]` using stabilised inverse probability of treatment weights (Hernán et al. 2008). The treatment weights <!-- use treatment_model --> `[confounders]`<!-- document sap:, as main effects,--> and the trial index

<!-- paragraph treatment_probability -->
$$
\mathrm{logit}\,\Pr(A_m = 1 \mid L_{m,0}, m) = \gamma_0 + \gamma^\top L_{m,0} + f^{A}(m)
$$

<!-- paragraph treatment_numerator -->
Here $f^{A}$ is a function of the trial index. The model is <!-- use trial_fit --> With $\hat{p}_m$ as the fitted probability and $\bar{p}$ as the proportion of person-trials in the intervention arm, the treatment weight is

<!-- paragraph treatment_formula -->
$$
SW^{A}_m = A_m \frac{\bar{p}}{\hat{p}_m} + (1 - A_m) \frac{1 - \bar{p}}{1 - \hat{p}_m}
$$

<!-- paragraph standardisation -->
The weights {{standardise|standardised}} both arms to the distribution of the confounders and the trial index in the enrolled person-trials, which {{are|were}} all intervention person-trials and the sampled comparator person-trials of each trial. Both estimands are therefore marginal effects in that population, which differs from the population of all eligible persons and from the treated population.

<!-- paragraph treatment_fit -->
, <!-- use trial_fit --> The values of the confounders were those at the recruiting week, defined as the first week of the enrollment period in which the person was eligible and on one of the two treatment strategies.

<!-- paragraph skipped_cause -->
If no person-trial in a group is censored for a given cause, its factor is one and no model is fitted.

<!-- paragraph planned_censoring -->
With the default settings, s2 will fit the censoring models `[arms]`. It will use `[models]` for loss to follow-up and deviation during follow-up.

<!-- paragraph censoring_weights -->
For the per-protocol effect, we also {{use|used}} stabilised inverse probability of censoring weights. `[censoring_settings]` <!-- use skipped_cause --> The censoring weight {{is|was}} the product of three factors, one each for <!-- use censoring_causes -->.

<!-- paragraph confounder_change -->
Follow-up {{is|was}} divided into intervals. <!-- use early_change -->, and a new one {{starts|started}} in that week. The confounders {{are|were}} therefore constant within each interval. A deviation at the start of a week {{is|was}} modelled with their values up to the week before. Values recorded in the week of the deviation itself <!-- use same_week -->

<!-- paragraph censoring_models -->
The model for loss to follow-up is fitted to <!-- use censoring_risk --> The model for deviation during follow-up is fitted to <!-- use deviation_risk --> Both are discrete-time models with a complementary log-log link. Let $a$ denote the group used to fit the model, either one arm or both arms pooled. For loss to follow-up or deviation $r$ in interval $j$, the model in group $a$ is

<!-- paragraph censoring_formula -->
$$
\mathrm{cloglog}\,\Pr(C^{r}_{m,j} = 1 \mid u_{m,j}, c_{m,j}, L_{m,j}, \Delta_{m,j}) = \alpha^r_{a,0} + s^{r}_{a}(u_{m,j}) + g^{r}_{a}(c_{m,j}) + \alpha^{r\top}_{a} L_{m,j} + \log \Delta_{m,j}
$$

<!-- paragraph censoring_terms -->
where $u_{m,j}$ is the time since time zero at the start of the interval, $c_{m,j}$ is the calendar period of follow-up, $L_{m,j}$ is the vector of the values of the confounders in the interval, and $\Delta_{m,j}$ is the length of the interval in weeks (Danaei et al. 2013). The numerator models use the time since time zero and the same log interval length offset.

<!-- paragraph time_zero_model -->
Deviation at time zero {{is|was}} modelled with a logistic regression on `[confounders]` in the last week before time zero and the trial index. This model {{is|was}} fitted to all person-trials in the fitting group, including those without any follow-up because of a deviation at time zero, and its numerator {{is|was}} the proportion of that group that {{deviates|deviated}} at time zero.

<!-- paragraph discrete_time -->
Loss to follow-up was modelled with a discrete-time model fitted to <!-- use censoring_risk --> Deviation during follow-up was modelled with a discrete-time model fitted to <!-- use deviation_risk --> Both models included the values of `[confounders]` in the interval, <!-- use follow_up_terms --> (Danaei et al. 2013), and their numerator models included only the time since time zero as a predictor. All four models used the complementary log-log link with the log interval length as an offset. With enough distinct values, additive models used penalised splines and generalised linear models used natural cubic splines.

<!-- paragraph censoring_product -->
The censoring weight of interval $k$ is

$$
SW^{C}_{m,k} = \frac{1 - \bar{d}_a}{1 - \hat{d}_m} \prod_{j=0}^{k-1} \frac{\bar{q}^{L}_{a}(j)}{\hat{q}^{L}_{m,j}} \prod_{j=0}^{k-1} \frac{\bar{q}^{D}_{a}(j)}{\hat{q}^{D}_{m,j}}
$$

where $\hat{d}_m$ is the fitted probability of deviation at time zero and $\bar{d}_a$ is its numerator. The fitted probabilities of remaining free of loss to follow-up ($L$) and of deviation ($D$) in an interval are $\hat{q}^{L}_{m,j}$ and $\hat{q}^{D}_{m,j}$, and $\bar{q}^{L}_{a}(j)$ and $\bar{q}^{D}_{a}(j)$ are their numerators. The product ends at the interval before $k$.

<!-- paragraph truncation -->
The weights {{are|were}} truncated at the <!-- use truncation_limits -->, so that a weight outside this range {{is|was}} set to the nearer of the two percentiles (Cole and Hernán 2008).

<!-- paragraph combined_weights -->
The per-protocol analysis is weighted by the product of the treatment weight and the censoring weight, and the intention-to-treat analysis by the treatment weight.

<!-- paragraph percentiles -->
The percentiles of the per-protocol weight {{are|were}} calculated over all intervals of one comparison, outcome and horizon, in both arms and all trials. The intention-to-treat weight {{is|was}} truncated once per comparison.

<!-- paragraph balance -->
We {{assess|assessed}} the balance of `[confounders]` between the arms with standardised mean differences, before weighting and with the truncated treatment weights.

<!-- paragraph time_terms -->
The form of each time term depends on the number of distinct values in the data to which the model is fitted:

| Number of distinct values | Models for loss to follow-up and deviation during follow-up | Treatment model and model for deviation at time zero |
|---|---|---|
| 10 or more | Penalised spline for an additive model, natural cubic spline with 3 degrees of freedom for a generalised linear model | Natural cubic spline with 3 degrees of freedom |
| 4 to 9 | Natural cubic spline with 3 degrees of freedom | Natural cubic spline with 3 degrees of freedom |
| 2 or 3 | Factor | Factor |
| 1 | No term | No term |

<!-- paragraph calendar_time -->
Calendar time {{is|was}} included as the calendar period in the <!-- use follow_up_models -->. It {{is|was}} included as the trial index in the treatment model and the model for deviation at time zero.

<!-- paragraph knots -->
The two interior knots of a natural cubic spline are the tertiles of the data to which the model is fitted. In the treatment model and the model for deviation at time zero, the spline cannot be used if both knots are at the first trial or both are at the last trial.

<!-- paragraph trial_fallback -->
The trial index {{is|was}} then included as a factor if there {{are|were}} 4 to 9 trials, and as a linear term if there {{are|were}} 10 or more.

<!-- paragraph trial_term -->
For four or more trials we used a natural cubic spline with three degrees of freedom. For two or three trials we used a factor, and for one trial we omitted the term. In the treatment model and the model for deviation at time zero, the spline could not be used if both of its interior knots, at the tertiles, were at the first trial or both were at the last trial.

<!-- paragraph risk -->
The risk in each arm {{is|was}} estimated with a weighted Aalen-Johansen estimator on the weekly grid of stop times. Death {{is|was}} a competing event. The risk difference {{is|was}} <!-- use risk_difference --> The risk ratio {{is|was}} the first risk divided by the second. Both confidence intervals<!-- begin article -->, at the pre-specified level,<!-- end article --> {{are|were}} percentile intervals from <!-- use replicates -->. In each replicate, persons and not person-trials {{are|were}} resampled, and the same resample {{is|was}} used for both arms. The weights {{are|were}} not re-estimated in the bootstrap.

<!-- paragraph nnt -->
Confidence intervals {{are|were}} not reported at times by which either arm {{has|had}} no weighted event. <!-- use nnt_definition -->, so positive values {{indicate|indicated}} benefit. Its confidence interval {{is|was}} reported only when the interval of the risk difference {{excludes|excluded}} zero.

<!-- paragraph minimum_events -->
<!-- begin rule -->Effect estimates {{are|were}} reported only if at least `[m]` events {{are|were}} expected in each arm in each year of follow-up (the minimum-events rule). The expected number of events of an arm in a 52-week year {{is|was}} calculated under the null hypothesis, as <!-- use null_rate --> We {{check|checked}} each year up to <!-- begin article -->`[horizon]`<!-- end article --><!-- document always:the horizon-->. If either arm {{fails|failed}} in any year, we {{withhold|withheld}} <!-- use risk_contrasts --><!-- document exempt:, except in an exempt comparison-->.

<!-- paragraph rule_estimands -->
The rule {{is|was}} applied to the per-protocol analysis with truncated weights. The decision also {{applies|applied}} to the intention-to-treat analysis and to the analyses with untruncated weights.

<!-- paragraph part_year -->
If the horizon {{is|was}} not a whole number of years, the estimate {{is|was}} reported only if the estimate at the next whole year {{meets|met}} the rule.

<!-- paragraph observed_events -->
Whether a year {{meets|met}} <!-- use observed_rate -->

<!-- paragraph rule_off -->
The minimum number of expected events per arm in each year of follow-up {{is|was}} set to 0, so no estimates {{are|were}} withheld.

<!-- paragraph withheld -->
The estimates below {{do|did}} not meet the {{rule|minimum-events rule}} and {{are|were}} not reported. <!-- use longest_horizon -->

<!-- paragraph none_withheld -->
No estimates {{are|were}} withheld

<!-- paragraph overall -->
This refers to the estimates in all persons of a comparison.

<!-- paragraph rule_levels -->
In subgroup analyses, the rule {{is|was}} also applied to each level of the subgroup.

<!-- paragraph confidence -->
The aim of the analysis is to estimate the effects and their precision. No hypothesis of superiority, equivalence or non-inferiority is tested, and no threshold for statistical significance is set. All confidence intervals are two-sided `[conf_level]`% intervals. <!-- use multiplicity -->

<!-- paragraph imputation -->
Missing confounder values at the recruiting week {{are|were}} imputed once, with a hot-deck draw<!-- document sap: from the observed values of that confounder-->. <!-- use last_observed -->, before follow-up {{is|was}} divided into intervals.

<!-- paragraph missing_values -->
The confidence intervals do not account for the uncertainty of the imputation. Weeks with missing treatment status are not used for assignment, and during follow-up they are counted as weeks off the assigned treatment. The number of missing values of each confounder at the recruiting week is reported.

<!-- paragraph effect_modification -->
We {{assess|assessed}} effect modification by `[subgroups]` on the risk difference scale

<!-- paragraph missing_subgroup -->
Observations with a missing subgroup value are not included in the analyses of that subgroup.

<!-- paragraph subgroup_risk -->
Within each subgroup level, we {{estimate|estimated}} <!-- use subgroup_estimates -->

<!-- paragraph subgroup_test -->
One joint Wald test {{assesses|assessed}} whether the risk difference {{is|was}} the same in all levels of a subgroup, on the additive scale. It {{tests|tested}} the <!-- use level_comparison -->, with their covariance over the bootstrap replicates.

<!-- paragraph subgroup_resampling -->
All levels {{use|used}} the same resamples of persons.

<!-- paragraph subgroup_ratio -->
<!-- use relative_modification --> {{is|was}} a secondary measure, on the multiplicative scale. It {{is|was}} reported with a confidence interval and without a test.

<!-- paragraph subgroup_rule -->
The minimum-events rule {{is|was}} applied to each subgroup level. A level that the rule {{withholds|withheld}} {{has|had}} no risk, risk difference or risk ratio. The comparisons with that level and the joint test of its subgroup {{are|were}} then withheld too.

<!-- paragraph no_subgroups -->
No subgroup analyses are planned.

<!-- paragraph sensitivity -->
As a <!-- begin article -->pre-specified <!-- end article -->sensitivity analysis, we {{repeat|repeated}} the per-protocol and the intention-to-treat analyses with untruncated weights (Cole and Hernán 2008). A difference between the truncated and untruncated estimates of an estimand {{is|was}} taken to indicate unstable weights.

<!-- paragraph negative_control -->
We {{use|used}} `[nce]` as a negative control exposure, which is an exposure that shares the confounding of `[intervention]` but is not expected to affect `[outcome]`. The trials of <!-- begin article -->`[nce]`<!-- end article --><!-- document always:the negative control exposure--> {{have|had}} their own population and eligibility criteria, and the same weights and analysis as the trials of `[intervention]`. They therefore {{test|tested}} whether the design and the confounders {{control|controlled}} this type of confounding, although not in the same persons. An association of <!-- begin article -->`[nce]`<!-- end article --><!-- document always:the negative control exposure--> with `[outcome]` may indicate residual confounding or other bias.

<!-- paragraph software -->
The analyses {{are|were}} done in R with the swereg package<!-- document always:, version `[swereg_version]`-->, which {{is|was}} used for the trial emulation, the weighting and the estimation. The swereg package has been validated against simulated data with known true effects and against the TrialEmulation package (Su et al. 2024).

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
The per-protocol estimand censors an individual when <!-- use target_off_strategy --> exceeds the arm's tolerance. A missing treatment status counts as off the strategy. It weights by the inverse probability of censoring, which adjusts for the potential informativeness of that censoring (Hernán and Robins, 2016; Danaei et al., 2013).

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
In a generalized additive model, a time term was a smooth function when it had 10 or more distinct values in the model's data. Otherwise, with 4 or more distinct values it was a natural cubic spline with 3 degrees of freedom. With 2 or 3 it was a categorical term, and with one value it was omitted.

<!-- paragraph target_time_zero_model -->
The numerator of each of these two factors came from a second model that included the time since time zero and the same log interval length offset. The third factor came from a logistic model for a deviation at time zero, conditional on the confounders in the last week before time zero and the enrollment period. It was fitted on every person-trial of the arm, or of both arms pooled, including those whose deviation at time zero left them no follow-up. Its numerator was the proportion of those person-trials that deviated at time zero. The deviation model was fitted only on intervals not lost to follow-up. The product of the three modelled uncensoring probabilities was therefore the joint probability of remaining uncensored.

<!-- paragraph target_truncation -->
To reduce the influence of near-violations of the positivity assumption, the treatment weight was truncated at the <!-- use truncation_limits --> for the intention-to-treat analysis. For the per-protocol analysis, the product of the untruncated treatment weight and the censoring weight was truncated at the same percentiles.

<!-- paragraph target_effects -->
The absolute effect was <!-- use risk_difference --> The relative effect was the ratio of those risks. The risk was the weighted cumulative incidence of the outcome, from the Aalen-Johansen estimator. <!-- use death_event -->, and loss to follow-up censored follow-up. The risk difference was therefore a total effect, which includes an effect of the treatment through death.

<!-- paragraph target_bootstrap -->
The `[conf_level]`% confidence interval of the risk difference was the percentile interval of <!-- use replicates --> that resampled persons, not person-trials. <!-- use nnt_definition -->, reported as the number needed to treat for benefit or for harm according to its sign.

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
Adjusted for in the treatment model and the time-zero censoring model through a term in the trial: a natural spline for 4 or more trials, a factor for 2 or 3 trials, and no term for 1 trial. Also adjusted for in the denominators of the loss and deviation censoring models, through a term in the calendar period of follow-up. In the treatment model and the time-zero censoring model, <!-- use spline_replacement --> a spline that cannot be fitted.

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
Absolute scale: risk difference, with death without the outcome as a competing event, and a percentile interval from <!-- use boot_person --> persons. It is a <!-- use through_death -->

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
Events, person-time and rates were still reported. Which years passed depended on the observed events, through the pooled rate. The rule was a reporting rule and did not guarantee precision or coverage.

<!-- paragraph osf_withheld -->
The estimates below are withheld. The longest reportable horizon is the longest horizon at which the estimate passes the rule for that comparison and outcome.

<!-- paragraph osf_tolerance -->
In `[comparison]`, the tolerance is `[intervention_tolerance]` weeks in the intervention arm and `[comparator_tolerance]` weeks in the comparator arm.

<!-- paragraph osf_design -->
The study emulates a sequence of target trials in register data. Calendar time from ISO year `[first]` to ISO year `[last]` is divided into consecutive enrollment periods of `[width]` weeks, and one trial starts in each enrollment period`[comparisons]`. Eligibility is assessed in every week, and a `[person]` can enter more than one trial.

<!-- paragraph osf_treatment -->
Each `[person]` is assigned to a treatment strategy based on treatment during the enrollment period, as described under 'Measured variables/Exposures'.

<!-- paragraph osf_time_zero -->
Time zero is <!-- use time_zero_week --> in both arms. Only `[persons]` who are still under observation at time zero, and who have none of the outcomes listed under 'Measured variables/Outcomes' during the enrollment period, enter the trial. A `[person]` with an outcome before the enrollment period is excluded only if this is an eligibility criterion.

<!-- paragraph osf_follow_up -->
Follow-up starts at time zero and ends at the first of the following: the outcome; death; loss to follow-up, defined as the first week after time zero without observation; `[admin]`; and the end of the analysis horizon. <!-- use death_event -->, and not censoring. The horizons are `[horizons]`.`[scope]`

<!-- paragraph osf_deviation -->
Under the per-protocol estimand, follow-up also ends at deviation, defined as the first week off the assigned strategy beyond the tolerance of the arm. Weeks with a missing treatment value are counted as weeks off the assigned strategy. Under the intention-to-treat estimand, <!-- use itt_deviation -->

<!-- paragraph osf_zero_tolerance -->
The tolerance is 0 weeks in all arms, so any week off the assigned strategy is a deviation.

<!-- paragraph osf_draw -->
In each comparison and each trial, every eligible `[person]` in the intervention arm is enrolled. Comparators are sampled at random within each trial from the eligible `[persons]` in the comparator arm: `[ratio]`, or all of them if there are fewer. <!-- use no_matches -->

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
The effects are the risk difference and risk ratio at the end of each horizon. The weighted Aalen-Johansen estimator treats death without the outcome as a competing event. The risk difference is therefore a <!-- use through_death -->. <!-- use osf_bootstrap -->

<!-- paragraph osf_balance -->
Confounder balance is reported as standardized mean differences before and after weighting, together with the distribution of the weights.

<!-- paragraph osf_intervals -->
Follow-up is split into intervals of `[width]` weeks from time zero. An interval ends early where a confounder changes. The <!-- use follow_up_models --> include the log length of each interval as an offset. The treatment model and the model for deviation at time zero are logistic regressions with one observation per person-trial.

<!-- paragraph osf_covariates -->
Confounders are included in the weight models as main effects, without interactions or splines. Numeric confounders are included as one linear term, binary confounders as one term, and categorical confounders as indicator variables with the first level as the reference. The choice of reference does not change the fitted weights. The categories are listed under 'Code list'.

<!-- paragraph osf_time_terms -->
The time since time zero, the trial and calendar time are each included as a spline, as a factor, or not at all, depending on the number of distinct values, as described in section 1.8.9 of the methods article. Only the treatment model and the model for deviation at time zero have one more rule: if the spline of the trial cannot be fitted, <!-- use spline_replacement --> it.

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
Events, person-time, rates and the risk curve are still reported.

<!-- paragraph osf_estimands -->
The rule is applied to the per-protocol estimate. The intention-to-treat estimate is reported if, and only if, the per-protocol estimate is reported, and to the same horizon.

<!-- paragraph osf_observed -->
Whether a year passes <!-- use observed_rate -->

<!-- paragraph osf_rare_covariates -->
Rare confounders: `[which]` <!-- use rare_covariate --> in every arm of `[drivers]` have it at baseline. Otherwise `[persons]` who have it are excluded from every comparison. This is <!-- use rare_basis -->.

`[candidates]`

<!-- paragraph osf_rare_conditions -->
Rare conditions: each <!-- use rare_covariate --> have the condition at baseline in every arm of `[drivers]`. Otherwise `[persons]` with the condition are excluded from every comparison. This is <!-- use rare_basis -->.

`[candidates]`

<!-- paragraph osf_sensitivity -->
The per-protocol and the intention-to-treat analyses are each repeated with untruncated weights, and the results are reported together with those for truncated weights.

<!-- paragraph osf_subgroups -->
Subgroup analyses estimate the risks and contrasts within each level of `[subgroups]`.

<!-- paragraph osf_subgroup_risk -->
Within each level, the subgroup analyses estimate <!-- use subgroup_estimates -->. <!-- use subgroup_test --> <!-- use subgroup_ratio -->

<!-- paragraph osf_imputation -->
A missing confounder value at the recruiting week is replaced by one value drawn at random from the observed values of that confounder (single hot-deck imputation). <!-- use last_observed -->. Weeks with a missing treatment value are not used for assignment in the enrollment period, and during follow-up they are handled as described under 'Study design'. The rules are given in section 1.8.7 of the methods article (`[url]`).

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
the risk in each arm, the risk difference and the risk ratio at each horizon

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
Percentile intervals use <!-- use boot_person --> `[persons]`. Each effect is reported with its `[conf_level]`% confidence interval.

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

<!-- paragraph article_assignment -->
Arm classification in an enrollment period reads only the weeks in which the person is eligible and holds one of the two arm values. It drops every other week first. A person enters the intervention arm when at least one of those weeks holds the intervention value. A person enters the comparator arm when all of them hold the comparator value. <!-- use drop_untreated -->.

<!-- paragraph article_draw -->
All intervention person-trials of an enrollment period are enrolled. Comparators enter by incidence density sampling from the same enrollment period, with a seed stated in the specification. A specification without a seed is refused, so every draw can be reproduced. The draw takes the comparator-to-intervention ratio times the number of intervention person-trials, rounded to a whole number. Where fewer qualified comparators remain, the draw takes all of them.

<!-- paragraph article_draw_order -->
The draw runs after the time-zero checks of 1.4, so it refills the ratio from qualified comparators alone. It is stratified by the enrollment period, not by the week, and it <!-- use draw_variables -->. It attaches no comparator to an intervention person-trial, <!-- use no_match_conditioning --> The weights carry all confounding adjustment (1.8.1). The draw bounds computation.

<!-- paragraph article_landmark -->
An outcome before the enrollment period excludes the person only through an eligibility criterion on the outcome column. <!-- use earlier_outcome --> <!-- use time_zero_event --> <!-- use immortal_time -->

<!-- paragraph article_intervals -->
Each enrolled person-trial is split into follow-up intervals of the same width as the enrollment period. Their number is the horizon divided by the width, rounded up. The first interval opens at time zero, and the last one ends at the horizon. Follow-up time counts weeks from time zero.

<!-- paragraph article_change -->
Each interval gives one row of the analysis data, or more. A row ends early when the value of a confounder differs from the week before, and a new row starts in that week.

<!-- paragraph stop_outcome -->
the first outcome at or after time zero;

<!-- paragraph stop_death -->
death without the outcome, which is a competing event;

<!-- paragraph stop_loss -->
loss to follow-up: the first week after time zero without observation, whether a gap in observation or the end of the record;

<!-- paragraph stop_deviation -->
under the per-protocol estimand only, a protocol deviation;

<!-- paragraph stop_end -->
the administrative end of study;

<!-- paragraph stop_horizon -->
the analysis horizon.

<!-- paragraph article_competing_death -->
The specification names the column that holds the week of death from any cause. A record that ends at a death is a competing event, and never loss. When the study marks the week of death alone as not observed, the death still counts. A gap in observation that starts in an earlier week stops follow-up as loss, and a later death is then not counted. When the outcome is death from any cause, no competing death exists.

<!-- paragraph article_deviation -->
A protocol deviation stops per-protocol follow-up <!-- use first_off_week --> tolerance of the arm. <!-- use outcome_at_deviation --> or later is not counted, even in the same follow-up interval. The row that contains the deviation is kept, but it ends at the start of the deviation week and is marked as censored by deviation. It contributes its person-time before that week.

<!-- paragraph article_gap -->
A gap is a week without observation between two observed weeks. It stops follow-up under both estimands at the start of its first absent week, and no tolerance applies. An outcome in that week or later is never counted, even in the same follow-up interval. The row that contains the gap is kept. It ends at the start of the first absent week and is marked as censored by loss to follow-up.

<!-- paragraph tie_outcome -->
an outcome counts, and the row is not censored;

<!-- paragraph tie_death -->
a death without the outcome in that week is a competing event, and the row is not censored;

<!-- paragraph tie_horizon -->
an administrative end or the horizon is complete follow-up, so a <!-- use no_later_censoring -->;

<!-- paragraph tie_loss -->
loss to follow-up is labelled loss and not deviation, <!-- use loss_tie -->

<!-- paragraph tie_deviation -->
A deviation stops follow-up at the start of its week. A deviation in the week of death therefore comes first, and the death is not counted.

<!-- paragraph article_week -->
Every stop is exact to the week. None is rounded to the edge of a follow-up interval. A trial whose time zero falls after the administrative end contributes no follow-up.

<!-- paragraph article_discordance -->
Under the per-protocol estimand, deviation is read from the weekly records. A week is discordant when it does not hold the value of the assigned arm. A week with a missing treatment value and a week outside both arms are discordant in both arms.

<!-- paragraph article_tolerance -->
Each arm has a tolerance ${k}$, the number of consecutive discordant weeks it allows. A concordant week resets the run. The deviation falls at the start of week $({k}+1)$ of a run of consecutive discordant weeks. A tolerance of 0 therefore places it at the start of the first discordant week.

<!-- paragraph article_itt -->
A run that starts before time zero counts only its weeks from time zero. An absent week breaks a run. No grace period applies, and the pipeline does not clone person-trials. A treatment deviation never stops follow-up under the intention-to-treat analogue.

<!-- paragraph article_death -->
The risk of an outcome is its cumulative incidence. <!-- use death_event -->, and the end of observation censors follow-up (1.6).

<!-- paragraph article_total -->
A person who dies without the outcome never has it, and stays in the denominator. The risk difference is therefore a total effect, and it includes an effect of the intervention through death.

<!-- paragraph article_treatment -->
The baseline row of each person-trial is its first follow-up row, at follow-up week 0. A logistic regression of the assigned arm is fit there. It holds the confounders at the recruiting week, as main effects, and the trial:

<!-- paragraph article_censoring -->
swereg fits one model for each cause, separately in each arm by default. It can also pool both arms. The index ${a}$ denotes the arm or the pooled group. <!-- use skipped_cause --> Each model fits on the rows where its cause can be observed:

<!-- paragraph article_loss -->
Loss is observed at the end of a row, after the outcome or the death of that row. The loss model fits on the rows without an outcome and without a competing death.

<!-- paragraph article_protocol_deviation -->
A deviation is observed at the start of the next row, and a person who is lost cannot be seen to deviate. The deviation model fits on the rows of the loss model that were not lost.

<!-- paragraph article_time_zero_model -->
The time-zero model fits on every person-trial under follow-up at time zero, including those that deviate there and keep no row.

<!-- paragraph article_link -->
Both models use the complementary log-log link in discrete time, with the log interval length as an offset. By default they are generalised additive models. Setting `estimate_ipcw_pp_with_gam = FALSE` selects generalised linear models.

<!-- paragraph article_truncation -->
Truncation sets a weight below the <!-- use truncation_lower --> percentile to the <!-- use truncation_lower --> percentile, and a weight above the <!-- use truncation_upper --> percentile to the <!-- use truncation_upper --> percentile. It removes no row. The percentiles come from all rows of the panel, pooled over arms and trials. The intention-to-treat analysis truncates the treatment weight once per enrollment, before the outcome is prepared. The per-protocol analysis truncates the product and not its components, so extreme components can offset each other. It takes the percentiles over all rows of each analysis, one per comparison, outcome and follow-up.

<!-- paragraph article_truncation_fixed -->
with 0.01 and 0.99 fixed in the code.

<!-- paragraph article_bootstrap -->
The interval of the risk difference is a percentile interval from a person-level (cluster) bootstrap, with `[n_boot]` replicates and a fixed seed. Each analysis runs four bootstraps, one for each risk difference of 1.8.5, with the same replicate count and seed. Each replicate draws ${N}$ persons with replacement, and a drawn person brings all of their person-trials. One resample serves both arms.

<!-- paragraph article_refit -->
The weights keep their estimated values in every replicate: the models of 1.8.1 and 1.8.2 are not refitted.

<!-- paragraph article_minimum -->
The minimum-events rule decides whether an estimand is reported. Follow-up is cut into years of 52 weeks from time zero

<!-- paragraph article_threshold -->
A year passes when $E_{0,y}$ and $E_{1,y}$ both reach the threshold that the specification states: the minimum expected events per arm per year. <!-- use osf_reportable -->

<!-- paragraph article_rule -->
The rule decides the per-protocol estimand. The intention-to-treat estimand of the same analysis follows that decision: it is reported exactly when the per-protocol estimand is, to the same reportable horizon. The decision covers the intention-to-treat estimates on the truncated and on the untruncated treatment weight. One decision then holds for both estimands and both weights of a comparison.

<!-- paragraph article_imputation -->
A missing confounder value at the recruiting week is singly imputed. The default draws one hot-deck value from the observed values, under a fixed seed.

<!-- paragraph article_fill -->
A later missing weekly value takes the last observed weekly value of the same person, from the recruiting week on. This happens before the rows are split, so a change from observed to missing starts no new row.

<!-- paragraph article_subgroups -->
The pipeline also estimates the risks, the risk difference and the risk ratio within each level, at the end of follow-up and for both estimands. Each estimate is that of 1.8.5 on the person-trials of the level. <!-- use level_week --> The number of person-trials with a missing level is reported.

<!-- paragraph article_joint_test -->
The test of effect modification on the absolute scale asks whether the risk difference is the same in every level. It is one Wald test of the ${K}-1$ <!-- use level_comparison -->.

<!-- paragraph article_ratio -->
<!-- use relative_modification --> measures effect modification on the multiplicative scale. It is secondary. It is reported with a percentile interval and without a test.

<!-- paragraph article_resampling -->
All levels share one bootstrap draw of persons.

<!-- paragraph article_subgroup_rule -->
A level fails the minimum-events rule (1.8.6). That level then has no risk, no risk difference and no risk ratio.

<!-- paragraph article_time_terms -->
The loss and deviation numerators use one axis, the time since time zero, with the same log interval length offset. The treatment-weight model and the time-zero model use only the trial axis.

<!-- paragraph article_fallback -->
The two baseline models have one more rule. The two interior knots of the natural spline are the tertiles of the trial over the fitted person-trials. The spline cannot be fitted when both knots are at the first trial, or both at the last. This happens when about two thirds of the person-trials or more are in that trial. The trial term is then a factor for 4 to 9 trials, and a linear term for 10 or more.

<!-- paragraph article_sampling -->
The draw is incidence density sampling, stratified by the `period_width`-week enrollment period, and it <!-- use draw_variables -->. It forms no matched set.

<!-- paragraph article_grace -->
Follow-up opens at time zero, <!-- use time_zero_week -->. Deviation thereafter censors <!-- use first_off_week --> arm's tolerance.

<!-- paragraph timing_draw -->
<!-- use seeded_sampling --> of qualified comparators, taken inside one enrollment period. Every qualified intervention person-trial enrolls. The draw then <!-- use period_multiple --> qualified intervention person-trials, or every remaining qualified comparator when the enrollment period holds fewer.

<!-- paragraph timing_weight -->
The sampling is <!-- use period_sampling --> Two individuals in one enrollment period are recruited up to `period_width - 1` weeks apart. The draw <!-- use draw_variables -->. It attaches no comparator to an intervention individual, so it forms no matched set. swereg adjusts for the remaining measured confounders afterwards, with inverse probability of treatment weights fitted on the confounders read at the recruiting week.

<!-- paragraph timing_discordance -->
An assessment is discordant when `time_treatment_var` does not hold the assigned arm of that person-trial. <!-- use missing_discordant -->

<!-- paragraph timing_tolerance -->
<!-- use allowed_weeks --> For tolerance `k`, follow-up stops at the left edge of the `(k + 1)`th consecutive discordant week. <!-- use outcome_at_deviation --> does not count. An observation gap stops follow-up the same way.

<!-- paragraph timing_gap -->
An internal gap in the weekly sequence stops follow-up at the first absent week, under both estimands. No tolerance applies, because loss to follow-up is not discordance. The person may return in a later week. She is still censored at the gap, and an outcome at or after the gap week never counts.

<!-- paragraph timing_change -->
The panel is one row per person-trial interval, and one more for each week in which a confounder changes inside it. Nothing is expanded weekly.

<!-- paragraph timing_boundary -->
Follow-up stops at the earliest boundary. Every boundary is a week on one scale, so two of them can fall on the same week. One rule then labels the row.

<!-- paragraph timing_tie_outcome -->
An outcome event counts, and the row is not censored.

<!-- paragraph timing_tie_horizon -->
An administrative end or a requested follow-up end is complete follow-up. A <!-- use no_later_censoring -->.

<!-- paragraph timing_tie_loss -->
Loss to follow-up takes precedence over a protocol deviation, <!-- use loss_tie -->

<!-- paragraph timing_censoring -->
The censoring weight has one model for each way that per-protocol follow-up stops. `censor_loss` marks the row that a loss stops, and `censor_deviation` marks the row that a deviation stops. A woman who is discordant in follow-up week 1 stops at time zero, so she keeps no row. `$time_zero_deviation` keeps her, and the time-zero model of the censoring weight fits on that record.

<!-- paragraph term_year -->
One 52-week window of follow-up from time zero: `(0, 52]`, `(52, 104]`, and so on. In whole weeks, these are weeks 1 to 52 and weeks 53 to 104. A `follow_up` that is not a multiple of 52 weeks takes the decision of the ETT at the next whole year. The rule does not judge its partial last year.

<!-- paragraph term_expected -->
An arm's expected events in a follow-up year: its weighted person-years multiplied by the pooled weighted event rate of both arms in that year. They are computed under the null.

<!-- paragraph term_reportable -->
The end of the last follow-up year before the first year in which either arm has fewer than `min_expected_events_per_arm_per_year` expected events. It is 0 when the first year fails, and the ETT's `follow_up` when no year fails.

<!-- paragraph term_deviation -->
Deviation after time zero censors per-protocol follow-up <!-- use first_off_week --> arm's tolerance.

<!-- paragraph term_draw -->
swereg uses **incidence density sampling** within each sequential trial. Within each enrollment period, it takes a seeded random sample of comparator individuals. The sample size is the stated comparator-to-intervention ratio, for example 5:1, applied to that period's count of intervention individuals. Where the enrollment period holds fewer comparators than that, the draw takes all of them. The draw is therefore <!-- use calendar_draw -->. It attaches no comparator individual to an intervention individual, <!-- use no_match_conditioning --> <!-- use repeat_person -->

<!-- paragraph repeat_person -->
A person can be an intervention individual in one trial and a comparator individual in another.

<!-- paragraph workflow_draw -->
Enrollment itself is the comparator draw in each enrollment period. Within each `period_width`-week enrollment period, swereg <!-- use period_multiple --> people assigned to the intervention. Where the enrollment period holds fewer comparators than that, swereg takes all of them. <!-- use seeded_sampling -->. It is <!-- use calendar_draw -->, and it attaches no comparator to a person assigned to the intervention, so it forms no matched set.

<!-- paragraph workflow_assignment -->
swereg reads only the weeks of an enrollment period in which the person is eligible and on one of the two strategies. One such week on the intervention suffices for assignment to that arm. All such weeks must be on the comparator for assignment to that arm. A week with `NA` treatment does not prevent comparator assignment. <!-- use drop_untreated -->, and enters neither arm.

<!-- paragraph workflow_effects -->
The risk difference is <!-- use risk_difference --> The risk ratio divides the first risk by the second. Both intervals use bootstrap samples of persons.

<!-- paragraph workflow_subgroups -->
A joint Wald test assesses whether the risk differences are equal across levels.

<!-- paragraph matched_intervention -->
Every eligible person on the intervention in at least one eligible week of the enrollment period is enrolled. This includes prevalent users when there is no washout.

<!-- paragraph matched_comparator -->
Comparators are sampled from the eligible comparators of that period, `comparator_to_intervention_ratio` times the number of interventions, with the spec's `seed`.

<!-- paragraph registration_rare -->
Each candidate confounder held by fewer than `min_n` persons in at least one arm of the driving comparisons <!-- use exclusion_rule --> The other candidates stay confounders.

<!-- paragraph registration_null -->
The minimum-events rule computes the same expected events under the null for each follow-up year of 52 weeks. The expected events of an arm are the pooled weighted rate of both arms times the weighted person-years of the arm.

<!-- paragraph registration_rule -->
At s3, the pooled rate holds the observed events of both arms. So the years that pass depend on the outcome data. <!-- use reporting_rule --> The rule decides the per-protocol estimand, and the intention-to-treat estimand follows that decision.

<!-- paragraph registration_missing -->
include a single hot-deck imputation of a missing confounder value at entry.

<!-- paragraph calendar_draw -->
<!-- use period_sampling --> It <!-- use draw_variables -->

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
No correction is made for multiple comparisons, outcomes or horizons.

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
{{are|were}} estimated with a logistic regression of the assigned arm on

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
The number needed to treat {{is|was}} the negative reciprocal of the risk difference

<!-- paragraph rare_candidate -->
A candidate condition held by fewer than `[min_n]` persons in at least one arm

<!-- paragraph immortal_time -->
The enrollment period therefore {{contributes|contributed}} no follow-up and no immortal time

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
