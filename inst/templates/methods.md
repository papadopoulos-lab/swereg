We emulated a sequence of target trials<!-- begin one_comparison --> of `[intervention]` versus `[comparator]`<!-- end one_comparison --><!-- document several_comparisons: in each of `[n_comparisons]` comparisons--> for <!-- begin article -->`[outcome]`<!-- end article --><!-- document always:`[outcome_count]`--> (Hernán et al. 2008; Hernán and Robins 2016; Cashin et al. 2025). <!-- begin article -->The data came from the Swedish national health registers.<!-- end article --><!-- document always:`[data_sources]`-->

<!-- document several_comparisons:
The comparisons were:

`[comparison_list]`
-->

## Eligibility, treatment strategies and assignment

Persons could become eligible at many calendar times, so we emulated a sequence of trials (Hernán et al. 2008; Danaei et al. 2013; Caniglia et al. 2023). Each trial had an enrollment period of `[width]` weeks, and a new enrollment period started every `[width]` weeks.<!-- begin wide_period --> We used enrollment periods of `[width]` weeks instead of 1 week to reduce the number of trials and the computation.<!-- end wide_period --> The trials were numbered in calendar order, and this number is called the trial index. A person could enter several trials, and each entry was counted as a person-trial. The data were weekly, and all eligibility criteria were assessed in every week of the enrollment period. Look-back windows were counted in calendar weeks.<!-- begin article --> A comparison could have additional eligibility criteria, including a range of calendar years for trial entry.<!-- end article -->

<!-- document inclusion:
The inclusion criteria were:

`[inclusion_list]`
-->

<!-- document exclusion:
The exclusion criteria were:

`[exclusion_list]`
-->

<!-- begin washout --><!-- begin every_washout -->We applied<!-- end every_washout --><!-- document some_washouts:In `[washout_comparisons]`, we applied--> a new-user criterion, under which a week was ineligible if the person had used `[intervention]` <!-- begin finite_look_back -->in the preceding `[washout]`<!-- end finite_look_back --><!-- document lifetime_look_back:at any earlier time--><!-- document several_look_backs:during the look-back period before that week-->.<!-- document merged_washouts: `[other_washout_list]`--><!-- begin lifetime_washout --> With a lifetime washout, a person could start treatment in at most one trial<!-- document several_comparisons: of such a comparison-->. Earlier use of `[intervention]` could be identified only from the start of the data (`[data_start]`), so the lifetime look-back was shortest in the first trial and became longer with calendar time.<!-- end lifetime_washout --><!-- begin finite_washout --> With a finite washout, a person could start treatment again in a later trial after `[washout]` without treatment.<!-- end finite_washout --><!-- end washout -->

<!-- document look_back_list:
The look-back period of this criterion was:

`[look_back_list]`
-->

<!-- document other_washouts:
`[other_washout_list]`
-->

Persons were assigned to an arm based on the weeks of the enrollment period in which they were eligible and were on one of the two treatment strategies. They were assigned to the intervention arm if they were on `[intervention]` in at least one of these weeks, and to the comparator arm if they were on `[comparator]` in all of them. Persons without any such week were not eligible for that trial.

<!-- document one_comparison:
Before any eligibility criterion was applied, the data included `[persons_first]` persons and `[trials_first]` person-trials. After all criteria had been applied, and before comparators were sampled, `[persons_last]` persons and `[trials_last]` person-trials remained.
-->

<!-- document several_comparisons:
The table below gives the number of persons and person-trials in each comparison, before any eligibility criterion was applied and after all criteria had been applied. The second count was made before comparators were sampled.

| Comparison | Persons, before criteria | Person-trials, before criteria | Persons, after criteria | Person-trials, after criteria |
|---|---:|---:|---:|---:|
`[persons_table]`
-->

All eligible intervention person-trials were enrolled. To limit the computation, we selected comparators by incidence density sampling within each trial<!-- begin one_ratio -->, at a ratio of `[k]`:1<!-- end one_ratio --> and with a fixed random seed. The number of comparator person-trials sampled was <!-- begin article -->`[k]` times<!-- end article --><!-- document one_ratio:`[k_times]`--><!-- document several_ratios:a fixed multiple of--> the number of intervention person-trials in that trial, or all eligible comparator person-trials if there were fewer. Sampling was stratified by enrollment period and by no other variable. No matched sets were formed, and none were used in the analysis.

<!-- document several_ratios:
The ratio of comparator to intervention person-trials was:

`[ratio_list]`
-->

<!-- document one_comparison:
In the intervention arm, `[intervention_eligible]` person-trials were eligible and `[intervention_enrolled]` were enrolled. In the comparator arm, `[comparator_eligible]` person-trials were eligible and `[comparator_enrolled]` were enrolled. Eligible person-trials are those that met all criteria, before comparators were sampled.
-->

<!-- document several_comparisons:
The table below gives the number of eligible and enrolled person-trials in each arm, summed over the trials of the comparison. Eligible person-trials are those that met all criteria, before comparators were sampled, and enrolled person-trials are those that were included after sampling.

| Comparison | Arm | Eligible person-trials | Enrolled person-trials |
|---|---|---:|---:|
`[arm_table]`
-->

## Follow-up and outcomes

Time zero was a landmark, defined as the first week after the end of the enrollment period. Persons entered the trial only if they were still under observation at time zero and had none of the study outcomes during the enrollment period. The enrollment period therefore contributed no follow-up and no immortal time (Hernán and Robins 2016; Caniglia et al. 2023). Persons with an outcome before the enrollment period were excluded only if this was an eligibility criterion.

<!-- document always:
The outcomes were:

`[outcome_list]`
-->

<!-- document outcome_codes:Each code included all codes that start with it.--><!-- document outcome_codes_minus: Codes that start with ! were excluded from the codes listed before them.-->

Follow-up ended at the earliest of `[outcome]`, death, loss of observation, the administrative end of study (`[end]`) and the horizon<!-- begin one_horizon --> of `[horizon]`<!-- end one_horizon -->.<!-- document several_horizons: The horizons were `[horizon_names]`.--> Loss of observation was defined as the first week after time zero in which the person was not under observation, either because of a gap or because the record had ended. No tolerance was applied to gaps in observation, and outcomes in that week or later were not counted. The end of follow-up was determined to the week. Death without the outcome was a competing event, and loss of observation was treated as censoring. The risk of an outcome was its cumulative incidence, so a person who died without the outcome never had it.

<!-- document horizon_list:
The horizons of each comparison were:

`[horizon_list]`
-->

In the per-protocol analysis, follow-up also ended at deviation from the assigned treatment, defined as <!-- begin one_tolerance -->more than `[tolerance]` consecutive weeks<!-- end one_tolerance --><!-- document zero_tolerance:any week--><!-- document several_tolerances:more consecutive weeks than the tolerance of the arm--> off that treatment.<!-- document arm_tolerances: The tolerance was `[intervention_tolerance]` weeks in the intervention arm and `[comparator_tolerance]` weeks in the comparator arm.--> Weeks with missing treatment status were counted as weeks off the assigned treatment. Follow-up ended at the start of the first week <!-- begin some_tolerance -->beyond the tolerance<!-- end some_tolerance --><!-- document zero_tolerance:off the assigned treatment-->, and <!-- begin article -->`[outcome]` events<!-- end article --><!-- document always:outcomes--> in that week or later were not counted (Danaei et al. 2013). In the intention-to-treat analysis, deviation did not end follow-up.

<!-- document tolerance_list:
The tolerance was:

`[tolerance_list]`
-->

## Causal contrasts and identifying assumptions

We considered two estimands (Danaei et al. 2013). The observational analogue of the intention-to-treat effect compared the arms as assigned, regardless of later changes in treatment. The per-protocol effect compared <!-- begin one_comparison -->sustained `[intervention]` with sustained `[comparator]`<!-- end one_comparison --><!-- document several_comparisons:sustained adherence to the intervention with sustained adherence to the comparator-->. Both effects were conditional on being under observation at time zero of each trial and on having no study outcome during the enrollment period.

For both estimands, we reported marginal incidence rate ratios (IRRs), together with weighted event counts and rates per `[denominator]` person-years in each arm. We also reported the risk difference at the end of follow-up per `[denominator]` persons, and the corresponding number needed to treat for benefit (NNTB) or for harm (NNTH) (Altman 1998). The risk difference was the total effect of the treatment on the outcome. The total effect includes an effect through death, because a treatment that changes mortality also changes how many persons can have the outcome.

Identification relied on consistency, positivity and no unmeasured confounding of treatment assignment given `[confounders]`. For the per-protocol effect, it also relied on the inclusion of the common causes of deviation, loss of observation and the outcome in the models for the censoring weights.

## Statistical analysis

<!-- document confounders:
The confounders were:

`[confounder_list]`
-->

<!-- document rare_excluded_one:
Persons with the characteristic below were excluded from all comparisons, because fewer than `[min_n]` persons in the smaller arm of `[decided_by]` had it at baseline.-->
<!-- document rare_excluded_several:
Persons with any of the characteristics below were excluded from all comparisons, because fewer than `[min_n]` persons in the smaller arm of `[decided_by]` had each of them at baseline.-->

<!-- document rare_excluded:
`[excluded_list]`
-->

<!-- document rare_none_one:
The confounder below was adjusted for. It would have been an exclusion criterion if fewer than `[min_n]` persons in the smaller arm of `[decided_by]` had had it at baseline.

`[kept_list]`
-->

<!-- document rare_none_several:
The confounders below were adjusted for. Each of them would have been an exclusion criterion if fewer than `[min_n]` persons in the smaller arm of `[decided_by]` had had it at baseline.

`[kept_list]`
-->

We adjusted for `[confounders]` using stabilised inverse probability of treatment weights (Hernán et al. 2008). The treatment weights were estimated with a logistic regression of the assigned arm on `[confounders]` and the trial index, fitted once to all trials pooled and separately for each comparison. The values of the confounders were those at the recruiting week, defined as the first week of the enrollment period in which the person was eligible and on one of the two treatment strategies. The weights standardised both arms to the distribution of the confounders and the trial index in the enrolled person-trials, which were all intervention person-trials and the sampled comparator person-trials of each trial. Both estimands are therefore marginal effects in that population, which differs from the population of all eligible persons and from the treated population.

For the per-protocol effect, we also used stabilised inverse probability of censoring weights, estimated separately in each arm. The censoring weight was the product of three factors, one each for loss of observation, deviation during follow-up and deviation at time zero. Follow-up was divided into intervals. An interval ended early when the value of a confounder differed from the week before, and a new one started in that week. The confounders were therefore constant within each interval. A deviation at the start of a week was modelled with their values up to the week before. Values recorded in the week of the deviation itself were not used, because weekly data do not show which came first. Loss of observation was modelled with a discrete-time model fitted to the intervals without an outcome or a death. Deviation during follow-up was modelled with a discrete-time model fitted to the intervals without an outcome, a death or loss of observation. Both models included the values of `[confounders]` in the interval, the time since time zero and the calendar period of follow-up (Danaei et al. 2013), and their numerator models included only the time since time zero. Each time term was a penalised spline if there were enough distinct values, and a simpler term otherwise. Deviation at time zero was modelled with a logistic regression on `[confounders]` in the last week before time zero and the trial index. This model was fitted to all person-trials, including those without any follow-up because of a deviation at time zero, and its numerator was the proportion of person-trials that deviated at time zero.

The weights were truncated at the 1st and 99th percentiles, so that a weight outside this range was set to the nearer of the two percentiles (Cole and Hernán 2008). We assessed the balance of `[confounders]` between the arms with standardised mean differences, before weighting and with the truncated treatment weights.

The outcome model was a weighted quasi-Poisson marginal structural model of the event indicator on the assigned arm, with log person-time as the offset. It also included the trial index and the time since time zero at the start of each interval (Danaei et al. 2013; Su et al. 2024), each as a natural spline with 3 degrees of freedom if it had 4 or more distinct values and as a factor if it had 2 or 3. The exponentiated coefficient of the arm was the estimate of the marginal IRR, pooled across trials.

Calendar time was included as the calendar period in the models for loss of observation and deviation during follow-up. It was included as the trial index in the outcome model, the treatment model and the model for deviation at time zero. The form of the trial index followed the rule above for the outcome model in all three, with one exception. In the treatment model and the model for deviation at time zero, the spline could not be used if both of its interior knots, at the tertiles, were at the first trial or both were at the last trial. The trial index was then included as a factor if there were 4 to 9 trials, and as a linear term if there were 10 or more.

When events are rare, the IRR approximates the marginal hazard ratio (Thompson 1977). Because persons contributed several observations within and across trials, confidence intervals were based on survey-linearised (sandwich) standard errors clustered on the person (Hernán et al. 2008; Danaei et al. 2013).<!-- document always: All confidence intervals were two-sided `[conf_level]`% intervals, and no correction was made for multiple comparisons, outcomes or horizons.-->

The risk in each arm was estimated with a weighted Aalen-Johansen estimator on the weekly grid of stop times. Death was a competing event, and the weights were those of the IRR. The risk difference was the risk in the intervention arm minus the risk in the comparator arm. Its confidence interval<!-- begin article -->, at the pre-specified level,<!-- end article --> was the percentile interval of 500 bootstrap replicates. In each replicate, persons and not person-trials were resampled, and the same resample was used for both arms. The weights were not re-estimated in the bootstrap.

Confidence intervals were not reported at times by which either arm had no weighted event. The number needed to treat was the negative reciprocal of the risk difference, so positive values indicated benefit. Its confidence interval was reported only when the interval of the risk difference excluded zero.

<!-- begin rule -->Effect estimates were reported only if at least `[m]` events were expected in each arm in each year of follow-up (the minimum-events rule). The expected number of events of an arm in a 52-week year was calculated under the null hypothesis, as its weighted person-time multiplied by the pooled weighted event rate of both arms. If either arm had fewer expected events in any year up to <!-- begin article -->`[horizon]`<!-- end article --><!-- document always:the horizon-->, we did not report the IRR, risk difference or number needed to treat<!-- document exempt:, except in an exempt comparison-->.<!-- begin part_year --> If the horizon was not a whole number of years, the estimate was reported only if the estimate at the next whole year met the rule.<!-- end part_year --> Whether a year met the rule depended on the observed events, because they determined the pooled event rate.<!-- end rule --><!-- document rule_off:The minimum number of expected events per arm in each year of follow-up was set to 0, so no estimates were withheld.-->

<!-- document exempt:
`[exempt_list]`
-->

<!-- document withheld:
The estimates below did not meet the minimum-events rule and were not reported. The longest reportable horizon is the longest horizon at which the estimate met the rule for that comparison and outcome.

`[withheld_list]`
-->

<!-- document not_reported:
`[not_reported_list]`
-->

<!-- document none_withheld:
No estimates were withheld because of the minimum-events rule.
-->

<!-- document subgroups_withheld:
This refers to the estimates in all persons of a comparison. Estimates in subgroups are not covered.
-->

Missing confounder values at the recruiting week were imputed once, with a hot-deck draw. A later missing weekly value was replaced by the last observed value of the same person from the recruiting week on, before follow-up was divided into intervals.<!-- begin subgroups --> We assessed effect modification by `[subgroups]` with Wald tests of the interaction between treatment and subgroup, and estimated the IRR within each subgroup level.

Within each subgroup level, we also estimated the risk in each arm, the risk difference and the risk ratio at each horizon. One joint Wald test assessed whether the risk difference was the same in all levels of a subgroup, on the additive scale. It tested the differences between the risk difference of each level and that of the first level, with their covariance over the bootstrap replicates. All levels used the same resamples of persons. The ratio of the risk ratios of two levels was a secondary measure, on the multiplicative scale. It was reported with a confidence interval and without a test.<!-- end subgroups --><!-- begin subgroups_withheld --> The minimum-events rule was applied to each subgroup level. A level that the rule withheld had no IRR, risk, risk difference or risk ratio. The comparisons with that level and both tests of effect modification of its subgroup were then withheld too.<!-- end subgroups_withheld -->

## Sensitivity analyses

As a <!-- begin article -->pre-specified <!-- end article -->sensitivity analysis, we repeated the per-protocol and the intention-to-treat analyses with untruncated weights (Cole and Hernán 2008). A difference between the truncated and untruncated estimates of an estimand was taken to indicate unstable weights.

## Negative control exposures

We used `[nce]` as a negative control exposure, which is an exposure that shares the confounding of `[intervention]` but is not expected to affect `[outcome]`. The trials of <!-- begin article -->`[nce]`<!-- end article --><!-- document always:the negative control exposure--> had their own population and eligibility criteria, and the same weights and analysis as the trials of `[intervention]`. They therefore tested whether the design and the confounders controlled this type of confounding, although not in the same persons. An association of <!-- begin article -->`[nce]`<!-- end article --><!-- document always:the negative control exposure--> with `[outcome]` may indicate residual confounding or other bias.

## Software

The analyses were done in R with the swereg package<!-- document always:, version `[swereg_version]`-->, which was used for the trial emulation, the weighting and the estimation. The models for loss of observation and deviation during follow-up were fitted with the mgcv package, and the outcome model with the survey package. The swereg package has been validated against simulated data with known true effects and against the TrialEmulation package (Su et al. 2024).

<!-- references -->

- Hernán MA, Alonso A, Logan R, Grodstein F, Michels KB, Willett WC, Manson JE, Robins JM. Observational studies analyzed like randomized experiments: an application to postmenopausal hormone therapy and coronary heart disease. *Epidemiology* 2008;19(6):766–779. DOI 10.1097/EDE.0b013e3181875e61.
- Hernán MA, Robins JM. Using big data to emulate a target trial when a randomized trial is not available. *Am J Epidemiol* 2016;183(8):758–764. DOI 10.1093/aje/kwv254.
- Danaei G, García Rodríguez LA, Cantero OF, Logan R, Hernán MA. Observational data for comparative effectiveness research: an emulation of randomised trials of statins and primary prevention of coronary heart disease. *Stat Methods Med Res* 2013;22(1):70–96. DOI 10.1177/0962280211403603.
- Cole SR, Hernán MA. Constructing inverse probability weights for marginal structural models. *Am J Epidemiol* 2008;168(6):656–664. DOI 10.1093/aje/kwn164.
- Altman DG. Confidence intervals for the number needed to treat. *BMJ* 1998;317(7168):1309–1312. DOI 10.1136/bmj.317.7168.1309.
- Caniglia EC, Zash R, Fennell C, et al. Emulating target trials to avoid immortal time bias: an application to antibiotic initiation and preterm delivery. *Epidemiology* 2023;34(3):430–438. DOI 10.1097/EDE.0000000000001601.
- Cashin AG, Hansford HJ, Hernán MA, et al. Transparent Reporting of Observational Studies Emulating a Target Trial: the TARGET Statement. *JAMA* 2025;334(12):1084–1093. DOI 10.1001/jama.2025.13350. Also *BMJ* 2025;390:e087179.
- Thompson WA Jr. On the treatment of grouped observations in life studies. *Biometrics* 1977;33(3):463–470.
- Su L, Rezvani R, Seaman SR, Starr C, Gravestock I. TrialEmulation: An R Package to Emulate Target Trials for Causal Analysis of Observational Time-to-event Data. arXiv:2402.12083, 2024.
- Gamble C, Krishan A, Stocken D, et al. Guidelines for the content of statistical analysis plans in clinical trials. *JAMA* 2017;318(23):2337–2343. DOI 10.1001/jama.2017.18556.
- Hiemstra B, Keus F, Wetterslev J, Gluud C, van der Horst ICC. DEBATE-statistical analysis plans for observational studies. *BMC Med Res Methodol* 2019;19:233. DOI 10.1186/s12874-019-0879-5.
