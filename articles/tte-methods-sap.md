# TTE methods and SAP: manuscript methods and the statistical analysis plan

This vignette gives two texts for a target trial emulation (TTE) study
that uses swereg.
[`vignette("tte-methodology")`](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.md)
specifies the estimators that both texts describe.

- **Manuscript methods**. Short past-tense text for the methods section
  of a journal article, in the order of Section 1 of
  [`vignette("tte-methodology")`](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.md).
- **Statistical analysis plan**. The values that each study states, and
  the checklist of what each study statistical analysis plan (SAP)
  states.

## Manuscript methods

Replace each placeholder in the text below with the value of the study.

| Placeholder | Value |
|----|----|
| `[intervention]` | the intervention treatment |
| `[comparator]` | the comparator strategy |
| `[outcome]` | the outcome |
| `[confounders]` | the confounders |
| `[width]` | the width of the enrollment period, in weeks |
| `[data_start]` | the start of the data that record use of `[intervention]` |
| `[washout]` | the new-user washout window |
| `[k]` | the number of comparators drawn per intervention person-trial, for example 2 |
| `[horizon]` | the analysis horizon |
| `[m]` | the threshold of the minimum-events rule, in expected events per arm per follow-up year, for example 5 |
| `[end]` | the administrative end of study |
| `[tolerance]` | the tolerance of each arm, in weeks |
| `[subgroups]` | the pre-specified subgroups |
| `[denominator]` | the denominator of the rates and the risk differences, for example 10,000. The text MUST use one denominator for both. Rescale the rate column of swereg to it |
| `[nce]` | the negative control exposure |

We emulated a sequence of target trials of `[intervention]` versus
`[comparator]` for `[outcome]` (Hernán et al. 2008; Hernán and Robins
2016; Cashin et al. 2025). The data came from the Swedish national
health registers.

### Eligibility, treatment strategies and assignment

Eligible individuals could start treatment at many calendar times. We
therefore emulated a sequence of trials rather than a single trial
(Hernán et al. 2008; Danaei et al. 2013; Caniglia et al. 2023). Each
trial had an enrollment period of `[width]` weeks, and a new enrollment
period opened every `[width]` weeks. The data were weekly, and we
assessed every eligibility criterion in every week of the enrollment
period. An enrollment period of `[width]` weeks rather than 1 week
reduced the number of trials and the computation. We numbered the trials
in calendar order, and this number is the trial index. A person could
enter several trials, and each entry is a person-trial. Look-back
windows counted calendar weeks, not data rows. Each enrollment could add
its own criteria to the global criteria, including a range of calendar
years for trial entry.

A new-user criterion excluded any week with use of `[intervention]` in
the `[washout]` before it. With a lifetime washout, each person started
treatment in at most one trial. The lifetime look-back for earlier use
of `[intervention]` was limited by the start of the data at
`[data_start]`. It was therefore shortest in the first trial and grew
with calendar time. With a finite washout, a person could start again in
a later trial after `[washout]` without treatment.

Assignment used the weeks of the enrollment period in which the
individual was eligible and held one of the two arm values. Individuals
entered the intervention arm if at least one of those weeks held
`[intervention]`. They entered the comparator arm if all of those weeks
held `[comparator]`. Individuals with no such week were ineligible for
that trial.

All intervention person-trials were enrolled. To bound computation, we
drew comparators by `[k]`:1 incidence density sampling within each
trial, with a seed stated in the specification. The draw took `[k]`
times the number of intervention person-trials of that trial, or every
remaining comparator where fewer remained. It was stratified by the
enrollment period and read no other variable. It formed no matched sets,
and no later step conditioned on one.

### Follow-up and outcomes

Time zero was a landmark: the first week after the enrollment period
closed. A person entered the trial only if they reached that week under
observation and had no enrollment outcome inside the enrollment period.
The enrollment period therefore contributed no follow-up and no immortal
time (Hernán and Robins 2016; Caniglia et al. 2023). An earlier outcome
excluded a person only where an eligibility criterion said so.

Follow-up ended at the earliest of `[outcome]`, loss of observation, the
administrative end of study at `[end]` and the horizon of `[horizon]`.
Loss of observation was the first week after time zero without
observation, whether a gap or the end of the record. No tolerance
applied to it, and an outcome in that week or later was not counted.
Every stop was exact to the week. The risk was cause-specific: death and
the end of observation censored follow-up, and we did not model them as
competing risks.

Per-protocol follow-up also ended at protocol deviation: a run of
consecutive weeks off the assigned strategy longer than `[tolerance]`
weeks. A missing treatment status counted as a week off the strategy.
Follow-up ended at the start of the first week beyond the tolerance. An
`[outcome]` event in that week or later was not counted (Danaei et
al. 2013). A deviation did not end intention-to-treat follow-up.

### Causal contrasts and identifying assumptions

We estimated two estimands (Danaei et al. 2013). Both conditioned on
reaching the time zero of each trial under observation, with no study
outcome inside the enrollment period. The observational analogue of the
intention-to-treat effect compared the arms as assigned, ignoring later
changes in treatment. The per-protocol effect compared sustained
`[intervention]` with sustained `[comparator]`.

We reported both estimands as marginal incidence rate ratios (IRRs),
with weighted event counts and rates per `[denominator]` person-years by
arm. We also reported the risk difference at the end of follow-up, per
`[denominator]` persons. Beside it, we reported the number needed to
treat for benefit (NNTB) or for harm (NNTH) (Altman 1998).

Identification relied on consistency, positivity, and no unmeasured
confounding of assignment given `[confounders]`. The per-protocol effect
also relied on the models for the censoring weights capturing the common
causes of deviation, loss and the outcome.

### Statistical analysis

We adjusted for `[confounders]` by stabilised inverse probability of
treatment weights (Hernán et al. 2008). The model for the treatment
weights was a logistic model of the assigned arm on `[confounders]`. It
was fitted once on all trials pooled, separately for each enrollment. It
read each confounder at the recruiting week, the first eligible week of
the enrollment period with an arm value. The weights standardised both
arms to the confounders of the enrolled person-trials: every
intervention person-trial and the comparator sample of each trial. Both
estimands are therefore marginal effects in that population, not in all
eligible persons and not in the treated only.

For the per-protocol effect, we added stabilised inverse probability of
censoring weights. The models for the censoring weights were fitted
separately by arm. The censoring weight was the product of three
factors, one for each way that per-protocol follow-up could be censored.
A discrete-time model for loss of observation was fitted on the
intervals without an outcome. A discrete-time model for protocol
deviation was fitted on the intervals without an outcome that were not
lost. Both models included the most recent values of `[confounders]`,
the time since time zero and the calendar period of follow-up (Danaei et
al. 2013). Each time term was a penalised spline where enough distinct
values allowed one, and simpler otherwise. Their numerator models
included the time since time zero only. The third of the models for the
censoring weights was the time-zero model. It was a logistic model of a
deviation at time zero on `[confounders]` at the recruiting week. It was
fitted on every person-trial, including those that the deviation left
with no follow-up. Its numerator was the proportion that deviated at
time zero.

We truncated the weights at the 1st and 99th percentiles: a weight
outside them was set to the nearer percentile (Cole and Hernán 2008). We
assessed the balance of `[confounders]` between the arms with
standardised mean differences, before weighting and under the truncated
treatment weights.

The outcome regression was a weighted quasi-Poisson marginal structural
model of the event indicator on the assigned arm, with log person-time
as the offset. It included terms for the trial index and for the time
since time zero at the start of each interval (Danaei et al. 2013; Su et
al. 2024). Each was a natural spline of 3 degrees of freedom with 4 or
more distinct values, and a factor with 2 or 3. The exponentiated
coefficient of the arm estimated the marginal IRR, pooled across trials.

Calendar time entered the models for the censoring weights for loss and
deviation through the calendar period. It entered the outcome regression
through the term for the trial index. Calendar time did not enter the
model for the treatment weights or the time-zero model.

With rare events, the IRR approximated the marginal hazard ratio
(Thompson 1977). Individuals contributed several observations within and
across trials. Confidence intervals therefore used survey-linearised
(sandwich) standard errors clustered on the person (Hernán et al. 2008;
Danaei et al. 2013).

For the absolute scale, we estimated the survival of each arm with a
weighted product-limit estimator on the weekly grid of stop times. It
used the same weights as the IRR. The risk difference was the difference
between the arms in one minus survival. Its confidence interval, at the
pre-specified level, was the percentile interval of 500 bootstrap
replicates. Each replicate resampled persons, not person-trials, and one
resample served both arms. The weights were held fixed in the bootstrap.

No interval was reported at a time by which either arm had no weighted
event. The number needed to treat was the negative reciprocal of the
risk difference, so a positive value meant benefit. We reported its
interval only when the interval of the risk difference excluded zero.

We prespecified a reporting rule of at least `[m]` expected events per
arm in each year of follow-up. The expected events of an arm in a
52-week year were computed under the null: its weighted person-time
multiplied by the pooled weighted event rate of both arms. When any year
up to `[horizon]` failed, we reported no IRR, risk difference or number
needed to treat. At a horizon that was not a whole number of years, the
estimate followed the decision of the rule at the next whole year. Which
years passed depended on the observed events, through the pooled rate.
The rule was a reporting rule, not a guarantee of precision.

A missing confounder value at the recruiting week was singly imputed by
a hot-deck draw. A missing value during follow-up was carried forward
within the person-trial. We assessed effect modification by
`[subgroups]` with Wald tests of the interaction between treatment and
subgroup. We also estimated the IRR within each subgroup level.

### Sensitivity analyses

We repeated the per-protocol and the intention-to-treat analyses with
untruncated weights, as a pre-specified sensitivity analysis (Cole and
Hernán 2008). We read a divergence between the truncated and the
untruncated estimates of an estimand as a sign of unstable weights.

### Negative control exposures

We used `[nce]` as a negative control exposure. A negative control
exposure shares the confounding of `[intervention]` but is not expected
to affect `[outcome]`. The trials of `[nce]` had their own population,
with the same eligibility criteria, weights and analysis as the trials
of `[intervention]`. They therefore tested whether the design and the
confounders controlled this kind of confounding, not the confounding of
the same persons. An association of `[nce]` with `[outcome]` may
indicate residual confounding or other bias.

### Software

Analyses used R with the swereg package, which provided the sequential
enrollment, weighting and estimation described above. The models for the
censoring weights for loss and deviation were fitted with mgcv, and the
outcome regression with
[`survey::svyglm()`](https://rdrr.io/pkg/survey/man/svyglm.html). The
implementation was validated against simulated data with known true
effects, and against the TrialEmulation package (Su et al. 2024). The
validation suite of the package ran in continuous integration.

## Statistical analysis plan

### Values your protocol must state

Each study states the values below in its protocol. Each item names the
value that swereg uses when the specification is silent, or says that
there is none.

- The width of each trial’s enrollment period. Default: 4 weeks. The
  same width sets each follow-up interval
  ([1.4](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#follow-up)).
- The new-user washout window. Default: no washout. swereg then warns
  that no washout covers the intervention
  ([1.1](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#eligibility-criteria)).
- The sampling ratio for comparators. No default: the specification
  states it, for example 2:1, or swereg stops
  ([1.3](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#assignment-procedures)).
- The analysis horizon and the administrative end of study. No default
  horizon: the specification lists each one. The administrative end
  defaults to the last week in the first batch of the data
  ([1.4](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#follow-up)).
- The tolerance for each arm. Default: 0 weeks in each arm, so the first
  discordant week is a deviation
  ([1.4](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#follow-up)).
- The confounders in the treatment weight model and in the censoring
  weight model. No default. One list of confounders serves both models
  ([1.8.1](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#treatment-weights),
  [1.8.2](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#censoring-weights)).
- The truncation percentiles. Default: the 1st and 99th percentiles,
  which the pipeline holds fixed
  ([1.8.3](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#truncation)).
- Subgroups, and how heterogeneity is tested. Default: no subgroups.
  Each subgroup gets rate ratios within its levels and a Wald test of
  its interaction with treatment
  ([1.8.8](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#heterogeneity-and-subgroups)).
- Missing data, and how it is handled. Default: the rules of
  [1.8.7](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#missing-data).
  They include a single hot-deck imputation of a missing confounder
  value at entry.
- The threshold of the minimum-events rule: the minimum expected events
  per arm in each year of follow-up, computed under the null. No
  default: the specification states it, for example 5, or swereg stops
  ([1.8.6](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#inference)).

### What each study SAP states

Each study SAP states the items below. The numbers in parentheses are
the items of the SAP guideline for clinical trials (Gamble et al. 2017).
Hiemstra et al. (2019) argue that an observational study also needs an
SAP, written before the analysis. Each section link goes to Section 1 of
[`vignette("tte-methodology")`](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.md).

- The title (1a).
- The registration, or “The study was not preregistered.” (1b).
- The version and the date of the SAP (2).
- The protocol, which is the target trial table (3).
- The contributors and their roles (5).
- The background and the objectives (7, 8).
- The design: the eligibility criteria and the treatment strategies
  (sections
  [1.1](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#eligibility-criteria)
  and
  [1.2](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#treatment-strategies)).
- The assignment (section
  [1.3](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#assignment-procedures)).
- The follow-up (section
  [1.4](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#follow-up)).
- The outcomes (section
  [1.5](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#outcomes)).
- The weights (sections
  [1.8.1](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#treatment-weights),
  [1.8.2](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#censoring-weights)
  and
  [1.8.3](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#truncation)).
- The models: the outcome model and its time terms (sections
  [1.8.4](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#outcome-model)
  and
  [1.8.9](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#time-terms)).
- The missing data (section
  [1.8.7](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#missing-data)).
- The sensitivity analyses (section
  [1.9](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#sensitivity-analyses)).
- The negative control exposures (section
  [1.11](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#negative-control-exposures)).
- The software (section
  [1.12](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#software)).
- The estimation framework, the confidence level, the significance
  threshold and the multiplicity adjustment (12, 16–18).
- The flow diagram (23).
- The subgroups (27f).

Seven items of the guideline need no entry of their own. Randomization
(10) is the assignment of section
[1.3](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#assignment-procedures).
Adherence (19) defines the per-protocol estimand (section
[1.6](https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html#causal-contrasts)).
Interim analyses (13), screening (21), separate harms (30) and
signatures (6) do not apply. A study with one SAP version has no
revision history (4).

### References

- Hernán MA, Alonso A, Logan R, Grodstein F, Michels KB, Willett WC,
  Manson JE, Robins JM. Observational studies analyzed like randomized
  experiments: an application to postmenopausal hormone therapy and
  coronary heart disease. *Epidemiology* 2008;19(6):766–779. DOI
  10.1097/EDE.0b013e3181875e61.
- Hernán MA, Robins JM. Using big data to emulate a target trial when a
  randomized trial is not available. *Am J Epidemiol*
  2016;183(8):758–764. DOI 10.1093/aje/kwv254.
- Danaei G, García Rodríguez LA, Cantero OF, Logan R, Hernán MA.
  Observational data for comparative effectiveness research: an
  emulation of randomised trials of statins and primary prevention of
  coronary heart disease. *Stat Methods Med Res* 2013;22(1):70–96. DOI
  10.1177/0962280211403603.
- Cole SR, Hernán MA. Constructing inverse probability weights for
  marginal structural models. *Am J Epidemiol* 2008;168(6):656–664. DOI
  10.1093/aje/kwn164.
- Altman DG. Confidence intervals for the number needed to treat. *BMJ*
  1998;317(7168):1309–1312. DOI 10.1136/bmj.317.7168.1309.
- Caniglia EC, Zash R, Fennell C, et al. Emulating target trials to
  avoid immortal time bias: an application to antibiotic initiation and
  preterm delivery. *Epidemiology* 2023;34(3):430–438. DOI
  10.1097/EDE.0000000000001601.
- Cashin AG, Hansford HJ, Hernán MA, et al. Transparent Reporting of
  Observational Studies Emulating a Target Trial: the TARGET Statement.
  *JAMA* 2025;334(12):1084–1093. DOI 10.1001/jama.2025.13350. Also *BMJ*
  2025;390:e087179.
- Thompson WA Jr. On the treatment of grouped observations in life
  studies. *Biometrics* 1977;33(3):463–470.
- Su L, Rezvani R, Seaman SR, Starr C, Gravestock I. TrialEmulation: An
  R Package to Emulate Target Trials for Causal Analysis of
  Observational Time-to-event Data. arXiv:2402.12083, 2024.
- Gamble C, Krishan A, Stocken D, et al. Guidelines for the content of
  statistical analysis plans in clinical trials. *JAMA*
  2017;318(23):2337–2343. DOI 10.1001/jama.2017.18556.
- Hiemstra B, Keus F, Wetterslev J, Gluud C, van der Horst ICC.
  DEBATE-statistical analysis plans for observational studies. *BMC Med
  Res Methodol* 2019;19:233. DOI 10.1186/s12874-019-0879-5.
