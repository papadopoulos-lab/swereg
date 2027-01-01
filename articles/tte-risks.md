# Risks, RD and RR

How do the two strategies change the risk of an outcome by week $`t`$?
swereg reports the risk difference (RD) and risk ratio (RR) for each
[estimand](https://papadopoulos-lab.github.io/swereg/articles/tte-choice.md)
at the end of follow-up.

## Causal contrasts

These are the contrasts of the sequential design.
[Clone-censor-weight](https://papadopoulos-lab.github.io/swereg/articles/tte-clone-censor-weight.html#how-to-read-the-results)
compares minimum durations of treatment, with the same estimator of the
risk.

The intention-to-treat (ITT) analogue compares assignment to
intervention versus comparator, regardless of subsequent changes in
treatment. The per-protocol (PP) estimand compares sustained strategies
under the specified [tolerance for
deviation](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#tolerance-by-arm).
Both are marginal. The
[weights](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.md)
standardise over the distribution of baseline confounders among enrolled
person-trials.

Both condition on survival under observation to time zero without an
enrollment outcome during the enrollment period ([Dafni
2011](https://doi.org/10.1161/CIRCOUTCOMES.110.957951)). An [earlier
outcome](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#outcomes-before-entry)
matters only if an eligibility criterion excludes it. These contrasts
correspond to TARGET items 6f and 7f.

Let $`F_a(t)`$ denote the weighted proportion with the outcome by
follow-up week $`t`$ in arm $`a`$, where 1 denotes intervention and 0
comparator.

``` math
\mathrm{RD}(t)=F_1(t)-F_0(t),\qquad
\mathrm{RR}(t)=F_1(t)/F_0(t).
```

A protective intervention gives a negative RD. swereg stores risks and
differences as proportions. Multiply the RD by 10,000 for the scale of
the forest plot. Keep the RR on its original scale.

A person who dies without the outcome never has it, and stays in the
denominator. The risk difference is therefore a total effect, and it
includes an effect of the intervention through death. An intervention
that increases mortality can lower the outcome risk through that
mechanism alone. swereg estimates the RD for death without the outcome
alongside the outcome RD. It estimates neither a direct effect nor the
proportion mediated by death.

## Identifying assumptions

TARGET items 6g, 7g.i and 7g.ii concern these assumptions.

1.  Consistency.
2.  No unmeasured confounding of assignment, given the protocol
    confounders at the recruiting week.
3.  Positivity of assignment within confounder strata.
4.  Intention-to-treat assumes loss independent of the outcome.

For example, in simulation scenario s3 a cause of the outcome also
predicts loss. See the [exact
limits](https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#risk-differences-against-exact-truths)
for the resulting ITT bias without loss weights.

PP shares the first three assumptions. For selection through deviation
and loss it requires the following conditions.

5.  The [censoring
    models](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#censoring-weights)
    account for all common causes of deviation or loss and the outcome,
    including time-varying causes.
6.  Continued adherence has positive probability within the relevant
    histories.

The protocol specifies the confounders for both assignment and
censoring. The latter models use the available weekly values through the
week before each decision. A diagnosis that causes deviation in the same
week can still bias the estimate.

An unmeasured cause of the outcome that affects adherence or loss
violates assumption 5. Weight diagnostics cannot rule out this
selection. Consider negative-control outcomes or sensitivity analyses
for unmeasured selection.

When treatment affects a cause of later adherence, the choice of
censoring confounders matters. Updating them reduced absolute PP bias
compared with baseline values at 10 and 20 intervals in the [repeated
simulation](https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#truncation-bias-and-spread).
Bias remained at both horizons. In [one data
set](https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#stress-matrix),
baseline values gave smaller absolute error at five weeks and updated
values at ten and twenty weeks. The parametric g-formula and
g-estimation of structural nested models also address feedback. Where
feedback is central, prefer one of these g-methods. swereg implements
neither.

## Weighted risks

The specification names enrollments, outcomes, horizons and subgroups
(TARGET items 6h and 7h.i). `$risk_difference()` and `$survival_curve()`
use the weighted Aalen-Johansen estimator at distinct row stops on the
weekly grid. Write $`i`$ for person, $`m`$ for trial and $`j`$ for row.
The [analysis
weight](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#truncation)
$`W_{i,m,j}`$ carries the entire adjustment. No covariates enter the
risk calculation.

At stop $`t`$ in arm $`a`$, $`Y`$ marks an outcome and $`D`$ a death
without it. The numerator of each hazard counts weighted events in rows
that stop at $`t`$. Its denominator sums the weights of all rows in that
arm with $`t_{\mathrm{start}}<t\leq t_{\mathrm{stop}}`$. See [stops and
ties](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#stops-and-ties).

``` math
\hat h^{Y}_{a}(t) = \frac{\sum W_{i,m,j} \, Y_{i,m,j}}{\sum W_{i,m,j}},
\qquad
\hat h^{D}_{a}(t) = \frac{\sum W_{i,m,j} \, D_{i,m,j}}{\sum W_{i,m,j}}.
```

Start with $`\hat F_a(0)=0`$ and $`\hat S_a(0)=1`$. For previous stop
$`t^-`$ the recursion is

``` math
\hat F_{a}(t) = \hat F_{a}(t^{-}) + \hat S_{a}(t^{-}) \, \hat h^{Y}_{a}(t),
\qquad
\hat S_{a}(t) = \hat S_{a}(t^{-}) \{1 - \hat h^{Y}_{a}(t) - \hat h^{D}_{a}(t)\}.
```

Here $`\hat S_a(t)`$ is the proportion alive without the outcome.
Replacing $`\hat h^Y_a`$ in the first equation by $`\hat h^D_a`$ gives
the risk of death without the outcome, $`\hat F^D_a(t)`$. Both
cumulative incidences and $`\hat S_a(t)`$ sum to one. If nobody remains
at risk in an arm, its risks stay unchanged.

swereg sets a difference to zero when the two risks differ by less than
$`10^{-12}`$. It gives no RR if either arm has no positive-weight event
through week $`t`$ or either risk is zero. An effect can change over
follow-up as susceptible people leave the risk set or treatment effects
accumulate. Report the RD curve when this change matters. See [withheld
estimates](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#withheld-estimates)
for the distinction between stored and plotted curves.

## Inference

The RD interval is a percentile interval from a person-level (cluster)
bootstrap with 500 replicates and seed 1. Each analysis runs four
bootstraps with the same replicate count and seed. Each replicate draws
$`N`$ persons with replacement. Each person brings all their
person-trials. One resample serves both arms. Here $`N`$ counts distinct
persons. The four combinations pair ITT and PP with [truncated and
untruncated
weights](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#sensitivity-analyses).
The confidence level is `study.implementation.conf_level`, by default
0.95.

A comparator in an early trial can later receive the intervention.
Separate resamples by arm would ignore the covariance. Resampling
persons accounts for repeated trials and intervals ([Hernan et
al. 2008](https://doi.org/10.1097/EDE.0b013e3181875e61), [Danaei et
al. 2013](https://doi.org/10.1177/0962280211403603), [Su et
al. 2024](https://arxiv.org/abs/2402.12083)).

The bootstrap keeps the estimated weights fixed. It refits neither
treatment nor censoring models. The intervals omit uncertainty from
weight estimation, single imputation and carry-forward. An alternative
would resample persons and rerun the entire pipeline, including all
model fits.

The same replicates give percentile intervals for the outcome RD, RR and
death RD. Missing replicate values leave the percentiles. If a resample
alone empties an arm’s risk set at a stop, the replicate risk is missing
from that stop.

- **RD.** If either arm has no positive-weight outcome through the stop,
  swereg keeps the point estimate but computes no interval. Every
  available replicate gives that arm risk zero. The percentiles would
  describe only the other arm’s variability. The same rule applies
  separately to deaths without the outcome.
- **RR.** Positive intervention risk divided by zero gives infinity,
  which stays in the percentiles. Two zero risks or a missing arm risk
  give no ratio. No interval is available if a bound is infinite or more
  than 5% of replicates lack a ratio.

See [coverage
calibration](https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#coverage-calibration)
for the simulations with independent and informative loss. In one
scenario with truncated weights, the interval of the death RD covered
the truth in fewer than 92% of data sets. See [Risk
ratio](https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#risk-ratio)
for the number and its condition.

### Number needed to treat

The signed number needed to treat is $`-1/\mathrm{RD}(t)`$ on the
proportion scale. A zero RD gives no reciprocal. The point estimate
alone determines direction. A positive reciprocal denotes benefit
(NNTB). A negative reciprocal denotes harm and appears as its magnitude
(NNTH).

The signed interval is
$`(-1/\mathrm{RD}_{\mathrm{lo}},-1/\mathrm{RD}_{\mathrm{hi}})`$ when the
RD interval strictly excludes zero. If the interval touches or crosses
zero, the reciprocal is undefined at zero. Altman (1998) describes an
interval from NNTH through infinity to NNTB. swereg gives no interval in
that case. The Results and Sensitivity sheets leave the cell blank
without an interval.

## Heterogeneity and subgroups

The protocol names a categorical baseline confounder for each subgroup
analysis. At the end of follow-up, the pipeline estimates risks, RD and
RR for each level under both estimands. It applies the weighted risk
estimator to person-trials in that level. The level is the one at the
recruiting week. swereg reports the number of person-trials with a
missing level. Person-trials without a level leave only that subgroup
analysis. A single observed level gives no estimates by level or test.

The test of effect modification on the absolute scale asks whether the
risk difference is the same in every level. It is one Wald test of the
$`{K}-1`$ differences between the risk difference of each level and that
of the first level. Each difference subtracts the first level’s RD from
another level’s RD. For vector $`\mathbf d`$ of differences and
bootstrap covariance $`\mathbf V`$, the statistic is
$`\mathbf d^\top\mathbf V^{-1}\mathbf d`$. Its reference distribution is
chi-squared with $`K-1`$ degrees of freedom, including for two levels.

This test is on the additive scale. Knol and VanderWeele (2012)
emphasise its importance in biology and public health. They recommend
effects within strata and effect modification on both additive and
multiplicative scales. The ratio of the risk ratios of two levels
measures effect modification on the multiplicative scale. It is
secondary. It has a percentile interval if one can be computed, and no
test. Each ratio divides the level’s RR by the first level’s RR.

All levels share one bootstrap draw of persons. A person can change
level between trials, so level estimates can be correlated. Contrasts
use the same replicates as the level estimates. The covariance uses
replicates with all differences available.

Do not judge effect modification by comparing the intervals of the
levels. Overlapping intervals do not imply equal effects.

swereg withholds the joint test and gives a reason in the following
cases.

- A level lacks an arm or an arm lacks a positive-weight event.
- The minimum-events rule withholds the comparison or a level. See the
  [subgroup
  rule](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#subgroup-levels).
- Any difference is missing in more than 5% of replicates.
- The covariance lacks full rank.

Weights estimated across person-trials can leave imbalance within a
level. At time zero, swereg reports the largest absolute weighted
standardised mean difference between arms in each level. It names the
corresponding confounder at recruitment or the enrollment period.

## Limitations

TARGET item 16 and RECORD item 19.1 (Benchimol et al. 2015) cover
limitations.

- **Entry.** Each trial opens once per [enrollment
  period](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#enrollment-periods).
  Someone who becomes eligible within that period waits until the next
  time zero. The sequential design has no grace period and no cloning.
  swereg has no [as-treated
  analysis](https://papadopoulos-lab.github.io/swereg/articles/tte-choice.html#as-treated-analysis).
  Sampling comparators discards information and can cost precision.
- **Selection to time zero.** The
  [landmark](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#what-the-landmark-changes)
  requires people to be alive and observed at time zero, without an
  outcome during enrollment. An outcome in the week of time zero counts.
  If treatment changes who reaches it, the arms hold different kinds of
  people. Compare the person-trials that each arm loses at these steps
  on the Attrition by arm sheet. A shorter `period_width` leaves less
  time for such selection.
- **Early stops.** Someone can stop treatment between initiation and
  time zero because of a new symptom. The [model for deviation at time
  zero](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#deviation-at-time-zero)
  uses only the confounder values of the last week before time zero. A
  `period_width` above one week can therefore leave some bias. A
  sensitivity analysis with a shorter `period_width` shows how much the
  estimate depends on it.
- **Late follow-up.** The administrative end stops recent entrants
  early, so later risks rest on people who entered in earlier periods.
  The risk describes all enrolled people only if later risks are alike
  across entry periods. Choose a shorter horizon, or end
  `inclusion_criteria.isoyears` early enough for all entrants to reach
  the horizon.
- **History.** Censoring models contain no lagged treatment term and do
  not capture adherence history. Weekly data cannot resolve [within-week
  order](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#confounder-changes).
- **Row start.** A late outcome takes the weight at row start. Its
  numerator and denominator exclude later deviations within that row. If
  a diagnosis prompts women to stop treatment, diagnosed women who stay
  can count too little at the row end.
- **Row width.** The offset uses time through the stop, which depends on
  deviation. Frequent deviations can inflate the fitted hazard. In a
  simulation the fitted weekly hazard was 0.43 to 0.46 for a true hazard
  of 0.36. It was 0.051 to 0.052 for a true hazard of 0.051. Diagnosed
  women who stay can then count too much in later rows.

The last two errors partly cancel. Correcting one alone leaves bias.
Both errors are small when few women stop each week. One row per week
avoids most of both.

Loss and deviation models give one hazard to the weeks of a row. If
everyone’s data end in the same week and that end counts as loss, the
entire last calendar period gets a high hazard. This inflates weights
inside that period. The [administrative
end](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#administrative-end)
prevents this because it does not count as loss.

The weight models enter confounders as main effects. Encode strong
nonlinearities or interactions as derived variables in the protocol. The
[time
terms](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#time-terms)
are smooth only with enough distinct values. Each study adds its own
limitations, such as register misclassification and unmeasured
confounding.

## Negative control exposures

A negative control exposure is an enrollment of its own. It has its own
eligibility criteria, and the same weights and analysis as the
enrollment of the intervention. Its estimate matters regardless of
precision, so the usual specification sets
`minimum_events_rule_exempt: true`. See [the
exemption](https://papadopoulos-lab.github.io/swereg/articles/tte-spec-schema.html#the-minimum-events-exemption).

### References

- Altman DG (1998). [Confidence intervals for the number needed to
  treat](https://doi.org/10.1136/bmj.317.7168.1309).
- Knol MJ, VanderWeele TJ (2012). [Recommendations for presenting
  analyses of effect modification and
  interaction](https://doi.org/10.1093/ije/dyr218).
- Benchimol EI et al. (2015). [The RECORD
  Statement](https://doi.org/10.1371/journal.pmed.1001885).
- Cashin AG et al. (2025). [The TARGET
  Statement](https://doi.org/10.1001/jama.2025.13350).
