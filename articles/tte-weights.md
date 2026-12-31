# Weights

How does swereg weight each person-trial? Both analyses adjust for
baseline confounding. The per-protocol (PP) analysis also adjusts for
selection through loss and deviation. See [Which method to
use](https://papadopoulos-lab.github.io/swereg/articles/tte-choice.md)
for the intention-to-treat (ITT) analogue and PP.

## Treatment weights

Person $`i`$ enters trial $`m`$ in arm $`A_{i,m,0}`$, where 1 denotes
intervention and 0 comparator. Write $`L_{i,m}^{\mathrm R}`$ for the
confounders at the [recruiting
week](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#assignment-procedures).
The formulas omit $`i`$ where clear.

The baseline row of each person-trial is its first follow-up row, at
follow-up week 0. A logistic regression of assigned arm uses these rows.
It includes confounders at the recruiting week as main effects and a
term for trial.

``` math
\mathrm{logit}\,\mathrm{Pr}(A_{m,0} = 1 \mid L_{m}^{\mathrm{R}}, m)
  = \gamma_{0} + \gamma^\top L_{m}^{\mathrm{R}} + f^{A}(m).
```

`$s2_ipw()` fits one model across all trials of the enrollment. A value
measured at time zero could already reflect treatment. The trial term
$`f^A`$ accounts for variation in arm proportions. The [comparator
draw](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#comparator-draw)
targets the same ratio in every trial. A shortage of comparators
increases the intervention share.

The stabilised treatment weight `ipw` uses the marginal intervention
proportion $`\bar p`$ among person-trials. It stays constant within a
person-trial.

``` math
SW^{A} =
  A_{m,0}\,\frac{\bar{p}}{\widehat{ps}} +
  (1 - A_{m,0})\,\frac{1-\bar{p}}{1-\widehat{ps}},
\qquad \bar{p} = \widehat{\mathrm{Pr}}(A_{m,0}=1),
\qquad \widehat{ps} = \widehat{\mathrm{Pr}}(A_{m,0}=1 \mid L_{m}^{\mathrm{R}}, m).
```

## Censoring weights

This section is about the sequential design.
[Clone-censor-weight](https://papadopoulos-lab.github.io/swereg/articles/tte-clone-censor-weight.html#why-weights-are-needed)
has weekly models of its own.

Index [follow-up
rows](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#confounder-changes)
by $`j=0,1,\ldots`$ within each person-trial. Each row covers one
interval or a part with constant confounders $`L_{m,j}`$. The indicators
$`C^L_{m,j}`$ and $`C^D_{m,j}`$ mark rows stopped by loss and deviation
respectively. Neither marks an outcome or competing death. A deviation
at time zero, $`D_{m,0}=1`$, leaves no follow-up row.

Set `estimate_ipcw_pp_separately_by_treatment = FALSE` to pool the arms.
By default swereg fits a separate model for each cause in each arm. The
index $`a`$ denotes the arm or pooled group. If no person-trial in a
group is censored for a given cause, its factor is one and no model is
fitted. Each fit uses the risk set for its cause.

1.  Loss is observed at the end of a row, after the outcome or the death
    of that row. The loss model fits on the rows without an outcome and
    without a competing death.
2.  A deviation is observed at the start of the next row, and a person
    who is lost cannot be seen to deviate. The deviation model fits on
    the rows of the loss model that were not lost.
3.  The time-zero model fits on every person-trial under follow-up at
    time zero, including those that deviate there and keep no row.

### Loss and deviation during follow-up

The loss and deviation models during follow-up use a complementary
log-log link in discrete time with log row length as an offset. By
default they are generalised additive models. Setting
`estimate_ipcw_pp_with_gam = FALSE` selects generalised linear models.
For cause $`r`$ (loss L or deviation D), the denominator model uses the
following equation.

``` math
\mathrm{cloglog}\,\mathrm{Pr}(C^{r}_{m,j} = 1 \mid \text{at risk of } r,\ u_{m,j}, c_{m,j}, L_{m,j}, \Delta_{m,j})
  = \alpha^r_{a,0} + s^{r}_{a}(u_{m,j}) + g^{r}_{a}(c_{m,j}) + \alpha^{r\top}_{a} L_{m,j}
  + \log \Delta_{m,j}.
```

Here $`u_{m,j}`$ counts weeks from time zero to the row start,
$`c_{m,j}`$ is the calendar period and $`\Delta_{m,j}`$ is row width in
weeks. For linear predictor $`\eta^r_{m,j}`$ without the offset, the
probability of remaining uncensored is

``` math
q^r_{m,j} = \exp\{-\exp(\eta^r_{m,j})\Delta_{m,j}\}.
```

For a fixed predictor, $`q(4)=q(1)^4`$. Exact stops and confounder
changes shorten rows. Under the same predictor, the product of row
probabilities equals the probability over the unsplit interval. A logit
link lacks this property.

The numerator $`\bar q_a^r(j)`$ comes from a second fit on the same risk
set. It keeps the follow-up term $`s_a^r`$ and the same log duration
offset. It omits the calendar term $`g_a^r`$ and confounders.

### Deviation at time zero

Let $`L_m^{\mathrm Z}`$ denote confounders in the last week before time
zero. Deviation can change over calendar time, so this logistic model
includes trial $`m`$ under either choice of follow-up model.

``` math
\mathrm{logit}\,\mathrm{Pr}(D_{m,0} = 1 \mid L_{m}^{\mathrm{Z}}, m)
  = \delta_{a} + \beta_{a}^\top L_{m}^{\mathrm{Z}} + f^{D}_{a}(m).
```

Write $`p_{m,0}`$ for the fitted probability and $`\bar p_a`$ for the
observed proportion deviating at time zero in group $`a`$. The numerator
needs no fit. For a usable fitted probability above $`1-10^{-8}`$,
swereg warns and names the group and trials.

### The product through row start

The stabilised censoring weight `ipcw_pp` for row $`k`$ is

``` math
SW^{C}_{m,k}
 = \frac{1 - \bar{p}_{a}}{1 - p_{m,0}}
   \prod_{j=0}^{k-1} \frac{\bar{q}^{\mathrm{L}}_{a}(j)}{q^{\mathrm{L}}_{m,j}}
   \prod_{j=0}^{k-1} \frac{\bar{q}^{\mathrm{D}}_{a}(j)}{q^{\mathrm{D}}_{m,j}}.
```

The deviation model conditions on absence of loss. Thus
$`q^L_{m,j} q^D_{m,j}`$ gives the joint uncensoring probability over row
$`j`$ in the risk set. The denominator gives the joint probability of
remaining uncensored through the start of row $`k`$. swereg stores the
product and the time-zero, loss and deviation factors.

The censored row stays in the risk set. Its own probability never enters
its weight. Each product stops at $`k-1`$, so the first row receives
only the time-zero factor. An inclusive product would apply if the
analysis deleted the censoring row.

A row outside a cause’s risk set contributes 1 for that cause. swereg
records the reason for each skipped fit. If the whole group deviates at
time zero, no row needs a weight. swereg skips all three fits and
continues. A nonempty follow-up risk set without an uncensored row stops
the run. A failed model fit also stops it. swereg substitutes no
marginal censoring rate.

## Time terms

Each row carries three time axes.

| Axis                                  | Symbol      | Column                 |
|:--------------------------------------|:------------|:-----------------------|
| Calendar period of the row            | $`c_{m,j}`$ | `period_id`            |
| Trial, constant within a person-trial | $`m`$       | `enrollment_period_id` |
| Weeks from time zero to row start     | $`u_{m,j}`$ | `tstart`               |

The calendar periods have the [enrollment
width](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#enrollment-periods)
$`w`$. Each follow-up interval occupies one calendar period. Successive
intervals of a trial span successive periods.

``` math
c_{m,j} = m + \lfloor u_{m,j} / w \rfloor + 1 .
```

The interval number $`\lfloor u_{m,j}/w\rfloor+1`$ is common to its
rows. Figure A shows one row per interval.

![Figure A. Each line is one person-trial from its time zero, and the
black lines are one person in three successive trials. The dashed lines
are one calendar period, one trial and one time since time
zero.](tte-weights_files/figure-html/time-term-lexis-1.png)

Figure A. Each line is one person-trial from its time zero, and the
black lines are one person in three successive trials. The dashed lines
are one calendar period, one trial and one time since time zero.

### Which axes enter each model

All fitted weight models use the binomial family. The treatment and
time-zero models use a logit link without an offset.

The loss and deviation denominators use calendar period and time since
time zero. Early discontinuation depends on time on protocol. A change
in prescribing practice can affect every open trial in one calendar
period.

The loss and deviation numerators use one axis, the time since time
zero, with the same log interval length offset. The treatment-weight
model and the time-zero model use only the trial axis.

At time zero $`c_{m,0}=m+1`$. At interval boundaries, calendar period
depends linearly on trial and elapsed time, as in the age-period-cohort
identity. A third linear term adds nothing. Only curvature can improve
the fit there, and the data can identify it weakly. A row starting
inside an interval retains its period but starts later. The floor
identity still holds, but a third linear term can now add information.
Such rows are few if confounders rarely change.

For example, take ten trials and eight whole intervals per trial. An
intercept and natural cubic splines with three degrees of freedom each
for trial and elapsed time give rank seven. Adding linear calendar
period leaves the rank at seven. Adding a natural cubic spline with
three degrees of freedom for calendar period raises it to nine.

![Figure B. The panels use the axes of Figure A. Coloured lines are the
axes that the model holds, and grey lines mark omitted
axes.](tte-weights_files/figure-html/time-term-models-1.png)

Figure B. The panels use the axes of Figure A. Coloured lines are the
axes that the model holds, and grey lines mark omitted axes.

A [baseline-conditional
numerator](https://papadopoulos-lab.github.io/swereg/articles/tte-comparison.html#weighting-methods)
would require corresponding outcome adjustment. The weighted risks
include no confounders or trial term. A calendar spline or factor can
also lie outside the span of trial and elapsed time, as the rank example
illustrates. swereg uses marginal stabilisation, conditional on arm by
default and on follow-up time for the two row models. Omitting baseline
predictors of censoring can increase weight variability.

### Row start and stop

A last row can end early at an event or censoring. A flexible time term
evaluated at `tstop` could distinguish those rows and fit the events
separately. At `tstart`, interval $`k`$ begins at $`(k-1)w`$ weeks
regardless of its eventual length. A new row within an interval starts
at the confounder change. The shorter width still enters the offset.
Figure C compares both readings.

![Figure C. Bars are the rows of two person-trials, and the red row ends
at an event in week 10. Dots place each row at its interval start, and
crosses place it at its interval
stop.](tte-weights_files/figure-html/time-term-intervals-1.png)

Figure C. Bars are the rows of two person-trials, and the red row ends
at an event in week 10. Dots place each row at its interval start, and
crosses place it at its interval stop.

### Form of the time terms

The form of each time term depends on the number of distinct values in
the data to which the model is fitted:

| Number of distinct values | Models for loss to follow-up and deviation during follow-up | Treatment model and model for deviation at time zero |
|----|----|----|
| 10 or more | Penalised spline for an additive model, natural cubic spline with 3 degrees of freedom for a generalised linear model | Natural cubic spline with 3 degrees of freedom, or a linear term if the spline cannot be fitted |
| 4 to 9 | Natural cubic spline with 3 degrees of freedom | Natural cubic spline with 3 degrees of freedom, or a factor if the spline cannot be fitted |
| 2 or 3 | Factor | Factor |
| 1 | No term | No term |

Each cause counts distinct row starts and calendar periods separately in
its own risk set and fitting group. Rows of zero width contribute no
person-time and do not enter either count. The penalised spline uses the
mgcv default of ten basis functions. The natural spline needs four
values for its three parameters and the intercept. A factor needs at
least two.

The baseline models count distinct trials among the person-trials they
fit, excluding those with missing confounders.

The two baseline models have one more rule. The two interior knots of
the natural spline are the tertiles of the trial over the fitted
person-trials. The spline cannot be fitted when both knots are at the
first trial, or both at the last. This happens when about two thirds of
the person-trials or more are in that trial. The trial term is then a
factor for 4 to 9 trials, and a linear term for 10 or more.

## Truncation

The primary analysis truncates the following analysis weight.

``` math
W_{i,m,j} = SW^{A}_{i,m} \times SW^{C}_{i,m,j} \;\; \text{(per-protocol)},
\qquad
W_{i,m,j} = SW^{A}_{i,m} \;\; \text{(intention-to-treat)}.
```

Weights below the 1st percentile take the value of the 1st percentile.
Weights above the 99th percentile take the value of the 99th percentile.
Truncation removes no row. The percentiles use all panel rows, pooled
over arms and trials. ITT truncates the treatment weight once per
enrollment before outcome preparation. PP truncates the product for each
comparison, outcome and follow-up, so extreme components can offset each
other.

Each person-trial contributes once per row, so a split can change the
percentiles. `$s3_truncate_weights()` uses the default limits for
`ipw_trunc`. The PP analysis writes `analysis_weight_pp_trunc` with 0.01
and 0.99 fixed in the code.

Truncation can increase bias when large weights represent people like
those lost to follow-up. With limited overlap, tighter limits moved the
ITT estimate toward zero in the [stress
example](https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#stress-matrix).
At 10 and 20 intervals, truncated PP bias increased as loss depended
more strongly on a measured cause of the outcome. The trend did not hold
at five intervals. In scenario s3 at 20 intervals, truncation increased
PP bias but reduced root mean squared error. See [bias and
spread](https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#truncation-bias-and-spread)
for the settings and contrary results.

## Sensitivity analyses

For TARGET item 7h.ii, each primary analysis MUST include its
untruncated sensitivity analysis. The pipeline runs both by default and
reports the results together. The sensitivity analysis uses `ipw` for
ITT and `analysis_weight_pp` for PP. Each gives the risk difference and
its bootstrap interval, risk ratio and number needed to treat under the
same [reporting
rule](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#minimum-events-rule).

A substantial change indicates unstable weights. Check the raw
distribution and positivity for treatment and censoring. Restrict
eligibility if extreme weights reflect structural lack of overlap.
Tighter truncation cannot restore overlap.

To assess the influence of penalised splines, refit the follow-up models
as generalised linear models. Both numerators keep the follow-up term
and offset. See [the spline thresholds](#form-of-the-time-terms).

## Missing data

A missing confounder value at the recruiting week is singly imputed. The
default draws one hot-deck value from the observed values, under a fixed
seed.

A later missing weekly value takes the last observed weekly value of the
same person, from the recruiting week on. This happens before the rows
are split, so a change from observed to missing starts no new row.

The split uses carried values. `$s1b_fill_followup_confounders()` writes
the values into the panel. Until the first observed value, a
person-trial uses its imputed entry value. That first observation starts
a new row. If a week has several records, only the first supplies a
value. A row counts as filled when its first week lacks a value. swereg
reports filled rows and person-trials for each confounder and
enrollment.

With the required `observed_var`, [loss to
follow-up](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#loss-to-follow-up)
ends both analyses. In a direct design without `observed_var`, a week
without a record counts as missing. Even an interval without records
between time zero and the last record gets a row.

Missing treatment has separate rules for [washout and
assignment](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#assignment-procedures)
and
[follow-up](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#protocol-deviation).
See
[subgroups](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#heterogeneity-and-subgroups)
for missing levels and
[inference](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#inference)
for imputation uncertainty.

## Baseline characteristics

Table 1 describes the arms at time zero, unweighted and with treatment
weights. It reads confounders at recruitment and reports a standardised
mean difference between arms for each variable.

Each continuous variable has three rows. They give mean (SD), median
(Q1, Q3) and range (minimum, maximum). Sort distinct values and
accumulate normalised weights. The median is the first value reaching
0.5. At exactly 0.5, average that value and the next distinct value. Q1
and Q3 use 0.25 and 0.75. Equal weights give the sample median and type
2 quantiles of [Hyndman and Fan
(1996)](https://doi.org/10.1080/00031305.1996.10473566).

The range uses positive weights, so it agrees across panels when all
weights are positive.

## Software

swereg runs in R. The default follow-up models use
[`mgcv::bam()`](https://rdrr.io/pkg/mgcv/man/bam.html). If discrete
prediction fails with an object not found, swereg refits the same
formula with `discrete = FALSE`. Other prediction errors stop s2. The
generalised linear models use
[`stats::glm()`](https://rdrr.io/r/stats/glm.html).
