# Validation

How accurate are the estimated risk differences (RDs) and risk ratios
(RRs), and how often do the intervals cover the truth? The RD is
cumulative intervention risk minus cumulative comparator risk. The RR
divides the first risk by the second. Error is estimate minus truth.
Bias is mean error across data sets. The simulations test the RD. One
section checks the [RR](#risk-ratio).

The tables and figures use [saved simulation
results](https://github.com/papadopoulos-lab/swereg/blob/main/CLAUDE.md#validation-evidence).
The run used swereg 27.4.4 and TrialEmulation 0.0.5 under R version
4.6.2 (2026-10-29) on 2027-01-01 09:41:15 UTC.

## Simulation design

Per protocol (PP) holds treatment at its assigned value throughout
follow-up. Intention to treat (ITT) sets the baseline value and allows
subsequent changes. Reference risks exclude loss to follow-up.

In s3, loss depends on a cause of the outcome. [swereg and
TrialEmulation](https://papadopoulos-lab.github.io/swereg/articles/tte-comparison.html#cross-package-validation-matrix)
can agree and miss the target. Compare their ITT means with the truth
and the limit without loss weights.

- For s1 to s4 and the stress and truncation scenarios without feedback,
  the calculations integrate over baseline covariates [by
  quadrature](#risk-differences-against-exact-truths).
- For treatment-confounder feedback in Tables 8 and 15, the reference
  uses 2,000,000 simulated histories per arm. The Monte Carlo variance
  of the reference enters the variance of the estimated bias.
- For the plan, a weekly calculation gives the 52-week RD in the
  [enrolled population](#plan-results).

| Test | Question |
|:---|:---|
| Cross-package matrix | Do both packages recover the RD under the assumptions and agree when these fail? |
| Stress matrix | How do extreme conditions affect the estimators? |
| Plan | Does the full analysis recover the known risks and distinguish PP from ITT under discontinuation? |
| Coverage calibration | How often do 95% percentile intervals cover the true RD? |
| Exact risks | How large is bias with either weight, and what is coverage without truncation? |

Table 1. Simulation designs.

The Monte Carlo standard error (SE) is the standard deviation (SD) of
errors divided by the square root of the replicate count. Repeated
comparisons and Tables 6 and 11 to 17 use multiple fixed seeds.

## Enrollment scenarios

The comparisons with TrialEmulation and stress tests use a common
person-period model. Person $`i`$ has standard-normal baseline
confounder $`L_{0i}`$. For periods $`t = 0, \ldots, 19`$ the
probabilities satisfy

``` math
\mathrm{logit}\,\mathrm{Pr}(A_{i0} = 1) = -0.3 + \phi_A L_{0i}
\qquad \text{(baseline initiation)}
```

``` math
\mathrm{logit}\,\mathrm{Pr}(A_{it} = 1) = -3.0 + \phi_S L_{0i} + 8\,A_{i,t-1},
\quad t \ge 1 \qquad \text{(switching with persistence)}
```

``` math
\mathrm{logit}\,\mathrm{Pr}(Y_{it} = 1) = -3.5 + \theta A_{it} + \phi_Y L_{0i}
\qquad \text{(outcome)}
```

The contemporaneous log odds coefficient is $`\theta = -0.7`$ unless
stated otherwise. Persistence of 8 keeps most initiators on treatment
but permits switching. The resulting PP and ITT risks differ.

Independent loss has a constant hazard of 0.06 per period. Under
informative loss the hazard is $`\mathrm{expit}(-2.4 + 0.9\,L_{0i})`$.
The baseline confounder then predicts loss, treatment and outcome. The
treatment coefficient stays fixed across scenarios, although the
marginal RD can change.

| Scenario | $`\phi_A`$ | $`\phi_S`$ | $`\phi_Y`$ | Loss to follow-up | What it induces |
|:---|:--:|:--:|:--:|:--:|:---|
| s1 | 0 | 0 | 0 | none | no confounding or selection |
| s2 | 0.6 | 0.4 | 0.4 | independent (hazard 0.06) | baseline confounding plus outcome-independent attrition |
| s3 | 0.6 | 0.4 | 0.4 | informative (expit(-2.4 + 0.9 L0)) | baseline confounding plus attrition that selects on the confounder |

Table 2. Model parameters and loss to follow-up by scenario.

Table 3 describes the data at seed 2026, with 20,000 people and 20
intervals per scenario before loss.

| Scenario | Persons | Person-periods | Person-periods lost | Initiators at baseline | Persons with \>=1 event | Event risk per period |
|:---|---:|---:|---:|---:|---:|---:|
| s1 | 20,000 | 400,000 | 0% | 43.0% | 6,692 | 2.05% |
| s2 | 20,000 | 236,519 | 41% | 44.0% | 4,300 | 2.18% |
| s3 | 20,000 | 197,823 | 51% | 44.0% | 3,328 | 1.93% |

Table 3. Observed periods, loss, treatment and events.

## Stress matrix

Table 4 varies the [enrollment model](#enrollment-scenarios) to test
each failure mode.

| Cell | Design deviation from the base DGP | What it probes |
|:---|:---|:---|
| Rare outcome | Outcome intercept -6.0 (0.18% risk/period), no loss, N = 40,000, $`\theta`$ = -0.7 | Sparse events and the censoring model |
| Null effect | $`\theta`$ = 0, independent loss, N = 20,000 | Whether the ITT interval includes zero |
| Informative attrition | Dropout hazard expit(-1.3 + 0.9 L0): 73% of person-periods lost, selecting on the confounder; N = 30,000 | Coverage of the PP and ITT intervals under strong selection |
| Harmful effect, depletion | $`\theta`$ = +0.7, independent loss, seeds 3001 to 3003 at N = 20,000, TrialEmulation comparison | ITT errors and the difference between packages |
| Near-positivity violation | Baseline treatment coefficient 2.5, no loss, N = 20,000. ITT uses three truncation levels. | The bias and variance of estimates with truncated weights |
| Treatment-confounder feedback | AR(1) $`L_t=0.7L_{t-1}-0.4A_{t-1}+\epsilon_t`$, normal noise (SD 0.5), switching term $`0.8L_t+6A_{t-1}`$, outcome term $`0.5L_t`$, N = 25,000 | Estimation error under feedback |
| Determinism | Independent loss, PP fit twice to identical data, N = 8,000 | Uncontrolled stochastic steps anywhere in the fit |

Table 4. Stress scenarios over 20 intervals at fixed seeds.

| Cell | Estimand | True RD | Estimate \[95% CI\] | Error | Covers truth |
|:---|:---|---:|---:|---:|:--:|
| rare_outcome | pp | -0.0257 | -0.0253 \[-0.0306, -0.0204\] | +0.0005 | yes |
| rare_outcome | itt | -0.0150 | -0.0143 \[-0.0182, -0.0105\] | +0.0006 | yes |
| null_effect | itt | -0.0000 | 0.0203 \[-0.0043, 0.0418\] | +0.0203 | yes |
| informative_attrition | pp | -0.1881 | -0.1884 \[-0.2282, -0.1448\] | -0.0002 | yes |
| informative_attrition | itt | -0.1151 | -0.1016 \[-0.1235, -0.0768\] | +0.0135 | yes |

Table 5. RD with truncated weights after 20 intervals, seed 2026.

At an event risk of 0.18% per interval, the PP fit completed with an
error of +0.0005. Both rare-outcome intervals covered the truth, with
absolute errors below 0.005. Under the null, ITT covered zero with
absolute error below 0.03.

Informative loss removed 73% of potential person-periods. The PP error
was -0.0002 and the ITT error was +0.0135. We predicted that the ITT
interval would miss the truth. This failed, and both intervals covered
their targets.

Two PP fits to identical data gave identical estimates and intervals.
The maximum absolute difference was 0.

| Seed | True RD | swereg | TrialEmulation | swereg - truth | swereg - TE |
|:-----|--------:|-------:|---------------:|---------------:|------------:|
| 3001 |   0.133 |  0.150 |          0.149 |        +0.0168 |     +0.0006 |
| 3002 |   0.133 |  0.138 |          0.135 |        +0.0050 |     +0.0034 |
| 3003 |   0.133 |  0.148 |          0.146 |        +0.0152 |     +0.0024 |

Table 6. Harmful treatment, ITT RD at 20 intervals. swereg uses
truncated weights.

The swereg ITT estimate exceeded the truth at each seed. Across the
three seeds the mean error was +0.0123. The largest absolute package
difference was 0.003, smaller than the smallest swereg error. Both the
absolute bias and maximum gap were below 0.02. Report estimates by
horizon when timing matters.

| Truncation percentiles (%) | True RD | Estimate | Error | Maximum raw stabilised weight |
|:---|---:|---:|---:|---:|
| 0.5 / 99.5 | -0.115 | -0.094 | +0.0207 | 1325 |
| 1.0 / 99.0 | -0.115 | -0.085 | +0.0306 | 1325 |
| 5.0 / 95.0 | -0.115 | -0.057 | +0.0582 | 1325 |

Table 7. ITT RD after 20 intervals with limited overlap, seed 2026.

The maximum raw stabilised weight was 1325. Each tighter limit increased
the error and moved the estimate towards zero. If the extreme weights
reflect structural lack of overlap, [restrict
eligibility](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#sensitivity-analyses).

| Estimand | Covariate | h | True RD | Truth SE | Estimate \[95% CI\] | Error | Absolute error |
|:---|:---|---:|---:|---:|---:|---:|---:|
| pp | updated | 5 | -0.0883 | 0.000036 | -0.0907 \[-0.0992, -0.0819\] | -0.0024 | 0.0024 |
| pp | updated | 10 | -0.1717 | 0.000045 | -0.1669 \[-0.1798, -0.1546\] | +0.0048 | 0.0048 |
| pp | updated | 20 | -0.2964 | 0.000048 | -0.2907 \[-0.3106, -0.2729\] | +0.0058 | 0.0058 |
| pp | frozen | 5 | -0.0883 | 0.000036 | -0.0888 \[-0.0970, -0.0802\] | -0.0005 | 0.0005 |
| pp | frozen | 10 | -0.1717 | 0.000045 | -0.1622 \[-0.1744, -0.1501\] | +0.0094 | 0.0094 |
| pp | frozen | 20 | -0.2964 | 0.000048 | -0.2833 \[-0.3021, -0.2664\] | +0.0131 | 0.0131 |
| itt | updated | 5 | -0.0704 | 0.000036 | -0.0736 \[-0.0813, -0.0656\] | -0.0032 | 0.0032 |
| itt | updated | 10 | -0.1004 | 0.000055 | -0.1009 \[-0.1113, -0.0910\] | -0.0005 | 0.0005 |
| itt | updated | 20 | -0.0957 | 0.000082 | -0.1024 \[-0.1150, -0.0918\] | -0.0067 | 0.0067 |

Table 8. RD under feedback with truncated weights, seed 2026. The
covariate varies over time or stays at baseline.

Treatment changes a confounder that predicts both adherence and the
outcome. In this simulation, each interval lasts one week. We predicted
that the updated PP fit would have the smaller absolute error and would
still miss the truth. This failed. All 9 intervals covered their
targets, including those for updated PP. The fit with the baseline
covariate had the smaller absolute error at five weeks, and the updated
fit at 10 and 20 weeks. [Truncation, bias and
spread](#truncation-bias-and-spread) compares repeated fits and another
feedback design.

## Plan results

Unlike tests on existing panels, these tests check the entire analysis.

- the machine-readable specification
- enrollment-period assignment
- sequential eligibility with a lifetime new-user exclusion
- the 2:1 comparator draw in each enrollment period
- the worker subprocess chain
- the dual PP/ITT analysis files
- the weighted arm risks and their difference.

Dates 2016-01-01 to 2021-06-30 give 287 weekly records per person before
loss, including 53 in ISO year 2020. People either never start treatment
or initiate in a period drawn uniformly from the first 56 four-week
enrollment periods. In the discontinuation scenario, treatment duration
is geometric with a 4% weekly hazard of stopping.

In A, the weekly event hazard is 0.0025 without treatment and doubles
during treatment. In B, a binary confounder with prevalence 30% doubles
both initiation probability and event hazard. The reference averages the
52-week risks over enrolled person-trials. Repeated enrollment can
change the proportion at high risk.

Independent loss has a weekly hazard of 2%. Under informative loss, the
weekly hazard is 1% at low risk and 3% at high risk. The weekly
calculation for ITT under discontinuation allows treatment to stop after
each event assessment. It compares initiation with never starting.

| Cell     | Scenario | Loss        | Persons | Person-weeks | Treated person-weeks | Events |
|:---------|:---------|:------------|--------:|-------------:|---------------------:|-------:|
| A_none   | A        | none        |   9,000 |    2,583,000 |              793,215 |  8,435 |
| A_indep  | A        | independent |  15,000 |      737,773 |               82,724 |  1,971 |
| A_inform | A        | informative |  15,000 |    1,138,270 |              196,791 |  3,368 |
| B_none   | B        | none        |   9,000 |    2,583,000 |              944,313 | 11,695 |
| B_indep  | B        | independent |  15,000 |      750,409 |              100,073 |  2,867 |
| B_inform | B        | informative |  15,000 |    1,154,908 |              189,498 |  3,879 |
| DISC     | A        | none        |   9,000 |    2,583,000 |              110,516 |  6,607 |

Table 9. Skeleton descriptives per plan-layer cell (before eligibility
and enrollment).

| Cell | Loss | PP truth | PP RD \[95% CI\] | Covers | ITT truth | ITT RD \[95% CI\] | Covers |
|:---|:---|---:|---:|:--:|---:|---:|:--:|
| A_none | none | 0.1074 | 0.0994 \[0.0829, 0.1156\] | TRUE | 0.1074 | 0.0994 \[0.0829, 0.1156\] | TRUE |
| A_indep | independent | 0.1074 | 0.1247 \[0.0893, 0.1585\] | TRUE | 0.1074 | 0.1248 \[0.0893, 0.1583\] | TRUE |
| A_inform | informative | 0.1074 | 0.1274 \[0.1013, 0.1533\] | TRUE | 0.1074 | 0.1272 \[0.1011, 0.1526\] | TRUE |
| B_none | none | 0.1193 | 0.1177 \[0.0996, 0.1360\] | TRUE | 0.1193 | 0.1177 \[0.0996, 0.1359\] | TRUE |
| B_indep | independent | 0.1205 | 0.1345 \[0.1016, 0.1686\] | TRUE | 0.1205 | 0.1362 \[0.1037, 0.1701\] | TRUE |
| B_inform | informative | 0.1142 | 0.1240 \[0.0969, 0.1505\] | TRUE | 0.1142 | 0.1159 \[0.0895, 0.1419\] | TRUE |
| DISC | none | 0.1074 | 0.1040 \[0.0761, 0.1318\] | TRUE | 0.0464 | 0.0272 \[0.0125, 0.0426\] | FALSE |

Table 10. Plan results at 52 weeks with truncated weights, with and
without confounding and under discontinuation.

In B without loss, the crude ITT RD was +0.1714. After weighting it was
+0.1177 against a truth of +0.1193. The absolute error fell by more than
90%.

Under discontinuation, the PP estimate exceeded ITT by +0.0769. The true
difference was +0.0610. PP censors at deviation and excludes events from
the first discordant week (see [protocol
deviation](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#protocol-deviation)).
Its interval covered the sustained-treatment RD. ITT retains follow-up
after discontinuation and its interval missed the target in this run.

One data set cannot separate systematic error from sampling variation.
We repeated A and B without loss at eight seeds, with 6,000 people per
data set.

| Scenario | Seed | Truth | PP RD \[95% CI\] | Covers | ITT RD \[95% CI\] | Covers |
|:---|:---|---:|---:|:--:|---:|:--:|
| A | 5001 | 0.1074 | 0.1165 \[0.0960, 0.1386\] | TRUE | 0.1165 \[0.0960, 0.1386\] | TRUE |
| A | 5002 | 0.1074 | 0.1053 \[0.0866, 0.1273\] | TRUE | 0.1053 \[0.0866, 0.1273\] | TRUE |
| A | 5003 | 0.1074 | 0.1102 \[0.0904, 0.1315\] | TRUE | 0.1102 \[0.0904, 0.1315\] | TRUE |
| A | 5004 | 0.1074 | 0.1303 \[0.1085, 0.1536\] | FALSE | 0.1303 \[0.1085, 0.1536\] | FALSE |
| A | 5005 | 0.1074 | 0.1189 \[0.0994, 0.1409\] | TRUE | 0.1189 \[0.0994, 0.1409\] | TRUE |
| A | 5006 | 0.1074 | 0.0991 \[0.0788, 0.1214\] | TRUE | 0.0991 \[0.0788, 0.1214\] | TRUE |
| A | 5007 | 0.1074 | 0.1116 \[0.0881, 0.1319\] | TRUE | 0.1116 \[0.0881, 0.1319\] | TRUE |
| A | 5008 | 0.1074 | 0.0976 \[0.0796, 0.1186\] | TRUE | 0.0976 \[0.0796, 0.1186\] | TRUE |
| B | 5001 | 0.1194 | 0.1157 \[0.0918, 0.1406\] | TRUE | 0.1157 \[0.0918, 0.1406\] | TRUE |
| B | 5002 | 0.1193 | 0.1126 \[0.0873, 0.1364\] | TRUE | 0.1126 \[0.0873, 0.1364\] | TRUE |
| B | 5003 | 0.1194 | 0.1164 \[0.0922, 0.1382\] | TRUE | 0.1164 \[0.0922, 0.1382\] | TRUE |
| B | 5004 | 0.1197 | 0.1471 \[0.1253, 0.1682\] | FALSE | 0.1471 \[0.1253, 0.1682\] | FALSE |
| B | 5005 | 0.1195 | 0.1415 \[0.1191, 0.1652\] | TRUE | 0.1415 \[0.1191, 0.1652\] | TRUE |
| B | 5006 | 0.1194 | 0.1312 \[0.1107, 0.1574\] | TRUE | 0.1312 \[0.1107, 0.1574\] | TRUE |
| B | 5007 | 0.1200 | 0.1132 \[0.0908, 0.1363\] | TRUE | 0.1132 \[0.0908, 0.1363\] | TRUE |
| B | 5008 | 0.1197 | 0.1090 \[0.0851, 0.1305\] | TRUE | 0.1090 \[0.0851, 0.1305\] | TRUE |

Table 11. Plan results at 52 weeks by seed, with truncated weights.

| Scenario | Estimand |    Bias | SD of errors | 95% CI coverage |
|:---------|:---------|--------:|-------------:|----------------:|
| A        | pp       | +0.0038 |       0.0108 |             7/8 |
| A        | itt      | +0.0038 |       0.0108 |             7/8 |
| B        | pp       | +0.0038 |       0.0146 |             7/8 |
| B        | itt      | +0.0038 |       0.0146 |             7/8 |

Table 12. RD bias and coverage across seeds at 52 weeks with truncated
weights.

In each scenario both mean errors were within 3.5 Monte Carlo SE of
zero. Each comparison met the criterion of at least six covering
intervals. Coverage was 7/8 (87.5%) in each case, below the 92%
reporting threshold. All four missed at seed 5004. With independent
draws and 95% coverage, the probability of five or fewer successes in
eight draws is 0.006.

## Coverage calibration

Each scenario uses 200 data sets of 3,000 people and 200 bootstrap draws
per data set. Both estimands use truncated weights. PP uses censoring
weights for loss, including informative loss in s3. The ITT analysis
omits them.

| Scenario | Estimand |   h |    Fits |    Bias |     SD | Bias / SD | 95% CI coverage |
|:---------|:---------|----:|--------:|--------:|-------:|----------:|----------------:|
| s1       | pp       |   5 | 200/200 | +0.0001 | 0.0102 |     0.010 | 193/200 (96.5%) |
| s1       | pp       |  10 | 200/200 | +0.0001 | 0.0138 |     0.008 | 192/200 (96.0%) |
| s1       | pp       |  20 | 200/200 | -0.0010 | 0.0196 |    -0.051 | 191/200 (95.5%) |
| s2       | pp       |   5 | 200/200 | +0.0002 | 0.0129 |     0.016 | 190/200 (95.0%) |
| s2       | pp       |  10 | 200/200 | +0.0008 | 0.0168 |     0.046 | 191/200 (95.5%) |
| s2       | pp       |  20 | 200/200 | +0.0062 | 0.0276 |     0.225 | 189/200 (94.5%) |
| s3       | pp       |   5 | 200/200 | +0.0017 | 0.0151 |     0.115 | 188/200 (94.0%) |
| s3       | pp       |  10 | 200/200 | +0.0060 | 0.0228 |     0.265 | 188/200 (94.0%) |
| s3       | pp       |  20 | 200/200 | +0.0177 | 0.0363 |     0.488 | 186/200 (93.0%) |
| s1       | itt      |   5 | 200/200 | +0.0000 | 0.0096 |     0.002 | 196/200 (98.0%) |
| s1       | itt      |  10 | 200/200 | -0.0000 | 0.0126 |    -0.003 | 195/200 (97.5%) |
| s1       | itt      |  20 | 200/200 | -0.0009 | 0.0159 |    -0.056 | 191/200 (95.5%) |
| s2       | itt      |   5 | 200/200 | +0.0003 | 0.0124 |     0.021 | 188/200 (94.0%) |
| s2       | itt      |  10 | 200/200 | -0.0001 | 0.0157 |    -0.006 | 192/200 (96.0%) |
| s2       | itt      |  20 | 200/200 | +0.0003 | 0.0231 |     0.011 | 193/200 (96.5%) |
| s3       | itt      |   5 | 200/200 | +0.0025 | 0.0129 |     0.191 | 184/200 (92.0%) |
| s3       | itt      |  10 | 200/200 | +0.0036 | 0.0176 |     0.204 | 187/200 (93.5%) |
| s3       | itt      |  20 | 200/200 | +0.0016 | 0.0239 |     0.067 | 187/200 (93.5%) |

Table 13. RD bias and coverage by horizon with truncated weights.

![Figure 1. PP RD estimates and 95% intervals at 20 intervals with
truncated weights. The horizontal line marks the truth. Red intervals
miss the
truth.](tte-validation_files/figure-html/unnamed-chunk-21-1.png)

Figure 1. PP RD estimates and 95% intervals at 20 intervals with
truncated weights. The horizontal line marks the truth. Red intervals
miss the truth.

Coverage fell within the declared 90% to 99% range for PP in s1 to s3
and ITT in s1 and s2. The largest PP departure from 95% was 2.0
percentage points. At 95% coverage the binomial SE for 200 draws is 1.5
percentage points.

PP bias stayed below 0.25 SD in absolute value except in s3 at 10 and 20
intervals. At 5, 10 and 20 intervals, s3 PP bias was 0.115, 0.265, 0.488
SD, respectively.

The s3 ITT biases were +0.0025, +0.0036, +0.0016 at those horizons. Each
was positive and below one third of the SD. The test compares the ITT
mean with its limit without loss weights. Each mean was within 3.5 Monte
Carlo SE of that limit. Coverage alone cannot establish that the RD
estimate has little bias.

## Truncation, bias and spread

Each scenario tests whether truncation reduces the spread of PP
estimates enough to offset any increase in bias. The designs change s3
in the following ways.

- Dependence of loss on the confounder varies in strength (0.45, 0.9 and
  1.5 on $`L_0`$).
- Reversing that dependence ($`-0.9`$) selects low-risk person-time for
  loss.
- Harmful treatment has coefficient $`+0.7`$.
- An unmeasured prognostic factor $`U`$ drives dropout.
- Under healthy adherence, treated people with high $`U`$ preferentially
  discontinue.

In a separate simulation, treatment affects a time-varying predictor of
adherence. Each grid uses ten paired data sets per scenario. The
comparisons apply separately at 10 and 20 intervals. A preliminary run
informed that choice. At five intervals, truncation did not reduce root
mean squared error (RMSE) in most scenarios. Truncated bias did not
increase consistently from mild to harsh.

| Cell | h | Data sets | Intervals lost | True RD | Truncated | Untruncated | TrialEmulation |
|:---|---:|---:|---:|---:|---:|---:|---:|
| mild | 10 | 10 | 50.6% | -0.1219 | +0.00621 (0.00213) | +0.00052 (0.00222) | +0.00147 (0.00178) |
| mild | 20 | 10 | 50.6% | -0.1881 | +0.02021 (0.00387) | +0.00475 (0.00538) | +0.00385 (0.00349) |
| base | 10 | 10 | 50.1% | -0.1219 | +0.01355 (0.00208) | +0.00688 (0.00722) | +0.00133 (0.00209) |
| base | 20 | 10 | 50.1% | -0.1881 | +0.02289 (0.00514) | +0.00950 (0.01183) | -0.00024 (0.00526) |
| harsh | 10 | 10 | 49.9% | -0.1219 | +0.01683 (0.00269) | +0.06811 (0.06862) | +0.00548 (0.00146) |
| harsh | 20 | 10 | 49.9% | -0.1881 | +0.02946 (0.00650) | +0.06863 (0.06021) | +0.01073 (0.00440) |
| reversed | 10 | 10 | 50.2% | -0.1219 | +0.00157 (0.00221) | -0.00019 (0.00232) | -0.00096 (0.00189) |
| reversed | 20 | 10 | 50.2% | -0.1881 | +0.00388 (0.00502) | -0.00970 (0.00527) | +0.00049 (0.00356) |
| harmful | 10 | 10 | 50.1% | 0.1855 | +0.00723 (0.00237) | -0.00921 (0.01184) | +0.00058 (0.00139) |
| harmful | 20 | 10 | 50.1% | 0.2298 | +0.01622 (0.00403) | -0.01244 (0.01833) | -0.00181 (0.00360) |
| unmeasured_loss | 10 | 10 | 50.4% | -0.1238 | +0.00863 (0.00287) | +0.00639 (0.00289) | +0.00609 (0.00258) |
| unmeasured_loss | 20 | 10 | 50.4% | -0.1843 | +0.01877 (0.00322) | +0.01268 (0.00304) | +0.01242 (0.00318) |
| unmeasured_adherence | 10 | 10 | 0.0% | -0.1238 | +0.00038 (0.00217) | -0.00151 (0.00213) | -0.00199 (0.00220) |
| unmeasured_adherence | 20 | 10 | 0.0% | -0.1843 | -0.00126 (0.00251) | -0.00797 (0.00291) | -0.00766 (0.00252) |

Table 14. PP RD bias (Monte Carlo SE) by interval h. Each data set has
20,000 people.

As the effect of the measured confounder on loss increased from mild
through base to harsh, truncated PP bias increased at both horizons. Its
95% Monte Carlo interval excluded zero in each case. Under harsh
selection the untruncated SD at 10 and 20 intervals was +0.2170,
+0.1904. The truncated SD was +0.0085, +0.0205, less than half as large.

We predicted that the TrialEmulation intervals for bias would include
zero in mild, base and harsh. This failed in harsh, where they excluded
zero at both horizons. At 10 and 20 intervals the biases were 3.745 and
2.439 SE, respectively.

When loss selected people at lower risk, the 95% Monte Carlo intervals
for all three mean errors included zero at both horizons. For example,
the untruncated swereg biases at 10 and 20 intervals were -0.0002,
-0.0097. With harmful treatment only the truncated interval excluded
zero, with biases of +0.0072, +0.0162. No fit had the smallest absolute
bias in every scenario, even when s3 replaced the base scenario.

TrialEmulation adjusts for the baseline covariate and uses no loss
weights here. That covariate alone drives the measured loss in these
scenarios. Bias remained under harsh selection.

An unmeasured cause of both loss and the outcome violates [assumption
5](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#identifying-assumptions).
All three biases were positive and their intervals excluded zero. At 10
and 20 intervals, truncated swereg gave +0.0086, +0.0188, untruncated
swereg +0.0064, +0.0127 and TrialEmulation +0.0061, +0.0124. Loss can
act differently on the survivors in each arm even when treatment does
not affect loss.

When the unmeasured factor affected adherence, truncation gave the
smallest absolute bias at both horizons. At 10 intervals, all three
intervals included zero. At 20 intervals, only the truncated interval
included zero.

The largest absolute change in bias after truncation in the two
unmeasured scenarios was +0.0022, +0.0067 at 10 and 20 intervals. The
smallest change across the five measured scenarios was +0.0018, +0.0134.
We predicted that both unmeasured changes would be smaller than every
measured change. This failed at 10 intervals and held at 20. Agreement
between weight variants cannot rule out selection on an unmeasured
factor.

|   h | Reference RD |            Updated |             Frozen |     TrialEmulation |
|----:|-------------:|-------------------:|-------------------:|-------------------:|
|  10 |      -0.1717 | +0.00769 (0.00212) | +0.01190 (0.00213) | +0.01011 (0.00178) |
|  20 |      -0.2964 | +0.01605 (0.00478) | +0.02394 (0.00452) | +0.01254 (0.00478) |

Table 15. PP RD bias (combined SE) under feedback in ten data sets of
20,000 people. Both swereg fits use truncated weights. TrialEmulation
adjusts for the baseline covariate.

We predicted that all three feedback biases would exceed 3.5 combined
SE, with the smallest absolute bias for updated PP. This held at 10
intervals and failed at 20. There only frozen PP exceeded 3.5 combined
SE, and TrialEmulation had the smallest absolute bias.

We also predicted that each bias would exceed twice the largest absolute
bias among truncated swereg and TrialEmulation in Table 14. This failed
at both horizons. Those thresholds were +0.0337, +0.0589 at 10 and 20
intervals.

Updating the covariate left a PP bias of +0.0077 (3.6 SE) and +0.0161
(3.4 SE) at 10 and 20 intervals. Where feedback is central, consider the
parametric g-formula or g-estimation. swereg implements neither of these
two g-methods.

Compare [four packages under
feedback](https://papadopoulos-lab.github.io/swereg/articles/tte-comparison.html#treatment-confounder-feedback-across-packages).
See [alternative
methods](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#identifying-assumptions).

![Figure 2. PP RD bias and 95% Monte Carlo intervals after 10 and 20
intervals. Each of s1 to s3 uses 20 data sets. Each Table 14 scenario
uses ten.](tte-validation_files/figure-html/unnamed-chunk-31-1.png)

Figure 2. PP RD bias and 95% Monte Carlo intervals after 10 and 20
intervals. Each of s1 to s3 uses 20 data sets. Each Table 14 scenario
uses ten.

![Figure 3. SD of PP RD estimates across the same data sets as Figure
2.](tte-validation_files/figure-html/unnamed-chunk-32-1.png)

Figure 3. SD of PP RD estimates across the same data sets as Figure 2.

![Figure 4. Root mean squared error of PP RD estimates across the same
data sets as Figure
2.](tte-validation_files/figure-html/unnamed-chunk-33-1.png)

Figure 4. Root mean squared error of PP RD estimates across the same
data sets as Figure 2.

Truncation increased mean error in mild, base, reversed and harmful, and
decreased it in harsh. In s1, no PP estimate changed by as much as
0.0005. Across scenarios, truncated SD exceeded untruncated SD by at
most 0.001. Harsh had the largest untruncated to truncated SD ratio,
+25.5202, +9.2668 at 10 and 20 intervals, respectively.

In s3, loss depended strongly on a cause of the outcome. At 20
intervals, truncation increased PP bias from +0.0170 to +0.0247. It
reduced RMSE from +0.0402 to +0.0283. This tradeoff supports the primary
use of truncated weights.

Truncation reduced RMSE in 7 of 10 scenarios at 10 intervals and 7 of 10
at 20. The largest relative reductions occurred in harsh and harmful.
Untruncated weights gave lower absolute bias wherever they gave lower
RMSE. At these horizons the maximum RMSE was +0.0187, +0.0353 with
truncation and +0.2168, +0.1932 without it.

TrialEmulation had the lowest RMSE of the three fits in 9 of 10
scenarios at 10 intervals and 8 of 10 at 20. No fit had the lowest RMSE
throughout.

Compare the untruncated sensitivity result with the primary estimate. A
large difference warrants a check for unstable weights. Consider looser
truncation limits or restrict eligibility if the data lack overlap. When
treatment affects a cause of censoring, examine how the analysis handles
feedback (Table 15).

## Risk differences against exact truths

The calculation integrates a forward recursion for cumulative risk over
baseline covariates by quadrature. It uses the [enrollment
equations](#enrollment-scenarios). Fast tests run s1 and s4 PP on each
push. Weekly tests run all scenarios.

Scenario s4 adds a second standard-normal baseline covariate, so that
each censoring cause has its own driver. The covariate $`L_0`$ drives
the arm, discordance in the first follow-up week and later deviation.
The covariate $`L_1`$ drives loss to follow-up. Both drive the outcome.
Because a person can deviate in the first follow-up week, s4 tests the
[time-zero censoring
model](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#deviation-at-time-zero).

| Scenario | Estimand | Weights | Data sets | h = 5 | h = 10 | h = 20 |
|:---|:---|:---|---:|---:|---:|---:|
| s1 | pp | truncated | 20 | +0.0001 (0.074) | +0.0001 (0.082) | -0.0013 (-0.768) |
| s1 | pp | untruncated | 20 | +0.0001 (0.073) | +0.0001 (0.082) | -0.0013 (-0.765) |
| s1 | itt | truncated | 20 | +0.0001 (0.127) | +0.0001 (0.065) | -0.0006 (-0.396) |
| s1 | itt | untruncated | 20 | +0.0001 (0.126) | +0.0001 (0.065) | -0.0006 (-0.396) |
| s2 | pp | truncated | 20 | +0.0026 (2.073) | +0.0028 (1.287) | +0.0097 (3.506) |
| s2 | pp | untruncated | 20 | +0.0019 (1.466) | +0.0007 (0.332) | +0.0036 (1.303) |
| s2 | itt | truncated | 20 | +0.0024 (1.946) | +0.0021 (1.026) | +0.0048 (2.383) |
| s2 | itt | untruncated | 20 | +0.0016 (1.275) | +0.0009 (0.406) | +0.0029 (1.411) |
| s3 | pp | truncated | 60 | +0.0037 (4.863) | +0.0096 (8.893) | +0.0185 (8.565) |
| s3 | pp | untruncated | 60 | +0.0003 (0.187) | +0.0013 (0.556) | +0.0025 (0.463) |
| s3 | itt | truncated | 60 | +0.0038 (5.181) | +0.0051 (5.561) | -0.0003 (-0.237) |
| s3 | itt | untruncated | 60 | +0.0032 (4.341) | +0.0042 (4.588) | -0.0018 (-1.280) |
| s4 | pp | truncated | 20 | +0.0037 (3.761) | +0.0106 (4.651) | +0.0186 (6.021) |
| s4 | pp | untruncated | 20 | +0.0008 (0.710) | +0.0024 (0.948) | -0.0015 (-0.303) |
| s4 | itt | truncated | 20 | +0.0029 (4.538) | +0.0041 (3.136) | -0.0001 (-0.077) |
| s4 | itt | untruncated | 20 | +0.0023 (3.638) | +0.0031 (2.440) | -0.0016 (-0.920) |

Table 16. RD bias by horizon, with bias divided by Monte Carlo SE in
brackets. Each data set has 20,000 people.

In s1, every mean was within 3.5 Monte Carlo SE of the exact RD. The
largest absolute bias in SE units was 0.77. The maximum was 1.47 for
untruncated PP across s1 to s4. In s2 ITT, the maximum across both
weights was 2.38.

At 20 intervals, truncation moved the mean PP RD upward and farther from
the truth in s2, s3 and s4. The truncated bias exceeded 3.5 Monte Carlo
SE in s2 (3.506), s3 (8.565) and s4 (6.021). In s1 the change in the PP
mean stayed below 0.0005 at every horizon. [Truncation, bias and
spread](#truncation-bias-and-spread) compares bias with spread.

We predicted that both ITT means would fall below the truth in s3 and
s4. This failed at 5 and 10 intervals, where they exceeded it, and held
at 20. Without loss weights the limit exceeded the truth by +0.0025,
+0.0042, +0.0003 in s3 and +0.0015, +0.0025, +0.0002 in s4. Every
untruncated ITT mean was within 3.5 Monte Carlo SE of its limit. Table
16 uses more s3 data sets than the [package
comparison](https://papadopoulos-lab.github.io/swereg/articles/tte-comparison.html#repeated-comparisons),
so the s3 means can differ.

| Scenario | Horizon h | 95% interval holds the truth |
|:---------|----------:|-----------------------------:|
| s1       |         5 |              188/200 (94.0%) |
| s1       |        10 |              189/200 (94.5%) |
| s1       |        20 |              186/200 (93.0%) |
| s2       |         5 |              189/200 (94.5%) |
| s2       |        10 |              193/200 (96.5%) |
| s2       |        20 |              193/200 (96.5%) |
| s4       |         5 |              191/200 (95.5%) |
| s4       |        10 |              191/200 (95.5%) |
| s4       |        20 |              190/200 (95.0%) |

Table 17. Coverage of the 95% percentile bootstrap interval of the
per-protocol risk difference, untruncated weights, 200 datasets per
scenario at N = 20,000, with 200 bootstrap replicates each.

Across horizons in s1, s2 and s4, coverage ranged from 93.0% to 96.5% of
data sets. The full test tier requires 90% to 99%. At a true coverage of
95% and 200 datasets, the binomial standard error is 1.5 percentage
points.

## Risk ratio

Each analysis takes the RD and the RR from the same two risks and the
same bootstrap samples. The other simulations are therefore not repeated
for the RR. The RR still needs its own check, because errors in the two
risks can cancel in the difference and not in the ratio.

Table 18 gives the mean estimates in 100 data sets for each scenario and
estimand. A mean RR is the exponential of the mean log RR. The Monte
Carlo standard errors (SE) belong to the means with untruncated weights.
In the scenarios with death, death without the outcome is a competing
event. Coverage was simulated in some scenarios only.

| Scenario | Estimand | True RD | Mean RD | SE of mean RD | RD coverage (%) | True RR | Mean RR | SE of mean log RR | RR coverage (%) | Death RD coverage (%) |
|:---|:---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| s1 | PP | -0.1910 | -0.1909 / -0.1909 | 0.0007 | n/a | 0.574 | 0.575 / 0.575 | 0.0022 | n/a | n/a |
| s2 | PP | -0.1881 | -0.1894 / -0.1828 | 0.0013 | 94.6 / 94.0 | 0.589 | 0.588 / 0.597 | 0.0036 | n/a | n/a |
| s3 | PP | -0.1881 | -0.1853 / -0.1687 | 0.0071 | n/a | 0.589 | 0.594 / 0.606 | 0.0141 | n/a | n/a |
| s4 | PP | -0.1788 | -0.1789 / -0.1582 | 0.0026 | n/a | 0.620 | 0.621 / 0.650 | 0.0071 | n/a | n/a |
| s1 | ITT | -0.1209 | -0.1209 / -0.1209 | 0.0006 | n/a | 0.688 | 0.689 / 0.689 | 0.0021 | n/a | n/a |
| s2 | ITT | -0.1151 | -0.1153 / -0.1134 | 0.0010 | 96.0 / 96.2 | 0.708 | 0.707 / 0.712 | 0.0032 | n/a | n/a |
| s3 | ITT | -0.1151 | -0.1139 / -0.1124 | 0.0010 | n/a | 0.708 | 0.676 / 0.680 | 0.0040 | n/a | n/a |
| s4 | ITT | -0.0610 | -0.0598 / -0.0583 | 0.0009 | n/a | 0.851 | 0.835 / 0.839 | 0.0029 | n/a | n/a |
| s1 + death | PP | -0.1838 | -0.1839 / -0.1839 | 0.0007 | n/a | 0.538 | 0.539 / 0.539 | 0.0024 | n/a | n/a |
| s2 + death | PP | -0.1832 | -0.1844 / -0.1797 | 0.0013 | 96.2 / 95.0 | 0.545 | 0.544 / 0.551 | 0.0041 | 95.8 / 95.6 | 95.6 / 96.2 |
| s3 + death | PP | -0.1832 | -0.1773 / -0.1675 | 0.0042 | n/a | 0.545 | 0.552 / 0.561 | 0.0125 | n/a | n/a |
| s4 + death | PP | -0.1789 | -0.1794 / -0.1642 | 0.0021 | 94.2 / 93.6 | 0.567 | 0.567 / 0.589 | 0.0073 | 93.6 / 94.8 | 93.8 / 90.8 |
| s1 + death | ITT | -0.1216 | -0.1216 / -0.1216 | 0.0006 | n/a | 0.647 | 0.647 / 0.647 | 0.0023 | n/a | n/a |
| s2 + death | ITT | -0.1184 | -0.1187 / -0.1174 | 0.0010 | 97.2 / 98.0 | 0.658 | 0.657 / 0.661 | 0.0037 | 97.6 / 98.0 | 96.2 / 96.4 |
| s3 + death | ITT | -0.1184 | -0.1141 / -0.1130 | 0.0009 | n/a | 0.658 | 0.639 / 0.642 | 0.0039 | n/a | n/a |
| s4 + death | ITT | -0.0675 | -0.0644 / -0.0635 | 0.0009 | n/a | 0.809 | 0.797 / 0.800 | 0.0032 | n/a | n/a |

Table 18. RD and RR after 20 intervals, with untruncated / truncated
weights. Coverage of the 95% intervals, in 500 data sets.

With untruncated weights, every mean PP RR was within three Monte Carlo
SE of the truth. In s3 and s4 without death, the ITT RD agreed with the
truth within that limit and the RR did not. The mean RR was 0.676
against 0.708 in s3, and 0.835 against 0.851 in s4. ITT has no weights
for the informative loss of these scenarios.

Truncation moved every mean RR towards 1, except in s1, where it changed
nothing at this precision. For PP this moved the RR away from the truth.
For ITT in s3 and s4 it moved the RR towards the truth, with and without
death.

The RR intervals covered the truth in 93.6% to 98.0% of data sets. One
interval fell below the 92% reporting threshold. It is the interval of
the RD for death without the outcome, for PP in s4 with death and
truncated weights. It covered the truth in 90.8% of data sets, and in
93.8% with untruncated weights.
