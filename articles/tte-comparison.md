# Comparison with papers and packages

How do swereg’s methods compare with the [reference
papers](#the-papers)? Do swereg and TrialEmulation [recover the same
risk differences](#cross-package-validation-matrix)? See
[Validation](https://papadopoulos-lab.github.io/swereg/articles/tte-validation.md)
for the simulations and
[Weights](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.md)
for the models and missing data.

This page replaces the methods article. Its sections are now in these
places.

- 1.1 to 1.3, eligibility, strategies and assignment: [Eligibility and
  enrollment](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.md).
- 1.4 and 1.5, follow-up and outcomes:
  [Follow-up](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.md).
- 1.6 and 1.7, contrasts and assumptions: [Risks, RD and
  RR](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.md).
- 1.8.1 to 1.8.3, treatment weights, censoring weights and truncation:
  [Weights](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.md).
- 1.8.4 to 1.8.6, risks and inference: [Weighted
  risks](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#weighted-risks).
  swereg no longer fits an outcome model.
- 1.8.7, missing data: [Missing
  data](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#missing-data).
- 1.8.8, subgroups: [Heterogeneity and
  subgroups](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#heterogeneity-and-subgroups).
- 1.8.9 and 1.8.10, time terms and baseline characteristics: [Time
  terms](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#time-terms)
  and [Baseline
  characteristics](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#baseline-characteristics).
- 1.9 and 1.12, sensitivity analyses and software: [Sensitivity
  analyses](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#sensitivity-analyses)
  and
  [Software](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#software).
- 1.10 and 1.11, limitations and negative controls:
  [Limitations](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#limitations)
  and [Negative control
  exposures](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#negative-control-exposures).
- 2, reference papers: [below](#the-papers).
- 3.3 and 3.7, comparison of packages:
  [below](#cross-package-validation-matrix).
- 3.1, 3.2, 3.4 to 3.6, 3.8 and 3.9, other validation:
  [Validation](https://papadopoulos-lab.github.io/swereg/articles/tte-validation.md).
- 4, implementation: [TTE
  terms](https://papadopoulos-lab.github.io/swereg/articles/tte-nomenclature.md),
  [validation
  evidence](https://github.com/papadopoulos-lab/swereg/blob/main/CLAUDE.md#validation-evidence)
  and [stored
  plans](https://papadopoulos-lab.github.io/swereg/articles/tte-workflow.html#stored-enrollments-and-plans).

For a trial protocol, start with [method
choice](https://papadopoulos-lab.github.io/swereg/articles/tte-choice.md),
[eligibility and
enrollment](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.md)
and
[follow-up](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.md).

## The papers

- [Hernan and Robins (2016)](https://doi.org/10.1093/aje/kwv254) show
  how a target trial protocol guides the analysis of observational data.
- [Hernan et al. (2008)](https://doi.org/10.1097/EDE.0b013e3181875e61)
  analysed hormone therapy in the Nurses’ Health Study as nested trials.
  They compared results with the Women’s Health Initiative trial.
- Danaei et al. (2013) describe intention-to-treat (ITT), per-protocol
  (PP) and as-treated analyses of statin initiation. They give SAS code.
- Caniglia et al. (2023) examine how the enrollment period affects
  residual immortal time bias.
- [Cashin et al. (2025)](https://doi.org/10.1001/jama.2025.13350) give
  the 21-item TARGET checklist for reporting target trial emulations.

Danaei G, Garcia Rodriguez LA, Cantero OF, Logan R, Hernan MA.
[Observational data for comparative effectiveness research: an emulation
of randomised trials of statins and primary prevention of coronary heart
disease](https://doi.org/10.1177/0962280211403603). *Stat Methods Med
Res.* 2013;22(1):70-96.

Caniglia EC, Zash R, Fennell C, et al. [Emulating Target Trials to Avoid
Immortal Time Bias – An Application to Antibiotic Initiation and Preterm
Delivery](https://doi.org/10.1097/EDE.0000000000001601). *Epidemiology.*
2023;34(3):430-438.

## Enrollment and trial construction

| Method | Paper | swereg implementation |
|:---|:---|:---|
| Sequence of nested trials | Hernan 2008, Danaei 2013 | `TTEEnrollment$new(..., ratio = 2)` uses [weekly eligibility](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#eligibility-criteria), [arm assignment](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#assignment-procedures) and [landmark qualification](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#qualification-at-time-zero). |
| Cloning and censoring | [Hernan et al. 2016](https://doi.org/10.1016/j.jclinepi.2016.04.014) | The sequential design assigns no clones. It uses a [comparator draw](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#comparator-draw) to reduce computation on large registries. [Clone-censor-weight](https://papadopoulos-lab.github.io/swereg/articles/tte-clone-censor-weight.md) puts each starter in every duration arm. |
| Grace period | Hernan et al. 2016, section 4.4 | See [What the landmark changes](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#what-the-landmark-changes) and [Protocol deviation](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#protocol-deviation). |

See [treatment
strategies](https://papadopoulos-lab.github.io/swereg/articles/tte-eligibility.html#treatment-strategies),
[follow-up
intervals](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#follow-up-intervals)
and
[outcomes](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#outcomes).
The [matched
sets](https://papadopoulos-lab.github.io/swereg/articles/tte-matched-sets.md)
article explains repeated copies.

## Weighting methods

| Method | Paper | swereg implementation |
|:---|:---|:---|
| Baseline adjustment | Hernan 2008 and Danaei 2013 adjusted outcome models for baseline confounders. Danaei also used propensity score categories. | `$s2_ipw()` fits a [treatment model](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#treatment-weights) on recruiting-week values `.tte_entry__<v>` and trial. |
| Time-varying IPW | Danaei 2013, section 4.3 | See [as-treated analysis](https://papadopoulos-lab.github.io/swereg/articles/tte-choice.html#as-treated-analysis). |
| Censoring | Danaei 2013, section 4.2 | See [analysis options](https://papadopoulos-lab.github.io/swereg/articles/tte-choice.html#analysis-options) and [censoring weights](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#censoring-weights). |
| Stabilisation | Danaei 2013 used baseline covariates in the numerator and adjusted outcome model. | See [time terms](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#time-terms). |
| Truncation | [Cole and Hernan 2008](https://doi.org/10.1093/aje/kwn164), p. 661. Danaei 2013 capped stabilised weights at 10. | Winsorisation at the 1st/99th percentiles by default. See [sensitivity analyses](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#sensitivity-analyses). |

See [stops and
ties](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#stops-and-ties)
and [protocol
deviation](https://papadopoulos-lab.github.io/swereg/articles/tte-follow-up.html#protocol-deviation)
for PP and ITT. They handle switches, same-interval outcomes, deviations
at time zero and loss differently. Both stop at an outcome, a competing
death, the administrative end or the horizon.

### Time in the reference models

Danaei et al. (2013, p. 76) pooled 83 trials. They included “month at
the trial’s baseline” (1 to 83) and follow-up month within each trial.
Both entered as continuous linear and quadratic terms. They tested
heterogeneity with an interaction between initiation and trial month.

Caniglia et al. (2023, author manuscript p. 5) pooled 13 trials and
included trial number, “taking values from 1-13 and modeled with
restricted cubic splines”. Their log-binomial model estimates risk at
delivery and omits follow-up time.
[TrialEmulation](https://arxiv.org/abs/2402.12083) defaults to linear
and quadratic terms for trial number and follow-up visit within trial
(Su et al. 2024, pp. 16-17).

In pooled models with a common treatment coefficient, trial terms adjust
for differences in event rates across trials. Both Danaei and
TrialEmulation index follow-up by interval.

Danaei et al. (2013, p. 79) used inverse probability weights to account
for selection from artificial censoring. Their treatment model included
baseline calendar year and “calendar month of follow-up and its squared
term”.

Su et al. (2024, pp. 6-7) discuss adjustment after equation 3.
Covariates in the numerator of stabilised weights “must be included as
covariates in the marginal structural model”. This allows stabilisation
without changing the estimand. See [the axes used by
swereg](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#which-axes-enter-each-model).

### Outcome models

Hernan et al. (2008) used Cox models and weighted pooled logistic
regression. Danaei et al. (2013) used pooled logistic regression. swereg
estimates [weighted
risks](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#weighted-risks)
directly. See
[inference](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#inference)
for resampling persons and [number needed to
treat](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#number-needed-to-treat)
for the distinction from Altman (1998).

## TARGET checklist

`TTEEnrollment` and `TTEPlan` implement [sequential
trials](https://papadopoulos-lab.github.io/swereg/articles/tte-choice.html#sequential-trials).
The design and analysis articles follow TARGET items 6 and 7.
`plan$print_target_checklist()` maps the 21 items to the configuration
and identifies what the authors need to report manually.

- Specify the [causal
  contrasts](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#causal-contrasts),
  [assumptions](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#identifying-assumptions)
  and
  [subgroups](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#heterogeneity-and-subgroups).
- Check [deviation at time
  zero](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#deviation-at-time-zero),
  [truncation](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#truncation)
  and [missing
  data](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#missing-data).
- Report [baseline
  characteristics](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#baseline-characteristics),
  [protocol
  adherence](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#protocol-adherence),
  the [minimum-events
  rule](https://papadopoulos-lab.github.io/swereg/articles/tte-reporting.html#minimum-events-rule)
  and [negative control
  exposures](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#negative-control-exposures).
- Describe
  [limitations](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html#limitations)
  and
  [software](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#software).
  See [manuscript methods and
  SAP](https://papadopoulos-lab.github.io/swereg/articles/tte-methods-sap.md)
  for study-specific additions.

## What is not implemented

| Method | Reason |
|:---|:---|
| As-treated analysis (time-varying IPW) | Requires a different model for time-varying treatment weights. |
| Log-binomial models (risk ratios) | Caniglia (2023) uses these for pregnancy outcomes. Users can fit these externally on `$extract()` data. |
| Baseline-conditional IPCW stabilisation | Would require the baseline covariates in the outcome model, which has none here. The row-level numerator models carry the follow-up-time term and no confounders. |

## Cross-package validation matrix

swereg and TrialEmulation estimate the marginal risk difference (RD) in
the same simulated data at each horizon $`h`$. The RD is intervention
risk minus comparator risk. Error is estimate minus truth. Bias is mean
error across data sets.

See the [simulation
design](https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#simulation-design)
and [scenario
definitions](https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#enrollment-scenarios).
Table 1 gives each estimate, its error against the exact RD and the
difference between packages. TE denotes TrialEmulation.

| Scenario | Estimand | h | True RD | swereg \[95% CI\] | TrialEmulation \[95% CI\] | swereg error | TE error | swereg - TE |
|:---|:---|---:|---:|---:|---:|---:|---:|---:|
| s1 | pp | 5 | -0.0665 | -0.0637 \[-0.0718, -0.0555\] | -0.0616 \[-0.0690, -0.0529\] | +0.0028 | +0.0049 | -0.0021 |
| s1 | pp | 10 | -0.1190 | -0.1207 \[-0.1332, -0.1084\] | -0.1198 \[-0.1297, -0.1103\] | -0.0016 | -0.0008 | -0.0009 |
| s1 | pp | 20 | -0.1910 | -0.2001 \[-0.2146, -0.1838\] | -0.2000 \[-0.2168, -0.1842\] | -0.0091 | -0.0090 | -0.0001 |
| s1 | itt | 5 | -0.0598 | -0.0564 \[-0.0637, -0.0485\] | -0.0548 \[-0.0621, -0.0465\] | +0.0034 | +0.0049 | -0.0015 |
| s1 | itt | 10 | -0.0943 | -0.0947 \[-0.1052, -0.0836\] | -0.0929 \[-0.1022, -0.0836\] | -0.0004 | +0.0014 | -0.0018 |
| s1 | itt | 20 | -0.1209 | -0.1304 \[-0.1416, -0.1162\] | -0.1304 \[-0.1434, -0.1178\] | -0.0096 | -0.0095 | -0.0000 |
| s2 | pp | 5 | -0.0697 | -0.0706 \[-0.0820, -0.0622\] | -0.0688 \[-0.0770, -0.0598\] | -0.0009 | +0.0009 | -0.0019 |
| s2 | pp | 10 | -0.1219 | -0.1240 \[-0.1379, -0.1096\] | -0.1222 \[-0.1345, -0.1104\] | -0.0021 | -0.0004 | -0.0018 |
| s2 | pp | 20 | -0.1881 | -0.1715 \[-0.1949, -0.1467\] | -0.1728 \[-0.1947, -0.1476\] | +0.0166 | +0.0153 | +0.0013 |
| s2 | itt | 5 | -0.0615 | -0.0616 \[-0.0731, -0.0541\] | -0.0594 \[-0.0674, -0.0509\] | -0.0001 | +0.0021 | -0.0022 |
| s2 | itt | 10 | -0.0938 | -0.0984 \[-0.1116, -0.0863\] | -0.0934 \[-0.1042, -0.0828\] | -0.0046 | +0.0004 | -0.0050 |
| s2 | itt | 20 | -0.1151 | -0.1087 \[-0.1269, -0.0885\] | -0.1084 \[-0.1279, -0.0875\] | +0.0064 | +0.0067 | -0.0003 |
| s3 | pp | 5 | -0.0697 | -0.0692 \[-0.0829, -0.0601\] | -0.0686 \[-0.0774, -0.0593\] | +0.0005 | +0.0011 | -0.0006 |
| s3 | pp | 10 | -0.1219 | -0.1197 \[-0.1402, -0.1032\] | -0.1216 \[-0.1357, -0.1079\] | +0.0022 | +0.0002 | +0.0019 |
| s3 | pp | 20 | -0.1881 | -0.1557 \[-0.1857, -0.1214\] | -0.1825 \[-0.2085, -0.1516\] | +0.0324 | +0.0056 | +0.0268 |
| s3 | itt | 5 | -0.0615 | -0.0599 \[-0.0704, -0.0514\] | -0.0601 \[-0.0686, -0.0512\] | +0.0016 | +0.0014 | +0.0002 |
| s3 | itt | 10 | -0.0938 | -0.0989 \[-0.1132, -0.0889\] | -0.0961 \[-0.1085, -0.0837\] | -0.0051 | -0.0023 | -0.0028 |
| s3 | itt | 20 | -0.1151 | -0.1143 \[-0.1322, -0.0959\] | -0.1263 \[-0.1501, -0.1001\] | +0.0008 | -0.0111 | +0.0119 |

Table 1. RD at seed 2026 by interval, 20,000 people per scenario. swereg
uses truncated weights.

We predicted that all 36 intervals would cover the exact RD. This failed
for one, and 35 covered it. The swereg PP interval in s3 missed at 20
intervals. Its lower bound was -0.1857 and the truth was -0.1881.

The s3 ITT errors at 5, 10 and 20 intervals were +0.0016, -0.0051,
+0.0008 for swereg. TrialEmulation gave +0.0014, -0.0023, -0.0111. We
predicted that both estimates would fall below the truth. This failed at
5 and 20 intervals and held at 10.

### Marginal risks and baseline adjustment

swereg weights observations to estimate marginal risks. TrialEmulation
fits a pooled logistic model with the baseline covariate and treatment
interactions with linear and quadratic follow-up time. The comparison
uses its predictions of cumulative incidence for both assignments,
standardised over the baseline cohort. The difference between those
risks targets the same marginal RD. For PP, swereg uses censoring
weights and the comparison fit adjusts for the baseline covariate
without loss weights.

In s1, the larger absolute difference between packages at 5, 10 and 20
intervals was +0.0021, +0.0018, +0.0001, respectively. We predicted that
both would be below 0.001. This failed at 5 and 10 intervals and held at
20. We also predicted that each ITT difference in s2 and s3 would be
smaller than each PP difference. This failed at each horizon. The
largest ITT difference was +0.0022, +0.0050, +0.0119 and the smallest PP
difference +0.0006, +0.0018, +0.0013. Table 1 gives the error against
the exact RD for each fit.

### Repeated comparisons

Repeating the comparison on 20 independent data sets per scenario
reduces the SE of the mean by a factor of $`\sqrt{20}`$.

| Scenario | Estimand | h | Data sets | True RD | Truncated | Untruncated | TrialEmulation | Mean absolute gap |
|:---|:---|---:|---:|---:|---:|---:|---:|---:|
| s1 | pp | 5 | 20 | -0.0665 | +0.0001 (0.0009) | +0.0001 (0.0009) | -0.0002 (0.0008) | 0.0018 |
| s1 | pp | 10 | 20 | -0.1190 | +0.0001 (0.0012) | +0.0001 (0.0012) | -0.0005 (0.0010) | 0.0021 |
| s1 | pp | 20 | 20 | -0.1910 | -0.0013 (0.0017) | -0.0013 (0.0017) | -0.0013 (0.0017) | 0.0001 |
| s1 | itt | 5 | 20 | -0.0598 | +0.0001 (0.0008) | +0.0001 (0.0008) | -0.0002 (0.0008) | 0.0018 |
| s1 | itt | 10 | 20 | -0.0943 | +0.0001 (0.0011) | +0.0001 (0.0011) | -0.0005 (0.0009) | 0.0020 |
| s1 | itt | 20 | 20 | -0.1209 | -0.0006 (0.0014) | -0.0006 (0.0014) | -0.0006 (0.0014) | 0.0000 |
| s2 | pp | 5 | 20 | -0.0697 | +0.0026 (0.0012) | +0.0019 (0.0013) | +0.0007 (0.0014) | 0.0026 |
| s2 | pp | 10 | 20 | -0.1219 | +0.0028 (0.0021) | +0.0007 (0.0022) | +0.0012 (0.0019) | 0.0027 |
| s2 | pp | 20 | 20 | -0.1881 | +0.0097 (0.0028) | +0.0036 (0.0028) | +0.0028 (0.0028) | 0.0069 |
| s2 | itt | 5 | 20 | -0.0615 | +0.0024 (0.0012) | +0.0016 (0.0012) | +0.0016 (0.0014) | 0.0017 |
| s2 | itt | 10 | 20 | -0.0938 | +0.0021 (0.0021) | +0.0009 (0.0021) | +0.0019 (0.0019) | 0.0019 |
| s2 | itt | 20 | 20 | -0.1151 | +0.0048 (0.0020) | +0.0029 (0.0020) | +0.0021 (0.0022) | 0.0028 |
| s3 | pp | 5 | 20 | -0.0697 | +0.0045 (0.0014) | +0.0016 (0.0019) | +0.0010 (0.0014) | 0.0038 |
| s3 | pp | 10 | 20 | -0.1219 | +0.0118 (0.0020) | +0.0112 (0.0040) | +0.0014 (0.0018) | 0.0104 |
| s3 | pp | 20 | 20 | -0.1881 | +0.0247 (0.0032) | +0.0170 (0.0084) | +0.0017 (0.0031) | 0.0229 |
| s3 | itt | 5 | 20 | -0.0615 | +0.0046 (0.0012) | +0.0040 (0.0013) | +0.0011 (0.0014) | 0.0035 |
| s3 | itt | 10 | 20 | -0.0938 | +0.0058 (0.0017) | +0.0049 (0.0017) | -0.0009 (0.0018) | 0.0068 |
| s3 | itt | 20 | 20 | -0.1151 | +0.0030 (0.0020) | +0.0015 (0.0021) | -0.0078 (0.0025) | 0.0108 |

Table 2. RD bias (Monte Carlo SE) at each interval h. The gap compares
primary swereg with TrialEmulation. Each data set has 20,000 people.

In Table 2, the standard deviation (SD) of the primary swereg estimates
ranged from 0.0036 to 0.0142 across scenarios, estimands and horizons.
The Monte Carlo standard error (SE) equals the SD of the errors divided
by the square root of the replicate count.

![Figure 1. RD errors at 20 intervals in s1 and s2. Faint points show
individual errors, solid points show bias with 95% Monte Carlo
intervals. Each scenario uses 20 data sets of 20,000
people.](tte-comparison_files/figure-html/unnamed-chunk-8-1.png)

Figure 1. RD errors at 20 intervals in s1 and s2. Faint points show
individual errors, solid points show bias with 95% Monte Carlo
intervals. Each scenario uses 20 data sets of 20,000 people.

Figure 2 includes six [variants of
s3](https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#truncation-bias-and-spread).

![Figure 2. RD errors at 20 intervals in s3 and variants of s3. Points
and intervals follow Figure 1. Each variant uses ten data sets of 20,000
people.](tte-comparison_files/figure-html/unnamed-chunk-10-1.png)

Figure 2. RD errors at 20 intervals in s3 and variants of s3. Points and
intervals follow Figure 1. Each variant uses ten data sets of 20,000
people.

Across Table 2, the largest Monte Carlo SE was 0.0084. We predicted that
every mean in s1 and s2 would lie within 3.5 SE of the truth. This
failed for one. The s2 truncated PP bias at 20 intervals was +0.0097, or
3.506 SE.

In s3, the truncated PP biases at 5, 10 and 20 intervals were 3.313,
5.865, 7.795 SE. We predicted that all three would exceed 3.5 SE. This
failed at five intervals. Untruncated swereg and TrialEmulation stayed
within that limit.

Under informative loss, people at high risk who remain under observation
can carry large censoring weights. Truncation limits how much they can
represent those who left. At 20 intervals it increased the s3 PP mean by
+0.0077.
[Validation](https://papadopoulos-lab.github.io/swereg/articles/tte-validation.html#risk-differences-against-exact-truths)
compares both weights in s2, s3 and s4.

The s3 ITT biases at 5, 10 and 20 intervals were +0.0046, +0.0058,
+0.0030 with truncation and +0.0040, +0.0049, +0.0015 without it.
TrialEmulation gave +0.0011, -0.0009, -0.0078. The limit without loss
weights differed from the truth by +0.0025, +0.0042, +0.0003. Each mean
was within 3.5 Monte Carlo SE of that limit. These data sets do not
distinguish agreement with the limit from recovery of the target at
every horizon.

## Treatment-confounder feedback across packages

The simulation adapts [Keogh et al. (2023, scenario
1)](https://doi.org/10.1002/sim.9718). Treatment lowers the next value
of a confounder. The comparison uses one interval per visit.
TrialEmulation fits a pooled logistic model. Keogh et al. used
continuous time and additive hazards.

Across 1,000 data sets of 5,000 people, four packages estimated the PP
RD at visit 5. The target population varies by package. TrialEmulation
uses everyone at the first visit. SEQTaRget follows each enrolled
person-trial for five intervals. swereg and TTE pool person-trials for
as long as each trial runs. The combined SE includes uncertainty in the
simulated reference risk difference.

With untruncated weights, each package mean fell within three combined
SE of its target. The swereg mean was -0.1348 against a target of
-0.1366. The truncated mean was -0.1314, more than three combined SE
above that target.
