## Study population

<!-- document one_comparison:
The study compared `[intervention]` with `[comparator]`. Before any eligibility criterion was applied, the data included `[persons_first]` persons and `[trials_first]` person-trials. After all criteria had been applied, and before comparators were sampled, `[persons_last]` persons and `[trials_last]` person-trials remained. In the intervention arm, `[intervention_eligible]` person-trials were eligible and `[intervention_enrolled]` were enrolled. In the comparator arm, `[comparator_eligible]` were eligible and `[comparator_enrolled]` were enrolled after sampling.
-->

<!-- document several_comparisons:
The study had `[n_comparisons]` comparisons. The table below gives the number of persons and person-trials in each of them, before any eligibility criterion was applied and after all criteria had been applied. The second count was made before comparators were sampled.

| Comparison | Persons, before criteria | Person-trials, before criteria | Persons, after criteria | Person-trials, after criteria |
|---|---:|---:|---:|---:|
`[persons_table]`

The number of eligible person-trials in each arm, and the number enrolled after comparators had been sampled, were as follows.

| Comparison | Arm | Eligible person-trials | Enrolled person-trials |
|---|---|---:|---:|
`[arm_table]`
-->

The flow diagrams show the number of persons and person-trials that remained after each eligibility criterion, and the balance plots show the standardised mean differences between the arms before and after weighting. Baseline characteristics are given in Table 1. `[baseline]`

## Incidence rate ratios and risk differences

The primary result was `[primary]`.

Numbers of events and person-years were weighted with the truncated inverse probability weights, and numbers of events are therefore given to one decimal. Rates are given per `[denominator]` person-years, and risk differences per `[denominator]` persons at the end of follow-up, as the risk in the intervention arm minus the risk in the comparator arm. Death without the outcome was a competing event, so a risk difference is a total effect, which includes an effect through death. All intervals are two-sided `[conf_level]`% confidence intervals (CIs).

For each comparison, the per-protocol incidence rate ratios (IRRs) are described by outcome. The table that follows gives the IRRs, risk differences and numbers needed to treat (NNTs) of the per-protocol and intention-to-treat analyses. An NNT was reported only if the CI of the risk difference excluded zero. NNTB and NNTH are defined in the Methods.<!-- document marked: Estimates that were withheld under the minimum-events rule are marked NE.-->

`[estimates]`

## Sensitivity analysis with untruncated weights

The per-protocol and intention-to-treat analyses were repeated with untruncated weights. The estimates are given in the table<!-- document several_comparisons:s--> below.

`[sensitivity]`

<!-- document subgroups:
## Subgroups

IRRs were estimated within the levels of `[subgroup_names]`, with truncated weights. The P value of the interaction test is given on the first line of each subgroup. For subgroups with two levels, the same line gives the ratio of the IRR in the second level to the IRR in the first.

`[subgroup_tables]`
-->

## Estimates that were not reported

<!-- document exempt:
`[exempt_list]`
-->

<!-- document withheld:
The estimates below did not meet the minimum-events rule and were withheld. For each of them, this applies to the IRR, the risk difference and the NNT, with truncated and with untruncated weights. The longest reportable horizon is the longest horizon at which the estimate met the rule for that comparison and outcome.

`[withheld_list]`
-->

<!-- document subgroups_follow:
The subgroup estimates of these analyses were also withheld.
-->

<!-- document levels_withheld:
The minimum-events rule was also applied to each level of a subgroup, and the subgroup estimates below were withheld.

`[level_list]`
-->

<!-- document none_withheld:
No estimates were withheld because of the minimum-events rule.
-->

<!-- document rule_off:
The minimum number of expected events per arm in each year of follow-up was set to 0, so no estimates were withheld.
-->

<!-- document not_computed:
The results below were not computed. The recorded reason is given for each.

`[not_computed_list]`
-->
