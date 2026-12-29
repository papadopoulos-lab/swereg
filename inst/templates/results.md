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

## Risk differences and risk ratios

The primary result was `[primary]`.

Event counts were unweighted. Each person-trial contributed at most one observed event. Person-years and rates used the truncated inverse probability weights. Rates divided weighted events by weighted person-years. Rates are given per `[denominator]` person-years, and risk differences per `[denominator]` persons at the end of follow-up, as <!-- use risk_difference --> <!-- use death_event -->, so a risk difference is a <!-- use through_death -->. All intervals are two-sided `[conf_level]`% confidence intervals (CIs).

The text gives per-protocol event counts and rates by outcome. The table gives risk differences, risk ratios and numbers needed to treat (NNTs) for both analyses. An NNT was reported only if the CI of the risk difference excluded zero. NNTB and NNTH are defined in the Methods.<!-- document marked: Estimates that were withheld under the minimum-events rule are marked NE.-->

`[estimates]`

## Sensitivity analysis with untruncated weights

The per-protocol and intention-to-treat analyses were repeated with untruncated weights. The estimates are given in the table<!-- document several_comparisons:s--> below.

`[sensitivity]`

<!-- document subgroups:
## Subgroups

The table gives risk differences per `[denominator]` persons and risk ratios within the levels of `[subgroup_names]`, with truncated weights.

`[subgroup_tables]`
-->

## Estimates that were not reported

<!-- document exempt:
`[exempt_list]`
-->

<!-- document withheld:
The estimates below did not meet the minimum-events rule and were withheld. For each of them, this applies to the risk difference, the risk ratio and the NNT, with truncated and with untruncated weights. <!-- use longest_horizon -->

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
<!-- use none_withheld --> because of the minimum-events rule.
-->

<!-- document rule_off:
<!-- use rule_off -->
-->

<!-- document not_computed:
The results below were not computed. The recorded reason is given for each.

`[not_computed_list]`
-->
