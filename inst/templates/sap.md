## Title

`[title]`

## Registration

`[registration]`

## Background and objectives

`[background]`

`[question]`

Primary result. `[primary]`.

`[roles]`

## Data sources

`[data_sources]`

`[variables]`

<!-- document exposure:
## Exposure classification

`[exposure]`
-->

## Target trial protocol

<!-- use trial_design -->

<!-- document several_comparisons:
<!-- use comparisons -->

`[comparison_list]`
-->

<!-- use protocol -->

## Eligibility criteria and treatment strategies

<!-- use eligibility -->

<!-- document rare_rule:
<!-- use rare_criterion -->
-->

<!-- document rare_excluded_one:
<!-- use rare_excluded -->-->
<!-- document rare_excluded_several:
<!-- use rare_excluded_many -->-->

<!-- document rare_excluded:
`[excluded_list]`
-->

<!-- document rare_none_one:
<!-- use rare_kept -->

`[kept_list]`
-->

<!-- document rare_none_several:
<!-- use rare_kept_many -->

`[kept_list]`
-->

<!-- use washout -->

<!-- document look_back_list:
<!-- use look_back -->

`[look_back_list]`
-->

<!-- document other_washouts:
`[other_washout_list]`
-->

`[matrix]`

## Assignment

<!-- use assignment -->

<!-- use comparator_draw -->

<!-- document several_ratios:
<!-- use sampling_ratio -->

`[ratio_list]`
-->

## Flow of persons and person-trials

Each step counts persons once and person-trials by arm. Before screening, the comparator count includes person-trials without an intervention week.

`[flow_tables]`

Eligible counts precede the comparator draw. Enrolled counts follow it.

| Comparison | Arm | Eligible person-trials | Enrolled person-trials |
|---|---|---:|---:|
`[arm_table]`

## Follow-up

<!-- use time_zero -->

<!-- use follow_up -->

<!-- document horizon_list:
<!-- use horizons -->

`[horizon_list]`
-->

<!-- use deviation -->

<!-- document tolerance_list:
<!-- use tolerance -->

`[tolerance_list]`
-->

<!-- use follow_up_intervals -->

## Outcomes

<!-- use outcomes -->

`[outcome_list]`

<!-- use outcome_codes -->

<!-- document primary_outcome:
The primary outcome is `[primary_outcome]`.
-->

<!-- use first_occurrence --> <!-- use competing_death -->

## Causal contrasts and identifying assumptions

<!-- use estimands -->

<!-- use effects -->

<!-- use identification --> <!-- use independent_loss --> <!-- use identification_pp --> <!-- use continued_adherence -->

<!-- use adherence -->

## Weights

<!-- use treatment_weights --><!-- use treatment_fit --> <!-- use standardisation -->

<!-- use censoring_weights --> <!-- use confounder_change --> <!-- use discrete_time --> <!-- use time_zero_model -->

<!-- use combined_weights --> <!-- use truncation --> <!-- use percentiles -->

<!-- use balance -->

## Models

<!-- use time_terms -->

<!-- use knots --> <!-- use trial_fallback -->

<!-- use calendar_time -->

<!-- use risk -->

<!-- use nnt -->

## Minimum-events rule

<!-- use minimum_events --> <!-- use rule_estimands --> <!-- use observed_events --><!-- document part_year: <!-- use part_year -->--><!-- end rule -->

<!-- document rule_off:
<!-- use rule_off -->
-->

<!-- document exempt:
`[exempt_list]`
-->

<!-- document withheld:
<!-- use withheld -->

`[withheld_list]`
-->

<!-- document not_reported:
`[not_reported_list]`
-->

<!-- document none_withheld:
<!-- use none_withheld -->.
-->

<!-- document subgroups_withheld:
<!-- use rule_levels -->
-->

## Estimation framework, confidence level and multiplicity

<!-- use confidence -->

## Missing data

<!-- use imputation --> <!-- use missing_values -->

## Subgroups

<!-- document subgroups:
<!-- use effect_modification --> for the per-protocol and intention-to-treat analyses. <!-- use missing_subgroup -->

<!-- use subgroup_risk -->, for both analyses. <!-- use subgroup_test --> <!-- use subgroup_resampling --> <!-- use subgroup_ratio -->
-->

<!-- document subgroups_withheld:
<!-- use subgroup_rule -->
-->

<!-- document no_subgroups:
<!-- use no_subgroups -->
-->

## Sensitivity analyses

<!-- use sensitivity -->

## Negative control exposures

<!-- begin controls --><!-- use negative_control --><!-- end controls --><!-- document no_controls:No negative controls.-->

## Software

<!-- use software --> See the swereg articles [Weights](https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html) and [Risks](https://papadopoulos-lab.github.io/swereg/articles/tte-risks.html).
