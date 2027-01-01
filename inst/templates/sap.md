## Title

`[title]`

## Registration

`[registration]`

## Background and objectives

`[background]`

`[question]`

`[primary]`

<!-- document omissions:
`[omissions]`
-->

## Data sources

`[data_sources]`

`[variables]`

<!-- document exposure:
## Exposure classification

`[exposure]`
-->

## Target trial protocol

<!-- use trial_design -->

<!-- document mixed:
<!-- use design_names -->
-->

<!-- document several_comparisons:
<!-- use comparisons -->

`[comparison_list]`
-->

<!-- document ccw:
<!-- use ccw_design -->

`[ccw_arm_list]`
-->

<!-- begin sequential -->
<!-- use protocol -->
<!-- end sequential -->

<!-- document ccw:
<!-- use ccw_protocol -->
-->

## Eligibility criteria and treatment strategies

<!-- use eligibility -->

<!-- document rare_rule:
<!-- use rare_criterion -->
-->

<!-- document rare_excluded:
<!-- use rare_excluded -->

`[excluded_list]`
-->

<!-- document rare_none:
<!-- use rare_kept -->

`[kept_list]`
-->

<!-- use washout -->

<!-- document other_washouts:
`[other_washout_list]`
-->

`[matrix]`

## Assignment

<!-- use assignment -->

<!-- document ccw:
<!-- use ccw_clones -->
-->

<!-- use comparator_draw --> <!-- use no_matches -->.

## Flow of persons and person-trials

Each step counts persons once. In the first step, the comparator column also counts people on neither treatment.

`[flow_tables]`

| Comparison | Arm | Eligible person-trials, before the comparator draw | Enrolled person-trials, after the draw |
|---|---|---:|---:|
`[arm_table]`

## Follow-up

<!-- use time_zero --> <!-- use immortal_time -->.

<!-- use follow_up --> <!-- use loss_week -->

<!-- begin sequential --><!-- use deviation --><!-- end sequential -->

<!-- document ccw:
<!-- use ccw_deviation -->
-->

<!-- document ccw_same:
<!-- use ccw_same_strategy -->
-->

<!-- document settings:
`[settings]`
-->

<!-- begin sequential --><!-- use follow_up_intervals --><!-- end sequential -->

## Outcomes

<!-- use outcomes -->

`[outcome_list]`

<!-- document outcome_codes:The table of study variables gives the codes. --><!-- use outcome_codes -->

<!-- document primary_outcome:
The primary outcome is `[primary_outcome]`.
-->

<!-- use first_occurrence --> <!-- use competing_death -->

## Causal contrasts and identifying assumptions

<!-- begin sequential --><!-- use effects --><!-- end sequential -->

<!-- document ccw:
<!-- use ccw_estimand --> <!-- use ccw_effects -->
-->

<!-- document ccw_durations:
<!-- use ccw_secondary -->
-->

<!-- begin sequential --><!-- use identification --> <!-- use independent_loss --> <!-- use identification_pp --> <!-- use continued_adherence --><!-- end sequential -->

<!-- document ccw:
<!-- use ccw_identification -->
-->

<!-- document ccw_late:
<!-- use ccw_late --> <!-- use ccw_second -->
-->

<!-- document ccw_second_same:
<!-- use ccw_second_same -->
-->

<!-- begin sequential --><!-- use adherence --><!-- end sequential -->

## Weights

<!-- use treatment_weights --><!-- use treatment_fit --> <!-- use standardisation -->

<!-- begin sequential --><!-- use censoring_weights --> <!-- use censoring_sets --> <!-- use confounder_change --> <!-- use discrete_time --> <!-- use time_zero_model --><!-- end sequential -->

<!-- document ccw:
<!-- use ccw_weights -->
-->

<!-- document ccw:
<!-- use ccw_models --> <!-- use ccw_model_details -->
-->

<!-- begin sequential --><!-- use truncation --><!-- end sequential -->

<!-- document ccw:
<!-- use ccw_truncation -->
-->

<!-- use balance -->

## Models

<!-- use time_terms -->

<!-- document ccw:
<!-- use ccw_time_terms -->
-->

<!-- use risk -->

<!-- document ccw:
<!-- use ccw_bootstrap -->
-->

<!-- use nnt -->

## Minimum-events rule

<!-- use minimum_events --> <!-- use rule_estimands --> <!-- use observed_events --><!-- document part_year: <!-- use part_year -->--><!-- end rule -->

<!-- document ccw_rule:
<!-- use ccw_rule -->
-->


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
<!-- use none_withheld_overall -->.
-->

## Estimation framework, confidence level and multiplicity

<!-- use confidence -->

## Missing data

<!-- use imputation --> <!-- use missing_values -->

## Subgroups

<!-- document subgroups:
<!-- use subgroup_risk -->. <!-- use subgroup_test --> <!-- use subgroup_ratio --> <!-- use missing_subgroup -->
-->

<!-- document subgroups_withheld:
<!-- use subgroup_rule -->
-->

<!-- document no_subgroups:
<!-- use no_subgroups -->
-->

<!-- document ccw_no_subgroups:
<!-- use ccw_no_subgroups -->
-->

## Sensitivity analyses

<!-- use sensitivity -->

## Negative control exposures

<!-- begin controls --><!-- use negative_control --><!-- end controls --><!-- document no_controls:The study has no negative control.-->

## Software

<!-- use software --> <!-- use methods_articles -->

<!-- document ccw:
<!-- use ccw_coverage -->
-->
