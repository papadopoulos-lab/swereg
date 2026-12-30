<!-- document always:
## Data sources

`[background]`

`[question]`

Primary result. `[primary]`.

`[roles]`
-->

<!-- document feasibility:No effect was estimated.-->

<!-- use trial_design --> <!-- begin article --><!-- end article --><!-- document always:`[data_sources]`-->

<!-- document several_comparisons:
<!-- use comparisons -->

`[comparison_list]`
-->

## Design

<!-- use eligibility -->

<!-- document inclusion:
<!-- use inclusion -->

`[inclusion_list]`
-->

<!-- document exclusion:
<!-- use exclusion -->

`[exclusion_list]`
-->

<!-- use washout -->

<!-- document look_back_list:
<!-- use look_back -->

`[look_back_list]`
-->

<!-- document other_washouts:
`[other_washout_list]`
-->

<!-- use assignment -->

<!-- document one_comparison:
Persons (person-trials) before/after screening: `[persons_first]` (`[trials_first]`)/`[persons_last]` (`[trials_last]`).
-->

<!-- document several_comparisons:
| Comparison | Persons, before criteria | Person-trials, before criteria | Persons, after criteria | Person-trials, after criteria |
|---|---:|---:|---:|---:|
`[persons_table]`
-->

<!-- use comparator_draw -->

<!-- document several_ratios:
<!-- use sampling_ratio -->

`[ratio_list]`
-->

<!-- document one_comparison:
Eligible/enrolled person-trials: intervention `[intervention_eligible]`/`[intervention_enrolled]`, comparator `[comparator_eligible]`/`[comparator_enrolled]`.
-->

<!-- document several_comparisons:
| Comparison | Arm | Eligible person-trials | Enrolled person-trials |
|---|---|---:|---:|
`[arm_table]`
-->

## Follow-up

<!-- use time_zero -->

<!-- document always:
<!-- use outcomes -->

`[outcome_list]`
-->

<!-- use outcome_codes -->

<!-- use follow_up --> <!-- use competing_death -->

<!-- document horizon_list:
<!-- use horizons -->

`[horizon_list]`
-->

<!-- use deviation -->

<!-- document tolerance_list:
<!-- use tolerance -->

`[tolerance_list]`
-->

## Assumptions

<!-- use estimands -->

<!-- use effects -->

<!-- use identification --> <!-- use independent_loss --> <!-- use identification_pp --> <!-- use continued_adherence -->

## Analysis

<!-- document confounders:
<!-- use confounders -->

`[confounder_list]`
-->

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

<!-- use treatment_weights --><!-- use treatment_fit --> <!-- use standardisation -->

<!-- use censoring_weights --> <!-- use confounder_change --> <!-- use discrete_time --> <!-- use time_zero_model -->

<!-- use truncation --> <!-- use percentiles --> <!-- use balance -->

<!-- use calendar_time --> <!-- use trial_term --> <!-- use trial_fallback -->

<!-- document always:Two-sided `[conf_level]`% intervals omit multiplicity adjustment.-->

<!-- use risk -->

<!-- use nnt -->

<!-- use minimum_events --><!-- begin part_year --> <!-- use part_year --><!-- end part_year --> <!-- use rule_estimands --> <!-- use observed_events --><!-- end rule --><!-- document rule_off:<!-- use rule_off -->-->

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
Minimum-events rule. <!-- use none_withheld -->.
-->

<!-- document subgroups_withheld:
<!-- use rule_levels -->
-->

<!-- use imputation --><!-- begin subgroups --> <!-- use effect_modification -->.

<!-- use subgroup_risk -->. <!-- use subgroup_test --> <!-- use subgroup_ratio --><!-- end subgroups --><!-- begin subgroups_withheld --> <!-- use subgroup_rule --><!-- end subgroups_withheld -->

## Sensitivity analyses

<!-- use sensitivity -->

## Negative controls

<!-- begin controls --><!-- use negative_control --><!-- end controls --><!-- document no_controls:No negative controls.-->

## Software

<!-- use software -->

<!-- references -->

- Hernán MA, Alonso A, Logan R, Grodstein F, Michels KB, Willett WC, Manson JE, Robins JM. Observational studies analyzed like randomized experiments: an application to postmenopausal hormone therapy and coronary heart disease. *Epidemiology* 2008;19(6):766–779. DOI 10.1097/EDE.0b013e3181875e61.
- Hernán MA, Robins JM. Using big data to emulate a target trial when a randomized trial is not available. *Am J Epidemiol* 2016;183(8):758–764. DOI 10.1093/aje/kwv254.
- Danaei G, García Rodríguez LA, Cantero OF, Logan R, Hernán MA. Observational data for comparative effectiveness research: an emulation of randomised trials of statins and primary prevention of coronary heart disease. *Stat Methods Med Res* 2013;22(1):70–96. DOI 10.1177/0962280211403603.
- Cole SR, Hernán MA. Constructing inverse probability weights for marginal structural models. *Am J Epidemiol* 2008;168(6):656–664. DOI 10.1093/aje/kwn164.
- Altman DG. Confidence intervals for the number needed to treat. *BMJ* 1998;317(7168):1309–1312. DOI 10.1136/bmj.317.7168.1309.
- Caniglia EC, Zash R, Fennell C, et al. Emulating target trials to avoid immortal time bias: an application to antibiotic initiation and preterm delivery. *Epidemiology* 2023;34(3):430–438. DOI 10.1097/EDE.0000000000001601.
- Cashin AG, Hansford HJ, Hernán MA, et al. Transparent Reporting of Observational Studies Emulating a Target Trial: the TARGET Statement. *JAMA* 2025;334(12):1084–1093. DOI 10.1001/jama.2025.13350. Also *BMJ* 2025;390:e087179.
- Su L, Rezvani R, Seaman SR, Starr C, Gravestock I. TrialEmulation: An R Package to Emulate Target Trials for Causal Analysis of Observational Time-to-event Data. arXiv:2402.12083, 2024.
- Gamble C, Krishan A, Stocken D, et al. Guidelines for the content of statistical analysis plans in clinical trials. *JAMA* 2017;318(23):2337–2343. DOI 10.1001/jama.2017.18556.
- Hiemstra B, Keus F, Wetterslev J, Gluud C, van der Horst ICC. DEBATE-statistical analysis plans for observational studies. *BMC Med Res Methodol* 2019;19:233. DOI 10.1186/s12874-019-0879-5.
