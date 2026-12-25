# The ETT table, print() output and OSF text of swereg 27.3.1 (13556d35)
# for the spec of test (c) in test-follow-up-only-enrollments.R: follow-ups
# 52 and 104 weeks, two outcomes, enrollments "01" and "02", no
# only_enrollments. Measured by running that version with pkgload::load_all().
# `print` is the whole print() output, measured with
# `plan$created_at <- as.POSIXct("2026-10-30 12:00:00", tz = "UTC")`, so
# the "Created:" line is fixed. The test sets the same value. `osf` holds
# "<version>" where the text names the package version, and the test puts
# the running version back before it compares. Later
# versions reworded the OSF text, wrote its lists with hyphens, and named the
# administrative end. An exclusion criterion whose name starts with "No " is
# printed under inclusion. `osf` has that present wording.

OE_2731 <- list(
  ett = structure(
    list(
      enrollment_id = c("01", "01", "01", "01", "02", "02", "02", "02"),
      ett_id = c(
        "ETT00001",
        "ETT00002",
        "ETT00003",
        "ETT00004",
        "ETT00005",
        "ETT00006",
        "ETT00007",
        "ETT00008"
      ),
      age_group = c(
        "40_80",
        "40_80",
        "40_80",
        "40_80",
        "40_55",
        "40_55",
        "40_55",
        "40_55"
      ),
      age_min = c(40, 40, 40, 40, 40, 40, 40, 40),
      age_max = c(80, 80, 80, 80, 55, 55, 55, 55),
      follow_up = c(52L, 104L, 52L, 104L, 52L, 104L, 52L, 104L),
      outcome_var = c(
        "osd_a",
        "osd_a",
        "osd_b",
        "osd_b",
        "osd_a",
        "osd_a",
        "osd_b",
        "osd_b"
      ),
      outcome_name = c(
        "Outcome A",
        "Outcome A",
        "Outcome B",
        "Outcome B",
        "Outcome A",
        "Outcome A",
        "Outcome B",
        "Outcome B"
      ),
      outcome_description = c("a", "a", "b", "b", "a", "a", "b", "b"),
      outcome_role = c(
        NA_character_,
        NA_character_,
        NA_character_,
        NA_character_,
        NA_character_,
        NA_character_,
        NA_character_,
        NA_character_
      ),
      description = c(
        "ETT00001: Outcome A (01, 52w, age 40-80)",
        "ETT00002: Outcome A (01, 104w, age 40-80)",
        "ETT00003: Outcome B (01, 52w, age 40-80)",
        "ETT00004: Outcome B (01, 104w, age 40-80)",
        "ETT00005: Outcome A (02, 52w, age 40-55)",
        "ETT00006: Outcome A (02, 104w, age 40-55)",
        "ETT00007: Outcome B (02, 52w, age 40-55)",
        "ETT00008: Outcome B (02, 104w, age 40-55)"
      ),
      file_raw = c(
        "sprtest_raw_01.qs2",
        "sprtest_raw_01.qs2",
        "sprtest_raw_01.qs2",
        "sprtest_raw_01.qs2",
        "sprtest_raw_02.qs2",
        "sprtest_raw_02.qs2",
        "sprtest_raw_02.qs2",
        "sprtest_raw_02.qs2"
      ),
      file_imp = c(
        "sprtest_imp_01.qs2",
        "sprtest_imp_01.qs2",
        "sprtest_imp_01.qs2",
        "sprtest_imp_01.qs2",
        "sprtest_imp_02.qs2",
        "sprtest_imp_02.qs2",
        "sprtest_imp_02.qs2",
        "sprtest_imp_02.qs2"
      ),
      file_analysis = c(
        "sprtest_analysis_ETT00001.qs2",
        "sprtest_analysis_ETT00002.qs2",
        "sprtest_analysis_ETT00003.qs2",
        "sprtest_analysis_ETT00004.qs2",
        "sprtest_analysis_ETT00005.qs2",
        "sprtest_analysis_ETT00006.qs2",
        "sprtest_analysis_ETT00007.qs2",
        "sprtest_analysis_ETT00008.qs2"
      ),
      file_analysis_itt = c(
        "sprtest_analysis_itt_ETT00001.qs2",
        "sprtest_analysis_itt_ETT00002.qs2",
        "sprtest_analysis_itt_ETT00003.qs2",
        "sprtest_analysis_itt_ETT00004.qs2",
        "sprtest_analysis_itt_ETT00005.qs2",
        "sprtest_analysis_itt_ETT00006.qs2",
        "sprtest_analysis_itt_ETT00007.qs2",
        "sprtest_analysis_itt_ETT00008.qs2"
      ),
      confounder_vars = list(
        c(
          "rd_age_continuous",
          "rd_no_osd_rare_a_everbefore",
          "rd_no_osd_common_everbefore",
          "rd_no_osd_rare_b_everbefore"
        ),
        c(
          "rd_age_continuous",
          "rd_no_osd_rare_a_everbefore",
          "rd_no_osd_common_everbefore",
          "rd_no_osd_rare_b_everbefore"
        ),
        c(
          "rd_age_continuous",
          "rd_no_osd_rare_a_everbefore",
          "rd_no_osd_common_everbefore",
          "rd_no_osd_rare_b_everbefore"
        ),
        c(
          "rd_age_continuous",
          "rd_no_osd_rare_a_everbefore",
          "rd_no_osd_common_everbefore",
          "rd_no_osd_rare_b_everbefore"
        ),
        c(
          "rd_age_continuous",
          "rd_no_osd_rare_a_everbefore",
          "rd_no_osd_common_everbefore",
          "rd_no_osd_rare_b_everbefore"
        ),
        c(
          "rd_age_continuous",
          "rd_no_osd_rare_a_everbefore",
          "rd_no_osd_common_everbefore",
          "rd_no_osd_rare_b_everbefore"
        ),
        c(
          "rd_age_continuous",
          "rd_no_osd_rare_a_everbefore",
          "rd_no_osd_common_everbefore",
          "rd_no_osd_rare_b_everbefore"
        ),
        c(
          "rd_age_continuous",
          "rd_no_osd_rare_a_everbefore",
          "rd_no_osd_common_everbefore",
          "rd_no_osd_rare_b_everbefore"
        )
      ),
      subgroup_vars = list(NULL, NULL, NULL, NULL, NULL, NULL, NULL, NULL),
      person_id_var = c("id", "id", "id", "id", "id", "id", "id", "id"),
      treatment_var = c(
        "baseline_intervention",
        "baseline_intervention",
        "baseline_intervention",
        "baseline_intervention",
        "baseline_intervention",
        "baseline_intervention",
        "baseline_intervention",
        "baseline_intervention"
      ),
      time_treatment_var = c(
        "rd_intervention",
        "rd_intervention",
        "rd_intervention",
        "rd_intervention",
        "rd_intervention",
        "rd_intervention",
        "rd_intervention",
        "rd_intervention"
      ),
      eligible_var = c(
        "eligible",
        "eligible",
        "eligible",
        "eligible",
        "eligible",
        "eligible",
        "eligible",
        "eligible"
      ),
      observed_var = list(
        structure(
          list(column = NA_character_, sentinel = "row_presence"),
          class = "tte_observed_var"
        ),
        structure(
          list(column = NA_character_, sentinel = "row_presence"),
          class = "tte_observed_var"
        ),
        structure(
          list(column = NA_character_, sentinel = "row_presence"),
          class = "tte_observed_var"
        ),
        structure(
          list(column = NA_character_, sentinel = "row_presence"),
          class = "tte_observed_var"
        ),
        structure(
          list(column = NA_character_, sentinel = "row_presence"),
          class = "tte_observed_var"
        ),
        structure(
          list(column = NA_character_, sentinel = "row_presence"),
          class = "tte_observed_var"
        ),
        structure(
          list(column = NA_character_, sentinel = "row_presence"),
          class = "tte_observed_var"
        ),
        structure(
          list(column = NA_character_, sentinel = "row_presence"),
          class = "tte_observed_var"
        )
      ),
      intervention_tolerance_weeks = c(0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L),
      comparator_tolerance_weeks = c(0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L),
      feasibility_horizon = c(
        FALSE,
        FALSE,
        FALSE,
        FALSE,
        FALSE,
        FALSE,
        FALSE,
        FALSE
      ),
      treatment_impl = list(
        list(
          comparator_to_intervention_ratio = 2L,
          variable = "rd_tx",
          intervention_value = "treated",
          comparator_value = "control",
          seed = 1L
        ),
        list(
          comparator_to_intervention_ratio = 2L,
          variable = "rd_tx",
          intervention_value = "treated",
          comparator_value = "control",
          seed = 1L
        ),
        list(
          comparator_to_intervention_ratio = 2L,
          variable = "rd_tx",
          intervention_value = "treated",
          comparator_value = "control",
          seed = 1L
        ),
        list(
          comparator_to_intervention_ratio = 2L,
          variable = "rd_tx",
          intervention_value = "treated",
          comparator_value = "control",
          seed = 1L
        ),
        list(
          comparator_to_intervention_ratio = 2L,
          variable = "rd_tx",
          intervention_value = "treated",
          comparator_value = "control",
          seed = 2L
        ),
        list(
          comparator_to_intervention_ratio = 2L,
          variable = "rd_tx",
          intervention_value = "treated",
          comparator_value = "control",
          seed = 2L
        ),
        list(
          comparator_to_intervention_ratio = 2L,
          variable = "rd_tx",
          intervention_value = "treated",
          comparator_value = "control",
          seed = 2L
        ),
        list(
          comparator_to_intervention_ratio = 2L,
          variable = "rd_tx",
          intervention_value = "treated",
          comparator_value = "control",
          seed = 2L
        )
      ),
      comparator_to_intervention_ratio = c(2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L),
      seed = c(1L, 1L, 1L, 1L, 2L, 2L, 2L, 2L)
    ),
    row.names = c(NA, -8L),
    class = "data.frame"
  ),
  print = c(
    "<TTEPlan> sprtest ",
    "  Created: 2026-10-30 12:00:00 ",
    "  Skeleton files: 1",
    "  2 outcome(s) x 2 follow-up x 2 enrollment(s) = 8 ETT(s)",
    "  Enrollments:",
    " enrollment_id max_follow_up n_ett",
    "            01          104w     4",
    "            02          104w     4",
    "",
    "  ETTs:",
    "   ett_id outcome_name follow_up enrollment_id",
    " ETT00001    Outcome A       52w            01",
    " ETT00002    Outcome A      104w            01",
    " ETT00003    Outcome B       52w            01",
    " ETT00004    Outcome B      104w            01",
    " ETT00005    Outcome A       52w            02",
    " ETT00006    Outcome A      104w            02",
    " ETT00007    Outcome B       52w            02",
    " ETT00008    Outcome B      104w            02",
    ""
  ),
  osf = c(
    `Study design` = "The study emulates a sequence of target trials in register data. Calendar time from ISO year 2018 to ISO year 2019 is divided into consecutive enrollment periods of 4 weeks, and one trial starts in each enrollment period of each comparison. Eligibility is assessed in every week, and a person can enter more than one trial.\n\nEach person is assigned to a treatment strategy based on treatment during the enrollment period, as described under 'Measured variables/Exposures'.\n\nTime zero is the first week after the end of the enrollment period in both arms. Only persons who are still under observation at time zero, and who have none of the outcomes listed under 'Measured variables/Outcomes' during the enrollment period, enter the trial. A person with an outcome before the enrollment period is excluded only if this is an eligibility criterion.\n\nFollow-up starts at time zero and ends at the first of the following: the outcome; death; loss of observation, defined as the first week after time zero without observation; the administrative end of the data, at the end of ISO week 2023-52 (31 December 2023); and the end of the analysis horizon. Death without the outcome is a competing event, and not censoring. The horizons are 1 year (52 weeks) and 2 years (104 weeks).\n\nUnder the per-protocol estimand, follow-up also ends at deviation, defined as the first week off the assigned strategy beyond the tolerance of the arm. Weeks with a missing treatment value are counted as weeks off the assigned strategy. Under the intention-to-treat estimand, deviation does not end follow-up.\n\nThe tolerance is 0 weeks in all arms, so any week off the assigned strategy is a deviation.\n\nThe statistical analysis is described under 'Statistical models'.",
    `Sample size` = "In each comparison and each trial, every eligible person in the intervention arm is enrolled. Comparators are sampled at random within each trial from the eligible persons in the comparator arm: 2 for each enrolled person in the intervention arm, or all of them if there are fewer. No matched sets are formed, and none are used in the analysis.\n\nA person can enter several trials, so the number of person-trials can exceed the number of persons. The number of person-trials in each comparison depends on the data and on this sampling.",
    `Measured variables/Exposures` = "The study has 2 comparisons. Each compares an intervention strategy, named first, with a comparator strategy.\n\n- Comparison 1: Treated versus Control.\n- Comparison 2: Treated versus Control.\n\nAssignment is based on the weeks of the enrollment period in which the person is eligible and on one of the two compared strategies. A person is assigned to the intervention arm if on the intervention strategy in at least one of these weeks, and to the comparator arm if on the comparator strategy in all of them. A person without any such week does not enter that trial. Because eligibility is assessed week by week, a treatment started earlier in the enrollment period can make a later week ineligible.",
    `Measured variables/Outcomes` = "- Outcome A: a\n- Outcome B: b\n\nFor each outcome, the first occurrence at or after time zero is counted. The codes are listed under 'Code list'.",
    `Measured variables/Baseline covariates` = "- Age.\n- Prior rare condition A, at any time before baseline.\n- Prior common condition, at any time before baseline.\n- Prior rare condition B, at any time before baseline.\n\nEach covariate is measured at the recruiting week, defined as the first week of the enrollment period in which the person is eligible and on one of the two compared strategies.",
    `Statistical models` = "Each comparison is analysed separately, for each outcome and each horizon.\n\nThe analysis uses the R package swereg, version <version> at registration. The version used will be reported with the results. swereg implements sequential target trial emulation as described in its methods article (https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html).\n\nThe per-protocol and intention-to-treat effects are estimated. Stabilized inverse probability of treatment weights are estimated with a logistic regression of the assigned arm on the covariate values at the recruiting week and the trial. The per-protocol analysis also uses stabilized inverse probability of censoring weights, estimated with three models in each arm, for loss of observation, deviation during follow-up and deviation at time zero. Follow-up is divided into intervals. An interval ends early when the value of a covariate differs from the week before. The first two models use the covariate values in each interval, together with the time since time zero and calendar time. A deviation at the start of a week is therefore modelled with the values up to the week before, and not with values recorded in the same week. The model for deviation at time zero uses the covariate values in the last week before time zero and the trial. The intention-to-treat weight, and the per-protocol product of the treatment and censoring weights, are truncated at the 1st and 99th percentiles.\n\nThe outcome model is a weighted quasi-Poisson regression of the outcome on the treatment, the time since time zero and the trial, with a person-time offset. The model includes no confounders, so the exponentiated treatment coefficient is the marginal incidence rate ratio. Standard errors are clustered on the person, because a person can enter several trials. The absolute effect is the risk difference at the end of each horizon. The risk is estimated with a weighted Aalen-Johansen estimator, with death without the outcome as a competing event. The risk difference is therefore a total effect, which includes an effect through death. It is reported with a percentile interval from 500 bootstrap replicates that resample persons. Each effect is reported with its 95% confidence interval.\n\nCovariate balance is reported as standardized mean differences before and after weighting, together with the distribution of the weights.\n\nThe enrollment period and follow-up are described under 'Study design', the sampling under 'Sample size', the treatment strategies under 'Measured variables/Exposures' and the covariates under 'Measured variables/Baseline covariates'.",
    Transformations = "In each comparison, the treatment is coded 1 for the intervention strategy and 0 for the comparator strategy. Each outcome is a binary indicator.\n\nFollow-up is split into intervals of 4 weeks from time zero. An interval ends early where a covariate changes. The outcome model and the models for loss of observation and deviation during follow-up include the person-time of each interval as an offset. The treatment model and the model for deviation at time zero are logistic regressions with one observation per person-trial.\n\nCovariates are included in the weight models as main effects, without interactions or splines. Numeric covariates are included as one linear term, binary covariates as one term, and categorical covariates as indicator variables with the first level as the reference. The choice of reference does not change the fitted weights. The categories are listed under 'Code list'.\n\nThe time since time zero, the trial and calendar time are each included as a spline, as a factor, or not at all, depending on the number of distinct values, as described in section 1.8.9 of the methods article. Only the treatment model and the model for deviation at time zero have one more rule: if the spline of the trial cannot be fitted, a factor or a linear term replaces it.",
    `Inference criteria` = "A prespecified reporting rule, the minimum-events rule, requires at least 0 expected events per arm in each year of follow-up, so no estimates are withheld. The expected events of an arm in a year are calculated under the null hypothesis, as its weighted person-time multiplied by the pooled weighted event rate of both arms.",
    `Data inclusion and exclusion` = "Each criterion is assessed in each week of the enrollment period. Look-back windows are counted in calendar weeks before the week assessed, and do not include that week. 'At any time before baseline' means from the start of the data.\n\nInclusion criteria:\n\n- Trial entry in ISO years 2018 to 2019.\n- In comparison 1 (Treated versus Control) only: Age 40 to 80 years.\n- In comparison 2 (Treated versus Control) only: Age 40 to 55 years.\n- No prior intervention (new-user), at any time before baseline.\n\nNo person is excluded for an extreme value of a measured variable. Extreme weights are truncated, as described under 'Statistical models'.",
    `Missing data` = "A missing covariate value at the recruiting week is replaced by one value drawn at random from the observed values of that covariate (single hot-deck imputation). A later missing weekly value takes the last observed value of the same person from the recruiting week on. Weeks with a missing treatment value are not used for assignment in the enrollment period, and during follow-up they are handled as described under 'Study design'. The rules are given in section 1.8.7 of the methods article (https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html).\n\nThe number of missing values of each baseline covariate will be reported before imputation.",
    `Other planned analysis` = "The per-protocol and the intention-to-treat analyses are each repeated with untruncated weights, and the results are reported together with those for truncated weights.",
    `Code list` = "- No prior intervention (new-user) (inclusion). Codes: not resolved.\n- Age (covariate). Codes: not resolved.\n- Prior rare condition A (covariate). Codes: not resolved.\n- Prior common condition (covariate). Codes: not resolved.\n- Prior rare condition B (covariate). Codes: not resolved.\n- Outcome A (outcome). Codes: not resolved.\n- Outcome B (outcome). Codes: not resolved.\n\nEach code includes all codes that start with it. Codes that start with ! are excluded from the codes listed before them."
  )
)
