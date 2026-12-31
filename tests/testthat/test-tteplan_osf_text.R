# tteplan_osf_text() writes the OSF fields that a spec determines. Every spec
# entry MUST appear in the text, each fact MUST sit in one field, and the
# methods sentences MUST state what swereg fits.

skip_if_not_installed("yaml")
skip_if_not_installed("withr")

osf_spec_lines <- function() {
  return(c(
    "study:",
    "  title: Example study",
    "  implementation:",
    "    project_prefix: example",
    "    version: v001",
    "inclusion_criteria:",
    "  isoyears: [2010, 2020]",
    "exclusion_criteria:",
    "  - name: Prior oophorectomy",
    "    implementation:",
    "      source_variable: os_oophorectomy",
    "      window: lifetime_before_baseline",
    "  - name: Recent anticoagulant",
    "    implementation:",
    "      source_variable: os_anticoag",
    "      window: 104",
    "confounders:",
    "  - name: Age",
    "    implementation:",
    "      variable: rd_age_continuous",
    "  - name: Prior rare condition",
    "    implementation:",
    "      source_variable: os_rare",
    "      window: lifetime_before_baseline",
    "      computed: true",
    "rare_condition_rule:",
    "  min_n: 10",
    "  decided_by: ['01']",
    "  candidates: [rd_no_os_rare_everbefore]",
    "outcomes:",
    "  - name: Outcome",
    "    description: Outcome codes, recorded in specialist care.",
    "    implementation:",
    "      variable: os_outcome",
    "follow_up:",
    "  - {label: 1 year, weeks: 52}",
    "min_expected_events_per_arm_per_year: 0",
    "period_width: 4",
    "admin_censoring_isoyearweek: '2025-01'",
    "death_var: rd_death_any_cause",
    "enrollments:",
    "  - id: '01'",
    "    name: A vs B",
    "    observed_var: {sentinel: row_presence}",
    "    intervention_tolerance_weeks: 0",
    "    comparator_tolerance_weeks: 0",
    "    additional_inclusion:",
    "      - {name: Age 50-59, type: age_range, min: 50, max: 59}",
    "      - {name: Entry 2012-2018, type: isoyear_range, min: 2012, max: 2018}",
    "    treatment:",
    "      arms: {intervention: Drug A, comparator: Drug B}",
    "      implementation:",
    "        variable: rd_tx",
    "        intervention_value: a",
    "        comparator_value: b",
    "        comparator_to_intervention_ratio: 2",
    "        seed: 1",
    "  - id: '02'",
    "    name: C vs D",
    "    observed_var: {sentinel: row_presence}",
    "    intervention_tolerance_weeks: 0",
    "    comparator_tolerance_weeks: 0",
    "    additional_inclusion:",
    "      - {name: Age 50-69, type: age_range, min: 50, max: 69}",
    "      - {name: Entry 2012-2018, type: isoyear_range, min: 2012, max: 2018}",
    "      - name: No prior Drug C",
    "        implementation:",
    "          type: no_prior_value",
    "          source_variable: rd_tx2",
    "          value: c",
    "          window: lifetime_before_baseline",
    "    treatment:",
    "      description: Drug C includes the depot form.",
    "      arms: {intervention: Drug C, comparator: Drug D}",
    "      implementation:",
    "        variable: rd_tx2",
    "        intervention_value: c",
    "        comparator_value: d",
    "        comparator_to_intervention_ratio: 2",
    "        seed: 1"
  ))
}

osf_write_spec <- function(lines = osf_spec_lines(), env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  path <- file.path(dir, "spec_v001.yaml")
  writeLines(lines, path)
  return(path)
}

osf_registry <- function(env = parent.frame()) {
  study <- swereg::RegistryStudy$new(
    data_rawbatch_dir = withr::local_tempdir(.local_envir = env)
  )
  study$register_codes(
    codes = list(
      oophorectomy = c("LAE20", "LAF10"),
      anticoag = "B01AA",
      rare = "D50",
      outcome = "I26"
    ),
    fn = swereg::add_diagnoses,
    groups = list(os = c("inpatient", "outpatient"))
  )
  return(study)
}

osf_text <- function(...) {
  return(suppressWarnings(swereg::tteplan_osf_text(...)))
}

test_that("the fields are the OSF headings, in order", {
  osf <- osf_text(osf_write_spec())
  expect_identical(names(osf), swereg:::.OSF_FIELDS)
  expect_true(all(nzchar(osf)))
})

test_that("every exclusion criterion appears, on a hyphen line, with its window", {
  x <- osf_text(osf_write_spec())[["Data inclusion and exclusion"]]
  expect_match(
    x,
    "- Prior oophorectomy, at any time before baseline.",
    fixed = TRUE
  )
  expect_match(
    x,
    "- Recent anticoagulant, in the 2 years before baseline.",
    fixed = TRUE
  )
})

test_that("a criterion shared by every comparison is stated once; an own one names its comparison", {
  x <- osf_text(osf_write_spec())[["Data inclusion and exclusion"]]
  expect_match(
    x,
    "- Trial entry in ISO years 2012 to 2018.\n- In comparison 1",
    fixed = TRUE
  )
  expect_match(
    x,
    "In comparison 1 (Drug A versus Drug B) only: Age 50 to 59 years.",
    fixed = TRUE
  )
  expect_match(
    x,
    "In comparison 2 (Drug C versus Drug D) only: Age 50 to 69 years.",
    fixed = TRUE
  )
  expect_identical(
    lengths(regmatches(x, gregexpr("ISO years 2012 to 2018", x))),
    1L
  )
})

test_that("a criterion shared by some comparisons is stated once, naming each", {
  lines <- osf_spec_lines()
  first <- which(lines == "  - id: '02'")
  third <- lines[first:length(lines)]
  third[1L] <- "  - id: '03'"
  third <- sub("Drug D}", "Drug E}", third, fixed = TRUE)
  x <- osf_text(osf_write_spec(c(lines, third)))[[
    "Data inclusion and exclusion"
  ]]
  expect_match(x, "In comparisons 2 and 3 only: No prior Drug C", fixed = TRUE)
  expect_identical(lengths(regmatches(x, gregexpr("No prior Drug C", x))), 1L)
  expect_match(
    x,
    "In comparison 1 (Drug A versus Drug B) only: Age 50 to 59 years.",
    fixed = TRUE
  )
})

test_that("with several comparisons, each enrollment period opens one trial per comparison", {
  x <- osf_text(osf_write_spec())[["Study design"]]
  expect_match(
    x,
    "one trial starts in each enrollment period of each comparison.",
    fixed = TRUE
  )
  one <- osf_spec_lines()
  one <- one[seq_len(which(one == "  - id: '02'") - 1L)]
  y <- osf_text(osf_write_spec(one))[["Study design"]]
  expect_match(y, "one trial starts in each enrollment period.", fixed = TRUE)
})

test_that("the minimum-events rule says how far the risk curve is reported", {
  lines <- sub(
    "min_expected_events_per_arm_per_year: 0",
    "min_expected_events_per_arm_per_year: 5",
    osf_spec_lines(),
    fixed = TRUE
  )
  x <- osf_text(osf_write_spec(lines))[["Inference criteria"]]
  expect_match(
    x,
    "Events, person-time and rates are still reported, and the risk curve up to the longest reportable horizon.",
    fixed = TRUE
  )
  expect_match(
    x,
    "The intention-to-treat estimate is reported if, and only if, the per-protocol estimate is reported, and to the same horizon.",
    fixed = TRUE
  )
})

test_that("the rare-condition rule sits in the eligibility field, and the confounders point to it", {
  osf <- osf_text(osf_write_spec())
  expect_match(
    osf[["Data inclusion and exclusion"]],
    "at least 10 persons have the condition at baseline in every arm of comparison 1 (Drug A versus Drug B)",
    fixed = TRUE
  )
  expect_match(
    osf[["Data inclusion and exclusion"]],
    "- Prior rare condition",
    fixed = TRUE
  )
  expect_false(grepl(
    "at least 10",
    osf[["Measured variables/Baseline covariates"]],
    fixed = TRUE
  ))
  expect_match(
    osf[["Measured variables/Baseline covariates"]],
    "by the rule under 'Data inclusion and exclusion'",
    fixed = TRUE
  )
})

test_that("the treatment weights hold the trial and the censoring weights hold calendar time", {
  x <- osf_text(osf_write_spec())[["Statistical models"]]
  expect_match(
    x,
    "on the confounder values at the recruiting week and the trial. The per-protocol analysis",
    fixed = TRUE
  )
  expect_match(
    x,
    "deviation at time zero. With the default settings, s2 will fit the censoring models separately in each arm. It will use generalized additive models for loss to follow-up and deviation during follow-up. If no person-trial in a group is censored for a given cause, its factor is one and no model is fitted. Follow-up is divided into intervals. An interval ends early when the value of a confounder differs from the week before. The first two models use the confounder values in each interval, together with the time since time zero and calendar time.",
    fixed = TRUE
  )
  expect_match(
    x,
    "The model for deviation at time zero uses the confounder values in the last week before time zero and the trial.",
    fixed = TRUE
  )
})

test_that("comparisons are numbered, never named by enrollment id, and omit private descriptions", {
  x <- osf_text(osf_write_spec())[["Measured variables/Exposures"]]
  expect_match(
    x,
    "- Comparison 1: Drug A versus Drug B.\n- Comparison 2: Drug C versus Drug D.",
    fixed = TRUE
  )
  expect_false(grepl("Drug C includes the depot form.", x, fixed = TRUE))
  expect_false(grepl("\\b0[12]\\b", x))
})

test_that("the administrative end names the last day of its ISO week", {
  x <- osf_text(osf_write_spec())[["Study design"]]
  expect_match(
    x,
    "at the end of ISO week 2025-01 (5 January 2025)",
    fixed = TRUE
  )
  expect_identical(swereg:::.osf_isoweek_sunday("2020-53"), "3 January 2021")
  expect_identical(swereg:::.osf_isoweek_sunday("2024-01"), "7 January 2024")
})

test_that("the code list resolves a computed confounder through its source variable", {
  x <- osf_text(osf_write_spec(), code_registry = osf_registry())[["Code list"]]
  expect_match(
    x,
    "- Prior rare condition (confounder). Codes: D50.",
    fixed = TRUE
  )
  expect_match(
    x,
    "- Prior oophorectomy (exclusion). Codes: LAE20, LAF10.",
    fixed = TRUE
  )
  expect_match(x, "- Outcome (outcome). Codes: I26.", fixed = TRUE)
})

test_that("the participant noun is used throughout", {
  osf <- osf_text(osf_write_spec(), people = c("woman", "women"))
  expect_match(
    osf[["Sample size"]],
    "every eligible woman in the intervention arm is enrolled",
    fixed = TRUE
  )
  expect_false(any(grepl("\\bpersons?\\b(?!-)", osf, perl = TRUE)))
  expect_error(
    swereg::tteplan_osf_text(osf_write_spec(), people = "woman"),
    "two strings"
  )
})

test_that("an enrollment criterion that reads a variable has one code-list row", {
  x <- osf_text(osf_write_spec(), code_registry = osf_registry())[["Code list"]]
  expect_match(
    x,
    "- No prior Drug C (inclusion). Derived variable, no codes.",
    fixed = TRUE
  )
  expect_false(grepl("- Age 50-59", x, fixed = TRUE))
  expect_false(grepl("|", x, fixed = TRUE))
})

test_that("the methods sentences state where each term and offset enters", {
  osf <- osf_text(osf_write_spec())
  expect_false(grepl(
    "number of eligible persons in the data",
    osf[["Sample size"]],
    fixed = TRUE
  ))
  expect_match(
    osf[["Transformations"]],
    "The treatment model and the model for deviation at time zero are logistic regressions",
    fixed = TRUE
  )
  expect_false(grepl(
    "Each interval enters the models with its person-time",
    osf[["Transformations"]],
    fixed = TRUE
  ))
  expect_match(
    osf[["Transformations"]],
    "as a spline, as a factor, or not at all",
    fixed = TRUE
  )
  # The linear term belongs to the trial in the two baseline models only.
  expect_match(
    osf[["Transformations"]],
    "Only the treatment model and the model for deviation at time zero have one more rule: if the spline of the trial cannot be fitted, a factor or a linear term replaces it.",
    fixed = TRUE
  )
  expect_match(
    osf[["Measured variables/Baseline covariates"]],
    "A rare condition can become an exclusion criterion instead of a confounder",
    fixed = TRUE
  )
  expect_false(grepl(
    "both sets of weights",
    paste(osf, collapse = "\n"),
    fixed = TRUE
  ))
  expect_false(grepl(
    "counts as a deviation",
    osf[["Missing data"]],
    fixed = TRUE
  ))
  expect_identical(
    lengths(regmatches(
      paste(osf, collapse = "\n"),
      gregexpr("analysed separately", paste(osf, collapse = "\n"))
    )),
    1L
  )
})

test_that("a spec without a rare-condition rule has no sentence on rare confounders", {
  lines <- osf_spec_lines()
  i <- which(lines == "rare_condition_rule:")
  lines <- lines[-(i:(i + 3L))]
  osf <- osf_text(osf_write_spec(lines))
  expect_false(grepl(
    "exclusion criterion instead",
    osf[["Measured variables/Baseline covariates"]],
    fixed = TRUE
  ))
  expect_false(grepl(
    "Rare conditions",
    osf[["Data inclusion and exclusion"]],
    fixed = TRUE
  ))
})

test_that("subgroups add their analysis and their missing-value rule", {
  lines <- c(
    osf_spec_lines(),
    "subgroups:",
    "  - name: Age group",
    "    implementation:",
    "      variable: rd_agegroup"
  )
  osf <- osf_text(osf_write_spec(lines))
  expect_match(
    osf[["Other planned analysis"]],
    "within each level of Age group",
    fixed = TRUE
  )
  expect_match(
    osf[["Missing data"]],
    "Observations with a missing subgroup value are not included in the analyses of that subgroup.",
    fixed = TRUE
  )
  expect_false(grepl(
    "subgroup",
    osf_text(osf_write_spec())[["Missing data"]],
    fixed = TRUE
  ))
})

test_that("the minimum-events rule sits in the Inference criteria field, after Transformations", {
  expect_identical(
    match(c("Transformations", "Inference criteria"), swereg:::.OSF_FIELDS),
    c(7L, 8L)
  )
  lines <- osf_spec_lines()
  lines[
    lines == "min_expected_events_per_arm_per_year: 0"
  ] <- "min_expected_events_per_arm_per_year: 5"
  osf <- osf_text(osf_write_spec(lines))
  expect_match(
    osf[["Inference criteria"]],
    "requires at least 5 expected events per arm in each year of follow-up.",
    fixed = TRUE
  )
  # The pattern also matches a line break between the two words, so it is at
  # least as strict as the fixed phrase.
  expect_identical(sum(grepl("expected\\s+events", osf, perl = TRUE)), 1L)
  expect_match(
    osf_text(osf_write_spec())[["Inference criteria"]],
    "requires at least 0 expected events per arm in each year of follow-up, so no estimates are withheld.",
    fixed = TRUE
  )
})
