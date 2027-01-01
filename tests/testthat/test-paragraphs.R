# A blank entry means that the document has no independent statement.
# Each column names the paragraphs that must reach a particular reader.
# The writing article links to the methods template and its shared paragraphs.
paragraph_destinations <- list(
  time_zero = c(
    sap = "time_zero immortal_time",
    methods = "time_zero",
    osf = "osf_time_zero",
    target = "target_follow_up target_stops",
    protocol = "landmark",
    eligibility = "article_calendar entry article_qualification prior_outcome article_landmark article_grace",
    design = "landmark time_zero_week",
    qualification = "landmark earlier_outcome",
    periods = "landmark_week",
    consort = "time_zero_event"
  ),
  assignment = c(
    sap = "assignment",
    methods = "assignment",
    osf = "osf_assignment",
    target = "target_assignment",
    eligibility = "article_eligibility article_ranges article_lookback article_washout article_prevalent article_assignment article_recruit article_missing_treatment"
  ),
  comparator_draw = c(
    sap = "comparator_draw no_matches",
    methods = "comparator_draw",
    osf = "osf_draw",
    target = "target_draw target_draw_size target_cap target_pairing",
    protocol = "protocol_draw protocol_draw_size protocol_pairing",
    eligibility = "article_draw article_draw_order repeat_person article_adjustment",
    overview = "overview_draw",
    consort = "draw_variables"
  ),
  follow_up = c(
    sap = "follow_up loss_week",
    methods = "follow_up",
    osf = "osf_follow_up",
    target = "target_follow_up target_stops",
    protocol = "protocol_follow_up",
    follow = "article_strategy article_intervals article_duration article_outcomes stop_outcome stop_death stop_loss stop_deviation stop_end stop_horizon timing_boundary tie_outcome tie_death tie_horizon tie_loss tie_deviation article_stops article_week",
    workflow = "stopping_events death_event"
  ),
  deviation = c(
    sap = "deviation",
    methods = "deviation",
    osf = "osf_deviation",
    target = "target_deviation target_pp",
    protocol = "protocol_follow_up",
    follow = "article_discordance article_tolerance article_deviation article_itt article_gap",
    boundaries = "allowed_weeks missing_discordant loss_tie"
  ),
  confounder_change = c(
    sap = "confounder_change",
    methods = "discrete_time",
    osf = "osf_weights osf_intervals",
    target = "target_change",
    spec = "spec_censoring",
    follow = "article_change article_confounders article_censor_time article_lag"
  ),
  treatment = c(
    sap = "treatment_weights",
    methods = "treatment_weights",
    osf = "osf_weights",
    target = "target_treatment",
    protocol = "protocol_treatment",
    weights = "article_treatment"
  ),
  censoring = c(
    sap = "censoring_weights censoring_sets time_zero_model",
    methods = "censoring_weights time_zero_model independent_loss continued_adherence",
    osf = "osf_weights",
    target = "target_censoring target_loss target_time_zero_model",
    protocol = "protocol_censoring",
    rare = "adjustment_models",
    spec = "spec_censoring",
    weights = "article_censoring article_time_zero_model article_loss article_protocol_deviation article_link",
    follow = "timing_censoring"
  ),
  truncation = c(
    sap = "truncation",
    methods = "truncation",
    osf = "osf_weights",
    target = "target_truncation",
    protocol = "protocol_truncation",
    weights = "article_truncation article_truncation_fixed",
    nomenclature = "truncation_limits",
    workflow = "truncation_limits",
    article = "truncation_limits"
  ),
  time_terms = c(
    sap = "time_terms treatment_weights",
    methods = "treatment_weights methods_articles",
    osf = "osf_time_terms",
    target = "target_time_terms",
    spec = "spec_calendar",
    workflow = "spec_calendar",
    weights = "article_time_terms time_terms article_fallback"
  ),
  competing_death = c(
    sap = "competing_death effects",
    methods = "competing_death effects",
    osf = "osf_effects osf_follow_up",
    results = "competing_death risk_difference",
    target = "target_effects",
    protocol = "protocol_effect",
    follow = "article_competing_death article_death",
    risks = "article_total"
  ),
  bootstrap = c(
    sap = "risk",
    methods = "risk",
    osf = "osf_effects",
    target = "target_bootstrap",
    protocol = "protocol_effect",
    risks = "article_bootstrap article_refit",
    workflow = "workflow_effects"
  ),
  minimum_events = c(
    sap = "minimum_events rule_off rule_estimands observed_events",
    methods = "minimum_events rule_off rule_estimands rule_levels",
    osf = "osf_minimum osf_null osf_estimands",
    workbook = "target_minimum target_null",
    results = "longest_horizon none_withheld rule_off",
    protocol = "protocol_minimum protocol_rule_off",
    reporting = paste(
      "article_minimum article_rule article_threshold",
      "term_expected term_year term_reportable registration_null registration_rule"
    )
  ),
  subgroups = c(
    sap = "subgroup_risk subgroup_test subgroup_ratio subgroup_rule no_subgroups",
    methods = "subgroup_risk joint_test subgroup_ratio rule_levels",
    osf = "osf_subgroup_risk osf_subgroup_rule",
    workbook = "target_subgroup_rule",
    protocol = "protocol_subgroup_rule",
    risks = "article_subgroups article_ratio article_joint_test article_subgroup_rule article_resampling",
    workflow = "workflow_subgroups",
    article = "osf_subgroup_risk",
    estimation = "level_week"
  ),
  imputation = c(
    sap = "imputation",
    methods = "imputation",
    osf = "osf_imputation",
    target = "target_imputation target_missing",
    weights = "article_imputation article_fill",
    article = "registration_missing"
  ),
  clone_censor_weight = c(
    sap = "ccw_design ccw_protocol ccw_clones ccw_deviation ccw_same_strategy ccw_late ccw_second ccw_secondary ccw_weights ccw_models ccw_truncation ccw_bootstrap ccw_rule ccw_coverage",
    methods = "ccw_design ccw_clones ccw_deviation ccw_same_strategy ccw_late ccw_second ccw_secondary ccw_weights ccw_models ccw_truncation ccw_rule ccw_coverage",
    duration = "ccw_weights ccw_models osf_ccw_truncation ccw_rule ccw_late ccw_second"
  ),
  rare = c(
    sap = "rare_criterion rare_excluded rare_kept",
    methods = "rare_criterion rare_excluded rare_kept",
    osf = "osf_rare_covariates osf_rare_conditions",
    rare = "rare_threshold rare_design rare_count rare_protocol_excluded rare_protocol_kept",
    article = "registration_rare rare_basis",
    plan = "both_arms",
    sparse = "both_arms",
    read_spec = "rare_basis"
  )
)

paragraph_root <- val_package_root()
paragraph_checkout <- file.exists(file.path(paragraph_root, ".Rbuildignore"))
paragraph_templates <- system.file(
  "templates",
  package = "swereg",
  mustWork = TRUE
)
paragraph_sources <- c(
  results = file.path(paragraph_templates, "results.md"),
  overview = "vignettes/r6-class-overview.Rmd",
  sap = file.path(paragraph_templates, "sap.md"),
  methods = file.path(paragraph_templates, "methods.md"),
  design = "R/r6_ttedesign.R",
  qualification = "R/tte_landmark_qualify.R",
  periods = "R/tte_enrollment_periods.R",
  consort = "R/consort.R",
  boundaries = "R/tte_boundaries.R",
  estimation = "R/r6_tteenrollment_estimation.R",
  plan = "R/r6_tteplan.R",
  sparse = "R/tteplan_s1b_sparse.R",
  read_spec = "R/tteplan_read_spec.R",
  osf = "R/tteplan_osf_text.R",
  target = "R/tteplan_reporting.R",
  protocol = "R/protocol_table.R",
  workbook = "R/tteplan_results_sheet.R",
  spec = "R/tteplan_spec_summary_sheet.R",
  rare = "R/tteplan_sparse_report.R",
  weights = "vignettes/tte-weights.Rmd",
  reporting = "vignettes/tte-reporting.Rmd",
  risks = "vignettes/tte-risks.Rmd",
  eligibility = "vignettes/tte-eligibility.Rmd",
  follow = "vignettes/tte-follow-up.Rmd",
  nomenclature = "vignettes/tte-nomenclature.Rmd",
  workflow = "vignettes/tte-workflow.Rmd",
  matched = "vignettes/tte-matched-sets.Rmd",
  article = "vignettes/tte-methods-sap.Rmd",
  duration = "vignettes/tte-clone-censor-weight.Rmd"
)

if (paragraph_checkout) {
  paragraph_sources["comparison"] <- "vignettes/articles/tte-comparison.Rmd"
  paragraph_destinations$truncation["comparison"] <- "truncation_short"
}

paragraph_read <- function(path) {
  return(paste(
    readLines(path, warn = FALSE, encoding = "UTF-8"),
    collapse = "\n"
  ))
}

test_that("the method statements reach their named destinations", {
  sources <- paragraph_sources
  local <- !names(sources) %in% c("sap", "methods", "results")
  sources[local] <- file.path(paragraph_root, sources[local])
  text <- vapply(sources, paragraph_read, character(1))
  text <- gsub(
    "\\.doc_paragraph(_death)?\\([[:space:]]*",
    ".doc_paragraph(",
    text
  )
  for (topic in names(paragraph_destinations)) {
    routes <- paragraph_destinations[[topic]]
    for (dest in names(routes)) {
      for (key in strsplit(routes[[dest]], " ")[[1L]]) {
        expected <- if (dest %in% c("sap", "methods", "results")) {
          paste0("<!-- use ", key, " -->")
        } else {
          paste0('.doc_paragraph("', key, '"')
        }
        expect_true(
          grepl(expected, text[[dest]], fixed = TRUE),
          info = paste(topic, dest, key)
        )
      }
    }
  }
})

test_that("both tenses resolve before a document or an article sees a paragraph", {
  p <- swereg:::.doc_paragraphs()
  expect_false(any(grepl("(?m)^\\|.*\\{\\{", p, perl = TRUE)))
  for (tense in c("present", "past")) {
    x <- vapply(names(p), swereg:::.doc_paragraph, character(1), tense = tense)
    expect_identical(names(x)[grepl("\\{\\{|<!-- use", x)], character())
    expect_false(any(grepl("<!-- document [^>]*<!-- document ", x)))
  }
  expect_match(
    swereg:::.doc_template("sap")$text,
    "Time zero is a landmark",
    fixed = TRUE
  )
  expect_match(
    swereg:::.doc_template("methods")$text,
    "Time zero was a landmark",
    fixed = TRUE
  )
  expect_error(
    swereg:::.doc_expand("<!-- use unknown -->", "past"),
    "Unknown paragraph"
  )
  expect_error(
    swereg:::.doc_expand("<!-- use bad-name -->", "past"),
    "Unresolved paragraph"
  )
})

test_that("the truncation percentiles reach each report and article together", {
  p <- swereg:::.doc_paragraphs()
  p[["truncation_lower"]] <- "5th"
  p[["truncation_upper"]] <- "95th"
  testthat::local_mocked_bindings(
    .doc_paragraphs = function() p,
    .package = "swereg"
  )

  article <- function(dest) {
    path <- file.path(paragraph_root, paragraph_sources[[dest]])
    lines <- readLines(path, encoding = "UTF-8")
    text <- grep(
      'doc_paragraph\\("(article_)?truncation|1st and 99th|1st/99th',
      lines,
      value = TRUE
    )
    return(knitr::knit(text = text, quiet = TRUE))
  }
  count <- function(text, phrase = "5th and 95th percentiles") {
    return(length(unlist(regmatches(
      text,
      gregexpr(phrase, text, fixed = TRUE)
    ))))
  }
  weights <- article("weights")
  if (paragraph_checkout) {
    expect_identical(count(article("comparison"), "5th/95th percentiles"), 1L)
  }
  actual <- c(
    sap = count(swereg:::.doc_template("sap")$text),
    methods = count(swereg:::.doc_template("methods")$text),
    osf = count(swereg:::.doc_paragraph("osf_weights")),
    target = count(swereg:::.doc_paragraph("target_truncation")),
    protocol = count(swereg:::.doc_paragraph("protocol_truncation")),
    workflow = count(article("workflow")),
    nomenclature = count(article("nomenclature")),
    article = count(article("article")),
    below = count(weights, "the 5th percentile"),
    above = count(weights, "the 95th percentile")
  )
  expect_identical(
    actual,
    c(
      # Once for each design.
      sap = 2L,
      methods = 2L,
      osf = 1L,
      target = 1L,
      protocol = 1L,
      workflow = 2L,
      nomenclature = 2L,
      article = 1L,
      below = 2L,
      above = 2L
    )
  )
})

test_that("each shared rule has one source across its reports", {
  shared <- list(
    time_zero_week = c(
      "time_zero",
      "osf_time_zero",
      "protocol",
      "landmark_week"
    ),
    assignment_rule = c("assignment", "osf_assignment"),
    no_matches = "osf_draw",
    joint_test = "subgroup_test",
    through_death = c("competing_death", "osf_effects"),
    stopping_events = c(
      "target_follow_up",
      "target_stops",
      "protocol_follow_up"
    ),
    itt_deviation = "osf_deviation",
    early_change = c("confounder_change", "osf_change"),
    treatment_model = c("treatment_weights", "osf_treatment_weights"),
    truncated_product = c(
      "truncation",
      "osf_truncation",
      "protocol_truncation"
    ),
    target_tolerance = c("target_deviation", "target_stops"),
    immortal_time = "article_landmark",
    observed_rate = c("observed_events", "osf_observed"),
    nnt_definition = c("nnt", "target_bootstrap"),
    rare_candidate = c("rare_decision", "rare_threshold"),
    level_comparison = c("article_joint_test", "subgroup_test"),
    first_off_week = "article_deviation",
    no_match_conditioning = "article_draw_order",
    period_sampling = "article_draw_order",
    draw_variables = c("article_draw_order", "overview_draw"),
    missing_discordant = "article_discordance",
    loss_tie = "tie_loss",
    time_zero_event = "article_landmark",
    period_multiple = c("overview_draw", "article_draw"),
    same_week = c("confounder_change", "target_change"),
    skipped_cause = c(
      "target_censoring",
      "protocol_censoring",
      "osf_censoring",
      "article_censoring",
      "spec_censoring"
    ),
    censoring_causes = c("censoring_weights", "osf_censoring"),
    truncation_lower = c(
      "truncation_limits",
      "truncation_short",
      "article_truncation"
    ),
    truncation_upper = c(
      "truncation_limits",
      "truncation_short",
      "article_truncation"
    ),
    truncation_limits = c(
      "truncation",
      "osf_truncation",
      "target_truncation",
      "protocol_truncation"
    ),
    follow_up_terms = c("discrete_time", "adjustment_models"),
    spline_replacement = c("osf_time_terms", "spec_calendar"),
    death_event = c(
      "competing_death",
      "osf_follow_up",
      "target_risk",
      "article_death"
    ),
    replicates = c("risk", "boot_person", "target_interval"),
    null_rate = c("minimum_events", "osf_null", "target_null"),
    subgroup_estimates = c("subgroup_risk", "osf_subgroup_risk"),
    last_observed = c("imputation", "osf_imputation"),
    rare_basis = c("rare_design", "osf_rare_covariates", "osf_rare_conditions"),
    rare_minimum = "rare_criterion",
    # Both designs share these sentences.
    assumptions = c("identification", "ccw_identification"),
    missing_status = c("deviation", "ccw_deviation"),
    protocol_eligibility = c("protocol", "ccw_protocol"),
    protocol_outcomes = c("protocol", "ccw_protocol"),
    ccw_values_before = "ccw_model_details",
    target_risk = "target_effects",
    target_interval = "target_bootstrap"
  )
  p <- swereg:::.doc_paragraphs()
  for (key in names(shared)) {
    for (dest in shared[[key]]) {
      expect_true(
        grepl(paste0("<!-- use ", key, " -->"), p[[dest]], fixed = TRUE),
        info = paste(key, dest)
      )
    }
  }
})

paragraph_normalise <- function(x) {
  return(tolower(trimws(gsub("[[:space:]]+", " ", x))))
}

test_that("method sentences and earlier paraphrases live only in paragraphs.md", {
  dirs <- c(file.path(paragraph_root, c("R", "vignettes")), paragraph_templates)
  paths <- list.files(
    dirs,
    pattern = "[.](R|Rmd|md)$",
    full.names = TRUE,
    recursive = TRUE
  )
  paths <- paths[basename(paths) != "paragraphs.md"]
  whole <- vapply(
    paths,
    function(path) {
      x <- readLines(path, encoding = "UTF-8", warn = FALSE)
      x <- sub("^\\s*#'? ?", "", x)
      x <- paste(x, collapse = " ")
      x <- gsub('"[ ,]+"', "", x)
      return(paragraph_normalise(x))
    },
    character(1)
  )
  keys <- names(swereg:::.doc_paragraphs())
  paragraphs <- c(
    vapply(keys, swereg:::.doc_paragraph, character(1)),
    vapply(keys, swereg:::.doc_paragraph, character(1), tense = "past")
  )
  text <- gsub("<!--[^>]+-->", "", paragraphs)
  sentences <- strsplit(
    text,
    "(?<=[.!?])(?<!\\bal\\.)(?:[[:space:]]+|$)",
    perl = TRUE
  )
  sentences <- unique(paragraph_normalise(unlist(sentences)))
  sentences <- sentences[
    grepl("[.!?]$", sentences) & grepl("[[:alpha:]]", sentences)
  ]
  old <- c(
    "the first week after the enrollment period closes",
    "the first week after the period closes",
    "who are still under observation at time zero, and who have none",
    "Arm classification in an enrollment period reads only the weeks",
    "It attaches no comparator individual to an intervention individual",
    "Follow-up starts at time zero and ends at the first",
    "The per-protocol estimand censors an individual when the run",
    "A row ends early when the value of a confounder differs",
    "Treatment weights were estimated using stabilized inverse probability weights",
    "The first factor came from a model for loss to follow-up",
    "Truncation sets a weight below the 1st percentile",
    "1st and 99th percentiles",
    "1st/99th percentiles",
    "with 0.01 and 0.99 fixed in the code",
    "The two interior knots of the natural spline are the tertiles",
    "The weighted Aalen-Johansen estimator treats death without the outcome",
    "Both intervals use bootstrap samples of persons",
    "The minimum-events rule decides whether an estimand is reported",
    "A joint Wald test assesses whether the risk differences are equal",
    "A missing confounder value at the recruiting week is replaced by one value",
    "decided from baseline counts in the eligible population"
  )
  matches <- function(x) {
    return(names(whole)[grepl(x, whole, fixed = TRUE)])
  }
  for (phrases in list(sentences, paragraph_normalise(old))) {
    copies <- lapply(phrases, matches)
    names(copies) <- phrases
    expect_true(
      all(lengths(copies) == 0L),
      info = paste(names(copies)[lengths(copies) > 0], collapse = "; ")
    )
  }
})

test_that("intervals require weighted events in both arms and NNT limits exclude zero", {
  for (plan in list(doc_plan(), doc_full_plan())) {
    stage <- if (length(plan$results_ett)) "results" else "feasibility"
    for (doc in c("sap", "methods")) {
      text <- doc_lines(paste0(doc, "_autogenerated"), plan, stage)
      expect_true(
        any(grepl(
          if (stage == "results" && doc == "methods") {
            "We reported a CI only if both arms had weighted events."
          } else {
            "We report a CI only if both arms have weighted events."
          },
          text,
          fixed = TRUE
        )),
        info = paste(doc, stage, "zero weighted events")
      )
      expect_true(
        any(grepl(
          if (stage == "results" && doc == "methods") {
            "reported only if the CI of the risk difference excluded zero."
          } else {
            "reported only if the CI of the risk difference excludes zero."
          },
          text,
          fixed = TRUE
        )),
        info = paste(doc, stage, "NNT limits")
      )
    }
  }
})

test_that("no study document grades or excuses its own method", {
  text <- c(
    unlist(doc_every_text()),
    swereg:::.doc_template("sap"),
    swereg:::.doc_template("methods")
  )
  for (remark in c(
    "were biased",
    "do not include the uncertainty",
    "does not change the fitted weights"
  )) {
    expect_false(any(grepl(remark, text, fixed = TRUE)), info = remark)
  }
  # The assumptions and the conditions for reporting stay.
  sap <- paste(doc_every_text()$sap_results, collapse = " ")
  expect_match(sap, "Both analyses assume consistency, positivity")
  expect_match(sap, "We report a CI only if both arms have weighted events")
  expect_match(sap, "depends on the observed events")
})
