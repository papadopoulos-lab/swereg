# Results objects for the tests of the exhibits. Every number is invented.

# The results object of a real run of s1 to s3 on the fictional skeleton of
# helper-sparse_rule.R. Its rare-condition rule excludes conditions.
.exh_cache <- new.env()
exh_run <- function() {
  if (is.null(.exh_cache$run)) {
    run <- spr_report_pipeline()
    withr::defer(
      unlink(run$root, recursive = TRUE),
      envir = testthat::teardown_env()
    )
    .exh_cache$run <- list(
      plan = run$plan,
      results = swereg:::.plan_results_object(run$plan)
    )
  }
  return(.exh_cache$run)
}

# Hand-made results of three comparisons with withheld, failed and exempt
# estimates. See `doc_full_plan()`.
exh_results <- function(change = identity, env = parent.frame()) {
  return(exh_object(doc_full_plan(change, env = env)))
}

# The horizon records of the hand-made plans hold no complete windows and no
# status.
exh_object <- function(plan) {
  for (id in names(plan$results_ett)) {
    for (slot in c("horizon_pp", "horizon_itt")) {
      rec <- plan$results_ett[[id]][[slot]]
      rec$windows <- NULL
      rec$status <- if (rec$exempt) {
        swereg:::.HORIZON_STATUS_EXEMPT
      } else if (rec$withheld) {
        paste0(swereg:::.HORIZON_STATUS_PREFIX, ": both arms, weeks 104-156")
      } else {
        swereg:::.HORIZON_STATUS_PASS
      }
      plan$results_ett[[id]][[slot]] <- rec
    }
  }
  return(swereg:::.plan_results_object(plan))
}

EXH_ARMS <- c(oral = "Oral drug", patch = "Patch", none = "No drug")

# A results object with three arms, `none` as the reference and no
# intention-to-treat estimate, as a design with clones has.
exh_three_arms <- function() {
  arms <- names(EXH_ARMS)
  estimate <- function(arm, rd, status = "all windows pass") {
    return(data.table::data.table(
      ett_id = "ETT00001",
      enrollment_id = "01",
      enrollment_name = "Drug by route",
      outcome_var = "osd_a",
      outcome_name = "Stroke",
      outcome_role = "primary",
      follow_up = 52,
      age_group = NA_character_,
      estimand = "pp",
      weights = "truncated",
      arm = arm,
      reference_arm = "none",
      intervention_name = EXH_ARMS[[arm]],
      comparator_name = EXH_ARMS[["none"]],
      events_unweighted_int = 30,
      py_int = 500000,
      rate_int = 60,
      events_unweighted_cmp = 40,
      py_cmp = 600000,
      rate_cmp = 70,
      rd_stored = TRUE,
      risk_int = 0.01,
      risk_cmp = 0.02,
      rd = rd,
      rd_lo = rd - 0.001,
      rd_hi = rd + 0.001,
      rr = 0.8,
      rr_lo = 0.7,
      rr_hi = 0.9,
      nnt = 250,
      nnt_lo = 200,
      nnt_hi = 333,
      nnt_direction = "benefit",
      interval_status = "ok",
      rr_status = "ok",
      horizon_status = status,
      horizon_reportable_weeks = 52,
      conf_level = 0.95
    ))
  }
  baseline <- function(variable, level, overall, oral, patch, none, a, b) {
    return(data.table::data.table(
      enrollment_id = "01",
      imputation = "imputed",
      weighting = "ipw_trunc",
      variant = "main",
      variable = variable,
      level = level,
      overall = overall,
      oral = oral,
      patch = patch,
      none = none,
      smd_oral = a,
      smd_patch = b,
      n_baseline_oral = 90000,
      n_baseline_patch = 80000,
      n_baseline_none = 300000
    ))
  }
  enrollment <- list(
    id = "01",
    name = "Drug by route",
    additional_inclusion = list(list(
      name = "Age range",
      type = "age_range",
      min = 45,
      max = 60,
      implementation = list(variable = "rd_age")
    ))
  )
  weeks <- c(26, 52)
  return(list(
    spec = list(
      study = list(
        primary_result = list(
          enrollment = "01",
          outcome = "osd_a",
          weeks = 52,
          estimand = "pp"
        ),
        reporting = list(
          comparisons = list("01" = "main"),
          outcomes = "osd_a"
        )
      ),
      inclusion_criteria = list(isoyears = c(2010, 2020)),
      follow_up = list(list(label = "1 year", weeks = 52)),
      confounders = list(list(
        name = "Age",
        implementation = list(variable = "rd_age")
      )),
      enrollments = list(enrollment)
    ),
    ett = data.table::data.table(
      ett_id = "ETT00001",
      enrollment_id = "01",
      outcome_var = "osd_a",
      outcome_name = "Stroke",
      follow_up = 52
    ),
    arms = data.table::data.table(
      enrollment_id = "01",
      arm = c("none", "patch", "oral"),
      arm_name = unname(EXH_ARMS[c("none", "patch", "oral")]),
      reference = c(TRUE, FALSE, FALSE),
      order = 3:1,
      same_until_week = 13
    ),
    estimates = rbind(estimate("patch", 0.002), estimate("oral", -0.004)),
    curves = data.table::data.table(
      ett_id = "ETT00001",
      estimand = "pp",
      weights = "truncated",
      arm = rep(arms, each = 2L),
      follow_up_interval = rep(weeks, 3L),
      risk = c(0.01, 0.02, 0.012, 0.022, 0.015, 0.03),
      n_persons_at_risk = c(500000, 400000, 90000, 80000, 600000, 100000)
    ),
    baselines = rbind(
      baseline("N", "", "470,000", "90,000", "80,000", "300,000", NA, NA),
      baseline(
        "rd_age (mean (SD))",
        "",
        "52.10 (4.00)",
        "51.90 (4.10)",
        "52.00 (4.20)",
        "52.20 (3.90)",
        0.02,
        0.013
      )
    ),
    attrition = data.table::data.table(
      enrollment_id = "01",
      enrollment_period_id = NA_integer_,
      step_order = 1:2,
      step_name = c("before_exclusions", "eligible_age"),
      n_persons = c(600000, 500000),
      n_person_trials = c(900000, 700000),
      n_arm_oral = c(200000, 100000),
      n_arm_patch = c(100000, 100000),
      n_arm_none = c(600000, 500000)
    ),
    matching = data.table::data.table(
      enrollment_id = "01",
      n_oral_enrolled = c(60000, 40000),
      n_patch_enrolled = c(50000, 50000),
      n_none_enrolled = c(200000, 100000)
    ),
    adherence = data.table::data.table(
      enrollment_id = "01",
      arm = rep(arms, each = 2L),
      week = rep(c(13L, 26L), 3L),
      n_observed = 100000,
      n_on_protocol = c(90000, 80000, 85000, 70000, 100000, 99000)
    ),
    horizons = data.table::data.table(
      ett_id = "ETT00001",
      estimand = "pp",
      window_lo = 0,
      window_hi = 52,
      arm = arms,
      events_expected = c(12, 11, 40),
      min_expected_events_per_arm_per_year = 10,
      pass = TRUE,
      horizon_reportable_weeks = 52
    ),
    design = list(period_width = 4L)
  ))
}
