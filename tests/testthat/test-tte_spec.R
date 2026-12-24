# Tests for tte_spec.R: spec-driven study configuration

# Helper: strip ANSI escape codes from output for pattern matching
.strip_ansi <- function(x) gsub("\033\\[[0-9;]*m", "", x)

# =============================================================================
# Helper: write a minimal valid spec YAML to a temp file
# =============================================================================

.write_test_spec <- function(overrides = list()) {
  spec <- list(
    study = list(
      title = "Test Study",
      implementation = list(
        project_prefix = "test_project",
        version = "v001"
      )
    ),
    inclusion_criteria = list(
      isoyears = c(2010L, 2020L)
    ),
    enrollments = list(
      list(
        id = "01",
        name = "Test enrollment",
        observed_var = list(sentinel = "row_presence"),
        intervention_tolerance_weeks = 0L,
        comparator_tolerance_weeks = 0L,
        additional_inclusion = list(
          list(
            name = "Age 50-60",
            type = "age_range",
            min = 50,
            max = 60,
            implementation = list(variable = "rd_age_continuous")
          )
        ),
        treatment = list(
          implementation = list(
            variable = "rd_exposure",
            intervention_value = "treated",
            comparator_value = "control",
            comparator_to_intervention_ratio = 2L,
            seed = 42L
          )
        )
      )
    ),
    outcomes = list(
      list(
        name = "Event A",
        implementation = list(variable = "diag_event_a")
      ),
      list(
        name = "Event B",
        implementation = list(variable = "diag_event_b")
      )
    ),
    follow_up = list(
      list(label = "1 year", weeks = 52L),
      list(label = "2 years", weeks = 104L)
    ),
    min_expected_events_per_arm_per_year = 0,
    period_width = 4L,
    admin_censoring_isoyearweek = "2020-52",
    death_var = "rd_death_any_cause",
    exclusion_criteria = list(
      list(
        name = "Prior event A",
        implementation = list(
          source_variable = "diag_event_a",
          window = "lifetime_before_baseline",
          computed = TRUE
        )
      ),
      list(
        name = "Prior intervention",
        implementation = list(
          type = "no_prior_value",
          source_variable = "rd_exposure",
          value = "treated",
          window = "lifetime_before_baseline",
          computed = TRUE
        )
      ),
      list(
        name = "Recent drug use",
        implementation = list(
          source_variable = "rx_drug",
          window = 156L,
          computed = TRUE
        )
      )
    ),
    confounders = list(
      list(
        name = "Age",
        implementation = list(variable = "rd_age_continuous")
      ),
      list(
        name = "Drug use in past year",
        implementation = list(
          source_variable = "rx_drug",
          window = 52L,
          computed = TRUE
        )
      )
    )
  )

  # Apply overrides
  for (nm in names(overrides)) {
    spec[[nm]] <- overrides[[nm]]
  }

  # Write to a dedicated per-call directory so the filename is stable
  # (spec_<version>.yaml), matching what tteplan_from_spec_and_registrystudy()
  # expects for directory-based resolution.
  dir <- tempfile("spec_")
  dir.create(dir)
  version <- spec$study$implementation$version %||% "v001"
  path <- file.path(dir, sprintf("spec_%s.yaml", version))
  yaml::write_yaml(spec, path)
  path
}

# Helper: build the directory + candidate vectors that the new
# tteplan_from_spec_and_registrystudy() signature expects, given a spec path.
.spec_dirs <- function(path) {
  dir <- dirname(path)
  list(
    candidate_dir_spec = dir,
    candidate_dir_tteplan = dir,
    candidate_dir_results = dir
  )
}


# =============================================================================
# Helper: create a minimal skeleton data.table for testing eligibility
# =============================================================================

.make_test_skeleton <- function() {
  # 2 people, 5 weeks each
  dt <- data.table::data.table(
    id = rep(c(1L, 2L), each = 5),
    isoyear = rep(c(2015L, 2015L, 2015L, 2015L, 2015L), 2),
    isoyearweek = rep(paste0("2015-0", 1:5), 2),
    rd_age_continuous = rep(c(55, 45), each = 5),
    rd_death_any_cause = FALSE,
    diag_event_a = c(
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE, # person 1: no events
      FALSE,
      TRUE,
      FALSE,
      FALSE,
      FALSE # person 2: event at week 2
    ),
    rd_exposure = c(
      rep("control", 5), # person 1: always control
      "control",
      "treated",
      "treated",
      "treated",
      "treated" # person 2: switches
    ),
    rx_drug = c(
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      TRUE,
      FALSE,
      FALSE
    ),
    diag_event_b = c(
      FALSE,
      FALSE,
      FALSE,
      TRUE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE
    )
  )
  dt
}


# =============================================================================
# tteplan_read_spec tests
# =============================================================================

test_that("tteplan_read_spec parses valid YAML", {
  path <- .write_test_spec()
  on.exit(unlink(path))

  spec <- tteplan_read_spec(path)

  expect_type(spec, "list")
  expect_equal(spec$study$implementation$project_prefix, "test_project")
  expect_length(spec$outcomes, 2)
  expect_length(spec$enrollments, 1)
  expect_length(spec$follow_up, 2)
})

test_that("tteplan_read_spec converts windows correctly", {
  path <- .write_test_spec()
  on.exit(unlink(path))

  spec <- tteplan_read_spec(path)

  # "lifetime_before_baseline" -> Inf
  expect_equal(spec$exclusion_criteria[[1]]$implementation$window_weeks, Inf)
  expect_equal(spec$exclusion_criteria[[2]]$implementation$window_weeks, Inf)

  # 156L (numeric) -> 156
  expect_equal(spec$exclusion_criteria[[3]]$implementation$window_weeks, 156L)

  # 52L (numeric) -> 52
  expect_equal(spec$confounders[[2]]$implementation$window_weeks, 52L)
})

test_that("tteplan_read_spec errors on missing file", {
  expect_error(
    tteplan_read_spec("/nonexistent/path.yaml"),
    "Spec file not found"
  )
})

test_that("tteplan_read_spec errors on missing required sections", {
  path <- tempfile(fileext = ".yaml")
  # The design keys are present, so the generic check of the required
  # sections is the first stop.
  yaml::write_yaml(
    list(
      study = list(title = "X"),
      period_width = 4L,
      admin_censoring_isoyearweek = "2025-01",
      death_var = "rd_death_any_cause"
    ),
    path
  )
  on.exit(unlink(path))

  expect_error(
    tteplan_read_spec(path),
    "Missing required sections"
  )
})

test_that("tteplan_read_spec errors on missing project_prefix", {
  path <- .write_test_spec(
    overrides = list(
      study = list(title = "No prefix")
    )
  )
  on.exit(unlink(path))

  expect_error(
    tteplan_read_spec(path),
    "project_prefix"
  )
})

test_that("tteplan_read_spec errors on outcome missing implementation variable", {
  path <- .write_test_spec(
    overrides = list(
      outcomes = list(
        list(name = "Bad outcome", implementation = list())
      )
    )
  )
  on.exit(unlink(path))

  expect_error(
    tteplan_read_spec(path),
    "missing implementation\\$variable"
  )
})

test_that("tteplan_read_spec errors on exclusion missing source_variable", {
  path <- .write_test_spec(
    overrides = list(
      exclusion_criteria = list(
        list(
          name = "Bad exclusion",
          implementation = list(window = "lifetime_before_baseline")
        )
      )
    )
  )
  on.exit(unlink(path))

  expect_error(
    tteplan_read_spec(path),
    "missing implementation\\$source_variable"
  )
})

test_that("tteplan_read_spec errors on computed confounder missing source_variable", {
  path <- .write_test_spec(
    overrides = list(
      confounders = list(
        list(
          name = "Bad computed",
          implementation = list(
            variable = "x",
            window = "1 year",
            computed = TRUE
          )
        )
      )
    )
  )
  on.exit(unlink(path))

  expect_error(
    tteplan_read_spec(path),
    "source_variable"
  )
})

# A minimal valid spec with one `open_questions` line appended as YAML text.
# NULL appends nothing, so the key is absent.
.write_oq_spec <- function(yaml_lines = NULL) {
  path <- .write_test_spec()
  if (!is.null(yaml_lines)) {
    cat(yaml_lines, file = path, sep = "\n", append = TRUE)
  }
  return(path)
}

# The warnings of one read whose text names open questions.
.oq_warnings <- function(path) {
  w <- testthat::capture_warnings(tteplan_read_spec(path))
  return(grep("open question", w, value = TRUE, fixed = TRUE))
}

test_that("open_questions [47, 52] loads and warns with both issue numbers", {
  path <- .write_oq_spec("open_questions: [47, 52]")
  on.exit(unlink(path))

  expect_identical(.oq_warnings(path), "2 open question(s) in spec: #47, #52")
  spec <- suppressWarnings(tteplan_read_spec(path))
  expect_identical(spec$open_questions, c(47L, 52L))
})

test_that("open_questions as a block sequence warns the same way", {
  path <- .write_oq_spec(c("open_questions:", "  - 7"))
  on.exit(unlink(path))

  expect_identical(.oq_warnings(path), "1 open question(s) in spec: #7")
})

test_that("an absent or empty open_questions gives no open-question warning", {
  for (lines in list(NULL, "open_questions: []", "open_questions:")) {
    path <- .write_oq_spec(lines)
    expect_identical(.oq_warnings(path), character(0))
    expect_no_error(suppressWarnings(tteplan_read_spec(path)))
    unlink(path)
  }
})

test_that("the retired open_questions block form is refused, naming the new form", {
  path <- .write_oq_spec(c(
    "open_questions:",
    "  - question: Should we do X?",
    "    status: open",
    "    resolution: none yet"
  ))
  on.exit(unlink(path))

  expect_error(
    tteplan_read_spec(path),
    "open_questions MUST be a list of positive integers, the GitHub issue numbers",
    fixed = TRUE
  )
  expect_error(
    tteplan_read_spec(path),
    "entry 1 is a mapping.",
    fixed = TRUE
  )
  expect_error(
    tteplan_read_spec(path),
    "Example: open_questions: [12, 15]",
    fixed = TRUE
  )
})

test_that("open_questions refuses every entry that is not a positive integer", {
  cases <- list(
    "open_questions: [0]" = "entry 1 is the value 0.",
    "open_questions: [47, -3]" = "entry 2 is the value -3.",
    "open_questions: [1.5]" = "entry 1 is the value 1.5.",
    "open_questions: [47.5, 52.5]" = "entry 2 is the value 52.5.",
    "open_questions: [abc]" = "entry 1 is the string \"abc\".",
    "open_questions: ['47']" = "entry 1 is the string \"47\".",
    "open_questions: [true]" = "entry 1 is the value TRUE.",
    "open_questions: [47, ~]" = "entry 2 is empty, or a number YAML cannot read as an integer.",
    "open_questions: [.inf]" = "entry 1 is the value Inf.",
    "open_questions: [3000000000]" = "entry 1 is empty, or a number YAML cannot read as an integer.",
    "open_questions: [2147483648.0]" = "entry 1 is the value 2147483648.",
    "open_questions: [[47, 52]]" = "entry 1 is a sequence.",
    "open_questions: {a: 47}" = "open_questions is a mapping."
  )
  for (line in names(cases)) {
    path <- .write_oq_spec(line)
    err <- tryCatch(
      {
        suppressWarnings(tteplan_read_spec(path))
        "no error"
      },
      error = function(e) return(conditionMessage(e))
    )
    unlink(path)
    expect_true(
      grepl("MUST be a list of positive integers", err, fixed = TRUE),
      label = paste(line, "->", err)
    )
    expect_true(
      grepl(cases[[line]], err, fixed = TRUE),
      label = paste(line, "->", err)
    )
  }
})

test_that("open_questions accepts 2147483647, the largest R integer", {
  path <- .write_oq_spec("open_questions: [2147483647]")
  on.exit(unlink(path))

  expect_no_error(suppressWarnings(tteplan_read_spec(path)))
  expect_identical(.oq_warnings(path), "1 open question(s) in spec: #2147483647")
})

test_that("the scalar form open_questions: 12 is refused, and [12] and - 12 load", {
  # yaml gives the same R object for `12` and `[12]`, so only the text differs.
  for (line in c("open_questions: 12", "open_questions: 12  # see issue")) {
    path <- .write_oq_spec(line)
    err <- tryCatch(
      {
        suppressWarnings(tteplan_read_spec(path))
        "no error"
      },
      error = function(e) return(conditionMessage(e))
    )
    unlink(path)
    expect_true(
      grepl(
        "open_questions MUST be a list of positive integers, the GitHub issue numbers",
        err,
        fixed = TRUE
      ),
      label = paste(line, "->", err)
    )
    expect_true(
      grepl("Example: open_questions: [12, 15]", err, fixed = TRUE),
      label = paste(line, "->", err)
    )
  }

  for (lines in list(
    "open_questions: [12]",
    "open_questions: [12]  # see issue",
    c("open_questions:", "  - 12"),
    c("open_questions:  # see issue", "  - 12")
  )) {
    path <- .write_oq_spec(lines)
    expect_no_error(suppressWarnings(tteplan_read_spec(path)))
    expect_identical(
      .oq_warnings(path),
      "1 open question(s) in spec: #12",
      label = paste(lines, collapse = " / ")
    )
    unlink(path)
  }
})


# =============================================================================
# tteplan_apply_exclusions tests
# =============================================================================

test_that("tteplan_apply_exclusions creates eligible column", {
  path <- .write_test_spec()
  on.exit(unlink(path))
  spec <- suppressWarnings(tteplan_read_spec(path))
  skeleton <- .make_test_skeleton()

  enrollment_spec <- list(enrollment_id = "01")
  result <- tteplan_apply_exclusions(skeleton, spec, enrollment_spec)

  expect_true("eligible" %in% names(result))
  expect_true("eligible_isoyears" %in% names(result))
  expect_true("eligible_age" %in% names(result))
  expect_type(result$eligible, "logical")
})

test_that("tteplan_apply_exclusions applies age range correctly", {
  path <- .write_test_spec()
  on.exit(unlink(path))
  spec <- suppressWarnings(tteplan_read_spec(path))
  skeleton <- .make_test_skeleton()

  enrollment_spec <- list(enrollment_id = "01")
  result <- tteplan_apply_exclusions(skeleton, spec, enrollment_spec)

  # Person 1 (age 55) should pass age check, person 2 (age 45) should fail
  expect_true(all(result[id == 1, eligible_age]))
  expect_true(all(!result[id == 2, eligible_age]))
})

test_that("tteplan_apply_exclusions errors on unknown enrollment_id", {
  path <- .write_test_spec()
  on.exit(unlink(path))
  spec <- suppressWarnings(tteplan_read_spec(path))
  skeleton <- .make_test_skeleton()

  expect_error(
    tteplan_apply_exclusions(skeleton, spec, list(enrollment_id = "99")),
    "not found"
  )
})

test_that("tteplan_apply_exclusions sets eligible_cols attribute", {
  path <- .write_test_spec()
  on.exit(unlink(path))
  spec <- suppressWarnings(tteplan_read_spec(path))
  skeleton <- .make_test_skeleton()

  enrollment_spec <- list(enrollment_id = "01")
  result <- tteplan_apply_exclusions(skeleton, spec, enrollment_spec)

  eligible_cols <- attr(result, "eligible_cols")
  expect_type(eligible_cols, "character")
  expect_true(length(eligible_cols) >= 2)
  expect_true("eligible_isoyears" %in% eligible_cols)
  expect_true("eligible_age" %in% eligible_cols)
})


# =============================================================================
# .s1_compute_attrition tests
# =============================================================================

test_that(".s1_compute_attrition returns long-format cumulative attrition", {
  # 3 people, 4 weeks each; different eligibility profiles

  dt <- data.table::data.table(
    id = rep(1:3, each = 4),
    isoyearweek = rep(paste0("2015-0", 1:4), 3),
    period_id = rep(0L, 12),
    eligible_isoyears = rep(TRUE, 12),
    eligible_age = c(
      rep(TRUE, 4), # person 1: passes age
      rep(TRUE, 4), # person 2: passes age
      rep(FALSE, 4) # person 3: fails age
    ),
    eligible_no_event_everbefore = c(
      rep(TRUE, 4), # person 1: passes
      rep(FALSE, 4), # person 2: fails event check
      rep(TRUE, 4) # person 3: passes event check (but already failed age)
    ),
    rd_intervention = rep(c(TRUE, FALSE), 6)
  )

  result <- swereg:::.s1_compute_attrition(
    dt,
    c("eligible_isoyears", "eligible_age", "eligible_no_event_everbefore"),
    "id"
  )

  expect_s3_class(result, "data.table")
  expect_true(all(
    c(
      "enrollment_period_id",
      "criterion",
      "n_persons",
      "n_person_trials",
      "n_intervention",
      "n_comparator"
    ) %in%
      names(result)
  ))

  # Per-criterion rows include both per-trial (enrollment_period_id = 0L) and global
  # (enrollment_period_id = NA) entries; this test has a single trial so each criterion
  # yields exactly 2 rows with identical counts.
  # After eligible_isoyears: all 3 persons pass
  r1 <- result[criterion == "eligible_isoyears"]
  expect_equal(nrow(r1), 2L)
  expect_equal(unique(r1$n_persons), 3L)
  expect_equal(unique(r1$n_person_trials), 3L)

  # After eligible_age: 2 persons pass (person 3 excluded)
  r2 <- result[criterion == "eligible_age"]
  expect_equal(unique(r2$n_persons), 2L)
  expect_equal(unique(r2$n_person_trials), 2L)

  # After eligible_no_event_everbefore: 1 person passes (person 2 also excluded)
  r3 <- result[criterion == "eligible_no_event_everbefore"]
  expect_equal(unique(r3$n_persons), 1L)
  expect_equal(unique(r3$n_person_trials), 1L)
})

test_that(".s1_compute_attrition groups by period into enrollment_period_id", {
  dt <- data.table::data.table(
    id = rep(1:2, each = 4),
    isoyearweek = rep(paste0("2015-0", 1:4), 2),
    period_id = rep(c(0L, 0L, 1L, 1L), 2),
    eligible_isoyears = rep(TRUE, 8),
    eligible_age = c(
      TRUE,
      TRUE,
      TRUE,
      TRUE, # person 1: all pass
      TRUE,
      TRUE,
      FALSE,
      FALSE # person 2: fails in trial 1
    ),
    rd_intervention = rep(c(TRUE, FALSE), each = 4)
  )

  result <- swereg:::.s1_compute_attrition(
    dt,
    c("eligible_isoyears", "eligible_age"),
    "id"
  )

  # After eligible_isoyears: two per-trial rows plus one NA-enrollment_period_id global
  r_iso <- result[criterion == "eligible_isoyears"]
  expect_equal(nrow(r_iso), 3L)
  expect_equal(nrow(r_iso[!is.na(enrollment_period_id)]), 2L)

  # After eligible_age, per-trial: trial 0 has 2 persons, trial 1 has 1
  r_age <- result[criterion == "eligible_age"]
  expect_equal(
    r_age[!is.na(enrollment_period_id) & enrollment_period_id == 0L, n_persons],
    2L
  )
  expect_equal(
    r_age[!is.na(enrollment_period_id) & enrollment_period_id == 1L, n_persons],
    1L
  )
})

test_that(".s1_compute_attrition emits NA-enrollment_period_id global rows with true uniqueN", {
  # Two persons who both enter two sequential trials. Per-trial uniqueN
  # summed = 4 (double-counted), but true uniqueN = 2. The NA-enrollment_period_id
  # global row must report 2, not 4.
  dt <- data.table::data.table(
    id = rep(c(1L, 2L), each = 4),
    isoyearweek = rep(paste0("2015-0", 1:4), 2),
    period_id = rep(c(0L, 0L, 1L, 1L), 2),
    eligible_isoyears = rep(TRUE, 8),
    rd_intervention = c(rep(TRUE, 4), rep(FALSE, 4))
  )
  result <- swereg:::.s1_compute_attrition(dt, "eligible_isoyears", "id")

  global <- result[
    is.na(enrollment_period_id) & criterion == "eligible_isoyears"
  ]
  expect_equal(nrow(global), 1L)
  expect_equal(global$n_persons, 2L) # true uniqueN across trials
  expect_equal(global$n_person_trials, 4L) # 2 persons x 2 trials

  per_trial <- result[
    !is.na(enrollment_period_id) & criterion == "eligible_isoyears"
  ]
  expect_equal(sum(per_trial$n_persons), 4L) # inflated sum (what we are replacing)
})


test_that("tteplan_apply_exclusions applies additional_exclusion criteria", {
  path <- .write_test_spec(
    overrides = list(
      enrollments = list(
        list(
          id = "01",
          name = "Test enrollment",
          observed_var = list(sentinel = "row_presence"),
          intervention_tolerance_weeks = 0L,
          comparator_tolerance_weeks = 0L,
          additional_inclusion = list(
            list(
              name = "Age 50-60",
              type = "age_range",
              min = 50,
              max = 60,
              implementation = list(variable = "rd_age_continuous")
            )
          ),
          additional_exclusion = list(
            list(
              name = "Prior event B",
              implementation = list(
                source_variable = "diag_event_b",
                window = "lifetime_before_baseline",
                computed = TRUE
              )
            )
          ),
          treatment = list(
            implementation = list(
              variable = "rd_exposure",
              intervention_value = "treated",
              comparator_value = "control",
              comparator_to_intervention_ratio = 2L,
              seed = 42L
            )
          )
        )
      )
    )
  )
  on.exit(unlink(path))
  spec <- tteplan_read_spec(path)
  skeleton <- .make_test_skeleton()

  enrollment_spec <- list(enrollment_id = "01")
  result <- tteplan_apply_exclusions(skeleton, spec, enrollment_spec)

  expect_true("eligible_no_diag_event_b_everbefore" %in% names(result))
  expect_true("eligible" %in% names(result))
})


# =============================================================================
# tteplan_read_spec additional_exclusion validation tests
# =============================================================================

test_that("tteplan_read_spec validates additional_exclusion entries", {
  # Missing implementation$source_variable
  path <- .write_test_spec(
    overrides = list(
      enrollments = list(
        list(
          id = "01",
          name = "Test enrollment",
          observed_var = list(sentinel = "row_presence"),
          intervention_tolerance_weeks = 0L,
          comparator_tolerance_weeks = 0L,
          additional_inclusion = list(
            list(
              name = "Age 50-60",
              type = "age_range",
              min = 50,
              max = 60,
              implementation = list(variable = "rd_age_continuous")
            )
          ),
          additional_exclusion = list(
            list(
              name = "Bad exclusion",
              implementation = list(window = "lifetime_before_baseline")
            )
          ),
          treatment = list(
            implementation = list(
              variable = "rd_exposure",
              intervention_value = "treated",
              comparator_value = "control",
              comparator_to_intervention_ratio = 2L,
              seed = 42L
            )
          )
        )
      )
    )
  )
  on.exit(unlink(path))

  expect_error(
    tteplan_read_spec(path),
    "additional_exclusion.*missing implementation\\$source_variable"
  )
})

test_that("tteplan_read_spec errors on additional_exclusion missing window", {
  path <- .write_test_spec(
    overrides = list(
      enrollments = list(
        list(
          id = "01",
          name = "Test enrollment",
          observed_var = list(sentinel = "row_presence"),
          intervention_tolerance_weeks = 0L,
          comparator_tolerance_weeks = 0L,
          additional_inclusion = list(
            list(
              name = "Age 50-60",
              type = "age_range",
              min = 50,
              max = 60,
              implementation = list(variable = "rd_age_continuous")
            )
          ),
          additional_exclusion = list(
            list(
              name = "Bad exclusion",
              implementation = list(source_variable = "diag_event_b")
            )
          ),
          treatment = list(
            implementation = list(
              variable = "rd_exposure",
              intervention_value = "treated",
              comparator_value = "control",
              comparator_to_intervention_ratio = 2L,
              seed = 42L
            )
          )
        )
      )
    )
  )
  on.exit(unlink(path))

  expect_error(
    tteplan_read_spec(path),
    "additional_exclusion.*missing implementation\\$window"
  )
})

test_that("tteplan_read_spec converts additional_exclusion windows", {
  path <- .write_test_spec(
    overrides = list(
      enrollments = list(
        list(
          id = "01",
          name = "Test enrollment",
          observed_var = list(sentinel = "row_presence"),
          intervention_tolerance_weeks = 0L,
          comparator_tolerance_weeks = 0L,
          additional_inclusion = list(
            list(
              name = "Age 50-60",
              type = "age_range",
              min = 50,
              max = 60,
              implementation = list(variable = "rd_age_continuous")
            )
          ),
          additional_exclusion = list(
            list(
              name = "Prior event B",
              implementation = list(
                source_variable = "diag_event_b",
                window = "lifetime_before_baseline",
                computed = TRUE
              )
            )
          ),
          treatment = list(
            implementation = list(
              variable = "rd_exposure",
              intervention_value = "treated",
              comparator_value = "control",
              comparator_to_intervention_ratio = 2L,
              seed = 42L
            )
          )
        )
      )
    )
  )
  on.exit(unlink(path))

  spec <- tteplan_read_spec(path)
  expect_equal(
    spec$enrollments[[1]]$additional_exclusion[[1]]$implementation$window_weeks,
    Inf
  )
})


# =============================================================================
# tteplan_validate_spec additional_exclusion tests
# =============================================================================

test_that("tteplan_validate_spec catches missing additional_exclusion source_variable", {
  path <- .write_test_spec(
    overrides = list(
      enrollments = list(
        list(
          id = "01",
          name = "Test enrollment",
          observed_var = list(sentinel = "row_presence"),
          intervention_tolerance_weeks = 0L,
          comparator_tolerance_weeks = 0L,
          additional_inclusion = list(
            list(
              name = "Age 50-60",
              type = "age_range",
              min = 50,
              max = 60,
              implementation = list(variable = "rd_age_continuous")
            )
          ),
          additional_exclusion = list(
            list(
              name = "Nonexistent",
              implementation = list(
                source_variable = "nonexistent_var",
                window = "lifetime_before_baseline",
                computed = TRUE
              )
            )
          ),
          treatment = list(
            implementation = list(
              variable = "rd_exposure",
              intervention_value = "treated",
              comparator_value = "control",
              comparator_to_intervention_ratio = 2L,
              seed = 42L
            )
          )
        )
      )
    )
  )
  on.exit(unlink(path))
  spec <- tteplan_read_spec(path)
  skeleton <- .make_test_skeleton()

  expect_error(
    tteplan_validate_spec(spec, skeleton),
    "additional_exclusion source_variable.*nonexistent_var.*not found"
  )
})


# =============================================================================
# tteplan_apply_derived_confounders tests
# =============================================================================

test_that("tteplan_apply_derived_confounders creates computed columns", {
  path <- .write_test_spec()
  on.exit(unlink(path))
  spec <- suppressWarnings(tteplan_read_spec(path))
  skeleton <- .make_test_skeleton()

  result <- tteplan_apply_derived_confounders(skeleton, spec)

  expect_true("rd_no_rx_drug_52wk" %in% names(result))
  expect_type(result$rd_no_rx_drug_52wk, "logical")
})

test_that("tteplan_apply_derived_confounders skips non-computed confounders", {
  path <- .write_test_spec(
    overrides = list(
      confounders = list(
        list(
          name = "Age",
          implementation = list(variable = "rd_age_continuous")
        )
      )
    )
  )
  on.exit(unlink(path))
  spec <- suppressWarnings(tteplan_read_spec(path))
  skeleton <- .make_test_skeleton()

  n_cols_before <- ncol(skeleton)
  result <- tteplan_apply_derived_confounders(skeleton, spec)
  expect_equal(ncol(result), n_cols_before)
})

test_that("tteplan_apply_derived_confounders handles NULL confounders", {
  path <- .write_test_spec(overrides = list(confounders = NULL))
  on.exit(unlink(path))
  spec <- suppressWarnings(tteplan_read_spec(path))
  skeleton <- .make_test_skeleton()

  result <- tteplan_apply_derived_confounders(skeleton, spec)
  expect_identical(result, skeleton)
})


# =============================================================================
# tteplan_from_spec_and_registrystudy tests
# =============================================================================

# Helper: create a mock object with $skeleton_files for testing
.mock_study <- function(skeleton_files) {
  list(skeleton_files = skeleton_files)
}

test_that("tteplan_from_spec_and_registrystudy creates correct ETT grid", {
  path <- .write_test_spec()
  dirs <- .spec_dirs(path)
  on.exit(unlink(dirname(path), recursive = TRUE), add = TRUE)

  study <- .mock_study(c("/tmp/skel_001.qs2", "/tmp/skel_002.qs2"))
  plan <- tteplan_from_spec_and_registrystudy(
    study = study,
    candidate_dir_spec = dirs$candidate_dir_spec,
    candidate_dir_tteplan = dirs$candidate_dir_tteplan,
    candidate_dir_results = dirs$candidate_dir_results,
    spec_version = "v001",
    check_skeletons = FALSE
  )

  expect_s3_class(plan, "TTEPlan")
  # 1 enrollment x 2 outcomes x 2 follow-ups = 4 ETTs
  expect_equal(nrow(plan$ett), 4)
  expect_equal(plan$project_prefix, "test_project")
})

test_that("tteplan_from_spec_and_registrystudy stores treatment_impl in ETT", {
  path <- .write_test_spec()
  dirs <- .spec_dirs(path)
  on.exit(unlink(dirname(path), recursive = TRUE), add = TRUE)

  study <- .mock_study("/tmp/skel.qs2")
  plan <- tteplan_from_spec_and_registrystudy(
    study = study,
    candidate_dir_spec = dirs$candidate_dir_spec,
    candidate_dir_tteplan = dirs$candidate_dir_tteplan,
    candidate_dir_results = dirs$candidate_dir_results,
    spec_version = "v001",
    check_skeletons = FALSE
  )

  expect_true("treatment_impl" %in% names(plan$ett))
  expect_true("comparator_to_intervention_ratio" %in% names(plan$ett))
  expect_true("seed" %in% names(plan$ett))

  # Check values
  expect_equal(plan$ett$comparator_to_intervention_ratio[1], 2L)
  expect_equal(plan$ett$seed[1], 42L)
  expect_equal(plan$ett$treatment_impl[[1]]$variable, "rd_exposure")
  expect_equal(plan$ett$treatment_impl[[1]]$intervention_value, "treated")
})

test_that("tteplan_from_spec_and_registrystudy passes treatment_impl through enrollment_spec", {
  path <- .write_test_spec()
  dirs <- .spec_dirs(path)
  on.exit(unlink(dirname(path), recursive = TRUE), add = TRUE)

  study <- .mock_study("/tmp/skel.qs2")
  plan <- tteplan_from_spec_and_registrystudy(
    study = study,
    candidate_dir_spec = dirs$candidate_dir_spec,
    candidate_dir_tteplan = dirs$candidate_dir_tteplan,
    candidate_dir_results = dirs$candidate_dir_results,
    spec_version = "v001",
    check_skeletons = FALSE
  )

  es <- plan[[1]]
  expect_equal(es$treatment_impl$variable, "rd_exposure")
  expect_equal(es$treatment_impl$intervention_value, "treated")
  expect_equal(es$comparator_to_intervention_ratio, 2L)
  expect_equal(es$seed, 42L)
})

test_that("tteplan_from_spec_and_registrystudy extracts confounder_vars", {
  path <- .write_test_spec()
  dirs <- .spec_dirs(path)
  on.exit(unlink(dirname(path), recursive = TRUE), add = TRUE)

  study <- .mock_study("/tmp/skel.qs2")
  plan <- tteplan_from_spec_and_registrystudy(
    study = study,
    candidate_dir_spec = dirs$candidate_dir_spec,
    candidate_dir_tteplan = dirs$candidate_dir_tteplan,
    candidate_dir_results = dirs$candidate_dir_results,
    spec_version = "v001",
    check_skeletons = FALSE
  )

  es <- plan[[1]]
  expect_equal(
    es$design$confounder_vars,
    c("rd_age_continuous", "rd_no_rx_drug_52wk")
  )
})


# =============================================================================
# .convert_window tests
# =============================================================================

test_that(".convert_window handles all formats", {
  expect_equal(swereg:::.convert_window("lifetime_before_baseline"), Inf)
  expect_equal(swereg:::.convert_window("1 year"), 52L)
  expect_equal(swereg:::.convert_window("3 years"), 156L)
  expect_equal(swereg:::.convert_window("10 years"), 520L)
  # Numeric input (preferred format)
  expect_equal(swereg:::.convert_window(52), 52L)
  expect_equal(swereg:::.convert_window(156L), 156L)
  expect_error(swereg:::.convert_window("unknown"), "Cannot parse window")
})


# =============================================================================
# tteplan_from_spec_and_registrystudy stores spec on plan
# =============================================================================

test_that("tteplan_from_spec_and_registrystudy stores spec on plan", {
  path <- .write_test_spec()
  dirs <- .spec_dirs(path)
  on.exit(unlink(dirname(path), recursive = TRUE), add = TRUE)

  study <- .mock_study("/tmp/skel.qs2")
  plan <- tteplan_from_spec_and_registrystudy(
    study = study,
    candidate_dir_spec = dirs$candidate_dir_spec,
    candidate_dir_tteplan = dirs$candidate_dir_tteplan,
    candidate_dir_results = dirs$candidate_dir_results,
    spec_version = "v001",
    check_skeletons = FALSE
  )

  expect_false(is.null(plan$spec))
  expect_equal(plan$spec$study$implementation$project_prefix, "test_project")
})


# =============================================================================
# s1_generate_enrollments_and_ipw default callback
# =============================================================================

test_that("s1_generate_enrollments_and_ipw errors when no spec", {
  plan <- TTEPlan$new(
    project_prefix = "test",
    skeleton_files = "/tmp/skel.qs2",
    global_max_isoyearweek = "2020-52"
  )
  plan$add_one_ett(
    enrollment_id = "01",
    outcome_var = "death",
    outcome_name = "Death",
    follow_up = 52,
    confounder_vars = c("age"),
    time_treatment_var = "rd_intervention",
    eligible_var = "eligible",
    argset = list(age_group = "50_60", age_min = 50, age_max = 60)
  )

  expect_error(
    plan$s1_generate_enrollments_and_ipw(
      output_dir = tempdir(),
      check_skeletons = FALSE
    ),
    "plan has no spec"
  )
})


# =============================================================================
# tteplan_validate_spec tests
# =============================================================================

test_that("tteplan_validate_spec passes on valid spec + skeleton", {
  path <- .write_test_spec()
  on.exit(unlink(path))
  spec <- tteplan_read_spec(path)
  skeleton <- .make_test_skeleton()

  expect_message(
    result <- tteplan_validate_spec(spec, skeleton),
    "Spec validation passed"
  )
  expect_true(result)
})

test_that("tteplan_validate_spec errors on missing exclusion source_variable", {
  path <- .write_test_spec()
  on.exit(unlink(path))
  spec <- tteplan_read_spec(path)
  skeleton <- .make_test_skeleton()
  skeleton[, diag_event_a := NULL]

  expect_error(
    tteplan_validate_spec(spec, skeleton),
    "exclusion_criteria.*source_variable.*diag_event_a.*not found"
  )
})

test_that("tteplan_validate_spec errors on missing outcome variable", {
  path <- .write_test_spec()
  on.exit(unlink(path))
  spec <- tteplan_read_spec(path)
  skeleton <- .make_test_skeleton()
  skeleton[, diag_event_b := NULL]

  expect_error(
    tteplan_validate_spec(spec, skeleton),
    "outcomes.*diag_event_b.*not found"
  )
})

test_that("tteplan_validate_spec errors on missing source_variable for computed confounders", {
  path <- .write_test_spec()
  on.exit(unlink(path))
  spec <- tteplan_read_spec(path)
  skeleton <- .make_test_skeleton()
  skeleton[, rx_drug := NULL]

  expect_error(
    tteplan_validate_spec(spec, skeleton),
    "source_variable.*rx_drug.*not found"
  )
})

test_that("tteplan_validate_spec skips variable check for computed confounders", {
  # rd_no_rx_drug_52wk is a computed variable -- it won't exist in skeleton
  # but that's OK, validation should only check source_variable
  path <- .write_test_spec()
  on.exit(unlink(path))
  spec <- tteplan_read_spec(path)
  skeleton <- .make_test_skeleton()

  # rd_no_rx_drug_52wk is NOT in skeleton -- should still pass
  expect_false("rd_no_rx_drug_52wk" %in% names(skeleton))
  expect_message(
    tteplan_validate_spec(spec, skeleton),
    "Spec validation passed"
  )
})

test_that("tteplan_validate_spec errors on missing treatment variable", {
  path <- .write_test_spec()
  on.exit(unlink(path))
  spec <- tteplan_read_spec(path)
  skeleton <- .make_test_skeleton()
  skeleton[, rd_exposure := NULL]

  expect_error(
    tteplan_validate_spec(spec, skeleton),
    "treatment variable.*rd_exposure.*not found"
  )
})

test_that("tteplan_validate_spec errors on wrong treatment values", {
  path <- .write_test_spec()
  on.exit(unlink(path))
  spec <- tteplan_read_spec(path)
  skeleton <- .make_test_skeleton()
  # Replace values so intervention_value "treated" is missing
  skeleton[, rd_exposure := "other"]

  expect_error(
    tteplan_validate_spec(spec, skeleton),
    "intervention_value.*treated.*not found"
  )
})

test_that("tteplan_validate_spec errors on category mismatches", {
  path <- .write_test_spec(
    overrides = list(
      confounders = list(
        list(
          name = "Education",
          categories = list("primary", "secondary"),
          implementation = list(variable = "rd_education")
        )
      )
    )
  )
  on.exit(unlink(path))
  spec <- tteplan_read_spec(path)
  skeleton <- .make_test_skeleton()
  skeleton[,
    rd_education := c(
      rep("primary", 5),
      rep("university", 5)
    )
  ]

  # "university" is in data but not spec (error), "secondary" is in spec but not data (warning)
  expect_warning(
    expect_error(
      tteplan_validate_spec(spec, skeleton),
      "values in data but not spec.*university"
    ),
    "values in spec but not data.*secondary"
  )
})

test_that("tteplan_validate_spec collects ALL issues before warning", {
  path <- .write_test_spec()
  on.exit(unlink(path))
  spec <- tteplan_read_spec(path)
  skeleton <- .make_test_skeleton()
  # Remove both outcome columns
  skeleton[, diag_event_a := NULL]
  skeleton[, diag_event_b := NULL]

  e <- tryCatch(tteplan_validate_spec(spec, skeleton), error = function(e) e)
  # Both outcomes should be reported
  expect_match(e$message, "diag_event_a")
  expect_match(e$message, "diag_event_b")
  # Should report total error count
  expect_match(e$message, "error\\(s\\)")
})

test_that("tteplan_validate_spec errors on non-data.table input", {
  path <- .write_test_spec()
  on.exit(unlink(path))
  spec <- tteplan_read_spec(path)

  expect_error(
    tteplan_validate_spec(spec, data.frame(x = 1)),
    "must be a data.table"
  )
})


# =============================================================================
# lifetime_before_and_after_baseline tests
# =============================================================================

test_that("tteplan_read_spec accepts lifetime_before_and_after_baseline window", {
  path <- .write_test_spec(
    overrides = list(
      exclusion_criteria = list(
        list(
          name = "Gender dysphoria (F64)",
          implementation = list(
            source_variable = "diag_gd",
            window = "lifetime_before_and_after_baseline"
          )
        )
      )
    )
  )
  on.exit(unlink(path))

  spec <- tteplan_read_spec(path)

  # Should NOT have window_weeks (person-level, not converted)
  expect_null(spec$exclusion_criteria[[1]]$implementation$window_weeks)
  expect_equal(
    spec$exclusion_criteria[[1]]$implementation$window,
    "lifetime_before_and_after_baseline"
  )
})

test_that("tteplan_apply_exclusions handles lifetime_before_and_after_baseline", {
  path <- .write_test_spec(
    overrides = list(
      exclusion_criteria = list(
        list(
          name = "Gender dysphoria (F64)",
          implementation = list(
            source_variable = "diag_gd",
            window = "lifetime_before_and_after_baseline"
          )
        )
      )
    )
  )
  on.exit(unlink(path))
  spec <- tteplan_read_spec(path)

  # 2 people, 5 weeks each. Person 2 has diag_gd at week 4 only.
  skeleton <- data.table::data.table(
    id = rep(c(1L, 2L), each = 5),
    isoyear = rep(2015L, 10),
    isoyearweek = rep(paste0("2015-0", 1:5), 2),
    rd_age_continuous = rep(c(55, 55), each = 5),
    diag_gd = c(
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      TRUE,
      FALSE
    ),
    rd_exposure = rep("control", 10)
  )

  enrollment_spec <- list(enrollment_id = "01")
  result <- tteplan_apply_exclusions(skeleton, spec, enrollment_spec)

  col <- "eligible_no_diag_gd_lifetime_before_and_after_baseline"
  expect_true(col %in% names(result))

  # Person 1: no events -> all eligible

  expect_true(all(result[id == 1, get(col)]))

  # Person 2: event at week 4 -> ALL rows ineligible (person-level)
  expect_true(all(!result[id == 2, get(col)]))
})


# =============================================================================
# TTEPlan$print_spec_summary tests
# =============================================================================

# Helper: build a TTEPlan with a spec for print_spec_summary / compare_codes tests
.make_plan_with_spec <- function(spec) {
  plan <- TTEPlan$new(
    project_prefix = spec$study$implementation$project_prefix,
    skeleton_files = "/tmp/skel.qs2",
    global_max_isoyearweek = "2020-52"
  )
  plan$spec <- spec
  # Add at least one ETT so enrollment_spec works
  for (enr in spec$enrollments) {
    age_min <- NULL
    age_max <- NULL
    for (ai in enr$additional_inclusion) {
      if (identical(ai$type, "age_range")) {
        age_min <- ai$min
        age_max <- ai$max
      }
    }
    for (out in spec$outcomes) {
      for (fu in spec$follow_up) {
        plan$add_one_ett(
          enrollment_id = enr$id,
          outcome_var = out$implementation$variable,
          outcome_name = out$name,
          follow_up = fu$weeks,
          confounder_vars = "rd_age",
          time_treatment_var = "rd_intervention",
          eligible_var = "eligible",
          argset = list(
            age_group = paste0(age_min, "_", age_max),
            age_min = age_min,
            age_max = age_max
          )
        )
      }
    }
  }
  plan
}

test_that("print_spec_summary prints expected sections", {
  spec <- list(
    study = list(
      title = "Effect of treatment X on outcome Y",
      design = "Sequential target trial emulation",
      principal_investigator = "A. Researcher",
      implementation = list(project_prefix = "myproject")
    ),
    inclusion_criteria = list(isoyears = c(1990, 1999)),
    exclusion_criteria = list(
      list(
        name = "Gender dysphoria (ICD-10 F64)",
        implementation = list(
          source_variable = "osdc_f64",
          window = "lifetime_before_and_after_baseline"
        )
      ),
      list(
        name = "Prior diabetes mellitus (ICD-10 E10-E14)",
        implementation = list(source_variable = "osdc_e10_to_e14", window = 104)
      )
    ),
    confounders = list(
      list(
        name = "Age (continuous)",
        implementation = list(variable = "rd_age")
      ),
      list(
        name = "Education level",
        categories = list("primary", "secondary", "university"),
        implementation = list(variable = "rd_edu")
      )
    ),
    outcomes = list(
      list(
        name = "Diabetes mellitus (E10-E14)",
        implementation = list(variable = "osdc_e10_to_e14")
      ),
      list(
        name = "Lipid-lowering medication (ATC C10A)",
        implementation = list(variable = "rx_c10a")
      )
    ),
    follow_up = list(
      list(label = "1 year", weeks = 52),
      list(label = "3 years", weeks = 156)
    ),
    min_expected_events_per_arm_per_year = 0,
    period_width = 4L,
    admin_censoring_isoyearweek = "2020-52",
    death_var = "rd_death_any_cause",
    enrollments = list(
      list(
        id = "01",
        name = "Drug X vs none, age 30-39",
        additional_inclusion = list(
          list(
            type = "age_range",
            min = 30,
            max = 39,
            implementation = list(variable = "rd_age")
          )
        ),
        treatment = list(
          arms = list(intervention = "Drug X", comparator = "No drug"),
          implementation = list(
            variable = "rd_approach1",
            intervention_value = "systemic",
            comparator_value = "local",
            comparator_to_intervention_ratio = 2,
            seed = 4
          )
        )
      ),
      list(
        id = "02",
        name = "Drug X vs none, age 40-49",
        additional_inclusion = list(
          list(
            type = "age_range",
            min = 40,
            max = 49,
            implementation = list(variable = "rd_age")
          )
        ),
        treatment = list(
          arms = list(intervention = "Drug X", comparator = "No drug"),
          implementation = list(
            variable = "rd_approach1",
            intervention_value = "systemic",
            comparator_value = "local",
            comparator_to_intervention_ratio = 2,
            seed = 4
          )
        )
      )
    )
  )

  plan <- .make_plan_with_spec(spec)
  output <- capture.output(plan$print_spec_summary())
  full <- .strip_ansi(paste(output, collapse = "\n"))

  expect_true(grepl("Target Trial Specification", full))
  expect_true(grepl("Effect of treatment X on outcome Y", full))
  expect_true(grepl("A\\. Researcher", full))
  expect_true(grepl("Sequential target trial emulation", full))
  expect_true(grepl("1990-1999", full))
  expect_true(grepl("30-39", full))
  expect_true(grepl("40-49", full))
  # Exclusion criteria show variable names
  expect_true(grepl("Gender dysphoria", full))
  expect_true(grepl("Variable:\\s+osdc_f64", full))
  expect_true(grepl("lifetime before and after baseline", full))
  expect_true(grepl("Variable:\\s+osdc_e10_to_e14", full))
  expect_true(grepl("2 years before baseline", full))

  # Confounders show variable names on separate line
  expect_true(grepl("Age \\(continuous\\)", full))
  expect_true(grepl("Variable:\\s+rd_age", full))
  expect_true(grepl("Education level", full))
  expect_true(grepl("Variable:\\s+rd_edu", full))
  expect_true(grepl("Categories:\\s+primary, secondary", full))

  # Outcomes show variable names on separate line
  expect_true(grepl("Diabetes mellitus", full))
  expect_true(grepl("Variable:\\s+osdc_e10_to_e14", full))
  expect_true(grepl("Variable:\\s+rx_c10a", full))

  expect_true(grepl("1 year \\(52 weeks\\)", full))
  expect_true(grepl("3 years \\(156 weeks\\)", full))
  expect_true(grepl("01: Drug X vs none, age 30-39", full))

  # Enrollments show treatment sub-block
  expect_true(grepl("Treatment:", full))
  expect_true(grepl("Intervention:\\s+Drug X", full))
  expect_true(grepl("Comparator:\\s+No drug", full))
  expect_true(grepl("Variable:\\s+rd_approach1", full))
})

test_that("print_spec_summary errors without spec", {
  plan <- TTEPlan$new(
    project_prefix = "test",
    skeleton_files = "/tmp/skel.qs2",
    global_max_isoyearweek = "2020-52"
  )
  expect_error(plan$print_spec_summary(), "plan has no spec")
})


# =============================================================================
# print_spec_summary with code_registry annotation tests
# =============================================================================

# Helper: build a code_registry data.table from a list of rows
.make_code_registry <- function(rows) {
  if (length(rows) == 0) {
    return(data.table::data.table(
      name = character(0),
      codes = character(0),
      label = character(0),
      generated_columns = character(0)
    ))
  }
  data.table::rbindlist(rows)
}

test_that("print_spec_summary annotates matched code registry entries", {
  spec <- list(
    study = list(
      title = "Test",
      implementation = list(project_prefix = "test")
    ),
    inclusion_criteria = list(isoyears = c(2010, 2020)),
    exclusion_criteria = list(
      list(
        name = "Prior diabetes",
        implementation = list(source_variable = "osdc_e10_e14", window = 104)
      )
    ),
    confounders = list(
      list(name = "Age", implementation = list(variable = "rd_age_continuous"))
    ),
    outcomes = list(
      list(name = "Diabetes", implementation = list(variable = "osdc_e10_e14")),
      list(
        name = "Lipid-lowering drugs",
        implementation = list(variable = "rx_c10a")
      )
    ),
    follow_up = list(list(label = "1 year", weeks = 52)),
    min_expected_events_per_arm_per_year = 0,
    period_width = 4L,
    admin_censoring_isoyearweek = "2020-52",
    death_var = "rd_death_any_cause",
    enrollments = list(
      list(
        id = "01",
        name = "Test enrollment",
        observed_var = list(sentinel = "row_presence"),
        intervention_tolerance_weeks = 0L,
        comparator_tolerance_weeks = 0L,
        additional_inclusion = list(
          list(
            type = "age_range",
            min = 50,
            max = 60,
            implementation = list(variable = "rd_age_continuous")
          )
        ),
        treatment = list(
          arms = list(intervention = "Drug Y", comparator = "No drug"),
          implementation = list(
            variable = "rd_exposure",
            intervention_value = "yes",
            comparator_value = "no",
            comparator_to_intervention_ratio = 2,
            seed = 1
          )
        )
      )
    )
  )

  plan <- .make_plan_with_spec(spec)
  plan$code_registry <- .make_code_registry(list(
    list(
      name = "e10_e14",
      codes = "E10, E14",
      label = "icd10_codes",
      generated_columns = "ov_e10_e14, sv_e10_e14, dors_e10_e14, can_e10_e14, osdc_e10_e14"
    ),
    list(
      name = "rx_c10a",
      codes = "C10A",
      label = "add_rx",
      generated_columns = "rx_c10a"
    )
  ))

  output <- capture.output(plan$print_spec_summary())
  full <- .strip_ansi(paste(output, collapse = "\n"))

  # Exclusion criteria should show code annotation on Variable: line
  expect_true(grepl(
    "Variable:\\s+osdc_e10_e14 <- E10, E14 \\(icd10_codes\\)",
    full
  ))

  # Outcomes should show code annotations on Variable: line
  expect_true(grepl(
    "Variable:\\s+osdc_e10_e14 <- E10, E14 \\(icd10_codes\\)",
    full
  ))
  expect_true(grepl("Variable:\\s+rx_c10a <- C10A \\(add_rx\\)", full))

  # Non-registry variables should appear without annotation on the same line
  age_line <- .strip_ansi(output[grep("rd_age_continuous", output)[1]])
  expect_false(grepl("icd10_codes", age_line))
})

test_that("print_spec_summary works without code_registry", {
  spec <- list(
    study = list(
      title = "Test",
      implementation = list(project_prefix = "test")
    ),
    inclusion_criteria = list(isoyears = c(2010, 2020)),
    exclusion_criteria = list(),
    confounders = list(),
    outcomes = list(
      list(name = "Event", implementation = list(variable = "event_a"))
    ),
    follow_up = list(list(label = "1 year", weeks = 52)),
    min_expected_events_per_arm_per_year = 0,
    period_width = 4L,
    admin_censoring_isoyearweek = "2020-52",
    death_var = "rd_death_any_cause",
    enrollments = list(
      list(
        id = "01",
        name = "Test",
        additional_inclusion = list(
          list(
            type = "age_range",
            min = 50,
            max = 60,
            implementation = list(variable = "rd_age")
          )
        ),
        treatment = list(
          arms = list(intervention = "A", comparator = "B"),
          implementation = list(
            variable = "rd_exp",
            intervention_value = "a",
            comparator_value = "b",
            comparator_to_intervention_ratio = 2,
            seed = 1
          )
        )
      )
    )
  )

  plan <- .make_plan_with_spec(spec)
  # No code_registry set -- should still print without errors
  output <- capture.output(plan$print_spec_summary())
  full <- paste(output, collapse = "\n")
  expect_true(grepl("event_a", full))
})

test_that("print_spec_summary annotates computed confounder source_variable", {
  spec <- list(
    study = list(
      title = "Test",
      implementation = list(project_prefix = "test")
    ),
    inclusion_criteria = list(isoyears = c(2010, 2020)),
    exclusion_criteria = list(),
    confounders = list(
      list(
        name = "Drug use",
        implementation = list(
          source_variable = "rx_drug",
          window = 52,
          computed = TRUE,
          window_weeks = 52L,
          variable = "rd_no_rx_drug_52wk"
        )
      )
    ),
    outcomes = list(
      list(name = "Event", implementation = list(variable = "event_a"))
    ),
    follow_up = list(list(label = "1 year", weeks = 52)),
    min_expected_events_per_arm_per_year = 0,
    period_width = 4L,
    admin_censoring_isoyearweek = "2020-52",
    death_var = "rd_death_any_cause",
    enrollments = list(
      list(
        id = "01",
        name = "Test",
        additional_inclusion = list(
          list(
            type = "age_range",
            min = 50,
            max = 60,
            implementation = list(variable = "rd_age")
          )
        ),
        treatment = list(
          arms = list(intervention = "A", comparator = "B"),
          implementation = list(
            variable = "rd_exp",
            intervention_value = "a",
            comparator_value = "b",
            comparator_to_intervention_ratio = 2,
            seed = 1
          )
        )
      )
    )
  )

  plan <- .make_plan_with_spec(spec)
  plan$code_registry <- .make_code_registry(list(
    list(
      name = "rx_drug",
      codes = "C10A",
      label = "add_rx",
      generated_columns = "rx_drug"
    )
  ))
  output <- capture.output(plan$print_spec_summary())
  full <- .strip_ansi(paste(output, collapse = "\n"))

  # Computed confounder shows source_variable with code annotation
  expect_true(grepl("rx_drug <- C10A \\(add_rx\\)", full))
})

test_that("print_spec_summary shows date and status from implementation", {
  spec <- list(
    study = list(
      title = "Test",
      implementation = list(
        project_prefix = "test",
        version = "v001",
        date = "2026-02-17",
        status = "draft"
      )
    ),
    inclusion_criteria = list(isoyears = c(2010, 2020)),
    exclusion_criteria = list(),
    confounders = list(),
    outcomes = list(
      list(name = "Event", implementation = list(variable = "event_a"))
    ),
    follow_up = list(list(label = "1 year", weeks = 52)),
    min_expected_events_per_arm_per_year = 0,
    period_width = 4L,
    admin_censoring_isoyearweek = "2020-52",
    death_var = "rd_death_any_cause",
    enrollments = list(
      list(
        id = "01",
        name = "Test",
        additional_inclusion = list(
          list(
            type = "age_range",
            min = 50,
            max = 60,
            implementation = list(variable = "rd_age")
          )
        ),
        treatment = list(
          arms = list(intervention = "A", comparator = "B"),
          implementation = list(
            variable = "rd_exp",
            intervention_value = "a",
            comparator_value = "b",
            comparator_to_intervention_ratio = 2,
            seed = 1
          )
        )
      )
    )
  )

  plan <- .make_plan_with_spec(spec)
  output <- capture.output(plan$print_spec_summary())
  full <- .strip_ansi(paste(output, collapse = "\n"))

  expect_true(grepl("Date:\\s+2026-02-17", full))
  expect_true(grepl("Status:\\s+draft", full))
  expect_true(grepl("Version:\\s*v001", full))
})

test_that(".format_window_human handles all window types", {
  expect_equal(
    swereg:::.format_window_human(list(
      window = "lifetime_before_and_after_baseline"
    )),
    "lifetime before and after baseline"
  )
  expect_equal(
    swereg:::.format_window_human(list(window = "lifetime_before_baseline")),
    "lifetime before baseline"
  )
  expect_equal(
    swereg:::.format_window_human(list(window = 104)),
    "2 years before baseline"
  )
  expect_equal(
    swereg:::.format_window_human(list(window = 52)),
    "1 year before baseline"
  )
  expect_equal(
    swereg:::.format_window_human(list(window = 26)),
    "26 weeks before baseline"
  )
  expect_equal(
    swereg:::.format_window_human(list(window = NULL)),
    "(not specified)"
  )
})


# =============================================================================
# print_target_checklist Item 8 attrition tests
# =============================================================================

test_that("print_target_checklist shows attrition counts in Item 8", {
  spec <- list(
    study = list(
      title = "Test",
      implementation = list(project_prefix = "test")
    ),
    inclusion_criteria = list(isoyears = c(2010, 2020)),
    exclusion_criteria = list(),
    confounders = list(),
    outcomes = list(
      list(name = "Event", implementation = list(variable = "event_a"))
    ),
    follow_up = list(list(label = "1 year", weeks = 52)),
    min_expected_events_per_arm_per_year = 0,
    period_width = 4L,
    admin_censoring_isoyearweek = "2020-52",
    death_var = "rd_death_any_cause",
    enrollments = list(
      list(
        id = "01",
        name = "Test",
        additional_inclusion = list(
          list(
            type = "age_range",
            min = 50,
            max = 60,
            implementation = list(variable = "rd_age")
          )
        ),
        treatment = list(
          arms = list(intervention = "A", comparator = "B"),
          implementation = list(
            variable = "rd_exp",
            intervention_value = "a",
            comparator_value = "b",
            comparator_to_intervention_ratio = 2,
            seed = 1
          )
        )
      )
    )
  )

  plan <- .make_plan_with_spec(spec)

  # Populate enrollment_counts with attrition + matching.
  # Each criterion carries a global row (enrollment_period_id = NA) and the per-trial row
  # it summarises. One trial runs here, so the two hold the same counts.
  # Item 8 reads the global rows, and the assertions below are their numbers.
  plan$enrollment_counts <- list(
    "01" = list(
      attrition = data.table::data.table(
        enrollment_period_id = c(NA_integer_, 0L, NA_integer_, 0L),
        criterion = c(
          "eligible_isoyears",
          "eligible_isoyears",
          "eligible_age",
          "eligible_age"
        ),
        n_persons = c(500L, 500L, 300L, 300L),
        n_person_trials = c(2000L, 2000L, 1200L, 1200L),
        n_intervention = c(800L, 800L, 500L, 500L),
        n_comparator = c(1200L, 1200L, 700L, 700L)
      ),
      matching = data.table::data.table(
        enrollment_period_id = 0L,
        n_intervention_total = 100L,
        n_comparator_total = 200L,
        n_intervention_enrolled = 100L,
        n_comparator_enrolled = 200L
      )
    )
  )

  output <- capture.output(plan$print_target_checklist())
  full <- .strip_ansi(paste(output, collapse = "\n"))

  # Item 8 should show attrition counts, under the step labels the CONSORT
  # box uses, and never the raw step names
  expect_true(grepl(
    "Outside of study years (2010 - 2020):",
    full,
    fixed = TRUE
  ))
  expect_true(grepl("2,000 person-trials", full))
  expect_true(grepl(
    "Outside of age range (50 - 60 years):",
    full,
    fixed = TRUE
  ))
  expect_true(grepl("1,200 person-trials", full))
  expect_false(grepl("eligible_isoyears", full, fixed = TRUE))
  expect_false(grepl("eligible_age", full, fixed = TRUE))

  # Should show matching counts
  expect_true(grepl("100 intervention person-trials", full))
  expect_true(grepl("200 comparator person-trials", full))
})

test_that("print_target_checklist shows placeholder when no enrollment_counts", {
  spec <- list(
    study = list(
      title = "Test",
      implementation = list(project_prefix = "test")
    ),
    inclusion_criteria = list(isoyears = c(2010, 2020)),
    exclusion_criteria = list(),
    confounders = list(),
    outcomes = list(
      list(name = "Event", implementation = list(variable = "event_a"))
    ),
    follow_up = list(list(label = "1 year", weeks = 52)),
    min_expected_events_per_arm_per_year = 0,
    period_width = 4L,
    admin_censoring_isoyearweek = "2020-52",
    death_var = "rd_death_any_cause",
    enrollments = list(
      list(
        id = "01",
        name = "Test",
        additional_inclusion = list(
          list(
            type = "age_range",
            min = 50,
            max = 60,
            implementation = list(variable = "rd_age")
          )
        ),
        treatment = list(
          arms = list(intervention = "A", comparator = "B"),
          implementation = list(
            variable = "rd_exp",
            intervention_value = "a",
            comparator_value = "b",
            comparator_to_intervention_ratio = 2,
            seed = 1
          )
        )
      )
    )
  )

  plan <- .make_plan_with_spec(spec)
  output <- capture.output(plan$print_target_checklist())
  full <- .strip_ansi(paste(output, collapse = "\n"))

  expect_true(grepl("Run.*s1_generate_enrollments_and_ipw.*first", full))
})

# ---------------------------------------------------------------------------
# The skeleton consistency gate
# ---------------------------------------------------------------------------
#
# $assert_skeletons_consistent() documented itself as the pre-flight for
# tteplan_from_spec_and_registrystudy() and nothing called it, so the gate
# could reject the producer after a full rebuild yet never stop the consumer.
# It now runs at plan construction AND at the top of s1, and it fails CLOSED:
# a checking gate that cannot check must not report success.

.preflight_dir <- function(d) {
  ttm_write_spec(file.path(d, "spec_v001.yaml"), "pfl", c("conf_a"))
  return(d)
}

.preflight_study <- function(skel_path, dir_meta, assert = TRUE) {
  s <- list(skeleton_files = skel_path, data_meta_dir = dir_meta)
  if (assert) {
    s$assert_skeletons_consistent <- function(files = NULL) {
      stop("PREFLIGHT RAN", call. = FALSE)
    }
  }
  return(s)
}

test_that("the pre-flight runs before any skeleton is read", {
  d <- .preflight_dir(withr::local_tempdir())
  expect_error(
    swereg::tteplan_from_spec_and_registrystudy(
      study = .preflight_study("nonexistent.qs2", d),
      candidate_dir_spec = d,
      candidate_dir_tteplan = d,
      candidate_dir_results = d,
      spec_version = "v001"
    ),
    "PREFLIGHT RAN"
  )
})

test_that("check_skeletons = FALSE skips it", {
  d <- .preflight_dir(withr::local_tempdir())
  # The skeleton file does not exist, so s0 validates no skeleton and builds
  # the plan. The point is that it gets PAST the pre-flight.
  msg <- tryCatch(
    {
      suppressMessages(swereg::tteplan_from_spec_and_registrystudy(
        study = .preflight_study("nonexistent.qs2", d),
        candidate_dir_spec = d,
        candidate_dir_tteplan = d,
        candidate_dir_results = d,
        spec_version = "v001",
        check_skeletons = FALSE
      ))
      "built"
    },
    error = function(e) conditionMessage(e)
  )
  expect_identical(msg, "built")
})

test_that("a study that cannot be checked FAILS, it does not pass quietly", {
  d <- .preflight_dir(withr::local_tempdir())
  expect_error(
    swereg::tteplan_from_spec_and_registrystudy(
      study = .preflight_study("nonexistent.qs2", d, assert = FALSE),
      candidate_dir_spec = d,
      candidate_dir_tteplan = d,
      candidate_dir_results = d,
      spec_version = "v001"
    ),
    "skeleton store cannot be checked"
  )
})

test_that("check_skeletons must be a scalar logical, not NA", {
  for (bad in list(NA, 1, "yes", c(TRUE, TRUE), NULL)) {
    expect_error(
      swereg:::.assert_skeleton_store(list(), character(0), bad),
      "must be TRUE or FALSE"
    )
  }
})
