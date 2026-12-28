# Regression tests for the swereg#51 fixes. One block per fixed behaviour:
#
# 1. The global attrition rows count only rows with a trial key.
# 2. `windowed_no_obs` treats a missing week as not the value.
# 3. `tteplan_read_spec()` refuses an enrollment without a seed.
# 5. The CONSORT analysis step is labelled administrative censoring.
# 7. TARGET item 7a lists the inclusion criteria of the spec.

skip_if_not_installed("data.table")

# --- 1. global attrition = sum of the per-trial attrition --------------------

# Every person has an annual row, which carries no trial key. Person C has
# only annual rows and enters no trial.
.s51_attrition_skeleton <- function() {
  return(data.table::data.table(
    person_id = c("A", "A", "A", "B", "B", "B", "C", "C", "D", "D"),
    period_id = c(NA, 1L, 2L, NA, 1L, 2L, NA, NA, NA, 1L),
    incl_age = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE),
    excl_x = c(TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE),
    rd_intervention = c(
      FALSE,
      TRUE,
      TRUE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      TRUE
    )
  ))
}

test_that("global attrition person-trials equal the per-trial sum at every step", {
  attr <- swereg:::.s1_compute_attrition(
    skeleton = .s51_attrition_skeleton(),
    eligible_cols = c("incl_age", "excl_x"),
    pid = "person_id"
  )
  glob <- attr[is.na(enrollment_period_id)]
  per <- attr[
    !is.na(enrollment_period_id),
    .(
      n_person_trials = sum(n_person_trials),
      n_intervention = sum(n_intervention),
      n_comparator = sum(n_comparator)
    ),
    by = criterion
  ]
  m <- merge(glob, per, by = "criterion", suffixes = c("_glob", "_per"))
  expect_setequal(m$criterion, c("before_exclusions", "incl_age", "excl_x"))
  expect_identical(m$n_person_trials_glob, m$n_person_trials_per)
  expect_identical(m$n_intervention_glob, m$n_intervention_per)
  expect_identical(m$n_comparator_glob, m$n_comparator_per)
  # Person C has no trial, so the global head count is A, B and D.
  expect_identical(
    glob[criterion == "before_exclusions", n_persons],
    3L
  )
})

# --- 2. windowed_no_obs: a missing week is not the value ---------------------

test_that("windowed_no_obs does not count a missing week as the value", {
  dt <- data.table::data.table(
    id = c(1L, 1L, 1L, 2L, 2L, 2L),
    isoyearweek = c(
      "2008-01",
      "2008-02",
      "2008-03",
      "2008-01",
      "2008-02",
      "2008-03"
    ),
    grp = c(NA, "b", "b", "a", "b", NA)
  )
  specs <- list(
    list(
      col_name = "no_a",
      type = "windowed_no_obs",
      source_var = "grp",
      value = "a",
      window_weeks = 9L
    )
  )
  dt <- swereg:::.tte_apply_eligibility_batch(dt, specs, id_col = "id")
  # Person 1 never has "a": the missing first week MUST NOT make the later
  # weeks NA. Person 2 has "a" in week 1, so weeks 2 and 3 fail.
  expect_identical(dt$no_a, c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE))
})

# --- 3. the seed is required --------------------------------------------------

test_that("tteplan_read_spec() refuses an enrollment without a seed", {
  skip_if_not_installed("yaml")
  path <- withr::local_tempfile(fileext = ".yaml")
  ttm_write_spec(path, "s51", "ri_highrisk")
  spec <- yaml::read_yaml(path)
  expect_false(is.null(spec$enrollments[[1]]$treatment$implementation$seed))
  expect_no_error(swereg::tteplan_read_spec(path))
  spec$enrollments[[1]]$treatment$implementation$seed <- NULL
  yaml::write_yaml(spec, path)
  expect_error(
    swereg::tteplan_read_spec(path),
    "enrollments[1] 'Treated vs control' is missing treatment$implementation$seed",
    fixed = TRUE
  )
})

test_that("the CONSORT analysis step reads deviation at time zero", {
  ec <- list(
    attrition = data.table::data.table(
      enrollment_period_id = NA_integer_,
      criterion = c("before_exclusions", "eligible_age"),
      n_persons = c(100, 80),
      n_person_trials = c(500, 400),
      n_intervention = c(100, 80),
      n_comparator = c(400, 320)
    )
  )
  # The intention-to-treat count equals the eligible cohort, so the whole
  # reduction is the time-zero deviation.
  flow <- swereg:::.build_cohort_flow(
    ec,
    analysis_n = 390,
    itt_n_intervention = 80,
    itt_n_comparator = 320
  )
  expect_identical(
    flow$change_kind[flow$kind == "analysis"],
    paste0(
      "Deviated from assigned strategy at time zero: ",
      "no per-protocol follow-up; included in intention-to-treat"
    )
  )
})

# --- 7. TARGET item 7a lists the spec's inclusion criteria -------------------

test_that("TARGET item 7a lists the inclusion criteria of the spec", {
  skip_if_not_installed("qs2")
  skip_if_not_installed("withr")
  dir <- withr::local_tempdir()
  dir_spec <- file.path(dir, "spec")
  dir_tteplan <- file.path(dir, "tteplan")
  dir_results <- file.path(dir, "results")
  dir_meta <- file.path(dir, "meta")
  for (d in c(dir_spec, dir_tteplan, dir_results, dir_meta)) {
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }
  sk <- ttm_skeleton(
    "A",
    n_persons = 20L,
    date_max = "2016-12-31",
    n_init_periods = 4L
  )
  skel <- file.path(dir_tteplan, "skel_a.qs2")
  qs2::qs_save(sk, skel)
  ttm_write_spec(file.path(dir_spec, "spec_v001.yaml"), "s51", "ri_highrisk", admin = max(sk$isoyearweek, na.rm = TRUE))
  plan <- suppressMessages(swereg::tteplan_from_spec_and_registrystudy(
    study = list(skeleton_files = skel, data_meta_dir = dir_meta),
    candidate_dir_spec = dir_spec,
    candidate_dir_tteplan = dir_tteplan,
    candidate_dir_results = dir_results,
    spec_version = "v001",
    check_skeletons = FALSE
  ))
  txt <- paste(
    utils::capture.output(plan$print_target_checklist()),
    collapse = "\n"
  )
  m <- regexpr(
    "Eligibility \\(6a\\):.*?(?=Treatment strategies \\(6b\\):)",
    txt,
    perl = TRUE
  )
  seg <- regmatches(txt, m)
  expect_length(seg, 1L)
  # The spec holds global ISO years 2016-2021 and, in enrollment '01', an
  # age range of 40-80 on `rd_age_continuous`.
  expect_true(grepl(
    paste0(
      "The inclusion criteria were: ISO years: 2016-2021; in enrollment ",
      "'01', Age: 40-80 (variable: rd_age_continuous). "
    ),
    seg,
    fixed = TRUE
  ))
  expect_false(grepl("calendar year range, age", seg, fixed = TRUE))
})
