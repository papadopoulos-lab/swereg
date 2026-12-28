# A skipped result with no rates or risk differences draws no image.

skip_if_not_installed("data.table")

.fixture_plan_skipped <- function() {
  ett <- data.table::data.table(
    enrollment_id   = c("01", "01"),
    ett_id          = c("ETT00001", "ETT00002"),
    outcome_var     = "osd_a",
    outcome_name    = "Outcome A",
    follow_up       = c(52L, 156L),
    age_min         = 50L,
    age_max         = 59L,
    age_group       = "50_59",
    confounder_vars = "rd_age_continuous",
    person_id_var   = "lopnr",
    treatment_var   = "rd_tx",
    file_imp        = "imp_01.qs2",
    file_raw        = "raw_01.qs2",
    file_analysis   = c("analysis_001.qs2", "analysis_002.qs2"),
    description     = c("ETT00001", "ETT00002")
  )
  plan <- swereg::TTEPlan$new(
    project_prefix = "test",
    skeleton_files = "skel.qs2",
    global_max_isoyearweek = "2020-52",
    ett = ett
  )
  # Every ETT has only the skipped placeholder -- mimics the
  # missing-survey-package failure mode.
  plan$results_ett <- list(
    ETT00001 = list(
      enrollment_id = "01",
      description = "ETT00001",
      irr_pp_trunc = list(skipped = TRUE,
                          reason = "there is no package called 'survey'"),
      irr_pp       = list(skipped = TRUE,
                          reason = "there is no package called 'survey'")
    ),
    ETT00002 = list(
      enrollment_id = "01",
      description = "ETT00002",
      irr_pp_trunc = list(skipped = TRUE,
                          reason = "there is no package called 'survey'"),
      irr_pp       = list(skipped = TRUE,
                          reason = "there is no package called 'survey'")
    )
  )
  plan
}

test_that(".build_forest_df: returns NULL when every IRR is skipped", {
  plan <- .fixture_plan_skipped()
  df <- swereg:::.build_forest_df(
    plan,
    rates_slot = "rates_pp_trunc"
  )
  expect_null(df,
              info = "with all-skipped IRRs, .build_forest_df should return NULL")
})

test_that(".build_forest_df ignores rate ratios without RD or arm totals", {
  plan <- .fixture_plan_skipped()
  plan$results_ett[[1]]$irr_pp_trunc <- list(IRR = 1.0)  # missing lower/upper
  plan$results_ett[[2]]$irr_pp_trunc <- list(IRR = 1.0)
  df <- swereg:::.build_forest_df(
    plan,
    rates_slot = "rates_pp_trunc"
  )
  expect_null(df)
})

test_that(".build_forest_df keeps the arm totals when the rate ratio is skipped", {
  plan <- .fixture_plan_skipped()
  rates_dt <- data.table::data.table(
    rd_tx = c(TRUE, FALSE),
    events_weighted = c(10, 20),
    py_weighted = c(1000, 2000),
    rate_per_100000py = c(1000, 1000)
  )
  data.table::setattr(rates_dt, "treatment_var", "rd_tx")
  plan$results_ett[[2]]$rates_pp_trunc <- rates_dt

  df <- swereg:::.build_forest_df(
    plan,
    rates_slot = "rates_pp_trunc"
  )
  expect_false(is.null(df))
  expect_equal(nrow(df), 1L)
  expect_equal(df$ett_id, "ETT00002")
})

test_that("an empty forest produces an error and no image", {
  plan <- .fixture_plan_skipped()
  dir <- withr::local_tempdir()
  spec <- list(type = "forest", label = "empty", exposures = list(A = "ETT00001"))
  expect_error(swereg:::.plan_export_figure(plan, spec, dir), "wrote no image")
  expect_length(list.files(dir), 0L)
})
