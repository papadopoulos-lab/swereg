# Excel stores events, person-years and rates as numbers.

skip_if_not_installed("openxlsx")
skip_if_not_installed("data.table")

make_min_plan <- function() {
  ett <- data.table::data.table(
    enrollment_id = "01",
    ett_id = "ETT00001",
    outcome_var = "osd_a",
    outcome_name = "Outcome A",
    follow_up = 52L,
    age_min = 50L,
    age_max = 59L,
    age_group = "50_59",
    confounder_vars = "rd_age_continuous",
    person_id_var = "lopnr",
    treatment_var = "rd_tx",
    file_imp = "imp_01.qs2",
    file_raw = "raw_01.qs2",
    file_analysis = "analysis_001.qs2",
    description = "ETT00001"
  )
  plan <- swereg::TTEPlan$new(
    project_prefix = "test",
    skeleton_files = "skel.qs2",
    global_max_isoyearweek = "2020-52",
    ett = ett
  )
  rates_dt <- data.table::data.table(
    rd_tx = c(TRUE, FALSE),
    events_weighted = c(10.4, 20.6),
    py_weighted = c(62816, 98765),
    rate_per_100000py = c(16.9, 12.0)
  )
  data.table::setattr(rates_dt, "treatment_var", "rd_tx")
  plan$results_ett <- list(
    ETT00001 = list(
      enrollment_id = "01",
      description = "ETT00001",
      rates_pp_trunc = rates_dt,
      rates_pp = rates_dt,
      rates_itt = rates_dt
    )
  )
  plan
}

test_that(".sensitivity_row_fmt returns numeric measurements", {
  m <- list(
    events_intervention = 10.4,
    py_intervention = 62816,
    rate_intervention = 16.9,
    events_cmp = 20.6,
    py_cmp = 98765,
    rate_cmp = 12.0
  )
  cells <- swereg:::.sensitivity_row_fmt(m, "")
  expect_true(is.numeric(cells[["Events (int)"]]))
  expect_true(is.numeric(cells[["PY (int)"]]))
  expect_true(is.numeric(cells[["Rate/100k (int)"]]))
  # a missing block keeps numeric columns numeric (NA_real_, not "-")
  empty <- swereg:::.sensitivity_row_fmt(NULL, "")
  expect_true(is.numeric(empty[["Events (int)"]]))
  expect_true(is.na(empty[["Events (int)"]]))
})

test_that("the workbook stores events, person-years and rates as real numbers", {
  plan <- make_min_plan()
  wb <- openxlsx::createWorkbook()
  d <- swereg:::.workbook_estimates(plan, plan$get_estimates())
  p <- tempfile(fileext = ".xlsx")
  on.exit(unlink(p), add = TRUE)
  swereg:::.workbook_result_sheet(wb, "Results", d[d$weights == "truncated"])
  swereg:::.workbook_result_sheet(
    wb,
    "Sensitivity",
    d[d$weights == "untruncated"]
  )
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  for (sheet in c("Results", "Sensitivity")) {
    x <- .wb_read(p, sheet)
    x <- x[x$Estimand == "PP", ]
    for (nm in c(
      "Weighted events (int)",
      "Weighted PY (int)",
      "Weighted rate/100k PY (int)"
    )) {
      expect_true(is.numeric(x[[nm]]))
    }
    expect_equal(x[["Weighted events (int)"]], 10.4)
    expect_equal(x[["Weighted PY (int)"]], 62816)
    expect_equal(x[["Weighted rate/100k PY (int)"]], 16.9)
  }
})
