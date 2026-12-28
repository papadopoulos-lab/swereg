skip_if_not_installed("openxlsx")

.lbl_plan <- function(conf_level = NULL) {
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
    subgroup_vars = list("Z"),
    person_id_var = "lopnr",
    treatment_var = "rd_tx",
    file_imp = "imp_01.qs2",
    file_raw = "raw_01.qs2",
    file_analysis = "analysis_001.qs2",
    file_analysis_itt = "analysis_itt_001.qs2",
    description = "ETT00001"
  )
  plan <- swereg::TTEPlan$new(
    project_prefix = "test",
    skeleton_files = "skel.qs2",
    global_max_isoyearweek = "2020-52",
    ett = ett
  )
  if (!is.null(conf_level)) {
    plan$spec <- list(
      study = list(implementation = list(conf_level = conf_level))
    )
  }
  rates_dt <- data.table::data.table(
    rd_tx = c(TRUE, FALSE),
    events_weighted = c(10.4, 20.6),
    py_weighted = c(62816, 98765),
    rate_per_100000py = c(16.9, 12.0)
  )
  data.table::setattr(rates_dt, "treatment_var", "rd_tx")
  pass <- list(withheld = FALSE, exempt = FALSE, status = "all windows pass")
  hsub <- list(`0` = pass, `1` = pass)
  plan$results_ett <- list(
    ETT00001 = list(
      enrollment_id = "01",
      description = "ETT00001",
      rates_pp_trunc = rates_dt,
      rates_pp = rates_dt,
      rates_itt = rates_dt,
      # The per-level records of the minimum-events rule that s3 stores.
      # Every level passes.
      sgrule_Z_pp = hsub,
      sgrule_Z_itt = hsub
    )
  )
  plan
}

# Saves once. A second save of the same workbook warns from openxlsx.
.lbl_sheet_cells <- function(wb, sheets) {
  p <- tempfile(fileext = ".xlsx")
  on.exit(unlink(p))
  openxlsx::saveWorkbook(wb, p, overwrite = TRUE)
  out <- lapply(sheets, function(sheet) {
    unlist(
      openxlsx::read.xlsx(p, sheet = sheet, colNames = FALSE),
      use.names = FALSE
    )
  })
  names(out) <- sheets
  out
}

test_that("subgroup interval labels state a non-default conf_level", {
  plan <- .lbl_plan(conf_level = 0.9)
  wb <- openxlsx::createWorkbook()
  swereg:::.write_effect_modification(wb, "Effect modification", plan)
  cells <- .lbl_sheet_cells(wb, "Effect modification")[[1]]
  expect_true(all(
    c("ITT RR 90% CI", "PP RR 90% CI", "PP RD 90% CI", "ITT RD 90% CI") %in%
      cells
  ))
  expect_false(any(grepl("95% CI", cells, fixed = TRUE)))
})

test_that("subgroup interval labels default to 95 when the study names no level", {
  plan <- .lbl_plan()
  wb <- openxlsx::createWorkbook()
  swereg:::.write_effect_modification(wb, "Effect modification", plan)
  cells <- .lbl_sheet_cells(wb, "Effect modification")[[1]]
  expect_true(all(
    c("ITT RR 95% CI", "PP RR 95% CI", "PP RD 95% CI", "ITT RD 95% CI") %in%
      cells
  ))
})
