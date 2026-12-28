# The IRR interval headers state the study level `.s3_conf_level()`, the level
# s3 computed the intervals at. A study at 90 percent MUST NOT print "95% CI".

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
    plan$spec <- list(study = list(implementation = list(conf_level = conf_level)))
  }
  rates_dt <- data.table::data.table(
    rd_tx = c(TRUE, FALSE),
    events_weighted = c(10.4, 20.6),
    py_weighted = c(62816, 98765),
    rate_per_100000py = c(16.9, 12.0)
  )
  data.table::setattr(rates_dt, "treatment_var", "rd_tx")
  irr <- list(
    IRR = 0.54,
    IRR_lower = 0.40,
    IRR_upper = 0.71,
    IRR_pvalue = 0.001,
    skipped = FALSE
  )
  sub_tab <- data.table::data.table(
    level = c("all", "0", "1"),
    IRR = c(2, 2, 4),
    IRR_lower = c(1.5, 1.5, 3),
    IRR_upper = c(2.5, 2.5, 5),
    IRR_pvalue = c(0.01, 0.02, 0.001),
    warn = FALSE
  )
  emt <- list(p_value = 0.01, ratio_of_irrs = 2.0, n_levels = 2L)
  pass <- list(withheld = FALSE, exempt = FALSE, status = "all windows pass")
  hsub <- list(`0` = pass, `1` = pass)
  plan$results_ett <- list(
    ETT00001 = list(
      enrollment_id = "01",
      description = "ETT00001",
      rates_pp_trunc = rates_dt,
      rates_pp = rates_dt,
      rates_itt = rates_dt,
      irr_pp_trunc = irr,
      irr_pp = irr,
      irr_itt = irr,
      subgroup_Z_pp = sub_tab,
      subgroup_Z_itt = sub_tab,
      emtest_Z_pp = emt,
      emtest_Z_itt = emt,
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
  expect_true(all(c("ITT RR 90% CI", "PP RR 90% CI", "PP RD 90% CI", "ITT RD 90% CI") %in% cells))
  expect_false(any(grepl("95% CI", cells, fixed = TRUE)))
})

test_that("subgroup interval labels default to 95 when the study names no level", {
  plan <- .lbl_plan()
  wb <- openxlsx::createWorkbook()
  swereg:::.write_effect_modification(wb, "Effect modification", plan)
  cells <- .lbl_sheet_cells(wb, "Effect modification")[[1]]
  expect_true(all(c("ITT RR 95% CI", "PP RR 95% CI", "PP RD 95% CI", "ITT RD 95% CI") %in% cells))
})

test_that("the results and sensitivity sheets head the IRR interval at conf_level", {
  for (lvl in list(NULL, 0.9)) {
    plan <- .lbl_plan(conf_level = lvl)
    want <- if (is.null(lvl)) "95% CI" else "90% CI"
    wb <- openxlsx::createWorkbook()
    swereg:::.write_results_single(
      wb,
      "PP results",
      plan,
      rates_slot = "rates_pp_trunc",
      irr_slot = "irr_pp_trunc"
    )
    swereg:::.write_results_single(
      wb,
      "ITT results",
      plan,
      rates_slot = "rates_itt",
      irr_slot = "irr_itt"
    )
    swereg:::.write_combined_sensitivity(
      wb,
      "Full results",
      plan,
      trunc_rates_slot = "rates_pp_trunc",
      trunc_irr_slot = "irr_pp_trunc",
      untrunc_rates_slot = "rates_pp",
      untrunc_irr_slot = "irr_pp"
    )
    sheets <- c("PP results", "ITT results", "Full results")
    all_cells <- .lbl_sheet_cells(wb, sheets)
    for (sheet in sheets) {
      cells <- all_cells[[sheet]]
      expect_true(want %in% cells, info = paste(sheet, want))
      if (!is.null(lvl)) {
        expect_false("95% CI" %in% cells, info = sheet)
      }
    }
  }
})

test_that("tteenrollment_irr_combine() heads the interval at conf_level", {
  results <- list(
    ETT00001 = list(
      irr_pp = data.table::data.table(
        IRR = 0.54,
        IRR_lower = 0.40,
        IRR_upper = 0.71,
        IRR_pvalue = 0.001,
        warn = FALSE
      )
    )
  )
  d95 <- tteenrollment_irr_combine(results, "irr_pp")
  expect_identical(names(d95), c("ett_id", "IRR", "95% CI", "p-value"))
  d90 <- tteenrollment_irr_combine(results, "irr_pp", conf_level = 0.9)
  expect_identical(names(d90), c("ett_id", "IRR", "90% CI", "p-value"))
  expect_identical(d90[["90% CI"]], "0.40 to 0.71")
})

test_that("tteenrollment_combined_combine() heads the interval at conf_level", {
  rates <- data.table::data.table(
    rd_tx = c(TRUE, FALSE),
    events_weighted = c(10.4, 20.6),
    py_weighted = c(62816, 98765),
    rate_per_100000py = c(16.9, 12.0)
  )
  data.table::setattr(rates, "treatment_var", "rd_tx")
  results <- list(
    ETT00001 = list(
      rates_pp = rates,
      irr_pp = data.table::data.table(
        IRR = 0.54,
        IRR_lower = 0.40,
        IRR_upper = 0.71,
        IRR_pvalue = 0.001,
        warn = FALSE
      )
    )
  )
  d95 <- tteenrollment_combined_combine(results, "rates_pp", "irr_pp")
  expect_true("95% CI" %in% names(d95))
  d90 <- tteenrollment_combined_combine(
    results,
    "rates_pp",
    "irr_pp",
    conf_level = 0.9
  )
  expect_true("90% CI" %in% names(d90))
  expect_false("95% CI" %in% names(d90))
})

test_that("tteenrollment_irr_combine() prints a ratio below 0.01 as nonzero", {
  irr_row <- function(irr, lo, hi) {
    return(data.table::data.table(
      IRR = irr,
      IRR_lower = lo,
      IRR_upper = hi,
      IRR_pvalue = 0.001,
      warn = FALSE
    ))
  }
  results <- list(
    ETT00001 = list(irr_pp = irr_row(0.004, 0.002, 0.008)),
    ETT00002 = list(irr_pp = irr_row(0.54, 0.40, 0.71))
  )
  got <- tteenrollment_irr_combine(results, "irr_pp")
  # Below 0.01: two significant digits, the rule of the results sheets.
  expect_identical(got$IRR[1], "0.0040")
  expect_identical(got[["95% CI"]][1], "0.0020 to 0.0080")
  # At or above 0.01: two decimals, padded on the left to the width of
  # "0.0040" (#56).
  expect_identical(got$IRR[2], "  0.54")
  expect_identical(got[["95% CI"]][2], "  0.40 to   0.71")
})
