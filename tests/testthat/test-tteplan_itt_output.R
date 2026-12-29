# Plan-layer ITT output (increment C): the "PP vs ITT" sheet reuses the
# combined-sensitivity writer with parameterised panel labels and the
# rates_itt slot. The labels propagate to the workbook.

skip_if_not_installed("openxlsx")
skip_if_not_installed("data.table")

test_that(".write_combined_sensitivity honors left_label/right_label with ITT slots", {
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
    file_analysis_itt = "analysis_itt_001.qs2",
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
    events_weighted = c(10, 20),
    py_weighted = c(1000, 2000),
    rate_per_100000py = c(1000, 1000)
  )
  data.table::setattr(rates_dt, "treatment_var", "rd_tx")
  plan$results_ett <- list(
    ETT00001 = list(
      enrollment_id = "01",
      description = "ETT00001",
      rates_pp_trunc = rates_dt,
      rates_itt = rates_dt
    )
  )

  wb <- openxlsx::createWorkbook()
  swereg:::.write_combined_sensitivity(
    wb,
    "PP vs ITT",
    plan,
    trunc_rates_slot = "rates_pp_trunc",
    untrunc_rates_slot = "rates_itt",
    title = "PP vs ITT",
    left_label = "Per-protocol",
    right_label = "Intention-to-treat"
  )

  out <- tempfile(fileext = ".xlsx")
  on.exit(unlink(out), add = TRUE)
  openxlsx::saveWorkbook(wb, out, overwrite = TRUE)
  flat <- unlist(
    openxlsx::read.xlsx(
      out,
      sheet = "PP vs ITT",
      colNames = FALSE,
      skipEmptyRows = FALSE
    ),
    use.names = FALSE
  )

  expect_true("Per-protocol" %in% flat)
  expect_true("Intention-to-treat" %in% flat)
  # The default truncated/untruncated labels must NOT appear here
  expect_false("Truncated weights" %in% flat)
  expect_false("Untruncated weights" %in% flat)
})

test_that("default panel labels are unchanged (regression)", {
  # A bare call (no label args) still prints Truncated/Untruncated.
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
    events_weighted = c(10, 20),
    py_weighted = c(1000, 2000),
    rate_per_100000py = c(1000, 1000)
  )
  data.table::setattr(rates_dt, "treatment_var", "rd_tx")
  plan$results_ett <- list(
    ETT00001 = list(
      enrollment_id = "01",
      description = "ETT00001",
      rates_pp_trunc = rates_dt,
      rates_pp = rates_dt
    )
  )

  wb <- openxlsx::createWorkbook()
  swereg:::.write_combined_sensitivity(
    wb,
    "Full results",
    plan,
    trunc_rates_slot = "rates_pp_trunc",
    untrunc_rates_slot = "rates_pp"
  )
  out <- tempfile(fileext = ".xlsx")
  on.exit(unlink(out), add = TRUE)
  openxlsx::saveWorkbook(wb, out, overwrite = TRUE)
  flat <- unlist(
    openxlsx::read.xlsx(
      out,
      sheet = "Full results",
      colNames = FALSE,
      skipEmptyRows = FALSE
    ),
    use.names = FALSE
  )
  expect_true("Truncated weights" %in% flat)
  expect_true("Untruncated weights" %in% flat)
})

test_that(".write_effect_modification writes stratum risk differences and risk ratios", {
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
  sub_tab <- qs2::qs_read(test_path("fixtures", "forest-input.qs2"))[[1L]]$rdsub_rd_sex_pp
  data.table::set(sub_tab, j = "level", value = c("0", "1"))
  pass <- list(withheld = FALSE, exempt = FALSE, status = "all windows pass")
  hsub <- list(`0` = pass, `1` = pass)
  plan$results_ett <- list(
    ETT00001 = list(
      enrollment_id = "01",
      description = "ETT00001",
      rdsub_Z_pp = sub_tab,
      rdsub_Z_itt = sub_tab,
      # The per-level records of the minimum-events rule that s3 stores.
      # Every level passes.
      sgrule_Z_pp = hsub,
      sgrule_Z_itt = hsub
    )
  )

  wb <- openxlsx::createWorkbook()
  swereg:::.write_effect_modification(
    wb,
    "Effect modification",
    plan,
    title = "EM"
  )
  out <- tempfile(fileext = ".xlsx")
  on.exit(unlink(out), add = TRUE)
  openxlsx::saveWorkbook(wb, out, overwrite = TRUE)
  flat <- unlist(
    openxlsx::read.xlsx(
      out,
      sheet = "Effect modification",
      colNames = FALSE,
      skipEmptyRows = FALSE
    ),
    use.names = FALSE
  )

  expect_true("PP RR" %in% flat)
  expect_true("ITT RR" %in% flat)
  expect_true("Z" %in% flat) # subgroup variable
  expect_true(all(c("all", "0", "1") %in% flat)) # stratum levels
})

test_that("ITT identifies the main and alternative weightings in separate sheets", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "tables.xlsx")
  plan <- .xp_plan("new", itt_untrunc = TRUE)
  plan$spec$enrollments[[1L]]$family <- "Primary"
  plan$spec$enrollments[[2L]]$family <- "Secondary"
  suppressMessages(suppressWarnings(plan$export_tables(path = path)))
  expect_identical(openxlsx::getSheetNames(path), .wb_sheets)
  .wb_expect_estimates(path, plan$get_estimates())
  a <- .wb_read(path, "Results")
  b <- .wb_read(path, "Sensitivity")
  hit <- a$Estimand == "ITT" &
    a$ETT %in% c("ETT00001", "ETT00002", "ETT00003", "ETT00005")
  expect_equal(sum(hit), 4L)
  for (nm in c(
    "Weighted PY (int)",
    "Weighted events (int)",
    "Weighted rate/100k PY (int)"
  )) {
    expect_true(all(a[[nm]][hit] != b[[nm]][hit]), info = nm)
  }

  plan$results_ett <- lapply(plan$results_ett, function(r) {
    r[grepl("_itt_untrunc$", names(r))] <- NULL
    return(r)
  })
  suppressMessages(suppressWarnings(plan$export_tables(path = path)))
  expect_identical(.wb_read(path, "Results"), a)
  old <- .wb_read(path, "Sensitivity")
  identifiers <- c(
    "ETT",
    "Enrollment ID",
    "Enrollment",
    "Outcome",
    "Outcome variable",
    "Follow-up (weeks)",
    "Estimand",
    "Intervention",
    "Comparator",
    "Weights",
    "Family"
  )
  expect_identical(names(old), names(b))
  expect_identical(old[identifiers], b[identifiers])
  itt <- b$Estimand == "ITT"
  # PP retention uses the removed ITT person-years as its denominator.
  retention <- "PP PY retention (int / cmp)"
  stable <- setdiff(names(b), retention)
  expect_identical(old[!itt, stable], b[!itt, stable])
  expect_true(all(is.na(old[[retention]])))
  absent <- itt & b[["Rates status"]] == "not computed" &
    b[["RD status"]] == "not computed"
  expect_true(any(absent))
  expect_true(all(is.na(b[[retention]][itt])))
  expect_identical(old[absent, stable], b[absent, stable])
  expect_true(all(old[["Rates status"]][itt] == "not computed"))
  expect_true(all(old[["RD status"]][itt] == "not computed"))
  for (arm in c("(int)", "(cmp)")) {
    for (measure in c(
      "Weighted events",
      "Weighted PY",
      "Weighted rate/100k PY"
    )) {
      name <- paste(measure, arm)
      expect_true(name %in% names(old))
      expect_true(all(is.na(old[itt, name])), info = name)
    }
  }
  expect_true(all(is.na(old[
    itt,
    c(
      "RD per 10,000",
      "RD lower",
      "RD upper",
      "NNT",
      "NNT lower",
      "NNT upper",
      "NNT direction"
    )
  ])))
  .wb_expect_estimates(path, plan$get_estimates())
})
