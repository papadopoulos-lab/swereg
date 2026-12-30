skip_if_not_installed("openxlsx")
skip_if_not_installed("qs2")
skip_if_not_installed("withr")

.wp_dir <- withr::local_tempdir(.local_envir = teardown_env())
.wp_tables <- file.path(.wp_dir, "tables.xlsx")
.wp_feas <- file.path(.wp_dir, "feasibility.xlsx")
suppressMessages(suppressWarnings(
  .xp_plan("new")$export_tables(path = .wp_tables)
))

test_that("the feasibility sheets stay separate and retain every cell", {
  tables <- openxlsx::getSheetNames(.wp_tables)
  feas <- .xp_read_sheets(.wp_feas)$sheets
  expect_identical(tables, .wb_sheets)
  expect_length(intersect(tables, names(feas)), 0L)
  want <- qs2::qs_read(.xp_snapshot_path())$cases[[
    "new/protocol_default"
  ]]$sheets
  expect_identical(names(feas), names(want)[3:11])
  .wb_expect_feasibility(feas, want)
})

test_that("workbook contrasts allow only numeric roundoff in each cell", {
  # Use the differences from GitHub Actions in both estimands and both sheets.
  sheet <- matrix(NA_character_, 5, 39)
  sheet[1, 1:12] <- c(
    "Estimand",
    "ETT",
    "Enrollment ID",
    "Enrollment",
    "Outcome",
    "Follow-up (weeks)",
    "Intervention",
    "Comparator",
    "PP PY retention (int / cmp)",
    "Rates status",
    "RD status",
    "Weights"
  )
  sheet[1, 30:31] <- c("Persons with event (int)", "Persons with event (cmp)")
  sheet[2:5, 1] <- rep(c("PP", "ITT"), each = 2)
  sheet[2:5, 2] <- c("A", "B")
  sheet[2:5, 3] <- "01"
  sheet[2:5, 4] <- "Trial"
  sheet[2:5, 5] <- c("A", "B")
  sheet[2:5, 6] <- "52"
  sheet[2:5, 7] <- "Treated"
  sheet[2:5, 8] <- "Control"
  sheet[c(2, 4), 34] <- "22347.4146840118"
  sheet[c(2, 4), 13] <- "-128.984706670193"
  sheet[c(3, 5), 10:11] <- "not computed"
  got <- list(Results = sheet, Sensitivity = sheet)

  summary <- matrix(NA_character_, 3, 9)
  summary[2:3, 1:4] <- c(
    "A",
    "B",
    "01: Trial",
    "01: Trial",
    "A",
    "B",
    "52",
    "52"
  )
  main <- matrix(NA_character_, 5, 20)
  alt <- matrix(NA_character_, 6, 27)
  main[4:5, 1:5] <- alt[5:6, 1:5] <- sheet[2:3, c(4, 7, 8, 5, 6)]
  main[4, 6] <- alt[5, 18] <- "22347.4146840119"
  main[4, 20] <- alt[5, 27] <- "-128.984706670194"
  alt[6, c(18, 27)] <- "not computed"
  want <- list(Summary = summary)
  for (est in c("PP", "ITT")) {
    want[[paste(est, "results")]] <- main
    want[[paste0("Weight truncation (", est, ")")]] <- alt
  }
  .wb_expect_contrasts(got, want)

  reject <- function(name, i, j, value) {
    changed <- got
    changed[[name]][i, j] <- value
    expect_error(
      .wb_expect_contrasts(changed, want),
      class = "expectation_failure"
    )
    return(invisible(NULL))
  }
  for (name in names(got)) {
    reject(name, 2, 34, "22347.41468404")
    reject(name, 4, 13, "-128.98470667")
    reject(name, 2, 13, NA_character_)
    reject(name, 2, 34, "Inf")
    reject(name, 2, 34, "NE")
  }
  reject("Results", 2, 3, "1")
  reject("Sensitivity", 3, 10, "stored")
  reject("Sensitivity", 5, 11, "ok")

  got$Results[2, 34] <- "2e-13"
  want[["PP results"]][4, 6] <- "1e-13"
  .wb_expect_contrasts(got, want)
  reject("Results", 2, 34, "-1e-13")
  reject("Results", 2, 34, "1.2e-12")

  got$Results[2, 34] <- want[["PP results"]][4, 6] <- "Inf"
  .wb_expect_contrasts(got, want)
  reject("Results", 2, 34, "1")
})
