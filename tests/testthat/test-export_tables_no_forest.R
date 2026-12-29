# The workbook links to the sidecars and documents the selected protocol.

skip_if_not_installed("openxlsx")
skip_if_not_installed("ggplot2")
skip_if_not_installed("patchwork")
skip_if_not_installed("data.table")
skip_if_not_installed("withr")

#' The table of contents, read off the Overview sheet as a two-column frame
#' of sheet name and description. It occupies columns 4 to 6 of that sheet, and
#' `openxlsx::read.xlsx()` drops the empty leading columns unless it is told
#' not to, so pass `skipEmptyCols = FALSE`. Row 1 is the header.
.nf_read_toc <- function(path) {
  d <- openxlsx::read.xlsx(
    path,
    sheet = "Overview",
    rows = 1:9,
    colNames = FALSE,
    skipEmptyRows = FALSE,
    skipEmptyCols = FALSE
  )
  d <- d[stats::complete.cases(d[, 5:6]), 5:6]
  d <- d[d[[1]] != "Name", , drop = FALSE]
  names(d) <- c("sheet", "description")
  rownames(d) <- NULL
  d
}

# One export, shared by the first two tests below. The other three each run
# their own export, because each needs a different `protocol_ett_id`.
.nf_dir <- withr::local_tempdir(.local_envir = teardown_env())
.nf_path <- file.path(.nf_dir, "tables.xlsx")
.nf_plan <- .xp_plan("new", subgroups = TRUE, fill_summary = TRUE)
suppressMessages(suppressWarnings(
  .nf_plan$export_tables(path = .nf_path, protocol_ett_id = "ETT00003")
))
.nf_toc <- .nf_read_toc(.nf_path)


test_that("export_tables writes no forest sheet and no forest image", {
  sheets <- openxlsx::getSheetNames(.nf_path)
  expect_false(any(grepl("forest", sheets, ignore.case = TRUE)))

  files <- list.files(.nf_dir)
  expect_false(any(grepl("forest", files, ignore.case = TRUE)))
  # The workbook and the Love plot and CONSORT sidecars are still written, so
  # an empty directory cannot pass this test by accident.
  expect_true("tables.xlsx" %in% files)
  expect_true(all(
    c("tables_love_plot_01.png", "tables_love_plot_02.png") %in% files
  ))
  expect_true(any(grepl("consort_.*\\.png$", files)))

  expect_identical(.nf_toc$sheet, sheets)
  expect_identical(sheets, .wb_sheets)
  expect_true(all(nzchar(.nf_toc$description)))
  expect_false(any(startsWith(
    utils::unzip(.nf_path, list = TRUE)$Name,
    "xl/media/"
  )))
  flow <- .wb_read(.nf_path, "Flow")
  incomplete <- flow[flow$enrollment_id == "02", ]
  expect_identical(
    incomplete$step,
    c("unavailable", "analysis_dataset_itt", "analysis_dataset")
  )
  expect_equal(incomplete$n_person_trials, c(NA, 1000, 640))
  expect_equal(incomplete$n_intervention, c(NA, 300, 210))
  expect_equal(incomplete$n_comparator, c(NA, 700, 430))
  expect_true(all(is.na(incomplete$n_persons)))
  expect_false(any(grepl("consort_02\\.png$", files)))
  expect_true(any(grepl("consort_01\\.png$", files)))
})


test_that("the missing-data sheet reports what the follow-up fill supplied", {
  sheet <- "Data checks"
  expect_true(sheet %in% openxlsx::getSheetNames(.nf_path))

  # Row 1 is the caption and row 3 is the header, so the data starts at row 4.
  cells <- openxlsx::read.xlsx(
    .nf_path,
    sheet = sheet,
    colNames = FALSE,
    skipEmptyRows = FALSE,
    skipEmptyCols = FALSE
  )
  expect_match(cells[[1]][1], "carry forward", fixed = TRUE)
  expect_match(cells[[1]][1], "single hot-deck draw", fixed = TRUE)

  got <- data.table::as.data.table(openxlsx::read.xlsx(
    .nf_path,
    sheet = sheet,
    rows = 3:7,
    cols = 1:8
  ))
  want <- data.table::rbindlist(list(
    cbind(enrollment_id = "01", .xp_fill_summary(1L)),
    cbind(enrollment_id = "02", .xp_fill_summary(2L))
  ))
  # `read.xlsx()` reads every numeric cell as a double, so the comparison is on
  # value and not on storage mode.
  for (nm in setdiff(names(want), c("enrollment_id", "confounder"))) {
    data.table::set(want, j = nm, value = as.numeric(want[[nm]]))
  }
  expect_identical(names(got), names(want))
  expect_equal(got, want)

  # The Overview sheet advertises it.
  expect_true(sheet %in% .nf_toc$sheet)
})


test_that("a plan with no stored fill summary still gets the missing-data sheet", {
  # The sheet is ALWAYS written, and it holds one line in place of the table.
  # An omitted sheet would renumber every supplementary table after it.
  dir <- withr::local_tempdir()
  path <- file.path(dir, "tables.xlsx")
  plan <- .xp_plan("new", subgroups = FALSE, fill_summary = FALSE)
  suppressMessages(suppressWarnings(plan$export_tables(path = path)))

  sheet <- "Data checks"
  expect_true(sheet %in% openxlsx::getSheetNames(path))
  expect_true(sheet %in% .nf_read_toc(path)$sheet)

  cells <- openxlsx::read.xlsx(
    path,
    sheet = sheet,
    colNames = FALSE,
    skipEmptyRows = FALSE,
    skipEmptyCols = FALSE
  )
  expect_match(cells[[1]][1], "carry forward", fixed = TRUE)
  expect_identical(cells[[1]][3], "enrollment_id")
  expect_identical(cells[[1]][4], "No follow-up fill summary was stored.")
})


test_that("Data checks lists baseline diagnostics for each comparison after missing data", {
  d <- openxlsx::read.xlsx(.nf_path, "Data checks", colNames = FALSE)
  expect_identical(
    grep("^Enrollment ", d[[1]], value = TRUE),
    c(
      "Enrollment 01 (Enrollment one) -- Baseline characteristics",
      "Enrollment 02 (Enrollment two) -- Baseline characteristics"
    )
  )
  expect_lt(
    which(d[[1]] == "Follow-up missing data"),
    which(d[[1]] == "Skipped analyses")
  )
  expect_lt(
    which(d[[1]] == "Skipped analyses"),
    min(grep("^Enrollment ", d[[1]]))
  )
})

test_that("the protocol sheet documents the requested trial", {
  toc <- .nf_toc
  row <- toc[toc[[1]] == "Specification", ]
  expect_equal(nrow(row), 1L)
  expect_match(row[[2]], "ETT00003", fixed = TRUE)

  # ETT00003 belongs to enrollment 02, and the Table 1 enrollment is 01, so
  # this id cannot have come from the fallback.
  expect_equal(
    .nf_plan$ett$enrollment_id[.nf_plan$ett$ett_id == "ETT00003"],
    "02"
  )
})


test_that("an absent protocol_ett_id falls back to the Table 1 enrollment", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "tables.xlsx")
  plan <- .xp_plan("new", subgroups = FALSE)
  suppressMessages(suppressWarnings(plan$export_tables(path = path)))

  toc <- .nf_read_toc(path)
  row <- toc[toc[[1]] == "Specification", ]
  # Enrollment 01 carries the most baseline observations, and ETT00001 is its
  # first trial in the grid.
  expect_match(row[[2]], "ETT00001", fixed = TRUE)
})


test_that("an unknown protocol_ett_id warns and falls back", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "tables.xlsx")
  plan <- .xp_plan("new", subgroups = FALSE)
  expect_warning(
    suppressMessages(plan$export_tables(
      path = path,
      protocol_ett_id = "ETT99999"
    )),
    "protocol_ett_id is not an ETT id"
  )

  toc <- .nf_read_toc(path)
  row <- toc[toc[[1]] == "Specification", ]
  expect_match(row[[2]], "ETT00001", fixed = TRUE)
})


test_that("export_tables no longer accepts the forest arguments", {
  args <- names(formals(swereg::TTEPlan$public_methods$export_tables))
  expect_identical(
    args,
    c("path", "table1_enrollment", "protocol_ett_id", "output_dir")
  )
})


test_that("an unknown table1_enrollment stops and writes no workbook", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "tables.xlsx")
  plan <- .xp_plan("new", subgroups = FALSE)
  # The 003 stroke spec renamed enrollment 01 to M01, and its s4 script kept
  # "01". The workbook then lost Table 1 and the Love plot without an error.
  expect_error(
    suppressMessages(plan$export_tables(
      path = path,
      table1_enrollment = "M01"
    )),
    "Analysed enrollments: 01, 02",
    fixed = TRUE
  )
  expect_false(file.exists(path))
})


test_that("a known table1_enrollment fills Table 1 with it", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "tables.xlsx")
  plan <- .xp_plan("new", subgroups = FALSE)
  suppressMessages(suppressWarnings(
    plan$export_tables(path = path, table1_enrollment = "02")
  ))
  expect_true("Table 1" %in% openxlsx::getSheetNames(path))
  title <- openxlsx::read.xlsx(path, sheet = "Table 1", colNames = FALSE)[1, 1]
  expect_match(title, "Enrollment 02 (", fixed = TRUE)
})


test_that("a factor table1_enrollment is accepted as its label", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "tables.xlsx")
  plan <- .xp_plan("new", subgroups = FALSE)
  suppressMessages(suppressWarnings(
    plan$export_tables(path = path, table1_enrollment = factor("02"))
  ))
  title <- openxlsx::read.xlsx(path, sheet = "Table 1", colNames = FALSE)[1, 1]
  expect_match(title, "Enrollment 02 (", fixed = TRUE)
})


test_that("an enrollment with no stored baseline panel stops", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "tables.xlsx")
  plan <- .xp_plan("new", subgroups = FALSE)
  r <- plan$results_enrollment[["02"]]
  for (nm in grep("^table1_", names(r), value = TRUE)) {
    r[[nm]] <- NULL
  }
  plan$results_enrollment[["02"]] <- r
  expect_error(
    suppressMessages(plan$export_tables(path = path, table1_enrollment = "02")),
    "Enrollment 02 has no stored IPW-truncated baseline panel",
    fixed = TRUE
  )
  expect_false(file.exists(path))
})


test_that("the default Table 1 enrollment skips one with no stored panel", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "tables.xlsx")
  plan <- .xp_plan("new", subgroups = FALSE)
  # Enrollment 01 carries the most baseline observations. Without its panel
  # the default MUST fall to 02, not stop.
  r <- plan$results_enrollment[["01"]]
  for (nm in grep("^table1_", names(r), value = TRUE)) {
    r[[nm]] <- NULL
  }
  plan$results_enrollment[["01"]] <- r
  suppressMessages(suppressWarnings(plan$export_tables(path = path)))
  title <- openxlsx::read.xlsx(path, sheet = "Table 1", colNames = FALSE)[1, 1]
  expect_match(title, "Enrollment 02 (", fixed = TRUE)
})


test_that("every enrollment gets its own Love plot", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "tables.xlsx")
  plan <- .xp_plan("new", subgroups = FALSE)
  # Table 1 names 01, and the Love plot of 02 MUST NOT depend on that.
  suppressMessages(suppressWarnings(
    plan$export_tables(path = path, table1_enrollment = "01")
  ))
  sheets <- openxlsx::getSheetNames(path)
  expect_false(any(startsWith(sheets, "Love")))
  figures <- openxlsx::read.xlsx(path, "Overview", startRow = 12L, cols = 4:8)
  for (eid in c("01", "02")) {
    row <- figures[
      which(figures$Enrollment == eid & figures$Figure == "Love plot"),
    ]
    expect_equal(nrow(row), 1L)
    expect_match(
      row$Description,
      swereg:::.enrollment_label(plan, eid),
      fixed = TRUE
    )
    for (ext in c("png", "pdf")) {
      name <- paste0("tables_love_plot_", eid, ".", ext)
      expect_identical(row[[toupper(ext)]], name)
      expect_true(file.exists(file.path(dir, name)))
    }
  }
})


test_that("an enrollment with no SMDs gets no Love plot, and the contents say so", {
  dir <- withr::local_tempdir()
  path <- file.path(dir, "tables.xlsx")
  plan <- .xp_plan("new", subgroups = FALSE)
  r <- plan$results_enrollment[["02"]]
  for (nm in grep("^table1_", names(r), value = TRUE)) {
    r[[nm]] <- NULL
  }
  plan$results_enrollment[["02"]] <- r
  # Sidecars an earlier export left: the pre-26.13.1 single pair, and a
  # per-enrollment pair for the enrollment that is now skipped.
  stale <- file.path(
    dir,
    c(
      "tables_love_plot.png",
      "tables_love_plot.pdf",
      "tables_love_plot_02.png",
      "tables_love_plot_02.pdf"
    )
  )
  file.create(stale)
  suppressMessages(suppressWarnings(
    plan$export_tables(path = path, table1_enrollment = "01")
  ))
  expect_false(any(file.exists(stale)))
  sheets <- openxlsx::getSheetNames(path)
  expect_false(any(startsWith(sheets, "Love")))
  figures <- openxlsx::read.xlsx(path, "Overview", startRow = 12L, cols = 4:8)
  row <- figures[
    which(figures$Figure == "Love plot" & figures$Enrollment == "02"),
  ]
  expect_match(row$Description, "No numeric SMDs stored", fixed = TRUE)
  expect_true(is.na(row$PNG) && is.na(row$PDF))
  expect_false(file.exists(file.path(dir, "tables_love_plot_02.png")))
})
