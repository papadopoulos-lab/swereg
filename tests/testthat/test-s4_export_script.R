# =============================================================================
# A committed export script runs top to bottom, and the suite runs it
# =============================================================================
# Every other check in this suite drives one internal function. That leaves one
# defect class open: an entry-point script that omits a call, or that passes the
# wrong argument. The suite stays green and the artefact never appears.
#
# `fixtures/s4_export_shape.R` is that entry point. This file evaluates it once
# against the `helper-export_parity.R` plan, then reads the files it wrote.
#
# The fixture is a SCRIPT, and this file never repeats what the script does. A
# copy of the export sequence here could not detect a script that omits a call,
# which is the whole reason the fixture exists.
#
# The script writes into `s4_dir_out`, which this file supplies.
# =============================================================================

skip_if_not_installed("openxlsx")
skip_if_not_installed("ggplot2")
skip_if_not_installed("patchwork")
skip_if_not_installed("data.table")
skip_if_not_installed("withr")
# The participant-flow exhibit and the workbook sidecars need the optional
# diagram stack. Without it the script writes no such image, and the inventory
# check below would fail for a reason the script does not own.
skip_if_not_installed("DiagrammeR")
skip_if_not_installed("DiagrammeRsvg")
skip_if_not_installed("rsvg")

# One run of the script, read by every test below.
.s4_dir <- withr::local_tempdir(.local_envir = teardown_env())
.s4_env <- new.env(parent = environment())
.s4_env$s4_dir_out <- .s4_dir
# Capture the graph and plots on their way to the real file writers.
.s4_run <- function() {
  calls <- character()
  plots <- list()
  capture <- function(name) {
    fn <- getFromNamespace(name, "swereg")
    return(function(...) {
      calls <<- c(calls, name)
      value <- fn(...)
      if (is.null(plots[[name]])) {
        plots[[name]] <<- value
      }
      return(value)
    })
  }
  testthat::local_mocked_bindings(
    .plan_export = capture(".plan_export"),
    .plan_export_figure = capture(".plan_export_figure"),
    .plan_export_table = capture(".plan_export_table"),
    tteplan_flow_diagram = capture("tteplan_flow_diagram"),
    tteplan_forest_plot = capture("tteplan_forest_plot"),
    tteplan_risk_plot = capture("tteplan_risk_plot"),
    tteplan_table1 = capture("tteplan_table1"),
    .package = "swereg"
  )
  suppressMessages(suppressWarnings(
    source(
      testthat::test_path("fixtures", "s4_export_shape.R"),
      local = .s4_env
    )
  ))
  return(list(calls = calls, plots = plots))
}
.s4_seen <- .s4_run()

test_that("the export script sends the manuscript exhibits through the shared functions", {
  expected <- c(
    ".plan_export",
    ".plan_export_figure",
    "tteplan_flow_diagram",
    ".plan_export_table",
    "tteplan_table1",
    ".plan_export_figure",
    "tteplan_forest_plot",
    ".plan_export_figure",
    "tteplan_forest_plot",
    ".plan_export_figure",
    "tteplan_risk_plot"
  )
  expect_identical(.s4_seen$calls[seq_along(expected)], expected)
  q <- .s4_seen$plots$tteplan_risk_plot
  expect_identical(ggplot2::get_labs(q)$title, "Outcome A")
  expect_identical(
    sort(ggplot2::layer_data(q)$y),
    c(0, 0, 0.01, 0.015, 0.015, 0.025)
  )
  counts <- ggplot2::layer_data(q[[1]])
  # Months 0, 3, 6, 9 and 12. The stored stop times are weeks 26 and 52.
  expect_equal(counts$x, rep(c(0, 13, 26, 39, 52), 2L))
  expect_identical(
    counts$label,
    c("237", "237", "237", "193", "193", "517", "517", "517", "469", "469")
  )
  dot <- .s4_seen$plots$tteplan_flow_diagram$x$diagram
  expect_match(dot, "5,000 persons", fixed = TRUE)
  expect_match(
    dot,
    "Treated: 700 person-trials, Untreated: 2,000 person-trials",
    fixed = TRUE
  )
  tbl <- data.table::fread(
    file.path(.s4_dir, "02_table1_01.csv"),
    colClasses = "character"
  )
  expect_identical(
    names(tbl),
    c("Variable", "Level", "Overall", "Untreated", "Treated", "SMD")
  )
  expect_identical(tbl$Treated[3L], "69.50 (17.46)")
  expect_identical(tbl$SMD[3L], "0.000")
})


# Bytes on disk, and 0 for a path that holds no file. `file.size()` returns `NA`
# for an absent file. `expect_gt(NA, 0)` then fails on the `NA`, and not on the
# size it names. This helper gives one expectation for both states.
.s4_wb_bytes <- function(p) if (file.exists(p)) file.size(p) else 0L


test_that("the script writes the supplement workbook", {
  # `$export_tables()` is the second of the two export calls. Remove that call
  # from `fixtures/s4_export_shape.R` and this expectation is the one that
  # fails. A workbook that exists and holds 0 bytes fails it too.
  expect_gt(.s4_wb_bytes(file.path(.s4_dir, "tables.xlsx")), 0L)
})


test_that("the script writes every numbered manuscript exhibit", {
  # `$export()` numbers each exhibit by its position in the manifest. The names
  # below follow the manifest order.
  want <- c(
    "01_fig1_consort.png",
    "02_table1_01.csv",
    "03_fig3_forest_itt.png",
    "04_fig4_forest_pp.png",
    "05_fig5_risk_pp.png"
  )
  # One expectation per exhibit, through the same helper the workbook uses. It
  # covers the absent file and the 0-byte file, and it never compares against
  # `NA`. `expect_gt()` takes no `info` argument, so `label` names the exhibit.
  for (f in want) {
    expect_gt(.s4_wb_bytes(file.path(.s4_dir, f)), 0L, label = f)
  }
})


test_that("both risk-difference slots hold one finite number after the run", {
  # The risk difference moved into `$s3_analyze()`, so the export path formats
  # it and never computes it. An empty slot means the export path lost the
  # stored result. Presence alone does not show that: a skip envelope is a list
  # and is present.
  plan <- .s4_env$plan
  for (slot in c("rd_pp_trunc", "rd_itt")) {
    rd <- plan$results_ett[["ETT00001"]][[slot]]
    expect_true(data.table::is.data.table(rd), info = slot)
    expect_identical(nrow(rd), 1L, info = slot)
    expect_true(is.numeric(rd$rd), info = slot)
    expect_length(rd$rd, 1L)
    expect_true(is.finite(rd$rd), info = slot)
  }
})
