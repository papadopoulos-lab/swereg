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
