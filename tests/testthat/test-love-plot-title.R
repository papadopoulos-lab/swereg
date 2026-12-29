test_that("the Love plot description identifies the truncated treatment weights", {
  path <- file.path(withr::local_tempdir(), "tables.xlsx")
  suppressMessages(suppressWarnings(.xp_plan("new")$export_tables(path = path)))
  d <- openxlsx::read.xlsx(path, "Overview", startRow = 12, cols = 4:8)
  rows <- d[which(d$Figure == "Love plot"), ]
  expect_identical(rows$Enrollment, c("01", "02"))
  expect_identical(
    rows$Description,
    paste(
      c("Enrollment one", "Enrollment two"),
      "before and after weighting with the truncated treatment weights"
    )
  )
})
