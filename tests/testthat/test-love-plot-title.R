# =============================================================================
# The Love plot title names the weights that the weighted arm uses
# =============================================================================
#
# `.plan_export_tables_love()` passes the rows with `weighting == "ipw_trunc"`
# as the weighted arm, so the title says "the truncated treatment weights". A
# reader then knows that the censoring weights are not in the balance check.
# The test replaces `.write_love_plot()` and records the `title` it receives.

test_that("the Love plot title names the truncated treatment weights", {
  seen <- new.env()
  testthat::local_mocked_bindings(
    .write_love_plot = function(wb, sheet_name, t1_unweighted, t1_weighted,
                                title = NULL, img_dir, img_basename,
                                labels = NULL) {
      seen$title <- title
      seen$sheet <- sheet_name
      return(invisible(NULL))
    }
  )
  baselines <- data.table::data.table(
    enrollment_id = character(),
    imputation = character(),
    weighting = character(),
    variant = character()
  )
  img_dir <- withr::local_tempdir()
  figs <- .plan_export_tables_love(
    wb = NULL,
    plan = list(spec = list()),
    eid = "01",
    label = "Example enrollment",
    baselines = baselines,
    img_dir = img_dir,
    img_basename_root = "x",
    figs = list(names = character(), desc = character())
  )
  expect_identical(seen$sheet, "Love_01")
  expect_identical(
    seen$title,
    paste0(
      "Love plot: covariate balance before and after weighting ",
      "with the truncated treatment weights -- Enrollment 01 ",
      "(Example enrollment)"
    )
  )
  expect_true(grepl(
    "with the truncated treatment weights",
    seen$title,
    fixed = TRUE
  ))
  expect_identical(figs$love_skipped, "01")
})
