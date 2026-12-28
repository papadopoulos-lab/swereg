# The flagged items of swereg #56. One test per item, each seen red before
# its fix.

# Item 2. The forest panel of a figure with the given rows. `breaks` and
# `labels` are the ticks the panel shows, after the scale limits clip them.
.i56_forest_axis <- function(rd, lo, hi) {
  n <- length(rd)
  df <- data.table::data.table(
    ett_id = sprintf("ETT%05d", seq_len(n)),
    enrollment_id = "01",
    enrollment_name = "Exposure A",
    outcome_name = paste("Outcome", seq_len(n)),
    outcome_description = paste("Outcome", seq_len(n)),
    outcome_role = "primary",
    follow_up = 52L,
    intervention_name = "Intervention",
    comparator_name = "Comparator",
    group_label = "Exposure A",
    events_int = 10, py_int = 1000, events_cmp = 20, py_cmp = 2000,
    rd = rd, rd_lo = lo, rd_hi = hi,
    rr = 1.1, rr_lo = 0.6, rr_hi = 2,
    interval_status = "ok", rr_status = "ok", horizon_status = "all windows pass"
  )
  r <- swereg:::.render_combined_forest_plot(
    df,
    arm_labels = c(comparator = "Comparator", intervention = "Intervention")
  )
  panel <- r$plot[[length(r$plot)]]
  pp <- ggplot2::ggplot_build(panel)$layout$panel_params[[1]]
  b <- as.numeric(pp$x$get_breaks())
  shown <- !is.na(b)
  return(list(
    breaks = b[shown],
    labels = pp$x$get_labels()[shown],
    range = pp$x.range
  ))
}

test_that("the forest axis covers negative and positive risk differences", {
  ax <- .i56_forest_axis(c(-0.005, 0.015), c(-0.008, 0.009), c(-0.002, 0.025))
  expect_lte(ax$range[1L], -80)
  expect_gte(ax$range[2L], 250)
  expect_true(0 %in% ax$breaks)
  expect_true("0" %in% ax$labels)
})

test_that("the forest axis includes zero when both intervals are positive", {
  ax <- .i56_forest_axis(c(0.009, 0.015), c(0.007, 0.009), c(0.012, 0.025))
  expect_lte(ax$range[1L], 0)
  expect_gte(ax$range[2L], 250)
  expect_true(0 %in% ax$breaks)
})

# Item 3. A parenthesised group that starts with an empty field goes, for any
# field. Before the fix, only `({outcome_role})` went.
test_that(".forest_format_label drops ({key}...) when the field is empty", {
  row <- list(outcome_name = "Outcome A", follow_up = NA, ett_id = "ETT00001")
  expect_identical(
    swereg:::.forest_format_label("{outcome_name} ({follow_up}w)", row),
    "Outcome A"
  )
  row$follow_up <- ""
  expect_identical(
    swereg:::.forest_format_label("{outcome_name} ({follow_up}w)", row),
    "Outcome A"
  )
  row$follow_up <- 52L
  expect_identical(
    swereg:::.forest_format_label("{outcome_name} ({follow_up}w)", row),
    "Outcome A (52w)"
  )
  expect_identical(
    swereg:::.forest_format_label(
      "{outcome_name} ({outcome_role})",
      list(outcome_name = "Outcome A", outcome_role = NA, ett_id = "ETT00001")
    ),
    "Outcome A"
  )
})

# Item 4. Before the fix, add_annual() wrote `isoyear` into `data`.
test_that("add_annual leaves every column of the caller's data unchanged", {
  sk <- data.table::data.table(
    id = rep(1:3, each = 2L),
    isoyear = 2021L,
    isoyearweek = rep(c("2021-01", "2021-02"), times = 3L),
    is_isoyear = FALSE
  )
  annual <- data.table::data.table(lopnr = 1:3, income = c(10, 20, 30))
  before <- data.table::copy(annual)
  sk <- swereg::add_annual(sk, annual, id_name = "lopnr", isoyear = 2021L)
  expect_identical(names(annual), c("lopnr", "income"))
  expect_equal(annual, before, ignore_attr = TRUE)
  expect_identical(sk[id == 2L, unique(income)], 20)
})

# Item 7. Before the fix, "0.0040" stood beside " 1.23" and "10.50".
test_that(".irr_combine_num pads every value to one width", {
  expect_identical(
    swereg:::.irr_combine_num(c(0.004, 1.234, 10.5, NA)),
    c("0.0040", "  1.23", " 10.50", "    NA")
  )
})

# Item 8. At 1e34 events in each arm both ratios round to 1. Before the fix,
# the strict orientation assertion stopped.
test_that(".tte_mde accepts two ratios that round to 1", {
  r <- NULL
  expect_no_error(r <- swereg:::.tte_mde(1e34, 1, 1e34, 1))
  expect_identical(r$mde_protective, 1)
  expect_identical(r$mde_harmful, 1)
})
