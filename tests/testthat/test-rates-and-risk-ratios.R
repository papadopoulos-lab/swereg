# A weighted panel. Every intervention row weighs 3 and every comparator row
# weighs 0.5, so each weighted total differs from its unweighted total.
# 20 person-trials per arm, two 4-week rows each: 160 person-weeks per arm.
# Events: 5 in the intervention arm and 4 in the comparator arm.
.weighted_trial <- function() {
  n_per_arm <- 20L
  n <- 2L * n_per_arm
  ids <- sprintf("t%03d", seq_len(n))
  exposed <- rep(c(TRUE, FALSE), each = n_per_arm)
  d <- data.table::data.table(
    enrollment_person_trial_id = rep(ids, each = 2L),
    id = rep(sprintf("p%03d", seq_len(n)), each = 2L),
    tstart = rep(c(0L, 4L), n),
    tstop = rep(c(4L, 8L), n),
    exposed = rep(exposed, each = 2L),
    person_weeks = 4L,
    ipw = rep(ifelse(exposed, 3, 0.5), each = 2L),
    event = 0L
  )
  hit <- c(utils::head(ids[exposed], 5L), utils::head(ids[!exposed], 4L))
  data.table::set(
    d,
    i = which(d$enrollment_person_trial_id %in% hit & d$tstop == 8L),
    j = "event",
    value = 1L
  )
  design <- swereg::TTEDesign$new(
    person_id_var = "id",
    treatment_var = "exposed",
    outcome_vars = "event",
    confounder_vars = character(0),
    follow_up_time = 8L
  )
  return(swereg::TTEEnrollment$new(d, design))
}

# The unweighted person-years of each arm: 160 person-weeks / 52.25.
.weighted_py_arm <- 160 / 52.25

test_that("$rates() stores the unweighted events and person-years per arm", {
  r <- .weighted_trial()$rates("ipw")
  int <- r[exposed == TRUE]
  cmp <- r[exposed == FALSE]
  expect_identical(int$events_unweighted, 5L)
  expect_identical(cmp$events_unweighted, 4L)
  expect_equal(int$py_unweighted, .weighted_py_arm, tolerance = 1e-12)
  expect_equal(cmp$py_unweighted, .weighted_py_arm, tolerance = 1e-12)
  # The weighted totals differ, so a test on these values can tell them apart.
  expect_equal(int$events_weighted, 15)
  expect_equal(cmp$py_weighted, 0.5 * .weighted_py_arm, tolerance = 1e-12)
})


test_that("tteenrollment_rates_combine() accepts old and new rates tables together", {
  # A rates table stored before 27.2.0 has no unweighted columns. A plan that
  # reran some trials holds both shapes, and combining them MUST NOT stop.
  old <- data.table::data.table(
    tx = c(TRUE, FALSE),
    n_persons = c(3, 7),
    n_trials = c(30, 70),
    events_weighted = c(10.4, 20.6),
    py_weighted = c(1000, 2000),
    rate_per_100000py = c(1040, 1030)
  )
  data.table::setattr(old, "treatment_var", "tx")
  new <- data.table::copy(old)
  new[, `:=`(events_unweighted = c(10, 20), py_unweighted = c(900, 1900))]
  data.table::setattr(new, "treatment_var", "tx")
  res <- list(
    ETT1 = list(rates_pp_trunc = old),
    ETT2 = list(rates_pp_trunc = new)
  )

  got <- NULL
  expect_no_error(
    got <- swereg::tteenrollment_rates_combine(res, "rates_pp_trunc")
  )
  expect_identical(got$ett_id, c("ETT1", "ETT2"))
  expect_identical(got$events_weighted_Intervention, c("10.4", "10.4"))
  expect_identical(got$py_weighted_Comparator, c("2,000", "2,000"))
})


test_that("a forest figure prints a risk ratio below 0.01", {
  skip_if_not_installed("openxlsx")
  skip_if_not_installed("patchwork")
  plan <- .xp_plan("new")
  d <- plan$results_ett$ETT00001$rd_pp_trunc
  data.table::set(d, j = "rr", value = 0.004)
  data.table::set(d, j = "rr_lo", value = 0.002)
  data.table::set(d, j = "rr_hi", value = 0.008)
  data.table::set(d, j = "rr_status", value = "ok")
  real_renderer <- swereg:::.render_combined_forest_plot
  got <- NULL
  testthat::local_mocked_bindings(
    .render_combined_forest_plot = function(...) {
      got <<- real_renderer(...)
      return(got)
    },
    .package = "swereg"
  )
  dir <- tempfile("rr-forest")
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  spec <- list(
    type = "forest",
    exposures = list(X = c("ETT00001", "ETT00002")),
    label = "forest"
  )
  out <- swereg:::.plan_export(plan, list(spec), dir)
  expect_true(file.exists(out))

  # The forest panel is the last plot of the patchwork. Its layers are the
  # reference line, the intervals and the points, per 10,000.
  panel <- got$plot[[length(got$plot)]]
  built <- ggplot2::ggplot_build(panel)
  geoms <- vapply(panel$layers, function(l) class(l$geom)[1], character(1))
  pts <- built$data[[which(geoms == "GeomPoint")]]
  rng <- built$data[[which(geoms == "GeomLinerange")]]
  expect_true(any(abs(pts$x - (-100)) < 1e-9))
  expect_true(any(
    abs(rng$xmin - (-140)) < 1e-9 & abs(rng$xmax - (-60)) < 1e-9
  ))
  # The panel range holds the whole interval, so nothing is clipped.
  x_range <- built$layout$panel_params[[1]]$x.range
  expect_lte(x_range[1], (-140))
  row <- got$text[got$text$ett_id %in% "ETT00001"]
  expect_identical(row$txt_rr, "0.0040 (0.0020 to 0.0080)")
})
