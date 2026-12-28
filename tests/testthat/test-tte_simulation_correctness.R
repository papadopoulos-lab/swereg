test_that("s4_prepare_for_analysis retains every clipped censoring row", {
  skip_on_cran()
  skip_if_not_installed("mgcv")

  dt <- tte_simulate(
    N = 2000,
    T_periods = 15,
    true_lor = -0.5,
    persist_coef = 3,
    L0_drives_adherence = 0.4,
    seed = 2026
  )
  long <- tte_build_long(dt)

  design <- tte_make_design(long)
  trial <- TTEEnrollment$new(long, design)
  trial$s2_ipw(stabilize = TRUE)
  trial$s3_truncate_weights(lower = 0.01, upper = 0.99)
  trial$s4_prepare_for_analysis(
    outcome = "event",
    follow_up = max(long$tstop)
  )

  # The censoring row is retained, and it carries the exposure before its
  # boundary. Deleting it used to throw that exposure away.
  cens <- trial$data[censor_this_period == 1L]
  expect_gt(nrow(cens), 0L)
  expect_identical(cens$person_weeks, cens$tstop - cens$tstart)
  expect_true(all(cens$person_weeks > 0))
  # A censoring row never carries an event, so it attributes no outcome to
  # the baseline treatment.
  expect_equal(sum(cens$event), 0L)
})
