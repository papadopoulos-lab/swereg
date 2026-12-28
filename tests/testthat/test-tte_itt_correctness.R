# End-to-end correctness for the ITT estimand, mirroring the PP harness in
# test-tte_simulation_correctness.R. Uses a DGP with a KNOWN true ITT effect
# that is deliberately attenuated relative to the true PP effect (real
# deviation), so the tests prove ITT != PP rather than the two collapsing.
#
# Slow; skipped on CRAN. Run locally with:
#   devtools::test(filter = "tte_itt_correctness")

# ---------------------------------------------------------------------------
# Sanity on the synthetic data itself (no swereg) -- passes today.
# ---------------------------------------------------------------------------

test_that("DGP plants a real, well-separated ITT vs PP gap", {
  skip_on_cran()

  params <- attr(tte_simulate(N = 100, persist_coef = 8), "params")
  pp <- tte_truth(estimand = "pp", params)
  itt <- tte_truth(estimand = "itt", params)

  # Both effects are solidly non-null (protective)
  expect_lt(pp, -0.15)
  expect_lt(itt, -0.08)
  # ITT is attenuated toward null relative to PP (less negative)
  expect_gt(itt, pp)
  # ...by a meaningful margin, so the estimands are genuinely distinguishable
  expect_gt(itt - pp, 0.05)
})

# ---------------------------------------------------------------------------
# swereg ITT path. Exercises the API:
#   s4_prepare_for_analysis(outcome, follow_up, estimand = "itt")  # no IPCW
#   risk_difference(weight_col = "ipw_trunc")                                  # guard relaxed
# ---------------------------------------------------------------------------

test_that("swereg ITT $risk_difference() recovers the ITT truth, not the PP truth", {
  skip_on_cran()

  dt <- tte_simulate(
    N = 10000,
    T_periods = 20,
    true_lor = -0.7,
    persist_coef = 8,
    L0_drives_adherence = 0.4,
    seed = 2026
  )
  params <- attr(dt, "params")
  true_itt <- tte_truth(estimand = "itt", params)
  true_pp <- tte_truth(estimand = "pp", params)

  long <- tte_build_long(dt)
  res <- tte_run_rd(long, estimand = "itt")
  est <- res$est

  expect_lt(abs(est - true_itt), 0.04)
  # ...and is the ITT estimand, NOT the PP estimand: clearly closer to ITT
  expect_lt(abs(est - true_itt), abs(est - true_pp))
  # 95% CI covers the ITT truth
  expect_gte(true_itt, res$lo)
  expect_lte(true_itt, res$hi)
})

# ---------------------------------------------------------------------------
# Regression: ITT must NOT require a treatment-switch variable. Guards the bug
# where s5's time_treatment_var stop() fired before the ITT bypass.
# ---------------------------------------------------------------------------

test_that("ITT works with a NULL time_treatment_var (no switch variable required)", {
  skip_on_cran()

  dt <- tte_simulate(N = 4000, seed = 5)
  long <- tte_build_long(dt)
  long[, time_treatment := NULL] # study with no observed switching variable

  design <- TTEDesign$new(
    id_var = "enrollment_person_trial_id",
    person_id_var = "enrollment_person_trial_id",
    treatment_var = "treatment_baseline",
    time_treatment_var = NULL,
    outcome_vars = "event",
    confounder_vars = "baseline_L0",
    follow_up_time = max(long$tstop)
  )

  trial <- TTEEnrollment$new(long, design)
  trial$s2_ipw(stabilize = TRUE)
  trial$s3_truncate_weights(lower = 0.01, upper = 0.99)
  # Must not stop(): ITT ignores switching, so no switch variable is needed.
  trial$s4_prepare_for_analysis(
    outcome = "event",
    follow_up = max(long$tstop),
    estimand = "itt"
  )
  res <- trial$risk_difference("ipw_trunc", n_boot = 1L, seed = 1L)
  expect_true(all(is.finite(res$rd)))
})

# ---------------------------------------------------------------------------
# Structural: ITT keeps follow-up through switching; PP censors at it. Guards a
# regression that re-introduced deviation censoring under ITT.
# ---------------------------------------------------------------------------

test_that("ITT retains post-switch person-rows that PP drops", {
  skip_on_cran()
  skip_if_not_installed("mgcv")

  dt <- tte_simulate(N = 3000, persist_coef = 4, seed = 11) # lots of switching
  long <- tte_build_long(dt)
  prep <- function(estd) {
    tr <- TTEEnrollment$new(long, tte_make_design(long))
    tr$s2_ipw(stabilize = TRUE)
    tr$s3_truncate_weights(lower = 0.01, upper = 0.99)
    if (estd == "pp") {
      tr$s4_prepare_for_analysis(outcome = "event", follow_up = max(long$tstop))
    } else {
      tr$s4_prepare_for_analysis(
        outcome = "event",
        follow_up = max(long$tstop),
        estimand = "itt"
      )
    }
    tr$data
  }
  expect_gt(nrow(prep("itt")), nrow(prep("pp")))
})

# ---------------------------------------------------------------------------
# #4: ITT treats loss-to-follow-up as independent (no IPCW). Under genuinely
# independent loss the truth is unchanged, so ITT must still recover it.
# ---------------------------------------------------------------------------

test_that("ITT recovers truth under independent loss to follow-up", {
  skip_on_cran()

  dt <- tte_simulate(N = 12000, true_lor = -0.7, persist_coef = 8, seed = 2026)
  true_itt <- as.numeric(tte_truth(estimand = "itt", attr(dt, "params")))

  long <- tte_build_long(tte_apply_independent_loss(
    dt,
    hazard = 0.05,
    seed = 3
  ))
  res <- tte_run_rd(long, estimand = "itt")

  expect_lt(abs(res$est - true_itt), 0.04)
  expect_gte(true_itt, res$lo)
  expect_lte(true_itt, res$hi)
})

# ---------------------------------------------------------------------------
# #9: not a single lucky seed -- recover truth across replicates and check the
# CI is roughly calibrated (covers truth in most of them).
# ---------------------------------------------------------------------------

test_that("ITT recovers truth across multiple seeds with rough CI calibration", {
  skip_on_cran()

  true_itt <- as.numeric(tte_truth(
    estimand = "itt",
    attr(tte_simulate(N = 100, true_lor = -0.7, persist_coef = 8), "params")
  ))

  seeds <- c(101, 202, 303, 404, 505)
  ests <- numeric(length(seeds))
  covers <- logical(length(seeds))
  for (i in seq_along(seeds)) {
    dt <- tte_simulate(
      N = 8000,
      true_lor = -0.7,
      persist_coef = 8,
      seed = seeds[i]
    )
    res <- tte_run_rd(tte_build_long(dt), estimand = "itt")
    ests[i] <- res$est
    covers[i] <- true_itt >= res$lo &&
      true_itt <= res$hi
  }
  # No systematic bias: mean estimate close to truth
  expect_lt(abs(mean(ests) - true_itt), 0.02)
  # Rough calibration: CI covers truth in at least 4 of 5 replicates
  expect_gte(sum(covers), 4L)
})
