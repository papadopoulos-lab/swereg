# The full plan pipeline uses a synthetic skeleton with a constant weekly hazard.
.ttm_skip_if_missing <- function() {
  skip_on_cran()
  skip_if_not_installed("mgcv")
  skip_if_not_installed("qs2")
  skip_if_not_installed("yaml")
  skip_if_not_installed("processx")
  skip_if_not_installed("progressr")
}

.ttm_covers <- function(fit, truth) {
  expect_true(fit$rd_lo <= truth && truth <= fit$rd_hi)
}

test_that("plan-layer truth A_none: both estimands recover the sustained effect", {
  .ttm_skip_if_missing()
  sk <- ttm_skeleton("A", n_persons = 3000L, seed = 2026L)
  r <- ttm_run_cell(sk, "A_none", "rd_age_continuous")
  truth <- ttm_truth("A")
  expect_lt(abs(r$pp$rd - truth["pp"]), 0.04)
  expect_lt(abs(r$itt$rd - truth["itt"]), 0.04)
  .ttm_covers(r$pp, truth["pp"])
  .ttm_covers(r$itt, truth["itt"])
  expect_lt(abs(r$pp$rd - r$itt$rd), 0.004)
})

test_that("plan-layer truth B_none: confounding inflates the crude RD", {
  .ttm_skip_if_missing()
  sk <- ttm_skeleton("B", n_persons = 3000L, seed = 4242L)
  r <- ttm_run_cell(sk, "B_none", c("rd_age_continuous", "ri_highrisk"))
  truth <- ttm_truth("B", highrisk = r$highrisk)
  expect_lt(abs(r$pp$rd - truth["pp"]), 0.04)
  expect_lt(abs(r$itt$rd - truth["itt"]), 0.04)
  .ttm_covers(r$itt, truth["itt"])
  expect_gt(r$crude - r$itt$rd, 0.02)
})

test_that("plan-layer truth DISC: discontinuation attenuates the ITT effect", {
  .ttm_skip_if_missing()
  sk <- ttm_skeleton("A", n_persons = 4000L, disc_hazard = 0.04, seed = 7777L)
  r <- ttm_run_cell(sk, "DISC", "rd_age_continuous")
  truth <- ttm_truth("A", 0.04)
  expect_lt(abs(r$pp$rd - truth["pp"]), 0.05)
  .ttm_covers(r$pp, truth["pp"])
  expect_lt(abs(r$itt$rd - truth["itt"]), 0.04)
  expect_gt(r$pp$rd - r$itt$rd, 0.02)
})

test_that("plan-layer truth matrix: full factorial incl. loss to follow-up (opt-in)", {
  .ttm_skip_if_missing()
  skip_if_not(
    identical(Sys.getenv("SWEREG_RUN_PLAN_MATRIX"), "true"),
    "set SWEREG_RUN_PLAN_MATRIX=true to run the (slow, ~5 min) full plan-layer truth matrix"
  )

  cells <- list(
    list(
      name = "A_none",
      scenario = "A",
      loss = "none",
      n = 9000L,
      seed = 2026L
    ),
    list(
      name = "A_indep",
      scenario = "A",
      loss = "independent",
      n = 15000L,
      seed = 2027L
    ),
    list(
      name = "A_inform",
      scenario = "A",
      loss = "informative",
      n = 15000L,
      seed = 2028L
    ),
    list(
      name = "B_none",
      scenario = "B",
      loss = "none",
      n = 9000L,
      seed = 4242L
    ),
    list(
      name = "B_indep",
      scenario = "B",
      loss = "independent",
      n = 15000L,
      seed = 4243L
    ),
    list(
      name = "B_inform",
      scenario = "B",
      loss = "informative",
      n = 15000L,
      seed = 4244L
    )
  )

  for (cl in cells) {
    confs <- if (cl$scenario == "A") {
      "rd_age_continuous"
    } else {
      c("rd_age_continuous", "ri_highrisk")
    }
    sk <- ttm_skeleton(
      cl$scenario,
      n_persons = cl$n,
      loss = cl$loss,
      seed = cl$seed
    )
    r <- ttm_run_cell(sk, cl$name, confs)

    truth <- ttm_truth(cl$scenario, highrisk = r$highrisk)
    tol <- if (cl$loss == "none") 0.03 else 0.05
    expect_lt(abs(r$pp$rd - truth["pp"]), tol, label = cl$name)
    expect_lt(abs(r$itt$rd - truth["itt"]), tol, label = cl$name)
    gap <- if (cl$loss == "none") 0.004 else 0.016
    expect_lt(abs(r$pp$rd - r$itt$rd), gap, label = cl$name)
    if (cl$scenario == "B") {
      crude_gap <- if (cl$loss == "informative") 0.01 else 0.02
      expect_gt(r$crude - r$itt$rd, crude_gap, label = cl$name)
    }
  }

  # Discontinuation cell at full N (the always-on version runs at N=4000).
  sk <- ttm_skeleton("A", n_persons = 9000L, disc_hazard = 0.04, seed = 7777L)
  r <- ttm_run_cell(sk, "DISC", "rd_age_continuous")
  truth <- ttm_truth("A", 0.04)
  expect_lt(abs(r$pp$rd - truth["pp"]), 0.04)
  expect_lt(abs(r$itt$rd - truth["itt"]), 0.04)
  expect_gt(r$pp$rd - r$itt$rd, 0.03)
})
