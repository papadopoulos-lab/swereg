.stress_optin <- function() {
  identical(Sys.getenv("SWEREG_RUN_VALIDATION"), "true")
}

# ===========================================================================
# ALWAYS-ON SUBSET
# ===========================================================================

test_that("stress: rare outcome (~0.25%/period) is recovered for ITT and PP", {
  skip_on_cran()
  skip_if_not_installed("mgcv")

  d <- stress_sim(
    N = 40000L,
    T_periods = 20L,
    lor = -0.7,
    out_int = -6.0,
    loss = "none"
  )
  for (est in c("pp", "itt")) {
    tr <- stress_truth(est, 20L, lor = -0.7, out_int = -6.0)
    fit <- scen_fit_swereg(d, est)
    expect_lt(abs(fit[["est"]] - tr), 0.005)
    expect_true(as.numeric(tr) >= fit[["lo"]] && as.numeric(tr) <= fit[["hi"]])
  }
})

test_that("stress: null effect (lor=0) ITT is unbiased and covers the truth", {
  skip_on_cran()
  skip_if_not_installed("mgcv")

  d <- stress_sim(N = 20000L, T_periods = 20L, lor = 0, loss = "independent")
  tr <- stress_truth("itt", 20L, lor = 0)
  fit <- scen_fit_swereg(d, "itt")
  expect_lt(abs(fit[["est"]] - tr), 0.03)
  expect_true(as.numeric(tr) >= fit[["lo"]] && as.numeric(tr) <= fit[["hi"]])
})

test_that("stress: PP fit is deterministic (same data fit twice is identical)", {
  skip_on_cran()
  skip_if_not_installed("mgcv")

  d <- stress_sim(N = 8000L, T_periods = 20L, lor = -0.7, loss = "independent")
  f1 <- scen_fit_swereg(d, "pp")
  f2 <- scen_fit_swereg(d, "pp")
  expect_identical(f1[["est"]], f2[["est"]])
  expect_identical(f1[["lo"]], f2[["lo"]])
  expect_identical(f1[["hi"]], f2[["hi"]])
})

test_that("time-varying confounding: updated PP covariates reduce error and ITT recovers truth", {
  skip_on_cran()
  skip_if_not_installed("mgcv")

  d <- tv_sim(N = 25000L, T_periods = 20L)

  tr_pp <- tv_truth("pp", 20L)
  updated <- tv_fit(tv_build_long(d, "updated"), "pp")
  frozen <- tv_fit(tv_build_long(d, "frozen"), "pp")
  expect_lt(
    abs(updated$est - tr_pp$rd) + 3 * tr_pp$se,
    abs(frozen$est - tr_pp$rd) - 3 * tr_pp$se
  )
  tr_itt <- tv_truth("itt", 20L)
  fit <- tv_fit(tv_build_long(d, "updated"), "itt")
  expect_lt(abs(fit$est - tr_itt$rd) + 3 * tr_itt$se, 0.02)
})

# ===========================================================================
# OPT-IN FULL MATRIX  (SWEREG_RUN_VALIDATION=true)
# ===========================================================================
describe("stress [opt-in]", {
  skip_on_cran()
  skip_if_not(
    .stress_optin(),
    "set SWEREG_RUN_VALIDATION=true to run the full validation tier"
  )

  it("both packages recover the harmful ITT effect", {
    skip_if_not_installed("mgcv")
    skip_if_not_installed("TrialEmulation")

    tr <- stress_truth("itt", 20L, lor = +0.7)
    biases <- numeric(3)
    sw_vs_te <- numeric(3)
    for (s in 1:3) {
      d <- stress_sim(
        N = 20000L,
        T_periods = 20L,
        lor = +0.7,
        loss = "independent",
        seed = 3000L + s
      )
      fit <- scen_fit_swereg(d, "itt")
      te <- scen_fit_te(d, "itt", intervals = FALSE)
      biases[s] <- fit[["est"]] - as.numeric(tr)
      sw_vs_te[s] <- fit[["est"]] - te[["est"]]
    }
    expect_lt(abs(mean(biases)), 0.02)
    expect_lt(max(abs(sw_vs_te)), 0.02)
  })

  it("near-positivity violation -- tighter truncation, more attenuation", {
    d <- stress_sim(
      N = 20000L,
      T_periods = 20L,
      lor = -0.7,
      a0_L0 = 2.5,
      loss = "none"
    )
    tr <- as.numeric(stress_truth("itt", 20L, lor = -0.7))
    fits <- lapply(
      list(c(0.005, 0.995), c(0.01, 0.99), c(0.05, 0.95)),
      function(bd) stress_fit_itt_trunc(d, bd[1], bd[2])
    )
    bias <- vapply(fits, function(f) f[["est"]] - tr, numeric(1))
    # a0_L0=2.5 pushes the propensity score to the boundary -> extreme raw
    # stabilised weights (observed max ~1325).
    expect_gt(fits[[1]][["wmax"]], 100)
    expect_lt(bias[1], bias[2])
    expect_lt(bias[2], bias[3])
  })

  it("heavy informative attrition -- PP recovers via IPCW, ITT biased by design", {
    skip_if_not_installed("mgcv")

    # ~73% of person-periods lost, drop-out hazard driven by the confounder L0.
    d <- stress_sim(
      N = 30000L,
      T_periods = 20L,
      lor = -0.7,
      loss = "informative",
      loss_int = -1.3,
      loss_L0 = 0.9
    )
    tr_pp <- stress_truth("pp", 20L, -0.7)
    expect_lt(abs(scen_fit_swereg(d, "pp")$est - tr_pp), 0.04)
    tr_itt <- stress_truth("itt", 10L, -0.7)
    expect_gt(scen_fit_swereg(d, "itt", 10L)$est - tr_itt, 0.005)
  })
})
