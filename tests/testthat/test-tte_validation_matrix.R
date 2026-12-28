# Compare standardised cumulative incidence differences at weeks 5, 10 and 20.
for (sc in c("s1", "s2", "s3")) {
  test_that(paste("risk differences in swereg and TrialEmulation,", sc), {
    skip_on_cran()
    skip_if_not_installed("TrialEmulation")
    skip_if_not_installed("mgcv")
    d <- scen_simulate(sc)
    h <- c(5L, 10L, 20L)
    for (est in c("pp", "itt")) {
      tr <- scen_truth_risk_exact(sc, est)
      target <- tr$rd[match(h, tr$h)]
      sw <- scen_fit_swereg(d, est, h)
      te <- scen_fit_te(d, est, h)
      tol <- switch(sc, s1 = 0.02, s2 = 0.03, s3 = 0.04)
      expect_lt(max(abs(sw$est - target)), tol)
      expect_lt(max(abs(te$est - target)), tol)
      expect_lt(max(abs(sw$est - te$est)), if (sc == "s3") 0.03 else 0.01)
      expect_lt(max(abs(sw$width - te$width)), 0.02)
      if (sc == "s3" && est == "itt") {
        # ITT leaves informative loss unweighted. Its design bias varies by horizon.
        limit <- val_itt_design_limit(sc)
        expect_gt(limit$bias[2L], 0.004)
        expect_gt(limit$bias[2L], limit$bias[3L])
      }
    }
  })
}
