test_that("ITT 95% CIs are calibrated where the estimand is valid, and s3 ITT carries its design bias", {
  skip_on_cran()
  skip_if_not(
    identical(Sys.getenv("SWEREG_RUN_VALIDATION"), "true"),
    "set SWEREG_RUN_VALIDATION=true to run the full validation tier"
  )
  for (scenario in c("s1", "s2", "s3")) {
    x <- val_rd_coverage(
      scenario,
      "itt",
      R = 200L,
      N = 3000L,
      seed0 = 1000L,
      cores = val_cores(3L)
    )
    for (h in c(5L, 10L, 20L)) {
      at <- which(x$h == h)
      expect_length(at, 200L)
      if (scenario != "s3") {
        expect_gt(mean(x$covered[at]), if (scenario == "s1") 0.90 else 0.87)
      } else {
        delta <- x$rd[at] - x$truth[at]
        limit <- val_itt_design_limit("s3")
        expect_lt(
          abs(mean(delta) - limit$bias[match(h, limit$h)]),
          3.5 * stats::sd(delta) / sqrt(200)
        )
        if (h < 20L) expect_gt(mean(delta), 0)
      }
    }
  }
})
