# The driver names missing risk differences and missing intervals separately.

skip_if_not_installed("data.table")

# Three ETTs under one enrollment. Same shape as the fixture in
# test-s3_item_contract.R, which pins the item builder on the same driver.
.s3rep_fixture_plan <- function() {
  ett <- data.table::data.table(
    enrollment_id = "01",
    ett_id = c("ETT00001", "ETT00002", "ETT00003"),
    outcome_var = "osd_a",
    outcome_name = "Outcome A",
    follow_up = 52L,
    age_min = 50L,
    age_max = 59L,
    age_group = "50_59",
    confounder_vars = "rd_age_continuous",
    person_id_var = "lopnr",
    treatment_var = "rd_tx",
    file_imp = "imp_01.qs2",
    file_raw = "raw_01.qs2",
    file_analysis = c(
      "analysis_001.qs2",
      "analysis_002.qs2",
      "analysis_003.qs2"
    ),
    description = c("ETT00001: A", "ETT00002: A", "ETT00003: A")
  )
  plan <- swereg::TTEPlan$new(
    project_prefix = "test",
    skeleton_files = "skel.qs2",
    global_max_isoyearweek = "2020-52",
    ett = ett
  )
  plan$spec$min_expected_events_per_arm_per_year <- 0
  # The stamps that the real s1, s2 and s3 set. s2, s3 and the writers stop
  # without them.
  tte_stamp_stages(plan)
  return(plan)
}

.s3rep_rd_row <- function(rd, missing_interval) {
  bound <- if (missing_interval) NA_real_ else rd
  return(data.table::data.table(rd = rd, rd_lo = bound, rd_hi = bound))
}

# The mock gives each ETT a truncated intention-to-treat estimate.
.s3rep_fake_batch_run <- function(rows) {
  s2 <- as.character(utils::packageVersion("swereg"))
  return(function(target, items, n_workers, ...) {
    if (!identical(target$symbol, ".s3_ett_worker")) {
      return(stats::setNames(vector("list", length(items)), names(items)))
    }
    out <- lapply(items, function(it) {
      # Each risk-difference item returns the horizon decision of its
      # estimand, as the real worker does. The parent stops without one. The
      # record carries the threshold of the fixture plan, 0, which the strict
      # freshness check of the writers reads.
      if (identical(it$method, "risk_difference")) {
        est <- if (identical(it$weight_col, "ipw_trunc")) "itt" else "pp"
        res <- stats::setNames(
          list(
            list(withheld = FALSE, rule = list(min_expected_events = 0)),
            s2
          ),
          c(paste0("horizon_", est), "swereg_version_s2")
        )
        if (est == "itt") {
          res$rd_itt <- rows[[it$ett_id]]
        }
        return(res)
      }
      return(list(swereg_version_s2 = s2))
    })
    names(out) <- names(items)
    return(out)
  })
}


test_that("s3_analyze names each missing risk difference and interval on stdout", {
  plan <- .s3rep_fixture_plan()
  testthat::local_mocked_bindings(
    .batch_run = .s3rep_fake_batch_run(list(
      ETT00001 = .s3rep_rd_row(NA_real_, TRUE),
      ETT00002 = .s3rep_rd_row(NA_real_, TRUE),
      ETT00003 = .s3rep_rd_row(0.2, TRUE)
    )),
    .package = "swereg"
  )
  output_dir <- withr::local_tempdir()

  out <- utils::capture.output(
    plan$s3_analyze(output_dir = output_dir, n_workers = 1L)
  )

  na_line <- grep("risk differences are missing", out, value = TRUE)
  expect_length(na_line, 1L)
  expect_match(na_line, "2 of", fixed = TRUE)
  expect_match(na_line, "ETT00001", fixed = TRUE)
  expect_match(na_line, "ETT00002", fixed = TRUE)

  interval_line <- grep("have no interval", out, value = TRUE)
  expect_length(interval_line, 1L)
  expect_match(interval_line, "1 of", fixed = TRUE)
  expect_match(interval_line, "ETT00003", fixed = TRUE)
  expect_false(grepl("ETT00001", interval_line, fixed = TRUE))
})


test_that("s3_analyze does not call estimates complete when an arm has no events", {
  plan <- .s3rep_fixture_plan()
  # The point estimate is finite, and no interval exists.
  testthat::local_mocked_bindings(
    .batch_run = .s3rep_fake_batch_run(list(
      ETT00001 = .s3rep_rd_row(0.1, TRUE),
      ETT00002 = .s3rep_rd_row(0.9, TRUE),
      ETT00003 = .s3rep_rd_row(0.2, FALSE)
    )),
    .package = "swereg"
  )
  out <- utils::capture.output(
    plan$s3_analyze(output_dir = withr::local_tempdir(), n_workers = 1L)
  )
  expect_identical(
    grep("risk differences", out, value = TRUE),
    "s3: 2 of 3 risk differences have no interval: ETT00001, ETT00002"
  )
})


test_that("s3_analyze reports the complete case", {
  plan <- .s3rep_fixture_plan()
  testthat::local_mocked_bindings(
    .batch_run = .s3rep_fake_batch_run(list(
      ETT00001 = .s3rep_rd_row(0.1, FALSE),
      ETT00002 = .s3rep_rd_row(0.9, FALSE),
      ETT00003 = .s3rep_rd_row(0.2, FALSE)
    )),
    .package = "swereg"
  )
  output_dir <- withr::local_tempdir()

  out <- utils::capture.output(
    plan$s3_analyze(output_dir = output_dir, n_workers = 1L)
  )

  expect_length(grep("all 3 risk differences have an interval", out), 1L)
  expect_length(grep("have no interval", out), 0L)
  expect_length(grep("risk differences are missing", out), 0L)

  # The stored horizon records pass the strict freshness check of the
  # writers.
  expect_no_error(
    swereg:::.tte_assert_horizon_rule_current(plan, "export_tables()")
  )
})
