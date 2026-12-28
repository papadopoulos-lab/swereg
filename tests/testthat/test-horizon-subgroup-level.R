# The minimum-events rule per subgroup level, at s3.
#
# Each level has its own pooled rate. A failed level withholds its contrasts and the joint test.
#
# One fixture runs the real `$s3_analyze()` through the batch runner. It holds
# three enrollments.
#   - 01: ETT00001 (52 weeks), ETT00002 (40 weeks, part-year, source
#     ETT00001), ETT00003 (90 weeks, part-year, source ETT00004), ETT00004
#     (104 weeks, feasibility horizon).
#   - 02: ETT00005 (52 weeks). The enrollment is exempt from the rule.
#   - 03: ETT00006 (52 weeks). Both levels pass.
# The subgroup variable `rd_sg` has a large level "big" and a level "thin"
# with 8 person-trials per arm. `rd_one` has one non-NA level.

skip_if_not_installed("data.table")

# One ETT, estimand and subgroup.
.hl_rows <- function(plan, ett, est, var = "rd_sg") {
  sg <- plan$get_subgroups()
  .tte_rows <- which(
    sg$ett_id == ett &
      sg$estimand == est &
      sg$subgroup_var == var
  )
  return(sg[.tte_rows])
}

.hl_level <- function(rows, level) {
  .tte_level <- which(rows$subgroup_level == level)
  return(rows[.tte_level])
}

HL_PREFIX <- "below minimum-events rule"


test_that("(1) a thin level is withheld, the other level is reported, and the joint test is withheld", {
  .hl_skip()
  fx <- .hl_fixture()
  res <- fx$plan$results_ett$ETT00001
  # The whole ETT passes, so only the per-level rule can withhold.
  expect_false(res$horizon_pp$withheld)
  expect_identical(res$horizon_pp$status, swereg:::.HORIZON_STATUS_PASS)

  r <- .hl_rows(fx$plan, "ETT00001", "pp")
  expect_identical(sort(r$subgroup_level), c("big", "thin"))
  thin <- .hl_level(r, "thin")
  expect_true(is.na(thin$rd))
  expect_true(is.na(thin$rd_lo))
  expect_true(is.na(thin$rd_hi))
  expect_true(is.na(thin$rr))
  expect_true(all(is.na(r$em_rd_pvalue)))
  expect_true(all(is.na(r$rr_ratio)))
  expect_true(startsWith(thin$horizon_status, HL_PREFIX))

  big <- .hl_level(r, "big")
  expect_true(is.finite(big$rd))
  expect_true(is.finite(big$rr))
  expect_identical(big$horizon_status, swereg:::.HORIZON_STATUS_PASS)

  # The stored slots behind the accessor.
  expect_true(res$sgrule_rd_sg_pp$thin$withheld)
  expect_false(res$sgrule_rd_sg_pp$big$withheld)
  expect_true(all(is.na(res$rdsub_rd_sg_pp$em_pvalue)))
})

test_that("(2) when both levels pass, both risk differences and the joint test status are reported", {
  .hl_skip()
  fx <- .hl_fixture()
  for (est in c("pp", "itt")) {
    r <- .hl_rows(fx$plan, "ETT00006", est)
    expect_identical(sort(r$subgroup_level), c("big", "thin"))
    for (lv in c("big", "thin")) {
      x <- .hl_level(r, lv)
      expect_true(is.finite(x$rd), info = paste(est, lv))
      expect_true(is.finite(x$rr), info = paste(est, lv))
      expect_identical(
        x$horizon_status,
        swereg:::.HORIZON_STATUS_PASS,
        info = paste(est, lv)
      )
    }
    expect_equal(r$rd, c(0.21, 0), tolerance = 1e-12)
    expect_identical(
      r$em_rd_status,
      rep("too few replicates with a difference", 2L)
    )
    expect_true(all(is.na(r$em_rd_pvalue)), info = est)
  }
})

test_that("(3) an intention-to-treat level is withheld when its per-protocol level fails", {
  .hl_skip()
  fx <- .hl_fixture()
  res <- fx$plan$results_ett$ETT00001
  itt <- res$sgrule_rd_sg_itt$thin
  # The intention-to-treat level passes on its own windows ...
  expect_true(all(itt$windows$pass))
  # ... and takes the failing decision of its per-protocol level.
  expect_identical(itt$decided_by, "pp")
  expect_true(itt$withheld)
  expect_identical(itt$status, res$sgrule_rd_sg_pp$thin$status)

  r <- .hl_rows(fx$plan, "ETT00001", "itt")
  expect_true(is.na(.hl_level(r, "thin")$rd))
  expect_true(is.finite(.hl_level(r, "big")$rd))
  expect_true(all(is.na(r$em_rd_pvalue)))
})

test_that("(4) a part-year ETT withholds the level that the record of its source ETT fails", {
  .hl_skip()
  fx <- .hl_fixture()
  res <- fx$plan$results_ett$ETT00002
  own <- res$sgrule_rd_sg_pp$thin
  # The level passes on the part-year ETT's own windows ...
  expect_true(all(own$windows$pass))
  # ... and takes the failing decision of ETT00001.
  expect_identical(own$decided_by_ett, "ETT00001")
  expect_true(own$withheld)
  for (est in c("pp", "itt")) {
    r <- .hl_rows(fx$plan, "ETT00002", est)
    expect_true(is.na(.hl_level(r, "thin")$rd), info = est)
    expect_true(is.finite(.hl_level(r, "big")$rd), info = est)
    expect_true(all(is.na(r$em_rd_pvalue)), info = est)
  }

  # A source that is a feasibility-horizon ETT holds per-level records too.
  src <- fx$plan$results_ett$ETT00004
  expect_identical(names(src$sgrule_rd_sg_pp), c("big", "thin"))
  expect_true(src$sgrule_rd_sg_pp$thin$withheld)
  part <- fx$plan$results_ett$ETT00003$sgrule_rd_sg_pp$thin
  expect_identical(part$decided_by_ett, "ETT00004")
  expect_true(part$withheld)
  expect_true(is.na(.hl_level(.hl_rows(fx$plan, "ETT00003", "pp"), "thin")$rd))
})

test_that("(5) an exempt enrollment withholds nothing at any level", {
  .hl_skip()
  fx <- .hl_fixture()
  res <- fx$plan$results_ett$ETT00005
  # The rule fails the level, and the exemption keeps it reported.
  expect_true(res$sgrule_rd_sg_pp$thin$withheld)
  expect_true(res$sgrule_rd_sg_pp$thin$exempt)
  for (est in c("pp", "itt")) {
    r <- .hl_rows(fx$plan, "ETT00005", est)
    for (lv in c("big", "thin")) {
      expect_true(is.finite(.hl_level(r, lv)$rd), info = paste(est, lv))
    }
    expect_true(all(is.finite(r$em_rd_pvalue)), info = est)
    expect_identical(
      unique(r$horizon_status),
      swereg:::.HORIZON_STATUS_EXEMPT,
      info = est
    )
  }
})

test_that("(6) a subgroup variable with one level gives one record and no error", {
  .hl_skip()
  fx <- .hl_fixture()
  for (eid in sprintf("ETT%05d", c(1:3, 5:6))) {
    res <- fx$plan$results_ett[[eid]]
    for (est in c("pp", "itt")) {
      recs <- res[[paste0("sgrule_rd_one_", est)]]
      expect_identical(names(recs), "x", info = paste(eid, est))
      # The estimator stops below 2 levels, and the worker stores a skip.
      expect_true(
        isTRUE(res[[paste0("rdsub_rd_one_", est)]]$skipped),
        info = paste(eid, est)
      )
    }
  }
  # The NA rows are dropped: "big" and "thin" are the only levels of rd_sg.
  expect_identical(
    names(fx$plan$results_ett$ETT00001$sgrule_rd_sg_pp),
    c("big", "thin")
  )
  sg <- fx$plan$get_subgroups()
  expect_identical(nrow(sg[subgroup_var == "rd_one"]), 0L)
})

test_that("(7) results without per-level records make get_subgroups() and export_tables() stop, naming s3", {
  .hl_skip()
  fx <- .hl_fixture()
  plan <- fx$plan
  # The passing direction: the fixture's own export wrote the workbook.
  expect_null(fx$export_error)
  expect_true(file.exists(fx$xlsx))
  expect_no_error(plan$get_subgroups())

  kept <- plan$results_ett
  withr::defer(plan$results_ett <- kept)
  msg <- "no decision of the minimum-events rule per subgroup level.*\\$s3_analyze\\(\\)"
  # The error message, or "no error". Another error is then a failure of the
  # match below, and the next case still runs.
  error_of <- function(expr) {
    return(tryCatch(
      {
        force(expr)
        "no error"
      },
      error = conditionMessage
    ))
  }
  # ETT00001 is the source of the part-year ETT00002. No part-year ETT reads
  # ETT00006, so only the refusal can stop its export.
  for (eid in c("ETT00001", "ETT00006")) {
    old <- kept
    for (s in grep("^sgrule_", names(old[[eid]]), value = TRUE)) {
      old[[eid]][[s]] <- NULL
    }
    plan$results_ett <- old
    path <- file.path(fx$dir, paste0("old_", eid, ".xlsx"))
    expect_match(error_of(plan$get_subgroups()), msg, info = eid)
    expect_match(
      error_of(suppressMessages(suppressWarnings(
        plan$export_tables(path = path)
      ))),
      msg,
      info = eid
    )
    expect_false(file.exists(path), info = eid)
  }
})

test_that("(8) a withheld ETT withholds its joint test and retains each level status", {
  .hl_skip()
  fx <- .hl_fixture()
  plan <- fx$plan
  kept <- plan$results_ett
  withr::defer(plan$results_ett <- kept)

  recs <- kept$ETT00001$sgrule_rd_sg_pp
  ett_pass <- kept$ETT00001$horizon_pp
  ett_fail <- utils::modifyList(
    ett_pass,
    list(withheld = TRUE, status = "below minimum-events rule: ETT")
  )
  ett_exempt <- kept$ETT00005$horizon_pp
  status_of <- swereg:::.tte_horizon_subgroup_status
  expect_identical(status_of(ett_fail, recs), "below minimum-events rule: ETT")
  expect_identical(
    status_of(ett_pass, recs),
    "below minimum-events rule: subgroup level thin"
  )
  expect_identical(
    status_of(ett_pass, kept$ETT00006$sgrule_rd_sg_pp),
    swereg:::.HORIZON_STATUS_PASS
  )
  expect_identical(
    status_of(ett_exempt, kept$ETT00005$sgrule_rd_sg_pp),
    swereg:::.HORIZON_STATUS_EXEMPT
  )

  res <- kept
  res$ETT00006$horizon_pp <- utils::modifyList(
    res$ETT00006$horizon_pp,
    list(withheld = TRUE, status = "below minimum-events rule: ETT")
  )
  plan$results_ett <- res
  r <- .hl_rows(plan, "ETT00006", "pp")
  expect_true(
    swereg:::.acc_subgroup_decisions(
      plan,
      "ETT00006",
      "rd_sg",
      "pp"
    )$test_withheld
  )
  expect_identical(
    .hl_level(r, "thin")$horizon_status,
    swereg:::.HORIZON_STATUS_PASS
  )
})
