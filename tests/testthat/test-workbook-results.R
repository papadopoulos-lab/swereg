skip_if_not_installed("openxlsx")

.wr_plan <- function() {
  plan <- .xp_plan("new", fill_summary = TRUE, itt_untrunc = TRUE)
  r <- plan$results_ett$ETT00001
  r$rd_pp_trunc$risk_intervention <- 0.02
  r$rd_pp_trunc$risk_comparator <- 0.03
  r$rd_pp_trunc$rr <- 2 / 3
  r$rd_pp_trunc$rr_lo <- 0.5
  r$rd_pp_trunc$rr_hi <- 0.9
  r$rd_pp_trunc$rr_status <- "ok"
  r$rd_pp_trunc$nnt_lo <- 72
  r$rd_pp_trunc$nnt_hi <- 167
  r$rd_pp_trunc$risk_death_intervention <- 0.012
  r$rd_pp_trunc$risk_death_comparator <- 0.008
  r$rd_pp_trunc$rd_death <- 0.004
  r$rd_pp_trunc$rd_death_lo <- 0.003
  r$rd_pp_trunc$rd_death_hi <- 0.005
  r$rd_pp_trunc$rd_death_status <- "ok"
  r$rates_pp_trunc$events_unweighted <- c(12, 21)
  r$rates_pp_trunc$py_unweighted <- c(60812, 97331)
  g <- qs2::qs_read(test_path("fixtures", "forest-input.qs2"))[[
    1
  ]]$rdsub_rd_sex_pp
  g$level <- c("younger", "older")
  r$rdsub_rd_age_band_pp <- g
  plan$results_ett$ETT00001 <- r
  plan$results_ett$ETT00002$rd_itt <- list(
    skipped = TRUE,
    reason = "synthetic model failure"
  )
  return(plan)
}

.wr_dir <- withr::local_tempdir(.local_envir = teardown_env())
.wr_path <- file.path(.wr_dir, "tables.xlsx")
.wr <- .wr_plan()
suppressMessages(suppressWarnings(.wr$export_tables(
  path = .wr_path,
  protocol_ett_id = "ETT00003",
  table1_enrollment = "01"
)))

test_that("the results workbook has the same ordered sheets for every comparison", {
  expect_identical(
    openxlsx::getSheetNames(.wr_path),
    c(
      "Overview",
      "Specification",
      "Flow",
      "Table 1",
      "Results",
      "Subgroups",
      "Sensitivity",
      "Data checks"
    )
  )
  expect_false(any(startsWith(
    utils::unzip(.wr_path, list = TRUE)$Name,
    "xl/media/"
  )))
})

test_that("truncated PP estimates keep the signed RD and both arms", {
  d <- openxlsx::read.xlsx(.wr_path, "Results", sep.names = " ")
  x <- d[d$ETT == "ETT00001" & d$Estimand == "PP", ]
  expect_equal(nrow(x), 1L)
  expect_equal(x[["RD per 10,000"]], -100)
  expect_equal(x[["Risk (int)"]], 0.02)
  expect_equal(x[["Risk (cmp)"]], 0.03)
  expect_equal(x[["Observed events (int)"]], 12)
  expect_equal(x[["Observed events (cmp)"]], 21)
  expect_equal(x[["Weighted events (int)"]], 10.4)
  expect_equal(x[["Weighted events (cmp)"]], 20.6)
  expect_equal(x[["Weighted rate/100k PY (int)"]], 16.9)
  expect_equal(x[["Weighted rate/100k PY (cmp)"]], 12)
  expect_equal(x$RR, 2 / 3)
  expect_equal(x[["RR lower"]], 0.5)
  expect_equal(x[["RR upper"]], 0.9)
  expect_equal(x[["RD lower"]], -140)
  expect_equal(x[["RD upper"]], -60)
  expect_equal(x$NNT, 100)
  expect_equal(x[["NNT lower"]], 72)
  expect_equal(x[["NNT upper"]], 167)
  expect_equal(x[["NNT direction"]], "benefit")
  expect_equal(x[["Death risk (int)"]], 0.012)
  expect_equal(x[["Death risk (cmp)"]], 0.008)
  expect_equal(x[["Death RD per 10,000"]], 40)
  expect_equal(x[["Death RD lower"]], 30)
  expect_equal(x[["Death RD upper"]], 50)
})

test_that("one trial with three arms keeps its pairs and its recorded subgroup", {
  plan <- .wr_plan()
  s <- plan$get_estimates()
  other <- data.table::copy(s[s$ett_id == "ETT00001"])
  other$intervention_name <- "Alternative"
  other$rd <- other$rd + 0.08
  other$py_int <- other$py_int + 1000
  displayed <- rbind(other, s)
  unlockBinding("get_estimates", plan)
  plan$get_estimates <- function() return(displayed)
  dir <- withr::local_tempdir()
  path <- file.path(dir, "tables.xlsx")
  suppressMessages(suppressWarnings(plan$export_tables(path = path)))
  expect_identical(openxlsx::getSheetNames(path), .wb_sheets)
  for (sheet in c("Results", "Sensitivity")) {
    d <- .wb_read(path, sheet)
    x <- d[d$ETT == "ETT00001", ]
    expect_equal(nrow(x), 4L)
    expect_identical(x$Comparator, rep("Untreated", 4))
    expect_identical(x$Estimand, rep(c("PP", "ITT"), 2L))
    expect_identical(
      x$Intervention,
      rep(c("Alternative", "Treated"), each = 2L)
    )
    expect_equal(
      x[["RD per 10,000"]][1:2] - x[["RD per 10,000"]][3:4],
      c(800, 800)
    )
    expect_equal(
      x[["Weighted PY (int)"]][1:2] - x[["Weighted PY (int)"]][3:4],
      c(1000, 1000)
    )
  }
  g <- .wb_read(path, "Subgroups")
  whole <- g[
    g$ETT == "ETT00001" &
      g$Subgroup == "rd_age_band" &
      g$Scope == "Whole comparison",
  ]
  expect_equal(as.numeric(whole[["PP RD per 10,000"]]), -100)
  expect_equal(as.numeric(whole[["ITT RD per 10,000"]]), -60)
  expect_identical(g$Intervention[g$Level == "older"], "Treated")
})

test_that("other outcomes and horizons for one ID stay separate from the recorded subgroup", {
  plan <- .wr_plan()
  s <- plan$get_estimates()
  late <- data.table::copy(s[s$ett_id == "ETT00001"])
  late$follow_up <- 156
  late$rd <- late$rd + 0.08
  another <- data.table::copy(s[s$ett_id == "ETT00001"])
  another$outcome_var <- "additional"
  another$rd <- another$rd - 0.03
  displayed <- rbind(late, another, s)
  unlockBinding("get_estimates", plan)
  plan$get_estimates <- function() return(displayed)
  path <- file.path(withr::local_tempdir(), "tables.xlsx")
  suppressMessages(suppressWarnings(plan$export_tables(path = path)))
  .wb_expect_estimates(path, displayed)
  g <- .wb_read(path, "Subgroups")
  whole <- g[
    g$ETT == "ETT00001" &
      g$Subgroup == "rd_age_band" &
      g$Scope == "Whole comparison",
  ]
  expect_equal(as.numeric(whole[["PP RD per 10,000"]]), -100)
  expect_equal(as.numeric(whole[["ITT RD per 10,000"]]), -60)
  expect_equal(whole[["Follow-up (weeks)"]], 52)
})

test_that("Overview lists the settings and files and Data checks gives the exact skip reason", {
  s <- .xp_read_sheets(.wr_path)$sheets
  item <- function(label) return(s$Overview$C2[match(label, s$Overview$C1)])
  expect_identical(item("Confidence level"), "0.95")
  expect_identical(item("Main analysis"), "Truncated weights")
  expect_identical(item("Sensitivity analysis"), "Untruncated weights")
  expect_identical(item("Feasibility and adherence"), "feasibility.xlsx")
  images <- na.omit(unlist(s$Overview[-(1:12), 7:8]))
  expect_setequal(images, list.files(.wr_dir, pattern = "[.](pdf|png)$"))
  x <- s[["Data checks"]]
  at <- which(x$C3 == "synthetic model failure")
  expect_length(at, 1L)
  expect_identical(x$C1[at], "ETT00002")
  expect_identical(x$C2[at], "rd_itt")
  expect_false("smd_numeric" %in% unlist(s[["Table 1"]]))
  .wb_expect_estimates(.wr_path, .wr$get_estimates())
})

test_that("one enrollment keeps the same sheets and headings without subgroups", {
  plan <- .xp_plan("new", subgroups = FALSE)
  plan$ett <- plan$ett[plan$ett$enrollment_id == "01"]
  plan$spec$enrollments <- plan$spec$enrollments[1]
  plan$results_ett <- plan$results_ett[intersect(
    plan$ett$ett_id,
    names(plan$results_ett)
  )]
  plan$results_enrollment <- plan$results_enrollment["01"]
  plan$enrollment_counts <- plan$enrollment_counts["01"]
  plan <- tte_stamp_stages(plan)
  path <- file.path(withr::local_tempdir(), "tables.xlsx")
  suppressMessages(suppressWarnings(plan$export_tables(path = path)))
  expect_identical(openxlsx::getSheetNames(path), .wb_sheets)
  expect_identical(unique(.wb_read(path, "Flow")$enrollment_id), "01")
  d <- .wb_read(path, "Subgroups")
  expect_true(all(
    c("ETT", "Level", "PP RD per 10,000", "ITT ratio of RRs") %in% names(d)
  ))
  expect_match(d$ETT, "No subgroup analyses")
  .wb_expect_estimates(path, plan$get_estimates())
})

test_that("incomplete attrition retains the enrolled counts from matching", {
  plan <- .xp_plan("new")
  plan$enrollment_counts[["01"]]$attrition <- plan$enrollment_counts[[
    "02"
  ]]$attrition
  path <- file.path(withr::local_tempdir(), "tables.xlsx")
  suppressMessages(suppressWarnings(plan$export_tables(path = path)))
  d <- .wb_read(path, "Flow")
  x <- d[d$enrollment_id == "01", ]
  expect_true("unavailable" %in% x$step)
  draw <- x[x$step == "enrolled_after_comparator_draw", ]
  expect_equal(draw$n_person_trials, 1000)
  expect_equal(draw$n_intervention, 300)
  expect_equal(draw$n_comparator, 700)
  expect_true(is.na(draw$n_persons))
})

test_that("Flow retains the stored analysis counts without matching or overall attrition", {
  d <- .wb_read(.wr_path, "Flow")
  rows <- d[d$enrollment_id == "02", ]
  expect_true("unavailable" %in% rows$step)
  x <- rows[rows$step == "analysis_dataset", ]
  expect_equal(x$n_person_trials, 640)
  expect_equal(x$n_intervention, 210)
  expect_equal(x$n_comparator, 430)
  expect_true(is.na(x$n_persons))
})
