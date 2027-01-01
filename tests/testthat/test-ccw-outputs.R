# The feasibility step, the workbook, results.qs2 and the exhibits of
# clone-censor-weight. The counts are compared with counts by hand.

skip_if_not_installed("yaml")
skip_if_not_installed("withr")

# Persons as strings, as in helper-ccw_panel.R -------------------------------------

# One panel of several persons. `never` names the comparators, and `again` those
# with a second trial, in the next enrollment period.
cco_panel <- function(persons, never, again = NULL, min_weeks, ...) {
  d <- data.table::rbindlist(persons)
  period <- .cp_zero(4L) %/% 4L - 1L
  ids <- c(names(persons), again)
  ids <- data.table::data.table(
    id = ids,
    enrollment_period_id = period + rep(0:1, c(length(persons), length(again))),
    intervention = !ids %in% never
  )
  enrolled <- .cp_enroll(d, .cp_design(...), ids)
  return(.tte_ccw_panel(enrolled, d, "y", min_weeks))
}

cco_person <- function(id, tx, ...) return(.cp_woman(tx, id = id, ...))

# Each starter begins 2 weeks before time zero, so a course of D weeks ends in
# follow-up week D - 2. Follow-up has 8 weeks.
cco_small <- function() {
  persons <- list(
    # On treatment to the end.
    a = cco_person("a", "00011|11111111"),
    # D = 4.
    b = cco_person("b", "00011|11000000"),
    # D = 5, and with an outcome after the stop.
    c = cco_person("c", "00011|11100000"),
    e = cco_person("e", "00011|11100000", outcome = 5),
    # D = 6.
    o = cco_person("o", "00011|11110000"),
    # D = 7, with an outcome after the stop.
    d = cco_person("d", "00011|11111000", outcome = 6),
    # Lost in week 4, and dead in week 3.
    f = cco_person("f", "00011|11111111", unobserved = 4:7),
    g = cco_person("g", "00011|1111", death = 3),
    # D = 4, with an outcome in the week of the stop, which does not count.
    h = cco_person("h", "00011|11000000", outcome = 2),
    # Comparators: one stays, one starts, one has the outcome, one dies.
    i = cco_person("i", "00000|00000000"),
    j = cco_person("j", "00000|00011111"),
    k = cco_person("k", "00000|00000000", outcome = 1),
    l = cco_person("l", "00000|00000000", death = 7)
  )
  # The study ends after week 7, so the second trial of i has 4 weeks.
  return(cco_panel(
    persons,
    c("i", "j", "k", "l"),
    again = "i",
    min_weeks = c(5L, 6L, 7L),
    admin_week = 7L
  ))
}

cco_arms <- function(minima) {
  return(data.table::data.table(
    arm = c("never", paste0("min", minima)),
    arm_name = c("Never", paste(minima, "weeks")),
    min_weeks = c(NA_integer_, minima),
    reference = c(TRUE, rep(FALSE, length(minima)))
  ))
}

test_that("the person-trials that leave each arm equal the counts by hand", {
  panel <- cco_small()
  trials <- cbind(panel$trials, .tte_ccw_ends(panel))
  count <- function(minima, weeks, keep = rep(TRUE, nrow(trials))) {
    x <- .tte_ccw_count_exits(trials, cco_arms(minima), weeks, "id", keep)
    expect_identical(
      names(x),
      c("arm", "persons", "trials", names(.TTE_CCW_REASONS))
    )
    return(unname(as.matrix(x[, -1L])))
  }
  #             persons trials stopped started lost outcome death ended followed
  never <- c(4, 5, NA, 1, 0, 1, 1, 1, 1)
  five <- c(9, 9, 2, NA, 1, 2, 1, 0, 3)
  six <- c(9, 9, 4, NA, 1, 1, 1, 0, 2)
  seven <- c(9, 9, 5, NA, 1, 1, 1, 0, 1)
  expect_equal(count(5L, 8L), rbind(never, five), ignore_attr = TRUE)
  expect_equal(
    count(c(5L, 7L), 8L),
    rbind(never, five, seven),
    ignore_attr = TRUE
  )
  expect_equal(
    count(c(5L, 6L, 7L), 8L),
    rbind(never, five, six, seven),
    ignore_attr = TRUE
  )
  # With 4 weeks of follow-up, only the weeks 0 to 3 count.
  expect_equal(
    count(c(5L, 7L), 4L),
    rbind(
      c(4, 5, NA, 1, 0, 1, 0, 0, 3),
      c(9, 9, 2, NA, 0, 0, 1, 0, 6),
      c(9, 9, 4, NA, 0, 0, 1, 0, 4)
    ),
    ignore_attr = TRUE
  )
  # The entry periods with all 8 weeks do not have the second trial of i.
  expect_equal(
    count(5L, 8L, trials$planned_end >= 8L)[1L, ],
    c(4, 4, NA, 1, 0, 1, 1, 0, 1)
  )
})

test_that("the persons who reach each minimum equal the count by hand", {
  panel <- cco_small()
  panel$trials[, ipw := 1]
  persons <- .tte_ccw_count_persons(panel)
  x <- persons$counts
  # f was seen for 6 treated weeks, and g too, who died in the last one.
  expect_identical(x$min_weeks[x$point == "minimum"], c(5L, 6L, 7L))
  expect_identical(x$persons[x$point == "minimum"], c(7L, 5L, 2L))
  start <- x[x$point == "start"]
  expect_identical(start$persons, c(4L, 9L, 9L, 9L))
  expect_identical(start$trials, c(5L, 9L, 9L, 9L))
  expect_setequal(persons$periods$planned_end, c(8L, 4L))
})

test_that("the persons who remain and their effective number are right by hand", {
  weeks <- function(on) return(strrep(c("1", "0"), c(on, 108L - on)))
  tx <- function(on) return(paste0("00011|", paste(weeks(on), collapse = "")))
  persons <- list(
    p = cco_person("p", tx(60L)),
    q = cco_person("q", tx(40L)),
    r = cco_person("r", tx(108L), unobserved = 52:107),
    s = cco_person("s", tx(108L), unobserved = 51:107),
    t = cco_person("t", paste0("00011|", strrep("1", 52)), death = 51),
    u = cco_person("u", paste0("00011|", strrep("1", 53)), death = 52),
    v = cco_person("v", paste0("00000|", strrep("0", 108)))
  )
  panel <- cco_panel(
    persons,
    "v",
    min_weeks = c(5L, 60L),
    follow_up = 104L
  )
  panel$trials[, ipw := data.table::fifelse(id == "q", 3, 1)]
  persons <- .tte_ccw_count_persons(panel)
  x <- persons$counts[point == "year"]
  expect_identical(x$year, rep(1:2, 3L))
  # Year 1 has p, q, r and u, and q leaves the arm of 60 weeks. Year 2 has p, q.
  expect_identical(x$persons, c(1L, 1L, 4L, 2L, 3L, 1L))
  # Weights of 1, 3, 1 and 1: 6^2 / 12. Weights of 1 and 3: 4^2 / 10.
  expect_equal(x$effective, c(1, 1, 3, 1.6, 3, 1))
  # Two trials of one person are one person.
  expect_equal(.tte_ccw_effective(c(1, 2, 3), c("a", "a", "b")), 2)
  # All weights: the week before the end of the year, without its events.
  weights <- data.table::CJ(trial = 1:3, arm = c("never", "5"), week = 51L)
  weights[, `:=`(outcome = 0L, death = 0L, weight_trunc = trial)]
  weights[trial == 2L, death := 1L]
  all <- .tte_ccw_persons_weighted(
    persons,
    weights,
    panel$trials,
    "id",
    cco_arms(c(5L, 60L))
  )$counts
  # 1 and 3 remain.
  expect_equal(all$effective[all$arm == "min5" & all$year %in% 1L], 1.6)
  expect_true(is.na(all$effective[all$arm == "min5" & all$year %in% 2L]))
})

# A plan with 2, 3 and 4 arms beside a sequential enrollment ---------------------

cco_plan <- local({
  plan <- NULL
  function() {
    if (is.null(plan)) {
      spec <- cst_spec(list(
        cst_enrollment("01"),
        cst_enrollment("02", "clone_censor_weight", 8L),
        cst_enrollment("03", "clone_censor_weight", c(8L, 30L)),
        cst_enrollment("04", "clone_censor_weight", c(8L, 20L, 40L))
      ))
      spec$study$primary_result <- list(
        enrollment = "03",
        outcome = "osd_a",
        weeks = 52L,
        estimand = "pp"
      )
      spec$study$reporting <- list(
        comparisons = as.list(stats::setNames(
          rep("main", 4L),
          c("01", "02", "03", "04")
        )),
        outcomes = c("osd_a", "osd_b")
      )
      plan <<- tryCatch(
        {
          p <- cst_run(
            spec,
            stages = "s1",
            envir = testthat::teardown_env()
          )
          before <- cco_feasibility(p)
          dev <- .swereg_dev_path()
          utils::capture.output(suppressWarnings(suppressMessages({
            p$s2_generate_analysis_files_and_ipcw_pp(
              n_workers = 2L,
              swereg_dev_path = dev
            )
            after <- cco_feasibility(p)
            decisions <- p$feasibility
            p$s3_analyze(n_workers = 2L, swereg_dev_path = dev)
          })))
          list(
            plan = p,
            before = before,
            after = after,
            decisions = decisions
          )
        },
        error = identity
      )
    }
    if (inherits(plan, "error")) {
      stop(plan)
    }
    return(plan)
  }
})

cco_feasibility <- function(plan) {
  text <- utils::capture.output(suppressMessages(plan$s3_feasibility(
    n_workers = 2L,
    swereg_dev_path = .swereg_dev_path()
  )))
  path <- file.path(plan$dir_results, "feasibility.xlsx")
  return(list(text = text, sheets = cco_sheets(path)))
}

cco_sheets <- function(path) {
  names <- openxlsx::getSheetNames(path)
  return(lapply(stats::setNames(nm = names), function(sheet) {
    return(openxlsx::read.xlsx(path, sheet, colNames = FALSE))
  }))
}

# The workbook and results.qs2 of a plan.
cco_export <- function(plan) {
  dir <- withr::local_tempdir()
  utils::capture.output(suppressWarnings(suppressMessages(
    plan$export_tables(file.path(dir, "tables.xlsx"))
  )))
  arm <- openxlsx::read.xlsx(
    file.path(dir, "tables.xlsx"),
    "Results by arm",
    startRow = 4L,
    sep.names = " "
  )
  return(list(
    sheets = cco_sheets(file.path(dir, "tables.xlsx")),
    arm = arm,
    feasibility = cco_sheets(file.path(dir, "feasibility.xlsx")),
    results = qs2::qs_read(file.path(dir, "results.qs2"))
  ))
}

cco_exported <- local({
  out <- NULL
  function() {
    if (is.null(out)) {
      out <<- cco_export(cco_plan()$plan)
    }
    return(out)
  }
})

test_that("after s1, the feasibility step gives the persons and nothing else", {
  run <- cco_plan()
  expect_named(run$before$sheets, "Persons by arm")
  expect_match(run$before$text, "s2 has not run", all = FALSE)
  counts <- function(x) return(x[["Persons by arm"]][, 1:5])
  # Row 2 holds the note, which names the weights.
  expect_identical(
    counts(run$before$sheets)[-2L, ],
    counts(run$after$sheets)[-2L, ]
  )
  expect_identical(
    run$after$sheets[["Persons by arm"]],
    cco_exported()$feasibility[["Persons by arm"]]
  )
})

test_that("the feasibility step decides as s3, for each contrast and year", {
  run <- cco_plan()
  got <- run$decisions$records
  ids <- run$plan$ett[enrollment_id != "01"]$ett_id
  fields <- c("arm", "reference", .FEASIBILITY_RECORD_FIELDS)
  fields <- setdiff(fields, "windows")
  for (id in ids) {
    for (analysis in c("all_periods", "full_follow_up")) {
      now <- got[[id]]$ccw[[analysis]]
      later <- run$plan$results_ett[[id]]$horizon_ccw[[analysis]]
      expect_identical(names(now), names(later))
      for (k in names(now)) {
        expect_equal(now[[k]][fields], later[[k]][fields])
        expect_named(now[[k]]$windows, .FEASIBILITY_WINDOW_COLS)
      }
    }
  }
  # One row for each contrast and analysis: 1, 3 and 6 contrasts.
  sheet <- run$after$sheets[["Minimum events"]]
  rows <- grep("weeks vs", sheet$X2, value = TRUE)
  expect_length(rows, 2L * (1L + 3L + 6L))
  expect_length(grep("30 weeks vs 8 weeks", rows), 2L)
  expect_identical(
    sheet[grepl("weeks vs", sheet$X2), ],
    {
      later <- cco_exported()$feasibility[["Minimum events"]]
      later[grepl("weeks vs", later$X2), ]
    }
  )
})

test_that("the workbook and results.qs2 hold the numbers of s3", {
  plan <- cco_plan()$plan
  out <- cco_exported()
  est <- out$results$estimates[!is.na(analysis)]
  # 1, 3 and 6 contrasts, two analyses, two weights, two outcomes, two horizons.
  expect_identical(nrow(est), (1L + 3L + 6L) * 16L)
  kinds <- c(truncated = "weight_trunc", untruncated = "weight")
  for (i in seq_len(nrow(est))) {
    e <- est[i]
    x <- plan$results_ett[[e$ett_id]]$ccw$contrasts
    x <- x[
      x$analysis == e$analysis &
        x$kind == kinds[[e$weights]] &
        x$arm == e$arm &
        x$reference == e$reference_arm &
        x$weeks == e$follow_up
    ]
    expect_identical(nrow(x), 1L)
    expect_equal(
      unlist(e[, .(risk_int, risk_cmp, rd, rd_lo, rd_hi, rr, rr_lo, rr_hi)]),
      unlist(x[, .(risk, risk_reference, rd, rd_lo, rd_hi, rr, rr_lo, rr_hi)]),
      ignore_attr = TRUE
    )
    expect_identical(e$secondary, x$secondary)
  }
  sheet <- out$arm
  expect_identical(sheet$ETT, est$ett_id)
  expect_equal(as.numeric(sheet$`RD per 10,000`), 10000 * est$rd)
  expect_equal(as.numeric(sheet$RR), est$rr)
  expect_equal(
    as.numeric(sheet$`Risk per 10,000 (first)`),
    10000 * est$risk_int
  )
  # The leaving counts of the sheet add up to the person-trials.
  left <- out$results$leaving
  reasons <- as.matrix(left[, names(.TTE_CCW_REASONS), with = FALSE])
  expect_equal(rowSums(reasons, na.rm = TRUE), left$trials)
})

test_that("a mixed plan exports the sequential design as a plan without the other", {
  run <- cco_plan()$plan
  out <- cco_exported()
  alone <- .plan_results_object(.tte_sequential_part(run))
  own <- function(x) return(as.data.frame(x[x$ett_id %in% alone$ett$ett_id, ]))
  for (field in c("estimates", "curves", "subgroups", "horizons")) {
    want <- as.data.frame(alone[[field]])
    expect_equal(own(out$results[[field]])[names(want)], want)
  }
  expect_null(alone$leaving)
  # The sequential sheets name no other trial.
  other <- run$ett[enrollment_id != "01"]$ett_id
  for (sheet in c("Results", "Subgroups", "Sensitivity")) {
    expect_false(any(other %in% unlist(out$sheets[[sheet]])))
  }
})

# The plan with 30 weeks against never below the rule, judged as in s3.
cco_withheld <- function() {
  plan <- cco_plan()$plan$clone()
  ids <- plan$ett[enrollment_id == "03"]$ett_id
  for (id in ids) {
    for (analysis in c("all_periods", "full_follow_up")) {
      record <- plan$results_ett[[id]]$horizon_ccw[[analysis]]$min30
      record$withheld <- TRUE
      record$reportable_weeks <- 0
      record$status <- paste0(.HORIZON_STATUS_PREFIX, ": test")
      record$max_passing_cut <- NA_real_
      record$by_year$reportable <- FALSE
      record$by_year$max_passing_cut <- NA_real_
      plan$results_ett[[id]]$horizon_ccw[[analysis]]$min30 <- record
    }
  }
  plan$results_ett <- .s3_apply_ccw_rule(plan$results_ett, ids, plan$ett)
  return(plan)
}

test_that("no withheld number reaches the workbook or results.qs2", {
  out <- cco_export(cco_withheld())
  est <- out$results$estimates[enrollment_id == "03"]
  main <- est[arm == "min30" & reference_arm == "never"]
  numbers <- c("risk_int", "risk_cmp", "rd", "rd_lo", "rr", "rr_hi", "rd_death")
  expect_true(all(is.na(main[, numbers, with = FALSE])))
  # With 8 weeks against never, the contrast of two minima would give it back.
  pair <- est[secondary == TRUE]
  expect_true(all(is.na(pair[, numbers, with = FALSE])))
  expect_true(all(.tte_horizon_withheld(pair$horizon_status)))
  expect_false(anyNA(est[arm == "min8"]$risk_int))
  curves <- out$results$curves[ett_id %in% est$ett_id]
  expect_true(all(is.na(curves[arm == "min30", .(surv, risk, risk_death)])))
  expect_false(anyNA(curves[arm != "min30"]$risk))
  sheet <- out$arm[out$arm$ETT %in% est$ett_id, ]
  hidden <- sheet$`First arm` == "30 weeks"
  expect_setequal(sheet$`RD per 10,000`[hidden], "NE")
  expect_setequal(sheet$RR[hidden], "NE")
  thirty <- sheet$`First arm` == "30 weeks"
  expect_setequal(sheet$`Risk per 10,000 (first)`[thirty], "NE")
  # The exhibits say so.
  tab <- tteplan_estimates_table(tteplan_estimates_data(
    out$results,
    "03",
    "osd_a"
  ))
  expect_match(tab[[5L]][2L], "Withheld")
  expect_identical(tab[[3L]][2L], "NE")
  expect_identical(tab[[3L]][3L], "NE")
  q <- tteplan_risk_plot(tteplan_risk_data(out$results))
  expect_match(ggplot2::get_labs(q)$subtitle, "30 weeks: not shown")
})

test_that("every reader of the estimates gets the masked numbers", {
  plan <- cco_withheld()
  stored <- .plan_results_object(plan)
  numbers <- intersect(.EXHIBIT_CONTRASTS, names(stored$estimates))
  expect_equal(
    plan$get_estimates()[, numbers, with = FALSE],
    stored$estimates[, numbers, with = FALSE]
  )
  expect_equal(plan$get_curves()$risk, stored$curves$risk)
  id <- plan$ett[
    enrollment_id == "03" & outcome_var == "osd_a" & follow_up == 52L
  ]$ett_id
  # The rows that $export() draws.
  d <- .build_forest_df(plan, keep_ett_ids = id)
  thirty <- d$intervention_name == "30 weeks"
  expect_identical(sum(thirty), 4L)
  expect_true(all(is.na(d$risk_int[thirty])))
  expect_true(all(is.na(d$rd[thirty])))
  drawn <- .render_combined_forest_plot(d)$text
  expect_setequal(
    drawn$shown_int[grepl("30 weeks vs", drawn$txt_desc)],
    "NE"
  )
  skip_if_not_installed("ggplot2")
  utils::capture.output(
    path <- plan$export(
      list(list(
        type = "survival",
        enrollment = "03",
        outcome = "osd_a",
        follow_up = 52L,
        age_group = plan$ett$age_group[1L]
      )),
      withr::local_tempdir()
    )
  )
  expect_true(file.exists(path))
})

test_that("the feasibility exhibit shows the decision that s3 uses", {
  plan <- cco_plan()$plan$clone()
  ett <- plan$ett[enrollment_id == "03" & outcome_var == "osd_a"]
  part <- ett[follow_up == 26L]$ett_id
  full <- ett[follow_up == 52L]$ett_id
  # The 26 weeks fail on their own, and 52 weeks decide.
  for (analysis in c("all_periods", "full_follow_up")) {
    for (k in c("min8", "min30", "min30 vs min8")) {
      record <- plan$results_ett[[part]]$horizon_ccw[[analysis]][[k]]
      record$windows <- data.table::copy(record$windows)[, pass := FALSE]
      plan$results_ett[[part]]$horizon_ccw[[analysis]][[k]] <- record
    }
    # 52 weeks fail for 8 weeks against never in the second analysis only.
    if (analysis == "full_follow_up") {
      record <- plan$results_ett[[full]]$horizon_ccw[[analysis]]$min8
      record$withheld <- TRUE
      record$reportable_weeks <- 0
      record$status <- paste0(.HORIZON_STATUS_PREFIX, ": test")
      plan$results_ett[[full]]$horizon_ccw[[analysis]]$min8 <- record
    }
  }
  plan$results_ett <- .s3_apply_ccw_rule(
    plan$results_ett,
    c(part, full),
    plan$ett
  )
  r <- .plan_results_object(plan)
  for (weeks in c(26, 52)) {
    d <- tteplan_feasibility_data(r, "03", follow_up = weeks)
    second <- d$analysis == "full_follow_up"
    of_eight <- grepl("8 weeks", d$label, fixed = TRUE)
    expect_identical(d$pass, !(second & of_eight))
    # The estimates say the same.
    e <- tteplan_estimates_data(r, "03", "osd_a", follow_up = weeks)
    shown <- e[e$analysis == "all_periods"]
    expect_false(any(shown$status == "withheld"))
    tab <- tteplan_feasibility_table(d)
    expect_identical(startsWith(tab$`Rule met`, "Yes"), d$pass)
  }
  tab <- tteplan_feasibility_table(
    tteplan_feasibility_data(r, "03", follow_up = 26)
  )
  expect_identical(tab$`Rule met`[1L], "Yes, decided at 52 weeks")
  tab <- tteplan_feasibility_table(
    tteplan_feasibility_data(r, "03", follow_up = 52)
  )
  pair <- grepl("30 weeks vs 8 weeks (entry", tab$Comparison, fixed = TRUE)
  expect_setequal(
    tab$`Rule met`[pair],
    "No, 8 weeks vs Control is withheld"
  )
})

test_that("the risk plot shows arms that end at 52 and 104 of 156 weeks", {
  weeks <- c(min52 = 52, min104 = 104, never = 104)
  d <- data.table::rbindlist(lapply(names(weeks), function(a) {
    week <- 1:156
    return(data.table::data.table(
      arm = a,
      arm_name = c(
        min52 = "At least 52 weeks",
        min104 = "At least 104 weeks",
        never = "Never"
      )[[a]],
      reference = a == "never",
      arm_order = match(a, names(weeks)),
      week = week,
      risk = ifelse(
        week <= weeks[[a]],
        week * c(min52 = 5e-4, min104 = 4e-4, never = 6e-4)[[a]],
        NA
      ),
      at_risk = 1000L - 5L * week,
      every_stop = TRUE,
      horizon_reportable_weeks = weeks[[a]],
      follow_up = 156,
      same_until_week = 48L
    ))
  }))
  expect_no_warning(q <- tteplan_risk_plot(d))
  expect_no_warning(grDevices::pdf(NULL))
  on.exit(grDevices::dev.off())
  expect_no_warning(print(q))
  expect_match(
    ggplot2::get_labs(q)$subtitle,
    "At least 52 weeks: shown to week 52",
    fixed = TRUE
  )
  # The grey band starts where the longest arm ends.
  layers <- ggplot2::ggplot_build(q)$data
  band <- Filter(function(x) return("xmin" %in% names(x)), layers)[[1L]]
  expect_equal(c(band$xmin[1L], band$xmax[1L]), c(104, 156))
})

test_that("a second analysis with the same entry periods is left out", {
  r <- cco_exported()$results
  # Every entry period allows 26 weeks, and 4 of them 52 weeks.
  d <- tteplan_estimates_data(r, "03", "osd_a", follow_up = 26)
  expect_identical(unique(d$analysis), "all_periods")
  tab <- tteplan_estimates_table(d)
  expect_identical(nrow(tab), 4L)
  expect_match(tab$Group[4L], "^Every entry period allows 26 weeks")
  q <- tteplan_forest_plot(d)
  expect_match(q$patches$annotation$caption, "^Every entry period")
  d <- tteplan_estimates_data(r, "03", "osd_a", follow_up = 52)
  expect_identical(nrow(tteplan_estimates_table(d)), 6L)
  expect_null(tteplan_forest_plot(d)$patches$annotation$caption)
  # Both horizons: the note names the one it means.
  d <- tteplan_estimates_data(r, "03", "osd_a", follow_up = c(26, 52))
  expect_identical(nrow(d), 9L)
  expect_match(tteplan_estimates_table(d)$Group[10L], "26 weeks")
  plan <- cco_plan()$plan
  ids <- plan$ett[enrollment_id == "03" & follow_up == 26L]$ett_id
  expect_identical(
    unique(.build_forest_df(plan, keep_ett_ids = ids)$analysis),
    "all_periods"
  )
  # The workbook has both.
  arm <- cco_exported()$arm
  expect_length(unique(arm$`Entry periods`[arm$ETT %in% ids]), 2L)
})

test_that("the second analysis stays when its reporting decision differs", {
  # Every entry period allows 26 weeks, but the two analyses take their decisions
  # from other persons at 52 weeks.
  plan <- cco_plan()$plan$clone()
  ett <- plan$ett[enrollment_id == "03" & outcome_var == "osd_a"]
  part <- ett[follow_up == 26L]$ett_id
  full <- ett[follow_up == 52L]$ett_id
  record <- plan$results_ett[[full]]$horizon_ccw$full_follow_up$min8
  record$withheld <- TRUE
  record$reportable_weeks <- 0
  record$status <- paste0(.HORIZON_STATUS_PREFIX, ": test")
  plan$results_ett[[full]]$horizon_ccw$full_follow_up$min8 <- record
  plan$results_ett <- .s3_apply_ccw_rule(
    plan$results_ett,
    c(part, full),
    plan$ett
  )
  r <- .plan_results_object(plan)
  d <- tteplan_estimates_data(r, "03", "osd_a", follow_up = 26)
  expect_setequal(d$analysis, c("all_periods", "full_follow_up"))
  tab <- tteplan_estimates_table(d)
  expect_identical(nrow(tab), 6L)
  expect_false(any(grepl("is then the same", unlist(tab), fixed = TRUE)))
  expect_null(tteplan_forest_plot(d)$patches$annotation$caption)
  own <- .build_forest_df(plan, keep_ett_ids = part)
  expect_setequal(own$analysis, c("all_periods", "full_follow_up"))
  expect_null(.exhibit_same_note(own))
  # What the rule withholds is listed as not estimated.
  gone <- tteplan_not_estimated_data(r, "03", "osd_a", follow_up = 26)
  expect_setequal(gone$analysis, "full_follow_up")
})

test_that("a plan with clone-censor-weight only exports everything", {
  skip_if_not_installed("DiagrammeRsvg")
  skip_if_not_installed("rsvg")
  spec <- cst_spec(list(
    cst_enrollment("02", "clone_censor_weight"),
    cst_enrollment("03", "clone_censor_weight", 8L)
  ))
  spec$study$primary_result <- list(
    enrollment = "02",
    outcome = "osd_a",
    weeks = 52L,
    estimand = "pp"
  )
  spec$study$reporting <- list(
    comparisons = list("02" = "main", "03" = "main"),
    outcomes = c("osd_a", "osd_b")
  )
  plan <- cst_run(spec)
  est <- plan$get_estimates()
  expect_true(all(names(.ACC_SCHEMA$estimates) %in% names(est)))
  expect_identical(nrow(est), (3L + 1L) * 16L)
  out <- cco_export(plan)
  expect_identical(
    names(out$sheets),
    c(
      "Overview",
      "Specification",
      "Flow",
      "Flow by arm",
      "Table 1",
      "Results by arm",
      "Data checks"
    )
  )
  expect_match(cco_feasibility(plan)$text, "wrote", all = FALSE)
  r <- out$results
  expect_s3_class(tteplan_risk_plot(tteplan_risk_data(r)), "ggplot")
  d <- tteplan_estimates_data(r)
  expect_s3_class(tteplan_forest_plot(d), "ggplot")
  expect_s3_class(tteplan_estimates_table(d), "data.table")
  d <- tteplan_not_estimated_data(r)
  expect_s3_class(tteplan_estimates_table(d), "data.table")
  expect_s3_class(
    tteplan_feasibility_table(tteplan_feasibility_data(r)),
    "data.table"
  )
  t1 <- tteplan_table1_data(r, weighting = c("before", "after"))
  expect_s3_class(tteplan_table1(t1), "data.table")
  expect_s3_class(tteplan_flow_plot(tteplan_flow_data(r)), "grob")
  expect_identical(tteplan_select_ett(r)$enrollment_id, "02")
  # The design has no adherence table.
  expect_error(tteplan_adherence_data(r), "No stored adherence counts")
  expect_match(r$protocol_table[[3L]][2L], "A duration arm requires")
  # The export writes the study documents too.
  results <- list.files(plan$dir_results, "^results_autogenerated")
  expect_length(results, 1L)
  ids <- plan$ett[enrollment_id == "02" & follow_up == 52L]$ett_id
  utils::capture.output(
    paths <- plan$export(
      list(
        list(
          type = "survival",
          enrollment = "02",
          outcome = "osd_a",
          follow_up = 52L,
          age_group = plan$ett$age_group[1L]
        ),
        list(type = "forest", exposures = list(Drug = ids)),
        list(type = "consort", enrollment = "02"),
        list(type = "table1", enrollment = "02")
      ),
      withr::local_tempdir()
    )
  )
  expect_length(paths, 4L)
  expect_true(all(file.exists(paths)))
  csv <- data.table::fread(paths[4L])
  expect_match(csv$Variable[nrow(csv)], "share one column")
  utils::capture.output(expect_no_error(plan$results_summary()))
})

test_that("the exhibits work for 2, 3 and 4 arms", {
  r <- cco_exported()$results
  arms <- list(
    "02" = c("min8", "never"),
    "03" = c("min8", "min30", "never"),
    "04" = c("min8", "min20", "min40", "never")
  )
  for (id in names(arms)) {
    k <- length(arms[[id]])
    pairs <- choose(k, 2)
    d <- tteplan_estimates_data(r, id, "osd_a")
    expect_identical(nrow(d), as.integer(2L * pairs))
    expect_identical(sum(d$secondary), as.integer(2L * (pairs - k + 1L)))
    expect_identical(grepl("(secondary)", d$label, fixed = TRUE), d$secondary)
    expect_identical(unique(d$group_label), unname(.TTE_CCW_ANALYSES))
    tab <- tteplan_estimates_table(d)
    expect_identical(ncol(tab), 6L)
    expect_identical(tab[[3L]], .doc_count(round(10000 * d$risk_int)))
    q <- tteplan_forest_plot(d)
    # The text has 8.5 points at this width, and 7 or more at 7 inches.
    expect_gte(8.5 * 7 / attr(q, "figure_size")[["width"]], 7)
    risk <- tteplan_risk_data(r, id)
    expect_identical(unique(risk$arm), arms[[id]])
    subtitle <- ggplot2::get_labs(tteplan_risk_plot(risk))$subtitle
    if (k > 2L) {
      expect_identical(
        subtitle,
        "All arms except Control: same strategy until week 4."
      )
    } else {
      expect_null(subtitle)
    }
    t1 <- tteplan_table1_data(r, id)
    expect_identical(
      unique(t1$arm),
      c("overall", "intervention", "comparator")
    )
    # The note needs two duration arms.
    noted <- grepl("share one column", t1$variable[nrow(t1)], fixed = TRUE)
    expect_identical(noted, id != "02")
    rule <- tteplan_feasibility_data(r, id)
    expect_identical(nrow(rule), as.integer(4L * pairs))
    expect_identical(data.table::uniqueN(rule$label), as.integer(2L * pairs))
  }
  # A trial that the rule reports is not in the table of what is missing.
  d <- tteplan_not_estimated_data(r)
  expect_false(any(d$estimand == "itt" & d$enrollment_id != "01"))
  # Rows of both designs in one figure: the counts are events in both.
  both <- tteplan_estimates_data(r, c("01", "03"))
  expect_match(names(tteplan_estimates_table(both))[3L], "events")
})

test_that("the flow counts persons and person-trials apart in each arm", {
  skip_if_not_installed("DiagrammeR")
  skip_if_not_installed("DiagrammeRsvg")
  r <- cco_exported()$results
  for (id in c("02", "03", "04")) {
    d <- tteplan_flow_data(r, id)
    first <- d[!d$kind %in% c("arm", "leaving")]
    expect_setequal(first$arm, c("intervention", "comparator"))
    drawn <- first[first$kind == "selection"]
    after <- d[d$kind %in% c("arm", "leaving")]
    trials <- after[after$step == "trials"]
    # Each starter has a clone in each arm with a minimum.
    expect_setequal(
      trials$n_arm[!trials$reference],
      drawn$n_arm[drawn$arm == "intervention"]
    )
    expect_equal(
      trials$n_arm[trials$reference],
      drawn$n_arm[drawn$arm == "comparator"]
    )
    parts <- after[!after$step %in% c("persons", "trials")]
    total <- tapply(parts$n_arm, parts$arm, sum, na.rm = TRUE)
    expect_equal(as.vector(total[trials$arm]), trials$n_arm)
    dot <- tteplan_flow_diagram(d)$x$diagram
    expect_match(dot, "has one clone in each", fixed = TRUE)
    # Text of 10 points in a figure 7 inches wide has 7 points or more.
    svg <- DiagrammeRsvg::export_svg(DiagrammeR::grViz(.flow_long_dot(d, 76)))
    width <- as.numeric(sub('.*<svg width="([0-9.]+)pt".*', "\\1", svg))
    expect_lte(width, 720)
  }
})

test_that("$export() draws the exhibits of the design", {
  skip_if_not_installed("DiagrammeRsvg")
  skip_if_not_installed("rsvg")
  plan <- cco_plan()$plan
  ids <- plan$ett[enrollment_id == "03" & follow_up == 52L]$ett_id
  utils::capture.output(
    paths <- suppressWarnings(plan$export(
      list(
        list(
          type = "survival",
          enrollment = "03",
          outcome = "osd_a",
          follow_up = 52L,
          age_group = plan$ett$age_group[1L]
        ),
        list(type = "forest", exposures = list(Drug = ids)),
        list(type = "consort", enrollment = "03"),
        list(type = "table1", enrollment = "03")
      ),
      withr::local_tempdir()
    ))
  )
  expect_length(paths, 4L)
  expect_true(all(file.exists(paths)))
})

test_that("an export stops on a decision of another rule", {
  plan <- cco_plan()$plan$clone()
  plan$spec$min_expected_events_per_arm_per_year <- 3
  expect_error(plan$export_tables(), "do not hold the current decision")
  plan <- cco_plan()$plan$clone()
  plan$spec$enrollments[[3L]]$minimum_events_rule_exempt <- TRUE
  expect_error(plan$export_tables(), "do not hold the current decision")
})

test_that("the feasibility step gives the documents what they need", {
  plan <- cco_plan()$plan$clone()
  plan$feasibility <- cco_plan()$decisions
  text <- paste(
    unlist(lapply(c("osf", "sap", "methods"), function(doc) {
      return(doc_lines(paste0(doc, "_autogenerated"), plan, "feasibility"))
    })),
    collapse = " "
  )
  expect_match(text, "in every duration arm, until a stop comes too early")
  # Not every entry period allows 52 weeks.
  ett <- .doc_ett(plan)
  expect_false(.doc_ccw_same_periods(plan, ett, "feasibility"))
  short <- ett[which(ett$follow_up == 26L)]
  expect_true(.doc_ccw_same_periods(plan, short, "feasibility"))
})

test_that("the effective number names the outcome of each enrollment", {
  spec <- list(
    enrollments = list(
      list(id = "01", name = "Alpha"),
      list(id = "02", name = "Beta")
    )
  )
  person <- function(outcome, weights = "all") {
    return(list(weights = weights, outcome_name = outcome))
  }
  note <- function(...) return(.tte_ccw_effective_note(spec, list(...)))
  same <- note(`01` = person("Stroke"), `02` = person("Stroke"))
  expect_identical(
    same,
    "The effective number uses all weights, and the persons without the outcome Stroke."
  )
  differ <- note(`01` = person("Stroke"), `02` = person("Fracture"))
  expect_match(differ, "Alpha: [^:]*without the outcome Stroke\\.")
  expect_match(differ, "Beta: [^:]*without the outcome Fracture\\.")
  part <- note(`01` = person("Stroke"), `02` = person("Stroke", "treatment"))
  expect_match(part, "Beta: [^:]*treatment weights only")
})

test_that("the sheet of the persons has a note for each enrollment", {
  skip_if_not_installed("openxlsx")
  plan <- ccd_study(c("02", "03"))
  persons <- .acc_ccw_persons(plan)
  expect_length(persons, 2L)
  persons[[2L]]$outcome_name <- "Another outcome"
  wb <- openxlsx::createWorkbook()
  .write_ccw_persons_sheet(wb, plan, persons)
  cells <- openxlsx::readWorkbook(wb, .SHEET_CCW_PERSONS, colNames = FALSE)
  text <- paste(unlist(cells), collapse = " ")
  expect_match(text, persons[[1L]]$outcome_name, fixed = TRUE)
  expect_match(text, "without the outcome Another outcome.", fixed = TRUE)
})

test_that("TARGET item 8 says which counts are person-trials", {
  text <- .target_ccw_flow(ccd_study("02"))
  expect_false(any(grepl("persons in each arm", text, fixed = TRUE)))
  expect_match(
    text[1L],
    "All counts after the persons are person-trials:",
    fixed = TRUE
  )
})
