# s1, s2 and s3 for the design clone_censor_weight: against the direct engine,
# and beside a sequential enrollment.

skip_if_not_installed("yaml")
skip_if_not_installed("withr")

CST_CCW <- "clone_censor_weight"

# The mixed plan is built once for this file.
cst_mixed <- local({
  plan <- NULL
  function() {
    if (is.null(plan)) {
      # An error is kept too, so a broken stage fails each test at once.
      plan <<- tryCatch(
        cst_run(
          cst_spec(list(cst_enrollment("01"), cst_enrollment("02", CST_CCW))),
          envir = testthat::teardown_env()
        ),
        error = identity
      )
    }
    if (inherits(plan, "error")) {
      stop(plan)
    }
    return(plan)
  }
})

cst_id <- function(plan, enrollment, outcome, weeks) {
  ett <- plan$ett
  hit <- ett$enrollment_id == enrollment &
    ett$outcome_var == outcome &
    ett$follow_up == weeks
  return(ett$ett_id[hit])
}

# The direct engine: the enrollment of s1 with the follow-up of the fit, and the
# person-weeks of both whole skeleton files.
cst_direct_panel <- function(plan, outcome, follow_up) {
  row <- plan$ett[enrollment_id == "02"][1L]
  enrolled <- qs2_read(file.path(plan$dir_tteplan, row$file_imp))
  enrolled$design$follow_up_time <- follow_up
  es <- plan$enrollment_spec(match("02", unique(plan$ett$enrollment_id)))
  weeks <- lapply(plan$skeleton_files, function(f) {
    sk <- .s1_prepare_skeleton(es, f, plan$spec, derive_confounders = FALSE)
    return(tteplan_apply_derived_confounders(sk, plan$spec))
  })
  weeks <- data.table::rbindlist(weeks, use.names = TRUE)
  return(.tte_ccw_panel(enrolled, weeks, outcome, c(8L, 30L)))
}

cst_stored <- function(plan, outcome, weeks) {
  file <- .tte_ccw_fits(plan$ett, plan$spec)$file
  id <- cst_id(plan, "02", outcome, weeks)
  return(qs2_read(file.path(
    plan$dir_tteplan,
    file[match(id, plan$ett$ett_id)]
  )))
}

# The rows in a fixed order, by the id of the trial.
cst_by_trial <- function(x, trials, id = "enrollment_person_trial_id") {
  x <- data.table::copy(x)
  x[, key := trials[[id]][trial]]
  x[, trial := NULL]
  data.table::setkeyv(x, intersect(c("arm", "key", "week"), names(x)))
  data.table::setcolorder(x, sort(names(x)))
  return(as.data.frame(x))
}

# The results without stamps, times and ids that hold the position in the grid.
cst_plain <- function(x) {
  drop <- c(
    "computed_at",
    "data_files",
    "packages_s3",
    "spec_md5_s3",
    "spec_digest_s3",
    "s1_run_id",
    "s2_run_id",
    "description"
  )
  return(x[setdiff(names(x), drop)])
}

test_that("the panel of s1 gives the panel of each outcome and follow-up", {
  plan <- cst_mixed()
  file <- .tte_ccw_panel_file(plan$ett[enrollment_id == "02"]$file_imp[1L])
  for (outcome in c("osd_a", "osd_b")) {
    for (follow_up in c(3L, 26L, 52L, 104L)) {
      stored <- qs2_read(file.path(plan$dir_tteplan, file))
      got <- .tte_ccw_outcome_panel(stored, outcome, follow_up)
      want <- cst_direct_panel(plan, outcome, follow_up)
      expect_gt(sum(want$weeks$outcome, na.rm = TRUE), 0)
      expect_equal(
        cst_by_trial(got$weeks, got$trials),
        cst_by_trial(want$weeks, want$trials)
      )
      expect_equal(
        got$trials[order(enrollment_person_trial_id)],
        want$trials[order(enrollment_person_trial_id)],
        ignore_attr = TRUE
      )
      parts <- c("min_weeks", "period_width", "person_id_var")
      expect_identical(got[parts], want[parts])
    }
  }
})

test_that("the weights and risks of the stages equal the direct engine", {
  plan <- cst_mixed()
  for (outcome in c("osd_a", "osd_b")) {
    panel <- cst_direct_panel(plan, outcome, 52L)
    direct <- .tte_ccw_weights(panel)
    stored <- cst_stored(plan, outcome, 52L)
    expect_equal(
      cst_by_trial(stored$weights, stored$panel$trials),
      cst_by_trial(direct$weights, panel$trials),
      tolerance = 1e-6
    )
    expect_true(all(vapply(stored$models, `[[`, NA, "fitted")))
    # The shorter horizon reads the weights of the same fit.
    for (weeks in c(26L, 52L)) {
      got <- plan$results_ett[[cst_id(plan, "02", outcome, weeks)]]$ccw
      for (full in c(FALSE, TRUE)) {
        want <- .tte_ccw_risks(
          direct$weights,
          panel,
          seq_len(weeks),
          n_boot = 500L,
          seed = 1L,
          full_horizon = full
        )
        which <- if (full) "full_follow_up" else "all_periods"
        for (x in c("risks", "contrasts")) {
          table <- got[[x]][analysis == which][, analysis := NULL]
          cols <- setdiff(names(table), c("arm", "reference"))
          expect_equal(
            as.data.frame(table)[cols],
            as.data.frame(want[[x]])[cols],
            tolerance = 1e-6
          )
          name <- c(never = "never", `8` = "min8", `30` = "min30")
          expect_identical(table$arm, unname(name[want[[x]]$arm]))
        }
      }
    }
  }
})

test_that("the second analysis keeps the entry periods with the full follow-up", {
  plan <- cst_mixed()
  stored <- cst_stored(plan, "osd_a", 52L)
  enough <- stored$panel$trials$planned_end >= 52L
  expect_true(any(enough) && !all(enough))
  ccw <- plan$results_ett[[cst_id(plan, "02", "osd_a", 52L)]]$ccw
  count <- function(which) {
    return(
      ccw$risks[
        analysis == which & kind == "weight" & arm == "never" & weeks == 1L
      ]$persons_at_risk
    )
  }
  women <- function(rows) {
    return(data.table::uniqueN(stored$panel$trials$id[rows]))
  }
  at_risk <- stored$weights[arm == "never" & week == 0L]$trial
  expect_identical(count("all_periods"), women(at_risk))
  expect_identical(count("full_follow_up"), women(at_risk[enough[at_risk]]))
})

test_that("each contrast between two minima is secondary", {
  plan <- cst_mixed()
  ccw <- plan$results_ett[[cst_id(plan, "02", "osd_a", 52L)]]$ccw
  pairs <- unique(ccw$contrasts[, list(arm, reference, secondary)])
  expect_identical(pairs$arm, c("min8", "min30", "min30"))
  expect_identical(pairs$reference, c("never", "never", "min8"))
  expect_identical(pairs$secondary, c(FALSE, FALSE, TRUE))
  expect_identical(ccw$arms$arm, c("never", "min8", "min30"))
  expect_identical(ccw$arms$arm_name, c("Control", "8 weeks", "30 weeks"))
})

test_that("a mixed plan gives the sequential results of a sequential plan", {
  mixed <- cst_mixed()
  alone <- cst_run(cst_spec(list(cst_enrollment("01"))))
  for (i in seq_len(nrow(alone$ett))) {
    row <- alone$ett[i]
    id <- cst_id(mixed, "01", row$outcome_var, row$follow_up)
    expect_equal(
      cst_plain(mixed$results_ett[[id]]),
      cst_plain(alone$results_ett[[row$ett_id]]),
      tolerance = 1e-12
    )
  }
  expect_equal(
    cst_plain(mixed$results_enrollment[["01"]]),
    cst_plain(alone$results_enrollment[["01"]]),
    tolerance = 1e-12
  )
})

test_that("a plan with clone-censor-weight only runs, with the same results", {
  mixed <- cst_mixed()
  alone <- cst_run(cst_spec(list(cst_enrollment("02", CST_CCW))))
  # The log names this design only, and says what it leaves out.
  expect_false(any(grepl("ITT", cst_log$text)))
  expect_true(any(grepl(
    "Analyzing: 1 enrollment(s) + 6 clone-censor-weight ETT(s)",
    cst_log$text,
    fixed = TRUE
  )))
  expect_true(any(grepl("no subgroup analysis", cst_log$text, fixed = TRUE)))
  for (weeks in c(26L, 52L)) {
    a <- mixed$results_ett[[cst_id(mixed, "02", "osd_b", weeks)]]$ccw
    b <- alone$results_ett[[cst_id(alone, "02", "osd_b", weeks)]]$ccw
    a$models <- b$models <- NULL
    expect_equal(a, b, tolerance = 1e-12)
  }
})

test_that("the rare-condition rule removes the condition from the models", {
  plan <- cst_mixed()
  rare <- spr_var("osd_rare")
  expect_false(rare %in% unlist(plan$ett$confounder_vars))
  stored <- cst_stored(plan, "osd_a", 52L)
  terms <- all.vars(stored$models$continue$formula)
  expect_true("rd_x" %in% terms)
  expect_false(rare %in% terms)
})

test_that("a horizon-only follow-up has a fit of its own", {
  plan <- cst_mixed()
  fits <- .tte_ccw_fits(plan$ett, plan$spec)
  at <- function(weeks) {
    return(match(cst_id(plan, "02", "osd_a", weeks), plan$ett$ett_id))
  }
  expect_identical(plan$ett$follow_up[fits$fits], c(52L, 52L, 104L, 104L))
  expect_identical(fits$file[at(26L)], plan$ett$file_analysis[at(52L)])
  expect_identical(fits$file[at(104L)], plan$ett$file_analysis[at(104L)])
  expect_true(all(is.na(fits$file[plan$ett$enrollment_id == "01"])))
  only <- plan$results_ett[[cst_id(plan, "02", "osd_a", 104L)]]
  expect_null(only$ccw)
  expect_named(only$horizon_ccw, c("all_periods", "full_follow_up"))
  for (records in only$horizon_ccw) {
    expect_named(records, c("min8", "min30", "min30 vs min8"))
  }
})

# One s3 item of the 52-week or 26-week ETT, in this process.
cst_item <- function(plan, weeks) {
  i <- match(cst_id(plan, "02", "osd_a", weeks), plan$ett$ett_id)
  rule <- .tte_assert_horizon_rule_present(plan$spec, "test")
  return(.s3_ccw_items(
    i,
    plan$ett,
    plan$spec,
    plan$dir_tteplan,
    rule,
    n_threads = 1L
  )[[1L]])
}

test_that("s3 fits no model", {
  plan <- cst_mixed()
  no_fit <- function(...) stop("a model was fitted")
  local_mocked_bindings(.tte_ccw_fit = no_fit, .tte_ccw_weights = no_fit)
  got <- do.call(.s3_ccw_worker, cst_item(plan, 52L))
  want <- plan$results_ett[[cst_id(plan, "02", "osd_a", 52L)]]
  expect_length(got$ccw$skipped, 0L)
  expect_equal(got$ccw$risks, want$ccw$risks)
})

test_that("the s2 worker has 12 GB for vectors, whatever the user has set", {
  plan <- cst_mixed()
  before <- mem.maxVSize()
  withr::defer(mem.maxVSize(before))
  seen <- NULL
  weights <- .tte_ccw_weights
  local_mocked_bindings(.tte_ccw_weights = function(panel) {
    seen <<- mem.maxVSize()
    return(weights(panel))
  })
  file <- .tte_ccw_panel_file(plan$ett[enrollment_id == "02"]$file_imp[1L])
  mem.maxVSize(20 * 1024)
  made_by <- qs2_read(file.path(plan$dir_tteplan, file))$made_by
  .s2_ccw_worker(
    file.path(plan$dir_tteplan, file),
    "osd_a",
    26L,
    1L,
    made_by,
    "s2"
  )
  expect_equal(seen, 12 * 1024)
  expect_equal(mem.maxVSize(), 20 * 1024)
})

test_that("the expected events of the rule are those of the sequential rule", {
  plan <- cst_mixed()
  stored <- cst_stored(plan, "osd_a", 52L)
  record <- plan$results_ett[[
    cst_id(plan, "02", "osd_a", 52L)
  ]]$horizon_ccw$all_periods$min30
  # The rule on the rows of the weights, without a sum before it.
  rows <- stored$weights[arm %in% c("never", "30")]
  rows[, `:=`(
    treated = arm == "30",
    tstart = week,
    tstop = week + 1L,
    event = outcome
  )]
  rule <- list(min_expected_events = 0)
  want <- .tte_horizon_record(rows, "weight_trunc", 52, rule, "treated")
  expect_equal(record$windows, want$windows)
  expect_gt(min(record$windows$events_expected), 0)
})

# The 52-week and the 26-week ETT with another threshold, judged by the rule.
cst_judge <- function(plan, threshold, exempt = FALSE, part = threshold) {
  ids <- cst_id(plan, "02", "osd_a", 52L)
  ids <- c(cst_id(plan, "02", "osd_a", 26L), ids)
  results <- lapply(c(26L, 52L), function(weeks) {
    item <- cst_item(plan, weeks)
    item$horizon_rule <- list(
      min_expected_events = if (weeks == 26L) part else threshold,
      exempt = exempt
    )
    return(do.call(.s3_ccw_worker, item))
  })
  names(results) <- ids
  return(.s3_apply_ccw_rule(results, ids, plan$ett))
}

# The smallest expected events of each arm, in one analysis.
cst_smallest <- function(plan, analysis) {
  id <- cst_id(plan, "02", "osd_a", 52L)
  return(vapply(
    plan$results_ett[[id]]$horizon_ccw[[analysis]],
    function(r) min(r$windows$events_expected),
    1
  ))
}

test_that("the rule withholds an arm and its part-year", {
  plan <- cst_mixed()
  full <- cst_id(plan, "02", "osd_a", 52L)
  part <- cst_id(plan, "02", "osd_a", 26L)
  expected <- cst_smallest(plan, "all_periods")
  expect_gt(expected[["min8"]], expected[["min30"]])
  # A threshold between the two arms: min8 passes and min30 fails.
  got <- cst_judge(plan, mean(expected))
  for (id in c(full, part)) {
    now <- got[[id]]$ccw$contrasts
    old <- plan$results_ett[[id]]$ccw$contrasts
    all <- now$analysis == "all_periods"
    main <- all & !now$secondary
    fails <- main & now$arm == "min30"
    expect_true(all(is.na(now$rd[fails])))
    expect_true(all(is.na(now$rr_lo[fails])))
    expect_true(all(.tte_horizon_withheld(now$interval_status[fails])))
    expect_equal(now$rd[main & !fails], old$rd[main & !fails])
    # The risks stay, and the risk difference for death against never.
    main <- !now$secondary
    expect_equal(now$rd_death[main], old$rd_death[main])
    expect_equal(got[[id]]$ccw$risks, plan$results_ett[[id]]$ccw$risks)
  }
  record <- got[[part]]$horizon_ccw$all_periods$min30
  expect_identical(record$decided_by_ett, full)
  # An exempt enrollment keeps its estimates, and its record says so.
  exempt <- cst_judge(plan, mean(expected), exempt = TRUE)[[full]]
  expect_true(exempt$horizon_ccw$all_periods$min30$withheld)
  expect_equal(
    exempt$ccw$contrasts$rd,
    plan$results_ett[[full]]$ccw$contrasts$rd
  )
})

test_that("the second analysis has a decision of its own, on its own women", {
  plan <- cst_mixed()
  id <- cst_id(plan, "02", "osd_a", 52L)
  stored <- cst_stored(plan, "osd_a", 52L)
  own <- stored$panel$trials$planned_end >= 52L
  rows <- stored$weights[own[trial] & arm %in% c("never", "8")]
  rows[, `:=`(
    treated = arm == "8",
    tstart = week,
    tstop = week + 1L,
    event = outcome
  )]
  rule <- list(min_expected_events = 0)
  want <- .tte_horizon_record(rows, "weight_trunc", 52, rule, "treated")
  records <- plan$results_ett[[id]]$horizon_ccw
  expect_equal(records$full_follow_up$min8$windows, want$windows)
  # A threshold that arm min8 passes with all women, and fails with these.
  least <- c(
    cst_smallest(plan, "all_periods")[["min8"]],
    cst_smallest(plan, "full_follow_up")[["min8"]]
  )
  expect_gt(least[1L], least[2L])
  now <- cst_judge(plan, mean(least))[[id]]$ccw$contrasts
  main <- now$arm == "min8" & now$weeks == 52L & !now$secondary
  second <- now$analysis == "full_follow_up"
  # The untruncated weights follow the truncated ones.
  expect_setequal(now$kind[main & second], c("weight", "weight_trunc"))
  expect_true(all(is.na(now$rd[main & second])))
  expect_false(anyNA(now$rd[main & !second]))
})

test_that("a decision from a longer horizon needs the current rule", {
  plan <- cst_mixed()
  full <- cst_id(plan, "02", "osd_a", 52L)
  expect_error(cst_judge(plan, threshold = 0, part = 1), full)
  # The exemption: the part-year is exempt now, and its source was not.
  part <- cst_id(plan, "02", "osd_a", 26L)
  results <- plan$results_ett[c(part, full)]
  item <- cst_item(plan, 26L)
  item$horizon_rule$exempt <- TRUE
  results[[part]] <- do.call(.s3_ccw_worker, item)
  expect_error(.s3_apply_ccw_rule(results, part, plan$ett), full)
})

test_that("two enrollments can differ in follow-up and outcomes", {
  spec <- cst_spec(list(
    cst_enrollment("02", CST_CCW),
    cst_enrollment("03", CST_CCW, minima = c(8L, 20L, 40L))
  ))
  spec$feasibility_follow_up_weeks <- NULL
  spec$follow_up[[3L]] <- list(
    label = "2 years",
    weeks = 104L,
    only_enrollments = list("03")
  )
  # A specification has the same outcomes for all enrollments, and a grid can
  # have fewer.
  plan <- cst_run(spec, prepare = function(plan) {
    plan$ett <- plan$ett[!(enrollment_id == "03" & outcome_var == "osd_b")]
  })
  expect_setequal(names(plan$results_ett), plan$ett$ett_id)
  made_by <- function(enrollment) {
    return(.tte_ccw_panel_made_by(plan$ett, plan$spec, enrollment, "run"))
  }
  expect_identical(made_by("02")$follow_up, 52L)
  expect_identical(made_by("02")$outcome, c("osd_a", "osd_b"))
  expect_identical(made_by("03")$follow_up, 104L)
  expect_identical(made_by("03")$outcome, "osd_a")
  for (id in plan$ett$ett_id) {
    record <- plan$results_ett[[id]]$horizon_ccw$all_periods$min8
    expect_equal(record$follow_up, plan$ett[ett_id == id]$follow_up)
  }
})

test_that("a new decision of the source drops the part-year result", {
  plan <- cst_mixed()$clone()
  full <- cst_id(plan, "02", "osd_a", 52L)
  part <- cst_id(plan, "02", "osd_a", 26L)
  other <- cst_id(plan, "02", "osd_b", 26L)
  s3 <- function(threshold, ids) {
    plan$spec$min_expected_events_per_arm_per_year <- threshold
    return(utils::capture.output(suppressMessages(plan$s3_analyze(
      ett_ids = ids,
      n_workers = 1L,
      swereg_dev_path = .swereg_dev_path()
    ))))
  }
  s3(1, c(part, full))
  expect_false(anyNA(plan$results_ett[[part]]$ccw$contrasts$rd))
  # The same decision under the same rule keeps the result.
  kept <- plan$results_ett[[part]]
  s3(1, full)
  expect_identical(plan$results_ett[[part]], kept)
  told <- s3(5, full)
  expect_null(plan$results_ett[[part]])
  expect_false(is.null(plan$results_ett[[full]]))
  expect_false(is.null(plan$results_ett[[other]]))
  hit <- grep("dropped", told, value = TRUE)
  expect_length(hit, 1L)
  expect_match(hit, part, fixed = TRUE)
  # The stored numbers of the run stay as they were for the log.
  results <- plan$results_ett[full]
  before <- data.table::copy(results[[full]]$ccw$contrasts)
  results[[full]]$horizon_ccw$all_periods$min8$withheld <- TRUE
  results[[full]]$horizon_ccw$all_periods$min8$reportable_weeks <- 0
  now <- .s3_apply_ccw_rule(results, full, plan$ett)
  expect_equal(results[[full]]$ccw$contrasts, before)
  expect_false(isTRUE(all.equal(now[[full]]$ccw$contrasts, before)))
  # Both at once: nothing is dropped.
  told <- s3(5, c(part, full))
  expect_false(is.null(plan$results_ett[[part]]))
  expect_false(any(grepl("dropped", told)))
})

test_that("s3 stores nothing that the rule has not judged", {
  plan <- cst_mixed()$clone()
  part <- cst_id(plan, "02", "osd_a", 26L)
  # The 52-week ETT decides the 26-week one, and it has never run.
  plan$results_ett <- list()
  utils::capture.output(expect_error(
    suppressMessages(plan$s3_analyze(
      ett_ids = part,
      n_workers = 1L,
      swereg_dev_path = .swereg_dev_path()
    )),
    "holds no decision of the rule"
  ))
  expect_null(plan$results_ett[[part]])
})

test_that("s2 and s3 stop on a file that another run, or another fit, made", {
  plan <- cst_mixed()
  file <- basename(cst_item(plan, 52L)$weights_path)
  changed <- function(change) {
    other <- plan$clone()
    other$ett <- data.table::copy(plan$ett)
    change(other)
    return(cst_item(other, 52L))
  }
  # s3: the weights come from another s2 run than the grid says.
  item <- changed(function(p) p$ett[, s2_run_id := paste0(s2_run_id, "x")])
  expect_error(do.call(.s3_ccw_worker, item), file, fixed = TRUE)
  # s2: the panel comes from another s1 run than the plan says.
  panel <- .tte_ccw_panel_file(plan$ett[enrollment_id == "02"]$file_imp[1L])
  local_mocked_bindings(.batch_run_and_write = function(items, ...) {
    return(do.call(.s2_ccw_worker, items[[1L]]))
  })
  run <- function(s1_run_id) {
    return(utils::capture.output(.s2_ccw_run(
      plan$ett,
      plan$spec,
      plan$dir_tteplan,
      plan$dir_tteplan,
      c(s1 = s1_run_id, s2 = "s2"),
      1L,
      1L,
      NULL,
      NULL
    )))
  }
  expect_error(run("another"), panel, fixed = TRUE)
  expect_error(run(plan$s1_run_id), NA)
  # Each other field, on the same small function.
  good <- cst_item(plan, 52L)$made_by
  expect_null(.tte_ccw_check_file(good, good, file))
  for (field in names(good)) {
    bad <- good
    bad[[field]] <- if (is.numeric(bad[[field]])) 1L else "other"
    expect_error(.tte_ccw_check_file(bad, good, file), field)
    expect_error(.tte_ccw_check_file(NULL, good, file), file, fixed = TRUE)
  }
})

# A weight file of 600 women over 104 weeks, written by hand. All weights are 1.
# The 300 starters have 30 outcomes in the first 4 weeks, before the arms of 8
# and 30 weeks part, and none later. They are in both arms. The 300 comparators
# have one outcome in every second week.
cst_parted <- function(threshold, exempt = FALSE) {
  one <- data.table::CJ(trial = 1:600, week = 0:103)
  one[, `:=`(outcome = 0L, death = 0L, weight = 1, weight_trunc = 1)]
  end <- c(rep(0:3, length.out = 30L), rep(NA, 270L))
  end <- c(end, seq(1L, 103L, by = 2L), rep(NA, 248L))
  one <- one[is.na(end[trial]) | week <= end[trial]]
  one[week == end[trial], outcome := 1L]
  weights <- data.table::rbindlist(
    list(
      never = one[trial > 300L],
      `8` = one[trial <= 300L],
      `30` = one[trial <= 300L]
    ),
    idcol = "arm"
  )
  weights[, arm := factor(arm, c("never", "8", "30"))]
  panel <- list(
    trials = data.table::data.table(
      id = 1:600,
      enrollment_period_id = 1L,
      starter = 1:600 <= 300L,
      planned_end = 104L,
      lead = ifelse(1:600 <= 300L, 1L, NA),
      course = NA_integer_,
      ipw = 1
    ),
    weeks = data.table::copy(one)[, `:=`(loss = 0L, deviates = 0L)],
    min_weeks = c(8L, 30L),
    person_id_var = "id"
  )
  trials <- cbind(panel$trials, .tte_ccw_ends(panel))
  made_by <- list(
    run_id = "a",
    enrollment_id = "02",
    outcome = "osd_a",
    follow_up = 104L,
    min_weeks = c(8L, 30L)
  )
  path <- withr::local_tempfile(fileext = ".qs2")
  qs2::qs_save(
    list(
      weights = weights,
      models = list(),
      panel = list(
        trials = trials,
        persons = .tte_ccw_count_persons(panel),
        min_weeks = c(8L, 30L),
        period_width = 4L,
        person_id_var = "id"
      ),
      made_by = made_by,
      swereg_version_s2 = "test"
    ),
    path
  )
  spec <- cst_spec(list(cst_enrollment("02", CST_CCW)))
  result <- .s3_ccw_worker(
    path,
    "ETT",
    104L,
    .tte_ccw_arms(.tte_spec_normalize_regimes(spec), "02"),
    0.95,
    list(min_expected_events = threshold, exempt = exempt),
    TRUE,
    1L,
    made_by
  )
  return(.s3_apply_ccw_rule(list(ETT = result), "ETT", NULL)$ETT)
}

test_that("a contrast of two durations is judged by the rule on its own two arms", {
  got <- cst_parted(5)
  for (which in c("all_periods", "full_follow_up")) {
    records <- got$horizon_ccw[[which]]
    expect_false(records$min8$withheld)
    expect_false(records$min30$withheld)
    # The pair has events in year 1 and none in year 2.
    pair <- records[["min30 vs min8"]]
    expect_identical(pair$reportable_weeks, 52)
    expect_equal(pair$windows$events_expected, c(30, 30, 0, 0))
    x <- got$ccw$contrasts[analysis == which]
    expect_false(anyNA(x[secondary == FALSE]$rd))
    x <- x[secondary == TRUE]
    expect_false(anyNA(x[weeks <= 52L]$rd))
    expect_true(all(is.na(x[weeks > 52L]$rd)))
    expect_true(all(.tte_horizon_withheld(x[weeks > 52L]$interval_status)))
  }
  # An exemption covers this contrast too.
  expect_false(anyNA(cst_parted(5, exempt = TRUE)$ccw$contrasts$rd))
})

test_that("a duration that fails against never withholds its pair too", {
  # In year 1, each of the two arms has 30 outcomes, and the comparators have 26.
  # The pair passes on its own. With an RD against never, it would give the other.
  got <- cst_parted(29)
  for (analysis in c("all_periods", "full_follow_up")) {
    records <- got$horizon_ccw[[analysis]]
    expect_identical(records$min8$reportable_weeks, 0)
    pair <- records[["min30 vs min8"]]
    expect_true(pair$withheld)
    expect_identical(pair$reportable_weeks, 0)
    expect_true(all(!pair$by_year$reportable))
    expect_match(pair$status, "min[0-9]+ against never")
    expect_true(all(pair$windows$pass[1:2]))
  }
  x <- got$ccw$contrasts[secondary == TRUE]
  expect_setequal(x$kind, c("weight", "weight_trunc"))
  hidden <- c("rd", "rd_lo", "rr", "rr_hi", "rd_death", "rd_death_lo")
  expect_true(all(is.na(x[, hidden, with = FALSE])))
  # An exemption keeps all of them.
  x <- cst_parted(29, exempt = TRUE)$ccw$contrasts
  expect_false(anyNA(x[secondary == TRUE]$rd))
})

# A record of the rule, reported to `weeks` of 156, with the cut `cut`.
cst_record <- function(arm, reference, weeks, cut = 5) {
  return(list(
    arm = arm,
    reference = reference,
    rule = list(min_expected_events = 5, exempt = FALSE),
    follow_up = 156,
    reportable_weeks = weeks,
    withheld = weeks < 156,
    fail_lo = if (weeks < 156) weeks else NA_real_,
    fail_hi = if (weeks < 156) weeks + 52 else NA_real_,
    fail_arm = if (weeks < 156) "both" else NA_character_,
    status = if (weeks < 156) {
      paste0(.HORIZON_STATUS_PREFIX, ": both arms, weeks ", weeks)
    } else {
      .HORIZON_STATUS_PASS
    },
    max_passing_cut = cut,
    exempt = FALSE,
    by_year = data.table::data.table(
      year = 1:3,
      reportable = weeks >= 52 * 1:3,
      max_passing_cut = cut
    )
  ))
}

test_that("a pair is reported as long as itself and both of its arms", {
  judge <- function(short, long, pair) {
    records <- list(
      min52 = cst_record("min52", "never", short, 10),
      min104 = cst_record("min104", "never", long, 3),
      "min104 vs min52" = cst_record("min104", "min52", pair, 4)
    )
    out <- .tte_ccw_combine(records)
    # The contrasts against never do not depend on the pair.
    expect_identical(out[1:2], records[1:2])
    # A second pass changes nothing: a part-year takes a combined record.
    expect_identical(.tte_ccw_combine(out), out)
    return(out[[3L]])
  }
  expect_identical(judge(156, 156, 156)$withheld, FALSE)
  expect_identical(judge(156, 156, 156)$status, .HORIZON_STATUS_PASS)
  expect_equal(judge(104, 156, 156)$reportable_weeks, 104)
  expect_equal(judge(156, 52, 104)$reportable_weeks, 52)
  expect_equal(judge(156, 156, 52)$reportable_weeks, 52)
  got <- judge(156, 52, 104)
  expect_true(got$withheld)
  expect_identical(got$by_year$reportable, c(TRUE, FALSE, FALSE))
  expect_equal(got$max_passing_cut, 3)
  expect_match(got$status, "min104 against never")
  expect_no_match(judge(156, 156, 52)$status, "against never")
})

test_that("the plan of s3 saves and loads, and shows its results", {
  plan <- cst_mixed()
  suppressMessages(plan$save())
  utils::capture.output(
    back <- suppressMessages(
      tteplan_locate_and_load(plan$dir_tteplan)
    )
  )
  id <- cst_id(plan, "02", "osd_a", 52L)
  expect_equal(
    back$results_ett[[id]]$ccw$risks,
    plan$results_ett[[id]]$ccw$risks
  )
  shown <- utils::capture.output(back$results_summary())
  expect_true(any(grepl(id, shown, fixed = TRUE)))
  # The baseline tables read the imputed file, and not the weights.
  expect_message(back$recompute_baselines(force = TRUE), "recomputed 2")
  expect_equal(
    back$results_enrollment[["02"]]$table1_ipw,
    plan$results_enrollment[["02"]]$table1_ipw
  )
})

test_that("tte_stage() runs s3 and prints the checklist of the design", {
  plan <- cst_mixed()
  suppressMessages(plan$save())
  id <- cst_id(plan, "02", "osd_a", 52L)
  # The global progress handler cannot start inside a test.
  local_mocked_bindings(setup_progress_handlers = function(...) invisible())
  text <- utils::capture.output(suppressMessages(
    back <- tte_stage(
      "s3",
      plan$dir_tteplan,
      ett_ids = id,
      n_workers = 1L,
      swereg_dev_path = .swereg_dev_path()
    )
  ))
  expect_true(any(grepl("in every duration arm", text, fixed = TRUE)))
  expect_equal(
    back$results_ett[[id]]$ccw$contrasts,
    plan$results_ett[[id]]$ccw$contrasts
  )
})

test_that("s1 and s2 stamps guard s3 as in the sequential design", {
  plan <- cst_mixed()$clone()
  plan$ett <- data.table::copy(plan$ett)[, s1_run_id := NA_character_]
  expect_error(
    plan$s3_analyze(ett_ids = cst_id(plan, "02", "osd_a", 52L)),
    "s2"
  )
})
