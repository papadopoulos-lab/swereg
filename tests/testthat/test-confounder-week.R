# A panel row ends where a confounder changes, so each confounder is constant over
# the weeks of its row, and a deviation at the start of week b is modelled with the
# values up to week b - 1.
#
#  1. rows of single women, written by hand
#  2. the values in the last week before time zero
# 2b. the loop: what swereg must write, from the person-weeks alone
#  3. every row of a random study, against the loop
# 3b. the matrix: every way to enroll, against the loop
#  4. confounders that never change: the numbers of swereg before the split
#  5. the split changes no count
#  6. the probability of a split row, and the weeks that each fit keeps
#  7. the example with two visits
#  8. simulations with an exact truth
#  9. the split report, the message and the fill summary
# 10. panels without weekly boundaries
# 11. names of the user
# 12. a plan through s1, s2 and s3
# 13. the generated documents
#
# cw_random_study(), cw_analyse() and the simulation are in
# helper-tte_scenarios.R. The fixture holds the results of commit 6ce31f5a, made
# with the same calls.

skip_if_not_installed("data.table")

CWK_ENV <- new.env(parent = emptyenv())
CWK_ROW <- list(sentinel = "row_presence")

cwk_fixture <- function() {
  if (is.null(CWK_ENV$fixture)) {
    CWK_ENV$fixture <- readRDS(
      testthat::test_path("fixtures", "confounder-week-6ce31f5a.rds")
    )
  }
  return(CWK_ENV$fixture)
}


# ---------------------------------------------------------------------------
# 1. Rows written by hand
# ---------------------------------------------------------------------------

# One woman over 16 weeks: 4 weeks of enrollment, then follow-up weeks 0 to 11.
# Every argument names follow-up weeks, and -4 to -1 are the enrollment period.
#   sick     the weeks with the diagnosis
#   level    the weeks in which the second confounder is "b"
#   missing  the weeks in which `sick` is missing
#   off      the weeks in which she is not on her assigned arm
cwk_woman <- function(
  id,
  sick = integer(0),
  level = integer(0),
  missing = integer(0),
  off = integer(0),
  outcome = integer(0),
  dead = integer(0),
  absent = integer(0),
  arm = TRUE
) {
  week <- -4:11
  d <- data.table::data.table(
    id = id,
    isoyearweek = cw_weeks(16L),
    eligible = week < 0L,
    on = xor(arm, week %in% off),
    now = xor(arm, week %in% off),
    outcome = week %in% outcome,
    dead = week %in% dead,
    sick = week %in% sick,
    level = ifelse(week %in% level, "b", "a")
  )
  data.table::set(d, i = which(week %in% missing), j = "sick", value = NA)
  return(cw_rows(d, !week %in% absent))
}

# Women without any change, so that both arms exist.
cwk_fillers <- function(n = 6L) {
  return(data.table::rbindlist(lapply(seq_len(n), function(i) {
    return(cwk_woman(paste0("filler", i), arm = i %% 2L == 0L))
  })))
}

cwk_enroll <- function(
  women,
  tolerance = 0L,
  observed_var = CWK_ROW,
  confounders = c("sick", "level")
) {
  design <- cw_design(
    confounders,
    follow_up = 12L,
    now = "now",
    death_var = "dead",
    observed_var = observed_var,
    intervention_tolerance_weeks = tolerance
  )
  return(suppressMessages(TTEEnrollment$new(
    data.table::rbindlist(list(women, cwk_fillers())),
    design,
    ratio = 10,
    seed = 1L
  )))
}

# The rows of the woman "w" as text, one element for each row:
# "tstart-tstop sick", and with `stops` the reason that the row stops.
cwk_text <- function(d, stops = FALSE) {
  d <- cw_rows(d, d$id == "w")
  d <- d[order(d$tstart)]
  out <- paste0(d$tstart, "-", d$tstop, ifelse(d$sick, " sick", ""))
  out[is.na(d$sick)] <- paste0(d$tstart, "-", d$tstop, " NA")[is.na(d$sick)]
  if (stops) {
    why <- ifelse(
      d$event == 1L,
      " outcome",
      ifelse(
        d$event_death == 1L,
        " death",
        ifelse(
          d$censor_loss == 1L,
          " loss",
          ifelse(d$censor_deviation == 1L, " deviation", "")
        )
      )
    )
    out <- paste0(out, why)
  }
  return(out)
}

# The rows of one woman after enrollment, and after the stops are placed.
cwk_panel <- function(..., tolerance = 0L) {
  return(cwk_text(cwk_enroll(cwk_woman("w", ...), tolerance)$data))
}
cwk_stopped <- function(..., tolerance = 0L) {
  trial <- cwk_enroll(cwk_woman("w", ...), tolerance)
  trial$.__enclos_env__$private$s5_prepare_outcome("outcome", estimand = "pp")
  return(cwk_text(trial$data, stops = TRUE))
}

test_that("a diagnosis in each week of an interval starts a row in that week", {
  expect_identical(cwk_panel(), c("0-4", "4-8", "8-12"))
  expect_identical(cwk_panel(sick = 4:11), c("0-4", "4-8 sick", "8-12 sick"))
  expect_identical(
    cwk_panel(sick = 5:11),
    c("0-4", "4-5", "5-8 sick", "8-12 sick")
  )
  expect_identical(
    cwk_panel(sick = 6:11),
    c("0-4", "4-6", "6-8 sick", "8-12 sick")
  )
  expect_identical(
    cwk_panel(sick = 7:11),
    c("0-4", "4-7", "7-8 sick", "8-12 sick")
  )
})

test_that("a deviation in each week ends the row with the values of the week before", {
  # The diagnosis is in week 5, and the interval is weeks 4 to 7.
  sick <- 5:11
  expect_identical(
    cwk_stopped(sick = sick, off = 4:11),
    "0-4 deviation"
  )
  expect_identical(
    cwk_stopped(sick = sick, off = 6:11),
    c("0-4", "4-5", "5-6 sick deviation")
  )
  expect_identical(
    cwk_stopped(sick = sick, off = 7:11),
    c("0-4", "4-5", "5-7 sick deviation")
  )
  expect_identical(
    cwk_stopped(sick = sick, off = 8:11),
    c("0-4", "4-5", "5-8 sick deviation")
  )
  expect_identical(
    cwk_stopped(sick = sick, off = 9:11),
    c("0-4", "4-5", "5-8 sick", "8-9 sick deviation")
  )
})

test_that("a diagnosis in the week of the deviation is not in the last row", {
  expect_identical(
    cwk_stopped(sick = 5:11, off = 5:11),
    c("0-4", "4-5 deviation")
  )
  expect_identical(
    cwk_stopped(sick = 4:11, off = 4:11),
    "0-4 deviation"
  )
})

test_that("a tolerance of 2 weeks puts the deviation at the third discordant week", {
  expect_identical(
    cwk_stopped(sick = 6:11, off = 5:11, tolerance = 2L),
    c("0-4", "4-6", "6-7 sick deviation")
  )
  # The diagnosis is in week 7, the week of the deviation.
  expect_identical(
    cwk_stopped(sick = 7:11, off = 5:11, tolerance = 2L),
    c("0-4", "4-7 deviation")
  )
})

test_that("the end of the record cuts a split interval at its week", {
  expect_identical(
    cwk_stopped(sick = 5:11, absent = 7:11),
    c("0-4", "4-5", "5-7 sick loss")
  )
})

test_that("a gap cuts a split interval at its first absent week", {
  expect_identical(
    cwk_stopped(sick = 5:11, absent = 6L),
    c("0-4", "4-5", "5-6 sick loss")
  )
})

test_that("a death cuts a split interval after its week", {
  expect_identical(
    cwk_stopped(sick = 5:11, dead = 6L, absent = 7:11),
    c("0-4", "4-5", "5-7 sick death")
  )
})

test_that("an outcome cuts a split interval after its week", {
  expect_identical(
    cwk_stopped(sick = 5:11, outcome = 6L),
    c("0-4", "4-5", "5-7 sick outcome")
  )
  # In the week of the diagnosis, the outcome is in the row that starts there.
  expect_identical(
    cwk_stopped(sick = 5:11, outcome = 5L),
    c("0-4", "4-5", "5-6 sick outcome")
  )
})

test_that("a missing week after the diagnosis starts no row", {
  # Week 8 is the first week of an interval. The panel keeps its missing value,
  # and the fill writes the diagnosis into it.
  trial <- cwk_enroll(cwk_woman("w", sick = 5:11, missing = c(6L, 8L)))
  expect_identical(
    cwk_text(trial$data),
    c("0-4", "4-5", "5-8 sick", "8-12 NA")
  )
  trial$s1b_fill_followup_confounders()
  expect_identical(
    cwk_text(trial$data),
    c("0-4", "4-5", "5-8 sick", "8-12 sick")
  )
})

test_that("a value observed after a missing week starts a row in its own week", {
  # Missing in weeks 4 and 5, and the diagnosis is first seen in week 6.
  trial <- cwk_enroll(cwk_woman("w", sick = 6:11, missing = 4:5))
  trial$s1b_fill_followup_confounders()
  expect_identical(
    cwk_text(trial$data),
    c("0-4", "4-6", "6-8 sick", "8-12 sick")
  )
})

test_that("two confounders that change in different weeks start two rows", {
  trial <- cwk_enroll(cwk_woman("w", sick = 5:11, level = 7:11))
  d <- cw_rows(trial$data, trial$data$id == "w")
  expect_identical(d$tstart, c(0L, 4L, 5L, 7L, 8L))
  expect_identical(d$tstop, c(4L, 5L, 7L, 8L, 12L))
  expect_identical(d$sick, c(FALSE, FALSE, TRUE, TRUE, TRUE))
  expect_identical(d$level, c("a", "a", "a", "b", "b"))
})

test_that("a value that changes back starts a row each time", {
  expect_identical(
    cwk_panel(sick = 5:6),
    c("0-4", "4-5", "5-7 sick", "7-8", "8-12")
  )
})

# `d` of one woman with a second record of `week`, after the first one. The second
# record holds the diagnosis `value`.
cwk_repeat <- function(d, week, value) {
  first <- which(d$isoyearweek == cw_weeks(16L)[week + 5L])[1L]
  .tte_rows <- append(seq_len(nrow(d)), first, after = first)
  d <- d[.tte_rows]
  data.table::set(d, i = first + 1L, j = "sick", value = value)
  return(d)
}

test_that("a duplicated week gives the rows of its first value", {
  d <- cwk_repeat(cwk_woman("w", sick = 6:11), 5L, TRUE)
  expect_identical(
    cwk_text(cwk_enroll(d)$data),
    c("0-4", "4-6", "6-8 sick", "8-12 sick")
  )
})

test_that("a duplicated week is not carried into a missing week", {
  # Week 5 says FALSE and then TRUE, week 6 is missing, and week 7 says TRUE.
  d <- cwk_repeat(cwk_woman("w", sick = 7:11, missing = 6L), 5L, TRUE)
  trial <- cwk_enroll(d)
  trial$s1b_fill_followup_confounders()
  expect_identical(
    cwk_text(trial$data),
    c("0-4", "4-7", "7-8 sick", "8-12 sick")
  )
})

test_that("a duplicate of a missing week gives no value", {
  # The first record of week 5 is missing, and the second one says TRUE.
  d <- cwk_repeat(cwk_woman("w", sick = 7:11, missing = 5L), 5L, TRUE)
  trial <- cwk_enroll(d)
  trial$s1b_fill_followup_confounders()
  expect_identical(
    cwk_text(trial$data),
    c("0-4", "4-7", "7-8 sick", "8-12 sick")
  )
})

test_that("a duplicate in the first week of an interval gives no value", {
  d <- cwk_repeat(cwk_woman("w", sick = 6:11), 4L, TRUE)
  expect_identical(
    cwk_text(cwk_enroll(d)$data),
    c("0-4", "4-6", "6-8 sick", "8-12 sick")
  )
})

test_that("an annual row gives no value to the weekly rows", {
  d <- cwk_woman("w", sick = 5:11, missing = -4:4)
  .tte_rows <- c(1L, seq_len(nrow(d)))
  d <- d[.tte_rows]
  data.table::set(d, i = 1L, j = "isoyearweek", value = "2019-**")
  data.table::set(d, i = 1L, j = "eligible", value = FALSE)
  data.table::set(d, i = 1L, j = "sick", value = TRUE)
  trial <- cwk_enroll(d)
  expect_identical(
    cwk_text(trial$data),
    c("0-4 NA", "4-5 NA", "5-8 sick", "8-12 sick")
  )
  before <- trial$confounders_before_time_zero
  mine <- startsWith(before$enrollment_person_trial_id, "w.")
  expect_identical(before$sick[mine], NA)
})

# The rows without `observed_var`, where an absent week does not stop follow-up.
cwk_unobserved <- function(...) {
  return(cwk_text(cwk_enroll(cwk_woman("w", ...), observed_var = NULL)$data))
}

test_that("an absent first week of an interval takes the last observed value", {
  expect_identical(
    cwk_unobserved(sick = 5:11, absent = 4L),
    c("0-4", "4-5", "5-8 sick", "8-12 sick")
  )
  expect_identical(
    cwk_unobserved(sick = 6:11, absent = 4:5),
    c("0-4", "4-6", "6-8 sick", "8-12 sick")
  )
  # With `observed_var` follow-up stops at the gap.
  expect_identical(
    cwk_panel(sick = 5:11, absent = 4L),
    c("0-4", "4-5", "5-8 sick", "8-12 sick")
  )
  expect_identical(cwk_stopped(sick = 5:11, absent = 4L), "0-4 loss")
})

test_that("an absent first week without a change starts no row", {
  expect_identical(cwk_unobserved(absent = 4L), c("0-4", "4-8", "8-12"))
  expect_identical(
    cwk_unobserved(sick = 2:11, absent = 4L),
    c("0-2", "2-4 sick", "4-8 sick", "8-12 sick")
  )
})

test_that("an absent week of time zero takes the value of the enrollment period", {
  expect_identical(
    cwk_unobserved(sick = 1:11, absent = 0L),
    c("0-1", "1-4 sick", "4-8 sick", "8-12 sick")
  )
})

test_that("an absent interval gets a row, and the later rows keep their weeks", {
  # Weeks 4 to 8 are absent, and the diagnosis is in week 9.
  expect_identical(
    cwk_unobserved(sick = 9:11, absent = 4:8),
    c("0-4", "4-8", "8-9", "9-12 sick")
  )
  # The last observed value before the interval, and not the first one after it.
  expect_identical(
    cwk_unobserved(sick = 8:11, absent = 4:7),
    c("0-4", "4-8", "8-12 sick")
  )
  expect_identical(
    cwk_unobserved(sick = 2:7, absent = 4:7),
    c("0-2", "2-4 sick", "4-8 sick", "8-12")
  )
})

test_that("absent first intervals get rows from time zero on", {
  expect_identical(
    cwk_unobserved(sick = 5:11, absent = 0:3),
    c("0-4", "4-5", "5-8 sick", "8-12 sick")
  )
  expect_identical(
    cwk_unobserved(sick = 10:11, absent = 0:8),
    c("0-4", "4-8", "8-10", "10-12 sick")
  )
})

test_that("no interval is added after the last record", {
  expect_identical(
    cwk_unobserved(sick = 5:11, absent = 8:11),
    c(
      "0-4",
      "4-5",
      "5-8 sick"
    )
  )
})

test_that("an absent interval adds no row when the design has observed_var", {
  trial <- cwk_enroll(cwk_woman("w", absent = 4:7))
  expect_identical(cwk_text(trial$data), c("0-4", "4-8"))
  trial$.__enclos_env__$private$s5_prepare_outcome("outcome")
  expect_identical(cwk_text(trial$data, stops = TRUE), "0-4 loss")
})

test_that("a row for an absent interval holds the last treatment and no outcome", {
  # The outcome and the death are in week 3, the last record before the interval.
  trial <- cwk_enroll(
    cwk_woman("w", absent = 4:7, off = 3L, outcome = 3L, dead = 3L),
    observed_var = NULL
  )
  d <- cw_rows(trial$data, trial$data$id == "w")
  expect_identical(d$tstart, c(0L, 4L, 8L))
  expect_identical(d$now, c(FALSE, FALSE, TRUE))
  expect_identical(d$outcome, c(1L, 0L, 0L))
  expect_identical(d$dead, c(1L, 0L, 0L))
  weeks <- match(d$isoyearweek, cstime::dates_by_isoyearweek$isoyearweek) - 1L
  expect_identical(weeks, (d$enrollment_period_id + 1L) * 4L + d$tstart)
})

test_that("an event after an absent interval keeps its week", {
  stopped <- function(...) {
    trial <- cwk_enroll(cwk_woman("w", ...), observed_var = NULL)
    trial$.__enclos_env__$private$s5_prepare_outcome("outcome")
    return(cwk_text(trial$data, stops = TRUE))
  }
  expect_identical(
    stopped(absent = 4:7, outcome = 9L),
    c("0-4", "4-8", "8-12 outcome")
  )
  # She leaves her arm in week 3, and the interval before week 8 has no record.
  expect_identical(stopped(absent = 0:3, off = 5:11), "0-4 deviation")
})

test_that("an absent first week without an earlier value holds a missing value", {
  expect_identical(
    cwk_unobserved(sick = 5:11, missing = -4:3, absent = 4L),
    c("0-4 NA", "4-5 NA", "5-8 sick", "8-12 sick")
  )
})

# Women in the trial of the period of weeks 0 to 3, by `enrolled_ids` without
# the recruiting week. Time zero is week 4.
cwk_without_week <- function(d, follow_up = 8L) {
  first <- match(cw_weeks(1L), cstime::dates_by_isoyearweek$isoyearweek) - 1L
  ids <- data.table::data.table(
    id = unique(d$id),
    enrollment_period_id = first %/% 4L + 1L,
    intervention = TRUE
  )
  return(TTEEnrollment$new(
    d,
    cw_design(c("sick", "level"), follow_up = follow_up, now = "now"),
    enrolled_ids = ids
  ))
}

test_that("without a recruiting week no value comes from before the enrollment period", {
  # The trial of the period of weeks 0 to 3, with time zero in week 4. She has no
  # record from week 0 to week 4, and the value of week -1 is from before.
  d <- cwk_woman("w", sick = 5:11, absent = 0:4)
  trial <- cwk_without_week(d)
  expect_identical(cwk_text(trial$data), c("0-1 NA", "1-4 sick", "4-8 sick"))
  expect_identical(trial$confounders_before_time_zero$sick, NA)
})

test_that("without a snapshot, the carried value enters the row itself", {
  # Time zero is week 4. The diagnosis of week 2 holds through the absent weeks 4 to
  # 7 and the missing week 8, and week 9 confirms it.
  woman <- cwk_woman("w", sick = 2:11, absent = 4:7, missing = 8L)
  trial <- cwk_without_week(woman)
  expect_identical(cwk_text(trial$data), c("0-4 sick", "4-8 sick"))
  trial$s1b_fill_followup_confounders()
  expect_identical(cwk_text(trial$data), c("0-4 sick", "4-8 sick"))
  # Without an earlier value the weeks stay missing.
  trial <- cwk_without_week(cwk_woman("w", sick = 6:11, missing = 0:5))
  expect_identical(cwk_text(trial$data), c("0-2 NA", "2-4 sick", "4-8 sick"))
})

# The first absent week and the rows after the stops for one woman of `enrolled_ids`.
# Time zero is week 4. `form` says how the weeks `away` are not observed: they have
# no record, or a record that says so.
cwk_away <- function(away, form, with_week) {
  first <- match(cw_weeks(1L), cstime::dates_by_isoyearweek$isoyearweek) - 1L
  d <- cwk_woman("w", sick = 9:11, absent = if (form == "rows") away)
  data.table::set(
    d,
    j = "seen",
    value = !d$isoyearweek %in% cw_weeks(16L)[away + 5L]
  )
  ids <- data.table::data.table(
    id = "w",
    enrollment_period_id = first %/% 4L + 1L,
    intervention = TRUE
  )
  if (with_week) {
    data.table::set(ids, j = "recruit_week_index", value = first + 4L)
  }
  observed_var <- if (form == "rows") CWK_ROW else list(column = "seen")
  trial <- TTEEnrollment$new(
    d,
    cw_design("sick", 8L, now = "now", observed_var = observed_var),
    enrolled_ids = ids
  )
  gap <- trial$data$weeks_to_observation_gap[1L]
  trial$.__enclos_env__$private$s5_prepare_outcome("outcome")
  return(list(gap = gap, rows = nrow(trial$data)))
}

test_that("ids with the recruiting week stop at a time zero without a record", {
  # Absent from week 3 on, or from week 1 on and through the first interval.
  expect_identical(cwk_away(3:5, "rows", TRUE), list(gap = 0L, rows = 0L))
  expect_identical(cwk_away(1:8, "rows", TRUE), list(gap = 0L, rows = 0L))
  # Absent from time zero on.
  expect_identical(cwk_away(4:5, "rows", TRUE), list(gap = 0L, rows = 0L))
})

test_that("ids with the recruiting week stop at a time zero marked as not observed", {
  expect_identical(cwk_away(3:5, "column", TRUE), list(gap = 0L, rows = 0L))
  expect_identical(cwk_away(1:8, "column", TRUE), list(gap = 0L, rows = 0L))
})

test_that("ids without the recruiting week stop at an unobserved time zero too", {
  for (form in c("rows", "column")) {
    expect_identical(cwk_away(3:5, form, FALSE), list(gap = 0L, rows = 0L))
  }
})

test_that("a person who is observed at time zero keeps her follow-up", {
  for (form in c("rows", "column")) {
    expect_identical(cwk_away(3L, form, TRUE)$gap, NA_integer_)
    expect_identical(cwk_away(6L, form, TRUE), list(gap = 2L, rows = 1L))
  }
})

test_that("the time-zero record never takes a value of a follow-up row", {
  record <- function(...) {
    trial <- cwk_without_week(cwk_woman("w", ...))
    stopifnot(!any(startsWith(names(trial$data), ".tte_entry__")))
    trial$.__enclos_env__$private$s5_prepare_outcome("outcome")
    return(trial$time_zero_deviation$sick)
  }
  # Missing from week 0 to week 3, and the diagnosis is in week 4: time zero.
  expect_identical(record(sick = 4:11, missing = 0:3), NA)
  # The value before time zero, when there is one.
  expect_identical(record(sick = 4:11), FALSE)
  expect_identical(record(sick = 2:3), TRUE)
})

test_that("the time-zero record takes the recruiting week when the panel has it", {
  trial <- cwk_enroll(cwk_woman("w", sick = 0:11, missing = -4:-1))
  mine <- which(trial$data$id == "w")
  expect_identical(trial$data$sick[mine[1L]], TRUE)
  data.table::set(trial$data, i = mine, j = ".tte_entry__sick", value = FALSE)
  trial$.__enclos_env__$private$s5_prepare_outcome("outcome")
  record <- trial$time_zero_deviation
  expect_identical(
    record$sick[startsWith(record$enrollment_person_trial_id, "w.")],
    FALSE
  )
})

test_that("the time-zero model stops for a value that is missing before time zero", {
  women <- data.table::rbindlist(lapply(1:40, function(i) {
    return(cwk_woman(
      paste0("w", i),
      sick = if (i %% 3L == 0L) -4:11 else 4:11,
      level = if (i %% 5L == 0L) -4:11 else integer(0),
      missing = if (i == 40L) 0:3 else integer(0),
      off = if (i %% 4L == 0L || i %% 9L == 0L) 4:11 else integer(0)
    ))
  }))
  trial <- cwk_without_week(women)
  trial$.__enclos_env__$private$s5_prepare_outcome("outcome")
  record <- trial$time_zero_deviation
  expect_identical(sum(is.na(record$sick)), 1L)
  data.table::set(trial$data, j = "ipw", value = 1)
  expect_error(
    trial$.__enclos_env__$private$s6_ipcw_pp(estimate_ipcw_pp_with_gam = FALSE),
    "person-trials: 40, missing: 1"
  )
})

test_that("a panel that swereg did not enroll keeps the value of its first row", {
  trial <- cwk_without_week(cwk_woman("w", sick = 4:11, missing = 0:3))
  own <- TTEEnrollment$new(trial$data, trial$design, data_level = "trial")
  own$.__enclos_env__$private$s5_prepare_outcome("outcome")
  expect_identical(own$time_zero_deviation$sick, TRUE)
})

test_that("without a recruiting week, absent first intervals get rows without a value", {
  # Her first record after week -1 is in week 9, the second interval.
  trial <- cwk_without_week(cwk_woman("w", sick = 9:11, absent = 0:8))
  expect_identical(cwk_text(trial$data), c("0-4 NA", "4-5 NA", "5-8 sick"))
  expect_identical(trial$data$now, c(TRUE, TRUE, TRUE))
  # The last treatment before the interval, also when it is from before.
  trial <- cwk_without_week(cwk_woman("w", off = -1L, absent = 0:8))
  expect_identical(trial$data$now, c(FALSE, FALSE, TRUE))
})

test_that("a row for absent weeks holds no outcome and no death", {
  trial <- cwk_enroll(
    cwk_woman(
      "w",
      sick = 5:11,
      absent = 4L,
      off = 5:11,
      outcome = c(3L, 5L),
      dead = c(3L, 5L)
    ),
    observed_var = NULL
  )
  d <- cw_rows(trial$data, trial$data$id == "w")
  expect_identical(d$tstart, c(0L, 4L, 5L, 8L))
  expect_identical(d$outcome, c(1L, 0L, 1L, 0L))
  expect_identical(d$dead, c(1L, 0L, 1L, 0L))
  # The treatment is that of the last record before the row.
  expect_identical(d$now, c(TRUE, TRUE, FALSE, FALSE))
})

test_that("the rows of one interval share the period and the interval", {
  trial <- cwk_enroll(cwk_woman("w", sick = 5:11))
  d <- cw_rows(trial$data, trial$data$id == "w")
  expect_identical(d$period_id - d$enrollment_period_id, c(1L, 2L, 2L, 3L))
  expect_identical(d$trial_week, c(0L, 4L, 4L, 8L))
  expect_identical(d$person_weeks, d$tstop - d$tstart)
})


# ---------------------------------------------------------------------------
# 2. The last week before time zero
# ---------------------------------------------------------------------------

# The model of a deviation at time zero, and what the treatment model reads.
cwk_at_zero <- function(...) {
  trial <- cwk_enroll(cwk_woman("w", ...))
  id <- unique(trial$data$enrollment_person_trial_id[trial$data$id == "w"])
  entry <- trial$data$.tte_entry__sick[trial$data$id == "w"][1L]
  before <- trial$confounders_before_time_zero
  trial$.__enclos_env__$private$s5_prepare_outcome("outcome", estimand = "pp")
  record <- trial$time_zero_deviation
  return(list(
    entry = entry,
    before = before$sick[before$enrollment_person_trial_id == id],
    record = record$sick[record$enrollment_person_trial_id == id]
  ))
}

test_that("the time-zero model reads the last week before time zero", {
  # Recruited in week -4, with the diagnosis in week -2.
  x <- cwk_at_zero(sick = -2:11)
  expect_false(x$entry)
  expect_true(x$before)
  expect_true(x$record)
})

test_that("a diagnosis in the week of time zero is not in the time-zero model", {
  expect_false(cwk_at_zero(sick = 0:11)$record)
})

test_that("a missing week before time zero takes the last observed value", {
  expect_true(cwk_at_zero(sick = -3:11, missing = -1L)$record)
})

cwk_before_zero <- function(d) {
  before <- cwk_enroll(d)$confounders_before_time_zero
  mine <- startsWith(before$enrollment_person_trial_id, "w.")
  return(before$sick[mine])
}

test_that("a duplicate of the last week before time zero gives no value", {
  # The second record of week -1 says TRUE.
  expect_false(cwk_before_zero(cwk_repeat(cwk_woman("w"), -1L, TRUE)))
})

test_that("a duplicate of a missing last week before time zero gives no value", {
  # The first record of week -1 is missing, and week -2 says FALSE.
  d <- cwk_repeat(cwk_woman("w", missing = -1L), -1L, TRUE)
  expect_false(cwk_before_zero(d))
})

test_that("a duplicate is not carried into a missing last week before time zero", {
  # Week -2 says FALSE and then TRUE, and week -1 is missing.
  d <- cwk_repeat(cwk_woman("w", missing = -1L), -2L, TRUE)
  expect_false(cwk_before_zero(d))
})

test_that("a value from before the recruiting week is not carried forward", {
  # Eligible from week -2 on, so week -2 recruits her. The diagnosis of week -3
  # is before it, and `sick` is missing from then until week 5.
  d <- cwk_woman("w", sick = -3:11, missing = -2:4)
  data.table::set(d, i = 1:2, j = "eligible", value = FALSE)
  trial <- cwk_enroll(d)
  expect_identical(
    cwk_text(trial$data),
    c("0-4 NA", "4-5 NA", "5-8 sick", "8-12 sick")
  )
  expect_identical(
    trial$confounders_before_time_zero$sick[
      startsWith(
        trial$confounders_before_time_zero$enrollment_person_trial_id,
        "w."
      )
    ],
    NA
  )
})

test_that("a person-trial without a stored value before time zero stops s4", {
  trial <- cwk_enroll(cwk_woman("w", sick = 5:11))
  .tte_rows <- 1L
  trial$confounders_before_time_zero <-
    trial$confounders_before_time_zero[.tte_rows]
  expect_error(
    trial$.__enclos_env__$private$s5_prepare_outcome("outcome"),
    "confounders_before_time_zero"
  )
})


# ---------------------------------------------------------------------------
# 2b. The loop: what swereg MUST write, from the person-weeks alone
# ---------------------------------------------------------------------------
#
# The functions `cwk_mx_candidates()`, `cwk_mx_loop()` and `cwk_mx_table()` read the
# person-weeks and the list of enrolled ids. They call no function of swereg and
# they get no output of swereg. Follow-up weeks count from time zero.
#
# Values
#   1. Only the first record of a week gives a confounder value.
#   2. A person-trial carries values from its recruiting week on, or without one
#      from the first week of its enrollment period on.
#   3. A week without a value, or without a record, holds the last value before
#      it. It has no value when there is none.
# Rows
#   4. Time zero is the first week after the enrollment period. Follow-up has
#      intervals of 4 weeks, up to the interval of the last record.
#   5. A row starts with each interval, and in each week in which a value differs
#      from the week before. With `observed_var`, an interval without a record has
#      no row.
#   6. With recruiting-week columns, a row keeps the gap of its first record until
#      the fill. The fill writes the value of rule 3, or the imputed value of the
#      recruiting week where rule 3 gives none.
#   7. The model of a deviation at time zero reads the last week before time zero.
#      Without a value there, it reads the recruiting week when the panel has it.
# Stops with `observed_var`
#   8. A week is observed when it has a record, and with a column when the record
#      says so. The week of death always counts as observed.
#   9. The outcome and the death stop follow-up after their week.
#  10. Loss stops it at the first week that is not observed.
#  11. A deviation stops it at the start of discordant week `k + 1` in a row, where
#      `k` is the tolerance of the arm. The run starts at time zero or later, and
#      each of its weeks is observed by the column or the record.
# Stops without `observed_var`
#  12. The outcome and the death stop follow-up at the end of their interval. Loss
#      stops it at the end of the last interval.
#  13. A deviation stops it at the start of the first interval whose last treatment
#      is not that of the arm. An interval without a record has the treatment of
#      the last record before it. No tolerance applies.
# Both
#  14. The planned end is the end of follow-up, or the end of the administrative week
#      when that is earlier. The administrative end counts from the first record of
#      the first interval. Without such a record it counts from time zero.
#  15. The earliest stop ends follow-up. On a tie the order is: outcome, death,
#      planned end, loss, deviation.
#  16. The loss model reads each row before the stop, apart from a last row that
#      ends in the outcome or in a death. The deviation model reads the same rows,
#      apart from a last row that ends in a loss.

# The person-trials that a direct draw can take: at least one eligible week in the
# enrollment period. A woman is in the intervention arm when she is on treatment in
# one of these weeks. With `observed_var` she is observed at time zero, and has no
# outcome in the enrollment period. A period needs one woman of the intervention arm.
# A draw with a very large ratio takes all of them.
cwk_mx_candidates <- function(d, observed) {
  week <- match(d$isoyearweek, cstime::dates_by_isoyearweek$isoyearweek) - 1L
  open <- which(d$eligible & !is.na(d$on))
  open <- open[order(d$id[open], week[open])]
  key <- paste(d$id[open], week[open] %/% 4L)
  first <- open[!duplicated(key)]
  on <- tapply(d$on[open], key, any)
  out <- data.frame(
    id = d$id[first],
    period = week[first] %/% 4L,
    start = week[first],
    arm = as.vector(on[paste(d$id[first], week[first] %/% 4L)])
  )
  if (observed) {
    at_zero <- paste(out$id, out$period * 4L + 4L) %in%
      paste(d$id, week)[d$seen]
    ill <- paste(out$id, out$period) %in%
      paste(d$id, week %/% 4L)[d$outcome]
    out <- out[at_zero & !ill, ]
  }
  return(out[out$period %in% out$period[out$arm], ])
}

# The rules of one design.
#   observed   does the design have `observed_var`?
#   weeks      the weeks of all intervals
#   follow_up  the planned end
#   tolerance  of the intervention arm and of the comparator arm
#   admin      the administrative week, 0-based, or `Inf`
cwk_mx_rules <- function(
  observed,
  confounders = .CW_CONFOUNDERS,
  weeks = 28L,
  follow_up = 26L,
  tolerance = c(0L, 0L),
  admin = Inf
) {
  return(list(
    observed = observed,
    confounders = confounders,
    weeks = weeks,
    follow_up = follow_up,
    tolerance = tolerance,
    admin = admin
  ))
}

# The first week, and the week after it, of the first TRUE of `x`, or `Inf`.
cwk_mx_after <- function(x) {
  return(if (any(x)) which(x)[1L] else Inf)
}

# The stops of one person-trial. `record` holds the record of each follow-up week,
# `NA` for none. `earlier` is the last record of the woman before time zero, and
# `n_weeks` the weeks up to the end of the interval of her last record.
cwk_mx_stops <- function(d, record, earlier, n_weeks, arm, zero, rules) {
  has <- !is.na(record)
  yes <- function(x) has & x[record] %in% TRUE
  seen <- yes(d$seen)
  weeks <- length(record)
  leaves <- Inf
  if (rules$observed) {
    counts <- seen | yes(d$dead)
    event <- cwk_mx_after(counts & yes(d$outcome))
    death <- cwk_mx_after(counts & yes(d$dead))
    lost <- cwk_mx_after(!counts) - 1
    k <- rules$tolerance[if (arm) 1L else 2L]
    off <- seen & !(d$now[record] %in% arm)
    run <- 0L
    for (w in seq_len(weeks)) {
      run <- if (off[w]) run + 1L else 0L
      if (run == k + 1L) {
        leaves <- w - 1
        break
      }
    }
  } else {
    interval <- (seq_len(weeks) - 1L) %/% 4L
    end_of <- function(x) {
      return(if (any(x)) 4 * (interval[which(x)[1L]] + 1) else Inf)
    }
    event <- end_of(yes(d$outcome))
    death <- end_of(yes(d$dead))
    lost <- n_weeks
    treatment <- d$now[earlier]
    for (j in seq_len(n_weeks / 4) - 1) {
      mine <- record[interval == j & has]
      if (length(mine) > 0L) {
        treatment <- d$now[mine[length(mine)]]
      }
      if (!(treatment %in% arm)) {
        leaves <- 4 * j
        break
      }
    }
  }
  opens <- which(has[1:4])
  base <- zero + if (length(opens) > 0L) opens[1L] - 1L else 0L
  planned <- min(rules$follow_up, rules$admin - base + 1)
  others <- min(event, death, planned, lost)
  stop <- min(others, leaves)
  why <- if (leaves < others) {
    "deviation"
  } else if (stop == event) {
    "event"
  } else if (stop == death) {
    "death"
  } else if (stop == planned) {
    "end"
  } else {
    "loss"
  }
  return(list(stop = max(0, stop), why = why, others = others, lost = lost))
}

# One element for each person-trial with a record at time zero or later.
# `trials` has the columns `key`, `id`, `period`, `start` and `arm`.
cwk_mx_loop <- function(d, trials, rules) {
  week <- match(d$isoyearweek, cstime::dates_by_isoyearweek$isoyearweek) - 1L
  rows_of <- split(seq_len(nrow(d)), d$id)
  n_conf <- length(rules$confounders)
  values <- lapply(d[, rules$confounders, with = FALSE], as.character)
  out <- vector("list", nrow(trials))
  for (i in seq_len(nrow(trials))) {
    zero <- trials$period[i] * 4L + 4L
    at <- rows_of[[as.character(trials$id[i])]]
    at <- at[order(week[at])]
    at <- at[!duplicated(week[at])]
    last <- max(week[at])
    if (last < zero) {
      next
    }
    weeks <- trials$start[i]:(zero + rules$weeks - 1L)
    record <- at[match(weeks, week[at])]
    held <- matrix(NA_character_, length(weeks), n_conf)
    for (v in seq_len(n_conf)) {
      now <- NA_character_
      for (k in seq_along(weeks)) {
        if (!is.na(record[k]) && !is.na(values[[v]][record[k]])) {
          now <- values[[v]][record[k]]
        }
        held[k, v] <- now
      }
    }
    # Follow-up up to the end of the interval of the last record.
    n_weeks <- min(rules$weeks, 4L * ((last - zero) %/% 4L + 1L))
    follow <- which(weeks >= zero)[seq_len(n_weeks)]
    row <- integer(n_weeks)
    changes <- matrix(FALSE, n_weeks, n_conf)
    for (k in seq_len(n_weeks)) {
      now <- held[follow[k], ]
      then <- held[follow[k] - 1L, ]
      differs <- is.na(now) != is.na(then) | (now != then) %in% TRUE
      opens <- (k - 1L) %% 4L == 0L
      changes[k, ] <- differs & !opens
      row[k] <- if (opens || any(differs)) k - 1L else row[k - 1L]
    }
    here <- record[follow]
    no_gap <- matrix(TRUE, n_weeks, n_conf)
    for (r in unique(row)) {
      first <- here[row == r & !is.na(here)][1L]
      if (!is.na(first)) {
        for (v in seq_len(n_conf)) {
          no_gap[row == r, v] <- !is.na(values[[v]][first])
        }
      }
    }
    interval <- (seq_len(n_weeks) - 1L) %/% 4L
    before <- at[week[at] < zero]
    stops <- cwk_mx_stops(
      d,
      record[which(weeks >= zero)],
      if (length(before) > 0L) before[length(before)] else NA_integer_,
      n_weeks,
      trials$arm[i],
      zero,
      rules
    )
    out[[i]] <- c(
      stops,
      list(
        key = trials$key[i],
        arm = trials$arm[i],
        week = seq_len(n_weeks) - 1L,
        row = row,
        there = !rules$observed | interval %in% interval[!is.na(here)],
        held = held[follow, , drop = FALSE],
        shown = ifelse(no_gap, held[follow, , drop = FALSE], NA),
        changes = changes,
        before = held[weeks == zero - 1L, , drop = FALSE]
      )
    )
  }
  return(Filter(Negate(is.null), out))
}

# The loop as a table with a line for each person-trial and week. `what` names the
# values. `end` is the exclusive end of the row of the week.
cwk_mx_table <- function(loop, what, rules) {
  n <- vapply(loop, function(x) length(x$week), integer(1))
  each <- function(name) rep(unlist(lapply(loop, `[[`, name)), n)
  long <- function(name) unlist(lapply(loop, `[[`, name))
  out <- data.frame(
    key = each("key"),
    week = long("week"),
    row = long("row"),
    end = unlist(lapply(loop, function(x) {
      return(as.integer(stats::ave(x$week, x$row, FUN = max)) + 1L)
    })),
    arm = each("arm"),
    there = long("there"),
    lost = each("lost"),
    stop = each("stop"),
    why = each("why")
  )
  values <- as.data.frame(do.call(rbind, lapply(loop, `[[`, what)))
  return(cbind(out, stats::setNames(values, rules$confounders)))
}

# The weeks that a model MUST read, from a table of the loop.
cwk_mx_model <- function(want, cause) {
  # Rule 16. The rows before the stop, and the last one cut at the stop.
  want <- want[want$row < want$stop & want$week < want$stop, ]
  want$end <- pmin(want$end, want$stop)
  last <- want$end == want$stop
  without <- c("event", "death", if (cause == "deviation") "loss")
  want <- want[!(last & want$why %in% without), ]
  want$mark <- as.integer(want$end == want$stop & want$why == cause)
  return(want)
}

# The split report that swereg MUST give, from the loop.
cwk_mx_report <- function(loop, rules) {
  x <- cwk_mx_table(loop, "held", rules)
  x <- x[x$there, ]
  changes <- do.call(
    rbind,
    lapply(loop, function(l) {
      return(l$changes[l$there, , drop = FALSE])
    })
  )
  interval <- paste(x$key, x$week %/% 4L)
  return(data.frame(
    confounder = rules$confounders,
    rows_before = length(unique(interval)) + 0,
    rows_after = sum(x$week == x$row) + 0,
    rows_split = apply(changes, 2L, function(hit) {
      return(length(unique(interval[hit])) + 0)
    }),
    splits = colSums(changes) + 0
  ))
}

# The weeks of the rows of a table that swereg gives. `end` is the end of each row.
cwk_mx_weeks <- function(p, end, confounders, arm = "on", mark = NULL) {
  width <- end - p$tstart
  at <- rep(seq_len(nrow(p)), width)
  out <- data.frame(
    key = p$enrollment_person_trial_id[at],
    week = p$tstart[at] + sequence(width) - 1L,
    row = p$tstart[at],
    end = end[at],
    arm = p[[arm]][at]
  )
  for (v in confounders) {
    out[[v]] <- as.character(p[[v]])[at]
  }
  if (!is.null(mark)) {
    out$mark <- p[[mark]][at]
  }
  return(out)
}

# Two tables of weeks, both ways: the weeks that `got` lacks, those that it has too
# many, those that it has twice, and the shared weeks with another start or end of
# the row, another arm, another censoring indicator or another value.
cwk_mx_differ <- function(got, want, confounders) {
  got_key <- paste(got$key, got$week)
  want_key <- paste(want$key, want$week)
  stopifnot(!anyDuplicated(want_key))
  at <- match(want_key, got_key)
  shared <- which(!is.na(at))
  wrong <- rep(FALSE, length(shared))
  for (v in c(
    "row",
    "end",
    "arm",
    intersect("mark", names(want)),
    confounders
  )) {
    a <- got[[v]][at[shared]]
    b <- want[[v]][shared]
    wrong <- wrong | is.na(a) != is.na(b) | (a != b) %in% TRUE
  }
  return(c(
    missing = sum(is.na(at)),
    extra = sum(!unique(got_key) %in% want_key),
    twice = sum(duplicated(got_key)),
    wrong = sum(wrong)
  ))
}

# Fixed values in the place of an imputation, so that the loop knows them.
CWK_IMPUTED <- list(age = 1, income = "imputed", sick = TRUE, status = 7L)
cwk_mx_impute <- function(trial) {
  for (v in names(CWK_IMPUTED)) {
    entry <- paste0(".tte_entry__", v)
    none <- which(is.na(trial$data[[entry]]))
    data.table::set(trial$data, i = none, j = entry, value = CWK_IMPUTED[[v]])
  }
  return(invisible(trial))
}
cwk_mx_imputed <- function(want) {
  for (v in names(CWK_IMPUTED)) {
    want[[v]][is.na(want[[v]])] <- as.character(CWK_IMPUTED[[v]])
  }
  return(want)
}


# ---------------------------------------------------------------------------
# 3. Every row of a random study
# ---------------------------------------------------------------------------

# A random study with absent weeks, also whole intervals, and with a second record
# of some weeks that disagrees with the first.
cwk_random <- function(observed_var = CWK_ROW) {
  name <- if (is.null(observed_var)) "random_unobserved" else "random"
  if (is.null(CWK_ENV[[name]])) {
    d <- cw_random_study(300L, 73L, changing = TRUE, missing = TRUE)
    data.table::set(d, j = "seen", value = TRUE)
    d <- withr::with_seed(75L, {
      n <- nrow(d)
      absent <- stats::runif(n) < 0.06
      from <- which(stats::runif(n) < 0.004)
      block <- unique(pmin(n, rep(from, each = 7L) + 0:6))
      absent[block] <- TRUE
      d <- cw_rows(d, !absent)
      .tte_rows <- sort(c(
        seq_len(nrow(d)),
        which(stats::runif(nrow(d)) < 0.05)
      ))
      d[.tte_rows]
    })
    # Long runs of missing values, so that a woman can lack a value from the
    # recruiting week into follow-up.
    run <- withr::with_seed(77L, {
      rep(which(stats::runif(nrow(d)) < 0.01), each = 12L) + 0:11
    })
    run <- unique(pmin(run, nrow(d)))
    data.table::set(d, i = run, j = "sick", value = NA)
    data.table::set(d, i = run, j = "income", value = NA)
    again <- which(duplicated(paste(d$id, d$isoyearweek)))
    data.table::set(d, i = again, j = "age", value = 0)
    data.table::set(d, i = again, j = "income", value = "other")
    data.table::set(d, i = again, j = "sick", value = !d$sick[again])
    data.table::set(d, i = again, j = "status", value = 9L)
    design <- cw_design(
      .CW_CONFOUNDERS,
      follow_up = 26L,
      now = "now",
      death_var = "dead",
      observed_var = observed_var
    )
    trial <- suppressMessages(
      TTEEnrollment$new(d, design, ratio = 1000, seed = 5L)
    )
    enrolled <- data.table::copy(trial$data)
    cwk_mx_impute(trial)
    trial$s1b_fill_followup_confounders()
    rules <- cwk_mx_rules(!is.null(observed_var))
    trials <- cwk_mx_candidates(d, rules$observed)
    trials$key <- paste0(trials$id, ".", trials$period)
    CWK_ENV[[name]] <- list(
      d = d,
      trial = trial,
      enrolled = enrolled,
      rules = rules,
      loop = cwk_mx_loop(d, trials, rules)
    )
  }
  return(CWK_ENV[[name]])
}

# The weeks in which the panel of a random study differs from the loop, and what the
# loop holds. With `observed_var`, the rows from the first absent week on are left
# out: they never reach the analysis.
cwk_wrong_weeks <- function(x) {
  conf <- x$rules$confounders
  want <- cwk_mx_table(x$loop, "held", x$rules)
  none <- is.na(as.matrix(want[conf]))
  shown <- cwk_mx_table(x$loop, "shown", x$rules)
  want <- cwk_mx_imputed(want)
  reads <- want$there & (!x$rules$observed | want$row < want$lost)
  keys <- vapply(x$loop, `[[`, "", "key")
  got <- cwk_mx_weeks(x$trial$data, x$trial$data$tstop, conf)
  if (x$rules$observed) {
    first_lost <- vapply(x$loop, `[[`, 1, "lost")[match(got$key, keys)]
    got <- got[is.na(first_lost) | got$row < first_lost, ]
  }
  period <- as.integer(sub("^.*\\.", "", want$key))
  week <- period * 4L + 4L + want$week
  records <- paste(
    x$d$id,
    match(x$d$isoyearweek, cstime::dates_by_isoyearweek$isoyearweek) - 1L
  )
  absent <- !paste(sub("\\..*$", "", want$key), week) %in% records
  return(c(
    wrong = sum(cwk_mx_differ(got, want[reads, ], conf)),
    weeks = sum(reads),
    imputed = sum(none[reads, ]),
    absent = sum(absent & reads),
    absent_first = sum(absent & reads & want$week %% 4L == 0L),
    inside = sum(reads & want$week == want$row & want$week %% 4L != 0L),
    missing = sum(is.na(shown$income) & reads)
  ))
}

test_that("each confounder is constant over the weeks of each row", {
  n <- cwk_wrong_weeks(cwk_random())
  expect_identical(n[["wrong"]], 0L)
  # No row starts in an absent week here: the first one stops follow-up.
  expect_identical(n[["absent_first"]], 0L)
  expect_true(all(n[-c(1L, 5L)] > c(5000, 50, 300, 200, 50)))
})

test_that("each confounder is constant over the weeks of each row, no observed_var", {
  n <- cwk_wrong_weeks(cwk_random(NULL))
  expect_identical(n[["wrong"]], 0L)
  expect_true(all(n[-1L] > c(10000, 50, 500, 100, 300, 50)))
})

test_that("a row starts inside an interval only where a confounder changes", {
  p <- cwk_random()$trial$data
  data.table::setorderv(p, c("enrollment_person_trial_id", "tstart"))
  inside <- which(p$tstart %% 4L != 0L)
  same <- rep(TRUE, length(inside))
  for (v in .CW_CONFOUNDERS) {
    same <- same & p[[v]][inside] == p[[v]][inside - 1L]
  }
  # A first observed value can equal the imputed one.
  raw <- cwk_random()$enrolled
  data.table::setorderv(raw, c("enrollment_person_trial_id", "tstart"))
  first_seen <- is.na(raw$.tte_entry__income[inside]) |
    is.na(raw$.tte_entry__sick[inside])
  expect_identical(sum(same & !first_seen), 0L)
  expect_gt(length(inside), 300L)
})

test_that("the rows of a person-trial cover its follow-up once", {
  p <- cwk_random()$trial$data
  data.table::setorderv(p, c("enrollment_person_trial_id", "tstart"))
  first <- !duplicated(p$enrollment_person_trial_id)
  expect_true(all(p$tstart[first] == 0L))
  expect_identical(p$tstart[!first], p$tstop[which(!first) - 1L])
  expect_true(all(p$tstop > p$tstart))
})


# ---------------------------------------------------------------------------
# 3b. The matrix: every way to enroll, against the loop
# ---------------------------------------------------------------------------
#
# `observed_var` has two forms. With "rows", a week without a record is not
# observed. With "column", a week can also have a record that says so.
#
# What the comparison leaves out, by a rule that the loop applies. The test compares
# the number of weeks that leave with the number in the output of swereg.
#   A. The panel, with `observed_var`: each row that starts at or after the first
#      week that is not observed. No analysis reads it.
#   B. The two models: each person-trial with a missing value in a row before its
#      stop. s4 stops on it. The test checks that s4 stops exactly in the cells that
#      hold such a person-trial, and then takes them out.
#
# The design has a tolerance of 2 weeks for the intervention arm and of 0 for the
# comparator arm, and an administrative end in week 53 of the 60 weeks.

CWK_MX_MODES <- c("draw", "ids and week", "ids only")
CWK_MX_TOLERANCE <- c(2L, 0L)
CWK_MX_ADMIN <- 6240L + 52L

# A random study of `n` women. `rough` gives missing values, absent weeks, absent
# intervals and repeated weeks that disagree.
cwk_mx_study <- function(n, seed, rough, column = FALSE) {
  d <- cw_random_study(n, seed, changing = TRUE)
  data.table::set(d, j = "seen", value = TRUE)
  if (!rough) {
    return(d)
  }
  return(withr::with_seed(seed + 1L, {
    size <- nrow(d)
    runs <- function(share, width) {
      first <- which(stats::runif(size) < share)
      return(unique(pmin(rep(first, each = width) + seq_len(width) - 1L, size)))
    }
    for (v in .CW_CONFOUNDERS) {
      gone <- c(which(stats::runif(size) < 0.08), runs(0.01, 10L))
      data.table::set(d, i = unique(gone), j = v, value = NA)
    }
    absent <- stats::runif(size) < 0.05
    absent[c(runs(0.006, 7L), runs(0.003, 14L))] <- TRUE
    if (column) {
      # Half of the weeks that are not observed keep their record.
      stays <- absent & stats::runif(size) < 0.5
      data.table::set(d, i = which(stays), j = "seen", value = FALSE)
      absent <- absent & !stays
    }
    d <- cw_rows(d, !absent)
    size <- nrow(d)
    .tte_rows <- sort(c(seq_len(size), which(stats::runif(size) < 0.06)))
    d <- d[.tte_rows]
    again <- which(duplicated(paste(d$id, d$isoyearweek)))
    data.table::set(d, i = again, j = "age", value = 0)
    data.table::set(d, i = again, j = "income", value = "other")
    data.table::set(
      d,
      i = again,
      j = "sick",
      value = !(d$sick[again] %in% TRUE)
    )
    data.table::set(d, i = again, j = "status", value = 9L)
    d
  }))
}

# The enrollment of one cell, and the person-trials that it MUST hold.
cwk_mx_enroll <- function(d, mode, observed_var, seed) {
  design <- cw_design(
    .CW_CONFOUNDERS,
    follow_up = 26L,
    now = "now",
    death_var = "dead",
    observed_var = observed_var,
    intervention_tolerance_weeks = CWK_MX_TOLERANCE[1L],
    comparator_tolerance_weeks = CWK_MX_TOLERANCE[2L],
    admin_censor_isoyearweek = cstime::dates_by_isoyearweek$isoyearweek[
      CWK_MX_ADMIN + 1L
    ]
  )
  if (mode == "draw") {
    trials <- cwk_mx_candidates(d, !is.null(observed_var))
    trial <- suppressMessages(
      TTEEnrollment$new(d, design, ratio = 1000, seed = seed)
    )
  } else {
    trials <- if (mode == "ids and week") {
      # Any woman with an eligible week, also one who is absent at time zero.
      cwk_mx_candidates(d, FALSE)
    } else {
      # Each woman in 11 periods, whether or not she has a record there.
      people <- unique(d$id)
      data.frame(
        id = rep(people, each = 11L),
        period = rep(1560L + 0:10, times = length(people))
      )
    }
    trials <- withr::with_seed(seed, {
      trials$arm <- stats::runif(nrow(trials)) < 0.5
      trials[stats::runif(nrow(trials)) < 0.35, ]
    })
    if (mode == "ids only") {
      trials$start <- trials$period * 4L
    }
    ids <- data.table::data.table(
      id = trials$id,
      enrollment_period_id = trials$period,
      intervention = trials$arm
    )
    if (mode == "ids and week") {
      data.table::set(ids, j = "recruit_week_index", value = trials$start)
    }
    trial <- suppressMessages(TTEEnrollment$new(d, design, enrolled_ids = ids))
  }
  trials$key <- paste0(trials$id, ".", trials$period)
  return(list(trial = trial, trials = trials))
}

# The rows that s6 gives to its loss and deviation models. `lacks` are the
# person-trials that leave by rule B. `stops` tells whether s4 stops with them.
cwk_mx_read <- function(prepared, lacks) {
  read <- list()
  testthat::local_mocked_bindings(
    .tte_ipcw_fit_cause = function(fit_data, cause_col, cause, ...) {
      read[[cause]] <<- rbind(read[[cause]], data.frame(fit_data))
      one <- rep(1, nrow(fit_data))
      return(list(
        q_denominator = one,
        q_numerator = one,
        record = list(fitted = FALSE, reason = "the test")
      ))
    },
    .tte_ipcw_fit_time_zero = function(...) {
      return(list(factor = NULL, record = list(fitted = FALSE, reason = "x")))
    },
    .package = "swereg"
  )
  run <- function(y) {
    data.table::set(y$data, j = "ipw", value = 1)
    y$.__enclos_env__$private$s6_ipcw_pp(estimate_ipcw_pp_with_gam = FALSE)
    return(FALSE)
  }
  whole <- prepared$clone()
  whole$data <- data.table::copy(prepared$data)
  stops <- tryCatch(run(whole), error = function(e) {
    return(grepl("A time-updated confounder is missing", conditionMessage(e)))
  })
  read <- list()
  leaves <- prepared$data$enrollment_person_trial_id %in% lacks
  weeks <- sum(prepared$data$person_weeks[leaves])
  prepared$data <- cw_rows(prepared$data, !leaves)
  # Each person-trial that is left has every value, so s4 MUST NOT stop. When it does,
  # the models read nothing, and the comparison counts each week as missing.
  ran <- tryCatch(!run(prepared), error = function(e) FALSE)
  if (!ran) {
    read <- list()
  }
  return(list(
    loss = read$loss,
    deviation = read$deviation,
    stops = stops,
    weeks = weeks
  ))
}

# One cell of the matrix, before and after the fill.
cwk_mx_cell <- function(n, seed, rough, mode, observed) {
  d <- cwk_mx_study(n, seed, rough, observed == "column")
  x <- cwk_mx_enroll(
    d,
    mode,
    switch(observed, rows = CWK_ROW, column = list(column = "seen")),
    seed + 2L
  )
  snapshot <- mode != "ids only"
  rules <- cwk_mx_rules(
    observed != "none",
    tolerance = CWK_MX_TOLERANCE,
    admin = CWK_MX_ADMIN
  )
  conf <- rules$confounders
  loop <- cwk_mx_loop(d, x$trials, rules)
  keys <- vapply(loop, `[[`, "", "key")

  # The two states of the enrollment.
  unfilled <- x$trial$clone()
  unfilled$data <- data.table::copy(x$trial$data)
  filled <- x$trial
  if (snapshot) {
    cwk_mx_impute(filled)
  }
  filled$s1b_fill_followup_confounders()
  gaps_kept <- cwk_mx_table(loop, if (snapshot) "shown" else "held", rules)
  carried <- cwk_mx_table(loop, "held", rules)
  if (snapshot) {
    carried <- cwk_mx_imputed(carried)
  }

  # The last week before time zero, for each person-trial that is under follow-up at
  # time zero apart from a deviation.
  zero <- lapply(loop, function(l) {
    l$week <- l$row <- 0L
    l$there <- TRUE
    return(l)
  })
  zero <- cwk_mx_table(
    zero[vapply(loop, `[[`, 1, "others") > 0],
    "before",
    rules
  )
  zero$mark <- as.integer(zero$stop == 0)

  lost <- vapply(loop, `[[`, 1, "lost")
  out <- list(trials = length(keys))
  add <- function(name, counts) {
    out[paste0(name, "_", names(counts))] <<- as.list(counts)
  }
  for (state in c("before", "after")) {
    trial <- if (state == "before") unfilled else filled
    want <- if (state == "before") gaps_kept else carried

    # The panel, and rule A.
    got <- cwk_mx_weeks(trial$data, trial$data$tstop, conf)
    first_lost <- if (rules$observed) lost[match(got$key, keys)] else Inf
    analysed <- is.na(first_lost) | got$row < first_lost
    in_panel <- want[want$there, ]
    reads <- !rules$observed | in_panel$row < in_panel$lost
    add(
      paste0(state, "_panel"),
      cwk_mx_differ(got[analysed, ], in_panel[reads, ], conf)
    )
    out[[paste0(state, "_panel_weeks")]] <- sum(reads)
    out$rule_a_weeks <- sum(!reads)
    out[[paste0(state, "_rule_a_wrong")]] <- abs(sum(!analysed) - sum(!reads))

    # The record that the time-zero model reads.
    prepared <- trial$clone()
    prepared$data <- data.table::copy(trial$data)
    suppressWarnings(
      prepared$.__enclos_env__$private$s5_prepare_outcome("outcome")
    )
    record <- data.table::copy(prepared$time_zero_deviation)
    data.table::set(record, j = "tstart", value = 0L)
    want_zero <- if (state == "after" && snapshot) {
      cwk_mx_imputed(zero)
    } else {
      zero
    }
    add(
      paste0(state, "_zero"),
      cwk_mx_differ(
        cwk_mx_weeks(
          record,
          rep(1L, nrow(record)),
          conf,
          mark = "deviation_time_zero"
        ),
        want_zero,
        conf
      )
    )
    out$zero_records <- nrow(zero)

    # The rows of the two models, and rule B.
    kept <- want[want$week < want$stop, ]
    lacks <- unique(kept$key[!stats::complete.cases(kept[conf])])
    read <- cwk_mx_read(prepared, lacks)
    out[[paste0(state, "_rule_b_trials")]] <- length(lacks)
    out[[paste0(state, "_rule_b_weeks")]] <- sum(kept$key %in% lacks)
    out[[paste0(state, "_rule_b_wrong")]] <-
      abs(read$weeks - sum(kept$key %in% lacks)) +
      (read$stops != (length(lacks) > 0L))
    for (cause in c("loss", "deviation")) {
      p <- read[[cause]]
      must <- cwk_mx_model(want[!want$key %in% lacks, ], cause)
      got <- if (is.null(p)) {
        must[0L, ]
      } else {
        cwk_mx_weeks(
          p,
          p$tstart + p$person_weeks,
          conf,
          mark = paste0("censor_", cause)
        )
      }
      add(paste0(state, "_", cause), cwk_mx_differ(got, must, conf))
      out[[paste0(state, "_", cause, "_weeks")]] <- nrow(must)
    }
  }

  # The split report.
  report <- as.data.frame(x$trial$split_report)
  out$report_wrong <- sum(report != cwk_mx_report(loop, rules))
  # How each follow-up ends, by the loop.
  why <- vapply(loop, `[[`, "", "why")
  for (nm in c("event", "death", "end", "loss", "deviation")) {
    out[[paste0("ends_", nm)]] <- sum(why == nm)
  }

  # How often the study has each fault in the three weeks around time zero.
  week <- match(d$isoyearweek, cstime::dates_by_isoyearweek$isoyearweek) - 1L
  again <- duplicated(paste(d$id, week))
  look <- function(w) {
    at <- match(paste(x$trials$id, w), paste(d$id, week))
    return(c(
      absent = sum(is.na(at)),
      missing = sum(is.na(d$sick[at]) & !is.na(at)),
      repeated = sum(paste(x$trials$id, w) %in% paste(d$id, week)[again])
    ))
  }
  at_zero <- x$trials$period * 4L + 4L
  out$faults <- min(
    look(x$trials$start)[if (snapshot) 2:3 else 1:3],
    look(at_zero - 1L),
    look(at_zero)[if (mode == "draw" && rules$observed) 2:3 else 1:3]
  )
  return(as.data.frame(out))
}

cwk_mx <- function(n, seed) {
  cells <- expand.grid(
    observed = c("rows", "column", "none"),
    mode = CWK_MX_MODES,
    rough = c(FALSE, TRUE),
    stringsAsFactors = FALSE
  )
  rows <- lapply(seq_len(nrow(cells)), function(i) {
    x <- cells[i, ]
    return(cwk_mx_cell(n, seed, x$rough, x$mode, x$observed))
  })
  return(cbind(cells, do.call(rbind, rows)))
}

# The matrix of the test, computed once.
cwk_the_matrix <- function() {
  if (is.null(CWK_ENV$matrix)) {
    CWK_ENV$matrix <- cwk_mx(300L, 401L)
  }
  return(CWK_ENV$matrix)
}
# The cells with a count above 0 in the columns `columns`, as text.
cwk_mx_bad <- function(columns) {
  r <- cwk_the_matrix()
  stopifnot(columns %in% names(r), nrow(r) == 18L)
  bad <- lapply(columns, function(nm) {
    k <- which(r[[nm]] != 0 | is.na(r[[nm]]))
    return(sprintf(
      "%s, observed %s, rough %s: %s = %s",
      r$mode[k],
      r$observed[k],
      r$rough[k],
      nm,
      r[[nm]][k]
    ))
  })
  return(as.character(unlist(bad)))
}
cwk_mx_columns <- function(state, table) {
  return(paste(
    state,
    table,
    c("missing", "extra", "twice", "wrong"),
    sep = "_"
  ))
}

test_that("matrix: the panel holds the weeks of the loop before the fill", {
  expect_identical(cwk_mx_bad(cwk_mx_columns("before", "panel")), character(0))
})

test_that("matrix: the panel holds the weeks of the loop after the fill", {
  expect_identical(cwk_mx_bad(cwk_mx_columns("after", "panel")), character(0))
})

test_that("matrix: the time-zero record is that of the loop before the fill", {
  expect_identical(cwk_mx_bad(cwk_mx_columns("before", "zero")), character(0))
})

test_that("matrix: the time-zero record is that of the loop after the fill", {
  expect_identical(cwk_mx_bad(cwk_mx_columns("after", "zero")), character(0))
})

test_that("matrix: the loss model lacks no week after the fill", {
  expect_identical(cwk_mx_bad("after_loss_missing"), character(0))
})

test_that("matrix: the loss model has no week too many or twice after the fill", {
  expect_identical(cwk_mx_bad("after_loss_extra"), character(0))
  expect_identical(cwk_mx_bad("after_loss_twice"), character(0))
})

test_that("matrix: the loss model has the rows, arm, indicator and values after the fill", {
  expect_identical(cwk_mx_bad("after_loss_wrong"), character(0))
})

test_that("matrix: the deviation model lacks no week after the fill", {
  expect_identical(cwk_mx_bad("after_deviation_missing"), character(0))
})

test_that("matrix: the deviation model has no week too many or twice after the fill", {
  expect_identical(cwk_mx_bad("after_deviation_extra"), character(0))
  expect_identical(cwk_mx_bad("after_deviation_twice"), character(0))
})

test_that("matrix: the deviation model has the rows, arm, indicator and values after the fill", {
  expect_identical(cwk_mx_bad("after_deviation_wrong"), character(0))
})

test_that("matrix: both models read the weeks of the loop before the fill", {
  expect_identical(cwk_mx_bad(cwk_mx_columns("before", "loss")), character(0))
  expect_identical(
    cwk_mx_bad(cwk_mx_columns("before", "deviation")),
    character(0)
  )
})

test_that("matrix: the weeks left out are those of the written rules", {
  r <- cwk_the_matrix()
  expect_identical(
    cwk_mx_bad(c("before_rule_a_wrong", "after_rule_a_wrong")),
    character(0)
  )
  expect_identical(
    cwk_mx_bad(c("before_rule_b_wrong", "after_rule_b_wrong")),
    character(0)
  )
  # Rule A needs `observed_var`. Rule B needs a missing value: before the fill in
  # each rough cell, and after it without the recruiting week only.
  expect_identical(r$rule_a_weeks > 0L, r$observed != "none")
  expect_identical(r$before_rule_b_trials > 0L, r$rough)
  expect_identical(
    r$after_rule_b_trials > 0L,
    r$rough & r$mode == "ids only"
  )
})

test_that("matrix: the split report counts the rows and changes of the loop", {
  expect_identical(cwk_mx_bad("report_wrong"), character(0))
})

test_that("matrix: every cell has enough of each case", {
  r <- cwk_the_matrix()
  expect_gt(min(r$before_panel_weeks), 5000L)
  expect_gt(min(r$after_loss_weeks, r$after_deviation_weeks), 2000L)
  expect_gt(min(r$before_loss_weeks, r$before_deviation_weeks), 300L)
  for (nm in c("event", "death", "end", "loss", "deviation")) {
    expect_gt(min(r[[paste0("ends_", nm)]]), 4L, label = nm)
  }
  # Each rough study has absent, missing and repeated weeks in the recruiting week,
  # in the last week before time zero and at time zero.
  expect_gt(min(r$faults[r$rough]), 10L)
})


# ---------------------------------------------------------------------------
# 4. Confounders that never change
# ---------------------------------------------------------------------------

cwk_constant <- function() {
  if (is.null(CWK_ENV$constant)) {
    CWK_ENV$constant <- cw_analyse(cw_random_study(250L, 71L))
  }
  return(CWK_ENV$constant)
}

# The largest difference of two numeric vectors, relative to `want` above 1. It is
# `Inf` where only one of the two is missing, not a number or infinite, and where
# they are infinite with another sign.
cwk_gap_of <- function(got, want) {
  special <- function(x) {
    return(ifelse(
      is.nan(x),
      "NaN",
      ifelse(
        is.na(x),
        "NA",
        ifelse(is.infinite(x), ifelse(x > 0, "Inf", "-Inf"), "")
      )
    ))
  }
  if (!identical(special(got), special(want))) {
    return(Inf)
  }
  plain <- special(want) == ""
  return(max(
    0,
    abs(got[plain] - want[plain]) / pmax(1, abs(want[plain]))
  ))
}

# Every column of `got`, in the order of `want`, to 1e-12.
cwk_expect_same <- function(got, want) {
  testthat::expect_identical(names(got), names(want))
  testthat::expect_identical(nrow(got), nrow(want))
  for (nm in names(want)) {
    if (is.numeric(want[[nm]])) {
      testthat::expect_lte(cwk_gap_of(got[[nm]], want[[nm]]), 1e-12, label = nm)
    } else {
      testthat::expect_identical(got[[nm]], want[[nm]], info = nm)
    }
  }
}

# The number of failures that `cwk_expect_same()` gives for one pair of values.
cwk_failures <- function(got, want) {
  n <- 0L
  withCallingHandlers(
    cwk_expect_same(data.frame(x = c(1, got)), data.frame(x = c(1, want))),
    expectation = function(e) {
      n <<- n + inherits(e, "expectation_failure")
      invokeRestart("continue_test")
    }
  )
  return(n)
}

test_that("the comparison with the fixture fails for Inf against a number", {
  expect_identical(cwk_failures(Inf, 2), 1L)
  expect_identical(cwk_failures(2, Inf), 1L)
})

test_that("the comparison with the fixture fails for -Inf against Inf", {
  expect_identical(cwk_failures(-Inf, Inf), 1L)
})

test_that("the comparison with the fixture fails for NaN against NA", {
  expect_identical(cwk_failures(NaN, NA_real_), 1L)
  expect_identical(cwk_failures(NA_real_, NaN), 1L)
})

test_that("the comparison with the fixture passes for equal special values", {
  x <- data.frame(x = c(1, NA, NaN, Inf, -Inf))
  expect_identical(cwk_gap_of(x$x, x$x), 0)
  expect_identical(cwk_failures(NA_real_, NA_real_), 0L)
  expect_identical(cwk_failures(Inf, Inf), 0L)
})

test_that("without a change the enrolled panel is that of swereg before the split", {
  cwk_expect_same(cwk_constant()$panel, cwk_fixture()$constant$panel)
})

test_that("without a change the treatment weights are those before the split", {
  cwk_expect_same(cwk_constant()$filled, cwk_fixture()$constant$filled)
})

test_that("without a change the weights are those before the split, per-protocol", {
  got <- cwk_constant()$pp$data
  cwk_expect_same(got, cwk_fixture()$constant$pp$data)
})

test_that("without a change the rates are those before the split, per-protocol", {
  got <- cwk_constant()$pp
  want <- cwk_fixture()$constant$pp
  cwk_expect_same(got$rates, want$rates)
})

test_that("without a change the risks are those before the split, per-protocol", {
  got <- cwk_constant()$pp
  want <- cwk_fixture()$constant$pp
  cwk_expect_same(got$rd, want$rd)
  cwk_expect_same(got$curve, want$curve)
})

test_that("without a change the weights are those before the split, intention-to-treat", {
  got <- cwk_constant()$itt$data
  cwk_expect_same(got, cwk_fixture()$constant$itt$data)
})

test_that("without a change the rates are those before the split, intention-to-treat", {
  got <- cwk_constant()$itt
  want <- cwk_fixture()$constant$itt
  cwk_expect_same(got$rates, want$rates)
})

test_that("without a change the risks are those before the split, intention-to-treat", {
  got <- cwk_constant()$itt
  want <- cwk_fixture()$constant$itt
  cwk_expect_same(got$rd, want$rd)
  cwk_expect_same(got$curve, want$curve)
})

test_that("missing weeks of a constant confounder start no row", {
  got <- cw_analyse(cw_random_study(250L, 71L, missing = TRUE))
  want <- cwk_fixture()$constant_missing
  # Person-trials with rows of their own are sorted into the panel.
  cwk_expect_same(got$panel, want$panel)
  # The fill differs in one thing: a value observed between the recruiting week
  # and time zero now comes before the imputed one.
  counts <- c("rows_n", "rows_filled_n", "trials_n", "trials_filled_n")
  for (nm in c("confounder", counts, "trials_entry_imputed_n")) {
    expect_identical(got$fill[[nm]], want$fill[[nm]], info = nm)
  }
  expect_true(all(
    got$fill$rows_from_imputed_entry_n <= want$fill$rows_from_imputed_entry_n
  ))
})


# ---------------------------------------------------------------------------
# 5. The split changes no count
# ---------------------------------------------------------------------------

cwk_changing <- function() {
  if (is.null(CWK_ENV$changing)) {
    d <- cw_random_study(3000L, 72L, changing = TRUE, missing = TRUE)
    CWK_ENV$changing <- cw_analyse(d)
  }
  return(CWK_ENV$changing)
}

test_that("events, deaths, losses, deviations and weeks do not change, per-protocol", {
  got <- cwk_changing()
  want <- cwk_fixture()$changing
  expect_gt(want$n_trials, 5000L)
  expect_gt(nrow(got$panel), want$n_panel)
  # One row for each person-trial, with its person, arm, stops and weeks.
  expect_equal(cw_per_trial(got$pp$data), want$pp, tolerance = 0)
  expect_gt(
    min(colSums(want$pp[, c("event", "death", "loss", "deviation")])),
    100
  )
})

test_that("events, deaths, losses and weeks do not change, intention-to-treat", {
  expect_equal(
    cw_per_trial(cwk_changing()$itt$data),
    cwk_fixture()$changing$itt,
    tolerance = 0
  )
})

test_that("the untruncated intention-to-treat risks do not change", {
  # These weights hold no value of follow-up, so a split cannot move the risks.
  x <- TTEEnrollment$new(
    cwk_changing()$itt$data,
    cw_design("sick", 26L, death_var = "dead"),
    data_level = "trial"
  )
  split <- x$risk_difference("ipw", n_boot = 1L, seed = 1L)
  whole <- data.table::copy(x$data)
  first <- which(whole$tstart == whole$trial_week)
  # The last row of each interval, found here and not by swereg.
  interval <- paste(whole$enrollment_person_trial_id, whole$trial_week)
  line <- order(interval, whole$tstop)
  ends <- line[!duplicated(interval[line], fromLast = TRUE)]
  last <- ends[match(interval, interval[ends])]
  for (nm in c("tstop", "event", "event_death")) {
    data.table::set(whole, i = first, j = nm, value = whole[[nm]][last[first]])
  }
  expect_gt(nrow(whole), length(first) + 1000L)
  x$data <- cw_rows(whole, whole$tstart == whole$trial_week)
  joined <- x$risk_difference("ipw", n_boot = 1L, seed = 1L)
  at <- match(joined$tstop, split$tstop)
  for (nm in c(
    "risk_comparator",
    "risk_intervention",
    "risk_death_comparator"
  )) {
    expect_equal(split[[nm]][at], joined[[nm]], tolerance = 1e-12)
  }
})

test_that("the enrolled person-weeks and person-trials do not change", {
  p <- cwk_changing()$panel
  want <- cwk_fixture()$changing
  expect_identical(sum(p$person_weeks), want$weeks_panel)
  expect_identical(
    data.table::uniqueN(p$enrollment_person_trial_id),
    want$n_trials
  )
})


# ---------------------------------------------------------------------------
# 6. The censoring models
# ---------------------------------------------------------------------------

test_that("the probability over a row is the product of its weekly probabilities", {
  # A model with one binary predictor and no time term. All rows of one level
  # have the same linear predictor, whatever their width.
  d <- withr::with_seed(4L, {
    n <- 4000L
    sick <- stats::runif(n) < 0.4
    weeks <- sample.int(4L, n, TRUE)
    p <- 1 - (1 - ifelse(sick, 0.2, 0.05))^weeks
    data.table::data.table(
      enrollment_person_trial_id = seq_len(n),
      sick = sick,
      person_weeks = weeks,
      censor_deviation = as.integer(stats::runif(n) < p)
    )
  })
  for (gam in c(FALSE, TRUE)) {
    # bam() says that a formula without a smooth term ignores `discrete`.
    fit <- suppressWarnings(swereg:::.tte_ipcw_fit_one(
      d,
      "censor_deviation",
      "sick",
      "denominator",
      "deviation",
      "the test",
      gam,
      "enrollment_person_trial_id"
    ))
    for (level in c(TRUE, FALSE)) {
      weekly <- unique(fit$q[d$sick == level & d$person_weeks == 1L])[1L]
      for (k in 2:4) {
        product <- prod(rep(weekly, k))
        over_row <- fit$q[d$sick == level & d$person_weeks == k]
        expect_lt(max(abs(over_row - product)), 1e-8)
      }
    }
  }
})

test_that("each censoring fit keeps the weeks written by hand", {
  women <- data.table::rbindlist(list(
    cwk_woman("deviates", sick = 5:11, off = 7:11),
    cwk_woman("same week", sick = 7:11, off = 7:11),
    cwk_woman("lost", sick = 5:11, absent = 7:11),
    cwk_woman("outcome", sick = 5:11, outcome = 6L),
    cwk_woman("dies", sick = 5:11, dead = 6L, absent = 7:11),
    cwk_woman("zero", sick = 5:11, off = 0:11),
    cwk_woman("stays", sick = 5:11)
  ))
  trial <- cwk_enroll(women, confounders = "sick")
  kept <- list()
  testthat::local_mocked_bindings(
    .tte_ipcw_fit_cause = function(fit_data, cause_col, cause, label, ...) {
      if (label == "the intervention arm") {
        kept[[cause]] <<- data.table::copy(fit_data)
      }
      n <- nrow(fit_data)
      return(list(
        q_denominator = rep(1, n),
        q_numerator = rep(1, n),
        record = list(fitted = FALSE, reason = "the test")
      ))
    },
    .package = "swereg"
  )
  suppressWarnings({
    trial$s2_ipw()
    trial$s4_prepare_for_analysis("outcome", estimate_ipcw_pp_with_gam = FALSE)
  })
  rows <- function(cause) {
    x <- kept[[cause]]
    id <- sub("\\..*$", "", x$enrollment_person_trial_id)
    text <- paste0(
      x$tstart,
      "-",
      x$tstart + x$person_weeks,
      ifelse(x$sick, " sick", ""),
      ifelse(x[[paste0("censor_", cause)]] == 1L, " *", "")
    )
    keep <- !startsWith(id, "filler")
    return(vapply(
      split(text[keep], id[keep]),
      paste,
      character(1),
      collapse = ", "
    ))
  }
  # `*` marks the censored row. The rows of the outcome and of the death are in
  # neither model, and the lost row is not in the model of the deviation.
  expect_identical(
    rows("loss"),
    c(
      deviates = "0-4, 4-5, 5-7 sick",
      dies = "0-4, 4-5",
      lost = "0-4, 4-5, 5-7 sick *",
      outcome = "0-4, 4-5",
      "same week" = "0-4, 4-7",
      stays = "0-4, 4-5, 5-8 sick, 8-12 sick"
    )
  )
  expect_identical(
    rows("deviation"),
    c(
      deviates = "0-4, 4-5, 5-7 sick *",
      dies = "0-4, 4-5",
      lost = "0-4, 4-5",
      outcome = "0-4, 4-5",
      "same week" = "0-4, 4-7 *",
      stays = "0-4, 4-5, 5-8 sick, 8-12 sick"
    )
  )
})

# The changing study again, with the probabilities that each censoring model gives
# to each row, and the factor of time zero of each person-trial.
cwk_fitted <- function() {
  if (is.null(CWK_ENV$fitted)) {
    rows <- list()
    zero <- list()
    fit_cause <- swereg:::.tte_ipcw_fit_cause
    fit_zero <- swereg:::.tte_ipcw_fit_time_zero
    testthat::local_mocked_bindings(
      .tte_ipcw_fit_cause = function(fit_data, cause_col, cause, ...) {
        out <- fit_cause(fit_data, cause_col, cause, ...)
        rows[[length(rows) + 1L]] <<- data.frame(
          cause = cause,
          key = paste(fit_data$enrollment_person_trial_id, fit_data$tstart),
          ratio = out$q_numerator / out$q_denominator
        )
        return(out)
      },
      .tte_ipcw_fit_time_zero = function(...) {
        out <- fit_zero(...)
        zero[[length(zero) + 1L]] <<- out$factor
        return(out)
      },
      .package = "swereg"
    )
    d <- cw_random_study(3000L, 72L, changing = TRUE, missing = TRUE)
    x <- cw_analyse(d)$pp$data
    data.table::setorderv(x, c("enrollment_person_trial_id", "tstart"))
    CWK_ENV$fitted <- list(
      x = x,
      rows = do.call(rbind, rows),
      zero = data.table::rbindlist(zero)
    )
  }
  return(CWK_ENV$fitted)
}

# The weight of each row of one cause: a plain loop over the rows of each
# person-trial. The weight starts at 1, and each row passes on its own weight
# times its own ratio. Only a last row can lack a ratio: one that ends in the outcome
# or a death, and for the deviation one that ends in a loss. The fixture of HEAD says
# which person-trials end so. The ratio of such a row is 1, and no other row MAY lack
# one.
cwk_product <- function(cause) {
  f <- cwk_fitted()
  id <- f$x$enrollment_person_trial_id
  mine <- f$rows[f$rows$cause == cause, ]
  ratio <- mine$ratio[match(paste(id, f$x$tstart), mine$key)]
  ends <- cwk_fixture()$changing$pp
  without <- ends$event + ends$death + (cause == "deviation") * ends$loss > 0
  last <- !duplicated(id, fromLast = TRUE)
  testthat::expect_true(setequal(id, ends$trial))
  testthat::expect_identical(is.na(ratio), last & id %in% ends$trial[without])
  ratio[is.na(ratio)] <- 1
  out <- numeric(length(id))
  weight <- 1
  for (i in seq_along(id)) {
    if (i == 1L || id[i] != id[i - 1L]) {
      weight <- 1
    }
    out[i] <- weight
    weight <- weight * ratio[i]
  }
  return(out)
}
cwk_zero_factor <- function() {
  f <- cwk_fitted()
  at <- match(
    f$x$enrollment_person_trial_id,
    f$zero$enrollment_person_trial_id
  )
  return(f$zero$ipcw_pp_time_zero[at])
}
cwk_relative <- function(got, want) {
  stopifnot(length(got) == length(want), !anyNA(got), !anyNA(want))
  return(max(abs(got - want) / want))
}

test_that("the loss weight of every row is the product over the rows before it", {
  x <- cwk_fitted()$x
  expect_lt(cwk_relative(x$ipcw_pp_loss, cwk_product("loss")), 1e-12)
  # The study has many person-trials with rows after a split.
  after <- stats::ave(
    as.numeric(x$tstart %% 4L != 0L),
    x$enrollment_person_trial_id,
    FUN = cumsum
  )
  expect_gt(sum(after > 0), 5000L)
  expect_gt(sum(after > 1), 500L)
})

test_that("the deviation weight of every row is the product over the rows before it", {
  x <- cwk_fitted()$x
  expect_lt(cwk_relative(x$ipcw_pp_deviation, cwk_product("deviation")), 1e-12)
})

test_that("the censoring weight of every row is the product with the time-zero factor", {
  x <- cwk_fitted()$x
  zero <- cwk_zero_factor()
  expect_gt(stats::sd(zero), 0.001)
  want <- zero * cwk_product("loss") * cwk_product("deviation")
  expect_lt(cwk_relative(x$ipcw_pp, want), 1e-12)
  expect_lt(cwk_relative(x$analysis_weight_pp, x$ipw * want), 1e-12)
})


# ---------------------------------------------------------------------------
# 7. Two visits
# ---------------------------------------------------------------------------

# 1,000 women in each arm, and no effect of treatment. The result of the second
# visit is in the record of week 3, the week before the decision of week 4. A
# comparator then starts treatment with probability 0.8 after a high result and
# 0.2 after a low one. The outcome falls in the second interval, with a risk of
# 0.5 (high) or 0.1 (low). Half of the results are high, so the risk is 0.30.
cwk_two_visits <- function(recorded = 3L) {
  n <- 1000L
  one_arm <- function(arm) {
    high <- rep(c(FALSE, TRUE), each = n / 2)
    place <- rep(seq_len(n / 2), times = 2)
    starts <- !arm & place <= n / 2 * ifelse(high, 0.8, 0.2)
    group <- paste(high, starts)
    size <- as.vector(table(group)[group])
    rank <- stats::ave(place, group, FUN = seq_along)
    event <- rank <= round(size * ifelse(high, 0.5, 0.1))
    week <- -4:7
    i <- rep(seq_len(n), each = length(week))
    w <- rep(week, times = n)
    return(data.table::data.table(
      id = paste(arm, i),
      isoyearweek = rep(cw_weeks(length(week)), times = n),
      eligible = w < 0L,
      on = xor(arm, starts[i] & w >= 4L),
      outcome = event[i] & w == 7L,
      result = ifelse(w < recorded, "none", ifelse(high[i], "high", "low"))
    ))
  }
  d <- rbind(one_arm(FALSE), one_arm(TRUE))
  design <- cw_design("result", follow_up = 8L, observed_var = CWK_ROW)
  trial <- suppressMessages(TTEEnrollment$new(d, design, ratio = 2, seed = 1L))
  # Each row has the result "none" at the recruiting week, so the treatment model
  # has nothing to adjust for.
  data.table::set(trial$data, j = "ipw", value = 1)
  trial$.__enclos_env__$private$s5_prepare_outcome("outcome")
  suppressWarnings(
    trial$.__enclos_env__$private$s6_ipcw_pp(estimate_ipcw_pp_with_gam = FALSE)
  )
  return(cw_risks(trial))
}

test_that("a result of the week before the decision gives the risk 0.30", {
  risk <- cwk_two_visits()
  # No decision falls before week 4, so the model fits a hazard of 0 there. A
  # logistic fit reaches 0 in the limit only, and that leaves 0.0001.
  expect_lt(abs(risk[["risk0"]] - 0.30), 0.0005)
  expect_equal(risk[["risk1"]], 0.30, tolerance = 1e-12)
})

test_that("a result of the week of the decision is not used", {
  # 0.18 is the risk without any adjustment.
  expect_lt(abs(cwk_two_visits(4L)[["risk0"]] - 0.18), 0.0005)
})


# ---------------------------------------------------------------------------
# 8. Simulations with an exact truth
# ---------------------------------------------------------------------------

test_that("the enrollment with first-week rows gives the risks of swereg before the split", {
  want <- cwk_fixture()$first_week
  d <- cw_simulate("before", 4L, 3000L)
  trial <- TTEEnrollment$new(
    d,
    cw_design("dx", observed_var = CWK_ROW),
    ratio = 2,
    seed = 1L
  )
  old <- cw_first_week(trial, d)
  expect_equal(cw_risks(cw_prepare(old)), want$risks, tolerance = 1e-12)
  # The rows of the analysis panel, after the stops.
  expect_identical(nrow(old$data), want$n)
})

test_that("the exact truth is the risk of a simulation with few decisions", {
  # Nobody has left her arm by week 28 in a share of the women, and with the case
  # `independent` that share is a random sample. So its risk, standardised to the
  # first diagnosis of all women, is the risk if nobody left.
  d <- cw_simulate("independent", 1L, 100000L)
  weeks <- cw_weeks(28L)
  first <- cw_rows(d, d$isoyearweek == weeks[1L])
  week <- match(d$isoyearweek, weeks)
  # The hazard of each week among the women still in their arm.
  arm <- first$on[match(d$id, first$id)]
  dx_first <- first$dx[match(d$id, first$id)]
  left <- stats::ave(as.numeric(d$on != arm), d$id, FUN = cumsum) > 0
  had <- stats::ave(as.numeric(d$outcome), d$id, FUN = cumsum) - d$outcome > 0
  keep <- !left & !had & week > 4L
  risk <- function(on, k) {
    use <- keep & arm == on & dx_first == k
    hazard <- tapply(d$outcome[use], week[use], mean)
    return(1 - prod(1 - hazard))
  }
  share <- mean(first$dx)
  standard <- vapply(
    c(FALSE, TRUE),
    function(on) (1 - share) * risk(on, 0L) + share * risk(on, 1L),
    numeric(1)
  )
  truth <- cw_truth("independent")
  # The standard error of each risk is below 0.0035.
  expect_lt(max(abs(standard - truth[1:2])), 0.0105)
  for (case in .CW_CASES) {
    expect_true(all(cw_truth(case)[1:2] > 0.2 & cw_truth(case)[1:2] < 0.6))
  }
})

# The small tier: 6 data sets of 20,000 women for each of two cases. The report of
# this change has 200 data sets for each of five cases.
#
# The bias is measured against the weekly analysis of the same data sets, because
# the full tier shows no bias of that analysis (0.0005 and 0.0001, standard error
# 0.0005). The difference between two analyses of one data set has a standard
# deviation of 0.0002 (split rows) and 0.0005 (rows with the value of the first
# week), against 0.007 for the bias itself. With no effect of treatment, the mean
# differences of the full tier are -0.0018 and -0.0044. So the limit of 0.003
# rejects the first-week rows with a power above 0.999, and it passes the split
# rows with a probability above 0.999.
cwk_small_tier <- function(case) {
  if (is.null(CWK_ENV[[case]])) {
    CWK_ENV[[case]] <- data.table::rbindlist(lapply(
      seq_len(.CW_REPLICATES_SMALL),
      function(r) cw_replicate(case, .CW_SEED_SMALL + r)
    ))
  }
  return(CWK_ENV[[case]])
}
cwk_gap <- function(reps, analysis) {
  return(mean(
    reps$bias[reps$analysis == analysis] -
      reps$bias[reps$analysis == "weekly rows"]
  ))
}

test_that("the RD of the split rows is that of a weekly analysis, no effect", {
  reps <- cwk_small_tier("no effect")
  expect_identical(nrow(reps), 3L * .CW_REPLICATES_SMALL)
  expect_lt(abs(cwk_gap(reps, "split rows")), 0.003)
  # The rows with the values of the first week fail the same limit.
  expect_gt(abs(cwk_gap(reps, "first week")), 0.003)
})

test_that("the RD of the split rows is that of a weekly analysis, with an effect", {
  reps <- cwk_small_tier("before")
  expect_lt(abs(cwk_gap(reps, "split rows")), 0.003)
  expect_gt(
    abs(cwk_gap(reps, "first week")),
    1.5 * abs(cwk_gap(reps, "split rows"))
  )
})

test_that("the small tier shows no bias above the margin", {
  # The standard error of a mean of 6 data sets is 0.003, so this finds a bias of
  # 0.015 with a power of 0.8. The two tests above are the sharp ones.
  for (case in c("no effect", "before")) {
    s <- cw_summary(cwk_small_tier(case))
    for (nm in c("split rows", "weekly rows")) {
      at <- which(s$analysis == nm)
      expect_lt(abs(s$bias[at]), .CW_MARGIN + 3 * s$se[at])
    }
  }
})


# ---------------------------------------------------------------------------
# 9. The split report, the message and the fill summary
# ---------------------------------------------------------------------------

test_that("the split report counts the rows and the splits of each confounder", {
  women <- rbind(
    cwk_woman("w", sick = 5:11, level = 7:11),
    # Both confounders change in week 6: one split, and each counts it.
    cwk_woman("v", sick = 6:11, level = 6:11),
    # Two changes in one interval split one interval.
    cwk_woman("u", sick = 5:6)
  )
  report <- cwk_enroll(women)$split_report
  # 9 women, 3 intervals each. "w" adds 2 rows, "v" 1 and "u" 2.
  expect_identical(report$confounder, c("sick", "level"))
  expect_identical(report$rows_before, c(27, 27))
  expect_identical(report$rows_after, c(32, 32))
  expect_identical(report$rows_split, c(3, 2))
  expect_identical(report$splits, c(4, 2))
})

test_that("the split report counts a person once for each person-trial", {
  for (x in list(cwk_random(), cwk_random(NULL))) {
    want <- cwk_mx_report(x$loop, x$rules)
    expect_equal(
      as.data.frame(x$trial$split_report),
      want,
      tolerance = 0,
      ignore_attr = TRUE
    )
    expect_gt(min(want$splits), 50)
    # A woman is in several person-trials.
    keys <- vapply(x$loop, `[[`, "", "key")
    expect_gt(length(keys), 3L * length(unique(sub("\\..*$", "", keys))))
  }
})

cwk_messages <- function(expr) {
  out <- character(0)
  withCallingHandlers(expr, message = function(m) {
    out <<- c(out, conditionMessage(m))
    invokeRestart("muffleMessage")
  })
  return(out)
}

# One woman in each arm with a confounder that changes in `weeks`.
cwk_busy <- function(weeks) {
  d <- rbind(cwk_woman("w", arm = TRUE), cwk_woman("v", arm = FALSE))
  data.table::set(
    d,
    j = "busy",
    value = as.numeric(rep(-4:11, times = 2L) %in% weeks)
  )
  return(d)
}

test_that("a confounder that splits more than half of the intervals is named once", {
  design <- cw_design(
    c("sick", "busy"),
    follow_up = 12L,
    observed_var = CWK_ROW
  )
  said <- cwk_messages(TTEEnrollment$new(
    cwk_busy(c(1L, 5L, 9L)),
    design,
    ratio = 1,
    seed = 1L
  ))
  expect_length(said, 1L)
  expect_match(said, "'busy' changes within 6 of 6 follow-up intervals")
  # One interval of three is not more than half.
  expect_length(
    cwk_messages(TTEEnrollment$new(
      cwk_busy(5L),
      design,
      ratio = 1,
      seed = 1L
    )),
    0L
  )
})

test_that("exactly half of the intervals gives no message", {
  report <- function(n) {
    return(data.table::data.table(
      confounder = "x",
      rows_before = 100,
      rows_after = 100 + n,
      rows_split = n,
      splits = n
    ))
  }
  expect_length(cwk_messages(swereg:::.tte_message_splits(report(50))), 0L)
  expect_length(cwk_messages(swereg:::.tte_message_splits(report(51))), 1L)
})

test_that("print() shows the rows before and after the split", {
  trial <- cwk_enroll(cwk_woman("w", sick = 5:11))
  expect_output(
    print(trial),
    "Rows at enrollment: 21 before the split, 22 after. Splits: sick 1"
  )
})

test_that("rbind adds the split reports and keeps the values before time zero", {
  a <- cwk_enroll(cwk_woman("w", sick = 5:11))
  b <- cwk_enroll(cwk_woman("v", sick = 5:6, level = 9:11))
  both <- tteenrollment_rbind(list(a, b))
  expect_identical(both$split_report$rows_before, c(42, 42))
  expect_identical(both$split_report$rows_after, c(46, 46))
  expect_identical(both$split_report$splits, c(3, 1))
  expect_equal(
    both$confounders_before_time_zero,
    rbind(a$confounders_before_time_zero, b$confounders_before_time_zero)
  )
})

test_that("the fill starts from a value observed before time zero", {
  # `sick` is missing in the recruiting week, observed in week -2 and missing in
  # week 0. The imputed value says FALSE, and the observed one says TRUE.
  trial <- cwk_enroll(cwk_woman("w", sick = -4:11, missing = c(-4L, -3L, 0L)))
  mine <- which(trial$data$id == "w")
  expect_identical(trial$data$.tte_entry__sick[mine[1L]], NA)
  data.table::set(trial$data, i = mine, j = ".tte_entry__sick", value = FALSE)
  raw <- tteenrollment_fill_aggregates(trial)
  trial$s1b_fill_followup_confounders()
  expect_identical(
    cwk_text(trial$data),
    c("0-4 sick", "4-8 sick", "8-12 sick")
  )
  fill <- tteenrollment_fill_summary(raw, trial)
  expect_identical(fill$rows_filled_n[fill$confounder == "sick"], 1L)
})

test_that("the fill summary counts no imputed row after a value before time zero", {
  leading <- function(...) {
    trial <- cwk_enroll(cwk_woman("w", ...))
    raw <- tteenrollment_fill_aggregates(trial)
    return(raw$rows_leading_na_in_entry_na_trials_n[raw$confounder == "sick"])
  }
  expect_identical(leading(missing = c(-4L, 0L)), 0L)
  # Missing from the recruiting week to week 4: the rows 0-4 and 4-5.
  expect_identical(leading(missing = -4:4), 2L)
})


# ---------------------------------------------------------------------------
# 10. Panels without weekly boundaries
# ---------------------------------------------------------------------------

test_that("without observed_var the split changes no stop", {
  d <- cw_random_study(3000L, 72L, changing = TRUE, missing = TRUE)
  got <- cw_analyse(d, observed = FALSE)
  want <- cwk_fixture()$changing_unobserved
  expect_gt(sum(got$panel$tstart %% 4L != 0L), 1000L)
  for (estimand in c("pp", "itt")) {
    expect_equal(
      cw_per_trial(got[[estimand]]$data),
      want[[estimand]],
      tolerance = 0
    )
  }
})

# For each person-trial of `trials`, the stops written out from the person-weeks,
# without `observed_var`. An interval of 4 weeks holds the outcome or the death when
# a record of it does, and its treatment is that of the last record up to its end.
# `absent` tells whether an interval up to the last record holds no record.
cwk_stops <- function(trials, d, estimand, follow_up = 26L) {
  week <- match(d$isoyearweek, cstime::dates_by_isoyearweek$isoyearweek) - 1L
  rows_of <- split(seq_len(nrow(d)), d$id)
  one <- function(i) {
    zero <- (trials$period[i] + 1L) * 4L
    at <- rows_of[[trials$person[i]]]
    interval <- (week[at] - zero) %/% 4L
    last <- min(max(interval), 6L)
    first_with <- function(mark) {
      hit <- interval[mark[at] & interval >= 0L & interval <= last]
      return(if (length(hit) == 0L) Inf else min(hit))
    }
    event <- 4 * (first_with(d$outcome) + 1)
    death <- 4 * (first_with(d$dead) + 1)
    loss <- 4 * (last + 1)
    leaves <- Inf
    if (estimand == "pp") {
      for (k in 0:last) {
        now <- d$now[at[max(which(interval <= k))]]
        if (now != trials$arm[i]) {
          leaves <- 4 * k
          break
        }
      }
    }
    others <- min(event, death, follow_up, loss)
    stop <- min(others, leaves)
    why <- if (leaves < others) {
      "deviation"
    } else if (stop == event) {
      "event"
    } else if (stop == death) {
      "death"
    } else if (stop == follow_up) {
      "end"
    } else {
      "loss"
    }
    return(data.frame(
      trial = trials$trial[i],
      event = (why == "event") + 0,
      death = (why == "death") + 0,
      loss = (why == "loss") + 0,
      deviation = (why == "deviation") + 0,
      weeks = stop + 0,
      absent = !all(0:last %in% interval)
    ))
  }
  return(do.call(rbind, lapply(seq_len(nrow(trials)), one)))
}

cwk_absent <- function() {
  if (is.null(CWK_ENV$absent)) {
    d <- cw_with_absent(cw_random_study(3000L, 72L, changing = TRUE), 78L)
    CWK_ENV$absent <- list(d = d, got = cw_analyse(d, observed = FALSE))
  }
  return(CWK_ENV$absent)
}
# The person-trials, their persons and arms, from a table of HEAD.
cwk_head_trials <- function(trial, person, arm) {
  return(data.frame(
    trial = trial,
    person = person,
    period = as.integer(sub("^.*\\.", "", trial)),
    arm = arm
  ))
}
# The person-trials that HEAD drew from the same data with the same seed, and their
# stops by the code above.
cwk_absent_stops <- function(estimand) {
  head <- cwk_fixture()$absent$itt
  trials <- cwk_head_trials(head$trial, head$person, head$arm)
  return(cwk_stops(trials, cwk_absent()$d, estimand))
}
cwk_by_trial <- function(x, trials) {
  x <- as.data.frame(x)
  x <- x[x$trial %in% trials, ]
  x <- x[
    order(x$trial),
    c(
      "trial",
      "event",
      "death",
      "loss",
      "deviation",
      "weeks"
    )
  ]
  rownames(x) <- NULL
  return(x)
}

test_that("a person-trial without an absent interval stops as at HEAD, per-protocol", {
  by_hand <- cwk_absent_stops("pp")
  same <- by_hand$trial[!by_hand$absent]
  expect_gt(length(same), 5000L)
  expect_identical(
    cwk_by_trial(cw_per_trial(cwk_absent()$got$pp$data), same),
    cwk_by_trial(cwk_fixture()$absent$pp, same)
  )
})

test_that("a person-trial with an absent interval stops in its true week, per-protocol", {
  by_hand <- cwk_absent_stops("pp")
  kept <- by_hand[by_hand$weeks > 0, ]
  gaps <- kept$trial[kept$absent]
  expect_gt(length(gaps), 200L)
  expect_gt(sum(kept$event[kept$absent]), 5)
  got <- cw_per_trial(cwk_absent()$got$pp$data)
  expect_identical(cwk_by_trial(got, gaps), cwk_by_trial(kept, gaps))
  # The code above also gives the stops of all other person-trials, and no
  # person-trial is missing or too many.
  all <- union(got$trial, kept$trial)
  expect_identical(cwk_by_trial(got, all), cwk_by_trial(kept, all))
})

test_that("a person-trial without an absent interval stops as at HEAD, intention-to-treat", {
  by_hand <- cwk_absent_stops("itt")
  same <- by_hand$trial[!by_hand$absent]
  expect_gt(length(same), 5000L)
  expect_identical(
    cwk_by_trial(cw_per_trial(cwk_absent()$got$itt$data), same),
    cwk_by_trial(cwk_fixture()$absent$itt, same)
  )
})

test_that("a person-trial with an absent interval stops in its true week, intention-to-treat", {
  by_hand <- cwk_absent_stops("itt")
  kept <- by_hand[by_hand$weeks > 0, ]
  gaps <- kept$trial[kept$absent]
  expect_gt(length(gaps), 200L)
  expect_gt(sum(kept$event[kept$absent]), 5)
  got <- cw_per_trial(cwk_absent()$got$itt$data)
  expect_identical(cwk_by_trial(got, gaps), cwk_by_trial(kept, gaps))
  # The code above also gives the stops of all other person-trials, and no
  # person-trial is missing or too many.
  all <- union(got$trial, kept$trial)
  expect_identical(cwk_by_trial(got, all), cwk_by_trial(kept, all))
})

test_that("the rows of a person-trial without an absent interval are those of HEAD", {
  d <- cw_with_absent(cw_random_study(250L, 71L), 79L)
  got <- suppressWarnings(cw_analyse(d, observed = FALSE))
  want <- cwk_fixture()$absent_constant
  head <- cw_rows(want$panel, want$panel$tstart == 0L)
  by_hand <- cwk_stops(
    cwk_head_trials(head$enrollment_person_trial_id, head$id, head$on),
    d,
    "pp"
  )
  same <- by_hand$trial[!by_hand$absent]
  expect_gt(length(same), 500L)
  expect_gt(sum(by_hand$absent), 20L)
  only <- function(x) {
    return(cw_rows(x, x$enrollment_person_trial_id %in% same))
  }
  cwk_expect_same(only(got$panel), only(want$panel))
  # The weights read every person-trial, so they are left out.
  columns <- grep(
    "ipw|ipcw|^ps$|analysis_weight",
    names(want$pp),
    invert = TRUE
  )
  cwk_expect_same(
    only(got$pp$data)[, columns, with = FALSE],
    only(want$pp)[, columns, with = FALSE]
  )
})

test_that("without observed_var each stop falls at the edge of the interval", {
  stopped <- function(...) {
    trial <- cwk_enroll(cwk_woman("w", ...), observed_var = NULL)
    trial$.__enclos_env__$private$s5_prepare_outcome("outcome")
    return(cwk_text(trial$data, stops = TRUE))
  }
  # The outcome and the death are in week 4, before the split of week 5.
  expect_identical(
    stopped(sick = 5:11, outcome = 4L),
    c("0-4", "4-5", "5-8 sick outcome")
  )
  expect_identical(
    stopped(sick = 5:11, dead = 4L),
    c("0-4", "4-5", "5-8 sick death")
  )
  # The last week of the interval decides whether it is discordant.
  expect_identical(stopped(sick = 5:11, off = 6:11), "0-4 deviation")
  expect_identical(
    stopped(sick = 5:11, off = 4L),
    c("0-4", "4-5", "5-8 sick", "8-12 sick")
  )
})

test_that("qs2_read() refuses an enrollment of schema 9", {
  skip_if_not_installed("qs2")
  trial <- cwk_enroll(cwk_woman("w"))
  path <- withr::local_tempfile(fileext = ".qs2")
  trial$.__enclos_env__$private$.schema_version <- 9L
  qs2::qs_save(trial, path)
  expect_error(
    swereg::qs2_read(path),
    "at schema version 9.*requires version 11"
  )
})


# ---------------------------------------------------------------------------
# 11. Names of the user
# ---------------------------------------------------------------------------

# Every argument, assigned name and loop variable of a function.
cwk_locals <- function(e) {
  if (is.function(e)) {
    return(unique(c(names(formals(e)), cwk_locals(body(e)))))
  }
  out <- character(0)
  head <- if (is.call(e) && is.name(e[[1L]])) as.character(e[[1L]]) else ""
  if (head %in% c("<-", "<<-", "for") && is.name(e[[2L]])) {
    out <- as.character(e[[2L]])
  }
  if (head == "function") {
    out <- names(e[[2L]])
  }
  for (i in seq_along(e)) {
    if (is.call(e[[i]]) || is.pairlist(e[[i]])) {
      out <- c(out, cwk_locals(e[[i]]))
    }
  }
  return(unique(out))
}

# The functions of this change that read a table of the user.
CWK_FUNCTIONS <- c(
  ".enrollment_period_baseline_treatment",
  ".tte_weekly_carry",
  ".tte_value_row",
  ".tte_value_differs",
  ".tte_cut_weeks",
  ".tte_collapse_weeks",
  ".tte_place_rows",
  ".tte_own_weeks",
  ".tte_carry_start",
  ".tte_find_week_row",
  ".tte_own_rows",
  ".tte_before_time_zero",
  ".tte_count_splits",
  ".tte_add_split_reports",
  ".tte_message_splits",
  ".tte_observation_gap_boundary",
  ".tte_interval_last_row",
  ".tte_carry_seed",
  ".tte_prefer_before_zero",
  ".tte_enroll_predrawn_entry",
  ".tte_enroll_draw_entry",
  ".tte_enroll_collapse",
  ".tte_enroll_panel",
  ".tte_enroll_expand",
  ".tte_enroll_finish_panel",
  ".tte_time_zero_record",
  ".tte_s5_weeks_to_event",
  ".tte_s5_weeks_to_death",
  ".tte_first_interval_stop",
  ".tte_s5_weeks_to_deviation",
  "tteenrollment_fill_followup_confounders",
  "tteenrollment_fill_aggregates",
  "tteenrollment_rbind",
  ".s1d_worker_impl",
  ".s1e_worker",
  ".s1e_rows_view"
)

# The reserved names. The help page of TTEEnrollment states them: the columns that
# swereg writes, and every name that starts with `.tte_`.
CWK_RESERVED <- c(
  "isoyearweek",
  "period_id",
  "enrollment_period_id",
  "recruit_week_index",
  "candidate_treatment",
  "baseline_tx",
  "trial_week",
  "tstart",
  "tstop",
  "person_weeks"
)

# Every local name of the functions `fns`, without the reserved ones.
cwk_free_names <- function(fns) {
  names <- unique(unlist(lapply(fns, cwk_locals)))
  names <- setdiff(names, c("...", CWK_RESERVED))
  return(names[!startsWith(names, ".tte_")])
}

cwk_user_names <- function() {
  return(cwk_free_names(c(
    mget(CWK_FUNCTIONS, envir = asNamespace("swereg")),
    TTEEnrollment$private_methods[c("enroll", "s5_prepare_outcome")]
  )))
}

CWK_ROLES <- c(
  id = "id",
  treatment = "on",
  weekly = "now",
  eligible = "eligible",
  outcome = "outcome",
  death = "dead",
  confounder = "sick",
  factor = "income",
  trial = "enrollment_person_trial_id"
)

# Names that no function uses, for a run in which the local names are the extra
# columns.
CWK_NEUTRAL <- stats::setNames(
  paste0("user_", names(CWK_ROLES)),
  names(CWK_ROLES)
)

# A small study with absent weeks, repeated weeks and long runs of missing values,
# so that every branch of the changed functions runs.
cwk_small <- function() {
  if (is.null(CWK_ENV$small)) {
    d <- cw_random_study(60L, 74L, changing = TRUE, missing = TRUE)
    data.table::set(d, j = c("age", "status"), value = NULL)
    CWK_ENV$small <- withr::with_seed(76L, {
      d <- cw_with_absent(d, 76L)
      n <- nrow(d)
      run <- rep(which(stats::runif(n) < 0.01), each = 9L) + 0:8
      data.table::set(d, i = unique(pmin(run, n)), j = "sick", value = NA)
      .tte_rows <- sort(c(seq_len(n), which(stats::runif(n) < 0.03)))
      d[.tte_rows]
    })
  }
  return(data.table::copy(CWK_ENV$small))
}

# Run k gives role i the name k + i of `names`, so `length(names)` runs try every
# name in every role. Returns the roles of each run that differs from `want`, or
# stops, as text.
cwk_rotate <- function(names, roles, run, want) {
  n <- length(names)
  stopifnot(n >= length(roles))
  bad <- lapply(seq_len(n), function(k) {
    at <- (k + seq_along(roles) - 1L) %% n + 1L
    mine <- stats::setNames(names[at], roles)
    got <- tryCatch(run(mine), error = conditionMessage)
    if (identical(got, want)) {
      return(NULL)
    }
    return(paste(roles, "=", mine, collapse = ", "))
  })
  return(as.character(unlist(bad)))
}

# Everything that the changed functions write, for one naming of the columns.
# Only the values come back, so the names of the user do not count. Columns that
# `extra` adds are left out.
cwk_everything <- function(
  d,
  roles = CWK_ROLES,
  observed_var = CWK_ROW,
  extra = NULL,
  from = CWK_ROLES
) {
  data.table::setnames(d, unname(from[-9L]), unname(roles[-9L]))
  design <- TTEDesign$new(
    person_id_var = roles[["id"]],
    id_var = roles[["trial"]],
    treatment_var = roles[["treatment"]],
    time_treatment_var = roles[["weekly"]],
    eligible_var = roles[["eligible"]],
    outcome_vars = roles[["outcome"]],
    death_var = roles[["death"]],
    confounder_vars = unname(roles[c("confounder", "factor")]),
    follow_up_time = 26L,
    observed_var = observed_var
  )
  trial <- suppressMessages(
    TTEEnrollment$new(d, design, ratio = 2, seed = 5L, extra_cols = extra)
  )
  panel <- data.table::copy(trial$data)
  before <- trial$confounders_before_time_zero
  report <- trial$split_report
  for (v in design$confounder_vars) {
    entry <- swereg:::.tte_entry_col(v)
    none <- which(is.na(trial$data[[entry]]))
    value <- if (is.logical(trial$data[[entry]])) FALSE else "mid"
    data.table::set(trial$data, i = none, j = entry, value = value)
  }
  raw <- tteenrollment_fill_aggregates(trial)
  trial$s1b_fill_followup_confounders()
  joined <- tteenrollment_rbind(list(trial))
  joined$.__enclos_env__$private$s5_prepare_outcome(roles[["outcome"]])
  values <- function(x) {
    return(unname(as.list(x)[setdiff(names(x), extra)]))
  }
  return(list(
    values(panel),
    values(before),
    unname(as.list(report))[-1L],
    unname(as.list(raw))[2:7],
    values(joined$data),
    values(joined$time_zero_deviation)
  ))
}

# `d` with one column of `value` for each of `names`.
cwk_with_extra <- function(d, names, value) {
  for (nm in names) {
    data.table::set(d, j = nm, value = value)
  }
  return(d)
}

test_that("no extra column masks a local variable", {
  names <- cwk_user_names()
  expect_true(all(
    c("row", "from", "carry", "cut", "opens", "own", "weeks", "at") %in% names
  ))
  # Names that are also a name of the study.
  expect_true(all(c("id", "outcome") %in% names))
  for (observed_var in list(CWK_ROW, NULL)) {
    want <- cwk_everything(cwk_small(), observed_var = observed_var)
    for (value in list(99, TRUE, "z")) {
      d <- cwk_small()
      data.table::setnames(d, unname(CWK_ROLES[-9L]), unname(CWK_NEUTRAL[-9L]))
      got <- tryCatch(
        cwk_everything(
          cwk_with_extra(d, names, value),
          CWK_NEUTRAL,
          observed_var,
          extra = names,
          from = CWK_NEUTRAL
        ),
        error = conditionMessage
      )
      expect_identical(got, want, info = format(value))
    }
  }
})

test_that("no name of a design column or a confounder masks a local variable", {
  names <- cwk_user_names()
  # Names that stopped the enrollment at one time.
  names <- union(names, c("j", "ratio", "n_to_sample", "recruit_isoyearweek"))
  expect_gt(length(names), 190L)
  for (observed_var in list(CWK_ROW, NULL)) {
    want <- cwk_everything(cwk_small(), observed_var = observed_var)
    bad <- cwk_rotate(
      names,
      names(CWK_ROLES),
      function(roles) cwk_everything(cwk_small(), roles, observed_var),
      want
    )
    expect_identical(bad, character(0))
  }
})

# The panel of one skeleton file, as s1d builds it. The skeleton calls the person
# `id`, so that role has one name. `extra` names more columns of the skeleton.
cwk_s1d <- function(d, confounders, extra = NULL, roles = CWK_ROLES) {
  path <- withr::local_tempfile(fileext = ".qs2")
  if (!is.null(extra)) {
    d <- cwk_with_extra(d, extra, "z")
  }
  data.table::setkeyv(d, c("id", "isoyearweek"))
  design <- TTEDesign$new(
    person_id_var = "id",
    id_var = roles[["trial"]],
    treatment_var = roles[["treatment"]],
    time_treatment_var = roles[["weekly"]],
    eligible_var = roles[["eligible"]],
    outcome_vars = roles[["outcome"]],
    death_var = roles[["death"]],
    confounder_vars = confounders,
    follow_up_time = 26L,
    observed_var = CWK_ROW
  )
  qs2::qs_save(d, path)
  weeks <- match(d$isoyearweek, cstime::dates_by_isoyearweek$isoyearweek) - 1L
  start <- which(d[[roles[["eligible"]]]] & weeks %% 4L == 0L)
  start <- start[!duplicated(paste(d$id, weeks)[start])]
  ids <- data.table::data.table(
    id = d$id[start],
    enrollment_period_id = weeks[start] %/% 4L,
    intervention = seq_along(start) %% 2L == 0L,
    recruit_week_index = weeks[start]
  )
  said <- cwk_messages(
    trial <- swereg:::.s1d_worker_impl(
      list(enrollment_id = "e1", design = design, n_threads = 1L, seed = 1L),
      file_path = path,
      spec = list(),
      enrolled_ids = ids,
      cache_path = path
    )
  )
  return(list(trial = trial, said = said))
}

# What s1e writes for two panels: the raw and the filled enrollment.
cwk_s1e <- function(panels) {
  root <- withr::local_tempdir()
  files <- paste0("part", seq_along(panels), ".qs2")
  for (k in seq_along(panels)) {
    path <- swereg:::.s1d_panel_path(root, "e1", files[k])
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    qs2::qs_save(panels[[k]], path)
  }
  testthat::local_mocked_bindings(
    .batch_where_to_write_output = function(name) {
      return(file.path(root, paste0(name, ".qs2")))
    },
    .package = "swereg"
  )
  said <- cwk_messages(suppressWarnings(swereg:::.s1e_worker(
    list(enrollment_id = "e1", n_threads = 1L, design = panels[[1L]]$design),
    list(),
    root,
    files,
    impute_fn = tteenrollment_impute_confounders
  )))
  return(list(
    said = said,
    raw = swereg::qs2_read(file.path(root, "raw.qs2")),
    imp = swereg::qs2_read(file.path(root, "imp.qs2"))
  ))
}

# The values of an enrollment without the names of the user.
cwk_values_of <- function(trial, extra = NULL) {
  plain <- function(x) {
    return(unname(as.list(x)[setdiff(names(x), extra)]))
  }
  return(list(
    plain(trial$data),
    plain(trial$confounders_before_time_zero),
    unname(as.list(trial$split_report))[-1L],
    unname(as.list(trial$fill_summary))[-1L]
  ))
}

# The small study in two halves, with other names for the roles.
cwk_halves <- function(roles) {
  d <- cwk_small()
  here <- setdiff(names(roles), c("id", "trial"))
  data.table::setnames(d, unname(CWK_ROLES[here]), unname(roles[here]))
  half <- d$id <= "p00030"
  return(list(cw_rows(d, half), cw_rows(d, !half)))
}

# What enroll() writes for ids without the recruiting week. Some first records fall
# after the first interval, so `.tte_own_weeks()` adds a record.
cwk_by_ids <- function(
  d,
  roles = CWK_ROLES,
  extra = NULL,
  from = CWK_ROLES,
  observed_var = NULL
) {
  data.table::setnames(d, unname(from[-9L]), unname(roles[-9L]))
  # Every fourth woman has no record for 14 weeks.
  people <- unique(d[[roles[["id"]]]])
  away <- d[[roles[["id"]]]] %in% people[c(TRUE, FALSE, FALSE, FALSE)]
  d <- cw_rows(d, !(away & d$isoyearweek %in% cw_weeks(22L)[9:22]))
  ids <- data.table::data.table(
    person = rep(people, times = 8L),
    enrollment_period_id = rep(1560L + 1:8, each = length(people))
  )
  data.table::set(
    ids,
    j = "intervention",
    value = seq_len(nrow(ids)) %% 2L == 0L
  )
  data.table::setnames(ids, "person", roles[["id"]])
  design <- TTEDesign$new(
    person_id_var = roles[["id"]],
    id_var = roles[["trial"]],
    treatment_var = roles[["treatment"]],
    time_treatment_var = roles[["weekly"]],
    outcome_vars = roles[["outcome"]],
    death_var = roles[["death"]],
    confounder_vars = unname(roles[c("confounder", "factor")]),
    follow_up_time = 26L,
    observed_var = observed_var
  )
  trial <- suppressMessages(
    TTEEnrollment$new(d, design, enrolled_ids = ids, extra_cols = extra)
  )
  trial$.__enclos_env__$private$s5_prepare_outcome(roles[["outcome"]])
  return(c(
    cwk_values_of(trial, extra),
    list(unname(as.list(trial$time_zero_deviation)))
  ))
}

test_that("no name masks a local variable when the ids lack the recruiting week", {
  added <- 0L
  own_weeks <- swereg:::.tte_own_weeks
  testthat::local_mocked_bindings(
    .tte_own_weeks = function(data, weekly, own, entry_dt, ...) {
      out <- own_weeks(data, weekly, own, entry_dt, ...)
      added <<- added + nrow(out) - sum(own$last - own$first + 1L)
      return(out)
    },
    .package = "swereg"
  )
  for (form in list(NULL, CWK_ROW)) {
    want <- cwk_by_ids(cwk_small(), observed_var = form)
    if (is.null(form)) {
      expect_gt(added, 5L)
    }
    names <- cwk_user_names()
    expect_identical(
      cwk_rotate(
        names,
        names(CWK_ROLES),
        function(roles) cwk_by_ids(cwk_small(), roles, observed_var = form),
        want
      ),
      character(0)
    )
    d <- cwk_small()
    data.table::setnames(d, unname(CWK_ROLES[-9L]), unname(CWK_NEUTRAL[-9L]))
    got <- tryCatch(
      cwk_by_ids(
        cwk_with_extra(d, names, "z"),
        CWK_NEUTRAL,
        names,
        from = CWK_NEUTRAL,
        observed_var = form
      ),
      error = conditionMessage
    )
    expect_identical(got, want)
  }
})

test_that("s1d gives the panel and the values before time zero one identifier", {
  skip_if_not_installed("qs2")
  x <- cwk_s1d(cwk_small(), c("sick", "income"))$trial
  ids <- x$confounders_before_time_zero$enrollment_person_trial_id
  expect_true(all(startsWith(ids, "e1.")))
  expect_true(all(x$data$enrollment_person_trial_id %in% ids))
})

test_that("s1d leaves the message about the splits to s1e", {
  skip_if_not_installed("qs2")
  d <- cwk_small()
  data.table::set(d, j = "busy", value = seq_len(nrow(d)))
  x <- cwk_s1d(d, "busy")
  report <- x$trial$split_report
  expect_gt(report$rows_split, report$rows_before / 2)
  expect_length(x$said, 0L)
})

test_that("s1e names a busy confounder once for the whole enrollment", {
  skip_if_not_installed("qs2")
  parts <- lapply(cwk_halves(CWK_ROLES), function(d) {
    data.table::set(d, j = "busy", value = seq_len(nrow(d)))
    return(cwk_s1d(d, "busy")$trial)
  })
  out <- cwk_s1e(parts)
  expect_length(grep("'busy' changes within", out$said), 1L)
  # The report of the two parts, added up.
  expect_identical(
    out$raw$split_report$rows_after,
    as.numeric(nrow(out$raw$data))
  )
  expect_true(all(
    out$raw$data$enrollment_person_trial_id %in%
      out$raw$confounders_before_time_zero$enrollment_person_trial_id
  ))
})

# The roles of the skeleton, apart from the person.
CWK_S1_ROLES <- setdiff(names(CWK_ROLES), "id")
cwk_s1_names <- function(fn) {
  return(setdiff(cwk_free_names(list(get(fn, asNamespace("swereg")))), "id"))
}
cwk_s1d_small <- function(roles = CWK_ROLES, extra = NULL) {
  roles[["id"]] <- "id"
  d <- data.table::rbindlist(cwk_halves(roles))
  confounders <- unname(roles[c("confounder", "factor")])
  return(cwk_s1d(d, confounders, extra, roles)$trial)
}

test_that("no name of a column masks a local variable of .s1d_worker_impl()", {
  skip_if_not_installed("qs2")
  names <- cwk_s1_names(".s1d_worker_impl")
  bad <- cwk_rotate(
    names,
    CWK_S1_ROLES,
    function(roles) cwk_values_of(cwk_s1d_small(roles)),
    cwk_values_of(cwk_s1d_small())
  )
  expect_identical(bad, character(0))
})

test_that("no extra column masks a local variable of .s1d_worker_impl()", {
  skip_if_not_installed("qs2")
  got <- tryCatch(
    cwk_values_of(cwk_s1d_small(extra = cwk_s1_names(".s1d_worker_impl"))),
    error = conditionMessage
  )
  expect_identical(got, cwk_values_of(cwk_s1d_small()))
})

test_that("no name of a column masks a local variable of .s1e_worker()", {
  skip_if_not_installed("qs2")
  names <- cwk_s1_names(".s1e_worker")
  run <- function(roles, extra = NULL) {
    parts <- lapply(cwk_halves(roles), function(d) {
      confounders <- unname(roles[c("confounder", "factor")])
      trial <- cwk_s1d(d, confounders, NULL, roles)$trial
      trial$data <- cwk_with_extra(trial$data, extra, "z")
      return(trial)
    })
    out <- cwk_s1e(parts)
    return(list(cwk_values_of(out$raw, extra), cwk_values_of(out$imp, extra)))
  }
  want <- run(CWK_ROLES)
  expect_identical(
    cwk_rotate(names, CWK_S1_ROLES, run, want),
    character(0)
  )
  got <- tryCatch(run(CWK_NEUTRAL, names), error = conditionMessage)
  expect_identical(got, want)
})

test_that("no name of a column masks a local variable of .s1e_rows_view()", {
  skip_if_not_installed("qs2")
  names <- cwk_s1_names(".s1e_rows_view")
  names <- c(names, paste0("user_", seq_len(8L)))
  run <- function(roles, extra = NULL) {
    trial <- cwk_s1d_small(roles)
    trial$data <- cwk_with_extra(trial$data, extra, 1L)
    view <- swereg:::.s1e_rows_view(trial, 11:40)
    return(cwk_values_of(view, extra))
  }
  want <- run(CWK_ROLES)
  expect_identical(length(want[[1L]][[1L]]), 30L)
  expect_identical(
    cwk_rotate(names, CWK_S1_ROLES, run, want),
    character(0)
  )
  expect_identical(run(CWK_NEUTRAL, names), want)
})

test_that("the view of the reported rows keeps the values before time zero", {
  trial <- cwk_enroll(cwk_woman("w", sick = 5:11))
  view <- swereg:::.s1e_rows_view(trial, 2:3)
  expect_identical(view$data$tstart, trial$data$tstart[2:3])
  expect_identical(
    view$confounders_before_time_zero,
    trial$confounders_before_time_zero
  )
})


# ---------------------------------------------------------------------------
# 12. A plan through s1, s2 and s3
# ---------------------------------------------------------------------------

test_that("a plan models each decision with the diagnosis of the week before", {
  for (pkg in c("yaml", "qs2", "batchit", "mgcv")) {
    skip_if_not_installed(pkg)
  }
  sk <- ttm_skeleton("A", n_persons = 600L, seed = 12L, disc_hazard = 0.02)
  weeks <- sort(unique(sk$isoyearweek))
  # Each person gets the diagnosis in a week that depends on the id.
  onset <- 20L + (sk$id * 53L) %% 300L
  data.table::set(
    sk,
    j = "rd_sick",
    value = match(sk$isoyearweek, weeks) >= onset
  )
  data.table::set(sk, j = "rd_death_any_cause", value = FALSE)
  data.table::setkeyv(sk, c("id", "isoyearweek"))
  root <- withr::local_tempdir()
  dirs <- file.path(root, c("spec", "tteplan", "results", "meta"))
  for (dd in dirs) {
    dir.create(dd)
  }
  # Two files, so that s1e binds two panels.
  half <- sk$id <= 300L
  files <- file.path(dirs[2L], c("skel_a.qs2", "skel_b.qs2"))
  qs2::qs_save(cw_rows(sk, half), files[1L])
  qs2::qs_save(cw_rows(sk, !half), files[2L])
  ttm_write_spec(
    file.path(dirs[1L], "spec_v001.yaml"),
    "cwkplan",
    c("rd_age_continuous", "rd_sick"),
    admin = max(weeks)
  )
  plan <- suppressMessages(swereg::tteplan_from_spec_and_registrystudy(
    study = list(skeleton_files = files, data_meta_dir = dirs[4L]),
    candidate_dir_spec = dirs[1L],
    candidate_dir_tteplan = dirs[2L],
    candidate_dir_results = dirs[3L],
    spec_version = "v001",
    check_skeletons = FALSE
  ))
  dev_path <- ttm_dev_path()
  invisible(utils::capture.output(
    suppressWarnings({
      plan$s1_generate_enrollments_and_ipw(
        n_workers = 1L,
        swereg_dev_path = dev_path,
        check_skeletons = FALSE
      )
      plan$s2_generate_analysis_files_and_ipcw_pp(
        n_workers = 1L,
        swereg_dev_path = dev_path
      )
      plan$s3_analyze(n_workers = 1L, swereg_dev_path = dev_path)
    }),
    type = "output"
  ))
  read <- function(file) {
    return(swereg::qs2_read(file.path(plan$dir_tteplan, file)))
  }
  trial <- read(plan$ett$file_analysis[1L])
  raw <- read(plan$ett$file_raw[1L])

  # The person-weeks as the loop reads them. A woman is eligible up to her first
  # treated week, and before her first outcome has passed.
  earlier <- function(x) stats::ave(x + 0, sk$id, FUN = cumsum) - x > 0
  treated <- sk$rd_tx == "treated"
  study <- data.table::data.table(
    id = as.character(sk$id),
    isoyearweek = sk$isoyearweek,
    on = ifelse(sk$rd_tx == "none", NA, treated),
    now = ifelse(sk$rd_tx == "none", NA, treated),
    outcome = sk$osd_a == 1L,
    dead = FALSE,
    seen = TRUE,
    eligible = !earlier(treated) & !earlier(sk$osd_a == 1L),
    rd_age_continuous = sk$rd_age_continuous,
    rd_sick = sk$rd_sick
  )
  conf <- c("rd_age_continuous", "rd_sick")
  rules <- cwk_mx_rules(
    TRUE,
    confounders = conf,
    weeks = 52L,
    follow_up = 52L,
    admin = match(
      max(weeks),
      cstime::dates_by_isoyearweek$isoyearweek
    ) -
      1L
  )
  # The draw takes every initiator and 2 comparators for each. The skeleton gives the
  # initiators and the number of comparators. The draw decides which ones.
  candidates <- cwk_mx_candidates(study, TRUE)
  candidates$key <- paste0("01.", candidates$id, ".", candidates$period)
  drawn <- candidates[
    candidates$key %in% raw$data$enrollment_person_trial_id,
  ]
  expect_true(all(raw$data$enrollment_person_trial_id %in% candidates$key))
  expect_true(all(candidates$key[candidates$arm] %in% drawn$key))
  count <- function(x, arm) {
    return(as.vector(table(factor(
      x$period[x$arm == arm],
      sort(unique(candidates$period))
    ))))
  }
  expect_identical(
    count(drawn, FALSE) + 0,
    pmin(2 * count(candidates, TRUE), count(candidates, FALSE))
  )

  # Every week of the raw panel and of the per-protocol analysis file.
  tx <- raw$design$treatment_var
  loop <- cwk_mx_loop(study, drawn, rules)
  want <- cwk_mx_table(loop, "held", rules)
  weeks_of <- function(x, mark = NULL) {
    return(cwk_mx_weeks(x, x$tstop, conf, arm = tx, mark = mark))
  }
  none <- c(missing = 0L, extra = 0L, twice = 0L, wrong = 0L)
  reads <- want$there & want$row < want$lost
  expect_identical(
    cwk_mx_differ(weeks_of(raw$data), want[reads, ], conf),
    none
  )
  kept <- want[want$week < want$stop, ]
  kept$end <- pmin(kept$end, kept$stop)
  for (cause in c("loss", "deviation")) {
    kept$mark <- as.integer(kept$end == kept$stop & kept$why == cause)
    expect_identical(
      cwk_mx_differ(
        weeks_of(trial$data, paste0("censor_", cause)),
        kept,
        conf
      ),
      none
    )
  }
  expect_gt(sum(kept$week == kept$row & kept$week %% 4L != 0L), 50L)
  expect_gt(sum(kept$mark & kept$week == kept$row), 50L)

  # The time-zero record holds the week before time zero, from the skeleton.
  zero <- trial$time_zero_deviation
  at_risk <- loop[vapply(loop, `[[`, 1, "others") > 0]
  expect_setequal(
    zero$enrollment_person_trial_id,
    vapply(at_risk, `[[`, "", "key")
  )
  at <- match(
    zero$enrollment_person_trial_id,
    vapply(at_risk, `[[`, "", "key")
  )
  expect_identical(
    as.character(zero$rd_sick),
    vapply(at_risk, function(l) l$before[1L, 2L], "")[at]
  )
  # The report adds up the two files.
  expect_equal(
    as.data.frame(raw$split_report),
    cwk_mx_report(loop, rules),
    tolerance = 0,
    ignore_attr = TRUE
  )
  # s3 stores the estimates of the split rows.
  estimates <- plan$get_estimates()
  rd <- trial$risk_difference(
    "analysis_weight_pp_trunc",
    n_boot = 1L,
    seed = 1L
  )
  mine <- estimates$estimand == "pp" & estimates$weights == "truncated"
  expect_equal(
    estimates$risk_int[which(mine)[1L]],
    rd$risk_intervention[nrow(rd)],
    tolerance = 1e-12
  )
})


# ---------------------------------------------------------------------------
# 13. The generated documents
# ---------------------------------------------------------------------------

cwk_template <- function(file) {
  return(swereg:::.doc_template(tools::file_path_sans_ext(file))$text)
}

test_that("the SAP template states the rule and the order within a week", {
  text <- cwk_template("sap.md")
  expect_match(
    text,
    "An interval ends early when the value of a confounder differs from the week before, and a new one starts in that week",
    fixed = TRUE
  )
  expect_match(
    text,
    "A deviation at the start of a week is modelled with the confounder values up to the week before",
    fixed = TRUE
  )
  expect_match(
    text,
    "Values recorded in the week of the deviation itself are not used",
    fixed = TRUE
  )
  expect_match(
    text,
    "on the confounders in the last week before time zero",
    fixed = TRUE
  )
})

test_that("the methods template links to the rule and the order within a week", {
  text <- cwk_template("methods.md")
  expect_match(text, "articles/tte-follow-up.html", fixed = TRUE)
  expect_match(
    text,
    "The loss and deviation models included the updated confounders",
    fixed = TRUE
  )
  expect_match(
    text,
    "in the last week before time zero and the trial index",
    fixed = TRUE
  )
  article <- paste(
    readLines(
      file.path(val_package_root(), "vignettes", "tte-follow-up.Rmd"),
      encoding = "UTF-8"
    ),
    collapse = " "
  )
  expect_match(article, 'doc_paragraph("article_change")', fixed = TRUE)
  expect_match(
    article,
    "the weekly skeleton cannot establish which came first",
    fixed = TRUE
  )
  expect_match(
    swereg:::.doc_paragraph("article_change"),
    "A change from the preceding week starts a new row in the week of the change",
    fixed = TRUE
  )
})

test_that("the OSF form states the rule and the order within a week", {
  text <- paste(
    unlist(swereg:::.osf_models(list(
      spec = list(),
      swereg_version = "1.0.0",
      one = "person"
    ))),
    collapse = " "
  )
  expect_match(
    text,
    "An interval ends early when the value of a confounder differs from the week before",
    fixed = TRUE
  )
  expect_match(
    text,
    "modelled with the values up to the week before, and not with values recorded in the same week",
    fixed = TRUE
  )
  expect_match(
    text,
    "the confounder values in the last week before time zero",
    fixed = TRUE
  )
})

test_that("the TARGET checklist states the rule and the order within a week", {
  text <- swereg:::.target_6h_text(
    list(min_expected_events_per_arm_per_year = 5),
    list(by_arm = "", gam = "")
  )
  expect_match(
    text,
    "A follow-up interval ended early when a confounder value differed from the week before, and a new one started in that week",
    fixed = TRUE
  )
  expect_match(
    text,
    "modelled with the confounder values up to the week before",
    fixed = TRUE
  )
  expect_match(
    text,
    "Values recorded in the week of the deviation were not used",
    fixed = TRUE
  )
  expect_match(
    text,
    "conditional on the confounders in the last week before time zero",
    fixed = TRUE
  )
})
