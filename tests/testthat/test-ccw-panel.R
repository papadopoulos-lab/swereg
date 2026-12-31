# The weekly panel of clone-censor-weight. Every expected value is written by
# hand from the definitions, and never copied from a result.
# helper-ccw_panel.R explains the strings.

# One character for each row, "-" for NA. State: f first course, o off,
# r restarted.
.cp_rows <- function(panel, trial = 1L) {
  .tte_i <- trial
  w <- panel$weeks[trial == .tte_i]
  mark <- function(v) paste(ifelse(is.na(v), "-", v), collapse = "")
  list(
    week = w$week,
    x = w$x,
    treated_week = w$treated_week,
    state = mark(substr(as.character(w$state), 1, 1)),
    loss = mark(w$loss),
    deviates = mark(w$deviates),
    outcome = mark(w$outcome),
    death = mark(w$death)
  )
}

.cp_expect <- function(panel, lead, course, week, ...) {
  got <- .cp_rows(panel)
  want <- list(...)
  expect_identical(panel$trials$lead, as.integer(lead))
  expect_identical(panel$trials$course, as.integer(course))
  expect_equal(got$week, week)
  expect_equal(got$x, week - 1)
  expect_equal(got$treated_week, week + lead)
  for (v in names(want)) {
    expect_identical(got[[v]], want[[v]], label = v)
  }
}

test_that("the rows begin one week after the start week, for g = 1 to 4", {
  panel <- .cp_panel(.cp_woman("00001|11111111"))
  .cp_expect(
    panel,
    1,
    NA,
    0:7,
    state = "ffffffff",
    loss = "-0000000",
    deviates = "00000000",
    outcome = "00000000",
    death = "00000000"
  )
  panel <- .cp_panel(.cp_woman("00011|11111111"))
  .cp_expect(
    panel,
    2,
    NA,
    -1:7,
    state = "fffffffff",
    loss = "--0000000",
    deviates = "000000000",
    outcome = "-00000000",
    death = "-00000000"
  )
  panel <- .cp_panel(.cp_woman("00111|11111111"))
  .cp_expect(panel, 3, NA, -2:7, deviates = "0000000000", loss = "---0000000")
  panel <- .cp_panel(.cp_woman("01111|11111111"))
  .cp_expect(
    panel,
    4,
    NA,
    -3:7,
    deviates = "00000000000",
    loss = "----0000000",
    outcome = "---00000000"
  )
})

test_that("a starter leaves when the course is shorter than each minimum", {
  # g = 2, minima 5 and 7. A course of D weeks ends at follow-up week D - 2.
  # D = 4 = m - 1: she leaves both arms at week 2, and that week has no outcome.
  .cp_expect(
    .cp_panel(.cp_woman("00011|11000000", outcome = 2)),
    2,
    4,
    -1:2,
    state = "ffff",
    loss = "--00",
    deviates = "0001",
    outcome = "-00-",
    death = "-00-"
  )
  # D = 5 = m: she stays in the first arm, so her rows go on.
  .cp_expect(
    .cp_panel(.cp_woman("00011|11100000")),
    2,
    5,
    -1:7,
    state = "fffffoooo",
    loss = "--0000000",
    deviates = "00001----",
    outcome = "-00000000"
  )
  # D = 6 = m + 1.
  .cp_expect(
    .cp_panel(.cp_woman("00011|11110000")),
    2,
    6,
    -1:7,
    state = "ffffffooo",
    deviates = "000001---"
  )
})

test_that("a stop before time zero has a row and no follow-up", {
  # g = 4, treated in weeks -4 and -3, D = 2.
  .cp_expect(
    .cp_panel(.cp_woman("01100|00000000")),
    4,
    2,
    -3:-2,
    state = "ff",
    loss = "--",
    deviates = "01",
    outcome = "--"
  )
  # With a minimum of 2 weeks she stays, and she is off treatment.
  .cp_expect(
    .cp_panel(.cp_woman("01100|00000000"), min_weeks = 2L),
    4,
    2,
    -3:7,
    state = "ffooooooooo",
    deviates = "01---------",
    loss = "----0000000",
    outcome = "---00000000"
  )
})

test_that("a restart does not undo a stop", {
  # g = 2, D = 5: off in weeks 3 and 4, treated in 5 and 6, off in 7. The state
  # of row k is that of week k - 1.
  .cp_expect(
    .cp_panel(.cp_woman("00011|11100110")),
    2,
    5,
    -1:7,
    state = "fffffoorr",
    deviates = "00001----"
  )
  # The same with D = 3: the restart comes after she left.
  .cp_expect(
    .cp_panel(.cp_woman("00011|10111111")),
    2,
    3,
    -1:1,
    state = "fff",
    deviates = "001"
  )
})

test_that("a switch and a missing treatment week end the course", {
  for (tx in c("00011|10000000", "00011|1n111111")) {
    .cp_expect(.cp_panel(.cp_woman(tx)), 2, 3, -1:1, deviates = "001")
  }
  # A week of neither arm before the start is no treatment.
  .cp_expect(.cp_panel(.cp_woman("00n11|1n111111")), 2, 3, -1:1)
})

test_that("a gap is loss in follow-up, and ends the course before time zero", {
  # No record in week 2.
  .cp_expect(
    .cp_panel(.cp_woman("00011|11.11111")),
    2,
    NA,
    -1:2,
    state = "ffff",
    loss = "--01",
    deviates = "000-",
    outcome = "-00-",
    death = "-00-"
  )
  # The record ends after week 2, so week 3 is the loss.
  .cp_expect(
    .cp_panel(.cp_woman("00011|111")),
    2,
    NA,
    -1:3,
    loss = "--001",
    deviates = "0000-",
    outcome = "-000-"
  )
  # A record that says "not observed" is the same as no record.
  .cp_expect(
    .cp_panel(.cp_woman("00011|11111111", unobserved = 2:7)),
    2,
    NA,
    -1:2,
    loss = "--01",
    deviates = "000-"
  )
  # No record in week -1. g = 3 and D = 2.
  .cp_expect(
    .cp_panel(.cp_woman("0011.|11111111")),
    3,
    2,
    -2:-1,
    loss = "--",
    deviates = "01"
  )
})

test_that("an outcome before the stop counts, and wins over death and loss", {
  # Outcome in week 1, stop in week 2.
  .cp_expect(
    .cp_panel(.cp_woman("00011|11000000", outcome = 1)),
    2,
    NA,
    -1:1,
    deviates = "000",
    outcome = "-01",
    death = "-00"
  )
  # Outcome and death in week 1, and the record ends there.
  .cp_expect(
    .cp_panel(.cp_woman("00011|11", outcome = 1, death = 1)),
    2,
    NA,
    -1:1,
    loss = "--0",
    outcome = "-01",
    death = "-00"
  )
  # Death alone.
  .cp_expect(
    .cp_panel(.cp_woman("00011|11", death = 1)),
    2,
    NA,
    -1:1,
    loss = "--0",
    outcome = "-00",
    death = "-01"
  )
  # Death in a week marked as not observed is death, not loss and not a stop.
  .cp_expect(
    .cp_panel(.cp_woman("00011|1n", death = 1, unobserved = 1)),
    2,
    NA,
    -1:1,
    loss = "--0",
    deviates = "000",
    outcome = "-00",
    death = "-01"
  )
  # The course ends at week 3 with D = 5, and the outcome is in the same week.
  # It counts for the arm of 5 weeks.
  .cp_expect(
    .cp_panel(.cp_woman("00011|11100000", outcome = 3)),
    2,
    5,
    -1:3,
    deviates = "00001",
    outcome = "-0001"
  )
})

test_that("follow-up ends at the requested and at the administrative week", {
  tx <- "00001|11111111"
  .cp_expect(.cp_panel(.cp_woman(tx), follow_up = 6L), 1, NA, 0:5)
  # Follow-up includes the administrative week, here week 3.
  .cp_expect(.cp_panel(.cp_woman(tx), admin_week = 3L), 1, NA, 0:3)
  # A stop at the first week after the end was not seen.
  .cp_expect(
    .cp_panel(.cp_woman("00001|11111100"), follow_up = 6L),
    1,
    NA,
    0:5,
    deviates = "000000"
  )
  # Time zero after the end: no rows.
  none <- .cp_panel(.cp_woman(tx), admin_week = -1L)
  expect_identical(nrow(none$weeks), 0L)
  expect_identical(nrow(none$trials), 1L)
})

test_that("a period of one week gives g = 1", {
  # Weeks -2, -1 | 0 to 7. Start in week -1, D = 3 ends at week 2.
  .cp_expect(
    .cp_panel(.cp_woman("01|11000000", width = 1L), width = 1L),
    1,
    3,
    0:2,
    loss = "-00",
    deviates = "001",
    outcome = "00-"
  )
})

test_that("the start week is not the recruiting week", {
  # Eligible and untreated in weeks -4 and -3: recruited in week -4, start in
  # week -2. The period of the confounder starts at the recruiting week.
  d <- .cp_woman("00011|11111111", missing_x = c(-2, -1, 3))
  panel <- .cp_panel(d)
  expect_identical(panel$trials$lead, 2L)
  # Row -1 reads week -2, which is missing, so week -3 gives the value.
  expect_equal(panel$weeks$x, c(-3, -3, 0, 1, 2, 2, 4, 5, 6))
  # She is not eligible before week -2, so week -3 gives no value.
  d <- .cp_woman("00011|11111111", missing_x = -2, ineligible = -5:-3)
  expect_equal(.cp_panel(d)$weeks$x, c(NA, -1:6))
  # Treated weeks that are not eligible do not start a course. Here the
  # treatment stops, and she starts again in week -2 when she is eligible.
  d <- .cp_woman("01011|11111111", ineligible = -5:-3)
  expect_identical(.cp_panel(d)$trials$lead, 2L)
})

test_that("the recruiting week comes from the column that enroll() reads", {
  # She is a comparator in weeks -4 and -3 by `treatment_var`, and
  # `time_treatment_var` is missing there. The value of week -3 counts.
  d <- .cp_woman("0nn11|11111111", missing_x = c(-2, -1))
  d[, assigned := c(rep(FALSE, 3), rep(TRUE, 10))]
  ids <- data.table::data.table(
    id = "a",
    enrollment_period_id = .cp_zero(4L) %/% 4L - 1L,
    intervention = TRUE,
    recruit_week_index = .cp_zero(4L) - 4L
  )
  enrolled <- .cp_enroll(d, .cp_design(treatment_var = "assigned"), ids)
  panel <- .tte_ccw_panel(enrolled, d, "y", 5L)
  expect_identical(panel$trials$lead, 2L)
  expect_equal(panel$weeks$x, c(-3, -3, 0:6))
})

test_that("a comparator leaves in the first week that is not comparator", {
  expect_comparator <- function(tx, week, deviates, outcome, event = NULL) {
    panel <- .cp_panel(.cp_woman(tx, outcome = event), starter = FALSE)
    got <- .cp_rows(panel)
    expect_identical(panel$trials$lead, NA_integer_)
    expect_identical(panel$trials$course, NA_integer_)
    expect_equal(got$week, week)
    expect_equal(got$x, week - 1)
    expect_true(all(is.na(got$treated_week)))
    expect_identical(got$state, strrep("-", length(week)))
    expect_identical(got$deviates, deviates)
    expect_identical(got$outcome, outcome)
  }
  expect_comparator("00000|00000000", 0:7, "00000000", "00000000")
  # A start in week 0: one row, and no follow-up.
  expect_comparator("00000|11111111", 0, "1", "-")
  expect_comparator("00000|00011111", 0:3, "0001", "000-", event = 3)
  expect_comparator("00000|00n00000", 0:2, "001", "00-")
  # Loss in week 2.
  expect_comparator("00000|00.11111", 0:2, "00-", "00-")
})

test_that("a woman is a comparator first and a starter later", {
  # Trial 0: comparator, starts in week 1. Trial 1 has time zero at week 4, so
  # g = 3. She stops in week 6: D = 5, follow-up week 2 of that trial.
  d <- .cp_woman("00000|011111000000")
  zero <- .cp_zero(4L)
  ids <- data.table::data.table(
    id = "a",
    enrollment_period_id = zero %/% 4L - 1:0,
    intervention = c(FALSE, TRUE)
  )
  enrolled <- .cp_enroll(d, .cp_design(), ids)
  before <- data.table::copy(d)
  panel <- .tte_ccw_panel(enrolled, d, "y", 5L)
  expect_identical(d, before)
  expect_identical(panel$trials$starter, c(FALSE, TRUE))
  expect_identical(panel$trials$zero_week, zero + c(0L, 4L))
  expect_identical(panel$trials$lead, c(NA, 3L))
  expect_identical(panel$trials$course, c(NA, 5L))
  first <- .cp_rows(panel, 1L)
  expect_equal(first$week, 0:1)
  expect_identical(first$deviates, "01")
  second <- .cp_rows(panel, 2L)
  expect_equal(second$week, -2:7)
  expect_identical(second$deviates, "00001-----")
  expect_identical(second$state, "fffffooooo")
  # `x` counts from the time zero of trial 0.
  expect_equal(second$x, 1:10)
  expect_equal(panel$weeks$calendar_week, zero + c(0:1, 2:11))
})

test_that("a start that is not known stops the engine with a count", {
  women <- list(
    # Treated in week -5, and eligible from week -4.
    .cp_woman("11111|11111111", "a", ineligible = -5),
    .cp_woman("00011|11111111", "b"),
    .cp_woman(".1111|11111111", "c"),
    .cp_woman("01111|11111111", "d", unobserved = -5)
  )
  d <- data.table::rbindlist(women)
  ids <- data.table::data.table(
    id = c("a", "b", "c", "d"),
    enrollment_period_id = .cp_zero(4L) %/% 4L - 1L,
    intervention = TRUE
  )
  enrolled <- .cp_enroll(d, .cp_design(), ids)
  expect_error(
    .tte_ccw_panel(enrolled, d, "y", 5L),
    paste(
      "Of 4 person-trials that start treatment, 1 were treated in the week",
      "before the start, 2 were not observed in that week, and 0 have"
    )
  )
})

test_that("an enrollment that the method cannot use is refused", {
  d <- .cp_woman("00011|11111111")
  expect_error(
    .cp_panel(d, intervention_tolerance_weeks = 1L),
    "a tolerance is above 0"
  )
  design <- .cp_design()
  enrolled <- .cp_enroll(
    d,
    design,
    data.table::data.table(
      id = "a",
      enrollment_period_id = .cp_zero(4L) %/% 4L - 1L,
      intervention = TRUE
    )
  )
  expect_error(.tte_ccw_panel(enrolled, d, "z", 5L), "has no outcome `z`")
  enrolled$design$confounder_vars <- "state"
  expect_error(
    .tte_ccw_panel(enrolled, d, "y", 5L),
    "a confounder has a reserved name"
  )
})
