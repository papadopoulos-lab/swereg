# A death without the outcome is a competing event, and never loss of
# observation or a deviation.
#
# The skeleton keeps the week of death and removes the weeks after it, so a
# record that ends at a death looks like a record that is lost.
# `design$death_var` separates the two. This file pins:
#
# 1. the stop, its cause and the person-weeks of one woman for each stop and
#    each tie, under both estimands, through `TTEEnrollment$new(ratio = )`;
# 2. `weeks_to_death` equals `weeks_to_event_<outcome>` for the same column;
# 3. the rows that each censoring model fits, read from the fitted model;
# 4. an all-cause death outcome leaves no competing death;
# 5. a design without `death_var` knows no death, and gives the results of
#    swereg before the key;
# 6. a panel that `enroll()` did not build;
# 7. the counts of a plan that runs s1, s2 and s3 from a spec file.

skip_if_not_installed("data.table")
skip_if_not_installed("cstime")
skip_if_not_installed("withr")

CD_PW <- 4L
CD_FU <- 12L

# Sixteen consecutive ISO weeks from the start of an enrollment period: one
# enrollment period of 4 weeks and three follow-up intervals of 4 weeks.
cd_weeks <- function() {
  all_weeks <- cstime::dates_by_isoyearweek$isoyearweek
  idx <- seq_along(all_weeks)
  first <- idx[all_weeks >= "2020-01" & (idx - 1L) %% CD_PW == 0L][1]
  return(all_weeks[first + 0:15])
}

# One woman, one row per week. Every argument that ends in `_fu` names
# follow-up weeks, counted from 1. Follow-up week `f` is `[f - 1, f)`, so an
# outcome or a death in week `f` stops at `f`, and a deviation or a gap that
# starts in week `f` stops at `f - 1`. Weeks 0, -1, -2 and -3 are the
# enrollment period.
#
# `last_fu` is the last week with a row. `unseen_fu` marks weeks that hold a
# row and are not observed, and the treatment is missing there.
cd_person <- function(
  id,
  arm = TRUE,
  outcome_fu = integer(0),
  death_fu = integer(0),
  deviation_fu = integer(0),
  unseen_fu = integer(0),
  last_fu = 12L,
  age = 50
) {
  week <- cd_weeks()
  fu <- seq_along(week) - CD_PW
  on_tx <- rep(arm, length(week))
  on_tx[fu %in% deviation_fu] <- !arm
  on_tx[fu %in% unseen_fu] <- NA
  d <- data.table::data.table(
    id = id,
    isoyearweek = week,
    exposed = arm,
    eligible = fu <= 0L,
    stroke = fu %in% outcome_fu,
    dead = fu %in% death_fu,
    on_tx = on_tx,
    seen = !fu %in% unseen_fu,
    age = age
  )
  return(d[fu <= last_fu])
}

# Women who give both arms an outcome, a loss and a deviation, so that every
# censoring model is fitted. The ages repeat within each group, so no model
# separates on them.
cd_fillers <- function() {
  one_arm <- function(prefix, arm, n) {
    return(lapply(seq_len(n), function(i) {
      kind <- (i - 1L) %% 6L
      return(cd_person(
        paste0(prefix, i),
        arm = arm,
        outcome_fu = if (kind == 1L) 7L else integer(0),
        deviation_fu = if (kind == 2L) 6:12 else integer(0),
        last_fu = if (kind == 3L) 7L else 12L,
        age = 45 + (i * 7L) %% 11L
      ))
    }))
  }
  return(data.table::rbindlist(c(
    one_arm("FI", TRUE, 24L),
    one_arm("FC", FALSE, 36L)
  )))
}

cd_design <- function(
  death_var = "dead",
  outcome_vars = "stroke",
  observed_var = list(column = "seen"),
  admin = NULL
) {
  return(TTEDesign$new(
    person_id_var = "id",
    treatment_var = "exposed",
    time_treatment_var = "on_tx",
    eligible_var = "eligible",
    observed_var = observed_var,
    death_var = death_var,
    outcome_vars = outcome_vars,
    confounder_vars = "age",
    follow_up_time = CD_FU,
    period_width = CD_PW,
    admin_censor_isoyearweek = admin
  ))
}

# The public route: the draw, the panel, the weights and the outcome step. A
# ratio of 4 draws every comparator, so no test depends on the seed.
cd_run <- function(
  d,
  estimand,
  design = cd_design(),
  follow_up = CD_FU,
  outcome = "stroke"
) {
  trial <- TTEEnrollment$new(
    data = data.table::copy(d),
    design = design,
    ratio = 4,
    seed = 4,
    extra_cols = "isoyearweek"
  )
  # The toy data are small, so a fitted probability can be near 0 or 1.
  suppressWarnings({
    trial$s2_ipw(stabilize = TRUE)
    trial$s4_prepare_for_analysis(
      outcome = outcome,
      follow_up = follow_up,
      estimand = estimand,
      estimate_ipcw_pp_with_gam = FALSE
    )
  })
  return(trial)
}

CD_FLAGS <- c("event", "event_death", "censor_loss", "censor_deviation")

# The stop, the cause and the person-weeks of one woman, read from the panel.
# The function holds no expectation, so the comparison with the hand-written
# stop is the first one that can fail. A last row with two indicators gives
# both causes. The last test of this file checks the other rows.
cd_stop <- function(trial, who) {
  rows <- trial$data[id == who][order(tstart)]
  if (nrow(rows) == 0L) {
    return(list(stop = NA_integer_, cause = "no row", person_weeks = 0L))
  }
  last <- unlist(rows[nrow(rows), CD_FLAGS, with = FALSE])
  return(list(
    stop = as.integer(max(rows$tstop)),
    cause = if (sum(last) == 0L) {
      "complete"
    } else {
      paste(
        c("outcome", "death", "loss", "deviation")[last == 1L],
        collapse = " and "
      )
    },
    person_weeks = as.integer(sum(rows$person_weeks))
  ))
}

# One woman for each case. `pp` and `itt` hold the stop and its cause, worked
# out by hand. Follow-up has no hole before a stop, so the person-weeks equal
# the stop. A case that enrolls nobody has 0 person-weeks.
cd_cases <- function() {
  return(list(
    # The outcome in week 6 is the interval [5, 6). Stop 6, 4 + 2 weeks.
    OUTCOME = list(
      d = cd_person("OUTCOME", outcome_fu = 6L),
      pp = list(6L, "outcome"),
      itt = list(6L, "outcome")
    ),
    # Death in week 6, and the rows go on. Stop 6, 4 + 2 weeks.
    DEATH = list(
      d = cd_person("DEATH", death_fu = 6L),
      pp = list(6L, "death"),
      itt = list(6L, "death")
    ),
    # Both in week 6, so both stop at 6. The outcome is first in the order.
    # 4 + 2 weeks.
    SAME_WEEK = list(
      d = cd_person("SAME_WEEK", outcome_fu = 6L, death_fu = 6L, last_fu = 6L),
      pp = list(6L, "outcome"),
      itt = list(6L, "outcome")
    ),
    # The outcome stops at 3, before the death at 6. 3 weeks.
    DEATH_AFTER = list(
      d = cd_person(
        "DEATH_AFTER",
        outcome_fu = 3L,
        death_fu = 6L,
        last_fu = 6L
      ),
      pp = list(3L, "outcome"),
      itt = list(3L, "outcome")
    ),
    # The record ends with the week of death, so the record end is 6 and the
    # death is 6. The death is before loss in the order. 4 + 2 weeks.
    RECORD_END = list(
      d = cd_person("RECORD_END", death_fu = 6L, last_fu = 6L),
      pp = list(6L, "death"),
      itt = list(6L, "death")
    ),
    # The same death in the comparator arm. 4 + 2 weeks.
    RECORD_END_C = list(
      d = cd_person("RECORD_END_C", arm = FALSE, death_fu = 6L, last_fu = 6L),
      pp = list(6L, "death"),
      itt = list(6L, "death")
    ),
    # The deviation in week 6 stops at the start of it, 5. The death stops at
    # 6. Per-protocol: 4 + 1 weeks. No deviation stops intention-to-treat:
    # 4 + 2 weeks.
    DEVIATION_SAME = list(
      d = cd_person(
        "DEVIATION_SAME",
        deviation_fu = 6L,
        death_fu = 6L,
        last_fu = 6L
      ),
      pp = list(5L, "deviation"),
      itt = list(6L, "death")
    ),
    # The deviation in week 5 stops at 4, so one whole interval is left: 4
    # weeks. Intention-to-treat: 4 + 2 weeks.
    DEVIATION_BEFORE = list(
      d = cd_person(
        "DEVIATION_BEFORE",
        deviation_fu = 5:6,
        death_fu = 6L,
        last_fu = 6L
      ),
      pp = list(4L, "deviation"),
      itt = list(6L, "death")
    ),
    # The rows go on after the death in week 6, and week 7 is discordant. Its
    # stop is 6 too, and the death is before a deviation in the order. 4 + 2
    # weeks.
    DEVIATION_AFTER = list(
      d = cd_person("DEVIATION_AFTER", deviation_fu = 7:12, death_fu = 6L),
      pp = list(6L, "death"),
      itt = list(6L, "death")
    ),
    # Weeks 4 and 5 are not observed, and the week of death is. The gap opens
    # at the end of week 3. 3 weeks.
    GAP_THEN_DEATH = list(
      d = cd_person(
        "GAP_THEN_DEATH",
        unseen_fu = 4:5,
        death_fu = 6L,
        last_fu = 6L
      ),
      pp = list(3L, "loss"),
      itt = list(3L, "loss")
    ),
    # Weeks 5 and 6 are not observed, so the gap starts before the week of
    # death, and it opens at 4. The death does not count. 4 weeks.
    GAP_TO_DEATH = list(
      d = cd_person(
        "GAP_TO_DEATH",
        unseen_fu = 5:6,
        death_fu = 6L,
        last_fu = 6L
      ),
      pp = list(4L, "loss"),
      itt = list(4L, "loss")
    ),
    # Only the week of death is not observed. The death counts, and the week
    # is person-time: 4 + 2 weeks. The missing treatment of that week is not a
    # deviation.
    DEATH_UNSEEN = list(
      d = cd_person(
        "DEATH_UNSEEN",
        unseen_fu = 6L,
        death_fu = 6L,
        last_fu = 6L
      ),
      pp = list(6L, "death"),
      itt = list(6L, "death")
    ),
    # The week of death is not observed and it opens an interval: the row
    # [4, 5) exists and holds 1 week.
    DEATH_UNSEEN_OPENS = list(
      d = cd_person(
        "DEATH_UNSEEN_OPENS",
        unseen_fu = 5L,
        death_fu = 5L,
        last_fu = 5L
      ),
      pp = list(5L, "death"),
      itt = list(5L, "death")
    ),
    # Death in the time-zero week. One row, [0, 1), 1 week.
    FIRST_WEEK = list(
      d = cd_person("FIRST_WEEK", death_fu = 1L, last_fu = 1L),
      pp = list(1L, "death"),
      itt = list(1L, "death")
    ),
    # Death in week 12, the last week. The stop is 12, which is the end of
    # follow-up too. The death is before the requested end in the order.
    # 4 + 4 + 4 weeks.
    LAST_WEEK = list(
      d = cd_person("LAST_WEEK", death_fu = 12L),
      pp = list(12L, "death"),
      itt = list(12L, "death")
    ),
    # The last observed week is 7 and nobody died. Stop 7, 4 + 3 weeks.
    EMIGRATED = list(
      d = cd_person("EMIGRATED", last_fu = 7L),
      pp = list(7L, "loss"),
      itt = list(7L, "loss")
    ),
    # Death in the third week of the enrollment period, which is week -1. She
    # does not reach time zero, so she is not enrolled.
    ENTRY = list(
      d = cd_person("ENTRY", death_fu = -1L, last_fu = -1L),
      pp = list(NA_integer_, "no row"),
      itt = list(NA_integer_, "no row")
    ),
    # Nothing happens. 12 weeks.
    COMPLETE = list(
      d = cd_person("COMPLETE"),
      pp = list(12L, "complete"),
      itt = list(12L, "complete")
    )
  ))
}

cd_data <- function(cases = cd_cases()) {
  return(data.table::rbindlist(c(
    lapply(cases, `[[`, "d"),
    list(cd_fillers())
  )))
}

# Compare every case with the stop written by hand.
cd_expect_cases <- function(trial, cases, estimand) {
  for (who in names(cases)) {
    want <- cases[[who]][[estimand]]
    testthat::expect_identical(
      cd_stop(trial, who),
      list(
        stop = want[[1]],
        cause = want[[2]],
        person_weeks = if (is.na(want[[1]])) 0L else want[[1]]
      ),
      info = paste(estimand, who)
    )
  }
  return(invisible(NULL))
}


# ---------------------------------------------------------------------------
# 1. The stops
# ---------------------------------------------------------------------------

test_that("each stop and each tie has the stop written by hand, per-protocol", {
  cases <- cd_cases()
  cd_expect_cases(cd_run(cd_data(cases), "pp"), cases, "pp")
})

test_that("each stop and each tie has the stop written by hand, intention-to-treat", {
  cases <- cd_cases()
  trial <- cd_run(cd_data(cases), "itt")
  cd_expect_cases(trial, cases, "itt")
  # No deviation stops this estimand, for any woman.
  expect_identical(sum(trial$data$censor_deviation), 0L)
})

test_that("a trimmed skeleton gives the same stops", {
  # Under `row_presence` a week that is not observed has no row. The two women
  # whose week of death alone is not observed would lose that week, and the
  # death with it, so this encoding has no such case.
  cases <- cd_cases()
  cases[c("DEATH_UNSEEN", "DEATH_UNSEEN_OPENS")] <- NULL
  d <- cd_data(cases)[seen == TRUE]
  design <- cd_design(observed_var = list(sentinel = "row_presence"))
  for (estimand in c("pp", "itt")) {
    cd_expect_cases(cd_run(d, estimand, design), cases, estimand)
  }
})

test_that("a death at the requested end counts, and a later death does not", {
  # The requested follow-up is 10 weeks, inside the third interval. Both women
  # have 4 + 4 + 2 weeks.
  cases <- list(
    AT_END = list(
      d = cd_person("AT_END", death_fu = 10L, last_fu = 10L),
      pp = list(10L, "death"),
      itt = list(10L, "death")
    ),
    # The death in week 11 falls after the end. Complete follow-up.
    AFTER_END = list(
      d = cd_person("AFTER_END", death_fu = 11L, last_fu = 11L),
      pp = list(10L, "complete"),
      itt = list(10L, "complete")
    )
  )
  for (estimand in c("pp", "itt")) {
    trial <- cd_run(cd_data(cases), estimand, follow_up = 10L)
    cd_expect_cases(trial, cases, estimand)
  }
})

test_that("a death at the administrative end counts, and a later death does not", {
  # The administrative week is follow-up week 7, and follow-up includes it.
  # Both women have 4 + 3 weeks.
  design <- cd_design(admin = cd_weeks()[CD_PW + 7L])
  cases <- list(
    AT_ADMIN = list(
      d = cd_person("AT_ADMIN", death_fu = 7L, last_fu = 7L),
      pp = list(7L, "death"),
      itt = list(7L, "death")
    ),
    AFTER_ADMIN = list(
      d = cd_person("AFTER_ADMIN", death_fu = 8L, last_fu = 8L),
      pp = list(7L, "complete"),
      itt = list(7L, "complete")
    )
  )
  for (estimand in c("pp", "itt")) {
    cd_expect_cases(
      cd_run(cd_data(cases), estimand, design),
      cases,
      estimand
    )
  }
})


# ---------------------------------------------------------------------------
# 2. One helper places the outcome and the death
# ---------------------------------------------------------------------------

test_that("weeks_to_death equals the outcome boundary of the same column", {
  trial <- TTEEnrollment$new(
    data = cd_data(),
    design = cd_design(outcome_vars = c("stroke", "dead")),
    ratio = 4,
    seed = 4
  )
  # Every death that the table places, and not only an empty column.
  expect_gt(data.table::uniqueN(trial$data$weeks_to_death), 4L)
  expect_identical(trial$data$weeks_to_death, trial$data$weeks_to_event_dead)
  # The last week of follow-up is kept, where the record end reads NA.
  last <- trial$data[id == "LAST_WEEK"]
  expect_identical(unique(last$weeks_to_death), 12L)
  expect_identical(unique(last$weeks_to_record_end), NA_integer_)
})

test_that("the week of death counts as observed in every boundary", {
  trial <- TTEEnrollment$new(
    data = cd_data(),
    design = cd_design(),
    ratio = 4,
    seed = 4
  )
  got <- unique(trial$data[
    id %in% c("DEATH_UNSEEN", "GAP_TO_DEATH", "GAP_THEN_DEATH"),
    list(id, weeks_to_death, weeks_to_record_end, weeks_to_observation_gap)
  ])[order(id)]
  expect_identical(got$id, c("DEATH_UNSEEN", "GAP_THEN_DEATH", "GAP_TO_DEATH"))
  # The week of death closes the record of each woman. Only the weeks before
  # it, 4 to 5 and 5, are a gap. The gap of the last woman opens at 4 because
  # her week of death counts as observed after it.
  expect_identical(got$weeks_to_death, c(6L, 6L, 6L))
  expect_identical(got$weeks_to_record_end, c(6L, 6L, 6L))
  expect_identical(got$weeks_to_observation_gap, c(NA, 3L, 4L))
})

# --- columns named after a local variable ------------------------------------
#
# A data.table expression reads a column of the panel before a local object of
# the same name. `extra_cols` puts any column of the study on the panel.

# The functions of swereg that read `death_var`, `weeks_to_death` or
# `event_death`, or whose data.table expressions changed with them.
CD_FUNCTIONS <- c(
  ".tte_adherence_counts",
  ".tte_boundary_observed",
  ".tte_check_death_column",
  ".tte_death_boundary",
  ".tte_death_column_problem",
  ".tte_enroll_collapse",
  ".tte_enroll_expand",
  ".tte_enroll_finish_panel",
  ".tte_enroll_write_boundaries",
  ".tte_event_boundary",
  ".tte_first_mark_stop",
  ".tte_ipcw_model_cols",
  ".tte_observation_gap_boundary",
  ".tte_record_end_boundary",
  ".tte_s5_weeks_to_admin_end",
  ".tte_s5_weeks_to_death",
  ".tte_s5_weeks_to_deviation",
  ".tte_s5_weeks_to_event",
  ".tte_stops_by_arm",
  ".tte_time_zero_record",
  ".s6_check_prepared"
)

# Every argument, assigned name and loop variable of a function, nested
# functions included.
cd_local_names <- function(fn) {
  walk <- function(e) {
    out <- character(0)
    head <- if (is.call(e) && is.name(e[[1]])) as.character(e[[1]]) else ""
    if (head %in% c("<-", "<<-", "for") && is.name(e[[2]])) {
      out <- as.character(e[[2]])
    }
    if (head == "function") {
      out <- names(e[[2]])
    }
    # Only calls and argument lists go deeper. An empty argument, as in
    # `x[, 1]`, is neither.
    for (i in seq_along(e)) {
      if (is.call(e[[i]]) || is.pairlist(e[[i]])) {
        out <- c(out, walk(e[[i]]))
      }
    }
    return(out)
  }
  return(unique(c(names(formals(fn)), walk(body(fn)))))
}

# Every local name of those functions and of the methods that this path runs,
# without the reserved prefix `.tte_` and without the columns of the data.
cd_masking_names <- function(own_columns) {
  methods <- c(
    TTEEnrollment$private_methods[c(
      "enroll",
      "s5_prepare_outcome",
      "s6_ipcw_pp"
    )],
    TTEEnrollment$public_methods[c("s4_prepare_for_analysis", "summary")]
  )
  fns <- c(methods, mget(CD_FUNCTIONS, envir = asNamespace("swereg")))
  out <- unique(unlist(lapply(fns, cd_local_names)))
  out <- out[!startsWith(out, ".tte_")]
  return(setdiff(out, c(own_columns, "...")))
}

# One value of each type for the added columns. A character value too, because
# a masked name can also reach `get()`.
CD_MASK_VALUES <- list(number = 99, yes = TRUE, no = FALSE, text = "z")

cd_add_columns <- function(d, cols, value) {
  d <- data.table::copy(d)
  for (nm in cols) {
    data.table::set(d, j = nm, value = value)
  }
  return(d)
}

# The names of the columns of `want` that differ in `got`, or the message when
# `got` is one.
cd_differing <- function(got, want) {
  if (is.character(got)) {
    return(got)
  }
  same <- vapply(
    names(want),
    function(nm) identical(got[[nm]], want[[nm]]),
    logical(1)
  )
  return(names(want)[!same])
}

# The enrolled panel, the analysis panel, the time-zero record, the adherence
# counts, the summary and the risk difference, as one list of columns.
cd_everything <- function(estimand, cols = character(0), value = 99) {
  trial <- TTEEnrollment$new(
    cd_add_columns(cd_data(), cols, value),
    cd_design(admin = cd_weeks()[CD_PW + 11L]),
    ratio = 4,
    seed = 4,
    extra_cols = c("isoyearweek", cols)
  )
  stopifnot(cols %in% names(trial$data))
  out <- list(
    enrolled = as.list(trial$data),
    adherence = as.list(swereg:::.tte_adherence_counts(trial))
  )
  suppressWarnings({
    trial$s2_ipw()
    trial$s3_truncate_weights(weight_cols = "ipw")
    trial$s4_prepare_for_analysis(
      outcome = "stroke",
      estimand = estimand,
      estimate_ipcw_pp_with_gam = FALSE
    )
  })
  stopifnot(cols %in% names(trial$data))
  out$panel <- as.list(trial$data)
  out$time_zero <- as.list(trial$time_zero_deviation)
  s <- trial$summary()
  out$summary <- s[names(s) != "size_mb"]
  weight <- if (estimand == "pp") "analysis_weight_pp_trunc" else "ipw_trunc"
  out$risk_difference <- as.list(
    trial$risk_difference(weight, n_boot = 20, seed = 1)
  )
  return(unlist(out, recursive = FALSE))
}

test_that("a panel column named after any local variable changes no result", {
  # `kept` and `by_cols` were local names of earlier versions, and they masked an
  # object.
  cols <- union(cd_masking_names(names(cd_data())), c("kept", "by_cols"))
  # The other names that masked an object at one time.
  expect_true(all(
    c(
      "design",
      "outcome",
      "effective_follow_up",
      "study_end_date",
      "period_width",
      "treatment_var",
      "tstart_var",
      "by_cols",
      "agg_exprs",
      "ev_cols",
      "out_cols",
      "enrolled_person_ids"
    ) %in%
      cols
  ))
  expect_gt(length(cols), 100L)
  for (estimand in c("pp", "itt")) {
    want <- cd_everything(estimand)
    for (type in names(CD_MASK_VALUES)) {
      got <- tryCatch(
        cd_everything(estimand, cols, CD_MASK_VALUES[[type]]),
        error = conditionMessage
      )
      expect_identical(
        cd_differing(got, want),
        character(0),
        info = paste(estimand, type)
      )
    }
  }
})


# ---------------------------------------------------------------------------
# 3. The rows that each censoring model fits
# ---------------------------------------------------------------------------

cd_key <- function(x) paste(x$enrollment_person_trial_id, x$tstart)

# The panel of the case data, and the `glm` fits of one row-level cause: a
# denominator and a numerator in each arm.
cd_cause_fits <- function(cause) {
  fits <- list()
  fit_model <- swereg:::.tte_ipcw_fit_model
  testthat::local_mocked_bindings(
    .tte_ipcw_fit_model = function(...) {
      fit <- fit_model(...)
      fits[[length(fits) + 1L]] <<- fit
      return(fit)
    },
    .package = "swereg"
  )
  panel <- cd_run(cd_data(), "pp")$data
  causes <- vapply(
    fits,
    function(fit) all.vars(stats::formula(fit))[1],
    character(1)
  )
  return(list(panel = panel, fits = fits[causes == cause]))
}

cd_expect_risk_set <- function(cause) {
  run <- cd_cause_fits(cause)
  panel <- run$panel
  death_rows <- cd_key(panel[event_death == 1L])
  testthat::expect_length(run$fits, 4L)
  for (fit in run$fits) {
    # `glm()` keeps the data it was given, and `y` the rows it used.
    fitted_rows <- fit$data
    this_arm <- unique(fitted_rows$exposed)
    testthat::expect_length(this_arm, 1L)
    testthat::expect_identical(
      intersect(cd_key(fitted_rows), death_rows),
      character(0),
      info = paste("the fit of", cause)
    )
    testthat::expect_identical(length(fit$y), nrow(fitted_rows))
    # The whole risk set, written out: every row of the arm that ends in
    # neither event. A lost row leaves the deviation model too.
    want <- panel[exposed == this_arm & event == 0L & event_death == 0L]
    if (cause == "censor_deviation") {
      want <- want[censor_loss == 0L]
    }
    testthat::expect_setequal(cd_key(fitted_rows), cd_key(want))
  }
  # The earlier row of a woman who dies stays in both fits of her arm.
  first_row <- cd_key(panel[id == "RECORD_END" & tstart == 0L])
  in_fit <- vapply(
    run$fits,
    function(fit) first_row %in% cd_key(fit$data),
    logical(1)
  )
  testthat::expect_identical(sum(in_fit), 2L)
  # The data hold a competing death in each arm.
  testthat::expect_setequal(panel[event_death == 1L, exposed], c(TRUE, FALSE))
  return(invisible(NULL))
}

test_that("the loss model fits no row that ends in a competing death", {
  cd_expect_risk_set("censor_loss")
})

test_that("the deviation model fits no row that ends in a competing death", {
  cd_expect_risk_set("censor_deviation")
})

test_that("the row of a competing death keeps its lagged weight", {
  panel <- cd_run(cd_data(), "pp")$data
  rows <- panel[id == "RECORD_END"][order(tstart)]
  expect_identical(rows$event_death, c(0L, 1L))
  expect_false(anyNA(rows$analysis_weight_pp_trunc))
  # COMPLETE has the same age, arm and first interval. The weight at the start
  # of the second interval is therefore the same.
  other <- panel[id == "COMPLETE"][order(tstart)]
  expect_equal(rows$ipcw_pp[2], other$ipcw_pp[2], tolerance = 1e-12)
  expect_false(isTRUE(all.equal(rows$ipcw_pp[2], rows$ipcw_pp[1])))
})


# ---------------------------------------------------------------------------
# 4. An all-cause death outcome
# ---------------------------------------------------------------------------

test_that("an all-cause death outcome leaves no competing death", {
  design <- cd_design(outcome_vars = c("stroke", "dead"))
  for (estimand in c("pp", "itt")) {
    panel <- cd_run(cd_data(), estimand, design, outcome = "dead")$data
    expect_identical(panel$event_death, rep(0L, nrow(panel)))
    # The deaths are the events, the unobserved week of death included.
    died <- panel[event == 1L, id]
    expect_true(all(
      c("DEATH", "RECORD_END", "DEATH_UNSEEN", "LAST_WEEK") %in% died
    ))
  }
  # The same enrollment, prepared for the other outcome, has them.
  panel <- cd_run(cd_data(), "itt", design, outcome = "stroke")$data
  expect_true("RECORD_END" %in% panel[event_death == 1L, id])
})


# ---------------------------------------------------------------------------
# 5. A design without `death_var`
# ---------------------------------------------------------------------------

# The results of a toy panel under a design that names no `death_var`. The
# function names no new argument, so it runs on swereg before `death_var` too.
#
# fixtures/death-var-null-0a46d75f.rds holds its return value on the code of
# commit 0a46d75f, with the input under `input`. To write it again, check that
# commit out, load it, source this function, and save
# `c(list(input = cd_data()), cd_null_results(cd_data()))`.
cd_null_results <- function(d) {
  out <- lapply(c(pp = "pp", itt = "itt"), function(estimand) {
    trial <- TTEEnrollment$new(
      data = data.table::copy(d),
      design = TTEDesign$new(
        person_id_var = "id",
        treatment_var = "exposed",
        time_treatment_var = "on_tx",
        eligible_var = "eligible",
        observed_var = list(column = "seen"),
        outcome_vars = "stroke",
        confounder_vars = "age",
        follow_up_time = 12L,
        period_width = 4L
      ),
      ratio = 4,
      seed = 4,
      extra_cols = "isoyearweek"
    )
    suppressWarnings({
      trial$s2_ipw(stabilize = TRUE)
      trial$s3_truncate_weights(weight_cols = "ipw")
      trial$s4_prepare_for_analysis(
        outcome = "stroke",
        follow_up = 12L,
        estimand = estimand,
        estimate_ipcw_pp_with_gam = FALSE
      )
    })
    weight <- if (estimand == "pp") "analysis_weight_pp_trunc" else "ipw_trunc"
    rd <- as.data.frame(trial$risk_difference(weight, n_boot = 200, seed = 1))
    panel <- trial$data
    # The two kinds of column, so that a test can compare the first with
    # identical() and the second with a tolerance.
    exact <- c(
      "enrollment_person_trial_id",
      "id",
      "exposed",
      "tstart",
      "tstop",
      "person_weeks",
      grep("^weeks_to_", names(panel), value = TRUE),
      "censor_week",
      "event",
      "censor_loss",
      "censor_deviation",
      "censor_this_period"
    )
    weights <- grep(
      "^ip[c]?w|^ps$|^analysis_weight",
      names(panel),
      value = TRUE
    )
    return(list(
      stops = as.list(panel[, setdiff(exact, "weeks_to_death"), with = FALSE]),
      weights = as.list(panel[, weights, with = FALSE]),
      risk_difference = as.list(rd[vapply(rd, is.numeric, logical(1))])
    ))
  })
  return(out)
}

# The results under `death_var = NULL`, now and at commit 0a46d75f. A column
# that a later release adds is outside the comparison.
cd_null_pair <- function(estimand, part) {
  want <- readRDS(
    testthat::test_path("fixtures", "death-var-null-0a46d75f.rds")
  )
  got <- cd_null_results(data.table::as.data.table(want$input))
  want_part <- want[[estimand]][[part]]
  return(list(
    got = got[[estimand]][[part]][names(want_part)],
    want = want_part
  ))
}

test_that("without death_var the stops are those of swereg before the key", {
  for (estimand in c("pp", "itt")) {
    x <- cd_null_pair(estimand, "stops")
    expect_identical(x$got, x$want, info = estimand)
    # The input holds losses and outcomes.
    expect_gt(sum(x$want$censor_loss), 10L)
    expect_gt(sum(x$want$event), 5L)
  }
})

test_that("without death_var the weights are those of swereg before the key", {
  for (estimand in c("pp", "itt")) {
    x <- cd_null_pair(estimand, "weights")
    expect_equal(x$got, x$want, tolerance = 1e-12, info = estimand)
    expect_true("ipw_trunc" %in% names(x$want))
    expect_identical("ipcw_pp_loss" %in% names(x$want), estimand == "pp")
  }
})

test_that("without death_var the risk difference is that of swereg before the key", {
  for (estimand in c("pp", "itt")) {
    x <- cd_null_pair(estimand, "risk_difference")
    expect_equal(x$got, x$want, tolerance = 1e-12, info = estimand)
    expect_false(all(is.na(x$want$rd_lo)))
  }
})

test_that("without death_var a death is loss, and the count of deaths is unknown", {
  trial <- cd_run(cd_data(), "itt", cd_design(death_var = NULL))
  expect_identical(cd_stop(trial, "RECORD_END")$cause, "loss")
  expect_identical(cd_stop(trial, "DEATH")$cause, "complete")
  expect_identical(sum(trial$data$event_death), 0L)
  # Unknown is not zero.
  expect_identical(
    trial$summary()$n_competing_deaths_intervention,
    NA_integer_
  )
})

test_that("in data without a death the key changes nothing", {
  living <- cd_data(cd_cases()["COMPLETE"])
  for (estimand in c("pp", "itt")) {
    with_key <- cd_run(living, estimand)$data
    without <- cd_run(living, estimand, cd_design(death_var = NULL))$data
    # `enroll()` writes `weeks_to_death` only with the key, so the position of
    # that one column differs.
    expect_setequal(names(without), names(with_key))
    expect_identical(without[, names(with_key), with = FALSE], with_key)
  }
})


# ---------------------------------------------------------------------------
# 6. A panel without the weekly boundary
# ---------------------------------------------------------------------------

test_that("a panel built outside enroll() reads the death of each interval", {
  # Three rows of 4 weeks. DIED has the death in the second row, and BOTH has
  # the outcome in the same row.
  panel <- data.table::CJ(
    id = c("DIED", "BOTH", "WHOLE", "OTHER"),
    tstart = c(0L, 4L, 8L)
  )
  panel[, enrollment_person_trial_id := paste0(id, ".1")]
  panel[, tstop := tstart + 4L]
  panel[, exposed := id %in% c("DIED", "WHOLE")]
  panel[, on_tx := exposed]
  panel[, age := 50]
  panel[, stroke := id == "BOTH" & tstart == 4L]
  panel[, dead := id %in% c("DIED", "BOTH") & tstart == 4L]
  prepare <- function(d, estimand = "itt") {
    trial <- TTEEnrollment$new(d, cd_design(observed_var = NULL))
    data.table::set(trial$data, j = "ipw", value = 1)
    trial$s4_prepare_for_analysis(
      outcome = "stroke",
      estimand = estimand,
      estimate_ipcw_pp_with_gam = FALSE
    )
    return(trial)
  }
  trial <- prepare(data.table::copy(panel))
  expect_identical(
    cd_stop(trial, "DIED"),
    list(stop = 8L, cause = "death", person_weeks = 8L)
  )
  expect_identical(cd_stop(trial, "BOTH")$cause, "outcome")
  expect_identical(cd_stop(trial, "WHOLE")$cause, "complete")

  # A panel in which nobody dies gives no warning and no competing death.
  alive <- data.table::copy(panel)[, dead := FALSE]
  expect_no_warning(nobody <- prepare(alive))
  expect_identical(sum(nobody$data$event_death), 0L)

  # The same panel with a column for every local name. OTHER leaves her arm in
  # the second row, so the per-protocol read of the interval runs too.
  panel[id == "OTHER" & tstart >= 4L, on_tx := TRUE]
  cols <- union(cd_masking_names(c(names(panel), "ipw")), "kept")
  for (estimand in c("pp", "itt")) {
    plain <- as.list(prepare(data.table::copy(panel), estimand)$data)
    expect_identical(sum(plain$event_death), 1L)
    expect_identical(sum(plain$censor_deviation), as.integer(estimand == "pp"))
    for (type in names(CD_MASK_VALUES)) {
      masked <- cd_add_columns(panel, cols, CD_MASK_VALUES[[type]])
      got <- tryCatch(
        as.list(prepare(masked, estimand)$data),
        error = conditionMessage
      )
      expect_identical(
        cd_differing(got, plain),
        character(0),
        info = paste(estimand, type)
      )
    }
  }

  # A panel that holds neither the boundary nor the column stops. swereg
  # MUST NOT read it as a panel without deaths.
  expect_error(
    prepare(panel[, !"dead"]),
    "The design names the death column 'dead'",
    fixed = TRUE
  )
})

test_that("a design without observed_var places the death by interval", {
  design <- cd_design(observed_var = NULL)
  d <- data.table::rbindlist(list(
    cd_person("RECORD_END", death_fu = 6L, last_fu = 6L),
    cd_person("SAME_INTERVAL", outcome_fu = 5L, death_fu = 6L, last_fu = 6L),
    cd_fillers()
  ))
  trial <- cd_run(d, "itt", design)
  # The interval [4, 8) holds the death, so the stop is 8.
  expect_identical(
    cd_stop(trial, "RECORD_END"),
    list(stop = 8L, cause = "death", person_weeks = 8L)
  )
  expect_identical(cd_stop(trial, "SAME_INTERVAL")$cause, "outcome")
})

cd_enroll_error <- function(edit) {
  d <- edit(cd_data(cd_cases()["COMPLETE"]))
  return(tryCatch(
    {
      TTEEnrollment$new(d, cd_design(), ratio = 4, seed = 4)
      "enroll() did not stop"
    },
    error = function(e) conditionMessage(e)
  ))
}

test_that("enroll() stops when the death column is absent", {
  expect_identical(
    cd_enroll_error(function(d) d[, !"dead"]),
    paste(
      "Enrollment cannot read death: death_var column 'dead' not found in",
      "skeleton."
    )
  )
})

test_that("enroll() stops when the death column is not logical", {
  expect_identical(
    cd_enroll_error(function(d) d[, dead := as.integer(dead)]),
    paste(
      "Enrollment cannot read death: death_var column 'dead' must be logical,",
      "and it is integer."
    )
  )
})

test_that("enroll() stops on a missing value in the death column", {
  expect_match(
    cd_enroll_error(function(d) d[1L, dead := NA]),
    "death_var column 'dead' holds a missing value in 1 weekly row",
    fixed = TRUE
  )
})


# ---------------------------------------------------------------------------
# 7. The summary, the adherence counts and a plan
# ---------------------------------------------------------------------------

test_that("the summary counts the competing deaths and the losses of each arm", {
  trial <- cd_run(cd_data(), "itt")
  s <- trial$summary()
  # Intervention, from `cd_cases()`: DEATH, RECORD_END, DEVIATION_SAME,
  # DEVIATION_BEFORE, DEVIATION_AFTER, DEATH_UNSEEN, DEATH_UNSEEN_OPENS,
  # FIRST_WEEK, LAST_WEEK.
  expect_identical(s$n_competing_deaths_intervention, 9L)
  # RECORD_END_C.
  expect_identical(s$n_competing_deaths_comparator, 1L)
  # GAP_THEN_DEATH, GAP_TO_DEATH, EMIGRATED and 4 of the 24 fillers.
  expect_identical(s$n_losses_intervention, 7L)
  # 6 of the 36 fillers.
  expect_identical(s$n_losses_comparator, 6L)
  expect_output(
    trial$summary(pretty = TRUE),
    "9 \\+ 1 competing deaths \\(intervention \\+ comparator\\), 7 \\+ 6 losses"
  )
})

test_that("a dead woman is not counted as observed in the adherence table", {
  # DEATH keeps rows after her death, so only the death stops her.
  trial <- TTEEnrollment$new(
    data = cd_data(cd_cases()[c("DEATH", "COMPLETE")]),
    design = cd_design(),
    ratio = 4,
    seed = 4,
    extra_cols = "isoyearweek"
  )
  counts <- swereg:::.tte_adherence_counts(trial)
  at <- function(w) counts[arm == "intervention" & week == w, n_observed]
  # 26 intervention women: 24 fillers and two cases. The 4 fillers who are
  # lost leave after week 7. DEATH is counted to week 6.
  expect_identical(at(6L), 26L)
  expect_identical(at(7L), 25L)
  expect_identical(at(8L), 21L)
})

test_that("a plan from a spec file counts the deaths of each arm in s3", {
  skip_if_not_installed("yaml")
  skip_if_not_installed("qs2")
  skip_if_not_installed("batchit")
  skip_if_not_installed("survey")
  skip_if_not_installed("mgcv")

  sk <- ttm_skeleton("A", n_persons = 600L, seed = 11L)
  weeks <- sort(unique(sk$isoyearweek))
  sk[, wk := match(isoyearweek, weeks)]
  # Every 5th person dies in a week that depends on the id, and every 7th
  # emigrates. The skeleton keeps the week of death and removes the later ones.
  exit <- data.table::data.table(id = seq_len(600L))
  exit[, last := 30L + (id * 37L) %% (length(weeks) - 30L)]
  exit[,
    how := data.table::fcase(
      id %% 5L == 0L , "death"      ,
      id %% 7L == 0L , "emigration" ,
      default = "none"
    )
  ]
  sk[exit, `:=`(last = i.last, how = i.how), on = "id"]
  sk[, rd_death_any_cause := how == "death" & wk == last]
  sk <- sk[how == "none" | wk <= last]
  truth <- sk[, list(id, wk, osd_a, rd_death_any_cause)]
  sk[, c("wk", "last", "how") := NULL]
  data.table::setkey(sk, id, isoyearweek)

  root <- withr::local_tempdir()
  dirs <- file.path(root, c("spec", "tteplan", "results", "meta"))
  for (dd in dirs) {
    dir.create(dd)
  }
  skel_path <- file.path(dirs[2], "skel_a.qs2")
  qs2::qs_save(sk, skel_path)
  ttm_write_spec(
    file.path(dirs[1], "spec_v001.yaml"),
    "cdplan",
    "rd_age_continuous",
    admin = max(weeks)
  )
  plan <- suppressMessages(swereg::tteplan_from_spec_and_registrystudy(
    study = list(skeleton_files = skel_path, data_meta_dir = dirs[4]),
    candidate_dir_spec = dirs[1],
    candidate_dir_tteplan = dirs[2],
    candidate_dir_results = dirs[3],
    spec_version = "v001",
    check_skeletons = FALSE
  ))
  expect_identical(
    plan$enrollment_spec(1L)$design$death_var,
    "rd_death_any_cause"
  )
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

  # The expected stops, from the skeleton and the enrolled person-trials
  # alone. Nobody in this fixture changes treatment, so a person-trial stops
  # at the first of: the outcome, the last row, week 52 and the last week.
  raw <- swereg::qs2_read(file.path(plan$dir_tteplan, plan$ett$file_raw[1]))
  entry <- raw$data[tstart == 0]
  calendar <- cstime::dates_by_isoyearweek$isoyearweek
  zero <- match(
    calendar[(entry$enrollment_period_id + 1L) * 4L + 1L],
    weeks
  )
  why <- vapply(
    seq_len(nrow(entry)),
    function(i) {
      rows <- truth[id == entry$id[i] & wk >= zero[i] & wk < zero[i] + 52L]
      first_event <- which(rows$osd_a == 1L)
      if (length(first_event) > 0L) {
        return("outcome")
      }
      if (any(rows$rd_death_any_cause)) {
        return("death")
      }
      ended <- max(rows$wk)
      if (ended < min(zero[i] + 51L, length(weeks))) {
        return("loss")
      }
      return("complete")
    },
    character(1)
  )
  arm <- entry[[raw$design$treatment_var]]
  s <- plan$results_ett[[plan$ett$ett_id[1]]]$summary
  expect_gt(sum(why == "death" & arm), 5L)
  expect_gt(sum(why == "death" & !arm), 5L)
  expect_identical(
    s$n_competing_deaths_intervention,
    sum(why == "death" & arm)
  )
  expect_identical(
    s$n_competing_deaths_comparator,
    sum(why == "death" & !arm)
  )
  expect_identical(s$n_losses_intervention, sum(why == "loss" & arm))
  expect_identical(s$n_losses_comparator, sum(why == "loss" & !arm))
  expect_identical(s$n_events, sum(why == "outcome"))
})


# ---------------------------------------------------------------------------
# 8. The indicators of every row
# ---------------------------------------------------------------------------

test_that("one row of a person-trial stops it, and one cause stops that row", {
  # Last in the file, so that no test above depends on it.
  for (estimand in c("pp", "itt")) {
    panel <- data.table::copy(cd_run(cd_data(), estimand)$data)
    n_flags <- rowSums(as.matrix(panel[, CD_FLAGS, with = FALSE]))
    expect_lte(max(n_flags), 1L)
    is_last <- !duplicated(panel$enrollment_person_trial_id, fromLast = TRUE)
    expect_identical(sum(n_flags[!is_last]), 0)
    expect_identical(
      panel$censor_this_period,
      panel$censor_loss + panel$censor_deviation
    )
  }
})
