# The weekly panel of clone-censor-weight: one row for each week of each
# person-trial, before any clone. The weight models are fitted on it.

#' Build the weekly panel of clone-censor-weight
#'
#' `enroll()` removes the weeks before time zero and stores the follow-up in
#' intervals. The weight models need every week from the start of treatment, so
#' this function reads the person-weeks again.
#'
#' @section Definitions:
#' Follow-up week 0 is time zero. The start week is the first eligible treated
#' week of the enrollment period. It is not the recruiting week, which can be an
#' earlier untreated week. `lead` is the number of weeks from the start week to
#' time zero. The first course ends in the first week after the start week that
#' does not hold `TRUE` in `design$time_treatment_var`. Before time zero, a week
#' without observation ends it too. `course` is its length in weeks.
#'
#' @section The rows:
#' The row of week k holds, in this order: the loss at the start of week k, the
#' treatment decision that sets week k, and the outcome or death in week k. The
#' confounders and `state` describe week k - 1, because the loss and the decision
#' depend on them. The rows of a starter begin one week after her start week.
#' Those of a comparator begin at time zero.
#'
#' The last row holds the outcome, the death, the loss, the end of follow-up or
#' the week in which the woman leaves all arms. A comparator leaves in the first
#' week that does not hold `FALSE`. A starter leaves when her first course
#' ends before the smallest minimum. An outcome in that week does not count.
#' A starter who stops later stays, and an arm with a longer minimum MUST drop
#' her rows from the row with `deviates == 1`.
#'
#' A missing confounder takes the last value of the person-trial, from the
#' recruiting week on. Without one it takes the entry value of the enrollment,
#' which s1 can impute. The per-protocol analysis uses the same order.
#'
#' @param enrollment An enrolled [TTEEnrollment], before
#'   `$s4_prepare_for_analysis()`. Its design MUST have `observed_var` and
#'   `time_treatment_var`, and both tolerances MUST be 0.
#' @param person_weeks The person-week data that was enrolled.
#' @param outcome Character(1), one of `design$outcome_vars`.
#' @param min_weeks Integer vector, the minimum duration of each arm in weeks.
#' @return A list with `trials`, `weeks`, the sorted `min_weeks`, and the
#'   `period_width` and `person_id_var` of the design. The first two are
#'   data.tables. `trials` has one row for each person-trial:
#'   the identifiers, `starter`, `zero_week` (the calendar week of time zero, as
#'   in `.tte_week_index0()`), `planned_end` (the weeks of follow-up that the
#'   design and the administrative end allow), `lead`, `course` and, after `$s2_ipw()`,
#'   the treatment weight `ipw`. `course` is `NA` for a comparator, and when no
#'   end was seen in the rows of `weeks`.
#'
#'   `weeks` has the columns `trial` (the row number in `trials`), `week`,
#'   `calendar_week`, `treated_week` (the treated week before the decision, 1 for
#'   the start week), `state`, `loss`, `deviates`, `outcome`, `death` and the
#'   confounders. The four indicators are `NA` in a row where the woman is not at
#'   risk of them. `deviates` is 1 when a starter ends her first course and when a
#'   comparator leaves. A person-trial without follow-up has no rows.
#' @noRd
.tte_ccw_panel <- function(enrollment, person_weeks, outcome, min_weeks) {
  design <- enrollment$design
  .tte_ccw_check(enrollment, outcome)
  trials <- .tte_ccw_trials(enrollment$data, design, outcome)
  person <- unique(trials$person)
  records <- .tte_ccw_records(person_weeks, design, person)
  at <- match(trials$person, person)
  starts <- .tte_ccw_starts(trials, records, at)
  trials[, `:=`(lead = zero_week - starts$start, course = starts$course)]

  # The week in which a woman deviates, and the last week of her rows.
  stop_week <- trials$first_deviation
  is_starter <- trials$starter
  stop_week[is_starter] <- (trials$course - trials$lead)[is_starter]
  leaves <- !is_starter | (trials$course < min(min_weeks)) %in% TRUE
  last <- pmin(
    trials$planned_end - 1L,
    trials$event_stop - 1L,
    trials$death_stop - 1L,
    trials$lost_week,
    data.table::fifelse(leaves, stop_week, NA_integer_),
    na.rm = TRUE
  )
  first <- data.table::fifelse(is_starter, 1L - trials$lead, 0L)
  no_follow_up <- trials$planned_end <= 0L | (trials$lost_week == 0L) %in% TRUE
  n <- data.table::fifelse(no_follow_up, 0L, last - first + 1L)

  weeks <- data.table::data.table(
    trial = rep.int(seq_len(nrow(trials)), n),
    week = sequence(n, from = first)
  )
  i <- weeks$trial
  k <- weeks$week
  calendar_week <- trials$zero_week[i] + k
  # The last record at or before week k - 1.
  before <- records[
    list(at[i], calendar_week - 1L),
    on = c("person", "week"),
    roll = TRUE,
    which = TRUE
  ]
  treated_before <- records$treated[before] &
    records$week[before] == calendar_week - 1L
  first_course <- is.na(stop_week[i]) | k <= stop_week[i]
  state <- data.table::fcase(
    !is_starter[i] , NA_integer_ ,
    first_course   , 1L          ,
    treated_before , 3L          ,
    default = 2L
  )
  lost <- (k == trials$lost_week[i]) %in% TRUE
  deviates <- (k == stop_week[i]) %in% TRUE
  gone <- lost | k < 0L | (deviates & leaves[i])
  is_event <- (k == trials$event_stop[i] - 1L) %in% TRUE
  is_death <- (k == trials$death_stop[i] - 1L) %in% TRUE & !is_event
  weeks[, `:=`(
    calendar_week = calendar_week,
    treated_week = k + trials$lead[i],
    state = factor(state, 1:3, c("first course", "off", "restarted")),
    loss = data.table::fifelse(k > 0L, as.integer(lost), NA_integer_),
    deviates = data.table::fifelse(
      first_course & !lost,
      as.integer(deviates),
      NA_integer_
    ),
    outcome = data.table::fifelse(gone, NA_integer_, as.integer(is_event)),
    death = data.table::fifelse(gone, NA_integer_, as.integer(is_death))
  )]
  for (v in design$confounder_vars) {
    value <- person_weeks[[v]][records$row]
    from <- before
    if (anyNA(value)) {
      # The last record with a value, not before the recruiting record.
      known <- seq_along(value)
      known[is.na(value)] <- NA_integer_
      from <- data.table::nafill(known, type = "locf")[before]
      from[from < starts$recruit[i]] <- NA_integer_
    }
    value <- value[from]
    entry <- trials[[.tte_entry_col(v)]]
    if (!is.null(entry)) {
      no_value <- which(is.na(value))
      value[no_value] <- entry[i[no_value]]
    }
    data.table::set(weeks, j = v, value = value)
  }

  # A course that ends after the last row was not seen to end.
  seen <- !no_follow_up &
    stop_week <= last &
    !(stop_week == trials$lost_week) %in% TRUE
  trials[!(seen %in% TRUE) | !starter, course := NA_integer_]
  keep <- c(design$id_var, "person", "enrollment_period_id", "starter")
  keep <- c(keep, "zero_week", "planned_end", "lead", "course", "ipw")
  trials <- trials[, intersect(keep, names(trials)), with = FALSE]
  data.table::setnames(trials, "person", design$person_id_var)
  return(list(
    trials = trials[],
    weeks = weeks[],
    min_weeks = sort(as.integer(min_weeks)),
    period_width = design$period_width,
    person_id_var = design$person_id_var
  ))
}

# The columns of `weeks`, and `treated_week_level` of the stopping model. No
# confounder can have one of these names.
.TTE_CCW_WEEK_COLS <- c(
  "trial",
  "week",
  "calendar_week",
  "treated_week",
  "treated_week_level",
  "state",
  "loss",
  "deviates",
  "outcome",
  "death"
)

# The enrollment that the panel needs. A tolerance would move the end of the
# first course, and the method has no rule for it.
.tte_ccw_check <- function(enrollment, outcome) {
  design <- enrollment$design
  problem <- c(
    if (enrollment$enrollment_stage != "enrolled") {
      "the enrollment has another stage than \"enrolled\""
    },
    if (is.null(design$observed_var)) "the design has no `observed_var`",
    if (is.null(design$time_treatment_var)) {
      "the design has no `time_treatment_var`"
    },
    if (
      design$intervention_tolerance_weeks > 0L ||
        design$comparator_tolerance_weeks > 0L
    ) {
      "a tolerance is above 0"
    },
    if (any(design$confounder_vars %in% .TTE_CCW_WEEK_COLS)) {
      paste0(
        "a confounder has a reserved name (",
        paste(.TTE_CCW_WEEK_COLS, collapse = ", "),
        ")"
      )
    },
    if (!outcome %in% design$outcome_vars) {
      paste0("the design has no outcome `", outcome, "`")
    }
  )
  if (length(problem) > 0L) {
    stop(
      "Clone-censor-weight cannot use this enrollment: ",
      paste(problem, collapse = "; "),
      ".",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# One row for each person-trial, with the boundaries that `enroll()` wrote. Each
# counts weeks from time zero. The three `_stop` and `_end` columns are exclusive.
.tte_ccw_trials <- function(panel, design, outcome) {
  x <- unique(panel, by = design$id_var)
  zero_week <- as.integer((x$enrollment_period_id + 1L) * design$period_width)
  admin_end <- if (is.null(design$admin_censor_isoyearweek)) {
    NA_integer_
  } else {
    .tte_week_index0(design$admin_censor_isoyearweek) + 1L - zero_week
  }
  trials <- data.table::data.table(
    person = x[[design$person_id_var]],
    enrollment_period_id = x$enrollment_period_id,
    starter = x[[design$treatment_var]],
    zero_week = zero_week,
    planned_end = pmin(design$follow_up_time, admin_end, na.rm = TRUE),
    event_stop = x[[paste0("weeks_to_event_", outcome)]],
    death_stop = if (is.null(design$death_var)) {
      NA_integer_
    } else {
      x$weeks_to_death
    },
    lost_week = pmin(
      x$weeks_to_record_end,
      x$weeks_to_observation_gap,
      na.rm = TRUE
    ),
    first_deviation = x$weeks_to_protocol_deviation
  )
  own <- c(design$id_var, .tte_entry_col(design$confounder_vars), "ipw")
  for (col in intersect(own, names(x))) {
    data.table::set(trials, j = col, value = x[[col]])
  }
  return(trials)
}

# The weekly records of the enrolled persons, one for each person and week,
# sorted. `row` is the row of `person_weeks`, and `person` the position in
# `person_ids`. `next_off` is the first later week that does not continue a course.
.tte_ccw_records <- function(person_weeks, design, person_ids) {
  person <- match(person_weeks[[design$person_id_var]], person_ids)
  week <- .tte_week_index0(person_weeks$isoyearweek)
  rows <- which(!is.na(person) & !is.na(week))
  # `order()` is stable, so the first of two records of one week stays first.
  rows <- rows[order(person[rows], week[rows], method = "radix")]
  repeated <- duplicated(data.table::data.table(person[rows], week[rows]))
  rows <- rows[!repeated]
  column <- function(name) return(person_weeks[[name]][rows])

  observed_col <- .tte_observed_column(design$observed_var)
  observed <- if (is.null(observed_col)) {
    rep(TRUE, length(rows))
  } else {
    .tte_is_true(column(observed_col))
  }
  # `enroll()` dates the recruitment by `treatment_var`. A plan names a column
  # there that the person-weeks lack, and s1a then reads the weekly treatment.
  recruit_col <- if (design$treatment_var %in% names(person_weeks)) {
    design$treatment_var
  } else {
    design$time_treatment_var
  }
  records <- data.table::data.table(
    row = rows,
    person = person[rows],
    week = week[rows],
    period_id = week[rows] %/% design$period_width,
    observed = observed,
    in_arm = !is.na(column(recruit_col)),
    treated = observed & .tte_is_true(column(design$time_treatment_var)),
    eligible = if (is.null(design$eligible_var)) {
      TRUE
    } else {
      .tte_is_true(column(design$eligible_var))
    }
  )
  # The treatment in a week of death without observation is not known. As in the
  # per-protocol analysis, that week is no deviation.
  continues <- records$treated
  if (!is.null(design$death_var)) {
    continues <- continues |
      (!observed & .tte_is_true(column(design$death_var)))
  }

  n <- nrow(records)
  has_next <- c(
    records$person[-1L] == records$person[-n] &
      records$week[-1L] == records$week[-n] + 1L,
    FALSE
  )
  goes_on <- has_next & c(continues[-1L], FALSE)
  next_off <- records$week + 1L
  next_off[goes_on] <- NA_integer_
  # The last record of a person never goes on, so no value crosses persons.
  next_off <- data.table::nafill(next_off, type = "nocb")
  data.table::set(records, j = "next_off", value = next_off)
  data.table::setkeyv(records, c("person", "week"))
  return(records)
}

# The record of the recruiting week, the start week and the length of the first
# course of each person-trial. It stops when a start is not known: the engine
# cannot date a course that was running when the record began.
.tte_ccw_starts <- function(trials, records, at) {
  first_row <- function(rows) {
    first <- unique(
      records[rows, list(person, period_id, record = rows)],
      by = c("person", "period_id")
    )
    return(first[
      list(at, trials$enrollment_period_id),
      on = c("person", "period_id"),
      record
    ])
  }
  recruit <- first_row(which(records$eligible & records$in_arm))
  start <- first_row(which(records$eligible & records$treated))
  start[!trials$starter] <- NA_integer_

  s <- start[trials$starter]
  prior <- records[
    list(records$person[s], records$week[s] - 1L),
    on = c("person", "week"),
    which = TRUE
  ]
  n_no_start <- sum(is.na(s))
  n_unobserved <- sum(!is.na(s) & !records$observed[prior] %in% TRUE)
  n_treated <- sum(records$treated[prior] %in% TRUE)
  if (n_no_start + n_unobserved + n_treated > 0L) {
    stop(
      "Clone-censor-weight needs a known start of treatment. Of ",
      length(s),
      " person-trials that start treatment, ",
      n_treated,
      " were treated in the week before the start, ",
      n_unobserved,
      " were not observed in that week, and ",
      n_no_start,
      " have no eligible treated week in the enrollment period.",
      call. = FALSE
    )
  }
  return(list(
    recruit = recruit,
    start = records$week[start],
    course = records$next_off[start] - records$week[start]
  ))
}
