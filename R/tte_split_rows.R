# =============================================================================
# Rows that end where a confounder changes
# =============================================================================
# `enroll()` turns the person-weeks into one row for each follow-up interval,
# and it ends a row early where a confounder changes. A row `[a, b)` then holds
# the values of each of its weeks a to b - 1. A decision at the start of week b is
# therefore modelled with the values up to week b - 1.
#
# A missing weekly value counts as the last observed value of the same person,
# from the recruiting week on. So a change from observed to missing ends no row.
# The panel keeps the missing value of the first week of a row, and
# `$s1b_fill_followup_confounders()` replaces it with that last observed value. The
# fill needs the recruiting-week columns. A panel without them holds the last
# observed value from the start.
#
# A week without a record counts as a missing weekly value. An interval can open
# with such weeks, and its first record can hold another value than the last
# observed one. The weeks before that record then get a row of their own.
#
# With `observed_var`, follow-up stops at the first week without a record.
# Without it, an interval that has no record between time zero and the last record
# of the person gets a row, by the same rule. So each row stands for the calendar
# weeks that `tstart` and `tstop` count from time zero.
#
# A person-week can have more than one record. Only the first one gives a value.
#
# A person can be in many person-trials, so the rows are cut once for each
# person, and the person-trials share them. One kind of person-trial needs its
# own rows: it lacks a value in its recruiting week, and the person has an
# earlier value. That value is from before the recruiting week, so the
# person-trial does not carry it forward.
# =============================================================================

#' The weekly rows of each person, with the last observed value of each week
#'
#' @param data The person-weeks, sorted by `person_id_col`, `period_id` and
#'   `isoyearweek`.
#' @param person_id_col Character, the person identifier column.
#' @param confounder_vars Character vector of confounder names.
#' @return A list. `n` is the number of rows. `opens` is `TRUE` on the first row
#'   of a person and calendar period. `person` is the person of each row.
#'   `person_first` is the first row of the
#'   person of each row. `week` is the 0-based week. `carry` holds one element
#'   for each confounder that `data` has: the row that each row takes its value
#'   from, `NA` for none. A record that repeats a week gives no value, so it takes
#'   the value of the first record of its week. The element is `NULL` when each
#'   row takes its own value.
#' @noRd
.tte_weekly_carry <- function(data, person_id_col, confounder_vars) {
  n <- nrow(data)
  person <- data[[person_id_col]]
  period <- data[["period_id"]]
  row <- seq_len(n)
  # A row without a calendar period is an annual row, and no trial reads it. It
  # sorts before the weekly rows of its person, and it gives them no value.
  has_week <- !is.na(period)
  before <- row[-n]
  after <- row[-1L]
  new_person <- c(
    TRUE,
    person[after] != person[before] | has_week[after] != has_week[before]
  )[row]
  opens <- new_person
  if (n > 1L) {
    opens[after] <- opens[after] | (period[after] != period[before]) %in% TRUE
  }
  person_first <- cummax(ifelse(new_person, row, 0L))
  week <- .tte_week_index0(data[["isoyearweek"]])
  repeated <- !opens & c(FALSE, (week[after] == week[before]) %in% TRUE)[row]
  any_repeated <- any(repeated)

  vars <- intersect(confounder_vars, names(data))
  carry <- lapply(stats::setNames(nm = vars), function(v) {
    no_value <- is.na(data[[v]])
    if (any_repeated) {
      no_value <- no_value | repeated
    }
    if (!any(no_value)) {
      return(NULL)
    }
    from <- row
    from[no_value] <- NA_integer_
    from <- data.table::nafill(from, type = "locf")
    from[from < person_first] <- NA_integer_
    return(from)
  })
  return(list(
    n = n,
    opens = opens,
    person = person,
    person_first = person_first,
    week = week,
    carry = carry
  ))
}

#' The row that gives the value of a confounder in some rows
#'
#' @param weekly The return of `.tte_weekly_carry()`.
#' @param v Character(1), the confounder.
#' @param at Integer, row numbers, `NA` for none.
#' @return Integer, one row number for each of `at`, `NA` for no value.
#' @noRd
.tte_value_row <- function(weekly, v, at) {
  from <- weekly$carry[[v]]
  return(if (is.null(from)) at else from[at])
}

#' Where the value of a confounder differs between two sets of rows
#'
#' @param value The values of the confounder.
#' @param now,then Integer, the rows that give the two values, `NA` for no value.
#' @return Logical. No value differs from each value, and not from no value.
#' @noRd
.tte_value_differs <- function(value, now, then) {
  now <- value[now]
  then <- value[then]
  differs <- now != then
  unknown <- which(is.na(differs))
  differs[unknown] <- is.na(now[unknown]) != is.na(then[unknown])
  return(differs)
}

#' Cut the weeks of each person into rows
#'
#' @param data The person-weeks that `weekly` describes.
#' @param weekly The return of `.tte_weekly_carry()`.
#' @param period_width Integer, the weeks of a calendar period.
#' @return A list. `segment` is the number of the cut row of each week-row.
#'   `start` holds the first week-row of each cut row, and `from` its week within
#'   the interval. `late` holds the numbers of the cut rows that need a row before
#'   them: the interval opens with weeks without a record, and a confounder had
#'   another value before them. `cuts` holds, for each confounder, the numbers of
#'   the cut rows that its change opens.
#' @noRd
.tte_cut_weeks <- function(data, weekly, period_width) {
  opens <- weekly$opens
  inside <- which(!opens)
  # The first record of an interval, when it is not in the first week of it.
  offset <- weekly$week - data[["period_id"]] * as.integer(period_width)
  first <- which(opens & offset > 0L)
  previous <- first - 1L
  previous[weekly$person_first[first] == first] <- NA_integer_
  changes <- lapply(names(weekly$carry), function(v) {
    value <- data[[v]]
    source <- function(at) .tte_value_row(weekly, v, at)
    within <- .tte_value_differs(value, source(inside), source(inside - 1L))
    across <- .tte_value_differs(value, source(first), source(previous))
    return(list(inside = inside[which(within)], late = first[which(across)]))
  })
  for (change in changes) {
    opens[change$inside] <- TRUE
  }
  segment <- cumsum(opens)
  start <- which(opens)
  late <- sort(unique(unlist(lapply(changes, `[[`, "late"))))
  from <- as.integer(offset[start])
  from[weekly$opens[start] & !start %in% late] <- 0L
  return(list(
    segment = segment,
    start = start,
    from = from,
    late = segment[late],
    cuts = stats::setNames(
      lapply(changes, function(change) segment[c(change$inside, change$late)]),
      names(weekly$carry)
    )
  ))
}

#' Collapse the weeks of each cut row
#'
#' @param data The person-weeks, sorted as `.tte_weekly_carry()` needs.
#' @param weekly The return of `.tte_weekly_carry()`.
#' @param person_id_col Character, the person identifier column.
#' @param agg_exprs A named list of expressions, one for each column.
#' @param period_width Integer, the weeks of a calendar period.
#' @param mark_cols Character, the columns of `agg_exprs` that mark a week, such
#'   as an outcome.
#' @param fill_absent Logical. `TRUE` adds a row for each interval without a
#'   record between two records of a person.
#' @param write_carried Logical. `TRUE` writes the last observed value into a row
#'   whose first record is missing. `FALSE` keeps the missing value, and
#'   `$s1b_fill_followup_confounders()` writes the last observed one.
#' @return A list. `rows` has one row for each cut row, and the rows without a
#'   record that `.tte_place_rows()` adds. Its columns are
#'   `.tte_person_id`, `period_id`, those of `agg_exprs`, `.tte_wk_from`,
#'   `.tte_wk_to` and `.tte_cut_row`. The two weeks are the first and the
#'   exclusive last week within the interval, and `.tte_cut_row` is the number of
#'   the row. `cuts` is that of `.tte_cut_weeks()`, with these numbers.
#' @noRd
.tte_collapse_weeks <- function(
  data,
  weekly,
  person_id_col,
  agg_exprs,
  period_width,
  mark_cols = character(0),
  fill_absent = FALSE,
  write_carried = FALSE
) {
  cut <- .tte_cut_weeks(data, weekly, period_width)
  # The columns are not copied, and `data` does not change.
  read <- intersect(c("isoyearweek", names(agg_exprs)), names(data))
  weeks <- lapply(stats::setNames(nm = read), function(v) data[[v]])
  weeks[[".tte_segment"]] <- cut$segment
  data.table::setDT(weeks)
  .tte_agg <- as.call(c(quote(list), agg_exprs))
  rows <- weeks[, eval(.tte_agg), by = ".tte_segment"]
  data.table::set(rows, j = ".tte_segment", value = NULL)
  # `names()` shares memory with the table, and `set()` below would change it.
  columns <- data.table::copy(names(rows))

  place <- .tte_place_rows(data, weekly, cut, period_width, fill_absent)
  .tte_take <- place$take
  rows <- rows[.tte_take]
  # A row without a record takes the last observed values, and it marks no week.
  # Without `observed_var`, its other columns are those of the last record before
  # it. The ISO week of the weeks before a first record stays that of the record:
  # the administrative end counts from it.
  at <- which(place$kind != "record")
  if (length(at) > 0L) {
    for (v in if (fill_absent) setdiff(columns, "isoyearweek")) {
      value <- data[[v]][place$previous[at]]
      data.table::set(rows, i = at, j = v, value = value)
    }
    for (v in intersect(mark_cols, columns)) {
      data.table::set(rows, i = at, j = v, value = 0L)
    }
  }
  # The week-row that gives the confounders of each row: its own first record, or
  # the last record before it.
  gives <- place$previous
  record <- which(place$kind == "record")
  gives[record] <- place$source[record]
  carried <- if (write_carried) seq_along(gives) else at
  for (v in intersect(names(weekly$carry), columns)) {
    value <- data[[v]][.tte_value_row(weekly, v, gives[carried])]
    data.table::set(rows, i = carried, j = v, value = value)
  }
  at <- which(place$kind == "interval")
  if (length(at) > 0L && "isoyearweek" %in% columns) {
    week <- place$period[at] * as.integer(period_width)
    value <- cstime::dates_by_isoyearweek$isoyearweek[week + 1L]
    data.table::set(rows, i = at, j = "isoyearweek", value = value)
  }
  # A cut row ends where the next one of the same interval starts.
  from <- place$from
  to <- rep(as.integer(period_width), length(from))
  inner <- which(from > 0L)
  to[inner - 1L] <- from[inner]

  data.table::set(rows, j = ".tte_person_id", value = place$person)
  data.table::set(rows, j = "period_id", value = place$period)
  data.table::set(rows, j = ".tte_wk_from", value = from)
  data.table::set(rows, j = ".tte_wk_to", value = to)
  data.table::set(rows, j = ".tte_cut_row", value = seq_along(from))
  data.table::setcolorder(rows, c(".tte_person_id", "period_id", columns))
  number <- which(place$kind == "record")
  return(list(rows = rows, cuts = lapply(cut$cuts, function(k) number[k])))
}

#' Put the cut rows and the rows without a record in order
#'
#' Two kinds of row have no record. A row of kind `"weeks"` covers the weeks
#' before the first record of an interval, for each cut row in `cut$late`. A row
#' of kind `"interval"` covers a whole interval between two records of a person.
#'
#' @param data,weekly,period_width,fill_absent As for `.tte_collapse_weeks()`.
#' @param cut The return of `.tte_cut_weeks()`.
#' @return A list with one element for each row, in order. `take` is the number of
#'   the cut row that it copies: its own, the one after the weeks, or the one
#'   before the interval. `kind` is `"record"`, `"weeks"` or `"interval"`.
#'   `person`, `period` and `from` place the row. `source` is a week-row of the
#'   person, the first of the cut row for a `"record"`. `previous` is the last week-row
#'   before it, `NA` for none, and `NA` for a `"record"`.
#' @noRd
.tte_place_rows <- function(data, weekly, cut, period_width, fill_absent) {
  person <- weekly$person
  period <- data[["period_id"]]
  # The last record before each first record of an interval.
  opening <- which(weekly$opens)
  before <- opening - 1L
  before[weekly$person_first[opening] == opening] <- NA_integer_
  late <- cut$start[cut$late]
  out <- data.table::data.table(
    take = c(seq_along(cut$start), cut$late),
    kind = rep(c("record", "weeks"), c(length(cut$start), length(late))),
    source = c(cut$start, late),
    period = period[c(cut$start, late)],
    from = c(cut$from, integer(length(late))),
    previous = c(
      rep(NA_integer_, length(cut$start)),
      before[match(late, opening)]
    ),
    place = c(seq_along(cut$start), cut$late - 0.25)
  )
  absent <- if (fill_absent) period[opening] - period[before] - 1L else 0L
  gap <- which(absent > 0L)
  if (length(gap) > 0L) {
    k <- rep(gap, absent[gap])
    out <- data.table::rbindlist(list(
      out,
      data.table::data.table(
        take = cut$segment[before[k]],
        kind = "interval",
        source = before[k],
        period = period[before[k]] + sequence(absent[gap]),
        from = 0L,
        previous = before[k],
        place = cut$segment[opening[k]] - 0.5
      )
    ))
  }
  data.table::setorderv(out, c("place", "period"))
  data.table::set(out, j = "person", value = person[out$source])
  return(as.list(out))
}

#' The week from which a person-trial carries its values forward
#'
#' @param entry_dt One row for each enrolled person-trial.
#' @param period_width Integer, the weeks of a calendar period.
#' @return Integer, the 0-based recruiting week. It is the first week of the
#'   enrollment period when `entry_dt` has no `recruit_week_index`.
#' @noRd
.tte_carry_start <- function(entry_dt, period_width) {
  if ("recruit_week_index" %in% names(entry_dt)) {
    return(as.integer(entry_dt[["recruit_week_index"]]))
  }
  return(
    as.integer(entry_dt[["enrollment_period_id"]]) *
      as.integer(period_width)
  )
}

#' The week-row of each person at or next to a week
#'
#' @param weekly The return of `.tte_weekly_carry()`.
#' @param person The person of each week-row.
#' @param query_person,query_week One person and one 0-based week for each query.
#' @param roll `TRUE` for the last row at or before the week, `-Inf` for the
#'   first row at or after it.
#' @return Integer, one row number for each query, `NA` for none.
#' @noRd
.tte_find_week_row <- function(weekly, person, query_person, query_week, roll) {
  has_week <- which(!is.na(weekly$week))
  lookup <- data.table::data.table(
    fw_person = person[has_week],
    fw_week = weekly$week[has_week]
  )
  query <- data.table::data.table(
    fw_person = query_person,
    fw_week = as.integer(query_week)
  )
  .tte_roll <- roll
  found <- lookup[
    query,
    on = c("fw_person", "fw_week"),
    roll = .tte_roll,
    mult = if (isTRUE(.tte_roll)) "last" else "first",
    which = TRUE
  ]
  return(has_week[found])
}

#' Which person-trials need rows of their own
#'
#' @param weekly The return of `.tte_weekly_carry()`.
#' @param person The person of each week-row.
#' @param entry_dt One row for each enrolled person-trial.
#' @param period_width Integer, the weeks of a calendar period.
#' @param fill_absent Logical, as for `.tte_collapse_weeks()`.
#' @return A list. `trial` holds row numbers of `entry_dt`. The first record from
#'   the recruiting week on takes a value from an earlier week, or it falls after
#'   time zero. Weeks before such a record have no value. `first` and `last` are
#'   the week-rows of the person from that record on.
#' @noRd
.tte_own_rows <- function(
  weekly,
  person,
  entry_dt,
  period_width,
  fill_absent = FALSE
) {
  carry <- Filter(Negate(is.null), weekly$carry)
  carry_start <- .tte_carry_start(entry_dt, period_width)
  first <- .tte_find_week_row(
    weekly,
    person,
    entry_dt[[".tte_person_id"]],
    carry_start,
    roll = -Inf
  )
  time_zero <- (as.integer(entry_dt[["enrollment_period_id"]]) + 1L) *
    as.integer(period_width)
  own <- (length(weekly$carry) > 0L | fill_absent) &
    (weekly$week[first] > time_zero) %in% TRUE
  for (from in carry) {
    own <- own | (weekly$week[from[first]] < carry_start) %in% TRUE
  }
  trial <- which(own)
  first <- first[trial]
  # The last week-row of a person is the one before the next person.
  ends <- c(which(!duplicated(weekly$person_first))[-1L] - 1L, weekly$n)
  return(list(
    trial = trial,
    first = first,
    last = ends[findInterval(first, ends, left.open = TRUE) + 1L]
  ))
}

#' The weeks of the person-trials that need rows of their own
#'
#' Each person-trial takes the place of its person, so it shares no row. Its weeks
#' start at its first record from the recruiting week on.
#'
#' With `fill_absent`, a first record after the first follow-up interval gets a
#' record before it, in the week of time zero. It holds no confounder value and it
#' marks no week. Its other columns, the treatment among them, are those of the
#' last record of the person before it, or missing without one. So the person-trial
#' has a row at `tstart` 0.
#'
#' @param data The person-weeks that `weekly` describes.
#' @param weekly The return of `.tte_weekly_carry()`.
#' @param own The return of `.tte_own_rows()`.
#' @param entry_dt One row for each enrolled person-trial.
#' @param person_id_col,id_var Character, the person and the person-trial
#'   identifier columns.
#' @param columns Character, the columns of `data` to keep.
#' @param mark_cols As for `.tte_collapse_weeks()`.
#' @param period_width Integer, the weeks of a calendar period.
#' @param fill_absent Logical, as for `.tte_collapse_weeks()`.
#' @return A new data.table, sorted as `.tte_weekly_carry()` needs, with the
#'   person-trial in `person_id_col`.
#' @noRd
.tte_own_weeks <- function(
  data,
  weekly,
  own,
  entry_dt,
  person_id_col,
  id_var,
  columns,
  mark_cols,
  period_width,
  fill_absent
) {
  unit_id <- entry_dt[[id_var]][own$trial]
  size <- own$last - own$first + 1L
  .tte_weeks <- sequence(size, from = own$first)
  .tte_cols <- columns
  out <- data[.tte_weeks, .tte_cols, with = FALSE]
  data.table::set(out, j = person_id_col, value = rep(unit_id, size))

  zero <- as.integer(entry_dt[["enrollment_period_id"]][own$trial]) + 1L
  late <- which(fill_absent & data[["period_id"]][own$first] > zero)
  if (length(late) > 0L) {
    .tte_before <- own$first[late] - 1L
    none <- weekly$person_first[own$first[late]] == own$first[late]
    .tte_before[none] <- NA_integer_
    added <- data[.tte_before, .tte_cols, with = FALSE]
    for (v in intersect(names(weekly$carry), columns)) {
      data.table::set(added, j = v, value = data[[v]][NA_integer_])
    }
    for (v in intersect(mark_cols, columns)) {
      data.table::set(added, j = v, value = FALSE)
    }
    week <- zero[late] * as.integer(period_width)
    data.table::set(added, j = person_id_col, value = unit_id[late])
    data.table::set(added, j = "period_id", value = zero[late])
    data.table::set(
      added,
      j = "isoyearweek",
      value = cstime::dates_by_isoyearweek$isoyearweek[week + 1L]
    )
    out <- data.table::rbindlist(list(added, out), use.names = TRUE)
  }
  data.table::setkeyv(out, c(person_id_col, "period_id", "isoyearweek"))
  return(out)
}

#' The confounders in the last week before time zero
#'
#' The model of a deviation at time zero reads them. A missing value takes the
#' last observed value from the recruiting week on.
#'
#' @param data The person-weeks that `weekly` describes.
#' @param weekly The return of `.tte_weekly_carry()`.
#' @param entry_dt One row for each enrolled person-trial.
#' @param person_id_col,id_var Character, the person and the person-trial
#'   identifier columns.
#' @param period_width Integer, the weeks of a calendar period.
#' @return A data.table with one row for each person-trial: `id_var` and each
#'   confounder under its own name. `NULL` when `data` holds no confounder.
#' @noRd
.tte_before_time_zero <- function(
  data,
  weekly,
  entry_dt,
  person_id_col,
  id_var,
  period_width
) {
  vars <- names(weekly$carry)
  if (length(vars) == 0L) {
    return(NULL)
  }
  width <- as.integer(period_width)
  time_zero <- (as.integer(entry_dt[["enrollment_period_id"]]) + 1L) * width
  carry_start <- .tte_carry_start(entry_dt, width)
  at <- .tte_find_week_row(
    weekly,
    data[[person_id_col]],
    entry_dt[[".tte_person_id"]],
    time_zero - 1L,
    roll = TRUE
  )
  out <- stats::setNames(list(entry_dt[[id_var]]), id_var)
  for (v in vars) {
    from <- .tte_value_row(weekly, v, at)
    from[(weekly$week[from] < carry_start) %in% TRUE] <- NA_integer_
    out[[v]] <- data[[v]][from]
  }
  data.table::setDT(out)
  return(out[])
}

#' Count the rows that each confounder cut
#'
#' @param rows The `.tte_cut_row` and `.tte_wk_from` columns of the panel, as a list.
#' @param collapsed The return of `.tte_collapse_weeks()`.
#' @return A data.table with one row for each confounder: `confounder`,
#'   `rows_before`, `rows_after`, `rows_split` and `splits`.
#' @noRd
.tte_count_splits <- function(rows, collapsed) {
  cuts <- collapsed$cuts
  from <- collapsed$rows[[".tte_wk_from"]]
  used <- tabulate(rows$.tte_cut_row, nbins = length(from))
  # The number of the interval of each cut row. All rows of one interval are in
  # the same person-trials, so they are used equally often.
  interval <- cumsum(from == 0L)
  n_split <- vapply(
    cuts,
    function(k) sum(used[k[!duplicated(interval[k])]]),
    numeric(1)
  )
  return(data.table::data.table(
    confounder = as.character(names(cuts)),
    rows_before = as.numeric(sum(rows$.tte_wk_from == 0L)),
    rows_after = as.numeric(length(rows$.tte_wk_from)),
    rows_split = as.numeric(n_split),
    splits = as.numeric(vapply(cuts, function(k) sum(used[k]), numeric(1)))
  ))
}

#' Add up the split reports of parts of one panel
#'
#' @param reports A list of tables from `.tte_count_splits()`, or `NULL`s.
#' @return One such table, or `NULL` without a report.
#' @noRd
.tte_add_split_reports <- function(reports) {
  reports <- Filter(Negate(is.null), reports)
  if (length(reports) == 0L) {
    return(NULL)
  }
  all <- data.table::rbindlist(reports)
  return(all[,
    lapply(.SD, sum),
    by = "confounder",
    .SDcols = c("rows_before", "rows_after", "rows_split", "splits")
  ])
}

#' Name each confounder that splits more than half of the rows
#'
#' @param report The split report of an enrollment, or `NULL`.
#' @return `invisible(NULL)`. It gives one message for each such confounder. The
#'   class `swereg_split_message` lets a caller stop the message of a part of an
#'   enrollment.
#' @noRd
.tte_message_splits <- function(report) {
  if (is.null(report)) {
    return(invisible(NULL))
  }
  for (k in which(report$rows_split > report$rows_before / 2)) {
    text <- paste0(
      "enroll(): the confounder '",
      report$confounder[k],
      "' changes within ",
      format(report$rows_split[k], big.mark = ",", scientific = FALSE),
      " of ",
      format(report$rows_before[k], big.mark = ",", scientific = FALSE),
      " follow-up intervals. Each change starts a new row, so the panel ",
      "grows. Round the confounder, or use a value that changes less often, ",
      "if this is not intended.\n"
    )
    message(structure(
      class = c("swereg_split_message", "message", "condition"),
      list(message = text, call = NULL)
    ))
  }
  return(invisible(NULL))
}

#' The last row of the follow-up interval of each panel row
#'
#' A panel without weekly boundaries places an outcome, a death and a deviation
#' by the interval, and an interval can hold several rows.
#'
#' @param data The panel.
#' @param design The [TTEDesign].
#' @return Integer, one row number for each row. The rows of one interval share
#'   `trial_week`, which `enroll()` writes. Each row is its own last row when the
#'   panel lacks that column.
#' @noRd
.tte_interval_last_row <- function(data, design) {
  row <- seq_len(nrow(data))
  if (!"trial_week" %in% names(data)) {
    return(row)
  }
  x <- data.table::data.table(
    il_id = data[[design$id_var]],
    il_interval = data[["trial_week"]],
    il_stop = data[[design$tstop_var]],
    il_row = row
  )
  data.table::setorderv(x, c("il_id", "il_interval", "il_stop"))
  il_last <- il_row <- NULL # nolint
  x[, il_last := il_row[.N], by = c("il_id", "il_interval")]
  out <- row
  out[x$il_row] <- x$il_last
  return(out)
}

#' The value that each person-trial carries into its first row
#'
#' @param trial A [TTEEnrollment].
#' @param var Character(1), a confounder with an entry-window snapshot.
#' @return One value for each row of `trial$data`: the value in the last week
#'   before time zero where the enrollment holds one, else the snapshot.
#' @noRd
.tte_carry_seed <- function(trial, var) {
  entry <- trial$data[[.tte_entry_col(var)]]
  return(.tte_prefer_before_zero(
    entry,
    trial$data[[trial$design$id_var]],
    trial[["confounders_before_time_zero"]],
    trial$design$id_var,
    var
  ))
}

#' Replace entry values with those of the last week before time zero
#'
#' @param entry The values of the recruiting week, one for each of `ids`.
#' @param ids The person-trials.
#' @param before_zero The table of `.tte_before_time_zero()`, or `NULL` for a
#'   panel that `enroll()` did not build. `entry` then comes back as it is.
#' @param id_var,var Character(1), the identifier and the confounder.
#' @return `entry`, with each value that `before_zero` holds. It stops when
#'   `before_zero` lacks a person-trial of `ids`.
#' @noRd
.tte_prefer_before_zero <- function(entry, ids, before_zero, id_var, var) {
  if (is.null(before_zero) || !var %in% names(before_zero)) {
    return(entry)
  }
  at <- match(ids, before_zero[[id_var]])
  if (anyNA(at)) {
    stop(
      sum(is.na(at)),
      " row(s) belong to a person-trial that `$confounders_before_time_zero` ",
      "lacks. Its identifiers MUST be those of `$data`.",
      call. = FALSE
    )
  }
  value <- before_zero[[var]][at]
  keep <- which(!is.na(value))
  entry[keep] <- value[keep]
  return(entry)
}
