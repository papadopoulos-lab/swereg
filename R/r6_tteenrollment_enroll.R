# TTEEnrollment private enroll(), and the plain functions it calls, one per
# phase: the input checks, the two ways to build the entry rows, the collapse,
# the panel expansion, and the boundary columns. The class itself is in
# r6_tteenrollment.R.

utils::globalVariables(c(
  "baseline_tx",
  "intervention",
  ".tte_person_id",
  "enrollment_period_id",
  "candidate_treatment",
  "n_intervention",
  "isoyearweek",
  "period_id",
  "trial_week",
  "tstart",
  "tstop",
  "person_weeks",
  ".tte_wk_from",
  ".tte_wk_to",
  "weeks_to_protocol_deviation",
  "i.weeks_to_protocol_deviation",
  "weeks_to_record_end",
  "i.weeks_to_record_end",
  "weeks_to_death",
  "i.weeks_to_death"
))

#' @include r6_tteenrollment.R
NULL

# --- enroll: comparator draw + collapse + panel expansion -------------
# Phase order: A (assign enrollment periods) -> C (draw on the candidate
#   person-trials) -> B (collapse enrolled persons) -> D (expand panels to
#   one row per follow-up interval, cut where a confounder changes)
# When enrolled_ids is provided (pre-drawn mode from two-pass pipeline),
# Phase C is skipped entirely.
TTEEnrollment$set(
  "private",
  "enroll",
  function(
    ratio = 2,
    seed = NULL,
    extra_cols = NULL,
    enrolled_ids = NULL
  ) {
    .tte_enroll_check_input(self$data_level, self$data)

    design <- self$design
    data <- self$data
    .tte_check_death_column(design, data)
    person_id_col <- design$person_id_var
    treatment_col <- design$treatment_var
    eligible_col <- design$eligible_var
    follow_up <- design$follow_up_time
    period_width <- design$period_width

    if (!is.null(seed)) {
      set.seed(seed)
    }

    # ---- Phase A: Assign the calendar period of every week ----
    .assign_period_ids(data, period_width)

    id_var <- design$id_var

    # Pre-drawn mode leaves this NULL. The two-pass pipeline qualifies in
    # the s1a scout, so the ids it hands down are already qualified and this
    # object has no cascade of its own to report.
    landmark_attrition <- NULL

    if (!is.null(enrolled_ids)) {
      entry_dt <- .tte_enroll_predrawn_entry(
        enrolled_ids = enrolled_ids,
        data = data,
        person_id_col = person_id_col,
        id_var = id_var
      )
      if (is.null(entry_dt)) {
        # No enrolled persons in this batch — return empty panel
        self$data <- data[0L]
        self$data_level <- "trial"
        self$steps_completed <- c(self$steps_completed, "enroll")
        return(invisible(self))
      }
    } else {
      drawn <- .tte_enroll_draw_entry(
        data = data,
        design = design,
        person_id_col = person_id_col,
        treatment_col = treatment_col,
        eligible_col = eligible_col,
        ratio = ratio,
        id_var = id_var
      )
      entry_dt <- drawn$entry_dt
      landmark_attrition <- drawn$attrition
    }
    enrolled_person_ids <- unique(entry_dt$.tte_person_id)

    # ---- Phase B: Full collapse (enrolled persons only) ----
    collapsed <- .tte_enroll_collapse(
      data = data,
      enrolled_person_ids = enrolled_person_ids,
      design = design,
      person_id_col = person_id_col,
      extra_cols = extra_cols
    )
    data_enrolled <- collapsed$data_enrolled

    # ---- Entry-window snapshot ---- Read every confounder at the recruiting
    # week, BEFORE the expansion drops the enrollment period. The follow-up
    # rows below carry the time-updated value of the same confounder, so the
    # two live in separate columns. The values of the last week before time
    # zero stand once for each person-trial, in a table of their own.
    entry_snapshot <- .tte_entry_snapshot(
      entry_dt = entry_dt,
      data_enrolled = data_enrolled,
      person_id_col = person_id_col,
      confounder_vars = design$confounder_vars,
      id_var = id_var
    )
    before_time_zero <- .tte_before_time_zero(
      data = data_enrolled,
      weekly = collapsed$weekly,
      entry_dt = entry_dt,
      person_id_col = person_id_col,
      id_var = id_var,
      period_width = period_width
    )

    n_follow_up_intervals <- ceiling(follow_up / period_width)

    # ---- Deviation boundary ---- Read the weekly assessments BEFORE the
    # expansion, which is the last step that can. The collapse above keeps one
    # value per follow-up interval, so the sequence a tolerance run needs no
    # longer exists after it.
    deviation_dt <- .tte_deviation_boundary(
      entry_dt = entry_dt,
      data_enrolled = data_enrolled,
      design = design,
      person_id_col = person_id_col,
      id_var = id_var,
      n_follow_up_intervals = n_follow_up_intervals
    )

    # ---- Observation-gap boundary ----
    # The first absent week after time zero. Both estimands stop at it as
    # loss of observation. The deviation boundary above holds only the
    # discordant runs.
    gap_dt <- .tte_observation_gap_boundary(
      entry_dt = entry_dt,
      data_enrolled = data_enrolled,
      design = design,
      person_id_col = person_id_col,
      id_var = id_var,
      n_follow_up_intervals = n_follow_up_intervals
    )

    # ---- Record-end boundary ----
    # Read here for the same reason: a record that ends inside a follow-up
    # interval is invisible once the interval collapses to one row.
    record_end_dt <- .tte_record_end_boundary(
      entry_dt = entry_dt,
      data_enrolled = data_enrolled,
      design = design,
      person_id_col = person_id_col,
      id_var = id_var,
      n_follow_up_intervals = n_follow_up_intervals
    )

    # ---- Event boundary ---- Read here for the same reason again. The
    # collapse keeps one outcome flag per follow-up interval, and the week the
    # outcome fell in is gone after it. One column per outcome, because
    # `s5_prepare_outcome()` picks the active one later.
    event_dt <- .tte_event_boundary(
      entry_dt = entry_dt,
      data_enrolled = data_enrolled,
      design = design,
      person_id_col = person_id_col,
      id_var = id_var,
      n_follow_up_intervals = n_follow_up_intervals
    )

    # ---- Death boundary ---- The week of death, on the same scale and from
    # the same weekly rows as the outcome above.
    death_dt <- .tte_death_boundary(
      entry_dt = entry_dt,
      data_enrolled = data_enrolled,
      design = design,
      person_id_col = person_id_col,
      id_var = id_var,
      n_follow_up_intervals = n_follow_up_intervals
    )

    # ---- Phase D: Panel expansion ---- One row per follow-up interval, and
    # one more for each week in which a confounder changes inside it.
    expanded <- .tte_enroll_panel(
      entry_dt = entry_dt,
      collapsed = collapsed,
      entry_snapshot = entry_snapshot,
      design = design,
      person_id_col = person_id_col,
      n_follow_up_intervals = n_follow_up_intervals
    )
    split_report <- expanded$report
    panel <- .tte_enroll_finish_panel(
      panel = expanded$panel,
      person_id_col = person_id_col,
      treatment_col = treatment_col,
      id_var = id_var,
      period_width = period_width
    )
    panel <- .tte_enroll_write_boundaries(
      panel = panel,
      deviation_dt = deviation_dt,
      gap_dt = gap_dt,
      record_end_dt = record_end_dt,
      event_dt = event_dt,
      death_dt = death_dt,
      id_var = id_var
    )

    self$data <- panel
    self$data_level <- "trial"
    self$landmark_attrition <- landmark_attrition
    self$confounders_before_time_zero <- before_time_zero
    self$split_report <- split_report
    .tte_message_splits(split_report)
    self$steps_completed <- c(self$steps_completed, "enroll")
    return(invisible(self))
  }
)

# The two input checks of enroll(). It needs person_week data, and that data
# MUST hold an `isoyearweek` column.
.tte_enroll_check_input <- function(data_level, data) {
  if (data_level != "person_week") {
    stop(
      "enroll() requires person_week level data.\n",
      "Current data_level: '",
      data_level,
      "'\n",
      "Hint: Pass ratio to TTEEnrollment$new() with person_id_var in design.",
      call. = FALSE
    )
  }
  if (!"isoyearweek" %in% names(data)) {
    stop(
      "Enrollment requires an 'isoyearweek' column in data",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# The entry rows of the pre-drawn mode, read from `enrolled_ids`. It returns
# NULL when no person of `enrolled_ids` is in this batch.
.tte_enroll_predrawn_entry <- function(
  enrolled_ids,
  data,
  person_id_col,
  id_var
) {
  # ---- Pre-drawn mode: build entry_dt from enrolled_ids ----
  .tte_check_enrolled_ids(enrolled_ids)
  # Filter to persons in this batch
  enrolled_ids <- data.table::copy(enrolled_ids)
  batch_persons <- unique(data[[person_id_col]])
  # `i` reads a column before a local object, so the index has a reserved name.
  .tte_rows <- which(enrolled_ids[[person_id_col]] %in% batch_persons)
  entry_dt <- enrolled_ids[.tte_rows]
  if (nrow(entry_dt) == 0L) {
    return(NULL)
  }
  data.table::setnames(entry_dt, person_id_col, ".tte_person_id")
  entry_dt[, baseline_tx := intervention]
  entry_dt[,
    (id_var) := stringi::stri_c(.tte_person_id, ".", enrollment_period_id)
  ]
  return(entry_dt)
}

# The entry rows of the direct mode: the arm of each candidate person-trial,
# the qualification at time zero, and the comparator draw. It returns the
# entry rows and the attrition table of the qualification.
.tte_enroll_draw_entry <- function(
  data,
  design,
  person_id_col,
  treatment_col,
  eligible_col,
  ratio,
  id_var
) {
  # ---- Phase C: comparator draw stratified by enrollment period ----
  # C-prep: one row per candidate person-trial, that is per (person,
  # enrollment period), from the single source of truth.
  # `.enrollment_period_baseline_treatment()` drops the weeks that are
  # not eligible or not in an arm, then reads every week that is left.
  # It returns no row for a candidate with no eligible in-arm week, so
  # such a candidate reaches neither `intervention_candidates` nor
  # `comparator_candidates` below. It needs no week ordering, because
  # any() is order-independent.
  candidates <- .enrollment_period_baseline_treatment(
    data = data,
    person_id_col = person_id_col,
    treatment_col = treatment_col,
    eligible_col = eligible_col,
    out_col = "candidate_treatment"
  )

  # C-order: this sort serves the seeded comparator draw, and NOT
  # first(). `sample()` at the C-draw step below draws row indices
  # inside each `.SD` group, so the draw follows the row order of
  # `candidates`. Sorting the helper's OWN output makes the draw
  # independent of the row order of `data`. A maintainer MUST NOT
  # delete this sort as dead code. Without it, one seed gives two
  # different comparator sets from the same rows in a different order.
  # The sort cannot reach the scout path, which never builds
  # `candidates`.
  data.table::setorderv(
    candidates,
    c(person_id_col, "enrollment_period_id")
  )

  # C-qualify: drop every candidate person-trial that does not reach
  # time zero under observation, or that has an outcome inside its
  # enrollment period. This runs BETWEEN the arm
  # classification and the comparator draw, and the position is part of
  # the rule. After the classification, so the attrition table can
  # report both arms. Before the draw, so `sample()` below refills the
  # ratio from qualified comparators and an unqualified one cannot
  # shrink the enrolled set. Filtering preserves row order, so the sort
  # above still governs the seeded draw.
  qualified <- .tte_qualify_candidates(
    candidates = candidates,
    data = data,
    design = design,
    person_id_col = person_id_col,
    arm_col = "candidate_treatment"
  )
  candidates <- qualified$candidates
  landmark_attrition <- qualified$attrition

  # C-draw: Within each enrollment period, draw comparators at ratio:1
  intervention_candidates <- candidates[candidate_treatment == TRUE]
  comparator_candidates <- candidates[candidate_treatment == FALSE]

  if (nrow(intervention_candidates) == 0) {
    stop(
      "No intervention candidate person-trials found among eligible rows.",
      call. = FALSE
    )
  }

  # Comparator draw stratified by enrollment period
  intervention_count <- intervention_candidates[,
    .N,
    by = enrollment_period_id
  ]
  data.table::setnames(intervention_count, "N", "n_intervention")

  # Sample comparators within each enrollment period independently. `j` reads a
  # column before a local object, so its local names are reserved ones.
  .tte_ratio <- ratio
  drawn_comparator <- comparator_candidates[
    intervention_count,
    on = "enrollment_period_id",
    nomatch = NULL,
    allow.cartesian = FALSE
  ][,
    {
      .tte_take <- min(round(.tte_ratio * n_intervention), .N)
      .SD[sample(.N, .tte_take)]
    },
    by = enrollment_period_id
  ]
  drawn_comparator[, n_intervention := NULL]

  # Combine: entry_dt with (person_id, enrollment_period_id,
  # baseline_intervention).
  # `recruit_week_index` travels with each row. It names the week that
  # recruited that person into that enrollment period, and a later step
  # reads her covariates there. The pre-drawn branch above gets the same
  # column from `enrolled_ids`, which the s1a scout wrote.
  intervention_candidates[, baseline_tx := TRUE]
  drawn_comparator[, baseline_tx := FALSE]
  entry_cols <- c(
    person_id_col,
    "enrollment_period_id",
    "baseline_tx",
    "recruit_week_index"
  )
  entry_dt <- data.table::rbindlist(list(
    intervention_candidates[, entry_cols, with = FALSE],
    drawn_comparator[, entry_cols, with = FALSE]
  ))
  data.table::setnames(entry_dt, person_id_col, ".tte_person_id")

  # enrollment_person_trial_id format: "person_id.enrollment_period_id"
  entry_dt[,
    (id_var) := stringi::stri_c(.tte_person_id, ".", enrollment_period_id)
  ]

  return(list(entry_dt = entry_dt, attrition = qualified$attrition))
}

# Phase B: the week-rows of the enrolled persons, the expressions that collapse
# them, and the last observed value of each confounder in each week.
.tte_enroll_collapse <- function(
  data,
  enrolled_person_ids,
  design,
  person_id_col,
  extra_cols
) {
  # If the caller (e.g. .s1d_worker) has already filtered `data` to
  # enrolled persons upstream, skip the filter here -- otherwise the
  # `[i, on = key]` join allocates another ~3 GB identity copy of
  # the panel. The attribute is set on the data.table by the caller.
  if (isTRUE(attr(data, ".tte_filtered_to_enrolled"))) {
    data_enrolled <- data
  } else {
    # Binary-search join on the existing (id, isoyearweek) key beats
    # `%in%` for selecting enrolled persons from a multi-million-row
    # panel: O(M log N) vs O(N + M) hash, but more importantly avoids
    # the temporary hash allocation that drives GC pressure here.
    # `i`, `j` and a bare `by` read a column before a local object, so every
    # local that they need has a reserved name.
    .tte_ids <- unique(enrolled_person_ids)
    data_enrolled <- data[
      .(.tte_ids),
      on = person_id_col,
      nomatch = NULL
    ]
  }

  # Columns to aggregate
  collapse_first_cols <- unique(c(
    design$confounder_vars,
    if (!is.null(design$admin_censor_isoyearweek)) "isoyearweek",
    extra_cols
  ))
  collapse_first_cols <- intersect(
    collapse_first_cols,
    names(data_enrolled)
  )

  collapse_last_cols <- character(0)
  if (!is.null(design$time_treatment_var)) {
    collapse_last_cols <- intersect(
      design$time_treatment_var,
      names(data_enrolled)
    )
  }

  # Without `observed_var` no boundary comes from the weekly rows. The panel
  # then keeps the outcome and the death of each follow-up interval, and
  # `s5_prepare_outcome()` reads both from there.
  collapse_max_cols <- intersect(
    unique(c(
      design$outcome_vars,
      if (is.null(design$observed_var)) design$death_var
    )),
    names(data_enrolled)
  )

  # setkeyv sorts in place AND marks the key, replacing the previous
  # setorderv -> setkeyv pair (two sorts). `isoyearweek` is in the key, so the
  # weeks of a person are in calendar order.
  data.table::setkeyv(
    data_enrolled,
    c(person_id_col, "period_id", "isoyearweek")
  )

  # Build aggregation expression list. Every column reads the weeks of its own
  # row, and a row ends where a confounder changes. See tte_split_rows.R.
  agg_exprs <- list(isoyearweek = quote(data.table::first(isoyearweek)))
  for (col in collapse_first_cols) {
    if (col != "isoyearweek") {
      agg_exprs[[col]] <- substitute(
        data.table::first(x),
        list(x = as.name(col))
      )
    }
  }
  for (col in collapse_last_cols) {
    agg_exprs[[col]] <- substitute(
      data.table::last(x),
      list(x = as.name(col))
    )
  }
  for (col in collapse_max_cols) {
    agg_exprs[[col]] <- substitute(
      max(x, na.rm = TRUE),
      list(x = as.name(col))
    )
  }
  return(list(
    data_enrolled = data_enrolled,
    agg_exprs = agg_exprs,
    mark_cols = collapse_max_cols,
    weekly = .tte_weekly_carry(
      data_enrolled,
      person_id_col,
      design$confounder_vars
    )
  ))
}

# Phase D: the panel. A person-trial takes the rows of its person, and one that
# `.tte_own_rows()` names takes rows of its own. It returns the panel and the
# split report.
.tte_enroll_panel <- function(
  entry_dt,
  collapsed,
  entry_snapshot,
  design,
  person_id_col,
  n_follow_up_intervals
) {
  id_var <- design$id_var
  width <- design$period_width
  weeks <- collapsed$data_enrolled
  # With `observed_var`, follow-up stops at the first week without a record. So
  # only a design without it needs the intervals that hold no record.
  fill_absent <- is.null(design$observed_var)
  own <- .tte_own_rows(
    collapsed$weekly,
    weeks[[person_id_col]],
    entry_dt,
    width,
    fill_absent
  )
  part <- function(entry, data, weekly) {
    rows <- .tte_collapse_weeks(
      data,
      weekly,
      person_id_col,
      collapsed$agg_exprs,
      width,
      collapsed$mark_cols,
      fill_absent,
      write_carried = is.null(entry_snapshot)
    )
    panel <- .tte_enroll_expand(
      entry_dt = entry,
      interval_data = rows$rows,
      entry_snapshot = entry_snapshot,
      id_var = id_var,
      n_follow_up_intervals = n_follow_up_intervals
    )
    report <- .tte_count_splits(
      list(
        .tte_cut_row = panel[[".tte_cut_row"]],
        .tte_wk_from = panel[[".tte_wk_from"]]
      ),
      rows
    )
    return(list(panel = panel, report = report))
  }
  .tte_shared <- setdiff(seq_len(nrow(entry_dt)), own$trial)
  if (length(own$trial) == 0L) {
    out <- part(entry_dt, weeks, collapsed$weekly)
    return(list(panel = out$panel, report = out$report))
  }

  .tte_trials <- own$trial
  entry <- entry_dt[.tte_trials]
  person <- entry[[".tte_person_id"]]
  unit_id <- entry[[id_var]]
  data.table::set(entry, j = ".tte_person_id", value = unit_id)
  columns <- intersect(
    unique(c(
      person_id_col,
      "period_id",
      "isoyearweek",
      names(collapsed$agg_exprs)
    )),
    names(weeks)
  )
  data <- .tte_own_weeks(
    weeks,
    collapsed$weekly,
    own,
    entry_dt,
    person_id_col,
    id_var,
    columns,
    collapsed$mark_cols,
    width,
    fill_absent
  )
  second <- part(
    entry,
    data,
    .tte_weekly_carry(data, person_id_col, design$confounder_vars)
  )
  data.table::set(
    second$panel,
    j = ".tte_person_id",
    value = person[match(second$panel[[".tte_person_id"]], unit_id)]
  )
  if (length(.tte_shared) == 0L) {
    return(second)
  }
  first <- part(entry_dt[.tte_shared], weeks, collapsed$weekly)
  panel <- data.table::rbindlist(
    list(first$panel, second$panel),
    use.names = TRUE
  )
  # The order that one part gives: the person, the period, and then the order of
  # the person-trials in `entry_dt`.
  data.table::set(
    panel,
    j = ".tte_entry_row",
    value = match(panel[[id_var]], entry_dt[[id_var]])
  )
  data.table::setorderv(
    panel,
    c(".tte_person_id", "period_id", ".tte_entry_row", ".tte_wk_from")
  )
  data.table::set(panel, j = ".tte_entry_row", value = NULL)
  data.table::setkeyv(panel, c(".tte_person_id", "period_id"))
  return(list(
    panel = panel,
    report = .tte_add_split_reports(list(first$report, second$report))
  ))
}

# The panel rows of some entry rows: the collapsed rows of each follow-up
# interval, with the entry-window snapshot written onto them.
.tte_enroll_expand <- function(
  entry_dt,
  interval_data,
  entry_snapshot,
  id_var,
  n_follow_up_intervals
) {
  # CJ-style expansion: for each entry, create one row per follow-up
  # interval, numbered by its calendar period `period_id`, then join
  # against interval_data on that period.

  # Follow-up starts at TIME ZERO, which is the first week after the
  # enrollment period closes. `.tte_qualify_candidates()` has already
  # dropped every candidate person-trial that is not observed there, or
  # that has an outcome inside its enrollment period. Follow-up therefore
  # starts at the instant qualification is established. Expanding from `enrollment_period_id` instead would give
  # back immortal time inside the enrollment period of up to
  # `period_width - 1` weeks.
  .tte_n <- n_follow_up_intervals
  expanded <- entry_dt[,
    .(
      period_id = seq(
        enrollment_period_id + 1L,
        enrollment_period_id + .tte_n
      )
    ),
    by = c(id_var, ".tte_person_id", "baseline_tx", "enrollment_period_id")
  ]

  # Keyed binary join replaces hash-based merge for Phase D
  data.table::setkey(expanded, .tte_person_id, period_id)
  data.table::setkey(interval_data, .tte_person_id, period_id)
  # A person has one row or more for an interval, and can be in many trials.
  .tte_i <- expanded
  panel <- interval_data[.tte_i, nomatch = NULL, allow.cartesian = TRUE]

  # `enrollment_period_id` names the trial and `period_id` names the
  # calendar period of the follow-up interval. The two differ on every
  # row, so the panel keeps both.
  if (!is.null(entry_snapshot)) {
    ecols <- setdiff(names(entry_snapshot), id_var)
    for (col in ecols) {
      # Type the column first, so an empty panel still carries it and
      # `tteenrollment_rbind()` sees one column set across the chunks.
      data.table::set(
        panel,
        j = col,
        value = entry_snapshot[[col]][NA_integer_]
      )
    }
    if (nrow(panel) > 0L) {
      .tte_from <- paste0("i.", ecols)
      panel[
        entry_snapshot,
        (ecols) := mget(.tte_from),
        on = id_var
      ]
    }
  }
  return(panel)
}

# The panel columns that follow the expansion: the person identifier, the
# drawn treatment, `trial_week`, `tstart`, `tstop` and `person_weeks`.
.tte_enroll_finish_panel <- function(
  panel,
  person_id_col,
  treatment_col,
  id_var,
  period_width
) {
  # Clean up join columns
  cols_to_remove <- intersect(
    "candidate_treatment",
    names(panel)
  )
  if (length(cols_to_remove) > 0) {
    panel[, (cols_to_remove) := NULL]
  }

  data.table::setnames(panel, ".tte_person_id", person_id_col)

  # Override treatment with the comparator-draw decision
  panel[, (treatment_col) := baseline_tx]
  panel[, baseline_tx := NULL]

  # trial_week: 0-indexed offset of the follow-up interval from time zero. The
  # first row of an interval starts at its week 0, so those rows count the
  # intervals. All rows of one interval share `trial_week`.
  .tte_width <- period_width
  panel[,
    trial_week := (cumsum(.tte_wk_from == 0L) - 1L) * .tte_width,
    by = c(id_var)
  ]

  # tstart/tstop in week units
  panel[, tstart := trial_week + .tte_wk_from]
  panel[, tstop := trial_week + .tte_wk_to]
  # Person-time is the width of the row, and never the number of source
  # weeks the row collapsed. `s5_prepare_outcome()` clips the
  # terminal row at the boundary and recomputes this column from the clipped
  # width, so the two agree on every retained row.
  panel[, person_weeks := tstop - tstart]
  data.table::set(
    panel,
    j = c(".tte_wk_from", ".tte_wk_to", ".tte_cut_row"),
    value = NULL
  )
  return(panel)
}

# The boundary columns of each person-trial, joined onto the panel.
.tte_enroll_write_boundaries <- function(
  panel,
  deviation_dt,
  gap_dt,
  record_end_dt,
  event_dt,
  death_dt,
  id_var
) {
  # The boundary travels as one integer per person-trial.
  # `s5_prepare_outcome()` reads it instead of the collapsed treatment
  # value. Type the column first, so an empty panel still carries it and
  # `tteenrollment_rbind()` sees one column set across the chunks.
  if (!is.null(deviation_dt)) {
    data.table::set(
      panel,
      j = "weeks_to_protocol_deviation",
      value = NA_integer_
    )
    if (nrow(panel) > 0L) {
      panel[
        deviation_dt,
        weeks_to_protocol_deviation := i.weeks_to_protocol_deviation,
        on = id_var
      ]
    }
  }

  .tte_write_observation_gap(panel, gap_dt, id_var)

  if (!is.null(record_end_dt)) {
    data.table::set(panel, j = "weeks_to_record_end", value = NA_integer_)
    if (nrow(panel) > 0L) {
      panel[
        record_end_dt,
        weeks_to_record_end := i.weeks_to_record_end,
        on = id_var
      ]
    }
  }

  if (!is.null(event_dt)) {
    ev_cols <- setdiff(names(event_dt), id_var)
    for (ev_col in ev_cols) {
      data.table::set(panel, j = ev_col, value = NA_integer_)
    }
    if (nrow(panel) > 0L) {
      .tte_from <- paste0("i.", ev_cols)
      panel[
        event_dt,
        (ev_cols) := mget(.tte_from),
        on = id_var
      ]
    }
  }

  if (!is.null(death_dt)) {
    data.table::set(panel, j = "weeks_to_death", value = NA_integer_)
    if (nrow(panel) > 0L) {
      panel[
        death_dt,
        weeks_to_death := i.weeks_to_death,
        on = id_var
      ]
    }
  }
  return(panel)
}
