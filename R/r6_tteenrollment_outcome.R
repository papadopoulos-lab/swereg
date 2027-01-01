# TTEEnrollment step 4 and the private s5_prepare_outcome(), with the plain
# functions s5_prepare_outcome() calls for its input checks and for three of
# its boundary columns. The class itself is in r6_tteenrollment.R.

utils::globalVariables(c(
  "weeks_to_event",
  "weeks_to_death",
  "event_death",
  ".protocol_deviated",
  "weeks_to_protocol_deviation",
  ".baseline_isoyearweek",
  "isoyearweek",
  "weeks_to_admin_end",
  ".planned_end",
  ".max_tstop",
  ".record_end",
  "weeks_to_record_end",
  ".deviation_clip",
  ".first_planned_stop",
  "weeks_to_loss",
  "censor_week",
  "event",
  "censor_loss",
  "censor_deviation",
  "censor_this_period",
  "person_weeks"
))

#' @include r6_tteenrollment.R
#' @description Step 4: Prepare the outcome/analysis dataset for one estimand.
#' For `estimand = "pp"` (default) this calls `$s5_prepare_outcome()` then
#' `$s6_ipcw_pp()`. For `estimand = "itt"` it calls `$s5_prepare_outcome()`
#' in ITT mode, which never censors at treatment switching. ITT follow-up
#' stops at the first absent week after time zero, as PP follow-up does.
#' An outcome at or after that week is never counted, under either
#' estimand.
#' ITT skips IPCW,
#' because baseline IPW alone is the valid ITT weight. This is the
#' recommended way to prepare an enrollment for analysis.
#'
#' The censoring row stays in `self$data`, and it carries only the exposure
#' before its boundary. `s5_prepare_outcome()` clips that row at the exact
#' censoring week, and sets `person_weeks` to the clipped width. The
#' deviated regime therefore contributes no person-time and no outcome, so
#' the row cannot attribute a post-deviation outcome to the baseline
#' treatment. The row keeps every valid week it holds.
#'
#' Per-protocol follow-up stops at the start of the first discordant week
#' beyond tolerance, as it stops at the first absent week. That week is
#' not adherent follow-up, so an outcome in it or later does not count.
#' On a tie the other boundary labels the stop. An outcome in the week
#' before the deviation counts, and the row is not censored. A gap or a
#' record end at the same week is loss. A planned end at the same week is
#' complete follow-up.
#'
#' A death stops follow-up under both estimands when the design names
#' `death_var`. swereg compares the stops in exact weeks. When two are
#' equal, the order is: the outcome, the death, the administrative or
#' requested end, loss, deviation. A death that stops follow-up without
#' the outcome is a competing event. The last row of that person-trial has
#' `event_death` 1, `event` 0, `censor_loss` 0 and `censor_deviation` 0. A
#' deviation stops at the start of its week, so a deviation in the week of
#' death comes before the death. `event_death` is 0 on every row when
#' `death_var` is NULL, and when the outcome is death from any cause.
#'
#' The per-protocol censoring weight `ipcw_pp` is the product of three
#' factors. By default each is fitted in each arm.
#' \itemize{
#'   \item `ipcw_pp_loss` comes from a loss model fitted on the rows
#'     without an outcome or a competing death. Loss is observed after both
#'     events of a row.
#'   \item `ipcw_pp_deviation` comes from a deviation model fitted on the
#'     rows without an outcome or a competing death that were not lost. A
#'     person who is not observed cannot be seen to deviate.
#'   \item `ipcw_pp_time_zero` comes from a logistic model of a deviation
#'     at time zero on the confounders in the last week before time zero and
#'     the enrollment period. It is fitted
#'     on every person-trial in `$time_zero_deviation`, including those
#'     that keep no row.
#' }
#' The columns `censor_loss` and `censor_deviation` mark the rows that each
#' row-level cause censors.
#' @param outcome Character scalar. Must be one of `design$outcome_vars`.
#' @param follow_up Optional integer. Overrides `design$follow_up_time`.
#' @param estimand Character, `"pp"` (per-protocol, default) or `"itt"`
#'   (intention-to-treat). ITT keeps follow-up through treatment switching,
#'   and it censors at the first absent week after time zero. It uses
#'   baseline IPW only (no IPCW); analyse it with
#'   `$risk_difference(weight_col = "ipw_trunc")`.
#' @param estimate_ipcw_pp_separately_by_treatment `TRUE`. `FALSE` stops: a model
#'   of both arms would hold no term for the treatment.
#' @param estimate_ipcw_pp_with_gam Logical, default TRUE.
#' @param censoring_var `NULL` or `"censor_this_period"`. Any other value
#'   stops. The per-protocol weights fit one model per cause, and they read
#'   `censor_loss` and `censor_deviation`, which `s5_prepare_outcome()`
#'   writes.
TTEEnrollment$set(
  "public",
  "s4_prepare_for_analysis",
  function(
    outcome,
    follow_up = NULL,
    estimand = c("pp", "itt"),
    estimate_ipcw_pp_separately_by_treatment = TRUE,
    estimate_ipcw_pp_with_gam = TRUE,
    censoring_var = NULL
  ) {
    estimand <- match.arg(estimand)
    .tte_check_censoring_var(censoring_var)
    self$estimand <- estimand
    private$s5_prepare_outcome(
      outcome = outcome,
      follow_up = follow_up,
      estimand = estimand
    )
    # Per-protocol censors at switching and models the resulting informative
    # censoring with one model per cause: loss, deviation, and deviation at
    # time zero. ITT never censors at switching and treats loss as
    # independent, so it needs no IPCW: baseline IPW is the valid weight on
    # its own.
    if (estimand == "pp") {
      private$s6_ipcw_pp(
        estimate_ipcw_pp_separately_by_treatment = estimate_ipcw_pp_separately_by_treatment,
        estimate_ipcw_pp_with_gam = estimate_ipcw_pp_with_gam
      )
    }
    # The censoring row is retained. `s5_prepare_outcome()` has already
    # clipped it at the exact boundary, so it carries the pre-censor
    # exposure and nothing after. Deleting it would throw away that exposure
    # and shrink every offset denominator.
    return(invisible(self))
  }
)

# --- s5_prepare_outcome: define event, censoring, and follow-up boundaries --
#
# `weeks_to_protocol_deviation` is the exact week follow-up stops at, and
# `enroll()` writes it from the weekly assessments. This method keeps that
# value, and computes the boundary itself only for a panel that arrives
# without it. See `.tte_deviation_boundary()` for the rule.
#
# The fallback reads the `time_treatment_var` collapsed to one value per
# follow-up interval:
# - TRUE: person remains on assigned treatment arm
# - FALSE: person switched to the opposite arm
# - NA: indeterminate status (treated as protocol deviation)
#
# Ensure `time_treatment_var` is non-missing for periods where the person
# is known to remain on their assigned arm.
TTEEnrollment$set(
  "private",
  "s5_prepare_outcome",
  function(outcome, follow_up = NULL, estimand = "pp") {
    .tte_s5_check_input(
      design = self$design,
      data_level = self$data_level,
      steps_completed = self$steps_completed,
      outcome = outcome
    )

    design <- self$design
    data <- self$data
    # A data.table expression reads a column of the panel before a local
    # object of the same name. So no `i` and no `j` of this step reads a local
    # name, apart from one with the reserved prefix `.tte_`. Every other value
    # is computed outside the brackets and written with `set()`.
    id_var <- design$id_var
    tstart_var <- design$tstart_var
    tstop_var <- design$tstop_var

    self$active_outcome <- outcome

    # weeks_to_event, weeks_to_death, weeks_to_protocol_deviation and
    # weeks_to_admin_end
    data <- .tte_s5_weeks_to_event(data, design, outcome)
    data <- .tte_s5_weeks_to_death(data, design)
    data <- .tte_s5_weeks_to_deviation(data, design, estimand)
    data <- .tte_s5_weeks_to_admin_end(data, design)

    # weeks_to_loss
    effective_follow_up <- if (!is.null(follow_up)) {
      as.integer(follow_up)
    } else {
      design$follow_up_time
    }
    # Boundary priority 3: the administrative end and the requested follow-up
    # end. Both are exact to the week. Neither is rounded to a follow-up
    # interval boundary, so a six-week requested follow-up stops at week six
    # and not at week eight.
    data.table::set(
      data,
      j = ".planned_end",
      value = pmin(
        data[["weeks_to_admin_end"]],
        effective_follow_up,
        na.rm = TRUE
      )
    )

    data[,
      .max_tstop := max(.SD[[1L]]),
      by = c(id_var),
      .SDcols = tstop_var
    ]
    # Boundary priority 2: the week the record stops at. `.max_tstop` is the
    # stop of the LAST follow-up interval, so it credits a record that ends
    # inside an interval with weeks the person was never observed for.
    # `enroll()` writes the exact week into `weeks_to_record_end`, and this
    # reads it where it has one. A panel built outside `enroll()` keeps the
    # interval-level read.
    data[, .record_end := .max_tstop]
    if ("weeks_to_record_end" %in% names(data)) {
      data[,
        .record_end := pmin(.max_tstop, weeks_to_record_end, na.rm = TRUE)
      ]
    }
    # Both estimands stop at the first absent week after time zero. See
    # `.tte_gap_record_end()`.
    .tte_gap_record_end(
      data,
      design = design,
      steps_completed = self$steps_completed
    )

    # The deviation clips at its own exact week, the start of the first
    # discordant week beyond tolerance. That week is not per-protocol
    # follow-up, so an event in it or later never counts. A woman who
    # deviates in week 6 stops at week 5, and an event in week 6 or 7 is
    # not counted.
    #
    # The deviation clips only when it comes strictly before every other
    # boundary. On a tie the other boundary labels the stop:
    # - an event at the same week counts, and the row is not censored;
    # - a death at the same week is a competing event, for the same reason;
    # - a record end or a gap at the same week is loss, because a person
    #   who is not observed cannot be seen to deviate;
    # - a planned end at the same week is complete follow-up, because the
    #   discordant week falls after it.
    data[, .deviation_clip := weeks_to_protocol_deviation]
    data[
      .deviation_clip >=
        pmin(
          weeks_to_event,
          weeks_to_death,
          .planned_end,
          .record_end,
          na.rm = TRUE
        ),
      .deviation_clip := NA_integer_
    ]
    # The death is in this minimum, so a record that ends at the death is
    # not loss. The skeleton holds no week after a death, so the two are then
    # the same number.
    data[,
      .first_planned_stop := pmin(
        weeks_to_event,
        weeks_to_death,
        .deviation_clip,
        .planned_end,
        na.rm = TRUE
      )
    ]
    data[,
      weeks_to_loss := data.table::fifelse(
        .record_end < .first_planned_stop,
        .record_end,
        NA_integer_
      )
    ]

    # A person-trial that deviates at time zero keeps no row after the
    # filter below. `s6_ipcw_pp()` fits its time-zero model on this record.
    self$time_zero_deviation <- .tte_time_zero_record(
      data,
      design,
      estimand,
      self$confounders_before_time_zero
    )

    # censor_week
    data[,
      censor_week := pmin(
        weeks_to_event,
        weeks_to_death,
        .deviation_clip,
        weeks_to_loss,
        .planned_end,
        na.rm = TRUE
      )
    ]

    # Clip the terminal row at the boundary, and keep every week before it.
    # A row that opens at or after the boundary contributes no exposure, so
    # it is dropped. Every retained row then has `tstop > tstart`, and
    # `log(person_weeks)` is finite in every offset model.
    .tte_rows <- which(
      is.na(data[["censor_week"]]) |
        data[[tstart_var]] < data[["censor_week"]]
    )
    data <- data[.tte_rows]
    new_tstop <- pmin(
      data[[tstop_var]],
      data[["censor_week"]],
      na.rm = TRUE
    )
    storage.mode(new_tstop) <- storage.mode(data[[tstop_var]])
    data.table::set(data, j = tstop_var, value = new_tstop)
    data.table::set(
      data,
      j = "person_weeks",
      value = new_tstop - data[[tstart_var]]
    )

    # event indicator
    is_event <- (new_tstop == data[["weeks_to_event"]]) %in% TRUE
    data.table::set(data, j = "event", value = as.integer(is_event))

    # The competing event: a death that stops follow-up without the outcome.
    # An outcome at the same week wins, so an all-cause death outcome leaves
    # no competing death. A death after an earlier stop has no row here.
    is_death <- !is_event & (new_tstop == data[["weeks_to_death"]]) %in% TRUE
    data.table::set(data, j = "event_death", value = as.integer(is_death))

    # The censoring indicator of each cause. The tie rule above leaves
    # `.deviation_clip` NA when a record end or a gap falls on the same
    # week, and `weeks_to_loss` is then set. `is.na(weeks_to_loss)` states
    # that rule again here, so the two causes never mark the same row.
    is_loss <- (new_tstop == data[["weeks_to_loss"]]) %in% TRUE
    is_deviation <- is.na(data[["weeks_to_loss"]]) &
      (new_tstop == data[[".deviation_clip"]]) %in% TRUE
    data.table::set(data, j = "censor_loss", value = as.integer(is_loss))
    data.table::set(
      data,
      j = "censor_deviation",
      value = as.integer(is_deviation)
    )
    # An event row is never a censoring. `.deviation_clip` and
    # `weeks_to_loss` above both stop strictly before the event and before
    # the death, so no such row matches them. This line keeps the IPCW models
    # from seeing a censoring where the trial ended in an event.
    data[event == 1L, `:=`(censor_loss = 0L, censor_deviation = 0L)]
    data[, censor_this_period := censor_loss + censor_deviation]

    # Clean up (.protocol_deviated only exists for the fallback read)
    tmp_cols <- intersect(
      c(
        ".max_tstop",
        ".record_end",
        ".first_planned_stop",
        ".protocol_deviated",
        ".deviation_clip",
        ".planned_end"
      ),
      names(data)
    )
    data[, (tmp_cols) := NULL]
    data.table::setorderv(data, c(design$id_var, design$tstop_var))

    self$data <- data
    self$steps_completed <- c(self$steps_completed, "prepare_outcome")
    return(invisible(self))
  }
)

# The input checks of s5_prepare_outcome(). It stops on `admin_censor_var`,
# on data that is not trial level, on a second run, and on an outcome the
# design does not declare.
.tte_s5_check_input <- function(design, data_level, steps_completed, outcome) {
  # admin_censor_var is stored by TTEDesign but has no implementation:
  # failing loudly beats silently skipping the administrative censoring
  # the caller asked for.
  if (!is.null(design$admin_censor_var)) {
    stop(
      "admin_censor_var is not implemented in s5_prepare_outcome(); ",
      "use admin_censor_isoyearweek instead",
      call. = FALSE
    )
  }
  if (data_level != "trial") {
    stop(
      "s5_prepare_outcome() requires trial level data.\n",
      "Current data_level: '",
      data_level,
      "'\n",
      "Hint: Pass ratio to TTEEnrollment$new() to convert person_week data to trial level.",
      call. = FALSE
    )
  }

  if ("prepare_outcome" %in% steps_completed) {
    stop(
      "s5_prepare_outcome() can only be run once per trial (it deletes rows)",
      call. = FALSE
    )
  }

  if (!outcome %in% design$outcome_vars) {
    stop(
      "outcome must be one of: ",
      paste(design$outcome_vars, collapse = ", "),
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# The column `weeks_to_event`, the exclusive stop of the first outcome of each
# person-trial.
.tte_s5_weeks_to_event <- function(data, design, outcome) {
  # `enroll()` writes the exact week of the outcome into
  # `weeks_to_event_<outcome>`, one column per outcome. Read it where it
  # exists. It is an exclusive stop on the same scale as
  # `weeks_to_protocol_deviation` and `weeks_to_record_end`, so the three
  # boundaries can be compared and the earliest one wins.
  #
  # A panel built outside `enroll()` carries no weekly boundary, so read
  # the outcome collapsed per follow-up interval instead. That read places
  # the event at the stop of its interval, which is what every release
  # before this one did.
  exact_event_col <- paste0("weeks_to_event_", outcome)
  if (exact_event_col %in% names(data)) {
    data.table::set(
      data,
      j = "weeks_to_event",
      value = as.integer(data[[exact_event_col]])
    )
  } else {
    # The interval can hold several rows, and its stop is that of the last one.
    data.table::set(
      data,
      j = "weeks_to_event",
      value = .tte_first_interval_stop(data, design, data[[outcome]])
    )
  }
  return(data)
}

# The column `weeks_to_death`, the exclusive stop of the week of death of each
# person-trial. It is NA for every person-trial when the design names no
# `death_var`, because no death is then known.
.tte_s5_weeks_to_death <- function(data, design) {
  death_col <- design$death_var
  if (is.null(death_col)) {
    data.table::set(data, j = "weeks_to_death", value = NA_integer_)
    return(data)
  }
  # `enroll()` writes the exact week.
  if ("weeks_to_death" %in% names(data)) {
    return(data)
  }
  if (!death_col %in% names(data)) {
    stop(
      "The design names the death column '",
      death_col,
      "', and the panel holds neither `weeks_to_death` nor that column.",
      call. = FALSE
    )
  }
  # A panel without the weekly boundary. The death takes the stop of its
  # follow-up interval, as `.tte_s5_weeks_to_event()` places the outcome.
  data.table::set(
    data,
    j = "weeks_to_death",
    value = as.integer(.tte_first_interval_stop(
      data,
      design,
      data[[death_col]]
    ))
  )
  return(data)
}

# The stop of the first follow-up interval in which `mark` is 1, for each row of
# `data`. It is NA for a person-trial without such an interval.
.tte_first_interval_stop <- function(data, design, mark) {
  tt_id <- tt_stop <- NULL # nolint
  ids <- data[[design$id_var]]
  stop_week <- data[[design$tstop_var]]
  marked <- which(mark == 1)
  if (length(marked) == 0L) {
    return(rep(NA_integer_, nrow(data)))
  }
  last <- .tte_interval_last_row(data, design)
  first <- data.table::data.table(
    tt_id = ids[marked],
    tt_stop = stop_week[last[marked]]
  )[, list(tt_stop = min(tt_stop)), by = tt_id]
  return(first$tt_stop[match(ids, first$tt_id)])
}

# The column `weeks_to_protocol_deviation`. It is NA for the
# intention-to-treat estimand.
.tte_s5_weeks_to_deviation <- function(data, design, estimand) {
  # ITT keeps follow-up through treatment switching, so deviation never
  # censors and no switch variable is needed -- set it to NA so it drops
  # out of every pmin below and out of the censor_this_period indicator.
  # Both estimands still stop at an observation gap. `.record_end` below
  # reads it from `weeks_to_observation_gap`.
  # PP requires time_treatment_var and censors at the deviation.
  if (estimand == "itt") {
    data[, weeks_to_protocol_deviation := NA_integer_]
  } else {
    if (is.null(design$time_treatment_var)) {
      stop(
        "design must have time_treatment_var for per-protocol censoring analysis",
        call. = FALSE
      )
    }
    if (!"weeks_to_protocol_deviation" %in% names(data)) {
      # A panel built outside `enroll()` carries no weekly boundary, so
      # read the value collapsed per follow-up interval instead. That read
      # cannot see a switch inside an interval, and it is why
      # `.tte_deviation_boundary()`
      # exists. It stays here for a caller who hands in trial data
      # directly. It stops at the start of the first discordant interval,
      # the left edge, as the weekly read does. An interval of several rows is
      # discordant when its last row is.
      assigned <- data[[design$treatment_var]]
      current <- data[[design$time_treatment_var]][
        .tte_interval_last_row(data, design)
      ]
      data.table::set(
        data,
        j = ".protocol_deviated",
        value = data.table::fcase(
          assigned == TRUE & (current == FALSE | is.na(current)) , TRUE ,
          assigned == FALSE & (current == TRUE | is.na(current)) , TRUE ,
          default = FALSE
        )
      )
      id_var <- design$id_var
      data[,
        weeks_to_protocol_deviation := {
          if (any(.protocol_deviated)) {
            min(.SD[[1L]][.protocol_deviated])
          } else {
            NA_integer_
          }
        },
        by = c(id_var),
        .SDcols = design$tstart_var
      ]
    }
  }
  return(data)
}

# The column `weeks_to_admin_end`, the exclusive stop at the administrative
# end. It warns on the trials that enter at or after that week.
.tte_s5_weeks_to_admin_end <- function(data, design) {
  if (!is.null(design$admin_censor_isoyearweek)) {
    if (!"isoyearweek" %in% names(data)) {
      stop(
        "admin_censor_isoyearweek requires 'isoyearweek' column in data",
        call. = FALSE
      )
    }
    study_end_date <- cstime::isoyearweek_to_last_date(
      design$admin_censor_isoyearweek
    )
    id_var <- design$id_var
    data[,
      .baseline_isoyearweek := isoyearweek[.SD[[1L]] == 0][1],
      by = c(id_var),
      .SDcols = design$tstart_var
    ]
    baseline_date <- cstime::isoyearweek_to_last_date(
      data[[".baseline_isoyearweek"]]
    )
    data.table::set(
      data,
      j = "weeks_to_admin_end",
      value = as.integer(difftime(
        study_end_date,
        baseline_date,
        units = "weeks"
      ))
    )
    data[, .baseline_isoyearweek := NULL]

    # `difftime()` measures last date to last date, so it counts the whole
    # weeks BETWEEN the two. The person is under study to the end of the
    # administrative week itself, and `tstart = 0` opens at the START of
    # the baseline week. The stop is therefore one week later.
    data[, weeks_to_admin_end := weeks_to_admin_end + 1L]

    # The end is exact. It is not rounded to an interval boundary, so a
    # trial that enters two weeks before it keeps those two weeks instead of
    # losing them. Only a trial that enters at or after the administrative
    # week now has nothing to contribute.
    n_dropped <- data.table::uniqueN(
      data[[id_var]][which(data[["weeks_to_admin_end"]] <= 0L)]
    )
    if (n_dropped > 0) {
      warning(
        n_dropped,
        " trial(s) will be dropped (entered at or after ",
        "admin_censor_isoyearweek)",
        call. = FALSE
      )
    }
  } else {
    data[, weeks_to_admin_end := NA_integer_]
  }
  return(data)
}
