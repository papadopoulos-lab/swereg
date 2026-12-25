# =============================================================================
# The minimum-events rule at s3: expected events per follow-up year, and
# withholding
# =============================================================================
# s3 cuts the follow-up of each ETT into follow-up years of
# `.HORIZON_WINDOW_WEEKS` weeks. The last window ends at the ETT's
# `follow_up` and can be partial. In each window, the expected events of an
# arm are computed under the null: the pooled weighted rate of both arms
# times the weighted person-time of that arm. A window passes when both arms
# reach `min_expected_events_per_arm_per_year`.
#
# The reportable horizon is the end of the last window before the first
# failing window. When a window fails, s3 withholds the incidence rate
# ratio, the risk ratio, the risk difference and the number needed to treat
# of that estimand. Events, person-years, rates and the risk curves stay, and
# so does the risk difference for death.
#
# The decision depends on the observed events through the pooled rate. It
# is a prespecified reporting rule. It is not a precision guarantee.
#
# A part-year ETT has a follow-up that is not a multiple of 52 weeks. Its
# per-protocol decision is the decision of its source ETT: the ETT of the same
# enrollment and outcome at the next whole year. The grid holds that ETT, as
# a horizon-only ETT when the spec has no follow-up of that length. The record
# of the part-year ETT keeps its own window table.
#
# An enrollment that sets `minimum_events_rule_exempt: true` is exempt. s3
# computes and stores the decision of its ETTs, and withholds none of their
# estimates. Their status is `.HORIZON_STATUS_EXEMPT`.
#
# The RD worker item of `.s3_ett_dispatch()` computes the window table
# outside `safe_call()`, so an error stops the item. The parent merge in
# `$s3_analyze()` calls `.s3_apply_horizon_rule()`, which stops when an ETT
# has no decision.
# =============================================================================

# The width of one window, in weeks. A package constant, not a spec value.
.HORIZON_WINDOW_WEEKS <- 52L

# The start of every `interval_status` and `horizon_status` value that the
# rule writes for a withheld estimand. Match it with `startsWith()`.
.HORIZON_STATUS_PREFIX <- "below minimum-events rule"

# The `horizon_status` of an estimand whose windows all pass.
.HORIZON_STATUS_PASS <- "all windows pass"

# The `horizon_status` of every estimand of an ETT whose enrollment sets
# `minimum_events_rule_exempt: true`. It does not start with
# `.HORIZON_STATUS_PREFIX`, so `.tte_horizon_withheld()` reads it as reported.
.HORIZON_STATUS_EXEMPT <- "exempt from minimum-events rule"

# The cuts that `max_passing_cut` reports: the largest of them at which an
# estimand would still pass. A coarse grid, so the workbooks never show the
# expected events themselves.
.HORIZON_CUT_GRID <- c(1, 2, 3, 4, 5, 10, 20)

# The decision fields of a horizon record. The intention-to-treat record
# takes these from the per-protocol record.
.HORIZON_DECISION_FIELDS <- c(
  "reportable_weeks",
  "withheld",
  "fail_lo",
  "fail_hi",
  "fail_arm",
  "status",
  "max_passing_cut",
  "exempt",
  "by_year"
)

# The result slots of each estimand that the rule withholds. The subgroup
# and interaction-test slots end in `_pp` or `_itt`, and
# `.tte_horizon_withhold()` finds them by that suffix. Per-protocol has two
# risk differences, one on each weight. The record of the truncated weight
# withholds both.
.HORIZON_SLOTS <- list(
  pp = list(
    irr = c("irr_pp_trunc", "irr_pp"),
    rd = c("rd_pp_trunc", "rd_pp"),
    curve = c("rd_curve_pp_trunc", "rd_curve_pp")
  ),
  # Intention-to-treat has the same two weights, `ipw_trunc` and `ipw`. The
  # stored `horizon_itt` withholds both.
  itt = list(
    irr = c("irr_itt", "irr_itt_untrunc"),
    rd = c("rd_itt", "rd_itt_untrunc"),
    curve = c("rd_curve_itt", "rd_curve_itt_untrunc")
  )
)

# The weight on which s3 computes the horizon record of each estimand. The
# risk-difference item on any other weight computes no record and returns
# none. So the stored `horizon_pp` is the record of the truncated weight,
# whatever the order of the items.
.HORIZON_WEIGHTS <- c(pp = "analysis_weight_pp_trunc", itt = "ipw_trunc")


#' Does the spec exempt an enrollment from the minimum-events rule?
#'
#' An enrollment is exempt when it sets `minimum_events_rule_exempt: true`.
#' An enrollment without the key, and an id that the spec does not hold, are
#' not exempt. `tteplan_read_spec()` refuses every value that is not one
#' logical.
#'
#' @param spec `plan$spec`, or `NULL`.
#' @param enrollment_id The enrollment id, compared as text.
#' @return `TRUE` or `FALSE`.
#' @noRd
.tte_enrollment_rule_exempt <- function(spec, enrollment_id) {
  if (length(enrollment_id) != 1L || is.na(enrollment_id)) {
    return(FALSE)
  }
  for (enr in spec$enrollments %||% list()) {
    if (identical(as.character(enr$id), as.character(enrollment_id))) {
      return(isTRUE(enr[["minimum_events_rule_exempt"]]))
    }
  }
  return(FALSE)
}


#' The names of the enrollments that the spec exempts, in spec order
#'
#' An exempt enrollment without a `name` is named by its id.
#'
#' @param spec `plan$spec`.
#' @return A character vector, empty when no enrollment is exempt.
#' @noRd
.tte_exempt_enrollment_names <- function(spec) {
  out <- character(0)
  for (enr in spec$enrollments %||% list()) {
    if (isTRUE(enr[["minimum_events_rule_exempt"]])) {
      nm <- enr$name
      ok <- is.character(nm) && length(nm) == 1L && !is.na(nm) && nzchar(nm)
      out <- c(out, if (ok) nm else as.character(enr$id))
    }
  }
  return(out)
}


#' The sentence of the generated prose that names the exempt enrollments
#'
#' TARGET item 6h, the OSF Inference criteria field and the Analysis plan
#' row of the protocol table each carry it after their withholding sentence.
#'
#' @param spec `plan$spec`.
#' @return A character(1) that ends with a full stop, or `NULL` when no
#'   enrollment is exempt.
#' @noRd
.tte_exempt_rule_sentence <- function(spec) {
  nm <- .tte_exempt_enrollment_names(spec)
  if (length(nm) == 0L) {
    return(NULL)
  }
  return(paste0(
    "The specification exempts ",
    .osf_and(nm),
    " from the rule, so the rule withholds none of ",
    if (length(nm) == 1L) "its" else "their",
    " estimates."
  ))
}


#' Is a stored status a status of the minimum-events rule?
#'
#' @param status Character vector, `NULL` allowed.
#' @return A logical vector as long as `status`. `NA` gives `FALSE`.
#' @noRd
.tte_horizon_withheld <- function(status) {
  status <- as.character(status)
  return(
    !is.na(status) & startsWith(status, .HORIZON_STATUS_PREFIX)
  )
}


#' One numeric column of a panel, checked for missing and non-finite values
#'
#' @param data The panel.
#' @param col Character(1), the column name.
#' @param what Character(1), the role of the column for the message.
#' @return The column as a double vector.
#' @noRd
.tte_horizon_col <- function(data, col, what) {
  if (!col %in% names(data)) {
    stop(
      "minimum-events rule: the ",
      what,
      " column '",
      col,
      "' is not in the panel.",
      call. = FALSE
    )
  }
  x <- suppressWarnings(as.numeric(data[[col]]))
  bad <- sum(!is.finite(x))
  if (bad > 0L) {
    stop(
      "minimum-events rule: the ",
      what,
      " column '",
      col,
      "' holds a missing or non-finite value on ",
      bad,
      " row(s). The expected events cannot be computed.",
      call. = FALSE
    )
  }
  return(x)
}


#' Weighted person-time, events and expected events per window and arm
#'
#' The window table of the minimum-events rule, for one ETT and one weight.
#' Rows are
#' half-open `(tstart, tstop]`. In each window, a row adds its weight times
#' the weeks of its interval inside the window, divided by 52.25, to the
#' weighted person-years. Its event counts in the window that holds its
#' `tstop`.
#'
#' The expected events of an arm are `rate_pooled * py_weighted`. An arm's own
#' events enter only through the pooled rate. A window with no pooled
#' person-time has a pooled rate of 0, and expected events of 0 in both arms.
#'
#' @param data The analysis panel, one row per person-trial interval.
#' @param weight_col Character(1), the weight column of the estimand.
#' @param follow_up Numeric(1), the follow-up of the ETT, in weeks. The last
#'   window ends here.
#' @param rule A list holding `min_expected_events`, the value of the spec
#'   key `min_expected_events_per_arm_per_year`. The stored horizon record
#'   keeps this field name, so a plan saved by swereg 27.2.14 still loads.
#' @param treatment_var Character(1), the arm column. `TRUE` is the
#'   intervention arm.
#' @param tstart_var,tstop_var,event_var Character(1), the column names of
#'   the interval start, the interval stop and the event indicator.
#' @return A data.table with one row per window and arm: `window_lo`,
#'   `window_hi`, `arm` (`"intervention"` or `"comparator"`), `py_weighted`,
#'   `events_weighted`, `rate_pooled`, `events_expected` and `pass`. `pass`
#'   is the decision of the window, so both arm rows of a window carry the
#'   same value.
#' @noRd
.tte_horizon_windows <- function(
  data,
  weight_col,
  follow_up,
  rule,
  treatment_var,
  tstart_var = "tstart",
  tstop_var = "tstop",
  event_var = "event"
) {
  follow_up <- suppressWarnings(as.numeric(follow_up))
  if (length(follow_up) != 1L || !is.finite(follow_up) || follow_up <= 0) {
    stop(
      "minimum-events rule: follow_up MUST be one finite number of weeks above 0.",
      call. = FALSE
    )
  }
  if (!is.list(rule) || is.null(rule[["min_expected_events"]])) {
    stop(
      "minimum-events rule: the rule MUST be a list that holds ",
      "min_expected_events.",
      call. = FALSE
    )
  }
  .tte_check_min_expected_events(rule[["min_expected_events"]])
  min_events <- as.numeric(rule[["min_expected_events"]])
  if (!treatment_var %in% names(data)) {
    stop(
      "minimum-events rule: the arm column '",
      treatment_var,
      "' is not in the panel.",
      call. = FALSE
    )
  }
  arm <- as.logical(data[[treatment_var]])
  if (anyNA(arm)) {
    stop(
      "minimum-events rule: the arm column '",
      treatment_var,
      "' holds a missing value.",
      call. = FALSE
    )
  }
  w <- .tte_horizon_col(data, weight_col, "weight")
  t0 <- .tte_horizon_col(data, tstart_var, "interval start")
  t1 <- .tte_horizon_col(data, tstop_var, "interval stop")
  ev <- .tte_horizon_col(data, event_var, "event")

  width <- .HORIZON_WINDOW_WEEKS
  k <- seq_len(ceiling(follow_up / width))
  lo <- as.numeric((k - 1L) * width)
  hi <- pmin(k * width, follow_up)

  rows <- lapply(seq_along(k), function(i) {
    overlap <- pmax(0, pmin(t1, hi[i]) - pmax(t0, lo[i]))
    in_window <- t1 > lo[i] & t1 <= hi[i]
    py <- c(sum(w[arm] * overlap[arm]), sum(w[!arm] * overlap[!arm])) / 52.25
    events <- c(
      sum(w[arm & in_window] * ev[arm & in_window]),
      sum(w[!arm & in_window] * ev[!arm & in_window])
    )
    rate_pooled <- if (sum(py) > 0) sum(events) / sum(py) else 0
    events_expected <- rate_pooled * py
    return(data.table::data.table(
      window_lo = lo[i],
      window_hi = hi[i],
      arm = c("intervention", "comparator"),
      py_weighted = py,
      events_weighted = events,
      rate_pooled = rate_pooled,
      events_expected = events_expected,
      pass = all(events_expected >= min_events)
    ))
  })
  return(data.table::rbindlist(rows))
}


#' Decide the reportable horizon from a window table
#'
#' @param windows The table `.tte_horizon_windows()` returns.
#' @param rule The rule it was computed with, a list holding
#'   `min_expected_events`.
#' @return A named list. `reportable_weeks` is the end of the last window
#'   before the first failing window. It is 0 when the first window fails,
#'   and the follow-up when no window fails. `withheld` is `TRUE` when a
#'   window fails. `fail_lo` and `fail_hi` name the first failing window.
#'   `fail_arm` names the arm that failed it: `"intervention"`,
#'   `"comparator"` or `"both"`. The three are `NA` when no window fails.
#'   `status` is the `horizon_status`. `max_passing_cut` is the largest cut
#'   of `.HORIZON_CUT_GRID` at which every window would pass, or `NA` when
#'   none would.
#' @noRd
.tte_horizon_decision <- function(windows, rule) {
  min_events <- as.numeric(rule[["min_expected_events"]])
  max_passing_cut <- .tte_horizon_max_passing_cut(windows$events_expected)
  win <- unique(windows[, c("window_lo", "window_hi", "pass"), with = FALSE])
  fail <- which(!win$pass)
  if (length(fail) == 0L) {
    return(list(
      reportable_weeks = max(win$window_hi),
      withheld = FALSE,
      fail_lo = NA_real_,
      fail_hi = NA_real_,
      fail_arm = NA_character_,
      status = .HORIZON_STATUS_PASS,
      max_passing_cut = max_passing_cut
    ))
  }
  first <- win[fail[1L]]
  in_first <- windows$window_lo == first$window_lo
  low <- windows$arm[in_first & windows$events_expected < min_events]
  arm <- if (length(low) == 1L) low else "both"
  weeks <- function(x) format(x, trim = TRUE, scientific = FALSE)
  return(list(
    reportable_weeks = first$window_lo,
    withheld = TRUE,
    fail_lo = first$window_lo,
    fail_hi = first$window_hi,
    fail_arm = arm,
    status = paste0(
      .HORIZON_STATUS_PREFIX,
      ": ",
      if (arm == "both") "both arms" else paste(arm, "arm"),
      ", weeks ",
      weeks(first$window_lo),
      "-",
      weeks(first$window_hi)
    ),
    max_passing_cut = max_passing_cut
  ))
}


#' The largest cut of the grid at which every window would pass
#'
#' A window passes at cut k when the expected events of both arms reach k.
#' So every window passes at k exactly when the smallest expected events
#' reach k.
#'
#' @param events_expected Numeric vector, the expected events of every window
#'   and arm.
#' @return Numeric(1), a value of `.HORIZON_CUT_GRID`, or `NA` when the
#'   smallest expected events are below the smallest cut.
#' @noRd
.tte_horizon_max_passing_cut <- function(events_expected) {
  ok <- .HORIZON_CUT_GRID[.HORIZON_CUT_GRID <= min(events_expected)]
  if (length(ok) == 0L) {
    return(NA_real_)
  }
  return(max(ok))
}


#' The decision of the rule up to each whole follow-up year
#'
#' Year k covers every window that ends at or before week `52 * k`. The
#' partial last window ends at the follow-up, so it is in the last year.
#' The Minimum events sheets read row k for a year that has no ETT of its
#' own.
#'
#' @param windows The table `.tte_horizon_windows()` returns. It MUST hold
#'   `events_expected`.
#' @return A data.table with one row per year, 1 to the number of windows.
#'   It has three columns: `year`, `reportable` and `max_passing_cut`.
#'   `reportable` is `TRUE` when every window of the year passes.
#'   `max_passing_cut` is `.tte_horizon_max_passing_cut()` over the expected
#'   events of those windows. The table holds no expected events.
#' @noRd
.tte_horizon_by_year <- function(windows) {
  width <- .HORIZON_WINDOW_WEEKS
  years <- seq_len(ceiling(max(windows$window_hi) / width))
  rows <- lapply(years, function(k) {
    sel <- windows$window_hi <= width * k
    return(data.table::data.table(
      year = k,
      reportable = all(windows$pass[sel]),
      max_passing_cut = .tte_horizon_max_passing_cut(
        windows$events_expected[sel]
      )
    ))
  })
  return(data.table::rbindlist(rows))
}


#' Give the intention-to-treat record the per-protocol decision
#'
#' The intention-to-treat estimate of an ETT is reported exactly when its
#' per-protocol estimate is, to the same horizon. The record keeps its own
#' window table, and `decided_by` is `"pp"`.
#'
#' @param pp,itt The horizon records of the two estimands of one ETT.
#' @return `itt`, with the decision fields of `pp`.
#' @noRd
.tte_horizon_follow_pp <- function(pp, itt) {
  for (f in .HORIZON_DECISION_FIELDS) {
    itt[f] <- list(pp[[f]])
  }
  itt$decided_by <- "pp"
  return(itt)
}


#' The horizon record of one ETT and one estimand
#'
#' The RD worker item computes it and returns it as `horizon_<estimand>`. The
#' record holds the rule that made the decision, so the writers can refuse a
#' result that a different rule judged.
#'
#' The record keeps the computed decision of the rule for every ETT:
#' `reportable_weeks`, `withheld`, the `fail_*` fields and `max_passing_cut`.
#' `rule$exempt` and `exempt` are `TRUE` when the rule holds `exempt = TRUE`,
#' that is, when the spec exempts the enrollment of the ETT. An exempt record
#' then has the status `.HORIZON_STATUS_EXEMPT`, which carries no
#' `.HORIZON_STATUS_PREFIX`. A record that is not exempt has `exempt = FALSE`.
#' Its `rule` holds no `exempt`, and its status is the status of
#' `.tte_horizon_decision()`. So it is the record of swereg 27.3.0 with one
#' more field.
#'
#' @param data,weight_col,follow_up,treatment_var,tstart_var,tstop_var
#'   As for `.tte_horizon_windows()`.
#' @param rule A list holding `min_expected_events` and, optionally,
#'   `exempt`. A missing `exempt` counts as `FALSE`.
#' @return A named list: `rule` (`min_expected_events`, and `exempt = TRUE`
#'   for an exempt record), `weight_col`, `follow_up`, `windows`, the fields
#'   of `.tte_horizon_decision()`, `exempt`, and `by_year`, the table of
#'   `.tte_horizon_by_year()`. `by_year` is a decision field, so the
#'   intention-to-treat record takes the `by_year` of the per-protocol
#'   record.
#' @noRd
.tte_horizon_record <- function(
  data,
  weight_col,
  follow_up,
  rule,
  treatment_var,
  tstart_var = "tstart",
  tstop_var = "tstop"
) {
  windows <- .tte_horizon_windows(
    data,
    weight_col,
    follow_up,
    rule,
    treatment_var,
    tstart_var,
    tstop_var
  )
  exempt <- isTRUE(rule$exempt)
  decision <- .tte_horizon_decision(windows, rule)
  if (exempt) {
    decision$status <- .HORIZON_STATUS_EXEMPT
  }
  decision$exempt <- exempt
  decision$by_year <- .tte_horizon_by_year(windows)
  # The rule of a record that is not exempt is the rule of swereg 27.3.0.
  # `.tte_assert_horizon_rule_current()` reads a missing `exempt` as FALSE.
  stored_rule <- list(
    min_expected_events = as.numeric(rule$min_expected_events)
  )
  if (exempt) {
    stored_rule$exempt <- TRUE
  }
  return(c(
    list(
      rule = stored_rule,
      weight_col = weight_col,
      follow_up = as.numeric(follow_up),
      windows = windows
    ),
    decision
  ))
}


# Is `x` a data.table with at least one row?
.tte_horizon_is_table <- function(x) {
  return(data.table::is.data.table(x) && nrow(x) > 0L)
}

# Replace each of `slots` of `res` that holds a table with `f()` of the table.
.tte_horizon_map_tables <- function(res, slots, f) {
  for (s in slots) {
    if (.tte_horizon_is_table(res[[s]])) {
      res[[s]] <- f(res[[s]])
    }
  }
  return(res)
}

# A copy of the table `x`, with each of `cols` that it holds set to `NA`.
.tte_horizon_na_cols <- function(x, cols) {
  x <- data.table::copy(x)
  for (nm in intersect(cols, names(x))) {
    data.table::set(x, j = nm, value = NA_real_)
  }
  return(x)
}

.HORIZON_RATIO_COLS <- c("IRR", "IRR_lower", "IRR_upper", "IRR_pvalue")

# Withhold one rate ratio table.
.tte_horizon_withhold_irr <- function(x) {
  v <- .tte_horizon_na_cols(x, .HORIZON_RATIO_COLS)
  data.table::set(v, j = "irr_estimable", value = FALSE)
  return(v)
}

# Withhold the rows of one curve that lie past the reportable weeks.
.tte_horizon_withhold_curve <- function(curve, record) {
  time_col <- setdiff(names(curve), .ACC_CURVE_KNOWN_COLS)
  time_col <- if ("tstop" %in% time_col) "tstop" else time_col[1L]
  return(.tte_rd_withhold_rows(
    data.table::copy(curve),
    curve[[time_col]] > record$reportable_weeks,
    record$status
  ))
}

# Withhold one stratified rate ratio table and its interaction attributes.
.tte_horizon_withhold_subgroup <- function(x) {
  v <- .tte_horizon_na_cols(x, .HORIZON_RATIO_COLS)
  if ("irr_estimable" %in% names(v)) {
    data.table::set(v, j = "irr_estimable", value = FALSE)
  }
  for (a in c("em_pvalue", "ratio_of_irrs")) {
    if (!is.null(attr(v, a))) data.table::setattr(v, a, NA_real_)
  }
  return(v)
}

# Withhold one interaction test.
.tte_horizon_withhold_emtest <- function(em) {
  for (nm in c("p_value", "ratio_of_irrs", "ratio_lower", "ratio_upper")) {
    if (!is.null(em[[nm]])) em[[nm]] <- NA_real_
  }
  if (.tte_horizon_is_table(em$interaction_coefs)) {
    em$interaction_coefs <- .tte_horizon_na_cols(
      em$interaction_coefs,
      c("estimate", "se", "p")
    )
  }
  return(em)
}

#' Withhold the effect estimates of one estimand of one ETT result
#'
#' Sets the ratios, the risk differences for the outcome and the numbers needed to treat of
#' the estimand to `NA`, with its subgroup estimates and tests. For
#' per-protocol that is the slots of both weights in `.HORIZON_SLOTS$pp`, and
#' `record` is the record of the truncated weight. Events,
#' person-years, rates, risks and the risk difference for death stay. A skip envelope stays
#' as it is.
#'
#' @param res One element of `plan$results_ett`.
#' @param estimand Character(1), `"pp"` or `"itt"`.
#' @param record The horizon record of that estimand.
#' @return `res`, with the estimates withheld.
#' @noRd
.tte_horizon_withhold <- function(res, estimand, record) {
  slots <- .HORIZON_SLOTS[[estimand]]
  res <- .tte_horizon_map_tables(res, slots$irr, .tte_horizon_withhold_irr)
  res <- .tte_horizon_map_tables(res, slots$rd, function(x) {
    return(.tte_rd_withhold_rows(data.table::copy(x), TRUE, record$status))
  })
  res <- .tte_horizon_map_tables(res, slots$curve, function(x) {
    return(.tte_horizon_withhold_curve(x, record))
  })
  sfx <- paste0("_", estimand, "$")
  res <- .tte_horizon_map_tables(
    res,
    grep(paste0("^subgroup_.+", sfx), names(res), value = TRUE),
    .tte_horizon_withhold_subgroup
  )
  for (s in grep(paste0("^emtest_.+", sfx), names(res), value = TRUE)) {
    em <- res[[s]]
    if (is.list(em) && !isTRUE(em$skipped)) {
      res[[s]] <- .tte_horizon_withhold_emtest(em)
    }
  }
  # The risk differences by subgroup: every level, with the status of the ETT.
  return(.tte_horizon_map_tables(
    res,
    grep(paste0("^rdsub_.+", sfx), names(res), value = TRUE),
    function(x) {
      status <- rep(record$status, nrow(x))
      names(status) <- as.character(x[["level"]])
      return(.tte_rd_sg_withhold(x, status, record$status))
    }
  ))
}


#' The source ETT of each part-year ETT of a grid
#'
#' A part-year ETT has a `follow_up` that is not a multiple of
#' `.HORIZON_WINDOW_WEEKS`. Its source ETT has the same `enrollment_id` and
#' `outcome_name`, and a `follow_up` of the next whole year.
#'
#' @param ett The ETT grid, `plan$ett`, or `NULL`.
#' @return A list keyed by the id of each part-year ETT, empty for `NULL`.
#'   Each element holds three fields. `ett_id` is the id of the source ETT,
#'   or `NA` when the grid holds none. `weeks` is the follow-up of the next
#'   whole year. `follow_up` is the follow-up of the part-year ETT.
#' @noRd
.tte_horizon_sources <- function(ett) {
  out <- list()
  if (is.null(ett) || nrow(ett) == 0L) {
    return(out)
  }
  width <- .HORIZON_WINDOW_WEEKS
  fu <- as.numeric(ett$follow_up)
  for (i in which(fu %% width != 0)) {
    weeks <- ceiling(fu[i] / width) * width
    k <- which(
      ett$enrollment_id == ett$enrollment_id[i] &
        ett$outcome_name == ett$outcome_name[i] &
        fu == weeks
    )
    out[[as.character(ett$ett_id[i])]] <- list(
      ett_id = if (length(k) == 1L) {
        as.character(ett$ett_id[k])
      } else {
        NA_character_
      },
      weeks = weeks,
      follow_up = fu[i]
    )
  }
  return(out)
}


#' Give the per-protocol record of a part-year ETT the decision of its source
#'
#' Every field of `.HORIZON_DECISION_FIELDS` comes from the per-protocol
#' record of the source ETT. So `by_year`, `max_passing_cut`, `fail_lo`,
#' `fail_hi`, `fail_arm` and `status` describe the source follow-up, and
#' `decided_by_ett` and `decided_by_weeks` say so. Only `reportable_weeks`
#' is clipped, to the follow-up of the part-year ETT. The record keeps its own
#' `rule`, `weight_col`, `follow_up` and `windows`.
#'
#' @param rec The per-protocol horizon record of the part-year ETT.
#' @param src The per-protocol horizon record of the source ETT, or `NULL`.
#' @param eid Character(1), the id of the part-year ETT.
#' @param source One element of `.tte_horizon_sources()`.
#' @param where Character(1), the method name for the message.
#' @return `rec`, with the decision of the source.
#' @noRd
.tte_horizon_from_source <- function(rec, src, eid, source, where) {
  w <- if (is.list(src)) src$withheld else NULL
  if (!is.logical(w) || length(w) != 1L || is.na(w)) {
    stop(
      where,
      ": ETT ",
      eid,
      " has a follow-up of ",
      source$follow_up,
      " weeks, which is not a whole number of years. Its estimate is ",
      "reported when the minimum-events rule passes at ",
      source$weeks,
      " weeks, in ",
      if (is.na(source$ett_id)) {
        paste0(
          "an ETT of the same enrollment and outcome. The ETT grid holds no ",
          "such ETT. Rebuild the plan from the spec"
        )
      } else {
        paste0(
          "ETT ",
          source$ett_id,
          ". The plan holds no decision of the rule for ETT ",
          source$ett_id,
          ". Run $s3_analyze() on ETT ",
          source$ett_id,
          " first"
        )
      },
      ".",
      call. = FALSE
    )
  }
  for (f in .HORIZON_DECISION_FIELDS) {
    rec[f] <- list(src[[f]])
  }
  rec$reportable_weeks <- min(
    as.numeric(src$reportable_weeks),
    source$follow_up
  )
  rec$decided_by_ett <- source$ett_id
  rec$decided_by_weeks <- source$weeks
  return(rec)
}


#' Apply the horizon decisions of an s3 run to the stored results
#'
#' The parent merge of `$s3_analyze()` calls it after it stores every worker
#' return. It stops when an ETT of the run has no horizon record for an
#' estimand. A failed or skipped RD worker can then never leave reported
#' estimates behind. The intention-to-treat record then takes the
#' per-protocol decision, through `.tte_horizon_follow_pp()`.
#'
#' A part-year ETT of `ett_ids` first takes the per-protocol decision of its
#' source ETT, through `.tte_horizon_from_source()`. The function reads the
#' source in the whole of `results_ett`, so the source MAY come from an
#' earlier run. It runs two passes. Pass 1 applies the rule to every ETT of
#' `ett_ids` that is not part-year. Pass 2 applies it to the part-year ETTs.
#'
#' It withholds an estimand when its record has `withheld = TRUE` and is not
#' exempt. An exempt record keeps `withheld = TRUE` when the rule fails, and
#' the function withholds none of its estimates.
#'
#' After that, `.s3_apply_subgroup_rule()` applies the rule to each subgroup
#' level of the ETT.
#'
#' @param results_ett `plan$results_ett`.
#' @param ett_ids Character vector, the ETTs this run computed.
#' @param ett The ETT grid, `plan$ett`. `$s3_analyze()` passes it. The
#'   default `NULL` holds no part-year ETT, for a caller that builds the
#'   records by hand.
#' @return `results_ett`, with every withheld estimand withheld.
#' @noRd
.s3_apply_horizon_rule <- function(results_ett, ett_ids, ett = NULL) {
  sources <- .tte_horizon_sources(ett)
  part <- ett_ids %in% names(sources)
  # Pass 1, then pass 2. The source of a part-year ETT is never part-year.
  for (eid in c(ett_ids[!part], ett_ids[part])) {
    res <- results_ett[[eid]]
    .s3_assert_horizon_decided(res, eid)
    src <- sources[[eid]]
    src_res <- if (is.null(src)) NULL else results_ett[[src$ett_id]]
    if (!is.null(src)) {
      res$horizon_pp <- .tte_horizon_from_source(
        res$horizon_pp,
        results_ett[[src$ett_id]]$horizon_pp,
        eid,
        src,
        "s3_analyze()"
      )
    }
    res <- .s3_withhold_ett_estimands(res)
    # The per-level rule, after the rule of the whole ETT.
    res <- .s3_apply_subgroup_rule(res, eid, src, src_res, "s3_analyze()")
    results_ett[[eid]] <- res
  }
  return(results_ett)
}


#' Stop when one ETT result has no horizon decision for an estimand
#'
#' @param res The stored result of one ETT.
#' @param eid Character(1), its ETT id, for the message.
#' @return `invisible(NULL)`.
#' @noRd
.s3_assert_horizon_decided <- function(res, eid) {
  for (est in names(.TTE_ESTIMANDS)) {
    rec <- res[[paste0("horizon_", est)]]
    if (!is.list(rec) || !is.logical(rec$withheld) || is.na(rec$withheld)) {
      stop(
        "s3_analyze(): ETT ",
        eid,
        " has no decision of the minimum-events rule for the ",
        .TTE_ESTIMANDS[[est]],
        " estimand. Its risk-difference worker failed or was skipped, ",
        "so its estimates cannot be reported. Fix the cause and rerun ",
        "$s3_analyze().",
        call. = FALSE
      )
    }
  }
  return(invisible(NULL))
}


#' Withhold each estimand of one ETT result that the rule withholds
#'
#' The intention-to-treat record first takes the per-protocol decision,
#' through `.tte_horizon_follow_pp()`. An exempt record withholds nothing.
#'
#' @param res The stored result of one ETT, with a decision for each
#'   estimand.
#' @return `res`, with every withheld estimand withheld.
#' @noRd
.s3_withhold_ett_estimands <- function(res) {
  res$horizon_itt <- .tte_horizon_follow_pp(res$horizon_pp, res$horizon_itt)
  for (est in names(.TTE_ESTIMANDS)) {
    rec <- res[[paste0("horizon_", est)]]
    if (rec$withheld && !isTRUE(rec$exempt)) {
      res <- .tte_horizon_withhold(res, est, rec)
    }
  }
  return(res)
}


# ---- The rule per subgroup level --------------------------------------------
# s3 judges each level of each subgroup variable by the rule on its own. The
# record of a level is `.tte_horizon_record()` on the rows of that level, so
# each level gets its own pooled rate. A level that fails loses its rate
# ratio, its risks, its risk difference and its risk ratio. The two tests of
# effect modification of its variable are withheld too. The
# `"all"` row of the stratified table follows the decision of the whole ETT
# only.

#' The result slot of the per-level records of one subgroup variable
#'
#' The name MUST NOT match `^(subgroup|emtest)_(.+)_(pp|itt)$`, the pattern
#' of `.acc_subgroup_key()`.
#'
#' @param subgroup_var Character(1), the subgroup column.
#' @param estimand Character(1), `"pp"` or `"itt"`.
#' @return Character(1), `hsub_<subgroup_var>_<estimand>`.
#' @noRd
.tte_horizon_subgroup_slot <- function(subgroup_var, estimand) {
  return(paste0("hsub_", subgroup_var, "_", estimand))
}


#' The horizon record of each level of one subgroup variable
#'
#' The function drops the rows with an `NA` subgroup value, as
#' `.tte_est_irr_by_subgroup()` does. It calls `.tte_horizon_record()` on the
#' rows of each level, with the arguments of the record of the whole ETT.
#'
#' @param data The analysis panel, a data.table.
#' @param subgroup_var Character(1), the subgroup column.
#' @param weight_col,follow_up,rule,treatment_var,tstart_var,tstop_var As
#'   for `.tte_horizon_record()`.
#' @return A list of horizon records, one per level, named by the level as
#'   text. The order is that of `sort(unique())`, the order of the stratified
#'   table. A variable with one level gives one record. A variable with no
#'   non-NA value gives an empty list.
#' @noRd
.tte_horizon_subgroup_records <- function(
  data,
  subgroup_var,
  weight_col,
  follow_up,
  rule,
  treatment_var,
  tstart_var = "tstart",
  tstop_var = "tstop"
) {
  ok <- is.character(subgroup_var) && length(subgroup_var) == 1L
  if (!ok || !subgroup_var %in% names(data)) {
    stop(
      "minimum-events rule: the subgroup column '",
      paste(subgroup_var, collapse = ", "),
      "' is not in the panel.",
      call. = FALSE
    )
  }
  # Split on the baseline level. See .tte_subgroup_col().
  x <- data[[.tte_subgroup_col(data, subgroup_var)]]
  keep <- !is.na(x)
  lv <- sort(unique(x[keep]))
  recs <- lapply(seq_along(lv), function(k) {
    idx <- which(keep & x == lv[k])
    rows <- if (data.table::is.data.table(data)) {
      data[idx]
    } else {
      data[idx, , drop = FALSE]
    }
    return(.tte_horizon_record(
      rows,
      weight_col,
      follow_up,
      rule,
      treatment_var,
      tstart_var,
      tstop_var
    ))
  })
  names(recs) <- as.character(lv)
  return(recs)
}


#' Does the rule withhold the estimates of one level?
#'
#' @param rec One per-level horizon record, or `NULL`.
#' @return `TRUE` when the record has `withheld = TRUE` and is not exempt.
#' @noRd
.tte_horizon_level_withheld <- function(rec) {
  return(
    is.list(rec) && isTRUE(rec[["withheld"]]) && !isTRUE(rec[["exempt"]])
  )
}


#' The record of one level in a list of per-level records
#'
#' @param recs A list of per-level records, or `NULL`.
#' @param level Character(1), the level.
#' @return The record, or `NULL` when `recs` holds no record of `level`.
#' @noRd
.tte_horizon_level_of <- function(recs, level) {
  k <- match(level, names(recs))
  if (is.na(k)) {
    return(NULL)
  }
  return(recs[[k]])
}


#' Withhold one level that has no decision to take
#'
#' An intention-to-treat level takes the decision of the same per-protocol
#' level. A level of a part-year ETT takes the decision of the same level of
#' its source ETT. When that level has no record, there is no decision, so
#' the level is withheld. The record keeps its own window table. An exempt
#' record keeps its status, and the level stays reported.
#'
#' @param rec One per-level horizon record.
#' @param why Character(1), the reason, for the status.
#' @return `rec`, with `withheld = TRUE`, `reportable_weeks = 0`, the `fail_*`
#'   fields and `max_passing_cut` `NA`, and no reportable year.
#' @noRd
.tte_horizon_level_undecided <- function(rec, why) {
  rec$withheld <- TRUE
  rec$reportable_weeks <- 0
  rec$fail_lo <- NA_real_
  rec$fail_hi <- NA_real_
  rec$fail_arm <- NA_character_
  rec$max_passing_cut <- NA_real_
  if (data.table::is.data.table(rec$by_year)) {
    by_year <- data.table::copy(rec$by_year)
    data.table::set(by_year, j = "reportable", value = FALSE)
    data.table::set(by_year, j = "max_passing_cut", value = NA_real_)
    rec$by_year <- by_year
  }
  if (!isTRUE(rec$exempt)) {
    rec$status <- paste0(.HORIZON_STATUS_PREFIX, ": ", why)
  }
  return(rec)
}


#' Give each intention-to-treat level the decision of its per-protocol level
#'
#' @param pp,itt The per-level records of one subgroup variable, from the
#'   `hsub_<var>_pp` and `hsub_<var>_itt` slots.
#' @return `itt`. Each level carries the decision fields of the same
#'   per-protocol level, through `.tte_horizon_follow_pp()`. A level without
#'   a per-protocol record is withheld, through
#'   `.tte_horizon_level_undecided()`.
#' @noRd
.tte_horizon_subgroup_follow_pp <- function(pp, itt) {
  for (k in seq_along(itt)) {
    src <- .tte_horizon_level_of(pp, names(itt)[k])
    if (is.list(src)) {
      itt[[k]] <- .tte_horizon_follow_pp(src, itt[[k]])
    } else {
      rec <- .tte_horizon_level_undecided(
        itt[[k]],
        "the per-protocol estimand holds no row of this subgroup level"
      )
      rec$decided_by <- "pp"
      itt[[k]] <- rec
    }
  }
  return(itt)
}


#' Give each level of a part-year ETT the decision of its source ETT
#'
#' @param recs The per-protocol per-level records of the part-year ETT.
#' @param src_recs The per-protocol per-level records of the same subgroup
#'   variable in the source ETT, or `NULL`.
#' @param eid Character(1), the id of the part-year ETT.
#' @param source One element of `.tte_horizon_sources()`.
#' @param subgroup_var Character(1), the subgroup column.
#' @param where Character(1), the method name for the message.
#' @return `recs`. Each level takes the decision of the same level of the
#'   source, through `.tte_horizon_from_source()`. A level that the source
#'   does not hold is withheld, through `.tte_horizon_level_undecided()`. The
#'   function stops when the source holds no per-level records of
#'   `subgroup_var`.
#' @noRd
.tte_horizon_subgroup_from_source <- function(
  recs,
  src_recs,
  eid,
  source,
  subgroup_var,
  where
) {
  if (!is.list(src_recs)) {
    stop(
      where,
      ": ETT ",
      eid,
      " has a follow-up of ",
      source$follow_up,
      " weeks, which is not a whole number of years. Its levels of the ",
      "subgroup variable ",
      subgroup_var,
      " take the decisions of the minimum-events rule in ETT ",
      source$ett_id,
      ". The plan holds no such decision for ETT ",
      source$ett_id,
      ". Run $s3_analyze() on ETT ",
      source$ett_id,
      " first.",
      call. = FALSE
    )
  }
  for (k in seq_along(recs)) {
    src <- .tte_horizon_level_of(src_recs, names(recs)[k])
    w <- if (is.list(src)) src[["withheld"]] else NULL
    if (is.logical(w) && length(w) == 1L && !is.na(w)) {
      recs[[k]] <- .tte_horizon_from_source(recs[[k]], src, eid, source, where)
    } else {
      rec <- .tte_horizon_level_undecided(
        recs[[k]],
        paste0("ETT ", source$ett_id, " holds no row of this subgroup level")
      )
      rec$decided_by_ett <- source$ett_id
      rec$decided_by_weeks <- source$weeks
      recs[[k]] <- rec
    }
  }
  return(recs)
}


#' Withhold the levels of one subgroup variable that fail the rule
#'
#' For each failing level, the function sets the rate ratio, its interval and
#' its p-value of that level's row to `NA`, and `irr_estimable` to `FALSE`.
#' The `"all"` row stays: it follows the rule of the whole ETT. When any level
#' fails, the function also sets the interaction test of the variable to `NA`:
#' \itemize{
#'   \item `p_value`, `ratio_of_irrs`, `ratio_lower` and `ratio_upper` of the
#'     `emtest_*` slot;
#'   \item `estimate`, `se` and `p` of its `interaction_coefs`;
#'   \item the `em_pvalue` and `ratio_of_irrs` attributes of the stratified
#'     table.
#' }
#' `.tte_rd_sg_withhold()` withholds the same levels of the `rdsub_*` slot, their
#' contrasts and the test on the risk-difference scale.
#'
#' @param res One element of `plan$results_ett`.
#' @param subgroup_var Character(1), the subgroup column.
#' @param estimand Character(1), `"pp"` or `"itt"`.
#' @param recs The per-level records of that variable and estimand.
#' @return `res`, with the failing levels withheld.
#' @noRd
.tte_horizon_subgroup_withhold <- function(res, subgroup_var, estimand, recs) {
  # By position. A level can be the empty string, and R finds no element of that
  # name with `recs[""]`.
  failing <- which(vapply(recs, .tte_horizon_level_withheld, logical(1)))
  if (length(failing) == 0L) {
    return(res)
  }
  fail <- names(recs)[failing]
  s <- paste0("subgroup_", subgroup_var, "_", estimand)
  v <- res[[s]]
  if (data.table::is.data.table(v) && nrow(v) > 0L) {
    res[[s]] <- .tte_horizon_subgroup_withhold_levels(v, fail)
  }
  e <- paste0("emtest_", subgroup_var, "_", estimand)
  em <- res[[e]]
  if (is.list(em) && !isTRUE(em$skipped)) {
    res[[e]] <- .tte_horizon_subgroup_withhold_emtest(em)
  }
  status <- vapply(
    recs[failing],
    function(rec) return(as.character(rec[["status"]])[1L]),
    character(1)
  )
  return(.tte_horizon_map_tables(
    res,
    .tte_rd_sg_slot(subgroup_var, estimand),
    function(x) {
      return(.tte_rd_sg_withhold(x, status, .tte_horizon_levels_status(fail)))
    }
  ))
}


#' The status of a test that failing subgroup levels withhold
#'
#' @param fail Character, the failing levels, at least one.
#' @return Character(1). It starts with `.HORIZON_STATUS_PREFIX` and names the
#'   levels, through `.tte_level_text()`.
#' @noRd
.tte_horizon_levels_status <- function(fail) {
  return(paste0(
    .HORIZON_STATUS_PREFIX,
    ": subgroup level",
    if (length(fail) > 1L) "s" else "",
    " ",
    paste(.tte_level_text(fail), collapse = ", ")
  ))
}


#' A subgroup level as a status names it
#'
#' @param level Character, the levels.
#' @return `level`, with quotation marks around a level that is empty or holds
#'   spaces only, so a reader sees it.
#' @noRd
.tte_level_text <- function(level) {
  blank <- which(!nzchar(trimws(level)))
  level[blank] <- paste0("\"", level[blank], "\"")
  return(level)
}


#' Withhold the failing levels of one stratified subgroup table
#'
#' @param v The stratified table, a data.table with one or more rows. The
#'   function changes a copy.
#' @param fail Character, the failing levels.
#' @return The copy. In the rows of the failing levels, the ratio columns are
#'   `NA` and `irr_estimable` is `FALSE`. A first row named `"all"` keeps its
#'   values. The `em_pvalue` and `ratio_of_irrs` attributes are `NA` where
#'   present.
#' @noRd
.tte_horizon_subgroup_withhold_levels <- function(v, fail) {
  v <- data.table::copy(v)
  lev <- as.character(v[["level"]])
  rows <- which(lev %in% fail)
  # `.tte_est_irr_by_subgroup()` puts the whole-cohort row first and names
  # it "all". A level that is also named "all" keeps its own row.
  rows <- rows[!(rows == 1L & identical(lev[1L], "all"))]
  ratio_cols <- c("IRR", "IRR_lower", "IRR_upper", "IRR_pvalue")
  for (nm in intersect(ratio_cols, names(v))) {
    data.table::set(v, i = rows, j = nm, value = NA_real_)
  }
  if ("irr_estimable" %in% names(v)) {
    data.table::set(v, i = rows, j = "irr_estimable", value = FALSE)
  }
  for (a in c("em_pvalue", "ratio_of_irrs")) {
    if (!is.null(attr(v, a))) data.table::setattr(v, a, NA_real_)
  }
  return(v)
}


#' Withhold the interaction test of one subgroup variable
#'
#' @param em The `emtest_*` slot, a list that is not skipped.
#' @return `em`. Each of `p_value`, `ratio_of_irrs`, `ratio_lower` and
#'   `ratio_upper` that is present is `NA`. A non-empty `interaction_coefs`
#'   table is a copy with `estimate`, `se` and `p` set to `NA`.
#' @noRd
.tte_horizon_subgroup_withhold_emtest <- function(em) {
  for (nm in c("p_value", "ratio_of_irrs", "ratio_lower", "ratio_upper")) {
    if (!is.null(em[[nm]])) em[[nm]] <- NA_real_
  }
  ic <- em$interaction_coefs
  if (data.table::is.data.table(ic) && nrow(ic) > 0L) {
    ic <- data.table::copy(ic)
    for (nm in intersect(c("estimate", "se", "p"), names(ic))) {
      data.table::set(ic, j = nm, value = NA_real_)
    }
    em$interaction_coefs <- ic
  }
  return(em)
}


#' The subgroup variables that hold per-level records in one ETT result
#'
#' @param res One element of `plan$results_ett`.
#' @return A character vector, one element per variable, in slot order.
#' @noRd
.tte_horizon_subgroup_vars <- function(res) {
  m <- regmatches(names(res), regexec("^hsub_(.+)_(pp|itt)$", names(res)))
  m <- Filter(function(x) length(x) == 3L, m)
  return(unique(vapply(m, function(x) x[2L], character(1))))
}


#' Apply the rule to each subgroup level of one ETT result
#'
#' `.s3_apply_horizon_rule()` calls it after the rule of the whole ETT. For
#' each subgroup variable with per-level records, in this order:
#' \enumerate{
#'   \item A part-year ETT takes the per-protocol per-level decisions of its
#'     source ETT, through `.tte_horizon_subgroup_from_source()`.
#'   \item Each intention-to-treat level takes the decision of its
#'     per-protocol level, through `.tte_horizon_subgroup_follow_pp()`.
#'   \item `.tte_horizon_subgroup_withhold()` withholds the failing levels of
#'     each estimand. An exempt record fails no level.
#' }
#'
#' @param res One element of `plan$results_ett`.
#' @param eid Character(1), the id of the ETT.
#' @param source The element of `.tte_horizon_sources()` of a part-year ETT,
#'   or `NULL`.
#' @param src_res The stored result of the source ETT, or `NULL`.
#' @param where Character(1), the method name for the message.
#' @return `res`, with the per-level decisions applied.
#' @noRd
.s3_apply_subgroup_rule <- function(res, eid, source, src_res, where) {
  for (sv in .tte_horizon_subgroup_vars(res)) {
    pp <- .tte_horizon_subgroup_slot(sv, "pp")
    itt <- .tte_horizon_subgroup_slot(sv, "itt")
    if (!is.null(source)) {
      res[[pp]] <- .tte_horizon_subgroup_from_source(
        res[[pp]] %||% list(),
        src_res[[pp]],
        eid,
        source,
        sv,
        where
      )
    }
    if (is.list(res[[itt]])) {
      res[[itt]] <- .tte_horizon_subgroup_follow_pp(res[[pp]], res[[itt]])
    }
    for (est in names(.TTE_ESTIMANDS)) {
      recs <- res[[.tte_horizon_subgroup_slot(sv, est)]]
      if (is.list(recs)) {
        res <- .tte_horizon_subgroup_withhold(res, sv, est, recs)
      }
    }
  }
  return(res)
}


#' The per-level reasons why a part-year result is stale
#'
#' @param res The stored result of the part-year ETT.
#' @param src_res The stored result of its source ETT.
#' @param src_id Character(1), the id of the source ETT.
#' @param same A function of two values, `TRUE` when they are equal.
#' @param fields The decision fields to compare.
#' @return A character vector of reasons, empty when every level holds the
#'   current decision of the same level of the source.
#' @noRd
.tte_horizon_subgroup_source_problems <- function(
  res,
  src_res,
  src_id,
  same,
  fields
) {
  out <- character(0)
  for (sv in .tte_horizon_subgroup_vars(res)) {
    slot <- .tte_horizon_subgroup_slot(sv, "pp")
    want <- src_res[[slot]]
    if (!is.list(want)) {
      out <- c(out, paste0("ETT ", src_id, " holds no levels of ", sv))
      next
    }
    for (lv in names(res[[slot]])) {
      w <- .tte_horizon_level_of(want, lv)
      itt <- res[[.tte_horizon_subgroup_slot(sv, "itt")]]
      got <- Filter(
        is.list,
        list(
          .tte_horizon_level_of(res[[slot]], lv),
          .tte_horizon_level_of(itt, lv)
        )
      )
      bad <- if (is.list(w)) {
        any(vapply(
          fields,
          function(f) {
            return(any(vapply(
              got,
              function(g) !same(g[[f]], w[[f]]),
              logical(1)
            )))
          },
          logical(1)
        ))
      } else {
        !all(vapply(got, function(g) isTRUE(g[["withheld"]]), logical(1)))
      }
      if (bad) {
        out <- c(
          out,
          paste0("its level ", lv, " of ", sv, " differs from ETT ", src_id)
        )
      }
    }
  }
  return(out)
}


#' Stop unless the spec carries a valid min_expected_events_per_arm_per_year
#'
#' @param spec `plan$spec`.
#' @param where Character(1), the method name for the message.
#' @return The rule, a list holding `min_expected_events`. That is the field
#'   name of the stored horizon record.
#' @noRd
.tte_assert_horizon_rule_present <- function(spec, where) {
  value <- spec[["min_expected_events_per_arm_per_year"]]
  if (is.null(value)) {
    stop(
      where,
      ": the plan's spec has no min_expected_events_per_arm_per_year. s3 ",
      "needs it to decide the reportable horizon. Add ",
      "min_expected_events_per_arm_per_year: 5 to the spec file and call ",
      "$reload_spec().",
      call. = FALSE
    )
  }
  .tte_check_min_expected_events(value)
  return(list(min_expected_events = as.numeric(value)))
}


#' The part-year results that do not hold the current decision of their source
#'
#' For each part-year ETT of `ett` with a stored result, the function checks
#' the per-protocol record. It MUST hold `decided_by_ett`, and that MUST be
#' the source ETT of `.tte_horizon_sources(ett)`. Every field of
#' `.HORIZON_DECISION_FIELDS` except `reportable_weeks` MUST equal the field
#' of the stored per-protocol record of the source, in both estimands. The
#' same holds for each subgroup level, through
#' `.tte_horizon_subgroup_source_problems()`.
#'
#' @param results `plan$results_ett`.
#' @param ett `plan$ett`.
#' @return A character vector, one element per failing ETT: its id and the
#'   reason. It is empty when every part-year result is current.
#' @noRd
.tte_horizon_source_problems <- function(results, ett) {
  sources <- .tte_horizon_sources(ett)
  same <- function(a, b) {
    if (is.data.frame(a) && is.data.frame(b)) {
      return(identical(as.list(a), as.list(b)))
    }
    return(identical(a, b))
  }
  fields <- setdiff(.HORIZON_DECISION_FIELDS, "reportable_weeks")
  out <- character(0)
  for (eid in intersect(names(sources), names(results))) {
    src <- sources[[eid]]
    got <- results[[eid]]$horizon_pp$decided_by_ett
    want <- results[[src$ett_id]]$horizon_pp
    why <- if (is.null(got)) {
      "it names no source ETT"
    } else if (!identical(as.character(got), src$ett_id)) {
      paste0(
        "it names ETT ",
        got,
        ", and the source ETT is ",
        if (is.na(src$ett_id)) "absent from the grid" else src$ett_id
      )
    } else {
      stale <- vapply(
        fields,
        function(f) {
          return(
            !same(results[[eid]]$horizon_pp[[f]], want[[f]]) ||
              !same(results[[eid]]$horizon_itt[[f]], want[[f]])
          )
        },
        logical(1)
      )
      levels_bad <- .tte_horizon_subgroup_source_problems(
        results[[eid]],
        results[[src$ett_id]],
        src$ett_id,
        same,
        fields
      )
      if (any(stale)) {
        paste0(
          "its ",
          paste(fields[stale], collapse = ", "),
          " differ from ETT ",
          src$ett_id
        )
      } else if (length(levels_bad) > 0L) {
        paste(levels_bad, collapse = "; ")
      }
    }
    if (!is.null(why)) {
      out <- c(out, paste0(eid, " (", why, ")"))
    }
  }
  return(out)
}


#' Stop unless every stored result holds a decision of the current rule
#'
#' Each horizon record holds a decision and the rule that made it. The
#' writers stop when a stored ETT result has no such record for an estimand.
#' A result stored before swereg 27.2.14 has none. They also stop when the
#' recorded `rule$min_expected_events` is not `identical()` to the spec value
#' `min_expected_events_per_arm_per_year`, with both values as doubles and no
#' tolerance. They stop, too, when an intention-to-treat record was decided
#' on its own, as before swereg 27.3.0, rather than by the per-protocol
#' decision.
#'
#' They also stop when a stored record's `rule$exempt` differs from the
#' current exemption of its ETT. The function finds the enrollment of each
#' ETT in `plan$ett$enrollment_id`, and reads `minimum_events_rule_exempt` of
#' that enrollment in `plan$spec`. A record without `rule$exempt`, as swereg
#' 27.3.0 stored it, counts as not exempt. So a result of a spec without the
#' key stays current.
#'
#' They also stop when the stored result of a part-year ETT does not hold the
#' current decision of its source ETT, through
#' `.tte_horizon_source_problems()`.
#'
#' Before the check of the part-year results, they stop when a stored result
#' of an ETT with subgroup variables holds no per-level decision, through
#' `.tte_assert_subgroup_records_present()`.
#'
#' @param plan A `TTEPlan`.
#' @param where Character(1), the method name for the message.
#' @return `invisible(TRUE)`.
#' @noRd
.tte_assert_horizon_rule_current <- function(plan, where) {
  want <- plan$spec[["min_expected_events_per_arm_per_year"]]
  want <- if (is.numeric(want) && length(want) == 1L) as.numeric(want) else NULL
  absent <- character(0)
  stale <- character(0)
  seen <- numeric(0)
  own_itt <- character(0)
  flipped <- character(0)
  ett_enrollment <- stats::setNames(
    as.character(plan$ett$enrollment_id),
    as.character(plan$ett$ett_id)
  )
  for (eid in names(plan$results_ett)) {
    enr <- .tte_horizon_ett_enrollment(ett_enrollment, eid)
    want_exempt <- .tte_enrollment_rule_exempt(plan$spec, enr)
    itt <- plan$results_ett[[eid]][["horizon_itt"]]
    if (is.list(itt) && !identical(itt$decided_by, "pp")) {
      own_itt <- c(own_itt, eid)
    }
    for (est in names(.TTE_ESTIMANDS)) {
      rec <- plan$results_ett[[eid]][[paste0("horizon_", est)]]
      got <- .tte_horizon_record_rule(rec)
      if (is.null(got)) {
        absent <- c(absent, paste0(eid, " (", est, ")"))
        next
      }
      if (!identical(as.numeric(got), want)) {
        stale <- c(stale, eid)
        seen <- c(seen, as.numeric(got))
      }
      flipped <- c(
        flipped,
        .tte_horizon_exempt_flip(eid, enr, isTRUE(rec$rule$exempt), want_exempt)
      )
    }
  }
  flipped <- unique(flipped)
  source_bad <- .tte_horizon_source_problems(plan$results_ett, plan$ett)
  .tte_stop_horizon_undecided(absent, own_itt, where)
  .tte_assert_subgroup_records_present(plan, where)
  .tte_stop_horizon_outdated(source_bad, stale, seen, want, flipped, where)
  return(invisible(TRUE))
}


#' Name every withheld estimand of an s3 run on stdout
#'
#' The worker output reaches nobody, so the driver states the decision in the
#' job log. An estimand of an exempt enrollment is never named as withheld.
#' When the run holds one, a second line names each such estimand as exempt.
#' A run without an exempt estimand prints the one line of swereg 27.3.0.
#'
#' @param results_ett `plan$results_ett`.
#' @param ett_ids Character vector, the ETTs this run computed.
#' @return `invisible(NULL)`.
#' @noRd
.s3_horizon_report <- function(results_ett, ett_ids) {
  if (length(ett_ids) == 0L) {
    return(invisible(NULL))
  }
  hits <- character(0)
  exempt <- character(0)
  for (eid in ett_ids) {
    for (est in names(.TTE_ESTIMANDS)) {
      rec <- results_ett[[eid]][[paste0("horizon_", est)]]
      if (isTRUE(rec$exempt)) {
        exempt <- c(exempt, paste0(eid, " (", est, ")"))
      } else if (isTRUE(rec$withheld)) {
        hits <- c(
          hits,
          paste0(eid, " (", est, ", ", rec$reportable_weeks, " w)")
        )
      }
    }
  }
  n <- length(ett_ids) * length(.TTE_ESTIMANDS)
  .s3_horizon_report_print(hits, exempt, n)
  return(invisible(NULL))
}


#' Print the lines of `.s3_horizon_report()`
#'
#' @param hits Character vector, one entry per withheld estimand.
#' @param exempt Character vector, one entry per exempt estimand.
#' @param n Integer, the number of ETT estimands of the run.
#' @return `invisible(NULL)`.
#' @noRd
.s3_horizon_report_print <- function(hits, exempt, n) {
  if (length(hits) == 0L) {
    cat(sprintf(
      "s3: the minimum-events rule withheld none of %d ETT estimands.\n",
      n
    ))
  } else {
    cat(sprintf(
      "s3: the minimum-events rule withheld %d of %d ETT estimands (reportable weeks): %s\n",
      length(hits),
      n,
      paste(hits, collapse = ", ")
    ))
  }
  if (length(exempt) > 0L) {
    cat(sprintf(
      "s3: the specification exempts %d of %d ETT estimands from the minimum-events rule, so the rule withheld none of their estimates: %s\n",
      length(exempt),
      n,
      paste(exempt, collapse = ", ")
    ))
  }
  return(invisible(NULL))
}
