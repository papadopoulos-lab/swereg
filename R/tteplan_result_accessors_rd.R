# Result accessors for the absolute scale: the risks, the risk ratio and the
# curves. `R/tteplan_result_accessors.R` states the rules every accessor keeps.

#' The risks, the risk ratio and the risk difference for death of one stored row
#'
#' @param rd_row The stored risk-difference row, a skip envelope or `NULL`.
#' @return A one-row data.table. A row stored before the columns existed, and an
#'   absent row, give `NA`.
#' @noRd
.acc_risk_fields <- function(rd_row) {
  return(data.table::data.table(
    risk_int = .acc_num1(rd_row, "risk_intervention"),
    risk_cmp = .acc_num1(rd_row, "risk_comparator"),
    rr = .acc_num1(rd_row, "rr"),
    rr_lo = .acc_num1(rd_row, "rr_lo"),
    rr_hi = .acc_num1(rd_row, "rr_hi"),
    rr_status = .acc_chr1(rd_row, "rr_status"),
    risk_death_int = .acc_num1(rd_row, "risk_death_intervention"),
    risk_death_cmp = .acc_num1(rd_row, "risk_death_comparator"),
    rd_death = .acc_num1(rd_row, "rd_death"),
    rd_death_lo = .acc_num1(rd_row, "rd_death_lo"),
    rd_death_hi = .acc_num1(rd_row, "rd_death_hi"),
    rd_death_status = .acc_chr1(rd_row, "rd_death_status")
  ))
}


#' Column names the stored risk-difference curve carries beside its time
#' column.
#'
#' `$get_curves()` finds the time column by elimination, because the design
#' names it. It is `tstop` in every current study. Each value is a stop time,
#' in weeks from time zero.
#' @noRd
.ACC_CURVE_KNOWN_COLS <- c(
  "surv_comparator",
  "surv_intervention",
  "surv",
  "rd",
  "rd_lo",
  "rd_hi",
  "interval_status",
  "nnt",
  "nnt_lo",
  "nnt_hi",
  "nnt_direction",
  "n_persons_with_event_comparator",
  "n_persons_with_event_intervention",
  "n_persons_at_risk_comparator",
  "n_persons_at_risk_intervention",
  "risk_comparator",
  "risk_intervention",
  "rr",
  "rr_lo",
  "rr_hi",
  "rr_status",
  "risk_death_comparator",
  "risk_death_intervention",
  "rd_death",
  "rd_death_lo",
  "rd_death_hi",
  "rd_death_status",
  "events",
  "hazard",
  "events_death",
  "hazard_death",
  "risk",
  "risk_death",
  "at_risk",
  "n_persons_at_risk",
  "group"
)


#' Melt one stored curve into one row per arm per stop time.
#' @noRd
.acc_curve_rows <- function(ett_id, combo, curve) {
  if (!data.table::is.data.table(curve) || nrow(curve) == 0L) {
    return(NULL)
  }
  time_col <- setdiff(names(curve), .ACC_CURVE_KNOWN_COLS)
  if (length(time_col) == 0L) {
    return(NULL)
  }
  time_col <- if ("tstop" %in% time_col) "tstop" else time_col[1L]
  arms <- list(
    list(
      arm = "comparator",
      surv = "surv_comparator",
      at_risk = "n_persons_at_risk_comparator",
      risk = "risk_comparator",
      risk_death = "risk_death_comparator"
    ),
    list(
      arm = "intervention",
      surv = "surv_intervention",
      at_risk = "n_persons_at_risk_intervention",
      risk = "risk_intervention",
      risk_death = "risk_death_intervention"
    )
  )
  # `n_persons_at_risk` is the head count a numbers-at-risk row reports.
  # `$s3_analyze()` stores it per arm per stop time and this method
  # melts it. It is READ and never derived: a risk is a weighted probability,
  # and no head count follows from one.
  #
  # A curve stored before the producer carried a column gives `NA` in it. The
  # risk is not derived from `surv`, because an older `surv` counted death as
  # censoring. Every
  # other accessor gives that same answer for a slot that predates a column. A
  # consumer that draws a risk table MUST check the column and refuse to draw.
  # A row of missing values is worse than no risk table.
  rows <- lapply(arms, function(a) {
    if (!a$surv %in% names(curve)) {
      return(NULL)
    }
    read <- function(nm) {
      return(if (nm %in% names(curve)) as.numeric(curve[[nm]]) else NA_real_)
    }
    return(data.table::data.table(
      ett_id = as.character(ett_id),
      estimand = combo$estimand,
      weights = combo$weights,
      arm = a$arm,
      follow_up_interval = as.numeric(curve[[time_col]]),
      surv = as.numeric(curve[[a$surv]]),
      n_persons_at_risk = read(a$at_risk),
      risk = read(a$risk),
      risk_death = read(a$risk_death)
    ))
  })
  return(data.table::rbindlist(Filter(Negate(is.null), rows), use.names = TRUE))
}


#' Every stored risk curve, one row per ETT, estimand, weighting, arm and
#' stop time.
#'
#' A feasibility-horizon ETT gets no row.
#' @param plan A TTEPlan.
#' @return A data.table with the `curves` schema.
#' @noRd
.acc_curves <- function(plan) {
  ett_ids <- names(plan$results_ett)
  ett_ids <- setdiff(ett_ids, .plan_ett_feasibility_ids(plan))
  if (is.null(ett_ids) || length(ett_ids) == 0L) {
    return(.acc_empty(.ACC_SCHEMA$curves))
  }
  rows <- list()
  for (id in ett_ids) {
    res <- plan$results_ett[[id]]
    rows[[length(rows) + 1L]] <- .acc_ccw_curve_rows(id, res)
    for (combo in .ACC_CURVE_SLOTS) {
      rows[[length(rows) + 1L]] <- .acc_curve_rows(
        id,
        combo,
        .acc_slot(res, combo$slot)
      )
    }
  }
  out <- .acc_bind(rows, .ACC_SCHEMA$curves)
  ett <- plan$ett
  death <- ett$ett_id[.doc_is_death(plan$spec, ett$outcome_var)]
  data.table::set(out, which(out$ett_id %in% death), "risk_death", NA_real_)
  return(out)
}


#' The stored risk differences by subgroup of one ETT
#'
#' Each `rdsub_<variable>_<estimand>` slot gives one row per level.
#'
#' @param res The stored result of the ETT.
#' @param id Character(1), the ETT id.
#' @return A list of data.tables, one per slot. A skipped slot gives none.
#' @noRd
.acc_rd_subgroup_rows <- function(res, id) {
  found <- regmatches(
    names(res),
    regexec("^rdsub_(.+)_(pp|itt)$", names(res))
  )
  found <- Filter(function(m) return(length(m) == 3L), found)
  rows <- lapply(found, function(m) {
    x <- .acc_slot(res, m[1L])
    if (!data.table::is.data.table(x) || nrow(x) == 0L) {
      return(NULL)
    }
    recs <- res[[.tte_horizon_subgroup_slot(m[2L], m[3L])]]
    status <- vapply(
      x[["level"]],
      function(lv) {
        return(.acc_chr1(.tte_horizon_level_of(recs, lv), "status"))
      },
      character(1),
      USE.NAMES = FALSE
    )
    out <- list(
      ett_id = as.character(id),
      estimand = m[3L],
      weights = "truncated",
      subgroup_var = m[2L],
      subgroup_level = x[["level"]],
      horizon_status = status
    )
    out <- c(
      out,
      lapply(.ACC_RD_SUBGROUP_COLS, function(nm) return(x[[nm]])),
      lapply(
        stats::setNames(nm = c("n_boot", "seed", "conf_level")),
        function(nm) return(.acc_num1(attributes(x), nm))
      )
    )
    return(data.table::as.data.table(out))
  })
  return(Filter(Negate(is.null), rows))
}

# Each accessor column of a risk-difference row, and the stored column it holds.
.ACC_RD_SUBGROUP_COLS <- c(
  persons_int = "persons_intervention",
  persons_cmp = "persons_comparator",
  events_int = "events_intervention",
  events_cmp = "events_comparator",
  risk_int = "risk_intervention",
  risk_cmp = "risk_comparator",
  rd = "rd",
  rd_lo = "rd_lo",
  rd_hi = "rd_hi",
  interval_status = "interval_status",
  rr = "rr",
  rr_lo = "rr_lo",
  rr_hi = "rr_hi",
  rr_status = "rr_status",
  rd_diff = "rd_diff",
  rd_diff_lo = "rd_diff_lo",
  rd_diff_hi = "rd_diff_hi",
  rd_diff_status = "rd_diff_status",
  rr_ratio = "rr_ratio",
  rr_ratio_lo = "rr_ratio_lo",
  rr_ratio_hi = "rr_ratio_hi",
  rr_ratio_status = "rr_ratio_status",
  em_rd_statistic = "em_statistic",
  em_rd_df = "em_df",
  em_rd_pvalue = "em_pvalue",
  em_rd_status = "em_status",
  smd_max = "smd_max",
  smd_max_variable = "smd_max_variable",
  person_trials_missing = "person_trials_missing"
)


#' The minimum-events decision and the windows of every subgroup level
#'
#' The exhibits read the person-years of a level from here, and what the rule
#' decided for a level of an exempt comparison.
#'
#' @param plan A `TTEPlan`.
#' @return A data.table with one row per ETT, estimand, variable, level, window
#'   and arm. `withheld` and `reportable_weeks` are the computed decision, also
#'   for an exempt comparison. A level without stored windows has one row, and
#'   its window columns are `NA`. The table has no rows without subgroups.
#' @noRd
.acc_subgroup_level_windows <- function(plan) {
  empty <- data.table::data.table(
    ett_id = character(),
    estimand = character(),
    subgroup_var = character(),
    subgroup_level = character(),
    withheld = logical(),
    reportable_weeks = numeric(),
    window_lo = numeric(),
    window_hi = numeric(),
    arm = character(),
    py_weighted = numeric()
  )
  ids <- setdiff(names(plan$results_ett), .plan_ett_feasibility_ids(plan))
  rows <- list(empty)
  for (id in ids) {
    res <- plan$results_ett[[id]]
    for (v in .tte_horizon_subgroup_vars(res)) {
      for (est in names(.TTE_ESTIMANDS)) {
        recs <- res[[.tte_horizon_subgroup_slot(v, est)]]
        rows <- c(
          rows,
          lapply(seq_along(recs), function(k) {
            return(.acc_level_windows(
              id,
              est,
              v,
              names(recs)[k],
              recs[[k]]
            ))
          })
        )
      }
    }
  }
  return(data.table::rbindlist(rows, use.names = TRUE, fill = TRUE))
}

.acc_level_windows <- function(id, estimand, variable, level, rec) {
  key <- data.table::data.table(
    ett_id = id,
    estimand = estimand,
    subgroup_var = variable,
    subgroup_level = level,
    withheld = isTRUE(rec$withheld),
    reportable_weeks = as.numeric(rec$reportable_weeks %||% NA)
  )
  # Without a logical decision the level is undecided.
  if (!is.logical(rec$withheld) || length(rec$withheld) != 1L) {
    key$withheld <- NA
  }
  windows <- rec$windows
  if (is.null(windows) || !nrow(windows)) {
    return(key)
  }
  columns <- c("window_lo", "window_hi", "arm", "py_weighted")
  return(cbind(
    key[rep(1L, nrow(windows))],
    data.table::as.data.table(windows)[, columns, with = FALSE]
  ))
}
