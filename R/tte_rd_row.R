# The row that s3 stores for each risk difference: the end of the curve of
# `$risk_difference()`. `.s3_rd_result()` stores it in the `rd_*` slots.

#' Reduce one `$risk_difference()` curve to the single forest row it feeds.
#'
#' A forest row is one ETT, and an ETT has one follow-up horizon, so the row
#' takes the LAST stop time of the curve: the risk difference at the
#' end of follow-up. The person counts are already cumulative through that
#' stop time.
#'
#' The row also carries `conf_level`, read from the curve's OWN `conf_level`
#' attribute rather than from a value passed alongside it. That attribute is
#' set by the computation that produced these bounds, so the level travels with
#' the numbers it belongs to and the renderer can refuse to print a header that
#' contradicts them.
#'
#' The row carries the two DECISION columns for the same reason. `nnt` and
#' `nnt_direction` are copied off the curve, never recomputed here. The export
#' path caches this row onto `plan$results_ett`, so the cache holds the decision
#' `.tte_rd_curve()` made, and no reader has to rebuild one.
#'
#' `nnt_lo` and `nnt_hi` are copied for the same reason. `.tte_nntb()` maps the
#' risk-difference interval onto the reciprocal scale, `.tte_rd_curve()` stores
#' the result, and this function carries it onto the row. A reader of
#' `plan$results_ett` then has the interval as data, and `$get_estimates()`
#' returns it.
#'
#' The row also copies the risks of each arm, the risk ratio and the risk
#' difference for death, with their intervals and statuses. The figure draws none
#' of them. `$get_estimates()` returns them.
#'
#' A curve that predates any of these columns yields `NA` in it. That is
#' deliberate. A missing decision renders nothing, and this function MUST NOT
#' derive a direction from `rd`, or bounds from `rd_lo` and `rd_hi`, to fill
#' the gap.
#'
#' @param ett_id Character(1), the ETT the curve belongs to.
#' @param curve A data.table as returned by `TTEEnrollment$risk_difference()`.
#' @param time_var Character(1), the time column name (the design's
#'   `tstop_var`).
#' @return A one-row data.table with the columns
#'   `.render_combined_forest_plot()` expects in `rd_lookup`, plus
#'   `follow_up_interval` and `conf_level`.
#' @noRd
.forest_rd_row <- function(ett_id, curve, time_var) {
  if (is.null(curve) || nrow(curve) == 0L) {
    return(NULL)
  }
  if (!time_var %in% names(curve)) {
    stop("risk difference curve has no '", time_var, "' column", call. = FALSE)
  }
  i <- which.max(curve[[time_var]])
  cl <- attr(curve, "conf_level", exact = TRUE)
  # Copied, never derived. A curve written before the decision columns existed
  # gives `NA`, and `NA` renders an empty cell downstream.
  from_curve <- function(nm, empty) {
    return(if (nm %in% names(curve)) curve[[nm]][i] else empty)
  }
  row <- data.table::data.table(
    ett_id = as.character(ett_id),
    follow_up_interval = curve[[time_var]][i],
    rd = as.numeric(curve$rd[i]),
    rd_lo = as.numeric(curve$rd_lo[i]),
    rd_hi = as.numeric(curve$rd_hi[i]),
    nnt = as.numeric(from_curve("nnt", NA_real_)),
    nnt_lo = as.numeric(from_curve("nnt_lo", NA_real_)),
    nnt_hi = as.numeric(from_curve("nnt_hi", NA_real_)),
    nnt_direction = as.character(from_curve("nnt_direction", NA_character_)),
    n_persons_with_event_intervention = as.numeric(
      curve$n_persons_with_event_intervention[i]
    ),
    n_persons_with_event_comparator = as.numeric(
      curve$n_persons_with_event_comparator[i]
    ),
    conf_level = if (is.null(cl)) NA_real_ else as.numeric(cl)
  )
  for (nm in .FOREST_RISK_COLS) {
    empty <- if (endsWith(nm, "_status")) NA_character_ else NA_real_
    data.table::set(row, j = nm, value = from_curve(nm, empty))
  }
  return(row)
}


#' The risk columns that `.forest_rd_row()` copies off the curve.
#' @noRd
.FOREST_RISK_COLS <- c(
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
  "rd_death_status"
)
