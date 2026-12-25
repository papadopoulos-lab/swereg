# The risk of the outcome with death as a competing event: the recursion that
# `$survival_curve()` and `$risk_difference()` share, the weighted event sums of
# one arm, and the risk ratio.

#' The risks of the outcome and of death from another cause, by stop time
#'
#' The ONE site of the recursion. `$survival_curve()` and every bootstrap
#' replicate of `.tte_rd_curve()` call it.
#'
#' `S(0) = 1`, `F(0) = 0` and `D(0) = 0`. Then, at each stop time `t`:
#' \itemize{
#'   \item `F(t) = F(t-1) + S(t-1) h_Y(t)`
#'   \item `D(t) = D(t-1) + S(t-1) h_D(t)`
#'   \item `S(t) = S(t-1) (1 - h_Y(t) - h_D(t))`
#' }
#' `F` is the risk of the outcome, `D` is
#' the risk of death without the outcome, and `S` is the share alive without the
#' outcome. The three add up to 1. The result is the weighted Aalen-Johansen
#' estimator.
#'
#' @param hazard,hazard_death Numeric matrices of the same dimensions, one row
#'   per curve and one column per stop time. A stop time at which the arm has
#'   nobody at risk MUST hold 0 in both, so the curve carries forward. `NA`
#'   makes that stop time and every later one `NA`.
#' @return A list of four matrices with the dimensions of `hazard`: `risk`,
#'   `risk_death`, `alive`, and `no_outcome`, which is 1 minus `risk`.
#' @noRd
.tte_risk_recursion <- function(hazard, hazard_death) {
  n_time <- ncol(hazard)
  alive <- 1 - hazard - hazard_death
  # R's cumprod and cumsum accumulate in long double, one row at a time.
  for (i in seq_len(nrow(alive))) {
    alive[i, ] <- cumprod(alive[i, ])
  }
  # S(t-1): the share that can still have either event at t.
  before <- cbind(rep(1, nrow(alive)), alive[, -n_time, drop = FALSE])
  risk <- before * hazard
  risk_death <- before * hazard_death
  for (i in seq_len(nrow(alive))) {
    risk[i, ] <- cumsum(risk[i, ])
    risk_death[i, ] <- cumsum(risk_death[i, ])
  }
  # 1 - F(t), as S(t) + D(t). Without a competing death this is the cumprod above
  # to the last bit, so the risk difference is that of the product-limit
  # estimator.
  no_outcome <- alive + risk_death
  return(list(
    risk = risk,
    risk_death = risk_death,
    alive = alive,
    no_outcome = no_outcome
  ))
}

#' The competing deaths of a panel
#'
#' @param data A data.table at trial level.
#' @param event The checked 0/1 `event` column of `data`.
#' @param death_var Character(1) or `NULL`, `design$death_var`.
#' @return The `event_death` column as a numeric vector. A panel without the
#'   column holds no known death and gives zeros. The function stops in three
#'   cases: the design names a death column and the panel has no `event_death`; a
#'   value is not 0 or 1; one row holds both an outcome and a competing death.
#' @noRd
.tte_risk_deaths <- function(data, event, death_var = NULL) {
  deaths <- data[["event_death"]]
  if (is.null(deaths)) {
    if (!is.null(death_var)) {
      stop(
        "'event_death' column not found, and the design names the death ",
        "column '",
        death_var,
        "'. Run $s4_prepare_for_analysis() first.",
        call. = FALSE
      )
    }
    return(numeric(nrow(data)))
  }
  if (anyNA(deaths) || !all(deaths %in% c(0L, 1L))) {
    stop("'event_death' must be a non-missing 0/1 indicator", call. = FALSE)
  }
  if (any(deaths == 1L & event == 1L)) {
    stop("a row holds both 'event' and 'event_death'", call. = FALSE)
  }
  return(as.numeric(deaths))
}

#' The weighted events of one arm, one element per event row
#'
#' A person-trial has at most one outcome and at most one death, so this list is
#' short. A dense matrix of `n_person_trial` by `n_interval` would hold almost
#' only zeros, and there would be four of them.
#'
#' @param weighted Numeric, the weight times the indicator, one element per
#'   panel row.
#' @param in_arm Logical, whether the row belongs to the arm.
#' @param pt_code,interval_code Integer, the person-trial code and the stop-time
#'   code of each row.
#' @return A list of three vectors of the same length: `pt`, `interval` and
#'   `value`.
#' @noRd
.tte_risk_event_list <- function(weighted, in_arm, pt_code, interval_code) {
  rows <- which(in_arm & weighted != 0)
  return(list(
    pt = pt_code[rows],
    interval = interval_code[rows],
    value = weighted[rows]
  ))
}

#' The weighted event totals of each replicate at each stop time
#'
#' @param mult An integer matrix, one row per replicate and one column per
#'   person-trial.
#' @param events A list from `.tte_risk_event_list()`.
#' @param n_interval Integer, the count of stop times.
#' @return A numeric matrix, one row per replicate and one column per stop time.
#' @noRd
.tte_risk_event_sums <- function(mult, events, n_interval) {
  out <- matrix(0, nrow = nrow(mult), ncol = n_interval)
  if (length(events$pt) > 0L) {
    weighted <- t(mult[, events$pt, drop = FALSE]) * events$value
    out[, sort(unique(events$interval))] <- t(rowsum(weighted, events$interval))
  }
  return(out)
}

#' Percentile bounds of each column of a replicate matrix
#'
#' @param boot A numeric matrix, one row per replicate and one column per stop
#'   time. `NA` and `NaN` are left out. An infinite value stays.
#' @param conf_level Numeric(1) in (0, 1).
#' @return A list with `lo` and `hi`, one element per stop time.
#' @noRd
.tte_risk_percentiles <- function(boot, conf_level) {
  alpha <- (1 - conf_level) / 2
  bound <- function(p) {
    return(apply(
      boot,
      2L,
      stats::quantile,
      probs = p,
      na.rm = TRUE,
      names = FALSE
    ))
  }
  return(list(lo = bound(alpha), hi = bound(1 - alpha)))
}

# The largest share of replicates without a ratio for which the risk ratio
# still gets an interval.
.RR_MAX_NO_RATIO <- 0.05

# The columns of the risk ratio that the minimum-events rule withholds.
.RR_COLS <- c("rr", "rr_lo", "rr_hi")

#' The risk ratio, its percentile interval and its status
#'
#' The ratio is the intervention risk divided by the comparator risk. It is `NA`
#' when an arm has no weighted event through the stop time.
#'
#' A replicate with a comparator risk of 0 and an intervention risk above 0 has
#' an infinite ratio, and it stays in the percentiles. A replicate with a risk of
#' 0 in both arms, or with an arm that has nobody at risk, has no ratio and is
#' left out.
#'
#' @param risk_int,risk_cmp Numeric, the risk of each arm at each stop time.
#' @param boot_int,boot_cmp The replicate risks of each arm, one row per
#'   replicate and one column per stop time.
#' @param no_event_int,no_event_cmp Logical, whether the arm has no weighted
#'   event up to and including the stop time.
#' @param conf_level Numeric(1) in (0, 1).
#' @return A list with `rr`, `rr_lo`, `rr_hi`, `rr_status` and `boot`, the
#'   replicate ratios. `rr_status` is one of these:
#'   \itemize{
#'     \item `"no event in either arm"`, `"no event in the comparator arm"` or
#'       `"no event in the intervention arm"`: no ratio and no interval.
#'     \item `"too few replicates with a ratio"`: a ratio and no interval,
#'       because more than 5% of the replicates have no ratio.
#'     \item `"no finite interval"`: a ratio and no interval, because a bound is
#'       infinite.
#'     \item `"ok"`: a ratio and its interval. The interval can contain 1.
#'   }
#' @noRd
.tte_risk_ratio <- function(
  risk_int,
  risk_cmp,
  boot_int,
  boot_cmp,
  no_event_int,
  no_event_cmp,
  conf_level
) {
  # 0 / 0 is NaN and x / 0 is Inf, which are the two rules above.
  boot <- boot_int / boot_cmp
  bounds <- .tte_risk_percentiles(boot, conf_level)
  rr <- risk_int / risk_cmp

  no_event_int <- no_event_int | risk_int <= 0
  no_event_cmp <- no_event_cmp | risk_cmp <= 0
  # The later assignment wins.
  status <- rep("ok", length(rr))
  status[!is.finite(bounds$lo) | !is.finite(bounds$hi)] <- "no finite interval"
  status[colMeans(is.na(boot)) > .RR_MAX_NO_RATIO] <-
    "too few replicates with a ratio"
  status[no_event_int] <- "no event in the intervention arm"
  status[no_event_cmp] <- "no event in the comparator arm"
  status[no_event_int & no_event_cmp] <- "no event in either arm"

  rr[no_event_int | no_event_cmp] <- NA_real_
  bounds$lo[status != "ok"] <- NA_real_
  bounds$hi[status != "ok"] <- NA_real_
  return(list(
    rr = rr,
    rr_lo = bounds$lo,
    rr_hi = bounds$hi,
    rr_status = status,
    boot = boot
  ))
}

#' Weighted sums of an indicator in each arm at each stop time
#'
#' @param weighted Numeric, the weight times the indicator, one element per row.
#' @param cell Integer, the arm and stop-time cell of each row.
#' @param n_cell Integer, the count of cells.
#' @return A numeric vector, one element per cell.
#' @noRd
.tte_risk_cell_sums <- function(weighted, cell, n_cell) {
  out <- numeric(n_cell)
  rows <- which(weighted != 0)
  if (length(rows) > 0L) {
    out[sort(unique(cell[rows]))] <- rowsum(weighted[rows], cell[rows])[, 1L]
  }
  return(out)
}

#' Add the hazards and the risks to the risk sets of a panel
#'
#' The step of `$survival_curve()` after `.tte_span_risk_sets()`.
#'
#' @param curve The table of `.tte_span_risk_sets()`, sorted by arm and then by
#'   time, with every stop time in every arm.
#' @param events_death Numeric, the weighted competing deaths, one element per
#'   row of `curve`.
#' @param n_arm Integer, the count of arms.
#' @return `curve`, changed in place, with the columns `hazard`, `surv`,
#'   `events_death`, `hazard_death`, `risk` and `risk_death`. `surv` is 1 minus
#'   `risk`.
#' @noRd
.tte_risk_add_columns <- function(curve, events_death, n_arm) {
  at_risk <- curve[["at_risk"]]
  empty <- at_risk <= 0
  if (any(empty & (curve[["events"]] > 0 | events_death > 0))) {
    stop(
      "an event or a death falls at a time whose risk set is empty",
      call. = FALSE
    )
  }
  hazard <- curve[["events"]] / at_risk
  hazard_death <- events_death / at_risk
  # Nobody at risk: the hazards are undefined and read NA, and the curve carries
  # its latest value forward.
  hazard[empty] <- NA_real_
  hazard_death[empty] <- NA_real_
  by_arm <- function(h) {
    return(matrix(ifelse(empty, 0, h), nrow = n_arm, byrow = TRUE))
  }
  risks <- .tte_risk_recursion(by_arm(hazard), by_arm(hazard_death))
  risk <- as.vector(t(risks$risk))
  data.table::set(
    curve,
    j = c(
      "hazard",
      "surv",
      "events_death",
      "hazard_death",
      "risk",
      "risk_death"
    ),
    value = list(
      hazard,
      as.vector(t(risks$no_outcome)),
      events_death,
      hazard_death,
      risk,
      as.vector(t(risks$risk_death))
    )
  )
  return(curve)
}
