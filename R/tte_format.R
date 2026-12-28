# Number and percentage text that the sheets, the figures and the number needed
# to treat share.

#' Format a numeric value with locale-style thousands separators and
#' appropriate precision. Returns NA for non-finite inputs.
#' @noRd
.ff_num <- function(x, digits = 0L) {
  if (!is.finite(x)) {
    return(NA_character_)
  }
  if (digits == 0L) {
    return(formatC(round(x), format = "d", big.mark = ","))
  } else {
    return(formatC(x, format = "f", digits = digits, big.mark = ","))
  }
}


#' Format a confidence level as the percentage a column header prints.
#'
#' The header must never state a level the interval was not computed at. A
#' 90 percent interval headed "95 percent CI" is a worse defect than a wrong
#' number, because a wrong number gets questioned and a mislabelled one gets
#' believed.
#'
#' An integer percentage prints with no decimal point (`0.95` gives `"95"`),
#' and a non-integer one keeps only the digits it needs (`0.975` gives
#' `"97.5"`, `0.9973` gives `"99.73"`). The multiplication is rounded to six
#' decimals first, so binary representation cannot leak a trailing `.00000001`
#' into a figure.
#'
#' @param conf_level Numeric(1) strictly between 0 and 1.
#' @return A character(1) percentage, with no percent sign.
#' @noRd
.ff_conf_pct <- function(conf_level) {
  if (.ff_conf_level_bad(conf_level)) {
    stop(
      "conf_level must be a single number strictly between 0 and 1",
      call. = FALSE
    )
  }
  return(format(
    round(conf_level * 100, 6),
    trim = TRUE,
    scientific = FALSE,
    drop0trailing = TRUE
  ))
}


#' Whether a confidence level is not one number strictly between 0 and 1
#'
#' A helper of `.ff_conf_pct()`. The checks run in order, and each runs only
#' when the checks before it pass.
#'
#' @param conf_level The confidence level to check.
#' @return `TRUE` when `.ff_conf_pct()` MUST stop, else `FALSE`.
#' @noRd
.ff_conf_level_bad <- function(conf_level) {
  if (length(conf_level) != 1L || !is.numeric(conf_level)) {
    return(TRUE)
  }
  return(!is.finite(conf_level) || conf_level <= 0 || conf_level >= 1)
}


#' Format a ratio or a ratio bound for display.
#'
#' A value at or above 0.01 prints with two decimals, as `"0.54"`. A positive
#' value below 0.01 prints with two significant digits, as `"0.0040"`. Two
#' decimals would print it as `"0.00"`, which reads as no risk.
#'
#' @param x Numeric, finite.
#' @return A character vector as long as `x`.
#' @noRd
.ff_ratio_num <- function(x) {
  small <- x > 0 & x < 0.01
  return(ifelse(
    small,
    formatC(x, digits = 2L, format = "fg", flag = "#"),
    sprintf("%.2f", x)
  ))
}

#' The decisions that suppress the contrasts but leave the arm totals
#' @noRd
.forest_withheld <- function(d) {
  return(
    .tte_horizon_withheld(d$interval_status) |
      .tte_horizon_withheld(d$horizon_status)
  )
}


#' Format a risk ratio without a display cap
#' @noRd
.ff_rr_ci <- function(rr, lo, hi) {
  if (!is.finite(rr)) {
    return("not estimable")
  }
  if (!is.finite(lo) || !is.finite(hi)) {
    return(paste(.ff_ratio_num(rr), "(no CI)"))
  }
  return(sprintf(
    "%s (%s to %s)",
    .ff_ratio_num(rr),
    .ff_ratio_num(lo),
    .ff_ratio_num(hi)
  ))
}
