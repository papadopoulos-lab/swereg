# =============================================================================
# Forest plot: the cell and header text the panels print
# =============================================================================
# These functions build the strings the panels print. They also resolve the
# confidence level and the horizon a header states. The design note sits at the
# top of `R/forest_plot.R`.
# =============================================================================

#' Apply a `{placeholder}` format string to a single row of a data.table.
#'
#' Supported placeholders correspond to the columns produced by
#' `.build_forest_df()`: `{outcome_name}`, `{outcome_description}`,
#' `{enrollment_name}`, `{enrollment_id}`, `{intervention_name}`,
#' `{comparator_name}`, `{follow_up}`, `{ett_id}`. Unknown placeholders are
#' left unchanged. The formatter drops a parenthesised group that starts with
#' a placeholder that has no value, and the space before it. A row with no
#' follow-up then shows no `(w)` for `({follow_up}w)`.
#'
#' `fmt` MAY be a character vector named by ETT id. The row then takes the
#' format named by its own `ett_id`.
#'
#' @noRd
.forest_format_label <- function(fmt, row) {
  if (!is.null(names(fmt))) {
    id <- as.character(row[["ett_id"]])
    if (length(id) != 1L || !id %in% names(fmt)) {
      stop("no label format for ETT '", id, "'", call. = FALSE)
    }
    fmt <- fmt[[id]]
  }
  keys <- c(
    "label",
    "exposure_label",
    "outcome_name",
    "outcome_description",
    "outcome_role",
    "enrollment_name",
    "enrollment_id",
    "intervention_name",
    "comparator_name",
    "follow_up",
    "ett_id"
  )
  out <- fmt
  for (key in keys) {
    val <- row[[key]]
    if (is.null(val) || (length(val) == 1L && is.na(val))) {
      val <- ""
    }
    if (!nzchar(paste(val, collapse = ""))) {
      out <- gsub(paste0(" ?\\(\\{", key, "\\}[^()]*\\)"), "", out)
    }
    out <- gsub(paste0("{", key, "}"), as.character(val), out, fixed = TRUE)
  }
  return(out)
}


#' Format the signed risk-difference cell for a single row.
#'
#' The risk difference is stored as a probability difference and displayed per
#' `per` people, so a stored `-4.88e-04` reads as `-4.88` per 10,000.
#'
#' The value is SIGNED and stays signed. The sign convention is fixed upstream
#' as `RD(t) = Risk_intervention(t) - Risk_comparator(t)`, so a protective
#' intervention gives a negative number, and that minus sign is the result. The
#' sign is written explicitly on the point estimate and on both bounds, so a
#' harm can never be read as an unsigned magnitude.
#'
#' There is no `abs()` anywhere in this function, and there must never be one.
#'
#' A non-finite risk difference renders as an EMPTY string, never as `"NA"` and
#' never as a zero: an empty cell says nothing was computed, whereas either of
#' those says something was.
#'
#' @param rd Numeric, the signed risk difference as a probability difference.
#' @param rd_lo,rd_hi Numeric, the interval bounds on the same scale.
#' @param per Numeric, the display denominator (default 10,000 people).
#' @return A character(1).
#' @noRd
.ff_rd_ci <- function(rd, rd_lo, rd_hi, per = 10000) {
  if (!is.finite(rd)) {
    return("")
  }
  if (!is.finite(rd_lo) || !is.finite(rd_hi)) {
    # Print NO point estimate. The bounds are NA when an arm carries no event
    # through this horizon, and in that case the point estimate is not a
    # contrast either. The risk of an arm without an event is exactly 0, so
    #
    #   RD = Risk_intervention - Risk_comparator = 0 - Risk_comparator
    #
    # is the comparator's own risk with a minus sign. It carries
    # no information from the other arm. Printing it under a risk-difference
    # header invites a reader to quote a one-arm quantity as a two-arm effect.
    return("not estimable")
  }
  point <- sprintf("%+.2f", rd * per)
  return(sprintf("%s (%+.2f to %+.2f)", point, rd_lo * per, rd_hi * per))
}


#' The common follow-up horizon, if any
#'
#' @param df A data.table as built by `.build_forest_df()`, carrying
#'   `follow_up`.
#' @return Numeric(1), the horizon in the units `follow_up` uses (weeks).
#' @noRd
.forest_horizon <- function(df) {
  if (!"follow_up" %in% names(df)) {
    return(NULL)
  }
  seen <- unique(as.numeric(df$follow_up))
  seen <- seen[!is.na(seen)]
  if (length(seen) != 1L) {
    return(NULL)
  }
  return(seen)
}


#' Format a follow-up horizon as the number a column header prints.
#'
#' An integer horizon prints with no decimal point (`156` gives `"156"`).
#' @param horizon Numeric(1), as returned by `.forest_horizon()`.
#' @return A character(1), with no unit.
#' @noRd
.ff_horizon <- function(horizon) {
  return(format(horizon, trim = TRUE, scientific = FALSE, drop0trailing = TRUE))
}


#' Read the number needed to treat and its direction from the same result
#' @noRd
.forest_nnt <- function(d) {
  cols <- c("nnt", "nnt_lo", "nnt_hi", "nnt_direction")
  if (!all(cols %in% names(d))) {
    return(rep("", nrow(d)))
  }
  return(.tte_nntb_cell(d$nnt, d$nnt_lo, d$nnt_hi, d$nnt_direction))
}


#' Check that the interval header agrees with the stored level
#' @noRd
.forest_rd_conf_level <- function(data, rd_conf_level) {
  .ff_conf_pct(rd_conf_level) # validates rd_conf_level, discards the string
  if (
    is.null(data) ||
      nrow(data) == 0L ||
      !"conf_level" %in% names(data)
  ) {
    return(rd_conf_level)
  }
  seen <- unique(as.numeric(data$conf_level))
  seen <- seen[!is.na(seen)]
  if (length(seen) == 0L) {
    return(rd_conf_level)
  }
  if (length(seen) > 1L) {
    stop(
      "data mixes confidence levels (",
      paste(seen, collapse = ", "),
      "); one column cannot carry two.",
      call. = FALSE
    )
  }
  if (!isTRUE(all.equal(seen, rd_conf_level))) {
    stop(
      "rd_conf_level (",
      rd_conf_level,
      ") disagrees with the level the intervals were computed at (",
      seen,
      "). The header would state a level the numbers do not have.",
      call. = FALSE
    )
  }
  return(seen)
}
