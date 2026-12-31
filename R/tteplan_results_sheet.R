#' Excel number formats for the three NUMERIC risk-difference columns that the
#' single-estimand results sheets carry after the measurement block. The
#' interval is a fourth column and stays a display string.
#'
#' The risk-difference format prints an explicit `+` on a positive value. The
#' sign is the clinical direction, so it is not decoration. `+4.88` and `-4.88`
#' are opposite results, and a reader must not have to look for a minus.
#' @noRd
.RD_SHEET_NUMFMT <- c(
  "Persons with event (int)" = "#,##0",
  "Persons with event (cmp)" = "#,##0",
  "Risk difference per 10,000" = "+0.00;-0.00;0.00"
)


#' Build the four risk-difference cells for one row of a results sheet.
#'
#' The two counts are distinct PEOPLE who had the outcome, unweighted. They are
#' NOT the `Events (int)` / `Events (cmp)` columns in the measurement block.
#' Those are weighted sums over event ROWS, and they count one woman twice when
#' she carries the event in two of her sequential trials. The headers say which
#' is which.
#'
#' The risk difference keeps its sign and is scaled to 10,000 people, matching
#' the forest figure.
#'
#' A risk difference the minimum-events rule withheld has no number. Its
#' interval cell reads `NE`, and the list carries the attribute `withheld =
#' TRUE`, so the sheet writer puts `NE` in the risk-difference cell too. The two
#' counts stay.
#'
#' @param rd_row A one-row table carrying the `$get_estimates()` risk-difference
#'   columns (`persons_event_int`, `persons_event_cmp`, `rd`, `rd_lo`,
#'   `rd_hi` and `interval_status`), or NULL.
#' @return An unnamed list of four cells: two counts, the risk difference, and
#'   its interval as a display string.
#' @noRd
.rd_sheet_cells <- function(rd_row) {
  if (is.null(rd_row) || nrow(rd_row) == 0L) {
    return(list(NA_real_, NA_real_, NA_real_, NA_character_))
  }
  per <- 10000
  pick <- function(nm) as.numeric(rd_row[[nm]])[1]
  if (.tte_horizon_withheld(rd_row[["interval_status"]])[1L] %in% TRUE) {
    cells <- list(
      pick("persons_event_int"),
      pick("persons_event_cmp"),
      NA_real_,
      "NE"
    )
    attr(cells, "withheld") <- TRUE
    return(cells)
  }
  rd <- pick("rd")
  lo <- pick("rd_lo")
  hi <- pick("rd_hi")
  return(list(
    pick("persons_event_int"),
    pick("persons_event_cmp"),
    if (is.finite(rd)) rd * per else NA_real_,
    if (is.finite(lo) && is.finite(hi)) {
      sprintf("%+.2f to %+.2f", lo * per, hi * per)
    } else {
      NA_character_
    }
  ))
}


#' Keep the risk ratio numeric and print its interval separately
#' @noRd
.rr_sheet_cells <- function(x) {
  if (is.null(x) || !nrow(x)) {
    return(list(NA_real_, NA_character_))
  }
  if (.forest_withheld(x) || .tte_horizon_withheld(x$rr_status)) {
    return(list(NA_real_, "NE"))
  }
  if (!is.finite(x$rr)) {
    return(list(NA_real_, NA_character_))
  }
  return(list(x$rr, .ratio_sheet_ci(x$rr_lo, x$rr_hi)))
}


#' Use the precision of the forest plot for a ratio interval
#' @noRd
.ratio_sheet_ci <- function(lo, hi) {
  if (!is.finite(lo) || !is.finite(hi)) {
    return("no CI")
  }
  return(paste(.ff_ratio_num(lo), "to", .ff_ratio_num(hi)))
}


#' The minimum-events rule of a plan, as TARGET prose
#'
#' Item 6h of the TARGET checklist states the rule from
#' `spec$min_expected_events_per_arm_per_year`.
#' The checklist calls `.tte_assert_horizon_rule_current()` first, so every
#' stored result was judged with this value.
#'
#' When the spec exempts an enrollment, the withholding sentence carries
#' ", except in an exempt comparison,". The sentence of
#' `.tte_exempt_rule_sentence()` then names the exempt enrollments. It
#' follows the subgroup sentence. With a threshold of 0 the sentence ends the text.
#'
#' @param spec `plan$spec`. It MUST carry
#'   `min_expected_events_per_arm_per_year`.
#' @param ccw Logical(1). `TRUE` for clone-censor-weight, which has no subgroups.
#' @return A character(1) of whole sentences, separated by spaces. With
#'   `min_expected_events_per_arm_per_year` 0, one sentence says that the rule
#'   withheld no estimate.
#' @noRd
.plan_horizon_rule_text <- function(spec, ccw = FALSE) {
  .tte_assert_horizon_rule_present(spec, "print_target_checklist()")
  value <- as.numeric(spec[["min_expected_events_per_arm_per_year"]])
  k <- format(value, trim = TRUE, scientific = FALSE)
  first <- .doc_paragraph("target_minimum", m = k)
  null_def <- .doc_paragraph("target_null")
  exempt <- .tte_exempt_rule_sentence(spec)
  if (value == 0 && ccw) {
    return(.doc_paragraph("rule_off", "past"))
  }
  if (value == 0) {
    return(paste0(
      first,
      ", so it withheld no estimate. ",
      null_def,
      if (!is.null(exempt)) paste0(" ", exempt)
    ))
  }
  return(paste0(
    first,
    ". ",
    paste0(
      .doc_paragraph("target_year", "past", weeks = .HORIZON_WINDOW_WEEKS),
      " "
    ),
    null_def,
    " ",
    paste0(
      .doc_withheld_names(
        .doc_paragraph(
          "target_withheld",
          exception = if (!is.null(exempt)) "except in an exempt comparison, "
        ),
        ccw
      ),
      " "
    ),
    if (length(spec$subgroups %||% list()) > 0L && !ccw) {
      paste0(.doc_paragraph("target_subgroup_rule"), " ")
    },
    if (!is.null(exempt)) paste0(exempt, " "),
    .doc_paragraph(if (ccw) "target_rule_limits" else "target_reporting")
  ))
}


#' Pick the accessor row that carries the risk difference of one ETT.
#'
#' @param est A `$get_estimates()` table.
#' @param hit Integer vector, the rows of `est` for one ETT and one estimand
#'   and weighting combination.
#' @param rd_slot Character(1) or NULL, the risk-difference slot. `NULL`
#'   means the caller asked for no risk difference.
#' @return A one-row table, or `NULL` when there is no stored risk difference.
#' @noRd
.results_rd_row <- function(est, hit, rd_slot) {
  if (
    is.null(rd_slot) ||
      length(hit) == 0L ||
      !isTRUE(est$rd_stored[hit[1L]])
  ) {
    return(NULL)
  }
  return(est[hit[1L]])
}


#' Resolve the confidence level the risk-difference interval header states.
#'
#' One header covers the whole column, so every interval under it must have
#' been computed at one level. This keeps the contract `.forest_rd_conf_level()`
#' sets for the figure: refuse rather than print a level the numbers do not
#' have.
#'
#' @param levels Numeric vector of per-row confidence levels, `NA` allowed.
#' @return A character(1) percentage with no percent sign. Falls back to `"95"`
#'   when no row recorded a level.
#' @noRd
.rd_sheet_conf_pct <- function(levels) {
  seen <- unique(as.numeric(levels))
  seen <- seen[!is.na(seen)]
  if (length(seen) == 0L) {
    return(.ff_conf_pct(0.95))
  }
  if (length(seen) > 1L) {
    stop(
      "the risk differences on this sheet mix confidence levels (",
      paste(seen, collapse = ", "),
      "); one column cannot carry two.",
      call. = FALSE
    )
  }
  return(.ff_conf_pct(seen))
}
