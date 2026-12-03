# The helpers of `.tte_assert_horizon_rule_current()` in
# R/tte_horizon_rule.R. They judge one stored horizon record, and they hold
# the refusals of the guard.

#' The enrollment of one ETT
#'
#' @param ett_enrollment Named character vector, the enrollment of each ETT,
#'   keyed by the ETT id.
#' @param eid Character(1), the ETT id.
#' @return Character(1), or `NA` when `ett_enrollment` does not hold `eid`.
#' @noRd
.tte_horizon_ett_enrollment <- function(ett_enrollment, eid) {
  if (eid %in% names(ett_enrollment)) {
    return(ett_enrollment[[eid]])
  }
  return(NA_character_)
}


#' The rule value of a horizon record that holds a decision
#'
#' @param rec One stored horizon record, or any other value.
#' @return The recorded `rule$min_expected_events`, or `NULL` when `rec` holds
#'   no decision. A decision is a `withheld` of `TRUE` or `FALSE` and one
#'   numeric rule value.
#' @noRd
.tte_horizon_record_rule <- function(rec) {
  got <- if (is.list(rec)) rec$rule$min_expected_events else NULL
  w <- if (is.list(rec)) rec$withheld else NULL
  decided <- is.logical(w) && length(w) == 1L && !is.na(w)
  if (!decided || !is.numeric(got) || length(got) != 1L) {
    return(NULL)
  }
  return(got)
}


#' The text that names a record with another exemption than the spec
#'
#' @param eid Character(1), the ETT id.
#' @param enr Character(1), the enrollment of the ETT, or `NA`.
#' @param got_exempt,want_exempt Logical(1), the stored and the current
#'   exemption.
#' @return Character(1), or `character(0)` when the two agree.
#' @noRd
.tte_horizon_exempt_flip <- function(eid, enr, got_exempt, want_exempt) {
  if (identical(got_exempt, want_exempt)) {
    return(character(0))
  }
  return(paste0(
    eid,
    " (enrollment ",
    enr,
    ": stored ",
    tolower(got_exempt),
    ", spec ",
    tolower(want_exempt),
    ")"
  ))
}


#' Stop on a stored result that holds no decision, or an ITT decision of its own
#'
#' @param absent Character vector, the ETT estimands without a decision.
#' @param own_itt Character vector, the ETTs with an ITT record decided alone.
#' @param where Character(1), the method name for the message.
#' @return `invisible(NULL)`.
#' @noRd
.tte_stop_horizon_undecided <- function(absent, own_itt, where) {
  if (length(absent) > 0L) {
    stop(
      where,
      ": ",
      length(absent),
      " stored ETT estimand(s) hold no decision of the minimum-events rule: ",
      paste(utils::head(absent, 5L), collapse = ", "),
      ". A result stored before swereg 27.2.14 holds none. Rerun ",
      "$s3_analyze() to apply the current rule.",
      call. = FALSE
    )
  }
  if (length(own_itt) > 0L) {
    stop(
      where,
      ": the stored intention-to-treat results of ",
      length(own_itt),
      " ETT(s) (",
      paste(utils::head(own_itt, 5L), collapse = ", "),
      ") were judged on their own, as before swereg 27.3.0. The ",
      "intention-to-treat estimate now follows the per-protocol decision. ",
      "Rerun $s3_analyze() to apply it.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}


#' Stop on a stored decision that the current spec would not make
#'
#' @param source_bad Character vector, from `.tte_horizon_source_problems()`.
#' @param stale Character vector, the ETTs judged with another rule value.
#' @param seen Numeric vector, the rule values of those ETTs.
#' @param want Numeric(1) or `NULL`, the rule value of the spec.
#' @param flipped Character vector, from `.tte_horizon_exempt_flip()`.
#' @param where Character(1), the method name for the message.
#' @return `invisible(NULL)`.
#' @noRd
.tte_stop_horizon_outdated <- function(
  source_bad,
  stale,
  seen,
  want,
  flipped,
  where
) {
  if (length(source_bad) > 0L) {
    stop(
      where,
      ": the stored results of ",
      length(source_bad),
      " ETT(s) with a follow-up that is not a whole number of years do not ",
      "hold the current decision of their source ETT, the ETT at the next ",
      "whole year: ",
      paste(utils::head(source_bad, 5L), collapse = ", "),
      ". Rerun $s3_analyze() to apply it.",
      call. = FALSE
    )
  }
  if (length(stale) > 0L) {
    stop(
      where,
      ": the stored results of ",
      length(unique(stale)),
      " ETT(s) (",
      paste(utils::head(unique(stale), 5L), collapse = ", "),
      ") were judged with min_expected_events_per_arm_per_year = ",
      paste(format(sort(unique(seen)), digits = 15L), collapse = ", "),
      ", and the spec holds ",
      if (is.null(want)) {
        "no min_expected_events_per_arm_per_year"
      } else {
        format(want, digits = 15L)
      },
      ". Rerun $s3_analyze() to apply the current rule.",
      call. = FALSE
    )
  }
  if (length(flipped) > 0L) {
    stop(
      where,
      ": the stored results of ",
      length(flipped),
      " ETT(s) were judged with another minimum_events_rule_exempt than ",
      "the spec now gives their enrollment: ",
      paste(utils::head(flipped, 5L), collapse = ", "),
      ". Rerun $s3_analyze() to apply the current exemption.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}
