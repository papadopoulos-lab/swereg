# Helpers of `.tte_inclusion_labels()` and of `.format_window_label()` in
# R/consort.R. They sit in this file because R/consort.R is close to 1000 code
# lines.

#' The inclusion rules that one enrollment carries
#'
#' The global inclusion criteria come first. The `additional_inclusion`
#' entries of the enrollment whose type is an inclusion rule type follow.
#'
#' @param spec The parsed specification list.
#' @param enr The enrollment entry, or `NULL`.
#' @return A list of criterion entries.
#' @noRd
.tte_inclusion_label_rules <- function(spec, enr) {
  ics <- as.list(spec[["inclusion_criteria"]][["criteria"]] %||% list())
  for (ai in (enr$additional_inclusion %||% list())) {
    if (isTRUE(.tte_entry_type(ai) %in% .TTE_INCLUSION_RULE_TYPES)) {
      ics <- c(ics, list(ai))
    }
  }
  return(ics)
}


#' The eligibility column and the label of one inclusion rule
#'
#' @param ic One criterion entry.
#' @param fmt_line The two-line label formatter of the calling lookup.
#' @return `NULL` for an entry that an unnormalized spec holds. Otherwise a
#'   list with `col`, the eligibility column name, and `value`, the label.
#' @noRd
.tte_inclusion_rule_label <- function(ic, fmt_line) {
  impl <- ic$implementation
  sv <- impl$source_variable_combined
  ww <- impl$window_weeks
  # An unnormalized spec carries neither. `.tte_eligible_col_name()` would
  # then build a name the skeleton never holds.
  if (is.null(sv) || !nzchar(sv) || !is.numeric(ww) || length(ww) != 1L) {
    return(NULL)
  }
  col <- .tte_eligible_col_name(.tte_entry_type(ic), impl)
  value <- fmt_line(
    .criterion_unmet_name(ic) %||%
      .tte_washout_prose(impl, voice = "failure") %||%
      sv,
    .format_window_label(window = impl$window, window_weeks = ww)
  )
  return(list(col = col, value = value))
}


#' The name of an inclusion step, for the people it removes
#'
#' "No earlier statin" removes people with "Earlier statin". Any other name
#' states what the removed people lack, as "Not met: Diagnosis of asthma".
#'
#' @param ic One criterion entry.
#' @return Character(1), or `NULL` for an entry without a name.
#' @noRd
.criterion_unmet_name <- function(ic) {
  name <- ic$name
  if (is.null(name)) {
    return(NULL)
  }
  if (startsWith(name, "No ")) {
    return(.tte_failure_name(name))
  }
  return(paste("Not met:", name))
}


#' Add the label of each `isoyear_range` entry of one enrollment
#'
#' @param out The named character vector of labels so far.
#' @param enr The enrollment entry, or `NULL`.
#' @param fmt_line The two-line label formatter of the calling lookup.
#' @return `out`, with one element per `isoyear_range` entry.
#' @noRd
.tte_isoyear_range_labels <- function(out, enr, fmt_line) {
  for (ai in (enr$additional_inclusion %||% list())) {
    if (identical(.tte_entry_type(ai), "isoyear_range")) {
      col <- .tte_isoyear_range_col_name(ai)
      out[col] <- fmt_line(
        "Outside of enrollment study years",
        sprintf("%s - %s", ai$min, ai$max)
      )
    }
  }
  return(out)
}


#' The label of a window given in weeks
#'
#' A helper of `.format_window_label()` in R/consort.R. A string becomes a
#' number first. `Inf` reads as "ever before".
#'
#' @param w The window in weeks, as a number or as a string. Not `NULL`.
#' @return A length-1 character string, or `NA` when `w` is not a number.
#' @noRd
.window_weeks_label <- function(w) {
  if (is.character(w)) {
    w_num <- suppressWarnings(as.numeric(w))
    if (is.na(w_num)) {
      return(NA_character_)
    }
    w <- w_num
  }
  if (!is.numeric(w) || is.na(w)) {
    return(NA_character_)
  }
  if (is.infinite(w)) {
    return("ever before baseline")
  }
  w_int <- as.integer(w)
  return(sprintf("%d weeks before baseline", w_int))
}


#' The exclusion rule that builds a criterion column
#'
#' @param crit The criterion column name.
#' @param spec_cores The list of `.criterion_spec_cores()`.
#' @return The matched core, or `NULL`.
#' @noRd
.criterion_match_column <- function(crit, spec_cores) {
  crit <- .criterion_normalise(crit)
  for (s in spec_cores) {
    if (identical(crit, .criterion_normalise(s$column))) {
      return(s)
    }
  }
  return(NULL)
}
