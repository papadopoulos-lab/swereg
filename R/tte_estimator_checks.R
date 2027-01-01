# Checks for subgroup estimates and weight models.

#' Stop unless the data of a subgroup analysis carry its columns
#'
#' It also runs `.tte_check_estimate()`.
#'
#' @param self A `TTEEnrollment`.
#' @param data `self$data`.
#' @param weight_col Character(1), the weight column.
#' @param subgroup_var Character(1), a categorical baseline column.
#' @return `invisible(NULL)`, called for the errors.
#' @noRd
.tte_emtest_check_columns <- function(self, data, weight_col, subgroup_var) {
  if (!weight_col %in% names(data)) {
    stop("weight_col '", weight_col, "' not found in data", call. = FALSE)
  }
  if (!subgroup_var %in% names(data)) {
    stop("subgroup_var '", subgroup_var, "' not found in data", call. = FALSE)
  }
  if (!"event" %in% names(data)) {
    stop(
      "'event' column not found. Run $s4_prepare_for_analysis() first.",
      call. = FALSE
    )
  }
  return(.tte_check_estimate(self, weight_col))
}


#' Stop before an estimate that its weight or its persons cannot support
#'
#' A treatment weight alone ignores the censoring of the per-protocol analysis.
#' A row without a person has no place in the bootstrap of persons.
#'
#' @inheritParams .tte_emtest_check_columns
#' @return `invisible(NULL)`, called for the errors.
#' @noRd
.tte_check_estimate <- function(self, weight_col) {
  person_var <- self$design$person_id_var
  n_missing <- sum(is.na(self$data[[person_var]]))
  if (n_missing > 0L) {
    stop(
      "The person identifier '",
      person_var,
      "' is missing in ",
      n_missing,
      " of ",
      nrow(self$data),
      " rows.",
      call. = FALSE
    )
  }
  if (
    weight_col %in%
      c("ipw", "ipw_trunc") &&
      "prepare_outcome" %in% self$steps_completed &&
      !identical(self$estimand, "itt")
  ) {
    stop(
      "Cannot use '",
      weight_col,
      "' as weight_col after per-protocol censoring.\n",
      "Use a per-protocol weight (e.g. 'analysis_weight_pp_trunc'), or ",
      "prepare with estimand = \"itt\".",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}


#' Is this the knot warning of `splines::ns()`?
#'
#' `splines::ns(x, df = 3)` puts its two interior knots at the tertiles of `x`.
#' A short panel holds a third or more of its rows at the first follow-up
#' interval, so the lower tertile ties with the boundary knot. `ns()` then
#' moves that knot just inside the boundary, and warns.
#'
#' @param w A warning condition.
#' @return `TRUE` for the knot warning of `ns()`, `FALSE` otherwise.
#' @noRd
.tte_is_ns_knot_shove <- function(w) {
  return(grepl(
    "shoving 'interior' knots matching boundary knots to inside",
    conditionMessage(w),
    fixed = TRUE
  ))
}
