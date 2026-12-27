# Checks that more than one estimator reads: the columns of a subgroup
# analysis, and the warning of `splines::ns()` that marks no fit problem.

#' Stop unless the data of a subgroup analysis carry its columns
#'
#' The column checks of `$rd_by_subgroup()` and `$effect_modification_test()`.
#' They also refuse an IPW-only weight after per-protocol censoring.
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
  ipw_only_cols <- c("ipw", "ipw_trunc")
  if (
    weight_col %in%
      ipw_only_cols &&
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
#' The warning does not mark a fit problem. Measured on a panel with 4
#' distinct values of `tstart`: the basis is full rank and the fit converges.
#' The treatment coefficient and its standard error equal those of the
#' `factor(tstart)` fit, because both terms span the same columns. On a panel
#' with 8 values, the ratio differs from the `factor(tstart)` fit by 0.04%.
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
