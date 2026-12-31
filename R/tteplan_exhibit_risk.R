# The risk curves as an exhibit.

#' Get cumulative risks and the numbers at risk
#'
#' The data hold one row per emulated trial, estimand, arm and week.
#' The risk is missing after the reportable horizon of the minimum-events rule.
#'
#' @param results The results object that `$export_tables()` wrote to `results.qs2`, or a [TTEPlan].
#' @param enrollments,outcomes,estimand Enrollment ids, outcome variables and `"pp"` or `"itt"`.
#'   Each combination is one panel of the figure.
#'   The defaults come from `study$primary_result`.
#' @param follow_up The follow-up in weeks. The default is that of `study$primary_result`.
#' @param weights `"truncated"` or `"untruncated"`.
#' @param age_group An age group of the trial grid, if several trials differ in it.
#' @param labels A named vector, enrollment id = label of the comparison.
#' @return A data.table with `panel`, the selection, `arm`, `arm_name`, `reference`, `arm_order`, `week`, `risk` and `at_risk`.
#'   `at_risk` counts distinct persons.
#'   `horizon_reportable_weeks` and `follow_up` mark the withheld period.
#'   For clone-censor-weight, the arms with a minimum have the decision of their contrast against the comparator, and `same_until_week` says until when they are the same.
#'   `every_stop` says that the weeks are all stop times of the analysis.
#' @family tte_exhibits
#' @seealso [tteplan_risk_plot()], `vignette("tte-exhibits")`.
#' @examples
#' \dontrun{
#' results <- qs2::qs_read("results/v001/results.qs2")
#' tteplan_risk_plot(tteplan_risk_data(results, estimand = c("pp", "itt")))
#' }
#' @export
tteplan_risk_data <- function(
  results,
  enrollments = NULL,
  outcomes = NULL,
  follow_up = NULL,
  estimand = NULL,
  weights = "truncated",
  age_group = NULL,
  labels = NULL
) {
  results <- .exhibit_results(results)
  selection <- .exhibit_grid(
    enrollments = .exhibit_primary(results, "enrollment", enrollments),
    outcomes = .exhibit_primary(results, "outcome", outcomes),
    follow_up = .exhibit_primary(results, "weeks", follow_up),
    estimand = .exhibit_primary(results, "estimand", estimand),
    weights = weights,
    age_group = age_group
  )
  selection <- .exhibit_label_rows(results, selection, labels, "none")
  est <- .exhibit_match(results, selection)
  # Several contrasts of one trial share its curves.
  est <- est[!duplicated(est$selected)]
  rows <- lapply(seq_len(nrow(est)), function(i) {
    e <- est[i]
    return(cbind(
      e[, .RISK_KEYS, with = FALSE],
      .exhibit_curve(results, e)
    ))
  })
  out <- data.table::rbindlist(rows, fill = TRUE)
  data.table::setnames(out, "label", "panel")
  return(out[])
}

.RISK_KEYS <- c(
  "label",
  "ett_id",
  "enrollment_id",
  "outcome_var",
  "outcome_name",
  "estimand",
  "weights"
)

.exhibit_curve <- function(results, e) {
  curves <- results$curves
  cv <- curves[which(
    curves$ett_id == e$ett_id &
      curves$estimand == e$estimand &
      curves$weights == e$weights
  )]
  weeks <- e$horizon_reportable_weeks
  if (!is.na(e[["analysis"]] %||% NA)) {
    all <- which(cv$analysis %in% "all_periods")
    cv <- cv[all]
    # Each arm has a last week of its own.
    weeks <- cv$horizon_reportable_weeks
  }
  arms <- .exhibit_arms(results, e$enrollment_id)
  i <- match(as.character(cv$arm), arms$arm)
  absent <- setdiff(arms$arm, cv$arm)
  if (length(absent) || anyNA(i) || anyNA(cv$n_persons_at_risk)) {
    stop(
      "No complete stored risk curve for ",
      e$label,
      " (",
      e$ett_id,
      ", ",
      .TTE_ESTIMANDS[[e$estimand]],
      "). Run s3 again.",
      call. = FALSE
    )
  }
  out <- cbind(
    arms[i, -"enrollment_id"],
    .risk_rows(cv, weeks, e$follow_up)
  )
  same <- results$arms[["same_until_week"]]
  if (!is.null(same)) {
    week <- unique(same[results$arms$enrollment_id == e$enrollment_id])
    data.table::set(out, j = "same_until_week", value = week[1L])
  }
  return(out[order(out$arm_order, out$week)])
}

#' The rows of `tteplan_risk_plot()` from the stored curves of one trial
#'
#' `$export()` and `tteplan_risk_data()` both draw these rows.
#'
#' @param cv Rows of `$get_curves()`.
#' @param reportable,follow_up The reportable horizon and the follow-up, in weeks.
#'   `reportable` MAY have one value for each row, because the arms of
#'   clone-censor-weight have decisions of their own.
#' @return A data.table. The risk is `NA` after the reportable horizon.
#' @noRd
.risk_rows <- function(cv, reportable, follow_up) {
  risk <- cv$risk
  reportable <- as.numeric(reportable)
  if (length(reportable) != nrow(cv)) {
    reportable <- reportable[1L]
  }
  risk[which(cv$follow_up_interval > reportable)] <- NA_real_
  return(data.table::data.table(
    week = cv$follow_up_interval,
    risk = risk,
    at_risk = cv$n_persons_at_risk,
    # s3 stores each stop time of the analysis.
    every_stop = TRUE,
    horizon_reportable_weeks = reportable,
    follow_up = as.numeric(follow_up)[1L]
  ))
}
