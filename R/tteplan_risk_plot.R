#' Plot cumulative risk and the numbers at risk
#'
#' The curve shows cumulative incidence with death as a competing event.
#' A count is the number of distinct persons at risk at the supplied week.
#'
#' @param data One panel with columns `arm`, `week`, `risk` and `at_risk`.
#'   Supply risk as a probability and one row per arm and week.
#'   A curve without week zero starts at zero risk without an extra count.
#'   The optional columns `horizon_reportable_weeks` and `follow_up` mark the withheld period in weeks.
#' @param labels A character vector of arm labels named by arm, in legend order.
#' @param title Optional panel title.
#' @param ylim Optional limits on the probability scale.
#' @return A patchwork plot with a risk table.
#' @family tte_plan
#' @seealso [TTEPlan], `vignette("tte-workflow")`.
#' @examples
#' arms <- c(C = "Control", A = "First", B = "Second")
#' d <- data.frame(
#'   arm = rep(names(arms), each = 2), week = c(4, 9),
#'   risk = c(0.05, 0.08, 0.03, 0.04, 0.04, 0.07),
#'   at_risk = c(51, 48, 37, 33, 42, 39)
#' )
#' q <- tteplan_risk_plot(d, arms)
#' @export
tteplan_risk_plot <- function(data, labels, title = NULL, ylim = NULL) {
  arms <- .exhibit_labels(labels, unique(as.character(data$arm)))
  curve <- data.table::data.table(
    follow_up_interval = as.numeric(data$week),
    risk = data$risk,
    surv = 1 - data$risk,
    n_persons_at_risk = data$at_risk,
    group = unname(arms[as.character(data$arm)])
  )
  data.table::setorderv(curve, c("group", "follow_up_interval"))
  return(.render_survival_curve(
    curve,
    "follow_up_interval",
    scale = "cumulative_failure",
    title = title,
    ylim = ylim,
    arm_labels = unname(arms),
    horizon_weeks = unique(data[["horizon_reportable_weeks"]]),
    follow_up = unique(data[["follow_up"]])
  ))
}
