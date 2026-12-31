#' Plot cumulative risk and the numbers at risk
#'
#' The curve shows cumulative incidence with death as a competing event.
#' A count is the number of distinct persons at risk at a tick of the time axis.
#'
#' @details
#' The axis shows weeks for a follow-up under one year, months under two years and years from then on.
#' A year has 52 weeks.
#' A tick without a supplied week has no count.
#' If the column `every_stop` is `TRUE`, the data hold each week in which the count can change, and such a tick takes the count of the next supplied week.
#' [tteplan_risk_data()] sets that column.
#'
#' @param data The data of [tteplan_risk_data()], or one panel with columns `arm`, `week`, `risk` and `at_risk`.
#'   Supply risk as a probability and one row per arm and week.
#'   A curve without week zero starts at zero risk without an extra count.
#'   The optional columns `horizon_reportable_weeks` and `follow_up` mark the withheld period in weeks.
#'   The optional column `same_until_week` states until which week all arms follow the same strategy.
#'   Several values in the optional column `panel` give one panel each, below each other.
#' @param labels A character vector of arm labels named by arm, in legend order.
#'   The default uses `arm_name` and `arm_order` of the data.
#' @param title Optional title.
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
tteplan_risk_plot <- function(data, labels = NULL, title = NULL, ylim = NULL) {
  panels <- unique(data[["panel"]])
  if (length(panels) < 2L) {
    return(.risk_panel(data, labels, title, ylim))
  }
  plots <- lapply(panels, function(p) {
    return(patchwork::wrap_elements(
      full = .risk_panel(data[data$panel == p, ], labels, p, ylim)
    ))
  })
  out <- patchwork::wrap_plots(plots, ncol = 1L)
  if (is.null(title)) {
    return(out)
  }
  return(out + patchwork::plot_annotation(title = title))
}

.risk_panel <- function(data, labels, title, ylim) {
  arms <- .exhibit_labels(
    labels %||% .exhibit_arm_labels(data),
    unique(as.character(data$arm))
  )
  same <- unique(stats::na.omit(data[["same_until_week"]]))
  subtitle <- if (length(same)) {
    paste0("Same strategy until week ", .doc_count(same), ".")
  }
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
    subtitle = subtitle,
    ylim = ylim,
    arm_labels = unname(arms),
    horizon_weeks = unique(data[["horizon_reportable_weeks"]]),
    follow_up = unique(data[["follow_up"]]),
    every_stop = isTRUE(all(data[["every_stop"]] %||% FALSE))
  ))
}
