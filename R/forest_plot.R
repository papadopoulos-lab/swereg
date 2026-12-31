#' Plot risk differences and risk ratios
#'
#' The forest plot draws the risk difference per 10,000 persons with its interval, for a landscape page.
#' The observed events of each arm, the risk difference and the risk ratio stand beside it as text.
#'
#' @details
#' The figure is 10 inches wide, and its smallest text has 8.5 points.
#' With clone-censor-weight only, it is 8.4 inches wide, and shows the risk in each arm in place of the events.
#' The function sets the height from the rows, and long labels take several lines.
#' About 25 rows of one line fit on a landscape page.
#'
#' One rule sets the decimals of all risk differences.
#' They have one decimal if the largest absolute value in the figure is under 10, and none otherwise.
#'
#' The text below the axis says which arm each side favours.
#' It counts an event as a harm, so a lower risk favours an arm.
#' A withheld or not estimable row has text and no mark.
#'
#' [tteplan_estimates_table()] has the person-years, the rates and the number needed to treat.
#'
#' @param data The data of [tteplan_estimates_data()], or a data frame with one row per contrast, in plot order.
#'   Use rows of `TTEPlan$get_estimates()` for one estimand and weighting.
#'   Supply `enrollment_name`, `outcome_name`, `follow_up` in weeks, `intervention_name` and `comparator_name`.
#'   Supply `events_unweighted_int`, `py_int`, `rate_int` and their `_cmp` counterparts.
#'   A dash marks a missing count.
#'   The estimates are `rd` (a probability difference), `rd_lo`, `rd_hi`, `rr`, `rr_lo` and `rr_hi`.
#'   The stored decisions are `interval_status`, `rr_status` and `horizon_status`.
#'   The optional column `group_label` sets the group headings.
#'   If a group has several pairs of arm names, each row label names its pair.
#'   A trial identifier MAY occur in several contrasts.
#'   The optional column `label` holds the text of each row, so one plot can show several estimands or weightings.
#' @param title Optional title.
#' @param label_format Optional label template, for example `"{outcome_name} ({follow_up}w)"`.
#'   A named vector sets the template by `ett_id`.
#' @param desc_header Optional heading for the labels.
#' @param role_headers Optional named vector of headings for `outcome_role` within groups.
#' @param conf_level Confidence level of the intervals.
#'   The default uses the stored `conf_level`, or 0.95 if absent.
#' @return A patchwork plot. Its attribute `figure_size` holds the width and the height in inches.
#'   Save the plot at that size.
#' @family tte_plan
#' @seealso [TTEPlan], `vignette("tte-workflow")`.
#' @examples
#' d <- data.frame(
#'   enrollment_name = "Treatment", outcome_name = "Admission", follow_up = 52,
#'   intervention_name = "Treated", comparator_name = "Untreated",
#'   events_unweighted_int = 15, py_int = 992, rate_int = 1503,
#'   events_unweighted_cmp = 20, py_cmp = 989, rate_cmp = 2045,
#'   rd = -0.005, rd_lo = -0.017, rd_hi = 0.007,
#'   rr = 0.75, rr_lo = 0.39, rr_hi = 1.46,
#'   interval_status = "spans null", rr_status = "ok",
#'   horizon_status = "all windows pass"
#' )
#' q <- tteplan_forest_plot(d)
#' attr(q, "figure_size")
#' @export
tteplan_forest_plot <- function(
  data,
  title = NULL,
  label_format = NULL,
  desc_header = NULL,
  role_headers = NULL,
  conf_level = NULL
) {
  levels <- stats::na.omit(data[["conf_level"]])
  if (is.null(conf_level)) {
    conf_level <- if (length(levels)) levels[[1L]] else 0.95
  }
  rendered <- .render_combined_forest_plot(
    data.table::as.data.table(data),
    title = title,
    label_format = label_format,
    desc_header = desc_header,
    role_headers = role_headers,
    rd_conf_level = conf_level
  )
  q <- rendered$plot
  attr(q, "figure_size") <- c(width = rendered$width, height = rendered$height)
  return(q)
}

#' Save the same plot that a manuscript can draw from its table
#' @noRd
.write_forest <- function(
  df,
  spec,
  label_format,
  role_headers,
  conf_level,
  dir,
  base
) {
  if (is.null(df)) {
    return(invisible(NULL))
  }
  q <- tryCatch(
    tteplan_forest_plot(
      df,
      title = spec$title,
      label_format = label_format,
      desc_header = spec$desc_header,
      role_headers = role_headers,
      conf_level = conf_level
    ),
    error = function(e) {
      warning(
        "Forest plot rendering failed: ",
        conditionMessage(e),
        call. = FALSE
      )
      return(NULL)
    }
  )
  if (is.null(q)) {
    return(invisible(NULL))
  }
  size <- attr(q, "figure_size")
  return(invisible(.save_plot_sidecars(
    q,
    size[["width"]],
    size[["height"]],
    dir,
    base
  )))
}
