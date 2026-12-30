#' Plot risk differences and risk ratios
#'
#' The forest plot shows signed risk differences per 10,000 people and risk ratios with their confidence intervals.
#' Each arm contributes observed events, weighted person-years and the weighted rate.
#'
#' @param data The data of [tteplan_estimates_data()], or a data frame with one row per contrast, in plot order.
#'   Use rows of `TTEPlan$get_estimates()` for one estimand and weighting.
#'   Supply `enrollment_name`, `outcome_name`, `follow_up` in weeks, `intervention_name` and `comparator_name`.
#'   Supply `events_unweighted_int`, `py_int`, `rate_int` and their `_cmp` counterparts.
#'   A dash marks a missing value, including a subgroup rate that the analysis did not store.
#'   The estimates are `rd` (a probability difference), `rd_lo`, `rd_hi`, `rr`, `rr_lo` and `rr_hi`.
#'   The stored decisions are `interval_status`, `rr_status` and `horizon_status`.
#'   The optional columns `nnt`, `nnt_lo`, `nnt_hi` and `nnt_direction` give the number needed to treat.
#'   It reads "not reported" if the interval of the risk difference includes zero.
#'   The optional column `group_label` sets the group headings.
#'   If a group has several pairs of arm names, each row label names its pair.
#'   A trial identifier MAY occur in several contrasts.
#'   The optional column `label` holds the text of each row, so one plot can show several estimands or weightings.
#'   The optional column `rate_per` holds the person-years in the base of the stored rates.
#' @param title Optional title.
#' @param label_format Optional label template, for example `"{outcome_name} ({follow_up}w)"`.
#'   A named vector sets the template by `ett_id`.
#' @param desc_header Optional heading for the labels.
#' @param role_headers Optional named vector of headings for `outcome_role` within groups.
#' @param conf_level Confidence level of the intervals.
#'   The default uses the stored `conf_level`, or 0.95 if absent.
#' @param rate_per The person-years in the base of the rates that the plot shows, for example 10000.
#'   The default is that of the data, or 100,000 if the data do not state it.
#' @param label_width The characters in a line of a label.
#'   The default is 60 for data with the column `label`. Other labels stay on one line.
#' @return A patchwork plot. Its attribute `figure_size` holds the width and the height in inches.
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
#' @export
tteplan_forest_plot <- function(
  data,
  title = NULL,
  label_format = NULL,
  desc_header = NULL,
  role_headers = NULL,
  conf_level = NULL,
  rate_per = NULL,
  label_width = NULL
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
    rd_conf_level = conf_level,
    rate_per = rate_per,
    label_width = label_width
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
