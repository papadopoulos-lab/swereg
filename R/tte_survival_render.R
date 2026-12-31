# Rendering one weighted discrete-time risk curve: its risk-table break
# times, its two arm labels, and the figure itself.

#' Pick the stop times a risk table labels.
#'
#' The panel can hold one stop time per follow-up week, and a risk
#' table with fifty-two columns is unreadable. This thins the observed stop
#' time times down to at most `max_n` of them.
#'
#' The chosen times are ALSO the x breaks of both panels, so every labelled
#' tick has a count under it and every count sits on a tick.
#'
#' The selection counts BACKWARDS from the last stop time, in steps of
#' one fixed stride. Every gap between adjacent chosen stop times is
#' therefore the same number of stop times wide, and the last stop
#' time is always chosen.
#'
#' The direction is the whole point, and it is a defect fix. Counting forwards
#' from the first stop time and then adding the last one leaves a short
#' final gap of `(n - 1) %% stride` stop times. On a real 156-week
#' national-registry panel that gap was 12 weeks against a 20-week stride. Two
#' six-digit counts at adjacent labelled weeks then printed on top of each
#' other, as one unreadable ten-digit run. Counting backwards cannot produce a
#' short gap at either end, because the leftover stop times are dropped
#' rather than labelled.
#'
#' Do not fix a collision by shrinking the font instead. The figure is a
#' publication artefact, and a smaller font trades one legibility problem for
#' another.
#'
#' @param times Numeric, the sorted unique stop times present in
#'   the curve.
#' @param max_n Integer, the most columns the table may carry.
#' @return A numeric subset of `times`, always including the last element.
#' @noRd
.risk_table_break_times <- function(times, max_n = 8L) {
  n <- length(times)
  if (n <= max_n) {
    return(times)
  }
  stride <- ceiling((n - 1L) / (max_n - 1L))
  return(times[rev(seq(n, 1L, by = -stride))])
}

#' Resolve the two arm labels a risk-curve figure prints.
#'
#' The ONE place the package decides what an unnamed arm is called.
#' `$survival_curve()` and the export path both draw the same figure, so both
#' MUST reach the same two strings. Two copies of the fallback could print
#' `"Intervention"` on one route and a study label on the other.
#'
#' A label that is `NULL`, missing or empty takes the generic word.
#'
#' @param arm_labels A named character vector or list carrying `intervention`
#'   and `comparator`, as `.lookup_arm_labels()` returns it, or `NULL`.
#' @return A named character(2), `intervention` and `comparator`.
#' @noRd
.tte_arm_labels_resolved <- function(arm_labels) {
  one <- function(key, fallback) {
    v <- if (is.null(arm_labels)) NULL else arm_labels[[key]]
    if (is.null(v) || is.na(v) || !nzchar(as.character(v))) {
      return(fallback)
    } else {
      return(as.character(v))
    }
  }
  return(c(
    intervention = one("intervention", "Intervention"),
    comparator = one("comparator", "Comparator")
  ))
}

#' Whether a risk-curve figure draws the "Not estimable" band.
#'
#' The test of `.render_survival_curve()`. The band is drawn when both values
#' are single finite numbers and the horizon is below the follow-up.
#'
#' @param horizon_weeks Numeric(1) or `NULL`, the reportable horizon.
#' @param follow_up Numeric(1) or `NULL`, the follow-up of the ETT in weeks.
#' @return `TRUE` or `FALSE`, or the `NA` or the error that the `&&` chain
#'   gives.
#' @noRd
.survival_band_drawn <- function(horizon_weeks, follow_up) {
  return(
    length(horizon_weeks) == 1L &&
      length(follow_up) == 1L &&
      is.finite(horizon_weeks) &&
      is.finite(follow_up) &&
      horizon_weeks < follow_up
  )
}

#' Render one weighted discrete-time risk curve, with numbers at risk.
#'
#' Pure renderer: it takes the curve `$survival_curve()` already computed,
#' returns a `ggplot`, and writes nothing. Splitting it out of the R6 method
#' lets the two y scales share one code path, so the two figures cannot
#' drift apart.
#'
#' `surv` is 1 minus the risk of the outcome, with death as a competing event.
#' It counts people who died without the outcome, so it is not survival.
#' `scale = "cumulative_failure"` plots the risk, `1 - surv`.
#' `scale = "survival"` plots `surv`, and its y label reads "without the
#' outcome".
#'
#' A numbers-at-risk table is drawn beneath the curve panel. It is populated
#' from `n_persons_at_risk`, the count of DISTINCT PERSONS, and never from
#' `at_risk`, which is the weighted risk set `sum(w)` and is the hazard
#' denominator. The two differ on every real panel, because the weights are not
#' 1 and because one person holds several sequential trials. A risk table
#' reports people.
#'
#' Both panels are given the SAME x breaks and the SAME x limits. A risk table
#' whose columns do not sit under the curve's ticks is worse than no risk table
#' at all, so the shared scale is the point of the composition, not a detail of
#' it.
#'
#' @param curve A data.table carrying `time_var`, `surv`, `group` and
#'   `n_persons_at_risk` columns, as built by `$survival_curve()`.
#' @param time_var Character, name of the time column in `curve`.
#' @param scale `"survival"` (default, plots `surv`) or `"cumulative_failure"`
#'   (plots `1 - surv`, starting at 0).
#' @param title Character or NULL. Plot title, left-aligned to the whole plot.
#' @param subtitle Character or NULL. Plot subtitle under the title.
#' @param ylim Numeric length-2 or NULL, passed to `coord_cartesian()`.
#' @param int_lab Legend label for the intervention arm, listed first.
#' @param cmp_lab Legend label for the comparator arm.
#' @param arm_labels Labels of the plotted arms in legend order.
#' @param horizon_weeks Numeric(1) or `NULL`, the reportable horizon the
#'   minimum-events rule stored. When it is below `follow_up`, both curves stop
#'   at it. A grey band with the label "Not estimable" then covers
#'   `(horizon_weeks, follow_up]`. The x axis and the numbers-at-risk table
#'   still run to `follow_up`. A horizon of 0 makes the whole panel the band.
#'   `NULL` or `NA` draws no band.
#' @param follow_up Numeric(1) or `NULL`, the follow-up of the ETT in weeks.
#' @param every_stop Logical(1), whether `curve` holds every stop time of the
#'   analysis. If not, a tick without a row in `curve` has no number at risk.
#' @return A `patchwork` object: the curve panel over the numbers-at-risk
#'   table. It also inherits `ggplot`, and the curve is the composition's own
#'   plot, so `ggplot2::layer_data()` and `ggplot2::get_labs()` applied to the
#'   returned object describe the CURVE.
#' @noRd
.render_survival_curve <- function(
  curve,
  time_var,
  scale = c("survival", "cumulative_failure"),
  title = NULL,
  subtitle = NULL,
  ylim = NULL,
  int_lab = "Intervention",
  cmp_lab = "Comparator",
  horizon_weeks = NULL,
  follow_up = NULL,
  arm_labels = c(int_lab, cmp_lab),
  every_stop = TRUE
) {
  stop_time <- group <- plot_y <- arm_row <- n_at_risk <- tt <- NULL # nolint

  scale <- match.arg(scale)
  cumulative <- identical(scale, "cumulative_failure")

  if (!"n_persons_at_risk" %in% names(curve)) {
    stop(
      "curve must carry 'n_persons_at_risk' to draw the numbers-at-risk table",
      call. = FALSE
    )
  }

  # An explicit baseline observation already supplies its own origin.
  times <- curve[[time_var]]
  origin_groups <- setdiff(unique(curve$group), curve$group[times == 0])
  values <- if (cumulative) {
    curve[["risk"]] %||% (1 - curve$surv)
  } else {
    curve$surv
  }
  pd <- data.table::data.table(
    stop_time = c(rep(0L, length(origin_groups)), times),
    plot_y = c(rep(if (cumulative) 0 else 1, length(origin_groups)), values),
    group = c(origin_groups, curve$group)
  )

  # The minimum-events rule withheld the estimates beyond `horizon_weeks`. The
  # curves stop there, and a band marks the rest of the follow-up.
  band <- .survival_band_drawn(horizon_weeks, follow_up)
  if (band) {
    .tte_rows <- which(pd$stop_time <= horizon_weeks)
    pd <- pd[.tte_rows]
    # The label sits in the middle of the visible y range. A horizon of 0
    # leaves only the origin, so the panel then shows the whole scale.
    # An arm can end before the band, and its later risks are missing.
    y_rng <- range(pd$plot_y, na.rm = TRUE)
    if (diff(y_rng) == 0) {
      y_rng <- c(0, 1)
    }
    y_mid <- if (is.null(ylim)) mean(y_rng) else mean(ylim)
  }

  y_lab <- if (cumulative) {
    # More arms make the table below higher and this axis shorter.
    paste(
      "Weighted cumulative incidence",
      "of the outcome",
      sep = if (length(arm_labels) > 2L) "\n" else " "
    )
  } else {
    "Weighted share without the outcome (1 minus the risk)"
  }

  # One x scale, built once and given to BOTH panels. Sharing the object is
  # what makes the table's columns land under the curve's ticks; two
  # separately-specified scales drift the moment either side is edited.
  times <- sort(unique(curve[[time_var]]))
  x_limits <- range(c(0, times, if (band) follow_up))
  axis <- .time_axis(times, x_limits[2L])
  x_breaks <- axis$breaks
  x_scale <- function() {
    return(ggplot2::scale_x_continuous(
      breaks = x_breaks,
      labels = axis$labels,
      limits = x_limits,
      expand = ggplot2::expansion(mult = 0.05)
    ))
  }

  p_curve <- ggplot2::ggplot(
    pd,
    ggplot2::aes(x = stop_time, y = plot_y, color = group, linetype = group)
  )
  if (band) {
    p_curve <- p_curve +
      ggplot2::annotate(
        "rect",
        xmin = horizon_weeks,
        xmax = follow_up,
        ymin = -Inf,
        ymax = Inf,
        fill = "grey85"
      ) +
      ggplot2::annotate(
        "text",
        x = (horizon_weeks + follow_up) / 2,
        y = y_mid,
        label = "Not estimable",
        angle = 90,
        colour = "grey30"
      ) +
      ggplot2::expand_limits(y = y_rng)
  }
  p_curve <- p_curve +
    # A risk that is missing after a reportable week ends the line.
    ggplot2::geom_step(linewidth = 1, na.rm = TRUE) +
    ggplot2::scale_color_manual(
      values = .arm_values(.ARM_COLOURS, arm_labels),
      breaks = arm_labels
    ) +
    ggplot2::scale_linetype_manual(
      values = .arm_values(.ARM_LINES, arm_labels),
      breaks = arm_labels
    ) +
    ggplot2::scale_y_continuous(labels = scales::percent) +
    x_scale() +
    ggplot2::coord_cartesian(ylim = ylim) +
    ggplot2::labs(
      title = title,
      subtitle = subtitle,
      x = paste0("Time (", axis$unit, ")"),
      y = y_lab,
      color = NULL,
      linetype = NULL
    ) +
    ggplot2::theme_minimal() +
    # Left-align title/subtitle to the whole plot (incl. the y-axis label
    # region), not just the panel.
    ggplot2::theme(
      plot.title.position = "plot",
      plot.title = ggplot2::element_text(hjust = 0),
      plot.subtitle = ggplot2::element_text(hjust = 0),
      # The x axis is drawn once, under the risk table at the bottom of the
      # composition.
      axis.title.x = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_blank(),
      axis.ticks.x = ggplot2::element_blank()
    )

  # PERSONS, not the weighted risk set. `at_risk` is sum(w) and is the hazard
  # denominator; `n_persons_at_risk` is uniqueN(person_id). Populating the
  # table from `at_risk` is the plausible wrong turn and would print weights
  # where a reader expects a head count.
  arm_present <- unique(curve$group)
  arm_levels <- rev(intersect(arm_labels, arm_present))
  at_risk_tbl <- data.table::rbindlist(lapply(arm_present, function(arm) {
    at <- which(curve$group == arm)
    stops <- curve[[time_var]][at]
    # The stored count at a stop time holds for the whole interval that ends
    # there. In a curve with every stop time, nobody leaves in between, so a
    # tick inside an interval, and week 0, take the count of the next stop time.
    # Another curve has a count at its own times only.
    i <- vapply(
      x_breaks,
      function(t) {
        after <- which(stops >= t - 1e-6 & (every_stop | stops <= t + 1e-6))
        return(at[after[which.min(stops[after])][1L]])
      },
      1L
    )
    return(data.table::data.table(
      tt = x_breaks,
      arm_row = arm,
      n_at_risk = curve$n_persons_at_risk[i]
    ))
  }))
  at_risk_tbl <- at_risk_tbl[which(!is.na(at_risk_tbl$n_at_risk))]
  at_risk_tbl$arm_row <- factor(at_risk_tbl$arm_row, levels = arm_levels)
  at_risk_tbl$n_at_risk <- .doc_count(at_risk_tbl$n_at_risk)

  p_table <- ggplot2::ggplot(
    at_risk_tbl,
    ggplot2::aes(x = tt, y = arm_row, label = n_at_risk)
  ) +
    ggplot2::geom_text(size = 3.2, colour = "black") +
    x_scale() +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = 0.6)) +
    ggplot2::labs(
      title = "Numbers at risk (persons)",
      x = paste0("Time (", axis$unit, ")"),
      y = NULL
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title.position = "plot",
      plot.title = ggplot2::element_text(hjust = 0, size = ggplot2::rel(0.9)),
      panel.grid = ggplot2::element_blank(),
      axis.text = ggplot2::element_text(colour = "black"),
      axis.title.x = ggplot2::element_text(colour = "black"),
      axis.ticks.x = ggplot2::element_line(colour = "black", linewidth = 0.6),
      axis.ticks.length.x = ggplot2::unit(3.5, "pt")
    )

  # The table is passed FIRST and the design string puts the curve (B) in the
  # top row. patchwork makes the LAST plot the composition's own ggplot, and
  # the curve has to be it: every existing caller treats the return value as
  # the curve, so `layer_data()` and `get_labs()` on it must still describe the
  # curve and not the risk table.
  return(patchwork::wrap_plots(
    p_table,
    p_curve,
    design = "B\nA",
    heights = c(4, max(1, length(arm_levels) / 2)),
    guides = "collect"
  ))
}
