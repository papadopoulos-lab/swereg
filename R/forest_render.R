# =============================================================================
# Forest plot: the renderers
# =============================================================================
# Both renderers compose a left text panel and a right visualisation into one
# ggplot. The design note sits at the top of `R/forest_plot.R`.
# =============================================================================

#' Render the combined forest plot: left text panel + right visualisation.
#'
#' Uses `patchwork` to compose two ggplots side by side. The left panel is a
#' text-only ggplot with `theme_void()`, each column at a fixed x position.
#' The right panel is a point + CI plot on a log10 x-axis.
#'
#' @param df data.table from `.build_forest_df()`.
#' @param arm_labels optional named character vector
#'   `c(comparator = "...", intervention = "...")`. When NULL, falls back to
#'   generic "Intervention" / "Comparator".
#' @param title optional figure title (shown above the text panel).
#' @param label_format optional character(1) format string used to build
#'   the row description in the left text panel. Supports `{placeholder}`
#'   tokens: `{outcome_name}`, `{outcome_description}`, `{enrollment_name}`,
#'   `{enrollment_id}`, `{intervention_name}`, `{comparator_name}`,
#'   `{follow_up}`, `{ett_id}`. Defaults: when grouped,
#'   `"{outcome_name} ({follow_up}w)"`; when ungrouped,
#'   `"{enrollment_name} - {outcome_name} ({follow_up}w)"`.
#' @param desc_header optional character(1) header label for the
#'   description column in the left text panel. Defaults to a blank header.
#' @param role_headers optional named character vector mapping an
#'   `outcome_role` value to a sub-header label (e.g.
#'   `c(primary = "Primary outcome", secondary = "Secondary outcomes")`).
#'   When supplied and the rows are grouped (outcomes as rows), a bold-italic
#'   sub-header is inserted within each exposure group whenever the role
#'   changes, and the outcome rows are indented beneath it. NULL (default)
#'   leaves the two-tier exposure/outcome layout untouched.
#' @param rd_lookup optional data.table keyed by `ett_id` and carrying `rd`,
#'   `rd_lo`, `rd_hi`, `n_persons_with_event_intervention` and
#'   `n_persons_with_event_comparator`, one row per ETT that has a risk
#'   difference. When supplied, two extra text columns are composed: the SIGNED
#'   cause-specific risk difference per 10,000 people with its interval, and
#'   the number needed to treat it inverts to. A row whose `ett_id` the lookup
#'   does not carry renders both cells EMPTY. NULL (default) leaves every cell
#'   empty, and the two columns are then left out of the layout entirely rather
#'   than reserving width for a quantity nobody computed. The per-arm
#'   distinct-person event counts are NOT drawn: they are reported on the
#'   `PP results` and `ITT results` workbook sheets instead.
#' @param rd_conf_level numeric(1) strictly between 0 and 1, the confidence
#'   level the risk-difference intervals were computed at. s3 computes the IRR
#'   intervals at the same study level. The IRR header and the risk-difference
#'   header state this level, so `0.9` prints `90\% CI`.
#'   Defaults to 0.95, which is what `$risk_difference()` defaults to, so a
#'   caller that does not set it is unaffected. When `rd_lookup` carries its
#'   own `conf_level` (every lookup the export path builds does), the two must
#'   agree or this errors: the printed label and the computed interval cannot
#'   be allowed to disagree.
#' @return list(plot, width, height, text) for `ggsave()`. `text` is the
#'   layout table the text panels were built from, one row per rendered line.
#' @noRd
.render_combined_forest_plot <- function(
  df,
  arm_labels = NULL,
  title = NULL,
  label_format = NULL,
  desc_header = NULL,
  role_headers = NULL,
  rd_lookup = NULL,
  rd_conf_level = 0.95
) {
  # Local bindings (avoid R CMD check NSE notes)
  irr <- txt_rd <- txt_nnt <- NULL # nolint
  estimable <- irr_estimable <- group_label <- NULL # nolint

  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop(
      "Package 'ggplot2' is required for forest plots. ",
      "Install with: install.packages('ggplot2')",
      call. = FALSE
    )
  }

  df <- data.table::copy(df)
  if (!"group_label" %in% names(df)) {
    df[, group_label := NA_character_]
  }
  # A hand-built panel MAY omit the stored decision. Resolve it once, here, so
  # every reader below reads one column.
  if (!"irr_estimable" %in% names(df)) {
    df[, irr_estimable := NA]
  }
  df[,
    estimable := mapply(.tte_irr_estimable_stored, irr, irr_estimable)
  ]

  # Arm column headers
  intervention_hdr <- .forest_arm_header(
    arm_labels,
    "intervention",
    "Intervention"
  )
  comparator_hdr <- .forest_arm_header(arm_labels, "comparator", "Comparator")

  df <- .forest_text_cells(df, label_format)

  # Signed cause-specific risk difference per 10,000 people, with its interval,
  # and the number needed to treat it inverts to. Both cells are empty on a row
  # the lookup does not carry, and on every row when no lookup was supplied.
  # Resolved BEFORE anything is drawn, so a header that would contradict the
  # numbers stops the render instead of shipping.
  rd_level <- .forest_rd_conf_level(rd_lookup, rd_conf_level)
  rd_cells <- .forest_rd_map(df$ett_id, rd_lookup)
  df[, txt_rd := rd_cells$txt_rd]
  df[, txt_nnt := rd_cells$txt_nnt]

  # The horizon the three time-referenced headers state. Derived here, before
  # anything is drawn, and from the rows themselves: a literal would keep
  # printing 156 weeks on a 52-week figure.
  horizon_lbl <- .forest_horizon_labels(.forest_horizon(df))

  layout_df <- .forest_layout_rows(df, role_headers)
  n_rows <- nrow(layout_df)
  plot_df <- .forest_plottable(layout_df)

  p_right <- .forest_right_panel(layout_df, plot_df, n_rows)

  # --- left panel: one stacked column ggplot per text column ---
  # Using separate ggplots per column (rather than fixed x positions on one
  # plot) lets patchwork allocate relative widths and prevents long
  # descriptions from overlapping the numeric columns.
  texts <- .forest_text_frames(layout_df, n_rows)

  p_desc <- .forest_text_col(
    texts,
    "txt_desc",
    if (is.null(desc_header) || !nzchar(desc_header)) "" else desc_header,
    hjust_val = 0,
    is_desc_column = TRUE
  )
  # "weighted events" is not decoration. This column is
  # `sum(event * weight)` over event ROWS, so one woman who carries the outcome
  # in two of her sequential trials is counted twice and each time by her
  # weight. `PY` already names the exposure measure, so these two headers take
  # no time reference: five repetitions of the horizon would be noise.
  p_int <- .forest_text_col(
    texts,
    "txt_int",
    paste0(intervention_hdr, "\nweighted events / PY"),
    hjust_val = 0
  )
  p_cmp <- .forest_text_col(
    texts,
    "txt_cmp",
    paste0(comparator_hdr, "\nweighted events / PY"),
    hjust_val = 0
  )
  # `over` marks a PERIOD measure. The incidence rate ratio covers the whole
  # follow-up, where the two columns to its left are read AT one instant.
  # s3 computes the IRR interval at the study level `.s3_conf_level()`, the
  # same level as the risk-difference interval. The export passes that level
  # as `rd_conf_level`, so `rd_level` states it for both headers.
  p_irr <- .forest_text_col(
    texts,
    "txt_irr",
    paste0("IRR", horizon_lbl$over, "\n(", .ff_conf_pct(rd_level), "% CI)"),
    hjust_val = 0
  )

  # The risk-difference pair is composed only when something populated it.
  # A header over a column of empty cells claims a quantity that was never
  # computed.
  rd_cols <- .forest_rd_columns(texts, horizon_lbl$at, rd_level)

  combined <- .forest_compose(
    list(p_desc, p_int, p_cmp),
    rd_cols,
    p_irr,
    p_right,
    layout_df,
    n_rows,
    title
  )

  h_in <- min(40, max(4, 0.4 * n_rows + 2))
  return(list(
    plot = combined$plot,
    height = h_in,
    width = combined$width,
    text = layout_df
  ))
}

#' The header of one arm column of the combined forest plot
#'
#' @param arm_labels Optional named character vector, as in
#'   `.render_combined_forest_plot()`.
#' @param arm Character(1), `"intervention"` or `"comparator"`.
#' @param fallback Character(1), the header when `arm_labels` gives none.
#' @return Character(1).
#' @noRd
.forest_arm_header <- function(arm_labels, arm, fallback) {
  if (!is.null(arm_labels) && !is.na(arm_labels[[arm]])) {
    return(arm_labels[[arm]])
  }
  return(fallback)
}

#' Add the description, arm and IRR text cells to the forest rows
#'
#' @param df The forest rows, a data.table that the caller owns.
#' @param label_format Optional format string, as in
#'   `.render_combined_forest_plot()`.
#' @return `df`, with `txt_desc`, `txt_int`, `txt_cmp` and `txt_irr` added.
#' @noRd
.forest_text_cells <- function(df, label_format) {
  events_intervention <- py_intervention <- NULL # nolint
  events_comparator <- py_comparator <- NULL # nolint
  irr <- lo <- hi <- estimable <- NULL # nolint
  txt_desc <- txt_int <- txt_cmp <- txt_irr <- NULL # nolint

  # Choose the format: explicit user format, or a sensible default based
  # on whether the rows are grouped.
  has_groups_top <- any(!is.na(df$group_label) & nzchar(df$group_label))
  # `label_format` MAY be a vector named by ETT id, one format per row.
  if (is.null(label_format) || !any(nzchar(label_format))) {
    label_format <- if (has_groups_top) {
      "{outcome_name} ({follow_up}w)"
    } else {
      "{enrollment_name} - {outcome_name} ({follow_up}w)"
    }
  }

  # Row-level text cells
  df[,
    txt_desc := vapply(
      seq_len(.N),
      function(i) .forest_format_label(label_format, df[i]),
      character(1)
    )
  ]
  df[,
    txt_int := mapply(
      function(e, p) {
        if (!is.finite(e) && !is.finite(p)) {
          return("-")
        }
        return(paste0(.ff_num(e, 1), " / ", .ff_num(p, 0)))
      },
      events_intervention,
      py_intervention
    )
  ]
  df[,
    txt_cmp := mapply(
      function(e, p) {
        if (!is.finite(e) && !is.finite(p)) {
          return("-")
        }
        return(paste0(.ff_num(e, 1), " / ", .ff_num(p, 0)))
      },
      events_comparator,
      py_comparator
    )
  ]
  df[, txt_irr := mapply(.ff_irr_ci, irr, lo, hi, estimable)]
  df[, txt_irr := .ff_irr_withheld(txt_irr, df[["horizon_status"]])]
  return(df)
}

#' The horizon fragments of the time-referenced forest headers
#'
#' @param horizon The value of `.forest_horizon()`.
#' @return A list with `over` and `at`. Both are `""` when `horizon` is NULL:
#'   the rows then mix horizons or carry none, and the three time-referenced
#'   headers drop their time reference.
#' @noRd
.forest_horizon_labels <- function(horizon) {
  # NULL when the rows mix horizons, or carry none. The three time-referenced
  # headers then drop their time reference rather than state one that is true of
  # only some rows. `over_lbl` and `at_lbl` are the fragments they splice in.
  over_lbl <- if (is.null(horizon)) {
    ""
  } else {
    paste0(" over ", .ff_horizon(horizon), " wks")
  }
  at_lbl <- if (is.null(horizon)) {
    ""
  } else {
    paste0(" at ", .ff_horizon(horizon), " wks")
  }
  return(list(over = over_lbl, at = at_lbl))
}

#' The rendered lines of the combined forest plot, in reading order
#'
#' @param df The forest rows, with the text cells added.
#' @param role_headers Optional named character vector, as in
#'   `.render_combined_forest_plot()`.
#' @return A data.table, one row per rendered line, with its `y_num`.
#' @noRd
.forest_layout_rows <- function(df, role_headers) {
  # Interleave group header rows with data rows. Each header occupies its
  # own y-coordinate so the text panel can render a bold label and the
  # forest panel leaves that slot empty. When `role_headers` is supplied, an
  # extra bold-italic sub-header tier is threaded in whenever the outcome role
  # changes within a group, and data rows indent beneath it (indent = 0
  # everywhere when roles are off, so the untiered layout is unchanged).
  has_groups <- any(!is.na(df$group_label) & nzchar(df$group_label))
  use_roles <- !is.null(role_headers) &&
    length(role_headers) > 0L &&
    "outcome_role" %in% names(df)
  indent_sub <- if (use_roles) 0.03 else 0
  indent_data <- if (use_roles) 0.06 else 0

  layout_rows <- list()
  layout_y <- 0
  push_row <- function(row) {
    layout_y <<- layout_y + 1
    row$y_num <- layout_y
    return(layout_rows[[length(layout_rows) + 1L]] <<- row)
  }
  data_row <- function(i, grp) {
    return(list(
      row_type = "data",
      group_label = grp,
      indent = indent_data,
      ett_id = df$ett_id[i],
      enrollment_id = df$enrollment_id[i],
      txt_desc = df$txt_desc[i],
      txt_int = df$txt_int[i],
      txt_cmp = df$txt_cmp[i],
      txt_rd = df$txt_rd[i],
      txt_nnt = df$txt_nnt[i],
      txt_irr = df$txt_irr[i],
      irr = df$irr[i],
      lo = df$lo[i],
      hi = df$hi[i],
      estimable = df$estimable[i]
    ))
  }
  blank_row <- function(type, grp, ind, desc) {
    return(list(
      row_type = type,
      group_label = grp,
      indent = ind,
      ett_id = NA_character_,
      enrollment_id = NA_character_,
      txt_desc = desc,
      txt_int = "",
      txt_cmp = "",
      txt_rd = "",
      txt_nnt = "",
      txt_irr = "",
      irr = NA_real_,
      lo = NA_real_,
      hi = NA_real_,
      estimable = FALSE
    ))
  }

  if (has_groups) {
    current_group <- NA_character_
    current_role <- NA_character_
    for (i in seq_len(nrow(df))) {
      grp <- df$group_label[i]
      if (!is.na(grp) && !identical(grp, current_group)) {
        push_row(blank_row("header", grp, 0, grp))
        current_group <- grp
        current_role <- NA_character_
      }
      if (use_roles) {
        current_role <- .forest_push_role_header(
          df$outcome_role[i],
          current_role,
          role_headers,
          function(lbl) push_row(blank_row("subheader", grp, indent_sub, lbl))
        )
      }
      push_row(data_row(i, grp))
    }
  } else {
    for (i in seq_len(nrow(df))) {
      row <- data_row(i, NA_character_)
      row$indent <- 0
      push_row(row)
    }
  }

  return(data.table::rbindlist(layout_rows))
}

#' Push a role sub-header when the outcome role changes
#'
#' @param role_i Character(1), the outcome role of the current row.
#' @param current_role Character(1), the role of the rows above it.
#' @param role_headers Named character vector of sub-header labels.
#' @param push Function of one label. It adds the sub-header row.
#' @return Character(1), the role in force after this row.
#' @noRd
.forest_push_role_header <- function(role_i, current_role, role_headers, push) {
  if (
    !is.na(role_i) && nzchar(role_i) && !identical(role_i, current_role)
  ) {
    lbl <- if (role_i %in% names(role_headers)) {
      role_headers[[role_i]]
    } else {
      NA_character_
    }
    if (!is.na(lbl) && nzchar(lbl)) {
      push(lbl)
    }
    current_role <- role_i
  }
  return(current_role)
}

#' The rows the right-hand forest panel draws
#'
#' @param layout_df The table from `.forest_layout_rows()`. The function adds
#'   its `plottable` column by reference.
#' @return The plottable rows of `layout_df`.
#' @noRd
.forest_plottable <- function(layout_df) {
  plottable <- row_type <- estimable <- irr <- lo <- hi <- NULL # nolint
  # Plottability for the right-hand visual. A data row is drawn when the
  # producer called the ratio estimable, the ratio fits the panel window, and
  # both interval bounds are finite and positive. Estimability is READ from
  # `estimable`; the window is `.FOREST_IRR_PANEL_RANGE`.
  irr_hi_bound <- .FOREST_IRR_PANEL_RANGE[["hi"]]
  layout_df[,
    plottable := row_type == "data" &
      estimable &
      irr <= irr_hi_bound &
      is.finite(lo) &
      is.finite(hi) &
      lo > 0 &
      hi > 0
  ]
  return(layout_df[plottable == TRUE])
}

#' The x-axis breaks and limits of the right-hand forest panel
#'
#' @param plot_df The plottable rows.
#' @return A list with `x_breaks` and `x_limits`. `x_limits` is NULL, which
#'   keeps the data range of the scale, unless a bound is below 0.1.
#' @noRd
.forest_x_axis <- function(plot_df) {
  irr_lo_bound <- .FOREST_IRR_PANEL_RANGE[["lo"]]
  irr_hi_bound <- .FOREST_IRR_PANEL_RANGE[["hi"]]
  # NULL keeps the data range of the scale. A bound below 0.1 sets it below.
  x_limits <- NULL
  if (nrow(plot_df) == 0L) {
    x_breaks <- c(0.5, 1, 2)
    x_min <- 0.5
    x_max <- 2
  } else {
    bounds_lo <- min(plot_df$lo, plot_df$irr, na.rm = TRUE)
    bounds_hi <- max(plot_df$hi, plot_df$irr, na.rm = TRUE)
    x_min <- min(0.5, max(irr_lo_bound, bounds_lo * 0.85))
    x_max <- max(2.0, min(irr_hi_bound, bounds_hi * 1.15))
    candidate_breaks <- c(0.1, 0.25, 0.5, 1, 2, 4, 10)
    x_breaks <- candidate_breaks[
      candidate_breaks >= x_min & candidate_breaks <= x_max
    ]
    # A bound below the first candidate gets ticks at 1 and 3 times each power
    # of 10, down to the first tick at or below it. The scale starts at that
    # tick, so the data range does not clip it.
    if (bounds_lo < candidate_breaks[[1L]]) {
      low <- as.vector(outer(c(1, 3), 10^(floor(log10(bounds_lo)):-1)))
      floor_tick <- max(low[low <= bounds_lo])
      low <- low[low >= floor_tick & low < candidate_breaks[[1L]]]
      x_breaks <- c(low, x_breaks)
      x_limits <- c(floor_tick, NA)
    }
    if (length(x_breaks) == 0L) x_breaks <- 1
  }
  return(list(x_breaks = x_breaks, x_limits = x_limits))
}

#' The right-hand panel of the combined forest plot
#'
#' @param layout_df The table from `.forest_layout_rows()`.
#' @param plot_df The plottable rows.
#' @param n_rows Integer, the count of rendered lines.
#' @return A ggplot: the IRR points and intervals on a log10 x-axis.
#' @noRd
.forest_right_panel <- function(layout_df, plot_df, n_rows) {
  y_num <- lo <- hi <- irr <- NULL # nolint
  axis <- .forest_x_axis(plot_df)
  x_breaks <- axis$x_breaks
  x_limits <- axis$x_limits
  p_right <- ggplot2::ggplot(layout_df, ggplot2::aes(y = y_num)) +
    ggplot2::geom_vline(
      xintercept = 1,
      linetype = "dashed",
      colour = "grey50"
    ) +
    ggplot2::geom_linerange(
      data = plot_df,
      ggplot2::aes(xmin = lo, xmax = hi),
      linewidth = 0.5,
      na.rm = TRUE
    ) +
    ggplot2::geom_point(
      data = plot_df,
      ggplot2::aes(x = irr),
      size = 2.5,
      shape = 15,
      na.rm = TRUE
    ) +
    ggplot2::scale_x_log10(
      limits = x_limits,
      breaks = x_breaks,
      labels = format(x_breaks, drop0trailing = TRUE)
    ) +
    ggplot2::scale_y_reverse(
      limits = c(n_rows + 1, -0.6),
      breaks = NULL
    ) +
    ggplot2::labs(x = "IRR (log scale)", y = NULL) +
    ggplot2::theme_minimal(base_size = 11) +
    ggplot2::theme(
      panel.grid.major.y = ggplot2::element_blank(),
      panel.grid.minor.x = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(5, 5, 5, 5)
    )
  return(p_right)
}

#' The data frames the text columns of the combined forest plot draw
#'
#' @param layout_df The table from `.forest_layout_rows()`.
#' @param n_rows Integer, the count of rendered lines.
#' @return A list with `data`, `group` and `sub` (the data, header and
#'   sub-header lines), `header_y` and `n_rows`.
#' @noRd
.forest_text_frames <- function(layout_df, n_rows) {
  . <- y_num <- row_type <- indent <- txt_desc <- NULL # nolint
  txt_int <- txt_cmp <- txt_rd <- txt_nnt <- txt_irr <- NULL # nolint
  header_y <- 0
  text_plot_df <- layout_df[,
    .(
      y_num,
      row_type,
      indent,
      txt_desc,
      txt_int,
      txt_cmp,
      txt_rd,
      txt_nnt,
      txt_irr
    )
  ]
  return(list(
    data = text_plot_df[row_type == "data"],
    group = text_plot_df[row_type == "header"],
    sub = text_plot_df[row_type == "subheader"],
    header_y = header_y,
    n_rows = n_rows
  ))
}

#' One text column of the combined forest plot
#'
#' @param texts The list from `.forest_text_frames()`.
#' @param body_label Character(1), the text column the body rows draw.
#' @param header_label Character(1), the bold column header.
#' @param hjust_val Numeric(1), the horizontal justification.
#' @param is_desc_column Logical(1). Only the description column indents its
#'   body and draws the group and role header rows.
#' @return A ggplot.
#' @noRd
.forest_text_col <- function(
  texts,
  body_label,
  header_label,
  hjust_val = 0,
  is_desc_column = FALSE
) {
  .data <- h <- y_num <- indent <- txt_desc <- NULL # nolint
  data_text_df <- texts$data
  group_text_df <- texts$group
  sub_text_df <- texts$sub
  header_y <- texts$header_y
  n_rows <- texts$n_rows
  # Only the description column indents its body text (to reveal the
  # exposure -> role -> outcome hierarchy); numeric columns stay flush.
  body_geom <- if (is_desc_column) {
    ggplot2::geom_text(
      ggplot2::aes(x = indent, label = .data[[body_label]]),
      hjust = hjust_val,
      size = 3.2
    )
  } else {
    ggplot2::geom_text(
      ggplot2::aes(x = 0, label = .data[[body_label]]),
      hjust = hjust_val,
      size = 3.2
    )
  }
  p <- ggplot2::ggplot(data_text_df, ggplot2::aes(y = y_num)) +
    # Column header row (bold)
    ggplot2::geom_text(
      data = data.table::data.table(y_num = header_y, h = header_label),
      ggplot2::aes(x = 0, y = y_num, label = h),
      hjust = hjust_val,
      vjust = 1,
      size = 3.3,
      fontface = "bold"
    ) +
    # Data rows
    body_geom
  if (is_desc_column && nrow(group_text_df) > 0L) {
    # Group (exposure) header rows only appear in the description column
    p <- p +
      ggplot2::geom_text(
        data = group_text_df,
        ggplot2::aes(x = indent, y = y_num, label = txt_desc),
        hjust = hjust_val,
        size = 3.4,
        fontface = "bold"
      )
  }
  if (is_desc_column && nrow(sub_text_df) > 0L) {
    # Role sub-header rows (e.g. "Primary outcome") sit between the exposure
    # header and its outcome rows, indented and bold-italic.
    p <- p +
      ggplot2::geom_text(
        data = sub_text_df,
        ggplot2::aes(x = indent, y = y_num, label = txt_desc),
        hjust = hjust_val,
        size = 3.2,
        fontface = "bold.italic"
      )
  }
  return(p +
    ggplot2::scale_x_continuous(
      limits = if (hjust_val == 0) c(-0.02, 1.05) else c(-1.05, 0.02),
      expand = ggplot2::expansion(mult = 0)
    ) +
    ggplot2::scale_y_reverse(
      limits = c(n_rows + 1, -0.6),
      breaks = NULL
    ) +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::theme_void(base_size = 11) +
    ggplot2::theme(plot.margin = ggplot2::margin(5, 4, 5, 4)))
}

#' The risk-difference and number-needed-to-treat text columns
#'
#' @param texts The list from `.forest_text_frames()`.
#' @param at_lbl Character(1), the `at` horizon fragment.
#' @param rd_level Numeric(1), the confidence level of the intervals.
#' @return A list of the two ggplots, or NULL when no row carries a risk
#'   difference.
#' @noRd
.forest_rd_columns <- function(texts, at_lbl, rd_level) {
  has_rd <- any(nzchar(texts$data$txt_rd))
  if (!has_rd) {
    return(NULL)
  }
  # `at` marks a POINT measure. Both the confidence level and the horizon are
  # built from the rows the intervals were computed on, never from a literal.
  p_rd <- .forest_text_col(
    texts,
    "txt_rd",
    paste0(
      "Risk difference per 10,000\n",
      sub("^ ", "", at_lbl),
      if (nzchar(at_lbl)) " " else "",
      "(",
      .ff_conf_pct(rd_level),
      "% CI)"
    ),
    hjust_val = 0
  )
  p_nnt <- .forest_text_col(
    texts,
    "txt_nnt",
    paste0(
      "Number needed to treat",
      if (nzchar(at_lbl)) paste0("\n", sub("^ ", "", at_lbl)) else ""
    ),
    hjust_val = 0
  )
  return(list(p_rd, p_nnt))
}

#' Compose the columns of the combined forest plot
#'
#' @param text_cols List of the description and the two arm column ggplots.
#' @param rd_cols The list from `.forest_rd_columns()`, or NULL.
#' @param p_irr,p_right The IRR text column and the right-hand panel.
#' @param layout_df The table from `.forest_layout_rows()`.
#' @param n_rows Integer, the count of rendered lines.
#' @param title Optional figure title.
#' @return A list with `plot` and `width` in inches.
#' @noRd
.forest_compose <- function(
  text_cols,
  rd_cols,
  p_irr,
  p_right,
  layout_df,
  n_rows,
  title
) {
  has_rd <- !is.null(rd_cols)
  # --- compose with patchwork when available ---
  has_patchwork <- requireNamespace("patchwork", quietly = TRUE)
  if (!has_patchwork) {
    return(.forest_compose_fallback(p_right, layout_df, n_rows, title))
  }
  # The column ORDER is the reading order of the figure: what each arm
  # contributed, then the absolute difference between them, then how many
  # people that difference corresponds to, then the ratio, then the picture.
  # The two absolute measures sit together, and the IRR closes the text block
  # against the panel that draws it.
  #
  # Relative widths: description gets the most, then the forest panel, then
  # the numeric columns. Each width holds its own longest header line. The
  # IRR column is wider than it was because its header now names the horizon.
  cols <- text_cols
  col_widths <- c(4, 1.6, 1.6)
  if (has_rd) {
    cols <- c(cols, rd_cols)
    col_widths <- c(col_widths, 2.6, 2)
  }
  cols <- c(cols, list(p_irr, p_right))
  col_widths <- c(col_widths, 1.9, 3.5)
  combined <- patchwork::wrap_plots(
    cols,
    widths = col_widths,
    nrow = 1
  )
  if (!is.null(title)) {
    combined <- combined +
      patchwork::plot_annotation(
        title = title,
        theme = ggplot2::theme(
          plot.title = ggplot2::element_text(
            face = "bold",
            size = 12
          )
        )
      )
  }
  # Two more text columns need canvas, or they take it from the description
  # and the forest panel. Both figures are the total relative width times the
  # inches-per-unit the layout used before this column set changed, so no
  # column is narrower in inches than it was.
  w_in <- if (has_rd) 19.5 else 16.5
  return(list(plot = combined, width = w_in))
}

#' The combined forest plot without patchwork: the right panel only
#'
#' @inheritParams .forest_compose
#' @return A list with `plot` and `width` in inches.
#' @noRd
.forest_compose_fallback <- function(p_right, layout_df, n_rows, title) {
  # Fallback: right panel only. Add y-axis labels back so rows are
  # identifiable.
  combined <- p_right +
    ggplot2::scale_y_reverse(
      limits = c(n_rows + 1, 0),
      breaks = layout_df$y_num,
      labels = layout_df$txt_desc
    ) +
    ggplot2::theme(
      axis.text.y = ggplot2::element_text(size = 9),
      axis.ticks.y = ggplot2::element_line()
    ) +
    ggplot2::labs(title = title)
  return(list(plot = combined, width = 11))
}
