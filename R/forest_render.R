#' Draw the estimates and text from the same rows
#' @noRd
.render_combined_forest_plot <- function(
  df,
  arm_labels = NULL,
  title = NULL,
  label_format = NULL,
  desc_header = NULL,
  role_headers = NULL,
  rd_conf_level = 0.95,
  rate_per = NULL,
  label_width = NULL
) {
  required <- c(
    "enrollment_name",
    "outcome_name",
    "follow_up",
    "intervention_name",
    "comparator_name",
    "events_unweighted_int",
    "rate_int",
    "py_int",
    "events_unweighted_cmp",
    "rate_cmp",
    "py_cmp",
    "rd",
    "rd_lo",
    "rd_hi",
    "rr",
    "rr_lo",
    "rr_hi",
    "interval_status",
    "rr_status",
    "horizon_status"
  )
  missing <- setdiff(required, names(df))
  if (length(missing)) {
    stop(
      "Missing forest columns: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  level <- .forest_rd_conf_level(df, rd_conf_level)
  df <- .forest_prepare(df, rate_per)
  # The rows of an exhibit carry their own label and role headings.
  own <- "label" %in% names(df)
  if (own) {
    label_width <- label_width %||% 60
    role_headers <- role_headers %||% .forest_role_headings(df)
  }
  per <- paste0(
    "\nObserved events / weighted PY /\nweighted rate per ",
    .doc_count(df$rate_per[1L]),
    " PY"
  )
  arms <- .forest_arms(df)
  if (!is.null(arm_labels)) {
    arms <- arm_labels
  }
  horizon <- .forest_horizon(df)
  at <- if (is.null(horizon)) "" else paste(" at", .ff_horizon(horizon), "wks")
  lines <- .forest_layout_rows(
    .forest_text_cells(df, label_format),
    role_headers
  )
  if (!is.null(label_width)) {
    lines <- .forest_wrap(lines, label_width)
  }
  n <- nrow(lines)
  texts <- .forest_text_frames(lines, n)
  cols <- list(
    .forest_text_col(
      texts,
      "txt_desc",
      desc_header %||% "",
      is_desc_column = TRUE
    ),
    .forest_text_col(
      texts,
      "txt_int",
      paste0(arms[["intervention"]], per)
    ),
    .forest_text_col(
      texts,
      "txt_cmp",
      paste0(arms[["comparator"]], per)
    )
  )
  if (own) {
    # The other columns are empty beside a heading, so it can run over them.
    cols[[1L]] <- cols[[1L]] + ggplot2::coord_cartesian(clip = "off")
  }
  rd <- .forest_rd_columns(texts, at, level)
  rr <- .forest_text_col(
    texts,
    "txt_rr",
    paste0("RR", at, "\n(", .ff_conf_pct(level), "% CI)")
  )
  combined <- .forest_compose(cols, rd, rr, .forest_right_panel(lines), title)
  return(list(
    plot = combined$plot,
    height = max(4, 0.32 * n + 2),
    width = combined$width,
    text = lines
  ))
}


#' Complete the rows of a forest plot and put the rates on their base
#'
#' @param df The rows. `rate_per` holds the person-years in the base of the
#'   rates, and rows without it have the base of s3, 100,000.
#' @param rate_per The base to show, or `NULL` for that of the rows.
#' @return A copy of `df` with every optional column.
#' @noRd
.forest_prepare <- function(df, rate_per = NULL) {
  df <- data.table::copy(df)
  optional <- c("group_label", "ett_id", "enrollment_id", "subgroup_level")
  for (nm in setdiff(optional, names(df))) {
    data.table::set(df, j = nm, value = NA_character_)
  }
  stored <- unique(df[["rate_per"]] %||% 1e5)
  if (length(stored) > 1L) {
    stop("The rates have several bases.", call. = FALSE)
  }
  shown <- as.numeric(rate_per %||% stored)
  for (nm in c("rate_int", "rate_cmp")) {
    data.table::set(df, j = nm, value = df[[nm]] * (shown / stored))
  }
  data.table::set(df, j = "rate_per", value = rep(shown, nrow(df)))
  return(df)
}


# The decimals of a rate: 1 per 100,000 and 2 per 10,000 are the same digits.
.forest_rate_digits <- function(rate_per) {
  return(max(1, 6 - round(log10(rate_per))))
}


.forest_role_headings <- function(df) {
  roles <- unique(df[
    which(!is.na(df$role_heading)),
    c("outcome_role", "role_heading"),
    with = FALSE
  ])
  return(
    if (nrow(roles)) stats::setNames(roles$role_heading, roles$outcome_role)
  )
}


# A row has numbers beside its label, so a long label takes several lines.
.forest_wrap <- function(lines, width) {
  at <- which(lines$row_type == "data")
  data.table::set(
    lines,
    at,
    "txt_desc",
    vapply(
      strwrap(lines$txt_desc[at], width, simplify = FALSE),
      paste,
      "",
      collapse = "\n"
    )
  )
  return(lines)
}


#' Use arm names as column headings, or name each pair beside the rows
#'
#' With several pairs, the headings are Intervention and Comparator. A group
#' with one pair shows it in the group heading. If a group has more than one,
#' the column `arm_pair` holds the pair of each row for its label. The optional
#' column `names_arms` marks the rows whose texts name both arms already.
#' @noRd
.forest_arms <- function(df) {
  pairs <- data.frame(
    intervention = df$intervention_name,
    comparator = df$comparator_name
  )
  if (nrow(unique(pairs)) == 1L) {
    return(unlist(pairs[1L, ], use.names = TRUE))
  }
  labels <- paste(df$intervention_name, "vs", df$comparator_name)
  groups <- match(df$group_label, unique(df$group_label))
  if (anyDuplicated(unique(cbind(groups, pairs))$groups)) {
    data.table::set(df, j = "arm_pair", value = labels)
  } else {
    named <- which(
      !is.na(df$group_label) &
        nzchar(df$group_label) &
        !(df[["names_arms"]] %||% FALSE)
    )
    done <- which(df[["names_arms"]] %in% TRUE & !is.na(df$group_label))
    labels[named] <- paste0(df$group_label[named], " (", labels[named], ")")
    labels[done] <- df$group_label[done]
    data.table::set(df, j = "group_label", value = labels)
  }
  return(c(intervention = "Intervention", comparator = "Comparator"))
}


#' Show the stored quantities independently, including missing cells
#' @noRd
.forest_arm_cell <- function(e, p, rate, digits = 1) {
  cells <- c(.ff_num(e), .ff_num(p), .ff_num(rate, digits))
  cells[is.na(cells)] <- "-"
  return(paste(cells, collapse = " / "))
}


#' Use the stored decisions for both the labels and the plotted points
#' @noRd
.forest_text_cells <- function(df, label_format) {
  grouped <- any(!is.na(df$group_label) & nzchar(df$group_label))
  if (is.null(label_format) || !any(nzchar(label_format))) {
    label_format <- if (!is.null(df[["label"]])) {
      "{label}"
    } else if (grouped) {
      "{outcome_name} ({follow_up}w)"
    } else {
      "{enrollment_name} - {outcome_name} ({follow_up}w)"
    }
  }
  desc <- vapply(
    seq_len(nrow(df)),
    function(.tte_i) {
      label <- if (is.na(df$subgroup_level[.tte_i])) {
        .forest_format_label(label_format, df[.tte_i])
      } else {
        paste0(
          df$subgroup_name[.tte_i],
          ": ",
          .tte_level_text(df$subgroup_level[.tte_i])
        )
      }
      pair <- df$arm_pair[.tte_i]
      # A label that already names both arms does not repeat them.
      if (
        is.null(pair) ||
          isTRUE(df[["names_arms"]][.tte_i]) ||
          grepl(pair, label, fixed = TRUE)
      ) {
        return(label)
      }
      return(paste0(label, " (", pair, ")"))
    },
    character(1)
  )
  withheld <- .forest_withheld(df)
  rd <- mapply(.ff_rd_ci, df$rd, df$rd_lo, df$rd_hi)
  rr <- mapply(.ff_rr_ci, df$rr, df$rr_lo, df$rr_hi)
  nnt <- .forest_nnt(df)
  zero <- df$interval_status %in% "zero-event arm"
  rd[zero] <- "not estimable"
  nnt[zero] <- ""
  # The Results text prints the same words. A subgroup level has no NNT.
  spans <- df$interval_status %in% "spans null" & is.na(df$subgroup_level)
  nnt[spans] <- "not reported"
  rr[which(startsWith(df$rr_status, "no event in "))] <- "not estimable"
  few <- df$rr_status %in% "too few replicates with a ratio"
  rr[few] <- vapply(
    df$rr[few],
    .ff_rr_ci,
    character(1),
    lo = NA_real_,
    hi = NA_real_
  )
  rd[withheld] <- "Withheld (minimum-events rule)"
  rr[withheld | .tte_horizon_withheld(df$rr_status)] <- "NE"
  nnt[withheld] <- "NE"
  digits <- .forest_rate_digits(df$rate_per[1L] %||% 1e5)
  data.table::set(df, j = "txt_desc", value = desc)
  data.table::set(
    df,
    j = "txt_int",
    value = mapply(
      .forest_arm_cell,
      df$events_unweighted_int,
      df$py_int,
      df$rate_int,
      digits
    )
  )
  data.table::set(
    df,
    j = "txt_cmp",
    value = mapply(
      .forest_arm_cell,
      df$events_unweighted_cmp,
      df$py_cmp,
      df$rate_cmp,
      digits
    )
  )
  data.table::set(df, j = "txt_rd", value = rd)
  data.table::set(df, j = "txt_rr", value = rr)
  data.table::set(df, j = "txt_nnt", value = nnt)
  draw <- !withheld &
    !zero &
    is.finite(df$rd) &
    is.finite(df$rd_lo) &
    is.finite(df$rd_hi)
  data.table::set(df, j = "plottable", value = draw)
  return(df)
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
      indent = indent_data + 0.05 * !is.na(df$subgroup_level[i]),
      ett_id = df$ett_id[i],
      enrollment_id = df$enrollment_id[i],
      txt_desc = df$txt_desc[i],
      txt_int = df$txt_int[i],
      txt_cmp = df$txt_cmp[i],
      txt_rd = df$txt_rd[i],
      txt_nnt = df$txt_nnt[i],
      txt_rr = df$txt_rr[i],
      rd = df$rd[i],
      rd_lo = df$rd_lo[i],
      rd_hi = df$rd_hi[i],
      plottable = df$plottable[i]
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
      txt_rr = "",
      rd = NA_real_,
      rd_lo = NA_real_,
      rd_hi = NA_real_,
      plottable = FALSE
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
      row$indent <- 0.05 * !is.na(df$subgroup_level[i])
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
  if (!is.na(role_i) && nzchar(role_i) && !identical(role_i, current_role)) {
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

#' Show risk differences on a linear scale with a reference line at zero
#' @noRd
.forest_right_panel <- function(lines) {
  rd <- rd_lo <- rd_hi <- y_num <- NULL # nolint
  .tte_draw <- which(lines$plottable)
  return(
    ggplot2::ggplot(lines[.tte_draw], ggplot2::aes(y = y_num)) +
      ggplot2::geom_vline(xintercept = 0, colour = "grey55", linetype = 2) +
      ggplot2::geom_linerange(ggplot2::aes(
        xmin = 10000 * rd_lo,
        xmax = 10000 * rd_hi
      )) +
      ggplot2::geom_point(ggplot2::aes(x = 10000 * rd), shape = 15, size = 2) +
      ggplot2::scale_y_reverse(
        limits = c(nrow(lines) + 1, -2.1),
        breaks = NULL
      ) +
      ggplot2::labs(x = "Risk difference per 10,000", y = NULL) +
      ggplot2::theme_classic(base_size = 10) +
      ggplot2::theme(axis.line.y = ggplot2::element_blank())
  )
}


#' Keep the same vertical positions in every column
#' @noRd
.forest_text_frames <- function(layout_df, n_rows) {
  .tte_data <- which(layout_df$row_type == "data")
  .tte_group <- which(layout_df$row_type == "header")
  .tte_sub <- which(layout_df$row_type == "subheader")
  return(list(
    data = layout_df[.tte_data],
    group = layout_df[.tte_group],
    sub = layout_df[.tte_sub],
    header_y = 0,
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
    # Anchor the multiline heading above the first estimate on a reversed axis.
    ggplot2::geom_text(
      data = data.table::data.table(y_num = header_y, h = header_label),
      ggplot2::aes(x = 0, y = y_num, label = h),
      hjust = hjust_val,
      vjust = 0,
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
  return(
    p +
      ggplot2::scale_x_continuous(
        limits = if (hjust_val == 0) c(-0.02, 1.05) else c(-1.05, 0.02),
        expand = ggplot2::expansion(mult = 0)
      ) +
      ggplot2::scale_y_reverse(
        limits = c(n_rows + 1, -2.1),
        breaks = NULL
      ) +
      ggplot2::labs(x = NULL, y = NULL) +
      ggplot2::theme_void(base_size = 11) +
      ggplot2::theme(plot.margin = ggplot2::margin(5, 4, 5, 4))
  )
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

#' Allocate space for the text columns beside the risk differences
#' @noRd
.forest_compose <- function(text_cols, rd_cols, p_rr, p_right, title) {
  has_rd <- !is.null(rd_cols)
  cols <- text_cols
  col_widths <- c(4, 2.8, 2.8)
  if (has_rd) {
    cols <- c(cols, rd_cols)
    col_widths <- c(col_widths, 2.9, 2.4)
  }
  cols <- c(cols, list(p_rr, p_right))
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
  return(list(plot = combined, width = if (has_rd) 23 else 18.5))
}
