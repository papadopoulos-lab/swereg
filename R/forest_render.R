#' Draw the estimates and text from the same rows
#' @noRd
.render_combined_forest_plot <- function(
  df,
  arm_labels = NULL,
  title = NULL,
  label_format = NULL,
  desc_header = NULL,
  role_headers = NULL,
  rd_conf_level = 0.95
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
  df <- .forest_prepare(df)
  # The rows of an exhibit carry their own role headings.
  if (all(c("outcome_role", "role_heading") %in% names(df))) {
    role_headers <- role_headers %||% .forest_role_headings(df)
  }
  arms <- .forest_arms(df)
  if (!is.null(arm_labels)) {
    arms <- arm_labels
  }
  df <- .forest_text_cells(df, label_format)
  .forest_add_shown(df)
  lines <- .forest_layout_rows(df, role_headers)
  drawn <- .forest_draw(
    lines,
    arms,
    header = desc_header %||% "",
    horizon = .forest_horizon(df),
    level = level,
    title = title,
    counts = if (.exhibit_all_ccw(df)) "risk per 10,000" else "events",
    note = .exhibit_same_note(df)
  )
  return(c(drawn, list(text = lines)))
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


#' Use arm names as column headings, or name each pair beside the rows
#'
#' With several pairs, the headings are Intervention and Comparator, or the name
#' of an arm that all rows share. A group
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
  if (.exhibit_all_ccw(df) && length(unique(pairs$comparator)) > 1L) {
    # The label names the pair, so the columns follow its order.
    return(c(intervention = "First arm", comparator = "Second arm"))
  }
  # Contrasts that share one reference name it in the heading.
  one <- function(x, generic) {
    return(if (length(unique(x)) == 1L) x[1L] else generic)
  }
  return(c(
    intervention = one(df$intervention_name, "Intervention"),
    comparator = one(df$comparator_name, "Comparator")
  ))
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
      label <- paste0(label, .forest_ccw_suffix(df[.tte_i]))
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
  same <- startsWith(df$interval_status, "same strategy") %in% TRUE
  rd[same] <- sub("^same", "Same", df$interval_status[same])
  rr[same] <- "-"
  if (!is.null(df[["analysis"]])) {
    absent <- which(!is.na(df$analysis) & is.na(df$rd) & !withheld)
    rd[absent] <- "Not computed"
    rr[absent] <- "-"
  }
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
  # In inches.
  indent_sub <- if (use_roles) 0.1 else 0
  indent_data <- if (use_roles) 0.2 else 0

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
      indent = indent_data + 0.15 * !is.na(df$subgroup_level[i]),
      ett_id = df$ett_id[i],
      enrollment_id = df$enrollment_id[i],
      txt_desc = df$txt_desc[i],
      txt_int = df$txt_int[i],
      txt_cmp = df$txt_cmp[i],
      txt_rd = df$txt_rd[i],
      txt_nnt = df$txt_nnt[i],
      txt_rr = df$txt_rr[i],
      shown_int = df$shown_int[i],
      shown_cmp = df$shown_cmp[i],
      shown_rd = df$shown_rd[i],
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
      shown_int = "",
      shown_cmp = "",
      shown_rd = "",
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
      row$indent <- 0.15 * !is.na(df$subgroup_level[i])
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
