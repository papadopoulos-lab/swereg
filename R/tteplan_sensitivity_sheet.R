#' Events, person-years and rates by arm for one trial, estimand and weighting
#'
#' Reads `$get_estimates()`, never a result slot. Column names use generic
#' suffixes (`events_intervention`, `rate_cmp`, etc.) since the arm identities
#' are carried in the separate id columns of the sensitivity sheet.
#'
#' Returns `NULL` when the combination has no usable rates: it has no row of
#' `$get_estimates()`, or its `rates_stored` is `FALSE`. A stored rates table
#' with no arm column or with the wrong number of arm rows reads this way.
#'
#' @param est A `$get_estimates()` table.
#' @param ett_id Character(1).
#' @param slot Character(1), any slot name of the wanted combination.
#' @return A named list of measurements or `NULL`.
#' @noRd
.sensitivity_row_measurements <- function(est, ett_id, slot) {
  combo <- .tte_slot_combo(slot)
  hit <- which(
    est$ett_id == ett_id &
      est$estimand == combo[["estimand"]] &
      est$weights == combo[["weights"]]
  )
  if (length(hit) == 0L) {
    return(NULL)
  }
  row <- est[hit[1L]]
  # The stored SHAPE, not the stored values. A combination whose rates table
  # holds `NA` numbers still reports its identifiers, with blank rate cells. A
  # combination that has no usable rates table reports nothing.
  if (!isTRUE(row$rates_stored)) {
    return(NULL)
  }
  return(list(
    events_intervention = row$events_int,
    py_intervention = row$py_int,
    rate_intervention = row$rate_int,
    events_cmp = row$events_cmp,
    py_cmp = row$py_cmp,
    rate_cmp = row$rate_cmp
  ))
}


#' Excel number formats for the arm totals and rates
#' @noRd
.MEASUREMENT_NUMFMT <- c(
  "Events (int)" = "0.0",
  "PY (int)" = "#,##0",
  "Rate/100k (int)" = "0.0",
  "Events (cmp)" = "0.0",
  "PY (cmp)" = "#,##0",
  "Rate/100k (cmp)" = "0.0"
)

#' Apply the measurement-column number formats to one side-by-side block whose
#' first measurement column sits at `block_start`, over body rows `data_rows`.
#' Styles stack so that block shading survives.
#' @noRd
.apply_measurement_numfmt <- function(wb, sheet_name, block_start, data_rows) {
  if (length(data_rows) == 0L) {
    return(invisible(NULL))
  }
  fmts <- .MEASUREMENT_NUMFMT
  for (j in seq_along(fmts)) {
    f <- fmts[[j]]
    if (is.na(f)) {
      next
    }
    openxlsx::addStyle(
      wb,
      sheet_name,
      style = openxlsx::createStyle(numFmt = f),
      rows = data_rows,
      cols = block_start + j - 1L,
      gridExpand = TRUE,
      stack = TRUE
    )
  }
  return(invisible(NULL))
}


#' Name the measurement cells of one block with a prefix.
#' Display headers are written separately by the sheet writer, so the prefix
#' never appears in the worksheet.
#' @noRd
.sensitivity_row_fmt <- function(m, col_key_prefix) {
  counts <- if (is.null(m)) {
    rep(list(NA_real_), 6L)
  } else {
    list(
      as.numeric(m$events_intervention),
      as.numeric(m$py_intervention),
      as.numeric(m$rate_intervention),
      as.numeric(m$events_cmp),
      as.numeric(m$py_cmp),
      as.numeric(m$rate_cmp)
    )
  }
  return(setNames(
    counts,
    paste0(col_key_prefix, names(.MEASUREMENT_NUMFMT))
  ))
}


#' Write `NE` into the cells of a number column
#'
#' A withheld estimate has no number. The column keeps its number format for
#' the other rows, so the sheet writer writes the text cell by cell, after the
#' table.
#'
#' @param wb An openxlsx workbook.
#' @param sheet_name Character(1).
#' @param rows Integer vector, the sheet rows.
#' @param col Integer(1), the sheet column.
#' @return `invisible(NULL)`.
#' @noRd
.sheet_write_ne <- function(wb, sheet_name, rows, col, text = "NE") {
  for (r in rows) {
    openxlsx::writeData(wb, sheet_name, text, startCol = col, startRow = r)
  }
  return(invisible(NULL))
}


#' The cell text of a risk difference that s3 did not compute
#'
#' A result that swereg 27.3.9 saved holds no `rd_pp`, because s3 computed no
#' risk difference on the untruncated per-protocol weight. A risk-difference
#' worker that failed stores a skip envelope. In both cases `$get_estimates()`
#' reports `rd_stored = FALSE`, and the three risk-difference cells of the
#' sensitivity sheet read this text. An empty cell already means "no interval"
#' or "no number needed to treat", so a missing estimate reads differently. A
#' block whose combination has no `$get_estimates()` row reads this text in
#' every cell. The untruncated intention-to-treat block of a result saved by
#' swereg 27.3.15 or earlier is such a block.
#' @noRd
.SHEET_NOT_COMPUTED <- "not computed"


#' The three risk-difference cells of one block of the sensitivity sheet
#'
#' The risk difference and its interval are cells 3 and 4 of
#' `.rd_sheet_cells()`, the cells of the PP results sheet. The number needed
#' to treat reads `nnt`, `nnt_lo`, `nnt_hi` and `nnt_direction` of the same
#' `$get_estimates()` row through `.tte_nntb_cell()`, the cell builder of the
#' forest figure. No results sheet shows a number needed to treat. The cell
#' is empty where `.tte_nntb_cell()` renders an empty cell, as where the
#' interval of the risk difference does not strictly exclude zero.
#'
#' A risk difference that the minimum-events rule withheld reads `NE` in all
#' three cells. The decision is the per-protocol horizon record, which s3
#' computes on the truncated weight only. `.tte_horizon_withhold()` writes its
#' status into `interval_status` of both per-protocol risk differences, and
#' `.rd_sheet_cells()` reads that status.
#'
#' @param rd_row A one-row `$get_estimates()` table from `.results_rd_row()`,
#'   or `NULL` when the row holds no stored risk difference.
#' @return A list of three cells: the risk difference per 10,000 (numeric),
#'   its interval and the number needed to treat (both character). The list
#'   carries the attribute `marker`. It is `"NE"` for a withheld estimate and
#'   for a risk difference without an interval. It is `.SHEET_NOT_COMPUTED`
#'   for `rd_row = NULL`, and `NA` otherwise. The sheet writer puts the
#'   marker into the numeric cell after the table.
#' @noRd
.sensitivity_rd_cells <- function(rd_row) {
  if (is.null(rd_row)) {
    cells <- list(NA_real_, .SHEET_NOT_COMPUTED, .SHEET_NOT_COMPUTED)
    attr(cells, "marker") <- .SHEET_NOT_COMPUTED
    return(cells)
  }
  rd <- .rd_sheet_cells(rd_row)
  if (isTRUE(attr(rd, "withheld"))) {
    cells <- list(NA_real_, "NE", "NE")
    attr(cells, "marker") <- "NE"
    return(cells)
  }
  nnt <- .tte_nntb_cell(
    rd_row$nnt,
    rd_row$nnt_lo,
    rd_row$nnt_hi,
    nnt_direction = rd_row$nnt_direction
  )
  # A risk difference with a point and no interval, as where an arm has no
  # event, reads `NE` in its point and interval cells, as on the forest
  # figure. `.tte_nntb_cell()` already leaves the number needed to treat empty
  # when a bound is missing.
  if (is.finite(rd[[3]]) && is.na(rd[[4]])) {
    cells <- list(NA_real_, "NE", if (nzchar(nnt)) nnt else NA_character_)
    attr(cells, "marker") <- "NE"
    return(cells)
  }
  cells <- list(rd[[3]], rd[[4]], if (nzchar(nnt)) nnt else NA_character_)
  attr(cells, "marker") <- NA_character_
  return(cells)
}


#' Write one marker text per row into the cells of a number column
#'
#' @param wb An openxlsx workbook.
#' @param sheet_name Character(1).
#' @param rows Integer vector, the sheet rows.
#' @param col Integer(1), the sheet column.
#' @param markers Character vector as long as `rows`. `NA` writes nothing.
#' @return `invisible(NULL)`.
#' @noRd
.sheet_write_markers <- function(wb, sheet_name, rows, col, markers) {
  for (k in which(!is.na(markers))) {
    openxlsx::writeData(
      wb,
      sheet_name,
      markers[[k]],
      startCol = col,
      startRow = rows[[k]]
    )
  }
  return(invisible(NULL))
}


#' Write the weight truncation sheet
#'
#' The left block uses truncated weights and the right one untruncated weights.
#' Each block holds arm totals, rates, the risk difference with its interval and the number needed to treat.
#'
#' `trunc_rd_slot` and `untrunc_rd_slot` default to the risk-difference slot
#' of the rates slot of their side. So `"rates_pp"` gives `"rd_pp"`, and
#' `"rates_itt"` gives `"rd_itt"`. Each MUST name the estimand and weighting
#' combination of the rates slot of its side. A withheld estimate reads `NE`.
#' An absent combination reads `.SHEET_NOT_COMPUTED` throughout its block.
#'
#' @noRd
.write_combined_sensitivity <- function(
  wb,
  sheet_name,
  plan,
  trunc_rates_slot,
  untrunc_rates_slot,
  trunc_rd_slot = sub("^rates_", "rd_", trunc_rates_slot),
  untrunc_rd_slot = sub("^rates_", "rd_", untrunc_rates_slot),
  title = NULL,
  left_label = "Truncated weights",
  right_label = "Untruncated weights"
) {
  openxlsx::addWorksheet(wb, sheet_name)
  row_ptr <- .sensitivity_write_title(wb, sheet_name, title)

  .sensitivity_assert_one_combo(list(
    c(trunc_rd_slot, trunc_rates_slot),
    c(untrunc_rd_slot, untrunc_rates_slot)
  ))

  ett <- .plan_ett_reported(plan)
  if (is.null(ett) || nrow(ett) == 0L) {
    openxlsx::writeData(
      wb,
      sheet_name,
      "No ETTs to report.",
      startRow = row_ptr
    )
    return(invisible(NULL))
  }

  study_level <- .s3_conf_level(plan$spec)
  display_names <- names(.MEASUREMENT_NUMFMT)

  # Build one row per ETT. Truncated columns come first, then untruncated.
  est <- plan$get_estimates()
  built <- .sensitivity_build_rows(
    plan,
    ett,
    est,
    c(
      trunc_rates = trunc_rates_slot,
      untrunc_rates = untrunc_rates_slot,
      trunc_rd = trunc_rd_slot,
      untrunc_rd = untrunc_rd_slot
    )
  )

  if (length(built$rows) == 0L) {
    openxlsx::writeData(
      wb,
      sheet_name,
      "No valid sensitivity results.",
      startRow = row_ptr
    )
    return(invisible(NULL))
  }

  dt <- data.table::rbindlist(built$rows, use.names = TRUE, fill = TRUE)

  # The interval headers of the risk difference and of the number needed to
  # treat state the level stored on the rows. A sheet with no stored risk
  # difference states the study level.
  rd_pct <- .rd_sheet_conf_pct(
    if (length(built$rd_levels) > 0L) built$rd_levels else study_level
  )
  block_names <- c(
    display_names,
    names(.RD_SHEET_NUMFMT)[3L],
    paste0("Risk difference ", rd_pct, "% CI"),
    paste0("NNT (", rd_pct, "% CI)")
  )

  # Layout constants
  n_id <- 5L
  n_block <- length(block_names)
  lay <- list(
    n_id = n_id,
    n_meas = length(display_names),
    trunc_start = n_id + 1L,
    trunc_end = n_id + n_block,
    untrunc_start = n_id + n_block + 1L,
    untrunc_end = n_id + 2L * n_block,
    group_row = row_ptr,
    header_row = row_ptr + 1L,
    data_start = row_ptr + 2L
  )
  .sensitivity_write_header(
    wb,
    sheet_name,
    lay,
    block_names,
    c(left_label, right_label)
  )

  # --- Body: write the data without its own header row ---
  openxlsx::writeData(
    wb,
    sheet_name,
    dt,
    startRow = lay$data_start,
    colNames = FALSE
  )
  if (nrow(dt) > 0L) {
    .sensitivity_format_body(wb, sheet_name, lay, nrow(dt), built)
  }

  openxlsx::setColWidths(
    wb,
    sheet_name,
    cols = seq_len(lay$untrunc_end),
    widths = c(
      30,
      20,
      20,
      30,
      12,
      rep(c(rep(14, lay$n_meas), 14, 20, 24), 2L)
    )
  )
  return(openxlsx::freezePane(
    wb,
    sheet_name,
    firstActiveRow = lay$data_start,
    firstActiveCol = n_id + 1L
  ))
}


#' Write the title of the sensitivity sheet
#'
#' @param wb An openxlsx workbook.
#' @param sheet_name Character(1).
#' @param title Character(1) or `NULL`. `NULL` writes nothing.
#' @return Integer(1), the sheet row of the group header.
#' @noRd
.sensitivity_write_title <- function(wb, sheet_name, title) {
  row_ptr <- 1L
  if (!is.null(title)) {
    openxlsx::writeData(wb, sheet_name, title, startRow = row_ptr)
    openxlsx::addStyle(
      wb,
      sheet_name,
      style = openxlsx::createStyle(textDecoration = "bold", fontSize = 12),
      rows = row_ptr,
      cols = 1L
    )
    row_ptr <- row_ptr + 2L
  }
  return(row_ptr)
}


#' Stop when two slots of one side name different combinations
#'
#' @param pairs A list of character(2) vectors. Each holds a slot and the
#'   rates slot of the same side.
#' @return `invisible(NULL)`.
#' @noRd
.sensitivity_assert_one_combo <- function(pairs) {
  for (pair in pairs) {
    if (!identical(.tte_slot_combo(pair[1]), .tte_slot_combo(pair[2]))) {
      stop(
        "'",
        pair[1],
        "' and '",
        pair[2],
        "' name different estimand and weighting combinations",
        call. = FALSE
      )
    }
  }
  return(invisible(NULL))
}


#' The rows of `$get_estimates()` for one ETT and the combination of a slot
#'
#' @param est A `$get_estimates()` table.
#' @param eid Character(1), the ETT id.
#' @param slot Character(1), any slot name of the wanted combination.
#' @return A logical vector, one element per row of `est`.
#' @noRd
.sensitivity_combo_rows <- function(est, eid, slot) {
  combo <- .tte_slot_combo(slot)
  return(
    est$ett_id == eid &
      est$estimand == combo[["estimand"]] &
      est$weights == combo[["weights"]]
  )
}


#' The five identifier cells of one row of the sensitivity sheet
#'
#' @param plan A TTEPlan.
#' @param ett The reported rows of `plan$ett`.
#' @param i Integer(1), the row of `ett`.
#' @return A named list of five cells.
#' @noRd
.sensitivity_id_cols <- function(plan, ett, i) {
  enr_id <- ett$enrollment_id[i]
  enr_name <- .enrollment_label(plan, enr_id)
  arms <- .lookup_arm_labels(plan$spec, enr_id)
  intervention_name <- if (!is.null(arms)) {
    arms[["intervention"]]
  } else {
    "Intervention"
  }
  comparator_name <- if (!is.null(arms)) {
    arms[["comparator"]]
  } else {
    "Comparator"
  }
  return(list(
    Enrollment = enr_name,
    Intervention = intervention_name,
    Comparator = comparator_name,
    Outcome = ett$outcome_name[i],
    `Follow-up (weeks)` = as.integer(ett$follow_up[i])
  ))
}


#' Build the rows of the sensitivity sheet
#'
#' A side whose combination has no `$get_estimates()` row for an ETT is
#' absent. s3 then computed nothing for that side. A row that exists but holds
#' unusable rates keeps its blank cells.
#'
#' @param plan A TTEPlan.
#' @param ett The reported rows of `plan$ett`.
#' @param est The `$get_estimates()` table.
#' @param slots Named character vector: `trunc_rates`, `untrunc_rates`,
#'   `trunc_rd` and `untrunc_rd`.
#' @return A list. `rows` holds one named list of cells per sheet row.
#'   `marker_left` and `marker_right` hold the marker of the
#'   risk-difference cell of each side. `absent_left` and `absent_right` are
#'   `TRUE` where a side is absent. `rd_levels` holds the confidence level of
#'   each stored risk difference.
#' @noRd
.sensitivity_build_rows <- function(plan, ett, est, slots) {
  # The stored risk-difference row of one ETT and one combination, or NULL.
  rd_row_of <- function(eid, rd_slot) {
    hit <- which(.sensitivity_combo_rows(est, eid, rd_slot))
    return(.results_rd_row(est, hit, rd_slot))
  }
  rd_keys <- c("rd", "rd_ci", "nnt")
  out <- list(
    rows = list(),
    marker_left = character(0),
    marker_right = character(0),
    absent_left = logical(0),
    absent_right = logical(0),
    rd_levels = numeric(0)
  )
  for (i in seq_len(nrow(ett))) {
    eid <- ett$ett_id[i]
    untrunc_m <- .sensitivity_row_measurements(
      est,
      eid,
      slots[["untrunc_rates"]]
    )
    trunc_m <- .sensitivity_row_measurements(est, eid, slots[["trunc_rates"]])
    if (is.null(trunc_m) && is.null(untrunc_m)) {
      next
    }
    trunc_rd <- rd_row_of(eid, slots[["trunc_rd"]])
    untrunc_rd <- rd_row_of(eid, slots[["untrunc_rd"]])
    for (rd_row in list(trunc_rd, untrunc_rd)) {
      if (!is.null(rd_row)) {
        out$rd_levels <- c(
          out$rd_levels,
          as.numeric(rd_row[["conf_level"]])[1]
        )
      }
    }
    trunc_rd_cells <- .sensitivity_rd_cells(trunc_rd)
    untrunc_rd_cells <- .sensitivity_rd_cells(untrunc_rd)
    id_cols <- .sensitivity_id_cols(plan, ett, i)
    left_cols <- c(
      .sensitivity_row_fmt(trunc_m, "t_"),
      setNames(as.list(trunc_rd_cells), paste0("t_", rd_keys))
    )
    right_cols <- c(
      .sensitivity_row_fmt(untrunc_m, "u_"),
      setNames(as.list(untrunc_rd_cells), paste0("u_", rd_keys))
    )
    out$rows[[length(out$rows) + 1L]] <- c(id_cols, left_cols, right_cols)
    out$marker_left <- c(out$marker_left, attr(trunc_rd_cells, "marker"))
    out$marker_right <- c(out$marker_right, attr(untrunc_rd_cells, "marker"))
    out$absent_left <- c(
      out$absent_left,
      !any(.sensitivity_combo_rows(est, eid, slots[["trunc_rates"]]))
    )
    out$absent_right <- c(
      out$absent_right,
      !any(.sensitivity_combo_rows(est, eid, slots[["untrunc_rates"]]))
    )
  }
  return(out)
}


#' Write the group header row and the column header row of the sensitivity
#' sheet
#'
#' @param wb An openxlsx workbook.
#' @param sheet_name Character(1).
#' @param lay The layout list of `.write_combined_sensitivity()`.
#' @param block_names Character vector, the column headers of one block.
#' @param labels Character(2), the group headers of the left and the right
#'   block.
#' @return `invisible(NULL)`.
#' @noRd
.sensitivity_write_header <- function(
  wb,
  sheet_name,
  lay,
  block_names,
  labels
) {
  # --- Styles ---
  group_header_style <- openxlsx::createStyle(
    textDecoration = "bold",
    halign = "center",
    fontSize = 12,
    fgFill = "#D9D9D9",
    border = "TopBottom"
  )
  group_header_untrunc_style <- openxlsx::createStyle(
    textDecoration = "bold",
    halign = "center",
    fontSize = 12,
    fgFill = "#BFBFBF",
    border = "TopBottom"
  )
  id_header_style <- openxlsx::createStyle(
    textDecoration = "bold",
    fgFill = "#EFEFEF",
    border = "bottom"
  )
  col_header_style <- openxlsx::createStyle(
    textDecoration = "bold",
    fgFill = "#EFEFEF",
    border = "bottom"
  )
  col_header_untrunc_style <- openxlsx::createStyle(
    textDecoration = "bold",
    fgFill = "#DDDDDD",
    border = "bottom"
  )

  # --- Group header row ---
  # The right block first, then the left block.
  for (side in list(
    list(
      start = lay$untrunc_start,
      end = lay$untrunc_end,
      label = labels[[2L]],
      style = group_header_untrunc_style
    ),
    list(
      start = lay$trunc_start,
      end = lay$trunc_end,
      label = labels[[1L]],
      style = group_header_style
    )
  )) {
    openxlsx::mergeCells(
      wb,
      sheet_name,
      cols = side$start:side$end,
      rows = lay$group_row
    )
    openxlsx::writeData(
      wb,
      sheet_name,
      side$label,
      startCol = side$start,
      startRow = lay$group_row
    )
    openxlsx::addStyle(
      wb,
      sheet_name,
      style = side$style,
      rows = lay$group_row,
      cols = side$start
    )
  }

  # --- Column header row (id cols + display names for both blocks) ---
  id_names <- c(
    "Enrollment",
    "Intervention",
    "Comparator",
    "Outcome",
    "Follow-up (weeks)"
  )
  header_row <- c(id_names, block_names, block_names)
  for (k in seq_along(header_row)) {
    openxlsx::writeData(
      wb,
      sheet_name,
      header_row[k],
      startCol = k,
      startRow = lay$header_row
    )
  }
  openxlsx::addStyle(
    wb,
    sheet_name,
    style = id_header_style,
    rows = lay$header_row,
    cols = seq_len(lay$n_id),
    gridExpand = TRUE
  )
  openxlsx::addStyle(
    wb,
    sheet_name,
    style = col_header_untrunc_style,
    rows = lay$header_row,
    cols = lay$untrunc_start:lay$untrunc_end,
    gridExpand = TRUE
  )
  openxlsx::addStyle(
    wb,
    sheet_name,
    style = col_header_style,
    rows = lay$header_row,
    cols = lay$trunc_start:lay$trunc_end,
    gridExpand = TRUE
  )
  return(invisible(NULL))
}


#' Format the body rows of the sensitivity sheet and write their markers
#'
#' @param wb An openxlsx workbook.
#' @param sheet_name Character(1).
#' @param lay The layout list of `.write_combined_sensitivity()`.
#' @param n_rows Integer(1), the number of body rows.
#' @param built The list of `.sensitivity_build_rows()`.
#' @return `invisible(NULL)`.
#' @noRd
.sensitivity_format_body <- function(wb, sheet_name, lay, n_rows, built) {
  body_rows <- lay$data_start:(lay$data_start + n_rows - 1L)
  openxlsx::addStyle(
    wb,
    sheet_name,
    style = openxlsx::createStyle(fgFill = "#F2F2F2"),
    rows = body_rows,
    cols = lay$untrunc_start:lay$untrunc_end,
    gridExpand = TRUE,
    stack = TRUE
  )
  .apply_measurement_numfmt(wb, sheet_name, lay$trunc_start, body_rows)
  .apply_measurement_numfmt(wb, sheet_name, lay$untrunc_start, body_rows)
  # The risk difference per 10,000 is a number column. A withheld or
  # missing risk difference gets its marker after the write.
  rd_fmt <- openxlsx::createStyle(numFmt = .RD_SHEET_NUMFMT[[3L]])
  for (side in list(
    list(col = lay$trunc_start + lay$n_meas, markers = built$marker_left),
    list(col = lay$untrunc_start + lay$n_meas, markers = built$marker_right)
  )) {
    openxlsx::addStyle(
      wb,
      sheet_name,
      style = rd_fmt,
      rows = body_rows,
      cols = side$col,
      gridExpand = TRUE,
      stack = TRUE
    )
    .sheet_write_markers(wb, sheet_name, body_rows, side$col, side$markers)
  }
  # A side with no row of its combination: its measurement cells read
  # `.SHEET_NOT_COMPUTED`, as its three risk-difference cells already do.
  for (side in list(
    list(start = lay$trunc_start, absent = built$absent_left),
    list(start = lay$untrunc_start, absent = built$absent_right)
  )) {
    markers <- ifelse(side$absent, .SHEET_NOT_COMPUTED, NA_character_)
    for (j in seq_len(lay$n_meas)) {
      .sheet_write_markers(
        wb,
        sheet_name,
        body_rows,
        side$start + j - 1L,
        markers
      )
    }
  }
  return(invisible(NULL))
}
