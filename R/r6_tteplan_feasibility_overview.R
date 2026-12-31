# The overview sheets of feasibility.xlsx and tables.xlsx.
# `.write_feasibility_sheets()` in r6_tteplan_feasibility.R writes them into
# both workbooks.

# ---- Overview sheets ------------------------------------------------------------
#
# Five sheets, each one grid per question, with one comparison per row or
# column, colour fills and a legend:
#   Minimum events       comparisons x (outcome, follow-up year), largest cut
#   Longest reportable   comparisons x (outcome, threshold), longest horizon
#   Attrition by arm     steps x (comparison, arm), remaining and removed
#   Rare conditions by comparison   candidates x (decision, comparisons),
#                        smallest arm
#   Table 1 (filterable) one long table with an autofilter, SMD coloured

#' The overview sheet names, in workbook order.
#' @noRd
.SHEETS_OVERVIEW <- c(
  min_events = "Minimum events",
  longest = "Longest reportable",
  attrition = "Attrition by arm",
  rare = "Rare conditions by comparison",
  table1 = "Table 1 (filterable)"
)

#' The fills of the overview sheets.
#' @noRd
.OVERVIEW_FILL <- c(
  red = "#F4B6B6",
  orange = "#F8CBAD",
  yellow = "#FFE699",
  lightgreen = "#D9EAD3",
  green = "#A9D18E",
  grey = "#EFEFEF",
  darkgrey = "#BFBFBF",
  black = "#000000"
)

#' The note line that explains the black and grey cells.
#' @noRd
.OVERVIEW_NOT_IN_DATA_NOTE <- paste(
  "Black: the outcome is not in the data (0 persons in the whole dataset);",
  "see Coverage (whole dataset). Grey comparison: one of its criteria or",
  "confounders reads a column with 0 persons in the whole dataset; see",
  "Coverage (whole dataset)."
)

#' The thresholds of the Longest reportable sheet.
#' @noRd
.LONGEST_THRESHOLDS <- c(5, 10, 20)

#' Write a title, a note and a legend at the top of an overview sheet
#'
#' @param legend A named character vector: fill name to its meaning.
#' @return The first free row.
#' @noRd
.overview_head <- function(wb, sht, title, note, legend = NULL) {
  openxlsx::addWorksheet(wb, sht)
  openxlsx::writeData(wb, sht, title, startRow = 1L)
  openxlsx::addStyle(
    wb,
    sht,
    openxlsx::createStyle(textDecoration = "bold", fontSize = 12),
    rows = 1L,
    cols = 1L
  )
  openxlsx::writeData(wb, sht, note, startRow = 2L)
  row <- 3L
  for (k in names(legend)) {
    openxlsx::writeData(wb, sht, legend[[k]], startCol = 2L, startRow = row)
    openxlsx::addStyle(
      wb,
      sht,
      openxlsx::createStyle(fgFill = .OVERVIEW_FILL[[k]]),
      rows = row,
      cols = 1L
    )
    row <- row + 1L
  }
  return(row + 1L)
}

#' Fill cells of a sheet
#' @param cells A two-column matrix of (row, col) in the sheet.
#' @noRd
.overview_fill <- function(wb, sht, cells, fill) {
  if (length(cells) == 0L || nrow(cells) == 0L) {
    return(invisible(NULL))
  }
  openxlsx::addStyle(
    wb,
    sht,
    openxlsx::createStyle(fgFill = .OVERVIEW_FILL[[fill]], halign = "center"),
    rows = cells[, 1L],
    cols = cells[, 2L],
    gridExpand = FALSE,
    stack = TRUE
  )
  return(invisible(NULL))
}

#' The fill of a largest passing cut
#' @noRd
.overview_cut_fill <- function(cut) {
  n <- suppressWarnings(as.numeric(cut))
  out <- rep(NA_character_, length(cut))
  out[!is.na(cut) & cut == "-"] <- "red"
  out[!is.na(n) & n < 5] <- "orange"
  out[!is.na(n) & n >= 5 & n < 10] <- "yellow"
  out[!is.na(n) & n >= 10 & n < 20] <- "lightgreen"
  out[!is.na(n) & n >= 20] <- "green"
  return(out)
}


#' The minimum-events cuts, one row per comparison and subgroup level
#'
#' A record that holds `subgroups` adds one row per subgroup variable and
#' level below the row of its comparison. The cells of that row come from
#' `.minimum_events_wide()` on the records of that level. The cells of a
#' comparison come from the records of its ETTs in the same way. A level
#' that an ETT does not hold gives an empty cell. When the baseline counts of
#' the enrollment hold the level `missing` of a variable, a row of that level
#' follows the other levels. The rule drops the rows with no subgroup value,
#' so that level has no record, and each of its cells reads `n/a`.
#'
#' A clone-censor-weight comparison has one row for each contrast in place of
#' the row of the comparison.
#'
#' @param plan A TTEPlan.
#' @param records A list keyed by ETT id: the per-protocol horizon records.
#' @param subgroup_counts A named list by enrollment id of the tables of
#'   `.tte_subgroup_baseline_counts()`.
#' @return A list: `ids` and `names` of the rows, `outcomes`,
#'   `years` (the column labels), and `cut`, a list by outcome of a character
#'   matrix rows x years with the largest passing cut, `"-"` for none
#'   and `NA` for no ETT. `yn` has the same shape and holds the verdict of
#'   the specification's own threshold, `"Y"` or `"-"`. The `ids` of a
#'   subgroup row is `""`, and its name is
#'   `<comparison> | <subgroup name>: <level>`. `missing` is `TRUE` on each
#'   row of the level `missing`.
#' @noRd
.overview_cuts <- function(plan, records, subgroup_counts = list()) {
  wide <- .minimum_events_wide(plan, records)
  tab <- wide$cut
  tab_yn <- wide$yn
  ett <- plan$ett
  enr <- .osf_comparison_numbers(plan$spec)
  enr_ids <- unique(c(names(enr), unique(ett$enrollment_id)))
  enr_ids <- enr_ids[enr_ids %in% ett$enrollment_id]
  years <- setdiff(names(tab), c("Outcome", "#", "Comparison"))
  outcome <- .overview_fill_down_na(tab$Outcome)
  outcomes <- unique(outcome)
  pivot <- function(src) {
    return(.overview_pivot(src, outcome, outcomes, length(enr_ids), years))
  }
  cut <- pivot(tab)
  yn <- pivot(tab_yn)
  cmp_names <- .overview_comparison_names(plan, enr_ids)
  # The row of each comparison, then one row per subgroup level. `level_of`
  # holds the pivoted cuts of one subgroup level, built once per level.
  state <- list(
    ids = character(0),
    nms = character(0),
    take = list(),
    level_of = list()
  )
  # The cells of a `missing` row: no record, so no cut.
  na_rows <- lapply(stats::setNames(nm = outcomes), function(o) {
    return(matrix("n/a", 1L, length(years)))
  })
  for (r in seq_along(enr_ids)) {
    if (.tte_is_ccw_enrollment(plan$spec, enr_ids[r])) {
      state <- .overview_contrast_rows(
        state,
        plan,
        records,
        enr_ids[r],
        cmp_names[[r]],
        r,
        pivot
      )
      next
    }
    state$ids <- c(state$ids, enr_ids[r])
    state$nms <- c(state$nms, cmp_names[[r]])
    state$take[[length(state$take) + 1L]] <- list(cut = cut, yn = yn, row = r)
    recs <- records[intersect(
      ett$ett_id[ett$enrollment_id == enr_ids[r]],
      names(records)
    )]
    state <- .overview_comparison_rows(
      state,
      plan,
      records,
      recs,
      subgroup_counts,
      enr_ids[r],
      cmp_names[[r]],
      r,
      pivot,
      na_rows
    )
  }
  return(list(
    ids = state$ids,
    names = stats::setNames(state$nms, state$ids),
    outcomes = outcomes,
    years = years,
    cut = .overview_stack(state$take, "cut", outcomes, years),
    yn = .overview_stack(state$take, "yn", outcomes, years),
    missing = vapply(state$take, function(t) isTRUE(t$missing), logical(1))
  ))
}


#' Write the Minimum events and Longest reportable sheets
#' @noRd
.write_overview_min_events <- function(
  wb,
  plan,
  records,
  subgroup_counts = list()
) {
  x <- .overview_cuts(plan, records, subgroup_counts)
  missing_note <- .overview_missing_note(x)
  nid <- .tte_not_in_data(plan)
  k <- plan$spec[["min_expected_events_per_arm_per_year"]]
  if (!.write_overview_min_events_sheet(wb, x, nid, k, missing_note)) {
    return(invisible(NULL))
  }
  .write_overview_longest_sheet(wb, x, nid, k, missing_note)
  return(invisible(NULL))
}


#' The note of both grid sheets on the level `missing`
#'
#' @param x The cuts of `.overview_cuts()`.
#' @return Character(1) when a row shows the level `missing`, and otherwise
#'   `NULL`.
#' @noRd
.overview_missing_note <- function(x) {
  if (any(x$missing)) {
    return(paste0(
      " The subgroup level ",
      .SUBGROUP_MISSING_LEVEL,
      " holds the person-trials with no value. The rule does not judge it, ",
      "because no estimate is made for it, so its cells read n/a."
    ))
  }
  return(NULL)
}


#' Write the Minimum events sheet
#'
#' One row per comparison, one column per outcome and year.
#'
#' @param x The cuts of `.overview_cuts()`.
#' @param nid The list of `.tte_not_in_data()`.
#' @param k The threshold of the specification, or `NULL`.
#' @param missing_note The note of `.overview_missing_note()`.
#' @return `FALSE` when the plan has no ETT, and otherwise `TRUE`.
#' @noRd
.write_overview_min_events_sheet <- function(wb, x, nid, k, missing_note) {
  sht <- .SHEETS_OVERVIEW[["min_events"]]
  start <- .overview_head(
    wb,
    sht,
    "Minimum events: the largest cut each per-protocol estimate passes",
    paste0(
      "Each cell is the largest number of expected events per arm in every ",
      "follow-up year up to that horizon, from 1, 2, 3, 4, 5, 10 and 20. ",
      "The current cut is ",
      if (is.null(k)) "not set" else format(k),
      ". An empty cell has no ETT. A 6-month horizon takes the 1-year verdict. ",
      "(exempt): the specification exempts the comparison, so s3 reports its ",
      "estimates whatever the cell shows. ",
      .OVERVIEW_NOT_IN_DATA_NOTE,
      missing_note
    ),
    c(
      green = "20 or more",
      lightgreen = "10",
      yellow = "5",
      orange = "1 to 4",
      red = "- : fails even at 1"
    )
  )
  if (length(x$ids) == 0L) {
    openxlsx::writeData(wb, sht, "(no ETT)", startRow = start)
    return(FALSE)
  }
  grid <- .overview_min_events_grid(x, nid, start)
  .overview_grid_write(wb, sht, start, grid, x, nid, length(x$years), 8)
  return(TRUE)
}


#' The header rows, ID and name columns of a grid sheet
#'
#' @param x The cuts of `.overview_cuts()`.
#' @return A list: the two header rows `hdr1` and `hdr2`, the `body`
#'   data.frame, the empty list `fills`, and `col`, the last column written.
#' @noRd
.overview_grid_start <- function(x) {
  return(list(
    hdr1 = c("ID", "Comparison"),
    hdr2 = c("ID", "Comparison"),
    body = data.frame(
      ID = x$ids,
      Comparison = unname(x$names),
      stringsAsFactors = FALSE
    ),
    fills = list(),
    col = 2L
  ))
}


#' Add the cells of one grid column to the fills
#'
#' @param fills A list by fill name of two-column matrices (row, col).
#' @param f Character, the fill of each row, `NA` for none.
#' @param start The first row of the grid.
#' @param col The column.
#' @return `fills`, with one row added for each row that has a fill.
#' @noRd
.overview_add_fills <- function(fills, f, start, col) {
  for (r in which(!is.na(f))) {
    fills[[f[r]]] <- rbind(fills[[f[r]]], c(start + 1L + r, col))
  }
  return(fills)
}


#' The columns of the Minimum events sheet
#'
#' Two header rows: the outcome over its years, then the years.
#'
#' @param x The cuts of `.overview_cuts()`.
#' @param nid The list of `.tte_not_in_data()`.
#' @param start The first row of the grid.
#' @return The list of `.overview_grid_start()`, with every column added.
#' @noRd
.overview_min_events_grid <- function(x, nid, start) {
  g <- .overview_grid_start(x)
  n_cmp <- length(x$ids)
  for (o in x$outcomes) {
    m <- x$cut[[o]]
    shown <- m
    shown[!is.na(m) & m == "20"] <- "\u226520"
    absent <- o %in% nid$outcomes
    # A `missing` row reads n/a in every cell, an absent outcome included.
    miss <- seq_len(n_cmp) %in% which(x$missing %in% TRUE)
    for (j in seq_along(x$years)) {
      g$col <- g$col + 1L
      g$hdr1 <- c(g$hdr1, if (j == 1L) o else "")
      g$hdr2 <- c(g$hdr2, x$years[j])
      cells <- if (absent) rep("", n_cmp) else shown[, j]
      cells[miss] <- "n/a"
      g$body[[paste0("c", g$col)]] <- cells
      f <- if (absent) rep("black", n_cmp) else .overview_cut_fill(m[, j])
      f[miss] <- NA
      g$fills <- .overview_add_fills(g$fills, f, start, g$col)
    }
  }
  return(g)
}


#' Write a grid into its sheet, with its header style, merges and fills
#'
#' @param g The list of `.overview_grid_start()`, with every column added.
#' @param x The cuts of `.overview_cuts()`.
#' @param nid The list of `.tte_not_in_data()`.
#' @param n_sub The number of columns of each outcome.
#' @param width The width of each column of an outcome.
#' @noRd
.overview_grid_write <- function(wb, sht, start, g, x, nid, n_sub, width) {
  openxlsx::writeData(wb, sht, t(g$hdr1), startRow = start, colNames = FALSE)
  openxlsx::writeData(
    wb,
    sht,
    t(g$hdr2),
    startRow = start + 1L,
    colNames = FALSE
  )
  openxlsx::writeData(wb, sht, g$body, startRow = start + 2L, colNames = FALSE)
  openxlsx::addStyle(
    wb,
    sht,
    openxlsx::createStyle(
      textDecoration = "bold",
      fgFill = .OVERVIEW_FILL[["grey"]],
      halign = "center"
    ),
    rows = start + 0:1,
    cols = seq_len(g$col),
    gridExpand = TRUE
  )
  for (j in seq_along(x$outcomes)) {
    from <- 2L + (j - 1L) * n_sub + 1L
    if (n_sub > 1L) {
      openxlsx::mergeCells(
        wb,
        sht,
        cols = from:(from + n_sub - 1L),
        rows = start
      )
    }
  }
  fills <- g$fills
  grey_rows <- which(x$ids %in% nid$enrollments)
  if (length(grey_rows) > 0L) {
    fills[["darkgrey"]] <- rbind(
      fills[["darkgrey"]],
      cbind(start + 1L + grey_rows, 2L)
    )
  }
  for (f in names(fills)) {
    .overview_fill(wb, sht, fills[[f]], f)
  }
  openxlsx::setColWidths(
    wb,
    sht,
    cols = seq_len(g$col),
    widths = c(8, 50, rep(width, g$col - 2L))
  )
  openxlsx::freezePane(
    wb,
    sht,
    firstActiveRow = start + 2L,
    firstActiveCol = 3L
  )
  return(invisible(NULL))
}


#' Write the Longest reportable sheet
#'
#' One column per outcome and threshold: the horizon each threshold would
#' report.
#'
#' @inheritParams .write_overview_min_events_sheet
#' @noRd
.write_overview_longest_sheet <- function(wb, x, nid, k, missing_note) {
  sht <- .SHEETS_OVERVIEW[["longest"]]
  thr <- sort(unique(c(.LONGEST_THRESHOLDS, if (!is.null(k)) as.numeric(k))))
  start <- .overview_head(
    wb,
    sht,
    "Longest reportable horizon at each threshold",
    paste0(
      "The longest follow-up up to which every year passes the threshold, in ",
      "expected events per arm per year. none: the first year fails. The ",
      "specification uses ",
      if (is.null(k)) "no threshold" else format(k),
      ". (exempt): the specification exempts the comparison, so s3 reports ",
      "its estimates to the full follow-up whatever the cell shows. ",
      .OVERVIEW_NOT_IN_DATA_NOTE,
      missing_note
    ),
    c(
      green = "Reported to the longest horizon",
      yellow = "Reported to a shorter horizon",
      red = "none"
    )
  )
  grid <- .overview_longest_grid(x, nid, k, thr, start)
  .overview_grid_write(wb, sht, start, grid, x, nid, length(thr), 12)
  return(invisible(NULL))
}


#' The columns of the Longest reportable sheet
#'
#' @param thr Numeric, the thresholds in ascending order.
#' @inheritParams .overview_min_events_grid
#' @inheritParams .write_overview_min_events_sheet
#' @return The list of `.overview_grid_start()`, with every column added.
#' @noRd
.overview_longest_grid <- function(x, nid, k, thr, start) {
  g <- .overview_grid_start(x)
  for (o in x$outcomes) {
    for (th in thr) {
      # A cut is a value of the coarse grid, so it decides only a threshold
      # of that grid. The specification's own threshold reads the stored
      # verdict of the rule instead, which holds for any threshold.
      own <- !is.null(k) && th == as.numeric(k)
      g$col <- g$col + 1L
      g$hdr1 <- c(g$hdr1, if (th == thr[1L]) o else "")
      g$hdr2 <- c(g$hdr2, paste0("threshold ", format(th)))
      res <- .overview_longest_column(x, o, th, own, nid, start, g$col, g$fills)
      g$fills <- res$fills
      g$body[[paste0("c", g$col)]] <- res$val
    }
  }
  return(g)
}


#' One column of the Longest reportable sheet
#'
#' @param o Character(1), the outcome.
#' @param th Numeric(1), the threshold.
#' @param own Logical(1), `TRUE` when `th` is the threshold of the
#'   specification.
#' @param col The column.
#' @param fills A list by fill name of two-column matrices (row, col).
#' @inheritParams .overview_min_events_grid
#' @return A list: `val`, the cell of each row, and `fills`.
#' @noRd
.overview_longest_column <- function(x, o, th, own, nid, start, col, fills) {
  m <- x$cut[[o]]
  m_yn <- x$yn[[o]]
  n_cmp <- length(x$ids)
  val <- character(n_cmp)
  for (r in seq_len(n_cmp)) {
    cell <- .overview_longest_cell(m, m_yn, r, x$years, th, own)
    val[r] <- cell$val
    f <- cell$fill
    if (o %in% nid$outcomes) {
      val[r] <- ""
      f <- "black"
    }
    # A `missing` row reads n/a in every cell, an absent outcome included.
    if (isTRUE(x$missing[r])) {
      val[r] <- "n/a"
      f <- NA
    }
    if (!is.na(f)) {
      fills[[f]] <- rbind(fills[[f]], c(start + 1L + r, col))
    }
  }
  return(list(val = val, fills = fills))
}


#' The last year up to which every year of a row passes a threshold
#'
#' @param m,m_yn The character matrices rows x years of the cuts and of the
#'   verdicts of the specification's threshold.
#' @param r The row.
#' @param n_years The number of years.
#' @inheritParams .overview_longest_column
#' @return Integer(1), the index of the year, 0 when the first year fails.
#' @noRd
.overview_longest_last <- function(m, m_yn, r, n_years, th, own) {
  n <- suppressWarnings(as.numeric(m[r, ]))
  last <- 0L
  for (j in seq_len(n_years)) {
    fails <- if (own) {
      !identical(m_yn[r, j], "Y")
    } else {
      is.na(m[r, j]) || is.na(n[j]) || n[j] < th
    }
    if (fails) {
      break
    }
    last <- j
  }
  return(last)
}


#' One cell of the Longest reportable sheet, before the overrides
#'
#' @param years Character, the year labels.
#' @inheritParams .overview_longest_last
#' @return A list: `val`, the cell, and `fill`, its fill or `NA`.
#' @noRd
.overview_longest_cell <- function(m, m_yn, r, years, th, own) {
  avail <- which(!is.na(m[r, ]))
  last <- .overview_longest_last(m, m_yn, r, length(years), th, own)
  if (length(avail) == 0L) {
    return(list(val = "", fill = NA))
  }
  if (last == 0L) {
    return(list(val = "none", fill = "red"))
  }
  return(list(
    val = years[last],
    fill = if (last == max(avail)) "green" else "yellow"
  ))
}


#' A readable label for an attrition step
#'
#' @param step The stored criterion, such as `eligible_no_osd_z907_lifetime`.
#' @param spec The study specification.
#' @param eid The enrollment id, for its own criteria.
#' @return Character(1).
#' @noRd
.overview_step_label <- function(step, spec, eid) {
  if (identical(step, "before_exclusions")) {
    return("Start: all person-trials")
  }
  if (!startsWith(step, "eligible_")) {
    return(step)
  }
  best <- .overview_step_criterion(step, spec, eid)
  if (!is.null(best)) {
    return(best$label)
  }
  if (grepl("isoyear", step, fixed = TRUE)) {
    years <- regmatches(step, gregexpr("[0-9]{4}", step))[[1L]]
    return(trimws(paste(
      "Incl. enrollment calendar years",
      paste(years, collapse = " to ")
    )))
  }
  return(step)
}

# The candidate of `.overview_step_best()` among the criteria of `eid`, or
# NULL.
.overview_step_criterion <- function(step, spec, eid) {
  if (!startsWith(step, "eligible_")) {
    return(NULL)
  }
  enr <- .overview_step_enrollment(spec, eid)
  cands <- c(
    .overview_step_candidates("Incl. ", spec$inclusion_criteria$criteria),
    .overview_step_candidates("Incl. ", enr$additional_inclusion),
    .overview_step_candidates("Excl. ", spec$exclusion_criteria),
    .overview_step_candidates("Excl. ", enr$additional_exclusion)
  )
  return(.overview_step_best(cands, step))
}

#' The label of each step of the Attrition by arm sheet
#'
#' One step has one row, whatever its label. Two enrollments can name one
#' column differently, and the label then holds both names. Two steps with one
#' label also state their windows.
#'
#' @param steps Character, the distinct steps in sheet order.
#' @param glob The global rows of `$get_attrition()`.
#' @param plan A TTEPlan.
#' @return Character, one label per step.
#' @noRd
.overview_step_labels <- function(steps, glob, plan) {
  found <- lapply(steps, function(step) {
    eids <- unique(glob$enrollment_id[glob$step_name == step])
    labels <- vapply(
      eids,
      function(eid) return(.overview_step_label(step, plan$spec, eid)),
      character(1)
    )
    best <- .overview_step_criterion(step, plan$spec, eids[1L])
    return(list(
      label = paste(unique(labels), collapse = " / "),
      window = best$window %||% NA_character_
    ))
  })
  label <- vapply(found, function(x) return(x$label), character(1))
  window <- vapply(found, function(x) return(x$window), character(1))
  return(.tte_distinct_labels(.tte_sparse_reader_steps(plan, label), window))
}

# The last enrollment of `spec` with id `eid`, or NULL.
.overview_step_enrollment <- function(spec, eid) {
  enr <- NULL
  for (e in spec$enrollments) {
    if (isTRUE(e$id == eid)) enr <- e
  }
  return(enr)
}

# One candidate per source variable of each criterion in `crits`: the
# variable `v`, the eligibility `column` that the criterion builds, its window
# and the label, `prefix` and the criterion name.
.overview_step_candidates <- function(prefix, crits) {
  cands <- list()
  for (cr in crits) {
    impl <- cr$implementation
    sv <- as.character(unlist(
      impl[["source_variable_combined"]] %||%
        impl[["source_variable"]] %||%
        impl[["variable"]]
    ))
    # Without `window_weeks`, which the reader sets, the name is unknown.
    column <- if (is.null(impl$window_weeks)) {
      NULL
    } else if (identical(.tte_entry_type(cr), "has_event")) {
      .tte_has_event_col_name(impl)
    } else {
      .tte_exclusion_col_name(impl)
    }
    for (v in sv) {
      cands[[length(cands) + 1L]] <- list(
        v = v,
        column = column,
        window = .tte_window_text(impl),
        label = paste0(prefix, cr$name)
      )
    }
  }
  return(cands)
}

# The candidate of `cands` that builds the column `step`. Otherwise the first
# one with the longest variable that occurs in `step`, or NULL.
.overview_step_best <- function(cands, step) {
  same <- Filter(function(cd) return(identical(cd$column, step)), cands)
  if (length(same) > 0L) {
    return(same[[1L]])
  }
  best <- NULL
  for (cd in cands) {
    if (
      grepl(cd$v, step, fixed = TRUE) &&
        (is.null(best) || nchar(cd$v) > nchar(best$v))
    ) {
      best <- cd
    }
  }
  return(best)
}


#' Write the Attrition by arm sheet
#' @noRd
.write_overview_attrition <- function(wb, plan) {
  enrollment_period_id <- step_order <- enrollment_id <- NULL
  sht <- .SHEETS_OVERVIEW[["attrition"]]
  start <- .overview_head(
    wb,
    sht,
    "Attrition by arm: person-trials left after each step, and removed by it",
    paste0(
      "One column per comparison and arm, before the comparator draw. Steps ",
      "run top to bottom, so a step removes only what the steps above it left. ",
      "A row in red removes nobody in any comparison: its variable may be ",
      "missing from the data (see the Coverage sheets)."
    ),
    c(red = "Removes nobody in any comparison")
  )
  att <- plan$get_attrition()
  if (nrow(att) == 0L) {
    openxlsx::writeData(wb, sht, "(no attrition rows)", startRow = start)
    return(invisible(NULL))
  }
  glob <- att[is.na(enrollment_period_id)]
  eids <- unique(glob$enrollment_id)
  steps <- character(0)
  for (eid in eids) {
    g <- glob[enrollment_id == eid][order(step_order)]
    steps <- unique(c(steps, g$step_name))
  }
  labels <- .overview_step_labels(steps, glob, plan)
  left <- matrix(NA_real_, length(steps), 2L * length(eids))
  removed <- left
  for (i in seq_along(eids)) {
    g <- glob[enrollment_id == eids[i]][order(step_order)]
    r <- match(g$step_name, steps)
    left[r, 2L * i - 1L] <- g$n_arm_intervention
    left[r, 2L * i] <- g$n_arm_comparator
    removed[r, 2L * i - 1L] <- c(NA, -diff(g$n_arm_intervention))
    removed[r, 2L * i] <- c(NA, -diff(g$n_arm_comparator))
  }
  cols <- as.vector(rbind(
    paste(eids, "intervention"),
    paste(eids, "comparator")
  ))
  write_block <- function(title, m, row) {
    openxlsx::writeData(wb, sht, title, startRow = row)
    openxlsx::addStyle(
      wb,
      sht,
      openxlsx::createStyle(textDecoration = "bold"),
      rows = row,
      cols = 1L
    )
    d <- data.frame(
      Step = seq_along(steps),
      Criterion = labels,
      stringsAsFactors = FALSE
    )
    for (j in seq_along(cols)) {
      d[[cols[j]]] <- m[, j]
    }
    openxlsx::writeData(
      wb,
      sht,
      d,
      startRow = row + 1L,
      headerStyle = openxlsx::createStyle(
        textDecoration = "bold",
        fgFill = .OVERVIEW_FILL[["grey"]],
        wrapText = TRUE
      )
    )
    openxlsx::addStyle(
      wb,
      sht,
      openxlsx::createStyle(numFmt = "#,##0"),
      rows = row + 1L + seq_along(steps),
      cols = 2L + seq_along(cols),
      gridExpand = TRUE,
      stack = TRUE
    )
    nobody <- which(
      apply(removed, 1L, function(x) all(is.na(x) | x == 0)) &
        seq_along(steps) > 1L
    )
    if (length(nobody) > 0L) {
      openxlsx::addStyle(
        wb,
        sht,
        openxlsx::createStyle(fgFill = .OVERVIEW_FILL[["red"]]),
        rows = row + 1L + nobody,
        cols = seq_len(2L + length(cols)),
        gridExpand = TRUE,
        stack = TRUE
      )
    }
    return(row + length(steps) + 3L)
  }
  row <- write_block("Person-trials left after the step", left, start)
  write_block("Person-trials removed by the step", removed, row)
  openxlsx::setColWidths(
    wb,
    sht,
    cols = seq_len(2L + length(cols)),
    widths = c(6, 55, rep(13, length(cols)))
  )
  openxlsx::freezePane(wb, sht, firstActiveCol = 3L)
  return(invisible(NULL))
}


#' Write the Rare conditions by comparison sheet
#'
#' Reads `plan$sparse_counts`, the s1b counts of every enrollment. A plan
#' from before swereg 27.3.13 holds the driving enrollments only, through the
#' decision table.
#' @noRd
.write_overview_rare <- function(wb, plan) {
  sht <- .SHEETS_OVERVIEW[["rare"]]
  rule <- plan$spec$rare_condition_rule
  if (is.null(rule)) {
    return(invisible(FALSE))
  }
  min_n <- as.numeric(rule$min_n)
  start <- .overview_rare_head(wb, sht, rule, min_n)
  cands <- as.character(unlist(rule$candidates))
  # The s1b decision of each condition: adjusted, or excluded.
  dec <- plan$sparse_decision
  decision <- .overview_rare_decision(dec, cands)
  labels <- .overview_rare_labels(plan, cands)
  counts <- plan$sparse_counts
  if (!data.table::is.data.table(counts) || nrow(counts) == 0L) {
    .overview_rare_no_counts(wb, sht, start, dec, labels, decision)
    return(invisible(TRUE))
  }
  enr <- .osf_comparison_numbers(plan$spec)
  eids <- names(enr)[names(enr) %in% counts$enrollment_id]
  cells <- .overview_rare_cells(counts, cands, eids)
  n_small <- cells$n_small
  below <- !is.na(n_small) & n_small < min_n
  d <- .overview_rare_table(
    labels,
    decision,
    eids,
    cells$shown,
    below,
    min_n,
    rule
  )
  openxlsx::writeData(
    wb,
    sht,
    d,
    startRow = start,
    headerStyle = openxlsx::createStyle(
      textDecoration = "bold",
      fgFill = .OVERVIEW_FILL[["grey"]],
      halign = "center"
    )
  )
  .overview_rare_fills(wb, sht, start, n_small, min_n, below)
  openxlsx::addStyle(
    wb,
    sht,
    openxlsx::createStyle(textDecoration = "bold"),
    rows = start + nrow(d),
    cols = seq_len(ncol(d)),
    gridExpand = TRUE,
    stack = TRUE
  )
  openxlsx::setColWidths(
    wb,
    sht,
    cols = seq_len(ncol(d)),
    widths = c(45, 11, rep(11, ncol(d) - 2L))
  )
  return(invisible(TRUE))
}

#' Write the title, note and legend of the Rare conditions sheet
#' @return The first free row.
#' @noRd
.overview_rare_head <- function(wb, sht, rule, min_n) {
  return(.overview_head(
    wb,
    sht,
    "Rare conditions by comparison: minimum count across arms of persons with each condition at baseline",
    paste0(
      "Eligible persons before the comparator draw, without follow-up ",
      "outcomes. c: fewer comparators than intervention persons have the condition. The rule decides from ",
      paste(unlist(rule$decided_by), collapse = ", "),
      " only; the other comparisons show what it would find there. ",
      "1 to 4 show as <5."
    ),
    stats::setNames(
      c(
        paste0("At least ", 2 * min_n),
        paste0(min_n, " to ", 2 * min_n - 1),
        paste0("Below ", min_n, ": excluded if it were the deciding comparison")
      ),
      c("lightgreen", "orange", "red")
    )
  ))
}

#' The s1b decision of each candidate condition, or "" where none is held
#' @noRd
.overview_rare_decision <- function(dec, cands) {
  decision <- if (data.table::is.data.table(dec)) {
    as.character(dec$decision[match(cands, dec$variable)])
  } else {
    rep(NA_character_, length(cands))
  }
  decision[is.na(decision)] <- ""
  return(decision)
}

#' The reader's name of each candidate variable, or the variable itself
#' @noRd
.overview_rare_labels <- function(plan, cands) {
  confounders <- .tte_reader_spec(plan$spec)$confounders
  return(vapply(
    cands,
    function(v) {
      for (cf in confounders) {
        if (identical(cf$implementation[["variable"]], v)) {
          return(as.character(cf$name))
        }
      }
      return(v)
    },
    character(1)
  ))
}

#' Write the Rare conditions sheet of a plan that holds no counts
#' @noRd
.overview_rare_no_counts <- function(wb, sht, start, dec, labels, decision) {
  openxlsx::writeData(
    wb,
    sht,
    "(no counts per comparison: rerun s1 with swereg 27.3.13 or later)",
    startRow = start
  )
  if (data.table::is.data.table(dec)) {
    openxlsx::writeData(
      wb,
      sht,
      data.frame(Condition = unname(labels), Decision = decision),
      startRow = start + 2L
    )
  }
  return(invisible(NULL))
}

#' The count in the smaller arm of each condition and comparison
#'
#' @return A list of `shown`, the cell text, and `n_small`, the count. Both
#'   are matrices with one row per condition and one column per comparison.
#' @noRd
.overview_rare_cells <- function(counts, cands, eids) {
  shown <- matrix("", length(cands), length(eids))
  n_small <- matrix(NA_real_, length(cands), length(eids))
  for (i in seq_along(cands)) {
    for (j in seq_along(eids)) {
      ni <- counts$n_persons[
        counts$enrollment_id == eids[j] &
          counts$variable == cands[i] &
          counts$arm == "intervention"
      ]
      nc <- counts$n_persons[
        counts$enrollment_id == eids[j] &
          counts$variable == cands[i] &
          counts$arm == "comparator"
      ]
      if (length(ni) != 1L || length(nc) != 1L) {
        next
      }
      s <- min(ni, nc)
      n_small[i, j] <- s
      shown[i, j] <- paste0(.coverage_count(s), if (nc < ni) " c" else "")
    }
  }
  return(list(shown = shown, n_small = n_small))
}

#' The table of the Rare conditions sheet, with its total row
#' @noRd
.overview_rare_table <- function(
  labels,
  decision,
  eids,
  shown,
  below,
  min_n,
  rule
) {
  d <- data.frame(
    Condition = unname(labels),
    Decision = decision,
    stringsAsFactors = FALSE
  )
  hdr <- ifelse(
    eids %in% unlist(rule$decided_by),
    paste0(eids, " (decides)"),
    eids
  )
  for (j in seq_along(eids)) {
    d[[hdr[j]]] <- shown[, j]
  }
  d[[paste0("Comparisons < ", min_n)]] <- rowSums(below)
  tot <- data.frame(
    Condition = paste0("Conditions < ", min_n),
    Decision = "",
    t(colSums(below)),
    0,
    check.names = FALSE
  )
  names(tot) <- names(d)
  tot[[ncol(tot)]] <- NA
  return(rbind(d, tot))
}

#' Fill the count cells of the Rare conditions sheet by band
#' @noRd
.overview_rare_fills <- function(wb, sht, start, n_small, min_n, below) {
  for (f in c("lightgreen", "orange", "red")) {
    hit <- switch(
      f,
      lightgreen = !is.na(n_small) & n_small >= 2 * min_n,
      orange = !is.na(n_small) & n_small >= min_n & n_small < 2 * min_n,
      red = below
    )
    w <- which(hit, arr.ind = TRUE)
    if (nrow(w) > 0L) {
      .overview_fill(wb, sht, cbind(start + w[, 1L], 2L + w[, 2L]), f)
    }
  }
  return(invisible(NULL))
}


#' Split a Table 1 cell such as "14,964 (7.5%)" into its count and share
#' @noRd
.overview_split_cell <- function(x) {
  x <- as.character(x)
  m <- regmatches(x, regexec("^\\s*([0-9][0-9,]*)\\s*\\(([0-9.]+)%\\)\\s*$", x))
  n <- vapply(
    m,
    function(z) if (length(z) == 3L) z[2L] else NA_character_,
    character(1)
  )
  p <- vapply(
    m,
    function(z) if (length(z) == 3L) z[3L] else NA_character_,
    character(1)
  )
  value <- ifelse(is.na(n), x, n)
  return(list(value = value, pct = p))
}


#' Write the Table 1 (filterable) sheet
#'
#' One long table over every enrollment and both panels, with an autofilter.
#' @param baselines Named list by enrollment id of the two panels.
#' @noRd
.write_overview_table1 <- function(wb, plan, baselines) {
  sht <- .SHEETS_OVERVIEW[["table1"]]
  start <- .overview_head(
    wb,
    sht,
    "Table 1, unweighted, every comparison in one table",
    "Filter on Enrollment and File. SMD: standardized mean difference between the arms.",
    c(orange = "SMD 0.1 to 0.2", red = "SMD 0.2 or more")
  )
  panels <- c(table1_raw = "s1 (unimputed)", table1_unweighted = "s2 (imputed)")
  rows <- list()
  for (eid in names(baselines)) {
    for (slot in names(panels)) {
      row <- .overview_table1_rows(
        plan,
        eid,
        panels[[slot]],
        baselines[[eid]][[slot]]
      )
      if (!is.null(row)) {
        rows[[length(rows) + 1L]] <- row
      }
    }
  }
  if (length(rows) == 0L) {
    openxlsx::writeData(wb, sht, "(no Table 1)", startRow = start)
    return(invisible(NULL))
  }
  d <- do.call(rbind, rows)
  # The colour band reads the unrounded SMD: 0.0996 shows as 0.1 and stays
  # uncoloured.
  smd_raw <- d$smd_raw
  d$smd_raw <- NULL
  openxlsx::writeDataTable(
    wb,
    sht,
    d,
    startRow = start,
    tableStyle = "TableStyleLight1",
    withFilter = TRUE
  )
  .overview_table1_fills(wb, sht, start, smd_raw, ncol(d))
  openxlsx::setColWidths(
    wb,
    sht,
    cols = seq_len(ncol(d)),
    widths = c(11, 40, 16, 30, 26, 14, 10, 14, 10, 8)
  )
  openxlsx::freezePane(wb, sht, firstActiveRow = start + 1L)
  return(invisible(NULL))
}

#' The rows of one Table 1 panel of one enrollment
#'
#' @param file The label of the panel in the File column.
#' @param t1 The panel, or `NULL`.
#' @return A data frame, or `NULL` for an empty panel or a panel that does
#'   not hold exactly two arm columns.
#' @noRd
.overview_table1_rows <- function(plan, eid, file, t1) {
  if (is.null(t1) || nrow(t1) == 0L) {
    return(NULL)
  }
  t1 <- data.table::as.data.table(t1)
  nm <- names(t1)
  fixed <- c("Variable", "Level", "Overall", "SMD", "smd_numeric")
  arms <- setdiff(nm, fixed)
  if (length(arms) != 2L) {
    return(NULL)
  }
  # The writer orders the arm columns comparator, then intervention.
  cmp <- .overview_split_cell(t1[[arms[1L]]])
  int <- .overview_split_cell(t1[[arms[2L]]])
  var <- .overview_fill_down(as.character(t1$Variable))
  smd <- if ("smd_numeric" %in% nm) {
    as.numeric(t1$smd_numeric)
  } else {
    suppressWarnings(as.numeric(t1$SMD))
  }
  return(data.frame(
    Enrollment = eid,
    `Short name` = .enrollment_label(plan, eid),
    File = file,
    Confounder = var,
    Level = as.character(t1$Level),
    Intervention = int$value,
    `Intervention %` = suppressWarnings(as.numeric(int$pct)),
    Comparator = cmp$value,
    `Comparator %` = suppressWarnings(as.numeric(cmp$pct)),
    SMD = round(smd, 3),
    smd_raw = smd,
    check.names = FALSE,
    stringsAsFactors = FALSE
  ))
}

#' Fill each missing or empty element after the first with the one before
#' @noRd
.overview_fill_down <- function(var) {
  for (i in seq_along(var)) {
    if ((is.na(var[i]) || !nzchar(var[i])) && i > 1L) var[i] <- var[i - 1L]
  }
  return(var)
}

#' Fill the SMD cells of the Table 1 sheet by band
#'
#' @param col The column of the SMD in the sheet.
#' @noRd
.overview_table1_fills <- function(wb, sht, start, smd_raw, col) {
  for (f in c("orange", "red")) {
    hit <- which(
      !is.na(smd_raw) &
        if (f == "red") smd_raw >= 0.2 else smd_raw >= 0.1 & smd_raw < 0.2
    )
    if (length(hit) > 0L) {
      .overview_fill(wb, sht, cbind(start + hit, col), f)
    }
  }
  return(invisible(NULL))
}
