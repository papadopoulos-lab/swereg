# These helpers produce the weight-truncation sensitivity sheet. They build
# one measurement block per arm, apply its Excel number formats, and mark
# whether the incidence rate ratio is estimable.

#' Pull a one-row measurement block (events/PY/rate per arm + IRR + CI +
#' p-value) for a single emulated trial and a single estimand and weighting
#' combination.
#'
#' Reads `$get_estimates()`, never a result slot. Column names use generic
#' suffixes (`events_intervention`, `rate_cmp`, etc.) since the arm identities
#' are carried in the separate id columns of the sensitivity sheet.
#'
#' Returns `NULL` when the combination has nothing to report. Three states give
#' that answer, and `$get_estimates()` reports all three as absent rows or as
#' `NA`:
#' \itemize{
#'   \item the combination stored neither rates nor a ratio, so it has no row;
#'   \item the rates are unusable, which is every per-arm field `NA`. A stored
#'     rates table with no arm column, or with the wrong number of arm rows,
#'     reads this way;
#'   \item the ratio is unusable, which is every ratio field `NA`.
#' }
#'
#' `withheld` is `TRUE` when the minimum-events rule withheld the ratio of the
#' combination. `.sensitivity_row_fmt()` then prints `NE`.
#'
#' @param est A `$get_estimates()` table.
#' @param ett_id Character(1).
#' @param slot Character(1), any slot name of the wanted combination.
#' @return A named list of twelve fields, or `NULL`.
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
  # holds `NA` numbers still reports its identifiers and its ratio, with blank
  # rate cells. A combination that has no usable rates table reports nothing.
  if (!isTRUE(row$rates_stored)) {
    return(NULL)
  }
  # The stored SHAPE, not the stored values. A combination whose ratio failed
  # still reports its arm counts, and a combination that has no ratio slot
  # reports nothing.
  if (!isTRUE(row$irr_stored) || !isTRUE(row$irr_interval_stored)) {
    return(NULL)
  }

  return(list(
    events_intervention = row$events_int,
    py_intervention = row$py_int,
    rate_intervention = row$rate_int,
    events_cmp = row$events_cmp,
    py_cmp = row$py_cmp,
    rate_cmp = row$rate_cmp,
    irr = row$irr,
    lo = row$irr_lo,
    hi = row$irr_hi,
    pvalue = row$irr_pvalue,
    irr_estimable = row$irr_estimable,
    withheld = .tte_horizon_withheld(row$horizon_status)
  ))
}


#' Excel number formats for the 9 fixed measurement columns. `NA` marks a
#' column that stays a human-formatted display string (IRR, and the interval
#' under the key `95% CI`) -- those
#' are inherently composite, like Table 1's "n (%)". Every other column is
#' written as a bare number and formatted in Excel so it sorts and sums and
#' never trips the "number stored as text" warning.
#' @noRd
.MEASUREMENT_NUMFMT <- c(
  "Events (int)" = "0.0",
  "PY (int)" = "#,##0",
  "Rate/100k (int)" = "0.0",
  "Events (cmp)" = "0.0",
  "PY (cmp)" = "#,##0",
  "Rate/100k (cmp)" = "0.0",
  "IRR" = NA,
  "95% CI" = NA,
  "p-value" = "[<0.001]\"<0.001\";0.000"
)


#' The worksheet headers of the 9 measurement columns.
#'
#' The names of `.MEASUREMENT_NUMFMT` are the internal cell keys, and the key
#' of the interval stays `95% CI`. Its header states `conf_level`, the level
#' s3 computed the IRR interval at, so `0.9` gives `90% CI`.
#'
#' @param conf_level Numeric(1) strictly between 0 and 1.
#' @return A character vector of 9 headers.
#' @noRd
.measurement_headers <- function(conf_level) {
  h <- names(.MEASUREMENT_NUMFMT)
  h[h == "95% CI"] <- paste0(.ff_conf_pct(conf_level), "% CI")
  return(h)
}


#' Apply the measurement-column number formats to one side-by-side block whose
#' first measurement column sits at `block_start`, over body rows `data_rows`.
#' Numeric columns get their Excel numFmt; the IRR/CI display strings are left
#' alone. Styles are stacked so existing fills (e.g. block shading) survive.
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


#' Is an incidence rate ratio estimable?
#'
#' The ONE place the package answers that question. `$s3_analyze()` calls it and
#' stores the answer as the `irr_estimable` column, beside the ratio it belongs
#' to. `.sensitivity_row_fmt()` calls it to decide whether to print the ratio.
#' Two copies of this test could drift apart, and a results sheet and a figure
#' would then disagree about the same ratio.
#'
#' An arm with no event gives a ratio of exactly 0, which is FINITE. An
#' `is.finite()` guard alone lets it print as `"0.00"` beside a zero-width
#' interval `"0.00 to 0.00"`. That reads as a point estimate of no risk, known
#' perfectly. It is neither: the ratio is inestimable.
#'
#' The ratio rule is finite and above 0. It has no floor, so a real ratio of
#' 0.004 is estimable.
#'
#' The ratio alone is the weaker test. It reads a symptom of an empty arm. A
#' future change to the fit could give an empty arm a finite ratio away from
#' zero. So the per-arm event counts decide it where the row carries them. The
#' ratio must pass its own rule, and each arm must hold at least one event.
#' Counts of `NA` fall back to the ratio rule alone. A result stored before
#' `events_intervention` and `events_comparator` existed passes `NA`.
#'
#' Every display reads the STORED answer through
#' `.tte_irr_estimable_stored()`. This function is the producer's rule and the
#' fallback for a result stored before the column existed.
#'
#' @param irr Numeric, the stored ratio. `NA` and `NaN` are not estimable.
#' @param events_intervention Numeric, events in the intervention arm, or `NA`.
#' @param events_comparator Numeric, events in the comparator arm, or `NA`.
#' @return A logical vector as long as `irr`.
#' @noRd
.tte_irr_estimable <- function(
  irr,
  events_intervention = NA_real_,
  events_comparator = NA_real_
) {
  irr <- suppressWarnings(as.numeric(irr))
  ok_ratio <- is.finite(irr) & irr > 0
  n_int <- .tte_estimable_counts(events_intervention, length(irr))
  n_cmp <- .tte_estimable_counts(events_comparator, length(irr))
  counted <- !is.na(n_int) & !is.na(n_cmp)
  return(ifelse(counted, ok_ratio & n_int >= 1 & n_cmp >= 1, ok_ratio))
}


#' One arm's event count, recycled to the length of the ratio vector
#'
#' A row stored before the counts existed has no such column, and `row$name`
#' is then `NULL`. That is `NA`, which `.tte_irr_estimable()` reads as
#' "unknown" and answers from the ratio alone.
#'
#' @param x The stored count column, or `NULL`.
#' @param n Integer(1), the length to recycle to.
#' @return A numeric vector of length `n`.
#' @noRd
.tte_estimable_counts <- function(x, n) {
  if (is.null(x) || length(x) == 0L) {
    x <- NA_real_
  }
  return(rep_len(suppressWarnings(as.numeric(x)), n))
}


#' The estimability decision for ONE stored incidence rate ratio.
#'
#' Reads the stored `irr_estimable` column. `$s3_analyze()` decides it once,
#' beside the ratio, and `$get_estimates()` carries it. A formatter that
#' re-tested the threshold would be a second decision site, and two displays of
#' one ratio could then disagree.
#'
#' A result without that column passes `NA`. The rule is then applied here,
#' by the ONE function that holds it. That is the consumer deriving what the
#' producer did not store. Rendering nothing for such a result would blank a
#' ratio that has a value.
#'
#' @param irr Numeric(1), the stored ratio.
#' @param irr_estimable Logical(1), the stored decision, or `NA`.
#' @return Logical(1).
#' @noRd
.tte_irr_estimable_stored <- function(irr, irr_estimable) {
  if (length(irr_estimable) == 1L && !is.na(irr_estimable)) {
    return(isTRUE(as.logical(irr_estimable)))
  }
  return(isTRUE(.tte_irr_estimable(irr)))
}


#' Attach the estimability decision to one stored incidence rate ratio.
#'
#' The DECISION is data, and `$s3_analyze()` stores it. A reader of
#' `plan$results_ett` then sees whether the ratio may be printed, without
#' repeating the rule. This mirrors `nnt_direction` on the risk-difference row.
#'
#' A value that is not a table with an `IRR` column passes through unchanged.
#' That covers the skip envelope a failed worker returns.
#'
#' The WHOLE row goes to `.tte_irr_estimable()`, not `value$IRR` alone, so the
#' per-arm event counts decide the answer where the row carries them.
#'
#' @param value One `$irr()` return value, or a skip envelope.
#' @return The same object, with an `irr_estimable` column when it carries one.
#' @noRd
.s3_mark_irr_estimable <- function(value) {
  if (!data.table::is.data.table(value) || !"IRR" %in% names(value)) {
    return(value)
  }
  data.table::set(
    value,
    j = "irr_estimable",
    value = .tte_irr_estimable(
      value$IRR,
      value$events_intervention,
      value$events_comparator
    )
  )
  return(value)
}


#' Format a single measurement block for one row of a results / sensitivity
#' sheet. Returns a named list of **typed** cells keyed by internal
#' disambiguating column names (`col_key_prefix` prepended to the 9 fixed
#' column names): events / PY / rate / p-value are bare numerics (formatted in
#' Excel via `.apply_measurement_numfmt()`); IRR and the interval (key
#' `95% CI`) stay display strings.
#' `.ff_irr_num()` formats the ratio and its bounds. Any positive ratio or bound
#' below 0.01 keeps two significant digits. Values of 0.01 and above keep two
#' decimals.
#' Display headers are written separately by the sheet writer, so the prefix
#' never appears in the worksheet.
#' @noRd
.sensitivity_row_fmt <- function(m, col_key_prefix) {
  display_names <- names(.MEASUREMENT_NUMFMT)
  if (is.null(m)) {
    cells <- list(
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_real_,
      NA_character_,
      NA_character_,
      NA_real_
    )
  } else {
    # The STORED decision. `$s3_analyze()` makes it once, beside the ratio.
    # See `.tte_irr_estimable()` for why a ratio of exactly 0 is inestimable
    # rather than zero.
    irr_estimable <- .tte_irr_estimable_stored(m$irr, m$irr_estimable)
    ci <- .sensitivity_ci_cell(m, irr_estimable)
    cells <- list(
      as.numeric(m$events_intervention),
      as.numeric(m$py_intervention),
      as.numeric(m$rate_intervention),
      as.numeric(m$events_cmp),
      as.numeric(m$py_cmp),
      as.numeric(m$rate_cmp),
      if (irr_estimable) .ff_irr_num(m$irr) else NA_character_,
      ci,
      as.numeric(m$pvalue)
    )
    # The minimum-events rule withheld the ratio. The ratio and the interval
    # read `NE`. The p-value is a number column, so the sheet writer puts `NE`
    # in it after the write, through `.sheet_write_ne()`.
    if (isTRUE(m$withheld)) {
      cells[7:8] <- list("NE", "NE")
      cells[[9]] <- NA_real_
    }
  }
  return(setNames(cells, paste0(col_key_prefix, display_names)))
}


#' The interval cell of one measurement block of a sensitivity sheet
#'
#' A step of `.sensitivity_row_fmt()`. The cell holds the interval only when
#' the ratio is estimable and both bounds are finite and positive.
#'
#' @param m One measurement block, as `.sensitivity_row_fmt()` receives it.
#' @param irr_estimable Logical(1), the stored decision on the ratio.
#' @return A character(1), `"<lower> to <upper>"` or `NA_character_`.
#' @noRd
.sensitivity_ci_cell <- function(m, irr_estimable) {
  # The five clauses run in order and stop at the first `FALSE`, as one `&&`
  # chain does.
  ok <- irr_estimable &&
    is.finite(m$lo) &&
    is.finite(m$hi)
  ok <- ok &&
    m$lo > 0 &&
    m$hi > 0
  ci <- if (ok) {
    paste(.ff_irr_num(m$lo), "to", .ff_irr_num(m$hi))
  } else {
    NA_character_
  }
  return(ci)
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
.sheet_write_ne <- function(wb, sheet_name, rows, col) {
  for (r in rows) {
    openxlsx::writeData(wb, sheet_name, "NE", startCol = col, startRow = r)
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


#' Write the "Full results" sheet: one row per ETT, with 5
#' identifier columns (Enrollment | Intervention | Comparator | Outcome |
#' Follow-up) and two side-by-side blocks.
#'
#' Order: **truncated weights on the left, untruncated weights on the
#' right**. The untruncated block is shaded light grey to emphasise the
#' side-by-side comparison. Column headers within each block are just
#' `Events (int)`, `PY (int)`, etc. (no `[truncated]`/`[untruncated]`
#' suffix) -- the merged group header row carries the distinction. The
#' interval header states the study level `.s3_conf_level()`.
#'
#' Each block holds 12 columns: the 9 measurement columns, then
#' `Risk difference per 10,000`, `Risk difference <level>% CI` and
#' `NNT (<level>% CI)`. `.sensitivity_rd_cells()` builds the last three. The
#' two headers state the level stored on the risk-difference rows, through
#' `.rd_sheet_conf_pct()`. A sheet with no stored risk difference states the
#' study level.
#'
#' `trunc_rd_slot` and `untrunc_rd_slot` default to the risk-difference slot
#' of the ratio slot of their side. So `"irr_pp"` gives `"rd_pp"`, and
#' `"irr_itt"` gives `"rd_itt"`. Each MUST name the estimand and weighting
#' combination of the ratio slot of its side, as the rates slot MUST.
#'
#' A risk difference that the minimum-events rule withheld reads `NE` in its
#' three cells, as the withheld ratio does. A row without a stored risk
#' difference reads `.SHEET_NOT_COMPUTED` there. A result saved by swereg
#' 27.3.9 holds no `rd_pp`, so its untruncated block reads that text and the
#' export does not stop.
#'
#' A side whose combination has no `$get_estimates()` row for an ETT, while the
#' other side has one, reads `.SHEET_NOT_COMPUTED` in all 12 of its cells. A
#' result saved by swereg 27.3.15 or earlier holds no untruncated
#' intention-to-treat slot. Its row stays on the "Weight truncation (ITT)"
#' sheet, with the truncated block filled.
#'
#' @noRd
.write_combined_sensitivity <- function(
  wb,
  sheet_name,
  plan,
  trunc_rates_slot,
  trunc_irr_slot,
  untrunc_rates_slot,
  untrunc_irr_slot,
  trunc_rd_slot = sub("^irr_", "rd_", trunc_irr_slot),
  untrunc_rd_slot = sub("^irr_", "rd_", untrunc_irr_slot),
  title = NULL,
  left_label = "Truncated weights",
  right_label = "Untruncated weights"
) {
  openxlsx::addWorksheet(wb, sheet_name)
  row_ptr <- .sensitivity_write_title(wb, sheet_name, title)

  # Each side names ONE estimand and weighting combination, and the three slot
  # arguments of a side MUST agree about which. `$get_estimates()` keys the
  # result on the combination, so a mismatched pair would silently report the
  # rates of one weighting beside the ratio of another.
  .sensitivity_assert_one_combo(list(
    c(trunc_rates_slot, trunc_irr_slot),
    c(trunc_rd_slot, trunc_irr_slot),
    c(untrunc_rates_slot, untrunc_irr_slot),
    c(untrunc_rd_slot, untrunc_irr_slot)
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
  display_names <- .measurement_headers(study_level)

  # Build one row per ETT. Truncated columns come first, then untruncated.
  est <- plan$get_estimates()
  built <- .sensitivity_build_rows(
    plan,
    ett,
    est,
    c(
      trunc_irr = trunc_irr_slot,
      untrunc_irr = untrunc_irr_slot,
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
#'   ratio slot of the same side.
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
#' unusable rates or an unusable ratio is not absent, and keeps its blank
#' cells.
#'
#' @param plan A TTEPlan.
#' @param ett The reported rows of `plan$ett`.
#' @param est The `$get_estimates()` table.
#' @param slots Named character vector: `trunc_irr`, `untrunc_irr`,
#'   `trunc_rd` and `untrunc_rd`.
#' @return A list. `rows` holds one named list of cells per sheet row.
#'   `ne_left` and `ne_right` are `TRUE` where the ratio of a side is
#'   withheld. `marker_left` and `marker_right` hold the marker of the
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
    ne_left = logical(0),
    ne_right = logical(0),
    marker_left = character(0),
    marker_right = character(0),
    absent_left = logical(0),
    absent_right = logical(0),
    rd_levels = numeric(0)
  )
  for (i in seq_len(nrow(ett))) {
    eid <- ett$ett_id[i]
    untrunc_m <- .sensitivity_row_measurements(est, eid, slots[["untrunc_irr"]])
    trunc_m <- .sensitivity_row_measurements(est, eid, slots[["trunc_irr"]])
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
    out$ne_left <- c(out$ne_left, isTRUE(trunc_m$withheld))
    out$ne_right <- c(out$ne_right, isTRUE(untrunc_m$withheld))
    out$marker_left <- c(out$marker_left, attr(trunc_rd_cells, "marker"))
    out$marker_right <- c(out$marker_right, attr(untrunc_rd_cells, "marker"))
    out$absent_left <- c(
      out$absent_left,
      !any(.sensitivity_combo_rows(est, eid, slots[["trunc_irr"]]))
    )
    out$absent_right <- c(
      out$absent_right,
      !any(.sensitivity_combo_rows(est, eid, slots[["untrunc_irr"]]))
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
  # The p-value of a withheld ratio reads `NE`, as the ratio does.
  p_left <- lay$trunc_start + lay$n_meas - 1L
  p_right <- lay$untrunc_start + lay$n_meas - 1L
  .sheet_write_ne(wb, sheet_name, body_rows[built$ne_left], p_left)
  .sheet_write_ne(wb, sheet_name, body_rows[built$ne_right], p_right)
  # The risk difference per 10,000 is a number column. A withheld or
  # missing risk difference gets its marker after the write.
  rd_fmt <- openxlsx::createStyle(numFmt = .RD_SHEET_NUMFMT[[3L]])
  for (side in list(
    list(col = p_left + 1L, markers = built$marker_left),
    list(col = p_right + 1L, markers = built$marker_right)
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
  # A side with no row of its combination: its 9 measurement cells read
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
