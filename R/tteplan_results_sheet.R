# These helpers produce the single-estimand results sheet. Two of them build
# the minimum detectable effect columns it carries after the measurement
# block. Three build the risk-difference columns that follow.

#' Excel number formats for the three minimum detectable effect (MDE) columns
#' of the single-estimand results sheets. They sit between the measurement
#' block and the risk-difference block.
#'
#' The protective MDE prints four decimals below 0.01, so a small value does not
#' print as `0.00`.
#' @noRd
.MDE_SHEET_NUMFMT <- c(
  "Expected events (int), null" = "0.0",
  "MDE IRR, protective" = "[<0.01]0.0000;0.00",
  "MDE IRR, harmful" = "0.00"
)


#' Build the three MDE cells for one row of a results sheet.
#'
#' The inputs are the weighted events and person-years of both arms of the
#' row: `events_int`, `py_int`, `events_cmp` and `py_cmp`. `.tte_mde()` holds
#' the formula, which uses the pooled weighted rate of both arms. A row
#' without one of the four gives three blank cells.
#'
#' @param est_row A one-row `$get_estimates()` table, or `NULL`.
#' @param power Numeric(1), the power of the MDE.
#' @param conf_level Numeric(1), the two-sided level of the MDE.
#' @return An unnamed list of three numbers: the expected intervention events
#'   under the null, the protective MDE and the harmful MDE.
#' @noRd
.mde_sheet_cells <- function(est_row, power, conf_level) {
  if (is.null(est_row) || nrow(est_row) == 0L) {
    return(list(NA_real_, NA_real_, NA_real_))
  }
  pick <- function(nm) {
    if (!nm %in% names(est_row)) {
      return(NA_real_)
    }
    return(as.numeric(est_row[[nm]])[1])
  }
  e_int <- pick("events_int")
  py_int <- pick("py_int")
  e_cmp <- pick("events_cmp")
  py_cmp <- pick("py_cmp")
  if (!all(is.finite(c(e_int, py_int, e_cmp, py_cmp)))) {
    return(list(NA_real_, NA_real_, NA_real_))
  }
  mde <- .tte_mde(
    e_int,
    py_int,
    e_cmp,
    py_cmp,
    power = power,
    conf_level = conf_level
  )
  return(list(mde$expected_events, mde$mde_protective, mde$mde_harmful))
}

#' Excel number formats for the three NUMERIC risk-difference columns that the
#' single-estimand results sheets carry after the measurement block. The
#' interval is a fourth column and stays a display string, like the IRR
#' interval.
#'
#' The risk-difference format prints an explicit `+` on a positive value. The
#' sign is the clinical direction, so it is not decoration. `+4.88` and `-4.88`
#' are opposite results, and a reader must not have to look for a minus.
#' @noRd
.RD_SHEET_NUMFMT <- c(
  "Persons with event (int)" = "#,##0",
  "Persons with event (cmp)" = "#,##0",
  "Risk difference per 10,000" = "+0.00;-0.00;0.00"
)


#' Build the `rd_lookup` a forest figure draws its risk-difference columns
#' from, out of `$get_estimates()`.
#'
#' `.forest_rd_map()` keys the lookup on `ett_id` and reads six required
#' columns plus the two decision columns. `$get_estimates()` carries all eight
#' under the accessor's own names, so this renames rather than computes.
#' `interval_status` rides along, so a cell the minimum-events rule withheld
#' reads `NE`.
#'
#' An emulated trial gets a row when the plan stored a risk difference for that
#' estimand and weighting. Every risk-difference field `NA` means the plan
#' stored none, and the trial then gets no row and renders an empty cell.
#'
#' @param plan A TTEPlan.
#' @param rd_slot Character(1), the risk-difference slot naming the wanted
#'   combination.
#' @param keep_ett_ids Character vector of the identifiers the figure draws.
#' @return A data.table, or `NULL` when nothing was stored.
#' @noRd
.tte_rd_lookup <- function(plan, rd_slot, keep_ett_ids) {
  est <- .tte_estimates_for_slot(plan, rd_slot)
  if (nrow(est) == 0L) {
    return(NULL)
  }
  # The stored SHAPE. A risk-difference row whose values are `NA` still gets a
  # lookup entry, as it did when this read the slot directly.
  hit <- which(est$rd_stored & est$ett_id %in% keep_ett_ids)
  if (length(hit) == 0L) {
    return(NULL)
  }
  return(data.table::data.table(
    ett_id = as.character(est$ett_id[hit]),
    rd = est$rd[hit],
    rd_lo = est$rd_lo[hit],
    rd_hi = est$rd_hi[hit],
    nnt = est$nnt[hit],
    nnt_direction = est$nnt_direction[hit],
    n_persons_with_event_intervention = est$persons_event_int[hit],
    n_persons_with_event_comparator = est$persons_event_cmp[hit],
    conf_level = est$conf_level[hit],
    interval_status = est$interval_status[hit]
  ))
}


#' Build the four risk-difference cells for one row of a results sheet.
#'
#' The two counts are distinct PEOPLE who had the outcome, unweighted. They are
#' NOT the `Events (int)` / `Events (cmp)` columns in the measurement block.
#' Those are weighted sums over event ROWS, and they count one woman twice when
#' she carries the event in two of her sequential trials. The headers say which
#' is which.
#'
#' The risk difference keeps its sign and is scaled to 10,000 people, matching
#' the forest figure.
#'
#' A risk difference the minimum-events rule withheld has no number. Its
#' interval cell reads `NE`, and the list carries the attribute `withheld =
#' TRUE`, so the sheet writer puts `NE` in the risk-difference cell too. The two
#' counts stay.
#'
#' @param rd_row A one-row table carrying the `$get_estimates()` risk-difference
#'   columns (`persons_event_int`, `persons_event_cmp`, `rd`, `rd_lo`,
#'   `rd_hi` and `interval_status`), or NULL.
#' @return An unnamed list of four cells: two counts, the risk difference, and
#'   its interval as a display string.
#' @noRd
.rd_sheet_cells <- function(rd_row) {
  if (is.null(rd_row) || nrow(rd_row) == 0L) {
    return(list(NA_real_, NA_real_, NA_real_, NA_character_))
  }
  per <- 10000
  pick <- function(nm) as.numeric(rd_row[[nm]])[1]
  if (.tte_horizon_withheld(rd_row[["interval_status"]])[1L] %in% TRUE) {
    cells <- list(
      pick("persons_event_int"),
      pick("persons_event_cmp"),
      NA_real_,
      "NE"
    )
    attr(cells, "withheld") <- TRUE
    return(cells)
  }
  rd <- pick("rd")
  lo <- pick("rd_lo")
  hi <- pick("rd_hi")
  return(list(
    pick("persons_event_int"),
    pick("persons_event_cmp"),
    if (is.finite(rd)) rd * per else NA_real_,
    if (is.finite(lo) && is.finite(hi)) {
      sprintf("%+.2f to %+.2f", lo * per, hi * per)
    } else {
      NA_character_
    }
  ))
}


#' The minimum-events rule of a plan, as TARGET prose
#'
#' Item 6h of the TARGET checklist states the rule from
#' `spec$min_expected_events_per_arm_per_year`.
#' The checklist calls `.tte_assert_horizon_rule_current()` first, so every
#' stored result was judged with this value.
#'
#' When the spec exempts an enrollment, the withholding sentence carries
#' ", except in an exempt comparison,". The sentence of
#' `.tte_exempt_rule_sentence()` then names the exempt enrollments. It
#' follows the subgroup sentence, so "Its" in that sentence still refers to
#' the estimand. With a threshold of 0 the sentence ends the text.
#'
#' The text states the rule for a horizon that was not a whole number of
#' years. Without an exempt enrollment, the text is the text of
#' swereg 27.3.0. Only the sentence on the partial last year differs.
#'
#' @param spec `plan$spec`. It MUST carry
#'   `min_expected_events_per_arm_per_year`.
#' @return A character(1) of whole sentences, separated by spaces. With
#'   `min_expected_events_per_arm_per_year` 0, one sentence says that the rule
#'   withheld no estimate.
#' @noRd
.plan_horizon_rule_text <- function(spec) {
  .tte_assert_horizon_rule_present(spec, "print_target_checklist()")
  value <- as.numeric(spec[["min_expected_events_per_arm_per_year"]])
  k <- format(value, trim = TRUE, scientific = FALSE)
  first <- paste0(
    "A prespecified reporting rule, the minimum-events rule, required at ",
    "least ",
    k,
    " expected events per arm in each year of follow-up"
  )
  null_def <- paste0(
    "The expected events of an arm in a year were computed under the null: ",
    "its weighted person-time multiplied by the pooled weighted event rate ",
    "of both arms."
  )
  exempt <- .tte_exempt_rule_sentence(spec)
  if (value == 0) {
    return(paste0(
      first,
      ", so it withheld no estimate. ",
      null_def,
      if (!is.null(exempt)) paste0(" ", exempt)
    ))
  }
  return(paste0(
    first,
    ". ",
    "Follow-up was cut into years of ",
    .HORIZON_WINDOW_WEEKS,
    " weeks from time zero. If a horizon was not a whole number of years, ",
    "its estimate was reported when the estimate at the next whole year ",
    "passed the rule. ",
    null_def,
    " ",
    "When any year failed the rule, ",
    if (!is.null(exempt)) "except in an exempt comparison, ",
    "the incidence rate ratio, risk ",
    "difference and number needed to treat of that estimand were not ",
    "reported. ",
    if (length(spec$subgroups %||% list()) > 0L) {
      paste0(
        "Its subgroup rate ratios and interaction tests were withheld too. ",
        "A subgroup rate ratio was also withheld when its own subgroup level ",
        "failed the rule. ",
        "The interaction test of a subgroup was withheld when any of its ",
        "levels failed. "
      )
    },
    if (!is.null(exempt)) paste0(exempt, " "),
    "Events, person-time and rates were still reported. ",
    "Which years passed depended on the observed events, through the pooled ",
    "rate. ",
    "The rule was a reporting rule and did not guarantee precision or ",
    "coverage."
  ))
}


#' Pick the accessor row that carries the risk difference of one ETT.
#'
#' The results sheets and the Summary sheet both call this, so they agree on
#' which row a risk difference comes from.
#'
#' @param est A `$get_estimates()` table.
#' @param hit Integer vector, the rows of `est` for one ETT and one estimand
#'   and weighting combination.
#' @param rd_slot Character(1) or NULL, the risk-difference slot. `NULL`
#'   means the caller asked for no risk difference.
#' @return A one-row table, or `NULL` when there is no stored risk difference.
#' @noRd
.results_rd_row <- function(est, hit, rd_slot) {
  if (
    is.null(rd_slot) ||
      length(hit) == 0L ||
      !isTRUE(est$rd_stored[hit[1L]])
  ) {
    return(NULL)
  }
  return(est[hit[1L]])
}


#' Decide whether a results sheet carries the risk-difference columns.
#'
#' The sheet carries them when at least one of its rows has a finite risk
#' difference, or a risk difference the minimum-events rule withheld. The
#' Summary sheet applies the same rule, so it shows a risk difference only when
#' the results sheet shows one.
#'
#' @param rd_cells A list with one element per sheet row, each the output of
#'   `.rd_sheet_cells()`.
#' @return Logical(1).
#' @noRd
.results_has_rd <- function(rd_cells) {
  return(any(vapply(
    rd_cells,
    function(cells) {
      return(is.finite(cells[[3]]) || isTRUE(attr(cells, "withheld")))
    },
    logical(1)
  )))
}


#' Resolve the confidence level the risk-difference interval header states.
#'
#' One header covers the whole column, so every interval under it must have
#' been computed at one level. This keeps the contract `.forest_rd_conf_level()`
#' sets for the figure: refuse rather than print a level the numbers do not
#' have.
#'
#' @param levels Numeric vector of per-row confidence levels, `NA` allowed.
#' @return A character(1) percentage with no percent sign. Falls back to `"95"`
#'   when no row recorded a level.
#' @noRd
.rd_sheet_conf_pct <- function(levels) {
  seen <- unique(as.numeric(levels))
  seen <- seen[!is.na(seen)]
  if (length(seen) == 0L) {
    return(.ff_conf_pct(0.95))
  }
  if (length(seen) > 1L) {
    stop(
      "the risk differences on this sheet mix confidence levels (",
      paste(seen, collapse = ", "),
      "); one column cannot carry two.",
      call. = FALSE
    )
  }
  return(.ff_conf_pct(seen))
}


#' Stop when the slots of a results sheet name different combinations
#'
#' @param rates_slot,irr_slot Character(1), the slots of the sheet.
#' @param rd_slot Character(1) or `NULL`, the risk-difference slot.
#' @return `NULL`, invisibly.
#' @noRd
.results_assert_one_combo <- function(rates_slot, irr_slot, rd_slot) {
  if (!identical(.tte_slot_combo(rates_slot), .tte_slot_combo(irr_slot))) {
    stop(
      "'",
      rates_slot,
      "' and '",
      irr_slot,
      "' name different estimand and weighting combinations",
      call. = FALSE
    )
  }
  # The risk difference belongs to the SAME combination as the rates and the
  # ratio, so `$get_estimates()` already carries it on the same row.
  if (
    !is.null(rd_slot) &&
      !identical(.tte_slot_combo(rd_slot), .tte_slot_combo(irr_slot))
  ) {
    stop(
      "'",
      rd_slot,
      "' and '",
      irr_slot,
      "' name different estimand and weighting combinations",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}


#' The five identifier cells of one row of a results sheet
#'
#' @param plan A TTEPlan.
#' @param ett The reported rows of `plan$ett`.
#' @param i Integer(1), the row of `ett`.
#' @return A named list of five cells.
#' @noRd
.results_id_cols <- function(plan, ett, i) {
  enr_id <- ett$enrollment_id[i]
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
    Enrollment = .enrollment_label(plan, enr_id),
    Intervention = intervention_name,
    Comparator = comparator_name,
    Outcome = ett$outcome_name[i],
    `Follow-up (weeks)` = as.integer(ett$follow_up[i])
  ))
}


#' Build the rows of a results sheet, without the risk-difference cells
#'
#' @param plan A TTEPlan.
#' @param ett The reported rows of `plan$ett`.
#' @param est The `$get_estimates()` table.
#' @param combo The estimand and weighting of the sheet, from
#'   `.tte_slot_combo()`.
#' @param irr_slot Character(1), the ratio slot.
#' @param rd_slot Character(1) or `NULL`, the risk-difference slot.
#' @param power Numeric(1), the power of the MDE.
#' @param mde_conf_level Numeric(1), the two-sided level of the MDE.
#' @return A list. `rows` holds one named list of cells per sheet row.
#'   `rd_cells` holds the risk-difference cells of each row, and `ne_irr` is
#'   `TRUE` where the ratio of the row is withheld. `rd_levels` holds the
#'   confidence level of each stored risk difference.
#' @noRd
.results_build_rows <- function(
  plan,
  ett,
  est,
  combo,
  irr_slot,
  rd_slot,
  power,
  mde_conf_level
) {
  mde_names <- names(.MDE_SHEET_NUMFMT)
  rd_cells <- list()
  rd_levels <- numeric(0)
  rows <- list()
  ne_irr <- logical(0)
  for (i in seq_len(nrow(ett))) {
    eid <- ett$ett_id[i]
    m <- .sensitivity_row_measurements(est, eid, irr_slot)
    hit <- which(
      est$ett_id == eid &
        est$estimand == combo[["estimand"]] &
        est$weights == combo[["weights"]]
    )
    rd_row <- .results_rd_row(est, hit, rd_slot)
    # A row with no usable rates or ratio still shows a stored risk
    # difference. Its rate and ratio cells are then empty, as for a missing
    # ratio.
    if (is.null(m) && is.null(rd_row)) {
      next
    }
    rd_cells[[length(rd_cells) + 1L]] <- .rd_sheet_cells(rd_row)
    if (!is.null(rd_row)) {
      rd_levels <- c(rd_levels, as.numeric(rd_row[["conf_level"]])[1])
    }
    id_cols <- .results_id_cols(plan, ett, i)
    mde_cells <- .mde_sheet_cells(
      if (length(hit) == 0L) NULL else est[hit[1L]],
      power = power,
      conf_level = mde_conf_level
    )
    rows[[length(rows) + 1L]] <- c(
      id_cols,
      .sensitivity_row_fmt(m, ""),
      setNames(mde_cells, mde_names)
    )
    ne_irr <- c(ne_irr, isTRUE(m$withheld))
  }
  return(list(
    rows = rows,
    rd_cells = rd_cells,
    rd_levels = rd_levels,
    ne_irr = ne_irr
  ))
}


#' Report a results sheet that omits the risk-difference columns
#'
#' @param rd_slot Character(1) or `NULL`, the risk-difference slot.
#' @param rd_cells A list of risk-difference cells, one element per sheet row.
#' @return `NULL`, invisibly.
#' @noRd
.results_note_no_rd <- function(rd_slot, rd_cells) {
  # A caller that named an `rd_slot` asked for the risk difference and got
  # nothing. $s3_analyze() writes that slot for every ETT, so a cold cache
  # now means s3 has not run against this plan, or every ETT failed. Say so.
  # Dropping four columns in silence is how a stale results file stays
  # invisible: the sheet still looks complete.
  if (!is.null(rd_slot) && length(rd_cells) > 0L) {
    message(
      "No cached risk difference for '",
      rd_slot,
      "', so this sheet omits ",
      "the risk-difference columns. Run $s3_analyze() before ",
      "$export_tables()."
    )
  }
  return(invisible(NULL))
}


#' Write and style the header row of a results sheet
#'
#' @param wb The workbook.
#' @param sheet_name Character(1).
#' @param header_row Character, one header per column.
#' @param col_header_row Integer(1), the sheet row.
#' @return `NULL`, invisibly.
#' @noRd
.results_write_header <- function(wb, sheet_name, header_row, col_header_row) {
  for (k in seq_along(header_row)) {
    openxlsx::writeData(
      wb,
      sheet_name,
      header_row[k],
      startCol = k,
      startRow = col_header_row
    )
  }
  openxlsx::addStyle(
    wb,
    sheet_name,
    style = openxlsx::createStyle(
      textDecoration = "bold",
      fgFill = "#EFEFEF",
      border = "bottom"
    ),
    rows = col_header_row,
    cols = seq_along(header_row),
    gridExpand = TRUE
  )
  return(invisible(NULL))
}


#' Format the risk-difference columns of a results sheet
#'
#' @param wb The workbook.
#' @param sheet_name Character(1).
#' @param rd_cells A list of risk-difference cells, one element per sheet row.
#' @param data_rows Integer, the sheet rows of the data.
#' @param rd_start Integer(1), the first risk-difference column.
#' @return `NULL`, invisibly.
#' @noRd
.results_format_rd <- function(wb, sheet_name, rd_cells, data_rows, rd_start) {
  for (j in seq_along(.RD_SHEET_NUMFMT)) {
    openxlsx::addStyle(
      wb,
      sheet_name,
      style = openxlsx::createStyle(numFmt = .RD_SHEET_NUMFMT[[j]]),
      rows = data_rows,
      cols = rd_start + j - 1L,
      gridExpand = TRUE,
      stack = TRUE
    )
  }
  # A withheld risk difference reads `NE`. Its interval cell already does.
  # A risk difference with a point and no interval, as where an arm has no
  # event, reads `NE` in both cells, as on the forest figure.
  ne_rd <- vapply(
    rd_cells,
    function(cells) isTRUE(attr(cells, "withheld")),
    logical(1)
  )
  no_ci <- vapply(
    rd_cells,
    function(cells) is.finite(cells[[3]]) && is.na(cells[[4]]),
    logical(1)
  )
  ne_rows <- data_rows[ne_rd | no_ci]
  .sheet_write_ne(wb, sheet_name, ne_rows, rd_start + 2L)
  .sheet_write_ne(
    wb,
    sheet_name,
    data_rows[no_ci],
    rd_start + 3L
  )
  return(invisible(NULL))
}


#' Write a single-estimand results sheet: one row per ETT with the 5 identifier
#' columns and one measurement block (events / PY / rate per arm + IRR + IRR
#' interval + p-value). Numbers are real (Excel numFmt via
#' `.apply_measurement_numfmt()`); the IRR and its interval are display strings.
#' Used for "PP results" and "ITT results". An ETT gets a row when it has
#' usable rates and a usable ratio, or a stored risk difference. A row with a
#' risk difference and no usable ratio has empty rate and ratio cells.
#'
#' The IRR interval header and the risk-difference interval header state the
#' study level `.s3_conf_level()`.
#'
#' `rd_slot` names the per-ETT list element holding the risk-difference row
#' (`"rd_pp_trunc"` or `"rd_itt"`, written by `$s3_analyze()` for every ETT).
#' When at least one ETT carries one, four more columns follow the MDE block.
#' Those are the per-arm distinct-person event counts, the signed risk
#' difference per 10,000 people, and its interval. When no ETT carries one, the
#' four columns are left out rather than heading a block of empty cells.
#'
#' Three MDE columns always follow the measurement block. They hold the
#' expected intervention events under the null and the protective and harmful
#' MDE from `.tte_mde()`, at `power` and at the study confidence level.
#' @noRd
.write_results_single <- function(
  wb,
  sheet_name,
  plan,
  rates_slot,
  irr_slot,
  rd_slot = NULL,
  title = NULL,
  power = 0.8
) {
  openxlsx::addWorksheet(wb, sheet_name)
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

  .results_assert_one_combo(rates_slot, irr_slot, rd_slot)

  est <- plan$get_estimates()
  combo <- .tte_slot_combo(irr_slot)
  mde_conf_level <- .s3_conf_level(plan$spec)
  display_names <- .measurement_headers(mde_conf_level)
  mde_names <- names(.MDE_SHEET_NUMFMT)
  rd_names <- names(.RD_SHEET_NUMFMT)
  built <- .results_build_rows(
    plan,
    ett,
    est,
    combo,
    irr_slot,
    rd_slot,
    power,
    mde_conf_level
  )
  rows <- built$rows
  rd_cells <- built$rd_cells

  if (length(rows) == 0L) {
    openxlsx::writeData(wb, sheet_name, "No valid results.", startRow = row_ptr)
    return(invisible(NULL))
  }

  # The four risk-difference columns are composed only when something populated
  # them. A header over a block of empty cells claims a quantity that was never
  # computed, and computing it costs minutes per ETT, so most exports have none.
  has_rd <- .results_has_rd(rd_cells)
  if (has_rd) {
    rd_headers <- c(
      rd_names,
      paste0("Risk difference ", .rd_sheet_conf_pct(built$rd_levels), "% CI")
    )
    for (k in seq_along(rows)) {
      rows[[k]] <- c(rows[[k]], setNames(rd_cells[[k]], rd_headers))
    }
  } else {
    .results_note_no_rd(rd_slot, rd_cells)
    rd_headers <- character(0)
  }

  dt <- data.table::rbindlist(rows, use.names = TRUE, fill = TRUE)
  n_id <- 5L
  col_header_row <- row_ptr
  data_start_row <- row_ptr + 1L

  id_names <- c(
    "Enrollment",
    "Intervention",
    "Comparator",
    "Outcome",
    "Follow-up (weeks)"
  )
  header_row <- c(id_names, display_names, mde_names, rd_headers)
  .results_write_header(wb, sheet_name, header_row, col_header_row)

  openxlsx::writeData(
    wb,
    sheet_name,
    dt,
    startRow = data_start_row,
    colNames = FALSE
  )
  data_end_row <- data_start_row + nrow(dt) - 1L
  .apply_measurement_numfmt(
    wb,
    sheet_name,
    n_id + 1L,
    data_start_row:data_end_row
  )
  # The p-value of a withheld ratio reads `NE`, as the ratio does.
  .sheet_write_ne(
    wb,
    sheet_name,
    (data_start_row:data_end_row)[built$ne_irr],
    n_id + length(display_names)
  )
  mde_start <- n_id + length(display_names) + 1L
  for (j in seq_along(.MDE_SHEET_NUMFMT)) {
    openxlsx::addStyle(
      wb,
      sheet_name,
      style = openxlsx::createStyle(numFmt = .MDE_SHEET_NUMFMT[[j]]),
      rows = data_start_row:data_end_row,
      cols = mde_start + j - 1L,
      gridExpand = TRUE,
      stack = TRUE
    )
  }
  if (has_rd) {
    .results_format_rd(
      wb,
      sheet_name,
      rd_cells,
      data_start_row:data_end_row,
      mde_start + length(mde_names)
    )
  }

  openxlsx::setColWidths(
    wb,
    sheet_name,
    cols = seq_along(header_row),
    widths = c(
      30,
      20,
      20,
      30,
      12,
      rep(14, length(display_names)),
      rep(18, length(mde_names)),
      rep(24, length(rd_headers))
    )
  )
  openxlsx::freezePane(
    wb,
    sheet_name,
    firstActiveRow = data_start_row,
    firstActiveCol = n_id + 1L
  )
  return(invisible(NULL))
}
