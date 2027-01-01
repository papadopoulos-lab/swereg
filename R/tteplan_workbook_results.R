# A trial may have several intervention and comparator pairs. Keep the pair
# in the key when aligning the two estimands and the two weightings.
.workbook_estimates <- function(plan, estimates) {
  ett <- .plan_ett_reported(plan)
  keys <- c(
    "ett_id",
    "enrollment_id",
    "enrollment_name",
    "outcome_var",
    "outcome_name",
    "follow_up",
    "intervention_name",
    "comparator_name"
  )
  pairs <- unique(estimates[, keys, with = FALSE])
  missing <- setdiff(ett$ett_id, pairs$ett_id)
  if (length(missing)) {
    other <- data.table::rbindlist(lapply(missing, function(id) {
      return(data.table::as.data.table(c(
        list(ett_id = id),
        .acc_ett_labels(plan, id)
      )))
    }))
    pairs <- rbind(pairs, other[, keys, with = FALSE])
  }
  pairs <- pairs[order(match(pairs$ett_id, ett$ett_id))]
  grid <- pairs[rep(seq_len(nrow(pairs)), each = 4L)]
  grid$estimand <- rep(c("pp", "itt"), length.out = nrow(grid))
  grid$weights <- rep(
    c("truncated", "truncated", "untruncated", "untruncated"),
    nrow(pairs)
  )
  d <- estimates[grid, on = c(keys, "estimand", "weights")]
  family <- vapply(
    d$enrollment_id,
    function(id) return(.enrollment_family(plan, id)),
    character(1)
  )
  if (any(!is.na(family))) {
    d$family <- family
  }
  pp <- which(d$estimand == "pp")
  itt <- which(d$estimand == "itt")
  d$retention <- NA_character_
  d$retention[pp] <- .summary_retention(d[pp], d[itt])
  return(d)
}

.workbook_contrasts <- function(d) {
  out <- data.frame(
    ETT = d$ett_id,
    `Enrollment ID` = d$enrollment_id,
    Enrollment = d$enrollment_name,
    Outcome = d$outcome_name,
    `Outcome variable` = d$outcome_var,
    `Follow-up (weeks)` = d$follow_up,
    Estimand = toupper(d$estimand),
    Intervention = d$intervention_name,
    Comparator = d$comparator_name,
    Weights = d$weights,
    `Risk (int)` = d$risk_int,
    `Risk (cmp)` = d$risk_cmp,
    `RD per 10,000` = 10000 * d$rd,
    `RD lower` = 10000 * d$rd_lo,
    `RD upper` = 10000 * d$rd_hi,
    RR = d$rr,
    `RR lower` = d$rr_lo,
    `RR upper` = d$rr_hi,
    NNT = d$nnt,
    `NNT lower` = d$nnt_lo,
    `NNT upper` = d$nnt_hi,
    `NNT direction` = d$nnt_direction,
    `Death risk (int)` = d$risk_death_int,
    `Death risk (cmp)` = d$risk_death_cmp,
    `Death RD per 10,000` = 10000 * d$rd_death,
    `Death RD lower` = 10000 * d$rd_death_lo,
    `Death RD upper` = 10000 * d$rd_death_hi,
    `Observed events (int)` = d$events_unweighted_int,
    `Observed events (cmp)` = d$events_unweighted_cmp,
    `Persons with event (int)` = d$persons_event_int,
    `Persons with event (cmp)` = d$persons_event_cmp,
    `Observed PY (int)` = d$py_unweighted_int,
    `Observed PY (cmp)` = d$py_unweighted_cmp,
    `Weighted events (int)` = d$events_int,
    `Weighted PY (int)` = d$py_int,
    `Weighted rate/100k PY (int)` = d$rate_int,
    `Weighted events (cmp)` = d$events_cmp,
    `Weighted PY (cmp)` = d$py_cmp,
    `Weighted rate/100k PY (cmp)` = d$rate_cmp,
    `PP PY retention (int / cmp)` = d$retention,
    `Confidence level` = d$conf_level,
    `Reportable weeks` = d$horizon_reportable_weeks,
    `Horizon status` = d$horizon_status,
    `RD status` = ifelse(
      d$rd_stored %in% TRUE,
      d$interval_status,
      "not computed"
    ),
    `RR status` = d$rr_status,
    `Death RD status` = d$rd_death_status,
    `Rates status` = ifelse(d$rates_stored %in% TRUE, "stored", "not computed"),
    check.names = FALSE
  )
  if ("family" %in% names(d)) {
    out$Family <- d$family
  }
  return(out)
}

.workbook_result_sheet <- function(wb, sheet, d) {
  openxlsx::addWorksheet(wb, sheet)
  cells <- .workbook_contrasts(d)
  openxlsx::writeData(
    wb,
    sheet,
    cells,
    headerStyle = .workbook_header(),
    withFilter = TRUE
  )
  openxlsx::freezePane(wb, sheet, firstRow = TRUE, firstCol = TRUE)
  openxlsx::setColWidths(wb, sheet, seq_along(cells), widths = 18)
  openxlsx::setColWidths(wb, sheet, c(3:5, 8:9, 40L, 43:47), widths = 32)
  openxlsx::setRowHeights(wb, sheet, 1L, heights = 44)
  rows <- 1L + seq_len(nrow(d))
  if (!length(rows)) {
    openxlsx::writeData(wb, sheet, "No estimates were stored.", startRow = 2L)
    return(invisible(NULL))
  }
  openxlsx::addStyle(
    wb,
    sheet,
    openxlsx::createStyle(numFmt = "+0.00;-0.00;0.00"),
    rows = rows,
    cols = c(13:15, 25:27),
    gridExpand = TRUE
  )
  .apply_measurement_numfmt(
    wb,
    sheet,
    match("Weighted events (int)", names(cells)),
    rows
  )
  withheld <- .forest_withheld(d)
  no_interval <- is.finite(d$rd) & !(is.finite(d$rd_lo) & is.finite(d$rd_hi))
  mark <- function(hit, cols, text = "NE") {
    for (col in cols) {
      .sheet_write_ne(wb, sheet, rows[hit], col, text)
    }
    return(invisible(NULL))
  }
  mark(withheld, c(11:12, 19:22))
  mark(withheld | no_interval, 13:15)
  mark(withheld | .tte_horizon_withheld(d$rr_status), 16:18)
  mark(withheld | .tte_horizon_withheld(d$rd_death_status), 23:27)
  mark(d$rd_death_status %in% .DEATH_IS_OUTCOME, 23:27, "-")
  return(invisible(NULL))
}

.workbook_results <- function(wb, plan) {
  if (NROW(plan$ett) == 0L) {
    return(invisible(NULL))
  }
  est <- plan$get_estimates()
  .forest_rd_conf_level(est, .s3_conf_level(plan$spec))
  d <- .workbook_estimates(plan, est)
  .workbook_result_sheet(wb, "Results", d[which(d$weights == "truncated")])
  .write_effect_modification(
    wb,
    "Subgroups",
    plan,
    title = "Effect modification by subgroup"
  )
  .workbook_result_sheet(
    wb,
    "Sensitivity",
    d[which(d$weights == "untruncated")]
  )
  return(invisible(NULL))
}
