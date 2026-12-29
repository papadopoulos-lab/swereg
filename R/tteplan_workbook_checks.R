.workbook_checks <- function(wb, plan, ids) {
  sheet <- "Data checks"
  openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(
    wb,
    sheet,
    paste0(
      "Follow-up values carry forward from the last observed value in the ",
      "person-trial. An entry value with no observation is imputed by the ",
      "plan's impute_fn, and the default is a single hot-deck draw."
    )
  )
  fills <- .tteplan_fill_summary(plan)
  if (!nrow(fills)) {
    fills <- data.frame(
      enrollment_id = character(),
      confounder = character(),
      rows_n = integer(),
      rows_filled_n = integer(),
      trials_n = integer(),
      trials_filled_n = integer(),
      trials_entry_imputed_n = integer(),
      rows_from_imputed_entry_n = integer()
    )
  }
  start <- .workbook_section(
    wb,
    sheet,
    2L,
    "Follow-up missing data",
    fills,
    "No follow-up fill summary was stored."
  )
  skips <- .plan_computing_versions(plan, skipped = TRUE)
  skipped <- data.frame(
    ID = rep(names(skips), lengths(skips)),
    Slot = unlist(lapply(skips, names), use.names = FALSE) %||% character(),
    Reason = unlist(skips, use.names = FALSE) %||% character()
  )
  start <- .workbook_section(
    wb,
    sheet,
    start,
    "Skipped analyses",
    skipped,
    "No skipped analyses recorded."
  )
  openxlsx::setColWidths(wb, sheet, 1:8, c(30, 32, 55, rep(32, 5)))
  for (eid in ids) {
    start <- .write_combined_baseline(wb, sheet, plan, eid, start)
  }
  return(.workbook_baseline_note(wb, sheet, plan, start))
}
