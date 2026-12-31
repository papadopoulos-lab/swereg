.workbook_specification <- function(wb, plan, protocol) {
  sheet <- "Specification"
  .write_protocol_table(wb, sheet, plan, protocol)
  start <- 5L + length(.tte_protocol_components())
  start <- .workbook_section(
    wb,
    sheet,
    start,
    "Treatment definitions",
    .build_treatment_legend(plan)
  )
  start <- .workbook_section(
    wb,
    sheet,
    start,
    "Enrollments",
    .enrollment_overview(plan)
  )
  .workbook_section(wb, sheet, start, "Emulated trials", .ett_overview(plan))
  openxlsx::setColWidths(wb, sheet, 4:8, 32)
  return(invisible(NULL))
}

.workbook_flow <- function(wb, plan, ids) {
  sheet <- "Flow"
  openxlsx::addWorksheet(wb, sheet)
  d <- data.table::rbindlist(
    lapply(ids, function(eid) {
      return(.workbook_flow_rows(plan, eid))
    }),
    use.names = TRUE,
    fill = TRUE
  )
  cols <- c(
    "enrollment_id",
    "step",
    "kind",
    "n_persons",
    "n_person_trials",
    "change_persons",
    "change_person_trials",
    "change_kind",
    "n_intervention",
    "n_comparator",
    "step_label",
    "change_intervention",
    "change_comparator"
  )
  for (nm in setdiff(cols, names(d))) {
    data.table::set(d, j = nm, value = NA)
  }
  data.table::setcolorder(d, cols)
  openxlsx::writeData(wb, sheet, "Attrition and enrollment by comparison")
  openxlsx::writeData(
    wb,
    sheet,
    "Persons are distinct individuals. The arm counts and changes count person-trials.",
    startRow = 2L
  )
  openxlsx::writeData(
    wb,
    sheet,
    d,
    startRow = 3L,
    withFilter = TRUE,
    headerStyle = .workbook_header()
  )
  openxlsx::setColWidths(wb, sheet, seq_along(d), 24)
  openxlsx::setColWidths(wb, sheet, c(2L, 11L), c(44, 80))
  openxlsx::addStyle(
    wb,
    sheet,
    openxlsx::createStyle(numFmt = "#,##0"),
    rows = 3L + seq_len(nrow(d)),
    cols = c(4:7, 9:10, 12:13),
    gridExpand = TRUE
  )
  openxlsx::freezePane(wb, sheet, firstActiveRow = 4L)
  return(invisible(NULL))
}

.workbook_baseline <- function(wb, plan, eid) {
  weighted <- .plan_export_tables_table1_panel(plan, eid)
  base <- .tte_sparse_drop_baseline_rows(plan$get_baselines(), plan)
  before <- .baseline_panel(
    base,
    eid,
    "imputed",
    "none",
    "supplementary",
    .baseline_arm_labels(base, eid)
  )
  sheet <- "Table 1"
  .write_tableone_sheet(
    wb,
    sheet,
    weighted,
    title = paste0(
      "Enrollment ",
      eid,
      " (",
      .enrollment_label(plan, eid),
      ") after weighting with truncated treatment weights"
    )
  )
  if (is.null(before)) {
    before <- weighted[0L]
  }
  note <- .tte_ccw_table1_note(plan$spec, eid)
  if (!is.null(note)) {
    openxlsx::writeData(wb, sheet, note, startRow = 2L)
  }
  start <- .workbook_section(
    wb,
    sheet,
    nrow(weighted) + 5L,
    "Before weighting, after imputation",
    before,
    "No unweighted panel was stored."
  )
  return(.workbook_baseline_note(wb, sheet, plan, start))
}

.workbook_baseline_note <- function(wb, sheet, plan, start) {
  note <- .tte_sparse_table1_footnote(plan)
  if (!is.null(note)) {
    openxlsx::writeData(
      wb,
      sheet,
      paste(note, "The sheet is in feasibility.xlsx."),
      startRow = start
    )
  }
  return(invisible(NULL))
}
