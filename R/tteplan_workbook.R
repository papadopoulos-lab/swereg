# The results workbook has one location for each kind of information.
.plan_workbook <- function(plan, path, table1_enrollment, protocol_ett_id) {
  wb <- openxlsx::createWorkbook()
  ids <- unique(.plan_ett_reported(plan)$enrollment_id)
  .write_provenance(wb, plan)
  .workbook_specification(wb, plan, protocol_ett_id)
  .workbook_flow(wb, plan, ids)
  .workbook_ccw_flow(wb, plan)
  .workbook_baseline(wb, plan, table1_enrollment)
  .workbook_results(wb, .tte_sequential_part(plan))
  .workbook_ccw_results(wb, plan)
  .workbook_checks(wb, plan, ids)
  .workbook_overview(wb, plan, ids, path, protocol_ett_id, table1_enrollment)
  return(wb)
}

.workbook_header <- function() {
  return(openxlsx::createStyle(
    textDecoration = "bold",
    fgFill = "#E0EAF2",
    border = "bottom",
    wrapText = TRUE
  ))
}

# A section returns the start of the next section, including space for a
# missing-data explanation when there is no body.
.workbook_section <- function(wb, sheet, start, title, d, empty = NULL) {
  openxlsx::writeData(wb, sheet, title, startRow = start)
  openxlsx::addStyle(
    wb,
    sheet,
    openxlsx::createStyle(textDecoration = "bold"),
    rows = start,
    cols = 1L
  )
  openxlsx::writeData(
    wb,
    sheet,
    d,
    startRow = start + 1L,
    headerStyle = .workbook_header()
  )
  if (nrow(d) == 0L) {
    openxlsx::writeData(wb, sheet, empty, startRow = start + 2L)
  }
  return(start + max(1L, nrow(d)) + 3L)
}

.workbook_overview <- function(wb, plan, ids, path, protocol, enrollment) {
  descriptions <- c(
    Overview = "Settings, versions and figure files",
    Specification = paste("Protocol for", protocol, "and the trial grid"),
    Flow = "Persons and person-trials by comparison",
    `Table 1` = paste("Before and after weighting for enrollment", enrollment),
    Results = "Per-protocol (PP) and intention-to-treat (ITT) estimates",
    Subgroups = "Subgroup estimates and effect modification",
    Sensitivity = "PP and ITT estimates with untruncated weights",
    `Data checks` = "Missing data, skipped analyses and baseline diagnostics"
  )
  # In the order of the workbook, without a sheet that the plan does not need.
  descriptions <- c(descriptions, .TTE_CCW_SHEETS)[names(wb)]
  toc <- data.frame(
    Sheet = seq_along(descriptions),
    Name = names(descriptions),
    Description = unname(descriptions)
  )
  openxlsx::writeData(
    wb,
    "Overview",
    toc,
    startCol = 4L,
    headerStyle = .workbook_header()
  )

  dir <- dirname(path)
  root <- tools::file_path_sans_ext(basename(path))
  # A re-export must remove the old single-file pair.
  unlink(file.path(dir, paste0(root, "_love_plot.", c("png", "pdf"))))
  .tte_unlink_cased(ids, dir, paste0(root, c("_consort_", "_love_plot_")))
  baselines <- plan$get_baselines()
  figures <- data.table::rbindlist(lapply(ids, function(eid) {
    return(.workbook_figures(plan, eid, baselines, dir, root))
  }))
  openxlsx::writeData(
    wb,
    "Overview",
    figures,
    startRow = nrow(toc) + 4L,
    startCol = 4L,
    headerStyle = .workbook_header()
  )
  openxlsx::setColWidths(
    wb,
    "Overview",
    cols = 4:8,
    widths = c(15, 22, 62, 42, 42)
  )
  return(invisible(NULL))
}

# An enrollment id in a file name. `writeit` refuses capital letters there.
.tte_file_id <- function(eid) {
  return(tolower(eid))
}

# Remove the figures that swereg 27.3.53 and earlier wrote under an id with
# capital letters. Two ids MUST NOT share a file.
.tte_unlink_cased <- function(ids, dir, stems) {
  if (anyDuplicated(.tte_file_id(ids))) {
    stop(
      "Two enrollment ids differ in capital letters only: ",
      paste(ids[duplicated(.tte_file_id(ids))], collapse = ", "),
      ". Their figures would have one file name.",
      call. = FALSE
    )
  }
  cased <- ids[ids != .tte_file_id(ids)]
  old <- as.vector(outer(stems, cased, paste0))
  unlink(file.path(
    dir,
    c(
      paste0(old, ".png", recycle0 = TRUE),
      paste0(old, ".pdf", recycle0 = TRUE)
    )
  ))
  return(invisible(NULL))
}

.workbook_figures <- function(plan, eid, baselines, dir, root) {
  label <- .enrollment_label(plan, eid)
  ec <- .plan_cohort_counts(plan, eid)
  consort <- paste0(root, "_consort_", .tte_file_id(eid))
  love <- paste0(root, "_love_plot_", .tte_file_id(eid))
  flow <- if (!is.null(ec$attrition)) {
    .render_consort_sidecars(plan, ec, eid, label, dir, consort)
  }
  balance <- .write_love_plot(
    t1_unweighted = .plan_export_tables_love_rows(baselines, eid, "none"),
    t1_weighted = .plan_export_tables_love_rows(baselines, eid, "ipw_trunc"),
    img_dir = dir,
    img_basename = love,
    labels = .tte_confounder_labels(plan$spec)
  )
  record <- function(figure, paths, stem, missing) {
    if (is.null(paths)) {
      unlink(file.path(dir, paste0(stem, c(".png", ".pdf"))))
    }
    return(data.table::data.table(
      Enrollment = eid,
      Figure = figure,
      Description = if (is.null(paths)) {
        missing
      } else if (figure == "Love plot") {
        paste(
          label,
          "before and after weighting with the truncated treatment weights"
        )
      } else {
        label
      },
      PNG = basename(paths$png %||% NA_character_),
      PDF = basename(paths$pdf %||% NA_character_)
    ))
  }
  return(rbind(
    record(
      "CONSORT",
      flow,
      consort,
      "No complete cohort flow or diagram available."
    ),
    record(
      "Love plot",
      balance,
      love,
      "No numeric SMDs stored. Re-run s3 ($s3_analyze())."
    )
  ))
}
