# The sheets of clone-censor-weight in tables.xlsx and feasibility.xlsx. A plan
# without the design has none of them.

# The sheets of tables.xlsx, with their text in the Overview sheet.
.TTE_CCW_SHEETS <- c(
  `Flow by arm` = "Clone-censor-weight: why person-trials leave each arm",
  `Results by arm` = "Clone-censor-weight: the risk in each arm and the contrasts"
)

.TTE_CCW_CLONE_NOTE <- paste(
  "A person who starts treatment has one clone in each arm with a minimum.",
  "Do not add the rows of these arms."
)

# A sheet with a title, a note and one table. It returns the row of the headings.
.workbook_ccw_sheet <- function(wb, sheet, title, note, d, widths) {
  openxlsx::addWorksheet(wb, sheet)
  openxlsx::writeData(wb, sheet, title)
  openxlsx::addStyle(
    wb,
    sheet,
    openxlsx::createStyle(textDecoration = "bold", fontSize = 12),
    rows = 1L,
    cols = 1L
  )
  openxlsx::writeData(wb, sheet, note, startRow = 2L)
  openxlsx::writeData(
    wb,
    sheet,
    d,
    startRow = 4L,
    withFilter = TRUE,
    headerStyle = .workbook_header()
  )
  openxlsx::setColWidths(wb, sheet, seq_along(d), widths)
  openxlsx::freezePane(wb, sheet, firstActiveRow = 5L)
  return(4L)
}

#' Write the sheet with the reasons to leave each arm
#' @noRd
.workbook_ccw_flow <- function(wb, plan) {
  x <- .acc_ccw_leaving(plan)
  if (is.null(x)) {
    return(invisible(NULL))
  }
  reasons <- names(.TTE_CCW_REASONS)
  d <- data.table::data.table(
    ETT = x$ett_id,
    Enrollment = vapply(
      x$enrollment_id,
      function(id) return(.enrollment_label(plan, id)),
      ""
    ),
    Outcome = x$outcome_name,
    `Follow-up (weeks)` = x$follow_up,
    `Entry periods` = unname(.TTE_CCW_ANALYSES[x$analysis]),
    Arm = x$arm_name,
    Persons = as.numeric(x$persons),
    `Person-trials` = as.numeric(x$trials),
    x[, reasons, with = FALSE]
  )
  data.table::setnames(d, reasons, unname(.TTE_CCW_REASONS))
  start <- .workbook_ccw_sheet(
    wb,
    "Flow by arm",
    "Why person-trials leave each arm",
    paste(
      .TTE_CCW_CLONE_NOTE,
      "The reasons count person-trials, and add up to the column Person-trials."
    ),
    d,
    c(11, 34, 22, 12, 34, 28, rep(14, 9L))
  )
  openxlsx::addStyle(
    wb,
    "Flow by arm",
    openxlsx::createStyle(numFmt = "#,##0"),
    rows = start + seq_len(nrow(d)),
    cols = 7:15,
    gridExpand = TRUE
  )
  return(invisible(NULL))
}

#' Write the sheet with the risk in each arm and the contrasts
#' @noRd
.workbook_ccw_results <- function(wb, plan) {
  est <- plan$get_estimates()
  if (!"analysis" %in% names(est)) {
    return(invisible(NULL))
  }
  own <- which(!is.na(est$analysis))
  d <- est[own]
  per <- function(x) return(10000 * x)
  cells <- data.frame(
    ETT = d$ett_id,
    Enrollment = d$enrollment_name,
    Outcome = d$outcome_name,
    `Follow-up (weeks)` = d$follow_up,
    `Entry periods` = unname(.TTE_CCW_ANALYSES[d$analysis]),
    Weights = d$weights,
    `First arm` = d$intervention_name,
    `Second arm` = d$comparator_name,
    Contrast = ifelse(d$secondary, "secondary", "main"),
    `Risk per 10,000 (first)` = per(d$risk_int),
    `Risk per 10,000 (second)` = per(d$risk_cmp),
    `RD per 10,000` = per(d$rd),
    `RD lower` = per(d$rd_lo),
    `RD upper` = per(d$rd_hi),
    RR = d$rr,
    `RR lower` = d$rr_lo,
    `RR upper` = d$rr_hi,
    `Persons with the outcome (first)` = d$persons_event_int,
    `Persons with the outcome (second)` = d$persons_event_cmp,
    `Death RD per 10,000` = per(d$rd_death),
    `Death RD lower` = per(d$rd_death_lo),
    `Death RD upper` = per(d$rd_death_hi),
    `Reportable weeks` = d$horizon_reportable_weeks,
    `Minimum-events rule` = d$horizon_status,
    `RD status` = ifelse(d$rd_stored, d$interval_status, "not computed"),
    `RR status` = d$rr_status,
    check.names = FALSE
  )
  sheet <- "Results by arm"
  start <- .workbook_ccw_sheet(
    wb,
    sheet,
    "The risk in each arm, and the contrasts",
    paste(
      "RD and RR compare the first arm with the second.",
      "NE: withheld by the minimum-events rule, or without an interval."
    ),
    cells,
    c(11, 34, 22, 12, 34, 13, 28, 28, 12, rep(13, 13L), 12, 40, 34, 34)
  )
  rows <- start + seq_len(nrow(cells))
  openxlsx::addStyle(
    wb,
    sheet,
    openxlsx::createStyle(numFmt = "+0.00;-0.00;0.00"),
    rows = rows,
    cols = c(12:14, 20:22),
    gridExpand = TRUE
  )
  openxlsx::addStyle(
    wb,
    sheet,
    openxlsx::createStyle(numFmt = "0.00"),
    rows = rows,
    cols = c(10:11, 15:17),
    gridExpand = TRUE
  )
  for (col in c(10:17, 20:22)) {
    for (row in rows[is.na(cells[[col]]) & d$rd_stored]) {
      .sheet_write_ne(wb, sheet, row, col)
    }
  }
  for (col in 20:22) {
    death <- rows[d$rd_death_status %in% .DEATH_IS_OUTCOME]
    .sheet_write_ne(wb, sheet, death, col, "-")
  }
  return(invisible(NULL))
}

.SHEET_CCW_PERSONS <- "Persons by arm"

#' The table of the persons who start, reach a minimum and remain
#'
#' @param spec The specification.
#' @param persons The list of `.tte_ccw_persons_of()`.
#' @return A list of two data.tables, `counts` and `periods`.
#' @noRd
.tte_ccw_persons_tables <- function(spec, persons) {
  counts <- lapply(names(persons), function(id) {
    arms <- .tte_ccw_arms(spec, id)
    x <- persons[[id]]$counts
    at <- match(x$arm, arms$arm)
    when <- data.table::fcase(
      x$point == "start" & arms$reference[at] , "Enter as comparators"      ,
      x$point == "start"                      , "Start treatment"           ,
      x$point == "minimum"                    , "Seen to reach the minimum" ,
      default = paste("Remain at the end of year", x$year)
    )
    return(data.table::data.table(
      Enrollment = .enrollment_label(list(spec = spec), id),
      Arm = arms$arm_name[at],
      Count = when,
      Persons = as.numeric(x$persons),
      `Person-trials` = as.numeric(x$trials),
      `Effective number of persons` = round(x$effective)
    ))
  })
  periods <- lapply(names(persons), function(id) {
    end <- persons[[id]]$periods$planned_end
    weeks <- vapply(
      Filter(
        function(f) return(.tte_follow_up_applies(f, id)),
        spec$follow_up
      ),
      function(f) return(as.numeric(f$weeks)),
      1
    )
    return(data.table::data.table(
      Enrollment = .enrollment_label(list(spec = spec), id),
      `Follow-up (weeks)` = weeks,
      `Entry periods` = length(end),
      `Entry periods that allow it` = vapply(
        weeks,
        function(w) return(sum(end >= w)),
        1L
      ),
      # s1 stops when a start is not known.
      `Persons with an unknown start` = 0
    ))
  })
  return(list(
    counts = data.table::rbindlist(counts),
    periods = data.table::rbindlist(periods)
  ))
}

# The sentences on the weights and the outcome of the effective number. They name
# the enrollments when these do not share one sentence.
.tte_ccw_effective_note <- function(spec, persons) {
  text <- vapply(
    persons,
    function(x) {
      if (x$weights != "all") {
        return(
          "The effective number uses the treatment weights only, because s2 has not run."
        )
      }
      return(paste0(
        "The effective number uses all weights, and the persons without the outcome ",
        x$outcome_name,
        "."
      ))
    },
    ""
  )
  if (length(unique(text)) == 1L) {
    return(text[[1L]])
  }
  names <- vapply(
    names(persons),
    function(id) return(.enrollment_label(list(spec = spec), id)),
    ""
  )
  return(paste0(names, ": ", text, collapse = " "))
}

#' Write the sheet of the persons in each arm
#'
#' @param wb An openxlsx workbook.
#' @param plan A `TTEPlan`.
#' @param persons The list of `.tte_ccw_persons_of()`. An empty one writes nothing.
#' @return `NULL`, invisibly.
#' @noRd
.write_ccw_persons_sheet <- function(wb, plan, persons) {
  if (length(persons) == 0L) {
    return(invisible(NULL))
  }
  tables <- .tte_ccw_persons_tables(plan$spec, persons)
  weights <- .tte_ccw_effective_note(plan$spec, persons)
  start <- .workbook_ccw_sheet(
    wb,
    .SHEET_CCW_PERSONS,
    "Persons who start, who reach each minimum, and who remain in each arm",
    paste(.TTE_CCW_CLONE_NOTE, "The counts use no outcome.", weights),
    tables$counts,
    c(40, 30, 32, 14, 16, 18)
  )
  .workbook_section(
    wb,
    .SHEET_CCW_PERSONS,
    start + nrow(tables$counts) + 2L,
    "Entry periods",
    tables$periods
  )
  return(invisible(NULL))
}
