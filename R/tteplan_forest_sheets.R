#' Write the subgroup results for both estimands
#'
#' The whole comparison carries the joint test of the risk differences.
#' Each other row compares one level with the reference level.
#' @noRd
.write_effect_modification <- function(wb, sheet_name, plan, title = NULL) {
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
  # Subgroup records without arm columns describe the pair in the plan.
  # Additional pairs in a display table have no claim on those records.
  if (is.null(ett)) {
    ett <- data.table::data.table()
  }
  sg <- plan$get_subgroups()
  analysed <- .plan_analysed_ett_ids(plan)
  est <- plan$get_estimates()
  level <- .s3_conf_level(plan$spec)
  .forest_rd_conf_level(sg, level)
  .tte_main <- which(est$rd_stored & est$weights == "truncated")
  .forest_rd_conf_level(est[.tte_main], level)

  recorded <- data.table::rbindlist(lapply(ett$ett_id, function(id) {
    pair <- .acc_ett_labels(plan, id)
    return(data.table::data.table(
      ett_id = id,
      outcome_var = pair$outcome_var,
      follow_up = pair$follow_up,
      intervention_name = pair$intervention_name,
      comparator_name = pair$comparator_name
    ))
  }))
  if (nrow(recorded)) {
    est <- est[
      recorded,
      on = c(
        "ett_id",
        "outcome_var",
        "follow_up",
        "intervention_name",
        "comparator_name"
      )
    ]
  }
  collected <- .em_collect_rows(ett, analysed, sg, est, level)
  rows <- collected$rows
  ne_rows <- collected$ne_rows

  if (length(rows) == 0L) {
    openxlsx::writeData(
      wb,
      sheet_name,
      t(collected$headers),
      startRow = row_ptr,
      colNames = FALSE
    )
    openxlsx::writeData(
      wb,
      sheet_name,
      "No subgroup analyses are available for the reported trials.",
      startRow = row_ptr + 1L
    )
    return(invisible(NULL))
  }

  df <- do.call(rbind, rows)
  openxlsx::writeData(
    wb,
    sheet_name,
    df,
    startRow = row_ptr,
    headerStyle = openxlsx::createStyle(
      textDecoration = "bold",
      fgFill = "#EFEFEF",
      border = "bottom"
    )
  )
  # A withheld estimand reads `NE`. The number columns keep their numbers on
  # every other row, so the text goes in cell by cell, after the table.
  for (k in seq_along(ne_rows)) {
    for (col in ne_rows[[k]]) {
      .sheet_write_ne(wb, sheet_name, row_ptr + k, col)
    }
  }
  openxlsx::setColWidths(
    wb,
    sheet_name,
    cols = seq_len(ncol(df)),
    widths = "auto"
  )
  return(invisible(NULL))
}


#' Build the rows of the effect-modification sheet
#'
#' @param ett The reported ETT grid.
#' @param analysed Character vector, the analysed ETT ids.
#' @param sg The stored subgroup rows, from `$get_subgroups()`.
#' @param est The stored estimates, from `$get_estimates()`.
#' @param level Confidence level of the intervals.
#' @return A list: `rows`, one data frame per sheet row, and `ne_rows`, the
#'   `NE` columns of each sheet row.
#' @noRd
.em_collect_rows <- function(ett, analysed, sg, est, level = 0.95) {
  ci_hdr <- paste0(.ff_conf_pct(level), "% CI")
  headers <- c(
    "RD per 10,000",
    paste("RD", ci_hdr),
    "RR",
    paste("RR", ci_hdr),
    "joint RD statistic",
    "joint RD df",
    "joint RD p",
    "RD difference per 10,000",
    paste("RD difference", ci_hdr),
    "ratio of RRs",
    paste("ratio of RRs", ci_hdr),
    "horizon status",
    "RD status",
    "RR status",
    "joint RD status",
    "RD difference status",
    "ratio of RRs status"
  )
  ids <- c(
    "ETT",
    "Outcome",
    "Subgroup",
    "Level",
    "Enrollment ID",
    "Follow-up (weeks)",
    "Intervention",
    "Comparator",
    "Scope"
  )
  columns <- c(ids, paste("PP", headers), paste("ITT", headers))
  ne_rows <- list()
  rows <- list()
  for (i in seq_len(nrow(ett))) {
    eid <- ett$ett_id[i]
    if (!eid %in% analysed) {
      next
    }
    .tte_main <- which(
      est$ett_id == eid & est$weights == "truncated" & est$rd_stored
    )
    main <- est[.tte_main]
    for (sv in ett$subgroup_vars[[i]]) {
      .tte_levels <- which(
        sg$ett_id == eid &
          sg$subgroup_var == sv &
          sg$weights == "truncated"
      )
      sub <- sg[.tte_levels]
      levels <- c("all", unique(sub$subgroup_level))
      for (k in seq_along(levels)) {
        lvl <- levels[k]
        pp <- .em_cells(main, sub, lvl, k == 1L, "pp")
        itt <- .em_cells(main, sub, lvl, k == 1L, "itt")
        pair <- est[which(est$ett_id == eid)]
        keys <- list(
          ETT = eid,
          Outcome = ett$outcome_name[i],
          Subgroup = sv,
          Level = .tte_level_text(lvl),
          `Enrollment ID` = ett$enrollment_id[i],
          `Follow-up (weeks)` = ett$follow_up[i],
          Intervention = pair$intervention_name[1L],
          Comparator = pair$comparator_name[1L],
          Scope = if (k == 1L) "Whole comparison" else "Subgroup level"
        )
        cells <- c(
          keys,
          setNames(pp$cells, paste("PP", headers)),
          setNames(itt$cells, paste("ITT", headers))
        )
        rows[[length(rows) + 1L]] <- as.data.frame(cells, check.names = FALSE)
        ne_rows[[length(rows)]] <- length(keys) +
          c(pp$ne, length(pp$cells) + itt$ne)
      }
    }
  }
  return(list(rows = rows, ne_rows = ne_rows, headers = columns))
}


#' Read one estimand without conflating a literal "all" with the whole comparison
#' @noRd
.em_cells <- function(main, sub, lvl, whole, estimand) {
  .tte_sub <- which(sub$estimand == estimand)
  sub <- sub[.tte_sub]
  if (whole) {
    .tte_main <- which(main$estimand == estimand)
    x <- main[.tte_main]
  } else {
    .tte_hit <- which(sub$subgroup_level == lvl)
    x <- sub[.tte_hit]
  }
  rd <- .rd_sheet_cells(x)[3:4]
  rr <- .rr_sheet_cells(x)
  ne <- integer(0)
  withheld <- nrow(x) > 0L && .forest_withheld(x)
  if (withheld) {
    rd <- list(NA_real_, "Withheld (minimum-events rule)")
    ne <- c(1L, 3L)
  } else if (is.finite(rd[[1]]) && is.na(rd[[2]])) {
    rd <- list(NA_real_, "NE")
    ne <- 1L
  }
  tests <- .em_test_cells(x, sub, whole, withheld)
  status <- c(
    x$horizon_status[1L],
    x$interval_status[1L],
    x$rr_status[1L],
    if (whole) sub$em_rd_status[1L] else NA_character_,
    if (!whole) x$rd_diff_status[1L] else NA_character_,
    if (!whole) x$rr_ratio_status[1L] else NA_character_
  )
  if (whole && !nrow(sub)) {
    status[4L] <- "Subgroup estimates not computed"
  }
  return(list(
    cells = c(rd, rr, tests$cells, as.list(status)),
    ne = c(ne, 4L + tests$ne)
  ))
}


#' The joint test belongs to the whole comparison and each ratio to its level
#' @noRd
.em_test_cells <- function(x, sub, whole, withheld) {
  ne <- integer(0)
  joint <- list(NA_real_, NA_real_, NA_real_)
  difference <- list(NA_real_, NA_character_)
  ratio <- list(NA_real_, NA_character_)
  if (whole && nrow(sub)) {
    if (withheld || .tte_horizon_withheld(sub$em_rd_status[1L])) {
      ne <- 1:3
    } else {
      joint <- list(
        sub$em_rd_statistic[1L],
        sub$em_rd_df[1L],
        sub$em_rd_pvalue[1L]
      )
    }
  }
  if (!whole && nrow(x)) {
    return(.em_level_cells(x, withheld))
  }
  return(list(cells = c(joint, difference, ratio), ne = ne))
}


.em_level_cells <- function(x, withheld) {
  ne <- integer(0)
  difference <- list(NA_real_, NA_character_)
  ratio <- list(NA_real_, NA_character_)
  if (withheld || .tte_horizon_withheld(x$rd_diff_status)) {
    ne <- 4L
    difference[[2L]] <- "NE"
  } else if (identical(x$rd_diff_status, "reference level")) {
    difference[[2L]] <- "reference"
  } else {
    difference <- .rd_sheet_cells(data.frame(
      rd = x$rd_diff,
      rd_lo = x$rd_diff_lo,
      rd_hi = x$rd_diff_hi,
      interval_status = x$rd_diff_status
    ))[3:4]
  }
  if (withheld || .tte_horizon_withheld(x$rr_ratio_status)) {
    ne <- c(ne, 6L)
    ratio[[2L]] <- "NE"
  } else if (identical(x$rr_ratio_status, "reference level")) {
    ratio[[2L]] <- "reference"
  } else if (is.finite(x$rr_ratio)) {
    ratio <- list(x$rr_ratio, .ratio_sheet_ci(x$rr_ratio_lo, x$rr_ratio_hi))
  }
  return(list(
    cells = c(list(NA_real_, NA_real_, NA_real_), difference, ratio),
    ne = ne
  ))
}
