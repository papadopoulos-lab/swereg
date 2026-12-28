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
  if (is.null(ett) || nrow(ett) == 0L) {
    openxlsx::writeData(
      wb,
      sheet_name,
      "No ETTs to report.",
      startRow = row_ptr
    )
    return(invisible(NULL))
  }

  sg <- plan$get_subgroups()
  analysed <- .plan_analysed_ett_ids(plan)
  est <- plan$get_estimates()
  level <- .s3_conf_level(plan$spec)
  .tte_rd <- which(sg$measure == "rd")
  .forest_rd_conf_level(sg[.tte_rd], level)
  .tte_main <- which(est$rd_stored & est$weights == "truncated")
  .forest_rd_conf_level(est[.tte_main], level)

  collected <- .em_collect_rows(ett, analysed, sg, est, level)
  rows <- collected$rows
  ne_rows <- collected$ne_rows

  if (length(rows) == 0L) {
    openxlsx::writeData(
      wb,
      sheet_name,
      "No subgroups configured (add a top-level `subgroups:` block to the spec).",
      startRow = row_ptr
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
    "ratio of RRs",
    paste("ratio of RRs", ci_hdr)
  )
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
          sg$measure == "rd" &
          sg$weights == "truncated"
      )
      sub <- sg[.tte_levels]
      levels <- c("all", unique(sub$subgroup_level))
      for (k in seq_along(levels)) {
        lvl <- levels[k]
        pp <- .em_cells(main, sub, lvl, k == 1L, "pp")
        itt <- .em_cells(main, sub, lvl, k == 1L, "itt")
        ids <- list(
          ETT = eid,
          Outcome = ett$outcome_name[i],
          Subgroup = sv,
          Level = .tte_level_text(lvl)
        )
        cells <- c(
          ids,
          setNames(pp$cells, paste("PP", headers)),
          setNames(itt$cells, paste("ITT", headers))
        )
        rows[[length(rows) + 1L]] <- as.data.frame(cells, check.names = FALSE)
        ne_rows[[length(rows)]] <- c(4L + pp$ne, 4L + length(pp$cells) + itt$ne)
      }
    }
  }
  return(list(rows = rows, ne_rows = ne_rows))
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
  return(list(cells = c(rd, rr, tests$cells), ne = c(ne, 4L + tests$ne)))
}


#' The joint test belongs to the whole comparison and each ratio to its level
#' @noRd
.em_test_cells <- function(x, sub, whole, withheld) {
  ne <- integer(0)
  joint <- list(NA_real_, NA_real_, NA_real_)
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
    if (withheld || .tte_horizon_withheld(x$rr_ratio_status)) {
      ne <- 4L
      ratio[[2L]] <- "NE"
    } else if (identical(x$rr_ratio_status, "reference level")) {
      ratio[[2L]] <- "reference"
    } else if (is.finite(x$rr_ratio)) {
      ratio <- list(x$rr_ratio, .ratio_sheet_ci(x$rr_ratio_lo, x$rr_ratio_hi))
    }
  }
  return(list(cells = c(joint, ratio), ne = ne))
}


#' Read rate ratios only for the separate results text
#' @noRd
.em_slot_rows <- function(sg, eid, sv, want_estimand) {
  # `which()` runs OUTSIDE the data.table subset, so `want_estimand` is the
  # argument. Inside `sg[...]` it would resolve to the COLUMN of that name and
  # the filter would keep every estimand.
  if (nrow(sg) == 0L) {
    return(sg)
  }
  .tte_rows <- which(
    sg$ett_id == eid &
      sg$subgroup_var == sv &
      sg$estimand == want_estimand &
      sg$measure == "irr"
  )
  return(sg[.tte_rows])
}


#' The stored strata levels of a set of subgroup rows
#'
#' @param rows Subgroup rows of one ETT, subgroup variable and estimand.
#' @return Character vector of levels.
#' @noRd
.em_strata_levels <- function(rows) {
  # `strata_stored` is the stored SHAPE: the plan holds a stratified table for
  # this subgroup variable and estimand. A row without it is the accessor's
  # INTERACTION-ONLY row, which stands for a stored interaction test with no
  # stored stratified table, and it names no stratum.
  #
  # The test is on the shape and never on the numbers. A stored stratum whose
  # rate ratio is inestimable keeps its level, so a per-protocol level that
  # could not be computed never removes the intention-to-treat result beside
  # it.
  if (nrow(rows) == 0L) {
    return(character(0))
  }
  return(as.character(rows$subgroup_level)[which(rows$strata_stored)])
}


#' The row of one level
#'
#' The whole-cohort row is the first row, and it reads `"all"`. A subgroup can
#' have a level of that name too, and its row comes later.
#'
#' @param rows Subgroup rows of one ETT, subgroup variable and estimand.
#' @param lvl Character(1), the level.
#' @param whole Logical(1), whether the whole-cohort row is wanted. It is read
#'   for the level `"all"` only.
#' @return Integer, the matching rows.
#' @noRd
.em_hit <- function(rows, lvl, whole) {
  hit <- which(as.character(rows$subgroup_level) == lvl)
  if (identical(lvl, "all")) {
    hit <- if (whole) hit[hit == 1L] else hit[hit > 1L]
  }
  return(hit)
}


#' Whether the rule withheld one row of one estimand
#'
#' The decision of the rule for one row and one estimand, from that row's own
#' `horizon_status`. A level row carries its level's record. The `"all"` row
#' carries the status of the interaction test.
#'
#' @param rows Subgroup rows of one ETT, subgroup variable and estimand.
#' @param lvl Character(1), the level.
#' @param whole As for `.em_hit()`.
#' @return Logical(1).
#' @noRd
.em_row_withheld <- function(rows, lvl, whole = identical(lvl, "all")) {
  hit <- .em_hit(rows, lvl, whole)
  if (nrow(rows) == 0L || length(hit) == 0L) {
    return(FALSE)
  }
  return(.tte_horizon_withheld(rows$horizon_status[hit[1L]]))
}


#' The first value of one interaction-test field
#'
#' @param rows Subgroup rows of one ETT, subgroup variable and estimand.
#' @param field Character(1), the column name.
#' @return Numeric(1).
#' @noRd
.em_val <- function(rows, field) {
  if (nrow(rows) == 0L) {
    return(NA_real_)
  }
  return(as.numeric(rows[[field]][1L]))
}
