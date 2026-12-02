# This writer produces the effect-modification sheet, which compares stratum
# estimates side by side.

#' Write an "Effect modification" sheet: per ETT x subgroup, the stratum IRRs
#' (per-protocol and intention-to-treat side by side) and the interaction-test
#' p-value / ratio of stratum IRRs.
#'
#' Reads `$get_subgroups()`, which returns the union of the two stored slot
#' families and reports a skipped result as absent.
#'
#' The sheet iterates the SPECIFICATION, `plan$ett$subgroup_vars`, and
#' `$get_subgroups()` iterates what was stored. A variable the specification
#' names and no worker stored therefore gets no accessor row, and this function
#' emits the one all-`NA` row it always did. That row is the consumer's, and
#' the accessor invents nothing.
#'
#' The two interval headers state the study level `.s3_conf_level()`, the
#' level s3 computed the stratum intervals at.
#'
#' An estimand that the minimum-events rule withheld reads `NE` in its stratum
#' ratio and interval cells, and in its interaction-test cells on the `"all"`
#' row. The writer reads that decision from `horizon_status` in
#' `$get_estimates()`.
#'
#' Each row also reads its own `horizon_status` in `$get_subgroups()`, per
#' estimand. A withheld level row reads `NE` in its ratio and interval cells.
#' A withheld `"all"` row reads `NE` in its interaction-test cells. That
#' status names the failing levels.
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
  ci_hdr <- paste0(.ff_conf_pct(.s3_conf_level(plan$spec)), "% CI")

  collected <- .em_collect_rows(ett, analysed, sg, est)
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
  names(df)[match(c("pp_ci", "itt_ci"), names(df))] <-
    paste(c("PP", "ITT"), ci_hdr)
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
#' @return A list: `rows`, one data frame per sheet row, and `ne_rows`, the
#'   `NE` columns of each sheet row.
#' @noRd
.em_collect_rows <- function(ett, analysed, sg, est) {
  ne_rows <- list()
  rows <- list()
  for (i in seq_len(nrow(ett))) {
    eid <- ett$ett_id[i]
    if (!eid %in% analysed) {
      next
    }
    sg_vars <- if (
      "subgroup_vars" %in% names(ett) && !is.null(ett$subgroup_vars[[i]])
    ) {
      ett$subgroup_vars[[i]]
    } else {
      character(0)
    }
    ne_pp <- .em_withheld_of(est, eid, "pp")
    ne_itt <- .em_withheld_of(est, eid, "itt")
    for (sv in sg_vars) {
      pp <- .em_slot_rows(sg, eid, sv, "pp")
      itt <- .em_slot_rows(sg, eid, sv, "itt")
      for (lvl in .em_levels(pp, itt)) {
        row <- .em_level_row(
          eid = eid,
          outcome_name = ett$outcome_name[i],
          sv = sv,
          lvl = lvl,
          pp = pp,
          itt = itt,
          ne_pp = ne_pp,
          ne_itt = ne_itt
        )
        # `[<-` with `list()`, so a row with nothing withheld keeps its slot.
        ne_rows[length(ne_rows) + 1L] <- list(row$ne)
        rows[[length(rows) + 1L]] <- row$row
      }
    }
  }
  return(list(rows = rows, ne_rows = ne_rows))
}


#' Whether the minimum-events rule withheld one estimand of one ETT
#'
#' @param est The stored estimates, from `$get_estimates()`.
#' @param eid Character(1), the ETT id.
#' @param want_estimand Character(1), `"pp"` or `"itt"`.
#' @return Logical(1).
#' @noRd
.em_withheld_of <- function(est, eid, want_estimand) {
  hit <- which(est$ett_id == eid & est$estimand == want_estimand)
  return(any(.tte_horizon_withheld(est$horizon_status[hit])))
}


#' The stored subgroup rows of one ETT, subgroup variable and estimand
#'
#' @param sg The stored subgroup rows, from `$get_subgroups()`.
#' @param eid Character(1), the ETT id.
#' @param sv Character(1), the subgroup variable.
#' @param want_estimand Character(1), `"pp"` or `"itt"`.
#' @return The matching rows of `sg`.
#' @noRd
.em_slot_rows <- function(sg, eid, sv, want_estimand) {
  # `which()` runs OUTSIDE the data.table subset, so `want_estimand` is the
  # argument. Inside `sg[...]` it would resolve to the COLUMN of that name and
  # the filter would keep every estimand.
  if (nrow(sg) == 0L) {
    return(sg)
  }
  hit <- which(
    sg$ett_id == eid &
      sg$subgroup_var == sv &
      sg$estimand == want_estimand
  )
  return(sg[hit])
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


#' The sheet levels of one ETT and subgroup variable
#'
#' @param pp Per-protocol subgroup rows.
#' @param itt Intention-to-treat subgroup rows.
#' @return Character vector: the per-protocol strata levels, else the
#'   intention-to-treat ones, else `"all"`.
#' @noRd
.em_levels <- function(pp, itt) {
  pp_levels <- .em_strata_levels(pp)
  itt_levels <- .em_strata_levels(itt)
  levels <- if (length(pp_levels) > 0L) {
    pp_levels
  } else if (length(itt_levels) > 0L) {
    itt_levels
  } else {
    "all"
  }
  return(levels)
}


#' The rate ratio and interval cells of one level
#'
#' @param rows Subgroup rows of one ETT, subgroup variable and estimand.
#' @param lvl Character(1), the level.
#' @return A list: `irr` and `ci`.
#' @noRd
.em_irr_cell <- function(rows, lvl) {
  hit <- which(as.character(rows$subgroup_level) == lvl)
  if (nrow(rows) == 0L || length(hit) == 0L) {
    return(list(irr = NA_real_, ci = NA_character_))
  }
  rr <- rows[hit[1L]]
  return(list(
    irr = rr$irr,
    ci = if (is.na(rr$irr)) {
      NA_character_
    } else {
      sprintf("(%.2f, %.2f)", rr$irr_lo, rr$irr_hi)
    }
  ))
}


#' Whether the rule withheld one row of one estimand
#'
#' The decision of the rule for one row and one estimand, from that row's own
#' `horizon_status`. A level row carries its level's record. The `"all"` row
#' carries the status of the interaction test.
#'
#' @param rows Subgroup rows of one ETT, subgroup variable and estimand.
#' @param lvl Character(1), the level.
#' @return Logical(1).
#' @noRd
.em_row_withheld <- function(rows, lvl) {
  hit <- which(as.character(rows$subgroup_level) == lvl)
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


#' Build one row of the effect-modification sheet
#'
#' @param eid Character(1), the ETT id.
#' @param outcome_name Character(1), the outcome name of the ETT.
#' @param sv Character(1), the subgroup variable.
#' @param lvl Character(1), the level.
#' @param pp Per-protocol subgroup rows.
#' @param itt Intention-to-treat subgroup rows.
#' @param ne_pp Logical(1), whether the rule withheld the per-protocol ETT.
#' @param ne_itt Logical(1), whether the rule withheld the
#'   intention-to-treat ETT.
#' @return A list: `ne`, the `NE` columns, and `row`, a one-row data frame.
#' @noRd
.em_level_row <- function(eid, outcome_name, sv, lvl, pp, itt, ne_pp, ne_itt) {
  pc <- .em_irr_cell(pp, lvl)
  ic <- .em_irr_cell(itt, lvl)
  is_all <- identical(lvl, "all")
  row_pp <- .em_row_withheld(pp, lvl)
  row_itt <- .em_row_withheld(itt, lvl)
  ne <- .em_ne_cols(is_all, ne_pp, ne_itt, row_pp, row_itt)
  row <- data.frame(
    Enrollment = eid,
    Outcome = outcome_name,
    Subgroup = sv,
    Level = as.character(lvl),
    `PP IRR` = pc$irr,
    pp_ci = pc$ci,
    `ITT IRR` = ic$irr,
    itt_ci = ic$ci,
    `EM p (PP)` = if (is_all) .em_val(pp, "em_pvalue") else NA_real_,
    `EM ratio (PP)` = if (is_all) {
      .em_val(pp, "ratio_of_irrs")
    } else {
      NA_real_
    },
    `EM p (ITT)` = if (is_all) .em_val(itt, "em_pvalue") else NA_real_,
    `EM ratio (ITT)` = if (is_all) {
      .em_val(itt, "ratio_of_irrs")
    } else {
      NA_real_
    },
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  return(list(ne = ne, row = row))
}


#' The `NE` columns of one row of the effect-modification sheet
#'
#' @param is_all Logical(1), whether the row is the `"all"` row.
#' @param ne_pp,ne_itt Logical(1), the ETT-level decision of each estimand.
#' @param row_pp,row_itt Logical(1), the row's own decision of each estimand.
#' @return Integer vector of sheet columns, or `NULL`.
#' @noRd
.em_ne_cols <- function(is_all, ne_pp, ne_itt, row_pp, row_itt) {
  # The ETT-level decision withholds the whole row. The row's own
  # status withholds the ratio cells of a level row, and the
  # interaction-test cells of the "all" row. The ratio cells of the
  # "all" row follow the ETT-level decision only.
  ratio_pp <- ne_pp || (!is_all && row_pp)
  ratio_itt <- ne_itt || (!is_all && row_itt)
  em_pp <- is_all && (ne_pp || row_pp)
  em_itt <- is_all && (ne_itt || row_itt)
  return(c(
    if (ratio_pp) c(5L, 6L),
    if (em_pp) c(9L, 10L),
    if (ratio_itt) c(7L, 8L),
    if (em_itt) c(11L, 12L)
  ))
}
