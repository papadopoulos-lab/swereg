# The helpers of `.overview_cuts()` in R/r6_tteplan_feasibility_overview.R.
# They build the rows of the Minimum events and Longest reportable sheets.

#' The outcome of each row of a minimum-events table, filled down
#'
#' @param outcome The `Outcome` column. Only the first row of an outcome
#'   holds its name.
#' @return `outcome`, with each `NA` after the first row replaced by the
#'   value of the row above.
#' @noRd
.overview_fill_down_na <- function(outcome) {
  for (i in seq_along(outcome)) {
    if (is.na(outcome[i]) && i > 1L) {
      outcome[i] <- outcome[i - 1L]
    }
  }
  return(outcome)
}


#' The cuts of a minimum-events table as one matrix per outcome
#'
#' @param src A table of `.minimum_events_wide()`.
#' @param outcome The filled-down outcome of each row of the main table.
#' @param outcomes The distinct outcomes.
#' @param n_rows The number of comparisons.
#' @param years The year columns.
#' @return A list by outcome of a character matrix, comparisons x years.
#' @noRd
.overview_pivot <- function(src, outcome, outcomes, n_rows, years) {
  res <- lapply(outcomes, function(o) {
    m <- matrix(NA_character_, n_rows, length(years))
    rows <- which(outcome == o)
    for (r in rows) {
      m[src[["#"]][r], ] <- as.character(unlist(src[r, years]))
    }
    return(m)
  })
  names(res) <- outcomes
  return(res)
}


#' The row name of each comparison of the minimum-events grid
#'
#' An exempt comparison shows the verdict of the rule, and its name says
#' that s3 reports it anyway.
#'
#' @param plan A TTEPlan.
#' @param enr_ids The enrollment ids of the comparisons.
#' @return A character vector named by `enr_ids`.
#' @noRd
.overview_comparison_names <- function(plan, enr_ids) {
  return(vapply(
    enr_ids,
    function(e) {
      label <- .enrollment_label(plan, e)
      if (.tte_enrollment_rule_exempt(plan$spec, e)) {
        label <- paste0(label, " (exempt)")
      }
      return(label)
    },
    character(1)
  ))
}


#' The `subgroups` of one horizon record
#'
#' @param x One horizon record.
#' @return The `subgroups` element, or `NULL` when `x` is not a list.
#' @noRd
.overview_subgroups <- function(x) {
  return(if (is.list(x)) x[["subgroups"]] else NULL)
}


#' Add the subgroup rows of one comparison to the minimum-events grid
#'
#' @param state A list: `ids`, `nms` and `take` of the rows so far, and
#'   `level_of`, the pivoted cuts of each subgroup level built so far.
#' @param plan A TTEPlan.
#' @param records A list keyed by ETT id: the per-protocol horizon records.
#' @param recs The records of the ETTs of this comparison.
#' @param subgroup_counts A named list by enrollment id of the tables of
#'   `.tte_subgroup_baseline_counts()`.
#' @param enr_id The enrollment id of the comparison.
#' @param cmp_name The row name of the comparison.
#' @param r The row of the comparison in the pivoted cuts.
#' @param pivot The function that pivots a table of `.minimum_events_wide()`.
#' @param na_rows The cells of a row of the level `missing`.
#' @return `state`, with one row per subgroup level of the comparison.
#' @noRd
.overview_comparison_rows <- function(
  state,
  plan,
  records,
  recs,
  subgroup_counts,
  enr_id,
  cmp_name,
  r,
  pivot,
  na_rows
) {
  for (sv in unique(unlist(lapply(recs, function(x) {
    return(names(.overview_subgroups(x)))
  })))) {
    lvs <- unique(unlist(lapply(recs, function(x) {
      return(names(.overview_subgroups(x)[[sv]]))
    })))
    for (lv in lvs) {
      state <- .overview_level_row(
        state,
        plan,
        records,
        sv,
        lv,
        cmp_name,
        r,
        pivot
      )
    }
    sc <- subgroup_counts[[enr_id]]
    if (
      data.table::is.data.table(sc) &&
        any(sc$variable == sv & sc$level == .SUBGROUP_MISSING_LEVEL)
    ) {
      state$ids <- c(state$ids, "")
      state$nms <- c(
        state$nms,
        .tte_subgroup_row_label(
          cmp_name,
          plan$spec,
          sv,
          .SUBGROUP_MISSING_LEVEL
        )
      )
      state$take[[length(state$take) + 1L]] <- list(
        cut = na_rows,
        yn = na_rows,
        row = 1L,
        missing = TRUE
      )
    }
  }
  return(state)
}


#' Add the row of one subgroup level to the minimum-events grid
#'
#' @inheritParams .overview_comparison_rows
#' @param sv The subgroup variable.
#' @param lv The level of `sv`.
#' @return `state`, with the row of the level. `level_of` gains the pivoted
#'   cuts of the level when it did not hold them.
#' @noRd
.overview_level_row <- function(
  state,
  plan,
  records,
  sv,
  lv,
  cmp_name,
  r,
  pivot
) {
  key <- paste(sv, lv, sep = "\r")
  if (is.null(state$level_of[[key]])) {
    lw <- .minimum_events_wide(
      plan,
      lapply(records, function(x) {
        return(.tte_horizon_level_of(.overview_subgroups(x)[[sv]], lv))
      })
    )
    state$level_of[[key]] <- list(cut = pivot(lw$cut), yn = pivot(lw$yn))
  }
  state$ids <- c(state$ids, "")
  state$nms <- c(
    state$nms,
    .tte_subgroup_row_label(cmp_name, plan$spec, sv, lv)
  )
  state$take[[length(state$take) + 1L]] <- c(
    state$level_of[[key]],
    list(row = r)
  )
  return(state)
}


#' Add the rows of the contrasts of one clone-censor-weight comparison
#'
#' @inheritParams .overview_comparison_rows
#' @return `state`, with one row for each contrast and analysis.
#' @noRd
.overview_contrast_rows <- function(
  state,
  plan,
  records,
  enr_id,
  cmp_name,
  r,
  pivot
) {
  own <- plan$ett$ett_id[plan$ett$enrollment_id == enr_id]
  contrasts <- lapply(
    records[intersect(own, names(records))],
    `[[`,
    "contrasts"
  )
  keys <- unique(unlist(lapply(contrasts, names)))
  for (k in keys) {
    of_key <- lapply(records, function(x) return(x[["contrasts"]][[k]]))
    wide <- .minimum_events_wide(plan, of_key)
    first <- Filter(Negate(is.null), lapply(contrasts, `[[`, k))[[1L]]
    # The first row has the id, which marks a comparison with absent columns.
    state$ids <- c(state$ids, if (k == keys[1L]) enr_id else "")
    state$nms <- c(
      state$nms,
      paste0(
        cmp_name,
        " | ",
        .tte_ccw_contrast_label(plan$spec, enr_id, first, k)
      )
    )
    state$take[[length(state$take) + 1L]] <- list(
      cut = pivot(wide$cut),
      yn = pivot(wide$yn),
      row = r
    )
  }
  return(state)
}


#' Stack the rows of the minimum-events grid into one matrix per outcome
#'
#' @param take A list by row: `cut` and `yn`, the pivoted cuts the row reads,
#'   and `row`, the row of those cuts.
#' @param what `"cut"` or `"yn"`.
#' @param outcomes The distinct outcomes.
#' @param years The year columns.
#' @return A list by outcome of a character matrix, rows x years.
#' @noRd
.overview_stack <- function(take, what, outcomes, years) {
  res <- lapply(outcomes, function(o) {
    rows <- lapply(take, function(t) t[[what]][[o]][t$row, , drop = FALSE])
    return(do.call(
      rbind,
      c(list(matrix(NA_character_, 0L, length(years))), rows)
    ))
  })
  names(res) <- outcomes
  return(res)
}
