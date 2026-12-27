# =============================================================================
# Forest plot: the data the figure draws
# =============================================================================
# These functions assemble one row per emulated trial from the stored results.
# `.build_forest_df()` reads them through `plan$get_estimates()`. The design
# note sits at the top of `R/forest_plot.R`.
# =============================================================================

# `.forest_df_row()` filters a data.table by the column `ett_id`.
utils::globalVariables("ett_id")


#' Build a long-format data.table for the forest plot from the stored results
#' on a TTEPlan.
#'
#' Each row combines the `$rates()` output for both arms (weighted events,
#' person-years, rate per 100,000 PY) with the `$irr()` output (point
#' estimate + interval + p-value). Both come from `$get_estimates()`, which
#' returns one row per emulated trial, estimand and weighting.
#'
#' The rates part is optional. A combination that stored no rates fills the
#' per-arm columns with `NA_real_`.
#'
#' A row is dropped when the plan stores neither a usable rates table for that
#' combination nor a rate ratio with `IRR_lower` and `IRR_upper`.
#' `$get_estimates()` reports these facts as `rates_stored`, `irr_stored` and
#' `irr_interval_stored`. A row without a rate ratio renders `(no estimate)`
#' beside its events, person-years and risk difference.
#'
#' `irr_estimable` travels with the ratio. `$s3_analyze()` decides it and
#' stores it, and every formatter below reads that column. `horizon_status`
#' travels too, so a ratio the minimum-events rule withheld reads `NE`.
#'
#' `outcome_description` is read from `plan$ett`, which is an INPUT rather than
#' a result. `$get_estimates()` carries no such column.
#'
#' @noRd
.build_forest_df <- function(
  plan,
  rates_slot = "rates_pp_trunc",
  irr_slot = "irr_pp_trunc",
  keep_ett_ids = NULL,
  group_labels = NULL
) {
  ett_id <- group_label <- NULL # nolint
  combo_rates <- .tte_slot_combo(rates_slot)
  combo_irr <- .tte_slot_combo(irr_slot)
  if (!identical(combo_rates, combo_irr)) {
    stop(
      "rates_slot '",
      rates_slot,
      "' and irr_slot '",
      irr_slot,
      "' name different estimand and weighting combinations",
      call. = FALSE
    )
  }
  est <- .tte_estimates_for_slot(plan, irr_slot)
  # The emulated trials that stored something for this combination, in the
  # order the plan stores them. A trial with nothing stored produced no forest
  # row before either, so this is the same set.
  stored_ids <- unique(as.character(est$ett_id))

  if (!is.null(keep_ett_ids)) {
    keep <- intersect(keep_ett_ids, stored_ids)
    # Preserve parallel alignment of group_labels with keep_ett_ids
    if (!is.null(group_labels)) {
      keep_mask <- keep_ett_ids %in% stored_ids
      keep_ett_ids <- keep_ett_ids[keep_mask]
      group_labels <- group_labels[keep_mask]
    }
  } else {
    keep <- stored_ids
  }

  # Build a lookup from ett_id -> group label so we can attach it to each
  # row after the slot-validity filter runs.
  group_lookup <- if (!is.null(keep_ett_ids) && !is.null(group_labels)) {
    setNames(group_labels, keep_ett_ids)
  } else {
    NULL
  }

  rows <- lapply(
    keep,
    function(eid) .forest_df_row(plan, est, eid, group_lookup)
  )
  rows <- Filter(Negate(is.null), rows)
  if (length(rows) == 0L) {
    return(NULL)
  }
  out <- data.table::rbindlist(rows)

  if (!is.null(keep_ett_ids)) {
    order_keep <- intersect(keep_ett_ids, out$ett_id)
    out <- out[match(order_keep, ett_id)]
  }
  return(out)
}


#' One forest row: the stored estimate of one emulated trial
#'
#' @param plan A TTEPlan.
#' @param est The `$get_estimates()` rows of one estimand and weighting.
#' @param eid Character(1), the ETT id.
#' @param group_lookup A named character vector from ETT id to group label, or
#'   `NULL`.
#' @return A one-row data.table, or `NULL` when the trial has no stored rate
#'   ratio with an interval.
#' @noRd
.forest_df_row <- function(plan, est, eid, group_lookup) {
  row <- est[ett_id == eid]
  if (nrow(row) == 0L) {
    return(NULL)
  }
  row <- row[1L]
  # Neither rates nor a rate ratio with an interval: no forest row. See the note
  # above `.build_forest_df()`.
  has_irr <- isTRUE(row$irr_stored) && isTRUE(row$irr_interval_stored)
  if (!has_irr && !isTRUE(row$rates_stored)) {
    return(NULL)
  }

  # `outcome_description` is spec-driven and lives on the ETT grid.
  reported <- .plan_ett_reported(plan)
  ett_row <- reported[ett_id == eid][1]
  outcome_description <- if (
    nrow(ett_row) > 0L && "outcome_description" %in% names(reported)
  ) {
    ett_row$outcome_description
  } else {
    NA_character_
  }

  grp <- if (!is.null(group_lookup)) group_lookup[[eid]] else NA_character_
  return(data.table::data.table(
    ett_id = eid,
    enrollment_id = row$enrollment_id,
    enrollment_name = row$enrollment_name,
    outcome_name = row$outcome_name,
    outcome_description = outcome_description,
    outcome_role = row$outcome_role,
    follow_up = as.integer(row$follow_up),
    intervention_name = row$intervention_name,
    comparator_name = row$comparator_name,
    group_label = as.character(grp),
    events_intervention = row$events_int,
    py_intervention = row$py_int,
    rate_intervention = row$rate_int,
    events_comparator = row$events_cmp,
    py_comparator = row$py_cmp,
    rate_comparator = row$rate_cmp,
    irr = row$irr,
    lo = row$irr_lo,
    hi = row$irr_hi,
    pvalue = row$irr_pvalue,
    irr_estimable = row$irr_estimable,
    horizon_status = row$horizon_status
  ))
}


#' Columns a `rd_lookup` carries.
#'
#' The figure draws only `rd`, `rd_lo` and `rd_hi`. The two person-count columns
#' stay in the contract all the same. The export path caches these rows onto
#' `plan$results_ett`, and the `PP results` / `ITT results` sheets report the
#' counts from there.
#'
#' `nnt` and `nnt_direction` are the decision columns. `.tte_rd_curve()` decides
#' them and `.forest_rd_row()` copies them onto the row. The cache then holds
#' the decision itself, not the numbers a reader would have to decide from.
#' @noRd
.FOREST_RD_COLS <- c(
  "ett_id",
  "rd",
  "rd_lo",
  "rd_hi",
  "nnt",
  "nnt_direction",
  "n_persons_with_event_intervention",
  "n_persons_with_event_comparator"
)


#' The decision columns of `.FOREST_RD_COLS`, which a legacy lookup may lack.
#'
#' `.forest_rd_map()` does NOT require these two. A `rd_lookup` cached before
#' the decision columns existed carries neither, and three live projects hold
#' exactly such results. Rejecting them would stop an export that worked before.
#'
#' The fallback is to render NOTHING. A row with no stored direction gets an
#' empty number-needed-to-treat cell. `.forest_rd_map()` MUST NOT derive a
#' direction from the sign of `rd` to fill the gap, because that reinstates the
#' defect exactly where nobody looks. Rendering nothing is safe here: the
#' `PP results` and `ITT results` sheets print no benefit-or-harm label today.
#' @noRd
.FOREST_RD_DECISION_COLS <- c("nnt", "nnt_direction")
