# The rate ratio's part of outputs that also hold other results.
#
# Everything in this file goes when the rate ratio leaves swereg. An output
# that stays, such as a results sheet, calls one of these functions where it
# places a rate ratio. It reads nothing else of the rate ratio.
#
# Three kinds of function stand here:
#   - a fragment returns cells, columns, headers or text. The caller joins it
#     with `c()`, `paste0()` or `data.table()`, so `NULL` would leave it out;
#   - a change takes the object as its first argument and returns it changed;
#   - a side effect writes into a workbook.

# ---- s3: the calls, the slots and the rule -----------------------------------

#' The rate ratio slots of each estimand, on the truncated and untruncated
#' weight
#' @noRd
.IRR_SLOTS <- list(
  pp = c(truncated = "irr_pp_trunc", untruncated = "irr_pp"),
  itt = c(truncated = "irr_itt", untruncated = "irr_itt_untrunc")
)


#' The s3 methods that estimate a rate ratio
#' @noRd
.IRR_S3_METHODS <- c("irr", "irr_by_subgroup", "effect_modification_test")


#' The rate ratio call of one estimand and weight, as a list of one call
#' @noRd
.irr_s3_call <- function(estimand, weights, weight_col) {
  return(list(list(
    method = "irr",
    weight_col = weight_col,
    slot = .IRR_SLOTS[[estimand]][[weights]]
  )))
}


#' The two rate ratio calls of one estimand and subgroup variable
#'
#' @param est One element of `estimands`, from `.tte_s3_resolve_ett()`.
#' @param sv Character(1), the subgroup variable.
#' @noRd
.irr_s3_subgroup_calls <- function(est, sv) {
  return(list(
    .s3_call(est$path, "irr_by_subgroup", est$weight, "subgroup", sv),
    .s3_call(est$path, "effect_modification_test", est$weight, "emtest", sv)
  ))
}


#' Run one s3 method of `.IRR_S3_METHODS`
#'
#' The slots are `irr_<suffix>`, `subgroup_<variable>_<estimand>` and
#' `emtest_<variable>_<estimand>`. The estimability decision is stored beside
#' the ratio, as `nnt_direction` is stored beside the risk difference. The
#' whole row goes to `.s3_mark_irr_estimable()`, because the ratio alone cannot
#' separate an empty arm from a real effect.
#'
#' @param enrollment,method,weight_col,ett_id,subgroup_var,conf_level The
#'   arguments of `.s3_ett_dispatch()`.
#' @param estimand Character(1), `"itt"` or `"pp"`.
#' @param slot_suffix Character(1), the suffix of the slots of the weight.
#' @return A named list of one result slot.
#' @noRd
.irr_s3_dispatch <- function(
  enrollment,
  method,
  weight_col,
  ett_id,
  subgroup_var,
  conf_level,
  estimand,
  slot_suffix
) {
  slot <- switch(
    method,
    irr = paste0("irr_", slot_suffix),
    irr_by_subgroup = paste0("subgroup_", subgroup_var, "_", estimand),
    effect_modification_test = paste0("emtest_", subgroup_var, "_", estimand)
  )
  fit <- switch(
    method,
    irr = function() {
      return(enrollment$irr(weight_col = weight_col, conf_level = conf_level))
    },
    irr_by_subgroup = function() {
      return(enrollment$irr_by_subgroup(weight_col, subgroup_var, conf_level))
    },
    effect_modification_test = function() {
      return(enrollment$effect_modification_test(
        weight_col,
        subgroup_var,
        conf_level
      ))
    }
  )
  out <- .s3_safe_call(fit, slot, ett_id)
  if (method == "irr") {
    out <- .s3_mark_irr_estimable(out)
  }
  return(stats::setNames(list(out), slot))
}


#' Withhold every rate ratio of one estimand of one ETT result
#'
#' @param res One element of `plan$results_ett`.
#' @param estimand Character(1), `"pp"` or `"itt"`.
#' @return `res`. A skip envelope stays as it is.
#' @noRd
.irr_withhold_estimand <- function(res, estimand) {
  sfx <- paste0("_", estimand, "$")
  res <- .tte_horizon_map_tables(
    res,
    .IRR_SLOTS[[estimand]],
    .tte_horizon_withhold_irr
  )
  res <- .tte_horizon_map_tables(
    res,
    grep(paste0("^subgroup_.+", sfx), names(res), value = TRUE),
    .tte_horizon_withhold_subgroup
  )
  for (s in grep(paste0("^emtest_.+", sfx), names(res), value = TRUE)) {
    em <- res[[s]]
    if (is.list(em) && !isTRUE(em$skipped)) {
      res[[s]] <- .tte_horizon_withhold_emtest(em)
    }
  }
  return(res)
}


#' Withhold the rate ratios of the subgroup levels that fail the rule
#'
#' For each failing level, the function sets the rate ratio, its interval and
#' its p-value to `NA`, and `irr_estimable` to `FALSE`. The `"all"` row stays:
#' it follows the rule of the whole ETT. The function also sets the
#' interaction test of the variable to `NA`:
#' \itemize{
#'   \item `p_value`, `ratio_of_irrs`, `ratio_lower` and `ratio_upper` of the
#'     `emtest_*` slot;
#'   \item `estimate`, `se` and `p` of its `interaction_coefs`;
#'   \item the `em_pvalue` and `ratio_of_irrs` attributes of the stratified
#'     table.
#' }
#'
#' @param res One element of `plan$results_ett`.
#' @param subgroup_var Character(1), the subgroup column.
#' @param estimand Character(1), `"pp"` or `"itt"`.
#' @param fail Character vector, the failing levels.
#' @return `res`, with the failing levels withheld.
#' @noRd
.irr_withhold_levels <- function(res, subgroup_var, estimand, fail) {
  s <- paste0("subgroup_", subgroup_var, "_", estimand)
  v <- res[[s]]
  if (data.table::is.data.table(v) && nrow(v) > 0L) {
    res[[s]] <- .tte_horizon_subgroup_withhold_levels(v, fail)
  }
  e <- paste0("emtest_", subgroup_var, "_", estimand)
  em <- res[[e]]
  if (is.list(em) && !isTRUE(em$skipped)) {
    res[[e]] <- .tte_horizon_subgroup_withhold_emtest(em)
  }
  return(res)
}


#' The status of the stored rate ratio, for `$results_summary()`
#' @noRd
.irr_summary_status <- function(res) {
  return(.plan_slot_status(res$irr_pp_trunc, reason = TRUE))
}

# ---- the accessors -----------------------------------------------------------

#' The rate ratio columns of `$get_estimates()` and their types
#' @noRd
.IRR_ESTIMATE_COLS <- c(
  irr = "numeric",
  irr_lo = "numeric",
  irr_hi = "numeric",
  irr_pvalue = "numeric",
  irr_estimable = "logical",
  irr_stored = "logical",
  irr_interval_stored = "logical"
)


#' The rate ratio columns of `$get_subgroups()` and their types
#' @noRd
.IRR_SUBGROUP_COLS <- c(
  strata_stored = "logical",
  irr = "numeric",
  irr_lo = "numeric",
  irr_hi = "numeric",
  irr_pvalue = "numeric",
  em_pvalue = "numeric",
  ratio_of_irrs = "numeric",
  ratio_lo = "numeric",
  ratio_hi = "numeric"
)


#' The columns of a `$get_estimates()` row without any stored rate ratio
#' @noRd
.irr_absent_fields <- function() {
  return(list(irr_stored = FALSE, irr_interval_stored = FALSE))
}


#' Whether a result holds the rate ratio of one estimand and weighting
#' @noRd
.irr_is_stored <- function(res, combo) {
  return(!is.null(.acc_slot(res, combo$irr)))
}


#' The rate ratio columns of one row of `$get_estimates()`
#'
#' @param res The stored result of one ETT.
#' @param combo One element of `.ACC_ESTIMATE_SLOTS`.
#' @return A one-row data.table with the columns of `.IRR_ESTIMATE_COLS`.
#' @noRd
.irr_estimate_fields <- function(res, combo) {
  value <- .acc_slot(res, combo$irr)
  return(data.table::data.table(
    irr = .acc_num1(value, "IRR"),
    irr_lo = .acc_num1(value, "IRR_lower"),
    irr_hi = .acc_num1(value, "IRR_upper"),
    irr_pvalue = .acc_num1(value, "IRR_pvalue"),
    irr_estimable = .acc_lgl1(value, "irr_estimable"),
    irr_stored = !is.null(value),
    irr_interval_stored = !is.null(value) &&
      all(c("IRR_lower", "IRR_upper") %in% names(value))
  ))
}


#' The rows of `$get_subgroups()` with `measure = "irr"`
#'
#' @param plan A TTEPlan.
#' @param ett_ids Character vector, the reported ETTs with a stored result.
#' @return A list of data.tables, by ETT and then by slot.
#' @noRd
.irr_subgroup_rows <- function(plan, ett_ids) {
  rows <- list()
  for (id in ett_ids) {
    res <- plan$results_ett[[id]]
    for (key in .acc_subgroup_keys(res)) {
      out <- .acc_subgroup_key_rows(res, id, key)
      if (!is.null(out)) {
        rows[[length(rows) + 1L]] <- out
      }
    }
  }
  return(rows)
}

# ---- the workbook ------------------------------------------------------------

#' Number formats of the three rate ratio columns of a measurement block
#'
#' `NA` marks a display string. See `.MEASUREMENT_NUMFMT`.
#' @noRd
.IRR_SHEET_NUMFMT <- c(
  "IRR" = NA,
  "95% CI" = NA,
  "p-value" = "[<0.001]\"<0.001\";0.000"
)


#' The headers of the three rate ratio columns
#'
#' The key of the interval stays `95% CI`. Its header states `conf_level`, the
#' level s3 computed the interval at, so `0.9` gives `90% CI`.
#'
#' @param conf_level Numeric(1) strictly between 0 and 1.
#' @return Character(3).
#' @noRd
.irr_sheet_headers <- function(conf_level) {
  h <- names(.IRR_SHEET_NUMFMT)
  h[h == "95% CI"] <- paste0(.ff_conf_pct(conf_level), "% CI")
  return(h)
}


#' The rate ratio fields of one measurement block
#' @noRd
.irr_measurements <- function(row) {
  return(list(
    irr = row$irr,
    lo = row$irr_lo,
    hi = row$irr_hi,
    pvalue = row$irr_pvalue,
    irr_estimable = row$irr_estimable
  ))
}


#' The three rate ratio cells of one measurement block
#'
#' `.ff_irr_num()` formats the ratio and its bounds. Any positive ratio or bound
#' below 0.01 keeps two significant digits. Values of 0.01 and above keep two
#' decimals. The minimum-events rule gives `NE`. The p-value is a number
#' column, so `.irr_sheet_write_ne()` puts `NE` in it after the table.
#'
#' @param m One measurement block, or `NULL`.
#' @return A list of three cells: the ratio, its interval and the p-value.
#' @noRd
.irr_sheet_cells <- function(m) {
  if (is.null(m)) {
    return(list(NA_character_, NA_character_, NA_real_))
  }
  if (isTRUE(m$withheld)) {
    return(list("NE", "NE", NA_real_))
  }
  # The STORED decision. `$s3_analyze()` makes it once, beside the ratio.
  # See `.tte_irr_estimable()` for why a ratio of exactly 0 is inestimable
  # rather than zero.
  estimable <- .tte_irr_estimable_stored(m$irr, m$irr_estimable)
  return(list(
    if (estimable) .ff_irr_num(m$irr) else NA_character_,
    .sensitivity_ci_cell(m, estimable),
    as.numeric(m$pvalue)
  ))
}


#' Write `NE` into the p-value cells of withheld rate ratios
#'
#' @param wb An openxlsx workbook.
#' @param sheet_name Character(1).
#' @param rows Integer vector, the sheet rows.
#' @param block_start Integer(1), the first column of the measurement block.
#' @return `invisible(NULL)`.
#' @noRd
.irr_sheet_write_ne <- function(wb, sheet_name, rows, block_start) {
  p_col <- block_start + match("p-value", names(.MEASUREMENT_NUMFMT)) - 1L
  return(.sheet_write_ne(wb, sheet_name, rows, p_col))
}


#' Stop when a rate ratio slot names another combination than the rates slot
#'
#' @param rates_slot,irr_slot Character(1), two slot names.
#' @return `invisible(NULL)`.
#' @noRd
.irr_assert_combo <- function(rates_slot, irr_slot) {
  if (!identical(.tte_slot_combo(rates_slot), .tte_slot_combo(irr_slot))) {
    stop(
      "'",
      rates_slot,
      "' and '",
      irr_slot,
      "' name different estimand and weighting combinations",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}


#' The rate ratio and its interval in one cell of the Summary sheet
#'
#' @param m One measurement block, or `NULL`.
#' @return Character(1), such as `"0.80 (0.60 to 1.10)"`, `"NE"` or `NA`.
#' @noRd
.irr_summary_cell <- function(m) {
  cells <- .irr_sheet_cells(m)
  if (isTRUE(m$withheld)) {
    return("NE")
  }
  if (is.na(cells[[1L]]) || is.na(cells[[2L]])) {
    return(cells[[1L]])
  }
  return(paste0(cells[[1L]], " (", cells[[2L]], ")"))
}

# ---- the results text --------------------------------------------------------

#' A rate ratio and its interval, as the workbook prints them
#'
#' @param irr,lo,hi Numeric(1).
#' @param estimable The stored `irr_estimable`, or `NA`.
#' @return A list of `irr` and `ci`, `NA` where the workbook has an empty cell.
#' @noRd
.results_ratio <- function(irr, lo, hi, estimable = NA) {
  cells <- .irr_sheet_cells(list(
    irr = irr,
    lo = lo,
    hi = hi,
    pvalue = NA,
    irr_estimable = estimable
  ))
  return(list(irr = cells[[1L]], ci = cells[[2L]]))
}


#' The stored rate ratio of one row, or `NULL`
#' @noRd
.irr_text_ratio <- function(row) {
  if (!isTRUE(row$irr_stored)) {
    return(NULL)
  }
  return(.results_ratio(row$irr, row$irr_lo, row$irr_hi, row$irr_estimable))
}


#' A rate ratio as a table cell
#' @noRd
.results_ratio_cell <- function(r) {
  if (is.na(r$irr)) {
    return("not estimable")
  }
  return(paste0(
    r$irr,
    " (",
    if (is.na(r$ci)) "CI not reported" else r$ci,
    ")"
  ))
}


#' The rate ratio cell of one line of an estimates table
#' @noRd
.irr_text_cell <- function(row, withheld) {
  if (withheld) {
    return("NE")
  }
  r <- .irr_text_ratio(row)
  return(if (is.null(r)) "not computed" else .results_ratio_cell(r))
}


#' The rate ratio header of an estimates table
#' @noRd
.irr_text_header <- function(ci) {
  return(paste0("IRR", ci))
}


#' What a paragraph says of a horizon without a rate ratio. See `.RESULTS_GAPS`.
#' @noRd
.IRR_TEXT_GAPS <- list(
  all = c(
    "the numbers of events and the IRR",
    "the numbers of events and the IRRs",
    "were not computed",
    "were not computed"
  ),
  irr = c("the IRR", "the IRRs", "was not computed", "were not computed"),
  estimable = c(
    "the IRR",
    "the IRRs",
    "could not be estimated",
    "could not be estimated"
  ),
  withheld = c(
    "the IRR",
    "the IRRs",
    "was withheld under the minimum-events rule",
    "were withheld under the minimum-events rule"
  )
)


#' What the rate ratio at one horizon lacks
#'
#' @param row A row of `$get_estimates()`, or `NULL`.
#' @param withheld Logical(1), the decision of the minimum-events rule.
#' @return A name of `.IRR_TEXT_GAPS`, or `NULL`.
#' @noRd
.irr_text_gap <- function(row, withheld) {
  if (withheld) {
    return("withheld")
  }
  r <- .irr_text_ratio(row)
  if (is.null(r)) {
    return("irr")
  }
  return(if (is.na(r$irr)) "estimable")
}


#' The rate ratio of a sentence on the counts, in brackets
#'
#' @param row A row of `$get_estimates()`, or `NULL`.
#' @param pct Character(1), the confidence level.
#' @return Character(1), or `NULL` without a rate ratio.
#' @noRd
.irr_text_bracket <- function(row, pct) {
  r <- .irr_text_ratio(row)
  if (is.na(r$irr %||% NA)) {
    return(NULL)
  }
  return(paste0(" (IRR ", r$irr, ", ", .irr_text_ci(r, pct), ")"))
}


#' The sentence on a rate ratio without counts, or `NULL`
#' @noRd
.irr_text_alone <- function(row, pct) {
  r <- .irr_text_ratio(row)
  if (is.na(r$irr %||% NA)) {
    return(NULL)
  }
  return(paste0("the IRR was ", r$irr, " (", .irr_text_ci(r, pct), ")."))
}


.irr_text_ci <- function(r, pct) {
  return(paste0(pct, "% CI ", if (is.na(r$ci)) "not reported" else r$ci))
}


#' Whether a row lacks the rate ratio, named as the list of missing results
#' names it
#' @noRd
.irr_text_missing <- function(row) {
  return(c("IRR" = !isTRUE(row$irr_stored)))
}


#' The lines of the subgroup table of one variable, ETT and estimand
#'
#' The level `"all"` repeats the estimate in all persons, so it is left out.
#' Its row of `$get_subgroups()` carries the decision on the interaction test.
#'
#' @param x The facts of `.results_facts()`.
#' @param e One row of `x$ett`.
#' @param variable Character(1), the subgroup variable.
#' @param estimand A name of `.TTE_ESTIMANDS`.
#' @param stored `$get_subgroups()`.
#' @return A list: `rows`, the table lines, and `missing`, whether the IRRs and
#'   the interaction test were not computed.
#' @noRd
.irr_text_subgroup <- function(x, e, variable, estimand, stored) {
  stored <- .em_slot_rows(stored, e$ett_id, variable, estimand)
  name <- .results_subgroup_name(x$spec, variable)
  whole <- .results_withheld(x, e, estimand)
  # By position. A level can be the empty string, or have the name "all" of the
  # whole-cohort row, which is the first row.
  strata <- which(stored$strata_stored)
  strata <- strata[strata > 1L | stored$subgroup_level[strata] != "all"]
  levels <- as.character(stored$subgroup_level[strata])
  level_ne <- .tte_horizon_withheld(stored$horizon_status[strata])
  test <- if (whole || .em_row_withheld(stored, "all")) {
    c("NE", "NE")
  } else {
    .results_interaction(x, e$ett_id, variable, estimand, stored)
  }
  ratio <- vapply(
    seq_along(strata),
    function(k) {
      if (whole || level_ne[k]) {
        return("NE")
      }
      return(.results_ratio_cell(.results_ratio(
        stored$irr[strata[k]],
        stored$irr_lo[strata[k]],
        stored$irr_hi[strata[k]]
      )))
    },
    character(1)
  )
  labels <- .results_level_labels(name, levels)
  if (length(levels) == 0L) {
    labels <- name
    ratio <- if (whole) "NE" else "not computed"
  }
  rows <- vapply(
    seq_along(labels),
    function(k) {
      return(.doc_table_row(c(
        .results_id_cells(x, e, estimand),
        labels[k],
        ratio[k],
        if (k == 1L) test else c("", "")
      )))
    },
    character(1)
  )
  return(list(
    rows = rows,
    missing = c(length(levels) == 0L, identical(test[1L], "not computed"))
  ))
}


#' The P value of an interaction test, and the ratio of the IRRs
#'
#' @param x The facts of `.results_facts()`.
#' @param ett_id,variable,estimand What the test belongs to.
#' @param stored The lines of `$get_subgroups()`.
#' @return Character(2), the table cells.
#' @noRd
.results_interaction <- function(x, ett_id, variable, estimand, stored) {
  slot <- paste0("emtest_", variable, "_", estimand)
  if (nrow(stored) == 0L || slot %in% names(x$skips[[ett_id]])) {
    return(rep("not computed", 2L))
  }
  p <- .em_val(stored, "em_pvalue")
  ratio <- .em_val(stored, "ratio_of_irrs")
  return(c(
    if (is.na(p)) {
      "not reported"
    } else if (p < 0.001) {
      .doc_escape("<0.001")
    } else {
      .results_number(p, 3L)
    },
    if (is.na(ratio)) {
      "not reported"
    } else {
      .results_ratio_cell(.results_ratio(
        ratio,
        .em_val(stored, "ratio_lo"),
        .em_val(stored, "ratio_hi")
      ))
    }
  ))
}


#' The subgroup table of each comparison
#' @noRd
.results_subgroup_tables <- function(x) {
  ids <- vapply(x$subgroups, function(g) return(g$ett_id), character(1))
  return(.results_by_comparison(x, function(etts) {
    rows <- lapply(
      x$subgroups[ids %in% etts$ett_id],
      function(g) return(g$irr$rows)
    )
    if (length(rows) == 0L) {
      return(NULL)
    }
    ci <- paste0(" (", x$pct, "% CI)")
    return(.results_table(
      c(
        "Outcome",
        "Horizon",
        "Analysis",
        "Subgroup",
        paste0("IRR", ci),
        "P value for interaction",
        paste0("Ratio of IRRs", ci)
      ),
      unlist(rows)
    ))
  }))
}


#' The subgroup rate ratios and tests that the plan lacks for one ETT
#' @noRd
.results_missing_subgroups <- function(x, e, skips) {
  out <- character(0)
  for (g in x$subgroups) {
    if (g$ett_id != e$ett_id) {
      next
    }
    slots <- paste0(c("subgroup_", "emtest_"), g$variable, "_", g$estimand)
    label <- paste0(
      .TTE_ESTIMANDS[[g$estimand]],
      c(" IRRs by ", " interaction test for "),
      .results_subgroup_name(x$spec, g$variable)
    )
    out <- c(out, stats::setNames(skips[slots], label)[g$irr$missing])
  }
  return(out)
}
