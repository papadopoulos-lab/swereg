# The arm-size and variable-coverage sheets of feasibility.xlsx and
# tables.xlsx. `.write_feasibility_sheets()` in r6_tteplan_feasibility.R
# writes them into both workbooks.

#' The name of the arm-size sheet of the feasibility workbook.
#' @noRd
.SHEET_ARM_SIZES <- "Arm sizes"

#' The flag texts of the arm-size table.
#' @noRd
.ARM_SIZE_FLAGS <- c(
  rarer = "Comparator rarer than intervention: consider reversing the arms",
  short = "Comparator pool short of the target ratio"
)


#' The eligible and enrolled person-trials of each arm, per enrollment
#'
#' Sums the comparator-draw counts of `$get_matching()` over the trials of
#' each enrollment. The intervention arm enters in full. The draw takes
#' `round(ratio * n)` comparators per trial, or every comparator when the
#' pool is smaller, so a comparator pool smaller than the intervention arm
#' can never fill a ratio of 1 or more.
#'
#' @param plan A TTEPlan with s1 counts.
#' @return A data.table with one row per enrollment that stored counts:
#'   `enrollment_id`, `comparison`, `intervention`, `comparator`,
#'   `n_intervention_eligible`, `n_comparator_eligible`,
#'   `ratio_eligible` (comparator per intervention, `NA` when no intervention
#'   person-trial is eligible), `ratio_target`, `n_intervention_enrolled`,
#'   `n_comparator_enrolled`, `comparator_rarer`, `comparator_short` and
#'   `flag`. Zero rows when no enrollment stored counts.
#' @noRd
.tte_arm_sizes <- function(plan) {
  . <- n_intervention_total <- n_comparator_total <- NULL
  n_intervention_enrolled <- n_comparator_enrolled <- enrollment_id <- NULL
  mat <- plan$get_matching()
  empty <- data.table::data.table(
    enrollment_id = character(0),
    comparison = character(0),
    intervention = character(0),
    comparator = character(0),
    n_intervention_eligible = numeric(0),
    n_comparator_eligible = numeric(0),
    ratio_eligible = numeric(0),
    ratio_target = numeric(0),
    n_intervention_enrolled = numeric(0),
    n_comparator_enrolled = numeric(0),
    comparator_rarer = logical(0),
    comparator_short = logical(0),
    flag = character(0)
  )
  if (nrow(mat) == 0L) {
    return(empty)
  }
  agg <- mat[,
    .(
      n_intervention_eligible = sum(n_intervention_total, na.rm = TRUE),
      n_comparator_eligible = sum(n_comparator_total, na.rm = TRUE),
      n_intervention_enrolled = sum(n_intervention_enrolled, na.rm = TRUE),
      n_comparator_enrolled = sum(n_comparator_enrolled, na.rm = TRUE)
    ),
    keyby = enrollment_id
  ]
  rows <- lapply(
    seq_len(nrow(agg)),
    function(i) .tte_arm_size_row(plan, agg, i)
  )
  return(data.table::rbindlist(c(list(empty), rows), use.names = TRUE))
}


#' The spec entry of one enrollment, for the arm-size table
#'
#' @param plan A TTEPlan.
#' @param eid Character(1), an enrollment id.
#' @return The first entry of `plan$spec$enrollments` whose `id` is `eid`, or
#'   `NULL` when none is.
#' @noRd
.tte_arm_size_enrollment <- function(plan, eid) {
  for (enr in plan$spec$enrollments) {
    if (isTRUE(enr$id == eid)) {
      return(enr)
    }
  }
  return(NULL)
}


#' One enrollment of the arm-size table
#'
#' @param plan A TTEPlan.
#' @param agg The summed counts per enrollment, keyed by `enrollment_id`.
#' @param i Integer(1), the row of `agg`.
#' @return A one-row data.table with the columns of `.tte_arm_sizes()`.
#' @noRd
.tte_arm_size_row <- function(plan, agg, i) {
  eid <- agg$enrollment_id[i]
  enr <- .tte_arm_size_enrollment(plan, eid)
  arms <- .lookup_arm_labels(plan$spec, eid)
  ratio <- enr$treatment$implementation$comparator_to_intervention_ratio
  ratio <- if (is.null(ratio)) NA_real_ else as.numeric(ratio)
  n_int <- agg$n_intervention_eligible[i]
  n_cmp <- agg$n_comparator_eligible[i]
  rarer <- n_int > 0 && n_cmp < n_int
  short <- !rarer && n_int > 0 && is.finite(ratio) && n_cmp < ratio * n_int
  flag <- if (rarer) {
    .ARM_SIZE_FLAGS[["rarer"]]
  } else if (short) {
    .ARM_SIZE_FLAGS[["short"]]
  } else {
    ""
  }
  return(data.table::data.table(
    enrollment_id = eid,
    comparison = .enrollment_label(plan, eid),
    intervention = if (is.null(arms)) {
      NA_character_
    } else {
      arms[["intervention"]]
    },
    comparator = if (is.null(arms)) NA_character_ else arms[["comparator"]],
    n_intervention_eligible = n_int,
    n_comparator_eligible = n_cmp,
    ratio_eligible = if (n_int > 0) round(n_cmp / n_int, 2) else NA_real_,
    ratio_target = ratio,
    n_intervention_enrolled = agg$n_intervention_enrolled[i],
    n_comparator_enrolled = agg$n_comparator_enrolled[i],
    comparator_rarer = rarer,
    comparator_short = short,
    flag = flag
  ))
}


#' The level text of a subgroup row for a missing value.
#' @noRd
.SUBGROUP_MISSING_LEVEL <- "missing"


#' Baseline person-trials per arm of each subgroup level
#'
#' `.s3_enrollment_worker()` calls it on the baseline rows of the s1 raw file.
#' A value of `NA` counts as the level `missing`, which follows the other
#' levels. The function stops when a subgroup column is not in `base`.
#'
#' @param base The baseline rows (`tstart == 0`) of one enrollment.
#' @param subgroup_vars Character, the subgroup columns.
#' @param treatment_var Character(1), the treatment column. `TRUE` is the
#'   intervention arm and `FALSE` the comparator arm.
#' @return A data.table with `variable`, `level`, `n_intervention` and
#'   `n_comparator`, in the order of `subgroup_vars`, then of
#'   `sort(unique())`. `NULL` when `subgroup_vars` is empty.
#' @noRd
.tte_subgroup_baseline_counts <- function(base, subgroup_vars, treatment_var) {
  subgroup_vars <- as.character(subgroup_vars)
  if (length(subgroup_vars) == 0L) {
    return(NULL)
  }
  absent <- setdiff(c(subgroup_vars, treatment_var), names(base))
  if (length(absent) > 0L) {
    stop(
      "subgroup counts: the baseline rows hold no column ",
      paste(absent, collapse = ", "),
      ". A subgroup variable MUST be a confounder of the design.",
      call. = FALSE
    )
  }
  tx <- base[[treatment_var]]
  rows <- lapply(subgroup_vars, function(v) {
    # Count on the baseline level. See .tte_subgroup_col().
    x <- as.character(base[[.tte_subgroup_col(base, v)]])
    lv <- sort(unique(x[!is.na(x)]))
    hit <- lapply(lv, function(l) x %in% l)
    if (anyNA(x)) {
      lv <- c(lv, .SUBGROUP_MISSING_LEVEL)
      hit <- c(hit, list(is.na(x)))
    }
    return(data.table::data.table(
      variable = rep(v, length(lv)),
      level = lv,
      n_intervention = vapply(hit, function(h) sum(h & tx %in% TRUE), 1L),
      n_comparator = vapply(hit, function(h) sum(h & tx %in% FALSE), 1L)
    ))
  })
  return(data.table::rbindlist(rows))
}


#' Stop when an enrollment with subgroups has no baseline subgroup counts
#'
#' The Arm sizes sheet and the `missing` rows of the Minimum events sheets
#' read the counts of `.tte_subgroup_baseline_counts()`. An enrollment of a
#' reported ETT with subgroup variables MUST have them. A result stored
#' before s3 counted them holds none.
#'
#' @param plan A TTEPlan.
#' @param subgroup_counts A named list by enrollment id.
#' @param rerun Character(1), the method that stores the counts.
#' @return `invisible(TRUE)`.
#' @noRd
.tte_assert_subgroup_counts <- function(plan, subgroup_counts, rerun) {
  ett <- .plan_ett_reported(plan)
  if (is.null(ett) || !"subgroup_vars" %in% names(ett)) {
    return(invisible(TRUE))
  }
  has_sg <- lengths(lapply(ett$subgroup_vars, unlist)) > 0L
  eids <- unique(as.character(ett$enrollment_id[has_sg]))
  absent <- eids[
    !vapply(
      eids,
      function(e) data.table::is.data.table(subgroup_counts[[e]]),
      logical(1)
    )
  ]
  if (length(absent) > 0L) {
    stop(
      "feasibility sheets: enrollment ",
      paste(absent, collapse = ", "),
      " has subgroup variables, but its results hold no baseline counts ",
      "per subgroup level (subgroup_counts). The results were stored before ",
      "s3 counted them. Rerun ",
      rerun,
      ".",
      call. = FALSE
    )
  }
  return(invisible(TRUE))
}


#' The condition whose absence a computed confounder records
#'
#' `implementation$computed` decides. s1 derives every computed confounder as
#' TRUE when no earlier week in the window holds the source.
#' `.tte_build_confounder_specs()` offers no other meaning.
#'
#' @param spec The study specification.
#' @param variable Character(1), a column.
#' @return Character(1), the confounder name without a leading "No ".
#'   `NULL` when no computed confounder of `spec` has this column.
#' @noRd
.tte_absent_condition <- function(spec, variable) {
  for (conf in spec$confounders) {
    impl <- conf$implementation
    if (isTRUE(impl$computed) && identical(impl$variable, variable)) {
      return(.tte_failure_name(as.character(conf$name %||% variable)))
    }
  }
  return(NULL)
}


#' The specification with each computed confounder under its reader's name
#'
#' Every output that prints the confounders or the subgroups of a study reads
#' them from here. The stored specification keeps the names of the author.
#'
#' @param spec The study specification.
#' @return `spec`. Each computed confounder, and each subgroup on one, has the
#'   name of `.tte_absent_condition()`.
#' @noRd
.tte_reader_spec <- function(spec) {
  for (block in c("confounders", "subgroups")) {
    for (i in seq_along(spec[[block]])) {
      variable <- spec[[block]][[i]]$implementation$variable
      condition <- .tte_absent_condition(spec, variable)
      if (!is.null(condition)) {
        spec[[block]][[i]]$name <- condition
      }
    }
  }
  return(spec)
}


#' A label of the rare-condition decision, as a reader sees it
#'
#' s1b counts the people who have a condition, and it stores the name of the
#' author, which can say "No prior X".
#'
#' @param plan A TTEPlan.
#' @param variable,label Character vectors of one length: the columns and the
#'   stored labels.
#' @return `label`, with the name of `.tte_absent_condition()` for each computed
#'   confounder.
#' @noRd
.tte_sparse_label <- function(plan, variable, label) {
  return(vapply(
    seq_along(variable),
    function(i) {
      return(
        .tte_absent_condition(plan$spec, as.character(variable[i])) %||%
          as.character(label[i])
      )
    },
    character(1)
  ))
}


#' The levels of a variable, as a reader sees them beside its name
#'
#' @param spec The study specification.
#' @param variable Character(1), the column.
#' @param level Character, the stored levels.
#' @return `level`. For a computed confounder, FALSE is "Yes" (the person has
#'   the condition) and TRUE is "No".
#' @noRd
.tte_reader_level <- function(spec, variable, level) {
  if (!is.null(.tte_absent_condition(spec, variable))) {
    level[level %in% "FALSE"] <- "Yes"
    level[level %in% "TRUE"] <- "No"
  }
  return(level)
}


#' The name of a subgroup variable, from the spec
#'
#' @param spec The study specification.
#' @param subgroup_var Character(1), the subgroup column.
#' @return Character(1): the condition of `.tte_absent_condition()` for a
#'   computed confounder. Otherwise `name` of the entry of `spec$subgroups`
#'   whose `implementation$variable` is `subgroup_var`, or `subgroup_var`.
#' @noRd
.tte_subgroup_name <- function(spec, subgroup_var) {
  condition <- .tte_absent_condition(spec, subgroup_var)
  if (!is.null(condition)) {
    return(condition)
  }
  for (s in spec$subgroups) {
    if (identical(s$implementation$variable, subgroup_var)) {
      return(as.character(s$name %||% subgroup_var))
    }
  }
  return(subgroup_var)
}


#' The row label of one subgroup level in the feasibility sheets
#'
#' @param comparison Character(1), the label of the comparison row.
#' @param spec The study specification.
#' @param subgroup_var,level Character(1), the subgroup column and level.
#' @return Character(1), `<comparison> | <subgroup name>: <level>`.
#' @noRd
.tte_subgroup_row_label <- function(comparison, spec, subgroup_var, level) {
  return(paste0(
    comparison,
    " | ",
    .tte_subgroup_name(spec, subgroup_var),
    ": ",
    .tte_reader_level(spec, subgroup_var, level)
  ))
}


#' Write the Arm sizes sheet of the feasibility workbook
#'
#' A flagged row is filled red when the comparator is rarer than the
#' intervention, and yellow when the comparator pool is short of the target
#' ratio. One row per subgroup level follows the row of its enrollment. It
#' shows the enrolled person-trials of that level per arm at baseline. Its
#' eligible and ratio cells read `n/a`, because the sheet computes no
#' per-level eligible counts.
#'
#' @param wb An openxlsx workbook.
#' @param plan A TTEPlan.
#' @param header The header style of the workbook.
#' @param subgroup_counts A named list by enrollment id of the tables of
#'   `.tte_subgroup_baseline_counts()`. An enrollment without a table gets
#'   no subgroup row.
#' @return `invisible(NULL)`.
#' @noRd
.write_arm_sizes_sheet <- function(wb, plan, header, subgroup_counts = list()) {
  sht <- .SHEET_ARM_SIZES
  openxlsx::addWorksheet(wb, sht)
  openxlsx::writeData(
    wb,
    sht,
    "Arm sizes: person-trials eligible for each arm, before the comparator draw"
  )
  openxlsx::addStyle(
    wb,
    sht,
    openxlsx::createStyle(textDecoration = "bold", fontSize = 12),
    rows = 1L,
    cols = 1L
  )
  openxlsx::writeData(
    wb,
    sht,
    paste0(
      "Summed over trials. The draw takes every eligible intervention ",
      "person-trial and up to the target ratio of comparators per trial. ",
      "When the comparator is rarer than the intervention, reversing the arms ",
      "lets the draw fill the ratio."
    ),
    startRow = 2L
  )
  tab <- .tte_arm_sizes(plan)
  if (nrow(tab) == 0L) {
    openxlsx::writeData(wb, sht, "(no comparator-draw counts)", startRow = 4L)
    return(invisible(NULL))
  }
  out <- data.table::data.table(
    Enrollment = tab$enrollment_id,
    Comparison = tab$comparison,
    Intervention = tab$intervention,
    Comparator = tab$comparator,
    `Eligible intervention person-trials` = tab$n_intervention_eligible,
    `Eligible comparator person-trials` = tab$n_comparator_eligible,
    `Comparators per intervention (eligible)` = tab$ratio_eligible,
    `Comparators per intervention (target)` = tab$ratio_target,
    `Enrolled intervention person-trials` = tab$n_intervention_enrolled,
    `Enrolled comparator person-trials` = tab$n_comparator_enrolled,
    Flag = tab$flag
  )
  rows <- .arm_sizes_with_levels(out, tab, plan, subgroup_counts)
  out <- rows$out
  parent <- rows$parent
  openxlsx::writeData(wb, sht, out, startRow = 4L, headerStyle = header)
  .arm_sizes_level_notes(wb, sht, out, parent)
  .arm_sizes_fills(wb, sht, out, tab, parent)
  openxlsx::setColWidths(
    wb,
    sht,
    cols = seq_len(ncol(out)),
    widths = c(12, 50, 30, 30, rep(16, 6), 40)
  )
  return(invisible(NULL))
}


# The rows of the Arm sizes sheet: one row per subgroup level below the row
# of its enrollment. Returns a list with `out`, the rows, and `parent`. Each
# element of `parent` is the row of `tab` that a sheet row shows, or `NA` on
# a level row.
.arm_sizes_with_levels <- function(out, tab, plan, subgroup_counts) {
  pieces <- list()
  parent <- integer(0)
  for (i in seq_len(nrow(tab))) {
    pieces[[length(pieces) + 1L]] <- out[i]
    parent <- c(parent, i)
    sc <- subgroup_counts[[tab$enrollment_id[i]]]
    if (!data.table::is.data.table(sc) || nrow(sc) == 0L) {
      next
    }
    pieces[[length(pieces) + 1L]] <- .arm_sizes_level_rows(
      out,
      i,
      tab,
      plan,
      sc
    )
    parent <- c(parent, rep(NA_integer_, nrow(sc)))
  }
  return(list(out = data.table::rbindlist(pieces), parent = parent))
}


# The subgroup level rows below row `i` of the Arm sizes sheet, one per row
# of the subgroup counts `sc`. The eligible and ratio cells are `NA`.
.arm_sizes_level_rows <- function(out, i, tab, plan, sc) {
  lv <- out[rep(i, nrow(sc))]
  data.table::set(lv, j = "Enrollment", value = "")
  data.table::set(
    lv,
    j = "Comparison",
    value = vapply(
      seq_len(nrow(sc)),
      function(k) {
        return(.tte_subgroup_row_label(
          tab$comparison[i],
          plan$spec,
          sc$variable[k],
          sc$level[k]
        ))
      },
      character(1)
    )
  )
  for (j in 5:8) {
    data.table::set(lv, j = j, value = NA_real_)
  }
  data.table::set(lv, j = 9L, value = as.numeric(sc$n_intervention))
  data.table::set(lv, j = 10L, value = as.numeric(sc$n_comparator))
  data.table::set(lv, j = "Flag", value = "")
  return(lv)
}


# The note below the Arm sizes table, and `n/a` in the eligible and ratio
# cells of each level row. A sheet without level rows gets neither.
.arm_sizes_level_notes <- function(wb, sht, out, parent) {
  na_rows <- which(is.na(parent))
  if (length(na_rows) > 0L) {
    # The note on the level rows is the row below the table, so the rows
    # above the table stay as they are without subgroups.
    openxlsx::writeData(
      wb,
      sht,
      paste0(
        "A row with \" | \" counts the enrolled person-trials of one subgroup ",
        "level per arm at baseline, from the s1 raw file. Per-level eligible ",
        "person-trials are not computed, so those cells read n/a. The level ",
        .SUBGROUP_MISSING_LEVEL,
        " counts the person-trials with no value."
      ),
      startRow = 5L + nrow(out)
    )
    for (r in na_rows) {
      openxlsx::writeData(
        wb,
        sht,
        t(rep("n/a", 4L)),
        startRow = 4L + r,
        startCol = 5L,
        colNames = FALSE
      )
    }
  }
  return(invisible(NULL))
}


# The fills of the flagged rows of the Arm sizes sheet: red when the
# comparator is rarer, yellow when the comparator pool is short. A level row
# has no fill.
.arm_sizes_fills <- function(wb, sht, out, tab, parent) {
  fills <- list(
    rarer = openxlsx::createStyle(fgFill = "#F4B6B6"),
    short = openxlsx::createStyle(fgFill = "#FFE699")
  )
  for (k in names(fills)) {
    hit <- which(parent %in% which(tab[[paste0("comparator_", k)]]))
    if (length(hit) > 0L) {
      openxlsx::addStyle(
        wb,
        sht,
        fills[[k]],
        rows = 4L + hit,
        cols = seq_len(ncol(out)),
        gridExpand = TRUE
      )
    }
  }
  return(invisible(NULL))
}


#' Name every enrollment whose comparator is rarer than its intervention
#'
#' @param tab The table of `.tte_arm_sizes()`.
#' @return `invisible(NULL)`.
#' @noRd
.arm_sizes_report <- function(tab) {
  rarer <- tab$enrollment_id[tab$comparator_rarer]
  short <- tab$enrollment_id[tab$comparator_short]
  if (length(rarer) > 0L) {
    cat(sprintf(
      "feasibility: the comparator is rarer than the intervention in %d of %d enrollments; consider reversing the arms: %s\n",
      length(rarer),
      nrow(tab),
      paste(rarer, collapse = ", ")
    ))
  }
  if (length(short) > 0L) {
    cat(sprintf(
      "feasibility: the comparator pool is short of the target ratio in %d of %d enrollments: %s\n",
      length(short),
      nrow(tab),
      paste(short, collapse = ", ")
    ))
  }
  return(invisible(NULL))
}


# ---- Variable coverage --------------------------------------------------------
#
# Two sheets answer "does the data hold what the spec asks for?". The first
# reads the skeleton summary that `$process_skeletons()` writes, so it covers
# the whole raw dataset and runs no new pass over the skeletons. The second
# reads what s1 to s3 stored for each enrollment and ETT: the persons each
# eligibility criterion removed, the baseline counts of each confounder per
# arm, and the minimum-events verdict of each outcome.

#' The names of the two coverage sheets.
#' @noRd
.SHEET_COVERAGE_RAW <- "Coverage (whole dataset)"

#' @noRd
.SHEET_COVERAGE_ETT <- "Coverage (ETT)"

#' The flag texts of the coverage sheets.
#' @noRd
.COVERAGE_FLAGS <- c(
  absent = "Not in the data: 0 persons",
  rare = "Fewer than 5 persons",
  arm_absent = "0 in an arm",
  arm_rare = "Fewer than 5 in an arm",
  removes_nobody = "Removes nobody",
  no_cut = "Passes no cut, not even 1 expected event per arm per year"
)

#' Show a count, with 1 to 4 written as `<5`.
#' @noRd
.coverage_count <- function(n) {
  out <- format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
  out[is.na(n)] <- ""
  out[!is.na(n) & n > 0 & n < 5] <- "<5"
  return(out)
}


#' Every skeleton column the spec reads, with its role
#'
#' @param spec A spec from `tteplan_read_spec()`.
#' @return A data.table with one row per item and column: `scope` (`"All"` or
#'   an enrollment id), `role`, `name`, `variable` (the column the pipeline
#'   reads, or the derived confounder), `column` (a skeleton column that the
#'   summary counts) and `level` (a level of a character column, or `NA`).
#' @noRd
.tte_spec_columns <- function(spec) {
  rows <- c(
    .tte_spec_columns_rule_rows(spec$outcomes, "All", "Outcome"),
    .tte_spec_columns_rule_rows(
      spec$inclusion_criteria$criteria,
      "All",
      "Inclusion"
    ),
    .tte_spec_columns_rule_rows(spec$exclusion_criteria, "All", "Exclusion"),
    .tte_spec_columns_confounder_rows(spec)
  )
  for (enr in spec$enrollments) {
    rows <- c(rows, .tte_spec_columns_enrollment_rows(enr))
  }
  if (length(rows) == 0L) {
    return(data.table::data.table(
      scope = character(0),
      role = character(0),
      name = character(0),
      variable = character(0),
      column = character(0),
      level = character(0)
    ))
  }
  return(unique(data.table::rbindlist(rows)))
}


#' Read the live skeleton summary of the plan's study
#'
#' A study held as a plain list is read by exact name: `$` on a list matches
#' a partial name, so `$summary` would return a `summary_table` element.
#'
#' @param plan A TTEPlan.
#' @return The summary list, or `NULL` when the study, its `summary.qs2` or a
#'   list summary is absent.
#' @noRd
.tte_live_skeleton_summary <- function(plan) {
  study <- plan$registrystudy
  s <- tryCatch(
    suppressMessages(
      if (is.environment(study)) {
        study$summary
      } else {
        study[["summary", exact = TRUE]]
      }
    ),
    error = function(e) NULL
  )
  if (!is.list(s)) {
    return(NULL)
  }
  return(s)
}


#' Refuse a skeleton summary that a reclean left incomplete
#'
#' s0 calls this from `tteplan_from_spec_and_registrystudy()`. An incomplete
#' summary means a reclean has not finished, so the skeletons are a mix of two
#' builds. s1 to s3 run as queued Slurm jobs and never stop on it.
#'
#' @param study A RegistryStudy, or `NULL`.
#' @return `NULL`, invisibly. Stops when the summary exists and is incomplete.
#' @noRd
.tte_check_skeleton_summary <- function(study) {
  s <- .tte_live_skeleton_summary(list(registrystudy = study))
  if (!is.null(s) && isFALSE(s$meta$is_complete)) {
    stop(
      "tteplan_from_spec_and_registrystudy(): the skeleton summary is incomplete (",
      s$meta$n_batches_present %||% "?",
      " of ",
      s$meta$n_batches_expected %||% "?",
      " batches). A reclean has not finished. Let it finish, then rerun s0.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}


#' Freeze the skeleton summary at the start of s1
#'
#' s1 never stops here: it runs as a queued Slurm job, and s0 refuses an
#' incomplete summary. The frozen copy records `is_complete`, so the Coverage
#' sheet can say when a reclean was running as s1 froze it.
#'
#' @param plan A TTEPlan.
#' @return A list of `columns`, `built_at`, `swereg_version`, `is_complete`
#'   and `packages`, or `NULL` when the study has no summary. `packages` holds
#'   the package versions of each build step, from
#'   `.group_skeleton_packages()`. It is `NULL` when a swereg before 27.3.48
#'   wrote the summary.
#' @noRd
.tte_freeze_skeleton_summary <- function(plan) {
  s <- .tte_live_skeleton_summary(plan)
  if (is.null(s) || is.null(s$columns)) {
    return(NULL)
  }
  return(list(
    columns = data.table::copy(data.table::as.data.table(s$columns)),
    built_at = s$meta$built_at %||% NA,
    swereg_version = s$meta$swereg_version %||% NA_character_,
    is_complete = !isFALSE(s$meta$is_complete),
    packages = s[["packages", exact = TRUE]]
  ))
}


#' What the spec reads that the whole dataset does not hold
#'
#' Reads the whole-dataset coverage of `.tte_coverage_raw()`. A column is
#' absent when it holds 0 persons; a count of 1 to 4 counts as present.
#'
#' @param plan A TTEPlan.
#' @return A list: `outcomes`, the names of the outcomes whose columns hold
#'   0 persons, and `enrollments`, the ids of the enrollments with an
#'   inclusion criterion, exclusion criterion or confounder whose column holds
#'   0 persons.
#' @noRd
.tte_not_in_data <- function(plan) {
  n_persons <- NULL
  out <- list(outcomes = character(0), enrollments = character(0))
  tab <- .tte_coverage_raw(plan)$table
  if (is.null(tab) || nrow(tab) == 0L) {
    return(out)
  }
  tab <- tab[!is.na(tab$n_persons)]
  by_col <- tab[,
    list(n = max(n_persons)),
    by = c("scope", "role", "name", "column")
  ]
  absent <- by_col[by_col$n == 0]
  out$outcomes <- unique(absent$name[absent$role == "Outcome"])
  crit <- absent[
    absent$role %in%
      c("Inclusion", "Exclusion") |
      startsWith(absent$role, "Confounder")
  ]
  ids <- vapply(
    plan$spec$enrollments,
    function(e) as.character(e$id),
    character(1)
  )
  out$enrollments <- if (any(crit$scope == "All")) {
    ids
  } else {
    intersect(ids, unique(crit$scope))
  }
  return(out)
}


#' The whole-dataset coverage of every column the spec reads
#'
#' @param plan A TTEPlan.
#' @param summary_columns The `columns` table of a skeleton summary, or
#'   `NULL`. The default reads the summary that s1 froze in
#'   `plan$skeleton_summary`, and otherwise the live summary of the study.
#' @return A list: `table`, one row per row of `.tte_spec_columns()` with
#'   `n_persons` (`NA` when the summary does not count the column), `flag`
#'   and `rare_rule`; `built_at`, the time the summary was built, or `NA`;
#'   and `source`, a sentence that says which summary the counts come from.
#' @noRd
.tte_coverage_raw <- function(plan, summary_columns = NULL) {
  built_at <- NA
  source <- ""
  if (is.null(summary_columns)) {
    found <- .tte_coverage_summary(plan)
    summary_columns <- found$columns
    built_at <- found$built_at
    source <- found$source
  }
  tab <- .tte_spec_columns(.tte_reader_spec(plan$spec))
  if (is.null(summary_columns) || nrow(tab) == 0L) {
    return(list(table = NULL, built_at = built_at, source = source))
  }
  tab <- .tte_coverage_flags(tab, summary_columns)
  tab <- .tte_coverage_rare_rule(tab, plan)
  return(list(table = tab, built_at = built_at, source = source))
}


#' The skeleton summary that the coverage counts come from
#'
#' @param plan A TTEPlan.
#' @return A list of three elements:
#'   - `columns`: the `columns` table of the summary that s1 froze in
#'     `plan$skeleton_summary`, else of the live summary, else `NULL`.
#'   - `built_at`: the time that summary was built, or `NA`.
#'   - `source`: the sentence of `.tte_coverage_raw()`, or `""`.
#' @noRd
.tte_coverage_summary <- function(plan) {
  columns <- NULL
  built_at <- NA
  source <- ""
  frozen <- plan$skeleton_summary
  live <- .tte_live_skeleton_summary(plan)
  live_at <- live$meta$built_at %||% NA
  if (!is.null(frozen$columns)) {
    columns <- frozen$columns
    built_at <- frozen$built_at %||% NA
    source <- .tte_coverage_frozen_source(frozen, built_at, live_at)
  } else if (!is.null(live$columns)) {
    columns <- live$columns
    built_at <- live_at
    source <- "From the live skeleton summary: s1 froze none"
  }
  return(list(columns = columns, built_at = built_at, source = source))
}


#' The source sentence of a frozen skeleton summary
#'
#' @param frozen The skeleton summary that s1 froze.
#' @param built_at The time `frozen` was built, or `NA`.
#' @param live_at The time the live summary was built, or `NA`.
#' @return A character scalar. It says when the frozen summary was
#'   incomplete, and when a newer summary is on disk.
#' @noRd
.tte_coverage_frozen_source <- function(frozen, built_at, live_at) {
  source <- "From the skeleton summary that s1 froze"
  if (isFALSE(frozen$is_complete)) {
    source <- paste0(
      source,
      ". That summary was incomplete when s1 froze it: a reclean was ",
      "running, so some counts may be missing"
    )
  }
  if (!is.na(live_at) && !is.na(built_at) && live_at > built_at) {
    source <- paste0(
      source,
      ". A newer summary is on disk, built ",
      format(live_at, "%Y-%m-%d %H:%M"),
      ": a reclean ran after s1, so these counts may not match the ",
      "current skeletons"
    )
  }
  return(source)
}


#' Add the person counts and their flags to the coverage table
#'
#' @param tab The table of `.tte_spec_columns()`.
#' @param summary_columns The `columns` table of a skeleton summary.
#' @return `tab` with `n_persons` (`NA` when the summary does not count the
#'   column) and `flag`.
#' @noRd
.tte_coverage_flags <- function(tab, summary_columns) {
  n_persons <- flag <- NULL
  counts <- stats::setNames(
    as.numeric(summary_columns$n_persons_with),
    as.character(summary_columns$column_name)
  )
  key <- ifelse(
    is.na(tab$level),
    tab$column,
    paste0(tab$column, "=", tab$level)
  )
  n <- unname(counts[key])
  # A level the summary does not hold, of a column it counts by level, is a
  # level with no person.
  by_level <- unique(sub("=.*$", "", grep("=", names(counts), value = TRUE)))
  n[is.na(n) & !is.na(tab$level) & tab$column %in% by_level] <- 0
  tab[, n_persons := n]
  tab[,
    flag := data.table::fifelse(
      is.na(n_persons),
      "",
      data.table::fifelse(
        n_persons == 0,
        .COVERAGE_FLAGS[["absent"]],
        data.table::fifelse(n_persons < 5, .COVERAGE_FLAGS[["rare"]], "")
      )
    )
  ]
  return(tab)
}


#' Add the rare-condition rule to the coverage table
#'
#' The rare-condition rule turns a candidate into an exclusion when its
#' smallest arm holds fewer than min_n persons. A candidate held by fewer
#' than min_n persons in the whole dataset always becomes one.
#'
#' @param tab The table of `.tte_coverage_flags()`.
#' @param plan A TTEPlan.
#' @return `tab` with `rare_rule`.
#' @noRd
.tte_coverage_rare_rule <- function(tab, plan) {
  rare_rule <- NULL
  min_n <- plan$spec$rare_condition_rule$min_n
  dec <- plan$sparse_decision
  tab[, rare_rule := ""]
  if (!is.null(min_n)) {
    for (v in unique(tab$variable[grepl("rare-condition", tab$role)])) {
      i <- which(tab$variable == v & grepl("rare-condition", tab$role))
      txt <- .tte_coverage_rare_text(tab$n_persons[i], min_n, v, dec)
      tab[i, rare_rule := txt]
    }
  }
  return(tab)
}


#' The rare-condition rule text of one candidate
#'
#' @param n The person counts of the rows of the candidate.
#' @param min_n The `min_n` of the rare-condition rule.
#' @param v The variable of the candidate.
#' @param dec The s1b decisions of the plan, or `NULL`.
#' @return A character scalar.
#' @noRd
.tte_coverage_rare_text <- function(n, min_n, v, dec) {
  tot <- sum(n, na.rm = TRUE)
  txt <- if (all(!is.na(n)) && tot == 0) {
    "Becomes an exclusion that removes nobody"
  } else if (all(!is.na(n)) && tot < min_n) {
    paste0(
      "Certain exclusion: fewer than ",
      min_n,
      " persons in the whole dataset"
    )
  } else {
    "Decided at s1b from the eligible population"
  }
  if (data.table::is.data.table(dec) && v %in% dec$variable) {
    txt <- paste0(
      txt,
      "; s1b decision: ",
      dec$decision[match(v, dec$variable)]
    )
  }
  return(txt)
}


#' Baseline counts of each confounder per arm, from one enrollment
#'
#' Reads the baseline rows of an enrollment object. Each confounder is read
#' from its entry-window snapshot `.tte_entry__<v>`, the baseline value that
#' IPW and Table 1 use, when the baseline rows hold that column. A confounder
#' without one is read from its own column. A logical confounder counts its
#' `TRUE` rows, a character or factor confounder each level, and a numeric
#' one its non-missing rows. Every count is of person-trials.
#'
#' @param enrollment A TTEEnrollment, from the raw s1 file.
#' @return A data.table with `variable`, `level`, `n_intervention` and
#'   `n_comparator`, or `NULL` when the object holds no design.
#' @noRd
.tte_confounder_coverage <- function(enrollment) {
  des <- enrollment$design
  d <- enrollment$data
  if (is.null(des) || is.null(d)) {
    return(NULL)
  }
  base <- d[d[[des$tstart_var]] == 0]
  tx <- base[[des$treatment_var]] == TRUE
  tx[is.na(tx)] <- FALSE
  rows <- list()
  for (v in intersect(des$confounder_vars, names(base))) {
    # Read the entry snapshot `.tte_entry__<v>`, the baseline value IPW
    # and Table 1 use. A confounder without one reads its own column.
    x <- base[[.tte_subgroup_col(base, v)]]
    rows <- c(rows, .confounder_coverage_rows(v, x, tx))
  }
  if (length(rows) == 0L) {
    return(NULL)
  }
  return(data.table::rbindlist(rows))
}


# The one-row data.tables of confounder `v` for `.tte_confounder_coverage()`.
# `x` holds its baseline values, and `tx` is TRUE on an intervention row. A
# logical confounder gives one row, for TRUE. A character or factor
# confounder gives one row per level. Any other type gives one row, for its
# non-missing values.
.confounder_coverage_rows <- function(v, x, tx) {
  one <- function(level, hit) {
    return(data.table::data.table(
      variable = v,
      level = level,
      n_intervention = sum(hit & tx),
      n_comparator = sum(hit & !tx)
    ))
  }
  if (is.logical(x)) {
    return(list(one("TRUE", x %in% TRUE)))
  }
  if (is.character(x) || is.factor(x)) {
    x <- as.character(x)
    return(lapply(sort(unique(stats::na.omit(x))), function(lv) {
      return(one(lv, x %in% lv))
    }))
  }
  return(list(one("(non-missing)", !is.na(x))))
}


#' The coverage of each enrollment and ETT
#'
#' @param plan A TTEPlan.
#' @param coverage A named list by enrollment id of the tables of
#'   `.tte_confounder_coverage()`.
#' @param records A list keyed by ETT id: the per-protocol horizon records.
#' @return A data.table with `enrollment_id`, `ett_id`, `section`, `name`,
#'   `variable`, `level`, `intervention`, `comparator`, `persons`, `flag`
#'   and `note`, all character.
#' @noRd
.tte_coverage_ett <- function(plan, coverage, records) {
  enrollment_id <- section <- NULL
  # The sections in the order the table shows them. Each helper returns a
  # list of one-row data.tables.
  rows <- .coverage_ett_eligibility(plan$get_attrition())
  conf <- .coverage_ett_confounder_meta(plan$spec)
  dec <- plan$sparse_decision
  rows <- c(
    rows,
    .coverage_ett_confounders(coverage, conf, dec),
    .coverage_ett_rare(plan$sparse_counts, conf$name, dec),
    .coverage_ett_outcomes(plan$ett, records)
  )
  if (length(rows) == 0L) {
    return(NULL)
  }
  out <- data.table::rbindlist(rows, use.names = TRUE)
  for (i in which(out$section == "Confounder at baseline")) {
    shown <- .tte_reader_level(plan$spec, out$variable[i], out$level[i])
    data.table::set(out, i, "level", shown)
  }
  section_order <- c(
    "Eligibility",
    "Confounder at baseline",
    "Rare-condition candidate",
    "Outcome"
  )
  out <- out[order(enrollment_id, match(section, section_order))]
  return(out)
}


#' One row of the Coverage (ETT) table
#' @noRd
.coverage_ett_row <- function(...) {
  return(list(data.table::data.table(...)))
}


#' The flag of a count per arm: 0 in an arm, fewer than 5, or none
#' @noRd
.coverage_arm_flag <- function(ni, nc) {
  if (min(ni, nc) == 0) {
    return(.COVERAGE_FLAGS[["arm_absent"]])
  }
  if (min(ni, nc) < 5) {
    return(.COVERAGE_FLAGS[["arm_rare"]])
  }
  return("")
}


#' Whether the rare-condition rule made a variable an exclusion
#' @noRd
.coverage_rule_excluded <- function(dec, v) {
  return(
    data.table::is.data.table(dec) &&
      v %in% dec$variable &&
      identical(dec$decision[match(v, dec$variable)], "excluded")
  )
}


#' The Eligibility rows of the Coverage (ETT) table
#'
#' The persons each criterion removed, after the criteria above it. The
#' global rows count persons across trials.
#'
#' @param att The attrition table of `plan$get_attrition()`.
#' @return A list of one-row data.tables.
#' @noRd
.coverage_ett_eligibility <- function(att) {
  enrollment_period_id <- enrollment_id <- step_order <- NULL
  rows <- list()
  if (nrow(att) == 0L) {
    return(rows)
  }
  glob <- att[is.na(enrollment_period_id)]
  for (eid in unique(glob$enrollment_id)) {
    g <- glob[enrollment_id == eid][order(step_order)]
    if (nrow(g) < 2L) {
      next
    }
    for (k in 2:nrow(g)) {
      removed <- g$n_persons[k - 1L] - g$n_persons[k]
      rows <- c(
        rows,
        .coverage_ett_row(
          enrollment_id = eid,
          ett_id = "",
          section = "Eligibility",
          name = g$step_name[k],
          variable = "",
          level = "",
          intervention = .coverage_count(
            g$n_arm_intervention[k - 1L] - g$n_arm_intervention[k]
          ),
          comparator = .coverage_count(
            g$n_arm_comparator[k - 1L] - g$n_arm_comparator[k]
          ),
          persons = .coverage_count(removed),
          flag = if (isTRUE(removed == 0)) {
            .COVERAGE_FLAGS[["removes_nobody"]]
          } else {
            ""
          },
          note = "Removed by this criterion, after the criteria above it"
        )
      )
    }
  }
  return(rows)
}


#' The name and the declared categories of each confounder variable
#'
#' @param spec The parsed specification list.
#' @return A list with `name` and `cats`, each a list by variable.
#' @noRd
.coverage_ett_confounder_meta <- function(spec) {
  conf_name <- list()
  conf_cats <- list()
  for (cf in spec$confounders) {
    v <- as.character(cf$implementation[["variable"]] %||% NA_character_)[1L]
    if (!is.na(v)) {
      conf_name[[v]] <- .tte_absent_condition(spec, v) %||% cf$name
      conf_cats[[v]] <- as.character(unlist(cf$categories))
    }
  }
  return(list(name = conf_name, cats = conf_cats))
}


#' Add a 0 row for each declared category that no baseline row holds
#'
#' @param cov The baseline counts of one enrollment.
#' @param conf_cats The declared categories, a list by variable.
#' @return `cov` with the added rows.
#' @noRd
.coverage_ett_fill_categories <- function(cov, conf_cats) {
  for (v in unique(cov$variable)) {
    cats <- conf_cats[[v]]
    if (length(cats) == 0L) {
      next
    }
    miss <- setdiff(cats, cov$level[cov$variable == v])
    if (length(miss) > 0L) {
      cov <- data.table::rbindlist(list(
        cov,
        data.table::data.table(
          variable = v,
          level = miss,
          n_intervention = 0,
          n_comparator = 0
        )
      ))
    }
  }
  return(cov)
}


#' The Confounder at baseline rows of the Coverage (ETT) table
#'
#' The person-trials per arm at baseline. A declared category that no
#' baseline row holds counts 0.
#'
#' @param coverage A named list by enrollment id of the tables of
#'   `.tte_confounder_coverage()`.
#' @param conf The list of `.coverage_ett_confounder_meta()`.
#' @param dec The frozen decision of the rare-condition rule, or `NULL`.
#' @return A list of one-row data.tables.
#' @noRd
.coverage_ett_confounders <- function(coverage, conf, dec) {
  rows <- list()
  for (eid in names(coverage)) {
    cov <- coverage[[eid]]
    if (!data.table::is.data.table(cov) || nrow(cov) == 0L) {
      next
    }
    cov <- .coverage_ett_fill_categories(cov, conf$cats)
    for (i in seq_len(nrow(cov))) {
      rows <- c(rows, .coverage_ett_confounder_row(eid, cov, i, conf$name, dec))
    }
  }
  return(rows)
}


#' One Confounder at baseline row: row `i` of the baseline counts `cov`
#' @noRd
.coverage_ett_confounder_row <- function(eid, cov, i, conf_name, dec) {
  v <- cov$variable[i]
  ni <- cov$n_intervention[i]
  nc <- cov$n_comparator[i]
  excluded <- .coverage_rule_excluded(dec, v)
  flag <- if (excluded || cov$level[i] == "(non-missing)") {
    ""
  } else {
    .coverage_arm_flag(ni, nc)
  }
  return(.coverage_ett_row(
    enrollment_id = eid,
    ett_id = "",
    section = "Confounder at baseline",
    name = as.character(conf_name[[v]] %||% v),
    variable = v,
    level = cov$level[i],
    intervention = .coverage_count(ni),
    comparator = .coverage_count(nc),
    persons = "",
    flag = flag,
    note = if (excluded) {
      "The rare-condition rule made it an exclusion, so no baseline row has the condition"
    } else {
      "Person-trials at baseline, before imputation"
    }
  ))
}


#' The Rare-condition candidate rows of the Coverage (ETT) table
#'
#' The s1b baseline counts of every enrollment. A candidate the rule excluded
#' has left the confounder set, so the baseline rows cannot show it.
#'
#' @param sc The table `plan$sparse_counts`, or `NULL`.
#' @param conf_name The confounder names, a list by variable.
#' @param dec The frozen decision of the rare-condition rule, or `NULL`.
#' @return A list of one-row data.tables.
#' @noRd
.coverage_ett_rare <- function(sc, conf_name, dec) {
  rows <- list()
  if (!data.table::is.data.table(sc) || nrow(sc) == 0L) {
    return(rows)
  }
  for (eid in unique(sc$enrollment_id)) {
    for (v in unique(sc$variable[sc$enrollment_id == eid])) {
      rows <- c(rows, .coverage_ett_rare_row(sc, eid, v, conf_name, dec))
    }
  }
  return(rows)
}


#' One Rare-condition candidate row, or none
#'
#' A candidate with other than one count per arm gives no row.
#' @noRd
.coverage_ett_rare_row <- function(sc, eid, v, conf_name, dec) {
  hit <- sc$enrollment_id == eid & sc$variable == v
  ni <- sc$n_persons[hit & sc$arm == "intervention"]
  nc <- sc$n_persons[hit & sc$arm == "comparator"]
  if (length(ni) != 1L || length(nc) != 1L) {
    return(list())
  }
  excluded <- .coverage_rule_excluded(dec, v)
  return(.coverage_ett_row(
    enrollment_id = eid,
    ett_id = "",
    section = "Rare-condition candidate",
    name = as.character(conf_name[[v]] %||% v),
    variable = v,
    # The s1b counts are the persons who have the condition.
    level = "Yes",
    intervention = .coverage_count(ni),
    comparator = .coverage_count(nc),
    persons = "",
    flag = .coverage_arm_flag(ni, nc),
    note = paste0(
      "Persons at baseline before the comparator draw (s1b). Rule: ",
      if (excluded) "excluded in every comparison" else "adjusted for"
    )
  ))
}


#' The Outcome rows of the Coverage (ETT) table
#'
#' The minimum-events verdict at the horizon of each ETT.
#'
#' @param ett The ETT table `plan$ett`.
#' @param records A list keyed by ETT id: the per-protocol horizon records.
#' @return A list of one-row data.tables.
#' @noRd
.coverage_ett_outcomes <- function(ett, records) {
  rows <- list()
  for (eid_ett in names(records)) {
    rec <- records[[eid_ett]]
    j <- match(eid_ett, ett$ett_id)
    if (is.na(j) || !is.list(rec)) {
      next
    }
    cut <- rec$max_passing_cut
    no_cut <- length(cut) == 1L && is.na(cut)
    rows <- c(
      rows,
      .coverage_ett_row(
        enrollment_id = as.character(ett$enrollment_id[j]),
        ett_id = eid_ett,
        section = "Outcome",
        name = as.character(ett$outcome_name[j] %||% ett$outcome_var[j]),
        variable = as.character(ett$outcome_var[j]),
        level = paste0(ett$follow_up[j], " weeks"),
        intervention = "",
        comparator = "",
        persons = "",
        flag = if (no_cut) .COVERAGE_FLAGS[["no_cut"]] else "",
        note = paste0(
          "Largest passing cut: ",
          if (length(cut) == 1L && !is.na(cut)) format(cut) else "none",
          "; ",
          rec$status %||% ""
        )
      )
    )
  }
  return(rows)
}


#' Fill the rows of a sheet that carry a red or a yellow flag
#' @noRd
.coverage_fill <- function(wb, sht, flags, start_row, n_col) {
  red <- c(
    .COVERAGE_FLAGS[["absent"]],
    .COVERAGE_FLAGS[["arm_absent"]],
    .COVERAGE_FLAGS[["removes_nobody"]],
    .COVERAGE_FLAGS[["no_cut"]]
  )
  fills <- list(
    red = list(hit = which(flags %in% red), fill = "#F4B6B6"),
    yellow = list(
      hit = which(nzchar(flags) & !flags %in% red),
      fill = "#FFE699"
    )
  )
  for (f in fills) {
    if (length(f$hit) > 0L) {
      openxlsx::addStyle(
        wb,
        sht,
        openxlsx::createStyle(fgFill = f$fill),
        rows = start_row + f$hit,
        cols = seq_len(n_col),
        gridExpand = TRUE
      )
    }
  }
  return(invisible(NULL))
}


#' Write the two coverage sheets of the feasibility workbook
#'
#' @param wb An openxlsx workbook.
#' @param plan A TTEPlan.
#' @param coverage A named list by enrollment id of the tables of
#'   `.tte_confounder_coverage()`.
#' @param records A list keyed by ETT id: the per-protocol horizon records.
#' @param header The header style of the workbook.
#' @return `invisible(NULL)`.
#' @noRd
.write_coverage_sheets <- function(wb, plan, coverage, records, header) {
  bold <- openxlsx::createStyle(textDecoration = "bold", fontSize = 12)

  sht <- .SHEET_COVERAGE_RAW
  openxlsx::addWorksheet(wb, sht)
  openxlsx::writeData(
    wb,
    sht,
    "Coverage in the whole dataset: persons with each skeleton column the specification reads"
  )
  openxlsx::addStyle(wb, sht, bold, rows = 1L, cols = 1L)
  raw <- .tte_coverage_raw(plan)
  openxlsx::writeData(
    wb,
    sht,
    paste0(
      if (nzchar(raw$source)) raw$source else "From the skeleton summary",
      if (!is.na(raw$built_at)) {
        paste0(", built ", format(raw$built_at, "%Y-%m-%d %H:%M"))
      } else {
        ""
      },
      ". Every person in the skeleton, over every week, before any ",
      "eligibility, and blind to arm. A column with 0 persons is not in the ",
      "data delivery or is coded wrongly. An empty count is a column the ",
      "summary does not count, such as a numeric column. 1 to 4 show as <5."
    ),
    startRow = 2L
  )
  tab <- raw$table
  if (is.null(tab)) {
    openxlsx::writeData(wb, sht, "(no skeleton summary found)", startRow = 4L)
  } else {
    out <- data.table::data.table(
      Scope = tab$scope,
      Role = tab$role,
      Name = tab$name,
      `Skeleton column` = tab$column,
      Level = data.table::fifelse(is.na(tab$level), "", tab$level),
      Persons = .coverage_count(tab$n_persons),
      Flag = tab$flag,
      `Rare-condition rule` = tab$rare_rule
    )
    openxlsx::writeData(wb, sht, out, startRow = 4L, headerStyle = header)
    .coverage_fill(wb, sht, tab$flag, 4L, ncol(out))
    openxlsx::setColWidths(
      wb,
      sht,
      cols = seq_len(ncol(out)),
      widths = c(10, 24, 60, 40, 24, 12, 30, 50)
    )
  }

  sht <- .SHEET_COVERAGE_ETT
  openxlsx::addWorksheet(wb, sht)
  openxlsx::writeData(
    wb,
    sht,
    "Coverage in each enrollment and ETT"
  )
  openxlsx::addStyle(wb, sht, bold, rows = 1L, cols = 1L)
  openxlsx::writeData(
    wb,
    sht,
    paste0(
      "Eligibility: persons each criterion removed, after the criteria above ",
      "it, with the person-trials per arm. Confounder at baseline: ",
      "person-trials per arm at time zero, from the s1 raw file. Outcome: ",
      "the largest cut of the minimum-events rule that the per-protocol ",
      "estimate passes at the horizon of the ETT. 1 to 4 show as <5."
    ),
    startRow = 2L
  )
  ett_tab <- .tte_coverage_ett(plan, coverage, records)
  if (is.null(ett_tab)) {
    openxlsx::writeData(wb, sht, "(no stored counts)", startRow = 4L)
  } else {
    out <- data.table::data.table(
      Enrollment = ett_tab$enrollment_id,
      ETT = ett_tab$ett_id,
      Section = ett_tab$section,
      Name = ett_tab$name,
      Variable = ett_tab$variable,
      `Level or follow-up` = ett_tab$level,
      Intervention = ett_tab$intervention,
      Comparator = ett_tab$comparator,
      `Persons removed` = ett_tab$persons,
      Flag = ett_tab$flag,
      Note = ett_tab$note
    )
    openxlsx::writeData(wb, sht, out, startRow = 4L, headerStyle = header)
    .coverage_fill(wb, sht, ett_tab$flag, 4L, ncol(out))
    openxlsx::setColWidths(
      wb,
      sht,
      cols = seq_len(ncol(out)),
      widths = c(12, 12, 22, 60, 36, 18, 14, 14, 14, 30, 60)
    )
  }
  return(invisible(NULL))
}
