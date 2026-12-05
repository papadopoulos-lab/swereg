# These writers produce the CONSORT attrition sheet. The enrollment summary
# beside it is the one-line sentence that heads a results sheet.

#' Render a one-line enrollment summary sentence for the top of a results
#' sheet. Pulls unique-person and person-trial counts from `$get_attrition()`
#' (final criterion row), the per-protocol analysis-set count from
#' `$get_baselines()`, and the per-arm counts of the steps after the draw from
#' `.plan_cohort_flow()`. Returns NULL when the required fields are absent.
#' @noRd
.format_enrollment_summary <- function(plan, eid) {
  ec <- .plan_cohort_counts(plan, eid)
  if (is.null(ec$attrition) || nrow(ec$attrition) == 0L) {
    return(NULL)
  }
  overall <- .attrition_overall(ec$attrition)
  if (is.null(overall) || nrow(overall) == 0L) {
    return(NULL)
  }
  last <- overall[nrow(overall)]
  baselines <- plan$get_baselines()
  n_baseline <- .baseline_count(baselines, eid, "n_baseline")
  fmt <- .enrollment_summary_fmt
  parts <- c(
    sprintf(
      "Cohort: %s unique persons contributed %s sequential trial enrollments (intervention: %s / comparator: %s person-trials).",
      fmt(last$n_persons),
      fmt(last$n_person_trials),
      fmt(last$n_intervention),
      fmt(last$n_comparator)
    )
  )
  # The true post-draw count comes from the `matching` counts slot (enrolled
  # intervention + comparator person-trials), NOT from n_baseline.
  if (!is.null(ec$matching)) {
    parts <- c(parts, .enrollment_summary_draw_sentence(ec$matching))
  }
  # n_baseline is the per-protocol analysis dataset. It holds the enrolled
  # person-trials minus those that deviate from the assigned strategy at time
  # zero. It is NOT the post-draw count. `.baseline_count()` reports an absent
  # count as `NA`, so the guard tests for a true comparison rather than for a
  # non-NULL value.
  if (isTRUE(n_baseline > 0)) {
    parts <- c(
      parts,
      sprintf(
        "Analysis dataset (per-protocol): %s person-trials.",
        fmt(n_baseline)
      )
    )
    # The two steps after the draw come from the same flow as the CONSORT
    # boxes, so the sentence and the boxes cannot disagree.
    steps <- .flow_post_draw_steps(
      .plan_cohort_flow(plan, eid, ec = ec, baselines = baselines),
      has_draw = !is.null(ec$matching)
    )
    parts <- c(parts, .enrollment_summary_step_sentences(steps))
  }
  return(paste(parts, collapse = " "))
}

# A count of the enrollment summary, with a comma as the thousands mark.
.enrollment_summary_fmt <- function(x) format(x, big.mark = ",")

# The sentence of the enrollment summary on the person-trials that entered
# baseline after the comparator draw. `m` is the `matching` counts slot.
# Returns NULL when no person-trial is enrolled.
.enrollment_summary_draw_sentence <- function(m) {
  fmt <- .enrollment_summary_fmt
  n_int <- sum(m$n_intervention_enrolled, na.rm = TRUE)
  n_cmp <- sum(m$n_comparator_enrolled, na.rm = TRUE)
  if ((n_int + n_cmp) > 0L) {
    return(sprintf(
      "After the comparator draw: %s person-trials entered baseline (intervention: %s / comparator: %s).",
      fmt(n_int + n_cmp),
      fmt(n_int),
      fmt(n_cmp)
    ))
  }
  return(NULL)
}

# One sentence of the enrollment summary for each step after the draw, in
# the order of `steps`. A step gives its counts per arm when it has both.
.enrollment_summary_step_sentences <- function(steps) {
  fmt <- .enrollment_summary_fmt
  out <- character()
  for (k in seq_len(NROW(steps))) {
    r <- steps[k]
    lab <- .flow_label_parts(r$change_kind)
    arms <- if (
      !is.na(r$change_intervention) && !is.na(r$change_comparator)
    ) {
      sprintf(
        " (intervention: %s / comparator: %s)",
        fmt(r$change_intervention),
        fmt(r$change_comparator)
      )
    } else {
      ""
    }
    out <- c(
      out,
      sprintf(
        "%s: %s person-trials%s. %s.",
        lab[["head"]],
        fmt(r$change_person_trials),
        arms,
        lab[["tail"]]
      )
    )
  }
  return(out)
}


#' Write the CONSORT attrition numbers for one enrollment to a sheet.
#' Carries `criterion`, `n_persons`, `n_person_trials`, `n_intervention`,
#' and `n_comparator`, aggregated across trials. Companion to the
#' CONSORT PNG/PDF sidecars: readers can cite exact numbers without
#' measuring pixels. The counts come from `$get_attrition()` and
#' `$get_matching()`.
#'
#' @return `TRUE` when the sheet was added to `wb`, and `FALSE` when it was
#'   not. The caller MUST read this before it names the sheet in the table of
#'   contents. Two states write nothing: an absent attrition table, and an
#'   attrition table that `.build_cohort_flow()` refuses.
#' @noRd
.write_attrition_sheet <- function(wb, sheet_name, plan, eid) {
  ec <- .plan_cohort_counts(plan, eid)
  if (is.null(ec$attrition) || nrow(ec$attrition) == 0L) {
    return(invisible(FALSE))
  }
  # Same single source of truth as the CONSORT diagram, so the sheet and the
  # picture cannot disagree. Includes the comparator draw (selection) and per-
  # protocol analysis steps, each tagged by `kind`/`change_kind` so the draw
  # and the time-zero deviation are NOT mislabelled as exclusions.
  flow <- .plan_cohort_flow(plan, eid, ec = ec)
  if (is.null(flow) || nrow(flow) == 0L) {
    return(invisible(FALSE))
  }

  openxlsx::addWorksheet(wb, sheet_name)
  label <- .enrollment_label(plan, eid)
  title <- paste0(
    "Enrollment ",
    eid,
    " (",
    label,
    ") -- cohort derivation (CONSORT)"
  )
  openxlsx::writeData(wb, sheet_name, title, startRow = 1L)
  openxlsx::addStyle(
    wb,
    sheet_name,
    style = openxlsx::createStyle(textDecoration = "bold", fontSize = 12),
    rows = 1L,
    cols = 1L
  )

  out <- data.table::copy(flow)

  # `step` is the key, so it is written verbatim and never relabelled: a
  # reader parsing this sheet matches on it. `step_label` carries the same
  # sentence the CONSORT box and the manuscript renderers use, from the one
  # lookup all of them share, so a human does not meet `landmark_observed`
  # raw. It stays column 10. The two per-arm change columns follow it, so a
  # reader that addresses this sheet by cell reference finds every earlier
  # column where it was.
  step_labels <- .build_criterion_label_lookup(plan, eid, out$step)
  data.table::set(
    out,
    j = "step_label",
    value = ifelse(
      out$step %in% names(step_labels),
      gsub("\\\\n", " ", step_labels[out$step]),
      out$step
    )
  )

  data.table::setcolorder(
    out,
    c(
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
  )

  header_style <- openxlsx::createStyle(
    textDecoration = "bold",
    fgFill = "#EFEFEF",
    border = "bottom"
  )
  openxlsx::writeData(
    wb,
    sheet_name,
    out,
    startRow = 3L,
    headerStyle = header_style
  )
  # Counts are already real numbers (writeData on a numeric data.table); add a
  # thousands-separator display format so they read cleanly. Columns 1/2/7/10
  # are text (step / kind / change_kind / step_label).
  if (nrow(out) > 0L) {
    openxlsx::addStyle(
      wb,
      sheet_name,
      style = openxlsx::createStyle(numFmt = "#,##0"),
      rows = 4L:(3L + nrow(out)),
      cols = c(3L, 4L, 5L, 6L, 8L, 9L, 11L, 12L),
      gridExpand = TRUE,
      stack = TRUE
    )
  }
  openxlsx::setColWidths(wb, sheet_name, cols = 1L, widths = 45)
  openxlsx::setColWidths(wb, sheet_name, cols = c(2L:9L, 11L, 12L), widths = 18)
  return(invisible(TRUE))
}
