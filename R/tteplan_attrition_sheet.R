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


#' One comparison in the Flow sheet, from the same source as the diagram
#' @noRd
.workbook_flow_rows <- function(plan, eid) {
  ec <- .plan_cohort_counts(plan, eid)
  flow <- .plan_cohort_flow(plan, eid, ec = ec)
  if (is.null(flow) || nrow(flow) == 0L) {
    return(.workbook_partial_flow(plan, eid, ec$matching))
  }
  out <- data.table::copy(flow)
  data.table::set(out, j = "enrollment_id", value = eid)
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

  return(out)
}


# Incomplete attrition cannot establish distinct persons or changes between steps.
# The draw and the analysis sets still have their stored person-trial counts.
.workbook_partial_flow <- function(plan, eid, matching) {
  missing <- data.table::data.table(
    step = "unavailable",
    step_label = "No complete set of overall attrition counts."
  )
  draw <- .flow_draw_row(matching)
  counts <- .itt_analysis_counts(plan, eid)
  itt <- .flow_itt_row(
    draw,
    !is.null(counts),
    counts$n_intervention,
    counts$n_comparator
  )
  base <- plan$get_baselines()
  total <- .baseline_count(base, eid, "n_baseline")
  pp <- if (!is.na(total)) {
    .flow_analysis_row(
      total,
      .baseline_count(base, eid, "n_baseline_intervention"),
      .baseline_count(base, eid, "n_baseline_comparator")
    )
  }
  rows <- data.table::rbindlist(
    list(missing, draw, itt, pp),
    use.names = TRUE,
    fill = TRUE
  )
  rows$enrollment_id <- eid
  labels <- c(
    enrolled_after_comparator_draw = "Enrolled after comparator draw",
    .FLOW_ANALYSIS_LABELS
  )
  rows$step_label[-1L] <- labels[rows$step[-1L]]
  return(rows)
}
