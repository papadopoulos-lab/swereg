# =============================================================================
# CONSORT participant-flow rendering (sidecar-only)
# =============================================================================
# `.render_consort_sidecars()` builds a Graphviz DOT diagram via DiagrammeR
# + DiagrammeRsvg + rsvg and writes a high-resolution PNG plus a vector PDF
# next to the workbook. No worksheet is inserted - the rendered CONSORT
# diagrams live only as standalone image files (so reviewers open them in
# a viewer, not in Excel).
#
# Those three packages are Suggests, not Imports: this file is their only
# consumer. The DOT -> SVG step runs viz.js (a JavaScript port of Graphviz)
# inside V8, which on Linux needs a system libnode-dev. Keeping them optional
# means a box without it still installs swereg.
#
# The red "Excluded" box splits its bullets into the three groups CONSORT 2010
# uses: "Not meeting inclusion criteria", "Meeting exclusion criteria" and
# "Other reasons". `.build_consort_dot()` reads the first group from its
# `inclusion_steps` argument, which the caller fills from the spec. No
# criterion label changes: the heading above a bullet says which group it is
# in.
#
# `.require_consort_stack()` guards every render path and stops when one of
# the three is absent. It stops rather than warns. The caller at
# R/tteplan_export.R returns the sidecar path whatever this file returns. A
# warning therefore left the caller naming a PNG that was never written.
# =============================================================================

#' The labels of the steps between "Enrolled" and the per-protocol analysis set.
#'
#' A person-trial that deviates from its assigned strategy at time zero has no
#' per-protocol follow-up. The intention-to-treat analysis keeps it, and the
#' time-zero censoring factor `ipcw_pp_time_zero` is fitted on it.
#'
#' A trial that enters at or after `admin_censor_isoyearweek` has no follow-up
#' under either estimand. `s5_prepare_outcome()` drops it from both analysis
#' files.
#'
#' The third label applies when the intention-to-treat count is missing. The
#' step then holds both groups, and the label names both.
#'
#' The flow data, the attrition sheet, the enrollment summary, TARGET item 8
#' and the CONSORT boxes all read these strings through `.build_cohort_flow()`.
#' @noRd
.CONSORT_TIME_ZERO_DEVIATION <- paste0(
  "Deviated from assigned strategy at time zero: ",
  "no per-protocol follow-up; included in intention-to-treat"
)
.CONSORT_ADMIN_END_ENTRY <- paste0(
  "Entered at or after the administrative end of follow-up: ",
  "no follow-up in either analysis"
)
.CONSORT_PP_GAP_UNSPLIT <- paste0(
  "Deviated from assigned strategy at time zero, or entered at or after ",
  "the administrative end of follow-up: no per-protocol follow-up"
)

#' The intention-to-treat analysis set of one enrollment, per arm.
#'
#' The source is `n_trials` of the stored intention-to-treat rates, which
#' `$get_estimates()` reports as `n_trials_int` and `n_trials_cmp` on each
#' `estimand == "itt"` row. `$s3_analyze()` computes them on the
#' intention-to-treat analysis file of each emulated trial. Every emulated
#' trial of one enrollment holds the same person-trials. The drop at
#' `censor_week == 0` depends on neither the outcome nor the horizon.
#'
#' @param plan A TTEPlan, or a list that answers `$get_estimates()`.
#' @param eid Character(1), the enrollment identifier.
#' @return A list with `n_intervention` and `n_comparator`, from the
#'   `estimand == "itt"` rows of `eid` that hold both. `NULL` when no row of
#'   `eid` holds them. The function stops when the non-NA values of either
#'   count differ across the `estimand == "itt"` rows of `eid`.
#' @noRd
.itt_analysis_counts <- function(plan, eid) {
  # A plan stand-in without the accessor has no count, the same as a missing
  # one. `.render_consort_sidecars()` reads `$get_baselines()` the same way.
  if (!is.function(plan$get_estimates)) {
    return(NULL)
  }
  est <- plan$get_estimates()
  itt <- est[which(est$enrollment_id == eid & est$estimand == "itt")]
  # Every row of one enrollment, whatever its `weights`, MUST hold the same
  # counts. Each count is compared across its own non-NA values, so a row
  # that lacks the other count still takes part in the check.
  n_int <- unique(itt$n_trials_int[!is.na(itt$n_trials_int)])
  n_cmp <- unique(itt$n_trials_cmp[!is.na(itt$n_trials_cmp)])
  if (length(n_int) > 1L || length(n_cmp) > 1L) {
    stop(
      "The intention-to-treat rows of enrollment ",
      eid,
      " disagree on the arm counts. n_trials_int: ",
      paste(n_int, collapse = ", "),
      ". n_trials_cmp: ",
      paste(n_cmp, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  itt <- itt[which(!is.na(itt$n_trials_int) & !is.na(itt$n_trials_cmp))]
  if (nrow(itt) == 0L) {
    return(NULL)
  }
  return(list(
    n_intervention = as.numeric(itt$n_trials_int[1L]),
    n_comparator = as.numeric(itt$n_trials_cmp[1L])
  ))
}

#' Collapse a long-format attrition table (one row per enrollment_period_id +
#' criterion, plus one global row per criterion with
#' `enrollment_period_id = NA`) to one row per criterion, preserving original
#' criterion order.
#'
#' ONE source set: the global rows. They hold the true overall
#' `uniqueN(persons)` for their criterion.
#'
#' Every criterion MUST carry a global row. This returns NULL when one
#' criterion does not. The caller then writes no attrition sheet and no
#' CONSORT diagram for that enrollment.
#'
#' This MUST NOT read both sets. A criterion with a global row and per-trial
#' rows would contribute both. The sum then counts every person and every
#' person-trial of that criterion twice.
#'
#' The function has no per-trial fallback. A sum of the per-trial rows counts
#' one person once per trial she enters. Under a mixed input that sum sits one
#' row away from a `uniqueN` count. The CONSORT delta between the two rows can
#' then be negative. An attrition file without global rows therefore
#' produces no diagram: a missing number is safer than a wrong one.
#'
#' @noRd
.attrition_overall <- function(att) {
  criterion <- enrollment_period_id <- NULL
  if (is.null(att) || nrow(att) == 0L) {
    return(NULL)
  }

  att <- data.table::copy(att)
  att[, criterion := as.character(criterion)]
  # Preserve first-appearance order of criteria (pipeline application
  # order); data.table grouping by `criterion` re-sorts alphabetically,
  # which would scramble the CONSORT steps.
  crit_order <- unique(att$criterion)

  # All or nothing. Every criterion needs a NA-enrollment_period_id row, so
  # that the `n_persons` column reports one unit across every row. A legacy
  # attrition file (pre-global-row) has a NA row for some criteria and not for
  # others.
  # There is no source set that reports one unit for that input, so this
  # reports nothing.
  has_na_per_crit <- att[, any(is.na(enrollment_period_id)), by = criterion]
  if (nrow(has_na_per_crit) == 0L || !all(has_na_per_crit$V1)) {
    return(NULL)
  }

  # The global rows and NOTHING else. `att` on its own would add the global
  # rows to the per-trial rows for every criterion, which counts that
  # criterion twice.
  overall <- att[is.na(enrollment_period_id)]
  overall <- overall[
    match(crit_order, criterion),
    c(
      "criterion",
      "n_persons",
      "n_person_trials",
      "n_intervention",
      "n_comparator"
    ),
    with = FALSE
  ]
  return(overall)
}


#' Build the unified cohort-derivation flow for one enrollment.
#'
#' Single source of truth for participant flow. Both the CONSORT diagram
#' (`.build_consort_dot`) and the attrition worksheet
#' (`.write_attrition_sheet`) render from this one ordered table, so they
#' cannot disagree. Each step carries a `kind` telling renderers how to
#' display it:
#'   - `start`     : the before-exclusions cohort.
#'   - `exclusion` : an eligibility criterion (red box / "excluded" delta).
#'   - `selection` : the comparator draw (a sampling step; a comparator the
#'                   draw did not take is NOT "excluded", and persons are not
#'                   cleanly removed). The draw is incidence density sampling
#'                   inside one enrollment period, and it `r .doc_paragraph("draw_variables")`.
#'   - `itt_analysis`: the intention-to-treat analysis set. The row is
#'                   present only when its count differs from the row above.
#'                   The reduction is the trials that enter at or after the
#'                   administrative end, which have no follow-up in either
#'                   analysis.
#'   - `analysis`  : the per-protocol analysis dataset. With the
#'                   intention-to-treat count, the reduction is the
#'                   intention-to-treat set minus the per-protocol set: the
#'                   person-trials that deviate from the assigned strategy at
#'                   time zero. `s5_prepare_outcome()` gives such a
#'                   person-trial `censor_week == 0`, so it keeps no
#'                   per-protocol row. It is censoring, NOT an eligibility
#'                   exclusion. Without the intention-to-treat count, the
#'                   reduction holds both groups and `change_kind` says so.
#'
#' Counts are remaining-after-step. `n_persons` is meaningful only for the
#' eligibility cascade. The comparator draw and the two analysis steps are
#' person-trial operations, so their `n_persons` is NA. The analysis per-arm
#' counts are NA when the worker did not record them.
#'
#' `change_intervention` and `change_comparator` are the per-arm reductions.
#'
#' @param itt_n_intervention,itt_n_comparator Optional per-arm
#'   intention-to-treat analysis-set counts, from `.itt_analysis_counts()`.
#'   Both MUST be known for the flow to separate the two groups.
#'
#' @param ec Enrollment counts list with `$attrition` (required) and
#'   optional `$matching`. `$matching` holds the comparator-draw counts under
#'   its released name.
#' @param analysis_n Optional per-protocol analysis-set size after the
#'   comparator draw (`n_baseline`); appended as the terminal `analysis` step
#'   when > 0.
#' @param analysis_n_intervention,analysis_n_comparator Optional per-arm
#'   analysis-set counts (`n_baseline_intervention`/`n_baseline_comparator`)
#'   for the analysis step; NA when unavailable.
#' @return An ordered data.table (one row per step) with columns `step`,
#'   `kind`, `n_persons`, `n_person_trials`, `n_intervention`,
#'   `n_comparator`, `change_persons`, `change_person_trials`,
#'   `change_kind`, `change_intervention`, `change_comparator`. NULL when no
#'   attrition data is available, and NULL when a
#'   criterion carries no global row (see `.attrition_overall()`).
#' @noRd
.build_cohort_flow <- function(
  ec,
  analysis_n = NULL,
  analysis_n_intervention = NULL,
  analysis_n_comparator = NULL,
  itt_n_intervention = NULL,
  itt_n_comparator = NULL
) {
  if (is.null(ec) || is.null(ec$attrition) || nrow(ec$attrition) == 0L) {
    return(NULL)
  }
  overall <- .attrition_overall(ec$attrition)
  if (is.null(overall) || nrow(overall) == 0L) {
    return(NULL)
  }

  flow <- data.table::data.table(
    step = as.character(overall$criterion),
    kind = c("start", rep("exclusion", nrow(overall) - 1L)),
    n_persons = as.numeric(overall$n_persons),
    n_person_trials = as.numeric(overall$n_person_trials),
    n_intervention = as.numeric(overall$n_intervention),
    n_comparator = as.numeric(overall$n_comparator)
  )

  # The comparator draw: all intervention person-trials plus the drawn
  # comparator person-trials. Selection, not exclusion; n_persons is NA.
  draw <- .flow_draw_row(ec$matching)
  if (!is.null(draw)) {
    flow <- rbind(flow, draw)
  }

  # The intention-to-treat analysis set, as its own row only when it is
  # smaller than the row above. The difference is the trials that enter at or
  # after the administrative end.
  # A missing count, such as an emulated trial whose intention-to-treat
  # result is absent, leaves the two groups together in the analysis step.
  itt_known <- .flow_itt_known(itt_n_intervention, itt_n_comparator)
  itt <- .flow_itt_row(
    flow[nrow(flow)],
    itt_known,
    itt_n_intervention,
    itt_n_comparator
  )
  if (!is.null(itt)) {
    flow <- rbind(flow, itt)
  }

  # Per-protocol analysis dataset. With the intention-to-treat count, the step
  # before it removes only the person-trials that deviate at time zero.
  if (.flow_analysis_known(analysis_n)) {
    flow <- rbind(
      flow,
      .flow_analysis_row(
        analysis_n,
        analysis_n_intervention,
        analysis_n_comparator
      )
    )
  }

  return(.flow_add_changes(flow, itt_known))
}


#' The comparator-draw row of the cohort flow.
#'
#' @param matching The `$matching` block of the enrollment counts, or `NULL`.
#' @return A one-row data.table of kind `selection`. `NULL` when `matching`
#'   is `NULL` or holds no person-trial.
#' @noRd
.flow_draw_row <- function(matching) {
  if (is.null(matching)) {
    return(NULL)
  }
  n_int <- sum(matching$n_intervention_enrolled, na.rm = TRUE)
  n_cmp <- sum(matching$n_comparator_enrolled, na.rm = TRUE)
  if ((n_int + n_cmp) > 0L) {
    return(data.table::data.table(
      step = "enrolled_after_comparator_draw",
      kind = "selection",
      n_persons = NA_real_,
      n_person_trials = as.numeric(n_int + n_cmp),
      n_intervention = as.numeric(n_int),
      n_comparator = as.numeric(n_cmp)
    ))
  }
  return(NULL)
}


#' Whether both intention-to-treat arm counts are known.
#'
#' @param itt_n_intervention,itt_n_comparator The arm counts, or `NULL`.
#' @return `TRUE` when each count is one value that is not NA.
#' @noRd
.flow_itt_known <- function(itt_n_intervention, itt_n_comparator) {
  return(
    length(itt_n_intervention) == 1L &&
      length(itt_n_comparator) == 1L &&
      !is.na(itt_n_intervention) &&
      !is.na(itt_n_comparator)
  )
}


#' The intention-to-treat analysis row of the cohort flow.
#'
#' @param above The last row of the flow so far.
#' @param itt_known Logical(1), from `.flow_itt_known()`.
#' @param itt_n_intervention,itt_n_comparator The arm counts.
#' @return A one-row data.table of kind `itt_analysis`. `NULL` when a count
#'   is unknown, or when both counts equal the arm counts of `above`.
#' @noRd
.flow_itt_row <- function(
  above,
  itt_known,
  itt_n_intervention,
  itt_n_comparator
) {
  if (!itt_known) {
    return(NULL)
  }
  if (
    !isTRUE(above$n_intervention == itt_n_intervention) ||
      !isTRUE(above$n_comparator == itt_n_comparator)
  ) {
    return(data.table::data.table(
      step = "analysis_dataset_itt",
      kind = "itt_analysis",
      n_persons = NA_real_,
      n_person_trials = as.numeric(itt_n_intervention + itt_n_comparator),
      n_intervention = as.numeric(itt_n_intervention),
      n_comparator = as.numeric(itt_n_comparator)
    ))
  }
  return(NULL)
}


#' Whether the per-protocol analysis-set size is known.
#'
#' @param analysis_n The size, or `NULL`.
#' @return `TRUE` when `analysis_n` is numeric and above 0.
#' @noRd
.flow_analysis_known <- function(analysis_n) {
  return(!is.null(analysis_n) && is.numeric(analysis_n) && analysis_n > 0L)
}


#' The per-protocol analysis row of the cohort flow.
#'
#' @param analysis_n Numeric(1), the per-protocol analysis-set size.
#' @param analysis_n_intervention,analysis_n_comparator The arm counts, or
#'   `NULL`. A `NULL` count becomes NA.
#' @return A one-row data.table of kind `analysis`.
#' @noRd
.flow_analysis_row <- function(
  analysis_n,
  analysis_n_intervention,
  analysis_n_comparator
) {
  return(data.table::data.table(
    step = "analysis_dataset",
    kind = "analysis",
    n_persons = NA_real_,
    n_person_trials = as.numeric(analysis_n),
    n_intervention = if (is.null(analysis_n_intervention)) {
      NA_real_
    } else {
      as.numeric(analysis_n_intervention)
    },
    n_comparator = if (is.null(analysis_n_comparator)) {
      NA_real_
    } else {
      as.numeric(analysis_n_comparator)
    }
  ))
}


#' Add the per-step reductions to the cohort flow.
#'
#' Each reduction is the change from the remaining counts of the previous
#' step. `change_kind` names the reduction of each step kind.
#'
#' @param flow The flow rows of `.build_cohort_flow()`.
#' @param itt_known Logical(1), from `.flow_itt_known()`.
#' @param arms Character, the arms. Each has a column `n_<arm>`.
#' @return `flow` with `change_persons`, `change_person_trials`, `change_kind`
#'   and one column `change_<arm>` per arm, by reference.
#' @noRd
.flow_add_changes <- function(
  flow,
  itt_known,
  arms = c("intervention", "comparator")
) {
  change_persons <- change_person_trials <- change_kind <- kind <- NULL # nolint
  # Per-step reduction from the previous step's remaining counts.
  n_pt <- flow$n_person_trials
  n_p <- flow$n_persons
  flow[, change_person_trials := c(NA_real_, n_pt[-length(n_pt)] - n_pt[-1L])]
  flow[, change_persons := c(NA_real_, n_p[-length(n_p)] - n_p[-1L])]
  flow[,
    change_kind := data.table::fcase(
      kind == "exclusion"            , "excluded"                    ,
      kind == "selection"            , "not drawn (comparator draw)" ,
      kind == "itt_analysis"         , .CONSORT_ADMIN_END_ENTRY      ,
      kind == "analysis" & itt_known , .CONSORT_TIME_ZERO_DEVIATION  ,
      kind == "analysis"             , .CONSORT_PP_GAP_UNSPLIT       ,
      default = NA_character_
    )
  ]
  for (arm in arms) {
    n <- flow[[paste0("n_", arm)]]
    change <- c(NA_real_, n[-length(n)] - n[-1L])
    data.table::set(flow, j = paste0("change_", arm), value = change)
  }
  return(flow[])
}


#' Split a flow label into its heading and its remark.
#'
#' Each label after the comparator draw reads "heading: remark". A renderer
#' that prints a count after the heading needs the two parts apart.
#'
#' @param label Character(1), a `change_kind` of `.build_cohort_flow()`.
#' @return A named character(2), `head` and `tail`. `tail` starts with a
#'   capital letter. It is empty when the label holds no ": ".
#' @noRd
.flow_label_parts <- function(label) {
  at <- regexpr(": ", label, fixed = TRUE)
  if (at < 0L) {
    return(c(head = label, tail = ""))
  }
  tail <- substr(label, at + 2L, nchar(label))
  tail <- paste0(toupper(substr(tail, 1L, 1L)), substr(tail, 2L, nchar(tail)))
  return(c(head = substr(label, 1L, at - 1L), tail = tail))
}


#' The flow rows between the comparator draw and the per-protocol set.
#'
#' These are the `itt_analysis` and `analysis` rows with a known reduction.
#' They follow the draw only when the plan stores the draw, so a flow without
#' it yields no row.
#'
#' @param flow A flow from `.build_cohort_flow()`, or `NULL`.
#' @param has_draw Logical(1). `TRUE` when the plan stores the draw table.
#' @return The selected rows. Zero rows when none applies.
#' @noRd
.flow_post_draw_steps <- function(flow, has_draw) {
  if (is.null(flow)) {
    return(NULL)
  }
  keep <- has_draw &
    flow$kind %in% c("itt_analysis", "analysis") &
    !is.na(flow$change_person_trials)
  return(flow[keep])
}


#' The TARGET item 8 lines of the steps between the draw and the per-protocol
#' set.
#'
#' Each step prints its heading, then one line with its total, its arm counts
#' when both are known, and its remark.
#'
#' @param steps Rows from `.flow_post_draw_steps()`, or `NULL`.
#' @param num A function of a count and a width that returns the printed count.
#' @param head A function that styles the heading.
#' @param widths Integer(3), the total, intervention and comparator widths.
#' @return A character vector, empty when no step applies.
#' @noRd
.flow_item8_lines <- function(steps, num, head, widths) {
  out <- character()
  for (k in seq_len(NROW(steps))) {
    r <- steps[k]
    lab <- .flow_label_parts(r$change_kind)
    arms <- if (!is.na(r$change_intervention) && !is.na(r$change_comparator)) {
      sprintf(
        " (%s intervention person-trials, %s comparator person-trials)",
        num(r$change_intervention, widths[2L]),
        num(r$change_comparator, widths[3L])
      )
    } else {
      ""
    }
    out <- c(
      out,
      sprintf("  %s:", head(lab[["head"]])),
      sprintf(
        "    \u21b3 %s person-trials%s. %s.",
        num(r$change_person_trials, widths[1L]),
        arms,
        lab[["tail"]]
      )
    )
  }
  return(out)
}


#' The cohort flow of one enrollment of a plan, with every count it can read.
#'
#' Every renderer of the participant flow calls this, so the CONSORT diagram,
#' the attrition sheet, the enrollment summary and TARGET item 8 read one flow.
#' The per-protocol counts come from `$get_baselines()`, and the
#' intention-to-treat counts from `.itt_analysis_counts()`.
#'
#' @param plan A TTEPlan.
#' @param eid Character(1), the enrollment identifier.
#' @param ec The enrollment counts, from `.plan_cohort_counts()`.
#' @param baselines A `$get_baselines()` table, or `NULL`.
#' @return The flow of `.build_cohort_flow()`, or `NULL`.
#' @noRd
.plan_cohort_flow <- function(
  plan,
  eid,
  ec = .plan_cohort_counts(plan, eid),
  baselines = plan$get_baselines()
) {
  analysis_n <- .baseline_count(baselines, eid, "n_baseline")
  itt <- .itt_analysis_counts(plan, eid)
  return(.build_cohort_flow(
    ec,
    # `.build_cohort_flow()` treats an absent size as `NULL`, and
    # `.baseline_count()` reports it as `NA`.
    analysis_n = if (is.na(analysis_n)) NULL else analysis_n,
    analysis_n_intervention = .baseline_count(
      baselines,
      eid,
      "n_baseline_intervention"
    ),
    analysis_n_comparator = .baseline_count(
      baselines,
      eid,
      "n_baseline_comparator"
    ),
    itt_n_intervention = itt$n_intervention,
    itt_n_comparator = itt$n_comparator
  ))
}


#' The label of the red "Excluded" box, grouped as CONSORT 2010 groups it.
#'
#' CONSORT 2010 sorts the people who did not enter the cohort into three
#' groups. This builds one heading per non-empty group, and puts each criterion
#' under its own heading. It rewrites no criterion label. The heading carries
#' the direction, so a criterion-voiced inclusion label ("No prior MHT other
#' than local") and a failure-voiced exclusion label both read correctly.
#'
#' A step is "other" when the pipeline drops it for a reason the protocol does
#' not state: the treatment-validity drop, and the time-zero steps. Otherwise a
#' step is an inclusion criterion when `inclusion_steps` names it, and an
#' exclusion criterion when it does not.
#'
#' `landmark_candidates` gets no bullet at all. It is the base count of the
#' time-zero qualification cascade, and it excludes nobody.
#'
#' THE GROUP NEVER COMES FROM THE COLUMN-NAME PREFIX. A `no_prior_value` rule
#' builds an `eligible_no_` column from either an inclusion block or an
#' exclusion block, so the prefix cannot tell the two apart. Only the spec can.
#'
#' @param elig The `start` and `exclusion` rows of the flow, in pipeline order.
#'   Row 1 is the starting cohort and carries no bullet.
#' @param labels_inline A function from one step name to its one-line label.
#' @param inclusion_steps The eligibility columns the spec's inclusion blocks
#'   build, from `.tte_inclusion_step_names()`.
#' @param fmt The number formatter of the calling renderer.
#' @return One Graphviz label string. `\l` separates the lines, because `\l`
#'   is a left-justified newline and left-aligns every line.
#' @noRd
.consort_excluded_label <- function(elig, labels_inline, inclusion_steps, fmt) {
  rows <- elig[-1L]
  # The mask of `landmark_candidates` in `.tte_qualify_candidates()` is
  # `rep(TRUE, nrow(candidates))`, so the step excludes nobody and is not a
  # reason. Drop it before the grouping runs, so each heading total stays the
  # sum of the bullets under it.
  rows <- rows[!as.character(rows$step) %in% "landmark_candidates"]
  step <- as.character(rows$step)
  group <- data.table::fcase(
    step == "eligible_valid_treatment" | grepl("^landmark_", step) , "other"     ,
    step %in% inclusion_steps                                      , "inclusion" ,
    default = "exclusion"
  )
  headings <- c(
    inclusion = "Not meeting inclusion criteria",
    exclusion = "Meeting exclusion criteria",
    other = "Other reasons"
  )

  lines <- sprintf(
    "Excluded (n = %s):",
    .consort_drop_counts(
      elig$n_persons[1L] - elig$n_persons[nrow(elig)],
      elig$n_person_trials[1L] - elig$n_person_trials[nrow(elig)],
      fmt
    )
  )
  for (g in names(headings)) {
    hit <- which(group == g)
    if (length(hit) == 0L) {
      next
    }
    lines <- c(
      lines,
      sprintf(
        "%s (n = %s):",
        headings[[g]],
        .consort_drop_counts(
          sum(rows$change_persons[hit]),
          sum(rows$change_person_trials[hit]),
          fmt
        )
      )
    )
    for (j in hit) {
      lines <- c(
        lines,
        sprintf(
          "- %s (n = %s)",
          labels_inline(step[j]),
          .consort_drop_counts(
            rows$change_persons[j],
            rows$change_person_trials[j],
            fmt
          )
        )
      )
    }
  }
  return(paste0(paste(lines, collapse = "\\l"), "\\l"))
}


#' The counts of one exclusion line of the CONSORT side box
#'
#' A step removes person-trials. It removes a person only when it removes her
#' last person-trial, so the person count is the number of persons the step
#' excluded entirely. The person-trials come first, because they are what the
#' step removes. A person count that is missing gives no person clause.
#'
#' @param n_persons Numeric(1), the persons the step excluded entirely.
#' @param n_person_trials Numeric(1), the person-trials the step removed.
#' @param fmt The number formatter of the calling renderer.
#' @return A character(1), for example
#'   `"48,122,520 person-trials; 1 person excluded entirely"`.
#' @noRd
.consort_drop_counts <- function(n_persons, n_person_trials, fmt) {
  pt <- paste(
    fmt(n_person_trials),
    if (isTRUE(n_person_trials == 1)) "person-trial" else "person-trials"
  )
  if (is.na(n_persons)) {
    return(pt)
  }
  return(paste0(
    pt,
    "; ",
    fmt(n_persons),
    if (isTRUE(n_persons == 1)) " person" else " persons",
    " excluded entirely"
  ))
}


#' Build a Graphviz DOT string for one enrollment's CONSORT flow.
#'
#' Renders the unified cohort-derivation flow from `.build_cohort_flow()`
#' (the single source of truth shared with the attrition worksheet) into a
#' vertical diagram:
#'
#'   - Starting cohort box (`before_exclusions`) showing total persons and
#'     person-trials.
#'   - One red side-box listing every criterion as a bullet. Each bullet
#'     gives the person-trials the step removed, then the persons it excluded
#'     entirely, as `.consort_drop_counts()` formats them. The bullets sit under the three
#'     CONSORT 2010 headings, "Not meeting inclusion criteria", "Meeting
#'     exclusion criteria" and "Other reasons". Each heading carries its own
#'     group total, and the three sum to the box total.
#'   - Eligible-cohort box showing final persons, person-trials, and
#'     per-arm person-trial breakdown.
#'   - Optional terminal box (blue) for the comparator draw, when
#'     `ec$matching` is present. Its second line names the sampling scheme
#'     and the stratum, from `period_width`.
#'   - Optional censoring side box (amber, dashed) between the box above and
#'     the per-protocol analysis box. It counts the person-trials that deviate
#'     from the assigned strategy at time zero, with the per-arm split when
#'     both arm counts are known.
#'   - Optional terminal box (green) for the per-protocol analysis dataset.
#'
#' The dual-count display (persons vs. person-trials) matters for
#' sequential target-trial emulation: one person enters many weekly
#' trials, so person-trial counts can look ~60x larger than the underlying
#' participant pool. Showing both numbers makes that explicit.
#'
#' @param inclusion_steps The eligibility columns the spec's inclusion blocks
#'   build, from `.tte_inclusion_step_names()`. A step named here sits under
#'   "Not meeting inclusion criteria". The default is empty, which puts every
#'   criterion under "Meeting exclusion criteria" except the treatment-validity
#'   and time-zero steps. A hand-built flow with bare step names takes that
#'   default.
#' @param period_width Integer width of the enrollment period in weeks, or
#'   `NULL`. `NULL` drops
#'   the stratum line from the comparator-draw box.
#' @param arms The label of each arm, named by arm. Each arm has the columns
#'   `n_<arm>` and `change_<arm>` in `flow`.
#' @noRd
.build_consort_dot <- function(
  flow,
  eid,
  label,
  intervention_label = NULL,
  comparator_label = NULL,
  box_width = 3.6,
  criterion_labels = character(),
  inclusion_steps = character(),
  period_width = NULL,
  arms = c(
    intervention = intervention_label %||% "intervention",
    comparator = comparator_label %||% "comparator"
  )
) {
  kind <- NULL # nolint
  if (is.null(flow) || nrow(flow) == 0L) {
    return(NULL)
  }

  lines <- .consort_dot_head(eid, box_width, label)

  # Eligibility cascade (start + exclusion steps from the flow).
  elig <- flow[kind %in% c("start", "exclusion")]
  lines <- c(
    lines,
    .consort_dot_eligibility(
      elig,
      arms,
      box_width,
      criterion_labels,
      inclusion_steps
    )
  )
  prev_node <- if (nrow(elig) > 1L) "n2" else "n1"

  # The comparator draw: distinct (non-red) selection box. The draw is sampling,
  # not exclusion. The box names the sampling scheme and the enrollment period
  # it stratifies on. Naming both stops a reader of the figure taking the draw
  # for matching on a covariate, or for matching on the week.
  sel <- flow[kind == "selection"]
  if (nrow(sel) > 0L) {
    lines <- c(lines, .consort_dot_draw(sel[1L], arms, period_width, prev_node))
    prev_node <- "drawn"
  }

  # The trials that enter at or after the administrative end. The row exists
  # only when the count is not zero.
  itt <- flow[kind == "itt_analysis"]
  if (nrow(itt) > 0L && !is.na(itt$change_person_trials[1L])) {
    lines <- c(
      lines,
      .consort_dot_side_box(
        itt[1L],
        "admin_end",
        "admin_split",
        prev_node,
        arms,
        box_width
      )
    )
    prev_node <- "admin_split"
  }

  left <- flow[kind == "leaving"]
  if (nrow(left) > 0L) {
    lines <- c(lines, .consort_dot_leaving(left, arms, prev_node, box_width))
    prev_node <- "leave_split"
  }

  ana <- flow[kind == "analysis"]
  if (nrow(ana) > 0L) {
    lines <- c(
      lines,
      .consort_dot_analysis(ana[1L], arms, box_width, prev_node)
    )
  }

  lines <- c(lines, "}")
  return(paste(lines, collapse = "\n"))
}

# The counts of a CONSORT box, with a thousands separator.
.consort_fmt <- function(x) return(.doc_count(x))

# grViz replaces apostrophes with double quotes before it parses DOT.
.consort_esc <- function(s) {
  s <- gsub("'", "&#39;", s, fixed = TRUE)
  s <- gsub("\"", "&#34;", s, fixed = TRUE)
  return(s)
}

# The display label of criterion `k`: its entry in `criterion_labels`, or `k`.
.consort_display_crit <- function(k, criterion_labels) {
  if (length(criterion_labels) > 0L && k %in% names(criterion_labels)) {
    return(.consort_esc(criterion_labels[[k]]))
  } else {
    return(.consort_esc(k))
  }
}

# Split "Name (description)" at the first " (" into two lines so long
# enrollment titles don't force the top node to blow out horizontally.
.consort_split_label <- function(s) {
  s <- .consort_esc(s)
  idx <- regexpr(" \\(", s)
  if (idx[[1L]] > 0L) {
    name <- substr(s, 1L, idx[[1L]] - 1L)
    desc <- substr(s, idx[[1L]] + 1L, nchar(s))
    return(paste(c(name, desc), collapse = "\\n"))
  } else {
    return(s)
  }
}

# The opening lines of the DOT graph: the graph, node and edge defaults and
# the title.
.consort_dot_head <- function(eid, box_width, label) {
  return(c(
    sprintf("digraph CONSORT_%s {", gsub("[^a-zA-Z0-9]", "_", eid)),
    "  rankdir = TB; splines = ortho; nodesep = 0.4; ranksep = 0.5;",
    sprintf(
      "  node [shape = box, fontname = 'Helvetica', fontsize = 10, margin = '0.2,0.1', width = %.1f];",
      box_width
    ),
    "  edge [arrowsize = 0.7];",
    if (!is.null(label)) {
      sprintf(
        "  title [label = '%s', shape = plaintext, fontsize = 13];",
        .consort_split_label(label)
      )
    },
    if (!is.null(label)) "  title -> n1 [style = invis];"
  ))
}

# The eligibility boxes: n1 for the first row of `elig`, and, when `elig`
# holds more than one row, the red excluded box e1 and the eligible cohort n2.
# `arms` is a list of the intervention and the comparator label.
.consort_dot_eligibility <- function(
  elig,
  arms,
  box_width,
  criterion_labels,
  inclusion_steps
) {
  first <- elig[1L]
  lines <- sprintf(
    "  n1 [label = '%s\\n%s persons\\n%s person-trials'];",
    .consort_display_crit(as.character(first$step), criterion_labels),
    .consort_fmt(first$n_persons),
    .consort_fmt(first$n_person_trials)
  )
  if (nrow(elig) <= 1L) {
    return(lines)
  }

  # Lump every criterion into one red bullet-list box, under the three
  # CONSORT 2010 headings: "Not meeting inclusion criteria", "Meeting
  # exclusion criteria" and "Other reasons". `.consort_excluded_label()`
  # reads the first group from `inclusion_steps` and never from a prefix.
  # For bullet-list rendering: `criterion_labels` entries may contain a
  # literal "\n(window)" suffix (for box-label use). Flatten that onto a
  # single line for the bullet list by replacing the 2-char sequence
  # backslash-n with a space.
  excl_label <- .consort_excluded_label(
    elig = elig,
    labels_inline = function(k) {
      return(gsub(
        "\\n",
        " ",
        .consort_display_crit(k, criterion_labels),
        fixed = TRUE
      ))
    },
    inclusion_steps = inclusion_steps,
    fmt = .consort_fmt
  )

  e1 <- sprintf(
    "  e1 [label = '%s', style = filled, fillcolor = '#FDEAEA', width = %.1f];",
    excl_label,
    box_width * 1.4
  )

  # n2: eligible cohort (final eligibility row). n_intervention /
  # n_comparator are person-trial counts, surfaced as person-trials.
  last <- elig[nrow(elig)]
  return(c(
    lines,
    e1,
    sprintf(
      "  n2 [label = 'Eligible cohort\\n%s persons\\n%s person-trials\\n(%s)'];",
      .consort_fmt(last$n_persons),
      .consort_fmt(last$n_person_trials),
      paste(.flow_arm_text(last, arms), collapse = ", ")
    ),
    "  n1 -> e1 [constraint = false];",
    "  {rank = same; n1; e1}",
    "  n1 -> n2;"
  ))
}

# The second line of the comparator-draw box: the sampling scheme and the
# stratum, from `period_width`. Empty when `period_width` is NULL or empty.
.consort_draw_stratum <- function(period_width) {
  if (is.null(period_width) || length(period_width) == 0L) {
    return("")
  } else if (
    is.na(as.integer(period_width)[1]) ||
      as.integer(period_width)[1] <= 1L
  ) {
    return("\\nincidence density sampling, stratified by the entry week")
  } else {
    return(sprintf(
      "\\nincidence density sampling, stratified by the %d-week enrollment period",
      as.integer(period_width)[1]
    ))
  }
}

# The comparator-draw box for the selection row `s`, and its edge from
# `prev_node`.
.consort_dot_draw <- function(s, arms, period_width, prev_node) {
  stratum <- .consort_draw_stratum(period_width)
  return(c(
    sprintf(
      "  drawn [label = 'Enrolled after the comparator draw%s\\n%s person-trials\\n(%s)', style = filled, fillcolor = '#E8F4FD'];",
      stratum,
      .consort_fmt(s$n_person_trials),
      paste(.flow_arm_text(s, arms), collapse = ", ")
    ),
    sprintf("  %s -> drawn;", prev_node)
  ))
}

# A censoring side box on the vertical edge below `prev_node`. An invisible
# point on that edge holds the box, so the box sits between the box above
# and the box below. Neither side box is part of the red "Excluded" box. The
# caller continues the graph from `split`.
.consort_dot_side_box <- function(
  row,
  node,
  split,
  prev_node,
  arms,
  box_width
) {
  counts <- if (.flow_has_arms(row, arms, "change_")) {
    sprintf(
      "\\n(%s)",
      paste(.flow_arm_text(row, arms, "change_"), collapse = ", ")
    )
  } else {
    ""
  }
  return(c(
    sprintf(
      "  %s [label = '%s\\n%s person-trials%s', style = 'filled,dashed', fillcolor = '#FFF4E0', width = %.1f];",
      node,
      sub(": ", ":\\n", .consort_esc(row$change_kind), fixed = TRUE),
      .consort_fmt(row$change_person_trials),
      counts,
      box_width * 1.4
    ),
    sprintf("  %s [shape = point, width = 0.01, label = ''];", split),
    sprintf("  %s -> %s [arrowhead = none];", prev_node, split),
    sprintf("  %s -> %s [constraint = false];", split, node),
    sprintf("  {rank = same; %s; %s}", split, node)
  ))
}

# Whether the row holds the count of every arm.
.flow_has_arms <- function(row, arms, prefix) {
  return(!anyNA(unlist(row[, paste0(prefix, names(arms)), with = FALSE])))
}

# Per-protocol analysis dataset: distinct (non-red) terminal box. The
# person-trials that deviate at time zero get their own side box on the edge
# into it: the intention-to-treat analysis keeps them.
.consort_dot_analysis <- function(a, arms, box_width, prev_node) {
  lines <- character()
  if (!is.na(a$change_person_trials)) {
    lines <- .consort_dot_side_box(
      a,
      "deviated",
      "tz_split",
      prev_node,
      arms,
      box_width
    )
    prev_node <- "tz_split"
  }
  # Show the per-arm split when the worker recorded it; otherwise total.
  ana_label <- if (.flow_has_arms(a, arms, "n_")) {
    sprintf(
      "%s\\n%s person-trials\\n(%s)",
      .FLOW_ANALYSIS_LABELS[["analysis_dataset"]],
      .consort_fmt(a$n_person_trials),
      paste(.flow_arm_text(a, arms), collapse = ", ")
    )
  } else {
    sprintf(
      "%s\\n%s person-trials",
      .FLOW_ANALYSIS_LABELS[["analysis_dataset"]],
      .consort_fmt(a$n_person_trials)
    )
  }
  return(c(
    lines,
    sprintf(
      "  analysis [label = '%s', style = filled, fillcolor = '#EAF6EA'];",
      ana_label
    ),
    sprintf("  %s -> analysis;", prev_node)
  ))
}


#' Render a spec `window` value as a short human-readable line suitable
#' for the second row of a CONSORT box.
#'
#' Accepts both the string forms (`"lifetime_before_baseline"`,
#' `"lifetime_before_and_after_baseline"`) and numeric weeks (52, 156, ...),
#' plus `Inf` for "ever before". Returns NA when no window info is
#' available.
#'
#' @noRd
.format_window_label <- function(window, window_weeks = NULL) {
  if (identical(window, "lifetime_before_and_after_baseline")) {
    return("lifetime before and after baseline")
  }
  if (identical(window, "lifetime_before_baseline")) {
    return("lifetime before baseline")
  }
  w <- window_weeks %||% window
  if (is.null(w)) {
    return(NA_character_)
  }
  # The weeks label sits in R/consort_inclusion.R, because R/consort.R is
  # close to 1000 code lines.
  return(.window_weeks_label(w))
}


#' The inclusion labels one enrollment can carry
#'
#' A global inclusion criterion applies to every enrollment. The enrollment's
#' own `additional_inclusion` adds to it. Both build their eligibility column
#' through `.tte_eligible_col_name()`, so this keys the label on that name
#' rather than on a second parse of the name. The three prefixes it can produce
#' are `eligible_has_`, `eligible_no_` and `eligible_only_`.
#'
#' An `isoyear_range` entry names no variable. Its column is
#' `eligible_isoyears_<min>_<max>`, and its label states the two years.
#'
#' @param spec The parsed specification list.
#' @param enr The enrollment entry the diagram documents, or `NULL`.
#' @param fmt_line The two-line label formatter of the calling lookup.
#' @return A named character vector, empty when no criterion applies.
#' @noRd
.tte_inclusion_labels <- function(spec, enr, fmt_line) {
  out <- character()
  for (ic in .tte_inclusion_label_rules(spec, enr)) {
    lab <- .tte_inclusion_rule_label(ic, fmt_line)
    if (!is.null(lab)) {
      out[lab$col] <- lab$value
    }
  }
  # The column name is the one `tteplan_apply_exclusions()` writes.
  return(.tte_isoyear_range_labels(out, enr, fmt_line))
}


#' The eligibility columns an enrollment's inclusion blocks build.
#'
#' The CONSORT Excluded box groups its bullets by CONSORT 2010 group. The spec
#' is the only place that says which steps are inclusion criteria. A
#' column-name prefix does not say it. A `no_prior_value` rule builds an
#' `eligible_no_` column under an inclusion block and under an exclusion block
#' alike.
#'
#' `eligible_isoyears` comes from `inclusion_criteria$isoyears` and
#' `eligible_age` from the `age_range` rule in `additional_inclusion`. Both are
#' inclusion criteria whenever the flow holds them, so both are named here.
#' `.tte_inclusion_labels()` names the rest, `eligible_isoyears_<min>_<max>`
#' from an `isoyear_range` entry included.
#'
#' @param spec The parsed specification list, or `NULL`.
#' @param enr The enrollment entry the diagram documents, or `NULL`.
#' @return A character vector of eligibility column names.
#' @noRd
.tte_inclusion_step_names <- function(spec, enr) {
  # `.tte_inclusion_labels()` keys on the column name and builds the label
  # from the name and the window. Only the key matters here, so the formatter
  # drops the window line.
  incl <- .tte_inclusion_labels(spec, enr, function(name, window_line) {
    return(name)
  })
  return(c("eligible_isoyears", "eligible_age", names(incl)))
}


#' Build a lookup from internal eligibility column names (as they appear
#' in `ec$attrition$criterion`) to human-readable display labels taken
#' from the study spec.
#'
#' The three prefixes a criterion column can carry are `eligible_has_`,
#' `eligible_no_` from `no_prior_value`, and `eligible_only_` from
#' `only_prior_value`. An inclusion rule names its own column, so its label
#' comes straight out of `.tte_inclusion_labels()`.
#'
#' Every other column matches against the spec's `exclusion_criteria` and the
#' enrollment's `additional_exclusion` block, through a forgiving core match.
#' The criterion whose rule builds that column wins. Otherwise the match
#' extracts the "core" variable name from the criterion column, which is the
#' part between the prefix and the window suffix. It then compares that against
#' each spec criterion's core `source_variable`. Normalisation strips an
#' optional trailing `c` on `osdc`-style prefixes so this works even when the
#' cached plan uses `osdc_*` and the current spec uses `osd_*`.
#'
#' @noRd
.build_criterion_label_lookup <- function(
  plan,
  enrollment_id,
  observed_criteria = character()
) {
  spec <- plan$spec
  labels <- .criterion_fixed_labels(plan, spec, enrollment_id)
  if (is.null(spec)) {
    return(labels)
  }

  enr <- .criterion_find_enrollment(spec, enrollment_id)
  ec_specs <- .criterion_exclusion_specs(spec, enr)
  incl_labels <- .tte_inclusion_labels(spec, enr, .criterion_fmt_line)
  spec_cores <- .criterion_spec_cores(ec_specs)

  for (crit in unique(observed_criteria)) {
    if (crit %in% names(labels)) {
      next
    }
    # An inclusion rule names its own column, so its label is exact. Only the
    # exclusion blocks fall through to the forgiving core match below.
    if (crit %in% names(incl_labels)) {
      labels[crit] <- incl_labels[[crit]]
      next
    }
    matched <- .criterion_match_core(crit, spec_cores)
    if (!is.null(matched)) {
      labels[crit] <- .criterion_fmt_line(matched$name, matched$window_line)
    }
  }

  return(labels)
}


#' The enrollment that `enrollment_id` names, or `NULL`
#'
#' Two parts of `.build_criterion_label_lookup()` read it: the age window, and
#' the enrollment's own exclusion rules.
#'
#' @param spec The parsed specification list.
#' @param enrollment_id The enrollment identifier.
#' @return The enrollment entry, or `NULL`.
#' @noRd
.criterion_find_enrollment <- function(spec, enrollment_id) {
  for (e in (spec$enrollments %||% list())) {
    if (isTRUE(e$id == enrollment_id)) {
      return(e)
    }
  }
  return(NULL)
}


#' A CONSORT label with its window as a second line
#'
#' @param name The label text.
#' @param window_line The window text, or `NA` or `""` for none.
#' @return `name`, or `name` and the window in brackets after a `\\n`.
#' @noRd
.criterion_fmt_line <- function(name, window_line) {
  if (is.na(window_line) || !nzchar(window_line)) {
    return(name)
  }
  return(paste0(name, "\\n(", window_line, ")"))
}


#' The study-year window of the global inclusion config
#'
#' @param spec The parsed specification list, or `NULL`.
#' @return `"<min> - <max>"`, or `NA_character_`.
#' @noRd
.criterion_isoyear_window <- function(spec) {
  if (!is.null(spec) && !is.null(spec$inclusion_criteria$isoyears)) {
    iy <- spec$inclusion_criteria$isoyears
    if (length(iy) == 2L) {
      return(sprintf("%s - %s", iy[[1]], iy[[2]]))
    }
  }
  return(NA_character_)
}


#' The age window of the enrollment's first complete `age_range` rule
#'
#' @param spec The parsed specification list, or `NULL`.
#' @param enrollment_id The enrollment identifier.
#' @return `"<min> - <max> years"`, or `NA_character_`.
#' @noRd
.criterion_age_window <- function(spec, enrollment_id) {
  if (is.null(spec)) {
    return(NA_character_)
  }
  enr <- .criterion_find_enrollment(spec, enrollment_id)
  if (is.null(enr) || is.null(enr$additional_inclusion)) {
    return(NA_character_)
  }
  for (ai in enr$additional_inclusion) {
    if (.criterion_is_age_range(ai)) {
      return(sprintf("%s - %s years", ai$min, ai$max))
    }
  }
  return(NA_character_)
}


#' Whether an inclusion rule is an `age_range` rule with both bounds
#' @noRd
.criterion_is_age_range <- function(ai) {
  return(
    identical(ai$type, "age_range") &&
      !is.null(ai$min) &&
      !is.null(ai$max)
  )
}


#' The labels that need no observed criterion
#'
#' `eligible_isoyears` and `eligible_age` take their window from the spec's
#' inclusion config. The other fixed steps take a constant label.
#'
#' The two time-zero exclusions come from `.tte_qualify_candidates()` and
#' never from the spec, so `.build_criterion_label_lookup()` returns them
#' when the spec is `NULL`. Phase 5 reuses both strings verbatim.
#'
#' Each label states what the step drops:
#'   * `eligible_valid_treatment` drops a candidate person-trial with no week
#'     that holds either arm value. A week outside both arms is a valid value,
#'     so the label does not call it invalid.
#'   * `landmark_observed` drops a candidate with no observed row at time
#'     zero. On a trimmed skeleton that is death, emigration or end of data.
#'     No censoring is involved.
#'   * `landmark_event_free` drops a candidate with an outcome in a week of
#'     its enrollment period. An outcome before the enrollment period drops
#'     it only through an eligibility criterion, which carries its own label.
#'     `r .doc_paragraph("time_zero_event")`
#' The last three steps are counts, not exclusions. Their labels exist so
#' that `step_label` never repeats a raw step name.
#'
#' The step-2 rows of the rare-condition rule come last, from the frozen
#' decision. Each names its condition and the rule.
#'
#' @param plan The plan, or a list with `spec`.
#' @param spec The parsed specification list, or `NULL`.
#' @param enrollment_id The enrollment identifier.
#' @return A named character vector.
#' @noRd
.criterion_fixed_labels <- function(plan, spec, enrollment_id) {
  isoyear_range <- .criterion_isoyear_window(spec)
  age_range <- .criterion_age_window(spec, enrollment_id)
  labels <- c(
    before_exclusions = "Before exclusions",
    eligible_isoyears = .criterion_fmt_line(
      "Outside of study years",
      isoyear_range
    ),
    eligible_valid_treatment = "No week in either treatment arm",
    eligible_age = .criterion_fmt_line("Outside of age range", age_range),
    landmark_observed = "Not under observation at time zero",
    landmark_event_free = "Event in the enrollment period",
    landmark_candidates = "Candidate person-trials, before the time-zero checks",
    enrolled_after_comparator_draw = "Enrolled after the comparator draw",
    .FLOW_ANALYSIS_LABELS
  )
  return(c(labels, .tte_sparse_consort_labels(plan)))
}


#' The exclusion rules of the spec and the enrollment, in pipeline order
#'
#' @param spec The parsed specification list.
#' @param enr The enrollment entry, or `NULL`.
#' @return A list of criterion entries: `exclusion_criteria`, then the
#'   enrollment's `additional_exclusion`.
#' @noRd
.criterion_exclusion_specs <- function(spec, enr) {
  ec_specs <- list()
  if (!is.null(spec$exclusion_criteria)) {
    for (ec in spec$exclusion_criteria) {
      ec_specs <- c(ec_specs, list(ec))
    }
  }
  if (!is.null(enr) && !is.null(enr$additional_exclusion)) {
    for (ec in enr$additional_exclusion) {
      ec_specs <- c(ec_specs, list(ec))
    }
  }
  return(ec_specs)
}


#' Drop a common numeric-prefix marker from a variable name
#'
#' Drops the `c` right before the first underscore, for example `osdc_` to
#' `osd_`.
#'
#' @param s A character vector.
#' @return `s` without the marker.
#' @noRd
.criterion_normalise <- function(s) {
  s <- gsub("(^|_)([a-z]+)c_", "\\1\\2_", s)
  return(s)
}


#' The source variable of one exclusion rule, as one string
#'
#' @param impl The `implementation` block of the rule.
#' @return `source_variable_combined`, or the source variables joined by
#'   `__`, or `NULL`.
#' @noRd
.criterion_source_variable <- function(impl) {
  sv <- impl$source_variable_combined %||%
    {
      sv0 <- impl$source_variable
      if (is.list(sv0)) {
        sv0 <- unlist(sv0)
      }
      if (length(sv0) > 1L) paste(sv0, collapse = "__") else sv0
    }
  return(sv)
}


#' The core of each exclusion rule that the label match compares
#'
#' A rule with no `implementation` or no source variable gives no core.
#'
#' @param ec_specs The list of `.criterion_exclusion_specs()`.
#' @return A list of cores, each a list with `column`, `sv`, `sv_norm`, `name`
#'   and `window_line`.
#' @noRd
.criterion_spec_cores <- function(ec_specs) {
  spec_cores <- list()
  for (ec in ec_specs) {
    impl <- ec$implementation
    if (is.null(impl)) {
      next
    }
    sv <- .criterion_source_variable(impl)
    if (is.null(sv) || !nzchar(sv)) {
      next
    }
    window_line <- .format_window_label(
      window = impl$window,
      window_weeks = impl$window_weeks
    )
    impl$source_variable_combined <- sv
    spec_cores[[length(spec_cores) + 1L]] <- list(
      # Without `window_weeks`, which the reader sets, the name is unknown.
      column = if (!is.null(impl$window_weeks)) .tte_exclusion_col_name(impl),
      sv = sv,
      sv_norm = .criterion_normalise(sv),
      # Only a washout rule has a failure voice. Any other name stays as written.
      name = if (is.null(.tte_washout_prose(impl))) {
        ec$name %||% sv
      } else {
        .tte_failure_name(ec$name) %||%
          .tte_washout_prose(impl, voice = "failure")
      },
      window_line = window_line
    )
  }
  return(spec_cores)
}


#' The variable part of a criterion column
#'
#' The part between the prefix and the window suffix. The prefix is
#' `eligible_no_` or `eligible_only_`.
#'
#' @param crit The criterion column name.
#' @return The variable part, or `NULL` for any other prefix.
#' @noRd
.criterion_column_core <- function(crit) {
  prefix <- NULL
  for (p in c("eligible_no_", "eligible_only_")) {
    if (startsWith(crit, p)) {
      prefix <- p
      break
    }
  }
  if (is.null(prefix)) {
    return(NULL)
  }
  crit_stripped <- sub(paste0("^", prefix), "", crit)
  crit_stripped <- sub("_[0-9]+wk$", "", crit_stripped)
  crit_stripped <- sub("_everbefore$", "", crit_stripped)
  crit_stripped <- sub(
    "_lifetime_before_and_after_baseline$",
    "",
    crit_stripped
  )
  crit_stripped <- sub("_lifetime_before_baseline$", "", crit_stripped)
  return(crit_stripped)
}


#' The exclusion rule a criterion column belongs to
#'
#' The core of the same column wins, because two rules can read one variable
#' over different windows. Next comes an exact match on the variable part. The
#' last choice is the first core whose normalised source variable occurs inside
#' the normalised variable part.
#'
#' @param crit The criterion column name.
#' @param spec_cores The list of `.criterion_spec_cores()`.
#' @return The matched core, or `NULL`.
#' @noRd
.criterion_match_core <- function(crit, spec_cores) {
  crit_stripped <- .criterion_column_core(crit)
  if (is.null(crit_stripped)) {
    return(NULL)
  }
  same <- .criterion_match_column(crit, spec_cores)
  if (!is.null(same)) {
    return(same)
  }
  crit_norm <- .criterion_normalise(crit_stripped)
  for (s in spec_cores) {
    if (.criterion_core_is_exact(s, crit_stripped, crit_norm)) {
      return(s)
    }
  }
  for (s in spec_cores) {
    if (grepl(s$sv_norm, crit_norm, fixed = TRUE)) {
      return(s)
    }
  }
  return(NULL)
}


#' Whether a core matches the variable part of a column exactly
#'
#' The normalised forms are equal, or the forms as written are equal.
#' @noRd
.criterion_core_is_exact <- function(s, crit_stripped, crit_norm) {
  return(
    identical(crit_norm, s$sv_norm) ||
      identical(crit_stripped, s$sv)
  )
}


#' The three optional CONSORT packages that this installation does not carry.
#'
#' Separate from `.require_consort_stack()` so a test can replace it. A test
#' cannot mock `requireNamespace()`, because `testthat::local_mocked_bindings()`
#' only replaces a binding the package namespace itself defines.
#'
#' @return A character vector, empty when all three packages are installed.
#' @noRd
.consort_stack_absent <- function() {
  pkgs <- c("DiagrammeR", "DiagrammeRsvg", "rsvg")
  return(pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly = TRUE)])
}


#' Stop unless the optional CONSORT diagram stack is installed.
#'
#' `DiagrammeR`, `DiagrammeRsvg` and `rsvg` are Suggests, so a plain install
#' does not carry them. Every path that renders a CONSORT diagram calls this
#' first. The error names the packages that are absent, so a missing Suggests
#' package stops with install instructions. Without the guard the `::` call
#' raises `there is no package called ...` inside a `tryCatch()`. That demotes
#' the error to a warning. The caller then returns a path to a file that was
#' never written.
#'
#' @param eid Enrollment identifier. The error names it. `NULL` names none.
#' @return `invisible(TRUE)` when all three packages are installed.
#' @noRd
.require_consort_stack <- function(eid = NULL) {
  absent <- .consort_stack_absent()
  if (length(absent) == 0L) {
    return(invisible(TRUE))
  }
  stop(
    "CONSORT rendering needs the optional diagram stack. Not installed: ",
    paste(absent, collapse = ", "),
    if (is.null(eid)) "." else paste0(". Enrollment: ", eid, "."),
    ' Install with pak::pak(c("DiagrammeR", "DiagrammeRsvg", "rsvg")).',
    " On Linux DiagrammeRsvg needs V8, which needs the system libnode-dev.",
    " On Windows and macOS the CRAN binaries are self-contained.",
    call. = FALSE
  )
}


#' Render CONSORT sidecars (PNG + PDF) for one enrollment without touching
#' any workbook. Returns the sidecar paths (or NULL when rendering is not
#' possible).
#'
#' @noRd
.render_consort_sidecars <- function(
  plan,
  ec,
  eid,
  label,
  output_dir,
  img_basename = NULL
) {
  .require_consort_stack(eid)

  arm_labels <- .consort_sidecar_arm_labels(.lookup_arm_labels(plan$spec, eid))
  observed_crits <- if (!is.null(ec$attrition)) {
    unique(as.character(ec$attrition$criterion))
  } else {
    character()
  }
  criterion_labels <- .build_criterion_label_lookup(
    plan,
    eid,
    observed_criteria = observed_crits
  )
  # Which steps head the "Not meeting inclusion criteria" group. The spec says
  # it; a column-name prefix does not.
  enr <- .consort_sidecar_enrollment(plan$spec$enrollments, eid)

  # Single source of truth: the diagram and the attrition sheet both render
  # from this one flow. `NULL` baselines when the stage has not run.
  baselines <- tryCatch(plan$get_baselines(), error = function(e) NULL)
  flow <- .plan_cohort_flow(plan, eid, ec = ec, baselines = baselines)

  dot <- .consort_sidecar_dot(
    flow = flow,
    eid = eid,
    label = label,
    arm_labels = arm_labels,
    criterion_labels = criterion_labels,
    inclusion_steps = .tte_inclusion_step_names(plan$spec, enr),
    period_width = plan$period_width
  )
  if (is.null(dot)) {
    return(NULL)
  }

  if (is.null(output_dir) || !nzchar(output_dir)) {
    warning("output_dir must be set to write CONSORT sidecars", call. = FALSE)
    return(NULL)
  }
  if (is.null(img_basename)) {
    img_basename <- sprintf(
      "%s_consort_%s",
      plan$project_prefix %||% "consort",
      .tte_file_id(eid)
    )
  }
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  png_path <- file.path(output_dir, paste0(img_basename, ".png"))
  pdf_path <- file.path(output_dir, paste0(img_basename, ".pdf"))

  if (!.consort_sidecar_render(dot, png_path, pdf_path, eid)) {
    return(NULL)
  }

  return(invisible(list(png = png_path, pdf = pdf_path)))
}

# The arm labels of the CONSORT diagram, from the result of
# `.lookup_arm_labels()`. Without arm labels the labels are "intervention" and
# "comparator".
.consort_sidecar_arm_labels <- function(arms) {
  intervention_label <- if (!is.null(arms)) {
    arms[["intervention"]]
  } else {
    "intervention"
  }
  comparator_label <- if (!is.null(arms)) arms[["comparator"]] else "comparator"
  return(list(intervention = intervention_label, comparator = comparator_label))
}

# The first spec enrollment whose `id` is `eid`, or NULL.
.consort_sidecar_enrollment <- function(enrollments, eid) {
  for (e in (enrollments %||% list())) {
    if (isTRUE(e$id == eid)) {
      return(e)
    }
  }
  return(NULL)
}

# The Graphviz widget for the CONSORT diagram. A build that stops gives a
# warning that names `eid`, and the function returns NULL.
.consort_sidecar_dot <- function(
  flow,
  eid,
  label,
  arm_labels,
  criterion_labels,
  inclusion_steps,
  period_width
) {
  return(tryCatch(
    tteplan_flow_diagram(
      flow,
      list(
        eid = eid,
        title = label,
        arms = unlist(arm_labels),
        criteria = criterion_labels,
        inclusion_steps = inclusion_steps,
        period_width = period_width
      )
    ),
    error = function(e) {
      warning(
        "CONSORT DOT build failed for enrollment ",
        eid,
        ": ",
        conditionMessage(e),
        call. = FALSE
      )
      return(NULL)
    }
  ))
}

# Renders `dot` to the PNG file `png_path` and the PDF file `pdf_path`.
# Returns TRUE when both render. A render that stops gives a warning that
# names `eid`, and the function returns FALSE.
.consort_sidecar_render <- function(dot, png_path, pdf_path, eid) {
  rendered <- tryCatch(
    {
      g <- if (inherits(dot, "grViz")) dot else DiagrammeR::grViz(dot)
      svg <- DiagrammeRsvg::export_svg(g)
      rsvg::rsvg_png(charToRaw(svg), png_path, width = 1600)
      rsvg::rsvg_pdf(charToRaw(svg), pdf_path)
      TRUE
    },
    error = function(e) {
      warning(
        "CONSORT render failed for enrollment ",
        eid,
        ": ",
        conditionMessage(e),
        call. = FALSE
      )
      return(FALSE)
    }
  )
  return(isTRUE(rendered))
}

# (Legacy `.write_consort_flowchart()` and `.write_consort_text()` helpers
# were removed when the workbook stopped embedding CONSORT sheets.
# PNG/PDF sidecars are now produced by `.render_consort_sidecars()` above.)
