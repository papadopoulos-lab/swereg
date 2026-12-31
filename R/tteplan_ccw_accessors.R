# The stored results of clone-censor-weight as the tables of the accessors. The
# rows have the columns of the sequential design, and these beside them: `arm`,
# `reference_arm`, `secondary` (a contrast of two minima) and `analysis`. A plan
# without the design has none of these columns.
#
# These accessors remove what the minimum-events rule withholds. The workbook,
# results.qs2, the tables and the figures all read them, so they cannot differ.

# The name of each analysis in a table or a figure.
.TTE_CCW_ANALYSES <- c(
  all_periods = "All entry periods",
  full_follow_up = "Entry periods with the full follow-up"
)

# Is one enrollment of the specification clone-censor-weight?
.tte_is_ccw_enrollment <- function(spec, enrollment_id) {
  return(!is.null(.tte_ccw_arms(spec, enrollment_id)))
}

#' The part of a plan with the sequential enrollments
#'
#' The checks and sheets of the sequential design read it, so a clone-censor-weight
#' ETT never enters them.
#'
#' @param plan A `TTEPlan`.
#' @return `plan` itself without clone-censor-weight, and else a copy without
#'   those ETTs and their results.
#' @noRd
.tte_sequential_part <- function(plan) {
  ccw <- .tte_ett_is_ccw(plan$ett, plan$spec)
  if (!any(ccw)) {
    return(plan)
  }
  part <- plan$clone()
  part$ett <- plan$ett[!ccw]
  gone <- as.character(plan$ett$ett_id[ccw])
  part$results_ett <- plan$results_ett[
    !names(plan$results_ett) %in% gone
  ]
  return(part)
}

#' The estimate rows of one clone-censor-weight ETT
#'
#' @param plan A `TTEPlan`.
#' @param ett_id Character(1).
#' @return One row for each contrast, analysis and kind of weight. `events` are
#'   the person-trials of the arm with the outcome, and `persons_event` the persons.
#'   A contrast that s3 did not compute has `rd_stored = FALSE`, and a withheld one
#'   has no risk and no contrast. `same_entry_periods` is `TRUE` when each entry
#'   period allows the follow-up, so that both analyses are the same.
#' @noRd
.acc_ccw_estimate_rows <- function(plan, ett_id) {
  res <- plan$results_ett[[ett_id]]
  labels <- .acc_ett_labels(plan, ett_id)
  arms <- .tte_ccw_arms(plan$spec, labels$enrollment_id)
  rows <- list()
  for (analysis in names(res$horizon_ccw)) {
    for (record in res$horizon_ccw[[analysis]]) {
      for (weights in names(.TTE_CCW_KINDS)) {
        rows[[length(rows) + 1L]] <- .acc_ccw_estimate_row(
          ett_id,
          res,
          labels,
          arms,
          record,
          analysis,
          weights
        )
      }
    }
  }
  if (length(rows) == 0L) {
    return(NULL)
  }
  out <- data.table::rbindlist(rows)
  hidden <- which(.tte_horizon_withheld(out$horizon_status))
  data.table::set(
    out,
    hidden,
    intersect(.EXHIBIT_CONTRASTS, names(out)),
    NA_real_
  )
  end <- res$persons_ccw$periods$planned_end
  data.table::set(
    out,
    j = "same_entry_periods",
    value = length(end) > 0L && all(end >= labels$follow_up)
  )
  return(out)
}

# The kinds of weight of the engine, by their name in the accessors.
.TTE_CCW_KINDS <- c(truncated = "weight_trunc", untruncated = "weight")

.acc_ccw_estimate_row <- function(
  ett_id,
  res,
  labels,
  arms,
  record,
  analysis,
  weights
) {
  # Outside `[ ]`, where `analysis` and `arm` are columns.
  pick <- function(d, arm, reference = NULL) {
    if (is.null(d) || nrow(d) == 0L) {
      return(NULL)
    }
    hit <- d$analysis == analysis & d$arm == arm
    if ("kind" %in% names(d)) {
      hit <- hit &
        d$kind == .TTE_CCW_KINDS[[weights]] &
        d$weeks == labels$follow_up
    }
    if (!is.null(reference)) {
      hit <- hit & d$reference == reference
    }
    return(d[which(hit)])
  }
  own <- pick(res$ccw$contrasts, record$arm, record$reference)
  stored <- NROW(own) == 1L
  num <- function(name) return(.acc_num1(own, name))
  chr <- function(name) return(.acc_chr1(own, name))
  of_arm <- function(d, name, arm) return(.acc_num1(pick(d, arm), name))
  name <- function(arm) return(arms$arm_name[match(arm, arms$arm)])
  labels$intervention_name <- name(record$arm)
  labels$comparator_name <- name(record$reference)
  # Every column of the schema, because no sequential row MAY be there to give it.
  return(.acc_row(
    .ACC_SCHEMA$estimates,
    c(
      labels,
      list(
        ett_id = as.character(ett_id),
        estimand = "pp",
        weights = weights,
        rates_stored = FALSE,
        events_unweighted_int = of_arm(res$leaving_ccw, "outcome", record$arm),
        events_unweighted_cmp = of_arm(
          res$leaving_ccw,
          "outcome",
          record$reference
        ),
        persons_event_int = of_arm(
          res$ccw$risks,
          "persons_with_event",
          record$arm
        ),
        persons_event_cmp = of_arm(
          res$ccw$risks,
          "persons_with_event",
          record$reference
        ),
        rd_stored = stored,
        rd = num("rd"),
        rd_lo = num("rd_lo"),
        rd_hi = num("rd_hi"),
        interval_status = chr("interval_status"),
        n_boot = .acc_num1(res$ccw, "n_boot"),
        seed = .acc_num1(res$ccw, "seed"),
        conf_level = .acc_num1(res$ccw, "conf_level"),
        horizon_reportable_weeks = .acc_horizon_reportable(record),
        horizon_status = .acc_chr1(record, "status"),
        risk_int = num("risk"),
        risk_cmp = num("risk_reference"),
        rr = num("rr"),
        rr_lo = num("rr_lo"),
        rr_hi = num("rr_hi"),
        rr_status = chr("rr_status"),
        rd_death = num("rd_death"),
        rd_death_lo = num("rd_death_lo"),
        rd_death_hi = num("rd_death_hi"),
        rd_death_status = chr("rd_death_status"),
        arm = record$arm,
        reference_arm = record$reference,
        secondary = !arms$reference[match(record$reference, arms$arm)],
        analysis = analysis
      )
    )
  ))
}

#' The curves of one clone-censor-weight ETT
#'
#' @param ett_id Character(1).
#' @param res Its stored result.
#' @return One row for each analysis, kind of weight, arm and week. The risk ends
#'   at `horizon_reportable_weeks`. For an arm with a minimum, that is the decision
#'   of its contrast against the comparator. The comparator is shown as long as
#'   one of these contrasts. `NULL` without risks.
#' @noRd
.acc_ccw_curve_rows <- function(ett_id, res) {
  x <- res$ccw$risks
  if (is.null(x) || nrow(x) == 0L) {
    return(NULL)
  }
  shown <- data.table::rbindlist(lapply(names(res$horizon_ccw), function(a) {
    main <- Filter(
      function(r) return(r$reference == "never"),
      res$horizon_ccw[[a]]
    )
    weeks <- vapply(main, .acc_horizon_reportable, 1)
    longest <- which.max(weeks)
    status <- vapply(main, .acc_chr1, "", nm = "status")
    return(data.table::data.table(
      analysis = a,
      arm = c(vapply(main, `[[`, "", "arm"), "never"),
      weeks = c(weeks, weeks[longest]),
      status = c(status, status[longest])
    ))
  }))
  at <- match(paste(x$analysis, x$arm), paste(shown$analysis, shown$arm))
  risk <- function(column) {
    return(ifelse(x$weeks <= shown$weeks[at], x[[column]], NA_real_))
  }
  return(data.table::data.table(
    ett_id = as.character(ett_id),
    estimand = "pp",
    weights = names(.TTE_CCW_KINDS)[match(x$kind, .TTE_CCW_KINDS)],
    arm = as.character(x$arm),
    follow_up_interval = as.numeric(x$weeks),
    surv = 1 - risk("risk"),
    n_persons_at_risk = as.numeric(x$persons_at_risk),
    risk = risk("risk"),
    risk_death = risk("risk_death"),
    analysis = x$analysis,
    horizon_reportable_weeks = shown$weeks[at],
    horizon_status = shown$status[at]
  ))
}

# The windows of the rule of one clone-censor-weight ETT. `arm` is the arm id, and
# `contrast_arm` and `reference_arm` name the contrast. `pass` is the verdict of
# the window, and `reported` the decision of s3 up to its end. They can differ:
# another follow-up or an arm of the contrast can decide.
.acc_ccw_window_rows <- function(ett_id, res) {
  rows <- list()
  for (analysis in names(res$horizon_ccw)) {
    for (record in res$horizon_ccw[[analysis]]) {
      side <- c(intervention = record$arm, comparator = record$reference)
      x <- data.table::copy(record$windows)
      data.table::set(x, j = "arm", value = unname(side[x$arm]))
      rows[[length(rows) + 1L]] <- cbind(
        ett_id = as.character(ett_id),
        estimand = "pp",
        weight_col = .acc_chr1(record, "weight_col"),
        min_expected_events_per_arm_per_year = .acc_num1(
          record$rule,
          "min_expected_events"
        ),
        x,
        horizon_reportable_weeks = .acc_num1(record, "reportable_weeks"),
        horizon_status = .acc_chr1(record, "status"),
        contrast_arm = record$arm,
        reference_arm = record$reference,
        analysis = analysis,
        reported = x$window_hi <= record$reportable_weeks,
        decided_by_weeks = .acc_num1(record, "decided_by_weeks"),
        withheld_by = .acc_chr1(record, "withheld_by")
      )
    }
  }
  return(rows)
}

#' The records of one ETT for the sheets of the minimum-events rule
#'
#' @param horizon_ccw The slot `horizon_ccw`, or the same list of stripped records.
#' @return The first record, with all of them in `contrasts`. `NULL` without any.
#' @noRd
.tte_ccw_sheet_record <- function(horizon_ccw) {
  if (length(horizon_ccw) == 0L) {
    return(NULL)
  }
  # The names are as `all_periods.min52`.
  contrasts <- unlist(horizon_ccw, recursive = FALSE)
  return(c(contrasts[[1L]], list(contrasts = contrasts)))
}

# The name of one contrast in a table, from its name in `.tte_ccw_sheet_record()`.
.tte_ccw_contrast_label <- function(spec, enrollment_id, record, name) {
  arms <- .tte_ccw_arms(spec, enrollment_id)
  pair <- arms$arm_name[match(c(record$arm, record$reference), arms$arm)]
  second <- startsWith(name, "full_follow_up.")
  return(paste0(
    pair[1L],
    " vs ",
    pair[2L],
    if (second) " (entry periods with the full follow-up)"
  ))
}

#' The persons who start, reach a minimum and remain, for each enrollment
#'
#' @param plan A `TTEPlan`.
#' @param slots A list by ETT id. Each element MAY have `persons_ccw`.
#' @return A list by enrollment id of `persons_ccw`, with `outcome_name`. It takes
#'   the first outcome of the specification, at its longest follow-up.
#' @noRd
.tte_ccw_persons_of <- function(plan, slots) {
  ett <- plan$ett[.tte_ett_is_ccw(plan$ett, plan$spec)]
  ids <- unique(as.character(ett$enrollment_id))
  out <- lapply(stats::setNames(nm = ids), function(id) {
    own <- ett[which(as.character(ett$enrollment_id) == id)]
    own <- own[which(own$outcome_var == own$outcome_var[1L])]
    own <- own[order(-own$follow_up)]
    for (i in seq_len(nrow(own))) {
      persons <- slots[[own$ett_id[i]]]$persons_ccw
      if (!is.null(persons)) {
        persons$outcome_name <- own$outcome_name[i]
        return(persons)
      }
    }
    return(NULL)
  })
  return(Filter(Negate(is.null), out))
}

# The same, from the stored results of s3.
.acc_ccw_persons <- function(plan) {
  return(.tte_ccw_persons_of(plan, plan$results_ett))
}

#' The person-trials that leave each arm, for each reported ETT
#'
#' @param plan A `TTEPlan`.
#' @return A data.table with one row for each ETT, analysis and arm: the columns
#'   of `.tte_ccw_count_exits()`, the ids of the ETT, and `arm_name`. `NULL`
#'   without clone-censor-weight results.
#' @noRd
.acc_ccw_leaving <- function(plan) {
  ett <- .plan_ett_reported(plan)
  # A flow diagram needs no trial grid.
  if (is.null(ett)) {
    return(NULL)
  }
  ett <- ett[.tte_ett_is_ccw(ett, plan$spec)]
  rows <- lapply(seq_len(nrow(ett)), function(i) {
    x <- plan$results_ett[[ett$ett_id[i]]]$leaving_ccw
    if (is.null(x)) {
      return(NULL)
    }
    arms <- .tte_ccw_arms(plan$spec, ett$enrollment_id[i])
    return(cbind(
      ett_id = as.character(ett$ett_id[i]),
      enrollment_id = as.character(ett$enrollment_id[i]),
      outcome_var = ett$outcome_var[i],
      outcome_name = ett$outcome_name[i],
      follow_up = as.numeric(ett$follow_up[i]),
      arm_name = arms$arm_name[match(x$arm, arms$arm)],
      x
    ))
  })
  out <- data.table::rbindlist(rows)
  return(if (nrow(out) > 0L) out)
}

#' Stop unless each clone-censor-weight result holds the current rule
#'
#' @param plan A `TTEPlan`.
#' @param where Character(1), the method name for the message.
#' @return `invisible(NULL)`.
#' @noRd
.tte_assert_ccw_rule_current <- function(plan, where) {
  ids <- plan$ett$ett_id[.tte_ett_is_ccw(plan$ett, plan$spec)]
  ids <- intersect(ids, names(plan$results_ett))
  want <- plan$spec[["min_expected_events_per_arm_per_year"]]
  sources <- .tte_horizon_sources(plan$ett)
  old <- Filter(
    function(id) {
      own <- plan$results_ett[[id]]$horizon_ccw
      eid <- plan$ett$enrollment_id[match(id, plan$ett$ett_id)]
      exempt <- .tte_enrollment_rule_exempt(plan$spec, eid)
      current <- vapply(
        unlist(own, recursive = FALSE),
        function(r) {
          return(
            isTRUE(all.equal(r$rule$min_expected_events, want)) &&
              identical(isTRUE(r$rule$exempt), exempt)
          )
        },
        NA
      )
      source <- sources[[id]]
      from <- if (!is.null(source)) {
        plan$results_ett[[source$ett_id]]$horizon_ccw
      }
      return(
        length(own) == 0L ||
          !all(current) ||
          (!is.null(source) &&
            (is.null(from) || !.tte_ccw_same_decisions(own, from)))
      )
    },
    ids
  )
  if (length(old) > 0L) {
    stop(
      where,
      ": the stored results of these ETTs do not hold the current decision of ",
      "the minimum-events rule: ",
      paste(old, collapse = ", "),
      ". Rerun $s3_analyze() on them, and on the ETT at the next whole year.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}
