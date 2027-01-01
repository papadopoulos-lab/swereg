# The stored estimates as an exhibit. One selection of rows feeds the forest
# plot, the table of estimates and the table of what was not estimated.

#' Every combination of the selected values, in their order
#' @noRd
.exhibit_grid <- function(
  enrollments,
  outcomes,
  follow_up,
  estimand,
  weights,
  age_group = NULL
) {
  .exhibit_choice(estimand, names(.TTE_ESTIMANDS), "estimand")
  .exhibit_choice(weights, c("truncated", "untruncated"), "weights")
  grid <- data.table::CJ(
    enrollment_id = as.character(enrollments),
    outcome_var = as.character(outcomes),
    follow_up = as.numeric(follow_up),
    estimand = estimand,
    weights = weights,
    sorted = FALSE,
    unique = TRUE
  )
  data.table::set(grid, j = "age_group", value = age_group %||% NA_character_)
  return(grid)
}

.exhibit_choice <- function(x, choices, name) {
  bad <- setdiff(x, choices)
  if (length(bad)) {
    stop(
      "`",
      name,
      "` MUST be ",
      paste(choices, collapse = " or "),
      ". Got: ",
      paste(bad, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

#' The selection that a caller gives row by row
#'
#' @param results The list of `.exhibit_results()`.
#' @param rows A data.frame with any of the columns `label`, `group`,
#'   `enrollment`, `outcome`, `follow_up`, `estimand`, `weights` and
#'   `age_group`. An absent column takes the value of the primary result.
#' @return A selection with `given_label`, and with `group_label` if `rows` has
#'   groups.
#' @noRd
.exhibit_given_rows <- function(results, rows) {
  known <- c(
    "label",
    "group",
    "enrollment",
    "outcome",
    "follow_up",
    "estimand",
    "weights",
    "age_group"
  )
  unknown <- setdiff(names(rows), known)
  if (!is.data.frame(rows) || !nrow(rows) || length(unknown)) {
    stop(
      "`rows` MUST be a data.frame with rows and with columns among ",
      paste(known, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  primary <- function(field) {
    return(.exhibit_primary(results, field))
  }
  out <- data.table::data.table(
    enrollment_id = as.character(
      rows[["enrollment"]] %||% primary("enrollment")
    ),
    outcome_var = as.character(rows[["outcome"]] %||% primary("outcome")),
    follow_up = as.numeric(rows[["follow_up"]] %||% primary("weeks")),
    estimand = as.character(rows[["estimand"]] %||% primary("estimand")),
    weights = as.character(rows[["weights"]] %||% "truncated"),
    age_group = as.character(rows[["age_group"]] %||% NA_character_),
    given_label = as.character(rows[["label"]] %||% NA_character_)
  )
  if ("group" %in% names(rows)) {
    out$group_label <- as.character(rows[["group"]])
  }
  .exhibit_choice(out$estimand, names(.TTE_ESTIMANDS), "estimand")
  .exhibit_choice(out$weights, c("truncated", "untruncated"), "weights")
  return(out)
}

#' Add the label and the group heading of each selected row
#'
#' A label names what differs between the rows of a group.
#'
#' @param results The list of `.exhibit_results()`.
#' @param d A selection.
#' @param labels Labels of comparisons, named by enrollment id, or `NULL`.
#' @param group_by `"comparison"`, `"outcome"`, `"follow_up"`, `"none"` or
#'   `NULL` for the default.
#' @return `d` with `label`, `group_label` and `own_label`, in the order of the
#'   groups. `own_label` marks a label of the caller.
#' @noRd
.exhibit_label_rows <- function(results, d, labels = NULL, group_by = NULL) {
  many <- function(column) {
    return(data.table::uniqueN(d[[column]]) > 1L)
  }
  own_group <- "group_label" %in% names(d)
  group_by <- .exhibit_group_by(d, group_by, own_group)
  ett <- results$ett
  outcome <- as.character(ett$outcome_name[match(
    d$outcome_var,
    ett$outcome_var
  )])
  outcome[is.na(outcome)] <- d$outcome_var[is.na(outcome)]
  comparison <- unname(
    .exhibit_comparison_labels(results, d$enrollment_id, labels)
  )
  text <- list(
    comparison = comparison,
    outcome = outcome,
    follow_up = .exhibit_follow_up_label(results$spec, d$follow_up),
    estimand = unname(.TTE_ESTIMANDS[d$estimand]),
    weights = paste(d$weights, "weights")
  )
  use <- c(
    comparison = many("enrollment_id") || group_by == "outcome",
    outcome = many("outcome_var") || group_by == "comparison",
    follow_up = many("follow_up"),
    estimand = many("estimand"),
    weights = many("weights")
  )
  use[names(use) == group_by] <- FALSE
  if (!any(use)) {
    use[["comparison"]] <- TRUE
  }
  # The names of the study keep their spelling.
  first <- names(use)[use][1L]
  if (first %in% c("estimand", "weights")) {
    text[[first]] <- paste0(
      toupper(substr(text[[first]], 1L, 1L)),
      substring(text[[first]], 2L)
    )
  }
  d$label <- do.call(paste, c(unname(text[use]), sep = ", "))
  d$own_label <- use[["comparison"]] & d$enrollment_id %in% names(labels)
  if (!own_group) {
    d$group_label <- switch(
      group_by,
      none = NA_character_,
      follow_up = paste("At", text$follow_up),
      text[[group_by]]
    )
    d$own_label <- d$own_label |
      (group_by == "comparison" & d$enrollment_id %in% names(labels))
    d <- d[order(match(d$group_label, unique(d$group_label)))]
  }
  # Two trials of one enrollment can differ in the age group only.
  age <- d[["age_group"]] %||% rep(NA_character_, nrow(d))
  age <- data.table::fcoalesce(
    as.character(age),
    .exhibit_age_group(results, d$enrollment_id, d$outcome_var, d$follow_up)
  )
  for (g in unique(d$group_label)) {
    at <- which(d$group_label %in% g)
    d$label[at] <- .exhibit_add_age(d$label[at], age[at])
  }
  given <- d[["given_label"]]
  if (!is.null(given)) {
    d$label <- ifelse(is.na(given), d$label, given)
    d$own_label <- d$own_label | !is.na(given)
  }
  d$group_by <- group_by
  return(d)
}

# The heading above the selected rows. Rows of the caller keep their order, so
# no default heading regroups them, and every label names all that differs.
.exhibit_group_by <- function(d, group_by, own_group) {
  choices <- c("comparison", "outcome", "follow_up", "none")
  .exhibit_choice(group_by, choices, "group_by")
  if (own_group || (is.null(group_by) && !is.null(d[["given_label"]]))) {
    return("none")
  }
  if (!is.null(group_by)) {
    return(group_by)
  }
  several <- data.table::uniqueN(d$enrollment_id) > 1L &&
    data.table::uniqueN(d$outcome_var) > 1L
  return(if (several) "comparison" else "none")
}

#' The stored estimates of a selection
#'
#' Each selected row MUST match one stored estimate for every arm of the
#' comparison that is not the reference. The estimates of a trial with more than
#' two arms have the columns `arm` and `reference_arm`.
#'
#' @param results The list of `.exhibit_results()`.
#' @param d A selection with labels.
#' @param stop_without Logical(1). `FALSE` keeps a row without an estimate.
#' @return The rows of `results$estimates` with the labels, and `selected`, the
#'   position in `d`.
#' @noRd
.exhibit_match <- function(results, d, stop_without = TRUE) {
  est <- data.table::copy(results$estimates)
  if (!"arm" %in% names(est)) {
    data.table::set(est, j = "arm", value = "intervention")
    data.table::set(est, j = "reference_arm", value = "comparator")
  }
  # A plan with both designs has no arm in its sequential rows.
  two <- which(is.na(est$arm))
  data.table::set(est, two, "arm", "intervention")
  data.table::set(est, two, "reference_arm", "comparator")
  keys <- c("enrollment_id", "outcome_var", "follow_up", "estimand", "weights")
  added <- c("label", "group_label", "own_label", "group_by")
  problem <- character(0)
  rows <- lapply(seq_len(nrow(d)), function(i) {
    hit <- rep(TRUE, nrow(est))
    for (k in keys) {
      hit <- hit & est[[k]] %in% d[[k]][i]
    }
    if (!is.na(d$age_group[i])) {
      hit <- hit & est$age_group %in% d$age_group[i]
    }
    own <- est[which(hit)]
    arms <- .exhibit_arms(results, d$enrollment_id[i])
    wanted <- arms$arm[!arms$reference]
    # The main contrasts of clone-censor-weight. The others follow them.
    main <- .exhibit_is_main(own)
    count <- table(factor(own$arm[main], levels = wanted))
    bad <- wanted[count > 1L | (count == 0L & stop_without)]
    if (length(bad)) {
      problem <<- c(
        problem,
        vapply(
          bad,
          function(arm) {
            return(.exhibit_row_name(results, d[i], count[[arm]], arms, arm))
          },
          ""
        )
      )
      return(NULL)
    }
    absent <- lapply(wanted[count == 0L], function(arm) {
      return(.exhibit_no_result(results, d[i], keys, arms, arm))
    })
    own <- own[which(own$arm %in% wanted)]
    own <- data.table::rbindlist(c(list(own), absent), fill = TRUE)
    own <- own[.exhibit_contrast_order(own, wanted)]
    own <- cbind(own, d[rep(i, nrow(own)), added, with = FALSE])
    own$selected <- i
    return(own)
  })
  if (length(problem)) {
    stop(
      "Each selected row MUST have one stored estimate per contrast. ",
      paste(problem, collapse = " "),
      call. = FALSE
    )
  }
  # The columns of the estimates are there without any row.
  return(data.table::rbindlist(c(list(est[0L]), rows), fill = TRUE))
}

# A contrast of a selected trial for which s3 stored no row at all.
.exhibit_no_result <- function(results, d, keys, arms, arm) {
  own <- d[, c(keys, "age_group"), with = FALSE]
  ett <- .plan_ett_reported(results)
  at <- which(
    ett$enrollment_id == d$enrollment_id &
      ett$outcome_var == d$outcome_var &
      ett$follow_up == d$follow_up
  )[1L]
  for (j in intersect(
    c("ett_id", "outcome_name", "outcome_role"),
    names(ett)
  )) {
    data.table::set(own, j = j, value = as.character(ett[[j]][at]))
  }
  own$enrollment_name <- .exhibit_comparison_labels(results, d$enrollment_id)
  own$arm <- arm
  own$reference_arm <- arms$arm[arms$reference]
  own$intervention_name <- arms$arm_name[arms$arm == arm]
  own$comparator_name <- arms$arm_name[arms$reference]
  return(own)
}

# The name of a selected row, with its arms when the comparison has several.
.exhibit_row_name <- function(results, d, n, arms = NULL, arm = NULL) {
  pair <- if (NROW(arms) > 2L) {
    paste0(
      arms$arm_name[arms$arm == arm],
      " vs ",
      arms$arm_name[arms$reference],
      ", "
    )
  }
  return(paste0(
    if (n > 1L) "Several (give `age_group`) for " else "None for ",
    .exhibit_comparison_labels(results, d$enrollment_id),
    " (",
    d$enrollment_id,
    "), ",
    pair,
    d$outcome_var,
    ", ",
    d$follow_up,
    " weeks, ",
    .TTE_ESTIMANDS[[d$estimand]],
    ", ",
    d$weights,
    " weights."
  ))
}

# The numbers that the minimum-events rule withholds.
.EXHIBIT_CONTRASTS <- c(
  "risk_int",
  "risk_cmp",
  "rd",
  "rd_lo",
  "rd_hi",
  "rr",
  "rr_lo",
  "rr_hi",
  "nnt",
  "nnt_lo",
  "nnt_hi",
  "risk_death_int",
  "risk_death_cmp",
  "rd_death",
  "rd_death_lo",
  "rd_death_hi"
)

#' Say whether each row has an estimate, and remove the withheld numbers
#'
#' s3 made the decisions. This function reads them.
#'
#' @param d Rows of estimates or of subgroup levels.
#' @return `d` with `status` and `reason`. `status` is `"estimated"`,
#'   `"withheld"`, `"not estimable"` or `"not computed"`.
#' @noRd
.exhibit_status <- function(d) {
  text <- function(x) return(as.character(x %||% rep(NA, nrow(d))))
  interval <- text(d[["interval_status"]])
  horizon <- text(d[["horizon_status"]])
  ratio <- text(d[["rr_status"]])
  withheld <- .tte_horizon_withheld(horizon) |
    .tte_horizon_withheld(interval) |
    .tte_horizon_withheld(ratio)
  stored <- !(text(d[["rd_stored"]]) %in% "FALSE") &
    !(is.na(interval) & !is.finite(as.numeric(d$rd)))
  bounded <- is.finite(d$rd_lo) & is.finite(d$rd_hi)
  status <- data.table::fcase(
    withheld , "withheld"      ,
    !stored  , "not computed"  ,
    !bounded , "not estimable" ,
    default = "estimated"
  )
  rule <- ifelse(.tte_horizon_withheld(horizon), horizon, interval)
  rule <- ifelse(.tte_horizon_withheld(rule), rule, ratio)
  data.table::set(d, j = "status", value = status)
  data.table::set(
    d,
    j = "reason",
    value = data.table::fcase(
      status == "withheld"      , rule                                             ,
      status == "not computed"  , "the analysis stored no risk difference"         ,
      status == "not estimable" , ifelse(is.na(interval), "no interval", interval) ,
      default = ""
    )
  )
  for (j in intersect(.EXHIBIT_CONTRASTS, names(d))) {
    data.table::set(d, which(withheld), j, NA_real_)
  }
  if ("nnt_direction" %in% names(d)) {
    data.table::set(d, which(withheld), "nnt_direction", NA_character_)
  }
  return(d)
}

#' Apply the minimum-events rule to the exempt comparisons too
#'
#' s3 stores the decision of the rule for an exempt comparison in the windows.
#'
#' @param results The list of `.exhibit_results()`.
#' @param d Rows of `.exhibit_match()`.
#' @return `d`, where a row that fails the rule has the status of the rule.
#' @noRd
.exhibit_judge_exempt <- function(results, d) {
  h <- results$horizons
  for (i in seq_len(nrow(d))) {
    if (!.tte_enrollment_rule_exempt(results$spec, d$enrollment_id[i])) {
      next
    }
    hit <- h$ett_id == d$ett_id[i] & h$estimand == d$estimand[i]
    if (!is.na(d[["analysis"]][i] %||% NA)) {
      hit <- hit &
        h$analysis == d$analysis[i] &
        h$contrast_arm == d$arm[i] &
        h$reference_arm == d$reference_arm[i]
    }
    own <- h[which(hit)]
    if (!nrow(own)) {
      stop(
        "No stored decision of the minimum-events rule for ",
        d$label[i],
        ". Run s3 again.",
        call. = FALSE
      )
    }
    reportable <- own$horizon_reportable_weeks[1L]
    if (reportable >= d$follow_up[i]) {
      next
    }
    data.table::set(d, i, "horizon_status", .exhibit_failed_status(reportable))
    data.table::set(d, i, "horizon_reportable_weeks", reportable)
  }
  return(d)
}

#' The estimates of a selection, ready for a figure or a table
#' @noRd
.exhibit_estimates <- function(
  results,
  selection,
  judge_exempt,
  rate_per,
  subgroups = FALSE,
  stop_without = TRUE
) {
  d <- .exhibit_match(results, selection, stop_without)
  d <- .exhibit_ccw_labels(d)
  if (judge_exempt) {
    d <- .exhibit_judge_exempt(results, d)
  }
  d <- .exhibit_drop_same(d)
  d <- .exhibit_status(d)
  data.table::set(d, j = "is_level", value = FALSE)
  # The second analysis has no result when no entry period allows the follow-up.
  absent <- d$status == "not computed" & .exhibit_is_main(d)
  if (stop_without && any(absent)) {
    stop(
      "s3 computed no risk difference. ",
      paste(
        vapply(
          which(absent),
          function(i) {
            arms <- .exhibit_arms(results, d$enrollment_id[i])
            return(.exhibit_row_name(results, d[i], 0L, arms, d$arm[i]))
          },
          ""
        ),
        collapse = " "
      ),
      call. = FALSE
    )
  }
  if (subgroups) {
    d <- .exhibit_add_levels(results, d, judge_exempt)
  }
  pair <- paste(d$intervention_name, "vs", d$comparator_name)
  shown <- paste(d$group_label, d$label)
  single <- !d$selected %in% d$selected[duplicated(d$selected) & !d$is_level]
  data.table::set(
    d,
    j = "names_arms",
    value = (d$own_label & single) |
      mapply(grepl, tolower(pair), tolower(shown), fixed = TRUE)
  )
  # s3 stores a rate per 100,000 person-years.
  for (j in c("rate_int", "rate_cmp")) {
    data.table::set(d, j = j, value = d[[j]] * rate_per / 1e5)
  }
  data.table::set(d, j = "rate_per", value = as.numeric(rate_per))
  data.table::set(d, j = "role_heading", value = .exhibit_role_heading(d))
  for (j in setdiff(.EXHIBIT_COLUMNS, names(d))) {
    data.table::set(d, j = j, value = NA)
  }
  columns <- c(
    .EXHIBIT_COLUMNS,
    # The sequential design has no such column.
    if (any(!is.na(d[["analysis"]]))) {
      c("analysis", "secondary", "second_left_out")
    }
  )
  return(d[, columns, with = FALSE])
}

.EXHIBIT_COLUMNS <- c(
  "label",
  "group_label",
  "names_arms",
  "role_heading",
  "ett_id",
  "enrollment_id",
  "enrollment_name",
  "outcome_var",
  "outcome_name",
  "outcome_role",
  "follow_up",
  "age_group",
  "estimand",
  "weights",
  "subgroup_name",
  "subgroup_level",
  "arm",
  "reference_arm",
  "intervention_name",
  "comparator_name",
  "events_unweighted_int",
  "py_int",
  "rate_int",
  "events_unweighted_cmp",
  "py_cmp",
  "rate_cmp",
  "rate_per",
  .EXHIBIT_CONTRASTS,
  "nnt_direction",
  "conf_level",
  "interval_status",
  "rr_status",
  "horizon_status",
  "horizon_reportable_weeks",
  "status",
  "reason"
)

# A heading per outcome role, when the outcomes of a comparison have several.
.exhibit_role_heading <- function(d) {
  heading <- c(primary = "Primary outcome", secondary = "Secondary outcomes")
  roles <- unique(stats::na.omit(d$outcome_role))
  if (!all(d$group_by %in% "comparison") || length(roles) < 2L) {
    return(rep(NA_character_, nrow(d)))
  }
  return(unname(heading[d$outcome_role]))
}

#' Add the stored subgroup levels below the estimate of each comparison
#'
#' The labels of a level come from the function that the forest plot of
#' `$export()` uses.
#' @noRd
.exhibit_add_levels <- function(results, d, judge_exempt) {
  if (anyDuplicated(d$selected)) {
    stop("Subgroup levels need comparisons of two arms.", call. = FALSE)
  }
  plan <- .exhibit_plan(results)
  sg <- results$subgroups
  rows <- lapply(seq_len(nrow(d)), function(i) {
    main <- d[i]
    own <- sg[which(
      sg$ett_id == main$ett_id &
        sg$estimand == main$estimand &
        sg$weights == main$weights
    )]
    if (!nrow(own)) {
      stop(
        "No stored subgroup result. ",
        .exhibit_row_name(results, main, 0L),
        call. = FALSE
      )
    }
    levels <- .forest_df_row(plan, main$ett_id, main[0L], own, NA, NA)
    if (main$status == "withheld") {
      levels$horizon_status <- main$horizon_status
    } else if (
      judge_exempt &&
        .tte_enrollment_rule_exempt(results$spec, main$enrollment_id)
    ) {
      levels$horizon_status <- .exhibit_judge_levels(results, main, own)
    }
    levels <- .exhibit_status(levels)
    same <- c(
      "label",
      "group_label",
      "own_label",
      "group_by",
      "selected",
      "age_group",
      "arm",
      "reference_arm"
    )
    for (j in same) {
      # A full column replaces the old one. One value would take its type.
      data.table::set(levels, j = j, value = rep(main[[j]], nrow(levels)))
    }
    data.table::set(levels, j = "is_level", value = TRUE)
    return(rbind(main, levels, fill = TRUE))
  })
  return(data.table::rbindlist(rows, fill = TRUE))
}

#' The status of the levels of an exempt comparison under the rule
#'
#' @param results The list of `.exhibit_results()`.
#' @param main The row of the whole comparison.
#' @param own Its rows of `results$subgroups`.
#' @return Character, the `horizon_status` of each level. The function stops
#'   when the results object holds no decision for a level.
#' @noRd
.exhibit_judge_levels <- function(results, main, own) {
  stored <- results$subgroup_windows
  return(vapply(
    seq_len(nrow(own)),
    function(i) {
      hit <- which(
        stored$ett_id == main$ett_id &
          stored$estimand == main$estimand &
          stored$subgroup_var == own$subgroup_var[i] &
          stored$subgroup_level == own$subgroup_level[i]
      )
      if (!length(hit) || is.na(stored$withheld[hit[1L]])) {
        stop(
          "The results object holds no decision of the minimum-events rule for ",
          "the level ",
          .tte_level_text(own$subgroup_level[i]),
          " of ",
          own$subgroup_var[i],
          " in ",
          .exhibit_comparison_labels(results, main$enrollment_id),
          " (",
          main$enrollment_id,
          "). Export the results again with this version of swereg.",
          call. = FALSE
        )
      }
      if (!stored$withheld[hit[1L]]) {
        return(as.character(own$horizon_status[i]))
      }
      return(.exhibit_failed_status(stored$reportable_weeks[hit[1L]]))
    },
    ""
  ))
}

.exhibit_failed_status <- function(weeks) {
  return(paste0(
    .HORIZON_STATUS_PREFIX,
    ": reportable to week ",
    .doc_count(weeks)
  ))
}

#' Get stored estimates for a forest plot or a table
#'
#' The data hold one row per comparison, outcome, follow-up, estimand, weighting and contrast.
#' The comparisons and outcomes default to those of `study$reporting`, and the other choices to `study$primary_result`.
#'
#' @param results The results object that `$export_tables()` wrote to `results.qs2`, or a [TTEPlan].
#' @param enrollments,outcomes Enrollment ids and outcome variables, in display order.
#' @param follow_up Follow-up times in weeks.
#' @param estimand,weights `"pp"` or `"itt"`, and `"truncated"` or `"untruncated"`. Each MAY hold both values.
#' @param age_group An age group of the trial grid, if several trials differ in it.
#' @param roles The roles in `study$reporting$comparisons` that the default comparisons have, in display order.
#' @param rows A data.frame with one row per estimate, for rows that differ in several choices.
#'   Its columns are any of `label`, `group`, `enrollment`, `outcome`, `follow_up`, `estimand`, `weights` and `age_group`.
#'   An absent column takes the value of `study$primary_result`.
#' @param labels A named vector, enrollment id = label of the comparison.
#' @param group_by The heading above the rows: `"comparison"`, `"outcome"`, `"follow_up"` or `"none"`.
#'   The default is `"comparison"` for several comparisons and outcomes.
#'   With `rows`, the default is `"none"`, and the column `group` replaces this argument.
#' @param subgroups Whether to add the stored subgroup levels below each comparison.
#' @param withheld `"keep"`, or `"drop"` to leave out what the minimum-events rule withheld.
#' @param judge_exempt Whether to withhold an exempt comparison that fails the minimum-events rule, and each of its subgroup levels that fails it.
#' @param rate_per The person-years in the base of the rates.
#' @return A data.table with the labels, the selection, `arm`, `reference_arm`, the events, person-years and rates, and the estimates.
#'   `status` is `"estimated"`, `"withheld"` or `"not estimable"`, and `reason` explains the last two.
#'   With clone-censor-weight, a trial has one row for each arm against the comparator and, with `secondary = TRUE`, for each pair of minima.
#'   `analysis` is `"all_periods"`, or `"full_follow_up"` for the entry periods that allow the whole follow-up.
#'   If all entry periods allow it and the reporting decisions of both analyses are the same, the second analysis is left out.
#'   The table and the forest plot then say so in a note.
#'   A withheld estimate is missing.
#'   The function stops if a selected row has no stored estimate, and names it.
#' @family tte_exhibits
#' @seealso [tteplan_forest_plot()], [tteplan_estimates_table()], [tteplan_not_estimated_data()], `vignette("tte-exhibits")`.
#' @examples
#' \dontrun{
#' results <- qs2::qs_read("results/v001/results.qs2")
#' tteplan_forest_plot(tteplan_estimates_data(results))
#' tteplan_forest_plot(tteplan_estimates_data(results, rows = data.frame(
#'   label = c("Per protocol", "Intention to treat", "Untruncated weights"),
#'   estimand = c("pp", "itt", "pp"),
#'   weights = c("truncated", "truncated", "untruncated")
#' )))
#' }
#' @export
tteplan_estimates_data <- function(
  results,
  enrollments = NULL,
  outcomes = NULL,
  follow_up = NULL,
  estimand = NULL,
  weights = "truncated",
  age_group = NULL,
  roles = c("main", "negative_control"),
  rows = NULL,
  labels = NULL,
  group_by = NULL,
  subgroups = FALSE,
  withheld = c("keep", "drop"),
  judge_exempt = FALSE,
  rate_per = 10000
) {
  withheld <- match.arg(withheld)
  results <- .exhibit_results(results)
  selection <- if (is.null(rows)) {
    reported <- .exhibit_reporting(results, roles)
    enrollments <- enrollments %||% reported$enrollments
    outcomes <- outcomes %||% reported$outcomes
    if (!length(enrollments) || !length(outcomes)) {
      stop(
        "The specification declares no study.reporting with these roles, so ",
        "give `enrollments` and `outcomes`.",
        call. = FALSE
      )
    }
    .exhibit_grid(
      enrollments,
      outcomes,
      .exhibit_primary(results, "weeks", follow_up),
      .exhibit_primary(results, "estimand", estimand),
      weights,
      age_group
    )
  } else {
    .exhibit_given_rows(results, rows)
  }
  selection <- .exhibit_label_rows(results, selection, labels, group_by)
  d <- .exhibit_estimates(
    results,
    selection,
    judge_exempt,
    rate_per,
    subgroups
  )
  if (withheld == "drop") {
    d <- d[which(d$status != "withheld")]
  }
  return(d[])
}

#' Get the comparisons that were not estimated
#'
#' The data hold one row per trial of the grid without a reported risk difference, with the reason.
#' A comparison that is exempt from the minimum-events rule appears only with `judge_exempt = TRUE`.
#'
#' @inheritParams tteplan_estimates_data
#' @param enrollments,outcomes,follow_up,estimand Values to keep. The default keeps every trial of the grid and every stored estimand.
#' @param weights `"truncated"`, `"untruncated"` or both.
#' @return A data.table with the columns of [tteplan_estimates_data()].
#'   `status` is `"withheld"`, `"not estimable"` or `"not computed"`, and `reason` explains it.
#'   The table has no rows if every trial has an estimate.
#' @family tte_exhibits
#' @seealso [tteplan_estimates_table()], `vignette("tte-exhibits")`.
#' @examples
#' \dontrun{
#' results <- qs2::qs_read("results/v001/results.qs2")
#' tteplan_estimates_table(tteplan_not_estimated_data(results))
#' }
#' @export
tteplan_not_estimated_data <- function(
  results,
  enrollments = NULL,
  outcomes = NULL,
  follow_up = NULL,
  estimand = NULL,
  weights = "truncated",
  labels = NULL,
  judge_exempt = FALSE,
  rate_per = 10000
) {
  results <- .exhibit_results(results)
  ett <- .plan_ett_reported(results)
  keep <- list(
    enrollment_id = enrollments,
    outcome_var = outcomes,
    follow_up = follow_up
  )
  for (k in names(keep)) {
    unknown <- setdiff(keep[[k]], ett[[k]])
    if (length(unknown)) {
      stop(
        "The trial grid has no ",
        k,
        " ",
        paste(unknown, collapse = ", "),
        ".",
        call. = FALSE
      )
    }
    if (!is.null(keep[[k]])) {
      ett <- ett[which(ett[[k]] %in% keep[[k]])]
    }
  }
  stored <- unique(results$estimates$estimand)
  estimand <- estimand %||% intersect(names(.TTE_ESTIMANDS), stored)
  .exhibit_choice(estimand, names(.TTE_ESTIMANDS), "estimand")
  .exhibit_choice(weights, c("truncated", "untruncated"), "weights")
  each <- length(estimand) * length(weights)
  i <- rep(seq_len(nrow(ett)), each = each)
  selection <- data.table::data.table(
    enrollment_id = as.character(ett$enrollment_id)[i],
    outcome_var = as.character(ett$outcome_var)[i],
    follow_up = as.numeric(ett$follow_up)[i],
    estimand = rep(rep(estimand, each = length(weights)), nrow(ett)),
    weights = rep(weights, length(estimand) * nrow(ett)),
    age_group = as.character(ett[["age_group"]] %||% NA_character_)[
      if (is.null(ett[["age_group"]])) 1L else i
    ]
  )
  # Clone-censor-weight has no intention-to-treat analysis.
  absent <- selection$estimand == "itt" &
    .tte_ett_is_ccw(selection, results$spec)
  selection <- selection[!absent]
  selection <- .exhibit_label_rows(results, selection, labels, "none")
  d <- .exhibit_estimates(
    results,
    selection,
    judge_exempt,
    rate_per,
    stop_without = FALSE
  )
  return(d[which(d$status != "estimated")])
}

#' Format estimates as a table
#'
#' The cells have the text of [tteplan_forest_plot()].
#' For clone-censor-weight, the table shows the risk in each arm in place of the events, person-years and rates.
#'
#' @param data The data of [tteplan_estimates_data()] or [tteplan_not_estimated_data()].
#' @param label_header The heading of the column with the labels.
#' @param rate_per The person-years in the base of the rates. The default is that of the data.
#' @return A data.table for display. The column `Reason` appears if a row has no estimate.
#' @family tte_exhibits
#' @seealso `vignette("tte-exhibits")`.
#' @examples
#' d <- data.frame(
#'   label = c("Per protocol", "Intention to treat"), group_label = NA,
#'   intervention_name = "Drug X", comparator_name = "No drug X",
#'   events_unweighted_int = c(15, 18), py_int = c(992, 1200),
#'   rate_int = c(151, 150), events_unweighted_cmp = c(20, 22),
#'   py_cmp = c(989, 1190), rate_cmp = c(202, 185), rate_per = 10000,
#'   rd = c(-0.005, NA), rd_lo = c(-0.009, NA), rd_hi = c(-0.001, NA),
#'   rr = c(0.75, NA), rr_lo = c(0.6, NA), rr_hi = c(0.95, NA),
#'   interval_status = "ok", rr_status = "ok",
#'   horizon_status = c("all windows pass", "below minimum-events rule: week 52"),
#'   status = c("estimated", "withheld"),
#'   reason = c("", "below minimum-events rule: week 52")
#' )
#' tteplan_estimates_table(d)
#' @export
tteplan_estimates_table <- function(
  data,
  label_header = "Analysis",
  rate_per = NULL
) {
  df <- .forest_prepare(data.table::as.data.table(data), rate_per)
  conf <- stats::na.omit(df[["conf_level"]])
  ci <- paste0(
    " (",
    .ff_conf_pct(if (length(conf)) conf[1L] else 0.95),
    "% CI)"
  )
  arms <- if (nrow(df)) {
    .forest_arms(df)
  } else {
    c(intervention = "Intervention", comparator = "Comparator")
  }
  if (nrow(df)) {
    df <- .forest_text_cells(df, NULL)
  } else {
    cells <- c("txt_desc", "txt_int", "txt_cmp", "txt_rd", "txt_rr", "txt_nnt")
    data.table::set(df, j = cells, value = character(0))
  }
  if (.exhibit_all_ccw(df)) {
    return(.exhibit_note_row(
      .exhibit_ccw_table(df, label_header, ci),
      .exhibit_same_note(df)
    ))
  }
  absent <- which(df[["status"]] == "not computed")
  data.table::set(df, absent, c("txt_rd", "txt_rr"), "not computed")
  base <- .doc_count(c(df$rate_per, rate_per, 10000)[1L])
  counts <- paste0(": events / person-years / rate per ", base)
  out <- data.table::data.table(
    df$txt_desc,
    df$txt_int,
    df$txt_cmp,
    df$txt_rd,
    df$txt_rr,
    df$txt_nnt
  )
  data.table::setnames(
    out,
    c(
      label_header,
      paste0(arms, counts),
      paste0("Risk difference per 10,000", ci),
      paste0("Risk ratio", ci),
      "Number needed to treat"
    )
  )
  if (any(nzchar(df$group_label) %in% TRUE & !is.na(df$group_label))) {
    out <- cbind(Group = df$group_label, out)
  }
  reason <- df[["reason"]]
  if (any(nzchar(reason))) {
    out$Reason <- reason
  }
  return(.exhibit_note_row(out, .exhibit_same_note(df))[])
}
