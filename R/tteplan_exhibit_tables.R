# The supplement tables of a study: adherence, feasibility, protocol and
# variables. Each `*_data()` function gives the values, and the `*_table()`
# function of the same name formats them.

#' Get protocol adherence by week
#'
#' The data hold one row per comparison, arm and week, with the unweighted counts of person-trials.
#'
#' @inheritParams tteplan_estimates_data
#' @param enrollments Enrollment ids. The default takes every enrollment with stored counts.
#' @param weeks The weeks. The default takes weeks 13 and 26 and each multiple of 52, up to the last stored week.
#' @return A data.table with `label`, the arm, `week`, `n_observed`, `n_on_protocol` and `percent`, the percentage on protocol.
#' @family tte_exhibits
#' @seealso [tteplan_adherence_table()], `vignette("tte-exhibits")`.
#' @examples
#' \dontrun{
#' results <- qs2::qs_read("results/v001/results.qs2")
#' tteplan_adherence_table(tteplan_adherence_data(results))
#' }
#' @export
tteplan_adherence_data <- function(
  results,
  enrollments = NULL,
  weeks = NULL,
  labels = NULL
) {
  results <- .exhibit_results(results)
  d <- results$adherence
  ids <- .exhibit_stored_ids(results, d, enrollments, "adherence counts")
  d <- d[which(d$enrollment_id %in% ids)]
  arms <- .exhibit_arms(results, ids)
  .exhibit_require(
    results,
    d,
    arms,
    data.table::data.table(week = weeks %||% numeric()),
    "adherence counts"
  )
  d <- .tte_adherence_at(d, weeks)
  i <- match(
    paste(d$enrollment_id, d$arm),
    paste(arms$enrollment_id, arms$arm)
  )
  out <- cbind(
    label = unname(.exhibit_comparison_labels(
      results,
      d$enrollment_id,
      labels
    )),
    arms[i],
    d[, c("week", "n_observed", "n_on_protocol", "percent"), with = FALSE]
  )
  return(out[order(match(out$enrollment_id, ids), out$arm_order, out$week)])
}

#' Stop unless every arm has every requested value
#'
#' @param results The list of `.exhibit_results()`.
#' @param d Stored rows with `enrollment_id`, `arm` and the columns of `wanted`.
#' @param arms The rows of `.exhibit_arms()` that MUST be there.
#' @param wanted One row per requested combination. No row asks for nothing.
#' @param what What is missing, for the message.
#' @noRd
.exhibit_require <- function(results, d, arms, wanted, what) {
  if (!nrow(wanted)) {
    return(invisible(NULL))
  }
  key <- function(x) return(do.call(paste, c(unname(as.list(x)), sep = "\r")))
  columns <- c("enrollment_id", "arm", names(wanted))
  stored <- key(d[, lapply(.SD, as.character), .SDcols = columns])
  i <- rep(seq_len(nrow(arms)), each = nrow(wanted))
  j <- rep(seq_len(nrow(wanted)), nrow(arms))
  all <- cbind(arms[i, c("enrollment_id", "arm"), with = FALSE], wanted[j])
  gone <- which(
    !key(all[, lapply(.SD, as.character), .SDcols = columns]) %in% stored
  )
  if (!length(gone)) {
    return(invisible(NULL))
  }
  values <- wanted[j[gone]]
  text <- vapply(
    seq_along(gone),
    function(k) {
      return(paste(names(values), unlist(values[k]), collapse = ", "))
    },
    ""
  )
  id <- arms$enrollment_id[i[gone]]
  stop(
    "No stored ",
    what,
    " for ",
    paste(
      unique(paste0(
        .exhibit_comparison_labels(results, id),
        " (",
        id,
        "): ",
        text
      )),
      collapse = "; "
    ),
    ".",
    call. = FALSE
  )
}

#' The requested enrollments, or all with stored rows
#' @noRd
.exhibit_stored_ids <- function(results, d, enrollments, what) {
  stored <- unique(as.character(d$enrollment_id))
  ids <- as.character(enrollments %||% intersect(.exhibit_ids(results), stored))
  absent <- setdiff(ids, stored)
  if (length(absent) || !length(ids)) {
    stop(
      "No stored ",
      what,
      if (length(absent)) {
        paste(
          " of",
          paste(
            .exhibit_comparison_labels(results, absent),
            paste0("(", absent, ")"),
            collapse = ", "
          )
        )
      },
      ".",
      call. = FALSE
    )
  }
  return(ids)
}

#' Format protocol adherence as a table
#'
#' @param data The data of [tteplan_adherence_data()].
#' @return A data.table for display, with one row per comparison, arm and week.
#' @family tte_exhibits
#' @seealso `vignette("tte-exhibits")`.
#' @examples
#' tteplan_adherence_table(data.frame(
#'   label = "Drug X vs no drug X", arm_name = "Drug X", week = c(13, 26),
#'   n_observed = c(500000, 480000), n_on_protocol = c(450000, 380000),
#'   percent = c(90, 79.17)
#' ))
#' @export
tteplan_adherence_table <- function(data) {
  return(data.table::data.table(
    Comparison = data$label,
    Arm = data$arm_name,
    Week = .doc_count(data$week),
    Observed = .doc_count(data$n_observed),
    `On protocol` = .doc_count(data$n_on_protocol),
    `On protocol, %` = .exhibit_decimal(data$percent)
  ))
}

.exhibit_decimal <- function(x) {
  return(ifelse(
    is.na(x),
    "-",
    formatC(x, format = "f", digits = 1L, big.mark = ",")
  ))
}

#' Get the decisions of the minimum-events rule by year
#'
#' The data hold one row per trial, estimand, follow-up window and arm.
#' An exempt comparison has the decision that the rule would make.
#' For clone-censor-weight, `pass` is the decision that `$s3_analyze()` uses for the contrast up to the end of the window.
#' `reason` says when another follow-up or an arm of the contrast decides.
#'
#' @inheritParams tteplan_estimates_data
#' @param enrollments,outcomes,follow_up,estimand The trials.
#'   The defaults take every enrollment that reports the outcome and the follow-up of `study$primary_result`, and every stored estimand.
#' @return A data.table with `label`, the selection, the arm, `window_lo` and `window_hi` in weeks, `events_expected`, `threshold`, `pass` and `exempt`.
#'   With `follow_up` and without `enrollments`, a comparison without a requested follow-up has one row with `planned = FALSE`.
#'   The function stops if no comparison has the follow-up, or a requested outcome.
#' @family tte_exhibits
#' @seealso [tteplan_feasibility_table()], `vignette("tte-reporting")`, `vignette("tte-exhibits")`.
#' @examples
#' \dontrun{
#' results <- qs2::qs_read("results/v001/results.qs2")
#' tteplan_feasibility_table(tteplan_feasibility_data(results))
#' }
#' @export
tteplan_feasibility_data <- function(
  results,
  enrollments = NULL,
  outcomes = NULL,
  follow_up = NULL,
  estimand = NULL,
  labels = NULL
) {
  results <- .exhibit_results(results)
  outcomes <- .exhibit_primary(results, "outcome", outcomes)
  weeks <- .exhibit_primary(results, "weeks", follow_up)
  reported <- .plan_ett_reported(results)
  .exhibit_require_outcomes(reported, outcomes, weeks)
  h <- results$horizons
  asked <- estimand
  if (!is.null(asked)) {
    .exhibit_choice(asked, names(.TTE_ESTIMANDS), "estimand")
  }
  estimand <- estimand %||% intersect(names(.TTE_ESTIMANDS), h$estimand)
  ett <- reported[which(
    reported$outcome_var %in% outcomes & reported$follow_up %in% weeks
  )]
  ids <- .exhibit_stored_ids(
    results,
    ett,
    enrollments,
    "trial with this outcome and follow-up"
  )
  ett <- ett[which(ett$enrollment_id %in% ids)]
  unplanned <- NULL
  if (!is.null(enrollments)) {
    .exhibit_require_trials(results, ett, ids, outcomes, weeks)
  } else if (!is.null(follow_up)) {
    ids <- intersect(.exhibit_ids(results), reported$enrollment_id)
    unplanned <- .exhibit_unplanned(results, ett, ids, outcomes, weeks)
  }
  selection <- data.table::data.table(
    enrollment_id = as.character(ett$enrollment_id),
    outcome_var = as.character(ett$outcome_var),
    follow_up = as.numeric(ett$follow_up),
    estimand = "pp",
    weights = "truncated",
    ett_id = as.character(ett$ett_id),
    age_group = as.character(
      ett[["age_group"]] %||% rep(NA_character_, nrow(ett))
    ),
    planned = TRUE
  )
  selection <- rbind(selection, unplanned, fill = TRUE)
  selection <- .exhibit_label_rows(results, selection, labels, "none")
  selection <- selection[order(
    match(selection$enrollment_id, ids),
    match(selection$outcome_var, outcomes),
    selection$follow_up
  )]
  at <- which(h$estimand %in% estimand & h$ett_id %in% selection$ett_id)
  h <- h[at]
  # A default estimand MAY be absent in one trial, and a requested one MUST NOT.
  text <- selection$label[
    selection$planned & !selection$ett_id %in% h$ett_id
  ]
  for (e in asked) {
    gone <- selection$planned &
      !selection$ett_id %in% h$ett_id[h$estimand == e]
    text <- c(
      text,
      paste0(selection$label[gone], ", ", .TTE_ESTIMANDS[[e]], recycle0 = TRUE)
    )
  }
  if (length(text)) {
    stop(
      "No stored decision of the minimum-events rule for ",
      paste(unique(text), collapse = "; "),
      ". Run s3 again.",
      call. = FALSE
    )
  }
  i <- match(h$ett_id, selection$ett_id)
  arms <- .exhibit_arms(results, ids)
  id <- selection$enrollment_id[i]
  arm <- match(paste(id, h$arm), paste(arms$enrollment_id, arms$arm))
  out <- cbind(
    selection[
      i,
      c("label", "ett_id", "outcome_var", "follow_up", "planned"),
      with = FALSE
    ],
    arms[arm],
    data.table::data.table(
      estimand = h$estimand,
      window_lo = h$window_lo,
      window_hi = h$window_hi,
      events_expected = h$events_expected,
      threshold = h$min_expected_events_per_arm_per_year,
      pass = h$pass,
      exempt = vapply(
        id,
        function(e) return(.tte_enrollment_rule_exempt(results$spec, e)),
        NA
      )
    )
  )
  if (any(!is.na(h[["analysis"]]))) {
    out <- .exhibit_ccw_windows(out, h, results$spec, id)
  }
  gone <- which(!selection$planned)
  out <- rbind(
    out,
    selection[
      gone,
      c(
        "label",
        "enrollment_id",
        "outcome_var",
        "follow_up",
        "planned"
      ),
      with = FALSE
    ],
    fill = TRUE
  )
  i <- c(i, gone)
  return(out[order(
    i,
    match(out$label, unique(out$label)),
    match(out$estimand, names(.TTE_ESTIMANDS)),
    out$window_lo,
    out$arm_order
  )])
}

# Each requested outcome MUST have a trial with a requested follow-up.
.exhibit_require_outcomes <- function(ett, outcomes, weeks) {
  absent <- setdiff(outcomes, ett$outcome_var[ett$follow_up %in% weeks])
  if (length(absent)) {
    stop(
      "No comparison has a trial of the outcome ",
      paste(absent, collapse = ", "),
      " with a follow-up of ",
      paste(.doc_count(weeks), collapse = " or "),
      " weeks.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# The requested trials that the grid does not have.
.exhibit_absent_trials <- function(ett, ids, outcomes, weeks) {
  all <- .exhibit_grid(ids, outcomes, weeks, "pp", "truncated")
  key <- function(x) return(paste(x$enrollment_id, x$outcome_var, x$follow_up))
  return(all[which(!key(all) %in% key(ett))])
}

#' The requested follow-ups that the specification does not plan for a comparison
#'
#' `only_enrollments` can give a follow-up to some comparisons only. The
#' function stops when no comparison has a follow-up, and when the grid lacks a
#' trial that the specification plans.
#'
#' @return Rows of a selection with `planned = FALSE`.
#' @noRd
.exhibit_unplanned <- function(results, ett, ids, outcomes, weeks) {
  nowhere <- setdiff(weeks, ett$follow_up)
  if (length(nowhere)) {
    stop(
      "No comparison has a trial with a follow-up of ",
      paste(.doc_count(nowhere), collapse = ", "),
      " weeks.",
      call. = FALSE
    )
  }
  gone <- .exhibit_absent_trials(ett, ids, outcomes, weeks)
  planned <- vapply(
    seq_len(nrow(gone)),
    function(i) {
      return(any(vapply(
        results$spec$follow_up,
        function(f) {
          return(
            f$weeks == gone$follow_up[i] &&
              .tte_follow_up_applies(f, gone$enrollment_id[i])
          )
        },
        NA
      )))
    },
    NA
  )
  .exhibit_stop_trials(results, gone[which(planned)])
  gone <- gone[which(!planned)]
  gone$planned <- rep(FALSE, nrow(gone))
  return(gone)
}

# Each requested enrollment MUST have a trial for each outcome and follow-up.
.exhibit_require_trials <- function(results, ett, ids, outcomes, weeks) {
  gone <- .exhibit_absent_trials(ett, ids, outcomes, weeks)
  return(.exhibit_stop_trials(results, gone))
}

.exhibit_stop_trials <- function(results, gone) {
  if (nrow(gone)) {
    stop(
      "The trial grid has no trial for ",
      paste0(
        .exhibit_comparison_labels(results, gone$enrollment_id),
        " (",
        gone$enrollment_id,
        "), ",
        gone$outcome_var,
        ", ",
        gone$follow_up,
        " weeks",
        collapse = "; "
      ),
      ".",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

#' Format the decisions of the minimum-events rule as a table
#'
#' @param data The data of [tteplan_feasibility_data()].
#' @return A data.table for display.
#' @family tte_exhibits
#' @seealso `vignette("tte-exhibits")`.
#' @examples
#' tteplan_feasibility_table(data.frame(
#'   label = "Drug X vs no drug X", estimand = "pp", window_lo = 0,
#'   window_hi = 52, arm_name = c("Drug X", "No drug X"),
#'   events_expected = c(4.2, 8.4), threshold = 5, pass = FALSE, exempt = FALSE
#' ))
#' @export
tteplan_feasibility_table <- function(data) {
  planned <- !(data[["planned"]] %in% FALSE)
  if (is.null(data[["planned"]])) {
    planned <- rep(TRUE, nrow(data))
  }
  cell <- function(x) return(ifelse(planned & !is.na(x), x, "-"))
  # Only clone-censor-weight has a reason.
  reason <- data[["reason"]] %||% rep("", nrow(data))
  reason[is.na(reason)] <- ""
  end <- ifelse(planned, data$window_hi, data[["follow_up"]] %||% NA)
  start <- ifelse(planned, data$window_lo, 0)
  return(data.table::data.table(
    Comparison = paste0(
      data$label,
      ifelse(data$exempt %in% TRUE, " (exempt)", "")
    ),
    Estimand = cell(unname(.TTE_ESTIMANDS[data$estimand])),
    Weeks = paste(.doc_count(start), "to", .doc_count(end)),
    Arm = cell(data$arm_name),
    `Expected events` = cell(.exhibit_decimal(data$events_expected)),
    `Events needed` = cell(.doc_count(data$threshold)),
    `Rule met` = ifelse(
      planned,
      paste0(
        ifelse(data$pass, "Yes", "No"),
        ifelse(nzchar(reason), paste0(", ", reason), "")
      ),
      "Follow-up not planned"
    )
  ))
}

#' Get the target trial protocol
#'
#' The data hold the seven components of `$get_protocol_table()` for one emulated trial.
#'
#' @inheritParams tteplan_select_ett
#' @return A data.table with `component`, `specification` and `emulation`.
#'   The last two are list columns with one element per line, because `writeit::block()` refuses a text column that holds a formatted number.
#' @family tte_exhibits
#' @seealso [tteplan_protocol_table()], `vignette("tte-exhibits")`.
#' @examples
#' \dontrun{
#' results <- qs2::qs_read("results/v001/results.qs2")
#' tteplan_protocol_table(tteplan_protocol_data(results))
#' }
#' @export
tteplan_protocol_data <- function(
  results,
  enrollment = NULL,
  outcome = NULL,
  follow_up = NULL,
  age_group = NULL
) {
  results <- .exhibit_results(results)
  if (is.null(results$censoring_settings)) {
    stop(
      "The results object holds no `censoring_settings`. Export it again.",
      call. = FALSE
    )
  }
  ett <- tteplan_select_ett(results, enrollment, outcome, follow_up, age_group)
  plan <- .exhibit_plan(results)
  d <- .build_protocol_table(
    results$spec,
    .protocol_context(plan, ett$ett_id)
  )
  return(data.table::data.table(
    component = d[[1L]],
    specification = .exhibit_text(d[[2L]]),
    emulation = .exhibit_text(d[[3L]])
  ))
}

#' Format the target trial protocol as a table
#'
#' @param data The data of [tteplan_protocol_data()].
#' @param replace A named vector, text of the specification = words of the paper.
#'   The function replaces each text in this order, as written.
#' @return A data.table for display, with three columns.
#' @family tte_exhibits
#' @seealso `vignette("tte-exhibits")`.
#' @examples
#' d <- data.frame(component = "Outcome")
#' d$specification <- list("Stroke")
#' d$emulation <- list(c("Outcome variable: osd_stroke", "First event"))
#' tteplan_protocol_table(d, replace = c(osd_stroke = "stroke"))
#' @export
tteplan_protocol_table <- function(data, replace = NULL) {
  words <- function(x) {
    x <- .exhibit_text_cells(x)
    for (k in seq_along(replace)) {
      x <- gsub(names(replace)[k], replace[[k]], x, fixed = TRUE)
    }
    return(x)
  }
  return(data.table::data.table(
    `Protocol component` = data$component,
    `Target trial specification` = words(data$specification),
    `Target trial emulation` = words(data$emulation)
  ))
}

#' Get the study variables
#'
#' The data hold one row per variable and use in one comparison: the treatment, criteria, outcomes, confounders and subgroups.
#' The descriptions come from the `document_sources` of the plan.
#'
#' @inheritParams tteplan_table1_data
#' @return A data.table with `role`, `column`, `variable`, `definition`, `source`, `codes` and `window`.
#'   `variable`, `definition`, `source` and `codes` are list columns, as in [tteplan_protocol_data()].
#' @family tte_exhibits
#' @seealso [tteplan_variables_table()], `vignette("tte-exhibits")`.
#' @examples
#' \dontrun{
#' results <- qs2::qs_read("results/v001/results.qs2")
#' tteplan_variables_table(tteplan_variables_data(results))
#' }
#' @export
tteplan_variables_data <- function(results, enrollment = NULL) {
  results <- .exhibit_results(results)
  eid <- as.character(.exhibit_primary(results, "enrollment", enrollment))
  .exhibit_comparison_labels(results, eid)
  uses <- results$variables
  if (is.null(uses)) {
    stop(
      "The results object holds no `variables`. Give `document_sources` when ",
      "you build the plan, and export again.",
      call. = FALSE
    )
  }
  uses <- unique(uses[which(uses$enrollment_id == eid)])
  # The rare-condition rule turned these confounders into criteria.
  excluded <- .tte_sparse_report(.exhibit_plan(results))$excluded_vars
  column <- ifelse(is.na(uses$derived), uses$variable, uses$derived)
  role <- uses$role
  role[role == "confounder" & column %in% excluded] <- "exclusion"
  text <- .SAP_ROLES[role]
  out <- data.table::data.table(
    role = unname(paste0(
      toupper(substr(text, 1L, 1L)),
      substring(text, 2L)
    )),
    column = column,
    variable = .exhibit_text(uses$label),
    definition = .exhibit_text(uses$definition),
    source = .exhibit_text(uses$source),
    codes = .exhibit_text(ifelse(is.na(uses$method), uses$codes, uses$method)),
    window = .doc_window_text(uses$window)
  )
  at <- order(match(role, names(.SAP_ROLES)))
  return(out[at])
}

#' Format the study variables as a table
#'
#' @param data The data of [tteplan_variables_data()].
#' @return A data.table for display.
#' @family tte_exhibits
#' @seealso `vignette("tte-exhibits")`.
#' @examples
#' d <- data.frame(role = "Outcome", window = NA)
#' d$variable <- list("Stroke")
#' d$definition <- list("First hospital visit")
#' d$source <- list("Patient register")
#' d$codes <- list("^I63, ^I64")
#' tteplan_variables_table(d)
#' @export
tteplan_variables_table <- function(data) {
  cell <- function(x) {
    x <- if (is.list(x)) .exhibit_text_cells(x) else as.character(x)
    return(ifelse(is.na(x) | !nzchar(x), "-", x))
  }
  return(data.table::data.table(
    Role = data$role,
    Variable = cell(data$variable),
    Definition = cell(data$definition),
    Source = cell(data$source),
    `Codes or method` = cell(data$codes),
    Window = cell(data$window)
  ))
}
