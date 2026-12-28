# TTEEnrollment members that show the object and return its data: print,
# check_version, extract, summary and table1. The class itself is in
# r6_tteenrollment.R.

#' @include r6_tteenrollment.R
#' @description Print the TTEEnrollment object.
#' @param ... Ignored.
TTEEnrollment$set(
  "public",
  "print",
  function(...) {
    cat("<TTEEnrollment>\n")
    cat("  Stage:", self$enrollment_stage, "\n")
    cat("  Data level:", self$data_level, "\n")
    cat("  Design:", self$design$id_var, "~", self$design$treatment_var, "\n")
    cat("  Outcomes:", paste(self$design$outcome_vars, collapse = ", "), "\n")
    cat(
      "  Data:",
      format(nrow(self$data), big.mark = ","),
      "rows x",
      ncol(self$data),
      "cols\n"
    )
    split <- self$split_report
    if (!is.null(split) && nrow(split) > 0L) {
      at <- which(split$splits > 0)
      cat(
        "  Rows at enrollment:",
        format(split$rows_before[1L], big.mark = ",", scientific = FALSE),
        "before the split,",
        format(split$rows_after[1L], big.mark = ",", scientific = FALSE),
        "after"
      )
      if (length(at) > 0L) {
        cat(
          ". Splits:",
          paste(
            split$confounder[at],
            format(
              split$splits[at],
              big.mark = ",",
              scientific = FALSE,
              trim = TRUE
            ),
            collapse = ", "
          )
        )
      }
      cat("\n")
    }
    if (length(self$steps_completed) > 0) {
      cat("  Steps:", paste(self$steps_completed, collapse = " -> "), "\n")
    }
    if (!is.null(self$active_outcome)) {
      cat("  Active outcome:", self$active_outcome, "\n")
    }
    if (length(self$weight_cols) > 0) {
      cat("  Weights:", paste(self$weight_cols, collapse = ", "), "\n")
    }
    return(invisible(self))
  }
)

#' @description Check this object's schema version against the current
#' class version. It stops when the object carries an older schema.
#' @details `.TTE_ENROLLMENT_SCHEMA_VERSION` is `11L`. It rises when a
#' stored field changes meaning, or when a reader needs a new field.
#' Schema 4 stores the fill summary in `fill_summary` and the
#' propensity-model diagnostics in `ps_fit`. Schema 5 names the panel
#' column `enrollment_period_id`. Schema 6 names the calendar period of
#' each row `period_id`. Schema 7 carries the rare-condition rule. In
#' schema 8, an outcome excludes a candidate person-trial only when it
#' falls inside the enrollment period. In schema 9, the treatment model and the
#' time-zero deviation model hold a term for the enrollment period, and
#' `weeks_to_death` holds the week of death when the design names `death_var`.
#' In schema 10, a row ends where a confounder changes, and the time-zero
#' deviation model reads `confounders_before_time_zero`.
#' Schema 11 removes obsolete estimation methods from saved enrollments.
#' [qs2_read()] refuses every enrollment below schema 11 before this check
#' runs. The check refuses the same objects.
#' @return `invisible(TRUE)` when the versions match. It stops otherwise.
TTEEnrollment$set(
  "public",
  "check_version",
  function() {
    current <- .TTE_ENROLLMENT_SCHEMA_VERSION
    saved <- private$.schema_version %||% 0L
    if (saved < current) {
      stop(
        class(self)[1],
        " on disk has schema version ",
        saved,
        " but this swereg requires version ",
        current,
        ".\n",
        "An earlier swereg wrote this object, and this release does not read ",
        "its schema. Schema 4 stores the fill summary in `fill_summary` and ",
        "the propensity-model diagnostics in `ps_fit`, and this release ",
        "reads both. Re-run s1 to rebuild it.",
        call. = FALSE
      )
    }
    return(invisible(TRUE))
  }
)

#' @description Extract the data.table from the trial object.
#' @return A data.table with the processed trial data.
TTEEnrollment$set(
  "public",
  "extract",
  function() {
    return(self$data)
  }
)

#' @description Summarize trial data statistics.
#' @details After `$s4_prepare_for_analysis()`, the list also counts, for each
#' arm, the person-trials that stopped at a competing death and at loss of
#' observation. The deaths are `NA` when the design names no `death_var`,
#' because no death is then known. All four counts are `NA` before that step.
#' @param pretty Logical, default FALSE. If TRUE, prints formatted output.
#' @return If `pretty = FALSE`, a list with summary stats. If TRUE, prints
#'   formatted output and invisibly returns the list.
TTEEnrollment$set(
  "public",
  "summary",
  function(pretty = FALSE) {
    design <- self$design
    data <- self$data

    n_rows <- nrow(data)

    person_weeks <- if ("person_weeks" %in% names(data)) {
      sum(data$person_weeks, na.rm = TRUE)
    } else {
      NA_real_
    }

    n_trials <- data.table::uniqueN(data[[design$id_var]])

    n_individuals <- data.table::uniqueN(data[[design$person_id_var]])

    n_events <- if ("event" %in% names(data)) {
      sum(data$event, na.rm = TRUE)
    } else {
      NA_integer_
    }

    size_mb <- as.numeric(utils::object.size(data)) / 1e6

    deaths <- .tte_stops_by_arm(
      data,
      design,
      if (!is.null(design$death_var)) "event_death"
    )
    losses <- .tte_stops_by_arm(data, design, "censor_loss")

    result <- list(
      n_rows = n_rows,
      person_weeks = person_weeks,
      n_trials = n_trials,
      n_individuals = n_individuals,
      n_events = n_events,
      n_competing_deaths_intervention = deaths[["intervention"]],
      n_competing_deaths_comparator = deaths[["comparator"]],
      n_losses_intervention = losses[["intervention"]],
      n_losses_comparator = losses[["comparator"]],
      size_mb = size_mb
    )

    if (pretty) {
      parts <- c(
        paste(format(n_rows, big.mark = ","), "rows")
      )
      if (!is.na(person_weeks)) {
        parts <- c(
          parts,
          paste(format(person_weeks, big.mark = ","), "person-weeks")
        )
      }
      parts <- c(parts, paste(format(n_trials, big.mark = ","), "trials"))
      parts <- c(
        parts,
        paste(format(n_individuals, big.mark = ","), "individuals")
      )
      if (!is.na(n_events)) {
        parts <- c(parts, paste(format(n_events, big.mark = ","), "events"))
      }
      parts <- c(
        parts,
        .tte_stops_by_arm_text(deaths, "competing deaths"),
        .tte_stops_by_arm_text(losses, "losses"),
        paste(round(size_mb, 1), "MB")
      )
      cat(paste(parts, collapse = ", "), "\n")
      return(invisible(result))
    } else {
      return(result)
    }
  }
)

#' Count the rows that one cause stops, in each arm
#'
#' At most one row of a person-trial carries the indicator, so the count is a
#' count of person-trials.
#'
#' @param data The panel.
#' @param design The [TTEDesign].
#' @param indicator Character(1), a 0/1 column, or `NULL`.
#' @return A list of two integers, `intervention` and `comparator`. Both are
#'   `NA` when `indicator` is `NULL` or the panel lacks it.
#' @noRd
.tte_stops_by_arm <- function(data, design, indicator) {
  if (is.null(indicator) || !indicator %in% names(data)) {
    return(list(intervention = NA_integer_, comparator = NA_integer_))
  }
  arm <- data[[design$treatment_var]]
  stopped <- data[[indicator]] %in% 1L
  return(list(
    intervention = sum(stopped & arm %in% TRUE),
    comparator = sum(stopped & arm %in% FALSE)
  ))
}

#' The text of one count per arm, for the printed summary
#'
#' @param counts The list of `.tte_stops_by_arm()`.
#' @param label Character(1), what the counts count.
#' @return A string, or `NULL` when the counts are `NA`.
#' @noRd
.tte_stops_by_arm_text <- function(counts, label) {
  if (is.na(counts$intervention)) {
    return(NULL)
  }
  return(paste0(
    format(counts$intervention, big.mark = ","),
    " + ",
    format(counts$comparator, big.mark = ","),
    " ",
    label,
    " (intervention + comparator)"
  ))
}

#' @description Generate baseline characteristics table.
#'
#' Returns a long-format `data.table` with one row per categorical level
#' plus three rows per continuous variable: mean (SD), median (Q1, Q3) and
#' range (min, max). See `.swereg_table1()` for the layout. The result has
#' S3 class `c("swereg_table1", "data.table", "data.frame")`.
#'
#' A weighted median is the first distinct value at which the cumulative
#' normalised weight reaches 0.5, after the values are sorted. Where that
#' cumulative weight equals 0.5, the median is the mean of that value and
#' the next distinct value. Q1 and Q3 use 0.25 and 0.75. An unweighted
#' panel uses equal weights, which gives `stats::median()` and `type = 2`
#' of `stats::quantile()`. The range reads the rows with a positive
#' weight.
#'
#' @param ipw_col Character or NULL. If specified, the table is
#'   weighted by `ipw_col`.
#' @param arm_labels Optional named character vector
#'   `c(comparator = "...", intervention = "...")` used as column headers in
#'   place of the raw treatment values.
#' @param include_smd Logical, whether to emit an SMD column
#'   (default `TRUE`).
#' @param show_missing One of `"when_present"` (default: emit a Missing
#'   row only for variables with any missingness), `"always"` (emit a
#'   Missing row for every variable, even when zero), or `"none"`
#'   (suppress Missing rows entirely).
#' @return A `data.table` with class `swereg_table1`.
TTEEnrollment$set(
  "public",
  "table1",
  function(
    ipw_col = NULL,
    arm_labels = NULL,
    include_smd = TRUE,
    show_missing = c("when_present", "always", "none")
  ) {
    return(
      .tte_est_table1(self, ipw_col, arm_labels, include_smd, show_missing)
    )
  }
)
