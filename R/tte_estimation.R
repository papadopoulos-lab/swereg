# Estimation for a TTEEnrollment: rates, risk curves, risk differences and Table 1.
#
# Each function here holds the whole body of the public method that carries
# its name, guards included. The method in `R/r6_tteenrollment_estimation.R`
# is a one-call delegate to it.
#
# `.tte_table1_core()` is the computation that `$table1()` and the plan's
# `.s3_enrollment_table1()` share.

#' Events, person-years and rates by treatment group
#'
#' The body of `TTEEnrollment$rates()`.
#'
#' @param self A `TTEEnrollment`.
#' @param weight_col Character(1), the weight column.
#' @return A data.table with one row per treatment group. It carries the
#'   weighted events, person-years and rate, and the unweighted
#'   `events_unweighted` and `py_unweighted` of the same rows.
#' @noRd
.tte_est_rates <- function(self, weight_col) {
  # Local bindings (avoid R CMD check NSE notes)
  event <- person_weeks <- NULL # nolint

  if (self$data_level != "trial") {
    stop(
      "rates() requires trial level data.\n",
      "Current data_level: '",
      self$data_level,
      "'",
      call. = FALSE
    )
  }

  design <- self$design
  data <- self$data

  if (!weight_col %in% names(data)) {
    stop("weight_col '", weight_col, "' not found in data", call. = FALSE)
  }
  if (!"event" %in% names(data)) {
    stop(
      "'event' column not found. Run $s4_prepare_for_analysis() first.",
      call. = FALSE
    )
  }
  if (!"person_weeks" %in% names(data)) {
    stop(
      "'person_weeks' column not found. Enrollment should create this automatically.",
      call. = FALSE
    )
  }

  .tte_check_estimate(self, weight_col)

  # Sequential TTE inflates person-trial counts relative to unique
  # participants (one person contributes to many weekly trials). Surface
  # `n_persons` alongside `n_trials` so readers and downstream tables see
  # both the analytic denominator and the underlying sample size.
  #
  # `events_unweighted` and `py_unweighted` are the plain sums over the same
  # rows.
  result <- data[,
    .(
      n_persons = data.table::uniqueN(get(design$person_id_var)),
      n_trials = data.table::uniqueN(get(design$id_var)),
      events_weighted = sum(event * get(weight_col)),
      py_weighted = sum(person_weeks * get(weight_col)) / 52.25,
      rate_per_100000py = sum(event * get(weight_col)) /
        (sum(person_weeks * get(weight_col)) / 52.25) *
        100000,
      events_unweighted = sum(event),
      py_unweighted = sum(person_weeks) / 52.25
    ),
    by = c(design$treatment_var)
  ]
  data.table::setattr(result, "swereg_type", "rates")
  data.table::setattr(result, "treatment_var", design$treatment_var)
  return(result)
}


#' Weighted discrete-time risk curve from the person-week panel
#'
#' The body of `TTEEnrollment$survival_curve()`.
#'
#' @param self A `TTEEnrollment`.
#' @param weight_col Character(1), the weight column. It may vary over time.
#' @param save_path Character(1) or NULL. A path saves the plot.
#' @param title Character(1) or NULL, the plot title.
#' @param subtitle Character(1) or NULL, the plot subtitle.
#' @param ylim Numeric(2) or NULL, the y-axis zoom.
#' @param arm_labels Named character or NULL, the legend labels.
#' @param scale Character(1). `"survival"` plots 1 minus the risk, and
#'   `"cumulative_failure"` plots the risk.
#' @return A data.table of the curve, invisibly when `save_path` is given.
#' @noRd
.tte_est_survival_curve <- function(
  self,
  weight_col,
  save_path = NULL,
  title = NULL,
  subtitle = NULL,
  ylim = NULL,
  arm_labels = NULL,
  scale = c("survival", "cumulative_failure")
) {
  if (self$data_level != "trial") {
    stop(
      "survival_curve() requires trial level data.\n",
      "Current data_level: '",
      self$data_level,
      "'",
      call. = FALSE
    )
  }
  scale <- match.arg(scale)

  design <- self$design
  data <- self$data

  .tte_survival_check_columns(data, weight_col)
  .tte_check_estimate(self, weight_col)

  tvar <- design$treatment_var
  time_var <- design$tstop_var

  .tte_survival_check_values(data, weight_col)
  .tte_survival_check_arms(data, tvar)
  deaths <- .tte_risk_deaths(data, data[["event"]], design$death_var)

  # Weighted discrete-time hazard per arm and reporting time. The weight is
  # applied to each at-risk row as in $rates().
  #
  # `.tte_span_risk_sets()` owns the two rules: the risk set holds every
  # row that SPANS the time, and the event LANDS at the stop of its own
  # row. The risk set stays a weighted COUNT of the person-trials at risk.
  # It is not a sum of person-time; `$rates()` owns that quantity.
  #
  # `n_persons_at_risk` is a plain head count of distinct people, for the
  # risk table a reader expects under a risk curve. It is deliberately
  # NOT `.N`: the panel is one row per person-trial interval, and a person
  # contributes several sequential trials, so `.N` counts person-trials.
  # It is also not `at_risk`, which is the weighted risk set.
  times <- sort(unique(data[[time_var]]))
  curve <- .tte_span_risk_sets(
    arm = data[[tvar]],
    person = data[[design$person_id_var]],
    weight = data[[weight_col]],
    event = data[["event"]],
    tstart = .tte_interval_start(
      data,
      design$tstart_var,
      time_var,
      times
    ),
    tstop = data[[time_var]],
    times = times
  )
  data.table::setnames(curve, c("arm", "time"), c(tvar, time_var))
  data.table::setkeyv(curve, c(tvar, time_var))
  # An empty risk set is legitimate once an arm runs out of follow-up. A
  # positive head count with no weight behind it is not.
  if (any(curve$at_risk <= 0 & curve$n_persons_at_risk > 0L)) {
    stop(
      "weighted risk set (sum of weights) is <= 0 in an arm-period",
      call. = FALSE
    )
  }
  arms <- unique(curve[[tvar]])
  cell <- (match(data[[tvar]], arms) - 1L) *
    length(times) +
    match(data[[time_var]], times)
  curve <- .tte_risk_add_columns(
    curve,
    .tte_risk_cell_sums(data[[weight_col]] * deaths, cell, nrow(curve)),
    length(arms)
  )

  if (is.null(save_path)) {
    return(curve[])
  }

  curve <- .tte_survival_save_plot(
    curve,
    tvar,
    time_var,
    save_path,
    title,
    subtitle,
    ylim,
    arm_labels,
    scale
  )
  return(invisible(curve[]))
}


#' Refuse a panel without the weight or the event column
#'
#' @param data The person-week panel of a `TTEEnrollment`.
#' @param weight_col Character(1), the weight column.
#' @return `invisible(NULL)`, called for the error.
#' @noRd
.tte_survival_check_columns <- function(data, weight_col) {
  if (!weight_col %in% names(data)) {
    stop("weight_col '", weight_col, "' not found in data", call. = FALSE)
  }
  if (!"event" %in% names(data)) {
    stop(
      "'event' column not found. Run $s4_prepare_for_analysis() first.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}


#' Refuse a bad weight or event of the panel of a risk curve
#'
#' @param data The person-week panel of a `TTEEnrollment`.
#' @param weight_col Character(1), the weight column.
#' @return `invisible(NULL)`, called for the error.
#' @noRd
.tte_survival_check_values <- function(data, weight_col) {
  # Validate analytic inputs loudly: a single NA weight/event otherwise
  # silently poisons every later risk of the curve.
  w <- data[[weight_col]]
  if (!is.numeric(w) || anyNA(w) || any(!is.finite(w)) || any(w < 0)) {
    stop(
      "weight_col '",
      weight_col,
      "' must be numeric, finite, non-missing and non-negative",
      call. = FALSE
    )
  }
  if (anyNA(data$event) || !all(data$event %in% c(0L, 1L))) {
    stop("'event' must be a non-missing 0/1 indicator", call. = FALSE)
  }
  return(invisible(NULL))
}


#' Refuse the panel of a risk curve without two arms
#'
#' @param data The person-week panel of a `TTEEnrollment`.
#' @param tvar Character(1), the treatment column.
#' @return `invisible(NULL)`, called for the error.
#' @noRd
.tte_survival_check_arms <- function(data, tvar) {
  # An NA arm would form a third curve of its own, and one arm gives no
  # contrast to draw.
  tv <- data[[tvar]]
  if (anyNA(tv)) {
    stop("treatment '", tvar, "' must be non-missing", call. = FALSE)
  }
  if (length(unique(tv)) < 2L) {
    stop(
      "treatment '",
      tvar,
      "' must have both arms; the data has only ",
      paste(unique(tv), collapse = ", "),
      call. = FALSE
    )
  }
  return(invisible(NULL))
}


#' Draw a risk curve and save the plot
#'
#' @param curve The curve of `.tte_est_survival_curve()`.
#' @param tvar Character(1), the treatment column.
#' @param time_var Character(1), the time column.
#' @inheritParams .tte_est_survival_curve
#' @return `curve` with the column `group`, the legend label of each arm.
#' @noRd
.tte_survival_save_plot <- function(
  curve,
  tvar,
  time_var,
  save_path,
  title,
  subtitle,
  ylim,
  arm_labels,
  scale
) {
  tv <- curve[[tvar]]
  if (!is.logical(tv) && !all(tv %in% c(0L, 1L))) {
    stop(
      "plotting requires a logical (or 0/1) '",
      tvar,
      "'; got class '",
      class(tv)[1],
      "'",
      call. = FALSE
    )
  }
  # The study's own arm labels when supplied, else generic ones;
  # intervention is red, comparator blue, intervention first.
  labs <- .tte_arm_labels_resolved(arm_labels)
  int_lab <- labs[["intervention"]]
  cmp_lab <- labs[["comparator"]]
  data.table::set(
    curve,
    j = "group",
    value = data.table::fifelse(as.logical(tv), int_lab, cmp_lab)
  )

  q <- .render_survival_curve(
    curve = curve,
    time_var = time_var,
    scale = scale,
    title = title,
    subtitle = subtitle,
    ylim = ylim,
    int_lab = int_lab,
    cmp_lab = cmp_lab
  )

  ggplot2::ggsave(save_path, q, width = 8, height = 6, dpi = 300)
  return(curve)
}


#' Risks, risk difference and risk ratio at each stop time
#'
#' The body of `TTEEnrollment$risk_difference()`.
#'
#' @param self A `TTEEnrollment`.
#' @param weight_col Character(1), the weight column. It may vary over time.
#' @param n_boot Integer(1), the number of bootstrap replicates.
#' @param seed Integer(1) or NULL. A seed makes the draw reproducible.
#' @param conf_level Numeric(1) in (0, 1), the percentile interval level.
#' @return A data.table with one row per follow-up interval.
#' @noRd
.tte_est_risk_difference <- function(
  self,
  weight_col,
  n_boot = 500L,
  seed = NULL,
  conf_level = 0.95
) {
  if (self$data_level != "trial") {
    stop(
      "risk_difference() requires trial level data.\n",
      "Current data_level: '",
      self$data_level,
      "'",
      call. = FALSE
    )
  }
  design <- self$design
  .tte_check_estimate(self, weight_col)

  if (!is.null(seed)) {
    has_old <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
    old_seed <- if (has_old) {
      get(".Random.seed", envir = globalenv(), inherits = FALSE)
    } else {
      NULL
    }
    on.exit(
      {
        if (is.null(old_seed)) {
          if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
            rm(".Random.seed", envir = globalenv())
          }
        } else {
          assign(".Random.seed", old_seed, envir = globalenv())
        }
      },
      add = TRUE
    )
    set.seed(seed)
  }

  return(.tte_rd_curve(
    data = self$data,
    person_id_var = design$person_id_var,
    id_var = design$id_var,
    treatment_var = design$treatment_var,
    time_var = design$tstop_var,
    weight_col = weight_col,
    n_boot = n_boot,
    conf_level = conf_level,
    tstart_var = design$tstart_var,
    death_var = design$death_var
  ))
}


#' Baseline characteristics for one enrollment
#'
#' The body of `TTEEnrollment$table1()`. It owns every check the method makes,
#' then calls the shared computation.
#'
#' @param self A `TTEEnrollment`.
#' @param ipw_col Character(1) or NULL, the weight column.
#' @param arm_labels Named character or NULL, the column headers.
#' @param include_smd Logical(1), whether to emit an SMD column.
#' @param show_missing One of `"when_present"`, `"always"` or `"none"`.
#' @return A data.table with class `swereg_table1`.
#' @noRd
.tte_est_table1 <- function(
  self,
  ipw_col = NULL,
  arm_labels = NULL,
  include_smd = TRUE,
  show_missing = c("when_present", "always", "none")
) {
  show_missing <- match.arg(show_missing)
  if (self$data_level != "trial") {
    stop(
      "table1() requires trial level data.\n",
      "Current data_level: '",
      self$data_level,
      "'\n",
      "Hint: Pass ratio to TTEEnrollment$new() to convert person_week data to trial level.",
      call. = FALSE
    )
  }

  design <- self$design

  if (!is.null(ipw_col) && !ipw_col %in% names(self$data)) {
    stop("ipw_col '", ipw_col, "' not found in data", call. = FALSE)
  }

  return(.tte_table1_core(
    data = self$data,
    design = design,
    ipw_col = ipw_col,
    arm_labels = arm_labels,
    include_smd = include_smd,
    show_missing = show_missing
  ))
}


#' The Table 1 computation both routes share
#'
#' `.tte_est_table1()` reaches it from the method, and
#' `.s3_enrollment_table1()` reaches it from the plan's worker. The two routes
#' validate differently and MUST compute identically, which is what this
#' function guarantees.
#'
#' @param data A data.table, the whole person-trial panel.
#' @param design A `TTEDesign`, or a plain list carrying the same fields.
#' @param ipw_col Character(1) or NULL, the weight column.
#' @param arm_labels Named character or NULL, the column headers.
#' @param include_smd Logical(1), whether to emit an SMD column.
#' @param show_missing One of `"when_present"`, `"always"` or `"none"`.
#' @return A data.table with class `swereg_table1`.
#' @noRd
.tte_table1_core <- function(
  data,
  design,
  ipw_col = NULL,
  arm_labels = NULL,
  include_smd = TRUE,
  show_missing = "when_present"
) {
  baseline <- data[get(design$tstart_var) == 0]
  # Table 1 describes the cohort at time zero, so it reads the same
  # entry-window snapshot that `$s2_ipw()` fits on.
  return(.swereg_table1(
    data = .tte_entry_view(
      baseline,
      design$confounder_vars,
      keep_cols = c(design$treatment_var, ipw_col)
    ),
    vars = design$confounder_vars,
    strata = design$treatment_var,
    weights = ipw_col,
    include_smd = include_smd,
    show_missing = show_missing,
    arm_labels = arm_labels
  ))
}
