# Helpers the weight models use: the missing-confounder guard, the one-level
# confounder guard, the time-term helper that every model shares, the two
# baseline models and their period term, the balance of the period, and the
# entry-window slice.

#' Stop when a time-updated confounder is missing on the IPCW fitting rows.
#'
#' `$s6_ipcw_pp()` fits censoring on the follow-up rows, so it reads the
#' time-updated confounder. An `NA` there makes `stats::predict()` return `NA`,
#' and `cumprod()` carries that `NA` through the rest of the person-trial. The
#' weight then reaches the estimator as `NA`, far from the cause.
#'
#' swereg MUST NOT overwrite an observed follow-up value with the
#' `.tte_entry__` value. That value describes the recruiting week, and reading
#' it during follow-up is the confounding that a time-zero design removes.
#'
#' `$s1b_fill_followup_confounders()` supplies a missing follow-up value from
#' the last observed value of the same person-trial. s1e runs it before this
#' step.
#'
#' @param data The rows the censoring model fits.
#' @param confounder_vars Character vector of confounder names.
#' @param id_var Character, the person-trial identifier column.
#' @return `invisible(NULL)`, or an error.
#' @noRd
.tte_stop_on_missing_ipcw_confounders <- function(
  data,
  confounder_vars,
  id_var
) {
  cols <- intersect(confounder_vars, names(data))
  if (length(cols) == 0L || nrow(data) == 0L) {
    return(invisible(NULL))
  }
  n_missing <- vapply(cols, function(v) sum(is.na(data[[v]])), integer(1))
  if (all(n_missing == 0L)) {
    return(invisible(NULL))
  }

  ids <- data[[id_var]]
  n_trials <- data.table::uniqueN(ids)
  detail <- vapply(
    cols[n_missing > 0L],
    function(v) {
      na_rows <- is.na(data[[v]])
      return(sprintf(
        "  %s: %d of %d rows, %d of %d person-trials",
        v,
        sum(na_rows),
        nrow(data),
        data.table::uniqueN(ids[na_rows]),
        n_trials
      ))
    },
    character(1)
  )
  stop(
    "s6_ipcw_pp() cannot fit the censoring model.\n",
    "A time-updated confounder is missing on the rows it fits:\n",
    paste(detail, collapse = "\n"),
    "\nAn NA there gives an NA weight, and cumprod() carries it through the ",
    "rest of the person-trial.\n",
    "Fill those follow-up values before this step, or drop the affected ",
    "person-trials.\n",
    "$s1b_fill_followup_confounders() supplies a missing follow-up value from ",
    "the last observed value of the same person-trial. s1e runs it before ",
    "this step.\n",
    "swereg MUST NOT overwrite an observed follow-up value with the ",
    "entry-window value. That value describes the recruiting week.",
    call. = FALSE
  )
}

#' Stop when a character or factor confounder has fewer than 2 levels.
#'
#' `stats::glm()` and `mgcv::bam()` build contrasts for such a confounder, and
#' contrasts need 2 levels. Their error does not name the confounder. A
#' constant logical or numeric confounder does not stop here, because both
#' functions fit it. The function drops no confounder.
#'
#' Both functions fit the rows that hold no `NA` in any variable of the
#' formula, so the function counts the levels on those rows only. A level that
#' a factor declares and no such row holds does not count.
#'
#' @param data The data that the fit receives.
#' @param model_formula The formula of the fit.
#' @param confounder_vars Character vector of confounder names. The function
#'   skips a name that `data` lacks, and the fit stops with its own error.
#' @param id_var Character, the person-trial identifier column.
#' @param step The step that fits the model, such as `"s2_ipw()"`.
#' @param what The model, such as `"the propensity model"`.
#' @return `invisible(NULL)`, or an error.
#' @noRd
.tte_stop_on_single_level_confounders <- function(
  data,
  model_formula,
  confounder_vars,
  id_var,
  step,
  what
) {
  cols <- intersect(confounder_vars, names(data))
  cols <- cols[vapply(
    cols,
    function(v) is.character(data[[v]]) || is.factor(data[[v]]),
    logical(1)
  )]
  if (length(cols) == 0L) {
    return(invisible(NULL))
  }
  used <- rep(TRUE, nrow(data))
  for (v in intersect(all.vars(model_formula), names(data))) {
    used <- used & !is.na(data[[v]])
  }
  levels_used <- lapply(cols, function(v) {
    return(as.character(unique(data[[v]][used])))
  })
  single <- lengths(levels_used) < 2L
  if (!any(single)) {
    return(invisible(NULL))
  }
  detail <- vapply(
    which(single),
    function(i) {
      found <- if (length(levels_used[[i]]) == 0L) {
        "no level"
      } else {
        paste0("only the level \"", levels_used[[i]], "\"")
      }
      return(paste0("  ", cols[i], ": ", found))
    },
    character(1)
  )
  stop(
    step,
    " cannot fit ",
    what,
    ".\n",
    "  enrollment: ",
    .tte_enrollment_label(data[[id_var]]),
    "\n",
    "A character or factor confounder needs 2 or more levels on the rows ",
    "that the model uses. These have fewer:\n",
    paste(detail, collapse = "\n"),
    "\n  rows used: ",
    sum(used),
    " of ",
    nrow(data),
    "\n",
    "swereg drops no confounder. Remove it from the confounders of this ",
    "enrollment, or change its categories.",
    call. = FALSE
  )
}

#' Name the enrollment that a set of person-trials belongs to.
#'
#' A [TTEEnrollment] holds no enrollment id. The s1 worker writes the id into
#' each person-trial identifier, as
#' `<enrollment_id>.<person>.<enrollment_period_id>`, so the function reads it
#' there. This also works for an enrollment that an earlier swereg saved.
#'
#' @param ids The person-trial identifiers, or `NULL`.
#' @return The quoted enrollment id. An enrollment built outside a plan can
#'   lack one id that all identifiers share. The return value is then a text
#'   that says so and gives the first identifier.
#' @noRd
.tte_enrollment_label <- function(ids) {
  ids <- unique(as.character(ids))
  pattern <- "^(.+)\\.[^.]+\\.[^.]+$"
  found <- unique(sub(pattern, "\\1", ids))
  if (length(found) == 1L && all(grepl(pattern, ids))) {
    return(paste0("'", found, "'"))
  }
  return(paste0(
    "no single enrollment id in the person-trial identifiers",
    if (length(ids) > 0L) paste0(", the first is '", ids[1L], "'")
  ))
}

#' Name the time term of one model.
#'
#' The weight models share this choice of time term. The function uses fewer
#' degrees of freedom for fewer distinct values.
#' `mgcv::s()` asks for 10 basis functions by default, and it
#' stops when the covariate holds fewer than 10 distinct values. A natural
#' cubic spline of 3 degrees of freedom needs 4. A factor needs 2.
#'
#' `s()` fits only inside `mgcv::bam()`, so `stats::glm()` fits pass `gam = FALSE`.
#'
#' @param var Character, the column the term reads.
#' @param n Integer, the number of distinct values of `var` in the rows that
#'   the model is fitted to.
#' @param gam Logical. `TRUE` asks for a penalised spline.
#' @return A character scalar. It is `""` when fewer than 2 distinct values
#'   leave nothing to fit.
#' @noRd
.tte_time_term <- function(var, n, gam) {
  if (gam && n >= 10L) {
    return(paste0("s(", var, ")"))
  }
  if (n >= 4L) {
    return(paste0("splines::ns(", var, ", df = 3)"))
  }
  if (n >= 2L) {
    return(paste0("factor(", var, ")"))
  }
  return("")
}

#' Which rows hold a value in every named column and in the period.
#'
#' @param data A data.table, one row per person-trial.
#' @param vars Character vector of column names. The function adds
#'   `enrollment_period_id`, unless every value of it is missing. It skips a
#'   name `data` lacks.
#' @return A logical vector, one value per row of `data`.
#' @noRd
.tte_baseline_complete <- function(data, vars) {
  used <- rep(TRUE, nrow(data))
  if (!all(is.na(data[["enrollment_period_id"]]))) {
    vars <- c(vars, "enrollment_period_id")
  }
  for (v in intersect(vars, names(data))) {
    used <- used & !is.na(data[[v]])
  }
  return(used)
}

#' The rows that a baseline weight model fits.
#'
#' `stats::glm()` evaluates `splines::ns()` on every row it receives, and drops
#' a row with a missing value after that. A dropped row would then move the
#' knots of the spline, or stop the fit. So the period term, the check of its
#' knots and the fit all read the table that this function returns.
#'
#' A confounder can have any name, and `data.table` reads a name inside `[` as a
#' column first. A row index that is one symbol is the exception: `data.table`
#' reads it from the calling scope, also when a column has that name.
#'
#' @param data A data.table, one row per person-trial.
#' @param response Character, the column on the left of the formula.
#' @param confounder_vars Character vector of confounder names.
#' @return The rows of `data` with a value in the response, in each confounder
#'   and in the period.
#' @noRd
.tte_baseline_fit_rows <- function(data, response, confounder_vars) {
  .tte_rows <- which(.tte_baseline_complete(data, c(response, confounder_vars)))
  return(data[.tte_rows])
}

#' Name the period term of a baseline weight model.
#'
#' The treatment model of `$s2_ipw()` and the time-zero deviation model of
#' `s6_ipcw_pp()` both take their period term from this function.
#'
#' `splines::ns(df = 3)` puts its interior knots at the tertiles of the fitted
#' rows, and it stops when both are at the same boundary knot. This happens
#' when about two thirds of the rows or more are in the first period, or in the
#' last. The function finds that case before the fit. It then gives a factor
#' for 4 to 9 distinct periods, and a linear term for 10 or more.
#'
#' With one interior knot at a boundary, `ns()` moves the knot and warns. The
#' term stays a spline there, and `.tte_baseline_glm()` removes the warning.
#'
#' `enroll()` writes the period as an integer. A panel from elsewhere can hold a
#' factor or a character period, which has no spline and no linear term. The
#' function gives a factor there for 2 or more distinct periods.
#'
#' @param fit_rows The table from `.tte_baseline_fit_rows()`.
#' @return The term `.tte_time_term(gam = FALSE)` gives for the distinct
#'   periods of `fit_rows`, or its replacement
#'   `"factor(enrollment_period_id)"` or `"enrollment_period_id"`. It is `""`
#'   for one period, and for a table without `enrollment_period_id`.
#' @noRd
.tte_baseline_period_term <- function(fit_rows) {
  if (!"enrollment_period_id" %in% names(fit_rows)) {
    return("")
  }
  period <- fit_rows[["enrollment_period_id"]]
  if (data.table::uniqueN(period) >= 2L && !is.numeric(period)) {
    return("factor(enrollment_period_id)")
  }
  return(.tte_fitted_time_term("enrollment_period_id", period, gam = FALSE))
}

#' Name a time term that the fit can use.
#'
#' The term is that of `.tte_time_term()`. Where that is a natural spline whose
#' interior knots collapse, it is a factor for 4 to 9 distinct values, and a
#' linear term for 10 or more.
#'
#' @param var,gam As for `.tte_time_term()`.
#' @param x The values of `var` in the rows that the model is fitted to.
#' @return A character scalar.
#' @noRd
.tte_fitted_time_term <- function(var, x, gam) {
  n <- data.table::uniqueN(x)
  term <- .tte_time_term(var, n, gam)
  if (!startsWith(term, "splines::ns(") || !.tte_ns_knots_collapse(x)) {
    return(term)
  }
  return(if (n <= 9L) paste0("factor(", var, ")") else var)
}

#' Do both interior knots of `splines::ns(x, df = 3)` equal one boundary knot?
#'
#' The function computes the knots as `splines::ns()` does.
#'
#' @param x A numeric vector without missing values.
#' @return `TRUE` when `splines::ns(x, df = 3)` stops for its knots.
#' @noRd
.tte_ns_knots_collapse <- function(x) {
  probs <- seq.int(from = 0, to = 1, length.out = 4L)[2:3]
  knots <- stats::quantile(x, probs, names = FALSE)
  return(all(knots == min(x)) || all(knots == max(x)))
}

#' The formula of a baseline weight model.
#'
#' @param response Character, the column on the left.
#' @param confounder_vars Character vector of confounder names.
#' @param period_term The term from `.tte_baseline_period_term()`.
#' @return A formula. Its environment is the package namespace, so a stored
#'   formula holds no reference to the panel.
#' @noRd
.tte_baseline_formula <- function(response, confounder_vars, period_term) {
  terms <- c(confounder_vars, period_term[nzchar(period_term)])
  rhs <- if (length(terms) == 0L) "1" else paste(terms, collapse = " + ")
  return(stats::as.formula(paste(response, "~", rhs), env = topenv()))
}

#' Fit a baseline weight model.
#'
#' @param model_formula The formula from `.tte_baseline_formula()`.
#' @param fit_rows The table from `.tte_baseline_fit_rows()`.
#' @return The `stats::glm()` fit. The function removes the knot warning of
#'   `splines::ns()`, which marks no fit problem (`.tte_is_ns_knot_shove()`).
#'   It stops when `fit_rows` is empty, and when the fit did not converge.
#' @noRd
.tte_baseline_glm <- function(model_formula, fit_rows) {
  if (nrow(fit_rows) == 0L) {
    stop(
      "no person-trial has a value in every variable of the model ",
      deparse1(model_formula),
      call. = FALSE
    )
  }
  return(withCallingHandlers(
    .tte_stop_without_convergence(
      stats::glm(
        model_formula,
        data = fit_rows,
        family = stats::binomial(),
        control = .TTE_GLM_CONTROL
      )
    ),
    warning = function(w) {
      if (.tte_is_ns_knot_shove(w)) {
        invokeRestart("muffleWarning")
      }
    }
  ))
}

#' Predict the probability of a baseline weight model.
#'
#' `stats::predict()` stops on a factor level that the fit did not see. All
#' rows of a period can lack a confounder, and the fit then sees no row of that
#' period. The function therefore predicts only where the confounders are
#' present and the fit saw the period.
#'
#' @param fit The fit from `.tte_baseline_glm()`.
#' @param data A data.table, one row per person-trial.
#' @param fit_rows The rows of `data` that the fit used.
#' @param confounder_vars Character vector of confounder names.
#' @return A numeric vector, one value per row of `data`. It is `NA` on a row
#'   without a prediction.
#' @noRd
.tte_baseline_predict <- function(fit, data, fit_rows, confounder_vars) {
  rows <- .tte_baseline_complete(data, confounder_vars)
  if ("enrollment_period_id" %in% names(data)) {
    rows <- rows &
      data[["enrollment_period_id"]] %in% fit_rows[["enrollment_period_id"]]
  }
  p <- rep(NA_real_, nrow(data))
  .tte_rows <- which(rows)
  p[.tte_rows] <- as.numeric(
    stats::predict(fit, newdata = data[.tte_rows], type = "response")
  )
  return(p)
}

#' The balance of the enrollment period between the arms.
#'
#' Each value is the larger of two absolute standardised mean differences: that
#' of `enrollment_period_id` and that of its centred square. The centre is the
#' unweighted mean period of the person-trials that the function reads, and it
#' is the same for the three values. The square without a centre is almost
#' collinear with the period, so it cannot show a difference in spread. The
#' difference is the one Table 1 reports for a continuous variable.
#'
#' The function reads the row at time zero of each person-trial. It leaves out
#' a person-trial without a treatment weight, so the three values describe the
#' same person-trials. A weight of 0, or one that is not finite, leaves its
#' person-trial out of the value of that weight.
#'
#' `ipw_trunc` MUST be final when a caller runs this function. With a
#' feasibility horizon, `.s1e_truncate_on_reported_rows()` writes it last.
#'
#' @param trial A trial-level [TTEEnrollment] with `ipw` and `ipw_trunc`.
#' @return A data.table with one row and the columns `unweighted`, `ipw` and
#'   `ipw_trunc`. A panel with one period gives 0. A value is `NA` when each
#'   arm holds one period and the two periods differ, or when an arm has fewer
#'   than 2 person-trials. The result is `NULL` for a panel without a
#'   numeric `enrollment_period_id`.
#' @noRd
.tte_period_balance <- function(trial) {
  design <- trial$design
  if (!is.numeric(trial$data[["enrollment_period_id"]])) {
    return(NULL)
  }
  cols <- c(design$treatment_var, "enrollment_period_id", "ipw", "ipw_trunc")
  .tte_rows <- which(trial$data[[design$tstart_var]] == 0)
  base <- stats::na.omit(trial$data[.tte_rows, cols, with = FALSE])
  arm <- base[[design$treatment_var]] == TRUE
  period <- as.numeric(base[["enrollment_period_id"]])
  centred_square <- (period - mean(period))^2
  smd <- function(x, w) {
    # A constant has no difference. Two periods of equal size give a constant
    # centred square, and rounding alone would give its standardised difference.
    on <- w > 0
    n_in <- data.table::uniqueN(x[on & arm])
    n_out <- data.table::uniqueN(x[on & !arm])
    if (min(n_in, n_out) > 0L && data.table::uniqueN(x[on]) == 1L) {
      return(0)
    }
    if (max(n_in, n_out) <= 1L) {
      return(NA_real_)
    }
    return(.t1_smd_continuous(
      .t1_wtd_mean_sd(x[!arm], w[!arm]),
      .t1_wtd_mean_sd(x[arm], w[arm])
    ))
  }
  largest <- function(w) {
    w[!is.finite(w)] <- 0
    return(max(smd(period, w), smd(centred_square, w)))
  }
  return(data.table::data.table(
    unweighted = largest(rep(1, nrow(base))),
    ipw = largest(base[["ipw"]]),
    ipw_trunc = largest(base[["ipw_trunc"]])
  ))
}

#' Read the confounders of a baseline slice at the entry window.
#'
#' The returned table names each confounder exactly as the design does, and
#' holds its entry-window value under that name. Every step that fits or
#' tabulates baseline confounders MUST read the panel through this function.
#'
#' The rename is local to the returned table. The panel keeps the follow-up
#' value under the confounder name, and the entry-window value under the
#' `.tte_entry__` name.
#'
#' @param data A data.table, one row per person-trial.
#' @param confounder_vars Character vector of confounder names.
#' @param keep_cols Character vector of other columns to carry, such as the
#'   identifier, the treatment column and a weight column.
#' @return A new data.table. It shares no column with `data`.
#' @noRd
.tte_entry_view <- function(data, confounder_vars, keep_cols = character(0)) {
  use_entry <- .tte_has_entry_snapshot(data, confounder_vars)
  conf <- intersect(confounder_vars, names(data))
  entry <- .tte_entry_col(conf)
  cols <- unique(c(keep_cols, conf, if (use_entry) entry))
  out <- data.table::copy(data[, intersect(cols, names(data)), with = FALSE])
  if (use_entry) {
    for (i in seq_along(conf)) {
      data.table::set(out, j = conf[i], value = out[[entry[i]]])
    }
  }
  return(out)
}

#' Record whether per-protocol follow-up stops at time zero.
#'
#' Under the left-edge rule, a person-trial that is discordant in its first
#' follow-up week stops at time zero. It keeps no row, so the row-level
#' censoring models cannot see it. This record keeps it for the time-zero model
#' of `s6_ipcw_pp()`.
#'
#' The record holds one row for each person-trial with a known arm that is
#' under follow-up at time zero apart from the deviation. Its outcome, its
#' death, its record end and its planned end all fall after time zero. A person-trial
#' whose follow-up is empty for one of those reasons cannot be seen to deviate,
#' so the record leaves it out.
#'
#' @param data The panel inside `s5_prepare_outcome()`. The tie rule has set
#'   `.deviation_clip`, and the rows after the stop are still present.
#' @param design The [TTEDesign].
#' @param estimand `"pp"` or `"itt"`.
#' @param before_zero The confounders of each person-trial in the last week
#'   before time zero, from `.tte_before_time_zero()`. `NULL` for a panel that
#'   `enroll()` did not build. The record then holds the values of the
#'   recruiting week, or without a snapshot those of the first row of the panel.
#'   With the table, a value that is missing there takes the value of the
#'   recruiting week when the panel has the snapshot. It stays missing without
#'   the snapshot. It never comes from a follow-up row. The model leaves out a person-trial
#'   with a missing confounder, and s4 stops because it cannot predict for it.
#' @return `NULL` for `"itt"`. Otherwise a data.table with the identifier, the
#'   arm, `enrollment_period_id` when the panel has it, each confounder in the
#'   last week before time zero under its design name, and
#'   `deviation_time_zero`. That
#'   column is 1 when the deviation stops follow-up
#'   at time zero, and 0 otherwise.
#' @noRd
.tte_time_zero_record <- function(
  data,
  design,
  estimand,
  before_zero = NULL
) {
  if (!identical(estimand, "pp")) {
    return(NULL)
  }
  id_var <- design$id_var
  tstart_var <- design$tstart_var
  treatment_var <- design$treatment_var
  # A grouped lookup. Base `order()` on a character identifier does not use
  # the radix sort, and it took 69 s against 5.9 s for 20 million rows.
  .tte_rows <- data[,
    .I[which.min(.SD[[1L]])],
    by = c(id_var),
    .SDcols = tstart_var
  ][["V1"]]
  base <- data[.tte_rows]
  start <- base[[tstart_var]]
  other_stop <- pmin(
    base[["weeks_to_event"]],
    base[["weeks_to_death"]],
    base[[".planned_end"]],
    base[[".record_end"]],
    na.rm = TRUE
  )
  at_risk <- !is.na(base[[treatment_var]]) &
    (is.na(other_stop) | other_stop > start)
  clip <- base[[".deviation_clip"]][at_risk]
  .tte_rows <- which(at_risk)
  tz <- .tte_entry_view(
    base[.tte_rows],
    design$confounder_vars,
    keep_cols = c(id_var, treatment_var, "enrollment_period_id")
  )
  for (v in intersect(design$confounder_vars, names(tz))) {
    entry <- tz[[v]]
    # Without the snapshot, `.tte_entry_view()` gives the value of the first
    # follow-up row. The decision at time zero comes before it.
    if (!is.null(before_zero) && !.tte_entry_col(v) %in% names(base)) {
      entry <- entry[rep(NA_integer_, length(entry))]
    }
    data.table::set(
      tz,
      j = v,
      value = .tte_prefer_before_zero(
        entry,
        tz[[id_var]],
        before_zero,
        id_var,
        v
      )
    )
  }
  data.table::set(
    tz,
    j = "deviation_time_zero",
    value = as.integer(!is.na(clip) & clip <= start[at_risk])
  )
  keep <- unique(c(
    id_var,
    treatment_var,
    intersect(c("enrollment_period_id", design$confounder_vars), names(tz)),
    "deviation_time_zero"
  ))
  return(tz[, keep, with = FALSE])
}

#' Fit one row-level censoring model and predict its uncensoring probability.
#'
#' The model is complementary log-log with a person-time offset. It predicts on
#' the rows it was fitted to.
#'
#' The fit reads every character column of the formula as a `factor()` with
#' default levels, on a copy of `fit_data`. A character column that lacks a
#' level in one row chunk of `mgcv::bam(discrete = FALSE)` gives that chunk
#' fewer model columns, and the fit stops.
#'
#' @param fit_data The rows of the risk set.
#' @param cause_col The censoring indicator of the cause.
#' @param terms Character vector of right-hand-side terms. Empty strings are
#'   dropped.
#' @param role `"denominator"` or `"numerator"`.
#' @param cause `"loss"` or `"deviation"`.
#' @param label The stratum label.
#' @param use_gam Logical. `TRUE` fits with `mgcv::bam()`.
#' @param id_var The person-trial identifier.
#' @return `list(q = , formula = , fit = )`. `fit` names the fit that made
#'   `q`: `"glm"`, `"bam, discrete = TRUE"`, or
#'   `"bam, discrete = FALSE, after the discrete prediction failed with an
#'   object-not-found error"`.
#' @noRd
.tte_ipcw_fit_one <- function(
  fit_data,
  cause_col,
  terms,
  role,
  cause,
  label,
  use_gam,
  id_var = "enrollment_person_trial_id"
) {
  terms <- terms[nzchar(terms)]
  rhs <- if (length(terms) == 0L) "1" else paste(terms, collapse = " + ")
  # The namespace is the environment, so the stored formula holds no
  # reference to the panel.
  model_formula <- stats::as.formula(
    paste0(cause_col, " ~ ", rhs, " + offset(log(person_weeks))"),
    env = topenv()
  )
  what <- paste0("the ", cause, " ", role, " model for ", label)
  # A term that is a text column is a confounder. A time term is a call, or a
  # column of numbers.
  .tte_stop_on_single_level_confounders(
    fit_data,
    model_formula,
    terms,
    id_var,
    "s6_ipcw_pp()",
    what
  )
  fit_data <- .tte_ipcw_factor_char_cols(fit_data, model_formula)
  counts <- paste0(
    "  enrollment: ",
    .tte_enrollment_label(fit_data[[id_var]]),
    "\n  rows: ",
    nrow(fit_data),
    ", censored by ",
    cause,
    ": ",
    sum(fit_data[[cause_col]]),
    "\n"
  )
  fit_with <- function(discrete) {
    return(.tte_ipcw_fit_model(
      model_formula,
      fit_data,
      use_gam,
      discrete,
      what,
      counts
    ))
  }
  predict_q <- function(fit) {
    return(
      1 - as.numeric(stats::predict(fit, newdata = fit_data, type = "response"))
    )
  }
  fit_used <- if (use_gam) "bam, discrete = TRUE" else "glm"
  fit <- fit_with(discrete = TRUE)
  # mgcv 1.9.4 `predict.bam()` on a `discrete = TRUE` fit stops with
  # "object '<var>' not found" when `s()` sits beside a parametric term that
  # transforms a variable, such as `factor(g)` or `splines::ns(tt, df = 3)`.
  # The same formula fitted with `discrete = FALSE` predicts. So swereg fits
  # it again that way, and records which fit ran.
  q <- tryCatch(predict_q(fit), error = function(e) {
    if (!use_gam || !grepl("^object '.+' not found$", conditionMessage(e))) {
      stop(e)
    }
    return(NULL)
  })
  if (is.null(q)) {
    fit_used <- paste0(
      "bam, discrete = FALSE, after the discrete prediction failed ",
      "with an object-not-found error"
    )
    fit <- fit_with(discrete = FALSE)
    q <- predict_q(fit)
  }
  .tte_ipcw_check_q(q, what, model_formula, counts)
  return(list(q = q, formula = model_formula, fit = fit_used))
}

# `fit_data` with every character column that `model_formula` reads turned
# into a `factor()` with default levels. The function changes a copy, and
# returns `fit_data` itself when no such column exists. Every variable the
# formula reads counts, inside a transformed term too. Logical, integer and
# factor columns stay as they are.
.tte_ipcw_factor_char_cols <- function(fit_data, model_formula) {
  char_cols <- intersect(all.vars(model_formula), names(fit_data))
  char_cols <- char_cols[vapply(
    char_cols,
    function(v) is.character(fit_data[[v]]),
    logical(1)
  )]
  if (length(char_cols) > 0L) {
    fit_data <- data.table::copy(fit_data)
    for (v in char_cols) {
      data.table::set(fit_data, j = v, value = factor(fit_data[[v]]))
    }
  }
  return(fit_data)
}

# The default of 25 iterations is too few when an interval or a period has no
# event: the coefficient goes to infinity, and the probabilities are right before
# the deviance settles.
.TTE_GLM_CONTROL <- stats::glm.control(maxit = 100L)

# The model that `fit` gives, or an error when the fit did not converge.
# `mgcv::bam()` says so in a warning only, and its `converged` is always TRUE.
.tte_stop_without_convergence <- function(fit) {
  messages <- c(
    gettext("algorithm did not converge", domain = "R-mgcv"),
    gettext("glm.fit: algorithm did not converge", domain = "R-stats")
  )
  return(withCallingHandlers(fit, warning = function(w) {
    if (conditionMessage(w) %in% messages) {
      stop("algorithm did not converge", call. = FALSE)
    }
  }))
}

# One fit of a censoring model: `mgcv::bam()` when `use_gam` is TRUE, else
# `stats::glm()`. A fit that stops or does not converge gives an error that names
# `what`, the formula and `counts`.
.tte_ipcw_fit_model <- function(
  model_formula,
  fit_data,
  use_gam,
  discrete,
  what,
  counts
) {
  return(tryCatch(
    .tte_stop_without_convergence(
      if (use_gam) {
        mgcv::bam(
          model_formula,
          data = fit_data,
          family = stats::binomial(link = "cloglog"),
          discrete = discrete
        )
      } else {
        stats::glm(
          model_formula,
          data = fit_data,
          family = stats::binomial(link = "cloglog"),
          control = .TTE_GLM_CONTROL
        )
      }
    ),
    error = function(e) {
      stop(
        "s6_ipcw_pp() cannot fit ",
        what,
        ".\n",
        "  formula: ",
        deparse1(model_formula),
        "\n",
        counts,
        "  the model reported: ",
        conditionMessage(e),
        "\n",
        "swereg substitutes no marginal censoring rate here.",
        call. = FALSE
      )
    }
  ))
}

# Stops when an uncensoring probability in `q` is missing, not finite or not
# positive. Returns NULL invisibly otherwise.
.tte_ipcw_check_q <- function(q, what, model_formula, counts) {
  if (anyNA(q) || any(!is.finite(q)) || any(q <= 0)) {
    stop(
      "s6_ipcw_pp() fitted ",
      what,
      ", and it predicts an uncensoring probability that is not usable.\n",
      "  formula: ",
      deparse1(model_formula),
      "\n",
      counts,
      "  not finite: ",
      sum(is.na(q) | !is.finite(q)),
      ", not positive: ",
      sum(!is.na(q) & is.finite(q) & q <= 0),
      "\n",
      "A weight divides by this probability, so swereg stops rather than ",
      "carry an infinite or missing weight into the analysis.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

#' Name the columns that one censoring fit receives.
#'
#' The fit reads the cause column, `person_weeks` for the offset, the time
#' column and every confounder. It reads `period_id` only when the panel has
#' it, because `.tte_ipcw_fit_cause()` adds the period term only then. The
#' prediction reads the same columns. The fit data also carries the
#' identifier, the treatment, `event`, `event_death` and `censor_loss`. With
#' them, the data
#' of each fit names its arm and shows its risk set.
#'
#' The result holds only the names that are in `panel_cols`. A confounder
#' that the panel lacks therefore reaches the formula and not the subset, and
#' the fit stops with its own error.
#'
#' @param cause_col The censoring indicator of the cause.
#' @param tstart_var The column of the interval start.
#' @param confounder_vars Character vector of confounder names.
#' @param treatment_var The treatment column.
#' @param id_var The person-trial identifier.
#' @param panel_cols The column names of the panel.
#' @return A character vector of column names.
#' @noRd
.tte_ipcw_model_cols <- function(
  cause_col,
  tstart_var,
  confounder_vars,
  treatment_var,
  id_var,
  panel_cols
) {
  cols <- unique(c(
    cause_col,
    "person_weeks",
    tstart_var,
    "period_id",
    confounder_vars,
    treatment_var,
    "event",
    "event_death",
    "censor_loss",
    id_var
  ))
  return(intersect(cols, panel_cols))
}

#' Fit the censoring model of one cause in one stratum.
#'
#' The caller passes the risk set of the cause. A risk set with no censoring by
#' the cause fits no model, and every row stays uncensored by it with
#' probability 1. A risk set in which every row is censored stops.
#'
#' Each time term reads the risk set, by `.tte_fitted_time_term()`. A panel
#' without `period_id` takes no calendar term.
#'
#' @param fit_data The rows of the risk set.
#' @param cause_col The censoring indicator of the cause.
#' @param cause `"loss"` or `"deviation"`.
#' @param label The stratum label.
#' @param confounder_vars Character vector of confounder names.
#' @param tstart_var The column of the interval start.
#' @param use_gam Logical. `TRUE` fits with `mgcv::bam()`.
#' @param id_var The person-trial identifier. The default serves an
#'   enrollment that an earlier swereg saved. It carries the method body of
#'   that swereg, which passes no `id_var`.
#' @return `list(q_denominator = , q_numerator = , record = )`. `record` is
#'   `list(fitted = TRUE, denominator = , numerator = )` for a fitted cause,
#'   and `list(fitted = FALSE, reason = )` otherwise.
#' @noRd
.tte_ipcw_fit_cause <- function(
  fit_data,
  cause_col,
  cause,
  label,
  confounder_vars,
  tstart_var,
  use_gam,
  id_var = "enrollment_person_trial_id"
) {
  n_rows <- nrow(fit_data)
  n_censor <- sum(fit_data[[cause_col]])
  if (n_censor == 0L) {
    reason <- if (n_rows == 0L) {
      paste0(label, " has no follow-up row at risk of ", cause, ".")
    } else {
      paste0(
        "No row of ",
        label,
        " is censored by ",
        cause,
        ", so every row stays uncensored by it with probability 1."
      )
    }
    return(list(
      q_denominator = rep(1, n_rows),
      q_numerator = rep(1, n_rows),
      record = list(fitted = FALSE, reason = reason)
    ))
  }
  if (n_censor == n_rows) {
    stop(
      "s6_ipcw_pp() cannot estimate the ",
      cause,
      " censoring model for ",
      label,
      ".\n",
      "Every one of its ",
      n_rows,
      " rows is censored, so the model has no uncensored row to ",
      "contrast them with.\n",
      "swereg substitutes no marginal censoring rate here. A weight ",
      "built from one is not the weight the analysis reports.\n",
      "Widen the stratum, or drop it from the analysis.",
      call. = FALSE
    )
  }
  time_term <- .tte_fitted_time_term(
    tstart_var,
    fit_data[[tstart_var]],
    use_gam
  )
  period_term <- ""
  if ("period_id" %in% names(fit_data)) {
    period_term <- .tte_fitted_time_term(
      "period_id",
      fit_data[["period_id"]],
      use_gam
    )
  }
  den <- .tte_ipcw_fit_one(
    fit_data,
    cause_col,
    c(time_term, period_term, confounder_vars),
    "denominator",
    cause,
    label,
    use_gam,
    id_var
  )
  num <- .tte_ipcw_fit_one(
    fit_data,
    cause_col,
    time_term,
    "numerator",
    cause,
    label,
    use_gam,
    id_var
  )
  return(list(
    q_denominator = den$q,
    q_numerator = num$q,
    record = list(
      fitted = TRUE,
      denominator = den$formula,
      numerator = num$formula
    )
  ))
}

#' Fit the time-zero deviation model of one stratum.
#'
#' A logistic model of `deviation_time_zero` on the confounders of the last week
#' before time zero and the period term of `.tte_baseline_period_term()`. It is
#' fitted on every person-trial of the stratum in the time-zero record. The
#' numerator is the marginal proportion of the stratum,
#' which is the fitted value of the intercept-only logistic model.
#'
#' A stratum with no deviation at time zero fits no model. A stratum in which
#' every person-trial deviates at time zero fits no model either, and it does
#' not stop. It has no follow-up row, so no row needs the factor.
#'
#' A fitted probability within 1e-8 of 1 gives a warning that names the stratum
#' and the periods.
#'
#' @param tz The rows of the time-zero record for the stratum.
#' @param id_var The person-trial identifier.
#' @param confounder_vars Character vector of confounder names.
#' @param label The stratum label.
#' @return `list(factor = , record = )`. `factor` is `NULL` or a data.table of
#'   the identifier and `ipcw_pp_time_zero`, which is
#'   `(1 - p_bar) / (1 - p0)`.
#' @noRd
.tte_ipcw_fit_time_zero <- function(tz, id_var, confounder_vars, label) {
  n <- nrow(tz)
  n_dev <- sum(tz[["deviation_time_zero"]])
  if (n_dev == 0L || n_dev == n) {
    reason <- if (n == 0L) {
      paste0(label, " has no person-trial under follow-up at time zero.")
    } else if (n_dev == 0L) {
      paste0(
        "No person-trial of ",
        label,
        " deviates at time zero, so the time-zero factor is 1."
      )
    } else {
      paste0(
        "Every one of the ",
        n,
        " person-trials of ",
        label,
        " deviates at time zero, so ",
        label,
        " has no follow-up row to weight."
      )
    }
    return(list(factor = NULL, record = list(fitted = FALSE, reason = reason)))
  }
  fit_rows <- .tte_baseline_fit_rows(
    tz,
    "deviation_time_zero",
    confounder_vars
  )
  den_formula <- .tte_baseline_formula(
    "deviation_time_zero",
    confounder_vars,
    .tte_baseline_period_term(fit_rows)
  )
  num_formula <- stats::as.formula("deviation_time_zero ~ 1", env = topenv())
  .tte_stop_on_single_level_confounders(
    tz,
    den_formula,
    confounder_vars,
    id_var,
    "s6_ipcw_pp()",
    paste0("the time-zero deviation model for ", label)
  )
  fit <- tryCatch(
    .tte_baseline_glm(den_formula, fit_rows),
    error = function(e) {
      stop(
        "s6_ipcw_pp() cannot fit the time-zero deviation model for ",
        label,
        ".\n",
        "  enrollment: ",
        .tte_enrollment_label(tz[[id_var]]),
        "\n",
        "  formula: ",
        deparse1(den_formula),
        "\n",
        "  person-trials: ",
        n,
        ", deviating at time zero: ",
        n_dev,
        "\n",
        "  the model reported: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )
  p0 <- .tte_baseline_predict(
    fit,
    tz,
    fit_rows,
    confounder_vars
  )
  if (anyNA(p0) || any(p0 >= 1)) {
    stop(
      "s6_ipcw_pp() fitted the time-zero deviation model for ",
      label,
      ", and it predicts a probability that is not usable.\n",
      "  formula: ",
      deparse1(den_formula),
      "\n",
      "  person-trials: ",
      n,
      ", missing: ",
      sum(is.na(p0)),
      ", equal to 1: ",
      sum(!is.na(p0) & p0 >= 1),
      "\n",
      "A weight divides by one minus this probability, so swereg stops.",
      call. = FALSE
    )
  }
  .tte_warn_time_zero_boundary(p0, tz, label)
  p_bar <- n_dev / n
  out <- data.table::data.table(
    id = tz[[id_var]],
    ipcw_pp_time_zero = (1 - p_bar) / (1 - p0)
  )
  data.table::setnames(out, "id", id_var)
  return(list(
    factor = out,
    record = list(
      fitted = TRUE,
      denominator = den_formula,
      numerator = num_formula
    )
  ))
}

#' Warn when the time-zero model fits a probability within 1e-8 of 1.
#'
#' The time-zero factor divides by one minus the probability, so the factor can
#' then pass 1e7. A factor term gives such a probability when every
#' person-trial of a period deviates at time zero.
#'
#' @param p0 The fitted probabilities, one per row of `tz`.
#' @param tz The rows of the time-zero record for the stratum.
#' @param label The stratum label.
#' @return `invisible(NULL)`. The warning names at most 20 periods, and it
#'   gives the count of the others.
#' @noRd
.tte_warn_time_zero_boundary <- function(p0, tz, label) {
  near <- p0 > 1 - 1e-8
  if (!any(near)) {
    return(invisible(NULL))
  }
  periods <- sort(unique(tz[["enrollment_period_id"]][near]))
  where <- if (length(periods) == 0L) {
    "The record has no enrollment_period_id. "
  } else {
    paste0(
      "enrollment_period_id: ",
      paste(utils::head(periods, 20L), collapse = ", "),
      if (length(periods) > 20L) {
        paste0(" and ", length(periods) - 20L, " more")
      },
      ". "
    )
  }
  warning(
    "s6_ipcw_pp(): the time-zero deviation model for ",
    label,
    " fits a probability within 1e-8 of 1 for ",
    sum(near),
    " of ",
    nrow(tz),
    " person-trials. ",
    where,
    "This is a sign of separation. The time-zero factor divides by one minus ",
    "this probability. Of these person-trials, ",
    sum(near & tz[["deviation_time_zero"]] == 0L),
    " did not deviate at time zero, and their rows carry the factor.",
    call. = FALSE
  )
  return(invisible(NULL))
}

#' Stop on a censoring indicator the per-protocol weights cannot use.
#'
#' The per-protocol weights fit one model per cause. They read `censor_loss`
#' and `censor_deviation`, which `s5_prepare_outcome()` writes, so one custom
#' indicator for both causes cannot select them.
#'
#' @param censoring_var `NULL` or `"censor_this_period"`.
#' @return `invisible(NULL)`, or an error.
#' @noRd
.tte_check_censoring_var <- function(censoring_var) {
  if (
    is.null(censoring_var) || identical(censoring_var, "censor_this_period")
  ) {
    return(invisible(NULL))
  }
  stop(
    "censoring_var = '",
    censoring_var,
    "' is not supported. The per-protocol censoring weights fit one model ",
    "per cause, and they read censor_loss and censor_deviation, which ",
    "s5_prepare_outcome() writes.",
    call. = FALSE
  )
}
