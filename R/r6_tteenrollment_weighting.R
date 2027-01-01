# TTEEnrollment methods that build, adjust and describe the analysis
# weights. The treatment weights come from steps 1 to 3, the censoring
# weights from step 6, and their product is the analysis weight.

#' @include r6_tteenrollment.R
#' @description Step 1: Impute missing confounders by sampling from observed values.
#' @param confounder_vars Character vector of confounder column names to impute.
#' @param seed Integer seed for reproducibility (default: 4L).
TTEEnrollment$set(
  "public",
  "s1_impute_confounders",
  function(confounder_vars, seed = 4L) {
    id_var <- self$design$id_var

    # Build a trial-level table once. Prefer filtering to baseline rows
    # (tstart_var == 0), which is a single linear scan on the panel.
    # Fall back to a group-by first() collapse only when tstart_var is
    # missing. baseline_dt serves both the NA pre-scan and the
    # update-join below, so we never collapse twice.
    tstart_var <- self$design$tstart_var
    baseline_dt <- if (
      !is.null(tstart_var) && tstart_var %in% names(self$data)
    ) {
      self$data[
        get(tstart_var) == 0,
        .SD,
        .SDcols = c(id_var, confounder_vars)
      ]
    } else {
      self$data[,
        lapply(.SD, data.table::first),
        by = c(id_var),
        .SDcols = confounder_vars
      ]
    }
    needs_impute <- confounder_vars[
      vapply(confounder_vars, \(v) anyNA(baseline_dt[[v]]), logical(1))
    ]
    if (length(needs_impute) == 0L) {
      self$steps_completed <- c(self$steps_completed, "impute")
      return(invisible(self))
    }

    # Sample replacements for missing trial-level confounder values.
    set.seed(seed)
    for (var in needs_impute) {
      missing_trials <- baseline_dt[is.na(get(var)), get(id_var)]
      observed_vals <- baseline_dt[!is.na(get(var)), get(var)]
      # By position: `sample(30, n)` draws from 1 to 30.
      drawn <- sample.int(
        length(observed_vals),
        length(missing_trials),
        replace = TRUE
      )
      sampled_vals <- observed_vals[drawn]
      baseline_dt[get(id_var) %in% missing_trials, (var) := sampled_vals]
    }

    # Update-join: overwrite the needs_impute columns in `self$data` in
    # place with the imputed trial-level values. Avoids allocating a
    # new merged table.
    data.table::setkeyv(self$data, id_var)
    data.table::setkeyv(baseline_dt, id_var)
    self$data[
      baseline_dt,
      (needs_impute) := mget(paste0("i.", needs_impute)),
      on = id_var
    ]

    self$steps_completed <- c(self$steps_completed, "impute")
    return(invisible(self))
  }
)

#' @description Step 2: Calculates inverse probability of treatment weights.
#'
#' Estimates the propensity score P(A=1 | L_baseline, enrollment period) via logistic
#' regression on baseline rows only, then computes stabilized (or
#' unstabilized) IPW. This addresses **baseline** confounding for the
#' per-protocol analysis pipeline.
#'
#' The model also holds a term for the enrollment period,
#' `enrollment_period_id`. The term is a natural spline with 3 degrees of
#' freedom for 4 or more distinct enrollment periods, and a factor for 2 or 3.
#' The spline cannot be fitted when both of its interior knots, at the tertiles,
#' are at the first or at the last enrollment period. The term is then a factor
#' for 4 to 9 enrollment periods, and linear for 10 or more.
#' The count reads only the rows that the fit uses. A panel with one enrollment
#' period, or without the column, takes no term. `$ps_fit$period_term` holds the
#' term, and `""` for none.
#'
#' Note: This does NOT estimate time-varying treatment weights
#' for as-treated analysis (Danaei 2013, Section 4.3). As-treated
#' analysis is not currently implemented.
#'
#' The risk difference uses a bootstrap that resamples people.
#'
#' `$ps_fit` also records `n_dropped_na_snapshot`, the person-trials the fit
#' leaves out for a missing confounder. The period term, its knots and the fit
#' read only the rows that stay. The method prints a message when the count is above zero.
#'
#' The method stops when a character or factor confounder has fewer than 2
#' levels on the rows the fit uses. The error names the enrollment, the model
#' and each such confounder. It also stops when the model does not converge.
#'
#' @param stabilize Logical, default TRUE.
TTEEnrollment$set("public", "s2_ipw", function(stabilize = TRUE) {
  if (self$data_level != "trial") {
    stop(
      "s2_ipw() requires trial level data.\n",
      "Current data_level: '",
      self$data_level,
      "'\n",
      "Hint: Pass ratio to TTEEnrollment$new() to convert person_week data to trial level.",
      call. = FALSE
    )
  }

  design <- self$design
  treatment_var <- design$treatment_var
  confounder_vars <- design$confounder_vars
  id_var <- design$id_var

  # --- Inline calculate_ipw logic ---
  # A confounder can have any name, and `data.table` reads a name inside `[` as
  # a column first. Every index and value below is computed outside `[`.
  .tte_rows <- which(self$data[[design$tstart_var]] == 0)
  baseline <- self$data[.tte_rows]

  missing_confounders <- setdiff(confounder_vars, names(baseline))
  if (length(missing_confounders) > 0) {
    stop(
      "Confounders not found in data: ",
      paste(missing_confounders, collapse = ", "),
      call. = FALSE
    )
  }

  # Fit on the ENTRY-WINDOW snapshot. `tstart == 0` is the row of the first
  # follow-up interval, which starts at time zero. The confounder columns there
  # therefore hold follow-up values and not baseline ones. `fit_dt` is local,
  # and the rename inside it never reaches the panel.
  use_entry <- .tte_has_entry_snapshot(baseline, confounder_vars)
  entry_cols <- .tte_entry_col(confounder_vars)
  fit_cols <- unique(c(
    id_var,
    treatment_var,
    confounder_vars,
    "enrollment_period_id",
    if (use_entry) entry_cols
  ))
  fit_dt <- data.table::copy(
    baseline[, intersect(fit_cols, names(baseline)), with = FALSE]
  )
  if (use_entry) {
    for (i in seq_along(confounder_vars)) {
      data.table::set(
        fit_dt,
        j = confounder_vars[i],
        value = fit_dt[[entry_cols[i]]]
      )
    }
  }

  # The term, the check of its knots and the fit read the same rows.
  fit_rows <- .tte_baseline_fit_rows(fit_dt, treatment_var, confounder_vars)
  period_term <- .tte_baseline_period_term(fit_rows)
  ps_formula <- .tte_baseline_formula(
    treatment_var,
    confounder_vars,
    period_term
  )
  .tte_stop_on_single_level_confounders(
    fit_dt,
    ps_formula,
    confounder_vars,
    id_var,
    "s2_ipw()",
    "the propensity model"
  )
  ps_model <- tryCatch(
    .tte_baseline_glm(ps_formula, fit_rows),
    error = function(e) {
      stop(
        "s2_ipw() cannot fit the propensity model for both arms.\n",
        "  enrollment: ",
        .tte_enrollment_label(fit_dt[[id_var]]),
        "\n  formula: ",
        deparse1(ps_formula),
        "\n  person-trials: ",
        nrow(fit_rows),
        "\n  the model reported: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )
  data.table::set(
    fit_dt,
    j = "ps",
    value = .tte_baseline_predict(
      ps_model,
      fit_dt,
      fit_rows,
      confounder_vars
    )
  )

  # Separation leaves the propensity model unusable and does not stop the
  # fit. A probability at the boundary gives an inverse probability weight
  # near 1e8, and a rank that reaches the row count means the model
  # reproduces the treatment column. Record the numbers on `$ps_fit`,
  # and warn on either sign. This is a warning and never a stop: at full
  # scale a handful of boundary probabilities is possible, and s1 runs for
  # hours.
  n_fit <- as.integer(stats::nobs(ps_model))
  ps_rank <- as.integer(ps_model$rank)
  converged <- isTRUE(ps_model$converged)
  n_boundary <- as.integer(sum(
    fit_dt$ps < 1e-8 | fit_dt$ps > 1 - 1e-8,
    na.rm = TRUE
  ))
  # `fit_rows` leaves out a row with an NA in any model variable. With
  # `impute_fn = NULL` the entry snapshot keeps its NAs, so the propensity
  # model can fit on fewer person-trials than the panel holds. The difference is the count, and it is reported.
  n_dropped_na_snapshot <- as.integer(nrow(fit_dt) - n_fit)
  self$ps_fit <- data.table::data.table(
    n_fit = n_fit,
    rank = ps_rank,
    converged = converged,
    n_boundary = n_boundary,
    n_dropped_na_snapshot = n_dropped_na_snapshot,
    period_term = period_term
  )
  if (n_dropped_na_snapshot > 0L) {
    message(
      "s2_ipw(): the propensity fit dropped ",
      n_dropped_na_snapshot,
      " of ",
      nrow(fit_dt),
      " person-trials for a missing confounder. Run with an impute_fn to ",
      "fill the entry snapshot. $ps_fit$n_dropped_na_snapshot holds the count."
    )
  }
  if (ps_rank >= n_fit - 1L || n_boundary > 0L) {
    warning(
      "s2_ipw(): the propensity model has a boundary probability, a rank ",
      "within one of the row count, or both. Both are signs of separation. ",
      "A boundary probability gives an inverse probability weight near 1e8. ",
      "n_fit = ",
      n_fit,
      ", rank = ",
      ps_rank,
      ", converged = ",
      converged,
      ", n_boundary = ",
      n_boundary,
      ". $ps_fit holds these four numbers.",
      call. = FALSE
    )
  }

  treated <- fit_dt[[treatment_var]] == TRUE
  p <- fit_dt[["ps"]]
  num <- if (stabilize) mean(fit_dt[[treatment_var]], na.rm = TRUE) else 1
  num_other <- if (stabilize) 1 - num else 1
  data.table::set(
    fit_dt,
    j = "ipw",
    value = data.table::fifelse(treated, num / p, num_other / (1 - p))
  )

  data.table::setkeyv(fit_dt, id_var)
  self$data[fit_dt, `:=`(ps = i.ps, ipw = i.ipw), on = id_var]

  self$weight_cols <- unique(c(self$weight_cols, "ipw"))
  self$steps_completed <- c(self$steps_completed, "ipw")
  return(invisible(self))
})

#' @description Step 3: Truncates extreme weights at specified quantiles.
#' @param weight_cols Character vector or NULL.
#' @param lower Numeric, default 0.01.
#' @param upper Numeric, default 0.99.
#' @param suffix Character, default "_trunc".
TTEEnrollment$set(
  "public",
  "s3_truncate_weights",
  function(
    weight_cols = NULL,
    lower = 0.01,
    upper = 0.99,
    suffix = "_trunc"
  ) {
    if (self$data_level != "trial") {
      stop(
        "s3_truncate_weights() requires trial level data.\n",
        "Current data_level: '",
        self$data_level,
        "'\n",
        "Hint: Pass ratio to TTEEnrollment$new() to convert person_week data to trial level.",
        call. = FALSE
      )
    }

    if (is.null(weight_cols)) {
      weight_cols <- self$weight_cols
    }
    weight_cols <- intersect(weight_cols, names(self$data))

    if (length(weight_cols) == 0) {
      warning("No weight columns to truncate", call. = FALSE)
      return(invisible(self))
    }

    self$data <- private$.truncate_weights(
      data = self$data,
      weight_cols = weight_cols,
      lower = lower,
      upper = upper,
      suffix = suffix
    )

    new_cols <- paste0(weight_cols, suffix)
    self$weight_cols <- unique(c(self$weight_cols, new_cols))
    self$steps_completed <- c(self$steps_completed, "truncate")
    return(invisible(self))
  }
)

#' @description Print weight distribution diagnostics.
TTEEnrollment$set("public", "weight_summary", function() {
  cat("TTEEnrollment Weight Summary\n")
  cat("=======================\n\n")

  cat("Design:\n")
  if (!is.null(self$design$person_id_var)) {
    cat("  Person ID variable:", self$design$person_id_var, "\n")
  }
  cat("  Trial ID variable:", self$design$id_var, "\n")
  cat("  Treatment:", self$design$treatment_var, "\n")
  cat("  Outcomes:", paste(self$design$outcome_vars, collapse = ", "), "\n")
  cat("  Follow-up:", self$design$follow_up_time, "time units\n\n")

  cat("Data:\n")
  cat("  Level:", self$data_level, "\n")
  cat("  Rows:", format(nrow(self$data), big.mark = ","), "\n")
  cat("  Columns:", ncol(self$data), "\n\n")

  cat(
    "Steps completed:",
    paste(self$steps_completed, collapse = " -> "),
    "\n\n"
  )

  if (!is.null(self$active_outcome)) {
    cat("Active outcome:", self$active_outcome, "\n\n")
  }

  weight_cols <- intersect(self$weight_cols, names(self$data))
  if (length(weight_cols) > 0) {
    cat("Weight distributions:\n")
    for (col in weight_cols) {
      vals <- self$data[[col]]
      vals <- vals[!is.na(vals)]
      if (length(vals) > 0) {
        cat(sprintf(
          "  %s: mean=%.3f, sd=%.3f, min=%.3f, max=%.3f\n",
          col,
          mean(vals),
          stats::sd(vals),
          min(vals),
          max(vals)
        ))
      }
    }
  }

  return(invisible(self))
})

# =========================================================================
# Private weight/draw/collapse helpers
# =========================================================================
# --- s6_ipcw_pp: inverse probability of censoring weights (per-protocol) ----
#
# Three censoring models, fitted in each stratum in the order the data imply.
#
# 1. Loss. Loss is observed at the end of a row, after its outcome and its
#    death, and a row that ends in either cannot be lost. The model fits on
#    the rows without an outcome and without a competing death.
# 2. Deviation. See the article_protocol_deviation paragraph. The model fits on the
#    rows of the loss model that were not lost.
# 3. Time zero. A person-trial that is discordant in its first follow-up week
#    stops at time zero and keeps no row. A logistic model of that deviation
#    on the confounders at the recruiting week and the enrollment period fits
#    on every person-trial in `self$time_zero_deviation`, the record
#    `s5_prepare_outcome()` writes.
#
# The deviation model conditions on not being lost, so the product of the
# three uncensoring probabilities is the joint probability of remaining
# uncensored.
#
# The two row-level models are complementary log-log with a person-time
# offset:
#
#   cloglog{Pr(C_i = 1)} = eta_i + log(person_weeks_i)
#
# so the probability of staying uncensored over the row is
# `q_i = exp(-exp(eta_i) * person_weeks_i)`. One linear predictor then gives
# `q(4) = q(1)^4`, which is what makes a four-week follow-up interval and a
# one-week follow-up interval comparable.
#
# The row-level weights are LAGGED. Each is the probability of remaining
# uncensored through the START of the row, so the product stops at the row
# before. A censored follow-up interval stays in the risk set
# (`s5_prepare_outcome()` clips it and keeps it), and an inclusive product
# would count its own censoring probability inside its own weight.
#
# Each row-level model takes its time terms from `.tte_fitted_time_term()`, and each
# counts the distinct values of its own risk set after the zero-width rows
# leave:
#
#   denominator: flex(tstart) + flex(period_id) + confounders
#   numerator:   flex(tstart)
#
# The numerator reads only time since time zero. At time zero it uses the
# marginal proportion of the stratum.
#
# The weight of a row is
#
#   ipcw_pp = ipcw_pp_time_zero * ipcw_pp_loss * ipcw_pp_deviation
#
# and all four columns stay on the panel.
#
# `self$ipcw_formulas[[stratum]][[cause]]` records each model, with `cause`
# one of `loss`, `deviation` and `time_zero`. A fitted cause holds
# `list(fitted = TRUE, denominator = , numerator = )`. A cause that fits no
# model holds `list(fitted = FALSE, reason = )`, and its factor is 1.
#
# A row-level risk set in which every row is censored stops. swereg
# substitutes no marginal censoring rate for a model it could not fit.
TTEEnrollment$set(
  "private",
  "s6_ipcw_pp",
  function(
    estimate_ipcw_pp_separately_by_treatment = TRUE,
    estimate_ipcw_pp_with_gam = TRUE
  ) {
    .s6_check_trial_ipw(self)

    design <- self$design
    treatment_var <- design$treatment_var
    confounder_vars <- design$confounder_vars
    id_var <- design$id_var
    tstart_var <- design$tstart_var
    tstop_var <- design$tstop_var
    use_gam <- estimate_ipcw_pp_with_gam

    .s6_check_prepared(self)

    # `working_data` holds only the columns this step reads, so the copy of a
    # wide panel costs a few columns. The fits read the two cause columns,
    # `person_weeks`, `tstart_var`, `period_id` and the confounders. The rest
    # of this step reads `id_var`, `treatment_var`, `event`, `event_death` and
    # `censor_loss`. `tstop_var` makes `person_weeks` when the panel lacks
    # it, and it is a key of the join that writes the weights back.
    # `period_id` stays only when the panel has it, because
    # `.tte_ipcw_fit_cause()` fits a period term only when it finds the column.
    # The `intersect()` keeps a confounder that the panel lacks out of the
    # subset. The fit then stops with its own error, as it did before the
    # subset.
    keep_cols <- intersect(
      unique(c(
        id_var,
        tstart_var,
        tstop_var,
        treatment_var,
        "event",
        "event_death",
        "censor_loss",
        "censor_deviation",
        confounder_vars,
        "person_weeks",
        "period_id"
      )),
      names(self$data)
    )
    # `i` and `j` read a column of the panel before a local object, so the
    # index has a reserved name. The same holds for `.tte_from` below.
    .tte_rows <- which(!is.na(self$data[[treatment_var]]))
    working_data <- self$data[.tte_rows, keep_cols, with = FALSE]

    # The censoring models read the TIME-UPDATED confounder, and never the
    # entry-window snapshot. A missing value there makes `predict()` return
    # NA, and `cumprod()` below carries that NA through the rest of the
    # person-trial. Stop, and name what is missing.
    #
    # swereg MUST NOT overwrite an observed follow-up value with the
    # entry-window value here. That value describes the recruiting week.
    # `$s1b_fill_followup_confounders()` supplies a missing follow-up value
    # from the last observed value of the same person-trial, and s1e runs it
    # before this step.
    .tte_stop_on_missing_ipcw_confounders(
      working_data,
      confounder_vars,
      id_var
    )

    .s6_require_mgcv(use_gam)

    # Person-time carries the offset. `s5_prepare_outcome()` writes
    # `person_weeks`, and a panel that arrives without it holds the same
    # quantity in its own interval.
    if (!"person_weeks" %in% names(working_data)) {
      data.table::set(
        working_data,
        j = "person_weeks",
        value = working_data[[tstop_var]] - working_data[[tstart_var]]
      )
    }
    # `log(0)` is `-Inf`, so a zero-width row MUST NOT enter the offset. It
    # holds no person-time, so nothing can censor it. A row outside the risk
    # set of a cause cannot be censored by that cause either. Each such row
    # keeps an uncensoring probability of exactly 1.
    has_time <- !is.na(working_data$person_weeks) &
      working_data$person_weeks > 0
    # A row that ends in the outcome or in a competing death is in neither
    # risk set. Both models describe the persons who pass the row without
    # either event.
    no_event <- working_data[["event"]] == 0L &
      working_data[["event_death"]] == 0L
    not_lost <- working_data$censor_loss == 0L
    q_cols <- c("q_den_loss", "q_num_loss", "q_den_dev", "q_num_dev")
    working_data[, (q_cols) := 1]

    tz_all <- self$time_zero_deviation
    strata <- .s6_ipcw_strata(estimate_ipcw_pp_separately_by_treatment)

    # Each fit receives the columns `.tte_ipcw_model_cols()` names, and no
    # other column of `working_data`.
    fit_cols <- list(
      loss = .tte_ipcw_model_cols(
        "censor_loss",
        tstart_var,
        confounder_vars,
        treatment_var,
        id_var,
        names(working_data)
      ),
      deviation = .tte_ipcw_model_cols(
        "censor_deviation",
        tstart_var,
        confounder_vars,
        treatment_var,
        id_var,
        names(working_data)
      )
    )

    ipcw_formulas <- list()
    tz_factor <- list()
    for (label in names(strata)) {
      arm <- strata[[label]]
      in_stratum <- working_data[[treatment_var]] == arm
      .tte_rows <- which(tz_all[[treatment_var]] == arm)
      tz <- tz_all[.tte_rows]

      # 1. Loss, on the rows without an outcome or a competing death.
      rows <- which(in_stratum & has_time & no_event)
      loss <- .tte_ipcw_fit_cause(
        working_data[rows, fit_cols$loss, with = FALSE],
        "censor_loss",
        "loss",
        label,
        confounder_vars,
        tstart_var,
        use_gam,
        id_var
      )
      data.table::set(working_data, rows, "q_den_loss", loss$q_denominator)
      data.table::set(working_data, rows, "q_num_loss", loss$q_numerator)

      # 2. Deviation, on those rows that were not lost.
      rows <- which(in_stratum & has_time & no_event & not_lost)
      dev <- .tte_ipcw_fit_cause(
        working_data[rows, fit_cols$deviation, with = FALSE],
        "censor_deviation",
        "deviation",
        label,
        confounder_vars,
        tstart_var,
        use_gam,
        id_var
      )
      data.table::set(working_data, rows, "q_den_dev", dev$q_denominator)
      data.table::set(working_data, rows, "q_num_dev", dev$q_numerator)

      # 3. Time zero, on every person-trial of the stratum in the record.
      zero <- .tte_ipcw_fit_time_zero(tz, id_var, confounder_vars, label)
      tz_factor[[label]] <- zero$factor

      ipcw_formulas[[label]] <- list(
        loss = loss$record,
        deviation = dev$record,
        time_zero = zero$record
      )
      rm(loss, dev, zero)
      gc()
    }
    self$ipcw_formulas <- ipcw_formulas

    # The weight on the row of follow-up interval k is the probability of
    # remaining uncensored through the START of follow-up interval k, so each
    # product stops at follow-up interval k - 1. `shift()` supplies the empty
    # product of 1 on the first row of each person-trial.
    lagged_ratio <- function(q_num, q_den) {
      return(
        cumprod(data.table::shift(q_num, n = 1L, fill = 1)) /
          cumprod(data.table::shift(q_den, n = 1L, fill = 1))
      )
    }
    data.table::setorderv(working_data, c(id_var, tstart_var))
    working_data[,
      `:=`(
        ipcw_pp_loss = lagged_ratio(q_num_loss, q_den_loss),
        ipcw_pp_deviation = lagged_ratio(q_num_dev, q_den_dev)
      ),
      by = c(id_var)
    ]
    working_data[, ipcw_pp_time_zero := 1]
    tz_factor <- data.table::rbindlist(tz_factor)
    if (nrow(tz_factor) > 0L) {
      working_data[
        tz_factor,
        ipcw_pp_time_zero := i.ipcw_pp_time_zero,
        on = id_var
      ]
    }
    working_data[,
      ipcw_pp := ipcw_pp_time_zero * ipcw_pp_loss * ipcw_pp_deviation
    ]
    if (anyNA(working_data$ipcw_pp)) {
      stop(
        "s6_ipcw_pp() left ",
        sum(is.na(working_data$ipcw_pp)),
        " of ",
        nrow(working_data),
        " rows without a censoring weight.",
        call. = FALSE
      )
    }

    out_cols <- c(
      "ipcw_pp_time_zero",
      "ipcw_pp_loss",
      "ipcw_pp_deviation",
      "ipcw_pp"
    )
    .s6_drop_old_weights(self, out_cols)
    # The follow-up interval, not the follow-up interval stop. A zero-width row
    # shares its stop with the row before it, so a stop alone does not name one
    # row.
    join_on <- c(id_var, tstart_var, tstop_var)
    .tte_from <- paste0("i.", out_cols)
    self$data[
      working_data,
      (out_cols) := mget(.tte_from),
      on = join_on
    ]

    rm(working_data)

    self$data[, analysis_weight_pp := ipw * ipcw_pp]

    self$data <- private$.truncate_weights(
      data = self$data,
      weight_cols = "analysis_weight_pp",
      lower = 0.01,
      upper = 0.99,
      suffix = "_trunc"
    )

    self$weight_cols <- unique(c(
      self$weight_cols,
      "ipcw_pp",
      "analysis_weight_pp",
      "analysis_weight_pp_trunc"
    ))
    self$steps_completed <- c(
      self$steps_completed,
      "ipcw",
      "weights",
      "truncate"
    )

    return(invisible(self))
  }
)

# Helpers of the private method s6_ipcw_pp(). Each takes the enrollment as
# `enrollment` and runs one step of the method.

# Stops unless the enrollment holds trial level data with the `ipw` column.
.s6_check_trial_ipw <- function(enrollment) {
  if (enrollment$data_level != "trial") {
    stop(
      "s6_ipcw_pp() requires trial level data.\n",
      "Current data_level: '",
      enrollment$data_level,
      "'\n",
      "Hint: Pass ratio to TTEEnrollment$new() to convert person_week data to trial level.",
      call. = FALSE
    )
  }

  if (!"ipw" %in% names(enrollment$data)) {
    stop(
      "s6_ipcw_pp() requires 'ipw' column. Run $s2_ipw() first.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# Stops unless $s4_prepare_for_analysis() wrote the event and censoring
# columns and the time-zero record.
.s6_check_prepared <- function(enrollment) {
  needed <- c("event", "event_death", "censor_loss", "censor_deviation")
  if (
    !all(needed %in% names(enrollment$data)) ||
      is.null(enrollment$time_zero_deviation)
  ) {
    stop(
      "s6_ipcw_pp() needs the columns ",
      paste(needed, collapse = ", "),
      " and the time-zero record. Run $s4_prepare_for_analysis() first.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# Stops when the models use a GAM and mgcv is not installed.
.s6_require_mgcv <- function(use_gam) {
  if (use_gam && !requireNamespace("mgcv", quietly = TRUE)) {
    stop(
      "Package 'mgcv' is required for use_gam = TRUE. ",
      "Install it with: install.packages('mgcv')",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# The strata of the censoring models: one per arm. The value of a stratum is the
# treatment value of its rows. It stops for one model of both arms.
.s6_ipcw_strata <- function(separately_by_treatment) {
  if (!isTRUE(separately_by_treatment)) {
    stop(
      "estimate_ipcw_pp_separately_by_treatment MUST be TRUE. One censoring ",
      "model of both arms would hold no term for the treatment.",
      call. = FALSE
    )
  }
  return(list("the intervention arm" = TRUE, "the comparator arm" = FALSE))
}

# Removes the weight columns `out_cols` that an earlier run left on
# `enrollment$data`, by reference.
.s6_drop_old_weights <- function(enrollment, out_cols) {
  old <- intersect(out_cols, names(enrollment$data))
  if (length(old) > 0L) {
    enrollment$data[, (old) := NULL]
  }
  return(invisible(NULL))
}

# --- combine_weights: multiply IPW x IPCW into a single column ----------
TTEEnrollment$set(
  "private",
  "combine_weights",
  function(
    ipw_col = "ipw",
    ipcw_col = "ipcw_pp",
    name = "analysis_weight_pp"
  ) {
    if (self$data_level != "trial") {
      stop(
        "combine_weights() requires trial level data.\n",
        "Current data_level: '",
        self$data_level,
        "'\n",
        "Hint: Pass ratio to TTEEnrollment$new() to convert person_week data to trial level.",
        call. = FALSE
      )
    }

    if (!ipw_col %in% names(self$data)) {
      stop("ipw_col '", ipw_col, "' not found in data", call. = FALSE)
    }
    if (!ipcw_col %in% names(self$data)) {
      stop("ipcw_col '", ipcw_col, "' not found in data", call. = FALSE)
    }
    self$data[, (name) := get(ipw_col) * get(ipcw_col)]

    self$weight_cols <- unique(c(self$weight_cols, name))
    self$steps_completed <- c(self$steps_completed, "weights")
    return(invisible(self))
  }
)

# --- .truncate_weights: clip extreme weights at quantile bounds ----------
TTEEnrollment$set(
  "private",
  ".truncate_weights",
  function(
    data,
    weight_cols,
    lower = 0.01,
    upper = 0.99,
    suffix = "_trunc"
  ) {
    .tte_check_truncation_args(data, weight_cols, lower, upper)

    for (col in weight_cols) {
      bounds <- stats::quantile(data[[col]], c(lower, upper), na.rm = TRUE)
      new_col <- paste0(col, suffix)
      # `set()` and not `[`, where a column named `col` or `bounds` would win.
      data.table::set(
        data,
        j = new_col,
        value = pmin(pmax(data[[col]], bounds[1]), bounds[2])
      )
    }

    return(data)
  }
)


#' Stop unless the arguments of `$.truncate_weights()` are valid
#'
#' @param data,weight_cols,lower,upper As for `$.truncate_weights()`.
#' @return `invisible(NULL)`.
#' @noRd
.tte_check_truncation_args <- function(data, weight_cols, lower, upper) {
  if (!data.table::is.data.table(data)) {
    stop("data must be a data.table", call. = FALSE)
  }
  if (!is.character(weight_cols) || length(weight_cols) == 0) {
    stop("weight_cols must be a non-empty character vector", call. = FALSE)
  }
  missing_cols <- setdiff(weight_cols, names(data))
  if (length(missing_cols) > 0) {
    stop(
      "Columns not found in data: ",
      paste(missing_cols, collapse = ", "),
      call. = FALSE
    )
  }
  if (!.tte_truncation_bounds_ok(lower, upper)) {
    stop(
      "lower and upper must be numeric with 0 <= lower < upper <= 1",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}


#' Are the truncation bounds numeric with 0 <= lower < upper <= 1?
#'
#' @param lower,upper As for `$.truncate_weights()`.
#' @return `TRUE` or `FALSE`. A comparison that gives `NA` gives `NA`.
#' @noRd
.tte_truncation_bounds_ok <- function(lower, upper) {
  if (!is.numeric(lower) || !is.numeric(upper)) {
    return(FALSE)
  }
  return(!(lower < 0 || upper > 1 || lower >= upper))
}
