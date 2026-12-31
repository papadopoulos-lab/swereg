# The weights of clone-censor-weight. Each model is fitted once, on uncloned
# women. The clones exist only as rows of weights.

#' Weight each arm of clone-censor-weight
#'
#' The weight of week k is the treatment weight times one ratio for each loss
#' and treatment decision, up to the decision that sets week k. The denominator
#' is the modelled probability to stay, given the confounders of the week
#' before. The numerator is the share that stayed in that follow-up week.
#'
#' @section The models:
#' | model | rows | terms beside the confounders and the calendar week |
#' |---|---|---|
#' | `continue` | starters on the first course, before the largest minimum | treated week, and with 10 or more of them a random effect for each |
#' | `start` | comparators | follow-up week |
#' | `loss_starters` | starters, from follow-up week 1 | follow-up week, treatment state |
#' | `loss_comparators` | comparators, from follow-up week 1 | follow-up week |
#'
#' As in the per-protocol analysis, a model without any event is not fitted, and
#' its factor is 1. A model in which every row has the event stops, and so does
#' a fit that did not converge.
#'
#' @section The arm with minimum m:
#' It holds the starters, without the rows from the end of a course shorter than
#' m weeks. Its weights use the decisions after treated weeks 1 to m - 1. The
#' numerators of these decisions cover follow-up weeks 0 to m - w - 1, where w is
#' the width of the enrollment period. The first woman can complete the minimum
#' after that. The numerator before time zero is the constant 1.
#'
#' @param panel The return of `.tte_ccw_panel()`, from an enrollment after
#'   `$s2_ipw()`.
#' @param fit The function that fits a model. The tests replace it with
#'   saturated proportions.
#' @return A list. `weights` has one row for each woman-trial, arm and week at
#'   risk: `arm` (`never` or the minimum), `trial`, `week`, `outcome`, `death`,
#'   `weight` and `weight_trunc`. `models` has one record for each model:
#'   `fitted`, and the `formula` or the `reason`.
#' @noRd
.tte_ccw_weights <- function(panel, fit = .tte_ccw_fit) {
  weeks <- panel$weeks
  trials <- panel$trials
  confounders <- setdiff(names(weeks), .TTE_CCW_WEEK_COLS)
  .tte_ccw_check_weights(panel, confounders)
  starter <- trials$starter[weeks$trial]
  decides <- !is.na(weeks$deviates)
  observable <- !is.na(weeks$loss)
  model <- function(response, rows, time, covariates, label) {
    return(.tte_ccw_model(weeks, rows, response, time, covariates, label, fit))
  }
  continue <- model(
    "deviates",
    which(starter & decides & weeks$treated_week < max(panel$min_weeks)),
    "treated_week",
    confounders,
    "the end of the first course"
  )
  start <- model(
    "deviates",
    which(!starter & decides),
    "week",
    confounders,
    "the start of treatment among comparators"
  )
  loss_starters <- model(
    "loss",
    which(starter & observable),
    "week",
    c("state", confounders),
    "the loss of starters"
  )
  loss_comparators <- model(
    "loss",
    which(!starter & observable),
    "week",
    confounders,
    "the loss of comparators"
  )

  loss <- rep(1, nrow(weeks))
  for (x in list(loss_starters, loss_comparators)) {
    loss[x$rows] <- x$numerator / x$denominator
  }
  names_arm <- c("never", panel$min_weeks)
  # One arm. `ratio` holds the factor of the treatment decisions `rows`.
  arm <- function(name, members, rows, ratio) {
    factors <- loss
    factors[rows] <- factors[rows] * ratio
    out <- weeks[members, list(trial, week, outcome, death)]
    out[, weight := factors[members]]
    out[, arm := factor(name, names_arm)]
    out[, weight := cumprod(weight), by = trial]
    return(out[week >= 0L & !is.na(outcome)])
  }
  arms <- list(arm(
    "never",
    which(!starter),
    start$rows,
    start$numerator / start$denominator
  ))
  course <- trials$course[weeks$trial]
  stopped <- (weeks$week >= course - trials$lead[weeks$trial]) %in% TRUE
  for (m in panel$min_weeks) {
    left <- stopped & course < m
    needed <- weeks$treated_week[continue$rows] < m
    rows <- continue$rows[needed]
    week <- weeks$week[rows]
    counted <- week >= 0L & week <= m - panel$period_width - 1L
    numerator <- data.table::fifelse(counted, continue$numerator[needed], 1)
    arms[[length(arms) + 1L]] <- arm(
      as.character(m),
      which(starter & !left),
      rows,
      numerator / continue$denominator[needed]
    )
  }
  weights <- data.table::rbindlist(arms)
  weights[, weight := weight * trials$ipw[trial]]
  models <- list(
    continue = continue$record,
    start = start$record,
    loss_starters = loss_starters$record,
    loss_comparators = loss_comparators$record
  )
  return(list(weights = .tte_ccw_truncate(weights), models = models))
}

# `weight_trunc`: the weight, limited to its 0.01 and 0.99 quantiles in the
# risk set of its arm and week.
.tte_ccw_truncate <- function(weights) {
  weights[,
    weight_trunc := {
      limits <- stats::quantile(weight, c(0.01, 0.99), names = FALSE)
      pmin(pmax(weight, limits[1L]), limits[2L])
    },
    by = list(arm, week)
  ]
  return(weights[])
}

# The panel MUST have a treatment weight and a value of each confounder.
.tte_ccw_check_weights <- function(panel, confounders) {
  if (is.null(panel$trials$ipw)) {
    stop(
      "Clone-censor-weight needs the treatment weight. Run $s2_ipw() first.",
      call. = FALSE
    )
  }
  has_rows <- unique(panel$weeks$trial)
  missing <- c(
    ipw = sum(is.na(panel$trials$ipw[has_rows])),
    vapply(
      confounders,
      function(v) {
        return(data.table::uniqueN(panel$weeks$trial[is.na(panel$weeks[[v]])]))
      },
      integer(1L)
    )
  )
  missing <- missing[missing > 0L]
  if (length(missing) > 0L) {
    stop(
      "Clone-censor-weight needs a value in every week. Of ",
      length(has_rows),
      " person-trials, these have none for: ",
      paste0(names(missing), " (", missing, ")", collapse = ", "),
      ". Impute the entry values of the enrollment before $s2_ipw().",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# The probability to stay in each of `rows`, given the model (`denominator`) and
# in the follow-up week as a whole (`numerator`).
.tte_ccw_model <- function(
  weeks,
  rows,
  response,
  time,
  covariates,
  label,
  fit
) {
  y <- weeks[[response]][rows]
  if (sum(y) == 0L) {
    return(list(
      rows = rows,
      denominator = rep(1, length(rows)),
      numerator = rep(1, length(rows)),
      record = list(
        fitted = FALSE,
        reason = paste0("No row has ", label, ", so its factor is 1.")
      )
    ))
  }
  if (all(y == 1L)) {
    stop(
      "Clone-censor-weight cannot model ",
      label,
      ": each of the ",
      length(rows),
      " rows at risk has it.",
      call. = FALSE
    )
  }
  used <- unique(c(
    response,
    time,
    "trial",
    "calendar_week",
    covariates
  ))
  data <- weeks[rows, used, with = FALSE]
  # The largest fits need most of the memory, so the last one is freed first.
  gc()
  fitted <- fit(data, response, time, covariates, label)
  stay <- 1 - fitted$p
  if (anyNA(stay) || any(stay <= 0)) {
    stop(
      "The model of ",
      label,
      " gives a probability to stay that is missing or 0 in ",
      sum(is.na(stay) | stay <= 0),
      " of ",
      length(rows),
      " rows. A weight divides by it.",
      call. = FALSE
    )
  }
  share <- data.table::data.table(y = y, week = weeks$week[rows])
  share[, share := 1 - mean(y), by = week]
  return(list(
    rows = rows,
    denominator = stay,
    numerator = share$share,
    record = list(fitted = TRUE, formula = fitted$formula)
  ))
}

# A logistic model with smooth terms of time. It returns the fitted probability
# of the response in each row of `data`.
.tte_ccw_fit <- function(data, response, time, covariates, label) {
  for (v in covariates) {
    if (is.character(data[[v]]) || is.factor(data[[v]])) {
      data.table::set(data, j = v, value = factor(data[[v]]))
    }
  }
  # Before the first stop, all starters are in one state.
  if ("state" %in% covariates && nlevels(data$state) == 1L) {
    covariates <- setdiff(covariates, "state")
  }
  time_term <- function(v) {
    return(.tte_time_term(v, data.table::uniqueN(data[[v]]), gam = TRUE))
  }
  terms <- c(time_term(time), time_term("calendar_week"), covariates)
  # Many women can stop in one treated week, for example when a dispensing ends,
  # and a smooth term cannot follow that. Each week gets a random effect.
  if (time == "treated_week" && startsWith(terms[1L], "s(")) {
    data.table::set(
      data,
      j = "treated_week_level",
      value = factor(data$treated_week)
    )
    terms <- c(terms, "s(treated_week_level, bs = \"re\")")
  }
  terms <- terms[nzchar(terms)]
  # The namespace is the environment, so the formula holds no data.
  formula <- stats::as.formula(
    paste(response, "~", paste(c("1", terms), collapse = " + ")),
    env = topenv()
  )
  .tte_stop_on_single_level_confounders(
    data,
    formula,
    covariates,
    "trial",
    "Clone-censor-weight",
    paste("the model of", label)
  )
  # mgcv reports a fit that did not converge in a warning only: its element
  # `converged` is always TRUE.
  not_converged <- gettext("algorithm did not converge", domain = "R-mgcv")
  model <- tryCatch(
    withCallingHandlers(
      mgcv::bam(
        formula,
        data = data,
        family = stats::binomial(),
        discrete = any(startsWith(terms, "s(")),
        nthreads = data.table::getDTthreads()
      ),
      warning = function(w) {
        if (conditionMessage(w) == not_converged) {
          stop(not_converged, call. = FALSE)
        }
      }
    ),
    error = function(e) {
      stop(
        "Clone-censor-weight cannot fit the model of ",
        label,
        ".\n  formula: ",
        deparse1(formula),
        "\n  rows: ",
        nrow(data),
        ", with the event: ",
        sum(data[[response]]),
        "\n  the model reported: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )
  return(list(p = as.numeric(stats::fitted(model)), formula = formula))
}
