# The two baseline weight models hold a term for the enrollment period.
#
# `$s2_ipw()` fits the treatment model, and `s6_ipcw_pp()` fits the model for
# a deviation at time zero. Each takes the period term of
# `.tte_time_term(gam = FALSE)`, counted on the rows that the model fits.
#
# Each reference below is a `stats::glm()` call written out by hand. No
# reference calls a swereg helper.

skip_if_not_installed("data.table")
skip_if_not_installed("qs2")
skip_if_not_installed("withr")

# --- the hand-built panel -----------------------------------------------------

# `n` person-trials in `n_periods` enrollment periods from 1560, with two rows
# each. The arm depends on the confounders and on the period. `on_tx` differs
# from the arm in both rows of a person-trial that deviates at time zero.
.piw_panel <- function(n_periods, n = 900L, seed = 11L) {
  base <- withr::with_seed(seed, {
    k <- rep_len(seq_len(n_periods), n)
    x <- stats::rnorm(n)
    g <- sample(c("a", "b", "c"), n, replace = TRUE)
    lin <- 0.5 * x + 0.4 * (g == "b") + 0.5 * sin(k)
    exposed <- stats::runif(n) < stats::plogis(lin - 0.3)
    zero <- stats::runif(n) <
      stats::plogis(-1.5 + 0.6 * x + 0.5 * cos(k) + 0.3 * exposed)
    data.table::data.table(
      enrollment_person_trial_id = sprintf("t%04d", seq_len(n)),
      enrollment_period_id = 1559L + k,
      exposed = exposed,
      zero = zero,
      x = x,
      g = g
    )
  })
  d <- base[rep(seq_len(n), each = 2L)]
  d[, `:=`(
    tstart = rep(0:1, times = n),
    tstop = rep(1:2, times = n),
    on_tx = xor(exposed, zero),
    died = FALSE
  )]
  return(d)
}

.piw_design <- function() {
  return(TTEDesign$new(
    id_var = "enrollment_person_trial_id",
    person_id_var = "enrollment_person_trial_id",
    treatment_var = "exposed",
    time_treatment_var = "on_tx",
    outcome_vars = "died",
    confounder_vars = c("x", "g"),
    follow_up_time = 2L
  ))
}

.piw_trial <- function(d) {
  return(TTEEnrollment$new(data.table::copy(d), .piw_design()))
}

.piw_s4 <- function(d, ...) {
  trial <- .piw_trial(d)
  trial$s2_ipw()
  trial$s4_prepare_for_analysis(
    outcome = "died",
    follow_up = 2L,
    estimand = "pp",
    estimate_ipcw_pp_with_gam = FALSE,
    ...
  )
  return(trial)
}

# The stabilised weight of a probability `ps`, for the arm `a`.
.piw_weight <- function(a, ps) {
  p <- mean(a)
  return(ifelse(a, p / ps, (1 - p) / (1 - ps)))
}

# The larger absolute standardised mean difference of the period and of its
# square, centred on the unweighted mean period. `centre = 0` gives the square
# without a centre. The weighted variance has the reliability-weight denominator.
.piw_balance <- function(period, arm, w, centre = mean(period)) {
  smd <- function(v) {
    m <- s2 <- numeric(2)
    for (i in 1:2) {
      keep <- arm == (i == 2L)
      vi <- v[keep]
      wi <- w[keep]
      m[i] <- sum(wi * vi) / sum(wi)
      s2[i] <- sum(wi * (vi - m[i])^2) / (sum(wi) - sum(wi^2) / sum(wi))
    }
    return(abs(m[2] - m[1]) / sqrt(mean(s2)))
  }
  period <- as.numeric(period)
  return(max(smd(period), smd((period - centre)^2)))
}

# --- the panel of the constructor ---------------------------------------------

# Person-weeks for `TTEEnrollment$new(ratio = 1)`. Each period of 4 weeks has
# 40 initiators, and `n_comparators` gives the comparators that are eligible in
# it. Each person is eligible in one period only. The record ends at the last
# week, so a late period has fewer follow-up rows than an early one. The first
# `n_zero` persons of each arm and period change treatment at time zero.
.piw_enrolled <- function(n_comparators, n_zero = 0L) {
  periods <- length(n_comparators)
  # A width of 4 weeks starts a new period at `(index - 1) %% 4 == 0`.
  all_weeks <- cstime::dates_by_isoyearweek$isoyearweek
  first <- which(all_weeks >= "2020-01")[1]
  while ((first - 1L) %% 4L != 0L) {
    first <- first + 1L
  }
  weeks <- all_weeks[first + seq_len(4L * (periods + 3L)) - 1L]
  people <- data.table::rbindlist(lapply(seq_len(periods), function(k) {
    return(data.table::data.table(
      k = k,
      exposed = rep(c(TRUE, FALSE), c(40L, n_comparators[k])),
      zero = c(seq_len(40L), seq_len(n_comparators[k])) <= n_zero
    ))
  }))
  people[, id := sprintf("p%05d", .I)]
  people[, age := withr::with_seed(3L, stats::rnorm(.N, 50 + 3 * exposed, 8))]
  d <- people[rep(seq_len(.N), each = length(weeks))]
  d[, week := rep(seq_along(weeks), times = nrow(people))]
  d[, `:=`(
    isoyearweek = weeks[week],
    eligible = (week - 1L) %/% 4L + 1L == k,
    exposed = xor(exposed, zero & week > 4L * k) & week > 4L * (k - 1L),
    died = FALSE
  )]
  d[, c("k", "week", "zero") := NULL]
  design <- TTEDesign$new(
    person_id_var = "id",
    treatment_var = "exposed",
    time_treatment_var = "exposed",
    eligible_var = "eligible",
    observed_var = list(sentinel = "row_presence"),
    outcome_vars = "died",
    confounder_vars = "age",
    follow_up_time = 12L,
    period_width = 4L
  )
  return(TTEEnrollment$new(
    d,
    design,
    ratio = 1,
    seed = 4,
    extra_cols = "isoyearweek"
  ))
}

# Too few comparators in the later periods.
.piw_shortage <- c(60L, 60L, 40L, 34L, 28L, 22L, 16L, 10L)

# Run the real `.s1e_worker()` in this process, and return the trial it wrote.
# Only the function that names the output files is replaced.
.piw_s1e <- function(trial, reported = NULL, env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  threads <- data.table::getDTthreads()
  withr::defer(data.table::setDTthreads(threads))
  path <- swereg:::.s1d_panel_path(dir, "01", "skel.qs2")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  qs2::qs_save(trial, path)
  testthat::local_mocked_bindings(
    .batch_where_to_write_output = function(name) {
      return(file.path(dir, paste0("out_", name, ".qs2")))
    },
    .package = "swereg"
  )
  swereg:::.s1e_worker(
    enrollment_spec = list(
      enrollment_id = "01",
      design = trial$design,
      n_threads = 1L,
      reported_follow_up_time = reported
    ),
    spec = NULL,
    work_dir = dir,
    skel_basenames = "skel.qs2"
  )
  return(swereg::qs2_read(file.path(dir, "out_imp.qs2")))
}


# --- 1. the treatment model ---------------------------------------------------

test_that("s2_ipw equals a hand-written glm with the period term", {
  fits <- list(
    "1" = list(term = "", f = exposed ~ x + g),
    "3" = list(
      term = "factor(enrollment_period_id)",
      f = exposed ~ x + g + factor(enrollment_period_id)
    ),
    "4" = list(
      term = "splines::ns(enrollment_period_id, df = 3)",
      f = exposed ~ x + g + splines::ns(enrollment_period_id, df = 3)
    ),
    "9" = list(
      term = "splines::ns(enrollment_period_id, df = 3)",
      f = exposed ~ x + g + splines::ns(enrollment_period_id, df = 3)
    )
  )
  for (n_periods in names(fits)) {
    d <- .piw_panel(as.integer(n_periods))
    b <- d[tstart == 0L]
    ref <- stats::glm(fits[[n_periods]]$f, data = b, family = stats::binomial())
    b[, ref_ps := stats::fitted(ref)]
    b[, ref_ipw := .piw_weight(exposed, ref_ps)]

    trial <- .piw_trial(d)
    trial$s2_ipw()
    got <- merge(
      trial$data,
      b[, .(enrollment_person_trial_id, ref_ps, ref_ipw)],
      by = "enrollment_person_trial_id"
    )
    expect_identical(nrow(got), 1800L)
    expect_equal(got$ps, got$ref_ps, tolerance = 1e-10, info = n_periods)
    expect_equal(got$ipw, got$ref_ipw, tolerance = 1e-10, info = n_periods)
    expect_identical(trial$ps_fit$period_term, fits[[n_periods]]$term)
  }
})

test_that("a panel without the period column takes no period term", {
  d <- .piw_panel(9L)
  d[, enrollment_period_id := NULL]
  trial <- .piw_s4(d)
  ref <- stats::glm(
    exposed ~ x + g,
    data = d[tstart == 0L],
    family = stats::binomial()
  )
  data.table::setorder(trial$data, enrollment_person_trial_id, tstart)
  expect_equal(
    trial$data[tstart == 0L]$ps,
    unname(stats::fitted(ref))[!d[tstart == 0L]$zero],
    tolerance = 1e-10
  )
  expect_identical(trial$ps_fit$period_term, "")
  expect_false("enrollment_period_id" %in% names(trial$time_zero_deviation))
  expect_identical(
    deparse1(trial$ipcw_formulas[["the comparator arm"]]$time_zero$denominator),
    "deviation_time_zero ~ x + g"
  )
})

# `.piw_panel()` with the share `share` of its person-trials moved to one
# period: the first one, or the last.
.piw_crowded <- function(n_periods, boundary, share, n = 900L) {
  d <- .piw_panel(n_periods, n = n)
  moved <- d$enrollment_person_trial_id <= sprintf("t%04d", round(share * n))
  to <- if (boundary == "left") 1560L else 1559L + n_periods
  d[moved, enrollment_period_id := to]
  return(d)
}

test_that("one interior knot at a boundary keeps the spline and does not warn", {
  term <- "splines::ns(enrollment_period_id, df = 3)"
  for (boundary in c("left", "right")) {
    # Half of the person-trials in one period, so one tertile ties with the
    # boundary knot.
    d <- .piw_crowded(6L, boundary, share = 0.5)
    b <- d[tstart == 0L]
    expect_warning(
      ref <- stats::glm(
        exposed ~ x + g + splines::ns(enrollment_period_id, df = 3),
        data = b,
        family = stats::binomial()
      ),
      "shoving"
    )
    trial <- .piw_trial(d)
    expect_no_warning(trial$s2_ipw())
    expect_identical(trial$ps_fit$period_term, term)
    expect_equal(
      trial$data[tstart == 0L][order(enrollment_person_trial_id)]$ps,
      unname(stats::fitted(ref)),
      tolerance = 1e-10
    )

    ref <- suppressWarnings(stats::glm(
      zero ~ x + g + splines::ns(enrollment_period_id, df = 3),
      data = b,
      family = stats::binomial()
    ))
    tz <- b[, .(
      enrollment_person_trial_id,
      enrollment_period_id,
      x,
      g,
      deviation_time_zero = as.integer(zero)
    )]
    expect_no_warning(
      fit <- swereg:::.tte_ipcw_fit_time_zero(
        tz,
        "enrollment_person_trial_id",
        c("x", "g"),
        "the pooled cohort"
      )
    )
    expect_equal(
      fit$factor$ipcw_pp_time_zero,
      (1 - mean(b$zero)) / (1 - unname(stats::fitted(ref))),
      tolerance = 1e-10
    )
  }
})

test_that("a factor or a linear term replaces a spline that cannot be fitted", {
  as_factor <- "factor(enrollment_period_id)"
  as_linear <- "enrollment_period_id"
  terms <- list(
    "4" = as_factor,
    "9" = as_factor,
    "10" = as_linear,
    "30" = as_linear
  )
  rhs <- list(
    "4" = ~ x + g + factor(enrollment_period_id),
    "9" = ~ x + g + factor(enrollment_period_id),
    "10" = ~ x + g + enrollment_period_id,
    "30" = ~ x + g + enrollment_period_id
  )
  for (n_periods in names(terms)) {
    for (boundary in c("left", "right")) {
      case <- paste(n_periods, boundary)
      d <- .piw_crowded(as.integer(n_periods), boundary, share = 0.8, n = 6000L)
      b <- d[tstart == 0L]
      expect_identical(
        data.table::uniqueN(b$enrollment_period_id),
        as.integer(n_periods)
      )
      # The spline stops in the pooled data and in each arm.
      for (arm in list(c(TRUE, FALSE), TRUE, FALSE)) {
        expect_error(
          splines::ns(b[exposed %in% arm]$enrollment_period_id, df = 3),
          paste("all interior knots match", boundary, "boundary knot")
        )
      }

      trial <- NULL
      expect_no_error(trial <- .piw_s4(d))
      if (is.null(trial)) {
        next
      }
      expect_identical(
        trial$ps_fit$period_term,
        terms[[n_periods]],
        info = case
      )
      ref <- stats::glm(
        stats::update(rhs[[n_periods]], exposed ~ .),
        data = b,
        family = stats::binomial()
      )
      b[, ref_ps := stats::fitted(ref)]
      b[, ref_ipw := .piw_weight(exposed, ref_ps)]
      for (arm in c(TRUE, FALSE)) {
        part <- b[exposed == arm]
        ref <- stats::glm(
          stats::update(rhs[[n_periods]], zero ~ .),
          data = part,
          family = stats::binomial()
        )
        b[
          exposed == arm,
          ref_factor := (1 - mean(part$zero)) / (1 - stats::fitted(ref))
        ]
      }
      for (record in trial$ipcw_formulas) {
        expect_identical(
          deparse1(record$time_zero$denominator),
          paste("deviation_time_zero ~ x + g +", terms[[n_periods]]),
          info = case
        )
      }
      got <- merge(
        trial$data,
        b[, .(enrollment_person_trial_id, ref_ps, ref_ipw, ref_factor)],
        by = "enrollment_person_trial_id"
      )
      expect_identical(nrow(got), 2L * sum(!b$zero))
      expect_equal(got$ps, got$ref_ps, tolerance = 1e-10, info = case)
      expect_equal(got$ipw, got$ref_ipw, tolerance = 1e-10, info = case)
      expect_equal(
        got$ipcw_pp_time_zero,
        got$ref_factor,
        tolerance = 1e-10,
        info = case
      )
    }
  }
})


# --- 2. the time-zero model ---------------------------------------------------

test_that("the time-zero factor equals a hand-written glm with the period term", {
  fits <- list(
    "1" = zero ~ x + g,
    "3" = zero ~ x + g + factor(enrollment_period_id),
    "9" = zero ~ x + g + splines::ns(enrollment_period_id, df = 3)
  )
  for (n_periods in names(fits)) {
    d <- .piw_panel(as.integer(n_periods))
    for (by_arm in c(TRUE, FALSE)) {
      b <- d[tstart == 0L]
      b[, stratum := if (by_arm) as.character(exposed) else "all"]
      for (s in unique(b$stratum)) {
        part <- b[stratum == s]
        ref <- stats::glm(
          fits[[n_periods]],
          data = part,
          family = stats::binomial()
        )
        b[
          stratum == s,
          ref_factor := (1 - mean(part$zero)) / (1 - stats::fitted(ref))
        ]
      }
      trial <- .piw_s4(d, estimate_ipcw_pp_separately_by_treatment = by_arm)
      got <- merge(
        trial$data,
        b[, .(enrollment_person_trial_id, zero_ref = zero, ref_factor)],
        by = "enrollment_person_trial_id"
      )
      # The panel keeps both rows of each person-trial that passed time zero.
      expect_identical(nrow(got), 2L * sum(!b$zero))
      expect_false(any(got$zero_ref))
      expect_equal(
        got$ipcw_pp_time_zero,
        got$ref_factor,
        tolerance = 1e-10,
        info = paste(n_periods, by_arm)
      )
    }
  }
})

test_that("the constructor route gives both models the period term", {
  trial <- .piw_enrolled(.piw_shortage, n_zero = 5L)
  trial$s2_ipw()
  trial$s4_prepare_for_analysis(
    outcome = "died",
    follow_up = 12L,
    estimand = "pp",
    estimate_ipcw_pp_with_gam = FALSE
  )
  term <- "splines::ns(enrollment_period_id, df = 3)"
  expect_identical(trial$ps_fit$period_term, term)
  expect_gt(sum(trial$time_zero_deviation$deviation_time_zero), 0L)
  expect_length(trial$ipcw_formulas, 2L)
  for (arm in names(trial$ipcw_formulas)) {
    record <- trial$ipcw_formulas[[arm]]$time_zero
    expect_identical(
      deparse1(record$denominator),
      paste("deviation_time_zero ~ age +", term)
    )
    # The numerator stays marginal.
    expect_identical(deparse1(record$numerator), "deviation_time_zero ~ 1")
  }
})


# --- 3. the count of periods --------------------------------------------------

test_that("the count of periods leaves out the rows that glm() drops", {
  d <- .piw_panel(4L)
  # Every person-trial of the last period lacks a confounder, so `glm()` fits
  # three periods. Four periods would give a spline.
  d[enrollment_period_id == 1563L, x := NA_real_]
  b <- d[tstart == 0L]
  ref <- stats::glm(
    exposed ~ x + g + factor(enrollment_period_id),
    data = b,
    family = stats::binomial()
  )
  expect_identical(stats::nobs(ref), 675L)

  trial <- .piw_trial(d)
  suppressMessages(trial$s2_ipw())
  expect_identical(trial$ps_fit$period_term, "factor(enrollment_period_id)")
  expect_identical(trial$ps_fit$n_fit, 675L)
  expect_identical(trial$ps_fit$n_dropped_na_snapshot, 225L)
  got <- trial$data[tstart == 0L][order(enrollment_person_trial_id)]
  expect_equal(
    got[!is.na(x)]$ps,
    unname(stats::fitted(ref)),
    tolerance = 1e-10
  )
  expect_true(all(is.na(got[is.na(x)]$ps)))
  expect_true(all(is.na(got[is.na(x)]$ipw)))

  # The time-zero model counts the same way. It then stops, because a missing
  # probability gives no weight, and its error holds the formula.
  tz <- b[, .(
    enrollment_person_trial_id,
    enrollment_period_id,
    x,
    g,
    deviation_time_zero = as.integer(zero)
  )]
  msg <- tryCatch(
    {
      swereg:::.tte_ipcw_fit_time_zero(
        tz,
        "enrollment_person_trial_id",
        c("x", "g"),
        "the pooled cohort"
      )
      "no error"
    },
    error = conditionMessage
  )
  expect_match(
    msg,
    "deviation_time_zero ~ x + g + factor(enrollment_period_id)\n",
    fixed = TRUE
  )
  expect_match(msg, "missing: 225, equal to 1: 0", fixed = TRUE)
})

# A copy of `d` in which `lacks` marks the person-trials without a confounder.
.piw_lacking <- function(d, lacks) {
  d <- data.table::copy(d)
  d[enrollment_person_trial_id %in% lacks, x := NA_real_]
  return(d)
}

# The probabilities that `.tte_ipcw_fit_time_zero()` predicts for the pooled
# person-trials of `d`, and its error. A missing confounder stops the function
# after the prediction, so the probabilities are read at that step.
.piw_time_zero_p <- function(d) {
  seen <- new.env(parent = emptyenv())
  predict_real <- swereg:::.tte_baseline_predict
  testthat::local_mocked_bindings(
    .tte_baseline_predict = function(...) {
      seen$p <- predict_real(...)
      return(seen$p)
    },
    .package = "swereg"
  )
  tz <- d[
    tstart == 0L,
    .(
      enrollment_person_trial_id,
      enrollment_period_id,
      x,
      g,
      deviation_time_zero = as.integer(zero)
    )
  ]
  msg <- tryCatch(
    {
      swereg:::.tte_ipcw_fit_time_zero(
        tz,
        "enrollment_person_trial_id",
        c("x", "g"),
        "the pooled cohort"
      )
      "no error"
    },
    error = conditionMessage
  )
  return(list(p = seen$p, msg = msg))
}

test_that("rows without a confounder do not stop the fit of the spline", {
  # Four periods with 100 complete person-trials each, and 900 more in the
  # first period that lack a confounder. `ns()` stops on the 1,300.
  d <- .piw_panel(4L, n = 1300L)
  d[enrollment_person_trial_id > "t0400", enrollment_period_id := 1560L]
  d <- .piw_lacking(d, sprintf("t%04d", 401:1300))
  b <- d[tstart == 0L]
  full <- b[!is.na(x)]
  expect_identical(full[, .N, keyby = enrollment_period_id]$N, rep(100L, 4L))
  expect_error(
    splines::ns(b$enrollment_period_id, df = 3),
    "all interior knots match left boundary knot"
  )

  trial <- .piw_trial(d)
  expect_no_error(suppressMessages(trial$s2_ipw()))
  ref <- stats::glm(
    exposed ~ x + g + splines::ns(enrollment_period_id, df = 3),
    data = full,
    family = stats::binomial()
  )
  expect_identical(
    as.list(trial$ps_fit)[c("n_fit", "n_dropped_na_snapshot", "period_term")],
    list(
      n_fit = 400L,
      n_dropped_na_snapshot = 900L,
      period_term = "splines::ns(enrollment_period_id, df = 3)"
    )
  )
  got <- trial$data[tstart == 0L]
  data.table::setorderv(got, "enrollment_person_trial_id")
  expect_equal(
    got$ps,
    c(unname(stats::fitted(ref)), rep(NA_real_, 900L)),
    tolerance = 1e-10
  )

  ref <- stats::glm(
    zero ~ x + g + splines::ns(enrollment_period_id, df = 3),
    data = full,
    family = stats::binomial()
  )
  got <- .piw_time_zero_p(d)
  expect_match(
    got$msg,
    "splines::ns(enrollment_period_id, df = 3)\n",
    fixed = TRUE
  )
  expect_match(got$msg, "missing: 900, equal to 1: 0", fixed = TRUE)
  expect_equal(
    got$p,
    c(unname(stats::fitted(ref)), rep(NA_real_, 900L)),
    tolerance = 1e-10
  )
})

test_that("rows without a confounder do not move the knots of the spline", {
  # Four in five person-trials of the first two periods lack a confounder. Six
  # periods stay, and `ns()` fits all rows and the complete rows.
  d <- .piw_panel(6L)
  first <- d[
    tstart == 0L & enrollment_period_id <= 1561L,
    enrollment_person_trial_id
  ]
  d <- .piw_lacking(d, first[seq_along(first) %% 5L != 0L])
  b <- d[tstart == 0L]
  full <- b[!is.na(x)]
  expect_identical(data.table::uniqueN(full$enrollment_period_id), 6L)
  # On all rows, `glm()` places the knots first and then drops the rows that
  # lack `x`.
  fits <- list(
    exposed = exposed ~ x + g + splines::ns(enrollment_period_id, df = 3),
    zero = zero ~ x + g + splines::ns(enrollment_period_id, df = 3)
  )
  ref <- lapply(fits, function(f) {
    return(list(
      full = unname(stats::fitted(
        stats::glm(f, data = full, family = stats::binomial())
      )),
      all_rows = unname(stats::fitted(
        stats::glm(f, data = b, family = stats::binomial())
      ))
    ))
  })
  trial <- .piw_trial(d)
  expect_no_error(suppressMessages(trial$s2_ipw()))
  got <- trial$data[tstart == 0L]
  data.table::setorderv(got, "enrollment_person_trial_id")
  got <- list(exposed = got$ps, zero = .piw_time_zero_p(d)$p)
  for (model in names(fits)) {
    p <- got[[model]]
    expect_identical(is.na(p), is.na(b$x), info = model)
    expect_equal(
      p[!is.na(b$x)],
      ref[[model]]$full,
      tolerance = 1e-10,
      info = model
    )
    expect_gt(max(abs(p[!is.na(b$x)] - ref[[model]]$all_rows)), 1e-4)
  }
})

test_that("a period in which no arm is known gets no probability", {
  d <- .piw_panel(4L)
  # The confounders of the last period are present, and its arm is missing.
  # `glm()` drops the period, so the factor has no level for it.
  d[enrollment_period_id == 1563L, exposed := NA]
  b <- d[tstart == 0L]
  ref <- stats::glm(
    exposed ~ x + g + factor(enrollment_period_id),
    data = b,
    family = stats::binomial()
  )
  trial <- .piw_trial(d)
  expect_no_error(suppressMessages(trial$s2_ipw()))
  got <- trial$data[tstart == 0L][order(enrollment_person_trial_id)]
  expect_equal(
    got[enrollment_period_id != 1563L]$ps,
    unname(stats::fitted(ref)),
    tolerance = 1e-10
  )
  expect_true(all(is.na(got[enrollment_period_id == 1563L]$ps)))
})


# --- 4. the balance of the period ---------------------------------------------

test_that("the weights balance the period when comparators are short", {
  trial <- .piw_enrolled(.piw_shortage)
  b <- trial$data[tstart == 0L]
  expect_identical(
    b[exposed == FALSE, .N, keyby = enrollment_period_id]$N,
    pmin(.piw_shortage, 40L)
  )
  # The weights of a model without the period leave the imbalance.
  no_period <- stats::glm(
    exposed ~ .tte_entry__age,
    data = b,
    family = stats::binomial()
  )
  w <- .piw_weight(b$exposed, stats::fitted(no_period))
  expect_gt(.piw_balance(b$enrollment_period_id, b$exposed, w), 0.10)

  balance <- .piw_s1e(trial)$period_balance
  expect_gt(balance$unweighted, 0.10)
  expect_lt(balance$ipw, 0.05)
  expect_lt(balance$ipw_trunc, 0.05)
})

test_that("a full comparator draw balances the period exactly", {
  trial <- .piw_s1e(.piw_enrolled(rep(60L, 8L)))
  expect_equal(trial$period_balance$unweighted, 0, tolerance = 1e-10)
})

test_that("period_balance reads the final weights on both s1 paths", {
  trial <- .piw_enrolled(.piw_shortage)
  expect_null(trial$period_balance)
  for (reported in list(NULL, 4L)) {
    out <- .piw_s1e(trial, reported = reported)
    b <- out$data[tstart == 0L]
    balance_of <- function(w) {
      return(.piw_balance(b$enrollment_period_id, b$exposed, w))
    }
    expect_s3_class(out$period_balance, "data.table")
    expect_equal(
      as.list(out$period_balance),
      list(
        unweighted = balance_of(rep(1, nrow(b))),
        ipw = balance_of(b$ipw),
        ipw_trunc = balance_of(b$ipw_trunc)
      ),
      tolerance = 1e-10
    )
    # The bounds of every row, which `$s3_truncate_weights()` uses.
    q <- stats::quantile(out$data$ipw, c(0.01, 0.99))
    all_rows <- balance_of(pmin(pmax(b$ipw, q[1]), q[2]))
    differs <- abs(all_rows - out$period_balance$ipw_trunc) > 1e-6
    # With the feasibility horizon the last truncation moves the bounds, so a
    # balance computed before it is another number.
    expect_identical(differs, !is.null(reported))
  }
})

# A trial with `n` person-trials of each arm in each period of `intervention`
# and `comparator`, and weights of 1.
.piw_balance_trial <- function(intervention, comparator, n = 50L) {
  period <- 1560L + rep(c(intervention, comparator), each = n)
  d <- data.table::data.table(
    enrollment_person_trial_id = sprintf("t%04d", seq_along(period)),
    enrollment_period_id = period,
    exposed = rep(
      c(TRUE, FALSE),
      n * c(length(intervention), length(comparator))
    ),
    on_tx = FALSE,
    tstart = 0L,
    tstop = 1L,
    died = FALSE,
    x = 0,
    g = "a",
    ipw = 1,
    ipw_trunc = 1
  )
  return(.piw_trial(d))
}

test_that("period_balance shows a different spread around the same mean", {
  # Both arms have the mean period 1564. The intervention arm holds the outer
  # periods, and the comparator arm the inner ones.
  trial <- .piw_balance_trial(c(1L, 2L, 6L, 7L), c(3L, 4L, 4L, 5L))
  b <- trial$data
  w <- rep(1, nrow(b))
  expect_identical(
    b[, mean(enrollment_period_id), by = exposed]$V1,
    c(1564, 1564)
  )
  # The square without a centre does not show the difference.
  expect_lt(
    .piw_balance(b$enrollment_period_id, b$exposed, w, centre = 0),
    0.01
  )
  got <- swereg:::.tte_period_balance(trial)
  expect_gt(got$unweighted, 1)
  expect_equal(
    unlist(got, use.names = FALSE),
    rep(.piw_balance(b$enrollment_period_id, b$exposed, w), 3L),
    tolerance = 1e-10
  )
})

test_that("period_balance is defined for one and for two periods", {
  # Two periods of equal size give a constant centred square, which MUST NOT
  # turn the balance into NA or into a ratio of rounding errors.
  trial <- .piw_balance_trial(c(1L, 1L, 1L, 2L), c(1L, 2L, 2L, 2L))
  trial$data[, `:=`(ipw = 1 + seq_len(.N) / 700, ipw_trunc = 1.1)]
  b <- trial$data
  p <- as.numeric(b$enrollment_period_id)
  one <- function(w) {
    m <- v <- numeric(2)
    for (i in 1:2) {
      keep <- b$exposed == (i == 2L)
      m[i] <- sum(w[keep] * p[keep]) / sum(w[keep])
      v[i] <- sum(w[keep] * (p[keep] - m[i])^2) /
        (sum(w[keep]) - sum(w[keep]^2) / sum(w[keep]))
    }
    return(abs(m[2] - m[1]) / sqrt(mean(v)))
  }
  expect_equal(
    as.list(swereg:::.tte_period_balance(trial)),
    list(
      unweighted = one(rep(1, nrow(b))),
      ipw = one(b$ipw),
      ipw_trunc = one(b$ipw_trunc)
    ),
    tolerance = 1e-10
  )

  trial <- .piw_balance_trial(3L, 3L)
  trial$data[, ipw := 1 + seq_len(.N) / 700]
  expect_identical(swereg:::.tte_period_balance(trial)$ipw, 0)

  # Each arm in its own period: no spread inside an arm, so no value.
  trial <- .piw_balance_trial(3L, 4L)
  trial$data[, ipw := 1 + seq_len(.N) / 700]
  expect_identical(swereg:::.tte_period_balance(trial)$ipw, NA_real_)
})


# --- 4b. the names of the confounders -------------------------------------------

# Names that `R/` uses for a local variable near a `data.table` call of the two
# baseline models or of `$period_balance`. `data.table` reads a name inside `[`
# as a column first, so each could select wrong rows.
.piw_local_names <- c(
  ".tte_rows",
  "arm",
  "at_risk",
  "base",
  "baseline",
  "bounds",
  "clip",
  "col",
  "cols",
  "conf",
  "confounder_vars",
  "data",
  "design",
  "entry",
  "entry_cols",
  "fit",
  "fit_cols",
  "fit_dt",
  "fit_rows",
  "id_var",
  "idx",
  "keep",
  "keep_cols",
  "label",
  "model_formula",
  "n",
  "names",
  "new_col",
  "num",
  "offset",
  "p",
  "p_intervention",
  "period",
  "ps_model",
  "rows",
  "self",
  "start",
  "strata",
  "stratum",
  "subset",
  "treated",
  "treatment_var",
  "trial",
  "tstart_var",
  "tz",
  "tz_all",
  "use_entry",
  "used",
  "vars",
  "w",
  "weights",
  "x"
)

# `.piw_panel()` with the confounders `conf_a`, `conf_g` and one named `name`,
# which holds the values of `value`. The first 90 person-trials lack `conf_a`
# when `lacking` is TRUE.
.piw_named <- function(name, type, lacking) {
  d <- .piw_panel(6L)
  data.table::setnames(d, c("x", "g"), c("conf_a", "conf_g"))
  value <- withr::with_seed(8L, sample.int(50L, 900L, replace = TRUE))
  if (type == "logical") {
    value <- value > 20L
  }
  data.table::set(d, j = name, value = rep(value, each = 2L))
  if (lacking) {
    data.table::set(d, i = 1:180, j = "conf_a", value = NA_real_)
  }
  design <- TTEDesign$new(
    id_var = "enrollment_person_trial_id",
    person_id_var = "enrollment_person_trial_id",
    treatment_var = "exposed",
    time_treatment_var = "on_tx",
    outcome_vars = "died",
    confounder_vars = c("conf_a", "conf_g", name),
    follow_up_time = 2L
  )
  return(TTEEnrollment$new(d, design))
}

# The text of an error, or the value of `expr`.
.piw_try <- function(expr) {
  return(tryCatch(
    suppressMessages(expr),
    error = function(e) paste("error:", conditionMessage(e))
  ))
}

test_that("the name of a confounder changes no treatment weight and no balance", {
  result <- function(name, type, lacking) {
    return(.piw_try({
      trial <- .piw_named(name, type, lacking)
      trial$s2_ipw()
      trial$s3_truncate_weights(weight_cols = "ipw")
      c(
        trial$data[["ps"]],
        trial$data[["ipw"]],
        trial$data[["ipw_trunc"]],
        unlist(swereg:::.tte_period_balance(trial), use.names = FALSE)
      )
    }))
  }
  for (type in c("numeric", "logical")) {
    for (lacking in c(FALSE, TRUE)) {
      neutral <- result("neutral", type, lacking)
      expect_type(neutral, "double")
      expect_identical(sum(is.na(neutral)), if (lacking) 540L else 0L)
      for (name in .piw_local_names) {
        expect_equal(
          result(name, type, lacking),
          neutral,
          tolerance = 1e-10,
          info = paste(name, type, lacking)
        )
      }
    }
  }
})

test_that("the name of a confounder changes no time-zero factor", {
  # The time-zero model on its own, with every name.
  alone <- function(name, type) {
    return(.piw_try({
      tz <- .piw_named(name, type, lacking = FALSE)$data[tstart == 0L]
      data.table::set(
        tz,
        j = "deviation_time_zero",
        value = as.integer(tz[["zero"]])
      )
      swereg:::.tte_ipcw_fit_time_zero(
        tz,
        "enrollment_person_trial_id",
        c("conf_a", "conf_g", name),
        "the pooled cohort"
      )$factor[["ipcw_pp_time_zero"]]
    }))
  }
  # The public route, by arm.
  route <- function(name, type) {
    return(.piw_try({
      trial <- .piw_named(name, type, lacking = FALSE)
      trial$s2_ipw()
      trial$s4_prepare_for_analysis(
        outcome = "died",
        follow_up = 2L,
        estimand = "pp",
        estimate_ipcw_pp_with_gam = FALSE
      )
      trial$data[["ipcw_pp_time_zero"]]
    }))
  }
  # Code outside the two baseline models stops on these three names.
  not_on_route <- c("design", "treatment_var", "tstart_var")
  for (type in c("numeric", "logical")) {
    neutral <- list(
      alone = alone("neutral", type),
      route = route("neutral", type)
    )
    expect_length(neutral$alone, 900L)
    expect_type(neutral$route, "double")
    for (name in .piw_local_names) {
      expect_equal(
        alone(name, type),
        neutral$alone,
        tolerance = 1e-10,
        info = paste(name, type)
      )
      if (!name %in% not_on_route) {
        expect_equal(
          route(name, type),
          neutral$route,
          tolerance = 1e-10,
          info = paste(name, type)
        )
      }
    }
  }
})


# --- 4c. other panels ------------------------------------------------------------

test_that("a factor or character period enters as a factor", {
  for (n_periods in c(3L, 6L, 12L)) {
    d <- .piw_panel(n_periods)
    b <- d[tstart == 0L]
    ref <- stats::glm(
      exposed ~ x + g + factor(enrollment_period_id),
      data = b,
      family = stats::binomial()
    )
    for (as_type in list(as.character, factor)) {
      other <- data.table::copy(d)
      data.table::set(
        other,
        j = "enrollment_period_id",
        value = as_type(d$enrollment_period_id)
      )
      trial <- NULL
      expect_no_error(trial <- .piw_s4(other))
      if (is.null(trial)) {
        next
      }
      expect_identical(
        trial$ps_fit$period_term,
        "factor(enrollment_period_id)"
      )
      got <- merge(
        trial$data[tstart == 0L],
        b[, .(enrollment_person_trial_id, ref = unname(stats::fitted(ref)))],
        by = "enrollment_person_trial_id"
      )
      expect_equal(got$ps, got$ref, tolerance = 1e-10)
      trial$s3_truncate_weights(weight_cols = "ipw")
      expect_null(swereg:::.tte_period_balance(trial))
    }
  }
})

test_that("a design without a confounder fits the period alone", {
  refs <- list(
    "1" = exposed ~ 1,
    "6" = exposed ~ splines::ns(enrollment_period_id, df = 3)
  )
  for (n_periods in names(refs)) {
    d <- .piw_panel(as.integer(n_periods))
    design <- .piw_design()
    design$confounder_vars <- character(0)
    trial <- TTEEnrollment$new(data.table::copy(d), design)
    expect_no_error(trial$s2_ipw())
    ref <- stats::glm(
      refs[[n_periods]],
      data = d[tstart == 0L],
      family = stats::binomial()
    )
    expect_equal(
      trial$data[tstart == 0L][["ps"]],
      unname(stats::fitted(ref)),
      tolerance = 1e-10
    )
  }
})

test_that("a panel whose periods are all missing takes no period term", {
  d <- .piw_panel(6L)
  d[, enrollment_period_id := NA_integer_]
  trial <- .piw_trial(d)
  expect_no_error(trial$s2_ipw())
  ref <- stats::glm(
    exposed ~ x + g,
    data = d[tstart == 0L],
    family = stats::binomial()
  )
  expect_identical(trial$ps_fit$period_term, "")
  expect_equal(
    trial$data[tstart == 0L][order(enrollment_person_trial_id)]$ps,
    unname(stats::fitted(ref)),
    tolerance = 1e-10
  )
})

test_that("a panel without one complete person-trial stops with the reason", {
  d <- .piw_panel(6L)
  d[, x := NA_real_]
  d[, g := NULL]
  design <- .piw_design()
  design$confounder_vars <- "x"
  trial <- TTEEnrollment$new(d, design)
  msg <- .piw_try(trial$s2_ipw())
  expect_match(
    msg,
    "no person-trial has a value in every variable",
    fixed = TRUE
  )
})

test_that("period_balance leaves out weights of 0 and weights that are not finite", {
  trial <- .piw_balance_trial(c(1L, 2L, 3L, 4L), c(1L, 1L, 2L, 3L))
  n <- nrow(trial$data)
  half <- rep(c(0, 1), length.out = n)
  trial$data[, `:=`(
    ipw = half,
    ipw_trunc = data.table::fifelse(half == 0, Inf, 1)
  )]
  b <- trial$data
  period <- b$enrollment_period_id
  # Alternate person-trials leave, so the periods of each arm stay the same.
  centre <- mean(period)
  want <- .piw_balance(
    period[half > 0],
    b$exposed[half > 0],
    half[half > 0],
    centre = centre
  )
  got <- NULL
  expect_no_error(got <- swereg:::.tte_period_balance(trial))
  expect_equal(got$ipw, want, tolerance = 1e-10)
  expect_equal(got$ipw_trunc, want, tolerance = 1e-10)

  trial$data[, `:=`(ipw = 0, ipw_trunc = 1)]
  expect_identical(swereg:::.tte_period_balance(trial)$ipw, NA_real_)
  # One arm without a weight has no difference.
  trial$data[, ipw := as.numeric(exposed)]
  expect_identical(swereg:::.tte_period_balance(trial)$ipw, NA_real_)
})


# --- 5. the warning of the time-zero model ------------------------------------

test_that("the time-zero model warns with the arm and the period", {
  d <- .piw_panel(3L)
  d[exposed == FALSE & enrollment_period_id == 1561L, on_tx := TRUE]
  part <- d[tstart == 0L & exposed == FALSE]
  ref <- stats::glm(
    xor(exposed, on_tx) ~ x + g + factor(enrollment_period_id),
    data = part,
    family = stats::binomial()
  )
  n_near <- sum(stats::fitted(ref) > 1 - 1e-8)
  expect_gt(n_near, 0L)
  warned <- testthat::capture_warnings(trial <- .piw_s4(d))
  warned <- grep("time-zero deviation model", warned, value = TRUE)
  expect_length(warned, 1L)
  expect_match(warned, "model for the comparator arm fits", fixed = TRUE)
  expect_match(warned, "enrollment_period_id: 1561. ", fixed = TRUE)
  expect_match(
    warned,
    sprintf("for %d of %d person-trials", n_near, nrow(part)),
    fixed = TRUE
  )
  expect_match(
    warned,
    "Of these person-trials, 0 did not deviate",
    fixed = TRUE
  )
})

test_that("the time-zero model does not warn without separation", {
  warned <- testthat::capture_warnings(.piw_s4(.piw_panel(3L)))
  expect_false(any(grepl("time-zero deviation model", warned)))
})


# --- 6. the schema ------------------------------------------------------------

test_that("a stored panel of schema 8 is refused", {
  path <- file.path(withr::local_tempdir(), "enrollment_schema8.qs2")
  trial <- .piw_trial(.piw_panel(3L))
  qs2::qs_save(trial, path)
  expect_s3_class(swereg::qs2_read(path), "TTEEnrollment")

  assign(".schema_version", 8L, envir = trial$.__enclos_env__$private)
  qs2::qs_save(trial, path)
  msg <- tryCatch(
    {
      swereg::qs2_read(path)
      "no error"
    },
    error = conditionMessage
  )
  expect_match(
    msg,
    "TTEEnrollment at schema version 8, and this swereg requires version 11",
    fixed = TRUE
  )
  expect_match(
    msg,
    "Rebuild the plan with s0 and re-run s1, then s2 and s3.",
    fixed = TRUE
  )
})


# --- 7. the templates ---------------------------------------------------------

test_that("the SAP and the methods text name the trial index in both models", {
  read <- function(name) {
    return(swereg:::.doc_template(tools::file_path_sans_ext(name))$text)
  }
  for (name in c("sap.md", "methods.md")) {
    expect_match(
      read(name),
      "logistic regression of the assigned arm on [^.]* and the trial index, which represent(s|ed) calendar time"
    )
    expect_match(
      read(name),
      "The model for deviation at time zero (is|was) a logistic regression on [^.]* and the trial index\\."
    )
    expect_no_match(read(name), "not included in the treatment model")
  }
})
