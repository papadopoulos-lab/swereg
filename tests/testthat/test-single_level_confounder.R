# A character or factor confounder with fewer than 2 levels on the rows a
# weight model uses stops before the fit. The error names the enrollment, the
# model and each such confounder. smrd#94 is the propensity case: `glm()`
# stopped with "contrasts can be applied only to factors with 2 or more
# levels", which names nothing.

skip_if_not_installed("data.table")

# 240 person-trials, half in each arm, with up to 12 weekly rows. Deviation,
# loss and the outcome are random. `grp` has two levels in both arms and does
# not change over follow-up. The identifiers have the shape the s1 worker
# writes: `<enrollment_id>.<person>.<enrollment_period_id>`.
.slc_panel <- function(n = 240L, k = 12L, seed = 11L) {
  set.seed(seed)
  out <- vector("list", n)
  for (i in seq_len(n)) {
    arm <- i <= n / 2
    on_tx <- rep(arm, k)
    dev_at <- which(stats::runif(k) < 0.06)[1]
    if (!is.na(dev_at)) {
      on_tx[dev_at:k] <- !arm
    }
    d <- data.table::data.table(
      enrollment_person_trial_id = sprintf("07.%d.3", i),
      tstart = 0:(k - 1L),
      tstop = 1:k,
      exposed = arm,
      on_tx = on_tx,
      died = stats::runif(k) < 0.01,
      x = stats::rnorm(1),
      grp = if (i %% 2L == 0L) "a" else "b"
    )
    lost_at <- which(stats::runif(k) < 0.04)[1]
    if (!is.na(lost_at)) {
      d <- d[seq_len(lost_at)]
    }
    out[[i]] <- d
  }
  return(data.table::rbindlist(out))
}

.slc_trial <- function(d, confounder_vars = c("x", "grp")) {
  design <- TTEDesign$new(
    id_var = "enrollment_person_trial_id",
    person_id_var = "enrollment_person_trial_id",
    treatment_var = "exposed",
    time_treatment_var = "on_tx",
    outcome_vars = "died",
    confounder_vars = confounder_vars,
    follow_up_time = 12L
  )
  return(TTEEnrollment$new(data.table::copy(d), design))
}

# The message of the error that `expr` stops with, or `NA`.
.slc_error <- function(expr) {
  return(tryCatch(
    {
      suppressMessages(suppressWarnings(expr))
      NA_character_
    },
    error = conditionMessage
  ))
}

.slc_s2_error <- function(d, ...) {
  return(.slc_error(.slc_trial(d, ...)$s2_ipw()))
}

.slc_s4 <- function(d, gam = FALSE, ...) {
  trial <- .slc_trial(d, ...)
  trial$s2_ipw()
  trial$s4_prepare_for_analysis(
    outcome = "died",
    follow_up = 12L,
    estimand = "pp",
    estimate_ipcw_pp_with_gam = gam
  )
  return(trial)
}

test_that("the propensity model names a one-level character confounder (smrd#94)", {
  d <- .slc_panel()
  d[, grp := "a"]
  msg <- .slc_s2_error(d)
  expect_match(msg, "s2_ipw() cannot fit the propensity model", fixed = TRUE)
  expect_match(msg, "enrollment: '07'", fixed = TRUE)
  expect_match(msg, "grp: only the level \"a\"", fixed = TRUE)
})

test_that("a level that only rows with an NA hold does not count", {
  d <- .slc_panel()
  # Every person-trial with level "b" lacks `x`, so the fit drops them all.
  d[grp == "b", x := NA_real_]
  msg <- .slc_s2_error(d)
  expect_match(msg, "grp: only the level \"a\"", fixed = TRUE)
  expect_match(msg, "rows used: 120 of 240", fixed = TRUE)
})

test_that("a level that a factor only declares does not count", {
  d <- .slc_panel()
  # A full-length value, because data.table coerces a scalar to character.
  d[, grp := factor(rep("a", .N), levels = c("a", "b"))]
  expect_identical(levels(d$grp), c("a", "b"))
  expect_match(.slc_s2_error(d), "grp: only the level \"a\"", fixed = TRUE)
})

test_that("the error names each one-level confounder and no other", {
  d <- .slc_panel()
  d[, `:=`(region = "north", sex = factor("f"))]
  msg <- .slc_s2_error(d, confounder_vars = c("x", "grp", "region", "sex"))
  expect_match(msg, "region: only the level \"north\"", fixed = TRUE)
  expect_match(msg, "sex: only the level \"f\"", fixed = TRUE)
  expect_no_match(msg, "\n  grp:", fixed = TRUE)
  expect_no_match(msg, "\n  x:", fixed = TRUE)
})

test_that("a constant logical or numeric confounder does not stop any model", {
  vars <- c("x", "grp", "flag", "score")
  d <- .slc_panel()
  # The rows of the censoring models, from a run without the constants.
  probe <- suppressWarnings(.slc_s4(d))
  d[, `:=`(flag = FALSE, score = 3)]

  # The propensity model. `NA` means that the call did not stop.
  trial <- .slc_trial(d, confounder_vars = vars)
  expect_identical(.slc_error(trial$s2_ipw()), NA_character_)
  expect_identical(trial$ps_fit$n_fit, 240L)

  # Each censoring model on its own, so a stop in one hides no other.
  rows <- probe$data[exposed == TRUE & event == 0L]
  rows[, `:=`(flag = FALSE, score = 3)]
  zero <- data.table::copy(probe$time_zero_deviation[exposed == TRUE])
  zero[, `:=`(flag = FALSE, score = 3)]
  arm <- "the intervention arm"
  id <- "enrollment_person_trial_id"
  fit_cause <- function(data, cause) {
    return(swereg:::.tte_ipcw_fit_cause(
      data,
      paste0("censor_", cause),
      cause,
      arm,
      vars,
      "tstart",
      FALSE,
      id
    ))
  }
  loss <- deviation <- time_zero <- NULL
  expect_identical(.slc_error(loss <- fit_cause(rows, "loss")), NA_character_)
  expect_identical(
    .slc_error(
      deviation <- fit_cause(rows[censor_loss == 0L], "deviation")
    ),
    NA_character_
  )
  expect_identical(
    .slc_error(
      time_zero <- swereg:::.tte_ipcw_fit_time_zero(zero, id, vars, arm)
    ),
    NA_character_
  )
  # Each model was fitted, and it holds every confounder.
  for (fit in list(loss, deviation, time_zero)) {
    expect_true(isTRUE(fit$record$fitted))
    expect_true(all(vars %in% all.vars(fit$record$denominator)))
  }

  # The whole step, through the method.
  trial <- NULL
  expect_identical(
    .slc_error(trial <- .slc_s4(d, confounder_vars = vars)),
    NA_character_
  )
  expect_length(trial$ipcw_formulas, 2L)
  for (cause in unlist(trial$ipcw_formulas, recursive = FALSE)) {
    expect_true(isTRUE(cause$fitted))
    expect_true(all(vars %in% all.vars(cause$denominator)))
  }
})

test_that("the loss model names a one-level confounder", {
  d <- .slc_panel()
  # The propensity model sees both levels, and the intervention arm holds one.
  d[exposed == TRUE, grp := "a"]
  for (gam in c(FALSE, TRUE)) {
    if (gam) {
      skip_if_not_installed("mgcv")
    }
    msg <- .slc_error(.slc_s4(d, gam = gam))
    expect_match(
      msg,
      "s6_ipcw_pp() cannot fit the loss denominator model for the intervention arm",
      fixed = TRUE
    )
    expect_match(msg, "enrollment: '07'", fixed = TRUE)
    expect_match(msg, "grp: only the level \"a\"", fixed = TRUE)
  }
})

test_that("the deviation model names a one-level confounder", {
  d <- .slc_panel()
  # In the intervention arm, only rows that end in loss hold level "b". The
  # loss model fits on those rows, and the deviation model does not.
  probe <- suppressWarnings(.slc_s4(d))$data
  lost <- probe[
    exposed == TRUE & censor_loss == 1L,
    .(enrollment_person_trial_id, tstart)
  ]
  expect_gt(nrow(lost), 1L)
  d[exposed == TRUE, grp := "a"]
  d[lost, grp := "b", on = c("enrollment_person_trial_id", "tstart")]
  msg <- .slc_error(.slc_s4(d))
  expect_match(
    msg,
    "cannot fit the deviation denominator model for the intervention arm",
    fixed = TRUE
  )
  expect_match(msg, "enrollment: '07'", fixed = TRUE)
  expect_match(msg, "grp: only the level \"a\"", fixed = TRUE)
})

test_that("the time-zero model names a one-level confounder", {
  d <- .slc_panel()
  # The intervention arm holds one level at time zero and two after it.
  d[exposed == TRUE & tstart == 0, grp := "a"]
  msg <- .slc_error(.slc_s4(d))
  expect_match(
    msg,
    "cannot fit the time-zero deviation model for the intervention arm",
    fixed = TRUE
  )
  expect_match(msg, "enrollment: '07'", fixed = TRUE)
  expect_match(msg, "grp: only the level \"a\"", fixed = TRUE)
})

test_that("the method body of an earlier swereg reaches the check", {
  # A saved enrollment carries its old `s6_ipcw_pp()`, which passes no
  # `id_var` to the installed helper.
  d <- .slc_panel()[, .(
    enrollment_person_trial_id,
    tstart,
    person_weeks = 1,
    grp = "a",
    censor_loss = as.integer(tstart == 5L)
  )]
  msg <- .slc_error(swereg:::.tte_ipcw_fit_cause(
    d,
    "censor_loss",
    "loss",
    "the intervention arm",
    "grp",
    "tstart",
    FALSE
  ))
  expect_match(msg, "enrollment: '07'", fixed = TRUE)
  expect_match(msg, "grp: only the level \"a\"", fixed = TRUE)
})

test_that("identifiers without one enrollment id are reported as such", {
  label <- swereg:::.tte_enrollment_label
  expect_identical(label(c("07.1.3", "07.2.4")), "'07'")
  expect_match(label(c("1.3", "2.4")), "no single enrollment id .*'1.3'")
  expect_match(label(c("07.1.3", "08.1.3")), "no single enrollment id")
  expect_match(label(NULL), "no single enrollment id")
})
