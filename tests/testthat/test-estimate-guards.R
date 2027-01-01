# What stops the treatment weights, the censoring weights and the estimates
# before a wrong number.

skip_if_not_installed("data.table")

# 40 person-trials in each arm with two rows of 4 weeks. `event` is the outcome.
.eg_trial <- function(estimand = "pp") {
  n <- 80L
  ids <- sprintf("t%03d", seq_len(n))
  exposed <- rep(c(TRUE, FALSE), each = n / 2L)
  d <- data.table::data.table(
    enrollment_person_trial_id = rep(ids, each = 2L),
    id = rep(sprintf("p%03d", seq_len(n)), each = 2L),
    tstart = rep(c(0L, 4L), n),
    tstop = rep(c(4L, 8L), n),
    exposed = rep(exposed, each = 2L),
    person_weeks = 4L,
    ipw = 1,
    ipw_trunc = 1,
    analysis_weight_pp_trunc = 1,
    sex = rep(rep(c("a", "b"), n / 2L), each = 2L),
    event = as.integer(seq_len(2L * n) %% 10L == 0L)
  )
  trial <- TTEEnrollment$new(
    d,
    TTEDesign$new(
      person_id_var = "id",
      treatment_var = "exposed",
      outcome_vars = "event",
      confounder_vars = character(0),
      follow_up_time = 8L
    )
  )
  trial$estimand <- estimand
  trial$steps_completed <- "prepare_outcome"
  return(trial)
}

.EG_ESTIMATES <- list(
  rates = function(x, w) return(x$rates(w)),
  survival_curve = function(x, w) return(x$survival_curve(w)),
  risk_difference = function(x, w) {
    return(x$risk_difference(w, n_boot = 2L, seed = 1L))
  },
  rd_by_subgroup = function(x, w) {
    return(x$rd_by_subgroup(w, "sex", n_boot = 2L, seed = 1L))
  }
)

test_that("every estimate refuses a treatment weight after per-protocol censoring", {
  for (name in names(.EG_ESTIMATES)) {
    estimate <- .EG_ESTIMATES[[name]]
    for (w in c("ipw", "ipw_trunc")) {
      expect_error(
        estimate(.eg_trial(), w),
        "after per-protocol censoring",
        info = paste(name, w)
      )
      expect_no_error(suppressWarnings(estimate(.eg_trial("itt"), w)))
    }
    expect_no_error(
      suppressWarnings(estimate(.eg_trial(), "analysis_weight_pp_trunc"))
    )
  }
})

test_that("every estimate stops on a missing person identifier", {
  for (name in names(.EG_ESTIMATES)) {
    trial <- .eg_trial()
    trial$data[3:4, id := NA_character_]
    expect_error(
      .EG_ESTIMATES[[name]](trial, "analysis_weight_pp_trunc"),
      "person identifier 'id' is missing in 2 of 160 rows",
      info = name
    )
  }
})

# Baseline rows with the confounder `x`.
.eg_impute <- function(x) {
  n <- length(x)
  d <- data.table::data.table(
    enrollment_person_trial_id = sprintf("t%03d", seq_len(n)),
    id = sprintf("p%03d", seq_len(n)),
    tstart = 0L,
    tstop = 4L,
    exposed = rep(c(TRUE, FALSE), length.out = n),
    event = 0L,
    x = x
  )
  trial <- TTEEnrollment$new(
    d,
    TTEDesign$new(
      person_id_var = "id",
      treatment_var = "exposed",
      outcome_vars = "event",
      confounder_vars = "x",
      follow_up_time = 4L
    )
  )
  trial$s1_impute_confounders("x")
  return(trial$data$x)
}

test_that("one observed value is the value of every imputation", {
  expect_identical(.eg_impute(c(30, rep(NA_real_, 20L))), rep(30, 21L))
  expect_identical(.eg_impute(c("30", NA, NA)), rep("30", 3L))
})

test_that("two or more observed values keep the draws of sample()", {
  for (observed in list(c(30, 41), c(3L, 9L, 27L), c("a", "b", "c"))) {
    missing <- rep(observed[NA_integer_], 15L)
    got <- .eg_impute(c(observed, missing))
    set.seed(4L)
    want <- sample(observed, 15L, replace = TRUE)
    expect_identical(utils::tail(got, 15L), want)
  }
})

# A risk set with a loss in some rows.
.eg_risk_set <- function(n = 400L) {
  return(withr::with_seed(3L, {
    data.table::data.table(
      enrollment_person_trial_id = paste0(
        "ENR7.",
        sprintf("p%03d", seq_len(n)),
        ".1"
      ),
      person_weeks = 4L,
      tstart = sample(c(0L, 4L, 8L), n, replace = TRUE),
      x = stats::rnorm(n),
      censor_loss = stats::rbinom(n, 1L, 0.2)
    )
  }))
}

# `fitter` of `package` with one iteration.
.eg_one_step <- function(package, fitter, env = parent.frame()) {
  original <- getExportedValue(package, fitter)
  one <- if (fitter == "bam") {
    mgcv::gam.control(maxit = 1)
  } else {
    stats::glm.control(maxit = 1)
  }
  mock <- function(..., control) return(original(..., control = one))
  do.call(
    testthat::local_mocked_bindings,
    c(
      stats::setNames(list(mock), fitter),
      list(.package = package, .env = env)
    )
  )
}

.eg_fit_loss <- function(d, gam) {
  return(.tte_ipcw_fit_cause(
    d,
    "censor_loss",
    "loss",
    "the comparator arm",
    "x",
    "tstart",
    gam,
    "enrollment_person_trial_id"
  ))
}

test_that("a censoring model that did not converge stops with its names", {
  message <- paste0(
    "the loss denominator model for the comparator arm.*",
    "enrollment: 'ENR7'.*did not converge"
  )
  local({
    .eg_one_step("stats", "glm")
    expect_error(.eg_fit_loss(.eg_risk_set(), FALSE), message)
  })
  skip_if_not_installed("mgcv")
  .eg_one_step("mgcv", "bam")
  # The smooth term needs 10 distinct values.
  d <- .eg_risk_set()
  data.table::set(d, j = "tstart", value = rep(0:19, length.out = nrow(d)))
  expect_error(.eg_fit_loss(d, TRUE), message)
})

test_that("a time-zero model that did not converge stops with its names", {
  d <- .eg_risk_set()
  data.table::setnames(d, "censor_loss", "deviation_time_zero")
  .eg_one_step("stats", "glm")
  expect_error(
    .tte_ipcw_fit_time_zero(
      d,
      "enrollment_person_trial_id",
      "x",
      "the intervention arm"
    ),
    "time-zero deviation model for the intervention arm.*enrollment: 'ENR7'.*did not converge"
  )
})

test_that("a propensity model that did not converge stops with its names", {
  d <- .eg_risk_set()
  d[, `:=`(
    id = enrollment_person_trial_id,
    exposed = censor_loss == 1L,
    tstart = 0L,
    tstop = 4L,
    event = 0L
  )]
  trial <- TTEEnrollment$new(
    d,
    TTEDesign$new(
      person_id_var = "id",
      treatment_var = "exposed",
      outcome_vars = "event",
      confounder_vars = "x",
      follow_up_time = 4L
    )
  )
  .eg_one_step("stats", "glm")
  expect_error(
    trial$s2_ipw(),
    "propensity model for both arms.*enrollment: 'ENR7'.*did not converge"
  )
})

test_that("a loss in one interval only needs more than 25 iterations and fits", {
  d <- .eg_risk_set(600L)
  data.table::set(d, j = "tstart", value = rep(4L * (0:11), length.out = 600L))
  lost <- d$tstart == 4L & (seq_len(600L) %/% 12L) %% 5L == 0L
  data.table::set(d, j = "censor_loss", value = as.integer(lost))
  formula <- censor_loss ~ splines::ns(tstart, df = 3) +
    offset(log(person_weeks))
  expect_warning(
    expect_warning(
      stats::glm(formula, stats::binomial("cloglog"), d),
      "did not converge"
    ),
    "numerically 0 or 1"
  )
  got <- suppressWarnings(.eg_fit_loss(d, FALSE))
  expect_true(got$record$fitted)
  expect_true(all(is.finite(got$q_denominator)))
})

test_that("one censoring model for both arms is refused", {
  message <- "estimate_ipcw_pp_separately_by_treatment MUST be TRUE"
  expect_error(.s6_ipcw_strata(FALSE), message, fixed = TRUE)
  expect_identical(
    unname(unlist(.s6_ipcw_strata(TRUE))),
    c(TRUE, FALSE)
  )
  plan <- TTEPlan$new("refused", "skeleton.qs2", "2020-52")
  expect_error(
    plan$s2_generate_analysis_files_and_ipcw_pp(
      estimate_ipcw_pp_separately_by_treatment = FALSE
    ),
    message,
    fixed = TRUE
  )
  expect_error(
    plan$slurm_job(
      "s2",
      time = "1:00:00",
      estimate_ipcw_pp_separately_by_treatment = FALSE
    ),
    message,
    fixed = TRUE
  )
})

test_that("the follow-up models replace a spline whose knots collapse", {
  # Two thirds of the rows and more are in the first interval.
  few <- c(rep(0L, 300L), rep(seq(4L, 24L, 4L), length.out = 100L))
  many <- c(rep(0L, 300L), rep(seq(4L, 48L, 4L), length.out = 100L))
  expect_error(
    splines::ns(few, df = 3),
    "interior knots match"
  )
  fit <- function(tstart, gam, period = NULL) {
    d <- .eg_risk_set()
    data.table::set(d, j = "tstart", value = tstart)
    if (!is.null(period)) {
      data.table::set(d, j = "period_id", value = period)
    }
    # mgcv warns that a model without a smooth term is not fitted in chunks.
    record <- suppressWarnings(.tte_ipcw_fit_cause(
      d,
      "censor_loss",
      "loss",
      "the comparator arm",
      "x",
      "tstart",
      gam,
      "enrollment_person_trial_id"
    ))$record
    return(attr(stats::terms(record$denominator), "term.labels"))
  }
  expect_identical(fit(few, FALSE), c("factor(tstart)", "x"))
  expect_identical(fit(few, TRUE), c("factor(tstart)", "x"))
  expect_identical(fit(many, FALSE), c("tstart", "x"))
  expect_identical(fit(many, TRUE), c("s(tstart)", "x"))
  spread <- rep(c(0L, 4L, 8L), length.out = 400L)
  expect_identical(
    fit(spread, FALSE, few),
    c("factor(tstart)", "factor(period_id)", "x")
  )
})
