# The risk of the outcome with death as a competing event, the risk difference,
# the risk ratio and the risk difference for death.
#
# This file pins:
#
# 1. the risks equal the weighted Aalen-Johansen estimate of
#    `survival::survfit()`;
# 2. the two risks and the share alive without the outcome add up to 1;
# 3. `$survival_curve()` and `$risk_difference()` give the same risks;
# 4. without a competing death, the risk difference is that of swereg before the
#    change;
# 5. the risk ratio, the risk difference for death and their intervals equal
#    separate code on the same replicates;
# 6. the status of the risk ratio in each case;
# 7. the minimum-events rule withholds the risk ratio and keeps the risk
#    difference for death;
# 8. counts of persons from outside replace the draw;
# 9. a plan that runs s1, s2 and s3 returns the new columns;
# 10. the figure and the generated documents name death as a competing event.

skip_if_not_installed("data.table")
skip_if_not_installed("cstime")
skip_if_not_installed("withr")
skip_if_not_installed("survival")

# The rows of `d` where `keep` is TRUE. The index is made outside `[`, because a
# name inside `[.data.table` can be a column of the table.
cr_rows <- function(d, keep) {
  .tte_rows <- which(keep)
  return(d[.tte_rows])
}

CR_PW <- 4L
CR_FU <- 24L

# A skeleton with one row per person-week, simulated under a fixed seed. A
# woman is a comparator until her first treated week, so she can be a
# comparator in an early trial and an initiator in a later one. `deaths` sets
# the weekly probability of death. Loss, outcomes and stopping treatment
# always occur.
cr_skeleton <- function(n, seed, deaths = 0, outcomes = 0.012) {
  withr::local_seed(seed, .rng_kind = "Mersenne-Twister")
  all_weeks <- cstime::dates_by_isoyearweek$isoyearweek
  idx <- seq_along(all_weeks)
  first <- idx[all_weeks >= "2020-01" & (idx - 1L) %% CR_PW == 0L][1L]
  n_week <- 4L * CR_PW + CR_FU
  d <- data.table::data.table(
    id = rep(seq_len(n), each = n_week),
    wk = rep(seq_len(n_week), n)
  )
  person <- data.table::data.table(
    age = round(stats::rnorm(n, 50, 6)),
    start = sample.int(48L, n, replace = TRUE),
    treated_for = sample(4:80, n, replace = TRUE),
    last = pmax(20L, sample.int(3L * n_week, n, replace = TRUE))
  )
  # Older women start earlier, so the treatment weight has work to do.
  data.table::set(
    person,
    j = "start",
    value = pmax(1L, as.integer(person$start - (person$age - 50)))
  )
  risk <- exp(0.05 * (person$age[d$id] - 50))
  on_tx <- d$wk >= person$start[d$id] &
    d$wk < (person$start + person$treated_for)[d$id]
  after_entry <- d$wk > CR_PW
  data.table::set(
    d,
    j = "stroke",
    value = after_entry &
      stats::runif(nrow(d)) < outcomes * risk * ifelse(on_tx, 0.6, 1)
  )
  data.table::set(
    d,
    j = "dead",
    value = after_entry &
      stats::runif(nrow(d)) < deaths * risk * ifelse(on_tx, 0.5, 1)
  )
  data.table::set(d, j = "on_tx", value = on_tx)
  data.table::set(d, j = "age", value = person$age[d$id])
  data.table::set(d, j = "isoyearweek", value = all_weeks[first - 1L + d$wk])
  # The recruiting weeks: the first 16, until the first treated week.
  data.table::set(
    d,
    j = "eligible",
    value = d$wk <= 4L * CR_PW & d$wk <= person$start[d$id]
  )
  data.table::set(d, j = "exposed", value = on_tx)
  data.table::set(d, j = "seen", value = TRUE)
  # The record ends with the week of death, or at the last observed week.
  death_week <- tapply(ifelse(d$dead, d$wk, Inf), d$id, min)
  keep <- d$wk <= pmin(death_week, person$last)[d$id]
  return(cr_rows(d, keep))
}

cr_design <- function(death_var = "dead") {
  return(TTEDesign$new(
    person_id_var = "id",
    treatment_var = "exposed",
    time_treatment_var = "on_tx",
    eligible_var = "eligible",
    observed_var = list(column = "seen"),
    outcome_vars = "stroke",
    confounder_vars = "age",
    follow_up_time = CR_FU,
    period_width = CR_PW,
    death_var = death_var
  ))
}

# The analysis panel of one estimand, through the draw, the weights and the
# outcome step. The censoring models are GLMs, because a GAM weight can differ
# between two BLAS libraries.
cr_trial <- function(d, estimand) {
  trial <- TTEEnrollment$new(
    data = data.table::copy(d),
    design = cr_design(),
    ratio = 2,
    seed = 4,
    extra_cols = "isoyearweek"
  )
  suppressWarnings({
    trial$s2_ipw(stabilize = TRUE)
    trial$s3_truncate_weights()
    trial$s4_prepare_for_analysis(
      outcome = "stroke",
      follow_up = CR_FU,
      estimand = estimand,
      estimate_ipcw_pp_with_gam = FALSE
    )
  })
  return(trial)
}
CR_WEIGHT <- c(pp = "analysis_weight_pp_trunc", itt = "ipw_trunc")

# One panel per estimand, built once. The panel holds competing deaths, and the
# per-protocol weight changes within a person-trial.
CR_CACHE <- new.env(parent = emptyenv())
cr_panel <- function(estimand) {
  if (is.null(CR_CACHE[[estimand]])) {
    skeleton <- cr_skeleton(700, seed = 1, deaths = 0.01)
    assign(estimand, cr_trial(skeleton, estimand), envir = CR_CACHE)
  }
  return(CR_CACHE[[estimand]])
}

# The curve of a trial-level table with the columns `id`, `trial`, `exposed`,
# `tstart`, `tstop`, `event`, `event_death` and `w`.
cr_curve <- function(d, n_boot = 40L, seed = 5L, ...) {
  withr::local_seed(seed)
  return(swereg:::.tte_rd_curve(
    data = d,
    person_id_var = "id",
    id_var = "trial",
    treatment_var = "exposed",
    time_var = "tstop",
    weight_col = "w",
    n_boot = n_boot,
    ...
  ))
}

# One row per person-trial: `n` people in one arm, each of the first ones with
# the stop and the cause given, and the rest followed to `end`.
cr_arm <- function(
  exposed,
  n,
  outcome = integer(0),
  death = integer(0),
  end = 4L
) {
  stops <- c(outcome, death, rep(end, n - length(outcome) - length(death)))
  prefix <- if (exposed) "i" else "c"
  return(data.table::data.table(
    id = paste0(prefix, seq_len(n)),
    trial = paste0(prefix, seq_len(n)),
    exposed = exposed,
    tstart = 0L,
    tstop = stops,
    event = as.integer(seq_len(n) <= length(outcome)),
    event_death = as.integer(
      seq_len(n) > length(outcome) &
        seq_len(n) <= length(outcome) + length(death)
    ),
    w = 1
  ))
}


# ---------------------------------------------------------------------------
# 1 to 3. The curve
# ---------------------------------------------------------------------------

# The state probabilities of one arm from `survival`, at the times given.
cr_survfit <- function(d, weight, times) {
  cause <- factor(
    data.table::fcase(
      d$event == 1L       , "outcome" ,
      d$event_death == 1L , "death"   ,
      default = "censored"
    ),
    levels = c("censored", "outcome", "death")
  )
  fit <- survival::survfit(
    survival::Surv(d$tstart, d$tstop, cause) ~ 1,
    weights = d[[weight]],
    id = d$enrollment_person_trial_id
  )
  s <- summary(fit, times = times, extend = TRUE)
  p <- s$pstate
  colnames(p) <- fit$states
  return(list(
    risk = p[, "outcome"],
    risk_death = p[, "death"],
    alive = p[, "(s0)"]
  ))
}

test_that("the risks equal the weighted Aalen-Johansen estimate of survival", {
  for (estimand in c("pp", "itt")) {
    trial <- cr_panel(estimand)
    weight <- CR_WEIGHT[[estimand]]
    curve <- trial$risk_difference(weight, n_boot = 2, seed = 1)
    for (arm in c("intervention", "comparator")) {
      d <- cr_rows(trial$data, trial$data$exposed == (arm == "intervention"))
      want <- cr_survfit(d, weight, curve$tstop)
      expect_equal(
        curve[[paste0("risk_", arm)]],
        want$risk,
        tolerance = 1e-10,
        info = paste(estimand, arm)
      )
      expect_equal(
        curve[[paste0("risk_death_", arm)]],
        want$risk_death,
        tolerance = 1e-10,
        info = paste(estimand, arm)
      )
      # The comparison is not empty: both events occur, and the weights differ.
      expect_gt(sum(d$event), 20L)
      expect_gt(sum(d$event_death), 10L)
      expect_gt(stats::sd(d[[weight]]), 0.05)
    }
  }
  # The per-protocol weight changes over the follow-up of one person-trial.
  pp <- cr_panel("pp")$data
  spread <- tapply(
    pp$analysis_weight_pp_trunc,
    pp$enrollment_person_trial_id,
    function(w) diff(range(w))
  )
  expect_gt(max(spread), 0.05)
})

test_that("the two risks and the share alive without the outcome add up to 1", {
  for (estimand in c("pp", "itt")) {
    curve <- cr_panel(estimand)$survival_curve(CR_WEIGHT[[estimand]])
    for (arm in c(TRUE, FALSE)) {
      x <- cr_rows(curve, curve$exposed == arm)
      expect_identical(nrow(x), 24L)
      # The share alive, from the two hazards alone.
      alive <- cumprod(1 - x$hazard - x$hazard_death)
      expect_equal(x$risk + x$risk_death + alive, rep(1, 24), tolerance = 1e-12)
      expect_gt(max(x$risk_death), 0.02)
      expect_equal(x$surv, 1 - x$risk, tolerance = 1e-12)
    }
  }
})

# One risk of both arms and both estimands, from `$survival_curve()` and from
# `$risk_difference()`.
cr_two_methods <- function(nm) {
  one <- function(estimand, arm) {
    trial <- cr_panel(estimand)
    weight <- CR_WEIGHT[[estimand]]
    rd <- trial$risk_difference(weight, n_boot = 2, seed = 1)
    curve <- trial$survival_curve(weight)
    x <- cr_rows(curve, curve$exposed == (arm == "intervention"))
    stopifnot(identical(x$tstop, rd$tstop))
    return(list(curve = x[[nm]], rd = rd[[paste0(nm, "_", arm)]]))
  }
  out <- list()
  for (estimand in c("pp", "itt")) {
    for (arm in c("intervention", "comparator")) {
      out[[paste(estimand, arm)]] <- one(estimand, arm)
    }
  }
  return(out)
}

test_that("survival_curve() and risk_difference() give the same risk of the outcome", {
  x <- cr_two_methods("risk")
  expect_equal(
    lapply(x, `[[`, "curve"),
    lapply(x, `[[`, "rd"),
    tolerance = 1e-12
  )
  expect_length(x, 4L)
})

test_that("survival_curve() and risk_difference() give the same risk of death", {
  x <- cr_two_methods("risk_death")
  expect_equal(
    lapply(x, `[[`, "curve"),
    lapply(x, `[[`, "rd"),
    tolerance = 1e-12
  )
  expect_length(x, 4L)
})

test_that("rd is the intervention risk minus the comparator risk", {
  for (estimand in c("pp", "itt")) {
    rd <- cr_panel(estimand)$risk_difference(CR_WEIGHT[[estimand]], n_boot = 2)
    expect_equal(
      rd$rd,
      rd$risk_intervention - rd$risk_comparator,
      tolerance = 1e-12
    )
    expect_equal(
      rd$rd_death,
      rd$risk_death_intervention - rd$risk_death_comparator,
      tolerance = 1e-12
    )
    expect_gt(max(abs(rd$rd)), 0.01)
    expect_gt(max(abs(rd$rd_death)), 0.01)
  }
})

test_that("surv_intervention and surv_comparator are 1 minus the risk", {
  rd <- cr_panel("pp")$risk_difference(CR_WEIGHT[["pp"]], n_boot = 2)
  for (arm in c("intervention", "comparator")) {
    expect_equal(
      rd[[paste0("surv_", arm)]],
      1 - rd[[paste0("risk_", arm)]],
      tolerance = 1e-12,
      info = arm
    )
  }
})

# Weeks 1 and 2 by hand. Ten people in each arm.
# Intervention: 2 outcomes and 3 deaths at week 1, 1 outcome at week 2 among the
# 5 left. F(1) = 0.2, D(1) = 0.3, S(1) = 0.5. F(2) = 0.2 + 0.5 * 1/5 = 0.3.
# Comparator: 1 death at week 1 and 1 outcome at week 2, and everyone else
# leaves at week 2. Nobody is at risk at week 3, so its curve stays.
# F(2) = 0.9 * 1/9 = 0.1, D(2) = 0.1.
cr_exhausted <- function() {
  return(rbind(
    cr_arm(TRUE, 10L, outcome = c(1L, 1L, 2L), death = c(1L, 1L, 1L), end = 3L),
    cr_arm(FALSE, 10L, outcome = 2L, death = 1L, end = 2L)
  ))
}

test_that("a time with nobody at risk carries both risks forward", {
  out <- cr_curve(cr_exhausted())
  expect_equal(out$risk_comparator, c(0, 0.1, 0.1), tolerance = 1e-12)
  expect_equal(out$risk_death_comparator, c(0.1, 0.1, 0.1), tolerance = 1e-12)
  expect_equal(out$risk_intervention, c(0.2, 0.3, 0.3), tolerance = 1e-12)
  expect_equal(out$risk_death_intervention, rep(0.3, 3), tolerance = 1e-12)
})

test_that("a replicate carries the risk of the outcome forward when nobody is at risk", {
  out <- cr_curve(cr_exhausted())
  expect_false(anyNA(attr(out, "rd_boot")[, 2L]))
  expect_identical(attr(out, "rd_boot")[, 3L], attr(out, "rd_boot")[, 2L])
})

test_that("a replicate carries the risk of death forward when nobody is at risk", {
  boot <- attr(cr_curve(cr_exhausted()), "rd_death_boot")
  expect_identical(boot[, 3L], boot[, 2L])
  expect_false(anyNA(boot[, 2L]))
})


# ---------------------------------------------------------------------------
# 4. Without a competing death
# ---------------------------------------------------------------------------

# The fixture holds two analysis panels without a death, with GLM censoring
# models, and the risk differences that swereg 42a20f77 gave for them. The code
# of 988affde gives the same values.
# `got` and `want` hold one column for each estimand.
cr_old_and_new <- function(nm) {
  stored <- readRDS(
    testthat::test_path("fixtures", "competing-risk-no-death-42a20f77.rds")
  )
  got <- lapply(stored, function(x) {
    stopifnot(sum(x$panel$event_death) == 0L)
    trial <- TTEEnrollment$new(
      data.table::as.data.table(x$panel),
      cr_design(),
      data_level = "trial"
    )
    rd <- trial$risk_difference(x$weight_col, n_boot = x$n_boot, seed = x$seed)
    return(rd[[nm]])
  })
  return(list(
    got = got,
    want = lapply(stored, function(x) x$risk_difference[[nm]])
  ))
}

test_that("without a competing death rd is that of the old code", {
  x <- cr_old_and_new("rd")
  expect_equal(x$got, x$want, tolerance = 1e-12)
  expect_named(x$want, c("pp", "itt"))
})

test_that("without a competing death rd_lo is that of the old code", {
  x <- cr_old_and_new("rd_lo")
  expect_equal(x$got, x$want, tolerance = 1e-12)
  expect_false(all(is.na(unlist(x$want))))
})

test_that("without a competing death rd_hi is that of the old code", {
  x <- cr_old_and_new("rd_hi")
  expect_equal(x$got, x$want, tolerance = 1e-12)
  expect_false(all(is.na(unlist(x$want))))
})

test_that("without a competing death interval_status is that of the old code", {
  x <- cr_old_and_new("interval_status")
  expect_identical(x$got, x$want)
  expect_true("ok" %in% unlist(x$want))
})


# ---------------------------------------------------------------------------
# 5. The intervals, against separate code
# ---------------------------------------------------------------------------

# The two risks of one arm from the rows, with plain loops. `count` is how often
# the replicate holds the person of each row.
cr_plain_risks <- function(d, count, times) {
  alive <- 1
  f_outcome <- 0
  f_death <- 0
  out <- matrix(NA_real_, length(times), 2L)
  for (j in seq_along(times)) {
    t <- times[j]
    w <- d$w * count
    y <- sum(w[d$tstart < t & t <= d$tstop])
    if (y <= 0) {
      return(out)
    }
    h_outcome <- sum(w[d$tstop == t & d$event == 1L]) / y
    h_death <- sum(w[d$tstop == t & d$event_death == 1L]) / y
    f_outcome <- f_outcome + alive * h_outcome
    f_death <- f_death + alive * h_death
    alive <- alive * (1 - h_outcome - h_death)
    out[j, ] <- c(f_outcome, f_death)
  }
  return(out)
}

# Every replicate again, from the counts of person-trials that the estimator
# stored, and the percentiles of the ratio and of the two differences.
cr_plain_curve <- function(d, mult) {
  times <- sort(unique(d$tstop))
  trials <- levels(factor(d$trial))
  one <- function(count) {
    count <- count[match(d$trial, trials)]
    arm <- lapply(c(TRUE, FALSE), function(a) {
      rows <- d$exposed == a
      return(cr_plain_risks(cr_rows(d, rows), count[rows], times))
    })
    return(cbind(
      rd = arm[[1]][, 1] - arm[[2]][, 1],
      rr = arm[[1]][, 1] / arm[[2]][, 1],
      rd_death = arm[[1]][, 2] - arm[[2]][, 2]
    ))
  }
  point <- one(rep(1L, length(trials)))
  boot <- vapply(
    seq_len(nrow(mult)),
    function(b) one(mult[b, ]),
    point
  )
  bound <- function(nm, p) {
    return(apply(boot[, nm, ], 1L, function(x) {
      return(stats::quantile(x[!is.na(x)], p, names = FALSE))
    }))
  }
  return(list(point = point, boot = boot, bound = bound))
}

cr_dense <- function() {
  x <- data.table::copy(cr_panel("pp")$data)
  data.table::set(x, j = "trial", value = x$enrollment_person_trial_id)
  data.table::set(x, j = "w", value = x$analysis_weight_pp_trunc)
  return(x)
}

# The estimator and the separate code, on one set of 80 replicates.
cr_pair <- function() {
  d <- cr_dense()
  out <- cr_curve(d, n_boot = 80L, keep_mult = TRUE)
  return(list(
    out = out,
    plain = cr_plain_curve(d, attr(out, "mult_intervention"))
  ))
}

test_that("the risk ratio equals separate code", {
  x <- cr_pair()
  ok <- which(x$out$rr_status == "ok")
  expect_equal(x$out$rr[ok], x$plain$point[ok, "rr"], tolerance = 1e-12)
  expect_gt(length(ok), 15L)
})

test_that("the interval of the risk ratio equals separate code on the same draws", {
  x <- cr_pair()
  ok <- which(x$out$rr_status == "ok")
  expect_equal(
    x$out$rr_lo[ok],
    x$plain$bound("rr", 0.025)[ok],
    tolerance = 1e-12
  )
  expect_equal(
    x$out$rr_hi[ok],
    x$plain$bound("rr", 0.975)[ok],
    tolerance = 1e-12
  )
})

test_that("the replicates of the two differences and the ratio are one set", {
  x <- cr_pair()
  for (nm in c("rd", "rr", "rd_death")) {
    expect_equal(
      attr(x$out, paste0(nm, "_boot")),
      unname(t(x$plain$boot[, nm, ])),
      tolerance = 1e-12,
      info = nm
    )
  }
})

test_that("the risk difference for death equals separate code", {
  x <- cr_pair()
  expect_equal(
    x$out$rd_death,
    x$plain$point[, "rd_death"],
    tolerance = 1e-12
  )
  expect_gt(max(abs(x$out$rd_death)), 0.01)
})

test_that("the interval of the risk difference for death equals separate code", {
  x <- cr_pair()
  has <- which(x$out$rd_death_status != "zero-death arm")
  expect_equal(
    x$out$rd_death_lo[has],
    x$plain$bound("rd_death", 0.025)[has],
    tolerance = 1e-12
  )
  expect_equal(
    x$out$rd_death_hi[has],
    x$plain$bound("rd_death", 0.975)[has],
    tolerance = 1e-12
  )
  expect_gt(length(has), 15L)
})

# The intervention arm has its first death at week 1, and the comparator arm at
# week 3. Both arms have their first outcome at week 4. The stop times are 1, 3, 4
# and 5.
cr_late_death <- function() {
  return(cr_curve(rbind(
    cr_arm(TRUE, 60L, outcome = rep(4L, 9L), death = rep(1L, 20L), end = 5L),
    cr_arm(FALSE, 60L, outcome = rep(4L, 9L), death = rep(3L, 20L), end = 5L)
  )))
}

test_that("the status of the risk difference for death reads deaths, not outcomes", {
  status <- cr_late_death()$rd_death_status == "zero-death arm"
  expect_identical(status, c(TRUE, FALSE, FALSE, FALSE))
})

test_that("the risk difference for death has no interval when one arm has no death", {
  out <- cr_late_death()
  expect_identical(is.na(out$rd_death_lo), c(TRUE, FALSE, FALSE, FALSE))
  expect_identical(is.na(out$rd_death_hi), c(TRUE, FALSE, FALSE, FALSE))
  expect_identical(
    out$rd_death_status == "zero-death arm",
    c(TRUE, FALSE, FALSE, FALSE)
  )
  # The difference itself stays. The status of the outcome is another one.
  expect_equal(out$rd_death[1], 1 / 3, tolerance = 1e-12)
  expect_identical(out$interval_status[1:2], rep("zero-event arm", 2L))
})


# ---------------------------------------------------------------------------
# 5b. Two equal risks
# ---------------------------------------------------------------------------

# Ten women with weight 1 in each arm, and one event of the kind `shared` in
# each arm at week 2. Events of the other kind at week 1 occur in one arm only: 2
# deaths, or 3 outcomes. In that arm the shared risk is 0.8 * 1/8 or 0.7 * 1/7,
# which is 1/10 in exact arithmetic only.
cr_equal <- function(shared, more_in_intervention) {
  arm <- function(exposed) {
    n_other <- if (shared == "outcome") 2L else 3L
    other <- rep(1L, if (exposed == more_in_intervention) n_other else 0L)
    return(
      if (shared == "outcome") {
        cr_arm(exposed, 10L, outcome = 2L, death = other)
      } else {
        cr_arm(exposed, 10L, outcome = other, death = 2L)
      }
    )
  }
  return(rbind(arm(TRUE), arm(FALSE)))
}

# Every person once in every replicate, so each replicate is the sample.
cr_once <- function(d) {
  return(function(k) {
    return(matrix(
      1L,
      length(k),
      nrow(d),
      dimnames = list(NULL, as.character(d$id))
    ))
  })
}

test_that("two equal risks of the outcome have no difference and no direction", {
  for (more in c(TRUE, FALSE)) {
    d <- cr_equal("outcome", more)
    out <- cr_curve(d)
    expect_identical(out$rd, c(0, 0, 0), info = paste(more))
    expect_equal(out$risk_intervention[3], 0.1, tolerance = 1e-12)
    expect_identical(out$nnt, rep(NA_real_, 3L), info = paste(more))
    expect_identical(
      out$nnt_direction,
      rep(NA_character_, 3L),
      info = paste(more)
    )
  }
})

test_that("two equal risks of the outcome have no difference in a replicate", {
  for (more in c(TRUE, FALSE)) {
    d <- cr_equal("outcome", more)
    out <- cr_curve(d, n_boot = 7L, person_counts = cr_once(d))
    expect_identical(
      attr(out, "rd_boot"),
      matrix(0, 7L, 3L),
      info = paste(more)
    )
    expect_identical(out$rd_lo[2:3], c(0, 0), info = paste(more))
    expect_identical(out$rd_hi[2:3], c(0, 0), info = paste(more))
    expect_identical(out$interval_status[2:3], rep("spans null", 2L))
    expect_identical(out$nnt_lo, rep(NA_real_, 3L), info = paste(more))
  }
})

test_that("two equal risks of death have no difference", {
  for (more in c(TRUE, FALSE)) {
    out <- cr_curve(cr_equal("death", more))
    expect_identical(out$rd_death, c(0, 0, 0), info = paste(more))
    expect_equal(out$risk_death_intervention[3], 0.1, tolerance = 1e-12)
  }
})

test_that("two equal risks of death have no difference in a replicate", {
  for (more in c(TRUE, FALSE)) {
    d <- cr_equal("death", more)
    out <- cr_curve(d, n_boot = 7L, person_counts = cr_once(d))
    expect_identical(
      attr(out, "rd_death_boot"),
      matrix(0, 7L, 3L),
      info = paste(more)
    )
    expect_identical(out$rd_death_status[2:3], rep("spans null", 2L))
  }
})

# One event of weight 1 at week 2 in the comparator arm, and a total weight of
# `total`, so its risk is 1 / total. The intervention arm has no such event. The
# other kind of event does not occur.
cr_tiny <- function(shared, total) {
  event <- if (shared == "outcome") {
    cr_arm(FALSE, 10L, outcome = 2L)
  } else {
    cr_arm(FALSE, 10L, death = 2L)
  }
  data.table::set(event, i = 2:10, j = "w", value = (total - 1) / 9)
  return(rbind(cr_arm(TRUE, 10L), event))
}

test_that("a risk of the outcome of exactly 1e-12 against 0 is a difference", {
  d <- cr_tiny("outcome", 1e12)
  out <- cr_curve(d, n_boot = 3L, person_counts = cr_once(d))
  expect_equal(out$rd * 1e12, c(-1, -1), tolerance = 1e-3)
  expect_equal(
    attr(out, "rd_boot") * 1e12,
    matrix(-1, 3L, 2L),
    tolerance = 1e-3
  )
  expect_identical(out$risk_comparator, c(1e-12, 1e-12))
  expect_identical(out$nnt_direction, rep("benefit", 2L))
})

test_that("a risk of the outcome just below 1e-12 against 0 is no difference", {
  d <- cr_tiny("outcome", 1.001e12)
  out <- cr_curve(d, n_boot = 3L, person_counts = cr_once(d))
  expect_identical(out$rd, c(0, 0))
  expect_identical(attr(out, "rd_boot"), matrix(0, 3L, 2L))
  expect_gt(out$risk_comparator[2], 0.99e-12)
  expect_identical(out$nnt_direction, rep(NA_character_, 2L))
})

test_that("a risk of death of exactly 1e-12 against 0 is a difference", {
  d <- cr_tiny("death", 1e12)
  out <- cr_curve(d, n_boot = 3L, person_counts = cr_once(d))
  expect_identical(out$rd_death, c(-1e-12, -1e-12))
  expect_identical(attr(out, "rd_death_boot"), matrix(-1e-12, 3L, 2L))
})

test_that("a risk of death just below 1e-12 against 0 is no difference", {
  d <- cr_tiny("death", 1.001e12)
  out <- cr_curve(d, n_boot = 3L, person_counts = cr_once(d))
  expect_identical(out$rd_death, c(0, 0))
  expect_identical(attr(out, "rd_death_boot"), matrix(0, 3L, 2L))
  expect_gt(out$risk_death_comparator[2], 0.99e-12)
})


# ---------------------------------------------------------------------------
# 6. The status of the risk ratio
# ---------------------------------------------------------------------------

test_that("an arm without an event has no ratio, and the status names the arm", {
  # Week 1: only deaths. Week 2: the first outcome of one arm. Week 3: the first
  # outcome of the other.
  one_way <- function(first, second) {
    n <- 60L
    outcome <- list(rep(2L, 20L), rep(3L, 20L))
    return(cr_curve(rbind(
      cr_arm(first, n, outcome = outcome[[1]], death = rep(1L, 5L)),
      cr_arm(second, n, outcome = outcome[[2]], death = rep(1L, 5L))
    )))
  }
  intervention_first <- one_way(TRUE, FALSE)
  expect_identical(
    intervention_first$rr_status,
    c("no event in either arm", "no event in the comparator arm", "ok", "ok")
  )
  # The comparator risk is 0 at week 2, and the intervention risk is not.
  expect_identical(intervention_first$risk_comparator[1:2], c(0, 0))
  expect_gt(intervention_first$risk_intervention[2], 0)
  comparator_first <- one_way(FALSE, TRUE)
  expect_identical(
    comparator_first$rr_status,
    c("no event in either arm", "no event in the intervention arm", "ok", "ok")
  )
  for (x in list(intervention_first, comparator_first)) {
    expect_identical(is.na(x$rr), c(TRUE, TRUE, FALSE, FALSE))
    expect_identical(is.na(x$rr_lo), c(TRUE, TRUE, FALSE, FALSE))
    expect_identical(is.na(x$rr_hi), c(TRUE, TRUE, FALSE, FALSE))
  }
})

test_that("two risks of 0 give a difference of exactly 0", {
  # Only deaths until week 9, in different numbers in the two arms. A rounding
  # error in place of 0 would have a sign, and a sign is a direction of effect.
  d <- rbind(
    cr_arm(TRUE, 47L, outcome = 10L, death = rep(1:9, 3L), end = 11L),
    cr_arm(FALSE, 53L, outcome = 10L, death = rep(1:9, 2L), end = 11L)
  )
  data.table::set(d, j = "w", value = 0.7 + seq_len(nrow(d)) %% 7L / 9)
  out <- cr_curve(d)
  expect_identical(out$rd[1:9], rep(0, 9L))
  expect_identical(out$nnt_direction[1:9], rep(NA_character_, 9L))
})

test_that("an infinite bound removes the interval and keeps the ratio", {
  # One comparator outcome: a replicate without her has a comparator risk of 0.
  # That is about 37% of the replicates, and the intervention risk is above 0 in
  # each of them.
  out <- cr_curve(
    rbind(
      cr_arm(TRUE, 60L, outcome = rep(2L, 20L)),
      cr_arm(FALSE, 60L, outcome = 2L)
    ),
    n_boot = 200L
  )
  ratios <- attr(out, "rr_boot")[, 1L]
  expect_gt(mean(is.infinite(ratios)), 0.2)
  expect_identical(sum(is.na(ratios)), 0L)
  expect_identical(out$rr_status, rep("no finite interval", 2L))
  expect_equal(out$rr, rep(20, 2L), tolerance = 1e-12)
  expect_identical(out$rr_lo, rep(NA_real_, 2L))
  expect_identical(out$rr_hi, rep(NA_real_, 2L))
})

test_that("more than 5% of the replicates without a ratio removes the interval", {
  # One outcome in each arm: about 14% of the replicates hold neither.
  out <- cr_curve(
    rbind(
      cr_arm(TRUE, 60L, outcome = 2L),
      cr_arm(FALSE, 60L, outcome = 2L)
    ),
    n_boot = 200L
  )
  expect_gt(mean(is.na(attr(out, "rr_boot")[, 1L])), 0.05)
  expect_identical(
    out$rr_status,
    rep("too few replicates with a ratio", 2L)
  )
  expect_equal(out$rr, c(1, 1), tolerance = 1e-12)
  expect_identical(out$rr_lo, rep(NA_real_, 2L))
  expect_identical(out$rr_hi, rep(NA_real_, 2L))
})

# The rule on given replicates: 100 at one stop time, where the comparator risk
# is 0.1 and the intervention risk runs from 0.001 to 0.1.
cr_ratio <- function(edit = identity) {
  boot <- edit(list(int = seq_len(100) / 1000, cmp = rep(0.1, 100)))
  return(swereg:::.tte_risk_ratio(
    risk_int = 0.05,
    risk_cmp = 0.1,
    boot_int = matrix(boot$int),
    boot_cmp = matrix(boot$cmp),
    no_event_int = FALSE,
    no_event_cmp = FALSE,
    conf_level = 0.95
  ))
}

test_that("exactly 5% of the replicates without a ratio keeps the interval", {
  none <- function(k) {
    return(cr_ratio(function(b) {
      b$int[seq_len(k)] <- 0
      b$cmp[seq_len(k)] <- 0
      return(b)
    }))
  }
  expect_identical(none(5L)$rr_status, "ok")
  # The five replicates are left out: the ratios left are 0.06, ..., 1.
  expect_equal(
    c(none(5L)$rr_lo, none(5L)$rr_hi),
    stats::quantile(6:100 / 100, c(0.025, 0.975), names = FALSE),
    tolerance = 1e-12
  )
  expect_identical(none(6L)$rr_status, "too few replicates with a ratio")
})

test_that("a replicate with nobody at risk in an arm has no ratio", {
  out <- cr_ratio(function(b) {
    b$cmp[1:6] <- NA_real_
    return(b)
  })
  expect_identical(out$rr_status, "too few replicates with a ratio")
})

test_that("an infinite ratio stays in the percentiles", {
  # Replicates 1 and 2 have the smallest ratios. With a comparator risk of 0
  # they become the largest, so the lower bound comes from 0.03, ..., 1.
  out <- cr_ratio(function(b) {
    b$cmp[1:2] <- 0
    return(b)
  })
  expect_identical(out$rr_status, "ok")
  expect_equal(
    c(out$rr_lo, out$rr_hi),
    stats::quantile(c(3:100 / 100, 9, 9), c(0.025, 0.975), names = FALSE),
    tolerance = 1e-12
  )
})


# ---------------------------------------------------------------------------
# 7. The minimum-events rule
# ---------------------------------------------------------------------------

test_that("the minimum-events rule withholds the ratio and keeps the RD for death", {
  trial <- cr_panel("pp")
  curve <- trial$risk_difference(CR_WEIGHT[["pp"]], n_boot = 40, seed = 1)
  res <- swereg:::.s3_rd_result("rd_pp_trunc", curve, "ETT01", "tstop")
  expect_identical(res$rd_pp_trunc$rr_status, "ok")
  status <- "below minimum-events rule: comparator arm, weeks 0-52"
  held <- swereg:::.tte_horizon_withhold(
    res,
    "pp",
    list(status = status, reportable_weeks = 10)
  )
  row <- held$rd_pp_trunc
  for (nm in c("rr", "rr_lo", "rr_hi")) {
    expect_identical(row[[nm]], NA_real_, info = nm)
  }
  expect_identical(row$rr_status, status)
  expect_identical(row$rd, NA_real_)
  kept <- c(
    "risk_comparator",
    "risk_intervention",
    "risk_death_comparator",
    "risk_death_intervention",
    "rd_death",
    "rd_death_lo",
    "rd_death_hi",
    "rd_death_status"
  )
  before <- as.list(res$rd_pp_trunc)
  for (nm in kept) {
    expect_identical(row[[nm]], before[[nm]], info = nm)
  }
  expect_false(anyNA(as.list(row)[kept]))
})

test_that("the rule withholds the curve after the reportable horizon only", {
  curve <- cr_panel("pp")$risk_difference(
    CR_WEIGHT[["pp"]],
    n_boot = 40,
    seed = 1
  )
  held <- swereg:::.tte_horizon_withhold(
    swereg:::.s3_rd_result("rd_pp_trunc", curve, "ETT01", "tstop"),
    "pp",
    list(status = "below minimum-events rule: x", reportable_weeks = 10)
  )
  # The curve loses the ratio after the reportable horizon only.
  after <- held$rd_curve_pp_trunc$tstop > 10
  expect_true(all(is.na(held$rd_curve_pp_trunc$rr[after])))
  expect_identical(held$rd_curve_pp_trunc$rr[!after], curve$rr[!after])
  expect_identical(held$rd_curve_pp_trunc$rd_death, curve$rd_death)
})

test_that("the time column of a stored curve is the only unknown column", {
  # `$get_curves()` and the rule find the time column by elimination.
  trial <- cr_panel("pp")
  known <- swereg:::.ACC_CURVE_KNOWN_COLS
  rd <- trial$risk_difference(CR_WEIGHT[["pp"]], n_boot = 2)
  expect_identical(setdiff(names(rd), known), "tstop")
  curve <- trial$survival_curve(CR_WEIGHT[["pp"]])
  expect_setequal(setdiff(names(curve), known), c("exposed", "tstop"))
})


# ---------------------------------------------------------------------------
# 8. The input of the curve
# ---------------------------------------------------------------------------

test_that("counts of persons from outside replace the draw", {
  d <- cr_dense()
  drawn <- cr_curve(d, n_boot = 60L, keep_mult = TRUE)
  # The same draw, written as one column per person, in another column order.
  trials <- levels(factor(d$trial))
  person <- as.character(d$id[match(trials, d$trial)])
  first <- which(!duplicated(person))
  counts <- attr(drawn, "mult_intervention")[, first]
  colnames(counts) <- person[first]
  counts <- counts[, rev(seq_len(ncol(counts)))]
  given <- cr_curve(
    d,
    n_boot = 60L,
    seed = 99L,
    person_counts = function(k) counts[k, , drop = FALSE]
  )
  for (a in c("rd_boot", "rr_boot", "rd_death_boot")) {
    expect_identical(attr(given, a), attr(drawn, a), info = a)
  }
  # A subset of the rows takes the counts of its own people.
  young <- cr_rows(d, d$age < 50)
  part <- cr_curve(
    young,
    n_boot = 60L,
    keep_mult = TRUE,
    person_counts = function(k) counts[k, , drop = FALSE]
  )
  its_trials <- levels(factor(young$trial))
  owner <- as.character(young$id[match(its_trials, young$trial)])
  expect_identical(attr(part, "mult_comparator"), unname(counts[, owner]))
})

test_that("counts from outside that lack a person are an error", {
  d <- cr_equal("outcome", TRUE)
  short <- function(k) cr_once(d)(k)[, -1L, drop = FALSE]
  expect_error(
    cr_curve(d, person_counts = short),
    "one named column per person"
  )
})

# The trial of one edited panel.
cr_edited <- function(value, design = cr_design()) {
  d <- data.table::copy(cr_panel("itt")$data)
  data.table::set(d, j = "event_death", value = value)
  return(TTEEnrollment$new(d, design, data_level = "trial"))
}

test_that("a panel without event_death stops when the design names a death column", {
  old <- cr_edited(NULL)
  expect_error(old$risk_difference("ipw_trunc", n_boot = 2), "'event_death'")
  expect_error(old$survival_curve("ipw_trunc"), "'event_death'")
  # A design that names no death column has no death to show.
  no_key <- cr_edited(NULL, cr_design(NULL))
  expect_identical(max(no_key$survival_curve("ipw_trunc")$risk_death), 0)
})

test_that("event_death holds 0 and 1 only", {
  expect_error(
    cr_edited(2L)$risk_difference("ipw_trunc", n_boot = 2),
    "0/1 indicator"
  )
})

test_that("one row with an outcome and a competing death stops", {
  expect_error(
    cr_edited(1L)$risk_difference("ipw_trunc", n_boot = 2),
    "both 'event' and 'event_death'"
  )
})

# Every argument, assigned name and loop variable of a function.
cr_local_names <- function(e) {
  if (is.function(e)) {
    return(unique(c(names(formals(e)), cr_local_names(body(e)))))
  }
  out <- character(0)
  head <- if (is.call(e) && is.name(e[[1]])) as.character(e[[1]]) else ""
  if (head %in% c("<-", "<<-", "for") && is.name(e[[2]])) {
    out <- as.character(e[[2]])
  }
  if (head == "function") {
    out <- names(e[[2]])
  }
  for (i in seq_along(e)) {
    if (is.call(e[[i]]) || is.pairlist(e[[i]])) {
      out <- c(out, cr_local_names(e[[i]]))
    }
  }
  return(unique(out))
}

test_that("a panel column named after any local variable changes no risk", {
  trial <- cr_panel("pp")
  ns <- asNamespace("swereg")
  fns <- c(
    grep("^\\.tte_(rd|risk)_", ls(ns, all.names = TRUE), value = TRUE),
    ".rd_surv_batch",
    ".tte_est_survival_curve",
    ".tte_est_risk_difference",
    ".tte_span_risk_sets",
    ".tte_span_index",
    ".tte_interval_start"
  )
  fns <- fns[vapply(mget(fns, envir = ns), is.function, logical(1))]
  cols <- unique(unlist(lapply(mget(fns, envir = ns), cr_local_names)))
  cols <- setdiff(cols, c(names(trial$data), "..."))
  expect_true(all(c("deaths", "cell", "arms", "counts", "risk") %in% cols))
  both <- function(d) {
    x <- TTEEnrollment$new(d, cr_design(), data_level = "trial")
    return(list(
      rd = as.list(x$risk_difference(CR_WEIGHT[["pp"]], n_boot = 5, seed = 1)),
      curve = as.list(x$survival_curve(CR_WEIGHT[["pp"]]))
    ))
  }
  want <- both(data.table::copy(trial$data))
  for (value in list(99, TRUE, FALSE, "z")) {
    d <- data.table::copy(trial$data)
    for (nm in cols) {
      data.table::set(d, j = nm, value = value)
    }
    expect_identical(both(d), want, info = format(value))
  }
})


# `d` with one column of `value` for each local name of the functions `fns`, apart
# from the columns that `d` has.
cr_with_locals <- function(d, fns, value) {
  d <- data.table::copy(d)
  cols <- unlist(lapply(
    mget(fns, envir = asNamespace("swereg")),
    cr_local_names
  ))
  for (nm in setdiff(cols, c(names(d), "..."))) {
    data.table::set(d, j = nm, value = value)
  }
  return(d)
}

CR_MASK_VALUES <- list(99, TRUE, FALSE, "z")

# The drawn data of the curve panel and of the numbers at risk.
cr_built <- function(p) {
  return(lapply(1:2, function(k) {
    built <- ggplot2::ggplot_build(p[[k]])
    return(list(
      data = built$data,
      breaks = built$layout$panel_params[[1]]$x$breaks
    ))
  }))
}

# The largest layer of each of the two panels: the plot holds data.
cr_layer_rows <- function(built) {
  return(vapply(
    built,
    function(p) max(vapply(p$data, nrow, integer(1))),
    integer(1)
  ))
}

# The curve of the per-protocol panel with its two arm labels, and with the time
# column under the name `time_var`.
cr_plot_curve <- function(time_var = "tstop") {
  curve <- data.table::copy(
    cr_panel("pp")$survival_curve(CR_WEIGHT[["pp"]])
  )
  data.table::set(
    curve,
    j = "group",
    value = ifelse(curve$exposed, "Intervention", "Comparator")
  )
  data.table::setnames(curve, "tstop", time_var)
  return(curve)
}

test_that("no column of the curve masks a local variable of .render_survival_curve()", {
  drawn <- function(curve, time_var) {
    return(tryCatch(
      cr_built(swereg:::.render_survival_curve(
        curve,
        time_var,
        scale = "cumulative_failure",
        horizon_weeks = 12,
        follow_up = 24
      )),
      error = conditionMessage
    ))
  }
  want <- drawn(cr_plot_curve(), "tstop")
  for (value in CR_MASK_VALUES) {
    d <- cr_with_locals(cr_plot_curve(), ".render_survival_curve", value)
    expect_identical(drawn(d, "tstop"), want, info = format(value))
  }
  # The time column has the name that the design gives it.
  for (nm in c("time_var", "times", "horizon_weeks", "tt", "stop_time")) {
    expect_identical(drawn(cr_plot_curve(nm), nm), want, info = nm)
  }
  expect_gt(min(cr_layer_rows(want)), 10L)
})

test_that("no column of the curve masks a local variable of .tte_survival_save_plot()", {
  real <- swereg:::.render_survival_curve
  drawn <- function(curve, tvar = "exposed") {
    plot <- NULL
    testthat::local_mocked_bindings(
      .render_survival_curve = function(...) {
        plot <<- real(...)
        return(plot)
      },
      .package = "swereg"
    )
    data.table::setnames(curve, "exposed", tvar)
    group <- tryCatch(
      swereg:::.tte_survival_save_plot(
        curve,
        tvar,
        "tstop",
        withr::local_tempfile(fileext = ".png"),
        title = NULL,
        subtitle = NULL,
        ylim = NULL,
        arm_labels = NULL,
        scale = "survival"
      )$group,
      error = conditionMessage
    )
    return(list(group = group, built = try(cr_built(plot), silent = TRUE)))
  }
  plain <- function() {
    data.table::copy(cr_panel("pp")$survival_curve(CR_WEIGHT[["pp"]]))
  }
  want <- drawn(plain())
  for (value in CR_MASK_VALUES) {
    d <- cr_with_locals(plain(), ".tte_survival_save_plot", value)
    expect_identical(drawn(d), want, info = format(value))
  }
  # The treatment column has the name that the design gives it.
  for (nm in c("tvar", "tv", "int_lab", "cmp_lab", "labs")) {
    expect_identical(drawn(plain(), nm), want, info = nm)
  }
  expect_setequal(want$group, c("Intervention", "Comparator"))
  expect_gt(min(cr_layer_rows(want$built)), 10L)
})

test_that("no stored column masks a local variable of .plan_export_survival_image()", {
  rd <- cr_panel("pp")$risk_difference(CR_WEIGHT[["pp"]], n_boot = 2, seed = 1)
  combo <- list(estimand = "pp", weights = "truncated")
  curves <- rbind(
    swereg:::.acc_curve_rows("ETT1", combo, rd),
    swereg:::.acc_curve_rows("ETT2", combo, rd)
  )
  estimates <- data.table::data.table(
    ett_id = c("ETT1", "ETT2"),
    estimand = "pp",
    horizon_reportable_weeks = c(12, 24)
  )
  ett <- data.table::data.table(outcome_name = "Stroke", follow_up = 24)
  real <- swereg:::.render_survival_curve
  drawn <- function(change) {
    plot <- NULL
    testthat::local_mocked_bindings(
      .render_survival_curve = function(...) {
        plot <<- real(...)
        return(plot)
      },
      .package = "swereg"
    )
    return(tryCatch(
      {
        swereg:::.plan_export_survival_image(
          spec = list(),
          dir = withr::local_tempdir(),
          base = "figure",
          est = "pp",
          ett_row = change(ett),
          id_ett = "ETT1",
          curves = change(curves),
          est_all = change(estimates),
          arms = list(intervention = "New", comparator = "Old"),
          ylim_plot = NULL
        )
        cr_built(plot)
      },
      error = conditionMessage
    ))
  }
  want <- drawn(identity)
  for (value in CR_MASK_VALUES) {
    got <- drawn(function(d) {
      return(cr_with_locals(d, ".plan_export_survival_image", value))
    })
    expect_identical(got, want, info = format(value))
  }
  expect_gt(min(cr_layer_rows(want)), 10L)
})

test_that("no column of a curve masks a local variable of the functions that store it", {
  fns <- c(
    ".s3_rd_result",
    ".forest_rd_row",
    ".tte_rd_withhold_rows",
    ".acc_curve_rows",
    ".acc_risk_fields"
  )
  stored <- function(curve) {
    return(tryCatch(
      {
        res <- swereg:::.tte_horizon_withhold(
          swereg:::.s3_rd_result("rd_pp_trunc", curve, "ETT1", "tstop"),
          "pp",
          list(status = "below minimum-events rule: x", reportable_weeks = 10)
        )
        combo <- list(estimand = "pp", weights = "truncated")
        list(
          row = as.list(res$rd_pp_trunc),
          fields = as.list(swereg:::.acc_risk_fields(res$rd_pp_trunc)),
          curves = as.list(
            swereg:::.acc_curve_rows("ETT1", combo, res$rd_curve_pp_trunc)
          )
        )
      },
      error = conditionMessage
    ))
  }
  plain <- function() {
    return(cr_panel("pp")$risk_difference(
      CR_WEIGHT[["pp"]],
      n_boot = 2,
      seed = 1
    ))
  }
  want <- stored(plain())
  expect_length(want$curves$risk, 48L)
  for (value in CR_MASK_VALUES) {
    d <- cr_with_locals(plain(), fns, value)
    data.table::setattr(d, "conf_level", 0.95)
    expect_identical(stored(d), want, info = format(value))
  }
})


# ---------------------------------------------------------------------------
# 8b. The names of the design columns
# ---------------------------------------------------------------------------

# A user names the design columns. Such a name survives when swereg builds a new
# table, where an extra column of the panel does not. Each test below gives one
# design column the name of each local variable of a function, one at a time, and
# compares the values with those under the usual names.

# The local names of the functions `fns`, without the names in `taken`.
cr_names_of <- function(fns, taken = character(0)) {
  out <- unlist(lapply(
    mget(fns, envir = asNamespace("swereg")),
    cr_local_names
  ))
  return(setdiff(out, c(taken, "...")))
}

# The columns that swereg writes beside the treatment and the time column. A
# design column cannot have one of these names, so no test gives it one.
CR_CURVE_COLUMNS <- c(
  "events",
  "at_risk",
  "n_persons_at_risk",
  "hazard",
  "surv",
  "events_death",
  "hazard_death",
  "risk",
  "risk_death",
  "group"
)

# The fields of the design that name a column, with the usual names.
CR_ROLES <- c(
  person_id_var = "id",
  id_var = "enrollment_person_trial_id",
  treatment_var = "exposed",
  tstart_var = "tstart",
  tstop_var = "tstop"
)

# The panel, the design and the weight name, where the column `from` is `to`.
cr_named <- function(from = "tstop", to = "tstop") {
  d <- data.table::copy(cr_panel("pp")$data)
  data.table::setnames(d, CR_WEIGHT[["pp"]], "w0")
  now <- c(CR_ROLES, weight = "w0")
  now[now == from] <- to
  data.table::setnames(d, from, to)
  design <- cr_design()
  for (role in names(CR_ROLES)) {
    design[[role]] <- now[[role]]
  }
  return(list(data = d, design = design, now = now))
}

# The value of `run()` for each name, where the column `from` has that name. The
# value is the message when the run stops.
cr_under_names <- function(from, names, run) {
  return(lapply(stats::setNames(nm = names), function(to) {
    return(tryCatch(run(cr_named(from, to), to), error = conditionMessage))
  }))
}

# A result table as a list without its names, so a renamed column compares.
cr_values <- function(x) unname(as.list(x))

# The names under which `got` differs from `want`.
cr_masked <- function(got, want) {
  return(names(got)[!vapply(got, identical, logical(1), want)])
}

# `run()` for each column that a user can name, and each of its `names`.
cr_masked_roles <- function(names_of, run, columns = c(CR_ROLES, "w0")) {
  out <- character(0)
  for (from in columns) {
    names <- setdiff(names_of(from), names(cr_named()$data))
    stopifnot(length(names) > 0L)
    want <- run(cr_named(), from)
    stopifnot(!is.character(want))
    bad <- cr_masked(cr_under_names(from, names, run), want)
    out <- c(out, sprintf("%s as %s", rep(from, length(bad)), bad))
  }
  return(out)
}

cr_path_functions <- function() {
  return(c(
    grep(
      "^\\.tte_risk_",
      ls(asNamespace("swereg"), all.names = TRUE),
      value = TRUE
    ),
    ".rd_surv_batch",
    ".tte_est_survival_curve",
    ".tte_est_risk_difference",
    ".tte_rd_curve",
    ".tte_rd_arm_matrices",
    ".tte_rd_person_trials",
    ".tte_rd_first_events",
    ".tte_rd_estimate",
    ".tte_span_risk_sets",
    ".tte_interval_start"
  ))
}

test_that("no design column masks a local variable of .tte_est_survival_curve()", {
  run <- function(x, to) {
    trial <- TTEEnrollment$new(x$data, x$design, data_level = "trial")
    return(cr_values(trial$survival_curve(x$now[["weight"]])))
  }
  # The names of every function on the path, `.tte_risk_add_columns()` included.
  masked <- cr_masked_roles(
    function(from) cr_names_of(cr_path_functions(), CR_CURVE_COLUMNS),
    run
  )
  expect_identical(masked, character(0))
})

test_that("no design column masks a local variable of .tte_est_risk_difference()", {
  run <- function(x, to) {
    trial <- TTEEnrollment$new(x$data, x$design, data_level = "trial")
    return(cr_values(
      trial$risk_difference(x$now[["weight"]], n_boot = 2, seed = 1)
    ))
  }
  masked <- cr_masked_roles(
    function(from) cr_names_of(".tte_est_risk_difference"),
    run
  )
  expect_identical(masked, character(0))
})

test_that("no design column masks a local variable of .tte_rd_curve()", {
  run <- function(x, to) {
    withr::local_seed(1)
    return(cr_values(swereg:::.tte_rd_curve(
      data = x$data,
      person_id_var = x$now[["person_id_var"]],
      id_var = x$now[["id_var"]],
      treatment_var = x$now[["treatment_var"]],
      time_var = x$now[["tstop_var"]],
      weight_col = x$now[["weight"]],
      n_boot = 2L,
      tstart_var = x$now[["tstart_var"]]
    )))
  }
  masked <- cr_masked_roles(
    function(from) cr_names_of(cr_path_functions()),
    run
  )
  expect_identical(masked, character(0))
})

test_that("no design column masks a local variable of .tte_risk_deaths()", {
  run <- function(x, to) {
    # The name of the death column is a text here. It gets each name too.
    return(list(swereg:::.tte_risk_deaths(x$data, x$data[["event"]], to)))
  }
  masked <- cr_masked_roles(
    function(from) cr_names_of(".tte_risk_deaths"),
    run
  )
  expect_identical(masked, character(0))
})

# The table that `.tte_risk_add_columns()` receives, built as
# `.tte_est_survival_curve()` builds it, with the two names of the user.
cr_risk_sets <- function(tvar = "exposed", time_var = "tstop") {
  d <- cr_panel("pp")$data
  curve <- swereg:::.tte_span_risk_sets(
    arm = d$exposed,
    person = d$id,
    weight = d[[CR_WEIGHT[["pp"]]]],
    event = d$event,
    tstart = d$tstart,
    tstop = d$tstop,
    times = sort(unique(d$tstop))
  )
  data.table::setnames(curve, c("arm", "time"), c(tvar, time_var))
  data.table::setkeyv(curve, c(tvar, time_var))
  return(curve)
}

test_that("no design column masks a local variable of .tte_risk_add_columns()", {
  add <- function(tvar = "exposed", time_var = "tstop") {
    curve <- cr_risk_sets(tvar, time_var)
    # One weighted death in each arm at each time.
    return(tryCatch(
      cr_values(swereg:::.tte_risk_add_columns(curve, rep(1, nrow(curve)), 2L)),
      error = conditionMessage
    ))
  }
  names <- cr_names_of(".tte_risk_add_columns", CR_CURVE_COLUMNS)
  expect_true(all(c("empty", "by_arm", "risks", "curve") %in% names))
  names <- stats::setNames(nm = names)
  want <- add()
  masked_treatment <- cr_masked(
    lapply(names, function(nm) add(tvar = nm)),
    want
  )
  expect_identical(masked_treatment, character(0))
  masked_time <- cr_masked(lapply(names, function(nm) add(time_var = nm)), want)
  expect_identical(masked_time, character(0))
})

test_that("a design column named after a column that swereg writes changes no other value", {
  # The four columns of the curve that are new with the competing event. The
  # written column wins: the table then has no arm or no time column, as at 27.3.47
  # for `surv`. The values of the other columns stay.
  value <- c("events", "at_risk", "n_persons_at_risk", "hazard", "surv")
  new <- c("events_death", "hazard_death", "risk", "risk_death")
  run <- function(x, to) {
    trial <- TTEEnrollment$new(x$data, x$design, data_level = "trial")
    curve <- trial$survival_curve(x$now[["weight"]])
    return(as.list(curve)[c(value, new)])
  }
  want <- run(cr_named(), "")
  for (from in c("exposed", "tstop")) {
    got <- cr_under_names(from, new, run)
    expect_identical(cr_masked(got, want), character(0), info = from)
  }
})

test_that("neither name of the user masks a local variable of .tte_survival_save_plot()", {
  real <- swereg:::.render_survival_curve
  drawn <- function(tvar = "exposed", time_var = "tstop") {
    plot <- NULL
    testthat::local_mocked_bindings(
      .render_survival_curve = function(...) {
        plot <<- real(...)
        return(plot)
      },
      .package = "swereg"
    )
    curve <- data.table::copy(cr_panel("pp")$survival_curve(CR_WEIGHT[["pp"]]))
    data.table::setnames(curve, c("exposed", "tstop"), c(tvar, time_var))
    return(tryCatch(
      {
        group <- swereg:::.tte_survival_save_plot(
          curve,
          tvar,
          time_var,
          withr::local_tempfile(fileext = ".png"),
          title = NULL,
          subtitle = NULL,
          ylim = NULL,
          arm_labels = NULL,
          scale = "survival"
        )$group
        list(group = group, built = cr_built(plot))
      },
      error = conditionMessage
    ))
  }
  names <- cr_names_of(".tte_survival_save_plot", CR_CURVE_COLUMNS)
  names <- stats::setNames(nm = names)
  want <- drawn()
  masked_treatment <- cr_masked(lapply(names, function(nm) drawn(nm)), want)
  expect_identical(masked_treatment, character(0))
  masked_time <- cr_masked(
    lapply(names, function(nm) drawn(time_var = nm)),
    want
  )
  expect_identical(masked_time, character(0))
})

test_that("neither name of the user masks a local variable of .render_survival_curve()", {
  drawn <- function(tvar = "exposed", time_var = "tstop") {
    curve <- cr_plot_curve(time_var)
    data.table::setnames(curve, "exposed", tvar)
    return(tryCatch(
      cr_built(swereg:::.render_survival_curve(
        curve,
        time_var,
        scale = "cumulative_failure",
        horizon_weeks = 12,
        follow_up = 24
      )),
      error = conditionMessage
    ))
  }
  names <- cr_names_of(".render_survival_curve", CR_CURVE_COLUMNS)
  names <- stats::setNames(nm = c(names, "stop_time", "plot_y"))
  want <- drawn()
  masked_treatment <- cr_masked(lapply(names, function(nm) drawn(nm)), want)
  expect_identical(masked_treatment, character(0))
  masked_time <- cr_masked(
    lapply(names, function(nm) drawn(time_var = nm)),
    want
  )
  expect_identical(masked_time, character(0))
})

# The curve of `$risk_difference()` with the time column under the name `nm`, and
# `run()` on it for each local name of the function `fn`.
cr_masked_time <- function(fn, run) {
  one <- function(nm) {
    curve <- cr_panel("pp")$risk_difference(
      CR_WEIGHT[["pp"]],
      n_boot = 2,
      seed = 1
    )
    data.table::setnames(curve, "tstop", nm)
    return(tryCatch(run(curve, nm), error = conditionMessage))
  }
  names <- cr_names_of(fn, swereg:::.ACC_CURVE_KNOWN_COLS)
  stopifnot(length(names) > 0L)
  want <- one("tstop")
  stopifnot(!is.character(want))
  return(cr_masked(lapply(stats::setNames(nm = names), one), want))
}

test_that("the time column masks no local variable of .tte_rd_withhold_rows()", {
  masked <- cr_masked_time(".tte_rd_withhold_rows", function(curve, nm) {
    rows <- curve[[nm]] > 10
    return(cr_values(swereg:::.tte_rd_withhold_rows(curve, rows, "withheld")))
  })
  expect_identical(masked, character(0))
})

test_that("the time column masks no local variable of .forest_rd_row()", {
  masked <- cr_masked_time(".forest_rd_row", function(curve, nm) {
    return(as.list(swereg:::.forest_rd_row("ETT1", curve, nm)))
  })
  expect_identical(masked, character(0))
})

test_that("the time column masks no local variable of .s3_rd_result()", {
  masked <- cr_masked_time(".s3_rd_result", function(curve, nm) {
    return(lapply(
      swereg:::.s3_rd_result("rd_pp_trunc", curve, "ETT1", nm),
      cr_values
    ))
  })
  expect_identical(masked, character(0))
})

test_that("the time column masks no local variable of .acc_curve_rows()", {
  combo <- list(estimand = "pp", weights = "truncated")
  masked <- cr_masked_time(".acc_curve_rows", function(curve, nm) {
    return(as.list(swereg:::.acc_curve_rows("ETT1", combo, curve)))
  })
  expect_identical(masked, character(0))
})


# ---------------------------------------------------------------------------
# 9. A plan through s1, s2 and s3
# ---------------------------------------------------------------------------

cr_plan <- function(env = parent.frame()) {
  sk <- ttm_skeleton("A", n_persons = 600L, seed = 11L)
  weeks <- sort(unique(sk$isoyearweek))
  week <- match(sk$isoyearweek, weeks)
  # Every 4th person dies in a week that depends on the id.
  last <- 30L + (sk$id * 37L) %% (length(weeks) - 30L)
  dies <- sk$id %% 4L == 0L
  data.table::set(sk, j = "rd_death_any_cause", value = dies & week == last)
  sk <- cr_rows(sk, !dies | week <= last)
  data.table::setkeyv(sk, c("id", "isoyearweek"))
  root <- withr::local_tempdir(.local_envir = env)
  dirs <- file.path(root, c("spec", "tteplan", "results", "meta"))
  for (dd in dirs) {
    dir.create(dd)
  }
  skel_path <- file.path(dirs[2], "skel_a.qs2")
  qs2::qs_save(sk, skel_path)
  ttm_write_spec(
    file.path(dirs[1], "spec_v001.yaml"),
    "crplan",
    "rd_age_continuous",
    admin = max(weeks)
  )
  plan <- suppressMessages(swereg::tteplan_from_spec_and_registrystudy(
    study = list(skeleton_files = skel_path, data_meta_dir = dirs[4]),
    candidate_dir_spec = dirs[1],
    candidate_dir_tteplan = dirs[2],
    candidate_dir_results = dirs[3],
    spec_version = "v001",
    check_skeletons = FALSE
  ))
  dev_path <- ttm_dev_path()
  invisible(utils::capture.output(
    suppressWarnings({
      plan$s1_generate_enrollments_and_ipw(
        n_workers = 1L,
        swereg_dev_path = dev_path,
        check_skeletons = FALSE
      )
      plan$s2_generate_analysis_files_and_ipcw_pp(
        n_workers = 1L,
        swereg_dev_path = dev_path
      )
      plan$s3_analyze(n_workers = 1L, swereg_dev_path = dev_path)
    }),
    type = "output"
  ))
  return(plan)
}

# One plan for the tests below.
cr_the_plan <- function() {
  for (p in c("yaml", "qs2", "batchit", "mgcv")) {
    skip_if_not_installed(p)
  }
  if (is.null(CR_CACHE$plan)) {
    CR_CACHE$plan <- cr_plan(env = testthat::teardown_env())
  }
  return(CR_CACHE$plan)
}

CR_COMBOS <- list(
  list(
    estimand = "pp",
    weights = "truncated",
    col = "analysis_weight_pp_trunc"
  ),
  list(estimand = "pp", weights = "untruncated", col = "analysis_weight_pp"),
  list(estimand = "itt", weights = "truncated", col = "ipw_trunc"),
  list(estimand = "itt", weights = "untruncated", col = "ipw")
)

# `$risk_difference()` on the analysis file of the first analysis of the plan,
# with the settings of s3.
cr_plan_want <- function(plan, combo) {
  file <- if (combo$estimand == "pp") {
    plan$ett$file_analysis[1]
  } else {
    plan$ett$file_analysis_itt[1]
  }
  trial <- swereg::qs2_read(file.path(plan$dir_tteplan, file))
  return(trial$risk_difference(combo$col, n_boot = 500, seed = 1))
}

# The rows of one accessor table for one combination of the first analysis.
cr_plan_rows <- function(plan, d, combo) {
  return(cr_rows(
    d,
    d$ett_id == plan$ett$ett_id[1] &
      d$estimand == combo$estimand &
      d$weights == combo$weights
  ))
}

test_that("get_estimates() returns each risk field of both estimands and weights", {
  plan <- cr_the_plan()
  # Each accessor column, and the column of `$risk_difference()` it holds.
  columns <- c(
    risk_int = "risk_intervention",
    risk_cmp = "risk_comparator",
    rr = "rr",
    rr_lo = "rr_lo",
    rr_hi = "rr_hi",
    rr_status = "rr_status",
    risk_death_int = "risk_death_intervention",
    risk_death_cmp = "risk_death_comparator",
    rd_death = "rd_death",
    rd_death_lo = "rd_death_lo",
    rd_death_hi = "rd_death_hi",
    rd_death_status = "rd_death_status"
  )
  for (combo in CR_COMBOS) {
    row <- as.list(cr_plan_rows(plan, plan$get_estimates(), combo))
    want <- lapply(as.list(cr_plan_want(plan, combo)), utils::tail, 1L)
    for (nm in names(columns)) {
      expect_identical(
        row[[nm]],
        want[[columns[[nm]]]],
        info = paste(combo$estimand, combo$weights, nm)
      )
    }
    # Ten numbers that differ, so no two fields can stand in for each other.
    numbers <- unlist(row[setdiff(
      names(columns),
      c("rr_status", "rd_death_status")
    )])
    expect_identical(anyDuplicated(numbers), 0L)
    expect_false(anyNA(numbers))
  }
})

test_that("get_curves() returns both risks of each arm at each stop time", {
  plan <- cr_the_plan()
  for (combo in CR_COMBOS) {
    got <- cr_plan_rows(plan, plan$get_curves(), combo)
    want <- cr_plan_want(plan, combo)
    for (arm in c("intervention", "comparator")) {
      x <- cr_rows(got, got$arm == arm)
      for (nm in c("risk", "risk_death")) {
        expect_identical(
          x[[nm]],
          want[[paste0(nm, "_", arm)]],
          info = paste(combo$estimand, combo$weights, nm, arm)
        )
      }
    }
  }
})

test_that("s3 stores no replicate matrix", {
  stored <- cr_the_plan()$results_ett[[1]]$rd_curve_pp_trunc
  for (a in c("rd_boot", "rr_boot", "rd_death_boot")) {
    expect_null(attr(stored, a), info = a)
  }
})

cr_manifest <- function(plan) {
  return(list(list(
    type = "survival",
    enrollment = plan$ett$enrollment_id[1],
    outcome = plan$ett$outcome_var[1],
    follow_up = plan$ett$follow_up[1],
    age_group = plan$ett$age_group[1],
    estimands = "pp"
  )))
}

test_that("the exported figure draws the stored risk of each arm under its label", {
  plan <- cr_the_plan()
  drawn <- NULL
  real <- swereg:::.render_survival_curve
  testthat::local_mocked_bindings(
    .render_survival_curve = function(curve, ...) {
      drawn <<- data.table::copy(curve)
      return(real(curve = curve, ...))
    },
    .package = "swereg"
  )
  suppressMessages(plan$export(cr_manifest(plan), withr::local_tempdir()))
  stored <- plan$results_ett[[1]]$rd_curve_pp_trunc
  labels <- c(intervention = "Treated", comparator = "Control")
  expect_setequal(drawn$group, labels)
  for (arm in names(labels)) {
    x <- cr_rows(drawn, drawn$group == labels[[arm]])
    risk <- stored[[paste0("risk_", arm)]]
    expect_identical(x$follow_up_interval, as.numeric(stored$tstop), info = arm)
    expect_equal(1 - x$surv, risk, tolerance = 1e-12, info = arm)
  }
  # The two arms differ, so a swap of the labels is visible.
  expect_gt(max(abs(stored$risk_comparator - stored$risk_intervention)), 0.001)
})

test_that("the exported figure refuses a curve without a competing-event risk", {
  plan <- cr_the_plan()
  old <- plan$clone()
  results <- old$results_ett
  curve <- data.table::copy(results[[1]]$rd_curve_pp_trunc)
  for (nm in c("risk_comparator", "risk_intervention")) {
    data.table::set(curve, j = nm, value = NULL)
  }
  results[[1]]$rd_curve_pp_trunc <- curve
  old$results_ett <- results
  expect_error(
    old$export(cr_manifest(plan), withr::local_tempdir()),
    "no risk with death as a competing"
  )
})


# ---------------------------------------------------------------------------
# 10. What the figure and the documents say
# ---------------------------------------------------------------------------

test_that("neither figure calls the share without the outcome survival", {
  curve <- cr_panel("pp")$survival_curve(CR_WEIGHT[["pp"]])
  data.table::set(
    curve,
    j = "group",
    value = ifelse(curve$exposed, "Intervention", "Comparator")
  )
  label <- function(scale) {
    return(
      ggplot2::get_labs(
        swereg:::.render_survival_curve(curve, "tstop", scale = scale)
      )$y
    )
  }
  expect_identical(
    label("cumulative_failure"),
    "Weighted cumulative incidence of the outcome"
  )
  expect_identical(
    label("survival"),
    "Weighted share without the outcome (1 minus the risk)"
  )
})

# Each generated document as one string: the SAP, the methods text, the results
# text and the OSF form at each stage that writes them, the TARGET checklist and
# the target trial protocol table.
cr_documents <- function(env = parent.frame()) {
  docs <- doc_every_text(env = env)
  plan <- doc_plan(env = env)
  docs$checklist <- utils::capture.output(plan$print_target_checklist())
  docs$protocol_table <- unlist(plan$get_protocol_table(plan$ett$ett_id[1]))
  return(lapply(docs, function(x) {
    return(gsub("[[:space:]]+", " ", paste(x, collapse = " ")))
  }))
}

test_that("each generated document says that death is a competing event", {
  docs <- cr_documents()
  expect_length(docs, 9L)
  for (nm in names(docs)) {
    expect_match(docs[[nm]], "competing event", fixed = TRUE, info = nm)
    for (old in c("censored at death", "net risk", "one minus")) {
      expect_no_match(docs[[nm]], old, fixed = TRUE)
    }
  }
})

test_that("each generated document says that the risk difference is a total effect", {
  docs <- cr_documents()
  for (nm in names(docs)) {
    expect_match(docs[[nm]], "total effect", fixed = TRUE, info = nm)
  }
})

test_that("each generated document says that the effect includes one through death", {
  docs <- cr_documents()
  for (nm in names(docs)) {
    expect_match(
      docs[[nm]],
      "includes an effect (of the treatment )?through death",
      info = nm
    )
  }
})

test_that("each document that lists the stops of follow-up lists death", {
  docs <- cr_documents()
  stops <- c(
    osf_feasibility = "the outcome; death; loss to follow-up",
    sap_feasibility = "Follow-up ends at the earliest of the outcome, death, loss",
    methods_feasibility = "Follow-up ended at the earliest of the outcome, death, loss",
    checklist = "outcome event, death, loss to follow-up, the administrative end",
    protocol_table = "earliest of the outcome event, death, loss to follow-up"
  )
  for (nm in names(stops)) {
    expect_match(docs[[nm]], stops[[nm]], fixed = TRUE, info = nm)
  }
  # Item 7 of the checklist, beside item 6d above.
  expect_match(
    docs$checklist,
    "outcome event, death, loss to follow-up, administrative censoring",
    fixed = TRUE
  )
  # The table of the target trial in the SAP.
  expect_match(
    docs$sap_feasibility,
    "until the earliest of the outcome, death, loss to follow-up",
    fixed = TRUE
  )
})

test_that("the SAP leaves deaths out of the rows of the censoring models", {
  docs <- cr_documents()
  expect_match(
    docs$sap_feasibility,
    "The loss model uses the intervals without an outcome or a death.",
    fixed = TRUE
  )
  expect_match(
    docs$sap_feasibility,
    "The deviation model uses the intervals without an outcome, a death or loss to follow-up.",
    fixed = TRUE
  )
  # The methods text leaves these rows to the article that it links to.
  expect_match(
    docs$methods_feasibility,
    "articles/tte-weights.html",
    fixed = TRUE
  )
  for (key in c("article_loss", "article_protocol_deviation")) {
    expect_true(any(grepl(
      paste0('doc_paragraph("', key, '")'),
      readLines(file.path(val_package_root(), "vignettes", "tte-weights.Rmd")),
      fixed = TRUE
    )))
  }
  expect_match(
    swereg:::.doc_paragraph("article_loss"),
    "the rows without an outcome and without a competing death",
    fixed = TRUE
  )
})
