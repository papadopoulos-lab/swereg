# Weekly histories with a known truth, for clone-censor-weight. The generator and
# the truth call no swereg function. ccw_replicate() at the end runs the engine.
#
# Week 0 is the first week of the first enrollment period, and w = 4. In each
# week the order is: loss, treatment, outcome, death. All depend on Z and M of
# the week before. Then Z and M get their new values.
#
#   X  a baseline risk factor.
#   Z  a risk factor that changes in the last week of each period, so all weeks
#      of an enrollment period have the same value for the start of treatment.
#      It raises the start, the stop, the loss, the outcome and the death.
#   M  a side effect that only treated women get, in any week. It raises the
#      stop and the outcome. It can come between the start and time zero.
#   e  the treated week, 1 for the start week.
#   S  0 never treated, 1 first course, 2 off treatment, 3 restarted.
#
# Treatment, M and S change the outcome, death and loss from the fifth week after
# the start only. The first four weeks can lie before time zero. So treatment does
# not change who reaches time zero, which is a condition of the method.

ccw_scenario <- function(name) {
  main <- list(
    n = 10000L,
    periods = 6L,
    weeks = 60L,
    min_weeks = c(12L, 36L),
    # More women start in later periods, up to the last enrollment period.
    start = function(X, Z, week) {
      -5 + 0.5 * X + 0.8 * Z + 0.01 * pmin(week, 24)
    },
    stop = function(e, X, Z, M) {
      -4.2 + 0.3 * X + 0.6 * Z + 1.2 * M + 0.5 * exp(-e / 10)
    },
    restart = 0.03,
    loss = function(X, Z, S) -6.5 + 0.3 * X + 0.5 * Z + 0.3 * (S == 3),
    outcome = function(X, Z, M, on) {
      -6.2 + 0.7 * X + 0.9 * Z + 0.8 * M - 0.6 * on
    },
    death = function(X, Z) -7.8 + 0.6 * X + 0.8 * Z,
    # The effect of treatment on Z, and an addition to the outcome in each
    # calendar week.
    z_effect = -0.5,
    trend = function(week) 0 * week,
    # Comparators for each starter, and the last week under study.
    ratio = 2,
    last_week = NULL
  )
  # Two versions of cell C share all but the risk late in the calendar.
  late <- function(rise) {
    force(rise)
    list(
      # A peak of starts around week 18: 1 in 200 women a week becomes 1 in 30.
      start = function(X, Z, week) {
        -5.2 + 1.8 * exp(-((week - 18) / 8)^2 / 2) + 0.5 * X + 0.8 * Z
      },
      # The outcome is more common early in the calendar. From week 40 on it is
      # constant (C), or it rises (C_late).
      trend = function(week) {
        0.4 * (1 - pmin(week, 40) / 40) + rise * pmax(week - 40, 0)
      },
      ratio = 10,
      # The first period has 60 weeks of follow-up, and the last one has 40.
      last_week = 63L
    )
  }
  change <- switch(
    name,
    # A stronger side effect than in the other cells. Models that see the values
    # at entry only must give a wrong risk difference in the longest arm.
    A = list(
      stop = function(e, X, Z, M) {
        -4.2 + 0.3 * X + 0.6 * Z + 1.5 * M + 0.5 * exp(-e / 10)
      },
      outcome = function(X, Z, M, on) {
        -6.2 + 0.7 * X + 0.9 * Z + 1.2 * M - 0.6 * on
      }
    ),
    # The first minimum is w + 1. Many women stop after the fourth and the
    # eighth treated week, and many who restart are lost.
    B = list(
      min_weeks = c(5L, 36L),
      stop = function(e, X, Z, M) {
        -4.4 + 0.3 * X + 0.6 * Z + 1.2 * M + 2.5 * (e %in% c(4, 8))
      },
      restart = 0.08,
      loss = function(X, Z, S) -6.5 + 0.3 * X + 0.5 * Z + 2 * (S == 3)
    ),
    C = late(0),
    C_late = late(0.03),
    # Treatment changes nothing but the side effect, which has no consequence for
    # the outcome.
    D = list(
      outcome = function(X, Z, M, on) -6.2 + 0.7 * X + 0.9 * Z,
      z_effect = 0
    ),
    # A risk of about 2.5%, and few women in the long arm. With 1%, some
    # intervals at week 30 were missing, because an arm had no event.
    E = list(
      stop = function(e, X, Z, M) {
        -3.6 + 0.3 * X + 0.6 * Z + 1.2 * M + 0.5 * exp(-e / 10)
      },
      outcome = function(X, Z, M, on) {
        -8.7 + 0.7 * X + 0.9 * Z + 0.8 * M - 0.6 * on
      }
    ),
    # Every confounder has a strong effect on treatment and on the outcome.
    F = list(
      n = 20000L,
      start = function(X, Z, week) {
        -5.3 + 0.8 * X + 1.2 * Z + 0.01 * pmin(week, 24)
      },
      stop = function(e, X, Z, M) {
        -4.5 + 0.6 * X + Z + 1.7 * M + 0.5 * exp(-e / 10)
      },
      outcome = function(X, Z, M, on) {
        -6.6 + 0.9 * X + 1.2 * Z + 1.2 * M - 0.6 * on
      }
    ),
    # A dispensing lasts 13 weeks, so the stops peak at each thirteenth treated
    # week, over the whole first year.
    S = list(
      min_weeks = c(26L, 52L),
      stop = function(e, X, Z, M) {
        -5 + 0.3 * X + 0.6 * Z + 1.2 * M + 2.5 * (e > 0 & e %% 13 == 0)
      }
    ),
    G = list(
      n = 20000L,
      periods = 13L,
      weeks = 312L,
      min_weeks = c(52L, 260L),
      start = function(X, Z, week) {
        -6.5 + 0.5 * X + 0.8 * Z + 0.005 * pmin(week, 52)
      },
      stop = function(e, X, Z, M) {
        -6.2 + 0.3 * X + 0.6 * Z + 1.2 * M + 1.5 * exp(-e / 20)
      },
      restart = 0.01,
      loss = function(X, Z, S) -8 + 0.3 * X + 0.5 * Z + 0.3 * (S == 3),
      outcome = function(X, Z, M, on) {
        -8.4 + 0.7 * X + 0.9 * Z + 0.8 * M - 0.6 * on
      },
      death = function(X, Z) -9.2 + 0.6 * X + 0.8 * Z
    )
  )
  utils::modifyList(main, change)
}

# The probability of Z and of M in week t, given the values before. `on` is
# treatment in week t.
ccw_next_z <- function(X, Z, on, effect) {
  stats::plogis(-1.4 + 0.6 * X + 2.2 * Z + effect * on)
}
ccw_next_m <- function(M, on) {
  on * (0.06 + 0.84 * M) + (1 - on) * 0.6 * M
}
CCW_FIRST_Z <- function(X) 0.2 + 0.2 * X

# The generator ----

# One record for each woman and week, from week -1. With `forced`, the women
# start in the period that begins in calendar week `week0`, and go on for at least
# `forced` weeks (0: never start), without loss. The result is then the week of the
# outcome.
ccw_histories <- function(sc, n = sc$n, forced = NULL, x = NULL, week0 = 0) {
  hit <- function(p) stats::runif(length(p)) < p
  X <- if (is.null(x)) stats::rbinom(n, 1, 0.5) else x$X
  Z <- if (is.null(x)) hit(CCW_FIRST_Z(X)) + 0 else x$Z
  M <- S <- numeric(n)
  e <- numeric(n)
  # The treated week of the start week is 1. since counts on after a stop.
  since <- numeric(n)
  alive <- rep(TRUE, n)
  outcome_week <- rep(Inf, n)
  record <- function(week, y, dead) {
    data.table::data.table(
      id = which(alive),
      t = week,
      tx = (S %in% c(1, 3))[alive],
      untreated_before = (since <= 1)[alive],
      X = X[alive],
      Z = Z[alive],
      M = M[alive],
      y = y[alive],
      dead = dead[alive]
    )
  }
  none <- rep(FALSE, n)
  out <- list(record(-1L, none, none))
  last <- if (is.null(forced)) {
    4L * sc$periods + sc$weeks - 1L
  } else {
    sc$weeks + 3L
  }
  if (!is.null(forced) && forced > 0) {
    # The start week, given a start in the period.
    h <- vapply(
      0:3,
      function(u) stats::plogis(sc$start(X, Z, week0 + u)),
      numeric(n)
    )
    p <- h * cbind(1, t(apply(1 - h, 1, cumprod))[, 1:3])
    p <- t(apply(p, 1, cumsum)) / rowSums(p)
    start_week <- rowSums(stats::runif(n) > p)
  }
  for (week in 0:last) {
    active <- since >= 4
    if (is.null(forced)) {
      alive <- alive & !hit(stats::plogis(sc$loss(X, Z, S * active)))
    }
    u <- stats::runif(n)
    starts <- if (is.null(forced)) {
      S == 0 & u < stats::plogis(sc$start(X, Z, week))
    } else if (forced > 0) {
      S == 0 & week == start_week
    } else {
      none
    }
    stops <- S == 1 & u < stats::plogis(sc$stop(e, X, Z, M))
    if (!is.null(forced)) {
      stops <- stops & e >= forced
    }
    ends <- S == 3 & u < 0.05
    restarts <- S == 2 & u < sc$restart
    S <- ifelse(starts, 1, ifelse(stops | ends, 2, ifelse(restarts, 3, S)))
    e <- ifelse(S == 1, e + 1, e)
    since <- ifelse(S > 0, since + 1, 0)
    on <- S %in% c(1, 3)
    active <- since >= 5
    y <- hit(stats::plogis(
      sc$outcome(X, Z, M * active, on * active) + sc$trend(week0 + week)
    ))
    dead <- !y & hit(stats::plogis(sc$death(X, Z)))
    outcome_week[alive & y] <- week
    if (week %% 4L == 3L) {
      Z <- hit(ccw_next_z(X, Z, on, sc$z_effect)) + 0
    }
    M <- hit(ccw_next_m(M, on)) + 0
    if (is.null(forced)) {
      out[[length(out) + 1L]] <- record(week, y, dead)
    }
    alive <- alive & !y & !dead
    if (!is.null(forced) && week == 3L) {
      reached <- alive
    }
  }
  if (!is.null(forced)) {
    return(list(reached = reached, week = outcome_week - 4))
  }
  data.table::rbindlist(out)
}

# The truth ----

# The risk of the outcome in each week from time zero, for women with X and Z at
# entry into a period that begins in `week0`. m = 0 is never. The recursion holds
# the exact distribution of Z, M and S. A start in week s of the period has the
# probability that the observed starters have. `event` can also be "death", the
# death without the outcome. With an environment `sc$known_risks`, each curve is
# calculated once. Do not change the equations of `sc` after that.
ccw_exact_risk <- function(sc, m, X, Z, week0 = 0, event = "outcome") {
  if (!is.null(sc$known_risks)) {
    # The same few curves return in every data set of a cell.
    name <- paste(m, X, Z, week0, event)
    if (is.null(sc$known_risks[[name]])) {
      plain <- sc
      plain$known_risks <- NULL
      sc$known_risks[[name]] <- ccw_exact_risk(plain, m, X, Z, week0, event)
    }
    return(sc$known_risks[[name]])
  }
  if (m == 0) {
    return(ccw_exact_course(sc, m, X, Z, 0, week0, event))
  }
  h <- stats::plogis(sc$start(X, Z, week0 + 0:3))
  p <- h * c(1, cumprod(1 - h)[1:3])
  risks <- vapply(
    0:3,
    function(s) ccw_exact_course(sc, m, X, Z, s, week0, event),
    numeric(sc$weeks)
  )
  drop(risks %*% (p / sum(p)))
}

ccw_exact_course <- function(sc, m, X, Z, s, week0, event) {
  d <- expand.grid(Z = 0:1, M = 0:1, S = 0:3)
  mass <- as.numeric(d$Z == Z & d$M == 0 & d$S == 0)
  to_z <- lapply(0:1, function(on) ccw_next_z(X, d$Z, on, sc$z_effect))
  to_m <- lapply(0:1, function(on) ccw_next_m(d$M, on))
  risk <- numeric(sc$weeks)
  # `week` counts from the first week of the period, and time zero is week 4.
  for (week in seq(0, sc$weeks + 3)) {
    e <- week - s
    stop <- (e >= m) * stats::plogis(sc$stop(e, X, d$Z, d$M))
    active <- e + 1 >= 5
    after <- numeric(nrow(d))
    for (S1 in 0:3) {
      # The probability to go from S to S1.
      begins <- m > 0 && week == s
      p <- data.table::fcase(
        d$S == 0 , as.numeric(S1 == begins)                              ,
        d$S == 1 , (S1 == 1) * (1 - stop) + (S1 == 2) * stop             ,
        d$S == 2 , (S1 == 3) * sc$restart + (S1 == 2) * (1 - sc$restart) ,
        d$S == 3 , (S1 == 3) * 0.95 + (S1 == 2) * 0.05
      )
      now <- mass * p
      on <- S1 %in% c(1, 3)
      y <- stats::plogis(
        sc$outcome(X, d$Z, d$M * active, on * active) + sc$trend(week0 + week)
      )
      dead <- (1 - y) * stats::plogis(sc$death(X, d$Z))
      if (week >= 4) {
        p <- if (event == "death") dead else y
        risk[week - 3] <- risk[week - 3] + sum(now * p)
      }
      now <- now * (1 - y - dead)
      for (Z1 in 0:1) {
        pz <- if (week %% 4 == 3) {
          abs(1 - Z1 - to_z[[on + 1]])
        } else {
          d$Z == Z1
        }
        for (M1 in 0:1) {
          cell <- which(d$Z == Z1 & d$M == M1 & d$S == S1)
          pm <- abs(1 - M1 - to_m[[on + 1]])
          after[cell] <- after[cell] + sum(now * pz * pm)
        }
      }
    }
    # The risk is that of the women who reach time zero.
    mass <- if (week < 4) after / sum(after) else after
  }
  cumsum(risk)
}

# The mean exact risk of the sampled woman-trials. `trials` has X, Z and the week
# in which the period begins.
ccw_exact_mean <- function(sc, trials) {
  cells <- trials[, list(n = .N), by = list(X, Z, week0)]
  arms <- c(0L, sc$min_weeks)
  risks <- lapply(arms, function(m) {
    each <- vapply(
      seq_len(nrow(cells)),
      function(i) {
        ccw_exact_risk(sc, m, cells$X[i], cells$Z[i], cells$week0[i])
      },
      numeric(sc$weeks)
    )
    drop(each %*% cells$n) / sum(cells$n)
  })
  stats::setNames(risks, c("never", sc$min_weeks))
}

# The value that an exact engine reaches in a very large sample. Follow-up that
# ends at one calendar date leaves only the early periods in the late weeks, and
# their weekly risks stand for all periods. Without such an end it is the truth.
# `cells` has X, Z, the week in which the period begins, and n woman-trials.
ccw_exact_limit <- function(sc, cells) {
  weeks <- seq_len(sc$weeks)
  end <- if (is.null(sc$last_week)) Inf else sc$last_week - cells$week0 - 3
  followed <- outer(weeks, rep_len(end, nrow(cells)), "<=")
  limits <- lapply(c(0L, sc$min_weeks), function(m) {
    risk <- function(event) {
      mapply(
        function(X, Z, week0) ccw_exact_risk(sc, m, X, Z, week0, event),
        cells$X,
        cells$Z,
        cells$week0
      )
    }
    y <- risk("outcome")
    dead <- risk("death")
    weigh <- function(x) drop((followed * x) %*% cells$n)
    each_week <- function(x) rbind(x[1, ], diff(x))
    at_risk <- weigh(rbind(1, (1 - y - dead)[-sc$weeks, ]))
    h <- weigh(each_week(y)) / at_risk
    left <- cumprod(1 - h - weigh(each_week(dead)) / at_risk)
    cumsum(c(1, left[-sc$weeks]) * h)
  })
  stats::setNames(limits, c("never", sc$min_weeks))
}

# The engine on one data set ----

ccw_enroll <- function(sc, d) {
  weeks <- cstime::dates_by_isoyearweek$isoyearweek
  first <- which(weeks >= "2005-01" & (seq_along(weeks) - 1L) %% 4L == 0L)[1]
  d[, isoyearweek := weeks[first + t]]
  d[, eligible := untreated_before & t >= 0 & t < 4L * sc$periods]
  design <- swereg::TTEDesign$new(
    treatment_var = "tx",
    time_treatment_var = "tx",
    eligible_var = "eligible",
    observed_var = list(sentinel = "row_presence"),
    outcome_vars = "y",
    death_var = "dead",
    confounder_vars = c("X", "Z", "M"),
    follow_up_time = sc$weeks,
    period_width = 4L,
    admin_censor_isoyearweek = if (!is.null(sc$last_week)) {
      weeks[first + sc$last_week]
    }
  )
  # M is 0 at entry, and the treatment model accepts a constant.
  enrolled <- suppressMessages(swereg::TTEEnrollment$new(
    d,
    design,
    ratio = sc$ratio,
    seed = 1,
    extra_cols = "isoyearweek"
  ))
  enrolled$s2_ipw()
  list(enrolled = enrolled, first_week = first - 1L)
}

# Other fits for the `fit` argument of .tte_ccw_weights() ----

# The known probabilities of the stops, starts and losses. The treatment weight
# stays the estimated one. The difference between the engine and this analysis, on
# the same data, is the effect of fitting the censoring models.
ccw_fit_known <- function(sc, lead) {
  function(data, response, time, covariates, label) {
    if (response == "loss") {
      S <- if ("state" %in% covariates) as.integer(data$state) else 0
      # The state changes the loss from the fifth week after the start week.
      active <- data$week + lead[data$trial] >= 4
      active[is.na(active)] <- FALSE
      eta <- sc$loss(data$X, data$Z, S * active)
    } else if (time == "treated_week") {
      eta <- sc$stop(data$treated_week, data$X, data$Z, data$M)
    } else {
      eta <- sc$start(data$X, data$Z, data$calendar_week - sc$first_week)
    }
    list(p = stats::plogis(eta), formula = NULL)
  }
}

# The engine without its random effect for each treated week. The engine adds it
# for the column `treated_week` only, so a copy under another name is enough.
ccw_fit_smooth <- function(data, response, time, covariates, label) {
  if (time == "treated_week") {
    data <- data.table::copy(data)[, clock := treated_week]
    time <- "clock"
  }
  .tte_ccw_fit(data, response, time, covariates, label)
}

# The panel of a wrong analysis: the models see the values at entry only. M is 0
# for every woman at entry, so it leaves the panel.
ccw_entry_panel <- function(panel, Z) {
  # Not modifyList(): it merges two tables, so the old M would stay.
  panel$weeks <- data.table::copy(panel$weeks)[, M := NULL]
  data.table::set(panel$weeks, j = "Z", value = Z[panel$weeks$trial])
  panel
}

# The sampled woman-trials as enroll() recorded them, before the panel is built:
# the week in which the period begins, and X and Z at entry. The truth is the mean
# over these, so the panel cannot change its own reference.
ccw_population <- function(study, d) {
  x <- unique(study$enrolled$data, by = "enrollment_person_trial_id")
  x <- x[, list(
    key = enrollment_person_trial_id,
    id,
    starter = tx,
    zero_week = as.integer((enrollment_period_id + 1L) * 4L),
    week0 = as.integer(enrollment_period_id * 4L - study$first_week)
  )]
  x[d, on = c("id", week0 = "t"), `:=`(X = i.X, Z = i.Z)]
  x[]
}

# The panel MUST hold exactly the sampled woman-trials, each once, with the same
# arm and time zero, and with at least one weekly row.
ccw_check_panel <- function(panel, population) {
  trials <- panel$trials
  at <- match(population$key, trials$enrollment_person_trial_id)
  if (
    nrow(trials) != nrow(population) ||
      anyNA(at) ||
      !identical(trials$starter[at], population$starter) ||
      !identical(trials$zero_week[at], population$zero_week) ||
      !setequal(panel$weeks$trial, seq_len(nrow(trials)))
  ) {
    stop(
      "The panel does not hold exactly the sampled woman-trials.",
      call. = FALSE
    )
  }
  invisible(NULL)
}

# One row for each analysis, arm or contrast, and horizon: the estimate and the
# exact value. `limit` is the value that an exact engine reaches in a very large
# sample, see ccw_exact_limit(). `analyses` names the analyses of the same data:
#   "engine" the engine as it is;
#   "known"  the known censoring probabilities in place of the fitted ones;
#   "smooth" the engine without the random effect for each treated week;
#   "none"   no weights;
#   "entry"  models that see the values at entry only.
# The attribute `weights` describes the weights of each analysis and arm at the
# last horizon: the women at risk, the effective number and the largest weight.
# The attribute `population` counts the sampled woman-trials by period, X and Z.
ccw_replicate <- function(sc, seed, analyses = "engine", n_boot = 1L) {
  set.seed(seed)
  d <- ccw_histories(sc)
  study <- ccw_enroll(sc, d)
  sc$first_week <- study$first_week
  population <- ccw_population(study, d)
  counts <- population[, list(n = .N), keyby = list(week0, X, Z)]
  truth <- ccw_exact_mean(sc, population)
  limit <- if (is.null(sc$last_week)) truth else ccw_exact_limit(sc, counts)
  panel <- .tte_ccw_panel(study$enrolled, d, "y", sc$min_weeks)
  ccw_check_panel(panel, population)
  entry_Z <- population$Z[match(
    panel$trials$enrollment_person_trial_id,
    population$key
  )]
  horizons <- c(sc$weeks %/% 2L, sc$weeks)

  all <- lapply(stats::setNames(nm = analyses), function(name) {
    if (name == "none") {
      weights <- .tte_ccw_weights(panel, ccw_fit_known(sc, panel$trials$lead))
      return(weights$weights[, `:=`(weight = 1, weight_trunc = 1)][])
    }
    if (name == "entry") {
      return(.tte_ccw_weights(ccw_entry_panel(panel, entry_Z))$weights)
    }
    fit <- switch(
      name,
      engine = .tte_ccw_fit,
      known = ccw_fit_known(sc, panel$trials$lead),
      smooth = ccw_fit_smooth
    )
    .tte_ccw_weights(panel, fit)$weights
  })
  out <- lapply(names(all), function(name) {
    draws <- if (name == "engine") n_boot else 1L
    r <- .tte_ccw_risks(all[[name]], panel, horizons, draws, seed)
    at <- function(arm, weeks, from = truth) {
      unname(mapply(function(a, w) from[[a]][w], arm, weeks))
    }
    x <- r$contrasts[, list(kind, arm, reference, weeks)]
    a <- at(x$arm, x$weeks)
    b <- at(x$reference, x$weeks)
    a_limit <- at(x$arm, x$weeks, limit)
    b_limit <- at(x$reference, x$weeks, limit)
    risks <- r$risks[weeks %in% horizons]
    boot_se <- mapply(
      function(kind, a, b, w) {
        draws <- r$draws[[kind]]
        stats::sd(draws[[a]]$risk[, w] - draws[[b]]$risk[, w])
      },
      x$kind,
      x$arm,
      x$reference,
      x$weeks
    )
    data.table::rbindlist(list(
      risks[, list(
        kind,
        what = "risk",
        arm,
        reference = "",
        weeks,
        estimate = risk,
        truth = at(arm, weeks),
        limit = at(arm, weeks, limit),
        lo = NA_real_,
        hi = NA_real_,
        boot_se = NA_real_,
        status = NA_character_
      )],
      x[, list(
        kind,
        what = "RD",
        arm,
        reference,
        weeks,
        estimate = r$contrasts$rd,
        truth = a - b,
        limit = a_limit - b_limit,
        lo = r$contrasts$rd_lo,
        hi = r$contrasts$rd_hi,
        boot_se = boot_se,
        status = r$contrasts$interval_status
      )],
      x[, list(
        kind,
        what = "log RR",
        arm,
        reference,
        weeks,
        estimate = log(r$contrasts$rr),
        truth = log(a / b),
        limit = log(a_limit / b_limit),
        lo = log(r$contrasts$rr_lo),
        hi = log(r$contrasts$rr_hi),
        boot_se = NA_real_,
        status = r$contrasts$rr_status
      )]
    ))[, analysis := name]
  })
  out <- data.table::rbindlist(out)
  out[, kind := c(weight = "untruncated", weight_trunc = "truncated")[kind]]
  out[, seed := seed]
  data.table::setattr(
    out,
    "size",
    c(
      starters = sum(panel$trials$starter),
      comparators = sum(!panel$trials$starter),
      rows = nrow(panel$weeks)
    )
  )
  data.table::setattr(out, "population", counts)
  describe <- function(w) {
    w[,
      list(
        women = sum(week == sc$weeks - 1L),
        effective = sum(weight[week == sc$weeks - 1L])^2 /
          sum(weight[week == sc$weeks - 1L]^2),
        effective_trunc = sum(weight_trunc[week == sc$weeks - 1L])^2 /
          sum(weight_trunc[week == sc$weeks - 1L]^2),
        largest = max(weight),
        largest_trunc = max(weight_trunc)
      ),
      by = arm
    ]
  }
  described <- lapply(all, describe)
  data.table::setattr(
    out,
    "weights",
    data.table::rbindlist(described, idcol = "analysis")
  )
  out[]
}
