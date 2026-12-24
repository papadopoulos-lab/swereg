# Simulated studies for the period in the weights, and the three rate ratios.
# test-period-irr-comparison.R runs a small tier. The last part of
# dev/generate_validation_evidence.R runs the full tier.
#
# Each estimate comes from the exported methods of TTEEnrollment. "Without the
# period" is the panel without the column `enrollment_period_id`: swereg then
# gives the weight models no period term. No old formula is copied here.
#
#   old ratio:    weights without the period, outcome model with the period
#   middle ratio: weights with the period, outcome model with the period
#   new ratio:    weights with the period, outcome model without the period
#   RD:           weights without the period, and weights with the period
#
# --- The parameters -----------------------------------------------------------
# These values were fixed on 2026-12-24, before the first run.
#
# Shared by the four situations:
# - 130 periods of 4 weeks (10 years), 2 comparators drawn for each initiator,
#   follow-up of 52 weeks, 40,000 person-trials. The plan of #80 sets these.
# - `sim_age_z`, a standardised age. The mean of an initiator is 0.5 SD above
#   that of a comparator (odds ratio 1.65 for each SD): a moderate difference,
#   which a study would adjust for. The outcome rate ratio is 1.5 for each SD.
# - `sim_prior_dx`, an earlier diagnosis: 20% of the comparators, odds ratio
#   1.5 for treatment, rate ratio 2 for the outcome. A binary confounder of
#   common size.
# - The rate ratio of current treatment is 0.7: a moderate protective effect.
# - 2% are discordant at time zero, because a prescription and its start can
#   fall in different weeks of one period. The log odds rise 0.3 for each SD of
#   age. This gives the time-zero model something to fit.
# - Of the treated, 30% stop in a year, and of the untreated 4% start: many
#   users stop early, and few non-users start. Age lowers stopping (rate ratio
#   exp(-0.2)) and raises starting (exp(0.5), as for the first start).
# - 4% are lost in a year, independent of everything. An intention-to-treat fit
#   has no loss weight, so an informative loss would add a bias that is not
#   about the period.
#
# `none`: no calendar effect. The yearly rate at the reference covariates is
#   0.45%, the geometric mean of the two ends below. Initiators per period are
#   constant.
# `both`: the period drives treatment and outcome. The yearly rate rises
#   log-linearly from 0.25% to 0.8%. With the covariates, the yearly risk
#   without treatment is 0.36% in the first period and 1.15% in the last. The
#   plan of #80 asks for a risk near 0.2% to 1%. The initiators per period, the
#   starts among the untreated and the odds of discordance at time zero double
#   over the 10 years: a treatment that becomes more common.
# `mix`: `both`, and two consequences of a treatment that becomes more common.
#   The persons most likely to start leave the pool of eligible persons, so its
#   mean age falls by 0.5 SD over the 10 years. The eligible comparators fall
#   from 8 to 1 for each initiator, on the log scale. The draw is full while
#   there are 2 or more, so about the last third of the periods is short.
#   The falling age adds to the bias that the shortage gives. A pool that grows
#   older would work against it.
# `effect`: `both`, and the rate ratio of treatment goes log-linearly from 0.5
#   in the first period to 1 in the last. The only difference from `both` is the
#   effect.

.PER_SITUATIONS <- c("none", "both", "mix", "effect")
.PER_N <- 40000L
# The truth and the large data set hold this many copies of the periods and arms
# of one replicate, so all three have the same population. Each has more than 2
# million person-trials.
.PER_COPIES_TRUTH <- 53L
.PER_COPIES_LARGE <- 51L
.PER_N_PERIODS <- 130L
.PER_FIRST_PERIOD <- 1560L
.PER_WEEKS <- 52L
.PER_WIDTH <- 4L
.PER_CONFOUNDERS <- c("sim_age_z", "sim_prior_dx")

# The weight columns that swereg writes, for each estimand.
.PER_COMPONENTS <- list(
  itt = c("ipw", "ipw_trunc"),
  pp = c(
    "ipw",
    "ipw_trunc",
    "ipcw_pp_time_zero",
    "ipcw_pp_loss",
    "ipcw_pp_deviation",
    "ipcw_pp",
    "analysis_weight_pp",
    "analysis_weight_pp_trunc"
  )
)

per_config <- function(situation) {
  situation <- match.arg(situation, .PER_SITUATIONS)
  calendar <- situation != "none"
  mix <- situation == "mix"
  return(list(
    rate_first = if (calendar) 0.0025 else sqrt(0.0025 * 0.008),
    rate_last = if (calendar) 0.008 else sqrt(0.0025 * 0.008),
    growth = if (calendar) 2 else 1,
    age_drift = if (mix) -0.5 else 0,
    pool_first = if (mix) 8 else Inf,
    pool_last = if (mix) 1 else Inf,
    hr_first = if (situation == "effect") 0.5 else 0.7,
    hr_last = if (situation == "effect") 1 else 0.7,
    ratio = 2,
    start_age = 0.5,
    start_dx = log(1.5),
    dx_prevalence = 0.2,
    outcome_age = log(1.5),
    outcome_dx = log(2),
    zero_prob = 0.02,
    zero_age = 0.3,
    stop_year = 0.30,
    stop_age = -0.2,
    begin_year = 0.04,
    begin_age = 0.5,
    loss_year = 0.04
  ))
}

# A value that goes from `first` to `last` over the 10 years on the log scale.
# `x` is the calendar time, 0 in the first period and 1 in the last.
.per_trend <- function(first, last, x) {
  return(exp(log(first) + (log(last) - log(first)) * x))
}

# The initiators and the comparators of each period, for about `n`
# person-trials in all, times `copies`. The counts are fixed and not random.
per_counts <- function(cfg, n, copies = 1L) {
  x <- seq(0, 1, length.out = .PER_N_PERIODS)
  drawn <- if (is.finite(cfg$pool_first)) {
    pmin(cfg$ratio, .per_trend(cfg$pool_first, cfg$pool_last, x))
  } else {
    rep(cfg$ratio, .PER_N_PERIODS)
  }
  size <- cfg$growth^x
  initiators <- pmax(1, round(size * n / sum(size * (1 + drawn))))
  return(data.table::data.table(
    x = x,
    initiators = copies * as.integer(initiators),
    comparators = copies * as.integer(round(initiators * drawn))
  ))
}

# One row per enrolled person-trial. The eligible pool has a normal age and a
# binary diagnosis. An exponential tilt of both gives the initiators, so the
# log odds of treatment are linear in the two within each period.
per_people <- function(cfg, n, copies = 1L) {
  counts <- per_counts(cfg, n, copies)
  k <- c(
    rep(seq_len(.PER_N_PERIODS), counts$initiators),
    rep(seq_len(.PER_N_PERIODS), counts$comparators)
  )
  arm <- rep(c(TRUE, FALSE), c(sum(counts$initiators), sum(counts$comparators)))
  x <- counts$x[k]
  size <- length(k)
  dx_logit <- stats::qlogis(cfg$dx_prevalence) + cfg$start_dx * arm
  return(data.table::data.table(
    sim_person_trial = seq_len(size),
    enrollment_period_id = .PER_FIRST_PERIOD + k - 1L,
    sim_arm = arm,
    sim_x = x,
    sim_age_z = stats::rnorm(size, cfg$age_drift * x + cfg$start_age * arm),
    sim_prior_dx = stats::runif(size) < stats::plogis(dx_logit)
  ))
}

# The probabilities of one week for each person-trial of `people`: the outcome
# without and with treatment, stopping, starting, and discordance at time zero.
per_probs <- function(cfg, people) {
  x <- people$sim_x
  age <- people$sim_age_z
  weekly <- function(year, log_rr) {
    return(-expm1(log1p(-year) / .PER_WEEKS * exp(log_rr)))
  }
  covariates <- cfg$outcome_age * age + cfg$outcome_dx * people$sim_prior_dx
  rate <- .per_trend(cfg$rate_first, cfg$rate_last, x) / .PER_WEEKS
  hr <- .per_trend(cfg$hr_first, cfg$hr_last, x)
  log_growth <- log(cfg$growth) * x
  return(list(
    event_off = -expm1(-rate * exp(covariates)),
    event_on = -expm1(-rate * hr * exp(covariates)),
    stop = weekly(cfg$stop_year, cfg$stop_age * age),
    begin = weekly(cfg$begin_year, cfg$begin_age * age + log_growth),
    zero = stats::plogis(
      stats::qlogis(cfg$zero_prob) + cfg$zero_age * age + log_growth
    ),
    loss = -expm1(log1p(-cfg$loss_year) / .PER_WEEKS)
  ))
}

# The enrolled panel of one simulated study: one row per person-trial and
# 4-week interval, with the exact weeks that enroll() writes. Each boundary is
# an exclusive stop, except the deviation, which is the start of its week.
per_panel <- function(situation, n = .PER_N, seed, copies = 1L) {
  set.seed(seed)
  cfg <- per_config(situation)
  people <- per_people(cfg, n, copies)
  prob <- per_probs(cfg, people)
  size <- nrow(people)
  on <- xor(people$sim_arm, stats::runif(size) < prob$zero)
  event_week <- deviation_week <- rep(NA_integer_, size)
  on_interval <- vector("list", .PER_WEEKS / .PER_WIDTH)
  for (week in seq_len(.PER_WEEKS) - 1L) {
    if (week > 0L) {
      u <- stats::runif(size)
      on <- (on & u >= prob$stop) | (!on & u < prob$begin)
    }
    if (week %% .PER_WIDTH == 0L) {
      on_interval[[week / .PER_WIDTH + 1L]] <- on
    }
    deviation_week[is.na(deviation_week) & on != people$sim_arm] <- week
    p <- ifelse(on, prob$event_on, prob$event_off)
    event_week[is.na(event_week) & stats::runif(size) < p] <- week + 1L
  }
  record_end <- stats::rgeom(size, prob$loss) + 1L
  record_end[record_end >= .PER_WEEKS] <- NA_integer_

  n_intervals <- .PER_WEEKS %/% .PER_WIDTH
  interval <- rep(seq_len(n_intervals) - 1L, each = size)
  i <- rep(seq_len(size), times = n_intervals)
  tstart <- interval * .PER_WIDTH
  panel <- data.table::data.table(
    sim_person_trial = people$sim_person_trial[i],
    enrollment_period_id = people$enrollment_period_id[i],
    period_id = people$enrollment_period_id[i] + 1L + interval,
    tstart = tstart,
    tstop = tstart + .PER_WIDTH,
    sim_arm = people$sim_arm[i],
    sim_on_treatment = unlist(on_interval),
    sim_age_z = people$sim_age_z[i],
    sim_prior_dx = people$sim_prior_dx[i],
    weeks_to_event_sim_outcome = event_week[i],
    weeks_to_protocol_deviation = deviation_week[i],
    weeks_to_record_end = record_end[i]
  )
  data.table::set(
    panel,
    j = "sim_outcome",
    value = !is.na(event_week[i]) &
      event_week[i] > tstart &
      event_week[i] <= tstart + .PER_WIDTH
  )
  observed <- is.na(record_end[i]) | tstart < record_end[i]
  panel <- panel[which(observed)]
  data.table::setkeyv(panel, c("sim_person_trial", "tstart"))
  return(panel[])
}

per_design <- function() {
  return(TTEDesign$new(
    id_var = "sim_person_trial",
    person_id_var = "sim_person_trial",
    treatment_var = "sim_arm",
    time_treatment_var = "sim_on_treatment",
    outcome_vars = "sim_outcome",
    confounder_vars = .PER_CONFOUNDERS,
    follow_up_time = .PER_WEEKS
  ))
}

# The real weights of `panel`. `period = FALSE` gives the old weights: the same
# calls on the panel without the column of the period.
per_prepare <- function(panel, estimand, period = TRUE, gam = TRUE) {
  keep <- if (period) {
    names(panel)
  } else {
    setdiff(names(panel), "enrollment_period_id")
  }
  # The subset is a new table, so the enrollment can own it.
  trial <- TTEEnrollment$new(
    panel[, keep, with = FALSE],
    per_design(),
    own_data = TRUE
  )
  trial$s2_ipw()
  trial$s3_truncate_weights()
  trial$s4_prepare_for_analysis(
    outcome = "sim_outcome",
    follow_up = .PER_WEEKS,
    estimand = estimand,
    estimate_ipcw_pp_with_gam = gam
  )
  return(trial)
}

# The prefix of the old weights on the full panel.
.PER_OLD <- "noperiod_"

# Joins the weights of `old` to the panel of `trial`, by person-trial, `tstart`
# and `tstop`. The two panels MUST have the same rows.
per_join_old <- function(trial, old, estimand) {
  by_row <- c("sim_person_trial", "tstart", "tstop")
  components <- .PER_COMPONENTS[[estimand]]
  row_of_old <- old$data[
    trial$data[, by_row, with = FALSE],
    on = by_row,
    which = TRUE,
    mult = "all"
  ]
  stopifnot(
    nrow(old$data) == nrow(trial$data),
    length(row_of_old) == nrow(trial$data),
    !anyNA(row_of_old),
    !anyDuplicated(row_of_old)
  )
  for (component in components) {
    data.table::set(
      trial$data,
      j = paste0(.PER_OLD, component),
      value = old$data[[component]][row_of_old]
    )
  }
  return(invisible(trial))
}

# The outcome model of `$irr()` without its period term. `irr` is a result of
# `$irr()`, and it holds the formula of the real fit.
per_formula_without_period <- function(irr) {
  terms_all <- stats::terms(attr(irr, "model_formula"))
  labels <- attr(terms_all, "term.labels")
  period <- grepl("enrollment_period_id", labels, fixed = TRUE)
  stopifnot(sum(period) == 1L)
  return(stats::as.formula(paste(
    "event ~",
    paste(labels[!period], collapse = " + "),
    "+ offset(log(person_weeks))"
  )))
}

# The log of the new ratio: survey::svyglm() without the period.
per_log_ratio_without_period <- function(trial, weight_col, irr) {
  svy <- survey::svydesign(
    ids = ~sim_person_trial,
    weights = stats::reformulate(weight_col),
    data = trial$data
  )
  fit <- survey::svyglm(
    per_formula_without_period(irr),
    design = svy,
    family = stats::quasipoisson()
  )
  return(unname(stats::coef(fit)[["sim_armTRUE"]]))
}

.per_rd <- function(trial, weight_col) {
  rd <- trial$risk_difference(weight_col, n_boot = 1L, seed = 1L)
  return(rd$rd[match(.PER_WEEKS, rd$tstop)])
}

# Leaves only the columns that the estimates read. The outcome model of 2
# million person-trials needs about 27 GB of memory with these alone.
.per_slim <- function(trial, weight_cols) {
  keep <- c(
    "sim_person_trial",
    "enrollment_period_id",
    "tstart",
    "tstop",
    "sim_arm",
    "event",
    "person_weeks",
    weight_cols,
    paste0(.PER_OLD, weight_cols)
  )
  trial$data <- trial$data[, keep, with = FALSE]
  trial$time_zero_deviation <- NULL
  return(invisible(trial))
}

# The estimates of one panel: three log ratios and two RDs for each weight.
# `ratios = FALSE` leaves the ratios out, and `rd = FALSE` the RDs.
per_estimates <- function(
  panel,
  estimand,
  weights = c("truncated", "untruncated"),
  ratios = TRUE,
  rd = TRUE
) {
  old <- per_prepare(panel, estimand, period = FALSE)
  # Only the weights stay, before the second set of models needs its memory.
  old$data <- old$data[,
    c("sim_person_trial", "tstart", "tstop", .PER_COMPONENTS[[estimand]]),
    with = FALSE
  ]
  old$time_zero_deviation <- NULL
  trial <- per_prepare(panel, estimand)
  stopifnot(
    nzchar(trial$ps_fit$period_term),
    identical(old$ps_fit$period_term, "")
  )
  per_join_old(trial, old, estimand)
  rm(old, panel)
  .per_slim(trial, .VAL_WEIGHTS[[estimand]][weights])
  out <- lapply(weights, function(w) {
    new_col <- .VAL_WEIGHTS[[estimand]][[w]]
    old_col <- paste0(.PER_OLD, new_col)
    value <- numeric(0)
    if (ratios) {
      middle <- trial$irr(new_col)
      value <- c(
        log_irr_old = log(trial$irr(old_col)$IRR),
        log_irr_middle = log(middle$IRR),
        log_irr_new = per_log_ratio_without_period(trial, new_col, middle)
      )
    }
    if (rd) {
      value <- c(
        value,
        rd_without = .per_rd(trial, old_col),
        rd_with = .per_rd(trial, new_col)
      )
    }
    stopifnot(all(is.finite(value)))
    return(data.table::data.table(
      estimand = estimand,
      weight = w,
      quantity = names(value),
      estimate = unname(value)
    ))
  })
  return(data.table::rbindlist(out))
}

# The first seed of each situation. Replicate r uses the seed plus r.
.PER_SEEDS <- c(none = 11000L, both = 12000L, mix = 13000L, effect = 14000L)

# R replicates of one situation, both estimands on the same panel.
per_replicates <- function(
  situation,
  R,
  estimands = c("itt", "pp"),
  seed0 = .PER_SEEDS[[situation]],
  n = .PER_N,
  cores = 1L,
  ...
) {
  return(val_map(R, cores = cores, FUN = function(r) {
    threads <- data.table::setDTthreads(1L)
    on.exit(data.table::setDTthreads(threads), add = TRUE)
    panel <- per_panel(situation, n = n, seed = seed0 + r)
    out <- data.table::rbindlist(lapply(estimands, function(estimand) {
      return(per_estimates(panel, estimand, ...))
    }))
    data.table::set(out, j = "situation", value = situation)
    data.table::set(out, j = "seed", value = as.integer(seed0 + r))
    return(out)
  }))
}

# The standard error of the mean of `value` over all person-trials. The design
# fixes the size n_h of each stratum, a period and arm, so only the variance
# within the strata counts: sqrt(sum(n_h * s_h^2)) / n. The pooled sd() would
# add the variance between the periods. A stratum of one person-trial has no
# variance. Its squared distance from the mean of all takes the place of s_h^2,
# which is conservative.
.per_se_of_mean <- function(value, stratum) {
  stratum <- match(stratum, unique(stratum))
  size <- tabulate(stratum)
  mean_h <- as.vector(rowsum(value, stratum)) / size
  squares <- as.vector(rowsum((value - mean_h[stratum])^2, stratum))
  single <- size == 1L
  variance <- squares / pmax(size - 1L, 1L)
  variance[single] <- (mean_h[single] - mean(value))^2
  return(sqrt(sum(size * variance)) / length(value))
}

# The truth in the enrolled person-trials: each of the person-trials gets both
# arms. The recursion over the 52 weeks gives the exact risk and person-time of
# each one, so no event is drawn. The standard error is that of the drawn
# covariates (.per_se_of_mean()). Intention-to-treat fixes the arm and leaves
# discordance and switching as they happen. Per-protocol fixes the treatment of
# every week.
per_truth <- function(
  situation,
  estimand,
  n = .PER_N,
  copies = .PER_COPIES_TRUTH,
  seed = 999L
) {
  set.seed(seed)
  cfg <- per_config(situation)
  people <- per_people(cfg, n, copies)
  prob <- per_probs(cfg, people)
  sustained <- identical(estimand, "pp")
  arm_result <- function(a) {
    on <- if (sustained) rep(a, nrow(people)) else abs(a - prob$zero)
    off <- 1 - on
    risk <- time <- numeric(nrow(people))
    for (week in seq_len(.PER_WEEKS) - 1L) {
      if (week > 0L && !sustained) {
        next_on <- on * (1 - prob$stop) + off * prob$begin
        off <- on * prob$stop + off * (1 - prob$begin)
        on <- next_on
      }
      time <- time + on + off
      risk <- risk + on * prob$event_on + off * prob$event_off
      on <- on * (1 - prob$event_on)
      off <- off * (1 - prob$event_off)
    }
    return(list(risk = risk, time = time))
  }
  r1 <- arm_result(1)
  r0 <- arm_result(0)
  rd <- r1$risk - r0$risk
  # The influence of each person-trial on the log ratio.
  influence <- r1$risk /
    mean(r1$risk) -
    r1$time / mean(r1$time) -
    r0$risk / mean(r0$risk) +
    r0$time / mean(r0$time)
  stratum <- 2L * people$enrollment_period_id + people$sim_arm
  return(data.table::data.table(
    situation = situation,
    estimand = estimand,
    kind = "truth",
    weight = NA_character_,
    quantity = c("log_irr", "rd"),
    value = c(
      log(mean(r1$risk) / mean(r1$time)) - log(mean(r0$risk) / mean(r0$time)),
      mean(rd)
    ),
    se = c(.per_se_of_mean(influence, stratum), .per_se_of_mean(rd, stratum)),
    n = nrow(people),
    risk_intervention = mean(r1$risk),
    risk_comparator = mean(r0$risk)
  ))
}

# The value of each fitted ratio in one large data set. `se` is the empirical
# standard deviation of the replicates `reps`, scaled to the size of the data
# set. Set R_MAX_VSIZE to about 20 GB: R then frees memory before it asks for
# more.
per_large_sample <- function(
  situation,
  estimand,
  reps,
  n = .PER_N,
  copies = .PER_COPIES_LARGE,
  seed = 998L
) {
  # The panel has no name here, so per_estimates() can free its memory.
  out <- per_estimates(
    per_panel(situation, n = n, seed = seed, copies = copies),
    estimand,
    rd = FALSE
  )
  # Outside `[`, where the columns of `reps` would hide the two arguments.
  own <- which(reps$situation == situation & reps$estimand == estimand)
  one <- reps[own]
  key <- paste(one$weight, one$quantity)
  spread <- vapply(
    paste(out$weight, out$quantity),
    function(k) stats::sd(one$estimate[key == k]),
    numeric(1)
  )
  counts <- per_counts(per_config(situation), n, copies)
  return(data.table::data.table(
    situation = situation,
    estimand = estimand,
    kind = "large_sample",
    weight = out$weight,
    quantity = out$quantity,
    value = out$estimate,
    se = unname(spread) / sqrt(copies),
    n = sum(counts$initiators, counts$comparators)
  ))
}

# One row per situation, estimand, weight and quantity. `mc_se` holds the
# standard error of the mean and that of the simulated truth.
per_summary <- function(reps, truth) {
  is_truth <- which(truth$kind == "truth")
  known <- truth[is_truth]
  target <- ifelse(startsWith(reps$quantity, "rd_"), "rd", "log_irr")
  at <- match(
    paste(reps$situation, reps$estimand, target),
    paste(known$situation, known$estimand, known$quantity)
  )
  stopifnot(!anyNA(at))
  x <- data.table::copy(reps)
  data.table::set(x, j = "true_value", value = known$value[at])
  data.table::set(x, j = "true_se", value = known$se[at])
  out <- x[,
    list(
      R = .N,
      truth = true_value[1L],
      truth_se = true_se[1L],
      mean_estimate = mean(estimate),
      bias = mean(estimate) - true_value[1L],
      mc_se = sqrt(stats::var(estimate) / .N + true_se[1L]^2),
      sd = stats::sd(estimate)
    ),
    by = c("situation", "estimand", "weight", "quantity")
  ]
  data.table::set(out, j = "z", value = out$bias / out$mc_se)
  return(out[])
}

# The paired differences between the three log ratios of each replicate.
per_paired <- function(reps) {
  is_ratio <- which(startsWith(reps$quantity, "log_irr_"))
  ratios <- reps[is_ratio]
  wide <- data.table::dcast(
    ratios,
    situation + estimand + weight + seed ~ quantity,
    value.var = "estimate"
  )
  pairs <- list(
    "middle - old" = wide$log_irr_middle - wide$log_irr_old,
    "new - middle" = wide$log_irr_new - wide$log_irr_middle,
    "new - old" = wide$log_irr_new - wide$log_irr_old
  )
  out <- data.table::rbindlist(lapply(names(pairs), function(pair) {
    return(data.table::data.table(
      wide[, c("situation", "estimand", "weight"), with = FALSE],
      pair = pair,
      difference = pairs[[pair]]
    ))
  }))
  return(out[,
    list(
      R = .N,
      mean_difference = mean(difference),
      largest_absolute = max(abs(difference))
    ),
    by = c("situation", "estimand", "weight", "pair")
  ])
}
