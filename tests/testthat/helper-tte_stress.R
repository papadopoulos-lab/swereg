# Adversarial STRESS scenarios for the swereg TTE estimators (test-tte_stress_matrix.R).
#
# Generalized person-period DGP (id, period, L0, A_t, Y_t). Superset of
# scen_simulate(): a0_int/a0_L0 set the baseline treatment logit; sw_int/sw_L0/
# persist the per-period switching logit; out_int/lor/L0_Y the outcome logit;
# loss = none|independent|informative applies geometric drop-out (informative
# hazard rises with the confounder L0, so drop-out selects on L0).
stress_sim <- function(
  N,
  T_periods,
  lor,
  out_int = -3.5,
  L0_Y = 0.4,
  a0_int = -0.3,
  a0_L0 = 0.6,
  sw_int = -3.0,
  sw_L0 = 0.4,
  persist = 8,
  loss = "none",
  loss_haz = 0.06,
  loss_int = -2.4,
  loss_L0 = 0.9,
  seed = 2026
) {
  set.seed(seed)
  L0 <- stats::rnorm(N)
  out <- vector("list", T_periods)
  prev_A <- integer(N)
  for (t in 0:(T_periods - 1L)) {
    logit_A <- if (t == 0) {
      a0_int + a0_L0 * L0
    } else {
      sw_int + sw_L0 * L0 + persist * prev_A
    }
    A <- stats::rbinom(N, 1, stats::plogis(logit_A))
    Y <- stats::rbinom(N, 1, stats::plogis(out_int + lor * A + L0_Y * L0))
    out[[t + 1L]] <- data.table::data.table(
      id = seq_len(N),
      period = t,
      L0 = L0,
      A_t = A,
      Y_t = Y
    )
    prev_A <- A
  }
  d <- data.table::rbindlist(out)
  data.table::setorder(d, id, period)
  if (loss != "none") {
    set.seed(seed + 99L)
    ids <- unique(d$id)
    L0i <- d[period == 0L, L0]
    haz <- if (loss == "independent") {
      rep(loss_haz, length(ids))
    } else {
      stats::plogis(loss_int + loss_L0 * L0i)
    }
    drop_at <- stats::qgeom(stats::runif(length(ids)), haz)
    d[, .drop := drop_at[match(id, ids)]]
    d <- d[period <= .drop]
    d[, .drop := NULL]
  }
  d[]
}

# Quadrature over the baseline normal covariate. The sustained risk has
# a closed form. ITT retains the treatment state of each survivor.
stress_truth <- function(
  estimand,
  T_periods,
  lor,
  out_int = -3.5,
  L0_Y = 0.4,
  sw_int = -3,
  sw_L0 = 0.4,
  persist = 8,
  unmeasured = FALSE
) {
  x <- seq(-8, 8, length.out = 4001L)
  w <- stats::dnorm(x)
  w <- w / sum(w)
  lp <- out_int + sqrt(L0_Y^2 + if (unmeasured) 0.4^2 else 0) * x
  untreated <- stats::plogis(lp)
  treated <- stats::plogis(lp + lor)
  if (estimand == "pp") {
    return(vapply(
      T_periods,
      function(h) return(sum(w * ((1 - untreated)^h - (1 - treated)^h))),
      numeric(1)
    ))
  }
  start <- stats::plogis(sw_int + sw_L0 * x)
  stay <- stats::plogis(sw_int + sw_L0 * x + persist)
  risk <- function(a) {
    on <- a
    off <- 1 - a
    out <- numeric(max(T_periods))
    for (j in seq_along(out)) {
      on <- on * (1 - treated)
      off <- off * (1 - untreated)
      out[j] <- 1 - sum(w * (on + off))
      next_on <- on * stay + off * start
      off <- off * (1 - start) + on * (1 - stay)
      on <- next_on
    }
    return(out[T_periods])
  }
  return(risk(1) - risk(0))
}

stress_fit_itt_trunc <- function(d, lower, upper) {
  long <- tte_build_long(d)
  trial <- TTEEnrollment$new(long, tte_make_design(long))
  trial$s2_ipw(stabilize = TRUE)
  trial$s3_truncate_weights(lower = lower, upper = upper)
  trial$s4_prepare_for_analysis(
    outcome = "event",
    follow_up = max(long$tstop),
    estimand = "itt"
  )
  r <- trial$risk_difference("ipw_trunc", n_boot = 1L, seed = 1L)
  return(c(
    est = r$rd[match(20L, r$tstop)],
    wmax = max(trial$data$ipw, na.rm = TRUE)
  ))
}

# TIME-VARYING CONFOUNDING with treatment-confounder feedback. L_t is an AR(1)
# risk factor that treatment improves (feedback), and L_t drives BOTH switching
# and the outcome. The correct analysis lets the censoring model see the
# per-row TIME-UPDATED confounder; freezing it at baseline throws that
# information away. tv_build_long() emits either version so the two can be
# compared head-to-head.
tv_sim <- function(N, T_periods, lor = -0.7, seed = 2026) {
  set.seed(seed)
  L <- stats::rnorm(N)
  out <- vector("list", T_periods)
  prev_A <- integer(N)
  for (t in 0:(T_periods - 1L)) {
    if (t > 0) {
      L <- 0.7 * L - 0.4 * prev_A + stats::rnorm(N, 0, 0.5)
    }
    logit_A <- if (t == 0) -0.3 + 0.6 * L else -3.0 + 0.8 * L + 6 * prev_A
    A <- stats::rbinom(N, 1, stats::plogis(logit_A))
    Y <- stats::rbinom(N, 1, stats::plogis(-3.5 + lor * A + 0.5 * L))
    out[[t + 1L]] <- data.table::data.table(
      id = seq_len(N),
      period = t,
      L_t = L,
      A_t = A,
      Y_t = Y
    )
    prev_A <- A
  }
  d <- data.table::rbindlist(out)
  data.table::setorder(d, id, period)
  d[]
}

# Integrate out the event draws given each simulated treatment history.
# Independent arms make the variance of the difference additive.
tv_truth <- function(
  estimand,
  T_periods,
  lor = -0.7,
  N_truth = 2000000L,
  seed = 999L
) {
  set.seed(seed)
  arm <- function(a) {
    l <- stats::rnorm(N_truth)
    on <- rep(a, N_truth)
    survival <- 1
    risk <- variance <- numeric(max(T_periods))
    for (j in seq_along(risk)) {
      if (j > 1L) {
        l <- 0.7 * l - 0.4 * on + stats::rnorm(N_truth, sd = 0.5)
        if (estimand == "itt") {
          on <- stats::rbinom(N_truth, 1, stats::plogis(-3 + 0.8 * l + 6 * on))
        }
      }
      survival <- survival * (1 - stats::plogis(-3.5 + lor * on + 0.5 * l))
      if (j %in% T_periods) {
        risk[j] <- 1 - mean(survival)
        variance[j] <- stats::var(survival) / N_truth
      }
    }
    return(list(risk = risk[T_periods], variance = variance[T_periods]))
  }
  x <- arm(1)
  y <- arm(0)
  return(data.table::data.table(
    h = T_periods,
    rd = x$risk - y$risk,
    se = sqrt(x$variance + y$variance)
  ))
}

# Long format with the confounder column either time-updated or frozen at
# baseline. Same table feeds PP and ITT; only the s4 call differs.
tv_build_long <- function(dt, confounder = c("updated", "frozen")) {
  confounder <- match.arg(confounder)
  sw <- data.table::copy(dt)
  sw[, baseline_treatment := A_t[period == 0L][1L], by = id]
  sw[,
    conf_L := if (confounder == "updated") L_t else L_t[period == 0L][1L],
    by = id
  ]
  sw[, tstart := period]
  sw[, tstop := period + 1L]
  sw[, time_treatment := as.logical(A_t)]
  sw[, treatment_baseline := as.logical(baseline_treatment)]
  sw[, person_weeks := 1L]
  data.table::setnames(sw, "id", "enrollment_person_trial_id")
  data.table::setnames(sw, "Y_t", "event")
  sw[, list(
    enrollment_person_trial_id,
    tstart,
    tstop,
    treatment_baseline,
    time_treatment,
    event,
    person_weeks,
    conf_L
  )]
}

tv_fit <- function(long, estimand, h = 20L, n_boot = 200L) {
  design <- TTEDesign$new(
    id_var = "enrollment_person_trial_id",
    person_id_var = "enrollment_person_trial_id",
    treatment_var = "treatment_baseline",
    time_treatment_var = "time_treatment",
    outcome_vars = "event",
    confounder_vars = "conf_L",
    follow_up_time = max(long$tstop)
  )
  trial <- TTEEnrollment$new(long, design)
  trial$s2_ipw(stabilize = TRUE)
  trial$s3_truncate_weights(lower = 0.01, upper = 0.99)
  if (estimand == "pp") {
    trial$s4_prepare_for_analysis(
      outcome = "event",
      follow_up = max(long$tstop),
      estimate_ipcw_pp_with_gam = TRUE,
      estimate_ipcw_pp_separately_by_treatment = TRUE
    )
  } else {
    trial$s4_prepare_for_analysis(
      outcome = "event",
      follow_up = max(long$tstop),
      estimand = "itt"
    )
  }
  return(scen_fit_rd(trial, estimand, h, n_boot))
}
