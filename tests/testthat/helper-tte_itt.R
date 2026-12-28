# Shared synthetic-data + known-truth helpers for the ITT/PP estimand tests.
#
# Correctness work needs a data-generating process with KNOWN truth, not the
# static fake_* package data (which has no ground truth to recover). The same
# DGP is pushed through swereg (ITT + PP) and TrialEmulation (ITT + PP), so the
# generators live here and are shared across the correctness, cross-package,
# and coverage test files.
#
# DGP: contemporaneous effect of A_t on Y_t, baseline confounder L0, treatment
# persistence/switching governed by persist_coef (higher => more adherence =>
# ITT truth closer to PP truth).

tte_simulate <- function(
  N = 10000,
  T_periods = 20,
  true_lor = -0.7,
  persist_coef = 8,
  L0_drives_adherence = 0.4,
  seed = 2026
) {
  set.seed(seed)
  L0 <- stats::rnorm(N)
  out <- vector("list", T_periods)
  prev_A <- integer(N)
  for (t in 0:(T_periods - 1)) {
    logit_A <- if (t == 0) {
      -0.3 + 0.6 * L0
    } else {
      -3.0 + L0_drives_adherence * L0 + persist_coef * prev_A
    }
    At <- stats::rbinom(N, 1, stats::plogis(logit_A))
    Yt <- stats::rbinom(N, 1, stats::plogis(-3.5 + true_lor * At + 0.4 * L0))
    out[[t + 1L]] <- data.table::data.table(
      id = seq_len(N),
      period = t,
      L0 = L0,
      A_t = At,
      Y_t = Yt
    )
    prev_A <- At
  }
  dt <- data.table::rbindlist(out)
  data.table::setorder(dt, id, period)
  attr(dt, "params") <- list(
    N = N,
    T_periods = T_periods,
    true_lor = true_lor,
    persist_coef = persist_coef,
    L0_drives_adherence = L0_drives_adherence,
    seed = seed
  )
  dt
}

tte_truth <- function(params, estimand) {
  return(stress_truth(
    estimand,
    params$T_periods,
    params$true_lor,
    sw_L0 = params$L0_drives_adherence,
    persist = params$persist_coef
  ))
}

# Apply INDEPENDENT loss to follow-up: each person drops out at a random
# period drawn independently of treatment, outcome and L0 (geometric hazard),
# losing all later periods. Because the censoring is independent, the true
# risk difference is unchanged -- so ITT (which uses no IPCW for loss)
# should still recover the same truth. Used to stress-test the
# independent-loss assumption that the complete-panel DGP never exercises.
tte_apply_independent_loss <- function(dt, hazard = 0.05, seed = 7) {
  set.seed(seed)
  d <- data.table::copy(dt)
  ids <- unique(d$id)
  drop_at <- stats::rgeom(length(ids), hazard) # 0..Inf, independent of all
  d[, .drop := drop_at[match(id, ids)]]
  d <- d[period <= .drop] # keep periods 0..drop_at
  d[, .drop := NULL]
  d[]
}

# Convert simulated person-period data into swereg-TTE trial-long format.
# The SAME long table feeds both estimands; only the s4 call differs.
tte_build_long <- function(dt) {
  sw <- data.table::copy(dt)
  sw[, baseline_treatment := A_t[period == 0L][1L], by = id]
  sw[, baseline_L0 := L0]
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
    baseline_L0
  )]
}

tte_make_design <- function(long) {
  TTEDesign$new(
    id_var = "enrollment_person_trial_id",
    person_id_var = "enrollment_person_trial_id",
    treatment_var = "treatment_baseline",
    time_treatment_var = "time_treatment",
    outcome_vars = "event",
    confounder_vars = c("baseline_L0"),
    follow_up_time = max(long$tstop)
  )
}

tte_run_rd <- function(long, estimand) {
  trial <- TTEEnrollment$new(long, tte_make_design(long))
  trial$s2_ipw(stabilize = TRUE)
  trial$s3_truncate_weights(lower = 0.01, upper = 0.99)
  trial$s4_prepare_for_analysis(
    outcome = "event",
    follow_up = max(long$tstop),
    estimand = estimand
  )
  return(scen_fit_rd(trial, estimand, max(long$tstop), 200L))
}
