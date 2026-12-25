# Regenerates vignettes/tte-validation-evidence.rds -- the hard-number artifact
# rendered as tables in vignette("tte-methodology") section 3. Every cell is rerun
# through the SAME DGP/truth/fit helpers the testthat suite uses
# (tests/testthat/helper-tte_*.R), so the vignette numbers cannot drift from
# what the tests enforce. Rerun after any estimator change:
#   Rscript dev/generate_validation_evidence.R --max-workers=6
# `--max-workers=N` caps the forked workers of every step (each step asks for
# 3 to 10). Without it, the cap is the number of cores of the machine.
#
# `--parts=0,1,2,3,4` runs those parts only, in the order of this file. The first
# such call has PART 0. A later call goes on from the stored evidence, and it
# stops when the commit, the estimators or a script changed since the first call.
# `$meta$runs` holds the parts of each call with their start and end.
#
# `$meta$estimator_hash` is val_estimator_hash() over the estimator source
# files. The always-on test-validation-evidence-version.R fails when it differs
# from the current source, so rerun this script when an estimator file
# changes. `$meta$swereg` records the version that generated the evidence.

# The comparison packages of PART 6 are in no field of DESCRIPTION. They are read
# from ~/.cache/swereg-validation-lib, and the script stops at once when one is
# missing. dev/validation_packages.R states the comparisons.

STARTED <- Sys.time()
library(data.table)
devtools::load_all(".")
.libPaths(c(.libPaths(), path.expand("~/.cache/swereg-validation-lib")))
source("dev/validation_packages.R")
PACKAGES <- c(
  unique(VALIDATION_ESTIMANDS$package),
  "riskRegression",
  "swereg"
)
VERSIONS <- vapply(
  PACKAGES,
  function(p) as.character(utils::packageVersion(p)),
  character(1)
)
options(swereg.warn_prevalent_user = FALSE)
for (f in list.files("tests/testthat", "^helper-", full.names = TRUE)) {
  source(f)
}
EVIDENCE_PATH <- "vignettes/tte-validation-evidence.rds"
MAX_WORKERS <- local({
  arg <- grep("^--max-workers=", commandArgs(trailingOnly = TRUE), value = TRUE)
  n <- if (length(arg) > 0L) {
    suppressWarnings(as.integer(sub("^--max-workers=", "", arg[[1L]])))
  } else {
    parallel::detectCores()
  }
  if (is.na(n) || n < 1L) {
    stop("--max-workers must be a positive integer", call. = FALSE)
  }
  n
})

ev <- list(
  meta = list(
    generated_utc = format(Sys.time(), tz = "UTC", usetz = TRUE),
    swereg = as.character(utils::packageVersion("swereg")),
    estimator_hash = val_estimator_hash("."),
    trialemulation = as.character(utils::packageVersion("TrialEmulation")),
    r = R.version.string,
    started_utc = format(STARTED, tz = "UTC", usetz = TRUE),
    commit = system2("git", c("rev-parse", "HEAD"), stdout = TRUE),
    changed_files = system2("git", c("status", "--porcelain"), stdout = TRUE),
    script_md5 = tools::md5sum(c(
      "dev/generate_validation_evidence.R",
      "dev/validation_packages.R",
      list.files("tests/testthat", "^helper-tte", full.names = TRUE)
    )),
    packages = VERSIONS
  )
)

# STAGES========================================================================
PARTS <- local({
  arg <- grep("^--parts=", commandArgs(trailingOnly = TRUE), value = TRUE)
  if (length(arg) == 0L) {
    NULL
  } else {
    as.integer(strsplit(sub("^--parts=", "", arg[[1L]]), ",")[[1L]])
  }
})
end_run <- function(ev, parts) {
  ended <- format(Sys.time(), tz = "UTC", usetz = TRUE)
  ev$meta$runs <- rbind(
    ev$meta$runs,
    data.table(
      parts = parts,
      started_utc = format(STARTED, tz = "UTC", usetz = TRUE),
      ended_utc = ended
    )
  )
  ev$meta$ended_utc <- ended
  saveRDS(ev, EVIDENCE_PATH, version = 2, compress = "xz")
  return(ev)
}
if (!is.null(PARTS)) {
  if (!0L %in% PARTS) {
    same <- c("estimator_hash", "commit", "script_md5", "packages", "r")
    now <- ev$meta[same]
    ev <- readRDS(EVIDENCE_PATH)
    if (!identical(ev$meta[same], now)) {
      stop("the stored evidence comes from other code: start with PART 0")
    }
  }
  script <- readLines("dev/generate_validation_evidence.R")
  first <- grep("^# PART [0-9] ", script)
  last <- c(first[-1L], grep("^# END==", script)) - 1L
  number <- as.integer(sub("^# PART ([0-9]) .*$", "\\1", script[first]))
  stopifnot(PARTS %in% number)
  for (k in which(number %in% PARTS)) {
    cat("PART", number[k], format(Sys.time()), "\n")
    source(
      exprs = parse(text = script[first[k]:last[k]]),
      print.eval = TRUE
    )
  }
  ev <- end_run(ev, paste(PARTS, collapse = ","))
  quit(save = "no")
}

# PART 0 -- EXACT-TRUTH VALIDATION (the fast and full test tiers)==============
# The cells of test-validation-fast.R and test-validation-full.R: s1 to s4,
# both estimands, val_n_replicates() replicates (60 in s3, 20 elsewhere, from
# helper-tte_validation.R) at seeds 2100 + r, N = 20,000, truncated and
# untruncated weights. Each replicate holds the log-IRR and the risk
# difference at h = 5, 10 and 20; the truths are exact (val_truth()).
val_cells <- CJ(scenario = c("s1", "s2", "s3", "s4"), estimand = c("pp", "itt"))
ev$validation_truth <- rbindlist(lapply(seq_len(nrow(val_cells)), function(i) {
  g <- val_cells[i]
  tr <- val_truth(g$scenario, g$estimand)
  tr[, `:=`(
    scenario = g$scenario,
    estimand = g$estimand,
    truth_uncensored = c(
      as.numeric(scen_truth_irr_exact(g$scenario, g$estimand, "uncensored")),
      rep(NA_real_, length(.VAL_HORIZONS))
    )
  )]
  tr[]
}))
# The exact limit of an ITT fit without loss weights, minus the exact log-IRR
# truth, in s3 and s4: val_itt_design_limit() in helper-tte_validation.R.
# vignettes/validation-claims.R reads it from here, and stops without it.
ev$itt_design_limit <- vapply(c("s3", "s4"), val_itt_design_limit, numeric(1))
ev$itt_design_limit
ev$validation_reps <- rbindlist(lapply(seq_len(nrow(val_cells)), function(i) {
  g <- val_cells[i]
  val_replicates(
    g$scenario,
    g$estimand,
    R = val_n_replicates(g$scenario),
    weights = c("truncated", "untruncated"),
    cores = val_cores(min(6L, MAX_WORKERS))
  )
}))
ev$validation_summary <- rbindlist(lapply(
  seq_len(nrow(val_cells)),
  function(i) {
    g <- val_cells[i]
    val_summary(ev$validation_reps[
      scenario == g$scenario & estimand == g$estimand
    ])
  }
))
ev$validation_summary
saveRDS(ev, EVIDENCE_PATH, version = 2)

## risk-difference coverage: 200 replicates x 200 bootstrap replicates ====
# The coverage cells of test-validation-full.R: per-protocol in s1, s2 and
# s4, seeds 3100 + r, untruncated weights.
R_COV <- 200L
cov_cells <- list(
  list(scenario = "s1", weight = "untruncated"),
  list(scenario = "s2", weight = "untruncated"),
  list(scenario = "s4", weight = "untruncated")
)
ev$rd_coverage_reps <- rbindlist(lapply(cov_cells, function(cl) {
  val_rd_coverage(
    cl$scenario,
    "pp",
    R = R_COV,
    n_boot = 200L,
    seed0 = 3100L,
    weight = cl$weight,
    cores = val_cores(min(6L, MAX_WORKERS))
  )[, weight := cl$weight]
}))
ev$rd_coverage <- ev$rd_coverage_reps[,
  .(R = .N, covered_n = sum(covered), coverage = mean(covered)),
  by = .(scenario, estimand, weight, h)
]
ev$rd_coverage
saveRDS(ev, EVIDENCE_PATH, version = 2)

# PART 1 -- CROSS-PACKAGE TRIANGLE (truth vs swereg vs TrialEmulation)=========
# The three escalating scenarios of test-tte_validation_matrix.R, both
# estimands, N = 20000, seed 2026 (the suite's exact configuration).
tri <- parallel::mclapply(
  c("s1", "s2", "s3"),
  function(s) {
    d <- scen_simulate(s, N = 20000L)
    rows <- list()
    for (est in c("pp", "itt")) {
      tr <- scen_truth(s, est)
      sw <- scen_fit_swereg(d, est)
      te <- scen_fit_te(d, est, attr(tr, "p0"))
      rows[[est]] <- data.table(
        scenario = s,
        estimand = est,
        n = 20000L,
        seed = 2026L,
        truth = as.numeric(tr),
        truth_exact = as.numeric(scen_truth_irr_exact(s, est)),
        sw_est = sw[["est"]],
        sw_lo = sw[["lo"]],
        sw_hi = sw[["hi"]],
        te_est = te[["est"]],
        te_lo = te[["lo"]],
        te_hi = te[["hi"]]
      )
    }
    rbindlist(rows)
  },
  mc.cores = min(3L, MAX_WORKERS)
)
ev$triangle <- rbindlist(tri)
ev$triangle

## realized descriptives per scenario dataset ====
rows <- list()
for (s in c("s1", "s2", "s3")) {
  d <- scen_simulate(s, N = 20000L)
  rows[[s]] <- data.table(
    scenario = s,
    n_persons = uniqueN(d$id),
    person_periods = nrow(d),
    pct_periods_lost = 100 * (1 - nrow(d) / (20000 * 20)),
    pct_initiators = 100 * d[period == 0, mean(A_t)],
    first_event_persons = d[Y_t == 1, uniqueN(id)],
    event_risk_follow_up_interval_pct = 100 * mean(d$Y_t)
  )
}
ev$triangle_desc <- rbindlist(rows)
ev$triangle_desc

## replicated triangle: 20 independent datasets per scenario ====
# Single-dataset cells carry ~0.03-0.05 MC noise on the log-IRR scale; the
# replicated matrix shows the MEAN bias converging to zero (or, for the s3
# ITT cell, to its systematic displacement) with MC error ~ sd/sqrt(20).
tru <- list()
tru_exact <- list()
for (s in c("s1", "s2", "s3")) {
  for (est in c("pp", "itt")) {
    tru[[paste0(s, "_", est)]] <- scen_truth(s, est)
    tru_exact[[paste0(s, "_", est)]] <- as.numeric(scen_truth_irr_exact(s, est))
  }
}
R_TRI <- 20L
grid <- CJ(scenario = c("s1", "s2", "s3"), rep = 1:R_TRI)
reps <- parallel::mclapply(
  seq_len(nrow(grid)),
  function(i) {
    g <- grid[i]
    d <- scen_simulate(g$scenario, N = 20000L, seed = 2100L + g$rep)
    rows <- list()
    for (est in c("pp", "itt")) {
      tr <- tru[[paste0(g$scenario, "_", est)]]
      sw <- scen_fit_swereg(d, est)
      te <- scen_fit_te(d, est, attr(tr, "p0"))
      rows[[est]] <- data.table(
        scenario = g$scenario,
        rep = g$rep,
        seed = 2100L + g$rep,
        estimand = est,
        truth = as.numeric(tr),
        truth_exact = tru_exact[[paste0(g$scenario, "_", est)]],
        sw_est = sw[["est"]],
        sw_est_untrunc = sw[["est_untrunc"]],
        te_est = te[["est"]]
      )
    }
    rbindlist(rows)
  },
  mc.cores = min(6L, MAX_WORKERS)
)
ev$triangle_reps <- rbindlist(reps)
ev$triangle_reps[,
  .(mean_bias_sw = mean(sw_est - truth), mean_bias_te = mean(te_est - truth)),
  by = .(scenario, estimand)
]
saveRDS(ev, EVIDENCE_PATH, version = 2)

# PART 2 -- STRESS MATRIX======================================================
# The adversarial cells of test-tte_stress_matrix.R (always-on + opt-in tiers).

## single-dataset cells ====
cell <- function(name, estimand, tr, fit, note = "") {
  data.table(
    cell = name,
    estimand = estimand,
    truth = as.numeric(tr),
    est = fit[["est"]],
    lo = fit[["lo"]],
    hi = fit[["hi"]],
    note = note
  )
}

d_rare <- stress_sim(
  N = 40000L,
  T_periods = 20L,
  lor = -0.7,
  out_int = -6.0,
  loss = "none"
)
d_null <- stress_sim(N = 20000L, T_periods = 20L, lor = 0, loss = "independent")
d_attr <- stress_sim(
  N = 30000L,
  T_periods = 20L,
  lor = -0.7,
  loss = "informative",
  loss_int = -1.3,
  loss_L0 = 0.9
)
attr_lost <- sprintf(
  "%.0f%% of person-periods lost",
  100 * (1 - nrow(d_attr) / (30000 * 20))
)

ev$stress <- rbind(
  cell(
    "rare_outcome",
    "pp",
    stress_truth("pp", 20L, lor = -0.7, out_int = -6.0),
    scen_fit_swereg(d_rare, "pp"),
    sprintf("event risk %.2f%%/follow-up interval", 100 * mean(d_rare$Y_t))
  ),
  cell(
    "rare_outcome",
    "itt",
    stress_truth("itt", 20L, lor = -0.7, out_int = -6.0),
    scen_fit_swereg(d_rare, "itt")
  ),
  cell(
    "null_effect",
    "itt",
    stress_truth("itt", 20L, lor = 0),
    scen_fit_swereg(d_null, "itt"),
    "true log-IRR = 0"
  ),
  cell(
    "informative_attrition",
    "pp",
    stress_truth("pp", 20L, lor = -0.7),
    scen_fit_swereg(d_attr, "pp"),
    attr_lost
  ),
  cell(
    "informative_attrition",
    "itt",
    stress_truth("itt", 20L, lor = -0.7),
    scen_fit_swereg(d_attr, "itt"),
    "biased by design: no loss weight"
  )
)
ev$stress

## determinism ====
d8 <- stress_sim(N = 8000L, T_periods = 20L, lor = -0.7, loss = "independent")
f1 <- scen_fit_swereg(d8, "pp")
f2 <- scen_fit_swereg(d8, "pp")
ev$stress_determinism <- data.table(
  identical = identical(f1, f2),
  max_abs_delta = max(abs(f1 - f2))
)

## harmful effect under depletion of susceptibles, 3 seeds ====
tr_h <- stress_truth("itt", 20L, lor = +0.7)
rows <- list()
for (s in 1:3) {
  d <- stress_sim(
    N = 20000L,
    T_periods = 20L,
    lor = +0.7,
    loss = "independent",
    seed = 3000L + s
  )
  fit <- scen_fit_swereg(d, "itt")
  te <- scen_fit_te(d, "itt", attr(tr_h, "p0"))
  rows[[s]] <- data.table(
    seed = 3000L + s,
    truth = as.numeric(tr_h),
    sw_est = fit[["est"]],
    te_est = te[["est"]]
  )
}
ev$stress_harmful <- rbindlist(rows)
ev$stress_harmful

## near-positivity violation: truncation-attenuation dose response ====
d_pos <- stress_sim(
  N = 20000L,
  T_periods = 20L,
  lor = -0.7,
  a0_L0 = 2.5,
  loss = "none"
)
tr_pos <- as.numeric(stress_truth("itt", 20L, lor = -0.7))
rows <- list()
for (bd in list(c(0.005, 0.995), c(0.01, 0.99), c(0.05, 0.95))) {
  f <- stress_fit_itt_trunc(d_pos, bd[1], bd[2])
  rows[[length(rows) + 1L]] <- data.table(
    trunc_percentiles = sprintf("%.1f / %.1f", 100 * bd[1], 100 * bd[2]),
    truth = tr_pos,
    est = f[["est"]],
    wmax_raw = f[["wmax"]]
  )
}
ev$stress_trunc <- rbindlist(rows)
ev$stress_trunc

## treatment-confounder feedback: time-updated vs frozen IPCW covariates ====
d_tv <- tv_sim(N = 25000L, T_periods = 20L)
tr_pp <- as.numeric(tv_truth("pp", 20L))
tr_itt <- as.numeric(tv_truth("itt", 20L))
f_up <- tv_fit(tv_build_long(d_tv, "updated"), "pp")
f_fr <- tv_fit(tv_build_long(d_tv, "frozen"), "pp")
f_it <- tv_fit(tv_build_long(d_tv, "updated"), "itt")
ev$stress_tv <- data.table(
  fit = c(
    "pp, time-updated censoring covariate",
    "pp, covariate frozen at baseline",
    "itt"
  ),
  truth = c(tr_pp, tr_pp, tr_itt),
  est = c(f_up[["est"]], f_fr[["est"]], f_it[["est"]]),
  lo = c(f_up[["lo"]], f_fr[["lo"]], f_it[["lo"]]),
  hi = c(f_up[["hi"]], f_fr[["hi"]], f_it[["hi"]])
)
ev$stress_tv
saveRDS(ev, EVIDENCE_PATH, version = 2)

## truncation-tradeoff grid: does the s3-PP pattern generalize? ====
# One knob at a time off the s3 design: informativeness dose (0.45/0.9/1.5 on
# L0), reversed selection (-0.9), harmful effect (+0.7). PP estimand, 10
# paired replicates per cell, TrialEmulation as the conditional-adjustment
# comparator.
tg_cells <- list(
  list(name = "mild", lor = -0.7, loss_L0 = 0.45),
  list(name = "base", lor = -0.7, loss_L0 = 0.9),
  list(name = "harsh", lor = -0.7, loss_L0 = 1.5),
  list(name = "reversed", lor = -0.7, loss_L0 = -0.9),
  list(name = "harmful", lor = 0.7, loss_L0 = 0.9)
)
tg_tr <- list(
  protective = stress_truth("pp", 20L, lor = -0.7),
  harmful = stress_truth("pp", 20L, lor = 0.7)
)
tg_grid <- CJ(cell = seq_along(tg_cells), rep = 1:10)
tg <- parallel::mclapply(
  seq_len(nrow(tg_grid)),
  function(i) {
    g <- tg_grid[i]
    cl <- tg_cells[[g$cell]]
    tr <- if (cl$lor > 0) tg_tr$harmful else tg_tr$protective
    d <- stress_sim(
      N = 20000L,
      T_periods = 20L,
      lor = cl$lor,
      loss = "informative",
      loss_int = -2.4,
      loss_L0 = cl$loss_L0,
      seed = g$cell * 1000L + g$rep
    )
    sw <- scen_fit_swereg(d, "pp")
    te <- scen_fit_te(d, "pp", attr(tr, "p0"))
    data.table(
      cell = cl$name,
      lor = cl$lor,
      loss_L0 = cl$loss_L0,
      rep = g$rep,
      seed = g$cell * 1000L + g$rep,
      truth = as.numeric(tr),
      b_sw_trunc = sw[["est"]] - as.numeric(tr),
      b_sw_untrunc = sw[["est_untrunc"]] - as.numeric(tr),
      b_te = te[["est"]] - as.numeric(tr),
      pct_lost = 100 * (1 - nrow(d) / (20000 * 20))
    )
  },
  mc.cores = min(10L, MAX_WORKERS)
)
ev$trunc_grid <- rbindlist(tg)
ev$trunc_grid[,
  .(
    sw_trunc = mean(b_sw_trunc),
    sw_untrunc = mean(b_sw_untrunc),
    te = mean(b_te)
  ),
  by = cell
]

## unmeasured-driver cells: selection on a U no estimator can see ====
# U ~ N(0,1) raises the outcome hazard (0.4 U) but is unavailable to every
# fit (not in the propensity, censoring, or outcome models). Two mechanisms:
#   unmeasured_loss      : dropout hazard plogis(-2.4 + 0.9 U); U independent
#                          of treatment, so both arms lose high-U person-time
#                          at the same rate
#   unmeasured_adherence : treated discontinue more at high U (healthy-adherer
#                          mechanism, -0.8 U on the persistence logit); no loss
um_sim <- function(
  N,
  T_periods,
  lor = -0.7,
  u_adh = 0,
  loss = "none",
  seed = 2026
) {
  set.seed(seed)
  L0 <- stats::rnorm(N)
  U <- stats::rnorm(N)
  out <- vector("list", T_periods)
  prev_A <- integer(N)
  for (t in 0:(T_periods - 1L)) {
    logit_A <- if (t == 0) {
      -0.3 + 0.6 * L0
    } else {
      -3.0 + 0.4 * L0 + 8 * prev_A + u_adh * U * prev_A
    }
    A <- stats::rbinom(N, 1, stats::plogis(logit_A))
    Y <- stats::rbinom(N, 1, stats::plogis(-3.5 + lor * A + 0.4 * L0 + 0.4 * U))
    out[[t + 1L]] <- data.table(
      id = seq_len(N),
      period = t,
      L0 = L0,
      A_t = A,
      Y_t = Y
    )
    prev_A <- A
  }
  d <- rbindlist(out)
  setorder(d, id, period)
  if (loss == "informative") {
    set.seed(seed + 99L)
    haz <- stats::plogis(-2.4 + 0.9 * U)
    drop_at <- stats::qgeom(stats::runif(N), haz)
    d[, .drop := drop_at[id]]
    d <- d[period <= .drop]
    d[, .drop := NULL]
  }
  d[]
}
um_truth <- function(
  T_periods = 20L,
  lor = -0.7,
  N_truth = 200000L,
  seed = 999
) {
  # sustained-treatment (PP) first-event truth, standardised over L0 and U
  rate <- numeric(2)
  for (i in 1:2) {
    a <- c(0L, 1L)[i]
    set.seed(seed)
    L0 <- stats::rnorm(N_truth)
    U <- stats::rnorm(N_truth)
    at_risk <- rep(TRUE, N_truth)
    ev <- 0L
    pt <- 0
    for (t in 0:(T_periods - 1L)) {
      Y <- stats::rbinom(
        N_truth,
        1,
        stats::plogis(-3.5 + lor * a + 0.4 * L0 + 0.4 * U)
      )
      pt <- pt + sum(at_risk)
      new_ev <- at_risk & (Y == 1L)
      ev <- ev + sum(new_ev)
      at_risk <- at_risk & !new_ev
    }
    rate[i] <- ev / pt
  }
  out <- log(rate[2] / rate[1])
  attr(out, "p0") <- rate[1]
  out
}

um_cells <- list(
  list(name = "unmeasured_loss", u_adh = 0, loss = "informative"),
  list(name = "unmeasured_adherence", u_adh = -0.8, loss = "none")
)
tr_um <- um_truth(20L, lor = -0.7)
um_grid <- CJ(cell = seq_along(um_cells), rep = 1:10)
um <- parallel::mclapply(
  seq_len(nrow(um_grid)),
  function(i) {
    g <- um_grid[i]
    cl <- um_cells[[g$cell]]
    d <- um_sim(
      N = 20000L,
      T_periods = 20L,
      lor = -0.7,
      u_adh = cl$u_adh,
      loss = cl$loss,
      seed = 8000L + g$cell * 100L + g$rep
    )
    sw <- scen_fit_swereg(d, "pp")
    te <- scen_fit_te(d, "pp", attr(tr_um, "p0"))
    data.table(
      cell = cl$name,
      lor = -0.7,
      loss_L0 = NA_real_,
      rep = g$rep,
      seed = 8000L + g$cell * 100L + g$rep,
      truth = as.numeric(tr_um),
      b_sw_trunc = sw[["est"]] - as.numeric(tr_um),
      b_sw_untrunc = sw[["est_untrunc"]] - as.numeric(tr_um),
      b_te = te[["est"]] - as.numeric(tr_um),
      pct_lost = 100 * (1 - nrow(d) / (20000 * 20))
    )
  },
  mc.cores = min(10L, MAX_WORKERS)
)
ev$trunc_grid <- rbind(ev$trunc_grid, rbindlist(um))
ev$trunc_grid[,
  .(
    sw_trunc = mean(b_sw_trunc),
    sw_untrunc = mean(b_sw_untrunc),
    te = mean(b_te)
  ),
  by = cell
]
saveRDS(ev, EVIDENCE_PATH, version = 2)

## feedback grid: censoring driven by a time-varying, treatment-affected L_t ====
tr_tvg <- tv_truth("pp", 20L)
fb <- parallel::mclapply(
  1:10,
  function(rep) {
    d <- tv_sim(N = 20000L, T_periods = 20L, seed = 6000L + rep)
    f_up <- tv_fit(tv_build_long(d, "updated"), "pp")
    f_fr <- tv_fit(tv_build_long(d, "frozen"), "pp")
    d2 <- copy(d)
    d2[, L0 := L_t[period == 0L][1L], by = id] # TE conditions on baseline L only
    te <- scen_fit_te(
      d2[, .(id, period, L0, A_t, Y_t)],
      "pp",
      attr(tr_tvg, "p0")
    )
    data.table(
      rep = rep,
      seed = 6000L + rep,
      truth = as.numeric(tr_tvg),
      b_sw_updated = f_up[["est"]] - as.numeric(tr_tvg),
      b_sw_frozen = f_fr[["est"]] - as.numeric(tr_tvg),
      b_te_baseline = te[["est"]] - as.numeric(tr_tvg)
    )
  },
  mc.cores = min(10L, MAX_WORKERS)
)
ev$feedback_grid <- rbindlist(fb)
ev$feedback_grid[, .(
  updated = mean(b_sw_updated),
  frozen = mean(b_sw_frozen),
  te_baseline = mean(b_te_baseline)
)]
saveRDS(ev, EVIDENCE_PATH, version = 2)

# PART 3 -- PLAN-LAYER FULL PIPELINE===========================================
# The full-N factorial + discontinuation cells of test-tteplan_truth_matrix.R
# (opt-in tier), through the complete spec -> workers -> svyglm chain.
plan_cells <- list(
  list(
    name = "A_none",
    scenario = "A",
    loss = "none",
    n = 9000L,
    seed = 2026L,
    disc = 0
  ),
  list(
    name = "A_indep",
    scenario = "A",
    loss = "independent",
    n = 15000L,
    seed = 2027L,
    disc = 0
  ),
  list(
    name = "A_inform",
    scenario = "A",
    loss = "informative",
    n = 15000L,
    seed = 2028L,
    disc = 0
  ),
  list(
    name = "B_none",
    scenario = "B",
    loss = "none",
    n = 9000L,
    seed = 4242L,
    disc = 0
  ),
  list(
    name = "B_indep",
    scenario = "B",
    loss = "independent",
    n = 15000L,
    seed = 4243L,
    disc = 0
  ),
  list(
    name = "B_inform",
    scenario = "B",
    loss = "informative",
    n = 15000L,
    seed = 4244L,
    disc = 0
  ),
  list(
    name = "DISC",
    scenario = "A",
    loss = "none",
    n = 9000L,
    seed = 7777L,
    disc = 0.04
  )
)
run_plan <- function(cl) {
  confs <- if (cl$scenario == "A") {
    "rd_age_continuous"
  } else {
    c("rd_age_continuous", "ri_highrisk")
  }
  sk <- ttm_skeleton(
    cl$scenario,
    n_persons = cl$n,
    loss = cl$loss,
    disc_hazard = cl$disc,
    seed = cl$seed
  )
  sk_pw <- nrow(sk)
  sk_ev <- sum(sk$osd_a)
  sk_tx_pw <- sum(sk$rd_tx == "treated")
  r <- ttm_run_cell(sk, cl$name, confs)
  truth_pp <- if (cl$scenario == "B") 1.9818 else 2.0 # B: frailty-attenuated marginal truth
  truth_itt <- if (cl$disc > 0) ttm_disc_itt_truth(cl$disc) else truth_pp
  data.table(
    cell = cl$name,
    scenario = cl$scenario,
    loss = cl$loss,
    n_persons = cl$n,
    seed = cl$seed,
    sk_person_weeks = sk_pw,
    sk_events_n = sk_ev,
    sk_treated_person_weeks = sk_tx_pw,
    truth_pp = truth_pp,
    truth_itt = truth_itt,
    pp_irr = r$irr_pp$IRR,
    pp_lo = r$irr_pp$IRR_lower,
    pp_hi = r$irr_pp$IRR_upper,
    itt_irr = r$irr_itt$IRR,
    itt_lo = r$irr_itt$IRR_lower,
    itt_hi = r$irr_itt$IRR_upper,
    crude_rr = r$crude_rr,
    ipw_rr = r$ipw_rr
  )
}
rows <- list()
for (cl in plan_cells) {
  rows[[cl$name]] <- run_plan(cl)
}
ev$plan <- rbindlist(rows)
ev$plan
saveRDS(ev, EVIDENCE_PATH, version = 2)

## 8-seed Monte Carlo per scenario at N = 6000 ====
mc_grid <- CJ(scenario = c("A", "B"), seed = 5000L + 1:8)
mc <- parallel::mclapply(
  seq_len(nrow(mc_grid)),
  function(i) {
    g <- mc_grid[i]
    confs <- if (g$scenario == "A") {
      "rd_age_continuous"
    } else {
      c("rd_age_continuous", "ri_highrisk")
    }
    sk <- ttm_skeleton(g$scenario, n_persons = 6000L, seed = g$seed)
    r <- ttm_run_cell(sk, sprintf("mc_%s_%d", g$scenario, g$seed), confs)
    truth <- if (g$scenario == "B") 1.9818 else 2.0
    data.table(
      scenario = g$scenario,
      seed = g$seed,
      n_persons = 6000L,
      truth = truth,
      pp_irr = r$irr_pp$IRR,
      pp_lo = r$irr_pp$IRR_lower,
      pp_hi = r$irr_pp$IRR_upper,
      itt_irr = r$irr_itt$IRR,
      itt_lo = r$irr_itt$IRR_lower,
      itt_hi = r$irr_itt$IRR_upper
    )
  },
  mc.cores = min(4L, MAX_WORKERS)
)
ev$plan_mc <- rbindlist(mc)
ev$plan_mc
saveRDS(ev, EVIDENCE_PATH, version = 2)

# PART 4 -- MONTE CARLO COVERAGE (PP and ITT, M = 200 per cell)===============
# The opt-in coverage study of test-tte_coverage.R, extended to both
# estimands, with per-replicate estimates retained so the vignette can report
# bias, MC sd, and coverage x/M. Primary truncated weights throughout. The
# truth is the exact log-IRR, as in scen_coverage(). Keep the s3 ITT cell:
# Table 15 and the claim coverage_itt_s3_design of the vignette read it.
M <- 200L
rows <- list()
rows_reps <- list()
for (est_nm in c("pp", "itt")) {
  for (s in c("s1", "s2", "s3")) {
    truth <- as.numeric(scen_truth_irr_exact(s, est_nm))
    fits <- parallel::mclapply(
      seq_len(M),
      function(m) {
        d <- scen_simulate(s, N = 3000L, seed = 1000L + m)
        tryCatch(scen_fit_swereg(d, est_nm), error = function(e) NULL) # rare non-convergence -> drop replicate
      },
      mc.cores = min(10L, MAX_WORKERS)
    )
    ok <- !vapply(fits, is.null, logical(1))
    est <- vapply(fits[ok], `[[`, numeric(1), "est")
    lo <- vapply(fits[ok], `[[`, numeric(1), "lo")
    hi <- vapply(fits[ok], `[[`, numeric(1), "hi")
    rows_reps[[paste(est_nm, s)]] <- data.table(
      scenario = s,
      estimand = est_nm,
      rep = which(ok),
      truth = truth,
      est = est,
      lo = lo,
      hi = hi,
      covered = truth >= lo & truth <= hi
    )
    rows[[paste(est_nm, s)]] <- data.table(
      scenario = s,
      estimand = est_nm,
      M = M,
      n = 3000L,
      n_fit = sum(ok),
      truth = truth,
      mc_mean_bias = mean(est) - truth,
      mc_sd = sd(est),
      covered_n = sum(truth >= lo & truth <= hi),
      coverage = mean(truth >= lo & truth <= hi)
    )
  }
}
ev$coverage_reps <- rbindlist(rows_reps)
ev$coverage <- rbindlist(rows)
ev$coverage

saveRDS(ev, EVIDENCE_PATH, version = 2)

# PART 6 -- OTHER PACKAGES, COMPETING DEATH, SUBGROUPS AND INTERVALS============
# dev/validation_packages.R holds each cell with its estimand and its rule, and
# helper-tte_competing.R the simulators, the exact truths and the fits.
# `$packages$cells` has the cells with the estimand of swereg, and
# `$packages$other_estimand` the others, which have no verdict.
# test-validation-packages.R applies each rule again to the stored numbers. This
# part runs before PART 5, which is the longest.
## the packages ====
# The rows of `d`, and one more row for each person lost before week 20: the week
# in which she is no longer seen. A loss is then observed at the start of a week,
# before the treatment and the outcome of that week.
.cmp_with_loss_rows <- function(d) {
  last <- .cmp_rows(d, !duplicated(d$id, fromLast = TRUE))
  lost <- .cmp_rows(
    last,
    last$period < .SCEN_T - 1L & last$Y_t == 0L & last$D_t == 0L
  )
  data.table::set(lost, j = "period", value = lost$period + 1L)
  out <- data.table::rbindlist(list(seen = d, lost = lost), idcol = "row_kind")
  data.table::set(out, j = "lost", value = as.integer(out$row_kind == "lost"))
  data.table::set(out, j = "row_kind", value = NULL)
  data.table::setorderv(out, c("id", "period"))
  return(out)
}

.cmp_formula <- function(...) {
  return(stats::as.formula(paste("~", paste(c(...), collapse = " + "))))
}

# The data of TrialEmulation, expanded and weighted, without the rows of a loss.
cmp_data_te <- function(d, scenario, estimand) {
  x <- .cmp_with_loss_rows(d)
  data.table::setnames(x, c("A_t", "Y_t"), c("treatment", "outcome"))
  first <- as.integer(x$period == 0L)
  data.table::set(x, j = "eligible", value = first)
  data.table::set(x, j = "is_start", value = first)
  # The treatment of week 0 is the arm, and that of a lost week is not seen. The
  # package needs one column for each earlier treatment.
  for (nm in c("sees_switch_0", "sees_switch_1")) {
    data.table::set(x, j = nm, value = as.integer(first == 0L & x$lost == 0L))
  }
  covariates <- .cmp_covariates(scenario)
  args <- list(
    data = x,
    model_var = "assigned_treatment",
    outcome_cov = .cmp_formula(covariates),
    estimand_type = toupper(estimand),
    first_period = 0,
    last_period = 0,
    quiet = TRUE
  )
  if (estimand == "pp") {
    args <- c(
      args,
      list(
        switch_n_cov = ~1,
        switch_d_cov = .cmp_formula(covariates),
        eligible_wts_0 = "sees_switch_0",
        eligible_wts_1 = "sees_switch_1"
      )
    )
  }
  if (any(x$lost == 1L)) {
    args <- c(
      args,
      list(
        use_censor_weights = TRUE,
        cense = "lost",
        pool_cense = if (estimand == "itt") "both" else "none",
        cense_n_cov = ~is_start,
        cense_d_cov = .cmp_formula("is_start", covariates)
      )
    )
  }
  # Nobody is lost in week 0, so that fitted probability is 1.
  prepared <- suppressWarnings(do.call(TrialEmulation::data_preparation, args))
  gone <- .cmp_rows(x, x$lost == 1L)
  long <- prepared$data
  lost_row <- paste(long$id, long$followup_time) %in%
    paste(gone$id, gone$period)
  return(.cmp_rows(long, !lost_row))
}

.CMP_TE_MODEL <- ~ assigned_treatment +
  assigned_treatment:followup_time +
  assigned_treatment:I(followup_time^2)

.cmp_predict_te <- function(fit, times, intervals = FALSE, ...) {
  p <- stats::predict(
    fit,
    predict_times = times,
    conf_int = intervals,
    type = "cum_inc",
    ...
  )
  n <- length(times)
  return(list(
    risk0 = p$assigned_treatment_0$cum_inc[n],
    risk1 = p$assigned_treatment_1$cum_inc[n],
    lo = if (intervals) p$difference[["2.5%"]][n] else NA_real_,
    hi = if (intervals) p$difference[["97.5%"]][n] else NA_real_
  ))
}

cmp_fit_te <- function(d, scenario, estimand, intervals = FALSE) {
  fit <- suppressWarnings(TrialEmulation::trial_msm(
    cmp_data_te(d, scenario, estimand),
    outcome_cov = .cmp_formula(.cmp_covariates(scenario)),
    estimand_type = toupper(estimand),
    model_var = .CMP_TE_MODEL,
    include_trial_period = ~1,
    use_sample_weights = FALSE,
    quiet = TRUE
  ))
  # stats::predict() finds the method that TrialEmulation registers.
  r <- .cmp_predict_te(fit, seq_len(.SCEN_T) - 1L, intervals)
  q <- .cmp_quantities(r$risk0, r$risk1)[1:2]
  return(.cmp_result("TrialEmulation", q, c(r$lo, NA), c(r$hi, NA)))
}

# The slopes of the weights of TrialEmulation. The weight of week k holds the
# probability of being seen and of adherence in the weeks 1 to k. The deviation
# model reads the weeks that are seen, and the loss model one more row for each
# loss. `is_start` takes week 0 out of both. The arguments `eligible_wts_0` and
# `eligible_wts_1` are for that purpose. In version 0.0.5
# calculate_switch_weights() reads `eligible_wts_1 == 0` for the people without
# earlier treatment, so it fits their model on the rows to leave out.
cmp_slopes_te <- function(d, scenario) {
  weights <- function(x, column) {
    first <- as.integer(x$period == 0L)
    data.table::set(x, j = "eligible", value = first)
    data.table::set(x, j = "is_start", value = first)
    dir <- tempfile("te-weights-")
    dir.create(dir)
    on.exit(unlink(dir, recursive = TRUE), add = TRUE)
    fitter <- TrialEmulation::stats_glm_logit(save_path = dir)
    models <- TrialEmulation::set_data(
      TrialEmulation::trial_sequence("PP"),
      data = as.data.frame(x),
      id = "id",
      period = "period",
      treatment = "A_t",
      outcome = "Y_t",
      eligible = "eligible"
    )
    models <- TrialEmulation::set_switch_weight_model(
      models,
      numerator = ~is_start,
      denominator = ~ is_start * (L0 + L1),
      model_fitter = fitter
    )
    if (column == "wtC") {
      models <- TrialEmulation::set_censor_weight_model(
        models,
        censor_event = "lost",
        numerator = ~is_start,
        denominator = ~ is_start + L0 + L1,
        pool_models = "none",
        model_fitter = fitter
      )
    }
    models <- suppressWarnings(
      TrialEmulation::calculate_weights(models, quiet = TRUE)
    )
    w <- data.table::as.data.table(TrialEmulation::ipw_data(models))
    data.table::setorderv(w, c("id", "period"))
    # The product over the weeks 1 to k, on the log scale.
    v <- log(w[[column]])
    v[w$period == 0L] <- 0
    total <- cumsum(v)
    start <- match(w$id, w$id)
    base <- .cmp_rows(d, d$period == 0L)
    person <- match(w$id, base$id)
    row <- data.table::data.table(
      tstart = w$period,
      treatment_baseline = base$A_t[person] == 1L,
      baseline_L0 = base$L0[person],
      baseline_L1 = base$L1[person]
    )
    # The weeks before the first deviation.
    off <- cumsum(w$treatment != base$A_t[person])
    use <- off == off[start]
    if (column == "wtC") {
      use <- use & w$lost == 0L
    }
    true <- scen_oracle_weights_s4(row)
    true <- if (column == "wtC") true$w_loss else true$w_deviation
    return(.cmp_slope(
      (total - total[start])[use],
      log(true)[use],
      paste(row$treatment_baseline, row$tstart)[use]
    ))
  }
  return(c(
    slope_loss = weights(.cmp_with_loss_rows(d), "wtC"),
    slope_deviation = weights(data.table::copy(d), "wtS")
  ))
}

# SEQTaRget. The flag of a loss is on the last row that is seen.
cmp_data_seq <- function(d, scenario) {
  last <- !duplicated(d$id, fromLast = TRUE)
  out <- data.table::data.table(
    id = d$id,
    time = d$period,
    eligible = as.integer(d$period == 0L),
    A = d$A_t,
    Y = d$Y_t,
    D = d$D_t,
    lost = as.integer(
      last & d$period < .SCEN_T - 1L & d$Y_t == 0L & d$D_t == 0L
    )
  )
  for (nm in .cmp_covariates(scenario)) {
    data.table::set(out, j = nm, value = d[[nm]])
  }
  return(out)
}

.CMP_SEQ_TIME <- "A_bas + followup + followup_sq + A_bas:followup + A_bas:followup_sq"

# One call of SEQuential(), without its messages.
.cmp_seq <- function(x, estimand, options, fixed = list(), varying = list()) {
  data.table::setDF(x)
  utils::capture.output(
    fit <- suppressWarnings(SEQTaRget::SEQuential(
      x,
      id.col = "id",
      time.col = "time",
      eligible.col = "eligible",
      treatment.col = "A",
      outcome.col = "Y",
      fixed.cols = as.list(fixed),
      time_varying.cols = as.list(varying),
      method = if (estimand == "itt") "ITT" else "censoring",
      options = do.call(SEQTaRget::SEQopts, options),
      verbose = FALSE
    ))
  )
  return(fit)
}

.cmp_seq_options <- function(x, scenario, estimand) {
  covariates <- .cmp_covariates(scenario)
  own <- paste(covariates, collapse = " + ")
  opt <- list(
    km.curves = TRUE,
    trial.include = FALSE,
    covariates = paste(.CMP_SEQ_TIME, "+", own),
    survival.max = .SCEN_T - 1,
    nthreads = 1L,
    ncores = 1L,
    seed = 1L
  )
  if (estimand == "pp") {
    opt <- c(opt, list(weighted = TRUE, numerator = "time", denominator = own))
  }
  if (any(x$lost == 1L)) {
    opt$weighted <- TRUE
    opt <- c(
      opt,
      list(
        cense = "lost",
        cense.numerator = "time",
        cense.denominator = own
      )
    )
  }
  if (.cmp_has_death(scenario)) {
    opt$compevent <- "D"
  }
  return(opt)
}

# The two risks at the last time, from the table of risk_data().
.cmp_seq_risks <- function(fit, position = 1L) {
  r <- SEQTaRget::risk_data(fit)
  if (!is.data.frame(r)) {
    r <- r[[position]] # one table for each level of a subgroup
  }
  r <- as.data.frame(r)
  r <- r[r$Followup == max(r$Followup), ]
  return(c(r$Risk[r$A == "0"], r$Risk[r$A == "1"]))
}

cmp_fit_seq <- function(d, scenario, estimand, n_boot = 0L, seed = 1L) {
  x <- cmp_data_seq(d, scenario)
  opt <- .cmp_seq_options(x, scenario, estimand)
  if (n_boot > 0L) {
    opt$bootstrap <- TRUE
    opt$bootstrap.nboot <- n_boot
    opt$seed <- seed
  }
  if (scenario == "two levels") {
    opt$subgroup <- "G"
    opt$covariates <- paste(.CMP_SEQ_TIME, "+ L0")
  }
  fit <- .cmp_seq(x, estimand, opt, fixed = .cmp_covariates(scenario))
  if (scenario == "two levels") {
    rd <- vapply(1:2, function(i) diff(.cmp_seq_risks(fit, i)), numeric(1))
    return(.cmp_result(
      "SEQTaRget",
      c(rd_level0 = rd[1L], rd_level1 = rd[2L], rd_diff = rd[2L] - rd[1L])
    ))
  }
  risk <- .cmp_seq_risks(fit)
  lo <- hi <- NA_real_
  if (n_boot > 0L) {
    b <- as.data.frame(SEQTaRget::risk_comparison(fit))
    # The package gives the risk of A_y minus that of A_x.
    b <- b[b$Followup == max(b$Followup) & endsWith(paste(b$A_x), "_0"), ]
    lo <- b[["RD 95% LCI"]]
    hi <- b[["RD 95% UCI"]]
    stopifnot(length(lo) == 1L, length(hi) == 1L)
  }
  q <- .cmp_quantities(risk[1L], risk[2L])[1:2]
  return(.cmp_result("SEQTaRget", q, c(lo, NA), c(hi, NA)))
}

cmp_slopes_seq <- function(d, scenario) {
  x <- cmp_data_seq(d, scenario)
  opt <- .cmp_seq_options(x, scenario, "pp")
  opt$data.return <- TRUE
  opt$km.curves <- FALSE
  fit <- .cmp_seq(x, "pp", opt, fixed = .cmp_covariates(scenario))
  w <- data.table::as.data.table(SEQTaRget::SEQ_data(fit))
  w <- .cmp_rows(w, !is.na(w$Y))
  row <- data.table::data.table(
    tstart = w$followup,
    treatment_baseline = as.character(w$A_bas) == "1",
    baseline_L0 = w$L0,
    baseline_L1 = w$L1
  )
  true <- scen_oracle_weights_s4(row)
  # The loss of a week is flagged on its own row, so the true weight of week k
  # holds k + 1 factors.
  data.table::set(row, j = "tstart", value = row$tstart + 1L)
  true_loss <- scen_oracle_weights_s4(row)$w_loss
  cell <- paste(row$treatment_baseline, row$tstart)
  return(c(
    slope_loss = .cmp_slope(log(w$cense1), log(true_loss), cell),
    slope_deviation = .cmp_slope(
      log(w$weight / w$cense1),
      log(true$w_deviation),
      cell
    )
  ))
}

# TTE: weights of est_wt() and the curve of curve_tte(). The rows go to the first
# week of loss or deviation, and each weight holds the weeks up to its own row.
.cmp_tte_weight <- function(x, stay, terms, start = TRUE) {
  data.table::set(x, j = "stay", value = as.integer(stay))
  if (all(stay)) {
    return(rep(1, nrow(x)))
  }
  own <- paste0("A * (", paste(terms, collapse = " + "), ")")
  first <- if (start) "is_start +" else ""
  w <- suppressWarnings(TTE::est_wt(
    stats::as.formula(paste("stay ~", first, own)),
    data = x,
    numerator = stats::as.formula(paste("stay ~", first, "A")),
    type = "adherence",
    id = "pt",
    time = "time",
    cumulative = TRUE,
    lag = 0L,
    truncate = c(0, 1),
    # The default bound of 1e-6 is above some probabilities of a deviation, and
    # it has no effect on the probability of staying.
    eps = 1e-12
  ))
  return(w$detail$weight_untruncated)
}

.cmp_tte_curve <- function(x, treatment_terms, deviation_terms, loss_terms) {
  # x: pt, time, A (arm), A_t, lost, code (0, 1 outcome, 2 death), covariates.
  data.table::set(x, j = "is_start", value = as.integer(x$time == 0L))
  w_loss <- .cmp_tte_weight(x, x$lost == 0L, loss_terms)
  data.table::set(x, j = "w_loss", value = w_loss)
  x <- .cmp_rows(x, x$lost == 0L)
  stay <- x$A_t == x$A
  w_deviation <- .cmp_tte_weight(x, stay, deviation_terms)
  base <- .cmp_rows(x, x$time == 0L)
  w_treatment <- TTE::est_wt(
    stats::as.formula(paste("A ~", paste(treatment_terms, collapse = " + "))),
    data = base,
    type = "treatment",
    truncate = c(0, 1)
  )$detail$weight_untruncated
  w <- TTE::combine_wt(
    x$w_loss,
    w_deviation,
    w_treatment[match(x$pt, base$pt)],
    truncate = c(0, 1)
  )
  data.table::set(x, j = "w", value = w$weight)
  curve <- TTE::curve_tte(
    .cmp_rows(x, stay),
    time = "time",
    event = "code",
    treatment = "A",
    weights = "w",
    type = "aj"
  )$curves
  last <- curve$time == max(curve$time)
  return(c(
    curve$risk[last & curve$value == "0"],
    curve$risk[last & curve$value == "1"]
  ))
}

cmp_fit_tte <- function(d, scenario, estimand) {
  x <- .cmp_with_loss_rows(d)
  start <- .cmp_rows(d, d$period == 0L)
  arm <- start$A_t[match(x$id, start$id)]
  out <- data.table::data.table(
    pt = x$id,
    time = x$period,
    A = arm,
    A_t = if (estimand == "itt") arm else x$A_t,
    lost = x$lost,
    code = x$Y_t + 2L * x$D_t
  )
  covariates <- .cmp_covariates(scenario)
  for (nm in covariates) {
    data.table::set(out, j = nm, value = x[[nm]])
  }
  # Rows after the first deviation go.
  off <- out$A_t != out$A
  before <- cumsum(off) - off
  out <- .cmp_rows(out, before == before[match(out$pt, out$pt)])
  risk <- .cmp_tte_curve(out, covariates, covariates, covariates)
  return(.cmp_result("TTE", .cmp_quantities(risk[1L], risk[2L])[1:2]))
}

# adjustedCurves on one row per person.
cmp_fit_adjusted <- function(d, scenario) {
  last <- .cmp_rows(d, !duplicated(d$id, fromLast = TRUE))
  x <- data.frame(
    time = last$period + 1,
    code = last$Y_t + 2L * last$D_t,
    A = factor(last$arm),
    L0 = last$L0
  )
  # Follow-up without an event ends after the events of week 20.
  x$time[x$code == 0L] <- .SCEN_T + 0.5
  model <- stats::glm(A ~ L0, data = x, family = stats::binomial())
  a <- adjustedCurves::adjustedcif(
    data = x,
    variable = "A",
    ev_time = "time",
    event = "code",
    cause = 1,
    method = "iptw",
    treatment_model = model,
    times = .SCEN_T
  )$adj
  return(.cmp_result(
    "adjustedCurves",
    .cmp_quantities(a$cif[a$group == "0"], a$cif[a$group == "1"])[4:5]
  ))
}

## The same weights, the same curve ====

# The risks of both arms from a function of (rows of one arm, times), next to
# those of swereg: the pair with the largest absolute difference, and that
# difference.
.cmp_worst <- function(ours, theirs) {
  gap <- abs(ours - theirs)
  i <- which.max(gap)
  stopifnot(length(ours) == length(theirs), !anyNA(gap))
  return(list(swereg = ours[i], package = theirs[i], difference = gap[i]))
}

# `trial` is a prepared enrollment, `weight` its weight column and `formula` the
# treatment model of a baseline weight, or NULL when the weight changes over time.
cmp_equal_curves <- function(trial, weight, formula = NULL) {
  x <- data.table::copy(trial$data)
  curve <- trial$survival_curve(weight)
  arms <- c(FALSE, TRUE)
  ours <- lapply(c(risk = "risk", risk_death = "risk_death"), function(nm) {
    return(unlist(lapply(arms, function(a) {
      return(curve[[nm]][curve$treatment_baseline == a])
    })))
  })
  times <- sort(unique(x$tstop))
  code <- x$event + 2L * x$event_death
  results <- list()

  fit <- lapply(arms, function(a) {
    y <- .cmp_rows(x, x$treatment_baseline == a)
    cause <- factor(
      y$event + 2L * y$event_death,
      levels = 0:2,
      labels = c("none", "outcome", "death")
    )
    s <- summary(
      survival::survfit(
        survival::Surv(y$tstart, y$tstop, cause) ~ 1,
        weights = y[[weight]],
        id = y$enrollment_person_trial_id
      ),
      times = times,
      extend = TRUE
    )
    p <- s$pstate
    colnames(p) <- s$states
    return(p)
  })
  results$survival <- list(
    risk = c(fit[[1L]][, "outcome"], fit[[2L]][, "outcome"]),
    risk_death = c(fit[[1L]][, "death"], fit[[2L]][, "death"])
  )

  # One row for each step of the time grid.
  grid <- c(0, times)
  from <- match(x$tstart, grid)
  steps <- match(x$tstop, times) - from + 1L
  at <- rep(seq_len(nrow(x)), steps)
  position <- sequence(steps)
  long <- data.frame(
    time = from[at] + position - 1L,
    code = ifelse(position == steps[at], code[at], 0L),
    A = as.integer(x$treatment_baseline)[at],
    w = x[[weight]][at]
  )
  own <- lapply(1:2, function(cause) {
    k <- TTE::curve_tte(
      long,
      time = "time",
      event = "code",
      treatment = "A",
      weights = "w",
      type = "aj",
      cause = cause
    )$curves
    return(unlist(lapply(c("0", "1"), function(a) {
      one <- k[k$value == a, ]
      # A time after the last row of an arm keeps the latest risk.
      return(one$risk[findInterval(seq_along(times), one$time)])
    })))
  })
  results$TTE <- list(risk = own[[1L]], risk_death = own[[2L]])

  keep <- list(survival = NULL, TTE = NULL)
  if (!is.null(formula)) {
    last <- .cmp_rows(
      x,
      !duplicated(x$enrollment_person_trial_id, fromLast = TRUE)
    )
    one <- as.data.frame(last)
    one$X <- last$tstop
    one$E <- last$event + 2L * last$event_death
    one$treatment_baseline <- as.integer(last$treatment_baseline)
    fit <- causalCmprsk::fit.nonpar(
      df = one,
      X = "X",
      E = "E",
      trt.formula = formula,
      wtype = "stab.ATE"
    )
    pick <- function(k) c(fit$trt.0[[k]]$CIF, fit$trt.1[[k]]$CIF)
    results$causalCmprsk <- list(risk = pick("Ev=1"), risk_death = pick("Ev=2"))
    # The package reports the times with an event only.
    i <- match(fit$time, times)
    keep$causalCmprsk <- c(i, i + length(times))
  }
  out <- lapply(names(results), function(package) {
    return(data.table::rbindlist(lapply(names(ours), function(nm) {
      mine <- ours[[nm]]
      if (!is.null(keep[[package]])) {
        mine <- mine[keep[[package]]]
      }
      return(data.table::data.table(
        name = package,
        quantity = nm,
        data.table::as.data.table(.cmp_worst(mine, results[[package]][[nm]])),
        n_compared = length(mine)
      ))
    })))
  })
  return(data.table::rbindlist(out))
}

# survival::mgus2 as an enrollment: the time to progression, with death without
# it as the competing event, in men (intervention) and women. The follow-up is in
# months, one row per person.
cmp_mgus2 <- function() {
  m <- survival::mgus2
  m <- m[stats::complete.cases(m[, c("age", "mspike", "sex")]), ]
  stop <- ifelse(m$pstat == 1, m$ptime, m$futime)
  panel <- data.table::data.table(
    enrollment_person_trial_id = m$id,
    tstart = 0L,
    tstop = as.integer(stop),
    treatment_baseline = m$sex == "M",
    time_treatment = m$sex == "M",
    event = as.integer(m$pstat == 1),
    dead = as.integer(m$pstat == 0 & m$death == 1),
    person_weeks = as.integer(stop),
    baseline_age = m$age,
    baseline_mspike = m$mspike
  )
  return(.cmp_enrollment(
    panel,
    c("baseline_age", "baseline_mspike"),
    "itt",
    max(stop),
    death_var = "dead"
  ))
}

## Treatment weights and balance ====

# WeightIt with the formula that swereg fits, on the rows at time zero.
cmp_equal_ipw <- function(trial, confounders, period = FALSE) {
  start <- .cmp_rows(trial$data, trial$data$tstart == 0)
  arm <- trial$design$treatment_var
  terms <- confounders
  if (period) {
    terms <- c(terms, trial$ps_fit$period_term)
    # The spline of WeightIt has to be the one of the fit.
    stopifnot(nzchar(trial$ps_fit$period_term))
  }
  w <- WeightIt::weightit(
    stats::as.formula(paste(arm, "~", paste(terms, collapse = " + "))),
    data = as.data.frame(start),
    method = "glm",
    estimand = "ATE",
    stabilize = TRUE
  )$weights
  return(.cmp_worst(start$ipw, w))
}

# The standardised mean difference of swereg and that of cobalt.
cmp_equal_smd <- function(x, arm, w) {
  ours <- swereg:::.tte_rd_sg_smd(x, w, arm)
  theirs <- abs(cobalt::col_w_smd(
    matrix(x, ncol = 1L, dimnames = list(NULL, "x")),
    treat = as.integer(arm),
    s.weights = w,
    std = TRUE,
    s.d.denom = "pooled"
  ))
  return(list(
    swereg = ours,
    package = unname(theirs),
    difference = abs(ours - unname(theirs))
  ))
}

keogh_replicate <- function(seed, n = .KEOGH$n) {
  x <- keogh_simulate(seed, n)
  h <- .KEOGH$visits
  long <- .cmp_nested(x, "L")
  ours <- lapply(c(FALSE, TRUE), function(next_visit) {
    trial <- cmp_nested_trial(
      long,
      "L",
      "pp",
      h,
      last_time = h - 1L,
      next_visit = next_visit
    )
    label <- if (next_visit) {
      "swereg, confounder of the next visit"
    } else {
      "swereg"
    }
    return(data.table::rbindlist(lapply(
      c("untruncated", "truncated"),
      function(w) {
        rd <- trial$risk_difference(
          .VAL_WEIGHTS$pp[[w]],
          n_boot = 1L,
          seed = 1L
        )
        q <- .keogh_quantities(rd$risk_comparator[h], rd$risk_intervention[h])
        one <- .cmp_result(label, q)
        data.table::set(one, j = "weight", value = w)
        return(one)
      }
    )))
  })

  te <- data.table::copy(x)
  data.table::setnames(
    te,
    c("time", "A", "Y"),
    c("period", "treatment", "outcome")
  )
  prepared <- suppressWarnings(TrialEmulation::data_preparation(
    te,
    model_var = "assigned_treatment",
    outcome_cov = ~L,
    estimand_type = "PP",
    switch_n_cov = ~1,
    switch_d_cov = ~L,
    quiet = TRUE
  ))
  fit <- suppressWarnings(TrialEmulation::trial_msm(
    prepared,
    outcome_cov = ~L,
    estimand_type = "PP",
    model_var = .CMP_TE_MODEL,
    include_trial_period = ~trial_period,
    use_sample_weights = FALSE,
    quiet = TRUE
  ))
  # The target population of the paper: everybody at the first visit.
  base <- .cmp_rows(
    prepared$data,
    prepared$data$trial_period == 0 & prepared$data$followup_time == 0
  )
  r <- .cmp_predict_te(fit, seq_len(h) - 1L, newdata = base)

  seq_fit <- .cmp_seq(
    data.table::copy(x),
    "pp",
    list(
      km.curves = TRUE,
      covariates = paste(.CMP_SEQ_TIME, "+ trial + L_bas"),
      survival.max = h - 1,
      weighted = TRUE,
      numerator = "time",
      denominator = "L",
      nthreads = 1L,
      ncores = 1L,
      seed = 1L
    ),
    varying = "L"
  )
  risk <- .cmp_seq_risks(seq_fit)

  own <- data.table::copy(long)
  data.table::set(own, j = "lost", value = 0L)
  data.table::set(own, j = "code", value = own$Y)
  off <- own$A_t != own$A
  before <- cumsum(off) - off
  own <- .cmp_rows(own, before == before[match(own$pt, own$pt)])
  tte <- .cmp_tte_curve(own, c("L", "factor(trial)"), "L", "L")

  return(data.table::rbindlist(c(
    ours,
    list(
      .cmp_result("TrialEmulation", .keogh_quantities(r$risk0, r$risk1)),
      .cmp_result("SEQTaRget", .keogh_quantities(risk[1L], risk[2L])),
      .cmp_result("TTE", .keogh_quantities(tte[1L], tte[2L]))
    )
  )))
}

## SEQTaRget::SEQdata ====

# The RD after 12 intervals in the example data of SEQTaRget, from both packages.
cmp_seqdata <- function(estimand, n_boot = 500L) {
  s <- as.data.frame(SEQTaRget::SEQdata)
  x <- data.table::data.table(
    id = s$ID,
    time = s$time,
    eligible = s$eligible,
    A = s$tx_init,
    Y = s$outcome,
    sex = s$sex,
    N = s$N,
    L = s$L,
    P = s$P
  )
  data.table::setorderv(x, c("id", "time"))
  columns <- c("sex", "N", "L", "P")
  h <- 12L
  long <- .cmp_nested(x, columns, width = h)
  # A trial ends at its first outcome.
  before <- cumsum(long$Y) - long$Y
  long <- .cmp_rows(long, before == before[match(long$pt, long$pt)])
  trial <- cmp_nested_trial(
    long,
    columns,
    estimand,
    h,
    last_time = max(x$time)
  )
  rd <- trial$risk_difference(
    .VAL_WEIGHTS[[estimand]][["untruncated"]],
    n_boot = n_boot,
    seed = 1L
  )
  opt <- list(
    km.curves = TRUE,
    covariates = paste(
      .CMP_SEQ_TIME,
      "+ trial + trial_sq + sex + N_bas + L_bas + P_bas"
    ),
    followup.max = h - 1,
    survival.max = h - 1,
    nthreads = 1L,
    ncores = 1L,
    seed = 1L
  )
  if (estimand == "pp") {
    opt <- c(
      opt,
      list(
        weighted = TRUE,
        numerator = "time",
        denominator = "sex + N + L + P"
      )
    )
  }
  fit <- .cmp_seq(x, estimand, opt, fixed = "sex", varying = c("N", "L", "P"))
  last <- nrow(rd)
  return(list(
    swereg = rd$rd[last],
    package = diff(.cmp_seq_risks(fit)),
    se = stats::sd(attr(rd, "rd_boot")[, last]),
    n_person_trials = data.table::uniqueN(long$pt),
    n_events = sum(trial$data$event)
  ))
}

# The estimates of every package in one data set of the scenario.
cmp_replicate <- function(scenario, seed, N = .CMP_N) {
  return(.cmp_one_thread({
    d <- cmp_simulate(scenario, N, seed)
    base <- .cmp_base(scenario)
    if (grepl("no loss", scenario, fixed = TRUE)) {
      # The line of the risk with a competing death.
      trial <- cmp_prepare(d, scenario, "itt")
      out <- rbind(
        cmp_estimates_swereg(trial, "itt"),
        cmp_fit_adjusted(d, scenario)
      )
      return(.cmp_label(out, scenario, seed, "itt"))
    }
    data.table::rbindlist(lapply(c("itt", "pp"), function(estimand) {
      trial <- cmp_prepare(d, scenario, estimand)
      out <- list(cmp_estimates_swereg(trial, estimand))
      if (estimand == "itt" && scenario %in% c("s2", "s3", "s4")) {
        out$ipw <- .cmp_result(
          "swereg",
          cmp_slopes_swereg(trial, scenario, estimand)
        )
      }
      if (estimand == "pp" && base == "s4") {
        out$weights <- .cmp_result(
          "swereg",
          cmp_slopes_swereg(trial, scenario, estimand)
        )
        if (!.cmp_has_death(scenario)) {
          out$weights_te <- .cmp_result(
            "TrialEmulation",
            cmp_slopes_te(d, scenario)
          )
          out$weights_seq <- .cmp_result(
            "SEQTaRget",
            cmp_slopes_seq(d, scenario)
          )
        }
      }
      out$te <- cmp_fit_te(d, scenario, estimand)
      out$seq <- cmp_fit_seq(d, scenario, estimand)
      out$tte <- cmp_fit_tte(d, scenario, estimand)
      return(.cmp_label(data.table::rbindlist(out), scenario, seed, estimand))
    }))
  }))
}

# The RD of each level and their difference.
cmp_levels_replicate <- function(
  seed,
  N = .CMP_N,
  n_boot = 2L,
  packages = TRUE
) {
  scenario <- "two levels"
  return(.cmp_one_thread({
    d <- cmp_simulate(scenario, N, seed)
    data.table::rbindlist(lapply(c("itt", "pp"), function(estimand) {
      trial <- cmp_prepare(d, scenario, estimand)
      out <- lapply(c("untruncated", "truncated"), function(w) {
        r <- trial$rd_by_subgroup(
          .VAL_WEIGHTS[[estimand]][[w]],
          "baseline_G",
          n_boot = n_boot,
          seed = seed
        )
        return(data.table::data.table(
          package = "swereg",
          weight = w,
          quantity = c("rd_level0", "rd_level1", "rd_diff"),
          estimate = c(r$rd, r$rd_diff[2L]),
          lo = c(r$rd_lo, r$rd_diff_lo[2L]),
          hi = c(r$rd_hi, r$rd_diff_hi[2L])
        ))
      })
      if (packages) {
        out$seq <- cmp_fit_seq(d, scenario, estimand)
      }
      return(.cmp_label(data.table::rbindlist(out), scenario, seed, estimand))
    }))
  }))
}

# The intervals of one data set. The packages run where `packages` is TRUE.
cmp_interval_replicate <- function(
  scenario,
  estimand,
  seed,
  packages,
  N = .CMP_N_INTERVAL,
  n_boot = 500L,
  n_boot_seq = 100L
) {
  return(.cmp_one_thread({
    d <- cmp_simulate(scenario, N, seed)
    out <- list(cmp_estimates_swereg(
      cmp_prepare(d, scenario, estimand),
      estimand,
      n_boot = n_boot,
      seed = seed
    ))
    if (packages) {
      set.seed(seed)
      out$te <- cmp_fit_te(d, scenario, estimand, intervals = TRUE)
      out$seq <- cmp_fit_seq(
        d,
        scenario,
        estimand,
        n_boot = n_boot_seq,
        seed = seed
      )
    }
    .cmp_label(data.table::rbindlist(out), scenario, seed, estimand)
  }))
}

# The cells of one data set, or of the paper.
cmp_single <- function(cells, keogh, seed = .CMP_SEEDS$one) {
  add <- function(x, scenario, estimand, quantity, package) {
    return(data.table::data.table(
      scenario = scenario,
      estimand = estimand,
      quantity = quantity,
      package = package,
      swereg = x$swereg,
      package_estimate = x$package,
      difference = x$difference,
      R = 1L
    ))
  }
  out <- list()
  for (scenario in paste0("s", 1:4)) {
    d <- cmp_simulate(scenario, .CMP_N, seed + 1L)
    trial <- cmp_prepare(d, scenario, "itt")
    own <- paste0("baseline_", .cmp_covariates(scenario))
    out[[length(out) + 1L]] <- add(
      cmp_equal_ipw(trial, own),
      scenario,
      "itt",
      "ipw",
      "WeightIt"
    )
    start <- .cmp_rows(trial$data, trial$data$tstart == 0L)
    for (nm in if (scenario != "s1") .cmp_covariates(scenario)) {
      out[[length(out) + 1L]] <- add(
        cmp_equal_smd(
          start[[paste0("baseline_", nm)]],
          start$treatment_baseline,
          start$ipw
        ),
        scenario,
        "itt",
        paste0("smd_", nm),
        "cobalt"
      )
    }
  }
  trial <- per_prepare(per_panel("mix", seed = seed + 2L), "itt")
  out[[length(out) + 1L]] <- add(
    cmp_equal_ipw(trial, .PER_CONFOUNDERS, period = TRUE),
    "period mix",
    "itt",
    "ipw",
    "WeightIt"
  )
  ours <- swereg:::.tte_period_balance(trial)
  start <- .cmp_rows(trial$data, trial$data$tstart == 0L)
  period <- as.numeric(start$enrollment_period_id)
  weights <- list(
    unweighted = rep(1, nrow(start)),
    ipw = start$ipw,
    ipw_trunc = start$ipw_trunc
  )
  for (nm in names(weights)) {
    theirs <- vapply(
      list(period, (period - mean(period))^2),
      function(x) cmp_equal_smd(x, start$sim_arm, weights[[nm]])$package,
      numeric(1)
    )
    x <- list(swereg = ours[[nm]], package = max(theirs))
    x$difference <- abs(x$swereg - x$package)
    out[[length(out) + 1L]] <- add(
      x,
      "period mix",
      "itt",
      paste0("period_balance_", nm),
      "cobalt"
    )
  }

  curves <- function(trial, scenario, estimand, weight, formula) {
    x <- cmp_equal_curves(trial, weight, formula)
    return(add(x, scenario, estimand, x$quantity, x$name))
  }
  scenario <- "s4 + death"
  d <- cmp_simulate(scenario, .CMP_N, seed + 3L)
  out[[length(out) + 1L]] <- curves(
    cmp_prepare(d, scenario, "pp"),
    scenario,
    "pp",
    "analysis_weight_pp",
    NULL
  )
  scenario <- "s2 + death, no loss"
  d <- cmp_simulate(scenario, .CMP_N, seed + 4L)
  out[[length(out) + 1L]] <- curves(
    cmp_prepare(d, scenario, "itt"),
    scenario,
    "itt",
    "ipw",
    treatment_baseline ~ baseline_L0
  )
  out[[length(out) + 1L]] <- curves(
    cmp_mgus2(),
    "survival::mgus2",
    "itt",
    "ipw",
    treatment_baseline ~ baseline_age + baseline_mspike
  )

  for (estimand in c("itt", "pp")) {
    x <- cmp_seqdata(estimand)
    row <- add(
      c(x, list(difference = x$package - x$swereg)),
      "SEQTaRget::SEQdata",
      estimand,
      "rd_h12",
      "SEQTaRget"
    )
    data.table::set(row, j = "swereg_se", value = x$se)
    out[[length(out) + 1L]] <- row
  }

  # The truth of the paper is its mean estimate minus its bias. It comes from 1
  # million people in each arm.
  scenario <- "Keogh 2023, scenario 1"
  first <- .cmp_rows(keogh, keogh$population == "first")
  for (arm in c("treated", "untreated")) {
    k <- if (arm == "treated") "s1" else "s0"
    printed <- .KEOGH_TABLE[[k]] - .KEOGH_TABLE[[paste0(k, "_bias")]]
    quantity <- paste0("survival_", arm, "_h", 1:5)
    mine <- .cmp_rows(first, first$quantity %in% quantity)
    stopifnot(identical(mine$quantity, quantity))
    out[[length(out) + 1L]] <- data.table::data.table(
      scenario = scenario,
      estimand = "pp",
      quantity = quantity,
      package = "Keogh 2023, Table 3",
      truth = mine$truth,
      truth_se = mine$truth_se,
      package_estimate = printed,
      package_se = sqrt(printed * (1 - printed) / 1e6),
      difference = printed - mine$truth,
      R = 1L
    )
  }
  return(data.table::rbindlist(out, fill = TRUE))
}

## the run ====
CORES_6 <- val_cores(min(16L, MAX_WORKERS))
cells <- validation_cells()

## the exact truths, against a simulation of 2 million persons in each arm ====
grid <- CJ(
  scenario = paste0("s", 1:4, " + death"),
  estimand = c("itt", "pp")
)
truth_check <- val_map(nrow(grid), cores = min(4L, CORES_6), FUN = function(i) {
  cmp_truth_simulated(grid$scenario[i], grid$estimand[i])
})
truth_check[, z := (simulated - exact) / se]
truth_check
keogh <- keogh_truth()

## replicates ====
jobs <- CJ(scenario = .CMP_SCENARIOS, r = seq_len(.CMP_REPLICATES$rd))
rd_reps <- val_map(nrow(jobs), cores = CORES_6, FUN = function(i) {
  cmp_replicate(jobs$scenario[i], .CMP_SEEDS$rd + jobs$r[i])
})
levels_reps <- val_map(
  .CMP_REPLICATES$levels,
  cores = CORES_6,
  FUN = function(r) {
    cmp_levels_replicate(.CMP_SEEDS$levels + r)
  }
)
keogh_reps <- val_map(
  .CMP_REPLICATES$keogh,
  cores = CORES_6,
  FUN = function(r) {
    .cmp_one_thread(.cmp_label(
      keogh_replicate(.CMP_SEEDS$keogh + r),
      "Keogh 2023, scenario 1",
      .CMP_SEEDS$keogh + r,
      "pp"
    ))
  }
)

## intervals: 500 bootstrap draws for swereg, 100 for SEQTaRget (its default) ====
jobs_interval <- unique(cells[
  line == "intervals" &
    startsWith(quantity, "cover_") &
    scenario != "two levels",
  c("scenario", "estimand")
])
n_interval <- nrow(jobs_interval) * .CMP_REPLICATES$interval
interval_reps <- val_map(n_interval, cores = CORES_6, FUN = function(i) {
  # The data sets of one replicate share a seed.
  job <- (i - 1L) %% nrow(jobs_interval) + 1L
  r <- (i - 1L) %/% nrow(jobs_interval) + 1L
  cmp_interval_replicate(
    jobs_interval$scenario[job],
    jobs_interval$estimand[job],
    .CMP_SEEDS$interval + r,
    packages = jobs_interval$scenario[job] == "s2"
  )
})
levels_interval_reps <- val_map(
  .CMP_REPLICATES$interval,
  cores = CORES_6,
  FUN = function(r) {
    cmp_levels_replicate(
      .CMP_SEEDS$interval + r,
      N = .CMP_N_INTERVAL,
      n_boot = 500L,
      packages = FALSE
    )
  }
)
interval_reps <- rbind(
  interval_reps,
  levels_interval_reps[quantity == "rd_diff"]
)
cover <- c(
  rd_h20 = "cover_rd",
  log_rr_h20 = "cover_rr",
  rd_death_h20 = "cover_rd_death",
  rd_diff = "cover_rd_diff"
)
interval_reps <- cmp_rename_quantity(interval_reps, cover)

## the test of effect modification when the RDs are equal ====
jobs_equal <- CJ(
  scenario = names(.CMP_EQUAL),
  r = seq_len(.CMP_REPLICATES$equal)
)
equal_reps <- val_map(nrow(jobs_equal), cores = CORES_6, FUN = function(i) {
  cmp_equal_replicate(
    jobs_equal$scenario[i],
    .CMP_SEEDS$equal + jobs_equal$r[i]
  )
})

## the tables ====
simulated <- cells[
  rule %in%
    c("truth_3se", "report") &
    quantity != "rejection" &
    scenario != "SEQTaRget::SEQdata"
]
truth <- cmp_truth_table(simulated, keogh)
# The replicates of the declared quantities, and swereg beside each package.
declared <- unique(cells[, .(scenario, estimand, quantity)])
reps <- merge(
  rbind(rd_reps, levels_reps, keogh_reps),
  declared,
  by = c("scenario", "estimand", "quantity")
)
interval_reps <- merge(
  interval_reps,
  cells[line == "intervals", .(scenario, estimand, quantity, package)],
  by = c("scenario", "estimand", "quantity", "package")
)
held <- .cmp_shares(interval_reps, truth)
rejected <- equal_reps[
  !is.na(p_value),
  .(
    scenario,
    estimand = "itt",
    quantity = "rejection",
    package = "swereg",
    weight = "untruncated",
    estimate = as.numeric(p_value < 0.05)
  )
]
truth <- rbind(
  truth,
  data.table(
    scenario = names(.CMP_EQUAL),
    estimand = "itt",
    quantity = "rejection",
    package = "swereg",
    truth = 0.05,
    truth_se = 0,
    limit = NA_real_
  )
)
single <- cmp_single(cells, keogh)
table_all <- cmp_share_bounds(cmp_table(
  cells,
  VALIDATION_RULES,
  rbind(reps, held, rejected, fill = TRUE),
  truth,
  single,
  VERSIONS
))
ev$packages <- list(
  rules = VALIDATION_RULES,
  estimands = VALIDATION_ESTIMANDS,
  declared = cells,
  cells = table_all[!(same %in% FALSE)],
  other_estimand = table_all[same %in% FALSE][, verdict := NULL][],
  truth_check = truth_check,
  keogh_truth = keogh,
  rejection = cmp_rejection_table(equal_reps),
  reps = reps[, .(
    scenario,
    estimand,
    quantity,
    package,
    weight,
    seed,
    estimate
  )],
  interval_reps = interval_reps[, .(
    scenario,
    estimand,
    quantity,
    package,
    weight,
    seed,
    estimate,
    lo,
    hi
  )],
  equal_reps = equal_reps
)
ev$packages$cells[, .N, by = .(line, rule, verdict)]
ev$packages$cells[verdict == "disagrees"]
ev$packages$rejection
saveRDS(ev, EVIDENCE_PATH, version = 2)

# PART 5 -- THE PERIOD IN THE WEIGHTS, AND THE THREE RATE RATIOS==============
# The full tier of test-period-irr-comparison.R. helper-tte_period.R states the
# four situations and their parameters. Each has 200 replicates of about 40,000
# person-trials at seeds .PER_SEEDS + r, both estimands on the same panel, and
# truncated and untruncated weights. For `effect`, `period_truth` also holds the
# value of each fitted ratio in one data set of 2.04 million person-trials. A
# fitted ratio can differ there from the marginal ratio. Each such fit needs
# about 27 GB of memory with R_MAX_VSIZE at 20 GB, and more without the limit.
# The replicates run in at most 16 worker processes of about 1.2 GB each. The
# truth and the large data sets run in the main process, when no worker runs.
R_PERIOD <- 200L
ev$period_truth <- rbindlist(lapply(.PER_SITUATIONS, function(situation) {
  rbindlist(lapply(c("itt", "pp"), function(estimand) {
    per_truth(situation, estimand)
  }))
}))
ev$period_truth
ev$period_reps <- NULL
for (situation in .PER_SITUATIONS) {
  ev$period_reps <- rbind(
    ev$period_reps,
    per_replicates(
      situation,
      R = R_PERIOD,
      cores = val_cores(min(16L, MAX_WORKERS))
    )
  )
  ev$period_summary <- per_summary(ev$period_reps, ev$period_truth)
  saveRDS(ev, EVIDENCE_PATH, version = 2)
}
ev$period_summary
per_paired(ev$period_reps)

# PART 7 -- THE LARGE DATA SETS OF PART 5======================================
for (estimand in c("itt", "pp")) {
  ev$period_truth <- rbind(
    ev$period_truth,
    per_large_sample("effect", estimand, ev$period_reps),
    fill = TRUE
  )
  saveRDS(ev, EVIDENCE_PATH, version = 2)
}
ev$period_truth

# END===========================================================================
ev <- end_run(ev, "all")
