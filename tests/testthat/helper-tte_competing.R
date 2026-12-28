# Simulations with a competing death, a subgroup and nested trials, their truths,
# the fits of swereg and the validation tables. PART 6 of
# dev/generate_validation_evidence.R runs them, and it holds the fits of the
# other packages: R CMD check reads this directory, and those packages are in no
# field of DESCRIPTION. test-validation-packages.R reads the stored results only.
#
# dev/validation_packages.R states the estimand of each package and the rule of
# each cell.
#
# --- The parameters, fixed on 2026-12-25 before the first run ------------------
#
# Competing death. In each week a person without the outcome dies with
#   logit P = -4.3 + 0.4 A + 0.4 L0 (+ 0.3 L1 in s4).
# The outcome is drawn first, then the death, then the loss after the week. The
# treatment raises mortality, so part of its effect on the outcome goes through
# death. About 1.5% die in a week, which makes the risk with death as a competing
# event clearly smaller than the risk if nobody died.
#
# Two levels. G is 1 in 40%. It raises the start of treatment, the switching and
# the outcome, and the treatment effect is weaker in G = 1.
#
# Equal RDs. Each woman has two trials, and her level changes between them with
# probability 0.3. One uniform draw decides the outcome in both, so her trials
# are correlated. The arms are randomised.

.CMP_DEATH <- list(c = -4.3, A = 0.4, L0 = 0.4, L1 = 0.3)
.CMP_LEVELS <- list(
  p_G = 0.4,
  a0_c = -0.3,
  a0_L0 = 0.6,
  a0_G = 0.3,
  sw_c = -3.0,
  sw_L0 = 0.4,
  sw_G = 0.3,
  Y_c = -3.5,
  Y_A = -0.7,
  Y_AG = 0.5,
  Y_L0 = 0.4,
  Y_G = 0.4,
  loss = 0.06
)

# The rows of `d` where `keep` is TRUE. The index is made outside `[`, because a
# name inside `[.data.table` can be a column of the table.
.cmp_rows <- function(d, keep) {
  .tte_rows <- which(keep)
  return(d[.tte_rows])
}

.cmp_base <- function(scenario) {
  return(sub(" .*$", "", scenario))
}
.cmp_has_death <- function(scenario) {
  return(grepl("+ death", scenario, fixed = TRUE))
}
.cmp_covariates <- function(scenario) {
  if (scenario == "two levels") {
    return(c("L0", "G"))
  }
  return(if (.cmp_base(scenario) == "s4") c("L0", "L1") else "L0")
}

# --- 1. Simulation ------------------------------------------------------------

# One row per person and week, until the outcome, the death, the loss or week 20.
# `A_t` is the treatment, `arm` the assigned arm, `Y_t` the outcome and `D_t` the
# death. A last row before week 20 without either event is a loss after that week.
cmp_simulate <- function(scenario, N, seed) {
  if (scenario == "two levels") {
    d <- .cmp_simulate_levels(N, seed)
  } else {
    d <- scen_simulate(
      .cmp_base(scenario),
      N = N,
      seed = seed,
      loss = !grepl("no loss", scenario, fixed = TRUE)
    )
  }
  if (!"arm" %in% names(d)) {
    start <- .cmp_rows(d, d$period == 0L)
    data.table::set(d, j = "arm", value = start$A_t[match(d$id, start$id)])
  }
  died <- integer(nrow(d))
  if (.cmp_has_death(scenario)) {
    set.seed(seed + 777L)
    lp <- .CMP_DEATH$c + .CMP_DEATH$A * d$A_t + .CMP_DEATH$L0 * d$L0
    if (.cmp_base(scenario) == "s4") {
      lp <- lp + .CMP_DEATH$L1 * d$L1
    }
    died <- stats::rbinom(nrow(d), 1L, stats::plogis(lp))
    died[d$Y_t == 1L] <- 0L
  }
  data.table::set(d, j = "D_t", value = as.integer(died))
  # The first row of each person with either event is the last one.
  stopped <- d$Y_t == 1L | d$D_t == 1L
  before <- cumsum(stopped) - stopped
  first <- match(d$id, d$id)
  return(.cmp_rows(d, before == before[first]))
}

.cmp_simulate_levels <- function(N, seed) {
  p <- .CMP_LEVELS
  set.seed(seed)
  L0 <- stats::rnorm(N)
  G <- stats::rbinom(N, 1L, p$p_G)
  lost_at <- stats::rgeom(N, p$loss)
  previous <- integer(N)
  out <- vector("list", .SCEN_T)
  for (week in seq_len(.SCEN_T) - 1L) {
    lp <- if (week == 0L) {
      p$a0_c + p$a0_L0 * L0 + p$a0_G * G
    } else {
      p$sw_c + p$sw_L0 * L0 + p$sw_G * G + .SCEN_PERSIST * previous
    }
    A <- stats::rbinom(N, 1L, stats::plogis(lp))
    Y <- stats::rbinom(
      N,
      1L,
      stats::plogis(
        p$Y_c + (p$Y_A + p$Y_AG * G) * A + p$Y_L0 * L0 + p$Y_G * G
      )
    )
    out[[week + 1L]] <- data.table::data.table(
      id = seq_len(N),
      period = week,
      L0 = L0,
      G = G,
      A_t = A,
      Y_t = Y
    )
    previous <- A
  }
  d <- data.table::rbindlist(out)
  data.table::setorderv(d, c("id", "period"))
  return(.cmp_rows(d, d$period <= lost_at[d$id]))
}

# --- 2. Exact truths ----------------------------------------------------------

# The probabilities at each point of a quadrature grid over the covariates.
# `level` is the value of G in the scenario "two levels".
.cmp_grid <- function(scenario, level = NULL) {
  if (scenario == "two levels") {
    p <- .CMP_LEVELS
    x <- seq(-8, 8, length.out = 4001L)
    lp <- p$Y_c + p$Y_L0 * x + p$Y_G * level
    s <- p$sw_c + p$sw_L0 * x + p$sw_G * level
    return(list(
      wq = stats::dnorm(x) / sum(stats::dnorm(x)),
      p_a0 = function(a) rep(a, length(x)),
      s0 = stats::plogis(s),
      s1 = stats::plogis(s + .SCEN_PERSIST),
      h0 = stats::plogis(lp),
      h1 = stats::plogis(lp + p$Y_A + p$Y_AG * level),
      q0 = 0,
      q1 = 0
    ))
  }
  base <- .cmp_base(scenario)
  g <- scen_grid_exact(base)
  g$q0 <- g$q1 <- 0
  if (.cmp_has_death(scenario)) {
    if (base == "s4") {
      x <- seq(-8, 8, length.out = 401L)
      lp <- .CMP_DEATH$L0 *
        rep(x, times = 401L) +
        .CMP_DEATH$L1 * rep(x, each = 401L)
    } else {
      lp <- .CMP_DEATH$L0 * seq(-8, 8, length.out = 4001L)
    }
    # The outcome is drawn first, so only a week without it can hold the death.
    g$q0 <- (1 - g$h0) * stats::plogis(.CMP_DEATH$c + lp)
    g$q1 <- (1 - g$h1) * stats::plogis(.CMP_DEATH$c + .CMP_DEATH$A + lp)
  }
  return(g)
}

# The exact risks of the outcome and of death without it, by week: the forward
# recursion of scen_truth_risk_exact() with a second way out. Per-protocol fixes
# the treatment. Intention-to-treat fixes the assigned arm, or with
# `start = "received"` the treatment of week 0, and leaves the later switching.
# `seq*` is the value of the formula of SEQTaRget, h (1 - q) prod((1 - h)(1 - q)),
# with the hazards of the same grid point.
cmp_truth <- function(
  scenario,
  estimand,
  start = c("assigned", "received"),
  level = NULL
) {
  start <- match.arg(start)
  g <- .cmp_grid(scenario, level)
  one_arm <- function(a) {
    fixed <- estimand == "pp" || start == "received"
    v1 <- if (fixed) rep(a, length(g$wq)) else g$p_a0(a)
    v0 <- 1 - v1
    alive_seq <- rep(1, length(g$wq))
    risk <- death <- risk_seq <- numeric(.SCEN_T)
    for (week in seq_len(.SCEN_T)) {
      if (week > 1L && estimand == "itt") {
        on <- v0 * g$s0 + v1 * g$s1
        v0 <- v0 * (1 - g$s0) + v1 * (1 - g$s1)
        v1 <- on
      }
      event <- v0 * g$h0 + v1 * g$h1
      dead <- v0 * g$q0 + v1 * g$q1
      h <- event / (v0 + v1)
      q <- dead / (v0 + v1)
      risk[week] <- sum(g$wq * event)
      death[week] <- sum(g$wq * dead)
      risk_seq[week] <- sum(g$wq * alive_seq * h * (1 - q))
      alive_seq <- alive_seq * (1 - h) * (1 - q)
      v0 <- v0 * (1 - g$h0 - g$q0)
      v1 <- v1 * (1 - g$h1 - g$q1)
    }
    return(list(cumsum(risk), cumsum(death), cumsum(risk_seq)))
  }
  r0 <- one_arm(0)
  r1 <- one_arm(1)
  return(data.table::data.table(
    h = seq_len(.SCEN_T),
    risk0 = r0[[1L]],
    risk1 = r1[[1L]],
    death0 = r0[[2L]],
    death1 = r1[[2L]],
    seq0 = r0[[3L]],
    seq1 = r1[[3L]]
  ))
}

# The row of the last week of cmp_truth().
.cmp_at_end <- function(x) {
  return(.cmp_rows(x, x$h == .SCEN_T))
}

# The quantities of the validation table from two risks and two risks of death.
.cmp_quantities <- function(
  risk0,
  risk1,
  death0 = NA_real_,
  death1 = NA_real_
) {
  return(c(
    rd_h20 = risk1 - risk0,
    log_rr_h20 = log(risk1 / risk0),
    rd_death_h20 = death1 - death0,
    risk_comparator_h20 = risk0,
    risk_intervention_h20 = risk1
  ))
}

# The same risks from a simulation of `N` persons in each arm, without loss. It
# draws every treatment, outcome and death, and it shares no code with the
# recursion apart from the parameters.
cmp_truth_simulated <- function(scenario, estimand, N = 2e6, seed = 555L) {
  set.seed(seed)
  base <- .cmp_base(scenario)
  four <- base == "s4"
  p <- scen_cfg(base)
  one_arm <- function(a) {
    L0 <- stats::rnorm(N)
    L1 <- if (four) stats::rnorm(N) else 0
    draw <- function(lp) stats::runif(N) < stats::plogis(lp)
    alive <- rep(TRUE, N)
    risk <- death <- numeric(.SCEN_T)
    on <- rep(a == 1, N)
    for (week in seq_len(.SCEN_T)) {
      if (estimand == "itt" && week == 1L && four) {
        on <- draw(p$tz_c + p$tz_arm * a + p$tz_L0 * L0)
      } else if (estimand == "itt" && week > 1L) {
        on <- draw(
          if (four) {
            p$sw_c + p$sw_L0 * L0 + p$sw_persist * on
          } else {
            -3 + p$sw_L0 * L0 + .SCEN_PERSIST * on
          }
        )
      }
      x <- if (four) p$Y_L0 * L0 + p$Y_L1 * L1 else p$L0_Y * L0
      event <- alive & draw(-3.5 + .SCEN_LOR * on + x)
      dead <- alive &
        !event &
        draw(
          .CMP_DEATH$c +
            .CMP_DEATH$A * on +
            .CMP_DEATH$L0 * L0 +
            .CMP_DEATH$L1 * L1
        )
      alive <- alive & !event & !dead
      risk[week] <- sum(event)
      death[week] <- sum(dead)
    }
    return(list(sum(risk) / N, sum(death) / N))
  }
  r0 <- one_arm(0)
  r1 <- one_arm(1)
  exact <- .cmp_at_end(cmp_truth(scenario, estimand))
  simulated <- c(r0[[1L]], r1[[1L]], r0[[2L]], r1[[2L]])
  return(data.table::data.table(
    scenario = scenario,
    estimand = estimand,
    quantity = c("risk0", "risk1", "death0", "death1"),
    exact = c(exact$risk0, exact$risk1, exact$death0, exact$death1),
    simulated = simulated,
    se = sqrt(simulated * (1 - simulated) / N),
    n = N
  ))
}

# --- 3. swereg ----------------------------------------------------------------

cmp_panel <- function(d, scenario) {
  out <- data.table::data.table(
    enrollment_person_trial_id = d$id,
    tstart = d$period,
    tstop = d$period + 1L,
    treatment_baseline = d$arm == 1L,
    time_treatment = d$A_t == 1L,
    event = d$Y_t,
    dead = d$D_t,
    person_weeks = 1L
  )
  for (nm in .cmp_covariates(scenario)) {
    data.table::set(out, j = paste0("baseline_", nm), value = d[[nm]])
  }
  return(out)
}

# The enrollment of a panel, ready for the estimates.
.cmp_enrollment <- function(
  panel,
  confounders,
  estimand,
  follow_up,
  person = "enrollment_person_trial_id",
  death_var = NULL,
  last_week = NULL
) {
  trial <- TTEEnrollment$new(
    panel,
    TTEDesign$new(
      id_var = "enrollment_person_trial_id",
      person_id_var = person,
      treatment_var = "treatment_baseline",
      time_treatment_var = "time_treatment",
      outcome_vars = "event",
      confounder_vars = confounders,
      follow_up_time = as.integer(follow_up),
      death_var = death_var,
      admin_censor_isoyearweek = last_week
    ),
    own_data = TRUE
  )
  trial$s2_ipw()
  trial$s3_truncate_weights()
  trial$s4_prepare_for_analysis(
    outcome = "event",
    follow_up = as.integer(follow_up),
    estimand = estimand
  )
  return(trial)
}

cmp_prepare <- function(d, scenario, estimand) {
  return(.cmp_enrollment(
    cmp_panel(d, scenario),
    paste0("baseline_", .cmp_covariates(scenario)),
    estimand,
    .SCEN_T,
    death_var = if (.cmp_has_death(scenario)) "dead"
  ))
}

# The slope of `y` on `x` within the cells of `cell`.
.cmp_slope <- function(y, x, cell) {
  cell <- match(cell, unique(cell))
  size <- tabulate(cell)
  centre <- function(v) v - (as.vector(rowsum(v, cell)) / size)[cell]
  y <- centre(y)
  x <- centre(x)
  return(sum(x * y) / sum(x * x))
}

# The slopes of the log weights of swereg on the log of the true weights.
cmp_slopes_swereg <- function(trial, scenario, estimand) {
  x <- trial$data
  arm <- x$treatment_baseline
  if (estimand == "itt") {
    start <- .cmp_rows(x, x$tstart == 0L)
    p <- scen_cfg(.cmp_base(scenario))
    c0 <- if (is.null(p$a0_c)) -0.3 else p$a0_c
    ps <- stats::plogis(c0 + p$a0_L0 * start$baseline_L0)
    on <- start$treatment_baseline
    true <- ifelse(on, 1 / ps, 1 / (1 - ps))
    return(c(slope_ipw = .cmp_slope(log(start$ipw), log(true), on)))
  }
  true <- scen_oracle_weights_s4(x)
  cell <- paste(arm, x$tstart)
  return(c(
    slope_loss = .cmp_slope(log(x$ipcw_pp_loss), log(true$w_loss), cell),
    slope_deviation = .cmp_slope(
      log(x$ipcw_pp_deviation),
      log(true$w_deviation),
      cell
    )
  ))
}

# The estimates at week 20 for each weight, with the bounds of the intervals.
cmp_estimates_swereg <- function(trial, estimand, n_boot = 1L, seed = 1L) {
  out <- lapply(c("untruncated", "truncated"), function(w) {
    rd <- trial$risk_difference(
      .VAL_WEIGHTS[[estimand]][[w]],
      n_boot = n_boot,
      seed = seed
    )
    r <- .cmp_rows(rd, rd$tstop == .SCEN_T)
    q <- .cmp_quantities(
      r$risk_comparator,
      r$risk_intervention,
      r$risk_death_comparator,
      r$risk_death_intervention
    )
    lo <- hi <- q * NA
    lo[1:3] <- c(r$rd_lo, log(r$rr_lo), r$rd_death_lo)
    hi[1:3] <- c(r$rd_hi, log(r$rr_hi), r$rd_death_hi)
    return(data.table::data.table(
      package = "swereg",
      weight = w,
      quantity = names(q),
      estimate = unname(q),
      lo = unname(lo),
      hi = unname(hi)
    ))
  })
  return(data.table::rbindlist(out))
}

# --- 4. One result of a program -----------------------------------------------

.cmp_result <- function(package, q, lo = NA_real_, hi = NA_real_) {
  return(data.table::data.table(
    package = package,
    weight = "untruncated",
    quantity = names(q),
    estimate = unname(q),
    lo = unname(lo),
    hi = unname(hi)
  ))
}

# --- 5. Keogh 2023 ------------------------------------------------------------

# Section 6.1 and Table 2 of Keogh et al. 2023, scenario 1. `n` is that of the
# text. The code of the authors has U with a standard deviation of 0.1 and 1,000
# people in each data set.
.KEOGH <- list(
  n = 5000L,
  visits = 5L,
  sd_U = 0.1,
  delta_L = 0.8,
  delta_A = -1,
  delta_T = 0.1,
  gamma_0 = -1,
  gamma_L = 0.5,
  alpha_0 = 0.2,
  alpha_A = -0.04,
  alpha_L = 0.015,
  alpha_U = 0.015
)

# Table 3, sequential trials, scenario 1: the mean estimates, and the bias times
# 100. The heading of the table says 10^4, and only 100 fits its Monte Carlo
# errors, which are the empirical standard deviations divided by sqrt(1000).
.KEOGH_TABLE <- data.frame(
  h = 1:5,
  s1 = c(0.853, 0.736, 0.641, 0.563, 0.496),
  s1_bias = c(0.068, 0.010, -0.068, -0.086, -0.037) / 100,
  s0 = c(0.819, 0.669, 0.544, 0.442, 0.359),
  s0_bias = c(-0.043, -0.085, -0.202, -0.191, -0.076) / 100
)

.keogh_hazard <- function(A, L, U) {
  k <- .KEOGH
  return(pmax(0, k$alpha_0 + k$alpha_A * A + k$alpha_L * L + k$alpha_U * U))
}
.keogh_next_L <- function(L, A, visit, U) {
  k <- .KEOGH
  return(stats::rnorm(
    length(L),
    k$delta_L * L + k$delta_A * A + k$delta_T * visit + U,
    1
  ))
}

# One row per person and visit under follow-up.
keogh_simulate <- function(seed, n = .KEOGH$n) {
  k <- .KEOGH
  set.seed(seed)
  U <- stats::rnorm(n, 0, k$sd_U)
  L <- stats::rnorm(n, U, 1)
  A <- integer(n)
  alive <- rep(TRUE, n)
  out <- vector("list", k$visits)
  for (visit in seq_len(k$visits) - 1L) {
    if (visit > 0L) {
      L <- .keogh_next_L(L, A, visit, U)
    }
    before <- A
    A <- ifelse(
      A == 1L,
      1L,
      stats::rbinom(n, 1L, stats::plogis(k$gamma_0 + k$gamma_L * L))
    )
    Y <- as.integer(stats::runif(n) < 1 - exp(-.keogh_hazard(A, L, U)))
    out[[visit + 1L]] <- .cmp_rows(
      data.table::data.table(
        id = seq_len(n),
        time = visit,
        L = L,
        A = A,
        Y = Y,
        eligible = as.integer(before == 0L)
      ),
      alive
    )
    alive <- alive & Y == 0L
  }
  out <- data.table::rbindlist(out)
  data.table::setorderv(out, c("id", "time"))
  return(out)
}

# The nested trials: a trial starts at each eligible visit, and its rows go on to
# the end of the record or to `width` intervals.
.cmp_nested <- function(x, columns, width = Inf) {
  n_left <- rev(sequence(rev(rle(x$id)$lengths)))
  start <- which(x$eligible == 1L)
  size <- pmin(n_left[start], width)
  first <- rep(start, size)
  step <- sequence(size) - 1L
  row <- first + step
  out <- data.table::data.table(
    pt = rep(seq_along(start), size),
    id = x$id[row],
    trial = x$time[first],
    time = step,
    own_row = row,
    next_row = ifelse(n_left[row] > 1L, row + 1L, row),
    A = x$A[first],
    A_t = x$A[row],
    Y = x$Y[row]
  )
  for (nm in columns) {
    data.table::set(out, j = nm, value = x[[nm]][row])
    data.table::set(out, j = paste0(nm, "_start"), value = x[[nm]][first])
  }
  data.table::setattr(out, "visits", x)
  return(out)
}

# The enrollment of nested trials, with the rows of swereg. The confounder of a
# visit is measured before the treatment decision of that visit. So a visit takes
# .CMP_VISIT_WEEKS = 2 weeks: the first holds the confounder of the visit, and the
# second that of the next visit, or her own when there is none. A decision, an
# outcome and a loss fall at the end of the second week. `.tte_collapse_weeks()`
# cuts the rows, as `enroll()` does.
#
# A decision cannot fall inside a visit. The confounder `conf_due` marks the week
# before a decision, so that the deviation model knows it. A follow-up time of `h`
# visits is `h * .CMP_VISIT_WEEKS` weeks. The study ends with the visit
# `last_time`, so a late trial ends there by plan, and that end is not a loss.
.CMP_VISIT_WEEKS <- 2L
cmp_nested_trial <- function(long, columns, estimand, follow_up, last_time) {
  width <- .CMP_VISIT_WEEKS
  # An even week index opens a period of two weeks.
  origin <- 6240L
  conf <- paste0("conf_", columns)
  n <- nrow(long)
  row <- rep(seq_len(n), each = width)
  second <- rep(c(FALSE, TRUE), times = n)
  # The next visit of the same person-trial. The last visit of a trial that ends
  # by its follow-up time reads the next visit of the person.
  after <- ifelse(second, long$next_row[row], long$own_row[row])
  source <- attr(long, "visits")
  weeks <- data.table::data.table(
    pt = long$pt[row],
    period_id = origin %/% width + long$trial[row] + long$time[row],
    isoyearweek = cstime::dates_by_isoyearweek$isoyearweek[
      origin +
        width * (long$trial[row] + long$time[row]) +
        second +
        1L
    ],
    enrollment_period_id = long$trial[row],
    person = long$id[row],
    treatment_baseline = long$A[row] == 1L,
    time_treatment = long$A_t[row] == 1L,
    event = as.integer(second) * long$Y[row],
    conf_due = second
  )
  for (nm in columns) {
    data.table::set(
      weeks,
      j = paste0("conf_", nm),
      value = source[[nm]][after]
    )
  }
  data.table::setkeyv(weeks, c("pt", "period_id", "isoyearweek"))
  keep <- setdiff(names(weeks), c("pt", "period_id", "event"))
  rows <- swereg:::.tte_collapse_weeks(
    weeks,
    swereg:::.tte_weekly_carry(weeks, "pt", c(conf, "conf_due")),
    "pt",
    c(
      stats::setNames(
        lapply(keep, function(v) {
          return(substitute(data.table::first(x), list(x = as.name(v))))
        }),
        keep
      ),
      list(event = quote(max(event)))
    ),
    width
  )$rows
  visit <- rows$period_id - origin %/% width - rows$enrollment_period_id
  panel <- data.table::data.table(
    enrollment_person_trial_id = rows$.tte_person_id,
    tstart = as.integer(width * visit + rows$.tte_wk_from),
    tstop = as.integer(width * visit + rows$.tte_wk_to),
    person_weeks = rows$.tte_wk_to - rows$.tte_wk_from
  )
  for (nm in c(keep, "event")) {
    data.table::set(panel, j = nm, value = rows[[nm]])
  }
  # The treatment model reads the first visit of the trial.
  first <- match(panel$enrollment_person_trial_id, long$pt)
  for (nm in columns) {
    data.table::set(
      panel,
      j = swereg:::.tte_entry_col(paste0("conf_", nm)),
      value = long[[paste0(nm, "_start")]][first]
    )
  }
  data.table::set(
    panel,
    j = swereg:::.tte_entry_col("conf_due"),
    value = FALSE
  )
  trial <- .cmp_enrollment(
    panel,
    c(conf, "conf_due"),
    estimand,
    follow_up * width,
    person = "person",
    last_week = cstime::dates_by_isoyearweek$isoyearweek[
      origin + width * (last_time + 1L)
    ]
  )
  return(trial)
}

.keogh_quantities <- function(risk0, risk1) {
  return(c(rd_h5 = risk1 - risk0, log_rr_h5 = log(risk1 / risk0)))
}

# The truths of the Keogh simulation from the paths of `n` persons in each of
# `batches` batches. The survival of a path is exact, so no event is drawn. The
# standard error is that of the means of the batches. Three populations:
#   first     everybody at the first visit: the paper, and TrialEmulation with
#             those people as `newdata`
#   enrolled  every enrolled person-trial, each followed for 5 intervals:
#             SEQTaRget
#   pooled    every enrolled person-trial while its trial runs, so late trials
#             add to the early intervals only: swereg and TTE
keogh_truth <- function(n = 1e5, batches = 20L, seed = 431L) {
  k <- .KEOGH
  set.seed(seed)
  one_batch <- function(b) {
    U <- stats::rnorm(n, 0, k$sd_U)
    L <- stats::rnorm(n, U, 1)
    A <- numeric(n)
    natural <- rep(1, n) # the survival of the natural course up to the visit
    alive <- lapply(1:2, function(i) matrix(0, k$visits, k$visits + 1L))
    for (visit in seq_len(k$visits) - 1L) {
      if (visit > 0L) {
        L <- .keogh_next_L(L, A, visit, U)
      }
      w <- natural * (A == 0)
      for (arm in 0:1) {
        now <- L
        s <- w
        alive[[arm + 1L]][visit + 1L, 1L] <- sum(s)
        for (j in seq_len(k$visits)) {
          if (j > 1L) {
            now <- .keogh_next_L(now, arm, visit + j - 1L, U)
          }
          s <- s * exp(-.keogh_hazard(arm, now, U))
          alive[[arm + 1L]][visit + 1L, j + 1L] <- sum(s)
        }
      }
      started <- stats::runif(n) < stats::plogis(k$gamma_0 + k$gamma_L * L)
      A <- ifelse(A == 1 | started, 1, 0)
      natural <- natural * exp(-.keogh_hazard(A, L, U))
    }
    survival <- function(m) {
      runs <- outer(seq_len(k$visits), seq_len(k$visits), function(v, j) {
        return(v + j <= k$visits + 1L)
      })
      share <- vapply(
        seq_len(k$visits),
        function(j) sum(m[runs[, j], j + 1L]) / sum(m[runs[, j], j]),
        numeric(1)
      )
      return(list(
        first = m[1L, -1L] / m[1L, 1L],
        enrolled = colSums(m)[-1L] / sum(m[, 1L]),
        pooled = cumprod(share)
      ))
    }
    s0 <- survival(alive[[1L]])
    s1 <- survival(alive[[2L]])
    return(data.table::rbindlist(lapply(names(s0), function(nm) {
      h <- seq_len(k$visits)
      q <- .keogh_quantities(1 - s0[[nm]][k$visits], 1 - s1[[nm]][k$visits])
      return(data.table::data.table(
        population = nm,
        quantity = c(
          names(q),
          paste0("survival_treated_h", h),
          paste0("survival_untreated_h", h)
        ),
        value = c(unname(q), s1[[nm]], s0[[nm]])
      ))
    })))
  }
  x <- data.table::rbindlist(lapply(seq_len(batches), one_batch))
  out <- x[,
    list(truth = mean(value), truth_se = stats::sd(value) / sqrt(.N)),
    by = c("population", "quantity")
  ]
  data.table::set(out, j = "n", value = n * batches)
  return(out[])
}
.KEOGH_POPULATION <- c(
  "swereg" = "pooled",
  "TTE" = "pooled",
  "TrialEmulation" = "first",
  "SEQTaRget" = "enrolled"
)

# --- 6. Replicates ------------------------------------------------------------

.CMP_N <- 20000L
.CMP_N_INTERVAL <- 5000L

.cmp_one_thread <- function(expr) {
  threads <- data.table::setDTthreads(1L)
  on.exit(data.table::setDTthreads(threads), add = TRUE)
  return(expr)
}

.cmp_label <- function(x, scenario, seed, estimand = NULL) {
  data.table::set(x, j = "scenario", value = scenario)
  data.table::set(x, j = "seed", value = as.integer(seed))
  if (!is.null(estimand)) {
    data.table::set(x, j = "estimand", value = estimand)
  }
  return(x)
}

cmp_levels_truth <- function(estimand) {
  rd <- vapply(
    0:1,
    function(g) {
      r <- .cmp_at_end(cmp_truth("two levels", estimand, level = g))
      return(r$risk1 - r$risk0)
    },
    numeric(1)
  )
  return(c(rd_level0 = rd[1L], rd_level1 = rd[2L], rd_diff = rd[2L] - rd[1L]))
}

# Two trials for each of `n` women, with the same RD in both levels. `risk` holds
# the risk of the comparator and of the intervention arm in the levels 0 and 1.
.CMP_EQUAL <- list(
  "equal RDs, common events" = list(
    n = 2000L,
    risk = rbind(c(0.30, 0.25), c(0.20, 0.15))
  ),
  # About 1,000 person-trials in each arm and level, and 5 expected events in each
  # under equal risks: the number of the examples of the minimum-events rule.
  "equal RDs, events at the threshold" = list(
    n = 2000L,
    risk = rbind(c(0.006, 0.004), c(0.006, 0.004))
  )
)
.CMP_MIN_EVENTS <- 5

cmp_equal_replicate <- function(scenario, seed, n_boot = 500L) {
  cfg <- .CMP_EQUAL[[scenario]]
  return(.cmp_one_thread({
    set.seed(seed)
    n <- cfg$n
    u <- rep(stats::runif(n), 2L)
    first <- stats::rbinom(n, 1L, 0.5)
    second <- abs(first - stats::rbinom(n, 1L, 0.3))
    level <- c(first, second)
    arm <- stats::rbinom(2L * n, 1L, 0.5)
    risk <- cfg$risk[cbind(level + 1L, arm + 1L)]
    event <- as.integer(u < risk)
    # The place of the draw below the risk gives a uniform week of the event.
    stop <- ifelse(event == 1L, ceiling(52 * u / risk), 52)
    panel <- data.table::data.table(
      enrollment_person_trial_id = seq_len(2L * n),
      person = rep(seq_len(n), 2L),
      enrollment_period_id = rep(1:2, each = n),
      tstart = 0L,
      tstop = as.integer(pmax(1, stop)),
      treatment_baseline = arm == 1L,
      time_treatment = arm == 1L,
      event = event,
      person_weeks = as.integer(pmax(1, stop)),
      level = as.character(level)
    )
    trial <- .cmp_enrollment(panel, "level", "itt", 52L, person = "person")
    r <- trial$rd_by_subgroup("ipw", "level", n_boot = n_boot, seed = seed)
    passes <- vapply(
      c("0", "1"),
      function(k) {
        windows <- swereg:::.tte_horizon_windows(
          .cmp_rows(trial$data, trial$data$level == k),
          "ipw",
          52,
          list(min_expected_events = .CMP_MIN_EVENTS),
          "treatment_baseline"
        )
        return(all(windows$pass))
      },
      logical(1)
    )
    data.table::data.table(
      scenario = scenario,
      seed = as.integer(seed),
      p_value = r$em_pvalue[1L],
      status = r$em_status[1L],
      rd_diff = r$rd_diff[2L],
      passes_rule = all(passes)
    )
  }))
}

# --- 7. The tables -----------------------------------------------------------

# The replicates of each step, and their first seeds. No other run used these
# seeds before the evidence was generated.
.CMP_REPLICATES <- list(
  rd = 100L,
  levels = 100L,
  keogh = 1000L,
  interval = 500L,
  equal = 2000L
)
.CMP_SEEDS <- list(
  one = 20000L,
  rd = 21000L,
  levels = 31000L,
  keogh = 41000L,
  interval = 51000L,
  equal = 61000L
)
.CMP_SCENARIOS <- c(
  paste0("s", 1:4),
  paste0("s", 1:4, " + death"),
  "s2 + death, no loss"
)

# The value that the intention-to-treat estimate of swereg goes to when loss
# depends on a covariate of the outcome: the recursion on hazards that weigh each
# person by her probability of not being lost. swereg has no weight for loss
# there.
cmp_limit_itt <- function(scenario, horizons = NULL) {
  g <- .cmp_grid(scenario)
  one_arm <- function(a) {
    v1 <- g$p_a0(a)
    v0 <- 1 - v1
    alive <- 1
    risk <- death <- 0
    curve <- numeric(.SCEN_T)
    for (week in seq_len(.SCEN_T)) {
      if (week > 1L) {
        on <- v0 * g$s0 + v1 * g$s1
        v0 <- v0 * (1 - g$s0) + v1 * (1 - g$s1)
        v1 <- on
      }
      w <- g$wq * (1 - g$hl)^(week - 1L)
      at_risk <- sum(w * (v0 + v1))
      h <- sum(w * (v0 * g$h0 + v1 * g$h1)) / at_risk
      q <- sum(w * (v0 * g$q0 + v1 * g$q1)) / at_risk
      risk <- risk + alive * h
      death <- death + alive * q
      curve[week] <- risk
      alive <- alive * (1 - h - q)
      v0 <- v0 * (1 - g$h0 - g$q0)
      v1 <- v1 * (1 - g$h1 - g$q1)
    }
    if (!is.null(horizons)) {
      return(curve[horizons])
    }
    return(c(risk, death))
  }
  r0 <- one_arm(0)
  r1 <- one_arm(1)
  if (!is.null(horizons)) {
    return(r1 - r0)
  }
  return(.cmp_quantities(r0[1L], r1[1L], r0[2L], r1[2L]))
}

# The truth of each simulated cell for the target of its package, and `limit`,
# the exact value that the program goes to where its formula differs. One row per
# scenario, estimand, quantity and package.
cmp_truth_table <- function(cells, keogh) {
  one <- function(cell) {
    scenario <- cell$scenario
    package <- cell$package
    quantity <- cell$quantity
    out <- list(truth = NA_real_, truth_se = 0, limit = NA_real_)
    if (startsWith(quantity, "slope_")) {
      out$truth <- 1
    } else if (startsWith(scenario, "Keogh")) {
      k <- .cmp_rows(
        keogh,
        keogh$population == .KEOGH_POPULATION[[package]] &
          keogh$quantity == quantity
      )
      out$truth <- k$truth
      out$truth_se <- k$truth_se
    } else if (scenario == "two levels") {
      out$truth <- cmp_levels_truth(cell$estimand)[[sub(
        "^cover_",
        "",
        quantity
      )]]
    } else {
      foreign <- package != "swereg"
      received <- foreign &&
        .cmp_base(scenario) == "s4" &&
        cell$estimand == "itt"
      target <- if (package == "TrialEmulation") {
        .cmp_base(scenario)
      } else {
        scenario
      }
      x <- .cmp_at_end(cmp_truth(
        target,
        cell$estimand,
        start = if (received) "received" else "assigned"
      ))
      name <- c(
        cover_rd = "rd_h20",
        cover_rr = "log_rr_h20",
        cover_rd_death = "rd_death_h20"
      )
      name <- if (quantity %in% names(name)) name[[quantity]] else quantity
      out$truth <- .cmp_quantities(x$risk0, x$risk1, x$death0, x$death1)[[name]]
      if (package == "SEQTaRget" && .cmp_has_death(scenario)) {
        out$limit <- .cmp_quantities(x$seq0, x$seq1)[[name]]
      }
      if (
        !foreign &&
          cell$estimand == "itt" &&
          .cmp_base(scenario) %in% c("s3", "s4")
      ) {
        out$limit <- cmp_limit_itt(scenario)[[name]]
      }
    }
    return(data.table::as.data.table(out))
  }
  rows <- lapply(split(cells, seq_len(nrow(cells))), one)
  return(cbind(
    cells[, c("scenario", "estimand", "quantity", "package"), with = FALSE],
    data.table::rbindlist(rows)
  ))
}

# The mean, its standard error and the count of the replicates of each quantity.
.cmp_means <- function(reps) {
  return(reps[,
    list(
      mean = mean(estimate),
      se = stats::sd(estimate) / sqrt(.N),
      R = .N
    ),
    by = c("scenario", "estimand", "quantity", "package", "weight")
  ])
}

# The cell of each row, as text.
.cmp_key <- function(x) {
  return(paste(x$scenario, x$estimand, x$quantity, x$package, sep = " | "))
}

# The share of the intervals that hold the truth. An interval that is missing
# holds nothing.
.cmp_shares <- function(interval_reps, truth) {
  x <- data.table::copy(interval_reps)
  data.table::set(
    x,
    j = "truth",
    value = truth$truth[match(.cmp_key(x), .cmp_key(truth))]
  )
  stopifnot(!anyNA(x$truth))
  held <- x$lo <= x$truth & x$truth <= x$hi
  data.table::set(x, j = "estimate", value = as.numeric(held %in% TRUE))
  return(x)
}

.cmp_verdict <- function(rule, difference, estimate, truth, se, limit) {
  if (rule %in% c("report", "cannot")) {
    return(if (rule == "report") "reported" else "not possible")
  }
  ok <- switch(
    rule,
    "equal_1e-6" = ,
    "equal_1e-8" = difference <= limit,
    "truth_3se" = abs(estimate - truth) <= limit * se,
    "paper" = abs(estimate - truth) <= limit * se + 0.0005
  )
  return(if (ok) "agrees" else "disagrees")
}

# The table of all cells: the declaration, the numbers, the rule and the verdict.
# `reps` holds one row per replicate, estimate and package. `single` holds the
# cells of one data set.
cmp_table <- function(cells, rules, reps, truth, single, versions) {
  means <- .cmp_means(reps)
  find <- function(cell, package, weight) {
    i <- which(
      means$scenario == cell$scenario &
        means$estimand == cell$estimand &
        means$quantity == cell$quantity &
        means$package == package &
        means$weight == weight
    )
    stopifnot(length(i) <= 1L)
    if (length(i) == 0L) {
      return(list(mean = NA_real_, se = NA_real_, R = NA_integer_))
    }
    return(lapply(means, `[`, i))
  }
  rows <- lapply(seq_len(nrow(cells)), function(k) {
    cell <- lapply(cells, `[`, k)
    rule_limit <- rules$limit[match(cell$rule, rules$rule)]
    pick <- function(x) {
      i <- which(.cmp_key(x) == .cmp_key(cell))
      stopifnot(length(i) <= 1L)
      return(lapply(x, `[`, i))
    }
    one <- pick(single)
    here <- find(cell, "swereg", "untruncated")
    out <- list(
      truth = NA_real_,
      truth_se = NA_real_,
      swereg = here$mean,
      swereg_se = here$se,
      swereg_truncated = find(cell, "swereg", "truncated")$mean,
      package_estimate = NA_real_,
      package_se = NA_real_,
      difference = NA_real_,
      limit = NA_real_,
      R = NA_integer_
    )
    if (length(one$package) == 1L) {
      for (nm in intersect(names(one), names(out))) {
        out[[nm]] <- one[[nm]]
      }
    } else if (cell$rule != "cannot") {
      theirs <- find(cell, cell$package, "untruncated")
      known <- pick(truth)
      stopifnot(length(known$truth) == 1L, !is.na(theirs$mean))
      out$truth <- known$truth
      out$truth_se <- known$truth_se
      out$limit <- known$limit
      out$package_estimate <- theirs$mean
      out$package_se <- theirs$se
      out$difference <- theirs$mean - known$truth
      out$R <- theirs$R
    }
    out$verdict <- .cmp_verdict(
      cell$rule,
      out$difference,
      out$package_estimate,
      out$truth,
      sqrt(out$package_se^2 + out$truth_se^2),
      rule_limit
    )
    # A cell with a rule has the numbers of the rule.
    stopifnot(length(out$verdict) == 1L, !is.na(out$verdict))
    name <- sub(",.*$", "", cell$package)
    cell$version <- if (name %in% names(versions)) {
      versions[[name]]
    } else {
      NA_character_
    }
    return(data.table::as.data.table(c(cell, out)))
  })
  return(data.table::rbindlist(rows))
}

# The replicates of the intervals, as 0 and 1, and of the test under equal RDs.
cmp_rejection_table <- function(equal_reps) {
  groups <- list(
    "every replicate with a test" = rep(TRUE, nrow(equal_reps)),
    "every level passes the minimum-events rule" = equal_reps$passes_rule
  )
  return(data.table::rbindlist(lapply(unique(equal_reps$scenario), function(s) {
    return(data.table::rbindlist(lapply(names(groups), function(g) {
      x <- .cmp_rows(equal_reps, equal_reps$scenario == s & groups[[g]])
      tested <- .cmp_rows(x, !is.na(x$p_value))
      hits <- sum(tested$p_value < 0.05)
      n <- nrow(tested)
      ci <- if (n > 0L) stats::binom.test(hits, n)$conf.int else c(NA, NA)
      return(data.table::data.table(
        scenario = s,
        replicates = g,
        R = nrow(x),
        withheld = nrow(x) - n,
        rejected = hits,
        rate = hits / n,
        lo = ci[1L],
        hi = ci[2L]
      ))
    })))
  })))
}

# The rows of `x` whose value of `quantity` is a name of `new`, with that name
# changed to the value of `new`.
cmp_rename_quantity <- function(x, new) {
  x <- .cmp_rows(x, x$quantity %in% names(new))
  data.table::set(x, j = "quantity", value = unname(new[x$quantity]))
  return(x)
}

# The shares of the line "intervals": the nominal level as the reference, and the
# exact binomial interval of each share.
cmp_share_bounds <- function(x) {
  x <- data.table::copy(x)
  cover <- startsWith(x$quantity, "cover_")
  nominal <- ifelse(cover, 0.95, x$truth)
  data.table::set(x, j = "truth", value = nominal)
  data.table::set(
    x,
    j = "difference",
    value = ifelse(cover, x$package_estimate - nominal, x$difference)
  )
  for (side in 1:2) {
    value <- rep(NA_real_, nrow(x))
    for (i in which(x$line == "intervals")) {
      hits <- round(x$package_estimate[i] * x$R[i])
      value[i] <- stats::binom.test(hits, x$R[i])$conf.int[side]
    }
    data.table::set(x, j = c("share_lo", "share_hi")[side], value = value)
  }
  return(x)
}
