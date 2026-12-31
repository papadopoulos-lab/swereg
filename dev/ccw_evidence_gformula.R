# Cell H: one trial with a period of one week, analysed by the engine and by the
# parametric g-formula of gfoRmula. Sourced by dev/generate_ccw_evidence.R.
#
# All women are untreated in week -1 and enter in week 0. L is a risk factor that
# changes each week, and A is treatment. In each week from week 1 on: treatment,
# death, outcome, new L. Each depends on L of the week before, and the
# outcome and the new L also on A of the same week. Week 0 has no event. The two
# strategies are never to start, and to start in week 0 and go on for at least 12
# weeks. After that, treatment follows its usual pattern.
#
# Nobody is lost. Loss that depends on L would remove women before their L is
# recorded, and the model of gfoRmula for L would then be slightly wrong.

GF <- list(
  n = 20000L,
  weeks = 24L,
  minimum = 12L,
  horizons = c(12L, 24L),
  first_L = 0.3,
  start = function(L) plogis(-1 + 0.8 * L),
  # The probability of treatment in this week, given treatment in the last week.
  treat = function(A, L) plogis(-3.5 + 6 * A + ifelse(A == 1, -0.9, 0.6) * L),
  death = function(L) plogis(-7 + 0.8 * L),
  outcome = function(L, A) plogis(-5.2 + 1.2 * L - 0.6 * A),
  next_L = function(L, A) plogis(-2.2 + 3.2 * L - 0.5 * A)
)

# With `forced`, all women start in week 0 and go on for that many weeks (0: never).
# The result is then the week of the outcome.
gf_histories <- function(n = GF$n, forced = NULL) {
  hit <- function(p) runif(length(p)) < p
  L <- hit(rep(GF$first_L, n)) + 0
  A <- numeric(n)
  alive <- rep(TRUE, n)
  record <- function(week, before, y, dead) {
    data.table(id = seq_len(n), t = week, L, before, A, y, dead)[alive]
  }
  none <- rep(FALSE, n)
  outcome_week <- rep(Inf, n)
  out <- list(record(-1L, L, none, none))
  for (week in 0:GF$weeks) {
    before <- L
    if (week == 0L) {
      A <- if (is.null(forced)) {
        hit(GF$start(L)) + 0
      } else {
        rep(as.numeric(forced > 0), n)
      }
      out[[length(out) + 1L]] <- record(week, before, none, none)
      next
    }
    A <- hit(GF$treat(A, L)) + 0
    if (!is.null(forced) && (forced == 0 || week < forced)) {
      A <- rep(as.numeric(forced > 0), n)
    }
    dead <- hit(GF$death(L))
    y <- !dead & hit(GF$outcome(L, A))
    outcome_week[alive & y] <- week
    L <- hit(GF$next_L(L, A)) + 0
    out[[length(out) + 1L]] <- record(week, before, y, dead)
    alive <- alive & !y & !dead
  }
  if (!is.null(forced)) {
    return(outcome_week)
  }
  rbindlist(out)
}

# The exact risk in weeks 1 to GF$weeks. minimum = 0 is never.
gf_exact <- function(minimum) {
  # Rows: L 0 and 1. Columns: A 0 and 1.
  mass <- matrix(0, 2, 2)
  mass[, 1 + (minimum > 0)] <- c(1 - GF$first_L, GF$first_L)
  risk <- numeric(GF$weeks)
  for (week in seq_len(GF$weeks)) {
    after <- matrix(0, 2, 2)
    for (L in 0:1) {
      for (A in 0:1) {
        treated <- if (minimum == 0) {
          0
        } else if (week < minimum) {
          1
        } else {
          GF$treat(A, L)
        }
        for (now in 0:1) {
          p <- mass[L + 1, A + 1] * (if (now) treated else 1 - treated)
          p <- p * (1 - GF$death(L))
          risk[week] <- risk[week] + p * GF$outcome(L, now)
          p <- p * (1 - GF$outcome(L, now))
          to <- GF$next_L(L, now)
          after[, now + 1] <- after[, now + 1] + p * c(1 - to, to)
        }
      }
    }
    mass <- after
  }
  cumsum(risk)
}

gf_engine <- function(d) {
  weeks <- cstime::dates_by_isoyearweek$isoyearweek
  first <- which(weeks >= "2010-01")[1]
  d <- d[, list(
    id,
    isoyearweek = weeks[first + t],
    tx = A == 1,
    eligible = t == 0,
    L,
    y,
    dead
  )]
  design <- TTEDesign$new(
    treatment_var = "tx",
    time_treatment_var = "tx",
    eligible_var = "eligible",
    observed_var = list(sentinel = "row_presence"),
    outcome_vars = "y",
    death_var = "dead",
    confounder_vars = "L",
    follow_up_time = GF$weeks,
    period_width = 1L
  )
  enrolled <- suppressMessages(TTEEnrollment$new(
    d,
    design,
    ratio = 1000,
    seed = 1,
    extra_cols = "isoyearweek"
  ))
  enrolled$s2_ipw()
  panel <- .tte_ccw_panel(enrolled, d, "y", GF$minimum)
  weights <- .tte_ccw_weights(panel)$weights
  risks <- .tte_ccw_risks(weights, panel, GF$horizons, 1L, 1L)$risks
  risks[weeks %in% GF$horizons, list(kind, arm, weeks, risk)]
}

# gfoRmula evaluates the interventions by name, so the package MUST be attached. In
# gfoRmula, a row holds L before the treatment of that week. So L of week 1
# is that of week 0. The outcome needs a value in week 0, which is 0 by design.
gf_gformula <- function(d, seed) {
  x <- d[
    t >= 0,
    list(
      id,
      t0 = t,
      L = before,
      A,
      Y = ifelse(dead, NA, as.integer(y)),
      D = as.integer(dead)
    )
  ]
  setorder(x, id, t0)
  fit <- gformula(
    obs_data = x,
    id = "id",
    time_name = "t0",
    time_points = GF$weeks + 1L,
    covnames = c("L", "A"),
    covtypes = c("binary", "binary"),
    histories = c(lagged),
    histvars = list(c("L", "A")),
    covparams = list(
      covmodels = c(
        L ~ lag1_L + lag1_A,
        A ~ lag1_A * L
      )
    ),
    restrictions = list(c("L", "t0 != 1", carry_forward, 1)),
    outcome_name = "Y",
    outcome_type = "survival",
    ymodel = Y ~ L + A,
    yrestrictions = list(c("t0 > 0", 0)),
    compevent_name = "D",
    compevent_model = D ~ L,
    compevent_restrictions = list(c("t0 > 0", 0)),
    intervention1.A = list(static, rep(0, GF$weeks + 1)),
    intervention2.A = list(
      static,
      rep(1, GF$weeks + 1),
      int_times = seq_len(GF$minimum) - 1L
    ),
    int_descript = c("never", "minimum"),
    nsimul = GF$n,
    seed = seed,
    show_progress = FALSE
  )
  fit$result
}
