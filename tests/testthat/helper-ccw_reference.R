# Exact weekly reference for clone-censor-weight, by enumeration. No simulation.
#
# Two versions calculate every cell, and they share only the settings:
#   ccw_paths()   follows each possible path on its own, with the true
#                 probabilities in the weights;
#   ccw_states()  moves expected numbers of women between states, with the
#                 probabilities in the weights estimated from the expected
#                 counts of the observed (natural) process.
#
# Notation. X baseline risk factor, L symptom, g weeks from the start of
# treatment to time zero (1 to w), k follow-up week (0 is the first), e treated
# week (e = 1 is the start week, so e = k + g + 1), m minimum duration.
# S course: 1 first course, 0 off treatment, 2 restarted.
#
# Order within week k: outcome or death, loss, treatment decision for week
# k + 1. The decision uses L and S of week k. Decisions e = 1, ..., m - 1 are
# required in the arm with minimum m.

# Settings ----

# The functions are vectorised. A cell changes only the settings that it needs.
ccw_cell <- function(...) {
  cell <- list(
    w = 4L,
    weeks = 12L,
    p_g = function(X, g) rep(0.25, length(g)),
    p_start = function(X) rep(0.5, length(X)),
    outcome = function(X, g, L, S) rep(0.01, length(X)),
    death = function(L) 0.004 + 0.004 * L,
    stop = function(e, L, X) rep(0, length(X)),
    restart = 0.1,
    stop_again = 0.1,
    loss = function(L, S, X) rep(0, length(X)),
    # The symptom of week k + 1, given L and S of week k.
    next_symptom = function(L, S) rep(0, length(L)),
    start_later = function(L, X) rep(0, length(X)),
    # FALSE: nothing depends on S after the minimum, so ccw_paths() does not
    # split a path there.
    course_matters = FALSE
  )
  utils::modifyList(cell, list(...))
}

ccw_cells <- function() {
  no_death <- function(L) 0 * L
  list(
    everything = ccw_cell(
      weeks = 4L,
      p_g = function(X, g) ifelse(X == 1, g, 5 - g) / 10,
      p_start = function(X) ifelse(X == 1, 0.6, 0.3),
      outcome = function(X, g, L, S) {
        0.01 + 0.03 * X + 0.04 * L + 0.02 * (g == 4) - 0.01 * (S > 0)
      },
      death = function(L) 0.004 + 0.01 * L,
      stop = function(e, L, X) ifelse(e == 5, 0.3, 0.05) + 0.3 * L + 0.1 * X,
      restart = 0.2,
      loss = function(L, S, X) 0.02 + 0.1 * (S == 2) + 0.03 * L,
      next_symptom = function(L, S) ifelse(L == 1, 0.8, 0.1 + 0.1 * (S > 0)),
      start_later = function(L, X) 0.05 + 0.2 * L + 0.05 * X,
      course_matters = TRUE
    ),
    decision_index = ccw_cell(
      p_g = function(X, g) ifelse(g == 4, 0.7, 0.1),
      outcome = function(X, g, L, S) 0.01 + 0.05 * X,
      stop = function(e, L, X) ifelse(e == 5, 0.1 + 0.6 * X, 0.03)
    ),
    symptom = ccw_cell(
      weeks = 1L,
      outcome = function(X, g, L, S) 0.01 + 0.06 * L,
      stop = function(e, L, X) 0.02 + 0.5 * L,
      next_symptom = function(L, S) {
        ifelse(S > 0, ifelse(L == 1, 0.95, 0.12), ifelse(L == 1, 0.1, 0.02))
      }
    ),
    numerator = ccw_cell(
      p_g = function(X, g) ifelse(g == ifelse(X == 1, 1, 4), 0.7, 0.1),
      outcome = function(X, g, L, S) 0.01 + 0.08 * X,
      stop = function(e, L, X) 0.15 + 0.15 * L,
      next_symptom = function(L, S) ifelse(L == 1, 0.8, 0.2)
    ),
    clock = ccw_cell(
      weeks = 4L,
      p_g = function(X, g) ifelse(g %in% c(1, 4), 0.5, 0),
      outcome = function(X, g, L, S) 0.01 + 0.05 * (g == 4),
      stop = function(e, L, X) ifelse(e == 6, 0.6, 0.02)
    ),
    loss = ccw_cell(
      outcome = function(X, g, L, S) ifelse(S > 0, 0.06, 0.01),
      stop = function(e, L, X) ifelse(e >= 5, 0.5, 0),
      restart = 0.4,
      loss = function(L, S, X) ifelse(S == 2, 0.3, 0.02),
      course_matters = TRUE
    ),
    # w = 1 and no stop at e = 1: all decisions come after time zero.
    rows_high = ccw_cell(
      w = 1L,
      p_g = function(X, g) rep(1, length(g)),
      outcome = function(X, g, L, S) ifelse(X == 1, 0.06, 0.01),
      death = no_death,
      stop = function(e, L, X) ifelse(e == 1, 0, ifelse(X == 1, 0.36, 0.05))
    ),
    rows_low = ccw_cell(
      w = 1L,
      p_g = function(X, g) rep(1, length(g)),
      outcome = function(X, g, L, S) ifelse(X == 1, 0.006, 0.002),
      death = no_death,
      stop = function(e, L, X) ifelse(e == 1, 0, ifelse(X == 1, 0.03, 0.01))
    ),
    # Completion at follow-up week c is the minimum m = c + 1.
    trimming = ccw_cell(
      w = 1L,
      p_g = function(X, g) rep(1, length(g)),
      outcome = function(X, g, L, S) 0.01 + 0.05 * X,
      death = no_death,
      stop = function(e, L, X) ifelse(e == 1, 0, ifelse(X == 1, 0.3, 0.03))
    )
  )
}

# Cumulative risk from the weighted hazards of each week.
ccw_risk <- function(at_risk, outcome, death) {
  h <- outcome / at_risk
  surv <- cumprod(1 - h - death / at_risk)
  cumsum(c(1, surv[-length(surv)]) * h)
}

# Version 1: every path on its own ----

# observed = FALSE forces the strategy (the truth). observed = TRUE follows the
# natural process, censors, and weights with the true probabilities.
# m = NULL is the arm never.
ccw_paths <- function(cell, m, observed) {
  acc <- matrix(0, cell$weeks, 3)
  walk <- function(k, X, g, L, S, p, W) {
    if (p == 0) {
      return(invisible())
    }
    if (k >= 0) {
      y <- cell$outcome(X, g, L, S)
      d <- cell$death(L)
      acc[k + 1, ] <<- acc[k + 1, ] + p * W * c(1, y, d)
      p <- p * (1 - y - d)
      if (k == cell$weeks - 1) {
        return(invisible())
      }
      if (observed) {
        lost <- cell$loss(L, S, X)
        p <- p * (1 - lost)
        W <- W / (1 - lost)
      }
    }
    move <- function(S_next, p, W) {
      a <- cell$next_symptom(L, S)
      walk(k + 1, X, g, 0, S_next, p * (1 - a), W)
      walk(k + 1, X, g, 1, S_next, p * a, W)
    }
    if (is.null(m)) {
      z <- if (observed && k >= -1) cell$start_later(L, X) else 0
      move(0, p * (1 - z), W / (1 - z))
    } else if (S == 1) {
      e <- k + g + 1
      z <- cell$stop(e, L, X)
      if (e < m) {
        if (observed) move(1, p * (1 - z), W / (1 - z)) else move(1, p, W)
      } else if (cell$course_matters) {
        move(1, p * (1 - z), W)
        move(0, p * z, W)
      } else {
        move(1, p, W)
      }
    } else if (S == 0) {
      move(2, p * cell$restart, W)
      move(0, p * (1 - cell$restart), W)
    } else {
      move(0, p * cell$stop_again, W)
      move(2, p * (1 - cell$stop_again), W)
    }
  }
  pa <- mean(cell$p_start(0:1))
  for (X in 0:1) {
    a <- cell$p_start(X)
    if (is.null(m)) {
      p <- if (observed) 1 - a else 1
      walk(-cell$w, X, 0, 0, 0, 0.5 * p, if (observed) (1 - pa) / p else 1)
    } else {
      for (g in seq_len(cell$w)) {
        p <- if (observed) a else 1
        W <- if (observed) pa / a else 1
        walk(-g, X, g, 0, 1, 0.5 * cell$p_g(X, g) * p, W)
      }
    }
  }
  ccw_risk(acc[, 1], acc[, 2], acc[, 3])
}

# Version 2: expected numbers of women in each state ----

# Women in their first week: starters in their start week, comparators in the
# first week of the enrollment period.
ccw_arrive <- function(cell, never) {
  d <- data.table::CJ(X = 0:1, g = if (never) 0 else seq_len(cell$w))
  d[, `:=`(k = if (never) -cell$w else -g, L = 0, S = as.numeric(!never))]
  d[, n := 0.5 * (if (never) 1 else cell$p_g(X, g))]
  d[n > 0]
}

# The women of week k in week k + 1. z is the probability that a first course
# ends. A comparator who starts leaves before this step.
ccw_move <- function(d, cell, never) {
  to <- if (never) {
    data.table::copy(d)[, `:=`(S1 = 0, p = 1)]
  } else {
    rbind(
      d[S == 1][, `:=`(S1 = 1, p = 1 - z)],
      d[S == 1][, `:=`(S1 = 0, p = z)],
      d[S == 0][, `:=`(S1 = 2, p = cell$restart)],
      d[S == 0][, `:=`(S1 = 0, p = 1 - cell$restart)],
      d[S == 2][, `:=`(S1 = 0, p = cell$stop_again)],
      d[S == 2][, `:=`(S1 = 2, p = 1 - cell$stop_again)]
    )
  }
  to[, a := cell$next_symptom(L, S)]
  to <- rbind(
    data.table::copy(to)[, `:=`(L1 = 0, n = n * p * (1 - a))],
    data.table::copy(to)[, `:=`(L1 = 1, n = n * p * a)]
  )
  to[n > 0, .(k = k + 1, X, g, L = L1, S = S1, n, W)]
}

# The observed process of uncloned women, one row per state and week. n counts
# the women after the outcome and death, and n_loss those who are lost. n_dec
# counts the treatment decisions, and n_stop the stops (comparators: starts).
ccw_observed <- function(cell, never = FALSE) {
  d <- ccw_arrive(cell, never)[, W := 1]
  retval <- list()
  for (week in seq(-cell$w, cell$weeks - 2)) {
    now <- d[k == week]
    now[, `:=`(e = k + g + 1, ended = S != 1)]
    if (week >= 0) {
      now[, n := n * (1 - cell$outcome(X, g, L, S) - cell$death(L))]
    }
    now[, n_loss := if (week >= 0) n * cell$loss(L, S, X) else 0]
    now[, n_dec := n - n_loss]
    now[,
      z := if (never) {
        if (week >= -1) cell$start_later(L, X) else 0
      } else {
        cell$stop(e, L, X)
      }
    ]
    now[, n_stop := n_dec * z]
    retval[[length(retval) + 1]] <- data.table::copy(now)
    now[, n := if (never) n_dec - n_stop else n_dec]
    to <- ccw_move(now, cell, never)
    d <- rbind(d[k > week, names(to), with = FALSE], to)
    d <- d[, .(n = sum(n), W = 1), by = .(k, X, g, L, S)]
  }
  data.table::rbindlist(retval, use.names = TRUE)
}

# The last follow-up week whose decision has a numerator. The rule of the
# contract is one value for all women, just before the first possible completion.
ccw_freeze <- function(m, w, g) m - w - 1

# The weighted expected counts of one arm: one row per week, state and weight.
# m = NULL is the arm never.
#
# The probabilities in the weights are proportions of the observed process,
# within the columns `stop_by` and `loss_by`. truth = TRUE forces the strategy
# and uses no weight. The other arguments give the draft rules:
#   last_decision  the last treated week whose decision is weighted;
#   zero_by        NULL: one factor per decision. Otherwise one factor for the
#                  whole period before time zero, within these columns in the
#                  last week before time zero;
#   numerator      a function such as ccw_freeze(), or NULL for no numerator.
ccw_states <- function(
  cell,
  m,
  truth = FALSE,
  stop_by = c("e", "L", "X"),
  loss_by = c("k", "L", "S", "X"),
  last_decision = m - 1,
  zero_by = NULL,
  numerator = NULL
) {
  never <- is.null(m)
  if (never) {
    m <- last_decision <- Inf
    stop_by <- c("k", "L", "X")
  }
  obs <- ccw_observed(cell, never)
  course <- obs[S == !never & e <= last_decision]
  p_stop <- course[, .(q_stop = sum(n_stop) / sum(n_dec)), by = stop_by]
  p_num <- course[, .(q_num = 1 - sum(n_stop) / sum(n_dec)), by = k]
  p_loss <- obs[k >= 0, .(q_loss = sum(n_loss) / sum(n)), by = loss_by]
  if (!is.null(zero_by)) {
    p_zero <- obs[
      k == -1,
      .(q_zero = sum((n_dec - n_stop) * (S == 1)) / sum(n_dec)),
      by = zero_by
    ]
  }

  d <- ccw_arrive(cell, never)[, W := 1]
  if (!truth) {
    d[, a := if (never) 1 - cell$p_start(X) else cell$p_start(X)]
    d[, `:=`(n = n * a, W = sum(n * a) / sum(n) / a)]
    d[, a := NULL]
  }
  retval <- list()
  for (week in seq(-cell$w, cell$weeks - 1)) {
    now <- d[k == week]
    now[, `:=`(e = k + g + 1, ended = S != 1)]
    if (week >= 0) {
      now[, `:=`(y = cell$outcome(X, g, L, S), death = cell$death(L))]
      retval[[length(retval) + 1]] <- now[, .(k, X, g, L, S, n, W, y, death)]
      now[, n := n * (1 - y - death)]
      if (!truth) {
        now[p_loss, q_loss := i.q_loss, on = loss_by]
        now[, `:=`(n = n * (1 - cell$loss(L, S, X)), W = W / (1 - q_loss))]
      }
    }
    if (week == cell$weeks - 1) {
      break
    }
    now[,
      z := if (!never) {
        cell$stop(e, L, X)
      } else if (week >= -1) {
        cell$start_later(L, X)
      } else {
        0
      }
    ]
    if (!truth) {
      if (is.null(zero_by) || week >= 0) {
        now[p_stop, q_stop := i.q_stop, on = stop_by]
        now[S == !never & e <= last_decision, W := W / (1 - q_stop)]
      } else if (week == -1) {
        now[p_zero, W := W / i.q_zero, on = zero_by]
      }
      if (!is.null(numerator)) {
        now[p_num, q_num := i.q_num, on = "k"]
        # The decision of week k sets week k + 1. The decisions before time
        # zero have one common constant, here 1.
        now[k + 1 >= 0 & k + 1 <= numerator(m, cell$w, g), W := W * q_num]
      }
      # A woman who breaks a required decision leaves the arm.
      now[S == !never & e < m, n := n * (1 - z)]
    }
    now[S == !never & e < m, z := 0]
    to <- ccw_move(now, cell, never)
    d <- rbind(d[k > week, names(to), with = FALSE], to)
    # Women in the same state with the same weight are one row.
    d <- d[,
      .(W = sum(n * W) / sum(n), n = sum(n)),
      by = .(k, X, g, L, S, W10 = signif(W, 10))
    ]
    d[, W10 := NULL]
  }
  data.table::rbindlist(retval, use.names = TRUE)
}

# The weighted hazard of the outcome in each week, and the cumulative risk.
ccw_hazard <- function(d) {
  d[, .(h = sum(n * W * y) / sum(n * W)), keyby = k]$h
}

ccw_curve <- function(d) {
  x <- d[,
    .(
      at_risk = sum(n * W),
      outcome = sum(n * W * y),
      death = sum(n * W * death)
    ),
    keyby = k
  ]
  ccw_risk(x$at_risk, x$outcome, x$death)
}

# Truncation ----

# The smallest weight with at least a share p of the women at or below it.
ccw_quantile <- function(W, n, p) {
  o <- order(W)
  W[o][which(cumsum(n[o]) / sum(n) >= p - 1e-12)[1]]
}

# d holds the arms below each other. The rule of the contract is by arm and
# week. by = NULL pools all rows.
ccw_truncate <- function(d, by = c("arm", "k")) {
  d <- data.table::copy(d)
  d[,
    `:=`(low = ccw_quantile(W, n, 0.01), high = ccw_quantile(W, n, 0.99)),
    by = by
  ]
  d[, W := pmin(pmax(W, low), high)]
  d[]
}

# Draft rule: four-week rows ----

# The arm that never stops, with one weight per four-week row. A row ends at a
# stop. The stop model is cloglog with offset log(weeks), per value of X. It
# leaves out the rows with an outcome. The weight of a row comes from the rows
# before it. Only for the cells without death, loss and symptom.
ccw_four_week_rows <- function(cell) {
  d <- data.table::CJ(X = 0:1, k = seq_len(cell$weeks) - 1)
  d[, `:=`(
    y = cell$outcome(X, 1, 0, 1),
    z = cell$stop(k + 2, 0, X),
    row = k %/% 4,
    len = k %% 4 + 1
  )]
  d[, n := 0.5 * cumprod(c(1, ((1 - y) * (1 - z))[-.N])), by = X]
  d[, n_stop := n * (1 - y) * z]
  d[, n_full := ifelse(len == 4, n * (1 - y) * (1 - z), 0)]
  minus_log_lik <- function(eta, x) {
    lambda <- exp(eta)
    -x[, sum(n_stop * log(-expm1(-lambda * len)) - n_full * lambda * len)]
  }
  for (x in 0:1) {
    eta <- stats::optimize(minus_log_lik, c(-12, 3), x = d[X == x], tol = 1e-10)
    d[X == x, W := exp(exp(eta$minimum) * 4 * row)]
  }
  h <- d[, .(h = sum(n * W * y) / sum(n * W)), keyby = k]$h
  1 - cumprod(1 - h)
}
