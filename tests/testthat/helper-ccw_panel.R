# Small person-week data for the tests of clone-censor-weight.
#
# A string gives the treatment of one woman, one character for each week:
#   1 the intervention      0 the comparator
#   n a treatment of neither arm, or a missing value
#   . no record
# The first character is week -5: the week before an enrollment period of 4
# weeks. "|" stands before time zero and is dropped.

.cp_zero <- function(width) {
  weeks <- cstime::dates_by_isoyearweek$isoyearweek
  first <- which(weeks >= "2020-01" & (seq_along(weeks) - 1L) %% width == 0L)[1]
  first + 2L * width - 1L
}

# `x`, the confounder, holds the number of its own week, so the value in the row
# of week k is k - 1.
.cp_woman <- function(
  tx,
  id = "a",
  outcome = NULL,
  death = NULL,
  ineligible = NULL,
  unobserved = NULL,
  missing_x = NULL,
  width = 4L
) {
  code <- strsplit(gsub("|", "", tx, fixed = TRUE), "")[[1]]
  week <- seq_along(code) - 2L - width
  d <- data.table::data.table(
    id = id,
    isoyearweek = cstime::dates_by_isoyearweek$isoyearweek[
      .cp_zero(width) + 1L + week
    ],
    tx = unname(c("1" = TRUE, "0" = FALSE)[code]),
    eligible = !week %in% ineligible,
    observed = !week %in% unobserved,
    y = week %in% outcome,
    dead = week %in% death,
    x = ifelse(week %in% missing_x, NA, week)
  )
  d[code != "."]
}

.cp_design <- function(
  follow_up = 8L,
  width = 4L,
  admin_week = NULL,
  treatment_var = "tx",
  ...
) {
  TTEDesign$new(
    treatment_var = treatment_var,
    time_treatment_var = "tx",
    eligible_var = "eligible",
    observed_var = list(column = "observed"),
    outcome_vars = "y",
    death_var = "dead",
    confounder_vars = "x",
    follow_up_time = follow_up,
    period_width = width,
    admin_censor_isoyearweek = if (!is.null(admin_week)) {
      cstime::dates_by_isoyearweek$isoyearweek[
        .cp_zero(width) + 1L + admin_week
      ]
    },
    ...
  )
}

# `x` changes each week, and enroll() reports that.
.cp_enroll <- function(d, design, ids) {
  suppressMessages(TTEEnrollment$new(
    data.table::copy(d),
    design,
    ratio = 1,
    enrolled_ids = ids,
    extra_cols = "isoyearweek"
  ))
}

# `trial` 0 is the trial with time zero at week 0. Trial 1 is the next one.
.cp_panel <- function(
  d,
  starter = TRUE,
  trial = 0L,
  min_weeks = c(5L, 7L),
  width = 4L,
  ...
) {
  ids <- data.table::data.table(
    id = d$id[1],
    enrollment_period_id = .cp_zero(width) %/% width - 1L + trial,
    intervention = starter
  )
  design <- .cp_design(width = width, ...)
  enrolled <- .cp_enroll(d, design, ids)
  .tte_ccw_panel(enrolled, d, "y", min_weeks)
}

# Expected counts as data ----

# Every possible history of a cell of ccw_cells(), as person-weeks. Each history
# is one woman, and `n` is her expected number. Comparators and starters have
# the shares that the cell gives.
.cw_women <- function(cell) {
  parts <- lapply(c(TRUE, FALSE), function(never) .cw_histories(cell, never))
  women <- data.table::rbindlist(parts, use.names = TRUE)
  women[, id := .I]
  weeks <- lapply(seq(-cell$w - 1L, cell$weeks - 1L), function(week) {
    now <- women[end >= week]
    before <- week < -cell$w
    data.table::data.table(
      id = now$id,
      isoyearweek = cstime::dates_by_isoyearweek$isoyearweek[
        .cp_zero(cell$w) + 1L + week
      ],
      tx = if (before) FALSE else now[[paste0("S", week)]] > 0,
      eligible = week < 0L & !before & (now$never | week <= -now$g),
      observed = TRUE,
      y = now$type == "outcome" & now$end == week,
      dead = now$type == "death" & now$end == week,
      X = now$X,
      L = if (before) 0 else now[[paste0("L", week)]]
    )
  })
  list(women = women, weeks = data.table::rbindlist(weeks))
}

.cw_histories <- function(cell, never) {
  d <- ccw_arrive(cell, never)
  a <- cell$p_start(d$X)
  d[, `:=`(n = n * (if (never) 1 - a else a), first = k, k = NULL, S = 0)]
  leaves <- list()
  leave <- function(d, type, end, p) {
    out <- data.table::copy(d)[, `:=`(type = type, end = end, n = n * p)]
    leaves[[length(leaves) + 1L]] <<- out[n > 0]
  }
  for (week in seq(-cell$w, cell$weeks - 1L)) {
    d[first == week & !never, S := 1]
    data.table::set(d, j = paste0("L", week), value = d$L)
    data.table::set(d, j = paste0("S", week), value = d$S)
    if (week >= 0) {
      y <- cell$outcome(d$X, d$g, d$L, d$S)
      death <- cell$death(d$L)
      leave(d, "outcome", week, y)
      leave(d, "death", week, death)
      d[, n := n * (1 - y - death)]
    }
    if (week == cell$weeks - 1L) {
      leave(d, "end", week, 1)
      break
    }
    if (week >= 0) {
      lost <- cell$loss(d$L, d$S, d$X)
      leave(d, "loss", week, lost)
      d[, n := n * (1 - lost)]
    }
    if (never && week >= -1) {
      z <- cell$start_later(d$L, d$X)
      # Her record goes on to the week in which she starts.
      starts <- data.table::copy(d)
      data.table::set(starts, j = paste0("L", week + 1L), value = 0)
      data.table::set(starts, j = paste0("S", week + 1L), value = 1)
      leave(starts, "start", week + 1L, z)
      d[, n := n * (1 - z)]
    }
    waiting <- d[first > week]
    d <- d[first <= week]
    e <- week + d$g + 1
    on <- if (never) {
      rep(0, nrow(d))
    } else {
      data.table::fcase(
        d$S == 1 , 1 - cell$stop(e, d$L, d$X) ,
        d$S == 0 , cell$restart               ,
        default = 1 - cell$stop_again
      )
    }
    symptom <- cell$next_symptom(d$L, d$S)
    branch <- function(treated, ill) {
      p <- (if (treated) on else 1 - on) * (if (ill) symptom else 1 - symptom)
      out <- data.table::copy(d)
      # A course that goes on is 1, and a restart is 2.
      out[, S := if (treated) data.table::fifelse(S == 1, 1, 2) else 0]
      out[, `:=`(L = ill, n = n * p)]
      out[n > 0]
    }
    d <- rbind(waiting, branch(1, 1), branch(1, 0), branch(0, 1), branch(0, 0))
  }
  data.table::rbindlist(leaves, use.names = TRUE, fill = TRUE)[,
    never := never
  ]
}

# The panel of these women, with the exact treatment weight. `n` is the expected
# number of each row of `trials`.
.cw_exact <- function(cell, min_weeks) {
  women <- .cw_women(cell)
  ids <- women$women[, list(
    id,
    enrollment_period_id = .cp_zero(4L) %/% 4L - 1L,
    intervention = !never
  )]
  design <- TTEDesign$new(
    treatment_var = "tx",
    time_treatment_var = "tx",
    eligible_var = "eligible",
    observed_var = list(column = "observed"),
    outcome_vars = "y",
    death_var = "dead",
    confounder_vars = c("X", "L"),
    follow_up_time = cell$weeks,
    period_width = 4L
  )
  panel <- .tte_ccw_panel(
    .cp_enroll(women$weeks, design, ids),
    women$weeks,
    "y",
    min_weeks
  )
  at <- match(panel$trials$id, women$women$id)
  n <- women$women$n[at]
  X <- women$women$X[at]
  starter <- panel$trials$starter
  share <- cell$p_start(X)
  overall <- mean(cell$p_start(0:1))
  ipw <- ifelse(starter, overall / share, (1 - overall) / (1 - share))
  panel$trials[, ipw := ..ipw]
  list(panel = panel, n = n)
}

# Proportions of the expected counts, in place of the smooth models.
.cw_saturated <- function(n) {
  function(data, response, time, covariates, label) {
    x <- data.table::copy(data)
    x[, `:=`(n = n[trial], y = data[[response]])]
    x[, p := sum(n * y) / sum(n), by = c(time, covariates)]
    list(p = x$p, formula = NULL)
  }
}

# A random sample ----

# `size` women, a third of them starters, with 25 weeks of follow-up. `x`
# raises the probability to stop, to start, to be lost and to have the outcome or
# to die. Untreated women are eligible to week `last_eligible`: with 3, a
# comparator of trial 0 can also be in trial 1, as comparator or as starter.
.cw_sample <- function(
  size = 3000L,
  stop = 0.05,
  seed = 1,
  last_eligible = -1L
) {
  set.seed(seed)
  starter <- seq_len(size) %% 3L == 0L
  start <- ifelse(starter, -sample(4L, size, TRUE), 1000L)
  x <- stats::rbinom(size, 1, 0.5)
  on <- rep(FALSE, size)
  ended <- rep(FALSE, size)
  record <- list()
  for (week in -5:24) {
    before <- on
    begins <- week == start
    comparator_starts <- !starter &
      week >= 0 &
      stats::runif(size) < 0.01 + 0.02 * x
    stops <- on & stats::runif(size) < stop * (1 + 2 * x)
    on <- (on & !stops) | begins | comparator_starts
    y <- week >= 0 & stats::runif(size) < 0.01 + 0.02 * x
    dead <- week >= 0 & !y & stats::runif(size) < 0.004 + 0.01 * x
    record[[length(record) + 1L]] <- data.table::data.table(
      id = seq_len(size),
      isoyearweek = cstime::dates_by_isoyearweek$isoyearweek[
        .cp_zero(4L) + 1L + week
      ],
      tx = on,
      eligible = week %in% -4:last_eligible & !before,
      observed = TRUE,
      y = y,
      dead = dead,
      x = x
    )[!ended]
    ended <- ended |
      y |
      dead |
      (week >= 0 & stats::runif(size) < 0.005 + 0.01 * x)
    x <- ifelse(stats::runif(size) < 0.1, 1 - x, x)
  }
  data.table::rbindlist(record)
}

# The panel of a sample, by the route of a study.
.cw_sample_panel <- function(d, min_weeks, impute = FALSE, ...) {
  # Every comparator is drawn.
  enrolled <- suppressMessages(TTEEnrollment$new(
    data.table::copy(d),
    .cp_design(follow_up = 25L, ...),
    ratio = 1000,
    seed = 1,
    extra_cols = "isoyearweek"
  ))
  if (impute) {
    enrolled$s1_impute_confounders(.tte_entry_col("x"), seed = 1)
  }
  enrolled$s2_ipw()
  .tte_ccw_panel(enrolled, d, "y", min_weeks)
}
