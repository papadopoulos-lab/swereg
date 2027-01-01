# The weights of clone-censor-weight, against the exact reference and by hand.

# The weights as the reference reads them. `n` is the number of each woman.
.cw_reference <- function(weights, arm, n, weight = "weight") {
  .tte_i <- arm
  w <- weights[arm == .tte_i]
  data.table::data.table(
    k = w$week,
    n = n[w$trial],
    W = w[[weight]],
    y = w$outcome,
    death = w$death
  )
}

test_that("saturated fits give the true risk in every arm", {
  # Minima 1 to 4 are at or below the enrollment period. The stops peak at the
  # fifth treated week, and a restart raises the loss.
  cell <- ccw_cells()$everything
  cell$weeks <- 3L
  study <- .cw_exact(cell, 1:6)
  n <- study$n
  got <- .tte_ccw_weights(study$panel, .cw_saturated(n))
  expect_true(all(vapply(got$models, function(x) x$fitted, logical(1))))
  for (arm in levels(got$weights$arm)) {
    m <- if (arm != "never") as.integer(arm)
    truth <- ccw_paths(cell, m, observed = FALSE)
    risk <- ccw_curve(.cw_reference(got$weights, arm, n))
    expect_lt(max(abs(risk - truth)), 1e-8, label = paste("arm", arm))
  }
})

test_that("the weights follow the decisions, by hand", {
  # w = 4 and g = 2. Woman a goes on, b stops at D = 4 (week 2) and c at D = 6
  # (week 4), with an outcome in that week. Nobody is lost. Woman d stops in week
  # 0 and e in week -1, so both leave before follow-up.
  tx <- c(
    a = "00011|11111111",
    b = "00011|11000000",
    c = "00011|11110000",
    d = "00011|00000000",
    e = "00010|00000000"
  )
  d <- data.table::rbindlist(lapply(names(tx), function(id) {
    .cp_woman(tx[[id]], id, outcome = if (id == "c") 4)
  }))
  ids <- data.table::data.table(
    id = names(tx),
    enrollment_period_id = .cp_zero(4L) %/% 4L - 1L,
    intervention = TRUE
  )
  panel <- .tte_ccw_panel(.cp_enroll(d, .cp_design(), ids), d, "y", c(7, 5))
  panel$trials[, ipw := c(2, 1, 1, 1, 1)]
  constant <- function(data, response, time, covariates, label) {
    list(p = rep(0.1, nrow(data)), formula = NULL)
  }
  got <- .tte_ccw_weights(panel, constant)
  weight <- function(arm, trial) {
    .tte_i <- list(arm, trial)
    got$weights[arm == .tte_i[[1]] & trial == .tte_i[[2]]]$weight
  }
  # Of the four women on the first course before week 0, one stops there. The
  # stop in week -1 has the numerator 1.
  q <- 1 / 0.9
  zero <- 3 / 4
  # Minimum 5: decisions 1 to 4, that is weeks -1 to 2. The numerator covers
  # week 0 only.
  expect_equal(weight("5", 1), 2 * zero * q^c(2, 3, 4, 4, 4, 4, 4, 4))
  expect_equal(weight("5", 2), zero * q^(2:3))
  # c stays, and her outcome in week 4 counts.
  expect_equal(weight("5", 3), zero * q^c(2, 3, 4, 4, 4))
  # Minimum 7: decisions 1 to 6, that is weeks -1 to 4. The numerator covers
  # weeks 0 to 2, and in week 2 one of three women stops.
  expect_equal(
    weight("7", 1),
    2 * zero * q^c(2:6, 6, 6, 6) * c(1, 1, rep(2 / 3, 6))
  )
  expect_equal(weight("7", 2), zero * q^(2:3))
  # c leaves in week 4, and her outcome there does not count.
  expect_equal(weight("7", 3), zero * q^(2:5) * c(1, 1, 2 / 3, 2 / 3))
  in_arm <- got$weights[arm == "7"]
  expect_identical(sum(in_arm$outcome), 0L)
  expect_identical(sum(got$weights[arm == "5"]$outcome), 1L)
  # No woman is a comparator or lost, so three models have no event.
  expect_identical(
    vapply(got$models, function(x) x$fitted, logical(1)),
    c(
      continue = TRUE,
      start = FALSE,
      loss_starters = FALSE,
      loss_comparators = FALSE
    )
  )
  expect_identical(
    got$models$loss_starters$reason,
    "No row has the loss of starters, so its factor is 1."
  )
})

test_that("the whole weight, by hand, with one woman in two trials", {
  # Woman a is a comparator in trial 0 and starts in week 1. That is trial 1, with
  # time zero at week 4 and g = 3. Comparator b is lost in week 3. Starter c (g =
  # 2) stops in week 1, and starter d (g = 1) is lost in week 2.
  tx <- c(
    a = "00000|011111111111",
    b = "00000|000",
    c = "00011|10000000",
    d = "00001|11"
  )
  d <- data.table::rbindlist(lapply(names(tx), function(id) {
    .cp_woman(tx[[id]], id)
  }))
  period <- .cp_zero(4L) %/% 4L - 1L
  ids <- data.table::data.table(
    id = c("a", "a", "b", "c", "d"),
    enrollment_period_id = period + c(0L, 1L, 0L, 0L, 0L),
    intervention = c(FALSE, TRUE, FALSE, TRUE, TRUE)
  )
  panel <- .tte_ccw_panel(.cp_enroll(d, .cp_design(), ids), d, "y", 5L)
  key <- paste(panel$trials$id, panel$trials$starter)
  expect_setequal(key, c("a FALSE", "a TRUE", "b FALSE", "c TRUE", "d TRUE"))
  panel$trials[, ipw := c("a FALSE" = 1.5, "a TRUE" = 0.8)[key]]
  panel$trials[is.na(ipw), ipw := 1]
  p <- c(
    "the end of the first course" = 0.1,
    "the start of treatment among comparators" = 0.02,
    "the loss of starters" = 0.05,
    "the loss of comparators" = 0.04
  )
  got <- .tte_ccw_weights(panel, function(data, response, time, x, label) {
    list(p = rep(p[[label]], nrow(data)), formula = NULL)
  })
  weight <- function(who) {
    .tte_i <- which(key == who)
    got$weights[trial == .tte_i]$weight
  }
  # Never: in week 1 one of two comparators starts. No loss before week 3.
  expect_equal(weight("a FALSE"), 1.5 / 0.98)
  expect_equal(
    weight("b FALSE"),
    c(1, 0.5, 0.5) / 0.98^(1:3) / 0.96^(0:2)
  )
  # Minimum 5: a has the decisions of weeks -2 to 1. In week 2, one of two
  # starters is lost.
  expect_equal(
    weight("a TRUE"),
    0.8 * c(1, 1, rep(0.5, 6)) / 0.9^c(3, rep(4, 7)) / 0.95^(0:7)
  )
  expect_equal(weight("c TRUE"), 1 / 0.9^2)
  expect_equal(weight("d TRUE"), 1 / 0.9^(1:2) / 0.95^(0:1))
})

test_that("truncation by arm and week has the three properties", {
  d <- .cw_sample()
  weights <- function(min_weeks) {
    .tte_ccw_weights(.cw_sample_panel(d, min_weeks))$weights
  }
  hazard <- function(w, arm, weight = "weight_trunc") {
    n <- rep(1, max(w$trial))
    ccw_hazard(.cw_reference(w, arm, n, weight))
  }
  two <- weights(c(8, 12))
  gap <- function(a, b) max(abs(a - b))
  expect_gt(gap(hazard(two, "12"), hazard(two, "12", "weight")), 1e-5)
  # 1. The arms are equal in weeks 0 to 8 - 4 - 1 = 3, and differ after that.
  short <- hazard(two, "8")
  long <- hazard(two, "12")
  expect_lt(gap(short[1:4], long[1:4]), 1e-12)
  expect_gt(gap(short, long), 1e-5)
  # 2. An added arm changes nothing. The largest minimum, which sets the rows
  # of the model, is the same.
  three <- weights(c(8, 10, 12))
  for (arm in c("never", "8", "12")) {
    expect_lt(gap(hazard(three, arm), hazard(two, arm)), 1e-12)
  }
  # 3. A factor for each week changes nothing.
  scaled <- data.table::copy(two)[, weight := weight * (1 + (week * 7) %% 5)]
  scaled <- .tte_ccw_truncate(scaled)
  for (arm in c("never", "8", "12")) {
    expect_lt(gap(hazard(scaled, arm), hazard(two, arm)), 1e-12)
  }
})

test_that("the smooth models use the terms of the contract", {
  got <- .tte_ccw_weights(.cw_sample_panel(.cw_sample(), c(8, 16)))
  terms <- lapply(got$models, function(x) {
    attr(stats::terms(x$formula, specials = "s"), "term.labels")
  })
  expect_setequal(
    terms$continue,
    c(
      "s(treated_week)",
      "s(calendar_week)",
      "x",
      "s(treated_week_level, bs = \"re\")"
    )
  )
  expect_setequal(terms$start, c("s(week)", "s(calendar_week)", "x"))
  expect_setequal(
    terms$loss_starters,
    c("s(week)", "s(calendar_week)", "state", "x")
  )
  expect_setequal(terms$loss_comparators, terms$start)
})

test_that("a confounder that is missing in one week takes the last value", {
  d <- .cw_sample()
  week <- .tte_week_index0(d$isoyearweek) - .cp_zero(4L)
  known <- data.table::copy(d)
  # Week 3 repeats week 2, once written out and once missing.
  known[,
    x := {
      week2 <- x[week[.I] == 2]
      if (length(week2) == 1L) ifelse(week[.I] == 3, week2, x) else x
    },
    by = id
  ]
  missing <- data.table::copy(known)
  missing[week == 3, x := NA]
  expect_gt(sum(is.na(missing$x)), 1000)
  expect_equal(
    .tte_ccw_weights(.cw_sample_panel(missing, 8))$weights,
    .tte_ccw_weights(.cw_sample_panel(known, 8))$weights
  )

  # Missing up to time zero in 30 women: only an imputed entry value helps.
  missing <- data.table::copy(d)[week < 0 & id <= 30, x := NA]
  expect_error(
    suppressMessages(.tte_ccw_weights(.cw_sample_panel(missing, 8))),
    "these have none for: ipw \\(30\\), x \\(30\\)"
  )
  panel <- .cw_sample_panel(missing, 8, impute = TRUE)
  expect_false(anyNA(.tte_ccw_weights(panel)$weights$weight_trunc))
})

test_that("a model that cannot be fitted has one rule", {
  # Nobody stops: the factor of the first course is 1, and only the loss and the
  # treatment weight are left.
  panel <- .cw_sample_panel(.cw_sample(stop = 0), c(8, 16))
  got <- .tte_ccw_weights(panel)
  expect_false(got$models$continue$fitted)
  expect_equal(
    got$weights[arm == "8"]$weight,
    got$weights[arm == "16"]$weight
  )
  # Everybody has the event in every row at risk.
  panel$weeks[!is.na(deviates), deviates := 1L]
  expect_error(.tte_ccw_weights(panel), "cannot model the end of the first")
  panel$trials[, ipw := NULL]
  expect_error(.tte_ccw_weights(panel), "Run \\$s2_ipw\\(\\) first")
})

test_that("a model that did not converge stops with its name", {
  panel <- .cw_sample_panel(.cw_sample(), 8)
  bam <- mgcv::bam
  testthat::local_mocked_bindings(
    bam = function(...) bam(..., control = mgcv::gam.control(maxit = 1)),
    .package = "mgcv"
  )
  expect_error(
    .tte_ccw_weights(panel),
    "model of the end of the first course.*did not converge"
  )
})

test_that("a confounder with one level among the starters is named", {
  panel <- .cw_sample_panel(.cw_sample(), 8)
  starter <- panel$trials$starter[panel$weeks$trial]
  panel$weeks[, region := ifelse(starter | week %% 2 == 0, "north", "south")]
  expect_error(
    .tte_ccw_weights(panel),
    "end of the first course.*region: only the level \"north\""
  )
})

# Decisions of 400 women in each treated week, with the stop probability `p`.
.cw_decisions <- function(p, size = 400L) {
  d <- data.table::CJ(treated_week = seq_along(p), trial = seq_len(size))
  # Women started in four different weeks.
  d[, calendar_week := treated_week + trial %% 4L]
  d[, x := (trial %/% 4L) %% 2L]
  d[, deviates := as.integer(trial %% size < p[treated_week] * size)]
  d[]
}

.cw_fit_stop <- function(d) {
  .tte_ccw_fit(d, "deviates", "treated_week", "x", "the stop")
}

test_that("the stopping model follows a spike in one treated week", {
  p <- rep(0.02, 40)
  p[c(13, 26)] <- 0.4
  d <- .cw_decisions(p)
  got <- .cw_fit_stop(d)
  fitted <- d[, list(p = mean(got$p[.I])), keyby = treated_week]$p
  expect_lt(max(abs(fitted - p)), 0.03)
  expect_match(deparse1(got$formula), "bs = \"re\"", fixed = TRUE)
  # Only the clock of the first course has the term.
  d[, week := treated_week]
  other <- .tte_ccw_fit(d, "deviates", "week", "x", "the start")
  expect_no_match(deparse1(other$formula), "bs = \"re\"", fixed = TRUE)
})

test_that("weeks without a stop have a finite probability above 0", {
  # No stop in 34 of 40 weeks.
  p <- rep(0, 40)
  p[c(4, 9, 13, 20, 26, 33)] <- c(0.05, 0.02, 0.3, 0.02, 0.2, 0.01)
  d <- .cw_decisions(p)
  got <- .cw_fit_stop(d)
  expect_true(all(is.finite(got$p)))
  # A factor without a penalty gives 1e-9 here.
  expect_gt(min(got$p), 1e-5)
  expect_lt(max(got$p), 1)
  fitted <- d[, list(p = mean(got$p[.I])), keyby = treated_week]$p
  expect_lt(max(abs(fitted - p)), 0.03)
})

test_that("a design with few treated weeks keeps its time term and fits", {
  # The largest minimum is 2, 4 or 10 weeks: 1, 3 or 9 decisions.
  d <- .cw_sample()
  for (m in c(2L, 4L, 10L)) {
    got <- .tte_ccw_weights(.cw_sample_panel(d, m))
    formula <- deparse1(got$models$continue$formula)
    expect_no_match(formula, "bs = \"re\"", fixed = TRUE)
    expect_true(all(is.finite(got$weights$weight_trunc)))
  }
  # With 10 decisions the smooth term begins, and so does the random effect.
  got <- .tte_ccw_weights(.cw_sample_panel(d, 11L))
  formula <- deparse1(got$models$continue$formula)
  expect_match(formula, "s(treated_week)", fixed = TRUE)
  expect_match(formula, "bs = \"re\"", fixed = TRUE)
})

test_that("the weekly models replace a spline whose knots collapse", {
  d <- data.table::data.table(
    week = c(rep(0L, 300L), rep(1:6, length.out = 100L)),
    calendar_week = rep(1:3, length.out = 400L),
    x = rep(0:1, 200L),
    loss = rep(c(0L, 0L, 0L, 1L, 0L, 0L, 1L), length.out = 400L)
  )
  got <- suppressWarnings(.tte_ccw_fit(d, "loss", "week", "x", "the loss"))
  expect_identical(
    attr(stats::terms(got$formula), "term.labels"),
    c("factor(week)", "factor(calendar_week)", "x")
  )
  expect_true(all(is.finite(got$p)))
})
