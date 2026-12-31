# The exact weekly reference for clone-censor-weight. No package code runs here:
# later tests compare the package with these functions.

per_10000 <- function(risk, digits = 2) {
  round(1e4 * risk[length(risk)], digits)
}

test_that("truth equals the weekly estimator in every cell, in both versions", {
  cells <- ccw_cells()
  # Risk per 10,000 in the last week, from the contract. The values of
  # "everything" come from a run of exact.R, the script beside the contract.
  # Minima 1 to 4 are at or below the enrollment period of 4 weeks.
  expected <- list(
    list("everything", NULL, 1336.43),
    list("everything", 1, 1416.51),
    list("everything", 2, 1419.76),
    list("everything", 3, 1415.06),
    list("everything", 4, 1401.37),
    list("everything", 5, 1382.84),
    list("everything", 6, 1344.90),
    list("decision_index", 5, 3123.80),
    list("symptom", 8, 251.91),
    list("numerator", 8, 3847.96),
    list("clock", 10, 1285.48),
    list("loss", 5, 4241.04),
    list("rows_high", 14, 3188.47),
    list("rows_low", 14, 467.04),
    list("trimming", 6, 3188.47),
    list("trimming", 9, 3188.47),
    list("trimming", 13, 3188.47)
  )
  for (x in expected) {
    cell <- cells[[x[[1]]]]
    m <- x[[2]]
    label <- paste(x[[1]], "minimum", if (is.null(m)) "never" else m)
    truth <- ccw_paths(cell, m, observed = FALSE)
    others <- list(
      `paths, weighted` = ccw_paths(cell, m, observed = TRUE),
      `states, truth` = ccw_curve(ccw_states(cell, m, truth = TRUE)),
      `states, weighted` = ccw_curve(ccw_states(cell, m)),
      `states, weighted with numerator` = ccw_curve(
        ccw_states(cell, m, numerator = if (!is.null(m)) ccw_freeze)
      )
    )
    for (i in names(others)) {
      expect_lt(max(abs(others[[i]] - truth)), 1e-12, label = paste(label, i))
    }
    expect_equal(per_10000(truth), x[[3]], tolerance = 1e-9, label = label)
  }
})

# Each draft rule gives the wrong risk that the contract states ----

expect_draft <- function(risk, stated, truth) {
  expect_equal(per_10000(risk), stated, tolerance = 1e-9)
  expect_gt(abs(stated - per_10000(truth)), 1)
}

test_that("one decision too many gives 4,028.11 for 3,123.80", {
  cell <- ccw_cells()$decision_index
  expect_draft(
    ccw_curve(ccw_states(cell, 5, last_decision = 5)),
    4028.11,
    ccw_paths(cell, 5, observed = FALSE)
  )
})

test_that("a symptom before time zero needs one factor per decision", {
  cell <- ccw_cells()$symptom
  truth <- ccw_paths(cell, 8, observed = FALSE)
  # Values at entry. All women are free of the symptom there.
  entry <- ccw_states(cell, 8, zero_by = c("X", "g"))
  expect_draft(ccw_curve(entry), 204.62, truth)
  # Values of the last week before time zero.
  last_week <- ccw_states(cell, 8, zero_by = c("X", "g", "L"))
  expect_draft(ccw_curve(last_week), 244.18, truth)
})

test_that("a numerator frozen at each woman's own completion is wrong", {
  cell <- ccw_cells()$numerator
  truth <- ccw_paths(cell, 8, observed = FALSE)
  own <- ccw_states(cell, 8, numerator = function(m, w, g) m - g - 1)
  expect_draft(ccw_curve(own), 3549.03, truth)
  # Without truncation, a numerator that runs to the last decision is exact.
  all <- ccw_states(cell, 8, numerator = function(m, w, g) m - 2)
  expect_lt(max(abs(ccw_curve(all) - truth)), 1e-12)
})

test_that("a stop model on time since time zero gives 1,102.95 for 1,285.48", {
  cell <- ccw_cells()$clock
  expect_draft(
    ccw_curve(ccw_states(cell, 10, stop_by = c("k", "L", "X"))),
    1102.95,
    ccw_paths(cell, 10, observed = FALSE)
  )
})

test_that("a loss model with only 'first course ended' gives 4,096.09", {
  cell <- ccw_cells()$loss
  expect_draft(
    ccw_curve(ccw_states(cell, 5, loss_by = c("k", "L", "ended", "X"))),
    4096.09,
    ccw_paths(cell, 5, observed = FALSE)
  )
})

test_that("four-week rows give the wrong risks of the contract", {
  cells <- ccw_cells()
  high <- ccw_four_week_rows(cells$rows_high)
  truth <- ccw_paths(cells$rows_high, 14, observed = FALSE)
  expect_equal(per_10000(truth[1:4]), 1293.28, tolerance = 1e-9)
  expect_draft(high[1:4], 1050.46, truth[1:4])
  expect_draft(high, 3627.57, truth)
  expect_draft(
    ccw_four_week_rows(cells$rows_low),
    463.94,
    ccw_paths(cells$rows_low, 14, observed = FALSE)
  )
})

test_that("pooled truncation depends on the numerator and on the other arms", {
  cell <- ccw_cells()$trimming
  # Completion at follow-up weeks 5, 8 and 12. The risk is that of week 12.
  arms <- function(completion, numerator) {
    data.table::rbindlist(lapply(completion, function(c) {
      ccw_states(cell, c + 1, numerator = numerator)[, arm := c]
    }))
  }
  long <- function(d) per_10000(ccw_curve(d[arm == 12]), digits = 1)
  two <- arms(c(5, 12), ccw_freeze)
  expect_equal(long(two), 3188.5, tolerance = 1e-9)
  pooled <- ccw_truncate(arms(c(5, 12), NULL), by = NULL)
  expect_equal(long(pooled), 2724.0, tolerance = 1e-9)
  expect_equal(long(ccw_truncate(two, by = NULL)), 2773.5, tolerance = 1e-9)
  three <- ccw_truncate(arms(c(5, 8, 12), ccw_freeze), by = NULL)
  expect_equal(long(three), 2877.5, tolerance = 1e-9)
  # The marginal numerator is also in the contract's value within the arm.
  expect_equal(long(ccw_truncate(two, by = "arm")), 2971.4, tolerance = 1e-9)
})

# The numerator and the truncation of the contract ----

test_that("the numerator stops at m - w - 1 and the weight is then fixed", {
  # Constant stop probability 0.1, so each weight is a product of known powers.
  cell <- ccw_cell(stop = function(e, L, X) rep(0.1, length(X)))
  for (m in c(2, 4, 5, 8)) {
    d <- ccw_states(cell, m, numerator = ccw_freeze)
    d[, factors := pmax(pmin(k, m - cell$w - 1) + 1, 0)]
    d[, decisions := pmin(k + g, m - 1)]
    expect_equal(d$W, 0.9^(d$factors - d$decisions), tolerance = 1e-12)
    # The last decision of a woman sets week m - g - 1.
    fixed <- d[k >= m - g - 1 & k >= m - cell$w - 1]
    expect_true(all(fixed[, diff(range(W)), by = g]$V1 < 1e-12))
  }
})

test_that("truncation by arm and week has the three properties", {
  cell <- ccw_cells()$everything
  cell$weeks <- 10L
  arm <- function(m) ccw_states(cell, m, numerator = ccw_freeze)[, arm := m]
  two <- rbind(arm(8), arm(12))
  three <- rbind(two, arm(10))
  scaled <- data.table::copy(two)[, W := W * (1 + (k * 7) %% 5)]
  # Without a third argument, the rule of the contract.
  hazard <- function(d, m, ...) ccw_hazard(ccw_truncate(d, ...)[arm == m])
  gap <- function(a, b) max(abs(a - b))

  # The truncation changes the result, so the properties are not empty.
  expect_gt(gap(hazard(two, 8), ccw_hazard(two[arm == 8])), 1e-5)

  # 1. Equal hazards before the arms diverge: weeks 0 to m - w - 1 = 3.
  before <- 1:4
  short <- hazard(two, 8)
  long <- hazard(two, 12)
  expect_lt(gap(short[before], long[before]), 1e-12)
  expect_gt(abs(short[5] - long[5]), 1e-5)
  # 2. No change when an arm is added.
  expect_lt(gap(hazard(three, 8), short), 1e-12)
  expect_lt(gap(hazard(three, 12), long), 1e-12)
  # 3. No change when the numerator is scaled by week.
  expect_lt(gap(hazard(scaled, 8), short), 1e-12)
  expect_lt(gap(hazard(scaled, 12), long), 1e-12)

  # Limits per arm over all weeks break 1 and 3. Pooled limits break 2 and 3.
  by_arm <- function(d, m) hazard(d, m, "arm")
  pooled <- function(d, m) hazard(d, m, NULL)
  expect_gt(gap(by_arm(two, 8)[before], by_arm(two, 12)[before]), 1e-5)
  expect_gt(gap(by_arm(scaled, 12), by_arm(two, 12)), 1e-5)
  expect_gt(gap(pooled(three, 8), pooled(two, 8)), 1e-5)
  expect_gt(gap(pooled(scaled, 12), pooled(two, 12)), 1e-5)
})
