# The risks of clone-censor-weight: against the exact reference, survfit() and
# .tte_rd_curve(), and by recalculation of single draws.

# Women in one or two trials. Follow-up ends for all in week 24, so the second
# trial allows 21 weeks and the first 25.
.cr_study <- local({
  study <- NULL
  function() {
    if (is.null(study)) {
      panel <- .cw_sample_panel(
        .cw_sample(size = 1500L, last_eligible = 3L),
        c(8, 12),
        admin_week = 24L
      )
      study <<- list(panel = panel, weights = .tte_ccw_weights(panel)$weights)
    }
    study
  }
})

.cr_risks <- function(horizons = c(4L, 12L, 21L), n_boot = 20L, ...) {
  study <- .cr_study()
  .tte_ccw_risks(study$weights, study$panel, horizons, n_boot, seed = 7, ...)
}

# The risk of one arm in each week, from its rows. `times` repeats each row.
.cr_recalculate <- function(w, kind, times = 1) {
  ccw_curve(data.table::data.table(
    k = w$week,
    n = times,
    W = w[[kind]],
    y = w$outcome,
    death = w$death
  ))
}

test_that("the risks and contrasts are those of the exact reference", {
  cell <- ccw_cells()$everything
  cell$weeks <- 3L
  study <- .cw_exact(cell, c(2L, 6L))
  weights <- .tte_ccw_weights(study$panel, .cw_saturated(study$n))$weights
  weights[, weight := weight * study$n[trial]]
  got <- .tte_ccw_risks(weights, study$panel, 1:3, n_boot = 2L, seed = 1)
  truth <- list(
    never = ccw_paths(cell, NULL, observed = FALSE),
    `2` = ccw_paths(cell, 2, observed = FALSE),
    `6` = ccw_paths(cell, 6, observed = FALSE)
  )
  for (a in names(truth)) {
    risk <- got$risks[kind == "weight" & arm == a]$risk
    expect_lt(max(abs(risk - truth[[a]])), 1e-8)
  }
  x <- got$contrasts[kind == "weight" & arm == "6" & reference == "never"]
  expect_equal(x$rd, truth$`6` - truth$never, tolerance = 1e-8)
  expect_equal(x$rr, truth$`6` / truth$never, tolerance = 1e-8)
})

test_that("the risks equal weighted survfit()", {
  study <- .cr_study()
  got <- .cr_risks(n_boot = 1L)
  for (kind in c("weight", "weight_trunc")) {
    for (a in c("never", "8", "12")) {
      .tte_i <- list(kind, a)
      w <- study$weights[arm == a & week < 21]
      state <- factor(w$outcome + 2 * w$death, 0:2, c("none", "y", "dead"))
      fit <- survival::survfit(
        survival::Surv(w$week, w$week + 1, state) ~ 1,
        weights = w[[kind]],
        id = w$trial
      )
      at <- summary(fit, times = 1:21)$pstate
      x <- got$risks[kind == .tte_i[[1]] & arm == .tte_i[[2]]]
      expect_lt(max(abs(x$risk - at[, 2])), 1e-10)
      expect_lt(max(abs(x$risk_death - at[, 3])), 1e-10)
    }
  }
})

test_that("a contrast equals .tte_rd_curve() on a view of two arms", {
  study <- .cr_study()
  got <- .cr_risks()
  persons <- levels(factor(as.character(study$panel$trials$id[
    study$weights[week < 21]$trial
  ])))
  for (pair in list(c("8", "never"), c("12", "never"), c("12", "8"))) {
    w <- study$weights[arm %in% pair & week < 21]
    view <- w[, list(
      id = study$panel$trials$id[trial],
      # The view needs an identifier of its own for each clone.
      clone = paste(trial, arm),
      treated = arm == pair[1],
      tstart = week,
      tstop = week + 1L,
      event = outcome,
      event_death = death,
      weight_trunc
    )]
    curve <- .tte_rd_sg_with_seed(7, function() {
      .tte_rd_curve(
        view,
        "id",
        "clone",
        "treated",
        "tstop",
        "weight_trunc",
        n_boot = 20L,
        person_counts = .tte_rd_sg_counts(persons)
      )
    })[c(12, 21)]
    x <- got$contrasts[
      kind == "weight_trunc" &
        arm == pair[1] &
        reference == pair[2] &
        weeks > 4
    ]
    expect_equal(x$risk, curve$risk_intervention, tolerance = 1e-12)
    expect_equal(x$risk_reference, curve$risk_comparator, tolerance = 1e-12)
    same <- intersect(names(x), names(curve))
    same <- setdiff(same, "weeks")
    expect_length(same, 12L)
    expect_equal(
      x[, same, with = FALSE],
      curve[, same, with = FALSE],
      tolerance = 1e-12,
      ignore_attr = TRUE
    )
    for (side in c("intervention", "comparator")) {
      .tte_i <- pair[if (side == "intervention") 1 else 2]
      counts <- got$risks[
        kind == "weight_trunc" & arm == .tte_i & weeks %in% c(12, 21)
      ]
      for (n in c("persons_at_risk", "persons_with_event")) {
        expect_equal(counts[[n]], curve[[paste0("n_", n, "_", side)]])
      }
    }
  }
})

test_that("all contrasts share the never risk and the draws", {
  got <- .cr_risks()
  x <- got$contrasts[kind == "weight_trunc" & weeks == 21]
  expect_identical(
    x[, list(arm, reference, secondary)],
    data.table::data.table(
      arm = c("8", "12", "12"),
      reference = c("never", "never", "8"),
      secondary = c(FALSE, FALSE, TRUE)
    )
  )
  expect_identical(x$risk_reference[1], x$risk_reference[2])
  expect_equal(x$rd[3], x$rd[2] - x$rd[1], tolerance = 1e-12)
  # In each draw: the interval of the third contrast comes from the difference
  # between the first two.
  risk <- lapply(got$draws$weight_trunc, function(x) x$risk[, 21])
  rd <- list(risk$`8` - risk$never, risk$`12` - risk$never)
  limits <- stats::quantile(rd[[2]] - rd[[1]], c(0.025, 0.975), names = FALSE)
  expect_equal(c(x$rd_lo[3], x$rd_hi[3]), limits, tolerance = 1e-12)
  # The same seed gives the same draws, and the caller's stream does not move.
  set.seed(3)
  first <- stats::runif(1)
  set.seed(3)
  expect_identical(.cr_risks()$draws, got$draws)
  expect_identical(stats::runif(1), first)
})

test_that("a draw moves a woman with all her trials and arms", {
  study <- .cr_study()
  id <- study$panel$trials$id[study$weights$trial]
  # Women in two trials, some of them in never first and in both durations later.
  arms <- unique(data.table::data.table(id, arm = study$weights$arm))
  expect_gt(sum(arms[, .N, by = id]$N == 3L), 20)
  got <- .cr_risks(n_boot = 3L)
  persons <- levels(factor(as.character(id)))
  counts <- .tte_rd_sg_with_seed(7, function() {
    .tte_rd_sg_counts(persons)(1:3)
  })
  for (draw in 1:3) {
    for (a in c("never", "8", "12")) {
      w <- study$weights[arm == a & week < 21]
      times <- counts[draw, as.character(study$panel$trials$id[w$trial])]
      expect_equal(
        got$draws$weight[[a]]$risk[draw, ],
        .cr_recalculate(w, "weight", times),
        tolerance = 1e-12
      )
    }
  }
})

test_that("the second analysis keeps the periods with the full horizon", {
  study <- .cr_study()
  trials <- study$panel$trials
  expect_setequal(trials$planned_end, c(21L, 25L))
  got <- .cr_risks(horizons = 25L, n_boot = 1L, full_horizon = TRUE)
  all <- .cr_risks(horizons = 25L, n_boot = 1L)
  first <- which(trials$planned_end == 25L)
  for (a in c("never", "12")) {
    w <- study$weights[arm == a & trial %in% first]
    x <- got$risks[kind == "weight" & arm == a]
    expect_equal(x$risk, .cr_recalculate(w, "weight"), tolerance = 1e-12)
    expect_false(isTRUE(all.equal(
      x$risk,
      all$risks[kind == "weight" & arm == a]$risk
    )))
  }
  # With 21 weeks, every period allows the horizon.
  expect_identical(.cr_risks(full_horizon = TRUE), .cr_risks())
  expect_error(.cr_risks(horizons = 26L), "from 1 to 25 weeks")
})

test_that("the statuses name why there is no interval", {
  study <- .cr_study()
  # Minimum 8 and w = 4: both durations are one strategy to week 4.
  x <- .cr_risks(horizons = 4:5)$contrasts[secondary & kind == "weight"]
  same <- "same strategy until week 4"
  expect_identical(x$rd[1], 0)
  expect_true(is.na(x$rd_lo[1]) && is.na(x$rr_hi[1]) && is.na(x$rd_death_lo[1]))
  expect_identical(x$interval_status[1], same)
  expect_identical(x$rr_status[1], same)
  expect_identical(x$rd_death_status[1], same)
  expect_false(any(x[2] == same, na.rm = TRUE))
  expect_false(x$rd[2] == 0)

  # No outcome in never, and no death in the arm of 12 weeks.
  weights <- data.table::copy(study$weights)
  weights[arm == "never", outcome := 0L]
  weights[arm == "12", death := 0L]
  x <- .tte_ccw_risks(weights, study$panel, 21L, 20L, 7)$contrasts
  x <- x[kind == "weight" & arm == "12" & reference == "never"]
  expect_identical(x$interval_status, "zero-event arm")
  expect_true(is.na(x$rd_lo) && !is.na(x$rd))
  expect_identical(x$rr_status, "no event in the comparator arm")
  expect_identical(x$rd_death_status, "zero-death arm")

  # The arms have the same rows, so the interval contains 0.
  weights <- study$weights[arm != "never"]
  weights <- rbind(
    weights,
    data.table::copy(weights[arm == "8"])[, arm := "never"]
  )
  x <- .tte_ccw_risks(weights, study$panel, 21L, 20L, 7)$contrasts
  x <- x[kind == "weight" & arm == "8" & reference == "never"]
  expect_identical(x$interval_status, "spans null")
  expect_error(
    .tte_ccw_risks(weights[arm != "12"], study$panel, 21L, 20L, 7),
    "No woman is at risk in the arm\\(s\\) 12"
  )
})
