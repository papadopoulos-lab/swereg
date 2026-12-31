# A fast version of cell A of dev/ccw_evidence.md: do the smooth models of
# clone-censor-weight recover a known truth?

skip_on_cran()

test_that("the exact truth agrees with forced histories", {
  sc <- ccw_scenario("B")
  set.seed(1)
  n <- 50000L
  x <- data.table::data.table(X = rep(1, n), Z = rep(1, n))
  for (m in c(0L, 5L, 36L)) {
    forced <- ccw_histories(sc, n, forced = m, x = x)
    risk <- mean(forced$week[forced$reached] < 60)
    exact <- ccw_exact_risk(sc, m, 1, 1)[60]
    se <- sqrt(exact * (1 - exact) / sum(forced$reached))
    expect_lt(abs(risk - exact) / se, 3.5)
  }
})

test_that("the smooth models give the results of the known probabilities", {
  # Three data sets of 5,000 women. Against the truth, the error is too large to
  # judge a method. The difference between two analyses of the same data is not.
  sc <- ccw_scenario("A")
  sc$n <- 5000L
  results <- data.table::rbindlist(lapply(1:3, function(seed) {
    ccw_replicate(sc, seed, c("engine", "known", "none"))
  }))
  key <- c("kind", "what", "arm", "reference", "weeks", "seed")
  results[
    results[analysis == "known"],
    on = key,
    difference := estimate - i.estimate
  ]
  mean_difference <- results[
    what != "log RR",
    list(difference = mean(difference), bias = mean(estimate - truth)),
    by = c("analysis", setdiff(key, "seed"))
  ]
  engine <- mean_difference[analysis == "engine"]
  expect_identical(nrow(engine), 24L)
  # In the pilot runs, the errors were at most 0.0003 for the difference and
  # 0.003 for the bias. The rest of both limits is for three small data sets.
  expect_lt(max(abs(engine$difference)), 0.008)
  expect_lt(max(abs(engine$bias)), 0.06)
  # Without weights, the risk difference of the first minimum is 0.036 off.
  none <- mean_difference[
    analysis == "none" & what == "RD" & arm == "12" & weeks == 60
  ]
  expect_gt(min(none$difference), 0.02)
})

test_that("the control with entry values does not see the side effect", {
  sc <- ccw_scenario("A")
  sc$n <- 3000L
  set.seed(1)
  d <- ccw_histories(sc)
  panel <- .tte_ccw_panel(ccw_enroll(sc, d)$enrolled, d, "y", sc$min_weeks)
  Z <- rep(0:1, length.out = nrow(panel$trials))
  control <- ccw_entry_panel(panel, Z)
  expect_false("M" %in% names(control$weeks))
  expect_identical(control$weeks$Z, Z[control$weeks$trial])
  models <- .tte_ccw_weights(control)$models
  used <- unlist(lapply(models, function(x) all.vars(x$formula)))
  expect_true("Z" %in% used)
  expect_false("M" %in% used)
  # The engine itself keeps the panel with M.
  expect_true("M" %in% names(panel$weeks))
})

test_that("a panel that loses an enrollment period stops the replicate", {
  sc <- ccw_scenario("C")
  sc$n <- 1500L
  build <- .tte_ccw_panel
  testthat::local_mocked_bindings(
    .tte_ccw_panel = function(...) {
      panel <- build(...)
      lost <- which(panel$trials$zero_week == max(panel$trials$zero_week))
      keep <- setdiff(seq_len(nrow(panel$trials)), lost)
      panel$trials <- panel$trials[keep]
      panel$weeks <- panel$weeks[trial %in% keep]
      panel$weeks[, trial := match(trial, keep)]
      panel
    },
    .package = "swereg"
  )
  expect_error(
    ccw_replicate(sc, 1, "known"),
    "does not hold exactly the sampled woman-trials"
  )
})

test_that("the limit of an exact engine is the truth without staggered ends", {
  population <- data.table::CJ(
    X = 0:1,
    Z = 0:1,
    week0 = c(0, 8, 20),
    copy = 1:3
  )[-(1:5)]
  cells <- population[, list(n = .N), by = list(X, Z, week0)]
  sc <- ccw_scenario("C")
  sc$last_week <- NULL
  expect_equal(
    ccw_exact_limit(sc, cells),
    ccw_exact_mean(sc, population),
    tolerance = 1e-12
  )
  # With the end in week 63, period 20 has 40 weeks. Up to then nothing changes.
  sc <- ccw_scenario("C")
  limit <- ccw_exact_limit(sc, cells)
  truth <- ccw_exact_mean(sc, population)
  expect_equal(limit$never[1:40], truth$never[1:40], tolerance = 1e-12)
  expect_gt(abs(limit$never[41] - truth$never[41]), 1e-6)
})
