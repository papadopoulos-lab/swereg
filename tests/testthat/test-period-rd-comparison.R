# The comparison of the RD with and without the
# period in the weights, on simulated studies. helper-tte_period.R states the
# design and its parameters. The full tier is the last part of
# dev/generate_validation_evidence.R.
#
# The assertions about bias use the intention-to-treat estimand and untruncated
# weights. Truncation has a known bias in the per-protocol estimand.
#
# Power. In the full tier for `mix`, the RD without the period in the weights
# had a bias of 0.00041 and a standard deviation of 0.00081. With the 200
# replicates of the test this is an expected 7.1 standard errors. The chance of
# a value above 3 is then more than 0.999. The seeds are not those of the full
# tier.
#
# --- The fixture --------------------------------------------------------------
# fixtures/period-weights-988affde.rds holds a panel and the weights that swereg
# gave it at commit 988affde, the last one without the period in the weight
# models. The censoring models are GLMs. A GAM changes by about 1e-8 between
# two builds of BLAS, which is more than the tolerance of 1e-10. This script
# made the fixture, from the package root:
#
#   dir.create(tree <- tempfile())
#   system(paste("git archive 988affde | tar x -C", tree))
#   pkgload::load_all(tree, helpers = FALSE)
#   source("tests/testthat/helper-tte_validation.R")
#   source("tests/testthat/helper-tte_period.R")
#   panel <- per_panel("mix", n = 900L, seed = 1L)
#   weights <- lapply(c(itt = "itt", pp = "pp"), function(estimand) {
#     trial <- per_prepare(panel, estimand, gam = FALSE)
#     by_row <- c("sim_person_trial", "tstart", "tstop")
#     trial$data[, c(by_row, .PER_COMPONENTS[[estimand]]), with = FALSE]
#   })
#   saveRDS(
#     list(commit = "988affde", panel = panel, weights = weights),
#     "tests/testthat/fixtures/period-weights-988affde.rds",
#     version = 2,
#     compress = "xz"
#   )

skip_on_cran()

.per_fixture <- function() {
  return(readRDS(test_path("fixtures", "period-weights-988affde.rds")))
}

test_that("the old weights equal those of commit 988affde", {
  fixture <- .per_fixture()
  for (estimand in c("itt", "pp")) {
    trial <- per_prepare(fixture$panel, estimand, gam = FALSE)
    old <- per_prepare(fixture$panel, estimand, period = FALSE, gam = FALSE)
    per_join_old(trial, old, estimand)
    stored <- fixture$weights[[estimand]]
    by_row <- c("sim_person_trial", "tstart", "tstop")
    expect_equal(
      as.data.frame(trial$data[, by_row, with = FALSE]),
      as.data.frame(stored[, by_row, with = FALSE]),
      ignore_attr = TRUE
    )
    for (component in .PER_COMPONENTS[[estimand]]) {
      joined <- trial$data[[paste0(.PER_OLD, component)]]
      expect_lt(
        max(abs(joined - stored[[component]])),
        1e-10,
        label = paste("largest difference of the old", estimand, component)
      )
    }
  }
})

test_that("only the new weights take a period term", {
  panel <- .per_fixture()$panel
  spline <- "splines::ns(enrollment_period_id, df = 3)"
  new <- per_prepare(panel, "pp", gam = FALSE)
  old <- per_prepare(panel, "pp", period = FALSE, gam = FALSE)
  expect_identical(new$ps_fit$period_term, spline)
  expect_identical(old$ps_fit$period_term, "")
  for (arm in c("the intervention arm", "the comparator arm")) {
    zero_new <- deparse1(new$ipcw_formulas[[arm]]$time_zero$denominator)
    zero_old <- deparse1(old$ipcw_formulas[[arm]]$time_zero$denominator)
    expect_match(zero_new, spline, fixed = TRUE)
    expect_no_match(zero_old, "enrollment_period_id", fixed = TRUE)
  }
  expect_gt(max(abs(new$data$ipw - old$data$ipw)), 0.01)
})

test_that("each estimate uses its own weights", {
  panel <- per_panel("mix", n = 9000L, seed = 2L)
  got <- per_estimates(panel, "itt", weights = "untruncated")
  got <- stats::setNames(got$estimate, got$quantity)
  trial <- per_prepare(panel, "itt")
  old <- per_prepare(panel, "itt", period = FALSE)

  # The full panel with the old weight in the column `ipw` itself.
  with_old <- trial$clone()
  with_old$data <- data.table::copy(trial$data)
  data.table::set(with_old$data, j = "ipw", value = old$data$ipw)
  rd_52 <- function(x) {
    rd <- x$risk_difference("ipw", n_boot = 1L, seed = 1L)
    return(rd$rd[rd$tstop == 52L])
  }

  want <- c(
    rd_without = rd_52(with_old),
    rd_with = rd_52(trial)
  )
  expect_identical(names(got), names(want))
  for (quantity in names(want)) {
    expect_lt(
      abs(got[[quantity]] - want[[quantity]]),
      1e-10,
      label = paste("difference of", quantity)
    )
  }
  expect_gt(abs(got[["rd_with"]] - got[["rd_without"]]), 1e-6)
})

# The risk and the person-time of one person-trial over 52 weeks, from the
# powers of a transition matrix. The states are: untreated, treated, event.
.per_reference <- function(start_on, event_off, event_on, stop, begin) {
  outcome <- rbind(
    c(1 - event_off, 0, event_off),
    c(0, 1 - event_on, event_on),
    c(0, 0, 1)
  )
  switch <- rbind(c(1 - begin, begin, 0), c(stop, 1 - stop, 0), c(0, 0, 1))
  state <- c(1 - start_on, start_on, 0)
  time <- 0
  for (week in 1:52) {
    if (week > 1) {
      state <- drop(state %*% switch)
    }
    time <- time + sum(state[1:2])
    state <- drop(state %*% outcome)
  }
  return(c(risk = state[3], time = time))
}

test_that("the truth is the exact contrast in the enrolled person-trials", {
  for (situation in .PER_SITUATIONS) {
    cfg <- per_config(situation)
    set.seed(3L)
    people <- per_people(cfg, 600L)
    p <- per_probs(cfg, people)
    for (estimand in c("itt", "pp")) {
      # Per-protocol: treatment never changes, also not at time zero.
      switching <- as.numeric(estimand == "itt")
      arm <- lapply(1:0, function(a) {
        return(vapply(
          seq_len(nrow(people)),
          function(i) {
            return(.per_reference(
              abs(a - switching * p$zero[i]),
              p$event_off[i],
              p$event_on[i],
              switching * p$stop[i],
              switching * p$begin[i]
            ))
          },
          numeric(2)
        ))
      })
      mean_of <- lapply(arm, rowMeans)
      want <- mean_of[[1]][[1]] - mean_of[[2]][[1]]
      got <- per_truth(situation, estimand, n = 600L, copies = 1L, seed = 3L)
      expect_identical(got$quantity, "rd")
      expect_lt(
        max(abs(got$value - want)),
        1e-10,
        label = paste("error of the truth,", situation, estimand)
      )
    }
  }
})

test_that("the truth has the population of a replicate", {
  for (situation in .PER_SITUATIONS) {
    one <- per_counts(per_config(situation), .PER_N)
    for (copies in .PER_COPIES_TRUTH) {
      many <- per_counts(per_config(situation), .PER_N, copies)
      expect_identical(many$initiators, copies * one$initiators)
      expect_identical(many$comparators, copies * one$comparators)
      expect_gte(sum(many$initiators, many$comparators), 2e6)
    }
  }
})

test_that("the standard error of a mean uses the variance within the strata", {
  # Two strata of two: variances 2 and 8.
  expect_equal(
    .per_se_of_mean(c(1, 3, 10, 14), c("a", "a", "b", "b")),
    sqrt(2 * 2 + 2 * 8) / 4
  )
  # A stratum of one: its squared distance from the mean of all, 14 / 3.
  expect_equal(
    .per_se_of_mean(c(1, 3, 10), c("a", "a", "b")),
    sqrt(2 * 2 + (10 - 14 / 3)^2) / 3
  )
})

# 4,000 truths of 5,200 person-trials each. The relative standard error of an
# empirical standard deviation is then 1 / sqrt(2 * 3999) = 1.1%. The standard
# error of the RD uses the strata of the design.
test_that("the standard error of the truth equals the spread of repeated truths", {
  for (estimand in c("itt", "pp")) {
    truths <- val_map(4000L, cores = val_cores(4L), FUN = function(r) {
      return(per_truth(
        "effect",
        estimand,
        n = 5200L,
        copies = 1L,
        seed = 600000L + r
      ))
    })
    # `split()`, because a loop variable `quantity` inside `[` would be hidden
    # by the column of that name.
    parts <- split(truths, truths$quantity)
    expect_identical(names(parts), "rd")
    for (target in names(parts)) {
      one <- parts[[target]]
      expect_identical(nrow(one), 4000L)
      ratio <- sqrt(mean(one$se^2)) / stats::sd(one$value)
      expect_lt(
        abs(ratio - 1),
        0.06,
        label = paste(
          "relative error of the standard error,",
          estimand,
          target
        )
      )
    }
  }
})

test_that("the summary and the paired differences are those of the replicates", {
  reps <- data.table::CJ(
    situation = "none",
    estimand = "itt",
    weight = "untruncated",
    seed = 1:2,
    quantity = c("rd_with", "rd_without")
  )
  data.table::set(reps, j = "estimate", value = c(1, 2, 3, 8))
  truth <- data.table::data.table(
    situation = "none",
    estimand = "itt",
    kind = "truth",
    quantity = "rd",
    value = 1.5,
    se = 0.5
  )
  s <- per_summary(reps, truth)
  s <- s[s$quantity == "rd_with", ]
  # Estimates 1 and 3: mean 2, variance 2. The truth adds 0.5^2.
  expect_equal(c(s$bias, s$sd), c(0.5, sqrt(2)))
  expect_equal(s$mc_se, sqrt(2 / 2 + 0.5^2))
  expect_equal(s$z, 0.5 / sqrt(1.25))
  pairs <- per_paired(reps)
  expect_equal(pairs$mean_difference, -3)
  expect_equal(pairs$largest_absolute, 5)
})

test_that("in mix, the period in the weights removes the bias of the RD", {
  reps <- per_replicates(
    "mix",
    R = 200L,
    estimands = "itt",
    seed0 = 513000L,
    weights = "untruncated",
    cores = val_cores(4L)
  )
  s <- per_summary(reps, per_truth("mix", "itt"))
  without <- s[s$quantity == "rd_without", ]
  with <- s[s$quantity == "rd_with", ]
  expect_identical(c(without$R, with$R), c(200L, 200L))
  expect_gt(
    abs(without$bias),
    3 * without$mc_se,
    label = "|bias| of the RD without the period in the weights"
  )
  expect_lt(
    abs(with$bias),
    3 * with$mc_se,
    label = "|bias| of the RD with the period in the weights"
  )
  expect_lt(
    abs(with$bias),
    max(0.1 * abs(with$truth), 0.0002),
    label = "|bias| of the RD with the period in the weights, by size"
  )
})

test_that("in none, the RDs agree", {
  reps <- per_replicates(
    "none",
    R = 8L,
    estimands = "itt",
    seed0 = 511000L,
    weights = "untruncated",
    cores = val_cores(4L)
  )
  wide <- data.table::dcast(reps, seed ~ quantity, value.var = "estimate")
  expect_identical(nrow(wide), 8L)
  expect_lt(mean(abs(wide$rd_with - wide$rd_without)), 0.0002)
})
