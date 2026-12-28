# The risk difference and the risk ratio in each level of a subgroup, the
# contrasts between the levels, and the test of effect modification.
#
# This file pins:
#
# 1. each level has the estimate of `$risk_difference()` on its own rows;
# 2. every level uses one draw of persons;
# 3. the intervals, the contrasts, the covariance and the Wald test equal
#    separate code on the stored counts;
# 4. the levels, a missing level and a single level;
# 5. the status of a level without an estimate, and of a withheld test;
# 6. the balance of each level;
# 7. the names of the user mask no local variable;
# 8. a known truth comes back in simulated data;
# 9. s3, the minimum-events rule and `$get_subgroups()`;
# 10. what the methodology says.

skip_if_not_installed("data.table")
skip_if_not_installed("withr")

# ---------------------------------------------------------------------------
# Fixtures
# ---------------------------------------------------------------------------

# The rows of `d` where `keep` is TRUE. The index is made outside `[`, because a
# name inside `[.data.table` can be a column of the table.
sg_rows <- function(d, keep) {
  .tte_rows <- which(keep)
  return(d[.tte_rows])
}

# A copy of `d` with the column `nm` set to `value`.
sg_set <- function(d, nm, value) {
  d <- data.table::copy(d)
  data.table::set(d, j = nm, value = value)
  return(d)
}

# A panel with one row per person-trial interval of 4 weeks, to week 24. A person
# has 1 to 3 person-trials, and in a later one she can be in another arm and in
# another level. Weights change over time.
sg_panel <- function(n = 400L, seed = 1L, levels = c("a", "b", "c"), h = 0.03) {
  withr::local_seed(seed, .rng_kind = "Mersenne-Twister")
  n_trial <- sample(1:3, n, replace = TRUE)
  id <- rep(seq_len(n), n_trial)
  k <- sequence(n_trial)
  m <- length(id)
  age <- round(stats::rnorm(n, 50, 6))[id] + k
  home <- sample(levels, n, replace = TRUE)
  level <- ifelse(
    k > 1L & stats::runif(m) < 0.4,
    sample(levels, m, replace = TRUE),
    home[id]
  )
  exposed <- stats::runif(m) < stats::plogis((age - 52) / 10)
  hazard <- h *
    exp((age - 50) / 40) *
    ifelse(exposed, c(0.5, 0.9, 1.4)[match(level, levels)], 1)
  first <- function(p) stats::rgeom(m, p) + 1L
  outcome <- first(pmin(hazard, 0.9))
  death <- first(0.012)
  lost <- first(0.03)
  stop <- pmin(outcome, death, lost, 6L)
  trial <- data.table::data.table(
    id = sprintf("p%04d", id),
    trial = sprintf("p%04d.%d", id, k),
    enrollment_period_id = k + (id %% 3L),
    exposed = exposed,
    sg = level,
    sex = id %% 2L == 0L,
    age = age,
    smoke = sample(c("no", "ex", "yes"), m, replace = TRUE, c(5, 2, 3)),
    base = exp(stats::rnorm(m, 0, 0.3))
  )
  .tte_rows <- row <- rep(seq_len(m), stop)
  j <- sequence(stop)
  d <- trial[.tte_rows]
  last <- j == stop[row]
  new <- list(
    tstart = (j - 1L) * 4L,
    tstop = j * 4L,
    event = as.integer(last & outcome[row] == stop[row]),
    event_death = as.integer(
      last & death[row] == stop[row] & outcome[row] > stop[row]
    ),
    person_weeks = 4,
    w0 = d$base * exp(stats::rnorm(length(row), 0, 0.1))
  )
  for (nm in names(new)) {
    data.table::set(d, j = nm, value = new[[nm]])
  }
  data.table::set(d, j = "base", value = NULL)
  return(d[])
}

SG_ROLES <- c(
  person_id_var = "id",
  id_var = "trial",
  treatment_var = "exposed",
  tstart_var = "tstart",
  tstop_var = "tstop"
)

sg_design <- function(roles = SG_ROLES, confounders = c("age", "smoke")) {
  design <- TTEDesign$new(
    person_id_var = roles[["person_id_var"]],
    id_var = roles[["id_var"]],
    treatment_var = roles[["treatment_var"]],
    outcome_vars = "stroke",
    confounder_vars = confounders,
    follow_up_time = 24L
  )
  design$tstart_var <- roles[["tstart_var"]]
  design$tstop_var <- roles[["tstop_var"]]
  return(design)
}

sg_trial <- function(d, design = sg_design()) {
  return(TTEEnrollment$new(data.table::copy(d), design, data_level = "trial"))
}

sg_run <- function(d, var = "sg", n_boot = 60L, seed = 3L, ...) {
  return(sg_trial(d)$rd_by_subgroup("w0", var, n_boot, seed, ...))
}

# `$rd_by_subgroup()` with the counts of person-trials that each call of
# `.tte_rd_curve()` applied. `counts` holds one matrix per level, with one row per
# replicate and one named column per person-trial.
sg_recorded <- function(d, var = "sg", n_boot = 60L, seed = 3L) {
  real <- swereg:::.tte_rd_curve
  counts <- list()
  testthat::local_mocked_bindings(
    .tte_rd_curve = function(data, ...) {
      curve <- real(data = data, ..., keep_mult = TRUE)
      m <- attr(curve, "mult_intervention")
      stopifnot(identical(m, attr(curve, "mult_comparator")))
      colnames(m) <- levels(factor(data[["trial"]]))
      counts[[length(counts) + 1L]] <<- m
      return(curve)
    },
    .package = "swereg"
  )
  out <- sg_run(d, var, n_boot, seed)
  return(list(out = out, counts = counts))
}

# The risk of the outcome in one arm at the end of follow-up, with plain loops.
sg_plain_risk <- function(d, count) {
  alive <- 1
  risk <- 0
  w <- d$w0 * count
  for (t in sort(unique(d$tstop))) {
    y <- sum(w[d$tstart < t & t <= d$tstop])
    if (y <= 0) {
      return(NA_real_)
    }
    h <- sum(w[d$tstop == t & d$event == 1L]) / y
    h_death <- sum(w[d$tstop == t & d$event_death == 1L]) / y
    risk <- risk + alive * h
    alive <- alive * (1 - h - h_death)
  }
  return(risk)
}

# The two risks of one level for the counts of persons `count`, a named vector.
sg_plain_level <- function(d, level, count) {
  x <- sg_rows(d, d$sg == level)
  n <- count[x$id]
  return(c(
    intervention = sg_plain_risk(sg_rows(x, x$exposed), n[x$exposed]),
    comparator = sg_plain_risk(sg_rows(x, !x$exposed), n[!x$exposed])
  ))
}

# The counts of persons of one replicate, from the counts of the person-trials of
# every level.
sg_person_counts <- function(counts, b) {
  all <- unlist(lapply(counts, function(m) return(m[b, ])))
  names(all) <- unlist(lapply(counts, colnames))
  person <- sub("[.][0-9]$", "", names(all))
  out <- all[!duplicated(person)]
  names(out) <- unique(person)
  return(out)
}

# Point estimates and replicates of each level, from separate code. The first
# dimension is the level.
SG_CACHE <- new.env(parent = emptyenv())
sg_pair <- function(k = 3L) {
  key <- paste0("k", k)
  if (is.null(SG_CACHE[[key]])) {
    levels <- c("a", "b", "c")[seq_len(k)]
    d <- sg_panel(levels = levels)
    got <- sg_recorded(d)
    one <- function(count) {
      return(t(vapply(
        levels,
        function(lv) return(sg_plain_level(d, lv, count)),
        numeric(2)
      )))
    }
    ids <- unique(d$id)
    point <- one(stats::setNames(rep(1L, length(ids)), ids))
    boot <- vapply(
      seq_len(nrow(got$counts[[1]])),
      function(b) return(one(sg_person_counts(got$counts, b))),
      point
    )
    SG_CACHE[[key]] <- list(
      d = d,
      out = got$out,
      counts = got$counts,
      levels = levels,
      point = point,
      rd = point[, 1] - point[, 2],
      rr = point[, 1] / point[, 2],
      rd_boot = t(boot[, 1, ] - boot[, 2, ]),
      rr_boot = t(boot[, 1, ] / boot[, 2, ])
    )
  }
  return(SG_CACHE[[key]])
}

sg_bound <- function(boot, p) {
  return(unname(apply(boot, 2L, stats::quantile, p, names = FALSE)))
}


# ---------------------------------------------------------------------------
# 1 and 2. The levels and the shared draw
# ---------------------------------------------------------------------------

# One column of the table, and the same column of `$risk_difference()` on the rows
# of each level, at the end of follow-up.
sg_on_rows <- function(nm) {
  d <- sg_panel()
  out <- sg_run(d, n_boot = 2L)
  want <- vapply(
    c("a", "b", "c"),
    function(lv) {
      one <- sg_trial(sg_rows(d, d$sg == lv))
      return(utils::tail(one$risk_difference("w0", n_boot = 2)[[nm]], 1L))
    },
    numeric(1)
  )
  return(list(got = out[[nm]], want = unname(want)))
}

test_that("the intervention risk of a level is that of risk_difference() on its rows", {
  x <- sg_on_rows("risk_intervention")
  expect_equal(x$got, x$want, tolerance = 1e-12)
  expect_identical(anyDuplicated(x$want), 0L)
})

test_that("the comparator risk of a level is that of risk_difference() on its rows", {
  x <- sg_on_rows("risk_comparator")
  expect_equal(x$got, x$want, tolerance = 1e-12)
  expect_identical(anyDuplicated(x$want), 0L)
})

test_that("the risk difference of a level is that of risk_difference() on its rows", {
  x <- sg_on_rows("rd")
  expect_equal(x$got, x$want, tolerance = 1e-12)
  expect_gt(diff(range(x$want)), 0.02)
})

test_that("the risk ratio of a level is that of risk_difference() on its rows", {
  x <- sg_on_rows("rr")
  expect_equal(x$got, x$want, tolerance = 1e-12)
  expect_gt(diff(range(x$want)), 0.2)
})

test_that("a level whose follow-up ends early keeps its latest risk", {
  d <- sg_panel()
  d <- sg_rows(d, d$sg != "b" | d$tstop <= 12)
  out <- sg_run(d, n_boot = 2L)
  one <- sg_trial(sg_rows(d, d$sg == "b"))$risk_difference("w0", n_boot = 2)
  expect_equal(out$rd[2], one$rd[one$tstop == 12], tolerance = 1e-12)
  expect_identical(max(one$tstop), 12L)
})

test_that("a person in two levels has the same count in both", {
  x <- sg_pair()
  person <- lapply(x$counts, function(m) sub("[.][0-9]$", "", colnames(m)))
  for (pair in list(c(1L, 2L), c(1L, 3L), c(2L, 3L))) {
    shared <- intersect(person[[pair[1]]], person[[pair[2]]])
    in_first <- x$counts[[pair[1]]][, match(shared, person[[pair[1]]])]
    in_second <- x$counts[[pair[2]]][, match(shared, person[[pair[2]]])]
    expect_identical(unname(in_first), unname(in_second), info = "pair")
    expect_gt(length(shared), 20L)
    expect_gt(stats::sd(in_first), 0.5)
  }
})

test_that("each replicate draws as many persons as have a known level", {
  d <- sg_panel()
  # Twenty persons have a missing level in every person-trial.
  gone <- unique(d$id)[1:20]
  d <- sg_set(d, "sg", ifelse(d$id %in% gone, NA, d$sg))
  x <- sg_recorded(d)
  total <- vapply(
    seq_len(60L),
    function(b) return(sum(sg_person_counts(x$counts, b))),
    integer(1)
  )
  expect_identical(total, rep(380L, 60L))
})

test_that("the replicates of one level differ from each other", {
  m <- sg_pair()$counts[[1]]
  expect_identical(anyDuplicated(m), 0L)
})

test_that("a replicate gives the same counts when it is asked for again", {
  withr::local_seed(1)
  counts <- swereg:::.tte_rd_sg_counts(letters)
  early <- counts(1:3)
  late <- counts(4:6)
  expect_identical(counts(1:3), early)
  expect_identical(counts(c(5L, 2L)), rbind(late[2, ], early[2, ]))
  # A new replicate after a repeated one is a new draw.
  expect_false(any(apply(rbind(early, late), 1, identical, counts(7L)[1, ])))
  expect_identical(colnames(early), letters)
  expect_identical(rowSums(early), rep(26, 3))
})


# ---------------------------------------------------------------------------
# 3. The replicates, the contrasts and the test, against separate code
# ---------------------------------------------------------------------------

test_that("the replicates of the risk difference equal separate code", {
  x <- sg_pair()
  expect_equal(attr(x$out, "rd_boot"), x$rd_boot, tolerance = 1e-12)
})

test_that("the replicates of the risk ratio equal separate code", {
  x <- sg_pair()
  expect_equal(attr(x$out, "rr_boot"), x$rr_boot, tolerance = 1e-12)
})

test_that("the lower bound of the risk difference of each level equals separate code", {
  x <- sg_pair()
  expect_equal(x$out$rd_lo, sg_bound(x$rd_boot, 0.025), tolerance = 1e-12)
})

test_that("the upper bound of the risk difference of each level equals separate code", {
  x <- sg_pair()
  expect_equal(x$out$rd_hi, sg_bound(x$rd_boot, 0.975), tolerance = 1e-12)
})

test_that("the lower bound of the risk ratio of each level equals separate code", {
  x <- sg_pair()
  expect_equal(x$out$rr_lo, sg_bound(x$rr_boot, 0.025), tolerance = 1e-12)
})

test_that("the upper bound of the risk ratio of each level equals separate code", {
  x <- sg_pair()
  expect_equal(x$out$rr_hi, sg_bound(x$rr_boot, 0.975), tolerance = 1e-12)
})

test_that("the difference between two risk differences equals separate code", {
  x <- sg_pair()
  want <- c(NA, unname(x$rd[2:3] - x$rd[1]))
  expect_equal(x$out$rd_diff, want, tolerance = 1e-12)
})

# The paired replicates of the contrasts, from the replicates of separate code.
sg_paired <- function(x) {
  return(list(
    diff = x$rd_boot[, -1, drop = FALSE] - x$rd_boot[, 1],
    ratio = x$rr_boot[, -1, drop = FALSE] / x$rr_boot[, 1]
  ))
}

test_that("rd_diff_boot holds the paired replicates of each difference", {
  x <- sg_pair()
  want <- sg_paired(x)$diff
  expect_equal(attr(x$out, "rd_diff_boot"), want, tolerance = 1e-12)
  expect_identical(dim(want), c(60L, 2L))
})

test_that("rr_ratio_boot holds the paired replicates of each ratio", {
  x <- sg_pair()
  want <- sg_paired(x)$ratio
  expect_equal(attr(x$out, "rr_ratio_boot"), want, tolerance = 1e-12)
  expect_identical(dim(want), c(60L, 2L))
})

test_that("the lower bound of the difference comes from paired replicates", {
  x <- sg_pair()
  want <- c(NA, sg_bound(sg_paired(x)$diff, 0.025))
  expect_equal(x$out$rd_diff_lo, want, tolerance = 1e-12)
})

test_that("the upper bound of the difference comes from paired replicates", {
  x <- sg_pair()
  want <- c(NA, sg_bound(sg_paired(x)$diff, 0.975))
  expect_equal(x$out$rd_diff_hi, want, tolerance = 1e-12)
})

test_that("the ratio of the risk ratios equals separate code", {
  x <- sg_pair()
  want <- c(NA, unname(x$rr[2:3] / x$rr[1]))
  expect_equal(x$out$rr_ratio, want, tolerance = 1e-12)
})

test_that("the lower bound of the ratio of the risk ratios comes from paired replicates", {
  x <- sg_pair()
  want <- c(NA, sg_bound(sg_paired(x)$ratio, 0.025))
  expect_equal(x$out$rr_ratio_lo, want, tolerance = 1e-12)
})

test_that("the upper bound of the ratio of the risk ratios comes from paired replicates", {
  x <- sg_pair()
  want <- c(NA, sg_bound(sg_paired(x)$ratio, 0.975))
  expect_equal(x$out$rr_ratio_hi, want, tolerance = 1e-12)
})

test_that("the first level is the reference, and the contrasts have a status", {
  x <- sg_pair()$out
  expect_identical(x$rd_diff_status, c("reference level", "ok", "ok"))
  expect_identical(x$rr_ratio_status, c("reference level", "ok", "ok"))
})

# The covariance of paired replicates, by its definition.
sg_plain_cov <- function(boot) {
  out <- matrix(0, ncol(boot), ncol(boot))
  for (i in seq_len(ncol(boot))) {
    for (j in seq_len(ncol(boot))) {
      out[i, j] <- sum(
        (boot[, i] - mean(boot[, i])) * (boot[, j] - mean(boot[, j]))
      ) /
        (nrow(boot) - 1)
    }
  }
  return(out)
}

test_that("the covariance of the differences equals that of paired replicates", {
  x <- sg_pair()
  want <- sg_plain_cov(sg_paired(x)$diff)
  expect_equal(unname(attr(x$out, "rd_diff_cov")), want, tolerance = 1e-12)
  # The two differences share the first level.
  expect_gt(stats::cov2cor(want)[1, 2], 0.2)
})

# The statistic for 3 levels, with the inverse of a 2 by 2 matrix written out.
sg_plain_wald <- function(x) {
  d <- unname(x$rd[-1] - x$rd[1])
  v <- sg_plain_cov(sg_paired(x)$diff)
  if (length(d) == 1L) {
    return(d^2 / v[1, 1])
  }
  det <- v[1, 1] * v[2, 2] - v[1, 2]^2
  return(
    (d[1]^2 * v[2, 2] - 2 * d[1] * d[2] * v[1, 2] + d[2]^2 * v[1, 1]) / det
  )
}

test_that("the Wald statistic of 3 levels equals separate code", {
  x <- sg_pair(3L)
  expect_equal(x$out$em_statistic, rep(sg_plain_wald(x), 3), tolerance = 1e-12)
})

test_that("the Wald statistic of 2 levels equals separate code", {
  x <- sg_pair(2L)
  expect_equal(x$out$em_statistic, rep(sg_plain_wald(x), 2), tolerance = 1e-12)
})

test_that("the degrees of freedom are one fewer than the levels", {
  expect_identical(sg_pair(3L)$out$em_df, rep(2L, 3))
  expect_identical(sg_pair(2L)$out$em_df, 1L + integer(2))
})

test_that("the p-value of 3 levels equals separate code", {
  x <- sg_pair(3L)
  # The chi-squared tail with 2 degrees of freedom has a closed form.
  want <- exp(-sg_plain_wald(x) / 2)
  expect_equal(x$out$em_pvalue, rep(want, 3), tolerance = 1e-12)
  expect_identical(x$out$em_status, rep("ok", 3))
})

test_that("the p-value of 2 levels equals separate code", {
  x <- sg_pair(2L)
  # With 1 degree of freedom it is the two-sided normal tail.
  want <- 2 * stats::pnorm(-sqrt(sg_plain_wald(x)))
  expect_equal(x$out$em_pvalue, rep(want, 2), tolerance = 1e-12)
  expect_identical(x$out$em_status, rep("ok", 2))
})

test_that("the order of the levels does not change the test", {
  d <- sg_panel()
  turned <- sg_set(d, "sg", factor(d$sg, levels = c("c", "a", "b")))
  got <- sg_run(turned)
  expect_equal(got$em_statistic, sg_run(d)$em_statistic, tolerance = 1e-10)
  expect_identical(got$level, c("c", "a", "b"))
})

test_that("conf_level sets the level of every interval", {
  x <- sg_pair()
  out <- sg_run(x$d, conf_level = 0.8)
  boot <- sg_paired(x)
  expect_equal(out$rd_diff_lo[-1], sg_bound(boot$diff, 0.1), tolerance = 1e-12)
  expect_equal(out$rd_hi, sg_bound(x$rd_boot, 0.9), tolerance = 1e-12)
  expect_equal(
    out$rr_ratio_hi[-1],
    sg_bound(boot$ratio, 0.9),
    tolerance = 1e-12
  )
  expect_identical(attr(out, "conf_level"), 0.8)
})

test_that("a seed repeats the draw and restores the stream of the caller", {
  d <- sg_panel(n = 120L)
  withr::local_seed(9)
  before <- .Random.seed
  one <- sg_run(d, n_boot = 5L)
  expect_identical(.Random.seed, before)
  expect_identical(sg_run(d, n_boot = 5L), one)
  # Without a seed, the stream of the caller gives the draw and moves on.
  first <- sg_run(d, n_boot = 5L, seed = NULL)
  second <- sg_run(d, n_boot = 5L, seed = NULL)
  expect_false(identical(attr(first, "rd_boot"), attr(second, "rd_boot")))
  withr::local_seed(9)
  expect_identical(sg_run(d, n_boot = 5L, seed = NULL), first)
})


# ---------------------------------------------------------------------------
# 4. The levels
# ---------------------------------------------------------------------------

# The table without the names of its levels, so two codings can be compared.
sg_unlabelled <- function(out) {
  return(lapply(
    stats::setNames(nm = setdiff(names(out), "level")),
    function(nm) return(out[[nm]])
  ))
}

test_that("a character subgroup has its levels in sorted order", {
  d <- sg_panel()
  out <- sg_run(d, n_boot = 5L)
  expect_identical(out$level, c("a", "b", "c"))
})

test_that("a factor uses the order of its levels and drops an unused one", {
  d <- sg_panel()
  f <- factor(d$sg, levels = c("a", "none", "b", "c"))
  out <- sg_run(sg_set(d, "sg", f), n_boot = 5L)
  expect_identical(out$level, c("a", "b", "c"))
  expect_equal(sg_unlabelled(out), sg_unlabelled(sg_run(d, n_boot = 5L)))
})

test_that("an integer subgroup sorts as a number", {
  d <- sg_panel()
  number <- c(a = 2L, b = 10L, c = 30L)[d$sg]
  out <- sg_run(sg_set(d, "sg", unname(number)), n_boot = 5L)
  expect_identical(out$level, c("2", "10", "30"))
  expect_equal(sg_unlabelled(out), sg_unlabelled(sg_run(d, n_boot = 5L)))
})

test_that("a logical subgroup has the levels FALSE and TRUE", {
  d <- sg_panel()
  out <- sg_run(d, "sex", n_boot = 5L)
  expect_identical(out$level, c("FALSE", "TRUE"))
  text <- sg_set(d, "sex", ifelse(d$sex, "y", "x"))
  expect_equal(sg_unlabelled(out), sg_unlabelled(sg_run(text, "sex", 5L)))
})

test_that("a person-trial with a missing level leaves the analysis", {
  d <- sg_panel()
  gone <- d$trial %in% unique(d$trial)[seq(3, 60, by = 3)]
  out <- sg_run(sg_set(d, "sg", ifelse(gone, NA, d$sg)), n_boot = 5L)
  without <- sg_run(sg_rows(d, !gone), n_boot = 5L)
  expect_identical(out$level, c("a", "b", "c"))
  for (nm in setdiff(names(out), "person_trials_missing")) {
    expect_identical(out[[nm]], without[[nm]], info = nm)
  }
})

test_that("the count of person-trials with a missing level is reported", {
  d <- sg_panel()
  gone <- d$trial %in% unique(d$trial)[seq(3, 60, by = 3)]
  out <- sg_run(sg_set(d, "sg", ifelse(gone, NA, d$sg)), n_boot = 2L)
  expect_identical(out$person_trials_missing, rep(20L, 3))
  expect_identical(sg_run(d, n_boot = 2L)$person_trials_missing, integer(3))
  # Rows are more than person-trials.
  expect_gt(sum(gone), 20L)
})

test_that("a subgroup with one level stops, as irr_by_subgroup() does", {
  d <- sg_panel(n = 60L)
  one <- sg_set(d, "sg", factor(rep("a", nrow(d)), levels = c("a", "b")))
  data.table::set(one, i = 1:5, j = "sg", value = NA)
  trial <- sg_trial(one)
  message_of <- function(run) tryCatch(run, error = conditionMessage)
  got <- message_of(trial$rd_by_subgroup("w0", "sg", 2L))
  expect_identical(got, message_of(trial$irr_by_subgroup("w0", "sg")))
  expect_match(got, "'sg' must have >= 2 non-NA levels", fixed = TRUE)
})

test_that("the level is the one at the recruiting week, not a later one", {
  d <- sg_panel()
  later <- sg_set(d, ".tte_entry__sg", d$sg)
  # The follow-up column has another value after the first interval.
  later <- sg_set(later, "sg", ifelse(d$tstart > 0, "z", d$sg))
  expect_identical(sg_run(later, n_boot = 5L), sg_run(d, n_boot = 5L))
})

test_that("persons and events are counted in each arm of a level", {
  d <- sg_panel()
  out <- sg_run(d, n_boot = 2L)
  cell <- function(arm, f) {
    return(vapply(
      c("a", "b", "c"),
      function(lv) return(f(sg_rows(d, d$sg == lv & d$exposed == arm))),
      integer(1),
      USE.NAMES = FALSE
    ))
  }
  persons <- function(x) length(unique(x$id))
  events <- function(x) sum(x$event)
  expect_identical(out$persons_intervention, cell(TRUE, persons))
  expect_identical(out$persons_comparator, cell(FALSE, persons))
  expect_identical(out$events_intervention, cell(TRUE, events))
  expect_identical(out$events_comparator, cell(FALSE, events))
})

test_that("bad input stops", {
  d <- sg_panel(n = 60L)
  stops <- function(..., weight = d$w0) {
    trial <- sg_trial(sg_set(d, "w0", weight))
    return(tryCatch(
      {
        trial$rd_by_subgroup(...)
        "no error"
      },
      error = conditionMessage
    ))
  }
  expect_match(stops("none", "sg", 2), "weight_col 'none' not found")
  expect_match(stops("w0", "none", 2), "subgroup_var 'none' not found")
  expect_match(stops("w0", "sg", 0), "n_boot must be a positive")
  expect_match(stops("w0", "sg", 2, 1, 95), "conf_level must be")
  expect_match(stops("w0", "sg", 2, weight = -1), "non-negative")
})


# ---------------------------------------------------------------------------
# 5. The statuses
# ---------------------------------------------------------------------------

SG_TEST <- c("em_statistic", "em_df", "em_pvalue")

# Whether all of `cols` are missing in the rows `i`.
sg_missing <- function(out, i, cols) {
  return(all(vapply(cols, function(nm) all(is.na(out[[nm]][i])), logical(1))))
}

SG_ESTIMATES <- c(
  "risk_intervention",
  "risk_comparator",
  "rd",
  "rd_lo",
  "rd_hi",
  "rr",
  "rr_lo",
  "rr_hi"
)

# The panel where level `lv` has no row in the arm `arm`.
sg_one_arm <- function(lv, arm) {
  d <- sg_panel()
  return(sg_rows(d, d$sg != lv | d$exposed != arm))
}

test_that("a level with one arm has no estimate, and its status names the empty arm", {
  out <- sg_run(sg_one_arm("b", TRUE), n_boot = 5L)
  expect_identical(out$interval_status[2], "no person in the intervention arm")
  expect_identical(out$rr_status[2], "no person in the intervention arm")
  expect_true(sg_missing(out, 2L, SG_ESTIMATES))
  expect_identical(out$persons_intervention[2], 0L)
  expect_gt(out$persons_comparator[2], 0L)
  other <- sg_run(sg_one_arm("b", FALSE), n_boot = 5L)
  expect_identical(other$interval_status[2], "no person in the comparator arm")
  # The other levels keep their estimates.
  expect_false(anyNA(out$rd[c(1, 3)]))
})

test_that("a level with one arm withholds the test and its own contrasts", {
  out <- sg_run(sg_one_arm("b", TRUE), n_boot = 5L)
  why <- "level b: no person in the intervention arm"
  expect_identical(out$em_status, rep(why, 3))
  expect_true(sg_missing(out, 1:3, SG_TEST))
  expect_identical(out$rd_diff_status, c("reference level", why, "ok"))
  expect_identical(out$rr_ratio_status, c("reference level", why, "ok"))
  expect_true(sg_missing(out, 2L, c("rd_diff", "rd_diff_lo", "rd_diff_hi")))
  expect_true(sg_missing(out, 2L, c("rr_ratio", "rr_ratio_lo", "rr_ratio_hi")))
  expect_false(anyNA(out$rd_diff_lo[3]))
})

test_that("a first level with one arm withholds every contrast", {
  out <- sg_run(sg_one_arm("a", FALSE), n_boot = 5L)
  why <- "level a: no person in the comparator arm"
  expect_identical(out$rd_diff_status, c("reference level", why, why))
  expect_identical(out$rr_ratio_status, c("reference level", why, why))
  expect_true(sg_missing(out, 1:3, c("rd_diff", "rr_ratio")))
})

# The panel where level c has no event in the arm `arm`.
sg_no_event <- function(arm) {
  d <- sg_panel()
  quiet <- d$sg == "c" & d$exposed == arm
  return(sg_set(d, "event", ifelse(quiet, 0L, d$event)))
}

test_that("a level without an event in one arm has a status and no interval", {
  out <- sg_run(sg_no_event(FALSE), n_boot = 20L)
  expect_identical(out$interval_status[3], "zero-event arm")
  expect_identical(out$rr_status[3], "no event in the comparator arm")
  expect_true(sg_missing(out, 3L, c("rd_lo", "rd_hi", "rr", "rr_lo", "rr_hi")))
  # The risk difference itself stays, as in `$risk_difference()`.
  expect_equal(out$rd[3], out$risk_intervention[3], tolerance = 1e-12)
  other <- sg_run(sg_no_event(TRUE), n_boot = 20L)
  expect_identical(other$rr_status[3], "no event in the intervention arm")
})

test_that("a level without an event in one arm withholds the test", {
  out <- sg_run(sg_no_event(FALSE), n_boot = 20L)
  expect_identical(out$em_status, rep("level c: zero-event arm", 3))
  expect_true(sg_missing(out, 1:3, SG_TEST))
})

test_that("a level without an event in one arm has no interval of its contrasts", {
  out <- sg_run(sg_no_event(FALSE), n_boot = 20L)
  expect_identical(out$rd_diff_status[2:3], c("ok", "level c: zero-event arm"))
  expect_identical(
    out$rr_ratio_status[2:3],
    c("ok", "level c: no event in the comparator arm")
  )
  expect_true(sg_missing(out, 3L, c("rd_diff_lo", "rd_diff_hi", "rr_ratio")))
  expect_equal(out$rd_diff[3], out$rd[3] - out$rd[1], tolerance = 1e-12)
})

test_that("a level that is empty in more than 5% of the replicates withholds the test", {
  d <- sg_panel()
  # Two persons are left in the comparator arm of level c, one with an event.
  arm <- sg_rows(d, d$sg == "c" & !d$exposed)
  keep <- c(arm$trial[arm$event == 1L][1], arm$trial[arm$event == 0L][1])
  d <- sg_rows(d, d$sg != "c" | d$exposed | d$trial %in% keep)
  out <- sg_run(d, n_boot = 100L)
  share <- mean(is.na(attr(out, "rd_boot")[, 3]))
  expect_gt(share, 0.05)
  expect_identical(
    out$em_status,
    rep("too few replicates with a difference", 3)
  )
  expect_true(sg_missing(out, 1:3, SG_TEST))
  expect_identical(
    out$rd_diff_status[3],
    "too few replicates with a difference"
  )
  expect_true(sg_missing(out, 3L, c("rd_diff_lo", "rd_diff_hi")))
})

# 100 replicates of 2 differences, where `n` of the second one are missing.
sg_boot <- function(n = 0L) {
  withr::local_seed(4)
  boot <- matrix(stats::rnorm(200), 100L, 2L)
  boot[seq_len(n), 2L] <- NA_real_
  return(boot)
}

test_that("exactly 5% of the replicates without a difference keep the test", {
  test <- function(n) {
    return(swereg:::.tte_rd_sg_test(c(1, 2), sg_boot(n), NA_character_))
  }
  expect_identical(test(5L)$em_status, "ok")
  expect_identical(test(6L)$em_status, "too few replicates with a difference")
  expect_true(is.na(test(6L)$em_statistic))
  # The covariance uses the complete replicates only.
  expect_equal(
    test(5L)$covariance,
    sg_plain_cov(sg_boot()[-(1:5), ]),
    tolerance = 1e-12
  )
})

test_that("exactly 5% of the replicates without a difference keep the interval", {
  status <- function(n) {
    boot <- cbind(0, sg_boot(n)[, 2])
    out <- swereg:::.tte_rd_sg_differences(
      c(0, 1),
      boot,
      c("ok", "ok"),
      c("a", "b"),
      0.95
    )
    return(out[c("rd_diff_status", "rd_diff_lo")])
  }
  expect_identical(status(5L)$rd_diff_status[2], "ok")
  expect_identical(
    status(6L)$rd_diff_status[2],
    "too few replicates with a difference"
  )
  expect_true(is.na(status(6L)$rd_diff_lo[2]))
})

test_that("a covariance that is not of full rank withholds the test", {
  test <- function(boot) {
    out <- swereg:::.tte_rd_sg_test(c(1, 2), boot, NA_character_)
    expect_true(is.na(out$em_statistic))
    expect_true(is.na(out$em_pvalue))
    return(out$em_status)
  }
  boot <- sg_boot()
  why <- "covariance not of full rank"
  expect_identical(test(cbind(boot[, 1], -3 * boot[, 1])), why)
  # No spread, and a spread that is rounding.
  expect_identical(test(cbind(boot[, 1], 7)), why)
  expect_identical(test(cbind(boot[, 1], 7 + 1e-15 * boot[, 2])), why)
  # One replicate has no covariance.
  expect_identical(test(boot[1, , drop = FALSE]), why)
})

test_that("a small covariance of full rank keeps the test", {
  test <- function(scale) {
    return(swereg:::.tte_rd_sg_test(
      c(1, 2) * scale,
      sg_boot() * scale,
      NA_character_
    ))
  }
  expect_identical(test(1e-7)$em_status, "ok")
  expect_equal(
    test(1e-7)$em_statistic,
    test(1)$em_statistic,
    tolerance = 1e-10
  )
})

test_that("two replicates cannot test three levels", {
  out <- sg_run(sg_panel(), n_boot = 2L)
  expect_identical(out$em_status, rep("covariance not of full rank", 3))
  expect_true(sg_missing(out, 1:3, SG_TEST))
})

test_that("two risk differences closer than 1e-12 have a difference of 0", {
  one <- function(rd, boot = matrix(rep(rd, each = 4), 4)) {
    return(swereg:::.tte_rd_sg_differences(
      rd,
      boot,
      c("ok", "ok"),
      c("a", "b"),
      0.95
    ))
  }
  # 0.3 - 0.2 and 0.1 differ by rounding.
  expect_identical(one(c(0.3 - 0.2, 0.1))$rd_diff[2], 0)
  expect_false(0.3 - 0.2 == 0.1)
  expect_identical(one(c(0, 9e-13))$rd_diff[2], 0)
  expect_identical(one(c(9e-13, 0))$rd_diff[2], 0)
  expect_identical(one(c(0, 1.1e-12))$rd_diff[2], 1.1e-12)
})

test_that("two risk differences closer than 1e-12 have a difference of 0 in a replicate", {
  boot <- cbind(c(0.3 - 0.2, 0, 0, 9e-13), c(0.1, 9e-13, 1.1e-12, 0))
  out <- swereg:::.tte_rd_sg_differences(
    c(0, 0.1),
    boot,
    c("ok", "ok"),
    c("a", "b"),
    0.95
  )
  expect_identical(out$boot[, 1], c(0, 0, 1.1e-12, 0))
})

# The ratio of two risk ratios of 2, for the replicates `a` and `b`.
sg_ratio <- function(a, b, status = c("ok", "ok")) {
  return(swereg:::.tte_rd_sg_ratios(
    c(2, 2),
    cbind(a, b),
    status,
    c("a", "b"),
    0.95
  ))
}

test_that("an infinite bound removes the interval of the ratio of the risk ratios", {
  out <- sg_ratio(rep(2, 100), c(rep(2, 90), rep(Inf, 10)))
  expect_identical(out$rr_ratio_status[2], "no finite interval")
  expect_true(is.na(out$rr_ratio_lo[2]) && is.na(out$rr_ratio_hi[2]))
  expect_identical(out$rr_ratio[2], 1)
})

test_that("more than 5% of the replicates without a ratio removes its interval", {
  # An infinite risk ratio in both levels gives no ratio.
  one <- function(n) {
    x <- c(rep(Inf, n), rep(2, 100 - n))
    return(sg_ratio(x, x))
  }
  expect_identical(one(5)$rr_ratio_status[2], "ok")
  expect_identical(
    one(6)$rr_ratio_status[2],
    "too few replicates with a ratio"
  )
  expect_true(is.na(one(6)$rr_ratio_lo[2]) && is.na(one(6)$rr_ratio_hi[2]))
})


# ---------------------------------------------------------------------------
# 6. The balance
# ---------------------------------------------------------------------------

# The absolute standardised mean difference by its definition. The variance of a
# number has the correction for reliability weights that Table 1 uses.
sg_plain_smd <- function(x, w, arm) {
  if (is.numeric(x)) {
    m <- function(i) sum(w[i] * x[i]) / sum(w[i])
    v <- function(i) {
      return(
        sum(w[i] * (x[i] - m(i))^2) / (sum(w[i]) - sum(w[i]^2) / sum(w[i]))
      )
    }
    return(abs(m(arm) - m(!arm)) / sqrt((v(arm) + v(!arm)) / 2))
  }
  # A category: the first k - 1 shares and their average covariance.
  keep <- utils::head(sort(unique(x)), -1L)
  p <- function(i) {
    return(vapply(keep, function(v) sum(w[i & x == v]) / sum(w[i]), numeric(1)))
  }
  s <- function(q) diag(q, length(q)) - q %*% t(q)
  d <- p(arm) - p(!arm)
  v <- (s(p(arm)) + s(p(!arm))) / 2
  return(sqrt(drop(t(d) %*% solve(v) %*% d)))
}

# Each variable of each level, from separate code, at time zero.
sg_plain_balance <- function(
  d,
  vars = c("age", "smoke", "enrollment_period_id")
) {
  entry <- sg_rows(d, d$tstart == 0)
  return(vapply(
    c("a", "b", "c"),
    function(lv) {
      x <- sg_rows(entry, entry$sg == lv)
      return(vapply(
        vars,
        function(v) return(sg_plain_smd(x[[v]], x$w0, x$exposed)),
        numeric(1)
      ))
    },
    numeric(length(vars))
  ))
}

# Panels in which another kind of variable has the largest difference.
sg_balance_panels <- function() {
  d <- sg_panel()
  return(list(
    number = d,
    category = sg_set(
      d,
      "smoke",
      ifelse(d$exposed & d$age %% 3 > 0, "yes", d$smoke)
    ),
    period = sg_set(
      d,
      "enrollment_period_id",
      d$enrollment_period_id + 3L * d$exposed
    )
  ))
}

test_that("the largest weighted difference of each level equals separate code", {
  for (kind in names(sg_balance_panels())) {
    d <- sg_balance_panels()[[kind]]
    out <- sg_run(d, n_boot = 2L)
    want <- sg_plain_balance(d)
    expect_equal(
      out$smd_max,
      unname(apply(want, 2L, max)),
      tolerance = 1e-10,
      info = kind
    )
  }
})

test_that("the balance names the variable with the largest difference", {
  seen <- character(0)
  for (kind in names(sg_balance_panels())) {
    d <- sg_balance_panels()[[kind]]
    out <- sg_run(d, n_boot = 2L)
    want <- sg_plain_balance(d)
    named <- rownames(want)[apply(want, 2L, which.max)]
    expect_identical(out$smd_max_variable, named, info = kind)
    seen <- c(seen, named)
  }
  # The three kinds of variable all win somewhere.
  expect_setequal(seen, c("age", "smoke", "enrollment_period_id"))
})

test_that("the balance reads time zero, and the weight there", {
  d <- sg_panel()
  later <- d$tstart > 0
  changed <- sg_set(d, "w0", ifelse(later, d$w0 * 5 * d$exposed + 1, d$w0))
  data.table::set(changed, i = which(later), j = "age", value = 99)
  out <- sg_run(changed, n_boot = 2L)
  expect_identical(out$smd_max, sg_run(d, n_boot = 2L)$smd_max)
})

test_that("the balance reads the confounders at the recruiting week", {
  d <- sg_panel()
  entry <- data.table::copy(d)
  for (v in c("age", "smoke")) {
    data.table::set(entry, j = paste0(".tte_entry__", v), value = d[[v]])
  }
  data.table::set(entry, j = "age", value = 50 + 40 * d$exposed + d$age)
  out <- sg_run(entry, n_boot = 2L)
  expect_identical(out$smd_max, sg_run(d, n_boot = 2L)$smd_max)
  expect_identical(
    out$smd_max_variable,
    sg_run(d, n_boot = 2L)$smd_max_variable
  )
})

test_that("a variable that separates the arms has an infinite difference", {
  smd <- function(x) {
    return(swereg:::.tte_rd_sg_smd(x, rep(1, 6), rep(c(TRUE, FALSE), each = 3)))
  }
  expect_identical(smd(c(1, 1, 1, 0, 0, 0)), Inf)
  expect_identical(smd(c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)), Inf)
  expect_identical(smd(c("x", "y", "x", "z", "z", "z")), Inf)
})

test_that("a constant variable has a difference of 0, and an empty arm has none", {
  arm <- rep(c(TRUE, FALSE), each = 3)
  smd <- swereg:::.tte_rd_sg_smd
  expect_identical(smd(rep(3, 6), rep(1, 6), arm), 0)
  expect_identical(smd(rep("x", 6), rep(1, 6), arm), 0)
  expect_identical(smd(1:6, rep(1, 6), rep(TRUE, 6)), NA_real_)
  # A weight of 0 leaves its value out.
  expect_identical(smd(c(1, 1, 1, 1, 1, 9), c(1, 1, 1, 1, 1, 0), arm), 0)
  # A weight of 0 and a missing value can leave the arm empty.
  expect_identical(smd(1:6, c(1, 1, 1, 0, 0, 0), arm), NA_real_)
  expect_identical(smd(c(1:3, NA, NA, NA), rep(1, 6), arm), NA_real_)
  out <- sg_run(sg_one_arm("b", TRUE), n_boot = 2L)
  expect_identical(out$smd_max[2], NA_real_)
  expect_identical(out$smd_max_variable[2], NA_character_)
})


# ---------------------------------------------------------------------------
# 7. The names of the user
# ---------------------------------------------------------------------------

# Every argument, assigned name and loop variable of a function.
sg_local_names <- function(e) {
  if (is.function(e)) {
    return(unique(c(names(formals(e)), sg_local_names(body(e)))))
  }
  out <- character(0)
  head <- if (is.call(e) && is.name(e[[1]])) as.character(e[[1]]) else ""
  if (head %in% c("<-", "<<-", "for") && is.name(e[[2]])) {
    out <- as.character(e[[2]])
  }
  if (head == "function") {
    out <- names(e[[2]])
  }
  for (i in seq_along(e)) {
    if (is.call(e[[i]]) || is.pairlist(e[[i]])) {
      out <- c(out, sg_local_names(e[[i]]))
    }
  }
  return(unique(out))
}

# The local names of the functions `fns`, and names that a user is likely to
# choose, without the names in `taken`.
sg_names_of <- function(fns, taken = character(0)) {
  out <- unlist(lapply(
    mget(fns, envir = asNamespace("swereg")),
    sg_local_names
  ))
  common <- c("level", "arm", "w", "rows", "data", "person", "rd")
  return(setdiff(c(out, common), c(taken, "...", "event", "event_death")))
}

# The functions of `$rd_by_subgroup()`.
sg_functions <- function() {
  all <- ls(asNamespace("swereg"), all.names = TRUE)
  fns <- grep("^\\.tte_rd_sg_", all, value = TRUE)
  return(c(".tte_est_rd_by_subgroup", fns))
}

# Every column that a user names: the design columns, the weight, the subgroup and
# a confounder.
SG_USER <- c(SG_ROLES, weight = "w0", subgroup = "sg", confounder = "age")

# A small panel and its design, where the column `from` has the name `to`.
sg_named <- function(from = "sg", to = "sg", snapshot = FALSE) {
  if (is.null(SG_CACHE$small)) {
    SG_CACHE$small <- sg_panel(60L, levels = c("a", "b"), h = 0.08)
  }
  d <- data.table::copy(SG_CACHE$small)
  now <- SG_USER
  now[now == from] <- to
  data.table::setnames(d, from, to)
  if (snapshot) {
    for (v in c(now[["confounder"]], "smoke", now[["subgroup"]])) {
      data.table::set(d, j = paste0(".tte_entry__", v), value = d[[v]])
    }
  }
  design <- sg_design(now, c(now[["confounder"]], "smoke"))
  return(list(data = d, design = design, now = now))
}

# The columns under which `run()` gives another value than under the usual names.
# Each column of the user takes each of `names`, one at a time. A run that stops
# gives its message as the value.
sg_masked_names <- function(names, run, columns = SG_USER) {
  safe <- function(x) tryCatch(run(x), error = conditionMessage)
  want <- safe(sg_named())
  stopifnot(!is.character(want), length(names) > 0L)
  out <- character(0)
  for (from in columns) {
    for (to in setdiff(names, names(sg_named()$data))) {
      if (!identical(safe(sg_named(from, to)), want)) {
        out <- c(out, paste(from, "as", to))
      }
    }
  }
  return(out)
}

# The values of `value` for which `run()` changes, when the panel has one more
# column of that value for each of `names`.
sg_masked_extra <- function(names, run) {
  want <- run(sg_named())
  out <- character(0)
  for (value in list(99, TRUE, FALSE, "z")) {
    x <- sg_named()
    for (nm in setdiff(names, names(x$data))) {
      data.table::set(x$data, j = nm, value = value)
    }
    got <- tryCatch(run(x), error = conditionMessage)
    if (!identical(got, want)) {
      out <- c(out, format(value))
    }
  }
  return(out)
}

# A result without the name of the renamed confounder.
sg_neutral <- function(out, now) {
  out <- lapply(stats::setNames(nm = names(out)), function(nm) out[[nm]])
  renamed <- out$smd_max_variable == now[["confounder"]]
  out$smd_max_variable[renamed] <- "age"
  return(out)
}

sg_run_method <- function(x) {
  trial <- TTEEnrollment$new(x$data, x$design, data_level = "trial")
  out <- trial$rd_by_subgroup(
    x$now[["weight"]],
    x$now[["subgroup"]],
    n_boot = 3L,
    seed = 1L
  )
  return(sg_neutral(out, x$now))
}

test_that("an extra panel column masks no local variable of rd_by_subgroup()", {
  names <- sg_names_of(sg_functions())
  expect_true(all(c("groups", "known", "counts", "in_arm") %in% names))
  expect_identical(sg_masked_extra(names, sg_run_method), character(0))
})

test_that("no column of the user masks a local variable of rd_by_subgroup()", {
  names <- sg_names_of(sg_functions())
  expect_identical(sg_masked_names(names, sg_run_method), character(0))
})

# The internal functions that take the panel, each called directly.
sg_direct <- list(
  .tte_rd_sg_levels = function(x) {
    return(swereg:::.tte_rd_sg_levels(x$data, x$design, x$now[["subgroup"]]))
  },
  .tte_rd_sg_arm = function(x) {
    code <- rep(c(1L, NA, 2L), length.out = nrow(x$data))
    return(swereg:::.tte_rd_sg_arm(x$data, x$now[["treatment_var"]], code))
  },
  .tte_rd_sg_slice = function(x) {
    out <- swereg:::.tte_rd_sg_slice(
      x$data,
      x$design,
      x$now[["weight"]],
      5:90
    )
    return(unname(as.list(out)))
  },
  .tte_rd_sg_balance = function(x) {
    rows <- which(x$data[[x$now[["subgroup"]]]] == "a")
    out <- swereg:::.tte_rd_sg_balance(
      x$data,
      x$design,
      x$now[["weight"]],
      rows,
      x$data[[x$now[["treatment_var"]]]][rows]
    )
    return(sg_neutral(out, x$now))
  },
  .tte_rd_sg_level = function(x) {
    withr::local_seed(1)
    persons <- sort(unique(x$data[[x$now[["person_id_var"]]]]))
    out <- swereg:::.tte_rd_sg_level(
      x$data,
      x$design,
      x$now[["weight"]],
      which(x$data[[x$now[["subgroup"]]]] == "a"),
      x$data[[x$now[["treatment_var"]]]],
      swereg:::.tte_rd_sg_counts(persons),
      3L,
      0.95
    )
    out$row <- sg_neutral(out$row, x$now)
    return(out)
  }
)

test_that("no column masks a local variable of .tte_rd_sg_levels()", {
  names <- sg_names_of(".tte_rd_sg_levels")
  run <- sg_direct$.tte_rd_sg_levels
  expect_identical(sg_masked_names(names, run), character(0))
  expect_identical(sg_masked_extra(names, run), character(0))
})

test_that("no column masks a local variable of .tte_rd_sg_arm()", {
  names <- sg_names_of(".tte_rd_sg_arm")
  run <- sg_direct$.tte_rd_sg_arm
  expect_identical(sg_masked_names(names, run), character(0))
  expect_identical(sg_masked_extra(names, run), character(0))
})

test_that("no column masks a local variable of .tte_rd_sg_slice()", {
  names <- sg_names_of(".tte_rd_sg_slice")
  run <- sg_direct$.tte_rd_sg_slice
  expect_identical(sg_masked_names(names, run), character(0))
  expect_identical(sg_masked_extra(names, run), character(0))
})

test_that("no column masks a local variable of .tte_rd_sg_balance()", {
  names <- sg_names_of(".tte_rd_sg_balance")
  run <- sg_direct$.tte_rd_sg_balance
  expect_identical(sg_masked_names(names, run), character(0))
  expect_identical(sg_masked_extra(names, run), character(0))
})

test_that("no column masks a local variable of .tte_rd_sg_level()", {
  names <- sg_names_of(".tte_rd_sg_level")
  run <- sg_direct$.tte_rd_sg_level
  expect_identical(sg_masked_names(names, run), character(0))
  expect_identical(sg_masked_extra(names, run), character(0))
})

test_that("no column masks a local variable when the panel has recruiting-week columns", {
  run <- function(from, to) {
    return(tryCatch(
      sg_run_method(sg_named(from, to, snapshot = TRUE)),
      error = conditionMessage
    ))
  }
  want <- run("sg", "sg")
  names <- setdiff(sg_names_of(sg_functions()), names(sg_named()$data))
  bad <- Filter(function(nm) !identical(run("sg", nm), want), names)
  expect_identical(bad, character(0))
  bad <- Filter(function(nm) !identical(run("age", nm), want), names)
  expect_identical(bad, character(0))
})


# ---------------------------------------------------------------------------
# 8. A known truth
# ---------------------------------------------------------------------------

test_that("the known risk differences and their difference come back", {
  # Two person-trials for each of 30,000 persons, and one interval. The arm depends
  # on a binary confounder, which also raises the risk. The weight is the inverse
  # of the known probability of the arm.
  withr::local_seed(20)
  n <- 30000L
  id <- rep(seq_len(n), 2)
  level <- sample(c("a", "b"), 2 * n, replace = TRUE)
  x <- stats::runif(2 * n) < 0.5
  p <- ifelse(x, 0.7, 0.3)
  exposed <- stats::runif(2 * n) < p
  # The risk difference is -0.05 in level a and -0.02 in level b.
  effect <- ifelse(level == "a", -0.05, -0.02)
  risk <- 0.10 + 0.10 * x + effect * exposed
  d <- data.table::data.table(
    id = id,
    trial = paste0("t", seq_len(2 * n)),
    exposed = exposed,
    tstart = 0,
    tstop = 4,
    event = as.integer(stats::runif(2 * n) < risk),
    sg = level,
    age = as.numeric(x),
    smoke = "no",
    w0 = 1 / ifelse(exposed, p, 1 - p)
  )
  out <- sg_run(d, n_boot = 200L)
  se <- apply(attr(out, "rd_boot"), 2L, stats::sd)
  se_diff <- sqrt(attr(out, "rd_diff_cov")[1, 1])
  expect_lt(max(abs(out$rd - c(-0.05, -0.02)) / se), 4)
  expect_lt(abs(out$rd_diff[2] - 0.03) / se_diff, 4)
  expect_lt(se_diff, 0.007)
  expect_lt(out$em_pvalue[1], 0.001)
  # The weights balance the confounder.
  expect_lt(max(out$smd_max), 0.05)
})


# ---------------------------------------------------------------------------
# 9. s3, the minimum-events rule and the accessor
# ---------------------------------------------------------------------------

# Five analyses with the subgroup variables `sg` (3 levels and a missing one),
# `sex` (2 levels) and `one` (1 level). The rule wants 5 expected events in each
# arm.
#   ETT1  every level passes.
#   ETT2  the per-protocol level c is small and fails. The intention-to-treat
#         level c is large.
#   ETT3  the first level, a, fails.
#   ETT4  the whole analysis fails.
#   ETT5  the data of ETT2, in an exempt enrollment.
SG_VARS <- c("sg", "sex", "one")

sg_plan_panel <- function(seed, small = NULL, keep = 1) {
  d <- sg_panel(n = 1500L, seed = seed)
  trials <- unique(d$trial)
  withr::local_seed(seed)
  few <- sample(trials, 30L)
  if (!is.null(small)) {
    d <- sg_rows(d, d$sg != small | d$trial %in% few)
  }
  d <- sg_rows(d, d$trial %in% trials[seq_len(ceiling(keep * length(trials)))])
  missing <- d$trial %in% sample(trials, 100L)
  data.table::set(d, j = "sg", value = ifelse(missing, NA, d$sg))
  data.table::set(d, j = "one", value = "x")
  factor <- 1 + 0.2 * (nchar(d$smoke) == 2L)
  data.table::set(d, j = "analysis_weight_pp_trunc", value = d$w0)
  data.table::set(d, j = "analysis_weight_pp", value = d$w0 * factor)
  data.table::set(d, j = "ipw_trunc", value = d$w0)
  data.table::set(d, j = "ipw", value = d$w0 * factor)
  data.table::set(d, j = "w0", value = NULL)
  return(d)
}

sg_plan_build <- function(dir) {
  panels <- list(
    all_pp = sg_plan_panel(11L),
    all_itt = sg_plan_panel(12L),
    c_small = sg_plan_panel(13L, small = "c"),
    a_small = sg_plan_panel(14L, small = "a"),
    tiny = sg_plan_panel(15L, keep = 0.012)
  )
  for (nm in names(panels)) {
    trial <- TTEEnrollment$new(panels[[nm]], sg_design(), data_level = "trial")
    qs2::qs_save(trial, file.path(dir, paste0(nm, ".qs2")))
  }
  ett <- data.table::data.table(
    enrollment_id = c("01", "01", "01", "01", "02"),
    ett_id = paste0("ETT", 1:5),
    outcome_var = "stroke",
    outcome_name = "Stroke",
    outcome_role = "primary",
    follow_up = 52L,
    age_min = 40L,
    age_max = 80L,
    age_group = "40_80",
    confounder_vars = "age",
    person_id_var = "id",
    treatment_var = "exposed",
    file_imp = "imp.qs2",
    file_raw = "all_pp.qs2",
    file_analysis = paste0(
      c("all_pp", "c_small", "a_small", "tiny", "c_small"),
      ".qs2"
    ),
    file_analysis_itt = "all_itt.qs2",
    description = paste0("ETT", 1:5)
  )
  data.table::set(ett, j = "subgroup_vars", value = rep(list(SG_VARS), 5L))
  plan <- TTEPlan$new(
    project_prefix = "sg",
    skeleton_files = "skel.qs2",
    global_max_isoyearweek = "2020-52",
    ett = ett
  )
  plan$output_dir <- dir
  arms <- list(arms = list(intervention = "New", comparator = "Old"))
  plan$spec <- list(
    study = list(
      title = "Fixture",
      implementation = list(project_prefix = "sg")
    ),
    enrollments = list(
      list(id = "01", name = "One", treatment = arms),
      list(
        id = "02",
        name = "Two",
        treatment = arms,
        minimum_events_rule_exempt = TRUE
      )
    ),
    min_expected_events_per_arm_per_year = 5,
    period_width = 4L,
    admin_censoring_isoyearweek = "2020-52",
    death_var = "dead"
  )
  tte_stamp_stages(plan)
  return(plan)
}

# s3 with the real workers in this process. test-horizon-subgroup-level.R sends
# the same items through worker processes.
# `change` edits the plan before the run.
sg_plan_run <- function(dir, change = identity) {
  plan <- sg_plan_build(dir)
  plan <- change(plan)
  testthat::local_mocked_bindings(
    .batch_run = function(target, items, n_workers, ...) {
      if (!identical(target$symbol, ".s3_ett_worker")) {
        return(stats::setNames(vector("list", length(items)), names(items)))
      }
      return(lapply(items, function(it) {
        return(do.call(utils::getFromNamespace(".s3_ett_worker", "swereg"), it))
      }))
    },
    .package = "swereg"
  )
  suppressWarnings(suppressMessages(utils::capture.output(
    plan$s3_analyze(output_dir = dir, n_workers = 1L),
    type = "output"
  )))
  return(plan)
}

sg_plan <- function() {
  for (p in c("qs2", "survey", "batchit")) {
    skip_if_not_installed(p)
  }
  if (is.null(SG_CACHE$plan)) {
    dir <- withr::local_tempdir(.local_envir = testthat::teardown_env())
    SG_CACHE$plan <- sg_plan_run(dir)
  }
  return(SG_CACHE$plan)
}

# The rows of `$get_subgroups()` for one analysis, estimand, variable and family.
sg_get <- function(ett, estimand, var, measure = "rd") {
  x <- sg_plan()$get_subgroups()
  return(sg_rows(
    x,
    x$ett_id == ett &
      x$estimand == estimand &
      x$subgroup_var == var &
      x$measure == measure
  ))
}

# `$rd_by_subgroup()` on the analysis file, with the settings of s3.
sg_from_file <- function(ett, estimand, var) {
  plan <- sg_plan()
  row <- which(plan$ett$ett_id == ett)
  pp <- estimand == "pp"
  file <- plan$ett[[if (pp) "file_analysis" else "file_analysis_itt"]][row]
  trial <- qs2::qs_read(file.path(plan$output_dir, file))
  weight <- if (pp) "analysis_weight_pp_trunc" else "ipw_trunc"
  return(trial$rd_by_subgroup(weight, var, n_boot = 500, seed = 1))
}

# Each accessor column, and the column of `$rd_by_subgroup()` that it holds.
SG_COLUMNS <- c(
  subgroup_level = "level",
  persons_int = "persons_intervention",
  persons_cmp = "persons_comparator",
  events_int = "events_intervention",
  events_cmp = "events_comparator",
  risk_int = "risk_intervention",
  risk_cmp = "risk_comparator",
  rd = "rd",
  rd_lo = "rd_lo",
  rd_hi = "rd_hi",
  interval_status = "interval_status",
  rr = "rr",
  rr_lo = "rr_lo",
  rr_hi = "rr_hi",
  rr_status = "rr_status",
  rd_diff = "rd_diff",
  rd_diff_lo = "rd_diff_lo",
  rd_diff_hi = "rd_diff_hi",
  rd_diff_status = "rd_diff_status",
  rr_ratio = "rr_ratio",
  rr_ratio_lo = "rr_ratio_lo",
  rr_ratio_hi = "rr_ratio_hi",
  rr_ratio_status = "rr_ratio_status",
  em_rd_statistic = "em_statistic",
  em_rd_df = "em_df",
  em_rd_pvalue = "em_pvalue",
  em_rd_status = "em_status",
  smd_max = "smd_max",
  smd_max_variable = "smd_max_variable",
  person_trials_missing = "person_trials_missing"
)

test_that("get_subgroups() returns the rate-ratio rows of before unchanged", {
  # The table that swereg 5184d8f8 gave for this plan.
  want <- readRDS(
    testthat::test_path("fixtures", "get-subgroups-5184d8f8.rds")
  )
  got <- sg_plan()$get_subgroups()
  expect_identical(names(got)[seq_along(want)], names(want))
  first <- lapply(got, utils::head, nrow(want))[names(want)]
  expect_equal(as.list(first), as.list(want), tolerance = 1e-8)
  expect_identical(got$measure[seq_len(nrow(want))], rep("irr", nrow(want)))
  expect_identical(
    unique(got$measure[-seq_len(nrow(want))]),
    "rd"
  )
})

test_that("get_subgroups() returns one risk-difference row per level", {
  x <- sg_plan()$get_subgroups()
  x <- sg_rows(x, x$measure == "rd")
  key <- paste(x$ett_id, x$estimand, x$subgroup_var, x$subgroup_level)
  want <- as.vector(outer(
    c("sg a", "sg b", "sg c", "sex FALSE", "sex TRUE"),
    as.vector(outer(c("pp", "itt"), paste0("ETT", 1:5), function(e, i) {
      return(paste(i, e))
    })),
    function(level, analysis) paste(analysis, level)
  ))
  expect_setequal(key, want)
  expect_identical(anyDuplicated(key), 0L)
  expect_identical(unique(x$weights), "truncated")
})

test_that("each risk-difference column of get_subgroups() is that of the analysis file", {
  for (estimand in c("pp", "itt")) {
    for (var in c("sg", "sex")) {
      got <- sg_get("ETT1", estimand, var)
      want <- sg_from_file("ETT1", estimand, var)
      for (nm in names(SG_COLUMNS)) {
        value <- want[[SG_COLUMNS[[nm]]]]
        if (is.integer(value)) {
          value <- as.numeric(value)
        }
        expect_identical(got[[nm]], value, info = paste(estimand, var, nm))
      }
      expect_identical(unique(got$em_rd_status), "ok")
      expect_false(anyNA(got$rd_lo))
    }
  }
  expect_identical(unique(got$n_boot), 500)
  expect_identical(unique(got$seed), 1)
  expect_identical(unique(got$conf_level), 0.95)
})

test_that("the two estimands and the two variables have their own estimates", {
  rd <- c(
    sg_get("ETT1", "pp", "sg")$rd,
    sg_get("ETT1", "itt", "sg")$rd,
    sg_get("ETT1", "pp", "sex")$rd,
    sg_get("ETT1", "itt", "sex")$rd
  )
  expect_length(rd, 10L)
  expect_identical(anyDuplicated(rd), 0L)
})

test_that("s3 stores no replicate matrix of a subgroup", {
  stored <- sg_plan()$results_ett$ETT1$rdsub_sg_pp
  expect_true(data.table::is.data.table(stored))
  for (nm in c("rd_boot", "rr_boot", "rd_diff_boot", "rr_ratio_boot")) {
    expect_null(attr(stored, nm), info = nm)
  }
})

test_that("a subgroup variable with one level gives a skip and no row", {
  res <- sg_plan()$results_ett$ETT1
  expect_true(res$rdsub_one_pp$skipped)
  expect_match(res$rdsub_one_pp$reason, "must have >= 2 non-NA levels")
  expect_identical(nrow(sg_get("ETT1", "pp", "one")), 0L)
})

SG_RULE <- "below minimum-events rule"
SG_ROW <- c(
  "risk_int",
  "risk_cmp",
  "rd",
  "rd_lo",
  "rd_hi",
  "rr",
  "rr_lo",
  "rr_hi"
)
SG_CONTRASTS <- c(
  "rd_diff",
  "rd_diff_lo",
  "rd_diff_hi",
  "rr_ratio",
  "rr_ratio_lo",
  "rr_ratio_hi"
)
SG_EM <- c("em_rd_statistic", "em_rd_df", "em_rd_pvalue")

test_that("a level that fails the minimum-events rule has no estimate", {
  for (estimand in c("pp", "itt")) {
    x <- sg_get("ETT2", estimand, "sg")
    expect_true(sg_missing(x, 3L, SG_ROW), info = estimand)
    expect_true(startsWith(x$interval_status[3], SG_RULE), info = estimand)
    expect_identical(x$rr_status[3], x$interval_status[3], info = estimand)
    expect_identical(x$horizon_status[3], x$interval_status[3], info = estimand)
  }
})

test_that("the other levels, the counts and the balance stay when a level fails", {
  x <- sg_get("ETT2", "pp", "sg")
  want <- sg_from_file("ETT2", "pp", "sg")
  for (nm in SG_ROW) {
    expect_identical(x[[nm]][1:2], want[[SG_COLUMNS[[nm]]]][1:2], info = nm)
  }
  for (nm in c("persons_int", "events_cmp", "smd_max", "smd_max_variable")) {
    value <- want[[SG_COLUMNS[[nm]]]]
    expect_equal(x[[nm]], value, tolerance = 0, info = nm)
  }
  expect_false(anyNA(x$smd_max))
})

test_that("a failing level withholds the test with a status", {
  why <- "below minimum-events rule: subgroup level c"
  for (estimand in c("pp", "itt")) {
    x <- sg_get("ETT2", estimand, "sg")
    expect_identical(x$em_rd_status, rep(why, 3), info = estimand)
    expect_true(sg_missing(x, 1:3, SG_EM), info = estimand)
  }
  # The level passed the estimator, so the rule alone withholds the test.
  expect_identical(sg_from_file("ETT2", "itt", "sg")$em_status, rep("ok", 3))
  # The other variable of the same analysis keeps its test.
  expect_identical(sg_get("ETT2", "pp", "sex")$em_rd_status, rep("ok", 2))
})

test_that("a failing level withholds its own contrasts", {
  why <- "below minimum-events rule: subgroup level c"
  x <- sg_get("ETT2", "pp", "sg")
  expect_identical(x$rd_diff_status, c("reference level", "ok", why))
  expect_identical(x$rr_ratio_status, c("reference level", "ok", why))
  expect_true(sg_missing(x, 3L, SG_CONTRASTS))
  expect_false(anyNA(x$rd_diff[2]))
  expect_false(anyNA(x$rr_ratio_hi[2]))
})

test_that("a failing first level withholds every contrast", {
  why <- "below minimum-events rule: subgroup level a"
  x <- sg_get("ETT3", "pp", "sg")
  expect_identical(x$rd_diff_status, c("reference level", why, why))
  expect_identical(x$rr_ratio_status, c("reference level", why, why))
  expect_true(sg_missing(x, 1:3, SG_CONTRASTS))
  expect_true(sg_missing(x, 1L, SG_ROW))
  expect_false(anyNA(x$rd[2:3]))
})

test_that("an analysis that fails the rule withholds every level", {
  plan <- sg_plan()
  whole <- plan$results_ett$ETT4$horizon_pp$status
  expect_true(startsWith(whole, SG_RULE))
  for (estimand in c("pp", "itt")) {
    for (var in c("sg", "sex")) {
      x <- sg_get("ETT4", estimand, var)
      n <- nrow(x)
      info <- paste(estimand, var)
      expect_true(sg_missing(x, seq_len(n), SG_ROW), info = info)
      expect_true(sg_missing(x, seq_len(n), SG_CONTRASTS), info = info)
      expect_true(sg_missing(x, seq_len(n), SG_EM), info = info)
      expect_identical(x$interval_status, rep(whole, n), info = info)
      expect_identical(x$em_rd_status, rep(whole, n), info = info)
      expect_identical(x$rd_diff_status[-1], rep(whole, n - 1L), info = info)
    }
  }
})

test_that("an exempt enrollment keeps the estimates of a failing level", {
  expect_true(sg_plan()$results_ett$ETT5$sgrule_sg_pp$c$withheld)
  x <- sg_get("ETT5", "pp", "sg")
  want <- sg_from_file("ETT5", "pp", "sg")
  expect_identical(x$rd, want$rd)
  expect_identical(x$em_rd_status, want$em_status)
  expect_identical(x$rd_diff, want$rd_diff)
  expect_false(anyNA(x$rd))
})

test_that("s3 has one risk-difference item per variable and estimand", {
  captured <- NULL
  testthat::local_mocked_bindings(
    .batch_run = function(target, items, n_workers, ...) {
      if (identical(target$symbol, ".s3_ett_worker")) {
        captured <<- items
        stop("captured")
      }
      return(stats::setNames(vector("list", length(items)), names(items)))
    },
    .package = "swereg"
  )
  dir <- withr::local_tempdir()
  plan <- sg_plan_build(dir)
  expect_error(
    suppressMessages(utils::capture.output(
      plan$s3_analyze(output_dir = dir, n_workers = 1L)
    )),
    "captured"
  )
  ids <- grep("^ETT1__", names(captured), value = TRUE)
  expect_setequal(
    grep("rd_by_subgroup", ids, value = TRUE),
    as.vector(outer(
      SG_VARS,
      c("analysis_weight_pp_trunc", "ipw_trunc"),
      function(v, w) paste("ETT1", "rd_by_subgroup", w, v, sep = "__")
    ))
  )
  # 11 items without a subgroup, and 3 for each of 3 variables and 2 estimands.
  expect_length(ids, 11L + 3L * 3L * 2L)
})

test_that("the sheet reads risk differences and the results text reads rate ratios", {
  plan <- sg_plan()
  read <- function() {
    sheet <- swereg:::.em_collect_rows(
      plan$ett,
      swereg:::.plan_analysed_ett_ids(plan),
      plan$get_subgroups(),
      plan$get_estimates()
    )
    text <- lapply(paste0("ETT", 1:5), function(eid) {
      return(lapply(c("pp", "itt"), function(estimand) {
        rows <- swereg:::.em_slot_rows(
          plan$get_subgroups(),
          eid,
          "sg",
          estimand
        )
        return(list(
          levels = swereg:::.em_strata_levels(rows),
          withheld = swereg:::.em_row_withheld(rows, "all"),
          p = swereg:::.em_val(rows, "em_pvalue"),
          first = rows$irr[match(c("a", "b", "c"), rows$subgroup_level)]
        ))
      }))
    })
    return(list(sheet = sheet, text = text))
  }
  now <- read()
  testthat::local_mocked_bindings(
    .acc_rd_subgroup_rows = function(res, id) list(),
    .package = "swereg"
  )
  expect_identical(now$text, read()$text)
  expect_false(identical(now$sheet, read()$sheet))
  expect_gt(length(now$sheet$rows), 20L)
})

# The functions that change or read a stored table.
SG_STORED <- c(".tte_rd_sg_withhold", ".acc_rd_subgroup_rows")

test_that("no name of the user masks a local variable of the functions that read a stored table", {
  stored <- sg_plan()$results_ett$ETT1$rdsub_sg_pp
  recs <- sg_plan()$results_ett$ETT1$sgrule_sg_pp
  read <- function(var, extra = NULL) {
    x <- data.table::copy(stored)
    for (nm in setdiff(names(extra), names(x))) {
      data.table::set(x, j = nm, value = extra[[nm]])
    }
    x <- swereg:::.tte_rd_sg_withhold(
      x,
      c(b = "below minimum-events rule: b"),
      "below minimum-events rule: test"
    )
    res <- stats::setNames(
      list(x, recs),
      paste0(c("rdsub_", "sgrule_"), var, "_pp")
    )
    out <- as.list(swereg:::.acc_rd_subgroup_rows(res, "ETT1")[[1]])
    expect_identical(out$subgroup_var, rep(var, 3))
    return(out[setdiff(names(out), "subgroup_var")])
  }
  want <- read("sg")
  names <- sg_names_of(SG_STORED)
  for (nm in names) {
    expect_identical(read(nm), want, info = nm)
  }
  for (value in list(99, TRUE, FALSE, "z")) {
    extra <- stats::setNames(rep(list(value), length(names)), names)
    expect_identical(read("sg", extra), want, info = format(value))
  }
  expect_identical(want$em_rd_status, rep("below minimum-events rule: test", 3))
})

test_that("a status that the rule wrote before stays", {
  x <- sg_run(sg_panel(), n_boot = 5L)
  whole <- "below minimum-events rule: whole"
  all <- stats::setNames(rep(whole, 3), c("a", "b", "c"))
  once <- swereg:::.tte_rd_sg_withhold(x, all, whole)
  twice <- swereg:::.tte_rd_sg_withhold(
    once,
    c(b = "below minimum-events rule: b"),
    "below minimum-events rule: subgroup level b"
  )
  expect_identical(as.list(twice), as.list(once))
  # The function changes a copy.
  expect_false(anyNA(x$rd))
})


# ---------------------------------------------------------------------------
# 10. What the methodology says
# ---------------------------------------------------------------------------

sg_section <- function() {
  file <- testthat::test_path("..", "..", "vignettes", "tte-methodology.Rmd")
  skip_if_not(file.exists(file), "source tree not available")
  lines <- readLines(file, warn = FALSE)
  from <- grep("^### 1.8.8 ", lines)
  to <- grep("^### 1.8.9 ", lines)
  return(list(
    section = paste(lines[from:(to - 1L)], collapse = " "),
    references = paste(
      lines[grep("^## References", lines):length(lines)],
      collapse = " "
    )
  ))
}

test_that("the methodology says what the test is and on which scale", {
  text <- sg_section()$section
  expect_match(text, "one Wald test of the \\$\\{K\\}-1\\$ differences")
  expect_match(text, "This test is on the additive scale", fixed = TRUE)
})

test_that("the methodology says that the ratio of the risk ratios is secondary", {
  text <- sg_section()$section
  expect_match(
    text,
    "The ratio of the risk ratios of two levels measures effect modification on the multiplicative scale. It is secondary.",
    fixed = TRUE
  )
})

test_that("the methodology cites Knol and VanderWeele 2012", {
  x <- sg_section()
  expect_match(x$section, "Knol and VanderWeele (2012)", fixed = TRUE)
  expect_match(x$references, "10.1093/ije/dyr218", fixed = TRUE)
})


# ---------------------------------------------------------------------------
# 11. More names of the user: the levels, and the functions of s3
# ---------------------------------------------------------------------------

# Three sets of level names that are also names of local variables, of columns or
# of the whole-cohort row.
SG_LEVEL_NAMES <- list(
  c("level", "arm", "w"),
  c("rows", "data", "person"),
  c("rd", "all", "status")
)

# The panel with the levels a, b and c under other names, in the same order.
sg_levels_as <- function(d, names) {
  return(sg_set(d, "sg", factor(d$sg, c("a", "b", "c"), names)))
}

test_that("the name of a level changes no value", {
  d <- sg_panel()
  want <- sg_unlabelled(sg_run(d, n_boot = 5L))
  for (names in SG_LEVEL_NAMES) {
    out <- sg_run(sg_levels_as(d, names), n_boot = 5L)
    expect_identical(sg_unlabelled(out), want, info = names[1])
    expect_identical(out$level, names, info = names[1])
  }
})

test_that("the name of a level does not change what the rule withholds", {
  d <- sg_panel()
  read <- function(names) {
    x <- sg_run(sg_levels_as(d, names), n_boot = 5L)
    status <- stats::setNames("below minimum-events rule: x", names[2])
    x <- swereg:::.tte_rd_sg_withhold(x, status, "below minimum-events rule: y")
    recs <- lapply(1:3, function(k) list(status = paste("record", k)))
    res <- list(rdsub_sg_pp = x, sgrule_sg_pp = stats::setNames(recs, names))
    out <- swereg:::.acc_rd_subgroup_rows(res, "ETT1")[[1]]
    stopifnot(identical(out$subgroup_level, names))
    return(as.list(out)[setdiff(names(out), "subgroup_level")])
  }
  want <- read(c("a", "b", "c"))
  for (names in SG_LEVEL_NAMES) {
    expect_identical(read(names), want, info = names[1])
  }
  expect_identical(want$horizon_status, paste("record", 1:3))
  expect_identical(is.na(want$rd), c(FALSE, TRUE, FALSE))
})

test_that("no column masks a local variable of .s3_dispatch_rd_by_subgroup()", {
  testthat::local_mocked_bindings(.S3_RD_N_BOOT = 3L, .package = "swereg")
  run <- function(x) {
    out <- swereg:::.s3_dispatch_rd_by_subgroup(
      list(data = x$data, design = x$design),
      x$now[["weight"]],
      "ETT1",
      x$now[["subgroup"]],
      0.95,
      "pp"
    )
    stopifnot(names(out) == paste0("rdsub_", x$now[["subgroup"]], "_pp"))
    if (isTRUE(out[[1]]$skipped)) {
      stop(out[[1]]$reason)
    }
    return(sg_neutral(out[[1]], x$now))
  }
  names <- sg_names_of(".s3_dispatch_rd_by_subgroup")
  expect_identical(sg_masked_names(names, run), character(0))
  expect_identical(sg_masked_extra(names, run), character(0))
})

# The functions that find a stored result by the name of the subgroup variable.
SG_BY_SLOT <- c(
  ".tte_horizon_withhold",
  ".tte_horizon_subgroup_withhold",
  ".tte_horizon_subgroup_status",
  ".acc_subgroups",
  ".acc_subgroup_key_rows",
  ".acc_rd_subgroup_rows"
)

test_that("the name of the subgroup variable changes nothing that is stored or read", {
  # ETT1 with its per-protocol slots only, under the name `var`.
  stored <- sg_plan()$results_ett$ETT1
  slots <- c("subgroup_", "emtest_", "rdsub_", "sgrule_")
  read <- function(var, change) {
    res <- stored[paste0(slots, "sg_pp")]
    names(res) <- paste0(slots, var, "_pp")
    res$horizon_pp <- stored$horizon_pp
    plan <- sg_plan()$clone()
    plan$ett <- data.table::copy(plan$ett)
    data.table::set(plan$ett, j = "subgroup_vars", value = list(list()))
    plan$results_ett <- list(ETT1 = change(res, var))
    out <- swereg:::.acc_subgroups(plan)
    stopifnot(out$subgroup_var == var, nrow(out) == 7L)
    return(as.list(out)[setdiff(names(out), "subgroup_var")])
  }
  whole <- function(res, var) {
    status <- "below minimum-events rule: whole"
    return(swereg:::.tte_horizon_withhold(res, "pp", list(status = status)))
  }
  level <- function(res, var) {
    recs <- res[[paste0("sgrule_", var, "_pp")]]
    recs$b$withheld <- TRUE
    recs$b$status <- "below minimum-events rule: level"
    res[[paste0("sgrule_", var, "_pp")]] <- recs
    return(swereg:::.tte_horizon_subgroup_withhold(res, var, "pp", recs))
  }
  names <- sg_names_of(SG_BY_SLOT)
  want_whole <- read("sg", whole)
  masked <- Filter(function(nm) !identical(read(nm, whole), want_whole), names)
  expect_identical(masked, character(0))
  want_level <- read("sg", level)
  masked <- Filter(function(nm) !identical(read(nm, level), want_level), names)
  expect_identical(masked, character(0))
  expect_identical(is.na(want_whole$rd[5:7]), rep(TRUE, 3))
  expect_identical(is.na(want_level$rd[5:7]), c(FALSE, TRUE, FALSE))
})


# ---------------------------------------------------------------------------
# 12. What the generated documents say
# ---------------------------------------------------------------------------

# One document of the synthetic study of helper-documents.R as one string.
# `threshold` is the threshold of the minimum-events rule.
sg_document <- function(name, subgroups = TRUE, threshold = 5) {
  plan <- doc_plan(function(s) {
    s$min_expected_events_per_arm_per_year <- threshold
    if (subgroups) {
      s$subgroups <- list(list(
        name = "Age",
        implementation = list(variable = "rd_age_continuous")
      ))
    }
    return(s)
  })
  # The stored records of the fixture belong to its threshold of 5.
  if (threshold == 0) {
    plan$feasibility$records <- lapply(plan$feasibility$records, function(r) {
      return(lapply(r, function(e) {
        e$rule$min_expected_events <- threshold
        e$withheld <- FALSE
        return(e)
      }))
    })
  }
  lines <- doc_lines(paste0(name, "_autogenerated"), plan, "feasibility")
  return(gsub("[[:space:]]+", " ", paste(lines, collapse = " ")))
}

# The sentences of one document, in one tense for the three documents.
sg_says <- function(name, ...) {
  text <- sg_document(name, ...)
  for (word in c("assessed", "tested", "withheld", "estimated")) {
    present <- c(
      assessed = "assesses",
      tested = "tests",
      withheld = "withholds",
      estimated = "estimate"
    )[[word]]
    text <- gsub(
      paste0("(test|It|rule|also) ", word),
      paste0("\\1 ", present),
      text
    )
  }
  return(gsub("\\bwas\\b", "is", gsub("\\bhad\\b", "has", text)))
}

SG_SAYS_LEVEL <- "also estimate the risk in each arm, the risk difference and the risk ratio at each horizon"
SG_SAYS_TEST <- "One joint Wald test assesses whether the risk difference is the same in all levels of a subgroup, on the additive scale."
SG_SAYS_COV <- "It tests the differences between the risk difference of each level and that of the first level, with their covariance over the bootstrap replicates."
SG_SAYS_RATIO <- "The ratio of the risk ratios of two levels is a secondary measure, on the multiplicative scale."

test_that("the SAP of a study with subgroups describes the risk differences by level", {
  text <- sg_says("sap")
  expect_match(text, SG_SAYS_LEVEL, fixed = TRUE)
  expect_match(text, SG_SAYS_TEST, fixed = TRUE)
  expect_match(text, SG_SAYS_COV, fixed = TRUE)
  expect_match(text, SG_SAYS_RATIO, fixed = TRUE)
  rule <- "A level that the rule withholds has no IRR, risk, risk difference or risk ratio."
  expect_match(text, rule, fixed = TRUE)
  # The sentence on the rate ratios stays.
  irr <- "effect modification by Age with Wald tests of the interaction"
  expect_match(text, irr, fixed = TRUE)
})

test_that("the methods text of a study with subgroups describes the risk differences by level", {
  text <- sg_says("methods")
  expect_match(text, SG_SAYS_LEVEL, fixed = TRUE)
  expect_match(text, SG_SAYS_TEST, fixed = TRUE)
  expect_match(text, SG_SAYS_COV, fixed = TRUE)
  expect_match(text, SG_SAYS_RATIO, fixed = TRUE)
  rule <- "A level that the rule withholds has no IRR, risk, risk difference or risk ratio."
  expect_match(text, rule, fixed = TRUE)
  irr <- "effect modification by Age with Wald tests of the interaction"
  expect_match(text, irr, fixed = TRUE)
})

test_that("the OSF form of a study with subgroups describes the risk differences by level", {
  text <- sg_says("osf")
  expect_match(text, SG_SAYS_LEVEL, fixed = TRUE)
  expect_match(text, SG_SAYS_TEST, fixed = TRUE)
  expect_match(text, SG_SAYS_COV, fixed = TRUE)
  expect_match(text, SG_SAYS_RATIO, fixed = TRUE)
  rule <- "A level that fails the rule also has no risk, risk difference or risk ratio"
  expect_match(text, rule, fixed = TRUE)
  irr <- "with a Wald test of the interaction of each subgroup with treatment."
  expect_match(text, irr, fixed = TRUE)
})

test_that("a document of a study without subgroups does not mention the test", {
  for (name in c("sap", "methods", "osf")) {
    text <- sg_says(name, subgroups = FALSE)
    expect_no_match(text, "joint Wald test", fixed = TRUE, info = name)
    expect_no_match(text, "[Ll]evel that (the|fails)", info = name)
  }
})

test_that("a document names the rule for a level only when the study has the rule", {
  for (name in c("sap", "methods", "osf")) {
    text <- sg_says(name, threshold = 0)
    expect_match(text, SG_SAYS_TEST, fixed = TRUE, info = name)
    expect_no_match(text, "[Ll]evel that (the|fails)", info = name)
  }
})


# ---------------------------------------------------------------------------
# 13. Levels that a lookup by name can lose
# ---------------------------------------------------------------------------

# An empty string, a space, the texts "NA" and "all", a dot, two levels that
# differ in case, and three other alphabets.
SG_SPECIAL <- c(
  "",
  " ",
  "NA",
  "all",
  "a.b",
  "ab",
  "AB",
  "Ö",
  "Жен",
  "女"
)

# The three levels of variable `i`. The first one replaces the small level c, and
# the others replace a and b. So each special level fails the rule in one variable
# and passes it in two others.
sg_special_names <- function(i) {
  k <- (i + 0:2 - 1L) %% length(SG_SPECIAL) + 1L
  return(stats::setNames(SG_SPECIAL[k], c("c", "a", "b")))
}

# ETT2 of `sg_plan()`, whose small level c fails the rule, with ten more subgroup
# variables that hold `sg` under other names. ETT1 has four of them, and every
# level passes.
sg_special_plan <- function() {
  for (p in c("qs2", "survey", "batchit")) {
    skip_if_not_installed(p)
  }
  if (is.null(SG_CACHE$special)) {
    dir <- withr::local_tempdir(.local_envir = testthat::teardown_env())
    vars <- paste0("v", seq_along(SG_SPECIAL))
    plan <- sg_plan_run(dir, function(plan) {
      for (file in c("all_pp.qs2", "all_itt.qs2", "c_small.qs2")) {
        trial <- qs2::qs_read(file.path(dir, file))
        d <- data.table::copy(trial$data)
        for (i in seq_along(vars)) {
          value <- unname(sg_special_names(i)[d$sg])
          data.table::set(d, j = vars[i], value = value)
        }
        trial <- TTEEnrollment$new(d, sg_design(), data_level = "trial")
        qs2::qs_save(trial, file.path(dir, file))
      }
      .tte_rows <- 1:2
      plan$ett <- plan$ett[.tte_rows]
      data.table::set(
        plan$ett,
        j = "subgroup_vars",
        value = list(list(c("sg", vars[c(1, 4, 7, 10)]), c("sg", vars)))
      )
      return(plan)
    })
    SG_CACHE$special <- plan
  }
  return(SG_CACHE$special)
}

# The rows of one variable, in the order of the levels c, a and b of `sg`.
sg_special_rows <- function(ett, estimand, i, measure) {
  all <- sg_special_plan()$get_subgroups()
  var <- if (i == 0L) "sg" else paste0("v", i)
  names <- if (i == 0L) c("c", "a", "b") else unname(sg_special_names(i))
  x <- sg_rows(
    all,
    all$ett_id == ett &
      all$estimand == estimand &
      all$subgroup_var == var &
      all$measure == measure
  )
  if (measure == "irr") {
    stopifnot(x$subgroup_level[1] == "all")
    x <- sg_rows(x, seq_len(nrow(x)) > 1L)
  }
  stopifnot(setequal(x$subgroup_level, names), nrow(x) == 3L)
  return(lapply(as.list(x), `[`, match(names, x$subgroup_level)))
}

SG_LEVEL_ESTIMATES <- c(SG_ROW, "interval_status", "rr_status")

test_that("a level that fails the rule has no risk difference, whatever its name", {
  for (estimand in c("pp", "itt")) {
    want <- sg_special_rows("ETT2", estimand, 0L, "rd")
    expect_true(sg_missing(want, 1L, SG_ROW))
    expect_false(anyNA(want$rd[2:3]))
    for (i in seq_along(SG_SPECIAL)) {
      got <- sg_special_rows("ETT2", estimand, i, "rd")
      info <- sprintf("%s, failing level '%s'", estimand, SG_SPECIAL[i])
      expect_identical(
        got[c(SG_LEVEL_ESTIMATES, "horizon_status")],
        want[c(SG_LEVEL_ESTIMATES, "horizon_status")],
        info = info
      )
    }
  }
})

test_that("a level that fails the rule has no rate ratio, whatever its name", {
  for (estimand in c("pp", "itt")) {
    want <- sg_special_rows("ETT2", estimand, 0L, "irr")
    expect_identical(is.na(want$irr), c(TRUE, FALSE, FALSE))
    for (i in seq_along(SG_SPECIAL)) {
      got <- sg_special_rows("ETT2", estimand, i, "irr")
      info <- sprintf("%s, failing level '%s'", estimand, SG_SPECIAL[i])
      nm <- c("irr", "irr_lo", "irr_hi", "irr_pvalue", "horizon_status")
      expect_identical(got[nm], want[nm], info = info)
    }
  }
})

test_that("the status of the test names the failing level, whatever its name", {
  shown <- SG_SPECIAL
  shown[1:2] <- c("\"\"", "\" \"")
  for (i in seq_along(SG_SPECIAL)) {
    x <- sg_special_rows("ETT2", "pp", i, "rd")
    why <- paste("below minimum-events rule: subgroup level", shown[i])
    expect_identical(x$em_rd_status, rep(why, 3), info = why)
    expect_true(sg_missing(x, 1:3, SG_EM), info = why)
  }
})

test_that("every level is reported when it passes, whatever its name", {
  for (estimand in c("pp", "itt")) {
    want <- sg_special_rows("ETT1", estimand, 0L, "rd")
    ratio <- sg_special_rows("ETT1", estimand, 0L, "irr")
    for (i in c(1L, 4L, 7L, 10L)) {
      got <- sg_special_rows("ETT1", estimand, i, "rd")
      info <- paste(estimand, i)
      expect_identical(
        got[SG_LEVEL_ESTIMATES],
        want[SG_LEVEL_ESTIMATES],
        info = info
      )
      expect_false(anyNA(got$rd), info = info)
      expect_identical(got$em_rd_status, rep("ok", 3), info = info)
      irr <- sg_special_rows("ETT1", estimand, i, "irr")$irr
      expect_identical(irr, ratio$irr, info = info)
    }
  }
})

test_that("the sheet shows each level with its own risk difference, whatever its name", {
  plan <- sg_special_plan()
  sheet <- function(var) {
    rows <- swereg:::.em_collect_rows(
      plan$ett,
      swereg:::.plan_analysed_ett_ids(plan),
      plan$get_subgroups(),
      plan$get_estimates()
    )
    all <- do.call(rbind, rows$rows)
    keep <- which(all$ETT == "ETT2" & all$Subgroup == var)
    return(list(
      level = all$Level[keep],
      rd = all[["PP RD per 10,000"]][keep],
      ne = rows$ne_rows[keep]
    ))
  }
  base <- sheet("sg")
  for (i in seq_along(SG_SPECIAL)) {
    x <- sheet(paste0("v", i))
    names <- swereg:::.tte_level_text(unname(sg_special_names(i)))
    # The whole-cohort row is the first one.
    expect_identical(x$level[1], "all")
    expect_identical(x$rd[1], base$rd[1], info = names[1])
    at <- 1L + match(names, x$level[-1])
    want <- 1L + match(c("c", "a", "b"), base$level[-1])
    expect_identical(x$rd[at], base$rd[want], info = names[1])
    # A renamed failing level can sort first and become the reference.
    # Both ratios against that reference then read NE in each estimand.
    expected <- base$ne[c(1L, want)]
    raw <- unname(sg_special_names(i))
    if (sort(raw)[1L] == raw[1L]) {
      expected[3:4] <- list(c(12L, 21L))
    }
    expect_identical(x$ne[c(1L, at)], expected, info = names[1])
  }
})

# The results text of `doc_subgroup_plan()`, where the levels "men" and "women" of
# the subgroup variable `rd_sex` have the names `levels` and the variable is `var`.
sg_results_text <- function(levels = c("men", "women"), var = "rd_sex") {
  plan <- doc_subgroup_plan()
  for (id in names(plan$results_ett)) {
    res <- plan$results_ett[[id]]
    for (est in c("pp", "itt")) {
      slot <- function(prefix) paste0(prefix, "_rd_sex_", est)
      if (is.null(res[[slot("sgrule")]])) {
        next
      }
      names(res[[slot("sgrule")]]) <- levels
      data.table::set(
        res[[slot("subgroup")]],
        j = "level",
        value = c("all", levels)
      )
    }
    names(res) <- sub("_rd_sex_", paste0("_", var, "_"), names(res))
    plan$results_ett[[id]] <- res
  }
  plan$spec$subgroups[[1]]$implementation$variable <- var
  plan$ett <- data.table::copy(plan$ett)
  data.table::set(
    plan$ett,
    j = "subgroup_vars",
    value = rep(list(var), nrow(plan$ett))
  )
  return(doc_lines("results_autogenerated", plan, "results"))
}

test_that("the results text shows each level, whatever its name", {
  want <- sg_results_text()
  expect_gt(sum(grepl("Sex: men", want, fixed = TRUE)), 10L)
  for (level in SG_SPECIAL) {
    got <- tryCatch(
      sg_results_text(c(level, "women")),
      error = conditionMessage
    )
    shown <- swereg:::.doc_escape(swereg:::.tte_level_text(level))
    expect_identical(
      got,
      gsub("Sex: men", paste("Sex:", shown), want, fixed = TRUE),
      info = level
    )
  }
})

test_that("a stored table without an attribute keeps its rows", {
  x <- sg_run(sg_panel(), n_boot = 5L)
  read <- function(x) {
    res <- list(rdsub_sg_pp = x)
    return(swereg:::.acc_rd_subgroup_rows(res, "ETT1")[[1]])
  }
  # Only s3 writes `seed`.
  expect_identical(read(x)$seed, rep(NA_real_, 3))
  expect_identical(read(x)$n_boot, rep(5, 3))
  expect_identical(read(x)$rd, x$rd)
  data.table::setattr(x, "n_boot", NULL)
  data.table::setattr(x, "conf_level", NULL)
  expect_identical(read(x)$conf_level, rep(NA_real_, 3))
})


# ---------------------------------------------------------------------------
# 14. The functions that pass the names of the user on
# ---------------------------------------------------------------------------

test_that("no column masks a local variable of .s3_ett_dispatch()", {
  testthat::local_mocked_bindings(.S3_RD_N_BOOT = 3L, .package = "swereg")
  run <- function(x) {
    out <- swereg:::.s3_ett_dispatch(
      TTEEnrollment$new(x$data, x$design, data_level = "trial"),
      "rd_by_subgroup",
      x$now[["weight"]],
      "ETT1",
      x$now[["subgroup"]],
      0.95
    )
    stopifnot(names(out) == paste0("rdsub_", x$now[["subgroup"]], "_pp"))
    if (isTRUE(out[[1]]$skipped)) {
      stop(out[[1]]$reason)
    }
    return(sg_neutral(out[[1]], x$now))
  }
  names <- sg_names_of(".s3_ett_dispatch")
  expect_true(all(c("slot", "is_itt", "estimand", "slot_suffix") %in% names))
  expect_identical(sg_masked_names(names, run), character(0))
  expect_identical(sg_masked_extra(names, run), character(0))
})

test_that("the name of the subgroup variable changes no s3 item", {
  estimands <- list(
    pp = list(path = "pp.qs2", weight = "w1"),
    itt = list(path = "itt.qs2", weight = "w2")
  )
  items <- function(var) {
    calls <- swereg:::.s3_subgroup_calls(estimands, c("other", var))
    return(lapply(calls, function(x) {
      stopifnot(x$subgroup_var %in% c("other", var))
      x$subgroup_var <- x$subgroup_var == var
      return(x)
    }))
  }
  want <- items("sg")
  expect_length(want, 12L)
  names <- sg_names_of(".s3_subgroup_calls")
  masked <- Filter(function(nm) !identical(items(nm), want), names)
  expect_identical(masked, character(0))
})

# The functions of the workbook sheet that read the rows of `$get_subgroups()`.
SG_SHEET <- c(".em_collect_rows", ".em_cells", ".em_test_cells", ".rd_sheet_cells", ".rr_sheet_cells")

test_that("the name of the subgroup variable changes nothing in the sheet", {
  plan <- sg_plan()
  sg <- plan$get_subgroups()
  read <- function(var, extra = character(0)) {
    d <- data.table::copy(sg)
    for (nm in setdiff(extra, names(d))) {
      data.table::set(d, j = nm, value = "z")
    }
    value <- ifelse(d$subgroup_var == "sg", var, d$subgroup_var)
    data.table::set(d, j = "subgroup_var", value = value)
    ett <- data.table::copy(plan$ett)
    data.table::set(ett, j = "subgroup_vars", value = rep(list(var), 5L))
    out <- swereg:::.em_collect_rows(
      ett,
      ett$ett_id,
      d,
      plan$get_estimates()
    )
    out$rows <- lapply(out$rows, function(row) {
      stopifnot(row$Subgroup == var)
      return(row[setdiff(names(row), "Subgroup")])
    })
    return(out)
  }
  names <- sg_names_of(SG_SHEET)
  want <- read("sg")
  expect_length(want$rows, 20L)
  masked <- Filter(function(nm) !identical(read(nm), want), names)
  expect_identical(masked, character(0))
  expect_identical(read("sg", names), want)
})

test_that("the name of the subgroup variable changes nothing in the results text", {
  want <- sg_results_text()
  names <- sg_names_of(".results_subgroup")
  text <- function(nm) {
    return(tryCatch(sg_results_text(var = nm), error = conditionMessage))
  }
  masked <- Filter(function(nm) !identical(text(nm), want), names)
  expect_identical(masked, character(0))
})
