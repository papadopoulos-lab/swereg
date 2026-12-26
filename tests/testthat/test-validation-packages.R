# The comparisons of swereg with a known answer and with other packages. PART 6
# of dev/generate_validation_evidence.R writes them to
# vignettes/tte-validation-evidence.rds. This file reads the stored results only,
# so it needs no comparison package. It applies the rule of each cell again, with
# its own code, to the stored numbers.
#
# The list of cells below is written by hand from the plan of #80, and so are the
# rules, the tolerances and the counts of replicates. None of them is read from the
# evidence, so a cell that is gone, or that has another rule there, fails.
#
# A cell that disagrees with its rule is a finding, and it stays in the table.
# VP_FINDINGS names each one with its cause. A new disagreement fails the test, and
# so does one that is gone.

# The cells of the plan: the vectors of one call are crossed.
vp_set <- function(line, scenario, estimand, quantity, package, rule, R) {
  return(expand.grid(
    line = line,
    scenario = scenario,
    estimand = estimand,
    quantity = quantity,
    package = package,
    rule = rule,
    R = R,
    stringsAsFactors = FALSE
  ))
}
VP_PLAIN <- c("s1", "s2", "s3", "s4")
VP_DEATH <- c("s1 + death", "s2 + death", "s3 + death", "s4 + death")
VP_BOTH <- c("itt", "pp")
VP_RATIO <- c("rd_h20", "log_rr_h20")
VP_THREE <- c(VP_RATIO, "rd_death_h20")
VP_OTHERS <- c("TrialEmulation", "SEQTaRget", "TTE")
VP_LOSSLESS <- "s2 + death, no loss"
VP_KEOGH <- "Keogh 2023, scenario 1"
VP_COVER <- c("cover_rd", "cover_rr", "cover_rd_death")

VP_WANTED <- local({
  weights <- "treatment weights"
  censoring <- "censoring weights"
  curve <- "risk with a competing death"
  rd <- "RD and RR"
  shares <- "intervals"
  risks <- c("risk", "risk_death")
  balance <- paste0(
    "period_balance_",
    c("unweighted", "ipw", "ipw_trunc")
  )
  slopes <- c("slope_loss", "slope_deviation")
  arms <- c("risk_comparator_h20", "risk_intervention_h20")
  three <- c("survival", "TTE", "causalCmprsk")
  printed <- c(
    paste0("survival_treated_h", 1:5),
    paste0("survival_untreated_h", 1:5)
  )
  equal <- names(.CMP_EQUAL)
  mix <- "period mix"
  truth <- "truth_3se"
  e6 <- "equal_1e-6"
  e8 <- "equal_1e-8"
  s24 <- c("s2", "s3", "s4")
  return(rbind(
    vp_set(weights, c(VP_PLAIN, mix), "itt", "ipw", "WeightIt", e6, 1),
    vp_set(weights, s24, "itt", "smd_L0", "cobalt", e6, 1),
    vp_set(weights, "s4", "itt", "smd_L1", "cobalt", e6, 1),
    vp_set(weights, mix, "itt", balance, "cobalt", e6, 1),
    vp_set(weights, s24, "itt", "slope_ipw", "swereg", truth, 100),
    vp_set(
      censoring,
      "s4",
      "pp",
      slopes,
      c("swereg", "TrialEmulation", "SEQTaRget"),
      truth,
      100
    ),
    vp_set(censoring, "s4 + death", "pp", slopes, "swereg", truth, 100),
    vp_set(curve, "s4 + death", "pp", risks, c("survival", "TTE"), e8, 1),
    vp_set(curve, VP_LOSSLESS, "itt", risks, three, e8, 1),
    vp_set(curve, "survival::mgus2", "itt", risks, three, e8, 1),
    vp_set(
      curve,
      "s4 + death",
      "pp",
      "risk",
      c("causalCmprsk", "adjustedCurves"),
      "cannot",
      NA
    ),
    vp_set(
      curve,
      VP_LOSSLESS,
      "itt",
      arms,
      c("swereg", "adjustedCurves"),
      truth,
      100
    ),
    vp_set(rd, VP_PLAIN, VP_BOTH, VP_RATIO, "swereg", truth, 100),
    vp_set(rd, VP_PLAIN, "pp", VP_RATIO, VP_OTHERS, truth, 100),
    vp_set(rd, VP_PLAIN[1:3], "itt", VP_RATIO, VP_OTHERS, truth, 100),
    vp_set(rd, VP_DEATH, VP_BOTH, VP_THREE, "swereg", truth, 100),
    vp_set(rd, VP_DEATH, "pp", VP_RATIO, c("SEQTaRget", "TTE"), truth, 100),
    vp_set(
      rd,
      VP_DEATH[1:3],
      "itt",
      VP_RATIO,
      c("SEQTaRget", "TTE"),
      truth,
      100
    ),
    vp_set(
      rd,
      VP_KEOGH,
      "pp",
      c("rd_h5", "log_rr_h5"),
      c("swereg", VP_OTHERS),
      truth,
      1000
    ),
    vp_set(rd, VP_KEOGH, "pp", printed, "Keogh 2023, Table 3", "paper", 1),
    vp_set(
      rd,
      "SEQTaRget::SEQdata",
      VP_BOTH,
      "rd_h12",
      "SEQTaRget",
      "report",
      1
    ),
    vp_set(
      "effect modification",
      "two levels",
      VP_BOTH,
      c("rd_level0", "rd_level1", "rd_diff"),
      c("swereg", "SEQTaRget"),
      truth,
      100
    ),
    vp_set(
      shares,
      "s2",
      VP_BOTH,
      "cover_rd",
      c("swereg", "TrialEmulation", "SEQTaRget"),
      "report",
      500
    ),
    vp_set(
      shares,
      c("s2 + death", "s4 + death"),
      "pp",
      VP_COVER,
      "swereg",
      "report",
      500
    ),
    vp_set(shares, "s2 + death", "itt", VP_COVER, "swereg", "report", 500),
    vp_set(
      shares,
      "two levels",
      VP_BOTH,
      "cover_rd_diff",
      "swereg",
      "report",
      500
    ),
    # The count of a rejection rate leaves out the withheld tests.
    vp_set(shares, equal, "itt", "rejection", "swereg", "report", NA)
  ))
})
# The cells with another estimand.
VP_WANTED_OTHER <- rbind(
  vp_set("RD and RR", "s4", "itt", VP_RATIO, VP_OTHERS, "report", 100),
  vp_set(
    "RD and RR",
    "s4 + death",
    "itt",
    VP_RATIO,
    c("SEQTaRget", "TTE"),
    "report",
    100
  ),
  vp_set(
    "RD and RR",
    VP_DEATH,
    VP_BOTH,
    VP_RATIO,
    "TrialEmulation",
    "report",
    100
  )
)

# The findings of the stored evidence: line, scenario, estimand, quantity, package.
VP_FINDINGS <- list(
  # The intention-to-treat analysis of swereg has no weight for loss, and in s3
  # and s4 loss depends on a cause of the outcome. Declared before the first run.
  "no weight for loss" = c(
    "RD and RR | s3 | itt | log_rr_h20 | swereg",
    "RD and RR | s4 | itt | log_rr_h20 | swereg",
    "RD and RR | s3 + death | itt | rd_h20 | swereg",
    "RD and RR | s3 + death | itt | log_rr_h20 | swereg",
    "RD and RR | s3 + death | itt | rd_death_h20 | swereg",
    "RD and RR | s4 + death | itt | rd_h20 | swereg",
    "RD and RR | s4 + death | itt | log_rr_h20 | swereg",
    "RD and RR | s4 + death | itt | rd_death_h20 | swereg"
  ),
  # The loss weight of SEQTaRget 1.4.6 is that of one row, and not a product over
  # follow-up.
  "no product of the loss weight" = c(
    "censoring weights | s4 | pp | slope_loss | SEQTaRget",
    "RD and RR | s3 | itt | rd_h20 | SEQTaRget",
    "RD and RR | s3 | itt | log_rr_h20 | SEQTaRget",
    "RD and RR | s3 + death | itt | rd_h20 | SEQTaRget",
    "RD and RR | s3 + death | itt | log_rr_h20 | SEQTaRget"
  )
)

# The packages of each line, from the plan of #80. "RD and RR" is split, because
# TrialEmulation has no competing event.
VP_PACKAGES <- list(
  "treatment weights" = c("WeightIt", "cobalt"),
  "censoring weights" = c("TrialEmulation", "SEQTaRget"),
  "risk with a competing death" = c(
    "survival",
    "adjustedCurves",
    "causalCmprsk"
  ),
  "RD and RR" = c("TrialEmulation", "SEQTaRget", "TTE"),
  "effect modification" = "SEQTaRget",
  "intervals" = c("TrialEmulation", "SEQTaRget")
)

# The largest absolute difference, or the multiple of the standard error.
VP_LIMITS <- c(
  "equal_1e-6" = 1e-6,
  "equal_1e-8" = 1e-8,
  "truth_3se" = 3,
  "paper" = 3
)
VP_ROUNDING <- 0.0005

vp_evidence <- function() {
  return(readRDS(file.path(
    val_package_root(),
    "vignettes",
    "tte-validation-evidence.rds"
  )))
}
VP_META <- vp_evidence()$meta
VP <- vp_evidence()$packages

vp_id <- function(x) {
  return(paste(
    x$line,
    x$scenario,
    x$estimand,
    x$quantity,
    x$package,
    sep = " | "
  ))
}

# The rule and the count of replicates that the plan has for each stored cell.
vp_wanted <- function(x, column) {
  return(VP_WANTED[[column]][match(vp_id(x), vp_id(VP_WANTED))])
}

# Whether each cell meets the rule of the plan, from its stored estimates.
vp_meets <- function(x) {
  rule <- vp_wanted(x, "rule")
  limit <- unname(VP_LIMITS[rule])
  se <- sqrt(x$package_se^2 + x$truth_se^2)
  gap <- abs(x$package_estimate - x$truth)
  apart <- abs(x$package_estimate - x$swereg)
  out <- ifelse(startsWith(rule, "equal_"), apart <= limit, NA)
  out <- ifelse(rule == "truth_3se", gap <= limit * se, out)
  return(ifelse(rule == "paper", gap <= limit * se + VP_ROUNDING, out))
}

# The two last-week risks of a scenario, as the quantities of the table.
vp_truth <- function(scenario, estimand) {
  if (scenario == "two levels") {
    return(cmp_levels_truth(estimand))
  }
  end <- lapply(cmp_truth(scenario, estimand), `[`, .SCEN_T)
  return(c(
    rd_h20 = end$risk1 - end$risk0,
    log_rr_h20 = log(end$risk1 / end$risk0),
    rd_death_h20 = end$death1 - end$death0,
    risk_comparator_h20 = end$risk0,
    risk_intervention_h20 = end$risk1
  ))
}

test_that("the plan has 206 cells, and 26 with another estimand", {
  # 15 + 8 + 22 + 130 + 12 + 19, the lines of the plan in their order.
  expect_identical(
    c(table(factor(VP_WANTED$line, names(VP_PACKAGES)))),
    c(
      "treatment weights" = 15L,
      "censoring weights" = 8L,
      "risk with a competing death" = 22L,
      "RD and RR" = 130L,
      "effect modification" = 12L,
      "intervals" = 19L
    )
  )
  expect_identical(nrow(VP_WANTED_OTHER), 26L)
})

test_that("the table holds each cell of the plan once, with its rule", {
  expect_false(is.null(VP))
  rule <- function(x) sort(paste(vp_id(x), x$rule, sep = " | "))
  expect_identical(rule(VP$cells), rule(VP_WANTED))
  expect_identical(rule(VP$other_estimand), rule(VP_WANTED_OTHER))
})

test_that("each line has its packages, with numbers or a reason", {
  both <- data.table::rbindlist(list(VP$cells, VP$other_estimand), fill = TRUE)
  for (line in names(VP_PACKAGES)) {
    for (package in VP_PACKAGES[[line]]) {
      own <- which(both$line == line & both$package == package)
      label <- paste(line, package)
      expect_gt(length(own), 0L, label = label)
      numbers <- is.finite(both$package_estimate[own])
      reason <- both$rule[own] == "cannot" & nzchar(both$note[own])
      expect_true(all(numbers | reason), label = label)
      expect_true(any(numbers), label = label)
    }
  }
  expect_setequal(
    unique(VP$cells$line),
    c(names(VP_PACKAGES))
  )
})

test_that("each number of a comparison has its version, truth, error and rule", {
  x <- VP$cells
  from_paper <- x$rule == "paper"
  expect_true(all(nzchar(x$version[!from_paper])))
  expect_false(anyNA(x$version[!from_paper]))
  equal <- startsWith(x$rule, "equal_")
  expect_true(all(is.finite(x$swereg[equal])))
  expect_true(all(is.finite(x$package_estimate[equal])))
  # The two estimates are those at the largest difference.
  expect_equal(
    abs(x$difference[equal]),
    abs(x$package_estimate - x$swereg)[equal],
    tolerance = 1e-12
  )
  truth <- x$rule == "truth_3se"
  for (nm in c(
    "truth",
    "truth_se",
    "swereg",
    "package_estimate",
    "package_se"
  )) {
    expect_true(all(is.finite(x[[nm]][truth])), label = nm)
  }
  expect_true(all(x$package_se[truth] > 0))
  wanted <- vp_wanted(x, "R")
  counted <- !is.na(wanted)
  expect_equal(x$R[counted], wanted[counted])
  # A cell without a rule says why.
  silent <- x$rule %in% c("report", "cannot") & x$line != "intervals"
  expect_true(all(nzchar(x$note[silent])))
})

test_that("the stored tolerances are those of the plan", {
  stored <- VP$rules$limit[match(names(VP_LIMITS), VP$rules$rule)]
  expect_identical(stored, unname(VP_LIMITS))
})

test_that("each verdict is the rule on the stored numbers", {
  x <- VP$cells
  judged <- vp_wanted(x, "rule") %in% names(VP_LIMITS)
  # 206 cells, without the 19 of the intervals, 2 of SEQdata and 2 without a method.
  expect_identical(sum(judged), 183L)
  meets <- vp_meets(x)
  expect_false(anyNA(meets[judged]))
  expect_identical(
    x$verdict[judged],
    ifelse(meets[judged], "agrees", "disagrees")
  )
  expect_true(all(
    x$verdict[!judged] ==
      ifelse(x$rule[!judged] == "report", "reported", "not possible")
  ))
})

test_that("the cells that disagree are the findings of this file", {
  x <- VP$cells
  expect_setequal(vp_id(x)[which(!vp_meets(x))], unlist(VP_FINDINGS))
})

test_that("a missing weight for loss explains the findings of swereg", {
  # Each estimate is within 3 standard errors of the exact value that an analysis
  # without that weight goes to.
  x <- VP$cells
  own <- match(VP_FINDINGS[["no weight for loss"]], vp_id(x))
  expect_false(anyNA(own))
  for (i in own) {
    limit <- cmp_limit_itt(x$scenario[i])[[x$quantity[i]]]
    expect_lte(
      abs(x$package_estimate[i] - limit),
      3 * x$package_se[i],
      label = vp_id(x)[i]
    )
  }
})

test_that("the mean and its error are those of the stored replicates", {
  x <- data.table::rbindlist(
    list(VP$cells[VP$cells$rule == "truth_3se", ], VP$other_estimand),
    fill = TRUE
  )
  # 3 + 8 + 4 + 118 + 12 cells with a truth, and 26 with another estimand.
  expect_identical(nrow(x), 171L)
  reps <- VP$reps
  key <- function(d, package, weight) {
    return(paste(d$scenario, d$estimand, d$quantity, package, weight))
  }
  groups <- split(reps$estimate, key(reps, reps$package, reps$weight))
  own <- groups[key(x, x$package, "untruncated")]
  expect_false(any(vapply(own, is.null, logical(1))))
  size <- lengths(own)
  expect_equal(unname(size), x$R)
  expect_equal(
    unname(vapply(own, mean, 0)),
    x$package_estimate,
    tolerance = 1e-12
  )
  expect_equal(
    unname(vapply(own, stats::sd, 0) / sqrt(size)),
    x$package_se,
    tolerance = 1e-12
  )
  ours <- groups[key(x, "swereg", "untruncated")]
  expect_equal(unname(vapply(ours, mean, 0)), x$swereg, tolerance = 1e-12)
  cut <- groups[key(x, "swereg", "truncated")]
  has <- !vapply(cut, is.null, logical(1))
  # The slopes are about the untruncated weights.
  expect_identical(unname(has), !startsWith(x$quantity, "slope_"))
  expect_equal(
    unname(vapply(cut[has], mean, 0)),
    x$swereg_truncated[has],
    tolerance = 1e-12
  )
})

test_that("the stored truths are the exact recursion, and 1 for a slope", {
  x <- VP$cells
  x <- lapply(
    x,
    `[`,
    which(vp_wanted(x, "rule") == "truth_3se" & x$scenario != VP_KEOGH)
  )
  slope <- startsWith(x$quantity, "slope_")
  expect_identical(x$truth[slope], rep(1, 11L))
  expect_identical(x$truth_se, rep(0, length(x$truth)))
  for (i in which(!slope)) {
    expect_equal(
      x$truth[i],
      vp_truth(x$scenario[i], x$estimand[i])[[x$quantity[i]]],
      tolerance = 1e-10,
      label = vp_id(x)[i]
    )
  }
})

test_that("the truths of Keogh 2023 are those of its simulation and of the paper", {
  x <- VP$cells
  x <- lapply(x, `[`, which(x$scenario == VP_KEOGH))
  # The people that each program averages over (helper-tte_competing.R).
  population <- c(
    "swereg" = "pooled",
    "TTE" = "pooled",
    "TrialEmulation" = "first",
    "SEQTaRget" = "enrolled",
    "Keogh 2023, Table 3" = "first"
  )
  know <- keogh_truth()
  at <- match(
    paste(population[x$package], x$quantity),
    paste(know$population, know$quantity)
  )
  expect_length(at, 18L)
  expect_equal(x$truth, know$truth[at], tolerance = 1e-10)
  expect_equal(x$truth_se, know$truth_se[at], tolerance = 1e-10)
  # Table 3 of the paper, scenario 1, sequential trials: the mean estimate, and the
  # bias times 100.
  treated <- c(0.853, 0.736, 0.641, 0.563, 0.496) -
    c(0.068, 0.010, -0.068, -0.086, -0.037) / 100
  untreated <- c(0.819, 0.669, 0.544, 0.442, 0.359) -
    c(-0.043, -0.085, -0.202, -0.191, -0.076) / 100
  printed <- c(treated, untreated)
  names(printed) <- c(
    paste0("survival_treated_h", 1:5),
    paste0("survival_untreated_h", 1:5)
  )
  paper <- which(x$package == "Keogh 2023, Table 3")
  want <- unname(printed[x$quantity[paper]])
  expect_equal(x$package_estimate[paper], want, tolerance = 1e-12)
  # The truth of the paper comes from 1 million persons in each arm.
  expect_equal(
    x$package_se[paper],
    sqrt(want * (1 - want) / 1e6),
    tolerance = 1e-12
  )
})

test_that("without a death, the recursion is that of the scenarios", {
  for (scenario in c("s2", "s4")) {
    for (estimand in c("itt", "pp")) {
      ours <- cmp_truth(scenario, estimand)
      known <- scen_truth_risk_exact(scenario, estimand)
      expect_equal(ours$risk0, known$risk0, tolerance = 1e-12)
      expect_equal(ours$risk1, known$risk1, tolerance = 1e-12)
      expect_identical(sum(ours$death0 + ours$death1), 0)
    }
  }
})

test_that("a simulation of 2 million persons gives the exact risks with death", {
  x <- VP$truth_check
  expect_setequal(x$scenario, paste0("s", 1:4, " + death"))
  expect_identical(nrow(x), 32L)
  expect_true(all(x$n == 2e6))
  for (i in seq_len(nrow(x))) {
    end <- lapply(cmp_truth(x$scenario[i], x$estimand[i]), `[`, .SCEN_T)
    expect_equal(x$exact[i], end[[x$quantity[i]]], tolerance = 1e-10)
  }
  expect_equal(
    x$se,
    sqrt(x$simulated * (1 - x$simulated) / x$n),
    tolerance = 1e-12
  )
  # 32 comparisons: 4 standard errors leave about 0.2% for chance.
  expect_true(all(abs(x$simulated - x$exact) <= 4 * x$se))
})

test_that("coverage is the share of the stored intervals that hold the truth", {
  x <- VP$cells
  x <- lapply(x, `[`, which(startsWith(x$quantity, "cover_")))
  expect_length(x$quantity, 17L)
  reps <- VP$interval_reps
  for (i in seq_along(x$quantity)) {
    own <- which(
      reps$scenario == x$scenario[i] &
        reps$estimand == x$estimand[i] &
        reps$quantity == x$quantity[i] &
        reps$package == x$package[i] &
        reps$weight == "untruncated"
    )
    name <- c(
      cover_rd = "rd_h20",
      cover_rr = "log_rr_h20",
      cover_rd_death = "rd_death_h20",
      cover_rd_diff = "rd_diff"
    )[[x$quantity[i]]]
    truth <- vp_truth(x$scenario[i], x$estimand[i])[[name]]
    held <- (reps$lo[own] <= truth & truth <= reps$hi[own]) %in% TRUE
    expect_length(held, 500L)
    expect_equal(mean(held), x$package_estimate[i], tolerance = 1e-12)
    ci <- stats::binom.test(sum(held), length(held))$conf.int
    expect_equal(c(x$share_lo[i], x$share_hi[i]), ci[1:2], tolerance = 1e-12)
    # The intervals of swereg with truncated weights, beside each package.
    cut <- which(
      reps$scenario == x$scenario[i] &
        reps$estimand == x$estimand[i] &
        reps$quantity == x$quantity[i] &
        reps$package == "swereg" &
        reps$weight == "truncated"
    )
    held <- (reps$lo[cut] <= truth & truth <= reps$hi[cut]) %in% TRUE
    expect_length(cut, 500L)
    expect_equal(mean(held), x$swereg_truncated[i], tolerance = 1e-12)
  }
})

test_that("the rejection rate is that of the stored p-values", {
  x <- VP$rejection
  reps <- VP$equal_reps
  expect_identical(nrow(x), 4L)
  expect_identical(
    c(table(reps$scenario)),
    c(
      "equal RDs, common events" = 2000L,
      "equal RDs, events at the threshold" = 2000L
    )
  )
  for (i in seq_len(nrow(x))) {
    keep <- reps$scenario == x$scenario[i]
    if (grepl("minimum-events", x$replicates[i])) {
      keep <- keep & reps$passes_rule
    }
    p <- reps$p_value[which(keep)]
    expect_equal(x$R[i], length(p))
    expect_equal(x$withheld[i], sum(is.na(p)))
    expect_equal(x$rate[i], mean(p < 0.05, na.rm = TRUE), tolerance = 1e-12)
  }
  # The table of the cells holds the rate over every replicate with a test.
  own <- which(VP$cells$quantity == "rejection")
  every <- which(x$replicates == "every replicate with a test")
  expect_equal(
    VP$cells$package_estimate[own][match(
      x$scenario[every],
      VP$cells$scenario[own]
    )],
    x$rate[every],
    tolerance = 1e-12
  )
})

test_that("another estimand has no verdict, and the truth of its own target", {
  x <- VP$other_estimand
  expect_true(all(x$same %in% FALSE))
  expect_false("verdict" %in% names(x))
  expect_true(all(nzchar(x$note)))
  for (i in seq_along(x$package)) {
    # TrialEmulation has no competing event, and the three packages take the
    # treatment of week 0 as the arm. The two differ in s4 only.
    scenario <- x$scenario[i]
    if (x$package[i] == "TrialEmulation") {
      scenario <- sub(" + death", "", scenario, fixed = TRUE)
    }
    end <- lapply(
      cmp_truth(scenario, x$estimand[i], start = "received"),
      `[`,
      .SCEN_T
    )
    # Outside s4 the assigned arm is the treatment of week 0.
    if (!startsWith(scenario, "s4")) {
      end <- lapply(cmp_truth(scenario, x$estimand[i]), `[`, .SCEN_T)
    }
    want <- c(
      rd_h20 = end$risk1 - end$risk0,
      log_rr_h20 = log(end$risk1 / end$risk0)
    )
    expect_equal(
      x$truth[i],
      want[[x$quantity[i]]],
      tolerance = 1e-10,
      label = vp_id(x)[i]
    )
  }
})

# --- The week in which the deviation model reads a confounder -------------------
#
# In the nested trials a visit takes two weeks, and the confounder of a visit is
# measured before the treatment of that visit. So the week before a decision has to
# hold the value of the visit of the decision. The rows that the model has to read
# come from the visits themselves, and not from the panel.

# One row per trial and week before a decision or a planned end. `x` has one row
# per person and visit. A trial starts at each eligible visit, in the arm of the
# treatment there. The treatment of visit start + k is decided at week 2k.
vp_decisions <- function(x, columns, follow_up, last_time) {
  row_at <- function(visit) {
    return(match(paste(x$id[start], visit), paste(x$id, x$time)))
  }
  start <- which(x$eligible == 1L)
  arm <- x$A[start]
  on <- rep(TRUE, length(start))
  out <- list()
  for (k in seq_len(follow_up)) {
    visit <- x$time[start] + k
    before <- row_at(visit - 1L)
    now <- row_at(visit)
    # Neither an outcome nor a deviation up to the visit before.
    on <- on & !is.na(before) & (x$Y[before] == 0L) %in% TRUE
    planned <- k == follow_up | visit > last_time
    decision <- on & !planned & !is.na(now)
    # The person of a planned end has no later value, or one that follows the end.
    source <- ifelse(is.na(now), before, now)
    one <- data.frame(
      person = x$id[start],
      start = x$time[start],
      week = 2L * k - 1L,
      decision = decision,
      deviates = decision & (x$A[now] != arm) %in% TRUE
    )
    for (nm in columns) {
      one[[nm]] <- x[[nm]][source]
      one[[paste0(nm, "_before")]] <- x[[nm]][before]
    }
    out[[k]] <- one[decision | (on & planned), ]
    on <- decision & !one$deviates
  }
  out <- do.call(rbind, out)
  out <- out[order(out$person, out$start, out$week), ]
  rownames(out) <- NULL
  return(out)
}

# The rows that the deviation model of swereg reads in the second week of a visit.
vp_model_rows <- function(x, columns, follow_up, last_time) {
  long <- .cmp_nested(x, columns, width = follow_up)
  # A trial ends at its first outcome.
  before <- cumsum(long$Y) - long$Y
  long <- .cmp_rows(long, before == before[match(long$pt, long$pt)])
  seen <- list()
  testthat::local_mocked_bindings(
    .tte_ipcw_fit_cause = function(fit_data, cause_col, cause, ...) {
      if (cause == "deviation") {
        seen[[length(seen) + 1L]] <<- as.data.frame(fit_data)
      }
      one <- rep(1, nrow(fit_data))
      return(list(
        q_denominator = one,
        q_numerator = one,
        record = list(fitted = FALSE, reason = "the test reads the rows only")
      ))
    },
    .package = "swereg"
  )
  trial <- cmp_nested_trial(long, columns, "pp", follow_up, last_time)
  rows <- do.call(rbind, seen)
  week <- rows$tstart + rows$person_weeks - 1L
  of <- match(
    rows$enrollment_person_trial_id,
    trial$data$enrollment_person_trial_id
  )
  out <- data.frame(
    person = trial$data$person[of],
    start = trial$data$enrollment_period_id[of],
    week = as.integer(week),
    deviates = rows$censor_deviation == 1L
  )
  for (nm in columns) {
    out[[nm]] <- rows[[paste0("conf_", nm)]]
  }
  # A deviation outside the second week of a visit has no place here.
  out <- out[week %% 2L == 1L | out$deviates, ]
  out <- out[order(out$person, out$start, out$week), ]
  rownames(out) <- NULL
  return(out)
}

vp_row_key <- function(x) {
  return(paste(x$person, x$start, x$week))
}

# The visits of six women, 20 times. N and P are L plus 100 and 200.
vp_hand_visits <- function() {
  visits <- function(id, A, L, Y = 0L) {
    n <- length(L)
    A <- rep_len(as.integer(A), n)
    return(data.frame(
      id = id,
      time = seq_len(n) - 1L,
      eligible = as.integer(c(0L, A[-n]) == 0L),
      A = A,
      Y = rep_len(as.integer(Y), n),
      L = L
    ))
  }
  six <- rbind(
    visits(1L, c(0, 0, 1, 1), c(1, 2, 3, 4)),
    visits(2L, 0, c(5, 6, 7), Y = c(0, 0, 1)),
    visits(3L, 1, c(8, 9, 10, 11)),
    visits(4L, c(0, 1), c(12, 13)),
    visits(5L, 1, c(1, 0, 2, 5)),
    visits(6L, c(0, 1, 1, 1), c(9, 4, 6, 3))
  )
  x <- do.call(
    rbind,
    lapply(0:19, function(copy) {
      one <- six
      one$id <- one$id + 10L * copy
      return(one)
    })
  )
  x$N <- x$L + 100
  x$P <- x$L + 200
  return(data.table::as.data.table(x))
}

# The same rows by hand: person, start, week, decision, deviates, L. Woman 4 has no
# record at visit 2, so she is lost and no decision of that visit is seen. Woman 2
# has her outcome at visit 2.
vp_hand_rows <- function() {
  six <- rbind(
    c(1, 0, 1, 1, 0, 2),
    c(1, 0, 3, 1, 1, 3),
    c(1, 1, 1, 1, 1, 3),
    c(1, 2, 1, 1, 0, 4),
    c(1, 2, 3, 0, 0, 4),
    c(2, 0, 1, 1, 0, 6),
    c(2, 0, 3, 1, 0, 7),
    c(2, 1, 1, 1, 0, 7),
    c(3, 0, 1, 1, 0, 9),
    c(3, 0, 3, 1, 0, 10),
    c(3, 0, 5, 1, 0, 11),
    c(3, 0, 7, 0, 0, 11),
    c(4, 0, 1, 1, 1, 13),
    c(5, 0, 1, 1, 0, 0),
    c(5, 0, 3, 1, 0, 2),
    c(5, 0, 5, 1, 0, 5),
    c(5, 0, 7, 0, 0, 5),
    c(6, 0, 1, 1, 1, 4),
    c(6, 1, 1, 1, 0, 6),
    c(6, 1, 3, 1, 0, 3),
    c(6, 1, 5, 0, 0, 3)
  )
  colnames(six) <- c("person", "start", "week", "decision", "deviates", "L")
  out <- do.call(
    rbind,
    lapply(0:19, function(copy) {
      one <- as.data.frame(six)
      one$person <- one$person + 10 * copy
      return(one)
    })
  )
  out$N <- out$L + 100
  out$P <- out$L + 200
  return(out)
}

test_that("in the simulation of Keogh 2023 a treatment follows the confounder of its visit", {
  # The simulation with 3 added to the confounder of one visit. Every random draw
  # stays the same.
  shifted <- function(at) {
    simulate <- keogh_simulate
    own <- new.env(parent = environment(keogh_simulate))
    own$.keogh_next_L <- function(L, A, visit, U) {
      return(.keogh_next_L(L, A, visit, U) + 3 * (visit == at))
    }
    environment(simulate) <- own
    return(simulate(41001L))
  }
  plain <- shifted(-1L)
  expect_identical(plain, keogh_simulate(41001L))
  for (at in 1:4) {
    moved <- shifted(at)
    # Neither the treatments nor the confounders of the visits before change.
    expect_identical(
      .cmp_rows(moved, moved$time < at),
      .cmp_rows(plain, plain$time < at)
    )
    now <- .cmp_rows(plain, plain$time == at)
    then <- .cmp_rows(moved, moved$time == at)
    expect_identical(then$id, now$id)
    expect_equal(then$L, now$L + 3, tolerance = 1e-12)
    # The treatment of the visit changes with it, among women without treatment
    # until then. Its share is that of logit P = -1 + 0.5 L, with L of the visit.
    free <- now$eligible == 1L
    expect_identical(then$A[!free], now$A[!free])
    expect_gt(sum(then$A[free] != now$A[free]), 100L)
    for (x in list(now, then)) {
      p <- stats::plogis(-1 + 0.5 * x$L[free])
      se <- sqrt(sum(p * (1 - p))) / sum(free)
      expect_lte(abs(mean(x$A[free]) - mean(p)), 4 * se)
    }
    expect_gt(mean(then$A[free]) - mean(now$A[free]), 0.2)
  }
})

test_that("the deviation model reads the confounder of the visit of a decision", {
  cases <- list(
    "Keogh 2023" = list(
      x = keogh_simulate(41001L),
      columns = "L",
      follow_up = 5L,
      last_time = 4L
    ),
    "rows by hand" = list(
      x = vp_hand_visits(),
      columns = c("N", "L", "P"),
      follow_up = 12L,
      last_time = 3L
    )
  )
  # The public data, where the package is installed. The rows by hand have its
  # columns, and they run everywhere.
  # DESCRIPTION names no comparison package. `R CMD check` reports a literal
  # name in `data(package = )`, so the name is in a variable.
  libraries <- c(.libPaths(), path.expand("~/.cache/swereg-validation-lib"))
  seqtarget <- "SEQTaRget"
  if (nzchar(system.file(package = seqtarget, lib.loc = libraries))) {
    own <- new.env()
    utils::data(
      "SEQdata",
      package = seqtarget,
      lib.loc = libraries,
      envir = own
    )
    s <- as.data.frame(own$SEQdata)
    x <- data.table::data.table(
      id = s$ID,
      time = s$time,
      eligible = s$eligible,
      A = s$tx_init,
      Y = s$outcome,
      N = s$N,
      L = s$L,
      P = s$P
    )
    data.table::setorderv(x, c("id", "time"))
    cases$SEQdata <- list(
      x = x,
      columns = c("N", "L", "P"),
      follow_up = 12L,
      last_time = max(x$time)
    )
  }
  for (name in names(cases)) {
    case <- cases[[name]]
    want <- do.call(vp_decisions, case)
    got <- do.call(vp_model_rows, case)
    if (name == "rows by hand") {
      # The reference itself, against the rows written by hand.
      hand <- vp_hand_rows()
      hand <- hand[order(hand$person, hand$start, hand$week), ]
      expect_identical(vp_row_key(want), vp_row_key(hand), label = name)
      expect_equal(want$decision, hand$decision == 1, label = name)
      expect_equal(want$deviates, hand$deviates == 1, label = name)
      for (nm in case$columns) {
        expect_equal(want[[nm]], hand[[nm]], label = paste(name, nm))
      }
    }
    # Every week before a decision or a planned end, once, and no other.
    expect_identical(vp_row_key(got), vp_row_key(want), label = name)
    expect_identical(got$deviates, want$deviates, label = name)
    expect_gt(sum(want$deviates), 0L, label = name)
    decision <- which(want$decision)
    for (nm in case$columns) {
      label <- paste(name, nm)
      read <- got[[nm]][decision]
      expect_identical(
        read,
        want[[nm]][decision],
        label = paste(label, "in the week before a decision")
      )
      # The comparison can tell the two visits apart.
      other <- want[[paste0(nm, "_before")]][decision]
      expect_gt(mean(read != other), 0.5, label = label)
    }
  }
})

test_that("the evidence names its commit, its scripts and its times", {
  expect_match(VP_META$commit, "^[0-9a-f]{40}$")
  expect_true(all(grepl("^[0-9a-f]{32}$", VP_META$script_md5)))
  expect_true(all(
    c("dev/generate_validation_evidence.R", "dev/validation_packages.R") %in%
      names(VP_META$script_md5)
  ))
  expect_true(all(nzchar(c(VP_META$started_utc, VP_META$ended_utc))))
  expect_setequal(
    unlist(strsplit(VP_META$runs$parts, ",")),
    if (identical(VP_META$runs$parts, "all")) "all" else as.character(0:7)
  )
})
