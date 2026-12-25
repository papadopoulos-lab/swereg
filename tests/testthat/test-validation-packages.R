# The comparisons of swereg with a known answer and with other packages. PART 6
# of dev/generate_validation_evidence.R writes them to
# vignettes/tte-validation-evidence.rds. This file reads the stored results only,
# so it needs no comparison package. It applies the rule of each cell again, with
# its own code, to the stored numbers.
#
# A cell that disagrees with its rule is a finding, and it stays in the table.
# VP_FINDINGS names each one. A new disagreement fails the test, and so does one
# that is gone.

# The findings of the stored evidence: line, scenario, estimand, quantity, package.
VP_FINDINGS <- c(
  # The intention-to-treat analysis of swereg has no weight for loss, and in s3
  # and s4 loss depends on a cause of the outcome. Known before the run.
  "RD and RR | s3 | itt | log_rr_h20 | swereg",
  "RD and RR | s4 | itt | log_rr_h20 | swereg",
  "RD and RR | s3 + death | itt | rd_h20 | swereg",
  "RD and RR | s3 + death | itt | log_rr_h20 | swereg",
  "RD and RR | s3 + death | itt | rd_death_h20 | swereg",
  "RD and RR | s4 + death | itt | rd_h20 | swereg",
  "RD and RR | s4 + death | itt | log_rr_h20 | swereg",
  "RD and RR | s4 + death | itt | rd_death_h20 | swereg",
  # The deviation model of swereg reads the confounder at the start of the interval
  # before the deviation.
  "RD and RR | Keogh 2023, scenario 1 | pp | rd_h5 | swereg",
  "RD and RR | Keogh 2023, scenario 1 | pp | log_rr_h5 | swereg",
  # The loss weight of SEQTaRget 1.4.6 is that of one row, and not a product over
  # follow-up.
  "censoring weights | s4 | pp | slope_loss | SEQTaRget",
  "RD and RR | s3 | itt | rd_h20 | SEQTaRget",
  "RD and RR | s3 | itt | log_rr_h20 | SEQTaRget",
  "RD and RR | s3 + death | itt | rd_h20 | SEQTaRget",
  "RD and RR | s3 + death | itt | log_rr_h20 | SEQTaRget"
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

# Whether each cell meets its rule, from its own numbers.
vp_meets <- function(x) {
  limit <- unname(VP_LIMITS[x$rule])
  gap <- abs(x$package_estimate - x$truth)
  se <- sqrt(x$package_se^2 + x$truth_se^2)
  out <- ifelse(startsWith(x$rule, "equal_"), x$difference <= limit, NA)
  out <- ifelse(x$rule == "truth_3se", gap <= limit * se, out)
  return(ifelse(x$rule == "paper", gap <= limit * se + VP_ROUNDING, out))
}

test_that("the table holds each declared cell once", {
  expect_false(is.null(VP))
  stored <- c(vp_id(VP$cells), vp_id(VP$other_estimand))
  expect_identical(sort(stored), sort(vp_id(VP$declared)))
  expect_false(anyDuplicated(stored) > 0L)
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
  expect_true(all(x$rule %in% c(names(VP_LIMITS), "report", "cannot")))
  from_paper <- x$rule == "paper"
  expect_true(all(nzchar(x$version[!from_paper])))
  expect_false(anyNA(x$version[!from_paper]))
  equal <- startsWith(x$rule, "equal_")
  expect_true(all(is.finite(x$swereg[equal])))
  expect_true(all(is.finite(x$difference[equal])))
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
  # The error of a mean of replicates.
  expect_true(all(x$R[truth] >= 100L))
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
  judged <- x$rule %in% names(VP_LIMITS)
  expect_gt(sum(judged), 150L)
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
  expect_setequal(vp_id(x)[which(!vp_meets(x))], VP_FINDINGS)
})

test_that("the mean and its error are those of the stored replicates", {
  x <- VP$cells
  x <- lapply(x, `[`, which(x$rule == "truth_3se"))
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
})

test_that("the stored truths are the exact recursion", {
  x <- VP$cells
  x <- lapply(
    x,
    `[`,
    which(
      x$rule == "truth_3se" &
        x$quantity %in% c("rd_h20", "log_rr_h20", "rd_death_h20") &
        x$package != "TrialEmulation"
    )
  )
  for (scenario in unique(x$scenario)) {
    for (estimand in c("itt", "pp")) {
      end <- lapply(cmp_truth(scenario, estimand), `[`, .SCEN_T)
      want <- c(
        rd_h20 = end$risk1 - end$risk0,
        log_rr_h20 = log(end$risk1 / end$risk0),
        rd_death_h20 = end$death1 - end$death0
      )
      own <- which(x$scenario == scenario & x$estimand == estimand)
      expect_equal(
        x$truth[own],
        unname(want[x$quantity[own]]),
        tolerance = 1e-10,
        label = paste(scenario, estimand)
      )
    }
  }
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
  expect_true(all(x$n >= 2e6))
  # 32 comparisons: 4 standard errors leave about 0.2% for chance.
  expect_true(all(abs(x$simulated - x$exact) <= 4 * x$se))
})

test_that("coverage is the share of the stored intervals that hold the truth", {
  x <- VP$cells
  x <- lapply(x, `[`, which(startsWith(x$quantity, "cover_")))
  expect_setequal(
    x$quantity,
    c("cover_rd", "cover_rr", "cover_rd_death", "cover_rd_diff")
  )
  expect_true(all(x$R >= 200L))
  reps <- VP$interval_reps
  for (i in seq_along(x$quantity)) {
    own <- which(
      reps$scenario == x$scenario[i] &
        reps$estimand == x$estimand[i] &
        reps$quantity == x$quantity[i] &
        reps$package == x$package[i] &
        reps$weight == "untruncated"
    )
    truth <- if (x$scenario[i] == "two levels") {
      cmp_levels_truth(x$estimand[i])[["rd_diff"]]
    } else {
      end <- lapply(cmp_truth(x$scenario[i], x$estimand[i]), `[`, .SCEN_T)
      switch(
        x$quantity[i],
        cover_rd = end$risk1 - end$risk0,
        cover_rr = log(end$risk1 / end$risk0),
        cover_rd_death = end$death1 - end$death0
      )
    }
    held <- (reps$lo[own] <= truth & truth <= reps$hi[own]) %in% TRUE
    expect_length(held, x$R[i])
    expect_equal(mean(held), x$package_estimate[i], tolerance = 1e-12)
    ci <- stats::binom.test(sum(held), length(held))$conf.int
    expect_equal(c(x$share_lo[i], x$share_hi[i]), ci[1:2], tolerance = 1e-12)
  }
})

test_that("the rejection rate is that of the stored p-values", {
  x <- VP$rejection
  reps <- VP$equal_reps
  expect_identical(nrow(x), 4L)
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

test_that("another estimand has no verdict, and it says what the package estimates", {
  x <- VP$other_estimand
  expect_gt(nrow(x), 0L)
  expect_true(all(x$same %in% FALSE))
  expect_false("verdict" %in% names(x))
  expect_true(all(nzchar(x$note)))
  expect_true(all(is.finite(x$package_estimate) & is.finite(x$truth)))
})

test_that("both public data sets are in the table", {
  expect_true(all(
    c("survival::mgus2", "SEQTaRget::SEQdata") %in% VP$cells$scenario
  ))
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
