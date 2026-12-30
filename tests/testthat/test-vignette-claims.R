# val_package_root() also finds the unpacked source under R CMD check.
vc_files <- function() {
  root <- file.path(val_package_root(), "vignettes")
  return(list(
    claims = file.path(root, "validation-claims.R"),
    evidence = file.path(root, "tte-validation-evidence.rds")
  ))
}

# The keys come from the predicates at 27.3.49. The calculations below use
# the frozen design and the replicate records, independently of the article.
vc_ids <- c(
  tri_single_covers = "tri_single_covers",
  tri_single_s3_itt_below = "tri_single_s3_itt_sign",
  tri_s1_s2_unbiased = "tri_s1_s2_bias",
  tri_s3_pp = "tri_s3_pp",
  tri_s3_itt_design = "tri_s3_itt_design",
  stress_rare_covers = "stress_rare_covers",
  stress_null_covers = "stress_null_covers",
  stress_attrition = "stress_attrition",
  stress_determinism = "stress_determinism",
  stress_harmful = "stress_harmful",
  stress_trunc_monotone = "stress_trunc_monotone",
  stress_tv = "stress_tv",
  plan_ipw_removes_confounding = "plan_ipw_error",
  plan_disc = "plan_disc",
  plan_mc = "plan_mc",
  coverage_nominal = "coverage_nominal",
  coverage_pp_bias_small = "coverage_pp_bias_sd",
  coverage_itt_s3_design = "coverage_itt_s3_design",
  tri_gap_pattern = "tri_gap_pattern",
  grid_dose_truncated = "grid_dose_truncated",
  grid_harsh_unstable = "grid_harsh_unstable",
  grid_te_measured = "grid_te_measured",
  grid_reversed_harmful = "grid_reversed_harmful",
  grid_no_dominance = "grid_no_dominance",
  grid_unmeasured = "grid_unmeasured",
  grid_unmeasured_silent = "grid_unmeasured_shift",
  feedback_boundary = "feedback_boundary",
  feedback_weights_keogh = "feedback_weights_keogh",
  grid_truncation_direction = "grid_truncation_direction",
  pp_spread = "pp_spread",
  pp_rmse = "pp_rmse",
  exact_s1_truths_equal = NA_character_,
  exact_s1_unbiased = "exact_s1_unbiased",
  exact_pp_untruncated_unbiased = "exact_pp_untruncated_unbiased",
  exact_itt_s2_unbiased = "exact_itt_s2_unbiased",
  exact_pp_truncation_shift = "exact_pp_truncation_shift",
  exact_pp_truncated_biased_s3_s4 = "exact_pp_truncated_biased",
  exact_itt_design_bias = "exact_itt_design_bias",
  rd_coverage_nominal = "rd_coverage_nominal",
  rr_pp_untruncated = "rr_pp_untruncated",
  rr_itt_design = "rr_itt_design",
  rr_truncation = "rr_truncation",
  rr_coverage = "rr_coverage"
)

test_that("the validation map accounts for the original claims", {
  f <- vc_files()
  expect_true(all(file.exists(unlist(f))))
  env <- new.env()
  sys.source(f$claims, envir = env)
  expect_true(
    is.function(env$validation_claims),
    label = "validation_claims returns the successor table"
  )
  m <- env$validation_claims(readRDS(f$evidence))
  expect_setequal(m$old_id, names(vc_ids))
  expect_identical(m$id, unname(vc_ids[m$old_id]))
  removed <- m[is.na(m$id), ]
  expect_identical(removed$old_id, "exact_s1_truths_equal")
  expect_identical(
    removed$direction,
    "Only the incidence rate ratio had these two truths."
  )
  live <- m[!is.na(m$id), ]
  ratio <- startsWith(live$id, "rr_")
  expect_identical(live$quantity, ifelse(ratio, "RR", "RD"))
  expect_true(all(nzchar(live$direction, keepNA = TRUE)))
  expect_false(any(grepl(
    "irr|rate[- ]ratio",
    live$direction,
    ignore.case = TRUE
  )))
  expect_identical(anyDuplicated(live[c("id", "horizon")]), 0L)
})

if (file.exists(file.path(val_package_root(), ".Rbuildignore"))) {
  test_that("the website articles check each successor in an executable chunk", {
    old <- knitr::opts_chunk$get()
    withr::defer(knitr::opts_chunk$restore(old))
    ids <- character()
    for (name in c("tte-comparison.Rmd", "tte-validation.Rmd")) {
      article <- file.path(val_package_root(), "vignettes", "articles", name)
      expect_true(file.exists(article), info = name)
      path <- withr::local_tempfile(fileext = ".R")
      knitr::purl(article, output = path, documentation = 0L, quiet = TRUE)
      calls <- as.list(parse(path))
      checked <- Filter(
        function(x) return(is.call(x) && identical(x[[1L]], quote(stopifnot))),
        calls
      )
      expect_gt(length(checked), 0L)
      ids <- c(
        ids,
        vapply(
          checked,
          function(x) {
            expect_identical(x[[2L]][[1L]], quote(claim))
            return(x[[2L]][[2L]])
          },
          character(1)
        )
      )
    }
    expect_setequal(ids, unname(vc_ids[!is.na(vc_ids)]))
  })
}

vc_z <- function(e) return(mean(e) * sqrt(length(e)) / sd(e))

# Calculate with the per-replicate errors and both endpoints. No predicate
# or summary function of validation-claims.R supplies an expected value.
test_that("every RD value agrees with its evidence at each declared horizon", {
  f <- vc_files()
  env <- new.env()
  sys.source(f$claims, envir = env)
  ev <- readRDS(f$evidence)
  m <- env$validation_claims(ev)
  m <- m[!is.na(m$id), ]
  checked <- character()
  check <- function(id, part, h, expected, unit = "intervals") {
    key <- paste(id, part, h, unit)
    at <- which(paste(m$id, m$part, m$horizon) == key)
    expect_equal(length(at), 1L, info = key)
    expect_equal(
      m$value[[at]],
      as.numeric(expected),
      tolerance = 1e-12,
      info = key
    )
    expect_true(m$result[at], label = key)
    checked <<- c(checked, key)
    return(invisible(NULL))
  }
  for (h in c(5, 10, 20)) {
    .tte_q <- paste0("rd_h", h)
    exact <- merge(
      ev$validation_reps,
      ev$validation_truth,
      by = c("scenario", "estimand", "quantity")
    )
    .tte_at <- which(exact$quantity == .tte_q)
    ref <- exact[
      .tte_at,
      .(
        n = .N,
        bias = mean(estimate) - first(truth),
        se = sd(estimate) / sqrt(.N),
        z = vc_z(estimate - truth)
      ),
      keyby = .(scenario, estimand, weight)
    ]
    expect_identical(ref$n, rep(c(20L, 20L, 60L, 20L), each = 4))
    check("exact_s1_unbiased", "0", h, ref[scenario == "s1", z])
    check(
      "exact_pp_untruncated_unbiased",
      "0",
      h,
      ref[estimand == "pp" & weight == "untruncated", z]
    )
    check(
      "exact_itt_s2_unbiased",
      "0",
      h,
      ref[scenario == "s2" & estimand == "itt", z]
    )
    shifts <- ref[estimand == "pp", .(delta = bias[1] - bias[2]), by = scenario]
    check(
      "exact_pp_truncation_shift",
      "0",
      h,
      if (h == 20) shifts$delta else shifts$delta[1]
    )
    if (h == 20) {
      check(
        "exact_pp_truncated_biased",
        "0",
        h,
        ref[
          scenario %in%
            c("s2", "s3", "s4") &
            estimand == "pp" &
            weight == "truncated",
          z
        ]
      )
    }
    .tte_at <- which(ev$itt_design_limit$h == h)
    lim <- ev$itt_design_limit[.tte_at]
    itt <- ref[estimand == "itt" & scenario %in% c("s3", "s4")]
    no_cut <- itt[weight == "untruncated"]
    .tte_at <- which(ev$validation_truth$quantity == .tte_q)
    truth <- ev$validation_truth[.tte_at]
    offset <- lim$limit -
      truth[estimand == "itt" & scenario %in% c("s3", "s4"), truth]
    check(
      "exact_itt_design_bias",
      "0",
      h,
      c(itt$bias, (no_cut$bias - offset) / no_cut$se)
    )

    .tte_at <- which(ev$rd_coverage_reps$h == h)
    rc <- ev$rd_coverage_reps[
      .tte_at,
      .(
        n = .N,
        share = sum(truth >= rd_lo & truth <= rd_hi) / 200
      ),
      keyby = scenario
    ]
    expect_identical(rc$scenario, c("s1", "s2", "s4"))
    expect_true(all(rc$n == 200))
    check("rd_coverage_nominal", "0", h, rc$share)
    .tte_at <- which(ev$coverage_reps$h == h)
    cv <- ev$coverage_reps[
      .tte_at,
      .(
        n = .N,
        share = sum(truth >= rd_lo & truth <= rd_hi) / 200,
        error = mean(rd) - first(truth),
        spread = sd(rd)
      ),
      keyby = .(scenario, estimand)
    ]
    expect_identical(cv$n, rep(200L, 6))
    check(
      "coverage_nominal",
      "4",
      h,
      cv[scenario != "s3" | estimand == "pp", share]
    )
    check("coverage_pp_bias_sd", "4", h, cv[estimand == "pp", error / spread])
    s3 <- cv[scenario == "s3" & estimand == "itt"]
    check(
      "coverage_itt_s3_design",
      "4+0",
      h,
      c(s3$error, s3$spread, (s3$error - offset[1]) * sqrt(200) / s3$spread)
    )

    .tte_at <- which(ev$triangle$h == h)
    a <- ev$triangle[.tte_at]
    setorder(a, scenario, -estimand)
    expect_identical(a$scenario, rep(c("s1", "s2", "s3"), each = 2))
    expect_identical(a$estimand, rep(c("pp", "itt"), 3))
    check(
      "tri_single_covers",
      "1",
      h,
      with(
        a,
        c(truth >= sw_lo & truth <= sw_hi, truth >= te_lo & truth <= te_hi)
      )
    )
    check("tri_single_s3_itt_sign", "1", h, a[6L, c(sw_est, te_est) - truth])
    check("tri_gap_pattern", "1", h, abs(a$sw_est - a$te_est))
    .tte_at <- which(ev$triangle_reps$h == h)
    r <- ev$triangle_reps[.tte_at]
    summaries <- r[,
      .(
        n = .N,
        t = vc_z(sw_est - truth),
        u = vc_z(sw_est_untrunc - truth),
        te = vc_z(te_est - truth)
      ),
      keyby = .(scenario, estimand)
    ]
    expect_identical(summaries$n, rep(20L, 6))
    check("tri_s1_s2_bias", "1", h, summaries[scenario != "s3", c(t, u, te)])
    check(
      "tri_s3_pp",
      "1",
      h,
      summaries[scenario == "s3" & estimand == "pp", c(t, u, te)]
    )
    s3 <- r[
      scenario == "s3" & estimand == "itt",
      .(sw_est, sw_est_untrunc, te_est)
    ]
    truth3 <- truth[scenario == "s3" & estimand == "itt", truth]
    check(
      "tri_s3_itt_design",
      "1+0",
      h,
      c(
        colMeans(s3) - truth3,
        vapply(s3, function(x) return(vc_z(x - lim$limit[1])), numeric(1))
      )
    )

    .tte_at <- which(ev$stress_tv$h == h)
    tv <- ev$stress_tv[.tte_at]
    setorder(tv, -estimand, -confounder)
    check(
      "stress_tv",
      "2",
      h,
      with(tv, c(est - truth, truth_se, truth >= lo & truth <= hi))
    )
    if (h == 5) {
      next
    }

    .tte_at <- which(ev$trunc_grid$h == h)
    grid <- ev$trunc_grid[.tte_at]
    combined <- rbind(
      r[
        estimand == "pp",
        .(
          cell = scenario,
          t = sw_est - truth,
          u = sw_est_untrunc - truth,
          te = te_est - truth
        )
      ],
      grid[, .(cell, t = b_sw_trunc, u = b_sw_untrunc, te = b_te)]
    )
    cells <- c(
      "s1",
      "s2",
      "s3",
      "mild",
      "base",
      "harsh",
      "reversed",
      "harmful",
      "unmeasured_loss",
      "unmeasured_adherence"
    )
    errors <- split(combined, factor(combined$cell, cells))
    expect_identical(
      unname(vapply(errors, nrow, integer(1))),
      c(rep(20L, 3), rep(10L, 7))
    )
    by_cell <- function(fun) {
      return(t(vapply(
        errors,
        function(d) {
          return(vapply(d[, .(t, u, te)], fun, numeric(1)))
        },
        numeric(3)
      )))
    }
    b <- by_cell(mean)
    se <- by_cell(function(x) return(sd(x) / sqrt(length(x))))
    spread <- by_cell(sd)
    rmse <- by_cell(function(x) return(sqrt(sum(x^2) / length(x))))
    check("grid_dose_truncated", "2", h, c(b[4:6, 1], se[4:6, 1]))
    check("grid_harsh_unstable", "2", h, spread[6, 2] / spread[6, 1])
    check("grid_te_measured", "2", h, b[4:6, 3] / se[4:6, 3])
    check("grid_reversed_harmful", "2", h, c(b[7:8, ], se[7:8, ]))
    check("grid_unmeasured", "2", h, c(b[9:10, ], se[9:10, ]))
    check("grid_no_dominance", "1+2", h, apply(abs(b[3:10, ]), 1, which.min))
    diff <- b[, 1] - b[, 2]
    check(
      "grid_unmeasured_shift",
      "2",
      h,
      c(max(abs(diff[9:10])), min(abs(diff[4:8])))
    )
    check(
      "grid_truncation_direction",
      "1+2",
      h,
      c(diff[4:8], max(abs(errors$s1$t - errors$s1$u)))
    )
    check("pp_spread", "1+2", h, spread[, 1:2])
    check("pp_rmse", "1+2", h, rmse)
    .tte_at <- which(ev$feedback_grid$h == h)
    fb <- ev$feedback_grid[.tte_at]
    expect_equal(nrow(fb), 10L)
    e <- fb[, .(b_sw_updated, b_sw_frozen, b_te_baseline)]
    check(
      "feedback_boundary",
      "2",
      h,
      c(
        colMeans(e),
        sqrt(vapply(e, var, numeric(1)) / 10 + fb$truth_se[1]^2),
        max(abs(b[4:10, c(1, 3)]))
      )
    )
  }

  stress <- ev$stress
  check(
    "stress_rare_covers",
    "2",
    20,
    stress[cell == "rare_outcome", c(est - truth, lo, hi)]
  )
  check(
    "stress_null_covers",
    "2",
    20,
    stress[cell == "null_effect", c(truth, est, lo, hi)]
  )
  check(
    "stress_attrition",
    "2",
    20,
    stress[cell == "informative_attrition", c(est - truth, lo, hi)]
  )
  check("stress_determinism", "2", 20, unlist(ev$stress_determinism))
  check(
    "stress_harmful",
    "2",
    20,
    ev$stress_harmful[, c(sw_est - truth, sw_est - te_est)]
  )
  check(
    "stress_trunc_monotone",
    "2",
    20,
    ev$stress_trunc[, c(est - truth, wmax_raw)]
  )

  check(
    "plan_ipw_error",
    "3",
    52,
    ev$plan[
      cell == "B_none",
      abs((itt_rd - truth_itt) / (crude_rd - truth_itt))
    ],
    "weeks"
  )
  check(
    "plan_disc",
    "3",
    52,
    ev$plan[
      cell == "DISC",
      c(pp_rd - itt_rd, truth_pp - truth_itt, pp_lo, pp_hi)
    ],
    "weeks"
  )
  mc <- ev$plan_mc[,
    .(
      n = .N,
      pp = vc_z(pp_rd - truth),
      itt = vc_z(itt_rd - truth),
      npp = sum(pp_lo <= truth & truth <= pp_hi),
      nitt = sum(itt_lo <= truth & truth <= itt_hi)
    ),
    keyby = scenario
  ]
  expect_identical(mc$n, c(8L, 8L))
  check(
    "plan_mc",
    "3",
    52,
    c(rbind(mc$pp, mc$itt), rbind(mc$npp, mc$nitt)),
    "weeks"
  )

  programs <- c("swereg", "TrialEmulation", "SEQTaRget", "TTE", "swereg")
  populations <- c("pooled", "first", "enrolled", "pooled", "pooled")
  kg <- ev$packages$reps[
    scenario == "Keogh 2023, scenario 1" & quantity == "rd_h5"
  ]
  truth <- ev$packages$keogh_truth[quantity == "rd_h5"]
  z5 <- vapply(
    seq_along(programs),
    function(i) {
      .tte_at <- which(
        kg$package == programs[i] &
          kg$weight == if (i == 5) "truncated" else "untruncated"
      )
      y <- kg$estimate[.tte_at]
      expect_length(y, 1000L)
      j <- match(populations[i], truth$population)
      return(
        mean(y - truth$truth[j]) / sqrt(var(y) / 1000 + truth$truth_se[j]^2)
      )
    },
    numeric(1)
  )
  check("feedback_weights_keogh", "6", 5, z5, "visits")

  # The replicate records of the RD and the log RR. The truths are exact.
  cells <- ev$packages$cells
  .tte_at <- which(
    ev$packages$reps$package == "swereg" &
      ev$packages$reps$quantity %in% c("rd_h20", "log_rr_h20")
  )
  reps <- ev$packages$reps[.tte_at]
  .tte_at <- which(
    cells$package == "swereg" & cells$quantity %in% c("rd_h20", "log_rr_h20")
  )
  truth <- cells[.tte_at, .(scenario, estimand, quantity, truth, truth_se)]
  expect_true(all(truth$truth_se == 0))
  reps <- merge(reps, truth, by = c("scenario", "estimand", "quantity"))
  means <- reps[,
    .(n = .N, m = mean(estimate), z = vc_z(estimate - truth)),
    keyby = .(quantity, weight, scenario, estimand)
  ]
  expect_identical(means$n, rep(100L, 64))
  one <- function(q, w) {
    return(means[quantity == q & weight == w])
  }
  rr <- one("log_rr_h20", "untruncated")
  rd <- one("rd_h20", "untruncated")
  check("rr_pp_untruncated", "6", 20, rr[estimand == "pp", z])
  lost <- c("s3", "s4")
  check(
    "rr_itt_design",
    "6",
    20,
    c(
      rd[estimand == "itt" & scenario %in% lost, z],
      rr[estimand == "itt" & scenario %in% lost, z]
    )
  )
  check(
    "rr_truncation",
    "6",
    20,
    one("log_rr_h20", "truncated")$m - rr$m
  )
  # Coverage from both ends of each of the 500 intervals.
  kinds <- c(
    cover_rd = "rd_h20",
    cover_rr = "log_rr_h20",
    cover_rd_death = "rd_death_h20"
  )
  .tte_at <- which(
    ev$packages$interval_reps$package == "swereg" &
      ev$packages$interval_reps$quantity %in% names(kinds)
  )
  ends <- ev$packages$interval_reps[.tte_at]
  exact <- function(s, e, q) {
    if (q != "cover_rd_death") {
      .tte_hit <- which(
        truth$scenario == s & truth$estimand == e & truth$quantity == kinds[[q]]
      )
      return(truth$truth[.tte_hit])
    }
    d <- ev$packages$truth_check
    .tte_hit <- which(d$scenario == s & d$estimand == e)
    d <- d[.tte_hit]
    return(d$exact[d$quantity == "death1"] - d$exact[d$quantity == "death0"])
  }
  covered <- ends[,
    .(
      n = .N,
      share = mean(
        lo <= exact(scenario, estimand, quantity) &
          exact(scenario, estimand, quantity) <= hi
      )
    ),
    by = .(quantity, scenario, estimand, weight)
  ]
  expect_true(all(covered$n == 500L))
  covered <- covered[order(
    match(quantity, names(kinds)),
    scenario,
    estimand
  )]
  check(
    "rr_coverage",
    "6",
    20,
    c(
      covered[weight == "untruncated", share],
      covered[weight == "truncated", share]
    )
  )
  expect_setequal(checked, paste(m$id, m$part, m$horizon))
})

test_that("Table 18 shows the standard errors on which its text rests", {
  article <- file.path(
    val_package_root(),
    "vignettes",
    "articles",
    "tte-validation.Rmd"
  )
  # The built package leaves out the website articles.
  skip_if_not(file.exists(article))
  skip_if_not_installed("knitr")
  lines <- readLines(article, warn = FALSE)
  fence <- grep("^```", lines)
  at <- grep("Table 18. RD and RR", lines, fixed = TRUE)
  expect_length(at, 1L)
  code <- lines[(max(fence[fence < at]) + 1L):(min(fence[fence > at]) - 1L)]
  ev <- readRDS(vc_files()$evidence)
  env <- new.env(parent = asNamespace("data.table"))
  env$pk <- data.table::as.data.table(ev$packages$cells)[package == "swereg"]
  # The table is the value of the kable() call.
  calls <- as.list(parse(text = code))
  is_table <- vapply(
    calls,
    function(x) return(identical(x[[1L]], quote(knitr::kable))),
    logical(1)
  )
  for (x in calls[!is_table]) {
    eval(x, env)
  }
  expect_equal(sum(is_table), 1L)
  shown <- eval(calls[[which(is_table)]][[2L]], env)
  heads <- as.character(eval(calls[[which(is_table)]]$col.names, env))
  data.table::setnames(shown, heads)
  expect_true(all(c("SE of mean RD", "SE of mean log RR") %in% heads))

  cells <- ev$packages$cells
  number <- function(name) return(as.numeric(sub(" / .*", "", shown[[name]])))
  se <- function(q) {
    d <- cells[cells$package == "swereg" & cells$quantity == q, ]
    key <- paste(d$scenario, toupper(d$estimand))
    return(d$swereg_se[match(paste(shown$Scenario, shown$Estimand), key)])
  }
  expect_equal(number("SE of mean RD"), round(se("rd_h20"), 4))
  expect_equal(number("SE of mean log RR"), round(se("log_rr_h20"), 4))
  # A reader can repeat both statements from the cells of the table.
  z_rd <- (number("Mean RD") - number("True RD")) / number("SE of mean RD")
  z_rr <- log(number("Mean RR") / number("True RR")) /
    number("SE of mean log RR")
  pp <- shown$Estimand == "PP"
  loss <- !pp & shown$Scenario %in% c("s3", "s4")
  expect_true(all(abs(z_rr[pp]) <= 3))
  expect_true(all(abs(z_rd[loss]) <= 3))
  expect_true(all(abs(z_rr[loss]) > 3))
})
