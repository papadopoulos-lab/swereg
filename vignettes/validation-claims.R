.vc_claim <- function(
  id,
  part,
  h,
  direction,
  value,
  result,
  old_id = id,
  unit = "intervals",
  quantity = "RD"
) {
  d <- data.frame(
    old_id,
    id,
    quantity,
    part,
    horizon = paste(h, unit),
    direction,
    result = all(result)
  )
  d$value <- list(as.numeric(value))
  return(d)
}

.vc_covers <- function(lo, target, hi) {
  return(is.finite(lo) & is.finite(hi) & lo <= target & target <= hi)
}

.vc_interval <- function(bias, se) {
  return(abs(bias) <= stats::qnorm(0.975) * se)
}

.vc_exact <- function(ev, h) {
  x <- as.data.frame(ev$validation_summary)
  x <- x[x$quantity == paste0("rd_h", h), ]
  x <- x[order(x$scenario, x$estimand, x$weight), ]
  p <- x[x$estimand == "pp", ]
  t <- p[p$weight == "truncated", ]
  u <- p[p$weight == "untruncated", ]
  s1 <- x$z[x$scenario == "s1"]
  s2 <- x$z[x$scenario == "s2" & x$estimand == "itt"]
  shift <- t$mean_estimate - u$mean_estimate
  cv <- as.data.frame(ev$rd_coverage)
  cv <- cv[cv$h == h, ]
  cv <- cv[order(cv$scenario), ]
  j <- if (h == 20) 1:4 else 1L
  itt <- x[x$estimand == "itt" & x$scenario %in% c("s3", "s4"), ]
  uncut <- itt[itt$weight == "untruncated", ]
  lim <- as.data.frame(ev$itt_design_limit)
  lim <- lim[lim$h == h, ]
  delta <- lim$bias[match(uncut$scenario, lim$scenario)]
  design <- (uncut$bias - delta) / uncut$mc_se
  out <- rbind(
    .vc_claim(
      "exact_s1_unbiased",
      "0",
      h,
      "s1, both estimands and weights within 3.5 SE",
      s1,
      length(s1) == 4 && all(abs(s1) <= 3.5)
    ),
    .vc_claim(
      "exact_pp_untruncated_unbiased",
      "0",
      h,
      "s1 to s4 untruncated PP within 3.5 SE",
      u$z,
      nrow(u) == 4 && all(abs(u$z) <= 3.5)
    ),
    .vc_claim(
      "exact_itt_s2_unbiased",
      "0",
      h,
      "s2 ITT with both weights within 3.5 SE",
      s2,
      length(s2) == 2 && all(abs(s2) <= 3.5)
    ),
    .vc_claim(
      "exact_pp_truncation_shift",
      "0",
      h,
      if (h == 20) {
        "s1 below 0.0005, s2 to s4 higher with greater absolute bias"
      } else {
        "s1 below 0.0005"
      },
      shift[j],
      abs(shift[1]) < 0.0005 &&
        (h != 20 || all(shift[-1] > 0 & abs(t$bias[-1]) > abs(u$bias[-1])))
    ),
    .vc_claim(
      "exact_itt_design_bias",
      "0",
      h,
      if (h == 20) {
        "s3 and s4 ITT means below truth, untruncated within 3.5 SE of limit"
      } else {
        "s3 and s4 ITT means above truth, untruncated within 3.5 SE of limit"
      },
      c(itt$bias, design),
      nrow(itt) == 4 &&
        all(abs(design) <= 3.5) &&
        all(sign(itt$bias) == if (h == 20) -1 else 1)
    ),
    .vc_claim(
      "rd_coverage_nominal",
      "0",
      h,
      "Untruncated PP coverage in [0.90, 0.99]",
      cv$coverage,
      identical(cv$scenario, c("s1", "s2", "s4")) &&
        all(cv$R == 200 & cv$coverage >= 0.90 & cv$coverage <= 0.99)
    )
  )
  if (h == 20) {
    out <- rbind(
      out,
      .vc_claim(
        "exact_pp_truncated_biased",
        "0",
        h,
        "s2, s3 and s4 truncated PP above 3.5 SE",
        t$z[2:4],
        t$z[2:4] > 3.5,
        old_id = "exact_pp_truncated_biased_s3_s4"
      )
    )
  }
  return(out)
}

.vc_plan <- function(ev) {
  x <- as.data.frame(ev$plan)
  b <- x[x$cell == "B_none", ]
  d <- x[x$cell == "DISC", ]
  err <- abs(b$itt_rd - b$truth_itt) / abs(b$crude_rd - b$truth_itt)
  draws <- split(as.data.frame(ev$plan_mc), ev$plan_mc$scenario)
  mc <- do.call(
    rbind,
    lapply(draws, function(r) {
      stopifnot(nrow(r) == 8)
      error <- cbind(r$pp_rd, r$itt_rd) - r$truth
      covered <- .vc_covers(
        cbind(r$pp_lo, r$itt_lo),
        r$truth,
        cbind(r$pp_hi, r$itt_hi)
      )
      return(cbind(
        z = colMeans(error) / (apply(error, 2, stats::sd) / sqrt(8)),
        n = colSums(covered)
      ))
    })
  )
  missed <- vapply(
    draws,
    function(r) {
      pp <- r$seed[!.vc_covers(r$pp_lo, r$truth, r$pp_hi)]
      itt <- r$seed[!.vc_covers(r$itt_lo, r$truth, r$itt_hi)]
      return(identical(pp, 5004L) && identical(itt, 5004L))
    },
    logical(1)
  )
  return(rbind(
    .vc_claim(
      "plan_ipw_error",
      "3",
      52,
      "B without loss, weighted ITT error below 10% of crude error",
      err,
      nrow(b) == 1 && err < 0.1,
      old_id = "plan_ipw_removes_confounding",
      unit = "weeks"
    ),
    .vc_claim(
      "plan_disc",
      "3",
      52,
      "Discontinuation, PP exceeds ITT and covers its target",
      c(d$pp_rd - d$itt_rd, d$truth_pp - d$truth_itt, d$pp_lo, d$pp_hi),
      nrow(d) == 1 &&
        d$truth_pp > d$truth_itt &&
        d$pp_rd - d$itt_rd > 0.03 &&
        .vc_covers(d$pp_lo, d$truth_pp, d$pp_hi) &&
        !.vc_covers(d$itt_lo, d$truth_itt, d$itt_hi),
      unit = "weeks"
    ),
    .vc_claim(
      "plan_mc",
      "3",
      52,
      "A and B within 3.5 SE and at least six of eight intervals cover",
      mc,
      nrow(mc) == 4 &&
        all(missed) &&
        all(abs(mc[, "z"]) <= 3.5 & mc[, "n"] >= 6),
      unit = "weeks"
    )
  ))
}

.vc_coverage <- function(ev, h) {
  x <- as.data.frame(ev$coverage)
  x <- x[x$h == h, ]
  x <- x[order(x$scenario, x$estimand), ]
  pp <- x[x$estimand == "pp", ]
  ratio <- pp$mc_mean_bias / pp$mc_sd
  s3 <- x$scenario == "s3" & x$estimand == "itt"
  other <- x$coverage[!s3]
  i <- x[s3, ]
  lim <- as.data.frame(ev$itt_design_limit)
  delta <- lim$bias[lim$scenario == "s3" & lim$h == h]
  z <- (i$mc_mean_bias - delta) / (i$mc_sd / sqrt(i$n_fit))
  return(rbind(
    .vc_claim(
      "coverage_nominal",
      "4",
      h,
      "PP and s1 to s2 ITT coverage in [0.90, 0.99]",
      other,
      length(other) == 5 &&
        all(x$M == 200) &&
        all(other >= 0.90 & other <= 0.99)
    ),
    .vc_claim(
      "coverage_pp_bias_sd",
      "4",
      h,
      if (h == 5) "All PP below 0.25 SD" else "Only s3 PP exceeds 0.25 SD",
      ratio,
      identical(abs(ratio) < 0.25, c(TRUE, TRUE, h == 5)) &&
        (h == 5 || ratio[3] > 0.25),
      old_id = "coverage_pp_bias_small"
    ),
    .vc_claim(
      "coverage_itt_s3_design",
      "4+0",
      h,
      "s3 ITT above truth, below one third SD and within 3.5 SE of limit",
      c(i$mc_mean_bias, i$mc_sd, z),
      nrow(i) == 1 &&
        i$mc_mean_bias > 0 &&
        i$mc_mean_bias < i$mc_sd / 3 &&
        abs(z) <= 3.5
    )
  ))
}

.vc_keogh <- function(ev) {
  x <- as.data.frame(ev$packages$cells)
  x <- x[x$scenario == "Keogh 2023, scenario 1" & x$quantity == "rd_h5", ]
  stopifnot(nrow(x) == 4)
  x <- x[match(c("swereg", "TrialEmulation", "SEQTaRget", "TTE"), x$package), ]
  z <- (x$package_estimate - x$truth) / sqrt(x$package_se^2 + x$truth_se^2)
  r <- as.data.frame(ev$packages$reps)
  a <- r$estimate[
    r$scenario == "Keogh 2023, scenario 1" &
      r$quantity == "rd_h5" &
      r$package == "swereg" &
      r$weight == "truncated"
  ]
  cut <- (mean(a) - x$truth[1]) /
    sqrt(stats::var(a) / length(a) + x$truth_se[1]^2)
  return(.vc_claim(
    "feedback_weights_keogh",
    "6",
    5,
    "All four untruncated fits within 3 SE, truncated swereg above 3 SE",
    c(z, cut),
    length(a) == 1000 && all(x$R == 1000) && all(abs(z) <= 3) && cut > 3,
    unit = "visits"
  ))
}

# The risk ratio on the log scale and the risk difference of the same runs.
# The first set holds 100 data sets for each scenario and estimand, and the
# coverage 500.
.vc_ratio <- function(ev) {
  x <- as.data.frame(ev$packages$cells)
  x <- x[x$package == "swereg", ]
  pick <- function(q) {
    d <- x[x$quantity == q, ]
    return(d[order(d$scenario, d$estimand), ])
  }
  rd <- pick("rd_h20")
  rr <- pick("log_rr_h20")
  stopifnot(
    nrow(rd) == 16,
    identical(rd$scenario, rr$scenario),
    identical(rd$estimand, rr$estimand),
    all(rd$R == 100 & rr$R == 100)
  )
  z <- function(d) {
    return((d$swereg - d$truth) / sqrt(d$swereg_se^2 + d$truth_se^2))
  }
  pp <- rr$estimand == "pp"
  loss <- !pp & rr$scenario %in% c("s3", "s4")
  shift <- rr$swereg_truncated - rr$swereg
  farther <- abs(rr$swereg_truncated - rr$truth) > abs(rr$swereg - rr$truth)
  s1 <- startsWith(rr$scenario, "s1")
  informative <- !pp & grepl("^s[34]", rr$scenario)
  cover_rr <- pick("cover_rr")
  cover <- rbind(pick("cover_rd"), cover_rr, pick("cover_rd_death"))
  low <- cover$quantity == "cover_rd_death" &
    cover$scenario == "s4 + death" &
    cover$estimand == "pp"
  claim <- function(id, direction, value, result) {
    return(.vc_claim(id, "6", 20, direction, value, result, quantity = "RR"))
  }
  return(rbind(
    claim(
      "rr_pp_untruncated",
      "Every untruncated PP mean within 3 SE",
      z(rr)[pp],
      sum(pp) == 8 && all(abs(z(rr)[pp]) <= 3)
    ),
    claim(
      "rr_itt_design",
      "s3 and s4 ITT without death, RD within 3 SE and RR beyond 3 SE",
      c(z(rd)[loss], z(rr)[loss]),
      sum(loss) == 2 && all(abs(z(rd)[loss]) <= 3 & abs(z(rr)[loss]) > 3)
    ),
    claim(
      "rr_truncation",
      "Towards 1 except in s1, away from the truth in PP, towards it in s3 and s4 ITT",
      shift,
      all(rr$swereg < 0) &&
        all(abs(shift[s1]) < 1e-5) &&
        all(shift[!s1] > 0 & rr$swereg_truncated[!s1] < 0) &&
        all(farther[pp & !s1]) &&
        !any(farther[informative])
    ),
    claim(
      "rr_coverage",
      "Only the death RD with truncated weights in s4 with death below 0.92",
      c(cover$swereg, cover$swereg_truncated),
      all(cover$R == 500) &&
        sum(low) == 1 &&
        all(cover$swereg >= 0.92) &&
        all(cover$swereg_truncated[!low] >= 0.92) &&
        cover$swereg_truncated[low] < 0.92
    )
  ))
}

.vc_triangle <- function(ev, h) {
  a <- as.data.frame(ev$triangle)
  a <- a[a$h == h, ]
  a <- a[order(a$scenario, a$estimand == "itt"), ]
  sw <- .vc_covers(a$sw_lo, a$truth, a$sw_hi)
  te <- .vc_covers(a$te_lo, a$truth, a$te_hi)
  gap <- abs(a$sw_est - a$te_est)
  errors <- c(a$sw_est[6], a$te_est[6]) - a$truth[6]
  r <- as.data.frame(ev$triangle_reps)
  r <- r[r$h == h, ]
  group <- paste(r$scenario, r$estimand)
  stopifnot(length(unique(group)) == 6, all(table(group) == 20))
  e <- as.matrix(r[c("sw_est", "sw_est_untrunc", "te_est")]) - r$truth
  b <- rowsum(e, group) / 20
  se <- sqrt(rowsum((e - b[group, ])^2, group) / (19 * 20))
  z <- b / se
  first <- z[c("s1 itt", "s1 pp", "s2 itt", "s2 pp"), ]
  pp <- z["s3 pp", ]
  itt <- b["s3 itt", ]
  lim <- as.data.frame(ev$itt_design_limit)
  delta <- lim$bias[lim$scenario == "s3" & lim$h == h]
  design <- (itt - delta) / se["s3 itt", ]
  return(rbind(
    .vc_claim(
      "tri_single_covers",
      "1",
      h,
      if (h == 20) "Only swereg PP in s3 misses" else "All intervals cover",
      c(sw, te),
      identical(sw, c(rep(TRUE, 4), h != 20, TRUE)) && all(te)
    ),
    .vc_claim(
      "tri_single_s3_itt_sign",
      "1",
      h,
      switch(
        as.character(h),
        "5" = "Both above",
        "10" = "Both below",
        "20" = "Only swereg above"
      ),
      errors,
      all(sign(errors) == c(if (h == 10) -1 else 1, if (h == 5) 1 else -1)),
      old_id = "tri_single_s3_itt_below"
    ),
    .vc_claim(
      "tri_gap_pattern",
      "1",
      h,
      if (h == 20) {
        "Both s1 gaps below 0.001, largest ITT exceeds smallest PP in s2 and s3"
      } else {
        "Largest s1 gap exceeds 0.001, largest ITT exceeds smallest PP in s2 and s3"
      },
      gap,
      max(gap[c(4, 6)]) > min(gap[c(3, 5)]) &&
        (if (h == 20) max(gap[1:2]) < 0.001 else max(gap[1:2]) > 0.001)
    ),
    .vc_claim(
      "tri_s1_s2_bias",
      "1",
      h,
      if (h == 20) {
        "Only truncated s2 PP exceeds 3.5 SE"
      } else {
        "All within 3.5 SE"
      },
      first,
      all(abs(first[-4]) <= 3.5) &&
        (if (h == 20) first[4] > 3.5 else abs(first[4]) <= 3.5),
      old_id = "tri_s1_s2_unbiased"
    ),
    .vc_claim(
      "tri_s3_pp",
      "1",
      h,
      if (h == 5) "All within 3.5 SE" else "Only truncated PP exceeds 3.5 SE",
      pp,
      all(abs(pp[-1]) <= 3.5) &&
        (if (h == 5) abs(pp[1]) <= 3.5 else pp[1] > 3.5)
    ),
    .vc_claim(
      "tri_s3_itt_design",
      "1+0",
      h,
      "Both swereg means above truth, all within 3.5 SE of the limit",
      c(itt, design),
      all(itt[1:2] > 0) &&
        (if (h == 5) itt[3] > 0 else itt[3] < 0) &&
        all(abs(design) <= 3.5)
    )
  ))
}

.vc_stress <- function(ev) {
  s <- as.data.frame(ev$stress)
  s <- s[s$h == 20, ]
  rare <- s[s$cell == "rare_outcome", ]
  null <- s[s$cell == "null_effect", ]
  loss <- s[s$cell == "informative_attrition", ]
  same <- ev$stress_determinism
  x <- ev$stress_harmful
  err <- x$sw_est - x$truth
  gap <- x$sw_est - x$te_est
  trunc <- ev$stress_trunc
  return(rbind(
    .vc_claim(
      "stress_rare_covers",
      "2",
      20,
      "Both cover, absolute errors below 0.005",
      c(rare$est - rare$truth, rare$lo, rare$hi),
      nrow(rare) == 2 &&
        all(
          abs(rare$est - rare$truth) < 0.005 &
            .vc_covers(rare$lo, rare$truth, rare$hi)
        )
    ),
    .vc_claim(
      "stress_null_covers",
      "2",
      20,
      "ITT covers zero, absolute error below 0.03",
      c(null$truth, null$est, null$lo, null$hi),
      nrow(null) == 1 &&
        abs(null$truth) <= 1e-12 &&
        .vc_covers(null$lo, 0, null$hi) &&
        abs(null$est - null$truth) < 0.03
    ),
    .vc_claim(
      "stress_attrition",
      "2",
      20,
      "Both intervals cover, ITT estimate above target",
      c(loss$est - loss$truth, loss$lo, loss$hi),
      nrow(loss) == 2 &&
        all(.vc_covers(loss$lo, loss$truth, loss$hi)) &&
        abs(loss$est[1] - loss$truth[1]) < 0.04 &&
        loss$est[2] > loss$truth[2]
    ),
    .vc_claim(
      "stress_determinism",
      "2",
      20,
      "Repeated PP fits agree exactly",
      c(same$identical, same$max_abs_delta),
      same$identical && same$max_abs_delta == 0
    ),
    .vc_claim(
      "stress_harmful",
      "2",
      20,
      "Positive ITT errors, absolute bias and gap below 0.02",
      c(err, gap),
      length(err) == 3 &&
        all(err > 0) &&
        max(abs(gap)) < min(err) &&
        abs(mean(err)) < 0.02 &&
        max(abs(gap)) < 0.02
    ),
    .vc_claim(
      "stress_trunc_monotone",
      "2",
      20,
      "Larger ITT errors toward zero at tighter percentiles",
      c(trunc$est - trunc$truth, trunc$wmax_raw),
      identical(
        trunc$trunc_percentiles,
        c("0.5 / 99.5", "1.0 / 99.0", "5.0 / 95.0")
      ) &&
        all(trunc$wmax_raw > 100 & trunc$est < 0 & trunc$est > trunc$truth) &&
        all(diff(trunc$est) > 0)
    )
  ))
}

.vc_tv <- function(ev, h) {
  x <- as.data.frame(ev$stress_tv)
  x <- x[x$h == h, ]
  x <- x[
    match(
      c("pp updated", "pp frozen", "itt updated"),
      paste(x$estimand, x$confounder)
    ),
  ]
  err <- x$est - x$truth
  covered <- .vc_covers(x$lo, x$truth, x$hi)
  return(.vc_claim(
    "stress_tv",
    "2",
    h,
    if (h == 5) {
      "All cover, frozen PP closer"
    } else {
      "All cover, updated PP closer"
    },
    c(err, x$truth_se, covered),
    all(covered) &&
      (if (h == 5) abs(err[2]) < abs(err[1]) else abs(err[1]) < abs(err[2])) &&
      (h != 20 ||
        (abs(err[1]) + 6 * x$truth_se[1] < abs(err[2]) &&
          abs(err[3]) + 3 * x$truth_se[3] < 0.02))
  ))
}

# The order in each matrix is truncated swereg, untruncated swereg and
# TrialEmulation. Keep the two horizons separate throughout.
.vc_grid <- function(ev, h) {
  g <- as.data.frame(ev$trunc_grid)
  g <- g[g$h == h, ]
  tri <- as.data.frame(ev$triangle_reps)
  tri <- tri[tri$h == h & tri$estimand == "pp", ]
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
  errors <- rbind(
    as.matrix(tri[c("sw_est", "sw_est_untrunc", "te_est")]) - tri$truth,
    as.matrix(g[c("b_sw_trunc", "b_sw_untrunc", "b_te")])
  )
  group <- factor(c(tri$scenario, g$cell), levels = cells)
  n <- as.numeric(table(group))
  stopifnot(identical(n, c(rep(20, 3), rep(10, 7))))
  b <- rowsum(errors, group) / n
  rmse <- sqrt(rowsum(errors^2, group) / n)
  spread <- sqrt(rowsum((errors - b[group, ])^2, group) / (n - 1))
  se <- spread / sqrt(n)
  dose <- c("mild", "base", "harsh")
  rev_harm <- c("reversed", "harmful")
  unmeasured <- c("unmeasured_loss", "unmeasured_adherence")
  d <- b[c(dose, rev_harm), 1] - b[c(dose, rev_harm), 2]
  largest <- max(abs(
    tri$sw_est[tri$scenario == "s1"] - tri$sw_est_untrunc[tri$scenario == "s1"]
  ))
  winners <- apply(abs(b[3:10, ]), 1, which.min)
  best <- apply(rmse, 1, which.min)
  cuts <- rmse[, 1] < rmse[, 2]
  other <- rmse[, 1] > rmse[, 2]
  ratio <- rmse[, 2] / rmse[, 1]
  top <- names(sort(ratio, decreasing = TRUE))[1:2]
  rv <- b[rev_harm, ]
  rv_se <- se[rev_harm, ]
  um <- b[unmeasured, ]
  um_se <- se[unmeasured, ]
  shift <- max(abs(um[, 1] - um[, 2]))
  fb <- as.data.frame(ev$feedback_summary)
  fb <- fb[fb$h == h, ]
  bias <- c(fb$updated, fb$frozen, fb$te_baseline)
  combined <- c(fb$se_updated, fb$se_frozen, fb$se_te)
  maximum <- max(abs(b[4:10, c(1, 3)]))
  inside <- .vc_interval(um, um_se)
  return(rbind(
    .vc_claim(
      "grid_dose_truncated",
      "2",
      h,
      "Positive and increasing, all exclude zero",
      c(b[dose, 1], se[dose, 1]),
      all(b[dose, 1] > 0) &&
        all(diff(b[dose, 1]) > 0) &&
        !any(.vc_interval(b[dose, 1], se[dose, 1]))
    ),
    .vc_claim(
      "grid_harsh_unstable",
      "2",
      h,
      "Harsh untruncated SD exceeds twice the truncated SD",
      spread["harsh", 2] / spread["harsh", 1],
      spread["harsh", 2] > 2 * spread["harsh", 1]
    ),
    .vc_claim(
      "grid_te_measured",
      "2",
      h,
      "Only harsh excludes zero, above",
      b[dose, 3] / se[dose, 3],
      all(.vc_interval(b[dose, 3], se[dose, 3]) == c(TRUE, TRUE, FALSE)) &&
        b["harsh", 3] > 0
    ),
    .vc_claim(
      "grid_unmeasured_shift",
      "2",
      h,
      if (h == 10) {
        "Largest unmeasured shift exceeds smallest measured"
      } else {
        "Unmeasured shifts smaller"
      },
      c(shift, min(abs(d))),
      if (h == 10) shift > min(abs(d)) else shift < min(abs(d)),
      old_id = "grid_unmeasured_silent"
    ),
    .vc_claim(
      "feedback_boundary",
      "2",
      h,
      if (h == 10) {
        "All above 3.5 SE, updated PP closest, none above twice the grid maximum"
      } else {
        "Only frozen above 3.5 SE, TrialEmulation closest, none above twice the grid maximum"
      },
      c(bias, combined, maximum),
      length(bias) == 3 &&
        all(bias > 0) &&
        all((abs(bias) > 3.5 * combined) == c(h == 10, TRUE, h == 10)) &&
        all(abs(bias) <= 2 * maximum) &&
        which.min(abs(bias)) == (if (h == 10) 1 else 3)
    ),
    .vc_claim(
      "grid_reversed_harmful",
      "2",
      h,
      "All reversed intervals contain zero, only truncated harm excludes zero",
      c(rv, rv_se),
      all(.vc_interval(rv, rv_se) == matrix(c(TRUE, FALSE, rep(TRUE, 4)), 2)) &&
        all(rv[, 1] > 0) &&
        all(rv[, 2] < 0) &&
        all(sign(rv[, 3]) == if (h == 10) c(-1, 1) else c(1, -1))
    ),
    .vc_claim(
      "grid_no_dominance",
      "1+2",
      h,
      "Different absolute bias winners with base or s3",
      winners,
      length(unique(winners[-1])) > 1 &&
        length(unique(winners[names(winners) != "base"])) > 1
    ),
    .vc_claim(
      "grid_unmeasured",
      "2",
      h,
      "Loss biases positive, truncation has smallest absolute bias for adherence",
      c(um, um_se),
      all(um[1, ] > 0) &&
        all(diff(um[1, ]) < 0) &&
        !any(inside[1, ]) &&
        all(um[2, 2:3] < 0) &&
        (if (h == 10) um[2, 1] > 0 else um[2, 1] < 0) &&
        all(order(abs(um[2, ])) == if (h == 10) c(1, 2, 3) else c(1, 3, 2)) &&
        all(inside[2, ] == c(TRUE, h == 10, h == 10))
    ),
    .vc_claim(
      "grid_truncation_direction",
      "1+2",
      h,
      "Up except in harsh, below 0.0005 in s1",
      c(d, largest),
      all(d[-3] > 0) && d[3] < 0 && largest < 0.0005
    ),
    .vc_claim(
      "pp_spread",
      "1+2",
      h,
      "At most 0.001 excess SD, largest reduction ratio in harsh",
      spread[, 1:2],
      all(spread[, 1] <= spread[, 2] + 0.001) &&
        which.max(spread[, 2] / spread[, 1]) == 6
    ),
    .vc_claim(
      "pp_rmse",
      "1+2",
      h,
      "Lower truncated RMSE in a majority, largest ratios in harsh and harmful",
      rmse,
      sum(cuts) > 5 &&
        any(other) &&
        all(cuts | other) &&
        setequal(top, c("harmful", "harsh")) &&
        all(abs(b[other, 2]) < abs(b[other, 1])) &&
        length(unique(best)) > 1 &&
        max(rmse[, 1]) < max(rmse[, 2])
    )
  ))
}
# Each result says whether the article describes the observations correctly.
# The direction records exceptions to predictions in dev/validation_evidence.md.
validation_claims <- function(ev) {
  h <- c(5, 10, 20)
  gone <- data.frame(
    old_id = "exact_s1_truths_equal",
    id = NA_character_,
    quantity = NA_character_,
    part = "0",
    horizon = NA_character_,
    direction = "Only the incidence rate ratio had these two truths.",
    result = NA
  )
  gone$value <- list(numeric())
  return(rbind(
    gone,
    do.call(rbind, lapply(h, function(k) return(.vc_exact(ev, k)))),
    do.call(rbind, lapply(h, function(k) return(.vc_triangle(ev, k)))),
    do.call(rbind, lapply(h, function(k) return(.vc_tv(ev, k)))),
    .vc_stress(ev),
    do.call(rbind, lapply(c(10, 20), function(k) return(.vc_grid(ev, k)))),
    .vc_plan(ev),
    do.call(rbind, lapply(h, function(k) return(.vc_coverage(ev, k)))),
    .vc_keogh(ev),
    .vc_ratio(ev)
  ))
}
