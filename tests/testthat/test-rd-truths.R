# The direct simulations in dev/simulate_rd_truths.R draw events under
# intervention. They never read a swereg fit or a risk recursion.
test_that("the helpers and the evidence generator do not call rate ratio methods", {
  helpers <- list.files(test_path(), "^helper-.*[.]R$", full.names = TRUE)
  expect_true(all(
    paste0(
      "helper-tte",
      c(
        "_itt",
        "_scenarios",
        "_period",
        "_competing",
        "_validation",
        "_stress",
        "plan_truth"
      ),
      ".R"
    ) %in%
      basename(helpers)
  ))
  script <- file.path(
    val_package_root(),
    "dev",
    "generate_validation_evidence.R"
  )
  if (file.exists(file.path(val_package_root(), ".Rbuildignore"))) {
    expect_true(file.exists(script))
  }
  if (file.exists(script)) {
    helpers <- c(helpers, script)
  }
  forbidden <- c(
    "irr",
    "irr_by_subgroup",
    "heterogeneity_test",
    "effect_modification_test",
    "tteenrollment_irr_combine",
    "tteenrollment_combined_combine",
    ".tte_fit_irr"
  )
  for (path in helpers) {
    tokens <- utils::getParseData(parse(path, keep.source = TRUE))
    symbols <- tokens$text[tokens$token == "SYMBOL_FUNCTION_CALL"]
    expect_identical(
      intersect(symbols, forbidden),
      character(),
      info = basename(path)
    )
  }
})

.rd_reference <- function(scenario, estimand) {
  h <- c(5L, 10L, 20L)
  if (scenario %in% c("A", "B", "DISC")) {
    rd <- if (scenario == "DISC") ttm_truth("A", 0.04) else ttm_truth(scenario)
    return(data.table::data.table(h = 52L, rd = rd[[estimand]], se = 0))
  }
  if (scenario %in% c("none", "both", "mix", "effect")) {
    tr <- per_truth(scenario, estimand)
    return(data.table::data.table(h = 52L, rd = tr$value, se = tr$se))
  }
  if (scenario == "feedback") {
    return(tv_truth(estimand, h))
  }
  if (scenario %in% c("s1", "s2", "s3", "s4")) {
    tr <- scen_truth_risk_exact(scenario, estimand)
    rd <- tr$rd[match(h, tr$h)]
  } else if (startsWith(scenario, "limit_")) {
    limit <- val_itt_design_limit(sub("limit_", "", scenario))
    rd <- limit$limit[match(h, limit$h)]
  } else {
    rd <- stress_truth(
      estimand,
      h,
      lor = switch(scenario, null = 0, harmful = 0.7, -0.7),
      out_int = if (scenario == "rare") -6 else -3.5,
      unmeasured = scenario == "unmeasured"
    )
  }
  return(data.table::data.table(h = h, rd = rd, se = 0))
}

test_that("each risk difference agrees with the independent event simulation", {
  stored <- data.table::fread(test_path("fixtures", "rd-simulated.csv"))
  cases <- c(
    "s1",
    "s2",
    "s3",
    "s4",
    "harmful",
    "rare",
    "null",
    "unmeasured",
    "feedback",
    "limit_s3",
    "limit_s4",
    "A",
    "B",
    "DISC",
    "none",
    "both",
    "mix",
    "effect"
  )
  expect_setequal(unique(stored$scenario), cases)
  for (sc in cases) {
    arms <- switch(
      sc,
      unmeasured = "pp",
      limit_s3 = ,
      limit_s4 = "itt",
      c("itt", "pp")
    )
    h <- if (sc %in% c("A", "B", "DISC", "none", "both", "mix", "effect")) {
      52L
    } else {
      c(5L, 10L, 20L)
    }
    expect_identical(sum(stored$scenario == sc), length(arms) * length(h))
    for (est in arms) {
      .tte_at <- which(stored$scenario == sc & stored$estimand == est)
      x <- stored[.tte_at]
      label <- paste(sc, est)
      expect_identical(x$h, h, info = label)
      expect_true(all(x$n >= 2e6 & is.finite(x$se) & x$se > 0), info = label)
      tr <- .rd_reference(sc, est)
      expect_identical(tr$h, h, info = label)
      if (sc == "feedback") {
        expect_true(all(tr$se > 0))
      }
      z <- (tr$rd - x$simulated) / sqrt(x$se^2 + tr$se^2)
      expect_true(
        all(abs(z) <= 3),
        info = paste(label, paste(signif(z, 4), collapse = " "))
      )
    }
  }
  # The stress and truncation grids share the protective s2 outcome model.
  for (est in c("itt", "pp")) {
    h <- c(5L, 10L, 20L)
    expect_equal(
      stress_truth(est, h, -0.7),
      scen_truth_risk_exact("s2", est)$rd[h],
      tolerance = 1e-12
    )
  }
})
