# Three arms with one reference, and no intention-to-treat estimate.

test_that("the arms follow the stored order in every exhibit", {
  r <- exh_three_arms()
  order <- c("oral", "patch", "none")
  expect_identical(
    unique(swereg::tteplan_flow_data(r)$arm),
    order
  )
  expect_identical(
    unique(swereg::tteplan_table1_data(r)$arm),
    c("overall", order)
  )
  expect_identical(unique(swereg::tteplan_risk_data(r)$arm), order)
  expect_identical(swereg::tteplan_estimates_data(r)$arm, order[1:2])
  expect_identical(unique(swereg::tteplan_adherence_data(r)$arm), order)
  expect_identical(swereg::tteplan_feasibility_data(r)$arm, order)
  adherence <- swereg::tteplan_adherence_data(r)
  expect_equal(adherence$percent, c(90, 80, 85, 70, 100, 99))
  # Without an order, the reference comes last.
  r$arms$order <- NULL
  expect_identical(
    unique(swereg::tteplan_risk_data(r)$arm),
    c("patch", "oral", "none")
  )
})

test_that("two contrasts share the reference in the forest and the table", {
  r <- exh_three_arms()
  d <- swereg::tteplan_estimates_data(r)
  expect_identical(unique(d$reference_arm), "none")
  expect_equal(d$rd, c(-0.004, 0.002))
  q <- swereg::tteplan_forest_plot(d)
  expect_identical(
    ggplot2::layer_data(q[[1L]], 2L)$label,
    c(
      "Drug by route (Oral drug vs No drug)",
      "Drug by route (Patch vs No drug)"
    )
  )
  # A label of the caller cannot tell the contrasts apart either.
  d <- swereg::tteplan_estimates_data(r, labels = c("01" = "By route"))
  expect_match(
    swereg::tteplan_estimates_table(d)$Analysis,
    "^By route \\((Oral drug|Patch) vs No drug\\)$"
  )
  # A comparison of two arms needs no pair beside the label of the caller.
  one <- r
  one$arms <- r$arms[arm != "patch"]
  expect_identical(
    swereg::tteplan_estimates_table(
      swereg::tteplan_estimates_data(one, labels = c("01" = "By route"))
    )$Analysis,
    "By route"
  )
})

test_that("Table 1 has one standardised difference per contrast", {
  tab <- swereg::tteplan_table1(
    swereg::tteplan_table1_data(exh_three_arms())
  )
  expect_identical(
    names(tab),
    c(
      "Variable",
      "Level",
      "Overall",
      "Oral drug",
      "Patch",
      "No drug",
      "SMD, Oral drug",
      "SMD, Patch"
    )
  )
  age <- tab[which(tab$Variable == "Age"), ]
  expect_identical(age$Patch, "52.00 (4.20)")
  expect_identical(age$`SMD, Oral drug`, "0.020")
  expect_identical(age$`SMD, Patch`, "0.013")
})

test_that("the flow counts each arm and the clones that left it, by reason", {
  skip_if_not_installed("DiagrammeR")
  d <- swereg::tteplan_flow_data(exh_three_arms())
  draw <- d[which(d$kind == "selection")]
  expect_equal(draw$n_arm, c(100000, 100000, 300000))
  expect_equal(draw$change_arm, c(0, 0, 200000))
  analysis <- d[which(d$kind == "analysis")]
  expect_equal(analysis$n_arm, c(90000, 80000, 300000))
  left <- data.table::copy(draw)
  left$step <- "stopped"
  left$kind <- "leaving"
  left$label <- "Stopped the drug"
  left$step_order <- 3.5
  left$n_arm <- c(2000, 1000, 0)
  dot <- swereg::tteplan_flow_diagram(rbind(d, left))$x$diagram
  expect_match(
    dot,
    paste0(
      "- Stopped the drug (Oral drug: 2,000 person-trials, ",
      "Patch: 1,000 person-trials, No drug: 0 person-trials)"
    ),
    fixed = TRUE
  )
  r <- exh_three_arms()
  r$attrition$n_arm_patch <- NULL
  expect_error(swereg::tteplan_flow_data(r), "no column n_arm_patch")
})

test_that("the risk plot states until which week the strategies agree", {
  r <- exh_three_arms()
  q <- swereg::tteplan_risk_plot(swereg::tteplan_risk_data(r))
  expect_identical(
    ggplot2::get_labs(q)$subtitle,
    "All arms except No drug: same strategy until week 13."
  )
  expect_identical(length(unique(ggplot2::layer_data(q)$colour)), 3L)
  r$arms$same_until_week <- NULL
  q <- swereg::tteplan_risk_plot(swereg::tteplan_risk_data(r))
  expect_null(ggplot2::get_labs(q)$subtitle)
})

test_that("an absent estimand stops only when it is asked for", {
  r <- exh_three_arms()
  expect_identical(
    unique(swereg::tteplan_estimates_data(r)$estimand),
    "pp"
  )
  expect_identical(nrow(swereg::tteplan_not_estimated_data(r)), 0L)
  expect_error(
    swereg::tteplan_estimates_data(r, estimand = "itt"),
    "Patch vs No drug, osd_a, 52 weeks, intention-to-treat",
    fixed = TRUE
  )
})

test_that("a contrast without a stored estimate is named", {
  r <- exh_three_arms()
  r$estimates <- r$estimates[arm == "oral"]
  expect_error(
    swereg::tteplan_estimates_data(r),
    "None for Drug by route (01), Patch vs No drug, osd_a, 52 weeks, per-pro",
    fixed = TRUE
  )
  d <- swereg::tteplan_not_estimated_data(r)
  expect_identical(d$arm, "patch")
  expect_identical(d$intervention_name, "Patch")
  expect_identical(d$comparator_name, "No drug")
  expect_identical(d$status, "not computed")
  # Without any estimate, both contrasts are named.
  r$estimates <- r$estimates[0L]
  d <- swereg::tteplan_not_estimated_data(r, estimand = "pp")
  expect_identical(d$arm, c("oral", "patch"))
})
