# The comparisons of swereg with a known answer and with other packages: the
# estimand of each package, whether it is the estimand of swereg, and the rule of
# each cell. dev/generate_validation_evidence.R reads this file, computes each
# cell and stores both.
#
# This list was written on 2026-12-25, before the first comparison ran.
#
# - A cell with the same estimand (`same = TRUE`) has a rule and a verdict.
# - A cell with another estimand (`same = FALSE`) has no verdict. It goes to a
#   table of its own.
# - A cell that a package cannot do has `rule = "cannot"` and a reason.
# - Do not move a cell and do not change a tolerance after a result. A cell that
#   disagrees is a finding.
#
# `expected` is what the source of the two programs said before the run:
# "agrees", "disagrees" with the reason in `note`, or "unclear".

# The rules. `limit` is the multiple of the Monte Carlo standard error, or the
# largest absolute difference.
VALIDATION_RULES <- data.table::data.table(
  rule = c(
    "equal_1e-6",
    "equal_1e-8",
    "truth_3se",
    "paper",
    "report",
    "cannot"
  ),
  limit = c(1e-6, 1e-8, 3, 3, NA, NA),
  meaning = c(
    "The largest absolute difference between swereg and the package is at most 1e-6.",
    "The largest absolute difference between swereg and the package is at most 1e-8.",
    paste(
      "The mean estimate is within 3 Monte Carlo standard errors of the truth.",
      "The standard error includes that of a simulated truth."
    ),
    paste(
      "The number of the paper is within 3 standard errors of ours, plus its",
      "rounding of 0.0005."
    ),
    "The numbers are reported. No rule applies, and the note says why.",
    "The package cannot do the comparison, and the note says why."
  )
)

# The estimand of each package, from its manual (man/) or its source.
VALIDATION_ESTIMANDS <- data.table::rbindlist(list(
  list(
    package = "WeightIt",
    target = "Stabilised inverse probability of treatment weights for the average treatment effect, from a logistic model.",
    source = "man/weightit: method = \"glm\", estimand = \"ATE\", stabilize = TRUE",
    same = "yes, for the same formula"
  ),
  list(
    package = "cobalt",
    target = "Standardised mean difference between the arms, with the weighted standard deviations of the two arms pooled.",
    source = "man/col_w_smd: s.weights enter the means and the standard deviations, s.d.denom = \"pooled\"",
    same = "yes, for numeric covariates"
  ),
  list(
    package = "survival",
    target = "Weighted Aalen-Johansen estimate of each cumulative incidence.",
    source = "man/survfit.formula: a factor status gives the multi-state estimate, with weights and id",
    same = "yes"
  ),
  list(
    package = "causalCmprsk",
    target = "Weighted Aalen-Johansen estimate, with stabilised treatment weights that the package fits itself (stab.ATE).",
    source = "man/fit.nonpar; source of .estimate.nonpar(), which calls survival::survfit()",
    same = "yes, for weights that do not change over time"
  ),
  list(
    package = "adjustedCurves",
    target = "Cumulative incidence with death as a competing event, by inverse probability of treatment and of censoring.",
    source = "man/cif_iptw; source of cif_iptw(), which calls riskRegression::ate(estimator = \"IPTW\")",
    same = "yes. It takes no weights, and it divides by the sample size and not by the sum of the weights, so the estimates are not equal in one data set"
  ),
  list(
    package = "TTE",
    target = "Weighted Aalen-Johansen estimate on person-period rows, with weights of est_wt() and combine_wt().",
    source = "man/curve_tte: type = \"aj\"; source of .curve_tte_compute()",
    same = "yes"
  ),
  list(
    package = "TrialEmulation",
    target = "Risk by a pooled logistic model with baseline covariates, standardised over the person-trials at time zero. The assigned arm is the treatment at time zero.",
    source = "man/initiators, man/predict_marginal",
    same = "yes without deaths. It has no competing event: a death can only end the rows, which gives the risk if nobody died (Young 2020, the controlled direct effect)"
  ),
  list(
    package = "SEQTaRget",
    target = "Risk by a pooled logistic model with baseline covariates, standardised over the person-trials at time zero. The arm is the treatment at time zero. compevent gives the cumulative incidence.",
    source = "man/SEQuential, man/SEQopts; source of internal.survival()",
    same = "yes. In one interval the package counts an outcome only when no competing event falls in that interval, so with deaths its risk is smaller by about the death hazard of one interval"
  )
))

# One declaration for a set of cells that share a package and a rule. The vectors
# in `scenario`, `estimand` and `quantity` are crossed.
.vp_set <- function(
  line,
  scenario,
  estimand,
  quantity,
  package,
  rule,
  same = TRUE,
  expected = "agrees",
  note = ""
) {
  return(data.table::CJ(
    line = line,
    scenario = scenario,
    estimand = estimand,
    quantity = quantity,
    package = package,
    rule = rule,
    same = same,
    expected = expected,
    note = note,
    sorted = FALSE
  ))
}

# s1 to s4 are the simulators of helper-tte_scenarios.R. "+ death" adds a
# competing death (helper-tte_competing.R). "period mix" is the situation `mix`
# of helper-tte_period.R, which has 130 enrollment periods.
validation_cells <- function() {
  plain <- c("s1", "s2", "s3", "s4")
  death <- paste(plain, "+ death")
  both <- c("rd_h20", "log_rr_h20")
  no_loss_weight <- paste(
    "The intention-to-treat analysis of swereg has no weight for loss, and loss",
    "depends on a cause of the outcome here. Section 1.7 of the methodology",
    "states this limit."
  )
  no_competing <- paste(
    "The package has no competing event. The rows end at the death, so the target",
    "is the risk if nobody died. `truth` is the exact value of that target."
  )
  received <- paste(
    "The package takes the treatment of week 0 as the arm. swereg takes the",
    "assigned arm, and in s4 some people deviate in week 0. `truth` is the exact",
    "value of the target of the package."
  )
  seq_death <- paste(
    "The package multiplies the outcome by the share without a death in the same",
    "interval. `package_limit` holds the exact value that this formula gives."
  )
  out <- list(
    # 1. Treatment weights and balance
    .vp_set(
      "treatment weights",
      c(plain, "period mix"),
      "itt",
      "ipw",
      "WeightIt",
      "equal_1e-6"
    ),
    .vp_set(
      "treatment weights",
      c("s2", "s3", "s4"),
      "itt",
      "smd_L0",
      "cobalt",
      "equal_1e-6"
    ),
    .vp_set("treatment weights", "s4", "itt", "smd_L1", "cobalt", "equal_1e-6"),
    .vp_set(
      "treatment weights",
      "period mix",
      "itt",
      c(
        "period_balance_unweighted",
        "period_balance_ipw",
        "period_balance_ipw_trunc"
      ),
      "cobalt",
      "equal_1e-6"
    ),
    .vp_set(
      "treatment weights",
      c("s2", "s3", "s4"),
      "itt",
      "slope_ipw",
      "swereg",
      "truth_3se",
      note = "The slope of the log weight on the log of the true weight, in each arm. The truth is 1."
    ),

    # 2. Weights for loss and deviation
    .vp_set(
      "censoring weights",
      "s4",
      "pp",
      c("slope_loss", "slope_deviation"),
      "swereg",
      "truth_3se",
      note = "The slope of the log weight on the log of the true weight, in each arm and week. The truth is 1. The simulator uses a logit link and swereg a complementary log-log link."
    ),
    .vp_set(
      "censoring weights",
      "s4 + death",
      "pp",
      c("slope_loss", "slope_deviation"),
      "swereg",
      "truth_3se"
    ),
    .vp_set(
      "censoring weights",
      "s4",
      "pp",
      c("slope_loss", "slope_deviation"),
      "TrialEmulation",
      "truth_3se"
    ),
    .vp_set(
      "censoring weights",
      "s4",
      "pp",
      "slope_deviation",
      "SEQTaRget",
      "truth_3se"
    ),
    .vp_set(
      "censoring weights",
      "s4",
      "pp",
      "slope_loss",
      "SEQTaRget",
      "truth_3se",
      expected = "disagrees",
      note = "The source of internal.analysis() multiplies each row by the ratio of that row alone. It does not multiply the ratios over follow-up."
    ),

    # 3. Risk with a competing death, on the same weights
    .vp_set(
      "risk with a competing death",
      "s4 + death",
      "pp",
      c("risk", "risk_death"),
      c("survival", "TTE"),
      "equal_1e-8"
    ),
    .vp_set(
      "risk with a competing death",
      "s2 + death, no loss",
      "itt",
      c("risk", "risk_death"),
      c("survival", "TTE", "causalCmprsk"),
      "equal_1e-8"
    ),
    .vp_set(
      "risk with a competing death",
      "survival::mgus2",
      "itt",
      c("risk", "risk_death"),
      c("survival", "TTE", "causalCmprsk"),
      "equal_1e-8"
    ),
    .vp_set(
      "risk with a competing death",
      "s4 + death",
      "pp",
      "risk",
      c("causalCmprsk", "adjustedCurves"),
      "cannot",
      same = NA,
      note = "The package has no weights that change over time."
    ),
    .vp_set(
      "risk with a competing death",
      "s2 + death, no loss",
      "itt",
      c("risk_comparator_h20", "risk_intervention_h20"),
      c("swereg", "adjustedCurves"),
      "truth_3se",
      note = "The truth is the exact recursion."
    ),

    # 4. RD and RR, without deaths
    .vp_set(
      "RD and RR",
      plain,
      "pp",
      both,
      c("swereg", "TrialEmulation", "SEQTaRget", "TTE"),
      "truth_3se"
    ),
    .vp_set("RD and RR", c("s1", "s2"), "itt", both, "swereg", "truth_3se"),
    .vp_set(
      "RD and RR",
      c("s3", "s4"),
      "itt",
      both,
      "swereg",
      "truth_3se",
      expected = "disagrees",
      note = no_loss_weight
    ),
    .vp_set(
      "RD and RR",
      c("s1", "s2", "s3"),
      "itt",
      both,
      c("TrialEmulation", "SEQTaRget", "TTE"),
      "truth_3se"
    ),
    .vp_set(
      "RD and RR",
      "s4",
      "itt",
      both,
      c("TrialEmulation", "SEQTaRget", "TTE"),
      "report",
      same = FALSE,
      note = received
    ),
    # 4b. With deaths
    .vp_set(
      "RD and RR",
      death,
      "pp",
      c(both, "rd_death_h20"),
      "swereg",
      "truth_3se"
    ),
    .vp_set(
      "RD and RR",
      death[1:2],
      "itt",
      c(both, "rd_death_h20"),
      "swereg",
      "truth_3se"
    ),
    .vp_set(
      "RD and RR",
      death[3:4],
      "itt",
      c(both, "rd_death_h20"),
      "swereg",
      "truth_3se",
      expected = "disagrees",
      note = no_loss_weight
    ),
    .vp_set("RD and RR", death, "pp", both, "TTE", "truth_3se"),
    .vp_set("RD and RR", death[1:3], "itt", both, "TTE", "truth_3se"),
    .vp_set(
      "RD and RR",
      death,
      "pp",
      both,
      "SEQTaRget",
      "truth_3se",
      expected = "unclear",
      note = seq_death
    ),
    .vp_set(
      "RD and RR",
      death[1:3],
      "itt",
      both,
      "SEQTaRget",
      "truth_3se",
      expected = "unclear",
      note = seq_death
    ),
    .vp_set(
      "RD and RR",
      death[4],
      "itt",
      both,
      c("SEQTaRget", "TTE"),
      "report",
      same = FALSE,
      note = received
    ),
    .vp_set(
      "RD and RR",
      death,
      c("itt", "pp"),
      both,
      "TrialEmulation",
      "report",
      same = FALSE,
      note = no_competing
    ),

    # 5. The simulation of Keogh 2023, scenario 1, five nested trials
    .vp_set(
      "RD and RR",
      "Keogh 2023, scenario 1",
      "pp",
      c("rd_h5", "log_rr_h5"),
      "swereg",
      "truth_3se",
      expected = "unclear",
      note = "The deviation model of swereg reads the confounder at the start of the row before the deviation. In this simulation treatment depends on the value of the same visit."
    ),
    .vp_set(
      "RD and RR",
      "Keogh 2023, scenario 1",
      "pp",
      c("rd_h5", "log_rr_h5"),
      c("TrialEmulation", "SEQTaRget", "TTE"),
      "truth_3se"
    ),
    .vp_set(
      "RD and RR",
      "Keogh 2023, scenario 1",
      "pp",
      c("rd_h5", "log_rr_h5"),
      "swereg, confounder of the next visit",
      "report",
      note = "The same estimator, with the confounder that the next treatment depends on in each row. It shows what the timing of the confounder does."
    ),
    .vp_set(
      "RD and RR",
      "Keogh 2023, scenario 1",
      "pp",
      c(paste0("survival_treated_h", 1:5), paste0("survival_untreated_h", 1:5)),
      "Keogh 2023, Table 3",
      "paper",
      note = "The mean estimate minus the bias, both printed in the rows of the sequential trials. This gives the truth of the paper."
    ),

    # 6. Public data without a known answer
    .vp_set(
      "RD and RR",
      "SEQTaRget::SEQdata",
      c("itt", "pp"),
      "rd_h12",
      "SEQTaRget",
      "report",
      note = "Public data have no known answer. The two estimates are reported with the standard error of swereg."
    ),

    # 7. Effect modification: the RD of each level
    .vp_set(
      "effect modification",
      "two levels",
      c("itt", "pp"),
      c("rd_level0", "rd_level1", "rd_diff"),
      c("swereg", "SEQTaRget"),
      "truth_3se"
    ),

    # 8. Intervals: coverage of the exact truth. The contract asks for a report.
    .vp_set(
      "intervals",
      "s2",
      c("itt", "pp"),
      "cover_rd",
      c("swereg", "TrialEmulation", "SEQTaRget"),
      "report"
    ),
    .vp_set(
      "intervals",
      c("s2 + death", "s4 + death"),
      "pp",
      c("cover_rd", "cover_rr", "cover_rd_death"),
      "swereg",
      "report"
    ),
    .vp_set(
      "intervals",
      "s2 + death",
      "itt",
      c("cover_rd", "cover_rr", "cover_rd_death"),
      "swereg",
      "report"
    ),
    .vp_set(
      "intervals",
      "two levels",
      c("itt", "pp"),
      "cover_rd_diff",
      "swereg",
      "report"
    ),
    .vp_set(
      "intervals",
      c("equal RDs, common events", "equal RDs, events at the threshold"),
      "itt",
      "rejection",
      "swereg",
      "report",
      note = "The share of p-values below 0.05 in the test of effect modification."
    )
  )
  out <- data.table::rbindlist(out)
  stopifnot(
    !anyDuplicated(out[, c(
      "line",
      "scenario",
      "estimand",
      "quantity",
      "package"
    )])
  )
  return(out[])
}
