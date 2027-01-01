# The exhibits of a study, from the results object of a real run on fictional
# persons and from hand-made results.

pp_row <- function(d, id, outcome, weeks) {
  return(d[
    d$enrollment_id == id & d$outcome_name == outcome & d$follow_up == weeks,
  ])
}

test_that("tteplan_select_ett() takes the primary result and stops on zero or several trials", {
  r <- exh_results()
  hit <- swereg::tteplan_select_ett(r)
  expect_identical(nrow(hit), 1L)
  expect_identical(hit$enrollment_id, "01")
  expect_identical(hit$outcome_var, "osd_a")
  expect_equal(hit$follow_up, 52)
  expect_identical(
    swereg::tteplan_select_ett(r, "02", "osd_b", 156)$ett_id,
    r$ett[
      enrollment_id == "02" & outcome_var == "osd_b" & follow_up == 156
    ]$ett_id
  )
  # The horizon of 260 weeks exists for the feasibility rule only.
  expect_error(swereg::tteplan_select_ett(r, follow_up = 260), "^0 emulated")
  twice <- r
  twice$ett <- rbind(r$ett, r$ett)
  expect_error(swereg::tteplan_select_ett(twice), "^2 emulated")
  r$spec$study$primary_result <- NULL
  expect_error(swereg::tteplan_select_ett(r), "give `enrollment`")
})

test_that("the flow exhibit is the CONSORT diagram of the export", {
  skip_if_not_installed("DiagrammeR")
  run <- exh_run()
  dots <- list()
  build <- swereg:::.build_consort_dot
  testthat::local_mocked_bindings(
    .build_consort_dot = function(...) {
      out <- build(...)
      dots[[length(dots) + 1L]] <<- out
      return(out)
    },
    .consort_sidecar_render = function(...) return(TRUE),
    .require_consort_stack = function(...) return(invisible(TRUE)),
    .package = "swereg"
  )
  for (id in c("01", "02")) {
    dots <- list()
    ec <- swereg:::.plan_cohort_counts(run$plan, id)
    swereg:::.render_consort_sidecars(run$plan, ec, id, NULL, tempdir())
    data <- swereg::tteplan_flow_data(run$results, id)
    swereg::tteplan_flow_diagram(data)
    expect_length(dots, 2L)
    expect_identical(dots[[2L]], dots[[1L]])
    # One heading gives the rule for its conditions.
    expect_match(dots[[2L]], "\\lRare conditions, fewer than", fixed = TRUE)
    expect_no_match(dots[[2L]], "rare-condition rule", fixed = TRUE)
  }
})

test_that("the flow finds a rare condition whose name in the specification starts with No", {
  r <- exh_run()$results
  excluded <- r$sparse_decision[r$sparse_decision$decision == "excluded"][1L]
  author <- paste("No", tolower(excluded$label))
  for (i in seq_along(r$spec$confounders)) {
    variable <- r$spec$confounders[[i]]$implementation$variable
    if (identical(variable, excluded$variable)) {
      r$spec$confounders[[i]]$name <- author
    }
  }
  # s1 stores the name of the specification in the step.
  r$attrition <- data.table::copy(r$attrition)
  r$attrition$step_name <- sub(
    excluded$label,
    author,
    r$attrition$step_name,
    fixed = TRUE
  )
  d <- swereg::tteplan_flow_data(r)
  own <- unique(d[grepl(author, d$step, fixed = TRUE)]$label)
  expect_identical(own, excluded$label)
})

test_that("Table 1 reads the stored cells back without a change", {
  r <- exh_run()$results
  b <- r$baselines
  expect_gt(nrow(b), 0L)
  for (column in c("overall", "comparator", "intervention")) {
    x <- as.character(b[[column]])
    read <- swereg:::.t1_read_cells(x, as.character(b$level))
    expect_identical(swereg:::.t1_cell_text(read), x)
  }
  # Thousands, a negative number and equal quartiles.
  x <- c(
    "1,234",
    "1,234 (5.6%)",
    "-0.50 (1.25)",
    "3.00 (3.00, 3.00)",
    "",
    "0.0%"
  )
  read <- swereg:::.t1_read_cells(x, rep("", 6L))
  expect_identical(swereg:::.t1_cell_text(read), x)
  expect_equal(read$count, c(1234, 1234, NA, NA, NA, NA))
  expect_error(swereg:::.t1_read_cells("12 <5", ""), "unknown form: 12 <5")
})

test_that("Table 1 names conditions, applies level labels and names what the rule excluded", {
  r <- exh_run()$results
  d <- swereg::tteplan_table1_data(r)
  expect_true(all(d$level[d$variable == "Prior common condition"] == "Yes"))
  # The Yes row is the stored row with FALSE.
  stored <- r$baselines[
    enrollment_id == "01" &
      weighting == "ipw_trunc" &
      variant == "main" &
      startsWith(variable, "rd_no_osd_common") &
      level == "FALSE"
  ]
  tab <- swereg::tteplan_table1(
    d,
    level_labels = list(rd_no_osd_common_everbefore = c(Yes = "Present")),
    variable_labels = c(rd_age_continuous = "Age in years")
  )
  at <- which(tab$Variable == "Prior common condition")
  expect_identical(tab$Level[at], "Present")
  expect_identical(tab$Overall[at], stored$overall)
  arms <- stored$intervention_label
  expect_identical(tab[[arms]][at], stored$intervention)
  expect_identical(tab$SMD[at], sprintf("%.3f", stored$smd_numeric))
  expect_true("Age in years" %in% tab$Variable)
  excluded <- r$sparse_decision$label[r$sparse_decision$decision == "excluded"]
  expect_gt(length(excluded), 0L)
  note <- tab$Variable[nrow(tab)]
  expect_true(all(vapply(excluded, grepl, NA, x = note, fixed = TRUE)))
  expect_false(any(excluded %in% tab$Variable))
})

test_that("Table 1 shows the arms before and after weighting", {
  r <- exh_run()$results
  tab <- swereg::tteplan_table1(
    swereg::tteplan_table1_data(r, weighting = c("before", "after"))
  )
  arm <- r$arms$arm_name[r$arms$enrollment_id == "01" & !r$arms$reference]
  cell <- function(w, column) {
    return(r$baselines[
      enrollment_id == "01" &
        imputation == "imputed" &
        weighting == w &
        variant == "supplementary" &
        startsWith(variable, "rd_age_continuous") &
        level == ""
    ][[column]])
  }
  age <- which(tab$Variable == "Age")
  before <- paste0(arm, ", before weighting")
  after <- paste0(arm, ", after weighting")
  expect_identical(tab[[before]][age], cell("none", "intervention"))
  expect_identical(tab[[after]][age], cell("ipw_trunc", "intervention"))
  expect_identical(
    tab[["SMD, before weighting"]][age],
    sprintf("%.3f", cell("none", "smd_numeric"))
  )
  expect_false("Overall" %in% names(tab))
  expect_false("Missing" %in% tab$Level)
})

test_that("the risk exhibit draws the rows of $export()", {
  run <- exh_run()
  primary <- swereg::tteplan_select_ett(run$results)
  drawn <- list()
  testthat::local_mocked_bindings(
    .render_survival_curve = function(curve, ...) {
      drawn[[length(drawn) + 1L]] <<- list(curve, ...)
      return(ggplot2::ggplot())
    },
    .package = "swereg"
  )
  run$plan$export(
    list(list(
      type = "survival",
      enrollment = primary$enrollment_id,
      outcome = primary$outcome_var,
      follow_up = primary$follow_up,
      age_group = primary$age_group
    )),
    dir = withr::local_tempdir()
  )
  data <- swereg::tteplan_risk_data(run$results)
  swereg::tteplan_risk_plot(data, title = primary$outcome_name)
  expect_length(drawn, 2L)
  expect_equal(drawn[[2L]], drawn[[1L]])
})

test_that("estimates default to main comparisons, negative controls and the primary choices", {
  r <- exh_results()
  r$spec$study$reporting$comparisons[["03"]] <- "negative_control"
  r$spec$study$primary_result$weeks <- 156
  r$spec$study$primary_result$estimand <- "itt"
  d <- swereg::tteplan_estimates_data(r)
  expect_identical(unique(d$enrollment_id), c("01", "03"))
  expect_identical(unique(d$outcome_var), c("osd_a", "osd_b"))
  expect_identical(unique(d$estimand), "itt")
  expect_identical(unique(d$weights), "truncated")
  expect_equal(unique(d$follow_up), 156)
  r$spec$study$reporting$omissions <- list(
    list(type = "comparison", id = "03", reason = "No reason."),
    list(type = "outcome", id = "osd_b", reason = "No reason.")
  )
  d <- swereg::tteplan_estimates_data(r)
  expect_identical(d$enrollment_id, "01")
  expect_identical(d$outcome_var, "osd_a")
  r$spec$study$reporting <- NULL
  expect_error(swereg::tteplan_estimates_data(r), "give `enrollments`")
})

test_that("a comparison without an estimate stops with its name", {
  r <- exh_results()
  # Comparison 1, Outcome B, 1 year failed in s3.
  expect_error(
    swereg::tteplan_estimates_data(r, "01", "osd_b"),
    "None for .*\\(01\\), osd_b, 52 weeks, per-protocol"
  )
  r$estimates <- r$estimates[enrollment_id != "02"]
  name <- r$enrollments$enrollment_name[2L]
  expect_error(
    swereg::tteplan_estimates_data(r, c("01", "02"), "osd_a"),
    paste0("None for ", name, " (02), osd_a"),
    fixed = TRUE
  )
  expect_error(
    swereg::tteplan_estimates_data(r, "99", "osd_a"),
    "no enrollment 99"
  )
})

test_that("a withheld estimate leaves no number in the data, the table or the plot", {
  r <- exh_results()
  # Comparison 2, Outcome B, 3 years. The plan keeps the numbers, and an
  # object of an earlier version held them too.
  stored <- doc_full_plan()$get_estimates()
  expect_equal(pp_row(stored, "02", "Outcome B", 156)$rr[1L], DOC_WITHHELD_RR)
  numbers <- intersect(swereg:::.EXHIBIT_CONTRASTS, names(stored))
  r$estimates[, numbers] <- stored[, numbers, with = FALSE]
  d <- swereg::tteplan_estimates_data(r, "02", "osd_b", 156)
  expect_identical(d$status, "withheld")
  numbers <- intersect(swereg:::.EXHIBIT_CONTRASTS, names(d))
  expect_length(numbers, 16L)
  expect_true(all(is.na(unlist(d[, numbers, with = FALSE]))))
  tab <- swereg::tteplan_estimates_table(d)
  expect_match(tab[[4L]], "Withheld")
  expect_identical(tab[[5L]], "NE")
  expect_identical(tab[[6L]], "NE")
  # The events and rates stay.
  expect_match(tab[[2L]], "^[0-9]")
  q <- swereg::tteplan_forest_plot(d)
  expect_identical(nrow(ggplot2::layer_data(q[[4L]], 3L)), 0L)
  expect_identical(
    gsub("\n", " ", ggplot2::layer_data(q[[5L]], 2L)$label),
    "Withheld (minimum-events rule)"
  )
  gone <- swereg::tteplan_estimates_data(
    r,
    c("01", "02"),
    "osd_b",
    156,
    estimand = "itt",
    withheld = "drop"
  )
  expect_identical(gone$enrollment_id, "01")
})

test_that("the risk is missing after the reportable horizon", {
  r <- exh_three_arms()
  r$estimates$horizon_reportable_weeks <- 26
  d <- swereg::tteplan_risk_data(r)
  expect_true(all(is.na(d$risk[d$week > 26])))
  expect_false(anyNA(d$risk[d$week <= 26]))
  expect_false(anyNA(d$at_risk))
  expect_s3_class(swereg::tteplan_risk_plot(d), "patchwork")
})

test_that("judge_exempt withholds an exempt comparison that fails the rule", {
  r <- exh_results()
  id <- swereg::tteplan_select_ett(r, "03", "osd_a", 52)$ett_id
  r$horizons <- data.table::data.table(
    ett_id = id,
    estimand = "pp",
    window_lo = 0,
    window_hi = 52,
    arm = c("intervention", "comparator"),
    events_expected = c(1, 2),
    min_expected_events_per_arm_per_year = 5,
    pass = FALSE,
    horizon_reportable_weeks = 0
  )
  shown <- swereg::tteplan_estimates_data(r, "03", "osd_a")
  expect_true(is.finite(shown$rd))
  judged <- swereg::tteplan_estimates_data(
    r,
    "03",
    "osd_a",
    judge_exempt = TRUE
  )
  expect_identical(judged$status, "withheld")
  expect_true(is.na(judged$rd))
  feasibility <- swereg::tteplan_feasibility_table(
    swereg::tteplan_feasibility_data(r, "03", "osd_a", 52)
  )
  expect_match(feasibility$Comparison, "(exempt)", fixed = TRUE)
  expect_identical(feasibility$`Rule met`, c("No", "No"))
  expect_error(
    swereg::tteplan_estimates_data(r, "03", "osd_b", judge_exempt = TRUE),
    "No stored decision"
  )
})

test_that("one forest shows several estimands, weightings and follow-ups in the given order", {
  r <- exh_results()
  rows <- data.frame(
    label = c("Main", "Assigned", "Untruncated", NA),
    enrollment = c("01", "01", "01", "02"),
    follow_up = c(52, 52, 52, 156),
    estimand = c("pp", "itt", "pp", "pp"),
    weights = c("truncated", "truncated", "untruncated", "truncated")
  )
  d <- swereg::tteplan_estimates_data(r, rows = rows)
  expect_identical(d$label[1:3], rows$label[1:3])
  expect_match(d$label[4L], "3 years, per-protocol, truncated weights")
  stored <- r$estimates[
    enrollment_id == "01" & outcome_var == "osd_a" & follow_up == 52
  ]
  expect_equal(
    d$rd[1:3],
    c(
      stored[estimand == "pp" & weights == "truncated"]$rd,
      stored[estimand == "itt" & weights == "truncated"]$rd,
      stored[estimand == "pp" & weights == "untruncated"]$rd
    )
  )
  expect_error(
    swereg::tteplan_estimates_data(r, rows = data.frame(comparison = "01")),
    "columns among"
  )
  by <- swereg::tteplan_estimates_data(
    r,
    c("01", "02"),
    "osd_a",
    c(52, 156),
    group_by = "follow_up"
  )
  expect_identical(unique(by$group_label), c("At 1 year", "At 3 years"))
})

test_that("the base of the rates is an argument of the data and the table", {
  r <- exh_results()
  stored <- r$estimates[
    enrollment_id == "01" &
      outcome_var == "osd_a" &
      follow_up == 52 &
      estimand == "pp" &
      weights == "truncated"
  ]
  d <- swereg::tteplan_estimates_data(r, "01", "osd_a", rate_per = 1000)
  expect_equal(d$rate_int, stored$rate_int / 100)
  table <- function(...) return(swereg::tteplan_estimates_table(...))
  expect_match(names(table(d))[2L], "per 1,000$")
  expect_match(names(table(d, rate_per = 100000))[2L], "per 100,000$")
  expect_identical(table(d, rate_per = 100000)[[2L]], table(stored)[[2L]])
  expect_match(names(table(stored, rate_per = 10000))[2L], "per 10,000$")
  expect_match(
    table(stored, rate_per = 10000)[[2L]],
    sprintf("%.2f$", stored$rate_int / 10)
  )
})

test_that("subgroup rows have the labels of $export() and follow their comparison", {
  r <- exh_object(doc_subgroup_plan())
  d <- swereg::tteplan_estimates_data(
    r,
    c("01", "02"),
    "osd_a",
    subgroups = TRUE
  )
  expect_identical(d$subgroup_level, rep(c(NA, "men", "women"), 2L))
  expect_identical(d$enrollment_id, rep(c("01", "02"), each = 3L))
  expect_identical(d$label[2L], d$label[1L])
  # The rule withholds the men of comparison 1.
  expect_identical(d$status[2L], "withheld")
  expect_true(is.na(d$rd[2L]))
  q <- swereg::tteplan_forest_plot(d)
  expect_match(ggplot2::layer_data(q[[1L]], 2L)$label[2L], "^Sex: men")
  expect_error(
    swereg::tteplan_estimates_data(
      r,
      "01",
      "osd_a",
      estimand = "itt",
      subgroups = TRUE
    ),
    "No stored subgroup result"
  )
})

test_that("the table of what was not estimated gives every reason", {
  r <- exh_results()
  d <- swereg::tteplan_not_estimated_data(r, estimand = "pp")
  status <- function(id, outcome, weeks) {
    return(pp_row(d, id, outcome, weeks)$status)
  }
  expect_identical(status("01", "Outcome B", 52), "not computed")
  expect_identical(status("01", "Outcome B", 156), "not computed")
  expect_identical(status("02", "Outcome B", 156), "withheld")
  expect_identical(status("03", "Outcome B", 52), "not estimable")
  expect_false(any(d$status == "estimated"))
  tab <- swereg::tteplan_estimates_table(d)
  expect_true(all(nzchar(tab$Reason)))
  # A trial with no stored row still appears, with its arms.
  r$estimates <- r$estimates[enrollment_id != "01"]
  d <- swereg::tteplan_not_estimated_data(r, "01", "osd_a", 52, "pp")
  expect_identical(d$status, "not computed")
  expect_identical(d$intervention_name, "Alpha")
  expect_error(
    swereg::tteplan_not_estimated_data(r, follow_up = 99),
    "no follow_up 99"
  )
})

test_that("adherence has the counts of the Protocol adherence sheet", {
  run <- exh_run()
  wide <- swereg:::.tte_adherence_wide(
    run$plan,
    swereg:::.tte_adherence_by_enrollment(run$plan)
  )$table
  d <- swereg::tteplan_adherence_data(run$results)
  cells <- as.matrix(wide[, -(1:3)])
  observed <- cells[, seq(1L, ncol(cells), 3L)]
  protocol <- cells[, seq(2L, ncol(cells), 3L)]
  expect_equal(d$n_observed, as.vector(t(observed)))
  expect_equal(d$n_on_protocol, as.vector(t(protocol)))
  expect_equal(
    round(d$percent),
    as.vector(t(cells[, seq(3L, ncol(cells), 3L)]))
  )
  expect_equal(unique(d$week), c(13, 26, 52))
  expect_equal(
    unique(swereg::tteplan_adherence_data(run$results, "02", 10)$week),
    10
  )
  expect_error(
    swereg::tteplan_adherence_data(run$results, weeks = 999),
    "week 999"
  )
})

test_that("the protocol exhibit is the protocol table of the selected trial", {
  run <- exh_run()
  id <- swereg::tteplan_select_ett(run$results, "02")$ett_id
  tab <- swereg::tteplan_protocol_table(
    swereg::tteplan_protocol_data(run$results, "02")
  )
  expect_identical(tab, run$plan$get_protocol_table(id))
  tab <- swereg::tteplan_protocol_table(
    swereg::tteplan_protocol_data(run$results),
    replace = c("Follow-up starts" = "The clock starts", "clock" = "count")
  )
  expect_false(any(grepl("clock", tab[[3L]])))
  old <- run$results
  old$censoring_settings <- NULL
  expect_error(swereg::tteplan_protocol_data(old), "Export it again")
})

test_that("the variables exhibit uses the document sources of the plan", {
  r <- exh_run()$results
  d <- swereg::tteplan_variables_data(r)
  tab <- swereg::tteplan_variables_table(d)
  expect_identical(tab$Role[1L], "Treatment")
  at <- which(d$column == "osd_a" & d$role == "Outcome")
  expect_identical(tab$Variable[at], "Event A")
  expect_identical(tab$`Codes or method`[at], "^X10, ^X11")
  # The rare-condition rule made these confounders criteria.
  excluded <- r$sparse_decision$variable[
    r$sparse_decision$decision == "excluded"
  ]
  expect_true(all(d$role[d$column %in% excluded] == "Exclusion criterion"))
  r["variables"] <- list(NULL)
  expect_error(swereg::tteplan_variables_data(r), "document_sources")
})

test_that("tteplan_check_documents() stops before a run on a missing description", {
  plan <- exh_run()$plan$clone()
  expect_identical(swereg::tteplan_check_documents(plan), plan)
  v <- plan$document_sources$variables
  plan$document_sources$variables <- v[v$variable != "osd_a", ]
  expect_error(
    swereg::tteplan_check_documents(plan),
    "Missing description for osd_a"
  )
  expect_error(swereg::tteplan_check_documents(list()), "MUST be a TTEPlan")
})

test_that("counts never print in scientific form", {
  r <- exh_three_arms()
  dot <- swereg::tteplan_flow_diagram(swereg::tteplan_flow_data(r))$x$diagram
  expect_match(dot, "600,000 persons", fixed = TRUE)
  expect_match(dot, "500,000 persons", fixed = TRUE)
  expect_false(grepl("e+0", dot, fixed = TRUE))
  q <- swereg::tteplan_risk_plot(swereg::tteplan_risk_data(r))
  at_risk <- ggplot2::layer_data(q[[1L]])$label
  expect_true(all(c("500,000", "600,000", "100,000") %in% at_risk))
  tab <- unlist(swereg::tteplan_adherence_table(
    swereg::tteplan_adherence_data(r)
  ))
  expect_true("100,000" %in% tab)
  expect_false(any(grepl("e+0", tab, fixed = TRUE)))
  expect_identical(swereg:::.consort_fmt(500000), "500,000")
  expect_identical(swereg:::.enrollment_summary_fmt(100000L), "100,000")
})

test_that("figure files have lower-case enrollment ids", {
  expect_identical(swereg:::.tte_file_id("NC01"), "nc01")
  dir <- withr::local_tempdir()
  old <- file.path(dir, c("tables_consort_M01.png", "tables_love_plot_M01.pdf"))
  keep <- file.path(dir, c("tables_consort_02.png", "tables_consort_M011.png"))
  file.create(c(old, keep))
  stems <- c("tables_consort_", "tables_love_plot_")
  swereg:::.tte_unlink_cased(c("M01", "02"), dir, stems)
  expect_false(any(file.exists(old)))
  expect_true(all(file.exists(keep)))
  expect_error(
    swereg:::.tte_unlink_cased(c("M01", "m01"), dir, stems),
    "capital letters only"
  )
})

# A study declares its exhibits like this, with exported functions only.
exh_blocks <- c(
  "blocks <- list(",
  "  flow = writeit::block(",
  "    function(results) return(swereg::tteplan_flow_data(results)),",
  "    figure = writeit::figure(",
  "      'fig_1_flow',",
  "      function(x) return(swereg::tteplan_flow_plot(x)),",
  "      width = 9,",
  "      height = 6.5",
  "    )",
  "  ),",
  "  baseline = writeit::block(",
  "    function(results) return(swereg::tteplan_table1_data(",
  "      results, weighting = c('before', 'after')",
  "    )),",
  "    format = 'baseline',",
  "    table = writeit::table_sheet('tab_1_baseline')",
  "  ),",
  "  risk = writeit::block(",
  "    function(results) return(swereg::tteplan_risk_data(",
  "      results, estimand = c('pp', 'itt')",
  "    )),",
  "    figure = writeit::figure(",
  "      'fig_2_risk',",
  "      function(x) return(swereg::tteplan_risk_plot(x)),",
  "      width = 8,",
  "      height = 12",
  "    )",
  "  ),",
  "  forest = writeit::block(",
  "    function(results) return(swereg::tteplan_estimates_data(",
  "      results, enrollments = c('01', '02')",
  "    )),",
  "    format = 'estimates',",
  "    figure = writeit::figure(",
  "      'fig_3_forest',",
  "      function(x) return(swereg::tteplan_forest_plot(x)),",
  "      width = 10,",
  "      height = 4",
  "    ),",
  "    table = writeit::table_sheet('tab_2_estimates')",
  "  ),",
  "  absent = writeit::block(",
  "    function(results) return(swereg::tteplan_not_estimated_data(results)),",
  "    format = 'estimates',",
  "    table = writeit::table_sheet('tab_s1_absent')",
  "  ),",
  "  adherence = writeit::block(",
  "    function(results) return(swereg::tteplan_adherence_data(results)),",
  "    format = 'adherence',",
  "    table = writeit::table_sheet('tab_s2_adherence')",
  "  ),",
  "  feasibility = writeit::block(",
  "    function(results) return(swereg::tteplan_feasibility_data(results)),",
  "    format = 'feasibility',",
  "    table = writeit::table_sheet('tab_s3_feasibility')",
  "  ),",
  "  protocol = writeit::block(",
  "    function(results) return(swereg::tteplan_protocol_data(results)),",
  "    format = 'protocol',",
  "    table = writeit::table_sheet('tab_s4_protocol')",
  "  ),",
  "  variables = writeit::block(",
  "    function(results) return(swereg::tteplan_variables_data(results)),",
  "    format = 'variables',",
  "    table = writeit::table_sheet('tab_s5_variables')",
  "  )",
  ")"
)
exh_formatters <- c(
  "baseline <- function(x) return(swereg::tteplan_table1(x))",
  "estimates <- function(x) return(swereg::tteplan_estimates_table(x))",
  "adherence <- function(x) return(swereg::tteplan_adherence_table(x))",
  "feasibility <- function(x) return(swereg::tteplan_feasibility_table(x))",
  "protocol <- function(x) return(swereg::tteplan_protocol_table(x))",
  "variables <- function(x) return(swereg::tteplan_variables_table(x))"
)

test_that("writeit makes and draws every exhibit of a real run", {
  for (p in c("DiagrammeR", "DiagrammeRsvg", "rsvg", "openxlsx")) {
    skip_if_not_installed(p)
  }
  run <- exh_run()
  # The manifest names the specification relative to the study folder.
  home <- dirname(run$plan$dir_spec)
  file <- function(...) return(file.path(home, ...))
  swereg:::.plan_write_results(run$plan, file("results.qs2"))
  writeLines(exh_blocks, file("blocks.R"))
  writeLines(exh_formatters, file("formatters.R"))
  writeit::make_blocks(
    file("results.qs2"),
    file("blocks.R"),
    file("blocks.qs2"),
    home = home
  )
  writeit::draw_blocks(
    file("blocks.qs2"),
    file("blocks.R"),
    file("output"),
    home = home
  )
  figures <- c("fig_1_flow.pdf", "fig_2_risk.pdf", "fig_3_forest.pdf")
  expect_true(all(file.exists(file("output", figures))))
  sheets <- openxlsx::getSheetNames(file("output", "tables.xlsx"))
  expect_setequal(
    sheets,
    c(
      "tab_1_baseline",
      "tab_2_estimates",
      "tab_s1_absent",
      "tab_s2_adherence",
      "tab_s3_feasibility",
      "tab_s4_protocol",
      "tab_s5_variables"
    )
  )
  protocol <- openxlsx::read.xlsx(
    file("output", "tables.xlsx"),
    "tab_s4_protocol"
  )
  expect_identical(nrow(protocol), 7L)
})

# The levels "men" and "women" of an exempt comparison, where the rule would
# withhold the men. Two years have person-years.
exh_exempt_levels <- function() {
  plan <- doc_subgroup_plan()
  id <- doc_ett_id(plan, "03", "Outcome A", 52L)
  windows <- data.table::data.table(
    window_lo = 0,
    window_hi = 52,
    arm = c("intervention", "comparator"),
    py_weighted = c(120, 340),
    pass = TRUE
  )
  res <- plan$results_ett[[id]]
  res$horizon_pp$withheld <- FALSE
  res$sgrule_rd_sex_pp <- list(
    men = list(
      withheld = TRUE,
      exempt = TRUE,
      status = swereg:::.HORIZON_STATUS_EXEMPT,
      reportable_weeks = 0,
      windows = windows
    ),
    women = list(
      withheld = FALSE,
      exempt = TRUE,
      status = swereg:::.HORIZON_STATUS_EXEMPT,
      reportable_weeks = 52,
      windows = windows
    )
  )
  plan$results_ett[[id]] <- res
  r <- exh_object(plan)
  # The rule passes the whole comparison.
  r$horizons <- data.table::data.table(
    ett_id = id,
    estimand = "pp",
    horizon_reportable_weeks = 52
  )
  return(r)
}

test_that("judge_exempt judges every subgroup level, and stops without its decision", {
  r <- exh_exempt_levels()
  get <- function(r, ...) {
    return(swereg::tteplan_estimates_data(
      r,
      "03",
      "osd_a",
      subgroups = TRUE,
      ...
    ))
  }
  expect_identical(get(r)$status, rep("estimated", 3L))
  d <- get(r, judge_exempt = TRUE)
  expect_identical(d$subgroup_level, c(NA, "men", "women"))
  expect_identical(d$status, c("estimated", "withheld", "estimated"))
  expect_true(is.na(d$rd[2L]))
  expect_match(d$reason[2L], "reportable to week 0")
  # A file of an earlier version, and a level without a decision.
  old <- r
  old$subgroup_windows <- NULL
  expect_error(get(old, judge_exempt = TRUE), "no decision .* level men")
  expect_no_error(get(old))
  r$subgroup_windows <- r$subgroup_windows[subgroup_level != "women"]
  expect_error(get(r, judge_exempt = TRUE), "no decision .* level women")
})

test_that("the person-years of a subgroup level survive the results file", {
  d <- swereg::tteplan_estimates_data(
    exh_exempt_levels(),
    "03",
    "osd_a",
    subgroups = TRUE
  )
  expect_equal(d$py_int[2:3], c(120, 120))
  expect_equal(d$py_cmp[2:3], c(340, 340))
})

test_that("rows without a label or a group keep the comparison visible", {
  r <- exh_results()
  rows <- data.frame(
    enrollment = c("01", "02", "01", "02"),
    outcome = c("osd_a", "osd_a", "osd_b", "osd_b")
  )
  rows$follow_up <- 156
  rows$estimand <- "itt"
  d <- swereg::tteplan_estimates_data(r, rows = rows)
  expect_identical(d$enrollment_id, rows$enrollment)
  names <- r$enrollments$enrollment_name[match(
    rows$enrollment,
    r$enrollments$enrollment_id
  )]
  expect_identical(d$label, paste0(names, ", ", d$outcome_name))
  by <- swereg::tteplan_estimates_data(r, rows = rows, group_by = "outcome")
  expect_identical(by$group_label, by$outcome_name)
  expect_identical(by$label, names)
  rows$group <- "One heading"
  d <- swereg::tteplan_estimates_data(r, rows = rows)
  expect_identical(d$label, paste0(names, ", ", d$outcome_name))
})

test_that("two stored levels with one label keep their own numbers", {
  r <- exh_run()$results
  extra <- r$baselines[
    enrollment_id == "01" &
      imputation == "imputed" &
      startsWith(variable, "rd_no_osd_common") &
      level != "Missing"
  ]
  extra <- data.table::copy(extra)
  extra$variable <- "rd_region"
  extra$level <- ifelse(extra$level == "TRUE", "north", "south")
  r$baselines <- rbind(r$baselines, extra)
  r$spec$confounders <- c(
    r$spec$confounders,
    list(list(name = "Region", implementation = list(variable = "rd_region")))
  )
  d <- swereg::tteplan_table1_data(r, weighting = c("before", "after"))
  tab <- swereg::tteplan_table1(
    d,
    level_labels = list(rd_region = c(north = "Same", south = "Same"))
  )
  at <- which(tab$Level == "Same")
  stored <- extra[weighting == "none"]
  expect_length(at, 2L)
  arm <- paste0(stored$intervention_label[1L], ", before weighting")
  expect_identical(tab[[arm]][at], stored$intervention)
  expect_false(tab[[arm]][at[1L]] == tab[[arm]][at[2L]])
})

test_that("each comparison MUST have each requested week and estimand", {
  r <- exh_run()$results
  r$adherence <- r$adherence[!(enrollment_id == "02" & week == 52)]
  expect_error(
    swereg::tteplan_adherence_data(r, weeks = c(26, 52)),
    "\\(02\\): week 52"
  )
  expect_no_error(swereg::tteplan_adherence_data(r, "01", c(26, 52)))
  ids <- r$ett$ett_id[r$ett$enrollment_id == "02"]
  r$horizons <- r$horizons[!(ett_id %in% ids & estimand == "itt")]
  expect_error(
    swereg::tteplan_feasibility_data(r, estimand = c("pp", "itt")),
    paste0(r$enrollments$enrollment_name[2L], ", intention-to-treat"),
    fixed = TRUE
  )
  # The default takes what is stored.
  d <- swereg::tteplan_feasibility_data(r)
  expect_setequal(d$estimand[d$enrollment_id == "01"], c("pp", "itt"))
  expect_identical(unique(d$estimand[d$enrollment_id == "02"]), "pp")
  expect_error(
    swereg::tteplan_feasibility_data(r, c("01", "02"), follow_up = c(52, 99)),
    "no trial for .*99 weeks"
  )
})

test_that("a comparison without a requested follow-up says that it is not planned", {
  r <- exh_run()$results
  # Comparison 01 also has a follow-up of 104 weeks.
  long <- data.table::copy(r$ett[enrollment_id == "01"])
  long$ett_id <- paste0(long$ett_id, "L")
  long$follow_up <- 104
  r$ett <- rbind(r$ett, long)
  h <- data.table::copy(r$horizons[
    ett_id %in% r$ett$ett_id[r$ett$enrollment_id == "01"]
  ])
  h$ett_id <- paste0(h$ett_id, "L")
  r$horizons <- rbind(r$horizons, h)
  r$spec$follow_up <- c(
    r$spec$follow_up,
    list(list(label = "2 years", weeks = 104, only_enrollments = "01"))
  )
  d <- swereg::tteplan_feasibility_data(r, follow_up = c(52, 104))
  gone <- d[!d$planned, ]
  expect_identical(nrow(gone), 1L)
  expect_identical(gone$enrollment_id, "02")
  expect_equal(gone$follow_up, 104)
  tab <- swereg::tteplan_feasibility_table(d)
  row <- tab[tab$`Rule met` == "Follow-up not planned", ]
  expect_match(row$Comparison, r$enrollments$enrollment_name[2L], fixed = TRUE)
  expect_identical(row$Weeks, "0 to 104")
  expect_identical(row$`Expected events`, "-")
  # A comparison with none of the requested follow-ups has its row too.
  d <- swereg::tteplan_feasibility_data(r, follow_up = 104)
  expect_setequal(d$enrollment_id, c("01", "02"))
  expect_error(
    swereg::tteplan_feasibility_data(r, follow_up = c(52, 99)),
    "No comparison has a trial with a follow-up of 99 weeks"
  )
  # A trial that the specification plans MUST be in the grid.
  r$spec$follow_up[[length(r$spec$follow_up)]]$only_enrollments <- NULL
  expect_error(
    swereg::tteplan_feasibility_data(r, follow_up = c(52, 104)),
    "no trial for .*\\(02\\).*104 weeks"
  )
})

test_that("a requested outcome without a trial stops with its name", {
  r <- exh_run()$results
  primary <- r$spec$study$primary_result$outcome
  expect_error(
    swereg::tteplan_feasibility_data(r, outcomes = c(primary, "osd_missing")),
    "No comparison has a trial of the outcome osd_missing with a follow-up of",
    fixed = TRUE
  )
  # An outcome with another follow-up only.
  late <- data.table::copy(r$ett[1L])
  late[, `:=`(ett_id = "LATE", outcome_var = "osd_late", follow_up = 999)]
  r$ett <- rbind(r$ett, late)
  expect_error(
    swereg::tteplan_feasibility_data(r, outcomes = c(primary, "osd_late")),
    "outcome osd_late",
    fixed = TRUE
  )
  expect_no_error(swereg::tteplan_feasibility_data(r, outcomes = primary))
})

test_that("the forest plot needs no outcome role beside a label", {
  d <- data.frame(
    label = "Per protocol",
    enrollment_name = "Treatment",
    outcome_name = "Admission",
    follow_up = 52,
    intervention_name = "Treated",
    comparator_name = "Untreated",
    events_unweighted_int = 15,
    py_int = 992,
    rate_int = 1503,
    events_unweighted_cmp = 20,
    py_cmp = 989,
    rate_cmp = 2045,
    rd = -0.005,
    rd_lo = -0.017,
    rd_hi = 0.007,
    rr = 0.75,
    rr_lo = 0.39,
    rr_hi = 1.46,
    interval_status = "spans null",
    rr_status = "ok",
    horizon_status = "all windows pass"
  )
  q <- swereg::tteplan_forest_plot(d)
  expect_s3_class(q, "patchwork")
  # One optional column without the other.
  d$role_heading <- "Primary outcome"
  expect_no_error(swereg::tteplan_forest_plot(d))
})

# The results of the run, where comparison 02 is comparison 01 in another age
# group.
exh_two_ages <- function() {
  r <- exh_run()$results
  r$ett <- data.table::copy(r$ett)
  r$ett[, age_group := ifelse(enrollment_id == "01", "40_49", "50_59")]
  r$spec$enrollments[[2L]]$name <- r$spec$enrollments[[1L]]$name
  return(r)
}

test_that("labels name the age group where only that differs", {
  name <- exh_run()$results$spec$enrollments[[1L]]$name
  r <- exh_two_ages()
  two <- paste0(name, ", ages ", c("40 to 49", "50 to 59"))
  d <- swereg::tteplan_feasibility_data(r)
  expect_setequal(d$label, two)
  tab <- swereg::tteplan_feasibility_table(d)
  expect_false(anyDuplicated(tab) > 0L)
  d <- swereg::tteplan_estimates_data(r, c("01", "02"))
  expect_setequal(d$label, two)
  expect_setequal(swereg::tteplan_adherence_data(r)$label, two)
  # Other names say it already.
  r <- exh_two_ages()
  r$spec$enrollments[[2L]]$name <- "Another"
  expect_setequal(swereg::tteplan_feasibility_data(r)$label, c(name, "Another"))
})

test_that("two trials of one enrollment get the age group in their labels", {
  r <- exh_run()$results
  d <- data.table::data.table(
    enrollment_id = "01",
    outcome_var = r$ett$outcome_var[1L],
    follow_up = r$ett$follow_up[1L],
    estimand = "pp",
    weights = "truncated",
    age_group = c("40_49", "50_59")
  )
  label <- swereg:::.exhibit_label_rows(r, d, NULL, "none")$label
  expect_match(label, "ages 40 to 49$|ages 50 to 59$")
  expect_false(anyDuplicated(label) > 0L)
})

test_that("two trials in one risk curve stop", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")
  d <- swereg::tteplan_risk_data(exh_run()$results, c("01", "02"))
  expect_no_error(swereg::tteplan_risk_plot(d))
  d$panel <- "One panel"
  expect_error(
    swereg::tteplan_risk_plot(d),
    "One panel of the risk plot has the curves of several trials: One panel (ETT",
    fixed = TRUE
  )
  # Data of the caller without the ids.
  own <- data.frame(arm = "A", week = c(4, 9, 4), risk = 0.1, at_risk = 9)
  expect_error(
    swereg::tteplan_risk_plot(own, c(A = "First")),
    "curves of several trials"
  )
})
