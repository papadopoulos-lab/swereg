shared_labels <- c(C = "Control", A = "First", B = "Second")

test_that("a risk plot keeps the supplied weeks, risks and counts in three arms", {
  d <- data.frame(
    arm = rep(c("A", "B", "C"), each = 3),
    week = c(0, 3, 11),
    risk = c(0, 0.01, 0.03, 0, 0.02, 0.04, 0, 0.003, 0.012),
    at_risk = c(9, 7, 6, 13, 12, 11, 27, 26, 23)
  )
  q <- swereg::tteplan_risk_plot(d, shared_labels)
  lines <- ggplot2::layer_data(q)
  expect_equal(nrow(lines), 9L)
  expect_identical(sort(lines$y), sort(d$risk))
  expect_equal(length(unique(lines$colour)), 3L)
  counts <- ggplot2::layer_data(q[[1L]])
  expect_equal(sort(counts$x), sort(d$week))
  expect_identical(counts$label[counts$y == 1], c("13", "12", "11"))
  expect_identical(
    ggplot2::layer_scales(q[[1L]])$y$get_labels(),
    c("Second", "First", "Control")
  )
  expect_error(swereg::tteplan_risk_plot(d, shared_labels[-3]), "B")
})

test_that("flow keeps overlapping memberships separate from the stored total", {
  skip_if_not_installed("DiagrammeR")
  d <- data.frame(
    step = c("Eligible", "Analyzed"),
    n_persons = c(20, 18),
    n_person_trials = c(40, 33),
    n_C = c(15, 12),
    n_A = c(11, 10),
    n_B = c(14, 11),
    persons_C = c(12, 10),
    persons_A = c(9, 8),
    persons_B = c(10, 9)
  )
  graph <- swereg::tteplan_flow_diagram(d, shared_labels)
  dot <- graph$x$diagram
  expect_match(dot, "20 persons", fixed = TRUE)
  expect_match(dot, "18 persons", fixed = TRUE)
  expect_match(dot, "Second: 9 persons, 11 person-trials", fixed = TRUE)
  expect_false(grepl("31 persons", dot, fixed = TRUE))
  expect_false(grepl("27 persons", dot, fixed = TRUE))
})

test_that("Table 1 keeps the arm cells and the weighting of each panel", {
  d <- data.frame(
    variable = "Age",
    level = c("Low", "High"),
    weighting = rep(c("Before", "After"), each = 2),
    overall = c("50", "60", "45%", "55%"),
    A = c("15", "10", "55%", "45%"),
    B = c("20", "30", "39%", "61%"),
    C = c("15", "20", "47%", "53%")
  )
  tbl <- swereg::tteplan_table1(d, shared_labels)
  expect_identical(
    names(tbl),
    c("Weighting", "Variable", "Level", "Overall", "Control", "First", "Second")
  )
  expect_identical(tbl$Variable, c("Age", "", "Age", ""))
  expect_identical(tbl$Weighting, d$weighting)
  expect_identical(tbl$Second, d$B)
  expect_identical(tbl$Control, d$C)
  expect_error(
    swereg::tteplan_table1(d, c(C = "Control", A = "First", b = "Second")),
    "b"
  )
})

test_that("a reused trial preserves the second contrast and its stored NNT direction", {
  d <- .xp_plan("new")$get_estimates()[1:2]
  d$group_label <- c("First group", "Second group")
  d$intervention_name <- unname(shared_labels[c("A", "B")])
  d$comparator_name <- shared_labels[["C"]]
  d$rd <- c(-0.01, 0.02)
  d$rd_lo <- c(-0.02, 0.01)
  d$rd_hi <- c(-0.005, 0.04)
  d$rr <- c(0.5, 1.6)
  d$rr_lo <- c(0.4, 1.2)
  d$rr_hi <- c(0.9, 2.2)
  d$rr_status <- "ok"
  d$nnt <- c(100, -50)
  d$nnt_lo <- c(50, -100)
  d$nnt_hi <- c(200, -25)
  d$nnt_direction <- c("benefit", "harm")
  q <- swereg::tteplan_forest_plot(d)
  expect_equal(ggplot2::layer_data(q[[4]], 3)$x, c(-100, 200))
  nnt <- function(d) {
    return(swereg::tteplan_estimates_table(d)[["Number needed to treat"]])
  }
  expect_identical(
    ggplot2::layer_data(q[[6]], 2)$label[2],
    "1.60 (1.20 to 2.20)"
  )
  expect_identical(nnt(d)[2], "NNTH 50 (25 to 100)")
  expect_identical(
    ggplot2::layer_data(q[[1]], 3)$label[2],
    "Second group (Second vs Control)"
  )
  d$nnt_direction[2] <- NA_character_
  d$rd[2] <- NA_real_
  q <- swereg::tteplan_forest_plot(d)
  expect_identical(nnt(d)[2], "")
  expect_identical(ggplot2::layer_data(q[[5]], 2)$label[2], "")
  expect_equal(ggplot2::layer_data(q[[4]], 3)$x, -100)
})

test_that("the forest shows observed events and the table adds stored weighted PY and rates", {
  d <- .xp_plan("new")$get_estimates()[1:2]
  d$events_unweighted_int <- c(6, NA)
  d$events_unweighted_cmp <- c(27, 29)
  d$rate_int <- c(14.2, 93.1)
  d$events_int <- c(12.4, 8.6)
  d$py_int <- c(352, 988)
  d$py_cmp <- c(568, 650)
  d$rate_cmp <- c(28, NA)
  q <- swereg::tteplan_forest_plot(d)
  expect_identical(ggplot2::layer_data(q[[2]], 2)$label, c("6", "-"))
  expect_identical(ggplot2::layer_data(q[[3]], 2)$label, c("27", "29"))
  tab <- swereg::tteplan_estimates_table(d)
  expect_identical(tab[[2]], c("6 / 352 / 14.2", "- / 988 / 93.1"))
  expect_identical(tab[[3]], c("27 / 568 / 28.0", "29 / 650 / -"))
})

test_that("the forest follows stored decisions even with finite estimates", {
  d <- .xp_plan("new")$get_estimates()[1:2]
  d$rr <- c(0.8, 0.9)
  d$rr_lo <- 0.7
  d$rr_hi <- 1
  d$rr_status <- c(
    "no event in the intervention arm",
    "too few replicates with a ratio"
  )
  d$interval_status <- c("zero-event arm", "ok")
  q <- swereg::tteplan_forest_plot(d)
  expect_identical(ggplot2::layer_data(q[[5]], 2)$label[1], "not estimable")
  expect_identical(
    ggplot2::layer_data(q[[6]], 2)$label,
    c("not estimable", "0.90 (no CI)")
  )
  # One mark, at the height of the second row.
  expect_equal(
    ggplot2::layer_data(q[[4]], 3)$y,
    ggplot2::layer_data(q[[1]], 2)$y[2]
  )
})

test_that("manifest exposure labels follow positions for a repeated trial", {
  p <- .xp_plan("new")
  q <- NULL
  render <- swereg::tteplan_forest_plot
  testthat::local_mocked_bindings(
    tteplan_forest_plot = function(...) {
      q <<- render(...)
      return(q)
    },
    .package = "swereg"
  )
  spec <- list(
    type = "forest",
    group_by = "outcome",
    exposures = list(First = "ETT00001", Second = "ETT00001")
  )
  p$export(list(spec), dir = withr::local_tempdir())
  expect_identical(ggplot2::layer_data(q[[1]], 2)$label, c("First", "Second"))
})

test_that("$export() draws one outcome for two enrollments with different arm names", {
  p <- .xp_plan("new")
  arms <- list(
    list(intervention = "Drug A", comparator = "No drug"),
    list(intervention = "Drug B", comparator = "Old drug")
  )
  for (i in 1:2) {
    p$spec$enrollments[[i]]$treatment$arms <- arms[[i]]
  }
  q <- NULL
  render <- swereg::tteplan_forest_plot
  testthat::local_mocked_bindings(
    tteplan_forest_plot = function(...) {
      q <<- render(...)
      return(q)
    },
    .package = "swereg"
  )
  dir <- withr::local_tempdir()
  p$export(
    list(list(
      type = "forest",
      group_by = "outcome",
      # Outcome A in enrollments 01 and 02.
      exposures = list(First = "ETT00001", Second = "ETT00003")
    )),
    dir = dir
  )
  expect_length(list.files(dir, pattern = "[.]png$"), 1L)
  expect_identical(
    ggplot2::layer_data(q[[1]], 2)$label,
    c("First (Drug A vs No drug)", "Second (Drug B vs Old drug)")
  )
  heading <- function(i) {
    return(sub("\n.*", "", ggplot2::layer_data(q[[i]], 1)$label))
  }
  expect_identical(heading(2), "Intervention")
  expect_identical(heading(3), "Comparator")
})

test_that("$export() names the arm pair of each subgroup row of a group with several pairs", {
  # Comparison 1 is Alpha versus Beta, comparison 2 is Gamma versus Delta, and
  # each has the subgroup Sex.
  p <- doc_subgroup_plan()
  for (id in names(p$results_ett)) {
    p$results_ett[[id]]$horizon_itt$decided_by <- "pp"
  }
  p <- tte_stamp_stages(p)
  q <- NULL
  render <- swereg::tteplan_forest_plot
  testthat::local_mocked_bindings(
    tteplan_forest_plot = function(...) {
      q <<- render(...)
      return(q)
    },
    .package = "swereg"
  )
  ids <- list(
    First = doc_ett_id(p, "01", "Outcome A", 52L),
    Second = doc_ett_id(p, "02", "Outcome A", 52L)
  )
  labels <- function(exposures) {
    # The hand-made results name another swereg version, which warns.
    suppressWarnings(p$export(
      list(list(
        type = "forest",
        group_by = "outcome",
        exposures = exposures
      )),
      dir = withr::local_tempdir()
    ))
    return(ggplot2::layer_data(q[[1]], 2)$label)
  }
  expect_identical(
    labels(ids),
    c(
      "First (Alpha vs Beta)",
      "Sex: men (Alpha vs Beta)",
      "Sex: women (Alpha vs Beta)",
      "Second (Gamma vs Delta)",
      "Sex: men (Gamma vs Delta)",
      "Sex: women (Gamma vs Delta)"
    )
  )
  # With one pair the column headings name the arms.
  expect_identical(labels(ids[1L]), c("First", "Sex: men", "Sex: women"))
})

test_that("an NNT whose interval spans zero reads as in the Results text", {
  d <- .xp_plan("new")$get_estimates()[1:2]
  d$rd <- c(-0.01, 0.02)
  d$rd_lo <- c(-0.02, 0.01)
  d$rd_hi <- c(0.005, 0.04)
  nnt <- swereg:::.tte_nntb(d$rd, d$rd_lo, d$rd_hi)
  d$nnt <- nnt$nntb
  d$nnt_lo <- nnt$nntb_lo
  d$nnt_hi <- nnt$nntb_hi
  d$nnt_direction <- c("benefit", "harm")
  d$interval_status <- c("spans null", "ok")
  d$rd_stored <- TRUE
  shown <- swereg::tteplan_estimates_table(d)[["Number needed to treat"]]
  expect_identical(shown, c("not reported", "NNTH 50 (25 to 100)"))
  expect_identical(swereg:::.results_cells(d[1L], FALSE)[3L], shown[1L])
})

test_that("arm labels cannot replace Table 1 cells", {
  d <- data.frame(
    variable = "Age",
    level = "Low",
    weighting = "none",
    overall = "34",
    A = "15",
    B = "3",
    C = "16"
  )
  expect_error(
    swereg::tteplan_table1(d, c(A = "Overall", B = "Second", C = "Control")),
    "Overall"
  )
})

test_that("flow preserves apostrophes in rendered arm labels", {
  skip_if_not_installed("DiagrammeR")
  skip_if_not_installed("DiagrammeRsvg")
  d <- data.frame(
    step = "Eligible",
    n_persons = 20,
    n_person_trials = 22,
    n_A = 9,
    n_B = 13
  )
  g <- swereg::tteplan_flow_diagram(d, c(A = "Women's health", B = "Control"))
  svg <- DiagrammeRsvg::export_svg(g)
  expect_match(svg, "Women&#39;s health: 9", fixed = TRUE)
})

# Each person-trial is either eligible or excluded. A person can be both
# across trials, so this partition does not apply to distinct persons.
shared_flow_block <- function(home, total) {
  code <- file.path(home, "blocks.R")
  writeLines(
    c(
      "blocks <- list(flow = writeit::block(",
      "  fn = function(x) return(flow_counts(x)), format = 'flow',",
      "  parts = list(n = 'n', total = 'total', part = 'step',",
      "               levels = c('Eligible', 'Excluded'))))"
    ),
    code
  )
  d <- data.frame(step = c("Eligible", "Excluded"), n = c(7, 3), total = total)
  results <- file.path(home, "input.qs2")
  out <- file.path(home, "blocks.qs2")
  analysis <- file.path(home, "analysis.R")
  writeLines("flow_counts <- function(x) return(x$flow)", analysis)
  writeit::write_results(
    list(flow = d),
    results,
    "v001",
    c(analysis.R = unname(tools::md5sum(analysis)))
  )
  writeit::make_blocks(results, code, out, home)
  return(writeit::read_blocks(out, code, results)$flow)
}

test_that("writeit accepts an exhaustive partition of person-trials", {
  flow <- shared_flow_block(withr::local_tempdir(), 10)
  expect_equal(flow$n, c(7, 3))
  expect_equal(flow$total, c(10, 10))
})

test_that("writeit refuses inconsistent person-trial counts", {
  home <- withr::local_tempdir()
  expect_error(shared_flow_block(home, 11), "sum of n is 10, and total is 11")
  expect_false(file.exists(file.path(home, "blocks.qs2")))
})

test_that("the common analysis labels identify the analysis sets", {
  skip_if_not_installed("DiagrammeR")
  d <- data.frame(
    step = c("analysis_dataset_itt", "analysis_dataset"),
    n_persons = NA,
    n_person_trials = c(22, 20),
    n_A = c(9, 8),
    n_B = c(13, 12)
  )
  dot <- swereg::tteplan_flow_diagram(
    d,
    c(A = "Active", B = "Control")
  )$x$diagram
  expect_match(
    dot,
    "Analysis dataset (intention-to-treat)\\n22 person-trials",
    fixed = TRUE
  )
  expect_match(
    dot,
    "Analysis dataset (per-protocol)\\n20 person-trials",
    fixed = TRUE
  )
})
