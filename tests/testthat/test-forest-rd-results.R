# The original plan of test-no-rate-ratio.R.
fr_fixture <- readRDS(test_path("fixtures", IRI_FIXTURE))$outputs

fr_plan <- function() {
  plan <- swereg::TTEPlan$new(
    project_prefix = "forest",
    skeleton_files = "synthetic.qs2",
    global_max_isoyearweek = "2019-26",
    ett = data.table::as.data.table(fr_fixture$results$ett)
  )
  plan$spec <- fr_fixture$results$spec
  plan$sparse_decision <- fr_fixture$results$sparse_decision
  plan$sparse_rule_hash <- swereg:::.tte_sparse_rule_hash(
    plan$spec$rare_condition_rule
  )
  plan$results_ett <- qs2::qs_read(test_path("fixtures", "forest-input.qs2"))
  return(tte_stamp_stages(plan))
}

# One comparison followed by its levels. Keep the labels, position and
# measurements together to detect a point on the wrong line.
fr_values <- function(estimand) {
  e <- fr_fixture$accessors$get_estimates
  s <- fr_fixture$accessors$get_subgroups
  rows <- list()
  for (i in seq_len(8L)) {
    id <- sprintf("ETT%05d", i)
    .tte_main <- which(
      e$ett_id == id & e$estimand == estimand & e$weights == "truncated"
    )
    x <- e[.tte_main]
    label <- sprintf(
      "%s (%s) (%dw)",
      x$outcome_name,
      x$outcome_role,
      x$follow_up
    )
    base <- list(label = label)
    cols <- c("rd", "rd_lo", "rd_hi", "rr", "rr_lo", "rr_hi", "interval_status")
    counts <- c(
      "events_unweighted_int",
      "py_int",
      "rate_int",
      "events_unweighted_cmp",
      "py_cmp",
      "rate_cmp"
    )
    rows[[length(rows) + 1L]] <- c(base, as.list(x)[c(cols, counts)])
    names <- c(rd_sex = "Sex", rd_grp = "Group")
    .tte_levels <- which(
      s$ett_id == id & s$estimand == estimand & s$measure == "rd"
    )
    g <- s[.tte_levels]
    for (j in seq_len(4L)) {
      v <- g$subgroup_var[j]
      l <- g$subgroup_level[j]
      w <- fr_fixture$decisions[[estimand]][[id]]$subgroups[[v]][[l]]$windows
      .tte_j <- j
      rows[[length(rows) + 1L]] <- c(
        list(
          label = paste0(names[[v]], ": ", l),
          events_unweighted_int = g$events_int[j],
          rate_int = NA_real_,
          py_int = w$py_weighted[w$arm == "intervention"],
          events_unweighted_cmp = g$events_cmp[j],
          rate_cmp = NA_real_,
          py_cmp = w$py_weighted[w$arm == "comparator"]
        ),
        as.list(g[.tte_j])[cols]
      )
    }
  }
  return(data.table::rbindlist(rows, use.names = TRUE))
}

fr_plots <- function(plan, dir) {
  plots <- list()
  render <- swereg:::.render_combined_forest_plot
  testthat::local_mocked_bindings(
    .render_combined_forest_plot = function(...) {
      out <- render(...)
      plots[[length(plots) + 1L]] <<- out$plot
      return(out)
    },
    .package = "swereg"
  )
  spec <- list(
    type = "forest",
    label = "results",
    estimands = c("pp", "itt"),
    exposures = list(
      first = sprintf("ETT%05d", 1:4),
      second = sprintf("ETT%05d", 5:8)
    )
  )
  paths <- plan$export(list(spec), dir = dir)
  expect_identical(
    basename(paths),
    c("01_results_pp.png", "01_results_itt.png")
  )
  expect_true(all(file.size(paths) > 0))
  return(stats::setNames(plots, c("pp", "itt")))
}

test_that("the exported forest places each RD and its interval beside its RR and arm totals", {
  plots <- fr_plots(fr_plan(), withr::local_tempdir())
  for (est in c("pp", "itt")) {
    x <- fr_values(est)
    q <- plots[[est]]
    layers <- ggplot2::ggplot_build(q[[4]])$data
    drawn <- which(is.finite(x$rd_lo) & is.finite(x$rd_hi))
    expect_equal(layers[[3]]$x, 10000 * x$rd[drawn], tolerance = 1e-12)
    # Every mark is at the height of its label.
    y <- ggplot2::ggplot_build(q[[1]])$data[[2]]$y
    expect_length(y, nrow(x))
    expect_equal(layers[[3]]$y, y[drawn])
    expect_equal(layers[[2]]$xmin, 10000 * x$rd_lo[drawn], tolerance = 1e-12)
    expect_equal(layers[[2]]$xmax, 10000 * x$rd_hi[drawn], tolerance = 1e-12)
    expect_equal(layers[[2]]$y, y[drawn])
    expect_equal(c(layers[[1]]$x, layers[[1]]$xend), c(0, 0))
    body <- function(i) return(ggplot2::ggplot_build(q[[i]])$data[[2]])
    expect_identical(body(1)$label, x$label)
    for (i in c(1:3, 5:6)) {
      expect_equal(body(i)$y, y)
    }
    expect_identical(body(2)$label, sprintf("%.0f", x$events_unweighted_int))
    expect_identical(body(3)$label, sprintf("%.0f", x$events_unweighted_cmp))
    # The largest value of the figure is over 10, so no cell has a decimal.
    signed <- function(v) {
      v <- round(10000 * v)
      text <- formatC(abs(v), format = "d", big.mark = ",")
      return(paste0(ifelse(v > 0, "+", ifelse(v < 0, "-", "")), text))
    }
    rd <- sprintf(
      "%s (%s to %s)",
      signed(x$rd),
      signed(x$rd_lo),
      signed(x$rd_hi)
    )
    rd[!is.finite(x$rd_lo)] <- "not estimable"
    rr <- sprintf("%.2f (%.2f to %.2f)", x$rr, x$rr_lo, x$rr_hi)
    no_ci <- is.finite(x$rr) & !is.finite(x$rr_lo)
    rr[no_ci] <- sprintf("%.2f (no CI)", x$rr[no_ci])
    rr[!is.finite(x$rr)] <- "not estimable"
    withheld <- which(startsWith(
      x$interval_status,
      "below minimum-events rule"
    ))
    rd[withheld] <- "Withheld (minimum-events rule)"
    rr[withheld] <- "NE"
    # A long cell takes several lines.
    expect_identical(gsub("\n", " ", body(5)$label), rd)
    expect_identical(body(6)$label, rr)
  }
})

fr_workbook <- function(plan) {
  wb <- openxlsx::createWorkbook()
  swereg:::.workbook_results(wb, plan)
  file <- tempfile(fileext = ".xlsx")
  openxlsx::saveWorkbook(wb, file)
  read <- function(name, start) {
    d <- openxlsx::read.xlsx(file, name, startRow = start, colNames = FALSE)
    names(d) <- as.character(d[1, ])
    return(d[-1, , drop = FALSE])
  }
  d <- read("Results", 1)
  return(list(
    sub = read("Subgroups", 3),
    pp = d[d$Estimand == "PP", ],
    itt = d[d$Estimand == "ITT", ]
  ))
}

test_that("the results and effect modification cells match the stored contrasts and tests", {
  wb <- fr_workbook(fr_plan())
  e <- fr_fixture$accessors$get_estimates
  s <- fr_fixture$accessors$get_subgroups
  expect_identical(wb$sub$ETT, rep(sprintf("ETT%05d", 1:8), each = 6L))
  expect_identical(
    wb$sub$Subgroup,
    rep(rep(c("rd_sex", "rd_grp"), each = 3L), 8L)
  )
  expect_identical(
    wb$sub$Level,
    rep(c("all", "men", "women", "all", "thick", "thin"), 8L)
  )
  for (est in c("pp", "itt")) {
    .tte_main <- which(e$estimand == est & e$weights == "truncated")
    x <- e[.tte_main]
    main <- wb[[est]]
    expect_identical(main$ETT, x$ett_id)
    .wb_number(main[["RD per 10,000"]], 10000 * x$rd)
    .wb_number(main[["RD lower"]], 10000 * x$rd_lo)
    .wb_number(main[["RD upper"]], 10000 * x$rd_hi)
    .wb_number(main$RR, x$rr)
    .wb_number(main[["RR lower"]], x$rr_lo)
    .wb_number(main[["RR upper"]], x$rr_hi)
  }
  .wb_expect_subgroups(wb$sub, e, s)
})

test_that("one trial can have two contrasts with separate arm pairs", {
  d <- as.data.frame(fr_fixture$accessors$get_estimates)[1:2, ]
  d$ett_id <- "shared"
  d$intervention_name <- c("A", "B")
  d$comparator_name <- "C"
  d$rd <- c(-0.01, 0.02)
  d$rd_lo <- c(-0.02, 0.01)
  d$rd_hi <- c(0, 0.03)
  d$group_label <- c("first", "second")
  q <- swereg::tteplan_forest_plot(d, label_format = "{intervention_name}")
  expect_equal(ggplot2::ggplot_build(q[[4]])$data[[3]]$x, c(-100, 200))
  labels <- ggplot2::ggplot_build(q[[1]])$data
  expect_identical(labels[[2]]$label, c("A", "B"))
  expect_identical(labels[[3]]$label, c("first (A vs C)", "second (B vs C)"))
  # Two pairs in one group: the row label names each pair, once.
  d$group_label <- "one"
  q <- swereg::tteplan_forest_plot(d, label_format = "{ett_id}")
  labels <- ggplot2::ggplot_build(q[[1]])$data
  expect_identical(labels[[2]]$label, c("shared (A vs C)", "shared (B vs C)"))
  expect_identical(labels[[3]]$label, "one")
  q <- swereg::tteplan_forest_plot(
    d,
    label_format = "{intervention_name} vs {comparator_name}"
  )
  expect_identical(
    ggplot2::ggplot_build(q[[1]])$data[[2]]$label,
    c("A vs C", "B vs C")
  )
})

test_that("a stored withholding decision suppresses even a finite point", {
  d <- as.data.frame(fr_fixture$accessors$get_estimates)[1:2, ]
  expect_true(all(is.finite(d$rd) & is.finite(d$rr)))
  d$horizon_status[
    1L
  ] <- "below minimum-events rule: comparator arm, weeks 0-26"
  q <- swereg::tteplan_forest_plot(d)
  layers <- ggplot2::ggplot_build(q[[4]])$data
  second <- ggplot2::ggplot_build(q[[1]])$data[[2]]$y[2L]
  expect_equal(layers[[3]]$y, second)
  expect_equal(layers[[2]]$y, second)
  expect_identical(
    gsub("\n", " ", ggplot2::ggplot_build(q[[5]])$data[[2]]$label[1L]),
    "Withheld (minimum-events rule)"
  )
  expect_identical(ggplot2::ggplot_build(q[[6]])$data[[2]]$label[1L], "NE")
})

test_that("withholding only the risk ratio preserves both risk differences and the other ratio", {
  d <- data.frame(
    enrollment_name = "Treatment",
    outcome_name = c("Admission", "Fracture"),
    follow_up = 52,
    intervention_name = "Treated",
    comparator_name = "Untreated",
    events_unweighted_int = c(15, 30),
    rate_int = c(1503, 3034),
    py_int = 992,
    events_unweighted_cmp = 20,
    rate_cmp = 2045,
    py_cmp = 989,
    rd = c(-0.005, 0.01),
    rd_lo = c(-0.017, -0.002),
    rd_hi = c(0.007, 0.022),
    rr = c(0.75, 1.5),
    rr_lo = c(0.39, 0.78),
    rr_hi = c(1.46, 2.92),
    interval_status = "spans null",
    rr_status = c(
      "below minimum-events rule: comparator arm, weeks 0-26",
      "ok"
    ),
    horizon_status = "all windows pass"
  )
  q <- swereg::tteplan_forest_plot(d)
  ratios <- ggplot2::ggplot_build(q[[6]])$data[[2]]$label
  expect_identical(ratios, c("NE", "1.50 (0.78 to 2.92)"))
  expect_identical(swereg:::.rr_sheet_cells(d[1, ]), list(NA_real_, "NE"))
  expect_identical(swereg:::.rr_sheet_cells(d[2, ]), list(1.5, "0.78 to 2.92"))
  layers <- ggplot2::ggplot_build(q[[4]])$data
  expect_equal(layers[[3]]$x, c(-50, 100))
  expect_equal(layers[[2]]$xmin, c(-170, -20))
  expect_equal(layers[[2]]$xmax, c(70, 220))
  expect_identical(
    ggplot2::ggplot_build(q[[5]])$data[[2]]$label,
    c("-50 (-170 to +70)", "+100 (-20 to +220)")
  )
})
