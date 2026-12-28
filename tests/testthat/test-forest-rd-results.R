# The original plan of test-irr-independent.R. Its fixture holds every
# estimate and the person-years of each subgroup level. The feasibility
# records omit weighted events, so take them separately from the s2 panels.
fr_fixture <- readRDS(test_path("fixtures", IRI_FIXTURE))$outputs
fr_events <- data.table::fread(test_path("fixtures", "forest-events.csv"))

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
    base <- list(label = label, y = -(5 * (i - 1) + 1 + ceiling(i / 4)))
    cols <- c("rd", "rd_lo", "rd_hi", "rr", "rr_lo", "rr_hi", "interval_status")
    counts <- c("events_int", "py_int", "events_cmp", "py_cmp")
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
      hit <- which(
        fr_events$ett_id == id &
          fr_events$estimand == estimand &
          fr_events$subgroup_var == v &
          fr_events$subgroup_level == l
      )
      .tte_j <- j
      rows[[length(rows) + 1L]] <- c(
        list(
          label = paste0(names[[v]], ": ", l),
          y = base$y - j,
          events_int = fr_events$events_int[hit],
          py_int = w$py_weighted[w$arm == "intervention"],
          events_cmp = fr_events$events_cmp[hit],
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
    layers <- ggplot2::ggplot_build(q[[length(q)]])$data
    drawn <- which(is.finite(x$rd_lo) & is.finite(x$rd_hi))
    expect_equal(layers[[3]]$x, 10000 * x$rd[drawn], tolerance = 1e-12)
    expect_equal(layers[[3]]$y, x$y[drawn])
    expect_equal(layers[[2]]$xmin, 10000 * x$rd_lo[drawn], tolerance = 1e-12)
    expect_equal(layers[[2]]$xmax, 10000 * x$rd_hi[drawn], tolerance = 1e-12)
    expect_equal(layers[[2]]$y, x$y[drawn])
    expect_equal(layers[[1]]$xintercept, 0)
    body <- function(i) return(ggplot2::ggplot_build(q[[i]])$data[[2]])
    expect_identical(body(1)$label, x$label)
    for (i in 1:6) {
      expect_equal(body(i)$y, x$y)
    }
    expect_identical(
      body(2)$label,
      sprintf("%.1f / %.0f", x$events_int, x$py_int)
    )
    expect_identical(
      body(3)$label,
      sprintf("%.1f / %.0f", x$events_cmp, x$py_cmp)
    )
    rd <- sprintf(
      "%+.2f (%+.2f to %+.2f)",
      10000 * x$rd,
      10000 * x$rd_lo,
      10000 * x$rd_hi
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
    expect_identical(body(4)$label, rd)
    expect_identical(body(6)$label, rr)
  }
})

fr_workbook <- function(plan) {
  wb <- openxlsx::createWorkbook()
  swereg:::.plan_export_tables_effect_modification(wb, plan, plan$ett, list())
  for (est in c("pp", "itt")) {
    slot <- if (est == "pp") "pp_trunc" else "itt"
    swereg:::.write_results_single(
      wb,
      est,
      plan,
      paste0("rates_", slot),
      paste0("irr_", slot),
      paste0("rd_", slot)
    )
  }
  file <- tempfile(fileext = ".xlsx")
  openxlsx::saveWorkbook(wb, file)
  read <- function(name, start) {
    d <- openxlsx::read.xlsx(file, name, startRow = start, colNames = FALSE)
    names(d) <- as.character(d[1, ])
    return(d[-1, , drop = FALSE])
  }
  return(list(
    sub = read("Effect modification", 3),
    pp = read("pp", 1),
    itt = read("itt", 1)
  ))
}

fr_ratio_ci <- function(r, lo, hi) {
  ci <- sprintf("%.2f to %.2f", lo, hi)
  ci[!is.finite(lo)] <- "no CI"
  ci[!is.finite(r)] <- NA_character_
  return(ci)
}

fr_number <- function(got, want, ne = rep(FALSE, length(want))) {
  expect_identical(which(got == "NE"), which(ne))
  got[ne] <- NA_character_
  want[ne] <- NA_real_
  expect_equal(as.numeric(got), as.numeric(want), tolerance = 1e-12)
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
    .tte_sub <- which(s$measure == "rd" & s$estimand == est)
    x <- e[.tte_main]
    g <- s[.tte_sub]
    main <- wb[[est]]
    fr_number(main[["Risk difference per 10,000"]], 10000 * x$rd)
    expect_identical(
      main[["Risk difference 95% CI"]],
      sprintf("%+.2f to %+.2f", 10000 * x$rd_lo, 10000 * x$rd_hi)
    )
    fr_number(main[["Risk ratio"]], x$rr)
    expect_identical(
      main[["Risk ratio 95% CI"]],
      fr_ratio_ci(x$rr, x$rr_lo, x$rr_hi)
    )

    cells <- function(label) return(wb$sub[[paste(toupper(est), label)]])
    all <- seq(1, 48, 3)
    fr_number(cells("RD per 10,000")[all], rep(10000 * x$rd, each = 2))
    fr_number(cells("RR")[all], rep(x$rr, each = 2))
    first <- seq(1, 32, 2)
    joint_ne <- startsWith(g$em_rd_status[first], "below minimum-events rule")
    fr_number(
      cells("joint RD statistic")[all],
      g$em_rd_statistic[first],
      joint_ne
    )
    fr_number(cells("joint RD df")[all], g$em_rd_df[first], joint_ne)
    fr_number(cells("joint RD p")[all], g$em_rd_pvalue[first], joint_ne)
    expect_true(all(is.na(cells("joint RD p")[-all])))
    withheld <- startsWith(g$interval_status, "below minimum-events rule")
    no_ci <- !is.finite(g$rd_lo)
    fr_number(cells("RD per 10,000")[-all], 10000 * g$rd, no_ci)
    rd_ci <- sprintf("%+.2f to %+.2f", 10000 * g$rd_lo, 10000 * g$rd_hi)
    rd_ci[no_ci] <- "NE"
    rd_ci[withheld] <- "Withheld (minimum-events rule)"
    expect_identical(cells("RD 95% CI")[-all], rd_ci)
    fr_number(cells("RR")[-all], g$rr, withheld)
    rr_ci <- fr_ratio_ci(g$rr, g$rr_lo, g$rr_hi)
    rr_ci[withheld] <- "NE"
    expect_identical(cells("RR 95% CI")[-all], rr_ci)
    ratio_ne <- startsWith(g$rr_ratio_status, "below minimum-events rule")
    fr_number(cells("ratio of RRs")[-all], g$rr_ratio, ratio_ne)
    ci <- fr_ratio_ci(g$rr_ratio, g$rr_ratio_lo, g$rr_ratio_hi)
    ci[g$rr_ratio_status == "reference level"] <- "reference"
    ci[ratio_ne] <- "NE"
    expect_identical(cells("ratio of RRs 95% CI")[-all], ci)
  }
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
  expect_equal(ggplot2::ggplot_build(q[[7]])$data[[3]]$x, c(-100, 200))
  labels <- ggplot2::ggplot_build(q[[1]])$data
  expect_identical(labels[[2]]$label, c("A", "B"))
  expect_identical(labels[[3]]$label, c("first (A vs C)", "second (B vs C)"))
  d$group_label <- "one"
  expect_error(swereg::tteplan_forest_plot(d), "more than one pair")
})

test_that("a stored withholding decision suppresses even a finite point", {
  d <- as.data.frame(fr_fixture$accessors$get_estimates)[1:2, ]
  expect_true(all(is.finite(d$rd) & is.finite(d$rr)))
  d$horizon_status[
    1L
  ] <- "below minimum-events rule: comparator arm, weeks 0-26"
  q <- swereg::tteplan_forest_plot(d)
  layers <- ggplot2::ggplot_build(q[[7]])$data
  expect_equal(layers[[3]]$y, -2)
  expect_equal(layers[[2]]$y, -2)
  expect_identical(
    ggplot2::ggplot_build(q[[4]])$data[[2]]$label[1L],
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
    events_int = c(15, 30),
    py_int = 992,
    events_cmp = 20,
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
  layers <- ggplot2::ggplot_build(q[[7]])$data
  expect_equal(layers[[3]]$x, c(-50, 100))
  expect_equal(layers[[2]]$xmin, c(-170, -20))
  expect_equal(layers[[2]]$xmax, c(70, 220))
  expect_identical(
    ggplot2::ggplot_build(q[[4]])$data[[2]]$label,
    c("-50.00 (-170.00 to +70.00)", "+100.00 (-20.00 to +220.00)")
  )
})
