# The Results sheet includes the counts and retention of the former summary.

skip_if_not_installed("openxlsx")
skip_if_not_installed("withr")

ss_export <- function(plan) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  path <- file.path(dir, "tables.xlsx")
  suppressMessages(suppressWarnings(plan$export_tables(path = path)))
  return(path)
}

# The XML of one worksheet, found through the workbook relationships.
ss_sheet_xml <- function(path, sheet) {
  dir <- withr::local_tempdir()
  utils::unzip(path, exdir = dir)
  read_all <- function(...) {
    return(paste(readLines(file.path(dir, ...), warn = FALSE), collapse = ""))
  }
  wb_xml <- read_all("xl", "workbook.xml")
  rels <- read_all("xl", "_rels", "workbook.xml.rels")
  tag <- regmatches(
    wb_xml,
    regexpr(sprintf('<sheet [^>]*name="%s"[^>]*/>', sheet), wb_xml)
  )
  stopifnot(length(tag) == 1L)
  rid <- sub('.*r:id="([^"]+)".*', "\\1", tag)
  rel <- regmatches(
    rels,
    regexpr(sprintf('<Relationship [^>]*Id="%s"[^>]*/>', rid), rels)
  )
  stopifnot(length(rel) == 1L)
  target <- sub('.*Target="([^"]+)".*', "\\1", rel)
  return(read_all("xl", target))
}

ss_plan <- .xp_plan("new")
ss_plan_path <- ss_export(ss_plan)

test_that("Results and Sensitivity retain every planned trial in grid order", {
  .wb_expect_estimates(ss_plan_path, ss_plan$get_estimates())
  for (sh in c("Results", "Sensitivity")) {
    s <- .wb_read(ss_plan_path, sh)
    expect_identical(s$ETT, rep(ss_plan$ett$ett_id, each = 2))
    expect_identical(s$Estimand, rep(c("PP", "ITT"), nrow(ss_plan$ett)))
    expect_identical(
      s[["Enrollment ID"]],
      rep(ss_plan$ett$enrollment_id, each = 2)
    )
    expect_identical(s$Outcome, rep(ss_plan$ett$outcome_name, each = 2))
    expect_equal(s[["Follow-up (weeks)"]], rep(ss_plan$ett$follow_up, each = 2))
    expect_false(any(vapply(s, function(x) any(x %in% "NA"), logical(1))))
    missing <- s[s$ETT == "ETT00006", ]
    expect_true(all(is.na(missing[, c(
      "RR",
      "RD per 10,000",
      "NNT",
      "Observed events (int)",
      "Observed events (cmp)"
    )])))
    expect_identical(missing[["RD status"]], rep("not computed", 2))
    expect_identical(missing[["Rates status"]], rep("not computed", 2))
    expect_false("Family" %in% names(s))
    h <- openxlsx::read.xlsx(ss_plan_path, sh, rows = 1, colNames = FALSE)
    expect_identical(unname(unlist(h)), names(s))
    xml <- ss_sheet_xml(ss_plan_path, sh)
    ref <- paste0(
      '<autoFilter ref="A1:',
      openxlsx::int2col(ncol(s)),
      nrow(s) + 1,
      '"/>'
    )
    expect_match(xml, ref, fixed = TRUE)
    expect_match(xml, '<pane [^>]*ySplit="1"[^>]*state="frozen"')
    expect_match(xml, '<pane [^>]*topLeftCell="B2"')
  }
})

test_that("PP retention compares each arm with ITT in the same trial", {
  s <- .wb_read(ss_plan_path, "Results")
  a <- s[s$Estimand == "PP", ]
  b <- s[s$Estimand == "ITT", ]
  expect_identical(a$ETT, b$ETT)
  x <- a[["Weighted PY (int)"]] / b[["Weighted PY (int)"]]
  y <- a[["Weighted PY (cmp)"]] / b[["Weighted PY (cmp)"]]
  want <- ifelse(
    is.finite(x) & is.finite(y),
    sprintf("%.0f%% / %.0f%%", 100 * x, 100 * y),
    NA_character_
  )
  expect_identical(a[["PP PY retention (int / cmp)"]], want)
  expect_true(all(is.na(b[["PP PY retention (int / cmp)"]])))
})

test_that("both estimands carry the family of their enrollment", {
  plan <- .xp_plan("new")
  plan$spec$enrollments[[1]]$family <- "Main"
  plan$spec$enrollments[[2]]$family <- "Sens: age 54-60"
  path <- ss_export(plan)
  s <- .wb_read(path, "Results")
  expect_identical(
    s$Family,
    ifelse(s[["Enrollment ID"]] == "01", "Main", "Sens: age 54-60")
  )
  ref <- paste0(
    '<autoFilter ref="A1:',
    openxlsx::int2col(ncol(s)),
    nrow(s) + 1,
    '"/>'
  )
  expect_match(ss_sheet_xml(path, "Results"), ref, fixed = TRUE)
})

test_that("a risk difference without an interval reads NE on the Results sheet", {
  # An arm with no event: `.tte_rd_curve()` keeps the point and sets both
  # bounds to NA. ETT00001 stores a truncated per-protocol risk difference of
  # -0.010, so its Results cell would otherwise read "-100.00".
  plan <- .xp_plan("new")
  rd <- data.table::copy(plan$results_ett$ETT00001$rd_pp_trunc)
  rd[, `:=`(rd_lo = NA_real_, rd_hi = NA_real_)]
  rd[, interval_status := "zero-event arm"]
  plan$results_ett$ETT00001$rd_pp_trunc <- rd
  s <- .wb_read(ss_export(plan), "Results")
  x <- s[s$ETT == "ETT00001" & s$Estimand == "PP", ]
  expect_identical(x[["RD per 10,000"]], "NE")
  expect_identical(x[["RD status"]], "zero-event arm")
  expect_equal(x[["Persons with event (int)"]], 11)
  expect_equal(x[["Persons with event (cmp)"]], 20)
})
