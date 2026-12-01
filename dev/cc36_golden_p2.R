# Usage: Rscript dev/cc36_golden_p2.R [<current tree>]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 2 of swereg #36 splits .plan_print_target_checklist() and
# .write_spec_summary() into helpers. This script compares the outputs of
# baseline commit 168b9a45 with the outputs of the current tree. Each tree
# runs the same driver in its own Rscript process.
#
# For the checklist, the driver records every printed line, the return value,
# and every warning, message and error text. For the sheet writer, it records
# the same, and also every cell of every sheet of the saved workbook, the sheet
# names, the merged ranges, the column widths, and every style applied to a
# cell, with its rows and its columns.
#
# The fixtures come from the builders of the phase 2 test files: the
# helper-*.R files, and the top-level assignments of the test files. The
# driver evaluates those assignments and runs no test_that() block.
#
# A fixture that MUST succeed MUST print at least one line, or write at least
# one non-empty cell. Otherwise the driver prints REACH_FAIL <fixture>:
# <reason>, and the script exits 1.
# The verdict is GOLDEN_SAME <n items> and exit 0, or the name of each
# differing item and exit 1.

args <- commandArgs(TRUE)
repo <- normalizePath(getwd())
current <- normalizePath(if (length(args) >= 1L) args[1] else repo)

driver <- function(pkg_root, test_root, out_file) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  suppressPackageStartupMessages(library(testthat))
  keep <- environment()
  for (h in sort(list.files(test_root, "^helper-.*\\.R$", full.names = TRUE))) {
    sys.source(h, envir = globalenv())
  }
  # The fixture builders of the test files. Only top-level assignments run.
  for (f in c(
    "test-target-checklist-prose.R",
    "test-target-checklist-item8-counts.R",
    "test-spec-summary-rule-and-models.R",
    "test-target_trial_sheet.R",
    "test-sparse-report.R",
    "test-only-prior-value.R",
    "test-isoyear-range.R",
    "test-tteplan-global-inclusion-rendering.R"
  )) {
    for (x in parse(file.path(test_root, f), keep.source = FALSE)) {
      if (is.call(x) && identical(x[[1L]], as.name("<-"))) {
        eval(x, globalenv())
      }
    }
  }
  ns <- asNamespace("swereg")
  checklist <- ns$.plan_print_target_checklist
  write_sheet <- ns$.write_spec_summary

  # Content only: a function or a formula becomes its deparse() text, and an
  # openxlsx workbook becomes its class name.
  clean <- function(x) {
    if (inherits(x, "Workbook")) {
      return("<Workbook>")
    }
    if (is.function(x) || inherits(x, "formula")) {
      return(deparse(x))
    }
    if (is.environment(x)) {
      stop("an environment in a recorded value")
    }
    if (is.list(x)) {
      at <- attributes(x)
      y <- lapply(unclass(x), clean)
      at$names <- NULL
      at$.internal.selfref <- NULL
      if (!length(at)) {
        return(list(list = y))
      }
      return(list(list = y, attributes = clean(at)))
    }
    return(x)
  }

  # One call: its value, every printed line, and every condition text.
  run <- function(expr) {
    conds <- list()
    value <- NULL
    printed <- utils::capture.output(
      value <- withCallingHandlers(
        tryCatch(expr, error = function(e) {
          structure(list(error = conditionMessage(e)), class = "golden_error")
        }),
        warning = function(w) {
          conds[[length(conds) + 1L]] <<- c("warning", conditionMessage(w))
          invokeRestart("muffleWarning")
        },
        message = function(m) {
          conds[[length(conds) + 1L]] <<- c("message", conditionMessage(m))
          invokeRestart("muffleMessage")
        }
      )
    )
    return(list(value = clean(value), printed = printed, conditions = conds))
  }
  error_of <- function(it) {
    v <- it$value
    if (is.list(v) && is.list(v$list) && !is.null(v$list$error)) {
      return(v$list$error)
    }
    return(NULL)
  }
  reach_fail <- function(tag, msg) {
    cat("REACH_FAIL", paste0(tag, ":"), msg, "\n")
    quit(status = 1L)
  }

  # Every field of an openxlsx Style object.
  style_fields <- function(s) {
    fl <- names(s$getRefClass()$fields())
    out <- lapply(fl, function(f) s$field(f))
    names(out) <- fl
    return(clean(out))
  }
  # The saved workbook as content.
  workbook_content <- function(wb) {
    path <- tempfile(fileext = ".xlsx")
    on.exit(unlink(path), add = TRUE)
    openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
    sheets <- openxlsx::getSheetNames(path)
    cells <- lapply(sheets, function(s) {
      tryCatch(
        clean(as.list(openxlsx::read.xlsx(
          path,
          sheet = s,
          colNames = FALSE,
          skipEmptyRows = FALSE,
          skipEmptyCols = FALSE
        ))),
        error = function(e) paste("read error:", conditionMessage(e))
      )
    })
    names(cells) <- sheets
    merged <- lapply(wb$worksheets, function(w) w$mergeCells)
    styles <- lapply(wb$styleObjects, function(o) {
      return(list(
        sheet = o$sheet,
        rows = o$rows,
        cols = o$cols,
        style = style_fields(o$style)
      ))
    })
    return(list(
      sheet_names = sheets,
      cells = cells,
      merged = clean(merged),
      col_widths = clean(wb$colWidths),
      styles = styles
    ))
  }
  n_nonempty <- function(content) {
    v <- unlist(content$cells, use.names = FALSE)
    return(sum(!is.na(v) & nzchar(as.character(v))))
  }

  items <- list()
  do_checklist <- function(tag, plan, must_succeed = TRUE) {
    it <- run(checklist(plan))
    items[[paste0("checklist_", tag)]] <<- it
    if (must_succeed) {
      e <- error_of(it)
      if (!is.null(e)) {
        reach_fail(paste0("checklist_", tag), paste("errored:", e))
      }
      if (length(it$printed) < 1L) {
        reach_fail(paste0("checklist_", tag), "printed no line")
      }
    }
    return(invisible(NULL))
  }
  do_sheet <- function(tag, plan, must_succeed = TRUE) {
    wb <- openxlsx::createWorkbook()
    it <- run(write_sheet(wb, plan))
    content <- workbook_content(wb)
    items[[paste0("sheet_", tag)]] <<- list(call = it, workbook = content)
    if (must_succeed) {
      e <- error_of(it)
      if (!is.null(e)) {
        reach_fail(paste0("sheet_", tag), paste("errored:", e))
      }
      if (n_nonempty(content) < 1L) {
        reach_fail(paste0("sheet_", tag), "wrote no non-empty cell")
      }
    }
    return(invisible(NULL))
  }
  both <- function(tag, plan) {
    do_checklist(tag, plan)
    do_sheet(tag, plan)
  }

  # ---- test-target-checklist-prose.R: a real plan before s1 --------------
  tcp_dir <- tempfile("tcp_")
  dir.create(tcp_dir)
  tcp <- suppressMessages(suppressWarnings(.tcp_build(tcp_dir)))
  both("tcp_no_results", tcp)
  # The estimand set drives items 6f and 7, as the test of that file does.
  orig_set <- ns$.TTE_ESTIMANDS
  assignInNamespace(".TTE_ESTIMANDS", orig_set[names(orig_set) == "pp"], "swereg")
  do_checklist("tcp_pp_only", tcp)
  assignInNamespace(".TTE_ESTIMANDS", orig_set, "swereg")

  # ---- test-target-checklist-item8-counts.R -------------------------------
  p <- .item8_plan()
  p$enrollment_counts <- list("01" = list(attrition = .item8_attrition()))
  both("item8_s1_only", p)

  p <- .item8_plan()
  p$enrollment_counts <- list("01" = list(attrition = .item8_attrition()))
  p$results_enrollment <- list("01" = list(
    n_baseline = 500,
    n_baseline_intervention = 180,
    n_baseline_comparator = 320
  ))
  tte_stamp_stages(p)
  do_checklist("item8_analysis_split", p)

  p <- .item8_plan()
  p$enrollment_counts <- list("01" = list(attrition = .item8_attrition()))
  p$results_enrollment <- list("01" = list(n_baseline = 500))
  tte_stamp_stages(p)
  do_checklist("item8_analysis_total", p)

  mat <- data.table::data.table(
    enrollment_period_id = c(0L, 1L),
    n_intervention_total = c(160, 200),
    n_comparator_total = c(240, 300),
    n_intervention_enrolled = c(100, 120),
    n_comparator_enrolled = c(200, 240)
  )
  p <- .item8_plan()
  p$enrollment_counts <- list("01" = list(
    attrition = .item8_attrition(drop_global_for = "eligible_age"),
    matching = mat
  ))
  do_checklist("item8_placeholder", p)

  p <- .item8_plan(ids = c("01", "02"))
  p$enrollment_counts <- list(
    "01" = list(attrition = .item8_attrition()),
    "02" = list(attrition = .item8_attrition(drop_global_for = "eligible_age"))
  )
  do_checklist("item8_one_incomplete", p)

  p <- .item8_plan(ids = c("01", "02"))
  p$enrollment_counts <- list(
    "01" = list(attrition = .item8_attrition()),
    "02" = list(attrition = .item8_attrition(), matching = mat)
  )
  do_checklist("item8_two_complete", p)

  p <- .item8_plan()
  p$enrollment_counts <- list("01" = list(
    attrition = .item8_attrition(),
    matching = data.table::data.table(
      enrollment_period_id = c(0L, 1L),
      n_intervention_total = c(110, 100),
      n_comparator_total = c(200, 200),
      n_intervention_enrolled = c(110, 100),
      n_comparator_enrolled = c(200, 200)
    )
  ))
  p$results_enrollment <- list("01" = list(
    n_baseline = 500,
    n_baseline_intervention = 180,
    n_baseline_comparator = 320
  ))
  rates_itt <- data.table::data.table(
    rd_exp = c(FALSE, TRUE),
    n_persons = c(300, 150),
    n_trials = c(398, 205),
    events_weighted = c(10, 8),
    py_weighted = c(400, 200),
    rate_per_100000py = c(2500, 4000)
  )
  data.table::setattr(rates_itt, "swereg_type", "rates")
  data.table::setattr(rates_itt, "treatment_var", "rd_exp")
  p$results_ett <- list()
  p$results_ett[[p$ett$ett_id[1L]]] <- list(rates_itt = rates_itt)
  tte_stamp_stages(p)
  do_checklist("item8_draw_and_analysis", p)

  # ---- helper-export_parity.R: ITT and per-protocol results ---------------
  both("xp_new_subgroups", .xp_plan("new"))
  both("xp_new_no_subgroups", .xp_plan("new", subgroups = FALSE, fill_summary = TRUE))
  do_checklist("xp_new_itt_untrunc", .xp_plan("new", itt_untrunc = TRUE))
  do_checklist("xp_legacy", .xp_plan("legacy"), must_succeed = FALSE)
  # A withheld result: the per-protocol horizon record of one ETT withholds.
  p <- .xp_plan("new")
  e1 <- names(p$results_ett)[1L]
  p$results_ett[[e1]]$horizon_pp$withheld <- TRUE
  do_checklist("xp_withheld", p)

  # ---- helper-sparse_report.R: the rare-condition rule --------------------
  both("spr_fast", spr_report_fast_plan(env = keep))
  both("spr_none_excluded", spr_report_fast_plan(none_excluded = TRUE, env = keep))
  p <- spr_report_fast_plan(env = keep)
  p$sparse_decision <- NULL
  both("spr_no_decision", p)
  p <- spr_report_fast_plan(env = keep)
  p$sparse_decision <- NULL
  p$spec$rare_condition_rule <- NULL
  both("spr_no_rule", p)
  p <- spr_report_fast_plan(env = keep)
  p$spec$confounders[[2L]]$name <- NULL
  p$spec$confounders[[3L]]$name <- NULL
  both("spr_unnamed_confounders", p)
  both("spr_all_drive", spr_report_all_drive(spr_report_fast_plan(env = keep)))

  # ---- test-tteplan-global-inclusion-rendering.R --------------------------
  both("gir_criterion", gir_plan(gir_spec(list(gir_criterion()))))
  both("gir_none", gir_plan(gir_spec(criteria = NULL, n_enrollments = 2L)))
  both("gir_18_enrollments", gir_plan(gir_spec(list(gir_criterion()), n_enrollments = 18L)))
  both("gir_default_window", gir_plan(gir_spec(list(gir_criterion(window = NULL)))))
  both(
    "gir_enrollment_has_event",
    gir_plan(gir_spec(
      list(gir_criterion()),
      enrollment_has_event = gir_criterion(
        name = "Prior event A",
        source_variable = "osd_a"
      )
    ))
  )
  # The stratum sentences of items 6c and 7a for a period of one and of two
  # weeks. The test plans set period_width = 4.
  for (pw in c(1L, 2L)) {
    p <- gir_plan(gir_spec(list(gir_criterion())))
    p$period_width <- pw
    do_checklist(paste0("gir_period_width_", pw), p)
  }

  # ---- test-only-prior-value.R: a washout in each of the four blocks ------
  for (block in c(
    "global_inclusion",
    "global_exclusion",
    "additional_inclusion",
    "additional_exclusion"
  )) {
    for (type in c("only_prior_value", "no_prior_value")) {
      value <- if (type == "only_prior_value") "local_or_none_mht" else "systemic_mht"
      spec <- .opv_read(block, .opv_entry(type, value))
      both(paste0("opv_", block, "_", type), .opv_plan(spec))
    }
  }

  # ---- test-isoyear-range.R -----------------------------------------------
  both("iyr_pe01", .iyr_plan_list(.iyr_pe01_spec()))
  both("iyr_pe01_exclusion", .iyr_plan_list(.iyr_pe01_excl_spec()))
  both(
    "iyr_equal_blocks",
    .iyr_plan_list(.iyr_read(.iyr_spec_list(
      enrollments = list(
        .iyr_enrollment(id = "PE01", extra = list(.iyr_entry(2008L, 2016L))),
        .iyr_enrollment(id = "PE02", extra = list(.iyr_entry(2008L, 2016L))),
        .iyr_enrollment(id = "PL01", extra = list(.iyr_entry(2017L, 2020L)))
      ),
      isoyears = c(2006L, 2020L)
    )))
  )
  spec <- .iyr_spec_list(
    enrollments = list(.iyr_enrollment(id = "M01")),
    isoyears = NULL
  )
  spec$inclusion_criteria <- list(criteria = list(list(
    name = "Prior event A",
    type = "has_event",
    implementation = list(
      source_variable = "osd_a",
      window = "lifetime_before_baseline"
    )
  )))
  both("iyr_no_global_isoyears", .iyr_plan_list(.iyr_read(spec)))
  both(
    "iyr_calendar_auto",
    .iyr_plan_list(.iyr_pe01_spec(
      standing_methods = list(calendar_time = list(handling = "auto-adjusted"))
    ))
  )
  both(
    "iyr_calendar_note",
    .iyr_plan_list(.iyr_pe01_spec(
      standing_methods = list(calendar_time = list(
        handling = "auto-adjusted",
        note = "Calendar time enters as a spline of the trial index."
      ))
    ))
  )

  # ---- test-target_trial_sheet.R and the no-spec branch -------------------
  do_sheet("tt_fixture", .tt_fixture_plan())
  # No spec: the sheet writes one line, and the checklist stops.
  do_sheet("no_spec", list(spec = NULL))
  do_checklist("no_spec", list(spec = NULL), must_succeed = FALSE)

  # ---- Content check, then save -------------------------------------------
  for (n in names(items)) {
    it <- list(items[[n]])
    bad <- any(rapply(it, is.environment, how = "unlist")) ||
      any(rapply(it, function(z) typeof(z) == "externalptr", how = "unlist")) ||
      any(rapply(
        it,
        function(z) inherits(z, c("function", "formula")),
        how = "unlist"
      ))
    if (isTRUE(bad)) {
      stop(
        "item ",
        n,
        " holds an environment, a pointer, a function or a formula"
      )
    }
  }
  qs2::qs_save(items, out_file)
}

# ---- Two processes, then the verdict --------------------------------------
tmp <- tempfile("cc36_golden_p2_")
dir.create(tmp)
base_root <- file.path(tmp, "base")
dir.create(base_root)
st <- system2(
  "sh",
  c(
    "-c",
    shQuote(sprintf(
      "git -C %s archive 168b9a45 | tar -x -C %s",
      shQuote(repo),
      shQuote(base_root)
    ))
  )
)
stopifnot(st == 0L, file.exists(file.path(base_root, "DESCRIPTION")))

drv_file <- file.path(tmp, "driver.R")
writeLines(
  c(
    paste("driver <-", paste(deparse(driver), collapse = "\n")),
    "a <- commandArgs(TRUE)",
    "driver(a[1], a[2], a[3])"
  ),
  drv_file
)
# Both runs read the helpers and the test files of the current tree, so the
# fixtures are the same and only the package code differs.
test_root <- file.path(current, "tests", "testthat")
out <- c(base = file.path(tmp, "base.qs2"), now = file.path(tmp, "now.qs2"))
roots <- c(base = base_root, now = current)
for (k in names(out)) {
  st <- system2(
    file.path(R.home("bin"), "Rscript"),
    c(
      shQuote(drv_file),
      shQuote(roots[[k]]),
      shQuote(test_root),
      shQuote(out[[k]])
    )
  )
  if (st != 0L || !file.exists(out[[k]])) {
    cat("DRIVER_FAILED", k, "\n")
    quit(status = 1L)
  }
}
b <- qs2::qs_read(out[["base"]])
n <- qs2::qs_read(out[["now"]])
all_names <- union(names(b), names(n))
diff <- all_names[
  !vapply(all_names, function(k) identical(b[[k]], n[[k]]), logical(1))
]
unlink(tmp, recursive = TRUE)
if (length(diff)) {
  cat("GOLDEN_DIFFERS:", diff, sep = "\n  ")
  cat("\n")
  quit(status = 1L)
}
cat("GOLDEN_SAME", length(all_names), "\n")
