# Usage: Rscript dev/cc36_golden_p7.R [<current tree>]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 7 of swereg #36 splits .write_overview_min_events() and
# .swereg_table1() into helpers. This script compares the outputs of baseline
# commit 168b9a45 with the outputs of the current tree. Each tree runs the same
# driver in its own Rscript process.
#
# The recorded inputs. A recorder process loads the baseline tree and runs the
# five test files of the phase list with trace() on both targets. The tracer
# serialises the arguments of every call at the moment of the call.
#   - .write_overview_min_events(): the tests mock .overview_cuts() and
#     .tte_not_in_data(). So the tracer also records what each of the two
#     returns for the call, under the mocks of that moment. The replay mocks
#     both to return the recorded values, and writes into a new workbook.
#   - .swereg_table1(): the tracer records every formal argument.
# Both drivers replay the same saved inputs, one entry per distinct input.
#
# The synthetic inputs. The driver builds them on .xp_plan() of
# helper-export_parity.R and on hand-made data, one fixture per branch. Each
# fixture is registered with the outcome it MUST have, "ok" or "error".
#   - .write_overview_min_events(), unmocked: subgroups, no subgroups, a level
#     below the minimum, every level withheld, a level `missing`, an exempt
#     comparison, the rule threshold NULL, 0, 5, 7 and 25, an empty plan, and
#     a legacy plan. Mocked inputs add an outcome and a comparison not in the
#     data, a single year, an empty grid, and rows with no ETT.
#   - .swereg_table1(): numeric, Date, POSIXct, factor, character and logical
#     variables, binary and multi-level SMD, a singular covariance, missing
#     values under each show_missing value, no observed level, weights with
#     zero and NA, every strata type, arm labels, digits, no SMD, an empty
#     variable list, a single stratum, three strata and the input errors.
#
# The recorded content.
#   - .write_overview_min_events(): the return value, every printed line,
#     every warning and message, and the saved workbook: every cell of every
#     sheet, read back with read.xlsx(colNames = FALSE, skipEmptyRows =
#     FALSE, skipEmptyCols = FALSE), the sheet names, the merged ranges, the
#     column widths, the frozen panes, and every applied style reduced to its
#     fields.
#   - .swereg_table1(): the full return value, every column and every
#     attribute reduced to content, every printed line, and every warning,
#     message and error text.
#
# Masks: an absolute path under the per-process R temp directory becomes
# "<RTMP>". Nothing else is masked.
#
# Reach: every registered fixture MUST produce its items. A success fixture
# MUST return without an error and write at least one non-empty cell or one
# row. An error fixture MUST stop, and it never counts as reach. The driver
# also asserts, from the saved items, that each named branch shows its own
# cell, fill or error text. It prints FIXTURE_COVERAGE_OK <n fixtures>, or
# REACH_FAIL and exit 1. The verdict prints the item count per prefix, then
# GOLDEN_SAME <n items> and exit 0, or the name of each differing item and
# exit 1.

args <- commandArgs(TRUE)
repo <- normalizePath(getwd())
current <- normalizePath(if (length(args) >= 1L) args[1] else repo)

# ---- The recorder: the inputs of the phase test files ---------------------
recorder <- function(pkg_root, test_root, out_file) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  setwd(dirname(dirname(test_root)))
  rec <- new.env()
  rec$ov <- list()
  rec$t1 <- list()
  # The value of a call in the frame of the target, or the error.
  try_eval <- function(expr, env) {
    return(tryCatch(eval(expr, env), error = function(e) e))
  }
  assign(
    ".cc36_rec_ov",
    function(env) {
      rec$ov[[length(rec$ov) + 1L]] <- serialize(
        list(
          plan = get("plan", envir = env),
          records = get("records", envir = env),
          subgroup_counts = get("subgroup_counts", envir = env),
          x = try_eval(
            quote(.overview_cuts(plan, records, subgroup_counts)),
            env
          ),
          nid = try_eval(quote(.tte_not_in_data(plan)), env)
        ),
        NULL
      )
      return(invisible(NULL))
    },
    envir = globalenv()
  )
  assign(
    ".cc36_rec_t1",
    function(env) {
      fm <- names(formals(get(".swereg_table1", envir = asNamespace("swereg"))))
      rec$t1[[length(rec$t1) + 1L]] <- serialize(mget(fm, envir = env), NULL)
      return(invisible(NULL))
    },
    envir = globalenv()
  )
  ns <- asNamespace("swereg")
  where <- list(ns)
  if ("package:swereg" %in% search()) {
    where <- c(where, list(as.environment("package:swereg")))
  }
  for (w in where) {
    suppressMessages(trace(
      ".write_overview_min_events",
      tracer = quote(.cc36_rec_ov(environment())),
      where = w,
      print = FALSE
    ))
    suppressMessages(trace(
      ".swereg_table1",
      tracer = quote(.cc36_rec_t1(environment())),
      where = w,
      print = FALSE
    ))
  }
  files <- c(
    "test-feasibility-overview.R",
    "test-table1.R",
    "test-table1-quartiles.R",
    "test-table1_smd_numeric.R",
    "test-recompute-baselines-skip.R"
  )
  Sys.setenv(NOT_CRAN = "true")
  for (f in files) {
    n0 <- c(length(rec$ov), length(rec$t1))
    suppressWarnings(suppressMessages(testthat::test_file(
      file.path(test_root, f),
      reporter = "silent"
    )))
    cat(
      "RECORDED",
      f,
      "overview",
      length(rec$ov) - n0[1L],
      "table1",
      length(rec$t1) - n0[2L],
      "\n"
    )
  }
  # One entry per distinct input. Two serialisations of the same input can
  # differ in the bytes of an environment, so the key is the hash of the
  # unserialised content.
  dedupe <- function(x) {
    keys <- vapply(x, function(r) rlang::hash(unserialize(r)), "")
    return(x[!duplicated(keys)])
  }
  out <- list(ov = dedupe(rec$ov), t1 = dedupe(rec$t1))
  cat(
    "RECORDED_DISTINCT overview",
    length(out$ov),
    "table1",
    length(out$t1),
    "\n"
  )
  saveRDS(out, out_file)
}

# ---- The driver ------------------------------------------------------------
driver <- function(pkg_root, test_root, rec_file, out_file) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  suppressPackageStartupMessages(library(testthat))
  setwd(dirname(dirname(test_root)))
  Sys.setenv(NOT_CRAN = "true")
  for (h in sort(list.files(test_root, "^helper-.*\\.R$", full.names = TRUE))) {
    sys.source(h, envir = globalenv())
  }
  ns <- asNamespace("swereg")
  rtmp <- normalizePath(tempdir())

  strip_chr <- function(s) {
    s <- gsub(rtmp, "<RTMP>", s, fixed = TRUE)
    return(gsub("/tmp/Rtmp[A-Za-z0-9]+", "<RTMP>", s))
  }
  # Content only: no environment, pointer, closure or formula survives.
  clean <- function(x) {
    if (inherits(x, "Workbook")) {
      return("<Workbook>")
    }
    if (is.function(x) || inherits(x, "formula")) {
      return(strip_chr(deparse(x)))
    }
    if (is.environment(x)) {
      return("<environment>")
    }
    if (typeof(x) == "externalptr") {
      return("<externalptr>")
    }
    if (is.language(x)) {
      return(deparse(x))
    }
    if (is.list(x)) {
      at <- attributes(x)
      y <- lapply(unclass(x), clean)
      nm <- names(x)
      at$names <- NULL
      at$.internal.selfref <- NULL
      if (!length(at)) {
        return(list(list = y, names = nm))
      }
      return(list(list = y, names = nm, attributes = lapply(at, clean)))
    }
    at <- attributes(x)
    if (is.character(x)) {
      x <- strip_chr(unclass(x))
    }
    if (!is.null(at)) {
      attributes(x) <- NULL
      return(list(value = x, attributes = lapply(at, clean)))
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
    errored <- inherits(value, "golden_error")
    return(list(
      raw = value,
      errored = errored,
      error = if (errored) strip_chr(value$error) else NULL,
      printed = strip_chr(printed),
      conditions = lapply(conds, strip_chr)
    ))
  }
  reach_fail <- function(tag, msg) {
    cat("REACH_FAIL", paste0(tag, ":"), msg, "\n")
    quit(status = 1L)
  }
  items <- list()
  put <- function(tag, x) {
    if (!is.null(items[[tag]])) {
      stop("duplicate item ", tag)
    }
    items[[tag]] <<- x
    return(invisible(NULL))
  }

  # ---- The fixture registry -----------------------------------------------
  registry <- list()
  produced <- character()
  reg <- function(tag, expect) {
    if (!is.null(registry[[tag]])) {
      stop("duplicate fixture ", tag)
    }
    registry[[tag]] <<- expect
    return(invisible(tag))
  }
  # Check one call against the outcome its fixture MUST have. An error is
  # never reach.
  check <- function(fx, it, nonempty) {
    exp <- registry[[fx]]
    if (is.null(exp)) {
      stop("call on an unregistered fixture ", fx)
    }
    if (identical(exp, "ok")) {
      if (it$errored) {
        reach_fail(fx, paste("errored:", it$error))
      }
      if (!isTRUE(nonempty)) {
        reach_fail(fx, "returned an empty output")
      }
    } else if (!it$errored || !nzchar(it$error)) {
      reach_fail(fx, "did not stop")
    }
    produced <<- c(produced, fx)
    return(invisible(NULL))
  }
  # Run `fun()` with the named swereg bindings mocked, then restore them.
  with_mocks <- function(mock, fun) {
    if (length(mock)) {
      do.call(
        testthat::local_mocked_bindings,
        c(mock, list(.package = "swereg", .env = environment()))
      )
    }
    return(fun())
  }

  # ---- Workbook content ----------------------------------------------------
  style_fields <- function(s) {
    fl <- names(s$getRefClass()$fields())
    out <- lapply(fl, function(f) s$field(f))
    names(out) <- fl
    return(clean(out))
  }
  workbook_content <- function(wb) {
    path <- tempfile(fileext = ".xlsx")
    on.exit(unlink(path), add = TRUE)
    openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
    sheets <- openxlsx::getSheetNames(path)
    cells <- lapply(sheets, function(s) {
      return(tryCatch(
        clean(as.list(openxlsx::read.xlsx(
          path,
          sheet = s,
          colNames = FALSE,
          skipEmptyRows = FALSE,
          skipEmptyCols = FALSE
        ))),
        error = function(e) paste("read error:", conditionMessage(e))
      ))
    })
    names(cells) <- sheets
    merged <- lapply(wb$worksheets, function(w) w$mergeCells)
    frozen <- lapply(wb$worksheets, function(w) w$freezePane)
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
      frozen = clean(frozen),
      col_widths = clean(wb$colWidths),
      styles = styles
    ))
  }
  n_nonempty <- function(content) {
    v <- unlist(lapply(content$cells, function(z) z$list), use.names = FALSE)
    return(sum(!is.na(v) & nzchar(as.character(v))))
  }

  # ---- .write_overview_min_events ------------------------------------------
  ov_call <- function(
    tag,
    plan,
    records,
    subgroup_counts,
    mock = list(),
    expect = NULL
  ) {
    wb <- openxlsx::createWorkbook()
    it <- run(with_mocks(mock, function() {
      return(ns$.write_overview_min_events(wb, plan, records, subgroup_counts))
    }))
    content <- if (it$errored) NULL else workbook_content(wb)
    fx <- reg(tag, expect %||% (if (it$errored) "error" else "ok"))
    put(
      paste0(fx, "__out"),
      list(
        value = if (it$errored) NULL else clean(it$raw),
        error = it$error,
        printed = it$printed,
        conditions = it$conditions,
        workbook = content
      )
    )
    check(fx, it, !is.null(content) && n_nonempty(content) > 0L)
    return(invisible(it))
  }
  rec <- readRDS(rec_file)
  for (k in seq_along(rec$ov)) {
    a <- unserialize(rec$ov[[k]])
    mock <- list()
    if (!inherits(a$x, "error")) {
      mock$.overview_cuts <- local({
        v <- a$x
        function(plan, records, subgroup_counts = list()) v
      })
    }
    if (!inherits(a$nid, "error")) {
      mock$.tte_not_in_data <- local({
        v <- a$nid
        function(plan) v
      })
    }
    ov_call(
      sprintf("ov_rec_%03d", k),
      a$plan,
      a$records,
      a$subgroup_counts,
      mock
    )
  }
  # The unmocked inputs, on .xp_plan(). `records` and `subgroup_counts` come
  # from the plan as $export_tables() builds them.
  xp_records <- function(p) {
    return(ns$.acc_horizon_records(p, "pp", subgroups = TRUE))
  }
  # Change every per-protocol subgroup level record of every ETT with `fun`,
  # which takes the record and its level name.
  level_plan <- function(fun) {
    p <- .xp_plan("new")
    res <- p$results_ett
    for (eid in names(res)) {
      r <- res[[eid]]
      for (slot in grep("^hsub_.+_pp$", names(r), value = TRUE)) {
        if (is.list(r[[slot]])) {
          for (lv in names(r[[slot]])) {
            r[[slot]][[lv]] <- fun(r[[slot]][[lv]], lv)
          }
        }
      }
      res[[eid]] <- r
    }
    p$results_ett <- res
    return(p)
  }
  set_cut <- function(rec, cut, withheld) {
    rec$withheld <- withheld
    rec$max_passing_cut <- cut
    if (data.table::is.data.table(rec$by_year)) {
      by <- data.table::copy(rec$by_year)
      by$max_passing_cut <- cut
      by$reportable <- !withheld
      rec$by_year <- by
    }
    return(rec)
  }
  below_min_plan <- function() {
    return(level_plan(function(rec, lv) {
      if (identical(lv, "younger") || identical(lv, "low")) {
        return(set_cut(rec, 2, FALSE))
      }
      if (identical(lv, "older")) {
        return(set_cut(rec, NA_real_, TRUE))
      }
      return(rec)
    }))
  }
  all_withheld_plan <- function() {
    return(level_plan(function(rec, lv) set_cut(rec, NA_real_, TRUE)))
  }
  with_k <- function(k) {
    p <- .xp_plan("new")
    s <- p$spec
    s["min_expected_events_per_arm_per_year"] <- list(k)
    p$spec <- s
    return(p)
  }
  exempt_plan <- function() {
    p <- .xp_plan("new")
    s <- p$spec
    s$enrollments[[1L]]$minimum_events_rule_exempt <- TRUE
    p$spec <- s
    return(p)
  }
  empty_plan <- function() {
    p <- .xp_plan("new")
    p$ett <- p$ett[0L]
    return(p)
  }
  miss_lv <- ns$.SUBGROUP_MISSING_LEVEL
  missing_counts <- list(
    "01" = data.table::data.table(
      variable = "rd_age_band",
      level = c("younger", "older", miss_lv),
      n = c(10L, 12L, 3L)
    )
  )
  nid_mock <- function(outcomes, enrollments) {
    v <- list(outcomes = outcomes, enrollments = enrollments)
    return(list(.tte_not_in_data = function(plan) v))
  }
  syn_ov <- list(
    subgroups = list(function() .xp_plan("new"), list(), list()),
    no_subgroups = list(
      function() .xp_plan("new", subgroups = FALSE),
      list(),
      list()
    ),
    level_below_min = list(below_min_plan, list(), list()),
    all_levels_withheld = list(all_withheld_plan, list(), list()),
    missing_level = list(function() .xp_plan("new"), missing_counts, list()),
    missing_level_absent = list(
      function() .xp_plan("new"),
      missing_counts,
      nid_mock("Outcome A", "02")
    ),
    exempt = list(exempt_plan, list(), list()),
    rule_null = list(function() with_k(NULL), list(), list()),
    rule_0 = list(function() with_k(0), list(), list()),
    rule_5 = list(function() with_k(5), list(), list()),
    rule_7 = list(function() with_k(7), list(), list()),
    rule_25 = list(function() with_k(25), list(), list()),
    rule_7_below_min = list(
      function() {
        p <- below_min_plan()
        s <- p$spec
        s$min_expected_events_per_arm_per_year <- 7
        p$spec <- s
        return(p)
      },
      list(),
      list()
    ),
    empty_plan = list(empty_plan, list(), list()),
    legacy = list(function() .xp_plan("legacy"), list(), list())
  )
  for (n in names(syn_ov)) {
    z <- syn_ov[[n]]
    p <- z[[1L]]()
    ov_call(paste0("ov_syn_", n), p, xp_records(p), z[[2L]], z[[3L]], "ok")
  }
  # Mocked cuts: the grid shapes no .xp_plan() gives.
  cuts_mock <- function(
    x,
    nid = list(outcomes = character(0), enrollments = character(0))
  ) {
    return(list(
      .overview_cuts = function(plan, records, subgroup_counts = list()) x,
      .tte_not_in_data = function(plan) nid
    ))
  }
  one_year <- list(
    ids = c("01", "02"),
    names = c(`01` = "First", `02` = "Second"),
    outcomes = c("Death", "Stroke"),
    years = "1 year",
    cut = list(
      Death = matrix(c("20", "-"), 2L),
      Stroke = matrix(c("3", NA), 2L)
    ),
    yn = list(Death = matrix(c("Y", "-"), 2L), Stroke = matrix(c("Y", NA), 2L)),
    missing = c(FALSE, FALSE)
  )
  no_ett_rows <- list(
    ids = c("01", "", "02"),
    names = c(`01` = "First", "First | sex: male", `02` = "Second"),
    outcomes = "Death",
    years = c("1 year", "2 years", "3 years"),
    cut = list(
      Death = matrix(
        c("10", "5", NA, "10", "-", NA, NA, NA, NA),
        3L
      )
    ),
    yn = list(
      Death = matrix(
        c("Y", "Y", NA, "Y", "-", NA, NA, NA, NA),
        3L
      )
    ),
    missing = c(FALSE, TRUE, FALSE)
  )
  empty_grid <- list(
    ids = character(0),
    names = stats::setNames(character(0), character(0)),
    outcomes = character(0),
    years = character(0),
    cut = list(),
    yn = list(),
    missing = logical(0)
  )
  bare <- list(spec = list(min_expected_events_per_arm_per_year = 5))
  syn_mock <- list(
    one_year = list(bare, cuts_mock(one_year)),
    one_year_nid = list(
      bare,
      cuts_mock(one_year, list(outcomes = "Stroke", enrollments = "01"))
    ),
    no_ett_rows = list(list(spec = list()), cuts_mock(no_ett_rows)),
    no_ett_rows_10 = list(
      list(spec = list(min_expected_events_per_arm_per_year = 10)),
      cuts_mock(no_ett_rows)
    ),
    empty_grid = list(bare, cuts_mock(empty_grid))
  )
  for (n in names(syn_mock)) {
    z <- syn_mock[[n]]
    ov_call(paste0("ov_mock_", n), z[[1L]], list(), list(), z[[2L]], "ok")
  }

  # Reach of the sheet branches, read from the saved items.
  ov_items <- items[startsWith(names(items), "ov_")]
  ov_cells <- function(tag) {
    w <- items[[paste0(tag, "__out")]]$workbook
    v <- unlist(lapply(w$cells, function(c) c$list), use.names = FALSE)
    return(as.character(v[!is.na(v)]))
  }
  ov_fills <- function(tag) {
    w <- items[[paste0(tag, "__out")]]$workbook
    f <- unlist(lapply(w$styles, function(s) s$style$list$fill))
    return(unique(as.character(f)))
  }
  all_ov_cells <- unlist(lapply(sub("__out$", "", names(ov_items)), ov_cells))
  all_ov_fills <- unlist(lapply(sub("__out$", "", names(ov_items)), ov_fills))
  for (needle in c(
    "(no ETT)",
    "n/a",
    "\u226520",
    "none",
    "threshold 0",
    "threshold 7",
    "threshold 25",
    "(exempt)",
    "not set",
    "no threshold",
    "holds the person-trials with no value"
  )) {
    if (!any(grepl(needle, all_ov_cells, fixed = TRUE))) {
      reach_fail("ov_cells", paste("no cell holds", needle))
    }
  }
  for (fill in c(
    "F4B6B6",
    "F8CBAD",
    "FFE699",
    "D9EAD3",
    "A9D18E",
    "BFBFBF",
    "000000"
  )) {
    if (!any(grepl(fill, all_ov_fills, fixed = TRUE))) {
      reach_fail("ov_fills", paste("no style holds the fill", fill))
    }
  }
  # The subgroup fixtures write rows of their own: a level below the
  # minimum shows a cut below 5 or "-" in a subgroup row, and every level
  # withheld shows "-" in every subgroup row.
  sub_rows <- function(tag) {
    cl <- items[[paste0(tag, "__out")]]$workbook$cells[["Minimum events"]]$list
    i <- which(grepl(" | ", cl[[2L]], fixed = TRUE))
    return(unlist(lapply(cl[-(1:2)], function(col) col[i])))
  }
  r_sub <- sub_rows("ov_syn_subgroups")
  r_below <- sub_rows("ov_syn_level_below_min")
  r_all <- sub_rows("ov_syn_all_levels_withheld")
  r_all <- r_all[!is.na(r_all) & nzchar(r_all)]
  cat(
    "OV_REACH subgroup_cells",
    length(r_sub),
    "below_min",
    sum(r_below %in% c("-", "2")),
    "all_withheld",
    length(r_all),
    "dash",
    sum(r_all == "-"),
    "\n"
  )
  if (!any(r_below %in% "2") || !any(r_below %in% "-")) {
    reach_fail("ov_syn_level_below_min", "no subgroup cell reads 2 and -")
  }
  if (!length(r_all) || !all(r_all == "-")) {
    reach_fail("ov_syn_all_levels_withheld", "a subgroup cell is not -")
  }
  if (identical(r_sub, r_below)) {
    reach_fail("ov_syn_level_below_min", "same subgroup cells as subgroups")
  }
  for (tag in c("ov_syn_empty_plan", "ov_mock_empty_grid")) {
    sn <- items[[paste0(tag, "__out")]]$workbook$sheet_names
    if (!identical(sn, "Minimum events")) {
      reach_fail(tag, "an empty plan wrote a sheet other than Minimum events")
    }
  }
  for (tag in c("ov_syn_rule_0", "ov_syn_rule_null")) {
    sn <- items[[paste0(tag, "__out")]]$workbook$sheet_names
    if (!identical(sn, c("Minimum events", "Longest reportable"))) {
      reach_fail(tag, "did not write both sheets")
    }
  }

  # ---- .swereg_table1 ------------------------------------------------------
  t1_call <- function(tag, args, expect = NULL) {
    it <- run(do.call(ns$.swereg_table1, args))
    fx <- reg(tag, expect %||% (if (it$errored) "error" else "ok"))
    put(
      paste0(fx, "__out"),
      list(
        value = if (it$errored) NULL else clean(it$raw),
        error = it$error,
        printed = it$printed,
        conditions = it$conditions
      )
    )
    check(fx, it, !it$errored && nrow(it$raw) > 0L)
    return(invisible(it))
  }
  for (k in seq_along(rec$t1)) {
    t1_call(sprintf("t1_rec_%03d", k), unserialize(rec$t1[[k]]))
  }
  set.seed(20261202L)
  n <- 60L
  d <- data.frame(
    arm = rep(c(FALSE, TRUE), each = n / 2L),
    age = round(stats::rnorm(n, 50, 10), 1),
    age_na = replace(round(stats::rnorm(n, 50, 10)), c(3L, 40L, 41L), NA),
    when = as.Date("2020-01-01") + sample(0:900, n, replace = TRUE),
    stamp = as.POSIXct("2020-01-01", tz = "UTC") + sample(0:1e7, n),
    sex = factor(sample(c("f", "m"), n, replace = TRUE), levels = c("f", "m")),
    region = sample(c("north", "south", "west"), n, replace = TRUE),
    region_na = replace(
      sample(c("north", "south"), n, replace = TRUE),
      c(1L, 2L, 50L),
      NA
    ),
    smoker = sample(c(TRUE, FALSE, NA), n, replace = TRUE),
    rare = factor(rep("a", n), levels = c("a", "b", "c")),
    never = rep(NA_character_, n),
    single = c(1, rep(NA, n / 2L - 1L), stats::rnorm(n / 2L)),
    all_na_arm = c(rep(NA_real_, n / 2L), stats::rnorm(n / 2L)),
    big = sample(1e5:2e5, n),
    w = round(stats::runif(n, 0.2, 3), 3),
    w_zero = replace(round(stats::runif(n, 0.2, 3), 3), c(5L, 35L), c(0, NA)),
    tie_w = rep(0.7, n),
    arm01 = rep(0:1, each = n / 2L),
    arm_chr = rep(c("ctrl", "trt"), each = n / 2L),
    arm_fct = factor(
      rep(c("trt", "ctrl"), each = n / 2L),
      levels = c("trt", "ctrl")
    ),
    arm_na = replace(rep(c(FALSE, TRUE), each = n / 2L), c(7L, 52L), NA),
    one = rep("x", n),
    three = rep(c("a", "b", "c"), length.out = n),
    stringsAsFactors = FALSE
  )
  dt <- data.table::as.data.table(d)
  all_vars <- c(
    "age",
    "age_na",
    "when",
    "stamp",
    "sex",
    "region",
    "region_na",
    "smoker",
    "rare",
    "never",
    "single",
    "all_na_arm",
    "big"
  )
  ta <- function(...) {
    a <- list(data = dt, vars = all_vars, strata = "arm")
    extra <- list(...)
    a[names(extra)] <- extra
    return(a)
  }
  syn_t1 <- list(
    all_unweighted = list(ta(), "ok"),
    all_weighted = list(ta(weights = "w"), "ok"),
    weights_zero_na = list(ta(weights = "w_zero"), "ok"),
    tie_weights = list(ta(weights = "tie_w", vars = c("age", "big")), "ok"),
    data_frame_input = list(ta(data = d), "ok"),
    show_always = list(ta(show_missing = "always"), "ok"),
    show_none = list(ta(show_missing = "none"), "ok"),
    show_true = list(ta(show_missing = TRUE), "ok"),
    show_false = list(ta(show_missing = FALSE), "ok"),
    show_none_weighted = list(
      ta(show_missing = "none", weights = "w_zero"),
      "ok"
    ),
    no_smd = list(ta(include_smd = FALSE), "ok"),
    no_smd_weighted = list(ta(include_smd = FALSE, weights = "w"), "ok"),
    digits = list(ta(digits_num = 0L, digits_pct = 3L), "ok"),
    digits_wide = list(
      ta(digits_num = 4L, digits_pct = 0L, weights = "w"),
      "ok"
    ),
    arm_labels = list(
      ta(arm_labels = c(comparator = "Control", intervention = "Treated")),
      "ok"
    ),
    arm_labels_partial = list(ta(arm_labels = c(comparator = "Control")), "ok"),
    strata_01 = list(ta(strata = "arm01"), "ok"),
    strata_chr = list(ta(strata = "arm_chr"), "ok"),
    strata_fct = list(ta(strata = "arm_fct"), "ok"),
    strata_na = list(ta(strata = "arm_na", weights = "w_zero"), "ok"),
    empty_vars = list(ta(vars = character(0)), "ok"),
    single_stratum = list(ta(strata = "one"), "error"),
    three_strata = list(ta(strata = "three"), "error"),
    missing_strata = list(ta(strata = "nope"), "error"),
    missing_vars = list(ta(vars = c("age", "nope1", "nope2")), "error"),
    missing_weights = list(ta(weights = "nope"), "error"),
    bad_show_missing = list(ta(show_missing = "sometimes"), "error")
  )
  for (nm in names(syn_t1)) {
    t1_call(paste0("t1_syn_", nm), syn_t1[[nm]][[1L]], syn_t1[[nm]][[2L]])
  }
  # Reach of the Table 1 branches, read from the saved items.
  t1_col <- function(tag, col) {
    v <- items[[paste0(tag, "__out")]]$value
    if (is.null(v)) {
      return(character(0))
    }
    k <- match(col, v$names)
    if (is.na(k)) {
      return(character(0))
    }
    return(as.character(unlist(v$list[[k]])))
  }
  lv_all <- t1_col("t1_syn_all_unweighted", "Level")
  smd_w <- t1_col("t1_syn_all_weighted", "SMD")
  smd_u <- t1_col("t1_syn_all_unweighted", "SMD")
  ov_w <- t1_col("t1_syn_all_weighted", "Overall")
  ov_u <- t1_col("t1_syn_all_unweighted", "Overall")
  for (needle in c(
    "Median (Q1, Q3)",
    "Range (min, max)",
    "Missing",
    "(no observed levels)"
  )) {
    if (!needle %in% lv_all) {
      reach_fail("t1_levels", paste("no Level cell reads", needle))
    }
  }
  if (any(t1_col("t1_syn_show_none", "Level") == "Missing")) {
    reach_fail("t1_syn_show_none", "a Missing row under show_missing none")
  }
  if (
    sum(nzchar(smd_w)) < 5L ||
      sum(nzchar(smd_u)) < 5L ||
      identical(smd_w, smd_u)
  ) {
    reach_fail("t1_smd", "the weighted and unweighted SMD are not both shown")
  }
  if (!any(grepl("^[0-9.]+%$", ov_w)) || !any(grepl("^[0-9,]+ \\(", ov_u))) {
    reach_fail("t1_pct", "no weighted share or unweighted count cell")
  }
  t1_err <- unlist(lapply(
    items[startsWith(names(items), "t1_")],
    function(z) z$error
  ))
  for (needle in c(
    "strata must have exactly two non-missing levels; found: x",
    "strata must have exactly two non-missing levels; found: a, b, c",
    "strata column 'nope' not found in data",
    "Variables not found in data: nope1, nope2",
    "weight column 'nope' not found in data",
    "'arg' should be one of"
  )) {
    if (!any(grepl(needle, t1_err, fixed = TRUE))) {
      reach_fail("t1_errors", paste("no item holds", needle))
    }
  }
  cat(
    "T1_REACH levels",
    length(lv_all),
    "smd_weighted",
    sum(nzchar(smd_w)),
    "smd_unweighted",
    sum(nzchar(smd_u)),
    "errors",
    length(t1_err),
    "\n"
  )
  n_by <- table(unlist(registry))
  cat("ERROR_FIXTURES", names(registry)[unlist(registry) == "error"], "\n")
  cat("OUTCOMES", paste(names(n_by), n_by, collapse = " "), "\n")

  # ---- The structural assertion: every fixture produced its items --------
  if (!setequal(unique(produced), names(registry))) {
    reach_fail(
      "fixture_coverage",
      paste(
        "fixtures without an item:",
        paste(setdiff(names(registry), produced), collapse = ", ")
      )
    )
  }
  cat("FIXTURE_COVERAGE_OK", length(registry), "\n")

  # ---- Content check, then save -------------------------------------------
  for (nm in names(items)) {
    it <- list(items[[nm]])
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
        nm,
        " holds an environment, a pointer, a function or a formula"
      )
    }
  }
  qs2::qs_save(list(items = items, registry = registry), out_file)
}

# ---- Three processes, then the verdict ------------------------------------
tmp <- tempfile("cc36_golden_p7_")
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

script <- function(fn_name, fn, call) {
  path <- file.path(tmp, paste0(fn_name, ".R"))
  writeLines(
    c(
      paste(fn_name, "<-", paste(deparse(fn), collapse = "\n")),
      "a <- commandArgs(TRUE)",
      call
    ),
    path
  )
  return(path)
}
rec_r <- script("recorder", recorder, "recorder(a[1], a[2], a[3])")
drv_r <- script("driver", driver, "driver(a[1], a[2], a[3], a[4])")
rscript <- file.path(R.home("bin"), "Rscript")
# Every process reads the test files of the current tree, so the fixtures are
# the same and only the package code differs. The recorder runs the baseline
# package.
test_root <- file.path(current, "tests", "testthat")
rec_file <- file.path(tmp, "recorded.rds")
st <- system2(
  rscript,
  c(
    shQuote(rec_r),
    shQuote(base_root),
    shQuote(test_root),
    shQuote(rec_file)
  )
)
if (st != 0L || !file.exists(rec_file)) {
  cat("RECORDER_FAILED\n")
  quit(status = 1L)
}
out <- c(base = file.path(tmp, "base.qs2"), now = file.path(tmp, "now.qs2"))
roots <- c(base = base_root, now = current)
for (k in names(out)) {
  st <- system2(
    rscript,
    c(
      shQuote(drv_r),
      shQuote(roots[[k]]),
      shQuote(test_root),
      shQuote(rec_file),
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
unlink(tmp, recursive = TRUE)
if (!identical(b$registry, n$registry)) {
  cat("GOLDEN_DIFFERS:\n  registry\n")
  quit(status = 1L)
}
b <- b$items
n <- n$items
all_names <- union(names(b), names(n))
diff <- all_names[
  !vapply(all_names, function(k) identical(b[[k]], n[[k]]), logical(1))
]
# The first differing path inside an item, to name what changed.
first_diff <- function(x, y, path = "") {
  if (identical(x, y)) {
    return(NULL)
  }
  if (is.list(x) && is.list(y) && length(x) == length(y)) {
    for (i in seq_along(x)) {
      nm <- names(x)[i]
      d <- first_diff(
        x[[i]],
        y[[i]],
        paste0(path, "/", if (is.null(nm) || !nzchar(nm)) i else nm)
      )
      if (!is.null(d)) {
        return(d)
      }
    }
  }
  return(path)
}
if (length(diff)) {
  cat("GOLDEN_DIFFERS:", diff, sep = "\n  ")
  cat("\n")
  for (k in diff) {
    cat("FIRST_DIFF", k, first_diff(b[[k]], n[[k]]), "\n")
  }
  quit(status = 1L)
}
pre <- sub("^(ov_rec|ov_syn|ov_mock|t1_rec|t1_syn)_.*$", "\\1", all_names)
cat("ITEMS", paste(names(table(pre)), table(pre), collapse = " "), "\n")
cat("GOLDEN_SAME", length(all_names), "\n")
