# Usage: Rscript dev/cc36_golden_q5.R [<current tree>]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 5 of swereg #36 plan 2 splits .minimum_events_wide() and
# .write_results_single() into helpers. This script compares the outputs of
# baseline commit 62f2ba89 with the outputs of the current tree. Each tree runs
# the same driver in its own Rscript process.
#
# The recorded inputs. A recorder process runs the 8 test files of the phase
# list on a probe copy of the baseline tree, which holds the baseline tests.
# The probe copy adds one statement at the start of each target, of every batch
# target that the test files dispatch and of .batch_target(). The probe saves
# the arguments of every call of a target at its start: the non-function fields
# of the plan, and the whole workbook. It also saves whether the call returned
# or stopped, the value, and the workbook at the end of the call. An input that
# the probe cannot record stops the script. A failed, errored or skipped test
# stops the script. The total of passed expectations MUST be 1226, the count of
# the same files on a clean copy of the baseline. Both drivers replay the same
# saved inputs, one entry per call. A replay MUST give the outcome that the call
# had in the tests. In the baseline driver it MUST also give the value and the
# workbook that the call gave in the tests. The line CALLS_PER_FILE counts the
# calls of each test file.
#
# Worker processes. A process that is not the recorder appends a line to a log
# at each call of a target or of a batch target. The script stops if a target
# ran there. It stops if the test files dispatch another batch target than the
# ones the probe knows. It stops too if one of those left no line in the log,
# because then the probe did not reach the workers. The measured result is in
# the lines BATCH_TARGETS and WORKER_CALLS.
#
# The synthetic inputs. At least one fixture per branch that the tests reach.
# The plan of a fixture is a list that holds `ett`, `spec` and, for
# .write_results_single(), a get_estimates() that returns a hand-made table. The
# recorder builds the empty workbook once, because a workbook holds the clock.
# Each fixture is registered with the outcome it MUST have, "ok" or "error". An
# "ok" fixture checks the value or the cells of its branch. An "error" fixture
# names its message.
#
# The recorded content.
#   - Every call: its value with every attribute, its visibility, every printed
#     line, and the class and text of every condition.
#   - .minimum_events_wide(): the plan and the records after the call.
#   - .write_results_single(): every field of the workbook after the call, at
#     every depth. The fields hold each cell, style, merge and width, the
#     frozen pane, and the sheet names and their order.
#   - The formals of the two targets.
#
# No value is masked. The driver drops the .internal.selfref pointer of a
# data.table, as rule 4 of the contract requires, and nothing else of a recorded
# value. A workbook is a reference object, and its fields are recorded by
# content. Its methods are not fields.
#
# Both drivers run with the JIT compiler off, so that the class of a
# missing-argument error does not depend on the size of a function.
#
# The verdict is FIXTURE_COVERAGE_OK <n fixtures>, then GOLDEN_SAME <n items>
# and exit 0. A fixture that misses its outcome prints REACH_FAIL and exits 1.
# A differing item prints its name and exits 1.

args <- commandArgs(TRUE)
repo <- normalizePath(getwd())
current <- normalizePath(if (length(args) >= 1L) args[1] else repo)

# ---- The recorder: the inputs of the phase test files ---------------------
recorder <- function(pkg_root, out_file, log_file, batch_targets) {
  test_root <- file.path(pkg_root, "tests", "testthat")
  batch_targets <- strsplit(batch_targets, ",", fixed = TRUE)[[1L]]
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  setwd(pkg_root)
  rec <- new.env()
  rec$calls <- list()
  rec$after <- list()
  rec$skipped <- character()
  rec$n_missed <- 0L
  fields_of <- function(self) {
    nm <- sort(ls(self, all.names = TRUE))
    nm <- nm[!vapply(nm, function(n) bindingIsActive(n, self), TRUE)]
    nm <- setdiff(nm, ".__enclos_env__")
    nm <- nm[!vapply(nm, function(n) is.function(get(n, envir = self)), TRUE)]
    return(stats::setNames(lapply(nm, function(n) get(n, envir = self)), nm))
  }
  keep <- function(what, expr) {
    return(tryCatch(
      serialize(expr, NULL),
      error = function(e) {
        rec$skipped <- c(rec$skipped, paste(what, conditionMessage(e)))
        return(raw())
      }
    ))
  }
  assign(
    ".cc36_rec",
    function(kind, fm, env) {
      id <- length(rec$calls) + 1L
      do.call(
        on.exit,
        list(
          bquote(.cc36_done(
            .(id),
            .(kind),
            returnValue("cc36-abnormal"),
            environment()
          )),
          TRUE
        ),
        envir = env
      )
      rec$calls[[id]] <- keep(kind, {
        a <- list()
        for (nm in fm) {
          if (!eval(call("missing", as.name(nm)), env)) {
            a[nm] <- list(get(nm, envir = env))
          }
        }
        r6 <- inherits(a$plan, "R6")
        if (!r6 && !is.list(a$plan)) {
          stop("a plan that is neither an R6 object nor a list")
        }
        if (r6) {
          a$plan <- fields_of(a$plan)
        }
        list(kind = kind, args = a, r6 = r6)
      })
      rec$after[[id]] <- raw()
      return(invisible(NULL))
    },
    envir = globalenv()
  )
  assign(
    ".cc36_done",
    function(id, kind, value, env) {
      ok <- !identical(value, "cc36-abnormal")
      rec$after[[id]] <- keep(paste(kind, "after"), {
        list(
          ok = ok,
          value = if (ok) value,
          wb = if (identical(kind, "single")) get("wb", envir = env)
        )
      })
      return(invisible(NULL))
    },
    envir = globalenv()
  )
  files <- paste0(
    "test-",
    c(
      "horizon-sheet",
      "feasibility-overview",
      "s3-feasibility",
      "export_tables_accessor_parity",
      "forest_rd_column",
      "results_real_numbers",
      "irr_conf_level_labels",
      "tte_mde"
    ),
    ".R"
  )
  Sys.setenv(NOT_CRAN = "true")
  total <- c(failed = 0L, errored = 0L, skipped = 0L, passed = 0L)
  for (f in files) {
    n0 <- length(rec$calls)
    res <- NULL
    utils::capture.output(
      res <- as.data.frame(suppressWarnings(suppressMessages(
        testthat::test_file(file.path(test_root, f), reporter = "silent")
      )))
    )
    new <- rec$calls[seq_along(rec$calls) > n0 & lengths(rec$calls) > 0L]
    kinds <- vapply(new, function(r) unserialize(r)$kind, "")
    cat(
      "CALLS_PER_FILE",
      f,
      "wide",
      sum(kinds == "wide"),
      "single",
      sum(kinds == "single"),
      "\n"
    )
    n <- c(
      failed = sum(res$failed),
      errored = sum(res$error),
      skipped = sum(res$skipped),
      passed = sum(res$passed)
    )
    total <- total + n
    cat("TESTS", f, paste(names(n), n), "\n")
    if (nrow(res) == 0L || sum(n[c("failed", "errored", "skipped")]) > 0L) {
      cat("RECORDER_TESTS_NOT_CLEAN", f, "\n")
      quit(status = 1L)
    }
  }
  cat("TESTS_TOTAL", paste(names(total), total), "\n")
  if (total[["passed"]] != 1226L) {
    cat("RECORDER_TESTS_TOTAL_WRONG", total[["passed"]], "expected 1226\n")
    quit(status = 1L)
  }
  # The batch targets that the test files dispatch, then the calls in other
  # processes.
  log <- if (file.exists(log_file)) readLines(log_file) else character()
  used <- grep("^[0-9]+ target ", log, value = TRUE)
  used <- sort(unique(sub("^[0-9]+ target ", "", used)))
  cat("BATCH_TARGETS", used, "\n")
  if (!identical(used, sort(batch_targets))) {
    cat("BATCH_TARGETS_NOT_PROBED\n")
    quit(status = 1L)
  }
  log <- log[sub(" .*$", "", log) != as.character(Sys.getpid())]
  kind <- sub("^[0-9]+ ", "", log)
  kinds <- c("wide", "single", batch_targets)
  n <- vapply(kinds, function(k) sum(kind == k), 1L)
  cat("WORKER_CALLS", paste(kinds, n), "\n")
  if (any(n[1:2] > 0L)) {
    cat("WORKER_CALLED_A_TARGET\n")
    quit(status = 1L)
  }
  if (any(n[-(1:2)] == 0L)) {
    cat("WORKER_PROBE_NOT_REACHED\n")
    quit(status = 1L)
  }
  if (length(rec$skipped)) {
    cat("RECORD_SKIPPED", unique(rec$skipped), sep = "\n  ")
    quit(status = 1L)
  }
  # The empty workbook of the synthetic fixtures, built once.
  blank <- serialize(openxlsx::createWorkbook(), NULL)
  # One entry per call. No duplicate is removed.
  out <- Map(function(r, z) list(call = r, after = z), rec$calls, rec$after)
  cat("RECORDED_CALLS", length(out), "\n")
  saveRDS(list(calls = out, blank = blank), out_file)
}

# ---- The driver ------------------------------------------------------------
driver <- function(pkg_root, rec_file, out_file, tree) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  loadNamespace("openxlsx")
  ns <- asNamespace("swereg")
  data.table::setDTthreads(2L)
  # The class of a missing-argument error depends on whether the JIT compiled
  # the function. The JIT compiles a function after some calls, by its size.
  compiler::enableJIT(0L)
  # Content only. A reference object becomes its fields, and another
  # environment the content of its non-function, non-active bindings. A
  # function becomes its text.
  clean <- function(x, seen = list()) {
    if (is.function(x) || is.language(x)) {
      return(list(text = deparse(x)))
    }
    if (is.environment(x)) {
      if (any(vapply(seen, identical, TRUE, x))) {
        return(list(env = "seen"))
      }
      ref <- methods::is(x, "envRefClass")
      nm <- if (ref) {
        sort(names(x$getRefClass()$fields()))
      } else {
        sort(ls(x, all.names = TRUE))
      }
      if (!ref) {
        nm <- nm[!vapply(nm, function(n) bindingIsActive(n, x), TRUE)]
        nm <- setdiff(nm, ".__enclos_env__")
        nm <- nm[!vapply(nm, function(n) is.function(get(n, envir = x)), TRUE)]
      }
      v <- lapply(nm, function(n) clean(get(n, envir = x), c(seen, list(x))))
      names(v) <- nm
      return(list(env = as.character(class(x)), bindings = v))
    }
    if (typeof(x) == "externalptr") {
      stop("an external pointer in a recorded value")
    }
    at <- attributes(x)
    at$.internal.selfref <- NULL
    if (is.list(x)) {
      y <- lapply(seq_along(x), function(i) clean(.subset2(x, i), seen))
      return(list(list = y, attributes = lapply(at, clean, seen = seen)))
    }
    if (!is.null(at)) {
      attributes(x) <- NULL
      return(list(value = x, attributes = lapply(at, clean, seen = seen)))
    }
    return(x)
  }

  # One call: its value and visibility, every printed line, and the class and
  # text of every condition.
  run <- function(expr) {
    conds <- list()
    note <- function(cnd) {
      conds[[length(conds) + 1L]] <<- list(
        class = class(cnd),
        text = conditionMessage(cnd)
      )
      return(invisible(NULL))
    }
    out <- NULL
    printed <- utils::capture.output(
      out <- withCallingHandlers(
        tryCatch(withVisible(expr), error = function(e) {
          note(e)
          return(NULL)
        }),
        warning = function(w) {
          note(w)
          invokeRestart("muffleWarning")
        },
        message = function(m) {
          note(m)
          invokeRestart("muffleMessage")
        }
      )
    )
    errored <- is.null(out)
    return(list(
      value = out$value,
      visible = out$visible,
      errored = errored,
      error = if (errored) conds[[length(conds)]]$text else NULL,
      printed = printed,
      conditions = conds
    ))
  }
  reach_fail <- function(tag, msg) {
    cat("REACH_FAIL", paste0(tag, ":"), msg, "\n")
    quit(status = 1L)
  }
  items <- list()
  registry <- list()
  produced <- character()
  put <- function(tag, expect, it, extra, must = NULL, must_not = NULL) {
    if (!is.null(items[[tag]])) {
      stop("duplicate fixture ", tag)
    }
    registry[[tag]] <<- expect
    items[[tag]] <<- c(
      it[c("visible", "errored", "printed", "conditions")],
      extra
    )
    if (it$errored != identical(expect, "error")) {
      reach_fail(tag, paste("expected", expect, "got", it$error %||% "ok"))
    }
    text <- if (it$errored) {
      it$error
    } else {
      c(it$printed, vapply(it$conditions, function(x) x$text, ""))
    }
    for (m in must) {
      if (!any(grepl(m, text, fixed = TRUE))) {
        reach_fail(tag, paste("no line with:", m))
      }
    }
    for (m in must_not) {
      if (any(grepl(m, text, fixed = TRUE))) {
        reach_fail(tag, paste("a line with:", m))
      }
    }
    produced <<- c(produced, tag)
    return(invisible(NULL))
  }

  # unserialize() does not keep the allocated column slots.
  realloc <- function(x) {
    if (data.table::is.data.table(x)) {
      return(data.table::setalloccol(x))
    }
    if (is.list(x) && !is.data.frame(x)) {
      for (i in seq_along(x)) {
        if (!is.null(x[[i]])) {
          x[[i]] <- realloc(x[[i]])
        }
      }
    }
    return(x)
  }
  rec <- readRDS(rec_file)
  blank <- rec$blank
  rec <- rec$calls
  # A plan that holds the fields `f`.
  plan_of <- function(f) {
    p <- ns$TTEPlan$new(
      project_prefix = "q5",
      skeleton_files = "skel.qs2",
      global_max_isoyearweek = "2020-52"
    )
    for (nm in names(f)) {
      assign(nm, f[[nm]], envir = p)
    }
    return(p)
  }

  # ---- The recorded calls --------------------------------------------------
  for (k in seq_along(rec)) {
    r <- unserialize(rec[[k]]$call)
    z <- unserialize(rec[[k]]$after)
    expect <- if (z$ok) "ok" else "error"
    tag <- sprintf("%s_rec_%04d", r$kind, k)
    a <- r$args
    a$plan <- realloc(a$plan)
    if (r$r6) {
      a$plan <- plan_of(a$plan)
    }
    if (identical(r$kind, "wide")) {
      a$records <- realloc(a$records)
      it <- run(do.call(ns$.minimum_events_wide, a, quote = TRUE))
      put(
        tag,
        expect,
        it,
        list(
          value = clean(it$value),
          ett = clean(a$plan$ett),
          spec = clean(a$plan$spec),
          records = clean(a$records)
        )
      )
    } else {
      it <- run(do.call(ns$.write_results_single, a, quote = TRUE))
      book <- clean(a$wb)
      put(tag, expect, it, list(value = clean(it$value), workbook = book))
      if (tree == "base" && !identical(book, clean(z$wb))) {
        reach_fail(tag, "the workbook is not the workbook of the tests")
      }
    }
    if (
      tree == "base" && z$ok && !identical(clean(it$value), clean(z$value))
    ) {
      reach_fail(tag, "the value is not the value of the tests")
    }
  }

  # ---- The synthetic inputs of .minimum_events_wide() ----------------------
  # One row per ETT. `fu` holds the follow-ups in weeks.
  ett_of <- function(fu, eid = "01", outcome = "Death", ...) {
    return(data.table::data.table(
      enrollment_id = eid,
      ett_id = sprintf("E%d", seq_along(fu)),
      outcome_name = outcome,
      follow_up = fu,
      ...
    ))
  }
  enr <- function(id, name = NULL, exempt = NULL, arms = NULL) {
    return(list(
      id = id,
      name = name,
      minimum_events_rule_exempt = exempt,
      treatment = list(arms = arms)
    ))
  }
  fu_of <- function(weeks, label, only = NULL) {
    return(list(weeks = weeks, label = label, only_enrollments = only))
  }
  by_year <- function(pass, cut) {
    return(data.table::data.table(
      year = seq_along(pass),
      reportable = pass,
      max_passing_cut = cut
    ))
  }
  hr <- function(withheld = FALSE, cut = 5, pass = TRUE, cuts = 5) {
    return(list(
      withheld = withheld,
      max_passing_cut = cut,
      by_year = by_year(pass, cuts)
    ))
  }
  wide <- function(
    tag,
    expect,
    ett,
    records = list(),
    spec = NULL,
    must = NULL,
    check = NULL,
    a = list(plan = list(ett = ett, spec = spec), records = records)
  ) {
    tag <- paste0("wide_syn_", tag)
    it <- run(do.call(ns$.minimum_events_wide, a, quote = TRUE))
    put(tag, expect, it, list(value = clean(it$value), input = clean(a)), must)
    if (is.null(check) != (expect == "error")) {
      stop("fixture ", tag, " names no check")
    }
    if (!is.null(check) && !isTRUE(check(it$value))) {
      reach_fail(tag, "the value does not show the branch")
    }
    return(invisible(NULL))
  }
  no_label <- function(v) identical(names(v$yn)[4L], "1 year")
  wide("no_rows", "ok", ett_of(numeric(0)), check = function(v) {
    return(
      nrow(v$yn) == 0L &&
        ncol(v$yn) == 3L &&
        !v$any_exempt &&
        is.na(v$feasibility_weeks)
    )
  })
  wide("ett_null", "error", NULL, must = "invalid 'times' argument")
  wide("under_one_year", "ok", ett_of(26), list(E1 = hr()), check = function(v) {
    return(nrow(v$yn) == 1L && ncol(v$yn) == 3L)
  })
  wide("own_pass", "ok", ett_of(52), list(E1 = hr()), check = function(v) {
    return(v$yn[1L, 4L] == "Y" && v$cut[1L, 4L] == "5" && no_label(v))
  })
  wide("own_withheld", "ok", ett_of(52), list(E1 = hr(TRUE, NA_real_)), check = function(v) {
    return(v$yn[1L, 4L] == "-" && v$cut[1L, 4L] == "-" && v$withheld[1L, 1L])
  })
  wide("own_withheld_na", "ok", ett_of(52), list(E1 = hr(NA)), check = function(v) {
    return(v$yn[1L, 4L] == "Y")
  })
  wide("fractional_cut", "ok", ett_of(52), list(E1 = hr(cut = 0.5)), check = function(v) {
    return(v$cut[1L, 4L] == "0.5")
  })
  wide(
    "longer",
    "ok",
    ett_of(c(208, 130)),
    list(
      E1 = hr(TRUE, NA, c(TRUE, TRUE, TRUE, FALSE), c(9, 9, 9, NA)),
      E2 = hr(TRUE, NA, c(TRUE, FALSE, FALSE), c(2, NA, NA))
    ),
    check = function(v) {
      return(
        v$any_longer &&
          identical(unname(unlist(v$yn[1L, 4:7])), c("Y", "-", "Y", "-")) &&
          identical(unname(unlist(v$cut[1L, 4:7])), c("2", "-", "9", "-"))
      )
    }
  )
  wide(
    "longer_na_verdict",
    "ok",
    ett_of(104),
    list(E1 = hr(pass = c(NA, TRUE), cuts = c(3, 3))),
    check = function(v) v$yn[1L, 4L] == "-" && v$yn[1L, 5L] == "Y"
  )
  wide(
    "longer_no_year_row",
    "error",
    ett_of(104),
    list(E1 = hr(pass = logical(0), cuts = numeric(0))),
    must = "argument is of length zero"
  )
  wide(
    "own_cut_null",
    "error",
    ett_of(52),
    list(E1 = list(withheld = FALSE, max_passing_cut = NULL, by_year = by_year(TRUE, 1))),
    must = "argument is of length zero"
  )
  wide(
    "own_cut_two_values",
    "error",
    ett_of(52),
    list(E1 = hr(cut = c(1, 2))),
    must = "the condition has length > 1"
  )
  wide("record_absent", "ok", ett_of(c(52, 104)), list(E2 = hr()), check = function(v) {
    return(is.na(v$yn[1L, 4L]) && v$yn[1L, 5L] == "Y" && is.na(v$withheld[1L, 1L]))
  })
  wide("longer_record_absent", "ok", ett_of(104), list(), check = function(v) {
    return(is.na(v$yn[1L, 4L]) && is.na(v$yn[1L, 5L]) && !v$any_longer)
  })
  wide(
    "no_longer_etts",
    "ok",
    ett_of(c(52, 156), outcome = c("Death", "Stroke")),
    list(E1 = hr(), E2 = hr(pass = c(TRUE, TRUE, FALSE), cuts = c(1, 1, NA))),
    check = function(v) {
      return(
        is.na(v$yn[1L, 5L]) &&
          is.na(v$yn[1L, 6L]) &&
          v$yn[2L, 4L] == "Y" &&
          identical(v$yn$Outcome, c("Death", "Stroke"))
      )
    }
  )
  wide(
    "no_max_passing_cut",
    "error",
    ett_of(52),
    list(E1 = list(withheld = TRUE)),
    must = "the record of ETT E1 holds no max_passing_cut. It was stored before swereg 27.3.0."
  )
  wide(
    "no_by_year",
    "error",
    ett_of(c(52, 104)),
    list(E1 = hr(), E2 = list(withheld = TRUE, max_passing_cut = 1)),
    must = "the record of ETT E2 holds no decision for each follow-up year."
  )
  wide(
    "by_year_from_windows",
    "ok",
    ett_of(104),
    list(
      E1 = list(
        withheld = TRUE,
        max_passing_cut = NA_real_,
        windows = data.frame(
          window_lo = c(0, 0, 52, 52),
          window_hi = c(52, 52, 104, 104),
          arm = c("a", "b", "a", "b"),
          events_expected = c(6, 7, 1, 2),
          pass = c(TRUE, TRUE, FALSE, TRUE)
        )
      )
    ),
    check = function(v) {
      return(
        identical(unname(unlist(v$yn[1L, 4:5])), c("Y", "-")) && v$any_longer
      )
    }
  )
  wide(
    "shared_follow_up",
    "error",
    ett_of(c(52, 52, 104)),
    list(E1 = hr(), E2 = hr(), E3 = hr()),
    must = "2 ETTs (E1, E2) share enrollment 01, outcome 'Death' and follow-up 52 weeks"
  )
  grid <- ett_of(
    c(52, 52, 52, 104),
    eid = c("02", "01", "01", "03"),
    outcome = c("Death", "Death", "Stroke", "Death")
  )
  grid_rec <- list(E1 = hr(), E2 = hr(TRUE, NA), E3 = hr(cut = 20), E4 = hr(pass = c(TRUE, TRUE), cuts = 3))
  wide(
    "spec_order_and_exempt",
    "ok",
    grid,
    grid_rec,
    list(
      enrollments = list(
        enr("01", "First", TRUE),
        enr("02", "Second", FALSE),
        enr("99", "Unused", TRUE)
      ),
      follow_up = list(fu_of(52, "One year"))
    ),
    check = function(v) {
      return(
        identical(
          v$yn$Comparison,
          rep(c("First (exempt)", "Second", "03"), 2L)
        ) &&
          identical(v$yn$Outcome, c("Death", NA, NA, "Stroke", NA, NA)) &&
          identical(v$yn[["#"]], rep(1:3, 2L)) &&
          identical(names(v$yn)[4:5], c("One year", "2 years")) &&
          v$any_exempt
      )
    }
  )
  wide("spec_null", "ok", grid, grid_rec, check = function(v) {
    return(identical(v$yn$Comparison[1:3], c("02", "01", "03")) && !v$any_exempt)
  })
  wide(
    "exempt_not_in_ett",
    "ok",
    ett_of(52),
    list(E1 = hr()),
    list(enrollments = list(enr("01", "First"), enr("99", "Unused", TRUE))),
    check = function(v) !v$any_exempt
  )
  spec_feas <- list(
    enrollments = list(enr("01", "First")),
    follow_up = list(fu_of(52, "1 year"), fu_of(156, "3 years")),
    feasibility_follow_up_weeks = 260
  )
  wide(
    "feasibility_horizon",
    "ok",
    ett_of(c(52, 156, 260), feasibility_horizon = c(FALSE, NA, TRUE)),
    list(E1 = hr(), E2 = hr(pass = rep(TRUE, 3L), cuts = 4), E3 = hr(pass = rep(TRUE, 5L), cuts = 2)),
    spec_feas,
    check = function(v) {
      return(
        v$feasibility_weeks == 260 && is.null(v$ceiling_note) && ncol(v$yn) == 8L
      )
    }
  )
  wide(
    "no_feasibility_rows",
    "ok",
    ett_of(52, feasibility_horizon = FALSE),
    list(E1 = hr()),
    spec_feas,
    check = function(v) is.na(v$feasibility_weeks)
  )
  spec_part <- list(
    enrollments = list(enr("01", "First")),
    follow_up = list(fu_of(80, "80 weeks"), fu_of(90, "90 weeks"))
  )
  wide(
    "ceiling",
    "ok",
    ett_of(c(80, 90, 104), feasibility_horizon = c(FALSE, FALSE, TRUE)),
    list(
      E1 = hr(pass = c(TRUE, FALSE), cuts = c(4, NA)),
      E2 = hr(pass = c(TRUE, FALSE), cuts = c(3, NA)),
      E3 = hr(pass = c(TRUE, FALSE), cuts = c(2, NA))
    ),
    spec_part,
    check = function(v) {
      return(
        is.na(v$feasibility_weeks) &&
          grepl("104-week follow-up is the whole year that decides the 80-week and 90-week", v$ceiling_note, fixed = TRUE)
      )
    }
  )
  wide("missing_plan", "error", a = list(records = list()), must = "plan")
  wide(
    "missing_records",
    "error",
    a = list(plan = list(ett = ett_of(52), spec = NULL)),
    must = "records"
  )

  # ---- The synthetic inputs of .write_results_single() ---------------------
  est_of <- function(id, ...) {
    x <- list(
      ett_id = id,
      estimand = "pp",
      weights = "truncated",
      rates_stored = TRUE,
      irr_stored = TRUE,
      irr_interval_stored = TRUE,
      events_int = 10.4,
      py_int = 62816,
      rate_int = 16.9,
      events_cmp = 20.6,
      py_cmp = 98765,
      rate_cmp = 12,
      irr = 0.54,
      irr_lo = 0.4,
      irr_hi = 0.71,
      irr_pvalue = 0.002,
      irr_estimable = TRUE,
      horizon_status = NA_character_,
      rd_stored = TRUE,
      persons_event_int = 11,
      persons_event_cmp = 21,
      rd = -0.0012,
      rd_lo = -0.002,
      rd_hi = -0.0004,
      interval_status = "ok",
      conf_level = 0.95
    )
    over <- list(...)
    stopifnot(all(names(over) %in% names(x)))
    x[names(over)] <- over
    return(data.table::as.data.table(x))
  }
  bad_irr <- function(id, ...) est_of(id, irr_stored = FALSE, ...)
  no_rd <- list(rd_stored = FALSE, rd = NA_real_, rd_lo = NA_real_, rd_hi = NA_real_, conf_level = NA_real_)
  est_no_rd <- function(id, ...) do.call(est_of, c(list(id), no_rd, list(...)))
  rule <- paste0(ns$.HORIZON_STATUS_PREFIX, "withheld")
  e1 <- ett_of(52)
  e2 <- ett_of(c(52, 104))
  arms <- list(intervention = "Treated", comparator = "Untreated")
  spec_arms <- list(
    study = list(implementation = list(conf_level = 0.9)),
    enrollments = list(enr("01", "First", arms = arms))
  )
  # The texts of the cells of a sheet, by row.
  cells_of <- function(wb, sheet) {
    p <- tempfile(fileext = ".xlsx")
    on.exit(unlink(p))
    openxlsx::saveWorkbook(wb, p)
    g <- suppressWarnings(openxlsx::read.xlsx(
      p,
      sheet = sheet,
      colNames = FALSE,
      skipEmptyRows = FALSE,
      skipEmptyCols = FALSE
    ))
    return(as.matrix(g))
  }
  single <- function(
    tag,
    expect,
    ett,
    est,
    spec = NULL,
    must = NULL,
    check = NULL,
    rd_slot = "rd_pp_trunc",
    title = "PP results",
    rates_slot = "rates_pp_trunc",
    irr_slot = "irr_pp_trunc",
    get_estimates = function() est,
    before = function(wb) NULL,
    more = list(),
    drop = character()
  ) {
    tag <- paste0("single_syn_", tag)
    wb <- unserialize(blank)
    before(wb)
    a <- c(
      list(
        wb = wb,
        sheet_name = "S",
        plan = list(ett = ett, spec = spec, get_estimates = get_estimates),
        rates_slot = rates_slot,
        irr_slot = irr_slot,
        rd_slot = rd_slot,
        title = title
      ),
      more
    )
    a <- a[setdiff(names(a), drop)]
    it <- run(do.call(ns$.write_results_single, a, quote = TRUE))
    put(
      tag,
      expect,
      it,
      list(value = clean(it$value), workbook = clean(wb), ett = clean(ett)),
      must
    )
    if (is.null(check) != (expect == "error")) {
      stop("fixture ", tag, " names no check")
    }
    if (!is.null(check) && !isTRUE(check(cells_of(wb, "S"), it))) {
      reach_fail(tag, "the cells do not show the branch")
    }
    return(invisible(NULL))
  }
  has <- function(g, x) x %in% g
  quiet <- function(it) length(it$conditions) == 0L
  single("ett_null", "ok", NULL, NULL, check = function(g, it) has(g, "No ETTs to report."))
  single("ett_empty", "ok", ett_of(numeric(0)), NULL, title = NULL, check = function(g, it) {
    return(g[1L, 1L] == "No ETTs to report.")
  })
  single(
    "ett_all_feasibility",
    "ok",
    ett_of(260, feasibility_horizon = TRUE),
    NULL,
    check = function(g, it) has(g, "No ETTs to report.")
  )
  single(
    "ett_part_feasibility",
    "ok",
    ett_of(c(52, 260), feasibility_horizon = c(FALSE, TRUE)),
    rbind(est_of("E1"), est_of("E2")),
    check = function(g, it) nrow(g) == 4L
  )
  single("title", "ok", e1, est_of("E1"), check = function(g, it) {
    return(
      g[1L, 1L] == "PP results" &&
        g[3L, 1L] == "Enrollment" &&
        g[4L, 2L] == "Intervention" &&
        g[4L, 3L] == "Comparator" &&
        has(g, "Risk difference 95% CI") &&
        has(g, "-20.00 to -4.00") &&
        identical(dim(g), c(4L, 21L)) &&
        quiet(it)
    )
  })
  single("no_title", "ok", e1, est_of("E1"), title = NULL, check = function(g, it) {
    return(g[1L, 1L] == "Enrollment" && nrow(g) == 2L)
  })
  single("arms_and_level", "ok", e1, est_of("E1", conf_level = 0.9), spec_arms, check = function(g, it) {
    return(
      identical(unname(g[4L, 1:3]), c("First", "Treated", "Untreated")) &&
        has(g, "90% CI") &&
        has(g, "Risk difference 90% CI")
    )
  })
  single("itt", "ok", e1, est_of("E1", estimand = "itt"), rates_slot = "rates_itt", irr_slot = "irr_itt", rd_slot = "rd_itt", check = function(g, it) {
    return(has(g, "0.54"))
  })
  single(
    "rates_not_irr",
    "error",
    e1,
    est_of("E1"),
    rates_slot = "rates_itt",
    must = "'rates_itt' and 'irr_pp_trunc' name different estimand and weighting combinations"
  )
  single(
    "rd_not_irr",
    "error",
    e1,
    est_of("E1"),
    rd_slot = "rd_itt",
    must = "'rd_itt' and 'irr_pp_trunc' name different estimand and weighting combinations"
  )
  single("slot_unknown", "error", e1, est_of("E1"), rates_slot = "rates_x", must = "unknown result slot: rates_x")
  single("irr_slot_unknown", "error", e1, est_of("E1"), irr_slot = "irr_x", must = "unknown result slot: irr_x")
  single("rd_slot_unknown", "error", e1, est_of("E1"), rd_slot = "rd_x", must = "unknown result slot: rd_x")
  for (nm in c("sheet_name", "plan", "rates_slot", "irr_slot")) {
    single(paste0("missing_", nm), "error", e1, est_of("E1"), drop = nm, must = nm)
  }
  single("missing_wb", "error", e1, est_of("E1"), drop = "wb", must = "wb")
  single(
    "sheet_exists",
    "error",
    e1,
    est_of("E1"),
    before = function(wb) openxlsx::addWorksheet(wb, "S"),
    must = "A worksheet by the name 'S' already exists!"
  )
  single(
    "second_sheet",
    "ok",
    e1,
    est_of("E1"),
    before = function(wb) {
      openxlsx::addWorksheet(wb, "Other")
      openxlsx::mergeCells(wb, "Other", cols = 1:2, rows = 1L)
      openxlsx::writeData(wb, "Other", "kept")
    },
    check = function(g, it) has(g, "0.54")
  )
  single("estimates_stop", "error", e1, NULL, get_estimates = function() stop("boom"), must = "boom")
  single(
    "conf_level_bad",
    "error",
    e1,
    est_of("E1"),
    list(study = list(implementation = list(conf_level = 2))),
    must = "conf_level must be a single number"
  )
  single("no_estimates", "ok", e1, est_of("E9"), check = function(g, it) {
    return(has(g, "No valid results.") && quiet(it))
  })
  single("no_valid_no_title", "ok", e1, bad_irr("E1", rd_stored = FALSE), title = NULL, check = function(g, it) {
    return(g[1L, 1L] == "No valid results.")
  })
  single(
    "no_rates_no_rd",
    "ok",
    e2,
    rbind(est_of("E1", rates_stored = FALSE, rd_stored = FALSE), est_of("E2")),
    check = function(g, it) nrow(g) == 4L && g[4L, 5L] == "104"
  )
  single("rd_without_ratio", "ok", e1, bad_irr("E1"), check = function(g, it) {
    return(is.na(g[4L, 12L]) && g[4L, 18L] == "11" && g[4L, 21L] == "-20.00 to -4.00")
  })
  single("ratio_without_rd", "ok", e2, rbind(est_no_rd("E1"), est_of("E2")), check = function(g, it) {
    return(is.na(g[4L, 18L]) && g[5L, 18L] == "11" && quiet(it))
  })
  single(
    "no_rd_slot",
    "ok",
    e1,
    est_of("E1"),
    rd_slot = NULL,
    check = function(g, it) ncol(g) == 17L && quiet(it)
  )
  single(
    "rd_slot_default",
    "ok",
    e1,
    est_of("E1"),
    drop = c("rd_slot", "title"),
    check = function(g, it) ncol(g) == 17L && quiet(it) && nrow(g) == 2L
  )
  single(
    "no_cached_rd",
    "ok",
    e1,
    est_no_rd("E1"),
    must = "No cached risk difference for 'rd_pp_trunc', so this sheet omits the risk-difference columns.",
    check = function(g, it) ncol(g) == 17L
  )
  single(
    "rd_stored_not_finite",
    "ok",
    e1,
    est_of("E1", rd = NA_real_, rd_lo = NA_real_, rd_hi = NA_real_),
    must = "No cached risk difference for 'rd_pp_trunc'",
    check = function(g, it) ncol(g) == 17L
  )
  single("rd_withheld", "ok", e1, est_of("E1", interval_status = rule), check = function(g, it) {
    return(g[4L, 20L] == "NE" && g[4L, 21L] == "NE" && g[4L, 12L] == "0.54")
  })
  single("irr_withheld", "ok", e2, rbind(est_of("E1"), est_of("E2", horizon_status = rule)), check = function(g, it) {
    return(all(g[5L, 12:14] == "NE") && g[4L, 14L] != "NE")
  })
  single("both_withheld", "ok", e1, est_of("E1", horizon_status = rule, interval_status = rule), check = function(g, it) {
    return(all(g[4L, c(12:14, 20:21)] == "NE"))
  })
  single("rd_no_interval", "ok", e2, rbind(est_of("E1", rd_lo = NA_real_), est_of("E2")), check = function(g, it) {
    return(all(g[4L, 20:21] == "NE") && g[5L, 21L] == "-20.00 to -4.00")
  })
  single(
    "rd_mixed_rows",
    "ok",
    ett_of(c(52, 104, 156, 208)),
    rbind(
      est_of("E1", interval_status = rule),
      est_of("E2", rd_hi = NA_real_),
      est_no_rd("E3"),
      est_of("E4")
    ),
    check = function(g, it) {
      return(
        identical(unname(g[4:7, 20L] == "NE"), c(TRUE, TRUE, NA, FALSE)) &&
          identical(unname(g[4:7, 21L]), c("NE", "NE", NA, "-20.00 to -4.00"))
      )
    }
  )
  single(
    "levels_mixed",
    "error",
    e2,
    rbind(est_of("E1"), est_of("E2", conf_level = 0.9)),
    must = "the risk differences on this sheet mix confidence levels (0.95, 0.9)"
  )
  single("level_na", "ok", e1, est_of("E1", conf_level = NA_real_), check = function(g, it) {
    return(has(g, "Risk difference 95% CI"))
  })
  single("irr_zero", "ok", e1, est_of("E1", irr = 0, irr_estimable = FALSE), check = function(g, it) {
    return(is.na(g[4L, 12L]) && is.na(g[4L, 13L]))
  })
  single("mde_blank", "ok", e1, est_of("E1", py_cmp = NA_real_), check = function(g, it) {
    return(all(is.na(g[4L, 15:17])))
  })
  single("power", "ok", e1, est_of("E1"), more = list(power = 0.9), check = function(g, it) {
    return(has(g, "0.54") && !anyNA(g[4L, 15:17]))
  })
  single("power_bad", "error", e1, est_of("E1"), more = list(power = 2), must = "power")
  single("outcome_na_follow_up_fraction", "ok", ett_of(52.7, outcome = NA_character_), est_of("E1"), check = function(g, it) {
    return(g[4L, 5L] == "52" && is.na(g[4L, 4L]))
  })

  # ---- Formals -------------------------------------------------------------
  fm <- function(f) {
    return(lapply(formals(f), deparse))
  }
  items$formals_wide <- fm(ns$.minimum_events_wide)
  items$formals_single <- fm(ns$.write_results_single)

  # ---- Content check, then save -------------------------------------------
  for (nm in names(items)) {
    flat <- function(x) {
      if (is.list(x)) {
        return(any(vapply(x, flat, TRUE)))
      }
      return(
        is.environment(x) || is.function(x) || typeof(x) == "externalptr"
      )
    }
    if (flat(items[[nm]])) {
      stop("item ", nm, " holds an environment, a pointer or a function")
    }
  }
  if (!setequal(produced, names(registry))) {
    reach_fail("registry", "a fixture produced no item")
  }
  cat(
    "FIXTURES ok",
    sum(unlist(registry) == "ok"),
    "error",
    sum(unlist(registry) == "error"),
    "\n"
  )
  qs2::qs_save(list(items = items, registry = registry), out_file)
}

# ---- The processes, then the verdict ------------------------------------
tmp <- tempfile("cc36_golden_q5_")
dir.create(tmp)
base_root <- file.path(tmp, "base")
dir.create(base_root)
st <- system2(
  "sh",
  c(
    "-c",
    shQuote(sprintf(
      "git -C %s archive 62f2ba89 | tar -x -C %s",
      shQuote(repo),
      shQuote(base_root)
    ))
  )
)
stopifnot(st == 0L, file.exists(file.path(base_root, "DESCRIPTION")))

# The probe copy of the baseline tree. `probe` adds one statement after the
# only line of `file` that ends the header of the function.
probe_root <- file.path(tmp, "probe")
dir.create(probe_root)
stopifnot(file.copy(
  list.files(base_root, full.names = TRUE, all.files = TRUE, no.. = TRUE),
  probe_root,
  recursive = TRUE
))
log_file <- file.path(tmp, "workers.log")
probe <- function(file, header, statement) {
  path <- file.path(probe_root, "R", file)
  x <- readLines(path)
  i <- which(x == header)
  stopifnot(length(i) == 1L)
  while (!grepl("{$", x[i], perl = TRUE)) {
    i <- i + 1L
  }
  writeLines(append(x, statement, after = i), path)
  return(invisible(NULL))
}
write_line <- function(kind) {
  return(sprintf(".cc36_log('%s')", kind))
}
# A listed test refuses Sys.getpid() in the body of a batch target, so the
# statement calls a function of the probe copy.
cat(
  sprintf(
    ".cc36_log <- function(kind) cat(paste0(Sys.getpid(), ' ', %s), file = %s, append = TRUE)",
    "paste0(kind, '\\n')",
    deparse(log_file)
  ),
  file = file.path(probe_root, "R", "default_n_workers.R"),
  sep = "\n",
  append = TRUE
)
record <- function(kind, fm) {
  return(sprintf(
    paste(
      "if (exists('.cc36_rec', globalenv(), inherits = FALSE))",
      "get('.cc36_rec', globalenv())('%s', %s, environment()) else %s"
    ),
    kind,
    paste(deparse(fm), collapse = ""),
    write_line(kind)
  ))
}
probe(
  "tteplan_horizon_sheet.R",
  ".minimum_events_wide <- function(plan, records) {",
  record("wide", c("plan", "records"))
)
probe(
  "tteplan_results_sheet.R",
  ".write_results_single <- function(",
  record(
    "single",
    c(
      "wb",
      "sheet_name",
      "plan",
      "rates_slot",
      "irr_slot",
      "rd_slot",
      "title",
      "power"
    )
  )
)
probe(
  "batch_adapter.R",
  ".batch_target <- function(package, symbol, version = NULL) {",
  ".cc36_log(paste('target', symbol))"
)
# The batch targets of the listed test files, with the file that holds each.
batch_targets <- c(
  .s1a_worker_multi = "tteplan_s1a_worker.R",
  .s1b_worker = "tteplan_s1b_sparse.R",
  .s1c_worker = "tteplan_s1_workers.R",
  .s1d_worker = "tteplan_s1_workers.R",
  .s1e_worker = "tteplan_s1_workers.R",
  .s2_worker = "tteplan_s2_s3_workers.R",
  .s3_enrollment_worker = "tteplan_s2_s3_workers.R",
  .s3_ett_worker = "tteplan_s2_s3_workers.R",
  .s3_feasibility_worker = "r6_tteplan_feasibility.R"
)
for (k in names(batch_targets)) {
  x <- readLines(file.path(probe_root, "R", batch_targets[[k]]))
  header <- x[startsWith(x, paste0(k, " <- function("))]
  stopifnot(length(header) == 1L)
  probe(batch_targets[[k]], header, write_line(k))
}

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
rec_r <- script("recorder", recorder, "do.call(recorder, as.list(a))")
drv_r <- script("driver", driver, "do.call(driver, as.list(a))")
rscript <- file.path(R.home("bin"), "Rscript")
rec_file <- file.path(tmp, "recorded.rds")
st <- system2(
  rscript,
  c(
    shQuote(rec_r),
    shQuote(probe_root),
    shQuote(rec_file),
    shQuote(log_file),
    shQuote(paste(names(batch_targets), collapse = ","))
  )
)
if (st != 0L || !file.exists(rec_file)) {
  cat("RECORDER_FAILED\n")
  quit(status = 1L)
}
roots <- c(base = base_root, now = current)
out <- file.path(tmp, paste0(names(roots), ".qs2"))
st <- unlist(parallel::mclapply(
  seq_along(roots),
  function(i) {
    return(system2(
      rscript,
      c(
        shQuote(drv_r),
        shQuote(roots[[i]]),
        shQuote(rec_file),
        shQuote(out[i]),
        names(roots)[i]
      )
    ))
  },
  mc.cores = 2L
))
if (length(st) != 2L || any(st != 0L) || !all(file.exists(out))) {
  cat("DRIVER_FAILED", names(roots)[st != 0L], "\n")
  quit(status = 1L)
}
b <- qs2::qs_read(out[1L])
n <- qs2::qs_read(out[2L])
unlink(tmp, recursive = TRUE)
if (!identical(b$registry, n$registry)) {
  cat("GOLDEN_DIFFERS:\n  registry\n")
  quit(status = 1L)
}
cat("FIXTURE_COVERAGE_OK", length(n$registry), "\n")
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
kinds <- paste0(
  rep(c("wide", "single"), each = 2L),
  c("_rec", "_syn")
)
pre <- sub(
  paste0("^(", paste(kinds, collapse = "|"), ")_.*$"),
  "\\1",
  all_names
)
pre[!pre %in% kinds] <- "formals"
cat("ITEMS", paste(names(table(pre)), table(pre), collapse = " "), "\n")
cat("GOLDEN_SAME", length(all_names), "\n")
