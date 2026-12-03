# Usage: Rscript dev/cc36_golden_q6.R [<current tree>]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 6 of swereg #36 plan 2 splits .tte_assert_horizon_rule_current() and
# .write_combined_sensitivity() into helpers. This script compares the outputs
# of baseline commit 62f2ba89 with the outputs of the current tree. Each tree
# runs the same driver in its own Rscript process.
#
# The recorded inputs. A recorder process runs the 8 test files of the phase
# list on a probe copy of the baseline tree, which holds the baseline tests.
# The probe copy adds one statement at the start of each target, of every batch
# target that the test files dispatch and of .batch_target(). The probe saves
# the arguments of every call of a target at its start: the non-function fields
# of the plan, and the whole workbook. It also saves whether the call returned
# or stopped, the value, the plan fields and the workbook at the end of the
# call. An input that the probe cannot record stops the script. A failed,
# errored or skipped test stops the script. The total of passed expectations
# MUST be 2128, the count of the same files on a clean copy of the baseline.
# Both drivers replay the same saved inputs, one entry per call. A replay MUST
# give the outcome that the call had in the tests. In the baseline driver it
# MUST also give the value, the plan fields and the workbook that the call gave
# in the tests. The line CALLS_PER_FILE counts the calls of each test file.
#
# Worker processes. A process that is not the recorder appends a line to a log
# at each call of a target or of a batch target. The script stops if a target
# ran there. It stops if the test files dispatch another batch target than the
# ones the probe knows. It stops too if one of those left no line in the log,
# because then the probe did not reach the workers. The measured result is in
# the lines BATCH_TARGETS and WORKER_CALLS.
#
# The synthetic inputs. At least one fixture per branch that the tests reach.
# The plan of a fixture is a list. For .tte_assert_horizon_rule_current() it
# holds `ett`, `spec` and `results_ett`. For .write_combined_sensitivity() it
# holds `ett`, `spec` and a get_estimates() that returns a hand-made table. The
# recorder builds the empty workbook once, because a workbook holds the clock.
# Each fixture is registered with the outcome it MUST have, "ok" or "error". An
# "ok" fixture checks the value or the cells of its branch. An "error" fixture
# names its message.
#
# The recorded content.
#   - Every call: its value with every attribute, its visibility, every printed
#     line, and the class and text of every condition.
#   - .tte_assert_horizon_rule_current(): the non-function fields of the plan
#     after the call.
#   - .write_combined_sensitivity(): every field of the workbook after the
#     call, at every depth. The fields hold each cell, style, merge and width,
#     the frozen pane, and the sheet names and their order.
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

# The two targets: the kind of a call, the file, the header line and the
# formals that the probe records.
targets <- list(
  assert = list(
    file = "tte_horizon_rule.R",
    header = ".tte_assert_horizon_rule_current <- function(plan, where) {",
    formals = c("plan", "where")
  ),
  sens = list(
    file = "tteplan_sensitivity_sheet.R",
    header = ".write_combined_sensitivity <- function(",
    formals = c(
      "wb",
      "sheet_name",
      "plan",
      "trunc_rates_slot",
      "trunc_irr_slot",
      "untrunc_rates_slot",
      "untrunc_irr_slot",
      "trunc_rd_slot",
      "untrunc_rd_slot",
      "title",
      "left_label",
      "right_label"
    )
  )
)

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
        plan <- get("plan", envir = env)
        list(
          ok = ok,
          value = if (ok) value,
          plan = if (inherits(plan, "R6")) fields_of(plan) else plan,
          wb = if (identical(kind, "sens")) get("wb", envir = env)
        )
      })
      return(invisible(NULL))
    },
    envir = globalenv()
  )
  files <- paste0(
    "test-",
    c(
      "horizon-exempt",
      "horizon-rule-s3",
      "follow-up-ceiling-year",
      "s3-na-report",
      "export_tables_accessor_parity",
      "irr_conf_level_labels",
      "sensitivity_sheet_headers",
      "tteplan_itt_output"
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
      "assert",
      sum(kinds == "assert"),
      "sens",
      sum(kinds == "sens"),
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
  if (total[["passed"]] != 2128L) {
    cat("RECORDER_TESTS_TOTAL_WRONG", total[["passed"]], "expected 2128\n")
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
  kinds <- c("assert", "sens", batch_targets)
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
      project_prefix = "q6",
      skeleton_files = "skel.qs2",
      global_max_isoyearweek = "2020-52"
    )
    for (nm in names(f)) {
      assign(nm, f[[nm]], envir = p)
    }
    return(p)
  }

  # The non-function fields of an R6 plan, or a list plan as it is.
  fields_of <- function(p) {
    if (!inherits(p, "R6")) {
      return(p)
    }
    nm <- sort(ls(p, all.names = TRUE))
    nm <- nm[!vapply(nm, function(n) bindingIsActive(n, p), TRUE)]
    nm <- setdiff(nm, ".__enclos_env__")
    nm <- nm[!vapply(nm, function(n) is.function(get(n, envir = p)), TRUE)]
    return(stats::setNames(lapply(nm, function(n) get(n, envir = p)), nm))
  }

  # The first differing path inside two recorded values, for a REACH_FAIL.
  first_path <- function(x, y, path = "") {
    if (identical(x, y)) {
      return(NULL)
    }
    if (is.list(x) && is.list(y) && length(x) == length(y)) {
      for (i in seq_along(x)) {
        nm <- names(x)[i]
        d <- first_path(
          x[[i]],
          y[[i]],
          paste0(path, "/", if (is.null(nm) || !nzchar(nm)) i else nm)
        )
        if (!is.null(d)) {
          return(d)
        }
      }
    }
    return(if (nzchar(path)) path else "/")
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
    if (identical(r$kind, "assert")) {
      it <- run(do.call(ns$.tte_assert_horizon_rule_current, a, quote = TRUE))
      after <- clean(fields_of(a$plan))
      put(tag, expect, it, list(value = clean(it$value), plan = after))
      # realloc() orders the attributes of a data.table anew, so the plan of
      # the tests passes through it too.
      want <- clean(realloc(z$plan))
      if (tree == "base" && !identical(after, want)) {
        reach_fail(
          tag,
          paste(
            "the plan is not the plan of the tests at",
            first_path(after, want)
          )
        )
      }
    } else {
      it <- run(do.call(ns$.write_combined_sensitivity, a, quote = TRUE))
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

  # ---- The synthetic inputs of .tte_assert_horizon_rule_current() ----------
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
  # One horizon record.
  hrec <- function(withheld = FALSE, rule = 5, exempt = NULL, ...) {
    return(c(
      list(
        withheld = withheld,
        rule = list(min_expected_events = rule, exempt = exempt)
      ),
      list(...)
    ))
  }
  # One stored ETT result, with both records.
  res_of <- function(pp = hrec(), itt = hrec(decided_by = "pp"), ...) {
    return(c(list(horizon_pp = pp, horizon_itt = itt), list(...)))
  }
  spec5 <- list(min_expected_events_per_arm_per_year = 5)
  assert <- function(
    tag,
    expect,
    ett,
    results,
    spec = spec5,
    must = NULL,
    a = list(
      plan = list(ett = ett, spec = spec, results_ett = results),
      where = "export_tables()"
    )
  ) {
    tag <- paste0("assert_syn_", tag)
    it <- run(do.call(ns$.tte_assert_horizon_rule_current, a, quote = TRUE))
    put(
      tag,
      expect,
      it,
      list(value = clean(it$value), plan = clean(a$plan)),
      must
    )
    if (expect == "error" && is.null(must)) {
      stop("fixture ", tag, " names no message")
    }
    if (expect == "ok" && !(isTRUE(it$value) && identical(it$visible, FALSE))) {
      reach_fail(tag, "the value is not an invisible TRUE")
    }
    return(invisible(NULL))
  }
  e1 <- ett_of(52)
  e2 <- ett_of(c(52, 104))
  absent_msg <- "stored ETT estimand(s) hold no decision of the minimum-events rule"
  assert("results_null", "ok", e1, NULL)
  assert("results_empty", "ok", e1, list())
  assert("current", "ok", e2, list(E1 = res_of(), E2 = res_of()))
  assert("ett_null", "ok", NULL, list(E1 = res_of()))
  assert("eid_not_in_ett", "ok", e1, list(E9 = res_of()))
  assert("spec_integer", "ok", e1, list(E1 = res_of()), list(min_expected_events_per_arm_per_year = 5L))
  assert("no_pp", "error", e1, list(E1 = res_of(pp = NULL)), must = "export_tables(): 1 stored ETT estimand(s) hold no decision of the minimum-events rule: E1 (pp). A result stored before swereg 27.2.14 holds none.")
  assert("no_itt", "error", e1, list(E1 = res_of(itt = NULL)), must = "E1 (itt)")
  assert("record_atomic", "error", e1, list(E1 = res_of(pp = "x")), must = absent_msg)
  assert("withheld_na", "error", e1, list(E1 = res_of(pp = hrec(NA))), must = absent_msg)
  assert("withheld_two", "error", e1, list(E1 = res_of(pp = hrec(c(TRUE, FALSE)))), must = absent_msg)
  assert("withheld_text", "error", e1, list(E1 = res_of(pp = hrec("no"))), must = absent_msg)
  assert("rule_text", "error", e1, list(E1 = res_of(pp = hrec(rule = "5"))), must = absent_msg)
  assert("rule_two", "error", e1, list(E1 = res_of(pp = hrec(rule = c(5, 5)))), must = absent_msg)
  assert("rule_null", "error", e1, list(E1 = res_of(pp = list(withheld = FALSE))), must = absent_msg)
  assert(
    "absent_six",
    "error",
    ett_of(c(52, 104, 156)),
    list(E1 = list(), E2 = list(), E3 = list()),
    must = "6 stored ETT estimand(s) hold no decision of the minimum-events rule: E1 (pp), E1 (itt), E2 (pp), E2 (itt), E3 (pp)."
  )
  own_msg <- "were judged on their own, as before swereg 27.3.0"
  assert("own_itt_null", "error", e1, list(E1 = res_of(itt = hrec())), must = "the stored intention-to-treat results of 1 ETT(s) (E1) were judged on their own")
  assert("own_itt_itt", "error", e1, list(E1 = res_of(itt = hrec(decided_by = "itt"))), must = own_msg)
  assert(
    "own_itt_six",
    "error",
    ett_of(seq(52, 312, 52)),
    stats::setNames(rep(list(res_of(itt = hrec())), 6L), sprintf("E%d", 1:6)),
    must = "of 6 ETT(s) (E1, E2, E3, E4, E5) were judged"
  )
  assert("absent_before_own_itt", "error", e2, list(E1 = res_of(itt = hrec()), E2 = res_of(pp = NULL)), must = "E2 (pp)")
  stale_msg <- "were judged with min_expected_events_per_arm_per_year = "
  assert("stale", "error", e2, list(E1 = res_of(hrec(rule = 4), hrec(rule = 4, decided_by = "pp")), E2 = res_of(hrec(rule = 3), hrec(decided_by = "pp"))), must = "the stored results of 2 ETT(s) (E1, E2) were judged with min_expected_events_per_arm_per_year = 3, 4, and the spec holds 5.")
  assert("stale_fraction", "error", e1, list(E1 = res_of(hrec(rule = 0.1 + 0.2), hrec(rule = 0.1 + 0.2, decided_by = "pp"))), list(min_expected_events_per_arm_per_year = 0.3), must = stale_msg)
  assert("stale_spec_null", "error", e1, list(E1 = res_of()), list(), must = "and the spec holds no min_expected_events_per_arm_per_year.")
  assert("stale_spec_two", "error", e1, list(E1 = res_of()), list(min_expected_events_per_arm_per_year = c(5, 6)), must = "and the spec holds no min_expected_events_per_arm_per_year.")
  assert("stale_spec_text", "error", e1, list(E1 = res_of()), list(min_expected_events_per_arm_per_year = "5"), must = "and the spec holds no min_expected_events_per_arm_per_year.")
  assert(
    "stale_six",
    "error",
    ett_of(seq(52, 312, 52)),
    stats::setNames(rep(list(res_of(hrec(rule = 2), hrec(rule = 2, decided_by = "pp"))), 6L), sprintf("E%d", 1:6)),
    must = "of 6 ETT(s) (E1, E2, E3, E4, E5) were judged with min_expected_events_per_arm_per_year = 2,"
  )
  spec_ex <- c(spec5, list(enrollments = list(enr("01", exempt = TRUE), enr("02"))))
  flip_msg <- "were judged with another minimum_events_rule_exempt than the spec now gives their enrollment"
  assert("exempt_both", "ok", e1, list(E1 = res_of(hrec(exempt = TRUE), hrec(exempt = TRUE, decided_by = "pp"))), spec_ex)
  assert("exempt_spec_only", "error", e1, list(E1 = res_of()), spec_ex, must = "the stored results of 1 ETT(s) were judged with another minimum_events_rule_exempt than the spec now gives their enrollment: E1 (enrollment 01: stored false, spec true).")
  assert("exempt_record_only", "error", ett_of(52, eid = "02"), list(E1 = res_of(hrec(exempt = TRUE))), spec_ex, must = "E1 (enrollment 02: stored true, spec false)")
  assert("exempt_record_only_no_ett", "error", e1, list(E7 = res_of(hrec(exempt = TRUE))), spec_ex, must = "E7 (enrollment NA: stored true, spec false)")
  assert("exempt_not_logical", "ok", ett_of(52, eid = "02"), list(E1 = res_of(hrec(exempt = "yes"))), spec_ex)
  assert(
    "exempt_six",
    "error",
    ett_of(seq(52, 312, 52)),
    stats::setNames(rep(list(res_of()), 6L), sprintf("E%d", 1:6)),
    spec_ex,
    must = "the stored results of 6 ETT(s) were judged with another minimum_events_rule_exempt"
  )
  assert("stale_before_flip", "error", e1, list(E1 = res_of(hrec(rule = 4), hrec(rule = 4, decided_by = "pp"))), spec_ex, must = stale_msg)
  # A part-year ETT and the ETT at the next whole year.
  part <- ett_of(c(26, 52))
  src_ok <- res_of()
  assert("source_current", "ok", part, list(E1 = res_of(hrec(decided_by_ett = "E2")), E2 = src_ok))
  assert("source_unnamed", "error", part, list(E1 = res_of(), E2 = src_ok), must = "the stored results of 1 ETT(s) with a follow-up that is not a whole number of years do not hold the current decision of their source ETT, the ETT at the next whole year: E1 (it names no source ETT).")
  assert("source_other", "error", part, list(E1 = res_of(hrec(decided_by_ett = "E9")), E2 = src_ok), must = "E1 (it names ETT E9, and the source ETT is E2)")
  assert("source_not_in_grid", "error", ett_of(26), list(E1 = res_of(hrec(decided_by_ett = "E2"))), must = "the source ETT is absent from the grid")
  assert("source_differs", "error", part, list(E1 = res_of(hrec(decided_by_ett = "E2")), E2 = res_of(hrec(TRUE), hrec(TRUE, decided_by = "pp"))), must = "E1 (its withheld differ from ETT E2)")
  assert("source_before_stale", "error", part, list(E1 = res_of(hrec(rule = 4)), E2 = res_of(hrec(rule = 4), hrec(rule = 4, decided_by = "pp"))), must = "E1 (it names no source ETT)")
  assert("own_itt_before_source", "error", part, list(E1 = res_of(itt = hrec()), E2 = src_ok), must = own_msg)
  # An ETT with a subgroup variable.
  sub <- ett_of(52, subgroup_vars = list("sex"))
  sub_res <- res_of(hsub_sex_pp = list(a = hrec()), hsub_sex_itt = list(a = hrec()))
  assert("subgroup_current", "ok", sub, list(E1 = sub_res))
  assert("subgroup_absent", "error", sub, list(E1 = res_of()), must = "export_tables(): 2 stored subgroup result(s) hold no decision of the minimum-events rule per subgroup level: E1 (sex, pp), E1 (sex, itt).")
  assert("own_itt_before_subgroup", "error", sub, list(E1 = res_of(itt = hrec())), must = own_msg)
  assert(
    "subgroup_before_source",
    "error",
    ett_of(c(26, 52), subgroup_vars = list("sex", "sex")),
    list(E1 = res_of(), E2 = sub_res),
    must = "2 stored subgroup result(s) hold no decision"
  )
  assert("missing_where_current", "ok", a = list(plan = list(ett = e1, spec = spec5, results_ett = list(E1 = res_of()))))
  assert("missing_where_refusal", "error", a = list(plan = list(ett = e1, spec = spec5, results_ett = list(E1 = res_of(pp = NULL)))), must = "where")
  assert("missing_plan", "error", a = list(where = "x"), must = "plan")
  assert("plan_atomic", "error", a = list(plan = "x", where = "x"), must = "$ operator is invalid for atomic vectors")

  # ---- The synthetic inputs of .write_combined_sensitivity() ---------------
  est_of <- function(id, weights = "truncated", ...) {
    x <- list(
      ett_id = id,
      estimand = "pp",
      weights = weights,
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
      nnt = 833,
      nnt_lo = 500,
      nnt_hi = 2500,
      nnt_direction = "benefit",
      conf_level = 0.95
    )
    over <- list(...)
    stopifnot(all(names(over) %in% names(x)))
    x[names(over)] <- over
    return(data.table::as.data.table(x))
  }
  # Both sides of one ETT. `left` and `right` change the fields of a side.
  both <- function(id, left = list(), right = list()) {
    return(rbind(
      do.call(est_of, c(list(id, "truncated"), left)),
      do.call(est_of, c(list(id, "untruncated"), right))
    ))
  }
  no_rd <- list(rd_stored = FALSE, rd = NA_real_, rd_lo = NA_real_, rd_hi = NA_real_, conf_level = NA_real_)
  rule <- paste0(ns$.HORIZON_STATUS_PREFIX, "withheld")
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
  sens <- function(
    tag,
    expect,
    ett,
    est,
    spec = NULL,
    must = NULL,
    check = NULL,
    title = "Sensitivity",
    get_estimates = function() est,
    before = function(wb) NULL,
    more = list(),
    drop = character()
  ) {
    tag <- paste0("sens_syn_", tag)
    wb <- unserialize(blank)
    before(wb)
    a <- c(
      list(
        wb = wb,
        sheet_name = "S",
        plan = list(ett = ett, spec = spec, get_estimates = get_estimates),
        trunc_rates_slot = "rates_pp_trunc",
        trunc_irr_slot = "irr_pp_trunc",
        untrunc_rates_slot = "rates_pp",
        untrunc_irr_slot = "irr_pp",
        title = title
      )
    )
    # `more` replaces an argument of the same name, or adds one.
    for (nm in names(more)) {
      a[nm] <- more[nm]
    }
    a <- a[setdiff(names(a), drop)]
    it <- run(do.call(ns$.write_combined_sensitivity, a, quote = TRUE))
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
    # A check that stops is a check that failed.
    shown <- !is.null(check) &&
      tryCatch(isTRUE(check(cells_of(wb, "S"), it)), error = function(e) FALSE)
    if (!is.null(check) && !shown) {
      reach_fail(tag, "the cells do not show the branch")
    }
    return(invisible(NULL))
  }
  has <- function(g, x) x %in% g
  quiet <- function(it) length(it$conditions) == 0L
  # With a title: the title in row 1, the group header in row 3, the column
  # header in row 4 and the first ETT in row 5. The left block is columns 6
  # to 17, the right block columns 18 to 29.
  sens("ett_null", "ok", NULL, NULL, check = function(g, it) has(g, "No ETTs to report."))
  sens("ett_empty", "ok", ett_of(numeric(0)), NULL, title = NULL, check = function(g, it) {
    return(g[1L, 1L] == "No ETTs to report.")
  })
  sens(
    "ett_all_feasibility",
    "ok",
    ett_of(260, feasibility_horizon = TRUE),
    NULL,
    check = function(g, it) has(g, "No ETTs to report.")
  )
  sens(
    "ett_part_feasibility",
    "ok",
    ett_of(c(52, 260), feasibility_horizon = c(FALSE, TRUE)),
    rbind(both("E1"), both("E2")),
    check = function(g, it) nrow(g) == 5L
  )
  sens("title", "ok", e1, both("E1"), check = function(g, it) {
    return(
      g[1L, 1L] == "Sensitivity" &&
        g[3L, 6L] == "Truncated weights" &&
        g[3L, 18L] == "Untruncated weights" &&
        g[4L, 1L] == "Enrollment" &&
        g[4L, 6L] == "Events (int)" &&
        g[4L, 16L] == "Risk difference 95% CI" &&
        g[4L, 29L] == "NNT (95% CI)" &&
        identical(unname(g[5L, 1:3]), c("01", "Intervention", "Comparator")) &&
        g[5L, 12L] == "0.54" &&
        g[5L, 16L] == "-20.00 to -4.00" &&
        !is.na(g[5L, 17L]) &&
        identical(dim(g), c(5L, 29L)) &&
        quiet(it)
    )
  })
  sens("no_title", "ok", e1, both("E1"), title = NULL, check = function(g, it) {
    return(g[2L, 1L] == "Enrollment" && nrow(g) == 3L)
  })
  sens("labels", "ok", e1, both("E1"), more = list(left_label = "Per-protocol", right_label = "Intention-to-treat"), check = function(g, it) {
    return(g[3L, 6L] == "Per-protocol" && g[3L, 18L] == "Intention-to-treat")
  })
  sens("arms_and_level", "ok", e1, both("E1", list(conf_level = 0.9), list(conf_level = 0.9)), spec_arms, check = function(g, it) {
    return(
      identical(unname(g[5L, 1:3]), c("First", "Treated", "Untreated")) &&
        has(g, "90% CI") &&
        has(g, "Risk difference 90% CI")
    )
  })
  sens("arms_partial", "ok", e1, both("E1"), list(enrollments = list(enr("01", "", arms = list(intervention = "Treated")))), check = function(g, it) {
    return(identical(unname(g[5L, 1:3]), c("01", "Intervention", "Comparator")))
  })
  sens(
    "itt",
    "ok",
    e1,
    rbind(est_of("E1", estimand = "itt"), est_of("E1", "untruncated", estimand = "itt")),
    more = list(trunc_rates_slot = "rates_itt", trunc_irr_slot = "irr_itt", untrunc_rates_slot = "rates_itt_untrunc", untrunc_irr_slot = "irr_itt_untrunc"),
    check = function(g, it) g[5L, 12L] == "0.54" && g[5L, 24L] == "0.54"
  )
  sens(
    "pp_vs_itt",
    "ok",
    e1,
    rbind(est_of("E1"), est_of("E1", estimand = "itt", irr = 0.6)),
    more = list(untrunc_rates_slot = "rates_itt", untrunc_irr_slot = "irr_itt"),
    check = function(g, it) g[5L, 12L] == "0.54" && g[5L, 24L] == "0.60"
  )
  combo_msg <- "name different estimand and weighting combinations"
  sens("trunc_rates_not_irr", "error", e1, both("E1"), more = list(trunc_rates_slot = "rates_pp"), must = "'rates_pp' and 'irr_pp_trunc' name different estimand and weighting combinations")
  sens("trunc_rd_not_irr", "error", e1, both("E1"), more = list(trunc_rd_slot = "rd_itt"), must = "'rd_itt' and 'irr_pp_trunc' name different")
  sens("untrunc_rates_not_irr", "error", e1, both("E1"), more = list(untrunc_rates_slot = "rates_itt"), must = "'rates_itt' and 'irr_pp' name different")
  sens("untrunc_rd_not_irr", "error", e1, both("E1"), more = list(untrunc_rd_slot = "rd_pp_trunc"), must = "'rd_pp_trunc' and 'irr_pp' name different")
  sens("slot_unknown", "error", e1, both("E1"), more = list(trunc_rates_slot = "rates_x"), must = "unknown result slot: rates_x")
  sens("irr_slot_unknown", "error", e1, both("E1"), more = list(untrunc_irr_slot = "irr_x"), must = "unknown result slot: irr_x")
  sens("rd_slot_explicit", "ok", e1, both("E1"), more = list(trunc_rd_slot = "rd_pp_trunc", untrunc_rd_slot = "rd_pp"), check = function(g, it) {
    return(g[5L, 16L] == "-20.00 to -4.00" && g[5L, 28L] == "-20.00 to -4.00")
  })
  for (nm in c("sheet_name", "plan", "trunc_rates_slot", "trunc_irr_slot", "untrunc_rates_slot", "untrunc_irr_slot")) {
    sens(paste0("missing_", nm), "error", e1, both("E1"), drop = nm, must = nm)
  }
  sens("missing_wb", "error", e1, both("E1"), drop = "wb", must = "wb")
  sens(
    "sheet_exists",
    "error",
    e1,
    both("E1"),
    before = function(wb) openxlsx::addWorksheet(wb, "S"),
    must = "A worksheet by the name 'S' already exists!"
  )
  sens(
    "second_sheet",
    "ok",
    e1,
    both("E1"),
    before = function(wb) {
      openxlsx::addWorksheet(wb, "Other")
      openxlsx::mergeCells(wb, "Other", cols = 1:2, rows = 1L)
      openxlsx::writeData(wb, "Other", "kept")
    },
    check = function(g, it) g[5L, 12L] == "0.54"
  )
  sens("estimates_stop", "error", e1, NULL, get_estimates = function() stop("boom"), must = "boom")
  sens(
    "conf_level_bad",
    "error",
    e1,
    both("E1"),
    list(study = list(implementation = list(conf_level = 2))),
    must = "conf_level must be a single number"
  )
  sens("no_estimates", "ok", e1, both("E9"), check = function(g, it) {
    return(has(g, "No valid sensitivity results.") && quiet(it))
  })
  sens("no_valid_no_title", "ok", e1, both("E1", list(irr_stored = FALSE), list(rates_stored = FALSE)), title = NULL, check = function(g, it) {
    return(g[1L, 1L] == "No valid sensitivity results.")
  })
  sens("interval_not_stored", "ok", e2, rbind(both("E1", list(irr_interval_stored = FALSE), list(irr_interval_stored = FALSE)), both("E2")), check = function(g, it) {
    return(nrow(g) == 5L && g[5L, 5L] == "104")
  })
  sens("left_only", "ok", e1, est_of("E1"), check = function(g, it) {
    return(
      g[5L, 12L] == "0.54" &&
        all(g[5L, 18:29] == "not computed")
    )
  })
  sens("right_only", "ok", e1, est_of("E1", "untruncated"), check = function(g, it) {
    return(
      all(g[5L, 6:17] == "not computed") &&
        g[5L, 24L] == "0.54"
    )
  })
  sens("right_unusable", "ok", e1, both("E1", right = list(rates_stored = FALSE)), check = function(g, it) {
    return(g[5L, 12L] == "0.54" && is.na(g[5L, 24L]) && is.na(g[5L, 18L]) && g[5L, 28L] == "-20.00 to -4.00")
  })
  sens("left_unusable", "ok", e1, both("E1", left = list(irr_stored = FALSE)), check = function(g, it) {
    return(is.na(g[5L, 12L]) && g[5L, 24L] == "0.54")
  })
  sens("no_rd", "ok", e1, both("E1", no_rd, no_rd), check = function(g, it) {
    return(all(g[5L, c(15:17, 27:29)] == "not computed") && has(g, "Risk difference 95% CI"))
  })
  sens("no_rd_left", "ok", e1, both("E1", no_rd), check = function(g, it) {
    return(all(g[5L, 15:17] == "not computed") && g[5L, 28L] == "-20.00 to -4.00")
  })
  sens("irr_withheld_left", "ok", e2, rbind(both("E1"), both("E2", list(horizon_status = rule))), check = function(g, it) {
    return(all(g[6L, 12:14] == "NE") && g[5L, 14L] != "NE" && g[6L, 26L] != "NE")
  })
  sens("irr_withheld_right", "ok", e1, both("E1", right = list(horizon_status = rule)), check = function(g, it) {
    return(all(g[5L, 24:26] == "NE") && g[5L, 12L] == "0.54")
  })
  sens("rd_withheld", "ok", e1, both("E1", list(interval_status = rule), list(interval_status = rule)), check = function(g, it) {
    return(all(g[5L, c(15:17, 27:29)] == "NE"))
  })
  sens("rd_no_interval", "ok", e1, both("E1", list(rd_lo = NA_real_, nnt_lo = NA_real_)), check = function(g, it) {
    return(all(g[5L, 15:16] == "NE") && is.na(g[5L, 17L]) && g[5L, 28L] == "-20.00 to -4.00")
  })
  sens("rd_no_interval_nnt", "ok", e1, both("E1", list(rd_lo = NA_real_)), check = function(g, it) {
    return(all(g[5L, 15:16] == "NE") && g[5L, 17L] == "NNTB 833 (500 to 2,500)")
  })
  sens("rd_crosses_zero", "ok", e1, both("E1", list(rd_lo = -0.002, rd_hi = 0.001, nnt_lo = -1000, nnt_hi = 500)), check = function(g, it) {
    return(g[5L, 16L] == "-20.00 to +10.00")
  })
  sens("rd_harm", "ok", e1, both("E1", list(rd = 0.0012, rd_lo = 0.0004, rd_hi = 0.002, nnt_direction = "harm")), check = function(g, it) {
    return(g[5L, 16L] == "+4.00 to +20.00" && !is.na(g[5L, 17L]))
  })
  sens("nnt_direction_bad", "error", e1, both("E1", list(nnt_direction = "x")), must = "nnt_direction must be 'benefit', 'harm' or NA; got 'x'")
  sens(
    "rd_mixed_rows",
    "ok",
    ett_of(c(52, 104, 156, 208)),
    rbind(
      both("E1", list(interval_status = rule)),
      both("E2", list(rd_hi = NA_real_)),
      both("E3", no_rd),
      both("E4")
    ),
    check = function(g, it) {
      return(
        identical(unname(g[5:8, 16L]), c("NE", "NE", "not computed", "-20.00 to -4.00")) &&
          identical(unname(g[5:8, 15L] == "NE"), c(TRUE, TRUE, FALSE, FALSE))
      )
    }
  )
  sens(
    "levels_mixed",
    "error",
    e1,
    both("E1", right = list(conf_level = 0.9)),
    must = "the risk differences on this sheet mix confidence levels (0.95, 0.9)"
  )
  sens("level_na", "ok", e1, both("E1", list(conf_level = NA_real_), list(conf_level = NA_real_)), spec_arms, check = function(g, it) {
    return(has(g, "Risk difference 95% CI") && has(g, "90% CI"))
  })
  sens("level_study", "ok", e1, both("E1", no_rd, no_rd), spec_arms, check = function(g, it) {
    return(has(g, "Risk difference 90% CI") && has(g, "NNT (90% CI)"))
  })
  sens("irr_zero", "ok", e1, both("E1", list(irr = 0, irr_estimable = FALSE)), check = function(g, it) {
    return(is.na(g[5L, 12L]) && is.na(g[5L, 13L]))
  })
  sens("irr_estimable_na", "ok", e1, both("E1", list(irr_estimable = NA)), check = function(g, it) {
    return(g[5L, 12L] == "0.54")
  })
  sens("irr_small", "ok", e1, both("E1", list(irr = 0.004, irr_lo = 0.001, irr_hi = 0.009)), check = function(g, it) {
    return(g[5L, 12L] == "0.0040" && g[5L, 13L] == "0.0010 to 0.0090")
  })
  sens("ci_bound_zero", "ok", e1, both("E1", list(irr_lo = 0)), check = function(g, it) {
    return(is.na(g[5L, 13L]) && g[5L, 12L] == "0.54")
  })
  sens("duplicate_rows", "ok", e1, rbind(both("E1"), both("E1", list(irr = 0.7))), check = function(g, it) {
    return(g[5L, 12L] == "0.54")
  })
  sens("outcome_na_follow_up_fraction", "ok", ett_of(52.7, outcome = NA_character_), both("E1"), check = function(g, it) {
    return(g[5L, 5L] == "52" && is.na(g[5L, 4L]))
  })
  sens("two_enrollments", "ok", ett_of(c(52, 52), eid = c("01", "02")), rbind(both("E1"), both("E2")), list(enrollments = list(enr("01", "First"), enr("02", NULL, arms = arms))), check = function(g, it) {
    return(identical(unname(g[5:6, 1L]), c("First", "02")) && g[6L, 2L] == "Treated")
  })

  # ---- Formals -------------------------------------------------------------
  fm <- function(f) {
    return(lapply(formals(f), deparse))
  }
  items$formals_assert <- fm(ns$.tte_assert_horizon_rule_current)
  items$formals_sens <- fm(ns$.write_combined_sensitivity)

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
tmp <- tempfile("cc36_golden_q6_")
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
for (k in names(targets)) {
  probe(
    targets[[k]]$file,
    targets[[k]]$header,
    record(k, targets[[k]]$formals)
  )
}
probe(
  "batch_adapter.R",
  ".batch_target <- function(package, symbol, version = NULL) {",
  ".cc36_log(paste('target', symbol))"
)
# The batch targets of the listed test files, with the file that holds each.
batch_targets <- c(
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
  rep(c("assert", "sens"), each = 2L),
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
