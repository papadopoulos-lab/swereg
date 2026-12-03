# Usage: Rscript dev/cc36_golden_q7.R [<current tree>]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 7 of swereg #36 plan 2 splits .tte_spec_columns(),
# .tte_build_exclusion_specs() and tteplan_check_spec() into helpers. This
# script compares the outputs of baseline commit 62f2ba89 with the outputs of
# the current tree. Each tree runs the same driver in its own Rscript process.
#
# The recorded inputs. A recorder process runs the 17 test files of the phase
# list on a probe copy of the baseline tree, which holds the baseline tests.
# The probe copy adds one statement at the start of each target. The statement
# saves the arguments of the call to a file, in every process that runs the
# probe copy, worker processes included. For tteplan_check_spec() it also saves
# the state of the file at the path: absent, a directory, or a file and its
# bytes. For .tte_build_exclusion_specs() it also saves the allocated column
# slots of the skeleton. At the end of the call the probe saves whether the
# call returned or stopped, and the value. For .tte_build_exclusion_specs() it
# also saves the table that the caller passed as `skeleton`. A failed,
# errored or skipped test stops the script. The total of passed expectations
# MUST be 1608, the count of the same files on a clean copy of the baseline.
# A call that has no end record stops the script.
#
# Both drivers replay every saved call, one entry per call. A replay MUST give
# the outcome that the call had in the tests. In the baseline driver it MUST
# also give the value, and for .tte_build_exclusion_specs() the caller's
# skeleton, that the call gave in the tests. tteplan_check_spec() replays a
# file with the same name and bytes, under a path relative to the working
# directory of the driver. The path is the same in both drivers, so no path is
# masked. The baseline driver compares with the tests after it writes the
# replay path in place of the test path. CALLS_PER_FILE counts the calls of
# each test file.
#
# Worker processes. Each process appends a line to a log at three points:
#   - a call of a target,
#   - a dispatch of a batch target,
#   - the start of a batch target.
# The script stops if the test files dispatch a batch target that the
# probe does not know. It stops if a known batch target left no line from a
# worker process, because then the probe did not reach the workers. A call of
# a target in a worker process is saved like any other call and replayed. The
# script stops if the number of saved calls of a process differs from its log
# lines. The measured result is in the lines BATCH_TARGETS, WORKER_CALLS and
# RECORDED_CALLS.
#
# The synthetic inputs. At least one fixture per branch that the tests reach.
# Each fixture is registered with the outcome it MUST have, "ok" or "error".
# An "ok" fixture checks the value of its branch. An "error" fixture names its
# message.
#
# The recorded content.
#   - Every call: its value with every attribute, its visibility, every printed
#     line, and the class and text of every condition.
#   - .tte_build_exclusion_specs(): the table that the caller passed as
#     `skeleton`, after the call: its columns, its key, its values and every
#     attribute.
#   - The formals of the three targets.
#
# No value is masked. The driver drops the .internal.selfref pointer of a
# data.table, as rule 4 of the contract requires, and nothing else of a
# recorded value.
#
# Both drivers run with the JIT compiler off, so that the class of a
# missing-argument error does not depend on the size of a function.
#
# The verdict is FIXTURE_COVERAGE_OK <n fixtures>, then GOLDEN_SAME <n items>
# and exit 0. In the baseline driver, a fixture that misses its outcome prints
# REACH_FAIL and exits 1. A differing item prints its name and exits 1.

args <- commandArgs(TRUE)
repo <- normalizePath(getwd())
current <- normalizePath(if (length(args) >= 1L) args[1] else repo)
expected_passed <- 1608L

# The three targets: the kind of a call, the file, the header line and the
# formals that the probe records.
targets <- list(
  cols = list(
    file = "r6_tteplan_feasibility_coverage.R",
    header = ".tte_spec_columns <- function(spec) {",
    formals = "spec"
  ),
  excl = list(
    file = "tteplan_apply_exclusions.R",
    header = ".tte_build_exclusion_specs <- function(skeleton, spec, enrollment_spec) {",
    formals = c("skeleton", "spec", "enrollment_spec")
  ),
  check = list(
    file = "tteplan_check_spec.R",
    header = "tteplan_check_spec <- function(spec_path) {",
    formals = "spec_path"
  )
)

# ---- The recorder: the inputs of the phase test files ---------------------
recorder <- function(pkg_root, rec_dir, log_file, batch_targets, n_expected) {
  test_root <- file.path(pkg_root, "tests", "testthat")
  batch_targets <- strsplit(batch_targets, ",", fixed = TRUE)[[1L]]
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  setwd(pkg_root)
  calls_of <- function() {
    return(sort(list.files(rec_dir, pattern = "_call[.]rds$")))
  }
  files <- paste0(
    "test-",
    c(
      "feasibility-coverage",
      "only-prior-value",
      "tteplan-global-inclusion",
      "consort-excluded-groups",
      "dt-alloc-registry",
      "isoyear-range",
      "tte_spec",
      "enrollment-id-unique",
      "enrollment-family",
      "follow-up-only-enrollments",
      "horizon-exempt",
      "feasibility-follow-up",
      "min-events-rule-spec",
      "outcome-selecting-exclusion",
      "tteplan-check-spec",
      "spec-design-keys",
      "tteplan-spec-schema"
    ),
    ".R"
  )
  Sys.setenv(NOT_CRAN = "true")
  total <- c(failed = 0L, errored = 0L, skipped = 0L, passed = 0L)
  for (f in files) {
    before <- calls_of()
    res <- NULL
    utils::capture.output(
      res <- as.data.frame(suppressWarnings(suppressMessages(
        testthat::test_file(file.path(test_root, f), reporter = "silent")
      )))
    )
    new <- setdiff(calls_of(), before)
    kinds <- vapply(
      new,
      function(x) readRDS(file.path(rec_dir, x))$kind,
      ""
    )
    cat(
      "CALLS_PER_FILE",
      f,
      paste(
        c("cols", "excl", "check"),
        vapply(
          c("cols", "excl", "check"),
          function(k) sum(kinds == k),
          1L
        )
      ),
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
  if (total[["passed"]] != as.integer(n_expected)) {
    cat(
      "RECORDER_TESTS_TOTAL_WRONG",
      total[["passed"]],
      "expected",
      n_expected,
      "\n"
    )
    quit(status = 1L)
  }
  # The batch targets that the test files dispatch, then the calls in other
  # processes.
  log <- if (file.exists(log_file)) readLines(log_file) else character()
  pid <- sub(" .*$", "", log)
  what <- sub("^[0-9]+ ", "", log)
  used <- sort(unique(sub(
    "^target ",
    "",
    grep("^target ", what, value = TRUE)
  )))
  cat("BATCH_TARGETS", used, "\n")
  if (!identical(used, sort(batch_targets))) {
    cat("BATCH_TARGETS_NOT_PROBED\n")
    quit(status = 1L)
  }
  other <- pid != as.character(Sys.getpid())
  kinds <- c("cols", "excl", "check", batch_targets)
  n <- vapply(kinds, function(k) sum(what[other] == k), 1L)
  cat("WORKER_CALLS", paste(kinds, n), "\n")
  if (any(n[-(1:3)] == 0L)) {
    cat("WORKER_PROBE_NOT_REACHED\n")
    quit(status = 1L)
  }
  # Every target call in the log, in any process, has a saved call and an end
  # record.
  calls <- calls_of()
  per_pid_log <- table(pid[what %in% c("cols", "excl", "check")])
  per_pid_rec <- table(sub("_.*$", "", calls))
  if (
    !identical(
      as.list(per_pid_log)[sort(names(per_pid_log))],
      as.list(per_pid_rec)[sort(names(per_pid_rec))]
    )
  ) {
    cat("RECORD_NOT_EVERY_CALL\n")
    quit(status = 1L)
  }
  ends <- sub("_call[.]rds$", "_after.rds", calls)
  if (!all(file.exists(file.path(rec_dir, ends)))) {
    cat(
      "RECORD_UNFINISHED",
      calls[!file.exists(file.path(rec_dir, ends))],
      "\n"
    )
    quit(status = 1L)
  }
  worker_calls <- sum(sub("_.*$", "", calls) != as.character(Sys.getpid()))
  cat("RECORDED_CALLS", length(calls), "of them in workers", worker_calls, "\n")
  writeLines(calls, file.path(rec_dir, "index.txt"))
}

# ---- The driver ------------------------------------------------------------
driver <- function(pkg_root, rec_dir, out_file, tree, replay_dir, base_root) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  ns <- asNamespace("swereg")
  data.table::setDTthreads(2L)
  # The class of a missing-argument error depends on whether the JIT compiled
  # the function. The JIT compiles a function after some calls, by its size.
  compiler::enableJIT(0L)
  dir.create(replay_dir)
  setwd(replay_dir)
  # Content only. An environment becomes the content of its non-function,
  # non-active bindings. A function becomes its text.
  clean <- function(x) {
    if (is.function(x) || is.language(x)) {
      return(list(text = deparse(x)))
    }
    if (is.environment(x)) {
      stop("an environment in a recorded value")
    }
    if (typeof(x) == "externalptr") {
      stop("an external pointer in a recorded value")
    }
    at <- attributes(x)
    at$.internal.selfref <- NULL
    if (is.list(x)) {
      y <- lapply(seq_along(x), function(i) clean(.subset2(x, i)))
      return(list(list = y, attributes = lapply(at, clean)))
    }
    if (!is.null(at)) {
      attributes(x) <- NULL
      return(list(value = x, attributes = lapply(at, clean)))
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
  # The baseline driver judges reach. The items of the current tree are
  # judged by the comparison with the baseline items.
  reach_fail <- function(tag, msg) {
    if (tree != "base") {
      return(invisible(NULL))
    }
    cat("REACH_FAIL", paste0(tag, ":"), msg, "\n")
    quit(status = 1L)
  }
  items <- list()
  registry <- list()
  produced <- character()
  put <- function(tag, expect, it, extra, must = NULL) {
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
    produced <<- c(produced, tag)
    return(invisible(NULL))
  }
  # unserialize() and readRDS() do not keep the allocated column slots.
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
  # A table with `alloc` allocated column slots, as the caller had it.
  with_alloc <- function(x, alloc) {
    if (is.null(alloc) || !data.table::is.data.table(x)) {
      return(x)
    }
    # A table read from a file holds 0 slots, and the replay keeps that.
    if (alloc >= length(x)) {
      x <- data.table::setalloccol(x, n = alloc - length(x))
    }
    if (data.table::truelength(x) != alloc) {
      stop("cannot allocate ", alloc, " column slots")
    }
    return(x)
  }
  # The file of a tteplan_check_spec() call, at a relative path under the
  # working directory of the driver.
  materialise <- function(dir, file) {
    dir.create(dir)
    rel <- file.path(dir, file$base)
    if (identical(file$state, "file")) {
      writeBin(file$bytes, rel)
    } else if (identical(file$state, "dir")) {
      dir.create(rel)
    } else if (!identical(file$state, "absent")) {
      stop("unknown file state ", file$state)
    }
    return(rel)
  }

  # ---- The recorded calls --------------------------------------------------
  index <- readLines(file.path(rec_dir, "index.txt"))
  for (k in seq_along(index)) {
    r <- readRDS(file.path(rec_dir, index[k]))
    z <- readRDS(file.path(
      rec_dir,
      sub("_call[.]rds$", "_after.rds", index[k])
    ))
    expect <- if (z$ok) "ok" else "error"
    tag <- sprintf("%s_rec_%04d", r$kind, k)
    a <- r$args
    want <- z$value
    if (identical(r$kind, "cols")) {
      it <- run(do.call(ns$.tte_spec_columns, a, quote = TRUE))
      put(tag, expect, it, list(value = clean(it$value)))
    } else if (identical(r$kind, "excl")) {
      a[names(a) != "skeleton"] <- realloc(a[names(a) != "skeleton"])
      a$skeleton <- with_alloc(a$skeleton, r$extra$alloc)
      it <- run(do.call(ns$.tte_build_exclusion_specs, a, quote = TRUE))
      after <- clean(a$skeleton)
      put(tag, expect, it, list(value = clean(it$value), skeleton = after))
      if (tree == "base" && !identical(after, clean(realloc(z$skeleton)))) {
        reach_fail(
          tag,
          paste(
            "the skeleton is not the skeleton of the tests at",
            first_path(after, clean(realloc(z$skeleton)))
          )
        )
      }
    } else {
      if (!is.null(r$extra$file)) {
        rel <- materialise(sprintf("c%04d", k), r$extra$file)
        a$spec_path <- rel
        # The value of the tests, with the replay path in place of the test
        # path.
        if (z$ok) {
          for (j in seq_along(want)) {
            want[[j]] <- gsub(r$extra$file$path, rel, want[[j]], fixed = TRUE)
          }
        }
      }
      it <- run(do.call(ns$tteplan_check_spec, a, quote = TRUE))
      put(tag, expect, it, list(value = clean(it$value)))
    }
    if (
      tree == "base" &&
        z$ok &&
        !identical(clean(realloc(it$value)), clean(realloc(want)))
    ) {
      reach_fail(
        tag,
        paste(
          "the value is not the value of the tests at",
          first_path(clean(realloc(it$value)), clean(realloc(want)))
        )
      )
    }
  }

  # A check that stops is a check that failed.
  shows <- function(check, ...) {
    return(tryCatch(isTRUE(check(...)), error = function(e) FALSE))
  }

  # ---- The synthetic inputs of .tte_spec_columns() -------------------------
  cols <- function(
    tag,
    expect,
    spec,
    check = NULL,
    must = NULL,
    a = list(spec = spec)
  ) {
    tag <- paste0("cols_syn_", tag)
    it <- run(do.call(ns$.tte_spec_columns, a, quote = TRUE))
    put(tag, expect, it, list(value = clean(it$value)), must)
    if (expect == "error" && is.null(must)) {
      stop("fixture ", tag, " names no message")
    }
    if (expect == "ok" && !shows(check, it$value)) {
      reach_fail(tag, "the table does not show the branch")
    }
    return(invisible(NULL))
  }
  imp <- function(...) list(...)
  rule <- function(name, impl) list(name = name, implementation = impl)
  rows_are <- function(v, ...) {
    want <- data.table::data.table(...)
    return(identical(as.list(v), as.list(want)))
  }
  cols("empty", "ok", list(), function(v) {
    return(
      nrow(v) == 0L &&
        identical(
          names(v),
          c("scope", "role", "name", "variable", "column", "level")
        )
    )
  })
  cols(
    "outcome_variable",
    "ok",
    list(outcomes = list(rule("Death", imp(variable = "osd_death")))),
    function(v) {
      return(rows_are(
        v,
        scope = "All",
        role = "Outcome",
        name = "Death",
        variable = "osd_death",
        column = "osd_death",
        level = NA_character_
      ))
    }
  )
  cols(
    "outcome_two_columns",
    "ok",
    list(
      outcomes = list(rule(
        "Any",
        imp(variable = c("osd_a", "osd_b"), variable_combined = "osd_a__osd_b")
      ))
    ),
    function(v) {
      return(
        identical(v$column, c("osd_a", "osd_b")) &&
          all(v$variable == "osd_a__osd_b")
      )
    }
  )
  cols(
    "outcome_list_columns",
    "ok",
    list(outcomes = list(rule("Any", imp(variable = list("osd_a", "osd_b"))))),
    function(v) {
      return(
        identical(v$column, c("osd_a", "osd_b")) && all(v$variable == "osd_a")
      )
    }
  )
  cols(
    "no_column",
    "ok",
    list(outcomes = list(rule("None", imp(window = 52)))),
    function(v) nrow(v) == 0L
  )
  cols(
    "name_null",
    "ok",
    list(outcomes = list(list(implementation = imp(variable = "osd_x")))),
    function(v) {
      return(identical(v$name, "osd_x"))
    }
  )
  cols(
    "source_variable",
    "ok",
    list(
      exclusion_criteria = list(rule(
        "Ex",
        imp(source_variable = c("a", "b"), source_variable_combined = "a__b")
      ))
    ),
    function(v) {
      return(
        identical(v$column, c("a", "b")) &&
          all(v$variable == "a__b") &&
          all(v$role == "Exclusion")
      )
    }
  )
  cols(
    "source_and_variable",
    "ok",
    list(
      exclusion_criteria = list(rule(
        "Ex",
        imp(source_variable = "a", variable = "z")
      ))
    ),
    function(v) {
      return(identical(v$column, "a") && identical(v$variable, "z"))
    }
  )
  cols(
    "value_levels",
    "ok",
    list(
      exclusion_criteria = list(rule(
        "Wash",
        imp(
          source_variable = "rd_tx",
          value = c("x", "y"),
          type = "no_prior_value"
        )
      ))
    ),
    function(v) {
      return(identical(v$level, c("x", "y")))
    }
  )
  cols(
    "value_number",
    "ok",
    list(
      exclusion_criteria = list(rule(
        "Wash",
        imp(source_variable = "rd_n", value = 3)
      ))
    ),
    function(v) {
      return(identical(v$level, "3"))
    }
  )
  cols(
    "inclusion",
    "ok",
    list(
      inclusion_criteria = list(
        isoyears = c(2010, 2020),
        criteria = list(rule("Has", imp(source_variable = "a")))
      )
    ),
    function(v) {
      return(identical(v$role, "Inclusion") && identical(v$scope, "All"))
    }
  )
  cols(
    "inclusion_isoyears_only",
    "ok",
    list(inclusion_criteria = list(isoyears = c(2010, 2020))),
    function(v) nrow(v) == 0L
  )
  spec_conf <- list(
    rare_condition_rule = list(candidates = list("rd_rare", "rd_other")),
    confounders = list(
      rule("Rare", imp(variable = "rd_rare")),
      rule("Plain", imp(variable = "rd_plain")),
      c(
        rule("Cat", imp(variable = "rd_cat", value = "z")),
        list(categories = c("a", "b"))
      ),
      rule("Val", imp(variable = "rd_val", value = c("p", "q"))),
      rule("Nov", imp(source_variable = "rd_src"))
    )
  )
  cols("confounders", "ok", spec_conf, function(v) {
    return(
      identical(v$role[1L], "Confounder (rare-condition candidate)") &&
        identical(v$role[2L], "Confounder") &&
        identical(v[variable == "rd_cat"]$level, c("a", "b")) &&
        identical(v[variable == "rd_val"]$level, c("p", "q")) &&
        identical(v[column == "rd_src"]$variable, NA_character_)
    )
  })
  cols(
    "confounder_empty_categories",
    "ok",
    list(
      confounders = list(c(
        rule("C", imp(variable = "rd_c")),
        list(categories = character(0))
      ))
    ),
    function(v) {
      return(identical(v$level, NA_character_))
    }
  )
  cols(
    "confounder_no_candidates",
    "ok",
    list(confounders = list(rule("C", imp(variable = "rd_c")))),
    function(v) identical(v$role, "Confounder")
  )
  enr <- function(id, ...) c(list(id = id), list(...))
  tx <- function(
    variable,
    iv,
    cv,
    arms = list(intervention = "A", comparator = "B")
  ) {
    return(list(
      arms = arms,
      implementation = list(
        variable = variable,
        intervention_value = iv,
        comparator_value = cv
      )
    ))
  }
  cols(
    "enrollment_treatment",
    "ok",
    list(enrollments = list(enr("01", treatment = tx("rd_tx", "a", "b")))),
    function(v) {
      return(rows_are(
        v,
        scope = c("01", "01"),
        role = "Treatment",
        name = "A vs B",
        variable = "rd_tx",
        column = "rd_tx",
        level = c("a", "b")
      ))
    }
  )
  cols(
    "enrollment_logical",
    "ok",
    list(enrollments = list(enr("01", treatment = tx("rd_on", TRUE, FALSE)))),
    function(v) {
      return(identical(v$level, NA_character_))
    }
  )
  cols(
    "enrollment_no_treatment_variable",
    "ok",
    list(
      enrollments = list(enr(
        "01",
        treatment = list(implementation = list(intervention_value = "a"))
      ))
    ),
    function(v) nrow(v) == 0L
  )
  cols(
    "enrollment_rules",
    "ok",
    list(
      enrollments = list(enr(
        "02",
        additional_inclusion = list(rule("Age", imp(variable = "rd_age"))),
        additional_exclusion = list(rule("Ex", imp(source_variable = "osd_e"))),
        treatment = tx("rd_tx", "a", "b", list(intervention = "Drug"))
      ))
    ),
    function(v) {
      return(
        identical(
          v$role,
          c("Inclusion", "Exclusion", "Treatment", "Treatment")
        ) &&
          all(v$scope == "02") &&
          identical(v$name[3L], "Drug vs ")
      )
    }
  )
  cols(
    "duplicates",
    "ok",
    list(
      outcomes = list(
        rule("O", imp(variable = "a")),
        rule("O", imp(variable = "a"))
      )
    ),
    function(v) nrow(v) == 1L
  )
  cols(
    "order",
    "ok",
    c(
      list(
        outcomes = list(rule("O", imp(variable = "o"))),
        inclusion_criteria = list(
          criteria = list(rule("I", imp(source_variable = "i")))
        ),
        exclusion_criteria = list(rule("E", imp(source_variable = "e")))
      ),
      spec_conf["confounders"],
      list(
        enrollments = list(
          enr("01", treatment = tx("t", "a", "b")),
          enr("02", treatment = tx("t", "a", "c"))
        )
      )
    ),
    function(v) {
      return(
        identical(v$column[1:4], c("o", "i", "e", "rd_rare")) &&
          identical(tail(v$scope, 4L), c("01", "01", "02", "02"))
      )
    }
  )
  cols(
    "outcomes_atomic",
    "error",
    list(outcomes = list("x")),
    must = "$ operator is invalid for atomic vectors"
  )
  cols(
    "enrollment_atomic",
    "error",
    list(enrollments = list("x")),
    must = "$ operator is invalid for atomic vectors"
  )
  cols("missing_spec", "error", a = list(), must = "spec")

  # ---- The synthetic inputs of .tte_build_exclusion_specs() ----------------
  sk_of <- function(spare = 64L) {
    x <- data.table::data.table(
      id = c(1L, 1L, 2L, 2L),
      isoyear = c(2009L, 2010L, 2011L, 2013L),
      rd_age = c(49, 50, 55, 60),
      osd_a = c(FALSE, TRUE, FALSE, FALSE),
      osd_b = c(FALSE, FALSE, TRUE, FALSE),
      rd_x = c(TRUE, FALSE, FALSE, TRUE),
      rd_y = c(FALSE, FALSE, TRUE, TRUE),
      rd_tx = c("a", "b", "a", "b")
    )
    # data.table() allocates 1024 spare slots, and setalloccol() cannot
    # shrink them. A table read back from bytes holds none.
    x <- data.table::setalloccol(unserialize(serialize(x, NULL)), n = spare)
    stopifnot(data.table::truelength(x) == length(x) + spare)
    return(x)
  }
  sv <- function(...) {
    v <- c(...)
    return(list(
      source_variable = v,
      source_variable_combined = paste(v, collapse = "__")
    ))
  }
  base_spec <- function(...) {
    return(c(
      list(
        inclusion_criteria = list(isoyears = c(2010, 2012)),
        enrollments = list(list(id = "01"), list(id = "02"))
      ),
      list(...)
    ))
  }
  excl <- function(
    tag,
    expect,
    spec,
    check = NULL,
    must = NULL,
    sk = sk_of(),
    eid = "01",
    a = list(
      skeleton = sk,
      spec = spec,
      enrollment_spec = list(enrollment_id = eid)
    )
  ) {
    tag <- paste0("excl_syn_", tag)
    it <- run(do.call(ns$.tte_build_exclusion_specs, a, quote = TRUE))
    after <- if (!is.null(a$skeleton)) clean(a$skeleton)
    put(tag, expect, it, list(value = clean(it$value), skeleton = after), must)
    if (expect == "error" && is.null(must)) {
      stop("fixture ", tag, " names no message")
    }
    if (expect == "ok" && !shows(check, it$value, a$skeleton)) {
      reach_fail(tag, "the value does not show the branch")
    }
    return(invisible(NULL))
  }
  gs <- function(v, i) v$grouped_specs[[i]]
  excl("isoyears_only", "ok", base_spec(), function(v, s) {
    return(
      identical(v$eligible_cols, "eligible_isoyears") &&
        identical(v$grouped_specs, list()) &&
        identical(names(v), c("skeleton", "eligible_cols", "grouped_specs")) &&
        identical(v$skeleton$eligible_isoyears, c(FALSE, TRUE, TRUE, FALSE)) &&
        "eligible_isoyears" %in% names(s)
    )
  })
  excl("enrollment_second", "ok", base_spec(), eid = "02", function(v, s) {
    identical(v$eligible_cols, "eligible_isoyears")
  })
  excl(
    "enrollment_absent",
    "error",
    base_spec(),
    eid = "09",
    must = "Enrollment ID '09' not found in spec$enrollments"
  )
  excl(
    "enrollment_no_enrollments",
    "error",
    base_spec()[-2L],
    must = "Enrollment ID '01' not found in spec$enrollments"
  )
  excl(
    "enrollment_id_null",
    "error",
    list(
      inclusion_criteria = list(isoyears = c(2010, 2012)),
      enrollments = list(list(name = "x"))
    ),
    must = "argument is of length zero"
  )
  excl(
    "enrollment_spec_atomic",
    "error",
    base_spec(),
    a = list(skeleton = sk_of(), spec = base_spec(), enrollment_spec = "01"),
    must = "$ operator is invalid for atomic vectors"
  )
  out2 <- list(list(
    name = "Any",
    implementation = list(
      variable = c("osd_a", "osd_b"),
      variable_combined = "osd_a__osd_b"
    )
  ))
  excl("outcome_combined", "ok", base_spec(outcomes = out2), function(v, s) {
    return(
      identical(v$skeleton$osd_a__osd_b, c(FALSE, TRUE, TRUE, FALSE)) &&
        "osd_a__osd_b" %in% names(s)
    )
  })
  excl(
    "outcome_combined_present",
    "ok",
    base_spec(outcomes = out2),
    sk = {
      x <- sk_of()
      x[, osd_a__osd_b := TRUE]
      x
    },
    function(v, s) all(v$skeleton$osd_a__osd_b)
  )
  excl(
    "outcome_combined_no_slot",
    "ok",
    base_spec(outcomes = out2),
    sk = sk_of(0L),
    function(v, s) {
      return(
        "osd_a__osd_b" %in%
          names(v$skeleton) &&
          !"osd_a__osd_b" %in% names(s) &&
          !"eligible_isoyears" %in% names(s)
      )
    }
  )
  excl(
    "outcome_single",
    "ok",
    base_spec(
      outcomes = list(list(
        name = "A",
        implementation = list(variable = "osd_a")
      ))
    ),
    function(v, s) {
      return(identical(
        names(v$skeleton),
        c(names(sk_of()), "eligible_isoyears")
      ))
    }
  )
  has_event <- function(...) {
    list(
      type = "has_event",
      implementation = c(sv(...), list(window_weeks = 52))
    )
  }
  global_inc <- function(...) base_spec()$inclusion_criteria
  excl(
    "global_inclusion",
    "ok",
    c(
      base_spec()[-1L],
      list(
        inclusion_criteria = list(
          isoyears = c(2010, 2012),
          criteria = list(has_event("rd_x"), has_event("rd_x", "rd_y"))
        )
      )
    ),
    function(v, s) {
      return(
        identical(
          v$eligible_cols,
          c(
            "eligible_isoyears",
            "eligible_has_rd_x_52wk",
            "eligible_has_rd_x__rd_y_52wk"
          )
        ) &&
          isTRUE(gs(v, 1L)$negate_final) &&
          identical(v$skeleton$rd_x__rd_y, c(TRUE, FALSE, TRUE, TRUE))
      )
    }
  )
  excl(
    "global_inclusion_washout",
    "ok",
    c(
      base_spec()[-1L],
      list(
        inclusion_criteria = list(
          isoyears = c(2010, 2012),
          criteria = list(list(
            implementation = c(
              sv("rd_tx"),
              list(type = "only_prior_value", value = "a", window_weeks = Inf)
            )
          ))
        )
      )
    ),
    function(v, s) {
      return(
        identical(gs(v, 1L)$type, "windowed_only_obs") &&
          identical(gs(v, 1L)$window_weeks, 99999L)
      )
    }
  )
  enr_with <- function(...) {
    s <- base_spec()
    s$enrollments[[1L]] <- c(list(id = "01"), list(...))
    return(s)
  }
  excl(
    "additional_age",
    "ok",
    enr_with(
      additional_inclusion = list(list(
        type = "age_range",
        min = 50,
        max = 55,
        implementation = list(variable = "rd_age")
      ))
    ),
    function(v, s) {
      return(
        identical(v$eligible_cols, c("eligible_isoyears", "eligible_age")) &&
          identical(v$skeleton$eligible_age, c(FALSE, TRUE, TRUE, FALSE)) &&
          identical(v$grouped_specs, list())
      )
    }
  )
  excl(
    "additional_age_no_slot",
    "ok",
    enr_with(
      additional_inclusion = list(list(
        type = "age_range",
        min = 50,
        max = 55,
        implementation = list(variable = "rd_age")
      ))
    ),
    sk = sk_of(0L),
    function(v, s) {
      return(
        "eligible_age" %in% names(v$skeleton) && !"eligible_age" %in% names(s)
      )
    }
  )
  excl(
    "additional_age_unknown_column",
    "error",
    enr_with(
      additional_inclusion = list(list(
        type = "age_range",
        min = 50,
        max = 55,
        implementation = list(variable = "rd_nope")
      ))
    ),
    must = "age_var 'rd_nope' not found in dt"
  )
  excl(
    "additional_isoyear_range",
    "ok",
    enr_with(
      additional_inclusion = list(list(
        type = "isoyear_range",
        min = 2011,
        max = 2012
      ))
    ),
    function(v, s) {
      return(
        identical(
          v$eligible_cols,
          c("eligible_isoyears", "eligible_isoyears_2011_2012")
        ) &&
          identical(
            v$skeleton$eligible_isoyears_2011_2012,
            c(FALSE, FALSE, TRUE, FALSE)
          )
      )
    }
  )
  excl(
    "additional_has_event",
    "ok",
    enr_with(additional_inclusion = list(has_event("rd_x", "rd_y"))),
    function(v, s) {
      return(
        identical(gs(v, 1L)$col_name, "eligible_has_rd_x__rd_y_52wk") &&
          identical(v$eligible_cols[2L], "eligible_has_rd_x__rd_y_52wk")
      )
    }
  )
  excl(
    "additional_washout",
    "ok",
    enr_with(
      additional_inclusion = list(list(
        name = "W",
        implementation = c(
          sv("rd_tx"),
          list(type = "no_prior_value", value = "b", window_weeks = 26)
        )
      ))
    ),
    function(v, s) {
      return(
        identical(gs(v, 1L)$type, "windowed_no_obs") &&
          identical(gs(v, 1L)$col_name, "eligible_no_rd_tx_26wk")
      )
    }
  )
  excl(
    "additional_unknown",
    "error",
    enr_with(additional_inclusion = list(list(type = "bogus"))),
    must = "Unknown additional_inclusion type: bogus"
  )
  excl(
    "additional_missing_type",
    "error",
    enr_with(additional_inclusion = list(list(name = "x"))),
    must = "Unknown additional_inclusion type: <missing>"
  )
  excl(
    "additional_two_types",
    "error",
    enr_with(additional_inclusion = list(list(type = c("has_event", "x")))),
    must = "Unknown additional_inclusion type: has_eventx"
  )
  ex <- function(window, weeks, ..., type = NULL) {
    return(list(
      name = "E",
      implementation = c(
        sv(...),
        list(window = window, window_weeks = weeks, type = type)
      )
    ))
  }
  excl_rules <- list(
    ex("lifetime_before_and_after_baseline", Inf, "osd_a"),
    ex("lifetime_before_baseline", Inf, "rd_x", "rd_y"),
    ex("52 weeks", 52, "rd_x"),
    ex("200000 weeks", 200000, "rd_y"),
    ex("26 weeks", 26, "rd_tx", type = "no_prior_value"),
    ex("lifetime_before_baseline", Inf, "rd_tx", type = "only_prior_value")
  )
  excl_check <- function(v, s, from = 1L) {
    i <- from:(from + 5L)
    return(
      identical(
        v$eligible_cols[i + 1L],
        c(
          "eligible_no_osd_a_lifetime_before_and_after_baseline",
          "eligible_no_rd_x__rd_y_everbefore",
          "eligible_no_rd_x_52wk",
          "eligible_no_rd_y_2e+05wk",
          "eligible_no_rd_tx_26wk",
          "eligible_only_rd_tx_everbefore"
        )
      ) &&
        identical(
          vapply(v$grouped_specs[i], `[[`, "", "type"),
          c(
            "lifetime",
            "windowed",
            "windowed",
            "windowed",
            "windowed_no_obs",
            "windowed_only_obs"
          )
        ) &&
        identical(v$grouped_specs[[from + 1L]]$window_weeks, 99999L) &&
        identical(v$grouped_specs[[from + 3L]]$window_weeks, 99999L) &&
        identical(v$grouped_specs[[from + 2L]]$window_weeks, 52L) &&
        identical(
          v$grouped_specs[[from]],
          list(
            col_name = "eligible_no_osd_a_lifetime_before_and_after_baseline",
            type = "lifetime",
            source_var = "osd_a"
          )
        )
    )
  }
  excl(
    "global_exclusion",
    "ok",
    base_spec(exclusion_criteria = excl_rules),
    excl_check
  )
  excl(
    "additional_exclusion",
    "ok",
    enr_with(additional_exclusion = excl_rules),
    excl_check
  )
  excl(
    "all_blocks",
    "ok",
    {
      s <- enr_with(
        additional_inclusion = list(
          list(
            type = "age_range",
            min = 50,
            max = 59,
            implementation = list(variable = "rd_age")
          ),
          has_event("rd_y")
        ),
        additional_exclusion = excl_rules
      )
      s$inclusion_criteria$criteria <- list(has_event("rd_x"))
      s$exclusion_criteria <- list(ex("52 weeks", 52, "osd_b"))
      s$outcomes <- out2
      s
    },
    function(v, s) {
      return(
        identical(
          v$eligible_cols[1:5],
          c(
            "eligible_isoyears",
            "eligible_has_rd_x_52wk",
            "eligible_age",
            "eligible_has_rd_y_52wk",
            "eligible_no_osd_b_52wk"
          )
        ) &&
          length(v$grouped_specs) == 9L &&
          excl_check(
            list(
              eligible_cols = v$eligible_cols[-(1:4)],
              grouped_specs = v$grouped_specs[-(1:3)]
            ),
            s
          )
      )
    }
  )
  excl(
    "exclusion_window_null",
    "error",
    base_spec(
      exclusion_criteria = list(list(name = "E", implementation = sv("rd_x")))
    ),
    must = "argument is of length zero"
  )
  excl(
    "exclusion_source_null",
    "ok",
    base_spec(
      exclusion_criteria = list(list(
        name = "E",
        implementation = list(window = "lifetime_before_and_after_baseline")
      ))
    ),
    function(v, s) {
      return(identical(
        gs(v, 1L),
        list(
          col_name = "eligible_no__lifetime_before_and_after_baseline",
          type = "lifetime",
          source_var = NULL
        )
      ))
    }
  )
  excl(
    "exclusion_atomic",
    "error",
    base_spec(exclusion_criteria = list("x")),
    must = "$ operator is invalid for atomic vectors"
  )
  excl(
    "isoyears_missing",
    "error",
    list(enrollments = list(list(id = "01"))),
    must = "'from' must be of length 1"
  )
  excl(
    "skeleton_no_isoyear",
    "error",
    base_spec(),
    sk = data.table::data.table(id = 1L),
    must = "dt must have an 'isoyear' column"
  )
  excl(
    "missing_skeleton",
    "error",
    base_spec(),
    a = list(spec = base_spec(), enrollment_spec = list(enrollment_id = "01")),
    must = "skeleton"
  )
  excl(
    "missing_spec",
    "error",
    NULL,
    a = list(skeleton = sk_of(), enrollment_spec = list(enrollment_id = "01")),
    must = "spec"
  )
  excl(
    "missing_enrollment_spec",
    "error",
    base_spec(),
    a = list(skeleton = sk_of(), spec = base_spec()),
    must = "enrollment_spec"
  )

  # ---- The synthetic inputs of tteplan_check_spec() ------------------------
  valid <- yaml::read_yaml(file.path(
    base_root,
    "tests",
    "testthat",
    "fixtures",
    "spec_3x2x2.yaml"
  ))
  n_check <- 0L
  check <- function(
    tag,
    expect,
    spec = valid,
    check = NULL,
    must = NULL,
    file = "spec_v001.yaml",
    text = NULL,
    bytes = NULL,
    path = NULL,
    a = NULL
  ) {
    tag <- paste0("check_syn_", tag)
    n_check <<- n_check + 1L
    dir <- sprintf("s%04d", n_check)
    dir.create(dir)
    rel <- file.path(dir, file)
    if (!is.null(bytes)) {
      writeBin(bytes, rel)
    } else if (!is.null(text)) {
      writeLines(text, rel)
    } else if (!is.null(spec)) {
      writeLines(yaml::as.yaml(spec), rel)
    }
    if (is.null(a)) {
      a <- list(spec_path = path %||% rel)
    }
    it <- run(do.call(ns$tteplan_check_spec, a, quote = TRUE))
    put(tag, expect, it, list(value = clean(it$value)), must)
    if (expect == "error" && is.null(must)) {
      stop("fixture ", tag, " names no message")
    }
    if (expect == "ok" && !shows(check, it$value, it)) {
      reach_fail(
        tag,
        paste(
          "the rows do not show the branch:",
          paste(it$value$kind, collapse = ", ")
        )
      )
    }
    return(invisible(NULL))
  }
  kinds_are <- function(...) {
    k <- c(...)
    return(function(v, it) identical(v$kind, k))
  }
  edit <- function(f) {
    s <- valid
    return(f(s))
  }
  check("valid", "ok", check = function(v, it) {
    return(
      nrow(v) == 0L &&
        identical(names(v), c("path", "kind", "message")) &&
        isTRUE(it$visible)
    )
  })
  check(
    "guard_number",
    "error",
    a = list(spec_path = 1),
    must = "spec_path must be one file path."
  )
  check(
    "guard_two",
    "error",
    a = list(spec_path = c("a", "b")),
    must = "spec_path must be one file path."
  )
  check(
    "guard_na",
    "error",
    a = list(spec_path = NA_character_),
    must = "spec_path must be one file path."
  )
  check("guard_missing", "error", a = list(), must = "spec_path")
  check("absent", "ok", spec = NULL, check = function(v, it) {
    identical(v$kind, "unreadable") &&
      startsWith(v$message, "Spec file not found: s")
  })
  check("directory", "ok", spec = NULL, path = ".", check = function(v, it) {
    identical(v$message, "Spec path is a directory, not a file: .")
  })
  check(
    "not_utf8",
    "ok",
    bytes = as.raw(c(0x61, 0x3a, 0x20, 0xff, 0x0a)),
    check = function(v, it) {
      startsWith(v$message, "Spec file is not valid UTF-8")
    }
  )
  check("not_yaml", "ok", text = "a: [1, 2", check = function(v, it) {
    startsWith(v$message, "Spec file is not valid YAML: ")
  })
  check(
    "bom",
    "ok",
    bytes = c(as.raw(c(0xEF, 0xBB, 0xBF)), charToRaw(yaml::as.yaml(valid))),
    check = function(v, it) nrow(v) == 0L
  )
  check("no_version_name", "ok", file = "myspec.yaml", check = function(v, it) {
    nrow(v) == 0L
  })
  check(
    "version_mismatch",
    "ok",
    file = "spec_v002.yaml",
    check = kinds_are("version_mismatch")
  )
  check(
    "undeclared_key",
    "ok",
    edit(function(s) {
      s$bogus <- 1
      s
    }),
    check = kinds_are("undeclared_key")
  )
  check(
    "undeclared_and_design",
    "ok",
    edit(function(s) {
      s$bogus <- 1
      s$period_width <- NULL
      s
    }),
    check = kinds_are("undeclared_key", "read_error")
  )
  check(
    "design_only",
    "ok",
    edit(function(s) {
      s$period_width <- NULL
      s
    }),
    check = kinds_are("read_error")
  )
  check(
    "design_two",
    "ok",
    edit(function(s) {
      s$period_width <- 0
      s$admin_censoring_isoyearweek <- NULL
      s
    }),
    check = kinds_are("read_error")
  )
  check(
    "read_error_other",
    "ok",
    edit(function(s) {
      s$enrollments[[1L]]$treatment$implementation$seed <- NULL
      s
    }),
    check = function(v, it) {
      return(
        identical(v$kind, "read_error") &&
          identical(
            v$message,
            "enrollments[1] 'Arm A vs B, age 50-54' is missing treatment$implementation$seed"
          )
      )
    }
  )
  check(
    "read_warning",
    "ok",
    edit(function(s) {
      s$open_questions <- list(list(question = "Is this right?"))
      s
    }),
    check = function(v, it) {
      return(
        nrow(v) == 0L &&
          identical(
            it$conditions[[1L]]$text,
            "1 open question(s) in spec:\n  - Is this right?"
          )
      )
    }
  )
  check(
    "duplicate_id",
    "ok",
    edit(function(s) {
      s$enrollments[[2L]]$id <- "01"
      s
    }),
    check = kinds_are("duplicate_enrollment_id")
  )
  check(
    "invalid_id",
    "ok",
    edit(function(s) {
      s$enrollments[[2L]]$id <- "  "
      s
    }),
    check = kinds_are("invalid_enrollment_id")
  )
  check(
    "invalid_and_duplicate_id",
    "ok",
    edit(function(s) {
      s$enrollments[[2L]]$id <- list("a", "b")
      s$enrollments[[3L]]$id <- "01"
      s
    }),
    check = kinds_are("invalid_enrollment_id", "duplicate_enrollment_id")
  )
  check(
    "outcome_selecting",
    "ok",
    edit(function(s) {
      s$exclusion_criteria[[1L]]$implementation$source_variable <- "osd_a"
      s$exclusion_criteria[[
        1L
      ]]$implementation$window <- "lifetime_before_and_after_baseline"
      s
    }),
    check = kinds_are("outcome_selecting_exclusion")
  )
  check(
    "outcome_selecting_additional",
    "ok",
    edit(function(s) {
      s$enrollments[[3L]]$additional_exclusion <- list(list(
        name = "Ex",
        implementation = list(
          source_variable = list("osd_b", "osd_a"),
          window = "lifetime_before_and_after_baseline"
        )
      ))
      s
    }),
    check = function(v, it) {
      all(v$kind == "outcome_selecting_exclusion") && nrow(v) >= 1L
    }
  )
  check(
    "family_bad",
    "ok",
    edit(function(s) {
      for (i in 1:3) {
        s$enrollments[[i]]$family <- "Main"
      }
      s$enrollments[[2L]]$family <- ""
      s
    }),
    check = kinds_are("enrollment_family")
  )
  check(
    "family_partial",
    "ok",
    edit(function(s) {
      s$enrollments[[1L]]$family <- "Main"
      s
    }),
    check = kinds_are("enrollment_family")
  )
  check(
    "exempt_bad",
    "ok",
    edit(function(s) {
      s$enrollments[[1L]]$minimum_events_rule_exempt <- "yes"
      s
    }),
    check = kinds_are("enrollment_rule_exempt")
  )
  check(
    "exempt_good",
    "ok",
    edit(function(s) {
      s$enrollments[[1L]]$minimum_events_rule_exempt <- TRUE
      s
    }),
    check = function(v, it) nrow(v) == 0L
  )
  check(
    "feasibility_bad",
    "ok",
    edit(function(s) {
      s$feasibility_follow_up_weeks <- -1
      s
    }),
    check = kinds_are("feasibility_follow_up_weeks")
  )
  check(
    "feasibility_good",
    "ok",
    edit(function(s) {
      s$feasibility_follow_up_weeks <- 260
      s
    }),
    check = function(v, it) nrow(v) == 0L
  )
  check(
    "only_bad",
    "ok",
    edit(function(s) {
      s$follow_up[[1L]]$only_enrollments <- list("09")
      s
    }),
    check = kinds_are("follow_up_only_enrollments")
  )
  check(
    "only_good",
    "ok",
    edit(function(s) {
      s$follow_up[[1L]]$only_enrollments <- list("01", "03")
      s
    }),
    check = function(v, it) nrow(v) == 0L
  )
  check(
    "three_kinds",
    "ok",
    edit(function(s) {
      s$enrollments[[2L]]$id <- "01"
      s$bogus <- 1
      s$enrollments[[1L]]$minimum_events_rule_exempt <- 2
      s
    }),
    file = "spec_v003.yaml",
    check = function(v, it) {
      return(identical(
        v$kind,
        c(
          "undeclared_key",
          "duplicate_enrollment_id",
          "version_mismatch",
          "enrollment_rule_exempt"
        )
      ))
    }
  )
  check(
    "found_then_read_error",
    "ok",
    edit(function(s) {
      s$enrollments[[1L]]$minimum_events_rule_exempt <- "yes"
      s$enrollments[[2L]]$treatment$implementation$seed <- NULL
      s
    }),
    check = kinds_are("enrollment_rule_exempt", "read_error")
  )
  check(
    "scalars",
    "ok",
    text = c("study: 3", "enrollments: 4"),
    check = kinds_are("version_mismatch", "read_error")
  )
  check(
    "empty_file",
    "ok",
    text = character(0),
    check = kinds_are("version_mismatch", "read_error")
  )

  # ---- Formals -------------------------------------------------------------
  fm <- function(f) {
    return(lapply(formals(f), deparse))
  }
  items$formals_cols <- fm(ns$.tte_spec_columns)
  items$formals_excl <- fm(ns$.tte_build_exclusion_specs)
  items$formals_check <- fm(ns$tteplan_check_spec)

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
    "FIXTURES",
    tree,
    "ok",
    sum(unlist(registry) == "ok"),
    "error",
    sum(unlist(registry) == "error"),
    "\n"
  )
  qs2::qs_save(list(items = items, registry = registry), out_file)
}

# ---- The processes, then the verdict ------------------------------------
tmp <- tempfile("cc36_golden_q7_")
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
rec_dir <- file.path(tmp, "recorded")
dir.create(rec_dir)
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
# The probe functions, in a file of the probe copy, so that a worker process
# that loads the probe copy has them. .cc36_log() writes each line as one
# string. Two items in one cat() call reach the log as two writes, and the
# writes of two processes then interleave.
probe_code <- function(rec_dir, log_file) {
  .cc36_state <- new.env()
  .cc36_log <- function(kind) {
    cat(paste0(Sys.getpid(), " ", kind, "\n"), file = LOG_FILE, append = TRUE)
  }
  .cc36_rec <- function(kind, fm, env) {
    st <- .cc36_state
    st$n <- if (is.null(st$n)) 1L else st$n + 1L
    id <- file.path(REC_DIR, sprintf("%d_%06d", Sys.getpid(), st$n))
    .cc36_log(kind)
    a <- list()
    for (nm in fm) {
      if (!eval(call("missing", as.name(nm)), env)) {
        a[nm] <- list(get(nm, envir = env))
      }
    }
    extra <- list()
    if (identical(kind, "excl")) {
      if (data.table::is.data.table(a$skeleton)) {
        extra$alloc <- data.table::truelength(a$skeleton)
      }
      st$obj[[id]] <- list(a$skeleton)
    }
    p <- a$spec_path
    if (
      identical(kind, "check") &&
        is.character(p) &&
        length(p) == 1L &&
        !is.na(p)
    ) {
      state <- if (dir.exists(p)) {
        "dir"
      } else if (file.exists(p)) {
        "file"
      } else {
        "absent"
      }
      extra$file <- list(
        path = p,
        base = basename(p),
        state = state,
        bytes = if (state == "file") readBin(p, "raw", file.info(p)$size)
      )
    }
    saveRDS(
      list(kind = kind, args = a, extra = extra),
      paste0(id, "_call.rds")
    )
    do.call(
      on.exit,
      list(
        bquote(.cc36_done(.(id), .(kind), returnValue("cc36-abnormal"))),
        TRUE
      ),
      envir = env
    )
    return(invisible(NULL))
  }
  .cc36_done <- function(id, kind, value) {
    st <- .cc36_state
    ok <- !identical(value, "cc36-abnormal")
    saveRDS(
      list(
        ok = ok,
        value = if (ok) value,
        skeleton = if (identical(kind, "excl")) st$obj[[id]][[1L]]
      ),
      paste0(id, "_after.rds")
    )
    st$obj[[id]] <- NULL
    return(invisible(NULL))
  }
}
code <- deparse(body(probe_code))
code <- code[-c(1L, length(code))]
code <- gsub("REC_DIR", deparse(rec_dir), code, fixed = TRUE)
code <- gsub("LOG_FILE", deparse(log_file), code, fixed = TRUE)
cat(
  code,
  file = file.path(probe_root, "R", "default_n_workers.R"),
  sep = "\n",
  append = TRUE
)
for (k in names(targets)) {
  probe(
    targets[[k]]$file,
    targets[[k]]$header,
    sprintf(
      ".cc36_rec('%s', %s, environment())",
      k,
      paste(deparse(targets[[k]]$formals), collapse = "")
    )
  )
}
probe(
  "batch_adapter.R",
  ".batch_target <- function(package, symbol, version = NULL) {",
  ".cc36_log(paste('target', symbol))"
)
# The batch targets of the listed test files, with the file that holds each.
batch_targets <- c(
  .process_one_batch_snapshot = "pipeline_batch_workers.R",
  .s1a_worker_multi = "tteplan_s1a_worker.R",
  .s1c_worker = "tteplan_s1_workers.R",
  .s1d_worker = "tteplan_s1_workers.R",
  .s1e_worker = "tteplan_s1_workers.R",
  .s2_worker = "tteplan_s2_s3_workers.R",
  .s3_enrollment_worker = "tteplan_s2_s3_workers.R",
  .s3_ett_worker = "tteplan_s2_s3_workers.R"
)
for (k in names(batch_targets)) {
  x <- readLines(file.path(probe_root, "R", batch_targets[[k]]))
  header <- x[startsWith(x, paste0(k, " <- function("))]
  stopifnot(length(header) == 1L)
  probe(batch_targets[[k]], header, sprintf(".cc36_log('%s')", k))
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
st <- system2(
  rscript,
  c(
    shQuote(rec_r),
    shQuote(probe_root),
    shQuote(rec_dir),
    shQuote(log_file),
    shQuote(paste(names(batch_targets), collapse = ",")),
    expected_passed
  )
)
if (st != 0L || !file.exists(file.path(rec_dir, "index.txt"))) {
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
        shQuote(rec_dir),
        shQuote(out[i]),
        names(roots)[i],
        shQuote(file.path(tmp, paste0("replay_", names(roots)[i]))),
        shQuote(base_root)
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
  rep(c("cols", "excl", "check"), each = 2L),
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
