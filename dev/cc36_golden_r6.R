# Usage: Rscript dev/cc36_golden_r6.R [<current tree> [<recording dir>]]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 6 of swereg #36 plan 3 splits five expressions into helpers:
#   - .tte_inclusion_labels() (kind "il")
#   - .copy_cosmetic_spec_fields() (kind "ccf")
#   - .t1_smd_categorical() (kind "smd")
#   - .tte_deviation_boundary() (kind "db")
#   - .build_code_lookup() (kind "bcl")
# This script compares the outputs of baseline commit ea16b682 with the
# outputs of the current tree. Each tree runs the same driver in its own
# Rscript process.
#
# The recorded inputs. A recorder process runs the tests/testthat/test-*.R
# files with NOT_CRAN=true, on a probe copy of the baseline tree. The probe
# copy adds one statement at the start of each target. In every process that
# runs the probe copy, worker processes included, the statement saves:
#   - the arguments of the call,
#   - the random seed, the swereg options and the SWEREG_* environment
#     variables,
#   - the time and the working directory at the start of the call,
#   - each function of six package namespaces whose environment is not that
#     namespace, because a test mock is such a function. The probe of smd
#     does not save these. .t1_smd_categorical() calls base functions only,
#     so no mock of a package namespace can reach it. The baseline driver
#     stops unless codetools::findGlobals() of its body names base
#     functions only.
# At the end of the call the probe saves whether the call returned or
# stopped, the value, and the arguments that the call can change by
# reference. A closure is such an argument, because it changes its own
# environment. No target reads or writes a file, so no directory is saved.
#
# The clock. No value of the five targets carries a time stamp or a run id,
# so every target is checked against the value of its test call. No target
# is checked on outcome only.
#
# The left-out test file. As in phases 2 to 5, the recorder does not run
# test-validation-evidence-version.R. The probe copy edits the estimator file
# R/tte_boundaries.R, and the test then fails on it.
#
# The recorder stops at the first test file with a failed or an errored test.
# After the last file it stops unless the skipped count is exactly 17 and the
# passed total is exactly 13186. These are the counts of the suite at
# ea16b682 without the left-out file.
#
# Worker processes. Each process appends a line to a log at three points:
#   - a call of a target,
#   - a dispatch of a batch target,
#   - the start of a batch target.
# The script stops if the suite dispatches a batch target that the probe does
# not know, or does not dispatch one that it knows. It stops if a known batch
# target left no line from a worker process, because then the probe did not
# reach the workers. It stops if no worker process called il, smd or db,
# which the s1 and s3 batch workers call. It stops if the number of saved
# calls of a process differs from its log lines, or if a saved call has no
# end record. The measured result is in the lines
# BATCH_TARGETS, WORKER_CALLS and RECORDED_CALLS.
#
# The replay. Both drivers replay every saved call, one item per call. Each
# driver loads a copy of its tree at one path, and every file of the copy has
# one fixed modification time. Before a call the driver:
#   1. sets the saved seed, options and environment variables,
#   2. puts back each saved mock whose name the driver holds as a plain
#      namespace function,
#   3. makes Sys.getpid() return the id of the process that made the call,
#      and Sys.time() return the saved time.
# The driver binds each method of a saved R6 object again from its tree, so
# a replay runs the code of the tree. After the call the driver puts the
# state back.
#
# A replay MUST give the outcome that the call had in the tests. In the
# baseline driver, a replay MUST also give the value of the test call, and
# its arguments after the call. That comparison has no mask.
#
# The synthetic inputs. At least one fixture per branch of each target. Each
# fixture is registered with the outcome it MUST have, "ok" or "error". An
# "ok" fixture checks the value of its branch. An "error" fixture names its
# message. A fixture of db reads a recorded call again and changes one
# input. The driver builds the inputs of a fixture of il, ccf, smd or bcl,
# and the call runs with Sys.time() fixed at 2026-01-01 00:00:00 UTC.
#
# The recorded content of each call:
#   - the value with every attribute, and its visibility,
#   - every printed line, and the class and text of every condition,
#   - each argument that is an environment, a data.table or a closure, after
#     the call.
# The formals of the five targets are items too.
#
# The value of bcl is a list of the lookup environment and the closure
# fmt_var. The closure is recorded by what it does: the driver calls it on a
# fixed set of inputs, and records the value, the visibility, the printed
# lines and the conditions of each call. The inputs are each name of the
# lookup, all the names at once, two combined names, unknown names, NA and
# character(0).
#
# Pinned values. Both drivers pin the clock and the process id, so no item
# needs a mask.
#
# Dropped content. As rule 4 of the contract requires, the driver drops the
# .internal.selfref pointer of a data.table. It records an environment by its
# bindings, and a function by its text. A closure argument is recorded by the
# bindings of its environment. The closure fmt_var of a bcl value is
# recorded by its behaviour, as above, and not by its text. An R6 object is
# an environment. Its methods, its active bindings and its .__enclos_env__
# binding are not recorded. The private fields of an R6 object are recorded
# through its .__enclos_env__. Nothing else of a recorded value is dropped.
#
# Both drivers run with the JIT compiler off, so that the class of a
# missing-argument error does not depend on the size of a function.
#
# The optional <recording dir> keeps the recording. When it already holds a
# complete recording, the script checks it and replays it, and does not run
# the suite again. The red proofs use this. Without it, the script records
# into a temporary directory and deletes it.
#
# The verdict is FIXTURE_COVERAGE_OK <n fixtures>, then GOLDEN_SAME <n items>
# and exit 0. In the baseline driver, a fixture that misses its outcome prints
# REACH_FAIL and exits 1. A differing item prints its name and exits 1.

args <- commandArgs(TRUE)
repo <- normalizePath(getwd())
current <- normalizePath(if (length(args) >= 1L) args[1] else repo)
keep_dir <- if (length(args) >= 2L) args[2] else NULL
baseline <- "ea16b682"
expected_passed <- 13186L
expected_skipped <- 17L
# The probe copy edits the estimator file R/tte_boundaries.R. As
# in phases 2 to 4, the recorder leaves this test out, because an edit of an
# estimator file changes the estimator hash.
left_out <- "test-validation-evidence-version.R"


# The five targets: the kind of a call, the file and the header line of the
# probe, and the formals that the probe records. The probe goes after the
# first line from the header on that ends with "{".
targets <- list(
  il = list(
    file = "consort.R",
    header = ".tte_inclusion_labels <- function(spec, enr, fmt_line) {",
    formals = c("spec", "enr", "fmt_line")
  ),
  ccf = list(
    file = "reload_spec.R",
    header = ".copy_cosmetic_spec_fields <- function(old, new) {",
    formals = c("old", "new")
  ),
  smd = list(
    file = "table1.R",
    header = ".t1_smd_categorical <- function(p0, p1) {",
    formals = c("p0", "p1")
  ),
  db = list(
    file = "tte_boundaries.R",
    header = ".tte_deviation_boundary <- function(",
    formals = c(
      "entry_dt", "data_enrolled", "design", "person_id_col", "id_var",
      "n_follow_up_intervals"
    )
  ),
  bcl = list(
    file = "tteplan_spec_summary_sheet.R",
    header = ".build_code_lookup <- function(plan, colorize = FALSE) {",
    formals = c("plan", "colorize")
  )
)
kinds_all <- names(targets)
# The kinds that a worker process MUST call in the recording.
worker_kinds <- c("il", "smd", "db")
# The batch targets, with the file that holds each.
batch_targets <- c(
  .process_one_batch_snapshot = "pipeline_batch_workers.R",
  .rawbatch_write_worker = "pipeline_batch_workers.R",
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

# ---- The recorder: the inputs of the whole suite ---------------------------
recorder <- function(pkg_root, rec_dir, left_out) {
  test_root <- file.path(pkg_root, "tests", "testthat")
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  setwd(pkg_root)
  calls_of <- function() {
    return(sort(list.files(rec_dir, pattern = "_call[.]rds$")))
  }
  kinds_all <- c("il", "ccf", "smd", "db", "bcl")
  files <- sort(basename(Sys.glob(file.path(test_root, "test-*.R"))))
  if (!left_out %in% files) {
    cat("RECORDER_LEFT_OUT_NOT_FOUND", left_out, "\n")
    quit(status = 1L)
  }
  files <- setdiff(files, left_out)
  writeLines(files, file.path(rec_dir, "files.txt"))
  Sys.setenv(NOT_CRAN = "true")
  counts <- list()
  for (f in files) {
    before <- calls_of()
    res <- NULL
    utils::capture.output(
      res <- as.data.frame(suppressWarnings(suppressMessages(
        testthat::test_file(file.path(test_root, f), reporter = "silent")
      )))
    )
    setwd(pkg_root)
    new <- setdiff(calls_of(), before)
    # The progress bars of the tests end without a newline.
    cat("\n")
    kinds <- sub("^[0-9]+_[0-9]+_([a-z0-9]+)_call[.]rds$", "\\1", new)
    cat(
      "CALLS_PER_FILE",
      f,
      paste(
        kinds_all,
        vapply(kinds_all, function(k) sum(kinds == k), 1L)
      ),
      "\n"
    )
    n <- c(
      failed = sum(res$failed),
      errored = sum(res$error),
      skipped = sum(res$skipped),
      passed = sum(res$passed)
    )
    counts[[f]] <- n
    saveRDS(counts, file.path(rec_dir, "tests.rds"))
    cat("TESTS", f, paste(names(n), n), "\n")
    if (nrow(res) == 0L || sum(n[c("failed", "errored")]) > 0L) {
      cat("RECORDER_TESTS_NOT_CLEAN", f, "\n")
      quit(status = 1L)
    }
  }
  return(invisible(NULL))
}

# ---- The checks of a recording ---------------------------------------------
# The function stops unless each of these holds:
#   - every test file ran, with the counts of the baseline,
#   - every batch target reached a worker,
#   - a worker called each kind of `worker_kinds`,
#   - every target call in the log, in any process, has a saved call and an
#     end record.
# It writes the index of the calls.
check_recording <- function(
  rec_dir,
  log_file,
  batch_targets,
  n_passed,
  n_skipped,
  worker_kinds
) {
  cat("\n")
  files <- readLines(file.path(rec_dir, "files.txt"))
  counts <- readRDS(file.path(rec_dir, "tests.rds"))
  if (!identical(names(counts), files)) {
    cat("RECORDER_FILES_NOT_RUN", setdiff(files, names(counts)), "\n")
    quit(status = 1L)
  }
  total <- Reduce(`+`, counts)
  cat(
    paste("TESTS_TOTAL", paste(names(total), total, collapse = " ")),
    "\n",
    sep = ""
  )
  if (total[["failed"]] != 0L || total[["errored"]] != 0L) {
    cat("RECORDER_TESTS_NOT_CLEAN total\n")
    quit(status = 1L)
  }
  if (total[["skipped"]] != n_skipped) {
    cat(
      "RECORDER_TESTS_SKIPPED_WRONG",
      total[["skipped"]],
      "expected",
      n_skipped,
      "\n"
    )
    quit(status = 1L)
  }
  if (total[["passed"]] != n_passed) {
    cat(
      "RECORDER_TESTS_TOTAL_WRONG",
      total[["passed"]],
      "expected",
      n_passed,
      "\n"
    )
    quit(status = 1L)
  }
  # The batch targets that the suite dispatches, then the calls in other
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
    cat(
      "BATCH_TARGETS_NOT_PROBED",
      setdiff(used, batch_targets),
      "NOT_USED",
      setdiff(batch_targets, used),
      "\n"
    )
    quit(status = 1L)
  }
  main_pid <- readLines(file.path(rec_dir, "recorder_pid.txt"))
  other <- pid != main_pid
  kinds <- c(kinds_all, batch_targets)
  n <- vapply(kinds, function(k) sum(what[other] == k), 1L)
  cat("WORKER_CALLS", paste(kinds, n), "\n")
  if (any(n[-seq_along(kinds_all)] == 0L)) {
    cat("WORKER_PROBE_NOT_REACHED\n")
    quit(status = 1L)
  }
  # .tte_inclusion_labels(), .t1_smd_categorical() and
  # .tte_deviation_boundary() run inside batch workers. A recording without
  # a worker call of each did not record what the brief requires.
  if (any(n[worker_kinds] == 0L)) {
    cat("WORKER_KIND_NOT_RECORDED", worker_kinds[n[worker_kinds] == 0L], "\n")
    quit(status = 1L)
  }
  calls <- sort(list.files(rec_dir, pattern = "_call[.]rds$"))
  per_pid_log <- table(pid[what %in% kinds_all])
  per_pid_rec <- table(sub("_.*$", "", calls))
  if (
    !identical(
      as.list(per_pid_log)[sort(names(per_pid_log))],
      as.list(per_pid_rec)[sort(names(per_pid_rec))]
    )
  ) {
    cat("RECORD_NOT_EVERY_CALL\n")
    ids <- union(names(per_pid_log), names(per_pid_rec))
    for (p in ids) {
      nl <- if (p %in% names(per_pid_log)) per_pid_log[[p]] else 0L
      nr <- if (p %in% names(per_pid_rec)) per_pid_rec[[p]] else 0L
      if (nl != nr) {
        cat("  process", p, "log", nl, "saved", nr, "\n")
      }
    }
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
  kind_of <- sub("^[0-9]+_[0-9]+_([a-z0-9]+)_call[.]rds$", "\\1", calls)
  worker_calls <- sub("_.*$", "", calls) != main_pid
  cat(
    "RECORDED_CALLS",
    length(calls),
    "of them in workers",
    sum(worker_calls),
    "by kind",
    paste(kinds_all, vapply(kinds_all, function(k) sum(kind_of == k), 1L)),
    "in workers by kind",
    paste(
      kinds_all,
      vapply(kinds_all, function(k) sum(kind_of == k & worker_calls), 1L)
    ),
    "\n"
  )
  writeLines(calls, file.path(rec_dir, "index.txt"))
  return(invisible(NULL))
}

# ---- The driver ------------------------------------------------------------
driver <- function(pkg_root, rec_dir, out_dir, tree, replay_dir) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  ns <- asNamespace("swereg")
  pkg_root <- normalizePath(pkg_root)
  data.table::setDTthreads(2L)
  # The class of a missing-argument error depends on whether the JIT compiled
  # the function. The JIT compiles a function after some calls, by its size.
  compiler::enableJIT(0L)
  # A mock of a test MAY wrap a function of the probe copy, so its probe
  # statements MAY run in a replay. A function of a namespace finds a name
  # that the namespace lacks in the global environment. There both drivers
  # define the two probe functions as functions that do nothing.
  assign(".cc36_log", function(...) invisible(NULL), envir = globalenv())
  assign(".cc36_rec", function(...) invisible(NULL), envir = globalenv())
  dir.create(replay_dir)
  replay_dir <- normalizePath(replay_dir)
  dir.create(file.path(out_dir, "items"), recursive = TRUE)
  setwd(replay_dir)
  probe_root <- readLines(file.path(rec_dir, "probe_root.txt"))
  # The probe of smd saves no mocks. That is safe only when the body calls
  # base functions only.
  if (tree == "base") {
    g <- codetools::findGlobals(ns$.t1_smd_categorical)
    g <- g[!vapply(g, exists, TRUE, envir = baseenv(), inherits = FALSE)]
    if (length(g)) {
      stop(".t1_smd_categorical() names a non-base function: ", g[1L])
    }
  }
  fns <- list(
    il = ns$.tte_inclusion_labels,
    ccf = ns$.copy_cosmetic_spec_fields,
    smd = ns$.t1_smd_categorical,
    db = ns$.tte_deviation_boundary,
    bcl = ns$.build_code_lookup
  )
  # The value of bcl holds the closure fmt_var. The driver records the
  # closure by what it does on a fixed set of inputs, and every other element
  # of the value as content. Every other value is recorded as content.
  fmt_inputs <- function(lookup) {
    keys <- if (is.environment(lookup)) {
      sort(ls(lookup, all.names = TRUE))
    } else {
      character()
    }
    ins <- list(
      character(0), NA_character_, "cc36_unknown", "cc36_a__cc36_b",
      c("cc36_c", "cc36_d")
    )
    if (length(keys)) {
      ins <- c(
        ins,
        as.list(keys),
        list(keys),
        list(paste(keys[1L], "cc36_unknown", sep = "__")),
        list(paste(utils::head(keys, 2L), collapse = "__"))
      )
    }
    return(ins)
  }
  value_of <- function(kind, v) {
    if (kind != "bcl" || !is.list(v) || !is.function(v[["fmt_var"]])) {
      return(r6_fields(v))
    }
    fmt <- lapply(fmt_inputs(v[["lookup"]]), function(x) {
      it <- run(v[["fmt_var"]](x))
      return(it[c("value", "visible", "errored", "printed", "conditions")])
    })
    return(list(
      names = names(v),
      rest = clean(v[setdiff(names(v), "fmt_var")]),
      fmt = fmt
    ))
  }
  # Content only. An environment becomes the content of its non-function,
  # non-active bindings. A function becomes its text.
  clean <- function(x, seen = list()) {
    if (is.function(x) || is.language(x)) {
      return(list(text = deparse(x)))
    }
    if (is.environment(x)) {
      if (any(vapply(seen, identical, TRUE, x))) {
        return(list(env = "seen"))
      }
      nm <- sort(ls(x, all.names = TRUE))
      nm <- nm[!vapply(nm, function(n) bindingIsActive(n, x), TRUE)]
      nm <- setdiff(nm, ".__enclos_env__")
      nm <- nm[!vapply(nm, function(n) is.function(get(n, envir = x)), TRUE)]
      v <- lapply(nm, function(n) {
        return(clean(get(n, envir = x), c(seen, list(x))))
      })
      names(v) <- nm
      return(list(env = as.character(class(x)), bindings = v))
    }
    if (typeof(x) == "externalptr") {
      stop("an external pointer in a recorded value")
    }
    at <- attributes(x)
    at$.internal.selfref <- NULL
    # setalloccol() moves the names of a data.table to another place among
    # its attributes. So the attributes are recorded in the order of their
    # names.
    if (length(at)) {
      at <- at[order(names(at))]
    }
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
  # The non-function fields of an R6 object: the public fields, and the
  # private fields when the object has any.
  r6_fields <- function(x) {
    if (!inherits(x, "R6")) {
      return(clean(x))
    }
    priv <- x$.__enclos_env__$private
    return(list(
      public = clean(x),
      private = if (is.environment(priv)) clean(priv)
    ))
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
  # An item holds no environment, pointer or function.
  flat <- function(x) {
    if (is.list(x)) {
      return(any(vapply(x, flat, TRUE)))
    }
    return(is.environment(x) || is.function(x) || typeof(x) == "externalptr")
  }
  registry <- list()
  save_item <- function(tag, item) {
    path <- file.path(out_dir, "items", paste0(tag, ".qs2"))
    if (file.exists(path)) {
      stop("duplicate item ", tag)
    }
    if (flat(item)) {
      stop("item ", tag, " holds an environment, a pointer or a function")
    }
    qs2::qs_save(item, path)
    return(invisible(NULL))
  }
  put <- function(tag, expect, it, extra, must = NULL) {
    if (!is.null(registry[[tag]])) {
      stop("duplicate fixture ", tag)
    }
    registry[[tag]] <<- expect
    save_item(
      tag,
      c(it[c("visible", "errored", "printed", "conditions")], extra)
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
    return(invisible(NULL))
  }
  # readRDS() does not keep the allocated column slots of a data.table. A
  # data.table in a list, or in a field of an R6 object, gets them back.
  realloc <- function(x, seen = new.env()) {
    if (data.table::is.data.table(x)) {
      return(data.table::setalloccol(x))
    }
    if (inherits(x, "R6")) {
      key <- data.table::address(x)
      if (!is.null(seen[[key]])) {
        return(x)
      }
      seen[[key]] <- TRUE
      envs <- list(x, x$.__enclos_env__$private)
      for (e in Filter(is.environment, envs)) {
        for (nm in ls(e, all.names = TRUE)) {
          if (bindingIsActive(nm, e) || bindingIsLocked(nm, e)) {
            next
          }
          v <- get(nm, envir = e)
          if (data.table::is.data.table(v) || inherits(v, "R6") ||
            (is.list(v) && !is.data.frame(v))) {
            assign(nm, realloc(v, seen), envir = e)
          }
        }
      }
      return(x)
    }
    if (is.list(x) && !is.data.frame(x)) {
      for (i in seq_along(x)) {
        if (!is.null(x[[i]])) {
          x[[i]] <- realloc(x[[i]], seen)
        }
      }
    }
    return(x)
  }
  # A recorded R6 object holds the methods of the probe copy. Each method of
  # its generator is bound again from the driver tree, so the call runs the
  # code of the tree under test. The same holds for the R6 objects in its
  # fields.
  rebind <- function(x, seen = new.env()) {
    if (!inherits(x, "R6")) {
      return(invisible(NULL))
    }
    key <- data.table::address(x)
    if (!is.null(seen[[key]])) {
      return(invisible(NULL))
    }
    seen[[key]] <- TRUE
    gen <- get0(class(x)[1L], envir = ns, inherits = FALSE)
    enc <- x$.__enclos_env__
    priv <- enc$private
    if (inherits(gen, "R6ClassGenerator")) {
      bind <- function(env, methods) {
        for (nm in names(methods)) {
          if (
            exists(nm, envir = env, inherits = FALSE) &&
              !bindingIsActive(nm, env) &&
              is.function(get(nm, envir = env))
          ) {
            f <- methods[[nm]]
            environment(f) <- enc
            locked <- bindingIsLocked(nm, env)
            if (locked) {
              unlockBinding(nm, env)
            }
            assign(nm, f, envir = env)
            if (locked) {
              lockBinding(nm, env)
            }
          }
        }
        return(invisible(NULL))
      }
      bind(x, gen$public_methods)
      if (is.environment(priv)) {
        bind(priv, gen$private_methods)
      }
    }
    for (e in Filter(is.environment, list(x, priv))) {
      for (nm in ls(e, all.names = TRUE)) {
        if (!bindingIsActive(nm, e)) {
          rebind(get(nm, envir = e), seen)
        }
      }
    }
    return(invisible(NULL))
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
  set_seed <- function(seed) {
    if (is.null(seed)) {
      if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
        rm(".Random.seed", envir = globalenv())
      }
    } else {
      assign(".Random.seed", seed, envir = globalenv())
    }
    return(invisible(NULL))
  }
  # The mocks of a recorded call. A recorded function whose name the driver
  # holds as a plain namespace function is a mock of the test. A name that
  # the driver also holds as a closure of the package is not. Each mock
  # replaces its binding for the one call. Returns the bindings to put back.
  install_mocks <- function(mocks) {
    old <- list()
    for (key in names(mocks)) {
      pkg <- sub("::.*$", "", key)
      nm <- sub("^[^:]*::", "", key)
      nsx <- asNamespace(pkg)
      cur <- get0(nm, envir = nsx, inherits = FALSE)
      if (is.function(cur) && !identical(environment(cur), nsx)) {
        next
      }
      old[[key]] <- list(ns = nsx, nm = nm, had = !is.null(cur), value = cur)
      if (!is.null(cur)) {
        unlockBinding(nm, nsx)
      }
      assign(nm, mocks[[key]], envir = nsx)
      lockBinding(nm, nsx)
    }
    return(old)
  }
  remove_mocks <- function(old) {
    for (o in old) {
      unlockBinding(o$nm, o$ns)
      if (o$had) {
        assign(o$nm, o$value, envir = o$ns)
        lockBinding(o$nm, o$ns)
      } else {
        rm(list = o$nm, envir = o$ns)
      }
    }
    return(invisible(NULL))
  }
  # The swereg options and environment variables of a recorded call, for the
  # one call.
  set_state <- function(rec) {
    old_opt <- options(rec$options)
    env <- unlist(rec$envvars)
    old_env <- Sys.getenv(names(env), unset = NA)
    if (length(env)) {
      do.call(Sys.setenv, as.list(env))
    }
    return(list(options = old_opt, env = old_env))
  }
  reset_state <- function(old) {
    options(old$options)
    for (nm in names(old$env)) {
      if (is.na(old$env[[nm]])) {
        Sys.unsetenv(nm)
      } else {
        do.call(Sys.setenv, stats::setNames(list(old$env[[nm]]), nm))
      }
    }
    return(invisible(NULL))
  }
  # A base function replaced for the one call. Sys.getpid() returns the id
  # of the process that made the call. Sys.time() returns the time at the
  # start of the call. Returns the function to put back.
  set_base <- function(name, value) {
    if (is.null(value)) {
      return(NULL)
    }
    real <- get(name, envir = baseenv())
    unlockBinding(name, baseenv())
    assign(name, function() value, envir = baseenv())
    lockBinding(name, baseenv())
    return(real)
  }
  reset_base <- function(name, real) {
    if (is.null(real)) {
      return(invisible(NULL))
    }
    unlockBinding(name, baseenv())
    assign(name, real, envir = baseenv())
    lockBinding(name, baseenv())
    return(invisible(NULL))
  }
  # The arguments that a call can change by reference: an environment, a
  # data.table, and a closure, which changes its own environment.
  ref_args <- function(a) {
    return(a[vapply(
      a,
      function(v) {
        return(
          is.environment(v) ||
            data.table::is.data.table(v) ||
            (is.function(v) && !is.primitive(v) &&
              !isNamespace(environment(v)))
        )
      },
      TRUE
    )])
  }
  # The content of such an argument after the call. A closure is recorded by
  # the non-function bindings of its environment.
  ref_content <- function(v) {
    if (is.function(v)) {
      return(clean(environment(v)))
    }
    return(r6_fields(v))
  }
  # The fixed time of a synthetic call.
  fixed_time <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")

  # ---- One call of a plain target --------------------------------------------
  # `rec` is the extra record of a recorded call, or NULL for a synthetic
  # call. Returns the replay and the extra content of the item.
  call_plain <- function(kind, a, rec = NULL, pid = NULL) {
    a <- realloc(a)
    for (v in a) {
      rebind(v)
    }
    set_seed(rec$seed)
    mocked <- install_mocks(rec$mocks)
    state <- set_state(rec)
    real_pid <- set_base("Sys.getpid", pid)
    real_time <- set_base("Sys.time", rec$time %||% fixed_time)
    it <- run(do.call(fns[[kind]], a, quote = TRUE))
    reset_base("Sys.time", real_time)
    reset_base("Sys.getpid", real_pid)
    reset_state(state)
    remove_mocks(mocked)
    extra <- list(
      value = value_of(kind, it$value),
      refs = lapply(ref_args(a), ref_content)
    )
    return(list(it = it, extra = extra))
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
    tag <- sprintf("%s_rec_%06d", r$kind, k)
    pid <- as.integer(sub("_.*$", "", index[k]))
    x <- call_plain(r$kind, r$args, r$extra, pid)
    put(tag, expect, x$it, x$extra)
    if (tree != "base") {
      next
    }
    got <- list(
      value = if (!x$it$errored) value_of(r$kind, x$it$value),
      refs = x$extra$refs
    )
    want <- list(
      value = if (z$ok) value_of(r$kind, realloc(z$value)),
      refs = lapply(realloc(z$refs), ref_content)
    )
    if (!identical(got, want)) {
      reach_fail(
        tag,
        paste(
          "the replay is not the call of the tests at",
          first_path(got, want)
        )
      )
    }
  }

  # A check that stops is a check that failed.
  shows <- function(check, ...) {
    return(tryCatch(isTRUE(check(...)), error = function(e) FALSE))
  }
  syn <- function(kind, tag, expect, a, check = NULL, must = NULL,
                  rec = NULL) {
    tag <- paste0(kind, "_syn_", tag)
    x <- call_plain(kind, a, rec)
    put(tag, expect, x$it, x$extra, must)
    if (expect == "error" && is.null(must)) {
      stop("fixture ", tag, " names no message")
    }
    if (expect == "ok" && !shows(check, x$it$value, a)) {
      reach_fail(tag, "the value does not show the branch")
    }
    return(invisible(NULL))
  }
  # ---- The recorded templates of the derived fixtures ----------------------
  # A derived fixture reads a recorded call again and changes one input. So
  # each fixture gets its own copy of the inputs. `template()` returns the
  # first recorded call of `kind`, in index order, for which `keep` holds.
  template <- function(kind, keep) {
    for (f in index[grepl(paste0("_", kind, "_call[.]rds$"), index)]) {
      r <- readRDS(file.path(rec_dir, f))
      z <- readRDS(file.path(rec_dir, sub("_call[.]rds$", "_after.rds", f)))
      if (shows(keep, r, z)) {
        return(f)
      }
    }
    stop("no recorded ", kind, " call for a template")
  }
  fresh <- function(f) {
    return(readRDS(file.path(rec_dir, f)))
  }
  # A fixture that reads a recorded call again and changes one input. `edit`
  # changes the saved call. `check` reads the replay and the saved call.
  rec_syn <- function(kind, f, tag, expect, edit, check = NULL, must = NULL) {
    tag <- paste0(kind, "_syn_", tag)
    r <- edit(fresh(f))
    pid <- as.integer(sub("_.*$", "", f))
    x <- call_plain(kind, r$args, r$extra, pid)
    put(tag, expect, x$it, x$extra, must)
    if (expect == "error" && is.null(must)) {
      stop("fixture ", tag, " names no message")
    }
    if (expect == "ok" && !shows(check, x, r)) {
      reach_fail(tag, "the replay does not show the branch")
    }
    return(invisible(NULL))
  }


  is_out <- function(want) {
    return(function(v, a) identical(v, want))
  }
  # A closure whose environment holds no binding. As an argument it is
  # recorded by the bindings of its environment, so both trees record the
  # same empty environment.
  bare <- function(f) {
    environment(f) <- new.env(parent = baseenv())
    return(f)
  }

  # ---- The synthetic inputs of .tte_inclusion_labels() --------------------
  il <- function(tag, expect, spec, enr = NULL, fmt = ns$.criterion_fmt_line,
                 check = NULL, must = NULL) {
    syn(
      "il",
      tag,
      expect,
      list(spec = spec, enr = enr, fmt_line = fmt),
      check,
      must
    )
  }
  has_event <- function(sv = "osd_x", ww = 52, name = "Prior X",
                        window = "52 weeks") {
    impl <- list(window = window)
    impl["source_variable_combined"] <- list(sv)
    impl["window_weeks"] <- list(ww)
    out <- list(type = "has_event", implementation = impl)
    out["name"] <- list(name)
    return(out)
  }
  washout <- function(type = "no_prior_value", name = NULL) {
    out <- list(implementation = list(
      type = type,
      source_variable_combined = "rx_a",
      window_weeks = 104,
      window = "104 weeks",
      value = 1
    ))
    out["name"] <- list(name)
    return(out)
  }
  global <- function(...) {
    return(list(inclusion_criteria = list(criteria = list(...))))
  }
  added <- function(...) {
    return(list(id = "cc36_enr", additional_inclusion = list(...)))
  }
  isoyears <- list(type = "isoyear_range", min = 2010, max = 2015)
  n_is <- function(n) {
    return(function(v, a) is.character(v) && length(v) == n)
  }
  il("no_criteria", "ok", list(), check = is_out(character()))
  il("criteria_null", "ok", list(inclusion_criteria = list(isoyears = c(
    2010, 2020
  ))), check = is_out(character()))
  il("has_event", "ok", global(has_event()), check = function(v, a) {
    return(
      length(v) == 1L && startsWith(names(v), "eligible_has_osd_x_") &&
        startsWith(v[[1L]], "Prior X")
    )
  })
  il("has_event_no_name", "ok", global(has_event(name = NULL)),
    check = function(v, a) length(v) == 1L && startsWith(v[[1L]], "osd_x"))
  il("washout_no_name", "ok", global(washout()), check = function(v, a) {
    return(
      length(v) == 1L && startsWith(names(v), "eligible_no_rx_a_") &&
        startsWith(v[[1L]], "No prior rx_a equal to 1")
    )
  })
  il("washout_only", "ok", global(washout("only_prior_value", "Only")),
    check = function(v, a) {
      return(
        length(v) == 1L && startsWith(names(v), "eligible_only_rx_a_") &&
          startsWith(v[[1L]], "Only")
      )
    })
  il("lifetime", "ok", global(has_event(
    ww = Inf, window = "lifetime_before_baseline"
  )), check = function(v, a) {
    return(length(v) == 1L && grepl("lifetime before baseline", v[[1L]]))
  })
  il("sv_null", "ok", global(has_event(sv = NULL)), check = is_out(character()))
  il("sv_empty", "ok", global(has_event(sv = "")), check = is_out(character()))
  il("ww_null", "ok", global(has_event(ww = NULL)), check = is_out(character()))
  il("ww_text", "ok", global(has_event(ww = "52")), check = is_out(character()))
  il("ww_two", "ok", global(has_event(ww = c(52, 104))),
    check = is_out(character()))
  il("sv_two", "error", global(has_event(sv = c("osd_x", "osd_y"))),
    must = "'length = 2' in coercion to 'logical(1)'")
  il("skip_then_keep", "ok", global(has_event(sv = NULL), washout()),
    check = n_is(1L))
  il("duplicate", "ok", global(has_event(), has_event(name = "Again")),
    check = function(v, a) length(v) == 1L && startsWith(v[[1L]], "Again"))
  il("additional_rule", "ok", list(), added(has_event(sv = "osd_y")),
    check = function(v, a) {
      return(length(v) == 1L && startsWith(names(v), "eligible_has_osd_y_"))
    })
  il("additional_other_type", "ok", list(), added(
    list(type = "age_range", min = 18, max = 65),
    list(name = "cc36 no type")
  ), check = is_out(character()))
  il("isoyear_range", "ok", list(), added(isoyears), check = function(v, a) {
    return(
      identical(names(v), "eligible_isoyears_2010_2015") &&
        grepl("2010 - 2015", v[[1L]], fixed = TRUE)
    )
  })
  il("all_three", "ok", global(has_event()), added(
    isoyears,
    washout("only_prior_value")
  ), check = function(v, a) {
    return(length(v) == 3L && names(v)[3L] == "eligible_isoyears_2010_2015")
  })
  il("enr_without_additional", "ok", global(has_event()),
    list(id = "cc36_enr"), check = n_is(1L))
  il("fmt_two_values", "ok", global(has_event()), NULL,
    bare(function(name, window_line) c(name, window_line)),
    check = n_is(1L),
    must = "number of items to replace is not a multiple of replacement length")
  il("isoyear_fmt_two_values", "ok", list(), added(isoyears),
    bare(function(name, window_line) c(name, window_line)),
    check = n_is(1L),
    must = "number of items to replace is not a multiple of replacement length")
  il("fmt_error", "error", global(has_event()), NULL,
    bare(function(name, window_line) stop("cc36 fmt_line")),
    must = "cc36 fmt_line")
  il("fmt_name_only", "ok", global(has_event()), added(isoyears),
    bare(function(name, window_line) name),
    check = function(v, a) {
      return(identical(unname(v), c("Prior X", "Outside of enrollment study years")))
    })

  # ---- The synthetic inputs of .copy_cosmetic_spec_fields() ----------------
  ccf <- function(tag, old, new, check) {
    syn("ccf", tag, "ok", list(old = old, new = new), check)
  }
  spec0 <- function() {
    return(list(
      study = list(
        title = "T", description = "D", principal_investigator = "P",
        design = "X",
        implementation = list(date = "2025-01-01", status = "draft",
                              version = "v1")
      ),
      outcomes = list(
        list(name = "O1", description = "d1", role = "primary",
             implementation = list(variable = "o1")),
        list(name = "O2", implementation = list(variable = "o2"))
      ),
      confounders = list(list(
        name = "C", rationale = "r", implementation = list(variable = "c1")
      )),
      subgroups = list(list(name = "S", implementation = list(variable = "s1"))),
      standing_methods = list(a = 1),
      target_trial = list(b = 2),
      open_questions = list("q"),
      enrollments = list(list(
        id = "e1", name = "E", treatment = list(
          description = "t", name = "tn",
          arms = list(intervention = "I", comparator = "C")
        )
      )),
      min_expected_events_per_arm_per_year = 5
    ))
  }
  drop <- function(x, nm) {
    x[nm] <- NULL
    return(x)
  }
  edit_new <- function(fun) {
    n <- spec0()
    return(fun(n))
  }
  same <- function(field, value) {
    return(function(v, a) identical(v[[field]], value))
  }
  ccf("identical", spec0(), spec0(), function(v, a) identical(v, a$old))
  ccf("study_title", spec0(), edit_new(function(n) {
    n$study$title <- "T2"
    return(n)
  }), function(v, a) identical(v$study$title, "T2"))
  ccf("study_design_removed", spec0(), edit_new(function(n) {
    n$study$design <- NULL
    return(n)
  }), function(v, a) !"design" %in% names(v$study))
  ccf("study_status", spec0(), edit_new(function(n) {
    n$study$implementation$status <- "final"
    n$study$implementation$version <- "v9"
    return(n)
  }), function(v, a) {
    return(
      identical(v$study$implementation$status, "final") &&
        identical(v$study$implementation$version, "v1")
    )
  })
  ccf("study_date_removed", spec0(), edit_new(function(n) {
    n$study$implementation$date <- NULL
    return(n)
  }), function(v, a) !"date" %in% names(v$study$implementation))
  ccf("old_study_null", drop(spec0(), "study"), spec0(),
    function(v, a) identical(v$study$title, "T"))
  ccf("outcome_name", spec0(), edit_new(function(n) {
    n$outcomes[[2L]]$name <- "O2b"
    n$outcomes[[2L]]$role <- "secondary"
    n$outcomes[[1L]]$implementation$variable <- "o9"
    return(n)
  }), function(v, a) {
    return(
      identical(v$outcomes[[2L]]$role, "secondary") &&
        identical(v$outcomes[[1L]]$implementation$variable, "o1")
    )
  })
  ccf("outcome_extra", spec0(), edit_new(function(n) {
    n$outcomes[[3L]] <- list(name = "O3")
    n$outcomes[[1L]]$description <- NULL
    return(n)
  }), function(v, a) {
    return(length(v$outcomes) == 2L && is.null(v$outcomes[[1L]]$description))
  })
  ccf("outcomes_null", drop(spec0(), "outcomes"), spec0(),
    function(v, a) is.null(v$outcomes))
  ccf("confounder_and_subgroup", spec0(), edit_new(function(n) {
    n$confounders[[1L]]$rationale <- "r2"
    n$subgroups[[1L]]$name <- "S2"
    return(n)
  }), function(v, a) {
    return(
      identical(v$confounders[[1L]]$rationale, "r2") &&
        identical(v$subgroups[[1L]]$name, "S2")
    )
  })
  ccf("standing_methods_added", drop(spec0(), "target_trial"),
    edit_new(function(n) {
      n$standing_methods <- list(a = 2)
      return(n)
    }), function(v, a) {
      return(
        identical(v$standing_methods, list(a = 2)) &&
          identical(utils::tail(names(v), 1L), "target_trial")
      )
    })
  ccf("open_questions_removed", spec0(), edit_new(function(n) {
    n$open_questions <- NULL
    return(n)
  }), function(v, a) !"open_questions" %in% names(v))
  ccf("enrollment_labels", spec0(), edit_new(function(n) {
    n$enrollments[[1L]]$name <- "E2"
    n$enrollments[[1L]]$treatment$arms$comparator <- "C2"
    return(n)
  }), function(v, a) {
    return(
      identical(v$enrollments[[1L]]$name, "E2") &&
        identical(v$enrollments[[1L]]$treatment$arms$comparator, "C2")
    )
  })
  ccf("min_events", spec0(), edit_new(function(n) {
    n$min_expected_events_per_arm_per_year <- 10
    return(n)
  }), same("min_expected_events_per_arm_per_year", 10))
  ccf("min_events_absent_in_old",
    drop(spec0(), "min_expected_events_per_arm_per_year"), spec0(),
    function(v, a) {
      return(
        identical(v$min_expected_events_per_arm_per_year, 5) &&
          identical(utils::tail(names(v), 1L),
                    "min_expected_events_per_arm_per_year")
      )
    })
  ccf("min_events_absent_in_new", spec0(),
    drop(spec0(), "min_expected_events_per_arm_per_year"),
    function(v, a) !"min_expected_events_per_arm_per_year" %in% names(v))
  ccf("both_empty", list(), list(), function(v, a) identical(v, list()))
  ccf("old_null", NULL, spec0(), function(v, a) {
    return(identical(v$study$title, "T") && is.list(v))
  })

  # ---- The synthetic inputs of .t1_smd_categorical() ----------------------
  smd <- function(tag, expect, p0, p1, check = NULL, must = NULL,
                  rec = NULL) {
    syn("smd", tag, expect, list(p0 = p0, p1 = p1), check, must, rec)
  }
  is_na <- function(v, a) identical(v, NA_real_)
  finite <- function(v, a) is.numeric(v) && length(v) == 1L && is.finite(v)
  smd("length_differs", "ok", c(0.4, 0.6), c(0.2, 0.3, 0.5), is_na)
  smd("one_level", "ok", 1, 1, is_na)
  smd("no_level", "ok", numeric(0), numeric(0), is_na)
  smd("na_p0", "ok", c(NA, 0.6), c(0.4, 0.6), is_na)
  smd("na_p1", "ok", c(0.4, 0.6), c(0.4, NA), is_na)
  smd("two_levels", "ok", c(a = 0.3, b = 0.7), c(a = 0.5, b = 0.5),
    function(v, a) identical(names(v), "a") && is.finite(v))
  smd("two_levels_equal", "ok", c(0.3, 0.7), c(0.3, 0.7),
    function(v, a) identical(v, 0))
  smd("two_levels_denom_zero", "ok", c(1, 0), c(1, 0), is_na)
  smd("two_levels_denom_nan", "ok", c(2, -1), c(0.5, 0.5), is_na,
    must = "NaNs produced")
  smd("three_levels", "ok", c(0.2, 0.3, 0.5), c(0.3, 0.3, 0.4), finite)
  smd("four_levels_named", "ok", c(a = 0.1, b = 0.2, c = 0.3, d = 0.4),
    c(a = 0.4, b = 0.3, c = 0.2, d = 0.1),
    function(v, a) finite(v, a) && is.null(names(v)))
  smd("singular", "ok", c(0, 0.5, 0.5), c(0, 0.4, 0.6), finite)
  smd("singular_no_mass", "ok", c(0, 0.5, 0.5), c(0, 0.4, 0.6), is_na,
    rec = list(mocks = list(
      "base::requireNamespace" = function(package, ...) FALSE
    )))
  smd("negative_quadratic_form", "ok", c(-0.2, 0.1, 1.1), c(0.7, 1.7, -1.4),
    is_na)
  smd("infinite", "ok", c(Inf, 0, 0), c(0.2, 0.3, 0.5), is_na)

  # ---- The synthetic inputs of .build_code_lookup() -----------------------
  bcl <- function(tag, expect, a, check = NULL, must = NULL) {
    syn("bcl", tag, expect, a, check, must)
  }
  code_reg <- function(n = 2L) {
    return(utils::head(data.table::data.table(
      generated_columns = c("osd_a, osd_b", "rx_c"),
      codes = c("F32, F33", "N06A"),
      label = c("Depression", "Antidepressants")
    ), n))
  }
  fmt_is <- function(input, want) {
    return(function(v, a) identical(v$fmt_var(input), want))
  }
  bcl("plain", "ok", list(plan = list(code_registry = code_reg())),
    fmt_is("osd_a__rx_c", "osd_a__rx_c <- F32, F33 (Depression) + N06A (Antidepressants)"))
  bcl("plain_unknown", "ok", list(plan = list(code_registry = code_reg()),
    colorize = FALSE), fmt_is(c("zz", "rx_c"), "zz + rx_c <- N06A (Antidepressants)"))
  bcl("colour", "ok", list(plan = list(code_registry = code_reg()),
    colorize = TRUE), function(v, a) {
      return(
        identical(v$fmt_var("rx_c"), paste0(
          "\033[36mrx_c\033[0m <- \033[95mN06A (Antidepressants)\033[0m"
        )) &&
          identical(v$fmt_var("zz"), "\033[92mzz\033[0m") &&
          grepl(" + zz", v$fmt_var("osd_b__zz"), fixed = TRUE)
      )
    })
  bcl("registry_null", "ok", list(plan = list(), colorize = TRUE),
    function(v, a) is.null(v$lookup) && identical(v$fmt_var("rx_c"), "rx_c"))
  bcl("registry_null_plain", "ok", list(plan = list()),
    function(v, a) is.null(v$lookup) && identical(v$fmt_var("a__b"), "a__b"))
  bcl("registry_empty", "ok", list(plan = list(code_registry = code_reg(0L))),
    function(v, a) is.null(v$lookup))
  bcl("plan_null", "ok", list(plan = NULL),
    function(v, a) is.null(v$lookup))
  bcl("colorize_na", "error", list(plan = list(code_registry = code_reg()),
    colorize = NA), must = "missing value where TRUE/FALSE needed")
  bcl("registry_not_table", "error", list(plan = list(code_registry = "x")),
    must = "missing value where TRUE/FALSE needed")

  # ---- The synthetic inputs of .tte_deviation_boundary() ------------------
  # The template: the recorded call with the fewest enrolled person-trials
  # that returned a table, with both arms, a logical treatment column and
  # tolerances of 0 weeks. Ties go to the first call in index order.
  db_ok <- function(r, z) {
    a <- r$args
    tx <- a$design$time_treatment_var
    return(
      z$ok && data.table::is.data.table(z$value) &&
        length(unique(a$entry_dt$baseline_tx)) == 2L &&
        is.logical(a$data_enrolled[[tx]]) &&
        identical(as.integer(a$design$intervention_tolerance_weeks), 0L) &&
        identical(as.integer(a$design$comparator_tolerance_weeks), 0L)
    )
  }
  f_db <- NULL
  best <- Inf
  for (f in index[grepl("_db_call[.]rds$", index)]) {
    r <- fresh(f)
    z <- readRDS(file.path(rec_dir, sub("_call[.]rds$", "_after.rds", f)))
    if (shows(db_ok, r, z) && nrow(r$args$entry_dt) < best) {
      f_db <- f
      best <- nrow(r$args$entry_dt)
    }
  }
  if (is.null(f_db)) {
    stop("no recorded db call for a template")
  }
  db_edit <- function(fun) {
    return(function(r) {
      a <- r$args
      a$entry_dt <- data.table::copy(a$entry_dt)
      a$data_enrolled <- data.table::copy(a$data_enrolled)
      r$args <- fun(a)
      return(r)
    })
  }
  # The treatment of every week of the first `n` persons of the data is
  # reversed. Each person-trial of those persons is then discordant from its
  # first week.
  flip <- function(a, n = 5L) {
    pid <- a$data_enrolled[[a$person_id_col]]
    tx <- a$design$time_treatment_var
    rows <- which(pid %in% utils::head(unique(pid), n))
    data.table::set(
      a$data_enrolled,
      i = rows,
      j = tx,
      value = !a$data_enrolled[[tx]][rows]
    )
    return(a)
  }
  weeks_of <- function(x) x$it$value$weeks_to_protocol_deviation
  is_null_value <- function(x, r) is.null(x$it$value) && x$it$visible
  some_hit <- function(x, r) any(!is.na(weeks_of(x)))
  no_hit <- function(x, r) {
    w <- weeks_of(x)
    return(length(w) > 0L && all(is.na(w)))
  }
  db <- function(tag, expect, fun, check = NULL, must = NULL) {
    rec_syn("db", f_db, tag, expect, db_edit(fun), check, must)
  }
  db("recorded", "ok", identity, function(x, r) {
    return(data.table::is.data.table(x$it$value) && x$it$visible)
  })
  db("observed_var_null", "ok", function(a) {
    a$design$observed_var <- NULL
    return(a)
  }, is_null_value)
  db("treatment_var_null", "ok", function(a) {
    a$design$time_treatment_var <- NULL
    return(a)
  }, is_null_value)
  db("treatment_var_absent", "ok", function(a) {
    a$design$time_treatment_var <- "cc36_absent"
    return(a)
  }, is_null_value)
  db("no_isoyearweek", "ok", function(a) {
    data.table::set(a$data_enrolled, j = "isoyearweek", value = NULL)
    return(a)
  }, is_null_value)
  db("no_person_trial", "ok", function(a) {
    a$entry_dt <- a$entry_dt[0L]
    return(a)
  }, is_null_value)
  db("flipped", "ok", flip, some_hit)
  db("flipped_tolerance_2", "ok", function(a) {
    a <- flip(a)
    a$design$intervention_tolerance_weeks <- 2L
    a$design$comparator_tolerance_weeks <- 2L
    return(a)
  }, some_hit)
  db("flipped_no_qualifying_run", "ok", function(a) {
    a <- flip(a)
    a$design$intervention_tolerance_weeks <- 100000L
    a$design$comparator_tolerance_weeks <- 100000L
    return(a)
  }, no_hit)
  # The recorded call has a boundary after the landmark. A span of 0 weeks
  # sets it to NA.
  db("span_0", "ok", function(a) {
    a$n_follow_up_intervals <- 0L
    return(a)
  }, no_hit)
  db("treatment_na", "ok", function(a) {
    tx <- a$design$time_treatment_var
    data.table::set(a$data_enrolled, i = which(seq_len(nrow(a$data_enrolled)) %% 3L == 0L),
                    j = tx, value = NA)
    return(a)
  }, some_hit)
  db("one_arm", "ok", function(a) {
    a <- flip(a)
    data.table::set(a$entry_dt, j = "baseline_tx", value = TRUE)
    return(a)
  }, some_hit)
  db("all_concordant", "ok", function(a) {
    data.table::set(a$entry_dt, j = "baseline_tx", value = TRUE)
    data.table::set(a$data_enrolled, j = a$design$time_treatment_var,
                    value = TRUE)
    return(a)
  }, no_hit)
  db("observed_column", "ok", function(a) {
    a <- flip(a)
    n <- nrow(a$data_enrolled)
    data.table::set(a$data_enrolled, j = "cc36_obs",
                    value = seq_len(n) %% 5L != 0L)
    a$design$observed_var <- list(column = "cc36_obs")
    return(a)
  }, some_hit)
  db("isoyearweek_na", "ok", function(a) {
    a <- flip(a)
    iyw <- a$data_enrolled[["isoyearweek"]]
    iyw[seq_along(iyw) %% 7L == 0L] <- NA
    data.table::set(a$data_enrolled, j = "isoyearweek", value = iyw)
    return(a)
  }, some_hit)
  # A tolerance of NULL is integer(0) after as.integer(). No week of that
  # arm qualifies, so only the comparator arm gives a boundary.
  db("tolerance_null", "ok", function(a) {
    a <- flip(a)
    a$design$intervention_tolerance_weeks <- NULL
    return(a)
  }, some_hit)
  # ---- Formals ---------------------------------------------------------------
  fm <- function(f) {
    return(lapply(formals(f), deparse))
  }
  save_item("formals", lapply(fns, fm))

  if (!all(file.exists(file.path(
    out_dir,
    "items",
    paste0(names(registry), ".qs2")
  )))) {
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
  saveRDS(registry, file.path(out_dir, "registry.rds"))
}

# ---- The processes, then the verdict ---------------------------------------
tmp <- tempfile("cc36_golden_r6_")
dir.create(tmp)
base_root <- file.path(tmp, "base")
dir.create(base_root)
st <- system2(
  "sh",
  c(
    "-c",
    shQuote(sprintf(
      "git -C %s archive %s | tar -x -C %s",
      shQuote(repo),
      baseline,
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
rscript <- file.path(R.home("bin"), "Rscript")

rec_dir <- if (is.null(keep_dir)) file.path(tmp, "recorded") else keep_dir
reuse <- !is.null(keep_dir) && file.exists(file.path(keep_dir, "complete"))
log_file <- file.path(rec_dir, "workers.log")
if (reuse) {
  cat("RECORDING_REUSED", rec_dir, "\n")
} else {
  if (dir.exists(rec_dir) && length(list.files(rec_dir))) {
    stop("the recording dir is not empty and holds no complete recording")
  }
  dir.create(rec_dir, showWarnings = FALSE, recursive = TRUE)
  rec_dir <- normalizePath(rec_dir)
  log_file <- file.path(rec_dir, "workers.log")
  # The probe copy of the baseline tree. It lives in the recording dir, so a
  # path of a test into the probe copy stays valid while the drivers run.
  # `probe` adds one statement after the only line of `file` that starts the
  # header of the function.
  probe_root <- file.path(rec_dir, "probe")
  dir.create(probe_root)
  stopifnot(file.copy(
    list.files(base_root, full.names = TRUE, all.files = TRUE, no.. = TRUE),
    probe_root,
    recursive = TRUE
  ))
  writeLines(normalizePath(probe_root), file.path(rec_dir, "probe_root.txt"))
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
  # The probe functions, in a file of the probe copy, so that a worker
  # process that loads the probe copy has them. .cc36_log() writes each line
  # as one string. Two items in one cat() call reach the log as two writes,
  # and the writes of two processes then interleave.
  probe_code <- function() {
    .cc36_state <- new.env()
    .cc36_log <- function(kind) {
      cat(paste0(Sys.getpid(), " ", kind, "\n"), file = LOG_FILE, append = TRUE)
    }
    # The bindings that a test replaced with testthat::local_mocked_bindings().
    # A function of a package namespace has that namespace as its
    # environment. A function with another environment is a mock, or a
    # function that the package builds in a closure. The driver tells the two
    # apart.
    .cc36_mocks <- function() {
      out <- list()
      pkgs <- c("swereg", "qs2", "survey", "parallel", "batchit", "progressr")
      for (pkg in pkgs[vapply(pkgs, isNamespaceLoaded, TRUE)]) {
        nsx <- asNamespace(pkg)
        for (nm in ls(nsx, all.names = TRUE)) {
          f <- get(nm, envir = nsx)
          if (
            is.function(f) &&
              !is.primitive(f) &&
              !identical(environment(f), nsx)
          ) {
            out[[paste0(pkg, "::", nm)]] <- f
          }
        }
      }
      return(out)
    }
    .cc36_rec <- function(kind, fm, env) {
      # The count lives in an option, because a worker process MAY load the
      # package again for a new task. A count in the namespace then starts
      # again at 1, and a new call overwrites the files of an earlier one.
      n <- getOption("cc36_n", 0L) + 1L
      options(cc36_n = n)
      id <- file.path(REC_DIR, sprintf("%d_%06d_%s", Sys.getpid(), n, kind))
      .cc36_log(kind)
      a <- list()
      for (nm in fm) {
        if (!eval(call("missing", as.name(nm)), env)) {
          a[nm] <- list(get(nm, envir = env))
        }
      }
      extra <- list(
        seed = get0(".Random.seed", envir = globalenv(), inherits = FALSE),
        options = options()[grep("^swereg", names(options()))],
        envvars = as.list(Sys.getenv()[grep("^SWEREG", names(Sys.getenv()))]),
        # .t1_smd_categorical() calls base functions only. See the header.
        mocks = if (kind == "smd") list() else .cc36_mocks(),
        time = Sys.time(),
        cwd = getwd()
      )
      # The arguments that the call can change by reference, for the end
      # record. A closure changes its own environment.
      refs <- a[vapply(
        a,
        function(v) {
          is.environment(v) ||
            data.table::is.data.table(v) ||
            (is.function(v) && !is.primitive(v) &&
              !isNamespace(environment(v)))
        },
        TRUE
      )]
      .cc36_state[[id]] <- list(refs = refs)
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
      ok <- !identical(value, "cc36-abnormal")
      st <- .cc36_state[[id]]
      rm(list = id, envir = .cc36_state)
      keep <- ok
      saveRDS(
        list(ok = ok, value = if (keep) value, refs = st$refs),
        paste0(id, "_after.rds")
      )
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
  # The formals reach the probe statement as two halves of each name, joined
  # with paste0(), as in phase 5. Then no probe statement adds a line that
  # names a formal to a source-reading test.
  fm_text <- function(k) {
    fm <- targets[[k]]$formals
    cut <- nchar(fm) %/% 2L
    return(sprintf(
      "paste0(%s, %s)",
      paste(deparse(substr(fm, 1L, cut)), collapse = ""),
      paste(deparse(substring(fm, cut + 1L)), collapse = "")
    ))
  }
  for (k in kinds_all) {
    probe(
      targets[[k]]$file,
      targets[[k]]$header,
      sprintf(".cc36_rec('%s', %s, environment())", k, fm_text(k))
    )
  }
  probe(
    "batch_adapter.R",
    ".batch_target <- function(package, symbol, version = NULL) {",
    ".cc36_log(paste('target', symbol))"
  )
  for (k in names(batch_targets)) {
    x <- readLines(file.path(probe_root, "R", batch_targets[[k]]))
    header <- x[startsWith(x, paste0(k, " <- function("))]
    stopifnot(length(header) == 1L)
    probe(batch_targets[[k]], header, sprintf(".cc36_log('%s')", k))
  }
  rec_r <- script(
    "recorder",
    recorder,
    c(
      paste0(
        "writeLines(as.character(Sys.getpid()), ",
        "file.path(a[2], 'recorder_pid.txt'))"
      ),
      "do.call(recorder, as.list(a))"
    )
  )
  st <- system2(
    rscript,
    c(
      shQuote(rec_r),
      shQuote(probe_root),
      shQuote(rec_dir),
      shQuote(left_out)
    )
  )
  if (st != 0L) {
    cat("RECORDER_FAILED\n")
    quit(status = 1L)
  }
}
check_recording(
  rec_dir,
  log_file,
  names(batch_targets),
  expected_passed,
  expected_skipped,
  worker_kinds
)
if (!reuse && !is.null(keep_dir)) {
  invisible(file.create(file.path(rec_dir, "complete")))
}

# The two drivers run one after the other. Each driver loads a copy of its
# tree at the one path `tree_dir`, and replays in the one directory
# `replay_dir`. An R6 object that a worker writes holds the source references
# of its methods. A source reference holds the path and the modification time
# of its file. So each file of the copy gets one fixed time.
drv_r <- script("driver", driver, "do.call(driver, as.list(a))")
roots <- c(base = base_root, now = current)
out <- file.path(tmp, paste0("out_", names(roots)))
tree_dir <- file.path(tmp, "tree")
replay_dir <- file.path(tmp, "replay")
st <- vapply(
  seq_along(roots),
  function(i) {
    unlink(c(tree_dir, replay_dir), recursive = TRUE)
    dir.create(tree_dir)
    cp <- system2(
      "sh",
      c(
        "-c",
        shQuote(sprintf(
          paste(
            "tar -C %s --exclude=./.git -cf - . | tar -C %s -xf - 2>/dev/null",
            "&& find %s -exec touch -h -d '2026-01-01 00:00:00 UTC' {} +"
          ),
          shQuote(roots[[i]]),
          shQuote(tree_dir),
          shQuote(tree_dir)
        ))
      )
    )
    stopifnot(cp == 0L, file.exists(file.path(tree_dir, "DESCRIPTION")))
    return(system2(
      rscript,
      c(
        shQuote(drv_r),
        shQuote(tree_dir),
        shQuote(rec_dir),
        shQuote(out[i]),
        names(roots)[i],
        shQuote(replay_dir)
      )
    ))
  },
  1L
)
if (any(st != 0L) || !all(file.exists(file.path(out, "registry.rds")))) {
  cat("DRIVER_FAILED", names(roots)[st != 0L], "\n")
  quit(status = 1L)
}
reg_b <- readRDS(file.path(out[1L], "registry.rds"))
reg_n <- readRDS(file.path(out[2L], "registry.rds"))
if (!identical(reg_b, reg_n)) {
  cat("GOLDEN_DIFFERS:\n  registry\n")
  quit(status = 1L)
}
cat("FIXTURE_COVERAGE_OK", length(reg_n), "\n")
items_b <- sort(list.files(file.path(out[1L], "items")))
items_n <- sort(list.files(file.path(out[2L], "items")))
all_names <- union(items_b, items_n)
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
diff <- character()
for (f in all_names) {
  pb <- file.path(out[1L], "items", f)
  pn <- file.path(out[2L], "items", f)
  if (!file.exists(pb) || !file.exists(pn)) {
    diff <- c(diff, f)
    cat("FIRST_DIFF", sub("[.]qs2$", "", f), "absent in one tree\n")
    next
  }
  b <- qs2::qs_read(pb)
  n <- qs2::qs_read(pn)
  if (!identical(b, n)) {
    diff <- c(diff, f)
    cat("FIRST_DIFF", sub("[.]qs2$", "", f), first_diff(b, n), "\n")
  }
}
unlink(tmp, recursive = TRUE)
if (length(diff)) {
  cat("GOLDEN_DIFFERS:", sub("[.]qs2$", "", diff), sep = "\n  ")
  cat("\n")
  quit(status = 1L)
}
all_names <- sub("[.]qs2$", "", all_names)
kinds <- paste0(rep(kinds_all, each = 2L), c("_rec", "_syn"))
pre <- sub(
  paste0("^(", paste(kinds, collapse = "|"), ")_.*$"),
  "\\1",
  all_names
)
pre[!pre %in% kinds] <- "formals"
cat("ITEMS", paste(names(table(pre)), table(pre), collapse = " "), "\n")
cat("GOLDEN_SAME", length(all_names), "\n")
