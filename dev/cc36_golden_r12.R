# Usage: Rscript dev/cc36_golden_r12.R [<current tree> [<recording dir>]]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 12 of swereg #36 plan 3 splits seven expressions into helpers:
#   - .s3_horizon_report() (kind "shr")
#   - tteenrollment_rbind() (kind "trb")
#   - .tte_check_spec_parse() (kind "csp")
#   - .tte_enrollment_id_ok() (kind "eio")
#   - .lookup_arm_labels() (kind "lal")
#   - .osf_enrollment_code_rows() (kind "oec")
#   - .tte_warn_prevalent_user() (kind "wpu")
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
#     namespace, because a test mock is such a function,
#   - for csp, the file that the call can read.
# An argument whose promise stops when the probe forces it is saved as the
# class and text of its error. The probe then stops the call with that error,
# which is the error the target gives when it forces the argument. A replay
# passes a promise that stops with the same class and text.
# At the end of the call the probe saves the outcome, the value and each
# argument that the call can change by reference. The outcome is "returned"
# or "stopped". A data.table is such an argument: the skeleton of wpu. A
# closure is such an argument, because it changes its own environment: the
# argument `row` of oec.
#
# The file of csp. At the start of a call the probe saves the bytes of the
# file at `spec_path` when it exists and is not a directory. It saves the
# directories that exist among the parent of that path and the path itself,
# and the working directory when the path is relative. Before a replay, the
# driver makes each saved directory and file again at its own path. It stops
# if a saved file exists with other bytes. After the call it deletes what it
# made. A lock directory keeps two runs of this script apart while each
# makes, uses and deletes these files.
#
# The clock. No value of the seven targets carries a time stamp or a run id
# made after the clock pin. So the baseline driver checks each replay against
# the value of its test call in full, with no mask. The two drivers also
# compare every item in full.
#
# The left-out test file. As in phases 2 to 11, the recorder does not run
# test-validation-evidence-version.R. The brief of phase 12 requires this.
# That file fails on a tree whose estimator files differ from the evidence,
# and the earlier phases of plan 3 changed estimator files.
#
# The recorder stops at the first test file with a failed or an errored test.
# After the last file it stops unless the skipped count is exactly 17 and the
# passed total is exactly 13186. These are the counts of the suite at
# ea16b682 without the left-out file.
#
# Worker processes. Each process appends a line to a log at four points:
#   - the start of a call of a target: "<kind> <key>",
#   - the end of that call, after its end record is on disk:
#     "end <kind> <key>",
#   - a dispatch of a batch target,
#   - the start of a batch target.
# The key of a call is the process id, the name of the R temporary
# directory of the process and a count, so two processes with one reused id
# get different keys. The probe writes each record file under a temporary
# name and renames it, so a process that dies while it writes leaves no
# record under the final name.
# The script stops if the suite dispatches a batch target that the probe does
# not know, or does not dispatch one that it knows. It stops if a known batch
# target left no line from a worker process, because then the probe did not
# reach the workers. It stops unless a worker process called each kind of
# `worker_kinds`, the kinds with worker calls in the measured recording. It
# stops if a call with an end line, in any process, has no saved call or no
# end record, or if a saved call has no start line.
# A started call without an end line. batchit kills the worker processes of
# a batch run that still work when one item of the run fails. Two tests of
# test-compute_summary_randvars.R make an item fail on purpose. A killed
# worker can die between its start line and its records. The end line comes
# from the on.exit() of the call, which runs on every return and every
# error. So the script ignores a call without an end line only when it ran
# in a worker process that wrote no later log line, and it leaves that call
# out of the replay. Any other call without an end line stops the script.
# The count of ignored calls, by kind, is in the line RECORDED_CALLS, and
# their keys are in the line IGNORED_CALLS. The measured result is in the
# lines BATCH_TARGETS, WORKER_CALLS and RECORDED_CALLS.
#
# The replay. Both drivers replay every saved call, one item per call. Each
# driver loads a copy of its tree at one path, and every file of the copy has
# one fixed modification time. Before a call the driver:
#   1. sets the saved seed, options and environment variables,
#   2. puts back each saved mock whose name the driver holds as a plain
#      namespace function,
#   3. makes Sys.getpid() return the id of the process that made the call,
#      and Sys.time() return the saved time,
#   4. for csp, makes the saved file again.
# The driver binds each method of a saved R6 object again from its tree, so
# a replay runs the code of the tree. This includes each R6 object in a list
# argument, such as the enrollments in `trials` of trb. After the call the
# driver puts the state back.
#
# A replay MUST give the outcome that the call had in the tests. In the
# baseline driver, a replay MUST also give the value of the test call, and
# its arguments after the call.
#
# The synthetic inputs. At least one fixture per branch of each target and of
# each helper that the split makes. Each fixture is registered with the
# outcome it MUST have, "ok" or "error". An "ok" fixture checks the value or
# the printed lines of its branch. An "error" fixture names its message. A
# fixture of wpu reads a recorded call again and changes one input. The
# driver builds the inputs of a fixture of the other six kinds. A fixture of
# csp writes its file into the replay directory, which has one path in both
# drivers. A synthetic call runs with Sys.time() fixed at
# 2026-01-01 00:00:00 UTC.
#
# Mocks. The fixture csp size_na mocks file.info() in the base namespace for
# the one call, so that the size of the file is NA.
#
# The recorded content of each call:
#   - the value with every attribute, and its visibility. For trb the value
#     is an enrollment, and this records its non-function fields,
#   - every printed line, and the class and text of every condition. The
#     lines that shr prints and the warnings of wpu are such content,
#   - each argument that is an environment, a data.table or a closure, after
#     the call.
# The formals of the seven targets are an item too.
#
# Pinned values. Both drivers pin the clock and the process id, so no item
# needs a mask.
#
# Dropped content. As rule 4 of the contract requires, the driver drops the
# .internal.selfref pointer of a data.table. It records an environment by its
# bindings, and a function by its text. A formula is recorded by its text,
# so its environment is dropped. A closure argument is recorded by the
# bindings of its environment. An R6 object is an environment. Its methods,
# its active bindings and its .__enclos_env__ binding are not recorded. The
# private fields of an R6 object are recorded through its .__enclos_env__,
# also for an R6 object in a field of another object.
# A reference object of the methods package is recorded by its declared
# fields. Its class definition, which holds an external pointer, is not
# recorded. A binding whose read stops, such as one that holds the missing
# argument, is recorded as the text of its error. Nothing else of a recorded
# value is dropped.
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
# The counts above are those of the suite without this file. See the header.
left_out <- "test-validation-evidence-version.R"


# The seven targets: the kind of a call, the file and the header line of the
# probe, and the names that the probe records. The probe goes after the
# first line from the header on that ends with "{".
targets <- list(
  shr = list(
    file = "tte_horizon_rule.R",
    header = ".s3_horizon_report <- function(results_ett, ett_ids) {",
    formals = c("results_ett", "ett_ids")
  ),
  trb = list(
    file = "tteenrollment_combine.R",
    header = "tteenrollment_rbind <- function(trials) {",
    formals = "trials"
  ),
  csp = list(
    file = "tteplan_check_spec.R",
    header = ".tte_check_spec_parse <- function(spec_path) {",
    formals = "spec_path"
  ),
  eio = list(
    file = "tteplan_check_spec.R",
    header = ".tte_enrollment_id_ok <- function(x) {",
    formals = "x"
  ),
  lal = list(
    file = "tteplan_cohort_counts.R",
    header = ".lookup_arm_labels <- function(spec, enrollment_id) {",
    formals = c("spec", "enrollment_id")
  ),
  oec = list(
    file = "tteplan_osf_text.R",
    header = ".osf_enrollment_code_rows <- function(ctx, row) {",
    formals = c("ctx", "row")
  ),
  wpu = list(
    file = "tteplan_validate_spec.R",
    header = paste0(
      ".tte_warn_prevalent_user <- function(spec, skeleton, ",
      "skeleton_batch) {"
    ),
    formals = c("spec", "skeleton", "skeleton_batch")
  )
)
kinds_all <- names(targets)
# The kinds that a worker process MUST call in the recording. The measured
# recording has worker calls of these three kinds and of no other target.
# In 55 worker processes the batch worker .s1e_worker() reached
# tteenrollment_rbind(). One other process, outside the recorder, ran an
# s3 step: it dispatched .s3_enrollment_worker() and .s3_ett_worker(),
# then called .s3_horizon_report() once and .lookup_arm_labels() six
# times.
worker_kinds <- c("shr", "trb", "lal")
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
  kinds_all <- c("shr", "trb", "csp", "eio", "lal", "oec", "wpu")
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
    kinds <- sub("^.*_([a-z0-9]+)_call[.]rds$", "\\1", new)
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
  # The first word of a log line: a kind for the start of a target call,
  # "end" or "fail" for its end, or the name of a batch target.
  word <- sub(" .*$", "", what)
  kinds <- c(kinds_all, batch_targets)
  n <- vapply(kinds, function(k) sum(word[other] == k), 1L)
  cat("WORKER_CALLS", paste(kinds, n), "\n")
  if (any(n[-seq_along(kinds_all)] == 0L)) {
    cat("WORKER_PROBE_NOT_REACHED\n")
    quit(status = 1L)
  }
  # A recording without a worker call of each kind of `worker_kinds` did not
  # reach the workers that the suite runs those targets in.
  if (any(n[worker_kinds] == 0L)) {
    cat("WORKER_KIND_NOT_RECORDED", worker_kinds[n[worker_kinds] == 0L], "\n")
    quit(status = 1L)
  }
  # A "fail" line means that the probe could not save a record.
  if (any(word == "fail")) {
    cat("RECORDER_PROBE_FAILED", what[word == "fail"], "\n")
    quit(status = 1L)
  }
  # The calls by key. A start line is "<kind> <key>", an end line is
  # "end <kind> <key>". The key is unique to one call in one process.
  is_start <- word %in% kinds_all
  st_kind <- word[is_start]
  st_key <- sub("^[^ ]+ ", "", what[is_start])
  is_end <- word == "end"
  en_kind <- sub("^end ([^ ]+) .*$", "\\1", what[is_end])
  en_key <- sub("^end [^ ]+ ", "", what[is_end])
  files <- list.files(rec_dir, pattern = "_call[.]rds$")
  f_key <- sub("_[a-z0-9]+_call[.]rds$", "", files)
  f_kind <- sub("^.*_([a-z0-9]+)_call[.]rds$", "\\1", files)
  if (anyDuplicated(st_key) || anyDuplicated(en_key)) {
    cat("RECORD_KEY_REUSED", st_key[duplicated(st_key)],
      en_key[duplicated(en_key)], "\n")
    quit(status = 1L)
  }
  # Every call that returned or stopped, in any process, MUST have its saved
  # call and its end record.
  done_files <- paste0(en_key, "_", en_kind, "_call.rds")
  after_files <- paste0(en_key, "_", en_kind, "_after.rds")
  missing <- !(en_key %in% st_key) |
    !file.exists(file.path(rec_dir, done_files)) |
    !file.exists(file.path(rec_dir, after_files))
  if (any(missing)) {
    cat("RECORD_NOT_EVERY_CALL\n")
    for (i in which(missing)) {
      cat("  call", en_key[i], "kind", en_kind[i], "ended without a record\n")
    }
    quit(status = 1L)
  }
  # A saved call MUST have its start line.
  if (!all(f_key %in% st_key)) {
    cat("RECORD_WITHOUT_LOG", files[!f_key %in% st_key], "\n")
    quit(status = 1L)
  }
  # A started call without an end line. The probe writes the end line from
  # the on.exit() of the call, which runs on every return and on every
  # error. So a process that went on after the call wrote the end line. A
  # call without it is ignored only when it ran in a worker process and that
  # process wrote no later log line: the process died inside the call. Any
  # other such call stops the check.
  open <- which(is_start)[!st_key %in% en_key]
  died <- vapply(open, function(i) {
    later <- seq_along(log) > i & pid == pid[i]
    return(pid[i] != main_pid && !any(later))
  }, TRUE)
  if (!all(died)) {
    cat("RECORD_UNFINISHED", what[open[!died]], "\n")
    quit(status = 1L)
  }
  died_kind <- word[open]
  died_key <- sub("^[^ ]+ ", "", what[open])
  calls <- sort(files[f_key %in% en_key])
  kind_of <- sub("^.*_([a-z0-9]+)_call[.]rds$", "\\1", calls)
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
    "ignored_worker_died_in_call",
    length(open),
    "by kind",
    paste(kinds_all, vapply(kinds_all, function(k) sum(died_kind == k), 1L)),
    "\n"
  )
  if (length(open)) {
    cat("IGNORED_CALLS", died_key, "\n")
  }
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
  fns <- list(
    shr = ns$.s3_horizon_report,
    trb = ns$tteenrollment_rbind,
    csp = ns$.tte_check_spec_parse,
    eio = ns$.tte_enrollment_id_ok,
    lal = ns$.lookup_arm_labels,
    oec = ns$.osf_enrollment_code_rows,
    wpu = ns$.tte_warn_prevalent_user
  )
  value_of <- function(kind, v) {
    return(r6_fields(v))
  }
  # The value of a binding. A binding whose read stops, such as one that
  # holds the missing argument, becomes a marker with the text of the error.
  peek <- function(n, e) {
    return(tryCatch(get(n, envir = e), error = function(err) {
      return(structure(list(conditionMessage(err)), class = "cc36_unreadable"))
    }))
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
      # A reference object of the methods package, such as an openxlsx
      # workbook, becomes its declared fields, as in phase 9 of plan 2. Its
      # class definition holds an external pointer.
      if (methods::is(x, "envRefClass")) {
        nm <- sort(names(x$getRefClass()$fields()))
      } else {
        nm <- sort(ls(x, all.names = TRUE))
        nm <- nm[!vapply(nm, function(n) bindingIsActive(n, x), TRUE)]
        nm <- setdiff(nm, ".__enclos_env__")
        nm <- nm[!vapply(nm, function(n) is.function(peek(n, x)), TRUE)]
      }
      v <- lapply(nm, function(n) {
        return(clean(peek(n, x), c(seen, list(x))))
      })
      names(v) <- nm
      # The private fields of an R6 object, also when it sits in a field of
      # another object. A CandidatePath holds its cached path there.
      enc <- get0(".__enclos_env__", envir = x, inherits = FALSE)
      priv <- if (is.environment(enc)) {
        get0("private", envir = enc, inherits = FALSE)
      }
      if (inherits(x, "R6") && is.environment(priv)) {
        v[[".private"]] <- clean(priv, c(seen, list(x)))
      }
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
          v <- peek(nm, e)
          if (inherits(v, "cc36_unreadable")) {
            next
          }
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
          rebind(peek(nm, e), seen)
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
  # The call of `f` with the arguments `a`. Each argument is quoted, so a
  # replay passes its value. An argument saved as the error of its promise
  # becomes a promise that stops with that class and text.
  arg_call <- function(f, a) {
    args <- lapply(a, function(v) {
      if (inherits(v, "cc36_arg_error")) {
        cnd <- structure(
          class = v$class,
          list(message = v$message, call = NULL)
        )
        return(call("stop", cnd))
      }
      return(call("quote", v))
    })
    return(as.call(c(list(f), args)))
  }
  # The fixed time of a synthetic call.
  fixed_time <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")

  # ---- One call of a target -------------------------------------------------
  # `rec` is the extra record of a recorded call, or NULL for a synthetic
  # call. Returns the replay and the extra content of the item.
  call_plain <- function(kind, a, rec = NULL, pid = NULL) {
    a <- realloc(a)
    for (v in a) {
      rebind(v)
      # The enrollments of trb are R6 objects in a list.
      if (is.list(v) && !is.data.frame(v)) {
        for (w in v) {
          rebind(w)
        }
      }
    }
    # The saved file of csp lives at the path of the test call, so two runs
    # of this script share it. A lock directory keeps the make, the call and
    # the delete of one run apart from those of another.
    disk <- rec$disk
    if (length(disk$dirs) || length(disk$files) || length(disk$empty)) {
      while (!dir.create(disk_lock, showWarnings = FALSE)) {
        Sys.sleep(0.05)
      }
      on.exit(unlink(disk_lock, recursive = TRUE), add = TRUE)
    }
    made <- restore_disk(disk)
    old_wd <- if (length(disk$cwd)) setwd(disk$cwd)
    set_seed(rec$seed)
    mocked <- install_mocks(rec$mocks)
    state <- set_state(rec)
    real_pid <- set_base("Sys.getpid", pid)
    real_time <- set_base("Sys.time", rec$time %||% fixed_time)
    it <- run(eval(arg_call(fns[[kind]], a)))
    reset_base("Sys.time", real_time)
    reset_base("Sys.getpid", real_pid)
    reset_state(state)
    remove_mocks(mocked)
    if (!is.null(old_wd)) {
      setwd(old_wd)
    }
    extra <- list(
      value = value_of(kind, it$value),
      refs = lapply(ref_args(a), ref_content)
    )
    unlink(rev(made), recursive = TRUE)
    return(list(it = it, extra = extra))
  }
  disk_lock <- file.path(dirname(tempdir()), "cc36_golden_r12_disk.lock")
  # The saved files of a call of csp. Each saved directory and file is
  # made again at its own path, and each saved path in `empty` as an empty
  # file. Returns what the function made, for the delete after the call. A
  # saved file that exists with other bytes stops the driver.
  restore_disk <- function(disk) {
    made <- character()
    make_dir <- function(d) {
      if (dir.exists(d)) {
        return(invisible(NULL))
      }
      top <- d
      while (!dir.exists(dirname(top))) {
        top <- dirname(top)
      }
      dir.create(d, recursive = TRUE)
      made <<- c(made, top)
      return(invisible(NULL))
    }
    for (d in disk$dirs) {
      make_dir(d)
    }
    for (f in disk$files) {
      if (file.exists(f$path)) {
        if (!identical(readBin(f$path, "raw", file.size(f$path)), f$bytes)) {
          stop("a saved file exists with other bytes: ", f$path)
        }
        next
      }
      make_dir(dirname(f$path))
      writeBin(f$bytes, f$path)
      made <- c(made, f$path)
    }
    for (p in disk$empty) {
      if (file.exists(p)) {
        next
      }
      make_dir(dirname(p))
      file.create(p)
      made <- c(made, p)
    }
    return(made)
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
  # A template comes from a call that no test mock of a swereg function
  # reached, so a derived fixture runs the code of the tree.
  template <- function(kind, keep) {
    for (f in index[grepl(paste0("_", kind, "_call[.]rds$"), index)]) {
      r <- readRDS(file.path(rec_dir, f))
      if (any(startsWith(names(r$extra$mocks), "swereg::"))) {
        next
      }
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

  # A check that the value is identical to `want`.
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

  # A check that the value is one string that holds each of `want`.
  has <- function(...) {
    want <- c(...)
    return(function(v, a) {
      return(
        is.character(v) && length(v) == 1L &&
          all(vapply(want, function(m) grepl(m, v, fixed = TRUE), TRUE))
      )
    })
  }
  # A check that the value is one string that holds none of `bad`.
  lacks <- function(...) {
    bad <- c(...)
    return(function(v, a) {
      return(
        is.character(v) && length(v) == 1L &&
          !any(vapply(bad, function(m) grepl(m, v, fixed = TRUE), TRUE))
      )
    })
  }
  both <- function(f, g) {
    return(function(v, a) f(v, a) && g(v, a))
  }

  # An argument whose promise stops with the class and text of `msg`.
  bad_arg <- function(msg = "cc36 forced") {
    return(structure(
      list(class = c("simpleError", "error", "condition"), message = msg),
      class = "cc36_arg_error"
    ))
  }

  # ---- The synthetic inputs of .s3_horizon_report() ------------------------
  # Each fixture checks the count of printed lines and the invisible NULL.
  # `must` names the text of the printed lines.
  shr <- function(tag, results_ett, ett_ids, n_lines, must = NULL) {
    tag <- paste0("shr_syn_", tag)
    x <- call_plain("shr", list(results_ett = results_ett, ett_ids = ett_ids))
    put(tag, "ok", x$it, x$extra, must)
    if (
      !identical(length(x$it$printed), as.integer(n_lines)) ||
        !is.null(x$it$value) || !isFALSE(x$it$visible)
    ) {
      reach_fail(tag, "the printed lines do not show the branch")
    }
    return(invisible(NULL))
  }
  hz <- function(...) list(...)
  shr("no_etts", list(E1 = hz(horizon_pp = hz(withheld = TRUE))),
    character(0), 0L)
  shr("lazy_results", bad_arg(), character(0), 0L)
  shr("none", list(E1 = hz(horizon_pp = hz(withheld = FALSE),
    horizon_itt = hz())), "E1", 1L,
    must = "s3: the minimum-events rule withheld none of 2 ETT estimands.")
  shr("withheld", list(E1 = hz(horizon_pp = hz(withheld = TRUE,
    reportable_weeks = 104))), "E1", 1L,
    must = paste0("s3: the minimum-events rule withheld 1 of 2 ETT ",
      "estimands (reportable weeks): E1 (pp, 104 w)"))
  shr("withheld_two", list(
    E1 = hz(horizon_pp = hz(withheld = TRUE, reportable_weeks = 52),
      horizon_itt = hz(withheld = TRUE, reportable_weeks = 26)),
    E2 = hz(horizon_itt = hz(withheld = FALSE))
  ), c("E1", "E2"), 1L,
    must = paste0("withheld 2 of 4 ETT estimands (reportable weeks): ",
      "E1 (pp, 52 w), E1 (itt, 26 w)"))
  shr("exempt", list(E1 = hz(horizon_pp = hz(exempt = TRUE),
    horizon_itt = hz(exempt = TRUE))), "E1", 2L,
    must = c("withheld none of 2 ETT estimands.", paste0(
      "s3: the specification exempts 2 of 2 ETT estimands from the ",
      "minimum-events rule, so the rule withheld none of their estimates: ",
      "E1 (pp), E1 (itt)")))
  shr("exempt_and_withheld_flag", list(E1 = hz(horizon_pp = hz(exempt = TRUE,
    withheld = TRUE, reportable_weeks = 10))), "E1", 2L,
    must = c("withheld none of 2", "exempts 1 of 2 ETT estimands"))
  shr("mixed", list(
    E1 = hz(horizon_itt = hz(withheld = TRUE, reportable_weeks = 13)),
    E2 = hz(horizon_pp = hz(exempt = TRUE), horizon_itt = hz(exempt = TRUE))
  ), c("E1", "E2"), 2L,
    must = c("withheld 1 of 4 ETT estimands (reportable weeks): E1 (itt, 13 w)",
      "exempts 2 of 4 ETT estimands", "E2 (pp), E2 (itt)"))
  shr("absent_ett", list(E1 = hz(horizon_pp = hz(withheld = TRUE))), "E9", 1L,
    must = "withheld none of 2 ETT estimands.")
  shr("results_null", NULL, c("E1", "E2", "E3"), 1L,
    must = "withheld none of 6 ETT estimands.")
  shr("withheld_na", list(E1 = hz(horizon_pp = hz(withheld = NA))), "E1", 1L,
    must = "withheld none of 2")
  syn("shr", "forced_ids", "error",
    list(results_ett = list(), ett_ids = bad_arg()), must = "cc36 forced")

  # ---- The synthetic inputs of tteenrollment_rbind() -----------------------
  # Each enrollment is built from the tree of the driver.
  trb_design <- function(person = FALSE) {
    if (person) {
      return(ns$TTEDesign$new(
        person_id_var = "id",
        treatment_var = "exposed",
        outcome_vars = "death",
        confounder_vars = "age",
        follow_up_time = 52L
      ))
    }
    return(ns$TTEDesign$new(
      treatment_var = "exposed",
      outcome_vars = "death",
      confounder_vars = "age",
      follow_up_time = 52L
    ))
  }
  trb_trial <- function(ids, exposed, steps = NULL, weights = NULL,
                        estimand = NULL, extra = NULL) {
    dt <- data.table::data.table(
      enrollment_person_trial_id = ids,
      exposed = exposed,
      age = 50,
      death = 0L
    )
    for (nm in names(extra)) {
      data.table::set(dt, j = nm, value = extra[[nm]])
    }
    tr <- ns$TTEEnrollment$new(dt, trb_design())
    if (!is.null(steps)) {
      tr$steps_completed <- steps
    }
    if (!is.null(weights)) {
      tr$weight_cols <- weights
    }
    if (!is.null(estimand)) {
      tr$estimand <- estimand
    }
    return(tr)
  }
  trb_person <- function() {
    dt <- data.table::data.table(id = 1:5, exposed = TRUE, age = 50, death = 0L)
    return(ns$TTEEnrollment$new(dt, trb_design(TRUE),
      data_level = "person_week"))
  }
  trb <- function(tag, expect, trials, check = NULL, must = NULL) {
    syn("trb", tag, expect, list(trials = trials), check, must)
  }
  trb("two", "ok", list(
    trb_trial(1:5, TRUE, steps = c("enroll", "ipw"), weights = "w1"),
    trb_trial(6:10, FALSE, steps = "enroll", weights = c("w2", "w1"))
  ), function(v, a) {
    return(inherits(v, "TTEEnrollment") && nrow(v$data) == 10L &&
      identical(v$steps_completed, "enroll") &&
      identical(v$weight_cols, c("w1", "w2")) &&
      identical(v$data_level, "trial") && is.null(v$estimand))
  })
  trb("one", "ok", list(trb_trial(1:3, TRUE, steps = "enroll")),
    function(v, a) nrow(v$data) == 3L && identical(v$steps_completed, "enroll"))
  trb("fill", "ok", list(
    trb_trial(1:2, TRUE, extra = list(bmi = c(20, 21))),
    trb_trial(3:4, FALSE)
  ), function(v, a) identical(v$data$bmi, c(20, 21, NA, NA)))
  trb("steps_disjoint", "ok", list(
    trb_trial(1:2, TRUE, steps = "enroll"),
    trb_trial(3:4, FALSE, steps = "ipw")
  ), function(v, a) identical(v$steps_completed, character(0)))
  trb("same_estimand", "ok", list(
    trb_trial(1:2, TRUE, estimand = "itt"),
    trb_trial(3:4, FALSE, estimand = "itt")
  ), function(v, a) identical(v$estimand, "itt"))
  trb("one_estimand", "ok", list(
    trb_trial(1:2, TRUE),
    trb_trial(3:4, FALSE, estimand = "pp")
  ), function(v, a) identical(v$estimand, "pp"))
  trb("two_estimands", "error", list(
    trb_trial(1:2, TRUE, estimand = "itt"),
    trb_trial(3:4, FALSE, estimand = "pp")
  ), must = paste0("Cannot rbind TTEEnrollment objects with different ",
    "estimands: itt, pp"))
  trb("data_level", "error", list(trb_person(), trb_trial(6:10, FALSE)),
    must = paste0("All trials must have the same data_level.\nFirst trial: ",
      "'person_week', trial 2: 'trial'"))
  trb("not_list", "error", "cc36", must = "trials must be a non-empty list")
  trb("empty", "error", list(), must = "trials must be a non-empty list")
  trb("null", "error", NULL, must = "trials must be a non-empty list")
  trb("not_enrollment", "error", list("cc36"),
    must = "All elements must be TTEEnrollment objects")
  trb("second_not_enrollment", "error", list(trb_trial(1:2, TRUE), 1),
    must = "All elements must be TTEEnrollment objects")
  trb("data_frame", "error", data.frame(a = 1),
    must = "All elements must be TTEEnrollment objects")
  trb("forced", "error", bad_arg(), must = "cc36 forced")

  # ---- The synthetic inputs of .tte_check_spec_parse() ---------------------
  # Each fixture writes its file under the replay directory, which has one
  # path in both drivers.
  csp_file <- function(tag, bytes) {
    p <- file.path(replay_dir, "csp", paste0(tag, ".yaml"))
    dir.create(dirname(p), showWarnings = FALSE, recursive = TRUE)
    writeBin(bytes, p)
    return(p)
  }
  csp_problem <- function(prefix) {
    return(function(v, a) {
      return(is.null(v$spec) && identical(names(v), c("spec", "problem")) &&
        startsWith(v$problem, prefix))
    })
  }
  csp_spec <- function(want) {
    return(function(v, a) {
      return(identical(v, list(spec = want, problem = NULL)))
    })
  }
  csp <- function(tag, expect, spec_path, check = NULL, must = NULL,
                  rec = NULL) {
    syn("csp", tag, expect, list(spec_path = spec_path), check, must, rec)
  }
  csp("valid", "ok", csp_file("valid", charToRaw("a: 1\nb: [x, z]\n")),
    csp_spec(list(a = 1L, b = c("x", "z"))))
  csp("bom", "ok", csp_file("bom", c(as.raw(c(0xEF, 0xBB, 0xBF)),
    charToRaw("a: 1\n"))), csp_spec(list(a = 1L)))
  csp("bom_only", "ok", csp_file("bom_only", as.raw(c(0xEF, 0xBB, 0xBF))),
    csp_spec(NULL))
  csp("short", "ok", csp_file("short", charToRaw("ab")), csp_spec("ab"))
  csp("empty", "ok", csp_file("empty", raw(0)), csp_spec(NULL))
  csp("utf8_text", "ok", csp_file("utf8_text", c(charToRaw("a: "),
    as.raw(c(0xC3, 0xA5)), charToRaw("\n"))), function(v, a) {
      return(is.null(v$problem) && identical(v$spec$a, "å"))
    })
  csp("utf8_bad", "ok", csp_file("utf8_bad",
    as.raw(c(0x61, 0x3a, 0x20, 0xff, 0x0a))),
    csp_problem("Spec file is not valid UTF-8 (re-save it as UTF-8): "))
  csp("yaml_bad", "ok", csp_file("yaml_bad", charToRaw("a: [1, 2\n")),
    csp_problem("Spec file is not valid YAML: "))
  csp("nul", "ok", csp_file("nul", as.raw(c(0x61, 0x00, 0x62))),
    csp_problem("Cannot read the spec file "))
  csp("absent", "ok", file.path(replay_dir, "csp", "cc36_absent.yaml"),
    csp_problem("Spec file not found: "))
  csp("na", "ok", NA_character_, csp_problem("Spec file not found: NA"))
  csp("directory", "ok", local({
    d <- file.path(replay_dir, "csp", "a_directory")
    dir.create(d, recursive = TRUE)
    d
  }), csp_problem("Spec path is a directory, not a file: "))
  csp("size_na", "ok", csp_file("size_na", charToRaw("a: 1\n")),
    csp_problem("Cannot determine the size of the spec file: "),
    rec = list(mocks = list(
      "base::file.info" = function(...) data.frame(size = NA_real_)
    )))
  csp("number", "error", 1, must = "invalid 'file' argument")
  csp("forced", "error", bad_arg(), must = "cc36 forced")

  # ---- The synthetic inputs of .tte_enrollment_id_ok() ---------------------
  eio <- function(tag, x, want) {
    syn("eio", tag, "ok", list(x = x), is_out(want))
  }
  eio("text", "01", TRUE)
  eio("number", 1, TRUE)
  eio("integer", 2L, TRUE)
  eio("inf", Inf, TRUE)
  eio("padded", " a ", TRUE)
  eio("text_na", NA_character_, FALSE)
  eio("number_na", NA_real_, FALSE)
  eio("nan", NaN, FALSE)
  eio("logical", TRUE, FALSE)
  eio("logical_na", NA, FALSE)
  eio("null", NULL, FALSE)
  eio("blank", "", FALSE)
  eio("spaces", "  \t", FALSE)
  eio("nbsp", " ", FALSE)
  eio("newline", "\n", FALSE)
  eio("two", c("a", "b"), FALSE)
  eio("none", character(0), FALSE)
  eio("list", list("a"), FALSE)
  eio("factor", factor("a"), FALSE)
  syn("eio", "forced", "error", list(x = bad_arg()), must = "cc36 forced")

  # ---- The synthetic inputs of .lookup_arm_labels() ------------------------
  lal_enr <- function(id, arms = list(intervention = "Drug",
                                      comparator = "No drug")) {
    return(list(id = id, treatment = list(arms = arms)))
  }
  lal <- function(tag, spec, enrollment_id, want) {
    syn("lal", tag, "ok", list(spec = spec, enrollment_id = enrollment_id),
      is_out(want))
  }
  both_arms <- c(comparator = "No drug", intervention = "Drug")
  lal("labels", list(enrollments = list(lal_enr("01"))), "01", both_arms)
  lal("second", list(enrollments = list(lal_enr("01", NULL), lal_enr("02"))),
    "02", both_arms)
  lal("spec_null", NULL, "01", NULL)
  lal("lazy_id", NULL, bad_arg(), NULL)
  lal("no_enrollments", list(study = list()), "01", NULL)
  lal("no_match", list(enrollments = list(lal_enr("01"))), "02", NULL)
  lal("no_arms", list(enrollments = list(lal_enr("01", NULL))), "01", NULL)
  lal("no_treatment", list(enrollments = list(list(id = "01"))), "01", NULL)
  lal("no_intervention", list(enrollments = list(
    lal_enr("01", list(comparator = "No drug")))), "01", NULL)
  lal("no_comparator", list(enrollments = list(
    lal_enr("01", list(intervention = "Drug")))), "01", NULL)
  lal("numeric_labels", list(enrollments = list(
    lal_enr("01", list(intervention = 1, comparator = 2)))), "01",
    c(comparator = "2", intervention = "1"))
  lal("numeric_id", list(enrollments = list(lal_enr(1))), "1", both_arms)
  lal("first_match_wins", list(enrollments = list(lal_enr("01", NULL),
    lal_enr("01"))), "01", NULL)
  lal("id_null", list(enrollments = list(lal_enr(NULL), lal_enr("01"))),
    "01", both_arms)
  lal("id_na", list(enrollments = list(lal_enr(NA))), "01", NULL)
  lal("id_two", list(enrollments = list(lal_enr(c("01", "02")))), "01", NULL)
  lal("partial_name", list(enrollments_all = list(lal_enr("01"))), "01",
    both_arms)
  syn("lal", "spec_atomic", "error", list(spec = "cc36", enrollment_id = "01"),
    must = "$ operator is invalid for atomic vectors")
  syn("lal", "enrollment_atomic", "error",
    list(spec = list(enrollments = list("cc36")), enrollment_id = "01"),
    must = "$ operator is invalid for atomic vectors")
  syn("lal", "treatment_atomic", "error",
    list(spec = list(enrollments = list(list(id = "01", treatment = "x"))),
      enrollment_id = "01"),
    must = "$ operator is invalid for atomic vectors")
  syn("lal", "forced_id", "error",
    list(spec = list(enrollments = list(lal_enr("01"))),
      enrollment_id = bad_arg()),
    must = "cc36 forced")

  # ---- The synthetic inputs of .osf_enrollment_code_rows() -----------------
  # The row builder joins its three arguments, so the value shows the use
  # label and the variables of each item.
  oec_row <- bare(function(entry, use, vars) {
    return(paste0(entry$name, " | ", use, " | ", vars))
  })
  oec_crit <- function(name, variable, type = NULL) {
    return(c(
      list(name = name),
      if (!is.null(type)) list(type = type),
      list(implementation = list(variable = variable))
    ))
  }
  oec_enr <- function(id, inclusion = NULL, exclusion = NULL) {
    return(c(
      list(id = id),
      if (!is.null(inclusion)) list(additional_inclusion = inclusion),
      if (!is.null(exclusion)) list(additional_exclusion = exclusion)
    ))
  }
  oec_ctx <- function(enrollments, comparison = list(`1` = "A", `2` = "B")) {
    return(list(spec = list(enrollments = enrollments),
      comparison = comparison))
  }
  oec <- function(tag, ctx, want, row = oec_row) {
    syn("oec", tag, "ok", list(ctx = ctx, row = row), is_out(want))
  }
  age <- oec_crit("Age 50-59", "rd_age", "age_range")
  year <- oec_crit("Years", "isoyear", "isoyear_range")
  dx <- oec_crit("Diabetes", "os_e11")
  rx <- oec_crit("Prior statin", "rx_c10")
  oec("no_enrollments", oec_ctx(list()), character())
  oec("no_criteria", oec_ctx(list(oec_enr(1), oec_enr(2))), character())
  oec("lazy_row", oec_ctx(list(oec_enr(1))), character(), row = bad_arg())
  oec("shared", oec_ctx(list(oec_enr(1, list(dx)), oec_enr(2, list(dx)))),
    "Diabetes | inclusion | os_e11")
  oec("one_of_two", oec_ctx(list(oec_enr(1, list(dx)), oec_enr(2))),
    "Diabetes | inclusion in comparison A | os_e11")
  oec("exclusion", oec_ctx(list(oec_enr(1, exclusion = list(rx)),
    oec_enr(2, exclusion = list(rx)))), "Prior statin | exclusion | rx_c10")
  oec("exclusion_one", oec_ctx(list(oec_enr(1), oec_enr(2,
    exclusion = list(rx)))), "Prior statin | exclusion in comparison B | rx_c10")
  oec("both_uses", oec_ctx(list(oec_enr(1, list(dx), list(rx)))),
    c("Diabetes | inclusion | os_e11", "Prior statin | exclusion | rx_c10"))
  oec("ranges_skipped", oec_ctx(list(oec_enr(1, list(age, year, dx)))),
    "Diabetes | inclusion | os_e11")
  oec("two_criteria", oec_ctx(list(oec_enr(1, list(dx, rx)),
    oec_enr(2, list(rx)))), c("Diabetes | inclusion in comparison A | os_e11",
    "Prior statin | inclusion | rx_c10"))
  oec("twice_in_one", oec_ctx(list(oec_enr(1, list(dx, dx)), oec_enr(2))),
    "Diabetes | inclusion in comparison A | os_e11")
  oec("no_comparison", oec_ctx(list(oec_enr(1, list(dx))), list()),
    "Diabetes | inclusion in comparison  | os_e11")
  oec("three_comparisons", oec_ctx(
    list(oec_enr(1, list(dx)), oec_enr(2, list(dx)), oec_enr(3)),
    list(`1` = "A", `2` = "B", `3` = "C")),
    "Diabetes | inclusion in comparison A and B | os_e11")
  oec("combined_variable", oec_ctx(list(oec_enr(1, list(list(name = "Pair",
    implementation = list(variable_combined = c("a", "b"))))))),
    "Pair | inclusion | a__b")
  syn("oec", "forced_row", "error",
    list(ctx = oec_ctx(list(oec_enr(1, list(dx)))), row = bad_arg()),
    must = "cc36 forced")
  syn("oec", "forced_ctx", "error", list(ctx = bad_arg(), row = oec_row),
    must = "cc36 forced")

  # ---- The derived inputs of .tte_warn_prevalent_user() --------------------
  # Each reads a recorded call that returned, and changes one input. The
  # state of each enrollment of a call: "none" when no washout applies,
  # "covered" when one washout covers every prevalent week, else "leaves".
  # It uses the helpers that the target calls, which this phase leaves as
  # they are.
  wpu_states <- function(a) {
    sk <- a$skeleton
    weekly <- if ("is_isoyear" %in% names(sk)) {
      which(sk[["is_isoyear"]] %in% FALSE)
    } else {
      seq_len(nrow(sk))
    }
    return(vapply(a$spec$enrollments, function(enr) {
      impl <- enr$treatment$implementation
      prev <- ns$.tte_prevalent_positions(sk, weekly, impl$variable,
        impl$intervention_value)
      ws <- ns$.tte_washouts(a$spec, enr)
      if (length(ws) == 0L) {
        return("none")
      }
      for (w in ws) {
        if (sum(!ns$.tte_washout_ineligible(sk, weekly, w)[prev]) == 0L) {
          return("covered")
        }
      }
      return("leaves")
    }, ""))
  }
  wpu_keep <- function(want) {
    return(function(r, z) {
      a <- r$args
      return(z$ok && data.table::is.data.table(a$skeleton) &&
        "id" %in% names(a$skeleton) && length(a$spec$enrollments) > 0L &&
        !isFALSE(r$extra$options$swereg.warn_prevalent_user) &&
        want(wpu_states(a)))
    })
  }
  wpu_covered <- template("wpu", wpu_keep(function(s) all(s == "covered")))
  wpu_leaves <- template("wpu", wpu_keep(function(s) any(s == "leaves")))
  wpu_none <- template("wpu", wpu_keep(function(s) any(s == "none")))
  quiet <- function(x, r) {
    return(!x$it$errored && length(x$it$conditions) == 0L)
  }
  warns <- function(x, r) {
    return(!x$it$errored && any(vapply(x$it$conditions,
      function(cnd) "warning" %in% cnd$class, TRUE)))
  }
  same <- function(r) r
  wpu_option <- function(value) {
    return(function(r) {
      r$extra$options["swereg.warn_prevalent_user"] <- list(value)
      return(r)
    })
  }
  wpu_drop <- function(nm) {
    return(function(r) {
      sk <- data.table::copy(r$args$skeleton)
      data.table::set(sk, j = nm, value = NULL)
      r$args$skeleton <- sk
      return(r)
    })
  }
  rec_syn("wpu", wpu_covered, "covered", "ok", same, quiet)
  rec_syn("wpu", wpu_leaves, "leaves", "ok", same, warns,
    must = c("' leaves ", "uncovered.", "prevalent-user design"))
  rec_syn("wpu", wpu_none, "none", "ok", same, warns,
    must = "No washout applies to this enrollment.")
  rec_syn("wpu", wpu_leaves, "option_off", "ok", wpu_option(FALSE), quiet)
  rec_syn("wpu", wpu_leaves, "option_on", "ok", wpu_option(TRUE), warns,
    must = "' leaves ")
  rec_syn("wpu", wpu_leaves, "option_na", "ok", wpu_option(NA), quiet)
  rec_syn("wpu", wpu_leaves, "no_id", "error", wpu_drop("id"),
    must = paste0("tteplan_validate_spec(): the skeleton has no `id` column; ",
      "the prevalent-user check groups by it."))
  rec_syn("wpu", wpu_covered, "no_id_option_off", "ok", function(r) {
    return(wpu_option(FALSE)(wpu_drop("id")(r)))
  }, quiet)
  rec_syn("wpu", wpu_leaves, "no_is_isoyear", "ok", wpu_drop("is_isoyear"),
    function(x, r) !x$it$errored)
  rec_syn("wpu", wpu_leaves, "no_enrollments", "ok", function(r) {
    r$args$spec$enrollments <- list()
    return(r)
  }, quiet)
  rec_syn("wpu", wpu_covered, "lazy_batch", "ok", function(r) {
    r$args$skeleton_batch <- bad_arg()
    return(r)
  }, quiet)
  rec_syn("wpu", wpu_leaves, "forced_batch", "error", function(r) {
    r$args$skeleton_batch <- bad_arg()
    return(r)
  }, must = "cc36 forced")
  rec_syn("wpu", wpu_leaves, "batch_7", "ok", function(r) {
    r$args$skeleton_batch <- 7L
    return(r)
  }, warns, must = "On skeleton batch 7, ")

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
tmp <- tempfile("cc36_golden_r12_")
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
    # The files `paths` that exist, with their bytes, and the directories
    # among their parents that exist. A relative path is read from the
    # working directory, which is then saved too.
    .cc36_disk <- function(paths) {
      out <- list(dirs = character(), files = list(), empty = character(),
        cwd = NULL)
      if (!is.character(paths)) {
        return(out)
      }
      paths <- paths[!is.na(paths)]
      rel <- !startsWith(paths, "/")
      if (any(rel)) {
        out$cwd <- getwd()
      }
      full <- paths
      full[rel] <- file.path(getwd(), paths[rel])
      dirs <- unique(c(dirname(full), out$cwd))
      out$dirs <- dirs[dir.exists(dirs)]
      keep <- unique(full[file.exists(full) & !dir.exists(full)])
      for (p in keep) {
        out$files[[length(out$files) + 1L]] <- list(
          path = p,
          bytes = readBin(p, "raw", file.size(p))
        )
      }
      return(out)
    }
    # The file that a call of csp can read, and the directories that exist
    # among its parent and the path itself.
    .cc36_csp_disk <- function(spec_path) {
      out <- .cc36_disk(spec_path)
      if (
        is.character(spec_path) && length(spec_path) == 1L &&
          !is.na(spec_path)
      ) {
        full <- if (startsWith(spec_path, "/")) {
          spec_path
        } else {
          file.path(getwd(), spec_path)
        }
        if (dir.exists(full)) {
          out$dirs <- unique(c(out$dirs, full))
        }
      }
      return(out)
    }
    # A file is written under a temporary name and then renamed, so a
    # process that dies while it writes leaves no file under the final name.
    .cc36_save <- function(x, path) {
      tmp <- paste0(path, ".tmp")
      saveRDS(x, tmp)
      stopifnot(file.rename(tmp, path))
      return(invisible(NULL))
    }
    .cc36_rec <- function(kind, fm, env) {
      # The count lives in an option, because a worker process MAY load the
      # package again for a new task. A count in the namespace then starts
      # again at 1, and a new call overwrites the files of an earlier one.
      n <- getOption("cc36_n", 0L) + 1L
      options(cc36_n = n)
      # The key of the call: the process id, the name of the R temporary
      # directory of the process, and the count. The directory name keeps two
      # processes with one reused id apart.
      key <- sprintf(
        "%d_%s_%06d",
        Sys.getpid(),
        sub("^Rtmp", "", basename(tempdir())),
        n
      )
      id <- file.path(REC_DIR, paste0(key, "_", kind))
      .cc36_log(paste(kind, key))
      bad <- tryCatch(
        .cc36_save_call(kind, fm, env, id, key),
        error = function(e) {
          .cc36_log(paste("fail", kind, key))
          stop(e)
        }
      )
      if (!is.null(bad)) {
        stop(bad)
      }
      return(invisible(NULL))
    }
    # Saves the call and sets its end record. Returns the error of the first
    # argument whose promise stopped, or NULL.
    .cc36_save_call <- function(kind, fm, env, id, key) {
      # An argument whose promise stops when it is forced is saved as the
      # class and text of its error. The call then stops with the first such
      # error, as the target would when it forced the argument.
      a <- list()
      bad <- NULL
      for (nm in fm) {
        if (!eval(call("missing", as.name(nm)), env)) {
          v <- tryCatch(list(get(nm, envir = env)), error = function(e) e)
          if (inherits(v, "error")) {
            bad <- bad %||% v
            v <- list(structure(
              list(class = class(v), message = conditionMessage(v)),
              class = "cc36_arg_error"
            ))
          }
          a[nm] <- v
        }
      }
      extra <- list(
        seed = get0(".Random.seed", envir = globalenv(), inherits = FALSE),
        options = options()[grep("^swereg", names(options()))],
        envvars = as.list(Sys.getenv()[grep("^SWEREG", names(Sys.getenv()))]),
        mocks = .cc36_mocks(),
        time = Sys.time(),
        cwd = getwd()
      )
      if (identical(kind, "csp")) {
        extra$disk <- tryCatch(
          .cc36_csp_disk(a[["spec_path"]]),
          error = function(e) NULL
        )
      }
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
      .cc36_save(
        list(kind = kind, args = a, extra = extra),
        paste0(id, "_call.rds")
      )
      if (!is.null(bad)) {
        .cc36_done(id, kind, key, "cc36-abnormal")
        return(bad)
      }
      do.call(
        on.exit,
        list(
          bquote(.cc36_done(
            .(id),
            .(kind),
            .(key),
            returnValue("cc36-abnormal")
          )),
          TRUE
        ),
        envir = env
      )
      return(NULL)
    }
    # The end record of a call, then its end line. A failure writes a "fail"
    # line, and the check of the recording stops on it.
    .cc36_done <- function(id, kind, key, value) {
      tryCatch(
        {
          ok <- !identical(value, "cc36-abnormal")
          st <- .cc36_state[[id]]
          rm(list = id, envir = .cc36_state)
          .cc36_save(
            list(ok = ok, value = if (ok) value, refs = st$refs),
            paste0(id, "_after.rds")
          )
          .cc36_log(paste("end", kind, key))
        },
        error = function(e) {
          .cc36_log(paste("fail", kind, key))
          stop(e)
        }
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
