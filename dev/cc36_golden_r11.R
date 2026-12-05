# Usage: Rscript dev/cc36_golden_r11.R [<current tree> [<recording dir>]]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 11 of swereg #36 plan 3 splits seven expressions into helpers:
#   - add_quality_registry() (kind "aqr")
#   - .format_window_label() (kind "fwl")
#   - .dev_source_root() (kind "dsr")
#   - .ff_conf_pct() (kind "fcp")
#   - .protocol_level_label() (kind "pll")
#   - RegistryStudy$load_rawbatch() (kind "lrb")
#   - TTEEnrollment private s6_ipcw_pp() (kind "sip")
# This script compares the outputs of baseline commit ea16b682 with the
# outputs of the current tree. Each tree runs the same driver in its own
# Rscript process.
#
# The recorded inputs. A recorder process runs the tests/testthat/test-*.R
# files with NOT_CRAN=true, on a probe copy of the baseline tree. The probe
# copy adds one statement at the start of each target. In every process that
# runs the probe copy, worker processes included, the statement saves:
#   - the arguments of the call, and for lrb and sip the object `self` of the
#     call,
#   - the random seed, the swereg options and the SWEREG_* environment
#     variables,
#   - the time and the working directory at the start of the call,
#   - each function of six package namespaces whose environment is not that
#     namespace, because a test mock is such a function,
#   - for aqr, the allocated column slots of the skeleton and the kind of the
#     skeleton expression of the caller: a name, a chain that
#     .is_rebindable_dt() accepts, or another expression,
#   - for lrb and dsr, the files that the call can read.
# An argument whose promise stops when the probe forces it is saved as the
# class and text of its error. The probe then stops the call with that error,
# which is the error the target gives when it forces the argument. A replay
# passes a promise that stops with the same class and text.
# At the end of the call the probe saves the outcome, the value and each
# argument that the call can change by reference. The outcome is "returned"
# or "stopped". A closure is such an argument, because it changes its own
# environment. The enrollment `self` of sip is such an argument.
#
# The files of lrb and dsr. At the start of a call the probe saves the bytes
# of each file that the call can read and that exists:
#   - lrb: the rawbatch file of each group of the study for the batch, and
#     the roster file when the study holds a roster,
#   - dsr: the files DESCRIPTION and Meta/package.rds under the package path.
# For dsr it also saves the path of each .R file in the R/ directory, without
# its bytes, because .dev_source_root() only counts these files. It saves the
# directories that exist among those that the call reads, and the working
# directory when a path is relative. Before a replay, the driver makes each
# saved directory and file again at its own path, and each saved .R path as
# an empty file. It stops if a saved file exists with other bytes. After the
# call it deletes what it made. A lock directory keeps two runs of this
# script apart while each makes, uses and deletes these files.
#
# The clock. No value of the seven targets carries a time stamp or a run id
# made after the clock pin. So the baseline driver checks each replay against
# the value of its test call in full, with no mask. The two drivers also
# compare every item in full.
#
# The left-out test file. As in phases 2 to 10, the recorder does not run
# test-validation-evidence-version.R. The brief of phase 11 requires this.
# That test fails on a probe copy that edits an estimator file, and
# R/r6_tteenrollment_weighting.R is an estimator file.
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
#   4. for lrb and dsr, makes the saved files again.
# The driver binds each method of a saved R6 object again from its tree, so
# a replay runs the code of the tree. A replay of lrb calls the method
# load_rawbatch() of the saved study after that new binding. A replay of sip
# calls the private method s6_ipcw_pp() of the saved enrollment after that
# new binding. After the call the driver puts the state back.
# A replay of aqr gives the skeleton the allocated column slots that it had
# in the test call. It binds the skeleton in a new environment under an
# expression of the saved kind, and evaluates the call in that environment.
# Phase 8 of plan 2 did the same for add_rx() (dev/cc36_golden_q8.R).
#
# A replay MUST give the outcome that the call had in the tests. In the
# baseline driver, a replay MUST also give the value of the test call, and
# its arguments after the call.
#
# The synthetic inputs. At least one fixture per branch of each target and of
# each helper that the split makes. Each fixture is registered with the
# outcome it MUST have, "ok" or "error". An "ok" fixture checks the value of
# its branch, or for aqr the caller's skeleton. An "error" fixture names its
# message. A fixture of sip reads a recorded call again and changes one
# input. The driver builds the inputs of a fixture of the other six kinds.
# A fixture of dsr or lrb writes its files into the replay directory, which
# has one path in both drivers. A synthetic call runs with Sys.time() fixed
# at 2026-01-01 00:00:00 UTC.
#
# Stand-ins and mocks. A fixture of lrb uses an environment with the fields
# of a study and the method load_rawbatch() of the tree, in place of a
# RegistryStudy. The fixture of sip without mgcv mocks requireNamespace() in
# the base namespace for the one call, so that it returns FALSE.
#
# The recorded content of each call:
#   - the value with every attribute, and its visibility,
#   - every printed line, and the class and text of every condition,
#   - each argument that is an environment, a data.table or a closure, after
#     the call. The enrollment of sip and the tables of aqr are such
#     arguments. For sip this records the non-function fields of the
#     enrollment after the call,
#   - for aqr, the caller's skeleton binding after the call: its content and
#     its truelength, whether it is the object that the caller passed, and
#     whether the value is that binding.
# The formals of the seven targets are items too. For lrb and sip these are
# the formals of the method. The names of the public methods of
# RegistryStudy and of the private methods of TTEEnrollment are an item.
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
# first line from the header on that ends with "{". The probe of the methods
# lrb and sip records `self`, the object of the call, in place of a formal.
targets <- list(
  aqr = list(
    file = "add_quality_registry.R",
    header = "add_quality_registry <- function(",
    formals = c("skeleton", "dataset", "id_name", "date_col", "codes")
  ),
  fwl = list(
    file = "consort.R",
    header = ".format_window_label <- function(window, window_weeks = NULL) {",
    formals = c("window", "window_weeks")
  ),
  dsr = list(
    file = "dev_source_path.R",
    header = ".dev_source_root <- function(pkg_path) {",
    formals = "pkg_path"
  ),
  fcp = list(
    file = "forest_format.R",
    header = ".ff_conf_pct <- function(conf_level) {",
    formals = "conf_level"
  ),
  pll = list(
    file = "protocol_table.R",
    header = ".protocol_level_label <- function(tx, variable, value) {",
    formals = c("tx", "variable", "value")
  ),
  lrb = list(
    file = "r6_registrystudy_persistence.R",
    header = paste0(
      "RegistryStudy$set(\"public\", \"load_rawbatch\", ",
      "function(batch_number) {"
    ),
    formals = c("self", "batch_number")
  ),
  sip = list(
    file = "r6_tteenrollment_weighting.R",
    header = "  \"s6_ipcw_pp\",",
    formals = c(
      "self",
      "estimate_ipcw_pp_separately_by_treatment",
      "estimate_ipcw_pp_with_gam"
    )
  )
)
kinds_all <- names(targets)
# The kinds that a worker process MUST call in the recording. The measured
# recording has worker calls of these three kinds and of no other target.
# The batch worker .process_one_batch_snapshot() reaches $load_rawbatch()
# through .process_one_batch(). The batch worker .s2_worker() reaches
# s6_ipcw_pp() through $s4_prepare_for_analysis(). Two worker processes
# called .format_window_label(), each twice. The last batch target that each
# had started was .s1e_worker() in one and .s3_ett_worker() in the other.
worker_kinds <- c("fwl", "lrb", "sip")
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
  kinds_all <- c("aqr", "fwl", "dsr", "fcp", "pll", "lrb", "sip")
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
  # A replay of lrb calls the method of the saved study, and a replay of sip
  # calls the private method of the saved enrollment. `...` keeps a missing
  # argument missing.
  fns <- list(
    aqr = ns$add_quality_registry,
    fwl = ns$.format_window_label,
    dsr = ns$.dev_source_root,
    fcp = ns$.ff_conf_pct,
    pll = ns$.protocol_level_label,
    lrb = function(self, ...) .subset2(self, "load_rawbatch")(...),
    sip = function(self, ...) self$.__enclos_env__$private$s6_ipcw_pp(...)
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

  # ---- add_quality_registry() and its caller --------------------------------
  # A table with `alloc` allocated column slots, as the caller had it. A
  # table read from a file holds 0 slots, and the replay keeps that.
  with_alloc <- function(x, alloc) {
    if (is.null(alloc) || !data.table::is.data.table(x)) {
      return(x)
    }
    if (alloc >= length(x)) {
      x <- data.table::setalloccol(x, n = alloc - length(x))
    }
    if (data.table::truelength(x) != alloc) {
      stop("cannot allocate ", alloc, " column slots")
    }
    return(x)
  }
  addr <- function(x) {
    if (!data.table::is.data.table(x)) {
      return(NA_character_)
    }
    return(data.table::address(x))
  }
  # One add_quality_registry() call. The skeleton is bound in a new
  # environment under an expression of kind `how`, and the call is evaluated
  # in that environment. Returns the replay and the caller's binding after
  # the call.
  call_aqr <- function(a, how) {
    e <- new.env(parent = globalenv())
    has_sk <- "skeleton" %in% names(a)
    skeleton <- a[["skeleton"]]
    sk_expr <- switch(
      how,
      name = {
        e$skeleton <- skeleton
        quote(skeleton)
      },
      chain = {
        e$holder <- list(skeleton = skeleton)
        quote(holder$skeleton)
      },
      other = {
        e$skeleton <- skeleton
        quote(identity(skeleton))
      },
      stop("unknown expression kind ", how)
    )
    passed <- addr(skeleton)
    rest <- as.list(arg_call(ns$add_quality_registry,
      a[names(a) != "skeleton"]))[-1L]
    cl <- as.call(c(
      list(ns$add_quality_registry),
      if (has_sk) list(skeleton = sk_expr),
      rest
    ))
    it <- run(eval(cl, e))
    binding <- if (identical(how, "chain")) e$holder$skeleton else e$skeleton
    caller <- list(
      skeleton = clean(binding),
      truelength = if (data.table::is.data.table(binding)) {
        data.table::truelength(binding)
      },
      same_object_as_passed = identical(addr(binding), passed),
      value_is_binding = identical(addr(it$value), addr(binding)),
      value_truelength = if (data.table::is.data.table(it$value)) {
        data.table::truelength(it$value)
      }
    )
    return(list(it = it, caller = caller))
  }

  # ---- One call of a target -------------------------------------------------
  # `rec` is the extra record of a recorded call, or NULL for a synthetic
  # call. Returns the replay and the extra content of the item.
  call_plain <- function(kind, a, rec = NULL, pid = NULL) {
    if (kind == "aqr") {
      # The skeleton keeps the column slots of the test call.
      sk <- a["skeleton"]
      a <- realloc(a)
      if ("skeleton" %in% names(sk)) {
        a["skeleton"] <- list(with_alloc(sk[[1L]], rec$alloc))
      }
    } else {
      a <- realloc(a)
    }
    for (v in a) {
      rebind(v)
    }
    # The saved files of lrb and dsr live at the paths of the test call, so
    # two runs of this script share them. A lock directory keeps the make,
    # the call and the delete of one run apart from those of another.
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
    caller <- NULL
    if (kind == "aqr") {
      x <- call_aqr(a, rec$how %||% "name")
      it <- x$it
      caller <- x$caller
    } else {
      it <- run(eval(arg_call(fns[[kind]], a)))
    }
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
    if (kind == "aqr") {
      extra$caller <- caller
    }
    unlink(rev(made), recursive = TRUE)
    return(list(it = it, extra = extra))
  }

  disk_lock <- file.path(dirname(tempdir()), "cc36_golden_r11_disk.lock")
  # The saved files of a call of lrb or dsr. Each saved directory and file is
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
    # The probe saves the files of lrb at the end of the call. See the probe.
    if (r$kind == "lrb") {
      r$extra$disk <- z$disk
    }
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

  # ---- The synthetic inputs of add_quality_registry() ---------------------
  # A skeleton of persons 1 to 3: annual rows to 2019, then weekly rows
  # 2020-01 to 2020-53.
  skel <- function(ids = 1:3) {
    return(ns$create_skeleton(
      ids,
      isoyear_min = 2020L,
      isoyearweek_max = "2020-53"
    ))
  }
  # Registry rows: one before the weekly rows, one NA severity, one NA tia.
  qreg <- function() {
    return(data.table::data.table(
      lopnr = c(1L, 1L, 2L, 3L),
      event_date = as.Date(c(
        "2020-03-15", "2019-06-01", "2020-06-20", "2020-06-21"
      )),
      severity = c(5, 18, NA, 20),
      tia = c(1L, 0L, 1L, NA)
    ))
  }
  # `pid`, not `id`: inside `[` a name `id` is the column.
  weeks_on <- function(v, col, pid) {
    keep <- v$id == pid & v[[col]] %in% TRUE
    return(sort(v$isoyearweek[keep]))
  }
  aqr <- function(tag, expect, skeleton = skel(), dataset = qreg(),
                  check = NULL, must = NULL, how = "name", alloc = NULL,
                  ...) {
    tag <- paste0("aqr_syn_", tag)
    # A table read back from a serialization holds 0 slots, as a table read
    # from a file does.
    if (identical(alloc, 0L)) {
      skeleton <- unserialize(serialize(skeleton, NULL))
      stopifnot(data.table::truelength(skeleton) == 0L)
    }
    a <- c(list(skeleton = skeleton, dataset = dataset), list(...))
    x <- call_plain("aqr", a, list(how = how, alloc = alloc))
    put(tag, expect, x$it, x$extra, must)
    if (expect == "error" && is.null(must)) {
      stop("fixture ", tag, " names no message")
    }
    if (expect == "ok" && !shows(check, x$it$value, x$extra$caller)) {
      reach_fail(tag, "the skeleton does not show the branch")
    }
    return(invisible(NULL))
  }
  aqr("flag", "ok", id_name = "lopnr", date_col = "event_date",
    codes = list(reg_event = TRUE),
    check = function(v, cl) {
      return(identical(weeks_on(v, "reg_event", 1L), c("2019-**", "2020-11")) &&
        !anyNA(v$reg_event) && isTRUE(cl$value_is_binding))
    })
  aqr("call_expr", "ok", id_name = "lopnr", date_col = "event_date",
    codes = list(reg_severe = quote(severity >= 15)),
    check = function(v, cl) {
      return(identical(weeks_on(v, "reg_severe", 1L), "2019-**") &&
        identical(weeks_on(v, "reg_severe", 2L), character()) &&
        identical(weeks_on(v, "reg_severe", 3L), "2020-25"))
    })
  aqr("name_expr", "ok", id_name = "lopnr", date_col = "event_date",
    codes = list(reg_tia = quote(tia)),
    check = function(v, cl) {
      return(identical(weeks_on(v, "reg_tia", 1L), "2020-11") &&
        identical(weeks_on(v, "reg_tia", 3L), character()) &&
        is.logical(v$reg_tia))
    })
  aqr("two_codes", "ok", id_name = "lopnr", date_col = "event_date",
    codes = list(reg_event = TRUE, reg_severe = quote(severity >= 15)),
    check = function(v, cl) {
      return(all(c("reg_event", "reg_severe") %in% names(v)) &&
        !anyNA(v$reg_severe))
    })
  # The join reads the column of the skeleton when the skeleton already has
  # a column of that name, so the column keeps its values. That is the
  # behaviour at ea16b682, and the fixture pins it.
  aqr("existing_column", "ok",
    skeleton = local({
      sk <- skel()
      sk[, reg_event := FALSE]
      sk
    }),
    id_name = "lopnr", date_col = "event_date",
    codes = list(reg_event = TRUE),
    check = function(v, cl) {
      return(identical(weeks_on(v, "reg_event", 2L), character()) &&
        identical(sum(is.na(v$reg_event)), 0L) &&
        isTRUE(cl$same_object_as_passed))
    })
  aqr("empty_codes", "ok", id_name = "lopnr", date_col = "event_date",
    codes = list(),
    check = function(v, cl) {
      return(identical(names(v), names(skel())) &&
        isTRUE(cl$value_is_binding))
    })
  aqr("codes_default", "ok", id_name = "lopnr", date_col = "event_date",
    check = function(v, cl) identical(names(v), names(skel())))
  aqr("no_date_col", "error", id_name = "lopnr", date_col = "nope",
    codes = list(reg_event = TRUE),
    must = "date_col 'nope' not found in dataset.")
  aqr("bad_code", "error", id_name = "lopnr", date_col = "event_date",
    codes = list(reg_x = 5),
    must = "codes[['reg_x']] must be TRUE or a quote() expression, got: numeric")
  aqr("false_code", "error", id_name = "lopnr", date_col = "event_date",
    codes = list(reg_x = FALSE),
    must = "codes[['reg_x']] must be TRUE or a quote() expression, got: logical")
  aqr("eval_error", "error", id_name = "lopnr", date_col = "event_date",
    codes = list(reg_x = quote(cc36_nope + 1)),
    must = "Error evaluating expression for 'reg_x': object 'cc36_nope' not found")
  aqr("bad_id", "error", id_name = "nope", date_col = "event_date",
    codes = list(reg_event = TRUE), must = "nope")
  aqr("growth_name", "ok", id_name = "lopnr", date_col = "event_date",
    codes = list(reg_event = TRUE), alloc = 0L,
    check = function(v, cl) {
      return(isFALSE(cl$same_object_as_passed) &&
        isTRUE(cl$value_is_binding) && any(v$reg_event))
    })
  aqr("growth_chain", "ok", id_name = "lopnr", date_col = "event_date",
    codes = list(reg_event = TRUE), alloc = 0L, how = "chain",
    check = function(v, cl) {
      return(isFALSE(cl$same_object_as_passed) && isTRUE(cl$value_is_binding))
    })
  aqr("growth_other", "ok", id_name = "lopnr", date_col = "event_date",
    codes = list(reg_event = TRUE), alloc = 0L, how = "other",
    check = function(v, cl) {
      return(isTRUE(cl$same_object_as_passed) && isFALSE(cl$value_is_binding))
    },
    must = paste0(
      "add_quality_registry() cannot write its new columns back to the ",
      "table it was given."
    ))
  aqr("forced_codes", "error", id_name = "lopnr", date_col = "event_date",
    codes = bad_arg(), must = "cc36 forced")

  # ---- The synthetic inputs of .format_window_label() ---------------------
  fwl <- function(tag, expect, a, want = NULL, must = NULL) {
    syn("fwl", tag, expect, a, if (!expect == "error") is_out(want), must)
  }
  fwl("before_and_after", "ok",
    list(window = "lifetime_before_and_after_baseline"),
    want = "lifetime before and after baseline")
  fwl("before", "ok", list(window = "lifetime_before_baseline"),
    want = "lifetime before baseline")
  fwl("before_weeks_given", "ok",
    list(window = "lifetime_before_baseline", window_weeks = 52),
    want = "lifetime before baseline")
  fwl("null", "ok", list(window = NULL), want = NA_character_)
  fwl("null_both", "ok", list(window = NULL, window_weeks = NULL),
    want = NA_character_)
  fwl("weeks", "ok", list(window = 52), want = "52 weeks before baseline")
  fwl("weeks_given", "ok", list(window = "cc36", window_weeks = 26),
    want = "26 weeks before baseline")
  fwl("char_number", "ok", list(window = "104"),
    want = "104 weeks before baseline")
  fwl("char_text", "ok", list(window = "cc36"), want = NA_character_)
  fwl("char_na", "ok", list(window = NA_character_), want = NA_character_)
  fwl("char_inf", "ok", list(window = "Inf"), want = "ever before baseline")
  fwl("logical", "ok", list(window = TRUE), want = NA_character_)
  fwl("num_na", "ok", list(window = NA_real_), want = NA_character_)
  fwl("inf", "ok", list(window = Inf), want = "ever before baseline")
  fwl("fraction", "ok", list(window = 52.9), want = "52 weeks before baseline")
  fwl("integer", "ok", list(window = 13L), want = "13 weeks before baseline")
  fwl("char_two", "error", list(window = c("1", "2")),
    must = "the condition has length > 1")
  fwl("num_two", "error", list(window = c(1, 2)),
    must = "'length = 2' in coercion to 'logical(1)'")
  fwl("forced_weeks", "error", list(window = 52, window_weeks = bad_arg()),
    must = "cc36 forced")

  # ---- The synthetic inputs of .dev_source_root() -------------------------
  # Each fixture makes its directory under the replay directory, which has
  # one path in both drivers.
  dsr_dir <- function(tag, desc = "Package: swereg", r_files = "a.R",
                      meta = FALSE) {
    root <- file.path(replay_dir, "dsr", tag, "swereg")
    dir.create(root, recursive = TRUE)
    if (!is.null(desc)) {
      writeLines(desc, file.path(root, "DESCRIPTION"))
    }
    if (!is.null(r_files)) {
      dir.create(file.path(root, "R"))
      for (f in r_files) {
        writeLines("f <- function() NULL", file.path(root, "R", f))
      }
    }
    if (meta) {
      dir.create(file.path(root, "Meta"))
      saveRDS(list(), file.path(root, "Meta", "package.rds"))
    }
    return(root)
  }
  dsr <- function(tag, expect, pkg_path, want = NULL, must = NULL) {
    syn("dsr", tag, expect, list(pkg_path = pkg_path),
      if (expect == "ok") is_out(want), must)
  }
  dsr("empty", "ok", "", want = NULL)
  root <- dsr_dir("source")
  dsr("source", "ok", root, want = root)
  root <- dsr_dir("inst")
  dir.create(file.path(root, "inst"))
  dsr("inst", "ok", file.path(root, "inst"), want = root)
  dsr("installed", "ok", dsr_dir("installed", meta = TRUE), want = NULL)
  dsr("no_description", "ok", dsr_dir("no_description", desc = NULL),
    want = NULL)
  dsr("description_malformed", "ok",
    dsr_dir("description_malformed", desc = "cc36 not a field"), want = NULL)
  dsr("description_no_package", "ok",
    dsr_dir("description_no_package", desc = "Title: cc36"), want = NULL)
  dsr("other_package", "ok",
    dsr_dir("other_package", desc = "Package: cc36"), want = NULL)
  dsr("no_r_dir", "ok", dsr_dir("no_r_dir", r_files = NULL), want = NULL)
  dsr("r_dir_no_source", "ok",
    dsr_dir("r_dir_no_source", r_files = c("swereg.rdb", "notes.txt")),
    want = NULL)
  dsr("absent", "ok", file.path(replay_dir, "dsr", "cc36_absent"),
    want = NULL)
  dsr("na", "error", NA_character_,
    must = "missing value where TRUE/FALSE needed")
  dsr("forced", "error", bad_arg(), must = "cc36 forced")

  # ---- The synthetic inputs of .ff_conf_pct() -----------------------------
  fcp_msg <- "conf_level must be a single number strictly between 0 and 1"
  fcp <- function(tag, conf_level, want = NULL) {
    if (is.null(want)) {
      syn("fcp", tag, "error", list(conf_level = conf_level), must = fcp_msg)
    } else {
      syn("fcp", tag, "ok", list(conf_level = conf_level), is_out(want))
    }
  }
  fcp("p95", 0.95, "95")
  fcp("p975", 0.975, "97.5")
  fcp("p90", 0.9, "90")
  fcp("third", 1 / 3, "33.33333")
  fcp("small", 0.0000123, "0.00123")
  fcp("two", c(0.9, 0.95))
  fcp("empty", numeric(0))
  fcp("null", NULL)
  fcp("char", "0.95")
  fcp("logical", TRUE)
  fcp("logical_na", NA)
  fcp("num_na", NA_real_)
  fcp("nan", NaN)
  fcp("inf", Inf)
  fcp("minus_inf", -Inf)
  fcp("zero", 0)
  fcp("one", 1)
  fcp("one_int", 1L)
  fcp("negative", -0.5)
  fcp("above", 1.5)
  syn("fcp", "forced", "error", list(conf_level = bad_arg()),
    must = "cc36 forced")

  # ---- The synthetic inputs of .protocol_level_label() --------------------
  pll_tx <- function(impl = list(
                       variable = "rx",
                       intervention_value = 1,
                       comparator_value = 0
                     ),
                     arms = list(intervention = "Drug", comparator = "No drug")) {
    return(list(implementation = impl, arms = arms))
  }
  pll <- function(tag, expect, tx, variable, value, want = NULL,
                  must = NULL) {
    syn("pll", tag, expect, list(tx = tx, variable = variable, value = value),
      if (expect == "ok") is_out(want), must)
  }
  pll("intervention", "ok", pll_tx(), "rx", 1, "Drug")
  pll("comparator", "ok", pll_tx(), "rx", 0, "No drug")
  pll("level_as_text", "ok", pll_tx(), "rx", "1", "Drug")
  pll("no_match", "ok", pll_tx(), "rx", 5, "5")
  pll("other_variable", "ok", pll_tx(), "zz", 1, "1")
  pll("two_values", "ok", pll_tx(), "rx", c(1, 0), "1, 0")
  pll("empty_value", "ok", pll_tx(), "rx", NULL, "(not specified)")
  pll("no_arms", "ok", pll_tx(arms = NULL), "rx", 1, "1")
  pll("intervention_unlabelled", "ok",
    pll_tx(arms = list(comparator = "No drug")), "rx", 1, "1")
  pll("intervention_level_null", "ok",
    pll_tx(impl = list(variable = "rx", comparator_value = 1)), "rx", 1,
    "No drug")
  pll("both_levels_match", "ok",
    pll_tx(impl = list(variable = "rx", intervention_value = 1,
      comparator_value = 1)), "rx", 1, "Drug")
  pll("variable_combined", "ok",
    pll_tx(impl = list(variable_combined = c("a", "b"),
      intervention_value = "x")), "a__b", "x", "Drug")
  pll("tx_null", "ok", NULL, NA_character_, 1, "1")
  pll("label_empty", "ok",
    pll_tx(arms = list(intervention = "", comparator = "No drug")), "rx", 1,
    "1")
  pll("forced_variable", "error", pll_tx(), bad_arg(), 1,
    must = "cc36 forced")
  pll("lazy_variable", "ok", pll_tx(), bad_arg(), c(1, 2), "1, 2")
  pll("tx_atomic", "error", "cc36", "rx", 1,
    must = "subscript out of bounds")

  # ---- The synthetic inputs of RegistryStudy$load_rawbatch() --------------
  # A stand-in of a RegistryStudy: an environment with the fields that the
  # method reads, and the method of the tree bound to it. Its rawbatch
  # directory lies under the replay directory.
  lrb_obj <- function(tag, groups, n_batches = 2L, roster = NULL) {
    obj <- new.env(parent = emptyenv())
    obj$n_batches <- n_batches
    obj$group_names <- groups
    obj$data_rawbatch_dir <- file.path(replay_dir, "lrb", tag)
    obj$matched_set_roster <- roster
    enc <- new.env(parent = ns)
    enc$self <- obj
    f <- ns$RegistryStudy$public_methods$load_rawbatch
    environment(f) <- enc
    obj$load_rawbatch <- f
    dir.create(obj$data_rawbatch_dir, recursive = TRUE)
    return(obj)
  }
  lrb_write <- function(obj, batch, group, x) {
    qs2::qs_save(x, file.path(
      obj$data_rawbatch_dir,
      sprintf("%05d_rawbatch_%s.qs2", batch, group)
    ))
    return(invisible(NULL))
  }
  lrb_dt <- function(v) data.table::data.table(lopnr = 1:2, v = v)
  lrb <- function(tag, expect, obj, batch_number, check = NULL, must = NULL) {
    syn("lrb", tag, expect, list(self = obj, batch_number = batch_number),
      check, must)
  }
  o <- lrb_obj("below", "g1")
  lrb("below", "error", o, 0L,
    must = "batch_number must be between 1 and 2 (got 0)")
  o <- lrb_obj("above", "g1")
  lrb("above", "error", o, 3L,
    must = "batch_number must be between 1 and 2 (got 3)")
  o <- lrb_obj("na", "g1")
  lrb("na", "error", o, NA_integer_,
    must = "missing value where TRUE/FALSE needed")
  o <- lrb_obj("table", "g1")
  lrb_write(o, 2L, "g1", lrb_dt("a"))
  lrb("table", "ok", o, 2L, function(v, a) {
    return(identical(names(v), "g1") && data.table::is.data.table(v$g1) &&
      identical(v$g1$v, c("a", "a")))
  })
  o <- lrb_obj("list", "g2")
  lrb_write(o, 1L, "g2", list(x = lrb_dt("x"), y = lrb_dt("y")))
  lrb("list", "ok", o, 1L, function(v, a) identical(names(v), c("x", "y")))
  o <- lrb_obj("list_overwrites", c("x", "g2"))
  lrb_write(o, 1L, "x", lrb_dt("first"))
  lrb_write(o, 1L, "g2", list(x = lrb_dt("second")))
  lrb("list_overwrites", "ok", o, 1L, function(v, a) {
    return(identical(names(v), "x") && identical(v$x$v, c("second", "second")))
  })
  o <- lrb_obj("two_groups", c("g1", "g2"))
  lrb_write(o, 1L, "g1", lrb_dt("a"))
  lrb_write(o, 1L, "g2", list(x = lrb_dt("x")))
  lrb("two_groups", "ok", o, 1L,
    function(v, a) identical(names(v), c("g1", "x")))
  o <- lrb_obj("missing", c("g1", "g2"))
  lrb_write(o, 1L, "g1", lrb_dt("a"))
  lrb("missing", "error", o, 1L, must = paste0(
    "Rawbatch file missing: ",
    file.path(o$data_rawbatch_dir, "00001_rawbatch_g2.qs2")
  ))
  o <- lrb_obj("roster", "g1", roster = list(lrb_dt("r")))
  lrb_write(o, 1L, "g1", lrb_dt("a"))
  lrb_write(o, 1L, "roster", lrb_dt("r"))
  lrb("roster", "ok", o, 1L, function(v, a) {
    return(identical(names(v), c("g1", "roster")) &&
      identical(v$roster$v, c("r", "r")))
  })
  o <- lrb_obj("roster_missing", "g1", roster = list(lrb_dt("r")))
  lrb_write(o, 1L, "g1", lrb_dt("a"))
  lrb("roster_missing", "error", o, 1L, must = "Rawbatch file missing: ")
  o <- lrb_obj("no_groups", NULL)
  lrb("no_groups", "ok", o, 1L, is_out(list()))
  o <- lrb_obj("forced", "g1")
  lrb("forced", "error", o, bad_arg(), must = "cc36 forced")

  # ---- The derived inputs of TTEEnrollment private s6_ipcw_pp() -----------
  # Each reads a recorded call that returned, and changes one input. The
  # enrollment of the call is the argument `self`. It is an environment, so
  # a check reads it after the call.
  sip_f <- template("sip", function(r, z) {
    return(z$ok && inherits(r$args$self, "TTEEnrollment") &&
      "person_weeks" %in% names(r$args$self$data) &&
      nrow(r$args$self$time_zero_deviation) > 0L)
  })
  # The data of the enrollment with the columns `drop` removed and the
  # columns `add` added, as a new table.
  sip_data <- function(r, drop = character(), add = list()) {
    d <- data.table::copy(r$args$self$data)
    for (nm in intersect(drop, names(d))) {
      data.table::set(d, j = nm, value = NULL)
    }
    for (nm in names(add)) {
      data.table::set(d, j = nm, value = add[[nm]])
    }
    r$args$self$data <- d
    return(r)
  }
  sip_arg <- function(nm, value) {
    return(function(r) {
      r$args[nm] <- list(value)
      return(r)
    })
  }
  sip_formulas <- function(want) {
    return(function(x, r) {
      return(identical(names(r$args$self$ipcw_formulas), want) &&
        "analysis_weight_pp_trunc" %in% names(r$args$self$data))
    })
  }
  arms <- c("the intervention arm", "the comparator arm")
  rec_syn("sip", sip_f, "by_arm", "ok",
    sip_arg("estimate_ipcw_pp_separately_by_treatment", TRUE),
    sip_formulas(arms))
  rec_syn("sip", sip_f, "pooled", "ok",
    sip_arg("estimate_ipcw_pp_separately_by_treatment", FALSE),
    sip_formulas("the pooled cohort"))
  rec_syn("sip", sip_f, "glm", "ok",
    sip_arg("estimate_ipcw_pp_with_gam", FALSE), sip_formulas(arms))
  rec_syn("sip", sip_f, "gam", "ok",
    sip_arg("estimate_ipcw_pp_with_gam", TRUE), sip_formulas(arms))
  rec_syn("sip", sip_f, "no_person_weeks", "ok", function(r) {
    return(sip_data(r, drop = "person_weeks"))
  }, function(x, r) {
    return(!"person_weeks" %in% names(r$args$self$data) &&
      "ipcw_pp" %in% names(r$args$self$data))
  })
  rec_syn("sip", sip_f, "old_weights", "ok", function(r) {
    n <- nrow(r$args$self$data)
    return(sip_data(r, add = list(ipcw_pp = rep(99, n),
      ipcw_pp_loss = rep(99, n))))
  }, function(x, r) {
    w <- r$args$self$data$ipcw_pp
    return(is.numeric(w) && !any(w == 99, na.rm = TRUE))
  })
  rec_syn("sip", sip_f, "not_trial", "error", function(r) {
    r$args$self$data_level <- "person_week"
    return(r)
  }, must = "s6_ipcw_pp() requires trial level data.")
  rec_syn("sip", sip_f, "no_ipw", "error", function(r) {
    return(sip_data(r, drop = "ipw"))
  }, must = "s6_ipcw_pp() requires 'ipw' column. Run $s2_ipw() first.")
  sip_prep <- paste0(
    "s6_ipcw_pp() needs the columns event, censor_loss, censor_deviation ",
    "and the time-zero record."
  )
  rec_syn("sip", sip_f, "no_event", "error", function(r) {
    return(sip_data(r, drop = "event"))
  }, must = sip_prep)
  rec_syn("sip", sip_f, "no_censor_deviation", "error", function(r) {
    return(sip_data(r, drop = "censor_deviation"))
  }, must = sip_prep)
  rec_syn("sip", sip_f, "no_time_zero", "error", function(r) {
    r$args$self$time_zero_deviation <- NULL
    return(r)
  }, must = sip_prep)
  rec_syn("sip", sip_f, "no_mgcv", "error", function(r) {
    r <- sip_arg("estimate_ipcw_pp_with_gam", TRUE)(r)
    r$extra$mocks[["base::requireNamespace"]] <- function(...) FALSE
    return(r)
  }, must = "Package 'mgcv' is required for use_gam = TRUE.")
  rec_syn("sip", sip_f, "time_zero_empty", "ok", function(r) {
    r$args$self$time_zero_deviation <- r$args$self$time_zero_deviation[0L]
    return(r)
  }, function(x, r) all(r$args$self$data$ipcw_pp_time_zero == 1))
  rec_syn("sip", sip_f, "forced_gam", "error",
    sip_arg("estimate_ipcw_pp_with_gam", bad_arg()), must = "cc36 forced")
  rec_syn("sip", sip_f, "lazy_gam", "error", function(r) {
    r <- sip_arg("estimate_ipcw_pp_with_gam", bad_arg())(r)
    r$args$self$data_level <- "person_week"
    return(r)
  }, must = "s6_ipcw_pp() requires trial level data.")

  # ---- Formals and methods -------------------------------------------------
  fm <- function(f) {
    return(lapply(formals(f), deparse))
  }
  fmls <- lapply(fns, fm)
  fmls$lrb <- fm(ns$RegistryStudy$public_methods$load_rawbatch)
  fmls$sip <- fm(ns$TTEEnrollment$private_methods$s6_ipcw_pp)
  save_item("formals", fmls)
  save_item("methods", list(
    registry_study_public = sort(names(ns$RegistryStudy$public_methods)),
    registry_study_private = sort(names(ns$RegistryStudy$private_methods)),
    tte_enrollment_public = sort(names(ns$TTEEnrollment$public_methods)),
    tte_enrollment_private = sort(names(ns$TTEEnrollment$private_methods))
  ))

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
tmp <- tempfile("cc36_golden_r11_")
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
    # The files that a call of dsr can read. DESCRIPTION and
    # Meta/package.rds are saved with their bytes. The .R files in R/ are
    # saved as paths without bytes. The directories that the call reads are
    # saved when they exist.
    .cc36_dsr_disk <- function(pkg_path) {
      if (
        !is.character(pkg_path) || length(pkg_path) != 1L ||
          is.na(pkg_path) || !nzchar(pkg_path)
      ) {
        return(NULL)
      }
      p <- if (basename(pkg_path) == "inst") dirname(pkg_path) else pkg_path
      out <- .cc36_disk(c(
        file.path(p, "Meta", "package.rds"),
        file.path(p, "DESCRIPTION")
      ))
      full_of <- function(x) {
        return(if (startsWith(x, "/")) x else file.path(getwd(), x))
      }
      if (!startsWith(pkg_path, "/")) {
        out$cwd <- getwd()
      }
      full <- full_of(p)
      r_dir <- file.path(full, "R")
      ds <- c(full_of(pkg_path), full, r_dir, file.path(full, "Meta"))
      out$dirs <- unique(c(out$dirs, ds[dir.exists(ds)]))
      r_files <- list.files(r_dir, pattern = "\\.R$", full.names = TRUE)
      out$empty <- r_files[!dir.exists(r_files)]
      return(out)
    }
    # The files that a call of lrb can read. These are the rawbatch file of
    # each group for the batch, and the roster file of a study with a
    # roster. The probe runs this at the end of the call, and only when the
    # rawbatch directory of the study is already resolved. A read of an
    # unresolved CandidatePath resolves it, which changes the study.
    .cc36_lrb_disk <- function(self, batch_number) {
      cp <- self$data_rawbatch_cp
      if (!inherits(cp, "CandidatePath") || !isTRUE(cp$is_resolved())) {
        return(NULL)
      }
      paths <- file.path(
        self$data_rawbatch_dir,
        sprintf("%05d_rawbatch_%s.qs2", batch_number, self$group_names)
      )
      if (!is.null(self$matched_set_roster)) {
        paths <- c(paths, .roster_rawbatch_path(self, batch_number))
      }
      return(.cc36_disk(paths))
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
        # `self` of the methods lrb and sip is a binding of the enclosing
        # environment of the method, not a formal.
        if (nm == "self" || !eval(call("missing", as.name(nm)), env)) {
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
      # The column slots of the skeleton and the kind of the skeleton
      # expression of the caller.
      if (identical(kind, "aqr")) {
        if (data.table::is.data.table(a[["skeleton"]])) {
          extra$alloc <- data.table::truelength(a[["skeleton"]])
        }
        x <- eval(call("substitute", as.name("skeleton")), env)
        extra$how <- if (is.name(x)) {
          "name"
        } else if (.is_rebindable_dt(x)) {
          "chain"
        } else {
          "other"
        }
      }
      if (identical(kind, "dsr")) {
        extra$disk <- tryCatch(
          .cc36_dsr_disk(a[["pkg_path"]]),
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
      .cc36_state[[id]] <- list(
        refs = refs,
        self = if (identical(kind, "lrb")) a[["self"]],
        batch_number = if (identical(kind, "lrb")) a[["batch_number"]]
      )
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
          # The files of lrb. The call does not change them.
          disk <- if (identical(kind, "lrb")) {
            tryCatch(
              .cc36_lrb_disk(st$self, st$batch_number),
              error = function(e) NULL
            )
          }
          .cc36_save(
            list(ok = ok, value = if (ok) value, refs = st$refs, disk = disk),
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
