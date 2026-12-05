# Usage: Rscript dev/cc36_golden_r10.R [<current tree> [<recording dir>]]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 10 of swereg #36 plan 3 splits six expressions into helpers:
#   - .code_registry_fingerprints() (kind "crf")
#   - .render_consort_sidecars() (kind "rcs")
#   - .meta_matches_pipeline() (kind "mmp")
#   - .tte_ipcw_fit_one() (kind "ifo")
#   - .format_enrollment_summary() (kind "fes")
#   - .write_provenance() (kind "wpv")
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
#     namespace, because a test mock is such a function.
# An argument whose promise stops when the probe forces it is saved as the
# class and text of its error. The probe then stops the call with that error,
# which is the error the target gives when it forces the argument. A replay
# passes a promise that stops with the same class and text.
# At the end of the call the probe saves the outcome, the value and each
# argument that the call can change by reference. The outcome is "returned"
# or "stopped". A closure is such an argument, because it changes its own
# environment.
#
# The clock. .write_provenance() writes the time of .export_timestamp() into
# its workbook. In a test call that time comes after the time that the probe
# saves, so the two can fall in different seconds. So the baseline driver
# checks a replay of wpv against its test call on the outcome only. It checks
# each replay of the other five kinds against the value of its test call in
# full, with no mask. The two drivers pin the clock, and compare every item
# in full, wpv included.
#
# The files of rcs. .render_consort_sidecars() writes a PNG file and a PDF
# file into its argument `output_dir`. A replay of rcs uses the output_dir of
# its call. A lock directory keeps two runs of this script apart while each
# makes, reads and deletes these files. Before the call the driver lists the
# files under output_dir with their md5. After the call it records each file
# that is new or changed, by its path relative to output_dir, and then
# deletes each such file and each directory that the call made.
# A PNG file is recorded by its size and md5. A PDF file is recorded as in
# phase 6 of plan 1 (dev/cc36_golden_p6.R). cairo writes the clock time into
# /CreationDate, and it compresses that value into an object stream. So a PDF
# item records the size and md5 of the bytes outside these masked ranges, and
# the size and md5 of each stream, decompressed where it decompresses:
#   - the value of every /CreationDate and /ModDate, in plain bytes or in a
#     decompressed stream: overwritten with "0" characters of the same
#     length;
#   - the compressed data of a stream whose decompressed bytes hold one of
#     those dates, and the digits of its /Length value;
#   - the compressed data of the /XRef stream and the digits of its /Length
#     value (byte offsets);
#   - a classic "xref" table up to "trailer" (byte offsets);
#   - the digits after the last "startxref" (a byte offset).
# The driver prints PDF_RECORD with the raw size of each PDF, which it does
# not save.
#
# The left-out test file. As in phases 2 to 9, the recorder does not run
# test-validation-evidence-version.R. The brief of phase 10 requires this.
# That test fails on a probe copy that edits an estimator file, and
# R/tte_ipcw_helpers.R is an estimator file.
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
#      and Sys.time() return the saved time.
# The driver binds each method of a saved R6 object again from its tree, so
# a replay runs the code of the tree. After the call the driver puts the
# state back.
#
# A replay MUST give the outcome that the call had in the tests. In the
# baseline driver, a replay of a kind other than wpv MUST also give the value
# of the test call, and its arguments after the call.
#
# The synthetic inputs. At least one fixture per branch of each target and of
# each helper that the split makes. Each fixture is registered with the
# outcome it MUST have, "ok" or "error". An "ok" fixture checks the value of
# its branch, or for rcs and wpv what the call wrote. An "error" fixture
# names its message. A fixture of rcs reads a recorded call again and
# changes one input. The driver builds the inputs of a fixture of the other
# five kinds. A synthetic call runs with Sys.time() fixed at 2026-01-01
# 00:00:00 UTC.
#
# Stand-ins and mocks. A fixture of fes or wpv uses a list in place of a
# TTEPlan, and mocks the functions that read the plan. A fes fixture mocks
# .plan_cohort_counts(), .attrition_overall(), .baseline_count(),
# .plan_cohort_flow() and .flow_post_draw_steps(). A wpv fixture mocks
# .plan_ett_reported() and .plan_computing_versions(). A fixture of ifo with
# a predict failure uses the function cc36_pred() of the global environment,
# which the formula reaches through the namespace. It stops at its first
# call inside a call of stats::predict().
#
# The recorded content of each call:
#   - the value with every attribute, and its visibility,
#   - every printed line, and the class and text of every condition,
#   - each argument that is an environment, a data.table or a closure, after
#     the call. The workbook of wpv is such an argument,
#   - for rcs, the files that the call wrote.
# The formals of the six targets are items too.
#
# Pinned values. Both drivers pin the clock and the process id. The only
# mask is the PDF mask above.
#
# Dropped content. As rule 4 of the contract requires, the driver drops the
# .internal.selfref pointer of a data.table. It records an environment by its
# bindings, and a function by its text. A formula is recorded by its text,
# so its environment is dropped. A closure argument is recorded by the
# bindings of its environment. An R6 object is an environment. Its methods,
# its active bindings and its .__enclos_env__ binding are not recorded. The
# private fields of an R6 object are recorded through its .__enclos_env__,
# also for an R6 object in a field of another object.
# A reference object of the methods package, such as an openxlsx workbook,
# is recorded by its declared fields. Its class definition, which holds an
# external pointer, is not recorded. A binding whose read stops, such as
# one that holds the missing argument, is recorded as the text of its error.
# Nothing else of a recorded value is dropped.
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


# The six targets: the kind of a call, the file and the header line of the
# probe, and the formals that the probe records. The probe goes after the
# first line from the header on that ends with "{".
targets <- list(
  crf = list(
    file = "code_identity.R",
    header = ".code_registry_fingerprints <- function(code_registry) {",
    formals = "code_registry"
  ),
  rcs = list(
    file = "consort.R",
    header = ".render_consort_sidecars <- function(",
    formals = c(
      "plan", "ec", "eid", "label", "output_dir", "img_basename"
    )
  ),
  mmp = list(
    file = "skeleton_meta.R",
    header = ".meta_matches_pipeline <- function(",
    formals = c(
      "meta", "framework_hash", "trim_hash", "phase_order",
      "randvars_hashes", "current_fps"
    )
  ),
  ifo = list(
    file = "tte_ipcw_helpers.R",
    header = ".tte_ipcw_fit_one <- function(",
    formals = c(
      "fit_data", "cause_col", "terms", "role", "cause", "label", "use_gam"
    )
  ),
  fes = list(
    file = "tteplan_attrition_sheet.R",
    header = ".format_enrollment_summary <- function(plan, eid) {",
    formals = c("plan", "eid")
  ),
  wpv = list(
    file = "tteplan_spec_summary_sheet.R",
    header = ".write_provenance <- function(wb, plan) {",
    formals = c("wb", "plan")
  )
)
kinds_all <- names(targets)
# The kinds that a worker process MUST call in the recording. The measured
# recording has worker calls of these two kinds and of no other target.
# The batch worker .process_one_batch_snapshot() reaches
# .meta_matches_pipeline() through .process_one_batch(). The batch worker
# .s2_worker() reaches .tte_ipcw_fit_one() through
# $s4_prepare_for_analysis().
worker_kinds <- c("mmp", "ifo")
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
  kinds_all <- c("crf", "rcs", "mmp", "ifo", "fes", "wpv")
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
    crf = ns$.code_registry_fingerprints,
    rcs = ns$.render_consort_sidecars,
    mmp = ns$.meta_matches_pipeline,
    ifo = ns$.tte_ipcw_fit_one,
    fes = ns$.format_enrollment_summary,
    wpv = ns$.write_provenance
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

  # ---- One call of a plain target --------------------------------------------
  # `rec` is the extra record of a recorded call, or NULL for a synthetic
  # call. Returns the replay and the extra content of the item.
  call_plain <- function(kind, a, rec = NULL, pid = NULL) {
    a <- realloc(a)
    for (v in a) {
      rebind(v)
    }
    # The files of rcs go to the output_dir of the call. A lock directory
    # keeps the call, the read and the delete of one run of this script apart
    # from those of another.
    out_dir <- if (kind == "rcs") output_dir_of(a)
    if (!is.null(out_dir)) {
      while (!dir.create(disk_lock, showWarnings = FALSE)) {
        Sys.sleep(0.05)
      }
      on.exit(unlink(disk_lock, recursive = TRUE), add = TRUE)
    }
    before <- files_before(out_dir)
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
    extra <- list(
      value = value_of(kind, it$value),
      refs = lapply(ref_args(a), ref_content)
    )
    if (kind == "rcs") {
      extra$files <- files_after(out_dir, before)
    }
    return(list(it = it, extra = extra))
  }

  disk_lock <- file.path(dirname(tempdir()), "cc36_golden_r10_disk.lock")
  # The output_dir of a call of rcs, when it is one non-empty string.
  output_dir_of <- function(a) {
    d <- a[["output_dir"]]
    if (is.character(d) && length(d) == 1L && !is.na(d) && nzchar(d)) {
      return(d)
    }
    return(NULL)
  }
  # The files under `dir` before the call, with their md5, and the top
  # directory that the call can make. `top` is NULL when `dir` exists, as a
  # directory or as a file.
  files_before <- function(dir) {
    if (is.null(dir)) {
      return(NULL)
    }
    top <- NULL
    if (!file.exists(dir)) {
      top <- dir
      while (!file.exists(dirname(top))) {
        top <- dirname(top)
      }
    }
    rel <- if (dir.exists(dir)) {
      sort(list.files(dir, recursive = TRUE, all.files = TRUE))
    } else {
      character()
    }
    md5 <- unname(tools::md5sum(file.path(dir, rel)))
    return(list(top = top, md5 = stats::setNames(md5, rel)))
  }
  # The files under `dir` that the call made or changed, as content. Then
  # each new file and each directory that the call made is deleted.
  files_after <- function(dir, before) {
    if (is.null(dir)) {
      return(NULL)
    }
    rel <- if (dir.exists(dir)) {
      sort(list.files(dir, recursive = TRUE, all.files = TRUE))
    } else {
      character()
    }
    md5 <- unname(tools::md5sum(file.path(dir, rel)))
    old <- before$md5[rel]
    changed <- is.na(old) | old != md5
    out <- files_content(dir, rel[changed])
    if (!is.null(before$top)) {
      unlink(before$top, recursive = TRUE)
    } else {
      unlink(file.path(dir, rel[is.na(old)]))
    }
    return(out)
  }
  # ---- PDF records ---------------------------------------------------------
  # Overwrite the value of every /CreationDate and /ModDate with "0"
  # characters of the same byte length. Returns the bytes and the count.
  mask_dates <- function(x) {
    hits <- 0L
    for (key in c("/CreationDate (", "/ModDate (")) {
      for (p in grepRaw(key, x, fixed = TRUE, all = TRUE)) {
        from <- p + nchar(key)
        close <- match(as.raw(0x29L), x[from:length(x)])
        if (is.na(close) || close < 2L) {
          next
        }
        x[from:(from + close - 2L)] <- charToRaw("0")
        hits <- hits + 1L
      }
    }
    return(list(bytes = x, hits = hits))
  }
  # The digits that start at byte `from`, after any white space.
  digit_run <- function(b, from) {
    ws <- as.raw(c(9L, 10L, 13L, 32L))
    while (from <= length(b) && b[from] %in% ws) {
      from <- from + 1L
    }
    to <- from
    while (to <= length(b) && b[to] >= as.raw(48L) && b[to] <= as.raw(57L)) {
      to <- to + 1L
    }
    return(if (to > from) from:(to - 1L) else integer(0))
  }
  # One PDF as content. The bytes that cairo makes from the clock or from
  # byte offsets are masked; see the header for every masked range.
  pdf_record <- function(path) {
    b <- readBin(path, "raw", file.size(path))
    raw_size <- length(b)
    md <- mask_dates(b)
    b <- md$bytes
    masked <- rep("date (same length)", md$hits)
    keep <- rep(TRUE, length(b))
    starts <- grepRaw("stream\r?\n", b, fixed = FALSE, all = TRUE)
    ends <- grepRaw("endstream", b, fixed = TRUE, all = TRUE)
    streams <- list()
    for (st in starts) {
      if (st > 3L && identical(rawToChar(b[(st - 3L):(st - 1L)]), "end")) {
        next
      }
      dict_from <- max(c(1L, grepRaw(" obj", b[seq_len(st)], fixed = TRUE, all = TRUE)))
      dict_raw <- b[dict_from:(st - 1L)]
      dict <- rawToChar(dict_raw[dict_raw != as.raw(0L)])
      from <- st + if (b[st + 6L] == as.raw(13L)) 8L else 7L
      to <- min(ends[ends > st]) - 1L
      data <- b[from:to]
      dec <- tryCatch(
        memDecompress(data, type = "gzip"),
        error = function(e) NULL
      )
      is_xref <- grepl("/XRef", dict, fixed = TRUE)
      dated <- 0L
      if (!is.null(dec)) {
        dm <- mask_dates(dec)
        dec <- dm$bytes
        dated <- dm$hits
      }
      if (is_xref || dated > 0L) {
        # The compressed bytes, and the value of /Length.
        keep[from:to] <- FALSE
        masked <- c(
          masked,
          if (is_xref) "xref stream data" else "dated stream data"
        )
        lm <- regmatches(dict, regexec("/Length ([0-9]+)( 0 R)?", dict))[[1L]]
        if (length(lm) && nzchar(lm[3L])) {
          p <- grepRaw(paste0("\n", lm[2L], " 0 obj"), b, fixed = TRUE)[1L]
          run <- digit_run(b, p + nchar(lm[2L]) + 7L)
        } else if (length(lm)) {
          p <- grepRaw("/Length", dict_raw, fixed = TRUE)
          run <- digit_run(b, dict_from + p - 1L + 7L)
        } else {
          run <- integer(0)
        }
        keep[run] <- FALSE
        masked <- c(masked, if (length(run)) "stream length value")
      }
      if (!is_xref) {
        x <- if (is.null(dec)) data else dec
        streams[[length(streams) + 1L]] <- list(
          decompressed = !is.null(dec),
          dates_masked = dated,
          size = length(x),
          md5 = digest::digest(x, algo = "md5", serialize = FALSE)
        )
      }
    }
    # A classic cross-reference table: byte offsets as text.
    xt <- grepRaw("\nxref\r?\n", b, fixed = FALSE, all = TRUE)
    tr <- grepRaw("trailer", b, fixed = TRUE, all = TRUE)
    for (p in xt) {
      e <- min(c(tr[tr > p], length(b) + 1L)) - 1L
      keep[p:e] <- FALSE
      masked <- c(masked, "xref table")
    }
    sx <- grepRaw("startxref", b, fixed = TRUE, all = TRUE)
    if (length(sx)) {
      run <- digit_run(b, max(sx) + 9L)
      keep[run] <- FALSE
      masked <- c(masked, if (length(run)) "startxref offset")
    }
    kept <- b[keep]
    return(list(
      raw_size = raw_size,
      size = length(kept),
      md5 = digest::digest(kept, algo = "md5", serialize = FALSE),
      masked = masked,
      n_streams = length(streams),
      streams = streams
    ))
  }
  # The files `rel` under `dir`. A PNG file is recorded by its size and md5.
  # A PDF file is recorded by pdf_record(): the size and md5 of its unmasked
  # bytes, and each of its streams. The raw size of a PDF is printed, not
  # saved.
  files_content <- function(dir, rel) {
    full <- file.path(dir, rel)
    is_pdf <- endsWith(rel, ".pdf")
    size <- unname(file.size(full))
    md5 <- unname(tools::md5sum(full))
    pdf <- list()
    for (i in which(is_pdf)) {
      r <- pdf_record(full[i])
      cat("PDF_RECORD", tree, rel[i], "raw size", r$raw_size, "\n")
      r$raw_size <- NULL
      size[i] <- r$size
      md5[i] <- r$md5
      pdf[[rel[i]]] <- r
    }
    return(list(
      path = rel,
      pdf_masked = is_pdf,
      size = size,
      md5 = md5,
      pdf = pdf
    ))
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
    # A replay of wpv is checked on the outcome only. See the header.
    if (tree != "base" || r$kind == "wpv") {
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

  # ---- The synthetic inputs of .code_registry_fingerprints() ---------------
  # A primary entry and a derived entry of a code registry. The function of
  # a primary entry is a function of the driver, with the same text in both
  # trees.
  prim <- function(..., groups = list(g = "x"), combine_as = NULL) {
    return(c(list(...), list(
      codes = list(a = "C10"),
      groups = groups,
      fn_args = list(n = 1),
      combine_as = combine_as,
      fn = function(x) x
    )))
  }
  deriv <- function(from, as = "d") {
    return(list(kind = "derived", codes = list(a = TRUE), from = from,
      as = as))
  }
  fp_derived <- function(reg, upstream) {
    return(digest::digest(
      list(kind = "derived", codes = reg$codes, from = reg$from, as = reg$as,
        upstream = upstream),
      algo = "xxhash64"
    ))
  }
  fp_entry <- ns$.fingerprint_entry
  crf <- function(tag, expect, registry, check = NULL, must = NULL) {
    syn("crf", tag, expect, list(code_registry = registry), check, must)
  }
  crf("empty", "ok", list(), is_out(character(0)))
  crf("primary_only", "ok", list(prim(kind = "primary"), prim()),
    function(v, a) {
      return(identical(v, c(fp_entry(a$code_registry[[1L]]),
        fp_entry(a$code_registry[[2L]]))))
    })
  crf("derived_from_group", "ok",
    list(prim(groups = list(p = "x")), deriv(from = "p")),
    function(v, a) {
      return(identical(v[2L], fp_derived(a$code_registry[[2L]], v[1L])))
    })
  crf("derived_from_combine_as", "ok",
    list(prim(groups = list("x"), combine_as = "all"), deriv(from = "all")),
    function(v, a) {
      return(identical(v[2L], fp_derived(a$code_registry[[2L]], v[1L])))
    })
  crf("derived_no_match", "ok",
    list(prim(groups = list(p = "x")), deriv(from = "q")),
    function(v, a) {
      return(identical(v[2L], fp_derived(a$code_registry[[2L]], character())))
    })
  crf("derived_first", "ok", list(deriv(from = "p"), prim()),
    function(v, a) {
      return(identical(v[1L], fp_derived(a$code_registry[[1L]], character())))
    })
  crf("derived_skips_derived", "ok",
    list(prim(groups = list(p = "x")), deriv(from = "p", as = "d"),
      deriv(from = c("d", "p"), as = "e")),
    function(v, a) {
      return(identical(v[3L], fp_derived(a$code_registry[[3L]], v[1L])))
    })
  crf("two_upstream", "ok",
    list(prim(groups = list(p = "x")), prim(groups = list(q = "y")),
      deriv(from = c("p", "q"))),
    function(v, a) {
      return(identical(v[3L], fp_derived(a$code_registry[[3L]], v[1:2])))
    })
  crf("empty_prefix", "ok",
    list(prim(groups = list("x"), combine_as = ""), deriv(from = "")),
    function(v, a) {
      return(identical(v[2L], fp_derived(a$code_registry[[2L]], character())))
    })
  # `$` matches a partial name on a list, so `kinds` reads as `kind`.
  crf("kind_partial_name", "ok",
    list(prim(groups = list(p = "x")),
      list(kinds = "derived", codes = list(a = TRUE), from = "p", as = "d")),
    function(v, a) {
      return(identical(v[2L], fp_derived(a$code_registry[[2L]], v[1L])))
    })
  crf("prefix_null", "ok",
    list(prim(groups = list("x")), deriv(from = "x")),
    function(v, a) {
      return(identical(v[2L], fp_derived(a$code_registry[[2L]], character())))
    })
  crf("atomic_entry", "error", list("cc36"),
    must = "$ operator is invalid for atomic vectors")
  crf("atomic_upstream", "error", list(prim(), "cc36", deriv(from = "g")),
    must = "$ operator is invalid for atomic vectors")

  # ---- The synthetic inputs of .meta_matches_pipeline() --------------------
  # A meta entry that matches the arguments of mmp_args().
  mmp_meta <- function() {
    return(list(
      schema_version = ns$.REGISTRY_STUDY_SCHEMA_VERSION,
      framework_fn_hash = "f",
      trim_fn_hash = "t",
      phase_order = c("a", "b"),
      randvars_state = list(r1 = list(fn_hash = "h1"),
        r2 = list(fn_hash = "h2")),
      applied_registry = list(fp1 = TRUE, fp2 = TRUE)
    ))
  }
  mmp_args <- function(meta = mmp_meta(), ...) {
    a <- list(
      meta = meta,
      framework_hash = "f",
      trim_hash = "t",
      phase_order = c("a", "b"),
      randvars_hashes = c(r1 = "h1", r2 = "h2"),
      current_fps = c("fp1", "fp2")
    )
    ch <- list(...)
    for (nm in names(ch)) {
      a[nm] <- list(ch[[nm]])
    }
    return(a)
  }
  # An argument whose promise stops with the class and text of `msg`.
  bad_arg <- function(msg = "cc36 forced") {
    return(structure(
      list(class = c("simpleError", "error", "condition"), message = msg),
      class = "cc36_arg_error"
    ))
  }
  with_meta <- function(...) {
    m <- mmp_meta()
    ch <- list(...)
    for (nm in names(ch)) {
      m[nm] <- list(ch[[nm]])
    }
    return(m)
  }
  mmp <- function(tag, expect, a, want = NULL, must = NULL) {
    syn("mmp", tag, expect, a, if (!is.null(want)) is_out(want), must)
  }
  mmp("match", "ok", mmp_args(), want = TRUE)
  mmp("meta_null", "ok", mmp_args(meta = NULL), want = FALSE)
  mmp("schema", "ok", mmp_args(with_meta(schema_version = -1L)),
    want = FALSE)
  mmp("framework", "ok", mmp_args(framework_hash = "g"), want = FALSE)
  mmp("trim", "ok", mmp_args(trim_hash = "u"), want = FALSE)
  mmp("trim_absent", "ok", mmp_args(with_meta(trim_fn_hash = NULL)),
    want = FALSE)
  mmp("phase_order", "ok", mmp_args(phase_order = c("b", "a")),
    want = FALSE)
  mmp("randvars_value", "ok",
    mmp_args(randvars_hashes = c(r1 = "h1", r2 = "x")), want = FALSE)
  mmp("randvars_names", "ok",
    mmp_args(randvars_hashes = c(r1 = "h1", r3 = "h2")), want = FALSE)
  mmp("randvars_fn_hash_absent", "ok",
    mmp_args(with_meta(randvars_state = list(r1 = list(fn_hash = "h1"),
      r2 = list()))), want = FALSE)
  mmp("randvars_empty", "ok",
    mmp_args(with_meta(randvars_state = NULL),
      randvars_hashes = stats::setNames(character(0), character(0))),
    want = TRUE)
  mmp("randvars_empty_list", "ok",
    mmp_args(with_meta(randvars_state = list()), randvars_hashes = list()),
    want = TRUE)
  mmp("fps", "ok", mmp_args(current_fps = c("fp2", "fp1")), want = FALSE)
  mmp("fps_empty", "ok",
    mmp_args(with_meta(applied_registry = list()), current_fps = character()),
    want = TRUE)
  # Each comparison forces its argument only when the comparison before it
  # matches. A promise that stops shows which argument a call forces.
  mmp("lazy_framework", "ok",
    mmp_args(with_meta(schema_version = -1L), framework_hash = bad_arg()),
    want = FALSE)
  mmp("forced_framework", "error", mmp_args(framework_hash = bad_arg()),
    must = "cc36 forced")
  mmp("lazy_trim", "ok",
    mmp_args(framework_hash = "g", trim_hash = bad_arg()), want = FALSE)
  mmp("forced_trim", "error", mmp_args(trim_hash = bad_arg()),
    must = "cc36 forced")
  mmp("lazy_phase_order", "ok",
    mmp_args(trim_hash = "u", phase_order = bad_arg()), want = FALSE)
  mmp("lazy_randvars", "ok",
    mmp_args(phase_order = "z", randvars_hashes = bad_arg()), want = FALSE)
  mmp("forced_randvars", "error", mmp_args(randvars_hashes = bad_arg()),
    must = "cc36 forced")
  mmp("lazy_fps", "ok",
    mmp_args(randvars_hashes = c(r1 = "x", r2 = "h2"),
      current_fps = bad_arg()), want = FALSE)
  mmp("forced_fps", "error", mmp_args(current_fps = bad_arg()),
    must = "cc36 forced")
  mmp("meta_atomic", "error", mmp_args(meta = "cc36"),
    must = "$ operator is invalid for atomic vectors")

  # ---- The synthetic inputs of .tte_ipcw_fit_one() -------------------------
  # A risk set of 200 rows with no random draw.
  ifo_data <- function() {
    return(data.table::data.table(
      x = ((1:200 * 37) %% 200) / 200,
      z = rep(c(1, 2, 3, 4, 5), 40),
      g = rep(c("a", "b", "c", "b", "a"), 40),
      f = factor(rep(c("u", "v"), 100)),
      person_weeks = rep(c(1, 2, 3, 4), 50),
      cl = rep(c(0L, 0L, 1L, 0L, 0L, 0L, 1L, 0L, 0L, 1L), 20)
    ))
  }
  # cc36_pred() of the global environment. It stops with `msg` at its first
  # call inside a call of stats::predict(), and returns its argument
  # otherwise. mgcv::bam() calls other predict functions while it fits.
  set_pred <- function(msg) {
    st <- new.env(parent = emptyenv())
    st$n <- 0L
    f <- function(v) {
      in_predict <- any(vapply(
        sys.calls(),
        function(cl) {
          return(is.call(cl) &&
            identical(deparse(cl[[1L]]), "stats::predict"))
        },
        TRUE
      ))
      if (in_predict) {
        st$n <- st$n + 1L
        if (st$n == 1L) {
          stop(msg, call. = FALSE)
        }
      }
      return(v)
    }
    assign("cc36_pred", f, envir = globalenv())
    return(invisible(NULL))
  }
  ifo_fit <- function(want) {
    return(function(v, a) {
      return(is.list(v) && identical(v$fit, want) && is.numeric(v$q) &&
        length(v$q) == nrow(a$fit_data) && all(v$q > 0))
    })
  }
  ifo <- function(tag, expect, terms, use_gam, check = NULL, must = NULL,
                  data = ifo_data(), cause_col = "cl") {
    a <- list(
      fit_data = data,
      cause_col = cause_col,
      terms = terms,
      role = "denominator",
      cause = "loss",
      label = "cc36 stratum",
      use_gam = use_gam
    )
    syn("ifo", tag, expect, a, check, must)
  }
  ifo("glm", "ok", c("x", "z", ""), FALSE, ifo_fit("glm"))
  ifo("glm_no_terms", "ok", character(0), FALSE, function(v, a) {
    return(ifo_fit("glm")(v, a) &&
      identical(deparse(v$formula), "cl ~ 1 + offset(log(person_weeks))"))
  })
  ifo("glm_empty_terms", "ok", c("", ""), FALSE, ifo_fit("glm"))
  # A character column becomes a factor on a copy. The argument keeps its
  # character column, and the item records the argument after the call.
  ifo("glm_char_col", "ok", c("x", "g"), FALSE, function(v, a) {
    return(ifo_fit("glm")(v, a) && is.character(a$fit_data$g))
  })
  ifo("glm_char_in_transform", "ok", c("x", "factor(g)"), FALSE,
    ifo_fit("glm"))
  ifo("glm_factor_col", "ok", c("x", "f"), FALSE, ifo_fit("glm"))
  ifo("gam_discrete", "ok", c("s(x)", "g"), TRUE,
    ifo_fit("bam, discrete = TRUE"))
  set_pred("object 'zz' not found")
  ifo("gam_refit", "ok", c("s(x)", "cc36_pred(z)"), TRUE, ifo_fit(paste0(
    "bam, discrete = FALSE, after the discrete prediction failed ",
    "with an object-not-found error"
  )))
  set_pred("object 'zz' not found")
  ifo("glm_predict_not_found", "error", c("x", "cc36_pred(z)"), FALSE,
    must = "object 'zz' not found")
  set_pred("cc36 predict stop")
  ifo("gam_predict_other", "error", c("s(x)", "cc36_pred(z)"), TRUE,
    must = "cc36 predict stop")
  ifo("glm_fit_error", "error", "x", FALSE, cause_col = "nope",
    must = "s6_ipcw_pp() cannot fit the loss denominator model")
  ifo("gam_fit_error", "error", "s(x)", TRUE, cause_col = "nope",
    must = "the model reported: object 'nope' not found")
  na_data <- ifo_data()
  data.table::set(na_data, i = 3L, j = "x", value = NA_real_)
  ifo("not_usable", "error", "x", FALSE, data = na_data,
    must = "predicts an uncensoring probability that is not usable")
  rm("cc36_pred", envir = globalenv())

  # ---- The synthetic inputs of .format_enrollment_summary() ----------------
  # The plan is a list with get_baselines(). The mocks give the counts that
  # the plan would give.
  fes_att <- function(n = 1L) {
    return(data.table::data.table(criterion = rep("c", n)))
  }
  fes_overall <- function() {
    return(data.table::data.table(
      n_persons = c(5000, 1234), n_person_trials = c(9000, 4321),
      n_intervention = c(100, 1001), n_comparator = c(200, 3320)
    ))
  }
  fes_matching <- function(n_int = c(10, 1000), n_cmp = c(20, NA)) {
    return(data.table::data.table(
      n_intervention_enrolled = n_int, n_comparator_enrolled = n_cmp
    ))
  }
  fes_steps <- function() {
    return(data.table::data.table(
      change_kind = c("Excluded: deviation at time zero", "Censored"),
      change_intervention = c(3, NA),
      change_comparator = c(4000, 7),
      change_person_trials = c(4003, 12000)
    ))
  }
  fes <- function(tag, ec = list(attrition = fes_att()),
                  overall = fes_overall(), n_baseline = NA_real_,
                  steps = NULL, check) {
    mocks <- list(
      `swereg::.plan_cohort_counts` = function(plan, eid) ec,
      `swereg::.attrition_overall` = function(att) overall,
      `swereg::.baseline_count` = function(baselines, eid, field) n_baseline,
      `swereg::.plan_cohort_flow` = function(plan, eid, ec, baselines) NULL,
      `swereg::.flow_post_draw_steps` = function(flow, has_draw) {
        return(if (isTRUE(has_draw)) steps else steps[0L])
      }
    )
    plan <- list(get_baselines = bare(function() NULL))
    syn("fes", tag, "ok", list(plan = plan, eid = "E1"), check,
      rec = list(mocks = mocks))
  }
  cohort <- paste0(
    "Cohort: 1,234 unique persons contributed 4,321 sequential trial ",
    "enrollments (intervention: 1,001 / comparator: 3,320 person-trials)."
  )
  fes("attrition_null", ec = list(attrition = NULL), check = is_out(NULL))
  fes("attrition_empty", ec = list(attrition = fes_att(0L)),
    check = is_out(NULL))
  fes("overall_null", overall = NULL, check = is_out(NULL))
  fes("overall_empty", overall = fes_overall()[0L], check = is_out(NULL))
  fes("cohort_only", check = is_out(cohort))
  fes("draw", ec = list(attrition = fes_att(), matching = fes_matching()),
    check = is_out(paste(cohort, paste0(
      "After the comparator draw: 1,030 person-trials entered baseline ",
      "(intervention: 1,010 / comparator: 20)."
    ))))
  fes("draw_zero",
    ec = list(attrition = fes_att(), matching = fes_matching(0, 0)),
    check = is_out(cohort))
  fes("baseline_zero", n_baseline = 0, steps = fes_steps(),
    check = is_out(cohort))
  fes("baseline_no_steps", n_baseline = 2500,
    ec = list(attrition = fes_att(), matching = fes_matching()),
    check = has("Analysis dataset (per-protocol): 2,500 person-trials."))
  fes("baseline_steps", n_baseline = 2500, steps = fes_steps(),
    ec = list(attrition = fes_att(), matching = fes_matching()),
    check = has(
      paste0(
        "Excluded: 4,003 person-trials (intervention: 3 / comparator: ",
        "4,000). Deviation at time zero."
      ),
      "Censored: 12,000 person-trials. ."
    ))
  fes("baseline_steps_null", n_baseline = 2500, steps = NULL,
    ec = list(attrition = fes_att(), matching = fes_matching()),
    check = both(has("Analysis dataset"), lacks("Excluded")))
  fes("baseline_no_draw", n_baseline = 2500, steps = fes_steps(),
    check = both(has("Analysis dataset"), lacks("Excluded", "draw")))

  # ---- The synthetic inputs of .write_provenance() -------------------------
  # A workbook made under the fixed clock, so that both drivers make the
  # same workbook.
  new_wb <- function() {
    real <- set_base("Sys.time", fixed_time)
    on.exit(reset_base("Sys.time", real))
    return(openxlsx::createWorkbook())
  }
  wpv_spec <- function(impl = list(version = "1.2", date = "2026-01-02",
                                   status = "draft")) {
    return(list(study = list(
      title = "cc36 study",
      principal_investigator = "cc36 pi",
      implementation = impl
    )))
  }
  wpv_plan <- function(...) {
    p <- list(
      spec = wpv_spec(),
      project_prefix = "cc36",
      registry_study_created_at = as.POSIXct("2025-03-04 05:06:07",
        tz = "UTC"),
      skeleton_created_at = as.Date("2025-04-05"),
      created_at = NULL,
      skeleton_files = c("a.qs2", "b.qs2"),
      expected_skeleton_file_count = 2L,
      expected_n_ids = 1234567,
      global_max_isoyearweek = "2024-52",
      period_width = 4L,
      spec_reloaded_at = NULL,
      spec_reload_skipped_diffs = character()
    )
    ch <- list(...)
    for (nm in names(ch)) {
      p[nm] <- list(ch[[nm]])
    }
    return(p)
  }
  prov_of <- function(wb) {
    d <- openxlsx::readWorkbook(wb, "Provenance", colNames = TRUE)
    return(stats::setNames(d$Value, d$Item))
  }
  wpv <- function(tag, plan, check) {
    mocks <- list(
      `swereg::.plan_ett_reported` = function(plan) {
        return(data.table::data.table(enrollment_id = c("E1", "E1", "E2")))
      },
      `swereg::.plan_computing_versions` = function(plan) {
        return(list(s2 = c("27.3.1", "27.3.2"), s3 = character()))
      }
    )
    syn("wpv", tag, "ok", list(wb = new_wb(), plan = plan),
      function(v, a) check(prov_of(a$wb)), rec = list(mocks = mocks))
  }
  wpv("full", wpv_plan(), function(p) {
    return(identical(p[["Spec version"]], "1.2") &&
      identical(p[["Spec status"]], "draft") &&
      identical(p[["Individuals"]], "1,234,567") &&
      identical(p[["RegistryStudy created"]], "2025-03-04 05:06:07") &&
      identical(p[["Skeletons created"]], "2025-04-05 00:00:00") &&
      is.na(p[["TTEPlan created"]]) &&
      identical(p[["Exported at"]], format(fixed_time, "%Y-%m-%d %H:%M:%S")) &&
      identical(p[["swereg version (s3)"]], "unknown") &&
      !"Spec reloaded at" %in% names(p))
  })
  wpv("spec_null", wpv_plan(spec = NULL), function(p) {
    return(!any(c("Study title", "Spec version") %in% names(p)))
  })
  wpv("impl_null", wpv_plan(spec = wpv_spec(NULL)), function(p) {
    return("Study title" %in% names(p) &&
      !any(c("Spec version", "Spec date", "Spec status") %in% names(p)))
  })
  wpv("impl_date_only", wpv_plan(spec = wpv_spec(list(date = "d"))),
    function(p) {
      return(identical(p[["Spec date"]], "d") &&
        !any(c("Spec version", "Spec status") %in% names(p)))
    })
  wpv("counts_null", wpv_plan(expected_skeleton_file_count = NULL,
    expected_n_ids = NULL), function(p) {
    return(!any(c("Expected skeleton files", "Individuals") %in% names(p)))
  })
  wpv("time_not_a_time", wpv_plan(registry_study_created_at = NA,
    skeleton_created_at = character()), function(p) {
    return(is.na(p[["RegistryStudy created"]]) &&
      is.na(p[["Skeletons created"]]))
  })
  wpv("reloaded", wpv_plan(
    spec_reloaded_at = as.POSIXct("2025-06-07 08:09:10", tz = "UTC")
  ), function(p) {
    return(identical(p[["Spec reloaded at"]], "2025-06-07 08:09:10") &&
      !"Spec reload - skipped (structural)" %in% names(p))
  })
  wpv("reloaded_skipped", wpv_plan(
    spec_reloaded_at = as.POSIXct("2025-06-07 08:09:10", tz = "UTC"),
    spec_reload_skipped_diffs = c("one", "two")
  ), function(p) {
    return(identical(p[["Spec reload - skipped (structural)"]], "one; two"))
  })

  # ---- The derived inputs of .render_consort_sidecars() --------------------
  # Each reads a recorded call that rendered, and changes one input. The
  # output_dir of a derived fixture lies in the replay directory, which has
  # one path in both drivers.
  rcs_f <- template("rcs", function(r, z) {
    return(z$ok && is.list(z$value) && !is.null(z$value$png) &&
      is.list(r$args$plan) && !inherits(r$args$plan, "R6"))
  })
  rcs_files <- function(x) basename(x$extra$files$path)
  rcs_out <- function(name) {
    return(function(r) {
      r$args$output_dir <- file.path(replay_dir, name)
      return(r)
    })
  }
  rcs_rendered <- function(base) {
    return(function(x, r) {
      v <- x$it$value
      return(is.list(v) && identical(basename(v$png), paste0(base, ".png")) &&
        identical(sort(rcs_files(x)), paste0(base, c(".pdf", ".png"))))
    })
  }
  rcs_base <- fresh(rcs_f)$args$img_basename
  rcs_eid <- fresh(rcs_f)$args$eid
  rec_syn("rcs", rcs_f, "rendered", "ok", rcs_out("rcs_rendered"),
    rcs_rendered(rcs_base))
  rec_syn("rcs", rcs_f, "nested_dir", "ok", rcs_out("rcs_nested/a/b"),
    rcs_rendered(rcs_base))
  rec_syn("rcs", rcs_f, "output_null", "ok", function(r) {
    r$args["output_dir"] <- list(NULL)
    return(r)
  }, function(x, r) is.null(x$it$value),
  must = "output_dir must be set to write CONSORT sidecars")
  rec_syn("rcs", rcs_f, "output_empty", "ok", function(r) {
    r$args$output_dir <- ""
    return(r)
  }, function(x, r) is.null(x$it$value),
  must = "output_dir must be set to write CONSORT sidecars")
  rec_syn("rcs", rcs_f, "basename_default", "ok", function(r) {
    r <- rcs_out("rcs_default")(r)
    r$args$img_basename <- NULL
    r$args$plan$project_prefix <- "cc36pp"
    return(r)
  }, rcs_rendered(paste0("cc36pp_consort_", rcs_eid)))
  rec_syn("rcs", rcs_f, "basename_no_prefix", "ok", function(r) {
    r <- rcs_out("rcs_noprefix")(r)
    r$args$img_basename <- NULL
    r$args$plan["project_prefix"] <- list(NULL)
    return(r)
  }, rcs_rendered(paste0("consort_consort_", rcs_eid)))
  # An output_dir that is a file: dir.create() does not make it, and the
  # render stops.
  rec_syn("rcs", rcs_f, "render_fails", "ok", function(r) {
    p <- file.path(replay_dir, "rcs_a_file")
    writeLines("cc36", p)
    r$args$output_dir <- p
    return(r)
  }, function(x, r) is.null(x$it$value),
  must = paste0("CONSORT render failed for enrollment ", rcs_eid))
  rec_syn("rcs", rcs_f, "dot_fails", "ok", function(r) {
    r <- rcs_out("rcs_dot")(r)
    r$extra$mocks[["swereg::.build_consort_dot"]] <- function(...) {
      stop("cc36 dot")
    }
    return(r)
  }, function(x, r) is.null(x$it$value) && length(rcs_files(x)) == 0L,
  must = paste0("CONSORT DOT build failed for enrollment ", rcs_eid,
    ": cc36 dot"))
  rec_syn("rcs", rcs_f, "stack_absent", "error", function(r) {
    r$extra$mocks[["swereg::.consort_stack_absent"]] <- function() "rsvg"
    return(r)
  }, must = "Not installed: rsvg")
  # A spy mock calls the function of the tree and keeps its arguments, so a
  # check can read what the target passed.
  spy <- new.env(parent = emptyenv())
  spy_on <- function(r, name) {
    orig <- get(name, envir = ns)
    r$extra$mocks[[paste0("swereg::", name)]] <- function(...) {
      spy[[name]] <- list(...)
      return(orig(...))
    }
    return(r)
  }
  rec_syn("rcs", rcs_f, "no_attrition", "ok", function(r) {
    r <- rcs_out("rcs_no_attrition")(r)
    r$args$ec["attrition"] <- list(NULL)
    return(spy_on(r, ".build_criterion_label_lookup"))
  }, function(x, r) {
    a <- spy$.build_criterion_label_lookup
    return(identical(a$observed_criteria, character()))
  })
  rec_syn("rcs", rcs_f, "baselines_stop", "ok", function(r) {
    r <- rcs_out("rcs_baselines")(r)
    r$args$plan$get_baselines <- bare(function() stop("cc36 baselines"))
    return(r)
  }, rcs_rendered(rcs_base))
  # A spec with the enrollment and its arm labels, then one without the
  # enrollment.
  rcs_spec <- function(id) {
    return(list(enrollments = list(
      list(id = "zz"),
      list(id = id, treatment = list(
        arms = list(intervention = "cc36 int", comparator = "cc36 cmp")
      ))
    )))
  }
  rec_syn("rcs", rcs_f, "spec_enrollment", "ok", function(r) {
    r <- rcs_out("rcs_spec")(r)
    r$args$plan$spec <- rcs_spec(rcs_eid)
    return(spy_on(r, ".build_consort_dot"))
  }, function(x, r) {
    a <- spy$.build_consort_dot
    return(identical(a$intervention_label, "cc36 int") &&
      identical(a$comparator_label, "cc36 cmp") &&
      identical(a$inclusion_steps[1:2], c("eligible_isoyears", "eligible_age")))
  })
  rec_syn("rcs", rcs_f, "spec_no_enrollment", "ok", function(r) {
    r <- rcs_out("rcs_spec_none")(r)
    r$args$plan$spec <- rcs_spec(paste0(rcs_eid, "x"))
    return(spy_on(r, ".build_consort_dot"))
  }, function(x, r) {
    a <- spy$.build_consort_dot
    return(identical(a$intervention_label, "intervention") &&
      identical(a$comparator_label, "comparator"))
  })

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
tmp <- tempfile("cc36_golden_r10_")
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
