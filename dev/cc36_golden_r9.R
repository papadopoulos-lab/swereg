# Usage: Rscript dev/cc36_golden_r9.R [<current tree> [<recording dir>]]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 9 of swereg #36 plan 3 splits nine expressions into helpers:
#   - .ff_irr_ci() (kind "fic")
#   - invalidate_candidate_paths() (kind "icp")
#   - RegistryStudy$describe_codes() (kind "dc")
#   - .write_arm_sizes_sheet() (kind "was")
#   - .tte_confounder_coverage() (kind "tcc")
#   - .copy_enrollment_labels() (kind "cel")
#   - .acc_subgroups() (kind "asg")
#   - .tte_copies() (kind "tco")
#   - .tte_check_copies_agree() (kind "tca")
# This script compares the outputs of baseline commit ea16b682 with the
# outputs of the current tree. Each tree runs the same driver in its own
# Rscript process.
#
# The recorded inputs. A recorder process runs the tests/testthat/test-*.R
# files with NOT_CRAN=true, on a probe copy of the baseline tree. The probe
# copy adds one statement at the start of each target. In every process that
# runs the probe copy, worker processes included, the statement saves:
#   - the arguments of the call, and for dc the object `self` of the call,
#   - the random seed, the swereg options and the SWEREG_* environment
#     variables,
#   - the time and the working directory at the start of the call,
#   - each function of six package namespaces whose environment is not that
#     namespace, because a test mock is such a function,
#   - for tca, the skeleton files that the call can read.
# An argument whose promise stops when the probe forces it is saved as the
# class and text of its error. The probe then stops the call with that error,
# which is the error the target gives when it forces the argument. A replay
# passes a promise that stops with the same class and text.
# At the end of the call the probe saves the outcome, the value and each
# argument that the call can change by reference. The outcome is "returned"
# or "stopped". A closure is such an argument, because it changes its own
# environment.
#
# The files of tca. .tte_check_copies_agree() reads the skeleton files that
# its argument `files` names. At the start of a call of tca, the probe saves
# the bytes of each of those files that exists. It also saves the
# directories of the files, and the working directory when a path is
# relative. Before a replay, the driver makes each saved directory and file
# again at its own path. It stops if a saved file exists with other bytes.
# After the call it deletes what it made. A lock directory keeps two runs of
# this script apart while each makes, uses and deletes these files.
#
# The clock. No value of the nine targets carries a time stamp or a run id
# made after the clock pin. So the baseline driver checks each replay
# against the value of its test call in full, with no mask. The two drivers
# also compare every item in full.
#
# The left-out test file. As in phases 2 to 8, the recorder does not run
# test-validation-evidence-version.R. The brief of phase 9 requires this.
# That test fails on a probe copy that edits an estimator file. No target of
# phase 9 is in an estimator file.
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
# reach the workers. It stops unless a worker process called each of icp,
# tcc and tco, the kinds with worker calls in the measured recording. It
# stops if the number of saved calls of a process differs from its log
# lines, or if a saved call has no end record. The measured result is in the lines BATCH_TARGETS,
# WORKER_CALLS and RECORDED_CALLS.
#
# The replay. Both drivers replay every saved call, one item per call. Each
# driver loads a copy of its tree at one path, and every file of the copy has
# one fixed modification time. Before a call the driver:
#   1. sets the saved seed, options and environment variables,
#   2. puts back each saved mock whose name the driver holds as a plain
#      namespace function,
#   3. makes Sys.getpid() return the id of the process that made the call,
#      and Sys.time() return the saved time,
#   4. for tca, makes the saved files again.
# The driver binds each method of a saved R6 object again from its tree, so
# a replay runs the code of the tree. A replay of dc calls the method
# describe_codes() of the saved object after that new binding. After the
# call the driver puts the state back.
#
# A replay MUST give the outcome that the call had in the tests. In the
# baseline driver, a replay MUST also give the value of the test call, and
# its arguments after the call.
#
# The synthetic inputs. At least one fixture per branch of each target and of
# each helper that the split makes. Each fixture is registered with the
# outcome it MUST have, "ok" or "error". An "ok" fixture checks the value of
# its branch, or for dc its printed lines. An "error" fixture names its
# message. A fixture of was or asg reads a recorded call again and changes
# one input. The driver builds the inputs of a fixture of the other seven
# targets. A fixture of tca writes its skeleton files into the replay
# directory, which has one path in both drivers. A synthetic call runs with
# Sys.time() fixed at 2026-01-01 00:00:00 UTC.
#
# Stand-ins. A fixture of dc uses an environment with the field
# code_registry and the method describe_codes() of the tree, in place of a
# RegistryStudy. A fixture of icp uses an R6 class of the driver, which holds
# CandidatePath objects of the tree. A fixture of tcc uses a list with the
# fields design and data, in place of a TTEEnrollment. A fixture of tco or
# tca uses a list or an environment with the fields of a study.
#
# The recorded content of each call:
#   - the value with every attribute, and its visibility,
#   - every printed line, and the class and text of every condition,
#   - each argument that is an environment, a data.table or a closure, after
#     the call. The workbook of was is such an argument.
# The formals of the nine targets are items too. For dc these are the
# formals of the method.
#
# Pinned values. Both drivers pin the clock and the process id, so no item
# needs a mask.
#
# Dropped content. As rule 4 of the contract requires, the driver drops the
# .internal.selfref pointer of a data.table. It records an environment by its
# bindings, and a function by its text. A closure argument is recorded by the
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


# The nine targets: the kind of a call, the file and the header line of the
# probe, and the names that the probe records. The probe goes after the
# first line from the header on that ends with "{". The probe of the method
# dc records `self`, the object of the call, in place of a formal.
targets <- list(
  fic = list(
    file = "forest_format.R",
    header = ".ff_irr_ci <- function(",
    formals = c("irr", "lo", "hi", "irr_estimable", "irr_hi_bound")
  ),
  icp = list(
    file = "path_resolution.R",
    header = "invalidate_candidate_paths <- function(obj) {",
    formals = "obj"
  ),
  dc = list(
    file = "r6_registrystudy_report.R",
    header = 'RegistryStudy$set("public", "describe_codes", function() {',
    formals = "self"
  ),
  was = list(
    file = "r6_tteplan_feasibility_coverage.R",
    header = paste0(
      ".write_arm_sizes_sheet <- function(wb, plan, header, ",
      "subgroup_counts = list()) {"
    ),
    formals = c("wb", "plan", "header", "subgroup_counts")
  ),
  tcc = list(
    file = "r6_tteplan_feasibility_coverage.R",
    header = ".tte_confounder_coverage <- function(enrollment) {",
    formals = "enrollment"
  ),
  cel = list(
    file = "reload_spec.R",
    header = ".copy_enrollment_labels <- function(old_enr, new_enr) {",
    formals = c("old_enr", "new_enr")
  ),
  asg = list(
    file = "tteplan_result_accessors.R",
    header = ".acc_subgroups <- function(plan) {",
    formals = "plan"
  ),
  tco = list(
    file = "tteplan_s1_copies.R",
    header = ".tte_copies <- function(study, batches) {",
    formals = c("study", "batches")
  ),
  tca = list(
    file = "tteplan_s1_copies.R",
    header = paste0(
      ".tte_check_copies_agree <- function(study, files, spec, ",
      "enrollment_specs) {"
    ),
    formals = c("study", "files", "spec", "enrollment_specs")
  )
)
kinds_all <- names(targets)
# The kinds that a worker process MUST call in the recording. The measured
# recording has worker calls of these three kinds and of no other target.
# The batch worker .s3_enrollment_worker() calls .tte_confounder_coverage().
worker_kinds <- c("icp", "tcc", "tco")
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
  kinds_all <- c(
    "fic", "icp", "dc", "was", "tcc", "cel", "asg", "tco", "tca"
  )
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
  # A recording without a worker call of each kind of `worker_kinds` did not
  # reach the workers that the suite runs those targets in.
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
  # The method dc runs on its object, so the driver calls it through the
  # object. rebind() first binds the method of the tree to the object.
  fns <- list(
    fic = ns$.ff_irr_ci,
    icp = ns$invalidate_candidate_paths,
    dc = function(self) .subset2(self, "describe_codes")(),
    was = ns$.write_arm_sizes_sheet,
    tcc = ns$.tte_confounder_coverage,
    cel = ns$.copy_enrollment_labels,
    asg = ns$.acc_subgroups,
    tco = ns$.tte_copies,
    tca = ns$.tte_check_copies_agree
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
    # The saved files of tca live at the paths of the test call, so two runs
    # of this script share them. A lock directory keeps the make, the call
    # and the delete of one run apart from those of another.
    if (length(rec$disk$dirs) || length(rec$disk$files)) {
      while (!dir.create(disk_lock, showWarnings = FALSE)) {
        Sys.sleep(0.05)
      }
      on.exit(unlink(disk_lock, recursive = TRUE), add = TRUE)
    }
    made <- restore_disk(rec$disk)
    old_wd <- if (length(rec$disk$cwd)) setwd(rec$disk$cwd)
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

  disk_lock <- file.path(dirname(tempdir()), "cc36_golden_r9_disk.lock")
  # The saved files of a call of tca. Each saved directory and file is made
  # again at its own path. Returns what the function made, for the delete
  # after the call. A saved file that exists with other bytes stops the
  # driver.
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

  # A check that the value is identical to `want`.
  is_out <- function(want) {
    return(function(v, a) identical(v, want))
  }

  # ---- The synthetic inputs of .ff_irr_ci() --------------------------------
  # The arguments go in the order of the formals: irr, lo, hi,
  # irr_estimable and irr_hi_bound.
  fic <- function(tag, expect, ..., want = NULL, must = NULL) {
    a <- list(...)
    names(a) <- c("irr", "lo", "hi", "irr_estimable", "irr_hi_bound")[
      seq_along(a)
    ]
    syn("fic", tag, expect, a, if (!is.null(want)) is_out(want), must)
  }
  num <- ns$.ff_irr_num
  fic("irr_na", "ok", NA_real_, 0.5, 2, want = "(no estimate)")
  fic("irr_inf", "ok", Inf, 0.5, 2, want = "(no estimate)")
  fic("irr_nan", "ok", NaN, 0.5, 2, want = "(no estimate)")
  fic("stored_false", "ok", 1.5, 0.5, 2.5, FALSE, want = "")
  fic("stored_na_zero", "ok", 0, 0, 0, NA, want = "")
  fic("stored_na_negative", "ok", -1, 0.5, 2, NA, want = "")
  fic("default_estimable", "ok", 1.5, 0.5, 2.5,
    want = paste0(num(1.5), " (", num(0.5), " to ", num(2.5), ")"))
  fic("stored_true", "ok", 0.49, 0.3, 0.81, TRUE,
    want = paste0(num(0.49), " (", num(0.3), " to ", num(0.81), ")"))
  fic("small", "ok", 0.005, 0.001, 0.02, NA,
    want = paste0(num(0.005), " (", num(0.001), " to ", num(0.02), ")"))
  fic("above_cap", "ok", 150, 21, 1071, TRUE, want = ">100")
  fic("at_cap", "ok", 100, 50, 150, TRUE,
    want = paste0(num(100), " (", num(50), " to ", num(150), ")"))
  fic("custom_cap", "ok", 12, 2, 30, TRUE, 10, want = ">10")
  fic("lo_na", "ok", 1.5, NA_real_, 2.5, TRUE,
    want = paste0(num(1.5), " (no CI)"))
  fic("hi_inf", "ok", 1.5, 0.5, Inf, TRUE, want = paste0(num(1.5), " (no CI)"))
  fic("lo_zero", "ok", 1.5, 0, 2.5, TRUE, want = paste0(num(1.5), " (no CI)"))
  fic("hi_negative", "ok", 1.5, -2, -1, TRUE,
    want = paste0(num(1.5), " (no CI)"))
  fic("irr_null", "error", NULL, 1, 2, must = "argument is of length zero")
  fic("irr_two", "error", c(1, 2), 1, 2,
    must = "the condition has length > 1")
  fic("lo_two", "error", 1.5, c(0.5, 0.6), 2.5, TRUE,
    must = "'length = 2' in coercion to 'logical(1)'")

  # ---- The synthetic inputs of invalidate_candidate_paths() ----------------
  # A holder class of the driver. It is not a class of swereg, so rebind()
  # leaves its methods alone. Its active binding returns a private field.
  holder <- R6::R6Class(
    "cc36Holder",
    lock_objects = FALSE,
    public = list(
      a = NULL,
      b = NULL,
      n = 1,
      initialize = function(a = NULL, b = NULL) {
        self$a <- a
        self$b <- b
        return(invisible(self))
      }
    ),
    active = list(ab = function() private$hidden),
    private = list(hidden = NULL)
  )
  # A CandidatePath of the tree with a cached path.
  cand <- function(cache) {
    x <- ns$CandidatePath$new(file.path(replay_dir, "cc36_cand"), "cc36")
    x$.__enclos_env__$private$.cache <- cache
    return(x)
  }
  cache_of <- function(x) x$.__enclos_env__$private$.cache
  icp <- function(tag, obj, check) {
    syn("icp", tag, "ok", list(obj = obj), check)
  }
  icp("not_r6", list(n = 1), function(v, a) identical(v, list(n = 1)))
  icp("candidate", cand("/cc36/x"), function(v, a) {
    return(identical(v, a$obj) && is.null(cache_of(a$obj)))
  })
  icp("nested", holder$new(cand("/cc36/x"), holder$new(cand("/cc36/y"))),
    function(v, a) {
      return(is.null(cache_of(a$obj$a)) && is.null(cache_of(a$obj$b$a)))
    })
  cyc <- holder$new(cand("/cc36/x"))
  cyc$b <- holder$new(b = cyc)
  icp("cycle", cyc, function(v, a) is.null(cache_of(a$obj$a)))
  act <- holder$new(cand("/cc36/x"))
  act$.__enclos_env__$private$hidden <- cand("/cc36/z")
  icp("active_skipped", act, function(v, a) {
    return(
      is.null(cache_of(a$obj$a)) &&
        identical(cache_of(a$obj$.__enclos_env__$private$hidden), "/cc36/z")
    )
  })
  # A field that holds the missing argument. Its read stops, so the walk
  # skips it and goes on to the next field.
  unread <- holder$new(b = cand("/cc36/x"))
  assign("a", quote(expr = ), envir = unread)
  icp("unreadable_field", unread, function(v, a) {
    return(is.null(cache_of(get("b", envir = a$obj))))
  })
  icp("no_candidate", holder$new(holder$new()), function(v, a) {
    return(identical(v, a$obj))
  })

  # ---- The synthetic inputs of RegistryStudy$describe_codes() --------------
  # A stand-in of a RegistryStudy: an environment with the field that the
  # method reads, and the method of the tree bound to it.
  dc_obj <- function(registry) {
    obj <- new.env(parent = emptyenv())
    obj$code_registry <- registry
    enc <- new.env(parent = ns)
    enc$self <- obj
    f <- ns$RegistryStudy$public_methods$describe_codes
    environment(f) <- enc
    obj$describe_codes <- f
    return(obj)
  }
  dc <- function(tag, expect, registry, must) {
    syn("dc", tag, expect, list(self = dc_obj(registry)),
      function(v, a) identical(v, a$self), must)
  }
  dc("empty", "ok", list(), must = "No codes registered.")
  dc("derived", "ok", list(list(
    label = "D", kind = "derived", as = "d", from = c("a", "b"),
    codes = list(x = TRUE)
  )), must = c("=== D (1 entries) ===", "  Kind: derived (d_* = a_* | b_*)",
    "  x: event flag", "    -> columns: d_x"))
  dc("primary", "ok", list(list(
    label = "P", kind = "primary",
    groups = list(c("g1", "g2"), p = "g3"),
    combine_as = "all",
    fn_args = list(n = 3, s = "v"),
    codes = list(a = c("C10", "C11"), b = quote(x > 1), c = as.name("y"),
      d = TRUE)
  )), must = c("  Groups: g1 + g2, p (g3)", "  Combined as: all_*",
    "  Extra args: n = 3, s = \"v\"", "  a: C10, C11", "  b: x > 1",
    "  c: y", "  d: event flag", "    -> columns: a, p_a, all_a"))
  dc("no_kind_unnamed", "ok", list(list(
    label = "U", groups = list("g1"), codes = list(a = "C1")
  )), must = c("  Groups: g1", "  a: C1", "    -> columns: a"))
  dc("no_groups_no_codes", "ok", list(list(label = "N", codes = list())),
    must = c("=== N (0 entries) ===", "  Groups: "))
  dc("two_entries", "ok", list(
    list(label = "A", groups = list(x = "g"), codes = list(a = "1")),
    list(label = "B", kind = "derived", as = "b", from = "x",
      codes = list(a = TRUE))
  ), must = c("=== A (1 entries) ===", "=== B (1 entries) ===",
    "    -> columns: x_a", "    -> columns: b_a"))
  dc("entry_atomic", "error", list("cc36"),
    must = "$ operator is invalid for atomic vectors")

  # ---- The synthetic inputs of .tte_confounder_coverage() ------------------
  tcc_design <- function(vars = c("l", "c", "f", "n", "absent")) {
    return(list(
      tstart_var = "tstart", treatment_var = "tx", confounder_vars = vars
    ))
  }
  tcc_data <- function() {
    d <- data.table::data.table(
      tstart = c(0, 0, 0, 0, 0, 0, 1),
      tx = c(TRUE, FALSE, NA, TRUE, FALSE, TRUE, TRUE),
      l = c(TRUE, FALSE, NA, TRUE, TRUE, FALSE, TRUE),
      c = c("b", "a", NA, "a", "b", "a", "z"),
      f = factor(c("x", "y", "x", NA, "x", "y", "y"), levels = c("x", "y", "w")),
      n = c(1, NA, 3, 4, 5, 6, 7),
      all_na = NA_character_
    )
    # The entry snapshot of n, which the target reads in place of n.
    data.table::set(d, j = ns$.tte_entry_col("n"), value = c(NA, NA, NA, NA,
      1, 1, 1))
    return(d)
  }
  tcc_rows <- function(...) {
    want <- list(...)
    return(function(v, a) {
      got <- if (data.table::is.data.table(v)) {
        paste(v$variable, v$level, v$n_intervention, v$n_comparator)
      }
      return(identical(got, unlist(want)))
    })
  }
  tcc <- function(tag, expect, enrollment, check = NULL, must = NULL) {
    syn("tcc", tag, expect, list(enrollment = enrollment), check, must)
  }
  tcc("full", "ok", list(design = tcc_design(), data = tcc_data()),
    tcc_rows("l TRUE 2 1", "c a 2 1", "c b 1 1", "f x 1 2", "f y 1 1",
      "n (non-missing) 1 1"))
  tcc("design_null", "ok", list(design = NULL, data = tcc_data()),
    is_out(NULL))
  tcc("data_null", "ok", list(design = tcc_design(), data = NULL),
    is_out(NULL))
  tcc("none_present", "ok",
    list(design = tcc_design("absent"), data = tcc_data()), is_out(NULL))
  tcc("all_missing", "ok",
    list(design = tcc_design("all_na"), data = tcc_data()), is_out(NULL))
  tcc("one_numeric", "ok",
    list(design = tcc_design(c("absent", "n")),
      data = data.table::set(tcc_data(), j = ns$.tte_entry_col("n"),
        value = NULL)),
    tcc_rows("n (non-missing) 3 2"))
  tcc("not_list", "error", "cc36",
    must = "$ operator is invalid for atomic vectors")

  # ---- The synthetic inputs of .copy_enrollment_labels() -------------------
  enr <- function(id, ...) {
    return(c(list(id = id), list(...)))
  }
  full_enr <- function(id, tag) {
    return(enr(id,
      name = paste0("name ", tag), family = paste0("fam ", tag),
      minimum_events_rule_exempt = identical(tag, "new"),
      treatment = list(
        description = paste0("desc ", tag), name = paste0("tx ", tag),
        arms = list(intervention = paste0("int ", tag),
          comparator = paste0("cmp ", tag)),
        implementation = list(code = paste0("impl ", tag))
      ),
      other = paste0("other ", tag)
    ))
  }
  cel <- function(tag, expect, old, new, want = NULL, must = NULL) {
    syn("cel", tag, expect, list(old_enr = old, new_enr = new),
      is_out(want), must)
  }
  copied <- full_enr("01", "old")
  copied$name <- "name new"
  copied$family <- "fam new"
  copied$minimum_events_rule_exempt <- TRUE
  copied$treatment$description <- "desc new"
  copied$treatment$name <- "tx new"
  copied$treatment$arms <- list(intervention = "int new",
    comparator = "cmp new")
  cel("old_empty", "ok", list(), list(enr("01")), want = list())
  cel("new_empty", "ok", list(enr("01")), list(), want = list(enr("01")))
  cel("old_null", "ok", NULL, list(enr("01")), want = NULL)
  cel("no_match", "ok", list(full_enr("01", "old")),
    list(full_enr("02", "new")), want = list(full_enr("01", "old")))
  cel("all_keys", "ok", list(full_enr("01", "old"), full_enr("03", "old")),
    list(full_enr("02", "new"), full_enr("01", "new")),
    want = list(copied, full_enr("03", "old")))
  cel("same", "ok", list(full_enr("01", "old")), list(full_enr("01", "old")),
    want = list(full_enr("01", "old")))
  cel("keys_dropped", "ok", list(full_enr("01", "old")), list(enr("01")),
    want = list(enr("01",
      treatment = list(arms = stats::setNames(list(), character(0)),
        implementation = list(code = "impl old")),
      other = "other old")))
  cel("partial_name", "ok", list(enr("01", namex = "A")),
    list(enr("01", name = "B")), want = list(enr("01", namex = "A",
      name = "B")))
  cel("old_twice", "ok", list(enr("01", name = "a"), enr("01", name = "b")),
    list(enr("01", name = "c")),
    want = list(enr("01", name = "c"), enr("01", name = "b")))
  cel("no_ids", "ok", list(list(name = "a")), list(list(name = "b")),
    want = list(list(name = "b")))
  cel("treatment_new", "ok", list(enr("01")),
    list(enr("01", treatment = list(description = "d",
      arms = list(comparator = "c")))),
    want = list(enr("01", treatment = list(description = "d",
      arms = list(comparator = "c")))))
  cel("entry_atomic", "error", list("cc36"), list(enr("01")),
    must = "$ operator is invalid for atomic vectors")

  # ---- The synthetic inputs of .tte_copies() -------------------------------
  tco_rows <- function(...) {
    want <- c(...)
    return(function(v, a) {
      got <- if (data.table::is.data.table(v)) {
        paste(v$batch, v$skeleton_id, v$person)
      }
      return(identical(got, want))
    })
  }
  tco <- function(tag, expect, study, batches, check = NULL, must = NULL) {
    syn("tco", tag, expect, list(study = study, batches = batches), check,
      must)
  }
  roster <- list(
    data.table::data.table(skeleton_id = c(12L, 11L, 12L),
      pid = c("p1", "p2", "p1")),
    data.table::data.table(skeleton_id = 21L, pid = "p1"),
    NULL,
    data.table::data.table(skeleton_id = integer(), pid = character())
  )
  ms <- list(matched_set_roster = roster, id_col = "pid")
  ids <- list(batch_id_list = list(c(3L, 1L, 3L), c(1L, 2L), integer()))
  tco("no_batches", "ok", ms, integer(), is_out(NULL))
  tco("na_batch", "ok", ms, c(1L, NA), is_out(NULL))
  tco("roster", "ok", ms, c(2L, 1L, 3L, 4L, 5L),
    tco_rows("1 11 p2", "1 12 p1", "2 21 p1"))
  tco("roster_empty", "ok", ms, c(3L, 4L, 9L), is_out(NULL))
  tco("ids", "ok", ids, c(2L, 1L, 3L, 4L),
    tco_rows("1 1 1", "1 3 3", "2 1 1", "2 2 2"))
  tco("ids_empty", "ok", ids, 3L, is_out(NULL))
  tco("neither", "ok", list(id_col = "pid"), 1L, is_out(NULL))
  ids_env <- new.env(parent = emptyenv())
  ids_env$batch_id_list <- list(5L)
  tco("env_study", "ok", ids_env, 1L, tco_rows("1 5 5"))
  tco("atomic_study", "ok", "cc36", 1L, is_out(NULL))
  tco("roster_no_id_col", "error", list(matched_set_roster = roster), 2L,
    must = "attempt to select less than one element in get1index")

  # ---- The synthetic inputs of .tte_check_copies_agree() -------------------
  # Each fixture writes its skeleton files below the replay directory, which
  # has one path in both drivers. A skeleton holds id, isoyearweek, isoyear
  # and x. With an empty spec, isoyear is the one column the check compares.
  sk_rows <- function(id, weeks = c("2020-01", "2020-02"), isoyear = 2020L) {
    return(data.table::data.table(
      id = rep(id, each = length(weeks)),
      isoyearweek = rep(weeks, length(id)),
      isoyear = isoyear,
      x = "cc36"
    ))
  }
  tca <- function(tag, expect, study, skeletons, check = NULL, must = NULL) {
    d <- file.path(replay_dir, "tca", tag)
    dir.create(d, recursive = TRUE)
    files <- file.path(d, names(skeletons))
    for (i in seq_along(files)) {
      qs2::qs_save(skeletons[[i]], files[i])
    }
    syn("tca", tag, expect, list(study = study, files = files, spec = list(),
      enrollment_specs = list()), check, must)
    unlink(d, recursive = TRUE)
    return(invisible(NULL))
  }
  is_null <- function(v, a) is.null(v)
  two <- list(batch_id_list = list(c(1L, 2L), c(2L, 3L)))
  tca("agree", "ok", two, list(skeleton_00001.qs2 = sk_rows(c(1L, 2L)),
    skeleton_00002.qs2 = sk_rows(c(2L, 3L))), is_null)
  tca("weeks_differ", "error", two,
    list(skeleton_00001.qs2 = sk_rows(c(1L, 2L)),
      skeleton_00002.qs2 = rbind(sk_rows(c(2L, 3L)),
        sk_rows(2L, "2020-03"))),
    must = paste0("the copies of person 2 in the skeleton files hold ",
      "different weeks"))
  tca("values_differ", "error", two,
    list(skeleton_00001.qs2 = sk_rows(c(1L, 2L)),
      skeleton_00002.qs2 = sk_rows(c(2L, 3L), isoyear = 2021L)),
    must = paste0("the spec reads column 'isoyear', and the copies of ",
      "person 2 hold different values in it"))
  tca("no_copies", "ok", list(batch_id_list = list(1L, 2L)),
    list(skeleton_00001.qs2 = sk_rows(1L), skeleton_00002.qs2 = sk_rows(2L)),
    is_null)
  tca("no_study", "ok", list(), list(skeleton_00001.qs2 = sk_rows(1L)),
    is_null)
  # Person 5 has copies in batches 2 and 3, outside the batches of person 2,
  # the first person with copies. So the check does not read person 5.
  tca("outside", "ok",
    list(batch_id_list = list(c(1L, 2L), c(2L, 5L), 5L)),
    list(skeleton_00001.qs2 = sk_rows(c(1L, 2L)),
      skeleton_00002.qs2 = sk_rows(c(2L, 5L)),
      skeleton_00003.qs2 = sk_rows(5L, isoyear = 2030L)), is_null)
  tca("roster", "ok", list(
    matched_set_roster = list(
      data.table::data.table(skeleton_id = c(11L, 12L), pid = c("a", "b")),
      data.table::data.table(skeleton_id = 21L, pid = "a")
    ),
    id_col = "pid"
  ), list(skeleton_00001.qs2 = sk_rows(c(11L, 12L)),
    skeleton_00002.qs2 = sk_rows(21L)), is_null)
  tca("roster_differ", "error", list(
    matched_set_roster = list(
      data.table::data.table(skeleton_id = 11L, pid = "a"),
      data.table::data.table(skeleton_id = 21L, pid = "a")
    ),
    id_col = "pid"
  ), list(skeleton_00001.qs2 = sk_rows(11L),
    skeleton_00002.qs2 = sk_rows(21L, isoyear = 1999L)),
    must = "the copies of person a hold different values in it")
  tca("unnamed_no_copies", "ok", list(batch_id_list = list(1L, 2L)),
    list(cc36_a.qs2 = sk_rows(1L)), is_null)
  tca("unnamed_no_study", "ok", list(), list(cc36_a.qs2 = sk_rows(1L)),
    is_null)
  tca("unnamed_once", "ok", two,
    list(cc36_a.qs2 = sk_rows(c(1L, 2L)), skeleton_00002.qs2 = sk_rows(3L)),
    is_null)
  tca("unnamed_twice", "error", two,
    list(cc36_a.qs2 = sk_rows(c(1L, 2L)),
      skeleton_00002.qs2 = sk_rows(c(2L, 3L))),
    must = paste0("the skeleton files hold a person more than once, and ",
      "skeleton file 'cc36_a.qs2' is not named skeleton_NNNNN.qs2."))

  # ---- The derived inputs of .write_arm_sizes_sheet() ----------------------
  # Each reads a recorded call again and changes one input. The check reads
  # the workbook after the call.
  cells_of <- function(wb, sheet) {
    return(as.matrix(openxlsx::readWorkbook(
      wb,
      sheet,
      colNames = FALSE,
      skipEmptyRows = FALSE,
      skipEmptyCols = FALSE
    )))
  }
  fills_of <- function(wb, sheet) {
    out <- character()
    for (s in wb$styleObjects) {
      fg <- s$style$fill$fillFg
      if (identical(s$sheet, sheet) && !is.null(fg)) {
        out <- c(out, substring(unname(unlist(fg))[1L], 3L))
      }
    }
    return(out)
  }
  arm_sheet <- ns$.SHEET_ARM_SIZES
  was_f <- template("was", function(r, z) {
    sc <- r$args$subgroup_counts
    return(z$ok && any(vapply(sc, data.table::is.data.table, TRUE)))
  })
  was_eid <- function(r) {
    sc <- r$args$subgroup_counts
    return(names(sc)[vapply(sc, data.table::is.data.table, TRUE)][1L])
  }
  was_cells <- function(x, r) cells_of(r$args$wb, arm_sheet)
  rec_syn("was", was_f, "level_rows", "ok", identity,
    function(x, r) any(grepl(" | ", was_cells(x, r)[, 2L], fixed = TRUE)) &&
      any(was_cells(x, r) == "n/a", na.rm = TRUE))
  rec_syn("was", was_f, "level_rows_empty", "ok", function(r) {
    eid <- was_eid(r)
    r$args$subgroup_counts[[eid]] <- r$args$subgroup_counts[[eid]][0L]
    return(r)
  }, function(x, r) !any(was_cells(x, r) == "n/a", na.rm = TRUE))
  rec_syn("was", was_f, "level_rows_frame", "ok", function(r) {
    eid <- was_eid(r)
    r$args$subgroup_counts[[eid]] <- as.data.frame(
      r$args$subgroup_counts[[eid]]
    )
    return(r)
  }, function(x, r) !any(was_cells(x, r) == "n/a", na.rm = TRUE))
  rec_syn("was", was_f, "no_counts", "ok", function(r) {
    r$args$subgroup_counts <- NULL
    return(r)
  }, function(x, r) !any(grepl(" | ", was_cells(x, r)[, 2L], fixed = TRUE)))
  # A target ratio of 1e6 makes the comparator pool short in each
  # enrollment with an eligible intervention arm.
  rec_syn("was", was_f, "short", "ok", function(r) {
    p <- r$args$plan
    sp <- p$spec
    for (i in seq_along(sp$enrollments)) {
      sp$enrollments[[i]]$treatment$implementation$
        comparator_to_intervention_ratio <- 1e6
    }
    p$spec <- sp
    return(r)
  }, function(x, r) "FFE699" %in% fills_of(r$args$wb, arm_sheet))
  rec_syn("was", was_f, "sheet_exists", "error", function(r) {
    openxlsx::addWorksheet(r$args$wb, arm_sheet)
    return(r)
  }, must = "already exists")

  # ---- The derived inputs of .acc_subgroups() ------------------------------
  # Each reads a recorded call again and drops a stored slot of each result.
  asg_f <- template("asg", function(r, z) {
    return(z$ok && data.table::is.data.table(z$value) &&
      any(z$value$strata_stored) && any(!is.na(z$value$em_pvalue)))
  })
  asg_drop <- function(what) {
    return(function(r) {
      p <- r$args$plan
      res <- p$results_ett
      for (id in names(res)) {
        for (key in ns$.acc_subgroup_keys(res[[id]])) {
          for (w in what) {
            res[[id]][[key[[w]]]] <- NULL
          }
        }
      }
      p$results_ett <- res
      return(r)
    })
  }
  asg_val <- function(x) x$it$value
  rec_syn("asg", asg_f, "strata_only", "ok", asg_drop("emtest_slot"),
    function(x, r) {
      v <- asg_val(x)
      return(nrow(v) > 0L && all(v$strata_stored) && all(is.na(v$em_pvalue)))
    })
  rec_syn("asg", asg_f, "test_only", "ok", asg_drop("subgroup_slot"),
    function(x, r) {
      v <- asg_val(x)
      return(nrow(v) > 0L && all(!v$strata_stored) &&
        all(v$subgroup_level == "all"))
    })
  rec_syn("asg", asg_f, "neither", "ok",
    asg_drop(c("subgroup_slot", "emtest_slot")),
    function(x, r) nrow(asg_val(x)) == 0L)
  rec_syn("asg", asg_f, "no_results", "ok", function(r) {
    r$args$plan$results_ett <- list()
    return(r)
  }, function(x, r) nrow(asg_val(x)) == 0L)

  # ---- Formals ---------------------------------------------------------------
  fm <- function(f) {
    return(lapply(formals(f), deparse))
  }
  # The formals of dc are those of the method, not of its wrapper in fns.
  fmls <- fns
  fmls$dc <- ns$RegistryStudy$public_methods$describe_codes
  save_item("formals", lapply(fmls, fm))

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
tmp <- tempfile("cc36_golden_r9_")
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
    # The skeleton files that a call of tca can read. See the header.
    .cc36_disk <- function(paths) {
      out <- list(dirs = character(), files = list(), cwd = NULL)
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
    .cc36_rec <- function(kind, fm, env) {
      # The count lives in an option, because a worker process MAY load the
      # package again for a new task. A count in the namespace then starts
      # again at 1, and a new call overwrites the files of an earlier one.
      n <- getOption("cc36_n", 0L) + 1L
      options(cc36_n = n)
      id <- file.path(REC_DIR, sprintf("%d_%06d_%s", Sys.getpid(), n, kind))
      .cc36_log(kind)
      # An argument whose promise stops when it is forced is saved as the
      # class and text of its error. The call then stops with the first such
      # error, as the target would when it forced the argument.
      a <- list()
      bad <- NULL
      for (nm in fm) {
        # `self` of the method dc is a binding of its frame, not a formal.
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
        cwd = getwd(),
        disk = if (kind == "tca") .cc36_disk(a[["files"]])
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
      if (!is.null(bad)) {
        .cc36_done(id, kind, "cc36-abnormal")
        stop(bad)
      }
      do.call(
        on.exit,
        list(
          bquote(.cc36_done(
            .(id),
            .(kind),
            returnValue("cc36-abnormal")
          )),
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
