# Usage: Rscript dev/cc36_golden_r4.R [<current tree> [<recording dir>]]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 4 of swereg #36 plan 3 splits seven expressions into helpers:
#   - TTEPlan$s3_feasibility() (kind "s3f")
#   - TTEPlan$recompute_baselines() (kind "rb")
#   - .ds_diff_enrollments() (kind "dsd")
#   - .tte_est_irr_by_subgroup() (kind "irr")
#   - .tte_enrollment_exempt_problems() (kind "exm")
#   - .tte_canonical_needed_cols() (kind "ncol")
#   - .summary_estimand_cells() (kind "sec")
# This script compares the outputs of baseline commit ea16b682 with the
# outputs of the current tree. Each tree runs the same driver in its own
# Rscript process.
#
# The recorded inputs. A recorder process runs the tests/testthat/test-*.R
# files with NOT_CRAN=true, on a probe copy of the baseline tree. The probe
# copy adds one statement at the start of each target. The method s3f MUST
# keep its call of .validate_n_workers() as its first statement. So its
# probe statement is the first statement of .validate_n_workers(), and it
# records the frame of the method when the caller is s3f. In every process
# that runs the probe copy, worker processes included, the statement saves:
#   - the arguments of the call,
#   - the random seed, the swereg options and the SWEREG_* environment
#     variables,
#   - the time and the working directory at the start of the call,
#   - each function of six package namespaces whose environment is not that
#     namespace, because a test mock is such a function,
#   - for s3f and rb, the plan, and a copy of the directories of the call.
# The directories of a call of s3f or rb are:
#   - the output directory of the arguments and of the plan,
#   - the candidate directories of the plan and of its results,
#   - the directories of the skeleton files and of the study.
# The probe copies each one below the temporary directory of an R process,
# an Rtmp* directory beside its own. It does not copy one inside the
# recording directory. A test MAY run a method in a subprocess on the
# directories of the test process. The copy holds every file and directory
# under it, with its modification time. For each one that does not
# exist, the probe saves the nearest directory above it that exists.
# At the end of the call the probe saves whether the call returned or
# stopped. For the five plain targets it also saves the value, and the
# arguments that the call can change by reference. A closure is such an
# argument, because it changes its own environment.
#
# The value of s3f and rb is the plan. It carries times and run ids that the
# call makes after the probe saved the clock. So the probe does not save it,
# and the comparison with the tests reads the outcome only.
#
# The left-out test file. As in phases 2 and 3, the recorder does not run
# test-validation-evidence-version.R. The probe copy edits an estimator file,
# and the test then fails on it.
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
# reach the workers. It stops if no worker process called
# .tte_canonical_needed_cols(). It stops if the number of saved calls of a
# process differs from its log lines, or if a saved call has no end record.
# The measured result is in the lines BATCH_TARGETS, WORKER_CALLS and
# RECORDED_CALLS.
#
# The replay. Both drivers replay every saved call, one item per call. The
# drivers run one after the other, because a replay of s3f or rb uses the
# paths of the tests. Each driver loads a copy of its tree at one path, and
# every file of the copy has one fixed modification time. Before a call the
# driver:
#   1. sets the saved seed, options and environment variables,
#   2. puts back each saved mock whose name the driver holds as a plain
#      namespace function,
#   3. makes Sys.getpid() return the id of the process that made the call,
#      and Sys.time() return the saved time,
#   4. for s3f and rb, makes each saved directory again at its own path, with
#      its files and their modification times, and the saved nearest
#      directories. A directory that exists already stops the driver.
# The driver binds each method of a saved R6 object again from its tree, so
# a replay runs the code of the tree. A test passes the probe copy as the
# swereg_dev_path of s3f, and the replay passes the tree of the driver. After
# the call the driver puts the state back, and deletes the directories that
# it made and the directories that the call made.
#
# A replay MUST give the outcome that the call had in the tests. In the
# baseline driver, a replay of a plain target MUST also give the value of the
# test call, and its arguments after the call. That comparison has no mask.
#
# The synthetic inputs. At least one fixture per branch of each target. Each
# fixture is registered with the outcome it MUST have, "ok" or "error". An
# "ok" fixture checks the value of its branch. An "error" fixture names its
# message. A fixture of s3f, rb, sec or irr reads a recorded call again and
# changes one input. A fixture of a plain target runs with Sys.time() fixed
# at 2026-01-01 00:00:00 UTC.
#
# The recorded content of each call:
#   - the value with every attribute, and its visibility,
#   - every printed line, and the class and text of every condition,
#   - each argument that is an environment, a data.table or a closure, after
#     the call,
#   - for s3f and rb, the public and private non-function fields of the plan
#     after the call, and every file and directory under its directories.
#     A qs2 file is recorded by its value, and any other file by its bytes.
#     A workbook is recorded by the name and the bytes of each file in it.
# The formals of the seven targets are items too.
#
# Pinned values. Both drivers pin the clock, the process id and the names of
# batchit attempts, so no item needs a mask. batchit names an attempt with
# the base name of a tempfile(). Each driver names the attempts of one call
# of s3f or rb cc36000001, cc36000002 and on.
#
# Dropped content. As rule 4 of the contract requires, the driver drops the
# .internal.selfref pointer of a data.table. It records an environment by its
# bindings, and a function by its text. A closure argument is recorded by the
# bindings of its environment. An R6 object is an environment. Its methods,
# its active bindings and its .__enclos_env__ binding are not recorded. The
# private fields of the plan are recorded through its .__enclos_env__. The
# zip headers of a workbook are not recorded, because they hold the clock
# time of the write. Nothing else of a recorded value is dropped.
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
# The probe copy edits the estimator file R/tte_estimation.R. As in phases 2
# and 3, the recorder leaves this test out, because an edit of an estimator
# file changes the estimator hash.
left_out <- "test-validation-evidence-version.R"

# The seven targets: the kind of a call, the file and the header line of the
# probe, and the formals that the probe records. The probe of s3f sits in
# .validate_n_workers(), because the first statement of the method MUST stay
# its call of .validate_n_workers() (test-n_workers_entry_points.R). `what`
# is the second argument of that call. `method` names an R6 method.
targets <- list(
  s3f = list(
    file = "default_n_workers.R",
    header = ".validate_n_workers <- function(n_workers, what = \"n_workers\") {",
    formals = c("n_workers", "output_dir", "swereg_dev_path"),
    what = "s3_feasibility()",
    method = "s3_feasibility"
  ),
  rb = list(
    file = "r6_tteplan_results.R",
    header = paste0(
      "  function(output_dir = NULL, enrollment_ids = NULL, ",
      "force = FALSE) {"
    ),
    formals = c("output_dir", "enrollment_ids", "force"),
    method = "recompute_baselines"
  ),
  dsd = list(
    file = "reload_spec.R",
    header = ".ds_diff_enrollments <- function(old, new, pc, ps) {",
    formals = c("old", "new", "pc", "ps"),
    fn = ".ds_diff_enrollments"
  ),
  irr = list(
    file = "tte_estimation.R",
    header = ".tte_est_irr_by_subgroup <- function(",
    formals = c("self", "weight_col", "subgroup_var", "conf_level"),
    fn = ".tte_est_irr_by_subgroup"
  ),
  exm = list(
    file = "tteplan_check_spec.R",
    header = ".tte_enrollment_exempt_problems <- function(spec) {",
    formals = "spec",
    fn = ".tte_enrollment_exempt_problems"
  ),
  ncol = list(
    file = "tteplan_s1a_worker.R",
    header = paste0(
      ".tte_canonical_needed_cols <- function(spec, enrollment_specs, ",
      "all_cols) {"
    ),
    formals = c("spec", "enrollment_specs", "all_cols"),
    fn = ".tte_canonical_needed_cols"
  ),
  sec = list(
    file = "tteplan_summary_sheet.R",
    header = ".summary_estimand_cells <- function(est, ett_ids, slots) {",
    formals = c("est", "ett_ids", "slots"),
    fn = ".summary_estimand_cells"
  )
)
kinds_all <- names(targets)
r6_kinds <- c("s3f", "rb")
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
  kinds_all <- c("s3f", "rb", "dsd", "irr", "exm", "ncol", "sec")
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
#   - a worker called .tte_canonical_needed_cols(),
#   - every target call in the log, in any process, has a saved call and an
#     end record.
# It writes the index of the calls.
check_recording <- function(
  rec_dir,
  log_file,
  batch_targets,
  n_passed,
  n_skipped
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
  # .tte_canonical_needed_cols() runs inside the s1a batch workers. A
  # recording without a worker call of it did not record what the brief
  # requires.
  if (n[["ncol"]] == 0L) {
    cat("WORKER_NCOL_NOT_RECORDED\n")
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
  # batchit names each attempt of a work item with the base name of a
  # tempfile(). The name reaches the commit record that a work item leaves.
  # Its length can reach the size of a work directory that a method prints.
  # Both drivers replace the name with a count that starts again at 1 for
  # each call of an R6 method, as they pin the clock.
  token <- new.env()
  token$n <- 0L
  bns <- asNamespace("batchit")
  unlockBinding(".batch_new_attempt_token", bns)
  assign(
    ".batch_new_attempt_token",
    function() {
      token$n <- token$n + 1L
      return(sprintf("cc36%06d", token$n))
    },
    envir = bns
  )
  lockBinding(".batch_new_attempt_token", bns)
  fns <- list(
    dsd = ns$.ds_diff_enrollments,
    irr = ns$.tte_est_irr_by_subgroup,
    exm = ns$.tte_enrollment_exempt_problems,
    ncol = ns$.tte_canonical_needed_cols,
    sec = ns$.summary_estimand_cells
  )
  methods <- c(s3f = "s3_feasibility", rb = "recompute_baselines")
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

  # ---- The directories of a call of an R6 method ---------------------------
  # The highest directory of `p` that does not exist, or NULL.
  missing_top <- function(p) {
    if (dir.exists(p)) {
      return(NULL)
    }
    top <- p
    while (!dir.exists(dirname(top))) {
      top <- dirname(top)
    }
    return(top)
  }
  # The saved directory trees of a call, made again at their own paths.
  # A tree that exists already stops the driver, so a replay never writes
  # into a directory that it did not make. Each file and directory gets its
  # saved modification time back, because the sweep of a scratch root reads
  # it. Returns the directories that it made.
  restore_trees <- function(disk) {
    made <- character()
    # Every tree is checked before the first one is made, so a stop leaves
    # nothing behind.
    there <- disk$tops[file.exists(disk$tops)]
    if (length(there)) {
      stop("a recorded directory exists at replay: ", there[1L])
    }
    for (k in seq_along(disk$tops)) {
      top <- disk$tops[k]
      made <- c(made, missing_top(dirname(top)), top)
      dir.create(dirname(top), recursive = TRUE, showWarnings = FALSE)
      ok <- file.copy(
        file.path(rec_dir, disk$stored[k]),
        dirname(top),
        recursive = TRUE,
        copy.date = TRUE
      )
      if (!ok || !dir.exists(top)) {
        stop("cannot restore ", top)
      }
    }
    for (p in disk$parents) {
      made <- c(made, missing_top(p))
      dir.create(p, recursive = TRUE, showWarnings = FALSE)
    }
    if (length(disk$mtime)) {
      # Deepest first, so that a later entry does not change the time of
      # its parent.
      o <- order(-nchar(names(disk$mtime)))
      Sys.setFileTime(names(disk$mtime)[o], disk$mtime[o])
    }
    return(unique(made))
  }
  # The content of a file: a qs2 file by its value, and any other file by
  # its bytes. A workbook is recorded by the name and the bytes of each file
  # in it. Its zip entries carry the clock time of the write, which the pin
  # of Sys.time() does not reach.
  read_file <- function(p) {
    if (grepl("[.]xlsx$", p)) {
      d <- tempfile("cc36_xlsx_")
      utils::unzip(p, exdir = d)
      f <- sort(utils::unzip(p, list = TRUE)$Name)
      v <- lapply(stats::setNames(file.path(d, f), f), function(q) {
        return(readBin(q, "raw", file.size(q)))
      })
      unlink(d, recursive = TRUE)
      return(list(xlsx = v))
    }
    if (grepl("[.]qs2$", p)) {
      v <- tryCatch(
        ns$qs2_read(p),
        error = function(e) list(read_error = conditionMessage(e))
      )
      return(list(qs2 = r6_fields(v)))
    }
    return(readBin(p, "raw", file.size(p)))
  }
  # Every file and directory under the existing directories of `dirs`, by
  # path and content.
  tree_state <- function(dirs) {
    out <- list()
    for (d in dirs[dir.exists(dirs)]) {
      f <- sort(list.files(
        d,
        all.files = TRUE,
        recursive = TRUE,
        include.dirs = TRUE,
        no.. = TRUE
      ))
      out[[d]] <- lapply(stats::setNames(file.path(d, f), f), function(p) {
        if (dir.exists(p)) {
          return("<dir>")
        }
        return(read_file(p))
      })
    }
    return(out)
  }
  # The top directories of a set of paths: a path inside another one of the
  # set is dropped.
  tops_of <- function(p) {
    p <- sort(unique(p))
    keep <- vapply(p, function(x) {
      other <- setdiff(p, x)
      return(length(other) == 0L || !any(startsWith(x, paste0(other, "/"))))
    }, TRUE)
    return(p[keep])
  }

  # ---- One call of an R6 method ----------------------------------------------
  # `r` is a saved call: the plan, the arguments, and the state of the call.
  # Returns the replay and the content of the item.
  call_r6 <- function(kind, r, pid = NULL, change_plan = identity,
                      base_fns = list()) {
    rec <- r$extra
    token$n <- 0L
    plan <- realloc(rec$self)
    rebind(plan)
    plan <- change_plan(plan)
    a <- r$args
    # A test passes the probe copy as the dev path of the workers. The
    # replay passes the tree under test.
    if (
      is.character(a$swereg_dev_path) &&
        length(a$swereg_dev_path) == 1L &&
        identical(
          normalizePath(a$swereg_dev_path, mustWork = FALSE),
          probe_root
        )
    ) {
      a$swereg_dev_path <- pkg_root
    }
    made <- restore_trees(rec$disk)
    # The directories that the call MAY create. Each one that does not exist
    # now is deleted after the call.
    created <- unlist(lapply(rec$disk$cands, missing_top))
    wd <- if (!is.null(rec$cwd) && dir.exists(rec$cwd)) rec$cwd else replay_dir
    old_wd <- setwd(wd)
    set_seed(rec$seed)
    mocked <- install_mocks(rec$mocks)
    state <- set_state(rec)
    real_pid <- set_base("Sys.getpid", pid)
    real_time <- set_base("Sys.time", rec$time %||% fixed_time)
    real_other <- lapply(names(base_fns), function(nm) {
      real <- get(nm, envir = baseenv())
      unlockBinding(nm, baseenv())
      assign(nm, base_fns[[nm]](real), envir = baseenv())
      lockBinding(nm, baseenv())
      return(real)
    })
    # A TTEPlan has a `[[` method, so the method is read with .subset2().
    it <- run(do.call(.subset2(plan, methods[[kind]]), a, quote = TRUE))
    for (k in seq_along(base_fns)) {
      reset_base(names(base_fns)[k], real_other[[k]])
    }
    reset_base("Sys.time", real_time)
    reset_base("Sys.getpid", real_pid)
    reset_state(state)
    remove_mocks(mocked)
    setwd(old_wd)
    extra <- list(
      value = r6_fields(it$value),
      value_is_plan = identical(it$value, plan),
      plan = r6_fields(plan),
      files = tree_state(tops_of(rec$disk$cands))
    )
    unlink(unique(c(made, created)), recursive = TRUE)
    return(list(it = it, extra = extra, plan = plan))
  }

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
      value = r6_fields(it$value),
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
    if (r$kind %in% names(methods)) {
      x <- call_r6(r$kind, r, pid)
      put(tag, expect, x$it, x$extra)
      next
    }
    x <- call_plain(r$kind, r$args, r$extra, pid)
    put(tag, expect, x$it, x$extra)
    if (tree != "base") {
      next
    }
    got <- list(
      value = if (!x$it$errored) r6_fields(x$it$value),
      refs = x$extra$refs
    )
    want <- list(
      value = if (z$ok) r6_fields(realloc(z$value)),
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
  # A fixture of an R6 method reads a recorded call again and changes one
  # input. `edit` changes the saved call. `check` reads the replay and the
  # content of the item.
  r6_syn <- function(kind, f, tag, expect, edit, check = NULL, must = NULL,
                     base_fns = list()) {
    tag <- paste0(kind, "_syn_", tag)
    r <- edit(fresh(f))
    x <- call_r6(kind, r, as.integer(sub("_.*$", "", f)), base_fns = base_fns)
    put(tag, expect, x$it, x$extra, must)
    if (expect == "error" && is.null(must)) {
      stop("fixture ", tag, " names no message")
    }
    if (expect == "ok" && !shows(check, x, r)) {
      reach_fail(tag, "the replay does not show the branch")
    }
    return(invisible(NULL))
  }
  printed <- function(x, text) {
    return(any(grepl(text, c(
      x$it$printed,
      vapply(x$it$conditions, function(cnd) cnd$text, "")
    ), fixed = TRUE)))
  }

  # ---- The synthetic inputs of .tte_enrollment_exempt_problems() ----------
  exm <- function(tag, enrollments, check, spec = NULL) {
    spec <- spec %||% list(enrollments = enrollments)
    syn("exm", tag, "ok", list(spec = spec), check)
  }
  none <- function(v, a) identical(v, list())
  # The message of the first problem holds `text`.
  says <- function(n, text) {
    return(function(v, a) {
      length(v) == n &&
        identical(v[[1L]]$path, "$/enrollments[]/minimum_events_rule_exempt") &&
        grepl(text, v[[1L]]$message, fixed = TRUE)
    })
  }
  exm("no_enrollments", NULL, none, spec = list(study = list()))
  exm("spec_not_list", NULL, none, spec = "spec")
  exm("enrollments_named", list(a = list(id = "01")), none)
  exm("enrollments_empty", list(), none)
  exm("key_absent", list(list(id = "01")), none)
  exm(
    "true_and_false",
    list(
      list(id = "01", minimum_events_rule_exempt = TRUE),
      list(id = "02", minimum_events_rule_exempt = FALSE)
    ),
    none
  )
  exm(
    "entry_not_list",
    list("01", list(id = "02", minimum_events_rule_exempt = "yes")),
    says(1L, "enrollments[2] '02' has minimum_events_rule_exempt")
  )
  exm(
    "na_logical",
    list(list(id = "01", minimum_events_rule_exempt = NA)),
    says(1L, "has minimum_events_rule_exempt NA. ")
  )
  exm(
    "na_character",
    list(list(id = "01", minimum_events_rule_exempt = NA_character_)),
    says(1L, "has minimum_events_rule_exempt NA. ")
  )
  exm(
    "string",
    list(list(id = "01", minimum_events_rule_exempt = "yes")),
    function(v, a) {
      length(v) == 1L && !grepl("exempt NA. ", v[[1L]]$message, fixed = TRUE)
    }
  )
  exm(
    "two_values",
    list(list(id = "01", minimum_events_rule_exempt = c(TRUE, FALSE))),
    says(1L, "MUST be one logical: true or false.")
  )
  exm(
    "null_value",
    list(list(id = "01", minimum_events_rule_exempt = NULL)),
    says(1L, "enrollments[1] '01' has minimum_events_rule_exempt")
  )
  exm(
    "list_value",
    list(list(id = "01", minimum_events_rule_exempt = list(TRUE))),
    says(1L, "enrollments[1] '01'")
  )
  exm(
    "no_id_and_two_problems",
    list(
      list(minimum_events_rule_exempt = 1),
      list(id = "02", minimum_events_rule_exempt = "no")
    ),
    function(v, a) {
      length(v) == 2L && grepl("enrollments[2] '02'", v[[2L]]$message,
        fixed = TRUE)
    }
  )

  # ---- The synthetic inputs of .tte_canonical_needed_cols() ---------------
  ncol_spec <- function() {
    return(list(
      enrollments = list(list(
        id = "01",
        additional_inclusion = list(list(implementation = list(
          source_variable = "inc_src",
          variable = "inc_var"
        ))),
        additional_exclusion = list(
          list(implementation = list(source_variable_combined = "exc_comb")),
          list(implementation = list(source_variable_combined = "absent"))
        )
      )),
      inclusion_criteria = list(criteria = list(list(
        implementation = list(source_variable = "gic_src")
      ))),
      exclusion_criteria = list(list(
        implementation = list(source_variable = c("gex_a", "gex_b"))
      )),
      confounders = list(
        list(implementation = list(variable = "conf_var")),
        list(implementation = NULL)
      ),
      outcomes = list(list(implementation = list(
        variable = "out_var",
        source_variable = "out_src"
      )))
    ))
  }
  ncol_es <- function() {
    return(list(
      list(
        treatment_impl = list(variable = "tx"),
        design = list(observed_var = list(column = "obs"))
      ),
      list(treatment_impl = list(), design = list(observed_var = NULL)),
      list(
        treatment_impl = list(variable = "tx2"),
        design = list(observed_var = list(column = NA))
      )
    ))
  }
  ncol_cols <- c(
    "id", "isoyear", "isoyearweek", "inc_src", "inc_var", "exc_comb",
    "gic_src", "gex_a", "gex_b", "conf_var", "out_var", "out_src", "tx",
    "obs", "other"
  )
  ncol <- function(tag, expect, spec, es, check = NULL, must = NULL,
                   cols = ncol_cols) {
    syn(
      "ncol",
      tag,
      expect,
      list(spec = spec, enrollment_specs = es, all_cols = cols),
      check,
      must
    )
  }
  ncol("every_block", "ok", ncol_spec(), ncol_es(), function(v, a) {
    identical(sort(v), sort(setdiff(ncol_cols, c("other", "tx2"))))
  })
  ncol("empty_spec", "ok", list(), list(), function(v, a) {
    identical(v, c("id", "isoyearweek", "isoyear"))
  })
  ncol("columns_absent", "ok", ncol_spec(), ncol_es(), function(v, a) {
    identical(v, c("id", "obs"))
  }, cols = c("obs", "id", "nothing"))
  ncol(
    "global_blocks_only",
    "ok",
    local({
      s <- ncol_spec()
      s$enrollments <- NULL
      s
    }),
    list(),
    function(v, a) "gic_src" %in% v && !"inc_src" %in% v
  )
  ncol(
    "implementation_atomic",
    "error",
    list(confounders = list(list(implementation = "conf"))),
    list(),
    must = "$ operator is invalid for atomic vectors"
  )
  ncol(
    "combined_two_values",
    "error",
    list(outcomes = list(list(implementation = list(
      source_variable_combined = c("a", "b")
    )))),
    list(),
    must = "'length = 2' in coercion to 'logical(1)'"
  )

  # ---- The synthetic inputs of .ds_diff_enrollments() ---------------------
  # The two recorders of a diff, as .diff_specs() makes them. Each one adds a
  # line to its vector in an environment of its own.
  dsd_args <- function(old, new) {
    e <- new.env(parent = ns)
    e$cosmetic <- character()
    e$structural <- character()
    pc <- function(path, before, after) {
      cosmetic <<- c(
        cosmetic,
        sprintf("%s: %s -> %s", path, .ds_show(before), .ds_show(after))
      )
      return(invisible(NULL))
    }
    ps <- function(path, before, after) {
      structural <<- c(
        structural,
        sprintf("%s: %s -> %s", path, .ds_show(before), .ds_show(after))
      )
      return(invisible(NULL))
    }
    environment(pc) <- e
    environment(ps) <- e
    return(list(old = old, new = new, pc = pc, ps = ps))
  }
  dsd_log <- function(a) {
    return(mget(c("cosmetic", "structural"), envir = environment(a$pc)))
  }
  dsd_enr <- function(...) {
    e <- list(
      id = "01",
      name = "first",
      family = "fam",
      observed_var = list(column = "obs"),
      intervention_tolerance_weeks = 1L,
      comparator_tolerance_weeks = 2L,
      additional_inclusion = list(list(name = "age")),
      additional_exclusion = list(list(name = "prior")),
      treatment = list(
        name = "tx",
        description = "treatment",
        implementation = list(variable = "rx"),
        arms = list(intervention = "a", comparator = "b")
      )
    )
    x <- list(...)
    for (nm in names(x)) {
      e[nm] <- list(x[[nm]])
      if (is.null(x[[nm]])) {
        e[[nm]] <- NULL
      }
    }
    return(e)
  }
  dsd <- function(tag, old, new, check) {
    syn("dsd", tag, "ok", dsd_args(old, new), function(v, a) {
      is.null(v) && check(dsd_log(a))
    })
  }
  dsd("no_enrollments", list(), list(), function(l) {
    length(l$cosmetic) == 0L && length(l$structural) == 0L
  })
  dsd("unchanged", list(enrollments = list(dsd_enr())),
    list(enrollments = list(dsd_enr())), function(l) {
      length(l$cosmetic) == 0L && length(l$structural) == 0L
    })
  dsd("added", list(), list(enrollments = list(dsd_enr())), function(l) {
    identical(length(l$structural), 1L) &&
      grepl("<added>", l$structural, fixed = TRUE)
  })
  dsd("removed", list(enrollments = list(dsd_enr())), list(), function(l) {
    identical(length(l$structural), 1L) &&
      grepl("<removed>", l$structural, fixed = TRUE)
  })
  dsd(
    "every_field",
    list(enrollments = list(dsd_enr())),
    list(enrollments = list(dsd_enr(
      name = "renamed",
      family = "other",
      minimum_events_rule_exempt = TRUE,
      observed_var = list(column = "obs2"),
      intervention_tolerance_weeks = 3L,
      comparator_tolerance_weeks = 4L,
      additional_inclusion = list(list(name = "age2")),
      additional_exclusion = list(list(name = "prior2")),
      treatment = list(
        name = "tx2",
        description = "changed",
        implementation = list(variable = "rx2"),
        arms = list(intervention = "c", comparator = "d")
      )
    ))),
    function(l) length(l$cosmetic) == 7L && length(l$structural) == 6L
  )
  # A plan saved before the observation contract carries no tolerance. It
  # reads as 0 weeks.
  dsd(
    "tolerance_default",
    list(enrollments = list(dsd_enr(
      intervention_tolerance_weeks = NULL,
      comparator_tolerance_weeks = NULL
    ))),
    list(enrollments = list(dsd_enr(
      intervention_tolerance_weeks = 0L,
      comparator_tolerance_weeks = 5L
    ))),
    function(l) {
      identical(length(l$structural), 1L) &&
        grepl("comparator_tolerance_weeks", l$structural, fixed = TRUE)
    }
  )
  dsd(
    "unclassified_keys",
    list(enrollments = list(dsd_enr())),
    list(enrollments = list(dsd_enr(
      extra = 1,
      treatment = list(
        name = "tx",
        description = "treatment",
        implementation = list(variable = "rx"),
        arms = list(intervention = "a", comparator = "b", third = "c"),
        dose = 2
      )
    ))),
    function(l) {
      identical(length(l$structural), 3L) &&
        all(grepl("(unclassified)", l$structural, fixed = TRUE))
    }
  )
  # An enrollment without an id is keyed NA, and `[[` finds no entry for
  # an NA name.
  dsd(
    "no_id",
    list(enrollments = list(dsd_enr(id = NULL))),
    list(enrollments = list(dsd_enr(id = NULL, name = "x"))),
    function(l) {
      identical(l$structural, "enrollments[NA]: <missing> -> <added>") &&
        length(l$cosmetic) == 0L
    }
  )
  syn(
    "dsd",
    "old_not_list",
    "error",
    dsd_args("old", list()),
    must = "$ operator is invalid for atomic vectors"
  )

  # ---- The synthetic inputs of .summary_estimand_cells() ------------------
  # The template: a recorded call of the per-protocol slots, with a stored
  # risk difference, and with an ETT that has no row in the estimates. A
  # fixture changes one cell of the row `sec_row()` of the estimates. That
  # row is the first per-protocol row with truncated weights, with stored
  # rates, ratio and risk difference.
  sec_f <- template("sec", function(r, z) {
    e <- r$args$est
    z$ok &&
      identical(unname(r$args$slots), c("irr_pp_trunc", "rd_pp_trunc")) &&
      any(e$rd_stored %in% TRUE) &&
      !all(r$args$ett_ids %in% e$ett_id)
  })
  sec_row <- function(e) {
    return(which(
      e$estimand == "pp" &
        e$weights == "truncated" &
        e$rates_stored %in% TRUE &
        e$irr_stored %in% TRUE &
        e$irr_interval_stored %in% TRUE &
        e$rd_stored %in% TRUE &
        !is.na(e$rd) &
        !is.na(e$rd_lo) &
        !is.na(e$persons_event_int)
    )[1L])
  }
  # The position of that row in the ETTs of the sheet.
  sec_pos <- function(a) {
    return(match(a$est$ett_id[sec_row(a$est)], a$ett_ids))
  }
  # Sets one cell of the row. A logical column becomes a character column
  # first when the value is a string.
  sec_set <- function(col, value) {
    return(function(a) {
      e <- a$est
      if (is.character(value) && !is.character(e[[col]])) {
        data.table::set(e, j = col, value = as.character(e[[col]]))
      }
      data.table::set(e, i = sec_row(e), j = col, value = value)
      return(a)
    })
  }
  # The position of that row in the template, before any edit.
  sec_i <- sec_pos(realloc(fresh(sec_f)$args))
  sec <- function(tag, expect, edit, check = NULL, must = NULL) {
    a <- edit(realloc(fresh(sec_f)$args))
    syn("sec", tag, expect, a, check, must)
  }
  withheld_status <- "below minimum-events rule (cc36 fixture)"
  sec("template", "ok", identity, function(v, a) {
    i <- sec_i
    !is.na(v$irr_ci[i]) && grepl(" (", v$irr_ci[i], fixed = TRUE) &&
      !is.na(v$rd[i]) && !is.na(v$events[i]) &&
      any(is.na(v$irr_ci)) && !anyNA(v$py_int[i])
  })
  sec(
    "slots_differ",
    "error",
    function(a) {
      a$slots <- c(irr = "irr_itt", rd = "rd_pp_trunc")
      return(a)
    },
    must = "'rd_pp_trunc' and 'irr_itt' name different estimand and"
  )
  sec(
    "slot_unknown",
    "error",
    function(a) {
      a$slots <- c(irr = "irr_none", rd = "rd_none")
      return(a)
    },
    must = "unknown result slot: irr_none"
  )
  sec(
    "no_rd_stored",
    "ok",
    function(a) {
      data.table::set(a$est, j = "rd_stored", value = FALSE)
      return(a)
    },
    function(v, a) {
      all(is.na(v$rd)) && all(is.na(v$events)) && !is.na(v$irr_ci[sec_i])
    }
  )
  sec("irr_withheld", "ok", sec_set("horizon_status", withheld_status),
    function(v, a) identical(v$irr_ci[sec_i], "NE"))
  sec("rd_withheld", "ok", sec_set("interval_status", withheld_status),
    function(v, a) {
      i <- sec_i
      identical(v$rd[i], "NE") && !is.na(v$events[i])
    })
  sec("rd_no_interval", "ok", sec_set("rd_lo", NA_real_),
    function(v, a) identical(v$rd[sec_i], "NE"))
  sec("rd_no_point", "ok", sec_set("rd", NA_real_), function(v, a) {
    is.na(v$rd[sec_i]) && !all(is.na(v$rd))
  })
  sec("events_absent", "ok", sec_set("persons_event_int", NA_real_),
    function(v, a) {
      i <- sec_i
      is.na(v$events[i]) && !is.na(v$rd[i])
    })
  sec("ci_absent", "ok", sec_set("irr_lo", NA_real_), function(v, a) {
    i <- sec_i
    !is.na(v$irr_ci[i]) && !grepl("(", v$irr_ci[i], fixed = TRUE)
  })
  sec("irr_inestimable", "ok", sec_set("irr_estimable", FALSE),
    function(v, a) {
      i <- sec_i
      is.na(v$irr_ci[i]) && !is.na(v$rd[i])
    })
  # No usable rates, and a stored risk difference: the row stays.
  sec("rd_only", "ok", sec_set("rates_stored", FALSE), function(v, a) {
    i <- sec_i
    is.na(v$irr_ci[i]) && is.na(v$py_int[i]) && !is.na(v$rd[i])
  })
  sec(
    "no_ett",
    "ok",
    function(a) {
      a$ett_ids <- character(0)
      return(a)
    },
    function(v, a) all(lengths(v) == 0L) && identical(length(v), 5L)
  )

  # ---- The synthetic inputs of .tte_est_irr_by_subgroup() -----------------
  # The template: a recorded call that returned a whole-cohort row and at
  # least two levels, with no estimate missing and no missing subgroup
  # value. A fixture changes one input of a fresh copy.
  irr_f <- template("irr", function(r, z) {
    z$ok && nrow(z$value) >= 3L && !anyNA(z$value$IRR) &&
      identical(attr(z$value, "n_na_subgroup"), 0L)
  })
  irr_args <- function(edit = identity) {
    a <- realloc(fresh(irr_f)$args)
    a$self$data <- data.table::copy(a$self$data)
    return(edit(a))
  }
  irr_tv <- function(a) a$self$design$treatment_var
  # The column of the split: the baseline copy of the subgroup variable when
  # the data holds one, as .tte_subgroup_col() picks it.
  irr_sg <- function(a) {
    e <- paste0(ns$.TTE_ENTRY_PREFIX, a$subgroup_var)
    return(if (e %in% names(a$self$data)) e else a$subgroup_var)
  }
  irr_levels <- function(a) {
    return(sort(unique(stats::na.omit(a$self$data[[irr_sg(a)]]))))
  }
  irr <- function(tag, expect, edit, check = NULL, must = NULL, rec = NULL) {
    syn("irr", tag, expect, irr_args(edit), check, must, rec)
  }
  irr("template", "ok", identity, function(v, a) {
    identical(v$level[1L], "all") && nrow(v) == length(irr_levels(a)) + 1L &&
      !anyNA(v$model_formula) && identical(attr(v, "n_na_subgroup"), 0L)
  })
  irr(
    "not_trial_level",
    "error",
    function(a) {
      a$self$data_level <- "person_week"
      return(a)
    },
    must = "irr_by_subgroup() requires trial level data."
  )
  irr(
    "weight_absent",
    "error",
    function(a) {
      a$weight_col <- "cc36_none"
      return(a)
    },
    must = "weight_col 'cc36_none' not found in data"
  )
  irr(
    "subgroup_absent",
    "error",
    function(a) {
      a$subgroup_var <- "cc36_none"
      return(a)
    },
    must = "subgroup_var 'cc36_none' not found in data"
  )
  irr(
    "event_absent",
    "error",
    function(a) {
      data.table::set(a$self$data, j = "event", value = NULL)
      return(a)
    },
    must = "'event' column not found. Run $s4_prepare_for_analysis() first."
  )
  # The weight `ipw` after per-protocol censoring.
  ipw <- function(estimand, steps) {
    return(function(a) {
      data.table::set(a$self$data, j = "ipw", value = 1)
      a$weight_col <- "ipw"
      a$self$estimand <- estimand
      a$self$steps_completed <- steps
      return(a)
    })
  }
  irr(
    "ipw_after_pp",
    "error",
    ipw("pp", "prepare_outcome"),
    must = "Cannot use 'ipw' as weight_col after per-protocol censoring."
  )
  irr("ipw_itt", "ok", ipw("itt", "prepare_outcome"), function(v, a) {
    identical(v$level[1L], "all")
  })
  irr("ipw_not_prepared", "ok", ipw("pp", character(0)), function(v, a) {
    identical(v$level[1L], "all")
  })
  irr(
    "one_level",
    "error",
    function(a) {
      d <- a$self$data
      data.table::set(d, j = irr_sg(a), value = irr_levels(a)[1L])
      return(a)
    },
    must = "' must have >= 2 non-NA levels."
  )
  irr(
    "subgroup_na",
    "ok",
    function(a) {
      d <- a$self$data
      v <- d[[irr_sg(a)]]
      v[seq_len(5L)] <- NA
      data.table::set(d, j = irr_sg(a), value = v)
      return(a)
    },
    function(v, a) identical(attr(v, "n_na_subgroup"), 5L)
  )
  # The intervention arm of the first level has no event.
  irr(
    "stratum_no_events",
    "ok",
    function(a) {
      d <- a$self$data
      idx <- which(
        d[[irr_sg(a)]] == irr_levels(a)[1L] & d[[irr_tv(a)]] %in% TRUE
      )
      ev <- d[["event"]]
      ev[idx] <- ev[idx] * 0L
      data.table::set(d, j = "event", value = ev)
      return(a)
    },
    function(v, a) {
      is.na(v$IRR[2L]) && isTRUE(v$warn[2L]) &&
        identical(v$events_intervention[2L], 0) && !is.na(v$IRR[1L])
    }
  )
  # A stratum with one arm only.
  irr(
    "stratum_one_arm",
    "ok",
    function(a) {
      d <- a$self$data
      keep <- !(d[[irr_sg(a)]] %in% irr_levels(a)[1L] &
        d[[irr_tv(a)]] %in% TRUE)
      a$self$data <- d[keep]
      return(a)
    },
    function(v, a) is.na(v$IRR[2L]) && !is.na(v$IRR[3L])
  )
  irr(
    "fit_fails",
    "ok",
    identity,
    function(v, a) {
      all(is.na(v$IRR)) && all(is.na(v$events_intervention)) &&
        all(is.na(v$model_formula))
    },
    rec = list(mocks = list(`swereg::.tte_fit_irr` = function(...) {
      stop("cc36 fixture: the fit fails")
    }))
  )
  irr(
    "fit_names_no_formula",
    "ok",
    identity,
    function(v, a) all(is.na(v$model_formula)) && all(v$IRR == 2),
    rec = list(mocks = list(`swereg::.tte_fit_irr` = function(...) {
      return(data.table::data.table(
        IRR = 2,
        IRR_lower = 1,
        IRR_upper = 3,
        IRR_pvalue = 0.5,
        warn = FALSE,
        events_intervention = 1,
        events_comparator = 1
      ))
    }))
  )
  irr(
    "emtest_fails",
    "ok",
    identity,
    function(v, a) is.na(attr(v, "em_pvalue")) && is.na(attr(v, "ratio_of_irrs")),
    rec = list(mocks = list(
      `swereg::.tte_est_effect_modification_test` = function(...) {
        stop("cc36 fixture: the test fails")
      }
    ))
  )
  irr("conf_level", "ok", function(a) {
    a$conf_level <- 0.8
    return(a)
  }, function(v, a) identical(v$level[1L], "all"))

  # ---- The synthetic inputs of $s3_feasibility() ---------------------------
  # The template: a recorded call that returned, with no swereg mock, with
  # saved directories, and with a column of subgroup variables in the ETT
  # table. A fixture reads it again and changes one input. The replay has the
  # process id and the time of the template.
  s3f_f <- template("s3f", function(r, z) {
    z$ok &&
      !any(startsWith(names(r$extra$mocks), "swereg::")) &&
      length(r$extra$disk$tops) > 0L &&
      "subgroup_vars" %in% names(r$extra$self$ett)
  })
  s3f_done <- function(x) {
    return(isTRUE(x$extra$value_is_plan) && printed(x, "feasibility: wrote "))
  }
  s3f_records <- function(x) x$it$value$feasibility$records
  r6_syn("s3f", s3f_f, "template", "ok", identity, function(x, r) {
    s3f_done(x) && length(s3f_records(x)) > 0L
  })
  r6_syn(
    "no_subgroup_column",
    f = s3f_f,
    kind = "s3f",
    expect = "ok",
    edit = function(r) {
      ett <- data.table::copy(r$extra$self$ett)
      data.table::set(ett, j = "subgroup_vars", value = NULL)
      r$extra$self$ett <- ett
      return(r)
    },
    check = function(x, r) {
      s3f_done(x) &&
        all(vapply(s3f_records(x), function(rec) is.null(rec$pp$subgroups), TRUE))
    }
  )
  # A worker returns no decision.
  r6_syn(
    "worker_no_decision",
    f = s3f_f,
    kind = "s3f",
    expect = "error",
    edit = function(r) {
      real <- ns$.batch_run
      r$extra$mocks[["swereg::.batch_run"]] <- function(target, ...,
                                                         collect = TRUE) {
        out <- real(target, ..., collect = collect)
        if (length(out) > 0L && is.list(out[[1L]]) &&
          "withheld" %in% names(out[[1L]])) {
          out[[1L]] <- list(withheld = NA)
        }
        return(out)
      }
      return(r)
    },
    must = "has no decision of the minimum-events rule for the"
  )
  r6_syn(
    "n_workers_invalid",
    f = s3f_f,
    kind = "s3f",
    expect = "error",
    edit = function(r) {
      r$args$n_workers <- 0L
      return(r)
    },
    must = "s3_feasibility()"
  )

  # No ETT: s3f dispatches no worker and writes the workbook.
  r6_syn(
    "no_ett_rows",
    f = s3f_f,
    kind = "s3f",
    expect = "ok",
    edit = function(r) {
      r$extra$self$ett <- r$extra$self$ett[0L]
      return(r)
    },
    check = function(x, r) s3f_done(x) && length(s3f_records(x)) == 0L
  )

  # ---- The synthetic inputs of $recompute_baselines() ----------------------
  # The template: a recorded call that returned, with no swereg mock, with
  # an output directory as its argument, saved directories and stored
  # results. A fixture that needs a recompute sets `force`.
  rb_f <- template("rb", function(r, z) {
    z$ok &&
      !any(startsWith(names(r$extra$mocks), "swereg::")) &&
      is.character(r$args$output_dir) &&
      length(r$extra$disk$tops) > 0L &&
      length(r$extra$self$results_enrollment) > 0L
  })
  rb_eid <- function(r) names(r$extra$self$results_enrollment)[1L]
  rb_syn <- function(tag, expect, edit, check = NULL, must = NULL) {
    return(r6_syn("rb", rb_f, tag, expect, edit, check, must))
  }
  forced <- function(edit = identity) {
    return(function(r) {
      r$args$force <- TRUE
      return(edit(r))
    })
  }
  rb_syn("template", "ok", identity, function(x, r) {
    isTRUE(x$extra$value_is_plan) && printed(x, "Baseline panels: recomputed ")
  })
  rb_syn(
    "output_dir_of_plan",
    "ok",
    function(r) {
      r$extra$self$output_dir <- r$args$output_dir
      r$args$output_dir <- NULL
      return(r)
    },
    function(x, r) isTRUE(x$extra$value_is_plan)
  )
  rb_syn(
    "output_dir_unset",
    "error",
    function(r) {
      r$extra$self$output_dir <- NULL
      r$args$output_dir <- NULL
      return(r)
    },
    must = "output_dir is not set. Pass it as an argument."
  )
  rb_syn(
    "no_results",
    "error",
    function(r) {
      r$extra$self$results_enrollment <- list()
      return(r)
    },
    must = "No enrollment results to refresh."
  )
  rb_syn(
    "results_null",
    "error",
    function(r) {
      r$extra$self$results_enrollment <- NULL
      return(r)
    },
    must = "No enrollment results to refresh."
  )
  # Every stored result is current, so the call skips each one.
  rb_syn(
    "forced",
    "ok",
    forced(),
    function(x, r) printed(x, "Baseline panels: recomputed ")
  )
  rb_syn(
    "enrollment_not_reported",
    "ok",
    forced(function(r) {
      r$args$enrollment_ids <- "cc36_none"
      return(r)
    }),
    function(x, r) printed(x, "Baseline panels: recomputed 0, skipped 0")
  )
  rb_syn(
    "no_analysis_files",
    "ok",
    forced(function(r) {
      r$args$output_dir <- file.path(r$extra$disk$tops[1L], "cc36_empty")
      return(r)
    }),
    function(x, r) {
      printed(x, "No analysis files found on disk for enrollment") &&
        printed(x, "Baseline panels: recomputed 0")
    }
  )
  # The worker returns no s2 stamp, and there is no stored result to carry
  # one forward.
  rb_syn(
    "no_s2_stamp",
    "ok",
    forced(function(r) {
      p <- r$extra$self
      eid <- rb_eid(r)
      keep <- setdiff(names(p$results_enrollment), eid)
      p$results_enrollment <- c(
        p$results_enrollment[keep],
        list(cc36_other = p$results_enrollment[[eid]])
      )
      r$args$enrollment_ids <- eid
      real <- ns$.s3_enrollment_worker
      r$extra$mocks[["swereg::.s3_enrollment_worker"]] <- function(...) {
        out <- real(...)
        out[["swereg_version_s2"]] <- NULL
        return(out)
      }
      return(r)
    }),
    function(x, r) {
      res <- x$it$value$results_enrollment[[r$args$enrollment_ids]]
      is.null(res[["swereg_version_s2"]]) && !is.null(res[["swereg_version_s3"]])
    }
  )
  # The enrollment has no stored result, so nothing is carried forward.
  rb_syn(
    "no_stored_result",
    "ok",
    forced(function(r) {
      p <- r$extra$self
      eid <- rb_eid(r)
      keep <- setdiff(names(p$results_enrollment), eid)
      p$results_enrollment <- c(
        p$results_enrollment[keep],
        list(cc36_other = p$results_enrollment[[eid]])
      )
      r$args$enrollment_ids <- eid
      return(r)
    }),
    function(x, r) printed(x, "Baseline panels: recomputed 1, skipped 0")
  )

  # ---- Formals ---------------------------------------------------------------
  fm <- function(f) {
    return(lapply(formals(f), deparse))
  }
  save_item(
    "formals",
    c(
      lapply(fns, fm),
      lapply(methods, function(m) fm(ns$TTEPlan$public_methods[[m]]))
    )
  )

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
tmp <- tempfile("cc36_golden_r4_")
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
    # The directories that a call of an R6 method reads or writes, as the
    # header of this script lists them. The probe copies a directory below
    # the temporary directory of the process, with every file and directory
    # under it and their modification times. The process deletes its
    # temporary directory when it ends, so a replay makes these again. A
    # directory elsewhere is listed in `external` and not copied.
    .cc36_disk <- function(self, a, store) {
      g <- function(expr) tryCatch(expr, error = function(e) NULL)
      st <- g(self$registrystudy)
      out <- g(self$output_dir)
      cands <- c(
        if (is.character(a$output_dir)) a$output_dir,
        g(self$dir_tteplan_cp$candidates),
        g(self$dir_results_cp$candidates),
        if (is.character(out)) out,
        g(dirname(self$skeleton_files))
      )
      # A study that is a list holds its directories as plain paths. The
      # directories of an R6 study are active bindings, and reading one MAY
      # create a directory, so the probe reads the candidates only.
      if (is.list(st)) {
        cands <- c(cands, unlist(st[grepl("^data_.*_dir$", names(st))]))
      }
      if (is.environment(st)) {
        for (f in c(
          "data_rawbatch_cp",
          "data_skeleton_cp",
          "data_meta_cp",
          "data_raw_cp",
          "data_summaries_cp"
        )) {
          cands <- c(cands, g(st[[f]]$candidates))
        }
      }
      cands <- path.expand(as.character(cands))
      rel <- !startsWith(cands, "/")
      cands[rel] <- file.path(getwd(), cands[rel])
      cands <- unique(normalizePath(cands, mustWork = FALSE))
      # A test MAY run a method in a subprocess on the directories of the test
      # process. So the probe copies what is below the temporary directory
      # of any R process, an Rtmp* directory beside its own.
      in_tmp <- function(p) {
        tmp <- paste0(dirname(normalizePath(tempdir())), "/")
        rest <- substring(p, nchar(tmp) + 1L)
        return(startsWith(p, tmp) & grepl("^Rtmp[^/]+/.", rest))
      }
      # A path inside the recording directory, such as one in the probe
      # copy, stays valid while the drivers run. So it is not copied, also
      # when the recording directory is itself below a temporary directory.
      inside <- in_tmp(cands) & !startsWith(cands, paste0(REC_DIR, "/"))
      ex <- sort(cands[inside & dir.exists(cands)])
      tops <- ex[vapply(ex, function(x) {
        other <- setdiff(ex, x)
        return(length(other) == 0L || !any(startsWith(x, paste0(other, "/"))))
      }, TRUE)]
      stored <- character()
      entries <- character()
      for (k in seq_along(tops)) {
        d <- file.path(store, k)
        dir.create(d, recursive = TRUE)
        ok <- file.copy(tops[k], d, recursive = TRUE, copy.date = TRUE)
        if (!ok) {
          stop("cc36 probe: cannot copy ", tops[k])
        }
        stored <- c(stored, file.path(basename(store), k, basename(tops[k])))
        entries <- c(entries, tops[k], list.files(
          tops[k],
          all.files = TRUE,
          recursive = TRUE,
          include.dirs = TRUE,
          full.names = TRUE,
          no.. = TRUE
        ))
      }
      mtime <- file.mtime(entries)
      names(mtime) <- entries
      # A candidate path that does not exist resolves to its parent, so the
      # replay makes the nearest existing directory above it, empty.
      parents <- character()
      for (p in cands[inside & !dir.exists(cands)]) {
        up <- dirname(p)
        while (!dir.exists(up)) {
          up <- dirname(up)
        }
        if (in_tmp(up)) {
          parents <- c(parents, up)
        }
      }
      return(list(
        cands = cands[inside],
        external = cands[!inside],
        tops = tops,
        stored = stored,
        mtime = mtime,
        parents = unique(parents)
      ))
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
        mocks = .cc36_mocks(),
        time = Sys.time(),
        cwd = getwd()
      )
      if (kind %in% c("s3f", "rb")) {
        extra$self <- get("self", envir = env)
        extra$disk <- .cc36_disk(extra$self, a, paste0(id, "_disk"))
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
      # The value of an R6 method is the plan. The plan carries times and
      # run ids made after the pin of the clock, so it is not kept.
      keep <- ok && !kind %in% c("s3f", "rb")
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
  fm_text <- function(k) {
    return(paste(deparse(targets[[k]]$formals), collapse = ""))
  }
  # The probe of s3f records the frame of the method, which calls
  # .validate_n_workers() with this `what`.
  probe(
    targets$s3f$file,
    targets$s3f$header,
    sprintf(
      paste0(
        "if (identical(what, '%s') && ",
        "inherits(get0('self', envir = parent.frame()), 'TTEPlan')) ",
        ".cc36_rec('s3f', %s, parent.frame())"
      ),
      targets$s3f$what,
      fm_text("s3f")
    )
  )
  for (k in setdiff(kinds_all, "s3f")) {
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
  expected_skipped
)
if (!reuse && !is.null(keep_dir)) {
  invisible(file.create(file.path(rec_dir, "complete")))
}

# The two drivers run one after the other. A recorded call of s3f or rb
# reads and writes its directories at the paths of the tests. Two drivers at the same
# time would share those paths. Each driver loads a copy of its tree at the
# one path `tree_dir`, and replays in the one directory `replay_dir`. An R6
# object that a worker writes holds the source references of its methods.
# A source reference holds the path and the modification time of its file.
# A printed size of a work directory depends on both. So each file of the
# copy gets one fixed time.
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
