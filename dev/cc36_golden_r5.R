# Usage: Rscript dev/cc36_golden_r5.R [<current tree> [<recording dir>]]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 5 of swereg #36 plan 3 splits five expressions into helpers:
#   - .any_prior_in_spans() (kind "aps")
#   - the private method TTEEnrollment$.truncate_weights() (kind "tw")
#   - .s3_apply_horizon_rule() (kind "ahr")
#   - tteplan_from_spec_and_registrystudy() (kind "fs")
#   - .tte_assert_subgroup_records_present() (kind "asr")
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
#     namespace, because a test mock is such a function. The probe of aps
#     does not save these. .any_prior_in_spans() calls base functions only,
#     so no mock of a package namespace can reach it. The baseline driver
#     stops unless codetools::findGlobals() of its body names base
#     functions only. The suite calls it once per person and group, so the
#     mocks would add about 126 kB to each saved call.
#   - for fs, a copy of the directories of the call.
# The directories of a call of fs are:
#   - the three candidate directories of the arguments,
#   - for a study that is a list, the directories of its skeleton files and
#     its data_*_dir paths,
#   - for an R6 study, the candidates of its five data_*_cp fields.
# The probe copies each one below the temporary directory of an R process,
# an Rtmp* directory beside its own. It does not copy one inside the
# recording directory. The copy holds every file and directory under it,
# with its modification time. For each one that does not exist, the probe
# saves the nearest directory above it that exists.
# At the end of the call the probe saves whether the call returned or
# stopped. For aps, tw, ahr and asr it also saves the value, and the
# arguments that the call can change by reference. A closure is such an
# argument, because it changes its own environment.
#
# The value of fs is a TTEPlan. TTEPlan$new() sets its created_at from the
# clock after the probe saved the clock. So the probe does not save the
# value, and the comparison with the tests reads the outcome only.
#
# The private method tw. The replay calls the function of the generator,
# TTEEnrollment$private_methods$.truncate_weights, with the package namespace
# as its environment. Both drivers stop unless its body names none of self,
# private and super, so the call does not need an object.
#
# The left-out test file. As in phases 2 to 4, the recorder does not run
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
# reach the workers. It stops if no worker process called aps or tw. It stops
# if the number of saved calls of a process differs from its log lines, or
# if a saved call has no end record. The measured result is in the lines
# BATCH_TARGETS, WORKER_CALLS and RECORDED_CALLS.
#
# The replay. Both drivers replay every saved call, one item per call. The
# drivers run one after the other, because a replay of fs uses the paths of
# the tests. Each driver loads a copy of its tree at one path, and every file
# of the copy has one fixed modification time. Before a call the driver:
#   1. sets the saved seed, options and environment variables,
#   2. puts back each saved mock whose name the driver holds as a plain
#      namespace function,
#   3. makes Sys.getpid() return the id of the process that made the call,
#      and Sys.time() return the saved time,
#   4. for fs, makes each saved directory again at its own path, with its
#      files and their modification times, and the saved nearest
#      directories. A directory that exists already stops the driver.
# The driver binds each method of a saved R6 object again from its tree, so
# a replay runs the code of the tree. After the call the driver puts the
# state back, and deletes the directories that it made and the directories
# that the call made.
#
# A replay MUST give the outcome that the call had in the tests. In the
# baseline driver, a replay of aps, tw, ahr or asr MUST also give the value
# of the test call, and its arguments after the call. That comparison has no
# mask.
#
# The synthetic inputs. At least one fixture per branch of each target. Each
# fixture is registered with the outcome it MUST have, "ok" or "error". An
# "ok" fixture checks the value of its branch. An "error" fixture names its
# message. A fixture of ahr, fs or asr reads a recorded call again and
# changes one input. A fixture of aps or tw runs with Sys.time() fixed at
# 2026-01-01 00:00:00 UTC.
#
# The recorded content of each call:
#   - the value with every attribute, and its visibility,
#   - every printed line, and the class and text of every condition,
#   - each argument that is an environment, a data.table or a closure, after
#     the call,
#   - for fs, every file and directory under its directories. A qs2 file is
#     recorded by its value, and any other file by its bytes.
# The formals of the five targets are items too.
#
# Pinned values. Both drivers pin the clock and the process id, so no item
# needs a mask.
#
# Dropped content. As rule 4 of the contract requires, the driver drops the
# .internal.selfref pointer of a data.table. It records an environment by its
# bindings, and a function by its text. A closure argument is recorded by the
# bindings of its environment. An R6 object is an environment. Its methods,
# its active bindings and its .__enclos_env__ binding are not recorded. The
# private fields of an R6 object are recorded through its .__enclos_env__.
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
# The probe copy edits the estimator file R/r6_tteenrollment_weighting.R. As
# in phases 2 to 4, the recorder leaves this test out, because an edit of an
# estimator file changes the estimator hash.
left_out <- "test-validation-evidence-version.R"

# The five targets: the kind of a call, the file and the header line of the
# probe, and the formals that the probe records. The probe goes after the
# first line from the header on that ends with "{".
targets <- list(
  aps = list(
    file = "any_events_prior_to.R",
    header = paste0(
      ".any_prior_in_spans <- function(x, window_excluding_wk0, first, ",
      "last) {"
    ),
    formals = c("x", "window_excluding_wk0", "first", "last")
  ),
  tw = list(
    file = "r6_tteenrollment_weighting.R",
    header = "  \".truncate_weights\",",
    formals = c("data", "weight_cols", "lower", "upper", "suffix")
  ),
  ahr = list(
    file = "tte_horizon_rule.R",
    header = ".s3_apply_horizon_rule <- function(results_ett, ett_ids, ett = NULL) {",
    formals = c("results_ett", "ett_ids", "ett")
  ),
  fs = list(
    file = "tteplan_from_spec.R",
    header = "tteplan_from_spec_and_registrystudy <- function(",
    formals = c(
      "study", "candidate_dir_spec", "candidate_dir_tteplan",
      "candidate_dir_results", "spec_version", "project_id",
      "n_skeleton_files", "check_skeletons"
    )
  ),
  asr = list(
    file = "tteplan_result_accessors.R",
    header = ".tte_assert_subgroup_records_present <- function(plan, where) {",
    formals = c("plan", "where")
  )
)
kinds_all <- names(targets)
# The kinds that a worker process MUST call in the recording.
worker_kinds <- c("aps", "tw")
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
  kinds_all <- c("aps", "tw", "ahr", "fs", "asr")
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
  # .any_prior_in_spans() and $.truncate_weights() run inside the s1 batch
  # workers. A recording without a worker call of each did not record what
  # the brief requires.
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
  gen_tw <- ns$TTEEnrollment$private_methods$.truncate_weights
  # The replay of tw calls the function of the generator without an object.
  # That is the call of the tests only when the body reads no object.
  if (any(c("self", "private", "super") %in% all.names(body(gen_tw)))) {
    stop("the body of .truncate_weights() reads self, private or super")
  }
  # The probe of aps saves no mocks. That is safe only when the body calls
  # base functions only.
  if (tree == "base") {
    g <- codetools::findGlobals(ns$.any_prior_in_spans)
    g <- g[!vapply(g, exists, TRUE, envir = baseenv(), inherits = FALSE)]
    if (length(g)) {
      stop(".any_prior_in_spans() names a non-base function: ", g[1L])
    }
  }
  fns <- list(
    aps = ns$.any_prior_in_spans,
    tw = gen_tw,
    ahr = ns$.s3_apply_horizon_rule,
    fs = ns$tteplan_from_spec_and_registrystudy,
    asr = ns$.tte_assert_subgroup_records_present
  )
  # The kinds whose replay makes the directories of the call again.
  disk_kinds <- "fs"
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

  # ---- One call of fs --------------------------------------------------------
  # `r` is a saved call: the arguments, and the state of the call. `prepare`
  # MAY change the arguments after the directories exist again. Returns the
  # replay and the content of the item.
  call_disk <- function(kind, r, pid = NULL, prepare = NULL) {
    rec <- r$extra
    a <- realloc(r$args)
    for (v in a) {
      rebind(v)
    }
    made <- restore_trees(rec$disk)
    # The directories that the call MAY create. Each one that does not exist
    # now is deleted after the call.
    created <- unlist(lapply(rec$disk$cands, missing_top))
    wd <- if (!is.null(rec$cwd) && dir.exists(rec$cwd)) rec$cwd else replay_dir
    old_wd <- setwd(wd)
    if (!is.null(prepare)) {
      a <- prepare(a)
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
    setwd(old_wd)
    extra <- list(
      value = r6_fields(it$value),
      refs = lapply(ref_args(a), ref_content),
      files = tree_state(tops_of(rec$disk$cands))
    )
    unlink(unique(c(made, created)), recursive = TRUE)
    return(list(it = it, extra = extra))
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
    if (r$kind %in% disk_kinds) {
      x <- call_disk(r$kind, r, pid)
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
  # A fixture that reads a recorded call again and changes one input. `edit`
  # changes the saved call. `prepare` changes the arguments of fs after the
  # directories exist again. `check` reads the replay and the saved call.
  rec_syn <- function(kind, f, tag, expect, edit, check = NULL, must = NULL,
                      prepare = NULL) {
    tag <- paste0(kind, "_syn_", tag)
    r <- edit(fresh(f))
    pid <- as.integer(sub("_.*$", "", f))
    x <- if (kind %in% disk_kinds) {
      call_disk(kind, r, pid, prepare)
    } else {
      call_plain(kind, r$args, r$extra, pid)
    }
    put(tag, expect, x$it, x$extra, must)
    if (expect == "error" && is.null(must)) {
      stop("fixture ", tag, " names no message")
    }
    if (expect == "ok" && !shows(check, x, r)) {
      reach_fail(tag, "the replay does not show the branch")
    }
    return(invisible(NULL))
  }

  # ---- The synthetic inputs of .any_prior_in_spans() ----------------------
  aps <- function(tag, expect, x, w, wk = seq_along(x), check = NULL,
                  must = NULL) {
    syn(
      "aps",
      tag,
      expect,
      list(x = x, window_excluding_wk0 = w, first = wk, last = wk),
      check,
      must
    )
  }
  ev <- c(FALSE, TRUE, FALSE, FALSE, FALSE, FALSE)
  is_out <- function(want) {
    return(function(v, a) identical(v, want))
  }
  aps("window_2", "ok", ev, 2, check = is_out(
    c(FALSE, FALSE, TRUE, TRUE, FALSE, FALSE)
  ))
  aps("window_2_integer", "ok", ev, 2L, check = is_out(
    c(FALSE, FALSE, TRUE, TRUE, FALSE, FALSE)
  ))
  aps("window_0", "ok", ev, 0, check = is_out(rep(FALSE, 6L)))
  aps("lifetime_99999", "ok", ev, 99999, check = is_out(
    c(FALSE, FALSE, TRUE, TRUE, TRUE, TRUE)
  ))
  aps("lifetime_inf", "ok", ev, Inf, check = is_out(
    c(FALSE, FALSE, TRUE, TRUE, TRUE, TRUE)
  ))
  aps("empty", "ok", logical(0), 2, check = is_out(logical(0)))
  aps(
    "na_in_window",
    "ok",
    c(NA, FALSE, FALSE, TRUE, FALSE, FALSE),
    1,
    check = function(v, a) is.na(v[2L]) && identical(v[5L], TRUE)
  )
  aps("numeric_x", "ok", as.numeric(ev), 2, check = is_out(
    c(FALSE, FALSE, TRUE, TRUE, FALSE, FALSE)
  ))
  aps("week_gaps", "ok", ev, 2, wk = c(1L, 2L, 5L, 6L, 7L, 9L), check = is_out(
    rep(FALSE, 6L)
  ))
  window_msg <- "window_excluding_wk0 MUST be one whole number of weeks"
  bad_windows <- list(
    text = "2", two = c(1, 2), na = NA_real_, nan = NaN, negative = -1,
    fraction = 1.5, null = NULL, logical = TRUE, minus_inf = -Inf
  )
  for (nm in names(bad_windows)) {
    aps(
      paste0("window_", nm),
      "error",
      ev,
      bad_windows[[nm]],
      must = window_msg
    )
  }
  aps("empty_bad_window", "error", logical(0), -1, must = window_msg)

  # ---- The synthetic inputs of $.truncate_weights() -----------------------
  tw_dt <- function() {
    return(data.table::data.table(
      w1 = c(0.1, 1, 2, 3, 50),
      w2 = c(5, 1, 1, 1, NA),
      z = 1:5
    ))
  }
  tw <- function(tag, expect, a, check = NULL, must = NULL) {
    syn("tw", tag, expect, a, check, must)
  }
  tw("one_column", "ok", list(data = tw_dt(), weight_cols = "w1"),
    function(v, a) {
      "w1_trunc" %in% names(v) && max(v$w1_trunc) < 50 &&
        min(v$w1_trunc) > 0.1
    })
  tw(
    "two_columns_suffix",
    "ok",
    list(
      data = tw_dt(), weight_cols = c("w1", "w2"), lower = 0.2,
      upper = 0.8, suffix = "_t"
    ),
    function(v, a) all(c("w1_t", "w2_t") %in% names(v)) && is.na(v$w2_t[5L])
  )
  tw(
    "bounds_0_1",
    "ok",
    list(data = tw_dt(), weight_cols = "w1", lower = 0, upper = 1),
    function(v, a) identical(v$w1_trunc, v$w1)
  )
  tw(
    "not_a_data_table",
    "error",
    list(data = data.frame(w1 = 1), weight_cols = "w1"),
    must = "data must be a data.table"
  )
  cols_msg <- "weight_cols must be a non-empty character vector"
  tw("columns_numeric", "error", list(data = tw_dt(), weight_cols = 1),
    must = cols_msg)
  tw(
    "columns_empty",
    "error",
    list(data = tw_dt(), weight_cols = character(0)),
    must = cols_msg
  )
  tw(
    "columns_absent",
    "error",
    list(data = tw_dt(), weight_cols = c("w1", "zz", "yy")),
    must = "Columns not found in data: zz, yy"
  )
  bounds_msg <- "lower and upper must be numeric with 0 <= lower < upper <= 1"
  bad_bounds <- list(
    lower_text = list(lower = "0.1"),
    upper_text = list(upper = "0.9"),
    lower_negative = list(lower = -0.1),
    upper_above_one = list(upper = 1.1),
    lower_equals_upper = list(lower = 0.5, upper = 0.5),
    lower_above_upper = list(lower = 0.9, upper = 0.1)
  )
  for (nm in names(bad_bounds)) {
    tw(
      nm,
      "error",
      c(list(data = tw_dt(), weight_cols = "w1"), bad_bounds[[nm]]),
      must = bounds_msg
    )
  }
  tw(
    "lower_na",
    "error",
    list(data = tw_dt(), weight_cols = "w1", lower = NA_real_),
    must = "missing value where TRUE/FALSE needed"
  )
  tw(
    "lower_two_values",
    "error",
    list(data = tw_dt(), weight_cols = "w1", lower = c(0.1, 0.2)),
    must = "'length = 2' in coercion to 'logical(1)'"
  )

  # ---- The synthetic inputs of .s3_apply_horizon_rule() -------------------
  # The template: a recorded call that returned, whose first ETT has a
  # per-protocol record that the rule does not withhold.
  first_eid <- function(r) {
    return(r$args$ett_ids[[1L]])
  }
  f_ahr <- template("ahr", function(r, z) {
    eid <- first_eid(r)
    return(
      z$ok && is.null(ns$.tte_horizon_sources(r$args$ett)[[eid]]) &&
        isFALSE(r$args$results_ett[[eid]]$horizon_pp$withheld)
    )
  })
  ahr_edit <- function(fun) {
    return(function(r) {
      eid <- first_eid(r)
      r$args$results_ett[[eid]] <- fun(r$args$results_ett[[eid]])
      return(r)
    })
  }
  rule_msg <- "has no decision of the minimum-events rule for the "
  rec_syn(
    "ahr", f_ahr, "itt_absent", "error",
    ahr_edit(function(res) {
      res$horizon_itt <- NULL
      return(res)
    }),
    must = paste0(rule_msg, "intention-to-treat estimand")
  )
  rec_syn(
    "ahr", f_ahr, "pp_not_list", "error",
    ahr_edit(function(res) {
      res$horizon_pp <- "cc36"
      return(res)
    }),
    must = paste0(rule_msg, "per-protocol estimand")
  )
  rec_syn(
    "ahr", f_ahr, "withheld_na", "error",
    ahr_edit(function(res) {
      res$horizon_pp$withheld <- NA
      return(res)
    }),
    must = paste0(rule_msg, "per-protocol estimand")
  )
  rec_syn(
    "ahr", f_ahr, "withheld_text", "error",
    ahr_edit(function(res) {
      res$horizon_pp$withheld <- "no"
      return(res)
    }),
    must = paste0(rule_msg, "per-protocol estimand")
  )
  # The rule withholds the per-protocol estimates, and the intention-to-treat
  # record follows that decision.
  rec_syn(
    "ahr", f_ahr, "pp_withheld", "ok",
    ahr_edit(function(res) {
      res$horizon_pp$withheld <- TRUE
      res$horizon_pp$exempt <- FALSE
      return(res)
    }),
    function(x, r) {
      eid <- first_eid(r)
      v <- x$it$value[[eid]]
      inp <- r$args$results_ett[[eid]]
      other <- setdiff(names(inp), c("horizon_pp", "horizon_itt"))
      return(
        isTRUE(v$horizon_itt$withheld) &&
          identical(v$horizon_itt$decided_by, "pp") &&
          !identical(v[other], inp[other])
      )
    }
  )
  rec_syn(
    "ahr", f_ahr, "pp_withheld_exempt", "ok",
    ahr_edit(function(res) {
      res$horizon_pp$withheld <- TRUE
      res$horizon_pp$exempt <- TRUE
      return(res)
    }),
    function(x, r) {
      eid <- first_eid(r)
      v <- x$it$value[[eid]]
      return(isTRUE(v$horizon_pp$withheld) && isTRUE(v$horizon_pp$exempt))
    }
  )
  rec_syn(
    "ahr", f_ahr, "ett_null", "ok",
    function(r) {
      r$args["ett"] <- list(NULL)
      return(r)
    },
    function(x, r) identical(names(x$it$value), names(r$args$results_ett))
  )
  rec_syn(
    "ahr", f_ahr, "no_ett_ids", "ok",
    function(r) {
      r$args$ett_ids <- character(0)
      return(r)
    },
    function(x, r) identical(clean(x$it$value), clean(r$args$results_ett))
  )
  # A part-year ETT takes the per-protocol decision of its source ETT. The
  # fixture adds to the grid a copy of the first ETT, with the id cc36_part
  # and a follow-up one week shorter. The first ETT is then its source. The
  # template is a recorded call whose first ETT has a follow-up of whole
  # years.
  f_whole <- template("ahr", function(r, z) {
    eid <- first_eid(r)
    ett <- r$args$ett
    fu <- as.numeric(ett$follow_up[as.character(ett$ett_id) == eid])
    return(
      z$ok && length(fu) == 1L && fu %% ns$.HORIZON_WINDOW_WEEKS == 0 &&
        is.character(ett$ett_id) &&
        isFALSE(r$args$results_ett[[eid]]$horizon_pp$withheld)
    )
  })
  add_part <- function(r) {
    eid <- first_eid(r)
    ett <- r$args$ett
    row <- ett[as.character(ett$ett_id) == eid]
    fu <- row$follow_up
    data.table::set(row, j = "ett_id", value = "cc36_part")
    data.table::set(
      row,
      j = "follow_up",
      value = fu - if (is.integer(fu)) 1L else 1
    )
    r$args$ett <- rbind(ett, row)
    r$args$results_ett[["cc36_part"]] <- r$args$results_ett[[eid]]
    r$args$ett_ids <- c(r$args$ett_ids, "cc36_part")
    return(r)
  }
  rec_syn(
    "ahr", f_whole, "part_year", "ok", add_part,
    function(x, r) {
      rec <- x$it$value[["cc36_part"]]$horizon_pp
      return(identical(rec$decided_by_ett, first_eid(r)))
    }
  )
  rec_syn(
    "ahr", f_whole, "part_year_source_absent", "error",
    function(r) {
      eid <- first_eid(r)
      r <- add_part(r)
      r$args$ett_ids <- "cc36_part"
      r$args$results_ett[[eid]]$horizon_pp <- NULL
      return(r)
    },
    must = "which is not a whole number of years"
  )

  # ---- The synthetic inputs of tteplan_from_spec_and_registrystudy() ------
  # The template: a recorded call that returned, with a study that is a list
  # and whose first skeleton file is a saved file.
  skf_of <- function(r) {
    return(r$args$study$skeleton_files)
  }
  f_fs <- template("fs", function(r, z) {
    st <- r$args$study
    skf <- skf_of(r)
    return(
      z$ok && is.list(st) && is.character(skf) &&
        skf[1L] %in% names(r$extra$disk$mtime)
    )
  })
  fs_study <- function(fun) {
    return(function(r) {
      r$args$study <- fun(r$args$study)
      return(r)
    })
  }
  fs_field <- function(field, value) {
    # A TTEPlan has a `[[` method, so the field is read with .subset2().
    return(function(x, r) identical(.subset2(x$it$value, field), value))
  }
  study_msg <- "`study` must provide a `$skeleton_files` accessor"
  rec_syn("fs", f_fs, "study_null", "error", function(r) {
    r$args["study"] <- list(NULL)
    return(r)
  }, must = study_msg)
  rec_syn("fs", f_fs, "no_skeleton_files", "error", fs_study(function(st) {
    st$skeleton_files <- NULL
    return(st)
  }), must = study_msg)
  rec_syn("fs", f_fs, "spec_version_null", "error", function(r) {
    r$args$spec_version <- NULL
    return(r)
  }, must = "`spec_version` must be supplied")
  rec_syn("fs", f_fs, "spec_absent", "error", function(r) {
    r$args$spec_version <- "v999"
    return(r)
  }, must = "Spec YAML not found: ")
  # A mock of the spec reader gives the YAML another version.
  rec_syn("fs", f_fs, "version_mismatch", "error", function(r) {
    real <- ns$tteplan_read_spec
    r$extra$mocks[["swereg::tteplan_read_spec"]] <- function(spec_path) {
      s <- real(spec_path)
      s$study$implementation$version <- "v998"
      return(s)
    }
    return(r)
  }, must = "has implementation.version = 'v998'")
  rec_syn("fs", f_fs, "version_null", "error", function(r) {
    real <- ns$tteplan_read_spec
    r$extra$mocks[["swereg::tteplan_read_spec"]] <- function(spec_path) {
      s <- real(spec_path)
      s$study$implementation$version <- NULL
      return(s)
    }
    return(r)
  }, must = "has implementation.version = 'NULL'")
  rec_syn("fs", f_fs, "project_id", "ok", function(r) {
    r$args$project_id <- "cc36_project"
    return(r)
  }, fs_field("project_prefix", "cc36_project"))
  rec_syn("fs", f_fs, "n_skeleton_files", "ok", function(r) {
    r$args$n_skeleton_files <- 1
    return(r)
  }, function(x, r) {
    v <- x$it$value
    return(
      identical(v$n_skeleton_files_limit, 1L) &&
        identical(v$skeleton_files, skf_of(r)[1L])
    )
  })
  rec_syn(
    "fs", f_fs, "first_skeleton_absent", "ok", identity,
    function(x, r) is.null(x$it$value$skeleton_created_at),
    must = "prevalent-user check skipped: no skeleton loaded",
    prepare = function(a) {
      a$study$skeleton_files <- file.path(
        dirname(a$study$skeleton_files[1L]),
        "cc36_absent.qs2"
      )
      return(a)
    }
  )
  # A first skeleton file named skeleton_<n>.qs2 is read with
  # study$load_skeleton(<n>). The fixture copies the first file to
  # skeleton_7.qs2, and the study gets a load_skeleton() that returns NULL
  # or a list with a fixed created_at for batch 7.
  numbered <- function(loader) {
    return(function(a) {
      f <- a$study$skeleton_files[1L]
      to <- file.path(dirname(f), "skeleton_7.qs2")
      stopifnot(file.copy(f, to))
      a$study$skeleton_files <- c(to, a$study$skeleton_files[-1L])
      a$study$load_skeleton <- loader(ns$qs2_read(f))
      return(a)
    })
  }
  rec_syn(
    "fs", f_fs, "load_skeleton_null", "error", identity,
    must = "Skeleton file not found: ",
    prepare = numbered(function(obj) {
      return(function(...) NULL)
    })
  )
  rec_syn(
    "fs", f_fs, "load_skeleton", "ok", identity,
    fs_field("skeleton_created_at", as.POSIXct("2025-07-01", tz = "UTC")),
    prepare = numbered(function(obj) {
      return(function(batch_number) {
        if (!identical(batch_number, 7L)) {
          return(NULL)
        }
        return(list(
          data = obj,
          created_at = as.POSIXct("2025-07-01", tz = "UTC")
        ))
      })
    })
  )
  # A first skeleton file with another name is read with qs2_read(). One
  # file holds a copy of the saved file, one a bare data.table with a
  # created_at attribute, and one a Skeleton with a fixed created_at.
  odd_file <- function(form) {
    return(function(a) {
      f <- a$study$skeleton_files[1L]
      to <- file.path(dirname(f), "cc36_first.qs2")
      obj <- ns$qs2_read(f)
      dt <- if (inherits(obj, "Skeleton")) obj$data else obj
      if (form == "bare") {
        obj <- data.table::copy(dt)
        attr(obj, "created_at") <- as.POSIXct("2025-06-01", tz = "UTC")
      }
      if (form == "skeleton") {
        obj <- ns$Skeleton$new(data.table::copy(dt), 1L)
        obj$created_at <- as.POSIXct("2025-08-01", tz = "UTC")
      }
      qs2::qs_save(obj, to)
      a$study$skeleton_files <- c(to, a$study$skeleton_files[-1L])
      return(a)
    })
  }
  rec_syn(
    "fs", f_fs, "odd_name", "ok", identity,
    function(x, r) {
      identical(basename(x$it$value$skeleton_files[1L]), "cc36_first.qs2")
    },
    prepare = odd_file("copy")
  )
  rec_syn(
    "fs", f_fs, "odd_name_bare", "ok", identity,
    fs_field("skeleton_created_at", as.POSIXct("2025-06-01", tz = "UTC")),
    prepare = odd_file("bare")
  )
  rec_syn(
    "fs", f_fs, "odd_name_skeleton", "ok", identity,
    fs_field("skeleton_created_at", as.POSIXct("2025-08-01", tz = "UTC")),
    prepare = odd_file("skeleton")
  )
  rec_syn(
    "fs", f_fs, "skeleton_files_partly_absent", "ok", identity,
    function(x, r) length(x$it$value$skeleton_files) == length(skf_of(r)) + 1L,
    prepare = function(a) {
      f <- a$study$skeleton_files
      a$study$skeleton_files <- c(f, file.path(dirname(f[1L]), "cc36_absent.qs2"))
      return(a)
    }
  )
  rec_syn("fs", f_fs, "study_counts", "ok", fs_study(function(st) {
    st$expected_skeleton_file_count <- 3L
    st$summary_table <- function() data.table::data.table(code = "cc36")
    st$batch_id_list <- NULL
    st$matched_set_roster <- NULL
    st$n_ids <- 7L
    return(st)
  }), function(x, r) {
    v <- x$it$value
    return(
      identical(v$expected_skeleton_file_count, 3L) &&
        identical(v$code_registry$code, "cc36") &&
        identical(v$expected_n_ids, 7L)
    )
  })
  rec_syn("fs", f_fs, "study_persons", "ok", fs_study(function(st) {
    st$batch_id_list <- list(1:3, 4:6)
    st$matched_set_roster <- NULL
    st$n_ids <- 99L
    return(st)
  }), fs_field("expected_n_ids", 6L))

  # ---- The synthetic inputs of .tte_assert_subgroup_records_present() -----
  # The template: a recorded call that returned, whose plan holds a stored
  # result of an ETT with subgroup variables.
  sub_row <- function(p) {
    ett <- p$ett
    if (is.null(ett) || !"subgroup_vars" %in% names(ett)) {
      return(NA_integer_)
    }
    ok <- lengths(lapply(ett$subgroup_vars, unlist)) > 0L &
      as.character(ett$ett_id) %in% names(p$results_ett)
    return(which(ok)[1L])
  }
  f_asr <- template("asr", function(r, z) {
    return(z$ok && !is.na(sub_row(r$args$plan)))
  })
  plan_edit <- function(fun) {
    return(function(r) {
      p <- r$args$plan
      fun(p, sub_row(p))
      return(r)
    })
  }
  drop_slot <- function(p, i) {
    eid <- as.character(p$ett$ett_id[i])
    sv <- as.character(unlist(p$ett$subgroup_vars[[i]]))[1L]
    res <- p$results_ett
    res[[eid]][[paste0("hsub_", sv, "_pp")]] <- NULL
    p$results_ett <- res
    return(invisible(NULL))
  }
  passes <- function(x, r) isTRUE(x$it$value) && !x$it$visible
  asr_msg <- " hold no decision of the minimum-events rule per subgroup level"
  rec_syn("asr", f_asr, "recorded", "ok", identity, passes)
  rec_syn("asr", f_asr, "ett_null", "ok", plan_edit(function(p, i) {
    p$ett <- NULL
  }), passes)
  rec_syn("asr", f_asr, "no_subgroup_column", "ok", plan_edit(function(p, i) {
    e <- p$ett
    p$ett <- e[, setdiff(names(e), "subgroup_vars"), with = FALSE]
  }), passes)
  rec_syn("asr", f_asr, "slot_absent", "error", plan_edit(drop_slot),
    must = paste0(": 1 stored subgroup result(s)", asr_msg))
  rec_syn("asr", f_asr, "six_absent", "error", plan_edit(function(p, i) {
    e <- data.table::copy(p$ett)
    sv <- e$subgroup_vars
    sv[i] <- list(c("cc36_a", "cc36_b", "cc36_c"))
    data.table::set(e, j = "subgroup_vars", value = list(sv))
    p$ett <- e
  }), must = paste0(": 6 stored subgroup result(s)", asr_msg))
  rec_syn("asr", f_asr, "result_absent", "ok", plan_edit(function(p, i) {
    drop_slot(p, i)
    res <- p$results_ett
    res[[as.character(p$ett$ett_id[i])]] <- NULL
    p$results_ett <- res
  }), passes)
  rec_syn("asr", f_asr, "feasibility_ett", "ok", function(r) {
    plan_edit(drop_slot)(r)
    r$extra$mocks[["swereg::.plan_ett_feasibility_ids"]] <- function(plan) {
      return(as.character(plan$ett$ett_id))
    }
    return(r)
  }, passes)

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
tmp <- tempfile("cc36_golden_r5_")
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
    # The directories that a call of fs reads or writes, as the header of
    # this script lists them. The probe copies a directory below the
    # temporary directory of the process, with every file and directory
    # under it and their modification times. The process deletes its
    # temporary directory when it ends, so a replay makes these again. A
    # directory elsewhere is listed in `external` and not copied.
    .cc36_cands_fs <- function(a) {
      g <- function(expr) tryCatch(expr, error = function(e) NULL)
      cands <- character()
      for (nm in c(
        "candidate_dir_spec",
        "candidate_dir_tteplan",
        "candidate_dir_results"
      )) {
        if (is.character(a[[nm]])) {
          cands <- c(cands, a[[nm]])
        }
      }
      st <- a[["study"]]
      # A study that is a list holds its directories as plain paths. The
      # directories of an R6 study are active bindings, and reading one MAY
      # create a directory, so the probe reads the candidates only.
      if (is.list(st)) {
        if (is.character(st[["skeleton_files"]])) {
          cands <- c(cands, dirname(st[["skeleton_files"]]))
        }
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
      return(cands)
    }
    .cc36_disk <- function(cands, store) {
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
        # .any_prior_in_spans() calls base functions only. See the header.
        mocks = if (kind == "aps") list() else .cc36_mocks(),
        time = Sys.time(),
        cwd = getwd()
      )
      if (kind == "fs") {
        extra$disk <- .cc36_disk(.cc36_cands_fs(a), paste0(id, "_disk"))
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
      # The value of fs is a plan. The plan carries a time made after the
      # pin of the clock, so it is not kept.
      keep <- ok && kind != "fs"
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
  # with paste0(). test-export_tables_accessor_parity.R pins every line of
  # .s3_apply_horizon_rule() that names results_ett, and a probe statement
  # that named the formal results_ett would add a line to it.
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

# The two drivers run one after the other. A recorded call of fs reads
# and writes its directories at the paths of the tests. Two drivers at the same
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
