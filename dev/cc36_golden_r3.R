# Usage: Rscript dev/cc36_golden_r3.R [<current tree> [<recording dir>]]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 3 of swereg #36 plan 3 splits three expressions into helpers:
#   - TTEPlan$s1_generate_enrollments_and_ipw() (kind "s1")
#   - .build_skeleton_meta() (kind "meta")
#   - .tte_horizon_subgroup_withhold() (kind "hsw")
# This script compares the outputs of baseline commit ea16b682 with the
# outputs of the current tree. Each tree runs the same driver in its own
# Rscript process.
#
# The recorded inputs. A recorder process runs the tests/testthat/test-*.R
# files with NOT_CRAN=true, on a probe copy of the baseline tree. The probe
# copy adds one statement at the start of .build_skeleton_meta() and of
# .tte_horizon_subgroup_withhold(). The method s1 MUST keep its call of
# .validate_n_workers() as its first statement, so its probe statement is
# the first statement of .validate_n_workers(). It records the frame of the
# method when the caller is s1. In every process that runs the probe copy,
# worker processes included, the statement saves:
#   - the arguments of the call,
#   - the random seed, the swereg options and the SWEREG_* environment
#     variables,
#   - the time and the working directory at the start of the call,
#   - each function of six package namespaces whose environment is not that
#     namespace, because a test mock is such a function,
#   - for s1, the plan, and a copy of the directories of the call.
# The directories of an s1 call are:
#   - the output directory and the directory of the plan,
#   - the directories of the skeleton files and of the study,
#   - the scratch root.
# The probe copies each one below the temporary directory of an R process,
# an Rtmp* directory beside its own. A test MAY run s1 in a subprocess on the
# directories of the test process. The copy holds every file and directory
# under it, with its modification time. For each one that does not exist, the probe saves the nearest
# directory above it that exists.
# At the end of the call the probe saves whether the call returned or
# stopped. For the two plain targets it also saves the value, and the
# arguments that the call can change by reference.
#
# The left-out test file. As in phase 2, the recorder does not run
# test-validation-evidence-version.R. A probe copy MAY edit an estimator
# file, and the test then fails on it.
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
# .build_skeleton_meta(). It stops if the number of saved calls of a process
# differs from its log lines, or if a saved call has no end record. The
# measured result is in the lines BATCH_TARGETS, WORKER_CALLS and
# RECORDED_CALLS.
#
# The replay. Both drivers replay every saved call, one item per call. The
# drivers run one after the other, because an s1 replay uses the paths of the
# tests. Each driver loads a copy of its tree at one path, and every file of
# the copy has one fixed modification time. Before a call the driver:
#   1. sets the saved seed, options and environment variables,
#   2. puts back each saved mock whose name the driver holds as a plain
#      namespace function,
#   3. makes Sys.getpid() return the id of the process that made the call,
#      and Sys.time() return the saved time,
#   4. for s1, makes each saved directory again at its own path, with its
#      files and their modification times, and the saved nearest
#      directories. A directory that exists already stops the driver.
# The driver binds each method of a saved R6 object again from its tree, so
# a replay runs the code of the tree. A test passes the probe copy as the
# swereg_dev_path of s1, and the replay passes the tree of the driver. After
# the call the driver puts the state back, and deletes the directories that
# it made and the directories that the call made.
#
# A replay MUST give the outcome that the call had in the tests. In the
# baseline driver, a replay of a plain target MUST also give the value of
# the test call, and its arguments after the call. That comparison masks the built_at field of a meta sidecar, because the probe
# saved the time at the start of the call.
#
# The synthetic inputs. At least one fixture per branch of each target. Each
# fixture is registered with the outcome it MUST have, "ok" or "error". An
# "ok" fixture checks the value of its branch. An "error" fixture names its
# message. A fixture of s1 reads a recorded call again and changes one input.
# A fixture of a plain target runs with Sys.time() fixed at
# 2026-01-01 00:00:00 UTC.
#
# The recorded content of each call:
#   - the value with every attribute, and its visibility,
#   - every printed line, and the class and text of every condition,
#   - each argument that is an environment or a data.table, after the call,
#   - for s1, the public and private non-function fields of the plan after
#     the call, and every file and directory under its directories. A qs2
#     file is recorded by its value, and any other file by its bytes.
# The formals of the three targets are items too.
#
# Pinned values. Both drivers pin the clock, the process id and the names of
# batchit attempts, so no item needs a mask. batchit names an attempt with
# the base name of a tempfile(). The name reaches the commit record of a work
# item. Its length reaches the size of the work directory, which s1 prints. Each driver names the attempts of one s1 call cc36000001,
# cc36000002 and on.
#
# Dropped content. As rule 4 of the contract requires, the driver drops the
# .internal.selfref pointer of a data.table. It records an environment by its
# bindings, and a function by its text. An R6 object is an environment. Its
# methods, its active bindings and its .__enclos_env__ binding are not
# recorded. The private fields of the plan are recorded through its
# .__enclos_env__. Nothing else of a recorded value is dropped.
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
# The probe copy edits R/tte_horizon_rule.R and R/skeleton_meta.R, and the
# phase 2 probe edited the estimator file R/tte_estimation.R. As in phase 2,
# the recorder leaves this test out, because a probe copy MAY edit an
# estimator file and that changes the estimator hash.
left_out <- "test-validation-evidence-version.R"

# The three targets: the kind of a call, the file and the header line of the
# probe, and the formals that the probe records. The probe of s1 sits in
# .validate_n_workers(), because the first statement of the method MUST stay
# its call of .validate_n_workers() (test-n_workers_entry_points.R).
targets <- list(
  s1 = list(
    file = "default_n_workers.R",
    header = ".validate_n_workers <- function(n_workers, what = \"n_workers\") {",
    formals = c(
      "output_dir",
      "impute_fn",
      "stabilize",
      "n_workers",
      "swereg_dev_path",
      "work_root",
      "check_skeletons"
    )
  ),
  meta = list(
    file = "skeleton_meta.R",
    header = ".build_skeleton_meta <- function(",
    formals = c("sk", "population_by_specs", "framework_removals")
  ),
  hsw = list(
    file = "tte_horizon_rule.R",
    header = paste0(
      ".tte_horizon_subgroup_withhold <- function(res, subgroup_var, ",
      "estimand, recs) {"
    ),
    formals = c("res", "subgroup_var", "estimand", "recs")
  )
)
kinds_all <- names(targets)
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
  kinds_all <- c("s1", "meta", "hsw")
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
#   - a worker called .build_skeleton_meta(),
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
  # .build_skeleton_meta() runs inside the batch workers that build the
  # skeletons. A recording without a worker call of it did not record what
  # the brief requires.
  if (n[["meta"]] == 0L) {
    cat("WORKER_META_NOT_RECORDED\n")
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
  dir.create(replay_dir)
  replay_dir <- normalizePath(replay_dir)
  dir.create(file.path(out_dir, "items"), recursive = TRUE)
  setwd(replay_dir)
  probe_root <- readLines(file.path(rec_dir, "probe_root.txt"))
  # batchit names each attempt of a work item with the base name of a
  # tempfile(). The name reaches the commit record that a work item leaves,
  # and its length reaches the size of the work directory that s1 prints.
  # Both drivers replace the name with a count that starts again at 1 for
  # each s1 call, as they pin the clock.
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
    meta = ns$.build_skeleton_meta,
    hsw = ns$.tte_horizon_subgroup_withhold
  )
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
  # The arguments that a call can change by reference.
  ref_args <- function(a) {
    return(a[vapply(
      a,
      function(v) is.environment(v) || data.table::is.data.table(v),
      TRUE
    )])
  }
  # The fixed time of a synthetic call.
  fixed_time <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")

  # ---- The directories of an s1 call ---------------------------------------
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
  # The saved directory trees of an s1 call, made again at their own paths.
  # A tree that exists already stops the driver, so a replay never writes
  # into a directory that it did not make. Each file and directory gets its
  # saved modification time back, because the sweep of a scratch root reads
  # it. Returns the directories that it made.
  restore_trees <- function(disk) {
    made <- character()
    for (k in seq_along(disk$tops)) {
      top <- disk$tops[k]
      if (file.exists(top)) {
        stop("a recorded directory exists at replay: ", top)
      }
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
  # The content of a file: a qs2 file by its value, any other file by its
  # bytes.
  read_file <- function(p) {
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

  # ---- One call of s1 --------------------------------------------------------
  # `r` is a saved call: the plan, the arguments, and the state of the call.
  # Returns the replay and the content of the item.
  call_s1 <- function(r, pid = NULL, change_plan = identity, base_fns = list()) {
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
    it <- run(do.call(plan$s1_generate_enrollments_and_ipw, a, quote = TRUE))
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
    return(list(it = it, extra = extra))
  }

  # ---- One call of a plain target --------------------------------------------
  # `rec` is the extra record of a recorded call, or NULL for a synthetic
  # call. Returns the replay, the extra content of the item, and what the
  # base driver compares with the record of the tests.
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
      refs = lapply(ref_args(a), r6_fields)
    )
    return(list(it = it, extra = extra))
  }

  # ---- The recorded calls --------------------------------------------------
  index <- readLines(file.path(rec_dir, "index.txt"))
  # The meta sidecar holds the time it was built. The test made the call at
  # an earlier instant than the probe saved, so the comparison with the test
  # masks the field. The two drivers pin the same time, and compare it.
  mask_built_at <- function(v) {
    if (is.list(v) && !is.null(v$built_at)) {
      v$built_at <- "<TIME>"
    }
    return(v)
  }
  for (k in seq_along(index)) {
    r <- readRDS(file.path(rec_dir, index[k]))
    z <- readRDS(file.path(
      rec_dir,
      sub("_call[.]rds$", "_after.rds", index[k])
    ))
    expect <- if (z$ok) "ok" else "error"
    tag <- sprintf("%s_rec_%06d", r$kind, k)
    pid <- as.integer(sub("_.*$", "", index[k]))
    if (identical(r$kind, "s1")) {
      x <- call_s1(r, pid)
      put(tag, expect, x$it, x$extra)
      next
    }
    x <- call_plain(r$kind, r$args, r$extra, pid)
    put(tag, expect, x$it, x$extra)
    if (tree != "base") {
      next
    }
    got <- list(
      value = if (!x$it$errored) {
        r6_fields(mask_built_at(x$it$value))
      },
      refs = x$extra$refs
    )
    want <- list(
      value = if (z$ok) r6_fields(mask_built_at(realloc(z$value))),
      refs = lapply(realloc(z$refs), r6_fields)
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
  syn <- function(kind, tag, expect, a, check = NULL, must = NULL) {
    tag <- paste0(kind, "_syn_", tag)
    x <- call_plain(kind, a)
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

  # ---- The synthetic inputs of .tte_horizon_subgroup_withhold() ------------
  # A result of one ETT. It holds the stratified table and the interaction
  # test of the subgroup variable `sex`, for the per-protocol estimand. The
  # levels F and M follow the whole-cohort row "all".
  hsw_table <- function(levels = c("all", "F", "M"), cols = NULL, attrs = TRUE) {
    n <- length(levels)
    v <- data.table::data.table(
      level = levels,
      IRR = seq_len(n) + 0.5,
      IRR_lower = seq_len(n) + 0.1,
      IRR_upper = seq_len(n) + 0.9,
      IRR_pvalue = rep(0.04, n),
      irr_estimable = rep(TRUE, n),
      n_events = seq_len(n) * 10L
    )
    if (!is.null(cols)) {
      v <- v[, cols, with = FALSE]
    }
    if (attrs) {
      data.table::setattr(v, "em_pvalue", 0.03)
      data.table::setattr(v, "ratio_of_irrs", 1.7)
    }
    return(v)
  }
  hsw_em <- function(ic = TRUE) {
    return(list(
      skipped = FALSE,
      p_value = 0.03,
      ratio_of_irrs = 1.7,
      ratio_lower = 1.1,
      ratio_upper = 2.4,
      interaction_coefs = if (isTRUE(ic)) {
        data.table::data.table(
          term = c("tx:sexM", "tx:sexF"),
          estimate = c(0.5, -0.2),
          se = c(0.1, 0.2),
          p = c(0.01, 0.3),
          df = c(1L, 1L)
        )
      } else {
        ic
      }
    ))
  }
  hsw_res <- function(table = hsw_table(), em = hsw_em()) {
    res <- list(enrollment_id = "01", n = 100L)
    res["subgroup_sex_pp"] <- list(table)
    res["emtest_sex_pp"] <- list(em)
    res$subgroup_sex_itt <- hsw_table()
    return(res)
  }
  withheld <- function(...) {
    lv <- c(...)
    recs <- list(
      F = list(withheld = FALSE),
      M = list(withheld = FALSE)
    )
    for (l in lv) {
      recs[[l]] <- list(withheld = TRUE)
    }
    return(recs)
  }
  hsw <- function(tag, res, recs, check, est = "pp", var = "sex") {
    syn(
      "hsw",
      tag,
      "ok",
      list(res = res, subgroup_var = var, estimand = est, recs = recs),
      check
    )
  }
  na_ratio <- function(v, rows) {
    return(all(is.na(unlist(v[rows, c("IRR", "IRR_lower", "IRR_upper",
      "IRR_pvalue")]))))
  }
  hsw("no_failing_level", hsw_res(), withheld(), function(v, a) {
    identical(v, a$res)
  })
  # An exempt record and a record that is not a list fail no level.
  hsw(
    "exempt_and_not_list",
    hsw_res(),
    list(F = list(withheld = TRUE, exempt = TRUE), M = "withheld"),
    function(v, a) identical(v, a$res)
  )
  hsw("one_level", hsw_res(), withheld("M"), function(v, a) {
    t <- v$subgroup_sex_pp
    na_ratio(t, 3L) &&
      !anyNA(t$IRR[1:2]) &&
      identical(t$irr_estimable, c(TRUE, TRUE, FALSE)) &&
      is.na(attr(t, "em_pvalue")) &&
      is.na(attr(t, "ratio_of_irrs")) &&
      is.na(v$emtest_sex_pp$p_value) &&
      all(is.na(v$emtest_sex_pp$interaction_coefs$estimate)) &&
      identical(v$emtest_sex_pp$interaction_coefs$df, c(1L, 1L)) &&
      identical(v$subgroup_sex_itt, a$res$subgroup_sex_itt) &&
      !anyNA(a$res$subgroup_sex_pp$IRR) &&
      !anyNA(a$res$emtest_sex_pp$interaction_coefs$estimate)
  })
  hsw("two_levels", hsw_res(), withheld("F", "M"), function(v, a) {
    na_ratio(v$subgroup_sex_pp, 2:3) && !is.na(v$subgroup_sex_pp$IRR[1L])
  })
  # A level named "all" keeps the whole-cohort row first.
  hsw(
    "level_all_first",
    hsw_res(hsw_table(c("all", "all", "M"))),
    list(all = list(withheld = TRUE)),
    function(v, a) {
      t <- v$subgroup_sex_pp
      !is.na(t$IRR[1L]) && na_ratio(t, 2L) && !is.na(t$IRR[3L])
    }
  )
  # With no whole-cohort row first, a level named "all" in row 1 is withheld.
  hsw(
    "level_all_not_first",
    hsw_res(hsw_table(c("F", "all", "M"))),
    list(all = list(withheld = TRUE), F = list(withheld = TRUE)),
    function(v, a) na_ratio(v$subgroup_sex_pp, 1:2)
  )
  hsw(
    "factor_levels",
    hsw_res(local({
      t <- hsw_table()
      t[, level := factor(level)]
      t
    })),
    withheld("F"),
    function(v, a) na_ratio(v$subgroup_sex_pp, 2L)
  )
  hsw(
    "unknown_level",
    hsw_res(),
    list(X = list(withheld = TRUE)),
    function(v, a) {
      !anyNA(v$subgroup_sex_pp$IRR) && is.na(v$emtest_sex_pp$p_value)
    }
  )
  hsw(
    "few_columns",
    hsw_res(hsw_table(cols = c("level", "IRR", "n_events"), attrs = FALSE)),
    withheld("F"),
    function(v, a) {
      t <- v$subgroup_sex_pp
      identical(names(t), c("level", "IRR", "n_events")) &&
        is.na(t$IRR[2L]) &&
        is.null(attr(t, "em_pvalue"))
    }
  )
  hsw(
    "one_attribute",
    hsw_res(local({
      t <- hsw_table()
      data.table::setattr(t, "ratio_of_irrs", NULL)
      t
    })),
    withheld("F"),
    function(v, a) {
      t <- v$subgroup_sex_pp
      is.na(attr(t, "em_pvalue")) && is.null(attr(t, "ratio_of_irrs"))
    }
  )
  hsw("empty_table", hsw_res(hsw_table(character(0))), withheld("F"), function(v, a) {
    identical(nrow(v$subgroup_sex_pp), 0L) &&
      identical(attr(v$subgroup_sex_pp, "em_pvalue"), 0.03)
  })
  hsw(
    "data_frame_table",
    hsw_res(as.data.frame(hsw_table())),
    withheld("F"),
    function(v, a) {
      !anyNA(v$subgroup_sex_pp$IRR) && is.na(v$emtest_sex_pp$p_value)
    }
  )
  hsw("no_table", hsw_res(NULL), withheld("F"), function(v, a) {
    is.null(v$subgroup_sex_pp) && "subgroup_sex_pp" %in% names(v) &&
      is.na(v$emtest_sex_pp$ratio_upper)
  })
  hsw(
    "emtest_skipped",
    hsw_res(em = list(skipped = TRUE, reason = "one level", p_value = 0.2)),
    withheld("F"),
    function(v, a) {
      identical(v$emtest_sex_pp, a$res$emtest_sex_pp) &&
        is.na(v$subgroup_sex_pp$IRR[2L])
    }
  )
  hsw(
    "emtest_no_skipped_field",
    hsw_res(em = list(p_value = 0.2)),
    withheld("F"),
    function(v, a) {
      identical(v$emtest_sex_pp, list(p_value = NA_real_))
    }
  )
  hsw("emtest_not_list", hsw_res(em = "not run"), withheld("F"), function(v, a) {
    identical(v$emtest_sex_pp, "not run")
  })
  hsw("emtest_absent", hsw_res(em = NULL), withheld("F"), function(v, a) {
    is.null(v$emtest_sex_pp) && is.na(v$subgroup_sex_pp$IRR[2L])
  })
  hsw(
    "emtest_partial_fields",
    hsw_res(em = list(skipped = FALSE, p_value = 0.03, ratio_upper = NULL)),
    withheld("F"),
    function(v, a) {
      identical(
        v$emtest_sex_pp,
        list(skipped = FALSE, p_value = NA_real_, ratio_upper = NULL)
      )
    }
  )
  hsw(
    "coefs_empty",
    hsw_res(em = hsw_em(hsw_em()$interaction_coefs[0L])),
    withheld("F"),
    function(v, a) {
      identical(nrow(v$emtest_sex_pp$interaction_coefs), 0L) &&
        is.na(v$emtest_sex_pp$p_value)
    }
  )
  hsw(
    "coefs_data_frame",
    hsw_res(em = hsw_em(data.frame(estimate = 1, se = 2))),
    withheld("F"),
    function(v, a) {
      identical(v$emtest_sex_pp$interaction_coefs, data.frame(estimate = 1, se = 2))
    }
  )
  hsw(
    "coefs_few_columns",
    hsw_res(em = hsw_em(data.table::data.table(term = "x", se = 0.1))),
    withheld("F"),
    function(v, a) {
      ic <- v$emtest_sex_pp$interaction_coefs
      identical(names(ic), c("term", "se")) && is.na(ic$se)
    }
  )
  # The itt estimand and another variable name address other slots.
  hsw("itt_estimand", hsw_res(), withheld("F"), function(v, a) {
    is.na(v$subgroup_sex_itt$IRR[2L]) &&
      identical(v$subgroup_sex_pp, a$res$subgroup_sex_pp)
  }, est = "itt")
  hsw("other_variable", hsw_res(), withheld("F"), function(v, a) {
    identical(v, a$res)
  }, var = "age")
  hsw("empty_recs", hsw_res(), list(), function(v, a) identical(v, a$res))
  # Records without names name no failing level.
  hsw("recs_unnamed", hsw_res(), list(list(withheld = TRUE)), function(v, a) {
    identical(v, a$res)
  })
  syn(
    "hsw",
    "res_not_list",
    "error",
    list(res = "a", subgroup_var = "sex", estimand = "pp", recs = withheld("F")),
    must = "subscript out of bounds"
  )
  syn(
    "hsw",
    "missing_recs",
    "error",
    list(res = hsw_res(), subgroup_var = "sex", estimand = "pp"),
    must = "argument \"recs\" is missing, with no default"
  )

  # ---- The synthetic inputs of .build_skeleton_meta() ----------------------
  # A skeleton is a list with the fields that the function reads. Persons 1
  # to 3 have weekly rows, and persons 2 to 4 have annual rows.
  meta_data <- function() {
    return(data.table::data.table(
      id = c(1L, 1L, 2L, 3L, 2L, 3L, 4L),
      is_isoyear = c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, TRUE),
      isoyearweek = c("2010-01", "2010-02", "2010-05", "2011-52", NA, NA, NA),
      isoyear = c(2010L, 2010L, 2010L, 2011L, 2005L, 2008L, 2007L),
      flag = c(TRUE, FALSE, TRUE, NA, TRUE, FALSE, FALSE),
      grp = c("a", "b", "a", NA, "b", "b", "c"),
      score = c(1.5, 2, 3, 4, 5, 6, 7)
    ))
  }
  meta_sk <- function(d = meta_data(), randvars = list()) {
    return(list(
      data = d,
      framework_fn_hash = "fw-hash",
      trim_fn_hash = "trim-hash",
      phase_order = c("framework", "registry", "randvars"),
      randvars_state = randvars,
      applied_registry = list(fp1 = list(entry_label = "dx"))
    ))
  }
  meta_fields <- c(
    "schema_version",
    "swereg_version",
    "framework_fn_hash",
    "trim_fn_hash",
    "phase_order",
    "randvars_state",
    "applied_registry",
    "n_rows",
    "n_rows_weekly",
    "n_rows_annual",
    "n_persons",
    "n_persons_weekly",
    "n_persons_annual",
    "weekly_min_isoyearweek",
    "weekly_max_isoyearweek",
    "annual_min_isoyear",
    "annual_max_isoyear",
    "population_aggregations",
    "built_at"
  )
  meta <- function(tag, a, check) {
    syn("meta", tag, "ok", a, check)
  }
  meta("full", list(sk = meta_sk()), function(v, a) {
    identical(names(v), meta_fields) &&
      identical(v$n_rows, 7L) &&
      identical(v$n_rows_weekly, 4L) &&
      identical(v$n_rows_annual, 3L) &&
      identical(v$n_persons, 4L) &&
      identical(v$n_persons_weekly, 3L) &&
      identical(v$n_persons_annual, 3L) &&
      identical(v$weekly_min_isoyearweek, "2010-01") &&
      identical(v$weekly_max_isoyearweek, "2011-52") &&
      identical(v$annual_min_isoyear, 2005L) &&
      identical(v$annual_max_isoyear, 2008L) &&
      identical(v$built_at, fixed_time) &&
      identical(v$framework_fn_hash, "fw-hash")
  })
  meta("no_isoyear_flag", list(sk = meta_sk(meta_data()[, !"is_isoyear"])), function(v, a) {
    identical(v$n_rows_weekly, 0L) &&
      identical(v$n_rows_annual, 0L) &&
      identical(v$n_persons, 4L) &&
      identical(v$n_persons_weekly, 0L) &&
      identical(v$weekly_min_isoyearweek, NA_character_) &&
      identical(v$annual_max_isoyear, NA_integer_)
  })
  meta("no_isoyearweek", list(sk = meta_sk(meta_data()[, !"isoyearweek"])), function(v, a) {
    identical(v$weekly_min_isoyearweek, NA_character_) &&
      identical(v$weekly_max_isoyearweek, NA_character_) &&
      identical(v$annual_min_isoyear, 2005L)
  })
  meta("no_isoyear", list(sk = meta_sk(meta_data()[, !"isoyear"])), function(v, a) {
    identical(v$annual_min_isoyear, NA_integer_) &&
      identical(v$weekly_min_isoyearweek, "2010-01")
  })
  meta("no_id", list(sk = meta_sk(meta_data()[, !"id"])), function(v, a) {
    identical(v$n_persons, NA_integer_) &&
      identical(v$n_persons_weekly, 0L) &&
      identical(v$n_persons_annual, 0L)
  })
  meta("only_annual", list(sk = meta_sk(meta_data()[is_isoyear == TRUE])), function(v, a) {
    identical(v$n_persons_weekly, 0L) &&
      identical(v$n_persons_annual, 3L) &&
      identical(v$weekly_max_isoyearweek, NA_character_)
  })
  meta("only_weekly", list(sk = meta_sk(meta_data()[is_isoyear == FALSE])), function(v, a) {
    identical(v$n_persons_annual, 0L) &&
      identical(v$annual_min_isoyear, NA_integer_) &&
      identical(v$n_persons_weekly, 3L)
  })
  meta("weeks_all_na", list(sk = meta_sk(local({
    d <- meta_data()
    d[, isoyearweek := NA_character_]
    d
  }))), function(v, a) {
    identical(v$weekly_min_isoyearweek, NA_character_) &&
      identical(v$n_rows_weekly, 4L)
  })
  meta("zero_rows", list(sk = meta_sk(meta_data()[0L])), function(v, a) {
    identical(v$n_rows, 0L) && identical(v$n_persons, 0L)
  })
  rv <- list(
    step_a = list(fn_hash = "h-a", added_columns = c("flag", "grp", "score")),
    step_b = list(fn_hash = "h-b", added_columns = c("flag", "missing_col"))
  )
  meta("randvars_counts", list(sk = meta_sk(randvars = rv)), function(v, a) {
    identical(
      names(v),
      c(meta_fields, "randvars_counts", "randvars_counts_skipped")
    ) &&
      identical(names(v$randvars_counts), c("step_a", "step_b")) &&
      identical(v$randvars_counts_skipped, "score")
  })
  meta(
    "randvars_no_skipped",
    list(sk = meta_sk(randvars = list(step_a = list(added_columns = "grp")))),
    function(v, a) {
      identical(names(v), c(meta_fields, "randvars_counts")) &&
        identical(v$randvars_counts$step_a$entry_fingerprint, NA_character_)
    }
  )
  removals <- data.table::data.table(reason = c("dead", "emigrated"), n = c(2L, 1L))
  meta(
    "framework_removals",
    list(sk = meta_sk(), framework_removals = removals),
    function(v, a) {
      identical(names(v), c(meta_fields, "framework_removals")) &&
        identical(v$framework_removals$n, c(2L, 1L))
    }
  )
  meta(
    "framework_removals_empty",
    list(sk = meta_sk(), framework_removals = removals[0L]),
    function(v, a) identical(names(v), meta_fields)
  )
  meta(
    "null_hashes",
    list(sk = list(data = meta_data())),
    function(v, a) {
      identical(names(v), meta_fields) &&
        is.null(v$framework_fn_hash) &&
        is.null(v$phase_order)
    }
  )
  syn(
    "meta",
    "no_data",
    "error",
    list(sk = list(data = NULL)),
    must = "invalid 'times' argument"
  )
  syn(
    "meta",
    "missing_sk",
    "error",
    list(),
    must = "argument \"sk\" is missing, with no default"
  )

  # ---- The synthetic inputs of s1 ------------------------------------------
  # The template: a recorded s1 call that ran the real sub-steps and
  # returned. It has no swereg mock, no rare-condition rule, one skeleton file
  # and no stored counts. A fixture reads it again and changes one input. The
  # replay has the process id and the time of the template.
  s1_f <- template("s1", function(r, z) {
    p <- r$extra$self
    z$ok &&
      !any(startsWith(names(r$extra$mocks), "swereg::")) &&
      is.null(p$spec[["rare_condition_rule"]]) &&
      length(p$skeleton_files) == 1L &&
      is.null(p$enrollment_counts) &&
      is.null(r$args$output_dir) &&
      is.null(r$args$work_root) &&
      length(r$extra$disk$tops) > 0L
  })
  s1_pid <- as.integer(sub("_.*$", "", s1_f))
  # `edit` changes the saved call. `check` reads the replay and the content
  # of the item.
  s1_syn <- function(tag, expect, edit, check = NULL, must = NULL,
                     base_fns = list()) {
    tag <- paste0("s1_syn_", tag)
    r <- edit(fresh(s1_f))
    x <- call_s1(r, s1_pid, base_fns = base_fns)
    put(tag, expect, x$it, x$extra, must)
    if (expect == "error" && is.null(must)) {
      stop("fixture ", tag, " names no message")
    }
    if (expect == "ok" && !shows(check, x, r)) {
      reach_fail(tag, "the replay does not show the branch")
    }
    return(invisible(NULL))
  }
  # The names of the files that the call left under its directories.
  s1_files <- function(x) {
    return(unlist(lapply(x$extra$files, names), use.names = FALSE))
  }
  s1_printed <- function(x, text) {
    return(any(grepl(text, x$it$printed, fixed = TRUE)))
  }
  s1_done <- function(x) {
    return(
      isTRUE(x$extra$value_is_plan) &&
        s1_printed(x, "Removed s1 work directory")
    )
  }
  s1_syn("template", "ok", identity, function(x, r) s1_done(x))
  s1_syn(
    "no_ett",
    "error",
    function(r) {
      r$extra$self$ett <- NULL
      return(r)
    },
    must = "plan has no ETTs. Use $add_one_ett() to add ETTs first."
  )
  s1_syn(
    "zero_ett_rows",
    "error",
    function(r) {
      r$extra$self$ett <- r$extra$self$ett[0L]
      return(r)
    },
    must = "plan has no ETTs. Use $add_one_ett() to add ETTs first."
  )
  s1_syn(
    "no_spec",
    "error",
    function(r) {
      r$extra$self$spec <- NULL
      return(r)
    },
    must = "plan has no spec. Create the plan with"
  )
  # The output directory exists only as a path. s1 makes it.
  s1_syn(
    "new_output_dir",
    "ok",
    function(r) {
      r$args$output_dir <- file.path(r$extra$disk$tops[1L], "cc36_new_out")
      return(r)
    },
    function(x, r) {
      s1_done(x) &&
        any(grepl("^cc36_new_out/.*_imp_.*[.]qs2$", s1_files(x)))
    }
  )
  # normalizePath() leaves a path that does not exist relative. The fixture
  # makes it return a relative path for the output directory.
  s1_syn(
    "relative_output_dir",
    "error",
    function(r) {
      r$args$output_dir <- file.path(r$extra$disk$tops[1L], "cc36_rel")
      return(r)
    },
    must = "output_dir did not resolve to an absolute path",
    base_fns = list(normalizePath = function(real) {
      return(function(path, winslash = "\\", mustWork = NA) {
        if (identical(basename(path), "cc36_rel")) {
          return("cc36_rel")
        }
        return(real(path, winslash, mustWork))
      })
    })
  )
  s1_syn(
    "work_root",
    "ok",
    function(r) {
      r$args$work_root <- r$extra$disk$tops[1L]
      return(r)
    },
    function(x, r) {
      s1_done(x) &&
        s1_printed(x, paste0(r$extra$disk$tops[1L], "/s1_work_"))
    }
  )
  s1_syn(
    "counts_stored",
    "ok",
    function(r) {
      r$extra$self$enrollment_counts <- list(other = list(n = 1L))
      return(r)
    },
    function(x, r) {
      s1_done(x) && "other" %in% names(x$it$value$enrollment_counts)
    }
  )
  # The counts file of s1c is gone when s1 reads it back, so the plan stores
  # no counts.
  s1_syn(
    "counts_file_missing",
    "ok",
    function(r) {
      real <- ns$.batch_run_and_write
      r$extra$mocks[["swereg::.batch_run_and_write"]] <- function(
        target,
        ...,
        label
      ) {
        out <- real(target, ..., label = label)
        if (identical(label, "s1c")) {
          unlink(list(...)$outputs[[1L]][["counts"]])
        }
        return(out)
      }
      return(r)
    },
    function(x, r) {
      s1_done(x) &&
        is.list(x$it$value$enrollment_counts) &&
        length(x$it$value$enrollment_counts) == 0L
    }
  )
  # With no skeleton file, s1a and s1d dispatch nothing.
  s1_syn(
    "no_skeleton_files",
    "error",
    function(r) {
      r$extra$self$skeleton_files <- character(0)
      return(r)
    },
    must = "'names' attribute [1] must be the same length as the vector [0]"
  )

  # ---- Formals ---------------------------------------------------------------
  fm <- function(f) {
    return(lapply(formals(f), deparse))
  }
  save_item(
    "formals",
    c(
      lapply(fns, fm),
      list(s1 = fm(ns$TTEPlan$public_methods$s1_generate_enrollments_and_ipw))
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
tmp <- tempfile("cc36_golden_r3_")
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
    # The directories that an s1 call reads or writes, as the header of this
    # script lists them. The probe copies a directory below the temporary
    # directory of the process, with every file and directory under it and
    # their modification times. The process deletes its temporary directory
    # when it ends, so a replay makes these again. A directory elsewhere is
    # listed in `external` and not copied.
    .cc36_s1_disk <- function(self, a, store) {
      g <- function(expr) tryCatch(expr, error = function(e) NULL)
      st <- g(self$registrystudy)
      cands <- c(
        if (is.character(a$output_dir)) a$output_dir,
        g(self$dir_tteplan_cp$candidates),
        g(dirname(self$skeleton_files)),
        if (is.character(a$work_root)) a$work_root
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
      # A test MAY run s1 in a subprocess on the directories of the test
      # process. So the probe copies what is below the temporary directory
      # of any R process, an Rtmp* directory beside its own.
      in_tmp <- function(p) {
        tmp <- paste0(dirname(normalizePath(tempdir())), "/")
        rest <- substring(p, nchar(tmp) + 1L)
        return(startsWith(p, tmp) & grepl("^Rtmp[^/]+/.", rest))
      }
      inside <- in_tmp(cands)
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
      if (identical(kind, "s1")) {
        extra$self <- get("self", envir = env)
        extra$disk <- .cc36_s1_disk(extra$self, a, paste0(id, "_disk"))
      }
      # The arguments that the call can change by reference, for the end
      # record.
      refs <- a[vapply(
        a,
        function(v) is.environment(v) || data.table::is.data.table(v),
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
      # The value of s1 is the plan, which the call record holds already.
      keep <- ok && !identical(kind, "s1")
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
  # The probe of s1 records the frame of the method, which calls
  # .validate_n_workers() with this `what`.
  probe(
    targets$s1$file,
    targets$s1$header,
    sprintf(
      paste0(
        "if (identical(what, 's1_generate_enrollments_and_ipw()') && ",
        "inherits(get0('self', envir = parent.frame()), 'TTEPlan')) ",
        ".cc36_rec('s1', %s, parent.frame())"
      ),
      fm_text("s1")
    )
  )
  for (k in c("meta", "hsw")) {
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

# The two drivers run one after the other. A recorded s1 call reads and
# writes its directories at the paths of the tests. Two drivers at the same
# time would share those paths. Each driver loads a copy of its tree at the
# one path `tree_dir`, and replays in the one directory `replay_dir`. An R6
# object that a worker writes holds the source references of its methods.
# A source reference holds the path and the modification time of its file.
# The size of the s1 work directory, which s1 prints, depends on both. So
# each file of the copy gets one fixed time.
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
