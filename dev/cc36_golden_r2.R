# Usage: Rscript dev/cc36_golden_r2.R [<current tree> [<recording dir>]]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 2 of swereg #36 plan 3 splits seven expressions into helpers:
#   - .process_one_batch() (kind "pob")
#   - .tte_coverage_raw() (kind "cov")
#   - .overview_cuts() (kind "cuts")
#   - .tte_feasibility_follow_up_problems() (kind "ffu")
#   - .tteplan_add_spec_etts() (kind "etts")
#   - .tte_est_survival_curve() (kind "surv")
#   - .tte_check_isoyear_range() (kind "iso")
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
#   - each function of six package namespaces whose environment is not that
#     namespace, because a test mock is such a function,
#   - for .process_one_batch(), a copy of each file of the batch in the
#     rawbatch and skeleton directories of the study,
#   - for .tte_coverage_raw() with no summary columns, a copy of the
#     summary.qs2 file of the study.
# At the end of the call the probe saves whether the call returned or
# stopped, and the value. It also saves the arguments that the call can
# change by reference, the same files again, and the bytes of a saved plot.
#
# The left-out test file. The probe copy changes R/tte_estimation.R, an
# estimator file. That changes the estimator hash, so
# test-validation-evidence-version.R fails on the probe copy. The recorder
# does not run that one file.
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
# .process_one_batch(). It stops if the number of saved calls of a process
# differs from its log lines, or if a saved call has no end record. The
# measured result is in the lines BATCH_TARGETS, WORKER_CALLS and
# RECORDED_CALLS.
#
# The replay. Both drivers replay every saved call, one item per call. The
# drivers run one after the other, because a replay uses the paths of the
# tests. Before a call the driver does five things:
#   1. It sets the saved seed, options and environment variables.
#   2. It puts back each saved mock whose name the driver holds as a plain
#      namespace function.
#   3. It makes Sys.getpid() return the id of the process that made the call.
#      A framework of the tests writes that id into the skeleton.
#   4. It makes each saved directory again at its own path. A directory that
#      exists already stops the driver.
#   5. It copies the saved files back.
# After the call it puts back Sys.getpid() and the mocks, and deletes the
# directories that it made. A replay MUST give the outcome that the call had in the tests. In the
# baseline driver it MUST also give what the call gave in the tests:
#   - the value,
#   - the arguments after the call,
#   - the files of the batch, or the summary.qs2 file,
#   - the bytes of a saved plot.
# CALLS_PER_FILE counts the calls of each test file.
#
# The synthetic inputs. At least one fixture per branch of each target. Each
# fixture is registered with the outcome it MUST have, "ok" or "error". An
# "ok" fixture checks the value of its branch. An "error" fixture names its
# message. A fixture of .process_one_batch(), .tteplan_add_spec_etts() or
# .tte_est_survival_curve() reads a recorded call again and changes one
# input. A fixture of .overview_cuts() replaces two helpers for the call, as
# test-feasibility-overview.R does.
#
# The recorded content of each call:
#   - the value with every attribute, and its visibility,
#   - every printed line, and the class and text of every condition,
#   - each argument that is an environment or a data.table, after the call,
#   - every file under the directories of the saved files, after the call,
#   - the bytes of a saved plot.
# The formals of the seven targets are items too.
#
# Masks. In an item of .process_one_batch(), a date-time in a field named
# created_at or built_at becomes "<TIME>". The two fields hold the creation
# time of a new Skeleton and the build time of a meta sidecar. Nothing else
# is masked.
#
# Dropped content. As rule 4 of the contract requires, the driver drops the
# .internal.selfref pointer of a data.table. It records an environment by its
# bindings, and a function by its text. An R6 object is an environment. Its
# methods, its active bindings and its .__enclos_env__ binding, which holds
# the private fields, are not recorded. Nothing else of a recorded value is
# dropped.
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
# The probe copy edits R/tte_estimation.R, an estimator file. That changes the
# estimator hash, so this test fails on the probe copy. The recorder leaves it
# out.
left_out <- "test-validation-evidence-version.R"

# The seven targets: the kind of a call, the file, the header line and the
# formals that the probe records.
targets <- list(
  pob = list(
    file = "pipeline_batch_workers.R",
    header = ".process_one_batch <- function(",
    formals = c(
      "study",
      "i",
      "framework_hash",
      "trim_hash",
      "phase_order",
      "randvars_hashes",
      "current_fps"
    )
  ),
  cov = list(
    file = "r6_tteplan_feasibility_coverage.R",
    header = ".tte_coverage_raw <- function(plan, summary_columns = NULL) {",
    formals = c("plan", "summary_columns")
  ),
  cuts = list(
    file = "r6_tteplan_feasibility_overview.R",
    header = paste0(
      ".overview_cuts <- function(plan, records, subgroup_counts = list()) {"
    ),
    formals = c("plan", "records", "subgroup_counts")
  ),
  ffu = list(
    file = "tteplan_check_spec.R",
    header = ".tte_feasibility_follow_up_problems <- function(spec) {",
    formals = "spec"
  ),
  etts = list(
    file = "tteplan_from_spec.R",
    header = ".tteplan_add_spec_etts <- function(plan, spec) {",
    formals = c("plan", "spec")
  ),
  surv = list(
    file = "tte_estimation.R",
    header = ".tte_est_survival_curve <- function(",
    formals = c(
      "self",
      "weight_col",
      "save_path",
      "title",
      "subtitle",
      "ylim",
      "arm_labels",
      "scale"
    )
  ),
  iso = list(
    file = "tteplan_read_spec.R",
    header = paste0(
      ".tte_check_isoyear_range <- function(ai, label, n_seen, ",
      "global_isoyears) {"
    ),
    formals = c("ai", "label", "n_seen", "global_isoyears")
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
  kinds_all <- c("pob", "cov", "cuts", "ffu", "etts", "surv", "iso")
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
    kinds <- sub("^[0-9]+_[0-9]+_([a-z]+)_call[.]rds$", "\\1", new)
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
# Every test file ran, the counts are the counts of the baseline, every batch
# target reached a worker, .process_one_batch() was called in a worker, and
# every target call in the log, in any process, has a saved call and an end
# record. Writes the index of the calls.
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
  # .process_one_batch() runs inside the batch workers. A recording without
  # a worker call of it did not record what the brief requires.
  if (n[["pob"]] == 0L) {
    cat("WORKER_POB_NOT_RECORDED\n")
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
  kind_of <- sub("^[0-9]+_[0-9]+_([a-z]+)_call[.]rds$", "\\1", calls)
  worker_calls <- sum(sub("_.*$", "", calls) != main_pid)
  cat(
    "RECORDED_CALLS",
    length(calls),
    "of them in workers",
    worker_calls,
    "by kind",
    paste(kinds_all, vapply(kinds_all, function(k) sum(kind_of == k), 1L)),
    "\n"
  )
  writeLines(calls, file.path(rec_dir, "index.txt"))
  return(invisible(NULL))
}

# ---- The driver ------------------------------------------------------------
driver <- function(pkg_root, rec_dir, out_dir, tree, replay_dir) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  ns <- asNamespace("swereg")
  data.table::setDTthreads(2L)
  # The class of a missing-argument error depends on whether the JIT compiled
  # the function. The JIT compiles a function after some calls, by its size.
  compiler::enableJIT(0L)
  dir.create(replay_dir)
  dir.create(file.path(out_dir, "items"), recursive = TRUE)
  setwd(replay_dir)
  fns <- list(
    pob = ns$.process_one_batch,
    cov = ns$.tte_coverage_raw,
    cuts = ns$.overview_cuts,
    ffu = ns$.tte_feasibility_follow_up_problems,
    etts = ns$.tteplan_add_spec_etts,
    surv = ns$.tte_est_survival_curve,
    iso = ns$.tte_check_isoyear_range
  )
  # The two measured time stamps of a .process_one_batch() call: the
  # `created_at` of a new Skeleton and the `built_at` of a meta sidecar.
  time_fields <- c("created_at", "built_at")
  # Content only. An environment becomes the content of its non-function,
  # non-active bindings. A function becomes its text. With `mask`, a
  # date-time in a field of `time_fields` becomes "<TIME>".
  clean <- function(x, seen = list(), mask = FALSE) {
    if (is.function(x) || is.language(x)) {
      return(list(text = deparse(x)))
    }
    timed <- function(v, nm) {
      return(mask && nm %in% time_fields && inherits(v, "POSIXct"))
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
        val <- get(n, envir = x)
        if (timed(val, n)) {
          return("<TIME>")
        }
        return(clean(val, c(seen, list(x)), mask))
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
      nms <- names(x)
      y <- lapply(seq_along(x), function(i) {
        val <- .subset2(x, i)
        if (!is.null(nms) && timed(val, nms[i])) {
          return("<TIME>")
        }
        return(clean(val, seen, mask))
      })
      return(list(
        list = y,
        attributes = lapply(at, clean, seen = seen, mask = mask)
      ))
    }
    if (!is.null(at)) {
      attributes(x) <- NULL
      return(list(
        value = x,
        attributes = lapply(at, clean, seen = seen, mask = mask)
      ))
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
  # unserialize() and readRDS() do not keep the allocated column slots. A
  # data.table in a list, or in a field of an R6 object, gets them back.
  realloc <- function(x) {
    if (data.table::is.data.table(x)) {
      return(data.table::setalloccol(x))
    }
    if (inherits(x, "R6")) {
      for (nm in ls(x)) {
        if (
          !bindingIsActive(nm, x) &&
            !bindingIsLocked(nm, x) &&
            data.table::is.data.table(get(nm, envir = x))
        ) {
          assign(nm, data.table::setalloccol(get(nm, envir = x)), envir = x)
        }
      }
      return(x)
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
  # The files that a call read. Each directory that existed in the tests is
  # made again at its own path, and each saved file is copied back. A
  # directory that exists already stops the driver, so a replay never
  # writes into a directory that it did not make. Returns the top
  # directories that it made.
  restore <- function(disk) {
    if (is.null(disk)) {
      return(character())
    }
    pre <- disk$dirs[dir.exists(disk$dirs)]
    if (length(pre)) {
      stop("a recorded directory exists at replay: ", pre[1])
    }
    made <- character()
    for (d in disk$dirs) {
      top <- d
      while (!dir.exists(dirname(top))) {
        top <- dirname(top)
      }
      if (!dir.exists(d)) {
        made <- c(made, top)
        dir.create(d, recursive = TRUE)
      }
    }
    if (length(disk$files)) {
      src <- ifelse(
        startsWith(disk$stored, "/"),
        disk$stored,
        file.path(rec_dir, disk$stored)
      )
      ok <- file.copy(src, disk$files)
      if (!all(ok)) {
        stop("cannot restore ", disk$files[!ok][1])
      }
    }
    return(unique(made))
  }
  # The content of a file: a qs2 file by its value, any other file by its
  # bytes.
  read_file <- function(p, mask) {
    if (grepl("[.]qs2$", p)) {
      v <- tryCatch(
        ns$qs2_read(p),
        error = function(e) list(read_error = conditionMessage(e))
      )
      return(clean(v, mask = mask))
    }
    return(readBin(p, "raw", file.size(p)))
  }
  # Every file under the directories of `disk`, by path and content.
  disk_state <- function(disk, mask) {
    if (is.null(disk)) {
      return(NULL)
    }
    out <- list()
    for (d in disk$dirs) {
      f <- sort(list.files(d, all.files = TRUE, recursive = TRUE, no.. = TRUE))
      out[[d]] <- lapply(
        stats::setNames(file.path(d, f), f),
        read_file,
        mask = mask
      )
    }
    return(out)
  }
  # The files of `disk` that match `pattern`, as the probe copied them at
  # the end of the call in the tests (`stored`), or as they are now.
  pattern_files <- function(disk, pattern, mask, stored = NULL) {
    if (is.null(stored)) {
      f <- character()
      for (d in disk$dirs) {
        f <- c(f, list.files(d, pattern = pattern, full.names = TRUE))
      }
      f <- sort(unique(f))
      return(lapply(stats::setNames(f, f), read_file, mask = mask))
    }
    o <- order(stored$files)
    src <- file.path(rec_dir, stored$stored[o])
    v <- lapply(seq_along(src), function(k) {
      # The stored copy has no extension. read_file() reads by the name of
      # the file in the tests.
      tmp_copy <- file.path(tempdir(), basename(stored$files[o][k]))
      file.copy(src[k], tmp_copy, overwrite = TRUE)
      on.exit(unlink(tmp_copy))
      return(read_file(tmp_copy, mask))
    })
    names(v) <- stored$files[o]
    return(v)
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
  # A recorded call sees the process id of the process that made it. A
  # framework of the tests writes Sys.getpid() into the skeleton, so the
  # replay MUST see the same id. The replacement holds for the one call.
  set_pid <- function(pid) {
    if (is.null(pid)) {
      return(NULL)
    }
    real <- get("Sys.getpid", envir = baseenv())
    unlockBinding("Sys.getpid", baseenv())
    assign("Sys.getpid", function() pid, envir = baseenv())
    lockBinding("Sys.getpid", baseenv())
    return(real)
  }
  reset_pid <- function(real) {
    if (is.null(real)) {
      return(invisible(NULL))
    }
    unlockBinding("Sys.getpid", baseenv())
    assign("Sys.getpid", real, envir = baseenv())
    lockBinding("Sys.getpid", baseenv())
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
  # One call of `kind` with the arguments `a`. `rec` is the extra record of
  # a recorded call, with its seed and its files, or NULL for a synthetic
  # call. Returns the replay, the extra content of the item, and what the
  # base driver compares with the record of the tests.
  call_one <- function(kind, a, rec = NULL, tag = "") {
    mask <- identical(kind, "pob")
    a <- realloc(a)
    made <- restore(rec$disk)
    on.exit(unlink(made, recursive = TRUE), add = TRUE)
    saved_to <- NULL
    if (
      identical(kind, "surv") &&
        is.character(a$save_path) &&
        length(a$save_path) == 1L
    ) {
      saved_to <- file.path(replay_dir, "surv", tag, basename(a$save_path))
      dir.create(dirname(saved_to), recursive = TRUE)
      a$save_path <- saved_to
      on.exit(unlink(dirname(saved_to), recursive = TRUE), add = TRUE)
    }
    set_seed(rec$seed)
    mocked <- install_mocks(rec$mocks)
    state <- set_state(rec)
    real_pid <- set_pid(rec$pid)
    it <- run(do.call(fns[[kind]], a, quote = TRUE))
    reset_pid(real_pid)
    reset_state(state)
    remove_mocks(mocked)
    refs <- ref_args(a)
    extra <- list(
      value = clean(it$value, mask = mask),
      refs = lapply(refs, clean, mask = mask),
      files = disk_state(rec$disk, mask),
      saved = if (!is.null(saved_to) && file.exists(saved_to)) {
        readBin(saved_to, "raw", file.size(saved_to))
      }
    )
    got <- list(
      value = if (!it$errored) extra$value,
      refs = extra$refs,
      files = if (!is.null(rec$disk)) {
        pattern_files(rec$disk, rec$pattern, mask)
      },
      saved = extra$saved
    )
    return(list(it = it, extra = extra, got = got))
  }

  # ---- The recorded calls --------------------------------------------------
  index <- readLines(file.path(rec_dir, "index.txt"))
  # The pattern of the files that the probe copied, by kind.
  pattern_of <- function(kind, a) {
    if (identical(kind, "pob")) {
      return(sprintf("(^|_)%05d(_|[.])", as.integer(a$i)))
    }
    return("^summary[.]qs2$")
  }
  for (k in seq_along(index)) {
    r <- readRDS(file.path(rec_dir, index[k]))
    z <- readRDS(file.path(
      rec_dir,
      sub("_call[.]rds$", "_after.rds", index[k])
    ))
    expect <- if (z$ok) "ok" else "error"
    tag <- sprintf("%s_rec_%06d", r$kind, k)
    rec <- r$extra
    rec$pid <- as.integer(sub("_.*$", "", index[k]))
    if (!is.null(rec$disk)) {
      rec$pattern <- pattern_of(r$kind, r$args)
    }
    x <- call_one(r$kind, r$args, rec, tag)
    put(tag, expect, x$it, x$extra)
    if (tree != "base") {
      next
    }
    mask <- identical(r$kind, "pob")
    want <- list(
      value = if (z$ok) clean(realloc(z$value), mask = mask),
      refs = lapply(realloc(z$refs), clean, mask = mask),
      files = if (!is.null(rec$disk)) {
        pattern_files(rec$disk, rec$pattern, mask, stored = z$disk)
      },
      saved = z$saved
    )
    if (!identical(x$got, want)) {
      reach_fail(
        tag,
        paste(
          "the replay is not the call of the tests at",
          first_path(x$got, want)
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
    x <- call_one(kind, a, rec, tag)
    put(tag, expect, x$it, x$extra, must)
    if (expect == "error" && is.null(must)) {
      stop("fixture ", tag, " names no message")
    }
    if (expect == "ok" && !shows(check, x$it$value, a)) {
      reach_fail(tag, "the value does not show the branch")
    }
    return(invisible(NULL))
  }

  # ---- The synthetic inputs of .tte_feasibility_follow_up_problems() -------
  ffu_key <- "feasibility_follow_up_weeks"
  ffu_msg <- function(shown) {
    return(paste0(
      ffu_key,
      " has the value ",
      shown,
      ". ",
      ffu_key,
      " MUST be one positive whole number of weeks, for example ",
      ffu_key,
      ": 260."
    ))
  }
  ffu <- function(tag, spec, shown = NULL) {
    want <- if (is.null(shown)) {
      list()
    } else {
      list(list(path = paste0("$/", ffu_key), message = ffu_msg(shown)))
    }
    syn(
      "ffu",
      tag,
      "ok",
      list(spec = spec),
      function(v, a) identical(v, want)
    )
  }
  ffu("not_list", "a")
  ffu("null_spec", NULL)
  ffu("no_key", list(other = 1))
  ffu("whole", list(feasibility_follow_up_weeks = 260))
  ffu("integer", list(feasibility_follow_up_weeks = 52L))
  ffu("one", list(feasibility_follow_up_weeks = 1))
  ffu("na_real", list(feasibility_follow_up_weeks = NA_real_), "NA")
  ffu("na_logical", list(feasibility_follow_up_weeks = NA), "NA")
  ffu("na_character", list(feasibility_follow_up_weeks = NA_character_), "NA")
  bad_ffu <- list(
    zero = 0,
    negative = -52,
    fraction = 2.5,
    inf = Inf,
    two = c(52, 104),
    string = "260",
    logical = TRUE,
    list = list(260),
    empty = numeric(0)
  )
  for (nm in names(bad_ffu)) {
    v <- bad_ffu[[nm]]
    ffu(
      paste0("bad_", nm),
      list(feasibility_follow_up_weeks = v),
      ns$.tte_spec_value_show(v)
    )
  }
  null_value <- list(other = 1)
  null_value[ffu_key] <- list(NULL)
  ffu("null_value", null_value, ns$.tte_spec_value_show(NULL))
  syn(
    "ffu",
    "missing_spec",
    "error",
    list(),
    must = "argument \"spec\" is missing, with no default"
  )

  # ---- The synthetic inputs of .tte_check_isoyear_range() ------------------
  iso_label <- "enrollments[E1]$additional_inclusion[2]"
  iso_ok <- function(tag, ai, global = c(2005, 2020), n_seen = 1L) {
    syn(
      "iso",
      tag,
      "ok",
      list(
        ai = ai,
        label = iso_label,
        n_seen = n_seen,
        global_isoyears = global
      ),
      function(v, a) is.null(v)
    )
  }
  iso_bad <- function(tag, ai, must, global = c(2005, 2020), n_seen = 1L) {
    syn(
      "iso",
      tag,
      "error",
      list(
        ai = ai,
        label = iso_label,
        n_seen = n_seen,
        global_isoyears = global
      ),
      must = must
    )
  }
  iso_ok("inside", list(type = "isoyear_range", min = 2008, max = 2012))
  iso_ok("equal_bounds", list(min = 2010L, max = 2010L))
  iso_ok("whole_global", list(min = 2005, max = 2020))
  iso_ok("integer_global", list(min = 2006, max = 2019), c(2005L, 2020L))
  iso_bad(
    "second",
    list(min = 2008, max = 2012),
    " is the second isoyear_range entry of this enrollment.",
    n_seen = 2L
  )
  iso_bad("no_min", list(max = 2012), " is missing 'min'.")
  iso_bad("no_max", list(min = 2008), " is missing 'max'.")
  iso_bad("no_bounds", list(type = "isoyear_range"), " is missing 'min'.")
  # `[[` is exact, so `minimum` is not `min`.
  iso_bad("partial", list(minimum = 2008, max = 2012), " is missing 'min'.")
  bad_bound <- list(
    string = list("2008", "'2008'"),
    two = list(c(2008, 2009), "'2008, 2009'"),
    na = list(NA_real_, "'NA'"),
    inf = list(Inf, "'Inf'"),
    fraction = list(2008.5, "'2008.5'"),
    logical = list(TRUE, "'TRUE'"),
    empty = list(numeric(0), "''")
  )
  for (nm in names(bad_bound)) {
    iso_bad(
      paste0("min_", nm),
      list(min = bad_bound[[nm]][[1L]], max = 2012),
      paste0(" has min ", bad_bound[[nm]][[2L]], ". min MUST be one whole")
    )
    iso_bad(
      paste0("max_", nm),
      list(min = 2008, max = bad_bound[[nm]][[1L]]),
      paste0(" has max ", bad_bound[[nm]][[2L]], ". max MUST be one whole")
    )
  }
  iso_bad(
    "min_above_max",
    list(min = 2012, max = 2008),
    " has min 2012 above max 2008. Write the earlier ISO year in min."
  )
  iso_bad(
    "below_global",
    list(min = 2004, max = 2010),
    paste0(
      "has the range 2004 to 2010, which is not inside ",
      "inclusion_criteria$isoyears (2005 to 2020)."
    )
  )
  iso_bad(
    "above_global",
    list(min = 2010, max = 2021),
    "has the range 2010 to 2021, which is not inside"
  )
  iso_bad(
    "no_global",
    list(min = 2008, max = 2012),
    "inside inclusion_criteria$isoyears (<missing>).",
    global = NULL
  )
  iso_bad(
    "global_one",
    list(min = 2008, max = 2012),
    "inside inclusion_criteria$isoyears (2005).",
    global = 2005
  )
  iso_bad(
    "global_three",
    list(min = 2008, max = 2012),
    "inside inclusion_criteria$isoyears (2005 to 2010 to 2020).",
    global = c(2005, 2010, 2020)
  )
  iso_bad(
    "global_na",
    list(min = 2008, max = 2012),
    "missing value where TRUE/FALSE needed",
    global = c(NA, 2020)
  )
  iso_bad(
    "n_seen_na",
    list(min = 2008, max = 2012),
    "missing value where TRUE/FALSE needed",
    n_seen = NA
  )

  # ---- The synthetic inputs of .overview_cuts() ----------------------------
  # As test-feasibility-overview.R does, each fixture replaces
  # .minimum_events_wide() and .enrollment_label() for the call. The table of
  # the replacement holds one row per outcome and comparison, and names the
  # outcome on the first row of the outcome only. A cell reads the `n` of
  # the record of the ETT in year 1, and "-" in year 2.
  cuts_wide <- function(plan, records) {
    ett <- plan$ett
    enr <- unique(ett$enrollment_id)
    rows <- list()
    for (o in unique(ett$outcome)) {
      for (k in seq_along(enr)) {
        id <- ett$ett_id[ett$enrollment_id == enr[k] & ett$outcome == o]
        rec <- if (length(id)) records[[id[1L]]] else NULL
        n <- if (is.list(rec) && !is.null(rec$n)) as.character(rec$n) else "-"
        rows[[length(rows) + 1L]] <- data.frame(
          Outcome = if (k == 1L) o else NA_character_,
          `#` = k,
          Comparison = enr[k],
          `1 year` = n,
          `2 years` = "-",
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      }
    }
    tab <- if (length(rows)) {
      do.call(rbind, rows)
    } else {
      data.frame(
        Outcome = character(),
        `#` = integer(),
        Comparison = character(),
        `1 year` = character(),
        check.names = FALSE
      )
    }
    yn <- tab
    for (y in setdiff(names(tab), c("Outcome", "#", "Comparison"))) {
      yn[[y]] <- ifelse(tab[[y]] == "-", "-", "Y")
    }
    return(list(cut = tab, yn = yn))
  }
  cuts_label <- function(plan, eid) {
    return(paste("Comparison", eid))
  }
  cuts_rec <- list(
    mocks = list(
      "swereg::.minimum_events_wide" = cuts_wide,
      "swereg::.enrollment_label" = cuts_label
    )
  )
  cuts_ett <- data.frame(
    ett_id = c("E1", "E2", "E3", "E4", "E5", "E6"),
    enrollment_id = c("01", "01", "02", "02", "03", "03"),
    outcome = c("Death", "Stroke", "Death", "Stroke", "Death", "Stroke"),
    stringsAsFactors = FALSE
  )
  cuts_spec <- list(
    enrollments = list(
      list(id = "01"),
      list(id = "02", minimum_events_rule_exempt = TRUE),
      list(id = "03"),
      list(id = "04")
    ),
    subgroups = list(
      list(name = "Sex", implementation = list(variable = "sex")),
      list(implementation = list(variable = "age_group"))
    )
  )
  cuts_plan <- list(ett = cuts_ett, spec = cuts_spec)
  sex <- function(f, m) {
    return(list(sex = list(F = list(n = f), M = list(n = m))))
  }
  cuts_records <- list(
    E1 = list(n = 12, subgroups = sex(5, 7)),
    E2 = list(n = 3, subgroups = c(sex(1, 2), list(age_group = list(
      young = list(n = 1)
    )))),
    E3 = list(n = 25, subgroups = sex(10, 15)),
    E4 = list(n = 0),
    E5 = "not a record",
    E6 = list(subgroups = list())
  )
  missing_level <- ns$.SUBGROUP_MISSING_LEVEL
  cuts_ok <- function(tag, a, check) {
    syn("cuts", tag, "ok", a, check, rec = cuts_rec)
  }
  cuts_ok(
    "no_subgroups",
    list(
      plan = cuts_plan,
      records = lapply(cuts_records, function(x) {
        if (is.list(x)) x$subgroups <- NULL
        return(x)
      })
    ),
    function(v, a) {
      identical(v$ids, c("01", "02", "03")) &&
        identical(
          unname(v$names),
          c("Comparison 01", "Comparison 02 (exempt)", "Comparison 03")
        ) &&
        identical(v$outcomes, c("Death", "Stroke")) &&
        identical(v$cut$Death[, 1L], c("12", "25", "-")) &&
        identical(v$cut$Stroke[, 1L], c("3", "0", "-")) &&
        !any(v$missing)
    }
  )
  cuts_ok(
    "subgroups",
    list(plan = cuts_plan, records = cuts_records),
    function(v, a) {
      identical(
        v$ids,
        c("01", "", "", "", "02", "", "", "03")
      ) &&
        identical(
          unname(v$names)[2:4],
          c(
            "Comparison 01 | Sex: F",
            "Comparison 01 | Sex: M",
            "Comparison 01 | age_group: young"
          )
        ) &&
        identical(v$cut$Death[2:3, 1L], c("5", "7")) &&
        identical(v$cut$Stroke[2:4, 1L], c("1", "2", "1")) &&
        identical(v$cut$Death[6:7, 1L], c("10", "15"))
    }
  )
  sc <- data.table::data.table(
    variable = c("sex", "sex", "sex"),
    level = c("F", "M", missing_level)
  )
  cuts_ok(
    "missing_level",
    list(
      plan = cuts_plan,
      records = cuts_records,
      subgroup_counts = list(`01` = sc, `03` = sc)
    ),
    function(v, a) {
      identical(
        v$missing,
        c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE)
      ) &&
        identical(unname(v$cut$Death[4L, ]), c("n/a", "n/a")) &&
        identical(v$names[[4L]], "Comparison 01 | Sex: missing")
    }
  )
  cuts_ok(
    "missing_level_data_frame",
    list(
      plan = cuts_plan,
      records = cuts_records,
      subgroup_counts = list(`01` = as.data.frame(sc))
    ),
    function(v, a) !any(v$missing)
  )
  cuts_ok(
    "missing_level_other_variable",
    list(
      plan = cuts_plan,
      records = cuts_records,
      subgroup_counts = list(`01` = data.table::data.table(
        variable = "age",
        level = missing_level
      ))
    ),
    function(v, a) !any(v$missing)
  )
  # The level F of sex in comparison 03 reads the cuts of the level that
  # comparison 01 built.
  cuts_ok(
    "level_shared",
    list(
      plan = list(ett = cuts_ett[c(1L, 5L), ], spec = cuts_spec),
      records = list(
        E1 = list(n = 4, subgroups = sex(1, 3)),
        E5 = list(n = 9, subgroups = sex(2, 7))
      )
    ),
    function(v, a) {
      identical(v$ids, c("01", "", "", "03", "", "")) &&
        identical(v$cut$Death[, 1L], c("4", "1", "3", "9", "2", "7"))
    }
  )
  # Enrollment 05 has ETTs but no spec entry, so its row comes last.
  extra_ett <- rbind(
    cuts_ett,
    data.frame(
      ett_id = "E7",
      enrollment_id = "05",
      outcome = "Death",
      stringsAsFactors = FALSE
    )
  )
  cuts_ok(
    "enrollment_not_in_spec",
    list(
      plan = list(ett = extra_ett[c(7L, 1L, 2L), ], spec = cuts_spec),
      records = list(E7 = list(n = 6), E1 = list(n = 2))
    ),
    function(v, a) identical(v$ids, c("01", "05"))
  )
  cuts_ok(
    "no_records",
    list(plan = cuts_plan, records = list()),
    function(v, a) {
      identical(v$ids, c("01", "02", "03")) &&
        all(v$cut$Death[, 1L] == "-")
    }
  )
  cuts_ok(
    "no_ett",
    list(plan = list(ett = cuts_ett[0L, ], spec = cuts_spec), records = list()),
    function(v, a) {
      identical(v$ids, character(0)) && length(v$outcomes) == 0L
    }
  )
  syn(
    "cuts",
    "missing_records",
    "error",
    list(plan = cuts_plan),
    must = "argument \"records\" is missing, with no default",
    rec = cuts_rec
  )

  # ---- The recorded templates of the derived fixtures ----------------------
  # A derived fixture reads a recorded call again, so each fixture gets its
  # own copy of the arguments, and changes one input. `template()` returns
  # the first recorded call of `kind`, in index order, for which `keep`
  # holds.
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

  # ---- The synthetic inputs of .tteplan_add_spec_etts() --------------------
  # The template: a call that added the ETTs of two enrollments, one outcome
  # and two follow-ups, with subgroups and a feasibility horizon.
  etts_f <- template("etts", function(r, z) {
    s <- r$args$spec
    z$ok &&
      length(s$enrollments) == 2L &&
      length(s$outcomes) == 1L &&
      length(s$follow_up) == 2L &&
      length(s$subgroups) >= 1L &&
      !is.null(s$feasibility_follow_up_weeks)
  })
  etts_args <- function(change = identity) {
    a <- fresh(etts_f)$args
    a$spec <- change(a$spec)
    return(a)
  }
  etts_ok <- function(tag, change, check) {
    syn("etts", tag, "ok", etts_args(change), check)
  }
  n_ett <- function(v) {
    return(if (is.null(v$ett)) 0L else nrow(v$ett))
  }
  etts_ok(
    "template",
    identity,
    function(v, a) n_ett(v) == 6L && sum(v$ett$feasibility_horizon) == 2L
  )
  etts_ok(
    "no_feasibility",
    function(s) {
      s$feasibility_follow_up_weeks <- NULL
      return(s)
    },
    function(v, a) n_ett(v) == 4L && !any(v$ett$feasibility_horizon)
  )
  etts_ok(
    "no_subgroups",
    function(s) {
      s$subgroups <- NULL
      return(s)
    },
    function(v, a) n_ett(v) == 6L && all(lengths(v$ett$subgroup_vars) == 0L)
  )
  etts_ok(
    "two_outcomes",
    function(s) {
      s$outcomes <- c(s$outcomes, s$outcomes)
      s$outcomes[[2L]]$name <- "Second outcome"
      return(s)
    },
    function(v, a) n_ett(v) == 12L
  )
  # With no outcome the plan holds no ETT table, and the treatment columns
  # cannot be set.
  syn(
    "etts",
    "no_outcomes",
    "error",
    etts_args(function(s) {
      s$outcomes <- list()
      return(s)
    }),
    must = "Check that is.data.table(DT) == TRUE."
  )
  etts_ok(
    "no_enrollments",
    function(s) {
      s$enrollments <- list()
      return(s)
    },
    function(v, a) n_ett(v) == 0L
  )
  # Both follow-ups name only the first enrollment, so the second has no
  # horizon but the feasibility horizon.
  etts_ok(
    "only_enrollments",
    function(s) {
      for (i in seq_along(s$follow_up)) {
        s$follow_up[[i]]$only_enrollments <- list(s$enrollments[[1L]]$id)
      }
      s$feasibility_follow_up_weeks <- NULL
      return(s)
    },
    function(v, a) {
      n_ett(v) == 2L &&
        all(v$ett$enrollment_id == a$spec$enrollments[[1L]]$id)
    }
  )
  # A part-year horizon of 78 weeks adds the ETT of 104 weeks last.
  etts_ok(
    "part_year",
    function(s) {
      s$follow_up <- list(list(label = "18 months", weeks = 78L))
      s$feasibility_follow_up_weeks <- NULL
      return(s)
    },
    function(v, a) {
      identical(v$ett$follow_up, c(78L, 78L, 104L, 104L))
    }
  )
  # The last age_range entry gives the age group.
  etts_ok(
    "two_age_ranges",
    function(s) {
      ai <- s$enrollments[[1L]]$additional_inclusion
      extra <- ai[[1L]]
      extra$min <- 60
      extra$max <- 70
      s$enrollments[[1L]]$additional_inclusion <- c(ai, list(extra))
      return(s)
    },
    function(v, a) {
      first <- v$ett$enrollment_id == a$spec$enrollments[[1L]]$id
      all(v$ett$age_group[first] == "60_70") &&
        all(unlist(v$ett$age_min[first]) == 60)
    }
  )
  etts_ok(
    "treatment_impl",
    function(s) {
      impl <- s$enrollments[[2L]]$treatment$implementation
      impl$comparator_to_intervention_ratio <- 3
      impl$seed <- 99L
      s$enrollments[[2L]]$treatment$implementation <- impl
      return(s)
    },
    function(v, a) {
      second <- v$ett$enrollment_id == a$spec$enrollments[[2L]]$id
      all(v$ett$seed[second] == 99L) &&
        all(v$ett$comparator_to_intervention_ratio[second] == 3)
    }
  )
  no_age <- function(s) {
    ai <- s$enrollments[[2L]]$additional_inclusion
    keep <- !vapply(ai, function(x) identical(x$type, "age_range"), TRUE)
    s$enrollments[[2L]]$additional_inclusion <- ai[keep]
    return(s)
  }
  syn(
    "etts",
    "no_age_range",
    "error",
    etts_args(no_age),
    must = "' has no age_range in additional_inclusion"
  )
  syn(
    "etts",
    "no_additional_inclusion",
    "error",
    etts_args(function(s) {
      s$enrollments[[1L]]$additional_inclusion <- NULL
      return(s)
    }),
    must = "' has no age_range in additional_inclusion"
  )
  # The age check comes before the horizon check, so an enrollment with no
  # horizon still stops.
  syn(
    "etts",
    "no_age_range_no_horizon",
    "error",
    etts_args(function(s) {
      s <- no_age(s)
      for (i in seq_along(s$follow_up)) {
        s$follow_up[[i]]$only_enrollments <- list(s$enrollments[[1L]]$id)
      }
      s$feasibility_follow_up_weeks <- NULL
      return(s)
    }),
    must = "' has no age_range in additional_inclusion"
  )
  syn(
    "etts",
    "missing_spec",
    "error",
    list(plan = fresh(etts_f)$args$plan),
    must = "argument \"spec\" is missing, with no default"
  )

  # ---- The synthetic inputs of .tte_coverage_raw() -------------------------
  # The template: a recorded plan whose spec reads an outcome, a treatment
  # column by level and the three event columns of helper-sparse_rule.R. A
  # fixture plan is a list, as in test-feasibility-coverage.R. The spec
  # gains a rare-condition rule with min_n 10 over the three confounders.
  cov_f <- template("cov", function(r, z) {
    tab <- ns$.tte_spec_columns(r$args$plan$spec)
    all(c("osd_rare_a", "osd_rare_b", "osd_common", "rd_tx") %in% tab$column)
  })
  cov_spec0 <- fresh(cov_f)$args$plan$spec
  cov_tab <- ns$.tte_spec_columns(cov_spec0)
  cand <- unique(cov_tab$variable[cov_tab$column %in% c(
    "osd_rare_a",
    "osd_rare_b",
    "osd_common"
  )])
  cov_spec <- cov_spec0
  cov_spec$rare_condition_rule <- list(min_n = 10, candidates = as.list(cand))
  var_of <- function(col) {
    return(cov_tab$variable[match(col, cov_tab$column)])
  }
  outcome_col <- cov_tab$column[cov_tab$role == "Outcome"][1L]
  # The outcome is absent, `rd_tx=treated` is rare and `rd_tx=control` is
  # not in the summary, so it reads 0. rd_age_continuous is not counted.
  sc_of <- function(common = 50) {
    out <- data.table::data.table(
      column_name = c(
        outcome_col,
        "rd_tx=treated",
        "osd_rare_a",
        "osd_rare_b",
        "osd_common"
      ),
      n_persons_with = c(0, 3, 2, 0, common)
    )
    return(out[!is.na(out$n_persons_with)])
  }
  t1 <- as.POSIXct("2026-01-02 03:04:05", tz = "UTC")
  t2 <- as.POSIXct("2026-02-03 04:05:06", tz = "UTC")
  cov_plan <- function(spec = cov_spec, frozen = NULL, study = NULL,
                       dec = NULL) {
    return(list(
      spec = spec,
      skeleton_summary = frozen,
      registrystudy = study,
      sparse_decision = dec
    ))
  }
  rule_of <- function(v, col) {
    return(unique(v$table$rare_rule[v$table$column == col]))
  }
  flags <- ns$.COVERAGE_FLAGS
  cov_ok <- function(tag, a, check) {
    syn("cov", tag, "ok", a, check)
  }
  cov_ok(
    "columns_given",
    list(plan = cov_plan(), summary_columns = sc_of()),
    function(v, a) {
      tb <- v$table
      identical(v$source, "") &&
        is.na(v$built_at) &&
        all(tb$flag[tb$column == outcome_col] == flags[["absent"]]) &&
        identical(tb$n_persons[tb$level %in% "control"][1L], 0) &&
        all(is.na(tb$n_persons[tb$column == "rd_age_continuous"])) &&
        all(tb$flag[tb$column == "rd_age_continuous"] == "") &&
        all(tb$flag[tb$column == "osd_rare_a"] == flags[["rare"]]) &&
        all(tb$flag[tb$column == "osd_common"] == "") &&
        identical(
          rule_of(v, "osd_rare_b"),
          "Becomes an exclusion that removes nobody"
        ) &&
        identical(
          rule_of(v, "osd_rare_a"),
          "Certain exclusion: fewer than 10 persons in the whole dataset"
        ) &&
        identical(
          rule_of(v, "osd_common"),
          "Decided at s1b from the eligible population"
        ) &&
        all(v$table$rare_rule[v$table$column == outcome_col] == "")
    }
  )
  cov_ok(
    "count_missing",
    list(plan = cov_plan(), summary_columns = sc_of(common = NA)),
    function(v, a) {
      identical(
        rule_of(v, "osd_common"),
        "Decided at s1b from the eligible population"
      ) &&
        all(is.na(v$table$n_persons[v$table$column == "osd_common"]))
    }
  )
  cov_ok(
    "no_rule",
    list(plan = cov_plan(spec = cov_spec0), summary_columns = sc_of()),
    function(v, a) all(v$table$rare_rule == "")
  )
  dec <- data.table::data.table(
    variable = c(var_of("osd_common"), "other"),
    decision = c("adjusted", "excluded")
  )
  cov_ok(
    "decision",
    list(plan = cov_plan(dec = dec), summary_columns = sc_of()),
    function(v, a) {
      identical(
        rule_of(v, "osd_common"),
        "Decided at s1b from the eligible population; s1b decision: adjusted"
      ) &&
        identical(
          rule_of(v, "osd_rare_b"),
          "Becomes an exclusion that removes nobody"
        )
    }
  )
  cov_ok(
    "decision_data_frame",
    list(plan = cov_plan(dec = as.data.frame(dec)), summary_columns = sc_of()),
    function(v, a) {
      identical(
        rule_of(v, "osd_common"),
        "Decided at s1b from the eligible population"
      )
    }
  )
  frozen <- function(complete = TRUE, built = t1) {
    return(list(columns = sc_of(), built_at = built, is_complete = complete))
  }
  live <- function(built = t2, columns = sc_of(common = 70)) {
    return(list(
      summary = list(columns = columns, meta = list(built_at = built))
    ))
  }
  froze <- "From the skeleton summary that s1 froze"
  cov_ok(
    "frozen",
    list(plan = cov_plan(frozen = frozen())),
    function(v, a) {
      identical(v$source, froze) &&
        identical(v$built_at, t1) &&
        all(v$table$n_persons[v$table$column == "osd_common"] == 50)
    }
  )
  cov_ok(
    "frozen_incomplete",
    list(plan = cov_plan(frozen = frozen(complete = FALSE))),
    function(v, a) {
      identical(
        v$source,
        paste0(
          froze,
          ". That summary was incomplete when s1 froze it: a reclean was ",
          "running, so some counts may be missing"
        )
      )
    }
  )
  cov_ok(
    "frozen_newer_live",
    list(plan = cov_plan(frozen = frozen(), study = live())),
    function(v, a) {
      identical(
        v$source,
        paste0(
          froze,
          ". A newer summary is on disk, built ",
          format(t2, "%Y-%m-%d %H:%M"),
          ": a reclean ran after s1, so these counts may not match the ",
          "current skeletons"
        )
      ) &&
        all(v$table$n_persons[v$table$column == "osd_common"] == 50)
    }
  )
  cov_ok(
    "frozen_incomplete_newer_live",
    list(plan = cov_plan(frozen = frozen(complete = FALSE), study = live())),
    function(v, a) {
      grepl("incomplete when s1 froze it", v$source, fixed = TRUE) &&
        grepl("A newer summary is on disk", v$source, fixed = TRUE)
    }
  )
  cov_ok(
    "frozen_older_live",
    list(plan = cov_plan(frozen = frozen(built = t2), study = live(t1))),
    function(v, a) identical(v$source, froze)
  )
  cov_ok(
    "frozen_no_time",
    list(plan = cov_plan(frozen = frozen(built = NULL), study = live())),
    function(v, a) identical(v$source, froze) && is.na(v$built_at)
  )
  cov_ok(
    "live_only",
    list(plan = cov_plan(study = live())),
    function(v, a) {
      identical(v$source, "From the live skeleton summary: s1 froze none") &&
        identical(v$built_at, t2) &&
        all(v$table$n_persons[v$table$column == "osd_common"] == 70)
    }
  )
  cov_ok(
    "live_no_meta",
    list(plan = cov_plan(study = list(summary = list(columns = sc_of())))),
    function(v, a) is.na(v$built_at) && !is.null(v$table)
  )
  cov_ok(
    "live_not_list",
    list(plan = cov_plan(study = list(summary = "x"))),
    function(v, a) is.null(v$table) && identical(v$source, "")
  )
  cov_ok(
    "live_no_columns",
    list(plan = cov_plan(
      study = list(summary = list(meta = list(built_at = t2)))
    )),
    function(v, a) is.null(v$table) && is.na(v$built_at)
  )
  cov_ok(
    "nothing",
    list(plan = cov_plan()),
    function(v, a) {
      is.null(v$table) && identical(v$source, "") && is.na(v$built_at)
    }
  )
  # A study that is an environment: the summary binding stops, or holds a
  # summary.
  stops <- new.env()
  makeActiveBinding("summary", function() stop("no summary"), stops)
  cov_ok(
    "study_env_stops",
    list(plan = cov_plan(study = stops)),
    function(v, a) is.null(v$table)
  )
  holds <- new.env()
  assign("summary", live()$summary, envir = holds)
  cov_ok(
    "study_env_holds",
    list(plan = cov_plan(study = holds)),
    function(v, a) identical(v$built_at, t2)
  )
  cov_ok(
    "empty_spec",
    list(plan = cov_plan(spec = list(), frozen = frozen())),
    function(v, a) {
      is.null(v$table) && identical(v$source, froze) &&
        identical(v$built_at, t1)
    }
  )
  syn(
    "cov",
    "missing_plan",
    "error",
    list(summary_columns = sc_of()),
    must = "argument \"plan\" is missing, with no default"
  )

  # ---- The synthetic inputs of .tte_est_survival_curve() -------------------
  # The template: a recorded call that returned a curve, on a trial with a
  # logical treatment.
  surv_f <- template("surv", function(r, z) {
    s <- r$args$self
    z$ok && is.logical(s$data[[s$design$treatment_var]])
  })
  # The arguments of the template, with no plot, and `change` applied to a
  # copy of the data.
  surv_args <- function(change = NULL, ...) {
    a <- fresh(surv_f)$args
    a$save_path <- NULL
    if (!is.null(change)) {
      d <- data.table::copy(a$self$data)
      a$self$data <- change(d, a$self$design)
    }
    over <- list(...)
    for (nm in names(over)) {
      a[nm] <- list(over[[nm]])
    }
    return(a)
  }
  set_col <- function(col, value) {
    return(function(d, des) {
      col <- if (col == "<tvar>") des$treatment_var else col
      # A full column replaces the column with its own type.
      data.table::set(
        d,
        j = col,
        value = if (!is.null(value)) rep(value, nrow(d))
      )
      return(d)
    })
  }
  surv_w <- fresh(surv_f)$args$weight_col
  is_curve <- function(v, a) {
    data.table::is.data.table(v) && "surv" %in% names(v) && nrow(v) > 0L
  }
  surv_ok <- function(tag, a, check = is_curve) {
    syn("surv", tag, "ok", a, check)
  }
  surv_bad <- function(tag, a, must, rec = NULL) {
    syn("surv", tag, "error", a, must = must, rec = rec)
  }
  surv_ok("no_plot", surv_args())
  surv_ok(
    "plot_png",
    surv_args(save_path = "curve.png"),
    function(v, a) is_curve(v, a) && "group" %in% names(v)
  )
  surv_ok(
    "plot_cumulative_failure",
    surv_args(
      save_path = "cif.png",
      scale = "cumulative_failure",
      title = "A title",
      subtitle = "A subtitle",
      ylim = c(0, 0.5),
      arm_labels = c(intervention = "Drug", comparator = "No drug")
    ),
    function(v, a) all(v$group %in% c("Drug", "No drug"))
  )
  # The template with an integer 0/1 treatment.
  int_arm <- function(d, des) {
    data.table::set(
      d,
      j = des$treatment_var,
      value = as.integer(d[[des$treatment_var]])
    )
    return(d)
  }
  surv_ok(
    "integer_treatment_plot",
    surv_args(int_arm, save_path = "int01.png"),
    function(v, a) is_curve(v, a) && "group" %in% names(v)
  )
  # The comparator rows stop at the first time, so the comparator has no
  # risk set later. Its hazard reads NA and its survival carries forward.
  short_cmp <- function(d, des) {
    tv <- d[[des$treatment_var]]
    first <- min(d[[des$tstop_var]])
    return(d[tv | d[[des$tstop_var]] == first])
  }
  surv_ok(
    "comparator_runs_out",
    surv_args(short_cmp),
    function(v, a) anyNA(v$hazard) && !anyNA(v$surv)
  )
  surv_bad(
    "person_week_level",
    {
      a <- surv_args()
      a$self$data_level <- "person_week"
      a
    },
    "survival_curve() requires trial level data."
  )
  surv_bad(
    "bad_scale",
    surv_args(scale = "hazard"),
    "'arg' should be one of"
  )
  surv_bad(
    "no_weight_col",
    surv_args(weight_col = "nope"),
    "weight_col 'nope' not found in data"
  )
  surv_bad(
    "no_event",
    surv_args(set_col("event", NULL)),
    "'event' column not found. Run $s4_prepare_for_analysis() first."
  )
  bad_w <- list(
    na = NA_real_,
    negative = -1,
    inf = Inf,
    character = "1"
  )
  for (nm in names(bad_w)) {
    surv_bad(
      paste0("weight_", nm),
      surv_args(set_col(surv_w, bad_w[[nm]])),
      "' must be numeric, finite, non-missing and non-negative"
    )
  }
  surv_bad(
    "event_na",
    surv_args(set_col("event", NA_integer_)),
    "'event' must be a non-missing 0/1 indicator"
  )
  surv_bad(
    "event_two",
    surv_args(set_col("event", 2L)),
    "'event' must be a non-missing 0/1 indicator"
  )
  surv_bad(
    "treatment_na",
    surv_args(function(d, des) {
      data.table::set(d, i = 1L, j = des$treatment_var, value = NA)
      return(d)
    }),
    "' must be non-missing"
  )
  surv_bad(
    "one_arm",
    surv_args(set_col("<tvar>", TRUE)),
    "' must have both arms; the data has only TRUE"
  )
  surv_bad(
    "zero_weights",
    surv_args(set_col(surv_w, 0)),
    "weighted risk set (sum of weights) is <= 0 in an arm-period"
  )
  # No panel puts an event at a time with no row at risk, because the row of
  # the event is at risk at that time. The replacement risk sets do.
  empty_risk <- function(...) {
    return(data.table::data.table(
      arm = c(FALSE, TRUE),
      time = c(4L, 4L),
      at_risk = c(1, 0),
      n_persons_at_risk = c(1L, 0L),
      events = c(0, 1)
    ))
  }
  surv_bad(
    "event_at_empty_risk_set",
    surv_args(),
    "an event falls at a time whose risk set is empty",
    rec = list(mocks = list("swereg::.tte_span_risk_sets" = empty_risk))
  )
  surv_bad(
    "plot_character_treatment",
    surv_args(
      function(d, des) {
        tv <- d[[des$treatment_var]]
        data.table::set(
          d,
          j = des$treatment_var,
          value = ifelse(tv, "drug", "none")
        )
        return(d)
      },
      save_path = "chr.png"
    ),
    "plotting requires a logical (or 0/1) '"
  )
  syn(
    "surv",
    "missing_weight_col",
    "error",
    list(self = fresh(surv_f)$args$self),
    must = "argument \"weight_col\" is missing, with no default"
  )

  # ---- The synthetic inputs of .process_one_batch() ------------------------
  # Each fixture reads a recorded call again, with the files that call read,
  # and changes one input. Two templates: a first build of a batch with no
  # trim and no randvars step, and a batch whose skeleton and meta were up to
  # date, with a randvars step.
  pob_files <- function(r) {
    return(basename(r$extra$disk$files))
  }
  pob_build_f <- template("pob", function(r, z) {
    s <- r$args$study
    z$ok &&
      inherits(z$value, "Skeleton") &&
      !any(startsWith(pob_files(r), "skeleton_")) &&
      is.null(s$trim_fn) &&
      length(s$randvars_fns) == 0L
  })
  pob_fast_f <- template("pob", function(r, z) {
    z$ok &&
      is.null(z$value) &&
      any(startsWith(pob_files(r), "skeleton_")) &&
      any(startsWith(pob_files(r), "meta_")) &&
      length(r$args$study$randvars_fns) >= 1L
  })
  # The arguments and the record of a template. `change` changes the
  # arguments, `files` the record of the files.
  pob_fix <- function(f, change = identity, files = identity) {
    r <- fresh(f)
    r$extra$disk <- files(r$extra$disk)
    r$extra$pattern <- pattern_of("pob", r$args)
    r$extra$pid <- as.integer(sub("_.*$", "", f))
    return(list(a = change(r$args), rec = r$extra))
  }
  pob_ok <- function(tag, x, check) {
    syn("pob", tag, "ok", x$a, check, rec = x$rec)
  }
  pob_bad <- function(tag, x, must) {
    syn("pob", tag, "error", x$a, must = must, rec = x$rec)
  }
  is_sk <- function(v, a) inherits(v, "Skeleton")
  with_fw <- function(fw) {
    return(function(a) {
      # The wrapper calls the framework of the template. Take it before the
      # assignment, so the wrapper does not call itself.
      old <- a$study$framework_fn
      force(old)
      a$study$framework_fn <- fw(old)
      return(a)
    })
  }
  pob_bad(
    "framework_not_table",
    pob_fix(pob_build_f, with_fw(function(f0) {
      return(function(bd, study) list(a = 1))
    })),
    "framework_fn must return a data.table; got list for batch "
  )
  removals <- data.table::data.table(
    step = "age",
    persons_removed = 1L,
    person_weeks_removed = 2L,
    persons_after = 3L,
    person_weeks_after = 4L
  )
  pob_ok(
    "framework_removals",
    pob_fix(pob_build_f, with_fw(function(f0) {
      force(f0)
      return(function(bd, study) {
        x <- f0(bd, study)
        data.table::setattr(x, "framework_removals", removals)
        return(x)
      })
    })),
    function(v, a) {
      is_sk(v, a) && is.null(attr(v$data, "framework_removals", exact = TRUE))
    }
  )
  pob_bad(
    "framework_removals_bad",
    pob_fix(pob_build_f, with_fw(function(f0) {
      force(f0)
      return(function(bd, study) {
        x <- f0(bd, study)
        data.table::setattr(x, "framework_removals", list(step = "age"))
        return(x)
      })
    })),
    "framework_fn attached a `framework_removals` attribute"
  )
  with_trim <- function(trim) {
    return(function(a) {
      a$study$trim_fn <- trim
      return(a)
    })
  }
  pob_bad(
    "trim_not_table",
    pob_fix(pob_build_f, with_trim(function(d, bd, study) "x")),
    "trim_fn must return a data.table; got character for batch "
  )
  pob_ok(
    "trim_rows",
    pob_fix(pob_build_f, with_trim(function(d, bd, study) {
      return(d[seq_len(min(2L, nrow(d)))])
    })),
    function(v, a) is_sk(v, a) && nrow(v$data) <= 2L
  )
  # An up-to-date batch, with a population spec that its meta does not
  # hold: the meta-only refresh.
  new_spec <- function(a) {
    a$study$population_by_specs <- c(
      a$study$population_by_specs,
      list("isoyear")
    )
    return(a)
  }
  pob_ok("refresh_spec", pob_fix(pob_fast_f, new_spec), is_sk)
  no_skeleton <- function(d) {
    keep <- !startsWith(basename(d$files), "skeleton_")
    d$files <- d$files[keep]
    d$stored <- d$stored[keep]
    return(d)
  }
  pob_bad(
    "refresh_no_skeleton",
    pob_fix(pob_fast_f, new_spec, no_skeleton),
    " but skeleton file is missing on disk."
  )
  # An up-to-date batch whose meta holds no randvars counts: the meta-only
  # refresh as well. The changed meta is a new file in the replay directory.
  # `meta$randvars_counts` partially matches `randvars_counts_skipped`, so
  # the refresh needs both fields gone. With only the first gone, the batch
  # reads as up to date.
  drop_meta <- function(fields, name) {
    return(function(d) {
      k <- which(startsWith(basename(d$files), "meta_"))
      meta <- qs2::qs_read(file.path(rec_dir, d$stored[k]))
      for (fd in fields) {
        meta[[fd]] <- NULL
      }
      path <- file.path(replay_dir, name)
      qs2::qs_save(meta, path)
      d$stored[k] <- path
      return(d)
    })
  }
  pob_ok(
    "refresh_counts",
    pob_fix(
      pob_fast_f,
      files = drop_meta(
        c("randvars_counts", "randvars_counts_skipped"),
        "pob_meta_no_counts.qs2"
      )
    ),
    is_sk
  )
  pob_ok(
    "counts_partial_match",
    pob_fix(
      pob_fast_f,
      files = drop_meta("randvars_counts", "pob_meta_skipped_only.qs2")
    ),
    function(v, a) is.null(v)
  )
  # A changed framework hash, trim hash or phase order rebuilds the base.
  pob_ok(
    "rebuild_framework_hash",
    pob_fix(pob_fast_f, function(a) {
      a$framework_hash <- "changed"
      return(a)
    }),
    function(v, a) is_sk(v, a) && identical(v$framework_fn_hash, "changed")
  )
  pob_ok(
    "rebuild_trim_hash",
    pob_fix(pob_fast_f, function(a) {
      a$trim_hash <- "changed"
      return(a)
    }),
    function(v, a) is_sk(v, a) && identical(v$trim_fn_hash, "changed")
  )
  pob_ok(
    "rebuild_phase_order",
    pob_fix(pob_fast_f, function(a) {
      a$phase_order <- rev(c(a$phase_order, "changed"))
      return(a)
    }),
    function(v, a) is_sk(v, a) && identical(v$phase_order, a$phase_order)
  )
  # A changed randvars hash: no rebuild, the randvars step runs again.
  pob_ok(
    "randvars_hash",
    pob_fix(pob_fast_f, function(a) {
      a$randvars_hashes[] <- "changed"
      return(a)
    }),
    is_sk
  )
  syn(
    "pob",
    "missing_study",
    "error",
    list(i = 1L),
    must = "argument \"study\" is missing, with no default"
  )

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
tmp <- tempfile("cc36_golden_r2_")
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
  # The probe copy of the baseline tree. `probe` adds one statement after the
  # only line of `file` that starts the header of the function.
  probe_root <- file.path(tmp, "probe")
  dir.create(probe_root)
  stopifnot(file.copy(
    list.files(base_root, full.names = TRUE, all.files = TRUE, no.. = TRUE),
    probe_root,
    recursive = TRUE
  ))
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
    # A copy of every file in the existing directories of `cands` whose name
    # matches `pattern`, into the directory `store`. Returns the directories
    # that exist, and for each copied file its path and its stored name.
    .cc36_disk <- function(cands, pattern, store) {
      cands <- unique(as.character(cands))
      dirs <- cands[dir.exists(cands)]
      files <- character()
      for (d in dirs) {
        files <- c(files, list.files(d, pattern = pattern, full.names = TRUE))
      }
      files <- unique(files)
      stored <- sprintf("%03d", seq_along(files))
      if (length(files)) {
        dir.create(store)
        ok <- file.copy(files, file.path(store, stored))
        if (!all(ok)) {
          stop("cc36 probe: cannot copy ", files[!ok][1])
        }
      }
      return(list(
        candidates = cands,
        dirs = dirs,
        files = files,
        stored = file.path(basename(store), stored)
      ))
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
        mocks = .cc36_mocks()
      )
      disk <- NULL
      if (identical(kind, "pob")) {
        cands <- tryCatch(
          c(
            a$study$data_rawbatch_cp$candidates,
            a$study$data_skeleton_cp$candidates
          ),
          error = function(e) NULL
        )
        disk <- list(
          cands = cands,
          pattern = sprintf("(^|_)%05d(_|[.])", as.integer(a$i))
        )
      }
      if (identical(kind, "cov") && is.null(a$summary_columns)) {
        cands <- tryCatch(
          {
            s <- a$plan$registrystudy
            if (is.environment(s)) s$data_skeleton_cp$candidates
          },
          error = function(e) NULL
        )
        disk <- list(cands = cands, pattern = "^summary[.]qs2$")
      }
      if (!is.null(disk)) {
        extra$disk <- .cc36_disk(
          disk$cands,
          disk$pattern,
          paste0(id, "_disk")
        )
      }
      # The arguments that the call can change by reference, for the end
      # record.
      refs <- a[vapply(
        a,
        function(v) is.environment(v) || data.table::is.data.table(v),
        TRUE
      )]
      .cc36_state[[id]] <- list(refs = refs, disk = disk)
      saveRDS(
        list(kind = kind, args = a, extra = extra),
        paste0(id, "_call.rds")
      )
      do.call(
        on.exit,
        list(
          bquote(.cc36_done(
            .(id),
            .(kind),
            returnValue("cc36-abnormal"),
            .(if (identical(kind, "surv")) quote(save_path))
          )),
          TRUE
        ),
        envir = env
      )
      return(invisible(NULL))
    }
    .cc36_done <- function(id, kind, value, save_path = NULL) {
      ok <- !identical(value, "cc36-abnormal")
      st <- .cc36_state[[id]]
      rm(list = id, envir = .cc36_state)
      after <- list(ok = ok, value = if (ok) value, refs = st$refs)
      if (!is.null(st$disk)) {
        after$disk <- .cc36_disk(
          st$disk$cands,
          st$disk$pattern,
          paste0(id, "_diskafter")
        )
      }
      if (
        is.character(save_path) &&
          length(save_path) == 1L &&
          file.exists(save_path)
      ) {
        after$saved <- readBin(save_path, "raw", file.size(save_path))
      }
      saveRDS(after, paste0(id, "_after.rds"))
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
  file.create(file.path(rec_dir, "complete"))
}

# The two drivers run one after the other. A recorded .process_one_batch()
# or .tte_coverage_raw() call reads its files at the paths of the tests, so
# two drivers at the same time would share those paths.
drv_r <- script("driver", driver, "do.call(driver, as.list(a))")
roots <- c(base = base_root, now = current)
out <- file.path(tmp, paste0("out_", names(roots)))
st <- vapply(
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
        shQuote(file.path(tmp, paste0("replay_", names(roots)[i])))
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
