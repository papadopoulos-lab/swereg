# Usage: Rscript dev/cc36_golden_r8.R [<current tree> [<recording dir>]]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 8 of swereg #36 plan 3 splits ten expressions into helpers:
#   - .sync_code_registry() (kind "scr")
#   - .protocol_context() (kind "pc")
#   - .compute_randvars_counts() (kind "rvc")
#   - .tte_est_effect_modification_test() (kind "emt")
#   - .tte_tolerance_weeks() (kind "tw")
#   - .render_survival_curve() (kind "rsc")
#   - .tte_enrollment_family_problems() (kind "efp")
#   - tteplan_load() (kind "tl")
#   - .tte_check_sparse_rule() (kind "csr")
#   - .sensitivity_row_fmt() (kind "srf")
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
#   - for tl, the files that the call can read. See "The files of tl".
# An argument whose promise stops when the probe forces it is saved as the
# class and text of its error. The probe then stops the call with that error,
# which is the error the target gives when it forces the argument. A replay
# passes a promise that stops with the same class and text.
# At the end of the call the probe saves whether the call returned or
# stopped, the value, and the arguments that the call can change by
# reference. A closure is such an argument, because it changes its own
# environment.
#
# The files of tl. tteplan_load() reads three things from disk:
#   - the plan file,
#   - the enrollment count files of the output directory of the plan,
#   - the list of skeleton files of the study in the plan.
# At the start of a call of tl, the probe reads the plan file once more with
# qs2::qs_read(). It saves the bytes of the plan file. It also saves each of
# these directories that exists:
#   - the directory of the plan file,
#   - the output_dir of the plan,
#   - the data_skeleton_dir of the study in the plan.
# For each directory it saves the bytes of each file whose name holds
# "_enrollment_counts_" or matches skeleton_<n>.qs2. Before a replay, the
# driver makes each saved directory and file again at its own path. It stops
# if a saved file exists with other bytes. After the call it deletes what it
# made. A relative path of a call resolves in the saved working directory of
# the call. A lock directory keeps two runs of this script apart while each
# makes, uses and deletes these files.
#
# The rawbatch loader of scr. .process_one_batch() gives .sync_code_registry()
# a closure. The first call of the closure reads the rawbatch of the batch
# from disk. Those files are gone when the drivers run. Sometimes the closure
# held no data at the start of the test call and held data at its end. Then
# the replay gives the closure the data that it held at the end. A call of
# the loader in the replay then returns that data, as in the test call. A
# closure that held no data at the end gets no data. A replay that calls it
# then stops on the missing files. The line SCR_LOADER_PRESET counts the
# calls that get data.
#
# Aliased data of scr. In the test call, a data.table in the frame of
# .process_one_batch() can be the same object as the data of the skeleton.
# Then a column that the call adds to the skeleton also reaches that binding.
# A saved call holds two separate copies. So the replay binds each such
# data.table to the data of the skeleton again. It does so when the two hold
# the same content at the start of the call. The baseline driver checks the
# result against the test call. The line SCR_LOADER_PRESET counts these bindings
# after ALIASED.
#
# The clock. tteplan_load() makes a new TTEPlan, and initialize() stores
# Sys.time() in the field created_at. Then tteplan_load() copies created_at
# of the saved plan, when the saved plan holds one. The replay pins Sys.time()
# at the saved start time. So a created_at from initialize() differs from the
# one of the test call. The baseline driver compares a replay of tl with its
# test call with created_at masked, and every other field in full. That is
# the only mask, and it is a measured time stamp. The two drivers compare
# every item in full, created_at included. No value of the other nine targets
# carries a time stamp or a run id made after the clock pin. So each of them
# is checked against the value of its test call in full.
#
# The figure of rsc. .render_survival_curve() returns a patchwork object, and
# its callers write it to a file. The driver records the figure in two
# parts:
#   - the bytes of a PNG file of 8 by 6 inches at 72 dpi from
#     ggplot2::ggsave(),
#   - the data and the labels of each of the two plots from
#     ggplot2::ggplot_build().
# The object holds environments and closures, so rule 4 drops the object
# itself.
#
# The left-out test file. As in phases 2 to 7, the recorder does not run
# test-validation-evidence-version.R. The probe copy edits
# R/tte_estimation.R, an estimator file, so the estimator hash of the probe
# copy differs and that test fails on it.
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
# reach the workers. It stops if no worker process called scr or rvc, which
# the batch worker of .process_one_batch() calls. It stops if the number of
# saved calls of a process differs from its log lines, or if a saved call has
# no end record. The measured result is in the lines BATCH_TARGETS,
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
#   4. for tl, makes the saved files again.
# The driver binds each method of a saved R6 object again from its tree, so
# a replay runs the code of the tree. After the call the driver puts the
# state back.
#
# A replay MUST give the outcome that the call had in the tests. In the
# baseline driver, a replay MUST also give the value of the test call, and
# its arguments after the call.
#
# The synthetic inputs. At least one fixture per branch of each target and of
# each helper that the split makes. Each fixture is registered with the
# outcome it MUST have, "ok" or "error". An "ok" fixture checks the value of
# its branch. An "error" fixture names its message. A fixture of pc, emt or
# tl reads a recorded call again and changes one input. A fixture of tl
# writes its plan file into the replay directory, which has one path in both
# drivers. The driver builds the inputs of a fixture of the other seven
# targets. A synthetic call runs with Sys.time() fixed at 2026-01-01 00:00:00
# UTC.
#
# The recorded content of each call:
#   - the value with every attribute, and its visibility,
#   - every printed line, and the class and text of every condition,
#   - each argument that is an environment, a data.table or a closure, after
#     the call.
# The formals of the ten targets are items too.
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
# The figure of rsc is recorded as described above. Nothing else of a
# recorded value is dropped.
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


# The ten targets: the kind of a call, the file and the header line of the
# probe, and the formals that the probe records. The probe goes after the
# first line from the header on that ends with "{".
targets <- list(
  scr = list(
    file = "code_identity.R",
    header = ".sync_code_registry <- function(",
    formals = c("sk", "current_fps", "registry", "batch_data_loader", "id_col")
  ),
  pc = list(
    file = "protocol_table.R",
    header = ".protocol_context <- function(plan, ett_id = NULL) {",
    formals = c("plan", "ett_id")
  ),
  rvc = list(
    file = "skeleton_meta.R",
    header = ".compute_randvars_counts <- function(sk) {",
    formals = "sk"
  ),
  emt = list(
    file = "tte_estimation.R",
    header = ".tte_est_effect_modification_test <- function(",
    formals = c("self", "weight_col", "subgroup_var", "conf_level")
  ),
  tw = list(
    file = "tte_observed_var.R",
    header = ".tte_tolerance_weeks <- function(x, context) {",
    formals = c("x", "context")
  ),
  rsc = list(
    file = "tte_survival_render.R",
    header = ".render_survival_curve <- function(",
    formals = c(
      "curve", "time_var", "scale", "title", "subtitle", "ylim", "int_lab",
      "cmp_lab", "horizon_weeks", "follow_up"
    )
  ),
  efp = list(
    file = "tteplan_check_spec.R",
    header = ".tte_enrollment_family_problems <- function(spec) {",
    formals = "spec"
  ),
  tl = list(
    file = "tteplan_load.R",
    header = "tteplan_load <- function(path) {",
    formals = "path"
  ),
  csr = list(
    file = "tteplan_s1b_sparse.R",
    header = ".tte_check_sparse_rule <- function(spec) {",
    formals = "spec"
  ),
  srf = list(
    file = "tteplan_sensitivity_sheet.R",
    header = ".sensitivity_row_fmt <- function(m, col_key_prefix) {",
    formals = c("m", "col_key_prefix")
  )
)
kinds_all <- names(targets)
# The kinds that a worker process MUST call in the recording.
worker_kinds <- c("scr", "rvc")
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
    "scr", "pc", "rvc", "emt", "tw", "rsc", "efp", "tl", "csr", "srf"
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
  # .sync_code_registry() and .compute_randvars_counts() run inside the batch
  # worker of .process_one_batch(). A recording without a worker call of each
  # did not record what the brief requires.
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
  fns <- list(
    scr = ns$.sync_code_registry,
    pc = ns$.protocol_context,
    rvc = ns$.compute_randvars_counts,
    emt = ns$.tte_est_effect_modification_test,
    tw = ns$.tte_tolerance_weeks,
    rsc = ns$.render_survival_curve,
    efp = ns$.tte_enrollment_family_problems,
    tl = ns$tteplan_load,
    csr = ns$.tte_check_sparse_rule,
    srf = ns$.sensitivity_row_fmt
  )
  value_of <- function(kind, v) {
    if (identical(kind, "rsc")) {
      return(rsc_content(v))
    }
    return(r6_fields(v))
  }
  # The figure of rsc: the bytes of a PNG file, and the data and the labels
  # of each of the two plots after ggplot2::ggplot_build(). See the header.
  rsc_content <- function(v) {
    if (!inherits(v, "ggplot")) {
      return(clean(v))
    }
    png <- file.path(replay_dir, "cc36_rsc.png")
    out <- tryCatch(
      {
        suppressMessages(ggplot2::ggsave(
          png,
          v,
          width = 8,
          height = 6,
          dpi = 72
        ))
        plots <- c(v$patches$plots, list(v))
        list(
          png = readBin(png, "raw", file.size(png)),
          plots = lapply(plots, function(p) {
            b <- ggplot2::ggplot_build(p)
            return(list(data = clean(b$data), labels = clean(b$plot$labels)))
          })
        )
      },
      error = function(e) list(render_error = conditionMessage(e))
    )
    unlink(png)
    return(out)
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
    # The saved files of tl live at the paths of the test call, so two runs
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

  disk_lock <- file.path(dirname(tempdir()), "cc36_golden_r8_disk.lock")
  # The saved files of a call of tl. Each saved directory and file is made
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
  # The fields of a TTEPlan object without the time stamp created_at, as
  # value_of() records them. See the header.
  tl_masked <- function(f) {
    if (is.list(f$public$bindings)) {
      f$public$bindings$created_at <- NULL
    }
    return(f)
  }
  # The rawbatch loader of .process_one_batch(). See the header.
  is_load_bd <- function(f) {
    if (!is.function(f) || isNamespace(environment(f))) {
      return(FALSE)
    }
    e <- environment(f)
    return(
      all(c("batch_data", "study", "i") %in% ls(e, all.names = TRUE)) &&
        any(grepl("load_rawbatch", deparse(body(f)), fixed = TRUE))
    )
  }
  n_preset <- 0L
  n_alias <- 0L
  scr_preset <- function(a, z) {
    a <- realloc(a)
    f <- a$batch_data_loader
    g <- z$refs$batch_data_loader
    # Aliased data. See the header.
    d <- if (is.environment(a$sk)) a$sk$data
    if (is_load_bd(f) && data.table::is.data.table(d)) {
      e <- environment(f)
      for (nm in ls(e, all.names = TRUE)) {
        v <- get(nm, envir = e)
        if (data.table::is.data.table(v) && identical(clean(v), clean(d))) {
          assign(nm, d, envir = e)
          n_alias <<- n_alias + 1L
        }
      }
    }
    if (
      is_load_bd(f) && is_load_bd(g) &&
        is.null(get("batch_data", envir = environment(f))) &&
        !is.null(get("batch_data", envir = environment(g)))
    ) {
      assign(
        "batch_data",
        realloc(get("batch_data", envir = environment(g))),
        envir = environment(f)
      )
      n_preset <<- n_preset + 1L
    }
    return(a)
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
    if (r$kind == "scr") {
      r$args <- scr_preset(r$args, z)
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
    # A created_at that initialize() made differs from the test call. See
    # the header.
    if (r$kind == "tl") {
      got$value <- tl_masked(got$value)
      want$value <- tl_masked(want$value)
    }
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
  cat("SCR_LOADER_PRESET", tree, n_preset, "ALIASED", n_alias, "\n")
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

  # ---- The synthetic inputs of .tte_tolerance_weeks() ----------------------
  tw <- function(tag, expect, x, check = NULL, must = NULL) {
    syn("tw", tag, expect, list(x = x, context = "cc36_tolerance"), check,
      must)
  }
  tw_msg <- "cc36_tolerance must be a single whole number of weeks"
  tw("null", "ok", NULL, check = is_out(0L))
  tw("zero", "ok", 0, check = is_out(0L))
  tw("three", "ok", 3, check = is_out(3L))
  tw("integer", "ok", 7L, check = is_out(7L))
  tw("whole_double", "ok", 52.0, check = is_out(52L))
  tw("int_max", "ok", .Machine$integer.max,
    check = is_out(.Machine$integer.max))
  tw("character", "error", "3", must = paste0(tw_msg,
    ", at least 0 and at most 2147483647. It MUST be finite. Got a character",
    " of length 1: 3."))
  tw("logical", "error", TRUE, must = "Got a logical of length 1: TRUE.")
  tw("length_2", "error", c(1, 2), must = "Got a numeric of length 2: 1, 2.")
  tw("length_0", "error", numeric(), must = "Got a numeric of length 0: .")
  tw("na", "error", NA_real_, must = tw_msg)
  tw("nan", "error", NaN, must = "Got a numeric of length 1: NaN.")
  tw("inf", "error", Inf, must = "Got a numeric of length 1: Inf.")
  tw("negative", "error", -1, must = "Got a numeric of length 1: -1.")
  tw("above_int_max", "error", 2147483648, must = tw_msg)
  tw("fraction", "error", 1.5, must = "Got a numeric of length 1: 1.5.")
  tw("factor", "error", factor("a"), must = "Got a factor of length 1: a.")

  # ---- The synthetic inputs of .tte_enrollment_family_problems() -----------
  efp <- function(tag, spec, check) {
    syn("efp", tag, "ok", list(spec = spec), check)
  }
  efp_n <- function(n, ...) {
    want <- c(...)
    return(function(v, a) {
      txt <- vapply(v, function(x) x$message, "")
      return(
        is.list(v) && length(v) == n &&
          all(vapply(want, function(m) any(grepl(m, txt, fixed = TRUE)), TRUE))
      )
    })
  }
  enr <- function(id, ...) {
    return(c(list(id = id), list(...)))
  }
  efp("spec_not_list", "cc36", efp_n(0L))
  efp("no_enrollments", list(), efp_n(0L))
  efp("enrollments_mapping", list(enrollments = list(a = enr("01"))),
    efp_n(0L))
  efp("enrollments_empty", list(enrollments = list()), efp_n(0L))
  efp("all_good", list(enrollments = list(
    enr("01", family = "A"), enr("02", family = "B")
  )), efp_n(0L))
  efp("none_set", list(enrollments = list(enr("01"), enr("02"))), efp_n(0L))
  efp("number", list(enrollments = list(enr("01", family = 1))),
    efp_n(1L, "enrollments[1] '01' has family", "family MUST be one"))
  efp("na", list(enrollments = list(enr("01", family = NA_character_))),
    efp_n(1L, "enrollments[1] '01' has family"))
  efp("empty", list(enrollments = list(enr("01", family = ""))),
    efp_n(1L, "enrollments[1] '01' has family"))
  efp("blank", list(enrollments = list(enr("01", family = "  "))),
    efp_n(1L, "enrollments[1] '01' has family"))
  efp("two_values", list(enrollments = list(enr("01", family = c("a", "b")))),
    efp_n(1L, "enrollments[1] '01' has family"))
  efp("null_value", list(enrollments = list(list(id = "01", family = NULL))),
    efp_n(1L, "enrollments[1] '01' has family"))
  efp("some_missing", list(enrollments = list(
    enr("01", family = "A"), enr("02"), "cc36"
  )), efp_n(1L, "enrollments[2] '02', enrollments[3] '", " set no family",
    "1 of 3 enrollments set one"))
  efp("bad_and_missing", list(enrollments = list(
    enr("01", family = 2), enr("02")
  )), efp_n(2L, "has family", "set no family"))

  # ---- The synthetic inputs of .tte_check_sparse_rule() --------------------
  csr <- function(tag, expect, spec, check = NULL, must = NULL) {
    syn("csr", tag, expect, list(spec = spec), check, must)
  }
  csr_spec <- function(...) {
    rule <- list(min_n = 5, decided_by = list("01"), candidates = list("c_a"))
    x <- list(...)
    rule[names(x)] <- x
    return(list(
      enrollments = list(list(id = "01"), list(id = "02")),
      confounders = list(
        list(implementation = list(computed = TRUE, variable = "c_a")),
        list(implementation = list(computed = TRUE, variable = "c_b")),
        list(implementation = list(computed = FALSE, variable = "c_c"))
      ),
      rare_condition_rule = rule
    ))
  }
  csr_rule_is <- function(min_n, decided_by, candidates) {
    return(function(v, a) {
      return(identical(
        v$rare_condition_rule,
        list(min_n = min_n, decided_by = decided_by, candidates = candidates)
      ) && identical(v[names(v) != "rare_condition_rule"],
        a$spec[names(a$spec) != "rare_condition_rule"]))
    })
  }
  csr("absent", "ok", list(enrollments = list(list(id = "01"))),
    check = function(v, a) identical(v, a$spec))
  csr("valid", "ok", csr_spec(), check = csr_rule_is(5L, "01", "c_a"))
  csr("valid_vectors", "ok",
    csr_spec(decided_by = c("01", "02"), candidates = c("c_b", "c_a"),
      min_n = 7L),
    check = csr_rule_is(7L, c("01", "02"), c("c_b", "c_a")))
  csr("present_null", "error", list(rare_condition_rule = NULL),
    must = "rare_condition_rule is present but empty")
  csr("present_empty", "error", list(rare_condition_rule = list()),
    must = "rare_condition_rule is present but empty")
  csr("not_mapping", "error", list(rare_condition_rule = "x"),
    must = "rare_condition_rule MUST be a mapping")
  csr("unnamed", "error", list(rare_condition_rule = list(1, 2)),
    must = "rare_condition_rule MUST be a mapping")
  csr("no_decided_by", "error", csr_spec(decided_by = NULL),
    must = "rare_condition_rule has no decided_by")
  csr("decided_by_empty", "error", csr_spec(decided_by = list()),
    must = "rare_condition_rule has no decided_by")
  csr("decided_by_number", "error", csr_spec(decided_by = list(1)),
    must = "holds the unquoted value 1")
  csr("decided_by_numeric", "error", csr_spec(decided_by = 1),
    must = "holds the unquoted value 1")
  csr("decided_by_blank", "error", csr_spec(decided_by = list("")),
    must = "rare_condition_rule$decided_by holds an empty id.")
  csr("decided_by_na", "error", csr_spec(decided_by = NA_character_),
    must = "rare_condition_rule$decided_by holds an empty id.")
  csr("decided_by_twice", "error", csr_spec(decided_by = list("01", "01")),
    must = "rare_condition_rule$decided_by names an enrollment twice: 01.")
  csr("decided_by_unknown", "error", csr_spec(decided_by = list("09")),
    must = paste0(
      "names an enrollment the spec does not declare: 09. The declared ",
      "enrollment ids are: 01, 02."
    ))
  csr("no_enrollments", "error",
    list(rare_condition_rule = list(min_n = 5, decided_by = "01")),
    must = "The declared enrollment ids are: .")
  csr("min_n_zero", "error", csr_spec(min_n = 0), must = "which is below 1")
  csr("min_n_text", "error", csr_spec(min_n = "a"),
    must = "rare_condition_rule$min_n MUST be one whole number")
  csr("no_candidates", "error", csr_spec(candidates = NULL),
    must = "rare_condition_rule$candidates MUST name at least one computed")
  csr("candidate_number", "error", csr_spec(candidates = list(1)),
    must = "rare_condition_rule$candidates MUST hold variable names. It holds: 1.")
  csr("candidate_twice", "error", csr_spec(candidates = list("c_a", "c_a")),
    must = "rare_condition_rule$candidates names a variable twice: c_a.")
  csr("candidate_not_computed", "error", csr_spec(candidates = list("c_c")),
    must = "The computed confounders are: c_a, c_b.")
  no_computed <- csr_spec(candidates = list("c_c"))
  no_computed$confounders <- NULL
  csr("no_computed", "error", no_computed,
    must = "The computed confounders are: none.")

  # ---- The synthetic inputs of .sensitivity_row_fmt() ----------------------
  srf <- function(tag, expect, m, check = NULL, must = NULL) {
    syn("srf", tag, expect, list(m = m, col_key_prefix = "cc36_"), check,
      must)
  }
  srf_m <- function(...) {
    out <- list(
      events_intervention = 10, py_intervention = 100,
      rate_intervention = 10000, events_cmp = 20, py_cmp = 200,
      rate_cmp = 10000, irr = 1.5, irr_estimable = TRUE, lo = 0.5, hi = 2.5,
      pvalue = 0.2, withheld = FALSE
    )
    x <- list(...)
    out[names(x)] <- x
    return(out)
  }
  # The value of the sheet cells 7 to 9: the ratio, the interval and the
  # p-value.
  srf_cells <- function(irr, ci, p) {
    return(function(v, a) {
      return(
        length(v) == 9L && all(startsWith(names(v), "cc36_")) &&
          identical(unname(v[7:9]), list(irr, ci, p))
      )
    })
  }
  srf("null", "ok", NULL,
    check = srf_cells(NA_character_, NA_character_, NA_real_))
  srf("estimable", "ok", srf_m(), check = srf_cells("1.50", "0.50 to 2.50",
    0.2))
  srf("small_bounds", "ok", srf_m(irr = 0.004, lo = 0.001, hi = 0.0123),
    check = srf_cells(ns$.ff_irr_num(0.004),
      paste(ns$.ff_irr_num(0.001), "to", ns$.ff_irr_num(0.0123)), 0.2))
  srf("not_estimable", "ok", srf_m(irr_estimable = FALSE),
    check = srf_cells(NA_character_, NA_character_, 0.2))
  srf("estimable_from_irr", "ok", srf_m(irr_estimable = NULL),
    check = srf_cells("1.50", "0.50 to 2.50", 0.2))
  srf("estimable_na_irr_zero", "ok", srf_m(irr_estimable = NA, irr = 0),
    check = srf_cells(NA_character_, NA_character_, 0.2))
  srf("lo_na", "ok", srf_m(lo = NA_real_),
    check = srf_cells("1.50", NA_character_, 0.2))
  srf("hi_inf", "ok", srf_m(hi = Inf),
    check = srf_cells("1.50", NA_character_, 0.2))
  srf("lo_zero", "ok", srf_m(lo = 0),
    check = srf_cells("1.50", NA_character_, 0.2))
  srf("hi_negative", "ok", srf_m(lo = -2, hi = -1),
    check = srf_cells("1.50", NA_character_, 0.2))
  srf("lo_null", "error", srf_m(lo = NULL),
    must = "missing value where TRUE/FALSE needed")
  srf("lo_two", "error", srf_m(lo = c(0.5, 0.6)),
    must = "'length = 2' in coercion to 'logical(1)'")
  srf("withheld", "ok", srf_m(withheld = TRUE),
    check = srf_cells("NE", "NE", NA_real_))
  srf("withheld_not_estimable", "ok",
    srf_m(withheld = TRUE, irr_estimable = FALSE),
    check = srf_cells("NE", "NE", NA_real_))
  srf("withheld_na", "ok", srf_m(withheld = NA),
    check = srf_cells("1.50", "0.50 to 2.50", 0.2))

  # ---- The synthetic inputs of .compute_randvars_counts() ------------------
  rvc <- function(tag, expect, sk, check = NULL, must = NULL) {
    syn("rvc", tag, expect, list(sk = sk), check, must)
  }
  rvc_data <- function(isoyear = TRUE) {
    d <- data.table::data.table(
      id = c(1L, 1L, 2L, 2L, 3L, 3L),
      l1 = c(TRUE, FALSE, NA, TRUE, TRUE, FALSE),
      c1 = c("a", "b", NA, "a", "a", NA),
      f1 = factor(c("x", "x", "y", NA, "x", "x"), levels = c("x", "y", "z")),
      n1 = c(1, 2, 3, 4, 5, 6),
      big = sprintf("v%03d", c(1:6)),
      all_na = NA_character_
    )
    if (isoyear) {
      d[, is_isoyear := c(TRUE, FALSE, FALSE, FALSE, TRUE, FALSE)]
    }
    return(d)
  }
  rvc_state <- list(
    s1 = list(added_columns = c("l1", "c1", "f1", "n1", "cc36_absent"),
      fn_hash = "h1"),
    s2 = list(added_columns = c("l1", "all_na")),
    s3 = list(added_columns = NULL, fn_hash = "h3")
  )
  rvc_has <- function(step, keys, skipped) {
    return(function(v, a) {
      return(
        identical(names(v$counts[[step]]$counts), keys) &&
          identical(v$skipped, skipped)
      )
    })
  }
  rvc("full", "ok", list(data = rvc_data(), randvars_state = rvc_state),
    check = function(v, a) {
      return(
        rvc_has("s1", c("l1", "c1=a", "c1=b", "f1=x", "f1=y"), "n1")(v, a) &&
          identical(names(v$counts), c("s1", "s2", "s3")) &&
          identical(v$counts$s2$entry_fingerprint, NA_character_) &&
          identical(v$counts$s1$counts$l1$n_persons_with, 3L) &&
          identical(v$counts$s1$counts$l1$n_person_years_with, 2L) &&
          identical(v$counts$s1$counts$l1$n_person_weeks_with, 1L) &&
          length(v$counts$s2$counts) == 0L
      )
    })
  rvc("no_isoyear", "ok",
    list(data = rvc_data(FALSE), randvars_state = rvc_state),
    check = function(v, a) {
      return(identical(v$counts$s1$counts$l1$n_person_weeks_with, 0L))
    })
  rvc("no_state", "ok", list(data = rvc_data(), randvars_state = NULL),
    check = is_out(list(counts = list(), skipped = character(0))))
  many <- rvc_data()
  many <- many[rep(seq_len(nrow(many)), 20L)]
  many[, big := sprintf("v%03d", seq_len(.N))]
  rvc("too_many_levels", "ok", list(
    data = many,
    randvars_state = list(s = list(added_columns = c("big", "c1")))
  ), check = rvc_has("s", c("c1=a", "c1=b"), "big"))
  rvc("no_id", "ok", list(
    data = rvc_data()[, !"id"],
    randvars_state = list(s = list(added_columns = "l1"))
  ), check = function(v, a) identical(v$counts$s$counts$l1$n_persons_with, 0L))
  rvc("all_false", "ok", list(
    data = rvc_data()[, l1 := FALSE],
    randvars_state = list(s = list(added_columns = "l1"))
  ), check = function(v, a) identical(v$counts$s$counts$l1$n_persons_with, 0L))
  rvc("data_null", "error", list(data = NULL, randvars_state = rvc_state),
    must = "invalid 'times' argument")
  rvc("sk_atomic", "error", "cc36",
    must = "$ operator is invalid for atomic vectors")

  # ---- The synthetic inputs of .sync_code_registry() -----------------------
  # A skeleton stand-in: an environment with the field that the target reads
  # and the two methods that it calls. Each method appends to `log`.
  scr_sk <- function(stored) {
    e <- new.env(parent = baseenv())
    e$applied_registry <- if (!is.null(stored)) {
      stats::setNames(as.list(seq_along(stored)), stored)
    }
    e$log <- character()
    e$drop_code_entry <- function(fp) {
      log <<- c(log, paste("drop", fp))
      applied_registry[[fp]] <<- NULL
      return(invisible(NULL))
    }
    e$apply_code_entry <- function(reg, bd, id_col, fp) {
      log <<- c(log, paste("apply", fp, reg$label, bd$tag, id_col))
      applied_registry[[fp]] <<- reg$label
      return(invisible(NULL))
    }
    environment(e$drop_code_entry) <- e
    environment(e$apply_code_entry) <- e
    return(e)
  }
  # A loader that counts its calls.
  scr_loader <- function(fail = FALSE) {
    e <- new.env(parent = baseenv())
    e$loads <- 0L
    e$fail <- fail
    f <- function() {
      loads <<- loads + 1L
      if (fail) {
        stop("cc36 loader failed")
      }
      return(list(tag = "bd"))
    }
    environment(f) <- e
    return(f)
  }
  scr_reg <- function(n) {
    return(lapply(seq_len(n), function(i) list(label = paste0("r", i))))
  }
  scr <- function(tag, expect, stored, current, n_reg = length(current),
                  log = NULL, loads = NULL, fail = FALSE, must = NULL) {
    loader <- scr_loader(fail)
    check <- function(v, a) {
      return(
        identical(v, a$sk) && identical(a$sk$log, log) &&
          identical(environment(a$batch_data_loader)$loads, loads) &&
          identical(names(a$sk$applied_registry) %||% character(0),
            as.character(current))
      )
    }
    syn("scr", tag, expect, list(
      sk = scr_sk(stored),
      current_fps = current,
      registry = scr_reg(n_reg),
      batch_data_loader = loader,
      id_col = "cc36_id"
    ), check, must)
  }
  scr("same", "ok", c("a", "b"), c("a", "b"), log = character(), loads = 0L)
  scr("both_empty", "ok", NULL, character(), log = character(), loads = 0L)
  scr("stored_null", "ok", NULL, c("a", "b"),
    log = c("apply a r1 bd cc36_id", "apply b r2 bd cc36_id"), loads = 1L)
  scr("current_longer", "ok", "a", c("a", "b"),
    log = "apply b r2 bd cc36_id", loads = 1L)
  scr("stored_longer", "ok", c("a", "b", "c"), "a",
    log = c("drop c", "drop b"), loads = 0L)
  scr("current_empty", "ok", c("a", "b"), character(),
    log = c("drop b", "drop a"), loads = 0L)
  scr("middle", "ok", c("a", "b", "c"), c("a", "x", "c"),
    log = c("drop c", "drop b", "apply x r2 bd cc36_id",
      "apply c r3 bd cc36_id"), loads = 1L)
  scr("reorder", "ok", c("a", "b"), c("b", "a"),
    log = c("drop b", "drop a", "apply b r1 bd cc36_id",
      "apply a r2 bd cc36_id"), loads = 1L)
  scr("factor_fps", "ok", c("a", "b"), factor(c("a", "b")),
    log = character(), loads = 0L)
  scr("numeric_fps", "ok", c("1", "2"), c(1, 2), log = character(),
    loads = 0L)
  scr("registry_short", "error", "a", c("a", "b"), n_reg = 1L,
    must = "subscript out of bounds")
  scr("loader_fails", "error", "a", c("a", "b"), fail = TRUE,
    must = "cc36 loader failed")

  # ---- The synthetic inputs of .render_survival_curve() --------------------
  rsc_curve <- function(n = 10L, arms = c("Intervention", "Comparator"),
                        at_risk = TRUE) {
    d <- data.table::data.table(
      week = rep(seq_len(n), length(arms)),
      surv = unlist(lapply(seq_along(arms), function(k) {
        return(seq(1 - 0.01 * k, 1 - 0.05 * k, length.out = n))
      })),
      group = rep(arms, each = n),
      n_persons_at_risk = rep(seq(100L, by = -1L, length.out = n),
        length(arms))
    )
    if (!at_risk) {
      d[, n_persons_at_risk := NULL]
    }
    return(d)
  }
  rsc <- function(tag, expect, ..., check = NULL, must = NULL) {
    a <- list(curve = rsc_curve(), time_var = "week")
    x <- list(...)
    a[names(x)] <- x
    syn("rsc", tag, expect, a, check, must)
  }
  # A check on the curve plot of the composition: its number of layers, its
  # y label, and the x limits of its x scale.
  rsc_is <- function(n_layers, y_lab = NULL, x_max = NULL) {
    return(function(v, a) {
      b <- ggplot2::ggplot_build(v)
      lim <- b$layout$panel_scales_x[[1L]]$limits
      return(
        inherits(v, "patchwork") && length(v$layers) == n_layers &&
          (is.null(y_lab) || identical(b$plot$labels$y, y_lab)) &&
          (is.null(x_max) || isTRUE(all.equal(max(lim), x_max)))
      )
    })
  }
  surv_lab <- "Weighted probability of event-free survival"
  fail_lab <- "Weighted cause-specific cumulative failure"
  rsc("plain", "ok", check = rsc_is(1L, surv_lab, 10))
  rsc("cumulative", "ok", scale = "cumulative_failure",
    check = rsc_is(1L, fail_lab))
  rsc("band", "ok", horizon_weeks = 5, follow_up = 12,
    check = rsc_is(4L, surv_lab, 12))
  rsc("band_ylim", "ok", horizon_weeks = 5, follow_up = 12, ylim = c(0.5, 1),
    check = rsc_is(4L))
  rsc("band_cumulative", "ok", horizon_weeks = 3, follow_up = 10,
    scale = "cumulative_failure", check = rsc_is(4L, fail_lab))
  rsc("horizon_zero", "ok", horizon_weeks = 0, follow_up = 10,
    check = rsc_is(4L))
  rsc("horizon_equal", "ok", horizon_weeks = 10, follow_up = 10,
    check = rsc_is(1L))
  rsc("horizon_above", "ok", horizon_weeks = 20, follow_up = 10,
    check = rsc_is(1L, x_max = 10))
  rsc("horizon_na", "ok", horizon_weeks = NA_real_, follow_up = 10,
    check = rsc_is(1L))
  rsc("horizon_inf", "ok", horizon_weeks = Inf, follow_up = 10,
    check = rsc_is(1L))
  rsc("follow_up_null", "ok", horizon_weeks = 5, check = rsc_is(1L))
  rsc("follow_up_na", "ok", horizon_weeks = 5, follow_up = NA_real_,
    check = rsc_is(1L))
  rsc("horizon_two", "ok", horizon_weeks = c(3, 5), follow_up = 10,
    check = rsc_is(1L))
  rsc("follow_up_two", "ok", horizon_weeks = 3, follow_up = c(10, 12),
    check = rsc_is(1L))
  rsc("horizon_text", "ok", horizon_weeks = "5", follow_up = 10,
    check = rsc_is(1L))
  rsc("titles_labels", "ok", title = "T", subtitle = "S", int_lab = "Drug",
    cmp_lab = "None",
    curve = rsc_curve(arms = c("Drug", "None")), check = rsc_is(1L))
  rsc("one_arm", "ok", curve = rsc_curve(arms = "Comparator"),
    check = rsc_is(1L))
  rsc("many_times", "ok", curve = rsc_curve(n = 60L), check = rsc_is(1L))
  rsc("no_at_risk", "error", curve = rsc_curve(at_risk = FALSE),
    must = "curve must carry 'n_persons_at_risk'")
  rsc("bad_scale", "error", scale = "hazard",
    must = "'arg' should be one of")

  # ---- The derived inputs of .protocol_context() ---------------------------
  val <- function(x) x$it$value
  pc_f <- template("pc", function(r, z) {
    p <- r$args$plan
    return(
      z$ok && !is.null(z$value$enrollment) && !is.null(z$value$outcome) &&
        nrow(p$ett) >= 2L && length(p$spec$follow_up) >= 1L
    )
  })
  pc_edit <- function(f) {
    return(function(r) {
      f(r$args$plan)
      return(r)
    })
  }
  pc_spec <- function(edit) {
    return(pc_edit(function(p) {
      p$spec <- edit(p$spec)
      return(invisible(NULL))
    }))
  }
  pc_row_ids <- function(r) as.character(r$args$plan$ett$ett_id)
  rec_syn("pc", pc_f, "ett_id_null", "ok", function(r) {
    r$args["ett_id"] <- list(NULL)
    return(r)
  }, check = function(x, r) identical(val(x)$ett_id, pc_row_ids(r)[1L]))
  rec_syn("pc", pc_f, "ett_id_last", "ok", function(r) {
    ids <- pc_row_ids(r)
    r$args$ett_id <- ids[length(ids)]
    return(r)
  }, check = function(x, r) {
    ids <- pc_row_ids(r)
    return(identical(val(x)$ett_id, ids[length(ids)]))
  })
  rec_syn("pc", pc_f, "ett_id_unknown", "error", function(r) {
    r$args$ett_id <- "cc36_absent"
    return(r)
  }, must = "unknown ett_id: cc36_absent")
  rec_syn("pc", pc_f, "no_spec", "error", pc_edit(function(p) {
    p$spec <- NULL
  }), must = "plan has no spec; cannot build the target trial protocol table")
  rec_syn("pc", pc_f, "no_etts", "error", pc_edit(function(p) {
    p$ett <- p$ett[0L]
  }), must = "plan has no ETTs; cannot build the target trial protocol table")
  rec_syn("pc", pc_f, "all_feasibility", "error", pc_edit(function(p) {
    ett <- data.table::copy(p$ett)
    data.table::set(ett, j = "feasibility_horizon", value = TRUE)
    p$ett <- ett
  }), must = "plan has no ETTs")
  rec_syn("pc", pc_f, "enrollment_absent", "ok", pc_spec(function(s) {
    for (k in seq_along(s$enrollments)) {
      s$enrollments[[k]]$id <- paste0("cc36_", k)
    }
    return(s)
  }), check = function(x, r) is.null(val(x)$enrollment))
  rec_syn("pc", pc_f, "outcome_absent", "ok", pc_spec(function(s) {
    for (k in seq_along(s$outcomes)) {
      s$outcomes[[k]]$implementation <- list(variable = paste0("cc36_", k))
    }
    return(s)
  }), check = function(x, r) is.null(val(x)$outcome))
  rec_syn("pc", pc_f, "follow_up_label", "ok", pc_spec(function(s) {
    for (k in seq_along(s$follow_up)) {
      s$follow_up[[k]]$label <- paste0("cc36 label ", k)
    }
    return(s)
  }), check = function(x, r) startsWith(val(x)$follow_up_label, "cc36 label "))
  rec_syn("pc", pc_f, "follow_up_no_label", "ok", pc_spec(function(s) {
    for (k in seq_along(s$follow_up)) {
      s$follow_up[[k]]["label"] <- list(NULL)
    }
    return(s)
  }), check = function(x, r) identical(val(x)$follow_up_label, ""))
  rec_syn("pc", pc_f, "follow_up_absent", "ok", pc_spec(function(s) {
    for (k in seq_along(s$follow_up)) {
      s$follow_up[[k]]$weeks <- -1
      s$follow_up[[k]]$label <- "cc36 never"
    }
    return(s)
  }), check = function(x, r) identical(val(x)$follow_up_label, ""))
  rec_syn("pc", pc_f, "spec_lists_null", "ok", pc_spec(function(s) {
    s["enrollments"] <- list(NULL)
    s["outcomes"] <- list(NULL)
    s["follow_up"] <- list(NULL)
    return(s)
  }), check = function(x, r) {
    v <- val(x)
    return(
      is.null(v$enrollment) && is.null(v$outcome) &&
        identical(v$follow_up_label, "")
    )
  })

  # ---- The derived inputs of .tte_est_effect_modification_test() -----------
  emt_f <- template("emt", function(r, z) {
    return(
      z$ok && identical(z$value$n_levels, 2L) &&
        is.finite(z$value$ratio_of_irrs) &&
        identical(r$args$self$data_level, "trial")
    )
  })
  emt_self <- function(f) {
    return(function(r) {
      f(r$args$self, r)
      return(r)
    })
  }
  emt_data <- function(f) {
    return(emt_self(function(s, r) {
      d <- data.table::copy(s$data)
      s$data <- f(d, r)
    }))
  }
  rec_syn("emt", emt_f, "conf_90", "ok", function(r) {
    r$args$conf_level <- 0.9
    return(r)
  }, check = function(x, r) is.finite(val(x)$ratio_lower))
  rec_syn("emt", emt_f, "person_week", "error", emt_self(function(s, r) {
    s$data_level <- "person_week"
  }), must = "effect_modification_test() requires trial level data.")
  rec_syn("emt", emt_f, "weight_absent", "error", function(r) {
    r$args$weight_col <- "cc36_w"
    return(r)
  }, must = "weight_col 'cc36_w' not found in data")
  rec_syn("emt", emt_f, "subgroup_absent", "error", function(r) {
    r$args$subgroup_var <- "cc36_sg"
    return(r)
  }, must = "subgroup_var 'cc36_sg' not found in data")
  rec_syn("emt", emt_f, "no_event", "error", emt_data(function(d, r) {
    data.table::set(d, j = "event", value = NULL)
    return(d)
  }), must = "'event' column not found.")
  emt_ipw <- function(estimand, steps) {
    return(function(r) {
      s <- r$args$self
      d <- data.table::copy(s$data)
      data.table::set(d, j = "ipw", value = d[[r$args$weight_col]])
      s$data <- d
      s$estimand <- estimand
      s$steps_completed <- steps
      r$args$weight_col <- "ipw"
      return(r)
    })
  }
  rec_syn("emt", emt_f, "ipw_after_pp", "error",
    emt_ipw("pp", "prepare_outcome"),
    must = "Cannot use 'ipw' as weight_col after per-protocol censoring.")
  rec_syn("emt", emt_f, "ipw_itt", "ok", emt_ipw("itt", "prepare_outcome"),
    check = function(x, r) is.finite(val(x)$ratio_of_irrs))
  rec_syn("emt", emt_f, "ipw_not_prepared", "ok", emt_ipw("pp", character()),
    check = function(x, r) is.finite(val(x)$ratio_of_irrs))
  # The subgroup column of the split. See .tte_subgroup_col().
  rec_syn("emt", emt_f, "one_level", "error", emt_data(function(d, r) {
    sg <- ns$.tte_subgroup_col(d, r$args$subgroup_var)
    v <- d[[sg]]
    data.table::set(d, j = sg, value = rep(v[!is.na(v)][1L], nrow(d)))
    return(d)
  }), must = "must have >= 2 non-NA levels for an effect-modification test.")
  rec_syn("emt", emt_f, "three_levels", "ok", emt_data(function(d, r) {
    sg <- ns$.tte_subgroup_col(d, r$args$subgroup_var)
    v <- as.character(d[[sg]])
    v[seq(1L, length(v), by = 3L)] <- "cc36_level"
    data.table::set(d, j = sg, value = v)
    return(d)
  }), check = function(x, r) {
    v <- val(x)
    return(identical(v$n_levels, 3L) && is.na(v$ratio_of_irrs))
  })
  rec_syn("emt", emt_f, "treatment_numeric", "ok", emt_data(function(d, r) {
    tx <- r$args$self$design$treatment_var
    data.table::set(d, j = tx, value = as.numeric(d[[tx]]))
    return(d)
  }), check = function(x, r) {
    v <- val(x)
    return(is.na(v$p_value) && nrow(v$interaction_coefs) == 0L)
  })
  rec_syn("emt", emt_f, "treatment_one_arm", "ok", emt_data(function(d, r) {
    tx <- r$args$self$design$treatment_var
    data.table::set(d, j = tx, value = rep(TRUE, nrow(d)))
    return(d)
  }), check = function(x, r) TRUE)

  # ---- The derived inputs of tteplan_load() --------------------------------
  # A fixture writes its plan file into its own directory of the replay
  # directory. The driver makes the file before the call and deletes it
  # after, as for a recorded call.
  tl_saved_plan <- function(r) {
    p <- normalizePath(r$args$path, mustWork = FALSE)
    for (f in r$extra$disk$files) {
      if (identical(normalizePath(f$path, mustWork = FALSE), p)) {
        tmp <- tempfile(fileext = ".qs2")
        writeBin(f$bytes, tmp)
        old <- qs2::qs_read(tmp)
        unlink(tmp)
        return(old)
      }
    }
    stop("the template of tl holds no plan file")
  }
  tl_f <- template("tl", function(r, z) {
    return(
      z$ok && inherits(z$value, "TTEPlan") && !is.null(z$value$ett) &&
        nrow(z$value$ett) >= 1L &&
        inherits(tl_saved_plan(r), "TTEPlan") &&
        all(ns$.TTE_DESIGN_KEYS %in% names(tl_saved_plan(r)$spec))
    )
  })
  tl_bytes <- function(obj) {
    tmp <- tempfile(fileext = ".qs2")
    qs2::qs_save(obj, tmp)
    b <- readBin(tmp, "raw", file.size(tmp))
    unlink(tmp)
    return(b)
  }
  # `edit` changes the saved plan. `files` names extra files of the fixture
  # directory, as a list of name = object.
  tl_fix <- function(tag, edit, files = list(), obj = NULL, write = TRUE) {
    return(function(r) {
      dir <- file.path(replay_dir, "tl", tag)
      path <- file.path(dir, "tteplan.qs2")
      old <- obj %||% tl_saved_plan(r)
      if (is.null(obj)) {
        edit(old)
      }
      disk <- list(dirs = dir, files = list())
      if (write) {
        disk$files <- list(list(path = path, bytes = tl_bytes(old)))
      }
      for (nm in names(files)) {
        disk$files[[length(disk$files) + 1L]] <- list(
          path = file.path(dir, nm),
          bytes = tl_bytes(files[[nm]])
        )
      }
      r$args$path <- path
      r$extra$disk <- disk
      return(r)
    })
  }
  tl_dir <- function(tag) file.path(replay_dir, "tl", tag)
  set_priv <- function(obj, nm, value) {
    assign(nm, value, envir = obj$.__enclos_env__$private)
    return(invisible(NULL))
  }
  tl_counts_name <- function(r, eid) {
    old <- tl_saved_plan(r)
    return(basename(ns$.enrollment_counts_path(".", old$project_prefix, eid)))
  }
  tl_eid <- function(r) as.character(tl_saved_plan(r)$ett$enrollment_id[1L])
  rec_syn("tl", tl_f, "copy", "ok", tl_fix("copy", function(o) NULL),
    check = function(x, r) {
      old <- tl_saved_plan(r)
      return(
        inherits(val(x), "TTEPlan") &&
          identical(val(x)$project_prefix, old$project_prefix)
      )
    })
  rec_syn("tl", tl_f, "output_dir_null", "ok",
    tl_fix("output_dir_null", function(o) o$output_dir <- NULL),
    check = function(x, r) {
      return(identical(val(x)$output_dir, tl_dir("output_dir_null")))
    })
  rec_syn("tl", tl_f, "output_dir_empty", "ok",
    tl_fix("output_dir_empty", function(o) {
      o$output_dir <- ""
      o$enrollment_counts <- NULL
    }),
    check = function(x, r) {
      return(
        identical(val(x)$output_dir, tl_dir("output_dir_empty")) &&
          is.list(val(x)$enrollment_counts)
      )
    })
  rec_syn("tl", tl_f, "output_dir_absent", "ok",
    tl_fix("output_dir_absent", function(o) {
      o$output_dir <- file.path(replay_dir, "cc36_absent")
      o$enrollment_counts <- NULL
    }),
    check = function(x, r) is.null(val(x)$enrollment_counts))
  rec_syn("tl", tl_f, "counts_restored", "ok", function(r) {
    eid <- tl_eid(r)
    files <- stats::setNames(
      list(list(cc36 = "restored")),
      tl_counts_name(r, eid)
    )
    r <- tl_fix("counts_restored", function(o) {
      o$output_dir <- NULL
      o$enrollment_counts <- NULL
    }, files = files)(r)
    return(r)
  }, check = function(x, r) {
    ec <- val(x)$enrollment_counts
    return(identical(ec[[tl_eid(r)]], list(cc36 = "restored")))
  })
  rec_syn("tl", tl_f, "counts_kept", "ok", function(r) {
    eid <- tl_eid(r)
    files <- stats::setNames(
      list(list(cc36 = "restored")),
      tl_counts_name(r, eid)
    )
    r <- tl_fix("counts_kept", function(o) {
      o$output_dir <- NULL
      o$enrollment_counts <- stats::setNames(list(list(cc36 = "kept")), eid)
    }, files = files)(r)
    return(r)
  }, check = function(x, r) {
    ec <- val(x)$enrollment_counts
    return(identical(ec[[tl_eid(r)]], list(cc36 = "kept")))
  })
  # A study stand-in: an environment of class RegistryStudy that holds the
  # list of skeleton files.
  tl_study <- function() {
    e <- new.env(parent = emptyenv())
    e$skeleton_files <- c("cc36_a.qs2", "cc36_b.qs2", "cc36_c.qs2")
    class(e) <- "RegistryStudy"
    return(e)
  }
  rec_syn("tl", tl_f, "study_limit", "ok", tl_fix("study_limit", function(o) {
    o$registrystudy <- tl_study()
    o$n_skeleton_files_limit <- 2L
  }), check = function(x, r) {
    return(identical(val(x)$skeleton_files, c("cc36_a.qs2", "cc36_b.qs2")))
  })
  rec_syn("tl", tl_f, "study_no_limit", "ok",
    tl_fix("study_no_limit", function(o) {
      o$registrystudy <- tl_study()
      o$n_skeleton_files_limit <- NULL
    }), check = function(x, r) {
      return(identical(val(x)$skeleton_files, tl_study()$skeleton_files))
    })
  rec_syn("tl", tl_f, "study_not_registry", "ok",
    tl_fix("study_not_registry", function(o) {
      o$registrystudy <- list(skeleton_files = "cc36_x.qs2")
    }), check = function(x, r) {
      return(identical(val(x)$skeleton_files, tl_saved_plan(r)$skeleton_files))
    })
  rec_syn("tl", tl_f, "ett_backfill", "ok", tl_fix("ett_backfill", function(o) {
    ett <- data.table::copy(o$ett)
    if ("feasibility_horizon" %in% names(ett)) {
      data.table::set(ett, j = "feasibility_horizon", value = NULL)
    }
    o$ett <- ett
  }), check = function(x, r) {
    return(identical(unique(val(x)$ett$feasibility_horizon), FALSE))
  })
  rec_syn("tl", tl_f, "pre_27_3_10", "error", tl_fix("pre_27_3_10",
    function(o) {
      s <- o$spec
      s$period_width <- NULL
      o$spec <- s
    }), must = "was built by a swereg older than 27.3.10.")
  rec_syn("tl", tl_f, "schema_old", "error", tl_fix("schema_old", function(o) {
    set_priv(o, ".schema_version", 1L)
  }), must = "at schema version 1, and this swereg requires version")
  rec_syn("tl", tl_f, "not_plan", "error",
    tl_fix("not_plan", obj = list(cc36 = 1)),
    must = "File does not contain a TTEPlan object: ")
  rec_syn("tl", tl_f, "missing_file", "error",
    tl_fix("missing_file", function(o) NULL, write = FALSE),
    must = "Failed to open for reading.")
  # A plan stand-in without methods: an environment of class TTEPlan whose
  # private fields hold no schema version. qs2_read() calls no
  # check_version() on it, and tteplan_load() reads a NULL schema version.
  tl_bare <- function(schema, private = TRUE) {
    return(function(r) {
      old <- tl_saved_plan(r)
      e <- new.env(parent = emptyenv())
      for (nm in c("project_prefix", "skeleton_files",
        "global_max_isoyearweek", "ett", "spec")) {
        assign(nm, get(nm, envir = old), envir = e)
      }
      if (private) {
        priv <- new.env(parent = emptyenv())
        assign(".schema_version", schema, envir = priv)
        enc <- new.env(parent = emptyenv())
        enc$private <- priv
        e$.__enclos_env__ <- enc
      }
      class(e) <- "TTEPlan"
      return(tl_fix(paste0("bare_", private, "_", length(schema)),
        obj = e)(r))
    })
  }
  rec_syn("tl", tl_f, "bare_schema_null", "error", tl_bare(NULL),
    must = "TTEPlan on disk has schema version 0")
  rec_syn("tl", tl_f, "bare_no_private", "error", tl_bare(NULL, FALSE),
    must = "TTEPlan on disk has schema version 0")
  rec_syn("tl", tl_f, "bare_schema_current", "ok",
    tl_bare(ns$.TTE_PLAN_SCHEMA_VERSION),
    check = function(x, r) inherits(val(x), "TTEPlan"))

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
tmp <- tempfile("cc36_golden_r8_")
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
    # The files that a call of tteplan_load() can read. See the header.
    .cc36_disk <- function(path) {
      out <- list(dirs = character(), files = list(), cwd = NULL)
      if (!is.character(path) || length(path) != 1L || is.na(path)) {
        return(out)
      }
      abs_path <- function(p) {
        return(if (startsWith(p, "/")) p else file.path(getwd(), p))
      }
      if (!startsWith(path, "/")) {
        out$cwd <- getwd()
      }
      keep <- abs_path(path)
      dirs <- c(dirname(keep), out$cwd)
      if (file.exists(path)) {
        old <- tryCatch(qs2::qs_read(path), error = function(e) NULL)
        if (inherits(old, "TTEPlan")) {
          od <- tryCatch(
            get("output_dir", envir = old),
            error = function(e) NULL
          )
          if (is.character(od) && length(od) == 1L && !is.na(od) && nzchar(od)) {
            dirs <- c(dirs, abs_path(od))
          }
          rs <- tryCatch(
            get("registrystudy", envir = old),
            error = function(e) NULL
          )
          if (inherits(rs, "RegistryStudy")) {
            sd <- tryCatch(rs$data_skeleton_dir, error = function(e) NULL)
            if (is.character(sd) && length(sd) == 1L && !is.na(sd)) {
              dirs <- c(dirs, abs_path(sd))
            }
          }
        }
      }
      dirs <- unique(dirs[dir.exists(dirs)])
      out$dirs <- dirs
      # The name part of an enrollment count file, in two halves. The parity
      # test fails on a namespace function whose text names the stored list.
      counts_tag <- paste0("_enrollment", "_counts_")
      paths <- character()
      for (d in dirs) {
        f <- list.files(d, full.names = TRUE)
        f <- f[!dir.exists(f)]
        f <- f[
          f == keep |
            grepl(counts_tag, basename(f), fixed = TRUE) |
            grepl("^skeleton_[0-9]+[.]qs2$", basename(f))
        ]
        paths <- c(paths, f)
      }
      if (file.exists(keep) && !dir.exists(keep)) {
        paths <- c(keep, paths)
      }
      for (p in unique(paths)) {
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
        cwd = getwd(),
        disk = if (kind == "tl") .cc36_disk(a[["path"]])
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
