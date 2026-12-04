# Usage: Rscript dev/cc36_golden_r7.R [<current tree> [<recording dir>]]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 7 of swereg #36 plan 3 splits eight expressions into helpers:
#   - .protocol_specification() (kind "ps")
#   - .tte_arm_sizes() (kind "as")
#   - .build_forest_df() (kind "bfd")
#   - .validate_population_by_specs() (kind "vps")
#   - the TTEPlan generator. Its one changed method is initialize(), so a
#     call of TTEPlan$new() is a call of kind "tpi".
#   - .osf_window() (kind "ow")
#   - .acc_estimate_rows() (kind "aer")
#   - .s3_ett_dispatch() (kind "sed")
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
# which is the error the target gives when it forces the argument. The suite
# makes 3 such calls of ps. A replay passes a promise that stops with the same
# class and text.
# At the end of the call the probe saves whether the call returned or
# stopped, the value, and the arguments that the call can change by
# reference. A closure is such an argument, because it changes its own
# environment. At the end of a call of initialize(), the probe also saves the
# new TTEPlan object. No target reads or writes a file, so no directory is
# saved.
#
# The clock. initialize() stores Sys.time() in the field created_at, after
# the start of the call. The replay pins Sys.time() at the saved start time,
# so the created_at of a replay differs from the created_at of the test
# call. So the baseline driver compares a replay of tpi with its test call
# with created_at masked, and every other field in full. That is the only
# mask, and it is a measured time stamp. The two drivers compare every item
# in full, created_at included. No value of the other seven targets carries
# a time stamp or a run id, so each is checked against the value of its test
# call.
#
# The left-out test file. As in phases 2 to 6, the recorder does not run
# test-validation-evidence-version.R. The test fails on the probe copy when
# the probe copy edits an estimator file. This phase edits none, but the
# counts of phases 2 to 6 hold, so the recorder leaves it out.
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
# reach the workers. It stops if no worker process called sed, which the s3
# batch worker calls. It stops if the number of saved calls of a process
# differs from its log lines, or if a saved call has no end record. The
# measured result is in the lines BATCH_TARGETS, WORKER_CALLS and
# RECORDED_CALLS.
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
# a replay runs the code of the tree. A replay of tpi calls TTEPlan$new() of
# the tree. After the call the driver puts the state back.
#
# A replay MUST give the outcome that the call had in the tests. In the
# baseline driver, a replay MUST also give the value of the test call, and
# its arguments after the call. For tpi the value is the new object, which
# MUST equal the saved object except for created_at, and its schema version
# MUST equal the value of initialize() in the test call.
#
# The synthetic inputs. At least one fixture per branch of each target and of
# each helper that the split makes. Each fixture is registered with the
# outcome it MUST have, "ok" or "error". An "ok" fixture checks the value of
# its branch. An "error" fixture names its message. A fixture of as, bfd,
# aer or sed reads a recorded call again and changes one input. The driver
# builds the inputs of a fixture of ps, vps, tpi or ow. A synthetic call runs
# with Sys.time() fixed at 2026-01-01 00:00:00 UTC. One branch has no
# fixture, because no input reaches it: the empty row of .forest_df_row().
# .build_forest_df() passes it only the ids that $get_estimates() returned.
#
# The recorded content of each call:
#   - the value with every attribute, and its visibility,
#   - every printed line, and the class and text of every condition,
#   - each argument that is an environment, a data.table or a closure, after
#     the call.
# The formals of the eight targets are items too. For the TTEPlan generator
# the items also hold the names and formals of its public, private and
# active methods, and the content of its public and private fields.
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
# The counts above are those of the suite without this file. See the header.
left_out <- "test-validation-evidence-version.R"


# The eight targets: the kind of a call, the file and the header line of the
# probe, and the formals that the probe records. The probe goes after the
# first line from the header on that ends with "{".
targets <- list(
  ps = list(
    file = "protocol_table.R",
    header = ".protocol_specification <- function(spec, key, ctx) {",
    formals = c("spec", "key", "ctx")
  ),
  as = list(
    file = "r6_tteplan_feasibility_coverage.R",
    header = ".tte_arm_sizes <- function(plan) {",
    formals = "plan"
  ),
  bfd = list(
    file = "forest_data.R",
    header = ".build_forest_df <- function(",
    formals = c(
      "plan", "rates_slot", "irr_slot", "keep_ett_ids", "group_labels"
    )
  ),
  vps = list(
    file = "population_specs.R",
    header = ".validate_population_by_specs <- function(specs) {",
    formals = "specs"
  ),
  tpi = list(
    file = "r6_tteplan.R",
    header = "    initialize = function(",
    formals = c(
      "project_prefix", "skeleton_files", "global_max_isoyearweek", "ett"
    )
  ),
  ow = list(
    file = "tteplan_osf_text.R",
    header = ".osf_window <- function(impl) {",
    formals = "impl"
  ),
  aer = list(
    file = "tteplan_result_accessors.R",
    header = ".acc_estimate_rows <- function(plan, ett_id) {",
    formals = c("plan", "ett_id")
  ),
  sed = list(
    file = "tteplan_s2_s3_workers.R",
    header = ".s3_ett_dispatch <- function(",
    formals = c(
      "enrollment", "method", "weight_col", "ett_id", "subgroup_var",
      "conf_level", "horizon_rule", "follow_up"
    )
  )
)
kinds_all <- names(targets)
# The kinds that a worker process MUST call in the recording.
worker_kinds <- "sed"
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
  kinds_all <- c("ps", "as", "bfd", "vps", "tpi", "ow", "aer", "sed")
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
  # .s3_ett_dispatch() runs inside the s3 batch worker. A recording without
  # a worker call of it did not record what the brief requires.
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
    ps = ns$.protocol_specification,
    as = ns$.tte_arm_sizes,
    bfd = ns$.build_forest_df,
    vps = ns$.validate_population_by_specs,
    # A call of TTEPlan$new() of this tree. Its formals are those of
    # initialize().
    tpi = function(...) ns$TTEPlan$new(...),
    ow = ns$.osf_window,
    aer = ns$.acc_estimate_rows,
    sed = ns$.s3_ett_dispatch
  )
  value_of <- function(kind, v) {
    return(r6_fields(v))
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
    return(list(it = it, extra = extra))
  }

  # The fields of a TTEPlan object without the time stamp created_at.
  tpi_masked <- function(obj) {
    f <- r6_fields(obj)
    f$public$bindings$created_at <- NULL
    return(f)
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
    # The value of a call of initialize() is the schema version. The replay
    # returns the new object, which MUST equal the object of the test call
    # except for created_at. See the header.
    if (r$kind == "tpi") {
      got$value <- if (!x$it$errored) {
        list(
          schema = x$it$value$.__enclos_env__$private$.schema_version,
          object = tpi_masked(x$it$value)
        )
      }
      want$value <- if (z$ok) {
        list(schema = z$value, object = tpi_masked(realloc(z$obj)))
      }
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

  # ---- The synthetic inputs of .protocol_specification() ------------------
  ps <- function(tag, expect, spec, key, ctx, check = NULL, must = NULL) {
    syn(
      "ps",
      tag,
      expect,
      list(spec = spec, key = key, ctx = ctx),
      check,
      must
    )
  }
  ps_tx <- list(
    name = "Drug A",
    description = "Start drug A",
    arms = list(intervention = "Drug A", comparator = "No drug A"),
    implementation = list(
      variable = "rd_tx",
      intervention_value = TRUE,
      comparator_value = FALSE
    )
  )
  ps_washout <- function(name = NULL) {
    out <- list(implementation = list(
      type = "no_prior_value",
      source_variable = "rx_a",
      value = 1
    ))
    out["name"] <- list(name)
    return(out)
  }
  ps_enr <- list(
    id = "e1",
    treatment = ps_tx,
    additional_inclusion = list(
      list(type = "age_range", min = 18, max = 65),
      list(type = "isoyear_range", min = 2012, max = 2015),
      ps_washout("Named washout"),
      ps_washout()
    ),
    additional_exclusion = list(list(name = "Prior stroke"), list())
  )
  ps_ctx <- function(enrollment = ps_enr, label = "", sparse = NULL) {
    return(list(
      enrollment = enrollment,
      enrollment_id = "e1",
      outcome = list(
        name = "Death",
        role = "primary",
        description = "All-cause death"
      ),
      follow_up_label = label,
      follow_up_weeks = 52,
      sparse_specification = sparse
    ))
  }
  ps_spec <- list(
    inclusion_criteria = list(
      isoyears = c(2010, 2020),
      criteria = list(list(name = "Adult"), list())
    ),
    exclusion_criteria = list(list(name = "Prior cancer"), list()),
    follow_up = list(
      list(weeks = 52),
      list(weeks = 104, label = "Two years", only_enrollments = "e1"),
      list(weeks = 26, only_enrollments = list("e1", "e2"))
    ),
    target_trial = list(
      eligibility_criteria = list(specification = "Authored eligibility"),
      follow_up_period = list(specification = c("Authored A", "Authored B")),
      cc36_unknown = list(specification = "Authored unknown")
    )
  )
  ps("elig_full", "ok", ps_spec, "eligibility_criteria",
    ps_ctx(sparse = "Sparse rule line"),
    check = has(
      "Study period: ISO years 2010 to 2020",
      "Include: Adult",
      "Include: (not specified)",
      "Exclude: Prior cancer",
      "Exclude: (not specified)",
      "Include (enrollment e1): age 18 to 65",
      "Include (enrollment e1): ISO years 2012 to 2015",
      "Include (enrollment e1): Named washout",
      "Include (enrollment e1): No prior",
      "Exclude (enrollment e1): Prior stroke",
      "Exclude (enrollment e1): (not specified)",
      "Sparse rule line",
      "Authored eligibility"
    ))
  # Without a treatment name the washout rule is the prose of the spec.
  no_name <- ps_enr
  no_name$treatment$name <- NULL
  ps("elig_washout_no_tx_name", "ok", list(), "eligibility_criteria",
    ps_ctx(no_name),
    check = has("Include (enrollment e1): No prior rx_a equal to 1"))
  ps("elig_empty", "ok", list(), "eligibility_criteria", list(),
    check = function(v, a) identical(v, ""))
  ps("elig_bounds_missing", "ok", list(), "eligibility_criteria",
    ps_ctx(list(additional_inclusion = list(list(type = "age_range")))),
    check = has("age (not specified) to (not specified)"))
  ps("elig_not_washout_no_name", "ok", list(), "eligibility_criteria",
    ps_ctx(list(additional_inclusion = list(list(type = "has_event")))),
    check = has("Include (enrollment e1): (not specified)"))
  ps("elig_not_washout_tx_name", "ok", list(), "eligibility_criteria",
    ps_ctx(list(
      treatment = ps_tx,
      additional_inclusion = list(list(implementation = list(type = "x")))
    )),
    check = has("Include (enrollment e1): (not specified)"))
  ps("elig_criteria_null", "ok",
    list(inclusion_criteria = list(isoyears = NULL, criteria = NULL)),
    "eligibility_criteria", ps_ctx(list()),
    check = function(v, a) identical(v, ""))
  ps("treatment_arms", "ok", list(), "treatment_strategies", ps_ctx(),
    check = has(
      "Start drug A",
      "Intervention arm: Drug A",
      "Comparator arm: No drug A"
    ))
  ps("treatment_no_arms", "ok", list(), "treatment_strategies",
    ps_ctx(list(treatment = list(description = "Only text"))),
    check = function(v, a) identical(v, "Only text"))
  ps("assignment_arms", "ok", list(), "assignment_procedure", ps_ctx(),
    check = has("Arms compared: Drug A versus No drug A"))
  ps("assignment_no_arms", "ok", list(), "assignment_procedure",
    ps_ctx(list()), check = function(v, a) identical(v, ""))
  ps("outcome_role", "ok", list(), "outcome", ps_ctx(),
    check = has("Outcome: Death", "Role: primary", "All-cause death"))
  ps("outcome_no_role", "ok", list(), "outcome",
    list(outcome = list(name = "Death")),
    check = function(v, a) identical(v, "Outcome: Death"))
  ps("follow_up_weeks", "ok", ps_spec, "follow_up_period", ps_ctx(),
    check = has(
      "Start: time zero",
      "Horizons in the spec: 52 weeks, Two years (only enrollment e1),",
      "26 weeks (only enrollments e1, e2)",
      "This protocol describes the 52 week horizon",
      "Authored A\nAuthored B"
    ))
  ps("follow_up_label", "ok", ps_spec, "follow_up_period",
    ps_ctx(label = "Two years"),
    check = has("This protocol describes the Two years horizon"))
  ps("follow_up_none", "ok", list(), "follow_up_period", ps_ctx(),
    check = has("Horizons in the spec:\nThis protocol"))
  ps("follow_up_label_null", "error", list(), "follow_up_period",
    ps_ctx(label = NULL), must = "argument is of length zero")
  ps("unknown_key", "ok", ps_spec, "cc36_unknown", ps_ctx(),
    check = function(v, a) identical(v, "Authored unknown"))
  # A number selects the branch by its position, so 1 is the eligibility
  # branch and 2 the treatment branch.
  ps("key_number_1", "ok", list(), 1, ps_ctx(),
    check = has("Include (enrollment e1): age 18 to 65"))
  ps("key_number_2", "ok", list(), 2, ps_ctx(),
    check = has("Intervention arm: Drug A"))
  ps("key_null", "error", list(), NULL, ps_ctx(),
    must = "EXPR must be a length 1 vector")
  ps("ctx_atomic", "error", list(), "outcome", "cc36",
    must = "$ operator is invalid for atomic vectors")

  # ---- The synthetic inputs of .validate_population_by_specs() ------------
  vps <- function(tag, expect, specs, check = NULL, must = NULL) {
    syn("vps", tag, expect, list(specs = specs), check, must)
  }
  vps_msg <- "must be a non-empty character vector with no NA / empty entries"
  vps("null", "ok", NULL, check = function(v, a) identical(v, list()))
  vps("not_list", "error", "a",
    must = "population_by_specs must be a list of character vectors")
  vps("valid", "ok", list(a = c("x", "y"), b = "z"),
    check = function(v, a) identical(v, list(c("x", "y"), "z")))
  vps("duplicate", "ok", list(c("x", "y"), c("y", "x"), "z"),
    check = function(v, a) identical(v, list(c("x", "y"), "z")))
  vps("empty_list", "ok", list(), check = function(v, a) identical(v, list()))
  # A data frame is a list of its columns, and it stays a data frame.
  vps("data_frame", "ok", data.frame(a = c("x", "y")),
    check = function(v, a) is.data.frame(v) && identical(v[[1L]], c("x", "y")))
  vps("not_character", "error", list("x", 1), must = paste0("[[2]] ", vps_msg))
  vps("length_0", "error", list(character()), must = vps_msg)
  vps("has_na", "error", list(c("x", NA)), must = vps_msg)
  vps("has_empty", "error", list(c("x", "")), must = vps_msg)
  vps("null_element", "error", list("x", NULL, "y"), must = vps_msg)

  # ---- The synthetic inputs of .osf_window() --------------------------------
  ow <- function(tag, expect, impl, check = NULL, must = NULL) {
    syn("ow", tag, expect, list(impl = impl), check, must)
  }
  is_text <- function(want) {
    return(function(v, a) identical(v, want))
  }
  ow("lifetime", "ok", list(window = "lifetime_before_baseline",
                            window_weeks = 52),
     check = is_text("at any time before baseline"))
  ow("lifetime_both", "ok",
     list(window = "lifetime_before_and_after_baseline"),
     check = is_text("at any time before or after baseline"))
  ow("text_one_year", "ok", list(window = "52 weeks", window_weeks = 52),
     check = is_text("in the year before baseline"))
  ow("weeks_two_years", "ok", list(window_weeks = 104),
     check = is_text("in the 2 years before baseline"))
  ow("weeks_26", "ok", list(window_weeks = 26),
     check = is_text("in the 26 weeks before baseline"))
  ow("weeks_78", "ok", list(window_weeks = 78),
     check = is_text("in the 78 weeks before baseline"))
  ow("weeks_0", "ok", list(window_weeks = 0),
     check = is_text("in the 0 weeks before baseline"))
  ow("weeks_inf", "ok", list(window_weeks = Inf),
     check = is_text("at any time before baseline"))
  ow("number_window", "ok", list(window = 156),
     check = is_text("in the 3 years before baseline"))
  ow("logical_window", "ok", list(window = TRUE),
     check = is_text("in the 1 weeks before baseline"))
  ow("impl_null", "ok", NULL, check = is_text(NULL))
  ow("text_without_weeks", "ok", list(window = "2 years"),
     check = is_text(NULL))
  ow("weeks_text", "error", list(window_weeks = "abc"),
     must = "missing value where TRUE/FALSE needed")
  ow("weeks_na", "error", list(window_weeks = NA),
     must = "missing value where TRUE/FALSE needed")
  ow("weeks_two", "error", list(window_weeks = c(52, 104)),
     must = "'length = 2' in coercion to 'logical(1)'")
  ow("window_two", "error", list(window = c("a", "b")),
     must = "'length = 2' in coercion to 'logical(1)'")

  # ---- The synthetic inputs of TTEPlan$new() --------------------------------
  tpi <- function(tag, expect, a, check = NULL, must = NULL) {
    syn("tpi", tag, expect, a, check, must)
  }
  tpi_cols <- c(
    "enrollment_id", "outcome_var", "follow_up", "age_min", "age_max",
    "confounder_vars", "person_id_var", "treatment_var"
  )
  tpi_ett <- data.table::as.data.table(
    stats::setNames(as.list(paste0("v_", tpi_cols)), tpi_cols)
  )
  is_plan <- function(v, a) {
    return(
      inherits(v, "TTEPlan") && identical(v$project_prefix, a$project_prefix)
    )
  }
  tpi_args <- function(...) {
    out <- list(
      project_prefix = "cc36",
      skeleton_files = c("s1.qs2", "s2.qs2"),
      global_max_isoyearweek = "2020-52"
    )
    x <- list(...)
    out[names(x)] <- x
    return(out)
  }
  tpi("ett_absent", "ok", tpi_args(), check = is_plan)
  tpi("ett_null", "ok", tpi_args(ett = NULL), check = is_plan)
  tpi("ett_zero_rows", "ok",
    tpi_args(ett = data.table::data.table(x = integer())), check = is_plan)
  tpi("ett_full", "ok", tpi_args(ett = tpi_ett), check = function(v, a) {
    return(is_plan(v, a) && identical(nrow(v$ett), 1L))
  })
  tpi("prefix_two", "error", tpi_args(project_prefix = c("a", "b")),
    must = "project_prefix must be length 1")
  tpi("prefix_null", "error", tpi_args(project_prefix = NULL),
    must = "project_prefix must be length 1")
  tpi("files_empty", "error", tpi_args(skeleton_files = character()),
    must = "skeleton_files cannot be empty")
  tpi("ett_data_frame", "error", tpi_args(ett = as.data.frame(tpi_ett)),
    must = "ett must be a data.table or NULL")
  tpi("ett_list", "error", tpi_args(ett = list(a = 1)),
    must = "ett must be a data.table or NULL")
  tpi("ett_missing_columns", "error",
    tpi_args(ett = data.table::data.table(enrollment_id = "e1", age_min = 1)),
    must = paste(
      "ett missing required columns: outcome_var, follow_up, age_max,",
      "confounder_vars, person_id_var, treatment_var"
    ))
  tpi("prefix_missing", "error", tpi_args()[-1L],
    must = "argument \"project_prefix\" is missing, with no default")
  tpi("files_missing", "error", tpi_args()[-2L],
    must = "argument \"skeleton_files\" is missing, with no default")
  tpi("max_week_missing", "error", tpi_args()[-3L],
    must = "argument \"global_max_isoyearweek\" is missing, with no default")

  # ---- The derived inputs of .tte_arm_sizes() -------------------------------
  val <- function(x) x$it$value
  as_f <- template("as", function(r, z) {
    return(
      z$ok && nrow(z$value) >= 1L &&
        length(r$args$plan$spec$enrollments) >= 1L
    )
  })
  # Puts `n_int` and `n_cmp` eligible person-trials into the first matching
  # row of every enrollment, and 0 into the other rows.
  as_counts <- function(n_int, n_cmp) {
    return(function(r) {
      p <- r$args$plan
      ec <- p$enrollment_counts
      for (k in seq_along(ec)) {
        m <- ec[[k]]$matching
        if (!data.table::is.data.table(m) || nrow(m) == 0L) {
          next
        }
        m <- data.table::copy(m)
        first <- c(1, rep(0, nrow(m) - 1L))
        data.table::set(m, j = "n_intervention_total", value = n_int * first)
        data.table::set(m, j = "n_comparator_total", value = n_cmp * first)
        ec[[k]]$matching <- m
      }
      p$enrollment_counts <- ec
      return(r)
    })
  }
  as_ratio <- function(ratio, edit = identity) {
    return(function(r) {
      r <- edit(r)
      sp <- r$args$plan$spec
      for (k in seq_along(sp$enrollments)) {
        sp$enrollments[[k]]$treatment$implementation[
          "comparator_to_intervention_ratio"
        ] <- list(ratio)
      }
      r$args$plan$spec <- sp
      return(r)
    })
  }
  as_flags <- function(rarer, short, ratio_eligible) {
    return(function(x, r) {
      v <- val(x)
      return(
        nrow(v) >= 1L && identical(v$comparator_rarer[1L], rarer) &&
          identical(v$comparator_short[1L], short) &&
          identical(v$ratio_eligible[1L], ratio_eligible)
      )
    })
  }
  rec_syn("as", as_f, "no_matching", "ok", function(r) {
    r$args$plan$enrollment_counts <- list()
    return(r)
  }, check = function(x, r) nrow(val(x)) == 0L && ncol(val(x)) == 13L)
  rec_syn("as", as_f, "rarer", "ok", as_ratio(2, as_counts(10, 4)),
    check = as_flags(TRUE, FALSE, 0.4))
  rec_syn("as", as_f, "short", "ok", as_ratio(2, as_counts(10, 15)),
    check = as_flags(FALSE, TRUE, 1.5))
  rec_syn("as", as_f, "neither", "ok", as_ratio(2, as_counts(10, 30)),
    check = as_flags(FALSE, FALSE, 3))
  rec_syn("as", as_f, "ratio_null", "ok", as_ratio(NULL, as_counts(10, 15)),
    check = function(x, r) {
      return(
        as_flags(FALSE, FALSE, 1.5)(x, r) && is.na(val(x)$ratio_target[1L])
      )
    })
  rec_syn("as", as_f, "ratio_text", "ok", as_ratio("2", as_counts(10, 15)),
    check = as_flags(FALSE, TRUE, 1.5))
  rec_syn("as", as_f, "ratio_bad", "ok", as_ratio("cc36", as_counts(10, 15)),
    check = as_flags(FALSE, FALSE, 1.5),
    must = "NAs introduced by coercion")
  rec_syn("as", as_f, "no_intervention", "ok", as_ratio(2, as_counts(0, 5)),
    check = as_flags(FALSE, FALSE, NA_real_))
  rec_syn("as", as_f, "enrollment_not_in_spec", "ok", function(r) {
    sp <- r$args$plan$spec
    for (k in seq_along(sp$enrollments)) {
      sp$enrollments[[k]]$id <- paste0("cc36_", k)
    }
    r$args$plan$spec <- sp
    return(r)
  }, check = function(x, r) {
    v <- val(x)
    return(
      nrow(v) >= 1L && is.na(v$ratio_target[1L]) &&
        is.na(v$intervention[1L]) && is.na(v$comparator[1L])
    )
  })
  rec_syn("as", as_f, "spec_no_enrollments", "ok", function(r) {
    r$args$plan$spec$enrollments <- NULL
    return(r)
  }, check = function(x, r) nrow(val(x)) >= 1L && is.na(val(x)$ratio_target[1L]))

  # ---- The derived inputs of .build_forest_df() -----------------------------
  bfd_f <- template("bfd", function(r, z) {
    return(z$ok && data.table::is.data.table(z$value) && nrow(z$value) >= 2L)
  })
  bfd_ids <- function(r) {
    est <- r$args$plan$get_estimates()
    return(unique(as.character(est$ett_id)))
  }
  bfd_args <- function(...) {
    x <- list(...)
    return(function(r) {
      r$args[names(x)] <- x
      return(r)
    })
  }
  # Changes every stored result of the plan with `edit`.
  bfd_results <- function(edit) {
    return(function(r) {
      p <- r$args$plan
      res <- p$results_ett
      for (k in names(res)) {
        res[[k]] <- edit(res[[k]])
      }
      p$results_ett <- res
      return(r)
    })
  }
  # Drops `cols` from each slot of `slots`. A slot is a data.table or a list.
  drop_cols <- function(slots, cols) {
    return(function(res) {
      for (s in intersect(slots, names(res))) {
        d <- res[[s]]
        if (data.table::is.data.table(d)) {
          d <- data.table::copy(d)
          for (cl in intersect(cols, names(d))) {
            data.table::set(d, j = cl, value = NULL)
          }
        } else if (is.list(d)) {
          d[intersect(cols, names(d))] <- NULL
        }
        res[[s]] <- d
      }
      return(res)
    })
  }
  irr_slots <- c("irr_pp_trunc", "irr_pp", "irr_itt", "irr_itt_untrunc")
  rec_syn("bfd", bfd_f, "combo_mismatch", "error",
    bfd_args(rates_slot = "rates_pp_trunc", irr_slot = "irr_itt"),
    must = "name different estimand and weighting combinations")
  rec_syn("bfd", bfd_f, "unknown_slot", "error",
    bfd_args(rates_slot = "rates_cc36", irr_slot = "irr_cc36"),
    must = "unknown result slot: rates_cc36")
  rec_syn("bfd", bfd_f, "itt", "ok",
    bfd_args(rates_slot = "rates_itt", irr_slot = "irr_itt"),
    check = function(x, r) TRUE)
  rec_syn("bfd", bfd_f, "keep_with_labels", "ok", function(r) {
    ids <- rev(bfd_ids(r))
    r$args$keep_ett_ids <- c("cc36_absent", ids)
    r$args$group_labels <- paste0("G", seq_along(ids) + 1L)[
      c(length(ids) + 1L, seq_along(ids))
    ]
    r$args$group_labels[1L] <- "G_absent"
    return(r)
  }, check = function(x, r) {
    v <- val(x)
    ids <- rev(bfd_ids(r))
    return(
      identical(v$ett_id, ids[ids %in% v$ett_id]) &&
        all(startsWith(v$group_label, "G")) &&
        !"G_absent" %in% v$group_label
    )
  })
  rec_syn("bfd", bfd_f, "keep_without_labels", "ok", function(r) {
    r$args$keep_ett_ids <- rev(bfd_ids(r))
    r$args["group_labels"] <- list(NULL)
    return(r)
  }, check = function(x, r) all(is.na(val(x)$group_label)))
  rec_syn("bfd", bfd_f, "labels_without_keep", "ok", function(r) {
    r$args["keep_ett_ids"] <- list(NULL)
    r$args$group_labels <- "G"
    return(r)
  }, check = function(x, r) all(is.na(val(x)$group_label)))
  rec_syn("bfd", bfd_f, "keep_none_stored", "ok",
    bfd_args(keep_ett_ids = "cc36_absent", group_labels = "G"),
    check = function(x, r) is.null(val(x)))
  rec_syn("bfd", bfd_f, "no_irr", "ok",
    bfd_results(function(res) res[setdiff(names(res), irr_slots)]),
    check = function(x, r) is.null(val(x)))
  rec_syn("bfd", bfd_f, "no_interval", "ok",
    bfd_results(drop_cols(irr_slots, "IRR_lower")),
    check = function(x, r) is.null(val(x)))
  rec_syn("bfd", bfd_f, "no_outcome_description", "ok", function(r) {
    ett <- data.table::copy(r$args$plan$ett)
    if ("outcome_description" %in% names(ett)) {
      data.table::set(ett, j = "outcome_description", value = NULL)
    }
    r$args$plan$ett <- ett
    return(r)
  }, check = function(x, r) all(is.na(val(x)$outcome_description)))
  rec_syn("bfd", bfd_f, "ett_rows_absent", "ok", function(r) {
    r$args$plan$ett <- r$args$plan$ett[0L]
    return(r)
  }, check = function(x, r) TRUE)

  # ---- The derived inputs of .acc_estimate_rows() ---------------------------
  aer_f <- template("aer", function(r, z) {
    res <- r$args$plan$results_ett[[r$args$ett_id]]
    return(
      z$ok && data.table::is.data.table(z$value) && nrow(z$value) >= 2L &&
        !is.null(res$irr_pp_trunc) && !is.null(res$rates_pp_trunc)
    )
  })
  aer_res <- function(edit) {
    return(function(r) {
      p <- r$args$plan
      id <- r$args$ett_id
      res <- p$results_ett
      res[[id]] <- edit(res[[id]])
      p$results_ett <- res
      return(r)
    })
  }
  pp_rows <- function(v) v[v$estimand %in% "pp"]
  rec_syn("aer", aer_f, "absent_ett", "ok", function(r) {
    r$args$ett_id <- "cc36_absent"
    return(r)
  }, check = function(x, r) is.null(val(x)))
  rec_syn("aer", aer_f, "summary_only", "ok",
    aer_res(function(res) res["summary"]),
    check = function(x, r) {
      v <- val(x)
      return(nrow(v) == 1L && is.na(v$estimand) && identical(v$irr_stored, FALSE))
    })
  rec_syn("aer", aer_f, "empty_result", "ok", aer_res(function(res) list()),
    check = function(x, r) is.null(val(x)))
  rec_syn("aer", aer_f, "exempt", "ok", aer_res(function(res) {
    res$horizon_pp <- list(
      exempt = TRUE, follow_up = 999, reportable_weeks = 52, status = "cc36"
    )
    return(res)
  }), check = function(x, r) {
    v <- pp_rows(val(x))
    return(
      nrow(v) >= 1L && all(v$horizon_reportable_weeks == 999) &&
        all(v$horizon_status == "cc36")
    )
  })
  rec_syn("aer", aer_f, "not_exempt", "ok", aer_res(function(res) {
    res$horizon_pp <- list(
      exempt = FALSE, follow_up = 999, reportable_weeks = 52, status = "cc36"
    )
    return(res)
  }), check = function(x, r) all(pp_rows(val(x))$horizon_reportable_weeks == 52))
  rec_syn("aer", aer_f, "horizon_data_frame", "ok", aer_res(function(res) {
    res$horizon_pp <- data.frame(exempt = TRUE, follow_up = 7,
                                 reportable_weeks = 5)
    return(res)
  }), check = function(x, r) all(pp_rows(val(x))$horizon_reportable_weeks == 7))
  rec_syn("aer", aer_f, "horizon_atomic", "error", aer_res(function(res) {
    res$horizon_pp <- c(reportable_weeks = 3)
    return(res)
  }), must = "$ operator is invalid for atomic vectors")
  rec_syn("aer", aer_f, "irr_no_interval", "ok",
    aer_res(drop_cols("irr_pp_trunc", "IRR_upper")),
    check = function(x, r) {
      v <- val(x)
      return(
        identical(v$irr_stored[1L], TRUE) &&
          identical(v$irr_interval_stored[1L], FALSE)
      )
    })
  rec_syn("aer", aer_f, "irr_skipped", "ok", aer_res(function(res) {
    res$irr_pp_trunc <- list(skipped = TRUE, reason = "cc36")
    return(res)
  }), check = function(x, r) identical(val(x)$irr_stored[1L], FALSE))
  rec_syn("aer", aer_f, "rates_only", "ok", aer_res(function(res) {
    return(res[!grepl("^(irr|rd)_", names(res))])
  }), check = function(x, r) {
    v <- val(x)
    return(nrow(v) >= 1L && !any(v$irr_stored) && !any(v$rd_stored))
  })
  rec_syn("aer", aer_f, "rd_empty", "ok", aer_res(function(res) {
    res$rd_pp_trunc <- data.table::data.table()
    return(res)
  }), check = function(x, r) identical(val(x)$rd_stored[1L], FALSE))
  rec_syn("aer", aer_f, "time_zero_counts", "ok", aer_res(function(res) {
    res$n_trials_deviated_time_zero <- list(intervention = 3, comparator = 4)
    return(res)
  }), check = function(x, r) {
    v <- val(x)
    pp <- v$estimand %in% "pp"
    return(
      all(v$n_trials_deviated_time_zero_int[pp] == 3) &&
        all(v$n_trials_deviated_time_zero_cmp[pp] == 4) &&
        all(is.na(v$n_trials_deviated_time_zero_int[!pp]))
    )
  })

  # ---- The derived inputs of .s3_ett_dispatch() -----------------------------
  sed_f <- function(method, weight) {
    return(template("sed", function(r, z) {
      return(
        z$ok && identical(r$args$method, method) &&
          identical(r$args$weight_col, weight) &&
          !is.null(r$args$horizon_rule)
      )
    }))
  }
  sed_args <- function(...) {
    x <- list(...)
    return(function(r) {
      r$args[names(x)] <- x
      return(r)
    })
  }
  sed_drop <- function(...) {
    nm <- c(...)
    return(function(r) {
      r$args <- r$args[setdiff(names(r$args), nm)]
      return(r)
    })
  }
  slots_are <- function(...) {
    want <- c(...)
    return(function(x, r) identical(sort(names(val(x))), sort(want)))
  }
  skipped <- function(slot) {
    return(function(x, r) isTRUE(val(x)[[slot]]$skipped))
  }
  sed_rd_pp <- sed_f("risk_difference", "analysis_weight_pp_trunc")
  sed_rd_itt_u <- sed_f("risk_difference", "ipw")
  sed_irr <- sed_f("irr", "analysis_weight_pp_trunc")
  sed_sum <- template("sed", function(r, z) {
    return(z$ok && identical(r$args$method, "summary_and_rates"))
  })
  rec_syn("sed", sed_irr, "unknown_method", "error",
    sed_args(method = "cc36"), must = "Unknown method: cc36")
  rec_syn("sed", sed_irr, "unknown_method_lazy", "error",
    function(r) sed_args(method = "cc36")(sed_drop(
      "enrollment", "ett_id", "conf_level", "subgroup_var"
    )(r)),
    must = "Unknown method: cc36")
  rec_syn("sed", sed_irr, "method_null", "error",
    sed_args(method = NULL), must = "argument is of length zero")
  rec_syn("sed", sed_sum, "summary_no_conf_level", "ok",
    sed_drop("conf_level", "subgroup_var", "horizon_rule", "follow_up"),
    check = slots_are("summary", "rates_pp_trunc", "rates_pp"))
  rec_syn("sed", sed_irr, "irr_conf_level_missing", "ok",
    sed_drop("conf_level"), check = skipped("irr_pp_trunc"),
    must = "argument \"conf_level\" is missing, with no default")
  rec_syn("sed", sed_irr, "irr_conf_level_bad", "ok",
    sed_args(conf_level = "cc36"), check = skipped("irr_pp_trunc"),
    must = "irr_pp_trunc failed for")
  rec_syn("sed", sed_irr, "irr_ipw", "ok",
    sed_args(weight_col = "ipw"), check = slots_are("irr_itt_untrunc"))
  rec_syn("sed", sed_irr, "rates_pp", "ok",
    sed_args(method = "rates"), check = slots_are("rates_pp_trunc"))
  rec_syn("sed", sed_irr, "rates_bad_weight", "ok",
    sed_args(method = "rates", weight_col = "cc36_weight"),
    check = skipped("rates_cc36_weight"), must = "rates_cc36_weight failed for")
  rec_syn("sed", sed_rd_pp, "rd_no_rule", "ok",
    sed_args(horizon_rule = NULL),
    check = slots_are("rd_pp_trunc", "rd_curve_pp_trunc"))
  rec_syn("sed", sed_rd_itt_u, "rd_untrunc_rule", "ok", identity,
    check = slots_are("rd_itt_untrunc", "rd_curve_itt_untrunc"))
  rec_syn("sed", sed_rd_pp, "rd_bad_conf_level", "ok",
    sed_args(conf_level = "cc36"),
    check = function(x, r) TRUE, must = "rd_pp_trunc failed for")
  rec_syn("sed", sed_rd_pp, "horizon", "ok",
    sed_args(method = "horizon", subgroup_var = character()),
    check = slots_are("horizon_pp"))
  rec_syn("sed", sed_rd_itt_u, "horizon_itt_untrunc", "ok",
    sed_args(method = "horizon", subgroup_var = NULL),
    check = slots_are("horizon_itt"))
  rec_syn("sed", sed_rd_pp, "horizon_no_rule", "error",
    sed_args(method = "horizon", horizon_rule = NULL),
    must = "needs the minimum-events rule, and the item carries none.")
  rec_syn("sed", sed_rd_pp, "irr_by_subgroup_no_rule", "ok",
    sed_args(method = "irr_by_subgroup", horizon_rule = NULL,
             subgroup_var = "cc36_absent"),
    check = slots_are("subgroup_cc36_absent_pp"))
  rec_syn("sed", sed_rd_itt_u, "irr_by_subgroup_untrunc", "ok",
    sed_args(method = "irr_by_subgroup", subgroup_var = "cc36_absent"),
    check = slots_are("subgroup_cc36_absent_itt"))
  sed_sub <- template("sed", function(r, z) {
    return(
      z$ok && identical(r$args$method, "irr_by_subgroup") &&
        identical(r$args$weight_col, "analysis_weight_pp_trunc")
    )
  })
  rec_syn("sed", sed_sub, "irr_by_subgroup_rule_absent_variable", "error",
    sed_args(subgroup_var = "cc36_absent"), must = "cc36_absent")
  rec_syn("sed", sed_sub, "horizon_subgroup", "ok",
    sed_args(method = "horizon"), check = function(x, r) {
      return(length(val(x)) == 2L && names(val(x))[1L] == "horizon_pp")
    })
  rec_syn("sed", sed_irr, "emtest_absent_variable", "ok",
    sed_args(method = "effect_modification_test",
             subgroup_var = "cc36_absent"),
    check = function(x, r) "emtest_cc36_absent_pp" %in% names(val(x)))
  # ---- Formals ---------------------------------------------------------------
  fm <- function(f) {
    return(lapply(formals(f), deparse))
  }
  gen <- ns$TTEPlan
  save_item("formals", c(
    lapply(fns[setdiff(names(fns), "tpi")], fm),
    list(tpi = fm(gen$public_methods$initialize))
  ))
  # The TTEPlan generator: the names and formals of its methods, and the
  # content of its fields.
  save_item("generator", list(
    public_methods = lapply(gen$public_methods, fm),
    private_methods = lapply(gen$private_methods, fm),
    active = lapply(gen$active, fm),
    public_fields = clean(gen$public_fields),
    private_fields = clean(gen$private_fields)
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
tmp <- tempfile("cc36_golden_r7_")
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
            returnValue("cc36-abnormal"),
            .(if (kind == "tpi") quote(self))
          )),
          TRUE
        ),
        envir = env
      )
      return(invisible(NULL))
    }
    # `obj` is the new TTEPlan object at the end of a call of initialize(),
    # and NULL for every other kind.
    .cc36_done <- function(id, kind, value, obj = NULL) {
      ok <- !identical(value, "cc36-abnormal")
      st <- .cc36_state[[id]]
      rm(list = id, envir = .cc36_state)
      keep <- ok
      saveRDS(
        list(ok = ok, value = if (keep) value, refs = st$refs, obj = obj),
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
pre[!pre %in% kinds] <- "formals_and_generator"
cat("ITEMS", paste(names(table(pre)), table(pre), collapse = " "), "\n")
cat("GOLDEN_SAME", length(all_names), "\n")
