# Usage: Rscript dev/cc36_golden_r1.R [<current tree> [<recording dir>]]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 1 of swereg #36 plan 3 splits six expressions into helpers:
#   - add_diagnoses_or_operations_or_cods_or_cancer() (kind "adoc")
#   - .validate_n_workers() (kind "vnw")
#   - .build_consort_dot() (kind "dot")
#   - .pack_matched_sets() (kind "pack")
#   - .overview_step_label() (kind "step")
#   - .tte_design_key_problems() (kind "design")
# This script compares the outputs of baseline commit ea16b682 with the
# outputs of the current tree. Each tree runs the same driver in its own
# Rscript process.
#
# The recorded inputs. A recorder process runs every tests/testthat/test-*.R
# file, with NOT_CRAN=true, on a probe copy of the baseline tree. The probe
# copy adds one statement at the start of each target. The statement saves the
# arguments of the call to a file, in every process that runs the probe copy,
# worker processes included. For an "adoc" call it also saves the allocated
# column slots of the skeleton and of the dataset. At the end of the call the
# probe saves whether the call returned or stopped, and the value. For an
# "adoc" call it also saves the skeleton and the dataset of the caller after
# the call, because the target changes both by reference.
#
# The recorder stops at the first test file with a failed or an errored test.
# After the last file it stops unless the skipped count is exactly 17 and the
# passed total is exactly 13189, the counts of the whole suite at ea16b682.
#
# Worker processes. Each process appends a line to a log at three points:
#   - a call of a target,
#   - a dispatch of a batch target,
#   - the start of a batch target.
# The script stops if the suite dispatches a batch target that the probe does
# not know, or does not dispatch one that it knows. It stops if a known batch
# target left no line from a worker process, because then the probe did not
# reach the workers. It stops if the number of saved calls of a process
# differs from its log lines, or if a saved call has no end record. The
# measured result is in the lines BATCH_TARGETS, WORKER_CALLS and
# RECORDED_CALLS.
#
# Both drivers replay every saved call, one item per call. A replay MUST give
# the outcome that the call had in the tests. In the baseline driver it MUST
# also give the value that the call gave in the tests, and for an "adoc" call
# the skeleton and the dataset of the caller after the call. CALLS_PER_FILE
# counts the calls of each test file.
#
# The synthetic inputs. At least one fixture per branch of each target. Each
# fixture is registered with the outcome it MUST have, "ok" or "error". An "ok"
# fixture checks the value of its branch. An "error" fixture names its
# message.
#
# The recorded content of each call: its value with every attribute, its
# visibility, every printed line, and the class and text of every condition.
# For "adoc", also the skeleton and the dataset of the caller after the call,
# and whether the value is the skeleton object of the caller. For "dot" and
# "pack", also the table of the caller after the call. The formals of the six
# targets are items too.
#
# No value is masked. As rule 4 of the contract requires, the driver drops the
# .internal.selfref pointer of a data.table, and records an environment by its
# bindings and a function by its text. Nothing else of a recorded value is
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
expected_passed <- 13189L
expected_skipped <- 17L

# The six targets: the kind of a call, the file, the header line and the
# formals that the probe records.
targets <- list(
  adoc = list(
    file = "add_diagnoses_and_operations.R",
    header = "add_diagnoses_or_operations_or_cods_or_cancer <- function(",
    formals = c(
      "skeleton",
      "dataset",
      "id_name",
      "diagnoses_or_operations_or_cods_or_cancer",
      "type",
      "cod_type",
      "diag_type"
    )
  ),
  vnw = list(
    file = "default_n_workers.R",
    header = ".validate_n_workers <- function(n_workers, what = \"n_workers\") {",
    formals = c("n_workers", "what")
  ),
  dot = list(
    file = "consort.R",
    header = ".build_consort_dot <- function(",
    formals = c(
      "flow",
      "eid",
      "label",
      "intervention_label",
      "comparator_label",
      "box_width",
      "criterion_labels",
      "inclusion_steps",
      "period_width"
    )
  ),
  pack = list(
    file = "r6_registrystudy_persistence.R",
    header = paste0(
      ".pack_matched_sets <- function(roster, sets_per_batch, id_col, ",
      "group_names) {"
    ),
    formals = c("roster", "sets_per_batch", "id_col", "group_names")
  ),
  step = list(
    file = "r6_tteplan_feasibility_overview.R",
    header = ".overview_step_label <- function(step, spec, eid) {",
    formals = c("step", "spec", "eid")
  ),
  design = list(
    file = "tteplan_read_spec.R",
    header = ".tte_design_key_problems <- function(spec, missing) {",
    formals = c("spec", "missing")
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
recorder <- function(pkg_root, rec_dir) {
  test_root <- file.path(pkg_root, "tests", "testthat")
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  setwd(pkg_root)
  calls_of <- function() {
    return(sort(list.files(rec_dir, pattern = "_call[.]rds$")))
  }
  kinds_all <- c("adoc", "vnw", "dot", "pack", "step", "design")
  files <- sort(basename(Sys.glob(file.path(test_root, "test-*.R"))))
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
# target reached a worker, and every target call in the log, in any process,
# has a saved call and an end record. Writes the index of the calls.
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
    adoc = ns$add_diagnoses_or_operations_or_cods_or_cancer,
    vnw = ns$.validate_n_workers,
    dot = ns$.build_consort_dot,
    pack = ns$.pack_matched_sets,
    step = ns$.overview_step_label,
    design = ns$.tte_design_key_problems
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
      v <- lapply(nm, function(n) clean(get(n, envir = x), c(seen, list(x))))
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
  # unserialize() and readRDS() do not keep the allocated column slots.
  realloc <- function(x) {
    if (data.table::is.data.table(x)) {
      return(data.table::setalloccol(x))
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
  # A table with `alloc` allocated column slots, as the caller had it.
  with_alloc <- function(x, alloc) {
    if (is.null(alloc) || !data.table::is.data.table(x)) {
      return(x)
    }
    # A table read from a file holds 0 slots, and the replay keeps that.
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
  # The content of a value for a comparison with the value of the tests.
  content <- function(x) {
    return(clean(realloc(x)))
  }
  # One call of `kind` with the arguments `a`. Returns the replay and the
  # extra content of the item.
  call_one <- function(kind, a) {
    before <- addr(a$skeleton)
    it <- run(do.call(fns[[kind]], a, quote = TRUE))
    extra <- if (identical(kind, "adoc")) {
      same <- !it$errored && !is.na(before) && identical(addr(it$value), before)
      list(
        value_is_skeleton = same,
        value = if (!same) clean(it$value),
        skeleton = clean(a$skeleton),
        dataset = clean(a$dataset)
      )
    } else if (identical(kind, "dot")) {
      list(value = clean(it$value), flow = clean(a$flow))
    } else if (identical(kind, "pack")) {
      list(value = clean(it$value), roster = clean(a$roster))
    } else {
      list(value = clean(it$value))
    }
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
    a <- r$args
    if (identical(r$kind, "adoc")) {
      a$skeleton <- with_alloc(a$skeleton, r$extra$alloc_skeleton)
      a$dataset <- with_alloc(a$dataset, r$extra$alloc_dataset)
    } else {
      a <- realloc(a)
    }
    x <- call_one(r$kind, a)
    put(tag, expect, x$it, x$extra)
    if (tree != "base") {
      next
    }
    if (identical(r$kind, "adoc")) {
      got <- list(
        skeleton = content(a$skeleton),
        dataset = content(a$dataset),
        value_is_skeleton = x$extra$value_is_skeleton,
        value = if (z$ok && !isTRUE(z$value_is_skeleton)) {
          content(x$it$value)
        }
      )
      want <- list(
        skeleton = content(z$skeleton),
        dataset = content(z$dataset),
        value_is_skeleton = z$ok && isTRUE(z$value_is_skeleton),
        value = if (z$ok && !isTRUE(z$value_is_skeleton)) content(z$value)
      )
    } else {
      got <- list(value = if (z$ok) content(x$it$value))
      want <- list(value = if (z$ok) content(z$value))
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
  syn <- function(kind, tag, expect, a, check = NULL, must = NULL) {
    tag <- paste0(kind, "_syn_", tag)
    x <- call_one(kind, a)
    put(tag, expect, x$it, x$extra, must)
    if (expect == "error" && is.null(must)) {
      stop("fixture ", tag, " names no message")
    }
    if (expect == "ok" && !shows(check, x$it$value, a)) {
      reach_fail(tag, "the value does not show the branch")
    }
    return(invisible(NULL))
  }

  # ---- The synthetic inputs of add_diagnoses_or_operations_or_cods_or_cancer
  # A skeleton of 3 persons: one annual row of 2014 and the weeks 2015-01 to
  # 2015-04. `slots = FALSE` gives a table with no allocated column slots, so
  # `:=` grows a new table.
  sk_of <- function(slots = TRUE) {
    sk <- data.table::data.table(
      id = rep(1:3, each = 5L),
      isoyear = rep(c(2014L, 2015L, 2015L, 2015L, 2015L), 3L),
      isoyearweek = rep(
        c("2014-**", "2015-01", "2015-02", "2015-03", "2015-04"),
        3L
      ),
      is_isoyear = rep(c(TRUE, FALSE, FALSE, FALSE, FALSE), 3L)
    )
    if (!slots) {
      sk <- unserialize(serialize(sk, NULL))
    }
    return(sk)
  }
  # Row 1 is before the first week of the skeleton, row 5 after its last
  # week. dodsdat is one week after indatum.
  ds_of <- function(slots = TRUE) {
    ds <- data.table::data.table(
      lopnr = c(1L, 1L, 2L, 3L, 2L),
      indatum = as.Date(c(
        "2014-06-02",
        "2015-01-07",
        "2015-01-14",
        "2015-01-07",
        "2016-03-01"
      )),
      dodsdat = as.Date(c(
        "2014-06-09",
        "2015-01-14",
        "2015-01-21",
        "2015-01-14",
        "2016-03-08"
      )),
      HDIA = c("I21", "I219", "C50", "F32", "I21"),
      DIA1 = c("E11", "", "I21", "Z00", NA),
      dia2 = c(NA, "I25", NA, "F33", NA),
      EKOD1 = c("X60", NA, NA, NA, NA),
      ICD7 = c(NA, NA, NA, NA, "4200"),
      icd9 = c(NA, "410A", NA, NA, NA),
      OP1 = c("AB12", "FNG05", NA, NA, NA),
      op2 = c(1L, 2L, 3L, 4L, 5L),
      MORSAK1 = c("J18", NA, NA, "J189", NA),
      ULORSAK = c(NA, "I21", NA, NA, NA),
      ICDO10 = c("C50", "C18", NA, NA, NA),
      icdo3 = c(NA, "C509", NA, "C61", NA)
    )
    if (!slots) {
      ds <- unserialize(serialize(ds, NULL))
    }
    return(ds)
  }
  adoc_args <- function(codes, type, cod_type = NULL, diag_type = NULL,
                        slots = TRUE) {
    a <- list(
      skeleton = sk_of(slots),
      dataset = ds_of(slots),
      id_name = "lopnr",
      diagnoses_or_operations_or_cods_or_cancer = codes,
      type = type
    )
    if (!is.null(cod_type)) a$cod_type <- cod_type
    if (!is.null(diag_type)) a$diag_type <- diag_type
    return(a)
  }
  # The (id, week) pairs where column `col` of skeleton `v` is TRUE.
  on <- function(v, col) {
    hit <- which(v[[col]])
    return(sort(paste(v$id[hit], v$isoyearweek[hit])))
  }
  no_na <- function(v, cols) {
    return(all(vapply(cols, function(cl) !anyNA(v[[cl]]), TRUE)))
  }
  syn(
    "adoc",
    "diags_both",
    "ok",
    adoc_args(
      list(mi = "I21", depr = c("F32", "!F33"), diab = "E11", ami9 = "410",
           none = "Q99"),
      "diags",
      diag_type = "both"
    ),
    function(v, a) {
      return(
        identical(on(v, "mi"), c("1 2014-**", "1 2015-02", "2 2015-03")) &&
          identical(on(v, "depr"), character()) &&
          identical(on(v, "diab"), "1 2014-**") &&
          identical(on(v, "ami9"), "1 2015-02") &&
          identical(on(v, "none"), character()) &&
          no_na(v, c("mi", "depr", "diab", "ami9", "none")) &&
          identical(
            a$dataset$isoyearweek,
            c("2014-**", "2015-02", "2015-03", "2015-02", "2016-09")
          ) &&
          !"XXX_EXCLUDE" %in% names(a$dataset) &&
          "mi" %in% names(a$skeleton)
      )
    }
  )
  syn(
    "adoc",
    "diags_both_ekod_icd7",
    "ok",
    adoc_args(list(x = "X60", ihd = "420"), "diags", diag_type = "both"),
    function(v, a) {
      return(
        identical(on(v, "x"), "1 2014-**") &&
          identical(on(v, "ihd"), character())
      )
    }
  )
  syn(
    "adoc",
    "diags_main",
    "ok",
    adoc_args(list(mi = "I21", diab = "E11"), "diags", diag_type = "main"),
    function(v, a) {
      return(
        identical(on(v, "mi"), c("1 2014-**", "1 2015-02")) &&
          identical(on(v, "diab"), character())
      )
    }
  )
  syn(
    "adoc",
    "diags_bad_type",
    "error",
    adoc_args(list(mi = "I21"), "diags", diag_type = "other"),
    must = "invalid diag_type"
  )
  syn(
    "adoc",
    "diags_null_type",
    "error",
    adoc_args(list(mi = "I21"), "diags"),
    must = "argument is of length zero"
  )
  syn(
    "adoc",
    "ops",
    "ok",
    adoc_args(list(fng = "FNG", num = "3", ab = c("AB", "!AB1")), "ops"),
    function(v, a) {
      return(
        identical(on(v, "fng"), "1 2015-02") &&
          identical(on(v, "num"), "2 2015-03") &&
          identical(on(v, "ab"), character())
      )
    }
  )
  cod_codes <- list(d = c("J18", "I21"))
  syn(
    "adoc",
    "cods_both",
    "ok",
    adoc_args(cod_codes, "cods", cod_type = "both"),
    function(v, a) {
      return(
        identical(on(v, "d"), c("1 2014-**", "1 2015-03", "3 2015-03")) &&
          identical(
            a$dataset$isoyearweek,
            c("2014-**", "2015-03", "2015-04", "2015-03", "2016-10")
          )
      )
    }
  )
  syn(
    "adoc",
    "cods_underlying",
    "ok",
    adoc_args(cod_codes, "cods", cod_type = "underlying"),
    function(v, a) identical(on(v, "d"), "1 2015-03")
  )
  syn(
    "adoc",
    "cods_multiple",
    "ok",
    adoc_args(cod_codes, "cods", cod_type = "multiple"),
    function(v, a) identical(on(v, "d"), c("1 2014-**", "3 2015-03"))
  )
  syn(
    "adoc",
    "cods_bad_type",
    "error",
    adoc_args(cod_codes, "cods", cod_type = "other"),
    must = "invalid cod_type"
  )
  syn(
    "adoc",
    "cods_null_type",
    "error",
    adoc_args(cod_codes, "cods"),
    must = "argument is of length zero"
  )
  syn(
    "adoc",
    "cancer",
    "ok",
    adoc_args(list(br = "C50", pr = "C61", co = "C18"),
              "cancer_without_morphology"),
    function(v, a) {
      return(
        identical(on(v, "br"), c("1 2014-**", "1 2015-02")) &&
          identical(on(v, "pr"), "3 2015-02") &&
          identical(on(v, "co"), "1 2015-02")
      )
    }
  )
  syn(
    "adoc",
    "bad_type",
    "error",
    adoc_args(list(mi = "I21"), "other"),
    must = "type %in%"
  )
  # No allocated column slots: `:=` grows new tables, the value is not the
  # skeleton of the caller, and the tables of the caller stay as they were.
  syn(
    "adoc",
    "no_slots",
    "ok",
    adoc_args(list(mi = "I21"), "diags", diag_type = "main", slots = FALSE),
    function(v, a) {
      return(
        identical(on(v, "mi"), c("1 2014-**", "1 2015-02")) &&
          !"mi" %in% names(a$skeleton) &&
          !"isoyearweek" %in% names(a$dataset)
      )
    }
  )

  # ---- The synthetic inputs of .validate_n_workers() -----------------------
  vnw_ok <- function(tag, n, want, what = NULL) {
    a <- list(n_workers = n)
    if (!is.null(what)) a$what <- what
    syn("vnw", tag, "ok", a, function(v, a) identical(v, want))
  }
  vnw_ok("one", 1, 1L)
  vnw_ok("int", 3L, 3L)
  vnw_ok("whole_double", 4, 4L, "caller()")
  vnw_ok("int_max", as.numeric(.Machine$integer.max), .Machine$integer.max)
  vnw_bad <- function(tag, n, must, what = NULL) {
    a <- list(n_workers = n)
    if (!is.null(what)) a$what <- what
    syn("vnw", tag, "error", a, must = must)
  }
  whole <- "n_workers: n_workers must be a single whole number in [1, "
  vnw_bad("character", "2", paste0(whole, .Machine$integer.max, "], got:"))
  vnw_bad("null", NULL, "got:  NULL")
  vnw_bad("length_two", c(1, 2), "got:  num [1:2] 1 2")
  vnw_bad("na", NA_real_, "got:  num NA")
  vnw_bad("na_logical", NA, "got:  logi NA")
  vnw_bad("inf", Inf, "got:  num Inf")
  vnw_bad("zero", 0, "got:  num 0")
  vnw_bad("negative", -1L, "got:  int -1")
  vnw_bad("fraction", 2.5, "got:  num 2.5")
  vnw_bad("above_int_max", 2^31, "got:  num 2.15e+09")
  vnw_bad("what", 0.5, "s1(): n_workers must be", what = "s1()")
  syn(
    "vnw",
    "missing",
    "error",
    list(),
    must = "argument \"n_workers\" is missing, with no default"
  )

  # ---- The synthetic inputs of .build_consort_dot() ------------------------
  flow_all <- function() {
    na <- NA_real_
    return(data.table::data.table(
      kind = c(
        "start",
        "exclusion",
        "exclusion",
        "selection",
        "itt_analysis",
        "analysis"
      ),
      step = c(
        "before_exclusions",
        "eligible_age",
        "eligible_no_cancer",
        "matched",
        "itt",
        "analysis"
      ),
      n_persons = c(1000, 900, 800, na, na, na),
      n_person_trials = c(5000, 4500, 4000, 3000, na, 2900),
      n_intervention = c(na, na, 1000, 1000, na, 980),
      n_comparator = c(na, na, 3000, 2000, na, 1920),
      change_kind = c(
        NA,
        NA,
        NA,
        NA,
        "Censored: administrative end",
        "Deviated: at time zero"
      ),
      change_persons = c(na, 100, 100, na, na, na),
      change_person_trials = c(na, 500, 500, na, 50, 40),
      change_intervention = c(na, na, na, na, 20, na),
      change_comparator = c(na, na, na, na, 30, 10)
    ))
  }
  # The arguments of a call. An argument in `...` replaces the default one,
  # and a NULL in `...` stays an argument.
  dot_args <- function(flow, ...) {
    a <- list(
      flow = flow,
      eid = "E-1",
      label = "Study A (women aged 50+)",
      intervention_label = "Drug \"X\"",
      comparator_label = "No 'drug'"
    )
    x <- list(...)
    for (nm in names(x)) {
      a[nm] <- list(x[[nm]])
    }
    return(a)
  }
  has <- function(v, ...) {
    return(all(vapply(c(...), function(s) grepl(s, v, fixed = TRUE), TRUE)))
  }
  hasnt <- function(v, ...) {
    return(!any(vapply(c(...), function(s) grepl(s, v, fixed = TRUE), TRUE)))
  }
  syn("dot", "null", "ok", dot_args(NULL), function(v, a) is.null(v))
  syn(
    "dot",
    "no_rows",
    "ok",
    dot_args(flow_all()[0L]),
    function(v, a) is.null(v)
  )
  syn(
    "dot",
    "full",
    "ok",
    dot_args(
      flow_all(),
      box_width = 4,
      criterion_labels = c(
        before_exclusions = "All 'person' trials",
        eligible_age = "Age 50+\\n(window)"
      ),
      inclusion_steps = "eligible_age",
      period_width = 4L
    ),
    function(v, a) {
      return(
        has(
          v,
          "digraph CONSORT_E_1 {",
          "width = 4.0];",
          "title [label = 'Study A\\n(women aged 50+)'",
          "n1 [label = 'All person trials\\n1,000 persons\\n5,000 person-trials'];",
          "Not meeting inclusion criteria",
          "- Age 50+ (window) (n = ",
          "fillcolor = '#FDEAEA', width = 5.6];",
          "(Drug X: 1,000 person-trials, No drug: 3,000 person-trials)",
          "stratified by the 4-week enrollment period",
          "n2 -> drawn;",
          "admin_end [label = 'Censored:\\nadministrative end\\n50 person-trials\\n(Drug X: 20 person-trials, No drug: 30 person-trials)'",
          "drawn -> admin_split [arrowhead = none];",
          "deviated [label = 'Deviated:\\nat time zero\\n40 person-trials'",
          "admin_split -> tz_split [arrowhead = none];",
          "(Drug X: 980 person-trials, No drug: 1,920 person-trials)",
          "tz_split -> analysis;"
        ) &&
          endsWith(v, "\n}")
      )
    }
  )
  syn(
    "dot",
    "one_eligibility_row",
    "ok",
    dot_args(
      flow_all()[c(1L, 6L)][, n_intervention := c(NA, NA)],
      intervention_label = NULL,
      comparator_label = NULL
    ),
    function(v, a) {
      return(
        has(
          v,
          "n1 [label = 'before_exclusions\\n1,000 persons",
          "n1 -> tz_split [arrowhead = none];",
          "label = 'Analysis dataset (per-protocol)\\n2,900 person-trials'"
        ) &&
          hasnt(v, "e1 [", "n2 [", "drawn [", "admin_end [")
      )
    }
  )
  syn(
    "dot",
    "default_arm_labels",
    "ok",
    dot_args(
      flow_all()[1:3],
      intervention_label = NULL,
      comparator_label = NULL
    ),
    function(v, a) {
      return(
        has(v, "(intervention: 1,000 person-trials, comparator: 3,000") &&
          hasnt(v, "analysis [")
      )
    }
  )
  pw <- function(tag, width, want, absent = character()) {
    a <- dot_args(flow_all()[c(1L, 4L)])
    a["period_width"] <- list(width)
    syn("dot", paste0("period_width_", tag), "ok", a, function(v, a) {
      return(has(v, want, "n1 -> drawn;") && hasnt(v, absent))
    })
  }
  pw("null", NULL, "comparator draw\\n3,000 person-trials", "incidence")
  pw("empty", integer(), "comparator draw\\n3,000 person-trials", "incidence")
  pw("one", 1L, "stratified by the entry week")
  pw("na", NA_integer_, "stratified by the entry week")
  pw("double", 6.7, "stratified by the 6-week enrollment period")
  syn(
    "dot",
    "itt_no_count",
    "ok",
    dot_args(flow_all()[c(1L, 5L)][, change_person_trials := c(NA, NA)]),
    function(v, a) hasnt(v, "admin_end")
  )
  syn(
    "dot",
    "itt_no_arms",
    "ok",
    dot_args(flow_all()[c(1L, 5L)][, change_intervention := c(NA, NA)]),
    function(v, a) {
      return(
        has(v, "administrative end\\n50 person-trials', style") &&
          has(v, "n1 -> admin_split [arrowhead = none];")
      )
    }
  )
  syn(
    "dot",
    "no_eligibility_rows",
    "ok",
    dot_args(flow_all()[6L]),
    function(v, a) {
      return(has(v, "n1 [label = 'NA\\nNA persons\\nNA person-trials'];"))
    }
  )
  syn(
    "dot",
    "two_arm_labels",
    "ok",
    dot_args(flow_all(), intervention_label = c("A", "B")),
    function(v, a) {
      return(has(v, "(A: 1,000 person-trials", "(B: 1,000 person-trials"))
    }
  )
  syn(
    "dot",
    "plain_label",
    "ok",
    dot_args(flow_all()[1:2], label = "Plain", criterion_labels = c(x = "y")),
    function(v, a) {
      return(has(v, "title [label = 'Plain',", "- eligible_age (n = "))
    }
  )
  syn(
    "dot",
    "bad_box_width",
    "error",
    dot_args(flow_all(), box_width = "wide"),
    must = "invalid format '%.1f'"
  )

  # ---- The synthetic inputs of .pack_matched_sets() ------------------------
  roster_of <- function() {
    return(data.table::data.table(
      lopnr = c(1L, 2L, 3L, 4L, 5L, 6L),
      set_id = c(10L, 10L, 20L, 20L, 30L, 30L),
      role = c("case", "control", "case", "control", "case", "control"),
      skeleton_id = c(1L, 2L, 3L, 4L, 5L, 6L)
    ))
  }
  pack_args <- function(roster = roster_of(), spb = 1, group_names = "a") {
    return(list(
      roster = roster,
      sets_per_batch = spb,
      id_col = "lopnr",
      group_names = group_names
    ))
  }
  syn(
    "pack",
    "one_set_per_batch",
    "ok",
    pack_args(),
    function(v, a) {
      return(
        identical(names(v), c("1", "2", "3")) &&
          all(vapply(v, nrow, 1L) == 2L) &&
          identical(v[["2"]]$set_id, c(20L, 20L))
      )
    }
  )
  syn(
    "pack",
    "two_sets_per_batch",
    "ok",
    pack_args(spb = 2L),
    function(v, a) {
      return(
        identical(names(v), c("1", "2")) &&
          identical(vapply(v, nrow, 1L), c(`1` = 4L, `2` = 2L))
      )
    }
  )
  across <- roster_of()
  across$skeleton_id <- c(1L, 2L, 1L, 4L, 5L, 6L)
  across$lopnr <- c(1L, 2L, 1L, 4L, 5L, 6L)
  syn(
    "pack",
    "repeat_across_batches",
    "ok",
    pack_args(across),
    function(v, a) length(v) == 3L
  )
  # Sets out of order: the sets keep their order of first appearance.
  shuffled <- roster_of()[c(3L, 1L, 4L, 2L, 5L, 6L)]
  syn(
    "pack",
    "first_appearance",
    "ok",
    pack_args(shuffled),
    function(v, a) {
      return(
        identical(v[["1"]]$lopnr, c(3L, 4L)) &&
          identical(v[["2"]]$lopnr, c(1L, 2L))
      )
    }
  )
  pack_bad <- function(tag, a, must) {
    syn("pack", tag, "error", a, must = c("set_matched_sets(): ", must))
  }
  pack_bad(
    "group_name",
    pack_args(group_names = c("a", "roster")),
    "`group_names` holds \"roster\", the rawbatch group"
  )
  pack_bad(
    "not_table",
    pack_args(as.data.frame(roster_of())),
    "`roster` must be a data.table with at least one row."
  )
  pack_bad(
    "no_rows",
    pack_args(roster_of()[0L]),
    "`roster` must be a data.table with at least one row."
  )
  pack_bad(
    "no_column",
    pack_args(roster_of()[, c("lopnr", "set_id")]),
    "`roster` has no column role, skeleton_id."
  )
  no_char <- roster_of()
  no_char$role <- factor(no_char$role)
  pack_bad("role_factor", pack_args(no_char), "the `role` column must be")
  for (col in c("lopnr", "set_id", "skeleton_id")) {
    r <- roster_of()
    data.table::set(r, i = 2L, j = col, value = NA)
    pack_bad(
      paste0("na_", col),
      pack_args(r),
      paste0("the `", col, "` column holds NA.")
    )
  }
  spb <- list(
    character = "2",
    two = c(1, 2),
    na = NA_real_,
    zero = 0,
    fraction = 1.5
  )
  for (nm in names(spb)) {
    pack_bad(
      paste0("sets_per_batch_", nm),
      pack_args(spb = spb[[nm]]),
      "`sets_per_batch` must be one positive whole number."
    )
  }
  two_persons <- roster_of()
  two_persons$skeleton_id <- c(1L, 2L, 1L, 4L, 5L, 6L)
  pack_bad(
    "two_persons",
    pack_args(two_persons),
    "skeleton_id 1 maps to more than one lopnr. One skeleton_id MUST map"
  )
  pack_bad(
    "repeat_in_batch",
    pack_args(across, spb = 2),
    "skeleton_id 1 is in batch 1 more than once."
  )

  # ---- The synthetic inputs of .overview_step_label() ----------------------
  crit <- function(name, impl) {
    out <- list(implementation = impl)
    if (!is.null(name)) out$name <- name
    return(out)
  }
  step_spec <- list(
    inclusion_criteria = list(
      criteria = list(
        crit("Age 50+", list(variable = "age50")),
        crit("Women", list(source_variable = "female", variable = "sex")),
        crit(
          "Combined",
          list(source_variable_combined = c("bmi", "obese"), variable = "x")
        )
      )
    ),
    exclusion_criteria = list(
      crit("Cancer", list(variable = "cancer")),
      crit("Lifetime cancer", list(source_variable = "cancer_lifetime")),
      crit(NULL, list(variable = "nameless")),
      crit("Also age", list(variable = "age50"))
    ),
    enrollments = list(
      list(
        id = "E1",
        additional_inclusion = list(crit("Diabetes 1", list(variable = "diab")))
      ),
      list(
        id = "E1",
        additional_inclusion = list(crit("Diabetes 2", list(variable = "diab"))),
        additional_exclusion = list(crit("Dementia", list(variable = "dem")))
      ),
      list(id = "E2")
    )
  )
  step_ok <- function(tag, step, want, eid = "E1") {
    syn(
      "step",
      tag,
      "ok",
      list(step = step, spec = step_spec, eid = eid),
      function(v, a) identical(v, want)
    )
  }
  step_ok("start", "before_exclusions", "Start: all person-trials")
  step_ok("not_eligible", "landmark_x", "landmark_x")
  step_ok("variable", "eligible_age50", "Incl. Age 50+")
  step_ok("source_variable", "eligible_female", "Incl. Women")
  step_ok("source_variable_not_variable", "eligible_sex", "eligible_sex")
  step_ok("combined", "eligible_no_obese", "Incl. Combined")
  step_ok("longest", "eligible_no_cancer_lifetime", "Excl. Lifetime cancer")
  step_ok("shorter", "eligible_no_cancer", "Excl. Cancer")
  step_ok("nameless", "eligible_nameless", "Excl. ")
  step_ok("last_enrollment", "eligible_diab", "Incl. Diabetes 2")
  step_ok("additional_exclusion", "eligible_no_dem", "Excl. Dementia")
  step_ok("other_enrollment", "eligible_diab", "eligible_diab", eid = "E2")
  step_ok("unknown_enrollment", "eligible_no_dem", "eligible_no_dem", "E9")
  step_ok("isoyear", "eligible_isoyear_2010", "Incl. enrollment calendar years")
  step_ok("no_match", "eligible_other", "eligible_other")
  syn(
    "step",
    "na_step",
    "error",
    list(step = NA_character_, spec = step_spec, eid = "E1"),
    must = "missing value where TRUE/FALSE needed"
  )
  syn(
    "step",
    "atomic_criteria",
    "error",
    list(
      step = "eligible_x",
      spec = list(exclusion_criteria = c("a", "b")),
      eid = "E1"
    ),
    must = "$ operator is invalid for atomic vectors"
  )

  # ---- The synthetic inputs of .tte_design_key_problems() ------------------
  design <- function(tag, spec, missing, want) {
    syn(
      "design",
      tag,
      "ok",
      list(spec = spec, missing = missing),
      function(v, a) identical(v, want)
    )
  }
  both_ok <- list(period_width = 4, admin_censoring_isoyearweek = "2020-05")
  design("none", list(), character(), character())
  design("valid", both_ok, character(), character())
  design("valid_integer", list(period_width = 1L), character(), character())
  design(
    "missing_both",
    list(),
    c("period_width", "admin_censoring_isoyearweek"),
    c("period_width is missing.", "admin_censoring_isoyearweek is missing.")
  )
  pw_whole <- "period_width MUST be one whole number of weeks. It holds: "
  bad_pw <- list(
    character = list("4", "\"4\""),
    list = list(list(4), "a list"),
    null = list(NULL, "no value"),
    two = list(c(1, 2), "1, 2"),
    na = list(NA_real_, "NA"),
    inf = list(Inf, "Inf"),
    fraction = list(2.5, "2.5"),
    above_int_max = list(3e9, "3e+09")
  )
  for (nm in names(bad_pw)) {
    s <- list(period_width = bad_pw[[nm]][[1L]])
    if (is.null(bad_pw[[nm]][[1L]])) s <- list(period_width = NULL)
    design(
      paste0("period_width_", nm),
      s,
      character(),
      paste0(pw_whole, bad_pw[[nm]][[2L]], ".")
    )
  }
  design(
    "period_width_zero",
    list(period_width = 0),
    character(),
    "period_width MUST be at least 1. It holds: 0."
  )
  design(
    "period_width_negative",
    list(period_width = -2L),
    "admin_censoring_isoyearweek",
    c(
      "admin_censoring_isoyearweek is missing.",
      "period_width MUST be at least 1. It holds: -2."
    )
  )
  acw <- paste0(
    "admin_censoring_isoyearweek MUST be one string YYYY-WW, with the week ",
    "from 01 to 53. It holds: "
  )
  bad_acw <- list(
    week_54 = list("2020-54", "\"2020-54\""),
    week_00 = list("2020-00", "\"2020-00\""),
    na = list(NA_character_, "\"NA\""),
    two = list(c("2020-01", "2020-02"), "\"2020-01\", \"2020-02\""),
    number = list(202005, "202005"),
    list = list(list("2020-05"), "a list"),
    null = list(NULL, "no value")
  )
  for (nm in names(bad_acw)) {
    s <- list(admin_censoring_isoyearweek = bad_acw[[nm]][[1L]])
    if (is.null(bad_acw[[nm]][[1L]])) {
      s <- list(admin_censoring_isoyearweek = NULL)
    }
    design(
      paste0("admin_", nm),
      s,
      character(),
      paste0(acw, bad_acw[[nm]][[2L]], ".")
    )
  }
  design(
    "both_bad",
    list(period_width = 0.5, admin_censoring_isoyearweek = "x"),
    character(),
    c(paste0(pw_whole, "0.5."), paste0(acw, "\"x\"."))
  )
  syn(
    "design",
    "missing_spec",
    "error",
    list(missing = character()),
    must = "argument \"spec\" is missing, with no default"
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
tmp <- tempfile("cc36_golden_r1_")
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
      extra <- list()
      if (identical(kind, "adoc")) {
        for (nm in c("skeleton", "dataset")) {
          if (data.table::is.data.table(a[[nm]])) {
            extra[[paste0("alloc_", nm)]] <- data.table::truelength(a[[nm]])
          }
        }
        # The tables of the caller, by reference, for the end record.
        .cc36_state[[id]] <- list(skeleton = a$skeleton, dataset = a$dataset)
      }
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
      after <- list(ok = ok, value = if (ok) value)
      if (identical(kind, "adoc")) {
        st <- .cc36_state[[id]]
        rm(list = id, envir = .cc36_state)
        after$value_is_skeleton <- ok &&
          data.table::is.data.table(value) &&
          data.table::is.data.table(st$skeleton) &&
          identical(
            data.table::address(value),
            data.table::address(st$skeleton)
          )
        if (after$value_is_skeleton) {
          after["value"] <- list(NULL)
        }
        after$skeleton <- st$skeleton
        after$dataset <- st$dataset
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
      "writeLines(as.character(Sys.getpid()), file.path(a[2], 'recorder_pid.txt'))",
      "do.call(recorder, as.list(a))"
    )
  )
  st <- system2(rscript, c(shQuote(rec_r), shQuote(probe_root), shQuote(rec_dir)))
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

drv_r <- script("driver", driver, "do.call(driver, as.list(a))")
roots <- c(base = base_root, now = current)
out <- file.path(tmp, paste0("out_", names(roots)))
st <- unlist(parallel::mclapply(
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
  mc.cores = 2L
))
if (
  length(st) != 2L ||
    any(st != 0L) ||
    !all(file.exists(file.path(out, "registry.rds")))
) {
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
