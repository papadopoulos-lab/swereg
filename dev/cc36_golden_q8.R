# Usage: Rscript dev/cc36_golden_q8.R [<current tree>]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 8 of swereg #36 plan 2 splits .tte_mde_check_level(), add_rx() and
# .build_cohort_flow() into helpers. This script compares the outputs of
# baseline commit 62f2ba89 with the outputs of the current tree. Each tree runs
# the same driver in its own Rscript process.
#
# The recorded inputs. A recorder process runs the 25 test files of the phase
# list on a probe copy of the baseline tree, which holds the baseline tests.
# The probe copy adds one statement at the start of each target. The statement
# saves the arguments of the call to a file, in every process that runs the
# probe copy, worker processes included. For add_rx() it also saves the
# allocated column slots of the skeleton. It also saves the kind of expression
# that the caller passed as `skeleton`: a name, a `$`, `[[` or `@` chain, or
# another expression. At the end of the call the probe saves whether the call
# returned or stopped, and the value. A failed, errored or skipped test stops
# the script. The total of passed expectations MUST be 2090, the count of the
# same files on a clean copy of the baseline. A call that has no end record
# stops the script.
#
# Both drivers replay every saved call, one entry per call. A replay MUST give
# the outcome that the call had in the tests. In the baseline driver it MUST
# also give the value that the call gave in the tests. add_rx() replays with
# the skeleton bound in a new environment, under an expression of the same
# kind. CALLS_PER_FILE counts the calls of each test file.
#
# Worker processes. Each process appends a line to a log at three points:
#   - a call of a target,
#   - a dispatch of a batch target,
#   - the start of a batch target.
# The script stops if the test files dispatch a batch target that the probe
# does not know. It stops if a known batch target left no line from a worker
# process, because then the probe did not reach the workers. A call of a target
# in a worker process is saved like any other call and replayed. The script
# stops if the number of saved calls of a process differs from its log lines.
# The measured result is in the lines BATCH_TARGETS, WORKER_CALLS and
# RECORDED_CALLS.
#
# The synthetic inputs. At least one fixture per branch that the tests reach.
# Each fixture is registered with the outcome it MUST have, "ok" or "error".
# An "ok" fixture checks the value of its branch. An "error" fixture names its
# message.
#
# The recorded content.
#   - Every call: its value with every attribute, its visibility, every printed
#     line, and the class and text of every condition.
#   - add_rx(): the caller's `skeleton` binding after the call: its columns,
#     its key, its values, every attribute and its truelength. Also whether
#     the binding is the object the caller passed, and whether the returned
#     value is the object of the binding.
#   - The formals of the three targets.
#
# No value is masked. The driver drops the .internal.selfref pointer of a
# data.table, as rule 4 of the contract requires, and nothing else of a
# recorded value.
#
# Both drivers run with the JIT compiler off, so that the class of a
# missing-argument error does not depend on the size of a function.
#
# The verdict is FIXTURE_COVERAGE_OK <n fixtures>, then GOLDEN_SAME <n items>
# and exit 0. In the baseline driver, a fixture that misses its outcome prints
# REACH_FAIL and exits 1. A differing item prints its name and exits 1.

args <- commandArgs(TRUE)
repo <- normalizePath(getwd())
current <- normalizePath(if (length(args) >= 1L) args[1] else repo)
expected_passed <- 2090L

# The three targets: the kind of a call, the file, the header line and the
# formals that the probe records.
targets <- list(
  level = list(
    file = "tte_mde.R",
    header = ".tte_mde_check_level <- function(v, nm) {",
    formals = c("v", "nm")
  ),
  rx = list(
    file = "add_rx.R",
    header = "add_rx <- function(",
    formals = c("skeleton", "lmed", "id_name", "codes", "source", "rxs")
  ),
  flow = list(
    file = "consort.R",
    header = ".build_cohort_flow <- function(",
    formals = c(
      "ec",
      "analysis_n",
      "analysis_n_intervention",
      "analysis_n_comparator",
      "itt_n_intervention",
      "itt_n_comparator"
    )
  )
)
kinds_all <- names(targets)

# ---- The recorder: the inputs of the phase test files ---------------------
recorder <- function(pkg_root, rec_dir, log_file, batch_targets, n_expected) {
  test_root <- file.path(pkg_root, "tests", "testthat")
  batch_targets <- strsplit(batch_targets, ",", fixed = TRUE)[[1L]]
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  setwd(pkg_root)
  calls_of <- function() {
    return(sort(list.files(rec_dir, pattern = "_call[.]rds$")))
  }
  kinds_all <- c("level", "rx", "flow")
  files <- paste0(
    "test-",
    c(
      "tte_mde",
      "issue56_flagged",
      "add_rx_treatment_period",
      "add_rx_exclusion",
      "add_column_headroom",
      "add_rx_annual_rows_and_duration",
      "code_registry_contract",
      "entry_columns_parity",
      "consort-excluded-groups",
      "cohort_flow",
      "consort-landmark-labels",
      "sparse-report",
      "exhibit-reader-labels",
      "export_tables_accessor_parity",
      "dt-alloc-registry",
      "phase-order-commutativity",
      "skeleton_schema_invariants",
      "add_doc_examples",
      "registrystudy",
      "r6_skeleton",
      "tte_spec",
      "swereg51-fixes",
      "s1b-sparse-rule",
      "comparator-draw-naming",
      "imports_runtime_present"
    ),
    ".R"
  )
  Sys.setenv(NOT_CRAN = "true")
  total <- c(failed = 0L, errored = 0L, skipped = 0L, passed = 0L)
  for (f in files) {
    before <- calls_of()
    res <- NULL
    utils::capture.output(
      res <- as.data.frame(suppressWarnings(suppressMessages(
        testthat::test_file(file.path(test_root, f), reporter = "silent")
      )))
    )
    new <- setdiff(calls_of(), before)
    kinds <- vapply(
      new,
      function(x) readRDS(file.path(rec_dir, x))$kind,
      ""
    )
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
    total <- total + n
    cat("TESTS", f, paste(names(n), n), "\n")
    if (nrow(res) == 0L || sum(n[c("failed", "errored", "skipped")]) > 0L) {
      cat("RECORDER_TESTS_NOT_CLEAN", f, "\n")
      quit(status = 1L)
    }
  }
  cat("TESTS_TOTAL", paste(names(total), total), "\n")
  if (total[["passed"]] != as.integer(n_expected)) {
    cat(
      "RECORDER_TESTS_TOTAL_WRONG",
      total[["passed"]],
      "expected",
      n_expected,
      "\n"
    )
    quit(status = 1L)
  }
  # The batch targets that the test files dispatch, then the calls in other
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
    cat("BATCH_TARGETS_NOT_PROBED\n")
    quit(status = 1L)
  }
  other <- pid != as.character(Sys.getpid())
  kinds <- c(kinds_all, batch_targets)
  n <- vapply(kinds, function(k) sum(what[other] == k), 1L)
  cat("WORKER_CALLS", paste(kinds, n), "\n")
  if (any(n[-seq_along(kinds_all)] == 0L)) {
    cat("WORKER_PROBE_NOT_REACHED\n")
    quit(status = 1L)
  }
  # Every target call in the log, in any process, has a saved call and an end
  # record.
  calls <- calls_of()
  per_pid_log <- table(pid[what %in% kinds_all])
  per_pid_rec <- table(sub("_.*$", "", calls))
  if (
    !identical(
      as.list(per_pid_log)[sort(names(per_pid_log))],
      as.list(per_pid_rec)[sort(names(per_pid_rec))]
    )
  ) {
    cat("RECORD_NOT_EVERY_CALL\n")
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
  worker_calls <- sum(sub("_.*$", "", calls) != as.character(Sys.getpid()))
  cat("RECORDED_CALLS", length(calls), "of them in workers", worker_calls, "\n")
  writeLines(calls, file.path(rec_dir, "index.txt"))
}

# ---- The driver ------------------------------------------------------------
driver <- function(pkg_root, rec_dir, out_file, tree, replay_dir, base_root) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  ns <- asNamespace("swereg")
  data.table::setDTthreads(2L)
  # The class of a missing-argument error depends on whether the JIT compiled
  # the function. The JIT compiles a function after some calls, by its size.
  compiler::enableJIT(0L)
  dir.create(replay_dir)
  setwd(replay_dir)
  # Content only. A function becomes its text.
  clean <- function(x) {
    if (is.function(x) || is.language(x)) {
      return(list(text = deparse(x)))
    }
    if (is.environment(x)) {
      stop("an environment in a recorded value")
    }
    if (typeof(x) == "externalptr") {
      stop("an external pointer in a recorded value")
    }
    at <- attributes(x)
    at$.internal.selfref <- NULL
    if (is.list(x)) {
      y <- lapply(seq_along(x), function(i) clean(.subset2(x, i)))
      return(list(list = y, attributes = lapply(at, clean)))
    }
    if (!is.null(at)) {
      attributes(x) <- NULL
      return(list(value = x, attributes = lapply(at, clean)))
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
  items <- list()
  registry <- list()
  produced <- character()
  put <- function(tag, expect, it, extra, must = NULL) {
    if (!is.null(items[[tag]])) {
      stop("duplicate fixture ", tag)
    }
    registry[[tag]] <<- expect
    items[[tag]] <<- c(
      it[c("visible", "errored", "printed", "conditions")],
      extra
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
    produced <<- c(produced, tag)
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
  # One add_rx() call. The skeleton is bound in a new environment under an
  # expression of kind `how`, and the call is evaluated in that environment.
  # The record holds the caller's binding after the call.
  call_rx <- function(a, skeleton, how) {
    e <- new.env(parent = globalenv())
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
    rest <- lapply(a[names(a) != "skeleton"], function(v) call("quote", v))
    cl <- as.call(c(
      list(ns$add_rx),
      if (!is.null(skeleton)) list(skeleton = sk_expr),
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

  # ---- The recorded calls --------------------------------------------------
  index <- readLines(file.path(rec_dir, "index.txt"))
  for (k in seq_along(index)) {
    r <- readRDS(file.path(rec_dir, index[k]))
    z <- readRDS(file.path(
      rec_dir,
      sub("_call[.]rds$", "_after.rds", index[k])
    ))
    expect <- if (z$ok) "ok" else "error"
    tag <- sprintf("%s_rec_%05d", r$kind, k)
    a <- r$args
    if (identical(r$kind, "level")) {
      it <- run(do.call(ns$.tte_mde_check_level, a, quote = TRUE))
      put(tag, expect, it, list(value = clean(it$value)))
    } else if (identical(r$kind, "rx")) {
      a[names(a) != "skeleton"] <- realloc(a[names(a) != "skeleton"])
      sk <- with_alloc(a$skeleton, r$extra$alloc)
      x <- call_rx(a, sk, r$extra$how)
      it <- x$it
      put(tag, expect, it, list(value = clean(it$value), caller = x$caller))
    } else {
      a <- realloc(a)
      it <- run(do.call(ns$.build_cohort_flow, a, quote = TRUE))
      put(tag, expect, it, list(value = clean(it$value)))
    }
    if (
      tree == "base" &&
        z$ok &&
        !identical(clean(realloc(it$value)), clean(realloc(z$value)))
    ) {
      reach_fail(
        tag,
        paste(
          "the value is not the value of the tests at",
          first_path(clean(realloc(it$value)), clean(realloc(z$value)))
        )
      )
    }
  }

  # A check that stops is a check that failed.
  shows <- function(check, ...) {
    return(tryCatch(isTRUE(check(...)), error = function(e) FALSE))
  }

  # ---- The synthetic inputs of .tte_mde_check_level() ----------------------
  lvl <- function(tag, expect, v, nm, must = NULL) {
    tag <- paste0("level_syn_", tag)
    it <- run(ns$.tte_mde_check_level(v, nm))
    put(tag, expect, it, list(value = clean(it$value)), must)
    if (expect == "error" && is.null(must)) {
      stop("fixture ", tag, " names no message")
    }
    if (expect == "ok" && !(identical(it$value, v) && isFALSE(it$visible))) {
      reach_fail(tag, "the value is not `v`, invisibly")
    }
    return(invisible(NULL))
  }
  pw <- "`power` must be a single finite number with 0.5 <= power < 1."
  cl_msg <- "`conf_level` must be a single number strictly between 0 and 1."
  lvl("power_low_edge", "ok", 0.5, "power")
  lvl("power_mid", "ok", 0.8, "power")
  lvl("power_integer", "error", 1L, "power", pw)
  lvl("power_text", "error", "0.8", "power", pw)
  lvl("power_two", "error", c(0.8, 0.9), "power", pw)
  lvl("power_empty", "error", numeric(0), "power", pw)
  lvl("power_na", "error", NA_real_, "power", pw)
  lvl("power_inf", "error", Inf, "power", pw)
  lvl("power_below", "error", 0.49, "power", pw)
  lvl("power_one", "error", 1, "power", pw)
  lvl("conf_mid", "ok", 0.95, "conf_level")
  lvl("conf_small", "ok", 1e-9, "conf_level")
  lvl("conf_text", "error", "0.95", "conf_level", cl_msg)
  lvl("conf_two", "error", c(0.9, 0.95), "conf_level", cl_msg)
  lvl("conf_na", "error", NA_real_, "conf_level", cl_msg)
  lvl("conf_zero", "error", 0, "conf_level", cl_msg)
  lvl("conf_one", "error", 1, "conf_level", cl_msg)
  lvl("conf_negative", "error", -0.1, "conf_level", cl_msg)
  lvl(
    "other_name",
    "error",
    2,
    "level",
    "`level` must be a single number strictly between 0 and 1."
  )
  lvl("null_name", "error", 2, NULL, "` must be a single number strictly")

  # ---- The synthetic inputs of add_rx() ------------------------------------
  # A skeleton of persons 1 to 3: annual rows to 2019, then weekly rows
  # 2020-01 to 2020-53.
  skel <- function(ids = 1:3) {
    return(ns$create_skeleton(
      ids,
      isoyear_min = 2020L,
      isoyearweek_max = "2020-53"
    ))
  }
  lm <- function(...) {
    x <- data.table::data.table(...)
    return(x)
  }
  base_lmed <- function() {
    return(lm(
      lopnr = c(1L, 1L, 2L, 3L),
      edatum = as.Date(c(
        "2020-01-06",
        "2019-12-20",
        "2020-03-02",
        "2020-06-01"
      )),
      fddd = c(30, 40, 14, 7),
      atc = c("N06AB06", "C10AA01", "C10AX09", "N05BA01"),
      produkt = c("Sertralin", "Simvastatin", "Ezetimib", "Oxazepam")
    ))
  }
  rx <- function(
    tag,
    expect,
    lmed = base_lmed(),
    skeleton = skel(),
    check = NULL,
    must = NULL,
    how = "name",
    alloc = NULL,
    ...
  ) {
    tag <- paste0("rx_syn_", tag)
    a <- c(list(skeleton = skeleton, lmed = lmed), list(...))
    # setalloccol() does not shrink a table. A table read back from a
    # serialization holds 0 slots, as a table read from a file does.
    if (identical(alloc, 0L)) {
      skeleton <- unserialize(serialize(skeleton, NULL))
      stopifnot(data.table::truelength(skeleton) == 0L)
    }
    x <- call_rx(a, skeleton, how)
    put(
      tag,
      expect,
      x$it,
      list(value = clean(x$it$value), caller = x$caller),
      must
    )
    if (expect == "error" && is.null(must)) {
      stop("fixture ", tag, " names no message")
    }
    if (expect == "ok" && !shows(check, x$it$value, x$caller)) {
      reach_fail(tag, "the skeleton does not show the branch")
    }
    return(invisible(NULL))
  }
  # `pid`, not `id`: inside `[` a name `id` is the column.
  weeks_on <- function(v, col, pid) {
    keep <- v$id == pid & v[[col]] %in% TRUE
    return(sort(v$isoyearweek[keep]))
  }
  codes_ad <- list(rx_ad = "N06A", rx_lipid = c("C10A", "!C10AA"))
  rx(
    "atc_default_alloc",
    "ok",
    id_name = "lopnr",
    codes = codes_ad,
    check = function(v, cl) {
      return(
        identical(weeks_on(v, "rx_ad", 1L), sprintf("2020-%02d", 2:6)) &&
          identical(weeks_on(v, "rx_lipid", 2L), sprintf("2020-%02d", 10:11)) &&
          identical(weeks_on(v, "rx_lipid", 1L), character(0)) &&
          isTRUE(cl$same_object_as_passed)
      )
    }
  )
  rx(
    "pre_weekly_remap",
    "ok",
    id_name = "lopnr",
    codes = list(rx_statin = "C10AA"),
    check = function(v, cl) {
      return(identical(
        weeks_on(v, "rx_statin", 1L),
        c("2019-**", sprintf("2020-%02d", 1:5))
      ))
    }
  )
  rx(
    "default_codes",
    "ok",
    lmed = lm(
      lopnr = 1L,
      edatum = as.Date("2020-02-03"),
      fddd = 10,
      atc = "L02AE02"
    ),
    id_name = "lopnr",
    check = function(v, cl) {
      return(identical(
        weeks_on(v, "rx_hormones_pubblock", 1L),
        c("2020-06", "2020-07")
      ))
    },
    must = "Only 1 out of 3 skeleton IDs found"
  )
  rx(
    "rxs_deprecated",
    "ok",
    id_name = "lopnr",
    rxs = list(rx_old = "N05B"),
    check = function(v, cl) "rx_old" %in% names(v),
    must = "'rxs' is deprecated, use 'codes' instead."
  )
  rx(
    "produkt",
    "ok",
    id_name = "lopnr",
    codes = list(rx_p = c("Sertralin", "Simvastatin", "!Simvastatin")),
    source = "produkt",
    check = function(v, cl) {
      return(
        identical(weeks_on(v, "rx_p", 1L), sprintf("2020-%02d", 2:6)) &&
          !any(v[v$id == 2L]$rx_p)
      )
    }
  )
  rx(
    "produkt_only_negative",
    "ok",
    id_name = "lopnr",
    codes = list(rx_p = "!Sertralin"),
    source = "produkt",
    check = function(v, cl) !any(v$rx_p)
  )
  rx(
    "atc_only_negative",
    "ok",
    id_name = "lopnr",
    codes = list(rx_n = "!N06A"),
    check = function(v, cl) !any(v$rx_n)
  )
  rx(
    "atc_factor",
    "ok",
    lmed = {
      x <- base_lmed()
      x[, atc := factor(atc)]
      x
    },
    id_name = "lopnr",
    codes = list(rx_ad = "N06A"),
    check = function(v, cl) any(v$rx_ad)
  )
  rx(
    "bracket_codes",
    "ok",
    id_name = "lopnr",
    codes = list(rx_c10 = "C10A[AX]"),
    check = function(v, cl) {
      return(
        any(v[v$id == 1L]$rx_c10) && any(v[v$id == 2L]$rx_c10)
      )
    }
  )
  rx(
    "no_match_codes",
    "ok",
    id_name = "lopnr",
    codes = list(rx_none = "Z99"),
    check = function(v, cl) "rx_none" %in% names(v) && !any(v$rx_none)
  )
  rx(
    "bad_source",
    "error",
    id_name = "lopnr",
    codes = codes_ad,
    source = "drug",
    must = "source must be 'atc' or 'produkt', got: 'drug'"
  )
  rx(
    "source_column_missing",
    "error",
    lmed = base_lmed()[, -"produkt"],
    id_name = "lopnr",
    codes = codes_ad,
    source = "produkt",
    must = "Source column 'produkt' not found in prescription data."
  )
  rx(
    "no_matching_ids",
    "ok",
    lmed = {
      x <- base_lmed()
      x[, lopnr := lopnr + 100L]
      x
    },
    id_name = "lopnr",
    codes = codes_ad,
    check = function(v, cl) !any(v$rx_ad),
    must = c(
      "No matching IDs found between skeleton and prescription data.",
      "Only 0 out of 3 skeleton IDs found"
    )
  )
  rx(
    "duration_drop",
    "ok",
    lmed = lm(
      lopnr = 1:3,
      edatum = as.Date(c("2020-01-06", "2020-01-06", "2020-01-06")),
      fddd = c(0, NA, 7.6),
      atc = "N06AB06"
    ),
    id_name = "lopnr",
    codes = list(rx_ad = "N06A"),
    check = function(v, cl) {
      return(identical(weeks_on(v, "rx_ad", 3L), c("2020-02", "2020-03")))
    },
    must = "2 prescription rows dropped before ISO week conversion"
  )
  rx(
    "supplied_weeks",
    "ok",
    lmed = lm(
      lopnr = c(1L, 2L, 3L, 3L, 1L),
      edatum = as.Date("2020-01-06"),
      fddd = c(1, 1, 1, 1, -5),
      atc = "N06AB06",
      start_isoyearweek = c(
        "2019-51",
        "2020-10",
        "2019-99",
        "2019-53",
        "2020-20"
      ),
      stop_isoyearweek = c(
        "2020-02",
        "2020-08",
        "2020-05",
        "2020-01",
        "2020-20"
      )
    ),
    id_name = "lopnr",
    codes = list(rx_ad = "N06A"),
    check = function(v, cl) {
      return(
        identical(
          weeks_on(v, "rx_ad", 1L),
          c("2019-**", "2020-01", "2020-02", "2020-20")
        ) &&
          !any(v[v$id %in% 2:3]$rx_ad)
      )
    },
    must = "3 prescription rows dropped before matching"
  )
  rx(
    "supplied_dates",
    "ok",
    lmed = lm(
      lopnr = c(1L, 2L, 3L),
      edatum = as.Date("2020-01-06"),
      fddd = c(NA, NA, NA),
      atc = "N06AB06",
      start_date = as.Date(c("2020-03-02", "2020-03-04", "2020-03-02")),
      stop_date = as.Date(c("2020-03-20", "2020-03-03", NA))
    ),
    id_name = "lopnr",
    codes = list(rx_ad = "N06A"),
    check = function(v, cl) {
      return(
        identical(weeks_on(v, "rx_ad", 1L), sprintf("2020-%02d", 10:12)) &&
          !any(v[v$id %in% 2:3]$rx_ad)
      )
    },
    must = "2 prescription rows dropped before matching"
  )
  rx(
    "start_date_stop_fddd",
    "ok",
    lmed = lm(
      lopnr = 1L,
      edatum = as.Date("2020-01-06"),
      fddd = 7,
      atc = "N06AB06",
      start_date = as.Date("2020-01-01")
    ),
    id_name = "lopnr",
    codes = list(rx_ad = "N06A"),
    check = function(v, cl) {
      return(identical(weeks_on(v, "rx_ad", 1L), c("2020-01", "2020-02")))
    }
  )
  rx(
    "start_week_stop_date",
    "ok",
    lmed = lm(
      lopnr = 1L,
      edatum = as.Date("2020-01-06"),
      fddd = "unused",
      atc = "N06AB06",
      start_isoyearweek = "2018-**",
      stop_date = as.Date("2020-01-08")
    ),
    id_name = "lopnr",
    codes = list(rx_ad = "N06A"),
    check = function(v, cl) {
      return(identical(
        weeks_on(v, "rx_ad", 1L),
        c("2018-**", "2019-**", "2020-01", "2020-02")
      ))
    }
  )
  rx(
    "year_out_of_range",
    "ok",
    lmed = lm(
      lopnr = 1L,
      edatum = as.Date("2020-01-06"),
      fddd = 7,
      atc = "N06AB06",
      start_isoyearweek = "9999-01",
      stop_isoyearweek = "9999-02"
    ),
    id_name = "lopnr",
    codes = list(rx_ad = "N06A"),
    check = function(v, cl) !any(v$rx_ad),
    must = "1 prescription rows dropped before matching"
  )
  rx(
    "annual_only_skeleton",
    "ok",
    skeleton = {
      x <- skel()
      x[x$is_isoyear]
    },
    lmed = lm(
      lopnr = 1L,
      edatum = as.Date("2019-03-04"),
      fddd = 7,
      atc = "N06AB06",
      start_isoyearweek = "2019-**",
      stop_isoyearweek = "2019-**"
    ),
    id_name = "lopnr",
    codes = list(rx_ad = "N06A"),
    check = function(v, cl) identical(weeks_on(v, "rx_ad", 1L), "2019-**")
  )
  rx(
    "growth_name",
    "ok",
    id_name = "lopnr",
    codes = codes_ad,
    alloc = 0L,
    check = function(v, cl) {
      return(
        isFALSE(cl$same_object_as_passed) &&
          isTRUE(cl$value_is_binding) &&
          any(v$rx_ad)
      )
    }
  )
  rx(
    "growth_chain",
    "ok",
    id_name = "lopnr",
    codes = codes_ad,
    alloc = 0L,
    how = "chain",
    check = function(v, cl) {
      return(isFALSE(cl$same_object_as_passed) && isTRUE(cl$value_is_binding))
    }
  )
  rx(
    "growth_other",
    "ok",
    id_name = "lopnr",
    codes = codes_ad,
    alloc = 0L,
    how = "other",
    check = function(v, cl) {
      return(isTRUE(cl$same_object_as_passed) && isFALSE(cl$value_is_binding))
    },
    must = "add_rx() cannot write its new columns back to the table it was given."
  )
  rx(
    "existing_column",
    "ok",
    skeleton = {
      x <- skel()
      x[, rx_ad := TRUE]
      x
    },
    id_name = "lopnr",
    codes = list(rx_ad = "N06A"),
    check = function(v, cl) {
      return(identical(weeks_on(v, "rx_ad", 1L), sprintf("2020-%02d", 2:6)))
    }
  )
  rx(
    "bad_id_column",
    "error",
    id_name = "pid",
    codes = codes_ad,
    must = "pid"
  )
  rx(
    "no_edatum",
    "error",
    lmed = base_lmed()[, -"edatum"],
    id_name = "lopnr",
    codes = codes_ad,
    must = "edatum"
  )
  rx(
    "codes_unnamed",
    "error",
    id_name = "lopnr",
    codes = list("N06A"),
    must = "prescription patterns"
  )
  rx(
    "not_a_skeleton",
    "error",
    skeleton = data.table::data.table(x = 1),
    id_name = "lopnr",
    codes = codes_ad,
    must = "skeleton"
  )
  # lmed is read, never written: the caller's table keeps its columns.
  local({
    x <- base_lmed()
    before <- clean(data.table::copy(x))
    it <- run(ns$add_rx(skel(), x, "lopnr", codes_ad))
    put(
      "rx_syn_lmed_not_written",
      "ok",
      it,
      list(lmed = clean(x), value = clean(it$value))
    )
    if (!identical(clean(x), before)) {
      reach_fail("rx_syn_lmed_not_written", "lmed changed")
    }
  })

  # ---- The synthetic inputs of .build_cohort_flow() -------------------------
  att_row <- function(criterion, period, n_p, n_pt, n_i, n_c) {
    return(data.table::data.table(
      enrollment_period_id = period,
      criterion = criterion,
      n_persons = n_p,
      n_person_trials = n_pt,
      n_intervention = n_i,
      n_comparator = n_c
    ))
  }
  att <- rbind(
    att_row("before_exclusions", NA_integer_, 1000, 5000, 1000, 4000),
    att_row("before_exclusions", 1L, 600, 3000, 600, 2400),
    att_row("eligible_age", NA_integer_, 800, 4000, 900, 3100),
    att_row("eligible_age", 1L, 500, 2500, 550, 1950),
    att_row("eligible_no_prior", NA_integer_, 700, 3500, 850, 2650)
  )
  matching <- data.table::data.table(
    enrollment_period_id = 1:2,
    n_intervention_enrolled = c(400L, 450L),
    n_comparator_enrolled = c(800L, NA)
  )
  flow <- function(tag, expect, a, check = NULL, must = NULL) {
    tag <- paste0("flow_syn_", tag)
    it <- run(do.call(ns$.build_cohort_flow, a, quote = TRUE))
    put(tag, expect, it, list(value = clean(it$value)), must)
    if (expect == "error" && is.null(must)) {
      stop("fixture ", tag, " names no message")
    }
    if (expect == "ok" && !shows(check, it$value)) {
      reach_fail(tag, "the flow does not show the branch")
    }
    return(invisible(NULL))
  }
  steps_are <- function(...) {
    want <- c(...)
    return(function(v) identical(v$step, want))
  }
  flow("ec_null", "ok", list(ec = NULL), is.null)
  flow("attrition_null", "ok", list(ec = list(matching = matching)), is.null)
  flow("attrition_empty", "ok", list(ec = list(attrition = att[0L])), is.null)
  flow(
    "no_global_row",
    "ok",
    list(ec = list(attrition = att[!is.na(enrollment_period_id)])),
    is.null
  )
  flow(
    "attrition_only",
    "ok",
    list(ec = list(attrition = att)),
    function(v) {
      return(
        identical(v$kind, c("start", "exclusion", "exclusion")) &&
          identical(v$change_persons, c(NA, 200, 100)) &&
          identical(v$change_kind, c(NA, "excluded", "excluded"))
      )
    }
  )
  flow(
    "draw",
    "ok",
    list(ec = list(attrition = att, matching = matching)),
    function(v) {
      return(
        identical(v$step[4L], "enrolled_after_comparator_draw") &&
          identical(v$n_person_trials[4L], 1650) &&
          identical(v$change_kind[4L], "not drawn (comparator draw)")
      )
    }
  )
  flow(
    "draw_empty",
    "ok",
    list(
      ec = list(
        attrition = att,
        matching = data.table::data.table(
          n_intervention_enrolled = 0L,
          n_comparator_enrolled = NA_integer_
        )
      )
    ),
    function(v) nrow(v) == 3L
  )
  ec_full <- list(attrition = att, matching = matching)
  flow(
    "itt_differs",
    "ok",
    list(
      ec = ec_full,
      analysis_n = 1500,
      analysis_n_intervention = 820,
      analysis_n_comparator = 680,
      itt_n_intervention = 840,
      itt_n_comparator = 790
    ),
    function(v) {
      return(
        identical(v$kind[5:6], c("itt_analysis", "analysis")) &&
          identical(v$change_intervention[5:6], c(10, 20)) &&
          identical(
            v$change_kind[5:6],
            c(
              ns$.CONSORT_ADMIN_END_ENTRY,
              ns$.CONSORT_TIME_ZERO_DEVIATION
            )
          )
      )
    }
  )
  flow(
    "itt_one_arm_differs",
    "ok",
    list(
      ec = ec_full,
      analysis_n = 1500,
      itt_n_intervention = 850,
      itt_n_comparator = 790
    ),
    function(v) {
      return(
        identical(v$kind[5L], "itt_analysis") &&
          is.na(v$n_intervention[6L]) &&
          identical(v$change_kind[6L], ns$.CONSORT_TIME_ZERO_DEVIATION)
      )
    }
  )
  flow(
    "itt_equal",
    "ok",
    list(
      ec = ec_full,
      analysis_n = 1500,
      analysis_n_intervention = 820,
      analysis_n_comparator = 680,
      itt_n_intervention = 850,
      itt_n_comparator = 800
    ),
    function(v) {
      return(
        !"itt_analysis" %in% v$kind &&
          identical(v$change_kind[5L], ns$.CONSORT_TIME_ZERO_DEVIATION)
      )
    }
  )
  flow(
    "itt_na",
    "ok",
    list(
      ec = ec_full,
      analysis_n = 1500,
      itt_n_intervention = NA_real_,
      itt_n_comparator = 800
    ),
    function(v) {
      return(
        !"itt_analysis" %in% v$kind &&
          identical(v$change_kind[5L], ns$.CONSORT_PP_GAP_UNSPLIT)
      )
    }
  )
  flow(
    "itt_two_values",
    "ok",
    list(
      ec = ec_full,
      analysis_n = 1500,
      itt_n_intervention = c(1, 2),
      itt_n_comparator = 800
    ),
    function(v) identical(v$change_kind[5L], ns$.CONSORT_PP_GAP_UNSPLIT)
  )
  flow(
    "itt_without_analysis",
    "ok",
    list(
      ec = list(attrition = att),
      itt_n_intervention = 700,
      itt_n_comparator = 2000
    ),
    steps_are(
      "before_exclusions",
      "eligible_age",
      "eligible_no_prior",
      "analysis_dataset_itt"
    )
  )
  flow(
    "analysis_zero",
    "ok",
    list(ec = ec_full, analysis_n = 0),
    function(v) nrow(v) == 4L
  )
  flow(
    "analysis_text",
    "ok",
    list(ec = ec_full, analysis_n = "1500"),
    function(v) nrow(v) == 4L
  )
  flow(
    "analysis_no_arms",
    "ok",
    list(ec = list(attrition = att), analysis_n = 3000L),
    function(v) {
      return(
        identical(v$step[4L], "analysis_dataset") &&
          is.na(v$n_comparator[4L]) &&
          identical(v$change_person_trials[4L], 500)
      )
    }
  )
  flow(
    "analysis_na",
    "error",
    list(ec = ec_full, analysis_n = NA_real_),
    must = "missing value where TRUE/FALSE needed"
  )
  flow(
    "analysis_two_values",
    "error",
    list(ec = ec_full, analysis_n = c(1, 2)),
    must = "length = 2"
  )
  flow(
    "single_criterion",
    "ok",
    list(ec = list(attrition = att[criterion == "before_exclusions"])),
    function(v) identical(v$kind, "start") && is.na(v$change_kind)
  )

  # ---- Formals -------------------------------------------------------------
  fm <- function(f) {
    return(lapply(formals(f), deparse))
  }
  items$formals_level <- fm(ns$.tte_mde_check_level)
  items$formals_rx <- fm(ns$add_rx)
  items$formals_flow <- fm(ns$.build_cohort_flow)

  # ---- Content check, then save -------------------------------------------
  for (nm in names(items)) {
    flat <- function(x) {
      if (is.list(x)) {
        return(any(vapply(x, flat, TRUE)))
      }
      return(
        is.environment(x) || is.function(x) || typeof(x) == "externalptr"
      )
    }
    if (flat(items[[nm]])) {
      stop("item ", nm, " holds an environment, a pointer or a function")
    }
  }
  if (!setequal(produced, names(registry))) {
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
  qs2::qs_save(list(items = items, registry = registry), out_file)
}

# ---- The processes, then the verdict ------------------------------------
tmp <- tempfile("cc36_golden_q8_")
dir.create(tmp)
base_root <- file.path(tmp, "base")
dir.create(base_root)
st <- system2(
  "sh",
  c(
    "-c",
    shQuote(sprintf(
      "git -C %s archive 62f2ba89 | tar -x -C %s",
      shQuote(repo),
      shQuote(base_root)
    ))
  )
)
stopifnot(st == 0L, file.exists(file.path(base_root, "DESCRIPTION")))

# The probe copy of the baseline tree. `probe` adds one statement after the
# only line of `file` that ends the header of the function.
probe_root <- file.path(tmp, "probe")
dir.create(probe_root)
stopifnot(file.copy(
  list.files(base_root, full.names = TRUE, all.files = TRUE, no.. = TRUE),
  probe_root,
  recursive = TRUE
))
log_file <- file.path(tmp, "workers.log")
rec_dir <- file.path(tmp, "recorded")
dir.create(rec_dir)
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
# The probe functions, in a file of the probe copy, so that a worker process
# that loads the probe copy has them. .cc36_log() writes each line as one
# string. Two items in one cat() call reach the log as two writes, and the
# writes of two processes then interleave.
probe_code <- function(rec_dir, log_file) {
  .cc36_state <- new.env()
  .cc36_log <- function(kind) {
    cat(paste0(Sys.getpid(), " ", kind, "\n"), file = LOG_FILE, append = TRUE)
  }
  .cc36_rec <- function(kind, fm, env) {
    st <- .cc36_state
    st$n <- if (is.null(st$n)) 1L else st$n + 1L
    id <- file.path(REC_DIR, sprintf("%d_%06d", Sys.getpid(), st$n))
    .cc36_log(kind)
    a <- list()
    for (nm in fm) {
      if (!eval(call("missing", as.name(nm)), env)) {
        a[nm] <- list(get(nm, envir = env))
      }
    }
    extra <- list()
    if (identical(kind, "rx")) {
      if (data.table::is.data.table(a$skeleton)) {
        extra$alloc <- data.table::truelength(a$skeleton)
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
    saveRDS(
      list(kind = kind, args = a, extra = extra),
      paste0(id, "_call.rds")
    )
    do.call(
      on.exit,
      list(
        bquote(.cc36_done(.(id), returnValue("cc36-abnormal"))),
        TRUE
      ),
      envir = env
    )
    return(invisible(NULL))
  }
  .cc36_done <- function(id, value) {
    ok <- !identical(value, "cc36-abnormal")
    saveRDS(
      list(ok = ok, value = if (ok) value),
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
# The batch targets of the listed test files, with the file that holds each.
batch_targets <- c(
  .process_one_batch_snapshot = "pipeline_batch_workers.R",
  .s1a_worker_multi = "tteplan_s1a_worker.R",
  .s1b_worker = "tteplan_s1b_sparse.R",
  .s1c_worker = "tteplan_s1_workers.R",
  .s1d_worker = "tteplan_s1_workers.R",
  .s1e_worker = "tteplan_s1_workers.R",
  .s2_worker = "tteplan_s2_s3_workers.R",
  .s3_enrollment_worker = "tteplan_s2_s3_workers.R",
  .s3_ett_worker = "tteplan_s2_s3_workers.R"
)
for (k in names(batch_targets)) {
  x <- readLines(file.path(probe_root, "R", batch_targets[[k]]))
  header <- x[startsWith(x, paste0(k, " <- function("))]
  stopifnot(length(header) == 1L)
  probe(batch_targets[[k]], header, sprintf(".cc36_log('%s')", k))
}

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
rec_r <- script("recorder", recorder, "do.call(recorder, as.list(a))")
drv_r <- script("driver", driver, "do.call(driver, as.list(a))")
rscript <- file.path(R.home("bin"), "Rscript")
st <- system2(
  rscript,
  c(
    shQuote(rec_r),
    shQuote(probe_root),
    shQuote(rec_dir),
    shQuote(log_file),
    shQuote(paste(names(batch_targets), collapse = ",")),
    expected_passed
  )
)
if (st != 0L || !file.exists(file.path(rec_dir, "index.txt"))) {
  cat("RECORDER_FAILED\n")
  quit(status = 1L)
}
roots <- c(base = base_root, now = current)
out <- file.path(tmp, paste0(names(roots), ".qs2"))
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
        shQuote(file.path(tmp, paste0("replay_", names(roots)[i]))),
        shQuote(base_root)
      )
    ))
  },
  mc.cores = 2L
))
if (length(st) != 2L || any(st != 0L) || !all(file.exists(out))) {
  cat("DRIVER_FAILED", names(roots)[st != 0L], "\n")
  quit(status = 1L)
}
b <- qs2::qs_read(out[1L])
n <- qs2::qs_read(out[2L])
unlink(tmp, recursive = TRUE)
if (!identical(b$registry, n$registry)) {
  cat("GOLDEN_DIFFERS:\n  registry\n")
  quit(status = 1L)
}
cat("FIXTURE_COVERAGE_OK", length(n$registry), "\n")
b <- b$items
n <- n$items
all_names <- union(names(b), names(n))
diff <- all_names[
  !vapply(all_names, function(k) identical(b[[k]], n[[k]]), logical(1))
]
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
if (length(diff)) {
  cat("GOLDEN_DIFFERS:", diff, sep = "\n  ")
  cat("\n")
  for (k in diff) {
    cat("FIRST_DIFF", k, first_diff(b[[k]], n[[k]]), "\n")
  }
  quit(status = 1L)
}
kinds <- paste0(rep(kinds_all, each = 2L), c("_rec", "_syn"))
pre <- sub(
  paste0("^(", paste(kinds, collapse = "|"), ")_.*$"),
  "\\1",
  all_names
)
pre[!pre %in% kinds] <- "formals"
cat("ITEMS", paste(names(table(pre)), table(pre), collapse = " "), "\n")
cat("GOLDEN_SAME", length(all_names), "\n")
