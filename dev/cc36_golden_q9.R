# Usage: Rscript dev/cc36_golden_q9.R [<current tree>]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 9 of swereg #36 plan 2 splits .write_overview_rare(),
# Skeleton$sync_randvars() and .write_overview_table1() into helpers. This
# script compares the outputs of baseline commit 62f2ba89 with the outputs of
# the current tree. Each tree runs the same driver in its own Rscript process.
#
# The recorded inputs. A recorder process runs the 20 test files of the phase
# list on a probe copy of the baseline tree, which holds the baseline tests.
# The probe copy adds one statement at the start of each target. The statement
# saves the arguments of the call to a file, in every process that runs the
# probe copy, worker processes included. A plan that is an R6 object is saved
# as its non-function fields. For sync_randvars() it also saves the
# non-function fields of the skeleton, its private fields and the allocated
# column slots of `data`. The probe replaces `batch_data_loader` with a wrapper
# that saves the value or the error of the loader. A replay then does not read
# files that the tests deleted. At the end of the call the probe saves whether
# the call returned or stopped, and the value. It also saves the workbook of a
# sheet writer and the fields of the skeleton. A failed, errored or skipped test
# stops the script. The total of passed expectations MUST be 1775, the count
# of the same files on a clean copy of the baseline. A call that has no end
# record stops the script.
#
# Both drivers replay every saved call, one entry per call. A replay MUST give
# the outcome that the call had in the tests. In the baseline driver it MUST
# also give the value, the workbook and the skeleton fields that the call gave
# in the tests. sync_randvars() replays on a new Skeleton of the tree, with
# the saved fields assigned to it. CALLS_PER_FILE counts the calls of each test
# file.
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
#   - The two sheet writers: every field of the workbook after the call, at
#     every depth. The fields hold each cell, style, merge and width, and the
#     sheet names and their order.
#   - sync_randvars(): every non-function field of the skeleton after the
#     call, `data` with its columns, key, values and attributes, and its
#     truelength. The private fields, `.schema_version` among them. Whether
#     `data` is the object it was before the call, and whether the value is
#     the skeleton. The printed lines of print() and the outcome of
#     check_version() on the skeleton after the call.
#   - The formals of the two writers. The names and formals of every method of
#     Skeleton, and the names and values of its fields.
#
# No value is masked. A recorded skeleton keeps the `created_at` of the tests,
# the same input in both drivers. A synthetic skeleton gets a fixed
# `created_at`. The driver drops the .internal.selfref pointer of a
# data.table, as rule 4 of the contract requires, and nothing else of a
# recorded value. A workbook is a reference object, and its fields are
# recorded by content. Its methods are not fields.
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
expected_passed <- 1775L

# The three targets: the kind of a call, the file, the header line and the
# formals that the probe records.
targets <- list(
  rare = list(
    file = "r6_tteplan_feasibility_overview.R",
    header = ".write_overview_rare <- function(wb, plan) {",
    formals = c("wb", "plan")
  ),
  table1 = list(
    file = "r6_tteplan_feasibility_overview.R",
    header = ".write_overview_table1 <- function(wb, plan, baselines) {",
    formals = c("wb", "plan", "baselines")
  ),
  sync = list(
    file = "r6_skeleton.R",
    header = paste0(
      "    sync_randvars = function(randvars_fns, randvars_hashes, ",
      "batch_data_loader, config) {"
    ),
    formals = c(
      "randvars_fns",
      "randvars_hashes",
      "batch_data_loader",
      "config"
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
  kinds_all <- c("rare", "table1", "sync")
  files <- paste0(
    "test-",
    c(
      "feasibility-overview",
      "feasibility-subgroup",
      "feasibility-reset",
      "s3-feasibility",
      "subgroup-computed",
      "r6_skeleton",
      "phase-order",
      "phase-order-commutativity",
      "randvars-downstream",
      "skeleton_manifest",
      "no-row-deletion",
      "process_skeletons_incremental",
      "vignette-methods",
      "code-entry-counts-post-randvars",
      "compute_summary_randvars",
      "skeleton_column_headroom",
      "add_column_headroom",
      "dt-alloc-registry",
      "qs2_read_dt_alloc",
      "registrystudy"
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
  worker_calls <- sum(sub("_.*$", "", calls) != as.character(Sys.getpid()))
  cat("RECORDED_CALLS", length(calls), "of them in workers", worker_calls, "\n")
  # The empty workbook of the synthetic fixtures, built once, because a
  # workbook holds the clock.
  saveRDS(openxlsx::createWorkbook(), file.path(rec_dir, "blank_wb.rds"))
  writeLines(calls, file.path(rec_dir, "index.txt"))
}

# ---- The driver ------------------------------------------------------------
driver <- function(pkg_root, rec_dir, out_file, tree, replay_dir) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  loadNamespace("openxlsx")
  ns <- asNamespace("swereg")
  data.table::setDTthreads(2L)
  # The class of a missing-argument error depends on whether the JIT compiled
  # the function. The JIT compiles a function after some calls, by its size.
  compiler::enableJIT(0L)
  dir.create(replay_dir)
  setwd(replay_dir)
  fields_of <- function(x) {
    nm <- sort(ls(x, all.names = TRUE))
    nm <- nm[!vapply(nm, function(n) bindingIsActive(n, x), TRUE)]
    nm <- setdiff(nm, ".__enclos_env__")
    nm <- nm[!vapply(nm, function(n) is.function(get(n, envir = x)), TRUE)]
    return(stats::setNames(lapply(nm, function(n) get(n, envir = x)), nm))
  }
  # Content only. A reference object becomes its fields, and another
  # environment the content of its non-function, non-active bindings. A
  # function becomes its text.
  clean <- function(x, seen = list()) {
    if (is.function(x) || is.language(x)) {
      return(list(text = deparse(x)))
    }
    if (is.environment(x)) {
      if (any(vapply(seen, identical, TRUE, x))) {
        return(list(env = "seen"))
      }
      ref <- methods::is(x, "envRefClass")
      nm <- if (ref) {
        sort(names(x$getRefClass()$fields()))
      } else {
        sort(ls(x, all.names = TRUE))
      }
      if (!ref) {
        nm <- nm[!vapply(nm, function(n) bindingIsActive(n, x), TRUE)]
        nm <- setdiff(nm, ".__enclos_env__")
        nm <- nm[!vapply(nm, function(n) is.function(get(n, envir = x)), TRUE)]
      }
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
  # A plan that holds the fields `f`.
  plan_of <- function(f) {
    p <- ns$TTEPlan$new(
      project_prefix = "q9",
      skeleton_files = "skel.qs2",
      global_max_isoyearweek = "2020-52"
    )
    for (nm in names(f)) {
      assign(nm, f[[nm]], envir = p)
    }
    return(p)
  }
  fixed_time <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
  # A Skeleton of this tree that holds the fields `f` and the private fields
  # `p`.
  skeleton_of <- function(f, p) {
    sk <- ns$Skeleton$new(data.table::data.table(), 1L)
    for (nm in names(f)) {
      assign(nm, f[[nm]], envir = sk)
    }
    priv <- sk$.__enclos_env__$private
    for (nm in names(p)) {
      assign(nm, p[[nm]], envir = priv)
    }
    return(sk)
  }
  # The state of a skeleton after a sync_randvars() call: every non-function
  # field, the private fields, and what print() and check_version() give.
  sk_state <- function(sk, value, before) {
    pr <- run(print(sk))
    cv <- run(sk$check_version())
    return(list(
      fields = clean(fields_of(sk)),
      private = clean(fields_of(sk$.__enclos_env__$private)),
      truelength = if (data.table::is.data.table(sk$data)) {
        data.table::truelength(sk$data)
      },
      same_data_object = identical(addr(sk$data), before),
      value_is_self = identical(value, sk),
      value = if (!identical(value, sk)) clean(value),
      print = list(
        printed = pr$printed,
        visible = pr$visible,
        value_is_self = identical(pr$value, sk),
        conditions = pr$conditions
      ),
      check_version = list(
        cv_value = cv$value,
        visible = cv$visible,
        errored = cv$errored,
        printed = cv$printed,
        conditions = cv$conditions
      )
    ))
  }
  # One sync_randvars() call on `sk`, with a loader that gives `loader`, a
  # list of `ok` and `value`, or of `ok`, `class` and `message`. A NULL
  # `loader` stops: the tests never called the loader.
  call_sync <- function(sk, a, loader) {
    a$batch_data_loader <- function() {
      if (is.null(loader)) {
        stop("cc36: the loader was not called in the tests")
      }
      if (!loader$ok) {
        stop(structure(
          class = loader$class,
          list(message = loader$message, call = NULL)
        ))
      }
      return(loader$value)
    }
    before <- addr(sk$data)
    it <- run(do.call(sk$sync_randvars, a, quote = TRUE))
    return(list(it = it, state = sk_state(sk, it$value, before)))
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
    if (identical(r$kind, "sync")) {
      if (!identical(r$extra$class, c("Skeleton", "R6"))) {
        stop("a skeleton of class ", paste(r$extra$class, collapse = " "))
      }
      f <- r$extra$fields
      f$data <- with_alloc(f$data, r$extra$alloc)
      sk <- skeleton_of(f, r$extra$private)
      lf <- file.path(rec_dir, sub("_call[.]rds$", "_loader.rds", index[k]))
      loader <- if (file.exists(lf)) readRDS(lf)
      if (!is.null(loader) && loader$ok) {
        loader$value <- realloc(loader$value)
      }
      x <- call_sync(sk, realloc(a), loader)
      put(tag, expect, x$it, list(state = x$state))
      if (tree == "base") {
        want <- list(
          fields = clean(z$fields),
          private = clean(z$private),
          same_data_object = z$same_data_object,
          value_is_self = z$value_is_self,
          value = if (!isTRUE(z$value_is_self)) clean(z[["value"]])
        )
        got <- x$state[names(want)]
        # The tests saved the fields through serialize(), which keeps 0
        # column slots, and realloc() orders the attributes of a data.table
        # anew. Both sides pass through it.
        got$fields <- clean(realloc(fields_of(sk)))
        want$fields <- clean(realloc(z$fields))
        if (!identical(got, want)) {
          reach_fail(
            tag,
            paste(
              "the skeleton is not the skeleton of the tests at",
              first_path(got, want)
            )
          )
        }
      }
      next
    }
    if (!is.null(r$extra$plan_r6)) {
      if (!identical(r$extra$plan_r6, c("TTEPlan", "R6"))) {
        stop("a plan of class ", paste(r$extra$plan_r6, collapse = " "))
      }
      a$plan <- plan_of(realloc(a$plan))
    } else {
      a$plan <- realloc(a$plan)
    }
    a <- realloc(a)
    fn <- if (identical(r$kind, "rare")) {
      ns$.write_overview_rare
    } else {
      ns$.write_overview_table1
    }
    it <- run(do.call(fn, a, quote = TRUE))
    book <- clean(a$wb)
    put(tag, expect, it, list(value = clean(it$value), workbook = book))
    if (tree == "base" && !identical(book, clean(z$wb))) {
      reach_fail(
        tag,
        paste(
          "the workbook is not the workbook of the tests at",
          first_path(book, clean(z$wb))
        )
      )
    }
    if (
      tree == "base" &&
        z$ok &&
        !identical(clean(realloc(it$value)), clean(realloc(z[["value"]])))
    ) {
      reach_fail(tag, "the value is not the value of the tests")
    }
  }

  # A check that stops is a check that failed.
  shows <- function(check, ...) {
    return(tryCatch(isTRUE(check(...)), error = function(e) FALSE))
  }
  blank <- file.path(rec_dir, "blank_wb.rds")
  # The cells of a sheet, as a character matrix without header.
  cells_of <- function(wb, sheet) {
    return(as.matrix(openxlsx::readWorkbook(
      wb,
      sheet,
      colNames = FALSE,
      skipEmptyRows = FALSE,
      skipEmptyCols = FALSE
    )))
  }
  # The fill colours of the styles of a sheet, with the cells of each.
  fills_of <- function(wb, sheet) {
    out <- list()
    for (s in wb$styleObjects) {
      if (identical(s$sheet, sheet)) {
        fg <- s$style$fill$fillFg
        out[[length(out) + 1L]] <- list(
          # openxlsx holds a fill as "FF" and the six hex digits.
          fill = if (is.null(fg)) {
            NA_character_
          } else {
            paste0("#", substring(unname(unlist(fg))[1L], 3L))
          },
          rows = s$rows,
          cols = s$cols
        )
      }
    }
    return(out)
  }
  fill_at <- function(wb, sheet, row, col) {
    hits <- character()
    for (s in fills_of(wb, sheet)) {
      if (any(s$rows == row & s$cols == col)) {
        hits <- c(hits, s$fill)
      }
    }
    return(hits)
  }
  writer <- function(kind, tag, expect, a, check = NULL, must = NULL) {
    tag <- paste0(kind, "_syn_", tag)
    a <- c(list(wb = readRDS(blank)), a)
    fn <- if (identical(kind, "rare")) {
      ns$.write_overview_rare
    } else {
      ns$.write_overview_table1
    }
    it <- run(do.call(fn, a, quote = TRUE))
    put(
      tag,
      expect,
      it,
      list(value = clean(it$value), workbook = clean(a$wb)),
      must
    )
    if (expect == "error" && is.null(must)) {
      stop("fixture ", tag, " names no message")
    }
    if (expect == "ok" && !shows(check, a$wb, it)) {
      reach_fail(tag, "the workbook does not show the branch")
    }
    return(invisible(NULL))
  }

  # ---- The synthetic inputs of .write_overview_rare() ----------------------
  rare_sheet <- "Rare conditions by comparison"
  rare_spec <- function(rule = TRUE) {
    return(list(
      confounders = list(
        list(name = "Condition A", implementation = list(variable = "rd_a")),
        list(name = "Other", implementation = list(variable = "rd_z"))
      ),
      rare_condition_rule = if (rule) {
        list(
          min_n = 10,
          decided_by = list("E1"),
          candidates = list("rd_a", "rd_b", "rd_c")
        )
      },
      enrollments = list(
        list(id = "E1", name = "One"),
        list(id = "E2"),
        list(id = "E3")
      )
    ))
  }
  cnt <- function(eid, v, ni, nc) {
    rows <- data.table::data.table(
      enrollment_id = eid,
      variable = v,
      arm = c("intervention", "comparator"),
      n_persons = c(ni, nc)
    )
    return(rows[!is.na(n_persons)])
  }
  # E1: 25 c (green), 12 (orange), <5 (red). E2: one arm only, 0 (red),
  # 100 (green). E9 is not an enrollment of the spec.
  rare_counts <- rbind(
    cnt("E1", "rd_a", 30, 25),
    cnt("E1", "rd_b", 12, 15),
    cnt("E1", "rd_c", 3, 4),
    cnt("E2", "rd_a", 50, NA),
    cnt("E2", "rd_b", 0, 0),
    cnt("E2", "rd_c", 100, 100),
    cnt("E9", "rd_a", 1, 1)
  )
  rare_dec <- data.table::data.table(
    variable = c("rd_b", "rd_a", "rd_q"),
    decision = c("excluded", "adjusted", "adjusted")
  )
  rare_plan <- function(counts = rare_counts, dec = NULL, rule = TRUE) {
    return(list(
      spec = rare_spec(rule),
      sparse_counts = counts,
      sparse_decision = dec
    ))
  }
  lightgreen <- ns$.OVERVIEW_FILL[["lightgreen"]]
  orange <- ns$.OVERVIEW_FILL[["orange"]]
  red <- ns$.OVERVIEW_FILL[["red"]]
  writer(
    "rare",
    "no_rule",
    "ok",
    list(plan = rare_plan(rule = FALSE)),
    function(wb, it) isFALSE(it$value) && length(wb$sheet_names) == 0L
  )
  writer(
    "rare",
    "counts_and_decision",
    "ok",
    list(plan = rare_plan(dec = rare_dec)),
    function(wb, it) {
      m <- cells_of(wb, rare_sheet)
      # Row 7 is the header; the legend holds 3 rows from row 3.
      hdr <- unname(m[7L, ])
      return(
        isTRUE(it$value) &&
          isFALSE(it$visible) &&
          identical(
            hdr,
            c("Condition", "Decision", "E1 (decides)", "E2", "Comparisons < 10")
          ) &&
          identical(unname(m[8:10, 1L]), c("Condition A", "rd_b", "rd_c")) &&
          identical(unname(m[8:10, 2L]), c("adjusted", "excluded", "")) &&
          identical(unname(m[8:10, 3L]), c("25 c", "12", "<5")) &&
          identical(unname(m[8:10, 4L]), c("", "0", "100")) &&
          identical(unname(m[8:11, 5L]), c("0", "1", "1", NA)) &&
          identical(unname(m[11L, 1:4]), c("Conditions < 10", "", "1", "1")) &&
          lightgreen %in% fill_at(wb, rare_sheet, 8L, 3L) &&
          orange %in% fill_at(wb, rare_sheet, 9L, 3L) &&
          red %in% fill_at(wb, rare_sheet, 10L, 3L) &&
          red %in% fill_at(wb, rare_sheet, 9L, 4L) &&
          lightgreen %in% fill_at(wb, rare_sheet, 10L, 4L) &&
          length(fill_at(wb, rare_sheet, 8L, 4L)) == 0L
      )
    }
  )
  writer(
    "rare",
    "counts_no_decision",
    "ok",
    list(plan = rare_plan()),
    function(wb, it) {
      m <- cells_of(wb, rare_sheet)
      return(all(m[8:10, 2L] == "") && identical(unname(m[8L, 3L]), "25 c"))
    }
  )
  writer(
    "rare",
    "one_band",
    "ok",
    list(
      plan = rare_plan(
        counts = rbind(
          cnt("E1", "rd_a", 30, 40),
          cnt("E1", "rd_b", 50, 60),
          cnt("E1", "rd_c", 70, 80)
        )
      )
    ),
    function(wb, it) {
      m <- cells_of(wb, rare_sheet)
      f <- unlist(lapply(8:10, function(r) fill_at(wb, rare_sheet, r, 3L)))
      return(
        identical(unname(m[7L, 3L]), "E1 (decides)") &&
          ncol(m) == 4L &&
          identical(f, rep(lightgreen, 3L))
      )
    }
  )
  writer(
    "rare",
    "no_comparison_in_spec",
    "ok",
    list(plan = rare_plan(counts = cnt("E9", "rd_a", 30, 40))),
    function(wb, it) {
      m <- cells_of(wb, rare_sheet)
      return(
        identical(
          unname(m[7L, ]),
          c("Condition", "Decision", "Comparisons < 10")
        ) &&
          identical(unname(m[8:10, 3L]), c("0", "0", "0"))
      )
    }
  )
  no_counts_line <- "(no counts per comparison: rerun s1 with swereg 27.3.13 or later)"
  writer(
    "rare",
    "no_counts_decision",
    "ok",
    list(plan = rare_plan(counts = NULL, dec = rare_dec)),
    function(wb, it) {
      m <- cells_of(wb, rare_sheet)
      return(
        isTRUE(it$value) &&
          identical(unname(m[7L, 1L]), no_counts_line) &&
          identical(unname(m[9L, 1:2]), c("Condition", "Decision")) &&
          identical(unname(m[10:12, 2L]), c("adjusted", "excluded", ""))
      )
    }
  )
  writer(
    "rare",
    "empty_counts_no_decision",
    "ok",
    list(plan = rare_plan(counts = rare_counts[0L])),
    function(wb, it) {
      m <- cells_of(wb, rare_sheet)
      return(
        isTRUE(it$value) &&
          identical(unname(m[nrow(m), 1L]), no_counts_line)
      )
    }
  )
  writer(
    "rare",
    "counts_not_a_table",
    "ok",
    list(plan = rare_plan(counts = as.data.frame(rare_counts))),
    function(wb, it) {
      m <- cells_of(wb, rare_sheet)
      return(identical(unname(m[nrow(m), 1L]), no_counts_line))
    }
  )
  writer(
    "rare",
    "r6_plan",
    "ok",
    list(plan = {
      p <- plan_of(list())
      p$spec <- rare_spec()
      p$sparse_counts <- rare_counts
      p$sparse_decision <- rare_dec
      p
    }),
    function(wb, it) {
      m <- cells_of(wb, rare_sheet)
      return(identical(
        unname(m[8L, 1:3]),
        c("Condition A", "adjusted", "25 c")
      ))
    }
  )

  # ---- The synthetic inputs of .write_overview_table1() --------------------
  t1_sheet <- "Table 1 (filterable)"
  t1_of <- function(var, smd, smd_numeric = NULL, arms = c("cmp", "int")) {
    n <- length(var)
    d <- data.frame(
      Variable = var,
      Level = paste0("L", seq_len(n)),
      Overall = "x",
      stringsAsFactors = FALSE
    )
    for (a in arms) {
      d[[a]] <- if (a == "cmp") {
        c("1,234 (12.5%)", "12.3 (4.5)", " 7 (0.1%) ", "x")[seq_len(n)]
      } else {
        c("15 (3.0%)", "99", "2,000 (50%)", "8 (8%)")[seq_len(n)]
      }
    }
    d$SMD <- smd
    if (!is.null(smd_numeric)) {
      d$smd_numeric <- smd_numeric
    }
    return(d)
  }
  t1_plan <- list(
    spec = list(
      enrollments = list(list(id = "E1", name = "One"), list(id = "E2"))
    )
  )
  t1_full <- list(
    E1 = list(
      table1_raw = t1_of(
        c("Age", NA, "", "Sex"),
        c("0.15", "", "0.05", "x"),
        c(0.15, NA, 0.0996, 0.2)
      ),
      table1_unweighted = t1_of(c("Age", "Sex"), c("0.25", "n/a"))
    ),
    E2 = list(
      table1_raw = NULL,
      table1_unweighted = data.table::data.table(t1_of("Age", "0.12"))
    ),
    E3 = list(
      table1_raw = t1_of("Age", "0.5")[0L, ],
      table1_unweighted = t1_of("Age", "0.5", arms = c("a", "b", "c"))
    )
  )
  writer(
    "table1",
    "empty_baselines",
    "ok",
    list(plan = t1_plan, baselines = list()),
    function(wb, it) {
      m <- cells_of(wb, t1_sheet)
      return(
        is.null(it$value) &&
          isFALSE(it$visible) &&
          identical(unname(m[nrow(m), 1L]), "(no Table 1)")
      )
    }
  )
  writer(
    "table1",
    "every_panel_skipped",
    "ok",
    list(plan = t1_plan, baselines = t1_full["E3"]),
    function(wb, it) {
      m <- cells_of(wb, t1_sheet)
      return(identical(unname(m[nrow(m), 1L]), "(no Table 1)"))
    }
  )
  writer(
    "table1",
    "full",
    "ok",
    list(plan = t1_plan, baselines = t1_full),
    function(wb, it) {
      m <- cells_of(wb, t1_sheet)
      # The header is row 6: a title, a note, 2 legend rows and a gap.
      body <- m[7:13, , drop = FALSE]
      return(
        is.null(it$value) &&
          identical(
            unname(m[6L, ]),
            c(
              "Enrollment",
              "Short name",
              "File",
              "Covariate",
              "Level",
              "Intervention",
              "Intervention %",
              "Comparator",
              "Comparator %",
              "SMD"
            )
          ) &&
          nrow(body) == 7L &&
          identical(unname(body[, 1L]), c(rep("E1", 6L), "E2")) &&
          identical(unname(body[1:4, 2L]), rep("One", 4L)) &&
          identical(unname(body[7L, 2L]), "E2") &&
          identical(unname(body[1:4, 4L]), c("Age", "Age", "Age", "Sex")) &&
          identical(unname(body[1L, 6:9]), c("15", "3", "1,234", "12.5")) &&
          identical(unname(body[2L, 8L]), "12.3 (4.5)") &&
          is.na(body[2L, 9L]) &&
          identical(
            unname(body[c(1L, 3L, 4L, 5L), 10L]),
            c("0.15", "0.1", "0.2", "0.25")
          ) &&
          is.na(body[6L, 10L]) &&
          orange %in% fill_at(wb, t1_sheet, 7L, 10L) &&
          length(fill_at(wb, t1_sheet, 9L, 10L)) == 0L &&
          red %in% fill_at(wb, t1_sheet, 10L, 10L) &&
          red %in% fill_at(wb, t1_sheet, 11L, 10L) &&
          orange %in% fill_at(wb, t1_sheet, 13L, 10L) &&
          length(wb$tables) == 1L
      )
    }
  )
  writer(
    "table1",
    "no_band",
    "ok",
    list(
      plan = list(spec = NULL),
      baselines = list(
        E1 = list(table1_raw = t1_of(c("Age", "Sex"), c("0.01", "0.05")))
      )
    ),
    function(wb, it) {
      m <- cells_of(wb, t1_sheet)
      f <- vapply(fills_of(wb, t1_sheet), function(s) s$fill, "")
      return(
        identical(unname(m[7:8, 2L]), c("E1", "E1")) &&
          sum(f %in% c(orange, red)) == 2L
      )
    }
  )

  # ---- The synthetic inputs of Skeleton$sync_randvars() --------------------
  sk_data <- function() {
    return(data.table::data.table(
      id = rep(1:2, each = 3L),
      isoyearweek = rep(c("2020-01", "2020-02", "2020-03"), 2L),
      x = 1:6
    ))
  }
  sk_new <- function(state = list(), data = sk_data(), extra = character()) {
    sk <- ns$Skeleton$new(data, 7L)
    sk$created_at <- fixed_time
    sk$randvars_state <- state
    for (col in extra) {
      sk$data[, (col) := 0L]
    }
    return(sk)
  }
  st <- function(...) {
    x <- list(...)
    return(lapply(x, function(v) {
      list(fn_hash = v[[1L]], added_columns = v[-1L])
    }))
  }
  add_col <- function(col, value = 1L) {
    force(col)
    force(value)
    return(function(skeleton, batch_data, config) {
      skeleton[, (col) := value]
      return(invisible(NULL))
    })
  }
  loaded <- list(
    ok = TRUE,
    value = list(lmed = data.table::data.table(id = 1L))
  )
  sy <- function(
    tag,
    expect,
    sk,
    fns,
    hashes,
    loader = loaded,
    config = NULL,
    check = NULL,
    must = NULL
  ) {
    tag <- paste0("sync_syn_", tag)
    x <- call_sync(
      sk,
      list(randvars_fns = fns, randvars_hashes = hashes, config = config),
      loader
    )
    put(tag, expect, x$it, list(state = x$state), must)
    if (expect == "error" && is.null(must)) {
      stop("fixture ", tag, " names no message")
    }
    if (expect == "ok" && !shows(check, sk, x$state)) {
      reach_fail(tag, "the skeleton does not show the branch")
    }
    return(invisible(NULL))
  }
  steps_of <- function(sk) names(sk$randvars_state)
  sy(
    "nothing",
    "ok",
    sk_new(),
    list(),
    character(),
    loader = NULL,
    check = function(sk, s) {
      return(
        isTRUE(s$value_is_self) &&
          isTRUE(s$same_data_object) &&
          length(sk$randvars_state) == 0L
      )
    }
  )
  sy(
    "in_sync",
    "ok",
    sk_new(st(a = c("h1", "ra")), extra = "ra"),
    list(a = add_col("ra")),
    c(a = "h1"),
    loader = NULL,
    check = function(sk, s) {
      return(identical(steps_of(sk), "a") && "ra" %in% names(sk$data))
    }
  )
  sy(
    "append_step",
    "ok",
    sk_new(st(a = c("h1", "ra")), extra = "ra"),
    list(a = add_col("ra"), b = add_col("rb", 2L)),
    c(a = "h1", b = "h2"),
    check = function(sk, s) {
      return(
        identical(steps_of(sk), c("a", "b")) &&
          identical(
            sk$randvars_state$b,
            list(fn_hash = "h2", added_columns = "rb")
          ) &&
          isTRUE(s$same_data_object)
      )
    }
  )
  sy(
    "remove_step",
    "ok",
    sk_new(st(a = c("h1", "ra"), b = c("h2", "rb")), extra = c("ra", "rb")),
    list(a = add_col("ra")),
    c(a = "h1"),
    loader = NULL,
    check = function(sk, s) {
      return(identical(steps_of(sk), "a") && !"rb" %in% names(sk$data))
    }
  )
  sy(
    "rename_first",
    "ok",
    sk_new(st(a = c("h1", "ra"), b = c("h2", "rb")), extra = c("ra", "rb")),
    list(c = add_col("rc"), b = add_col("rb")),
    c(c = "h3", b = "h2"),
    check = function(sk, s) {
      return(
        identical(steps_of(sk), c("c", "b")) &&
          identical(names(sk$data), c("id", "isoyearweek", "x", "rc", "rb"))
      )
    }
  )
  sy(
    "hash_change_second",
    "ok",
    sk_new(
      st(a = c("h1", "ra"), b = c("h2", "rb", "gone")),
      extra = c("ra", "rb")
    ),
    list(a = add_col("ra"), b = add_col("rb", 5L)),
    c(a = "h1", b = "h2new"),
    check = function(sk, s) {
      return(
        identical(sk$randvars_state$b$fn_hash, "h2new") &&
          identical(sk$randvars_state$b$added_columns, "rb") &&
          all(sk$data$rb == 5L)
      )
    }
  )
  sy(
    "stored_column_absent",
    "ok",
    sk_new(st(a = c("h1", "absent"))),
    list(a = add_col("ra")),
    c(a = "h2"),
    check = function(sk, s) identical(sk$randvars_state$a$added_columns, "ra")
  )
  sy(
    "state_null",
    "ok",
    sk_new(state = NULL),
    list(a = add_col("ra")),
    c(a = "h1"),
    check = function(sk, s) identical(steps_of(sk), "a")
  )
  sy(
    "returns_new_table",
    "ok",
    sk_new(),
    list(a = function(skeleton, batch_data, config) {
      out <- data.table::copy(skeleton)
      out[, ra := nrow(batch_data$lmed)]
      return(out)
    }),
    c(a = "h1"),
    check = function(sk, s) {
      return(isFALSE(s$same_data_object) && all(sk$data$ra == 1L))
    }
  )
  sy(
    "reads_config",
    "ok",
    sk_new(),
    list(a = function(skeleton, batch_data, config) {
      skeleton[, ra := config$value]
      cat("step a\n")
      message("a message")
      warning("a warning")
      return(1)
    }),
    c(a = "h1"),
    config = list(value = 9L),
    must = c("step a", "a message", "a warning"),
    check = function(sk, s) all(sk$data$ra == 9L)
  )
  sy(
    "no_slot_left",
    "ok",
    {
      sk <- sk_new()
      sk$data <- unserialize(serialize(sk$data, NULL))
      stopifnot(data.table::truelength(sk$data) == 0L)
      sk
    },
    list(a = add_col("ra")),
    c(a = "h1"),
    check = function(sk, s) {
      return(
        !"ra" %in% names(sk$data) &&
          identical(sk$randvars_state$a$added_columns, character(0))
      )
    }
  )
  sy(
    "row_count_change",
    "error",
    sk_new(),
    list(a = function(skeleton, batch_data, config) skeleton[id == 1L]),
    c(a = "h1"),
    must = "$register_randvars(\"a\") changed skeleton row count: before = 6, after = 3."
  )
  sy(
    "step_error",
    "error",
    sk_new(st(a = c("h1", "ra")), extra = "ra"),
    list(a = add_col("ra"), b = function(skeleton, batch_data, config) {
      stop("step b failed")
    }),
    c(a = "h1", b = "h2"),
    must = "step b failed"
  )
  sy(
    "loader_error",
    "error",
    sk_new(),
    list(a = add_col("ra")),
    c(a = "h1"),
    loader = list(
      ok = FALSE,
      class = c("simpleError", "error", "condition"),
      message = "no rawbatch"
    ),
    must = "no rawbatch"
  )
  sy(
    "hash_missing",
    "error",
    sk_new(),
    list(a = add_col("ra")),
    c(b = "h1"),
    must = "subscript out of bounds"
  )
  sy(
    "old_schema",
    "ok",
    {
      sk <- sk_new()
      sk$.__enclos_env__$private$.schema_version <- NULL
      sk
    },
    list(),
    character(),
    loader = NULL,
    check = function(sk, s) isTRUE(s$check_version$errored)
  )

  # ---- Formals, methods and fields -----------------------------------------
  fm <- function(f) {
    return(lapply(formals(f), deparse))
  }
  items$formals_rare <- fm(ns$.write_overview_rare)
  items$formals_table1 <- fm(ns$.write_overview_table1)
  gen <- ns$Skeleton
  items$skeleton_class <- list(
    classname = gen$classname,
    public_methods = lapply(gen$public_methods, fm),
    private_methods = lapply(gen$private_methods, fm),
    active = lapply(gen$active, fm),
    public_fields = clean(gen$public_fields),
    private_fields = clean(gen$private_fields),
    schema_version = ns$.SKELETON_SCHEMA_VERSION,
    lock_objects = gen$lock_objects,
    cloneable = gen$cloneable
  )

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
tmp <- tempfile("cc36_golden_q9_")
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
  .cc36_fields <- function(x) {
    nm <- sort(ls(x, all.names = TRUE))
    nm <- nm[!vapply(nm, function(n) bindingIsActive(n, x), TRUE)]
    nm <- setdiff(nm, ".__enclos_env__")
    nm <- nm[!vapply(nm, function(n) is.function(get(n, envir = x)), TRUE)]
    return(stats::setNames(lapply(nm, function(n) get(n, envir = x)), nm))
  }
  .cc36_rec <- function(kind, fm, env) {
    st <- .cc36_state
    # The count lives in an option, because a worker process MAY load the
    # package again for a new task. A count in the namespace then starts
    # again at 1, and a new call overwrites the files of an earlier one.
    n <- getOption("cc36_n", 0L) + 1L
    options(cc36_n = n)
    id <- file.path(REC_DIR, sprintf("%d_%06d", Sys.getpid(), n))
    .cc36_log(kind)
    a <- list()
    for (nm in fm) {
      if (!eval(call("missing", as.name(nm)), env)) {
        a[nm] <- list(get(nm, envir = env))
      }
    }
    extra <- list()
    if (inherits(a$plan, "R6")) {
      extra$plan_r6 <- class(a$plan)
      a$plan <- .cc36_fields(a$plan)
    }
    if (identical(kind, "sync")) {
      self <- get("self", envir = env)
      extra$class <- class(self)
      extra$fields <- .cc36_fields(self)
      extra$private <- .cc36_fields(self$.__enclos_env__$private)
      if (data.table::is.data.table(self$data)) {
        extra$alloc <- data.table::truelength(self$data)
      }
      st[[paste0("addr_", id)]] <- if (data.table::is.data.table(self$data)) {
        data.table::address(self$data)
      } else {
        NA_character_
      }
      # The loader reads files that the tests delete. The wrapper saves what
      # it gives, and the replay gives the same.
      if ("batch_data_loader" %in% names(a)) {
        a$batch_data_loader <- NULL
        loader <- get("batch_data_loader", envir = env)
        lfile <- paste0(id, "_loader.rds")
        assign(
          "batch_data_loader",
          function() {
            v <- withCallingHandlers(loader(), error = function(e) {
              saveRDS(
                list(
                  ok = FALSE,
                  class = class(e),
                  message = conditionMessage(e)
                ),
                lfile
              )
            })
            saveRDS(list(ok = TRUE, value = v), lfile)
            return(v)
          },
          envir = env
        )
      }
    }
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
          environment()
        )),
        TRUE
      ),
      envir = env
    )
    return(invisible(NULL))
  }
  .cc36_done <- function(id, kind, value, env) {
    ok <- !identical(value, "cc36-abnormal")
    after <- list(ok = ok)
    if (identical(kind, "sync")) {
      self <- get("self", envir = env)
      after$fields <- .cc36_fields(self)
      after$private <- .cc36_fields(self$.__enclos_env__$private)
      now <- if (data.table::is.data.table(self$data)) {
        data.table::address(self$data)
      } else {
        NA_character_
      }
      after$same_data_object <- identical(
        now,
        .cc36_state[[paste0("addr_", id)]]
      )
      after$value_is_self <- ok && identical(value, self)
      after$value <- if (ok && !after$value_is_self) value
    } else {
      after$value <- if (ok) value
      after$wb <- get("wb", envir = env)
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
  .s3_ett_worker = "tteplan_s2_s3_workers.R",
  .s3_feasibility_worker = "r6_tteplan_feasibility.R"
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
        shQuote(file.path(tmp, paste0("replay_", names(roots)[i])))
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
pre[!pre %in% kinds] <- "class"
cat("ITEMS", paste(names(table(pre)), table(pre), collapse = " "), "\n")
cat("GOLDEN_SAME", length(all_names), "\n")
