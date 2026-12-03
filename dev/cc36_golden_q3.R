# Usage: Rscript dev/cc36_golden_q3.R [<current tree>]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 3 of swereg #36 plan 2 splits .tte_observed_var() and the
# save_rawbatch() method of RegistryStudy into helpers. This script compares the
# outputs of baseline commit 62f2ba89 with the outputs of the current tree. Each
# tree runs the same driver in its own Rscript process.
#
# The recorded inputs. A recorder process runs the 19 test files of the phase
# list, as the baseline commit holds them, on a probe copy of the baseline tree.
# The probe copy adds one statement at the start of .tte_observed_var(), of
# .validate_n_workers() and of two batch targets. The method save_rawbatch()
# calls .validate_n_workers() in its first statement, so the probe sees every
# call and the method itself has no edit. The probe saves the arguments at the
# start of every call, and records whether the call returned or stopped. For
# save_rawbatch() it also saves the non-function fields of the study, the files
# of the rawbatch directory and the allocated column slots of the input tables.
# An input that the probe cannot record stops the script. A failed, errored or
# skipped test stops the script. The total of passed expectations MUST be 1175,
# the count of the same files on a clean copy of the baseline. Both drivers
# replay the same saved inputs, one entry per call. A replay MUST have the outcome
# that the call had in the tests.
#
# Worker processes. A process that is not the recorder appends a line to a log
# at each call of a target or of a batch target. The script stops if a target
# ran there. It also stops if no line of .rawbatch_write_worker() or of
# .process_one_batch_snapshot() is in the log, because then the probe did not
# reach the workers. It stops if a test file names another batch target. The
# measured result is in the lines BATCH_TARGETS and WORKER_CALLS: no worker
# calls a target. The source agrees. In R/, .tte_observed_var() has three call
# sites: the spec reader, TTEPlan$add_one_ett() and TTEDesign$new(). Nothing in
# R/ calls save_rawbatch(). Neither probed batch target reaches any of these.
#
# The synthetic inputs. At least one fixture per branch of both targets. Each
# fixture is registered with the outcome it MUST have, "ok" or "error". An "ok"
# fixture checks the value, the files or the tables of its branch. An "error"
# fixture names its message. The driver asserts them in both trees.
#
# The recorded content.
#   - Every call: its value and its visibility, every printed line, and the
#     class and text of every condition.
#   - save_rawbatch(): the name of every file and directory in the rawbatch
#     directory, the bytes of every file, and the content of every rawbatch
#     file. A .batchit__ commit record has its content only. The non-function
#     fields of the study, and the input tables after the call. A table is
#     recorded with its values, attributes, key and indices, and with the
#     allocated length of its columns and of its names.
#   - Synthetic fixtures that replace .batch_stream() record its arguments, with
#     each payload. Fixtures that replace qs2_write_atomic() record its arguments.
#   - The names and formals of every RegistryStudy method, the fields of the
#     generator, and the formals of .tte_observed_var().
#
# One mask applies, to the name of a temporary file. It becomes <tmp> in a
# message and in the `attempt` field of the .batchit__ commit record that a
# parallel write leaves. Two runs on one tree give two names. Both drivers use
# the same work directory, so no other path is masked. The script sets
# `created_at` of each study to a fixed time, so no timestamp is masked. It drops
# the .internal.selfref pointer of a data.table, records any other external
# pointer as a marker, and records a function as its text. Process ids, names of
# daemon profiles and the worker order are not recorded.
#
# Both drivers run with the JIT compiler off, so that the class of a
# missing-argument error does not depend on the size of a function.
#
# The verdict is FIXTURE_COVERAGE_OK <n fixtures>, then GOLDEN_SAME <n items>
# and exit 0. A fixture that misses its outcome prints REACH_FAIL and exits 1.
# A differing item prints its name and exits 1.

args <- commandArgs(TRUE)
repo <- normalizePath(getwd())
current <- normalizePath(if (length(args) >= 1L) args[1] else repo)

# ---- The recorder: the inputs of the phase test files ---------------------
recorder <- function(pkg_root, out_file, log_file) {
  test_root <- file.path(pkg_root, "tests", "testthat")
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  setwd(pkg_root)
  rec <- new.env()
  rec$calls <- list()
  rec$ok <- logical()
  rec$skipped <- character()
  alloc <- function(x) {
    if (data.table::is.data.table(x)) {
      return(data.table::truelength(x))
    }
    if (is.list(x)) {
      return(lapply(x, alloc))
    }
    return(NULL)
  }
  dir_content <- function(d) {
    f <- list.files(d, recursive = TRUE, all.files = TRUE, include.dirs = TRUE)
    out <- lapply(f, function(x) {
      p <- file.path(d, x)
      if (dir.exists(p)) {
        return(NULL)
      }
      return(readBin(p, "raw", file.size(p)))
    })
    names(out) <- f
    return(out)
  }
  study_fields <- function(self) {
    nm <- sort(ls(self, all.names = TRUE))
    nm <- nm[!vapply(nm, function(n) bindingIsActive(n, self), TRUE)]
    nm <- setdiff(nm, ".__enclos_env__")
    nm <- nm[!grepl("_cp$", nm)]
    nm <- nm[!vapply(nm, function(n) is.function(self[[n]]), TRUE)]
    return(stats::setNames(lapply(nm, function(n) self[[n]]), nm))
  }
  assign(
    ".cc36_rec",
    function(kind, fm, env) {
      id <- length(rec$calls) + 1L
      do.call(
        on.exit,
        list(bquote(.cc36_done(.(id), returnValue("cc36-abnormal"))), TRUE),
        envir = env
      )
      r <- tryCatch(
        {
          a <- list()
          for (nm in fm) {
            if (!eval(call("missing", as.name(nm)), env)) {
              a[nm] <- list(get(nm, envir = env))
            }
          }
          x <- list(kind = kind, args = a)
          if (identical(kind, "save")) {
            self <- get("self", envir = env)
            x$alloc <- alloc(a$data)
            x$fields <- study_fields(self)
            x$files <- dir_content(self$data_rawbatch_dir)
          }
          serialize(x, NULL)
        },
        error = function(e) {
          rec$skipped <- c(rec$skipped, paste(kind, conditionMessage(e)))
          return(raw())
        }
      )
      rec$calls[[id]] <- r
      rec$ok[id] <- FALSE
      return(invisible(NULL))
    },
    envir = globalenv()
  )
  assign(
    ".cc36_done",
    function(id, value) {
      rec$ok[id] <- !identical(value, "cc36-abnormal")
      return(invisible(NULL))
    },
    envir = globalenv()
  )
  files <- paste0(
    "test-",
    c(
      "landmark-contract",
      "spec_shape",
      "batch_rawbatch_production",
      "mirai_error_contract",
      "n_workers_entry_points",
      "rawbatch_file_layout",
      "set_batches",
      "registrystudy",
      "worker_count_validation",
      "qs2_read_dt_alloc",
      "matched_sets",
      "dt-alloc-registry",
      "code_identity",
      "process_skeletons_loud_errors",
      "population_aggregations",
      "incremental-clean-parity",
      "reload-spec-structural-isolation",
      "schema-refusal",
      "interval-convention"
    ),
    ".R"
  )
  Sys.setenv(NOT_CRAN = "true")
  total <- c(failed = 0L, errored = 0L, skipped = 0L, passed = 0L)
  for (f in files) {
    n0 <- length(rec$calls)
    res <- NULL
    utils::capture.output(
      res <- as.data.frame(suppressWarnings(suppressMessages(
        testthat::test_file(file.path(test_root, f), reporter = "silent")
      )))
    )
    new <- rec$calls[seq_along(rec$calls) > n0 & lengths(rec$calls) > 0L]
    kinds <- vapply(new, function(r) unserialize(r)$kind, "")
    cat(
      "RECORDED",
      f,
      "observed",
      sum(kinds == "observed"),
      "save",
      sum(kinds == "save"),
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
  if (total[["passed"]] != 1175L) {
    cat("RECORDER_TESTS_TOTAL_WRONG", total[["passed"]], "expected 1175\n")
    quit(status = 1L)
  }
  # The batch targets that the test files dispatch, then the calls in other
  # processes.
  log <- if (file.exists(log_file)) readLines(log_file) else character()
  used <- grep("^[0-9]+ target ", log, value = TRUE)
  used <- sort(unique(sub("^[0-9]+ target ", "", used)))
  cat("BATCH_TARGETS", used, "\n")
  if (!identical(used, c(".process_one_batch_snapshot", ".rawbatch_write_worker"))) {
    cat("BATCH_TARGETS_NOT_PROBED\n")
    quit(status = 1L)
  }
  log <- log[sub(" .*$", "", log) != as.character(Sys.getpid())]
  kind <- sub("^[0-9]+ ", "", log)
  kinds <- c(
    "observed",
    "save",
    ".rawbatch_write_worker",
    ".process_one_batch_snapshot"
  )
  n <- vapply(kinds, function(k) sum(kind == k), 1L)
  cat("WORKER_CALLS", paste(kinds, n), "\n")
  if (any(n[1:2] > 0L)) {
    cat("WORKER_CALLED_A_TARGET\n")
    quit(status = 1L)
  }
  if (any(n[3:4] == 0L)) {
    cat("WORKER_PROBE_NOT_REACHED\n")
    quit(status = 1L)
  }
  if (length(rec$skipped)) {
    cat("RECORD_SKIPPED", unique(rec$skipped), sep = "\n  ")
    quit(status = 1L)
  }
  # One entry per call. No duplicate is removed.
  out <- Map(function(r, ok) list(call = r, ok = ok), rec$calls, rec$ok)
  cat("RECORDED_CALLS", length(out), "\n")
  saveRDS(out, out_file)
}

# ---- The driver ------------------------------------------------------------
driver <- function(pkg_root, rec_file, out_file, work_dir) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  ns <- asNamespace("swereg")
  G <- ns$RegistryStudy
  data.table::setDTthreads(2L)
  # The class of a missing-argument error depends on whether the JIT compiled
  # the function. The JIT compiles a function after some calls, by its size.
  compiler::enableJIT(0L)
  unlink(work_dir, recursive = TRUE)
  dir.create(work_dir)
  # Content only. An R6 object or another environment becomes the content of
  # its non-function, non-active bindings. A function becomes its text.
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
      return(list(env = class(x), bindings = v))
    }
    if (typeof(x) == "externalptr") {
      return(list(pointer = TRUE))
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

  # The name of a temporary file, as qs2_write_atomic() and batchit build it.
  mask_tmp <- function(x) {
    return(gsub(
      "\\.qs2((\\.[0-9a-f]+)?\\.stage[0-9a-f]+)?\\.tmp[0-9a-f]+",
      ".qs2<tmp>",
      x
    ))
  }

  # One call: its value and visibility, every printed line, and the class and
  # text of every condition.
  run <- function(expr) {
    conds <- list()
    note <- function(cnd) {
      conds[[length(conds) + 1L]] <<- list(
        class = class(cnd),
        text = mask_tmp(conditionMessage(cnd))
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
  reach_fail <- function(tag, msg) {
    cat("REACH_FAIL", paste0(tag, ":"), msg, "\n")
    quit(status = 1L)
  }
  items <- list()
  registry <- list()
  produced <- character()
  put <- function(tag, expect, it, extra, must = NULL, must_not = NULL) {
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
    text <- if (it$errored) it$error else it$printed
    for (m in must) {
      if (!any(grepl(m, text, fixed = TRUE))) {
        reach_fail(tag, paste("no line with:", m))
      }
    }
    for (m in must_not) {
      if (any(grepl(m, text, fixed = TRUE))) {
        reach_fail(tag, paste("a line with:", m))
      }
    }
    produced <<- c(produced, tag)
    return(invisible(NULL))
  }


  # ---- .tte_observed_var() -------------------------------------------------
  do_observed <- function(
    tag,
    expect,
    a,
    must = NULL,
    check = NULL,
    it = run(do.call(ns$.tte_observed_var, a, quote = TRUE))
  ) {
    put(tag, expect, it, list(value = clean(it$value)), must)
    if (!is.null(check) && !isTRUE(check(it$value))) {
      reach_fail(tag, "the value does not show the branch")
    }
    return(invisible(NULL))
  }

  # ---- save_rawbatch() -----------------------------------------------------
  # The state of the caller's tables, with the allocated slots.
  table_state <- function(x) {
    if (data.table::is.data.table(x)) {
      return(list(
        content = clean(x),
        names = names(x),
        key = data.table::key(x),
        indices = data.table::indices(x, vectors = TRUE),
        slots = data.table::truelength(x),
        name_slots = data.table::truelength(names(x))
      ))
    }
    if (is.list(x)) {
      return(list(
        content = clean(x),
        elements = lapply(seq_along(x), function(i) {
          return(table_state(.subset2(x, i)))
        })
      ))
    }
    return(clean(x))
  }
  # Every file and directory below `d`, in the order of their names.
  dir_state <- function(d) {
    f <- sort(
      list.files(d, recursive = TRUE, all.files = TRUE, include.dirs = TRUE),
      method = "radix"
    )
    out <- lapply(f, function(x) {
      p <- file.path(d, x)
      if (dir.exists(p)) {
        return("directory")
      }
      if (startsWith(basename(x), ".batchit__")) {
        # The commit record of a parallel write. `attempt` is the name of a
        # temporary file.
        obj <- qs2::qs_read(p)
        stopifnot(grepl("^[0-9a-f]+$", obj$attempt))
        obj$attempt <- "<tmp>"
        return(list(content = clean(obj)))
      }
      bytes <- readBin(p, "raw", file.size(p))
      if (grepl("_rawbatch_.*[.]qs2$", x)) {
        obj <- tryCatch(qs2::qs_read(p), error = function(e) "not qs2")
        return(list(content = clean(obj), bytes = bytes))
      }
      return(list(bytes = bytes))
    })
    names(out) <- f
    return(out)
  }
  fixed_time <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
  # An empty study directory that has the same path in both trees.
  new_dir <- function(tag) {
    d <- file.path(work_dir, tag)
    dir.create(d)
    return(d)
  }
  do_save <- function(
    tag,
    expect,
    study,
    a,
    must = NULL,
    check = NULL,
    dir = study$data_rawbatch_dir,
    extra = NULL,
    it = run(do.call(study$save_rawbatch, a, quote = TRUE))
  ) {
    force(it)
    value_is_study <- identical(it$value, study)
    if (!it$errored && !value_is_study) {
      reach_fail(tag, "the value is not the study")
    }
    files <- dir_state(dir)
    put(
      tag,
      expect,
      it,
      list(
        value_is_study = value_is_study,
        files = files,
        tables = table_state(a$data),
        fields = clean(study),
        private = clean(study$.__enclos_env__$private),
        extra = extra
      ),
      must
    )
    if (!is.null(check) && !isTRUE(check(files, study, a$data, it))) {
      reach_fail(tag, "the files or tables do not show the branch")
    }
    return(invisible(it))
  }
  # Replace one function while `expr` runs.
  with_binding <- function(name, value, env, expr) {
    old <- get(name, envir = env, inherits = FALSE)
    put_back <- function(v) {
      locked <- bindingIsLocked(name, env)
      if (locked) {
        unlockBinding(name, env)
      }
      assign(name, v, envir = env)
      if (locked) {
        lockBinding(name, env)
      }
      return(invisible(NULL))
    }
    on.exit(put_back(old))
    put_back(value)
    return(force(expr))
  }

  # ---- The recorded calls --------------------------------------------------
  # unserialize() does not keep the allocated slots.
  realloc <- function(x, slots) {
    if (data.table::is.data.table(x)) {
      if (slots > length(x)) {
        data.table::setalloccol(x, slots - length(x))
      }
      return(x)
    }
    if (is.list(x)) {
      for (i in seq_along(x)) {
        if (!is.null(x[[i]])) {
          x[[i]] <- realloc(x[[i]], slots[[i]])
        }
      }
    }
    return(x)
  }
  rec <- readRDS(rec_file)
  for (k in seq_along(rec)) {
    r <- unserialize(rec[[k]]$call)
    expect <- if (rec[[k]]$ok) "ok" else "error"
    if (identical(r$kind, "observed")) {
      do_observed(sprintf("observed_rec_%04d", k), expect, r$args)
      next
    }
    tag <- sprintf("save_rec_%04d", k)
    d <- new_dir(tag)
    f <- r$fields
    study <- G$new(data_rawbatch_dir = d, group_names = f$group_names)
    for (nm in names(f)) {
      study[[nm]] <- f[[nm]]
    }
    study$created_at <- fixed_time
    for (nm in names(r$files)) {
      p <- file.path(d, nm)
      if (is.null(r$files[[nm]])) {
        dir.create(p, recursive = TRUE, showWarnings = FALSE)
      } else {
        dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
        writeBin(r$files[[nm]], p)
      }
    }
    a <- r$args
    if (!is.null(a$data)) {
      a["data"] <- list(realloc(a$data, r$alloc))
    }
    do_save(tag, expect, study, a)
  }

  # ---- The synthetic inputs of .tte_observed_var() -------------------------
  os <- function(tag, a, check) {
    do_observed(paste0("observed_syn_", tag), "ok", a, NULL, check)
    return(invisible(NULL))
  }
  ob <- function(tag, a, must) {
    do_observed(paste0("observed_syn_", tag), "error", a, must)
    return(invisible(NULL))
  }
  is_column <- function(v) {
    return(identical(v, ns$.tte_new_observed_var(column = "rd_observed")))
  }
  is_sentinel <- function(v) {
    return(identical(v, ns$.tte_new_observed_var(sentinel = "row_presence")))
  }
  os("null", list(x = NULL), is.null)
  os("column", list(x = list(column = "rd_observed")), is_column)
  os("sentinel", list(x = list(sentinel = "row_presence")), is_sentinel)
  os(
    "context",
    list(x = list(column = "rd_observed"), context = "enrollments[[2]]$o"),
    is_column
  )
  os(
    "data_frame",
    list(x = data.frame(column = "rd_observed")),
    is_column
  )
  normal <- ns$.tte_new_observed_var(column = "rd_observed")
  os("normalised", list(x = normal), is_column)
  odd <- structure(list(1, b = 2), class = c("more", "tte_observed_var"))
  os("normalised_odd", list(x = odd), function(v) identical(v, odd))
  os(
    "column_named_value",
    list(x = list(column = c(a = "rd_observed"))),
    function(v) identical(v$column, c(a = "rd_observed"))
  )
  os(
    "duplicate_column",
    list(x = list(column = "rd_observed", column = "other")),
    is_column
  )
  # The message of every rule, in the order of the rules.
  mapping <- paste0(
    "observed_var must be a mapping with exactly one of `column` or ",
    "`sentinel`. Write `observed_var: {column: <name>}` for a real logical ",
    "column, or `observed_var: {sentinel: row_presence}` for a trimmed skeleton."
  )
  not_mapping <- list(
    text = "row_presence",
    named_text = c(column = "x"),
    number = 1,
    logical = TRUE,
    na = NA,
    empty = list(),
    unnamed = list("a"),
    fn = mean,
    frame_empty = data.frame()
  )
  for (k in names(not_mapping)) {
    ob(paste0("mapping_", k), list(x = not_mapping[[k]]), mapping)
  }
  unknown <- list(
    one = list(list(nonsense = 1), "nonsense"),
    two = list(list(b = 1, a = 2), "b, a"),
    with_column = list(list(column = "x", Sentinel = "row_presence"), "Sentinel"),
    partial = list(list(col = "x"), "col"),
    blank = list(stats::setNames(list("x"), ""), ""),
    na = list(stats::setNames(list("x"), NA_character_), "NA"),
    part_named = list(list(column = "x", "row_presence"), "")
  )
  for (k in names(unknown)) {
    ob(
      paste0("unknown_", k),
      list(x = unknown[[k]][[1L]]),
      paste0(
        "observed_var has unknown key(s): ",
        unknown[[k]][[2L]],
        ". Use `column` or `sentinel`."
      )
    )
  }
  both <- list(
    set = list(column = "x", sentinel = "row_presence"),
    column_null = list(column = NULL, sentinel = "row_presence"),
    sentinel_null = list(sentinel = NULL, column = "x"),
    invalid = list(column = 1, sentinel = 2)
  )
  for (k in names(both)) {
    ob(
      paste0("both_", k),
      list(x = both[[k]]),
      "observed_var gives both `column` and `sentinel`. Give exactly one."
    )
  }
  # The unknown-key rule lets only an object with no name at all pass to the
  # rule that refuses neither key. Its names() method returns character().
  registerS3method("names", "cc36_no_names", function(x) character())
  ob(
    "neither",
    list(x = structure(list(1), class = "cc36_no_names")),
    "observed_var must give exactly one of `column` or `sentinel`."
  )
  not_name <- list(
    null = NULL,
    number = 1,
    none = character(),
    two = c("a", "b"),
    na_text = NA_character_,
    na = NA,
    empty = "",
    list = list("a"),
    factor = factor("a")
  )
  for (key in c("column", "sentinel")) {
    text <- paste0(
      "observed_var$",
      key,
      if (key == "column") {
        " must be a single non-empty column name."
      } else {
        " must be a single sentinel name."
      }
    )
    for (k in names(not_name)) {
      x <- stats::setNames(list(not_name[[k]]), key)
      ob(paste0(key, "_", k), list(x = x), text)
    }
  }
  for (v in c("x", "ROW_PRESENCE", "row_presence ")) {
    ob(
      paste0("sentinel_unknown_", v),
      list(x = list(sentinel = v)),
      paste0(
        "observed_var$sentinel is '",
        v,
        "', which swereg does not know. The known sentinel(s): row_presence."
      )
    )
  }
  # Every rule names the context.
  ctx <- list(
    mapping = list("x", "CTX must be a mapping"),
    unknown = list(list(z = 1), "CTX has unknown key(s): z"),
    both = list(both$set, "CTX gives both"),
    neither = list(
      structure(list(1), class = "cc36_no_names"),
      "CTX must give exactly one"
    ),
    column = list(list(column = 1), "CTX$column must be"),
    sentinel = list(list(sentinel = 1), "CTX$sentinel must be"),
    unknown_sentinel = list(list(sentinel = "z"), "CTX$sentinel is 'z'")
  )
  for (k in names(ctx)) {
    ob(
      paste0("context_", k),
      list(x = ctx[[k]][[1L]], context = "CTX"),
      ctx[[k]][[2L]]
    )
    # A context that stops is evaluated only in a refusal.
    do_observed(
      paste0("observed_syn_context_stops_", k),
      "error",
      NULL,
      "boom",
      it = run(ns$.tte_observed_var(ctx[[k]][[1L]], stop("boom")))
    )
  }
  do_observed(
    "observed_syn_context_not_evaluated",
    "ok",
    NULL,
    NULL,
    is_column,
    it = run(ns$.tte_observed_var(list(column = "rd_observed"), stop("boom")))
  )
  do_observed(
    "observed_syn_context_not_evaluated_sentinel",
    "ok",
    NULL,
    NULL,
    is_sentinel,
    it = run(ns$.tte_observed_var(list(sentinel = "row_presence"), stop("boom")))
  )
  do_observed(
    "observed_syn_x_stops",
    "error",
    NULL,
    "boom",
    it = run(ns$.tte_observed_var(stop("boom")))
  )
  ob("x_missing", list(), "x")
  # The same call on the compiled function, as an installed package holds it.
  do_observed(
    "observed_syn_x_missing_compiled",
    "error",
    NULL,
    "x",
    it = run(compiler::cmpfun(ns$.tte_observed_var)())
  )

  # ---- The synthetic inputs of save_rawbatch() -----------------------------
  ids_path <- function(s) s$set_ids(1:8)
  bid_path <- function(s) s$set_batches(list(c(1L, 5L, 3L), c(2L, 8L), c(4L, 6L, 7L)))
  overlap_path <- function(s) s$set_batches(list(1:3, 3:6, 6:8))
  roster_of <- function(skeleton_id) {
    return(data.table::data.table(
      lopnr = c(1L, 2L, 3L, 1L, 4L, 5L),
      set_id = c("a", "a", "b", "b", "c", "c"),
      role = c("case", "control", "case", "control", "case", "control"),
      skeleton_id = skeleton_id
    ))
  }
  rekey_path <- function(s) {
    return(s$set_matched_sets(roster_of(11:16), sets_per_batch = 1L))
  }
  identity_path <- function(s) {
    r <- roster_of(1:6)
    r[["skeleton_id"]] <- r[["lopnr"]]
    r <- r[c(1:3, 5:6)]
    return(s$set_matched_sets(r, sets_per_batch = 1L))
  }
  make_study <- function(tag, set, ...) {
    d <- new_dir(tag)
    s <- G$new(data_rawbatch_dir = d, group_names = c("g", "h"), batch_size = 3L, ...)
    if (!is.null(set)) {
      set(s)
    }
    s$created_at <- fixed_time
    return(s)
  }
  # One call on a new study. `data` is a function that builds the input.
  sv <- function(
    tag,
    expect,
    set,
    data,
    must = NULL,
    check = NULL,
    n_workers = 1L,
    group = "g",
    before = NULL,
    ...
  ) {
    tag <- paste0("save_syn_", tag)
    s <- make_study(tag, set, ...)
    if (!is.null(before)) {
      before(s)
    }
    a <- list(group = group, data = NULL, n_workers = n_workers)
    a["data"] <- list(data())
    return(do_save(tag, expect, s, a, must, check))
  }
  tab <- function(...) {
    return(data.table::data.table(
      lopnr = c(8L, 3L, 3L, 1L, 6L, 2L, 9L, 5L, 4L, 7L),
      v = letters[1:10],
      ...
    ))
  }
  lst <- function() {
    return(list(
      one = tab(),
      two = tab(w = 1:10),
      lookup = data.table::data.table(code = c("x", "y")),
      frame = data.frame(lopnr = 1:2),
      vec = 1:3,
      none = NULL
    ))
  }
  wrote <- function(n, group = "g") {
    return(function(files, study, data, it) {
      f <- sprintf("%05d_rawbatch_%s.qs2", seq_len(n), group)
      return(
        all(f %in% names(files)) &&
          !any(vapply(files[f], identical, TRUE, "directory")) &&
          group %in% study$groups_saved
      )
    })
  }
  no_bid <- function(x) {
    tabs <- if (data.table::is.data.table(x)) list(x) else x
    return(!any(vapply(tabs, function(t) "BID" %in% names(t), TRUE)))
  }
  # Row order shows whether the method keyed the caller's table.
  in_order <- function(x) {
    ids <- if (data.table::is.data.table(x)) x$lopnr else x$one$lopnr
    return(isTRUE(all.equal(ids, tab()$lopnr)))
  }
  paths <- list(
    ids = ids_path,
    bid = bid_path,
    overlap = overlap_path,
    rekey = rekey_path,
    identity = identity_path
  )
  n_files <- c(ids = 3L, bid = 3L, overlap = 3L, rekey = 3L, identity = 3L)
  for (p in names(paths)) {
    for (shape in c("table", "list")) {
      for (w in 1:2) {
        sv(
          paste(p, shape, w, sep = "_"),
          "ok",
          paths[[p]],
          if (shape == "table") tab else lst,
          if (w == 1L) "batch 1 / 3",
          function(files, study, data, it) {
            # The BID path sorts the caller's table, and the others do not.
            sorted <- !in_order(data)
            bytes <- files[["00001_rawbatch_g.qs2"]]
            return(
              wrote(n_files[[p]])(files, study, data, it) &&
                no_bid(data) &&
                identical(sorted, p %in% c("ids", "bid", "identity")) &&
                length(bytes$bytes) > 0L &&
                identical(
                  any(grepl("roster", names(files))),
                  p %in% c("rekey", "identity")
                )
            )
          },
          n_workers = w
        )
      }
    }
  }
  # Input shapes, on the BID path, the overlap path and the re-key path.
  keyed <- function() {
    d <- tab()
    data.table::setkeyv(d, "lopnr")
    data.table::setindexv(d, "v")
    return(d)
  }
  no_slots <- function() {
    return(structure(
      list(lopnr = c(8L, 3L, 1L), v = 1:3),
      class = c("data.table", "data.frame"),
      row.names = 1:3
    ))
  }
  shapes <- list(
    keyed = keyed,
    old_bid = function() tab(BID = 10:1),
    column_b = function() tab(b = 10:1),
    column_names = function() tab(data = 1:10, dt = 1:10, prepared = 1:10, id_col = 1:10),
    zero_rows = function() tab()[0L],
    other_ids = function() data.table::data.table(lopnr = 101:103, v = 1:3),
    na_id = function() data.table::data.table(lopnr = c(NA, 1L, 2L), v = 1:3),
    double_id = function() data.table::data.table(lopnr = c(8, 3, 1), v = 1:3),
    id_only = function() data.table::data.table(lopnr = 8:1),
    data_frame = function() as.data.frame(tab()),
    list_empty = function() list(),
    list_unnamed = function() list(tab(), tab()),
    list_part_named = function() list(one = tab(), tab(w = 1L)),
    list_same_name = function() list(one = tab(), one = tab(w = 1:10)),
    list_alias = function() {
      d <- tab()
      return(list(one = d, two = d))
    },
    list_no_id = function() list(x = data.table::data.table(z = 1:2)),
    list_keyed = function() list(one = keyed(), two = keyed()),
    list_bid = function() list(one = tab(BID = 10:1), two = tab()),
    null = function() NULL,
    vector = function() c(a = 1, b = 2),
    number = function() 7
  )
  many <- c(bid = "bid", overlap = "overlap", rekey = "rekey")
  # The BID path looks up an element by its name, so an empty name stops it.
  bad_shapes <- c(bid_list_part_named = "subscript out of bounds")
  for (p in many) {
    for (k in names(shapes)) {
      id <- paste0(p, "_", k)
      sv(
        paste0("shape_", id),
        if (id %in% names(bad_shapes)) "error" else "ok",
        paths[[p]],
        shapes[[k]],
        if (id %in% names(bad_shapes)) bad_shapes[[id]],
        if (!id %in% names(bad_shapes)) wrote(3L)
      )
    }
  }
  # A list with no names, or with one name twice, keeps BID in the tables that
  # the method cannot look up by name.
  for (k in c("list_unnamed", "list_same_name")) {
    sv(
      paste0("keeps_bid_", k),
      "ok",
      bid_path,
      shapes[[k]],
      NULL,
      function(files, study, data, it) "BID" %in% names(data[[2L]])
    )
  }
  # A table with no free column slot, and a join that stops.
  bad_join <- function() list(one = tab(), two = data.table::data.table(lopnr = "a", v = 1L))
  sv("no_slots_bid", "error", bid_path, no_slots, "the columns to join by must be specified")
  sv("no_slots_overlap", "ok", overlap_path, no_slots, NULL, wrote(3L))
  # The first table keeps BID, because the method stops before on.exit().
  sv(
    "bad_join",
    "error",
    bid_path,
    bad_join,
    "Incompatible join types",
    function(files, study, data, it) {
      return("BID" %in% names(data$one) && length(files) == 0L)
    }
  )
  # ---- The refusals and the early return -----------------------------------
  sv("unknown_group", "error", bid_path, tab, "group 'z' not in group_names: g, h", group = "z")
  sv("two_groups", "error", bid_path, tab, "the condition has length > 1", group = c("g", "h"))
  sv("na_group", "error", bid_path, tab, "group 'NA' not in group_names", group = NA)
  sv("no_group", "error", bid_path, tab, "argument is of length zero", group = NULL)
  no_id <- function() data.table::data.table(x = 1:3)
  bare <- "save_rawbatch(): the data.table of group 'g' has no column `lopnr`."
  for (p in c("bid", "overlap", "rekey", "identity")) {
    sv(paste0("no_id_", p), "error", paths[[p]], no_id, bare)
  }
  sv("no_id_two_workers", "error", bid_path, no_id, bare, n_workers = 2L)
  sv(
    "other_id_col",
    "ok",
    function(s) s$set_batches(list(1:2, 3L)),
    function() data.table::data.table(pid = 3:1, lopnr = 1:3),
    NULL,
    function(files, study, data, it) {
      first <- files[["00001_rawbatch_g.qs2"]]$content
      return(
        wrote(2L)(files, study, data, it) && identical(first$list[[1L]], 2:1)
      )
    },
    id_col = "pid"
  )
  sv(
    "other_id_col_missing",
    "error",
    bid_path,
    tab,
    "has no column `pid`",
    id_col = "pid"
  )
  counts <- list(
    zero = 0L,
    frac = 2.5,
    na = NA,
    text = "2",
    null = NULL,
    two = 1:2,
    huge = 3e9,
    negative = -1
  )
  for (k in names(counts)) {
    sv(
      paste0("workers_", k),
      "error",
      bid_path,
      tab,
      "save_rawbatch(): n_workers must be a single whole number",
      n_workers = counts[[k]]
    )
    # The count is refused before the group and before the early return.
    sv(
      paste0("workers_group_", k),
      "error",
      bid_path,
      tab,
      "save_rawbatch(): n_workers must be",
      n_workers = counts[[k]],
      group = "z"
    )
    sv(
      paste0("workers_saved_", k),
      "error",
      bid_path,
      tab,
      "save_rawbatch(): n_workers must be",
      n_workers = counts[[k]],
      before = function(s) {
        s$groups_saved <- "g"
      }
    )
  }
  sv("workers_double", "ok", bid_path, tab, NULL, wrote(3L), n_workers = 1)
  saved <- function(s) {
    s$groups_saved <- "g"
    return(invisible(NULL))
  }
  skip_line <- "Skipping 'g' -- all rawbatch files already exist"
  for (p in c("bid", "overlap", "rekey", "identity")) {
    sv(
      paste0("saved_", p),
      "ok",
      paths[[p]],
      tab,
      skip_line,
      function(files, study, data, it) {
        # The roster files are written, and the group is not.
        roster <- sum(grepl("roster", names(files)))
        return(
          roster == (if (p %in% c("rekey", "identity")) 3L else 0L) &&
            length(files) == roster &&
            in_order(data)
        )
      },
      before = saved
    )
  }
  sv("saved_no_id", "ok", bid_path, no_id, skip_line, before = saved)
  # `data` is evaluated only after the early return.
  for (k in c("saved", "new", "unknown")) {
    s <- make_study(paste0("save_syn_data_stops_", k), bid_path)
    if (k == "saved") {
      saved(s)
    }
    g <- if (k == "unknown") "z" else "g"
    do_save(
      paste0("save_syn_data_stops_", k),
      if (k == "saved") "ok" else "error",
      s,
      list(),
      c(saved = skip_line, new = "boom", unknown = "not in group_names")[[k]],
      it = run(s$save_rawbatch(g, stop("boom")))
    )
    s <- make_study(paste0("save_syn_data_missing_", k), bid_path)
    if (k == "saved") {
      saved(s)
    }
    do_save(
      paste0("save_syn_data_missing_", k),
      if (k == "saved") "ok" else "error",
      s,
      list(),
      c(saved = skip_line, new = "data", unknown = "not in group_names")[[k]],
      it = run(s$save_rawbatch(g))
    )
  }
  s <- make_study("save_syn_group_missing", bid_path)
  do_save("save_syn_group_missing", "error", s, list(), "group", it = run(s$save_rawbatch()))
  sv("no_batches", "error", NULL, tab, "Items of 'old' not found in column names: [.id_]")
  sv("batches_null", "error", NULL, tab, "argument must be coercible to non-negative integer", before = function(s) {
    s$n_batches <- NULL
  })
  sv("batches_disagree", "error", bid_path, tab, "invalid 'times' value", before = function(s) {
    s$n_batches <- 2L
  })
  sv("second_group", "ok", bid_path, tab, NULL, function(files, study, data, it) {
    return(identical(study$groups_saved, c("g", "h")))
  }, before = function(s) {
    s$groups_saved <- "h"
  })
  sv("overwrite", "ok", bid_path, tab, NULL, function(files, study, data, it) {
    return(!identical(files[["00002_rawbatch_g.qs2"]]$content, "not qs2"))
  }, before = function(s) {
    writeLines("old", file.path(s$data_rawbatch_dir, "00002_rawbatch_g.qs2"))
  })
  # A roster file that exists stays as it is.
  sv("roster_exists", "ok", rekey_path, tab, NULL, function(files, study, data, it) {
    return(identical(files[["00002_rawbatch_roster.qs2"]]$content, "not qs2"))
  }, before = function(s) {
    writeLines("old", file.path(s$data_rawbatch_dir, "00002_rawbatch_roster.qs2"))
  })
  # An identity roster whose skeleton_id has another class than the ID column.
  sv("identity_other_class", "ok", identity_path, function() {
    d <- tab()
    d[["lopnr"]] <- as.numeric(d[["lopnr"]])
    return(d)
  }, NULL, function(files, study, data, it) in_order(data))
  # ---- mirai is absent -----------------------------------------------------
  real_require <- base::requireNamespace
  no_mirai <- function(package, ..., quietly = FALSE) {
    if (identical(package, "mirai")) {
      return(FALSE)
    }
    return(real_require(package, ..., quietly = quietly))
  }
  for (k in c("table", "no_id", "saved")) {
    tag <- paste0("save_syn_no_mirai_", k)
    s <- make_study(tag, bid_path)
    if (k == "saved") {
      saved(s)
    }
    a <- list(group = "g", data = if (k == "no_id") no_id() else tab(), n_workers = 2L)
    it <- with_binding(
      "requireNamespace",
      no_mirai,
      baseenv(),
      run(do.call(s$save_rawbatch, a, quote = TRUE))
    )
    do_save(
      tag,
      if (k == "saved") "ok" else "error",
      s,
      a,
      c(
        table = "save_rawbatch(n_workers > 1) requires the 'mirai' package",
        no_id = bare,
        saved = skip_line
      )[[k]],
      it = it
    )
  }
  # ---- A write that stops ---------------------------------------------------
  block <- function(s) {
    dir.create(file.path(s$data_rawbatch_dir, "00002_rawbatch_g.qs2"))
    return(invisible(NULL))
  }
  for (p in c("bid", "overlap", "rekey")) {
    for (shape in c("table", "list")) {
      sv(
        paste("blocked", p, shape, "serial", sep = "_"),
        "error",
        paths[[p]],
        if (shape == "table") tab else lst,
        "could not rename",
        function(files, study, data, it) {
          return(
            no_bid(data) &&
              "00001_rawbatch_g.qs2" %in% names(files) &&
              !"00003_rawbatch_g.qs2" %in% names(files) &&
              length(study$groups_saved) == 0L
          )
        },
        before = block
      )
      sv(
        paste("blocked", p, shape, "parallel", sep = "_"),
        "error",
        paths[[p]],
        if (shape == "table") tab else lst,
        "00002_g",
        function(files, study, data, it) {
          return(no_bid(data) && length(study$groups_saved) == 0L)
        },
        n_workers = 2L,
        before = block
      )
    }
  }
  # One batch, so the daemon that reports is always the same. The directory is
  # not writable, so the write in the daemon stops.
  tag <- "save_syn_daemon_write_stops"
  s <- make_study(tag, function(s) s$set_batches(list(1:9)))
  a <- list(group = "g", data = tab(), n_workers = 2L)
  Sys.chmod(s$data_rawbatch_dir, "0555")
  it <- run(do.call(s$save_rawbatch, a, quote = TRUE))
  Sys.chmod(s$data_rawbatch_dir, "0755")
  do_save(
    tag,
    "error",
    s,
    a,
    "id '00001_g' returned an error",
    function(files, study, data, it) no_bid(data),
    it = it
  )
  # A payload that stops, in this process. The second table has a class whose
  # subset stops.
  registerS3method("[", "cc36_stop", function(x, ...) stop("cc36 slice"))
  for (w in 1:2) {
    sv(
      paste0("payload_stops_", w),
      "error",
      overlap_path,
      function() {
        d <- data.table::copy(tab())
        data.table::setattr(d, "class", c("cc36_stop", class(d)))
        return(list(one = tab(), two = d))
      },
      "cc36 slice",
      n_workers = w
    )
  }
  # ---- The arguments of the write and of the dispatch ----------------------
  # Each payload with its attributes, before and after it crosses a process.
  for (p in names(paths)) {
    for (shape in c("table", "list")) {
      make <- if (shape == "table") tab else lst
      tag <- paste("save_syn_stream", p, shape, sep = "_")
      s <- make_study(tag, paths[[p]])
      a <- list(group = "g", data = make(), n_workers = 2L)
      seen <- NULL
      it <- with_binding(
        ".batch_stream",
        function(...) {
          x <- list(...)
          seen <<- list(
            names = names(x),
            target = clean(x$target),
            ids = x$ids,
            payloads = lapply(x$ids, function(id) table_state(x$producer(id))),
            producer_formals = names(formals(x$producer)),
            outputs = x$outputs,
            style = x$style,
            n_workers = x$n_workers,
            dev_path_is_tree = identical(x$dev_path, ns$.swereg_dev_path()),
            p_formals = names(formals(x$p)),
            p_value = x$p(message = "m")
          )
          return(invisible(NULL))
        },
        ns,
        run(do.call(s$save_rawbatch, a, quote = TRUE))
      )
      if (length(seen$payloads) != 3L || length(seen$names) < 7L) {
        reach_fail(tag, "no dispatch was recorded")
      }
      do_save(tag, "ok", s, a, NULL, function(files, study, data, it) {
        return(no_bid(data) && "g" %in% study$groups_saved)
      }, extra = seen, it = it)
      tag <- paste("save_syn_write", p, shape, sep = "_")
      s <- make_study(tag, paths[[p]])
      a <- list(group = "g", data = make(), n_workers = 1L)
      seen <- list()
      it <- with_binding(
        "qs2_write_atomic",
        function(object, path, ...) {
          seen[[length(seen) + 1L]] <<- list(
            object = table_state(object),
            path = path,
            more = list(...)
          )
          return(invisible(path))
        },
        ns,
        run(do.call(s$save_rawbatch, a, quote = TRUE))
      )
      n_roster <- if (p %in% c("rekey", "identity")) 3L else 0L
      if (length(seen) != 3L + n_roster) {
        reach_fail(tag, "the writes were not recorded")
      }
      do_save(tag, "ok", s, a, "batch 3 / 3", extra = seen, it = it)
    }
  }
  # The count from the environment variable of the stage.
  for (v in c("2", "x")) {
    tag <- paste0("save_syn_env_workers_", v)
    s <- make_study(tag, bid_path)
    a <- list(group = "g", data = tab())
    Sys.setenv(SWEREG_N_WORKERS_RAWBATCH = v)
    seen <- NULL
    it <- with_binding(
      ".batch_stream",
      function(...) {
        seen <<- list(...)$n_workers
        return(invisible(NULL))
      },
      ns,
      run(do.call(s$save_rawbatch, a, quote = TRUE))
    )
    Sys.unsetenv("SWEREG_N_WORKERS_RAWBATCH")
    if (!identical(seen, if (v == "2") 2L)) {
      reach_fail(tag, "the count did not reach the dispatch")
    }
    do_save(tag, if (v == "2") "ok" else "error", s, a, extra = seen, it = it)
  }
  # One hundred batches, which is the first progress line of the dispatch and
  # of the drain.
  sv(
    "hundred_batches",
    "ok",
    function(s) s$set_batches(as.list(1:100)),
    function() data.table::data.table(lopnr = 100:1, v = 1:100),
    c("  dispatched 100 / 100 -> g", "  completed 100 / 100 -> g"),
    wrote(100L),
    n_workers = 2L
  )
  # A rawbatch directory that is relative to the working directory.
  old_wd <- setwd(work_dir)
  for (w in 1:2) {
    tag <- paste0("save_syn_relative_dir_", w)
    s <- G$new(data_rawbatch_dir = tag, group_names = "g", batch_size = 3L)
    bid_path(s)
    s$created_at <- fixed_time
    a <- list(group = "g", data = tab(), n_workers = w)
    do_save(tag, "ok", s, a, NULL, wrote(3L))
  }
  setwd(old_wd)
  # Two calls on one study, and a load of what they wrote.
  tag <- "save_syn_two_calls"
  s <- make_study(tag, bid_path)
  run(s$save_rawbatch("h", tab(w = 1:10)))
  two <- tab()
  it <- run(s$save_rawbatch("g", two))
  do_save(
    tag,
    "ok",
    s,
    list(data = two),
    NULL,
    wrote(3L),
    extra = clean(s$load_rawbatch(1L)),
    it = it
  )

  # ---- Methods, fields and formals -------------------------------------------
  fm <- function(f) {
    return(lapply(formals(f), deparse))
  }
  items$methods <- lapply(G$public_methods[sort(names(G$public_methods))], fm)
  items$private_methods <- lapply(
    G$private_methods[sort(names(G$private_methods))],
    fm
  )
  items$public_fields <- clean(G$public_fields)
  items$private_fields <- clean(G$private_fields)
  items$active <- lapply(G$active, fm)
  items$classname <- list(G$classname, G$class, G$cloneable, G$lock_objects)
  items$observed_formals <- fm(ns$.tte_observed_var)
  items$observed_column_formals <- fm(ns$.tte_observed_column)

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
    "FIXTURES ok",
    sum(unlist(registry) == "ok"),
    "error",
    sum(unlist(registry) == "error"),
    "\n"
  )
  qs2::qs_save(list(items = items, registry = registry), out_file)
}

# ---- Three processes, then the verdict ------------------------------------
tmp <- tempfile("cc36_golden_q3_")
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
write_line <- function(kind) {
  return(sprintf(".cc36_log('%s')", kind))
}
# A listed test refuses Sys.getpid() in the body of a batch target, so the
# statement calls a function of the probe copy.
cat(
  sprintf(
    ".cc36_log <- function(kind) cat(paste0(Sys.getpid(), ' ', %s), file = %s, append = TRUE)",
    "paste0(kind, '\\n')",
    deparse(log_file)
  ),
  file = file.path(probe_root, "R", "default_n_workers.R"),
  sep = "\n",
  append = TRUE
)
record <- function(kind, fm, frame, test = "TRUE") {
  return(sprintf(
    paste(
      "if (%s) if (exists('.cc36_rec', globalenv(), inherits = FALSE))",
      "get('.cc36_rec', globalenv())('%s', %s, %s) else %s"
    ),
    test,
    kind,
    paste(deparse(fm), collapse = ""),
    frame,
    write_line(kind)
  ))
}
probe(
  "tte_observed_var.R",
  ".tte_observed_var <- function(x, context = \"observed_var\") {",
  record("observed", c("x", "context"), "environment()")
)
probe(
  "default_n_workers.R",
  ".validate_n_workers <- function(n_workers, what = \"n_workers\") {",
  record(
    "save",
    c("group", "data", "n_workers"),
    "parent.frame()",
    "identical(what, 'save_rawbatch()') && exists('self', parent.frame())"
  )
)
probe(
  "batch_adapter.R",
  ".batch_target <- function(package, symbol, version = NULL) {",
  ".cc36_log(paste('target', symbol))"
)
probe(
  "pipeline_batch_workers.R",
  ".rawbatch_write_worker <- function(slice, n_threads) {",
  write_line(".rawbatch_write_worker")
)
probe(
  "pipeline_batch_workers.R",
  ".process_one_batch_snapshot <- function(",
  write_line(".process_one_batch_snapshot")
)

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
rec_r <- script("recorder", recorder, "recorder(a[1], a[2], a[3])")
drv_r <- script("driver", driver, "driver(a[1], a[2], a[3], a[4])")
rscript <- file.path(R.home("bin"), "Rscript")
rec_file <- file.path(tmp, "recorded.rds")
# The work directory that each driver empties first.
work_dir <- file.path(tmp, "work")
st <- system2(
  rscript,
  c(
    shQuote(rec_r),
    shQuote(probe_root),
    shQuote(rec_file),
    shQuote(log_file)
  )
)
if (st != 0L || !file.exists(rec_file)) {
  cat("RECORDER_FAILED\n")
  quit(status = 1L)
}
out <- c(base = file.path(tmp, "base.qs2"), now = file.path(tmp, "now.qs2"))
roots <- c(base = base_root, now = current)
for (k in names(out)) {
  st <- system2(
    rscript,
    c(
      shQuote(drv_r),
      shQuote(roots[[k]]),
      shQuote(rec_file),
      shQuote(out[[k]]),
      shQuote(work_dir)
    )
  )
  if (st != 0L || !file.exists(out[[k]])) {
    cat("DRIVER_FAILED", k, "\n")
    quit(status = 1L)
  }
}
b <- qs2::qs_read(out[["base"]])
n <- qs2::qs_read(out[["now"]])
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
kinds <- c("observed_rec", "observed_syn", "save_rec", "save_syn")
pre <- sub(
  paste0("^(", paste(kinds, collapse = "|"), ")_.*$"),
  "\\1",
  all_names
)
pre[!pre %in% kinds] <- "class"
cat("ITEMS", paste(names(table(pre)), table(pre), collapse = " "), "\n")
cat("GOLDEN_SAME", length(all_names), "\n")
