# Usage: Rscript dev/cc36_golden_q4.R [<current tree>]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 4 of swereg #36 plan 2 splits the .compute_summary() method of
# RegistryStudy, .tte_horizon_withhold() and .plan_export_tables() into helpers.
# This script compares the outputs of baseline commit 62f2ba89 with the outputs
# of the current tree. Each tree runs the same driver in Rscript processes.
#
# The recorded inputs. A recorder process runs the 17 test files of the phase
# list on a probe copy of the baseline tree, which holds the baseline tests.
# The probe copy adds one statement at the start of each target, of every batch
# target that the test files name and of .batch_target(). The probe saves the
# arguments of every call of a target at its start, and records whether the call
# returned or stopped. For .compute_summary() it also saves the non-function
# fields of the study and the files of its directories. For
# .plan_export_tables() it saves the non-function fields of the plan and the
# files of the output directories. An input that the probe cannot record stops
# the script. A failed, errored or skipped test stops the script. The total of
# passed expectations MUST be 2444, the count of the same files on a clean copy
# of the baseline. Both drivers replay the same saved inputs, one entry per
# call. A replay MUST have the outcome that the call had in the tests. The probe
# records the test files that call each target in the line CALLS_PER_FILE.
#
# Worker processes. A process that is not the recorder appends a line to a log
# at each call of a target or of a batch target. The script stops if a target
# ran there. It also stops if the test files name another batch target than the
# ones the probe knows. It stops too if one of those left no line in the log,
# because then the probe did not reach the workers. The measured result is in the lines BATCH_TARGETS and WORKER_CALLS: no worker
# calls a target.
#
# The synthetic inputs. At least one fixture per branch of each target. Each
# fixture is registered with the outcome it MUST have, "ok" or "error". An "ok"
# fixture checks the value, the files or the cells of its branch. An "error"
# fixture names its message. The driver asserts them in both trees. The plans of
# the synthetic export fixtures come from .xp_plan() of helper-export_parity.R.
# The recorder builds them once, because s1_run_id holds the clock and the
# process id. Some export fixtures replace a collaborator of the target, and the
# fixture names it.
#
# The recorded content.
#   - Every call: its value and its visibility, every printed line, and the
#     class and text of every condition.
#   - .compute_summary(): every file in the directories of the study, with
#     its bytes and the content of summary.qs2, and the non-function fields of
#     the study.
#   - .tte_horizon_withhold(): the value, with every attribute, and the input
#     list after the call.
#   - .plan_export_tables(): every file under the directory of the call. A
#     workbook is recorded as the name and the content of every part of its zip
#     archive. The parts hold every cell, style, merge, width and sheet name.
#     results.qs2 is recorded by content. A PNG and any other file is recorded by
#     size and md5. A PDF is recorded as below. The non-function fields of the
#     plan after the call.
#   - The names and formals of every RegistryStudy method, the fields of the
#     generator, and the formals of the two plain targets.
#
# A PDF is recorded by the size and md5 of the bytes outside the masked ranges,
# and by every stream except the cross-reference stream, decompressed. The
# masked ranges are those of dev/cc36_golden_p6.R. The clock or a byte offset
# sets each of their values:
#   - the date values;
#   - the compressed data of a stream that holds a date, and its /Length;
#   - the cross-reference stream or table;
#   - the digits after "startxref".
# The raw byte size is exempt.
#
# Both drivers use the same work directory and replace Sys.time() with a fixed
# value, so no path and no timestamp is masked. That fixes `built_at`, the name
# of the summary TSV file and the "Exported at" cell. A temporary file name can
# appear in an error text. It becomes <tmp>. The driver drops the
# .internal.selfref pointer of a data.table, as rule 4 of the contract requires,
# and records a function as its text. An environment becomes the content of its
# non-function bindings.
#
# Both drivers run with the JIT compiler off, so that the class of a
# missing-argument error does not depend on the size of a function. Each driver
# runs the export fixtures in 6 processes, and every other fixture in the first.
#
# The verdict is FIXTURE_COVERAGE_OK <n fixtures>, then GOLDEN_SAME <n items>
# and exit 0. A fixture that misses its outcome prints REACH_FAIL and exits 1.
# A differing item prints its name and exits 1.

args <- commandArgs(TRUE)
repo <- normalizePath(getwd())
current <- normalizePath(if (length(args) >= 1L) args[1] else repo)

# ---- The recorder: the inputs of the phase test files ---------------------
recorder <- function(pkg_root, out_file, log_file, rec_dir, batch_targets) {
  test_root <- file.path(pkg_root, "tests", "testthat")
  batch_targets <- strsplit(batch_targets, ",", fixed = TRUE)[[1L]]
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  setwd(pkg_root)
  dir.create(rec_dir)
  root <- normalizePath(tempdir())
  rec <- new.env()
  rec$calls <- list()
  rec$ok <- logical()
  rec$skipped <- character()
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
  fields_of <- function(self) {
    nm <- sort(ls(self, all.names = TRUE))
    nm <- nm[!vapply(nm, function(n) bindingIsActive(n, self), TRUE)]
    nm <- setdiff(nm, ".__enclos_env__")
    nm <- nm[!vapply(nm, function(n) is.function(get(n, envir = self)), TRUE)]
    return(stats::setNames(lapply(nm, function(n) get(n, envir = self)), nm))
  }
  # The path below the temporary directory of the recorder.
  below <- function(p) {
    if (is.null(p)) {
      return(NULL)
    }
    q <- file.path(normalizePath(dirname(p)), basename(p))
    if (!startsWith(q, paste0(root, "/"))) {
      stop("a path outside the temporary directory: ", p)
    }
    return(substring(q, nchar(root) + 2L))
  }
  # The content of a directory, saved once per call under `rec_dir`.
  keep_dir <- function(id, k, d) {
    if (is.null(d) || !dir.exists(d)) {
      return(NULL)
    }
    to <- file.path(rec_dir, sprintf("%04d_%d", id, k))
    dir.create(to)
    f <- list.files(d, full.names = TRUE, all.files = TRUE, no.. = TRUE)
    stopifnot(all(file.copy(f, to, recursive = TRUE)))
    return(list(at = below(d), from = to))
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
          if (identical(kind, "summary")) {
            self <- get("self", envir = env)
            f <- fields_of(self)
            x$dirs <- c(
              rawbatch = self$data_rawbatch_dir,
              skeleton = self$data_skeleton_dir,
              meta = self$data_meta_dir,
              summaries = self$data_summaries_dir
            )
            x$files <- lapply(x$dirs, dir_content)
            x$fields <- f[!grepl("_cp$", names(f))]
          }
          if (identical(kind, "export")) {
            f <- fields_of(a$plan)
            x$args$plan <- NULL
            x$fields <- f
            path <- a$path
            if (is.null(path)) {
              stop("a call with no path")
            }
            x$path <- below(path)
            out <- a$output_dir
            x$arg_output <- if (is.null(out)) NULL else below(out)
            x$plan_output <- if (is.null(f$output_dir)) {
              NULL
            } else {
              below(f$output_dir)
            }
            dirs <- unique(c(dirname(path), out, f$output_dir))
            x$dirs <- lapply(seq_along(dirs), function(k) {
              return(keep_dir(id, k, dirs[k]))
            })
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
      "compute_summary",
      "compute_summary_randvars",
      "code-entry-counts-post-randvars",
      "skeleton-meta-files",
      "horizon-rule-s3",
      "horizon-exempt",
      "horizon-subgroup-level",
      "follow-up-ceiling-year",
      "s3-na-report",
      "export_tables_accessor_parity",
      "table1_smd_numeric",
      "target_trial_sheet",
      "export_results_object",
      "export_tables_no_forest",
      "workbook-parity",
      "s4_export_script",
      "export-rerun-s3-message"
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
      "CALLS_PER_FILE",
      f,
      "summary",
      sum(kinds == "summary"),
      "withhold",
      sum(kinds == "withhold"),
      "export",
      sum(kinds == "export"),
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
  if (total[["passed"]] != 2444L) {
    cat("RECORDER_TESTS_TOTAL_WRONG", total[["passed"]], "expected 2444\n")
    quit(status = 1L)
  }
  # The batch targets that the test files dispatch, then the calls in other
  # processes.
  log <- if (file.exists(log_file)) readLines(log_file) else character()
  used <- grep("^[0-9]+ target ", log, value = TRUE)
  used <- sort(unique(sub("^[0-9]+ target ", "", used)))
  cat("BATCH_TARGETS", used, "\n")
  if (!identical(used, sort(batch_targets))) {
    cat("BATCH_TARGETS_NOT_PROBED\n")
    quit(status = 1L)
  }
  log <- log[sub(" .*$", "", log) != as.character(Sys.getpid())]
  kind <- sub("^[0-9]+ ", "", log)
  kinds <- c("summary", "withhold", "export", batch_targets)
  n <- vapply(kinds, function(k) sum(kind == k), 1L)
  cat("WORKER_CALLS", paste(kinds, n), "\n")
  if (any(n[1:3] > 0L)) {
    cat("WORKER_CALLED_A_TARGET\n")
    quit(status = 1L)
  }
  if (any(n[-(1:3)] == 0L)) {
    cat("WORKER_PROBE_NOT_REACHED\n")
    quit(status = 1L)
  }
  if (length(rec$skipped)) {
    cat("RECORD_SKIPPED", unique(rec$skipped), sep = "\n  ")
    quit(status = 1L)
  }
  # The plans of the synthetic fixtures, built once.
  for (h in sort(list.files(test_root, "^helper-.*\\.R$", full.names = TRUE))) {
    sys.source(h, envir = globalenv())
  }
  xp <- get(".xp_plan", globalenv())
  plans <- list(
    new = fields_of(xp("new")),
    nosub = fields_of(xp("new", subgroups = FALSE)),
    fill = fields_of(xp("new", fill_summary = TRUE)),
    untrunc = fields_of(xp("new", itt_untrunc = TRUE)),
    legacy = fields_of(xp("legacy"))
  )
  # One entry per call. No duplicate is removed.
  out <- Map(function(r, ok) list(call = r, ok = ok), rec$calls, rec$ok)
  cat("RECORDED_CALLS", length(out), "\n")
  saveRDS(list(calls = out, plans = serialize(plans, NULL)), out_file)
}

# ---- The driver ------------------------------------------------------------
driver <- function(pkg_root, rec_file, out_file, work_dir, shard, n_shards) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  ns <- asNamespace("swereg")
  G <- ns$RegistryStudy
  data.table::setDTthreads(2L)
  # The class of a missing-argument error depends on whether the JIT compiled
  # the function. The JIT compiles a function after some calls, by its size.
  compiler::enableJIT(0L)
  shard <- as.integer(shard)
  n_shards <- as.integer(n_shards)
  work_dir <- file.path(work_dir, shard)
  unlink(work_dir, recursive = TRUE)
  dir.create(work_dir, recursive = TRUE)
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
  # The fixed clock.
  fixed_time <- .POSIXct(1767323045)
  unlockBinding("Sys.time", baseenv())
  assign("Sys.time", function() fixed_time, envir = baseenv())
  lockBinding("Sys.time", baseenv())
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
    for (m in must_not) {
      if (any(grepl(m, text, fixed = TRUE))) {
        reach_fail(tag, paste("a line with:", m))
      }
    }
    produced <<- c(produced, tag)
    return(invisible(NULL))
  }


  # TRUE when this process runs the fixture. `share` is TRUE for the export
  # fixtures, which the processes divide.
  n_export <- 0L
  mine <- function(share) {
    if (!share) {
      return(shard == 0L)
    }
    n_export <<- n_export + 1L
    return(n_export %% n_shards == shard)
  }
  # unserialize() does not keep the allocated column slots.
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
  new_dir <- function(tag) {
    d <- file.path(work_dir, tag)
    dir.create(d)
    return(d)
  }
  rec <- readRDS(rec_file)
  plans <- unserialize(rec$plans)
  rec <- rec$calls

  # ---- .compute_summary() --------------------------------------------------
  summary_state <- function(d) {
    f <- sort(
      list.files(d, recursive = TRUE, all.files = TRUE, include.dirs = TRUE),
      method = "radix"
    )
    out <- lapply(f, function(x) {
      p <- file.path(d, x)
      if (dir.exists(p)) {
        return("directory")
      }
      bytes <- readBin(p, "raw", file.size(p))
      if (identical(basename(x), "summary.qs2")) {
        return(list(content = clean(qs2::qs_read(p)), bytes = bytes))
      }
      return(list(bytes = bytes))
    })
    names(out) <- f
    return(out)
  }
  private_call <- function(study, a) {
    f <- study$.__enclos_env__$private$.compute_summary
    return(run(do.call(f, a, quote = TRUE)))
  }
  do_summary <- function(tag, expect, study, d, a, must = NULL, check = NULL) {
    it <- private_call(study, a)
    files <- summary_state(d)
    put(
      tag,
      expect,
      it,
      list(
        value = clean(it$value),
        files = files,
        fields = clean(study),
        private = clean(study$.__enclos_env__$private)
      ),
      must
    )
    if (!is.null(check) && !isTRUE(check(it$value, files, it))) {
      reach_fail(tag, "the value or the files do not show the branch")
    }
    return(invisible(it))
  }

  # ---- .tte_horizon_withhold() ---------------------------------------------
  do_withhold <- function(
    tag,
    expect,
    a,
    must = NULL,
    check = NULL,
    it = run(do.call(ns$.tte_horizon_withhold, a, quote = TRUE))
  ) {
    force(it)
    put(
      tag,
      expect,
      it,
      list(value = clean(it$value), input = clean(a)),
      must
    )
    if (!is.null(check) && !isTRUE(check(it$value, a$res))) {
      reach_fail(tag, "the value does not show the branch")
    }
    return(invisible(NULL))
  }

  # ---- .plan_export_tables() -----------------------------------------------
  # ---- PDF records ---------------------------------------------------------
  # Overwrite the value of every /CreationDate and /ModDate with "0"
  # characters of the same byte length. Returns the bytes and the count.
  mask_dates <- function(x) {
    hits <- 0L
    for (key in c("/CreationDate (", "/ModDate (")) {
      for (p in grepRaw(key, x, fixed = TRUE, all = TRUE)) {
        from <- p + nchar(key)
        close <- match(as.raw(0x29L), x[from:length(x)])
        if (is.na(close) || close < 2L) {
          next
        }
        x[from:(from + close - 2L)] <- charToRaw("0")
        hits <- hits + 1L
      }
    }
    return(list(bytes = x, hits = hits))
  }
  # The digits that start at byte `from`, after any white space.
  digit_run <- function(b, from) {
    ws <- as.raw(c(9L, 10L, 13L, 32L))
    while (from <= length(b) && b[from] %in% ws) {
      from <- from + 1L
    }
    to <- from
    while (to <= length(b) && b[to] >= as.raw(48L) && b[to] <= as.raw(57L)) {
      to <- to + 1L
    }
    return(if (to > from) from:(to - 1L) else integer(0))
  }
  # One PDF as content. The bytes that cairo makes from the clock or from
  # byte offsets are masked; see the header for every masked range.
  pdf_record <- function(path) {
    b <- readBin(path, "raw", file.size(path))
    raw_size <- length(b)
    md <- mask_dates(b)
    b <- md$bytes
    masked <- rep("date (same length)", md$hits)
    keep <- rep(TRUE, length(b))
    starts <- grepRaw("stream\r?\n", b, fixed = FALSE, all = TRUE)
    ends <- grepRaw("endstream", b, fixed = TRUE, all = TRUE)
    streams <- list()
    for (st in starts) {
      if (st > 3L && identical(rawToChar(b[(st - 3L):(st - 1L)]), "end")) {
        next
      }
      dict_from <- max(c(1L, grepRaw(" obj", b[seq_len(st)], fixed = TRUE, all = TRUE)))
      dict_raw <- b[dict_from:(st - 1L)]
      dict <- rawToChar(dict_raw[dict_raw != as.raw(0L)])
      from <- st + if (b[st + 6L] == as.raw(13L)) 8L else 7L
      to <- min(ends[ends > st]) - 1L
      data <- b[from:to]
      dec <- tryCatch(
        memDecompress(data, type = "gzip"),
        error = function(e) NULL
      )
      is_xref <- grepl("/XRef", dict, fixed = TRUE)
      dated <- 0L
      if (!is.null(dec)) {
        dm <- mask_dates(dec)
        dec <- dm$bytes
        dated <- dm$hits
      }
      if (is_xref || dated > 0L) {
        # The compressed bytes, and the value of /Length.
        keep[from:to] <- FALSE
        masked <- c(
          masked,
          if (is_xref) "xref stream data" else "dated stream data"
        )
        lm <- regmatches(dict, regexec("/Length ([0-9]+)( 0 R)?", dict))[[1L]]
        if (length(lm) && nzchar(lm[3L])) {
          p <- grepRaw(paste0("\n", lm[2L], " 0 obj"), b, fixed = TRUE)[1L]
          run <- digit_run(b, p + nchar(lm[2L]) + 7L)
        } else if (length(lm)) {
          p <- grepRaw("/Length", dict_raw, fixed = TRUE)
          run <- digit_run(b, dict_from + p - 1L + 7L)
        } else {
          run <- integer(0)
        }
        keep[run] <- FALSE
        masked <- c(masked, if (length(run)) "stream length value")
      }
      if (!is_xref) {
        x <- if (is.null(dec)) data else dec
        streams[[length(streams) + 1L]] <- list(
          decompressed = !is.null(dec),
          dates_masked = dated,
          size = length(x),
          md5 = digest::digest(x, algo = "md5", serialize = FALSE)
        )
      }
    }
    # A classic cross-reference table: byte offsets as text.
    xt <- grepRaw("\nxref\r?\n", b, fixed = FALSE, all = TRUE)
    tr <- grepRaw("trailer", b, fixed = TRUE, all = TRUE)
    for (p in xt) {
      e <- min(c(tr[tr > p], length(b) + 1L)) - 1L
      keep[p:e] <- FALSE
      masked <- c(masked, "xref table")
    }
    sx <- grepRaw("startxref", b, fixed = TRUE, all = TRUE)
    if (length(sx)) {
      run <- digit_run(b, max(sx) + 9L)
      keep[run] <- FALSE
      masked <- c(masked, if (length(run)) "startxref offset")
    }
    kept <- b[keep]
    return(list(
      raw_size = raw_size,
      size = length(kept),
      md5 = digest::digest(kept, algo = "md5", serialize = FALSE),
      masked = masked,
      n_streams = length(streams),
      streams = streams
    ))
  }
  # The parts of a workbook, by name. An XML part is text.
  xlsx_parts <- function(path) {
    to <- tempfile("xlsx")
    dir.create(to)
    on.exit(unlink(to, recursive = TRUE))
    utils::unzip(path, exdir = to)
    f <- sort(list.files(to, recursive = TRUE, all.files = TRUE), method = "radix")
    out <- lapply(f, function(x) {
      p <- file.path(to, x)
      bytes <- readBin(p, "raw", file.size(p))
      if (grepl("[.](xml|rels|vml)$", x)) {
        return(rawToChar(bytes))
      }
      return(list(
        size = length(bytes),
        md5 = digest::digest(bytes, algo = "md5", serialize = FALSE)
      ))
    })
    names(out) <- f
    return(out)
  }
  # Every file under the directory of a call.
  export_state <- function(d) {
    f <- sort(
      list.files(d, recursive = TRUE, all.files = TRUE, include.dirs = TRUE),
      method = "radix"
    )
    out <- lapply(f, function(x) {
      p <- file.path(d, x)
      if (dir.exists(p)) {
        return("directory")
      }
      if (endsWith(x, ".xlsx")) {
        return(xlsx_parts(p))
      }
      if (identical(basename(x), "results.qs2")) {
        return(clean(qs2::qs_read(p)))
      }
      if (endsWith(x, ".pdf")) {
        r <- pdf_record(p)
        content <- vapply(
          r$streams,
          function(s) isTRUE(s$decompressed) && s$size > 0L,
          TRUE
        )
        if (!any(content)) {
          reach_fail(x, "no PDF content stream")
        }
        r$raw_size <- NULL
        return(r)
      }
      return(list(
        size = file.size(p),
        md5 = unname(tools::md5sum(p))
      ))
    })
    names(out) <- f
    return(out)
  }
  # The sheet names of the workbook at `x`, in order, and all its cell texts.
  sheets_of <- function(files, x) {
    m <- regmatches(
      files[[x]][["xl/workbook.xml"]],
      gregexpr("<sheet name=\"[^\"]*\"", files[[x]][["xl/workbook.xml"]])
    )[[1L]]
    return(sub("\"$", "", sub("^<sheet name=\"", "", m)))
  }
  has_text <- function(files, x, text) {
    return(any(vapply(
      files[[x]][grepl("sharedStrings|worksheets/sheet", names(files[[x]]))],
      function(p) is.character(p) && grepl(text, p, fixed = TRUE),
      TRUE
    )))
  }
  # A plan that holds the fields `f`.
  plan_of <- function(f) {
    f <- realloc(f)
    p <- ns$TTEPlan$new(
      project_prefix = "q4",
      skeleton_files = "skel.qs2",
      global_max_isoyearweek = "2020-52"
    )
    for (nm in names(f)) {
      assign(nm, f[[nm]], envir = p)
    }
    return(p)
  }
  do_export <- function(
    tag,
    expect,
    plan,
    d,
    a,
    must = NULL,
    check = NULL,
    must_not = NULL,
    run_with = function(expr) force(expr),
    extra = function() NULL
  ) {
    set.seed(1L)
    it <- run(run_with(do.call(
      ns$.plan_export_tables,
      c(list(plan = plan), a),
      quote = TRUE
    )))
    files <- export_state(d)
    put(
      tag,
      expect,
      it,
      list(
        value = clean(it$value),
        files = files,
        fields = clean(plan),
        private = clean(plan$.__enclos_env__$private),
        extra = extra()
      ),
      must,
      must_not
    )
    if (!is.null(check) && !isTRUE(check(files, plan, it))) {
      reach_fail(tag, "the files or the plan do not show the branch")
    }
    return(invisible(it))
  }

  # ---- The recorded calls --------------------------------------------------
  for (k in seq_along(rec)) {
    r <- unserialize(rec[[k]]$call)
    expect <- if (rec[[k]]$ok) "ok" else "error"
    tag <- sprintf("%s_rec_%04d", r$kind, k)
    if (!mine(identical(r$kind, "export"))) {
      next
    }
    if (identical(r$kind, "withhold")) {
      do_withhold(tag, expect, realloc(r$args))
      next
    }
    d <- new_dir(tag)
    if (identical(r$kind, "summary")) {
      # The directories that were one directory are one directory here too.
      to <- file.path(d, paste0("dir", match(r$dirs, r$dirs)))
      names(to) <- names(r$dirs)
      for (i in seq_along(to)) {
        dir.create(to[[i]], showWarnings = FALSE)
        for (nm in names(r$files[[i]])) {
          p <- file.path(to[[i]], nm)
          if (is.null(r$files[[i]][[nm]])) {
            dir.create(p, recursive = TRUE, showWarnings = FALSE)
          } else {
            dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
            writeBin(r$files[[i]][[nm]], p)
          }
        }
      }
      study <- G$new(
        data_rawbatch_dir = to[["rawbatch"]],
        data_skeleton_dir = to[["skeleton"]],
        data_meta_dir = to[["meta"]],
        data_summaries_dir = if ("summaries" %in% names(to)) to[["summaries"]],
        group_names = r$fields$group_names
      )
      for (nm in names(r$fields)) {
        study[[nm]] <- r$fields[[nm]]
      }
      do_summary(tag, expect, study, d, r$args)
      next
    }
    for (x in r$dirs) {
      if (!is.null(x)) {
        to <- file.path(d, x$at)
        dir.create(to, recursive = TRUE, showWarnings = FALSE)
        f <- list.files(x$from, full.names = TRUE, all.files = TRUE, no.. = TRUE)
        stopifnot(all(file.copy(f, to, recursive = TRUE)))
      }
    }
    a <- r$args
    a$path <- file.path(d, r$path)
    if (!is.null(r$arg_output)) {
      a$output_dir <- file.path(d, r$arg_output)
    }
    plan <- plan_of(r$fields)
    if (!is.null(r$plan_output)) {
      plan$output_dir <- file.path(d, r$plan_output)
    }
    do_export(tag, expect, plan, d, a)
  }

  # ---- The synthetic inputs of .compute_summary() --------------------------
  # The sidecar of one batch. `...` replaces or adds fields.
  meta <- function(...) {
    m <- list(
      n_persons = 10L,
      n_rows_weekly = 40L,
      n_rows_annual = 12L,
      weekly_min_isoyearweek = "2020-03",
      weekly_max_isoyearweek = "2020-40",
      annual_min_isoyear = 2018L,
      annual_max_isoyear = 2021L,
      applied_registry = list(
        fpA = list(
          label = "stored",
          counts = list(
            ov_a = list(
              n_persons_with = 3L,
              n_person_weeks_with = 5L,
              n_person_years_with = 4L
            ),
            `sv_x=1` = list(n_persons_with = 2)
          )
        )
      )
    )
    over <- list(...)
    for (nm in names(over)) {
      m[nm] <- list(over[[nm]])
    }
    return(m)
  }
  fr <- function(k) {
    return(data.table::data.table(
      step = c("age", "region"),
      persons_removed = c(7L, 3L) * k,
      person_weeks_removed = c(28L, 12L) * k
    ))
  }
  # One call on a new study. `metas` holds one sidecar per batch, and NULL
  # leaves the sidecar out.
  sm <- function(
    tag,
    expect,
    metas,
    must = NULL,
    check = NULL,
    n_batches = length(metas),
    registry = list(),
    summaries = FALSE,
    a = list(),
    before = NULL
  ) {
    tag <- paste0("summary_syn_", tag)
    if (!mine(FALSE)) {
      return(invisible(NULL))
    }
    d <- new_dir(tag)
    dirs <- file.path(d, c("raw", "skel", "meta", "sum"))
    for (x in dirs) {
      dir.create(x)
    }
    s <- G$new(
      data_rawbatch_dir = dirs[1L],
      data_skeleton_dir = dirs[2L],
      data_meta_dir = dirs[3L],
      data_summaries_dir = if (summaries) dirs[4L],
      group_names = "g",
      batch_size = 3L
    )
    s$n_batches <- n_batches
    s$code_registry <- registry
    for (i in seq_along(metas)) {
      if (!is.null(metas[[i]])) {
        qs2::qs_save(metas[[i]], file.path(dirs[2L], sprintf("meta_%05d.qs2", i)))
      }
    }
    if (!is.null(before)) {
      before(s, dirs)
    }
    return(do_summary(tag, expect, s, d, a, must, check))
  }
  partial <- "TSV skipped: partial run"
  not_set <- "TSV skipped: data_summaries_dir not configured on RegistryStudy."
  tsv <- "Summary TSV written (audit-track):"
  is_na_periods <- function(v) {
    rw <- v$registry_wide
    return(
      identical(rw$weekly_period_min, NA_character_) &&
        identical(rw$weekly_period_max, NA_character_) &&
        identical(rw$annual_period_min, NA_integer_) &&
        identical(rw$annual_period_max, NA_integer_)
    )
  }
  for (nb in list(null = NULL, zero = 0L, double = 0)) {
    id <- if (is.null(nb)) "null" else class(nb)
    sm(
      paste0("no_batches_no_meta_", id),
      "ok",
      list(),
      "TSV skipped: partial run (0 / 0 batches present).",
      function(v, f, it) {
        return(!v$meta$is_complete && nrow(v$columns) == 0L && is_na_periods(v))
      },
      n_batches = nb
    )
    sm(
      paste0("no_batches_two_meta_", id),
      "ok",
      list(meta(), meta()),
      not_set,
      function(v, f, it) {
        return(
          v$meta$is_complete &&
            identical(v$meta$n_batches_expected, 2L) &&
            identical(v$registry_wide$n_persons_total, 20L)
        )
      },
      n_batches = nb
    )
  }
  sm(
    "partial",
    "ok",
    list(meta(), NULL, meta()),
    "TSV skipped: partial run (2 / 3 batches present).",
    function(v, f, it) !v$meta$is_complete && !v$meta$tsv_written,
    summaries = TRUE
  )
  sm("complete_not_set", "ok", list(meta()), not_set, function(v, f, it) {
    return(v$meta$is_complete && !v$meta$tsv_written)
  })
  sm(
    "complete_tsv",
    "ok",
    list(meta(), meta()),
    tsv,
    function(v, f, it) {
      name <- paste0("sum/summary_2026-01-02T03-04Z_NA_swereg-", v$meta$swereg_version, ".tsv")
      return(v$meta$tsv_written && name %in% names(f))
    },
    summaries = TRUE
  )
  for (k in c(0L, 5L, 100L)) {
    sm(
      paste0("suppress_", k),
      "ok",
      list(meta()),
      tsv,
      function(v, f, it) v$meta$tsv_written,
      summaries = TRUE,
      a = list(suppress_below = k)
    )
  }
  for (w in list(FALSE, NA, "x", NULL)) {
    id <- if (is.null(w)) "null" else as.character(w)
    sm(
      paste0("no_tsv_", id),
      "ok",
      list(meta()),
      "Summary (qs2) written:",
      function(v, f, it) {
        return(!v$meta$tsv_written && !any(grepl("TSV", it$printed)))
      },
      summaries = TRUE,
      a = list(write_tsv = w)
    )
    sm(
      paste0("no_status_", id),
      "ok",
      list(meta()),
      tsv,
      function(v, f, it) !"meta/status.txt" %in% names(f),
      summaries = TRUE,
      a = list(write_status_txt = w)
    )
  }
  sha_now <- NULL
  sm(
    "sha",
    "ok",
    list(meta()),
    tsv,
    function(v, f, it) {
      return(any(grepl(paste0("Z_", sha_now, "_swereg-"), names(f), fixed = TRUE)))
    },
    summaries = TRUE,
    before = function(s, dirs) {
      # A directory inside a git repository, with a fixed commit.
      env <- c(
        "GIT_AUTHOR_DATE='2026-01-01T00:00:00Z'",
        "GIT_COMMITTER_DATE='2026-01-01T00:00:00Z'"
      )
      git <- function(x) {
        st <- system2("env", c(env, "git", "-C", shQuote(dirs[4L]), x))
        stopifnot(st == 0L)
        return(invisible(NULL))
      }
      git(c("init", "-q"))
      git(c(
        "-c user.name=a -c user.email=a@example.org -c commit.gpgsign=false",
        "commit -q --allow-empty -m x"
      ))
      sha <- system2(
        "git",
        c("-C", shQuote(dirs[4L]), "rev-parse", "--short", "HEAD"),
        stdout = TRUE
      )
      sha_now <<- sha
      return(invisible(NULL))
    }
  )
  # A sidecar that lacks a field, or holds NA in it.
  for (nm in c(
    "n_persons",
    "n_rows_weekly",
    "n_rows_annual",
    "weekly_min_isoyearweek",
    "weekly_max_isoyearweek",
    "annual_min_isoyear",
    "annual_max_isoyear",
    "applied_registry"
  )) {
    for (v in c("null", "na")) {
      if (v == "na" && nm == "applied_registry") {
        next
      }
      over <- stats::setNames(list(if (v == "na") NA), nm)
      sm(
        paste0("field_", nm, "_", v),
        "ok",
        list(do.call(meta, over), meta(n_persons = 4L)),
        NULL,
        function(v, f, it) identical(v$meta$n_batches_present, 2L)
      )
    }
  }
  sm(
    "bare_sidecars",
    "ok",
    list(list(), list()),
    not_set,
    function(v, f, it) {
      return(is_na_periods(v) && identical(v$registry_wide$n_persons_total, 0L))
    }
  )
  # The bounds come from the earliest and the latest sidecar.
  sm(
    "bounds",
    "ok",
    list(
      meta(weekly_min_isoyearweek = "2019-10", annual_max_isoyear = 2030L),
      meta(weekly_max_isoyearweek = "2022-01", annual_min_isoyear = 2001L)
    ),
    not_set,
    function(v, f, it) {
      rw <- v$registry_wide
      return(
        identical(rw$weekly_period_min, "2019-10") &&
          identical(rw$weekly_period_max, "2022-01") &&
          identical(rw$annual_period_min, 2001L) &&
          identical(rw$annual_period_max, 2030L)
      )
    }
  )
  # The entries of the registry.
  one_col <- function(n) {
    return(list(ov_a = list(
      n_persons_with = n,
      n_person_weeks_with = n,
      n_person_years_with = n
    )))
  }
  sm(
    "sum_of_batches",
    "ok",
    list(meta(), meta()),
    not_set,
    function(v, f, it) {
      return(identical(
        v$columns$n_persons_with[v$columns$column_name == "ov_a"],
        6L
      ))
    }
  )
  sm(
    "missing_counts",
    "ok",
    list(
      meta(),
      meta(applied_registry = list(fpA = list(label = "x"), fpB = list())),
      meta(applied_registry = list(fpC = list(counts = list())))
    ),
    not_set,
    function(v, f, it) identical(v$meta$missing_counts_batches, 2L)
  )
  sm(
    "no_label",
    "ok",
    list(meta(applied_registry = list(fpA = list(counts = one_col(1L))))),
    not_set,
    function(v, f, it) identical(v$columns$entry_label, NA_character_)
  )
  sm(
    "two_entries_one_column",
    "ok",
    list(meta(applied_registry = list(
      fpA = list(label = "first", counts = one_col(1L)),
      fpB = list(label = "second", counts = one_col(2L))
    ))),
    not_set,
    function(v, f, it) {
      return(
        identical(v$columns$entry_label, "second") &&
          identical(v$columns$entry_fingerprint, "fpB") &&
          identical(v$columns$n_person_years_with, 3L)
      )
    }
  )
  sm(
    "empty_counts_fields",
    "ok",
    list(meta(applied_registry = list(
      fpA = list(label = "l", counts = list(ov_a = list(), ov_b = NULL))
    ))),
    not_set,
    function(v, f, it) all(v$columns$n_persons_with == 0L)
  )
  # The live label of the registry.
  live <- local({
    s <- G$new(data_rawbatch_dir = new_dir("summary_syn_registry"), group_names = "g")
    s$register_codes(
      codes = list(ov_a = "A1"),
      fn = swereg::add_diagnoses,
      groups = list(g = "g"),
      label = "live label"
    )
    s$code_registry
  })
  fp <- ns$.code_registry_fingerprints(live)[[1L]]
  live_meta <- meta(
    applied_registry = stats::setNames(
      list(list(label = "stored", counts = one_col(1L))),
      fp
    )
  )
  sm(
    "live_label",
    "ok",
    list(live_meta),
    not_set,
    function(v, f, it) identical(v$columns$entry_label, "live label"),
    registry = live
  )
  sm(
    "live_label_other_entry",
    "ok",
    list(meta(applied_registry = list(
      other = list(label = "stored", counts = one_col(1L))
    ))),
    not_set,
    function(v, f, it) identical(v$columns$entry_label, "stored"),
    registry = live
  )
  no_label <- live
  no_label[[1L]]["label"] <- list(NULL)
  sm(
    "live_label_null",
    "ok",
    list(live_meta),
    not_set,
    function(v, f, it) identical(v$columns$entry_label, "stored"),
    registry = no_label
  )
  sm(
    "registry_null",
    "ok",
    list(live_meta),
    not_set,
    function(v, f, it) identical(v$columns$entry_label, "stored"),
    registry = NULL
  )
  # Phase-3 columns.
  sm(
    "randvars",
    "ok",
    list(
      meta(randvars_counts = list(
        list(
          entry_label = "rv",
          entry_fingerprint = "fpR",
          counts = c(one_col(4L), list(`rd_x=a` = list(n_persons_with = 2L)))
        ),
        list(entry_label = "none", entry_fingerprint = "fpN", counts = NULL)
      )),
      meta()
    ),
    not_set,
    function(v, f, it) {
      return(
        "rd_x=a" %in% v$columns$column_name &&
          identical(
            v$columns$n_persons_with[v$columns$column_name == "ov_a"],
            10L
          ) &&
          identical(
            v$columns$entry_label[v$columns$column_name == "rd_x=a"],
            "rv"
          )
      )
    }
  )
  # A column with no label leaves fewer labels than columns. data.table()
  # recycles them with a warning. With no label at all it gives no row.
  unlabelled <- list(list(counts = list(
    zz = list(n_persons_with = 1L)
  )))
  sm(
    "randvars_one_of_three_no_label",
    "ok",
    list(meta(randvars_counts = unlabelled)),
    "Item 2 has 2 rows but longest item has 3",
    function(v, f, it) identical(nrow(v$columns), 3L)
  )
  sm(
    "randvars_no_label",
    "ok",
    list(meta(applied_registry = list(), randvars_counts = unlabelled)),
    not_set,
    function(v, f, it) {
      return(identical(nrow(v$columns), 0L))
    }
  )
  # The framework removals.
  sm(
    "removals",
    "ok",
    list(
      meta(framework_removals = fr(1L)),
      meta(framework_removals = fr(0L)[0L]),
      meta(framework_removals = fr(2L)),
      meta()
    ),
    tsv,
    function(v, f, it) {
      rw <- v$registry_wide
      return(
        identical(rw$n_batches_with_framework_removals, 2L) &&
          identical(rw$framework_removals$persons_removed, c(21L, 9L))
      )
    },
    summaries = TRUE
  )
  sm(
    "no_removals",
    "ok",
    list(meta()),
    tsv,
    function(v, f, it) {
      return(
        identical(v$registry_wide$n_batches_with_framework_removals, 0L) &&
          "framework_removals" %in% names(v$registry_wide) &&
          is.null(v$registry_wide$framework_removals)
      )
    },
    summaries = TRUE
  )
  # The refusals.
  sm(
    "corrupt_sidecar",
    "error",
    list(meta()),
    "Unknown file format detected",
    n_batches = 1L,
    before = function(s, dirs) {
      writeLines("x", file.path(dirs[2L], "meta_00001.qs2"))
      return(invisible(NULL))
    }
  )
  sm(
    "double_total_tsv",
    "error",
    list(meta(n_persons = 1.5)),
    "invalid format '%d'; use format %f, %e, %g or %a for numeric objects",
    summaries = TRUE
  )
  sm(
    "two_bounds",
    "error",
    list(meta(weekly_min_isoyearweek = c("2020-01", "2020-02"))),
    "the condition has length > 1"
  )
  sm(
    "summaries_gone",
    "error",
    list(meta()),
    "data_summaries_dir",
    summaries = TRUE,
    before = function(s, dirs) {
      s$data_summaries_cp <- ns$CandidatePath$new(
        "/proc/cc36/none",
        "data_summaries_dir"
      )
      return(invisible(NULL))
    }
  )
  sm(
    "bad_n_batches",
    "error",
    list(meta()),
    "argument is of length zero",
    n_batches = integer()
  )
  # A second call overwrites the first summary.
  if (mine(FALSE)) {
    sm("overwrite", "ok", list(meta()), not_set, function(v, f, it) {
      return(length(f[["skel/summary.qs2"]]$bytes) > 1L)
    }, before = function(s, dirs) {
      writeLines("x", file.path(dirs[2L], "summary.qs2"))
      writeLines("x", file.path(dirs[3L], "status.txt"))
      return(invisible(NULL))
    })
  }

  # ---- The synthetic inputs of .tte_horizon_withhold() ---------------------
  irr <- function(...) {
    return(data.table::data.table(
      IRR = 0.5,
      IRR_lower = 0.3,
      IRR_upper = 0.8,
      IRR_pvalue = 0.01,
      warn = FALSE,
      ...
    ))
  }
  rd_tab <- function(...) {
    return(data.table::data.table(
      rd = 0.1,
      rd_lo = 0.05,
      rd_hi = 0.2,
      nnt = 10,
      nnt_direction = "harm",
      interval_status = "ok",
      ...
    ))
  }
  curve_tab <- function(time = "tstop", ...) {
    x <- data.table::data.table(
      t = c(13, 26, 39),
      surv_comparator = c(0.9, 0.8, 0.7),
      surv_intervention = c(0.8, 0.7, 0.6),
      rd = c(0.1, 0.1, 0.1),
      rd_lo = 0.05,
      rd_hi = 0.2,
      interval_status = "ok",
      nnt = 10,
      nnt_direction = "harm",
      ...
    )
    data.table::setnames(x, "t", time)
    return(x)
  }
  strat <- function(estimable = TRUE, attrs = TRUE) {
    x <- data.table::data.table(
      level = c("all", "a"),
      IRR = c(0.5, 0.6),
      IRR_lower = 0.3,
      IRR_upper = 0.9,
      IRR_pvalue = 0.02
    )
    if (estimable) {
      data.table::set(x, j = "irr_estimable", value = TRUE)
    }
    if (attrs) {
      data.table::setattr(x, "em_pvalue", 0.4)
      data.table::setattr(x, "ratio_of_irrs", 1.2)
    }
    data.table::setattr(x, "swereg_type", "irr_by_subgroup")
    return(x)
  }
  emt <- function(...) {
    x <- list(
      p_value = 0.1,
      subgroup_var = "v",
      n_levels = 2L,
      interaction_coefs = data.table::data.table(
        term = "x",
        estimate = 0.2,
        se = 0.1,
        p = 0.3
      ),
      ratio_of_irrs = 1.1,
      ratio_lower = 0.9,
      ratio_upper = 1.3
    )
    over <- list(...)
    for (nm in names(over)) {
      x[nm] <- list(over[[nm]])
    }
    return(x)
  }
  full <- function() {
    return(list(
      enrollment_id = "01",
      irr_pp_trunc = irr(irr_estimable = TRUE),
      irr_pp = irr(),
      irr_itt = irr(irr_estimable = TRUE),
      irr_itt_untrunc = irr(),
      rd_pp_trunc = rd_tab(),
      rd_pp = rd_tab(nnt_lo = 5, nnt_hi = 20),
      rd_itt = rd_tab(),
      rd_itt_untrunc = rd_tab(),
      rd_curve_pp_trunc = curve_tab(),
      rd_curve_pp = curve_tab("week"),
      rd_curve_itt = curve_tab(),
      rd_curve_itt_untrunc = curve_tab(),
      rates_pp_trunc = data.table::data.table(x = 1),
      subgroup_v_pp = strat(),
      subgroup_w_itt = strat(FALSE, FALSE),
      subgroup_w_pp = strat(FALSE, FALSE),
      hsub_v_pp = list(a = list(withheld = FALSE)),
      emtest_v_pp = emt(),
      emtest_v_itt = emt()
    ))
  }
  hrec <- list(status = "withheld", reportable_weeks = 26)
  wh <- function(
    tag,
    res,
    estimand = "pp",
    record = hrec,
    expect = "ok",
    must = NULL,
    check = NULL
  ) {
    if (mine(FALSE)) {
      do_withhold(
        paste0("withhold_syn_", tag),
        expect,
        list(res = res, estimand = estimand, record = record),
        must,
        check
      )
    }
    return(invisible(NULL))
  }
  for (est in c("pp", "itt")) {
    other <- if (est == "pp") "itt" else "pp"
    wh(paste0("full_", est), full(), est, check = function(v, res) {
      first <- paste0("irr_", est, if (est == "pp") "_trunc")
      curve <- paste0("rd_curve_", est, if (est == "pp") "_trunc")
      return(
        is.na(v[[first]]$IRR) &&
          identical(v[[first]]$irr_estimable, FALSE) &&
          is.na(v[[paste0("rd_", est)]]$rd) &&
          identical(is.na(v[[curve]]$rd), c(FALSE, FALSE, TRUE)) &&
          is.na(v[[paste0("emtest_v_", est)]]$p_value) &&
          is.na(v[[paste0("emtest_v_", est)]]$interaction_coefs$se) &&
          !is.na(v[[paste0("emtest_v_", other)]]$p_value) &&
          # The input list is not changed.
          identical(res, full())
      )
    })
  }
  wh("subgroup", full(), "pp", check = function(v, res) {
    return(
      all(is.na(v$subgroup_v_pp$IRR)) &&
        !any(v$subgroup_v_pp$irr_estimable) &&
        is.na(attr(v$subgroup_v_pp, "em_pvalue")) &&
        is.na(attr(v$subgroup_v_pp, "ratio_of_irrs")) &&
        !"irr_estimable" %in% names(v$subgroup_w_pp) &&
        is.null(attr(v$subgroup_w_pp, "em_pvalue")) &&
        !any(is.na(v$subgroup_w_itt$IRR)) &&
        identical(attr(v$subgroup_v_pp, "swereg_type"), "irr_by_subgroup")
    )
  })
  # Every slot in every stored shape that is not a table with a row.
  slots <- c(
    unlist(ns$.HORIZON_SLOTS, use.names = FALSE),
    "subgroup_v_pp",
    "emtest_v_pp"
  )
  shapes <- list(
    null = NULL,
    skipped = list(skipped = TRUE, reason = "no events"),
    empty_table = irr()[0L],
    data_frame = data.frame(IRR = 1),
    text = "x",
    number = 1,
    na = NA
  )
  for (s in slots) {
    for (k in names(shapes)) {
      x <- full()
      x[s] <- list(shapes[[k]])
      wh(
        paste0("shape_", s, "_", k),
        x,
        if (s %in% unlist(ns$.HORIZON_SLOTS$itt)) "itt" else "pp",
        check = function(v, res) {
          # A data frame is a list, so the interaction test branch takes it.
          return(
            k == "data_frame" && grepl("^emtest", s) ||
              k == "empty_table" && grepl("^emtest", s) ||
              identical(v[[s]], shapes[[k]])
          )
        }
      )
    }
  }
  wh(
    "irr_no_ratio_columns",
    list(irr_pp = data.table::data.table(warn = TRUE)),
    check = function(v, res) identical(names(v$irr_pp), c("warn", "irr_estimable"))
  )
  wh(
    "irr_many_rows",
    list(irr_pp = data.table::rbindlist(list(irr(), irr()))),
    check = function(v, res) all(is.na(v$irr_pp$IRR_upper))
  )
  wh(
    "irr_keyed",
    list(irr_pp = data.table::setkeyv(irr(), "IRR")),
    check = function(v, res) is.na(v$irr_pp$IRR)
  )
  wh("irr_integer_ratio", list(irr_pp = data.table::data.table(IRR = 1L)))
  wh("irr_factor_ratio", list(irr_pp = data.table::data.table(IRR = factor("a"))))
  # The time column of a curve.
  wh("curve_other_time", list(rd_curve_pp = curve_tab("week")), check = function(v, res) {
    return(identical(is.na(v$rd_curve_pp$rd), c(FALSE, FALSE, TRUE)))
  })
  wh("curve_two_times", list(rd_curve_pp = curve_tab("zzz", tstop = c(40, 50, 60))), check = function(v, res) {
    return(all(is.na(v$rd_curve_pp$rd)))
  })
  no_time <- curve_tab()
  no_time[, tstop := NULL]
  wh("curve_no_time", list(rd_curve_pp = no_time), check = function(v, res) {
    return(identical(v, res))
  })
  for (w in list(0, 26, 1000, NA_real_, NULL)) {
    id <- if (is.null(w)) "null" else as.character(w)
    wh(
      paste0("weeks_", id),
      full(),
      record = list(status = "withheld", reportable_weeks = w)
    )
  }
  deleted <- "When deleting columns, i should not be provided"
  wh(
    "status_null",
    full(),
    record = list(reportable_weeks = 26),
    expect = "error",
    must = deleted
  )
  wh("record_null", full(), record = NULL, expect = "error", must = deleted)
  wh("record_null_no_curve", list(irr_pp = irr()), record = NULL, check = function(v, res) {
    return(is.na(v$irr_pp$IRR))
  })
  # The interaction test.
  wh("emtest_skipped", list(emtest_v_pp = emt(skipped = TRUE)), check = function(v, res) {
    return(identical(v, res))
  })
  wh("emtest_skipped_false", list(emtest_v_pp = emt(skipped = FALSE)), check = function(v, res) {
    return(is.na(v$emtest_v_pp$p_value))
  })
  for (nm in c(
    "p_value",
    "ratio_of_irrs",
    "ratio_lower",
    "ratio_upper",
    "interaction_coefs"
  )) {
    x <- emt()
    x[[nm]] <- NULL
    wh(paste0("emtest_no_", nm), list(emtest_v_pp = x), check = function(v, res) {
      return(!nm %in% names(v$emtest_v_pp))
    })
  }
  wh(
    "emtest_coefs_no_se",
    list(emtest_v_pp = emt(
      interaction_coefs = data.table::data.table(term = "x", estimate = 1)
    )),
    check = function(v, res) is.na(v$emtest_v_pp$interaction_coefs$estimate)
  )
  wh(
    "emtest_coefs_frame",
    list(emtest_v_pp = emt(interaction_coefs = data.frame(estimate = 1))),
    check = function(v, res) identical(v$emtest_v_pp$interaction_coefs$estimate, 1)
  )
  wh(
    "emtest_coefs_empty",
    list(emtest_v_pp = emt(
      interaction_coefs = data.table::data.table(estimate = numeric())
    ))
  )
  # Slots that no pattern names.
  wh(
    "other_slots",
    list(
      subgroup_pp = strat(),
      xsubgroup_v_pp = strat(),
      subgroup_v_pp_x = strat(),
      emtest_pp = emt(),
      emtest_v_pp_x = emt()
    ),
    check = function(v, res) identical(v, res)
  )
  wh("empty_list", list())
  wh("unnamed", list(irr()))
  wh("null_res", NULL)
  wh("unknown_estimand", full(), "zz", check = function(v, res) identical(v, res))
  wh(
    "null_estimand",
    full(),
    NULL,
    expect = "error",
    must = "attempt to select less than one element"
  )
  wh(
    "two_estimands",
    full(),
    c("pp", "itt"),
    must = "argument 'pattern' has length > 1",
    check = function(v, res) {
      return(is.na(v$emtest_v_pp$p_value) && !is.na(v$irr_pp$IRR))
    }
  )
  wh("res_is_table", irr(), check = function(v, res) identical(v, res))
  # A missing record stops only where a branch reads it.
  if (mine(FALSE)) {
    for (k in c("irr_pp", "rd_pp", "rd_curve_pp", "emtest_v_pp")) {
      res <- full()[k]
      do_withhold(
        paste0("withhold_syn_missing_record_", k),
        if (startsWith(k, "rd")) "error" else "ok",
        list(res = res),
        if (startsWith(k, "rd")) "record",
        it = run(ns$.tte_horizon_withhold(res, "pp"))
      )
    }
  }

  # ---- The synthetic inputs of .plan_export_tables() -----------------------
  # One call on a new plan and directory. `mutate` changes the plan and
  # `before` the directory.
  ex <- function(
    tag,
    expect,
    base = "nosub",
    a = list(),
    mutate = NULL,
    must = NULL,
    check = NULL,
    must_not = NULL,
    before = NULL,
    path = "out/tables.xlsx",
    run_with = function(expr) force(expr),
    extra = function() NULL
  ) {
    if (!mine(TRUE)) {
      return(invisible(NULL))
    }
    tag <- paste0("export_syn_", tag)
    d <- new_dir(tag)
    dir.create(file.path(d, "out"))
    plan <- plan_of(plans[[base]])
    if (!is.null(mutate)) {
      mutate(plan, d)
    }
    if (!is.null(before)) {
      before(file.path(d, "out"))
    }
    if (!is.null(path)) {
      a["path"] <- list(file.path(d, path))
    }
    return(do_export(
      tag,
      expect,
      plan,
      d,
      a,
      must,
      check,
      must_not,
      run_with,
      extra
    ))
  }
  wb <- "out/tables.xlsx"
  no_book <- function(files, plan, it) !wb %in% names(files)
  has_sheets <- function(...) {
    want <- c(...)
    return(function(files, plan, it) all(want %in% sheets_of(files, wb)))
  }
  # ---- Written workbooks ---------------------------------------------------
  ex(
    "default",
    "ok",
    "new",
    must = c("Saved:", "results.qs2", "feasibility.xlsx"),
    check = function(files, plan, it) {
      return(
        all(
          c("Effect modification", "Attrition_01", "Love_01", "Love_02") %in%
            sheets_of(files, wb)
        ) &&
          !"Attrition_02" %in% sheets_of(files, wb) &&
          all(
            c(
              "out/tables_consort_01.png",
              "out/tables_consort_01.pdf",
              "out/tables_love_plot_01.pdf",
              "out/results.qs2",
              "out/feasibility.xlsx"
            ) %in%
              names(files)
          ) &&
          has_text(files, wb, "CONSORT sidecars (standalone files)") &&
          has_text(files, wb, "Love plot sidecars (standalone files)")
      )
    }
  )
  ex(
    "no_subgroups",
    "ok",
    check = function(files, plan, it) {
      return(!"Effect modification" %in% sheets_of(files, wb))
    }
  )
  ex(
    "no_subgroup_column",
    "ok",
    mutate = function(p, d) {
      e <- data.table::copy(p$ett)
      data.table::set(e, j = "subgroup_vars", value = NULL)
      p$ett <- e
      return(invisible(NULL))
    },
    check = function(files, plan, it) {
      return(!"Effect modification" %in% sheets_of(files, wb))
    }
  )
  ex(
    "fill",
    "ok",
    "fill",
    check = function(files, plan, it) {
      return(!has_text(files, wb, "No follow-up confounder value was filled."))
    }
  )
  ex(
    "no_fill",
    "ok",
    check = function(files, plan, it) {
      return(has_text(files, wb, "No follow-up confounder value was filled."))
    }
  )
  ex("untruncated", "ok", "untrunc", check = has_sheets("Weight truncation (ITT)"))
  ex("legacy", "ok", "legacy", check = has_sheets("Weight truncation (PP)"))
  for (k in c("char", "factor", "integer_text")) {
    ex(
      paste0("table1_02_", k),
      "ok",
      a = list(
        table1_enrollment = switch(
          k,
          char = "02",
          factor = factor("02"),
          integer_text = I("02")
        )
      ),
      check = function(files, plan, it) {
        return(
          has_text(files, wb, "-- Enrollment 02 (") &&
            # The protocol sheet takes the first ETT of that enrollment.
            has_text(files, wb, "(Dickerman Table S1) -- ETT00003")
        )
      }
    )
  }
  ex(
    "table1_default",
    "ok",
    check = function(files, plan, it) {
      return(
        has_text(files, wb, "-- Enrollment 01 (") &&
          has_text(files, wb, "(Dickerman Table S1) -- ETT00001")
      )
    }
  )
  ex(
    "table1_default_largest",
    "ok",
    mutate = function(p, d) {
      p$results_enrollment[["02"]]$n_baseline <- 5000L
      return(invisible(NULL))
    },
    check = function(files, plan, it) has_text(files, wb, "-- Enrollment 02 (")
  )
  ex(
    "table1_default_no_size",
    "ok",
    mutate = function(p, d) {
      p$results_enrollment[["01"]]$n_baseline <- NULL
      return(invisible(NULL))
    },
    check = function(files, plan, it) has_text(files, wb, "-- Enrollment 02 (")
  )
  ex(
    "table1_default_skips_no_panel",
    "ok",
    mutate = function(p, d) {
      r <- p$results_enrollment[["01"]]
      p$results_enrollment[["01"]] <- r[!grepl("^table1_", names(r))]
      return(invisible(NULL))
    },
    check = function(files, plan, it) has_text(files, wb, "-- Enrollment 02 (")
  )
  # The supplementary panel fills Table 1 where no main panel is stored.
  ex(
    "table1_supplementary",
    "ok",
    mutate = function(p, d) {
      p$results_enrollment[["01"]]$table1_ipw_trunc_main <- NULL
      return(invisible(NULL))
    },
    check = has_sheets("Table 1")
  )
  ex(
    "protocol_named",
    "ok",
    a = list(protocol_ett_id = "ETT00002"),
    check = function(files, plan, it) {
      return(has_text(files, wb, "(Dickerman Table S1) -- ETT00002"))
    }
  )
  ex(
    "protocol_unknown",
    "ok",
    a = list(protocol_ett_id = "ETT99999"),
    must = "protocol_ett_id is not an ETT id",
    check = function(files, plan, it) {
      return(has_text(files, wb, "(Dickerman Table S1) -- ETT00001"))
    }
  )
  # Every ETT of the Table 1 enrollment is a feasibility-horizon ETT, which no
  # sheet reports, so the first reported ETT is named.
  ex(
    "protocol_first_in_grid",
    "ok",
    a = list(table1_enrollment = "02"),
    mutate = function(p, d) {
      e <- data.table::copy(p$ett)
      hidden <- e$enrollment_id == "02"
      data.table::set(e, j = "feasibility_horizon", value = hidden)
      p$ett <- e
      p$results_ett <- p$results_ett[
        !names(p$results_ett) %in% e$ett_id[hidden]
      ]
      return(invisible(NULL))
    },
    check = function(files, plan, it) {
      return(has_text(files, wb, "(Dickerman Table S1) -- ETT00001"))
    }
  )
  ex(
    "no_attrition",
    "ok",
    mutate = function(p, d) {
      p$enrollment_counts <- list()
      return(invisible(NULL))
    },
    check = function(files, plan, it) {
      return(
        !any(grepl("^Attrition_", sheets_of(files, wb))) &&
          !has_text(files, wb, "CONSORT sidecars (standalone files)")
      )
    }
  )
  # No CONSORT image, so no row of the table of contents names one.
  ex(
    "no_consort_image",
    "ok",
    check = function(files, plan, it) {
      return(
        "Attrition_01" %in% sheets_of(files, wb) &&
          !has_text(files, wb, "CONSORT sidecars (standalone files)")
      )
    },
    run_with = function(expr) {
      return(with_binding(
        ".render_consort_sidecars",
        function(...) NULL,
        ns,
        expr
      ))
    }
  )
  drop_love <- function(eids) {
    return(function(p, d) {
      for (eid in eids) {
        r <- p$results_enrollment[[eid]]
        for (nm in c("table1_unweighted", "table1_ipw_trunc")) {
          r[[nm]] <- NULL
        }
        p$results_enrollment[[eid]] <- r
      }
      return(invisible(NULL))
    })
  }
  stale_love <- function(dir) {
    for (f in c(
      "tables_love_plot.png",
      "tables_love_plot.pdf",
      "tables_love_plot_02.png",
      "tables_love_plot_02.pdf",
      "tables_love_plot_99.png"
    )) {
      writeLines("old", file.path(dir, f))
    }
    return(invisible(NULL))
  }
  love_row <- ". No Love plot, because no numeric SMDs are stored: "
  ex(
    "love_skipped_02",
    "ok",
    mutate = drop_love("02"),
    before = stale_love,
    check = function(files, plan, it) {
      return(
        !"Love_02" %in% sheets_of(files, wb) &&
          "Love_01" %in% sheets_of(files, wb) &&
          has_text(files, wb, paste0(love_row, "02. Re-run s3")) &&
          !any(c(
            "out/tables_love_plot_02.png",
            "out/tables_love_plot.png",
            "out/tables_love_plot.pdf"
          ) %in%
            names(files)) &&
          "out/tables_love_plot_99.png" %in% names(files)
      )
    }
  )
  ex(
    "love_skipped_both",
    "ok",
    mutate = drop_love(c("01", "02")),
    check = function(files, plan, it) {
      return(has_text(files, wb, paste0(love_row, "01, 02. Re-run s3")))
    }
  )
  ex(
    "overwrite",
    "ok",
    before = function(dir) {
      stale_love(dir)
      for (f in c("tables.xlsx", "results.qs2", "feasibility.xlsx")) {
        writeLines("old", file.path(dir, f))
      }
      return(invisible(NULL))
    },
    check = function(files, plan, it) {
      return(
        "Summary" %in% sheets_of(files, wb) &&
          is.list(files[["out/results.qs2"]]) &&
          !"out/tables_love_plot.png" %in% names(files)
      )
    }
  )
  ex(
    "default_path",
    "ok",
    path = NULL,
    mutate = function(p, d) {
      p$dir_results_cp <- ns$CandidatePath$new(d, "dir_results")
      p$spec_version <- "v001"
      return(invisible(NULL))
    },
    check = function(files, plan, it) {
      return(any(grepl("^v001/.*[.]xlsx$", names(files))))
    }
  )
  ex("other_name", "ok", path = "out/a.b.xlsx", check = function(files, plan, it) {
    return("out/a.b_consort_01.png" %in% names(files))
  })
  ex("power", "ok", a = list(power = 0.9))
  ex(
    "other_version",
    "ok",
    mutate = function(p, d) {
      for (k in names(p$results_ett)) {
        p$results_ett[[k]]$swereg_version_s3 <- "1.0.0"
      }
      return(invisible(NULL))
    },
    must = ", but other versions computed the stored results"
  )
  # A stale panel and a result without adherence. The fixture replaces
  # $recompute_baselines(), which restores the stored result and logs the call.
  seen <- NULL
  refreshed <- function(stale, adherence) {
    return(function(p, d) {
      fresh <- p$results_enrollment
      seen <<- list()
      unlockBinding("recompute_baselines", p)
      p$recompute_baselines <- function(output_dir, enrollment_ids) {
        seen[[length(seen) + 1L]] <<- list(
          output_dir = output_dir,
          enrollment_ids = enrollment_ids
        )
        p$results_enrollment <- fresh
        return(invisible(p))
      }
      for (eid in stale) {
        for (nm in grep("^table1_", names(fresh[[eid]]), value = TRUE)) {
          t <- data.table::copy(fresh[[eid]][[nm]])
          if (!is.null(t)) {
            t[, smd_numeric := NULL]
            p$results_enrollment[[eid]][[nm]] <- t
          }
        }
      }
      for (eid in adherence) {
        p$results_enrollment[[eid]]$adherence <- NULL
        file.create(file.path(d, "raw_01.qs2"))
      }
      p$output_dir <- d
      return(invisible(NULL))
    })
  }
  ids <- function(...) {
    return(function(files, plan, it) {
      return(identical(seen[[1L]]$enrollment_ids, c(...)) && length(seen) == 1L)
    })
  }
  refresh_line <- " stale baseline table(s) from disk..."
  ex(
    "refresh_stale",
    "ok",
    mutate = refreshed("02", NULL),
    must = paste0("Refreshing 1", refresh_line),
    check = ids("02"),
    extra = function() seen
  )
  ex(
    "refresh_both",
    "ok",
    mutate = refreshed(c("01", "02"), NULL),
    must = paste0("Refreshing 2", refresh_line),
    check = ids("01", "02"),
    extra = function() seen
  )
  ex(
    "refresh_adherence",
    "ok",
    mutate = refreshed(NULL, "01"),
    must_not = refresh_line,
    check = ids("01"),
    extra = function() seen
  )
  ex(
    "refresh_adherence_output_dir",
    "ok",
    a = list(output_dir = "other"),
    mutate = refreshed(NULL, "01"),
    must_not = refresh_line,
    check = function(files, plan, it) length(seen) == 0L,
    extra = function() seen
  )
  ex(
    "refresh_stale_and_adherence",
    "ok",
    a = list(output_dir = "other"),
    mutate = refreshed("01", "02"),
    must = paste0("Refreshing 1", refresh_line),
    check = function(files, plan, it) {
      return(identical(seen[[1L]]$output_dir, "other"))
    },
    extra = function() seen
  )
  # ---- The refusals, in the order of the checks ----------------------------
  for (k in list(text = "x", two = 2, zero = 0, na = NA, none = NULL)) {
    id <- if (is.null(k)) "null" else as.character(k)
    ex(
      paste0("power_", id),
      "error",
      a = list(power = k),
      must = "power",
      check = no_book
    )
  }
  ex(
    "no_openxlsx",
    "error",
    must = "Package 'openxlsx' is required. Install with: install.packages('openxlsx')",
    check = no_book,
    run_with = function(expr) {
      real <- requireNamespace
      return(with_binding(
        "requireNamespace",
        function(package, ...) {
          if (identical(package, "openxlsx")) {
            return(FALSE)
          }
          return(real(package, ...))
        },
        baseenv(),
        expr
      ))
    }
  )
  ex(
    "other_s1_run",
    "error",
    mutate = function(p, d) {
      p$results_ett[["ETT00001"]]$s1_run_id <- "old"
      return(invisible(NULL))
    },
    must = "export_tables(): 1 stored s3 result(s) do not come from the current s1 run",
    check = no_book
  )
  ex(
    "other_s2_run",
    "error",
    mutate = function(p, d) {
      p$results_ett[["ETT00001"]]$s2_run_id <- "old"
      return(invisible(NULL))
    },
    must = "export_tables(): ",
    check = no_book
  )
  ex(
    "other_rule",
    "error",
    mutate = function(p, d) {
      p$spec$min_expected_events_per_arm_per_year <- 7
      return(invisible(NULL))
    },
    must = "export_tables()",
    check = no_book
  )
  for (k in c("null", "empty")) {
    value <- if (k == "null") NULL else list()
    ex(
      paste0("no_enrollment_results_", k),
      "error",
      mutate = function(p, d) {
        p$results_enrollment <- value
        return(invisible(NULL))
      },
      must = "No enrollment results. Run $s3_analyze() first.",
      check = no_book
    )
    ex(
      paste0("no_ett_results_", k),
      "error",
      mutate = function(p, d) {
        p$results_ett <- value
        return(invisible(NULL))
      },
      must = "No ETT results. Run $s3_analyze() first.",
      check = no_book
    )
  }
  for (k in list("M01", c("01", "02"), character(), NA, 1)) {
    ex(
      paste0("table1_unknown_", paste(c(k, length(k)), collapse = "_")),
      "error",
      a = list(table1_enrollment = k),
      must = c(
        "`table1_enrollment` must be one analysed enrollment id. Got: ",
        ". Analysed enrollments: 01, 02"
      ),
      check = no_book
    )
  }
  # The check of the caller's id precedes the version warning.
  ex(
    "table1_unknown_before_warning",
    "error",
    a = list(table1_enrollment = "M01"),
    mutate = function(p, d) {
      p$results_ett[[1L]]$swereg_version_s3 <- "1.0.0"
      return(invisible(NULL))
    },
    must = "`table1_enrollment` must be one",
    check = function(files, plan, it) length(it$conditions) == 1L
  )
  strip <- function(eids) {
    return(function(p, d) {
      for (eid in eids) {
        r <- p$results_enrollment[[eid]]
        p$results_enrollment[[eid]] <- r[!grepl("^table1_", names(r))]
      }
      return(invisible(NULL))
    })
  }
  ex(
    "no_panel_default",
    "error",
    mutate = strip(c("01", "02")),
    must = "No enrollment has a stored IPW-truncated baseline panel, so Table 1",
    check = no_book
  )
  ex(
    "no_panel_named",
    "error",
    a = list(table1_enrollment = "02"),
    mutate = strip("02"),
    must = "Enrollment 02 has no stored IPW-truncated baseline panel, so Table 1",
    check = no_book
  )
  # A vector of two ids names no one ETT.
  ex(
    "protocol_two_ids",
    "ok",
    a = list(protocol_ett_id = c("ETT00001", "ETT00002")),
    check = function(files, plan, it) {
      return(has_text(files, wb, "(Dickerman Table S1)"))
    }
  )
  ex(
    "no_path_no_results_dir",
    "error",
    path = NULL,
    must = "TTEPlan has no dir_results_cp"
  )
  ex(
    "number_path",
    "error",
    path = NULL,
    a = list(path = 1),
    must = "a character vector argument expected"
  )
  # A build error of results.qs2 leaves no workbook.
  ex(
    "results_stop",
    "error",
    must = "boom",
    check = no_book,
    run_with = function(expr) {
      return(with_binding(
        ".plan_results_object",
        function(...) stop("boom"),
        ns,
        expr
      ))
    }
  )
  # An error after the workbook is saved.
  ex(
    "feasibility_stop",
    "error",
    must = "boom",
    check = function(files, plan, it) {
      return(all(c(wb, "out/results.qs2") %in% names(files)))
    },
    run_with = function(expr) {
      return(with_binding(
        ".plan_export_feasibility",
        function(...) stop("boom"),
        ns,
        expr
      ))
    }
  )
  # A stop in the refresh.
  ex(
    "refresh_stop",
    "error",
    mutate = function(p, d) {
      refreshed("01", NULL)(p, d)
      p$recompute_baselines <- function(...) stop("boom")
      return(invisible(NULL))
    },
    must = "boom",
    check = no_book
  )
  # A missing plan.
  if (mine(FALSE)) {
    put(
      "export_syn_missing_plan",
      "error",
      run(ns$.plan_export_tables()),
      list(),
      "plan"
    )
  }

  # ---- Methods, fields and formals -------------------------------------------
  if (shard == 0L) {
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
    items$withhold_formals <- fm(ns$.tte_horizon_withhold)
    items$export_formals <- fm(ns$.plan_export_tables)
  }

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
    "SHARD",
    shard,
    "FIXTURES ok",
    sum(unlist(registry) == "ok"),
    "error",
    sum(unlist(registry) == "error"),
    "\n"
  )
  qs2::qs_save(list(items = items, registry = registry), out_file)
}

# ---- The processes, then the verdict ------------------------------------
tmp <- tempfile("cc36_golden_q4_")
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
record <- function(kind, fm) {
  return(sprintf(
    paste(
      "if (exists('.cc36_rec', globalenv(), inherits = FALSE))",
      "get('.cc36_rec', globalenv())('%s', %s, environment()) else %s"
    ),
    kind,
    paste(deparse(fm), collapse = ""),
    write_line(kind)
  ))
}
probe(
  "r6_registrystudy_report.R",
  "  \".compute_summary\",",
  record("summary", c("suppress_below", "write_tsv", "write_status_txt"))
)
probe(
  "tte_horizon_rule.R",
  ".tte_horizon_withhold <- function(res, estimand, record) {",
  record("withhold", c("res", "estimand", "record"))
)
probe(
  "tteplan_export.R",
  ".plan_export_tables <- function(",
  record(
    "export",
    c(
      "plan",
      "path",
      "table1_enrollment",
      "protocol_ett_id",
      "output_dir",
      "power"
    )
  )
)
probe(
  "batch_adapter.R",
  ".batch_target <- function(package, symbol, version = NULL) {",
  ".cc36_log(paste('target', symbol))"
)
# The batch targets of the listed test files, with the file that holds each.
batch_targets <- c(
  .process_one_batch_snapshot = "pipeline_batch_workers.R",
  .s3_enrollment_worker = "tteplan_s2_s3_workers.R",
  .s3_ett_worker = "tteplan_s2_s3_workers.R",
  .s3_feasibility_worker = "r6_tteplan_feasibility.R"
)
for (k in names(batch_targets)) {
  x <- readLines(file.path(probe_root, "R", batch_targets[[k]]))
  header <- x[startsWith(x, paste0(k, " <- function("))]
  stopifnot(length(header) == 1L)
  probe(batch_targets[[k]], header, write_line(k))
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
rec_file <- file.path(tmp, "recorded.rds")
# The work directory that each driver empties first.
work_dir <- file.path(tmp, "work")
st <- system2(
  rscript,
  c(
    shQuote(rec_r),
    shQuote(probe_root),
    shQuote(rec_file),
    shQuote(log_file),
    shQuote(file.path(tmp, "rec_dirs")),
    shQuote(paste(names(batch_targets), collapse = ","))
  )
)
if (st != 0L || !file.exists(rec_file)) {
  cat("RECORDER_FAILED\n")
  quit(status = 1L)
}
# The drivers of one tree run at the same time. The two trees run one after the
# other, because they use the same work directory.
n_shards <- 6L
roots <- c(base = base_root, now = current)
merged <- list()
for (k in names(roots)) {
  out <- file.path(tmp, sprintf("%s_%d.qs2", k, seq_len(n_shards) - 1L))
  st <- unlist(parallel::mclapply(
    seq_len(n_shards),
    function(i) {
      return(system2(
        rscript,
        c(
          shQuote(drv_r),
          shQuote(roots[[k]]),
          shQuote(rec_file),
          shQuote(out[i]),
          shQuote(work_dir),
          i - 1L,
          n_shards
        )
      ))
    },
    mc.cores = n_shards
  ))
  if (length(st) != n_shards || any(st != 0L) || !all(file.exists(out))) {
    cat("DRIVER_FAILED", k, "\n")
    quit(status = 1L)
  }
  parts <- lapply(out, qs2::qs_read)
  merged[[k]] <- list(
    items = do.call(c, lapply(parts, function(x) x$items)),
    registry = do.call(c, lapply(parts, function(x) x$registry))
  )
  stopifnot(
    !anyDuplicated(names(merged[[k]]$items)),
    !anyDuplicated(names(merged[[k]]$registry))
  )
}
b <- merged$base
n <- merged$now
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
kinds <- paste0(
  rep(c("summary", "withhold", "export"), each = 2L),
  c("_rec", "_syn")
)
pre <- sub(
  paste0("^(", paste(kinds, collapse = "|"), ")_.*$"),
  "\\1",
  all_names
)
pre[!pre %in% kinds] <- "class"
cat("ITEMS", paste(names(table(pre)), table(pre), collapse = " "), "\n")
cat("GOLDEN_SAME", length(all_names), "\n")
