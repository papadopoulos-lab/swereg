# Usage: Rscript dev/cc36_golden_p4.R [<current tree>]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 4 of swereg #36 splits $s3_analyze(), .tte_read_spec() and
# tteplan_validate_spec() into helpers. This script compares the outputs of
# baseline commit 168b9a45 with the outputs of the current tree. Each tree
# runs the same driver in its own Rscript process.
#
# The spec inputs. A recorder process loads the baseline tree and runs the
# eight spec test files of the phase list with trace() on .tte_read_spec()
# and tteplan_validate_spec(). The tracer saves every input: the bytes of the
# spec file (or its absence), and the spec, skeleton, batch and
# swereg.warn_prevalent_user option of each validation. The driver also adds
# every YAML file under tests/testthat/fixtures/. Both drivers replay the same
# saved inputs. The reader runs on each input twice, through
# tteplan_read_spec() and directly.
#
# The s3 fixtures. The driver builds each plan with the builders of the s3
# test files: the ttm truth fixture and the sparse-rule fixture through the
# real s1 and s2, and the hand-made horizon, subgroup, feasibility-horizon,
# ipcw and contract plans. Most s3 calls dispatch in process through the real
# workers, as .hz_inproc() of test-horizon-rule-s3.R does. The ttm fixture
# also runs s3 through the real batch runner. The error paths are an invalid
# argument, unknown ids, a missing rule, a dispatcher stop and a worker
# failure.
#
# For each s3 call the driver records the error text, every printed line,
# every warning and message, every work item s3 dispatched, every
# non-function field of the plan afterwards, and every file under the fixture
# root that the call created or changed (a qs2 file read back with
# qs2::qs_read()).
#
# The pinned clock. The s1 decision step stamps `decided_at` from
# Sys.time(), and the basis of every s1 run id is a sha256 of that decision.
# Both drivers mock swereg's .s1b_decide() for the whole process, so that
# it passes one constant `decided_at` (2026-01-01 00:00:00 UTC) to the real
# function. The decision, its `decided_at` and the run-id basis are then
# compared as computed, without a mask.
#
# The run ids. .tte_s1_run_new_id() and .tte_s2_run_new_id() in
# R/tteplan_s1b_sparse.R build a token from the clock, the process id and a
# per-process count. Phase 4 does not change either function, because
# R/tteplan_s1b_sparse.R is not in its diff. Both drivers mock the two with
# the same deterministic bodies. Each keeps the real structure,
# `<.tte_s1_run_basis(plan)>:<token>` and `<plan$s1_run_id>:s2:<token>`,
# and the real counter `.tte_s1_runs$n`, which it increments as the
# original does. Only the time is fixed, to 20260101T000000.000000, and the
# process id, to 0. That is sound because the targets only read, compare
# and store the ids they get. Every stored id is then the same in both runs,
# so each place a target stores or checks an id is compared in full,
# without a mask.
#
# Stripped fields. Two runs differ in these values only, and no input can
# fix them, so the driver replaces each before it records:
#   - an absolute fixture root or replay directory: "<ROOT>" or "<DIR>".
#     tempfile() draws a random directory name in each process.
#   - a path under the per-process R temp directory: "<RTMP>". R names
#     that directory at random when the process starts.
#   - any other POSIXct value (results_ett[[id]]$computed_at, plan$created_at
#     and the other times that s3 and the stages read from Sys.time()):
#     "<TIME>". A POSIXct equal to the pinned instant is kept. A difftime
#     value is a measured duration, and it also becomes "<TIME>".
#
# Reach: every registered fixture MUST produce its items. A success fixture
# MUST return without an error and store a non-empty result. An error fixture
# MUST stop, and it never counts as reach. The driver prints
# FIXTURE_COVERAGE_OK <n fixtures>, or REACH_FAIL and exit 1.
# The verdict prints the item count per prefix, then GOLDEN_SAME <n items>
# and exit 0, or the name of each differing item and exit 1.

args <- commandArgs(TRUE)
repo <- normalizePath(getwd())
current <- normalizePath(if (length(args) >= 1L) args[1] else repo)

# ---- The recorder: the spec inputs of the spec test files -----------------
recorder <- function(pkg_root, test_root, out_file) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  setwd(dirname(dirname(test_root)))
  rec <- new.env()
  rec$read <- list()
  rec$val <- list()
  assign(
    ".cc36_rec_read",
    function(spec_path) {
      if (!is.character(spec_path) || length(spec_path) != 1L) {
        return(invisible(NULL))
      }
      ex <- file.exists(spec_path) && !dir.exists(spec_path)
      rec$read[[length(rec$read) + 1L]] <- list(
        base = basename(spec_path),
        exists = ex,
        bytes = if (ex) readBin(spec_path, "raw", n = file.info(spec_path)$size)
      )
      return(invisible(NULL))
    },
    envir = globalenv()
  )
  assign(
    ".cc36_rec_val",
    function(spec, skeleton, skeleton_batch) {
      x <- tryCatch(
        list(
          spec = spec,
          skeleton = if (data.table::is.data.table(skeleton)) {
            data.table::copy(skeleton)
          } else {
            skeleton
          },
          batch = skeleton_batch,
          opt = getOption("swereg.warn_prevalent_user")
        ),
        error = function(e) NULL
      )
      if (!is.null(x)) {
        rec$val[[length(rec$val) + 1L]] <- x
      }
      return(invisible(NULL))
    },
    envir = globalenv()
  )
  ns <- asNamespace("swereg")
  where <- list(ns)
  if ("package:swereg" %in% search()) {
    where <- c(where, list(as.environment("package:swereg")))
  }
  for (w in where) {
    suppressMessages(trace(
      ".tte_read_spec",
      tracer = quote(.cc36_rec_read(spec_path)),
      where = w,
      print = FALSE
    ))
    if (exists("tteplan_validate_spec", envir = w, inherits = FALSE)) {
      suppressMessages(trace(
        "tteplan_validate_spec",
        tracer = quote(.cc36_rec_val(spec, skeleton, skeleton_batch)),
        where = w,
        print = FALSE
      ))
    }
  }
  files <- c(
    "test-tteplan-spec-keys.R",
    "test-comparator-ratio-rename-complete.R",
    "test-enrollment-family.R",
    "test-spec_to_skeleton_consistency.R",
    "test-tteplan_validate_spec.R",
    "test-spec_newuser_warning.R",
    "test-tte_spec.R",
    "test-landmark-contract.R"
  )
  Sys.setenv(NOT_CRAN = "true")
  for (f in files) {
    n0 <- c(length(rec$read), length(rec$val))
    suppressWarnings(suppressMessages(testthat::test_file(
      file.path(test_root, f),
      reporter = "silent"
    )))
    cat(
      "RECORDED",
      f,
      "read",
      length(rec$read) - n0[1L],
      "validate",
      length(rec$val) - n0[2L],
      "\n"
    )
  }
  # One entry per distinct input.
  dedupe <- function(x) {
    keys <- vapply(x, rlang::hash, "")
    return(x[!duplicated(keys)])
  }
  out <- list(read = dedupe(rec$read), val = dedupe(rec$val))
  cat(
    "RECORDED_DISTINCT read",
    length(out$read),
    "validate",
    length(out$val),
    "\n"
  )
  qs2::qs_save(out, out_file)
}

# ---- The driver ------------------------------------------------------------
driver <- function(pkg_root, test_root, rec_file, out_file) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  suppressPackageStartupMessages(library(testthat))
  setwd(dirname(dirname(test_root)))
  Sys.setenv(NOT_CRAN = "true")
  for (h in sort(list.files(test_root, "^helper-.*\\.R$", full.names = TRUE))) {
    sys.source(h, envir = globalenv())
  }
  # The fixture builders of the s3 test files. Only top-level assignments
  # run.
  for (f in c(
    "test-horizon-rule-s3.R",
    "test-ipcw_pp_options.R",
    "test-s3_item_contract.R",
    "test-pipeline_loud_failures.R"
  )) {
    for (x in parse(file.path(test_root, f), keep.source = FALSE)) {
      if (is.call(x) && identical(x[[1L]], as.name("<-"))) {
        eval(x, globalenv())
      }
    }
  }
  ns <- asNamespace("swereg")
  real_batch_run <- ns$.batch_run
  # The pinned clock of the s1 decision step, for the whole process.
  pinned_time <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
  real_decide <- ns$.s1b_decide
  testthat::local_mocked_bindings(
    .s1b_decide = function(counts, rule, labels, decided_at = Sys.time()) {
      return(real_decide(counts, rule, labels, decided_at = pinned_time))
    },
    .package = "swereg"
  )
  # The deterministic run ids, for the whole process.
  run_token <- function() {
    runs <- ns$.tte_s1_runs
    runs$n <- (runs$n %||% 0L) + 1L
    return(paste("20260101T000000.000000", 0L, runs$n, sep = "."))
  }
  testthat::local_mocked_bindings(
    .tte_s1_run_new_id = function(plan) {
      token <- run_token()
      return(paste0(ns$.tte_s1_run_basis(plan), ":", token))
    },
    .tte_s2_run_new_id = function(plan) {
      token <- run_token()
      return(paste0(plan$s1_run_id, ":s2:", token))
    },
    .package = "swereg"
  )

  roots <- character()
  rdir <- tempfile("cc36_replay_")
  dir.create(rdir)
  new_root <- function(prefix) {
    r <- normalizePath(tempfile(prefix), mustWork = FALSE)
    dir.create(r, recursive = TRUE)
    r <- normalizePath(r)
    roots <<- c(roots, r)
    return(r)
  }
  strip_chr <- function(s) {
    for (r in roots) {
      s <- gsub(r, "<ROOT>", s, fixed = TRUE)
    }
    s <- gsub(normalizePath(rdir), "<DIR>", s, fixed = TRUE)
    s <- gsub(rdir, "<DIR>", s, fixed = TRUE)
    s <- gsub("/tmp/Rtmp[A-Za-z0-9]+[^ '\"]*", "<RTMP>", s)
    return(s)
  }
  # Content only, with the stripped fields replaced.
  clean <- function(x) {
    if (inherits(x, "R6")) {
      # The non-function fields. An active binding is computed, not stored,
      # so it is no field.
      nms <- sort(setdiff(ls(x, all.names = TRUE), ".__enclos_env__"))
      nms <- nms[!vapply(nms, function(n) bindingIsActive(n, x), TRUE)]
      vals <- lapply(nms, function(n) get(n, envir = x))
      keep <- !vapply(vals, is.function, TRUE)
      return(clean(list(
        r6_class = class(x),
        fields = stats::setNames(vals[keep], nms[keep])
      )))
    }
    if (
      inherits(x, "POSIXt") &&
        length(x) &&
        !anyNA(x) &&
        all(as.numeric(x) == as.numeric(pinned_time))
    ) {
      return(list(pinned = as.numeric(x), class = class(x)))
    }
    if (inherits(x, "POSIXt") || inherits(x, "difftime")) {
      return("<TIME>")
    }
    if (inherits(x, "Workbook")) {
      return("<Workbook>")
    }
    if (is.function(x) || inherits(x, "formula")) {
      return(strip_chr(deparse(x)))
    }
    if (is.environment(x)) {
      return("<environment>")
    }
    if (typeof(x) == "externalptr") {
      return("<externalptr>")
    }
    if (is.list(x)) {
      at <- attributes(x)
      y <- lapply(unclass(x), clean)
      nm <- names(x)
      at$names <- NULL
      at$.internal.selfref <- NULL
      if (!length(at)) {
        return(list(list = y, names = nm))
      }
      return(list(list = y, names = nm, attributes = clean(at)))
    }
    if (is.character(x)) {
      at <- attributes(x)
      y <- strip_chr(unclass(x))
      attributes(y) <- if (is.null(at)) NULL else clean_atomic_attrs(at)
      return(y)
    }
    if (!is.null(attributes(x))) {
      attributes(x) <- clean_atomic_attrs(attributes(x))
    }
    return(x)
  }
  clean_atomic_attrs <- function(at) {
    for (k in names(at)) {
      v <- at[[k]]
      if (is.character(v)) {
        at[[k]] <- strip_chr(v)
      } else if (is.list(v) || is.environment(v) || is.function(v)) {
        at[[k]] <- clean(v)
      }
    }
    return(at)
  }

  # One call: its value, every printed line, and every condition text.
  run <- function(expr) {
    conds <- list()
    value <- NULL
    printed <- utils::capture.output(
      value <- withCallingHandlers(
        tryCatch(expr, error = function(e) {
          structure(list(error = conditionMessage(e)), class = "golden_error")
        }),
        warning = function(w) {
          conds[[length(conds) + 1L]] <<- c("warning", conditionMessage(w))
          invokeRestart("muffleWarning")
        },
        message = function(m) {
          conds[[length(conds) + 1L]] <<- c("message", conditionMessage(m))
          invokeRestart("muffleMessage")
        }
      )
    )
    errored <- inherits(value, "golden_error")
    return(list(
      raw = value,
      errored = errored,
      error = if (errored) strip_chr(value$error) else NULL,
      printed = strip_chr(printed),
      conditions = lapply(conds, strip_chr)
    ))
  }
  reach_fail <- function(tag, msg) {
    cat("REACH_FAIL", paste0(tag, ":"), msg, "\n")
    quit(status = 1L)
  }
  items <- list()
  put <- function(tag, x) {
    if (!is.null(items[[tag]])) {
      stop("duplicate item ", tag)
    }
    items[[tag]] <<- x
    return(invisible(NULL))
  }

  # ---- The fixture registry -----------------------------------------------
  # Every fixture goes in here with the outcome it MUST have: "ok" or
  # "error". Each recorded call names its fixture.
  registry <- list()
  produced <- character()
  reg <- function(tag, expect) {
    if (!is.null(registry[[tag]])) {
      stop("duplicate fixture ", tag)
    }
    registry[[tag]] <<- expect
    return(invisible(tag))
  }
  # Check one call against the outcome its fixture MUST have. An error is
  # never reach.
  check <- function(fx, it, nonempty) {
    exp <- registry[[fx]]
    if (is.null(exp)) {
      stop("call on an unregistered fixture ", fx)
    }
    if (identical(exp, "ok")) {
      if (it$errored) {
        reach_fail(fx, paste("errored:", it$error))
      }
      if (!isTRUE(nonempty)) {
        reach_fail(fx, "returned an empty output")
      }
    } else if (!it$errored || !nzchar(it$error)) {
      reach_fail(fx, "did not stop")
    }
    produced <<- c(produced, fx)
    return(invisible(NULL))
  }

  # ---- s3 ------------------------------------------------------------------
  # The files under a root, with their md5.
  snap <- function(root) {
    f <- sort(list.files(root, recursive = TRUE, all.files = TRUE))
    return(stats::setNames(unname(tools::md5sum(file.path(root, f))), f))
  }
  read_file <- function(path) {
    if (grepl("\\.qs2$", path)) {
      v <- tryCatch(
        qs2::qs_read(path, nthreads = 1L),
        error = function(e) paste("unreadable:", conditionMessage(e))
      )
      return(clean(v))
    }
    return(strip_chr(readLines(path, warn = FALSE)))
  }
  # The in-process dispatcher: each item runs through the real worker.
  inproc <- function(lenient = FALSE) {
    return(function(target, items, ...) {
      fn <- get(target$symbol, envir = ns)
      out <- lapply(items, function(it) {
        if (!lenient) {
          return(do.call(fn, it))
        }
        return(tryCatch(do.call(fn, it), error = function(e) NULL))
      })
      return(stats::setNames(out, names(items)))
    })
  }
  # One s3 call on one registered fixture. `dispatch` is "real", a
  # dispatcher function, or "inproc".
  run_s3 <- function(fx, plan, root, args, dispatch = "inproc") {
    log <- list()
    disp <- if (identical(dispatch, "real")) {
      real_batch_run
    } else if (identical(dispatch, "inproc")) {
      inproc()
    } else {
      dispatch
    }
    logged <- function(target, ...) {
      dots <- list(...)
      log[[length(log) + 1L]] <<- list(
        symbol = target$symbol,
        items = dots$items,
        n_workers = dots$n_workers
      )
      return(disp(target, ...))
    }
    before <- snap(root)
    set.seed(20261201L)
    it <- testthat::with_mocked_bindings(
      run(do.call(plan$s3_analyze, args)),
      .batch_run = logged,
      .package = "swereg"
    )
    after <- snap(root)
    changed <- names(after)[
      is.na(before[names(after)]) |
        after[names(after)] != before[names(after)]
    ]
    removed <- setdiff(names(before), names(after))
    files <- lapply(stats::setNames(changed, changed), function(f) {
      return(read_file(file.path(root, f)))
    })
    tag <- paste0("s3_", fx)
    put(paste0(tag, "__error"), list(error = it$error))
    put(paste0(tag, "__printed"), it$printed)
    put(paste0(tag, "__conditions"), it$conditions)
    put(paste0(tag, "__dispatched"), clean(log))
    put(paste0(tag, "__fields"), clean(plan))
    put(
      paste0(tag, "__files"),
      list(
        listing = names(after),
        written = files,
        removed = removed
      )
    )
    check(
      fx,
      it,
      length(plan$results_ett) > 0L || length(plan$results_enrollment) > 0L
    )
    return(invisible(it))
  }

  # The ttm truth fixture, through the real s1 and s2 (test-batch_s3_production.R).
  ttm_build <- function(root) {
    sk <- ttm_skeleton("A", n_persons = 2500L, seed = 2026L)
    dirs <- file.path(root, c("spec", "tteplan", "results", "meta"))
    for (d in dirs) {
      dir.create(d, recursive = TRUE, showWarnings = FALSE)
    }
    skel_path <- file.path(dirs[2], "skel_a.qs2")
    qs2::qs_save(sk, skel_path)
    ttm_write_spec(
      file.path(dirs[1], "spec_v001.yaml"),
      "ttmprod",
      "rd_age_continuous",
      admin = sk[, max(isoyearweek, na.rm = TRUE)]
    )
    plan <- swereg::tteplan_from_spec_and_registrystudy(
      study = list(skeleton_files = skel_path, data_meta_dir = dirs[4]),
      candidate_dir_spec = dirs[1],
      candidate_dir_tteplan = dirs[2],
      candidate_dir_results = dirs[3],
      spec_version = "v001",
      check_skeletons = FALSE
    )
    dev <- ttm_dev_path()
    invisible(utils::capture.output(suppressWarnings(suppressMessages({
      plan$s1_generate_enrollments_and_ipw(
        n_workers = 1L,
        swereg_dev_path = dev,
        check_skeletons = FALSE
      )
      plan$s2_generate_analysis_files_and_ipcw_pp(
        n_workers = 1L,
        swereg_dev_path = dev
      )
    }))))
    return(plan)
  }
  root <- new_root("cc36_ttm_")
  plan <- ttm_build(root)
  dev <- ttm_dev_path()
  run_s3(
    reg("ttm_real", "ok"),
    plan,
    root,
    list(n_workers = 1L, swereg_dev_path = dev),
    "real"
  )
  run_s3(reg("ttm_inproc", "ok"), plan, root, list(n_workers = 1L))
  eids <- unique(plan$ett$enrollment_id)
  run_s3(
    reg("ttm_enrollment_ids", "ok"),
    plan,
    root,
    list(enrollment_ids = eids[1L], n_workers = 1L)
  )
  run_s3(
    reg("ttm_ett_ids", "ok"),
    plan,
    root,
    list(ett_ids = plan$ett$ett_id[1L], n_workers = 1L)
  )
  run_s3(
    reg("ttm_both_ids", "ok"),
    plan,
    root,
    list(
      enrollment_ids = eids,
      ett_ids = rev(plan$ett$ett_id)[1L],
      n_workers = 1L
    )
  )
  run_s3(
    reg("ttm_bad_enrollment", "error"),
    plan,
    root,
    list(enrollment_ids = c(eids[1L], "nope"), n_workers = 1L)
  )
  run_s3(
    reg("ttm_bad_ett", "error"),
    plan,
    root,
    list(ett_ids = "ETT99999", n_workers = 1L)
  )
  run_s3(
    reg("ttm_n_workers_fraction", "error"),
    plan,
    root,
    list(n_workers = 2.5)
  )
  run_s3(reg("ttm_n_workers_zero", "error"), plan, root, list(n_workers = 0L))
  run_s3(
    reg("ttm_output_dir_missing", "error"),
    plan,
    root,
    list(output_dir = file.path(root, "nowhere"), n_workers = 1L)
  )
  # A real worker failure: every analysis file corrupted.
  afiles <- file.path(plan$dir_tteplan, unique(plan$ett$file_analysis))
  for (f in afiles[file.exists(afiles)]) {
    writeLines("this is not a qs2 file", f)
  }
  run_s3(
    reg("ttm_worker_failure", "error"),
    plan,
    root,
    list(n_workers = 1L, swereg_dev_path = dev),
    "real"
  )

  # The sparse-rule fixture, through the real s1 and s2 (helper-sparse_report.R).
  root <- new_root("cc36_spr_")
  sk <- spr_skeleton()
  dirs <- file.path(root, c("spec", "tteplan", "results", "meta"))
  for (d in dirs) {
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }
  skel_path <- file.path(dirs[2], SPR_SKELETON)
  qs2::qs_save(sk, skel_path)
  spec <- spr_report_spec(spr_report_rule())
  spec$admin_censoring_isoyearweek <- sk[, max(isoyearweek, na.rm = TRUE)]
  spr_write_spec(spec, dirs[1])
  plan <- swereg::tteplan_from_spec_and_registrystudy(
    study = list(skeleton_files = skel_path, data_meta_dir = dirs[4]),
    candidate_dir_spec = dirs[1],
    candidate_dir_tteplan = dirs[2],
    candidate_dir_results = dirs[3],
    spec_version = "v001",
    check_skeletons = FALSE
  )
  invisible(utils::capture.output(suppressWarnings(suppressMessages({
    plan$s1_generate_enrollments_and_ipw(
      n_workers = 1L,
      swereg_dev_path = dev,
      check_skeletons = FALSE
    )
    plan$s2_generate_analysis_files_and_ipcw_pp(
      n_workers = 1L,
      swereg_dev_path = dev
    )
  }))))
  run_s3(reg("spr", "ok"), plan, root, list(n_workers = 1L))
  # test-s3-feasibility.R: no ITT file for ETT00002, and a threshold.
  ett <- data.table::copy(plan$ett)
  ett[ett_id == "ETT00002", file_analysis_itt := NA_character_]
  plan$ett <- ett
  plan$spec$min_expected_events_per_arm_per_year <- 3
  run_s3(reg("spr_itt_missing", "ok"), plan, root, list(n_workers = 1L))
  plan$spec$rare_condition_rule$min_n <- 3L
  run_s3(reg("spr_stale_decision", "error"), plan, root, list(n_workers = 1L))

  # test-horizon-rule-s3.R: a thin tail, subgroups, two follow-ups.
  for (v in list(
    list("hz", 5, "proportional"),
    list("hz66_min0", 0, "person"),
    list("hz66_min5", 5, "person")
  )) {
    root <- new_root("cc36_hz_")
    plan <- .hz_build(root, min_events = v[[2L]], untrunc = v[[3L]])
    run_s3(
      reg(v[[1L]], "ok"),
      plan,
      root,
      list(output_dir = root, n_workers = 1L)
    )
  }
  root <- new_root("cc36_hz_")
  plan <- .hz_build(root, min_events = 0)
  ett <- data.table::copy(plan$ett)
  data.table::set(ett, j = "feasibility_horizon", value = c(TRUE, FALSE))
  plan$ett <- ett
  run_s3(
    reg("hz_feasibility_horizon", "ok"),
    plan,
    root,
    list(output_dir = root, n_workers = 1L)
  )
  root <- new_root("cc36_hz_")
  plan <- .hz_build(root)
  # (e): a failed horizon computation, propagated and then dropped.
  forced <- function(...) stop("__HZ_FORCED__")
  testthat::with_mocked_bindings(
    {
      run_s3(
        reg("hz_failed_item", "error"),
        plan,
        root,
        list(output_dir = root, n_workers = 1L)
      )
      plan <- .hz_build(root)
      run_s3(
        reg("hz_dropped_item", "error"),
        plan,
        root,
        list(output_dir = root, n_workers = 1L),
        inproc(lenient = TRUE)
      )
    },
    .tte_horizon_windows = forced,
    .package = "swereg"
  )
  plan <- .hz_build(root)
  plan$spec$min_expected_events_per_arm_per_year <- NULL
  run_s3(
    reg("hz_no_rule", "error"),
    plan,
    root,
    list(output_dir = root, n_workers = 1L)
  )
  plan <- .hz_build(root)
  run_s3(
    reg("hz_n_workers_fraction", "error"),
    plan,
    root,
    list(output_dir = root, n_workers = 1.5)
  )
  plan <- .hz_build(root)
  run_s3(
    reg("hz_sentinel", "error"),
    plan,
    root,
    list(output_dir = root, n_workers = 1L),
    function(...) stop("__HZ_DISPATCHED__")
  )

  # helper-horizon-subgroup.R: per-level decisions of a subgroup.
  root <- new_root("cc36_hl_")
  plan <- .hl_build(root)
  run_s3(reg("hl", "ok"), plan, root, list(output_dir = root, n_workers = 1L))

  # helper-feasibility_follow_up.R: a feasibility horizon, with and without
  # the spec key.
  for (key in c(TRUE, FALSE)) {
    root <- new_root("cc36_ff_")
    plan <- .ff_plan(.ff_spec(if (key) FF_W else NULL), root)
    dir <- file.path(root, "tteplan")
    .ff_write_files(plan, dir, .ff_panel())
    plan$output_dir <- dir
    tte_stamp_stages(plan)
    run_s3(
      reg(paste0("ff_key", key), "ok"),
      plan,
      root,
      list(output_dir = dir, n_workers = 1L)
    )
  }

  # test-ipcw_pp_options.R: the fake dispatcher, two settings.
  root <- new_root("cc36_ipo_")
  plan <- .ipo_spec_plan(root)
  tte_stamp_stages(plan)
  opts <- stats::setNames(
    list(.ipo_opts(FALSE, TRUE), .ipo_opts(TRUE, FALSE)),
    plan$ett$ett_id
  )
  run_s3(
    reg("ipo", "ok"),
    plan,
    root,
    list(output_dir = file.path(root, "out"), n_workers = 1L),
    .ipo_fake_batch_run(opts)
  )

  # test-s3_item_contract.R: the ETT items, captured, then a stop.
  root <- new_root("cc36_contract_")
  plan <- .contract_fixture_plan()
  run_s3(
    reg("contract_capture", "error"),
    plan,
    root,
    list(output_dir = root, n_workers = 2L),
    function(target, items, n_workers, ...) {
      if (!identical(target$symbol, ".s3_ett_worker")) {
        return(stats::setNames(vector("list", length(items)), names(items)))
      }
      stop("__SENTINEL_CAPTURE__")
    }
  )

  # test-pipeline_loud_failures.R: the dispatcher stops.
  root <- new_root("cc36_loud_")
  plan <- .fixture_plan()
  plan$spec$min_expected_events_per_arm_per_year <- 0
  plan$results_enrollment <- list("01" = list(table1_unweighted = "stub"))
  plan$results_ett <- list()
  run_s3(
    reg("loud_failure", "error"),
    plan,
    root,
    list(output_dir = root),
    function(...) stop("__SENTINEL_S3__")
  )

  # ---- The spec reader -----------------------------------------------------
  rec <- qs2::qs_read(rec_file)
  fixture_specs <- sort(list.files(
    file.path(test_root, "fixtures"),
    "\\.ya?ml$",
    recursive = TRUE
  ))
  inputs <- lapply(fixture_specs, function(f) {
    p <- file.path(test_root, "fixtures", f)
    return(list(
      base = basename(p),
      exists = TRUE,
      bytes = readBin(p, "raw", n = file.info(p)$size),
      tag = paste0("fixture_", gsub("[^A-Za-z0-9]+", "_", f))
    ))
  })
  for (k in seq_along(rec$read)) {
    x <- rec$read[[k]]
    x$tag <- sprintf("recorded_%03d", k)
    inputs[[length(inputs) + 1L]] <- x
  }
  for (x in inputs) {
    d <- file.path(rdir, x$tag)
    dir.create(d)
    path <- file.path(d, x$base)
    if (isTRUE(x$exists)) {
      writeBin(x$bytes, path)
    }
    via <- list(
      exported = function() swereg::tteplan_read_spec(path),
      direct = function() ns$.tte_read_spec(path)
    )
    outs <- lapply(via, function(f) run(f()))
    # The outcome the fixture MUST have is the outcome of the first call.
    # The two routes MUST agree.
    fx <- reg(
      paste0("read_", x$tag),
      if (outs$exported$errored) "error" else "ok"
    )
    for (v in names(via)) {
      it <- outs[[v]]
      put(
        paste0("read_", x$tag, "__", v),
        list(
          value = clean(if (it$errored) NULL else it$raw),
          error = it$error,
          printed = it$printed,
          conditions = it$conditions
        )
      )
      check(fx, it, is.list(it$raw) && length(it$raw) > 0L)
    }
  }
  # The fixtures that MUST be read, and the ones that MUST be refused.
  must <- c(
    read_fixture_check_spec_valid_spec_v001_yaml = "ok",
    read_fixture_spec_3x2x2_yaml = "ok",
    read_fixture_check_spec_duplicate_enrollment_id_spec_v001_yaml = "error",
    read_fixture_check_spec_read_error_spec_v001_yaml = "error",
    read_fixture_check_spec_retired_key_spec_v001_yaml = "error",
    read_fixture_check_spec_undeclared_key_spec_v001_yaml = "error",
    read_fixture_check_spec_unreadable_not_utf8_spec_v001_yaml = "error",
    read_fixture_check_spec_unreadable_yaml_spec_v001_yaml = "error"
  )
  for (k in names(must)) {
    if (!identical(registry[[k]], must[[k]])) {
      reach_fail(
        k,
        paste("expected", must[[k]], "got", registry[[k]] %||% "nothing")
      )
    }
  }

  # ---- The spec validator --------------------------------------------------
  for (k in seq_along(rec$val)) {
    x <- rec$val[[k]]
    sk <- if (data.table::is.data.table(x$skeleton)) {
      data.table::copy(x$skeleton)
    } else {
      x$skeleton
    }
    it <- withr::with_options(
      list(swereg.warn_prevalent_user = x$opt),
      run(tteplan_validate_spec(x$spec, sk, x$batch))
    )
    fx <- reg(sprintf("validate_%03d", k), if (it$errored) "error" else "ok")
    put(
      paste0(fx, "__out"),
      list(
        value = if (it$errored) NULL else clean(it$raw),
        error = it$error,
        printed = it$printed,
        conditions = it$conditions
      )
    )
    check(fx, it, isTRUE(it$raw) && length(it$conditions) > 0L)
  }
  val_text <- unlist(lapply(
    items[startsWith(names(items), "validate_")],
    function(z) c(unlist(z$conditions), z$error)
  ))
  for (needle in c(
    "prevalent users will enrol",
    "Spec validation passed",
    "Spec validation failed",
    "Spec validation: "
  )) {
    if (!any(grepl(needle, val_text, fixed = TRUE))) {
      reach_fail("validate", paste("no item holds", needle))
    }
  }
  n_by <- table(unlist(registry))
  cat("OUTCOMES ok", n_by[["ok"]], "error", n_by[["error"]], "\n")

  # ---- The structural assertion: every fixture produced its items --------
  if (!setequal(unique(produced), names(registry))) {
    reach_fail(
      "fixture_coverage",
      paste(
        "fixtures without an item:",
        paste(setdiff(names(registry), produced), collapse = ", ")
      )
    )
  }
  cat("FIXTURE_COVERAGE_OK", length(registry), "\n")

  # ---- Content check, then save -------------------------------------------
  for (n in names(items)) {
    it <- list(items[[n]])
    bad <- any(rapply(it, is.environment, how = "unlist")) ||
      any(rapply(it, function(z) typeof(z) == "externalptr", how = "unlist")) ||
      any(rapply(
        it,
        function(z) inherits(z, c("function", "formula")),
        how = "unlist"
      ))
    if (isTRUE(bad)) {
      stop(
        "item ",
        n,
        " holds an environment, a pointer, a function or a formula"
      )
    }
  }
  qs2::qs_save(list(items = items, registry = registry), out_file)
}

# ---- Three processes, then the verdict ------------------------------------
tmp <- tempfile("cc36_golden_p4_")
dir.create(tmp)
base_root <- file.path(tmp, "base")
dir.create(base_root)
st <- system2(
  "sh",
  c(
    "-c",
    shQuote(sprintf(
      "git -C %s archive 168b9a45 | tar -x -C %s",
      shQuote(repo),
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
rec_r <- script("recorder", recorder, "recorder(a[1], a[2], a[3])")
drv_r <- script("driver", driver, "driver(a[1], a[2], a[3], a[4])")
rscript <- file.path(R.home("bin"), "Rscript")
# Every process reads the helpers and the test files of the current tree, so
# the fixtures are the same and only the package code differs. The recorder
# runs the baseline package.
test_root <- file.path(current, "tests", "testthat")
rec_file <- file.path(tmp, "recorded.qs2")
st <- system2(
  rscript,
  c(
    shQuote(rec_r),
    shQuote(base_root),
    shQuote(test_root),
    shQuote(rec_file)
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
      shQuote(test_root),
      shQuote(rec_file),
      shQuote(out[[k]])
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
b <- b$items
n <- n$items
# The masks of earlier rounds MUST NOT appear in any saved item.
old_masks <- c("<CLOCK>", "<PID>", "<S1BASIS>", "<RUNTOKEN>")
mask_hits <- sum(vapply(
  c(b, n),
  function(it) {
    s <- unlist(rapply(
      list(it),
      function(z) z,
      classes = "character",
      how = "unlist"
    ))
    return(sum(vapply(
      old_masks,
      function(m) sum(grepl(m, s, fixed = TRUE)),
      0
    )))
  },
  0
))
cat("OLD_MASK_TOKENS", mask_hits, "\n")
# Reach of the run-id mock: the items of the current tree that hold a
# deterministic run id.
id_items <- sum(vapply(
  n,
  function(it) {
    s <- unlist(rapply(
      list(it),
      function(z) z,
      classes = "character",
      how = "unlist"
    ))
    return(any(grepl(":20260101T000000.000000.0.", s, fixed = TRUE)))
  },
  TRUE
))
cat("RUN_ID_ITEMS", id_items, "\n")
if (id_items == 0L) {
  quit(status = 1L)
}
if (mask_hits != 0) {
  quit(status = 1L)
}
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
pre <- sub("^(s3|read|validate)_.*$", "\\1", all_names)
cat("ITEMS", paste(names(table(pre)), table(pre), collapse = " "), "\n")
cat("GOLDEN_SAME", length(all_names), "\n")
