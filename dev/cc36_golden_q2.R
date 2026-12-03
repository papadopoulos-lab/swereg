# Usage: Rscript dev/cc36_golden_q2.R [<current tree>]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 2 of swereg #36 plan 2 splits the constructor of TTEDesign and
# rxpre2dup_read_design() into helpers. This script compares the outputs of
# baseline commit 62f2ba89 with the outputs of the current tree. Each tree runs
# the same driver in its own Rscript process.
#
# The recorded inputs. A recorder process loads a probe copy of the baseline
# tree and runs the 10 test files of the phase list. It wraps TTEDesign$new()
# and the reader. The wrapper saves the arguments at the start of every call,
# and records whether the call returned or stopped. For the reader it also
# copies the design file. An input that the wrapper cannot record stops the
# script. A failed, errored or skipped test stops the script. The total of
# passed expectations MUST be 601, the count of the same files on a clean copy
# of the baseline. Both drivers replay the same saved inputs, one entry per
# call. A replay MUST have the outcome that the call had in the tests.
#
# Worker processes. The probe copy adds one statement at the start of each
# target, of .batch_target() and of each batch target. The statement appends a
# line to a log in every process that runs the probe copy. The script stops if
# the test files dispatch a batch target that the probe does not know, or if a
# known batch target left no line from a worker process. The wrapper records
# calls in the recorder process only. The script stops if a target call in the
# log has no saved call: a call in a worker process, or a call that the wrapper
# did not see. The measured result is in the lines BATCH_TARGETS and
# WORKER_CALLS.
#
# The synthetic inputs. One fixture per branch of both targets. Each fixture is
# registered with the outcome it MUST have, "ok" or "error". An "ok" fixture
# checks the object or the table of its branch. An "error" fixture names its
# message. The driver asserts them in both trees.
#
# The recorded content.
#   - Every call: the visibility of its value, every printed line, and the
#     class and text of every condition.
#   - TTEDesign$new(): every non-function field, the private fields with
#     .schema_version, the class and the names of the object, the printed
#     output and return value of print(), and the result of check_version().
#   - rxpre2dup_read_design(): the table with its attributes, its key and its
#     indices.
#   - The names and formals of every TTEDesign method, the fields of the
#     generator, and the formals of the reader.
#
# No temp path and no timestamp is masked. Both drivers read the design files of
# the same directory, so the paths in the messages are equal. The script drops
# the .internal.selfref pointer of a data.table. It records any other external
# pointer as a marker, and a function as its text.
#
# The verdict is FIXTURE_COVERAGE_OK <n fixtures>, then GOLDEN_SAME <n items>
# and exit 0. A fixture that misses its outcome prints REACH_FAIL and exits 1.
# A differing item prints its name and exits 1.

args <- commandArgs(TRUE)
repo <- normalizePath(getwd())
current <- normalizePath(if (length(args) >= 1L) args[1] else repo)
expected_passed <- 601L

# ---- The recorder: the inputs of the phase test files ---------------------
recorder <- function(
  pkg_root,
  test_root,
  out_file,
  file_dir,
  log_file,
  batch_targets,
  n_expected
) {
  batch_targets <- strsplit(batch_targets, ",", fixed = TRUE)[[1L]]
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  setwd(dirname(dirname(test_root)))
  ns <- asNamespace("swereg")
  rec <- new.env()
  rec$calls <- list()
  rec$ok <- logical()
  rec$skipped <- character()
  assign(
    ".cc36_rec",
    function(kind, fm, env) {
      id <- length(rec$calls) + 1L
      r <- tryCatch(
        {
          a <- list()
          for (nm in fm) {
            if (!eval(call("missing", as.name(nm)), env)) {
              a[nm] <- list(get(nm, envir = env))
            }
          }
          x <- list(kind = kind, args = a)
          if (identical(kind, "reader") && file.exists(a$path)) {
            # One copy per file content.
            x$file <- paste0("rec_", unname(tools::md5sum(a$path)), ".xlsx")
            file.copy(a$path, file.path(file_dir, x$file), overwrite = TRUE)
            x$args$path <- NULL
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
      return(id)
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
  # A worker process has no .cc36_rec(), so the wrapper does nothing there.
  wrap <- function(f, kind) {
    body(f) <- bquote({
      if (exists(".cc36_rec", envir = globalenv(), inherits = FALSE)) {
        .cc36_id <- get(".cc36_rec", envir = globalenv())(
          .(kind),
          .(names(formals(f))),
          environment()
        )
        on.exit(get(".cc36_done", envir = globalenv())(
          .cc36_id,
          returnValue("cc36-abnormal")
        ))
      }
      .(body(f))
    })
    return(f)
  }
  f <- wrap(get("rxpre2dup_read_design", envir = ns), "reader")
  where <- list(ns)
  if ("package:swereg" %in% search()) {
    where <- c(where, list(as.environment("package:swereg")))
  }
  for (w in where) {
    if (exists("rxpre2dup_read_design", envir = w, inherits = FALSE)) {
      locked <- bindingIsLocked("rxpre2dup_read_design", w)
      if (locked) {
        unlockBinding("rxpre2dup_read_design", w)
      }
      assign("rxpre2dup_read_design", f, envir = w)
      if (locked) {
        lockBinding("rxpre2dup_read_design", w)
      }
    }
  }
  G <- ns$TTEDesign
  G$set(
    "public",
    "initialize",
    wrap(G$public_methods$initialize, "design"),
    overwrite = TRUE
  )
  files <- paste0(
    "test-",
    c(
      "tte_classes",
      "landmark-contract",
      "enrollment-schema-refusal",
      "schema-refusal",
      "landmark-migration",
      "subgroup_model_formula",
      "add_rxpre2dup",
      "rxpre2dup-multipack",
      "vignette-methods",
      "export_results_object"
    ),
    ".R"
  )
  Sys.setenv(NOT_CRAN = "true")
  total <- c(failed = 0L, errored = 0L, skipped = 0L, passed = 0L)
  for (f in files) {
    n0 <- length(rec$calls)
    res <- as.data.frame(suppressWarnings(suppressMessages(testthat::test_file(
      file.path(test_root, f),
      reporter = "silent"
    ))))
    new <- rec$calls[seq_along(rec$calls) > n0 & lengths(rec$calls) > 0L]
    kinds <- vapply(new, function(r) unserialize(r)$kind, "")
    cat(
      "RECORDED",
      f,
      "design",
      sum(kinds == "design"),
      "reader",
      sum(kinds == "reader"),
      "tests_errored",
      sum(res$error),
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
  if (length(rec$skipped)) {
    cat("RECORD_SKIPPED", unique(rec$skipped), sep = "\n  ")
    quit(status = 1L)
  }
  # The batch targets that the test files dispatch, then the target calls in
  # every process.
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
  kinds_all <- c("design", "reader")
  other <- pid != as.character(Sys.getpid())
  kinds <- c(kinds_all, batch_targets)
  n <- vapply(kinds, function(k) sum(what[other] == k), 1L)
  cat("WORKER_CALLS", paste(kinds, n), "\n")
  if (any(n[-seq_along(kinds_all)] == 0L)) {
    cat("WORKER_PROBE_NOT_REACHED\n")
    quit(status = 1L)
  }
  # Every target call in the log has a saved call. The wrapper saves calls in
  # this process only, so a call in a worker process has none.
  saved <- vapply(rec$calls, function(r) unserialize(r)$kind, "")
  n_log <- vapply(kinds_all, function(k) sum(what == k), 1L)
  n_rec <- vapply(kinds_all, function(k) sum(saved == k), 1L)
  if (!identical(n_log, n_rec)) {
    cat("RECORD_NOT_EVERY_CALL log", n_log, "saved", n_rec, "\n")
    quit(status = 1L)
  }
  # One entry per call. Two design files written in the same second can be the
  # same file, so a removal of duplicates would make the count unstable.
  out <- Map(function(r, ok) list(call = r, ok = ok), rec$calls, rec$ok)
  cat("RECORDED_CALLS", length(out), "\n")
  saveRDS(out, out_file)
}

# ---- The driver ------------------------------------------------------------
driver <- function(pkg_root, rec_file, out_file, file_dir) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  ns <- asNamespace("swereg")
  G <- ns$TTEDesign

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

  # One design: the object, then print() and check_version() on it.
  do_design <- function(
    tag,
    expect,
    a,
    must = NULL,
    check = NULL,
    it = run(do.call(G$new, a, quote = TRUE))
  ) {
    d <- it$value
    extra <- list(object = NULL)
    if (!it$errored) {
      pr <- run(d$print())
      cv <- run(d$check_version())
      if (!identical(pr$printed[1], "<TTEDesign>") || !isTRUE(cv$value)) {
        reach_fail(tag, "print() or check_version() did not run")
      }
      extra <- list(
        class = class(d),
        names = sort(ls(d, all.names = TRUE)),
        fields = clean(d),
        private = clean(d$.__enclos_env__$private),
        schema_version = d$.__enclos_env__$private$.schema_version,
        print = pr[c("visible", "errored", "printed", "conditions")],
        print_returned_self = identical(pr$value, d),
        check_version = cv[c(
          "value",
          "visible",
          "errored",
          "printed",
          "conditions"
        )]
      )
    }
    put(tag, expect, it, extra, must)
    if (!is.null(check) && !isTRUE(check(d, it))) {
      reach_fail(tag, "the object does not show the branch")
    }
    return(invisible(d))
  }
  # One read of a design file. `a` holds the arguments of the reader.
  do_reader <- function(
    tag,
    expect,
    a,
    must = NULL,
    check = NULL,
    it = run(do.call(ns$rxpre2dup_read_design, a, quote = TRUE))
  ) {
    d <- it$value
    extra <- list(table = NULL)
    if (!it$errored) {
      if (!data.table::is.data.table(d) || nrow(d) == 0L) {
        reach_fail(tag, "the reader returned no row")
      }
      extra <- list(
        table = clean(d),
        key = data.table::key(d),
        indices = data.table::indices(d, vectors = TRUE),
        index_attribute = attributes(attr(d, "index", exact = TRUE))
      )
    }
    put(tag, expect, it, extra, must)
    if (!is.null(check) && !isTRUE(check(d, it))) {
      reach_fail(tag, "the table does not show the branch")
    }
    return(invisible(NULL))
  }

  # ---- The recorded calls --------------------------------------------------
  rec <- readRDS(rec_file)
  for (k in seq_along(rec)) {
    r <- unserialize(rec[[k]]$call)
    expect <- if (rec[[k]]$ok) "ok" else "error"
    if (identical(r$kind, "design")) {
      do_design(sprintf("design_rec_%04d", k), expect, r$args)
    } else {
      a <- r$args
      if (!is.null(r$file)) {
        a <- c(list(path = file.path(file_dir, r$file)), a)
      }
      do_reader(sprintf("reader_rec_%04d", k), expect, a)
    }
  }

  # ---- The synthetic inputs of TTEDesign$new() -----------------------------
  base_args <- function(...) {
    a <- list(
      treatment_var = "tx",
      outcome_vars = c("death", "hosp"),
      confounder_vars = c("age", "edu"),
      follow_up_time = 156L
    )
    new <- list(...)
    for (n in names(new)) {
      a[n] <- list(new[[n]])
    }
    return(a)
  }
  ds <- function(tag, a, check) {
    do_design(paste0("design_syn_", tag), "ok", a, NULL, check)
    return(invisible(NULL))
  }
  dbad <- function(tag, a, must, check = NULL) {
    do_design(paste0("design_syn_", tag), "error", a, must, check)
    return(invisible(NULL))
  }
  # The printed lines hold this text.
  shows <- function(d, text) {
    return(any(grepl(text, utils::capture.output(d$print()), fixed = TRUE)))
  }
  warned <- function(it, text) {
    return(any(vapply(
      it$conditions,
      function(x) "warning" %in% x$class && grepl(text, x$text, fixed = TRUE),
      TRUE
    )))
  }
  ds("minimal", base_args(), function(d, it) {
    identical(d$person_id_var, "id") &&
      identical(d$period_width, 4L) &&
      is.null(d$observed_var) &&
      shows(d, "Person ID: id") &&
      !shows(d, "Eligibility:") &&
      !shows(d, "Time-varying") &&
      !shows(d, "Observation:")
  })
  ds(
    "full",
    base_args(
      person_id_var = "lopnr",
      id_var = "trial_id",
      subgroup_vars = "age",
      tstart_var = "t0",
      tstop_var = "t1",
      time_treatment_var = "tv",
      eligible_var = "elig",
      observed_var = list(column = "rd_observed"),
      intervention_tolerance_weeks = 4,
      comparator_tolerance_weeks = 8,
      admin_censor_isoyearweek = "2023-52",
      period_width = 2
    ),
    function(d, it) {
      identical(d$subgroup_vars, "age") &&
        identical(d$period_width, 2L) &&
        identical(d$comparator_tolerance_weeks, 8L) &&
        identical(d$admin_censor_isoyearweek, "2023-52") &&
        shows(d, "Observation: column rd_observed") &&
        shows(d, "Eligibility: elig") &&
        shows(d, "Time-varying treatment: tv")
    }
  )
  ds("person_id_null", base_args(person_id_var = NULL), function(d, it) {
    is.null(d$person_id_var) && !shows(d, "Person ID:")
  })
  ds(
    "sentinel",
    base_args(observed_var = list(sentinel = "row_presence")),
    function(d, it) shows(d, "Observation: sentinel row_presence")
  )
  ds(
    "observed_normalised",
    base_args(observed_var = ns$.tte_observed_var(list(column = "c"))),
    function(d, it) identical(d$observed_var$column, "c")
  )
  ds(
    "tolerance_null",
    base_args(
      intervention_tolerance_weeks = NULL,
      comparator_tolerance_weeks = NULL
    ),
    function(d, it) identical(d$intervention_tolerance_weeks, 0L)
  )
  ds("admin_var", base_args(admin_censor_var = "ac"), function(d, it) {
    identical(d$admin_censor_var, "ac")
  })
  ds("no_confounders", base_args(confounder_vars = NULL), function(d, it) {
    is.null(d$confounder_vars)
  })
  ds("follow_up_fraction", base_args(follow_up_time = 1.9), function(d, it) {
    identical(d$follow_up_time, 1L)
  })
  ds("follow_up_huge", base_args(follow_up_time = 3e9), function(d, it) {
    is.na(d$follow_up_time) && warned(it, "NAs introduced by coercion")
  })
  ds("follow_up_text", base_args(follow_up_time = "abc"), function(d, it) {
    is.na(d$follow_up_time) && warned(it, "NAs introduced by coercion")
  })
  # Every refusal, in the order of the checks. `broken` holds the arguments
  # that break one rule, and `text` its message.
  two <- c("a", "b")
  rules <- list(
    person_id = list(
      list(person_id_var = two),
      "person_id_var must be length 1 or NULL"
    ),
    id = list(list(id_var = two), "id_var must be length 1"),
    treatment = list(list(treatment_var = two), "treatment_var must be length 1"),
    outcome = list(
      list(outcome_vars = character()),
      "outcome_vars cannot be empty"
    ),
    follow_up = list(
      list(follow_up_time = 0L),
      "follow_up_time must be a positive integer"
    ),
    tstart = list(list(tstart_var = two), "tstart_var must be length 1"),
    tstop = list(list(tstop_var = two), "tstop_var must be length 1"),
    time_treatment = list(
      list(time_treatment_var = two),
      "time_treatment_var must be length 1 or NULL"
    ),
    eligible = list(
      list(eligible_var = two),
      "eligible_var must be length 1 or NULL"
    ),
    observed = list(
      list(observed_var = list(a = 1)),
      "observed_var has unknown key(s): a"
    ),
    tol_int = list(
      list(intervention_tolerance_weeks = -1L),
      "intervention_tolerance_weeks must be a single whole number"
    ),
    tol_comp = list(
      list(comparator_tolerance_weeks = 2.5),
      "comparator_tolerance_weeks must be a single whole number"
    ),
    admin_var = list(
      list(admin_censor_var = two),
      "admin_censor_var must be length 1 or NULL"
    ),
    admin_week = list(
      list(admin_censor_isoyearweek = two),
      "admin_censor_isoyearweek must be length 1 or NULL"
    ),
    admin_both = list(
      list(admin_censor_var = "x", admin_censor_isoyearweek = "2023-52"),
      "admin_censor_var and admin_censor_isoyearweek are mutually exclusive"
    ),
    period_width = list(
      list(period_width = 0),
      "period_width must be a positive integer"
    ),
    entry_name = list(
      list(confounder_vars = ".tte_entry__x"),
      "A confounder name MUST NOT start with"
    )
  )
  for (k in seq_along(rules)) {
    dbad(
      paste0("rule_", names(rules)[k]),
      do.call(base_args, rules[[k]][[1L]]),
      rules[[k]][[2L]]
    )
    # A call that breaks this rule and every later rule: this rule stops it.
    # A later rule never replaces an argument that an earlier rule set.
    a <- list()
    for (j in rev(seq(k, length(rules)))) {
      a[names(rules[[j]][[1L]])] <- rules[[j]][[1L]]
    }
    dbad(
      paste0("order_", names(rules)[k]),
      do.call(base_args, a),
      rules[[k]][[2L]]
    )
  }
  # Other values that the same rules refuse.
  for (nm in c("id_var", "treatment_var", "tstart_var", "tstop_var")) {
    a <- base_args()
    a[nm] <- list(NULL)
    dbad(paste0("null_", nm), a, paste(nm, "must be length 1"))
  }
  for (nm in c(
    "person_id_var",
    "time_treatment_var",
    "eligible_var",
    "admin_censor_var",
    "admin_censor_isoyearweek"
  )) {
    a <- base_args()
    a[[nm]] <- character()
    dbad(paste0("empty_", nm), a, paste(nm, "must be length 1 or NULL"))
  }
  fu <- list(neg = -1L, two = c(1L, 2L), none = NULL)
  for (k in names(fu)) {
    dbad(
      paste0("follow_up_", k),
      base_args(follow_up_time = fu[[k]]),
      "follow_up_time must be a positive integer"
    )
  }
  pw <- list(two = c(1L, 2L), none = NULL, text = "4", neg = -4L, frac = 1.5)
  for (k in names(pw)) {
    dbad(
      paste0("period_width_", k),
      base_args(period_width = pw[[k]]),
      "period_width must be a positive integer"
    )
  }
  na_text <- "missing value where TRUE/FALSE needed"
  dbad("follow_up_na", base_args(follow_up_time = NA), na_text)
  dbad("period_width_na", base_args(period_width = NA_integer_), na_text)
  dbad(
    "period_width_huge",
    base_args(period_width = 3e9),
    na_text,
    function(d, it) warned(it, "NAs introduced by coercion")
  )
  # A missing argument stops with the name of that argument.
  for (nm in names(base_args())) {
    a <- base_args()
    a[[nm]] <- NULL
    dbad(paste0("missing_", nm), a, nm)
  }
  dbad("missing_all", list(), "treatment_var")
  do_design(
    "design_syn_argument_stops",
    "error",
    NULL,
    "boom",
    it = run(G$new(
      treatment_var = "tx",
      outcome_vars = stop("boom"),
      confounder_vars = "age",
      follow_up_time = 1L
    ))
  )
  dbad("unused_argument", base_args(nonsense = 1), "unused argument")
  # check_version() on each kind of saved version.
  versions <- list(none = NULL, v2 = 2L, v3 = 3L, v99 = 99L)
  for (k in names(versions)) {
    d <- do.call(G$new, base_args())
    assign(".schema_version", versions[[k]], envir = d$.__enclos_env__$private)
    it <- run(d$check_version())
    expect <- if (k %in% c("none", "v2")) "error" else "ok"
    put(
      paste0("design_syn_version_", k),
      expect,
      it,
      list(value = it$value),
      if (expect == "error") "landmark in swereg 26.9.0"
    )
  }

  # ---- The synthetic inputs of rxpre2dup_read_design() ---------------------
  rows_of <- function(...) {
    d <- data.frame(
      atc = "C10AA01",
      produkt = "Simvastatin X",
      lnmn = "Simvastatin X 20 mg",
      pack_ddd = 30,
      form = "tablet",
      dur_min = 20,
      dur_usual = 30,
      dur_max = 60,
      status = "approved",
      source = "FASS",
      note = "n",
      stringsAsFactors = FALSE
    )
    new <- list(...)
    n <- max(1L, lengths(new))
    d <- d[rep(1L, n), ]
    rownames(d) <- NULL
    for (nm in names(new)) {
      d[[nm]] <- new[[nm]]
    }
    return(d)
  }
  lnmn3 <- paste("Simvastatin X", c(20, 40, 80), "mg")
  # The driver of the baseline tree writes each file. The driver of the current
  # tree reads the same file. `cells` holds list(value, column, sheet row).
  file_of <- function(tag, rows, cells = list(), sheet = "packages") {
    path <- file.path(file_dir, paste0("syn_", tag, ".xlsx"))
    if (!file.exists(path)) {
      wb <- openxlsx::createWorkbook()
      openxlsx::addWorksheet(wb, sheet)
      openxlsx::writeData(wb, sheet, rows)
      for (cl in cells) {
        openxlsx::writeData(
          wb,
          sheet,
          cl[[1L]],
          startCol = cl[[2L]],
          startRow = cl[[3L]]
        )
      }
      openxlsx::saveWorkbook(wb, path)
    }
    return(path)
  }
  rs <- function(tag, rows, check, cells = list(), ...) {
    do_reader(
      paste0("reader_syn_", tag),
      "ok",
      list(path = file_of(tag, rows, cells), ...),
      NULL,
      check
    )
    return(invisible(NULL))
  }
  rbad <- function(tag, rows, must, cells = list(), ...) {
    do_reader(
      paste0("reader_syn_", tag),
      "error",
      list(path = file_of(tag, rows, cells), ...),
      must
    )
    return(invisible(NULL))
  }
  row_count <- function(n) {
    return(function(d, it) nrow(d) == n && !"design_date" %in% names(d))
  }
  # ---- Files without design dates ------------------------------------------
  rs("one_row", rows_of(), row_count(1L))
  rs("as_of_null", rows_of(), row_count(1L), as_of = NULL)
  rs("three_rows", rows_of(lnmn = lnmn3), row_count(3L))
  rs(
    "column_order_and_extra",
    cbind(rows_of(lnmn = lnmn3)[, 11:1], other = 1:3),
    function(d, it) identical(names(d)[2L], "atc") && ncol(d) == 14L
  )
  rs(
    "empty_optional",
    rows_of(source = NA_character_, note = NA_character_),
    function(d, it) is.character(d$source) && is.na(d$source)
  )
  rs(
    "some_optional",
    rows_of(lnmn = lnmn3, note = c("a", NA, "c")),
    function(d, it) identical(is.na(d$note), c(FALSE, TRUE, FALSE))
  )
  rs(
    "both_statuses",
    rows_of(lnmn = lnmn3, status = c("auto", "approved", "auto")),
    row_count(3L)
  )
  rs("equal_durations", rows_of(dur_min = 30, dur_max = 30), row_count(1L))
  rs("apart_0.01", rows_of(pack_ddd = c(39.99, 40)), row_count(2L))
  rs(
    "same_lnmn_other_produkt",
    rows_of(produkt = c("A", "B")),
    row_count(2L)
  )
  # One rule broken, or an earlier rule broken with a later one.
  for (nm in names(rows_of())) {
    d <- rows_of()
    d[[nm]] <- NULL
    rbad(
      paste0("missing_", nm),
      d,
      paste0("is missing these columns: ", nm, ".")
    )
  }
  rbad(
    "missing_three",
    rows_of()[, -(1:3)],
    "is missing these columns: atc, produkt, lnmn."
  )
  text_cols <- c("atc", "produkt", "lnmn", "form", "status", "source", "note")
  for (nm in text_cols) {
    d <- rows_of(lnmn = lnmn3)
    d[[nm]] <- c(1, NA, 3)
    rbad(
      paste0("number_in_", nm),
      d,
      paste0("sheet row 2, 4: column ", nm, " MUST hold text.")
    )
  }
  for (nm in setdiff(text_cols, c("source", "note"))) {
    d <- rows_of(lnmn = lnmn3)
    d[[nm]][2L] <- NA
    rbad(paste0("na_", nm), d, paste0("sheet row 3: column ", nm, " is empty."))
    d <- rows_of(lnmn = lnmn3)
    d[[nm]][3L] <- "  "
    rbad(
      paste0("blank_", nm),
      d,
      paste0("sheet row 4: column ", nm, " is empty.")
    )
    d <- rows_of(lnmn = lnmn3)
    d[[nm]] <- NA_character_
    rbad(
      paste0("no_value_", nm),
      d,
      paste0("sheet row 2, 3, 4: column ", nm, " is empty.")
    )
  }
  for (nm in c("pack_ddd", "dur_min", "dur_usual", "dur_max")) {
    positive <- paste0(nm, " MUST be a number greater than 0.")
    for (v in c(0, -1, NA)) {
      d <- rows_of(lnmn = lnmn3)
      d[[nm]][2L] <- v
      rbad(paste0("bad_", nm, "_", v), d, paste0("sheet row 3: ", positive))
    }
    d <- rows_of(lnmn = lnmn3)
    d[[nm]] <- NA_real_
    rbad(paste0("no_value_", nm), d, paste0("sheet row 2, 3, 4: ", positive))
    d <- rows_of(lnmn = lnmn3)
    j <- match(nm, names(d))
    rbad(
      paste0("text_in_", nm),
      d,
      paste0("sheet row 3, 4: column ", nm, " MUST hold numbers."),
      cells = list(list("12a", j, 3L), list("12", j, 4L))
    )
  }
  rbad(
    "min_over_usual",
    rows_of(dur_min = 40),
    "sheet row 2: dur_min <= dur_usual <= dur_max MUST hold."
  )
  rbad(
    "usual_over_max",
    rows_of(dur_usual = 70),
    "sheet row 2: dur_min <= dur_usual <= dur_max MUST hold."
  )
  rbad(
    "status",
    rows_of(lnmn = lnmn3, status = c("auto", "x", "Approved")),
    "sheet row 3, 4: status MUST be 'auto' or 'approved'."
  )
  dup <- "two rows with the same atc, produkt and lnmn MUST have values"
  rbad(
    "duplicate",
    rows_of(lnmn = c("a", " A "), pack_ddd = c(30, 30.005)),
    paste("sheet row 2, 3:", dup)
  )
  rbad(
    "duplicate_unsorted",
    rows_of(
      lnmn = c("a", "b", "a", "a"),
      pack_ddd = c(30, 30, 50, 30.005)
    ),
    paste("sheet row 2, 5:", dup)
  )
  # Several rules broken in one file. The first rule in the code order stops.
  d <- rows_of(lnmn = c("a", "a"), status = "x", dur_min = 100)
  rbad("order_durations", d, "dur_min <= dur_usual <= dur_max")
  d$pack_ddd <- 0
  rbad("order_positive", d, "pack_ddd MUST be a number greater than 0")
  d$form <- NA_character_
  rbad("order_empty", d, "column form is empty")
  rbad(
    "order_numbers",
    d,
    "column dur_max MUST hold numbers",
    cells = list(list("x", 8L, 2L))
  )
  d$note <- 1
  rbad(
    "order_text",
    d,
    "column note MUST hold text",
    cells = list(list("x", 8L, 2L))
  )
  # ---- Files with design dates ----------------------------------------------
  dated <- function(date, ...) {
    d <- rows_of(...)
    d$design_date <- date
    return(d)
  }
  has_dates <- function(dates) {
    return(function(d, it) identical(d$design_date, as.Date(dates)))
  }
  two_dates <- rbind(dated("2026-01-01"), dated("2026-06-01", dur_usual = 28))
  rs("dated_one", dated("2026-01-01"), has_dates("2026-01-01"))
  rs("dated_latest", two_dates, has_dates("2026-06-01"))
  as_ofs <- list(
    text = "2026-01-01",
    date = as.Date("2026-03-15"),
    posix = as.POSIXct("2026-03-15 12:00:00", tz = "UTC"),
    slash = "2026/03/15"
  )
  for (k in names(as_ofs)) {
    rs(
      paste0("dated_as_of_", k),
      two_dates,
      has_dates("2026-01-01"),
      as_of = as_ofs[[k]]
    )
  }
  rs("dated_as_of_late", two_dates, has_dates("2026-06-01"), as_of = "2027-01-01")
  rs(
    "dated_two_atc",
    rbind(
      dated("2026-01-01"),
      dated("2026-01-01", atc = "C10AA05"),
      dated("2026-06-01", dur_usual = 28)
    ),
    function(d, it) identical(d$atc, c("C10AA05", "C10AA01"))
  )
  # A broken row of an older date is dropped before the row checks.
  rs(
    "dated_old_broken",
    rbind(
      dated("2026-01-01", status = "x", dur_min = 100),
      dated("2026-06-01")
    ),
    has_dates("2026-06-01")
  )
  rs(
    "dated_old_text_cell",
    rbind(dated("2026-01-01"), dated("2026-06-01")),
    has_dates("2026-06-01"),
    cells = list(list("30x", 4L, 2L))
  )
  rs(
    "dated_extra_column",
    cbind(two_dates, other = c("a", "b")),
    has_dates("2026-06-01")
  )
  rbad(
    "dated_kept_text_cell",
    rbind(dated("2026-01-01"), dated("2026-06-01")),
    "sheet row 3: column pack_ddd MUST hold numbers.",
    cells = list(list("30x", 4L, 3L))
  )
  rbad(
    "dated_original_row",
    rbind(dated("2026-01-01"), dated("2026-06-01", dur_min = 100)),
    "sheet row 3: dur_min <= dur_usual <= dur_max MUST hold."
  )
  rbad(
    "dated_duplicate",
    rbind(
      dated("2026-01-01"),
      dated("2026-06-01"),
      dated("2026-06-01", pack_ddd = 30.005)
    ),
    paste("sheet row 3, 4:", dup)
  )
  rbad(
    "dated_before_all",
    two_dates,
    "has no row with design_date on or before 2025-12-31.",
    as_of = "2025-12-31"
  )
  rbad("dated_no_row", two_dates[0L, ], "has no data row.")
  rbad(
    "dated_no_row_as_of",
    two_dates[0L, ],
    "has no row with design_date on or before 2026-01-01.",
    as_of = "2026-01-01"
  )
  rbad(
    "dated_excel_dates",
    dated(as.Date(c("2026-01-01", "2026-06-01")), lnmn = lnmn3[1:2]),
    "sheet row 2, 3: column design_date MUST hold text."
  )
  rbad(
    "dated_malformed",
    dated(
      c("2026-01-01", "2026-1-05", "2026-02-30", "20260101", NA),
      lnmn = paste("x", 1:5)
    ),
    "sheet row 3, 4, 5, 6: design_date MUST hold a date as text YYYY-MM-DD."
  )
  rbad(
    "dated_no_value",
    dated(NA_character_, lnmn = lnmn3),
    "sheet row 2, 3, 4: design_date MUST hold a date as text YYYY-MM-DD."
  )
  rbad(
    "dated_one_excel_date",
    dated("2026-01-01", lnmn = lnmn3[1:2]),
    "sheet row 3: design_date MUST hold a date as text YYYY-MM-DD.",
    cells = list(list(as.Date("2026-01-01"), 12L, 3L))
  )
  rbad(
    "dated_empty_atc",
    dated("2026-01-01", lnmn = lnmn3, atc = c("a", NA, "c")),
    "column atc is empty"
  )
  # ---- The arguments ---------------------------------------------------------
  bad_as_of <- list(
    text = "not a date",
    two = c("2026-01-01", "2026-06-01"),
    na = NA,
    none = character(),
    list = list("2026-01-01", 1),
    "function" = mean,
    month = "2026-13-45"
  )
  for (k in names(bad_as_of)) {
    rbad(
      paste0("as_of_", k),
      two_dates,
      "as_of MUST be NULL or one date that as.Date() reads.",
      as_of = bad_as_of[[k]]
    )
  }
  rbad(
    "as_of_no_dates",
    rows_of(),
    "as_of MUST be NULL, because the design file",
    as_of = "2026-01-01"
  )
  # The check of as_of stops before the file is read.
  bad <- function(tag, must, ...) {
    do_reader(paste0("reader_syn_", tag), "error", list(...), must)
    return(invisible(NULL))
  }
  nowhere <- file.path(file_dir, "syn_nowhere.xlsx")
  unreadable <- "Cannot read the sheet 'packages' of the design file "
  bad(
    "as_of_before_read",
    "as_of MUST be NULL or one date",
    path = nowhere,
    as_of = "x"
  )
  bad("no_file", paste0(unreadable, nowhere, ": "), path = nowhere)
  bad(
    "no_sheet",
    unreadable,
    path = file_of("no_sheet", rows_of(), sheet = "other")
  )
  not_xlsx <- file.path(file_dir, "syn_not_xlsx.xlsx")
  if (!file.exists(not_xlsx)) {
    writeLines("not a workbook", not_xlsx)
  }
  bad("not_xlsx", unreadable, path = not_xlsx)
  bad("path_null", unreadable, path = NULL)
  bad("path_number", unreadable, path = 1)
  bad("path_missing", "path")
  bad("path_missing_as_of", "path", as_of = "2026-01-01")
  # The message of the refusal evaluates `path` again.
  do_reader(
    "reader_syn_path_stops",
    "error",
    NULL,
    "boom",
    it = run(ns$rxpre2dup_read_design(path = stop("boom")))
  )
  do_reader(
    "reader_syn_as_of_stops",
    "error",
    NULL,
    "boom",
    it = run(ns$rxpre2dup_read_design(nowhere, as_of = stop("boom")))
  )
  bad("no_row", "is missing these columns", path = file_of(
    "no_row",
    rows_of()[0L, 1:3]
  ))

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
  items$reader_formals <- fm(ns$rxpre2dup_read_design)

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
tmp <- tempfile("cc36_golden_q2_")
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
# .cc36_log() is in a file of the probe copy, so that a worker process that
# loads the probe copy has it. It writes each line as one string. Two items in
# one cat() call reach the log as two writes, and the writes of two processes
# then interleave.
cat(
  "",
  ".cc36_log <- function(kind) {",
  sprintf(
    "  cat(paste0(Sys.getpid(), \" \", kind, \"\\n\"), file = %s, append = TRUE)",
    deparse(log_file)
  ),
  "}",
  file = file.path(probe_root, "R", "default_n_workers.R"),
  sep = "\n",
  append = TRUE
)
probe("r6_ttedesign.R", "    initialize = function(", ".cc36_log('design')")
probe(
  "add_rxpre2dup.R",
  "rxpre2dup_read_design <- function(path, as_of = NULL) {",
  ".cc36_log('reader')"
)
probe(
  "batch_adapter.R",
  ".batch_target <- function(package, symbol, version = NULL) {",
  ".cc36_log(paste('target', symbol))"
)
# The batch targets of the listed test files, with the file that holds each.
# The listed test files dispatch none: measured, BATCH_TARGETS is empty.
batch_targets <- stats::setNames(character(), character())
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
rec_r <- script(
  "recorder",
  recorder,
  "recorder(a[1], a[2], a[3], a[4], a[5], a[6], a[7])"
)
drv_r <- script("driver", driver, "driver(a[1], a[2], a[3], a[4])")
rscript <- file.path(R.home("bin"), "Rscript")
# Every process reads the test files of the current tree, so the fixtures are
# the same and only the package code differs. The recorder runs the probe copy
# of the baseline package.
test_root <- file.path(current, "tests", "testthat")
rec_file <- file.path(tmp, "recorded.rds")
# The design files that both drivers read.
file_dir <- file.path(tmp, "files")
dir.create(file_dir)
st <- system2(
  rscript,
  c(
    shQuote(rec_r),
    shQuote(probe_root),
    shQuote(test_root),
    shQuote(rec_file),
    shQuote(file_dir),
    shQuote(log_file),
    shQuote(paste(names(batch_targets), collapse = ",")),
    expected_passed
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
      shQuote(file_dir)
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
kinds <- c("design_rec", "design_syn", "reader_rec", "reader_syn")
pre <- sub(
  paste0("^(", paste(kinds, collapse = "|"), ")_.*$"),
  "\\1",
  all_names
)
pre[!pre %in% kinds] <- "class"
cat("ITEMS", paste(names(table(pre)), table(pre), collapse = " "), "\n")
cat("GOLDEN_SAME", length(all_names), "\n")
