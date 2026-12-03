# Usage: Rscript dev/cc36_golden_q1.R [<current tree>]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 1 of swereg #36 plan 2 splits .plan_print_spec_summary() and the
# add_one_ett() method of TTEPlan into helpers. This script compares the
# outputs of baseline commit 62f2ba89 with the outputs of the current tree.
# Each tree runs the same driver in its own Rscript process.
#
# The recorded inputs. A recorder process loads a probe copy of the baseline
# tree and runs the 17 test files of the phase list. It wraps both targets. The
# wrapper serialises the arguments and the plan at the start of every call, and
# records whether the call returned or stopped. An input that the wrapper
# cannot record stops the script. A failed, errored or skipped test stops the
# script. The total of passed expectations MUST be 1893, the count of the same
# files on a clean copy of the baseline. Both drivers replay the same saved
# inputs, one entry per distinct input. A replay MUST have the outcome that the
# call had in the tests.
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
# registered with the outcome it MUST have, "ok" or "error". An "ok" fixture of
# the printer names lines that it MUST print, or MUST NOT print. An "ok"
# fixture of add_one_ett() checks the row of its branch. An "error" fixture
# names its message. The driver asserts them in both trees.
#
# The recorded content.
#   - Both targets: the return value and its visibility, every printed line,
#     and the class and text of every condition.
#   - .plan_print_spec_summary(): the fields of the plan after the call.
#   - add_one_ett(): whether the return value is the plan itself, the `ett`
#     table, and every other non-function field of the plan. Also the `ett`
#     table that the plan held before the call.
#   - The names and formals of every TTEPlan method, and the formals of the
#     printer.
#
# Nothing is masked: every timestamp and path is part of a saved input.
#
# The verdict is FIXTURE_COVERAGE_OK <n fixtures>, then GOLDEN_SAME <n items>
# and exit 0. A fixture that misses its outcome prints REACH_FAIL and exits 1.
# A differing item prints its name and exits 1.

args <- commandArgs(TRUE)
repo <- normalizePath(getwd())
current <- normalizePath(if (length(args) >= 1L) args[1] else repo)
expected_passed <- 1893L

# ---- The recorder: the inputs of the phase test files ---------------------
recorder <- function(
  pkg_root,
  test_root,
  out_file,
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
  # The non-function, non-active bindings of an environment.
  data_bindings <- function(env) {
    nm <- sort(ls(env, all.names = TRUE))
    nm <- nm[!vapply(nm, function(n) bindingIsActive(n, env), TRUE)]
    nm <- nm[!vapply(nm, function(n) is.function(get(n, envir = env)), TRUE)]
    return(mget(setdiff(nm, ".__enclos_env__"), envir = env))
  }
  plan_state <- function(p) {
    if (!inherits(p, "TTEPlan")) {
      return(list(r6 = FALSE, value = p))
    }
    return(list(
      r6 = TRUE,
      public = data_bindings(p),
      private = data_bindings(p$.__enclos_env__$private)
    ))
  }
  assign(
    ".cc36_rec",
    function(kind, fm, env) {
      id <- length(rec$calls) + 1L
      r <- tryCatch(
        {
          if (identical(kind, "print")) {
            x <- list(kind = kind, plan = plan_state(get("plan", envir = env)))
          } else {
            a <- list()
            for (nm in fm) {
              if (!eval(call("missing", as.name(nm)), env)) {
                a[nm] <- list(get(nm, envir = env))
              }
            }
            x <- list(
              kind = kind,
              plan = plan_state(get("self", envir = env)),
              args = a
            )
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
  f <- wrap(get(".plan_print_spec_summary", envir = ns), "print")
  where <- list(ns)
  if ("package:swereg" %in% search()) {
    where <- c(where, list(as.environment("package:swereg")))
  }
  for (w in where) {
    if (exists(".plan_print_spec_summary", envir = w, inherits = FALSE)) {
      locked <- bindingIsLocked(".plan_print_spec_summary", w)
      if (locked) {
        unlockBinding(".plan_print_spec_summary", w)
      }
      assign(".plan_print_spec_summary", f, envir = w)
      if (locked) {
        lockBinding(".plan_print_spec_summary", w)
      }
    }
  }
  G <- ns$TTEPlan
  G$set(
    "public",
    "add_one_ett",
    wrap(G$public_methods$add_one_ett, "add"),
    overwrite = TRUE
  )
  files <- paste0(
    "test-",
    c(
      "tteplan-global-inclusion-rendering",
      "export_tables_accessor_parity",
      "isoyear-range",
      "spec-summary-rule-and-models",
      "spec-summary-horizons",
      "comparator-ratio-direction",
      "comparator-draw-naming",
      "follow-up-only-enrollments",
      "horizon-rule-spec",
      "horizon-exempt",
      "feasibility-follow-up",
      "s1b-sparse-rule",
      "stage-outputs-s0-to-s3",
      "tte_spec",
      "landmark-contract",
      "target-checklist-item8-counts",
      "target-checklist-item8-reclassification"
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
      "print",
      sum(kinds == "print"),
      "add",
      sum(kinds == "add"),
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
  kinds_all <- c("print", "add")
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
  # One entry per distinct input. Two serialisations of the same input can
  # differ in the bytes of an environment, so the key is the hash of the
  # unserialised content.
  keys <- vapply(rec$calls, function(r) rlang::hash(unserialize(r)), "")
  keep <- !duplicated(paste(keys, rec$ok))
  out <- Map(
    function(r, ok) list(call = r, ok = ok),
    rec$calls[keep],
    rec$ok[keep]
  )
  cat("RECORDED_CALLS", length(rec$calls), "DISTINCT", length(out), "\n")
  saveRDS(out, out_file)
}

# ---- The driver ------------------------------------------------------------
driver <- function(pkg_root, rec_file, out_file) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  ns <- asNamespace("swereg")
  G <- ns$TTEPlan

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

  # A plan of the tree under test, with the saved state.
  plan_of <- function(st) {
    if (!st$r6) {
      return(st$value)
    }
    p <- G$new("x", "x", NULL)
    for (n in names(st$public)) {
      assign(n, st$public[[n]], envir = p)
    }
    priv <- p$.__enclos_env__$private
    for (n in names(st$private)) {
      assign(n, st$private[[n]], envir = priv)
    }
    return(p)
  }
  do_print <- function(tag, expect, plan, must = NULL, must_not = NULL) {
    it <- run(
      if (inherits(plan, "TTEPlan")) {
        plan$print_spec_summary()
      } else {
        ns$.plan_print_spec_summary(plan)
      }
    )
    if (identical(expect, "ok") && length(it$printed) < 20L) {
      reach_fail(tag, "printed fewer than 20 lines")
    }
    put(
      tag,
      expect,
      it,
      list(value = clean(it$value), plan = clean(plan)),
      must,
      must_not
    )
    return(invisible(NULL))
  }
  # `check`, when given, MUST return TRUE for the plan after the call.
  do_add <- function(tag, expect, plan, a, must = NULL, check = NULL) {
    before <- plan$ett
    held <- if (is.null(before)) NULL else clean(data.table::copy(before))
    n0 <- NROW(before)
    it <- run(do.call(plan$add_one_ett, a, quote = TRUE))
    n1 <- NROW(plan$ett)
    if (n1 != n0 + if (identical(expect, "ok")) 1L else 0L) {
      reach_fail(tag, paste("the grid has", n1, "rows after", n0))
    }
    fields <- clean(plan)$bindings
    put(
      tag,
      expect,
      it,
      list(
        returned_self = identical(it$value, plan),
        ett = clean(plan$ett),
        fields = fields,
        private = clean(plan$.__enclos_env__$private),
        ett_before = clean(before),
        ett_before_unchanged = identical(held, clean(before))
      ),
      must
    )
    if (!is.null(check) && !isTRUE(check(plan))) {
      reach_fail(tag, "the plan does not show the branch")
    }
    return(invisible(NULL))
  }

  # ---- The recorded calls --------------------------------------------------
  rec <- readRDS(rec_file)
  for (k in seq_along(rec)) {
    r <- unserialize(rec[[k]]$call)
    expect <- if (rec[[k]]$ok) "ok" else "error"
    if (identical(r$kind, "print")) {
      do_print(sprintf("print_rec_%04d", k), expect, plan_of(r$plan))
    } else {
      do_add(sprintf("add_rec_%04d", k), expect, plan_of(r$plan), r$args)
    }
  }

  # ---- The synthetic inputs of .plan_print_spec_summary() ------------------
  at <- as.POSIXct("2026-01-02 03:04:05", tz = "UTC")
  impl <- function(v, window = 104, ...) {
    return(list(source_variable = v, window = window, ...))
  }
  enrollment <- function(id = "01", ...) {
    return(list(
      id = id,
      name = paste("Enrollment", id),
      treatment = list(
        arms = list(intervention = "Drug X", comparator = "No drug"),
        implementation = list(
          variable = "rd_tx",
          intervention_value = "treated",
          comparator_value = "control",
          comparator_to_intervention_ratio = 2L
        )
      ),
      ...
    ))
  }
  base_spec <- function(...) {
    s <- list(
      study = list(
        title = "The title",
        principal_investigator = "The PI",
        implementation = list(project_prefix = "pp", version = "v001")
      ),
      follow_up = list(list(label = "1 year", weeks = 52L)),
      inclusion_criteria = list(isoyears = c(2015L, 2016L)),
      exclusion_criteria = list(list(
        name = "Excl A",
        implementation = impl("osd_x")
      )),
      confounders = list(list(
        name = "Conf A",
        implementation = list(variable = "rd_age")
      )),
      outcomes = list(list(
        name = "Outcome A",
        implementation = list(variable = "osd_out")
      )),
      min_expected_events_per_arm_per_year = 0,
      enrollments = list(enrollment())
    )
    new <- list(...)
    for (n in names(new)) {
      s[n] <- list(new[[n]])
    }
    return(s)
  }
  mk <- function(spec = base_spec(), ...) {
    p <- G$new("pp", "skeleton_1.qs2", NULL)
    p$created_at <- at
    p$spec <- spec
    new <- list(...)
    for (n in names(new)) {
      assign(n, new[[n]], envir = p)
    }
    return(p)
  }
  ps <- function(tag, plan, must = NULL, must_not = NULL, expect = "ok") {
    do_print(paste0("print_syn_", tag), expect, plan, must, must_not)
    return(invisible(NULL))
  }
  registry_table <- data.table::data.table(
    generated_columns = c("osd_x, osd_out", "rx_y"),
    codes = c("ICD10 F20", "ATC N05"),
    label = c("x", "y")
  )
  ps("no_spec", mk(NULL), "plan has no spec", expect = "error")
  ps("no_spec_list", list(spec = NULL), "plan has no spec", expect = "error")
  # No optional line is printed.
  ps(
    "minimal",
    mk(created_at = NULL),
    c("(1 files)", "Conf A", "rd_age"),
    c(
      "Design:",
      "Date:",
      "Status:",
      "RegistryStudy:",
      "TTEPlan:",
      "Individuals:",
      "Admin censoring:",
      "Color   Meaning",
      "Categories:",
      "Additional inclusion:",
      "Additional exclusion:",
      "Feasibility horizon:",
      "Minimum-events verdict:"
    )
  )
  s <- base_spec()
  s$study$design <- "The design"
  s$study$implementation$date <- "2026-01-01"
  s$study$implementation$status <- "draft"
  ps(
    "study_optional",
    mk(s),
    c("Design:", "Date:", "Status:", "The design", "2026-01-01", "draft")
  )
  ps(
    "provenance",
    mk(
      registry_study_created_at = at,
      skeleton_created_at = at,
      expected_n_ids = 1234567,
      global_max_isoyearweek = "2020-52"
    ),
    c(
      "RegistryStudy:",
      "03:04:05 (1 files)",
      "TTEPlan:",
      "1,234,567 (expected)",
      "2020-52 (isoyear-isoweek)"
    )
  )
  ps(
    "skeletons_incomplete",
    mk(expected_skeleton_file_count = 3L),
    "1 / 3 expected \033[31m** WARNING: incomplete **"
  )
  ps(
    "skeletons_complete",
    mk(expected_skeleton_file_count = 1L, skeleton_created_at = at),
    "(1 / 1 expected)"
  )
  ps(
    "legend",
    mk(code_registry = registry_table),
    c("Color   Meaning", "Category levels / arm values", "ICD10 F20 (x)")
  )
  ps(
    "legend_empty_registry",
    mk(code_registry = registry_table[0L]),
    NULL,
    "Color   Meaning"
  )
  fu2 <- list(
    list(label = "1 year", weeks = 52L, only_enrollments = list("01")),
    list(label = "18 months", weeks = 78L)
  )
  two <- list(enrollment("01"), enrollment("02"))
  ps(
    "follow_up",
    mk(base_spec(follow_up = fu2, enrollments = two)),
    c(
      "1 year (52 weeks), only for enrollment 01",
      "Minimum-events verdict: at 104 weeks"
    )
  )
  ps(
    "feasibility_all",
    mk(base_spec(feasibility_follow_up_weeks = 260L, enrollments = two)),
    "Feasibility horizon: 5 years (260 weeks), minimum-events rule only",
    "rule only, only for"
  )
  ps(
    "feasibility_some",
    mk(base_spec(
      feasibility_follow_up_weeks = 104L,
      enrollments = two,
      follow_up = list(
        list(label = "1 year", weeks = 52L),
        list(label = "3 years", weeks = 156L, only_enrollments = list("02"))
      )
    )),
    "minimum-events rule only, only for enrollment 01"
  )
  ps(
    "inclusion",
    mk(base_spec(
      inclusion_criteria = list(
        isoyears = c(2015L, 2016L),
        criteria = list(
          list(name = "Incl plain", implementation = impl("osd_p")),
          list(
            name = "Incl combined",
            implementation = impl(
              c("osd_p", "osd_q"),
              source_variable_combined = "osd_p__osd_q"
            )
          ),
          list(
            name = "Incl window weeks",
            implementation = list(source_variable = "osd_r", window_weeks = Inf)
          )
        )
      )
    )),
    c("Incl plain", "osd_p__osd_q", "Isoyears: 2015-2016")
  )
  ps(
    "no_inclusion_isoyears",
    mk(base_spec(inclusion_criteria = NULL)),
    "Isoyears: -"
  )
  ps(
    "exclusion",
    mk(base_spec(
      exclusion_criteria = list(
        list(name = "Excl plain", implementation = impl("osd_p", NULL)),
        list(
          name = "Excl combined",
          implementation = impl(
            c("osd_p", "osd_q"),
            "lifetime_before_baseline",
            source_variable_combined = "osd_p__osd_q"
          )
        )
      )
    )),
    c("(not specified)", "osd_p__osd_q", "lifetime before baseline")
  )
  ps(
    "confounders",
    mk(base_spec(
      confounders = list(
        list(
          name = "Computed named",
          implementation = impl("osd_p", computed = TRUE, variable = "rd_named")
        ),
        list(
          name = "Computed derived",
          implementation = impl("osd_p", computed = TRUE, window_weeks = 104L)
        ),
        list(
          name = "Computed combined",
          implementation = impl(
            c("osd_p", "osd_q"),
            computed = TRUE,
            window_weeks = Inf,
            source_variable_combined = "osd_p__osd_q"
          )
        ),
        list(
          name = "Categories",
          categories = list("low", "high"),
          implementation = list(variable = "rd_edu")
        )
      )
    )),
    c(
      "rd_named <- osd_p",
      "rd_no_osd_p_",
      "rd_no_osd_p__osd_q_",
      "\033[93mlow, high"
    )
  )
  ps(
    "no_lists",
    mk(base_spec(
      exclusion_criteria = NULL,
      confounders = NULL,
      outcomes = NULL,
      enrollments = NULL
    )),
    c("Outcomes:", "Enrollments:"),
    c("Excl A", "Conf A", "Outcome A", "Treatment:")
  )
  washout <- list(
    type = "no_prior_value",
    source_variable = "rd_tx",
    value = "treated",
    window = "lifetime_before_baseline"
  )
  ps(
    "additional_inclusion",
    mk(base_spec(
      enrollments = list(enrollment(
        additional_inclusion = list(
          list(name = "Age", type = "age_range", min = 50L, max = 60L),
          list(name = "Years", type = "isoyear_range", min = 2015L, max = 2016L),
          list(
            name = "Event rule",
            type = "has_event",
            implementation = impl("osd_p")
          ),
          list(
            name = "Combined rule",
            type = "has_event",
            implementation = impl("a", source_variable_combined = "osd_p__osd_q")
          ),
          list(
            name = "Washout rule",
            type = "no_prior_value",
            implementation = washout
          ),
          list(type = "no_prior_value", implementation = washout),
          list(name = "Other rule", type = "something_else")
        )
      ))
    )),
    c(
      "Age range:        50-60",
      "Isoyears:         2015-2016",
      "- Event rule",
      "osd_p__osd_q",
      "- Washout rule",
      "- No prior rd_tx equal to treated",
      "Rule:         No prior rd_tx equal to treated",
      "- Other rule"
    )
  )
  ps(
    "additional_exclusion",
    mk(base_spec(
      enrollments = list(enrollment(
        additional_exclusion = list(
          list(name = "Add excl plain", implementation = impl("osd_p")),
          list(
            name = "Add excl combined",
            implementation = impl("a", source_variable_combined = "osd_p__osd_q")
          )
        )
      ))
    )),
    c("Additional exclusion:", "Add excl plain", "osd_p__osd_q")
  )
  s <- base_spec()
  s$min_expected_events_per_arm_per_year <- NULL
  s$enrollments[[1L]]$minimum_events_rule_exempt <- TRUE
  ps("horizon_rule", mk(s), c("not declared", "Exempt: Enrollment 01"))
  ps("list_plan", list(spec = base_spec()), c("(0 files)", "Outcome A"))
  # A value that the last section cannot format: the lines before it print,
  # and the call stops.
  s <- base_spec()
  s$enrollments[[1L]]$treatment$implementation$comparator_to_intervention_ratio <- "x"
  ps("bad_ratio", mk(s), "invalid format", expect = "error")

  # ---- The synthetic inputs of add_one_ett() -------------------------------
  base_args <- function(...) {
    a <- list(
      enrollment_id = "01",
      outcome_var = "osd_out",
      outcome_name = "Outcome A",
      follow_up = 52L,
      confounder_vars = c("rd_age", "rd_edu"),
      time_treatment_var = "rd_tx",
      eligible_var = "eligible",
      argset = list(age_group = "50_60", age_min = 50, age_max = 60)
    )
    new <- list(...)
    for (n in names(new)) {
      a[n] <- list(new[[n]])
    }
    return(a)
  }
  ag <- function(...) c(base_args()$argset, list(...))
  grid <- function(edit = NULL) {
    p <- mk()
    p$add_one_ett(
      enrollment_id = "01",
      outcome_var = "osd_out",
      outcome_name = "Outcome A",
      follow_up = 52L,
      confounder_vars = c("rd_age", "rd_edu"),
      time_treatment_var = "rd_tx",
      eligible_var = "eligible",
      argset = base_args()$argset
    )
    if (!is.null(edit)) {
      p$ett <- edit(data.table::copy(p$ett))
    }
    return(p)
  }
  as <- function(tag, plan, a, must = NULL, check = NULL, expect = "ok") {
    do_add(paste0("add_syn_", tag), expect, plan, a, must, check)
    return(invisible(NULL))
  }
  bad <- function(tag, plan, a, must) {
    as(tag, plan, a, must, expect = "error")
    return(invisible(NULL))
  }
  last <- function(p) p$ett[nrow(p$ett)]
  as("first", mk(), base_args(), check = function(p) {
    identical(p$ett$ett_id, "ETT00001") &&
      identical(p$ett$person_id_var, "id") &&
      is.na(p$ett$outcome_role) &&
      identical(p$ett$feasibility_horizon, FALSE)
  })
  as("second", grid(), base_args(follow_up = 104L), check = function(p) {
    identical(p$ett$ett_id, c("ETT00001", "ETT00002"))
  })
  as("other_enrollment", grid(), base_args(
    enrollment_id = "02",
    confounder_vars = "rd_other",
    time_treatment_var = NULL
  ), check = function(p) identical(p$ett$enrollment_id, c("01", "02")))
  as("empty_grid", grid(function(e) e[0L]), base_args(), check = function(p) {
    identical(p$ett$ett_id, "ETT00001")
  })
  as("optional_null", mk(), base_args(
    time_treatment_var = NULL,
    eligible_var = NULL
  ), check = function(p) {
    is.na(p$ett$time_treatment_var) && is.na(p$ett$eligible_var)
  })
  p <- mk()
  p$add_one_ett(
    enrollment_id = "01",
    outcome_var = "a",
    outcome_name = "A",
    follow_up = 52L,
    confounder_vars = c("rd_age", "rd_edu"),
    time_treatment_var = NULL,
    eligible_var = NULL,
    argset = base_args()$argset
  )
  as("optional_null_match", p, base_args(
    time_treatment_var = NULL,
    eligible_var = NULL
  ), check = function(p) nrow(p$ett) == 2L && all(is.na(p$ett$eligible_var)))
  as("argset_optional", mk(), base_args(
    argset = ag(
      person_id_var = "lopnr",
      outcome_description = "The description",
      outcome_role = "primary"
    )
  ), check = function(p) {
    identical(p$ett$person_id_var, "lopnr") &&
      identical(p$ett$outcome_role, "primary") &&
      identical(p$ett$outcome_description, "The description")
  })
  as("subgroups", mk(), base_args(subgroup_vars = c("a", "b")), check = function(p) {
    identical(p$ett$subgroup_vars[[1]], c("a", "b"))
  })
  as("feasibility", mk(), base_args(feasibility_horizon = TRUE), check = function(p) {
    identical(p$ett$feasibility_horizon, TRUE)
  })
  as("observed_sentinel", mk(), base_args(
    observed_var = list(sentinel = "row_presence")
  ), check = function(p) !is.null(p$ett$observed_var[[1]]))
  as("observed_column", mk(), base_args(
    observed_var = list(column = "observed")
  ), check = function(p) !is.null(p$ett$observed_var[[1]]))
  as("tolerance", mk(), base_args(
    intervention_tolerance_weeks = 4,
    comparator_tolerance_weeks = 8
  ), check = function(p) {
    identical(p$ett$intervention_tolerance_weeks, 4L) &&
      identical(p$ett$comparator_tolerance_weeks, 8L)
  })
  as("tolerance_null", mk(), base_args(
    intervention_tolerance_weeks = NULL,
    comparator_tolerance_weeks = NULL
  ), check = function(p) identical(p$ett$comparator_tolerance_weeks, 0L))
  # A grid saved before a column existed accepts any value of that column.
  for (col in c(
    "observed_var",
    "intervention_tolerance_weeks",
    "comparator_tolerance_weeks"
  )) {
    a <- base_args()
    a[[col]] <- if (col == "observed_var") list(column = "observed") else 4L
    as(
      paste0("without_", col),
      grid(function(e) e[, setdiff(names(e), col), with = FALSE]),
      a,
      check = function(p) nrow(p$ett) == 2L
    )
  }
  as("extra_column", grid(function(e) {
    e$seed <- 4L
    return(e)
  }), base_args(), check = function(p) is.na(last(p)$seed))
  # Every refusal.
  for (v in list(NA, "yes", c(TRUE, TRUE), NULL, logical(0), 1L)) {
    bad(
      paste0("feasibility_", paste(deparse(v), collapse = "")),
      mk(),
      base_args(feasibility_horizon = v),
      "feasibility_horizon must be TRUE or FALSE"
    )
  }
  for (k in c("age_group", "age_min", "age_max")) {
    a <- base_args()
    a$argset[[k]] <- NULL
    bad(paste0("argset_", k), mk(), a, "argset must contain 'age_group'")
  }
  a <- base_args()
  a$argset <- NULL
  bad("argset_default", mk(), a, "argset must contain 'age_group'")
  mm <- function(tag, field, plan, a) {
    bad(tag, plan, a, paste0(field, " mismatch within enrollment_id 01"))
    return(invisible(NULL))
  }
  mm("person_id", "person_id_var", grid(), base_args(argset = ag(person_id_var = "z")))
  mm("treatment", "treatment_var", grid(function(e) {
    e$treatment_var <- "z"
    return(e)
  }), base_args())
  mm("tv_value", "time_treatment_var", grid(), base_args(time_treatment_var = "z"))
  mm("tv_new_null", "time_treatment_var", grid(), base_args(time_treatment_var = NULL))
  mm("tv_old_na", "time_treatment_var", grid(function(e) {
    e$time_treatment_var <- NA_character_
    return(e)
  }), base_args())
  mm("el_value", "eligible_var", grid(), base_args(eligible_var = "z"))
  mm("el_new_null", "eligible_var", grid(), base_args(eligible_var = NULL))
  mm("el_old_na", "eligible_var", grid(function(e) {
    e$eligible_var <- NA_character_
    return(e)
  }), base_args())
  mm("confounders", "confounder_vars", grid(), base_args(confounder_vars = "rd_age"))
  mm("observed", "observed_var", grid(), base_args(
    observed_var = list(sentinel = "row_presence")
  ))
  mm("tol_int", "intervention_tolerance_weeks", grid(), base_args(
    intervention_tolerance_weeks = 4L
  ))
  mm("tol_comp", "comparator_tolerance_weeks", grid(), base_args(
    comparator_tolerance_weeks = 4L
  ))
  # Two mismatches: the first check wins.
  mm("order", "person_id_var", grid(), base_args(
    argset = ag(person_id_var = "z"),
    confounder_vars = "z",
    eligible_var = "z"
  ))
  bad("observed_invalid", mk(), base_args(observed_var = list(a = 1)), "observed_var")
  bad(
    "tol_invalid_int",
    mk(),
    base_args(intervention_tolerance_weeks = -1),
    "intervention_tolerance_weeks must be"
  )
  bad(
    "tol_invalid_comp",
    mk(),
    base_args(comparator_tolerance_weeks = 1.5),
    "comparator_tolerance_weeks must be"
  )
  bad("person_id_na", grid(function(e) {
    e$person_id_var <- NA_character_
    return(e)
  }), base_args(), "missing value where TRUE/FALSE needed")
  bad("tv_vector", grid(), base_args(time_treatment_var = c("a", "b")), "mismatch")
  # A missing argument stops with the name of that argument.
  for (nm in setdiff(names(base_args()), "argset")) {
    a <- base_args()
    a[[nm]] <- NULL
    bad(paste0("missing_", nm, "_new"), mk(), a, nm)
    bad(paste0("missing_", nm, "_grid"), grid(), a, nm)
  }

  # ---- Methods and formals -------------------------------------------------
  items$methods <- lapply(
    G$public_methods[sort(names(G$public_methods))],
    function(f) lapply(formals(f), deparse)
  )
  items$private_methods <- lapply(
    G$private_methods[sort(names(G$private_methods))],
    function(f) lapply(formals(f), deparse)
  )
  items$public_fields <- sort(names(G$public_fields))
  items$active <- sort(names(G$active))
  items$printer_formals <- lapply(formals(ns$.plan_print_spec_summary), deparse)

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
tmp <- tempfile("cc36_golden_q1_")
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
probe(
  "r6_tteplan_print.R",
  ".plan_print_spec_summary <- function(plan) {",
  ".cc36_log('print')"
)
probe("r6_tteplan_spec.R", '  "add_one_ett",', ".cc36_log('add')")
probe(
  "batch_adapter.R",
  ".batch_target <- function(package, symbol, version = NULL) {",
  ".cc36_log(paste('target', symbol))"
)
# The batch targets that the listed test files dispatch, as measured, with the
# file that holds each.
batch_targets <- c(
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
rec_r <- script(
  "recorder",
  recorder,
  "recorder(a[1], a[2], a[3], a[4], a[5], a[6])"
)
drv_r <- script("driver", driver, "driver(a[1], a[2], a[3])")
rscript <- file.path(R.home("bin"), "Rscript")
# Every process reads the test files of the current tree, so the fixtures are
# the same and only the package code differs. The recorder runs the probe copy
# of the baseline package.
test_root <- file.path(current, "tests", "testthat")
rec_file <- file.path(tmp, "recorded.rds")
st <- system2(
  rscript,
  c(
    shQuote(rec_r),
    shQuote(probe_root),
    shQuote(test_root),
    shQuote(rec_file),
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
pre <- sub("^(print_rec|print_syn|add_rec|add_syn)_.*$", "\\1", all_names)
pre[!pre %in% c("print_rec", "print_syn", "add_rec", "add_syn")] <- "class"
cat("ITEMS", paste(names(table(pre)), table(pre), collapse = " "), "\n")
cat("GOLDEN_SAME", length(all_names), "\n")
