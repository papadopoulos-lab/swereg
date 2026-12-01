# Usage: Rscript dev/cc36_golden_p1.R [<current tree>]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 1 of swereg #36 moves the TTEEnrollment methods into $set() calls and
# splits initialize(), enroll() and s5_prepare_outcome(). This script compares
# the outputs of baseline commit 168b9a45 with the outputs of the current tree.
# Each tree runs the same driver in its own Rscript process. The driver records
# the class shape, the fields of each enrollment after enroll() and after s4,
# every printed line, and every warning, message and error text.
# Each fixture that MUST succeed also MUST reach its last step: s6_ipcw_pp()
# for "pp", and s5_prepare_outcome() for "itt". Otherwise the driver prints
# REACH_FAIL <fixture>: <reason>, and the script exits 1.
# The verdict is GOLDEN_SAME <n items> and exit 0, or the name of each
# differing item and exit 1.

args <- commandArgs(TRUE)
repo <- normalizePath(getwd())
current <- normalizePath(if (length(args) >= 1L) args[1] else repo)

driver <- function(pkg_root, helper_root, out_file) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  for (h in c(
    "helper-tte_itt.R",
    "helper-tte_scenarios.R",
    "helper-tte_validation.R"
  )) {
    sys.source(file.path(helper_root, h), envir = globalenv())
  }
  ns <- asNamespace("swereg")
  TTEEnrollment <- ns$TTEEnrollment
  TTEDesign <- ns$TTEDesign

  # Content only: an R6 object becomes its non-function fields, a
  # data.table becomes its columns and attributes, and a function or a
  # formula becomes its deparse() text.
  clean <- function(x) {
    if (R6::is.R6(x)) {
      return(r6_fields(x))
    }
    if (is.function(x) || inherits(x, "formula")) {
      return(deparse(x))
    }
    if (is.environment(x)) {
      stop("an environment that is not an R6 object")
    }
    if (data.table::is.data.table(x)) {
      at <- attributes(x)
      at[c(".internal.selfref", "row.names", "names")] <- NULL
      return(list(
        data.table = TRUE,
        names = names(x),
        nrow = nrow(x),
        attributes = if (length(at)) clean(at),
        columns = lapply(as.list(x), clean)
      ))
    }
    if (is.list(x)) {
      at <- attributes(x)
      y <- lapply(unclass(x), clean)
      at$names <- NULL
      if (!length(at)) {
        return(list(list = y))
      }
      return(list(list = y, attributes = clean(at)))
    }
    return(x)
  }
  r6_fields <- function(o) {
    nm <- sort(setdiff(ls(o, all.names = TRUE), ".__enclos_env__"))
    nm <- nm[
      !vapply(nm, function(n) is.function(get(n, envir = o)), logical(1))
    ]
    out <- lapply(nm, function(n) clean(get(n, envir = o)))
    names(out) <- nm
    priv <- o$.__enclos_env__$private
    if (!is.null(priv)) {
      pn <- sort(ls(priv, all.names = TRUE))
      pn <- pn[
        !vapply(pn, function(n) is.function(get(n, envir = priv)), logical(1))
      ]
      out$.private <- stats::setNames(
        lapply(pn, function(n) clean(get(n, envir = priv))),
        pn
      )
    }
    return(list(class = class(o), fields = out))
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
    if (R6::is.R6(value)) {
      value <- paste("R6:", class(value)[1])
    }
    return(list(value = clean(value), printed = printed, conditions = conds))
  }

  items <- list()

  # ---- Class shape --------------------------------------------------------
  pub <- TTEEnrollment$public_methods
  prv <- TTEEnrollment$private_methods
  items$shape_public_names <- sort(names(pub))
  items$shape_private_names <- sort(names(prv))
  items$shape_public_formals <- lapply(pub[sort(names(pub))], function(f) {
    deparse(formals(f))
  })
  items$shape_private_formals <- lapply(prv[sort(names(prv))], function(f) {
    deparse(formals(f))
  })
  items$shape_active_names <- names(TTEEnrollment$active)
  items$shape_active_bodies <- lapply(TTEEnrollment$active, deparse)
  items$shape_public_fields <- deparse(TTEEnrollment$public_fields)
  items$shape_private_fields <- deparse(TTEEnrollment$private_fields)
  items$shape_generator <- list(
    classname = TTEEnrollment$classname,
    cloneable = TTEEnrollment$cloneable,
    lock_objects = TTEEnrollment$lock_objects,
    lock_class = TTEEnrollment$lock_class,
    portable = TTEEnrollment$portable
  )

  # ---- Fixtures -----------------------------------------------------------
  # The simulation of helper-tte_itt.R, as one row per person and week
  # (helper-tte_validation.R) and as a trial-level panel.
  d <- tte_simulate(N = 300, T_periods = .SCEN_T, seed = 11)
  rows <- val_weekly_rows(d)
  design_w <- val_weekly_design()
  long <- tte_build_long(d)
  design_l <- tte_make_design(long)

  # Every week eligible, enrollment periods of two weeks, a tolerance of one
  # week, and an administrative end that drops the late trials with a warning.
  wk <- sort(unique(rows$isoyearweek))
  rows_m <- data.table::copy(rows)
  rows_m[, eligible := TRUE]
  design_m <- TTEDesign$new(
    person_id_var = "id",
    treatment_var = "exposed",
    time_treatment_var = "on_tx",
    eligible_var = "eligible",
    observed_var = list(sentinel = "row_presence"),
    outcome_vars = "died",
    confounder_vars = "baseline_L0",
    follow_up_time = 8L,
    intervention_tolerance_weeks = 1L,
    admin_censor_isoyearweek = wk[12],
    period_width = 2L
  )

  # The pre-drawn ids, built as test-landmark-enrollment.R builds them.
  dd <- data.table::copy(rows)
  ns$.assign_period_ids(dd, 1L)
  tuples <- ns$.enrollment_period_baseline_treatment(
    data = dd,
    person_id_col = "id",
    treatment_col = "exposed",
    eligible_col = "eligible",
    out_col = "intervention"
  )

  # The error text a run() item holds, or NULL when the call returned.
  error_of <- function(it) {
    v <- it$value
    if (is.list(v) && is.list(v$list) && !is.null(v$list$error)) {
      return(v$list$error)
    }
    return(NULL)
  }
  # A fixture that MUST succeed stops the driver with REACH_FAIL when a step
  # errors or when it stops short of its last step. For "pp" the last step
  # is s6_ipcw_pp(), which writes "ipcw" into steps_completed and the four
  # ipcw_pp columns. For "itt" it is s5_prepare_outcome(), with no IPCW.
  reach_fail <- function(tag, msg) {
    cat("REACH_FAIL", paste0(tag, ":"), msg, "\n")
    quit(status = 1L)
  }
  ipcw_cols <- c("ipcw_pp", "ipcw_pp_loss", "ipcw_pp_deviation", "ipcw_pp_time_zero")
  check_reach <- function(tag, tr, estimand) {
    for (step in c("_new", "_s2", "_s3", "_s4")) {
      e <- error_of(items[[paste0(tag, step)]])
      if (!is.null(e)) {
        reach_fail(tag, paste0("step ", sub("^_", "", step), " errored: ", e))
      }
    }
    steps <- tr$steps_completed
    cols <- stats::setNames(ipcw_cols %in% names(tr$data), ipcw_cols)
    reach <- list(
      steps_completed = steps,
      ipcw_cols = cols,
      n_rows = nrow(tr$data)
    )
    ok <- "prepare_outcome" %in% steps && nrow(tr$data) > 0L
    if (identical(estimand, "pp")) {
      ok <- ok && "ipcw" %in% steps && all(cols)
    } else {
      ok <- ok && !"ipcw" %in% steps
    }
    if (!ok) {
      reach_fail(tag, paste0(
        "stopped short; steps_completed = ",
        paste(steps, collapse = ","),
        "; ipcw columns present = ",
        paste(names(cols)[cols], collapse = ",")
      ))
    }
    return(reach)
  }

  pipeline <- function(
    tag,
    make,
    outcome,
    estimand,
    follow_up = NULL,
    must_reach = TRUE
  ) {
    tr <- NULL
    items[[paste0(tag, "_new")]] <<- run(tr <- make())
    if (inherits(tr, "golden_error") || is.null(tr)) {
      if (must_reach) {
        reach_fail(tag, paste0("step new errored: ", error_of(items[[paste0(tag, "_new")]])))
      }
      return(invisible(NULL))
    }
    items[[paste0(tag, "_after_new")]] <<- run(r6_fields(tr))
    items[[paste0(tag, "_print_new")]] <<- run(print(tr))
    items[[paste0(tag, "_summary_new")]] <<- run(tr$summary(pretty = TRUE))
    items[[paste0(tag, "_s2")]] <<- run(tr$s2_ipw(stabilize = TRUE))
    items[[paste0(tag, "_s3")]] <<- run(tr$s3_truncate_weights(
      lower = 0.01,
      upper = 0.99
    ))
    items[[paste0(tag, "_s4")]] <<- run(tr$s4_prepare_for_analysis(
      outcome = outcome,
      follow_up = follow_up,
      estimand = estimand
    ))
    if (must_reach) {
      items[[paste0("reach_", tag)]] <<- check_reach(tag, tr, estimand)
    }
    items[[paste0(tag, "_after_s4")]] <<- run(r6_fields(tr))
    items[[paste0(tag, "_print_s4")]] <<- run(print(tr))
    items[[paste0(tag, "_summary_s4")]] <<- run(tr$summary())
    items[[paste0(tag, "_check_version")]] <<- run(tr$check_version())
    items[[paste0(tag, "_extract_identical")]] <<- run(identical(
      tr$extract(),
      tr$data
    ))
    items[[paste0(
      tag,
      "_s5_twice"
    )]] <<- run(tr$.__enclos_env__$private$s5_prepare_outcome(outcome))
    return(invisible(tr))
  }

  for (e in c("pp", "itt")) {
    pipeline(
      paste0("direct_", e),
      function() {
        TTEEnrollment$new(
          data.table::copy(rows),
          design_w,
          ratio = 1,
          seed = 3L
        )
      },
      "died",
      e
    )
    pipeline(
      paste0("predrawn_", e),
      function() {
        TTEEnrollment$new(
          data = data.table::copy(dd),
          design = design_w,
          enrolled_ids = tuples,
          extra_cols = "isoyearweek"
        )
      },
      "died",
      e
    )
    pipeline(
      paste0("multi_", e),
      function() {
        TTEEnrollment$new(
          data.table::copy(rows_m),
          design_m,
          ratio = 2,
          seed = 5L,
          extra_cols = "isoyearweek"
        )
      },
      "died",
      e,
      follow_up = 6L
    )
    pipeline(
      paste0("panel_", e),
      function() TTEEnrollment$new(long, design_l),
      "event",
      e,
      follow_up = max(long$tstop)
    )
  }

  # The pre-drawn branch with no enrolled person in the batch.
  pipeline(
    "predrawn_empty",
    function() {
      TTEEnrollment$new(
        data = data.table::copy(dd),
        design = design_w,
        enrolled_ids = tuples[0L],
        extra_cols = "isoyearweek"
      )
    },
    "died",
    "itt",
    must_reach = FALSE
  )
  # A data.frame input and an own_data input.
  items$init_data_frame <- run(r6_fields(TTEEnrollment$new(
    as.data.frame(long),
    design_l
  )))
  items$init_own_data <- run(r6_fields(TTEEnrollment$new(
    data.table::copy(long),
    design_l,
    own_data = TRUE,
    active_outcome = "event",
    steps_completed = "x",
    weight_cols = "w"
  )))
  items$init_both_ids <- run(r6_fields(TTEEnrollment$new(
    long,
    TTEDesign$new(
      id_var = "enrollment_person_trial_id",
      person_id_var = "enrollment_person_trial_id",
      treatment_var = "treatment_baseline",
      outcome_vars = "event",
      confounder_vars = "baseline_L0",
      follow_up_time = 20L
    )
  )))
  items$init_person_week_detected <- run(r6_fields(TTEEnrollment$new(
    rows,
    design_w
  )))

  # ---- Error branches -----------------------------------------------------
  design_nopid <- TTEDesign$new(
    person_id_var = NULL,
    treatment_var = "exposed",
    outcome_vars = "died",
    confounder_vars = "baseline_L0",
    follow_up_time = 8L
  )
  design_notime <- TTEDesign$new(
    person_id_var = "id",
    treatment_var = "exposed",
    eligible_var = "eligible",
    outcome_vars = "died",
    confounder_vars = "baseline_L0",
    follow_up_time = 8L,
    period_width = 1L
  )
  design_admvar <- TTEDesign$new(
    id_var = "enrollment_person_trial_id",
    person_id_var = "enrollment_person_trial_id",
    treatment_var = "treatment_baseline",
    time_treatment_var = "time_treatment",
    outcome_vars = "event",
    confounder_vars = "baseline_L0",
    follow_up_time = 20L,
    admin_censor_var = "adm"
  )
  design_admwk <- TTEDesign$new(
    id_var = "enrollment_person_trial_id",
    person_id_var = "enrollment_person_trial_id",
    treatment_var = "treatment_baseline",
    time_treatment_var = "time_treatment",
    outcome_vars = "event",
    confounder_vars = "baseline_L0",
    follow_up_time = 20L,
    admin_censor_isoyearweek = "2020-10"
  )
  no_tx <- data.table::copy(rows)
  no_tx[, exposed := FALSE]
  items$err_detect <- run(TTEEnrollment$new(
    data.table::data.table(x = 1),
    design_w
  ))
  items$err_detect_nopid <- run(TTEEnrollment$new(
    data.table::data.table(x = 1),
    design_nopid
  ))
  items$err_level <- run(TTEEnrollment$new(long, design_l, data_level = "week"))
  items$err_pw_nopid <- run(TTEEnrollment$new(
    rows,
    design_nopid,
    data_level = "person_week"
  ))
  items$err_pw_nocol <- run(TTEEnrollment$new(
    rows[, !"id"],
    design_w,
    data_level = "person_week"
  ))
  items$err_trial_nocol <- run(TTEEnrollment$new(
    rows,
    design_w,
    data_level = "trial"
  ))
  items$err_no_treatment <- run(TTEEnrollment$new(rows[, !"exposed"], design_w))
  items$err_active_outcome <- run(TTEEnrollment$new(
    long,
    design_l,
    active_outcome = "nope"
  ))
  items$err_enroll_level <- run(TTEEnrollment$new(long, design_l, ratio = 1))
  items$err_enroll_isoyearweek <- run(TTEEnrollment$new(
    rows[, !"isoyearweek"],
    design_w,
    ratio = 1
  ))
  items$err_enroll_no_intervention <- run(TTEEnrollment$new(
    no_tx,
    design_w,
    ratio = 1,
    seed = 1L
  ))
  items$err_enroll_ids <- run(TTEEnrollment$new(
    rows,
    design_w,
    enrolled_ids = tuples[, !"enrollment_period_id"]
  ))
  items$err_s5_admin_var <- run(TTEEnrollment$new(
    long,
    design_admvar
  )$s4_prepare_for_analysis("event"))
  items$err_s5_level <- run(TTEEnrollment$new(
    rows,
    design_w
  )$s4_prepare_for_analysis("died"))
  items$err_s5_outcome <- run(TTEEnrollment$new(
    long,
    design_l
  )$s4_prepare_for_analysis("nope"))
  items$err_s5_no_time_treatment <- run(TTEEnrollment$new(
    rows,
    design_notime,
    ratio = 1,
    seed = 2L
  )$s4_prepare_for_analysis("died"))
  items$s5_itt_no_time_treatment <- run(r6_fields(TTEEnrollment$new(
    rows,
    design_notime,
    ratio = 1,
    seed = 2L
  )$s4_prepare_for_analysis("died", estimand = "itt")))
  items$err_s5_admin_isoyearweek <- run(TTEEnrollment$new(
    long,
    design_admwk
  )$s4_prepare_for_analysis("event"))
  items$err_s4_censoring_var <- run(TTEEnrollment$new(
    long,
    design_l
  )$s4_prepare_for_analysis("event", censoring_var = "x"))
  old <- TTEEnrollment$new(long, design_l)
  old$.__enclos_env__$private$.schema_version <- 7L
  items$err_check_version <- run(old$check_version())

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
  qs2::qs_save(items, out_file)
}

# ---- Two processes, then the verdict --------------------------------------
tmp <- tempfile("cc36_golden_p1_")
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

drv_file <- file.path(tmp, "driver.R")
writeLines(
  c(
    paste("driver <-", paste(deparse(driver), collapse = "\n")),
    "a <- commandArgs(TRUE)",
    "driver(a[1], a[2], a[3])"
  ),
  drv_file
)
helper_root <- file.path(current, "tests", "testthat")
out <- c(base = file.path(tmp, "base.qs2"), now = file.path(tmp, "now.qs2"))
roots <- c(base = base_root, now = current)
for (k in names(out)) {
  st <- system2(
    file.path(R.home("bin"), "Rscript"),
    c(
      shQuote(drv_file),
      shQuote(roots[[k]]),
      shQuote(helper_root),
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
all_names <- union(names(b), names(n))
diff <- all_names[
  !vapply(all_names, function(k) identical(b[[k]], n[[k]]), logical(1))
]
unlink(tmp, recursive = TRUE)
if (length(diff)) {
  cat("GOLDEN_DIFFERS:", diff, sep = "\n  ")
  cat("\n")
  quit(status = 1L)
}
cat("GOLDEN_SAME", length(all_names), "\n")
