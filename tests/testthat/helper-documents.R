# Fixtures of the generated documents (test-documents-*.R). They need the
# spec helpers of helper-sparse_rule.R, `.ff_plan()` of
# helper-feasibility_follow_up.R and `spr_report_pipeline()` of
# helper-sparse_report.R. Every count and code here is invented.

DOC_NOTE <- "INTERNAL NOTE that no document prints"
DOC_PY <- 1234.5

# A code registry in the form of `RegistryStudy$summary_table()`.
doc_registry <- function() {
  return(data.table::data.table(
    name = c("a", "b", "rare_a"),
    codes = c("^X10, ^X11", "^X20", "^X30, !X301, !^X302, X3[34], X3^5"),
    label = c("a", "b", "rare_a"),
    generated_columns = c("ov_a, osd_a", "ov_b, osd_b", "osd_rare_a")
  ))
}

# Three comparisons, two outcomes, horizons of 1 and 3 years, and a
# feasibility horizon of 5 years. Comparison 3 is exempt.
doc_spec <- function(change = identity) {
  spec <- spr_spec_list()
  spec$study$title <- "Synthetic study of three treatments"
  spec$study$description <- DOC_NOTE
  arms <- list(c("Alpha", "Beta"), c("Gamma", "Delta"), c("Eps", "Zeta"))
  spec$enrollments <- lapply(1:3, function(k) {
    e <- spr_enrollment(sprintf("%02d", k), age_max = 80, seed = k)
    e$treatment$arms <- list(
      intervention = arms[[k]][1L],
      comparator = arms[[k]][2L]
    )
    if (k == 3L) {
      e$minimum_events_rule_exempt <- TRUE
    }
    return(e)
  })
  spec$outcomes <- lapply(c("a", "b"), function(o) {
    return(list(
      name = paste("Outcome", toupper(o)),
      description = "invented event.",
      implementation = list(variable = paste0("osd_", o))
    ))
  })
  spec$follow_up <- list(
    list(label = "1 year", weeks = 52L),
    list(label = "3 years", weeks = 156L)
  )
  spec$feasibility_follow_up_weeks <- 260L
  spec$min_expected_events_per_arm_per_year <- 5
  return(change(spec))
}

# One stripped record of `$s3_feasibility()`.
doc_record <- function(follow_up, exempt = FALSE, reportable = follow_up) {
  return(list(
    rule = c(
      list(min_expected_events = 5),
      if (exempt) list(exempt = TRUE)
    ),
    follow_up = follow_up,
    windows = data.table::data.table(
      window_lo = 0,
      window_hi = 52,
      arm = c("intervention", "comparator"),
      py_weighted = DOC_PY,
      pass = TRUE
    ),
    reportable_weeks = reportable,
    withheld = reportable < follow_up,
    exempt = exempt
  ))
}

# A plan with hand-made arm sizes and decisions, and no stage run.
#   Comparison 2, Outcome B, 3 years: withheld, reportable to 2 years.
#   Comparison 3, Outcome A, 1 year: fails the rule, and is exempt.
#   Every 5-year ETT exists for the feasibility horizon only, and fails.
doc_plan <- function(change = identity, env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  plan <- .ff_plan(doc_spec(change), root)
  plan$code_registry <- doc_registry()
  plan$enrollment_counts <- lapply(1:3, function(k) {
    return(list(
      matching = data.table::data.table(
        enrollment_period_id = 1:2,
        n_intervention_total = c(1000, 100) * k + 1,
        n_comparator_total = c(50000, 5000) * k + 2,
        n_intervention_enrolled = c(1000, 100) * k,
        n_comparator_enrolled = c(2000, 200) * k + 3
      )
    ))
  })
  names(plan$enrollment_counts) <- c("01", "02", "03")
  ett <- plan$ett
  records <- lapply(seq_len(nrow(ett)), function(i) {
    e <- ett[i]
    reportable <- if (e$follow_up == 260L) {
      208
    } else if (
      e$enrollment_id == "02" &&
        e$outcome_name == "Outcome B" &&
        e$follow_up == 156L
    ) {
      104
    } else if (
      e$enrollment_id == "03" &&
        e$outcome_name == "Outcome A" &&
        e$follow_up == 52L
    ) {
      0
    } else {
      e$follow_up
    }
    rec <- doc_record(e$follow_up, e$enrollment_id == "03", reportable)
    return(list(pp = rec, itt = rec))
  })
  names(records) <- ett$ett_id
  plan$feasibility <- list(
    records = records,
    swereg_version = "99.1.2",
    computed_at = as.POSIXct("2026-03-05 12:00:00")
  )
  return(plan)
}

# The text of a Word file, one element per paragraph. Empty when the file does
# not exist, so a test fails on its own check and not on the read.
doc_word_text <- function(path) {
  if (!file.exists(path)) {
    return(character(0))
  }
  dir <- withr::local_tempdir()
  utils::unzip(path, files = "word/document.xml", exdir = dir)
  x <- paste(
    readLines(
      file.path(dir, "word/document.xml"),
      warn = FALSE,
      encoding = "UTF-8"
    ),
    collapse = " "
  )
  p <- strsplit(x, "</w:p>", fixed = TRUE)[[1L]]
  p <- gsub("<[^>]+>", "", p)
  for (e in list(
    c("&lt;", "<"),
    c("&gt;", ">"),
    c("&quot;", "\""),
    c("&amp;", "&")
  )) {
    p <- gsub(e[1L], e[2L], p, fixed = TRUE)
  }
  return(trimws(p))
}

# The real stages s1 and s2 on the synthetic skeleton, with a code registry
# and a threshold that one ETT fails. Saved, and ready for
# `tte_stage("feasibility")`. Built once per file.
.doc_cache <- new.env()
doc_staged_plan <- function() {
  if (is.null(.doc_cache$plan)) {
    run <- spr_report_pipeline()
    withr::defer(
      unlink(run$root, recursive = TRUE),
      envir = testthat::teardown_env()
    )
    plan <- run$plan
    # The threshold is the larger of the two smallest expected events, so the
    # ETT that holds it passes and the other one fails.
    plan$spec$min_expected_events_per_arm_per_year <- max(vapply(
      plan$results_ett,
      function(r) min(r$horizon_pp$windows$events_expected),
      numeric(1)
    ))
    plan$code_registry <- doc_registry()
    plan$save()
    .doc_cache$plan <- plan
  }
  return(.doc_cache$plan)
}

# `tte_stage("feasibility")` on that plan: the returned plan, the directory
# of the results and the warnings.
doc_run_stage <- function() {
  testthat::local_mocked_bindings(
    handlers = function(...) invisible(NULL),
    .package = "progressr"
  )
  withr::local_options(list(progressr.enable = getOption("progressr.enable")))
  warned <- character(0)
  utils::capture.output(
    plan <- withCallingHandlers(
      swereg::tte_stage(
        "feasibility",
        doc_staged_plan()$dir_tteplan,
        n_workers = 2L,
        swereg_dev_path = swereg:::.swereg_dev_path()
      ),
      warning = function(w) {
        warned <<- c(warned, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
  )
  return(list(plan = plan, dir = plan$dir_results, warnings = warned))
}
