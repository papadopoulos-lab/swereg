# Fixtures of the generated documents (test-documents-*.R). They need the
# spec helpers of helper-sparse_rule.R, `.ff_plan()` of
# helper-feasibility_follow_up.R, `spr_report_pipeline()` of
# helper-sparse_report.R, and the `.xp_` result builders of
# helper-export_parity.R. Every count and code here is invented.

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

# Two exclusion criteria of every comparison and two of comparison 2. One of
# each two has a name that starts with "No ". `Nose` starts with no such word.
doc_no_criteria <- function(spec) {
  entry <- function(name, variable, window = "lifetime_before_baseline") {
    return(list(
      name = name,
      implementation = list(
        source_variable = variable,
        window = window,
        computed = TRUE
      )
    ))
  }
  spec$exclusion_criteria <- list(
    entry("No earlier event a", "osd_a"),
    entry("Prior event b", "osd_b")
  )
  spec$enrollments[[2L]]$additional_exclusion <- list(
    entry("Nose event", "osd_rare_a", 52L),
    entry("No earlier rare event", "osd_rare_b", 52L)
  )
  return(spec)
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

# The attrition of comparison `k`, per trial and overall. A person enters both
# trials, so the overall persons are fewer than the sum over the trials.
doc_attrition <- function(k) {
  step <- function(criterion, persons, trials) {
    return(data.table::data.table(
      enrollment_period_id = c(1L, 2L, NA),
      criterion = criterion,
      n_persons = persons * k,
      n_person_trials = trials * k,
      n_intervention = c(1000, 100, 1100) * k,
      n_comparator = (trials - c(1000, 100, 1100)) * k
    ))
  }
  return(data.table::rbindlist(list(
    step("before_exclusions", c(70001, 70002, 80003), c(90001, 90002, 180003)),
    step("eligible_age", c(60001, 60002, 70005), c(65001, 65002, 130003)),
    step("landmark_event_free", c(51000, 5100, 52007), c(51011, 5122, 56133))
  )))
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
      ),
      attrition = doc_attrition(k)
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

# `plan` after a full run: the decisions of its feasibility result stand in
# stored s3 results, beside an event count and a rate ratio that no methods
# text prints, and `plan$feasibility` is NULL.
DOC_EVENTS <- 98765.5
DOC_IRR <- 0.4321
doc_results_plan <- function(plan) {
  f <- plan$feasibility
  plan$results_ett <- lapply(f$records, function(r) {
    return(list(
      horizon_pp = r$pp,
      horizon_itt = r$itt,
      rates_pp_trunc = data.table::data.table(events_weighted = DOC_EVENTS),
      irr_pp_trunc = data.table::data.table(IRR = DOC_IRR),
      swereg_version_s3 = f$swereg_version,
      computed_at = as.POSIXct("2026-04-07 12:00:00")
    ))
  })
  plan$feasibility <- NULL
  return(plan)
}

# The stored slots of one estimate: the rates, the rate ratio and the risk
# difference. `k` numbers the ETT and `j` the combination of estimand and
# weight, so every number of the plan is different. The events end in .25,
# which Excel rounds up and `sprintf()` rounds down. The interval of the risk
# difference excludes zero when `k` is even.
DOC_WITHHELD_IRR <- 7.77
doc_estimate <- function(k, j, ett_id, irr = (50 + 4 * k + j) / 100) {
  events <- c(10 * k + j + 0.25, 100 * k + j + 0.25)
  py <- c(1000 * k + 100 * j + 0.4, 40000 * k + 100 * j + 0.4)
  rates <- .xp_rates(
    events[1L],
    py[1L],
    1e5 * events[1L] / py[1L],
    events[2L],
    py[2L],
    1e5 * events[2L] / py[2L]
  )
  rd <- -(10 * k + j) / 1e5
  nnt <- swereg:::.tte_nntb(rd, rd - 5e-5, if (k %% 2 == 0) rd + 5e-5 else 1e-3)
  row <- data.table::data.table(
    ett_id = ett_id,
    rd = rd,
    rd_lo = rd - 5e-5,
    rd_hi = if (k %% 2 == 0) rd + 5e-5 else 1e-3,
    nnt = nnt$nntb,
    nnt_lo = nnt$nntb_lo,
    nnt_hi = nnt$nntb_hi,
    nnt_direction = "benefit",
    n_persons_with_event_intervention = 3,
    n_persons_with_event_comparator = 4,
    conf_level = 0.95,
    interval_status = "ok"
  )
  return(list(
    rates = rates,
    irr = .xp_irr(irr, irr - 0.2, irr + 0.3, 0.04),
    rd = row
  ))
}

# The id of the ETT of one comparison, outcome and horizon.
doc_ett_id <- function(plan, eid, outcome, weeks) {
  e <- plan$ett
  return(e$ett_id[
    e$enrollment_id == eid & e$outcome_name == outcome & e$follow_up == weeks
  ])
}

# `doc_plan()` after a full run that stored every estimate of every ETT. The
# reported ETTs have these special cases:
#   Comparison 1, Outcome B, 1 year: every slot failed.
#   Comparison 1, Outcome B, 3 years: the per-protocol ratio failed.
#   Comparison 2, Outcome B, 3 years: withheld. s3 sets a withheld estimate to
#     NA. Here the numbers stay, so a text that prints them is caught.
#   Comparison 3, Outcome B, 1 year: no event in the intervention arm.
#   Comparison 3, Outcome B, 3 years: no interval of the ratio.
doc_full_plan <- function(change = identity, env = parent.frame()) {
  plan <- doc_results_plan(doc_plan(change, env = env))
  ids <- as.character(swereg:::.plan_ett_reported(plan)$ett_id)
  slots <- swereg:::.ACC_ESTIMATE_SLOTS
  for (k in seq_along(ids)) {
    for (j in seq_along(slots)) {
      v <- doc_estimate(k, j, ids[k])
      for (what in names(v)) {
        plan$results_ett[[ids[k]]][[slots[[j]][[what]]]] <- v[[what]]
      }
    }
  }
  fail <- function(reason) return(list(skipped = TRUE, reason = reason))
  id <- function(eid, outcome, weeks) {
    return(doc_ett_id(plan, eid, outcome, weeks))
  }
  if (length(plan$spec$enrollments) < 3L) {
    return(plan)
  }
  for (j in seq_along(slots)) {
    s <- slots[[j]]
    for (what in c("rates", "irr", "rd")) {
      plan$results_ett[[id("01", "Outcome B", 52L)]][[s[[what]]]] <- fail(
        "the analysis file <x> is empty"
      )
    }
    out <- doc_estimate(90L, j, "x", irr = DOC_WITHHELD_IRR)
    for (what in names(out)) {
      plan$results_ett[[id("02", "Outcome B", 156L)]][[s[[what]]]] <- out[[
        what
      ]]
    }
  }
  plan$results_ett[[id("01", "Outcome B", 156L)]]$irr_pp_trunc <- fail(
    "the model did not converge."
  )
  none <- plan$results_ett[[id("03", "Outcome B", 52L)]]
  none$rates_pp_trunc <- .xp_rates(0, 2000, 0, 12, 4000, 300)
  none$irr_pp_trunc <- .xp_irr(0, 0, 0, NA_real_)
  none$rd_pp_trunc <- data.table::copy(none$rd_pp_trunc)
  data.table::set(
    none$rd_pp_trunc,
    j = c("rd_lo", "rd_hi", "nnt_lo", "nnt_hi"),
    value = NA_real_
  )
  plan$results_ett[[id("03", "Outcome B", 52L)]] <- none
  plan$results_ett[[id("03", "Outcome B", 156L)]]$irr_pp_trunc <- .xp_irr(
    0.88,
    NA_real_,
    NA_real_,
    NA_real_
  )
  return(plan)
}

# `doc_full_plan()` with the subgroup "Sex" of two levels. In comparison 1,
# Outcome A, 1 year, the rule withholds the level "men" of the per-protocol
# estimate, and the intention-to-treat interaction test failed.
doc_subgroup_plan <- function(env = parent.frame()) {
  plan <- doc_full_plan(
    function(s) {
      s$subgroups <- list(list(
        name = "Sex",
        implementation = list(variable = "rd_sex")
      ))
      return(s)
    },
    env = env
  )
  ids <- as.character(swereg:::.plan_ett_reported(plan)$ett_id)
  for (id in ids) {
    for (est in c("pp", "itt")) {
      add <- if (est == "pp") 0 else 0.1
      new <- list(
        .xp_subgroup(
          c("all", "men", "women"),
          c(9.91, 0.61, 1.48) + add,
          c(9.81, 0.42, 1.31) + add,
          c(9.99, 0.88, 1.74) + add,
          c(0.5, 0.008, 0.001)
        ),
        .xp_emtest(if (est == "pp") 0.0004 else 0.42, 2.43, 1.9, 3.1, "rd_sex"),
        lapply(c(men = "men", women = "women"), function(lv) {
          return(list(
            withheld = FALSE,
            exempt = FALSE,
            status = swereg:::.HORIZON_STATUS_PASS
          ))
        })
      )
      slots <- paste0(c("subgroup", "emtest", "hsub"), "_rd_sex_", est)
      plan$results_ett[[id]][slots] <- new
    }
  }
  id <- doc_ett_id(plan, "01", "Outcome A", 52L)
  plan$results_ett[[id]]$hsub_rd_sex_pp$men <- list(
    withheld = TRUE,
    exempt = FALSE,
    status = paste0(swereg:::.HORIZON_STATUS_PREFIX, ": year 1")
  )
  plan$results_ett[[id]]$emtest_rd_sex_itt <- list(
    skipped = TRUE,
    reason = "singular fit"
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
