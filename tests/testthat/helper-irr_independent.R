# The plan, outputs and comparison of test-no-rate-ratio.R.
# dev/generate_irr_independent_fixture.R sources this file as well, so the
# fixture and the test read each output in the same way.
#
# The plan has two comparisons, and the second is exempt from the
# minimum-events rule. It has two outcomes, two horizons, both estimands,
# deaths, stops of the treatment, the rare-condition rule and two subgroups.
# The level "thin" of the subgroup "Group" holds about 40 persons. At a rule
# value of 2, it passes for Outcome A, and the rule withholds it for Outcome B
# in comparison 01. The censoring models are GLMs, and iri_build_plan() gives
# the linear algebra one thread, so the machine load changes no estimate.

IRI_FIXTURE <- "irr-independent-a7d26aa7.rds"

# The skeleton of the plan: spr_skeleton() with deaths, a second outcome and
# two subgroup variables.
iri_skeleton <- function() {
  sk <- spr_skeleton(n_persons = 1600L)
  weeks <- sort(unique(sk$isoyearweek))
  week <- match(sk$isoyearweek, weeks)
  last <- 60L + (sk$id * 37L) %% (length(weeks) - 60L)
  dies <- sk$id %% 6L == 0L
  data.table::set(sk, j = "rd_death_any_cause", value = dies & week == last)
  .tte_keep <- which(!dies | week <= last)
  sk <- sk[.tte_keep]
  event <- withr::with_seed(5, stats::rbinom(nrow(sk), 1L, 0.004))
  data.table::set(sk, j = "osd_b", value = as.logical(event))
  sex <- ifelse(sk$id %% 2L == 0L, "men", "women")
  group <- ifelse(sk$id %% 37L == 0L, "thin", "thick")
  data.table::set(sk, j = "rd_sex", value = sex)
  data.table::set(sk, j = "rd_grp", value = group)
  data.table::setkeyv(sk, c("id", "isoyearweek"))
  # Every fifth treated person stops 20 weeks after the start, so the
  # per-protocol results differ from the intention-to-treat results. Nobody
  # of the level "thin" stops, so that level keeps enough events to pass the
  # rule for Outcome A.
  week <- match(sk$isoyearweek, weeks)
  start <- stats::ave(
    ifelse(sk$rd_tx %in% "treated", week, Inf),
    sk$id,
    FUN = min
  )
  stops <- which(
    sk$id %% 5L == 0L & sk$rd_grp == "thick" & week >= start + 20L
  )
  data.table::set(sk, i = stops, j = "rd_tx", value = "control")
  return(sk)
}

iri_spec <- function(last_week) {
  named <- function(name, variable) {
    return(list(name = name, implementation = list(variable = variable)))
  }
  spec <- spr_report_spec()
  spec$admin_censoring_isoyearweek <- last_week
  spec$outcomes <- list(
    c(
      named("Outcome A", "osd_a"),
      list(role = "primary", description = "invented event.")
    ),
    c(
      named("Outcome B", "osd_b"),
      list(role = "secondary", description = "invented event.")
    )
  )
  spec$follow_up <- list(
    list(label = "6 months", weeks = 26L),
    list(label = "1 year", weeks = 52L)
  )
  subgroups <- list(named("Sex", "rd_sex"), named("Group", "rd_grp"))
  spec$confounders <- c(spec$confounders, subgroups)
  spec$subgroups <- subgroups
  spec$min_expected_events_per_arm_per_year <- 2
  spec$enrollments[[2L]]$minimum_events_rule_exempt <- TRUE
  return(spec)
}

# All stages of the plan below `root`, through tte_stage(). Returns the plan
# after s3, and the documents and the workbook of the feasibility stage.
iri_build_plan <- function(root, n_workers = 4L) {
  # Workers inherit the thread limits for the numerical comparison.
  withr::local_envvar(OMP_NUM_THREADS = "1", OPENBLAS_NUM_THREADS = "1")
  dirs <- file.path(root, c("spec", "tteplan", "results", "meta"))
  for (d in dirs) {
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
  }
  sk <- iri_skeleton()
  skeleton <- file.path(dirs[2L], SPR_SKELETON)
  qs2::qs_save(sk, skeleton)
  spr_write_spec(doc_ready(iri_spec(max(sk$isoyearweek))), dirs[1L])
  plan <- suppressMessages(swereg::tteplan_from_spec_and_registrystudy(
    study = list(skeleton_files = skeleton, data_meta_dir = dirs[4L]),
    candidate_dir_spec = dirs[1L],
    candidate_dir_tteplan = dirs[2L],
    candidate_dir_results = dirs[3L],
    spec_version = "v001",
    document_sources = doc_sources(),
    check_skeletons = FALSE
  ))
  plan$code_registry <- doc_registry()
  plan$save()
  # tte_stage() sets global progress handlers, which R refuses inside a call
  # that has handlers of its own.
  testthat::local_mocked_bindings(
    handlers = function(...) invisible(NULL),
    .package = "progressr"
  )
  withr::local_options(list(progressr.enable = getOption("progressr.enable")))
  log <- list()
  stage <- function(name, ...) {
    log[[name]] <<- suppressWarnings(utils::capture.output(
      plan <<- suppressMessages(swereg::tte_stage(
        name,
        dirs[2L],
        n_workers = n_workers,
        swereg_dev_path = swereg:::.swereg_dev_path(),
        ...
      ))
    ))
    return(invisible(NULL))
  }
  stage("s1", check_skeletons = FALSE)
  stage("s2", estimate_ipcw_pp_with_gam = FALSE)
  stage("feasibility")
  documents <- iri_documents(plan, "feasibility")
  workbook <- iri_workbook(file.path(plan$dir_results, "feasibility.xlsx"))
  stage("s3")
  return(list(
    plan = plan,
    feasibility = list(documents = documents, workbook = workbook),
    s3_lines = grep("^s3: ", log$s3, value = TRUE)
  ))
}

# The Markdown of the four documents.
iri_documents <- function(plan, stage) {
  text <- swereg:::.TTE_DOCUMENT_TEXT
  if (stage == "feasibility") {
    text <- text[names(text) != "results_autogenerated"]
  }
  return(lapply(text, function(f) return(iri_try(f(plan, stage)))))
}

# The cells of each sheet, as text and without a header row.
iri_workbook <- function(path) {
  sheets <- openxlsx::getSheetNames(path)
  out <- lapply(sheets, function(s) {
    x <- openxlsx::read.xlsx(
      path,
      sheet = s,
      colNames = FALSE,
      skipEmptyRows = FALSE,
      skipEmptyCols = FALSE
    )
    x <- as.matrix(as.data.frame(lapply(x, as.character)))
    dimnames(x) <- NULL
    return(x)
  })
  return(stats::setNames(out, sheets))
}

# The distribution of each weight in each analysis file, by arm.
iri_weights <- function(plan) {
  out <- list()
  cols <- c(
    "ipw",
    "ipw_trunc",
    "ipcw_pp",
    "analysis_weight_pp",
    "analysis_weight_pp_trunc"
  )
  for (which_file in c("file_analysis", "file_analysis_itt")) {
    for (file in plan$ett[[which_file]]) {
      enr <- swereg::qs2_read(file.path(plan$dir_tteplan, file), nthreads = 1L)
      arm <- enr$data[[enr$design$treatment_var]]
      for (col in intersect(cols, names(enr$data))) {
        out[[paste(file, col)]] <- lapply(
          split(enr$data[[col]], arm),
          function(w) {
            return(c(
              n = length(w),
              missing = sum(is.na(w)),
              sum = sum(w),
              squares = sum(w^2),
              stats::quantile(w, c(0, 0.01, 0.25, 0.5, 0.75, 0.99, 1))
            ))
          }
        )
      }
    }
  }
  return(out)
}

IRI_ACCESSORS <- c(
  "get_estimates",
  "get_curves",
  "get_subgroups",
  "get_baselines",
  "get_adherence",
  "get_attrition",
  "get_matching",
  "get_horizon_windows",
  "get_protocol_table",
  "get_sparse_decision"
)

IRI_PRINTED <- c(
  "print",
  "print_spec_summary",
  "print_target_checklist",
  "results_summary"
)

# The exhibits of `$export()`. `forest = FALSE` leaves the forest plots out.
iri_manifest <- function(forest) {
  survival <- lapply(c("osd_a", "osd_b"), function(o) {
    return(list(
      type = "survival",
      label = paste0("survival_", o),
      enrollment = "01",
      outcome = o,
      follow_up = 52L,
      age_group = "40_80",
      estimands = c("pp", "itt")
    ))
  })
  other <- list(
    list(type = "consort", enrollment = "01"),
    list(type = "table1", enrollment = "02")
  )
  forests <- lapply(c(TRUE, FALSE), function(rd) {
    return(list(
      type = "forest",
      label = if (rd) "forest_rd" else "forest_plain",
      estimands = c("pp", "itt"),
      exposures = list(first = c("ETT00002", "ETT00004"), second = "ETT00006"),
      risk_difference = rd
    ))
  })
  return(c(survival, other, if (forest) forests))
}

# The value of `expr`. An error becomes the text "stopped: <message>", so the
# comparison names the output that stopped and goes on with the next one.
iri_try <- function(expr) {
  return(tryCatch(
    suppressMessages(suppressWarnings(expr)),
    error = function(e) return(paste("stopped:", conditionMessage(e)))
  ))
}

# Every output of the plan after s3, keyed by name. The files go to `dir`.
iri_outputs <- function(plan, dir, forest = TRUE) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  # So that `$results_summary()` prints each ETT on one line.
  withr::local_options(list(width = 200L))
  accessors <- lapply(stats::setNames(nm = IRI_ACCESSORS), function(a) {
    return(iri_try(get(a, envir = plan)()))
  })
  printed <- lapply(stats::setNames(nm = IRI_PRINTED), function(m) {
    return(iri_try(utils::capture.output(get(m, envir = plan)())))
  })
  printed$tteplan_osf_text <- iri_try(as.character(unlist(
    swereg::tteplan_osf_text(plan$spec_path)
  )))
  exhibits <- file.path(dir, "exhibits")
  written <- character(0)
  steps <- list(
    export_tables = function() {
      return(plan$export_tables(path = file.path(dir, "tables.xlsx")))
    },
    excel_spec_summary = function() {
      return(plan$excel_spec_summary(path = file.path(dir, "spec.xlsx")))
    },
    export = function() {
      return(plan$export(iri_manifest(forest), exhibits))
    },
    write_documents = function() {
      written <<- basename(plan$write_documents("results"))
      return(NULL)
    }
  )
  writers <- lapply(steps, function(step) {
    return(iri_try({
      utils::capture.output(step())
      "written"
    }))
  })
  csv <- list.files(exhibits, "[.]csv$", full.names = TRUE)
  decisions <- lapply(stats::setNames(nm = c("pp", "itt")), function(est) {
    return(iri_try(
      swereg:::.acc_horizon_records(plan, est, subgroups = TRUE)
    ))
  })
  return(list(
    accessors = accessors,
    printed = printed,
    writers = writers,
    decisions = decisions,
    documents = iri_documents(plan, "results"),
    # Markdown where the machine has no pandoc.
    document_files = sort(sub("[.](docx|md)$", "", written), method = "radix"),
    tables = iri_try(iri_workbook(file.path(dir, "tables.xlsx"))),
    feasibility = iri_try(iri_workbook(file.path(dir, "feasibility.xlsx"))),
    spec = iri_try(iri_workbook(file.path(dir, "spec.xlsx"))),
    results = iri_try(iri_results(file.path(dir, "results.qs2"))),
    table1_csv = lapply(csv, data.table::fread, colClasses = "character"),
    files = sort(list.files(dir, recursive = TRUE), method = "radix")
  ))
}

# Every text of `x` that iri_try() wrote for an output that stopped.
iri_stopped <- function(x, at = "") {
  if (is.list(x)) {
    keys <- names(x)
    if (is.null(keys)) {
      keys <- as.character(seq_along(x))
    }
    return(unlist(lapply(seq_along(x), function(i) {
      return(iri_stopped(x[[i]], paste0(at, "/", keys[i])))
    })))
  }
  if (is.character(x) && length(x) == 1L && grepl("^stopped: ", x)) {
    return(paste0(at, " ", x))
  }
  return(character(0))
}

# `results.qs2` without the fields that name the run and the machine: the run
# ids, the versions, and the manifest with file times and package versions.
iri_results <- function(path) {
  x <- qs2::qs_read(path)
  run_ids <- c("s1_run_id", "s2_run_id")
  x$ett <- as.list(x$ett)[setdiff(names(x$ett), run_ids)]
  drop <- c(
    run_ids,
    "swereg_version",
    "swereg_version_computing",
    "manifest"
  )
  return(x[setdiff(names(x), drop)])
}

# `x` with the root, the versions and the times of the run replaced.
iri_mask <- function(x, root) {
  if (is.list(x)) {
    for (i in seq_along(x)) {
      if (!is.null(x[[i]])) {
        x[[i]] <- iri_mask(x[[i]], root)
      }
    }
    return(x)
  }
  if (inherits(x, "POSIXt")) {
    return(rep("<time>", length(x)))
  }
  if (!is.character(x)) {
    return(x)
  }
  version <- function(package) {
    return(as.character(utils::packageVersion(package)))
  }
  x[] <- gsub(root, "<root>", x, fixed = TRUE)
  x[] <- gsub("\033\\[[0-9;]*m", "", x)
  x[] <- gsub(version("swereg"), "<swereg>", x, fixed = TRUE)
  x[] <- gsub(version("data.table"), "<data.table>", x, fixed = TRUE)
  x[] <- gsub(R.version.string, "<R>", x, fixed = TRUE)
  day <- "[0-9]{4}-[0-9]{2}-[0-9]{2}"
  x[] <- gsub(paste0(day, " [0-9]{2}:[0-9]{2}:[0-9]{2}"), "<time>", x)
  x[] <- gsub(paste0("^Date: ", day), "Date: <day>", x)
  # The documents write the day of the run as "5 March 2026".
  written <- paste0(
    "[0-9]{1,2} (",
    paste(month.name, collapse = "|"),
    ") [0-9]{4}"
  )
  x[] <- gsub(written, "<day>", x)
  return(x)
}

# The places where two values differ, as text. Numbers agree within the
# relative tolerance `tol`. Two texts that are both numbers are compared as
# numbers, because a workbook cell is read as text.
iri_diff <- function(got, want, tol, at = "") {
  if (is.list(want) || is.list(got)) {
    if (!is.list(want) || !is.list(got)) {
      return(paste0(at, ": a list against ", class(want)[1L]))
    }
    if (!identical(names(got), names(want)) || length(got) != length(want)) {
      odd <- c(
        setdiff(names(got), names(want)),
        setdiff(names(want), names(got))
      )
      return(paste0(
        at,
        ": names or length differ (",
        length(got),
        " against ",
        length(want),
        "): ",
        toString(odd)
      ))
    }
    keys <- names(want)
    if (is.null(keys)) {
      keys <- as.character(seq_along(want))
    }
    return(unlist(lapply(seq_along(want), function(i) {
      return(iri_diff(got[[i]], want[[i]], tol, paste0(at, "/", keys[i])))
    })))
  }
  if (!identical(dim(got), dim(want)) || length(got) != length(want)) {
    return(paste0(
      at,
      ": size ",
      paste(c(dim(got), length(got)), collapse = "x"),
      " against ",
      paste(c(dim(want), length(want)), collapse = "x")
    ))
  }
  if (length(want) == 0L) {
    return(character(0))
  }
  if (is.factor(got)) {
    got <- as.character(got)
  }
  if (is.factor(want)) {
    want <- as.character(want)
  }
  bad <- which(!iri_same(got, want, tol))
  if (length(bad) == 0L) {
    return(character(0))
  }
  return(paste0(
    at,
    "[",
    bad[1L],
    "]: ",
    format(got[bad[1L]], digits = 16L),
    " against ",
    format(want[bad[1L]], digits = 16L),
    " (",
    length(bad),
    " of ",
    length(want),
    " differ)"
  ))
}

iri_same <- function(got, want, tol) {
  if (is.function(want) || is.environment(want)) {
    return(identical(got, want))
  }
  same <- (is.na(got) & is.na(want)) | (got == want) %in% TRUE
  if (is.numeric(want) != is.numeric(got)) {
    return(rep(FALSE, length(want)))
  }
  a <- suppressWarnings(as.numeric(got))
  b <- suppressWarnings(as.numeric(want))
  near <- abs(a - b) <= tol * pmax(1, abs(b))
  return(same | near %in% TRUE)
}


# The columns of the rate ratio, by hand.
IRI_ESTIMATE_COLS <- c(
  "irr",
  "irr_lo",
  "irr_hi",
  "irr_pvalue",
  "irr_estimable",
  "irr_stored",
  "irr_interval_stored"
)
IRI_SUBGROUP_COLS <- c(
  "strata_stored",
  "measure",
  "irr",
  "irr_lo",
  "irr_hi",
  "irr_pvalue",
  "em_pvalue",
  "ratio_of_irrs",
  "ratio_lo",
  "ratio_hi"
)
# The lines of `$results_summary()` without the status columns `drop`, and with
# single spaces. The status columns are the last words of each line.
iri_summary_columns <- function(lines, drop) {
  words <- strsplit(trimws(lines), " +")
  status <- intersect(c("irr", "rates", "rd"), words[[1L]])
  rows <- grepl(
    "^(enrollment ett_id|<char> <char>|[0-9]+: )",
    trimws(gsub(
      " +",
      " ",
      lines
    ))
  )
  out <- vapply(
    seq_along(words),
    function(i) {
      w <- words[[i]]
      if (rows[i]) {
        n <- length(w) - length(status)
        w <- c(w[seq_len(n)], w[n + which(!status %in% drop)])
      }
      return(paste(w, collapse = " "))
    },
    character(1)
  )
  return(out)
}


# Change only specified occurrences in the expected output. The workbook
# matrices use column-major indices. The archived objects stay unchanged.
iri_wording <- function(x, where, old, new, times = 1L) {
  n <- lengths(regmatches(x[where], gregexpr(old, x[where], fixed = TRUE)))
  testthat::expect_identical(
    unname(n),
    rep_len(as.integer(times), length(where))
  )
  x[where] <- gsub(old, new, x[where], fixed = TRUE)
  return(x)
}

iri_no_fit <- "If no person-trial in a group is censored for a given cause, its factor is one and no model is fitted."
iri_glm <- paste(
  "The censoring models were specified separately in each arm.",
  "The loss and deviation models were specified as generalized linear models."
)
iri_unknown <- paste(
  "The pooling of the arms was not recorded.",
  "The model type was not recorded."
)
iri_planned <- paste(
  "With the default settings, s2 will fit the censoring models separately in each arm.",
  "It will use generalized additive models for loss to follow-up and deviation during follow-up."
)

iri_smaller <- function(x, where) {
  return(iri_wording(x, where, "the smallest arm", "at least one arm"))
}

iri_exclusions <- function(x, where) {
  x <- iri_smaller(x, where)
  return(iri_wording(
    x,
    where,
    "10 persons at baseline in at least one arm",
    "10 persons in at least one arm"
  ))
}

iri_balance <- function(x, where) {
  return(iri_wording(x, where, "covariate balance", "confounder balance"))
}

iri_models <- function(x, where, fit) {
  return(iri_wording(
    x,
    where,
    "Three models in each arm.",
    paste("Three censoring models.", fit, iri_no_fit)
  ))
}

iri_protocol_terms <- function(x, where, fit) {
  x <- iri_wording(
    x,
    where - 4L,
    "the covariates taken",
    "the confounders taken"
  )
  x <- iri_wording(x, where, "three models in each arm,", "three models,")
  return(iri_wording(
    x,
    where,
    "The time-zero model also",
    paste(fit, iri_no_fit, "The time-zero model also")
  ))
}

iri_osf_weights <- function(x) {
  x <- iri_wording(x, 6, "three models in each arm,", "three models,")
  return(iri_wording(
    x,
    6,
    "Follow-up is divided",
    paste(iri_planned, iri_no_fit, "Follow-up is divided")
  ))
}

iri_osf_articles <- function(x, doc = FALSE) {
  fields <- if (doc) c(147L, 151L, 169L) else c(6L, 7L, 10L)
  x <- iri_wording(
    x,
    fields[1],
    "as described in its methods article (https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html)",
    "(https://papadopoulos-lab.github.io/swereg/articles/tte-choice.html#sequential-trials)"
  )
  x <- iri_wording(
    x,
    fields[2],
    "as described in section 1.8.9 of the methods article.",
    "as described under Time terms in Weights (https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#time-terms)."
  )
  return(iri_wording(
    x,
    fields[3],
    "The rules are given in section 1.8.7 of the methods article (https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html).",
    "See Missing data in Weights (https://papadopoulos-lab.github.io/swereg/articles/tte-weights.html#missing-data)."
  ))
}

iri_osf_terms <- function(x, doc = TRUE, candidates = 5L) {
  x <- iri_osf_articles(x, doc)
  if (doc) {
    x <- iri_wording(
      x,
      161,
      "Estimates in subgroups are not covered.",
      "In subgroup analyses, the rule is also applied to each level of the subgroup."
    )
    x <- iri_wording(
      x,
      c(127, 129, 137, 141, 165, 169),
      "covariate",
      "confounder",
      c(1, 2, 5, 2, 2, 3)
    )
  } else {
    x <- iri_wording(
      x,
      c(5, 9, 10, 12),
      "covariate",
      "confounder",
      c(2, 1, 3, candidates)
    )
    x <- iri_osf_weights(x)
  }
  x <- iri_wording(
    x,
    if (doc) 73 else 1,
    "loss of observation",
    "loss to follow-up"
  )
  return(iri_wording(x, if (doc) 165 else 9, "the smaller arm", "every arm"))
}

iri_terms <- function(x, sap) {
  x <- iri_wording(
    x,
    if (sap) 61 else 67,
    "the smaller arm",
    "at least one arm"
  )
  x <- iri_wording(
    x,
    if (sap) 95 else c(49, 73),
    "Loss of observation",
    "Loss to follow-up"
  )
  x <- iri_wording(
    x,
    if (sap) c(95, 111, 119, 141, 151) else c(49, 59, 73),
    "loss of observation",
    "loss to follow-up",
    if (sap) c(1, 1, 2, 4, 1) else c(2, 1, 2)
  )
  x <- iri_wording(
    x,
    if (sap) 141 else 73,
    "weights, estimated separately in each arm.",
    paste("weights.", iri_glm, iri_no_fit)
  )
  x <- iri_wording(
    x,
    if (sap) 145 else 73,
    "all person-trials, including",
    "all person-trials in the fitting group, including"
  )
  return(iri_wording(
    x,
    if (sap) 145 else 73,
    "the proportion of person-trials that deviate",
    "the proportion of that group that deviate"
  ))
}

iri_sap <- function(x) {
  x <- iri_terms(x, TRUE)
  x <- iri_wording(
    x,
    119,
    "weights, and therefore also assumes",
    "weights. It assumes"
  )
  x <- iri_wording(
    x,
    141,
    "discrete-time generalised additive models",
    "discrete-time models"
  )
  x <- iri_wording(
    x,
    141,
    "For loss to follow-up or deviation",
    "Let $a$ denote the group used to fit the model, either one arm or both arms pooled. For loss to follow-up or deviation"
  )
  x <- iri_wording(
    x,
    141,
    "$j$ of arm $a$, the model is",
    "$j$, the model in group $a$ is"
  )
  x <- iri_wording(
    x,
    143,
    "A_m = a) = s",
    "u_{m,j}, c_{m,j}, L_{m,j}, \\Delta_{m,j}) = \\alpha^r_{a,0} + s"
  )
  x <- iri_wording(
    x,
    145,
    "that group that deviate",
    "that group that deviates"
  )
  x <- iri_wording(
    x,
    145,
    "The numerator models include only the time since time zero.",
    "The numerator models use the time since time zero and the same log interval length offset."
  )
  x <- iri_wording(
    x,
    151,
    " If no person-trial is censored for one of the three reasons, the corresponding factor is 1.",
    ""
  )
  return(iri_wording(
    x,
    161,
    "| Penalised spline |",
    "| Penalised spline for an additive model, natural cubic spline with 3 degrees of freedom for a generalised linear model |"
  ))
}

iri_method_terms <- function(x) {
  x <- iri_terms(x, FALSE)
  x <- iri_wording(
    x,
    59,
    "For the per-protocol effect,",
    "The intention-to-treat analysis used no censoring weights. It assumed that loss to follow-up was independent of the outcome. For the per-protocol effect,"
  )
  x <- iri_wording(
    x,
    59,
    "models for the censoring weights.",
    "models for the censoring weights, and on positivity of continued adherence."
  )
  x <- iri_wording(
    x,
    73,
    "zero. Each time term was a penalised spline if there were enough distinct values, and a simpler term otherwise.",
    paste(
      "zero as a predictor. All four models used the complementary log-log link with the log interval length as an offset.",
      "With enough distinct values, additive models used penalised splines and generalised linear models used natural cubic splines."
    )
  )
  x <- iri_wording(
    x,
    75,
    "We assessed the balance",
    paste(
      "The percentiles of the per-protocol weight were calculated over all intervals of one comparison, outcome and horizon, in both arms and all trials.",
      "The intention-to-treat weight was truncated once per comparison. We assessed the balance"
    )
  )
  return(iri_wording(
    x,
    91,
    "Estimates in subgroups are not covered.",
    "In subgroup analyses, the rule was also applied to each level of the subgroup."
  ))
}

# The old estimates contain the unweighted events for all eight ETTs.
# Check both counts against that record, keeping the rates and time verbatim.
iri_counts <- function(x, estimates) {
  x <- iri_wording(
    x,
    19,
    "Numbers of events and person-years were weighted with the truncated inverse probability weights, and numbers of events are therefore given to one decimal.",
    paste(
      "Event counts were unweighted. Each person-trial contributed at most one observed event.",
      "Rates divided weighted events by weighted person-years, with truncated inverse probability weights."
    )
  )
  pp <- estimates[estimates$weights == "truncated" & estimates$estimand == "pp"]
  testthat::expect_identical(pp$ett_id, sprintf("ETT%05d", 1:8))
  for (i in seq_len(8L)) {
    at <- c(25, 27, 33, 35)[ceiling(i / 2)]
    x <- iri_wording(
      x,
      at,
      sprintf("%.1f events during", pp$events_int[i]),
      paste(pp$events_unweighted_int[i], "events during")
    )
    x <- iri_wording(
      x,
      at,
      sprintf("%.1f during", pp$events_cmp[i]),
      paste(pp$events_unweighted_cmp[i], "during")
    )
  }
  # The sentence now says which numbers are observed and which are weighted.
  at <- c(25, 27, 33, 35)
  x[at] <- gsub(
    " events during ([0-9,]+) person-years",
    " events observed during \\1 weighted person-years",
    x[at]
  )
  x[at] <- gsub(", with rates of ", ", with weighted rates of ", x[at])
  return(x)
}

# In the frozen outputs only, change the one sentence that now uses the
# OSF definition. Each specified cell or paragraph MUST contain it once.
iri_landmark <- function(x, where) {
  old <- "Time zero is a landmark: the first week after the enrollment period closes."
  new <- "Time zero is a landmark: the first week after the end of the enrollment period."
  n <- lengths(regmatches(x, gregexpr(old, x, fixed = TRUE)))
  testthat::expect_identical(which(n > 0L), where)
  testthat::expect_true(all(n[where] == 1L))
  x[where] <- sub(old, new, x[where], fixed = TRUE)
  return(x)
}

# The old protocol and workbook name the former model and threshold rule.
iri_protocol <- function(x) {
  x <- sub(
    "Outcome model: survey-weighted [^\n]+",
    "Relative effect: risk ratio at the end of follow-up",
    x
  )
  return(sub(
    "the rate ratio, risk difference and number needed to treat of that estimand read NE[.].*levels fails, except in an exempt comparison[.]",
    paste(
      "the risk difference, risk ratio and number needed to treat read NE.",
      "Its subgroup estimates and joint tests read NE too, except in an exempt comparison.",
      "The estimates for a subgroup level also read NE when that level fails the rule, except in an exempt comparison.",
      "The joint test of equal risk differences reads NE when any level fails, except in an exempt comparison."
    ),
    x
  ))
}

iri_provenance <- function(x) {
  x <- sub("rates and IRRs", "rates, risk differences and risk ratios", x)
  x <- sub("IRRs, RDs", "rates, RDs", x)
  return(sub(
    "Stratified IRRs by subgroup (PP and ITT) + interaction test",
    "Risk differences and risk ratios by subgroup (PP and ITT)",
    x,
    fixed = TRUE
  ))
}

# Keep the numbers in the revised methods paragraphs. Compare every other
# paragraph verbatim. Indices refer to the frozen fixture.
iri_numbers <- function(x, where) {
  z <- x[where]
  nums <- regmatches(z, gregexpr("[0-9]+([.][0-9]+)?", z))
  x[where] <- vapply(nums, toString, character(1))
  return(x)
}

# Only the new templates print the investigator's answers. The answers are
# fixed by doc_ready(iri_spec(...)), independently of the rendered files.
iri_question <- "Which strategy has lower risk?"
iri_choice <- paste(
  "The primary analysis compares Treated with Control in comparison 1",
  "(Treated vs control 01) for the outcome Outcome A. It estimates the",
  "per-protocol risk difference at 6 months (26 weeks), with truncated weights."
)
iri_roles <- paste(
  "Comparison 1 (Treated vs control 01) is a main comparison.",
  "Comparison 2 (Treated vs control 02) is a sensitivity analysis."
)
iri_registers <- paste(
  "The example register records weekly visits. January 2010 through December 2023.",
  "All residents of Example County. Each person has a distinct identifier."
)

# The lead-ins, the joint test and the categories of the OSF text changed. The
# fixture specification lists no categories.
iri_lead_ins <- function(x) {
  x <- sub("(^|\n)Inclusion criteria:", "\\1The inclusion criteria are:", x)
  x <- sub("(^|\n)Exclusion criteria:", "\\1The exclusion criteria are:", x)
  x <- sub("Rare confounders: each", "Each", x, fixed = TRUE)
  x <- sub("Rare conditions: each", "Each", x, fixed = TRUE)
  x <- sub(" The categories are listed under 'Code list'.", "", x, fixed = TRUE)
  # The results give no risks by level.
  x <- sub(
    "the risk in each arm, the risk difference",
    "the risk difference",
    x
  )
  # An estimate without an interval is reported too.
  x <- sub(
    "Each (effect|estimate) is reported with (its|a) (two-sided )?95% confidence interval[.]",
    "Each reported \\1 has a \\395% confidence interval, if one can be computed.",
    x
  )
  return(sub(
    "One joint Wald test assesses",
    "One joint Wald test of effect modification assesses",
    x,
    fixed = TRUE
  ))
}

iri_registration <- function(x, old) {
  if (old) {
    # The old form had blanks for subjects, authors and dates.
    x <- x[-c(3, 5, 15, 19, 23, 27, 31, 37, 39, 41, 47, 51, 83, 85, 181)]
  } else {
    at <- c(3, 5, 15, 19, 21, 25, 29, 33, 35, 41, 43, 45, 51, 55, 87, 177, 185)
    testthat::expect_identical(
      x[at],
      c(
        "Unregistered",
        "We did not register this study.",
        "A fictional comparison.",
        "A. Author",
        "B. Author",
        "CC BY",
        "Epidemiology",
        "Synthetic",
        "Example",
        iri_question,
        iri_choice,
        iri_roles,
        "No prior access.",
        "No prior decisions.",
        iri_registers,
        "We also analyse comparison 2 (Treated vs control 02) with the same methods.",
        "No participants. Approval does not apply."
      )
    )
    x <- x[-c(at, 20, 34)]
  }
  return(x[nzchar(x)])
}

# The lines of the only table with this header.
iri_table <- function(x, header) {
  at <- which(startsWith(x, paste0(header, "\n")))
  testthat::expect_length(at, 1L)
  return(strsplit(x[at], "\n")[[1L]])
}

# The two flow tables have one header. Check the original comparison
# labels against the arm table and retain every count and step in order.
iri_flow <- function(x, old) {
  if (old) {
    tables <- x[c(81, 85)]
    lines <- lapply(strsplit(tables, "\n"), function(t) {
      testthat::expect_identical(
        t[1L],
        "| Step | Persons | Person-trials | Treated | Control |"
      )
      return(t[-(1:2)])
    })
    for (label in sub(":$", "", x[c(79, 83)])) {
      testthat::expect_match(x[89], label, fixed = TRUE)
    }
    return(c(paste(1, lines[[1L]]), paste(2, lines[[2L]])))
  }
  header <- "| Comparison | Step | Persons | Person-trials | Intervention | Comparator |"
  lines <- iri_table(x, header)
  return(sub("^\\| ", "", lines[-(1:2)]))
}

iri_matrix <- function(x, old) {
  if (old) {
    bullets <- function(i) return(sub("^- ", "", strsplit(x[i], "\n")[[1L]]))
    row <- function(role, items, uses = "Yes | Yes") {
      return(paste("|", role, items, "|", uses, "|"))
    }
    return(sort(c(
      row("Include", bullets(51)),
      row("Include", bullets(55), "Yes | No"),
      row("Include", bullets(59), "No | Yes"),
      row("Exclude", bullets(63)),
      row("Adjust for", bullets(127))
    )))
  }
  cells <- iri_table(x, "| Criterion | Comparison 1 | Comparison 2 |")
  return(sort(cells[-(1:2)]))
}

# The fixture has one line per withheld estimate, "- Comparison, Outcome, ...".
# The documents now put them under their comparison and outcome.
iri_flat <- function(lines) {
  top <- ""
  out <- lapply(lines, function(line) {
    if (grepl("^- Comparison .*:$", line)) {
      top <<- sub(":$", "", line)
      return(character())
    }
    if (!grepl("^  - (Outcome [AB]|All outcomes): ", line)) {
      return(line)
    }
    label <- sub("^  - ([^:]*): .*$", "\\1", line)
    if (label == "All outcomes") {
      label <- c("Outcome A", "Outcome B")
    }
    text <- strsplit(
      sub("^  - [^:]*: ", "", line),
      "(?<=[.]) (?=[0-9]+ (year|month|week))",
      perl = TRUE
    )[[1L]]
    return(paste0(
      top,
      ", ",
      rep(label, each = length(text)),
      ", ",
      text
    ))
  })
  return(unlist(out))
}

# The wording of the SAP and the methods text has its own tests. Here their
# data MUST agree with the fixture: the persons and person-trials, the withheld
# estimates, the exempt comparisons and the references.
iri_data <- function(x) {
  lines <- iri_flat(unlist(strsplit(x, "\n", fixed = TRUE)))
  # The reference list of the methods text has hyphens, and that of the SAP
  # numbers in the order of first citation.
  refs <- sub(
    "^(- |\\[[0-9]+\\] )",
    "",
    grep(" DOI | arXiv:", lines, value = TRUE)
  )
  # The software sentence no longer cites this package.
  refs <- refs[!grepl("TrialEmulation: An R Package", refs, fixed = TRUE)]
  items <- grep("^- .*(horizon is|horizon:)", lines, value = TRUE)
  items <- sub(
    "Longest reportable horizon: none",
    "No horizon is reportable",
    items
  )
  items <- sub(
    "Longest reportable horizon:",
    "The longest reportable horizon is",
    items
  )
  return(c(
    grep("^\\| Comparison [0-9] ", lines, value = TRUE),
    items,
    # The planned methods text has the present tense.
    sub(
      " was exempt",
      " is exempt",
      grep("exempt from the minimum-events rule[.]$", lines, value = TRUE)
    ),
    sort(refs)
  ))
}

iri_design <- function(s, m, old) {
  return(list(
    sap = c(iri_data(s), iri_flow(s, old), iri_matrix(s, old)),
    methods = iri_data(m)
  ))
}

iri_methods <- function(d, old, planned) {
  sap <- d$sap_autogenerated
  methods <- d$methods_autogenerated
  if (old) {
    # The model, equation, interpretation and one reference leave the SAP.
    sap[219] <- sub("\n\n\\[9\\] Thompson.*$", "", sap[219])
    sap <- sap[-c(159:164, 173:174)]
    # The last sentence of the interval paragraph stays.
    methods[81] <- sub("^.* All confidence", "All confidence", methods[81])
    methods[113] <- sub("- Thompson WA Jr[.][^\n]+\n", "", methods[113])
    methods <- methods[-(77:78)]
    sap <- iri_sap(sap)
    methods <- iri_method_terms(methods)
    osf <- iri_osf_terms(d$osf_autogenerated)
    osf <- iri_wording(
      osf,
      173,
      paste(
        "the rate ratio within each level of Sex and Group,",
        "with a Wald test of the interaction of each subgroup with treatment."
      ),
      "the risk difference and the risk ratio within each level of Sex and Group."
    )
    osf <- iri_wording(osf, 173, "also estimate", "estimate")
    d$osf_autogenerated <- iri_wording(
      osf,
      173,
      "It is reported with a confidence interval and without a test.",
      "We report any available CI without testing."
    )
  }
  design <- iri_design(sap, methods, old)
  d$sap_autogenerated <- design$sap
  d$methods_autogenerated <- design$methods
  osf <- iri_numbers(
    d$osf_autogenerated,
    if (old) c(45, 147, 151, 157) else c(49, 149, 153, 159)
  )
  d$osf_autogenerated <- iri_registration(osf, old)
  if (old) {
    # The form names both arms beside the name of each comparison.
    for (label in c("Treated vs control 01", "Treated vs control 02")) {
      d$osf_autogenerated <- iri_wording(
        d$osf_autogenerated,
        47,
        paste0(label, "."),
        paste0(label, " (Treated versus Control).")
      )
    }
    # The form states whole sentences before its lists.
    d$osf_autogenerated <- sub(
      "^Comparison ([12]) (.*), person-trials:$",
      "The person-trials of comparison \\1 \\2 are:",
      d$osf_autogenerated
    )
    d$osf_autogenerated <- iri_lead_ins(d$osf_autogenerated)
  }
  return(d)
}

iri_printed <- function(p, old) {
  x <- p$print_target_checklist
  if (old) {
    x <- iri_landmark(x, c(110L, 168L))
    x <- iri_smaller(x, c(81, 205, 239))
    x <- iri_wording(x, 101, "covariates", "confounders")
    # A step whose window is the whole earlier record does not state it.
    steps <- grep(
      "Prior intervention (new-user) (lifetime before baseline)",
      x,
      fixed = TRUE
    )
    testthat::expect_length(steps, 2L)
    x[steps] <- sub(" (lifetime before baseline)", "", x[steps], fixed = TRUE)
    p$print_spec_summary <- iri_smaller(p$print_spec_summary, 47)
    p$tteplan_osf_text <- iri_osf_terms(p$tteplan_osf_text, FALSE)
    p$tteplan_osf_text <- iri_lead_ins(p$tteplan_osf_text)
    p$tteplan_osf_text <- iri_wording(
      p$tteplan_osf_text,
      4,
      ": invented event.",
      ".",
      2L
    )
    x[155] <- sub(
      "The primary outcome model .*clustered standard errors[.]",
      "",
      x[155]
    )
  }
  p$print_target_checklist <- iri_numbers(x, c(146, 155, 168, 295))
  p$print_spec_summary <- iri_numbers(p$print_spec_summary, 51)
  p$tteplan_osf_text <- iri_numbers(p$tteplan_osf_text, c(6, 7, 8, 11))
  p$results_summary <- iri_summary_columns(
    p$results_summary,
    if (old) "irr" else "rd"
  )
  return(p)
}

# The retained columns of the manuscript tables. read.delim reads the
# generated, pipe-delimited cells. The outer pipes produce two empty columns.
iri_results_text <- function(d, old, baseline) {
  if (old) {
    d <- gsub(" \\(IRR [^()]*\\)", "", d)
    d <- gsub("interaction test", "joint test", d)
  }
  if (old) {
    # Use the main weighted panel from the frozen accessor. Its first two
    # records give the arm sizes and weight totals.
    b <- as.data.frame(baseline)
    panel <- b[
      b$enrollment_id == "01" &
        b$weighting == "ipw_trunc" &
        b$variant == "main",
    ]
    testthat::expect_identical(
      panel$variable,
      c(
        "N",
        "Sum of weights",
        rep("rd_age_continuous (mean (SD))", 3),
        rep(c("rd_no_osd_common_everbefore", "rd_sex", "rd_grp"), each = 2)
      )
    )
    panel <- panel[-(1:2), ]
    labels <- c(
      rep("Age", 3),
      rep(c("Prior common condition", "Sex", "Group"), each = 2)
    )
    panel$level[1L] <- "Mean (SD)"
    # The derived column is TRUE for a person without the condition.
    prior <- panel$variable == "rd_no_osd_common_everbefore"
    testthat::expect_identical(panel$level[prior], c("FALSE", "TRUE"))
    panel$level[prior] <- c("Yes", "No")
    values <- paste(
      "|",
      labels,
      "|",
      panel$level,
      "|",
      panel$intervention,
      "|",
      panel$comparator,
      "|"
    )
    table <- paste(
      c(
        "| Characteristic | Level | Intervention | Comparator |",
        "|---|---|---|---|",
        values
      ),
      collapse = "\n"
    )
  } else {
    table <- d[startsWith(d, "| Characteristic |")]
    testthat::expect_length(table, 1L)
    # The column of the standardised differences is new.
    table <- gsub("(?m) [^|]+[|]$", "", table, perl = TRUE)
    table <- sub(
      "---|---|---|---|---|",
      "---|---|---|---|",
      table,
      fixed = TRUE
    )
    testthat::expect_true(any(startsWith(
      d,
      sub(
        "is estimated",
        "was estimated",
        sub("estimates", "estimated", sub("compares", "compared", iri_choice))
      )
    )))
    testthat::expect_true(any(grepl(
      "persons was +621.19 (+241.05 to +1038.31), and the risk ratio was 2.11 (1.34 to 3.47) (95% confidence intervals).",
      d,
      fixed = TRUE
    )))
  }
  lines <- iri_flat(unlist(strsplit(d, "\n", fixed = TRUE)))
  # The outcome, horizon and analysis, then the columns that both versions
  # have: the risk difference and the number needed to treat, or the subgroup.
  # The new rows of the joint tests are left out.
  cells <- strsplit(
    grep("^\\| Outcome [AB] \\|", lines, value = TRUE),
    " | ",
    fixed = TRUE
  )
  cells <- vapply(
    cells,
    function(v) {
      v <- sub("^\\| | \\|$", "", v)
      if (grepl("^(Sex|Group)", v[4L])) {
        return(paste(v[1:4], collapse = "|"))
      }
      return(paste(v[c(1:3, if (old) 5:6 else c(4L, 6L))], collapse = "|"))
    },
    ""
  )
  return(c(
    grep("^\\| Comparison [0-9] ", lines, value = TRUE),
    grep("^(In the per-protocol analysis of|For Outcome)", lines, value = TRUE),
    cells[!endsWith(cells, ", joint test")],
    grep("^- Comparison [0-9] ", lines, value = TRUE),
    grep("exempt from the minimum-events rule[.]$", lines, value = TRUE),
    table
  ))
}

iri_retained <- function(x, old) {
  x$feasibility_stage$documents <- iri_methods(
    x$feasibility_stage$documents,
    old,
    planned = TRUE
  )
  x$documents <- iri_methods(x$documents, old, planned = FALSE)
  if (old) {
    x$documents$results_autogenerated <- iri_counts(
      x$documents$results_autogenerated,
      x$accessors$get_estimates
    )
  }
  x$documents$results_autogenerated <- iri_results_text(
    x$documents$results_autogenerated,
    old,
    x$accessors$get_baselines
  )
  x$printed <- iri_printed(x$printed, old)
  if (!old) {
    # The fixture is older than these fields.
    new <- c("variables", "censoring_settings", "subgroup_windows")
    x$results[new] <- NULL
    x$results$curves$horizon_status <- NULL
    return(x)
  }
  est <- function(e) return(as.list(e)[setdiff(names(e), IRI_ESTIMATE_COLS)])
  subgroups <- function(s) {
    .tte_rows <- which(s$measure == "rd")
    return(as.list(s[.tte_rows])[setdiff(names(s), IRI_SUBGROUP_COLS)])
  }
  protocol <- function(p) {
    testthat::expect_identical(
      p[["Protocol component"]][5L],
      "Follow-up period"
    )
    emulation <- iri_landmark(p[["Target trial emulation"]], 5L)
    emulation <- iri_protocol_terms(iri_exclusions(emulation, 1), 7, iri_glm)
    p[["Target trial emulation"]] <- iri_protocol(emulation)
    return(p)
  }
  x$accessors$get_estimates <- est(x$accessors$get_estimates)
  x$accessors$get_subgroups <- subgroups(x$accessors$get_subgroups)
  x$accessors$get_protocol_table <- protocol(x$accessors$get_protocol_table)
  x$results$spec <- doc_ready(x$results$spec)
  x$results$estimates <- est(x$results$estimates)
  x$results$subgroups <- subgroups(x$results$subgroups)
  x$results$protocol_table <- protocol(x$results$protocol_table)
  x$s3_lines <- c(
    "s3: all 32 risk differences have an interval.",
    x$s3_lines[-(1:2)]
  )
  x$tables$Provenance[] <- iri_provenance(x$tables$Provenance)
  x$tables$Provenance <- iri_wording(
    x$tables$Provenance,
    164,
    "The rare-condition rule: persons in the smaller arm, and its decision",
    "The rare-condition rule: minimum count across arms and the decision"
  )
  x$tables$Provenance <- iri_balance(x$tables$Provenance, c(182, 184))
  for (s in c("01", "02")) {
    attrition <- paste0("Attrition_", s)
    love <- paste0("Love_", s)
    x$tables[[attrition]] <- iri_smaller(x$tables[[attrition]], 138)
    x$tables[[love]] <- iri_balance(x$tables[[love]], 1)
  }
  x$spec[["Rare conditions"]] <- iri_wording(
    x$spec[["Rare conditions"]],
    2,
    "covariate",
    "confounder"
  )
  workbook <- function(b) {
    s <- "Study Specification"
    b[[s]][] <- sub(" The outcome model holds no confounder:.*$", "", b[[s]])
    b[[s]] <- iri_models(iri_smaller(b[[s]], 130), 103, iri_glm)
    s <- "Coverage (ETT)"
    if (s %in% names(b)) {
      # The baseline rows count the persons without the condition, and the
      # rare-condition rows the persons with it.
      prior <- startsWith(b[[s]][, 5L], "rd_no_") %in% TRUE
      testthat::expect_setequal(b[[s]][prior, 6L], "TRUE")
      b[[s]][prior, 6L] <- ifelse(
        b[[s]][prior, 3L] == "Rare-condition candidate",
        "Yes",
        "No"
      )
    }
    s <- "Rare conditions by comparison"
    if (s %in% names(b)) {
      b[[s]] <- iri_wording(
        b[[s]],
        1,
        "persons in the smaller arm who hold each condition at baseline",
        "minimum count across arms of persons with each condition at baseline"
      )
      b[[s]] <- iri_wording(
        b[[s]],
        2,
        "the comparator is the smaller arm.",
        "fewer comparators than intervention persons have the condition."
      )
      t <- "Table 1 (filterable)"
      b[[t]] <- iri_wording(b[[t]], 204, "Covariate", "Confounder")
    }
    s <- "Target trial protocol"
    if (s %in% names(b)) {
      testthat::expect_identical(b[[s]][8L, 1L], "Follow-up period")
      testthat::expect_identical(b[[s]][3L, 3L], "Target trial emulation")
      b[[s]][, 3L] <- iri_landmark(b[[s]][, 3L], 8L)
      b[[s]] <- iri_protocol_terms(iri_exclusions(b[[s]], 24), 30, iri_glm)
      b[[s]][] <- iri_protocol(b[[s]])
    }
    return(b)
  }
  x$tables <- workbook(x$tables)
  x$spec <- workbook(x$spec)
  x$feasibility <- workbook(x$feasibility)
  x$feasibility_stage$workbook <- workbook(x$feasibility_stage$workbook)
  return(x)
}

# Inspect the rendered layers and the Graphviz input of the figures that
# export actually writes. Capture both the text scales and the data labels.
iri_plot_text <- function(q) {
  if (inherits(q, "patchwork")) {
    return(unlist(lapply(seq_len(length(q)), function(i) {
      return(iri_plot_text(q[[i]]))
    })))
  }
  b <- ggplot2::ggplot_build(q)
  labels <- lapply(b$data, function(layer) return(as.character(layer$label)))
  axes <- lapply(b$layout$panel_params, function(panel) {
    return(c(panel$x$get_labels(), panel$y$get_labels()))
  })
  return(c(unlist(labels), unlist(axes), unlist(ggplot2::get_labs(q))))
}

iri_capture <- function(plan, dir, capture) {
  forest <- swereg:::.render_combined_forest_plot
  survival <- swereg:::.render_survival_curve
  love <- swereg:::.render_love_plot
  consort <- swereg:::.build_consort_dot
  testthat::local_mocked_bindings(
    .render_combined_forest_plot = function(...) {
      result <- forest(...)
      capture$forest <- c(capture$forest, list(result$plot))
      return(result)
    },
    .render_survival_curve = function(...) {
      q <- survival(...)
      capture$survival <- c(capture$survival, list(q))
      return(q)
    },
    .render_love_plot = function(...) {
      q <- love(...)
      capture$love <- c(capture$love, list(q))
      return(q)
    },
    .build_consort_dot = function(...) {
      dot <- consort(...)
      capture$consort <- c(capture$consort, list(dot))
      return(dot)
    },
    .package = "swereg"
  )
  return(iri_outputs(plan, dir))
}

iri_written <- function(plan, name) {
  path <- file.path(plan$dir_results, name)
  if (file.exists(paste0(path, ".md"))) {
    return(readLines(paste0(path, ".md"), warn = FALSE))
  }
  return(system2(
    "pandoc",
    c(shQuote(paste0(path, ".docx")), "-t", "markdown", "--wrap=none"),
    stdout = TRUE
  ))
}

# What swereg 27.4.4 changed in the texts and counts, for the frozen outputs only.
IRI_27_4_4 <- c(
  "In subgroup analyses, the rule (is|was) also applied to each level of the subgroup\\." = "The rule \\1 also applied to each subgroup level.",
  "there were ([0-9,]+) events observed during ([0-9,]+) weighted person-years in the intervention arm and ([0-9,]+) during ([0-9,]+) in the comparator arm, with weighted rates of ([0-9,.]+) and ([0-9,.]+) per" = "there were \\1 observed events in the intervention arm and \\3 in the comparator arm. Weighted person-years were \\2 and \\4, and weighted rates were \\5 and \\6 per",
  "there were ([0-9,]+) events observed during ([0-9,]+) weighted person-years and ([0-9,]+) during ([0-9,]+), respectively, with weighted rates of " = "there were \\1 and \\3 observed events. Weighted person-years were \\2 and \\4, and weighted rates were ",
  "the risk difference and the risk ratio at each horizon" = "the risk difference and risk ratio at each horizon",
  "in all levels of a subgroup, on the additive scale\\." = "in all levels of a subgroup.",
  "reversing the arms lets the draw fill the ratio\\." = "the draw cannot give every intervention person-trial a comparator. Reversing the arms fills the target ratio only if, in each trial, the larger arm has at least that many eligible person-trials for each one in the smaller arm.",
  "(so a step removes only what the steps above it left\\. )" = "\\1A comparison with another order of steps has tables of its own. An empty cell is a step that the comparison does not have, or a count that is not stored. ",
  "A row in red removes nobody in any comparison: its" =
    "A row in red removes nobody in any comparison, and every count is known: its"
)

iri_reword_27_4_4 <- function(x) {
  if (is.list(x)) {
    for (i in seq_along(x)) {
      if (!is.null(x[[i]])) {
        x[[i]] <- iri_reword_27_4_4(x[[i]])
      }
    }
  } else if (is.character(x)) {
    for (old in names(IRI_27_4_4)) {
      x[] <- gsub(old, IRI_27_4_4[[old]], x, perl = TRUE)
    }
  }
  return(x)
}

iri_27_4_4 <- function(x) {
  counts <- function(m) {
    for (column in c("n_intervention_enrolled", "n_comparator_enrolled")) {
      m[[column]][is.na(m[[column]])] <- 0
    }
    return(m)
  }
  x$accessors$get_matching <- counts(x$accessors$get_matching)
  x$results$matching <- counts(x$results$matching)
  for (name in setdiff(names(x), c("accessors", "results"))) {
    x[[name]] <- iri_reword_27_4_4(x[[name]])
  }
  return(x)
}
