# Usage: Rscript dev/cc36_golden_p3.R [<current tree>]
# Run it from the repository root. The current tree defaults to that root.
#
# Phase 3 of swereg #36 splits .build_criterion_label_lookup() and
# .tte_coverage_ett() into helpers. This script compares the outputs of
# baseline commit 168b9a45 with the outputs of the current tree. Each tree
# runs the same driver in its own Rscript process.
#
# For each call, the driver records the return value, every printed line, and
# every warning, message and error text. It also records the outputs that the
# label lookup feeds: the DOT string of .build_consort_dot(), and every cell
# of the attrition sheet of .write_attrition_sheet().
#
# The fixtures come from the builders of the test files that call the two
# targets: the helper-*.R files, and the top-level assignments of the test
# files. The driver evaluates those assignments and runs no test_that() block.
# The fixtures of test-feasibility-coverage.R sit inside test_that() blocks,
# so the driver copies them, and adds one variation per branch.
#
# Every plan or spec fixture goes into one registry. The label lookup runs
# over every registered fixture, coverage fixtures included, and each coverage
# call names a registered fixture. The driver checks that the set of fixtures
# with a labels_* item equals the registry, and prints
# LABEL_COVERAGE_OK <n fixtures>. Otherwise it prints REACH_FAIL.
#
# Each fixture is labelled for its enrollments: the ones its test names, or
# by default every enrollment of the spec and one the spec does not name.
# Each enrollment gets three label items: the criteria of the test (only
# where the test names some), a probe set, and no criteria. The probe set
# holds every fixed step, every inclusion step of the spec, and each source
# variable of the spec under each prefix, each window suffix and the osdc
# spelling. A coverage fixture takes the step names of its attrition as its
# criteria.
#
# Reach: every call MUST return without an error. A label lookup MUST return
# a non-empty named character vector. No fixture is exempt, because the
# lookup always returns the fixed steps. A coverage call MUST return a
# data.table with at least one row. Two coverage fixtures are exempt and
# MUST return NULL: cv_nothing (nothing stored) and spr_fast (the fast plan
# stores no count and no record). Otherwise the driver prints
# REACH_FAIL <fixture>: <reason>, and the script exits 1.
# The verdict prints the item count per prefix, then GOLDEN_SAME <n items>
# and exit 0, or the name of each differing item and exit 1.

args <- commandArgs(TRUE)
repo <- normalizePath(getwd())
current <- normalizePath(if (length(args) >= 1L) args[1] else repo)

driver <- function(pkg_root, test_root, out_file) {
  suppressMessages(pkgload::load_all(pkg_root, quiet = TRUE, helpers = FALSE))
  suppressPackageStartupMessages(library(testthat))
  # testthat::test_path() resolves against the package root.
  setwd(dirname(dirname(test_root)))
  keep <- environment()
  for (h in sort(list.files(test_root, "^helper-.*\\.R$", full.names = TRUE))) {
    sys.source(h, envir = globalenv())
  }
  # The fixture builders of the test files. Only top-level assignments run.
  for (f in c(
    "test-consort-landmark-labels.R",
    "test-sparse-report-e2e.R",
    "test-only-prior-value.R",
    "test-feasibility-coverage.R",
    "test-tteplan-global-inclusion-rendering.R",
    "test-isoyear-range.R",
    "test-sparse-report.R",
    "test-exhibit-reader-labels.R",
    "test-consort-excluded-groups.R",
    "test-spec_newuser_warning.R",
    "test-outcome-selecting-exclusion.R",
    "test-enrollment-family.R"
  )) {
    for (x in parse(file.path(test_root, f), keep.source = FALSE)) {
      if (is.call(x) && identical(x[[1L]], as.name("<-"))) {
        eval(x, globalenv())
      }
    }
  }
  ns <- asNamespace("swereg")
  lookup <- ns$.build_criterion_label_lookup
  coverage_ett <- ns$.tte_coverage_ett

  # Content only: a function or a formula becomes its deparse() text, and an
  # openxlsx workbook becomes its class name.
  clean <- function(x) {
    if (inherits(x, "Workbook")) {
      return("<Workbook>")
    }
    if (is.function(x) || inherits(x, "formula")) {
      return(deparse(x))
    }
    if (is.environment(x)) {
      stop("an environment in a recorded value")
    }
    if (is.list(x)) {
      at <- attributes(x)
      y <- lapply(unclass(x), clean)
      at$names <- NULL
      at$.internal.selfref <- NULL
      if (!length(at)) {
        return(list(list = y, names = names(x)))
      }
      return(list(list = y, names = names(x), attributes = clean(at)))
    }
    return(x)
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
    return(list(
      value = clean(value),
      errored = inherits(value, "golden_error"),
      raw = value,
      printed = printed,
      conditions = conds
    ))
  }
  reach_fail <- function(tag, msg) {
    cat("REACH_FAIL", paste0(tag, ":"), msg, "\n")
    quit(status = 1L)
  }
  items <- list()
  # Store an item without its live value.
  put <- function(tag, it) {
    it$raw <- NULL
    items[[tag]] <<- it
    return(invisible(NULL))
  }
  check_ok <- function(tag, it) {
    if (it$errored) {
      reach_fail(tag, paste("errored:", it$raw$error))
    }
    return(invisible(NULL))
  }

  # ---- The fixture registry -------------------------------------------------
  # Every plan or spec fixture the driver builds goes into `fixtures` through
  # reg(). The label lookup then runs over the whole list, and each coverage
  # call names its plan by its fixture name. So no fixture can miss a label
  # item. `eids` names the enrollments to label: by default every enrollment
  # of the spec, and one that the spec does not name. `observed` holds the
  # criteria of the test, or a list of them by enrollment.
  fixtures <- list()
  reg <- function(tag, plan, eids = NULL, observed = character()) {
    if (!is.null(fixtures[[tag]])) {
      stop("duplicate fixture ", tag)
    }
    if (is.null(eids)) {
      ids <- vapply(
        plan$spec$enrollments %||% list(),
        function(e) as.character(e$id),
        ""
      )
      eids <- c(ids, "no_such_enrollment")
    }
    fixtures[[tag]] <<- list(plan = plan, eids = eids, observed = observed)
    return(invisible(plan))
  }

  fixed_steps <- c(
    "before_exclusions",
    "eligible_isoyears",
    "eligible_valid_treatment",
    "eligible_age",
    "landmark_observed",
    "landmark_event_free",
    "landmark_candidates",
    "enrolled_after_comparator_draw",
    "analysis_dataset_itt",
    "analysis_dataset"
  )
  enrollment_of <- function(spec, eid) {
    for (e in (spec$enrollments %||% list())) {
      if (isTRUE(e$id == eid)) {
        return(e)
      }
    }
    return(NULL)
  }
  # The probe set of one spec and one enrollment.
  probe <- function(spec, eid) {
    enr <- enrollment_of(spec, eid)
    incl <- tryCatch(
      ns$.tte_inclusion_step_names(spec, enr),
      error = function(e) character()
    )
    svs <- character()
    blocks <- list(
      spec$exclusion_criteria,
      enr$additional_exclusion,
      enr$additional_inclusion,
      spec$inclusion_criteria$criteria
    )
    for (blk in blocks) {
      for (ec in blk) {
        impl <- ec$implementation
        sv <- c(
          impl$source_variable_combined,
          as.character(unlist(impl$source_variable))
        )
        if (length(sv)) {
          svs <- c(svs, sv, paste(sv, collapse = "__"))
        }
      }
    }
    svs <- unique(c(svs, sub("^([a-z]+)_", "\\1c_", svs)))
    suffixes <- c(
      "",
      "_52wk",
      "_104wk",
      "_everbefore",
      "_lifetime_before_and_after_baseline",
      "_lifetime_before_baseline"
    )
    cores <- as.vector(outer(svs, suffixes, paste0))
    gen <- as.vector(outer(
      c("eligible_no_", "eligible_only_", "eligible_has_"),
      cores,
      paste0
    ))
    return(unique(c(
      fixed_steps,
      incl,
      gen,
      if (length(svs)) paste0("eligible_no_x", svs, "_y"),
      "eligible_no_zzz_unmatched",
      "eligible_only_zzz_unmatched",
      "eligible_other_column",
      "x"
    )))
  }
  # One label lookup. The lookup always returns the fixed steps, so every
  # call MUST return a non-empty named character vector.
  do_labels <- function(fx, tag, plan, eid, observed) {
    tag <- paste0("labels_", tag)
    it <- run(lookup(plan, eid, observed))
    it$fixture <- fx
    put(tag, it)
    check_ok(tag, it)
    v <- it$raw
    if (!is.character(v) || length(v) < 1L || is.null(names(v))) {
      reach_fail(tag, "returned no named character vector")
    }
    return(invisible(NULL))
  }
  do_dot <- function(tag, expr) {
    tag <- paste0("dot_", tag)
    it <- run(expr)
    put(tag, it)
    check_ok(tag, it)
    if (!is.character(it$raw) || !nzchar(it$raw[1L])) {
      reach_fail(tag, "returned no DOT string")
    }
    return(invisible(NULL))
  }

  # test-consort-landmark-labels.R
  att <- .cll_attrition()
  cll_crit <- unique(as.character(att$criterion))
  reg("cll_null", list(spec = NULL), "01", cll_crit)
  reg("cll_spec", list(spec = .cll_spec()), "01", cll_crit)
  for (s in list(list("null", NULL), list("spec", .cll_spec()))) {
    do_dot(paste0("cll_", s[[1L]]), ns$.build_consort_dot(
      flow = .cll_flow(att),
      eid = "01",
      label = "Landmark labels",
      intervention_label = "Intervention",
      comparator_label = "Comparator",
      criterion_labels = .cll_labels(s[[2L]], att),
      inclusion_steps = character()
    ))
  }

  # test-only-prior-value.R: a washout in each of the four blocks.
  for (block in c(
    "global_inclusion",
    "global_exclusion",
    "additional_inclusion",
    "additional_exclusion"
  )) {
    for (type in c("only_prior_value", "no_prior_value")) {
      value <- if (type == "only_prior_value") "local_or_none_mht" else "systemic_mht"
      for (nm in list("named", NULL)) {
        entry <- if (is.null(nm)) {
          .opv_entry(type, value, name = NULL)
        } else {
          .opv_entry(type, value)
        }
        reg(
          paste0("opv_", block, "_", type, "_", nm %||% "unnamed"),
          .opv_plan(.opv_read(block, entry)),
          "01",
          c(
            "eligible_only_rd_approach1_single_everbefore",
            "eligible_no_rd_approach1_single_everbefore"
          )
        )
      }
    }
  }

  # test-tteplan-global-inclusion-rendering.R
  gir_obs <- c(
    "before_exclusions",
    "eligible_isoyears",
    "eligible_has_osd_f20_to_f29_104wk",
    "eligible_age",
    "eligible_no_rd_exposure_everbefore"
  )
  reg("gir_criterion", gir_plan(gir_spec(list(gir_criterion()))), "01", gir_obs)
  reg(
    "gir_second_enrollment",
    gir_plan(gir_spec(list(gir_criterion()), n_enrollments = 2L)),
    "02",
    "eligible_has_osd_f20_to_f29_104wk"
  )
  reg(
    "gir_enrollment_has_event",
    gir_plan(gir_spec(
      criteria = NULL,
      enrollment_has_event = gir_criterion(
        name = "Prior mood disorder (ICD-10 F30-F39)",
        source_variable = "osd_f30_to_f39",
        window = NULL
      )
    )),
    "01",
    "eligible_has_osd_f30_to_f39_everbefore"
  )
  reg(
    "gir_unmatched",
    gir_plan(gir_spec(list(gir_criterion()))),
    "01",
    "eligible_has_osd_f99_to_f99_52wk"
  )
  reg(
    "gir_default_window",
    gir_plan(gir_spec(list(gir_criterion(window = NULL)))),
    "01",
    gir_obs
  )

  # test-isoyear-range.R
  reg(
    "iyr_pe01",
    .iyr_plan_list(.iyr_pe01_spec()),
    "PE01",
    c("before_exclusions", "eligible_isoyears", "eligible_age", "eligible_isoyears_2008_2016")
  )
  reg("iyr_pe01_exclusion", .iyr_plan_list(.iyr_pe01_excl_spec()), "PE01")

  # test-sparse-report.R: the step-2 rows of the rare-condition rule.
  crit_b <- "Excluded (fewer than 10 at baseline): Prior rare condition B"
  crit_a <- "Excluded (fewer than 10 at baseline): Prior rare condition A"
  spr <- reg(
    "spr_fast",
    spr_report_fast_plan(env = keep),
    c("01", "02"),
    c("before_exclusions", crit_b, crit_a)
  )
  reg(
    "spr_fast_none_excluded",
    spr_report_fast_plan(none_excluded = TRUE, env = keep),
    "01",
    c(crit_b, crit_a)
  )
  spr_att <- data.table::data.table(
    enrollment_period_id = NA_integer_,
    criterion = c("before_exclusions", crit_b, crit_a),
    n_persons = c(100, 96, 93),
    n_person_trials = c(1000, 950, 920),
    n_intervention = c(300, 300, 300),
    n_comparator = c(700, 650, 620)
  )
  do_dot("spr_fast", ns$.build_consort_dot(
    ns$.build_cohort_flow(list(attrition = spr_att)),
    "01",
    "Treated vs control 01",
    "Treated",
    "Control",
    criterion_labels = lookup(spr, "01", c("before_exclusions", crit_b, crit_a))
  ))
  p <- spr_report_fast_plan(env = keep)
  p$spec$rare_condition_rule <- NULL
  p$sparse_decision <- NULL
  reg("spr_no_rule", p, "01", "x")
  reg("spr_no_rule_spec_only", list(spec = p$spec), "01", "x")

  # test-exhibit-reader-labels.R: named and unnamed washouts.
  reg(
    "erl",
    list(spec = .erl_spec(), get_sparse_decision = function() return(NULL)),
    "01",
    c(
      "eligible_only_rd_mht_everbefore",
      "eligible_no_rx_statin_everbefore",
      "eligible_no_rx_hormone_everbefore",
      "eligible_no_rx_unnamed_everbefore",
      "eligible_no_rd_novisit_everbefore"
    )
  )

  # test-consort-excluded-groups.R: an inclusion washout read by the reader.
  for (type in c("only_prior_value", "no_prior_value")) {
    reg(paste0("ceg_", type), list(spec = .ceg_spec(type)), "01")
  }

  # test-spec_newuser_warning.R: new-user washouts, enrollment and global.
  nu_src <- "          source_variable: rd_parent\n"
  nu_gsrc <- "      source_variable: rd_parent\n"
  nu_yaml <- list(
    enrollment = .newuser_spec_yaml(
      enrollment_washout = .newuser_washout_enrollment(nu_src, "wide")
    ),
    global = .newuser_spec_yaml(
      global_washout = .newuser_washout_global(nu_gsrc, "wide")
    ),
    only_prior = .newuser_spec_yaml(
      enrollment_washout = .newuser_washout_enrollment(nu_src, "narrow", "only_prior_value")
    )
  )
  for (k in names(nu_yaml)) {
    d <- tempfile("nu_")
    dir.create(d)
    path <- file.path(d, "spec_v001.yaml")
    writeLines(nu_yaml[[k]], path)
    spec <- suppressMessages(swereg::tteplan_read_spec(path))
    reg(paste0("newuser_", k), list(spec = spec))
  }

  # test-outcome-selecting-exclusion.R: the raw spec lists, with the
  # outcome-selecting window, which the reader refuses.
  reg("ose_valid", list(spec = ose_spec()))
  reg("ose_global", list(spec = ose_global_spec()))

  # test-enrollment-family.R: a spec whose enrollments set a family.
  ef_dir <- tempfile("ef_")
  dir.create(ef_dir)
  reg(
    "family",
    list(spec = suppressMessages(swereg::tteplan_read_spec(
      ef_spec_path(c('"Main"', '"Route"', '"Route"'), dir = ef_dir)
    )))
  )

  # A plan with no spec.
  reg("no_spec_list", list(), "01", fixed_steps)

  # ---- Coverage fixtures ----------------------------------------------------
  # test-feasibility-coverage.R, the ETT test, verbatim.
  cv_att <- data.table::data.table(
    enrollment_id = "A",
    enrollment_period_id = NA_integer_,
    step_order = 1:3,
    step_name = c("before_exclusions", "eligible_no_os_fracture_lifetime", "eligible_no_os_m80_lifetime"),
    n_persons = c(1000, 1000, 990),
    n_person_trials = c(5000, 5000, 4950),
    n_arm_intervention = c(500, 500, 495),
    n_arm_comparator = c(4500, 4500, 4455)
  )
  cv_plan <- function(att = cv_att, decision = "excluded", ett = NULL, sc = NULL) {
    return(list(
      spec = .cv_spec(),
      sparse_decision = if (is.null(decision)) {
        NULL
      } else {
        data.table::data.table(
          variable = "rd_no_os_m32_everbefore",
          decision = decision
        )
      },
      sparse_counts = sc,
      ett = ett %||% data.table::data.table(
        ett_id = c("ETT1", "ETT2"),
        enrollment_id = "A",
        outcome_var = c("os_fracture", "os_m81"),
        outcome_name = c("Fracture", "Osteoporosis"),
        follow_up = 52
      ),
      get_attrition = function() {
        return(att)
      }
    ))
  }
  # The criteria of a coverage plan: the step names of its attrition.
  att_steps <- function(a) {
    return(unique(as.character(a$step_name)))
  }
  cv_cov <- list(A = data.table::data.table(
    variable = c("rd_no_os_e11_everbefore", "rd_no_os_m32_everbefore", "rd_civil_status"),
    level = c("TRUE", "TRUE", "married"),
    n_intervention = c(40, 0, 300),
    n_comparator = c(0, 0, 3000)
  ))
  cv_records <- list(
    ETT1 = list(max_passing_cut = NA_real_, status = "withheld"),
    ETT2 = list(max_passing_cut = 5, status = "reported")
  )
  reg("cv_test", cv_plan(), observed = att_steps(cv_att))
  # The rare-condition rule: no decision, and an adjusted decision.
  reg("cv_no_decision", cv_plan(decision = NULL), observed = att_steps(cv_att))
  reg("cv_adjusted", cv_plan(decision = "adjusted"), observed = att_steps(cv_att))

  # The s1b candidate counts: a zero cell, a rare cell, a common cell, and a
  # candidate with one arm missing, over two enrollments.
  cv_sc <- data.table::data.table(
    enrollment_id = c("A", "A", "A", "A", "B", "B", "B"),
    variable = c(
      "rd_no_os_m32_everbefore", "rd_no_os_m32_everbefore",
      "rd_no_os_e11_everbefore", "rd_no_os_e11_everbefore",
      "rd_no_os_e11_everbefore", "rd_no_os_e11_everbefore",
      "rd_unnamed"
    ),
    arm = c(
      "intervention", "comparator", "intervention", "comparator",
      "intervention", "comparator", "intervention"
    ),
    n_persons = c(0, 12, 3, 400, 50, 60, 9)
  )
  reg("cv_sparse_counts", cv_plan(sc = cv_sc), observed = att_steps(cv_att))
  reg(
    "cv_sparse_counts_adjusted",
    cv_plan(decision = "adjusted", sc = cv_sc),
    observed = att_steps(cv_att)
  )
  reg("cv_sparse_counts_empty", cv_plan(sc = cv_sc[0L]), observed = att_steps(cv_att))

  # Eligibility: two enrollments, one with a single global row, period rows
  # that the global filter drops, and a criterion that removes persons.
  att2 <- data.table::rbindlist(list(
    cv_att,
    data.table::data.table(
      enrollment_id = "B",
      enrollment_period_id = NA_integer_,
      step_order = 1L,
      step_name = "before_exclusions",
      n_persons = 70,
      n_person_trials = 700,
      n_arm_intervention = 100,
      n_arm_comparator = 600
    ),
    data.table::data.table(
      enrollment_id = "A",
      enrollment_period_id = 3L,
      step_order = 1:2,
      step_name = c("before_exclusions", "eligible_age"),
      n_persons = c(10, 4),
      n_person_trials = c(10, 4),
      n_arm_intervention = c(2, 1),
      n_arm_comparator = c(8, 3)
    ),
    data.table::data.table(
      enrollment_id = "C",
      enrollment_period_id = NA_integer_,
      step_order = c(2L, 1L, 3L),
      step_name = c("eligible_age", "before_exclusions", "eligible_isoyears"),
      n_persons = c(50, 80, 50),
      n_person_trials = c(500, 800, 500),
      n_arm_intervention = c(1, 3, 0),
      n_arm_comparator = c(400, 700, 400)
    )
  ))
  reg("cv_attrition_mixed", cv_plan(att = att2), observed = att_steps(att2))
  reg("cv_attrition_empty", cv_plan(att = data.table::data.table()))

  # Outcome rows: an unknown ETT, a record that is no list, a cut of length
  # zero, a record with no status, and an ETT table with no outcome_name.
  ett2 <- data.table::data.table(
    ett_id = c("ETT1", "ETT2", "ETT3"),
    enrollment_id = c("A", "B", "A"),
    outcome_var = c("os_fracture", "os_m81", "os_x"),
    follow_up = c(52, 104, 26)
  )
  reg("cv_outcomes_mixed", cv_plan(ett = ett2), observed = att_steps(cv_att))
  reg("cv_outcomes_only", cv_plan(att = data.table::data.table()))

  # Nothing stored, as the sheet test meets it.
  reg("cv_nothing", list(
    spec = .cv_spec(),
    sparse_decision = NULL,
    registrystudy = NULL,
    ett = data.table::data.table(),
    get_attrition = function() {
      return(data.table::data.table())
    }
  ))

  # helper-export_parity.R: a real TTEPlan with ITT and per-protocol records,
  # with and without subgroups.
  for (sg in c(TRUE, FALSE)) {
    xp <- .xp_plan("new", subgroups = sg)
    reg(
      paste0("xp_sg", sg),
      xp,
      observed = att_steps(xp$get_attrition())
    )
  }

  # ---- test-sparse-report-e2e.R: the real s1 -> s3 pipeline ---------------
  e <- spr_e2e_get()
  plan <- reg(
    "spr_e2e",
    e$plan,
    c("01", "02"),
    lapply(
      c("01" = "01", "02" = "02"),
      function(eid) {
        return(unique(as.character(
          e$plan$enrollment_counts[[eid]]$attrition$criterion
        )))
      }
    )
  )
  for (eid in c("01", "02")) {
    tag <- paste0("attrition_sheet_spr_e2e_", eid)
    wb <- openxlsx::createWorkbook()
    it <- run(ns$.write_attrition_sheet(wb, "Attrition", plan, eid))
    check_ok(tag, it)
    path <- tempfile(fileext = ".xlsx")
    openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
    it$cells <- clean(as.list(openxlsx::read.xlsx(
      path,
      sheet = "Attrition",
      colNames = FALSE,
      skipEmptyRows = FALSE,
      skipEmptyCols = FALSE
    )))
    if (!length(unlist(it$cells$list))) {
      reach_fail(tag, "wrote no cell")
    }
    put(tag, it)
  }

  # ---- The label lookup, over every registered fixture ---------------------
  for (fx in names(fixtures)) {
    f <- fixtures[[fx]]
    for (eid in f$eids) {
      tag <- paste0(fx, "_", eid)
      obs <- if (is.list(f$observed)) {
        f$observed[[eid]] %||% character()
      } else {
        f$observed
      }
      if (length(obs)) {
        do_labels(fx, paste0(tag, "_test"), f$plan, eid, obs)
      }
      do_labels(fx, paste0(tag, "_probe"), f$plan, eid, probe(f$plan$spec, eid))
      do_labels(fx, paste0(tag, "_none"), f$plan, eid, character())
    }
  }
  labelled <- unique(vapply(
    items[startsWith(names(items), "labels_")],
    function(it) it$fixture,
    ""
  ))
  if (!setequal(labelled, names(fixtures))) {
    reach_fail(
      "label_coverage",
      paste(
        "fixtures without a label item:",
        paste(setdiff(names(fixtures), labelled), collapse = ", ")
      )
    )
  }
  cat("LABEL_COVERAGE_OK", length(fixtures), "\n")

  # ---- The coverage builder, over the registered coverage plans ------------
  do_cov <- function(tag, fx, cov, records, expect_rows = TRUE) {
    tag <- paste0("coverage_", tag)
    if (is.null(fixtures[[fx]])) {
      stop("coverage call on an unregistered fixture ", fx)
    }
    it <- run(coverage_ett(fixtures[[fx]]$plan, cov, records))
    it$fixture <- fx
    put(tag, it)
    check_ok(tag, it)
    if (expect_rows) {
      v <- it$raw
      if (!data.table::is.data.table(v) || nrow(v) < 1L) {
        reach_fail(tag, "returned no row")
      }
    } else if (!is.null(it$raw)) {
      reach_fail(tag, "returned rows where none were expected")
    }
    return(invisible(NULL))
  }
  for (fx in c(
    "cv_test",
    "cv_no_decision",
    "cv_adjusted",
    "cv_sparse_counts",
    "cv_sparse_counts_adjusted",
    "cv_sparse_counts_empty",
    "cv_attrition_mixed",
    "cv_attrition_empty"
  )) {
    do_cov(fx, fx, cv_cov, cv_records)
  }
  # Confounder rows: a numeric confounder, a rare cell, a large cell, an
  # undeclared variable, a skipped enrollment, and a NULL enrollment.
  cov2 <- list(
    A = data.table::data.table(
      variable = c("rd_no_os_e11_everbefore", "rd_civil_status", "rd_civil_status", "rd_bmi", "rd_other"),
      level = c("TRUE", "married", "widowed", "(non-missing)", "x"),
      n_intervention = c(3, 300, 7, 0, 12),
      n_comparator = c(400, 3000, 2, 0, 9)
    ),
    B = data.table::data.table(
      variable = character(),
      level = character(),
      n_intervention = numeric(),
      n_comparator = numeric()
    ),
    C = NULL,
    D = data.frame(variable = "rd_bmi", level = "x", n_intervention = 1, n_comparator = 1)
  )
  do_cov("cv_confounders_mixed", "cv_test", cov2, cv_records)
  rec2 <- list(
    ETT1 = list(max_passing_cut = 10, status = "reported"),
    ETT2 = list(max_passing_cut = NULL),
    ETT9 = list(max_passing_cut = 5, status = "reported"),
    ETT3 = "not a list"
  )
  do_cov("cv_outcomes_mixed", "cv_outcomes_mixed", list(), rec2)
  do_cov("cv_outcomes_only", "cv_outcomes_only", list(), cv_records)
  do_cov("cv_nothing", "cv_nothing", list(), list(), expect_rows = FALSE)
  for (sg in c(TRUE, FALSE)) {
    fx <- paste0("xp_sg", sg)
    xp <- fixtures[[fx]]$plan
    ids <- unique(as.character(xp$ett$enrollment_id))
    for (est in c("pp", "itt")) {
      for (with_sg in c(TRUE, FALSE)) {
        do_cov(
          paste0(fx, "_", est, "_records_sg", with_sg),
          fx,
          ns$.acc_coverage(xp, ids),
          ns$.acc_horizon_records(xp, est, subgroups = with_sg)
        )
      }
    }
  }
  # The fast plan stores no count and no record, so the function returns
  # NULL.
  do_cov(
    "spr_fast",
    "spr_fast",
    ns$.acc_coverage(spr, unique(as.character(spr$ett$enrollment_id))),
    ns$.acc_horizon_records(spr, "pp", subgroups = TRUE),
    expect_rows = FALSE
  )
  ids <- unique(as.character(plan$ett$enrollment_id))
  for (with_sg in c(TRUE, FALSE)) {
    do_cov(
      paste0("spr_e2e_records_sg", with_sg),
      "spr_e2e",
      ns$.acc_coverage(plan, ids),
      ns$.acc_horizon_records(plan, "pp", subgroups = with_sg)
    )
  }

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
tmp <- tempfile("cc36_golden_p3_")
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
# Both runs read the helpers and the test files of the current tree, so the
# fixtures are the same and only the package code differs.
test_root <- file.path(current, "tests", "testthat")
out <- c(base = file.path(tmp, "base.qs2"), now = file.path(tmp, "now.qs2"))
roots <- c(base = base_root, now = current)
for (k in names(out)) {
  st <- system2(
    file.path(R.home("bin"), "Rscript"),
    c(
      shQuote(drv_file),
      shQuote(roots[[k]]),
      shQuote(test_root),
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
pre <- sub("^(labels|dot|attrition_sheet|coverage)_.*$", "\\1", all_names)
cat("ITEMS", paste(names(table(pre)), table(pre), collapse = " "), "\n")
cat("GOLDEN_SAME", length(all_names), "\n")
