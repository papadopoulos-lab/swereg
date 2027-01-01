# =============================================================================
# Fixture and capture harness for the export parity test
# =============================================================================
# `test-export_tables_accessor_parity.R` uses everything below. The functions
# build a TTEPlan whose stored results sweep the states `$export_tables()`
# branches on, run one export, and read the workbook and the sidecar images
# back as comparable data.
#
# The names all start with `.xp_`, so nothing here can collide with another
# test file.
#
# The snapshot fixture is `fixtures/export_tables_snapshot.qs2`. Call
# `.xp_regenerate_snapshot()` to rewrite it. Do that only when a change to the
# export path is INTENDED, and never to make a red test green.
# =============================================================================

# `n_trials` is the person-trials of each arm in the analysis file. The CONSORT
# flow reads it on the intention-to-treat rows, so it MUST fit enrollment 01:
# 300 and 700 enrolled, and 300 and 700 in the per-protocol set.
.xp_rates <- function(ei, pi, ri, ec, pc, rc) {
  dt <- data.table::data.table(
    rd_tx = c(TRUE, FALSE),
    n_persons = c(300, 700),
    n_trials = c(300, 700),
    events_weighted = c(ei, ec),
    py_weighted = c(pi, pc),
    rate_per_100000py = c(ri, rc)
  )
  data.table::setattr(dt, "swereg_type", "rates")
  data.table::setattr(dt, "treatment_var", "rd_tx")
  dt
}

.xp_curve <- function(rd, conf_level = 0.95, status = "ok") {
  cv <- data.table::data.table(
    tstop = c(26, 52),
    surv_comparator = c(0.990, 0.980),
    surv_intervention = c(0.990 + rd / 2, 0.980 + rd),
    rd = c(rd / 2, rd),
    rd_lo = c(rd / 2 - 0.003, rd - 0.004),
    rd_hi = c(rd / 2 + 0.003, rd + 0.004),
    interval_status = c(status, status),
    nnt = c(-1 / (rd / 2), -1 / rd),
    nnt_direction = rep(if (rd < 0) "benefit" else "harm", 2L),
    n_persons_with_event_comparator = c(10, 20),
    n_persons_with_event_intervention = c(5, 11)
  )
  data.table::setattr(cv, "conf_level", conf_level)
  cv
}

.xp_table1 <- function(seed) {
  set.seed(seed)
  d <- data.table::data.table(
    rd_tx = rep(c(TRUE, FALSE), each = 60L),
    rd_age_continuous = as.numeric(rep(40:99, times = 2L)),
    rd_edu = rep(c("low", "mid", "high"), times = 40L)
  )
  swereg:::.swereg_table1(
    data = d,
    vars = c("rd_age_continuous", "rd_edu"),
    strata = "rd_tx",
    include_smd = TRUE,
    show_missing = "always",
    arm_labels = c(comparator = "Untreated", intervention = "Treated")
  )
}

.xp_table1_main <- function(seed) {
  set.seed(seed)
  d <- data.table::data.table(
    rd_tx = rep(c(TRUE, FALSE), each = 60L),
    rd_age_continuous = as.numeric(rep(40:99, times = 2L)),
    rd_edu = rep(c("low", "mid", "high"), times = 40L)
  )
  swereg:::.swereg_table1(
    data = d,
    vars = c("rd_age_continuous", "rd_edu"),
    strata = "rd_tx",
    include_smd = TRUE,
    show_missing = "none",
    arm_labels = c(comparator = "Untreated", intervention = "Treated")
  )
}

# Hand-chosen counts, one row per confounder, in the column order
# `tteenrollment_fill_summary()` returns. `k` separates the two enrollments, so
# the sheet test can tell one enrollment's rows from the other's.
.xp_fill_summary <- function(k) {
  data.table::data.table(
    confounder = c("rd_age_continuous", "rd_edu"),
    rows_n = c(1000L, 1000L) * k,
    rows_filled_n = c(11L, 22L) * k,
    trials_n = c(200L, 200L) * k,
    trials_filled_n = c(3L, 5L) * k,
    trials_entry_imputed_n = c(7L, 9L) * k,
    rows_from_imputed_entry_n = c(13L, 17L) * k
  )
}

# The adherence table `.tte_adherence_counts()` returns, chosen by hand. `k`
# separates the two enrollments. A result that holds it is current for both
# refresh routes, so the export path never opens a file for adherence.
.xp_adherence <- function(k) {
  return(data.table::data.table(
    arm = rep(c("intervention", "comparator"), each = 3L),
    week = rep(1:3, 2L),
    n_observed = c(10L, 9L, 8L, 20L, 19L, 17L) * k,
    n_on_protocol = c(10L, 8L, 6L, 20L, 18L, 15L) * k
  ))
}

.xp_rdsub <- function(levels, rd, p) {
  x <- data.table::data.table(
    level = levels,
    rd = rd,
    rd_lo = rd - 0.001,
    rd_hi = rd + 0.001,
    rr = 1 + rd,
    rr_lo = 0.9 + rd,
    rr_hi = 1.1 + rd,
    em_pvalue = p,
    em_status = "ok",
    interval_status = "ok",
    rr_status = "ok"
  )
  data.table::setattr(x, "conf_level", 0.95)
  return(x)
}

# --- the plan ---------------------------------------------------------------
#
# Eight emulated trials over two enrollments, chosen to sweep the states the
# export path branches on:
#
#   ETT00001 enr 01 fu 52  full result, six subgroup variables
#   ETT00002 enr 01 fu 52  full result, one subgroup
#   ETT00003 enr 02 fu 52  full result
#   ETT00004 enr 02 fu 52  rates only
#   ETT00005 enr 01 fu 156 full result, a SECOND follow-up horizon
#   ETT00006 enr 02 fu 52  no entry in results_ett at all
#   ETT00007 enr 01 fu 52  zero intervention events
#   ETT00008 enr 01 fu 52  a high intervention rate
#
# In the `new` fixture, each ETT that stores `rd_pp_trunc` also stores
# `rd_pp`, with a risk difference 0.001 further from zero. s3 stores both
# since swereg#66. The `legacy` fixture stores no risk difference at all.
#
# `itt_untrunc = TRUE` adds the untruncated intention-to-treat slots of
# swereg 27.3.16 to the `new` fixture. Their values
# differ from the truncated ones. ETT00001 and ETT00003 also store
# `rd_itt_untrunc`. It defaults to FALSE, so the other test files that build
# this plan keep the result shape they were written against.
# `.xp_capture_one()` turns it on for every `new` case of the snapshot. The
# `legacy` fixture never stores these slots, so its "Weight truncation (ITT)"
# sheet reads "not computed" in every untruncated cell.
#
# Enrollment 01 stores every baseline panel. Enrollment 02 stores NO raw panel
# and NO matching block, and one of its attrition criteria has no global row.
# That last one costs enrollment 02 its overall attrition counts and its CONSORT
# sidecars, so the export path is exercised on an enrollment it SKIPS.
#
# `fill_summary = TRUE` puts a hand-chosen `tteenrollment_fill_summary()` table
# on each enrollment. The missing data section of Data checks is written either way.
# The flag decides its BODY: the table, or the one line a plan that filled
# nothing gets. It defaults to FALSE, and `.xp_capture_all()` turns it on for
# ONE case, so the snapshot pins the table once and the one line seven times.
.xp_plan <- function(
  fixture = c("new", "legacy"),
  subgroups = TRUE,
  fill_summary = FALSE,
  itt_untrunc = FALSE
) {
  fixture <- match.arg(fixture)
  stored <- identical(fixture, "new")
  itt_u <- stored && isTRUE(itt_untrunc)

  sg <- if (subgroups) {
    list(
      c("rd_age_band", "rd_bmi", "rd_absent"),
      c("rd_parity"),
      character(0),
      character(0),
      character(0),
      character(0),
      character(0),
      character(0)
    )
  } else {
    rep(list(character(0)), 8L)
  }

  ett <- data.table::data.table(
    enrollment_id = c("01", "01", "02", "02", "01", "02", "01", "01"),
    ett_id = sprintf("ETT0000%d", 1:8),
    age_group = "50_59",
    age_min = 50L,
    age_max = 59L,
    follow_up = c(52L, 52L, 52L, 52L, 156L, 52L, 52L, 52L),
    outcome_var = c(
      "osd_a",
      "osd_b",
      "osd_a",
      "osd_b",
      "osd_c",
      "osd_d",
      "osd_e",
      "osd_f"
    ),
    outcome_name = c(
      "Outcome A",
      "Outcome B",
      "Outcome A",
      "Outcome B",
      "Outcome C",
      "Outcome D",
      "Outcome E",
      "Outcome F"
    ),
    outcome_description = c(
      "first outcome",
      "second outcome",
      "first outcome",
      "second outcome",
      "third outcome",
      "fourth outcome",
      "fifth outcome",
      "sixth outcome"
    ),
    outcome_role = c(
      "primary",
      "secondary",
      "primary",
      "secondary",
      "primary",
      "secondary",
      "secondary",
      "secondary"
    ),
    description = sprintf("ETT0000%d", 1:8),
    confounder_vars = "rd_age_continuous",
    person_id_var = "lopnr",
    treatment_var = "rd_tx",
    comparator_to_intervention_ratio = 2L,
    file_raw = "raw_01.qs2",
    file_imp = "imp_01.qs2",
    file_analysis = sprintf("analysis_00%d.qs2", 1:8),
    subgroup_vars = sg
  )
  ett[,
    treatment_impl := list(rep(
      list(list(
        variable = "rd_tx",
        intervention_value = TRUE,
        comparator_value = FALSE
      )),
      8L
    ))
  ]

  plan <- swereg::TTEPlan$new(
    project_prefix = "xp",
    skeleton_files = "skel.qs2",
    global_max_isoyearweek = "2020-52",
    ett = ett
  )
  # Fixed, so the Overview sheet carries no clock reading but the one the
  # capture masks.
  plan$created_at <- as.POSIXct("2026-01-04 05:06:07", tz = "UTC")
  plan$registry_study_created_at <- as.POSIXct(
    "2026-01-02 03:04:05",
    tz = "UTC"
  )
  plan$skeleton_created_at <- as.POSIXct("2026-01-03 04:05:06", tz = "UTC")
  plan$expected_n_ids <- 123456L
  plan$expected_skeleton_file_count <- 1L
  plan$spec <- list(
    study = list(
      title = "Phase six parity fixture",
      implementation = list(project_prefix = "xp", conf_level = 0.95)
    ),
    min_expected_events_per_arm_per_year = 0,
    period_width = 4L,
    admin_censoring_isoyearweek = "2020-52",
    death_var = "rd_death_any_cause",
    enrollments = list(
      list(
        id = "01",
        name = "Enrollment one",
        treatment = list(
          description = "treated versus untreated",
          arms = list(intervention = "Treated", comparator = "Untreated")
        )
      ),
      list(
        id = "02",
        name = "Enrollment two",
        treatment = list(
          description = "treated versus untreated",
          arms = list(intervention = "Treated", comparator = "Untreated")
        )
      )
    )
  )

  rates1 <- .xp_rates(10.4, 62816, 16.9, 20.6, 98765, 12.0)
  rates2 <- .xp_rates(4.2, 31000, 13.5, 9.1, 51000, 17.8)

  mk_rd <- function(slot, rd, ett_id) {
    if (!stored) {
      return(list())
    }
    swereg:::.s3_rd_result(slot, .xp_curve(rd), ett_id, "tstop")
  }

  # The untruncated intention-to-treat slots, under `itt_untrunc = TRUE` only.
  # `rd` adds `rd_itt_untrunc` and `rd_curve_itt_untrunc`.
  mk_itt_u <- function(rates, rd = NULL, ett_id = NULL) {
    if (!itt_u) {
      return(list())
    }
    out <- list(rates_itt_untrunc = rates)
    if (!is.null(rd)) {
      out <- c(out, mk_rd("rd_itt_untrunc", rd, ett_id))
    }
    return(out)
  }

  r1 <- c(
    list(
      enrollment_id = "01",
      description = "ETT00001",
      summary = list(n_events = 42L),
      rates_pp_trunc = rates1,
      rates_pp = rates1,
      rates_itt = rates2
    ),
    mk_rd("rd_pp_trunc", -0.010, "ETT00001"),
    mk_rd("rd_pp", -0.011, "ETT00001"),
    mk_rd("rd_itt", -0.006, "ETT00001"),
    mk_itt_u(
      .xp_rates(4.6, 30500, 15.1, 8.8, 51500, 17.1),
      rd = -0.008,
      ett_id = "ETT00001"
    )
  )

  r2 <- c(
    list(
      enrollment_id = "01",
      description = "ETT00002",
      summary = list(n_events = 18L),
      rates_pp_trunc = rates2,
      rates_pp = rates2,
      rates_itt = rates2
    ),
    mk_rd("rd_pp_trunc", 0.004, "ETT00002"),
    mk_rd("rd_pp", 0.005, "ETT00002"),
    mk_itt_u(
      .xp_rates(4.0, 31500, 12.7, 9.3, 50500, 18.4)
    )
  )

  r3 <- c(
    list(
      enrollment_id = "02",
      description = "ETT00003",
      summary = list(n_events = 31L),
      rates_pp_trunc = rates1,
      rates_pp = rates1,
      rates_itt = rates1
    ),
    mk_rd("rd_pp_trunc", -0.002, "ETT00003"),
    mk_rd("rd_pp", -0.003, "ETT00003"),
    mk_rd("rd_itt", -0.001, "ETT00003"),
    mk_itt_u(
      .xp_rates(10.9, 62000, 17.6, 20.1, 99500, 20.2),
      rd = -0.003,
      ett_id = "ETT00003"
    )
  )

  r4 <- c(
    list(
      enrollment_id = "02",
      description = "ETT00004",
      summary = list(n_events = 5L),
      rates_pp_trunc = rates2,
      rates_pp = rates2
    )
  )

  r5 <- c(
    list(
      enrollment_id = "01",
      description = "ETT00005",
      summary = list(n_events = 77L),
      rates_pp_trunc = rates1,
      rates_pp = rates1,
      rates_itt = rates1
    ),
    mk_rd("rd_pp_trunc", -0.015, "ETT00005"),
    mk_rd("rd_pp", -0.016, "ETT00005"),
    mk_itt_u(
      .xp_rates(10.1, 63500, 15.9, 21.0, 98000, 21.4)
    )
  )

  r7 <- c(
    list(
      enrollment_id = "01",
      description = "ETT00007",
      summary = list(n_events = 2L),
      rates_pp_trunc = .xp_rates(0, 21000, 0, 6.0, 42000, 14.3),
      rates_pp = .xp_rates(0, 21000, 0, 6.0, 42000, 14.3),
      rates_itt = .xp_rates(0, 21000, 0, 6.0, 42000, 14.3)
    ),
    mk_itt_u(
      .xp_rates(0, 21500, 0, 6.2, 41500, 14.9)
    )
  )

  r8 <- c(
    list(
      enrollment_id = "01",
      description = "ETT00008",
      summary = list(n_events = 9L),
      rates_pp_trunc = .xp_rates(9.0, 1000, 900, 0.5, 40000, 1.25),
      rates_pp = .xp_rates(9.0, 1000, 900, 0.5, 40000, 1.25),
      rates_itt = .xp_rates(9.0, 1000, 900, 0.5, 40000, 1.25)
    ),
    mk_itt_u(
      .xp_rates(9.4, 980, 959, 0.5, 40500, 1.23)
    )
  )

  plan$results_ett <- list(
    ETT00001 = r1,
    ETT00002 = r2,
    ETT00003 = r3,
    ETT00004 = r4,
    ETT00005 = r5,
    ETT00007 = r7,
    ETT00008 = r8
  )
  # s3 stores the per-level records of the minimum-events rule for every
  # subgroup variable of an ETT, in both estimands. Every level passes.
  for (i in seq_len(nrow(plan$ett))) {
    eid <- plan$ett$ett_id[i]
    if (is.null(plan$results_ett[[eid]])) {
      next
    }
    for (sv in plan$ett$subgroup_vars[[i]]) {
      for (est in c("pp", "itt")) {
        lv <- character(0)
        if (eid == "ETT00001" && sv == "rd_age_band") {
          lv <- c("younger", "older")
        }
        if (eid == "ETT00001" && sv == "rd_bmi" && est == "pp") {
          lv <- c("low", "high")
        }
        recs <- lapply(lv, function(l) {
          return(list(
            withheld = FALSE,
            exempt = FALSE,
            status = swereg:::.HORIZON_STATUS_PASS
          ))
        })
        names(recs) <- lv
        plan$results_ett[[eid]][[paste0("sgrule_", sv, "_", est)]] <- recs
      }
    }
  }

  t1a <- .xp_table1(1L)
  t1b <- .xp_table1(2L)
  plan$results_enrollment <- list(
    `01` = list(
      table1_raw = t1b,
      table1_unweighted = t1a,
      table1_ipw = t1a,
      table1_ipw_trunc = t1a,
      table1_ipw_trunc_main = .xp_table1_main(1L),
      n_baseline = 1000L,
      n_baseline_intervention = 300L,
      n_baseline_comparator = 700L,
      adherence = .xp_adherence(1L)
    ),
    # No raw panel at all.
    `02` = list(
      table1_raw = NULL,
      table1_unweighted = t1b,
      table1_ipw = t1b,
      table1_ipw_trunc = t1b,
      table1_ipw_trunc_main = .xp_table1_main(2L),
      n_baseline = 640L,
      n_baseline_intervention = 210L,
      n_baseline_comparator = 430L,
      adherence = .xp_adherence(2L)
    )
  )

  # The baseline person-trials per arm of each subgroup level, as
  # `.s3_enrollment_worker()` stores them. Only enrollment 01 has subgroup
  # variables. Each variable sums to its 300 intervention and 700 comparator
  # baseline person-trials, and no value is missing. `rd_absent` is in no
  # baseline row, so it has no counts.
  if (subgroups) {
    plan$results_enrollment[["01"]]$subgroup_counts <- data.table::data.table(
      variable = rep(c("rd_age_band", "rd_bmi", "rd_parity"), each = 2L),
      level = c("older", "younger", "high", "low", "0", "1+"),
      n_intervention = c(160L, 140L, 130L, 170L, 120L, 180L),
      n_comparator = c(390L, 310L, 280L, 420L, 300L, 400L)
    )
  }

  if (fill_summary) {
    plan$results_enrollment[["01"]]$fill_summary <- .xp_fill_summary(1L)
    plan$results_enrollment[["02"]]$fill_summary <- .xp_fill_summary(2L)
  }

  plan$enrollment_counts <- list(
    `01` = list(
      attrition = data.table::data.table(
        enrollment_period_id = c(
          1L,
          2L,
          NA,
          1L,
          2L,
          NA,
          1L,
          2L,
          NA,
          1L,
          2L,
          NA
        ),
        # `landmark_observed` is here on purpose. Every other criterion is a
        # name the label lookup does not hold, so without it the Attrition
        # sheet's `step_label` column exercises only its fallback branch and
        # a broken lookup would still render a sheet that looks right.
        criterion = c(
          "before_exclusions",
          "before_exclusions",
          "before_exclusions",
          "age",
          "age",
          "age",
          "prior_disease",
          "prior_disease",
          "prior_disease",
          "landmark_observed",
          "landmark_observed",
          "landmark_observed"
        ),
        n_persons = c(
          3000,
          3200,
          5000,
          2500,
          2600,
          4000,
          1800,
          1900,
          3100,
          1600,
          1700,
          2800
        ),
        n_person_trials = c(
          25000,
          25000,
          50000,
          20000,
          20000,
          40000,
          15000,
          15000,
          30000,
          13000,
          13000,
          26000
        ),
        n_intervention = c(
          500,
          500,
          1000,
          450,
          450,
          900,
          400,
          400,
          800,
          350,
          350,
          700
        ),
        n_comparator = c(
          2000,
          2000,
          4000,
          1550,
          1550,
          3100,
          1100,
          1100,
          2200,
          1000,
          1000,
          2000
        )
      ),
      matching = data.table::data.table(
        enrollment_period_id = c(1L, 2L),
        n_intervention_total = c(800, 820),
        n_comparator_total = c(2200, 2300),
        n_intervention_enrolled = c(150, 150),
        n_comparator_enrolled = c(350, 350)
      )
    ),
    # LEGACY attrition: `prior_disease` has no global row, so
    # `.attrition_overall()` returns NULL and this enrollment lacks overall attrition
    # counts, no table-of-contents row and no CONSORT sidecar. And no matching.
    `02` = list(
      attrition = data.table::data.table(
        enrollment_period_id = c(1L, 2L, NA, 1L, 2L, NA, 1L, 2L),
        criterion = c(
          "before_exclusions",
          "before_exclusions",
          "before_exclusions",
          "age",
          "age",
          "age",
          "prior_disease",
          "prior_disease"
        ),
        n_persons = c(1500, 1600, 2600, 1300, 1350, 2100, 900, 950),
        n_person_trials = c(
          12000,
          12000,
          24000,
          10000,
          10000,
          20000,
          7000,
          7000
        ),
        n_intervention = c(250, 250, 500, 220, 220, 440, 200, 200),
        n_comparator = c(1000, 1000, 2000, 800, 800, 1600, 550, 550)
      )
    )
  )
  # The stamps that the real s1, s2 and s3 set. The writers stop without them.
  plan <- tte_stamp_stages(plan)
  # A level record of s3 is a full horizon record. Each level takes the
  # record of its ETT, with its own `withheld`, `exempt` and `status`. The
  # subgroup rows of the Minimum events sheets read its `max_passing_cut`
  # and `by_year`.
  for (eid in names(plan$results_ett)) {
    res <- plan$results_ett[[eid]]
    for (slot in grep("^sgrule_.+_(pp|itt)$", names(res), value = TRUE)) {
      own <- res[[paste0("horizon_", sub("^.*_", "", slot))]]
      if (is.list(own)) {
        res[[slot]] <- lapply(res[[slot]], function(x) {
          return(utils::modifyList(own, x))
        })
      }
    }
    plan$results_ett[[eid]] <- res
  }
  return(invisible(plan))
}

# --- the four project shapes -------------------------------------------------
#
# `protocol_ett_id` names the trial in Specification.
# `subgroups` decides whether Subgroups contains estimates.
# The four shapes mirror the four projects that call `$export_tables()`.
#
# `protocol_explicit` and `protocol_explicit_alt` name DIFFERENT trials, so the
# protocol sheet and its table-of-contents row differ between them.
.XP_SHAPES <- list(
  list(
    name = "protocol_explicit",
    subgroups = TRUE,
    protocol = "ETT00002"
  ),
  list(name = "protocol_default", subgroups = TRUE, protocol = NULL),
  list(
    name = "protocol_explicit_alt",
    subgroups = TRUE,
    protocol = "ETT00001"
  ),
  list(
    name = "protocol_default_no_subgroups",
    subgroups = FALSE,
    protocol = NULL
  )
)

# --- capture -----------------------------------------------------------------

#' Pixel width and height of a PNG, read from its IHDR chunk.
.xp_png_dim <- function(path) {
  raw <- readBin(path, "raw", n = 33L)
  wh <- as.integer(raw[17:24])
  c(
    width = sum(wh[1:4] * c(16777216, 65536, 256, 1)),
    height = sum(wh[5:8] * c(16777216, 65536, 256, 1))
  )
}

#' Page width and height of a PDF, in points, from the first /MediaBox.
#'
#' `cairo_pdf()` and `rsvg::rsvg_pdf()` write PDF 1.5 or later, and both put
#' the page dictionary inside a FlateDecode object stream. `/MediaBox` is
#' therefore NOT visible in the raw bytes, and a reader that searches them only
#' returns `NA` for every file. An `NA` compared against an `NA` passes, so
#' that reader is a check that cannot go red.
#'
#' This one searches the raw bytes first, then inflates each stream and
#' searches again.
.xp_pdf_dim <- function(path) {
  media_box <- function(bytes) {
    at <- grepRaw("/MediaBox", bytes, fixed = TRUE, all = FALSE)
    if (length(at) == 0L) {
      return(NULL)
    }
    chunk <- rawToChar(bytes[at:min(length(bytes), at + 120L)])
    m <- regmatches(
      chunk,
      regexpr("\\[ *[-0-9.]+ +[-0-9.]+ +[-0-9.]+ +[-0-9.]+ *\\]", chunk)
    )
    if (length(m) == 0L) {
      return(NULL)
    }
    n <- as.numeric(strsplit(trimws(gsub("[][]", " ", m)), " +")[[1L]])
    c(width = n[3L] - n[1L], height = n[4L] - n[2L])
  }
  raw <- readBin(path, "raw", n = file.size(path))
  found <- media_box(raw)
  if (!is.null(found)) {
    return(found)
  }
  starts <- grepRaw("stream\r\n|stream\n", raw, all = TRUE)
  for (st in starts) {
    off <- if (identical(rawToChar(raw[st + 6L]), "\r")) st + 8L else st + 7L
    en <- grepRaw("endstream", raw, offset = off, all = FALSE)
    if (length(en) == 0L) {
      next
    }
    body <- raw[off:(en - 1L)]
    inflated <- tryCatch(
      memDecompress(body, type = "gzip"),
      error = function(e) NULL
    )
    if (is.null(inflated)) {
      next
    }
    found <- media_box(inflated)
    if (!is.null(found)) {
      return(found)
    }
  }
  c(width = NA_real_, height = NA_real_)
}


# The Overview rows whose value is a property of the MACHINE, not of the
# export path. `.write_provenance()` writes a clock reading and five version
# strings. Every one of them changes without any change to the code under test,
# so the capture masks the value and keeps the label under comparison.
#
# `swereg version (export)` is the one that bites. It reads `DESCRIPTION`, so a
# release bump turned the snapshot red on all eight cases, once per sheet.
# `swereg version (s2)` and `(s3)` read the stamps that s3 stores, and a
# fixture stamped by the running version moves with every release too.
# `R version` and `data.table version` do the same on any upgrade.
.XP_MASKED_PROVENANCE_ROWS <- c(
  "Exported at",
  "R version",
  "swereg version (export)",
  "swereg version (s2)",
  "swereg version (s3)",
  "data.table version"
)

.xp_read_sheets <- function(path) {
  wb <- openxlsx::loadWorkbook(path)
  nms <- names(wb)
  out <- lapply(nms, function(s) {
    d <- openxlsx::read.xlsx(
      path,
      sheet = s,
      colNames = FALSE,
      skipEmptyRows = FALSE,
      skipEmptyCols = FALSE
    )
    if (is.null(d)) {
      return(NULL)
    }
    d <- as.data.frame(d, stringsAsFactors = FALSE)
    rownames(d) <- NULL
    names(d) <- paste0("C", seq_len(ncol(d)))
    # Mask the six machine-dependent values named in
    # `.XP_MASKED_PROVENANCE_ROWS`. Every other cell of the sheet, and every
    # label in column 1, stays under comparison.
    if (identical(s, "Overview") && ncol(d) >= 2L) {
      hit <- which(!is.na(d[[1L]]) & d[[1L]] %in% .XP_MASKED_PROVENANCE_ROWS)
      if (length(hit) > 0L) d[hit, 2L] <- "<masked>"
    }
    d
  })
  names(out) <- nms
  list(sheet_names = nms, sheets = out)
}

#' Record the DATA each figure renderer receives, without changing what it
#' draws. The wrappers are installed for one export and removed afterwards.
.xp_with_render_capture <- function(expr) {
  cap <- new.env(parent = emptyenv())
  cap$forest <- list()
  cap$love <- list()
  cap$consort <- list()
  ns <- "swereg"
  orig_love <- swereg:::.render_love_plot
  orig_forest <- swereg:::.render_combined_forest_plot
  orig_dot <- swereg:::.build_consort_dot
  on.exit(
    {
      utils::assignInNamespace(".render_love_plot", orig_love, ns)
      utils::assignInNamespace(
        ".render_combined_forest_plot",
        orig_forest,
        ns
      )
      utils::assignInNamespace(".build_consort_dot", orig_dot, ns)
    },
    add = TRUE
  )
  utils::assignInNamespace(
    ".render_love_plot",
    function(df, ...) {
      cap$love[[length(cap$love) + 1L]] <- df
      orig_love(df, ...)
    },
    ns
  )
  utils::assignInNamespace(
    ".render_combined_forest_plot",
    function(df, ...) {
      cap$forest[[length(cap$forest) + 1L]] <- df
      orig_forest(df, ...)
    },
    ns
  )
  utils::assignInNamespace(
    ".build_consort_dot",
    function(...) {
      out <- orig_dot(...)
      cap$consort[[length(cap$consort) + 1L]] <- out
      out
    },
    ns
  )
  force(expr)
  list(
    forest = cap$forest,
    love = cap$love,
    consort = cap$consort
  )
}

.xp_capture_one <- function(fixture, shape, dir, fill_summary = FALSE) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  plan <- .xp_plan(
    fixture,
    subgroups = shape$subgroups,
    fill_summary = fill_summary,
    itt_untrunc = TRUE
  )
  path <- file.path(dir, "tables.xlsx")
  renderer <- .xp_with_render_capture(
    suppressMessages(suppressWarnings(plan$export_tables(
      path = path,
      protocol_ett_id = shape$protocol
    )))
  )
  sheets <- .xp_read_sheets(path)
  # `feasibility.xlsx` is a workbook, not an image. swereg 27.3.1 writes it
  # beside `tables.xlsx`.
  files <- sort(setdiff(
    list.files(dir),
    c("tables.xlsx", "results.qs2", "feasibility.xlsx")
  ))
  # NO BYTE DIGEST. `ggplot2::ggsave()` picks its rasteriser by probing for
  # `ragg`, and `ragg` is in neither Imports nor Suggests. `R CMD check` hides
  # it, so the same figure rasterises through cairo there and through ragg in an
  # ordinary session. The two files differ in 3.62% of their pixels with an
  # identical `IHDR`. The capture therefore records what an artefact IS, not
  # what its bytes are.
  #
  # AND NO BYTE SIZE IN THE SNAPSHOT. `size` below is LIVE ONLY:
  # `.xp_snapshot()` drops it, and `.xp_strip_image_size()` says why. Do not
  # add it back to the stored side.
  imgs <- lapply(files, function(f) {
    p <- file.path(dir, f)
    dim <- if (grepl("\\.png$", f)) .xp_png_dim(p) else .xp_pdf_dim(p)
    list(
      name = f,
      dim = dim,
      size = file.size(p)
    )
  })
  names(imgs) <- files
  list(
    path = path,
    estimates = plan$get_estimates(),
    subgroups = plan$get_subgroups(),
    feasibility = .xp_read_sheets(file.path(dir, "feasibility.xlsx"))$sheets,
    sheet_names = sheets$sheet_names,
    sheets = sheets$sheets,
    image_names = files,
    images = imgs,
    renderer = renderer
  )
}

# ONE case carries a follow-up fill summary, and that is deliberate.
#
# The missing data section of Data checks reports what s1 filled. Neither the fixture
# nor the protocol shape touches the fill, so the table is the same under all
# eight. One case pins that table. Eight would pin the same cells eight times,
# and would leave no case pinning the one-line body of a plan that filled
# nothing. Both bodies are real, and each has a home here.
.XP_FILL_SUMMARY_CASE <- "new/protocol_default"

.xp_capture_all <- function(root) {
  out <- list()
  for (fixture in c("legacy", "new")) {
    for (shape in .XP_SHAPES) {
      key <- paste(fixture, shape$name, sep = "/")
      out[[key]] <- .xp_capture_one(
        fixture,
        shape,
        file.path(root, gsub("/", "_", key)),
        fill_summary = identical(key, .XP_FILL_SUMMARY_CASE)
      )
    }
  }
  out
}


# The snapshot fixture, and how to rewrite it.

.xp_snapshot_path <- function() {
  return(testthat::test_path("fixtures", "export_tables_snapshot.qs2"))
}

# Drop `size` from every captured image.
#
# THE SNAPSHOT MUST HOLD NO FIELD THAT TWO RUNS OF ONE TREE CAN DISAGREE ON.
# `file.size()` on a PDF is not reproducible here. Cairo writes a creation
# timestamp into the file, so the compressed length moves by one byte between
# runs. Two runs of unchanged code were compared on this fixture. Nine stored
# image entries moved, on `tables_consort_01.pdf` and on
# `tables_love_plot.pdf`, and the same field moved in both directions.
#
# A field that moves on its own reports a change that nobody made. It cost one
# review round: a diff of the enrollment-01 sidecar looked like a defect in a
# change that never touched enrollment 01.
#
# The LIVE capture keeps `size`, and
# `test-export_tables_accessor_parity.R` reads it there to prove that every
# image carries bytes. Only the STORED side drops it.
.xp_strip_image_size <- function(cases) {
  lapply(cases, function(case) {
    case$images <- lapply(case$images, function(img) {
      img[setdiff(names(img), "size")]
    })
    case
  })
}

# Run one export per case and package the result as the snapshot.
#
# The snapshot records no rendering stack. It recorded one while a PNG digest
# was under comparison, to gate that comparison on the stack it was measured
# on. The gate never worked: it listed ggplot2, patchwork, rsvg and
# `capabilities("cairo")`, and it listed neither `ragg` nor any font, so it
# could not see the two things that decide the pixels.
.xp_snapshot <- function(root) {
  list(cases = .xp_strip_image_size(.xp_capture_all(root)))
}

# Rewrite `fixtures/export_tables_snapshot.qs2` from the CURRENT code.
#
# Run this only when a change to the export path is intended. The test then
# reports what moved, and a reviewer reads that report before the snapshot is
# rewritten. Rewriting it to clear a red test destroys the record the test
# exists to keep.
.xp_regenerate_snapshot <- function(path = .xp_snapshot_path()) {
  stopifnot(dir.exists(dirname(path)))
  root <- tempfile("xp-snapshot-")
  dir.create(root, recursive = TRUE)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  qs2::qs_save(.xp_snapshot(root), path)
  return(invisible(path))
}

.wb_sheets <- c(
  "Overview",
  "Specification",
  "Flow",
  "Table 1",
  "Results",
  "Subgroups",
  "Sensitivity",
  "Data checks"
)

.wb_read <- function(path, sheet) {
  return(openxlsx::read.xlsx(
    path,
    sheet,
    sep.names = " ",
    skipEmptyCols = FALSE,
    startRow = if (sheet %in% c("Subgroups", "Flow")) 3L else 1L,
    na.strings = character(0)
  ))
}

# Use the full contrast key even when one trial has several pairs.
.wb_key <- function(id, outcome, weeks, estimand, intervention, comparator) {
  return(paste(
    id,
    outcome,
    weeks,
    toupper(estimand),
    intervention,
    comparator,
    sep = "|"
  ))
}

.wb_expect_estimates <- function(path, e) {
  measures <- c(
    "Observed events (int)" = "events_unweighted_int",
    "Observed events (cmp)" = "events_unweighted_cmp",
    "Observed PY (int)" = "py_unweighted_int",
    "Observed PY (cmp)" = "py_unweighted_cmp",
    "Weighted events (int)" = "events_int",
    "Weighted events (cmp)" = "events_cmp",
    "Weighted PY (int)" = "py_int",
    "Weighted PY (cmp)" = "py_cmp",
    "Weighted rate/100k PY (int)" = "rate_int",
    "Weighted rate/100k PY (cmp)" = "rate_cmp",
    "Persons with event (int)" = "persons_event_int",
    "Persons with event (cmp)" = "persons_event_cmp",
    "Confidence level" = "conf_level",
    "Reportable weeks" = "horizon_reportable_weeks"
  )
  effects <- c(
    "Risk (int)" = "risk_int",
    "Risk (cmp)" = "risk_cmp",
    "RD per 10,000" = "rd",
    "RD lower" = "rd_lo",
    "RD upper" = "rd_hi",
    RR = "rr",
    "RR lower" = "rr_lo",
    "RR upper" = "rr_hi",
    NNT = "nnt",
    "NNT lower" = "nnt_lo",
    "NNT upper" = "nnt_hi",
    "Death risk (int)" = "risk_death_int",
    "Death risk (cmp)" = "risk_death_cmp",
    "Death RD per 10,000" = "rd_death",
    "Death RD lower" = "rd_death_lo",
    "Death RD upper" = "rd_death_hi"
  )
  for (sheet in c("Results", "Sensitivity")) {
    weight <- if (sheet == "Results") "truncated" else "untruncated"
    s <- .wb_read(path, sheet)
    x <- e[which(e$weights == weight)]
    expect_identical(unique(s$Weights), weight)
    key <- .wb_key(
      s$ETT,
      s[["Outcome variable"]],
      s[["Follow-up (weeks)"]],
      s$Estimand,
      s$Intervention,
      s$Comparator
    )
    expect_false(anyDuplicated(key) > 0L)
    want <- .wb_key(
      x$ett_id,
      x$outcome_var,
      x$follow_up,
      x$estimand,
      x$intervention_name,
      x$comparator_name
    )
    at <- match(want, key)
    expect_false(anyNA(at))
    missing <- !key %in% want
    expect_true(all(s[["Rates status"]][missing] == "not computed"))
    expect_true(all(s[["RD status"]][missing] == "not computed"))
    absent <- c(
      names(measures),
      names(effects),
      "NNT direction",
      "PP PY retention (int / cmp)",
      "Horizon status",
      "RR status",
      "Death RD status"
    )
    for (nm in absent) {
      expect_true(
        all(is.na(s[missing, nm])),
        info = paste(sheet, "unmatched key", nm)
      )
    }
    g <- s[at, ]
    expect_identical(g[["Enrollment ID"]], x$enrollment_id)
    expect_identical(g$Enrollment, x$enrollment_name)
    expect_identical(g$Outcome, x$outcome_name)
    expect_identical(as.character(g[["Horizon status"]]), x$horizon_status)
    expect_identical(
      as.character(g[["RD status"]]),
      ifelse(x$rd_stored, x$interval_status, "not computed")
    )
    expect_identical(as.character(g[["RR status"]]), x$rr_status)
    expect_identical(as.character(g[["Death RD status"]]), x$rd_death_status)
    expect_identical(
      g[["Rates status"]],
      ifelse(x$rates_stored, "stored", "not computed")
    )
    expect_true(all(c(names(measures), names(effects)) %in% names(g)))
    for (nm in names(measures)) {
      expect_equal(
        as.numeric(g[[nm]]),
        x[[measures[[nm]]]],
        tolerance = 1e-10,
        info = paste(sheet, nm)
      )
    }
    held <- function(s) {
      return(!is.na(s) & startsWith(s, "below minimum-events rule"))
    }
    withheld <- held(x$horizon_status) | held(x$interval_status)
    no_ci <- is.finite(x$rd) & (!is.finite(x$rd_lo) | !is.finite(x$rd_hi))
    for (nm in names(effects)) {
      field <- effects[[nm]]
      ne <- withheld
      if (grepl("^rd($|_lo|_hi)", field)) {
        ne <- ne | no_ci
      }
      if (startsWith(field, "rr")) {
        ne <- ne | held(x$rr_status)
      }
      if (grepl("death", field)) {
        ne <- ne | held(x$rd_death_status)
      }
      scale <- if (startsWith(field, "rd")) 10000 else 1
      expect_identical(
        which(g[[nm]] == "NE"),
        which(ne),
        info = paste(sheet, nm)
      )
      expect_equal(
        as.numeric(g[[nm]][!ne]),
        scale * x[[field]][!ne],
        tolerance = 1e-10,
        info = paste(sheet, nm)
      )
    }
    direction <- x$nnt_direction
    direction[withheld] <- "NE"
    expect_identical(as.character(g[["NNT direction"]]), direction)
  }
}

.wb_body <- function(x, header = 1L) {
  m <- unname(as.matrix(x))
  colnames(m) <- m[header, ]
  return(m[-seq_len(header), , drop = FALSE])
}

.wb_expect_feasibility <- function(got, want) {
  table1 <- "Table 1 (filterable)"
  want[[table1]]$C4 <- iri_wording(
    want[[table1]]$C4,
    6,
    "Covariate",
    "Confounder"
  )
  spec <- "Study Specification"
  want[[spec]]$C2 <- iri_models(want[[spec]]$C2, 16, iri_unknown)
  expect_identical(names(got), names(want)[3:11])
  want <- iri_reword_27_4_4(want)
  # A step without an overall count stands in two sheets since 27.4.4.
  coverage <- "Coverage (ETT)"
  unknown <- startsWith(got[[coverage]]$C11, "Not known") %in% TRUE
  if (any(unknown)) {
    expect_identical(got[[coverage]]$C4[unknown], "prior_disease")
    got[[coverage]] <- got[[coverage]][!unknown, ]
    rownames(got[[coverage]]) <- NULL
  }
  for (sheet in names(got)) {
    expect_equal(got[[sheet]], want[[sheet]], info = sheet)
  }
}

# Both saved workbooks predate the current sheet layout. Read their original
# blocks in place and locate the corresponding blocks by heading.
.wb_expect_migration <- function(got, want) {
  cells <- function(s) return(unname(as.matrix(s)))
  g <- lapply(got, cells)
  w <- lapply(want, cells)
  check <- function(target, old, first = 1L) {
    ref <- w[[old]]
    last <- nrow(ref)
    note <- grep("^Not shown:", ref[, 1])
    if (length(note)) {
      expect_true(
        paste(ref[note, 1], "The sheet is in feasibility.xlsx.") %in%
          g[[target]][, 1]
      )
      last <- note - 2L
    }
    ref <- ref[first:last, , drop = FALSE]
    at <- if (old == "Enrollments") {
      match("Enrollments", g[[target]][, 1]) + 1L
    } else {
      match(ref[1, 1], g[[target]][, 1])
    }
    expect_false(is.na(at), info = old)
    expect_equal(
      g[[target]][
        at - 1L + seq_len(nrow(ref)),
        seq_len(ncol(ref)),
        drop = FALSE
      ],
      ref,
      info = old
    )
  }
  n <- max(which(!is.na(w$Provenance[, 1])))
  expect_identical(g$Overview[seq_len(n), 1:2], w$Provenance[seq_len(n), 1:2])
  expect_identical(g$Overview[2:9, 5], .wb_sheets)
  for (sheet in c("Target trial protocol", "Enrollments", "ETTs")) {
    check("Specification", sheet)
  }
  check("Table 1", "Table 1", 3L)
  for (sheet in c("Table S2", "Table S3")) {
    check("Data checks", sheet)
  }
  missing <- w[["Table S1 Missing data"]]
  expect_identical(g[["Data checks"]][1, 1], missing[1, 1])
  if (ncol(missing) > 1L) {
    check("Data checks", "Table S1 Missing data", 3L)
  } else {
    expect_true(
      "No follow-up fill summary was stored." %in% g[["Data checks"]][, 1]
    )
  }
  for (sheet in grep("^Attrition_", names(w), value = TRUE)) {
    id <- sub("Attrition_", "", sheet)
    rows <- which(g$Flow[, 1] == id)
    old <- w[[sheet]][-(1:2), ]
    # A step whose window is the whole earlier record does not state it.
    old[] <- sub(" (lifetime before baseline)", "", old, fixed = TRUE)
    expect_equal(g$Flow[c(3L, rows), 2:13], old, info = sheet)
  }
  for (i in seq_len(nrow(w$Enrollments) - 1L)) {
    id <- w$Enrollments[i + 1L, 1L]
    count <- w$Enrollments[i + 1L, 7L]
    at <- which(g$Flow[, 1] == id & g$Flow[, 2] == "analysis_dataset")
    expect_identical(g$Flow[at, 5], count, info = id)
  }
  .wb_expect_contrasts(g, w)
}

.wb_expect_contrasts <- function(g, w) {
  expect_cells <- function(got, want) {
    # Roundoff can cross zero. Keep signs and nonfinite cells exact.
    a <- suppressWarnings(as.numeric(got))
    b <- suppressWarnings(as.numeric(want))
    finite <- is.finite(a) & is.finite(b)
    expect_identical(got[!finite], want[!finite])
    expect_identical(sign(a[finite]), sign(b[finite]))
    expect_identical(iri_diff(got, want, 1e-12, est), character(0))
    return(invisible(NULL))
  }
  summary <- w$Summary[-1L, ]
  main <- .wb_body(g$Results)
  alt <- .wb_body(g$Sensitivity)
  for (est in c("PP", "ITT")) {
    x <- main[main[, "Estimand"] == est, ]
    expect_setequal(x[, "ETT"], summary[, 1])
    x <- x[match(summary[, 1], x[, "ETT"]), ]
    expect_identical(
      paste(x[, "Enrollment ID"], x[, "Enrollment"], sep = ": "),
      summary[, 2]
    )
    expect_identical(x[, "Outcome"], summary[, 3])
    expect_identical(x[, "Follow-up (weeks)"], summary[, 4])
    if (est == "PP") {
      expect_identical(x[, "PP PY retention (int / cmp)"], summary[, 9])
    }
    events <- ifelse(
      is.na(x[, "Persons with event (int)"]),
      NA_character_,
      paste(
        x[, "Persons with event (int)"],
        x[, "Persons with event (cmp)"],
        sep = " / "
      )
    )
    expect_identical(events, summary[, if (est == "PP") 7L else 5L])
    key <- function(m) return(do.call(paste, as.data.frame(m)))
    labels <- c(
      "Enrollment",
      "Intervention",
      "Comparator",
      "Outcome",
      "Follow-up (weeks)"
    )
    old <- w[[paste(est, "results")]][-(1:3), ]
    at <- match(key(old[, 1:5]), key(x[, labels]))
    expect_false(anyNA(at))
    expect_cells(unname(x[at, 34:39]), old[, 6:11])
    if (ncol(old) >= 20L) {
      expect_cells(unname(x[at, c(30, 31, 13)]), old[, 18:20])
    }
    sensitivity <- w[[paste0("Weight truncation (", est, ")")]][-(1:4), ]
    y <- alt[alt[, "Estimand"] == est, ]
    at <- match(key(sensitivity[, 1:5]), key(y[, labels]))
    expect_false(anyNA(at))
    absent <- which(sensitivity[, 18] == "not computed")
    expect_true(all(y[at[absent], "Rates status"] == "not computed"))
    sensitivity[absent, 18:23] <- NA_character_
    absent <- which(sensitivity[, 27] == "not computed")
    expect_true(all(y[at[absent], "RD status"] == "not computed"))
    sensitivity[absent, 27] <- NA_character_
    expect_cells(unname(y[at, 34:39]), sensitivity[, 18:23])
    if (ncol(sensitivity) >= 27L) expect_cells(y[at, 13], sensitivity[, 27])
  }
}

.wb_ratio_ci <- function(r, lo, hi) {
  ci <- sprintf("%.2f to %.2f", lo, hi)
  ci[!is.finite(lo)] <- "no CI"
  ci[!is.finite(r)] <- NA_character_
  return(ci)
}

.wb_number <- function(got, want, ne = rep(FALSE, length(want))) {
  expect_identical(which(got == "NE"), which(ne))
  got[ne] <- NA_character_
  want[ne] <- NA_real_
  expect_equal(as.numeric(got), as.numeric(want), tolerance = 1e-12)
}


# The independent fixture stores both measures for every subgroup level.
# Compare the whole comparison to its main estimates and the joint test to
# the subgroup records. A literal "all" is a level when Scope says so.
.wb_expect_subgroups <- function(out, e, s) {
  all <- which(out$Scope == "Whole comparison")
  expect_identical(
    which(out$Scope == "Subgroup level"),
    seq_len(nrow(out))[-all]
  )
  key <- function(id, variable, level) {
    return(paste(id, variable, level, sep = "|"))
  }
  rows <- key(out$ETT[-all], out$Subgroup[-all], out$Level[-all])
  expect_identical(anyDuplicated(rows), 0L)
  for (est in c("pp", "itt")) {
    x <- e[which(e$estimand == est & e$weights == "truncated")]
    g <- s[which(s$measure == "rd" & s$estimand == est)]
    labels <- x[match(out$ETT, x$ett_id)]
    expect_identical(out$Outcome, labels$outcome_name)
    expect_equal(as.numeric(out[["Follow-up (weeks)"]]), labels$follow_up)
    expect_identical(out$Intervention, labels$intervention_name)
    expect_identical(out$Comparator, labels$comparator_name)
    expect_identical(out[["Enrollment ID"]], labels$enrollment_id)
    x <- labels[all]
    want <- key(g$ett_id, g$subgroup_var, g$subgroup_level)
    expect_identical(anyDuplicated(want), 0L)
    expect_setequal(rows, want)
    g <- g[match(rows, want)]
    cells <- function(label) return(out[[paste(toupper(est), label)]])
    expect_identical(cells("horizon status")[-all], g$horizon_status)
    expect_identical(cells("RD status")[-all], g$interval_status)
    expect_identical(cells("RR status")[-all], g$rr_status)
    expect_identical(cells("ratio of RRs status")[-all], g$rr_ratio_status)
    expect_identical(cells("horizon status")[all], x$horizon_status)
    expect_identical(cells("RD status")[all], x$interval_status)
    expect_identical(cells("RR status")[all], x$rr_status)
    expect_identical(
      cells("RD 95% CI")[all],
      sprintf("%+.2f to %+.2f", 10000 * x$rd_lo, 10000 * x$rd_hi)
    )
    expect_identical(
      cells("RR 95% CI")[all],
      .wb_ratio_ci(x$rr, x$rr_lo, x$rr_hi)
    )
    .wb_number(cells("RD per 10,000")[all], 10000 * x$rd)
    .wb_number(cells("RR")[all], x$rr)
    first <- match(
      paste(out$ETT[all], out$Subgroup[all]),
      paste(g$ett_id, g$subgroup_var)
    )
    expect_false(anyNA(first))
    expect_identical(cells("joint RD status")[all], g$em_rd_status[first])
    joint_ne <- startsWith(g$em_rd_status[first], "below minimum-events rule")
    .wb_number(
      cells("joint RD statistic")[all],
      g$em_rd_statistic[first],
      joint_ne
    )
    .wb_number(cells("joint RD df")[all], g$em_rd_df[first], joint_ne)
    .wb_number(cells("joint RD p")[all], g$em_rd_pvalue[first], joint_ne)
    expect_true(all(is.na(cells("joint RD p")[-all])))
    withheld <- startsWith(g$interval_status, "below minimum-events rule")
    no_ci <- !is.finite(g$rd_lo)
    .wb_number(cells("RD per 10,000")[-all], 10000 * g$rd, no_ci)
    rd_ci <- sprintf("%+.2f to %+.2f", 10000 * g$rd_lo, 10000 * g$rd_hi)
    rd_ci[no_ci] <- "NE"
    rd_ci[withheld] <- "Withheld (minimum-events rule)"
    expect_identical(cells("RD 95% CI")[-all], rd_ci)
    .wb_number(cells("RR")[-all], g$rr, withheld)
    rr_ci <- .wb_ratio_ci(g$rr, g$rr_lo, g$rr_hi)
    rr_ci[withheld] <- "NE"
    expect_identical(cells("RR 95% CI")[-all], rr_ci)
    difference_ne <- startsWith(g$rd_diff_status, "below minimum-events rule")
    .wb_number(
      cells("RD difference per 10,000")[-all],
      10000 * g$rd_diff,
      difference_ne
    )
    expect_identical(cells("RD difference status")[-all], g$rd_diff_status)
    diff_ci <- sprintf(
      "%+.2f to %+.2f",
      10000 * g$rd_diff_lo,
      10000 * g$rd_diff_hi
    )
    diff_ci[!is.finite(g$rd_diff_lo)] <- NA_character_
    diff_ci[g$rd_diff_status == "reference level"] <- "reference"
    diff_ci[difference_ne] <- "NE"
    expect_identical(cells("RD difference 95% CI")[-all], diff_ci)
    ratio_ne <- startsWith(g$rr_ratio_status, "below minimum-events rule")
    .wb_number(cells("ratio of RRs")[-all], g$rr_ratio, ratio_ne)
    ci <- .wb_ratio_ci(g$rr_ratio, g$rr_ratio_lo, g$rr_ratio_hi)
    ci[g$rr_ratio_status == "reference level"] <- "reference"
    ci[ratio_ne] <- "NE"
    expect_identical(cells("ratio of RRs 95% CI")[-all], ci)
  }
}
