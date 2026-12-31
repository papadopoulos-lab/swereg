# dev/check_ccw_evidence.R applies the criteria of dev/ccw_evidence.md. Here it
# reads invented evidence that passes, and then one fault for each criterion.

.ce_root <- testthat::test_path("..", "..")
skip_if_not(
  file.exists(file.path(.ce_root, "dev", "check_ccw_evidence.R")),
  "dev/ is not in the built package"
)
.ce <- new.env()
for (.ce_file in c(
  "ccw_evidence_gformula.R",
  "ccw_evidence_blocks.R",
  "check_ccw_evidence.R",
  "generate_ccw_evidence.R"
)) {
  sys.source(file.path(.ce_root, "dev", .ce_file), .ce)
}

.ce_md5 <- c(a = "1", b = "2")

# Invented evidence of the full plan that meets every criterion.
.ce_passing <- function() {
  plan <- .ce$ccw_plan()
  runs <- plan$runs[, list(
    run,
    replicates = planned,
    distinct = planned,
    first = seed,
    last = seed + planned - 1L,
    errors = 0L,
    messages = ""
  )]
  s <- data.table::rbindlist(lapply(runs$run, function(r) {
    .ce$ccw_expected(plan, r)
  }))
  s[runs, on = "run", replicates := i.replicates]
  s[analysis == "entry", replicates := 500L]
  # A bias of 0.0001, and an SE of 0.0005.
  s[, `:=`(
    undefined = 0L,
    truth = 0.2,
    limit = 0.2,
    estimate = 0.2001,
    bias = 0.0001,
    sd = 0.0005 * sqrt(replicates),
    bias_limit = 0.0001,
    sd_limit = 0.0005 * sqrt(replicates),
    paired = NA_real_,
    paired_sd = NA_real_,
    covered = 0L,
    no_interval = replicates,
    boot_se = NA_real_,
    no_boot_se = replicates,
    no_reason = 0L
  )]
  s[
    run == "C" & what == "risk" & weeks == 60,
    `:=`(limit = 0.2021, estimate = 0.2022, bias = 0.0022)
  ]
  s[analysis %in% c("none", "entry"), bias := 0.02]
  s[
    run %in% .ce$CCW_COVERAGE & what == "RD",
    `:=`(
      covered = as.integer(0.95 * replicates),
      no_interval = 0L,
      boot_se = sd,
      no_boot_se = 0L
    )
  ]
  s[
    run %in% c("F", "H") & analysis == "engine",
    `:=`(paired = 0.0001, paired_sd = 0.0004 * sqrt(replicates))
  ]
  statuses <- s[
    run != "H" & what != "risk",
    c(.ce$CCW_KEY, "replicates"),
    with = FALSE
  ]
  data.table::setnames(statuses, "replicates", "N")
  statuses[, status := "ok"]
  weights <- unique(s[
    run != "H" & what == "risk",
    list(run, analysis, arm)
  ])
  weights[, `:=`(
    women = 300,
    effective = 200,
    effective_trunc = 210,
    largest_median = 7,
    largest = 20,
    largest_trunc = 5
  )]
  truth <- .ce$ccw_forced_plan(plan)[,
    list(drawn = sum(size)),
    by = list(cell, arm, week0)
  ]
  truth <- truth[,
    list(weeks = .ce$ccw_weeks(cell)),
    by = list(cell, arm, week0, drawn)
  ]
  truth[, `:=`(exact = 0.2, forced = 0.2001, se = 0.0002)]
  list(
    tiny = FALSE,
    md5 = list(
      blocks = .ce_md5,
      start = c(document = "3"),
      report = c(document = "3")
    ),
    started = "2026-12-31 10:00:00",
    created = "2027-01-01 10:00:00",
    versions = c(R = "4.6.2", mgcv = "1.9.4", gfoRmula = "1.1.1"),
    session = "R version 4.6.2",
    runs = runs,
    summary = s,
    truth = truth,
    late_risks = data.table::CJ(
      run = c("C", "C_late"),
      arm = c("never", "12", "36"),
      week0 = seq(0, 20, 4)
    )[, `:=`(week_40 = 0.2, week_60 = 0.3)],
    weights = weights,
    statuses = statuses
  )
}

.ce_misses <- function(change) {
  .ce$ccw_evidence_misses(change(.ce_passing()), .ce_md5)
}

test_that("evidence that meets every criterion passes", {
  expect_identical(.ce_misses(identity), character())
})

# Set a column of one combination of the summary.
.ce_set <- function(
  column,
  value,
  run,
  what,
  arm,
  reference,
  weeks,
  kind = "untruncated",
  analysis = "engine"
) {
  at <- list(run, analysis, kind, what, arm, reference, weeks)
  function(e) {
    rows <- Reduce(`&`, Map(`==`, as.list(e$summary)[.ce$CCW_KEY], at))
    expect_identical(sum(rows), 1L)
    data.table::set(e$summary, which(rows), column, value)
    e
  }
}

test_that("one fault for each criterion is found, and nothing else", {
  fault <- function(text, ...) {
    got <- .ce_misses(.ce_set(...))
    expect_length(got, 1L)
    expect_match(got, text, fixed = TRUE)
  }
  cut <- "truncated"
  # 0.0021 with an SE of 0.00065 is 3.2 SE, so only rule 1 fails.
  got <- .ce_misses(function(e) {
    e <- .ce_set("sd", 0.00065 * sqrt(1000), "S", "RD", "52", "26", 60)(e)
    .ce_set("bias", 0.0021, "S", "RD", "52", "26", 60)(e)
  })
  expect_identical(
    got,
    "Rule 1: S engine untruncated RD 52 vs 26 week 60: 21.00"
  )
  fault("Rule 2: G", "bias", -0.0019, "G", "risk", "never", "", 156)
  fault("Rule 3: D", "bias", 0.0051, "D", "RD", "36", "12", 30, cut)
  fault("Rule 4: C", "bias", 0.051, "C", "log RR", "36", "never", 60, cut)
  fault("Rule 4: A", "undefined", 97L, "A", "log RR", "12", "never", 30)
  fault("Rule 5: B", "sd", 0.00071 * sqrt(1300), "B", "RD", "36", "5", 60)
  fault("Rule 6: E_c", "covered", 919L, "E_coverage", "RD", "36", "never", 30)
  fault(
    "Rule 7: A_c",
    "covered",
    899L,
    "A_coverage",
    "RD",
    "12",
    "never",
    60,
    cut
  )
  fault(
    "Rule 8: C_c",
    "boot_se",
    0.014,
    "C_coverage",
    "RD",
    "36",
    "12",
    60,
    cut
  )
  fault("Rule 8: G", "no_boot_se", 1L, "G", "RD", "260", "52", 312)
  for (control in c("none", "entry")) {
    fault(
      paste("Rule 9: A", control),
      "bias",
      -0.00174,
      "A",
      "RD",
      "36",
      "never",
      30,
      analysis = control
    )
  }
  fault("Rule 10: H", "paired", -0.0015, "H", "RD", "12", "never", 24)
  fault("Rule E: E", "no_reason", 1L, "E", "log RR", "36", "12", 30)
  fault("Undefined: C", "undefined", 1L, "C", "RD", "12", "never", 30)
})

test_that("only the arm risks of C at week 60 are compared with the limit", {
  # The passing evidence is 22 per 10,000 from the truth there.
  fault <- function(text, ...) {
    expect_match(.ce_misses(.ce_set(...)), text, all = FALSE)
  }
  fault("Rule 1: C .* risk 36", "bias_limit", 0.0021, "C", "risk", "36", "", 60)
  fault(
    "Rule 3: C",
    "bias_limit",
    0.0051,
    "C",
    "risk",
    "12",
    "",
    60,
    "truncated"
  )
  fault("Rule 2: C", "bias_limit", 0.0019, "C", "risk", "never", "", 60)
  fault("Rule 2: C", "bias", 0.0019, "C", "risk", "never", "", 30)
  fault("Rule 2: C", "bias", 0.0019, "C", "RD", "36", "12", 60)
  same <- .ce_misses(.ce_set("bias_limit", 0.01, "C", "RD", "36", "12", 60))
  expect_identical(same, character())
})

test_that("F and C_late, and the controls in the short arm, have no gate", {
  got <- .ce_misses(function(e) {
    e$summary[run %in% c("F", "C_late"), `:=`(bias = 0.05, sd = 1)]
    e$summary[analysis == "none" & arm == "12", bias := 0]
    e
  })
  expect_identical(got, character())
})

test_that("a number that is missing is a miss, also a count", {
  for (column in c(
    "replicates",
    "undefined",
    "truth",
    "estimate",
    "bias",
    "sd",
    "limit",
    "bias_limit",
    "sd_limit",
    "no_reason"
  )) {
    got <- .ce_misses(.ce_set(column, NA, "F", "risk", "36", "", 60))
    text <- paste("Number: F engine untruncated risk 36  60 has no number in")
    expect_true(paste(text, column) %in% got, label = column)
  }
  for (column in c("covered", "no_interval", "boot_se", "no_boot_se")) {
    got <- .ce_misses(.ce_set(column, NA, "G", "RD", "52", "never", 156))
    expect_true(any(grepl(paste("Number: G .* in", column), got)))
  }
  for (run in c("F", "H")) {
    weeks <- .ce$ccw_weeks(run)[1]
    got <- .ce_misses(.ce_set("paired", NA, run, "RD", "12", "never", weeks))
    expect_true(any(grepl(paste("Number:", run, ".* in paired"), got)))
  }
  got <- .ce_misses(function(e) {
    e$summary[, bias := NULL]
    e
  })
  expect_true(any(grepl("Number: A .* in bias", got)))
})

test_that("a permitted undefined log RR needs no number that cannot exist", {
  undefined <- function(run, n_defined, columns) {
    .ce_misses(function(e) {
      rows <- which(
        e$summary$run == run &
          e$summary$what == "log RR" &
          e$summary$arm == "36" &
          e$summary$reference == "never" &
          e$summary$weeks == 30 &
          e$summary$analysis == "engine" &
          e$summary$kind == "untruncated"
      )
      expect_length(rows, 1L)
      n <- e$summary$replicates[rows]
      data.table::set(e$summary, rows, "undefined", n - n_defined)
      data.table::set(e$summary, rows, columns, NaN)
      e
    })
  }
  mean <- c("estimate", "bias", "bias_limit")
  sd <- c("sd", "sd_limit")
  # E and the reported cell F have no limit for the share of undefined values.
  for (run in c("E", "F")) {
    expect_identical(undefined(run, 0L, c(mean, sd)), character())
    expect_identical(undefined(run, 1L, sd), character())
    expect_match(undefined(run, 1L, "bias"), "in bias")
    expect_match(undefined(run, 2L, "sd"), "in sd")
  }
  # In A to D, rule 4 still limits the share to 5%.
  expect_match(undefined("A", 0L, c(mean, sd)), "Rule 4: A", all = TRUE)
  # A risk always needs its numbers.
  got <- .ce_misses(function(e) {
    e <- .ce_set("undefined", 700L, "E", "risk", "36", "", 30)(e)
    .ce_set("bias", NaN, "E", "risk", "36", "", 30)(e)
  })
  expect_match(got, "Number: E .* in bias", all = FALSE)
})

test_that("missing, repeated and unexpected combinations are a miss", {
  expect_match(
    .ce_misses(function(e) {
      gone <- e$summary[,
        run == "F" & what == "risk" & weeks == 60 & arm == "12"
      ]
      e$summary <- e$summary[!gone]
      e
    }),
    "Combination: F (engine|known) (un)?truncated risk 12  60 is missing"
  )
  expect_match(
    .ce_misses(function(e) {
      e$summary <- rbind(e$summary, e$summary[7])
      e
    }),
    "Combination: .* occurs twice"
  )
  got <- .ce_misses(function(e) {
    more <- data.table::copy(e$summary[7])[, weeks := 31]
    e$summary <- rbind(e$summary, more)
    e
  })
  expect_match(got[1], "31 is not expected")
})

test_that("every run has all its replicates, in one series of seeds", {
  run <- function(name, column, value) {
    .ce_misses(function(e) {
      data.table::set(e$runs, which(e$runs$run == name), column, value)
      e
    })
  }
  expect_match(run("F", "errors", 1L), "Run F: errors 1")
  expect_match(run("S", "distinct", 999L), "Run S: distinct seeds 999")
  expect_match(run("G", "first", 1L), "Run G: first seed 1", all = FALSE)
  # A block from the middle that a later block replaced.
  expect_identical(run("G", "last", 800610L), "Run G: last seed 800610")
  expect_match(run("G", "replicates", NA), "Run G: replicates NA", all = FALSE)
  # More replicates, in steps of 100, only where the plan extends.
  longer <- function(name, n) {
    .ce_misses(function(e) {
      e$runs[
        run == name,
        `:=`(replicates = n, distinct = n, last = first + n - 1L)
      ]
      e$summary[run == name, replicates := n]
      e$summary[run == name & what == "RD", covered := n]
      e$statuses[run == name, N := n]
      e
    })
  }
  expect_identical(longer("G", 700L), character())
  expect_match(longer("G", 650L), "Run G: replicates 650")
  expect_match(longer("G", 1300L), "Run G: replicates 1300")
  expect_match(longer("G", 500L), "Run G: replicates 500")
  expect_match(longer("F", 3600L), "Run F: replicates 3600")
  got <- .ce_misses(function(e) {
    e$runs <- rbind(e$runs[run != "H"], e$runs[1])
    e
  })
  expect_true(all(c("Run: H is missing", "Run: A occurs twice") %in% got))
  got <- .ce_misses(function(e) {
    e$summary[run == "D", replicates := 1199L]
    e$statuses[run == "D", N := 1199L]
    e
  })
  expect_match(got, "Replicates: D .* has 1199")
})

test_that("every named field of the reports is required", {
  for (field in c(
    "replicates",
    "distinct",
    "first",
    "last",
    "errors",
    "messages"
  )) {
    got <- .ce_misses(function(e) {
      e$runs[, (field) := NULL]
      e
    })
    expect_true(paste("Run: the field", field, "is missing") %in% got)
  }
  for (field in c("distinct", "last", "errors")) {
    got <- .ce_misses(function(e) {
      e$runs[run == "B", (field) := NA]
      e
    })
    expect_match(got, "Run B: .* NA", all = FALSE)
  }
  for (label in list(NULL, NA_character_, "")) {
    got <- .ce_misses(function(e) {
      if (is.null(label)) {
        e$statuses[, status := NULL]
      } else {
        e$statuses[5, status := label]
      }
      e
    })
    expect_identical(got, "Statuses: a label is missing")
  }
  for (name in c("R", "mgcv", "gfoRmula")) {
    got <- .ce_misses(function(e) {
      e$versions <- e$versions[names(e$versions) != name]
      e
    })
    expect_identical(
      got,
      "Report: the version of R, mgcv or gfoRmula is missing"
    )
  }
})

test_that("the evidence has the md5 values that the summary took at its start", {
  local_md5 <- list(blocks = .ce_md5, report = c(document = "3", script = "5"))
  start <- list(report = c(document = "3", script = "4"), time = "10:00")
  e <- .ce$ccw_assemble(FALSE, local_md5, start, c(R = "4.6.2"), NULL, list())
  expect_identical(e$md5$report, local_md5$report)
  expect_identical(e$md5$start, start$report)
  expect_identical(
    .ce$ccw_changes(e, c(document = "3", script = "6")),
    c(
      "Changed since the start of the runs: script",
      "Changed since the summary was made: script"
    )
  )
})

test_that("a report that is missing or not complete is a miss", {
  for (name in c(
    "runs",
    "summary",
    "truth",
    "late_risks",
    "weights",
    "statuses",
    "versions",
    "session",
    "created"
  )) {
    got <- .ce_misses(function(e) {
      e[[name]] <- NULL
      e
    })
    expect_gt(length(got), 0L)
    expect_match(got, "missing", all = FALSE)
  }
  one <- function(change, text) expect_match(.ce_misses(change), text)
  one(
    function(e) {
      e$weights <- e$weights[!(run == "F" & analysis == "known" & arm == "36")]
      e
    },
    "Weights: F known 36 is missing"
  )
  one(
    function(e) {
      e$weights[run == "F" & analysis == "known" & arm == "36", largest := NA]
      e
    },
    "Weights: F known 36 has no number in largest"
  )
  one(
    function(e) {
      e$late_risks <- e$late_risks[!(run == "C" & arm == "12" & week0 == 20)]
      e
    },
    "Late risks: C 12 20 is missing"
  )
  one(
    function(e) {
      e$statuses[3, N := N - 1L]
      e
    },
    "Statuses: .* count"
  )
})

test_that("the truth check has the planned histories in every period", {
  truth <- function(cell, arm, week0, column, value) {
    at <- list(cell, arm, week0)
    .ce_misses(function(e) {
      rows <- e$truth$cell == at[[1]] &
        e$truth$arm == at[[2]] &
        e$truth$week0 == at[[3]]
      data.table::set(e$truth, which(rows), column, value)
      e
    })
  }
  # The z score comes from the stored risks.
  expect_match(
    truth("C", "36", 20, "forced", 0.1991),
    "Rule 11: C 36 20 .*-4.50 SE"
  )
  expect_match(
    truth("G", "260", 0, "drawn", 2e5),
    "Rule 11: G 260 0 .*: 200000 hist"
  )
  # The right total does not help when a period has too few or too many.
  expect_match(truth("C", "never", 4, "drawn", 3e5), "Rule 11: C never 4")
  expect_match(truth("C", "never", 8, "drawn", 5e5), "Rule 11: C never 8")
  expect_match(
    truth("H", "12", 0, "se", -0.0002),
    "Rule 11: H 12 0 .* the SE is not above 0"
  )
  expect_match(
    truth("H", "12", 0, "se", NA),
    "Truth: H 12 0 .* in se",
    all = FALSE
  )
  expect_match(
    .ce_misses(function(e) {
      e$truth <- e$truth[!(cell == "C_late" & week0 == 8)]
      e
    }),
    "Truth: C_late .* 8 .* is missing"
  )
})

test_that("changed block code is a miss, and a changed report is listed", {
  other <- function(name, value) {
    function(e) {
      e$md5[[name]] <- value
      e
    }
  }
  expect_identical(
    .ce_misses(other("blocks", c(a = "1", b = "3"))),
    "Code: the md5 of b differs"
  )
  expect_identical(
    .ce_misses(other("blocks", c(a = "1"))),
    "Code: the md5 of b differs"
  )
  e <- .ce_passing()
  expect_null(.ce$ccw_changes(e, c(document = "3")))
  expect_identical(
    .ce$ccw_changes(e, c(document = "4")),
    c(
      "Changed since the start of the runs: document",
      "Changed since the summary was made: document"
    )
  )
  md5 <- .ce$ccw_md5(.ce_root)
  expect_true(all(
    c(
      "R/tte_ccw_weights.R",
      "R/tte_risk_curve.R",
      "dev/ccw_evidence_blocks.R"
    ) %in%
      names(md5$blocks)
  ))
  expect_setequal(names(md5$report), .ce$CCW_REPORT_FILES)
  expect_false(anyNA(unlist(md5)))
})

test_that("a block that another block replaced is refused", {
  folder <- withr::local_tempdir()
  keep <- function(name, seeds, code = c(a = "1"), value = seeds) {
    .ce$ccw_keep(folder, name, seeds, code, function() value)
  }
  expect_identical(keep("B_00001", 1:10), 1:10)
  expect_identical(keep("B_00011", 11:20), 11:20)
  # A summary makes no block.
  expect_error(
    .ce$ccw_keep(folder, "B_00021", 21:30, c(a = "1"), NULL),
    "Block B_00021 is missing"
  )
  expect_false(file.exists(file.path(folder, "B_00021.rds")))
  # A second call reads the file.
  expect_identical(keep("B_00001", 1:10, value = "new"), 1:10)
  expect_error(keep("B_00001", 1:10, code = c(a = "2")), "Other code made")
  file.copy(
    file.path(folder, "B_00011.rds"),
    file.path(folder, "B_00001.rds"),
    overwrite = TRUE
  )
  expect_error(keep("B_00001", 1:10), "holds block B_00011, and not B_00001")
  # The names of the forced histories have the cell, arm, period and block.
  jobs <- .ce$ccw_forced_plan(.ce$ccw_plan())
  names <- vapply(
    seq_len(nrow(jobs)),
    function(i) .ce$ccw_forced_name(jobs[i]),
    ""
  )
  expect_identical(anyDuplicated(names), 0L)
  expect_identical(anyDuplicated(jobs$seed), 0L)
})

test_that("forced histories are counted once for each block", {
  jobs <- .ce$ccw_forced_plan(.ce$ccw_plan(tiny = TRUE))
  jobs <- jobs[cell == "C" & arm == "12" & week0 %in% c(4, 20) & block <= 12]
  jobs[, size := c(400L, 500L, 600L, 700L)]
  blocks <- lapply(seq_len(nrow(jobs)), function(i) {
    job <- jobs[i]
    .ce$ccw_forced_block(job$cell, job$arm, job$week0, job$size, job$seed)
  })
  got <- .ce$ccw_truth_table(jobs, blocks)
  # Another way: the same histories again, woman by woman.
  women <- data.table::rbindlist(lapply(seq_len(nrow(jobs)), function(i) {
    set.seed(jobs$seed[i])
    x <- data.table::data.table(
      X = stats::rbinom(jobs$size[i], 1, 0.5),
      Z = stats::rbinom(jobs$size[i], 1, 0.35)
    )
    h <- ccw_histories(ccw_scenario("C"), jobs$size[i], 12L, x, jobs$week0[i])
    x[, `:=`(week0 = jobs$week0[i], reached = h$reached, week = h$week)]
  }))
  for (period in c(4, 20)) {
    own <- women[week0 == period]
    row <- got[week0 == period & weeks == 60]
    expect_equal(row$drawn, nrow(own))
    expect_equal(row$forced, own[reached == TRUE, mean(week < 60)])
    stays <- own[reached == TRUE]
    exact <- mapply(
      function(X, Z) ccw_exact_risk(ccw_scenario("C"), 12L, X, Z, period)[60],
      stays$X[1:50],
      stays$Z[1:50]
    )
    each <- unique(data.table::data.table(stays[1:50, list(X, Z)], exact))
    expect_equal(row$exact, each[stays, on = c("X", "Z"), mean(exact)])
  }
})

test_that("the script stops on the stored faulty example", {
  example <- normalizePath(test_path("fixtures", "ccw-evidence-faulty.rds"))
  out <- suppressWarnings(withr::with_dir(
    normalizePath(.ce_root),
    system2(
      file.path(R.home("bin"), "Rscript"),
      c("dev/check_ccw_evidence.R", shQuote(example)),
      stdout = TRUE,
      stderr = TRUE
    )
  ))
  expect_identical(attr(out, "status"), 1L)
  for (text in c(
    "Combination: B engine .* is missing",
    "Rule 3: A engine truncated RD 36 vs never",
    "Rule 6: E_coverage",
    "Run F: errors 1",
    "Late risks: the table is missing",
    "Number: S .* has no number in undefined",
    "md5 of R/tte_ccw_weights.R differs"
  )) {
    expect_true(any(grepl(text, out)), label = text)
  }
})

test_that("the stored evidence has exactly the accepted misses", {
  evidence <- readRDS(
    file.path(.ce_root, "vignettes", "tte-ccw-evidence.rds")
  )
  md5 <- .ce$ccw_md5(.ce_root)$blocks
  gate <- function(change = identity) {
    # A change MUST NOT reach the next call by reference.
    e <- evidence
    e$summary <- data.table::copy(evidence$summary)
    .ce$ccw_gate(.ce$ccw_evidence_misses(change(e), md5))
  }
  expect_identical(nrow(.ce$CCW_ACCEPTED), 18L)
  expect_identical(gate(), list(new = character(), gone = character()))

  # One more miss, of a rule and then of the code.
  more <- gate(.ce_set("bias", 0.0051, "D", "RD", "36", "12", 30, "truncated"))
  expect_match(more$new, "^Rule 3: D engine truncated RD 36 vs 12 week 30")
  expect_length(more$new, 1L)
  expect_identical(more$gone, character())
  code <- gate(function(e) {
    e$md5$blocks[["R/tte_ccw_risks.R"]] <- "another"
    e
  })
  expect_identical(code$new, "Code: the md5 of R/tte_ccw_risks.R differs")

  # The same contrast at another week is a new miss.
  at <- list("C_coverage", "RD", "36", "never")
  week <- gate(do.call(.ce_set, c("covered", 900L, at, 30)))
  expect_match(week$new, "^Rule 6: C_coverage .* week 30: 90.0%$")

  # One miss less.
  less <- gate(do.call(.ce_set, c("covered", 950L, at, 60)))
  expect_identical(less$new, character())
  expect_identical(
    less$gone,
    "Rule 6: C_coverage engine untruncated RD 36 vs never week 60"
  )
})

test_that("the script passes on the stored evidence, and stops at a change", {
  run <- function(path) {
    out <- suppressWarnings(withr::with_dir(
      normalizePath(.ce_root),
      system2(
        file.path(R.home("bin"), "Rscript"),
        c("dev/check_ccw_evidence.R", shQuote(path)),
        stdout = TRUE,
        stderr = TRUE
      )
    ))
    list(status = attr(out, "status") %||% 0L, text = out)
  }
  path <- file.path(
    normalizePath(.ce_root),
    "vignettes",
    "tte-ccw-evidence.rds"
  )
  passes <- run(path)
  expect_identical(passes$status, 0L)
  expect_identical(sum(startsWith(passes$text, "Accepted. Rule ")), 18L)

  changed <- function(change) {
    e <- readRDS(path)
    e$summary <- data.table::copy(e$summary)
    other <- withr::local_tempfile(fileext = ".rds")
    saveRDS(change(e), other)
    run(other)
  }
  at <- list("C_coverage", "RD", "36", "never")
  more <- changed(do.call(.ce_set, c("covered", 900L, at, 30)))
  expect_identical(more$status, 1L)
  expect_match(more$text, "^NEW. Rule 6: C_coverage", all = FALSE)
  less <- changed(do.call(.ce_set, c("covered", 950L, at, 60)))
  expect_identical(less$status, 1L)
  expect_match(less$text, "^GONE. Rule 6: C_coverage", all = FALSE)
})

test_that("an accepted ratio of rule 8 does not cover another miss of rule 8", {
  known <- sprintf(
    "Rule 8: E_coverage engine truncated RD 36 vs 12 week 60: %s",
    c("ratio 0.804", "ratio 1.203", "no bootstrap SE in 3")
  )
  accepted <- .ce$CCW_ACCEPTED[
    rule == 8L & reference == "12" & weeks == 60L & kind == "truncated"
  ]
  gate <- function(x) .ce$ccw_gate(x, accepted)
  expect_identical(lengths(gate(known[1L])), c(new = 0L, gone = 0L))
  for (i in 2:3) {
    expect_identical(gate(known[i])$new, known[i])
    expect_length(gate(known[i])$gone, 1L)
    expect_identical(gate(known[c(1L, i)])$new, known[i])
  }
})
