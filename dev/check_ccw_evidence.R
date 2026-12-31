# Apply the criteria of dev/ccw_evidence.md to the evidence.
#
#   Rscript dev/check_ccw_evidence.R [<evidence.rds>] [--tiny]
#   Rscript dev/check_ccw_evidence.R --md5
#
# Exit 0 when the misses are exactly those of CCW_ACCEPTED. The script prints every
# miss. It stops with an error at a new miss, and at an accepted miss that is gone.
# `--tiny` reads the evidence of a tiny run, which misses the
# statistical rules by design. `--md5` prints the md5 values.

suppressMessages(library(data.table))
# The plan. A test sources this file from another folder.
if (!exists("CCW_RUNS")) {
  source("dev/ccw_evidence_blocks.R")
}

# The gates. F and C_late are reported only.
CCW_BIAS <- c("A", "B", "C", "D", "E", "S", "G")
CCW_LOG_RR <- c("A", "B", "C", "D")
CCW_COVERAGE <- c("A_coverage", "C_coverage", "E_coverage", "G")
CCW_EXTENSION <- 100L

# What the evidence MUST hold ----

CCW_KEY <- c("run", "analysis", "kind", "what", "arm", "reference", "weeks")

# Every combination in the summary of a run.
ccw_expected <- function(plan, run_name) {
  cell <- plan$runs[run == run_name]$cell
  arms <- c("never", CCW_MINIMA[[cell]])
  pairs <- t(utils::combn(arms, 2))
  one <- rbind(
    CJ(what = "risk", arm = arms, reference = "", weeks = ccw_weeks(cell)),
    rbindlist(lapply(seq_len(nrow(pairs)), function(i) {
      CJ(
        what = c("RD", if (cell != "H") "log RR"),
        arm = pairs[i, 2],
        reference = pairs[i, 1],
        weeks = ccw_weeks(cell)
      )
    }))
  )
  out <- rbindlist(lapply(ccw_analyses(plan, run_name, 1L), function(analysis) {
    kinds <- if (analysis == "gformula") "untruncated" else CCW_KINDS
    rbindlist(lapply(kinds, function(kind) {
      copy(one)[, `:=`(run = run_name, analysis = analysis, kind = kind)]
    }))
  }))
  setcolorder(out, CCW_KEY)[]
}

# The combinations of `want` that `got` lacks, those it has beside them, and those
# it has twice, as text.
ccw_compare <- function(got, want, key, what) {
  if (is.null(got) || !all(key %in% names(got))) {
    return(paste0(what, ": the table is missing"))
  }
  text <- function(x, problem) {
    if (nrow(x) == 0L) {
      return(character())
    }
    paste0(what, ": ", do.call(paste, x[, key, with = FALSE]), " ", problem)
  }
  c(
    text(want[!got, on = key], "is missing"),
    text(got[!want, on = key], "is not expected"),
    text(unique(got[duplicated(got, by = key)], by = key), "occurs twice")
  )
}

# The rows of `x` in which a column of `columns` is absent or not finite.
ccw_not_finite <- function(x, columns, key, what) {
  unlist(lapply(columns, function(column) {
    value <- x[[column]]
    bad <- if (is.null(value)) seq_len(nrow(x)) else which(!is.finite(value))
    if (length(bad) == 0L) {
      return(character())
    }
    rows <- do.call(paste, x[bad, key, with = FALSE])
    paste0(what, ": ", rows, " has no number in ", column)
  }))
}

# Rule 11. The z scores are calculated here, from the stored risks.
ccw_truth_misses <- function(truth, plan) {
  key <- c("cell", "arm", "week0", "weeks")
  want <- ccw_forced_plan(plan)[,
    list(size = sum(size)),
    by = list(cell, arm, week0)
  ]
  want <- want[,
    list(weeks = ccw_weeks(cell)),
    by = list(cell, arm, week0, size)
  ]
  misses <- ccw_compare(truth, want, key, "Truth")
  if (length(misses) > 0L) {
    return(misses)
  }
  columns <- c("drawn", "exact", "forced", "se")
  misses <- ccw_not_finite(truth, columns, key, "Truth")
  x <- want[truth, on = key]
  text <- do.call(paste, x[, key, with = FALSE])
  bad <- which(!(x$drawn == x$size) %in% TRUE)
  if (length(bad) > 0L) {
    misses <- c(
      misses,
      sprintf("Rule 11: %s: %.0f histories", text[bad], x$drawn[bad])
    )
  }
  z <- (x$forced - x$exact) / x$se
  bad <- which(!(abs(z) <= 4) %in% TRUE)
  if (length(bad) > 0L) {
    misses <- c(misses, sprintf("Rule 11: %s: %.2f SE", text[bad], z[bad]))
  }
  bad <- which(!(x$se > 0) %in% TRUE)
  if (length(bad) > 0L) {
    misses <- c(
      misses,
      sprintf("Rule 11: %s: the SE is not above 0", text[bad])
    )
  }
  misses
}

# The records of the runs: every replicate, in one series of seeds, no error.
ccw_run_misses <- function(runs, plan) {
  misses <- ccw_compare(runs, plan$runs[, list(run)], "run", "Run")
  fields <- c("replicates", "distinct", "first", "last", "errors", "messages")
  absent <- setdiff(fields, names(runs))
  if (length(absent) > 0L) {
    return(c(misses, paste0("Run: the field ", absent, " is missing")))
  }
  for (r in intersect(plan$runs$run, runs$run)) {
    row <- plan$runs[run == r]
    got <- runs[run == r][1]
    limit <- row$planned * (if (row$extend) 2L else 1L)
    n <- got$replicates
    ok <- c(
      replicates = n >= row$planned &&
        n <= limit &&
        (n - row$planned) %% CCW_EXTENSION == 0,
      "distinct seeds" = got$distinct == n,
      "first seed" = got$first == row$seed,
      "last seed" = got$last == got$first + n - 1L,
      errors = got$errors == 0L
    )
    value <- c(n, got$distinct, got$first, got$last, got$errors)
    bad <- which(!(ok %in% TRUE))
    if (length(bad) > 0L) {
      note <- ifelse(names(ok)[bad] == "errors", paste(":", got$messages), "")
      misses <- c(
        misses,
        paste0("Run ", r, ": ", names(ok)[bad], " ", value[bad], note)
      )
    }
  }
  misses
}

# The reports that have no gate MUST exist, in full.
ccw_report_misses <- function(evidence, plan) {
  runs <- plan$runs[run != "H"]
  arms <- rbindlist(lapply(runs$run, function(r) {
    CJ(
      run = r,
      analysis = ccw_analyses(plan, r, 1L),
      arm = c("never", CCW_MINIMA[[runs[run == r]$cell]])
    )
  }))
  key <- names(arms)
  weights <- evidence$weights
  misses <- ccw_compare(weights, arms, key, "Weights")
  if (length(misses) == 0L) {
    columns <- c(
      "women",
      "effective",
      "effective_trunc",
      "largest_median",
      "largest",
      "largest_trunc"
    )
    misses <- ccw_not_finite(weights, columns, key, "Weights")
  }
  want <- CJ(
    run = c("C", "C_late"),
    arm = c("never", CCW_MINIMA$C),
    week0 = seq(0, 20, 4)
  )
  late <- ccw_compare(evidence$late_risks, want, names(want), "Late risks")
  if (length(late) == 0L) {
    columns <- c("week_40", "week_60")
    late <- ccw_not_finite(
      evidence$late_risks,
      columns,
      names(want),
      "Late risks"
    )
  }
  # The statuses of a combination count each of its replicates once.
  statuses <- evidence$statuses
  want <- evidence$summary[
    run != "H" & what != "risk",
    c(CCW_KEY, "replicates"),
    with = FALSE
  ]
  counted <- if (!is.null(statuses)) {
    statuses[, list(N = sum(N)), by = CCW_KEY]
  }
  status <- ccw_compare(counted, want, CCW_KEY, "Statuses")
  if (length(status) == 0L) {
    x <- counted[want, on = CCW_KEY]
    bad <- which(!(x$N == x$replicates) %in% TRUE)
    if (length(bad) > 0L) {
      text <- do.call(paste, x[bad, CCW_KEY, with = FALSE])
      status <- paste0("Statuses: ", text, " count ", x$N[bad])
    }
  }
  label <- statuses$status
  if (is.null(label) || !all(nzchar(label) & !is.na(label))) {
    status <- c(status, "Statuses: a label is missing")
  }
  known <- evidence$versions[c("R", "mgcv", "gfoRmula")]
  if (length(known) != 3L || !all(nzchar(known) & !is.na(known))) {
    status <- c(status, "Report: the version of R, mgcv or gfoRmula is missing")
  }
  text <- c("versions", "session", "created")
  absent <- text[vapply(
    text,
    function(n) {
      length(evidence[[n]]) == 0L || anyNA(evidence[[n]])
    },
    TRUE
  )]
  if (length(absent) > 0L) {
    absent <- paste0("Report: ", absent, " is missing")
  }
  c(misses, late, status, absent)
}

# The numbers that each combination MUST have. An undefined risk or RD is a miss of
# its own. A log RR can be undefined: its mean needs one defined value, and its SD
# two. Rule 4 limits the share of undefined values.
ccw_number_misses <- function(s) {
  always <- c(
    "replicates",
    "undefined",
    "truth",
    "limit",
    "no_reason"
  )
  # An unknown count does not excuse a missing number.
  enough <- function(needed) {
    if (is.null(s$undefined) || is.null(s$replicates)) {
      return(s)
    }
    few <- s$what == "log RR" & s$replicates - s$undefined < needed
    s[!few %in% TRUE]
  }
  coverage <- s[run %in% CCW_COVERAGE & analysis == "engine" & what == "RD"]
  paired <- s[
    analysis == "engine" &
      ((run == "F" & what != "log RR") | run == "H") &
      (run == "F" | kind == "untruncated")
  ]
  c(
    ccw_not_finite(s, always, CCW_KEY, "Number"),
    ccw_not_finite(
      enough(1L),
      c("estimate", "bias", "bias_limit"),
      CCW_KEY,
      "Number"
    ),
    ccw_not_finite(enough(2L), c("sd", "sd_limit"), CCW_KEY, "Number"),
    ccw_not_finite(
      coverage,
      c("covered", "no_interval", "boot_se", "no_boot_se"),
      CCW_KEY,
      "Number"
    ),
    ccw_not_finite(paired, c("paired", "paired_sd"), CCW_KEY, "Number")
  )
}

# The criteria ----

# Rules 1 to 10. A comparison with a missing number is a miss: it MUST be TRUE.
ccw_rule_misses <- function(s) {
  misses <- character()
  per <- function(x) sprintf("%.2f", 1e4 * x)
  rule <- function(number, x, ok, value) {
    bad <- which(!(ok %in% TRUE))
    if (length(bad) > 0L) {
      name <- x[
        bad,
        paste(run, analysis, kind, what, arm, "vs", reference, "week", weeks)
      ]
      new <- paste0("Rule ", number, ": ", name, ": ", value[bad])
      misses <<- c(misses, new)
    }
  }
  s <- copy(s)
  # Follow-up in C ends at one calendar date. So its arm risks at week 60 are
  # compared with the exact limit, and not with the truth.
  s[, `:=`(gate_bias = bias, gate_sd = sd)]
  s[
    run == "C" & what == "risk" & weeks == 60,
    `:=`(gate_bias = bias_limit, gate_sd = sd_limit)
  ]
  s[, se := gate_sd / sqrt(replicates - undefined)]

  engine <- s[analysis == "engine"]
  main <- engine[run %in% CCW_BIAS & what != "log RR"]
  x <- main[kind == "untruncated"]
  rule(1, x, abs(x$gate_bias) <= 0.002, per(x$gate_bias))
  z <- x$gate_bias / x$se
  rule(2, x, abs(z) <= 3.5, sprintf("%.2f SE", z))
  x <- main[kind == "truncated"]
  rule(3, x, abs(x$gate_bias) <= 0.005, per(x$gate_bias))
  x <- engine[run %in% CCW_LOG_RR & what == "log RR" & reference == "never"]
  rule(4, x, abs(x$bias) <= 0.05, sprintf("%.4f", x$bias))
  share <- x$undefined / x$replicates
  rule(4, x, share <= 0.05, sprintf("undefined in %.1f%%", 100 * share))
  x <- main[kind == "untruncated" & what == "RD"]
  rule(5, x, x$se <= 0.0007, sprintf("SE %s", per(x$se)))
  covered <- engine[run %in% CCW_COVERAGE & what == "RD"]
  share <- covered$covered / covered$replicates
  text <- sprintf("%.1f%%", 100 * share)
  i <- covered$kind == "untruncated"
  rule(6, covered[i], share[i] >= 0.92, text[i])
  rule(7, covered[!i], share[!i] >= 0.90, text[!i])
  ratio <- covered$boot_se / covered$sd
  rule(8, covered, ratio >= 0.9 & ratio <= 1.1, sprintf("ratio %.3f", ratio))
  missing <- covered$no_boot_se
  rule(8, covered, missing == 0, sprintf("no bootstrap SE in %d", missing))
  # The controls MUST miss the longest arm against never.
  x <- s[
    run == "A" &
      analysis %in% c("none", "entry") &
      kind == "untruncated" &
      what == "RD" &
      arm == "36" &
      reference == "never"
  ]
  z <- x$bias / x$se
  rule(9, x, abs(z) > 3.5, sprintf("only %.2f SE", z))
  x <- engine[run == "H" & kind == "untruncated" & what == "RD"]
  se <- x$paired_sd / sqrt(x$replicates)
  ok <- abs(x$paired) <= 0.002 & abs(x$paired) <= 3.5 * se
  rule(10, x, ok, sprintf("%s (SE %s)", per(x$paired), per(se)))
  # In E, an undefined ratio needs a reason.
  x <- engine[run %in% c("E", "E_coverage") & what == "log RR"]
  rule("E", x, x$no_reason == 0, paste(x$no_reason, "without a status"))
  misses
}

# Every miss of the evidence, as text. An empty result means that it passes. `md5`
# has the present values of the files that make a block.
ccw_evidence_misses <- function(evidence, md5, plan = ccw_plan()) {
  misses <- character()
  for (f in union(names(md5), names(evidence$md5$blocks))) {
    if (!identical(unname(md5[f]), unname(evidence$md5$blocks[f]))) {
      misses <- c(misses, paste0("Code: the md5 of ", f, " differs"))
    }
  }
  misses <- c(
    misses,
    ccw_run_misses(evidence$runs, plan),
    ccw_truth_misses(evidence$truth, plan)
  )
  expected <- rbindlist(lapply(plan$runs$run, function(r) {
    ccw_expected(plan, r)
  }))
  s <- evidence$summary
  found <- ccw_compare(s, expected, CCW_KEY, "Combination")
  if (is.null(s)) {
    return(c(misses, found))
  }
  s <- unique(s, by = CCW_KEY)
  misses <- c(misses, found, ccw_report_misses(evidence, plan))
  misses <- c(misses, ccw_number_misses(s))
  # A column that is absent is a miss by now. The rules then read NA.
  numbers <- c(
    "replicates",
    "undefined",
    "bias",
    "sd",
    "bias_limit",
    "sd_limit",
    "paired",
    "paired_sd",
    "covered",
    "boot_se",
    "no_boot_se",
    "no_reason"
  )
  for (column in setdiff(numbers, names(s))) {
    set(s, j = column, value = NA_real_)
  }

  # Each combination counts every replicate of its analysis.
  planned <- evidence$runs$replicates[match(s$run, evidence$runs$run)]
  s[, total := if (is.null(planned)) NA_integer_ else planned]
  s[analysis == "entry", total := plan$entry]
  text <- do.call(paste, s[, CCW_KEY, with = FALSE])
  bad <- which(!(s$replicates == s$total) %in% TRUE)
  if (length(bad) > 0L) {
    misses <- c(
      misses,
      paste0("Replicates: ", text[bad], " has ", s$replicates[bad])
    )
  }
  bad <- which(s$what != "log RR" & !(s$undefined == 0L) %in% TRUE)
  if (length(bad) > 0L) {
    misses <- c(
      misses,
      paste0("Undefined: ", text[bad], ": ", s$undefined[bad])
    )
  }
  c(misses, ccw_rule_misses(s))
}

# The accepted misses ----

# "Accepted misses" in dev/ccw_evidence.md says who accepted them, when and why.
# All are for the RD of the arm of 36 weeks against `reference`.
CCW_ACCEPTED <- rbind(
  data.table(
    rule = c(6L, 8L),
    run = "C_coverage",
    reference = c("never", "12"),
    weeks = 60L,
    kind = "untruncated"
  ),
  CJ(
    rule = 6:8,
    run = "E_coverage",
    reference = c("never", "12"),
    weeks = c(30L, 60L),
    kind = c("untruncated", "truncated")
  )[!(rule == 6L & kind == "truncated") & !(rule == 7L & kind == "untruncated")]
)

# The misses that are not accepted, and the accepted ones that are gone. A miss of a
# rule ends with its value, which is not compared. Only for rule 8 it must be a ratio
# below 0.9, because the rule has other misses too.
ccw_gate <- function(misses, accepted = CCW_ACCEPTED) {
  want <- accepted[, sprintf(
    "Rule %d: %s engine %s RD 36 vs %s week %d",
    rule,
    run,
    kind,
    reference,
    weeks
  )]
  got <- sub("^(Rule [^:]+: [^:]+): .*$", "\\1", misses)
  other <- grepl("^Rule 8:", misses) & !grepl("ratio 0\\.[0-8]", misses)
  known <- got %in% want & !duplicated(got) & !other
  list(new = misses[!known], gone = setdiff(want, got[known]))
}

# The md5 values ----

# The files that make a block. A change of one of them voids the blocks.
CCW_BLOCK_FILES <- c(
  "R/tte_ccw_panel.R",
  "R/tte_ccw_weights.R",
  "R/tte_ccw_risks.R",
  "tests/testthat/helper-ccw_simulate.R",
  "dev/ccw_evidence_gformula.R",
  "dev/ccw_evidence_blocks.R"
)
# The criteria, the summary and the check.
CCW_REPORT_FILES <- c(
  "dev/ccw_evidence.md",
  "dev/generate_ccw_evidence.R",
  "dev/check_ccw_evidence.R"
)

# The md5 of the parsed code of each file, so that a comment or a line break does
# not change it. A text file has its plain md5. `blocks` includes the estimator
# files that the engine calls.
ccw_md5 <- function(root = ".") {
  rules <- new.env()
  sys.source(file.path(root, "tests/testthat/helper-portable.R"), rules)
  text <- parse(file.path(root, "tests/testthat/helper-tte_validation.R"))
  for (x in as.list(text)) {
    if (identical(as.character(x[[2]])[1], ".VAL_ESTIMATOR_FILES")) {
      eval(x, rules)
    }
  }
  control <- c("keepNA", "keepInteger", "niceNames", "showAttributes")
  one <- function(f) {
    path <- file.path(root, f)
    if (!grepl("[.]R$", f)) {
      return(unname(tools::md5sum(path)))
    }
    parsed <- parse(path, keep.source = FALSE, encoding = "UTF-8")
    rules$md5_of_lines(unlist(lapply(parsed, deparse, control = control)))
  }
  list(
    blocks = vapply(c(CCW_BLOCK_FILES, rules$.VAL_ESTIMATOR_FILES), one, ""),
    report = vapply(CCW_REPORT_FILES, one, "")
  )
}

# The changes of the criteria, the summary or the check since the start. They are
# no miss, but the document MUST list them.
ccw_changes <- function(evidence, report) {
  now <- names(report)[!report %in% evidence$md5$start]
  saved <- names(report)[!report %in% evidence$md5$report]
  c(
    if (length(now)) paste("Changed since the start of the runs:", now),
    if (length(saved)) paste("Changed since the summary was made:", saved)
  )
}

# The script ----

if (sys.nframe() == 0L) {
  given <- commandArgs(TRUE)
  md5 <- ccw_md5()
  if ("--md5" %in% given) {
    now <- c(md5$blocks, md5$report)
    cat(sprintf("| `%s` | `%s` |\n", names(now), now), sep = "")
    quit("no")
  }
  tiny <- "--tiny" %in% given
  path <- c(setdiff(given, "--tiny"), "vignettes/tte-ccw-evidence.rds")[1]
  if (!file.exists(path)) {
    stop("There is no evidence file ", path, call. = FALSE)
  }
  evidence <- readRDS(path)
  if (!identical(evidence$tiny, tiny)) {
    stop(
      "This is ",
      if (!tiny) "not ",
      "the evidence of a full run",
      call. = FALSE
    )
  }
  misses <- ccw_evidence_misses(evidence, md5$blocks, ccw_plan(tiny))
  # A tiny run has no accepted miss.
  gate <- ccw_gate(misses, if (tiny) CCW_ACCEPTED[0L] else CCW_ACCEPTED)
  accepted <- setdiff(misses, gate$new)
  writeLines(c(
    ccw_changes(evidence, md5$report),
    if (length(accepted)) paste("Accepted.", accepted),
    if (length(gate$new)) paste("NEW.", gate$new),
    if (length(gate$gone)) paste("GONE.", gate$gone)
  ))
  if (length(gate$new) + length(gate$gone) > 0L) {
    stop(
      length(gate$new),
      " new misses, and ",
      length(gate$gone),
      " accepted misses are gone",
      call. = FALSE
    )
  }
  cat(
    "The evidence passes: its",
    length(accepted),
    "misses are exactly the accepted ones.\n"
  )
}
