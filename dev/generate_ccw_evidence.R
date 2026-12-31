# Make the evidence for clone-censor-weight. dev/ccw_evidence.md states the
# criteria, dev/ccw_evidence_blocks.R makes each block, and
# dev/check_ccw_evidence.R applies the criteria.
#
#   Rscript dev/generate_ccw_evidence.R --out=<folder> [--workers=10]
#     [--workers-G=6] [--library=<folder with gfoRmula>] [--tiny] [--summarise]
#
# Each block is one file in <folder>. A call that stops goes on at the missing
# blocks. The script prints no estimate. When all runs are complete it writes
# vignettes/tte-ccw-evidence.rds. `--tiny` goes through every step with 2
# replicates of each run and other seeds, and writes to <folder> only.
# `--summarise` makes the summary of finished blocks. It makes no block, and stops
# when one is missing.

# A block has the name and the seeds of its request, and the md5 values of the code
# that made it. Reading it checks all three. Without `make`, a missing file stops.
ccw_keep <- function(folder, name, seeds, code, make) {
  path <- file.path(folder, paste0(name, ".rds"))
  if (!file.exists(path)) {
    if (is.null(make)) {
      stop("Block ", name, " is missing", call. = FALSE)
    }
    block <- list(name = name, seeds = seeds, code = code, value = make())
    part <- paste0(path, ".part")
    saveRDS(block, part)
    file.rename(part, path)
  }
  block <- readRDS(path)
  if (!identical(block$code, code)) {
    stop("Other code made ", path, ". Use a new folder.", call. = FALSE)
  }
  if (!identical(block$name, name) || !identical(block$seeds, seeds)) {
    stop(path, " holds block ", block$name, ", and not ", name, call. = FALSE)
  }
  block$value
}

# Run jobs in parallel. A worker that dies leaves its file missing.
ccw_parallel <- function(jobs, workers, f) {
  out <- parallel::mclapply(jobs, f, mc.cores = workers, mc.preschedule = FALSE)
  failed <- vapply(
    out,
    function(x) is.null(x) || inherits(x, "try-error"),
    logical(1)
  )
  if (any(failed)) {
    print(unique(out[failed]))
    stop(sum(failed), " jobs failed. Call the script again.", call. = FALSE)
  }
  out
}

# The truth ----

ccw_forced_name <- function(job) {
  sprintf(
    "truth_%s_%s_period%02d_block%02d",
    job$cell,
    job$arm,
    job$week0 %/% 4L + 1L,
    job$block
  )
}

# The forced histories against the exact risks. `blocks` has one result of
# ccw_forced_block() for each row of `jobs`.
ccw_truth_table <- function(jobs, blocks) {
  own <- c("cell", "arm", "week0")
  drawn <- copy(jobs[, own, with = FALSE])
  drawn[, histories := vapply(blocks, function(x) as.numeric(x$drawn), 1)]
  drawn <- drawn[, list(drawn = sum(histories)), by = own]
  counts <- rbindlist(lapply(seq_along(blocks), function(i) {
    cbind(jobs[i, own, with = FALSE], blocks[[i]]$counts)
  }))
  counts <- counts[,
    list(reached = sum(reached), first = sum(first), last = sum(last)),
    by = c(own, "X", "Z")
  ]
  counts[, share := reached / sum(reached), by = own]
  exact <- function(cell, arm, X, Z, week0) {
    minimum <- if (arm == "never") 0L else as.integer(arm)
    risk <- if (cell == "H") {
      gf_exact(minimum)
    } else {
      ccw_exact_risk(ccw_scenario(cell), minimum, X, Z, week0)
    }
    risk[ccw_weeks(cell)]
  }
  risks <- counts[, mapply(exact, cell, arm, X, Z, week0)]
  out <- rbindlist(lapply(1:2, function(i) {
    x <- copy(counts)
    x[, risk := risks[i, ]]
    x[, p := (if (i == 1L) first else last) / reached]
    # Within X and Z, and then over them.
    x[,
      list(
        weeks = ccw_weeks(cell)[i],
        exact = sum(share * risk),
        forced = sum(share * p),
        se = sqrt(sum(share^2 * p * (1 - p) / reached))
      ),
      by = own
    ]
  }))
  out[drawn, on = own, drawn := i.drawn][]
}

# The summary ----

# One row for each combination of a run. F is compared with the known censoring
# probabilities, and H with gfoRmula, on the same data. `got` has the replicates
# without an error.
ccw_summarise <- function(run_name, got) {
  d <- rbindlist(lapply(got, `[[`, "result"), use.names = TRUE)
  key <- setdiff(CCW_KEY, c("run", "analysis"))
  other <- d[analysis %in% c("known", "gformula")]
  d[, compared := NA_real_]
  d[other, on = c(key, "seed"), compared := i.estimate]
  d[!is.finite(estimate), estimate := NA_real_]
  mean_of <- function(x) mean(x, na.rm = TRUE)
  sd_of <- function(x) sd(x, na.rm = TRUE)
  s <- d[,
    list(
      rows = .N,
      replicates = uniqueN(seed),
      undefined = sum(is.na(estimate)),
      truth = mean(truth),
      limit = mean(limit),
      estimate = mean_of(estimate),
      bias = mean_of(estimate - truth),
      sd = sd_of(estimate - truth),
      bias_limit = mean_of(estimate - limit),
      sd_limit = sd_of(estimate - limit),
      paired = mean(estimate - compared),
      paired_sd = sd(estimate - compared),
      covered = sum((lo <= truth & hi >= truth & is.finite(hi - lo)) %in% TRUE),
      no_interval = sum(!is.finite(hi - lo)),
      boot_se = mean(boot_se),
      no_boot_se = sum(is.na(boot_se)),
      no_reason = sum(is.na(estimate) & (status %in% c(NA, "ok")))
    ),
    by = c("analysis", key)
  ]
  if (any(s$rows != s$replicates)) {
    stop("Run ", run_name, " has a combination twice in one replicate")
  }
  s[, `:=`(run = run_name, rows = NULL)]
  setcolorder(s, CCW_KEY)[]
}

# The exact mean risks of C and C_late by enrollment period.
ccw_late_risks <- function(run_name, cell, got) {
  population <- rbindlist(lapply(got, `[[`, "population"))
  population <- population[, list(women = sum(n)), by = list(week0, X, Z)]
  sc <- ccw_scenario(cell)
  rbindlist(lapply(c("never", sc$min_weeks), function(arm) {
    minimum <- if (arm == "never") 0L else as.integer(arm)
    x <- copy(population)
    risk <- x[, mapply(
      function(X, Z, week0) ccw_exact_risk(sc, minimum, X, Z, week0)[c(40, 60)],
      X,
      Z,
      week0
    )]
    x[, `:=`(at_40 = risk[1, ], at_60 = risk[2, ])]
    x <- x[,
      list(
        week_40 = weighted.mean(at_40, women),
        week_60 = weighted.mean(at_60, women)
      ),
      keyby = week0
    ]
    x[, `:=`(run = run_name, arm = arm)][]
  }))
}

# The record, the summary and the reports of one run.
ccw_report <- function(run_name, cell, got) {
  seeds <- vapply(got, function(x) as.integer(x$seed), 1L)
  failed <- vapply(got, function(x) !is.null(x$error), TRUE)
  text <- vapply(got[failed], `[[`, "", "error")
  got <- got[!failed]
  d <- rbindlist(lapply(got, `[[`, "result"), use.names = TRUE)
  statuses <- d[!is.na(status), .N, by = c(setdiff(CCW_KEY, "run"), "status")]
  weights <- rbindlist(lapply(got, `[[`, "weights"))
  if (nrow(weights) > 0L) {
    weights <- weights[,
      list(
        run = run_name,
        women = mean(women),
        effective = mean(effective),
        effective_trunc = mean(effective_trunc),
        largest_median = median(largest),
        largest = max(largest),
        largest_trunc = max(largest_trunc)
      ),
      by = list(analysis, arm = as.character(arm))
    ]
  }
  list(
    runs = data.table(
      run = run_name,
      replicates = length(seeds),
      distinct = uniqueN(seeds),
      first = min(seeds),
      last = max(seeds),
      errors = sum(failed),
      messages = paste(unique(text), collapse = " | ")
    ),
    summary = ccw_summarise(run_name, got),
    statuses = statuses[, run := run_name],
    weights = weights,
    late_risks = if (run_name %in% c("C", "C_late")) {
      ccw_late_risks(run_name, cell, got)
    }
  )
}

# The evidence of all runs. `md5` has the values that this call took before it read
# any block. So a file that changes later does not appear as the one that was used.
ccw_assemble <- function(tiny, md5, start, versions, truth, reports) {
  together <- function(name) {
    rbindlist(lapply(reports, `[[`, name), use.names = TRUE)
  }
  list(
    tiny = tiny,
    md5 = list(
      blocks = md5$blocks,
      start = start$report,
      report = md5$report
    ),
    started = start$time,
    created = format(Sys.time()),
    versions = versions,
    session = utils::capture.output(utils::sessionInfo()),
    runs = together("runs"),
    summary = together("summary"),
    truth = truth,
    late_risks = together("late_risks"),
    weights = together("weights"),
    statuses = together("statuses")
  )
}

# The runs ----

ccw_main <- function(given) {
  arg <- function(name, default = NULL) {
    found <- grep(paste0("^--", name, "="), given, value = TRUE)
    if (length(found) == 0L) default else sub("^[^=]*=", "", found[1])
  }
  tiny <- "--tiny" %in% given
  # A block is made only in a call that is not a summary.
  summarise <- "--summarise" %in% given
  making <- function(make) if (summarise) NULL else make
  out <- arg("out")
  if (is.null(out)) {
    stop("Give --out=<folder>", call. = FALSE)
  }
  dir.create(out, showWarnings = FALSE, recursive = TRUE)
  workers <- as.integer(arg("workers", 10))
  workers_g <- as.integer(arg("workers-G", workers))
  say <- function(...) cat(format(Sys.time()), " ", ..., "\n", sep = "")

  plan <- ccw_plan(tiny)
  md5 <- ccw_md5()
  versions <- c(
    R = as.character(getRversion()),
    mgcv = as.character(packageVersion("mgcv")),
    gfoRmula = as.character(packageVersion("gfoRmula"))
  )
  code <- c(md5$blocks, versions)
  # The criteria, the summary and the check at the start of the runs.
  start <- file.path(out, "start.rds")
  if (!file.exists(start)) {
    if (summarise) {
      stop("There is no run in ", out, call. = FALSE)
    }
    saveRDS(list(report = md5$report, time = format(Sys.time())), start)
  }
  start <- readRDS(start)

  jobs <- ccw_forced_plan(plan)
  forced <- ccw_parallel(seq_len(nrow(jobs)), workers, function(i) {
    job <- jobs[i]
    make <- making(function() {
      ccw_forced_block(job$cell, job$arm, job$week0, job$size, job$seed)
    })
    ccw_keep(out, ccw_forced_name(job), job$seed, code, make)
  })
  truth <- ccw_truth_table(jobs, forced)
  misses <- ccw_truth_misses(truth, plan)
  if (length(misses) > 0L) {
    writeLines(misses)
    if (!tiny) {
      stop("The truth check fails, so no replicate is made", call. = FALSE)
    }
  }
  say("truth, ", nrow(jobs), " blocks")

  replicates <- function(row, from, to) {
    starts <- seq(from, to, by = plan$block)
    n <- if (row$run == "G") workers_g else workers
    parts <- ccw_parallel(starts, n, function(i) {
      own <- seq(i, length.out = plan$block)
      seeds <- row$seed + own - 1L
      name <- sprintf("%s_%05d", row$run, i)
      make <- making(function() ccw_replicate_block(plan, row$run, own))
      value <- ccw_keep(out, name, seeds, code, make)
      made <- vapply(value, function(x) as.integer(x$seed), 1L)
      if (!identical(made, as.integer(seeds))) {
        stop("Block ", name, " holds other seeds", call. = FALSE)
      }
      value
    })
    unlist(parts, recursive = FALSE)
  }

  reports <- lapply(seq_len(nrow(plan$runs)), function(r) {
    row <- plan$runs[r]
    n <- row$planned
    got <- replicates(row, 1L, n)
    # Rule 5 looks at the SE only.
    while (row$extend && n < 2L * row$planned) {
      d <- rbindlist(lapply(got, `[[`, "result"), use.names = TRUE)
      d <- d[analysis == "engine" & kind == "untruncated" & what == "RD"]
      own <- c("arm", "reference", "weeks")
      se <- d[, list(se = sd(estimate - truth) / sqrt(.N)), by = own]$se
      if (max(se) <= 0.0007) {
        break
      }
      got <- c(got, replicates(row, n + 1L, n + CCW_EXTENSION))
      n <- n + CCW_EXTENSION
    }
    report <- ccw_report(row$run, row$cell, got)
    say(row$run, ", ", n, " replicates, ", report$runs$errors, " errors")
    report
  })

  # The files of the blocks MUST still be those that made them.
  if (!identical(ccw_md5()$blocks, md5$blocks)) {
    stop("A file of the block code changed during the run", call. = FALSE)
  }
  evidence <- ccw_assemble(tiny, md5, start, versions, truth, reports)
  path <- "vignettes/tte-ccw-evidence.rds"
  if (tiny) {
    path <- file.path(out, "evidence.rds")
  }
  saveRDS(evidence, path)
  say("wrote ", path)
}

# quit() inside the block: R then reads no more of this file after a long run.
if (sys.nframe() == 0L) {
  given <- commandArgs(TRUE)
  folder <- sub("^--library=", "", grep("^--library=", given, value = TRUE))
  .libPaths(c(folder, .libPaths()))
  suppressMessages({
    library(data.table)
    library(gfoRmula)
    pkgload::load_all(".", quiet = TRUE)
  })
  setDTthreads(1)
  source("tests/testthat/helper-ccw_simulate.R")
  source("dev/ccw_evidence_gformula.R")
  source("dev/ccw_evidence_blocks.R")
  source("dev/check_ccw_evidence.R")
  ccw_main(given)
  quit("no")
}
