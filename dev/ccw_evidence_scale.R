# Coverage of the 95% interval by the number of outcomes in the longest arm.
#
# dev/ccw_evidence_scale_plan.md has the plan of the runs, and
# dev/ccw_evidence_scale_runs.R makes them. Rscript dev/ccw_evidence_scale.R <run directory>
# reads one file for each run, and writes vignettes/tte-ccw-evidence-scale.rds.
# A design enters when all its runs are there.

library(data.table)

run_dir <- commandArgs(TRUE)[1L]
# The changes of the log odds that were planned for each design.
planned <- list(
  E = c(0, 0.7, 1.4, 2.1, 2.8, 3.5),
  A = c(-0.7, -1.4, -2.1, -2.8),
  G = c(-1, -2, -3)
)

# One run: the risk difference of the longest arm against never, with truncated
# weights. A data set without an interval, or with an error, counts as a miss.
read_run <- function(path, design) {
  d <- as.data.table(readRDS(path))
  n <- uniqueN(d$i)
  d <- d[kind == "truncated"]
  held <- d$lo <= d$truth & d$hi >= d$truth & is.finite(d$hi - d$lo)
  d[, held := held %in% TRUE]
  return(d[,
    .(
      design = design,
      outcomes = mean(events),
      women_end = mean(women_end),
      replicates = n,
      coverage = sum(held) / n,
      # The smallest expected number of the minimum-events rule over the whole
      # follow-up, and the share of data sets in which it is 5 or more.
      expected = mean(min_expected),
      rule_met = mean(min_expected >= 5)
    ),
    by = weeks
  ])
}

read_design <- function(design) {
  files <- sprintf("%s_%+.1f.rds", design, planned[[design]])
  paths <- file.path(run_dir, files)
  if (!all(file.exists(paths))) {
    message("Design ", design, " is not complete, and is left out.")
    return(NULL)
  }
  return(rbindlist(lapply(paths, read_run, design = design)))
}

out <- rbindlist(lapply(names(planned), read_design))
setcolorder(
  out,
  c(
    "design",
    "outcomes",
    "women_end",
    "weeks",
    "replicates",
    "coverage",
    "expected",
    "rule_met"
  )
)
setorder(out, design, outcomes, weeks)
saveRDS(as.data.frame(out), "vignettes/tte-ccw-evidence-scale.rds")
print(out)
