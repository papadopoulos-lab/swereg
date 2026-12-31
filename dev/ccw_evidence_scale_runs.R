# Make the runs of dev/ccw_evidence_scale_plan.md, one file for each run.
#
#   Rscript dev/ccw_evidence_scale_runs.R <run directory> <design> <shift> \
#     <data sets> <processes>
#
# <design> is E, A or G, and <shift> is the change of the log odds of the outcome.
# dev/ccw_evidence_scale.R reads the files.

suppressMessages({
  library(data.table)
  pkgload::load_all(".", quiet = TRUE)
})
setDTthreads(1)
env <- new.env(parent = asNamespace("swereg"))
for (f in c("reference", "panel", "simulate")) {
  sys.source(sprintf("tests/testthat/helper-ccw_%s.R", f), env)
}
given <- commandArgs(TRUE)
design <- given[2]
shift <- as.numeric(given[3])

# The weights pass through here on their way to the risks.
got <- NULL
assign(
  ".tte_ccw_risks",
  function(weights, ...) {
    got <<- weights
    swereg:::.tte_ccw_risks(weights, ...)
  },
  env
)

# The outcomes and the women of the longest arm, and the smallest expected number
# of outcomes of the minimum-events rule, over the full years and both arms.
describe <- function(w, weeks, long) {
  years <- w[
    as.character(arm) %in% c("never", long) & week %/% 52L < weeks %/% 52,
    list(
      py = sum(weight_trunc) / 52.25,
      events = sum(weight_trunc * outcome)
    ),
    by = list(arm = as.character(arm), year = week %/% 52L)
  ]
  years[, rate := sum(events) / sum(py), by = year]
  own <- w[as.character(arm) == long]
  hit <- own[outcome == 1]$weight_trunc
  data.table(
    events = length(hit),
    eff_events = sum(hit)^2 / sum(hit^2),
    top = max(hit, 0) / sum(hit),
    women_end = own[week == weeks - 1L, .N],
    min_expected = years[, min(rate * py)]
  )
}

one <- function(i) {
  sc <- env$ccw_scenario(design)
  if (design != "G") {
    sc$n <- 6000L
  }
  sc$known_risks <- new.env()
  sc$trend <- eval(bquote(function(week) .(shift) + 0 * week))
  # The seed ignores the sign of the shift. No design has both signs.
  seed <- 4e7 + 1e6 * match(design, c("E", "A", "G")) + 1e5 * abs(shift) + i
  r <- env$ccw_replicate(sc, as.integer(round(seed)), "engine", 500L)
  long <- as.character(max(sc$min_weeks))
  r <- as.data.table(r)[what == "RD" & arm == long & reference == "never"]
  cbind(
    r[, list(i, kind, weeks, estimate, truth, lo, hi, boot_se)],
    describe(got, sc$weeks, long)
  )
}

out <- rbindlist(
  parallel::mclapply(
    seq_len(as.integer(given[4])),
    function(i) {
      tryCatch(one(i), error = function(e) {
        data.table(i, error = conditionMessage(e))
      })
    },
    mc.cores = as.integer(given[5])
  ),
  fill = TRUE
)
out[, `:=`(cell = design, shift = shift)]
saveRDS(out, file.path(given[1], sprintf("%s_%+.1f.rds", design, shift)))
