# The plan of dev/ccw_evidence.md, and the code that makes one block. A finished
# block depends on this file, on the engine, on the generator of the histories and
# on cell H. Only a change of these files voids a block.
#
# dev/generate_ccw_evidence.R runs the blocks and makes the summary, and
# dev/check_ccw_evidence.R applies the criteria. Both source this file.

# The plan ----

# One row for each run. `planned` replicates start at `seed`. A run with
# `extend` gets more replicates until its precision is reached.
CCW_RUNS <- data.table::fread(
  "run,        cell,   women, planned, seed,   draws, extend
   A,          A,      10000, 1900,    100001, 1,     TRUE
   B,          B,      10000, 1300,    200001, 1,     TRUE
   C,          C,      10000, 1400,    300001, 1,     TRUE
   C_late,     C_late, 10000, 300,     350001, 1,     FALSE
   D,          D,      10000, 1200,    400001, 1,     TRUE
   E,          E,      10000, 700,     500001, 1,     TRUE
   F,          F,      20000, 3500,    600001, 1,     FALSE
   S,          S,      10000, 1000,    700001, 1,     TRUE
   G,          G,      20000, 600,     800001, 500,   TRUE
   A_coverage, A,      6000,  1000,    150001, 500,   FALSE
   C_coverage, C,      6000,  1000,    370001, 500,   FALSE
   E_coverage, E,      6000,  1000,    550001, 500,   FALSE
   H,          H,      20000, 200,     900001, 1,     FALSE",
  strip.white = TRUE
)

# The real plan, or a tiny one with seeds of its own that tests every step.
#   entry     the first replicates of A that have the control with entry values;
#   block     the replicates in one file;
#   forced    the forced histories in one block, and `offset` moves all seeds.
ccw_plan <- function(tiny = FALSE) {
  runs <- data.table::copy(CCW_RUNS)
  if (!tiny) {
    return(list(
      runs = runs,
      entry = 500L,
      block = 10L,
      forced = 100000L,
      offset = 0L
    ))
  }
  offset <- 10000000L
  runs[, `:=`(planned = 2L, seed = seed + offset, extend = FALSE)]
  list(runs = runs, entry = 2L, block = 2L, forced = 1000L, offset = offset)
}

CCW_MINIMA <- list(
  A = c(12, 36),
  B = c(5, 36),
  C = c(12, 36),
  C_late = c(12, 36),
  D = c(12, 36),
  E = c(12, 36),
  F = c(12, 36),
  S = c(26, 52),
  G = c(52, 260),
  H = 12
)
CCW_WEEKS <- list(G = c(156, 312), H = c(12, 24))
CCW_KINDS <- c("untruncated", "truncated")

ccw_weeks <- function(cell) {
  if (is.null(CCW_WEEKS[[cell]])) c(30, 60) else CCW_WEEKS[[cell]]
}


# The analyses of replicate `i` of a run.
ccw_analyses <- function(plan, run_name, i) {
  switch(
    run_name,
    A = c("engine", "none", if (i <= plan$entry) "entry"),
    F = c("engine", "known"),
    H = c("engine", "gformula"),
    "engine"
  )
}

# The blocks of forced histories, one row each: 20 for each arm, and in C and
# C_late 24, spread over the 6 enrollment periods.
ccw_forced_plan <- function(plan) {
  cells <- names(CCW_MINIMA)
  data.table::rbindlist(lapply(seq_along(cells), function(number) {
    cell <- cells[number]
    arms <- c("never", CCW_MINIMA[[cell]])
    periods <- if (cell %in% c("C", "C_late")) seq(0L, 20L, 4L) else 0L
    n_block <- if (length(periods) > 1L) 24L else 20L
    data.table::rbindlist(lapply(seq_along(arms), function(position) {
      data.table::data.table(
        cell = cell,
        arm = arms[position],
        block = seq_len(n_block),
        week0 = rep_len(periods, n_block),
        size = plan$forced,
        seed = plan$offset +
          2000000L +
          10000L * number +
          1000L * position +
          seq_len(n_block)
      )
    }))
  }))
}

# One block of forced histories ----

# `drawn` is the number of histories. `counts` has, for each X and Z, the women
# who reach time zero and those with the outcome before each horizon. In H, L is
# part of the history, so there is one stratum.
ccw_forced_block <- function(cell, arm, week0, size, seed) {
  set.seed(seed)
  minimum <- if (arm == "never") 0L else as.integer(arm)
  weeks <- ccw_weeks(cell)
  if (cell == "H") {
    week <- gf_histories(size, minimum)
    counts <- data.table::data.table(
      X = 0,
      Z = 0,
      reached = size,
      first = sum(week <= weeks[1]),
      last = sum(week <= weeks[2])
    )
    return(list(drawn = size, counts = counts))
  }
  x <- data.table::data.table(
    X = stats::rbinom(size, 1, 0.5),
    Z = stats::rbinom(size, 1, 0.35)
  )
  forced <- ccw_histories(ccw_scenario(cell), size, minimum, x, week0)
  x[, week := forced$week]
  counts <- x[
    forced$reached,
    list(
      reached = .N,
      first = sum(week < weeks[1]),
      last = sum(week < weeks[2])
    ),
    keyby = list(X, Z)
  ]
  list(drawn = size, counts = counts)
}

# One replicate ----

# One data set of cell H by both methods, in the form of ccw_replicate().
replicate_h <- function(seed) {
  set.seed(seed)
  d <- gf_histories()
  engine <- gf_engine(d)
  engine[, kind := c(weight = "untruncated", weight_trunc = "truncated")[kind]]
  g <- as.data.table(gf_gformula(d, seed))
  g <- g[k %in% GF$horizons & Interv. %in% 1:2]
  g <- g[, list(
    kind = "untruncated",
    arm = c("never", GF$minimum)[Interv.],
    weeks = k,
    risk = `g-form risk`
  )]
  x <- rbind(engine[, analysis := "engine"], g[, analysis := "gformula"])
  exact <- list(gf_exact(0), gf_exact(GF$minimum))
  x[, truth := fifelse(arm == "never", exact[[1]][weeks], exact[[2]][weeks])]
  risks <- x[, list(
    analysis,
    kind,
    what = "risk",
    arm,
    reference = "",
    weeks,
    estimate = risk,
    truth
  )]
  rd <- x[,
    list(
      what = "RD",
      arm = as.character(GF$minimum),
      reference = "never",
      estimate = risk[arm != "never"] - risk[arm == "never"],
      truth = truth[arm != "never"] - truth[arm == "never"]
    ),
    by = list(analysis, kind, weeks)
  ]
  out <- rbind(risks, rd, use.names = TRUE)
  out[, `:=`(
    lo = NA_real_,
    hi = NA_real_,
    boot_se = NA_real_,
    status = NA_character_
  )]
  out[, `:=`(limit = truth, seed = seed)][]
}

# The replicates `own` of a run. They share the exact curves of their cell.
ccw_replicate_block <- function(plan, run_name, own) {
  cell <- plan$runs$cell[plan$runs$run == run_name]
  sc <- if (run_name != "H") ccw_scenario(cell)
  sc$known_risks <- new.env()
  lapply(own, function(i) ccw_one_replicate(plan, run_name, i, sc))
}

# The result of replicate `i` of a run, or the message of its error.
ccw_one_replicate <- function(plan, run_name, i, sc) {
  row <- plan$runs[plan$runs$run == run_name]
  seed <- row$seed + i - 1L
  tryCatch(
    if (run_name == "H") {
      list(seed = seed, result = replicate_h(seed))
    } else {
      sc$n <- row$women
      analyses <- ccw_analyses(plan, run_name, i)
      r <- ccw_replicate(sc, seed, analyses, row$draws)
      list(
        seed = seed,
        result = r,
        weights = attr(r, "weights"),
        population = attr(r, "population")
      )
    },
    error = function(e) list(seed = seed, error = conditionMessage(e))
  )
}
