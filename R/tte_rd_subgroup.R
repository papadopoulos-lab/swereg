# The risk difference and the risk ratio in each level of a subgroup, the
# contrasts between the levels, and the test of effect modification on the
# risk-difference scale.

# The largest share of replicates without a difference for which the difference
# between two risk differences still gets an interval and enters the test.
.RD_SG_MAX_MISSING <- 0.05

# The replicate matrices that `$rd_by_subgroup()` attaches. s3 drops them.
.RD_SG_BOOT_ATTRS <- c("rd_boot", "rr_boot", "rd_diff_boot", "rr_ratio_boot")

#' The result slot of the risk differences by subgroup
#'
#' The name MUST NOT match `^(subgroup|emtest)_(.+)_(pp|itt)$`, the pattern of
#' `.acc_subgroup_key()`.
#'
#' @param subgroup_var Character(1), the subgroup column.
#' @param estimand Character(1), `"pp"` or `"itt"`.
#' @return Character(1), `rdsub_<subgroup_var>_<estimand>`.
#' @noRd
.tte_rd_sg_slot <- function(subgroup_var, estimand) {
  return(paste0("rdsub_", subgroup_var, "_", estimand))
}

#' Risk differences and risk ratios by subgroup level
#'
#' The body of `TTEEnrollment$rd_by_subgroup()`.
#'
#' One draw of persons serves every level. A replicate draws from all persons
#' with a known level in any person-trial, and `.tte_rd_sg_counts()` gives each
#' level the same counts. A person can change level between two trials, so a
#' separate draw for each level would lose the covariance between the levels.
#'
#' @param self A `TTEEnrollment`.
#' @param weight_col Character(1), the weight column. It may vary over time.
#' @param subgroup_var Character(1), a categorical baseline column.
#' @param n_boot Integer(1), the number of bootstrap replicates.
#' @param seed Integer(1) or `NULL`. A seed makes the draw reproducible.
#' @param conf_level Numeric(1) in (0, 1), the percentile interval level.
#' @return A data.table with one row per level. The help page of the method
#'   lists the columns and the attributes.
#' @noRd
.tte_est_rd_by_subgroup <- function(
  self,
  weight_col,
  subgroup_var,
  n_boot = 500L,
  seed = NULL,
  conf_level = 0.95
) {
  if (self$data_level != "trial") {
    stop("rd_by_subgroup() requires trial level data.", call. = FALSE)
  }
  data <- self$data
  design <- self$design
  .tte_emtest_check_columns(self, data, weight_col, subgroup_var)
  .tte_rd_check_columns(
    data,
    design$person_id_var,
    design$id_var,
    design$treatment_var,
    design$tstop_var,
    weight_col
  )
  n_boot <- .tte_rd_check_n_boot(n_boot)
  .tte_rd_check_conf_level(conf_level)
  groups <- .tte_rd_sg_levels(data, design, subgroup_var)
  known <- which(!is.na(groups$code))
  .tte_rd_check_values(
    data[[weight_col]][known],
    data[["event"]][known],
    weight_col
  )
  arm <- .tte_rd_sg_arm(data, design$treatment_var, groups$code)

  return(.tte_rd_sg_with_seed(seed, function() {
    person <- as.character(data[[design$person_id_var]])
    counts <- .tte_rd_sg_counts(levels(factor(person[known])))
    parts <- lapply(seq_along(groups$labels), function(k) {
      return(.tte_rd_sg_level(
        data,
        design,
        weight_col,
        which(groups$code == k),
        arm,
        counts,
        n_boot,
        conf_level
      ))
    })
    return(.tte_rd_sg_assemble(parts, groups, n_boot, conf_level))
  }))
}

#' The level of each row, and the person-trials without one
#'
#' @param data The panel.
#' @param design The design of the enrollment.
#' @param subgroup_var Character(1), the subgroup column.
#' @return A list. `code` is the position of the level of each row in `labels`,
#'   `NA` for a missing level. `labels` holds the levels as text, in the order of
#'   `sort(unique())`. An unused factor level is not a level. `n_missing` is the
#'   count of person-trials with a missing level. The function stops when fewer
#'   than two levels remain.
#' @noRd
.tte_rd_sg_levels <- function(data, design, subgroup_var) {
  # The baseline level. See .tte_subgroup_col().
  x <- data[[.tte_subgroup_col(data, subgroup_var)]]
  values <- sort(unique(x))
  if (length(values) < 2L) {
    stop(
      "subgroup_var '",
      subgroup_var,
      "' must have >= 2 non-NA levels.",
      call. = FALSE
    )
  }
  code <- match(x, values)
  return(list(
    code = code,
    labels = as.character(values),
    n_missing = data.table::uniqueN(data[[design$id_var]][is.na(code)])
  ))
}

#' The arm of each row, checked on the rows with a known level
#'
#' @param data The panel.
#' @param treatment_var Character(1), the treatment column.
#' @param code Integer, the level of each row, `NA` for a missing level.
#' @return A logical vector, one element per row of `data`. It is `NA` on a row
#'   without a level. The function stops where `.tte_rd_treatment()` stops.
#' @noRd
.tte_rd_sg_arm <- function(data, treatment_var, code) {
  arm <- rep(NA, length(code))
  known <- which(!is.na(code))
  arm[known] <- .tte_rd_treatment(data[[treatment_var]][known], treatment_var)
  return(arm)
}

#' Run a function under a seed, and restore the random stream of the caller
#'
#' @param seed Integer(1), or `NULL` to use and advance the stream of the caller.
#' @param run A function without arguments.
#' @return The value of `run()`.
#' @noRd
.tte_rd_sg_with_seed <- function(seed, run) {
  has_old <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (is.null(seed)) {
    if (!has_old) {
      set.seed(NULL)
    }
    return(run())
  }
  old <- if (has_old) get(".Random.seed", envir = globalenv())
  on.exit(
    if (has_old) {
      assign(".Random.seed", old, envir = globalenv())
    } else {
      rm(".Random.seed", envir = globalenv())
    },
    add = TRUE
  )
  set.seed(seed)
  return(run())
}

#' One draw of persons per replicate, for every level that asks for it
#'
#' The value is the `person_counts` argument of `.tte_rd_curve()`. The matrix of
#' all replicates would hold `n_boot` integers for each person. The function
#' stores the state of the random stream before each replicate instead, and it
#' draws the replicate again from that state. Every call therefore gives the same
#' counts for the same replicate number.
#'
#' @param persons Character, the distinct persons to draw from.
#' @return A function of a vector of replicate numbers. It returns an integer
#'   matrix with one row per replicate and one column per person, named by
#'   `persons`. After each call the random stream stands behind the last
#'   replicate that was drawn for the first time.
#' @noRd
.tte_rd_sg_counts <- function(persons) {
  n <- length(persons)
  starts <- list()
  latest <- get(".Random.seed", envir = globalenv())
  return(function(rep_index) {
    out <- matrix(
      0L,
      nrow = length(rep_index),
      ncol = n,
      dimnames = list(NULL, persons)
    )
    for (k in seq_along(rep_index)) {
      key <- as.character(rep_index[k])
      first_time <- is.null(starts[[key]])
      if (first_time) {
        starts[[key]] <<- latest
      }
      assign(".Random.seed", starts[[key]], envir = globalenv())
      out[k, ] <- tabulate(sample.int(n, n, replace = TRUE), nbins = n)
      if (first_time) {
        latest <<- get(".Random.seed", envir = globalenv())
      }
    }
    assign(".Random.seed", latest, envir = globalenv())
    return(out)
  })
}

#' The estimates, the replicates, the counts and the balance of one level
#'
#' @param data The panel.
#' @param design The design of the enrollment.
#' @param weight_col Character(1), the weight column.
#' @param rows Integer, the rows of the level.
#' @param arm Logical, the arm of each row of `data`.
#' @param counts A function from `.tte_rd_sg_counts()`.
#' @param n_boot,conf_level As for `.tte_rd_curve()`.
#' @return A list. `row` is a list of the columns of the level at the end of
#'   follow-up. `rd_boot` and `rr_boot` hold one element per replicate. A level
#'   with one arm has `NA` estimates and a status that names the empty arm.
#' @noRd
.tte_rd_sg_level <- function(
  data,
  design,
  weight_col,
  rows,
  arm,
  counts,
  n_boot,
  conf_level
) {
  in_arm <- arm[rows]
  person <- data[[design$person_id_var]][rows]
  event <- data[["event"]][rows]
  row <- list(
    persons_intervention = data.table::uniqueN(person[in_arm]),
    persons_comparator = data.table::uniqueN(person[!in_arm]),
    events_intervention = sum(event[in_arm]),
    events_comparator = sum(event[!in_arm])
  )
  balance <- .tte_rd_sg_balance(data, design, weight_col, rows, in_arm)
  if (all(in_arm) || !any(in_arm)) {
    gone <- if (all(in_arm)) "comparator" else "intervention"
    status <- paste0("no person in the ", gone, " arm")
    estimates <- c(
      stats::setNames(as.list(rep(NA_real_, 8L)), .RD_SG_ESTIMATE_COLS),
      list(interval_status = status, rr_status = status)
    )
    none <- rep(NA_real_, n_boot)
    return(list(
      row = c(row, estimates, balance),
      rd_boot = none,
      rr_boot = none
    ))
  }
  curve <- .tte_rd_curve(
    data = .tte_rd_sg_slice(data, design, weight_col, rows),
    person_id_var = design$person_id_var,
    id_var = design$id_var,
    treatment_var = design$treatment_var,
    time_var = design$tstop_var,
    weight_col = weight_col,
    n_boot = n_boot,
    conf_level = conf_level,
    tstart_var = design$tstart_var,
    death_var = design$death_var,
    person_counts = counts
  )
  # The rows of the curve are sorted by time, so the last one is the end of
  # follow-up. A level whose follow-up ends before that of the others keeps its
  # latest risk, as `.tte_rd_curve()` does.
  last <- nrow(curve)
  # The first column is the time, under the name that the design gives it. It is
  # left out, because that name can be `rd` or `rr`.
  columns <- as.list(curve)[-1L]
  estimates <- lapply(
    stats::setNames(
      nm = c(.RD_SG_ESTIMATE_COLS, "interval_status", "rr_status")
    ),
    function(nm) return(columns[[nm]][last])
  )
  return(list(
    row = c(row, estimates, balance),
    rd_boot = attr(curve, "rd_boot")[, last],
    rr_boot = attr(curve, "rr_boot")[, last]
  ))
}

# The numeric estimates of one level.
.RD_SG_ESTIMATE_COLS <- c(
  "risk_intervention",
  "risk_comparator",
  "rd",
  "rd_lo",
  "rd_hi",
  "rr",
  "rr_lo",
  "rr_hi"
)

#' The columns that `.tte_rd_curve()` reads, on some rows of the panel
#'
#' @inheritParams .tte_rd_sg_level
#' @return A new data.table. It is built column by column, so no name of a user
#'   column can stand for a local variable.
#' @noRd
.tte_rd_sg_slice <- function(data, design, weight_col, rows) {
  cols <- unique(c(
    design$person_id_var,
    design$id_var,
    design$treatment_var,
    design$tstart_var,
    design$tstop_var,
    weight_col,
    "event",
    "event_death"
  ))
  out <- lapply(
    stats::setNames(nm = intersect(cols, names(data))),
    function(nm) return(data[[nm]][rows])
  )
  data.table::setDT(out)
  return(out)
}

#' The variable of one level with the largest weighted difference between arms
#'
#' The function reads the row at time zero of each person-trial of the level,
#' with the weight of the analysis on that row. It compares the confounders at
#' the recruiting week, as `$s2_ipw()` reads them, and `enrollment_period_id`.
#'
#' @inheritParams .tte_rd_sg_level
#' @param in_arm Logical, the arm of each of `rows`.
#' @return A list with `smd_max`, the largest absolute standardised mean
#'   difference, and `smd_max_variable`, its variable. The first variable wins a
#'   tie. Both are `NA` when no variable has a difference that can be computed.
#' @noRd
.tte_rd_sg_balance <- function(data, design, weight_col, rows, in_arm) {
  times <- sort(unique(data[[design$tstop_var]]))
  start <- .tte_interval_start(
    data,
    design$tstart_var,
    design$tstop_var,
    times
  )
  entry <- which(start[rows] == 0)
  w <- as.numeric(data[[weight_col]][rows[entry]])
  confounders <- intersect(design$confounder_vars, names(data))
  read <- if (.tte_has_entry_snapshot(data, confounders)) {
    .tte_entry_col(confounders)
  } else {
    confounders
  }
  period <- intersect("enrollment_period_id", names(data))
  read <- c(read, period)
  smd <- vapply(
    read,
    function(nm) {
      return(.tte_rd_sg_smd(data[[nm]][rows[entry]], w, in_arm[entry]))
    },
    numeric(1)
  )
  if (all(is.na(smd))) {
    return(list(smd_max = NA_real_, smd_max_variable = NA_character_))
  }
  largest <- which.max(smd)
  return(list(
    smd_max = smd[[largest]],
    smd_max_variable = c(confounders, period)[largest]
  ))
}

#' The absolute weighted standardised mean difference of one variable
#'
#' The difference is the one Table 1 reports, with two additions. A variable with
#' one value has a difference of 0. A variable that separates the arms without
#' any spread has a difference of `Inf`, where Table 1 has none. That is a number
#' or a date with one value in each arm, or a category that shares no level
#' between the arms.
#'
#' @param x The values of one variable.
#' @param w Numeric, the weights. A weight of 0 leaves its value out.
#' @param arm Logical, `TRUE` for the intervention arm.
#' @return Numeric(1). `NA` when an arm has no value.
#' @noRd
.tte_rd_sg_smd <- function(x, w, arm) {
  ok <- !is.na(x) & w > 0
  x <- x[ok]
  w <- w[ok]
  arm <- arm[ok]
  if (!any(arm) || all(arm)) {
    return(NA_real_)
  }
  if (data.table::uniqueN(x) == 1L) {
    return(0)
  }
  if (.t1_var_type(x) == "continuous") {
    one_value <- max(
      data.table::uniqueN(x[arm]),
      data.table::uniqueN(x[!arm])
    ) ==
      1L
    if (one_value) {
      return(Inf)
    }
    return(.t1_smd_continuous(
      .t1_wtd_mean_sd(x[!arm], w[!arm]),
      .t1_wtd_mean_sd(x[arm], w[arm])
    ))
  }
  x <- as.character(x)
  if (length(intersect(x[arm], x[!arm])) == 0L) {
    return(Inf)
  }
  values <- sort(unique(x))
  share <- function(in_arm) {
    totals <- vapply(
      values,
      function(v) return(sum(w[in_arm & x == v])),
      numeric(1)
    )
    return(unname(totals) / sum(w[in_arm]))
  }
  return(.t1_smd_categorical(share(!arm), share(arm)))
}

#' Join the levels, their contrasts and the test into one table
#'
#' @param parts A list of `.tte_rd_sg_level()`, one element per level.
#' @param groups The list of `.tte_rd_sg_levels()`.
#' @param n_boot,conf_level As for `.tte_rd_curve()`.
#' @return The value of `.tte_est_rd_by_subgroup()`.
#' @noRd
.tte_rd_sg_assemble <- function(parts, groups, n_boot, conf_level) {
  labels <- groups$labels
  replicates <- function(nm) {
    out <- vapply(parts, `[[`, numeric(n_boot), nm)
    return(matrix(out, nrow = n_boot, dimnames = list(NULL, labels)))
  }
  rd_boot <- replicates("rd_boot")
  rr_boot <- replicates("rr_boot")
  out <- data.table::rbindlist(lapply(parts, `[[`, "row"))
  difference <- .tte_rd_sg_differences(
    out[["rd"]],
    rd_boot,
    out[["interval_status"]],
    labels,
    conf_level
  )
  ratio <- .tte_rd_sg_ratios(
    out[["rr"]],
    rr_boot,
    out[["rr_status"]],
    labels,
    conf_level
  )
  test <- .tte_rd_sg_test(
    difference$rd_diff[-1L],
    difference$boot,
    .tte_rd_sg_blocked(out[["interval_status"]], labels, .RD_SG_RD_USABLE)
  )
  columns <- c(
    difference[c("rd_diff", "rd_diff_lo", "rd_diff_hi", "rd_diff_status")],
    ratio[c("rr_ratio", "rr_ratio_lo", "rr_ratio_hi", "rr_ratio_status")],
    test[c("em_statistic", "em_df", "em_pvalue", "em_status")],
    list(person_trials_missing = groups$n_missing)
  )
  for (nm in names(columns)) {
    data.table::set(out, j = nm, value = columns[[nm]])
  }
  data.table::set(out, j = "level", value = labels)
  data.table::setcolorder(out, "level")
  data.table::setattr(out, "rd_boot", rd_boot)
  data.table::setattr(out, "rr_boot", rr_boot)
  data.table::setattr(out, "rd_diff_boot", difference$boot)
  data.table::setattr(out, "rr_ratio_boot", ratio$boot)
  data.table::setattr(out, "rd_diff_cov", test$covariance)
  data.table::setattr(out, "conf_level", conf_level)
  data.table::setattr(out, "n_boot", n_boot)
  data.table::setattr(out, "swereg_type", "rd_by_subgroup")
  return(out)
}

# The values of `interval_status` for which a risk difference has an interval.
.RD_SG_RD_USABLE <- c("ok", "spans null")

# The values of `rr_status` for which a level has a risk ratio. Its own interval
# can be missing.
.RD_SG_RR_USABLE <- c(
  "ok",
  "no finite interval",
  "too few replicates with a ratio"
)

# The status of the first level, which has no contrast.
.RD_SG_REFERENCE <- "reference level"

#' Why some levels have no estimate to compare
#'
#' @param status Character, the status of each level.
#' @param labels Character, the levels.
#' @param usable Character, the statuses of a level that can be compared.
#' @return Character(1), each blocked level with its status, or `NA` when no
#'   level is blocked.
#' @noRd
.tte_rd_sg_blocked <- function(status, labels, usable) {
  bad <- which(!status %in% usable)
  if (length(bad) == 0L) {
    return(NA_character_)
  }
  return(paste0(
    "level ",
    .tte_level_text(labels[bad]),
    ": ",
    status[bad],
    collapse = "; "
  ))
}

#' The status of the contrast of each level with the first level
#'
#' @param status,labels,usable As for `.tte_rd_sg_blocked()`.
#' @return Character, one element per level from the second one. `NA` where both
#'   levels can be compared.
#' @noRd
.tte_rd_sg_pair_status <- function(status, labels, usable) {
  return(vapply(
    seq_along(labels)[-1L],
    function(k) {
      return(.tte_rd_sg_blocked(status[c(1L, k)], labels[c(1L, k)], usable))
    },
    character(1)
  ))
}

#' The difference between the risk difference of each level and the first
#'
#' @param rd Numeric, the risk difference of each level.
#' @param rd_boot The replicate matrix, one row per replicate and one column per
#'   level.
#' @param status Character, the `interval_status` of each level.
#' @param labels Character, the levels.
#' @param conf_level Numeric(1) in (0, 1).
#' @return A list. `rd_diff`, `rd_diff_lo`, `rd_diff_hi` and `rd_diff_status`
#'   hold one element per level, and the first level is the reference. `boot`
#'   holds one row per replicate and one column per level from the second one.
#' @noRd
.tte_rd_sg_differences <- function(rd, rd_boot, status, labels, conf_level) {
  # Two risk differences closer than `.RD_ZERO` are equal, as two risks are.
  zero <- function(x) {
    x[which(abs(x) < .RD_ZERO)] <- 0
    return(x)
  }
  point <- zero(rd[-1L] - rd[1L])
  boot <- zero(rd_boot[, -1L, drop = FALSE] - rd_boot[, 1L])
  bounds <- .tte_risk_percentiles(boot, conf_level)
  # The later assignment wins.
  why <- rep("ok", length(point))
  why[colMeans(!is.finite(boot)) > .RD_SG_MAX_MISSING] <-
    "too few replicates with a difference"
  blocked <- .tte_rd_sg_pair_status(status, labels, .RD_SG_RD_USABLE)
  why[!is.na(blocked)] <- blocked[!is.na(blocked)]
  bounds$lo[why != "ok"] <- NA_real_
  bounds$hi[why != "ok"] <- NA_real_
  return(list(
    rd_diff = c(NA_real_, point),
    rd_diff_lo = c(NA_real_, bounds$lo),
    rd_diff_hi = c(NA_real_, bounds$hi),
    rd_diff_status = c(.RD_SG_REFERENCE, why),
    boot = boot
  ))
}

#' The ratio of the risk ratio of each level to the first
#'
#' The rules are those of `.tte_risk_ratio()`. An infinite ratio stays in the
#' percentiles. A replicate where the ratio is not defined is left out: 0 / 0, or
#' an infinite risk ratio in both levels.
#'
#' @param rr Numeric, the risk ratio of each level.
#' @param rr_boot The replicate matrix, one row per replicate and one column per
#'   level.
#' @param status Character, the `rr_status` of each level.
#' @param labels,conf_level As for `.tte_rd_sg_differences()`.
#' @return A list as that of `.tte_rd_sg_differences()`, with `rr_ratio`,
#'   `rr_ratio_lo`, `rr_ratio_hi`, `rr_ratio_status` and `boot`.
#' @noRd
.tte_rd_sg_ratios <- function(rr, rr_boot, status, labels, conf_level) {
  point <- rr[-1L] / rr[1L]
  boot <- rr_boot[, -1L, drop = FALSE] / rr_boot[, 1L]
  bounds <- .tte_risk_percentiles(boot, conf_level)
  # The later assignment wins.
  why <- rep("ok", length(point))
  why[!is.finite(bounds$lo) | !is.finite(bounds$hi)] <- "no finite interval"
  why[colMeans(is.na(boot)) > .RR_MAX_NO_RATIO] <-
    "too few replicates with a ratio"
  blocked <- .tte_rd_sg_pair_status(status, labels, .RD_SG_RR_USABLE)
  why[!is.na(blocked)] <- blocked[!is.na(blocked)]
  bounds$lo[why != "ok"] <- NA_real_
  bounds$hi[why != "ok"] <- NA_real_
  return(list(
    rr_ratio = c(NA_real_, point),
    rr_ratio_lo = c(NA_real_, bounds$lo),
    rr_ratio_hi = c(NA_real_, bounds$hi),
    rr_ratio_status = c(.RD_SG_REFERENCE, why),
    boot = boot
  ))
}

#' The Wald test that all levels have the same risk difference
#'
#' The statistic is `d' V^-1 d`. `d` holds the K - 1 differences from the first
#' level, and `V` is their covariance over the replicates in which every
#' difference is finite. Its reference is the chi-squared distribution with
#' K - 1 degrees of freedom. The choice of the first level does not change it.
#'
#' @param d Numeric, the K - 1 differences.
#' @param boot Their replicate matrix, one column per difference.
#' @param blocked Character(1), the value of `.tte_rd_sg_blocked()`.
#' @return A list with `em_statistic`, `em_df`, `em_pvalue`, `em_status` and
#'   `covariance`. A withheld test has `NA` in the first three, and its status
#'   gives the reason.
#' @noRd
.tte_rd_sg_test <- function(d, boot, blocked) {
  finite <- is.finite(boot)
  complete <- which(rowSums(!finite) == 0L)
  covariance <- if (length(complete) >= 2L) {
    stats::cov(boot[complete, , drop = FALSE])
  } else {
    matrix(NA_real_, ncol(boot), ncol(boot))
  }
  out <- list(
    em_statistic = NA_real_,
    em_df = NA_integer_,
    em_pvalue = NA_real_,
    em_status = "ok",
    covariance = covariance
  )
  if (!is.na(blocked)) {
    out$em_status <- blocked
  } else if (any(colMeans(!finite) > .RD_SG_MAX_MISSING)) {
    out$em_status <- "too few replicates with a difference"
  } else if (!.tte_rd_sg_full_rank(covariance)) {
    out$em_status <- "covariance not of full rank"
  } else {
    # On the correlation scale, because a variance of a rare risk is near 1e-10.
    spread <- sqrt(diag(covariance))
    z <- d / spread
    correlation <- covariance / tcrossprod(spread)
    out$em_statistic <- sum(z * solve(correlation, z))
    out$em_df <- length(d)
    out$em_pvalue <- stats::pchisq(
      out$em_statistic,
      df = out$em_df,
      lower.tail = FALSE
    )
  }
  return(out)
}

#' Is a covariance matrix of full rank?
#'
#' @param covariance A covariance matrix.
#' @return Logical(1). A missing value gives `FALSE`. So does a standard deviation
#'   below `.RD_ZERO`, which is rounding. So does a correlation matrix whose rank
#'   by `qr()` is below its size.
#' @noRd
.tte_rd_sg_full_rank <- function(covariance) {
  if (anyNA(covariance)) {
    return(FALSE)
  }
  spread <- sqrt(diag(covariance))
  if (any(spread < .RD_ZERO)) {
    return(FALSE)
  }
  return(qr(covariance / tcrossprod(spread))$rank == ncol(covariance))
}

#' Withhold the estimates of some levels, their contrasts and the test
#'
#' The minimum-events rule calls it. A level that the rule withholds has no
#' estimate: its risks, its risk difference, its risk ratio and their intervals
#' are `NA`. Its persons, events and balance stay. Each contrast with such a level
#' is `NA`, and so is the test.
#'
#' @param x A table of `$rd_by_subgroup()`.
#' @param status Named character, the status of the rule of each withheld level.
#'   The names are the levels.
#' @param test_status Character(1), the status of the contrasts and of the test.
#' @return A changed copy of `x`. A status that the rule wrote before stays.
#' @noRd
.tte_rd_sg_withhold <- function(x, status, test_status) {
  x <- data.table::copy(x)
  hit <- match(as.character(x[["level"]]), names(status))
  fresh <- !.tte_horizon_withheld(x[["interval_status"]])
  for (i in which(!is.na(hit) & fresh)) {
    .tte_rd_withhold_rows(x, seq_len(nrow(x)) == i, status[[hit[i]]])
    for (nm in c("risk_intervention", "risk_comparator")) {
      data.table::set(x, i = i, j = nm, value = NA_real_)
    }
  }
  failed <- !is.na(hit)
  pairs <- setdiff(which(failed | failed[1L]), 1L)
  for (nm in c("rd_diff", "rr_ratio")) {
    for (col in paste0(nm, c("", "_lo", "_hi"))) {
      data.table::set(x, i = pairs, j = col, value = NA_real_)
    }
    col <- paste0(nm, "_status")
    new <- pairs[!.tte_horizon_withheld(x[[col]][pairs])]
    data.table::set(x, i = new, j = col, value = test_status)
  }
  data.table::set(x, j = "em_statistic", value = NA_real_)
  data.table::set(x, j = "em_df", value = NA_integer_)
  data.table::set(x, j = "em_pvalue", value = NA_real_)
  if (!.tte_horizon_withheld(x[["em_status"]][1L])) {
    data.table::set(x, j = "em_status", value = test_status)
  }
  return(x)
}
