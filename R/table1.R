# =============================================================================
# Custom Table 1 engine
# =============================================================================
# Replaces the previous tableone-based implementation. Produces a long-format
# data.table laid out for direct writing to Excel.
#
# Layout (one row per variable level + three rows per continuous variable):
#   Variable | Level | Overall | <comparator> | <intervention> | [SMD]
#
# Missingness handling:
#   * Percentages for non-missing levels are computed against the non-missing
#     denominator within the column, so they sum to 100 across levels.
#   * When show_missing = TRUE, the variable name in the Variable column is
#     suffixed with " (missing X.X%)" using the Overall-column missing share.
#   * Continuous variables emit three stat rows per variable: mean (SD),
#     median (Q1, Q3) and range (min, max). Categorical variables emit one row
#     per level.
# =============================================================================


# --- type detection ----------------------------------------------------------

#' @noRd
.t1_var_type <- function(x) {
  if (is.factor(x) || is.character(x) || is.logical(x)) {
    return("categorical")
  }
  if (is.numeric(x) || inherits(x, c("Date", "POSIXct"))) {
    return("continuous")
  }
  return("categorical")
}


# --- weighted summary statistics ---------------------------------------------

#' Weighted mean and SD over the non-NA support of x.
#'
#' Reliability-weighted SD: matches the survey package convention so that
#' equal weights collapse to the standard sample SD.
#' @noRd
.t1_wtd_mean_sd <- function(x, w) {
  if (inherits(x, "Date")) x <- as.numeric(x)
  if (inherits(x, "POSIXct")) x <- as.numeric(x)
  if (is.null(w)) w <- rep(1, length(x))
  ok <- !is.na(x) & !is.na(w) & w > 0
  if (!any(ok)) {
    return(list(mean = NA_real_, sd = NA_real_, n = 0, sum_w = 0))
  }
  xv <- x[ok]
  wv <- w[ok]
  sw <- sum(wv)
  m <- sum(wv * xv) / sw
  v_num <- sum(wv * (xv - m)^2)
  v_den <- sw - sum(wv^2) / sw
  sd <- if (v_den > 0) sqrt(v_num / v_den) else NA_real_
  return(list(mean = m, sd = sd, n = length(xv), sum_w = sw))
}


#' Weighted quartiles and range over the non-NA support of x.
#'
#' The values are sorted in ascending order, and tied values are pooled with
#' the sum of their weights. The weighted p-quantile is the first distinct
#' value at which the cumulative normalised weight reaches p. Where that
#' cumulative weight equals p, the quantile is the mean of that value and the
#' next distinct value. The median uses p = 0.5, Q1 uses 0.25 and Q3 uses 0.75.
#' With equal weights this is `type = 2` of `stats::quantile()`, so the median
#' equals `stats::median()`.
#'
#' A row with a missing value, a missing weight or a weight of zero or less
#' does not enter. Both comparisons with p allow a tolerance of
#' `sqrt(.Machine$double.eps)`. Four weights of 0.7 give a cumulative weight of
#' 0.7499999999999999 at the third value, and the comparison MUST read it as
#' 0.75. The weights are divided by their maximum before they are summed, so
#' weights near `.Machine$double.xmax` do not overflow.
#'
#' The range is the smallest and the largest value of the same rows. It needs
#' no weight, so it is the same in an unweighted and a weighted panel when no
#' row has a weight of zero.
#' @param x A numeric, `Date` or `POSIXct` vector.
#' @param w A numeric vector of weights, or NULL for equal weights.
#' @return A list with `q1`, `median`, `q3`, `min` and `max`, each a double.
#'   Each is `NA_real_` when no row has a value and a positive weight.
#' @noRd
.t1_wtd_quartiles <- function(x, w) {
  x <- as.numeric(x)
  if (is.null(w)) w <- rep(1, length(x))
  out <- list(
    q1 = NA_real_,
    median = NA_real_,
    q3 = NA_real_,
    min = NA_real_,
    max = NA_real_
  )
  ok <- !is.na(x) & !is.na(w) & w > 0
  # The guard for a zero total weight: no row has a value and a positive
  # weight. An arm whose every value is missing reaches it, and so does an arm
  # whose every weight is zero.
  if (!any(ok)) {
    return(out)
  }
  ord <- order(x[ok], method = "radix")
  xv <- x[ok][ord]
  wv <- w[ok][ord]
  # Divide by the largest weight first: sum(c(1e308, 1e308)) is Inf.
  wv <- wv / max(wv)
  cum_w <- cumsum(wv) / sum(wv)
  # The last row of each run of tied values carries the cumulative weight of
  # that distinct value.
  ends <- c(which(diff(xv) != 0), length(xv))
  ux <- xv[ends]
  cum_u <- cum_w[ends]
  tol <- sqrt(.Machine$double.eps)
  at <- function(p) {
    i <- which(cum_u >= p - tol)[1L]
    # The last distinct value has a cumulative weight of 1, and p is at most
    # 0.75, so ux[i + 1L] exists whenever this branch runs.
    if (abs(cum_u[i] - p) <= tol) {
      # Half of each, so two values near `.Machine$double.xmax` do not
      # overflow in their sum.
      return(ux[i] / 2 + ux[i + 1L] / 2)
    }
    return(ux[i])
  }
  out$q1 <- at(0.25)
  out$median <- at(0.5)
  out$q3 <- at(0.75)
  out$min <- xv[1L]
  out$max <- xv[length(xv)]
  return(out)
}


# --- standardized mean differences -------------------------------------------

#' Continuous SMD: |m1 - m0| / sqrt((s1^2 + s0^2) / 2).
#' @noRd
.t1_smd_continuous <- function(s0, s1) {
  if (anyNA(c(s0$mean, s0$sd, s1$mean, s1$sd))) return(NA_real_)
  denom <- sqrt((s1$sd^2 + s0$sd^2) / 2)
  if (!is.finite(denom) || denom == 0) return(NA_real_)
  return(abs(s1$mean - s0$mean) / denom)
}


#' Categorical SMD using the Yang & Dalton (2012) generalisation.
#'
#' Binary variables use the standard two-proportion form. Multi-level
#' categoricals use the multivariate form with the average of the two per-arm
#' covariance matrices. Falls back to the Moore-Penrose pseudoinverse when the
#' covariance matrix is singular (e.g. one level has zero prevalence in both
#' arms).
#' @noRd
.t1_smd_categorical <- function(p0, p1) {
  k <- length(p0)
  if (k != length(p1) || k < 2L) return(NA_real_)
  if (anyNA(p0) || anyNA(p1)) return(NA_real_)
  if (k == 2L) {
    return(.t1_smd_two_level(p0, p1))
  }
  return(.t1_smd_multi_level(p0, p1, k))
}


#' Binary SMD: the standard two-proportion form, read on the first level.
#' @noRd
.t1_smd_two_level <- function(p0, p1) {
  pe <- p1[1]
  pc <- p0[1]
  denom <- sqrt((pe * (1 - pe) + pc * (1 - pc)) / 2)
  if (!is.finite(denom) || denom == 0) return(NA_real_)
  return(abs(pe - pc) / denom)
}


#' Multi-level SMD: the multivariate form of Yang & Dalton (2012) over the
#' first `k - 1` levels.
#' @noRd
.t1_smd_multi_level <- function(p0, p1, k) {
  dp <- (p1 - p0)[-k]
  S1 <- diag(p1[-k], nrow = k - 1L) - tcrossprod(p1[-k])
  S0 <- diag(p0[-k], nrow = k - 1L) - tcrossprod(p0[-k])
  S <- (S1 + S0) / 2
  S_inv <- .t1_smd_cov_inverse(S)
  if (is.null(S_inv)) return(NA_real_)
  val <- as.numeric(t(dp) %*% S_inv %*% dp)
  if (!is.finite(val) || val < 0) return(NA_real_)
  return(sqrt(val))
}


#' The inverse of the average covariance matrix. A singular matrix takes the
#' Moore-Penrose pseudoinverse, or `NULL` when MASS is not installed.
#' @noRd
.t1_smd_cov_inverse <- function(S) {
  return(tryCatch(
    solve(S),
    error = function(e) {
      if (requireNamespace("MASS", quietly = TRUE)) {
        return(MASS::ginv(S))
      } else {
        return(NULL)
      }
    }
  ))
}


# --- formatting helpers ------------------------------------------------------

#' Format a count + percentage for categorical rows. Counts are rounded to
#' 0 decimals and formatted with thousand separators; percentages respect
#' `digits_pct`. Works identically in both the weighted and unweighted
#' case (the unweighted path just happens to receive integer-valued
#' counts already).
#' @noRd
.t1_fmt_count_pct <- function(count, pct, weighted, digits_num, digits_pct) {
  if (is.na(count) || is.na(pct)) return("")
  if (isTRUE(weighted)) {
    # Weighted panels: show the weighted proportion only. The "count" here is
    # a sum of weights, not a head-count -- displaying it would masquerade as
    # a count. The real head-count lives in the N row.
    return(sprintf(paste0("%.", digits_pct, "f%%"), pct))
  }
  count_str <- formatC(
    round(count),
    format = "d",
    big.mark = ","
  )
  return(sprintf(paste0("%s (%.", digits_pct, "f%%)"), count_str, pct))
}


#' Format mean (SD).
#' @noRd
.t1_fmt_mean_sd <- function(m, s, digits_num) {
  if (is.na(m)) return("")
  if (is.na(s)) {
    return(sprintf(paste0("%.", digits_num, "f"), m))
  }
  return(sprintf(paste0("%.", digits_num, "f (%.", digits_num, "f)"), m, s))
}


#' Format median (Q1, Q3).
#' @noRd
.t1_fmt_median_q <- function(q, digits_num) {
  if (is.na(q$median)) return("")
  fmt <- paste0("%.", digits_num, "f")
  return(sprintf(
    paste0(fmt, " (", fmt, ", ", fmt, ")"),
    q$median,
    q$q1,
    q$q3
  ))
}


#' Format the range as min, max.
#' @noRd
.t1_fmt_range <- function(q, digits_num) {
  if (is.na(q$min)) return("")
  fmt <- paste0("%.", digits_num, "f")
  return(sprintf(paste0(fmt, ", ", fmt), q$min, q$max))
}


#' Format the n / sum-of-weights row at the top of the table. Rounded to
#' the nearest integer and printed with thousand separators.
#' @noRd
.t1_fmt_n <- function(sum_w, weighted, digits_num) {
  if (is.na(sum_w) || sum_w == 0) return("")
  return(formatC(round(sum_w), format = "d", big.mark = ","))
}


#' Format SMD to three decimals, blank for NA.
#' @noRd
.t1_fmt_smd <- function(x) {
  if (is.na(x)) return("")
  return(sprintf("%.3f", x))
}


#' Drop the machine-readable `smd_numeric` column from a `swereg_table1`
#' panel before it is rendered to a worksheet or a CSV.
#'
#' `smd_numeric` is a programmatic contract (Love plots, balance checks), not
#' a display column: the rendered `SMD` column already carries the same value
#' to three decimals. Returns the input unchanged when the column is absent,
#' so it is safe to call on a panel built with `include_smd = FALSE` and on a
#' panel restored from a cache written before the column existed.
#' @noRd
.t1_drop_numeric <- function(t1_dt) {
  if (is.null(t1_dt)) return(NULL)
  if (!"smd_numeric" %in% names(t1_dt)) return(t1_dt)
  out <- data.table::copy(t1_dt)
  data.table::set(out, j = "smd_numeric", value = NULL)
  return(out)
}


# --- main entry point --------------------------------------------------------

#' Build a Table 1 data.table from a baseline slice.
#'
#' Internal helper used by `TTEEnrollment$table1()` and the workbook writers.
#' Returns a long-format `data.table` with one row per categorical level plus
#' three rows per continuous variable, plus a leading `n` row. Optionally
#' includes an `SMD` column comparing the two strata levels.
#'
#' A continuous variable gets a mean (SD) row, then a `"Median (Q1, Q3)"` row
#' and a `"Range (min, max)"` row. `.t1_wtd_quartiles()` defines the weighted
#' quartiles. The two new rows carry an empty `Variable` cell and no SMD.
#'
#' @param data A `data.table`-like object holding the baseline rows.
#' @param vars Character vector of variable names to summarise.
#' @param strata Character(1), name of a logical / 0-1 / two-level categorical
#'   column splitting rows into the two arms.
#' @param weights Character(1) or NULL, name of a weight column.
#' @param include_smd Logical, whether to emit an SMD column.
#' @param show_missing Logical, whether to append `(missing X.X%)` to variable
#'   names that have any missingness in the baseline rows.
#' @param digits_num Integer, decimal places for numeric statistics
#'   (default 2).
#' @param digits_pct Integer, decimal places for percentages (default 1).
#' @param arm_labels Optional named character vector
#'   `c(comparator = "...", intervention = "...")` providing display labels for
#'   the two arm columns. When NULL, the raw strata values are used.
#' @return A `data.table` ready to write to Excel. When `include_smd = TRUE`
#'   the table carries two SMD columns: `SMD`, the display string rounded to
#'   three decimals, and `smd_numeric`, the unrounded double the string was
#'   formatted from. `smd_numeric` is a real column, not a row-parallel
#'   attribute, so it survives row subsetting, reordering, `rbindlist()` and a
#'   `qs2` round trip. Strip it with `.t1_drop_numeric()` before rendering.
#' @noRd
.swereg_table1 <- function(
  data,
  vars,
  strata,
  weights = NULL,
  include_smd = TRUE,
  show_missing = c("when_present", "always", "none"),
  digits_num = 2L,
  digits_pct = 1L,
  arm_labels = NULL
) {
  # Back-compat: accept TRUE/FALSE for older callers.
  if (isTRUE(show_missing)) show_missing <- "when_present"
  if (identical(show_missing, FALSE)) show_missing <- "none"
  show_missing <- match.arg(show_missing)
  if (!data.table::is.data.table(data)) {
    data <- data.table::as.data.table(data)
  }
  .t1_check_columns(data, vars, strata)

  weighted <- !is.null(weights)
  w_full <- .t1_weight_column(data, weights)

  strata_full <- data[[strata]]
  if (weighted) {
    has_strata <- !is.na(strata_full) & !is.na(w_full) & w_full > 0
  } else {
    has_strata <- !is.na(strata_full)
  }

  strata_levels <- .t1_strata_levels(strata_full)
  comparator_value <- strata_levels[1]
  intervention_value <- strata_levels[2]
  labels <- .t1_arm_labels(arm_labels, comparator_value, intervention_value)

  strata_chr <- as.character(strata_full)
  masks <- list(
    overall = has_strata,
    comp = has_strata & strata_chr == as.character(comparator_value),
    int = has_strata & strata_chr == as.character(intervention_value)
  )

  out_cols <- c("Variable", "Level", "Overall", labels)
  if (include_smd) out_cols <- c(out_cols, "SMD", "smd_numeric")

  ctx <- list(
    weighted = weighted,
    w_full = w_full,
    masks = masks,
    comparator_label = labels[[1L]],
    intervention_label = labels[[2L]],
    include_smd = include_smd,
    show_missing = show_missing,
    digits_num = digits_num,
    digits_pct = digits_pct
  )
  # Weighted totals (sum of weights) -- kept as the percentage denominators,
  # NOT shown as the head-count.
  ctx$total_w <- lapply(masks, function(mask) .t1_mask_weight(ctx, mask))

  rows <- .t1_head_rows(ctx)
  for (var in vars) {
    rows <- c(rows, .t1_var_rows(ctx, data[[var]], var))
  }

  out <- data.table::rbindlist(rows)
  data.table::setcolorder(out, out_cols)
  data.table::setattr(out, "swereg_type", "table1")
  data.table::setattr(out, "swereg_arm_labels", c(
    comparator = labels[[1L]],
    intervention = labels[[2L]]
  ))
  data.table::setattr(out, "class", c("swereg_table1", class(out)))
  return(out)
}


# --- helpers of .swereg_table1() ---------------------------------------------

#' Stop when the strata column or a variable is not in the data.
#' @noRd
.t1_check_columns <- function(data, vars, strata) {
  if (!strata %in% names(data)) {
    stop("strata column '", strata, "' not found in data", call. = FALSE)
  }
  missing_vars <- setdiff(vars, names(data))
  if (length(missing_vars) > 0L) {
    stop(
      "Variables not found in data: ",
      paste(missing_vars, collapse = ", "),
      call. = FALSE
    )
  }
  return(invisible(NULL))
}


#' The weight column, or NULL for an unweighted table.
#'
#' Stops when the weight column is not in the data.
#' @noRd
.t1_weight_column <- function(data, weights) {
  if (is.null(weights)) {
    return(NULL)
  }
  if (!weights %in% names(data)) {
    stop("weight column '", weights, "' not found in data", call. = FALSE)
  }
  return(data[[weights]])
}


#' The two strata levels, comparator first.
#'
#' Stops when the strata column has a number of non-missing levels other
#' than two.
#' @noRd
.t1_strata_levels <- function(strata_full) {
  strata_levels <- if (is.factor(strata_full)) {
    levels(strata_full)
  } else if (is.logical(strata_full)) {
    c("FALSE", "TRUE")
  } else {
    sort(unique(stats::na.omit(as.character(strata_full))))
  }
  if (length(strata_levels) != 2L) {
    stop(
      "strata must have exactly two non-missing levels; found: ",
      paste(strata_levels, collapse = ", "),
      call. = FALSE
    )
  }
  return(strata_levels)
}


#' The labels of the comparator and intervention columns, in that order.
#'
#' `arm_labels` gives them when it names both arms. Otherwise they are the
#' strata values.
#' @noRd
.t1_arm_labels <- function(arm_labels, comparator_value, intervention_value) {
  if (!is.null(arm_labels) && all(c("intervention", "comparator") %in%
                                   names(arm_labels))) {
    return(c(
      as.character(arm_labels[["comparator"]]),
      as.character(arm_labels[["intervention"]])
    ))
  }
  return(c(
    as.character(comparator_value),
    as.character(intervention_value)
  ))
}


#' The weighted denominator of a mask: the sum of weights, or the row count.
#' @noRd
.t1_mask_weight <- function(ctx, mask) {
  return(if (ctx$weighted) sum(ctx$w_full[mask], na.rm = TRUE) else sum(mask))
}


#' The weights of a mask, or NULL for an unweighted table.
#' @noRd
.t1_mask_w <- function(ctx, mask) {
  return(if (ctx$weighted) ctx$w_full[mask] else NULL)
}


#' One row of the table, as a list keyed by the output columns.
#' @noRd
.t1_row <- function(
  ctx,
  variable,
  level,
  overall,
  comp,
  int,
  smd = "",
  smd_numeric = NA_real_
) {
  r <- list(
    Variable = variable,
    Level = level,
    Overall = overall
  )
  r[[ctx$comparator_label]] <- comp
  r[[ctx$intervention_label]] <- int
  if (ctx$include_smd) {
    r$SMD <- smd
    # as.numeric() strips the level name that .t1_smd_categorical() carries
    # through from its named proportion vector.
    r[["smd_numeric"]] <- as.numeric(smd_numeric)
  }
  return(r)
}


#' The "N" and "Sum of weights" rows at the top of the table.
#' @noRd
.t1_head_rows <- function(ctx) {
  m <- ctx$masks
  tw <- ctx$total_w
  dn <- ctx$digits_num
  sw <- function(g) {
    return(if (ctx$weighted) .t1_fmt_n(tw[[g]], TRUE, dn) else "")
  }
  return(list(
    # "N" row: real head-count of contributing person-trials in every panel
    # -- including weighted ones, where the sum of weights would otherwise
    # masquerade as a count. Formatted as a plain integer (weighted = FALSE).
    .t1_row(
      ctx,
      variable = "N",
      level = "",
      overall = .t1_fmt_n(sum(m$overall), FALSE, dn),
      comp = .t1_fmt_n(sum(m$comp), FALSE, dn),
      int = .t1_fmt_n(sum(m$int), FALSE, dn)
    ),
    # "Sum of weights" row: the effective weighted total, populated only for
    # weighted panels. Blank in unweighted panels so all four panels keep an
    # identical row structure when written side by side.
    .t1_row(
      ctx,
      variable = "Sum of weights",
      level = "",
      overall = sw("overall"),
      comp = sw("comp"),
      int = sw("int")
    )
  ))
}


#' The rows of one variable.
#'
#' When a Missing row is emitted, percentages are over the TOTAL denominator
#' (including missing), so every level plus the Missing row sums to 100.
#' When the Missing row is suppressed, percentages are over the NON-MISSING
#' denominator within each group, so level rows alone sum to 100.
#' @noRd
.t1_var_rows <- function(ctx, x_full, var) {
  type <- .t1_var_type(x_full)
  # Overall / per-group missingness counts (used for the Missing row and
  # for the non-missing denominators when show_missing is "none").
  miss_counts <- lapply(ctx$masks, function(mask) {
    return(.t1_mask_weight(ctx, mask & is.na(x_full)))
  })
  nonmiss <- list(
    overall = ctx$total_w$overall - miss_counts$overall,
    comp = ctx$total_w$comp - miss_counts$comp,
    int = ctx$total_w$int - miss_counts$int
  )
  denom <- if (ctx$show_missing != "none") ctx$total_w else nonmiss
  has_missing <- (miss_counts$overall > 0) ||
    (miss_counts$comp > 0) ||
    (miss_counts$int > 0)
  emit_missing_row <- switch(
    ctx$show_missing,
    none = FALSE,
    when_present = has_missing,
    always = TRUE
  )
  miss_row <- if (emit_missing_row) {
    list(.t1_missing_row(ctx, miss_counts, denom))
  } else {
    list()
  }

  if (type == "continuous") {
    return(c(.t1_continuous_rows(ctx, x_full, var), miss_row))
  }
  levels_x <- if (is.factor(x_full)) {
    levels(x_full)
  } else if (is.logical(x_full)) {
    c("FALSE", "TRUE")
  } else {
    sort(unique(as.character(stats::na.omit(x_full))))
  }
  if (length(levels_x) == 0L) {
    return(list(.t1_row(ctx, var, "(no observed levels)", "", "", "")))
  }
  return(c(
    .t1_categorical_rows(ctx, x_full, var, levels_x, nonmiss, denom),
    miss_row
  ))
}


#' The Missing row of one variable.
#' @noRd
.t1_missing_row <- function(ctx, miss_counts, denom) {
  cell <- function(g) {
    return(.t1_fmt_count_pct(
      miss_counts[[g]],
      100 * miss_counts[[g]] / denom[[g]],
      ctx$weighted,
      ctx$digits_num,
      ctx$digits_pct
    ))
  }
  return(.t1_row(
    ctx,
    variable = "",
    level = "Missing",
    overall = cell("overall"),
    comp = cell("comp"),
    int = cell("int")
  ))
}


#' The mean (SD), median (Q1, Q3) and range rows of a continuous variable.
#' @noRd
.t1_continuous_rows <- function(ctx, x_full, var) {
  dn <- ctx$digits_num
  s <- lapply(ctx$masks, function(mask) {
    return(.t1_wtd_mean_sd(x_full[mask], .t1_mask_w(ctx, mask)))
  })
  smd_num <- if (ctx$include_smd) {
    .t1_smd_continuous(s$comp, s$int)
  } else {
    NA_real_
  }
  smd_val <- if (ctx$include_smd) .t1_fmt_smd(smd_num) else ""
  # Two rows after the mean (SD) row, on the rows the mean reads. Their
  # empty Variable cell keeps the variable of the mean (SD) row as the key
  # of every row of the block, the Missing row included.
  q <- lapply(ctx$masks, function(mask) {
    return(.t1_wtd_quartiles(x_full[mask], .t1_mask_w(ctx, mask)))
  })
  return(list(
    .t1_row(
      ctx,
      variable = paste0(var, " (mean (SD))"),
      level = "",
      overall = .t1_fmt_mean_sd(s$overall$mean, s$overall$sd, dn),
      comp = .t1_fmt_mean_sd(s$comp$mean, s$comp$sd, dn),
      int = .t1_fmt_mean_sd(s$int$mean, s$int$sd, dn),
      smd = smd_val,
      smd_numeric = smd_num
    ),
    .t1_row(
      ctx,
      variable = "",
      level = "Median (Q1, Q3)",
      overall = .t1_fmt_median_q(q$overall, dn),
      comp = .t1_fmt_median_q(q$comp, dn),
      int = .t1_fmt_median_q(q$int, dn)
    ),
    .t1_row(
      ctx,
      variable = "",
      level = "Range (min, max)",
      overall = .t1_fmt_range(q$overall, dn),
      comp = .t1_fmt_range(q$comp, dn),
      int = .t1_fmt_range(q$int, dn)
    )
  ))
}


#' The level rows of a categorical variable.
#' @noRd
.t1_categorical_rows <- function(ctx, x_full, var, levels_x, nonmiss, denom) {
  x_chr <- if (is.logical(x_full)) {
    ifelse(is.na(x_full), NA_character_, as.character(x_full))
  } else {
    as.character(x_full)
  }
  # Raw weighted counts per level per group.
  cts <- lapply(ctx$masks, function(mask) {
    xv <- x_chr[mask]
    wv <- if (ctx$weighted) ctx$w_full[mask] else rep(1, length(xv))
    ok <- !is.na(xv) & !is.na(wv) & wv > 0
    return(vapply(levels_x, function(lv) sum(wv[ok & xv == lv]), numeric(1)))
  })
  # SMD is always computed against non-missing props so it matches the
  # standardized definition.
  nm_props <- function(cts, nonmiss_w) {
    if (is.na(nonmiss_w) || nonmiss_w == 0) return(rep(NA_real_, length(cts)))
    return(cts / nonmiss_w)
  }
  smd_num <- if (ctx$include_smd) {
    .t1_smd_categorical(
      nm_props(cts$comp, nonmiss$comp),
      nm_props(cts$int, nonmiss$int)
    )
  } else {
    NA_real_
  }
  smd_val <- if (ctx$include_smd) .t1_fmt_smd(smd_num) else ""
  # Percentages as displayed in the table use the chosen denominator.
  cell <- function(g, j) {
    return(.t1_fmt_count_pct(
      cts[[g]][j],
      100 * cts[[g]][j] / denom[[g]],
      ctx$weighted,
      ctx$digits_num,
      ctx$digits_pct
    ))
  }
  return(lapply(seq_along(levels_x), function(j) {
    return(.t1_row(
      ctx,
      variable = if (j == 1L) var else "",
      level = levels_x[j],
      overall = cell("overall", j),
      comp = cell("comp", j),
      int = cell("int", j),
      smd = if (j == 1L) smd_val else "",
      smd_numeric = if (j == 1L) smd_num else NA_real_
    ))
  }))
}
