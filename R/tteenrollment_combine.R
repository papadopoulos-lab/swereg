# =============================================================================
# S3 method: summary.TTEEnrollment
# =============================================================================

#' @export
summary.TTEEnrollment <- function(object, ..., pretty = FALSE) {
  return(object$summary(pretty = pretty))
}


# =============================================================================
# Standalone helpers (operate on lists of trials/results)
# =============================================================================

#' Combine multiple enrollment objects
#'
#' Combines multiple [TTEEnrollment] objects by row-binding their data. Used for
#' batched processing where data is too large to fit in memory at once.
#'
#' @param trials A list of [TTEEnrollment] objects to combine.
#'
#' @return A new [TTEEnrollment] object with combined data.
#'
#' @details
#' All trials must have the same design and data_level. The combined trial inherits:
#' - The design and data_level from the first trial
#' - The intersection of steps_completed from all trials
#' - The union of weight_cols from all trials
#' - `$confounders_before_time_zero` of all trials, row-bound
#' - `$split_report`, added up over the trials
#'
#' @examples
#' \dontrun{
#' trials <- lapply(files, function(f) {
#'   TTEEnrollment$new(load_data(f), design, ratio = 2)
#' })
#' combined <- tteenrollment_rbind(trials)
#' combined$s2_ipw()
#' }
#'
#' @family tte_methods
#' @export
tteenrollment_rbind <- function(trials) {
  data_level <- .tteenrollment_rbind_data_level(trials)

  design <- trials[[1]]$design

  combined_data <- data.table::rbindlist(
    lapply(trials, function(t) t$data),
    use.names = TRUE,
    fill = TRUE
  )

  steps <- trials[[1]]$steps_completed
  for (t in trials[-1]) {
    steps <- intersect(steps, t$steps_completed)
  }

  weight_cols <- unique(unlist(lapply(trials, function(t) t$weight_cols)))

  estimands <- .tteenrollment_rbind_estimands(trials)

  result <- TTEEnrollment$new(
    data = combined_data,
    design = design,
    data_level = data_level,
    steps_completed = steps,
    weight_cols = weight_cols
  )
  before_zero <- Filter(
    Negate(is.null),
    lapply(trials, function(t) t[["confounders_before_time_zero"]])
  )
  if (length(before_zero) > 0L) {
    result$confounders_before_time_zero <- data.table::rbindlist(
      before_zero,
      use.names = TRUE
    )
  }
  result$split_report <- .tte_add_split_reports(
    lapply(trials, function(t) t[["split_report"]])
  )
  if (length(estimands) == 1L) {
    result$estimand <- estimands[[1]]
  }
  return(result)
}


#' Check the trials of `tteenrollment_rbind()` and give their data level
#'
#' @param trials The argument `trials` of `tteenrollment_rbind()`.
#' @return The `data_level` of the first trial. It stops when `trials` is not
#'   a non-empty list of `TTEEnrollment` objects with one data level.
#' @noRd
.tteenrollment_rbind_data_level <- function(trials) {
  if (!is.list(trials) || length(trials) == 0) {
    stop("trials must be a non-empty list", call. = FALSE)
  }

  for (i in seq_along(trials)) {
    if (!inherits(trials[[i]], "TTEEnrollment")) {
      stop("All elements must be TTEEnrollment objects", call. = FALSE)
    }
  }

  data_level <- trials[[1]]$data_level
  for (i in seq_along(trials)[-1]) {
    if (trials[[i]]$data_level != data_level) {
      stop(
        "All trials must have the same data_level.\n",
        "First trial: '",
        data_level,
        "', trial ",
        i,
        ": '",
        trials[[i]]$data_level,
        "'",
        call. = FALSE
      )
    }
  }
  return(data_level)
}


#' The estimand tags of the trials of `tteenrollment_rbind()`
#'
#' @param trials The argument `trials` of `tteenrollment_rbind()`.
#' @return A list of the distinct non-`NULL` estimand tags, of length 0 or 1.
#'   It stops when the trials carry more than one tag.
#' @noRd
.tteenrollment_rbind_estimands <- function(trials) {
  # Preserve the estimand tag (set by s4_prepare_for_analysis). Without this,
  # a combined ITT object would lose its tag and the subgroup check would
  # block its valid IPW-only weight. Combining different estimands is an error;
  # NULL (unprepared, the usual pre-s4 rbind case) is fine.
  estimands <- unique(Filter(
    Negate(is.null),
    lapply(trials, function(t) t$estimand)
  ))
  if (length(estimands) > 1L) {
    stop(
      "Cannot rbind TTEEnrollment objects with different estimands: ",
      paste(unlist(estimands), collapse = ", "),
      call. = FALSE
    )
  }
  return(estimands)
}


#' Combine and format multiple rates outputs into a publication-ready table
#'
#' @param results Named list of per-ETT result lists.
#' @param slot Character scalar: name of the slot with `$rates()` output.
#' @param descriptions Optional named character vector mapping ett_id to descriptions.
#'
#' @return A data.table in wide format.
#'
#' @family tte_methods
#' @export
tteenrollment_rates_combine <- function(results, slot, descriptions = NULL) {
  ett_id <- arm <- events_weighted <- py_weighted <- rate_per_100000py <- description <- NULL
  rates_list <- lapply(results, `[[`, slot)

  first_non_null <- Find(Negate(is.null), rates_list)
  treatment_col <- attr(first_non_null, "treatment_var")
  if (is.null(treatment_col)) {
    stop(
      "results$*$",
      slot,
      " must be $rates() outputs (missing 'treatment_var' attribute)",
      call. = FALSE
    )
  }

  # A rates table stored before 27.2.0 has no `events_unweighted` and
  # `py_unweighted`. `fill = TRUE` lets it sit beside a newer one, and its
  # missing cells are `NA`.
  dt <- rbindlist(rates_list, idcol = "ett_id", fill = TRUE)
  dt[, arm := fifelse(get(treatment_col), "Intervention", "Comparator")]
  dt[, (treatment_col) := NULL]

  dt[, `:=`(
    events_weighted = format(round(events_weighted, 1), nsmall = 1),
    py_weighted = format(
      round(py_weighted, 0),
      big.mark = ",",
      scientific = FALSE
    ),
    rate_per_100000py = format(round(rate_per_100000py, 1), nsmall = 1)
  )]

  if (!is.null(descriptions)) {
    dt[, description := descriptions[ett_id]]
    cast_formula <- stats::as.formula("ett_id + description ~ arm")
  } else {
    cast_formula <- stats::as.formula("ett_id ~ arm")
  }

  return(dcast(
    dt,
    cast_formula,
    value.var = c("events_weighted", "py_weighted", "rate_per_100000py")
  ))
}


#' Impute missing confounders by sampling from observed values
#'
#' Thin standalone wrapper that delegates to `trial$s1_impute_confounders()`.
#' Exists as a standalone function so it can be used as the default
#' `impute_fn` callback in `$s1_generate_enrollments_and_ipw()`.
#'
#' @param trial A [TTEEnrollment] object.
#' @param confounder_vars Character vector of confounder column names to impute.
#' @param seed Integer seed for reproducibility (default: 4L).
#' @return The modified [TTEEnrollment] object (invisibly).
#' @export
tteenrollment_impute_confounders <- function(
  trial,
  confounder_vars,
  seed = 4L
) {
  trial$s1_impute_confounders(confounder_vars, seed)
  return(invisible(trial))
}
