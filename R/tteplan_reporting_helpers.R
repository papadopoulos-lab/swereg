# Helpers for TTEPlan reporting. They state the censoring-model settings of
# item 6h of the TARGET checklist and the rule clause of a checklist criterion
# line. The file also holds the stored-results diagnostic.
#
# `.plan_results_summary()` holds the whole body of `TTEPlan$results_summary()`.
# The method in `R/r6_tteplan_results.R` is a one-call delegate to it.

#' The censoring-model settings that s3 stored beside each ETT result
#'
#' s2 records `estimate_ipcw_pp_with_gam` and
#' `estimate_ipcw_pp_separately_by_treatment` on each per-protocol analysis
#' file. s3 carries them into `results_ett[[ett_id]]$ipcw_pp_options`. The
#' settings describe how a result was computed, and no accessor returns them.
#'
#' @param plan A `TTEPlan`.
#' @return A list named by ETT, one element per stored result. An element is
#'   `NULL` for a result whose analysis file carries no record of the
#'   settings.
#' @noRd
.plan_ipcw_pp_options <- function(plan) {
  return(lapply(plan$results_ett, function(r) r[["ipcw_pp_options"]]))
}

#' The censoring-model settings that item 6h of the TARGET checklist states
#'
#' Each setting gets one sentence, and the sentence names the ETTs of each
#' value when the ETTs differ.
#'
#' A result has no record when its analysis file carries none. Its setting
#' reads `not recorded`, never the
#' default, because the default does not show what s2 used.
#'
#' @param opts The list `.plan_ipcw_pp_options()` returns.
#' @return A named character vector with the elements `by_arm` and `gam`.
#'   Each element is empty or holds sentences that end in a space.
#' @param arguments Include the names and values of the s2 arguments.
#' @noRd
.target_6h_ipcw_settings <- function(opts, arguments = TRUE) {
  if (length(opts) == 0L) {
    return(c(
      by_arm = paste0(
        "No ETT holds a stored s3 result, so this item does not state the ",
        "settings of the censoring models. "
      ),
      gam = ""
    ))
  }
  return(c(
    by_arm = .target_6h_setting_sentence(
      .target_6h_read_setting(opts, "estimate_ipcw_pp_separately_by_treatment"),
      if (arguments) "estimate_ipcw_pp_separately_by_treatment",
      "The censoring models were specified",
      c("separately in each arm", "once on both arms pooled"),
      if (arguments) {
        "The choice of separate or pooled censoring models"
      } else {
        "The pooling of the arms"
      }
    ),
    gam = .target_6h_setting_sentence(
      .target_6h_read_setting(opts, "estimate_ipcw_pp_with_gam"),
      if (arguments) "estimate_ipcw_pp_with_gam",
      "The loss and deviation models were specified as",
      c("generalized additive models", "generalized linear models"),
      if (arguments) {
        "The type of model for loss and deviation"
      } else {
        "The model type"
      }
    )
  ))
}

#' Read one stored s2 setting of each ETT
#'
#' @param opts The list `.plan_ipcw_pp_options()` returns.
#' @param key The name of the setting.
#' @return A logical vector named by ETT. `NA` marks an ETT whose result holds
#'   no record of the setting.
#' @noRd
.target_6h_read_setting <- function(opts, key) {
  return(vapply(
    names(opts),
    function(id) {
      v <- opts[[id]][[key]]
      if (is.logical(v) && length(v) == 1L) {
        return(v)
      }
      return(NA)
    },
    logical(1)
  ))
}

#' The clause that names the ETTs of one setting value
#'
#' @param ids Character vector of ETT ids.
#' @return `" for ETT a"`, `" for ETTs a and b"` or `" for ETTs a, b and c"`.
#' @noRd
.target_6h_for_etts <- function(ids) {
  n <- length(ids)
  if (n == 1L) {
    return(paste0(" for ETT ", ids))
  }
  return(paste0(
    " for ETTs ",
    paste(ids[-n], collapse = ", "),
    " and ",
    ids[n]
  ))
}

#' The item 6h sentences for one s2 setting
#'
#' The sentence names the ETTs of each value only when the ETTs differ.
#'
#' @param vals A logical vector named by ETT, from
#'   `.target_6h_read_setting()`.
#' @param arg The name of the s2 argument.
#' @param lead The words before the value.
#' @param phrases Character(2), the words for `TRUE` and for `FALSE`.
#' @param unknown The subject of the sentence for an ETT without a record.
#' @return A character scalar of sentences that end in a space.
#' @noRd
.target_6h_setting_sentence <- function(vals, arg, lead, phrases, unknown) {
  mixed <- length(unique(vals)) > 1L
  known <- !is.na(vals)
  parts <- character(0)
  for (i in 1:2) {
    v <- c(TRUE, FALSE)[i]
    hit <- names(vals)[known & vals == v]
    if (length(hit) > 0L) {
      parts <- c(
        parts,
        paste0(
          phrases[i],
          if (!is.null(arg)) paste0(" (", arg, " = ", v, ")"),
          if (mixed) .target_6h_for_etts(hit)
        )
      )
    }
  }
  out <- ""
  if (length(parts) > 0L) {
    out <- paste0(lead, " ", paste(parts, collapse = ", and "), ". ")
  }
  if (any(!known)) {
    out <- paste0(
      out,
      unknown,
      if (!is.null(arg)) paste0(" (", arg, ")"),
      " was not recorded",
      if (mixed) .target_6h_for_etts(names(vals)[!known]),
      ". "
    )
  }
  return(out)
}


#' Settings of the reported ETTs, including those awaiting s3
#'
#' An existing result with a missing option stays unknown. An ETT without
#' a result uses the settings of its current s2 run.
#' @noRd
.report_ipcw_options <- function(plan, ids = .sequential_ett_ids(plan)) {
  fitted <- .plan_ipcw_pp_options(plan)
  ett <- plan$ett
  recorded <- attr(ett, "ipcw_pp_options", exact = TRUE)
  current <- .tte_s2_run_of(ett) %in%
    recorded$s2_run_id &
    ett$s1_run_id %in% plan$s1_run_id
  return(lapply(stats::setNames(as.character(ids), ids), function(id) {
    if (id %in% names(fitted)) {
      return(fitted[[id]])
    }
    if (id %in% ett$ett_id[current]) {
      return(recorded$options)
    }
    return(NULL)
  }))
}

# The reported ETTs of the sequential design. The settings of its censoring
# models do not apply to clone-censor-weight.
.sequential_ett_ids <- function(plan) {
  ett <- .plan_ett_reported(plan)
  if (is.null(plan$spec)) {
    return(ett$ett_id)
  }
  return(ett$ett_id[!.tte_ett_is_ccw(ett, plan$spec)])
}

#' A new spec, or a plan before the current s2
#' @noRd
.doc_before_s2 <- function(plan) {
  ett <- plan$ett
  current <- !is.na(.tte_s2_run_of(ett)) & ett$s1_run_id %in% plan$s1_run_id
  return(
    !any(current) &&
      !length(.plan_ipcw_pp_options(plan)) &&
      is.null(plan$feasibility)
  )
}

#' The planned or recorded censoring settings
#' @noRd
.doc_ipcw_settings <- function(
  plan = NULL,
  ids = .sequential_ett_ids(plan)
) {
  opts <- .report_ipcw_options(plan, ids)
  if (.doc_before_s2(plan)) {
    defaults <- formals(
      TTEPlan$public_methods$s2_generate_analysis_files_and_ipcw_pp
    )
    return(.doc_paragraph(
      "planned_censoring",
      arms = if (defaults$estimate_ipcw_pp_separately_by_treatment) {
        "separately in each arm"
      } else {
        "once on both arms pooled"
      },
      models = if (defaults$estimate_ipcw_pp_with_gam) {
        "generalized additive models"
      } else {
        "generalized linear models"
      }
    ))
  }
  return(trimws(paste0(
    .target_6h_ipcw_settings(opts, arguments = FALSE),
    collapse = ""
  )))
}

#' Whether one result slot holds a result, a failure or nothing
#'
#' @param value The slot.
#' @param reason Logical(1). `TRUE` adds the stored reason of a failure.
#' @return Character(1), `"OK"`, `"SKIP"` or `"NULL"`.
#' @noRd
.plan_slot_status <- function(value, reason = FALSE) {
  if (is.null(value)) {
    return("NULL")
  }
  if (!isTRUE(value$skipped)) {
    return("OK")
  }
  return(if (reason) paste0("SKIP: ", value$reason) else "SKIP")
}


#' Print the stored-results diagnostic
#'
#' The body of `TTEPlan$results_summary()`. It reports on the CACHE and
#' never on a number.
#'
#' @param plan A `TTEPlan`.
#' @return The plan, invisibly.
#' @noRd
.plan_results_summary <- function(plan) {
  if (is.null(plan$results_ett) || length(plan$results_ett) == 0L) {
    cat("No ETT results stored. Run $s3_analyze() first.\n")
    return(invisible(plan))
  }

  # A feasibility-horizon ETT gets no row, as in `$get_estimates()`.
  feasibility_ids <- .plan_ett_feasibility_ids(plan)
  rows <- lapply(names(plan$results_ett), function(ett_id) {
    if (ett_id %in% feasibility_ids) {
      return(NULL)
    }
    r <- plan$results_ett[[ett_id]]
    n_events <- if (!is.null(r$summary)) r$summary$n_events else NA
    return(data.table::data.table(
      enrollment = r$enrollment_id,
      ett_id = ett_id,
      description = r$description,
      n_events = n_events,
      rates = .plan_slot_status(r$rates_pp_trunc),
      rd = .plan_slot_status(
        r$rd_pp_trunc %||% r$ccw$contrasts,
        reason = TRUE
      )
    ))
  })
  dt <- data.table::rbindlist(rows)
  print(dt, nrows = Inf)

  # Enrollment summary
  if (!is.null(plan$results_enrollment)) {
    cat(sprintf(
      "\nEnrollment results: %d/%d computed\n",
      length(plan$results_enrollment),
      length(unique(plan$ett$enrollment_id))
    ))
  }
  return(invisible(plan))
}


#' The rule clause the TARGET checklist appends to one criterion line
#'
#' The checklist is manuscript prose, so a washout of type `no_prior_value` or
#' `only_prior_value` states what it does. A criterion that is not a washout
#' adds nothing.
#'
#' @param impl An implementation list.
#' @return A single string, empty when the implementation is not a washout.
#' @noRd
.tte_checklist_rule <- function(impl) {
  rule <- .tte_washout_prose(impl)
  if (is.null(rule)) {
    return("")
  }
  return(paste0(", rule: ", rule))
}
