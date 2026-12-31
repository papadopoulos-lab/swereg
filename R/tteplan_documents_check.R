# The rehearsal of the planned documents in s0, before any count exists.

#' Write the planned documents of a plan with stand-in counts
#'
#' Each document goes through every step of `$write_documents()` and into a
#' temporary file. Two rounds cover both answers of the two rules: every
#' candidate of the rare-condition rule excluded and every estimate withheld,
#' then none.
#'
#' @param plan A TTEPlan. It does not change.
#' @return `NULL`, invisibly. Stops at the first document that cannot be
#'   written, and names it.
#' @noRd
.doc_rehearse <- function(plan) {
  docs <- .tte_documents_of(plan, "feasibility")
  pandoc <- .tte_documents_pandoc(docs)
  dir <- tempfile("documents")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  for (strict in c(TRUE, FALSE)) {
    stand_in <- .doc_stand_in(plan, strict)
    for (doc in docs) {
      tryCatch(
        .tte_document_build(stand_in, doc, "feasibility", pandoc, dir),
        error = function(e) {
          stop(
            "The document ",
            doc,
            " cannot be written: ",
            conditionMessage(e),
            call. = FALSE
          )
        }
      )
    }
  }
  return(invisible(NULL))
}


#' A copy of a plan with invented counts and decisions
#'
#' @param plan A TTEPlan.
#' @param strict Logical(1). `TRUE` when both rules act on everything.
#' @return A TTEPlan with the fields that the planned documents read.
#' @noRd
.doc_stand_in <- function(plan, strict) {
  out <- plan$clone()
  out$ett <- data.table::copy(plan$ett)
  out$results_ett <- NULL
  out$results_enrollment <- NULL
  out$sparse_decision <- .doc_stand_in_decision(plan$spec, strict)
  out$sparse_rule_hash <- .tte_sparse_rule_hash(
    plan$spec[["rare_condition_rule"]]
  )
  out$s1_run_id <- paste0(.tte_s1_run_basis(out), ":documents")
  ids <- names(.osf_comparison_numbers(plan$spec))
  out$enrollment_counts <- lapply(stats::setNames(nm = ids), function(id) {
    return(.doc_stand_in_counts(out, id))
  })
  k <- plan$spec[["min_expected_events_per_arm_per_year"]]
  records <- lapply(seq_len(nrow(out$ett)), function(i) {
    weeks <- as.numeric(out$ett$follow_up[i])
    rec <- list(
      rule = list(min_expected_events = k),
      follow_up = weeks,
      reportable_weeks = if (strict) 0 else weeks,
      withheld = strict,
      exempt = .tte_enrollment_rule_exempt(
        plan$spec,
        as.character(out$ett$enrollment_id[i])
      )
    )
    arms <- .tte_ccw_arms(plan$spec, out$ett$enrollment_id[i])
    if (!is.null(arms)) {
      return(list(ccw = .doc_stand_in_ccw(rec, arms)))
    }
    return(list(pp = rec, itt = rec))
  })
  names(records) <- out$ett$ett_id
  out$feasibility <- list(
    records = records,
    swereg_version = as.character(utils::packageVersion("swereg")),
    computed_at = Sys.time()
  )
  return(out)
}


# The record `rec` for each analysis and contrast of clone-censor-weight.
.doc_stand_in_ccw <- function(rec, arms) {
  pairs <- utils::combn(arms$arm, 2L)
  records <- apply(pairs, 2L, function(k) {
    return(c(list(arm = k[2L], reference = k[1L]), rec))
  })
  names(records) <- ifelse(
    pairs[1L, ] == "never",
    pairs[2L, ],
    paste(pairs[2L, ], "vs", pairs[1L, ])
  )
  return(lapply(.TTE_CCW_ANALYSES, function(a) return(records)))
}


# The decision of the rare-condition rule on every candidate, or NULL.
.doc_stand_in_decision <- function(spec, strict) {
  rule <- spec[["rare_condition_rule"]]
  if (is.null(rule)) {
    return(NULL)
  }
  variable <- vapply(
    spec$confounders,
    function(conf) return(as.character(conf$implementation$variable)),
    ""
  )
  name <- vapply(
    spec$confounders,
    function(conf) {
      return(as.character(conf$name %||% conf$implementation$variable))
    },
    ""
  )
  candidates <- as.character(rule$candidates)
  return(data.table::data.table(
    variable = candidates,
    label = name[match(candidates, variable)],
    threshold = as.integer(rule$min_n),
    decided_by = paste(rule$decided_by, collapse = ", "),
    decision = if (strict) "excluded" else "adjusted"
  ))
}


# Every step that s1 can count for one comparison, with a count of one.
.doc_stand_in_counts <- function(plan, eid) {
  spec <- plan$spec
  enr <- .criterion_find_enrollment(spec, eid)
  exclusions <- lapply(
    .criterion_spec_cores(.criterion_exclusion_specs(spec, enr)),
    function(core) return(core$column)
  )
  steps <- unique(c(
    "before_exclusions",
    "eligible_valid_treatment",
    .tte_inclusion_step_names(spec, enr),
    unlist(exclusions),
    .tte_sparse_exclusions(plan)$criterion,
    "landmark_candidates",
    "landmark_observed",
    "landmark_event_free"
  ))
  return(list(
    attrition = data.table::data.table(
      enrollment_period_id = NA_integer_,
      criterion = steps,
      n_persons = 1,
      n_person_trials = 2,
      n_intervention = 1,
      n_comparator = 1
    ),
    matching = data.table::data.table(
      enrollment_period_id = 1L,
      n_intervention_total = 1,
      n_comparator_total = 1,
      n_intervention_enrolled = 1,
      n_comparator_enrolled = 1
    )
  ))
}
