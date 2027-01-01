# Studies for the documents of clone-censor-weight, from one run of the stages.
# They need helper-ccw_stages.R and helper-documents.R.

# One sequential comparison, and clone-censor-weight with two, three and four arms.
ccd_plan <- local({
  plan <- NULL
  function() {
    if (is.null(plan)) {
      ids <- c("01", "02", "03", "04")
      minima <- list(NULL, c(8L, 30L), c(8L, 20L, 40L), 8L)
      enrollments <- Map(ccd_enrollment, ids, minima)
      spec <- cst_spec(unname(enrollments))
      spec$outcomes[[1L]]$name <- "Stroke"
      spec$outcomes[[2L]]$name <- "Fracture"
      spec$study$primary_result <- ccd_primary("02")
      spec$study$reporting <- list(
        comparisons = stats::setNames(as.list(rep("main", 4L)), ids),
        outcomes = c("osd_a", "osd_b")
      )
      envir <- if (testthat::is_testing()) {
        testthat::teardown_env()
      } else {
        globalenv()
      }
      plan <<- cst_run(spec, envir = envir)
    }
    return(plan)
  }
})

ccd_enrollment <- function(id, minima) {
  if (is.null(minima)) {
    return(cst_enrollment(id))
  }
  e <- cst_enrollment(id, "clone_censor_weight", minima)
  e$name <- paste("Drug X by duration", id)
  e$treatment$arms <- list(
    intervention = "Start drug X",
    comparator = "Never drug X"
  )
  for (k in seq_along(minima)) {
    e$treatment$regimes[[k]]$name <- paste("At least", minima[k], "weeks")
  }
  return(e)
}

ccd_primary <- function(id, weeks = 52L) {
  return(list(
    enrollment = id,
    outcome = "osd_a",
    weeks = weeks,
    estimand = "pp"
  ))
}

# The study with these comparisons and follow-ups only. `threshold` also changes
# the stored rule, so the decisions stay as they are.
ccd_study <- function(ids, weeks = c(26L, 52L), threshold = 0) {
  plan <- ccd_plan()$clone()
  spec <- plan$spec
  spec$enrollments <- Filter(
    function(e) return(as.character(e$id) %in% ids),
    spec$enrollments
  )
  spec$follow_up <- Filter(
    function(f) return(f$weeks %in% weeks),
    spec$follow_up
  )
  # The rule excluded a condition in s1, so the counts have it.
  spec$rare_condition_rule$decided_by <- ids[1L]
  spec$min_expected_events_per_arm_per_year <- threshold
  first <- if (length(ids) > 1L) ids[2L] else ids
  spec$study$primary_result <- ccd_primary(first, max(weeks))
  spec$study$reporting$comparisons <- stats::setNames(
    as.list(rep("main", length(ids))),
    ids
  )
  plan$spec <- spec
  decision <- data.table::copy(plan$sparse_decision)
  data.table::set(decision, j = "decided_by", value = ids[1L])
  plan$sparse_decision <- decision
  plan$sparse_rule_hash <- .tte_sparse_rule_hash(spec$rare_condition_rule)
  # The part-year takes its decision from the next whole year.
  horizon <- if (max(weeks) < 52L) 52L else 104L
  spec$feasibility_follow_up_weeks <- horizon
  plan$spec <- spec
  keep <- plan$ett$enrollment_id %in%
    ids &
    plan$ett$follow_up %in% c(weeks, horizon)
  ett <- plan$ett[which(keep)]
  data.table::set(
    ett,
    j = "feasibility_horizon",
    value = ett$follow_up == horizon
  )
  plan$ett <- ett
  plan$results_ett <- lapply(
    plan$results_ett[names(plan$results_ett) %in% plan$ett$ett_id],
    ccd_threshold,
    threshold
  )
  plan$results_enrollment <- plan$results_enrollment[ids]
  plan$enrollment_counts <- plan$enrollment_counts[ids]
  return(tte_stamp_stages(plan))
}

ccd_threshold <- function(res, threshold) {
  set <- function(record) {
    if (!is.null(record$rule)) {
      record$rule$min_expected_events <- threshold
    }
    return(record)
  }
  if (!is.null(res$horizon_ccw)) {
    res$horizon_ccw <- lapply(res$horizon_ccw, function(records) {
      return(lapply(records, set))
    })
  }
  for (slot in c("horizon_pp", "horizon_itt")) {
    if (!is.null(res[[slot]])) {
      res[[slot]] <- set(res[[slot]])
    }
  }
  return(res)
}

# The three-arm study, where the rule withholds the longest arm.
ccd_withheld <- function(plan = ccd_study("02", threshold = 5)) {
  own <- Filter(function(r) return(!is.null(r$horizon_ccw)), plan$results_ett)
  for (id in names(own)) {
    for (analysis in c("all_periods", "full_follow_up")) {
      record <- plan$results_ett[[id]]$horizon_ccw[[analysis]]$min30
      record$withheld <- TRUE
      record$reportable_weeks <- 0
      record$status <- paste0(.HORIZON_STATUS_PREFIX, ": test")
      record$max_passing_cut <- NA_real_
      record$by_year$reportable <- FALSE
      record$by_year$max_passing_cut <- NA_real_
      plan$results_ett[[id]]$horizon_ccw[[analysis]]$min30 <- record
    }
  }
  plan$results_ett <- .s3_apply_ccw_rule(
    plan$results_ett,
    names(plan$results_ett),
    plan$ett
  )
  return(plan)
}

# The result of the feasibility step that the stored s3 results hold.
ccd_feasibility <- function(plan) {
  plan <- plan$clone()
  own <- Filter(function(r) return(!is.null(r$horizon_ccw)), plan$results_ett)
  records <- lapply(plan$results_ett, function(r) {
    if (is.null(r$horizon_ccw)) {
      return(list(pp = r$horizon_pp, itt = r$horizon_itt))
    }
    return(list(ccw = r$horizon_ccw))
  })
  plan$feasibility <- list(
    records = records,
    persons = .tte_ccw_persons_of(plan, own),
    swereg_version = "99.1.2",
    computed_at = as.POSIXct("2026-03-05 12:00:00")
  )
  return(plan)
}

# The studies that differ in design, arms, follow-up and decisions.
ccd_studies <- function() {
  return(list(
    two_arms = ccd_study("04"),
    four_arms = ccd_study("03"),
    mixed = ccd_study(c("01", "02", "03", "04")),
    withheld = ccd_withheld(),
    no_second = ccd_study("02", weeks = 26L)
  ))
}

# One document as lines, without the empty ones.
ccd_text <- function(plan, doc, stage = "results") {
  return(doc_lines(paste0(doc, "_autogenerated"), plan, stage))
}
