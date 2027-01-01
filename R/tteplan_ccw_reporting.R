# Clone-censor-weight in the protocol table and in the TARGET checklist. The
# sentences are in inst/templates/paragraphs.md.

# The protocol table ----------------------------------------------------------

# One line for each arm, in the specification cell.
.protocol_ccw_arms <- function(ctx) {
  arms <- ctx$ccw_arms
  if (is.null(arms)) {
    return(NULL)
  }
  minima <- arms[!arms$reference]
  names <- mapply(.doc_ccw_arm_name, minima$arm_name, minima$min_weeks)
  return(paste0("Duration arm: ", unname(names)))
}

# A paragraph that the sequential design does not have.
.protocol_ccw_only <- function(ctx, name) {
  return(if (!is.null(ctx$ccw_arms)) .doc_paragraph(name))
}

# The contrasts, in the emulation cell.
.protocol_ccw_contrasts <- function(ctx) {
  arms <- ctx$ccw_arms
  pairs <- utils::combn(nrow(arms), 2L)
  return(c(
    paste("Estimand:", .TTE_ESTIMANDS[["pp"]]),
    paste0(
      "Contrast: ",
      arms$arm_name[pairs[2L, ]],
      " versus ",
      arms$arm_name[pairs[1L, ]],
      ifelse(pairs[1L, ] == 1L, "", " (secondary)")
    )
  ))
}

.protocol_ccw_follow_up <- function(ctx) {
  same <- if (nrow(ctx$ccw_arms) > 2L) {
    ctx$ccw_arms$min_weeks[2L] - as.integer(ctx$period_width)
  } else {
    0L
  }
  return(c(
    .doc_paragraph("protocol_ccw_follow_up"),
    .doc_paragraph("ccw_deviation"),
    if (same > 0L) {
      .doc_paragraph(
        "ccw_same_strategy",
        same_until = paste("week", same, "of follow-up")
      )
    },
    .doc_paragraph("ccw_late_any"),
    .doc_paragraph("ccw_second")
  ))
}

.protocol_ccw_weights <- function() {
  return(c(
    .doc_paragraph("ccw_weights"),
    .doc_paragraph("ccw_models", confounders = "confounders"),
    .doc_paragraph("ccw_model_details")
  ))
}

# What the rule adds for this design. Nothing without a threshold.
.protocol_ccw_rule <- function(spec, ctx) {
  if (spec[["min_expected_events_per_arm_per_year"]] == 0) {
    return(NULL)
  }
  return(.protocol_ccw_only(ctx, "ccw_rule"))
}

# The TARGET checklist --------------------------------------------------------

#' The text of one checklist item, by design
#'
#' @param plan A `TTEPlan`.
#' @param sequential,ccw Character vectors, one element per line. R evaluates each
#'   of them only when the plan has the design.
#' @return Character(1), or `NULL` without text. In a plan with both designs, each
#'   text follows a line that names its enrollments.
#' @noRd
.target_by_design <- function(plan, sequential = NULL, ccw = NULL) {
  ids <- vapply(
    plan$spec$enrollments,
    function(e) return(as.character(e$id)),
    ""
  )
  is_ccw <- vapply(
    ids,
    function(id) return(.tte_is_ccw_enrollment(plan$spec, id)),
    NA
  )
  head <- function(design, own) {
    return(paste0(
      .DOC_DESIGNS[[design]],
      if (sum(own) == 1L) " (enrollment " else " (enrollments ",
      paste0("'", ids[own], "'", collapse = ", "),
      "):"
    ))
  }
  mixed <- any(is_ccw) && !all(is_ccw)
  part <- function(design, own, text) {
    if (!any(own) || length(text) == 0L) {
      return(NULL)
    }
    return(c(if (mixed) head(design, own), text))
  }
  parts <- c(part("sequential", !is_ccw, sequential), part("ccw", is_ccw, ccw))
  return(if (length(parts) > 0L) paste(parts, collapse = "\n"))
}

# Text for both designs, and then lines for clone-censor-weight.
.target_with_ccw <- function(plan, text, ccw) {
  return(paste(c(text, .target_by_design(plan, ccw = ccw)), collapse = "\n"))
}

# Sentences on clone-censor-weight in the past tense, as one line.
.target_ccw <- function(..., values = list(), spec = NULL) {
  text <- vapply(
    c(...),
    function(name) {
      arguments <- c(list(name, spec, tense = "past"), values)
      return(do.call(.doc_paragraph_death, arguments))
    },
    ""
  )
  return(paste(text, collapse = " "))
}

# The arms of each clone-censor-weight enrollment, for item 6b.
.target_ccw_arms <- function(plan) {
  ids <- .target_ccw_ids(plan)
  return(vapply(
    ids,
    function(id) {
      return(paste0(
        "Enrollment '",
        id,
        "', arms: ",
        .doc_ccw_arm_text(.tte_ccw_arms(plan$spec, id)),
        "."
      ))
    },
    "",
    USE.NAMES = FALSE
  ))
}

.target_ccw_ids <- function(plan) {
  ids <- vapply(
    plan$spec$enrollments,
    function(e) return(as.character(e$id)),
    ""
  )
  return(Filter(
    function(id) return(.tte_is_ccw_enrollment(plan$spec, id)),
    ids
  ))
}

# Has a clone-censor-weight enrollment two or more duration arms?
.target_ccw_durations <- function(plan) {
  return(any(vapply(
    .target_ccw_ids(plan),
    function(id) return(nrow(.tte_ccw_arms(plan$spec, id)) > 2L),
    NA
  )))
}

# Item 6d: when a person leaves an arm, and whom the late risks describe.
.target_ccw_follow_up <- function(plan) {
  spec <- plan$spec
  ctx <- list(spec = spec, comparison = .osf_comparison_numbers(spec))
  same <- .doc_ccw_same_until(ctx)
  return(c(
    .target_ccw("ccw_target_follow_up", "ccw_deviation"),
    if (nzchar(same)) {
      .target_ccw("ccw_same_strategy", values = list(same_until = same))
    },
    .target_ccw("ccw_late_any", "ccw_second")
  ))
}

# Item 6f.
.target_ccw_contrasts <- function(plan) {
  return(.target_ccw(
    "ccw_estimand",
    "ccw_effects",
    if (.target_ccw_durations(plan)) "ccw_secondary",
    values = list(denominator = .doc_count(.DOC_DENOMINATOR)),
    spec = plan$spec
  ))
}

# Item 6h.
.target_ccw_analysis <- function(plan) {
  spec <- plan$spec
  on <- spec[["min_expected_events_per_arm_per_year"]] > 0
  return(paste(
    .target_ccw(
      "target_treatment",
      "ccw_weights",
      "ccw_models",
      "ccw_model_details",
      "osf_ccw_time_terms",
      "ccw_truncation",
      "ccw_target_effect",
      "target_risk",
      "ccw_target_interval",
      "ccw_bootstrap",
      values = list(
        confounders = "confounders",
        conf_level = format(100 * .s3_conf_level(spec)),
        n_boot = .S3_RD_N_BOOT
      ),
      spec = spec
    ),
    .plan_horizon_rule_text(spec, ccw = TRUE),
    if (on) .target_ccw("ccw_rule") else ""
  ))
}

# Item 8: the persons, the person-trials and the reasons to leave each arm, after
# s3.
.target_ccw_flow <- function(plan) {
  leaving <- .acc_ccw_leaving(plan)
  if (is.null(leaving)) {
    return(NULL)
  }
  lines <- lapply(.target_ccw_ids(plan), function(id) {
    x <- .tte_ccw_flow_rows(leaving, plan$spec, id)
    if (is.null(x)) {
      return(NULL)
    }
    arms <- vapply(
      unique(x$arm),
      function(a) {
        rows <- which(x$arm == a & !is.na(x$n_arm))
        own <- x[rows]
        counts <- paste0(own$label, " ", .doc_count(own$n_arm))
        return(paste0(
          "  ",
          own$arm_name[1L],
          ": ",
          paste(counts, collapse = "; ")
        ))
      },
      ""
    )
    return(c(
      paste0(
        "Enrollment '",
        id,
        "', each arm (",
        x$detail[1L],
        "). All counts after the persons are person-trials:"
      ),
      arms
    ))
  })
  return(unlist(lines))
}
