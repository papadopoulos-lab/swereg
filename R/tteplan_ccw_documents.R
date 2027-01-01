# Clone-censor-weight in the study documents. The sentences are in
# inst/templates/paragraphs.md, and their names start with `ccw_`. This file
# chooses the parts of a design and gives their values.

# The names of the designs, as a document that has both shows them.
.DOC_DESIGNS <- c(
  sequential = "Sequential design",
  ccw = "Clone-censor-weight"
)

#' The parts of a document that depend on the design
#'
#' A study with one design shows the text of that design without a label. With
#' both designs, `.doc_fill()` puts each such part in a paragraph of its own, after
#' the name of its design.
#'
#' @param ctx The context of `.osf_doc_ctx()`.
#' @return A list by part. Each element is `FALSE`, `TRUE` or the label.
#' @noRd
.doc_design_parts <- function(ctx) {
  ccw <- names(ctx$comparison) %in% .doc_ccw_ids(ctx)
  # A text without any comparison is that of the sequential design.
  only_ccw <- any(ccw) && all(ccw)
  mixed <- any(ccw) && !all(ccw)
  show <- function(design, has) {
    if (!has) {
      return(FALSE)
    }
    return(if (mixed) .doc_design_label(design) else TRUE)
  }
  return(c(
    .doc_death_parts(ctx$spec),
    list(
      sequential = show("sequential", !only_ccw),
      ccw = show("ccw", any(ccw)),
      mixed = mixed,
      # Only the sequential design has a number needed to treat.
      nnt = !only_ccw,
      no_nnt = only_ccw
    )
  ))
}

#' The parts of a text that depend on death as the outcome
#'
#' With `death_var` as the outcome, no death is a competing event, and no death
#' without the outcome exists.
#'
#' @param spec The specification.
#' @param outcomes Character, the outcome columns that the text is about.
#' @return A list. `competing` is `TRUE` when an outcome is not death, and
#'   `no_competing` otherwise. `death` is `TRUE` when an outcome is death.
#' @noRd
.doc_death_parts <- function(spec, outcomes = .doc_outcome_columns(spec)) {
  death <- .doc_is_death(spec, outcomes)
  only <- length(death) > 0L && all(death)
  return(list(competing = !only, no_competing = only, death = any(death)))
}

.doc_outcome_columns <- function(spec) {
  return(unlist(lapply(spec$outcomes, function(o) {
    impl <- o$implementation
    return(impl[["variable_combined"]] %||% impl[["variable"]])
  })))
}

# Is each outcome column the death column of the specification?
.doc_is_death <- function(spec, outcomes) {
  return(as.character(outcomes) %in% spec[["death_var"]])
}

# A paragraph outside the templates, with its parts on death.
.doc_paragraph_death <- function(name, spec, outcomes = NULL, ...) {
  outcomes <- outcomes %||% .doc_outcome_columns(spec)
  text <- .doc_show_parts(
    .doc_paragraph(name, ...),
    .doc_death_parts(spec, outcomes)
  )
  return(trimws(text))
}

.doc_design_label <- function(design) {
  return(paste0("**", .DOC_DESIGNS[[design]], ".**"))
}

# The references of the methods template, and that of clone-censor-weight.
.doc_references <- function(template) {
  return(c(template$references, .doc_paragraph("ccw_reference")))
}

# The settings of the censoring models, which only the sequential design has.
.doc_sequential_settings <- function(plan, ett) {
  own <- ett$ett_id[!.tte_ett_is_ccw(ett, plan$spec)]
  return(if (length(own) > 0L) .doc_ipcw_settings(plan, own) else "")
}

# The clone-censor-weight comparisons of a document.
.doc_ccw_ids <- function(ctx) {
  return(Filter(
    function(id) return(.tte_is_ccw_enrollment(ctx$spec, id)),
    names(ctx$comparison)
  ))
}

#' Put a part under the name of its design
#'
#' @param text The part, one paragraph with its table or list.
#' @param label The return of `.doc_design_label()`.
#' @return Character(1), with blank lines around it.
#' @noRd
.doc_labelled <- function(text, label) {
  text <- trimws(text)
  gap <- if (startsWith(text, "|")) "\n\n" else " "
  return(paste0("\n\n", label, gap, text, "\n\n"))
}

#' The parts of clone-censor-weight that depend on the settings and the counts
#'
#' @param x The facts of `.methods_facts()`.
#' @return A list by part, as `.doc_design_parts()` has.
#' @noRd
.doc_ccw_parts <- function(x) {
  parts <- .doc_design_parts(x$ctx)
  arms <- .doc_ccw_arms(x$ctx)
  durations <- any(vapply(arms, nrow, 1L) > 2L)
  on <- x$threshold > 0
  second <- !isTRUE(x$ccw_same_periods)
  has <- list(
    ccw_same = nzchar(.doc_ccw_same_until(x$ctx)),
    ccw_late = second,
    ccw_second_same = !second,
    ccw_durations = durations,
    ccw_rule = on,
    ccw_no_subgroups = length(x$spec$subgroups) > 0L,
    ccw_withheld = on && .doc_ccw_any_withheld(x)
  )
  own <- lapply(has, function(shown) return(if (shown) parts$ccw else FALSE))
  return(c(parts, own))
}

# What the rule withholds, for a text of one design. `text` names the contrasts
# of the sequential design.
.doc_withheld_names <- function(text, only_ccw) {
  if (!only_ccw) {
    return(text)
  }
  return(sub(
    .doc_paragraph("risk_contrasts"),
    .doc_paragraph("ccw_risk_contrasts"),
    text,
    fixed = TRUE
  ))
}

# Does the rule withhold an estimate of a clone-censor-weight comparison?
.doc_ccw_any_withheld <- function(x) {
  return(any(x$withheld$enrollment_id %in% .doc_ccw_ids(x$ctx)))
}

# The arms of each clone-censor-weight comparison, by enrollment id.
.doc_ccw_arms <- function(ctx) {
  ids <- .doc_ccw_ids(ctx)
  return(lapply(
    stats::setNames(nm = ids),
    function(id) return(.tte_ccw_arms(ctx$spec, id))
  ))
}

#' The name of a duration arm, with its minimum
#'
#' @param name,weeks The name and the minimum in weeks.
#' @return `name` itself when it states the minimum.
#' @noRd
.doc_ccw_arm_name <- function(name, weeks) {
  minimum <- paste("at least", weeks, if (weeks == 1L) "week" else "weeks")
  known <- grepl(minimum, name, ignore.case = TRUE)
  return(if (known) name else paste0(name, " (", minimum, ")"))
}

# "At least 52 weeks, At least 260 weeks and Never" for one comparison.
.doc_ccw_arm_text <- function(arms, comparator = TRUE) {
  minima <- arms[!arms$reference]
  names <- mapply(.doc_ccw_arm_name, minima$arm_name, minima$min_weeks)
  own <- if (comparator) arms$arm_name[arms$reference]
  return(.osf_and(c(unname(names), own)))
}

# One list item for each clone-censor-weight comparison.
.doc_ccw_arm_list <- function(ctx) {
  arms <- .doc_ccw_arms(ctx)
  return(paste0(
    "- ",
    vapply(names(arms), function(id) return(.osf_doc_comparison(ctx, id)), ""),
    ": ",
    vapply(arms, function(a) return(.doc_escape(.doc_ccw_arm_text(a))), ""),
    ".",
    collapse = "\n"
  ))
}

#' The week until which the duration arms are the same
#'
#' @param ctx The context of `.osf_doc_ctx()`.
#' @return Character(1), such as `"week 48 of follow-up"`. `""` without two duration arms that
#'   share weeks.
#' @noRd
.doc_ccw_same_until <- function(ctx) {
  width <- as.integer(ctx$spec[["period_width"]])
  weeks <- vapply(
    .doc_ccw_arms(ctx),
    function(a) return(if (nrow(a) > 2L) a$min_weeks[2L] - width else 0L),
    1L
  )
  shown <- weeks[weeks > 0L]
  if (length(shown) == 0L) {
    return("")
  }
  if (length(unique(shown)) == 1L && length(shown) == length(weeks)) {
    return(paste("week", shown[[1L]], "of follow-up"))
  }
  return(.osf_and(vapply(
    unique(shown),
    function(w) {
      ids <- names(shown)[shown == w]
      return(paste("week", w, "of follow-up in", .doc_ccw_numbers(ctx, ids)))
    },
    ""
  )))
}

# "comparison 2" or "comparisons 2 to 4".
.doc_ccw_numbers <- function(ctx, ids) {
  return(paste(
    if (length(ids) == 1L) "comparison" else "comparisons",
    .doc_number_set(unlist(ctx$comparison[ids]))
  ))
}

#' Does the second analysis repeat the first one, in every trial of a document?
#'
#' @param plan A `TTEPlan`.
#' @param ett The reported ETTs of the document.
#' @param stage A name of `.TTE_DOCUMENT_STAGES`.
#' @return Logical(1). `FALSE` before the counts of s2 are there, and without such
#'   an ETT.
#' @noRd
.doc_ccw_same_periods <- function(plan, ett, stage) {
  own <- which(.tte_ett_is_ccw(ett, plan$spec))
  same <- vapply(
    own,
    function(i) return(.doc_ccw_repeats(plan, ett[i, ], stage)),
    NA
  )
  return(length(same) > 0L && all(same))
}

# The weeks of follow-up that each entry period allows, up to the longest of the
# study. `NULL` when no count is stored.
.doc_ccw_periods <- function(plan, e, stage) {
  persons <- if (stage == "feasibility") {
    plan$feasibility$persons[[as.character(e$enrollment_id)]]
  } else {
    plan$results_ett[[e$ett_id]]$persons_ccw
  }
  return(persons$periods$planned_end)
}

# The records of the rule for one trial, by analysis and contrast.
.doc_ccw_records <- function(plan, ett_id, stage) {
  return(
    if (stage == "feasibility") {
      plan$feasibility$records[[ett_id]]$ccw
    } else {
      plan$results_ett[[ett_id]]$horizon_ccw
    }
  )
}

# As `.exhibit_drop_same()`: the entry periods and the decisions are the same.
.doc_ccw_repeats <- function(plan, e, stage) {
  end <- .doc_ccw_periods(plan, e, stage)
  if (length(end) == 0L || any(end < e$follow_up)) {
    return(FALSE)
  }
  records <- .doc_ccw_records(plan, e$ett_id, stage)
  decided <- function(r) return(list(r$withheld, r$reportable_weeks))
  first <- lapply(records$all_periods, decided)
  return(isTRUE(all.equal(first, lapply(records$full_follow_up, decided))))
}

#' What the rule withholds of one clone-censor-weight trial
#'
#' @param plan,stage As for `.doc_withheld()`.
#' @param e One row of the ETT table.
#' @return Rows as `.doc_withheld()` has, one for each contrast and analysis. The
#'   column `estimand` names the contrast.
#' @noRd
.doc_ccw_withheld <- function(plan, e, stage) {
  records <- .doc_ccw_records(plan, e$ett_id, stage)
  if (.doc_ccw_repeats(plan, e, stage)) {
    records$full_follow_up <- NULL
  }
  records <- unlist(records, recursive = FALSE)
  if (length(records) == 0L) {
    .doc_check_record(plan, NULL, e$ett_id, e$enrollment_id, stage)
  }
  rows <- lapply(names(records), function(name) {
    rec <- records[[name]]
    .doc_check_record(plan, rec, e$ett_id, e$enrollment_id, stage)
    if (!rec$withheld || isTRUE(rec$exempt)) {
      return(NULL)
    }
    return(data.frame(
      enrollment_id = as.character(e$enrollment_id),
      outcome = e$outcome_name,
      follow_up = as.numeric(e$follow_up),
      estimand = .doc_ccw_contrast(plan$spec, e$enrollment_id, rec, name),
      reportable_weeks = rec$reportable_weeks
    ))
  })
  return(do.call(rbind, rows))
}

# "At least 52 weeks versus Never", and the entry periods of a second analysis.
.doc_ccw_contrast <- function(spec, id, record, name) {
  label <- .tte_ccw_contrast_label(spec, id, record, name)
  return(.doc_escape(sub(" vs ", " versus ", label, fixed = TRUE)))
}

#' The main estimates of one comparison, by the name in `.doc_withheld()`
#'
#' @param spec The specification.
#' @param id The enrollment id.
#' @return Character vector: the two estimands, or each duration arm against the
#'   comparator arm.
#' @noRd
.doc_main_estimates <- function(spec, id) {
  arms <- .tte_ccw_arms(spec, id)
  if (is.null(arms)) {
    return(unname(.TTE_ESTIMANDS))
  }
  return(vapply(
    arms$arm[!arms$reference],
    function(a) {
      return(.doc_ccw_contrast(
        spec,
        id,
        list(arm = a, reference = "never"),
        ""
      ))
    },
    ""
  ))
}

#' The values of the paragraphs on the design
#'
#' @param ctx The context of `.osf_doc_ctx()`.
#' @return A named character vector, for `.doc_fill()`.
#' @noRd
.doc_ccw_values <- function(ctx) {
  ccw <- .doc_ccw_ids(ctx)
  if (length(ccw) == 0L) {
    return(NULL)
  }
  coverage <- .doc_ccw_coverage()
  rest <- setdiff(names(ctx$comparison), ccw)
  return(c(
    sequential_comparisons = .doc_ccw_numbers(ctx, rest),
    ccw_comparisons = .doc_ccw_numbers(ctx, ccw),
    ccw_arm_list = .doc_ccw_arm_list(ctx),
    same_until = .doc_ccw_same_until(ctx),
    stats::setNames(as.character(coverage$value), coverage$name)
  ))
}

# The numbers of the simulations in the documents. The package does not install
# the evidence file, so `.tte_ccw_coverage()` made this table from it.
.doc_ccw_coverage <- function() {
  path <- system.file(
    "templates",
    "ccw-coverage.csv",
    package = "swereg",
    mustWork = TRUE
  )
  return(utils::read.csv(path))
}

#' The coverage that the documents and the article state
#'
#' `inst/templates/ccw-coverage.csv` holds this table. After new evidence, write it
#' again: `write.csv(.tte_ccw_coverage(readRDS("vignettes/tte-ccw-evidence.rds")),
#' "inst/templates/ccw-coverage.csv", row.names = FALSE)`. A test compares the two.
#'
#' @param evidence The list in `vignettes/tte-ccw-evidence.rds`.
#' @return A data.frame with `name` and `value`. The percentages are those of the
#'   95% intervals of the risk differences, for both kinds of weight, without the
#'   longest arm with a rare outcome.
#' @noRd
.tte_ccw_coverage <- function(evidence) {
  d <- .tte_ccw_coverage_cells(evidence)
  rare <- d$cell == "E"
  longest <- rare & d$arm == max(as.integer(d$arm[rare]))
  return(data.frame(
    name = c("coverage_sets", "coverage_low", "coverage_high"),
    value = c(
      length(unique(d$cell)),
      round(100 * range(d$coverage[!longest]))
    )
  ))
}

#' The coverage of each risk difference in the simulations
#'
#' @param evidence As for `.tte_ccw_coverage()`.
#' @return The rows of `evidence$summary` with an interval for the engine, and
#'   `cell`, the letter of the simulated setting, and `coverage`, a proportion. A
#'   data set without an interval counts as a miss.
#' @noRd
.tte_ccw_coverage_cells <- function(evidence) {
  d <- evidence$summary
  d <- d[which(
    d$what == "RD" & d$analysis == "engine" & d$no_boot_se < d$replicates
  )]
  data.table::set(d, j = "cell", value = sub("_coverage$", "", d$run))
  data.table::set(d, j = "coverage", value = d$covered / d$replicates)
  return(d)
}
