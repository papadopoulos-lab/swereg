# The SAP adds study values to the shared paragraphs in the present tense.

.sap_title <- "# Statistical analysis plan"


#' The statistical analysis plan of a plan
#'
#' The text holds no person-years, no event count and no estimate.
#'
#' The sections of the SAP follow these two sources:
#' - Gamble C, Krishan A, Stocken D, et al. Guidelines for the content of
#'   statistical analysis plans in clinical trials. JAMA
#'   2017;318(23):2337-2343. DOI 10.1001/jama.2017.18556.
#' - Hiemstra B, Keus F, Wetterslev J, Gluud C, van der Horst ICC.
#'   DEBATE-statistical analysis plans for observational studies. BMC Med Res
#'   Methodol 2019;19:233. DOI 10.1186/s12874-019-0879-5.
#'
#' @param plan A TTEPlan with the result of `stage`.
#' @param stage A name of `.TTE_DOCUMENT_STAGES`.
#' @return Character vector of Markdown: the blocks, with an empty element
#'   between two of them.
#' @noRd
.sap_document <- function(plan, stage) {
  run <- .doc_run(plan, stage)
  x <- .methods_facts(plan, run)
  parts <- c(.methods_parts(x), .sap_parts(x))
  parts$sap <- TRUE
  parts$exposure <- !is.null(plan$document_sources$exposure)
  text <- .doc_fill(
    .doc_template("sap")$text,
    parts = parts,
    values = .sap_values(plan, x)
  )
  # The list of the methods template holds the references of the SAP too.
  refs <- plan$document_sources$exposure$references
  citations <- paste0("- ", refs$citation, " ", refs$url, recycle0 = TRUE)
  cited <- .doc_number_citations(
    text,
    c(.doc_references(.doc_template("methods")), citations)
  )
  body <- c(
    strsplit(cited$text, "\n{2,}", perl = TRUE)[[1L]],
    "## References",
    paste(cited$references, collapse = "\n\n"),
    .sap_appendix(plan$document_sources$exposure)
  )
  out <- c(
    .doc_title("sap"),
    body
  )
  return(utils::head(as.vector(rbind(out, "")), -1L))
}


#' The parts of the template that only the SAP has
#'
#' @param x The facts of `.methods_facts()`.
#' @return A named list of logicals, for `.doc_fill()`.
#' @noRd
.sap_parts <- function(x) {
  return(list(
    primary_outcome = length(.sap_primary_outcome(x$spec)) > 0L,
    no_subgroups = length(x$spec$subgroups) == 0L
  ))
}


#' The names of the outcomes whose role in the spec is primary
#' @noRd
.sap_primary_outcome <- function(spec) {
  primary <- Filter(
    function(o) return(identical(o$role, "primary")),
    spec$outcomes
  )
  return(vapply(
    primary,
    function(o) return(.doc_escape(.osf_one_line(o$name))),
    character(1)
  ))
}


.sap_primary_names <- function(spec) {
  return(.osf_and(.sap_primary_outcome(spec)))
}


#' The values of the placeholders of the template
#'
#' @param plan A TTEPlan.
#' @param x The facts of `.methods_facts()`.
#' @return A named character vector, for `.doc_fill()`.
#' @noRd
.sap_values <- function(plan, x) {
  title <- x$spec$study$title
  values <- .methods_values(x)
  values[["exempt_list"]] <- .doc_exempt_sentence(
    x$ctx,
    x$exempt,
    past = FALSE
  )
  values[["other_washout_list"]] <- .methods_other_washout_text(x, past = FALSE)
  values[["comparison_list"]] <- .methods_comparison_list(x, past = FALSE)
  values[["primary"]] <- .doc_primary(x$ctx)
  # The table of the study variables has the codes.
  values[["outcome_list"]] <- .osf_bullets(paste0(x$outcomes, "."))
  values[["code_mark"]] <- "\"except\""
  values[["censoring_settings"]] <- .doc_present(x$censoring_settings)
  return(c(
    values,
    title = .doc_escape(.osf_one_line(title)),
    registration = .doc_escape(.osf_one_line(
      x$spec$study$registration$statement
    )),
    primary_outcome = .sap_primary_names(x$spec),
    variables = .sap_variables(plan, x),
    exposure = .sap_exposure(plan$document_sources$exposure),
    flow_tables = .sap_flow_tables(plan, x)
  ))
}


# ---- the flow of persons and person-trials -----------------------------------

#' The eligibility steps across comparisons
#' @noRd
.sap_flow_tables <- function(plan, x) {
  ids <- x$ctx$comparison
  rows <- lapply(names(ids), function(id) {
    return(sub(
      "^\\| ",
      paste0("| ", ids[[id]], " | "),
      .sap_flow_rows(plan, id)
    ))
  })
  return(paste(
    c(
      "| Comparison | Step | Persons | Person-trials | Intervention | Comparator |",
      "|---|---|---:|---:|---:|---:|",
      unlist(rows)
    ),
    collapse = "\n"
  ))
}

#' The eligibility steps of one comparison, as lines of a table
#'
#' The counts are those of the overall attrition. A sum over the trials counts
#' a person once per trial. The step `landmark_candidates` removes nobody, so
#' it has no line, as in the CONSORT diagram.
#'
#' @param plan A TTEPlan.
#' @param eid Character(1), the enrollment id.
#' @return Character vector, one element per step.
#' @noRd
.sap_flow_rows <- function(plan, eid) {
  steps <- .attrition_overall(.plan_cohort_counts(plan, eid)$attrition)
  steps <- steps[steps$criterion != "landmark_candidates", ]
  labels <- .sap_step_labels(plan, eid, steps$criterion)
  return(vapply(
    seq_len(nrow(steps)),
    function(i) {
      s <- steps[i]
      return(.doc_table_row(c(
        labels[i],
        .doc_count(s$n_persons),
        .doc_count(s$n_person_trials),
        .doc_count(s$n_intervention),
        .doc_count(s$n_comparator)
      )))
    },
    character(1)
  ))
}


#' The label of each eligibility step
#'
#' A label says what a person-trial that remains has met. A criterion has the
#' words of the list of the criteria, so an exclusion criterion whose name
#' starts with "No " is printed as an inclusion criterion.
#'
#' @param plan A TTEPlan.
#' @param eid Character(1), the enrollment id.
#' @param steps Character vector, the stored names of the steps.
#' @return Character vector of Markdown, one element per step. A step that the
#'   spec does not explain keeps its stored name.
#' @noRd
.sap_step_labels <- function(plan, eid, steps) {
  spec <- .doc_spec(plan)
  enr <- .criterion_find_enrollment(spec, eid)
  steps <- as.character(steps)
  rare <- .tte_sparse_consort_labels(plan)
  labels <- c(
    .sap_fixed_labels(spec, eid),
    .sap_inclusion_labels(spec, enr),
    stats::setNames(
      paste0(
        "Exclusion: ",
        sub("\\\\n.*$", "", rare),
        " (too few persons at baseline)",
        recycle0 = TRUE
      ),
      names(rare)
    )
  )
  cores <- .sap_exclusion_cores(spec, enr)
  out <- vapply(
    steps,
    function(s) {
      if (s %in% names(labels)) {
        return(labels[[s]])
      }
      found <- .criterion_match_core(s, cores)
      if (is.null(found)) {
        return(s)
      }
      return(paste0(
        if (.osf_prints_as_inclusion(found$entry)) {
          "Inclusion: "
        } else {
          "Exclusion: "
        },
        .osf_entry(found$entry)
      ))
    },
    character(1),
    USE.NAMES = FALSE
  )
  return(.doc_escape(sub("[.]$", "", .osf_one_line(out))))
}


#' The labels of the steps that name no criterion of the spec
#' @noRd
.sap_fixed_labels <- function(spec, eid) {
  return(c(
    before_exclusions = "Before any criterion",
    eligible_valid_treatment = "On one of the two treatments in at least one week",
    landmark_observed = "Under observation at time zero",
    landmark_event_free = "No study outcome during the enrollment period",
    eligible_isoyears = paste0(
      "Inclusion: Trial entry ",
      .osf_isoyears(spec$inclusion_criteria$isoyears)
    ),
    eligible_age = paste0(
      "Inclusion: Age ",
      sub(" - ", " to ", .criterion_age_window(spec, eid), fixed = TRUE)
    )
  ))
}


#' The labels of the inclusion criteria, named by the column of each step
#' @noRd
.sap_inclusion_labels <- function(spec, enr) {
  out <- character(0)
  for (ic in .tte_inclusion_label_rules(spec, enr)) {
    lab <- .tte_inclusion_rule_label(ic, function(name, window) return(name))
    if (!is.null(lab)) {
      out[lab$col] <- paste0("Inclusion: ", .osf_entry(ic))
    }
  }
  for (ai in enr$additional_inclusion) {
    if (identical(.tte_entry_type(ai), "isoyear_range")) {
      out[.tte_isoyear_range_col_name(ai)] <- paste0(
        "Inclusion: Trial entry in ISO years ",
        ai$min,
        " to ",
        ai$max
      )
    }
  }
  return(out)
}


#' The exclusion criteria, as `.criterion_match_core()` reads them
#'
#' @param spec The spec.
#' @param enr One entry of `spec$enrollments`.
#' @return A list. Each element also has `entry`, the criterion of the spec.
#' @noRd
.sap_exclusion_cores <- function(spec, enr) {
  cores <- lapply(.criterion_exclusion_specs(spec, enr), function(entry) {
    core <- .criterion_spec_cores(list(entry))
    if (length(core) == 0L) {
      return(NULL)
    }
    return(c(core[[1L]], list(entry = entry)))
  })
  return(Filter(Negate(is.null), cores))
}
