# =============================================================================
# tteplan_osf_text
# =============================================================================

#' The fields of the OSF Preregistration form that the spec answers
#'
#' The names are the OSF field headings. A name with a slash is a subheading of
#' one OSF field, as the cross-references of the text write it.
#' @noRd
.OSF_FIELDS <- c(
  "Study design",
  "Sample size",
  "Measured variables/Exposures",
  "Measured variables/Outcomes",
  "Measured variables/Baseline covariates",
  "Statistical models",
  "Transformations",
  "Inference criteria",
  "Data inclusion and exclusion",
  "Missing data",
  "Other planned analysis",
  "Code list"
)

#' The address of the swereg methods article
#' @noRd
.OSF_METHODS_URL <- "https://papadopoulos-lab.github.io/swereg/articles/tte-methodology.html"

#' Write the OSF preregistration text that a spec determines
#'
#' Writes the text of each field of the OSF Preregistration form whose content
#' the study specification and swereg fix: the design, the sampling, the
#' treatment strategies, the outcomes, the covariates, the eligibility
#' criteria, the analysis, the minimum-events rule and the code list. Each fact
#' appears in one field.
#' The other fields point to it as `'Field/Subheading'`.
#'
#' The function reads the spec and the code registry only. It reads no
#' skeleton, rawbatch or registry data file, so it runs before s0. The width
#' of the enrollment period and the administrative censoring week come from
#' the spec keys `period_width` and `admin_censoring_isoyearweek`. Every spec
#' entry appears in the text: no criterion, covariate or outcome is left out.
#' An exclusion entry whose name starts with "No " is printed as an inclusion
#' criterion, because the name states what a person in the study has.
#'
#' The text uses the `name` of each criterion, covariate and outcome, the
#' `arms` and `description` of each treatment, and the `description` of each
#' outcome, as the spec writes them. Write those fields for a reader of the
#' registration. An age range and an ISO-year range are written from their
#' `min` and `max`, the values that run, and not from their `name`. The
#' categories of each covariate are data values, so they appear in the code
#' list only.
#'
#' Fields that the spec cannot answer are left to the author: the title, the
#' research question and the primary result, the foreknowledge of the data,
#' the data sources and the study population, and the ethics approval.
#'
#' @param spec_path Character(1), the path of the spec YAML. The function
#'   reads it with [tteplan_read_spec()].
#' @param code_registry The code registry that resolves each variable to its
#'   codes, as in [tteplan_excel_spec_summary()]: `NULL`, a [RegistryStudy],
#'   or a `data.table` with the columns of `RegistryStudy$summary_table()`.
#'   With `NULL`, every code cell of the code list reads `not resolved`.
#' @param people Character(2), the singular and plural noun for a study
#'   participant, for example `c("woman", "women")`.
#' @return A named character vector. Each element is the Markdown text of one
#'   field, and the names are the OSF field headings: `Study design`,
#'   `Sample size`, `Measured variables/Exposures`,
#'   `Measured variables/Outcomes`, `Measured variables/Baseline covariates`,
#'   `Statistical models`, `Transformations`, `Inference criteria`,
#'   `Data inclusion and exclusion`, `Missing data`, `Other planned analysis`
#'   and `Code list`. `Inference criteria` states the minimum-events rule
#'   from `min_expected_events_per_arm_per_year`.
#'
#'   The text is made to be pasted into the OSF website, which shows plain
#'   text. Each list item is one line that starts with a hyphen. The text has
#'   no numbered list and no table. The code list prints a code without the
#'   `^` that starts it.
#'
#' @examples
#' spec_dir <- tempfile()
#' dir.create(spec_dir)
#' spec_path <- file.path(spec_dir, "spec_v001.yaml")
#' writeLines(
#'   c(
#'     "study:",
#'     "  title: Example study",
#'     "  implementation:",
#'     "    project_prefix: example",
#'     "    version: v001",
#'     "inclusion_criteria:",
#'     "  isoyears: [2010, 2020]",
#'     "exclusion_criteria:",
#'     "  - name: Prior oophorectomy",
#'     "    implementation:",
#'     "      source_variable: os_oophorectomy",
#'     "      window: lifetime_before_baseline",
#'     "confounders:",
#'     "  - name: Age",
#'     "    implementation:",
#'     "      variable: rd_age_continuous",
#'     "outcomes:",
#'     "  - name: Outcome",
#'     "    implementation:",
#'     "      variable: osd_outcome",
#'     "follow_up:",
#'     "  - {label: 1 year, weeks: 52}",
#'     "min_expected_events_per_arm_per_year: 5",
#'     "period_width: 4",
#'     "admin_censoring_isoyearweek: '2025-01'",
#'     "death_var: rd_death_any_cause",
#'     "enrollments:",
#'     "  - id: '01'",
#'     "    name: A vs B",
#'     "    observed_var: {sentinel: row_presence}",
#'     "    intervention_tolerance_weeks: 0",
#'     "    comparator_tolerance_weeks: 0",
#'     "    additional_inclusion:",
#'     "      - {name: Age 50-59, type: age_range, min: 50, max: 59}",
#'     "    treatment:",
#'     "      arms: {intervention: A, comparator: B}",
#'     "      implementation:",
#'     "        variable: rd_tx",
#'     "        intervention_value: a",
#'     "        comparator_value: b",
#'     "        comparator_to_intervention_ratio: 2",
#'     "        seed: 1"
#'   ),
#'   spec_path
#' )
#' osf <- tteplan_osf_text(spec_path)
#' cat(osf[["Data inclusion and exclusion"]])
#' unlink(spec_dir, recursive = TRUE)
#'
#' @family tte_spec
#' @seealso [tteplan_excel_spec_summary()], `vignette("tte-methodology")`, section 1
#' @export
tteplan_osf_text <- function(
  spec_path,
  code_registry = NULL,
  people = c("person", "persons")
) {
  if (!is.character(people) || length(people) != 2L || anyNA(people)) {
    stop(
      "`people` must be two strings: the singular and the plural noun.",
      call. = FALSE
    )
  }
  return(.osf_fields(tteplan_read_spec(spec_path), code_registry, people))
}


#' The OSF fields of a spec that is already read
#'
#' The body of [tteplan_osf_text()]. `$write_documents()` calls it with the
#' spec of the plan, because the spec file can change after the run.
#'
#' @param spec The spec, as [tteplan_read_spec()] returns it.
#' @param code_registry,people As in [tteplan_osf_text()].
#' @param swereg_version Character(1), the swereg version the text names.
#' @param rule_intro Character(1), the subject of the sentence that states the
#'   minimum-events rule. A generated document does not call the rule
#'   prespecified, so it passes its own.
#' @return As [tteplan_osf_text()].
#' @noRd
.osf_fields <- function(
  spec,
  code_registry = NULL,
  people = c("person", "persons"),
  swereg_version = as.character(utils::packageVersion("swereg")),
  rule_intro = "A prespecified reporting rule, the minimum-events rule,"
) {
  ctx <- list(
    spec = spec,
    codes = .osf_code_map(.tte_spec_only_code_registry(code_registry)),
    width = spec[["period_width"]],
    admin = spec[["admin_censoring_isoyearweek"]],
    one = people[[1L]],
    many = people[[2L]],
    comparison = .osf_comparison_numbers(spec),
    swereg_version = swereg_version,
    rule_intro = rule_intro
  )
  out <- c(
    .osf_study_design(ctx),
    .osf_sample_size(ctx),
    .osf_exposures(ctx),
    .osf_outcomes(ctx),
    .osf_covariates(ctx),
    .osf_models(ctx),
    .osf_transformations(ctx),
    .osf_inference(ctx),
    .osf_eligibility(ctx),
    .osf_missing(ctx),
    .osf_other(ctx),
    .osf_code_list(ctx)
  )
  names(out) <- .OSF_FIELDS
  return(out)
}


#' Map each generated column of the code registry to its codes
#'
#' @param st `NULL`, or the summary table of a code registry.
#' @return A named character vector, or `NULL`.
#' @noRd
.osf_code_map <- function(st) {
  if (is.null(st) || nrow(st) == 0L) {
    return(NULL)
  }
  out <- character()
  for (i in seq_len(nrow(st))) {
    cols <- strsplit(st$generated_columns[i], ", ", fixed = TRUE)[[1L]]
    out[cols] <- st$codes[i]
  }
  return(out)
}


#' Number the enrollments 1, 2, ... in spec order
#'
#' The text names a comparison by its number, never by its enrollment id.
#' @noRd
.osf_comparison_numbers <- function(spec) {
  ids <- vapply(spec$enrollments, function(e) as.character(e$id), character(1))
  return(stats::setNames(seq_along(ids), ids))
}


#' The window of a criterion or covariate, as a phrase
#'
#' @param impl An `implementation` list.
#' @return A phrase such as "at any time before baseline", or `NULL` for an
#'   entry without a window.
#' @noRd
.osf_window <- function(impl) {
  w <- .osf_window_value(impl)
  if (is.null(w)) {
    return(NULL)
  }
  if (identical(w, "lifetime_before_and_after_baseline")) {
    return("at any time before or after baseline")
  }
  if (
    identical(w, "lifetime_before_baseline") ||
      (is.numeric(w) && is.infinite(w))
  ) {
    return("at any time before baseline")
  }
  return(.osf_window_weeks(w))
}


#' The window of an `implementation` list, before it becomes a phrase
#'
#' A `window` string other than the two lifetime windows gives way to
#' `window_weeks`, and so does an absent `window`.
#'
#' @param impl An `implementation` list.
#' @return One of the two lifetime strings, a number of weeks, or `NULL`.
#' @noRd
.osf_window_value <- function(impl) {
  w <- impl[["window"]]
  if (
    is.character(w) &&
      !w %in%
        c("lifetime_before_baseline", "lifetime_before_and_after_baseline")
  ) {
    w <- impl[["window_weeks"]]
  }
  return(w %||% impl[["window_weeks"]])
}


#' A window of a finite number of weeks, as a phrase
#'
#' A whole number of years of 1 or more reads in years.
#'
#' @param w The number of weeks.
#' @return A phrase such as "in the 2 years before baseline".
#' @noRd
.osf_window_weeks <- function(w) {
  w <- as.numeric(w)
  years <- w / 52
  if (years >= 1 && years == round(years)) {
    return(
      if (years == 1) {
        "in the year before baseline"
      } else {
        paste0("in the ", years, " years before baseline")
      }
    )
  }
  return(paste0("in the ", w, " weeks before baseline"))
}


#' One criterion or covariate as a sentence: its name, then its window
#'
#' @param entry A spec entry with `name` and `implementation`. An entry that
#'   `.doc_spec()` marked with `states_window` prints its name only.
#' @param window Logical, whether to state the window.
#' @noRd
.osf_entry <- function(entry, window = TRUE) {
  nm <- trimws(as.character(
    entry$name %||% .protocol_impl_variable(entry$implementation)
  ))
  wp <- if (window && !isTRUE(entry$states_window)) {
    .osf_window(entry$implementation)
  }
  return(paste0(nm, if (!is.null(wp)) paste0(", ", wp), "."))
}


#' A list, one item per line, each after a hyphen
#'
#' The OSF website shows plain text and no list, so the text holds no
#' numbered list and no table.
#' @noRd
.osf_bullets <- function(x) {
  return(paste0("- ", x, collapse = "\n"))
}


#' Join paragraphs with blank lines, dropping empty ones
#' @noRd
.osf_paragraphs <- function(...) {
  x <- unlist(list(...))
  x <- x[!is.na(x) & nzchar(x)]
  return(paste(x, collapse = "\n\n"))
}


#' Join items as "a", "a and b", or "a, b and c"
#' @noRd
.osf_and <- function(x) {
  if (length(x) <= 1L) {
    return(paste(x, collapse = ""))
  }
  return(paste0(paste(x[-length(x)], collapse = ", "), " and ", x[length(x)]))
}


#' The last day of an ISO week, as "5 January 2025"
#'
#' @param isoyearweek Character(1), "YYYY-WW".
#' @noRd
.osf_isoweek_sunday <- function(isoyearweek) {
  y <- as.integer(substr(isoyearweek, 1L, 4L))
  wk <- as.integer(substr(isoyearweek, 6L, 7L))
  jan4 <- as.Date(sprintf("%d-01-04", y))
  monday1 <- jan4 - (as.integer(format(jan4, "%u")) - 1L)
  d <- monday1 + 7L * (wk - 1L) + 6L
  return(paste(
    as.integer(format(d, "%d")),
    month.name[as.integer(format(d, "%m"))],
    format(d, "%Y")
  ))
}


#' The arm labels of an enrollment
#' @noRd
.osf_arms <- function(enr) {
  arms <- enr$treatment$arms
  return(c(
    intervention = as.character(
      arms$intervention %||% enr$treatment$implementation$intervention_value
    ),
    comparator = as.character(
      arms$comparator %||% enr$treatment$implementation$comparator_value
    )
  ))
}


#' "comparison 1 (A versus B)"
#'
#' An enrollment that `.doc_spec()` gave a `document_label` has that label in
#' place of its arms.
#' @noRd
.osf_comparison_label <- function(ctx, eid) {
  for (enr in ctx$spec$enrollments) {
    if (identical(as.character(enr$id), as.character(eid))) {
      return(paste0(
        "comparison ",
        ctx$comparison[[as.character(eid)]],
        " (",
        .osf_enrollment_label(enr),
        ")"
      ))
    }
  }
  return(paste0("comparison ", eid))
}


#' "A versus B", or the `document_label` of the enrollment
#' @noRd
.osf_enrollment_label <- function(enr) {
  a <- .osf_arms(enr)
  return(
    enr$document_label %||%
      paste0(a[["intervention"]], " versus ", a[["comparator"]])
  )
}


#' The comparisons each restricted horizon applies to, as OSF text
#'
#' Horizons that name the same set of comparisons share one sentence, in the
#' order of their first horizon in the spec.
#'
#' @param ctx The OSF context.
#' @return `""` when no horizon has `only_enrollments`. Otherwise one
#'   sentence per set of comparisons, each after a space: " The 3- and 5-year
#'   horizons apply only to comparison 1 (A versus B)."
#' @noRd
.osf_horizon_scope <- function(ctx) {
  restricted <- Filter(
    function(f) !is.null(f[["only_enrollments"]]),
    ctx$spec$follow_up %||% list()
  )
  if (length(restricted) == 0L) {
    return("")
  }
  ids <- lapply(restricted, function(f) {
    return(as.character(unlist(f[["only_enrollments"]])))
  })
  keys <- vapply(ids, function(x) paste(sort(x), collapse = "\r"), "")
  out <- ""
  for (k in unique(keys)) {
    group <- which(keys == k)
    comparisons <- vapply(
      ids[[group[1]]],
      function(eid) .osf_comparison_label(ctx, eid),
      character(1)
    )
    out <- paste0(
      out,
      " The ",
      .osf_horizon_subject(vapply(
        restricted[group],
        function(f) as.character(f$label),
        character(1)
      )),
      if (length(group) == 1L) " horizon applies" else " horizons apply",
      " only to ",
      .osf_and(unname(comparisons)),
      "."
    )
  }
  return(out)
}


#' The horizon labels of one OSF sentence, in adjective form
#'
#' A label of the form "<n> year" or "<n> years" becomes "<n>-year". Several
#' such labels share one "year": "3- and 5-year". Any other label is used as
#' the spec gives it.
#'
#' @param labels Character vector, the `label` of each horizon.
#' @return A character scalar.
#' @noRd
.osf_horizon_subject <- function(labels) {
  pattern <- "^([0-9]+(\\.[0-9]+)?) years?$"
  is_year <- grepl(pattern, labels)
  n <- sub(pattern, "\\1", labels)
  if (all(is_year) && length(labels) > 1L) {
    k <- length(labels)
    return(.osf_and(c(paste0(n[-k], "-"), paste0(n[k], "-year"))))
  }
  return(.osf_and(ifelse(is_year, paste0(n, "-year"), labels)))
}


#' @noRd
.osf_study_design <- function(ctx) {
  yrs <- ctx$spec$inclusion_criteria$isoyears
  horizons <- vapply(
    ctx$spec$follow_up,
    function(f) paste0(f$label, " (", f$weeks, " weeks)"),
    character(1)
  )
  admin <- paste0(
    "the administrative end of the data, at the end of ISO week ",
    ctx$admin,
    " (",
    .osf_isoweek_sunday(ctx$admin),
    ")"
  )
  tol <- vapply(
    ctx$spec$enrollments,
    function(e) {
      i <- as.numeric(e$intervention_tolerance_weeks %||% 0)
      c <- as.numeric(e$comparator_tolerance_weeks %||% 0)
      if (i == 0 && c == 0) {
        return(NA_character_)
      }
      return(paste0(
        "In ",
        .osf_comparison_label(ctx, e$id),
        ", the tolerance is ",
        i,
        " weeks in the intervention arm and ",
        c,
        " weeks in the comparator arm."
      ))
    },
    character(1)
  )
  tol <- tol[!is.na(tol)]
  return(.osf_paragraphs(
    paste0(
      "The study emulates a sequence of target trials in register data. Calendar time from ISO year ",
      yrs[[1L]],
      " to ISO year ",
      yrs[[2L]],
      " is divided into consecutive enrollment periods of ",
      ctx$width,
      " weeks, and one trial starts in each enrollment period",
      if (length(ctx$spec$enrollments) > 1L) " of each comparison",
      ". Eligibility is assessed in every week, and a ",
      ctx$one,
      " can enter more than one trial."
    ),
    paste0(
      "Each ",
      ctx$one,
      " is assigned to a treatment strategy based on treatment during the enrollment period, as described under 'Measured variables/Exposures'."
    ),
    paste0(
      "Time zero is the first week after the end of the enrollment period in both arms. Only ",
      ctx$many,
      " who are still under observation at time zero, and who have none of the outcomes listed under 'Measured variables/Outcomes' during the enrollment period, enter the trial. A ",
      ctx$one,
      " with an outcome before the enrollment period is excluded only if this is an eligibility criterion."
    ),
    paste0(
      "Follow-up starts at time zero and ends at the first of the following: the outcome; death; loss of observation, defined as the first week after time zero without observation; ",
      admin,
      "; and the end of the analysis horizon. Death without the outcome is a competing event, and not censoring. The horizons are ",
      .osf_and(horizons),
      ".",
      .osf_horizon_scope(ctx)
    ),
    paste0(
      "Under the per-protocol estimand, follow-up also ends at deviation, defined as the first week off the assigned strategy beyond the tolerance of the arm. Weeks with a missing treatment value are counted as weeks off the assigned strategy. Under the intention-to-treat estimand, deviation does not end follow-up."
    ),
    if (length(tol) > 0L) {
      paste(tol, collapse = " ")
    } else {
      "The tolerance is 0 weeks in all arms, so any week off the assigned strategy is a deviation."
    },
    "The statistical analysis is described under 'Statistical models'."
  ))
}


#' @noRd
.osf_sample_size <- function(ctx) {
  ratios <- vapply(
    ctx$spec$enrollments,
    function(e) {
      return(as.numeric(
        e$treatment$implementation$comparator_to_intervention_ratio
      ))
    },
    numeric(1)
  )
  ratio_text <- if (length(unique(ratios)) == 1L) {
    paste0(
      ratios[[1L]],
      " for each enrolled ",
      ctx$one,
      " in the intervention arm"
    )
  } else {
    paste0(
      "a number for each enrolled ",
      ctx$one,
      " in the intervention arm that depends on the comparison (",
      paste0("comparison ", seq_along(ratios), ": ", ratios, collapse = "; "),
      ")"
    )
  }
  return(.osf_paragraphs(
    paste0(
      "In each comparison and each trial, every eligible ",
      ctx$one,
      " in the intervention arm is enrolled. Comparators are sampled at random within each trial from the eligible ",
      ctx$many,
      " in the comparator arm: ",
      ratio_text,
      ", or all of them if there are fewer. No matched sets are formed, and none are used in the analysis."
    ),
    paste0(
      "A ",
      ctx$one,
      " can enter several trials, so the number of person-trials can exceed the number of ",
      ctx$many,
      ". The number of person-trials in each comparison depends on the data and on this sampling."
    )
  ))
}


#' @noRd
.osf_exposures <- function(ctx) {
  items <- vapply(
    ctx$spec$enrollments,
    function(e) {
      d <- e$treatment$description
      return(paste0(
        .osf_enrollment_label(e),
        ".",
        if (!is.null(d) && nzchar(trimws(d))) paste0(" ", trimws(d))
      ))
    },
    character(1)
  )
  return(.osf_paragraphs(
    paste0(
      "The study has ",
      length(items),
      if (length(items) == 1L) " comparison" else " comparisons",
      ". Each compares an intervention strategy, named first, with a comparator strategy."
    ),
    .osf_bullets(paste0("Comparison ", seq_along(items), ": ", items)),
    paste0(
      "Assignment is based on the weeks of the enrollment period in which the ",
      ctx$one,
      " is eligible and on one of the two compared strategies. A ",
      ctx$one,
      " is assigned to the intervention arm if on the intervention strategy in at least one of these weeks, and to the comparator arm if on the comparator strategy in all of them. A ",
      ctx$one,
      " without any such week does not enter that trial. Because eligibility is assessed week by week, a treatment started earlier in the enrollment period can make a later week ineligible."
    )
  ))
}


#' @noRd
.osf_outcomes <- function(ctx) {
  items <- vapply(
    ctx$spec$outcomes,
    function(o) {
      d <- o$description
      return(paste0(
        trimws(o$name),
        if (!is.null(d) && nzchar(trimws(d))) paste0(": ", trimws(d)) else "."
      ))
    },
    character(1)
  )
  return(.osf_paragraphs(
    .osf_bullets(items),
    "For each outcome, the first occurrence at or after time zero is counted. The codes are listed under 'Code list'."
  ))
}


#' @noRd
.osf_covariates <- function(ctx) {
  confs <- ctx$spec$confounders
  items <- vapply(
    confs,
    function(conf) {
      return(.osf_entry(conf, window = isTRUE(conf$implementation$computed)))
    },
    character(1)
  )
  sparse <- if (!is.null(ctx$spec$rare_condition_rule)) {
    if (isTRUE(ctx$spec$document)) {
      "A rare covariate can become an exclusion criterion instead, by the rule under 'Data inclusion and exclusion'."
    } else {
      "A rare condition can become an exclusion criterion instead of a covariate, by the rule under 'Data inclusion and exclusion'."
    }
  }
  return(.osf_paragraphs(
    .osf_bullets(items),
    paste0(
      "Each covariate is measured at the recruiting week, defined as the first week of the enrollment period in which the ",
      ctx$one,
      " is eligible and on one of the two compared strategies."
    ),
    sparse
  ))
}


#' @noRd
.osf_models <- function(ctx) {
  return(.osf_paragraphs(
    paste0(
      "Each comparison is analysed separately, for each outcome and each horizon",
      if (.tte_follow_up_restricted(ctx$spec)) " that applies to it",
      "."
    ),
    paste0(
      "The analysis uses the R package swereg, version ",
      ctx$swereg_version,
      " at registration. The version used will be reported with the results. swereg implements sequential target trial emulation as described in its methods article (",
      .OSF_METHODS_URL,
      ")."
    ),
    paste0(
      "The ",
      .osf_and(unname(.TTE_ESTIMANDS)),
      " effects are estimated. Stabilized inverse probability of treatment weights are estimated with a logistic regression of the assigned arm on the covariate values at the recruiting week and the trial. The per-protocol analysis also uses stabilized inverse probability of censoring weights, estimated with three models in each arm, for loss of observation, deviation during follow-up and deviation at time zero. Follow-up is divided into intervals. An interval ends early when the value of a covariate differs from the week before. The first two models use the covariate values in each interval, together with the time since time zero and calendar time. A deviation at the start of a week is therefore modelled with the values up to the week before, and not with values recorded in the same week. The model for deviation at time zero uses the covariate values in the last week before time zero and the trial. The intention-to-treat weight, and the per-protocol product of the treatment and censoring weights, are truncated at the 1st and 99th percentiles."
    ),
    paste0(
      "The outcome model is a weighted quasi-Poisson regression of the outcome on the treatment, the time since time zero and the trial, with a person-time offset. The model includes no confounders, so the exponentiated treatment coefficient is the marginal incidence rate ratio. Standard errors are clustered on the ",
      ctx$one,
      ", because a ",
      ctx$one,
      " can enter several trials. The absolute effect is the risk difference at the end of each horizon. The risk is estimated with a weighted Aalen-Johansen estimator, with death without the outcome as a competing event. The risk difference is therefore a total effect, which includes an effect through death. It is reported with a percentile interval from ",
      .S3_RD_N_BOOT,
      " bootstrap replicates that resample ",
      ctx$many,
      ". Each effect is reported with its ",
      100 * .s3_conf_level(ctx$spec),
      "% confidence interval."
    ),
    paste0(
      "Covariate balance is reported as standardized mean differences before and after weighting, together with the distribution of the weights."
    ),
    "The enrollment period and follow-up are described under 'Study design', the sampling under 'Sample size', the treatment strategies under 'Measured variables/Exposures' and the covariates under 'Measured variables/Baseline covariates'."
  ))
}


#' @noRd
.osf_transformations <- function(ctx) {
  return(.osf_paragraphs(
    "In each comparison, the treatment is coded 1 for the intervention strategy and 0 for the comparator strategy. Each outcome is a binary indicator.",
    paste0(
      "Follow-up is split into intervals of ",
      ctx$width,
      " weeks from time zero. An interval ends early where a covariate changes. The outcome model and the models for loss of observation and deviation during follow-up include the person-time of each interval as an offset. The treatment model and the model for deviation at time zero are logistic regressions with one observation per person-trial."
    ),
    "Covariates are included in the weight models as main effects, without interactions or splines. Numeric covariates are included as one linear term, binary covariates as one term, and categorical covariates as indicator variables with the first level as the reference. The choice of reference does not change the fitted weights. The categories are listed under 'Code list'.",
    "The time since time zero, the trial and calendar time are each included as a spline, as a factor, or not at all, depending on the number of distinct values, as described in section 1.8.9 of the methods article. Only the treatment model and the model for deviation at time zero have one more rule: if the spline of the trial cannot be fitted, a factor or a linear term replaces it."
  ))
}


#' The inclusion criteria of one enrollment, as sentences
#' @noRd
.osf_enrollment_inclusion <- function(enr) {
  return(vapply(
    enr$additional_inclusion %||% list(),
    function(ai) {
      type <- ai$type %||% ""
      if (identical(type, "age_range")) {
        return(paste0("Age ", ai$min, " to ", ai$max, " years."))
      }
      if (identical(type, "isoyear_range")) {
        return(paste0("Trial entry in ISO years ", ai$min, " to ", ai$max, "."))
      }
      return(.osf_entry(ai))
    },
    character(1)
  ))
}


#' Criteria that every enrollment shares, and those of some enrollments
#'
#' A criterion that only some enrollments hold is stated once. With one
#' owner it names that comparison and its arms; with several it lists their
#' numbers.
#'
#' @param ctx The context list.
#' @param f A function from an enrollment to its criteria sentences.
#' @return A list with `common` and `specific`, both character vectors.
#' @noRd
.osf_split_common <- function(ctx, f) {
  enrs <- ctx$spec$enrollments
  per <- lapply(enrs, f)
  common <- Reduce(intersect, per)
  own <- lapply(per, setdiff, common)
  sentences <- unique(unlist(own))
  specific <- vapply(
    sentences,
    function(x) {
      k <- which(vapply(own, function(o) x %in% o, logical(1)))
      where <- if (length(k) == 1L) {
        .osf_comparison_label(ctx, enrs[[k]]$id)
      } else {
        paste0(
          "comparisons ",
          .osf_and(vapply(
            enrs[k],
            function(e) as.character(ctx$comparison[[as.character(e$id)]]),
            character(1)
          ))
        )
      }
      return(paste0("In ", where, " only: ", x))
    },
    character(1),
    USE.NAMES = FALSE
  )
  return(list(
    common = common %||% character(),
    specific = specific %||% character()
  ))
}


#' Whether the text prints an exclusion entry of the spec under inclusion
#'
#' A name that starts with "No ", such as "No earlier statin", states what a
#' person in the study has. Under "Exclusion criteria" it would read as its
#' opposite. The rule changes the printed place only.
#'
#' @param entry An entry of `exclusion_criteria` or `additional_exclusion`.
#' @return `TRUE` or `FALSE`.
#' @noRd
.osf_prints_as_inclusion <- function(entry) {
  return(startsWith(.osf_entry(entry, window = FALSE), "No "))
}


#' The inclusion and the exclusion criteria, as printed
#'
#' The OSF text prints these lists. `.osf_criteria_grouped()` holds the same
#' criteria for the SAP and the methods text. The exclusion
#' entries of `.osf_prints_as_inclusion()` come last in `inclusion`.
#'
#' @param ctx The context list.
#' @return A list with `inclusion` and `exclusion`, both character vectors of
#'   sentences. A criterion of some comparisons names them.
#' @noRd
.osf_criteria <- function(ctx) {
  spec <- ctx$spec
  yrs <- spec$inclusion_criteria$isoyears
  own_in <- .osf_split_common(ctx, .osf_enrollment_inclusion)
  excluded <- function(as_inclusion) {
    pick <- function(entries) {
      entries <- Filter(
        function(e) return(.osf_prints_as_inclusion(e) == as_inclusion),
        entries %||% list()
      )
      return(vapply(entries, .osf_entry, character(1)))
    }
    own <- .osf_split_common(ctx, function(enr) {
      return(pick(enr$additional_exclusion))
    })
    return(c(pick(spec$exclusion_criteria), own$common, own$specific))
  }
  return(list(
    inclusion = c(
      if (length(yrs) == 2L) {
        paste0("Trial entry in ISO years ", yrs[[1L]], " to ", yrs[[2L]], ".")
      },
      vapply(
        spec$inclusion_criteria$criteria %||% list(),
        .osf_entry,
        character(1)
      ),
      own_in$common,
      own_in$specific,
      excluded(TRUE)
    ),
    exclusion = excluded(FALSE)
  ))
}


#' Criteria that every enrollment shares, and those of some enrollments, apart
#'
#' The same split as `.osf_split_common()`, without the prefix. `where`
#' names the comparisons of each criterion in `specific`, in the words of the
#' prefix of `.osf_split_common()`.
#'
#' @param ctx The context list.
#' @param f A function from an enrollment to its criteria sentences.
#' @return A list with `common`, `specific` and `where`, all character
#'   vectors. `specific` and `where` have the same length.
#' @noRd
.osf_split_where <- function(ctx, f) {
  enrs <- ctx$spec$enrollments
  per <- lapply(enrs, f)
  common <- Reduce(intersect, per)
  own <- lapply(per, setdiff, common)
  sentences <- unique(unlist(own)) %||% character()
  where <- vapply(
    sentences,
    function(x) {
      k <- which(vapply(own, function(o) x %in% o, logical(1)))
      if (length(k) == 1L) {
        return(.osf_comparison_label(ctx, enrs[[k]]$id))
      }
      return(paste0(
        "comparisons ",
        .osf_and(vapply(
          enrs[k],
          function(e) as.character(ctx$comparison[[as.character(e$id)]]),
          character(1)
        ))
      ))
    },
    character(1),
    USE.NAMES = FALSE
  )
  return(list(
    common = common %||% character(),
    specific = as.character(sentences),
    where = where
  ))
}


#' The inclusion and the exclusion criteria, grouped by comparisons
#'
#' The SAP and the methods text print these lists. They hold the criteria of
#' `.osf_criteria()`. A criterion of some comparisons goes into the group of
#' those comparisons, without the prefix "In ... only: ". The OSF form does
#' not call this function.
#'
#' @param ctx The context list.
#' @return A list with `inclusion` and `exclusion`. Each is a list with
#'   `common`, the criteria of every comparison in the order of
#'   `.osf_criteria()`, and `groups`. `groups` has one element per set of
#'   comparisons, in order of first appearance. Each element is a list with
#'   `where`, such as "comparisons 2 and 3", and `criteria`, a character
#'   vector.
#' @noRd
.osf_criteria_grouped <- function(ctx) {
  spec <- ctx$spec
  yrs <- spec$inclusion_criteria$isoyears
  pick <- function(entries, as_inclusion) {
    entries <- Filter(
      function(e) return(.osf_prints_as_inclusion(e) == as_inclusion),
      entries %||% list()
    )
    return(vapply(entries, .osf_entry, character(1)))
  }
  own_ex <- function(as_inclusion) {
    return(.osf_split_where(ctx, function(enr) {
      return(pick(enr$additional_exclusion, as_inclusion))
    }))
  }
  group <- function(common, splits) {
    specific <- unlist(lapply(splits, `[[`, "specific")) %||% character()
    where <- unlist(lapply(splits, `[[`, "where")) %||% character()
    groups <- lapply(unique(where), function(w) {
      return(list(where = w, criteria = specific[where == w]))
    })
    return(list(common = common, groups = groups))
  }
  own_in <- .osf_split_where(ctx, .osf_enrollment_inclusion)
  ex_in <- own_ex(TRUE)
  ex_out <- own_ex(FALSE)
  return(list(
    inclusion = group(
      c(
        if (length(yrs) == 2L) {
          paste0("Trial entry in ISO years ", yrs[[1L]], " to ", yrs[[2L]], ".")
        },
        vapply(
          spec$inclusion_criteria$criteria %||% list(),
          .osf_entry,
          character(1)
        ),
        own_in$common,
        pick(spec$exclusion_criteria, TRUE),
        ex_in$common
      ),
      list(own_in, ex_in)
    ),
    exclusion = group(
      c(pick(spec$exclusion_criteria, FALSE), ex_out$common),
      list(ex_out)
    )
  ))
}


#' @noRd
.osf_eligibility <- function(ctx) {
  criteria <- .osf_criteria(ctx)
  return(.osf_paragraphs(
    "Each criterion is assessed in each week of the enrollment period. Look-back windows are counted in calendar weeks before the week assessed, and do not include that week. 'At any time before baseline' means from the start of the data.",
    "Inclusion criteria:",
    .osf_bullets(criteria$inclusion),
    if (length(criteria$exclusion) > 0L) {
      c("Exclusion criteria:", .osf_bullets(criteria$exclusion))
    },
    .osf_sparse_rule(ctx),
    paste0(
      "No ",
      ctx$one,
      " is excluded for an extreme value of a measured variable. Extreme weights are truncated, as described under 'Statistical models'."
    )
  ))
}


#' The minimum-events rule, as the paragraphs of the Inference criteria field
#'
#' The text states `min_expected_events_per_arm_per_year`, which
#' `tteplan_read_spec()` requires. With a threshold of 0, one sentence says
#' that the rule withholds no estimate.
#'
#' When the spec exempts an enrollment, the withholding sentence carries
#' ", except in an exempt comparison,". The sentence of
#' `.osf_exempt_sentence()` then names the exempt comparisons, after
#' the sentences that start with "Its", so "Its" still refers to the
#' estimand. With a threshold of 0 the sentence ends the text.
#'
#' The first paragraph states the rule for a horizon that is not a whole
#' number of years. The sentences of `.osf_part_year_sentences()` follow it.
#' With a threshold of 0, neither appears. That omission is deliberate: the
#' rule then withholds no estimate, so a part-year horizon needs no sentence
#' (Richard, 2026-10-30).
#' @noRd
.osf_inference <- function(ctx) {
  value <- ctx$spec[["min_expected_events_per_arm_per_year"]]
  k <- format(value, trim = TRUE, scientific = FALSE)
  first <- paste0(
    ctx$rule_intro,
    " requires at least ",
    k,
    " expected events per arm in each year of follow-up"
  )
  null_def <- "The expected events of an arm in a year are calculated under the null hypothesis, as its weighted person-time multiplied by the pooled weighted event rate of both arms."
  exempt <- .osf_exempt_sentence(ctx)
  if (value == 0) {
    return(paste0(
      first,
      ", so no estimates are withheld. ",
      null_def,
      if (!is.null(exempt)) paste0(" ", exempt)
    ))
  }
  return(.osf_paragraphs(
    paste0(
      first,
      ". Follow-up is divided into years of ",
      .HORIZON_WINDOW_WEEKS,
      " weeks from time zero. If a horizon is not a whole number of years, its estimate is reported when the estimate at the next whole year passes the rule. ",
      .osf_part_year_sentences(ctx$spec),
      null_def,
      " The reportable horizon is the end of the last year before the first year that fails."
    ),
    paste0(
      "When any year up to the horizon fails the rule,",
      if (!is.null(exempt)) " except in an exempt comparison,",
      " the estimates of that estimand are withheld. Its incidence rate ratio, risk difference and number needed to treat are reported as NE, not estimable.",
      if (length(ctx$spec$subgroups %||% list()) > 0L) {
        paste0(
          " Its subgroup rate ratios and interaction tests are withheld too.",
          " A subgroup rate ratio is also withheld when its own subgroup level fails the rule.",
          " The interaction test of a subgroup is withheld when any of its levels fails.",
          " A level that fails the rule also has no risk, risk difference or risk ratio, and the joint test of the risk differences of its subgroup is then withheld."
        )
      },
      if (!is.null(exempt)) paste0(" ", exempt),
      " Events, person-time, rates and the risk curve are still reported."
    ),
    "The rule is applied to the per-protocol estimate. The intention-to-treat estimate is reported if, and only if, the per-protocol estimate is reported, and to the same horizon.",
    "Whether a year passes the rule depends on the observed events, because they determine the pooled event rate."
  ))
}


#' The sentence that names the exempt comparisons
#'
#' @param ctx The OSF context.
#' @return Character(1), or `NULL` when no comparison is exempt.
#' @noRd
.osf_exempt_sentence <- function(ctx) {
  exempt <- Filter(
    function(eid) return(.tte_enrollment_rule_exempt(ctx$spec, eid)),
    names(ctx$comparison)
  )
  if (length(exempt) == 0L) {
    return(NULL)
  }
  labels <- vapply(
    exempt,
    function(eid) return(.osf_comparison_label(ctx, eid)),
    character(1)
  )
  text <- paste0(
    .osf_and(unname(labels)),
    if (length(exempt) == 1L) " is" else " are",
    " exempt from the rule, so none of ",
    if (length(exempt) == 1L) "its" else "their",
    " estimates are withheld."
  )
  return(sub("^comparison", "Comparison", text))
}


#' One sentence for each part-year horizon of the spec
#'
#' A part-year horizon is a follow-up that is not a multiple of 52 weeks. Each
#' sentence names it and the next whole year, as "The 6-month estimate is
#' reported when the 1-year estimate passes the rule. ". The whole year takes
#' the label of the spec follow-up of that length, and otherwise `"1 year"`
#' or `"<k> years"`.
#'
#' @param spec The spec list.
#' @return A character(1): the sentences, each followed by a space, or `""`
#'   when the spec has no part-year horizon.
#' @noRd
.osf_part_year_sentences <- function(spec) {
  width <- .HORIZON_WINDOW_WEEKS
  fu <- spec$follow_up %||% list()
  weeks <- vapply(fu, function(f) as.numeric(f$weeks), numeric(1))
  labels <- vapply(fu, function(f) as.character(f$label), character(1))
  # "6 months" reads as "the 6-month estimate", and any other label as "the
  # estimate at <label>".
  estimate <- function(label) {
    m <- regmatches(label, regexec("^([0-9.]+) (week|month|year)s?$", label))
    m <- m[[1L]]
    if (length(m) == 3L) {
      return(paste0(m[2L], "-", m[3L], " estimate"))
    }
    return(paste("estimate at", label))
  }
  out <- character(0)
  for (i in which(weeks %% width != 0)) {
    whole <- ceiling(weeks[i] / width) * width
    years <- whole / width
    label <- labels[match(whole, weeks)]
    if (is.na(label)) {
      label <- paste(years, if (years == 1) "year" else "years")
    }
    out <- c(
      out,
      paste0(
        "The ",
        estimate(labels[i]),
        " is reported when the ",
        estimate(label),
        " passes the rule. "
      )
    )
  }
  return(paste(unique(out), collapse = ""))
}


#' The rare-condition rule, as a paragraph, or NULL without a
#' rare_condition_rule
#' @noRd
.osf_sparse_rule <- function(ctx) {
  rule <- ctx$spec$rare_condition_rule
  if (is.null(rule)) {
    return(NULL)
  }
  drivers <- vapply(
    rule$decided_by,
    function(eid) .osf_comparison_label(ctx, eid),
    character(1)
  )
  candidates <- .tte_sparse_candidate_names(list(spec = ctx$spec))
  if (isTRUE(ctx$spec$document)) {
    # A candidate can be a medication, so the text calls none a condition.
    one <- length(candidates) == 1L
    return(paste0(
      "Rare covariates: ",
      if (one) "the" else "each",
      " covariate below is adjusted for only if at least ",
      rule$min_n,
      " ",
      ctx$many,
      " in the smaller arm of ",
      .osf_and(drivers),
      " have it at baseline. Otherwise ",
      ctx$many,
      " who have it are excluded from every comparison. This is ",
      .TTE_SPARSE_BASIS,
      ".\n\n",
      .osf_bullets(candidates)
    ))
  }
  return(paste0(
    "Rare conditions: each covariate below is adjusted for only if at least ",
    rule$min_n,
    " ",
    ctx$many,
    " have the condition at baseline in the smaller arm of ",
    .osf_and(drivers),
    ". Otherwise ",
    ctx$many,
    " with the condition are excluded from every comparison. This is ",
    .TTE_SPARSE_BASIS,
    ".\n\n",
    .osf_bullets(candidates)
  ))
}


#' @noRd
.osf_other <- function(ctx) {
  subs <- vapply(
    ctx$spec$subgroups %||% list(),
    function(g) trimws(as.character(g$name %||% g$implementation$variable)),
    character(1)
  )
  return(.osf_paragraphs(
    "The per-protocol and the intention-to-treat analyses are each repeated with untruncated weights, and the results are reported together with those for truncated weights.",
    if (length(subs) > 0L) {
      paste0(
        "Subgroup analyses estimate the rate ratio within each level of ",
        .osf_and(subs),
        ", with a Wald test of the interaction of each subgroup with treatment."
      )
    },
    if (length(subs) > 0L) {
      "Within each level, the subgroup analyses also estimate the risk in each arm, the risk difference and the risk ratio at each horizon. One joint Wald test assesses whether the risk difference is the same in all levels of a subgroup, on the additive scale. It tests the differences between the risk difference of each level and that of the first level, with their covariance over the bootstrap replicates. The ratio of the risk ratios of two levels is a secondary measure, on the multiplicative scale. It is reported with a confidence interval and without a test."
    }
  ))
}


#' @noRd
.osf_missing <- function(ctx) {
  return(.osf_paragraphs(
    paste0(
      "A missing covariate value at the recruiting week is replaced by one value drawn at random from the observed values of that covariate (single hot-deck imputation). A later missing weekly value takes the last observed value of the same ",
      ctx$one,
      " from the recruiting week on. Weeks with a missing treatment value are not used for assignment in the enrollment period, and during follow-up they are handled as described under 'Study design'. The rules are given in section 1.8.7 of the methods article (",
      .OSF_METHODS_URL,
      ")."
    ),
    if (length(ctx$spec$subgroups %||% list()) > 0L) {
      "Observations with a missing subgroup value are not included in the analyses of that subgroup."
    },
    "The number of missing values of each baseline covariate will be reported before imputation."
  ))
}


#' The codes of one or more variables, from the code registry
#'
#' A reader of the code list needs no regular expression, so the `^` that
#' starts a code, or follows its `!`, is not printed. Any other pattern
#' character is printed as it is.
#' @noRd
.osf_codes <- function(ctx, vars) {
  vars <- unlist(strsplit(as.character(unlist(vars)), "__", fixed = TRUE))
  if (is.null(ctx$codes)) {
    return("not resolved")
  }
  out <- vapply(
    vars,
    function(v) {
      return(
        if (v %in% names(ctx$codes)) ctx$codes[[v]] else "derived variable"
      )
    },
    character(1)
  )
  # Each code matches from its start, with or without the anchor "^".
  out <- gsub("(^|, )(!?)\\^", "\\1\\2", out)
  return(paste(unique(out), collapse = "; "))
}


#' Text on one line: line breaks removed
#' @noRd
.osf_one_line <- function(x) {
  return(trimws(gsub("[\r\n]+", " ", as.character(x))))
}


#' The code-list items of the enrollment criteria that read a variable
#'
#' An age or ISO-year range reads no code, so it has no item. Each distinct
#' criterion gets one item. 'Data inclusion and exclusion' names the
#' comparisons of a criterion, so the code list does not.
#' @noRd
.osf_enrollment_code_rows <- function(ctx, row) {
  out <- character()
  for (use in c("additional_inclusion", "additional_exclusion")) {
    found <- .osf_enrollment_code_entries(ctx, use)
    entries <- found$entries
    for (key in names(entries)) {
      label <- if (
        use == "additional_inclusion" ||
          .osf_prints_as_inclusion(entries[[key]])
      ) {
        "inclusion"
      } else {
        "exclusion"
      }
      out <- c(
        out,
        row(
          entries[[key]],
          label,
          .protocol_impl_variable(entries[[key]]$implementation)
        )
      )
    }
  }
  return(out)
}


#' The distinct enrollment criteria of one use that read a variable
#'
#' @param ctx The context of the OSF text.
#' @param use `"additional_inclusion"` or `"additional_exclusion"`.
#' @return A list. `entries` holds each distinct criterion by its key, and
#'   `owners` holds, by the same key, the comparisons of the enrollments that
#'   carry it.
#' @noRd
.osf_enrollment_code_entries <- function(ctx, use) {
  entries <- list()
  owners <- list()
  for (enr in ctx$spec$enrollments) {
    for (e in enr[[use]] %||% list()) {
      if ((e$type %||% "") %in% c("age_range", "isoyear_range")) {
        next
      }
      key <- paste(
        use,
        .osf_entry(e),
        .protocol_impl_variable(e$implementation)
      )
      if (!key %in% names(entries)) {
        entries[[key]] <- e
        owners[[key]] <- character()
      }
      owners[[key]] <- c(
        owners[[key]],
        as.character(ctx$comparison[[as.character(enr$id)]])
      )
    }
  }
  return(list(entries = entries, owners = owners))
}


#' @noRd
.osf_code_list <- function(ctx) {
  spec <- ctx$spec
  row <- function(entry, use, vars, categories = NULL) {
    codes <- .osf_codes(ctx, vars)
    cats <- unlist(categories)
    return(paste0(
      "- ",
      .osf_one_line(entry$name %||% ""),
      " (",
      use,
      "). ",
      if (identical(codes, "derived variable")) {
        "Derived variable, no codes."
      } else {
        paste0("Codes: ", .osf_one_line(codes), ".")
      },
      if (length(cats) > 0L) {
        paste0(
          " Categories: ",
          .osf_one_line(paste(cats, collapse = ", ")),
          "."
        )
      }
    ))
  }
  rows <- c(
    lapply(spec$inclusion_criteria$criteria %||% list(), function(e) {
      return(row(e, "inclusion", .protocol_impl_variable(e$implementation)))
    }),
    lapply(spec$exclusion_criteria %||% list(), function(e) {
      use <- if (.osf_prints_as_inclusion(e)) "inclusion" else "exclusion"
      return(row(e, use, .protocol_impl_variable(e$implementation)))
    }),
    .osf_enrollment_code_rows(ctx, row),
    lapply(spec$confounders %||% list(), function(e) {
      computed <- isTRUE(e$implementation$computed)
      vars <- if (computed) {
        e$implementation$source_variable %||%
          .protocol_impl_variable(e$implementation)
      } else {
        .protocol_impl_variable(e$implementation)
      }
      return(row(
        e,
        "covariate",
        vars,
        categories = e$categories
      ))
    }),
    lapply(spec$outcomes, function(e) {
      return(row(e, "outcome", e$implementation$variable))
    })
  )
  return(.osf_paragraphs(
    paste(unlist(rows), collapse = "\n"),
    "Each code includes all codes that start with it. Codes that start with ! are excluded from the codes listed before them."
  ))
}
