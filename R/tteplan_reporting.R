# Reporting for a TTEPlan: the TARGET reporting checklist. The console
# specification summary moved to `R/r6_tteplan_print.R` on 2026-09-22, beside
# the method that calls it. The stored-results diagnostic and the checklist
# helpers moved to `R/tteplan_reporting_helpers.R` on 2026-11-07.
#
# The first function here holds the whole body of the public method that
# carries its name, guards included. The method in
# `R/r6_tteplan_checklist.R` is a one-call delegate to it. The helpers below
# it build the header, one item each, and the item 8 participant flow.

#' Print the TARGET reporting checklist
#'
#' The body of `TTEPlan$print_target_checklist()`.
#'
#' @param plan A `TTEPlan`.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_target_checklist <- function(plan) {
  # Local bindings (avoid R CMD check NSE notes)
  criterion <- n_person_trials <- NULL # nolint
  n_intervention <- n_comparator <- NULL # nolint

  spec <- plan$spec
  if (is.null(spec)) {
    stop("plan has no spec -- set plan$spec first", call. = FALSE)
  }
  .tte_assert_one_s1_run(plan, "print_target_checklist()")
  .tte_assert_one_s2_run(plan, "print_target_checklist()")
  .tte_assert_horizon_rule_current(plan, "print_target_checklist()")

  .target_print_header(spec)

  # --- ABSTRACT ---
  cat(strrep("\u2500", 59), "\n")
  cat(.target_bold("ABSTRACT"), "\n")
  cat(strrep("\u2500", 59), "\n\n")

  .target_item(
    "1",
    "a",
    "Identify that the study attempts to emulate a target trial.",
    "Readers should be able to identify from the abstract that the study used observational data to emulate a target trial."
  )

  .target_item(
    "1",
    "b",
    "Report the data sources used for emulation.",
    "Knowledge of the data sources provides context for assessing robustness and generalizability.",
    if (!is.null(spec$study$title)) spec$study$title
  )

  .target_item(
    "1",
    "c",
    "Key assumptions, methods, and findings.",
    "Summarize the key assumptions, statistical methods, and main findings."
  )

  # --- INTRODUCTION ---
  cat(strrep("\u2500", 59), "\n")
  cat(.target_bold("INTRODUCTION"), "\n")
  cat(strrep("\u2500", 59), "\n\n")

  .target_item(
    "2",
    NULL,
    "Scientific background and rationale.",
    "Describe the scientific background and rationale for the study."
  )

  .target_item(
    "3",
    NULL,
    "Causal question.",
    "State the specific causal question the study aims to address.",
    spec$study$description
  )

  .target_item(
    "4",
    NULL,
    "Rationale for target trial emulation approach.",
    "Explain why a target trial emulation was used instead of a randomized trial."
  )

  # --- METHODS ---
  cat(strrep("\u2500", 59), "\n")
  cat(.target_bold("METHODS \u2014 TARGET TRIAL SPECIFICATION"), "\n")
  cat(strrep("\u2500", 59), "\n\n")

  .target_item(
    "5",
    NULL,
    "Data sources.",
    "Cite the data sources used for the analyses and for each one describe the following: original purpose, type, the geographic locations, setting and time period. If relevant, describe how the data were linked or pooled."
  )

  # 6a: Eligibility
  elig_text <- .target_6a_text(plan, spec)
  .target_item(
    "6",
    "a",
    "Describe the eligibility criteria.",
    "The eligibility criteria indicate who would be eligible for the target trial, including any washout or run-in periods.",
    elig_text
  )

  # 6b: Treatment strategies
  treat_text <- .target_6b_text(spec)
  .target_item(
    "6",
    "b",
    "Describe the treatment strategies being compared.",
    "Clearly describe each treatment strategy, including dose, route, frequency, and duration.",
    treat_text
  )

  # 6c: Assignment
  # Items 6c and 7c share the sentences that `assign_ctx` holds.
  assign_ctx <- .target_assign_context(plan, spec)
  assign_text <- .target_assign_paragraph(
    assign_ctx,
    intervention_line = "Every intervention individual entered its trial. ",
    ipw_line = "Inverse probability weighting then adjusted for confounding by the remaining measured covariates, taken at the recruiting week, and by the enrollment period."
  )
  .target_item(
    "6",
    "c",
    "Describe the assignment procedures.",
    "Describe how individuals were assigned to treatment strategies in the emulated trial.",
    assign_text
  )

  # 6d: Follow-up. The start and the stop events are the ones
  # `s5_prepare_outcome()` applies. Protocol deviation stops per-protocol
  # follow-up only.
  fu_text <- .target_6d_text(spec)
  .target_item(
    "6",
    "d",
    "Describe the start and end of follow-up.",
    "Define when follow-up begins and the criteria for its end.",
    fu_text
  )

  # 6e: Outcomes
  out_text <- .target_6e_text(spec)
  .target_item(
    "6",
    "e",
    "Describe the outcomes.",
    "Define the primary and secondary outcomes.",
    out_text
  )

  # 6f: Causal contrasts. `.target_estimands()` holds the estimands that
  # item 6f recognises, and the item 7a-h narrative reads the same list.
  est <- .target_estimands()
  .target_item(
    "6",
    "f",
    "Describe the causal contrasts (estimands).",
    "Specify the causal estimand (e.g., intention-to-treat, per-protocol).",
    paste0(
      "Supported: ",
      paste(est$render[est$planned], collapse = ", "),
      ". Not supported: ",
      paste(est$render[!est$planned], collapse = ", "),
      "."
    )
  )

  # 6g: Confounders
  conf_text <- .target_6g_text(plan, spec)
  .target_item(
    "6",
    "g",
    "Describe assumptions and confounders.",
    "Assumptions for valid causal inference include no unmeasured confounding, positivity, consistency, and correct model specification.",
    conf_text
  )

  # 6h: Analysis plan
  ipcw_settings <- .target_6h_settings(plan)
  .target_item(
    "6",
    "h",
    "Describe the data analysis plan.",
    "Describe the statistical methods, including how weights were estimated, models fitted, and sensitivity analyses planned.",
    .target_6h_text(spec, ipcw_settings)
  )

  incl_7a_text <- .target_7a_inclusion_text(spec)

  # 7a-7h: Emulation
  cat(strrep("\u2500", 59), "\n")
  cat(.target_bold("METHODS \u2014 EMULATION"), "\n")
  cat(strrep("\u2500", 59), "\n\n")

  .target_item(
    "7",
    "a-h",
    "Describe how each specification element was emulated.",
    "For each element (6a-6h), describe how it was emulated using the observational data, including any deviations from the target trial.",
    .target_7_text(plan, assign_ctx, est, incl_7a_text)
  )

  # --- RESULTS ---
  cat(strrep("\u2500", 59), "\n")
  cat(.target_bold("RESULTS"), "\n")
  cat(strrep("\u2500", 59), "\n\n")

  item8_text <- .target_item8_text(plan)
  .target_item(
    "8",
    NULL,
    "Participant selection (flow diagram).",
    "Provide a flow diagram or description of participant selection.",
    item8_text
  )

  .target_item(
    "9",
    NULL,
    "Baseline data.",
    "Report baseline characteristics for each treatment group.",
    "Available via TTEEnrollment$table1(ipw_col)."
  )

  .target_item(
    "10",
    NULL,
    "Follow-up summary.",
    "Report summary measures of follow-up time.",
    "Available via TTEEnrollment$summary(pretty = TRUE)."
  )

  .target_item(
    "11",
    NULL,
    "Missing data.",
    "Report the amount of missing data and methods used to handle it.",
    paste0(
      "Missing entry value: single imputation by the plan's impute_fn; ",
      "the default performs one hot-deck draw via $s1_impute_confounders().\n",
      "Missing follow-up value: carried forward from the last observed value ",
      "via $s1b_fill_followup_confounders().\n",
      "Counts of filled rows and person-trials per enrollment: ",
      "tteenrollment_fill_summary()."
    )
  )

  .target_item(
    "12",
    NULL,
    "Outcome frequencies.",
    "Report outcome event counts and rates.",
    "Available via TTEEnrollment$rates(weight_col)."
  )

  .target_item(
    "13",
    NULL,
    "Effect estimates.",
    "Report estimated effects with confidence intervals.",
    paste0(
      "Relative effect: TTEEnrollment$irr(weight_col). ",
      "Absolute effect: TTEEnrollment$risk_difference(weight_col), the risk difference and the number needed to treat."
    )
  )

  .target_item(
    "14",
    NULL,
    "Sensitivity analyses.",
    "Report results of any sensitivity analyses."
  )

  # --- DISCUSSION ---
  cat(strrep("\u2500", 59), "\n")
  cat(.target_bold("DISCUSSION"), "\n")
  cat(strrep("\u2500", 59), "\n\n")

  .target_item(
    "15",
    NULL,
    "Interpretation.",
    "Interpret results considering the study objectives, limitations, and context."
  )

  .target_item(
    "16",
    NULL,
    "Limitations.",
    "Discuss limitations, including potential sources of bias and unmeasured confounding."
  )

  # --- OTHER ---
  cat(strrep("\u2500", 59), "\n")
  cat(.target_bold("OTHER"), "\n")
  cat(strrep("\u2500", 59), "\n\n")

  for (num in 17:21) {
    titles <- c(
      "Ethics approval.",
      "Study registration.",
      "Data availability.",
      "Funding.",
      "Conflicts of interest."
    )
    .target_item(
      as.character(num),
      NULL,
      titles[num - 16],
      "Report as per standard guidelines."
    )
  }

  return(invisible(NULL))
}

#' The ANSI escape that sets a string in bold.
#' @noRd
.target_bold <- function(x) {
  return(paste0("\033[1m", x, "\033[0m"))
}

#' The ANSI escape that sets a string in dim.
#' @noRd
.target_dim <- function(x) {
  return(paste0("\033[2m", x, "\033[0m"))
}

#' The ANSI escape that sets a string in red.
#' @noRd
.target_red <- function(x) {
  return(paste0("\033[31m", x, "\033[0m"))
}

#' The ANSI escape that sets a string in cyan.
#' @noRd
.target_cyan <- function(x) {
  return(paste0("\033[36m", x, "\033[0m"))
}

#' Print the checklist header: the title, the reference, the plan title and
#' the date.
#'
#' @param spec The spec list.
#' @return `invisible(NULL)`.
#' @noRd
.target_print_header <- function(spec) {
  cat(strrep("\u2550", 59), "\n")
  cat("          TARGET CHECKLIST \u2014 Transparent Reporting of\n")
  cat("     Observational Studies Emulating a Target Trial (2025)\n")
  cat(strrep("\u2550", 59), "\n")
  cat("\n")
  cat("Reference: Cashin AG, Hansford HJ, Hern\u00e1n MA, et al. TARGET\n")
  cat("Statement. JAMA. 2025;334(12):1084-1093.\n")
  cat("doi:10.1001/jama.2025.13350\n")
  cat("\n")
  if (!is.null(spec$study$title)) {
    cat("Generated from TTEPlan:", spec$study$title, "\n")
  }
  cat("Date:", format(Sys.Date(), "%Y-%m-%d"), "\n")
  cat("\n")
  return(invisible(NULL))
}

#' Print one checklist item: its title, its guidance, the text from the spec
#' when there is one, and the fill-in prompt.
#'
#' @param num,sub The item number and its letter, or NULL.
#' @param title,guidance The item title and the TARGET guidance.
#' @param auto_content Character(1) or NULL, the text from the spec.
#' @return NULL, from `cat()`.
#' @noRd
.target_item <- function(num, sub, title, guidance, auto_content = NULL) {
  label <- if (!is.null(sub)) paste0(num, sub) else as.character(num)
  cat(.target_bold(paste0("Item ", label, ". ")), title, "\n\n", sep = "")
  cat(.target_dim(paste0("   Guidance: ", guidance)), "\n\n")
  if (!is.null(auto_content) && nchar(auto_content) > 0) {
    cat("   From spec:\n")
    lines <- strsplit(auto_content, "\n")[[1]]
    for (l in lines) {
      cat("   ", l, "\n")
    }
    cat("\n")
  }
  return(cat("   >> [FILL IN]\n\n"))
}

# A global criterion and an enrollment's own criterion take the same line,
# so one helper renders both.
# Item 7a lists the same criteria in prose, so it calls `.target_incl_desc()`
# and `.target_enr_incl_desc()` without the "Inclusion: " label.

#' The `Inclusion: ` line of item 6a for one criterion.
#' @noRd
.target_incl_line <- function(ic) {
  return(paste0("Inclusion: ", .target_incl_desc(ic)))
}

#' One inclusion criterion as a description: its name, variable, window and
#' rule.
#' @noRd
.target_incl_desc <- function(ic) {
  return(paste0(
    ic$name,
    " (variable: ",
    ic$implementation$source_variable_combined %||%
      ic$implementation$source_variable,
    ", window: ",
    .tte_inclusion_window_human(ic$implementation),
    if (identical(.tte_entry_type(ic), "has_event")) {
      ", rule: at least one event in the window"
    } else {
      .tte_checklist_rule(ic$implementation)
    },
    ")"
  ))
}

#' The `Exclusion: ` line of item 6a for one criterion.
#' @noRd
.target_excl_line <- function(ec) {
  return(paste0(
    "Exclusion: ",
    ec$name,
    " (variable: ",
    ec$implementation$source_variable_combined %||%
      ec$implementation$source_variable,
    ", window: ",
    .format_window_human(ec$implementation),
    .tte_checklist_rule(ec$implementation),
    ")"
  ))
}

#' One inclusion criterion of an enrollment as a description. An age range
#' and an ISO year range have their own form.
#' @noRd
.target_enr_incl_desc <- function(ai) {
  type <- .tte_entry_type(ai)
  if (identical(type, "age_range")) {
    return(paste0(
      "Age: ",
      ai$min,
      "-",
      ai$max,
      " (variable: ",
      ai$implementation$variable,
      ")"
    ))
  }
  if (identical(type, "isoyear_range")) {
    return(paste0("ISO years: ", ai$min, "-", ai$max))
  }
  return(.target_incl_desc(ai))
}

#' The text of item 6a: the global criteria, the criteria that each
#' enrollment adds, and the lines of the rare-condition rule.
#'
#' @param plan A `TTEPlan`.
#' @param spec The spec list.
#' @return Character(1), or NULL when there is no criterion.
#' @noRd
.target_6a_text <- function(plan, spec) {
  # A spec without global ISO years still has criteria to list.
  elig_text <- NULL
  parts <- character()
  iso <- spec$inclusion_criteria$isoyears
  if (!is.null(iso)) {
    parts <- paste0("- ISO years: ", iso[1], "-", iso[2])
  }
  for (ic in spec[["inclusion_criteria"]][["criteria"]] %||% list()) {
    parts <- c(parts, paste0("- ", .target_incl_line(ic)))
  }
  for (ec in spec$exclusion_criteria %||% list()) {
    parts <- c(parts, paste0("- ", .target_excl_line(ec)))
  }
  parts <- c(parts, .target_6a_enrollment_lines(spec))
  # The rare-condition rule applies after every criterion above, in every
  # enrollment. Its lines come from the frozen decision.
  parts <- c(parts, .tte_sparse_6a_lines(plan))
  if (length(parts) > 0L) {
    elig_text <- paste(parts, collapse = "\n")
  }
  return(elig_text)
}

#' The item 6a lines of the criteria that each enrollment adds.
#'
#' @param spec The spec list.
#' @return Character.
#' @noRd
.target_6a_enrollment_lines <- function(spec) {
  # Each enrollment adds its own criteria to the global ones above.
  # Enrollments that add the same criteria share one block, in the order
  # the first of them appears in the spec.
  blocks <- list()
  for (enr in spec$enrollments %||% list()) {
    enr_parts <- character()
    for (ai in enr$additional_inclusion %||% list()) {
      enr_parts <- c(
        enr_parts,
        if (isTRUE(.tte_entry_type(ai) %in% c("age_range", "isoyear_range"))) {
          .target_enr_incl_desc(ai)
        } else {
          .target_incl_line(ai)
        }
      )
    }
    for (ae in enr$additional_exclusion %||% list()) {
      enr_parts <- c(enr_parts, .target_excl_line(ae))
    }
    if (length(enr_parts) > 0L) {
      key <- paste(enr_parts, collapse = "\n")
      blocks[[key]] <- list(
        ids = c(blocks[[key]]$ids, enr$id),
        lines = enr_parts
      )
    }
  }
  parts <- character()
  for (b in blocks) {
    parts <- c(
      parts,
      paste0(
        if (length(b$ids) == 1L) "- Enrollment " else "- Enrollments ",
        paste0("'", b$ids, "'", collapse = ", "),
        if (length(b$ids) == 1L) " adds:" else " add:"
      ),
      paste0("  - ", b$lines)
    )
  }
  return(parts)
}

#' The text of item 6b: the arms and the ratio of each enrollment.
#'
#' @param spec The spec list.
#' @return Character(1), or NULL.
#' @noRd
.target_6b_text <- function(spec) {
  treat_text <- NULL
  if (!is.null(spec$enrollments)) {
    parts <- character()
    for (enr in spec$enrollments) {
      tx <- enr$treatment
      parts <- c(
        parts,
        paste0(
          "Enrollment '",
          enr$id,
          "': ",
          tx$arms$intervention,
          " vs ",
          tx$arms$comparator,
          " (variable: ",
          tx$implementation$variable,
          ", comparator-to-intervention ratio: ",
          tx$implementation$comparator_to_intervention_ratio,
          ":1)"
        )
      )
    }
    treat_text <- paste(parts, collapse = "\n")
  }
  return(treat_text)
}

#' The parts of the assignment paragraph that items 6c and 7c share.
#'
#' @param plan A `TTEPlan`.
#' @param spec The spec list.
#' @return A list: `assign_parts`, `pw_weeks`, `stratum_text`,
#'   `no_pairing_text` and `seed_text`.
#' @noRd
.target_assign_context <- function(plan, spec) {
  assign_parts <- character()
  for (enr in spec$enrollments) {
    ratio <- enr$treatment$implementation$comparator_to_intervention_ratio
    assign_parts <- c(
      assign_parts,
      sprintf(
        "In enrollment %s, the draw took %s times that trial's count of intervention individuals.",
        enr$id,
        format(ratio, trim = TRUE)
      )
    )
  }
  # The stratum of the draw, in words. `sample()` runs inside one
  # `enrollment_period_id` group, and `enrollment_period_id` is the week index
  # divided by `period_width`. The stratum is therefore the enrollment period,
  # and the enrollment period is the only stratum. A width of 1 makes the
  # enrollment period one week, so the two
  # readings differ and the text has to say which one it describes.
  #
  # Do not write the two-word grouping expression here. Its literal text
  # is what `test-no_na_period_key_in_aggregates.R` scans this file for,
  # and a comment is not a call site.
  pw <- as.integer(plan$period_width)
  pw_weeks <- paste0(pw, if (pw == 1L) " week" else " weeks")
  stratum_text <- if (pw > 1L) {
    paste0(
      "Each sequential trial was one enrollment period of ",
      pw_weeks,
      ". ",
      "The sampling was stratified by trial, and not by week. ",
      "The entry weeks of two individuals in one trial therefore differed by up to ",
      pw - 1L,
      if (pw == 2L) " week. " else " weeks. ",
      "The draw read no other variable. "
    )
  } else {
    paste0(
      "Each sequential trial was one entry week, so the sampling was ",
      "stratified by week. ",
      "The draw read no other variable. "
    )
  }
  # The draw is one sample per trial, sized from that trial's intervention
  # count. It pairs nothing, so no matched set exists to condition on.
  # `survey::svydesign(ids = ~person_id_var)` clusters the variance on
  # person, and the trial `enrollment_period_id` enters the outcome model as
  # a covariate through `.tte_time_term()`: a natural spline from 4 trials, a
  # factor from 2, and no term for one trial. Both are what a non-matched
  # stratified sample needs, and neither is a matched-set stratum.
  no_pairing_text <- paste0(
    "The draw took one sample per trial. ",
    "It attached no comparator individual to an intervention individual, ",
    "so it formed no matched set. ",
    "No later step conditions on one. ",
    "A person can be an intervention individual in one trial and a ",
    "comparator individual in another. "
  )
  # `tteplan_read_spec()` refuses an enrollment without a seed, so every
  # enrollment states one.
  seed_text <- "The draw ran from a stated seed. "
  return(list(
    assign_parts = assign_parts,
    pw_weeks = pw_weeks,
    stratum_text = stratum_text,
    no_pairing_text = no_pairing_text,
    seed_text = seed_text
  ))
}

#' `.target_assign_paragraph()` holds the sentences that items 6c and 7c share. Each
#' caller passes only the parts that differ, so the two paragraphs cannot
#' drift apart.
#'
#' @param ctx The list from `.target_assign_context()`.
#' @noRd
.target_assign_paragraph <- function(
  ctx,
  lead = "",
  alternative = "",
  intervention_line = "",
  computation_line = "",
  ipw_line = ""
) {
  return(paste0(
    lead,
    "Comparator individuals entered by incidence density sampling within each sequential trial. ",
    alternative,
    ctx$seed_text,
    ctx$stratum_text,
    intervention_line,
    paste(ctx$assign_parts, collapse = " "),
    " Where a trial held fewer comparator individuals than that, the draw took all of them. ",
    ctx$no_pairing_text,
    computation_line,
    ipw_line
  ))
}

#' The text of item 6d: the start and the end of follow-up, and each
#' horizon.
#'
#' @param spec The spec list.
#' @return Character(1), or NULL.
#' @noRd
.target_6d_text <- function(spec) {
  fu_text <- NULL
  if (!is.null(spec$follow_up)) {
    parts <- vapply(
      spec$follow_up,
      function(fu) {
        return(paste0(
          fu$label,
          " (",
          fu$weeks,
          " weeks)",
          .tte_follow_up_scope(fu)
        ))
      },
      character(1)
    )
    fu_text <- paste(
      c(
        paste0(
          "Follow-up started at time zero. ",
          .TTE_TIME_ZERO_DEFINITION,
          " Follow-up ended at the earliest of the outcome ",
          "event, death, loss to follow-up, the administrative end of the data, and ",
          "the end of the follow-up horizon. Per-protocol follow-up also ended ",
          "at protocol deviation, at the start of the first week beyond the ",
          "arm's tolerance. A person-trial whose deviation fell at time zero ",
          "contributed no per-protocol follow-up."
        ),
        paste0("Horizon: ", parts)
      ),
      collapse = "\n"
    )
  }
  return(fu_text)
}

#' The text of item 6e: each outcome and its variable.
#'
#' @param spec The spec list.
#' @return Character(1), or NULL.
#' @noRd
.target_6e_text <- function(spec) {
  out_text <- NULL
  if (!is.null(spec$outcomes)) {
    parts <- vapply(
      spec$outcomes,
      function(o) {
        # `variable` may be a multi-source list (e.g. an outcome
        # ascertained from ICD-10 OR a quality registry); collapse
        # so the result is always a length-1 string for vapply.
        return(paste0(
          o$name,
          " (variable: ",
          paste(unlist(o$implementation$variable), collapse = " + "),
          ")"
        ))
      },
      character(1)
    )
    out_text <- paste(parts, collapse = "\n")
  }
  return(out_text)
}

#' The estimands that item 6f recognises, and how the pipeline gets each.
#'
#' @return A list: `e6f`, `note`, `how`, `planned` and `render`.
#' @noRd
.target_estimands <- function() {
  #
  # `.TTE_ESTIMANDS` (R/r6_tteplan_pipeline.R) is the set the pipeline builds.
  # s2 writes one analysis file per member, and s3 reads one weight column per
  # member. This item and the item 7a-h narrative below both read that
  # constant, so neither can name an estimand the pipeline does not build.
  #
  # `est_6f` is every estimand item 6f recognises. `est_note` says how this
  # pipeline gets each one, and `est_how` is the narrative sentence for each.
  #
  # The register is the design, not completed work. `tte_stage()` prints this
  # checklist after s1, before any estimate exists.
  est_6f <- c(
    pp = "per-protocol",
    itt = "intention-to-treat",
    at = "as-treated"
  )
  est_note <- c(
    pp = "IPW + IPCW-PP",
    itt = "baseline IPW",
    at = "needs time-varying IPW"
  )
  est_how <- c(
    pp = paste0(
      "The per-protocol estimand censors an individual when the run of ",
      "consecutive weeks off the assigned strategy exceeds the arm's ",
      "tolerance. A missing treatment status counts as off the strategy. ",
      "It weights by the inverse probability of ",
      "censoring, which adjusts for the potential informativeness of that ",
      "censoring (Hern\u00e1n and Robins, 2016; Danaei et al., 2013). "
    ),
    itt = paste0(
      "The intention-to-treat estimand keeps an individual in the assigned ",
      "arm for the whole of follow-up. It weights by the baseline inverse ",
      "probability of treatment alone. "
    ),
    at = ""
  )
  est_planned <- names(est_6f) %in% names(.TTE_ESTIMANDS)
  est_render <- paste0(est_6f, " (", est_note, ")")
  return(list(
    e6f = est_6f,
    note = est_note,
    how = est_how,
    planned = est_planned,
    render = est_render
  ))
}

#' Join words as `a, b and c`.
#' @noRd
.target_est_join <- function(x) {
  if (length(x) < 2L) {
    return(paste(x, collapse = ""))
  }
  return(paste0(
    paste(x[-length(x)], collapse = ", "),
    " and ",
    x[length(x)]
  ))
}

#' The text of item 6g: the final adjustment set, the confounders the
#' rare-condition rule excluded, and the models the set enters.
#'
#' @param plan A `TTEPlan`.
#' @param spec The spec list.
#' @return Character(1), or NULL.
#' @noRd
.target_6g_text <- function(plan, spec) {
  conf_text <- NULL
  if (!is.null(spec$confounders)) {
    # The final adjustment set: the confounders the rare-condition rule did
    # not make exclusion criteria.
    parts <- vapply(
      .tte_sparse_keep_confounders(plan, spec$confounders),
      function(c) {
        impl <- c$implementation
        if (isTRUE(impl$computed)) {
          return(paste0(
            c$name,
            " (computed from: ",
            impl$source_variable_combined %||% impl$source_variable,
            ", window: ",
            .format_window_human(impl),
            ")"
          ))
        } else {
          return(paste0(c$name, " (variable: ", impl$variable, ")"))
        }
      },
      character(1)
    )
    # The last line says which models the listed set enters.
    conf_text <- paste(
      c(parts, .tte_sparse_6g_lines(plan), .TTE_ADJUSTMENT_SET_MODELS),
      collapse = "\n"
    )
  }
  return(conf_text)
}

#' The censoring-model settings of item 6h, without the feasibility
#' horizon ETTs.
#'
#' @param plan A `TTEPlan`.
#' @return The list from `.target_6h_ipcw_settings()`.
#' @noRd
.target_6h_settings <- function(plan) {
  # A feasibility-horizon ETT reports nothing, so item 6h does not name it.
  ipcw_opts <- .plan_ipcw_pp_options(plan)
  feasibility_ids <- .plan_ett_feasibility_ids(plan)
  if (length(feasibility_ids) > 0L) {
    ipcw_opts <- ipcw_opts[!names(ipcw_opts) %in% feasibility_ids]
  }
  return(.target_6h_ipcw_settings(ipcw_opts))
}

#' The text of item 6h, the data analysis plan.
#'
#' @param spec The spec list.
#' @param ipcw_settings The list from `.target_6h_settings()`.
#' @return Character(1).
#' @noRd
.target_6h_text <- function(spec, ipcw_settings) {
  return(paste0(
    "Treatment weights were estimated using stabilized inverse probability weights derived from a logistic regression model ",
    "for the probability of treatment assignment conditional on measured baseline covariates and the enrollment period, fitted on baseline rows only. ",
    "Per-protocol follow-up was censored at protocol deviation, a run of discordant weeks longer than the arm's tolerance, and at loss to follow-up. ",
    "Inverse probability of censoring weights adjusted for informative censoring. ",
    "The estimator follows Hern\u00e1n and Robins (2016) and Danaei et al. (2013). ",
    "The censoring weight was the product of three factors. ",
    # The two s2 settings, as s2 recorded them on each per-protocol
    # analysis file and s3 carried them into `results_ett`.
    ipcw_settings[["by_arm"]],
    # `s6_ipcw_pp()`: loss on the rows without an event or a competing death,
    # deviation on those rows that were not lost, and the time-zero model on
    # `$time_zero_deviation`.
    "The first factor came from a model for loss to follow-up, fitted on the follow-up intervals without an outcome event or a death. ",
    "The second factor came from a model for protocol deviation, fitted on the intervals without an outcome event or a death that were not lost to follow-up. ",
    "Both were complementary log-log models with a person-time offset. ",
    ipcw_settings[["gam"]],
    # The censoring and outcome time terms come from `.tte_time_term()`.
    # The thresholds below are its thresholds.
    "Each included the most recently updated confounder values and two time terms: the time since time zero, and the calendar period of follow-up. ",
    "A follow-up interval ended early when a confounder value differed from the week before, and a new one started in that week. ",
    "A deviation at the start of a week was therefore modelled with the confounder values up to the week before. ",
    "Values recorded in the week of the deviation were not used, because weekly data do not show which came first. ",
    "In a generalized additive model, a time term was a smooth function when it had 10 or more distinct values in the model's data. ",
    "Otherwise, with 4 or more distinct values it was a natural cubic spline with 3 degrees of freedom. ",
    "With 2 or 3 it was a categorical term, and with one value it was omitted. ",
    "The numerator of each of these two factors came from a second model that included only the time since time zero. ",
    "A numerator covariate must also be in the outcome model, which did not include the calendar period of follow-up. ",
    "The third factor came from a logistic model for a deviation at time zero, conditional on the confounders in the last week before time zero and the enrollment period. ",
    "It was fitted on every person-trial of the arm, or of both arms pooled, including those whose deviation at time zero left them no follow-up. ",
    "Its numerator was the proportion of those person-trials that deviated at time zero. ",
    "The deviation model was fitted only on intervals not lost to follow-up. ",
    "The product of the three modelled uncensoring probabilities was therefore the joint probability of remaining uncensored. ",
    "The primary outcome model was a weighted Poisson regression (quasipoisson family) with a person-time offset. ",
    "It adjusted for two time terms: the time since time zero, and the trial index, which numbers the enrollment period of each trial. ",
    "Each of these terms was a natural cubic spline with 3 degrees of freedom when it had 4 or more distinct values. ",
    "With 2 or 3 distinct values it was a categorical term, and with one value it was omitted. ",
    "The model was fitted via survey-weighted generalized linear models with person-level clustered standard errors. ",
    "To reduce the influence of near-violations of the positivity assumption, the treatment weight was truncated at the 1st and 99th percentiles for the intention-to-treat analysis. ",
    "For the per-protocol analysis, the product of the untruncated treatment weight and the censoring weight was truncated at the same percentiles. ",
    "The absolute effect was the risk difference, the risk in the intervention arm minus the risk in the comparator arm. ",
    "The risk was the weighted cumulative incidence of the outcome, from the Aalen-Johansen estimator. ",
    "Death without the outcome was a competing event, and end of observation censored follow-up. ",
    "The risk difference was therefore a total effect, which includes an effect of the treatment through death. ",
    "The ",
    format(100 * .s3_conf_level(spec)),
    "% confidence interval of the risk difference was the percentile interval of ",
    .S3_RD_N_BOOT,
    " bootstrap replicates that resampled persons, not person-trials. ",
    "The number needed to treat was the negative reciprocal of the risk difference, reported as the number needed to treat for benefit or for harm according to its sign. ",
    .plan_horizon_rule_text(spec)
  ))
}

#' The inclusion criteria sentence of item 7a.
#'
#' @param spec The spec list.
#' @return Character(1).
#' @noRd
.target_7a_inclusion_text <- function(spec) {
  # 7a lists the inclusion criteria of the spec, as item 6a does. An
  # enrollment's own criteria name that enrollment. Enrollments that add the
  # same criteria share one entry.
  iso <- spec$inclusion_criteria$isoyears
  incl_7a <- character()
  if (!is.null(iso)) {
    incl_7a <- paste0("ISO years: ", iso[1], "-", iso[2])
  }
  for (ic in spec[["inclusion_criteria"]][["criteria"]] %||% list()) {
    incl_7a <- c(incl_7a, .target_incl_desc(ic))
  }
  enr_7a <- list()
  for (enr in spec$enrollments %||% list()) {
    descs <- vapply(
      enr$additional_inclusion %||% list(),
      .target_enr_incl_desc,
      character(1)
    )
    if (length(descs) > 0L) {
      key <- paste(descs, collapse = " and ")
      enr_7a[[key]] <- c(enr_7a[[key]], enr$id)
    }
  }
  for (key in names(enr_7a)) {
    ids <- enr_7a[[key]]
    incl_7a <- c(
      incl_7a,
      paste0(
        if (length(ids) == 1L) "in enrollment " else "in enrollments ",
        paste0("'", ids, "'", collapse = ", "),
        ", ",
        key
      )
    )
  }
  incl_7a_text <- if (length(incl_7a) > 0L) {
    paste0(
      "The inclusion criteria were: ",
      paste(incl_7a, collapse = "; "),
      ". "
    )
  } else {
    "The specification stated no inclusion criteria. "
  }
  return(incl_7a_text)
}

#' The text of item 7a-h: how each specification element was emulated.
#'
#' @param plan A `TTEPlan`.
#' @param ctx The list from `.target_assign_context()`.
#' @param est The list from `.target_estimands()`.
#' @param incl_7a_text The sentence from `.target_7a_inclusion_text()`.
#' @return Character(1).
#' @noRd
.target_7_text <- function(plan, ctx, est, incl_7a_text) {
  return(paste0(
    "Each element of the target trial specification (items 6a\u2013h) was emulated using the observational registry data as follows. ",
    # 7a: Eligibility
    "Eligibility (6a): Eligibility was assessed in every week of the person-week skeleton. ",
    "Consecutive weeks were then grouped into enrollment periods of ",
    ctx$pw_weeks,
    ", and each period defined one sequential trial. ",
    "A person could be eligible in some weeks of a period and not in others. ",
    "Individuals entered the pool of eligible person-trials if they met the inclusion criteria and had not met any exclusion criterion ",
    "(e.g., no prior intervention within the specified washout window, no prior outcome event within the lookback window or over the lifetime, as defined in the specification). ",
    incl_7a_text,
    "Exclusion criteria were evaluated cumulatively, and the number of persons and person-trials remaining after each criterion was recorded for the participant flow diagram. ",
    # The methods sentences of the rare-condition rule, or nothing.
    .tte_sparse_methods_text(plan),
    # 7b: Treatment strategies
    "Treatment strategies (6b): Treatment status was determined from registry data in every week of the person-week skeleton. ",
    "The treatment variable and its values came from the study configuration. ",
    "Arm assignment within a period used only the weeks in which the person was eligible and on one of the two protocol arms. ",
    "A person entered the intervention arm if at least one of those weeks was on the intervention treatment. ",
    "A person entered the comparator arm if all of those weeks were on the comparator treatment. ",
    "A person with no such week was ineligible for that period's trial and entered neither arm. ",
    "Initiation anywhere within the period enrolled the person in that period's trial, and follow-up started at time zero. ",
    "The enrollment period width, ",
    ctx$pw_weeks,
    ", determines the granularity of sequential trial entry. ",
    "A narrower period shortens the wait between the recruiting week and time zero, at the cost of fewer eligible individuals per trial. ",
    "No grace period was implemented. ",
    "The period provides slack for the timing of initiation at enrollment only. ",
    "Per-protocol follow-up stopped at the week in which the run of consecutive weeks off the assigned strategy exceeded the arm's tolerance. A missing treatment status counted as off the strategy. ",
    # 7c: Assignment
    .target_assign_paragraph(
      ctx,
      lead = "Assignment (6c): ",
      alternative = "The alternative keeps every eligible non-initiator and adjusts with inverse probability weighting alone (Danaei et al., 2013). ",
      computation_line = "The draw bounds the computation for a large registry dataset. ",
      ipw_line = "Inverse probability weighting on the covariates taken at the recruiting week and on the enrollment period then adjusted for confounding. "
    ),
    # 7d: Follow-up
    "Follow-up (6d): Follow-up started at time zero. ",
    .TTE_TIME_ZERO_DEFINITION,
    " ",
    "Follow-up ended at the earliest of the outcome event, death, loss to follow-up, administrative censoring, or the pre-specified maximum follow-up duration. ",
    "Per-protocol follow-up also ended at protocol deviation, at the start of the week in which the run of consecutive weeks off the assigned strategy exceeded the arm's tolerance. ",
    "A person-trial whose deviation fell at time zero contributed no per-protocol follow-up, and the censoring weights included it (6h). ",
    # 7e: Outcomes
    "Outcomes (6e): Outcome events were identified from registry data using the variables specified in the study configuration. ",
    "An event was recorded at the first time period in which the outcome indicator was observed. ",
    # 7f: Causal contrasts. Design register: this prints before s2 and s3
    # run, so it says what the design plans, not what was estimated.
    "Causal contrasts (6f): The design specifies ",
    .target_est_join(est$e6f[est$planned]),
    " estimands; ",
    .target_est_join(est$e6f[!est$planned]),
    " analyses are not planned. ",
    paste(est$how[est$planned], collapse = ""),
    # 7g: Confounders
    "Confounders (6g): Baseline confounders were read at the recruiting week, the earliest week of the enrollment period in which the person was eligible and on one of the two protocol arms. ",
    "For computed confounders (e.g., rolling-window indicators), values were derived from the specified source variable over the lookback window preceding trial entry. ",
    "Missing baseline confounder values were singly imputed at trial entry by the plan's impute_fn; the default is a single hot-deck draw from the observed distribution of that confounder. ",
    "A later missing weekly value was carried forward from the last observed value of the same person, from the recruiting week on. ",
    "A person-trial kept its imputed entry value until the first week with an observed value. ",
    "The count of filled rows and person-trials was reported per enrollment by tteenrollment_fill_summary(). ",
    # 7h: Analysis
    "Analysis (6h): The analysis followed the two-stage weighting approach described in items 6c and 6f. ",
    "It combined baseline inverse probability of treatment weights with censoring weights for the per-protocol estimand ",
    "(Hern\u00e1n and Robins, 2016; Danaei et al., 2013). ",
    "The censoring weight had one factor each for loss to follow-up, protocol deviation and deviation at time zero."
  ))
}

#' The text of item 8: the participant flow of each enrollment, or the
#' placeholder.
#'
#' @param plan A `TTEPlan`.
#' @return Character(1).
#' @noRd
.target_item8_text <- function(plan) {
  # Item 8: auto-populate from the stored attrition rows if available.
  # `.attrition_overall()` is the one aggregation rule, shared with the
  # CONSORT diagram and the attrition sheet. It reads the global rows, and
  # each of those already counts across every trial. A sum over both sets
  # counts every person-trial of that criterion twice.
  #
  # A PER-STEP LINE CARRIES THE TOTAL AND NO ARM COUNT.
  # `.s1_compute_attrition()` re-derives the arm at every cumulative
  # eligibility level, and the arm is `any()` over the weeks that are still
  # eligible. A criterion that makes weeks ineligible can therefore move a
  # person-trial from the intervention arm to the comparator arm, instead of
  # out of the cohort. The difference of two levels is then negative for one
  # arm. Item 8 goes into a paper, so it prints no such difference.
  #
  # Arm counts belong to a LEVEL. This prints them at three levels: the
  # eligible cohort, the comparator draw and the analysis dataset.
  # `R/consort.R` prints the same three.
  item8_text <- NULL
  item8_all <- plan$get_attrition()
  item8_parts <- character()
  flow_complete <- TRUE
  for (enr_id in unique(item8_all$enrollment_id)) {
    enr_parts <- .target_item8_enrollment(plan, enr_id)
    # NULL means one criterion carries no global row. Item 8 is all or
    # nothing across enrollments.
    if (is.null(enr_parts)) {
      flow_complete <- FALSE
      break
    }
    item8_parts <- c(item8_parts, enr_parts)
  }
  if (flow_complete && length(item8_parts) > 0) {
    item8_text <- paste(item8_parts, collapse = "\n")
  }
  if (is.null(item8_text)) {
    item8_text <- "Run $s1_generate_enrollments_and_ipw() first to populate attrition counts."
  }
  return(item8_text)
}

#' A count with a thousands mark, right-justified to width `w`.
#' @noRd
.target_fmt_num <- function(x, w) {
  return(formatC(format(x, big.mark = ","), width = w))
}

#' The width of the widest count among `vals` and `abs(deltas)`.
#' @noRd
.target_col_width <- function(vals, deltas) {
  return(max(nchar(format(c(vals, abs(deltas)), big.mark = ","))))
}

#' The participant-flow lines of one enrollment for item 8.
#'
#' @param plan A `TTEPlan`.
#' @param enr_id Character(1), the enrollment id.
#' @return Character, or NULL when one criterion carries no global row.
#' @noRd
.target_item8_enrollment <- function(plan, enr_id) {
  ec <- .plan_cohort_counts(plan, enr_id)
  overall <- .attrition_overall(ec$attrition)
  # NULL means one criterion carries no global row, which is the shape
  # of an attrition table written before the global rows existed.
  # All or nothing across enrollments, which is the rule
  # `.attrition_overall()` uses across criteria. Item 8 then prints its
  # placeholder and no participant flow at all. A flow that omits one
  # enrollment reads exactly like a complete flow.
  if (is.null(overall)) {
    return(NULL)
  }

  # Compute column widths for right-justified alignment
  all_totals <- overall$n_person_trials
  all_intervention <- overall$n_intervention
  all_comparator <- overall$n_comparator
  deltas_total <- c(0, -diff(all_totals))
  # The total column carries a per-step difference as well as a level, so
  # it is wide enough for both. No arm difference is printed, so the two
  # arm columns cover the levels alone.
  w_total <- .target_col_width(all_totals, deltas_total)
  w_intervention <- .target_col_width(all_intervention, 0)
  w_comparator <- .target_col_width(all_comparator, 0)

  item8_parts <- character()
  item8_parts <- c(
    item8_parts,
    paste0("Enrollment '", enr_id, "' participant flow:")
  )
  # Each step prints the label the CONSORT box and the attrition sheet
  # print, from the one lookup they share, and never the raw step name.
  step_labels <- .build_criterion_label_lookup(
    plan,
    enr_id,
    observed_criteria = as.character(overall$criterion)
  )
  step_label <- function(step) {
    lab <- if (step %in% names(step_labels)) step_labels[[step]] else step
    return(gsub("\\\\n", " ", lab))
  }

  n_levels <- nrow(overall)
  for (j in seq_len(n_levels)) {
    tot <- all_totals[j]

    if (overall$criterion[j] == "before_exclusions") {
      item8_parts <- c(
        item8_parts,
        "  Before exclusions:",
        sprintf(
          "    \u21b3 %s person-trials",
          .target_cyan(.target_fmt_num(tot, w_total))
        )
      )
      next
    }
    item8_parts <- c(
      item8_parts,
      sprintf(
        "  %s:",
        .target_bold(step_label(as.character(overall$criterion[j])))
      ),
      sprintf(
        "    \u21b3 Excluding %s person-trials",
        .target_red(.target_fmt_num(all_totals[j - 1] - tot, w_total))
      )
    )
    # The last level IS the eligible cohort, and the block below prints
    # it with its arm split. A `Remaining` line here would repeat that
    # total on the line above it.
    if (j < n_levels) {
      item8_parts <- c(
        item8_parts,
        sprintf(
          "    \u21b3 Remaining %s person-trials",
          .target_cyan(.target_fmt_num(tot, w_total))
        )
      )
    }
  }

  # The eligible cohort: the last cumulative level, with its arm split.
  item8_parts <- c(
    item8_parts,
    "  Eligible cohort:",
    sprintf(
      "    \u21b3 %s person-trials (%s intervention person-trials, %s comparator person-trials)",
      .target_cyan(.target_fmt_num(all_totals[n_levels], w_total)),
      .target_cyan(.target_fmt_num(all_intervention[n_levels], w_intervention)),
      .target_cyan(.target_fmt_num(all_comparator[n_levels], w_comparator))
    )
  )
  if (!is.null(ec$matching)) {
    m <- ec$matching
    n_int <- sum(m$n_intervention_enrolled, na.rm = TRUE)
    n_cmp <- sum(m$n_comparator_enrolled, na.rm = TRUE)
    n_match_total <- n_int + n_cmp
    item8_parts <- c(
      item8_parts,
      "  After the comparator draw:",
      sprintf(
        "    \u21b3 %s person-trials (%s intervention person-trials, %s comparator person-trials)",
        .target_cyan(.target_fmt_num(n_match_total, w_total)),
        .target_cyan(.target_fmt_num(n_int, w_intervention)),
        .target_cyan(.target_fmt_num(n_cmp, w_comparator))
      )
    )
  }

  # The per-protocol analysis dataset, read through `$get_baselines()`.
  # `$s3_analyze()` stores it, so a plan that stopped after
  # `$s1_generate_enrollments_and_ipw()` holds no panel and Item 8 prints
  # no analysis line. `.baseline_count()` reports an absent panel as
  # `NA`, so the guard tests a true comparison and not a non-NULL value.
  baselines <- plan$get_baselines()
  n_baseline <- .baseline_count(baselines, enr_id, "n_baseline")
  if (isTRUE(n_baseline > 0)) {
    n_base_int <- .baseline_count(
      baselines,
      enr_id,
      "n_baseline_intervention"
    )
    n_base_cmp <- .baseline_count(
      baselines,
      enr_id,
      "n_baseline_comparator"
    )
    # The steps between the draw and the per-protocol analysis set, from
    # the flow the CONSORT boxes and the attrition sheet read.
    item8_parts <- c(
      item8_parts,
      .flow_item8_lines(
        .flow_post_draw_steps(
          .plan_cohort_flow(plan, enr_id, ec = ec, baselines = baselines),
          has_draw = !is.null(ec$matching)
        ),
        num = function(x, w) .target_red(.target_fmt_num(x, w)),
        head = .target_bold,
        widths = c(w_total, w_intervention, w_comparator)
      )
    )
    # The arm split when the stored panel carries both numbers, and the
    # total alone otherwise. The CONSORT analysis box uses the same rule.
    item8_parts <- c(
      item8_parts,
      "  Analysis dataset (per-protocol):",
      if (!is.na(n_base_int) && !is.na(n_base_cmp)) {
        sprintf(
          "    \u21b3 %s person-trials (%s intervention person-trials, %s comparator person-trials)",
          .target_cyan(.target_fmt_num(n_baseline, w_total)),
          .target_cyan(.target_fmt_num(n_base_int, w_intervention)),
          .target_cyan(.target_fmt_num(n_base_cmp, w_comparator))
        )
      } else {
        sprintf(
          "    \u21b3 %s person-trials",
          .target_cyan(.target_fmt_num(n_baseline, w_total))
        )
      }
    )
  }
  return(item8_parts)
}
