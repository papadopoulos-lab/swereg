# These TTEPlan methods print a plan to the console. The `Methods` banner
# below travels with print_spec_summary() from the class body.

#' @include r6_tteplan.R
#' @description Print the TTEPlan object.
#'
#' The ETT grid it prints holds the reported ETTs. A horizon-only ETT is not
#' printed. The spec key `feasibility_follow_up_weeks` adds one, and a
#' follow-up that is not a whole number of years adds one at its next whole
#' year. When the plan holds N > 0 of them, the ETT count line ends with
#' `+ N feasibility-horizon ETT(s)`.
#' @param ... Ignored.
TTEPlan$set("public", "print", function(...) {
  cat("<TTEPlan>", self$project_prefix, "\n")
  if (!is.null(self$created_at)) {
    cat("  Created:", format(self$created_at, "%Y-%m-%d %H:%M:%S"), "\n")
  }
  if (!is.null(self$registry_study_created_at)) {
    cat(
      "  RegistryStudy created:",
      format(self$registry_study_created_at, "%Y-%m-%d %H:%M:%S"),
      "\n"
    )
  }
  if (!is.null(self$skeleton_created_at)) {
    cat(
      "  Skeletons created:",
      format(self$skeleton_created_at, "%Y-%m-%d %H:%M:%S"),
      "\n"
    )
  }
  ett <- .plan_ett_reported(self)
  if (is.null(ett) || nrow(ett) == 0) {
    cat("  ETTs: (none)\n")
  } else {
    n_enrollments <- length(self)
    n_etts <- nrow(ett)
    n_outcomes <- length(unique(ett$outcome_var))
    n_follow_up <- length(unique(ett$follow_up))
    n_skeletons <- length(self$skeleton_files)

    # Skeleton file count line (before ETT summary)
    n_expected <- self$expected_skeleton_file_count
    if (!is.null(n_expected) && n_skeletons != n_expected) {
      cat(sprintf(
        "  Skeleton files: %d / %d expected \033[31m** WARNING: incomplete **\033[0m\n",
        n_skeletons,
        n_expected
      ))
    } else if (!is.null(n_expected)) {
      cat(sprintf(
        "  Skeleton files: %d / %d expected\n",
        n_skeletons,
        n_expected
      ))
    } else {
      cat(sprintf("  Skeleton files: %d\n", n_skeletons))
    }

    # `only_enrollments` gives some enrollments fewer horizons. The grid is
    # then not the full product, and the line shows the count alone. The
    # horizon-only ETTs are not in `ett`, so the line adds their count.
    n_feasibility <- length(.plan_ett_feasibility_ids(self))
    feasibility <- if (n_feasibility > 0L) {
      sprintf(" + %d feasibility-horizon ETT(s)", n_feasibility)
    } else {
      ""
    }
    if (n_etts == n_outcomes * n_follow_up * n_enrollments) {
      cat(sprintf(
        "  %d outcome(s) x %d follow-up x %d enrollment(s) = %d ETT(s)%s\n",
        n_outcomes,
        n_follow_up,
        n_enrollments,
        n_etts,
        feasibility
      ))
    } else {
      cat(sprintf("  %d ETT(s)%s\n", n_etts, feasibility))
    }

    # Enrollment grid
    enroll_grid <- ett[,
      .(
        max_follow_up = paste0(max(follow_up), "w"),
        n_ett = .N
      ),
      by = enrollment_id
    ]
    cat("  Enrollments:\n")
    print(enroll_grid, row.names = FALSE, class = FALSE)

    # ETT grid
    ett_grid <- ett[, .(
      ett_id,
      outcome_name = fifelse(
        nchar(outcome_name) > 45,
        paste0(substr(outcome_name, 1, 42), "..."),
        outcome_name
      ),
      follow_up = paste0(follow_up, "w"),
      enrollment_id
    )]
    cat("\n  ETTs:\n")
    print(ett_grid, row.names = FALSE, class = FALSE)
  }
  cat("\n")
  return(invisible(self))
})

# =========================================================================
# Methods
# =========================================================================

#' @description Print a target trial specification summary.
#' Console-friendly summary derived from the study specification stored
#' on this plan. When `$code_registry` is available, variable names are
#' shown in red and matched code details in blue (ANSI colors).
#' A spec with a `rare_condition_rule` also prints the rare-condition rule:
#' `min_n`, the driving enrollments, the candidates and the decision. Before s1
#' the decision reads `not decided yet (s1 has not run)`. A stored decision
#' prints only when the rule in `$spec` still hashes to `$sparse_rule_hash` and
#' s1 completed for it. Otherwise the decision reads `not decided yet (s1 has
#' not completed for this rule)`. It also prints the minimum-events rule,
#' `min_expected_events_per_arm_per_year`: the minimum number of expected events
#' per arm in each follow-up year. A follow-up that is not a whole number of
#' years takes the verdict of the rule at the next whole year. The summary
#' prints that year under the follow-up, and names the horizon-only ETT.
#' @return `invisible(NULL)`
TTEPlan$set("public", "print_spec_summary", function() {
  return(.plan_print_spec_summary(self))
})


# The body of `print_spec_summary()` above. It lived in
# `R/tteplan_reporting.R` until 2026-09-22, and moved here to keep that
# file under the 1000-code-line `static-checks` gate. This file holds the
# method, so the body sits beside its one caller.

#' Print the target trial specification summary
#'
#' The body of `TTEPlan$print_spec_summary()`.
#'
#' @param plan A `TTEPlan`.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_spec_summary <- function(plan) {
  spec <- .tte_reader_spec(plan$spec)
  if (is.null(spec)) {
    stop("plan has no spec", call. = FALSE)
  }

  style <- .plan_spec_styles()
  bold <- style$bold

  # Build code lookup if registry available
  cl <- .build_code_lookup(plan, colorize = TRUE)
  fmt_var <- cl$fmt_var

  cat("=== Target Trial Specification ===\n")
  .plan_print_spec_legend(cl$lookup, style)
  .plan_print_spec_study(spec, style)
  .plan_print_spec_provenance(plan, style)
  cat("\n")

  .plan_print_spec_follow_up(spec, bold)
  .plan_print_spec_feasibility(spec)
  cat("\n")

  .plan_print_spec_inclusion(spec, bold, fmt_var)
  cat("\n")

  .plan_print_spec_exclusion(spec, bold, fmt_var)
  cat("\n")

  .plan_print_spec_confounders(spec, style, fmt_var)
  cat("\n")

  .plan_print_sparse_rule(plan, bold)
  .plan_print_horizon_rule(plan, bold)

  .plan_print_spec_outcomes(spec, bold, fmt_var)
  cat("\n")

  .plan_print_spec_enrollments(spec, style, fmt_var)
  cat("\n")

  return(invisible(NULL))
}


#' The text styles of the spec summary
#'
#' @return A named list of functions. `bold`, `green`, `cyan`, `magenta` and
#'   `yellow` wrap a text in its ANSI codes. `label` pads a label to 17
#'   characters and makes it bold.
#' @noRd
.plan_spec_styles <- function() {
  bold <- function(x) paste0("\033[1m", x, "\033[0m")
  return(list(
    bold = bold,
    green = function(x) paste0("\033[92m", x, "\033[0m"),
    cyan = function(x) paste0("\033[36m", x, "\033[0m"),
    magenta = function(x) paste0("\033[95m", x, "\033[0m"),
    yellow = function(x) paste0("\033[93m", x, "\033[0m"),
    label = function(label) {
      padded <- formatC(label, width = -17, flag = "-")
      return(bold(padded))
    }
  ))
}


#' Print the colour legend of the spec summary
#'
#' @param code_lookup The code lookup, or `NULL`. `NULL` prints nothing.
#' @param style The list of `.plan_spec_styles()`.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_spec_legend <- function(code_lookup, style) {
  if (!is.null(code_lookup)) {
    cat("\n")
    cat("  Color   Meaning\n")
    cat(
      "  ",
      style$green("green"),
      "   Variable defined by a statistician (hardcoded in skeleton)\n",
      sep = ""
    )
    cat(
      "  ",
      style$cyan("cyan"),
      "    Variable auto-generated from ",
      style$magenta("registered codes"),
      "\n",
      sep = ""
    )
    cat(
      "  ",
      style$magenta("magenta"),
      " Registered diagnosis/medication codes (ICD-10, ATC, etc.)\n",
      sep = ""
    )
    cat(
      "  ",
      style$yellow("yellow"),
      "  Category levels / arm values\n",
      sep = ""
    )
    cat("\n")
  }
  return(invisible(NULL))
}


#' Print the study block of the spec summary
#'
#' @param spec The study specification of a plan.
#' @param style The list of `.plan_spec_styles()`.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_spec_study <- function(spec, style) {
  impl <- spec$study$implementation
  cat(style$label("Title:"), spec$study$title, "\n", sep = "")
  if (!is.null(spec$study$design)) {
    cat(style$label("Design:"), spec$study$design, "\n", sep = "")
  }
  cat(style$label("PI:"), spec$study$principal_investigator, "\n", sep = "")
  if (!is.null(impl$date)) {
    cat(style$label("Date:"), impl$date, "\n", sep = "")
  }
  if (!is.null(impl$status)) {
    cat(style$label("Status:"), impl$status, "\n", sep = "")
  }
  cat(style$label("Version:"), impl$version, "\n", sep = "")
  return(invisible(NULL))
}


#' Print the RegistryStudy, skeleton and TTEPlan lines of the spec summary
#'
#' @param plan A `TTEPlan`.
#' @param style The list of `.plan_spec_styles()`.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_spec_provenance <- function(plan, style) {
  if (!is.null(plan$registry_study_created_at)) {
    cat(
      style$label("RegistryStudy:"),
      format(plan$registry_study_created_at, "%Y-%m-%d %H:%M:%S"),
      "\n",
      sep = ""
    )
  }

  .plan_print_spec_skeletons(plan, style$bold)
  if (!is.null(plan$created_at)) {
    cat(
      style$label("TTEPlan:"),
      format(plan$created_at, "%Y-%m-%d %H:%M:%S"),
      "\n",
      sep = ""
    )
  }
  if (!is.null(plan$expected_n_ids)) {
    cat(
      style$label("Individuals:"),
      format(plan$expected_n_ids, big.mark = ","),
      " (expected)\n",
      sep = ""
    )
  }
  if (!is.null(plan$global_max_isoyearweek)) {
    cat(
      style$label("Admin censoring:"),
      plan$global_max_isoyearweek,
      " (isoyear-isoweek)\n",
      sep = ""
    )
  }
  return(invisible(NULL))
}


#' Print the skeleton line of the spec summary
#'
#' @param plan A `TTEPlan`.
#' @param bold A function that makes its text bold.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_spec_skeletons <- function(plan, bold) {
  # Skeletons (nested under RegistryStudy)
  n_skeletons <- length(plan$skeleton_files)
  n_expected <- plan$expected_skeleton_file_count
  skel_detail <- if (!is.null(n_expected) && n_skeletons != n_expected) {
    sprintf(
      "%d / %d expected \033[31m** WARNING: incomplete **\033[0m",
      n_skeletons,
      n_expected
    )
  } else if (!is.null(n_expected)) {
    sprintf("%d / %d expected", n_skeletons, n_expected)
  } else {
    sprintf("%d files", n_skeletons)
  }
  skel_label <- bold(formatC(
    " \u2514\u2500 Skeletons:",
    width = -17,
    flag = "-"
  ))
  if (!is.null(plan$skeleton_created_at)) {
    cat(
      skel_label,
      format(plan$skeleton_created_at, "%Y-%m-%d %H:%M:%S"),
      " (",
      skel_detail,
      ")\n",
      sep = ""
    )
  } else {
    cat(skel_label, "(", skel_detail, ")\n", sep = "")
  }
  return(invisible(NULL))
}


#' Print the follow-up horizons of the spec summary
#'
#' @param spec The study specification of a plan.
#' @param bold A function that makes its text bold.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_spec_follow_up <- function(spec, bold) {
  cat(bold("Follow-up:"), "\n")
  for (fu in spec$follow_up) {
    cat(sprintf(
      "  - %s (%d weeks)%s\n",
      fu$label,
      fu$weeks,
      .tte_follow_up_scope(fu)
    ))
    verdict <- .tte_part_year_verdict(spec, fu)
    if (!is.null(verdict)) {
      cat("    Minimum-events verdict: ", verdict, "\n", sep = "")
    }
  }
  return(invisible(NULL))
}


#' Print the feasibility horizon of the spec summary
#'
#' @param spec The study specification of a plan.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_spec_feasibility <- function(spec) {
  # The feasibility horizon of `feasibility_follow_up_weeks`, when the key
  # adds ETTs. s3 computes only the minimum-events rule for them. With
  # `only_enrollments`, some enrollments MAY not get it.
  feas <- .tte_feasibility_enrollments(spec)
  if (!is.null(feas)) {
    all_ids <- vapply(spec$enrollments, function(e) as.character(e$id), "")
    scope <- if (setequal(feas$ids, all_ids)) {
      ""
    } else {
      .tte_follow_up_scope(list(only_enrollments = feas$ids))
    }
    cat(sprintf(
      "  - Feasibility horizon: %s (%d weeks), minimum-events rule only%s\n",
      feas$fu$label,
      feas$fu$weeks,
      scope
    ))
  }
  return(invisible(NULL))
}


#' Print the global inclusion criteria of the spec summary
#'
#' @param spec The study specification of a plan.
#' @param bold A function that makes its text bold.
#' @param fmt_var The variable formatter of `.build_code_lookup()`.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_spec_inclusion <- function(spec, bold, fmt_var) {
  # Inclusion criteria. The `criteria` container applies to every enrollment,
  # so it prints once here and never inside the enrollment loop.
  cat(bold("Inclusion criteria (global):"), "\n")
  iso <- spec$inclusion_criteria$isoyears
  cat("  Isoyears: ", iso[1], "-", iso[2], "\n", sep = "")
  for (ic in spec[["inclusion_criteria"]][["criteria"]] %||% list()) {
    cat("  -", ic$name, "\n")
    cat(
      "    Variable:   ",
      fmt_var(
        ic$implementation$source_variable_combined %||%
          ic$implementation$source_variable
      ),
      "\n"
    )
    cat(
      "    Window:     ",
      .tte_inclusion_window_human(ic$implementation),
      "\n"
    )
  }
  return(invisible(NULL))
}


#' Print the global exclusion criteria of the spec summary
#'
#' @param spec The study specification of a plan.
#' @param bold A function that makes its text bold.
#' @param fmt_var The variable formatter of `.build_code_lookup()`.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_spec_exclusion <- function(spec, bold, fmt_var) {
  cat(bold("Exclusion criteria (global):"), "\n")
  for (ec in spec$exclusion_criteria) {
    cat("  -", ec$name, "\n")
    cat(
      "    Variable:   ",
      fmt_var(
        ec$implementation$source_variable_combined %||%
          ec$implementation$source_variable
      ),
      "\n"
    )
    cat("    Window:     ", .format_window_human(ec$implementation), "\n")
  }
  return(invisible(NULL))
}


#' Print the confounders of the spec summary
#'
#' @param spec The study specification of a plan.
#' @param style The list of `.plan_spec_styles()`.
#' @param fmt_var The variable formatter of `.build_code_lookup()`.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_spec_confounders <- function(spec, style, fmt_var) {
  cat(style$bold("Confounders:"), "\n")
  for (conf in spec$confounders) {
    cimpl <- conf$implementation
    cat("  -", conf$name, "\n")
    if (isTRUE(cimpl$computed)) {
      derived <- cimpl$variable %||%
        paste0(
          "rd_no_",
          cimpl$source_variable_combined %||% cimpl$source_variable,
          "_",
          .window_label(cimpl$window_weeks)
        )
      cat(
        "    Variable:   ",
        derived,
        "<-",
        fmt_var(cimpl$source_variable_combined %||% cimpl$source_variable),
        "\n"
      )
      cat("    Window:     ", .format_window_human(cimpl), "\n")
    } else {
      cat("    Variable:   ", fmt_var(cimpl$variable), "\n")
    }
    if (!is.null(conf$categories)) {
      cat(
        "    Categories: ",
        style$yellow(paste(conf$categories, collapse = ", ")),
        "\n"
      )
    }
  }
  return(invisible(NULL))
}


#' Print the outcomes of the spec summary
#'
#' @param spec The study specification of a plan.
#' @param bold A function that makes its text bold.
#' @param fmt_var The variable formatter of `.build_code_lookup()`.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_spec_outcomes <- function(spec, bold, fmt_var) {
  cat(bold("Outcomes:"), "\n")
  for (out in spec$outcomes) {
    cat("  -", out$name, "\n")
    cat("    Variable:   ", fmt_var(out$implementation$variable), "\n")
  }
  return(invisible(NULL))
}


#' Print the enrollments of the spec summary
#'
#' @param spec The study specification of a plan.
#' @param style The list of `.plan_spec_styles()`.
#' @param fmt_var The variable formatter of `.build_code_lookup()`.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_spec_enrollments <- function(spec, style, fmt_var) {
  bold <- style$bold
  cat(bold("Enrollments:"), "\n")
  for (enr in spec$enrollments) {
    cat(sprintf("  %s\n", bold(paste0(enr$id, ": ", enr$name))))
    .plan_print_spec_treatment(enr$treatment, style$yellow, fmt_var)
    .plan_print_spec_added_inclusion(enr, fmt_var)
    .plan_print_spec_added_exclusion(enr, fmt_var)
  }
  return(invisible(NULL))
}


#' Print the treatment block of one enrollment
#'
#' @param tx The `treatment` block of an enrollment.
#' @param yellow A function that makes its text yellow.
#' @param fmt_var The variable formatter of `.build_code_lookup()`.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_spec_treatment <- function(tx, yellow, fmt_var) {
  cat("    Treatment:\n")
  cat(sprintf(
    "      %-34s%s\n",
    "Variable:",
    fmt_var(tx$implementation$variable)
  ))
  cat(sprintf(
    "      %-34s%s <- %s\n",
    "Intervention:",
    tx$arms$intervention,
    yellow(tx$implementation$intervention_value)
  ))
  cat(sprintf(
    "      %-34s%s <- %s\n",
    "Comparator:",
    tx$arms$comparator,
    yellow(tx$implementation$comparator_value)
  ))
  # The spec's number sizes the comparator side of the draw, so it
  # prints on the left of the colon. The label names both sides, because
  # the bare digits read either way.
  cat(sprintf(
    "      %-34s%d:1\n",
    "Comparator-to-intervention ratio:",
    tx$implementation$comparator_to_intervention_ratio
  ))
  return(invisible(NULL))
}


#' Print the additional inclusion criteria of one enrollment
#'
#' @param enr One enrollment of the spec.
#' @param fmt_var The variable formatter of `.build_code_lookup()`.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_spec_added_inclusion <- function(enr, fmt_var) {
  if (!is.null(enr$additional_inclusion)) {
    cat("    Additional inclusion:\n")
    for (ai in enr$additional_inclusion) {
      .plan_print_spec_added_rule(ai, fmt_var)
    }
  }
  return(invisible(NULL))
}


#' Print one additional inclusion criterion
#'
#' @param ai One entry of `additional_inclusion`.
#' @param fmt_var The variable formatter of `.build_code_lookup()`.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_spec_added_rule <- function(ai, fmt_var) {
  ai_type <- .tte_entry_type(ai)
  rule <- .tte_washout_prose(ai$implementation)
  if (identical(ai_type, "age_range")) {
    cat(sprintf("      %-18s%d-%d\n", "Age range:", ai$min, ai$max))
  } else if (identical(ai_type, "isoyear_range")) {
    cat(sprintf("      %-18s%d-%d\n", "Isoyears:", ai$min, ai$max))
  } else if (isTRUE(ai_type %in% .TTE_INCLUSION_RULE_TYPES)) {
    cat("      -", ai$name %||% rule, "\n")
    cat(
      "        Variable:    ",
      fmt_var(
        ai$implementation$source_variable_combined %||%
          ai$implementation$source_variable
      ),
      "\n"
    )
    if (!is.null(rule)) {
      cat("        Rule:        ", rule, "\n")
    }
    cat(
      "        Window:      ",
      .format_window_human(ai$implementation),
      "\n"
    )
  } else {
    cat("      -", ai$name, "\n")
  }
  return(invisible(NULL))
}


#' Print the additional exclusion criteria of one enrollment
#'
#' @param enr One enrollment of the spec.
#' @param fmt_var The variable formatter of `.build_code_lookup()`.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_spec_added_exclusion <- function(enr, fmt_var) {
  if (!is.null(enr$additional_exclusion)) {
    cat("    Additional exclusion:\n")
    for (ae in enr$additional_exclusion) {
      cat("      -", ae$name, "\n")
      cat(
        "        Variable:    ",
        fmt_var(
          ae$implementation$source_variable_combined %||%
            ae$implementation$source_variable
        ),
        "\n"
      )
      cat(
        "        Window:      ",
        .format_window_human(ae$implementation),
        "\n"
      )
    }
  }
  return(invisible(NULL))
}


#' Print the rare-condition rule of the spec summary
#'
#' Prints the rows of the Study Specification sheet: `min_n`, the driving
#' enrollments, the candidates, and the decision. The two style arguments of
#' `.tte_sparse_spec_rows()` only mark the header row here. A spec without a
#' `rare_condition_rule` prints nothing.
#'
#' @param plan A `TTEPlan`.
#' @param bold A function that makes its text bold.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_sparse_rule <- function(plan, bold) {
  for (rw in .tte_sparse_spec_rows(plan, "header", "label")) {
    if (identical(rw$sa, "header")) {
      cat(bold(paste0(rw$a, ":")), "\n")
    } else if (!is.na(rw$b)) {
      cat("  ", formatC(rw$a, width = -22, flag = "-"), rw$b, "\n", sep = "")
    } else {
      cat("\n")
    }
  }
  return(invisible(NULL))
}


#' Print the minimum-events rule of the spec summary
#'
#' Prints `min_expected_events_per_arm_per_year`. A plan saved before swereg
#' 27.2.14 holds no value. It prints `not declared` and names
#' `$reload_spec()`, which copies the value from the spec file. When the spec
#' exempts enrollments from the rule, it also prints `Exempt:` and their names.
#'
#' @param plan A `TTEPlan`.
#' @param bold A function that makes its text bold.
#' @return `invisible(NULL)`.
#' @noRd
.plan_print_horizon_rule <- function(plan, bold) {
  value <- plan$spec[["min_expected_events_per_arm_per_year"]]
  shown <- if (is.null(value)) {
    "not declared (call $reload_spec() with a spec that declares it)"
  } else {
    paste0(format(value), " per arm, per follow-up year")
  }
  cat(bold("Minimum-events rule:"), "\n")
  cat(
    "  ",
    formatC("Min expected events", width = -22, flag = "-"),
    shown,
    "\n",
    sep = ""
  )
  exempt <- .tte_exempt_enrollment_names(plan$spec)
  if (length(exempt) > 0L) {
    # An enrollment name MAY hold a comma, so the names are joined with "; ".
    cat("  Exempt: ", paste(exempt, collapse = "; "), "\n", sep = "")
  }
  cat("\n")
  return(invisible(NULL))
}
