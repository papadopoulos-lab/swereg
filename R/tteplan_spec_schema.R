# =============================================================================
# The specification schema
# =============================================================================
# One table names every legal path in a study specification. Nothing else in
# swereg holds that list.
#
# A path is written the way a walker over the parsed YAML produces it. The
# root is `$`. A mapping key appends `/<key>`. A sequence index becomes `[]`,
# so the third enrollment's treatment block is `$/enrollments[]/treatment`.
#
# The table is keyed by the mapping context, which is the path of the mapping
# that holds the key. Path keys are what separate two keys that share a name.
# `$/enrollments[]/additional_inclusion` is accepted, and
# `$/inclusion_criteria/additional_inclusion` is refused. A table keyed by key
# name alone cannot state that.
#
# Every context declares its own children. There is no generic rule for an
# `implementation` block. A treatment implementation, an outcome
# implementation and a confounder implementation accept different keys.
#
# Each key carries one of two classes.
#
#   consumed  swereg reads it.
#   metadata  swereg accepts it and never reads it. A spec MAY carry it.
#
# Every other key is refused. The message names the keys its context accepts.
# A retired key gets that message too. swereg keeps no list of old names.
#
# The `metadata` class is what makes the whole table usable. Without it, a
# rule that refuses every key swereg does not read would refuse specifications
# that are correct today.

# -----------------------------------------------------------------------------
# The rule types a criterion can declare
# -----------------------------------------------------------------------------
# A washout declares its type under `implementation:`. It names one column in
# `source_variable`, one level in `value`, and a `window`. `no_prior_value`
# keeps a person-week when no prior week in the window carries `value`.
# `only_prior_value` keeps a person-week when every prior week in the window
# that holds an observation carries `value`.
.TTE_WASHOUT_TYPES <- c("no_prior_value", "only_prior_value")

# An inclusion entry declares `has_event`, `age_range` or `isoyear_range` as
# its own `type`, one level above `implementation:`. It declares a washout the
# same way an exclusion entry does, under `implementation:`. Only an
# enrollment's `additional_inclusion` accepts `isoyear_range`. The global
# `inclusion_criteria$criteria` accepts `has_event` alone.
.TTE_INCLUSION_OUTER_TYPES <- c("age_range", "has_event", "isoyear_range")

# The inclusion types that compile to an eligibility column of their own.
# `age_range` and `isoyear_range` are the inclusion types outside this set.
# Each writes its column through its own vectorised helper: `eligible_age`
# and `eligible_isoyears_<min>_<max>`.
.TTE_INCLUSION_RULE_TYPES <- c("has_event", .TTE_WASHOUT_TYPES)


# -----------------------------------------------------------------------------
# The table
# -----------------------------------------------------------------------------
# Each element is one mapping context. Each context declares `consumed` and
# `metadata` children.

.TTE_SPEC_SCHEMA <- list(
  "$" = list(
    consumed = c(
      "admin_censoring_isoyearweek",
      "confounders",
      "death_var",
      "enrollments",
      "exclusion_criteria",
      "feasibility_follow_up_weeks",
      "follow_up",
      "inclusion_criteria",
      "min_expected_events_per_arm_per_year",
      "open_questions",
      "outcomes",
      "period_width",
      "rare_condition_rule",
      "standing_methods",
      "study",
      "subgroups",
      "target_trial"
    )
  ),

  # --- confounders -----------------------------------------------------------
  "$/confounders[]" = list(
    consumed = c(
      "categories",
      "codes",
      "implementation",
      "name",
      "rationale"
    )
  ),
  "$/confounders[]/implementation" = list(
    consumed = c("computed", "source_variable", "variable", "window")
  ),

  # --- enrollments -----------------------------------------------------------
  "$/enrollments[]" = list(
    consumed = c(
      "additional_exclusion",
      "additional_inclusion",
      "comparator_tolerance_weeks",
      "design",
      "family",
      "id",
      "intervention_tolerance_weeks",
      "minimum_events_rule_exempt",
      "name",
      "observed_var",
      "treatment"
    )
  ),
  "$/enrollments[]/additional_exclusion[]" = list(
    consumed = c("implementation", "name", "rationale")
  ),
  "$/enrollments[]/additional_exclusion[]/implementation" = list(
    consumed = c(
      "computed",
      "source_variable",
      "type",
      "value",
      "window"
    )
  ),
  # `rationale` and `implementation$computed` reach this context from swereg's
  # own tests, and from no specification in the fleet. Every sibling criterion
  # context declares both. A table read off the fleet alone misses them, and
  # the gate then refuses a specification swereg reads today.
  "$/enrollments[]/additional_inclusion[]" = list(
    consumed = c("implementation", "max", "min", "name", "rationale", "type")
  ),
  "$/enrollments[]/additional_inclusion[]/implementation" = list(
    consumed = c(
      "computed",
      "source_variable",
      "type",
      "value",
      "variable",
      "window"
    )
  ),
  "$/enrollments[]/observed_var" = list(
    consumed = c("column", "sentinel")
  ),
  # `name` is the display name of the treatment variable. The protocol table
  # of that enrollment prints it in place of the column name.
  "$/enrollments[]/treatment" = list(
    consumed = c("arms", "description", "implementation", "name", "regimes")
  ),
  # The arms of the design clone_censor_weight.
  "$/enrollments[]/treatment/regimes[]" = list(
    consumed = c("id", "min_weeks", "name")
  ),
  "$/enrollments[]/treatment/arms" = list(
    consumed = c("comparator", "intervention")
  ),
  "$/enrollments[]/treatment/implementation" = list(
    consumed = c(
      "comparator_to_intervention_ratio",
      "comparator_value",
      "intervention_value",
      "seed",
      "variable"
    )
  ),

  # --- exclusion criteria ----------------------------------------------------
  "$/exclusion_criteria[]" = list(
    consumed = c("implementation", "name", "rationale")
  ),
  "$/exclusion_criteria[]/implementation" = list(
    consumed = c(
      "computed",
      "source_variable",
      "type",
      "value",
      "window"
    )
  ),

  # --- follow-up -------------------------------------------------------------
  # `only_enrollments` names the enrollments that a horizon applies to. A
  # horizon without it applies to every enrollment.
  "$/follow_up[]" = list(
    consumed = c("label", "only_enrollments", "weeks")
  ),

  # --- inclusion criteria ----------------------------------------------------
  # `inclusion_criteria` is a fixed container. It holds `isoyears` and
  # `criteria`, and nothing else.
  "$/inclusion_criteria" = list(
    consumed = c("criteria", "isoyears")
  ),
  "$/inclusion_criteria/criteria[]" = list(
    consumed = c("implementation", "name", "rationale", "type")
  ),
  "$/inclusion_criteria/criteria[]/implementation" = list(
    consumed = c("computed", "source_variable", "type", "value", "window")
  ),
  # `open_questions` holds GitHub issue numbers and no mapping, so it has no
  # context here. `.tte_spec_check_open_questions()` checks its value.

  # --- outcomes --------------------------------------------------------------
  "$/outcomes[]" = list(
    consumed = c("description", "implementation", "name", "role")
  ),
  "$/outcomes[]/implementation" = list(
    consumed = "variable"
  ),

  # --- rare-condition rule ---------------------------------------------------
  # `R/tteplan_s1b_sparse.R` reads all three keys.
  "$/rare_condition_rule" = list(
    consumed = c("candidates", "decided_by", "min_n")
  ),

  # --- standing methods ------------------------------------------------------
  # `calendar_time` is the one block swereg reads.
  # `R/tteplan_spec_summary_sheet.R:590` reads it, then reads its `handling`
  # and `note`. Nothing in `R/` reads `admin_censoring` or
  # `comparator_to_intervention_ratio_default`, so those two blocks are
  # metadata. A specification MAY carry them, and swereg never acts on them.
  "$/standing_methods" = list(
    consumed = "calendar_time",
    metadata = c(
      "admin_censoring",
      "comparator_to_intervention_ratio_default",
      "matching_ratio_default"
    )
  ),
  "$/standing_methods/admin_censoring" = list(
    metadata = c("handling", "note")
  ),
  "$/standing_methods/calendar_time" = list(
    consumed = c("handling", "note")
  ),
  "$/standing_methods/comparator_to_intervention_ratio_default" = list(
    metadata = c("handling", "note")
  ),
  "$/standing_methods/matching_ratio_default" = list(
    metadata = c("handling", "note")
  ),

  # --- study -----------------------------------------------------------------
  "$/study" = list(
    consumed = c(
      "background",
      "description",
      "design",
      "implementation",
      "primary_result",
      "principal_investigator",
      "registration",
      "reporting",
      "research_question",
      "title"
    )
  ),
  "$/study/primary_result" = list(
    consumed = c("enrollment", "estimand", "outcome", "weeks")
  ),
  "$/study/reporting" = list(
    consumed = c("comparisons", "omissions", "outcomes")
  ),
  "$/study/reporting/omissions[]" = list(
    consumed = c("id", "reason", "type")
  ),
  "$/study/registration" = list(
    consumed = c(
      "contributors",
      "ethics",
      "license",
      "osf_form",
      "prior_access",
      "prior_decisions",
      "statement",
      "status",
      "subjects",
      "tags"
    )
  ),
  "$/study/implementation" = list(
    consumed = c(
      "conf_level",
      "date",
      "project_prefix",
      "status",
      "version"
    )
  ),

  # --- subgroups -------------------------------------------------------------
  "$/subgroups[]" = list(
    consumed = c("implementation", "name")
  ),
  "$/subgroups[]/implementation" = list(
    consumed = "variable"
  ),

  # --- target trial ----------------------------------------------------------
  "$/target_trial" = list(
    consumed = c(
      "analysis_plan",
      "assignment_procedure",
      "causal_contrast",
      "eligibility_criteria",
      "follow_up_period",
      "outcome",
      "treatment_strategies"
    )
  ),
  "$/target_trial/analysis_plan" = list(consumed = "specification"),
  "$/target_trial/assignment_procedure" = list(consumed = "specification"),
  "$/target_trial/causal_contrast" = list(consumed = "specification"),
  "$/target_trial/eligibility_criteria" = list(consumed = "specification"),
  "$/target_trial/follow_up_period" = list(consumed = "specification"),
  "$/target_trial/outcome" = list(consumed = "specification"),
  "$/target_trial/treatment_strategies" = list(consumed = "specification")
)


# -----------------------------------------------------------------------------
# Accessors
# -----------------------------------------------------------------------------

#' Split a key path into its mapping context and its key
#'
#' @param path Character scalar, a normalised key path.
#' @return A character vector of length 2: the context, then the key.
#' @noRd
.tte_spec_split_path <- function(path) {
  return(c(sub("/[^/]*$", "", path), sub("^.*/", "", path)))
}


#' Classify one key path
#'
#' @param path Character scalar, a normalised key path.
#' @return One of "consumed" and "metadata", or `NA_character_` when the
#'   schema does not declare the path.
#' @noRd
.tte_spec_key_class_one <- function(path) {
  parts <- .tte_spec_split_path(path)
  node <- .TTE_SPEC_SCHEMA[[parts[1]]]
  if (is.null(node)) {
    return(NA_character_)
  }
  key <- parts[2]
  if (key %in% node[["consumed"]]) {
    return("consumed")
  }
  if (key %in% node[["metadata"]]) {
    return("metadata")
  }
  return(NA_character_)
}


#' Classify key paths against the schema
#'
#' @param path Character vector of normalised key paths.
#' @return A character vector the same length as `path`. Each element is
#'   "consumed", "metadata", or `NA_character_` for a path the schema does
#'   not declare.
#' @noRd
.tte_spec_key_class <- function(path) {
  return(vapply(
    path,
    .tte_spec_key_class_one,
    character(1),
    USE.NAMES = FALSE
  ))
}


#' List every key path the schema declares
#'
#' @param class Optional character scalar: "consumed" or "metadata". `NULL`
#'   returns every declared path.
#' @return A sorted character vector of normalised key paths.
#' @noRd
.tte_spec_paths <- function(class = NULL) {
  out <- character(0)
  for (context in names(.TTE_SPEC_SCHEMA)) {
    node <- .TTE_SPEC_SCHEMA[[context]]
    keys <- list(
      consumed = node[["consumed"]],
      metadata = node[["metadata"]]
    )
    if (!is.null(class)) {
      keys <- keys[class]
    }
    # `recycle0 = TRUE` so a context with no key of this class contributes
    # nothing. Without it `paste0()` drops the empty vector and returns the
    # context with a trailing slash.
    out <- c(out, paste0(context, "/", unlist(keys), recycle0 = TRUE))
  }
  return(sort(unique(out)))
}


# -----------------------------------------------------------------------------
# The gate
# -----------------------------------------------------------------------------
# `tteplan_read_spec()` calls `.tte_spec_check_keys()` on the specification as
# written. Nothing else enforces the table.

#' Collect the key paths a parsed specification uses
#'
#' The walk normalises a path the way the schema is written. The root is `$`.
#' A mapping key appends `/<key>`. A sequence index becomes `[]`.
#'
#' The walk does not descend into a key the schema does not name.
#' That key is the finding, and the schema declares no context below it.
#'
#' @param x A parsed YAML value.
#' @param path Character scalar, the normalised path of `x`.
#' @return A character vector of normalised key paths.
#' @noRd
.tte_spec_walk_keys <- function(x, path = "$") {
  # The comparison keys are enrollment IDs. The reader checks them against the design.
  if (!is.list(x) || path == "$/study/reporting/comparisons") {
    return(character(0))
  }
  keys <- names(x)
  out <- character(0)
  if (is.null(keys)) {
    # A sequence. Every element shares one normalised path.
    for (element in x) {
      out <- c(out, .tte_spec_walk_keys(element, paste0(path, "[]")))
    }
    return(out)
  }
  for (k in keys) {
    child <- paste0(path, "/", k)
    out <- c(out, child)
    cls <- .tte_spec_key_class_one(child)
    if (!is.na(cls)) {
      out <- c(out, .tte_spec_walk_keys(x[[k]], child))
    }
  }
  return(out)
}


#' State what is wrong with one key path
#'
#' The finding names the keys the context accepts, so the reader can find the
#' name they meant.
#'
#' @param path Character scalar, a normalised key path.
#' @return A single string, indented for a multi-finding report.
#' @noRd
.tte_spec_key_finding <- function(path) {
  parts <- .tte_spec_split_path(path)
  node <- .TTE_SPEC_SCHEMA[[parts[1]]]
  allowed <- sort(c(node[["consumed"]], node[["metadata"]]))
  if (length(allowed) == 0L) {
    detail <- paste0(
      "Unknown key '",
      parts[2],
      "'. The schema declares no key under ",
      parts[1],
      ", so that value MUST NOT be a mapping."
    )
  } else {
    detail <- paste0(
      "Unknown key '",
      parts[2],
      "'. ",
      parts[1],
      " accepts: ",
      paste(allowed, collapse = ", "),
      "."
    )
  }
  return(paste0("  ", path, "\n    ", detail))
}


#' Refuse a specification that carries a key the schema does not name
#'
#' Call it on the specification as written, before any normalisation. swereg
#' writes derived keys back into the specification as it reads it:
#' `window_weeks`, `source_variable_combined`, `variable_combined`, and the
#' two-field `observed_var`. The schema names none of them, because the schema
#' describes the input.
#'
#' @param spec The parsed specification list.
#' @param spec_path Character scalar, the path of the specification file. It
#'   names the file in the message.
#' @return `invisible(TRUE)` when every key is declared.
#' @noRd
.tte_spec_check_keys <- function(spec, spec_path) {
  paths <- unique(.tte_spec_walk_keys(spec))
  cls <- .tte_spec_key_class(paths)
  bad <- paths[is.na(cls)]
  if (length(bad) == 0L) {
    return(invisible(TRUE))
  }
  noun <- if (length(bad) == 1L) "key" else "keys"
  findings <- vapply(
    bad,
    .tte_spec_key_finding,
    character(1),
    USE.NAMES = FALSE
  )
  stop(
    spec_path,
    " carries ",
    length(bad),
    " ",
    noun,
    " swereg does not accept.\n",
    paste(findings, collapse = "\n"),
    call. = FALSE
  )
}


# -----------------------------------------------------------------------------
# The value of `open_questions`
# -----------------------------------------------------------------------------
# `open_questions` lists the GitHub issue numbers of the study repository. The
# question, who it waits on and the answer live in the issue.

#' Is one `open_questions` entry a positive integer
#'
#' @param x One entry of `open_questions`.
#' @return `TRUE` or `FALSE`.
#' @noRd
.tte_spec_is_issue_number <- function(x) {
  return(
    is.numeric(x) &&
      length(x) == 1L &&
      is.finite(x) &&
      all(c(x >= 1, x <= .Machine$integer.max, x == trunc(x)))
  )
}


#' Describe one entry of `open_questions` that is not an issue number
#'
#' @param x One entry of `open_questions`.
#' @param i Integer scalar, the position of the entry.
#' @return A single string, indented for a multi-finding report.
#' @noRd
.tte_spec_open_question_finding <- function(x, i) {
  what <- if (is.list(x) && !is.null(names(x))) {
    "a mapping"
  } else if (is.list(x) || length(x) > 1L) {
    "a sequence"
  } else if (is.null(x) || length(x) == 0L || anyNA(x)) {
    "empty, or a number YAML cannot read as an integer"
  } else if (is.character(x)) {
    paste0("the string \"", x[1], "\"")
  } else {
    paste0("the value ", format(x[1], scientific = FALSE))
  }
  return(paste0("  entry ", i, " is ", what, "."))
}


#' Refuse an `open_questions` value that is not a list of issue numbers
#'
#' `open_questions` MUST be a sequence of positive integers. An absent key and
#' an empty sequence pass. The block form of swereg 27.3.32 and earlier, a
#' sequence of mappings with `question`, `status` and `resolution`, is
#' refused. Call it before the key gate, so the block form gets this message.
#'
#' Each entry MUST be from 1 to 2147483647, the largest R integer. yaml reads a
#' larger integer literal as `NA` with a warning, and this check refuses it.
#' It refuses a larger whole double, such as `2147483648.0`, by its value.
#'
#' The scalar form `open_questions: 12` is refused too. yaml gives the same R
#' object for `12` and `[12]`, so the check reads the specification text. A
#' value on the top-level `open_questions:` line that does not start with `[`,
#' after a trailing `# comment` is removed, is the scalar form.
#'
#' @param spec The parsed specification list.
#' @param spec_path Character scalar, the path of the specification file. It
#'   names the file in the message, and the check reads its text.
#' @return `invisible(TRUE)` when the value is accepted.
#' @noRd
.tte_spec_check_open_questions <- function(spec, spec_path) {
  oq <- spec[["open_questions"]]
  if (is.null(oq)) {
    return(invisible(TRUE))
  }
  if (is.list(oq) && !is.null(names(oq))) {
    findings <- "  open_questions is a mapping."
  } else {
    entries <- if (is.list(oq)) oq else as.list(oq)
    ok <- vapply(entries, .tte_spec_is_issue_number, logical(1))
    findings <- vapply(
      which(!ok),
      function(i) return(.tte_spec_open_question_finding(entries[[i]], i)),
      character(1)
    )
  }
  if (length(findings) == 0L && .tte_spec_open_questions_is_scalar(spec_path)) {
    findings <- "  open_questions is a single value. Write it as a list: [12]."
  }
  if (length(findings) == 0L) {
    return(invisible(TRUE))
  }
  stop(
    spec_path,
    ": open_questions MUST be a list of positive integers, the GitHub ",
    "issue numbers of the study repository. Example: open_questions: [12, 15]\n",
    paste(findings, collapse = "\n"),
    "\nThe block form with question, status and resolution is retired. ",
    "Move each open question into an issue, and list its number.",
    call. = FALSE
  )
}


#' Is `open_questions` written as a scalar in the specification text
#'
#' yaml gives the same R object for `open_questions: 12` and
#' `open_questions: [12]`, so only the text tells them apart. The scalar form
#' is a value on the top-level `open_questions:` line that does not start with
#' `[`. A trailing `# comment` is removed first. An empty value starts a block
#' sequence and passes.
#'
#' @param spec_path Character scalar, the path of the specification file.
#' @return `TRUE` or `FALSE`.
#' @noRd
.tte_spec_open_questions_is_scalar <- function(spec_path) {
  lines <- readLines(spec_path, warn = FALSE, encoding = "UTF-8")
  lines <- sub("^\ufeff", "", lines)
  hit <- grep("^open_questions:", lines, value = TRUE)
  if (length(hit) == 0L) {
    return(FALSE)
  }
  value <- sub("^open_questions:", "", hit[1])
  value <- trimws(sub("(^|\\s)#.*$", "", value))
  return(nzchar(value) && !startsWith(value, "["))
}
