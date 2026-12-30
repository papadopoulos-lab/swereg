# The names and levels under which a reader sees the confounders, the subgroups
# and the steps of the rare-condition rule. The specification and the stored
# results keep the words of the author.

#' The name of each computed confounder, as a reader sees it
#'
#' `implementation$computed` decides. s1 derives every computed confounder as
#' TRUE when no earlier week in the window holds the source.
#' `.tte_build_confounder_specs()` offers no other meaning. The name is
#' therefore that of the condition, without a leading "No ".
#'
#' Two confounders can get one name, as "No prior X" and "Prior X" do. Each
#' computed one of them then also states its window.
#'
#' @param spec The study specification.
#' @return A character vector, named by the column of each computed confounder.
#' @noRd
.tte_condition_names <- function(spec) {
  confounders <- spec$confounders
  computed <- vapply(
    confounders,
    function(conf) return(isTRUE(conf$implementation$computed)),
    logical(1)
  )
  label <- vapply(
    confounders,
    function(conf) {
      name <- as.character(
        conf$name %||% conf$implementation$variable %||% NA_character_
      )[1L]
      return(
        if (isTRUE(conf$implementation$computed)) {
          .tte_failure_name(name)
        } else {
          name
        }
      )
    },
    character(1)
  )
  window <- vapply(
    confounders,
    function(conf) return(.tte_window_text(conf$implementation)),
    character(1)
  )
  label <- .tte_distinct_labels(label, window)[computed]
  names(label) <- vapply(
    confounders[computed],
    function(conf) {
      return(as.character(conf$implementation$variable %||% NA_character_)[1L])
    },
    character(1)
  )
  return(label)
}


#' The window of a rule, as "26 weeks before baseline"
#' @noRd
.tte_window_text <- function(impl) {
  return(as.character(.format_window_label(
    window = impl$window,
    window_weeks = impl$window_weeks
  )))
}


#' Add the window to each label that stands more than once
#'
#' @param label Character, the labels of one output.
#' @param window Character, the window of each. `NA` adds nothing.
#' @return `label`.
#' @noRd
.tte_distinct_labels <- function(label, window) {
  add <- label %in% label[duplicated(label)] & !is.na(window)
  label[add] <- paste0(label[add], " (", window[add], ")")
  return(label)
}


#' The condition whose absence a computed confounder records
#'
#' @param spec The study specification.
#' @param variable Character(1), a column.
#' @return Character(1), the name of `.tte_condition_names()`. `NULL` when no
#'   computed confounder of `spec` has this column.
#' @noRd
.tte_absent_condition <- function(spec, variable) {
  names <- .tte_condition_names(spec)
  at <- match(as.character(variable)[1L], names(names))
  return(if (is.na(at)) NULL else names[[at]])
}


#' The specification with each computed confounder under its reader's name
#'
#' Every output that prints the confounders or the subgroups of a study reads
#' them from here. The stored specification keeps the names of the author.
#'
#' @param spec The study specification.
#' @return `spec`. Each computed confounder, and each subgroup on one, has the
#'   name of `.tte_absent_condition()`.
#' @noRd
.tte_reader_spec <- function(spec) {
  for (block in c("confounders", "subgroups")) {
    for (i in seq_along(spec[[block]])) {
      variable <- spec[[block]][[i]]$implementation$variable
      condition <- .tte_absent_condition(spec, variable)
      if (!is.null(condition)) {
        spec[[block]][[i]]$name <- condition
      }
    }
  }
  return(spec)
}


#' A label of the rare-condition decision, as a reader sees it
#'
#' s1b counts the people who have a condition, and it stores the name of the
#' author, which can say "No prior X".
#'
#' @param plan A TTEPlan.
#' @param variable,label Character vectors of one length: the columns and the
#'   stored labels.
#' @return `label`, with the name of `.tte_absent_condition()` for each computed
#'   confounder.
#' @noRd
.tte_sparse_label <- function(plan, variable, label) {
  return(vapply(
    seq_along(variable),
    function(i) {
      return(
        .tte_absent_condition(plan$spec, as.character(variable[i])) %||%
          as.character(label[i])
      )
    },
    character(1)
  ))
}


#' The levels of a variable, as a reader sees them beside its name
#'
#' @param spec The study specification.
#' @param variable Character(1), the column.
#' @param level Character, the stored levels.
#' @return `level`. For a computed confounder, FALSE is "Yes" (the person has
#'   the condition) and TRUE is "No".
#' @noRd
.tte_reader_level <- function(spec, variable, level) {
  if (!is.null(.tte_absent_condition(spec, variable))) {
    level[level %in% "FALSE"] <- "Yes"
    level[level %in% "TRUE"] <- "No"
  }
  return(level)
}


#' The name of a subgroup variable, from the spec
#'
#' @param spec The study specification.
#' @param subgroup_var Character(1), the subgroup column.
#' @return Character(1): the condition of `.tte_absent_condition()` for a
#'   computed confounder. Otherwise `name` of the entry of `spec$subgroups`
#'   whose `implementation$variable` is `subgroup_var`, or `subgroup_var`.
#' @noRd
.tte_subgroup_name <- function(spec, subgroup_var) {
  condition <- .tte_absent_condition(spec, subgroup_var)
  if (!is.null(condition)) {
    return(condition)
  }
  for (s in spec$subgroups) {
    if (identical(s$implementation$variable, subgroup_var)) {
      return(as.character(s$name %||% subgroup_var))
    }
  }
  return(subgroup_var)
}


#' The identifier of each step of the rare-condition rule
#'
#' It holds the label that s1b stored. Two conditions with one label also get
#' their column, so no two steps share an identifier.
#'
#' @param ex The rows of the excluded conditions in the decision table.
#' @return Character, one identifier per row.
#' @noRd
.tte_sparse_step_ids <- function(ex) {
  id <- .tte_sparse_criterion(ex$threshold, ex$label)
  same <- id %in% id[duplicated(id)]
  id[same] <- paste0(id[same], " [", ex$variable[same], "]")
  return(id)
}


#' The rows of the excluded conditions in the stored decision
#' @noRd
.tte_sparse_excluded_rows <- function(plan) {
  d <- plan$sparse_decision
  return(d[d$decision == "excluded"])
}


#' The stored step of each attrition row
#'
#' A plan of swereg 27.3.53 or earlier can hold two steps of the rare-condition
#' rule under one criterion. s1c wrote them in the order of the decision, and
#' the global row ends each step.
#'
#' @param plan A TTEPlan.
#' @param att The stored attrition table of one enrollment.
#' @return Character, the criterion of each row, with the identifiers of
#'   `.tte_sparse_step_ids()`.
#' @noRd
.tte_sparse_stored_steps <- function(plan, att) {
  steps <- as.character(att$criterion)
  if (is.null(plan$sparse_decision)) {
    return(steps)
  }
  ex <- .tte_sparse_excluded_rows(plan)
  stored <- .tte_sparse_criterion(ex$threshold, ex$label)
  ids <- .tte_sparse_step_ids(ex)
  for (s in unique(stored[duplicated(stored)])) {
    at <- which(steps == s)
    ended <- cumsum(is.na(att$enrollment_period_id[at]))
    k <- ended + !is.na(att$enrollment_period_id[at])
    steps[at] <- ids[stored == s][k]
  }
  return(steps)
}


#' The steps of the cohort flow, with each condition under its reader's name
#'
#' This is a label. The stored step stays the key of its counts.
#'
#' @param plan A TTEPlan.
#' @param steps Character, the steps of `$get_attrition()`.
#' @return `steps`. A step of the rare-condition rule has the label of
#'   `.tte_sparse_label()`.
#' @noRd
.tte_sparse_reader_steps <- function(plan, steps) {
  if (is.null(plan$sparse_decision)) {
    return(steps)
  }
  ex <- .tte_sparse_excluded_rows(plan)
  at <- match(steps, .tte_sparse_step_ids(ex))
  hit <- which(!is.na(at))
  ex <- ex[at[hit]]
  steps[hit] <- .tte_sparse_criterion(
    ex$threshold,
    .tte_sparse_label(plan, ex$variable, ex$label)
  )
  return(steps)
}
