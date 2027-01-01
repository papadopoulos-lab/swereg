# What every exhibit function reads from the results object: the primary
# result, the reporting choices, the arms, and the selection of the estimates.
#
# `.exhibit_plan()` gives a results object the accessors of a plan. The
# exhibits then call the same internal functions as the workbook, the study
# documents and `$export()`.

#' The results object, with its tables as data.tables
#'
#' @param results The list that `$export_tables()` wrote to `results.qs2`, or a
#'   `TTEPlan`.
#' @return A named list.
#' @noRd
.exhibit_results <- function(results) {
  if (inherits(results, "TTEPlan")) {
    return(.plan_results_object(results))
  }
  if (!is.list(results) || is.data.frame(results)) {
    stop(
      "`results` MUST be the results object of results.qs2, or a TTEPlan.",
      call. = FALSE
    )
  }
  return(lapply(results, function(x) {
    return(if (is.data.frame(x)) data.table::as.data.table(x) else x)
  }))
}

#' A results object with the accessors of a plan
#'
#' The stored decision of the rare-condition rule holds the condition names of
#' the reader. The steps of the attrition hold the names of the specification,
#' so the decision takes those names here.
#'
#' @param results The list of `.exhibit_results()`.
#' @return A list that the internal readers of a plan accept.
#' @noRd
.exhibit_plan <- function(results) {
  sparse <- results$sparse_decision
  if (!is.null(sparse)) {
    names_of <- .tte_sparse_author_names(results$spec)
    author <- unname(names_of[as.character(sparse$variable)])
    sparse <- data.table::copy(sparse)
    data.table::set(
      sparse,
      j = "label",
      value = ifelse(is.na(author), sparse$label, author)
    )
  }
  plan <- list(
    spec = results$spec,
    ett = results$ett,
    period_width = results$design$period_width,
    sparse_decision = sparse,
    sparse_rule_hash = .tte_sparse_rule_hash(
      results$spec[["rare_condition_rule"]]
    ),
    censoring_settings = results$censoring_settings,
    subgroup_windows = results$subgroup_windows,
    get_estimates = function() return(results$estimates),
    get_subgroups = function() return(results$subgroups),
    get_baselines = function() return(results$baselines),
    get_attrition = function() return(results$attrition),
    get_matching = function() return(results$matching),
    get_sparse_decision = function() return(results$sparse_decision)
  )
  # `$export_tables()` refuses a plan whose s1 does not belong to the decision.
  plan$s1_run_id <- paste0(.tte_s1_run_basis(plan), ":results")
  return(plan)
}

# The name of each confounder in the specification, named by its column.
.tte_sparse_author_names <- function(spec) {
  confounders <- spec$confounders
  field <- function(f) {
    return(vapply(
      confounders,
      function(conf) return(as.character(f(conf) %||% NA_character_)[1L]),
      ""
    ))
  }
  return(stats::setNames(
    field(function(conf) return(conf$name)),
    field(function(conf) return(conf$implementation$variable))
  ))
}

#' A field of `study$primary_result`, unless the caller gives a value
#' @noRd
.exhibit_primary <- function(results, field, value = NULL) {
  value <- value %||% results$spec$study[["primary_result"]][[field]]
  if (is.null(value)) {
    stop(
      "The specification declares no study.primary_result, so give `",
      switch(field, weeks = "follow_up", field),
      "`.",
      call. = FALSE
    )
  }
  return(value)
}

#' The comparisons and outcomes that a report shows by default
#'
#' @param results The list of `.exhibit_results()`.
#' @param roles The roles in `study$reporting$comparisons` to keep, in order.
#' @return A list with `enrollments` and `outcomes`, without the omissions.
#' @noRd
.exhibit_reporting <- function(results, roles) {
  reporting <- results$spec$study[["reporting"]]
  omissions <- reporting$omissions %||% list()
  omitted <- function(type) {
    return(unlist(lapply(omissions, function(o) {
      return(if (identical(o$type, type)) as.character(o$id))
    })))
  }
  role <- unlist(reporting$comparisons)
  role <- role[order(match(role, roles))]
  role <- role[role %in% roles]
  return(list(
    enrollments = setdiff(names(role), omitted("comparison")),
    outcomes = setdiff(unlist(reporting$outcomes), omitted("outcome"))
  ))
}

#' The table of arms of some enrollments
#'
#' A results object MAY hold any number of arms per enrollment and a column
#' `order`. Without that column, the reference arm comes last.
#'
#' @param results The list of `.exhibit_results()`.
#' @param ids Character, the enrollment ids.
#' @return A data.table with `enrollment_id`, `arm`, `arm_name`, `reference` and
#'   `arm_order`, in that order of enrollments and arms.
#' @noRd
.exhibit_arms <- function(results, ids) {
  stored <- results$arms
  if (is.null(stored)) {
    stop("The results object holds no `arms`. Export it again.", call. = FALSE)
  }
  return(data.table::rbindlist(lapply(unique(ids), function(id) {
    d <- stored[which(stored$enrollment_id == id)]
    if (nrow(d) == 0L || sum(d$reference) != 1L) {
      stop(
        "Enrollment ",
        id,
        " MUST have arms, and one of them the reference.",
        call. = FALSE
      )
    }
    d <- d[order(d[["order"]] %||% d$reference)]
    arm <- as.character(d$arm)
    # The fallback of swereg for an arm without a name.
    generic <- c(intervention = "Intervention", comparator = "Comparator")[arm]
    name <- as.character(d$arm_name)
    name[is.na(name)] <- generic[is.na(name)]
    name[is.na(name)] <- arm[is.na(name)]
    return(data.table::data.table(
      enrollment_id = id,
      arm = arm,
      arm_name = unname(name),
      reference = d$reference,
      arm_order = seq_along(arm)
    ))
  })))
}

#' The arms of one table of long rows, in order
#' @noRd
.exhibit_arms_of <- function(data) {
  keys <- c("arm", "arm_name", "reference", "arm_order")
  arms <- unique(data.table::as.data.table(data)[, keys, with = FALSE])
  arms <- arms[!arms$arm %in% "overall"]
  return(arms[order(arms$arm_order)])
}

#' The arm names of long rows, named by arm
#' @noRd
.exhibit_arm_labels <- function(data) {
  arms <- .exhibit_arms_of(data)
  return(stats::setNames(arms$arm_name, arms$arm))
}

#' The label of each enrollment: that of the caller, else its name
#'
#' Enrollments with one name and different age groups also state the age group.
#' @noRd
.exhibit_comparison_labels <- function(results, ids, labels = NULL) {
  known <- .exhibit_ids(results)
  unknown <- setdiff(c(ids, names(labels)), known)
  if (length(unknown)) {
    stop(
      "The specification has no enrollment ",
      paste(unknown, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  plan <- list(spec = results$spec)
  name <- vapply(
    known,
    function(id) return(as.character(.enrollment_label(plan, id))),
    ""
  )
  age <- .exhibit_age_group(results, known)
  name <- stats::setNames(.exhibit_add_age(name, age), known)
  name[names(labels)] <- as.character(unlist(labels))
  ids <- as.character(ids)
  return(stats::setNames(as.character(name[ids]), ids))
}

# The age group of each trial of the grid, `NA` without one or with several.
.exhibit_age_group <- function(
  results,
  ids,
  outcomes = NULL,
  follow_up = NULL
) {
  ett <- results$ett
  return(vapply(
    seq_along(ids),
    function(i) {
      hit <- ett$enrollment_id %in% ids[i]
      if (!is.null(outcomes)) {
        hit <- hit &
          ett$outcome_var %in% outcomes[i] &
          ett$follow_up %in% follow_up[i]
      }
      age <- unique(as.character(ett[["age_group"]][hit]))
      return(if (length(age) == 1L) age else NA_character_)
    },
    ""
  ))
}

# `label` with the age group, where equal labels have different age groups.
.exhibit_add_age <- function(label, age) {
  several <- vapply(
    label,
    function(x) return(data.table::uniqueN(age[label %in% x]) > 1L),
    NA
  )
  add <- which(several & !is.na(age))
  label[add] <- paste0(label[add], ", ages ", sub("_", " to ", age[add]))
  return(label)
}

.exhibit_ids <- function(results) {
  return(vapply(
    results$spec$enrollments,
    function(e) return(as.character(e$id)),
    ""
  ))
}

#' A follow-up as the specification labels it, else in weeks
#' @noRd
.exhibit_follow_up_label <- function(spec, weeks) {
  return(vapply(
    weeks,
    function(w) {
      label <- .protocol_context_follow_up_label(spec, w)
      return(if (nzchar(label)) label else paste(.doc_count(w), "weeks"))
    },
    ""
  ))
}

#' Text that a specification holds, for a value of `writeit::block()`
#'
#' `writeit::block()` refuses a text column with a formatted number, because a
#' formatter makes those. The text of an author can hold one, as "aged 45 to 59
#' (at baseline)". A list column of lines holds the text as it is.
#' @noRd
.exhibit_text <- function(x) {
  return(lapply(as.character(x), function(cell) {
    return(if (is.na(cell)) character(0) else strsplit(cell, "\n")[[1L]])
  }))
}

.exhibit_text_cells <- function(x, collapse = "\n") {
  return(vapply(x, paste, "", collapse = collapse))
}

#' Select one emulated trial
#'
#' The selection defaults to `study$primary_result` of the specification.
#'
#' @param results The results object that `$export_tables()` wrote to `results.qs2`, or a [TTEPlan].
#' @param enrollment,outcome The enrollment id and the outcome variable.
#' @param follow_up The follow-up in weeks.
#' @param age_group An age group of the trial grid, if several trials differ in it.
#' @return The one matching row of the trial grid. The function stops unless exactly one trial matches.
#' @family tte_exhibits
#' @seealso `vignette("tte-exhibits")`.
#' @examples
#' results <- list(
#'   spec = list(study = list(primary_result = list(
#'     enrollment = "01", outcome = "osd_stroke", weeks = 52
#'   ))),
#'   ett = data.frame(
#'     ett_id = c("ETT00001", "ETT00002"), enrollment_id = "01",
#'     outcome_var = "osd_stroke", follow_up = c(52, 104)
#'   )
#' )
#' tteplan_select_ett(results)$ett_id
#' @export
tteplan_select_ett <- function(
  results,
  enrollment = NULL,
  outcome = NULL,
  follow_up = NULL,
  age_group = NULL
) {
  id <- as.character(.exhibit_primary(results, "enrollment", enrollment))
  outcome <- .exhibit_primary(results, "outcome", outcome)
  weeks <- .exhibit_primary(results, "weeks", follow_up)
  ett <- .plan_ett_reported(list(ett = data.table::as.data.table(results$ett)))
  hit <- ett$enrollment_id == id &
    ett$outcome_var == outcome &
    ett$follow_up == weeks
  if (!is.null(age_group)) {
    hit <- hit & ett$age_group %in% age_group
  }
  if (sum(hit) != 1L) {
    stop(
      sum(hit),
      " emulated trials match enrollment ",
      id,
      ", outcome ",
      outcome,
      ", ",
      weeks,
      " weeks",
      if (!is.null(age_group)) paste0(", age group ", age_group),
      ". Exactly one MUST match.",
      call. = FALSE
    )
  }
  return(ett[which(hit)])
}
