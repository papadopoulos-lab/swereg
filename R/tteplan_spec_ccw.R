# The two specification keys of clone-censor-weight: `design` of an enrollment,
# and `treatment$regimes`, the arms with a minimum duration.

.TTE_DESIGNS <- c("sequential", "clone_censor_weight")

# The name of the comparator arm when the specification gives none.
.TTE_CCW_COMPARATOR <- "Comparator"

#' The design of one enrollment
#'
#' @param enrollment One enrollment of a specification.
#' @return The value of `design`, or `"sequential"` without the key.
#' @noRd
.tte_enrollment_design <- function(enrollment) {
  return(enrollment[["design"]] %||% "sequential")
}

#' The positions of the clone-censor-weight enrollments
#'
#' @param spec A specification, before or after the reader normalises it.
#' @return An integer vector.
#' @noRd
.tte_ccw_enrollments <- function(spec) {
  enrollments <- .tte_check_spec_get(spec, "enrollments")
  if (!.tte_spec_is_sequence(enrollments)) {
    return(integer())
  }
  is_ccw <- vapply(
    enrollments,
    function(e) {
      return(
        is.list(e) &&
          identical(.tte_enrollment_design(e), "clone_censor_weight")
      )
    },
    logical(1L)
  )
  return(which(is_ccw))
}

#' Every problem with the keys of clone-censor-weight
#'
#' The reader and the checker both call it. It never stops on a bad shape.
#' `.tte_study_primary()` checks the primary result, because a reload can
#' change that choice without a new design.
#'
#' @param spec The parsed specification.
#' @return A list with one element for each problem. Each holds `path`, the
#'   normalised key path, and `message`.
#' @noRd
.tte_ccw_problems <- function(spec) {
  enrollments <- .tte_check_spec_get(spec, "enrollments")
  if (!.tte_spec_is_sequence(enrollments)) {
    return(list())
  }
  ccw <- .tte_ccw_enrollments(spec)
  label <- function(i) {
    id <- .tte_spec_scalar_at(enrollments[[i]], "id")
    return(paste0("enrollments[", i, "] '", id, "'"))
  }
  designs <- lapply(seq_along(enrollments), function(i) {
    return(.tte_design_problem(enrollments[[i]], label(i)))
  })
  unread <- lapply(setdiff(seq_along(enrollments), ccw), function(i) {
    return(.tte_unread_regimes_problem(enrollments[[i]], label(i)))
  })
  arms <- lapply(ccw, function(i) {
    return(c(
      .tte_regimes_problem(enrollments[[i]], label(i)),
      .tte_ccw_tolerance_problems(enrollments[[i]], label(i))
    ))
  })
  confounders <- if (length(ccw) > 0L) .tte_ccw_confounder_problems(spec)
  return(c(
    unlist(designs, recursive = FALSE),
    unlist(unread, recursive = FALSE),
    unlist(arms, recursive = FALSE),
    confounders
  ))
}

# One problem, as a list of one, so that `c()` joins problems.
.tte_ccw_problem <- function(path, ...) {
  return(list(list(path = path, message = paste0(...))))
}

# The problem of the `design` of one enrollment, or `NULL`.
.tte_design_problem <- function(enrollment, label) {
  if (!is.list(enrollment) || !"design" %in% names(enrollment)) {
    return(NULL)
  }
  value <- enrollment[["design"]]
  if (is.character(value) && isTRUE(value %in% .TTE_DESIGNS)) {
    return(NULL)
  }
  return(.tte_ccw_problem(
    "$/enrollments[]/design",
    label,
    " has design ",
    .tte_spec_value_show(value),
    ". Write design: sequential or design: clone_censor_weight."
  ))
}

# The problem of regimes in an enrollment that reads none, or `NULL`. An unknown
# design has a problem of its own.
.tte_unread_regimes_problem <- function(enrollment, label) {
  if (
    !identical(
      .tte_check_spec_get(enrollment, "design") %||% "sequential",
      "sequential"
    ) ||
      is.null(.tte_check_spec_get(enrollment, c("treatment", "regimes")))
  ) {
    return(NULL)
  }
  return(.tte_ccw_problem(
    "$/enrollments[]/treatment/regimes",
    label,
    " has treatment$regimes and the design sequential, which reads no ",
    "regimes. Add design: clone_censor_weight, or delete treatment$regimes."
  ))
}

#' The problem of the regimes of one enrollment
#'
#' @param enrollment One clone-censor-weight enrollment, as written.
#' @param label The name of the enrollment in the message.
#' @return A list of one problem, or `NULL`.
#' @noRd
.tte_regimes_problem <- function(enrollment, label) {
  path <- "$/enrollments[]/treatment/regimes"
  regimes <- .tte_check_spec_get(enrollment, c("treatment", "regimes"))
  if (
    !.tte_spec_is_sequence(regimes) ||
      length(regimes) == 0L ||
      !all(vapply(regimes, is.list, logical(1L)))
  ) {
    return(.tte_ccw_problem(
      path,
      label,
      " has design clone_censor_weight, and no arm with a minimum duration. ",
      "Add the arms under treatment, for example:\n",
      "regimes:\n",
      "  - {id: min52, name: \"At least 52 weeks\", min_weeks: 52}"
    ))
  }
  minima <- lapply(regimes, `[[`, "min_weeks")
  ok <- vapply(
    minima,
    function(m) {
      return(.tte_is_whole_positive_weeks(m) && m <= .Machine$integer.max)
    },
    logical(1L)
  )
  if (!all(ok)) {
    bad <- which(!ok)
    shown <- vapply(minima[bad], .tte_spec_value_show, character(1L))
    return(.tte_ccw_problem(
      path,
      label,
      " has no valid minimum in ",
      paste0("regimes[", bad, "] (min_weeks: ", shown, ")", collapse = ", "),
      ". Give each regime one positive whole number of weeks, for example ",
      "min_weeks: 52."
    ))
  }
  minima <- unlist(minima)
  repeated <- unique(minima[duplicated(minima)])
  if (length(repeated) > 0L) {
    return(.tte_ccw_problem(
      path,
      label,
      " repeats the minimum ",
      paste(repeated, collapse = ", "),
      ". Give each regime its own min_weeks, or delete one of them."
    ))
  }
  comparator <- .tte_check_spec_get(
    enrollment,
    c("treatment", "arms", "comparator")
  )
  arms <- .tte_regimes_fill(regimes)
  return(.tte_repeated_arm_problem(arms, comparator, path, label))
}

# The problem of a repeated id or name of an arm, or `NULL`.
.tte_repeated_arm_problem <- function(arms, comparator, path, label) {
  # The results identify an arm by its id. The comparator arm has the id never.
  labels <- list(
    id = c("never", vapply(arms, `[[`, character(1L), "id")),
    name = c(
      as.character(comparator %||% .TTE_CCW_COMPARATOR),
      vapply(arms, `[[`, character(1L), "name")
    )
  )
  for (field in names(labels)) {
    repeated <- unique(labels[[field]][duplicated(labels[[field]])])
    if (length(repeated) > 0L) {
      return(.tte_ccw_problem(
        path,
        label,
        " repeats the ",
        field,
        " '",
        paste(repeated, collapse = "', '"),
        "'. Give each regime its own ",
        field,
        if (field == "id") {
          ". The results use the id never for the comparator arm"
        } else {
          ", also different from the comparator arm"
        },
        "."
      ))
    }
  }
  return(NULL)
}

# The tolerances above 0 of one enrollment. `.tte_tolerance_weeks()` refuses a
# value that is no tolerance.
.tte_ccw_tolerance_problems <- function(enrollment, label) {
  found <- list()
  for (key in c("intervention_tolerance_weeks", "comparator_tolerance_weeks")) {
    value <- enrollment[[key]]
    if (isTRUE(.tte_tolerance_weeks_ok(value)) && value > 0) {
      problem <- .tte_ccw_problem(
        paste0("$/enrollments[]/", key),
        label,
        " has ",
        key,
        " ",
        value,
        ". The design clone_censor_weight allows no tolerance. Set ",
        key,
        ": 0, and bridge short gaps in the exposure column."
      )
      found <- c(found, problem)
    }
  }
  return(found)
}

# The confounder variables that have the name of a column of the weekly panel.
.tte_ccw_confounder_problems <- function(spec) {
  confounders <- .tte_check_spec_get(spec, "confounders")
  if (!.tte_spec_is_sequence(confounders)) {
    return(list())
  }
  variables <- lapply(confounders, function(x) {
    return(.tte_spec_vars(
      .tte_check_spec_get(x, c("implementation", "variable"))
    ))
  })
  reserved <- intersect(unlist(variables), .TTE_CCW_WEEK_COLS)
  found <- lapply(reserved, function(name) {
    return(.tte_ccw_problem(
      "$/confounders[]/implementation/variable",
      "The confounder variable `",
      name,
      "` has a name that the design clone_censor_weight uses itself. ",
      "Rename the skeleton column `",
      name,
      "`, and write the new name in the specification."
    ))
  })
  return(unlist(found, recursive = FALSE))
}

# The error of the reader for the problems of `.tte_ccw_problems()`.
.tte_ccw_message <- function(found) {
  return(paste(
    vapply(found, `[[`, character(1L), "message"),
    collapse = "\n"
  ))
}

# Stop on the problems of `.tte_ccw_problems()`.
.tte_ccw_assert_valid <- function(spec) {
  problems <- .tte_ccw_problems(spec)
  if (length(problems) > 0L) {
    stop(.tte_ccw_message(problems), call. = FALSE)
  }
  return(invisible(NULL))
}

#' The regimes with a missing `id` or `name` filled in from the minimum
#'
#' @param regimes A list of regimes with valid minima.
#' @return A list of `id`, `name` and `min_weeks`, in the order of `regimes`.
#' @noRd
.tte_regimes_fill <- function(regimes) {
  text_or <- function(value, default) {
    value <- .tte_check_spec_scalar(value)
    return(if (is.na(value)) default else value)
  }
  return(lapply(regimes, function(r) {
    m <- as.integer(r[["min_weeks"]])
    default <- paste("At least", m, if (m == 1L) "week" else "weeks")
    return(list(
      id = text_or(r[["id"]], as.character(m)),
      name = text_or(r[["name"]], default),
      min_weeks = m
    ))
  }))
}

#' Normalise the regimes of a specification without problems
#'
#' The arms are ordered by their minimum, so their order in the file has no
#' meaning.
#'
#' @param spec The parsed specification.
#' @return `spec`, with the regimes of each clone-censor-weight enrollment as a
#'   list of `id`, `name` and `min_weeks`.
#' @noRd
.tte_spec_normalize_regimes <- function(spec) {
  for (i in .tte_ccw_enrollments(spec)) {
    regimes <- .tte_regimes_fill(spec$enrollments[[i]]$treatment$regimes)
    minima <- vapply(regimes, `[[`, integer(1L), "min_weeks")
    spec$enrollments[[i]]$treatment$regimes <- regimes[order(minima)]
  }
  return(spec)
}

#' Stop when the primary result of clone-censor-weight is intention-to-treat
#'
#' @param spec The parsed specification.
#' @param id The enrollment of the primary result.
#' @param estimand The estimand of the primary result.
#' @return `invisible(NULL)`.
#' @noRd
.tte_ccw_check_primary <- function(spec, id, estimand) {
  ids <- vapply(
    spec$enrollments[.tte_ccw_enrollments(spec)],
    function(e) return(as.character(e$id)),
    character(1L)
  )
  if (identical(estimand, "itt") && as.character(id) %in% ids) {
    stop(
      "study.primary_result has the estimand itt for enrollment '",
      id,
      "'. Its design clone_censor_weight has no intention-to-treat analysis. ",
      "Set study.primary_result.estimand: pp, or choose a sequential ",
      "enrollment.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}
