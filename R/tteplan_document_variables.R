#' One use of an external variable in one original comparison
#'
#' Keep component columns separate. A combined outcome and a computed
#' confounder name their output in `derived`.
#' @noRd
.doc_use <- function(variable, role, id, impl = NULL, derived = NA_character_) {
  if (!.tte_study_strings(variable)) {
    stop("Missing input variable for ", role, " in ", id, ".", call. = FALSE)
  }
  return(data.frame(
    variable = variable,
    role = role,
    enrollment_id = as.character(id),
    window = as.character(.osf_window_value(impl) %||% NA_character_),
    derived = derived
  ))
}

.doc_criteria <- function(entries, role, id) {
  return(lapply(entries, function(entry) {
    impl <- entry[["implementation"]]
    type <- .tte_entry_type(entry)
    variable <- switch(
      type %||% "event",
      age_range = impl[["variable"]],
      isoyear_range = "isoyear",
      impl[["source_variable"]]
    )
    if (isTRUE(type %in% .TTE_WASHOUT_TYPES)) {
      role <- "washout"
    }
    return(.doc_use(variable, role, id, impl))
  }))
}

.doc_covariate <- function(entry, role, id) {
  impl <- entry[["implementation"]]
  if (isTRUE(impl[["computed"]])) {
    return(.doc_use(
      impl[["source_variable"]],
      role,
      id,
      impl,
      impl[["variable"]]
    ))
  }
  return(.doc_use(impl[["variable"]], role, id, impl))
}

.doc_enrollment_uses <- function(enrollment, spec) {
  id <- enrollment[["id"]]
  obs <- enrollment[["observed_var"]]
  column <- .tte_observed_column(obs)
  if (is.null(column) && !identical(obs[["sentinel"]], "row_presence")) {
    stop("Missing observed_var for ", id, ".", call. = FALSE)
  }
  conf <- spec[["confounders"]]
  vars <- vapply(conf, function(x) return(x$implementation[["variable"]]), "")
  # Clone-censor-weight has no subgroup analysis.
  subgroups <- if (!.tte_is_ccw_enrollment(spec, id)) spec[["subgroups"]]
  return(c(
    list(
      .doc_use(
        enrollment$treatment$implementation[["variable"]],
        "treatment",
        id
      ),
      if (!is.null(column)) .doc_use(column, "observation", id),
      .doc_use(spec[["death_var"]], "death", id),
      .doc_use("isoyear", "inclusion", id)
    ),
    lapply(spec[["outcomes"]], function(o) {
      impl <- o[["implementation"]]
      v <- impl[["variable"]]
      derived <- if (length(v) > 1L) {
        impl[["variable_combined"]]
      } else {
        NA_character_
      }
      return(.doc_use(v, "outcome", id, derived = derived))
    }),
    .doc_criteria(spec$inclusion_criteria[["criteria"]], "inclusion", id),
    .doc_criteria(spec[["exclusion_criteria"]], "exclusion", id),
    .doc_criteria(
      enrollment[["additional_inclusion"]],
      "additional_inclusion",
      id
    ),
    .doc_criteria(
      enrollment[["additional_exclusion"]],
      "additional_exclusion",
      id
    ),
    lapply(conf, .doc_covariate, role = "confounder", id = id),
    lapply(subgroups, function(entry) {
      i <- match(entry$implementation[["variable"]], vars)
      if (!is.na(i)) {
        entry <- conf[[i]]
      }
      return(.doc_covariate(entry, "subgroup", id))
    })
  ))
}

#' The input descriptions for the comparisons that use them
#'
#' The source owns each definition. The specification owns the time window,
#' role and comparison of each use. The registry MUST agree on codes.
#' @noRd
.doc_variables <- function(plan) {
  spec <- plan$spec
  uses <- lapply(spec[["enrollments"]], .doc_enrollment_uses, spec = spec)
  uses <- as.data.frame(data.table::rbindlist(do.call(c, uses)))
  required <- unique(uses$variable)
  selected <- grep("^(rd_)?approachpre2dup", required, value = TRUE)
  src <- plan$document_sources
  .tte_study_mapping(src, "document_sources")
  exposure <- .doc_exposure(src, selected)
  ordinary <- .doc_definitions(src[["variables"]], setdiff(required, selected))
  if (any(selected %in% src[["variables"]][["variable"]])) {
    stop(
      "Conflicting PRE2DUP descriptions in document_sources.variables.",
      call. = FALSE
    )
  }
  definitions <- rbind(ordinary, exposure)
  .doc_registry_codes(plan$code_registry, definitions)
  i <- match(uses$variable, definitions$variable)
  return(cbind(
    uses,
    definitions[i, setdiff(names(definitions), "variable"), drop = FALSE],
    row.names = NULL
  ))
}
