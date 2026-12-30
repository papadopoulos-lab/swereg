#' Validate the saved study inputs before a writer changes any document
#'
#' The reader and reload count authored words with Pandoc. A saved plan can
#' still produce Markdown without Pandoc.
#' @noRd
.doc_preflight <- function(plan) {
  variables <- .doc_variables(plan)
  for (key in c("registers", "dates", "population", "reused_identifiers")) {
    .tte_study_text(
      plan$document_sources[[key]],
      paste0("document_sources.", key)
    )
  }
  study <- plan$spec[["study"]]
  for (key in c("title", "background", "research_question")) {
    .tte_study_text(study[[key]], paste0("study.", key))
  }
  .tte_study_text(
    study$implementation[["version"]],
    "study.implementation.version"
  )
  .tte_study_registration(study[["registration"]], final = TRUE)
  .tte_study_reporting(plan$spec)
  return(invisible(variables))
}

.doc_source_table <- function(d, keys, field) {
  if (
    !is.data.frame(d) || anyDuplicated(names(d)) || !all(keys %in% names(d))
  ) {
    stop(
      field,
      " MUST have unique columns including ",
      toString(keys),
      ".",
      call. = FALSE
    )
  }
  return(as.data.frame(d)[keys])
}

.doc_definitions <- function(d, required, exposure = FALSE) {
  kind <- if (exposure) "exposure " else ""
  field <- if (exposure) "exposure.variables" else "document_sources.variables"
  keys <- c(
    "variable",
    "label",
    "source",
    "definition",
    if (exposure) "method" else "codes"
  )
  d <- .doc_source_table(d, keys, field)
  v <- d[["variable"]]
  .tte_study_text(v, paste0(field, ".variable"), multiple = TRUE)
  if (anyDuplicated(v)) {
    stop(
      "Duplicate ",
      kind,
      "description for ",
      v[anyDuplicated(v)],
      ".",
      call. = FALSE
    )
  }
  missing <- setdiff(required, v)
  if (length(missing)) {
    stop("Missing ", kind, "description for ", missing[1L], ".", call. = FALSE)
  }
  if (exposure && length(setdiff(v, required))) {
    stop(
      "Unused exposure description for ",
      setdiff(v, required)[1L],
      ".",
      call. = FALSE
    )
  }
  d <- d[match(required, v), , drop = FALSE]
  .doc_definition_text(d)
  if (exposure) {
    d$codes <- NA_character_
  } else {
    d$method <- NA_character_
  }
  return(d)
}

.doc_definition_text <- function(d) {
  for (key in setdiff(names(d), "variable")) {
    for (i in seq_len(nrow(d))) {
      value <- d[[key]][i]
      if (key == "codes" && identical(value, NA_character_)) {
        next
      }
      .tte_study_text(value, paste0(d$variable[i], ".", key))
    }
  }
  return(invisible(NULL))
}

.doc_registry_codes <- function(registry, definitions) {
  registry <- .tte_spec_only_code_registry(registry)
  if (is.null(registry)) {
    return(invisible(NULL))
  }
  columns <- strsplit(registry[["generated_columns"]], ", ", fixed = TRUE)
  v <- unlist(columns, use.names = FALSE)
  codes <- rep(registry[["codes"]], lengths(columns))
  for (i in seq_len(nrow(definitions))) {
    key <- definitions$variable[i]
    j <- which(v == key)
    if (length(j) > 1L) {
      stop("Duplicate registry entry for ", key, ".", call. = FALSE)
    }
    if (length(j) && !identical(codes[j], definitions$codes[i])) {
      stop("Conflicting codes for ", key, ".", call. = FALSE)
    }
  }
  return(invisible(NULL))
}

.doc_source_set <- function(x, field) {
  if (!.tte_study_strings(x) || !is.null(dim(x)) || anyDuplicated(x)) {
    stop(field, " MUST contain distinct nonempty strings.", call. = FALSE)
  }
  return(invisible(NULL))
}

.doc_exposure_stamp <- function(x, field) {
  .tte_study_mapping(x, field)
  if (!identical(x[["classifier"]], "add_lmed_v20261218")) {
    stop(field, ".classifier MUST be add_lmed_v20261218.", call. = FALSE)
  }
  .tte_study_text(x[["package_version"]], paste0(field, ".package_version"))
  .doc_source_set(
    x[["pre2dup_categories"]],
    paste0(field, ".pre2dup_categories")
  )
  return(invisible(NULL))
}

.doc_exposure_build <- function(build, exposure, selected) {
  .doc_exposure_stamp(build, "exposure_build")
  .doc_source_set(build[["columns"]], "exposure_build.columns")
  missing <- setdiff(selected, build[["columns"]])
  if (length(missing)) {
    stop("exposure_build.columns lacks ", missing[1L], ".", call. = FALSE)
  }
  if (!identical(build[["package_version"]], exposure[["package_version"]])) {
    stop(
      "exposure_build.package_version differs from exposure.package_version.",
      call. = FALSE
    )
  }
  if (
    !setequal(build[["pre2dup_categories"]], exposure[["pre2dup_categories"]])
  ) {
    stop(
      "exposure_build.pre2dup_categories differs from exposure.pre2dup_categories.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

#' Check the published approach columns and categories with products
#'
#' Category D4 has no product in the published table.
#' @noRd
.doc_exposure_categories <- function(x) {
  .tte_study_mapping(x[["tables"]], "exposure.tables")
  groups <- x[["tables"]][["categories"]]
  variable <- x[["variables"]][["variable"]]
  approach <- sub("_.*", "", sub("^(rd_)?approachpre2dup", "", variable))
  levels <- grep("^level_", names(groups), value = TRUE)
  if (!setequal(levels, paste0("level_", approach))) {
    stop(
      "exposure.tables.categories has the wrong approach columns.",
      call. = FALSE
    )
  }
  columns <- c("category", "meaning", "products", "periods", levels)
  tab <- .doc_source_table(groups, columns, "exposure.tables.categories")
  for (key in names(tab)) {
    .tte_study_text(
      tab[[key]],
      paste0("exposure.tables.categories.", key),
      multiple = TRUE
    )
  }
  .doc_source_set(tab$category, "exposure.tables.categories.category")
  selected <- setdiff(x[["pre2dup_categories"]], "D4")
  if (
    !length(selected) ||
      !setequal(selected, tab$category[tab$periods == "PRE2DUP"])
  ) {
    stop(
      "exposure.tables.categories disagrees with pre2dup_categories.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

.doc_exposure_content <- function(x) {
  .tte_study_text(x[["methods_text"]], "exposure.methods_text", multiple = TRUE)
  .tte_study_mapping(x[["figures"]], "exposure.figures")
  if (!inherits(x[["figures"]][["periods"]], "grob")) {
    stop("exposure.figures.periods MUST be a figure.", call. = FALSE)
  }
  .doc_exposure_categories(x)
  refs <- .doc_source_table(
    x[["references"]],
    c("citation", "url"),
    "exposure.references"
  )
  for (key in names(refs)) {
    .tte_study_text(
      refs[[key]],
      paste0("exposure.references.", key),
      multiple = TRUE
    )
  }
  return(invisible(NULL))
}

.doc_exposure <- function(src, selected) {
  x <- src[["exposure"]]
  build <- src[["exposure_build"]]
  if (!length(selected)) {
    if (!is.null(x) || !is.null(build)) {
      stop(
        "Exposure evidence without a selected PRE2DUP variable.",
        call. = FALSE
      )
    }
    return(NULL)
  }
  if (is.null(x)) {
    stop("Missing exposure description for ", selected[1L], ".", call. = FALSE)
  }
  .doc_exposure_stamp(x, "exposure")
  d <- .doc_definitions(x[["variables"]], selected, exposure = TRUE)
  .doc_exposure_build(build, x, selected)
  .doc_exposure_content(x)
  return(d)
}

# Preserve the original comparison numbers when a report omits an enrollment.
.doc_selection <- function(spec) {
  report <- spec$study$reporting
  if (!length(report$omissions)) {
    return(spec)
  }
  ids <- .osf_comparison_numbers(spec)
  outcomes <- vapply(spec$outcomes, .tte_study_outcome_id, "")
  omitted <- .tte_study_omissions(report$omissions, names(ids), outcomes)
  keep <- !names(ids) %in% omitted$comparison
  spec$document_numbers <- ids[keep]
  spec$enrollments <- spec$enrollments[keep]
  spec$outcomes <- spec$outcomes[!outcomes %in% omitted$outcome]
  spec$follow_up <- Filter(
    Negate(is.null),
    lapply(spec$follow_up, function(f) {
      if (!is.null(f$only_enrollments)) {
        f$only_enrollments <- intersect(
          as.character(f$only_enrollments),
          names(ids)[keep]
        )
        if (!length(f$only_enrollments)) {
          return(NULL)
        }
      }
      return(f)
    })
  )
  return(spec)
}

.doc_ett <- function(plan, spec = .doc_selection(plan$spec)) {
  ett <- .plan_ett_reported(plan)
  ids <- names(.osf_comparison_numbers(spec))
  outcomes <- vapply(spec$outcomes, .tte_study_outcome_id, "")
  return(ett[ett$enrollment_id %in% ids & ett$outcome_var %in% outcomes, ])
}

.doc_registers <- function(src) {
  fields <- c("registers", "dates", "population", "reused_identifiers")
  return(paste(.doc_escape(.osf_one_line(unlist(src[fields]))), collapse = " "))
}

.doc_roles <- function(ctx) {
  report <- ctx$spec$study$reporting
  ids <- ctx$comparison
  roles <- gsub("_", " ", unlist(report$comparisons[names(ids)]), fixed = TRUE)
  omissions <- vapply(
    report$omissions,
    function(o) {
      return(paste(
        .doc_words[["omitted"]],
        o$type,
        paste0(.doc_escape(as.character(o$id)), "."),
        .doc_escape(.osf_one_line(o$reason))
      ))
    },
    ""
  )
  return(paste(
    c(paste0(.doc_words[["comparison"]], ids, " (", roles, ")."), omissions),
    collapse = " "
  ))
}

.doc_primary <- function(ctx) {
  spec <- ctx$spec
  choice <- spec$study$primary_result
  i <- match(choice$outcome, vapply(spec$outcomes, .tte_study_outcome_id, ""))
  return(paste(
    .osf_doc_comparison(ctx, as.character(choice$enrollment)),
    .doc_escape(.osf_one_line(spec$outcomes[[i]]$name)),
    .doc_horizon(spec, choice$weeks),
    .TTE_ESTIMANDS[[choice$estimand]],
    sep = ", "
  ))
}

.doc_registration <- function(study) {
  r <- study$registration
  return(.doc_escape(.osf_one_line(c(r$status, r$statement))))
}

.doc_controls <- function(x) {
  roles <- x$spec$study$reporting$comparisons
  ids <- names(x$ctx$comparison)
  selected <- ids[unlist(roles[ids]) == "negative_control"]
  return(vapply(
    selected,
    function(id) return(.osf_doc_comparison(x$ctx, id)),
    ""
  ))
}
