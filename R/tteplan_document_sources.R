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

#' Check the study documents before a run
#'
#' The function writes the OSF form, the analysis plan and the methods to temporary files, with invented counts.
#' A text that `$write_documents()` cannot write, such as a table cell of more than 30 words, therefore stops s0 and not s4.
#' It also checks the texts of `study`, the reporting choices and `document_sources`.
#'
#' @param plan A [TTEPlan] from [tteplan_from_spec_and_registrystudy()].
#' @return `plan`, invisibly. The function stops at the first problem and names it.
#' @family tte_plan
#' @seealso `vignette("tte-methods-sap")`.
#' @examples
#' \dontrun{
#' plan <- tteplan_from_spec_and_registrystudy(
#'   study = study,
#'   candidate_dir_spec = "specs",
#'   candidate_dir_tteplan = "plan",
#'   candidate_dir_results = "results",
#'   spec_version = "v001",
#'   document_sources = sources
#' )
#' tteplan_check_documents(plan)
#' }
#' @export
tteplan_check_documents <- function(plan) {
  if (!inherits(plan, "TTEPlan")) {
    stop("`plan` MUST be a TTEPlan.", call. = FALSE)
  }
  .doc_preflight(plan)
  .doc_rehearse(plan)
  return(invisible(plan))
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
  spec$document_omissions <- .doc_omission_names(spec, report$omissions, ids)
  spec$document_all <- list(
    spec = list(enrollments = spec$enrollments),
    comparison = ids
  )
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

# The names of what the report omits. The selected spec no longer has them.
.doc_omission_names <- function(spec, omissions, ids) {
  ctx <- list(spec = spec, comparison = ids)
  outcomes <- vapply(spec$outcomes, .tte_study_outcome_id, "")
  return(vapply(
    omissions,
    function(o) {
      if (o$type == "comparison") {
        return(.osf_comparison_label(ctx, o$id))
      }
      return(.osf_one_line(spec$outcomes[[match(o$id, outcomes)]]$name))
    },
    ""
  ))
}

# An omitted outcome still removes a person at time zero.
.doc_omitted_outcomes <- function(spec) {
  type <- vapply(spec$study$reporting$omissions, function(o) return(o$type), "")
  return(.doc_escape(.osf_and(spec$document_omissions[type == "outcome"])))
}

# `n` outcomes in a table cell: their `names`, or `short` when the cell is too
# long. `around` is the other text of the cell. The study shortens one long name.
.doc_cell_outcomes <- function(names, n, short, around = "") {
  words <- .doc_cell_words(paste(around, names))
  own <- n == 1L && !nzchar(around)
  return(if (!own && words > .DOC_CELL_WORDS) short else names)
}

# The omitted outcomes in the cell on eligibility. The background names each one.
.doc_omitted_in_cell <- function(spec) {
  type <- vapply(spec$study$reporting$omissions, function(o) return(o$type), "")
  n <- sum(type == "outcome")
  cells <- strsplit(.doc_paragraph("protocol_eligibility"), " | ", fixed = TRUE)
  return(.doc_cell_outcomes(
    .doc_omitted_outcomes(spec),
    n,
    if (n == 1L) {
      "the omitted outcome listed above"
    } else {
      paste("the", n, "omitted outcomes listed above")
    },
    .doc_count_text(cells[[1L]][3L])
  ))
}

.doc_ett <- function(plan, spec = .doc_selection(plan$spec)) {
  ett <- .plan_ett_reported(plan)
  ids <- names(.osf_comparison_numbers(spec))
  outcomes <- vapply(spec$outcomes, .tte_study_outcome_id, "")
  ett <- ett[ett$enrollment_id %in% ids & ett$outcome_var %in% outcomes, ]
  # The names of `.doc_spec()`.
  codes <- .osf_code_map(.tte_spec_only_code_registry(plan$code_registry))
  for (o in .doc_name_outcomes(plan$spec$outcomes, codes)) {
    if (!is.null(o$document_system)) {
      ett$outcome_name[ett$outcome_var == .tte_study_outcome_id(o)] <- o$name
    }
  }
  return(ett)
}

.doc_registers <- function(src) {
  fields <- c("registers", "dates", "population", "reused_identifiers")
  return(paste(.doc_escape(.osf_one_line(unlist(src[fields]))), collapse = " "))
}

# The role of each comparison, as a sentence.
.doc_roles <- function(ctx) {
  roles <- unlist(ctx$spec$study$reporting$comparisons[names(ctx$comparison)])
  if (any(table(roles) > .DOC_NAMED_COMPARISONS)) {
    return(.doc_role_groups(ctx, roles))
  }
  return(paste(
    vapply(
      names(ctx$comparison),
      function(id) {
        return(paste0(
          .osf_doc_comparison(ctx, id),
          .DOC_ROLES[[roles[[id]]]],
          "."
        ))
      },
      ""
    ),
    collapse = " "
  ))
}

# One sentence per role, for a study with many comparisons.
.doc_role_groups <- function(ctx, roles) {
  used <- intersect(names(.DOC_ROLES), roles)
  return(paste(
    vapply(
      used,
      function(role) {
        ids <- names(ctx$comparison)[roles == role]
        named <- .osf_and(.doc_name_comparisons(ctx, ids, .OSF_COMPARISON_LIST))
        end <- if (length(ids) == 1L) .DOC_ROLES else .DOC_ROLES_MANY
        text <- paste0(.doc_escape(named), end[[role]], ".")
        return(sub("^comparison", "Comparison", text))
      },
      ""
    ),
    collapse = " "
  ))
}

.DOC_ROLES_MANY <- list(
  main = " are main comparisons",
  sensitivity = " are sensitivity analyses",
  negative_control = " are negative controls"
)

.DOC_ROLES <- list(
  main = " is a main comparison",
  sensitivity = " is a sensitivity analysis",
  negative_control = " is a negative control"
)

.doc_omissions <- function(ctx) {
  omissions <- ctx$spec$study$reporting$omissions
  return(paste(
    vapply(
      seq_along(omissions),
      function(i) {
        return(paste(
          .doc_paragraph(
            "omission",
            omitted = .doc_escape(ctx$spec$document_omissions[[i]])
          ),
          .doc_escape(.osf_one_line(omissions[[i]]$reason))
        ))
      },
      ""
    ),
    collapse = " "
  ))
}

# The weights of the primary analysis. The results text reads its estimate.
.DOC_PRIMARY_WEIGHTS <- "truncated"

#' The primary analysis in full, as one paragraph
#'
#' @param ctx The context of `.osf_doc_ctx()`.
#' @param past Logical(1), whether the analysis is completed.
#' @return Character(1) of Markdown: the comparison, outcome, estimand,
#'   horizon, weights and the measures.
#' @noRd
.doc_primary <- function(ctx, past = FALSE) {
  spec <- ctx$spec
  choice <- spec$study$primary_result
  id <- as.character(choice$enrollment)
  i <- match(choice$outcome, vapply(spec$outcomes, .tte_study_outcome_id, ""))
  return(.doc_paragraph(
    "primary_analysis",
    if (past) "past" else "present",
    contrast = .doc_escape(.doc_contrast(ctx, id)),
    primary_outcome = .doc_escape(.osf_one_line(spec$outcomes[[i]]$name)),
    estimand = .TTE_ESTIMANDS[[choice$estimand]],
    primary_horizon = .doc_horizon(spec, choice$weeks),
    weights = .DOC_PRIMARY_WEIGHTS
  ))
}

# "A with B in comparison 1". A comparison that shares its arms with another
# also has its name: "A with B in comparison 1 (Ages 50 to 59)".
.doc_contrast <- function(ctx, id) {
  ids <- vapply(
    ctx$spec$enrollments,
    function(e) return(as.character(e$id)),
    ""
  )
  enr <- ctx$spec$enrollments[[match(id, ids)]]
  arms <- .osf_arms(enr)
  own <- .tte_ccw_arms(ctx$spec, id)
  return(paste0(
    if (is.null(own)) {
      arms[["intervention"]]
    } else {
      .doc_ccw_arm_text(own, comparator = FALSE)
    },
    .doc_words[["with"]],
    arms[["comparator"]],
    if (length(ids) > 1L) {
      paste0(
        .doc_words[["in_comparison"]],
        ctx$comparison[[id]],
        if (!is.null(enr$document_label)) paste0(" (", enr$document_label, ")")
      )
    }
  ))
}

.doc_registration <- function(study) {
  r <- study$registration
  return(.doc_escape(.osf_one_line(c(r$status, r$statement))))
}

# The comparisons with one role, as "comparison 2 (A versus B)".
.doc_with_role <- function(x, role) {
  roles <- x$spec$study$reporting$comparisons
  ids <- names(x$ctx$comparison)
  selected <- ids[unlist(roles[ids]) == role]
  return(.doc_escape(.doc_name_comparisons(
    x$ctx,
    selected,
    x$list_at %||% "listed above"
  )))
}

.doc_controls <- function(x) {
  return(.doc_with_role(x, "negative_control"))
}

.doc_sensitivities <- function(x) {
  return(.doc_with_role(x, "sensitivity"))
}
