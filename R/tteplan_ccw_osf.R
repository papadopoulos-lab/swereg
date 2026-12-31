# Clone-censor-weight in the fields of the OSF form, which are plain text.

# The enrollments of the specification with the sequential design.
.osf_sequential <- function(ctx) {
  ccw <- .doc_ccw_ids(ctx)
  return(Filter(
    function(e) return(!as.character(e$id) %in% ccw),
    ctx$spec$enrollments
  ))
}

# Subgroups are analysed in the sequential design only.
.osf_has_subgroups <- function(ctx) {
  return(length(ctx$spec$subgroups) > 0L && .osf_has_sequential(ctx))
}

.osf_has_sequential <- function(ctx) {
  return(!isFALSE(.doc_design_parts(ctx)$sequential))
}

# Does a comparison have two or more duration arms?
.osf_ccw_durations <- function(ctx) {
  return(any(vapply(.doc_ccw_arms(ctx), nrow, 1L) > 2L))
}

#' Paragraphs of one design
#'
#' @param ctx The OSF context.
#' @param ... Paragraphs. `NULL` is left out.
#' @param design A name of `.DOC_DESIGNS`.
#' @return The paragraphs. `NULL` when no comparison has the design. In a study with
#'   both designs, each paragraph starts with the name of its design.
#' @noRd
.osf_by_design <- function(ctx, ..., design = "sequential") {
  label <- .doc_design_parts(ctx)[[design]]
  text <- unlist(list(...))
  if (isFALSE(label) || length(text) == 0L) {
    return(NULL)
  }
  if (is.character(label)) {
    text <- paste0(.DOC_DESIGNS[[design]], ". ", text)
  }
  return(text)
}

#' One paragraph on clone-censor-weight, from its sentences
#'
#' @param ctx The OSF context.
#' @param ... Names in inst/templates/paragraphs.md.
#' @param values A list of values for `.doc_paragraph()`.
#' @return As from `.osf_by_design()`.
#' @noRd
.osf_ccw <- function(ctx, ..., values = list()) {
  if (length(.doc_ccw_ids(ctx)) == 0L) {
    return(NULL)
  }
  text <- vapply(
    c(...),
    function(name) {
      return(do.call(.doc_paragraph, c(list(name), values)))
    },
    ""
  )
  return(.osf_by_design(ctx, paste(text, collapse = " "), design = "ccw"))
}

# Which comparisons have which design, in a study with both.
.osf_design_names <- function(ctx) {
  if (!.doc_design_parts(ctx)$mixed) {
    return(NULL)
  }
  values <- as.list(.doc_ccw_values(ctx))
  return(do.call(.doc_paragraph, c(list("osf_design_names"), values)))
}

# When a person leaves an arm, and whom the late risks describe.
.osf_ccw_follow_up <- function(ctx) {
  same <- .doc_ccw_same_until(ctx)
  return(c(
    .osf_ccw(ctx, "ccw_deviation"),
    if (nzchar(same)) {
      .osf_ccw(ctx, "ccw_same_strategy", values = list(same_until = same))
    },
    .osf_ccw(ctx, "ccw_late_any")
  ))
}

# The arms of each comparison, as a list.
.osf_ccw_arms <- function(ctx) {
  text <- .osf_ccw(ctx, "osf_ccw_design")
  return(if (!is.null(text)) c(text, .doc_unescape(.doc_ccw_arm_list(ctx))))
}

.osf_ccw_weights <- function(ctx) {
  return(c(
    .osf_ccw(ctx, "osf_treatment_weights", "ccw_weights"),
    .osf_ccw(
      ctx,
      "ccw_models",
      "ccw_model_details",
      values = list(confounders = "confounders")
    ),
    .osf_ccw(ctx, "osf_ccw_truncation")
  ))
}

.osf_ccw_effects <- function(ctx) {
  coverage <- .doc_ccw_coverage()
  return(c(
    .osf_ccw(
      ctx,
      "osf_ccw_effects",
      if (.osf_ccw_durations(ctx)) "ccw_secondary",
      "ccw_bootstrap"
    ),
    .osf_ccw(
      ctx,
      "osf_ccw_coverage",
      values = c(
        stats::setNames(as.list(coverage$value), coverage$name),
        url = paste0(.OSF_ARTICLES, "tte-clone-censor-weight.html")
      )
    )
  ))
}

# The OSF fields are plain text, and `.osf_document()` escapes them itself.
.doc_unescape <- function(x) {
  return(gsub("\\\\([\\\\`*<$])", "\\1", x))
}
