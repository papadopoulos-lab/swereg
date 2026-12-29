# The label order sets the arm order in the figure or table.
.exhibit_labels <- function(labels, arms) {
  ids <- names(labels)
  if (!.exhibit_names_valid(ids) || !.exhibit_names_valid(labels)) {
    stop("Supply distinct named arm labels.", call. = FALSE)
  }
  missing <- setdiff(arms, ids)
  if (length(missing)) {
    stop(
      "Missing arm labels for ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  return(labels[ids %in% arms])
}

.exhibit_names_valid <- function(x) {
  return(!is.null(x) && !anyNA(x) && all(nzchar(x)) && !anyDuplicated(x))
}
