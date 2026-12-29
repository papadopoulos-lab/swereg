#' Format baseline characteristics by arm
#'
#' The table copies the stored cells in the supplied order.
#' The variable name appears once per block and weighting.
#'
#' @param data Baseline cells with `variable`, `level`, `overall`, `weighting` and one column per arm identifier.
#'   Select one enrollment, imputation and variant before the call.
#'   Supply `smd_stored` and `smd_numeric` to show standardized mean differences.
#' @param labels A character vector of arm labels named by column, in table order.
#'   Arm labels MUST differ from the other table headings.
#' @return A data.table with formatted cells. The weighting column appears when the panel includes multiple weightings.
#' @family tte_plan
#' @seealso [TTEPlan], `vignette("tte-workflow")`.
#' @examples
#' arms <- c(C = "Control", A = "First", B = "Second")
#' d <- data.frame(
#'   variable = "Age", level = c("Under 60", "60 or older"), weighting = "none",
#'   overall = c(40, 50), C = c(10, 15), A = c(12, 18), B = c(18, 17)
#' )
#' tteplan_table1(d, arms)
#' @export
tteplan_table1 <- function(data, labels) {
  ids <- names(labels)
  arms <- .exhibit_labels(labels, ids)
  cells <- data.table::as.data.table(data)[, ids, with = FALSE]
  variable <- as.character(data$variable)
  variable[is.na(variable)] <- ""
  block <- data.table::rleid(data$weighting, variable)
  variable[duplicated(block)] <- ""
  out <- data.table::data.table(
    Variable = variable,
    Level = as.character(data$level),
    Overall = as.character(data$overall)
  )
  if (data.table::uniqueN(data$weighting) > 1L) {
    out <- cbind(Weighting = data$weighting, out)
  }
  conflict <- intersect(arms, c(names(out), "SMD"))
  if (length(conflict)) {
    stop(
      "Arm label conflicts with a Table 1 heading: ",
      conflict[1L],
      call. = FALSE
    )
  }
  for (arm in names(arms)) {
    data.table::set(out, j = arms[[arm]], value = as.character(cells[[arm]]))
  }
  if (any(data[["smd_stored"]] %in% TRUE)) {
    data.table::set(
      out,
      j = "SMD",
      value = vapply(data$smd_numeric, .t1_fmt_smd, character(1))
    )
  }
  return(out[])
}
