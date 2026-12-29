#' Read the `family` of one enrollment from the plan's spec
#'
#' @param plan A `TTEPlan`.
#' @param eid Character(1), the enrollment id.
#' @return Character(1), or `NA_character_` when the enrollment sets no
#'   family.
#' @noRd
.enrollment_family <- function(plan, eid) {
  for (enr in plan$spec$enrollments) {
    if (isTRUE(as.character(enr$id) == eid)) {
      family <- enr[["family"]]
      if (is.character(family) && length(family) == 1L) {
        return(family)
      }
    }
  }
  return(NA_character_)
}


.summary_retention <- function(pp, itt) {
  r_int <- pp$py_int / itt$py_int
  r_cmp <- pp$py_cmp / itt$py_cmp
  ok <- is.finite(r_int) & is.finite(r_cmp)
  out <- rep(NA_character_, length(r_int))
  out[ok] <- sprintf("%.0f%% / %.0f%%", 100 * r_int[ok], 100 * r_cmp[ok])
  return(out)
}
