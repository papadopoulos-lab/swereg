# The estimand and the weighting that a result slot stands for. The accessors,
# the sheets and the figures read a stored result by these two keys.

#' Read the estimand and the weighting a result slot name stands for.
#'
#' `$s3_analyze()` names its slots `<measure>_<combination>`, and
#' `$get_estimates()` keys the same result on two columns. This translates one
#' into the other, so a caller that still speaks slot names reaches the right
#' accessor rows.
#'
#' @param slot Character(1), a `rates_*`, `irr_*` or `rd_*` slot name.
#' @return A named character(2), `estimand` and `weights`.
#' @noRd
.tte_slot_combo <- function(slot) {
  suffix <- sub("^(rates|irr|rd|rd_curve)_", "", slot)
  switch(
    suffix,
    pp_trunc = return(c(estimand = "pp", weights = "truncated")),
    pp = return(c(estimand = "pp", weights = "untruncated")),
    itt = return(c(estimand = "itt", weights = "truncated")),
    itt_untrunc = return(c(estimand = "itt", weights = "untruncated")),
    stop("unknown result slot: ", slot, call. = FALSE)
  )
}


#' The accessor rows of one estimand and weighting combination.
#'
#' @param plan A TTEPlan.
#' @param slot Character(1), any slot name of the wanted combination.
#' @return A data.table with the `$get_estimates()` columns, one row per
#'   emulated trial that stored something for this combination.
#' @noRd
.tte_estimates_for_slot <- function(plan, slot) {
  estimand <- weights <- NULL # nolint
  combo <- .tte_slot_combo(slot)
  est <- plan$get_estimates()
  return(est[estimand == combo[["estimand"]] & weights == combo[["weights"]]])
}
