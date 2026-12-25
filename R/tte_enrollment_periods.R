# Enrollment periods: the enrollment period each person-week falls in, and the
# arm each candidate person-trial takes in its enrollment period.

#' Assign the calendar period of each week from isoyearweek and period_width
#'
#' Single source of truth for the isoyearweek -> period_id mapping. Used by
#' `.s1_eligible_tuples()` (s1a scout) and `enroll()` Phase A (s1d panel build).
#'
#' @param data A data.table with an `isoyearweek` column. Modified by reference.
#' @param period_width Integer, the width of the enrollment period in weeks.
#' @return Invisible data, with `period_id` column added.
#' @noRd
.assign_period_ids <- function(data, period_width) {
  . <- isoyearweek <- .tte_week_index <- period_id <- i.period_id <- NULL
  cstime_weeks <- cstime::dates_by_isoyearweek[, .(isoyearweek)]
  cstime_weeks[, .tte_week_index := .I]
  cstime_weeks[, period_id := (.tte_week_index - 1L) %/% period_width]
  data[cstime_weeks, period_id := i.period_id, on = "isoyearweek"]
  return(invisible(data))
}

#' Decide the baseline treatment of each candidate person-trial
#'
#' Single source of truth for the
#' `(person, enrollment period) -> baseline treatment` mapping.
#' `.s1_eligible_tuples()` (s1a scout) and `enroll()` Phase C (direct
#' enrollment) both call it. Section 1.3 of
#' `vignette("tte-methodology")` states the same rule.
#'
#' The function reads only the weeks of the enrollment period that are eligible
#' and carry one of the two protocol arms. It drops every other week of the
#' enrollment period first. It then classifies the candidate person-trial into
#' one of three states.
#'
#' 1. Intervention, when at least one week it reads holds `TRUE`.
#' 2. Comparator, when every week it reads holds `FALSE`.
#' 3. Ineligible for that enrollment period, when it reads no week at all.
#'
#' The drop comes first, so a week outside the two arms neither creates nor
#' prevents a comparator classification. An enrollment period of `FALSE`, `NA`,
#' `FALSE`, `FALSE` therefore gives a comparator. An enrollment period of `NA`,
#' `TRUE`, `FALSE`, `FALSE` gives an intervention.
#'
#' This function returns no row for a candidate in state 3. The caller then
#' counts that candidate as excluded, and never as a comparator.
#'
#' `any()` reads every week it keeps, so the caller does not sort the rows
#' first. Initiation in any week of the enrollment period enrolls the person in
#' that period's trial. Follow-up then starts at time zero.
#' Time zero is a landmark: the first week after the enrollment period closes.
#' The enrollment period therefore carries no immortal time (Caniglia et al.
#' 2023).
#'
#' @section The recruiting week:
#' The result also carries `recruit_week_index`, the week that recruited the
#' person into that enrollment period. It is the EARLIEST week the function
#' reads, which is the earliest week that is both eligible and in an arm. For an
#' initiator that is her initiation week. For a comparator it is her first
#' eligible comparator week. The rule is symmetric across the arms, which no
#' rule keyed to initiation can be.
#'
#' Eligibility at the recruiting week is true by construction, because
#' eligibility is part of what makes a week survive the `keep` mask. There is
#' therefore no eligibility criterion to re-assess later, and
#' `.tte_qualify_candidates()` has none.
#'
#' `min()` is order-independent, exactly as `any()` is, so this adds no sort.
#' It reads `isoyearweek` as a string. That is safe: every week in
#' `cstime::dates_by_isoyearweek` matches `YYYY-WW` with a zero-padded week, so
#' the strings sort chronologically. `.tte_week_index0()` then converts one
#' value per candidate person-trial, and not one per person-week.
#'
#' `recruit_week_index` reports WHEN the person qualified.
#' `.tte_entry_snapshot()` reads her confounders at that instant, into the
#' `.tte_entry__` columns of the panel.
#'
#' @param data A data.table with a `period_id` column and an `isoyearweek`
#'   column. This function does not modify it.
#' @param person_id_col Character, the person identifier column.
#' @param treatment_col Character, the treatment column. It holds `TRUE` for the
#'   intervention arm, `FALSE` for the comparator arm, and `NA` outside the two
#'   arms.
#' @param eligible_col Character or NULL, the eligibility column. The function
#'   keeps a week only when this column holds `TRUE`, and it treats `NA` as not
#'   eligible. `NULL` keeps every week of `data`.
#' @param out_col Character, the name of the treatment column in the result.
#' @return A data.table with one row per candidate person-trial that holds at
#'   least one eligible in-arm week. Its columns are `person_id_col`,
#'   `enrollment_period_id`, `out_col` and `recruit_week_index`. The function
#'   groups the weeks into person-trials by `period_id`, and writes that group
#'   key as `enrollment_period_id`.
#' @noRd
.enrollment_period_baseline_treatment <- function(
  data,
  person_id_col,
  treatment_col,
  eligible_col = NULL,
  out_col = "candidate_treatment"
) {
  if (!"isoyearweek" %in% names(data)) {
    stop(
      "`.enrollment_period_baseline_treatment()` needs an `isoyearweek` ",
      "column. It reports the week that recruited each person into her ",
      "enrollment period.",
      call. = FALSE
    )
  }
  keep <- !is.na(data[[treatment_col]])
  if (!is.null(eligible_col)) {
    elig <- data[[eligible_col]]
    keep <- keep & !is.na(elig) & as.logical(elig)
  }
  # The j expression names the treatment column directly, rather than reaching
  # it with get(). data.table runs j once per group, so a get() there costs one
  # symbol lookup per group. Neither form reaches GForce, which does not cover
  # any(). On a 2M-row, 500k-group probe the direct form ran 2.3x faster, and
  # the scout path groups a 17M-row skeleton.
  # `i` and `j` read a column of `data` before a local object, so both have a
  # reserved name.
  .tte_j <- substitute(
    list(.tte_treated = any(v), .tte_first_week = min(isoyearweek)),
    list(v = as.name(treatment_col))
  )
  .tte_rows <- which(keep)
  res <- data[.tte_rows, eval(.tte_j), by = c(person_id_col, "period_id")]
  data.table::setnames(
    res,
    c("period_id", ".tte_treated"),
    c("enrollment_period_id", out_col)
  )
  data.table::set(
    res,
    j = "recruit_week_index",
    value = .tte_week_index0(res[[".tte_first_week"]])
  )
  data.table::set(res, j = ".tte_first_week", value = NULL)
  return(res[])
}
