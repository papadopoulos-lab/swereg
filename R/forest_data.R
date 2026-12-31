#' Collect the comparisons and levels in manifest order
#'
#' The figure and the results sheets use truncated weights. Keep the
#' manifest positions, since a trial can appear under more than one label.
#' @noRd
.build_forest_df <- function(
  plan,
  rates_slot = "rates_pp_trunc",
  keep_ett_ids = NULL,
  group_labels = NULL,
  exposure_labels = NULL
) {
  combo <- .tte_slot_combo(rates_slot)
  est <- plan$get_estimates()
  .tte_est <- which(
    est$estimand == combo[["estimand"]] &
      est$weights == combo[["weights"]] &
      (est$rd_stored | est$rates_stored)
  )
  est <- .exhibit_drop_same(est[.tte_est])
  sg <- plan$get_subgroups()
  .tte_sg <- which(
    sg$estimand == combo[["estimand"]] &
      sg$weights == combo[["weights"]]
  )
  sg <- sg[.tte_sg]
  ett <- .plan_ett_reported(plan)
  ids <- keep_ett_ids %||% ett$ett_id
  rows <- lapply(seq_along(ids), function(i) {
    eid <- ids[i]
    .tte_main <- which(est$ett_id == eid)
    .tte_levels <- which(sg$ett_id == eid)
    if (!length(.tte_main) && !length(.tte_levels)) {
      return(NULL)
    }
    d <- .forest_df_row(
      plan,
      eid,
      est[.tte_main],
      sg[.tte_levels],
      group_labels[i] %||% NA_character_,
      ett$outcome_description[match(eid, ett$ett_id)] %||% NA_character_
    )
    if (!is.null(exposure_labels)) {
      data.table::set(d, j = "exposure_label", value = exposure_labels[i])
    }
    return(d)
  })
  if (all(vapply(rows, is.null, logical(1)))) {
    return(NULL)
  }
  return(data.table::rbindlist(rows, use.names = TRUE, fill = TRUE))
}

#' The stored estimates of a comparison and its subgroup levels
#'
#' A level has no stored number needed to treat. In particular it MUST NOT
#' inherit the number of the whole comparison through its shared trial id.
#' @noRd
.forest_df_row <- function(plan, eid, main, levels, group, description) {
  labels <- .acc_ett_labels(plan, eid)
  fields <- c(
    "ett_id",
    "estimand",
    "weights",
    "rd",
    "rd_lo",
    "rd_hi",
    "rr",
    "rr_lo",
    "rr_hi",
    "rr_status",
    "interval_status",
    "horizon_status",
    "conf_level"
  )
  main_cols <- c(
    fields,
    names(labels),
    "events_unweighted_int",
    "events_unweighted_cmp",
    "rate_int",
    "rate_cmp",
    "py_int",
    "py_cmp",
    "nnt",
    "nnt_lo",
    "nnt_hi",
    "nnt_direction",
    "persons_event_int",
    "persons_event_cmp"
  )
  if ("analysis" %in% names(main)) {
    main_cols <- c(main_cols, "analysis", "secondary", "risk_int", "risk_cmp")
    main_cols <- c(main_cols, "second_left_out")
    main <- main[order(match(main$analysis, names(.TTE_CCW_ANALYSES)))]
  }
  main <- data.table::as.data.table(as.list(main)[main_cols])
  sub_cols <- c(
    fields,
    "subgroup_var",
    "subgroup_level",
    "events_int",
    "events_cmp"
  )
  levels <- data.table::as.data.table(as.list(levels)[sub_cols])
  # get_subgroups() stores observed events under shorter names.
  data.table::setnames(
    levels,
    c("events_int", "events_cmp"),
    c("events_unweighted_int", "events_unweighted_cmp")
  )
  if (nrow(levels)) {
    totals <- lapply(seq_len(nrow(levels)), function(i) {
      v <- levels$subgroup_var[i]
      lv <- levels$subgroup_level[i]
      windows <- .acc_subgroup_windows(plan, eid, v, lv, levels$estimand[i])
      return(c(
        list(subgroup_name = .tte_subgroup_name(plan$spec, v)),
        .forest_arm_totals(windows)
      ))
    })
    levels <- cbind(levels, data.table::rbindlist(totals))
    data.table::set(
      levels,
      j = "subgroup_level",
      value = mapply(
        function(v, lv) return(.tte_reader_level(plan$spec, v, lv)),
        levels$subgroup_var,
        levels$subgroup_level,
        USE.NAMES = FALSE
      )
    )
    for (nm in names(labels)) {
      data.table::set(levels, j = nm, value = labels[[nm]])
    }
  }
  d <- data.table::rbindlist(list(main, levels), use.names = TRUE, fill = TRUE)
  data.table::set(d, j = "group_label", value = group)
  data.table::set(d, j = "outcome_description", value = description)
  return(d)
}

#' Sum the disjoint windows of this level and estimand
#'
#' The windows supply weighted person-years. No rate is stored for a level.
#' @noRd
.forest_arm_totals <- function(windows) {
  total <- function(values, arm) {
    hit <- which(windows$arm == arm)
    if (!length(hit) || !length(values)) {
      return(NA_real_)
    }
    return(sum(values[hit]))
  }
  return(list(
    py_int = total(windows$py_weighted, "intervention"),
    py_cmp = total(windows$py_weighted, "comparator")
  ))
}
