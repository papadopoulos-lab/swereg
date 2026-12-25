# The two exhibit producers that `.plan_export()` in `R/tteplan_export.R`
# dispatches to, one for a figure exhibit and one for a table exhibit.
#
# `.plan_export_figure()` and `.plan_export_table()` are plain functions, and
# `.plan_export()` reaches them by name.

# Produce one FIGURE exhibit (image) from a spec; dispatched by $export().
# Types:
#   "survival": weighted risk curve for one ETT cell (enrollment,
#     outcome, follow_up, age_group). One image per `estimands` entry --
#     "pp" reads rd_curve_pp_trunc, "itt" reads rd_curve_itt, both through
#     $get_curves(). No branch of this method opens an analysis file. The
#     figure is
#     drawn on the RISK scale, so an optional `ylim` window must declare its
#     own scale in `ylim_scale`: "cumulative_failure" for the risk, or
#     "survival" for 1 minus the risk. A window on the second is translated
#     onto the first, and an undeclared window is an error.
#   "forest": forest plot over `exposures` (named list label -> ett_id),
#     one image per `estimands` entry. `group_by` ("exposure"/"outcome")
#     picks the grouping; `label_format`/`desc_header` tune the text panel;
#     `role_headers` (named role -> label map, e.g.
#     c(primary = "Primary outcome", secondary = "Secondary outcomes")) adds
#     role sub-headers within each exposure block (group_by = "exposure").
#     `risk_difference = TRUE` SHOWS the signed risk
#     difference per 10,000 with its interval, read from the results
#     `$s3_analyze()` stored. It computes nothing. `n_boot`, `seed` and
#     `conf_level` are inert and warn. The header states the level s3 used,
#     which is `study$implementation$conf_level`, so the column cannot
#     state a level the numbers do not have.
#' Produce one figure exhibit
#'
#' `.plan_export()` calls it for each figure exhibit of the manifest.
#'
#' @param plan A `TTEPlan`.
#' @param spec One exhibit spec from the manifest.
#' @param dir Character(1), the output directory.
#' @return Character vector of the written image paths.
#' @noRd
.plan_export_figure <- function(plan, spec, dir) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  stem <- spec$label %||% spec$type
  base <- if (!is.null(spec$.index)) {
    sprintf("%02d_%s", spec$.index, stem)
  } else {
    stem
  }

  if (identical(spec$type, "survival")) {
    return(.plan_export_survival_figure(plan, spec, dir, base))
  }

  if (identical(spec$type, "consort")) {
    return(.plan_export_consort_figure(plan, spec, dir, base))
  }

  if (identical(spec$type, "forest")) {
    return(.plan_export_forest_figure(plan, spec, dir, base))
  }

  stop("unknown figure type '", spec$type, "'", call. = FALSE)
}


#' Produce the images of one survival figure exhibit
#'
#' @param plan A `TTEPlan`.
#' @param spec One exhibit spec from the manifest, of type `"survival"`.
#' @param dir Character(1), the output directory.
#' @param base Character(1), the image file stem.
#' @return Character vector of the written image paths.
#' @noRd
.plan_export_survival_figure <- function(plan, spec, dir, base) {
  ett_row <- .plan_export_survival_ett_row(plan, spec)
  estimands <- .plan_export_estimands(spec)
  ylim_plot <- .plan_export_survival_ylim(spec)
  # NO ANALYSIS FILE IS OPENED TO RENDER. This branch read one until 26.8.20,
  # and it was the last RENDER read in the export path. `$s3_analyze()` stores
  # S(t) for both arms, and the head count of people at risk in each arm at
  # each stop time. Both panels of this figure therefore come from
  # `$get_curves()`. s3 computes, s4 formats.
  #
  # One analysis read remains in `$export_tables()` and it is a
  # PRODUCER's. A stale baseline panel sends `$recompute_baselines()` to
  # `.s3_enrollment_worker()`, which is s3's own worker computing and
  # storing a Table 1 panel. A result without the name `adherence` takes
  # the same route when its raw file is on disk, and the worker then also
  # stores the adherence counts. That is s3 running late, not s4 computing.
  paths <- character(0)
  id_ett <- as.character(ett_row$ett_id[1])
  curves <- plan$get_curves()
  # The minimum-events rule: both curves stop at the reportable horizon, and a
  # grey band covers the rest of the follow-up.
  est_all <- plan$get_estimates()
  arms <- .tte_arm_labels_resolved(
    .lookup_arm_labels(plan$spec, spec$enrollment)
  )
  for (est in estimands) {
    out <- .plan_export_survival_image(
      spec = spec,
      dir = dir,
      base = base,
      est = est,
      ett_row = ett_row,
      id_ett = id_ett,
      curves = curves,
      est_all = est_all,
      arms = arms,
      ylim_plot = ylim_plot
    )
    paths <- c(paths, out)
  }
  return(paths)
}


#' Find the one ETT a survival figure exhibit names
#'
#' @param plan A `TTEPlan`.
#' @param spec One exhibit spec from the manifest, of type `"survival"`.
#' @return The one matching row of `.plan_ett_reported(plan)`.
#' @noRd
.plan_export_survival_ett_row <- function(plan, spec) {
  # Local bindings (avoid R CMD check NSE notes)
  enrollment_id <- outcome_var <- follow_up <- age_group <- NULL # nolint

  for (key in c("enrollment", "outcome", "follow_up", "age_group")) {
    if (length(spec[[key]]) != 1L) {
      stop(
        "survival figure in exhibit spec ",
        spec$.index %||% "(unindexed)",
        " needs exactly one '",
        key,
        "'. Use age_group = NA for an ETT without an age group.",
        call. = FALSE
      )
    }
  }
  # `==` drops an NA on either side. An ETT with no age group stores NA,
  # so NA in the spec MUST match NA in the ETT grid.
  spec_age <- spec$age_group
  ett_row <- .plan_ett_reported(plan)[
    enrollment_id == spec$enrollment &
      outcome_var == spec$outcome &
      follow_up == spec$follow_up &
      ((is.na(age_group) & is.na(spec_age)) |
        (!is.na(age_group) & !is.na(spec_age) & age_group == spec_age))
  ]
  if (nrow(ett_row) != 1L) {
    stop(
      "survival figure needs exactly 1 matching ETT, found ",
      nrow(ett_row),
      " for enrollment=",
      spec$enrollment,
      " outcome=",
      spec$outcome,
      " follow_up=",
      spec$follow_up,
      " age_group=",
      spec$age_group,
      call. = FALSE
    )
  }
  return(ett_row)
}


#' Read the y-axis window of a survival figure exhibit
#'
#' @param spec One exhibit spec from the manifest, of type `"survival"`.
#' @return `NULL`, or two increasing numbers on the risk scale.
#' @noRd
.plan_export_survival_ylim <- function(spec) {
  # A y-axis window is meaningless without the scale it is measured on.
  # This figure plots the RISK, so a window for 1 minus the risk, such
  # as c(0.95, 1), would clip the whole curve out of view through
  # coord_cartesian(): a blank panel, with no error and no warning. The
  # scale is therefore declared and translated, never guessed. Neither
  # pure convention is safe on its own, because the mirror mistake blanks
  # the panel just as quietly.
  ylim_plot <- spec$ylim
  if (!is.null(ylim_plot)) {
    if (
      !is.numeric(ylim_plot) ||
        length(ylim_plot) != 2L ||
        any(!is.finite(ylim_plot)) ||
        ylim_plot[1] >= ylim_plot[2]
    ) {
      stop(
        "survival figure 'ylim' must be two increasing finite numbers, ",
        "low bound first",
        call. = FALSE
      )
    }
    ylim_plot <- .plan_export_survival_ylim_scale(spec, ylim_plot)
  }
  return(ylim_plot)
}


#' Put a survival figure y-axis window on the risk scale
#'
#' @param spec One exhibit spec from the manifest, of type `"survival"`.
#' @param ylim_plot Two increasing finite numbers on the declared scale.
#' @return Two increasing numbers on the risk scale.
#' @noRd
.plan_export_survival_ylim_scale <- function(spec, ylim_plot) {
  ylim_scale <- spec$ylim_scale
  if (is.null(ylim_scale)) {
    stop(
      "survival figure 'ylim' requires 'ylim_scale', either ",
      "'survival' or 'cumulative_failure'. The figure plots the risk ",
      "('cumulative_failure'), so an undeclared window for 1 minus the ",
      "risk ('survival'), such as c(0.95, 1), would blank the panel.",
      call. = FALSE
    )
  }
  if (
    !identical(ylim_scale, "survival") &&
      !identical(ylim_scale, "cumulative_failure")
  ) {
    stop(
      "survival figure 'ylim_scale' must be 'survival' or ",
      "'cumulative_failure', got '",
      ylim_scale,
      "'",
      call. = FALSE
    )
  }
  if (identical(ylim_scale, "survival")) {
    # The risk is 1 minus the value, so the bounds swap roles as well.
    ylim_plot <- c(1 - ylim_plot[2], 1 - ylim_plot[1])
  }
  return(ylim_plot)
}


#' Draw and save the survival image of one estimand
#'
#' @param spec One exhibit spec from the manifest, of type `"survival"`.
#' @param dir Character(1), the output directory.
#' @param base Character(1), the image file stem.
#' @param est Character(1), `"pp"` or `"itt"`.
#' @param ett_row The one ETT row the exhibit names.
#' @param id_ett Character(1), the ETT id of `ett_row`.
#' @param curves The stored curves, from `$get_curves()`.
#' @param est_all The stored estimates, from `$get_estimates()`.
#' @param arms The resolved arm labels.
#' @param ylim_plot `NULL`, or the window on the risk scale.
#' @return Character(1), the written image path.
#' @noRd
.plan_export_survival_image <- function(
  spec,
  dir,
  base,
  est,
  ett_row,
  id_ett,
  curves,
  est_all,
  arms,
  ylim_plot
) {
  slot <- if (identical(est, "pp")) {
    "rd_curve_pp_trunc"
  } else if (identical(est, "itt")) {
    "rd_curve_itt"
  } else {
    stop(
      "survival estimand must be 'pp' or 'itt', got '",
      est,
      "'",
      call. = FALSE
    )
  }
  combo <- .tte_slot_combo(slot)
  .tte_rows <- which(
    curves$ett_id == id_ett &
      curves$estimand == combo[["estimand"]] &
      curves$weights == combo[["weights"]]
  )
  cv <- curves[.tte_rows]
  if (nrow(cv) == 0L) {
    stop(
      "no stored risk curve for ",
      id_ett,
      " (",
      est,
      "). Run $s3_analyze(), which stores '",
      slot,
      "'.",
      call. = FALSE
    )
  }
  # The risk table refuses to draw on missing counts. A curve stored
  # before s3 carried them gives `NA`, and a row of missing values
  # looks exactly like a drawn risk table.
  if (anyNA(cv$n_persons_at_risk)) {
    stop(
      "the stored '",
      slot,
      "' curve of ",
      id_ett,
      " carries no numbers at risk. Re-run $s3_analyze(), which ",
      "stores the distinct-person count for each arm and stop time.",
      call. = FALSE
    )
  }
  # A curve stored before s3 counted death as a competing event holds another
  # quantity in `surv`, and the axis label would be wrong for it.
  if (anyNA(cv$risk)) {
    stop(
      "the stored '",
      slot,
      "' curve of ",
      id_ett,
      " carries no risk with death as a competing event. Re-run ",
      "$s3_analyze().",
      call. = FALSE
    )
  }
  curve <- data.table::data.table(
    follow_up_interval = as.numeric(cv$follow_up_interval),
    surv = 1 - as.numeric(cv$risk),
    n_persons_at_risk = as.numeric(cv$n_persons_at_risk),
    group = data.table::fifelse(
      cv$arm == "intervention",
      arms[["intervention"]],
      arms[["comparator"]]
    )
  )
  data.table::setorderv(curve, c("group", "follow_up_interval"))
  q <- .render_survival_curve(
    curve = curve,
    time_var = "follow_up_interval",
    # The risk, and not 1 minus the risk: a rare outcome is unreadable
    # as a curve pinned near 100%.
    scale = "cumulative_failure",
    # Title is just the outcome (the exposure/contrast is in the
    # legend).
    title = spec$title %||% ett_row$outcome_name,
    ylim = ylim_plot,
    int_lab = arms[["intervention"]],
    cmp_lab = arms[["comparator"]],
    horizon_weeks = est_all$horizon_reportable_weeks[which(
      est_all$ett_id == id_ett & est_all$estimand == combo[["estimand"]]
    )][1L],
    follow_up = as.numeric(ett_row$follow_up[1L])
  )
  out <- file.path(dir, paste0(base, "_", est, ".png"))
  ggplot2::ggsave(out, q, width = 8, height = 6, dpi = 300)
  return(out)
}


#' Produce the image of one CONSORT figure exhibit
#'
#' @param plan A `TTEPlan`.
#' @param spec One exhibit spec from the manifest, of type `"consort"`.
#' @param dir Character(1), the output directory.
#' @param base Character(1), the image file stem.
#' @return Character(1), the written image path.
#' @noRd
.plan_export_consort_figure <- function(plan, spec, dir, base) {
  eid <- spec$enrollment
  if (!eid %in% .plan_counted_enrollment_ids(plan)) {
    stop(
      "no enrollment counts for '",
      eid,
      "'. Run enrollment first.",
      call. = FALSE
    )
  }
  ec <- .plan_cohort_counts(plan, eid)
  out <- file.path(dir, paste0(base, ".png"))
  # A PNG left by an earlier run would satisfy the existence check below.
  .plan_export_clear_image(out)
  sidecars <- .render_consort_sidecars(
    plan = plan,
    ec = ec,
    eid = eid,
    label = .enrollment_label(plan, eid),
    output_dir = dir,
    img_basename = base
  )
  if (is.null(sidecars)) {
    stop(
      "CONSORT figure for enrollment '",
      eid,
      "' in exhibit spec ",
      spec$.index %||% "(unindexed)",
      " was not rendered. See the warning above.",
      call. = FALSE
    )
  }
  .plan_export_require_image(out, spec)
  return(out)
}


#' Produce the images of one forest figure exhibit
#'
#' @param plan A `TTEPlan`.
#' @param spec One exhibit spec from the manifest, of type `"forest"`.
#' @param dir Character(1), the output directory.
#' @param base Character(1), the image file stem.
#' @return Character vector of the written image paths.
#' @noRd
.plan_export_forest_figure <- function(plan, spec, dir, base) {
  ids <- .plan_export_forest_ids(plan, spec)
  grouping <- .plan_export_forest_grouping(
    plan,
    spec,
    ids$keep_ids,
    ids$reported
  )
  group_by <- grouping$group_by
  keep_ids <- grouping$keep_ids
  keep_groups <- grouping$keep_groups
  default_label <- grouping$default_label
  # When the spec assigns outcome roles (primary/secondary) and outcomes
  # are the rows (group_by = "exposure"), surface the role from metadata in
  # the default row label -- the spec `name` stays clean; role rides the
  # `role:` field via {outcome_role}. Overridable with an explicit
  # `spec$label_format`.
  spec_roles <- vapply(
    plan$spec$outcomes %||% list(),
    function(o) o$role %||% NA_character_,
    character(1)
  )
  if (
    any(!is.na(spec_roles)) &&
      identical(group_by, "exposure") &&
      is.null(spec$label_format)
  ) {
    default_label <- "{outcome_name} ({outcome_role})"
  }
  # Optional role sub-headers ("Primary outcome" / "Secondary outcomes"):
  # a named map role -> label from the manifest, threaded into the forest
  # as an extra grouping tier. Only meaningful when outcomes are the rows
  # (group_by = "exposure"); pairs naturally with a clean
  # `label_format = "{outcome_name}"` so the role isn't also in the label.
  role_headers_vec <- if (
    identical(group_by, "exposure") && !is.null(spec$role_headers)
  ) {
    unlist(spec$role_headers)
  } else {
    NULL
  }
  estimands <- .plan_export_estimands(spec)
  # `risk_difference` is a DISPLAY switch and computes nothing. s3 stores
  # the risk difference for every ETT, so this option only decides
  # whether the figure carries the two extra columns.
  #
  # It used to gate the computation as well. The quantity was rebuilt
  # here from each featured ETT's analysis panel on disk. A script that
  # left the option unset drew every figure without it. There was no
  # error and no warning.
  show_rd <- isTRUE(spec$risk_difference)
  # The level the HEADER states, read from the same study property s3
  # computed the interval at. One study, one level, one place to set it.
  rd_conf_level <- .s3_conf_level(plan$spec)
  .plan_export_forest_warn_inert(spec, rd_conf_level)
  paths <- character(0)
  for (est in estimands) {
    out <- .plan_export_forest_image(
      plan = plan,
      spec = spec,
      dir = dir,
      base = base,
      est = est,
      keep_ids = keep_ids,
      keep_groups = keep_groups,
      default_label = default_label,
      role_headers_vec = role_headers_vec,
      show_rd = show_rd,
      rd_conf_level = rd_conf_level
    )
    paths <- c(paths, out)
  }
  return(paths)
}


#' Check the ETT ids of a forest figure exhibit
#'
#' @param plan A `TTEPlan`.
#' @param spec One exhibit spec from the manifest, of type `"forest"`.
#' @return A list: `keep_ids`, the ETT ids in manifest order, and `reported`,
#'   the reported ETT grid.
#' @noRd
.plan_export_forest_ids <- function(plan, spec) {
  if (!requireNamespace("openxlsx", quietly = TRUE)) {
    stop("Package 'openxlsx' is required for forest figures.", call. = FALSE)
  }
  if (is.null(spec$exposures)) {
    stop(
      "forest figure requires 'exposures' (named list of label -> ett_id)",
      call. = FALSE
    )
  }
  exp_names <- names(spec$exposures)
  if (is.null(exp_names) || anyNA(exp_names) || any(!nzchar(exp_names))) {
    stop(
      "forest 'exposures' must be a fully named list (no blank/NA names)",
      call. = FALSE
    )
  }
  # Flatten to ett ids plus a PARALLEL vector of group labels, one per ett
  # id (.write_forest_irr maps ett_id -> label by position). `group_by`
  # chooses the grouping: "exposure" groups by the exposure contrast with
  # outcomes as rows; "outcome" groups by outcome with exposures as rows.
  keep_ids <- unlist(spec$exposures, use.names = FALSE)
  if (length(keep_ids) == 0L) {
    stop("forest 'exposures' resolved to zero ETT ids", call. = FALSE)
  }
  reported <- .plan_ett_reported(plan)
  missing_ids <- setdiff(keep_ids, reported$ett_id)
  if (length(missing_ids) > 0L) {
    stop(
      "forest 'exposures' contains unknown ETT ids: ",
      paste(missing_ids, collapse = ", "),
      call. = FALSE
    )
  }
  return(list(keep_ids = keep_ids, reported = reported))
}


#' Group the rows of a forest figure exhibit
#'
#' @param plan A `TTEPlan`.
#' @param spec One exhibit spec from the manifest, of type `"forest"`.
#' @param keep_ids Character vector, the ETT ids in manifest order.
#' @param reported The reported ETT grid.
#' @return A list: `group_by`, `keep_ids` in row order, `keep_groups`, the
#'   parallel group labels, and `default_label`, the default row label format.
#' @noRd
.plan_export_forest_grouping <- function(plan, spec, keep_ids, reported) {
  group_by <- spec$group_by %||% "exposure"
  if (identical(group_by, "exposure")) {
    keep_groups <- rep(
      names(spec$exposures),
      times = lengths(spec$exposures)
    )
    default_label <- "{outcome_name}"
  } else if (identical(group_by, "outcome")) {
    keep_groups <- reported$outcome_name[match(keep_ids, reported$ett_id)]
    keep_exposures <- rep(
      names(spec$exposures),
      times = lengths(spec$exposures)
    )
    # Reorder so same-outcome rows are consecutive, in the order of the
    # spec's `outcomes` block. The renderer only merges consecutive
    # same-label rows, and the ett list arrives exposure-major, which would
    # split each outcome into many single-row groups. An outcome the spec
    # does not name follows, in ETT grid order.
    spec_outcome_names <- unname(
      .spec_outcome_name_lookup(plan$spec)$name %||% character(0)
    )
    ord <- order(
      match(
        keep_groups,
        unique(c(spec_outcome_names, reported$outcome_name))
      ),
      seq_along(keep_ids)
    )
    keep_ids <- keep_ids[ord]
    keep_groups <- keep_groups[ord]
    # Each row is one exposure, so its label is the manifest's exposure
    # name. A label format keyed by ETT id carries that name per row.
    default_label <- setNames(keep_exposures[ord], keep_ids)
  } else {
    stop(
      "forest group_by must be 'exposure' or 'outcome', got '",
      group_by,
      "'",
      call. = FALSE
    )
  }
  return(list(
    group_by = group_by,
    keep_ids = keep_ids,
    keep_groups = keep_groups,
    default_label = default_label
  ))
}


#' Warn about the forest options that do not reach the estimator
#'
#' @param spec One exhibit spec from the manifest, of type `"forest"`.
#' @param rd_conf_level Numeric(1), the study level s3 used.
#' @return `NULL`, invisibly.
#' @noRd
.plan_export_forest_warn_inert <- function(spec, rd_conf_level) {
  # `n_boot`, `seed` and `conf_level` do not reach the estimator from
  # here. s3 fixes the first two and reads the third from
  # `study$implementation$conf_level`. Say so rather than accepting them
  # and ignoring them: a setting that looks live and is not is how the
  # first defect stayed invisible.
  inert <- intersect(c("n_boot", "seed", "conf_level"), names(spec))
  if (length(inert) > 0L) {
    warning(
      "forest figure option(s) ",
      paste(inert, collapse = ", "),
      " do not affect the risk difference. $s3_analyze() computes it ",
      "for every ETT at n_boot = ",
      .S3_RD_N_BOOT,
      ", seed = ",
      .S3_RD_SEED,
      ", conf_level = ",
      rd_conf_level,
      ". Set the level at study$implementation$conf_level, and remove ",
      "these from the manifest.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}


#' Draw and save the forest image of one estimand
#'
#' @param plan A `TTEPlan`.
#' @param spec One exhibit spec from the manifest, of type `"forest"`.
#' @param dir Character(1), the output directory.
#' @param base Character(1), the image file stem.
#' @param est Character(1), `"pp"` or `"itt"`.
#' @param keep_ids Character vector, the ETT ids in row order.
#' @param keep_groups Character vector, the group label of each ETT id.
#' @param default_label The default row label format.
#' @param role_headers_vec `NULL`, or the named role sub-headers.
#' @param show_rd Logical(1), whether the figure shows the risk difference.
#' @param rd_conf_level Numeric(1), the study level s3 used.
#' @return Character(1), the written image path.
#' @noRd
.plan_export_forest_image <- function(
  plan,
  spec,
  dir,
  base,
  est,
  keep_ids,
  keep_groups,
  default_label,
  role_headers_vec,
  show_rd,
  rd_conf_level
) {
  # Three RESULT slots and no file name. The forest figure reads
  # `plan$results_ett` only. It opened an analysis file to rebuild the
  # risk difference before, and that read is gone.
  slots <- if (identical(est, "pp")) {
    list(
      r = "rates_pp_trunc",
      i = "irr_pp_trunc",
      rd = "rd_pp_trunc"
    )
  } else if (identical(est, "itt")) {
    list(
      r = "rates_itt",
      i = "irr_itt",
      rd = "rd_itt"
    )
  } else {
    stop(
      "forest estimand must be 'pp' or 'itt', got '",
      est,
      "'",
      call. = FALSE
    )
  }
  rd_lookup <- NULL
  if (show_rd) {
    # READ, never recompute. `$get_estimates()` carries the stored risk
    # difference on the same row as the ratio it belongs to. A failed
    # emulated trial stored a skip envelope, which the accessor reports
    # as absent, and it renders an empty cell.
    rd_lookup <- .tte_rd_lookup(plan, slots$rd, keep_ids)
  }
  img_base <- paste0(base, "_", est)
  out <- file.path(dir, paste0(img_base, ".png"))
  .plan_export_clear_image(out)
  .write_forest_irr(
    openxlsx::createWorkbook(),
    sheet_name = paste0("forest_", est),
    plan = plan,
    rates_slot = slots$r,
    irr_slot = slots$i,
    title = spec$title,
    keep_ett_ids = keep_ids,
    group_labels = keep_groups,
    label_format = spec$label_format %||% default_label,
    desc_header = spec$desc_header,
    role_headers = role_headers_vec,
    rd_lookup = rd_lookup,
    # The SAME study property s3 computed the interval at, so the
    # header cannot state a level the numbers do not have.
    # `.write_forest_irr` checks it against each row's own
    # `conf_level` and stops on a disagreement. That check now also
    # catches a specification edited between s3 and the export.
    rd_conf_level = rd_conf_level,
    img_dir = dir,
    img_basename = img_base
  )
  # `.write_forest_irr()` returns NULL, and writes no image, when no row
  # has a result or the renderer fails.
  .plan_export_require_image(out, spec)
  return(out)
}


# Produce one TABLE exhibit from a spec; dispatched by $export().
#   "table1": IPW-truncated baseline characteristics for `enrollment`,
#     written as CSV (from the computed results_enrollment table1).
#' Produce one table exhibit
#'
#' `.plan_export()` calls it for each table exhibit of the manifest.
#'
#' @param plan A `TTEPlan`.
#' @param spec One exhibit spec from the manifest.
#' @param dir Character(1), the output directory.
#' @return The written path.
#' @noRd
.plan_export_table <- function(plan, spec, dir) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  stem <- spec$label %||% spec$type
  base <- if (!is.null(spec$.index)) {
    sprintf("%02d_%s", spec$.index, stem)
  } else {
    stem
  }

  if (identical(spec$type, "table1")) {
    eid <- spec$enrollment
    if (!eid %in% .plan_analysed_enrollment_ids(plan)) {
      stop(
        "no enrollment results for '",
        eid,
        "'. Run analysis first.",
        call. = FALSE
      )
    }
    baselines <- plan$get_baselines()
    arms <- .baseline_arm_labels(baselines, eid)
    tbl <- .baseline_panel(
      baselines,
      eid,
      "imputed",
      "ipw_trunc",
      "main",
      arms
    ) %||%
      .baseline_panel(
        baselines,
        eid,
        "imputed",
        "ipw_trunc",
        "supplementary",
        arms
      )
    if (is.null(tbl)) {
      stop("no Table 1 available for enrollment '", eid, "'", call. = FALSE)
    }
    out <- file.path(dir, paste0(base, "_", eid, ".csv"))
    # `.baseline_panel()` composes display columns only, so `smd_numeric`
    # never reaches the file.
    data.table::fwrite(tbl, out)
    return(out)
  }

  stop("unknown table type '", spec$type, "'", call. = FALSE)
}
