# The aggregate results object that `$export_tables()` writes beside the
# workbook. A manuscript reads it, so no analysis project builds its own.

#' Build the aggregate results object of a plan
#'
#' The object holds the accessor tables, one row per enrollment, and the
#' provenance of the run. Every table is aggregate. None holds a person or
#' person-trial identifier, and none holds a row per person or per
#' person-trial.
#'
#' The object also holds six fields that a manuscript reads from the plan.
#' They are the comparator-draw counts, the sparse decision, the spec, the
#' ETT grid without its file columns, the protocol table and the design
#' values. A manuscript step therefore needs no plan for them.
#'
#' The field `arms` has one row per arm of each enrollment. The last three
#' fields hold what the exhibits of the protocol, the variables and the
#' subgroups read.
#' `.plan_write_results()` adds the manifest.
#'
#' The file goes to version control, so it holds no estimate that the
#' minimum-events rule withholds. `.plan_drop_withheld()` removes them. The plan
#' keeps them.
#'
#' @param plan A `TTEPlan`.
#' @param protocol_ett_id Character(1), the ETT of the protocol table, or `NULL`
#'   for the first ETT.
#' @return A named list. See `$export_tables()` for the fields.
#' @noRd
.plan_results_object <- function(plan, protocol_ett_id = NULL) {
  baselines <- plan$get_baselines()
  reported <- .plan_ett_reported(plan)
  eids <- unique(as.character(reported$enrollment_id))
  enrollments <- data.table::rbindlist(lapply(eids, function(eid) {
    arms <- .lookup_arm_labels(plan$spec, eid)
    arm <- function(which) {
      if (is.null(arms)) {
        return(NA_character_)
      }
      return(as.character(arms[[which]]))
    }
    n_arm <- function(col) {
      return(.baseline_count(baselines, eid, col))
    }
    return(data.table::data.table(
      enrollment_id = eid,
      enrollment_name = .enrollment_label(plan, eid),
      intervention_name = arm("intervention"),
      comparator_name = arm("comparator"),
      n_baseline_intervention = n_arm("n_baseline_intervention"),
      n_baseline_comparator = n_arm("n_baseline_comparator")
    ))
  }))
  s2 <- .tte_s2_run_of(reported)
  # The four file columns hold paths on the host that ran the plan. They are
  # not results, so the object drops them. A grid without some of them
  # drops the ones it has.
  ett <- data.table::copy(plan$ett)
  if (!is.null(ett)) {
    data.table::setattr(ett, "ipcw_pp_options", NULL)
    drop <- intersect(.RESULTS_ETT_FILE_COLS, names(ett))
    if (length(drop) > 0L) {
      ett[, (drop) := NULL]
    }
  }
  # `$get_protocol_table()` stops on a plan without a spec or without a
  # reported ETT. The 13 older fields need neither, so the object holds NULL
  # in those two states. Every other error of the accessor propagates.
  protocol_table <- if (is.null(plan$spec) || NROW(reported) == 0L) {
    NULL
  } else {
    plan$get_protocol_table(protocol_ett_id)
  }
  # NULL for a plan with sequential enrollments only.
  leaving <- .acc_ccw_leaving(plan)
  own <- if (!is.null(leaving)) {
    list(leaving = leaving, persons = .acc_ccw_persons(plan))
  }
  return(.plan_drop_withheld(c(
    own,
    list(
      estimates = plan$get_estimates(),
      curves = plan$get_curves(),
      subgroups = plan$get_subgroups(),
      baselines = baselines,
      attrition = plan$get_attrition(),
      enrollments = enrollments,
      adherence = plan$get_adherence(),
      horizons = plan$get_horizon_windows(),
      spec_version = plan$spec_version %||% NA_character_,
      swereg_version = as.character(utils::packageVersion("swereg")),
      swereg_version_computing = .plan_computing_versions(plan),
      s1_run_id = plan$s1_run_id %||% NA_character_,
      s2_run_id = sort(unique(s2[!is.na(s2)])),
      matching = plan$get_matching(),
      sparse_decision = plan$get_sparse_decision(),
      spec = plan$spec,
      ett = ett,
      protocol_table = protocol_table,
      design = list(
        period_width = plan$period_width,
        global_max_isoyearweek = plan$global_max_isoyearweek
      ),
      arms = .tte_ccw_results_arms(plan, eids, .plan_results_arms(plan, eids)),
      variables = .plan_results_variables(plan),
      censoring_settings = .plan_results_censoring(plan, reported),
      subgroup_windows = .acc_subgroup_level_windows(plan)
    )
  )))
}

#' Remove what the minimum-events rule withholds from a results object
#'
#' s3 already stores no estimate of a withheld subgroup level. The status
#' columns stay. The curves get `horizon_status`, and lose their
#' risks after the last reportable week. The events, person-years and persons at
#' risk stay, because the workbook shows them for a withheld result too.
#'
#' @param results The list of `.plan_results_object()`.
#' @return `results`.
#' @noRd
.plan_drop_withheld <- function(results) {
  blank <- function(d, hit, numbers, words = character(0)) {
    data.table::set(d, which(hit), intersect(numbers, names(d)), NA_real_)
    data.table::set(d, which(hit), intersect(words, names(d)), NA_character_)
    return(d)
  }
  est <- blank(
    data.table::copy(results$estimates),
    .tte_horizon_withheld(results$estimates$horizon_status),
    .EXHIBIT_CONTRASTS,
    "nnt_direction"
  )
  curves <- data.table::copy(results$curves)
  i <- match(
    paste(curves$ett_id, curves$estimand),
    paste(est$ett_id, est$estimand)
  )
  # The accessors of clone-censor-weight have removed what the rule withholds.
  sequential <- is.na(curves[["analysis"]] %||% rep(NA, nrow(curves)))
  status <- ifelse(
    sequential,
    est$horizon_status[i],
    curves[["horizon_status"]] %||% NA_character_
  )
  data.table::set(curves, j = "horizon_status", value = as.character(status))
  late <- sequential &
    .tte_horizon_withheld(curves$horizon_status) &
    !(curves$follow_up_interval <= est$horizon_reportable_weeks[i]) %in% TRUE
  results$estimates <- est
  results$curves <- blank(curves, late, c("surv", "risk", "risk_death"))
  return(results)
}

#' The descriptions of the study variables, or `NULL`
#'
#' The export goes on without them. `$write_documents()` then says what the
#' document sources lack.
#' @noRd
.plan_results_variables <- function(plan) {
  if (is.null(plan$document_sources)) {
    return(NULL)
  }
  uses <- tryCatch(.doc_variables(plan), error = function(e) return(NULL))
  return(if (!is.null(uses)) data.table::as.data.table(uses))
}

#' The settings of the censoring models of each reported ETT, as a sentence
#' @noRd
.plan_results_censoring <- function(plan, reported) {
  if (is.null(plan$spec) || NROW(reported) == 0L) {
    return(NULL)
  }
  # The settings are those of the sequential design.
  ids <- as.character(reported$ett_id[!.tte_ett_is_ccw(reported, plan$spec)])
  return(lapply(stats::setNames(ids, ids), function(id) {
    return(.doc_ipcw_settings(plan, id))
  }))
}

#' The arms of each enrollment
#'
#' @param plan A `TTEPlan`.
#' @param eids Character vector, the enrollment ids.
#' @return A data.table with two rows per enrollment: `enrollment_id`, `arm`,
#'   `arm_name` and `reference`. `arm` is a factor whose first level is the
#'   comparator, and `reference` is `TRUE` for the comparator. `arm_name` is
#'   `NA` when the spec names no arms.
#' @noRd
.plan_results_arms <- function(plan, eids) {
  levels <- c("comparator", "intervention")
  arm <- rep(levels, times = length(eids))
  arm_name <- unlist(lapply(eids, function(eid) {
    labels <- .lookup_arm_labels(plan$spec, eid)
    if (is.null(labels)) {
      return(rep(NA_character_, length(levels)))
    }
    return(vapply(
      levels,
      function(a) return(as.character(labels[[a]])),
      character(1),
      USE.NAMES = FALSE
    ))
  }))
  return(data.table::data.table(
    enrollment_id = rep(eids, each = length(levels)),
    arm = factor(arm, levels = levels),
    arm_name = as.character(arm_name),
    reference = arm == "comparator"
  ))
}

#' The provenance stamps of every stored s3 result, merged
#'
#' `$export_tables()` copies them into the manifest of `results.qs2`. The
#' results of a feasibility-horizon ETT count too, because the horizon
#' decision of another ETT can come from them.
#'
#' @param plan A `TTEPlan` with stored results.
#' @return A list: `data_files`, one row per file, `packages_s3`, and the
#'   sorted distinct values of `spec_md5_s3` and `spec_digest_s3`. A scoped
#'   `$s3_analyze()` can leave results of two specs in one plan. It stops when
#'   a result lacks a stamp, and when two results saw two states of one file.
#' @noRd
.plan_s3_stamps <- function(plan) {
  results <- c(plan$results_enrollment, plan$results_ett)
  stamps <- c("spec_md5_s3", "spec_digest_s3", "data_files", "packages_s3")
  bare <- vapply(
    results,
    function(r) {
      return(any(vapply(
        stamps,
        function(k) return(is.null(r[[k, exact = TRUE]])),
        logical(1)
      )))
    },
    logical(1)
  )
  if (any(bare)) {
    stop(
      "export_tables(): these stored results do not name the spec, the files ",
      "and the packages they came from: ",
      paste(names(results)[bare], collapse = ", "),
      ". Run $s3_analyze() again.",
      call. = FALSE
    )
  }
  pick <- function(k) return(unname(lapply(results, function(r) r[[k]])))
  data_files <- do.call(.s3_files_union, pick("data_files"))
  twice <- unique(data_files$file[duplicated(data_files$file)])
  if (length(twice) > 0L) {
    stop(
      "export_tables(): the stored results saw two different states (size or ",
      "modification time) of: ",
      paste(twice, collapse = ", "),
      ". Run $s3_analyze() again.",
      call. = FALSE
    )
  }
  return(list(
    data_files = data_files,
    packages_s3 = do.call(.s3_packages_union, pick("packages_s3")),
    spec_md5_s3 = sort(unique(unlist(pick("spec_md5_s3")))),
    spec_digest_s3 = sort(unique(unlist(pick("spec_digest_s3"))))
  ))
}

#' The name and md5 of the spec of a plan, for the manifest
#'
#' The study folder is the parent of the folder that holds the spec. The name
#' of a spec file is its path relative to the study folder, as
#' `specs/spec_v001.yaml`.
#'
#' @param plan A `TTEPlan`.
#' @return A named character(1). The name is `spec (in memory)` for a plan
#'   built in code, and the value is then the digest of its spec object.
#' @noRd
.plan_spec_source <- function(plan) {
  md5 <- .tte_spec_md5(plan)
  if (is.null(plan$dir_spec_cp)) {
    return(c("spec (in memory)" = md5))
  }
  dir_spec <- normalizePath(plan$dir_spec, winslash = "/")
  name <- paste0(basename(dir_spec), "/", basename(plan$spec_path))
  return(stats::setNames(md5, name))
}

#' Write `results.qs2` with its manifest
#'
#' `writeit::write_results()` adds the manifest, checks the object and writes
#' the file in one step. `source_md5` is the spec file at export. The spec that
#' s3 used and the spec object in the file MAY differ from it.
#' `$reload_spec()` skips a structural change, and a script can edit
#' `plan$spec`. The manifest holds the digest of each.
#'
#' @param plan A `TTEPlan` with stored results.
#' @param path Character(1), the output path.
#' @param protocol_ett_id As in `.plan_results_object()`.
#' @return `path`, invisibly.
#' @noRd
.plan_write_results <- function(plan, path, protocol_ett_id = NULL) {
  results <- .plan_results_object(plan, protocol_ett_id)
  stamps <- .plan_s3_stamps(plan)
  writeit::write_results(
    results,
    path = path,
    version = results$spec_version,
    source_md5 = .plan_spec_source(plan),
    data_files = stamps$data_files,
    manifest_extra = list(
      spec_md5_s3 = stamps$spec_md5_s3,
      spec_digest_s3 = stamps$spec_digest_s3,
      spec_digest = .tte_spec_digest(results$spec),
      packages_s3 = stamps$packages_s3,
      # Frozen at s1. The skeleton files can be of a later build.
      packages_skeleton = plan$skeleton_summary[["packages"]]
    )
  )
  return(invisible(path))
}

# The columns of `plan$ett` that name a file on the host that ran the plan.
# `.plan_results_object()` leaves them out of its `ett` field.
.RESULTS_ETT_FILE_COLS <- c(
  "file_raw",
  "file_imp",
  "file_analysis",
  "file_analysis_itt"
)
