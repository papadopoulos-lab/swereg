# `$s3_feasibility()` for clone-censor-weight. It reads the files of s1 and s2,
# and computes no risk and no contrast.

#' Worker: the minimum-events decisions and the persons of one ETT
#'
#' @param weights_path,ett_id,follow_up,arms,horizon_rule,n_threads,made_by As for
#'   `.s3_ccw_worker()`, and so are the two arguments that it does not use.
#' @param conf_level,estimates Not used.
#' @return The slots of `.tte_ccw_judge()`. The records hold no event count, rate
#'   or expected events.
#' @noRd
.s3_feasibility_ccw_worker <- function(
  weights_path,
  ett_id,
  follow_up,
  arms,
  conf_level,
  horizon_rule,
  estimates,
  n_threads,
  made_by
) {
  data.table::setDTthreads(n_threads)
  stored <- qs2_read(weights_path, nthreads = 1L)
  .tte_ccw_check_file(stored$made_by, made_by, weights_path)
  out <- .tte_ccw_judge(stored, arms, follow_up, horizon_rule)
  out$horizon_ccw <- lapply(out$horizon_ccw, function(records) {
    return(lapply(records, function(record) {
      return(c(record[c("arm", "reference")], .tte_feasibility_strip(record)))
    }))
  })
  return(out)
}

#' Worker: the persons of one enrollment, from the panel of s1
#'
#' @param panel_path The panel file of s1.
#' @param made_by The record that the panel file MUST have.
#' @param arms The table of `.tte_ccw_arms()`.
#' @return `list(persons_ccw = )`, with effective numbers of the treatment weights.
#' @noRd
.s3_feasibility_persons_worker <- function(panel_path, made_by, arms) {
  panel <- qs2_read(panel_path, nthreads = 1L)
  .tte_ccw_check_file(panel$made_by, made_by, panel_path)
  return(list(
    persons_ccw = .tte_ccw_persons_weighted(panel$persons, arms = arms)
  ))
}

#' The clone-censor-weight part of `$s3_feasibility()`
#'
#' @param plan A `TTEPlan`.
#' @param output_dir The directory of the files.
#' @param rule The minimum-events rule.
#' @param n_threads,n_workers,dev_path,p The settings of the workers.
#' @return A list by ETT id. Each element has `horizon_ccw` and `persons_ccw`.
#' @noRd
.s3f_ccw <- function(
  plan,
  output_dir,
  rule,
  n_threads,
  n_workers,
  dev_path,
  p
) {
  ett <- plan$ett
  rows <- which(.tte_ett_is_ccw(ett, plan$spec))
  if (length(rows) == 0L) {
    return(list())
  }
  out <- .batch_run(
    target = .batch_target("swereg", ".s3_feasibility_ccw_worker"),
    items = .s3_ccw_items(rows, ett, plan$spec, output_dir, rule, n_threads),
    n_workers = n_workers,
    dev_path = dev_path,
    p = p
  )
  names(out) <- ett$ett_id[rows]
  return(.s3_apply_ccw_rule(out, names(out), ett))
}

# Has s1 run, and s2 not, in a plan with clone-censor-weight?
.s3f_before_s2 <- function(plan) {
  return(
    any(.tte_ett_is_ccw(plan$ett, plan$spec)) &&
      !any(plan$ett[["s1_run_id"]] %in% plan$s1_run_id)
  )
}

#' The part of the feasibility step that needs s1 only
#'
#' It writes feasibility.xlsx with the sheet of the persons, and nothing else.
#'
#' @param plan A `TTEPlan`.
#' @param output_dir The directory of the files.
#' @param n_workers,dev_path The settings of the workers.
#' @return `plan`, invisibly.
#' @noRd
.s3f_persons_only <- function(plan, output_dir, n_workers, dev_path) {
  ett <- plan$ett
  rows <- which(
    .tte_ett_is_ccw(ett, plan$spec) & !duplicated(ett$enrollment_id)
  )
  items <- lapply(rows, function(i) {
    id <- as.character(ett$enrollment_id[i])
    return(list(
      panel_path = file.path(output_dir, .tte_ccw_panel_file(ett$file_imp[i])),
      made_by = .tte_ccw_panel_made_by(ett, plan$spec, id, plan$s1_run_id),
      arms = .tte_ccw_arms(plan$spec, id)
    ))
  })
  names(items) <- ett$ett_id[rows]
  slots <- .batch_run(
    target = .batch_target("swereg", ".s3_feasibility_persons_worker"),
    items = items,
    n_workers = n_workers,
    dev_path = dev_path,
    p = progressr::progressor(steps = length(items))
  )
  names(slots) <- names(items)
  wb <- openxlsx::createWorkbook()
  .write_ccw_persons_sheet(wb, plan, .tte_ccw_persons_of(plan, slots))
  path <- file.path(plan$dir_results, .FILENAME_FEASIBILITY_XLSX)
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  cat(
    "feasibility: s2 has not run, so ",
    path,
    " has the persons in each arm only. Run s2 and this step again for the ",
    "minimum-events rule.\n",
    sep = ""
  )
  return(invisible(plan))
}

# The line of `.feasibility_report()` for clone-censor-weight.
.s3f_ccw_report <- function(results) {
  if (length(results) > 0L) {
    .s3_ccw_report(results, "feasibility", "would withhold")
  }
  return(invisible(NULL))
}
