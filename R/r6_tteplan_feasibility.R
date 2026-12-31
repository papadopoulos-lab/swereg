# TTEPlan$s3_feasibility(): the minimum-events rule after s2, before any
# outcome model.
#
# The step answers one question per ETT and estimand: will s3 report this
# estimand, and to which horizon? It reads the same analysis files, weights,
# follow-up and rule as `$s3_analyze()`, because both resolve them through
# `.tte_s3_resolve_ett()`. It calls the same `.tte_horizon_record()`, so it
# cannot decide differently.
#
# The record holds the weighted events, the pooled rate and the expected
# events of each arm and window. `.tte_horizon_decision()` needs the expected
# events, so the worker builds the full record. The worker then keeps only the
# columns of `.FEASIBILITY_WINDOW_COLS` and the fields of
# `.FEASIBILITY_RECORD_FIELDS`, before anything leaves the subprocess.

#' The file name of the feasibility workbook, in `plan$dir_results`.
#' @noRd
.FILENAME_FEASIBILITY_XLSX <- "feasibility.xlsx"

#' The window columns that leave the feasibility worker.
#'
#' The worker drops every other column: `events_weighted`, `rate_pooled` and
#' `events_expected`.
#' @noRd
.FEASIBILITY_WINDOW_COLS <- c(
  "window_lo",
  "window_hi",
  "arm",
  "py_weighted",
  "pass"
)

#' The record fields that leave the feasibility worker.
#' @noRd
.FEASIBILITY_RECORD_FIELDS <- c(
  "rule",
  "weight_col",
  "follow_up",
  "windows",
  "reportable_weeks",
  "withheld",
  "fail_lo",
  "fail_hi",
  "fail_arm",
  "status",
  "max_passing_cut",
  "exempt",
  "by_year"
)

#' @include r6_tteplan.R
#' @description Decide after s2 which ETTs and estimands pass the
#' minimum-events rule, and to which horizon. The method fits no outcome
#' model, and `self$feasibility` holds no event count, rate or expected events.
#'
#' @details
#' The method reads the analysis files that s2 wrote. It resolves the file,
#' the weight column, the follow-up and the rule of each estimand with the
#' same code as `$s3_analyze()`. It then calls the same window computation and
#' decision. `reportable_weeks`, `withheld` and `status` are therefore the
#' values that `$s3_analyze()` stores in `horizon_pp` and `horizon_itt`.
#'
#' The worker subprocess computes the expected events, because the decision
#' needs them. It drops `events_weighted`, `rate_pooled` and `events_expected`
#' before it returns. The method stores the result in `self$feasibility`.
#' Each window keeps `window_lo`, `window_hi`, `arm`, `py_weighted` and
#' `pass`.
#'
#' The decision depends on the observed events, through the pooled rate.
#' Neither `self$feasibility` nor `feasibility.xlsx` holds an event count, a
#' rate or expected events after time zero by arm, or an effect estimate. The
#' Coverage (whole dataset) sheet counts the persons with each outcome column
#' in the whole skeleton, before eligibility and blind to arm. The
#' record keeps `max_passing_cut`: the largest cut of a coarse grid at which
#' the estimand passes. The Attrition by arm sheet keeps the eligibility
#' counts by arm, including people excluded for an outcome event before time
#' zero.
#'
#' The intention-to-treat record of each ETT takes the decision of its
#' per-protocol record, as in `$s3_analyze()`. Some ETTs have a follow-up
#' that is not a whole number of years. The per-protocol record of such an ETT
#' first takes the decision of the ETT at the next whole year.
#'
#' The method writes `feasibility.xlsx` to `self$dir_results`, the directory
#' of `$export_tables()`. `$export_tables()` also writes it, from the s3
#' results. The feasibility sheets appear only in `feasibility.xlsx`, in this order.
#' \describe{
#'   \item{Study Specification}{The study design, the variables and their
#'     ICD-10 and ATC codes.}
#'   \item{Arm sizes}{One row per enrollment: the person-trials eligible for
#'     each arm, summed over trials, the comparator-to-intervention ratio
#'     they give, the ratio the spec asks for, and the person-trials the
#'     comparator draw took. `Flag` reads `Comparator rarer than intervention:
#'     consider reversing the arms` when fewer person-trials are eligible for
#'     the comparator than for the intervention, and `Comparator pool short
#'     of the target ratio` when the comparator pool is larger but cannot fill
#'     the ratio. One row per subgroup level follows the row of its
#'     enrollment. It shows the enrolled person-trials of that level per arm
#'     at baseline in the s1 raw file. The level `missing` counts the
#'     person-trials with no value. The eligible and ratio cells of a level
#'     row read `n/a`. The sheet holds no outcome.}
#'   \item{Coverage (whole dataset)}{One row per skeleton column that the
#'     spec reads, with its role: outcome, inclusion, exclusion, confounder,
#'     rare-condition candidate or treatment level. The persons with the
#'     column come from the skeleton summary of `$process_skeletons()`, over
#'     every person and week and blind to arm. A column with 0 persons is
#'     flagged as not in the data. A rare-condition candidate held by fewer
#'     than `min_n` persons in the whole dataset is marked as a certain
#'     exclusion.}
#'   \item{Coverage (ETT)}{Per enrollment: the persons each eligibility
#'     criterion removed, flagged when it removes nobody, and the
#'     person-trials of each confounder level per arm at baseline, flagged
#'     when an arm holds none. Per ETT: the largest cut of the minimum-events
#'     rule that the outcome passes, flagged when it passes none.}
#'   \item{Attrition by arm}{One column per comparison and arm: the
#'     person-trials left after each eligibility step, and removed by it,
#'     before the comparator draw.}
#'   \item{Rare conditions by comparison}{One row per candidate of the
#'     rare-condition rule. `Decision` holds the decision of s1: adjusted or
#'     excluded. For each condition, the column of each comparison gives the
#'     lower of the two arm counts of persons with that condition at baseline.
#'     The sheet is absent when the spec has no `rare_condition_rule`.}
#'   \item{Minimum events}{One row per comparison, and one column per outcome
#'     and whole follow-up year. Each cell is the largest cut of 1, 2, 3, 4,
#'     5, 10 and 20 at which the per-protocol estimate passes the rule. The
#'     comparison of an exempt enrollment ends with ` (exempt)`. One row per
#'     subgroup level follows the row of its comparison, labelled
#'     `<comparison> | <subgroup name>: <level>`. Its cells come from the
#'     record of that level.}
#'   \item{Longest reportable}{The same rows, and one column per outcome and
#'     threshold, at 5, 10, 20 and the threshold of the spec. Each cell is the
#'     longest horizon up to which every year passes the threshold. The
#'     column of the spec threshold reads the stored verdict of the rule.}
#'   \item{Table 1 (filterable)}{The unweighted baseline table of every
#'     enrollment, in one table with an autofilter. `File` reads
#'     `s1 (unimputed)` for the s1 raw file, before imputation, and
#'     `s2 (imputed)` for the smallest s2 analysis file of the enrollment.}
#'   \item{Protocol adherence}{One row per comparison and arm. `N (ITT)`
#'     counts the person-trials still observed and `N (PP)` those still on
#'     protocol. `%` is 100 x N (PP) / N (ITT). The sheet shows weeks 13 and
#'     26 and every multiple of 52 up to the last stored week. The counts are
#'     unweighted and come from the s1 raw file. The sheet is absent when no
#'     enrollment has an adherence table.}
#' }
#'
#' An ETT with the design `clone_censor_weight` has one decision for each
#' contrast and analysis, and those rows replace the row of its comparison. The
#' sheet `Persons by arm` counts the persons who start treatment, who reach each
#' minimum and who remain in each arm at the end of each year, with the effective
#' number of persons. These counts need no outcome. Between s1 and s2, the method
#' writes this sheet only, and leaves `self$feasibility` as it is.
#'
#' The method stops when the spec has no
#' `min_expected_events_per_arm_per_year`. It also stops unless s1 completed
#' and s2 wrote every analysis file after that s1 run.
#'
#' @param n_workers Integer >= 1. The number of concurrent worker
#'   subprocesses. Each worker reads one analysis file. The default reads
#'   `default_n_workers("feasibility")`.
#' @param output_dir Optional directory of the analysis files. If `NULL`
#'   (default), the method uses `self$dir_tteplan`, then the legacy
#'   `self$output_dir`.
#' @param swereg_dev_path Path to a local swereg source tree for the
#'   workers, or `NULL`.
#' @return The plan, invisibly. `self$feasibility` is a list:
#'   \describe{
#'     \item{records}{A list keyed by ETT id, then by estimand (`pp`, `itt`).
#'       Each record holds `rule`, `weight_col`, `follow_up`, `windows`,
#'       `reportable_weeks`, `withheld`, `fail_lo`, `fail_hi`, `fail_arm`,
#'       `status`, `max_passing_cut`, `exempt` and `by_year`. `by_year` holds
#'       one row per follow-up year: `year`, `reportable` and
#'       `max_passing_cut`, the decision up to the end of that year. It holds
#'       no expected events. `exempt` is `TRUE` when the
#'       spec sets `minimum_events_rule_exempt: true` on the enrollment of the
#'       ETT. `withheld` then still holds the verdict of the rule, and `$s3_analyze()`
#'       will withhold none of the estimates. The `itt` record also holds
#'       `decided_by = "pp"`. When the ETT has subgroup variables, the `pp`
#'       record holds `subgroups`: a list by subgroup variable, then by
#'       level, of the record of that level. Rows with no subgroup value
#'       belong to no level. A clone-censor-weight ETT has `ccw` in place of
#'       `pp` and `itt`: the record of each contrast, by analysis.}
#'     \item{persons}{The counts of the sheet `Persons by arm`, for a plan with
#'       clone-censor-weight.}
#'     \item{s1_run_id}{The s1 run of the analysis files.}
#'     \item{swereg_version}{The swereg version that ran the method.}
#'     \item{computed_at}{When the method ran.}
#'   }
TTEPlan$set(
  "public",
  "s3_feasibility",
  function(
    n_workers = default_n_workers("feasibility"),
    output_dir = NULL,
    swereg_dev_path = NULL
  ) {
    n_workers <- .validate_n_workers(n_workers, "s3_feasibility()")
    where <- "s3_feasibility()"
    horizon_rule <- .tte_assert_horizon_rule_present(self$spec, where)
    .tte_assert_sparse_decision_current(self, where)
    .tte_assert_s1_completed(self, where)
    output_dir <- .tte_s3_output_dir(self, output_dir)
    if (.s3f_before_s2(self)) {
      return(.s3f_persons_only(self, output_dir, n_workers, swereg_dev_path))
    }
    ett <- self$ett
    .tte_assert_s2_current(self, where, ett$ett_id)
    n_threads <- .threads_per_worker(n_workers)

    # One item per ETT and estimand. The file, the weight, the follow-up and
    # the rule come from the resolver that `$s3_analyze()` calls.
    is_ccw <- .tte_ett_is_ccw(ett, self$spec)
    sequential <- if (any(is_ccw)) ett[!is_ccw] else ett
    built <- .s3f_items(
      sequential,
      output_dir,
      horizon_rule,
      self$spec,
      n_threads
    )
    items <- built$items
    item_map <- built$item_map

    # One baseline item per enrollment, as s3 builds it.
    enr_ids <- unique(ett$enrollment_id)
    enr_items <- lapply(enr_ids, function(eid) {
      return(.tte_s3_enrollment_item(self, eid, output_dir, n_threads)$item)
    })
    names(enr_items) <- enr_ids

    p <- progressr::progressor(
      steps = length(items) + length(enr_items) + sum(is_ccw)
    )
    recs <- list()
    if (length(items) > 0L) {
      recs <- .batch_run(
        target = .batch_target("swereg", ".s3_feasibility_worker"),
        items = items,
        n_workers = n_workers,
        dev_path = swereg_dev_path,
        p = p
      )
    }
    baselines <- list()
    if (length(enr_items) > 0L) {
      baselines <- .batch_run(
        target = .batch_target("swereg", ".s3_enrollment_worker"),
        items = enr_items,
        n_workers = n_workers,
        dev_path = swereg_dev_path,
        p = p
      )
      names(baselines) <- enr_ids
    }

    records <- .s3f_records(recs, item_map, where)
    # A part-year ETT takes the per-protocol decision of its source ETT, as
    # in `$s3_analyze()`.
    records <- .s3f_apply_sources(records, ett, where)
    ccw <- .s3f_ccw(
      self,
      output_dir,
      horizon_rule,
      n_threads,
      n_workers,
      swereg_dev_path,
      p
    )

    self$feasibility <- list(
      records = c(
        records,
        lapply(ccw, function(x) return(list(ccw = x$horizon_ccw)))
      ),
      s1_run_id = self$s1_run_id,
      swereg_version = as.character(utils::packageVersion("swereg")),
      computed_at = Sys.time()
    )
    if (length(ccw) > 0L) {
      self$feasibility$persons <- .tte_ccw_persons_of(self, ccw)
    }

    path <- file.path(self$dir_results, .FILENAME_FEASIBILITY_XLSX)
    dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
    # The worker results hold the adherence table of each enrollment.
    adherence <- lapply(baselines, function(b) b[["adherence"]])
    adherence <- adherence[
      names(adherence) %in% as.character(sequential$enrollment_id)
    ]
    .write_feasibility_xlsx(self, baselines, path, adherence)
    cat("feasibility: wrote ", path, "\n", sep = "")
    if (length(records) > 0L) {
      .feasibility_report(records)
    }
    .s3f_ccw_report(ccw)
    .arm_sizes_report(.tte_arm_sizes(self))
    return(invisible(self))
  }
)


#' The worker items of `$s3_feasibility()`
#'
#' Builds one item per ETT and estimand. The per-protocol item also holds the
#' subgroup variables of the ETT.
#'
#' @param ett The ETT table of the plan.
#' @param output_dir The directory of the analysis files.
#' @param horizon_rule The minimum-events rule of the spec.
#' @param spec The spec of the plan.
#' @param n_threads The data.table threads of each worker.
#' @return A list: `items`, named `<ett_id>__<estimand>`, and `item_map`,
#'   which holds the ETT id and the estimand of each item.
#' @noRd
.s3f_items <- function(ett, output_dir, horizon_rule, spec, n_threads) {
  items <- list()
  item_map <- list()
  for (i in seq_len(nrow(ett))) {
    r <- .tte_s3_resolve_ett(ett, i, output_dir, horizon_rule, spec)
    sg_vars <- if ("subgroup_vars" %in% names(ett)) {
      as.character(unlist(ett$subgroup_vars[[i]]))
    } else {
      character(0)
    }
    for (est in names(r$estimands)) {
      # The per-protocol item also judges each subgroup level. The
      # intention-to-treat estimate follows the per-protocol decision.
      items[[length(items) + 1L]] <- list(
        analysis_path = r$estimands[[est]]$path,
        ett_id = r$ett_id,
        n_threads = n_threads,
        weight_col = r$estimands[[est]]$weight,
        follow_up = r$follow_up,
        horizon_rule = r$rule,
        subgroup_vars = if (est == "pp") sg_vars else character(0)
      )
      item_map[[length(item_map) + 1L]] <- list(
        ett_id = r$ett_id,
        estimand = est
      )
    }
  }
  names(items) <- vapply(
    item_map,
    function(m) {
      return(paste(m$ett_id, m$estimand, sep = "__"))
    },
    character(1)
  )
  return(list(items = items, item_map = item_map))
}


#' The records of `$s3_feasibility()`, by ETT and estimand
#'
#' Stops when a worker returned no decision of the minimum-events rule.
#'
#' @param recs The worker results, in the order of `item_map`.
#' @param item_map The ETT id and the estimand of each item.
#' @param where The name of the method, for the error message.
#' @return A list keyed by ETT id, then by estimand.
#' @noRd
.s3f_records <- function(recs, item_map, where) {
  records <- list()
  for (j in seq_along(item_map)) {
    m <- item_map[[j]]
    rec <- recs[[j]]
    if (!is.list(rec) || !is.logical(rec$withheld) || is.na(rec$withheld)) {
      stop(
        where,
        ": ETT ",
        m$ett_id,
        " has no decision of the minimum-events rule for the ",
        .TTE_ESTIMANDS[[m$estimand]],
        " estimand. Its worker failed. Fix the cause and rerun ",
        "$s3_feasibility().",
        call. = FALSE
      )
    }
    if (is.null(records[[m$ett_id]])) {
      records[[m$ett_id]] <- list()
    }
    records[[m$ett_id]][[m$estimand]] <- rec
  }
  return(records)
}


#' The source decisions of the part-year ETTs in `$s3_feasibility()`
#'
#' A part-year ETT takes the per-protocol decision of its source ETT, as in
#' `$s3_analyze()`. Pass 1 covers every other ETT, and pass 2 the part-year
#' ETTs. The intention-to-treat record follows the per-protocol decision.
#'
#' @param records The records, keyed by ETT id, then by estimand.
#' @param ett The ETT table of the plan.
#' @param where The name of the method, for the error message.
#' @return `records`, with the decisions applied.
#' @noRd
.s3f_apply_sources <- function(records, ett, where) {
  sources <- .tte_horizon_sources(ett)
  part <- names(records) %in% names(sources)
  for (eid in c(names(records)[!part], names(records)[part])) {
    src <- sources[[eid]]
    if (!is.null(src)) {
      records[[eid]]$pp <- .tte_horizon_from_source(
        records[[eid]]$pp,
        records[[src$ett_id]]$pp,
        eid,
        src,
        where
      )
      # Each subgroup level takes the decision of the same level of the
      # source, as in `$s3_analyze()`.
      for (sv in names(records[[eid]]$pp$subgroups)) {
        records[[eid]]$pp$subgroups[[sv]] <-
          .tte_horizon_subgroup_from_source(
            records[[eid]]$pp$subgroups[[sv]],
            records[[src$ett_id]]$pp$subgroups[[sv]],
            eid,
            src,
            sv,
            where
          )
      }
    }
    records[[eid]]$itt <- .tte_horizon_follow_pp(
      records[[eid]]$pp,
      records[[eid]]$itt
    )
  }
  return(records)
}


#' Worker of `$s3_feasibility()`: the decision of one ETT and one estimand
#'
#' Reads one analysis file and builds the horizon record with
#' `.tte_horizon_record()`, the function the s3 risk-difference item calls.
#' It returns the record without `events_weighted`, `rate_pooled` and
#' `events_expected`. For each subgroup variable, it builds the record of
#' each level with `.tte_horizon_subgroup_records()`, the function of s3, and
#' strips each one the same way.
#'
#' @param analysis_path Path to the analysis `.qs2` file of the estimand.
#' @param ett_id Character(1), the ETT id, for the item name.
#' @param n_threads Integer(1), the data.table threads.
#' @param weight_col Character(1), the weight column of the estimand.
#' @param follow_up Numeric(1), the follow-up of the ETT in weeks.
#' @param horizon_rule The rule, a list holding `min_expected_events`.
#' @param subgroup_vars Character, the subgroup columns to judge per level.
#' @return The stripped record, from `.tte_feasibility_strip()`. When
#'   `subgroup_vars` is not empty, `subgroups` holds a list by subgroup
#'   variable, then by level, of the stripped per-level records.
#' @noRd
.s3_feasibility_worker <- function(
  analysis_path,
  ett_id,
  n_threads,
  weight_col,
  follow_up,
  horizon_rule,
  subgroup_vars = character(0)
) {
  data.table::setDTthreads(n_threads)
  enrollment <- swereg::qs2_read(analysis_path, nthreads = 1L)
  design <- enrollment$design
  rec <- .tte_horizon_record(
    enrollment$data,
    weight_col,
    follow_up,
    horizon_rule,
    design$treatment_var,
    design$tstart_var,
    design$tstop_var
  )
  out <- .tte_feasibility_strip(rec)
  if (length(subgroup_vars) > 0L) {
    out$subgroups <- lapply(stats::setNames(nm = subgroup_vars), function(sv) {
      recs <- .tte_horizon_subgroup_records(
        enrollment$data,
        sv,
        weight_col,
        follow_up,
        horizon_rule,
        design$treatment_var,
        design$tstart_var,
        design$tstop_var
      )
      return(lapply(recs, .tte_feasibility_strip))
    })
  }
  return(out)
}


#' Keep only the outcome-free part of a horizon record
#'
#' @param rec A record from `.tte_horizon_record()`.
#' @return `rec` with the fields of `.FEASIBILITY_RECORD_FIELDS`. Its window
#'   table holds the columns of `.FEASIBILITY_WINDOW_COLS` and no other.
#' @noRd
.tte_feasibility_strip <- function(rec) {
  rec <- rec[.FEASIBILITY_RECORD_FIELDS]
  rec$windows <- rec$windows[, .FEASIBILITY_WINDOW_COLS, with = FALSE]
  return(rec)
}


#' The unweighted baseline panels of each enrollment, from the s3 results
#'
#' Reads the stored unimputed and imputed unweighted panels through
#' `$get_baselines()`, for the Table 1 (filterable) sheet.
#'
#' @param plan A `TTEPlan` with s3 results.
#' @param enrollment_ids Character, the enrollments, in the order of the sheet.
#' @return A named list by enrollment id, each with `table1_raw` and
#'   `table1_unweighted`.
#' @noRd
.tte_feasibility_baselines <- function(plan, enrollment_ids) {
  base_all <- plan$get_baselines()
  baselines <- lapply(enrollment_ids, function(eid) {
    arms <- .baseline_arm_labels(base_all, eid)
    panel <- function(imputation) {
      return(.baseline_panel(
        base_all,
        eid,
        imputation,
        "none",
        "supplementary",
        arms
      ))
    }
    return(list(
      table1_raw = panel("raw"),
      table1_unweighted = panel("imputed")
    ))
  })
  names(baselines) <- enrollment_ids
  return(baselines)
}


#' Write feasibility.xlsx from the s3 results
#'
#' `$export_tables()` calls it, so a normal run gives the feasibility
#' workbook beside `tables.xlsx`. Both export methods
#' write the feasibility sheets through `.write_feasibility_sheets()`. The
#' Minimum events sheets read the per-protocol horizon records that s3
#' stored, feasibility-horizon ETTs included, and the per-level records of
#' each subgroup variable. The Arm sizes sheet reads the stored
#' `subgroup_counts`.
#'
#' @param plan A `TTEPlan` with s3 results.
#' @param path Character(1), the `.xlsx` path.
#' @param enrollment_ids Character, the enrollments of the reported ETTs, in
#'   the order of Table 1 (filterable).
#' @return `path`, invisibly.
#' @noRd
.plan_export_feasibility <- function(plan, path, enrollment_ids) {
  baselines <- .tte_feasibility_baselines(plan, enrollment_ids)
  .write_feasibility_xlsx(
    plan,
    baselines,
    path,
    adherence = .tte_adherence_by_enrollment(plan),
    records = .acc_horizon_records(plan, "pp", subgroups = TRUE),
    subgroup_counts = .tte_coverage_by_enrollment(
      plan,
      baselines,
      slot = "subgroup_counts"
    ),
    rerun = "$s3_analyze()",
    persons = .acc_ccw_persons(plan)
  )
  return(invisible(path))
}


#' The baseline confounder or subgroup counts of each enrollment
#'
#' Reads the `slot` of each worker result in `baselines`, and otherwise the
#' one s3 stored, through `.acc_coverage()`.
#'
#' @param plan A TTEPlan.
#' @param baselines Named list by enrollment id.
#' @param enrollment_ids Character, the enrollments to read.
#' @param slot Character(1), `"coverage"` or `"subgroup_counts"`.
#' @return A named list by enrollment id.
#' @noRd
.tte_coverage_by_enrollment <- function(
  plan,
  baselines,
  enrollment_ids = names(baselines),
  slot = "coverage"
) {
  stored <- .acc_coverage(plan, enrollment_ids, slot)
  out <- lapply(enrollment_ids, function(eid) {
    return(baselines[[eid]][[slot]] %||% stored[[eid]])
  })
  names(out) <- enrollment_ids
  return(out)
}


#' Write the feasibility sheets into a workbook
#'
#' The one writer of the feasibility sheets. `feasibility.xlsx` holds these
#' sheets and no other.
#'
#' @param wb An openxlsx workbook.
#' @param plan A TTEPlan.
#' @param baselines Named list by enrollment id. Each element holds the
#'   panels `table1_raw` and `table1_unweighted`.
#' @param adherence A named list by enrollment id, each element a stored
#'   adherence table or `NULL`.
#' @param records A list keyed by ETT id: the per-protocol horizon record of
#'   each ETT.
#' @param coverage A named list by enrollment id: the baseline confounder
#'   counts of `.tte_coverage_by_enrollment()`.
#' @param subgroup_counts A named list by enrollment id: the baseline counts
#'   of each subgroup level, from `.tte_subgroup_baseline_counts()`.
#' @param rerun Character(1), the method that stores the counts, for the
#'   message of `.tte_assert_subgroup_counts()`.
#' @param persons The list of `.tte_ccw_persons_of()`, or `NULL`.
#' @return A named character vector: the description of each sheet written,
#'   named by the sheet, in order.
#' @noRd
.write_feasibility_sheets <- function(
  wb,
  plan,
  baselines,
  adherence,
  records,
  coverage,
  subgroup_counts = list(),
  rerun = "$s3_analyze()",
  persons = NULL
) {
  .tte_assert_subgroup_counts(plan, subgroup_counts, rerun)
  header <- openxlsx::createStyle(
    textDecoration = "bold",
    fgFill = "#EFEFEF",
    border = "bottom"
  )
  .write_spec_summary(wb, plan)
  .write_arm_sizes_sheet(wb, plan, header, subgroup_counts)
  .write_ccw_persons_sheet(wb, plan, persons)
  .write_coverage_sheets(wb, plan, coverage, records, header)
  .write_overview_attrition(wb, plan)
  .write_overview_rare(wb, plan)
  .write_overview_min_events(wb, plan, records, subgroup_counts)
  .write_overview_table1(wb, plan, baselines)
  adh <- .write_adherence_sheet(wb, plan, adherence)
  desc <- c(
    "Study Specification" = "Study design, variables, ICD-10/ATC codes",
    "Arm sizes" = "Eligible and enrolled person-trials per arm; a comparator rarer than its intervention is flagged",
    "Persons by arm" = "Persons who start, reach each minimum and remain in each arm of clone-censor-weight",
    "Coverage (whole dataset)" = "Persons with each column the spec reads, in the whole skeleton",
    "Coverage (ETT)" = "Per enrollment and ETT: what each criterion removes, confounder levels per arm, outcome cuts",
    "Attrition by arm" = "Each eligibility step, left and removed, per arm and comparison",
    "Rare conditions by comparison" = "The rare-condition rule: minimum count across arms and the decision",
    "Minimum events" = "The largest passing cut per comparison, outcome and follow-up year",
    "Longest reportable" = "The longest horizon each threshold would report",
    "Table 1 (filterable)" = "Unweighted baseline characteristics of every comparison"
  )
  sheets <- intersect(names(desc), names(wb))
  return(c(desc[sheets], adh))
}


#' Write the feasibility workbook
#'
#' `$s3_feasibility()` and `$export_tables()` both call it. It holds the
#' sheets of `.write_feasibility_sheets()` and no other.
#'
#' @param plan A TTEPlan.
#' @param baselines Named list by enrollment id. Each element holds the
#'   panels `table1_raw` and `table1_unweighted`.
#' @param path Character(1), the `.xlsx` path.
#' @param adherence A named list by enrollment id, each element a stored
#'   adherence table or `NULL`.
#' @param records A list keyed by ETT id: the per-protocol horizon record of
#'   each ETT. The default reads `plan$feasibility$records`.
#' @param coverage A named list by enrollment id: the baseline confounder
#'   counts.
#' @param subgroup_counts A named list by enrollment id: the baseline counts
#'   of each subgroup level.
#' @param rerun Character(1), the method that stores the counts. The default
#'   names the feasibility step.
#' @param persons The list of `.tte_ccw_persons_of()`, or `NULL`.
#' @return `path`, invisibly.
#' @noRd
.write_feasibility_xlsx <- function(
  plan,
  baselines,
  path,
  adherence,
  records = lapply(plan$feasibility$records, function(r) {
    return(r$pp %||% .tte_ccw_sheet_record(r$ccw))
  }),
  coverage = .tte_coverage_by_enrollment(plan, baselines),
  subgroup_counts = .tte_coverage_by_enrollment(
    plan,
    baselines,
    slot = "subgroup_counts"
  ),
  rerun = "$s3_feasibility()",
  persons = plan$feasibility$persons
) {
  wb <- openxlsx::createWorkbook()
  .write_feasibility_sheets(
    wb,
    plan,
    baselines,
    adherence,
    records,
    coverage,
    subgroup_counts,
    rerun,
    persons
  )
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  return(invisible(path))
}


#' Name every ETT estimand that the rule would withhold, on stdout
#'
#' An estimand of an exempt enrollment is never named as withheld. When the
#' records hold one, a second line names each such estimand as exempt.
#'
#' @param records `plan$feasibility$records`.
#' @return `invisible(NULL)`.
#' @noRd
.feasibility_report <- function(records) {
  hits <- character(0)
  exempt <- character(0)
  n <- 0L
  for (eid in names(records)) {
    for (est in names(records[[eid]])) {
      n <- n + 1L
      rec <- records[[eid]][[est]]
      if (isTRUE(rec$exempt)) {
        exempt <- c(exempt, paste0(eid, " (", est, ")"))
      } else if (isTRUE(rec$withheld)) {
        hits <- c(
          hits,
          paste0(eid, " (", est, ", ", rec$reportable_weeks, " w)")
        )
      }
    }
  }
  if (length(hits) == 0L) {
    cat(sprintf(
      "feasibility: the minimum-events rule would withhold none of %d ETT estimands.\n",
      n
    ))
  } else {
    cat(sprintf(
      "feasibility: the minimum-events rule would withhold %d of %d ETT estimands (reportable weeks): %s\n",
      length(hits),
      n,
      paste(hits, collapse = ", ")
    ))
  }
  if (length(exempt) > 0L) {
    cat(sprintf(
      "feasibility: the specification exempts %d of %d ETT estimands from the minimum-events rule, so the rule would withhold none of their estimates: %s\n",
      length(exempt),
      n,
      paste(exempt, collapse = ", ")
    ))
  }
  return(invisible(NULL))
}
