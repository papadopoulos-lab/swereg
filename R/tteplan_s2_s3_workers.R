# --- s2_worker: Loop 2 IPCW-PP worker ----------------------------------------

#' Worker function for Loop 2: per-ETT IPCW-PP + save (internal)
#'
#' Loads an imputed enrollment file, runs `$s4_prepare_for_analysis()`, and
#' RETURNS the analysis-ready object. It writes nothing and knows no output
#' path: dispatched via `.batch_run_and_write(style = "return")`, batchit
#' serializes the returned `analysis` element to the declared output path and
#' commits it atomically.
#'
#' @param outcome Character, outcome variable name.
#' @param follow_up Integer, follow-up duration in weeks.
#' @param file_imp_path Path to the imputed enrollment .qs2 file.
#' @param n_threads Integer, number of data.table threads.
#' @param sep_by_tx Logical, estimate IPCW separately by treatment.
#' @param with_gam Logical, use GAM for IPCW estimation.
#' @param estimand Character, `"pp"` (default) or `"itt"`. ITT skips IPCW.
#' @return `list(analysis = <analysis-ready enrollment object>)`, matching the
#'   single declared output name `analysis`.
#' @noRd
.s2_worker <- function(
  outcome,
  follow_up,
  file_imp_path,
  n_threads,
  sep_by_tx,
  with_gam,
  estimand = "pp"
) {
  data.table::setDTthreads(n_threads)
  enrollment <- swereg::qs2_read(file_imp_path, nthreads = 1L)
  enrollment$s4_prepare_for_analysis(
    outcome = outcome,
    follow_up = follow_up,
    estimand = estimand,
    estimate_ipcw_pp_separately_by_treatment = sep_by_tx,
    estimate_ipcw_pp_with_gam = with_gam
  )
  # s3 reads this stamp to name the version whose methods it calls. An
  # imputed file saved before the field existed is a locked R6 object that
  # cannot take a new binding, so its analysis file carries no stamp.
  if (exists("swereg_version_s2", envir = enrollment, inherits = FALSE)) {
    enrollment$swereg_version_s2 <- as.character(utils::packageVersion(
      "swereg"
    ))
  }
  # Item 6h of the TARGET checklist states these two settings. s2 records
  # them on no plan field, so the analysis file is the only place that keeps
  # them. ITT fits no censoring model, so it records none. The guard is the
  # one above, for the same reason.
  if (
    identical(estimand, "pp") &&
      exists("ipcw_pp_options", envir = enrollment, inherits = FALSE)
  ) {
    enrollment$ipcw_pp_options <- list(
      estimate_ipcw_pp_with_gam = with_gam,
      estimate_ipcw_pp_separately_by_treatment = sep_by_tx
    )
  }
  return(list(analysis = enrollment))
}


# --- the provenance stamps of an s3 worker ------------------------------------

#' The record of one file that an s3 worker reads
#'
#' The worker takes the record before it reads the file. `file` is the base
#' name. The directory is a path on the host that ran the plan, and
#' `results.qs2` holds no such path. One plan keeps its files in one
#' directory, so the base name identifies the file.
#'
#' @param path Character(1), the path of an existing file.
#' @return A data.frame with one row: `file`, `size` in bytes and `mtime` in
#'   seconds since 1970-01-01 UTC. The last two are numbers.
#' @noRd
.s3_file_record <- function(path) {
  info <- file.info(path, extra_cols = FALSE)
  return(data.frame(
    file = basename(path),
    size = as.numeric(info$size),
    mtime = as.numeric(info$mtime)
  ))
}

#' Merge file records and keep each distinct observation once
#'
#' Two different observations of one file stay two rows. `$export_tables()`
#' stops on them.
#'
#' @param ... Data.frames of `.s3_file_record()`, or `NULL`.
#' @return A data.frame sorted by file, or `NULL` without a record.
#' @noRd
.s3_files_union <- function(...) {
  # `Filter()` keeps the names of its input, and `rbind()` would put them in
  # the row names.
  parts <- unname(Filter(Negate(is.null), list(...)))
  if (length(parts) == 0L) {
    return(NULL)
  }
  out <- unique(do.call(rbind, parts))
  out <- out[order(out$file, out$size, out$mtime, method = "radix"), ]
  row.names(out) <- NULL
  return(out)
}

#' Merge the package versions of several s3 workers
#'
#' @param ... Character vectors of versions named by package, or `NULL`.
#' @return A character vector named by package, sorted by package. A package
#'   that two workers loaded in two versions is there twice. `NULL` without
#'   an input.
#' @noRd
.s3_packages_union <- function(...) {
  v <- do.call(c, unname(Filter(Negate(is.null), list(...))))
  if (is.null(v)) {
    return(NULL)
  }
  v <- v[!duplicated(paste(names(v), v))]
  return(v[order(names(v), v, method = "radix")])
}

#' Add the file and package stamps of an earlier result to a new one
#'
#' @param new The result that takes the merged stamps.
#' @param prev The result whose stamps MUST stay, or `NULL`.
#' @return `new`, with `data_files` and `packages_s3` of both. A stamp that
#'   neither one holds stays absent.
#' @noRd
.s3_merge_stamps <- function(new, prev) {
  new[["data_files"]] <- .s3_files_union(
    prev[["data_files"]],
    new[["data_files"]]
  )
  new[["packages_s3"]] <- .s3_packages_union(
    prev[["packages_s3"]],
    new[["packages_s3"]]
  )
  return(new)
}


# --- s3_enrollment_worker: Loop 3a enrollment-level baseline worker -----------

#' Compute a single Table 1 panel from the baseline slice of a loaded
#' enrollment object. Bypasses the R6 method on the cached instance so it
#' works against pre-upgrade saved objects.
#' @noRd
.s3_enrollment_table1 <- function(
  enrollment,
  ipw_col = NULL,
  arm_labels = NULL,
  include_smd = TRUE,
  show_missing = TRUE
) {
  design <- enrollment$design
  if (!is.null(ipw_col) && !ipw_col %in% names(enrollment$data)) {
    return(NULL)
  }
  # The same entry-window read as `$table1()`. The two routes MUST agree.
  return(.tte_table1_core(
    data = enrollment$data,
    design = design,
    ipw_col = ipw_col,
    arm_labels = arm_labels,
    include_smd = include_smd,
    show_missing = show_missing
  ))
}

#' Worker function for Loop 3a: per-enrollment baseline analysis in a subprocess.
#'
#' Loads an analysis file and raw file, computes table1 variants, and returns
#' the results. Dispatched via the generic batch runner (.batch_run()) in a
#' fresh R session for memory isolation.
#'
#' @param analysis_path Path to an analysis .qs2 file for this enrollment.
#' @param raw_path Path to the raw .qs2 file for this enrollment.
#' @param enrollment_id Character, enrollment identifier.
#' @param n_threads Integer, number of data.table threads.
#' @param arm_labels Optional named character vector with `comparator` and
#'   `intervention` keys, passed through to `$table1()`.
#' @return A named list with enrollment-level results. `fill_summary` is the
#'   table `.s1e_worker()` stored on the enrollment object, or NULL.
#'   `adherence` is the table of `.tte_adherence_counts()` on the raw file. It
#'   is NULL when `raw_path` does not exist or when that function returns
#'   NULL. The list always holds the name `adherence`. `subgroup_counts` is
#'   the table of `.tte_subgroup_baseline_counts()` on the baseline rows of
#'   the raw file. The list holds that name only when the worker counted,
#'   that is, when `raw_path` exists and `subgroup_vars` is not empty. So
#'   `$recompute_baselines()`, which passes no `subgroup_vars`, keeps the
#'   stored counts. `data_files` holds one record of `.s3_file_record()` for
#'   each file the worker read. `packages_s3` holds the versions of the
#'   packages that were loaded when the worker finished.
#' @param subgroup_vars Character, the subgroup columns of the reported ETTs
#'   of the enrollment.
#' @noRd
.s3_enrollment_worker <- function(
  analysis_path,
  raw_path,
  enrollment_id,
  n_threads,
  arm_labels = NULL,
  subgroup_vars = character(0)
) {
  data.table::setDTthreads(n_threads)
  data_files <- .s3_file_record(analysis_path)
  enrollment <- swereg::qs2_read(analysis_path, nthreads = 1L)
  enrollment_s2_version <- enrollment$swereg_version_s2 %||% NA_character_

  # Supplemental variant: Missing row forced for every variable, SMD column
  # included. Percentages over total N.
  supp_args <- list(
    arm_labels = arm_labels,
    include_smd = TRUE,
    show_missing = "always"
  )
  # Main variant: no Missing rows, SMD column included (used by the headline
  # "Table 1" sheet and by the "table1" CSV exhibit). Percentages over the
  # non-missing denominator so levels still sum to 100.
  main_args <- list(
    arm_labels = arm_labels,
    include_smd = TRUE,
    show_missing = "none"
  )

  safe <- function(fn_args, label) {
    return(tryCatch(
      do.call(.s3_enrollment_table1, fn_args),
      error = function(e) {
        warning(
          "table1 ",
          label,
          " failed for ",
          enrollment_id,
          ": ",
          conditionMessage(e),
          call. = FALSE
        )
        return(NULL)
      }
    ))
  }

  table1_unweighted <- safe(
    c(list(enrollment = enrollment), supp_args),
    "unweighted"
  )
  table1_ipw_trunc <- safe(
    c(list(enrollment = enrollment, ipw_col = "ipw_trunc"), supp_args),
    "ipw_trunc"
  )
  table1_ipw <- safe(
    c(list(enrollment = enrollment, ipw_col = "ipw"), supp_args),
    "ipw"
  )
  table1_ipw_trunc_main <- safe(
    c(list(enrollment = enrollment, ipw_col = "ipw_trunc"), main_args),
    "ipw_trunc_main"
  )
  baseline_rows <- enrollment$data[
    get(enrollment$design$tstart_var) == 0
  ]
  n_baseline <- nrow(baseline_rows)
  # Per-arm analysis-set counts for the CONSORT "Analysis dataset" box.
  # Treatment is logical (intervention == TRUE), matching s2_ipw's
  # convention. If the split does not reconcile to the total (e.g. a
  # non-logical treatment var), fall back to NA so the box omits the split
  # rather than showing wrong arm counts.
  tv <- enrollment$design$treatment_var
  n_baseline_intervention <- sum(baseline_rows[[tv]] == TRUE, na.rm = TRUE)
  n_baseline_comparator <- sum(baseline_rows[[tv]] == FALSE, na.rm = TRUE)
  if ((n_baseline_intervention + n_baseline_comparator) != n_baseline) {
    n_baseline_intervention <- NA_integer_
    n_baseline_comparator <- NA_integer_
  }
  # The fill summary rides on the analysis object, because this worker never
  # sees the imputed panel. `.s1e_worker()` stores it, `.s2_worker()` mutates
  # that object in place, so every analysis file carries it. An object from an
  # s1 run before the fill existed reads NULL.
  fill_summary <- enrollment$fill_summary
  rm(enrollment, baseline_rows)
  gc()

  table1_raw <- NULL
  # The adherence table reads the raw file only, because that file holds no
  # outcome and no imputed value. Without the file the value is NULL, and the
  # name is still returned. See `.tte_adherence_counts()`.
  adherence <- NULL
  coverage <- NULL
  subgroup_counts <- NULL
  if (file.exists(raw_path)) {
    data_files <- .s3_files_union(data_files, .s3_file_record(raw_path))
    enrollment_raw <- swereg::qs2_read(raw_path, nthreads = 1L)
    adherence <- .tte_adherence_counts(enrollment_raw)
    # The enrolled person-trials of each subgroup level per arm. An error
    # stops the worker: the counts MUST NOT go missing without a message.
    if (length(subgroup_vars) > 0L) {
      raw_design <- enrollment_raw$design
      raw_data <- enrollment_raw$data
      subgroup_counts <- .tte_subgroup_baseline_counts(
        raw_data[raw_data[[raw_design$tstart_var]] == 0],
        subgroup_vars,
        raw_design$treatment_var
      )
      rm(raw_data)
    }
    coverage <- tryCatch(
      .tte_confounder_coverage(enrollment_raw),
      error = function(e) NULL
    )
    table1_raw <- tryCatch(
      do.call(
        .s3_enrollment_table1,
        c(list(enrollment = enrollment_raw), supp_args)
      ),
      error = function(e) {
        warning(
          "table1 raw failed for ",
          enrollment_id,
          ": ",
          conditionMessage(e),
          call. = FALSE
        )
        return(NULL)
      }
    )
    rm(enrollment_raw)
    gc()
  }

  out <- list(
    table1_raw = table1_raw,
    table1_unweighted = table1_unweighted,
    table1_ipw_trunc = table1_ipw_trunc,
    table1_ipw = table1_ipw,
    table1_ipw_trunc_main = table1_ipw_trunc_main,
    n_baseline = n_baseline,
    n_baseline_intervention = n_baseline_intervention,
    n_baseline_comparator = n_baseline_comparator,
    arm_labels = arm_labels,
    fill_summary = fill_summary,
    adherence = adherence,
    coverage = coverage,
    swereg_version_s2 = enrollment_s2_version,
    data_files = data_files,
    packages_s3 = .loaded_package_versions(),
    computed_at = Sys.time()
  )
  if (!is.null(subgroup_counts)) {
    out$subgroup_counts <- subgroup_counts
  }
  return(out)
}


# --- s3_ett_worker: Loop 3b per-ETT / per-analysis worker --------------------

#' Bootstrap replicates for every risk difference s3 computes.
#'
#' A fixed property of the stage, not an argument of a figure. A figure that
#' could lower it could lower the precision of a published interval. A figure
#' that could raise it could disagree with the results sheet beside it.
#' @noRd
.S3_RD_N_BOOT <- 500L

#' Random seed for every risk difference s3 computes.
#'
#' Fixed for the same reason as `.S3_RD_N_BOOT`, and recorded on every stored
#' result so a reader can reproduce the interval from the plan alone.
#' @noRd
.S3_RD_SEED <- 1L

#' Confidence level used when the study specification names none.
#'
#' The DEFAULT, not a constant. Unlike `.S3_RD_N_BOOT` and `.S3_RD_SEED`, the
#' confidence level is a scientific choice, so the study owns it. See
#' `.s3_conf_level()`.
#' @noRd
.S3_RD_CONF_LEVEL_DEFAULT <- 0.95

#' Read the study's confidence level for the risk-difference and ratio intervals.
#' Read the study's confidence level for the risk-difference interval.
#'
#' The level is a STUDY property, read from
#' `spec$study$implementation$conf_level`. A study that wants 90 percent
#' intervals writes 90 percent once, in the specification, and every stored
#' result and every printed header then carries it.
#'
#' It is not a per-exhibit property. s3 computes the interval long before any
#' figure exists, so one study has one level. A figure that could restate the
#' level would print a label the numbers do not have.
#'
#' It is not a constant either. Fixing it at 0.95 would take a real capability
#' away from a study, and would take it away quietly.
#'
#' @param spec A parsed study specification, or `NULL`.
#' @return Numeric(1) strictly between 0 and 1. Returns
#'   `.S3_RD_CONF_LEVEL_DEFAULT` when the specification names no level.
#' @noRd
.s3_conf_level <- function(spec) {
  v <- spec$study$implementation$conf_level
  if (is.null(v)) {
    return(.S3_RD_CONF_LEVEL_DEFAULT)
  }
  v <- suppressWarnings(as.numeric(v))
  if (length(v) != 1L || is.na(v) || v <= 0 || v >= 1) {
    stop(
      "study$implementation$conf_level must be a single number strictly ",
      "between 0 and 1. It sets the risk-difference interval, the ratio ",
      "intervals and the header that states the level.",
      call. = FALSE
    )
  }
  return(v)
}


#' Split one risk-difference curve into the two results s3 stores.
#'
#' The row and the curve answer different questions, so they get different
#' slots. One shape cannot serve both. A results sheet reads the FIRST row of
#' whatever it is handed. Storing the 39-row curve where a one-row summary
#' belongs would report the first stop time under the header for the
#' last one.
#'
#' The row is the end of follow-up. `.forest_rd_row()` takes the last stop
#' time, and this function adds the three fields that make the row
#' self-describing: `interval_status`, `n_boot` and `seed`. A reader of
#' `plan$results_ett` can then see why a bound is missing, and what produced the
#' bound that is there, without opening the curve.
#'
#' The curve is every stop time. It holds the risks of the outcome and of death in
#' each arm, the risk difference and the risk ratio.
#'
#' It also carries `n_persons_at_risk_comparator` and
#' `n_persons_at_risk_intervention`, the head count of distinct people in each
#' arm at each stop time. That count is what a numbers-at-risk row reports.
#' It was the last quantity a RENDERER had to open an analysis file for.
#'
#' The replicate matrices are DROPPED. `.tte_rd_curve()` attaches three
#' `n_boot` by `n_interval` matrices: `rd_boot`, `rr_boot` and `rd_death_boot`.
#' On a 39-row curve at 500 replicates one matrix is 156,216 bytes. Kept, the
#' three would add 1,012 MB to a 540-ETT plan across the four risk differences
#' of each ETT. The stored percentiles already summarise them.
#'
#' @param slot Character(1), the row slot name (`"rd_pp_trunc"`, `"rd_pp"`,
#'   `"rd_itt"` or `"rd_itt_untrunc"`). The curve slot is the same name with
#'   `rd_curve_` in place of `rd_`.
#' @param curve The `$risk_difference()` return value, or the skip envelope
#'   `safe_call()` produces when it failed.
#' @param ett_id Character(1), the ETT the curve belongs to.
#' @param time_var Character(1), the time column name (`design$tstop_var`).
#' @return A named list of two elements, one per slot.
#' @noRd
.s3_rd_result <- function(slot, curve, ett_id, time_var) {
  curve_slot <- sub("^rd_", "rd_curve_", slot)
  usable <- data.table::is.data.table(curve) && nrow(curve) > 0L
  if (!usable) {
    # `curve` is the skip envelope here. It goes into BOTH slots. A slot left
    # absent reads as "this ETT was never asked", and that is the confusion
    # this whole phase exists to remove.
    return(stats::setNames(list(curve, curve), c(slot, curve_slot)))
  }
  i <- which.max(curve[[time_var]])
  row <- .forest_rd_row(ett_id, curve, time_var)
  data.table::set(
    row,
    j = "interval_status",
    value = as.character(curve$interval_status[i])
  )
  data.table::set(row, j = "n_boot", value = .S3_RD_N_BOOT)
  data.table::set(row, j = "seed", value = .S3_RD_SEED)
  for (replicates in c("rd_boot", "rr_boot", "rd_death_boot")) {
    data.table::setattr(curve, replicates, NULL)
  }
  data.table::setattr(curve, "seed", .S3_RD_SEED)
  return(stats::setNames(list(row, curve), c(slot, curve_slot)))
}


#' Worker function for Loop 3b: runs ONE analysis on ONE ETT file.
#'
#' Loads an analysis file and calls a single method (rates or irr).
#' Dispatched via the generic batch runner (.batch_run()); each heavy call
#' gets its own subprocess so the OS reclaims all memory.
#'
#' @param analysis_path Path to the analysis .qs2 file.
#' @param method Character: "summary_and_rates", "rates", "irr",
#'   "risk_difference", "horizon", "irr_by_subgroup", "rd_by_subgroup", or
#'   "effect_modification_test".
#' @param weight_col Character, weight column name ("" for unweighted).
#' @param ett_id Character, ETT identifier (for logging).
#' @param n_threads Integer, number of data.table threads.
#' @param subgroup_var Optional column name for the stratified methods
#'   (`irr_by_subgroup`, `rd_by_subgroup`, `effect_modification_test`); `NULL`
#'   otherwise. The
#'   `horizon` method reads it as a character vector: every subgroup variable
#'   of the ETT, or `NULL`.
#' @param conf_level Numeric, the interval level the study specification
#'   names. `.s3_conf_level()` resolves it in the parent, and every item
#'   carries it because batchit demands every formal on every item. The
#'   `irr`, `risk_difference`, `irr_by_subgroup`, `rd_by_subgroup` and
#'   `effect_modification_test` methods read it.
#' @param horizon_rule The minimum-events rule of the spec, a list holding
#'   `min_expected_events` and `exempt`, or `NULL`. `exempt` is the
#'   exemption of the ETT's enrollment, from `.tte_s3_resolve_ett()`. The
#'   `risk_difference` method reads it, with `follow_up`, and returns the
#'   horizon record of its estimand as `horizon_pp` or `horizon_itt`. It does
#'   so only on a weight of `.HORIZON_WEIGHTS`. On `analysis_weight_pp` and
#'   `ipw` it computes no record and returns none. The
#'   `horizon` method returns that record alone, and stops without a rule.
#'   s3 calls it for a feasibility-horizon ETT. The parent passes both on
#'   every item. A direct `risk_difference` call without them returns no
#'   record. On a weight of `.HORIZON_WEIGHTS`, the `irr_by_subgroup` method
#'   also returns the per-level records of `.tte_horizon_subgroup_records()`
#'   as `hsub_<subgroup_var>_<estimand>`. The `horizon` method returns them
#'   for each variable of `subgroup_var`.
#' @param follow_up Numeric(1), the follow-up of the ETT in weeks, or `NULL`.
#' @return A named list: the result slots of the method, `swereg_version_s2`,
#'   `data_files` and `packages_s3`. `data_files` is the record of the
#'   analysis file, from `.s3_file_record()`. `packages_s3` holds the versions
#'   of the packages that were loaded when the worker finished. A
#'   per-protocol file MAY add `ipcw_pp_options` and
#'   `n_trials_deviated_time_zero`.
#' @noRd
.s3_ett_worker <- function(
  analysis_path,
  method,
  weight_col,
  ett_id,
  n_threads,
  subgroup_var = NULL,
  conf_level = .S3_RD_CONF_LEVEL_DEFAULT,
  horizon_rule = NULL,
  follow_up = NULL
) {
  data.table::setDTthreads(n_threads)
  data_files <- .s3_file_record(analysis_path)
  enrollment <- swereg::qs2_read(analysis_path, nthreads = 1L)
  res <- .s3_ett_dispatch(
    enrollment,
    method,
    weight_col,
    ett_id,
    subgroup_var,
    conf_level,
    horizon_rule,
    follow_up
  )
  # The parent merges every key into `results_ett[[eid]]`, so the stamp
  # reaches the stored result beside the slot it came with.
  res$swereg_version_s2 <- enrollment$swereg_version_s2 %||% NA_character_
  # The censoring-model settings, read off a per-protocol analysis file. An
  # ITT file and a file from before 27.2.0 hold none. Assigning NULL adds no
  # key, so neither can overwrite the value a per-protocol item stored.
  res$ipcw_pp_options <- enrollment$ipcw_pp_options
  # The person-trials that a deviation at time zero removed, per arm. The
  # helper returns NULL for an ITT file, so the key stays as a per-protocol
  # item stored it.
  res$n_trials_deviated_time_zero <- .s3_time_zero_deviation_counts(
    enrollment
  )
  # `pkg::` loads a package at the call, so the versions are taken last.
  res$data_files <- data_files
  res$packages_s3 <- .loaded_package_versions()
  return(res)
}

#' Count the person-trials that a deviation at time zero removed, per arm.
#'
#' `s5_prepare_outcome()` writes `$time_zero_deviation` for the per-protocol
#' estimand only. A person-trial with `deviation_time_zero == 1` keeps no row
#' in the per-protocol analysis file.
#'
#' The intervention arm is `TRUE` and the comparator arm is `FALSE`. That is
#' the convention `$rates()` writes.
#'
#' @param enrollment The loaded analysis enrollment.
#' @return `NULL` when the enrollment holds no record. That is an ITT file, or
#'   a file from before the record existed. Otherwise a list of two numbers,
#'   `intervention` and `comparator`.
#' @noRd
.s3_time_zero_deviation_counts <- function(enrollment) {
  tz <- enrollment$time_zero_deviation
  if (!data.table::is.data.table(tz)) {
    return(NULL)
  }
  arm <- tz[[enrollment$design$treatment_var]]
  deviated <- tz[["deviation_time_zero"]]
  return(list(
    intervention = sum(deviated[arm %in% TRUE]),
    comparator = sum(deviated[arm %in% FALSE])
  ))
}

#' Run one s3 analysis call on a loaded analysis enrollment.
#'
#' The body of `.s3_ett_worker()` after the read. The arguments are those of
#' `.s3_ett_worker()`, with `enrollment` the loaded analysis object.
#' @return A named list of result slots.
#' @noRd
.s3_ett_dispatch <- function(
  enrollment,
  method,
  weight_col,
  ett_id,
  subgroup_var,
  conf_level,
  horizon_rule = NULL,
  follow_up = NULL
) {
  # The estimand of `weight_col` and the suffix of its slots. This table names
  # both intention-to-treat weights, so neither falls into the per-protocol
  # rule. That rule gives `analysis_weight_pp_trunc` the suffix `pp_trunc`
  # and `analysis_weight_pp` the suffix `pp`.
  itt_slot_suffix <- c(ipw_trunc = "itt", ipw = "itt_untrunc")
  is_itt <- weight_col %in% names(itt_slot_suffix)
  estimand <- if (is_itt) "itt" else "pp"
  slot_suffix <- if (is_itt) {
    itt_slot_suffix[[weight_col]]
  } else {
    sub("^analysis_weight_", "", weight_col)
  }

  # Always return a named list so the caller can merge with:
  #   for (k in names(res)) self$results_ett[[eid]][[k]] <- res[[k]]
  if (method == "summary_and_rates") {
    return(list(
      summary = enrollment$summary(),
      rates_pp_trunc = .s3_safe_call(
        \() enrollment$rates(weight_col = "analysis_weight_pp_trunc"),
        "rates_pp_trunc",
        ett_id
      ),
      rates_pp = .s3_safe_call(
        \() enrollment$rates(weight_col = "analysis_weight_pp"),
        "rates_pp",
        ett_id
      )
    ))
  } else if (method == "irr") {
    # ITT weights on ipw_trunc -> irr_itt, and on ipw -> irr_itt_untrunc.
    # PP weights on analysis_weight_pp[_trunc] -> irr_pp[_trunc].
    slot <- paste0("irr_", slot_suffix)
    # The estimability decision is stored beside the ratio, exactly as
    # `nnt_direction` is stored beside the risk difference. A reader of
    # `plan$results_ett` reads the decision and applies no rule of its own.
    #
    # The WHOLE row goes in, so `.tte_irr_estimable()` reads the per-arm
    # counts `events_intervention` and `events_comparator` that `$irr()` put
    # there. The ratio alone cannot separate an empty arm from a real effect.
    return(setNames(
      list(.s3_mark_irr_estimable(
        .s3_safe_call(
          \() enrollment$irr(weight_col = weight_col, conf_level = conf_level),
          slot,
          ett_id
        )
      )),
      slot
    ))
  } else if (method == "rates") {
    # ITT rates on ipw_trunc -> rates_itt, for the ITT forest plot, and on
    # ipw -> rates_itt_untrunc.
    slot <- paste0("rates_", slot_suffix)
    return(setNames(
      list(.s3_safe_call(
        \() enrollment$rates(weight_col = weight_col),
        slot,
        ett_id
      )),
      slot
    ))
  } else if (method == "risk_difference") {
    return(.s3_dispatch_risk_difference(
      enrollment,
      weight_col,
      ett_id,
      conf_level,
      horizon_rule,
      follow_up,
      estimand,
      slot_suffix
    ))
  } else if (method == "horizon") {
    return(.s3_dispatch_horizon_only(
      enrollment,
      weight_col,
      ett_id,
      subgroup_var,
      horizon_rule,
      follow_up,
      estimand
    ))
  } else if (method == "irr_by_subgroup") {
    return(.s3_dispatch_irr_by_subgroup(
      enrollment,
      weight_col,
      ett_id,
      subgroup_var,
      conf_level,
      horizon_rule,
      follow_up,
      estimand
    ))
  } else if (method == "rd_by_subgroup") {
    return(.s3_dispatch_rd_by_subgroup(
      enrollment,
      weight_col,
      ett_id,
      subgroup_var,
      conf_level,
      estimand
    ))
  } else if (method == "effect_modification_test") {
    # Interaction Wald test; slot e.g. emtest_rd_sex_pp / _itt.
    slot <- paste0("emtest_", subgroup_var, "_", estimand)
    return(setNames(
      list(.s3_safe_call(
        \() {
          return(enrollment$effect_modification_test(
            weight_col,
            subgroup_var,
            conf_level
          ))
        },
        slot,
        ett_id
      )),
      slot
    ))
  } else {
    stop("Unknown method: ", method, call. = FALSE)
  }
}

#' Run one s3 estimate, and turn an error into a skip envelope.
#'
#' @param expr_fn A function of no arguments that computes the estimate.
#' @param label Character(1), the slot name, for the warning.
#' @param ett_id Character(1), the ETT id, for the warning.
#' @return The value of `expr_fn()`. On an error, a warning and the list
#'   `list(skipped = TRUE, reason = <message>)`.
#' @noRd
.s3_safe_call <- function(expr_fn, label, ett_id) {
  return(tryCatch(
    expr_fn(),
    error = function(e) {
      warning(
        label,
        " failed for ",
        ett_id,
        ": ",
        conditionMessage(e),
        call. = FALSE
      )
      return(list(skipped = TRUE, reason = conditionMessage(e)))
    }
  ))
}

#' The horizon record of the estimand of one s3 item.
#'
#' The `risk_difference` and `horizon` methods both compute it here, so a
#' feasibility-horizon ETT and every other ETT get the record from the same
#' call.
#'
#' @param enrollment,weight_col,horizon_rule,follow_up The arguments of
#'   `.s3_ett_dispatch()`.
#' @return The record of `.tte_horizon_record()`.
#' @noRd
.s3_dispatch_horizon_record <- function(
  enrollment,
  weight_col,
  follow_up,
  horizon_rule
) {
  design <- enrollment$design
  return(.tte_horizon_record(
    enrollment$data,
    weight_col,
    follow_up,
    horizon_rule,
    design$treatment_var,
    design$tstart_var,
    design$tstop_var
  ))
}

#' The per-level horizon records of one subgroup variable, as one named slot.
#'
#' @param enrollment,weight_col,horizon_rule,follow_up The arguments of
#'   `.s3_ett_dispatch()`.
#' @param sv Character(1), the subgroup variable.
#' @param estimand Character(1), `"itt"` or `"pp"`.
#' @return A named list of one element.
#' @noRd
.s3_dispatch_subgroup_records <- function(
  enrollment,
  sv,
  weight_col,
  follow_up,
  horizon_rule,
  estimand
) {
  design <- enrollment$design
  return(setNames(
    list(.tte_horizon_subgroup_records(
      enrollment$data,
      sv,
      weight_col,
      follow_up,
      horizon_rule,
      design$treatment_var,
      design$tstart_var,
      design$tstop_var
    )),
    .tte_horizon_subgroup_slot(sv, estimand)
  ))
}

#' The `risk_difference` method of `.s3_ett_dispatch()`.
#'
#' @param enrollment,weight_col,ett_id,conf_level,horizon_rule,follow_up The
#'   arguments of `.s3_ett_dispatch()`.
#' @param estimand Character(1), `"itt"` or `"pp"`.
#' @param slot_suffix Character(1), the suffix of the slots of the weight.
#' @return A named list of result slots.
#' @noRd
.s3_dispatch_risk_difference <- function(
  enrollment,
  weight_col,
  ett_id,
  conf_level,
  horizon_rule,
  follow_up,
  estimand,
  slot_suffix
) {
  # The absolute scale. ITT weights on ipw_trunc -> rd_itt, and on ipw ->
  # rd_itt_untrunc. PP weights on analysis_weight_pp_trunc -> rd_pp_trunc,
  # and on analysis_weight_pp -> rd_pp. Nothing gates this branch: the item
  # builder emits it for every ETT, and the export path only formats what it
  # stores.
  slot <- paste0("rd_", slot_suffix)
  # The minimum-events rule, OUTSIDE `.s3_safe_call()`. An error here stops
  # the item, and the item error stops `$s3_analyze()`. A skip envelope in its
  # place would let the parent report estimates no rule has judged.
  #
  # Only a weight of `.HORIZON_WEIGHTS` decides the rule. The items on
  # analysis_weight_pp and ipw compute no record and return none. Their
  # record would otherwise replace the record of the truncated weight
  # whenever the parent merged it later.
  horizon <- NULL
  if (!is.null(horizon_rule) && weight_col %in% .HORIZON_WEIGHTS) {
    horizon <- .s3_dispatch_horizon_record(
      enrollment,
      weight_col,
      follow_up,
      horizon_rule
    )
  }
  curve <- .s3_safe_call(
    \() {
      # Re-wrapped under the CURRENT class. A serialized R6 object keeps
      # the method bindings it was saved with. So an analysis file from an
      # earlier release carries no $risk_difference() at all. `own_data`
      # skips the defensive copy, which here is the whole panel.
      enr <- TTEEnrollment$new(
        enrollment$data,
        enrollment$design,
        data_level = "trial",
        own_data = TRUE
      )
      return(enr$risk_difference(
        weight_col = weight_col,
        n_boot = .S3_RD_N_BOOT,
        seed = .S3_RD_SEED,
        conf_level = conf_level
      ))
    },
    slot,
    ett_id
  )
  out <- .s3_rd_result(slot, curve, ett_id, enrollment$design$tstop_var)
  if (!is.null(horizon)) {
    out[[paste0("horizon_", estimand)]] <- horizon
  }
  return(out)
}

#' The `horizon` method of `.s3_ett_dispatch()`.
#'
#' A feasibility-horizon ETT: the horizon record of one estimand and no
#' estimate. ITT weights give `horizon_itt` and PP weights give `horizon_pp`.
#'
#' @param enrollment,weight_col,ett_id,subgroup_var,horizon_rule,follow_up The
#'   arguments of `.s3_ett_dispatch()`.
#' @param estimand Character(1), `"itt"` or `"pp"`.
#' @return A named list of result slots.
#' @noRd
.s3_dispatch_horizon_only <- function(
  enrollment,
  weight_col,
  ett_id,
  subgroup_var,
  horizon_rule,
  follow_up,
  estimand
) {
  # Outside `.s3_safe_call()`, for the reason that
  # `.s3_dispatch_risk_difference()` gives.
  if (is.null(horizon_rule)) {
    stop(
      "The horizon method of ",
      ett_id,
      " needs the minimum-events rule, and the item carries none.",
      call. = FALSE
    )
  }
  # The per-level records of every subgroup variable in `subgroup_var`. A
  # part-year ETT takes the per-level decisions of this ETT.
  out <- setNames(
    list(.s3_dispatch_horizon_record(
      enrollment,
      weight_col,
      follow_up,
      horizon_rule
    )),
    paste0("horizon_", estimand)
  )
  for (sv in subgroup_var) {
    out <- c(
      out,
      .s3_dispatch_subgroup_records(
        enrollment,
        sv,
        weight_col,
        follow_up,
        horizon_rule,
        estimand
      )
    )
  }
  return(out)
}

#' The `irr_by_subgroup` method of `.s3_ett_dispatch()`.
#'
#' Stratified IRRs within `subgroup_var`, in a slot such as
#' `subgroup_rd_sex_pp`. s3 calls it on the truncated weight of each estimand
#' only.
#'
#' @param enrollment,weight_col,ett_id,subgroup_var,conf_level The arguments of
#'   `.s3_ett_dispatch()`.
#' @param horizon_rule,follow_up The arguments of `.s3_ett_dispatch()`.
#' @param estimand Character(1), `"itt"` or `"pp"`.
#' @return A named list of result slots.
#' @noRd
.s3_dispatch_irr_by_subgroup <- function(
  enrollment,
  weight_col,
  ett_id,
  subgroup_var,
  conf_level,
  horizon_rule,
  follow_up,
  estimand
) {
  slot <- paste0("subgroup_", subgroup_var, "_", estimand)
  out <- setNames(
    list(.s3_safe_call(
      \() enrollment$irr_by_subgroup(weight_col, subgroup_var, conf_level),
      slot,
      ett_id
    )),
    slot
  )
  # The per-level records of the rule, OUTSIDE `.s3_safe_call()`, for the
  # reason that `.s3_dispatch_risk_difference()` gives. The parent withholds
  # each level that fails, in `.s3_apply_horizon_rule()`.
  if (!is.null(horizon_rule) && weight_col %in% .HORIZON_WEIGHTS) {
    out <- c(
      out,
      .s3_dispatch_subgroup_records(
        enrollment,
        subgroup_var,
        weight_col,
        follow_up,
        horizon_rule,
        estimand
      )
    )
  }
  return(out)
}

#' The `rd_by_subgroup` method of `.s3_ett_dispatch()`.
#'
#' Risk differences within `subgroup_var`, in the slot of `.tte_rd_sg_slot()`.
#' The replicates and the seed are those of the `risk_difference` method. The
#' item computes no record of the minimum-events rule. The `irr_by_subgroup` item
#' of the same variable and estimand returns the per-level records, and the parent
#' applies them to both.
#'
#' @param enrollment,weight_col,ett_id,subgroup_var,conf_level The arguments of
#'   `.s3_ett_dispatch()`.
#' @param estimand Character(1), `"itt"` or `"pp"`.
#' @return A named list of one result slot, without the replicate matrices.
#' @noRd
.s3_dispatch_rd_by_subgroup <- function(
  enrollment,
  weight_col,
  ett_id,
  subgroup_var,
  conf_level,
  estimand
) {
  slot <- .tte_rd_sg_slot(subgroup_var, estimand)
  out <- .s3_safe_call(
    \() {
      # Re-wrapped under the current class, for the reason that
      # `.s3_dispatch_risk_difference()` gives.
      enr <- TTEEnrollment$new(
        enrollment$data,
        enrollment$design,
        data_level = "trial",
        own_data = TRUE
      )
      return(enr$rd_by_subgroup(
        weight_col = weight_col,
        subgroup_var = subgroup_var,
        n_boot = .S3_RD_N_BOOT,
        seed = .S3_RD_SEED,
        conf_level = conf_level
      ))
    },
    slot,
    ett_id
  )
  if (data.table::is.data.table(out)) {
    for (replicates in .RD_SG_BOOT_ATTRS) {
      data.table::setattr(out, replicates, NULL)
    }
    data.table::setattr(out, "seed", .S3_RD_SEED)
  }
  return(setNames(list(out), slot))
}
