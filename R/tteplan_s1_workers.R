# --- s1d: Panel build worker ----------------------------------------------

#' Per-(enrollment, skeleton) panel build worker for sub-step s1d.
#'
#' Reads the s1a cache, restricts to enrolled persons (from s1c), derives
#' confounders, and expands to the trial-week panel via `TTEEnrollment$new()`.
#' Dispatched via .batch_run_and_write(style = "return") in a fresh R session:
#' the worker RETURNS the panel and writes nothing itself, and batchit commits
#' the returned `panel` element to the declared output path atomically.
#'
#' The production path passes `require_cache = TRUE`, so a missing s1a cache
#' stops here. The recompute fallback produces a different column set and
#' runs roughly 10x slower. It would also hide a parent/worker path drift:
#' no error, no warning, changed production output. A standalone partial s1d
#' run, or an external `swereg:::.s1d_worker()` caller that has not run s1a
#' first, therefore stops. To recompute instead, call `.s1d_worker_impl()`
#' directly with `require_cache = FALSE` (the default).
#'
#' @param enrollment_spec Enrollment spec list.
#' @param file_path Path to a skeleton `.qs2` file. Read only on the
#'   `require_cache = FALSE` recompute fallback, which this worker never
#'   takes; kept so `.s1d_worker_impl()` has it for dev callers.
#' @param spec Parsed study spec.
#' @param work_dir Per-project s1 work directory (`.s1_work_dir()`). An INPUT
#'   here, not an output-path source: the worker reads the s1a cache and the
#'   s1c enrolled-ids file from it.
#' @return `list(panel = <TTEEnrollment>)`. Writes nothing.
#' @noRd
.s1d_worker <- function(
  enrollment_spec,
  file_path,
  spec,
  work_dir,
  drop_ids = NULL
) {
  eid <- enrollment_spec$enrollment_id
  skel_basename <- basename(file_path)
  cache_path <- .s1a_cache_path(work_dir, eid, skel_basename)
  enrolled_ids_path <- .s1c_enrolled_ids_path(work_dir, eid)

  enrolled_ids <- qs2_read(enrolled_ids_path, nthreads = 1L)
  enrollment <- .s1d_worker_impl(
    enrollment_spec,
    file_path,
    spec,
    enrolled_ids,
    cache_path,
    require_cache = TRUE,
    drop_ids = drop_ids,
    keep_person_weeks = !is.null(.tte_ccw_arms(spec, eid))
  )
  if (is.list(enrollment)) {
    return(enrollment)
  }
  return(list(panel = enrollment))
}

# Core panel-build logic, kept separate from .s1d_worker() so dev/verify
# scripts and tests can drive it directly with in-memory enrolled_ids
# instead of having to materialise a work_dir.
#
# `require_cache` is the guard against a SILENT production-output change. s1a
# declares its cache path in the parent and writes it by name in the worker;
# .s1d_worker() recomputes that same path here to read it back. If those two
# ever drift by one character the old code just took the `else` branch --
# ~10x slower, a different column set, no error and no warning. With
# require_cache = TRUE the branch decision is made ONCE (`use_cache` below,
# so there is no TOCTOU gap between the check and the read) and a missing
# cache stops the item.
#
# It stays FALSE by default: dev/verify scripts and direct callers that never
# ran s1a legitimately want the recompute.
#
# `keep_person_weeks = TRUE` returns a list of `panel` and `person_weeks`.
# Clone-censor-weight needs the weeks that enroll() drops.
#' @noRd
.s1d_worker_impl <- function(
  enrollment_spec,
  file_path,
  spec,
  enrolled_ids,
  cache_path = NULL,
  require_cache = FALSE,
  drop_ids = NULL,
  keep_person_weeks = FALSE
) {
  id <- isoyearweek <- NULL
  # Subset to enrolled persons before expensive confounder computation
  pid <- enrollment_spec$design$person_id_var
  # `i` reads a column of the skeleton before a local object, so this has a
  # reserved name.
  .tte_ids <- unique(enrolled_ids[[pid]])

  # Decide ONCE. Reusing `use_cache` for the branch below is what closes the
  # TOCTOU gap a bare `stop()` in the wrapper would leave open.
  use_cache <- !is.null(cache_path) && file.exists(cache_path)
  if (isTRUE(require_cache) && !use_cache) {
    stop(
      ".s1d_worker_impl(): the s1a skeleton cache is required but absent: ",
      if (is.null(cache_path)) "<NULL>" else cache_path,
      "\nThis means s1a never committed the cache this (enrollment, skeleton) ",
      "pair needs, or the path s1d derives no longer matches the one s1a ",
      "declared. Recomputing instead would succeed silently with a DIFFERENT ",
      "column set at ~10x the cost, so it is refused on the production path.",
      call. = FALSE
    )
  }

  if (use_cache) {
    # Reuse cached skeleton from s1a (already has exclusions + treatment applied)
    data.table::setDTthreads(enrollment_spec$n_threads)
    # qs2_read() has already restored the data.table over-allocation that
    # qs2 does not keep. See the "data.table over-allocation" section of
    # `?qs2_read`.
    skeleton <- qs2_read(cache_path, nthreads = 1L)
    data.table::setkey(skeleton, id, isoyearweek)
    # Binary-search join on the existing (id, isoyearweek) key beats
    # `%in%` for selecting enrolled persons from a 17 M-row panel; same
    # fix as in `private$enroll`. Saves ~2 s + a hash allocation per
    # stage-1b worker call.
    skeleton <- skeleton[
      .(.tte_ids),
      on = pid,
      nomatch = NULL
    ]
    # Mark that we've already filtered to enrolled persons so
    # private$enroll() in Phase B doesn't redo the same filter (which
    # otherwise allocates another 2.85 GB copy of the panel as an
    # identity transformation).
    data.table::setattr(skeleton, ".tte_filtered_to_enrolled", TRUE)
    skeleton <- tteplan_apply_derived_confounders(skeleton, spec)
  } else {
    # The cache above already holds one copy per person. This branch reads
    # the whole skeleton again, so it drops the other copies itself.
    skeleton <- .s1_prepare_skeleton(
      enrollment_spec,
      file_path,
      spec,
      derive_confounders = FALSE,
      drop_ids = drop_ids
    )
    skeleton <- skeleton[
      .(.tte_ids),
      on = pid,
      nomatch = NULL
    ]
    data.table::setattr(skeleton, ".tte_filtered_to_enrolled", TRUE)
    skeleton <- tteplan_apply_derived_confounders(skeleton, spec)
  }
  person_weeks <- if (keep_person_weeks) {
    .s1d_ccw_person_weeks(skeleton, enrollment_spec$design, enrolled_ids)
  }
  # This panel is a part of the enrollment. s1e gives the message about the
  # splits for the whole enrollment.
  enrollment <- withCallingHandlers(
    TTEEnrollment$new(
      data = skeleton,
      design = enrollment_spec$design,
      enrolled_ids = enrolled_ids,
      seed = enrollment_spec$seed,
      extra_cols = "isoyearweek",
      own_data = TRUE
    ),
    swereg_split_message = function(m) {
      invokeRestart("muffleMessage")
    }
  )
  rm(skeleton)

  # Prefix enrollment_person_trial_id with enrollment_id
  id_var <- enrollment$design$id_var
  if (nrow(enrollment$data) > 0L && id_var %in% names(enrollment$data)) {
    with_enrollment_id <- function(id) {
      return(stringi::stri_c(enrollment_spec$enrollment_id, ".", id))
    }
    data.table::set(
      enrollment$data,
      j = id_var,
      value = with_enrollment_id(enrollment$data[[id_var]])
    )
    before_zero <- enrollment$confounders_before_time_zero
    if (!is.null(before_zero)) {
      data.table::set(
        before_zero,
        j = id_var,
        value = with_enrollment_id(before_zero[[id_var]])
      )
    }
  }
  if (keep_person_weeks) {
    return(list(panel = enrollment, person_weeks = person_weeks))
  }
  return(enrollment)
}


# --- s1c: Draw worker (single subprocess per enrollment) -------------------

#' Draw sub-step: pool per-skeleton scout outputs for one enrollment, then
#' draw comparators at the comparator-to-intervention ratio.
#'
#' Reads the 2,194-ish `s1a_pre_*` chunks for this enrollment, rbindlists
#' tuples + attrition, samples comparators per `enrollment_period_id`, and
#' RETURNS the two
#' declared outputs:
#'   - `enrolled_ids` (post-draw enrolled IDs for s1d)
#'   - `counts`       (`matching` + `attrition` sidecar the master reads back)
#'
#' Runs in a fresh R session via .batch_run_and_write() with `n_workers = 1L`
#' and `style = "return"`: batchit commits both objects to their declared
#' paths. The worker itself writes nothing, and the master never holds the
#' rbinded tuples in RAM.
#'
#' @param enrollment_spec Enrollment spec list (includes seed, comparator_to_intervention_ratio,
#'   design$person_id_var, enrollment_id).
#' @param spec Parsed study spec. The worker reads `spec$rare_condition_rule` to
#'   remove the candidate columns from the tuples before the draw.
#' @param work_dir Per-project s1 work directory.
#' @param skel_basenames Character vector of skeleton basenames (used to
#'   construct `s1a_pre_*` paths).
#' @param sparse_exclusions The excluded conditions of the plan's frozen
#'   rare_condition_rule decision, from `.tte_sparse_exclusions()`, or `NULL`.
#'   The worker drops the person-trials that hold one, in the order of the spec,
#'   before the draw. It appends one attrition step per condition. Every
#'   enrollment gets the same table.
#' @return `list(enrolled_ids = , counts = )`, matching the declared output
#'   names at the call site.
#' @noRd
.s1c_worker <- function(
  enrollment_spec,
  spec,
  work_dir,
  skel_basenames,
  sparse_exclusions = NULL
) {
  intervention <- enrollment_period_id <- criterion <- n_persons <-
    n_person_trials <-
      n_intervention <- n_comparator <- NULL

  eid <- enrollment_spec$enrollment_id
  data.table::setDTthreads(enrollment_spec$n_threads)

  pre_paths <- vapply(
    skel_basenames,
    function(bn) {
      return(.s1a_pre_path(work_dir, eid, bn))
    },
    character(1)
  )
  missing_pre <- !file.exists(pre_paths)
  if (any(missing_pre)) {
    stop(
      sprintf(
        "s1c: %d/%d pre files missing for enrollment '%s'. First missing: %s",
        sum(missing_pre),
        length(pre_paths),
        eid,
        pre_paths[which(missing_pre)[1L]]
      ),
      call. = FALSE
    )
  }

  tuples_chunks <- vector("list", length(pre_paths))
  attr_chunks <- vector("list", length(pre_paths))
  for (j in seq_along(pre_paths)) {
    pre <- qs2_read(pre_paths[j], nthreads = 1L)
    tuples_chunks[[j]] <- pre$tuples
    attr_chunks[[j]] <- pre$attrition
    rm(pre)
  }
  all_tuples <- data.table::rbindlist(tuples_chunks, use.names = TRUE)
  all_attrition <- data.table::rbindlist(attr_chunks, use.names = TRUE)
  rm(tuples_chunks, attr_chunks)

  # Step 2 of the cohort flow: the rare_condition_rule exclusions, before the
  # draw. The candidate columns then leave the tuples, so `enrolled_ids` keeps
  # the column set it has without a rare_condition_rule.
  sparse_attrition <- NULL
  if (!is.null(sparse_exclusions)) {
    dropped <- .s1c_drop_sparse_conditions(
      all_tuples,
      sparse_exclusions,
      enrollment_spec$design$person_id_var
    )
    all_tuples <- dropped$tuples
    sparse_attrition <- dropped$attrition
    rm(dropped)
  }
  condition_cols <- intersect(
    spec[["rare_condition_rule"]][["candidates"]],
    names(all_tuples)
  )
  if (length(condition_cols) > 0L) {
    all_tuples[, (condition_cols) := NULL]
  }

  set.seed(enrollment_spec$seed)
  x_ratio <- enrollment_spec$comparator_to_intervention_ratio

  enrolled_ids <- all_tuples[,
    {
      int_rows <- .SD[intervention == TRUE]
      cmp_rows <- .SD[intervention == FALSE]
      n_to_sample <- min(
        round(x_ratio * nrow(int_rows)),
        nrow(cmp_rows)
      )
      sampled <- if (n_to_sample > 0) {
        cmp_rows[sample(.N, n_to_sample)]
      } else {
        cmp_rows[0]
      }
      data.table::rbindlist(list(int_rows, sampled))
    },
    by = enrollment_period_id
  ]

  global_counts <- all_tuples[,
    .(
      n_intervention_total = sum(intervention == TRUE),
      n_comparator_total = sum(intervention == FALSE)
    ),
    by = enrollment_period_id
  ]
  enrolled_counts <- enrolled_ids[,
    .(
      n_intervention_enrolled = sum(intervention == TRUE),
      n_comparator_enrolled = sum(intervention == FALSE)
    ),
    by = enrollment_period_id
  ]
  matching_counts <- merge(
    global_counts,
    enrolled_counts,
    by = "enrollment_period_id",
    all.x = TRUE
  )
  # A period without an intervention person-trial draws no comparator either.
  data.table::setnafill(
    matching_counts,
    fill = 0L,
    cols = c("n_intervention_enrolled", "n_comparator_enrolled")
  )

  attrition_summary <- all_attrition[,
    .(
      n_persons = sum(n_persons),
      n_person_trials = sum(n_person_trials),
      n_intervention = sum(n_intervention),
      n_comparator = sum(n_comparator)
    ),
    by = .(enrollment_period_id, criterion)
  ]
  if (!is.null(sparse_attrition)) {
    attrition_summary <- data.table::rbindlist(
      list(attrition_summary, sparse_attrition),
      use.names = TRUE
    )
  }

  counts <- list(attrition = attrition_summary, matching = matching_counts)

  return(list(enrolled_ids = enrolled_ids, counts = counts))
}


# --- s1e: Post worker (single subprocess per enrollment) -------------------

#' Post sub-step: pool per-skeleton panel chunks for one enrollment, impute,
#' compute IPW, truncate, and save the final `file_raw` + `file_imp`.
#'
#' Runs in a fresh R session via `.batch_run_and_write()` with
#' `style = "staged_writer"` and `n_workers = 1L`. The master never holds the
#' rbinded panel in RAM, so multi-GB enrollments don't push the parent process
#' over the OOM line.
#'
#' It is handed NO output paths. Both destinations are resolved with
#' `.batch_where_to_write_output("raw" / "imp")`, which only answers inside an
#' active `staged_writer` run -- so this worker cannot be called directly
#' in-process. That indirection is what makes the pair ALL-OR-NONE: the two
#' writes land on attempt-scoped staging files, and batchit renames both into
#' place only after the item returns. Minutes of imputation + IPW + weight
#' truncation sit between them, and a failure anywhere in that window
#' leaves both final paths untouched -- absent if they were absent,
#' byte-identical to their previous contents if they existed.
#'
#' `qs2_write_atomic()` is kept for both writes: its `.tmp` litter matches
#' batchit's attempt-scoped failure sweep.
#'
#' Between the two writes it also fills the follow-up confounders, with
#' `$s1b_fill_followup_confounders()`. `file_raw` therefore holds the gaps and
#' `file_imp` holds the carried values. `trial$fill_summary` reports the
#' difference, and it rides on the object into every analysis file.
#'
#' @param enrollment_spec Enrollment spec list.
#' @param spec Parsed study spec. It names the arms of an enrollment with the
#'   design clone_censor_weight, which gets the weekly panel as a third output.
#' @param work_dir Per-project s1 work directory.
#' @param skel_basenames Character vector of skeleton basenames.
#' @param impute_fn Imputation callback or NULL. It receives the
#'   `.tte_entry__` snapshot names, and not the plain confounder names.
#' @param stabilize Logical, stabilize IPW.
#' @return Invisible NULL.
#' @noRd
.s1e_worker <- function(
  enrollment_spec,
  spec,
  work_dir,
  skel_basenames,
  impute_fn = NULL,
  stabilize = TRUE
) {
  eid <- enrollment_spec$enrollment_id
  data.table::setDTthreads(enrollment_spec$n_threads)

  panel_paths <- vapply(
    skel_basenames,
    function(bn) {
      return(.s1d_panel_path(work_dir, eid, bn))
    },
    character(1)
  )
  missing_panels <- !file.exists(panel_paths)
  if (any(missing_panels)) {
    stop(
      sprintf(
        "s1e: %d/%d panel files missing for enrollment '%s'. First missing: %s",
        sum(missing_panels),
        length(panel_paths),
        eid,
        panel_paths[which(missing_panels)[1L]]
      ),
      call. = FALSE
    )
  }

  panels <- vector("list", length(panel_paths))
  for (j in seq_along(panel_paths)) {
    panels[[j]] <- qs2_read(panel_paths[j], nthreads = 1L)
  }
  trial <- tteenrollment_rbind(panels)
  rm(panels)
  .tte_message_splits(trial$split_report)

  qs2_write_atomic(trial, .batch_where_to_write_output("raw"), nthreads = 1L)

  # The rows the reported ETTs reach, or NULL for every row. A feasibility
  # horizon enrolls past the longest reported follow-up. The fill summary and
  # the weight bounds read only these rows, so they equal those of the plan
  # without the horizon.
  reported_rows <- .s1e_reported_rows(trial, enrollment_spec)

  # The aggregates of the RAW panel. `tteenrollment_fill_summary()` subtracts
  # the filled aggregates from these, so it MUST read the panel `file_raw`
  # holds. Take them here, before the imputation and the fill change it.
  agg_raw <- tteenrollment_fill_aggregates(.s1e_rows_view(trial, reported_rows))

  if (!is.null(impute_fn)) {
    # Imputation is name-list driven, so it MUST be handed the entry-window
    # snapshot names. `$s2_ipw()` fits on those columns, and handing it the
    # plain confounder names would leave every one of them unimputed. It also
    # MUST NOT overwrite the follow-up value under the plain name.
    trial <- impute_fn(
      trial,
      .tte_entry_col(enrollment_spec$design$confounder_vars)
    )
  }
  # The censoring model reads the plain confounder on every follow-up row, and
  # `$s6_ipcw_pp()` stops when one is missing. The fill carries the last
  # observed value forward inside each person-trial. It runs after the
  # imputation, which supplies the entry-window seed value, and before the
  # weights.
  trial$s1b_fill_followup_confounders()
  # The imputation, the fill and the weights MAY reorder the rows, so the
  # reported rows are found again before each read.
  trial$fill_summary <- tteenrollment_fill_summary(
    agg_raw,
    .s1e_rows_view(trial, .s1e_reported_rows(trial, enrollment_spec))
  )

  trial$s2_ipw(stabilize = stabilize)
  trial$s3_truncate_weights(weight_cols = "ipw")
  trial <- .s1e_truncate_on_reported_rows(
    trial,
    .s1e_reported_rows(trial, enrollment_spec)
  )
  # The balance reads the final `ipw_trunc`, so it runs after the last
  # truncation, and on the whole trial.
  trial$period_balance <- .tte_period_balance(trial)

  qs2_write_atomic(trial, .batch_where_to_write_output("imp"), nthreads = 1L)
  arms <- .tte_ccw_arms(spec, eid)
  if (!is.null(arms)) {
    design <- trial$design
    first <- unique(trial$data, by = design$id_var)
    rm(trial)
    gc()
    panel <- .s1e_ccw_panel(
      first,
      design,
      .s1d_weeks_path(work_dir, eid, skel_basenames),
      arms$min_weeks[-1L]
    )
    panel$made_by <- list(
      run_id = enrollment_spec$s1_run_id,
      enrollment_id = as.character(eid),
      outcome = unique(design$outcome_vars),
      follow_up = as.integer(design$follow_up_time),
      min_weeks = panel$min_weeks
    )
    panel$persons <- .tte_ccw_count_persons(panel)
    qs2_write_atomic(panel, .batch_where_to_write_output("ccw"), nthreads = 1L)
  }
  return(invisible(NULL))
}


#' The panel rows of an enrollment that its reported ETTs reach
#'
#' `$enrollment_spec()` sets `reported_follow_up_time` when the enrollment
#' holds a feasibility-horizon ETT. s1 then enrolls to the feasibility
#' horizon. The reported ETTs reach the rows up to the end of the follow-up
#' interval that holds the longest reported follow-up. That end is the
#' longest stop the panel holds without the feasibility horizon, because the
#' rows of an interval of `period_width` weeks end inside it.
#'
#' @param trial The pooled trial-level [TTEEnrollment] of one enrollment.
#' @param enrollment_spec The enrollment spec from `$enrollment_spec()`.
#' @return Integer row indices of `trial$data`, or NULL when every row counts:
#'   no `reported_follow_up_time`, or no row beyond it.
#' @noRd
.s1e_reported_rows <- function(trial, enrollment_spec) {
  reported <- enrollment_spec$reported_follow_up_time
  if (is.null(reported)) {
    return(NULL)
  }
  design <- trial$design
  width <- design$period_width
  cut <- ceiling(as.numeric(reported) / width) * width
  tstop <- trial$data[[design$tstop_var]]
  if (all(tstop <= cut)) {
    return(NULL)
  }
  return(which(tstop <= cut))
}


#' A trial that holds only some rows of another, for the fill aggregates
#'
#' @param trial A trial-level [TTEEnrollment].
#' @param rows Integer row indices from `.s1e_reported_rows()`, or NULL.
#' @return `trial` itself when `rows` is NULL. Otherwise a new trial-level
#'   [TTEEnrollment] over a copy of those rows, with the same design.
#' @noRd
.s1e_rows_view <- function(trial, rows) {
  if (is.null(rows)) {
    return(trial)
  }
  .tte_rows <- rows
  view <- TTEEnrollment$new(
    trial$data[.tte_rows],
    trial$design,
    data_level = "trial",
    own_data = TRUE
  )
  view$confounders_before_time_zero <- trial$confounders_before_time_zero
  return(view)
}


#' Truncate `ipw` with the bounds of the reported rows
#'
#' `$s3_truncate_weights()` takes its bounds from every row. With a
#' feasibility horizon the panel holds rows that only the feasibility horizon
#' reaches, so those bounds differ from the bounds of the plan without it.
#' This function takes the bounds from the reported rows instead. It runs
#' `$s3_truncate_weights()` on a trial of those rows, so the quantiles and
#' their levels stay those of the estimator. Every row of `trial` is then
#' clipped to those bounds, as `$s3_truncate_weights()` clips them.
#'
#' The bounds are the range of the truncated weights of the reported rows.
#' A clip at a quantile reaches that quantile, so the range is the pair of
#' quantiles.
#'
#' This file is not one of the estimator files, so the hash of the validation
#' evidence does not cover this function.
#'
#' @param trial The trial-level [TTEEnrollment] after
#'   `$s3_truncate_weights(weight_cols = "ipw")`.
#' @param rows Integer row indices from `.s1e_reported_rows()`, or NULL.
#' @return `trial`. Its `ipw_trunc` is unchanged when `rows` is NULL.
#' @noRd
.s1e_truncate_on_reported_rows <- function(trial, rows) {
  if (is.null(rows)) {
    return(trial)
  }
  view <- .s1e_rows_view(trial, rows)
  view$s3_truncate_weights(weight_cols = "ipw")
  clipped <- view$data[["ipw_trunc"]]
  bounds <- if (all(is.na(clipped))) {
    c(NA_real_, NA_real_)
  } else {
    range(clipped, na.rm = TRUE)
  }
  ipw <- trial$data[["ipw"]]
  data.table::set(
    trial$data,
    j = "ipw_trunc",
    value = pmin(pmax(ipw, bounds[1L]), bounds[2L])
  )
  return(trial)
}
