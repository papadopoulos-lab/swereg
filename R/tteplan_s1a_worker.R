# --- internal: finalize one enrollment's scout on a prepared skeleton ------
#
# Called by .s1a_worker_multi() (one canonical read shared across all
# enrollments). Its single-enrollment predecessor .s1a_worker() -- one
# canonical read PER enrollment -- was deleted in Phase 3: no production
# call site had selected it since the multi-enrollment scout landed. The
# caller is responsible for handing in a skeleton that has already had
# exclusions + treatment applied (.s1_prepare_loaded()).
.s1a_finalize_on_skeleton <- function(
  skeleton,
  enrollment_spec,
  spec,
  cache_path
) {
  enrollment_person_trial_id <- enrollment_period_id <- NULL
  pid <- enrollment_spec$design$person_id_var

  # The skeleton weeks carry their calendar period `period_id`. The tuples
  # and the attrition rows below group the weeks into person-trials, and carry
  # the trial as `enrollment_period_id`.
  .assign_period_ids(skeleton, enrollment_spec$design$period_width)
  data.table::setorderv(skeleton, c(pid, "period_id", "isoyearweek"))

  eligible_cols <- attr(skeleton, "eligible_cols")
  attrition <- .s1_compute_attrition(skeleton, eligible_cols, pid)

  tuples <- .s1_eligible_tuples(skeleton, enrollment_spec$design)

  # Landmark qualification. `.s1c_worker()` draws comparators from the pooled
  # tuples and never sees a person-week again, so the drop MUST happen here,
  # while the weekly source data is still in hand. Every tuple that reaches
  # `enrolled_ids <- all_tuples[...]` is therefore already under observation
  # at its landmark and free of every outcome inside its enrollment period.
  # The draw refills the ratio from qualified comparators alone.
  #
  # The three cascade rows stack onto the exclusion cascade: same columns, same
  # units, so `.s1c_worker()` sums them across skeletons unchanged and CONSORT
  # reads one continuous table.
  qualified <- .tte_qualify_candidates(
    candidates = tuples,
    data = skeleton,
    design = enrollment_spec$design,
    person_id_col = pid,
    arm_col = "intervention"
  )
  tuples <- qualified$candidates
  if (!is.null(qualified$attrition)) {
    attrition <- data.table::rbindlist(
      list(attrition, qualified$attrition),
      use.names = TRUE
    )
  }

  tuples[,
    enrollment_person_trial_id := stringi::stri_c(
      enrollment_spec$enrollment_id,
      ".",
      get(pid),
      ".",
      enrollment_period_id
    )
  ]

  # The baseline value of each rare_condition_rule candidate, read at the
  # recruiting week. s1b counts the holders from these columns, and s1c drops
  # the person-trials of an excluded condition with them. Without a
  # rare_condition_rule this adds no column, so the pre file keeps its 27.2.0
  # column set.
  tuples <- .s1a_attach_sparse_baseline(
    tuples,
    skeleton,
    pid,
    spec[["rare_condition_rule"]][["candidates"]]
  )

  # Cache prepared skeleton for s1d reuse, projected to only the columns
  # s1d actually consumes (Lever 1 -- ~10x smaller cache, ~10x faster s1d
  # cache read).
  if (!is.null(cache_path)) {
    cache_cols <- .tte_s1_cache_columns(skeleton, enrollment_spec, spec)
    qs2_write_atomic(
      skeleton[, ..cache_cols],
      cache_path,
      nthreads = 1L
    )
  }

  return(list(tuples = tuples, attrition = attrition))
}

# --- internal: union of canonical columns needed across ALL enrollments ----
#
# Walks every enrollment_spec + the global spec to collect every column
# that s1a + s1d for any enrollment will read. Used by .s1a_worker_multi
# to project the canonical immediately after qs2 deserialisation, so the
# working skeleton is ~50-100 cols instead of ~1025 (the bulk being
# registry diagnosis/medication flags that no enrollment touches).
.tte_canonical_needed_cols <- function(spec, enrollment_specs, all_cols) {
  needed <- c("id", "isoyearweek", "isoyear")
  needed <- .tte_needed_enrollment_cols(needed, enrollment_specs)
  for (enr in spec$enrollments) {
    needed <- .tte_needed_rule_cols(
      needed,
      enr$additional_inclusion %||% list(),
      all_cols
    )
    needed <- .tte_needed_rule_cols(
      needed,
      enr$additional_exclusion %||% list(),
      all_cols
    )
  }
  # The global inclusion criteria. `.tte_build_exclusion_specs()` reads its
  # source variable from the skeleton, and this function ends with an
  # `intersect()` against the columns the canonical holds. A source variable
  # missing here is therefore dropped in silence, and the eligibility filter
  # then sees no column at all.
  needed <- .tte_needed_rule_cols(
    needed,
    spec[["inclusion_criteria"]][["criteria"]] %||% list(),
    all_cols
  )
  needed <- .tte_needed_rule_cols(
    needed,
    spec$exclusion_criteria %||% list(),
    all_cols
  )
  needed <- .tte_needed_rule_cols(
    needed,
    spec$confounders %||% list(),
    all_cols
  )
  needed <- .tte_needed_rule_cols(needed, spec$outcomes %||% list(), all_cols)
  return(intersect(unique(needed), all_cols))
}


#' The source columns of a list of rules, in `.tte_canonical_needed_cols()`
#'
#' @param needed The columns found so far.
#' @param rules A list of rules, each with an `implementation` block.
#' @param all_cols The columns of the skeleton.
#' @return `needed`, with the columns of each rule added, in list order.
#' @noRd
.tte_needed_rule_cols <- function(needed, rules, all_cols) {
  for (rule in rules) {
    needed <- .tte_needed_add_source(needed, rule$implementation, all_cols)
  }
  return(needed)
}


#' The source columns of one rule, in `.tte_canonical_needed_cols()`
#'
#' Adds the source variable, the combined source variable when the skeleton
#' holds it, and the variable of the implementation of one rule, in that
#' order.
#'
#' @param needed The columns found so far.
#' @param impl The `implementation` block of one rule, or `NULL`.
#' @param all_cols The columns of the skeleton.
#' @return `needed`, with the columns of the rule added.
#' @noRd
.tte_needed_add_source <- function(needed, impl, all_cols) {
  if (!is.null(impl$source_variable)) {
    needed <- c(needed, impl$source_variable)
  }
  if (
    !is.null(impl$source_variable_combined) &&
      impl$source_variable_combined %in% all_cols
  ) {
    needed <- c(needed, impl$source_variable_combined)
  }
  if (!is.null(impl$variable)) {
    needed <- c(needed, impl$variable)
  }
  return(needed)
}


#' The treatment, observation and death columns, in `.tte_canonical_needed_cols()`
#'
#' @param needed The columns found so far.
#' @param enrollment_specs The enrollment specs of the batch.
#' @return `needed`, with the treatment variable, the observation column and
#'   the death column of each enrollment added.
#' @noRd
.tte_needed_enrollment_cols <- function(needed, enrollment_specs) {
  for (es in enrollment_specs) {
    if (!is.null(es$treatment_impl$variable)) {
      needed <- c(needed, es$treatment_impl$variable)
    }
    # The observation and death columns, when the design names them. This projection runs
    # BEFORE .tte_s1_cache_columns(), so a column missing here never reaches
    # the cache allow-list at all.
    needed <- c(
      needed,
      .tte_observed_column(es$design$observed_var),
      es$design$death_var
    )
  }
  return(needed)
}

# --- internal: multi-enrollment scout worker (sub-step s1a) -----------------
#
# Reads the canonical skeleton ONCE, projects it to the union of columns
# any enrollment needs (dropping the ~95% of registry-flag columns no
# enrollment touches), then applies each enrollment's exclusions +
# treatment + scout in place against that small projection. Between
# enrollments we drop any columns that prepare_loaded() / finalize() added
# to reveal the projected canonical. No data.table::copy() needed.
#
# Per-(enrollment, skeleton) outputs are streamed to disk inside the loop --
# 2 x length(enrollment_specs) files per item:
#
#   cache_{eid}   -> s1a_cache_enr{eid}_{basename}  (projected skeleton cache,
#                    written one frame down by .s1a_finalize_on_skeleton)
#   pre_{eid}     -> s1a_pre_enr{eid}_{basename}    (tuples + attrition)
#
# `drop_ids` holds the skeleton IDs of the copies this file drops, or NULL,
# see R/tteplan_s1_copies.R.
#
# Dispatched via .batch_run_and_write(style = "staged_writer"): the PARENT
# declares all 2N paths (.s1a_outputs_for_skeleton()) and this worker BUILDS
# NO PATH of its own -- it resolves each destination by NAME through
# .batch_where_to_write_output(), which answers only inside a staged_writer
# item and errors on a name the parent did not declare. That turns a
# parent/worker name drift into a loud child failure instead of a cache file
# written where s1d will never look for it (which s1d would otherwise absorb
# by silently recomputing; see .s1d_worker_impl()'s `require_cache`).
#
# Consequence: `.s1a_worker_multi()` is NOT callable outside a staged_writer
# dispatch. It takes no `work_dir` -- there is nowhere for it to decide to
# write. The atomic commit also means a crashed item leaves none of its 2N
# files behind, where the old streamed writes left a partial set.
#
# The worker returns nothing through the result envelope, so the master never
# holds 19 (tuples, attrition) chunks in RAM after the pool completes.
.s1a_worker_multi <- function(
  file_path,
  enrollment_specs,
  spec,
  drop_ids = NULL
) {
  id <- isoyearweek <- NULL # nolint
  n_threads <- enrollment_specs[[1L]]$n_threads %||% 1L
  data.table::setDTthreads(n_threads)
  skel_basename <- basename(file_path)

  canonical <- .s1_load_skeleton(file_path, n_threads)
  .s1a_check_death(canonical, enrollment_specs, skel_basename)
  .s1a_check_exposure_build(
    canonical,
    enrollment_specs[[1L]]$exposure_build,
    skel_basename
  )
  # A person's other copies, which the parent chose in
  # .tte_copies_to_drop(). They go before eligibility, so no count, tuple or
  # cache below ever holds them. NULL on a study without copies.
  canonical <- .tte_drop_copies(canonical, drop_ids)
  # Drop unneeded columns in place via `:= NULL` instead of copying the
  # needed subset out to a new data.table. With ~970 columns to drop out
  # of ~1025, the in-place drop is essentially free (each `:= NULL` just
  # removes the column reference); a `[, ..needed]` projection would
  # allocate a fresh data.table and copy every kept column's values.
  needed <- .tte_canonical_needed_cols(
    spec,
    enrollment_specs,
    names(canonical)
  )
  drop_cols <- setdiff(names(canonical), needed)
  if (length(drop_cols) > 0L) {
    canonical[, (drop_cols) := NULL]
  }
  data.table::setkey(canonical, id, isoyearweek)
  # The rare_condition_rule candidates, derived once for the skeleton and not
  # once per enrollment. A computed confounder reads one person's weeks and
  # nothing from the enrollment. The columns join `pristine_cols`, so every
  # enrollment below reads them. Without a rare_condition_rule this is a no-op.
  canonical <- .s1a_derive_sparse_conditions(canonical, spec)
  pristine_cols <- copy(names(canonical))

  for (k in seq_along(enrollment_specs)) {
    es <- enrollment_specs[[k]]
    eid <- es$enrollment_id
    canonical <- .s1_prepare_loaded(
      canonical,
      es,
      spec,
      derive_confounders = FALSE
    )
    one <- .s1a_finalize_on_skeleton(
      canonical,
      es,
      spec,
      cache_path = .batch_where_to_write_output(.s1a_cache_name(eid))
    )
    qs2_write_atomic(
      one,
      .batch_where_to_write_output(.s1a_pre_name(eid)),
      nthreads = 1L
    )
    rm(one)
    added_cols <- setdiff(names(canonical), pristine_cols)
    if (length(added_cols) > 0L) {
      canonical[, (added_cols) := NULL]
    }
    data.table::setattr(canonical, "eligible_cols", NULL)
  }
  return(invisible(NULL))
}

# --- internal: check the death column of one skeleton file -----------------
#
# `.tteplan_validate_first_skeleton()` reads the first skeleton file only, and
# it is skipped when that file is absent. So every worker makes the same check
# on its own file. It runs before the projection drops `is_isoyear`.
.s1a_check_death <- function(skeleton, enrollment_specs, file_name) {
  death_cols <- unique(unlist(
    lapply(enrollment_specs, function(es) es$design$death_var)
  ))
  for (death_col in death_cols) {
    problem <- .tte_death_column_problem(skeleton, death_col)
    if (length(problem) > 0L) {
      stop("Skeleton file '", file_name, "': ", problem, ".", call. = FALSE)
    }
  }
  return(invisible(NULL))
}

# --- internal: check the exposure build of one skeleton file ---------------
#
# `build` is `document_sources$exposure_build` of the plan. A skeleton MAY carry
# its own record in the attribute `exposure_build`. The check of the skeleton
# store reads the sidecars, so it accepts a skeleton that was replaced beside
# its old sidecar. This worker opens the file itself. A plan without a record
# makes no check.
.s1a_check_exposure_build <- function(skeleton, build, file_name) {
  if (is.null(build)) {
    return(invisible(NULL))
  }
  own <- attr(skeleton, "exposure_build", exact = TRUE)
  if (is.null(own)) {
    stop(
      "Skeleton file '",
      file_name,
      "' carries no record of its exposure build, and the plan has one.",
      call. = FALSE
    )
  }
  for (field in union(names(build), names(own))) {
    if (!setequal(own[[field]], build[[field]])) {
      stop(
        "Skeleton file '",
        file_name,
        "' has another exposure build than the plan: ",
        field,
        " differs.",
        call. = FALSE
      )
    }
  }
  return(invisible(NULL))
}

# --- internal: enumerate columns s1d will actually read from the cache -----
#
# The cache must contain:
#   - id, isoyearweek, period_id         (keying + grouping)
#   - rd_intervention, baseline_intervention (treatment, computed in s1a)
#   - design$confounder_vars             (Phase B `first()` aggregation)
#   - design$treatment_var               (Phase B treatment override)
#   - design$outcome_vars                (Phase B `max()` aggregation)
#   - the observation column, when the design names one. This allow-list is
#     named, so a column absent from it is dropped before s1c and s1d ever
#     see it. Drop the observation column here and every later landmark step
#     reads an unobserved person as an ineligible one. Nothing errors and
#     nothing warns.
#   - the death column, when the design names one. enroll() stops without it.
#   - all eligible_* columns             (comparator draw + attrition)
#   - source variables for any `computed = TRUE` confounder, because
#     tteplan_apply_derived_confounders() runs against the cached
#     skeleton in s1d and reads those raw sources (the OR'd
#     `*_combined` column is materialised at apply time).
# The cache never holds a computed confounder itself. s1d derives it again from
# its sources. s1a derives the rare_condition_rule candidates for the tuples,
# and leaving them out keeps the cache the same with and without the rule.
.tte_s1_cache_columns <- function(skeleton, enrollment_spec, spec) {
  design <- enrollment_spec$design
  needed <- c(
    "id",
    "isoyearweek",
    "period_id",
    "rd_intervention",
    "baseline_intervention",
    design$confounder_vars,
    design$treatment_var,
    design$outcome_vars,
    .tte_observed_column(design$observed_var),
    design$death_var,
    attr(skeleton, "eligible_cols"),
    # Clone-censor-weight dates the start by the first eligible treated week.
    if (!is.null(.tte_ccw_arms(spec, enrollment_spec$enrollment_id))) {
      design$eligible_var
    }
  )
  derived <- character(0)
  for (conf in spec$confounders %||% list()) {
    impl <- conf$implementation
    if (isTRUE(impl$computed)) {
      needed <- c(needed, impl$source_variable)
      derived <- c(derived, impl$variable)
    }
  }
  return(unique(intersect(setdiff(needed, derived), names(skeleton))))
}
