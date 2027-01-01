# These are the three TTEPlan pipeline methods. Loop 1 builds the trial
# panels and the treatment weights, Loop 2 the censoring weights, and Loop 3
# the estimates.

#' Delete the s1 work directory and report the cost.
#'
#' Counts the files, deletes the directory, then prints the count, the size and
#' the elapsed seconds. A leftover work directory can hold thousands of files,
#' and the delete then runs for minutes with nothing in the log to explain it.
#'
#' @param work_dir Path to the s1 work directory.
#' @param label The words the printed line starts with. The pre-run call
#'   clears a leftover directory. The success-path call removes the one this
#'   run built. The two states read differently in a job log.
#' @param fatal What to do when the directory survives the delete. `TRUE`
#'   stops. `FALSE` warns and returns. The success-path call passes `FALSE`,
#'   because it runs after every output is saved.
#' @param .unlink The deleter. Test-only: a test passes a no-op here to make
#'   the directory survive. Production callers never pass it.
#' @return The number of files counted, invisibly. `0L` when `work_dir` does
#'   not exist, and the function then prints nothing. A non-fatal call on a
#'   surviving directory returns the count too, and prints nothing.
#' @noRd
.clear_s1_work_dir <- function(
  work_dir,
  label = "Cleared s1 work directory",
  fatal = TRUE,
  .unlink = unlink
) {
  if (!dir.exists(work_dir)) {
    return(invisible(0L))
  }
  files <- list.files(
    work_dir,
    recursive = TRUE,
    all.files = TRUE,
    no.. = TRUE,
    full.names = TRUE
  )
  n <- length(files)
  bytes <- sum(file.size(files), na.rm = TRUE)
  t0 <- Sys.time()
  .unlink(work_dir, recursive = TRUE, force = TRUE)
  secs <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  if (dir.exists(work_dir)) {
    msg <- paste0(
      "Could not clear the s1 work directory: ",
      work_dir,
      "\nRemove it by hand and re-run."
    )
    if (fatal) {
      stop(msg, call. = FALSE)
    }
    warning(msg, call. = FALSE)
    return(invisible(n))
  }
  cat(sprintf(
    "%s: %d files, %s in %.1f s\n",
    label,
    n,
    format(structure(bytes, class = "object_size"), units = "auto"),
    secs
  ))
  return(invisible(n))
}

#' Stop when the plan has no ETTs or no spec
#'
#' s1 calls it before it changes a field of the plan.
#'
#' @param self The TTEPlan.
#' @return `NULL`, invisibly.
#' @noRd
.s1_assert_plan_ready <- function(self) {
  if (is.null(self$ett) || nrow(self$ett) == 0) {
    stop(
      "plan has no ETTs. Use $add_one_ett() to add ETTs first.",
      call. = FALSE
    )
  }
  if (is.null(self$spec)) {
    stop(
      "plan has no spec. ",
      "Create the plan with tteplan_from_spec_and_registrystudy().",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

#' Create the s1 output directory and return its absolute path
#'
#' batchit refuses a declared output with a relative path. The function
#' creates the directory first, because `normalizePath(mustWork = FALSE)`
#' returns a relative path unchanged when the path does not exist.
#'
#' @param output_dir The output directory of s1.
#' @return Character(1), the absolute path.
#' @noRd
.s1_output_dir_abs <- function(output_dir) {
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  }
  out_abs <- normalizePath(output_dir, mustWork = FALSE)
  if (!grepl("^(/|~|[A-Za-z]:[/\\\\]|\\\\\\\\)", out_abs)) {
    stop(
      "s1_generate_enrollments_and_ipw(): output_dir did not resolve to an ",
      "absolute path (declared outputs must be absolute): ",
      out_abs,
      call. = FALSE
    )
  }
  return(out_abs)
}

#' The work items of s1a and their declared outputs
#'
#' One item per skeleton file. Each item reads one skeleton for every
#' enrollment.
#'
#' @param files The skeleton files.
#' @param all_es The enrollment specs, one per enrollment.
#' @param spec The spec of the plan.
#' @param copies The value of `.tte_copies_to_drop()`.
#' @param work_dir The absolute s1 work directory.
#' @param enrollment_ids The enrollment ids.
#' @return A list with `items` and `outputs`, named by item id.
#' @noRd
.s1a_items <- function(files, all_es, spec, copies, work_dir, enrollment_ids) {
  skel_basenames <- basename(files)
  items <- lapply(seq_along(files), function(j) {
    return(list(
      file_path = files[j],
      enrollment_specs = all_es,
      spec = spec,
      drop_ids = copies$drop[[skel_basenames[j]]]
    ))
  })
  # Stable ids: the skeleton each scout reads, prefixed with the sub-step
  # so a failure among the Loop 1 dispatches says which one died.
  names(items) <- paste0("s1a_", skel_basenames)
  # Every file this item will write, declared here and NOWHERE ELSE: 2 x
  # n_enrollments per skeleton. `work_dir` is absolute (.s1_work_dir()),
  # which batchit's atomic commit requires. The worker never sees
  # `work_dir` -- it asks for these names back through
  # .batch_where_to_write_output().
  outputs <- lapply(skel_basenames, function(bn) {
    return(.s1a_outputs_for_skeleton(work_dir, enrollment_ids, bn))
  })
  names(outputs) <- names(items)
  return(list(items = items, outputs = outputs))
}

#' The work items of s1d and their declared outputs
#'
#' One item per pair of enrollment and skeleton file.
#'
#' @inheritParams .s1a_items
#' @return A list with `items` and `outputs`, named by item id.
#' @noRd
.s1d_items <- function(all_es, enrollment_ids, files, spec, work_dir, copies) {
  skel_basenames <- basename(files)
  items <- list()
  outputs <- list()
  for (i in seq_along(enrollment_ids)) {
    eid <- enrollment_ids[i]
    es <- all_es[[i]]
    for (j in seq_along(files)) {
      # Named at construction: the id ("s1d_<enrollment>__<skeleton>") is
      # what a failure among 39k panel builds reports, so it must say
      # exactly which (enrollment, skeleton) pair died, and which stage.
      id <- sprintf("s1d_%s__%s", eid, skel_basenames[j])
      items[[id]] <- list(
        enrollment_spec = es,
        file_path = files[j],
        spec = spec,
        work_dir = work_dir,
        drop_ids = copies$drop[[skel_basenames[j]]]
      )
      # The panel chunk the worker's return value commits to. `work_dir` is
      # absolute (.s1_work_dir()), which batchit's atomic commit requires.
      outputs[[id]] <- c(
        panel = .s1d_panel_path(work_dir, eid, skel_basenames[j]),
        if (!is.null(.tte_ccw_arms(spec, eid))) {
          c(person_weeks = .s1d_weeks_path(work_dir, eid, skel_basenames[j]))
        }
      )
    }
  }
  return(list(items = items, outputs = outputs))
}

#' Dispatch the items of one parallel s1 sub-step, when there are items
#'
#' @param symbol Character(1), the worker function of the sub-step.
#' @param items,outputs The work items and their declared outputs.
#' @param style The batchit commit style.
#' @param n_workers The number of concurrent subprocesses.
#' @param dev_path Path to a local swereg dev copy, or `NULL`.
#' @param p The progressor of the sub-step.
#' @param label Character(1), the sub-step.
#' @return `NULL`, invisibly.
#' @noRd
.s1_dispatch_nonempty <- function(
  symbol,
  items,
  outputs,
  style,
  n_workers,
  dev_path,
  p,
  label
) {
  if (length(items) > 0L) {
    .batch_run_and_write(
      target = .batch_target("swereg", symbol),
      items = items,
      outputs = outputs,
      style = style,
      n_workers = n_workers,
      dev_path = dev_path,
      p = p,
      label = label
    )
  }
  return(invisible(NULL))
}

#' Dispatch s1e, one enrollment at a time
#'
#' @param all_es The enrollment specs, one per enrollment.
#' @param enrollment_ids The enrollment ids.
#' @param spec The spec of the plan.
#' @param work_dir The absolute s1 work directory.
#' @param skel_basenames The base names of the skeleton files.
#' @param impute_fn,stabilize The arguments of s1.
#' @param ett_loop1 The table with one row per enrollment and its file names.
#' @param out_abs The absolute output directory.
#' @param dev_path Path to a local swereg dev copy, or `NULL`.
#' @param p The progressor of s1e.
#' @return `NULL`, invisibly.
#' @noRd
.s1e_dispatch <- function(
  all_es,
  enrollment_ids,
  spec,
  work_dir,
  skel_basenames,
  impute_fn,
  stabilize,
  ett_loop1,
  out_abs,
  dev_path,
  p
) {
  n_enr <- length(enrollment_ids)
  for (i in seq_len(n_enr)) {
    eid <- enrollment_ids[i]
    id <- sprintf("s1e_%s", eid)
    s1e_items <- list(list(
      enrollment_spec = all_es[[i]],
      spec = spec,
      work_dir = work_dir,
      skel_basenames = skel_basenames,
      impute_fn = impute_fn,
      stabilize = stabilize
    ))
    names(s1e_items) <- id
    # Declared-output commit, `staged_writer` style. The worker writes
    # each of its two outputs to .batch_where_to_write_output("raw" /
    # "imp") -- staging paths in the final directories -- and batchit
    # renames BOTH into place only once the item has returned. The two
    # writes are separated by imputation, IPW estimation and weight
    # truncation on a multi-GB panel, i.e. minutes; before this, a crash
    # in that window left `file_raw` committed with `file_imp` absent, and
    # nothing downstream could tell.
    #
    # `style = "return"` WOULD BE INCORRECT HERE, not merely slower. DO
    # NOT "simplify" this. TTEEnrollment is R6 wrapping a data.table, and
    # `$s2_ipw()` mutates that data.table BY REFERENCE
    # (R/r6_tteenrollment.R). So a returned `list(raw = trial, imp =
    # trial)` would be two references to the SAME post-mutation object,
    # and `file_raw` would silently contain the imputed, IPW'd panel
    # instead of the raw one. `$clone(deep = TRUE)` does not rescue it
    # either: TTEEnrollment defines no `deep_clone` private method, so R6
    # copies the binding, not the data.table.
    s1e_outputs <- list(c(
      raw = file.path(out_abs, ett_loop1$file_raw[i]),
      imp = file.path(out_abs, ett_loop1$file_imp[i]),
      if (!is.null(.tte_ccw_arms(spec, eid))) {
        c(ccw = file.path(out_abs, .tte_ccw_panel_file(ett_loop1$file_imp[i])))
      }
    ))
    names(s1e_outputs) <- id
    .batch_run_and_write(
      target = .batch_target("swereg", ".s1e_worker"),
      items = s1e_items,
      outputs = s1e_outputs,
      style = "staged_writer",
      n_workers = 1L,
      dev_path = dev_path,
      p = p,
      label = "s1e"
    )
  }
  return(invisible(NULL))
}

#' @include r6_tteplan.R
#' @description Loop 1: Create trial panels from skeleton files and compute IPW.
#'
#' Uses a two-pass pipeline to fix a cross-batch comparator-ratio imbalance.
#' Requires `self$spec` to be set (e.g., via
#' [tteplan_from_spec_and_registrystudy()]).
#'
#' \enumerate{
#'   \item **Pass 1a (scout)**: Lightweight parallel pass that reads each
#'     skeleton file, applies exclusions and treatment, and returns eligible
#'     `(person_id, enrollment_period_id, intervention)` tuples. No confounders
#'     or enrollment.
#'   \item **Centralized comparator draw**: Combines all tuples from all batches,
#'     then per `enrollment_period_id` keeps all intervention and samples
#'     `ratio * n_intervention` comparator globally. Stores counts on
#'     `self$enrollment_counts` for TARGET Item 8 reporting.
#'   \item **Pass 1b (full enrollment)**: Parallel pass that re-reads each
#'     skeleton file with full processing (exclusions + confounders +
#'     treatment), then enrolls using the pre-drawn IDs (skipping the
#'     per-batch draw). Produces panel-expanded TTEEnrollment objects.
#' }
#'
#' For an enrollment with the design `clone_censor_weight`, s1 also writes the
#' weekly panel, one row for each woman-trial and week, to
#' `ccw_panel_<imputed file>`.
#'
#' @param output_dir Optional directory override for output files. If
#'   `NULL` (default), uses `self$dir_tteplan`.
#' @param impute_fn Imputation callback or NULL (default:
#'   [tteenrollment_impute_confounders]). swereg calls it with the panel and
#'   with the `.tte_entry__` snapshot names, not with the plain confounder
#'   names. It MUST impute only the columns it is given. A custom `impute_fn`
#'   MUST fit on the baseline rows only (`tstart == 0`), as the default does.
#'   s1 can build panels to the feasibility horizon, and a fit on all panel
#'   rows would let those weeks change the reported estimates.
#' @param stabilize Logical, stabilize IPW (default: TRUE).
#' @param n_workers Integer, concurrent subprocesses. Default
#'   [default_n_workers]`("s1")` (1 unless `SWEREG_N_WORKERS_S1` is set).
#' @param swereg_dev_path Path to local swereg dev copy, or NULL.
#' @param work_root Absolute path to a scratch root, or `NULL` (default). A
#'   leading `~` expands. The directory MUST already exist: s1 refuses a root
#'   it cannot find, and creates none. s1 works in
#'   `{root}/s1_work_{project_prefix}`, one flat directory per project. s1
#'   first deletes every entry directly under `{root}` whose modification time
#'   is older than 14 days. Age is the only rule: the sweep deletes a dotfile
#'   like any other entry, and no keep-marker file protects one. `NULL` keeps
#'   `{data_meta_dir}/s1_work/{project_prefix}` and sweeps nothing.
#' @param check_skeletons Logical (default `TRUE`). Assert that the
#'   skeleton files this stage is about to read are one generation, and
#'   that generation is the one the embedded [RegistryStudy] describes.
#'   This is the definitive gate: the check in
#'   [tteplan_from_spec_and_registrystudy()] ran when the plan was built,
#'   and the store can change before s1 runs. `FALSE` skips it.
TTEPlan$set(
  "public",
  "s1_generate_enrollments_and_ipw",
  function(
    output_dir = NULL,
    impute_fn = tteenrollment_impute_confounders,
    stabilize = TRUE,
    n_workers = default_n_workers("s1"),
    swereg_dev_path = NULL,
    work_root = NULL,
    check_skeletons = TRUE
  ) {
    # Validate FIRST, before any self$ mutation or filesystem work. A bad
    # count used to error only after self$output_dir had already been
    # overwritten, leaving the plan half-changed.
    #
    # `n_workers` keeps the first line. test-n_workers_entry_points.R asserts
    # that the first body expression of every n_workers entry point is
    # literally this call, so nothing may go above it. `work_root` is
    # validated on the next line, and both run before any side effect.
    n_workers <- .validate_n_workers(
      n_workers,
      "s1_generate_enrollments_and_ipw()"
    )
    root <- if (is.null(work_root)) {
      NULL
    } else {
      .validate_scratch_root(work_root, "work_root")
    }
    if (is.null(output_dir)) {
      output_dir <- self$dir_tteplan
    }
    # All-subprocess s1 dispatcher. The main R process holds only paths,
    # status flags, progressors and the small s1b decision table. Five
    # sub-steps (s1a, s1b, s1c, s1d, s1e) communicate via files in
    #   {study$data_meta_dir}/s1_work/{project_prefix}/
    # or, when `work_root` is given,
    #   {work_root}/s1_work_{project_prefix}/
    # which is removed on success. See "s1 work directory + path
    # constructors" in R/tteplan_worker_paths.R for the file-naming contract,
    # and R/s1_scratch.R for the root and the sweep.
    #
    # Sub-step    Mode                                 Target
    # --------    ----                                 ------
    # s1a         parallel x skeleton                  .s1a_worker_multi()
    # s1b         single, with a rare_condition_rule   .s1b_worker()
    # s1c         single x enrollment                  .s1c_worker()
    # s1d         parallel x (enrollment x skeleton)   .s1d_worker()
    # s1e         single x enrollment                  .s1e_worker()
    # All five sub-steps dispatch through .batch_run_and_write(), which
    # commits each item's declared output paths atomically -- all of them,
    # or none. s1b/s1c/s1d use style = "return" (the worker returns the objects,
    # batchit serializes them). s1a and s1e use style = "staged_writer" (the
    # worker writes each output itself via .batch_where_to_write_output()):
    #   * s1a because one item writes 2 x n_enrollments files streamed
    #     inside a loop, and holding them all to return at the end would put
    #     every (tuples, attrition) chunk in RAM at once; and
    #   * s1e because its two outputs are two STATES of one by-reference
    #     object and cannot be returned together -- see the s1e dispatch
    #     below.
    # In both staged_writer cases the parent declares every path and the
    # worker names outputs only, so a parent/worker drift is a loud child
    # failure rather than a file written where nothing will read it.
    .s1_assert_plan_ready(self)
    # s1 clears the run id before any other plan field or file changes, and
    # sets it as the last statement below. s2 and s3 stop while it is absent,
    # so a run that fails after s1b never pairs the new decision with old
    # files. Every stored s3 result reads files that this run replaces, so s1
    # drops them here. A writer called after s1 then reads no result of an
    # earlier run. The result of `$s3_feasibility()` reads those files too.
    self$s1_run_id <- NULL
    self$results_enrollment <- NULL
    self$results_ett <- NULL
    self$feasibility <- NULL
    # Freeze the skeleton summary that this run reads the skeletons under.
    # The Coverage sheets of feasibility.xlsx read the frozen copy, so a
    # later reclean cannot change what they describe.
    self$skeleton_summary <- .tte_freeze_skeleton_summary(self)
    # Declared-output paths must be ABSOLUTE -- batchit's atomic commit
    # rejects a relative `outputs` entry. Create the directory BEFORE
    # normalizing: normalizePath(mustWork = FALSE) returns an absolute path
    # for a path that exists, but returns a non-existent relative path
    # UNCHANGED, so normalizing too early fails silently. Same precedent as
    # `outpaths` in R/r6_registrystudy.R. `output_dir` itself is left alone:
    # it is persisted to self$output_dir just below and s3_analyze falls back
    # to that field, so normalizing it would change what a saved plan reports
    # across a save/load.
    out_abs <- .s1_output_dir_abs(output_dir)

    self$output_dir <- output_dir
    spec <- self$spec

    ett <- self$ett
    files <- self$skeleton_files

    # The definitive skeleton-store gate. `tteplan_from_spec_and_registrystudy()`
    # checks at plan construction, but a plan is saved, reloaded on another
    # host and re-resolves `skeleton_files`, so that check describes a store
    # that may be hours old. This one runs on the files s1 is about to read,
    # immediately before it reads them.
    .assert_skeleton_store(
      self$registrystudy,
      files,
      check_skeletons,
      where = "s1_generate_enrollments_and_ipw()"
    )

    skel_basenames <- basename(files)
    n_threads <- .threads_per_worker(n_workers)

    # Per-enrollment summary (one row per enrollment_id).
    ett_loop1 <- ett[,
      .(
        max_follow_up = max(follow_up),
        age_grp = age_group[1],
        file_raw = file_raw[1],
        file_imp = file_imp[1]
      ),
      by = enrollment_id
    ]
    n_enr <- nrow(ett_loop1)

    cat(sprintf(
      "Creating enrollment files: %d enrollment(s) x %d skeleton files\n",
      n_enr,
      length(files)
    ))

    # Pre-build enrollment_spec objects once (used by all sub-steps). s1b
    # rebuilds them when its decision changes the confounder sets.
    build_all_es <- function() {
      return(lapply(seq_len(n_enr), function(i) {
        es <- self$enrollment_spec(i)
        es$n_threads <- n_threads
        es$exposure_build <- self$document_sources$exposure_build
        return(es)
      }))
    }
    all_es <- build_all_es()
    enrollment_ids <- ett_loop1$enrollment_id

    # The sweep runs before the work directory is resolved. It is a janitor
    # for runs the scheduler killed, and this run's own directory is created
    # below. No `work_root` means no root, no sweep and the Argos layout.
    .sweep_scratch_root(root)
    work_dir <- .s1_work_dir(self, ensure_exists = FALSE, root = root)
    # The work directory is transient dataflow between the sub-steps,
    # cleared at the start of every run and removed on success. Nothing here
    # persists across runs (Phase 5': s1 has no resume).
    .clear_s1_work_dir(work_dir)
    dir.create(work_dir, recursive = TRUE, showWarnings = FALSE)
    cat(sprintf("Work directory: %s\n", work_dir))

    # Restore enrollment_counts from sidecar files on disk (idempotent).
    if (is.null(self$enrollment_counts)) {
      self$enrollment_counts <- list()
    }
    .restore_enrollment_counts(self, output_dir, enrollment_ids)

    # The sub-steps below each create their progressor right before they
    # run so the handler's "active" bar matches the current phase.

    # ====================================================================
    # s1a -- per skeleton (parallel)
    # ====================================================================
    cat(sprintf(
      "\n[s1a] Eligibility + attrition + tuples + caches (per skeleton, parallel x %d):\n",
      n_workers
    ))
    cat(sprintf(
      "      reading %d canonical skeleton(s) ONCE each across %d enrollments\n",
      length(files),
      n_enr
    ))
    # One copy per person (R/tteplan_s1_copies.R). `drop_ids` is NULL for a
    # file that drops nothing. batchit refuses an item that leaves a formal
    # out, so every item names it.
    copies <- .tte_copies_to_drop(self$registrystudy, files)
    cat(sprintf(
      "      copies of a person dropped before eligibility: %d\n",
      copies$n_dropped
    ))
    p_s1a <- progressr::progressor(steps = length(files))
    s1a <- .s1a_items(files, all_es, spec, copies, work_dir, enrollment_ids)
    .s1_dispatch_nonempty(
      ".s1a_worker_multi",
      s1a$items,
      s1a$outputs,
      "staged_writer",
      n_workers,
      swereg_dev_path,
      p_s1a,
      "s1a"
    )
    rm(s1a)

    # ====================================================================
    # s1b -- the rare_condition_rule decision (single subworker, once per study)
    # ====================================================================
    # Runs only when the spec has a rare_condition_rule. The subworker counts
    # the holders of each candidate per arm in the driving enrollments' s1a
    # tuples. The master freezes the decision on the plan with a hash of the
    # rule, and removes each excluded condition from every enrollment's
    # confounder set. The decision is made from baseline counts in the eligible
    # population, before the comparator draw and without follow-up outcomes.
    #
    # The new decision and hash go to locals first. The plan's decision,
    # hash and confounder sets change only after s1b succeeds, so a failed
    # run leaves the previous decision in place for the retry to restore.
    new_decision <- NULL
    new_hash <- NULL
    new_counts <- NULL
    if (!is.null(spec[["rare_condition_rule"]])) {
      cat(sprintf(
        "\n[s1b] Count the rare conditions (per enrollment, x %d) and decide from the driving enrollments\n",
        length(enrollment_ids)
      ))
      s1b <- .s1b_run(
        spec = spec,
        all_es = all_es,
        enrollment_ids = enrollment_ids,
        work_dir = work_dir,
        skel_basenames = skel_basenames,
        dev_path = swereg_dev_path,
        p = progressr::progressor(steps = length(enrollment_ids)),
        n_workers = n_workers
      )
      new_decision <- s1b$decision
      new_counts <- s1b$counts
      rm(s1b)
      new_hash <- .tte_sparse_rule_hash(spec[["rare_condition_rule"]])
    }
    changed <- .s1b_apply_to_confounders(
      self,
      self$sparse_decision,
      new_decision
    )
    self$sparse_decision <- new_decision
    self$sparse_rule_hash <- new_hash
    self$sparse_counts <- new_counts
    if (changed) {
      all_es <- build_all_es()
    }
    .tte_assert_sparse_decision_current(self, "s1c")
    sparse_exclusions <- .tte_sparse_exclusions(self)

    # ====================================================================
    # s1c -- per enrollment (single subworker each, run sequentially)
    # ====================================================================
    cat(sprintf(
      "\n[s1c] Draw comparators (per enrollment, single subworker x %d)\n",
      n_enr
    ))
    p_s1c <- progressr::progressor(steps = n_enr)
    for (i in seq_len(n_enr)) {
      eid <- enrollment_ids[i]
      counts_path <- .enrollment_counts_path(
        output_dir,
        self$project_prefix,
        eid
      )
      id <- sprintf("s1c_%s", eid)
      s1c_items <- list(list(
        enrollment_spec = all_es[[i]],
        spec = spec,
        work_dir = work_dir,
        skel_basenames = skel_basenames,
        sparse_exclusions = sparse_exclusions
      ))
      names(s1c_items) <- id
      # The two objects the worker's return value commits to. They live in
      # DIFFERENT directories -- enrolled_ids in work_dir (transient input
      # to s1d), counts in output_dir (the sidecar the master reads back
      # below) -- which batchit's atomic commit handles as one set. The
      # declared counts path is built from `out_abs`, not `output_dir`,
      # because batchit rejects a relative declared output; it names the
      # same file the read-back below opens via `counts_path`.
      s1c_outputs <- list(c(
        enrolled_ids = .s1c_enrolled_ids_path(work_dir, eid),
        counts = .enrollment_counts_path(out_abs, self$project_prefix, eid)
      ))
      names(s1c_outputs) <- id
      .batch_run_and_write(
        target = .batch_target("swereg", ".s1c_worker"),
        items = s1c_items,
        outputs = s1c_outputs,
        style = "return",
        n_workers = 1L,
        dev_path = swereg_dev_path,
        p = p_s1c,
        label = "s1c"
      )
      # Surface the comparator-draw and attrition counts to the plan object.
      if (file.exists(counts_path)) {
        self$enrollment_counts[[eid]] <- qs2_read(counts_path)
      }
    }

    # ====================================================================
    # s1d -- per (enrollment, skeleton) (parallel)
    # ====================================================================
    cat(sprintf(
      "\n[s1d] Build panels (per enrollment x per skeleton, parallel x %d)\n",
      n_workers
    ))
    s1d_steps <- n_enr * length(files)
    s1d <- .s1d_items(all_es, enrollment_ids, files, spec, work_dir, copies)
    p_s1d <- progressr::progressor(steps = s1d_steps)
    .s1_dispatch_nonempty(
      ".s1d_worker",
      s1d$items,
      s1d$outputs,
      "return",
      n_workers,
      swereg_dev_path,
      p_s1d,
      "s1d"
    )
    rm(s1d)

    # ====================================================================
    # s1e -- per enrollment (single subworker each, run sequentially)
    # ====================================================================
    cat(sprintf(
      "\n[s1e] Combine + impute + IPW + save (per enrollment, single subworker x %d)\n",
      n_enr
    ))
    p_s1e <- progressr::progressor(steps = n_enr)
    # s1e writes this id into the panels of clone-censor-weight. The plan gets
    # it as the last statement.
    run_id <- .tte_s1_run_new_id(self)
    .s1e_dispatch(
      lapply(all_es, function(es) c(es, list(s1_run_id = run_id))),
      enrollment_ids,
      spec,
      work_dir,
      skel_basenames,
      impute_fn,
      stabilize,
      ett_loop1,
      out_abs,
      swereg_dev_path,
      p_s1e
    )

    # All sub-steps complete -- remove the work directory. This is the helper
    # the pre-run clear uses. The count, the size and the duration reach the
    # log on both paths, so a slow delete is never silent. A directory that
    # survives the delete warns here, because every output is already saved.
    cat("\n")
    .clear_s1_work_dir(
      work_dir,
      label = "Removed s1 work directory",
      fatal = FALSE
    )
    self$s1_run_id <- run_id
    return(invisible(self))
  }
)

#' The estimands the pipeline builds, in the order it builds them.
#'
#' `names()` is the identifier s2 puts on each work item, and the identifier s3
#' dispatches on. The values are the words the TARGET checklist prints for item
#' 6f (R/tteplan_reporting.R).
#'
#' The plan carries no estimand field, so this constant is the whole
#' declaration. s2 writes one analysis file per member. s3 reads one analysis
#' file and one baseline weight column per member. Item 6f names every member
#' as planned, and every estimand outside it as not planned.
#' @noRd
.TTE_ESTIMANDS <- c(pp = "per-protocol", itt = "intention-to-treat")

#' Print a line of a stage that starts with a count, when the count is above 0
#' @noRd
.stage_count_line <- function(n, format, ...) {
  if (n > 0L) {
    cat(sprintf(format, n, ...))
  }
  return(invisible(NULL))
}

#' Dispatch the items of one s2 worker, when there are items
#'
#' A plan can hold one design only, and the other then has no items.
#'
#' @param symbol Character(1), the worker function.
#' @param items,outputs The work items and their declared outputs.
#' @param n_workers,dev_path,p The settings of the dispatcher.
#' @return The return of the dispatcher, or an empty list.
#' @noRd
.s2_dispatch_nonempty <- function(
  symbol,
  items,
  outputs,
  n_workers,
  dev_path,
  p
) {
  if (length(items) == 0L) {
    return(list())
  }
  return(.batch_run_and_write(
    target = .batch_target("swereg", symbol),
    items = items,
    outputs = outputs,
    style = "return",
    n_workers = n_workers,
    dev_path = dev_path,
    p = p
  ))
}

#' The files that hold the baseline tables of the ETTs of one enrollment
#'
#' The weight file of clone-censor-weight has no confounder, so its ETTs read
#' the imputed file of s1.
#' @noRd
.tte_baseline_files <- function(enr_rows, spec, output_dir) {
  ccw <- .tte_ett_is_ccw(enr_rows, spec)
  return(file.path(
    output_dir,
    ifelse(ccw, enr_rows$file_imp, enr_rows$file_analysis)
  ))
}

#' @description Loop 2: Per-ETT IPCW-PP calculation and analysis file generation.
#' For each ETT, loads the imputed enrollment file, calls
#' `$s4_prepare_for_analysis()` (outcome + IPCW-PP + weight combination +
#' truncation), and saves the analysis-ready file.
#'
#' s2 rewrites the analysis files of every ETT, so it drops the stored s3
#' results before it writes. It stamps each ETT with a new s2 run id in the
#' `s2_run_id` column of `$ett`. s3 copies that id into each result it
#' stores. `$export()`, `$export_tables()` and `$print_target_checklist()`
#' refuse a stored result whose s2 run id is not the current one of its ETT.
#'
#' For an enrollment with the design `clone_censor_weight`, s2 reads the weekly
#' panel of s1 and fits the weights. It stores one weight for each woman, week
#' and arm. There is one fit for each outcome, on the longest follow-up, and
#' every shorter horizon reads its weights. A horizon-only ETT that is longer
#' than each reported ETT gets a fit of its own. Each worker limits R to 12 GB
#' for vectors. The arguments on censoring models do not apply to this design.
#' @param output_dir Optional directory override containing imp files and
#'   where analysis files are saved. If `NULL` (default), uses
#'   `self$dir_tteplan`.
#' @param estimate_ipcw_pp_separately_by_treatment `TRUE`. `FALSE` stops: one
#'   model of both arms would hold no term for the treatment. s2 records the value
#'   on each per-protocol analysis file and on the plan for the study documents.
#' @param estimate_ipcw_pp_with_gam Logical, use GAM for IPCW-PP estimation
#'   (default: TRUE). s2 records it in the same way.
#' @param n_workers Integer, concurrent subprocesses (default: 1L).
#' @param swereg_dev_path Path to local swereg dev copy, or NULL.
TTEPlan$set(
  "public",
  "s2_generate_analysis_files_and_ipcw_pp",
  function(
    output_dir = NULL,
    estimate_ipcw_pp_separately_by_treatment = TRUE,
    estimate_ipcw_pp_with_gam = TRUE,
    n_workers = 1L,
    swereg_dev_path = NULL
  ) {
    # Validate FIRST, before any filesystem work.
    n_workers <- .validate_n_workers(
      n_workers,
      "s2_generate_analysis_files_and_ipcw_pp()"
    )
    # Stops for FALSE, before the first worker.
    .s6_ipcw_strata(estimate_ipcw_pp_separately_by_treatment)
    if (is.null(output_dir)) {
      output_dir <- self$dir_tteplan
    }
    if (is.null(self$ett) || nrow(self$ett) == 0) {
      stop(
        "plan has no ETTs. Use $add_one_ett() to add ETTs first.",
        call. = FALSE
      )
    }
    .tte_assert_sparse_decision_current(
      self,
      "s2_generate_analysis_files_and_ipcw_pp()"
    )
    .tte_assert_s1_completed(self, "s2_generate_analysis_files_and_ipcw_pp()")

    ett <- self$ett
    n_threads <- .threads_per_worker(n_workers)

    # Declared-output paths must be ABSOLUTE -- see the same block in
    # s1_generate_enrollments_and_ipw(). Create the directory BEFORE
    # normalizing, because normalizePath(mustWork = FALSE) leaves a
    # non-existent relative path relative. `output_dir` itself is untouched.
    if (!dir.exists(output_dir)) {
      dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
    }
    out_abs <- normalizePath(output_dir, mustWork = FALSE)
    if (!grepl("^(/|~|[A-Za-z]:[/\\\\]|\\\\\\\\)", out_abs)) {
      stop(
        "s2_generate_analysis_files_and_ipcw_pp(): output_dir did not resolve ",
        "to an absolute path (declared outputs must be absolute): ",
        out_abs,
        call. = FALSE
      )
    }

    sep_by_tx <- estimate_ipcw_pp_separately_by_treatment
    with_gam <- estimate_ipcw_pp_with_gam

    # Each ETT yields two analysis files off the same file_imp: per-protocol
    # (file_analysis, with IPCW) and intention-to-treat (file_analysis_itt,
    # no switch censoring, no IPCW). Old grids without the file_analysis_itt
    # column fall back to deriving the path from file_analysis.
    itt_path <- function(i) {
      if (
        "file_analysis_itt" %in%
          names(ett) &&
          !is.na(ett$file_analysis_itt[i])
      ) {
        return(ett$file_analysis_itt[i])
      } else {
        return(sub(
          "_analysis_",
          "_analysis_itt_",
          ett$file_analysis[i],
          fixed = TRUE
        ))
      }
    }
    # One item per ETT and estimand, in `.TTE_ESTIMANDS` order. `est_file`
    # gives the analysis file each estimand commits.
    est_file <- list(
      pp = function(i) ett$file_analysis[i],
      itt = itt_path
    )
    items <- list()
    outputs <- list()
    is_ccw <- .tte_ett_is_ccw(ett, self$spec)
    n_ccw <- length(.tte_ccw_fits(ett, self$spec)$fits)
    for (i in which(!is_ccw)) {
      base <- list(
        outcome = ett$outcome_var[i],
        follow_up = ett$follow_up[i],
        file_imp_path = file.path(output_dir, ett$file_imp[i]),
        n_threads = n_threads,
        sep_by_tx = sep_by_tx,
        with_gam = with_gam
      )
      for (est in names(.TTE_ESTIMANDS)) {
        items[[length(items) + 1L]] <- c(base, list(estimand = est))
        outputs[[length(outputs) + 1L]] <- c(
          analysis = file.path(out_abs, est_file[[est]](i))
        )
      }
    }
    # Stable ids: the analysis file each item commits, `s2_`-prefixed so a
    # batchit failure message names the stage as well as the file. Unique by
    # construction (PP and ITT commit different files).
    ids <- paste0(
      "s2_",
      vapply(outputs, function(o) basename(o[["analysis"]]), character(1)),
      recycle0 = TRUE
    )
    names(items) <- ids
    names(outputs) <- ids

    .stage_count_line(
      length(items),
      "Loop 2: Building per-ETT analysis files - PP (IPCW) + ITT (%d file(s), %d worker(s), %d threads each)\n",
      n_workers,
      n_threads
    )

    p <- progressr::progressor(steps = length(items) + n_ccw)
    # The s2 stamp of each ETT names the s1 run whose files s2 read, and this
    # s2 run. s2 clears it before the first file and sets it after the last.
    # So s3 refuses the files of an s2 that failed or that ran before the
    # current s1. s2 rewrites the analysis files of every ETT, and every
    # stored s3 result reads those files, so s2 drops the stored results.
    # A writer then never pairs a result with files of other IPCW options.
    # The result of `$s3_feasibility()` reads those files too.
    self$results_enrollment <- NULL
    self$results_ett <- NULL
    self$feasibility <- NULL
    .tte_s2_stamp(self, NA_character_, NA_character_)
    out <- .s2_dispatch_nonempty(
      ".s2_worker",
      items,
      outputs,
      n_workers,
      swereg_dev_path,
      p
    )
    s2_run_id <- .tte_s2_run_new_id(self)
    .s2_ccw_run(
      ett,
      self$spec,
      output_dir,
      out_abs,
      c(s1 = self$s1_run_id, s2 = s2_run_id),
      n_threads,
      n_workers,
      swereg_dev_path,
      p
    )
    .tte_s2_stamp(
      self,
      self$s1_run_id,
      s2_run_id,
      list(
        estimate_ipcw_pp_separately_by_treatment = sep_by_tx,
        estimate_ipcw_pp_with_gam = with_gam
      )
    )
    return(out)
  }
)

#' @description Loop 3: Compute all analysis results and store on the plan.
#'
#' For each enrollment: loads one analysis file and the raw file, computes
#' baseline characteristics (raw, unweighted, IPW, IPW truncated).
#' For each ETT, the method computes rates with truncated and untruncated weights.
#' It estimates subgroup risks and contrasts with truncated weights.
#'
#' Every ETT also gets the ABSOLUTE scale, and nothing switches it off. Four
#' estimand and weight combinations carry it:
#' \itemize{
#'   \item per-protocol on `analysis_weight_pp_trunc`, stored under
#'     `rd_pp_trunc`;
#'   \item per-protocol on `analysis_weight_pp`, stored under `rd_pp`;
#'   \item intention-to-treat on `ipw_trunc`, stored under `rd_itt`;
#'   \item intention-to-treat on `ipw`, stored under `rd_itt_untrunc`.
#' }
#' Each stores one summary row at the end of follow-up, with `rd`, `rd_lo`,
#' `rd_hi`, `nnt`, `nnt_lo`, `nnt_hi`, `nnt_direction` and `interval_status`.
#' It also holds the risk of the outcome in each arm, the risk ratio, and the
#' risk difference for death without the outcome.
#' Each also stores the full curve, one row per stop time, under
#' `rd_curve_pp_trunc`, `rd_curve_pp`, `rd_curve_itt` or
#' `rd_curve_itt_untrunc`, with the risks of each arm beside the risk
#' difference and the risk ratio. Death is a competing event in every risk.
#' The rates on `ipw` are stored under `rates_itt_untrunc`.
#'
#' The curve also carries `n_persons_at_risk_comparator` and
#' `n_persons_at_risk_intervention`. Each is a head count of distinct people in
#' that arm at that stop time. It is the count a numbers-at-risk row
#' reports. The figure reads it rather than opening the analysis file again.
#'
#' The bootstrap runs at 500 replicates with seed 1. Both are fixed here.
#' The confidence level is a STUDY property, read from
#' `spec$study$implementation$conf_level` and defaulting to 0.95. All three
#' are recorded on every stored risk-difference row. The export path formats
#' those numbers and never recomputes them.
#'
#' The minimum-events rule. The RD item on the truncated weight of each
#' estimand also cuts follow-up into 52-week windows. In each window it
#' computes the expected events of each arm under the null. They are the pooled weighted rate of both arms
#' times the weighted person-years of that arm. A window passes when both arms
#' reach `spec$min_expected_events_per_arm_per_year`. When a window fails, the
#' method withholds the estimates of that estimand. It sets these to `NA`:
#' \itemize{
#'   \item the risk differences, the risk ratios and the numbers needed to treat
#'   \item the subgroup contrasts and joint tests
#' }
#' Their `interval_status`, `rr_status` and `horizon_status` then read
#' `"below minimum-events rule: <arm> arm, weeks <lo>-<hi>"`, which names the
#' first failing window. Events, person-years, rates and the risk curves
#' stay. The risk difference for death stays too, because the rule judges the
#' outcome only. The record is stored as `horizon_pp` and `horizon_itt`, and
#' `$get_horizon_windows()` returns its window table. Which windows pass depends
#' on the observed events, through the pooled rate.
#'
#' The RD items on the untruncated weights, `analysis_weight_pp` and `ipw`,
#' compute no windows. The per-protocol decision is the decision on
#' `analysis_weight_pp_trunc`, and `horizon_itt` takes that decision. The
#' stored record of an estimand withholds the estimates of both its weights.
#'
#' An enrollment that sets `minimum_events_rule_exempt: true` is exempt. The
#' method computes and stores the decision of its ETTs as for any ETT, and
#' withholds none of their estimates. Their `horizon_status` reads
#' `"exempt from minimum-events rule"`.
#'
#' A feasibility-horizon ETT, one with `feasibility_horizon = TRUE` in
#' `$ett`, gets one work item per estimand. Each item computes the horizon
#' record of its estimand through the same `.tte_horizon_record()` call as
#' the RD item on the truncated weight. The intention-to-treat record then takes the per-protocol
#' decision. The method stores no estimate for the ETT: no summary, rate,
#' ratio, risk difference, number needed to treat, risk curve or
#' subgroup result. The enrollment loop reads an analysis file of a reported
#' ETT.
#'
#' The method stops when the spec has no
#' `min_expected_events_per_arm_per_year`. It also stops when an ETT of the
#' run has no horizon decision for an estimand.
#'
#' Cost. Each risk difference is its own work item, so it is its own worker
#' process with its own read of the analysis file. That is four reads per
#' ETT, or 2,160 reads on a 540-ETT grid. The items were measured on a
#' synthetic panel of 50,000 person-trials. Each time is the mean CPU time of
#' 3 runs, and each bootstrap has 500 replicates. The bootstrap on `ipw` took
#' 3.96 s. The 11 items of an ETT without subgroups took 40.74 s, so that
#' bootstrap is 9.7% of the compute. The three items on `ipw` add 32.7% to
#' the compute of the other 8 items. The file reads are not in these numbers.
#'
#' Each stored result carries the provenance that `$export_tables()` copies
#' into the manifest of `results.qs2`:
#' \itemize{
#'   \item `spec_md5_s3`, the md5 of the spec file, and `spec_digest_s3`, the
#'     md5 digest of the spec object that s3 used;
#'   \item `data_files`, the `file`, `size` and `mtime` of each analysis file
#'     and raw file that its workers read;
#'   \item `packages_s3`, the package versions of its workers.
#' }
#' The method stops when the spec file of the plan is not there.
#'
#' An ETT with the design `clone_censor_weight` has other slots. `ccw` holds the
#' risk of each arm in each week (`risks`), and each minimum duration against
#' the comparator (`contrasts`). Contrasts between two minima have
#' `secondary = TRUE`. `kind` is `weight_trunc` for the primary weights and
#' `weight` for the untruncated weights. `analysis` is `all_periods`, or
#' `full_follow_up` for the entry periods that allow the whole follow-up. The
#' weights stay fixed in the bootstrap. `horizon_ccw` holds the minimum-events
#' record of each contrast, by `analysis`. The rule judges each contrast on its
#' own two arms and its own persons. A contrast of two minima is also withheld
#' when one of its arms is withheld against the comparator, because the other RDs
#' would give it back. This design has no subgroup or intention-to-treat analysis.
#'
#' Results are stored in `self$results_enrollment` and `self$results_ett`.
#' Every targeted result is recomputed on each call (no skip cache). Use
#' `plan$save()` to persist.
#'
#' The log names every ETT with a missing risk difference. One more line
#' names every ETT whose risk difference has no interval, when there is one. An
#' arm without an event gives no interval.
#'
#' @param enrollment_ids Character vector of enrollment IDs to analyze, or
#'   `NULL` (default) for all.
#' @param ett_ids Character vector of ETT IDs to analyze, or
#'   `NULL` (default) for all.
#' @param output_dir Optional directory override. If `NULL` (default),
#'   uses `self$dir_tteplan` (falls back to the legacy `self$output_dir`
#'   for plans created before the CandidatePath migration).
#' @param swereg_dev_path Path to local swereg dev copy, or NULL.
#' @param n_workers Integer >= 1 (default `1L`). Number of concurrent
#'   worker subprocesses for both the enrollment loop and the per-ETT
#'   loop. Each worker reads its own analysis file fresh, so peak RAM
#'   scales linearly with `n_workers`; on machines with multi-GB
#'   analysis files, set this conservatively. CPU threads per worker
#'   are auto-partitioned as `floor(detectCores() / n_workers)`.
TTEPlan$set(
  "public",
  "s3_analyze",
  function(
    enrollment_ids = NULL,
    ett_ids = NULL,
    output_dir = NULL,
    swereg_dev_path = NULL,
    n_workers = default_n_workers("s3")
  ) {
    # This checked >= 1 but never whole-ness, then as.integer()'d anyway -- so
    # s3_analyze(2.5) silently became 2 workers before parallel_pool() ever
    # saw the value.
    n_workers <- .validate_n_workers(n_workers, "s3_analyze()")
    horizon_rule <- .tte_assert_horizon_rule_present(self$spec, "s3_analyze()")
    .tte_assert_sparse_decision_current(self, "s3_analyze()")
    .tte_assert_s1_completed(self, "s3_analyze()")
    output_dir <- .tte_s3_output_dir(self, output_dir)
    ett <- self$ett
    # The batch runner is thread-agnostic (each target calls setDTthreads()
    # itself), so the per-worker thread count is decided HERE, not injected by
    # the pool. Same value parallel_pool used to overwrite item n_threads
    # with, so runtime threading is unchanged. NB the ETT items below used to
    # say `n_threads = n_cores` and RELY on that overwrite -- carried
    # verbatim to .batch_run, that would have oversubscribed every worker.
    n_threads <- .threads_per_worker(n_workers)

    all_enrollment_ids <- .s3_target_enrollment_ids(
      ett,
      enrollment_ids,
      ett_ids
    )
    # The enrollment loop reads the analysis file of any ETT of a targeted
    # enrollment, so every one of them MUST carry the current s2 stamp.
    .tte_assert_s2_current(
      self,
      "s3_analyze()",
      ett$ett_id[ett$enrollment_id %in% all_enrollment_ids]
    )
    # Before the clear. A spec file that is not there then stops the call
    # while the stored results are still in the plan.
    spec_stamps <- .s3_spec_stamps(self)
    .s3_clear_scope(self, ett, all_enrollment_ids, enrollment_ids, ett_ids)

    # --- Enrollment loop: baseline characteristics (subprocess-isolated) ---
    # Every targeted enrollment is recomputed (the scope was cleared above).
    enr_todo <- all_enrollment_ids
    enr <- .s3_enrollment_items(self, enr_todo, output_dir, n_threads)
    enr_items <- enr$items

    # ETT items
    ett_todo <- ett[ett$enrollment_id %in% all_enrollment_ids]
    if (!is.null(ett_ids)) {
      ett_todo <- ett_todo[ett_todo$ett_id %in% ett_ids]
    }
    # The clone-censor-weight ETTs have a worker of their own.
    ccw_todo <- ett_todo[.tte_ett_is_ccw(ett_todo, self$spec)]
    ccw_items <- .s3_ccw_items(
      match(ccw_todo$ett_id, ett$ett_id),
      ett,
      self$spec,
      output_dir,
      horizon_rule,
      n_threads
    )
    ett_todo <- ett_todo[!.tte_ett_is_ccw(ett_todo, self$spec)]
    built <- .s3_ett_items(
      ett_todo,
      output_dir,
      horizon_rule,
      self$spec,
      n_threads
    )
    all_items <- built$items

    # Total steps across both loops
    total_steps <- length(enr_items) + length(all_items) + length(ccw_items)
    message("Output dir: ", output_dir)
    n_files <- length(list.files(output_dir, pattern = "\\.qs2$"))
    message(sprintf("  %d .qs2 files found", n_files))
    # The call count is REPORTED, not asserted. It was the literal "5"
    # while the builder emitted five items per ETT. A grid with a subgroup
    # variable takes six more items per variable, so the literal was
    # already wrong there.
    n_ccw_enr <- data.table::uniqueN(ccw_todo$enrollment_id)
    .stage_count_line(
      length(enr_items) - n_ccw_enr,
      "Analyzing: %d enrollment(s) + %d ETTs (%d analysis calls, PP + ITT)\n",
      nrow(ett_todo),
      length(all_items)
    )
    .stage_count_line(
      n_ccw_enr,
      "Analyzing: %d enrollment(s) + %d clone-censor-weight ETT(s)\n",
      nrow(ccw_todo)
    )

    p <- progressr::progressor(steps = total_steps)

    # The version that runs s3 is stamped on every result this call stores.
    # The s2 version comes back from each worker, read off the analysis file.
    s3_version <- as.character(utils::packageVersion("swereg"))
    s2_versions <- .s3_run_enrollment_loop(
      self,
      enr_todo,
      enr_items,
      enr$s2_run,
      s3_version,
      spec_stamps,
      n_workers,
      swereg_dev_path,
      p
    )
    health <- .s3_run_ett_loop(
      self,
      ett_todo,
      all_items,
      built$map,
      s3_version,
      spec_stamps,
      n_workers,
      swereg_dev_path,
      p
    )
    ccw_health <- .s3_run_ccw_loop(
      self,
      ccw_todo,
      ccw_items,
      s3_version,
      spec_stamps,
      n_workers,
      swereg_dev_path,
      p
    )
    .s3_warn_stale_s2(
      c(s2_versions, health$s2_versions, ccw_health$s2_versions),
      s3_version
    )
    .s3_report_rd_health(c(health$rd, ccw_health$rd))
    .s3_horizon_report(self$results_ett, ett_todo$ett_id)

    return(invisible(self))
  }
)

#' The directory that holds the s2 analysis files, for s3 and the feasibility
#' step
#'
#' @param plan A `TTEPlan`.
#' @param output_dir Character(1), or `NULL`. A value given here wins.
#'   Otherwise the plan's `dir_tteplan` holds, then the legacy `output_dir`
#'   field.
#' @return Character(1).
#' @noRd
.tte_s3_output_dir <- function(plan, output_dir) {
  if (is.null(output_dir)) {
    output_dir <- tryCatch(plan$dir_tteplan, error = function(e) NULL)
  }
  if (is.null(output_dir)) {
    output_dir <- plan$output_dir # legacy fallback
  }
  if (is.null(output_dir)) {
    stop(
      "output_dir is not set. Pass it as an argument, ",
      "configure dir_tteplan_cp, or run $s1_generate_enrollments_and_ipw() first.",
      call. = FALSE
    )
  }
  return(output_dir)
}

#' The baseline work item of one enrollment, for s3 and the feasibility step
#'
#' The item reads the smallest analysis file of the reported ETTs of the
#' enrollment, and its raw file. A feasibility-horizon ETT is not reported,
#' so its analysis file is never read here.
#'
#' @param plan A `TTEPlan`.
#' @param eid Character(1), the enrollment id.
#' @param output_dir Character(1), from `.tte_s3_output_dir()`.
#' @param n_threads Integer(1), the threads of one worker.
#' @return A list: `item`, the arguments of `.s3_enrollment_worker()`, with
#'   `subgroup_vars` the subgroup columns of the reported ETTs, and
#'   `s2_run`, the s2 run id of the analysis file the item reads.
#' @noRd
.tte_s3_enrollment_item <- function(plan, eid, output_dir, n_threads) {
  ett <- .plan_ett_reported(plan)
  enr_rows <- ett[ett$enrollment_id == eid]
  analysis_files <- .tte_baseline_files(enr_rows, plan$spec, output_dir)
  sizes <- file.size(analysis_files)
  smallest <- which.min(sizes)
  return(list(
    item = list(
      analysis_path = analysis_files[smallest],
      raw_path = file.path(output_dir, enr_rows$file_raw[1]),
      enrollment_id = eid,
      n_threads = n_threads,
      arm_labels = .lookup_arm_labels(plan$spec, eid),
      # The worker counts each level of these columns at baseline.
      subgroup_vars = if ("subgroup_vars" %in% names(enr_rows)) {
        unique(as.character(unlist(enr_rows$subgroup_vars)))
      } else {
        character(0)
      }
    ),
    # Without a file size there is no smallest file. s2 stamps every ETT with
    # one id, so the first ETT then gives the same stamp.
    s2_run = .tte_s2_run_of(enr_rows)[c(smallest, 1L)[1L]]
  ))
}

#' Resolve the estimands of one ETT, for s3 and the feasibility step
#'
#' `$s3_analyze()` and `$s3_feasibility()` both call this function. They then
#' read the same analysis file and weight column for each estimand, with the
#' same follow-up and rule.
#'
#' @param ett The ETT grid, or a subset of its rows.
#' @param i Integer(1), the row of `ett`.
#' @param output_dir Character(1), from `.tte_s3_output_dir()`.
#' @param rule The minimum-events rule, from
#'   `.tte_assert_horizon_rule_present()`.
#' @param spec `plan$spec`. The function reads the exemption of the ETT's
#'   enrollment there, through `.tte_enrollment_rule_exempt()`. Both callers
#'   pass it. The default `NULL` exempts no enrollment.
#' @return A list: `ett_id`, `follow_up` (numeric, in weeks), `rule` and
#'   `estimands`. `rule` is the input rule with `exempt` added: `TRUE` when
#'   the spec sets `minimum_events_rule_exempt: true` on the enrollment of
#'   the ETT, and `FALSE` otherwise. `estimands` is keyed by estimand and subset by
#'   `.TTE_ESTIMANDS`. Each element holds `path`, the analysis file s2 wrote
#'   for that estimand, and `weight`, the baseline weight column. It also holds
#'   `rate_calls` and `rd_calls`, which only s3 reads. Each estimand takes
#'   its calls on two weights, truncated and untruncated. `rd_calls` names the
#'   weight column and the slot of each risk-difference call: `rd_pp_trunc`
#'   and `rd_pp` for per-protocol, and `rd_itt` and `rd_itt_untrunc` for
#'   intention-to-treat.
#' @noRd
.tte_s3_resolve_ett <- function(ett, i, output_dir, rule, spec = NULL) {
  apath <- file.path(output_dir, ett$file_analysis[i])
  rule$exempt <- .tte_enrollment_rule_exempt(spec, ett$enrollment_id[i])

  # Intention-to-treat reads the ITT analysis file s2 wrote. An old grid
  # without file_analysis_itt falls back to deriving that path from the
  # per-protocol analysis path.
  itt_apath <- if (
    "file_analysis_itt" %in%
      names(ett) &&
      !is.na(ett$file_analysis_itt[i])
  ) {
    file.path(output_dir, ett$file_analysis_itt[i])
  } else {
    sub("_analysis_", "_analysis_itt_", apath, fixed = TRUE)
  }

  # Every s3 analysis call this ETT makes, keyed by estimand and then subset
  # by `.TTE_ESTIMANDS`. The constant decides which estimands appear and in
  # which order, so an estimand it drops contributes no item at all. `path`
  # is the analysis file s2 wrote for that estimand, `weight` is the baseline
  # weight column. The summary call computes both per-protocol rates.
  #
  # Intention-to-treat takes every call on `ipw_trunc` and again on the
  # untruncated `ipw`. The calls on `ipw` give the sensitivity analysis of
  # that estimand. They compute no horizon record, because `ipw` is not in
  # `.HORIZON_WEIGHTS`. The subgroup calls stay on `weight`.
  estimands <- list(
    pp = list(
      path = apath,
      weight = "analysis_weight_pp_trunc",
      rate_calls = list(),
      rd_calls = list(
        list(weight_col = "analysis_weight_pp_trunc", slot = "rd_pp_trunc"),
        list(weight_col = "analysis_weight_pp", slot = "rd_pp")
      )
    ),
    itt = list(
      path = itt_apath,
      weight = "ipw_trunc",
      rate_calls = list(
        list(weight_col = "ipw_trunc", slot = "rates_itt"),
        list(weight_col = "ipw", slot = "rates_itt_untrunc")
      ),
      rd_calls = list(
        list(weight_col = "ipw_trunc", slot = "rd_itt"),
        list(weight_col = "ipw", slot = "rd_itt_untrunc")
      )
    )
  )[names(.TTE_ESTIMANDS)]

  return(list(
    ett_id = ett$ett_id[i],
    follow_up = as.numeric(ett$follow_up[i]),
    rule = rule,
    estimands = estimands
  ))
}

#' Merge the s2 versions of several analysis files into one stamp
#'
#' One ETT result merges the returns of several s3 workers. Its PP and ITT
#' analysis files can come from different s2 versions, so the stamp keeps
#' every version.
#'
#' @param ... Character vectors of s2 versions. `NULL` and `NA` mean an
#'   analysis file without a recorded version.
#' @return The sorted unique non-NA versions, followed by `NA_character_`
#'   when any input carried no version.
#' @noRd
.s2_version_union <- function(...) {
  v <- unlist(
    lapply(list(...), function(x) {
      return(as.character(x %||% NA_character_))
    }),
    use.names = FALSE
  )
  known <- unique(v[!is.na(v)])
  known <- known[order(numeric_version(known, strict = FALSE))]
  if (anyNA(v)) {
    known <- c(known, NA_character_)
  }
  return(known)
}
