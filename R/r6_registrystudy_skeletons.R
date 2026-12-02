# RegistryStudy methods that read the skeleton meta sidecars, check that the
# skeletons agree, and build the skeletons batch by batch.

#' @include r6_registrystudy.R
#' @description Read the `meta_%05d.qs2` sidecar for one batch.
#'   Returns `NULL` if missing or unreadable (treated as cache miss
#'   by the fast path in `.process_one_batch()`).
#' @param batch_number Integer batch index.
#' @return A list (the meta payload) or `NULL`.
#' @keywords internal
RegistryStudy$set(
  "public",
  "load_skeleton_meta",
  function(batch_number) {
    path <- self$skeleton_meta_path(batch_number)
    if (!file.exists(path)) {
      return(NULL)
    }
    return(tryCatch(qs2_read(path), error = function(e) NULL))
  }
)

#' @description Filesystem path of a meta sidecar.
#' @param batch_number Integer batch index.
#' @return Character. The full path.
#' @keywords internal
RegistryStudy$set(
  "public",
  "skeleton_meta_path",
  function(batch_number) {
    return(file.path(
      self$data_skeleton_dir,
      sprintf("meta_%05d.qs2", as.integer(batch_number))
    ))
  }
)

#' @description Summary of per-batch pipeline hashes across all
#'   currently-persisted skeleton files in `self$data_skeleton_dir`.
#'   Use this to spot batches out of sync with each other or with
#'   `self$pipeline_identity()`.
#'
#'   Files that are not valid `Skeleton` R6 objects (e.g. unreadable
#'   or corrupted) surface as rows with `NA` `identity_hash`,
#'   `NA` `framework_fn_hash`, `NA` `trim_fn_hash` and `NA`
#'   `phase_order`.
#' @return A `data.table` with columns: batch, identity_hash,
#'   identity, framework_fn_hash, trim_fn_hash, phase_order,
#'   n_randvars, n_code_entries, saved_at. `identity` is a list column
#'   holding each batch's normalized pipeline identity, so a caller can
#'   name the component that differs rather than quote a digest.
#'   `phase_order` is the stored character vector collapsed with
#'   `" -> "`, so one batch is one row.
#' @param files Optional character vector of skeleton file paths. When
#'   `NULL` (default) every `skeleton_NNNNN.qs2` in
#'   `self$data_skeleton_dir` is read. Pass the subset a consumer is
#'   about to read to scope the answer to those files.
RegistryStudy$set(
  "public",
  "skeleton_pipeline_hashes",
  function(files = NULL) {
    dir <- self$data_skeleton_dir
    if (is.null(files)) {
      files <- list.files(
        dir,
        pattern = "^skeleton_\\d+\\.qs2$",
        full.names = TRUE
      )
    }
    if (length(files) == 0L) {
      return(data.table::data.table(
        batch = integer(),
        identity_hash = character(),
        identity = list(),
        framework_fn_hash = character(),
        trim_fn_hash = character(),
        phase_order = character(),
        n_randvars = integer(),
        n_code_entries = integer(),
        saved_at = as.POSIXct(character())
      ))
    }

    # Meta-first: every batch normally has a meta_*.qs2 sidecar that
    # carries the pipeline-hash inputs in a few KB. Read those instead
    # of deserialising every full skeleton. Fall back to loading the
    # skeleton when meta is missing or unreadable -- typically only
    # happens for skeleton files written by an older swereg before
    # meta sidecars existed (re-run $process_skeletons() to backfill).
    rows <- progressr::with_progress({
      p <- progressr::progressor(steps = length(files))
      lapply(files, function(f) {
        batch <- as.integer(
          regmatches(
            basename(f),
            regexec("skeleton_(\\d+)\\.qs2$", basename(f))
          )[[1]][2]
        )
        p(message = sprintf("batch %d", batch))

        meta <- self$load_skeleton_meta(batch)
        if (!is.null(meta)) {
          # One construction of the identity, in
          # `.stored_pipeline_identity()`. This branch and the skeleton
          # fallback below both call it, so there is no second copy of
          # the component list to keep aligned. Three hand-written
          # copies is what let the code fingerprints be compared in
          # stored order on one side and registration order on the
          # other.
          identity <- .stored_pipeline_identity(meta)
          return(data.table::data.table(
            batch = batch,
            identity_hash = .pipeline_identity_hash(identity),
            identity = list(identity),
            framework_fn_hash = meta$framework_fn_hash %||% NA_character_,
            trim_fn_hash = meta$trim_fn_hash %||% NA_character_,
            phase_order = .format_phase_order(meta$phase_order),
            n_randvars = length(meta$randvars_state),
            n_code_entries = length(meta$applied_registry),
            saved_at = meta$built_at %||% as.POSIXct(NA)
          ))
        }

        # Fallback: meta missing -> load full skeleton.
        #
        # Not qs2_read(): its check_version() would turn a
        # stale-schema skeleton into an NA row, and this branch
        # reports whatever provenance the file still carries. The
        # object is read-only here, but it takes the over-allocation
        # repair anyway so that every read in R/ carries it.
        obj <- .restore_dt_alloc(
          tryCatch(qs2::qs_read(f), error = function(e) NULL)
        )
        if (inherits(obj, "Skeleton")) {
          # `.stored_pipeline_identity(obj)`, never
          # `obj$pipeline_identity()`. This object was deserialized, so
          # it carries the METHODS of the swereg that wrote it. After a
          # rename that method is NULL and the call dies with "attempt
          # to apply non-function"; before a rename it silently runs the
          # old body. Its FIELDS are current in either case.
          identity <- .stored_pipeline_identity(obj)
          return(data.table::data.table(
            batch = batch,
            identity_hash = .pipeline_identity_hash(identity),
            identity = list(identity),
            framework_fn_hash = obj$framework_fn_hash %||% NA_character_,
            trim_fn_hash = obj$trim_fn_hash %||% NA_character_,
            phase_order = .format_phase_order(obj$phase_order),
            n_randvars = length(obj$randvars_state),
            n_code_entries = length(obj$applied_registry),
            saved_at = obj$created_at %||% as.POSIXct(NA)
          ))
        }
        # Unreadable or not a Skeleton R6: surface with NA
        return(data.table::data.table(
          batch = batch,
          identity_hash = NA_character_,
          identity = list(NULL),
          framework_fn_hash = NA_character_,
          trim_fn_hash = NA_character_,
          phase_order = NA_character_,
          n_randvars = NA_integer_,
          n_code_entries = NA_integer_,
          saved_at = as.POSIXct(NA)
        ))
      })
    })
    out <- data.table::rbindlist(rows)
    data.table::setorder(out, batch)
    return(out[])
  }
)

#' @description Assert that every persisted skeleton file has the
#'   same pipeline identity AND that it matches this study's current
#'   pipeline identity. Errors loudly with an actionable message if
#'   not, naming the component that differs.
#'
#'   Runs as the pre-flight check inside
#'   `tteplan_from_spec_and_registrystudy()`, so partial-rebuild
#'   stragglers or config drift never silently flow into a TTE plan.
#' @param files Optional character vector of skeleton file paths to
#'   check. `NULL` (default) checks every skeleton in the store. A
#'   consumer reading a subset SHOULD pass that subset, so the answer
#'   describes what it will read.
#' @return The single identity hash on success, invisibly.
RegistryStudy$set(
  "public",
  "assert_skeletons_consistent",
  function(files = NULL) {
    ph <- self$skeleton_pipeline_hashes(files = files)
    if (nrow(ph) == 0L) {
      stop(
        "No skeleton files found in ",
        self$data_skeleton_dir,
        ". Run $process_skeletons() first.",
        call. = FALSE
      )
    }

    if (any(is.na(ph$identity_hash))) {
      bad <- ph[is.na(identity_hash), batch]
      stop(
        "Skeleton files have no pipeline identity (unreadable or not a ",
        "Skeleton R6 object): batches ",
        .format_batch_range(bad),
        ". Delete the affected files and re-run $process_skeletons().",
        call. = FALSE
      )
    }

    unique_hashes <- unique(ph$identity_hash)
    if (length(unique_hashes) > 1L) {
      counts <- ph[, .N, by = identity_hash]
      stop(
        "Inconsistent skeleton pipeline identities across batches. Found ",
        length(unique_hashes),
        " distinct identities:\n",
        paste0(
          "  ",
          counts$identity_hash,
          " (",
          counts$N,
          " batches)",
          collapse = "\n"
        ),
        "\nRun $process_skeletons() to bring all batches up to date. ",
        "See $skeleton_pipeline_hashes() for the per-batch breakdown.",
        call. = FALSE
      )
    }

    current <- self$pipeline_identity()
    differing <- .first_identity_difference(ph$identity[[1]], current)
    if (!is.null(differing)) {
      stop(
        "Skeleton pipeline identity on disk does not match this study's ",
        "current pipeline. First differing component: ",
        .describe_identity_difference(differing, ph$identity[[1]], current),
        "\nRun $process_skeletons() to regenerate.",
        call. = FALSE
      )
    }
    return(invisible(unique_hashes))
  }
)

#' @description Orchestrate the skeleton pipeline per batch.
#'
#'   Reads `self$framework_fn` (phase 1), `self$trim_fn` (phase 1b),
#'   `self$code_registry` (phase 2), and `self$randvars_fns`
#'   (phase 3) from the study. Applies them via the incremental logic
#'   on [Skeleton]. Exact per-batch work:
#'
#'   1. Load existing skeleton via `self$load_skeleton(i)`. Rebuild
#'      the base from scratch when the file is missing. Rebuild it
#'      too when `framework_fn_hash`, `trim_fn_hash` or `phase_order`
#'      does not match the study's current identity. A rebuild calls
#'      `self$framework_fn(batch_data, self)`, wraps the result in a
#'      fresh [Skeleton], and resets phases 2 and 3. (Phase 1.)
#'   1b. On a rebuild only, call
#'      `self$trim_fn(sk$data, batch_data, self)` and rebind
#'      `sk$data` to what it returns. Skipped when no trim is
#'      registered. (Phase 1b.)
#'   2. Call `sk$sync_with_registry()` with
#'      `self$code_registry_fingerprints()`. Entries present on disk
#'      but not in the current registry are dropped (via
#'      `.entry_columns()` on the stored descriptor); entries present
#'      in the current registry but not on disk are applied fresh.
#'      (Phase 2.)
#'   3. Call `sk$sync_randvars()` with the current ordered
#'      `self$randvars_fns` and their body/formals hashes. Divergence-
#'      point rewind-and-replay semantics drop and re-run the
#'      affected phase-3 steps only. A step MAY read a phase-2
#'      column, because phase 2 already ran. (Phase 3.)
#'   4. Save via `self$save_skeleton(sk)`.
#'
#'   `batch_data` is loaded lazily -- exactly once per batch, by
#'   whichever phase needs it first. If no phase needs it (everything
#'   already in sync), the rawbatch read is skipped entirely and the
#'   per-batch work is just load then save.
#'
#' @param batches Integer vector of batch indices to process, or
#'   `NULL` (default) for all batches in `self$batch_id_list`.
#' @param n_workers Integer. Number of parallel workers (1 = sequential).
#'   When `> 1`, each batch runs in a fresh worker subprocess via the
#'   generic batch runner.
#' @param ... Additional arguments (unused; reserved for future use).
#' @return `invisible(self)`.
RegistryStudy$set(
  "public",
  "process_skeletons",
  function(
    batches = NULL,
    n_workers = default_n_workers("skeleton"),
    ...
  ) {
    # Validate FIRST -- before any self$ mutation and before the destructive
    # manifest invalidation below. It used to run after `randvars_fns` was
    # changed NULL -> list() and after the manifest was cleared, so `NA` or a
    # bad type mutated state and destroyed the committed manifest and only
    # then errored; `0`/`-1` silently selected serial; and `1.5` launched TWO
    # workers, since the dispatch guard is `length(active) < n_workers`.
    n_workers <- .validate_n_workers(n_workers, "process_skeletons()")

    if (is.null(self$framework_fn)) {
      stop(
        "RegistryStudy has no framework_fn registered. Call ",
        "$register_framework(fn) before $process_skeletons().",
        call. = FALSE
      )
    }
    if (is.null(self$randvars_fns)) {
      self$randvars_fns <- list()
    }

    # Commit protocol, opening half. Everything from here until the matching
    # .commit_skeleton_manifest() below is "the dataset is being rebuilt and
    # cannot be trusted", and that has to survive a kill -- so it is recorded
    # on disk now rather than assumed.
    #
    # SINGLE-WRITER INVARIANT: exactly one $process_skeletons() may run against
    # a skeleton directory at a time, and no s1 may read it while one does.
    # Nothing here enforces that. Two concurrent writers interleave as
    # clear(A), clear(B), commit(A), B-replaces-skeletons-and-dies -- leaving
    # A's manifest vouching for B's skeletons. That is a logical race; atomic
    # writes cannot fix it. Serialise the stages, as the drivers do.

    private$.invalidate_skeleton_manifest()

    # Capture this BEFORE the line below overwrites the parameter. Reading
    # is.null(batches) at the end of the function would always be FALSE, so a
    # full run that failed to validate would decline to commit a manifest and
    # still exit 0 -- and the caller's file-count gate would report success.
    full_run <- is.null(batches)

    if (is.null(batches)) {
      batches <- seq_len(self$n_batches)
    }

    framework_hash <- .hash_function(self$framework_fn)
    trim_hash <- .trim_hash(self$trim_fn)
    phase_order <- .PHASE_ORDER
    randvars_hashes <- self$randvars_hashes()
    current_fps <- self$code_registry_fingerprints()

    # Code-check warnings are aggregated via the meta sidecar files,
    # not via in-memory session state. Each .process_one_batch() opens
    # a per-batch session, snapshots the accumulator into the batch's
    # meta_*.qs2, and closes the session. After the batch loop below,
    # we read every batch-in-scope's meta, merge the snapshots, and
    # emit one consolidated warning. Works identically for sequential
    # and parallel runs because nothing has to cross the worker
    # process boundary in memory -- everything goes via disk.

    # Fail fast on any batch failure. These pipelines run unattended
    # for days; if a batch fails 10 minutes in (e.g. a systematic
    # bug, a missing column, an unreadable rawbatch file), pushing
    # through the remaining 149 batches over 4 more days before
    # surfacing the error is exactly the wrong tradeoff. Halt
    # immediately with the underlying message preserved so the user
    # can SSH in, fix the root cause, and rerun. Successful batches
    # are already persisted to disk by .process_one_batch() and will
    # be skipped on rerun via framework-hash matching, so no work is
    # lost.

    if (n_workers <= 1L) {
      progressr::with_progress({
        p <- progressr::progressor(steps = length(batches))
        for (i in batches) {
          tryCatch(
            .process_one_batch(
              study = self,
              i = i,
              framework_hash = framework_hash,
              trim_hash = trim_hash,
              phase_order = phase_order,
              randvars_hashes = randvars_hashes,
              current_fps = current_fps
            ),
            error = function(e) {
              stop(
                sprintf(
                  "process_skeletons() halted on batch %d: %s\n\nSuccessful batches up to this point are persisted on disk; rerun with `batches = ...` to retry from this one.",
                  i,
                  conditionMessage(e)
                ),
                call. = FALSE
              )
            }
          )
          gc()
          p(
            message = sprintf(
              "%s batch %d",
              format(Sys.time(), "%H:%M:%S"),
              i
            )
          )
        }
      })
    } else {
      threads_per_worker <- max(
        1L,
        floor(.safe_n_cores() / n_workers)
      )
      cat(sprintf(
        "Running %d batches: %d workers x %d threads each\n",
        length(batches),
        n_workers,
        threads_per_worker
      ))

      # The study snapshot is written ONCE; every item carries only its path
      # plus small scalars. The old callr engine serialized the ~5.7 MB study
      # per LAUNCHED batch (~n_workers in flight); the shape-A runner
      # materialises every item envelope up front, so a naive translation
      # putting the study in each of 2,194 items would have serialized
      # ~12.5 GB before the first worker launched. One snapshot + tiny items
      # is the contract-fitting form (pinned by
      # test-batch_skeletons_production.R).
      snapshot_path <- tempfile(
        pattern = "process_skeletons_study_",
        fileext = ".qs2"
      )
      on.exit(unlink(snapshot_path, force = TRUE), add = TRUE)
      qs2_write_atomic(self, snapshot_path, nthreads = .safe_n_cores())

      items <- lapply(batches, function(i) {
        return(list(
          snapshot_path = snapshot_path,
          batch_idx = i,
          framework_hash = framework_hash,
          trim_hash = trim_hash,
          phase_order = phase_order,
          randvars_hashes = randvars_hashes,
          current_fps = current_fps,
          n_threads = threads_per_worker
        ))
      })
      names(items) <- sprintf("batch_%05d", batches)

      # No worker-level session: .process_one_batch() opens its own
      # per-batch session, snapshots into the meta sidecar, and closes it.
      # The parent reads every batch's meta after the loop finishes and
      # emits one consolidated warning covering all workers.
      tryCatch(
        progressr::with_progress({
          p <- progressr::progressor(steps = length(items))
          .batch_run(
            target = .batch_target("swereg", ".process_one_batch_snapshot"),
            items = items,
            n_workers = n_workers,
            dev_path = .swereg_dev_path(),
            p = p,
            collect = FALSE
          )
        }),
        error = function(e) {
          stop(
            sprintf(
              "process_skeletons() halted on batch failure: %s\n\nIn-flight workers were killed. Successful batches are persisted on disk; rerun with `batches = ...` to retry from the failed one.",
              conditionMessage(e)
            ),
            call. = FALSE
          )
        }
      )
    }

    # Derived outputs: per-spec population tables and the study-wide
    # summary. Both are cheap meta walks (KB per batch) -- always
    # run them so `study$population(by)` and `study$summary` are
    # ready to read on disk.
    for (spec in self$population_by_specs %||% list()) {
      tryCatch(
        private$.compute_population_for_spec(spec),
        error = function(e) {
          return(warning(
            "Skipping population for spec ",
            .population_spec_key(spec),
            ": ",
            conditionMessage(e),
            call. = FALSE
          ))
        }
      )
    }
    private$.compute_summary()

    # Commit protocol, closing half. Only now, with every batch written and
    # the derived artefacts built, can the dataset earn a manifest -- and only
    # if it actually validates. Note validation always covers the WHOLE
    # directory, never just `batches`, because the whole directory is what s1
    # reads: a subset run therefore still commits when the resulting dataset
    # validates. full_run only decides whether FAILING to validate raises.
    private$.commit_skeleton_manifest(full_run = full_run)

    return(invisible(self))
  }
)
