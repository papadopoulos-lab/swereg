.SKELETON_SCHEMA_VERSION <- 1L

#' Skeleton: per-batch time grid + derived columns with provenance
#'
#' @description
#' A `Skeleton` is a single batch's person-week data.table plus its full
#' provenance. The provenance is five things:
#' \itemize{
#'   \item the hash of the framework function that built the base time grid
#'   \item the identity of the trim function that deleted rows from it
#'   \item the phase order that produced it
#'   \item an ordered record of every randvars function applied to it
#'   \item a fingerprint map of every code_registry entry whose columns
#'     live in the data
#' }
#'
#' This is the on-disk unit produced by [RegistryStudy]`$process_skeletons()`.
#' One file per batch.
#'
#' `Skeleton` objects are rarely constructed directly. Use
#' [RegistryStudy]`$load_skeleton(batch_number)` to read one from disk and
#' [RegistryStudy]`$save_skeleton(sk)` to write one back.
#'
#' @section Phase provenance fields:
#' \describe{
#'   \item{`framework_fn_hash`}{xxhash64 of `list(body(fn), formals(fn))`
#'     for the framework function that built `self$data`. Used by
#'     `$process_skeletons()` to decide whether to rebuild this batch from
#'     scratch (phase 1) when the framework code has changed.}
#'   \item{`trim_fn_hash`}{Identity of the trim function (phase 1b) that
#'     ran on `self$data`. Three values, and each means something
#'     different:
#'     \itemize{
#'       \item An xxhash64 digest: that trim function ran.
#'       \item `"__swereg_no_trim__"`: the study registered no trim, and
#'         this skeleton was built by a swereg that knows about trims.
#'       \item `NULL`: this skeleton was written before the trim phase
#'         existed. `$process_skeletons()` rebuilds it once.
#'     }
#'     The last two MUST stay distinct. If both were `NULL`, adding a trim
#'     to an existing study would rebuild nothing.}
#'   \item{`phase_order`}{Character vector naming the order the phases ran
#'     in. This swereg writes `c("framework", "codes", "randvars")`. A
#'     skeleton written by a swereg that ran the code registry after
#'     randvars carries `NULL`, and `$process_skeletons()` rebuilds it
#'     once. The rebuild is the only correct answer. A randvars step may
#'     read a code column, and no rewind can add a value the old order
#'     never wrote.}
#'   \item{`applied_registry`}{Named list keyed by code_registry entry
#'     fingerprint. Each value is a minimal descriptor sufficient to
#'     recompute the entry's column names via `.entry_columns()` at drop
#'     time, without re-running `fn`:
#'     \itemize{
#'       \item Primary entries (from `$register_codes()`) store
#'         `list(codes, groups, combine_as, label, fn_args)`.
#'       \item Derived entries (from `$register_derived_codes()`) store
#'         `list(kind = "derived", codes, from, as, label)`. `.entry_columns()`
#'         branches on the entry's `kind` field (defaulting to `"primary"`
#'         when absent) so both shapes produce the right column
#'         predictions at drop time.
#'     }
#'     The entry's `fn` is NOT stored -- serializing R function objects
#'     carries enclosing-environment bloat and we never call `fn` at
#'     drop time anyway.}
#'   \item{`randvars_state`}{Named ordered list, one entry per phase-3 step
#'     that's been applied. Each value is `list(fn_hash = ..., added_columns
#'     = ...)`. `fn_hash` is the hash of the function that ran; `added_columns`
#'     is the character vector of column names it wrote, recorded via a
#'     before/after diff at apply time (since randvars functions are
#'     arbitrary user code whose outputs can't be predicted from metadata).
#'     A step that swereg 27.3.47 or later ran also has `packages`, the
#'     versions of the packages loaded directly after the step ran.}
#'   \item{`framework_packages`}{Named character vector: the versions of the
#'     packages loaded directly after the framework function ran. `NULL` on
#'     a skeleton that a swereg before 27.3.47 built.}
#' }
#' The two package records take no part in `$pipeline_identity()`, so they
#' start no rebuild.
#'
#' @examples
#' \dontrun{
#' # Load a persisted skeleton from disk and inspect its provenance.
#' sk <- study$load_skeleton(batch_number = 1L)
#' sk                              # print summary
#' sk$data                         # the underlying data.table
#' sk$framework_fn_hash            # hash of the phase-1 fn that built it
#' sk$trim_fn_hash                 # identity of the phase-1b trim
#' sk$phase_order                  # the order the phases ran in
#' names(sk$randvars_state)        # applied phase-3 steps in order
#' length(sk$applied_registry)     # applied code registry entries
#' sk$pipeline_identity()          # normalized provenance components
#'
#' # Check consistency with the study's current pipeline.
#' identical(sk$pipeline_identity(), study$pipeline_identity())
#'
#' # Write back after manual editing (rare; process_skeletons handles
#' # this automatically).
#' study$save_skeleton(sk)
#' }
#'
#' @seealso [RegistryStudy] for the pipeline that produces and consumes
#'   `Skeleton` objects; [CandidatePath] for the directory resolution
#'   mechanism behind `study$load_skeleton()` / `$save_skeleton()`.
#' @family skeleton_pipeline
#' @export
Skeleton <- R6::R6Class(
  "Skeleton",
  public = list(
    #' @field data The underlying `data.table` (time grid + derived columns).
    #'   `$apply_code_entry()` and `$sync_randvars()` MAY replace it with a
    #'   new object, because R cannot grow a column list in place. Read
    #'   `sk$data` at the point of use. An alias taken earlier is stale.
    data = NULL,

    #' @field batch_number Integer batch index.
    batch_number = NULL,

    #' @field framework_fn_hash xxhash64 of the framework function that
    #'   built `self$data`.
    framework_fn_hash = NULL,

    #' @field trim_fn_hash Identity of the trim function (phase 1b) that
    #'   ran on `self$data`. An xxhash64 digest, or the sentinel
    #'   `"__swereg_no_trim__"` when the study registers no trim, or
    #'   `NULL` when this skeleton predates the trim phase.
    trim_fn_hash = NULL,

    #' @field phase_order Character vector naming the order the phases ran
    #'   in. `$process_skeletons()` stamps it on every rebuild, exactly as
    #'   it stamps `framework_fn_hash`. `NULL` on a fresh object, and on a
    #'   skeleton that predates the move of the code registry ahead of
    #'   randvars.
    phase_order = NULL,

    #' @field applied_registry Named list (keyed by code_registry entry
    #'   fingerprint). Each value is a minimal descriptor: for primary
    #'   entries it's `list(codes, groups, combine_as, label, fn_args)`;
    #'   for derived entries (from `$register_derived_codes()`) it's
    #'   `list(kind = "derived", codes, from, as, label)`. See the
    #'   class-level "Phase provenance fields" section for why both
    #'   shapes omit `fn`.
    applied_registry = NULL,

    #' @field randvars_state Named ordered list, one entry per phase-3 step
    #'   that's been applied. Each value is
    #'   `list(fn_hash = ..., added_columns = ..., packages = ...)`. A step
    #'   that a swereg before 27.3.47 ran has no `packages`.
    randvars_state = NULL,

    #' @field framework_packages Named character vector of the package
    #'   versions loaded directly after the framework function ran, or
    #'   `NULL` when no framework run recorded them.
    framework_packages = NULL,

    #' @field created_at POSIXct timestamp for when this `Skeleton` object
    #'   was constructed.
    created_at = NULL,

    #' @description Construct a new `Skeleton` wrapping an existing
    #'   `data.table`. Typically called by [RegistryStudy]`$process_skeletons()`
    #'   after the framework function produces the base time grid.
    #' @param data The base `data.table` to wrap.
    #' @param batch_number Integer batch index.
    initialize = function(data, batch_number) {
      if (!data.table::is.data.table(data)) {
        stop("data must be a data.table", call. = FALSE)
      }
      self$data               <- data
      self$batch_number       <- as.integer(batch_number)
      self$framework_fn_hash  <- NULL
      self$trim_fn_hash       <- NULL
      self$phase_order        <- NULL
      self$applied_registry   <- list()
      self$randvars_state     <- list()
      self$framework_packages <- NULL
      self$created_at         <- Sys.time()
      private$.schema_version <- .SKELETON_SCHEMA_VERSION
      return(invisible(self))
    },

    #' @description Check this object's schema version against the current
    #'   `Skeleton` schema version. Errors with an actionable migration
    #'   message on mismatch.
    check_version = function() {
      current <- .SKELETON_SCHEMA_VERSION
      saved <- private$.schema_version %||% 0L
      if (saved < current) {
        stop(
          class(self)[1], " on disk has schema version ", saved,
          " but this swereg requires version ", current, ".\n",
          "Run study$delete_skeletons() and re-run $process_skeletons() to regenerate.",
          call. = FALSE
        )
      }
      return(invisible(TRUE))
    },

    #' @description This skeleton's pipeline identity, built from its
    #'   own stored provenance.
    #'
    #'   `identical(sk$pipeline_identity(), study$pipeline_identity())` is
    #'   necessary for a synced skeleton. It is not sufficient. Unequal
    #'   components mean the skeleton is definitely stale. Equal ones mean
    #'   only that nothing changed among the inputs the identity covers.
    #'   Those inputs are the framework function, the trim identity, the
    #'   phase order, the randvars sequence and the code registry
    #'   fingerprints as a SET.
    #'
    #'   Two inputs sit outside the identity: the rawbatch data, and
    #'   whatever a registered function calls or reads from its
    #'   environment. A change to either one leaves the identity equal
    #'   over a stale skeleton. See [RegistryStudy]`$randvars_hashes()`
    #'   for why.
    #'
    #'   A skeleton written before `phase_order` existed carries `NULL`
    #'   there, so its identity differs and
    #'   `$assert_skeletons_consistent()` names it.
    #' @return A named list with elements `framework`, `trim`,
    #'   `phase_order`, `randvars` and `codes`. See
    #'   [RegistryStudy]`$pipeline_identity()` for what each component
    #'   covers and why `codes` is a sorted set.
    pipeline_identity = function() {
      return(.stored_pipeline_identity(self))
    },

    #' @description Apply one code_registry entry to `self$data`. The
    #'   method also records a minimal descriptor of the entry under its
    #'   fingerprint, so a future `$drop_code_entry(fingerprint)` call knows
    #'   which columns to remove.
    #'
    #'   The method assigns the applier's return value to `self$data`. It
    #'   has to. data.table cannot grow a column-pointer vector in place, so
    #'   an entry that runs out of free column slots writes its columns to a
    #'   new table. The applier reserves the slots the entry needs before it
    #'   runs, which keeps the common case in place.
    #'
    #'   A name that pointed at `$data` before the call is stale after a
    #'   growth. `$data` holds the new table and the other name holds the
    #'   old one. Read `sk$data` each time rather than hold an alias.
    #'
    #'   On error nothing is recorded, and
    #'   [RegistryStudy]`$process_skeletons()` never writes that batch. The
    #'   run halts, so no partial state reaches a skeleton file.
    #'
    #'   `$data` is unusable after an error. It MAY carry the entry's writes
    #'   and it MAY not, because the answer depends on whether the entry had
    #'   to grow the table. A write into the table it was given lands on
    #'   `$data`. A write into a grown copy does not, because the assignment
    #'   back to `$data` never runs. Discard the object and rerun the batch.
    #'
    #'   The stored descriptor shape
    #'   depends on `entry$kind`: primary entries store the
    #'   `codes/groups/combine_as/label/fn_args` quintuple, derived
    #'   entries store `list(kind = "derived", codes, from, as, label)`.
    #'   For derived entries, `batch_data` is unused -- the apply just
    #'   ORs already-existing skeleton columns under new names.
    #' @param entry A code_registry entry (as constructed by
    #'   [RegistryStudy]`$register_codes()` or
    #'   [RegistryStudy]`$register_derived_codes()`).
    #' @param batch_data Named list of data.tables from
    #'   [RegistryStudy]`$load_rawbatch()`. Ignored for derived entries.
    #' @param id_col Character. Person-ID column name.
    #' @param fingerprint Character. The xxhash64 fingerprint for `entry`
    #'   (computed by [RegistryStudy]`$code_registry_fingerprints()`).
    apply_code_entry = function(entry, batch_data, id_col, fingerprint) {
      # Assign the return value. data.table cannot grow a column-pointer
      # vector in place, so an entry that runs out of free column slots
      # writes its columns to a NEW table. Discard the return and every
      # column of that entry is lost.
      self$data <- .apply_code_entry_impl(
        self$data,
        batch_data,
        entry,
        id_col
      )

      # No per-column counts here. `$refresh_code_entry_counts()` fills
      # `$counts` in once, from the final data, and
      # `RegistryStudy$save_skeleton()` calls it before it writes either
      # file. That one site is what makes the skeleton file and the meta
      # sidecar report the same counts.
      base <- if (identical(entry$kind %||% "primary", "derived")) {
        list(
          kind  = "derived",
          codes = entry$codes,
          from  = entry$from,
          as    = entry$as,
          label = entry$label
        )
      } else {
        list(
          codes      = entry$codes,
          groups     = entry$groups,
          combine_as = entry$combine_as,
          label      = entry$label,
          fn_args    = entry$fn_args
        )
      }
      self$applied_registry[[fingerprint]] <- base
      return(invisible(self))
    },

    #' @description Recompute the per-column counts of every applied code
    #'   entry from this skeleton's current data. Call it after the last
    #'   phase runs, so the counts describe the skeleton that gets
    #'   written.
    #'
    #'   `$apply_code_entry()` records no counts.
    #'   [RegistryStudy]`$save_skeleton()` is the one site that computes
    #'   them. It calls this method before it writes the skeleton file
    #'   and the meta sidecar, so both files report the same data.
    #'
    #'   Column names come from `.entry_columns()` on each stored
    #'   descriptor, which is the prediction `$drop_code_entry()` also
    #'   uses. The method skips a predicted column that the data does not
    #'   hold.
    #' @return This `Skeleton`, invisibly.
    refresh_code_entry_counts = function() {
      for (fp in names(self$applied_registry)) {
        stored <- self$applied_registry[[fp]]
        cols <- intersect(.entry_columns(stored), names(self$data))
        self$applied_registry[[fp]]$counts <- .compute_entry_column_counts(
          self$data,
          cols
        )
      }
      return(invisible(self))
    },

    #' @description Drop every column that the registry entry with the
    #'   given fingerprint contributed to `self$data`, and clear its
    #'   descriptor from `self$applied_registry`. Columns are computed
    #'   from the stored descriptor via `.entry_columns()` -- no lookup
    #'   map, no before/after diff.
    #'
    #'   Tolerates missing columns (e.g. after a partial-state crash): the
    #'   column set is intersected with `names(self$data)` before dropping,
    #'   so the method is a safe idempotent operation.
    #' @param fingerprint Character. Fingerprint of the entry to drop.
    drop_code_entry = function(fingerprint) {
      stored <- self$applied_registry[[fingerprint]]
      if (is.null(stored)) return(invisible(self))
      cols_present <- intersect(.entry_columns(stored), names(self$data))
      if (length(cols_present)) {
        self$data[, (cols_present) := NULL]
      }
      self$applied_registry[[fingerprint]] <- NULL
      return(invisible(self))
    },

    #' @description Bring this skeleton into sync with the given code
    #'   registry (phase 2 of `$process_skeletons()`). Entries in
    #'   `stored - current` are dropped (their columns removed via
    #'   `.entry_columns()` on the stored descriptor). Entries in
    #'   `current - stored` are applied via `$apply_code_entry()`.
    #'
    #'   "Changed" entries -- same `label` but different `codes` / `groups`
    #'   / etc. -- are handled automatically without special casing: their
    #'   old fingerprint lives in `stored` (so the old descriptor's columns
    #'   get dropped) and their new fingerprint lives in `current` (so the
    #'   new entry gets freshly applied).
    #'
    #'   Rawbatches are loaded lazily via `batch_data_loader`: if no new
    #'   entries need to be applied, the loader is never called.
    #' @param current_fps Character vector of fingerprints for the current
    #'   registry, in registry order.
    #' @param registry The current `RegistryStudy$code_registry` list.
    #' @param batch_data_loader Zero-argument closure returning the
    #'   rawbatch data for this batch.
    #' @param id_col Character. Person-ID column name.
    sync_with_registry = function(current_fps, registry, batch_data_loader, id_col) {
      return(.sync_code_registry(
        self,
        current_fps = current_fps,
        registry = registry,
        batch_data_loader = batch_data_loader,
        id_col = id_col
      ))
    },

    #' @description Bring this skeleton into sync with the currently-
    #'   registered phase-3 step sequence (phase 3 of
    #'   `$process_skeletons()`).
    #'
    #'   Uses "divergence-point + rewind and replay" semantics:
    #'   1. Scan the stored step sequence (`names(self$randvars_state)` +
    #'      stored `fn_hash`s) against the current sequence
    #'      (`names(randvars_fns)` + `randvars_hashes`). Find the first
    #'      position where the name or hash differs, or where one sequence
    #'      ends.
    #'   2. Rewind: drop the stored `added_columns` of every step from the
    #'      divergence point forward, in stored order.
    #'   3. Replay: run the current steps from the divergence point
    #'      forward, in current order, recording each step's hash + new
    #'      `added_columns`.
    #'
    #'   This handles add, remove, edit, and reorder uniformly because any
    #'   of those operations changes either the name sequence or the hash
    #'   sequence, and the first mismatch point is the divergence point.
    #'   When no divergence exists, the method is a no-op and
    #'   `batch_data_loader` is never called.
    #'
    #'   A step MUST NOT change the row count. The method compares `nrow`
    #'   before and after each replayed function. It stops when the count
    #'   moves, and names the step. Row deletion belongs to the trim
    #'   registered with [RegistryStudy]`$register_trim()`, which runs on a
    #'   fresh base before the code registry.
    #' @param randvars_fns Named ordered list of phase-3 functions (from
    #'   `RegistryStudy$randvars_fns`).
    #' @param randvars_hashes Character vector parallel to `randvars_fns`
    #'   with the xxhash64 of each function's body + formals.
    #' @param batch_data_loader Zero-argument closure returning the
    #'   rawbatch data for this batch.
    #' @param config The owning `RegistryStudy` (passed as the third
    #'   argument to each randvars function).
    sync_randvars = function(randvars_fns, randvars_hashes, batch_data_loader, config) {
      return(.sync_randvars(
        self,
        randvars_fns = randvars_fns,
        randvars_hashes = randvars_hashes,
        batch_data_loader = batch_data_loader,
        config = config
      ))
    },

    #' @description Write this `Skeleton` to `skeleton_NNN.qs2` inside
    #'   `dir`. It writes ONE file and nothing else.
    #'
    #'   Call [RegistryStudy]`$save_skeleton(sk)` instead. It is the
    #'   production route, and it does two things this method does not:
    #'   it runs `$refresh_code_entry_counts()` first, so the stored
    #'   counts describe the data being written, and it writes the
    #'   `meta_%05d.qs2` sidecar. A skeleton saved through this method
    #'   alone carries stale counts and has no sidecar, so
    #'   `$skeleton_pipeline_hashes()` falls back to deserialising the
    #'   whole file and `$compute_summary()` has no per-step removal
    #'   report for the batch.
    #'
    #'   It stays public only because `$save_skeleton()` calls it across
    #'   the object boundary.
    #' @param dir Character. Destination directory.
    #' @return The full path the file was written to, invisibly.
    #' @keywords internal
    save = function(dir) {
      path <- file.path(dir, sprintf("skeleton_%05d.qs2", self$batch_number))
      qs2_write_atomic(self, path, nthreads = .safe_n_cores())
      return(invisible(path))
    },

    #' @description Print a compact summary of this skeleton.
    #' @param ... Ignored.
    print = function(...) {
      cat("<Skeleton batch ", self$batch_number, ">\n", sep = "")
      cat("  rows:             ", format(nrow(self$data), big.mark = ","), "\n", sep = "")
      cat("  cols:             ", ncol(self$data), "\n", sep = "")
      cat("  framework_hash:   ", substr(self$framework_fn_hash %||% "(none)", 1, 12), "\n", sep = "")
      cat("  trim_hash:        ", substr(self$trim_fn_hash %||% "(pre-trim)", 1, 12), "\n", sep = "")
      cat("  phase_order:      ", .format_phase_order(self$phase_order, "(none)"), "\n", sep = "")
      cat("  randvars steps:   ", length(self$randvars_state), "\n", sep = "")
      cat("  applied codes:    ", length(self$applied_registry), "\n", sep = "")
      identity_hash <- tryCatch(
        .pipeline_identity_hash(self$pipeline_identity()),
        error = function(e) "(error)"
      )
      cat("  identity_hash:    ", substr(identity_hash, 1, 12), "\n", sep = "")
      return(invisible(self))
    }
  ),
  private = list(

    .schema_version = NULL
  )
)


#' Phase 3 of `$process_skeletons()`: rewind and replay the randvars steps
#'
#' A free function for the reason `.sync_code_registry()` is one. A
#' deserialized `Skeleton` carries the method bodies of the swereg that wrote
#' it. An old `$sync_randvars()` body can hold its own replay loop, which
#' records no package versions.
#' @param sk The `Skeleton`. The other arguments are those of
#'   `Skeleton$sync_randvars()`.
#' @return `sk`, invisibly.
#' @noRd
.sync_randvars <- function(
  sk,
  randvars_fns,
  randvars_hashes,
  batch_data_loader,
  config
) {
  stored <- sk$randvars_state
  new_names <- names(randvars_fns)
  old_names <- names(stored)
  diverge_at <- .randvars_diverge_at(
    stored,
    new_names,
    old_names,
    randvars_hashes
  )
  if (is.na(diverge_at)) {
    return(invisible(sk))
  }

  # Rewind: drop stored columns of every step from diverge_at forward.
  if (diverge_at <= length(old_names)) {
    .randvars_rewind(sk, stored, old_names, diverge_at)
  }

  # Replay: run current steps from diverge_at forward.
  if (diverge_at <= length(new_names)) {
    .randvars_replay(
      sk,
      randvars_fns,
      randvars_hashes,
      batch_data_loader,
      config,
      new_names,
      diverge_at
    )
  }
  return(invisible(sk))
}

#' The first step where the stored and the current randvars sequences differ
#'
#' @return The position of the first name or hash that differs, or the
#'   first position past the end of the shorter sequence. `NA_integer_` when
#'   the two sequences match.
#' @noRd
.randvars_diverge_at <- function(stored, new_names, old_names, randvars_hashes) {
  n <- max(length(new_names), length(old_names))
  if (n == 0L) return(NA_integer_)
  for (i in seq_len(n)) {
    if (i > length(new_names) || i > length(old_names)) return(i)
    if (!identical(new_names[[i]], old_names[[i]])) return(i)
    if (!identical(
      stored[[old_names[[i]]]]$fn_hash,
      unname(randvars_hashes[[new_names[[i]]]])
    )) {
      return(i)
    }
  }
  return(NA_integer_)
}

#' Drop the stored columns of every randvars step from `diverge_at` forward
#'
#' Changes `sk$data` in place and removes the steps from
#' `sk$randvars_state`.
#' @param sk The `Skeleton`.
#' @noRd
.randvars_rewind <- function(sk, stored, old_names, diverge_at) {
  for (j in diverge_at:length(old_names)) {
    old_nm <- old_names[[j]]
    cols <- stored[[old_nm]]$added_columns
    cols_present <- intersect(cols, names(sk$data))
    if (length(cols_present)) sk$data[, (cols_present) := NULL]
    sk$randvars_state[[old_nm]] <- NULL
  }
  return(invisible(NULL))
}

#' Run the current randvars steps from `diverge_at` forward
#'
#' A step MAY change `sk$data` in place with `:=`. A step MAY also return a
#' new data.table, for example after `skeleton <- skeleton[cond]`, and
#' `sk$data` then becomes that table. Any other return value is ignored.
#' @param sk The `Skeleton`.
#' @noRd
.randvars_replay <- function(
  sk,
  randvars_fns,
  randvars_hashes,
  batch_data_loader,
  config,
  new_names,
  diverge_at
) {
  batch_data <- batch_data_loader()
  for (j in diverge_at:length(new_names)) {
    new_nm <- new_names[[j]]
    fn <- randvars_fns[[new_nm]]
    before <- copy(names(sk$data))
    nrow_before <- nrow(sk$data)
    result <- fn(sk$data, batch_data, config)
    # Directly after the call: `pkg::` loads a package at the call, and the
    # next step can load more.
    packages <- .loaded_package_versions()
    if (data.table::is.data.table(result)) {
      sk$data <- result
    }
    # Row count check, per step, after the rebind and before the
    # provenance record. `new_nm` is in hand here, so the error can
    # name the step the user has to edit. A stop here also leaves
    # `sk$randvars_state` without an entry for a step that never
    # completed.
    if (nrow(sk$data) != nrow_before) {
      stop(
        "$register_randvars(\"", new_nm, "\") changed skeleton row ",
        "count: before = ", nrow_before, ", after = ", nrow(sk$data),
        ". A randvars step MUST NOT change the row count. ",
        .row_deletion_guidance(),
        call. = FALSE
      )
    }
    sk$randvars_state[[new_nm]] <- list(
      fn_hash       = unname(randvars_hashes[[new_nm]]),
      added_columns = setdiff(names(sk$data), before),
      packages      = packages
    )
  }
  return(invisible(NULL))
}
