# RegistryStudy methods that read, write and delete the study's files on disk,
# and the skeleton manifest commit protocol that guards the skeleton dataset.

utils::globalVariables(c("BID", "i.BID"))

#' @include r6_registrystudy.R
#' @description Save rawbatch files for one group.
#' @param group Character. Group name (must be in group_names).
#' @param data data.table or named list of data.tables. A bare data.table
#'   MUST hold the ID column `id_col`, and the method stops without it. A list
#'   element without that column goes whole into every batch. Every list
#'   element MUST have a unique, non-empty name, and the method stops
#'   otherwise.
#' @param n_workers Integer. Number of parallel writers (default 1L,
#'   serial). When > 1L, slices are written concurrently via mirai
#'   daemons; the 'mirai' package must be installed. Each splittable
#'   data.table gets `BID` added in-place and is keyed on it
#'   (`setkey(dt, BID)`), so per-batch slices are O(log n) keyed
#'   lookups instead of O(n) `%in%` scans. RAM stays ~1x the input
#'   (no split materialisation).
#'
#'   An ID MAY be in more than one batch (see `$set_batches()`). Then
#'   each batch gets the rows of the IDs it holds, in input order, by one
#'   `%in%` scan per batch. That path adds no `BID` column and does not
#'   change the caller's tables. On both paths a slice has no key.
#'
#'   After `$set_matched_sets()`, each batch gets every row of a person
#'   once for each `skeleton_id` of that person in the batch. The ID column
#'   of each copy holds that `skeleton_id`. The copies of one row are adjacent,
#'   and the rows keep their input order. The ID column takes the type of
#'   `skeleton_id`. The other columns do not change. Before it writes the
#'   group, the method writes each missing `"roster"` file. A roster where
#'   every `skeleton_id` equals the person ID takes the paths above when the
#'   ID column already has the class of `skeleton_id`.
RegistryStudy$set(
  "public",
  "save_rawbatch",
  function(
    group,
    data,
    n_workers = default_n_workers("rawbatch")
  ) {
    # Validate FIRST -- before the group check, before the already-saved
    # early return, before converting. as.integer() first silently turned 2.5
    # into 2; and the "already saved" return let an invalid explicit count (or
    # a bad SWEREG_N_WORKERS_RAWBATCH) report success without ever being seen.
    n_workers <- .validate_n_workers(n_workers, "save_rawbatch()")

    if (!group %in% self$group_names) {
      stop(
        "group '",
        group,
        "' not in group_names: ",
        paste(self$group_names, collapse = ", "),
        call. = FALSE
      )
    }

    .write_roster_rawbatch(self)

    if (group %in% self$groups_saved) {
      cat(
        "Skipping '",
        group,
        "' -- all rawbatch files already exist\n",
        sep = ""
      )
      return(invisible(self))
    }

    id_col <- self$id_col
    .rawbatch_check_input(data, group, id_col, n_workers)
    n_batches_local <- self$n_batches

    # An id in two batches cannot carry one BID. That case takes the subset
    # path below. A disjoint composition keeps the BID path, so its rawbatch
    # files stay byte-identical to swereg 27.2.6.
    ids_overlap <- anyDuplicated(
      unlist(self$batch_id_list, use.names = FALSE)
    ) >
      0L
    roster <- self$matched_set_roster
    if (!is.null(roster) && !.roster_is_identity(roster, id_col, data)) {
      payload_for_batch <- .rawbatch_rekey_payload(data, roster, id_col)
    } else if (ids_overlap) {
      payload_for_batch <- .rawbatch_subset_payload(
        data,
        self$batch_id_list,
        id_col
      )
    } else {
      bid <- .rawbatch_bid_payload(
        data,
        self$batch_id_list,
        n_batches_local,
        id_col
      )
      payload_for_batch <- bid$payload_for_batch
      cleanup_caller_state <- bid$cleanup_caller_state
      on.exit(cleanup_caller_state(), add = TRUE)
    }

    # Normalize the resolved rawbatch dir to an ABSOLUTE path before building
    # outpaths: the n_workers > 1 path declares these as batchit `outputs`,
    # and batchit's atomic commit requires absolute output paths (a relative
    # `data_rawbatch_dir` would work serially but be rejected in parallel).
    # Normalizing the DIR (which exists) rather than the not-yet-written files
    # keeps both the serial and parallel branches writing to the same place.
    outpaths <- file.path(
      normalizePath(self$data_rawbatch_dir, mustWork = FALSE),
      sprintf("%05d_rawbatch_%s.qs2", seq_len(n_batches_local), group)
    )

    if (n_workers > 1L) {
      # Shape B through the ONE generic runner: the parent IS the producer
      # (payload_for_batch() materialises each slice lazily), the item is the
      # data slice itself, and .batch_stream's bounded queue is the
      # backpressure this block used to hand-roll with its own inflight
      # list. The runner allocates its own private mirai compute profile per
      # invocation (never mirai's default -- daemons(n) there would destroy
      # the caller's configuration), the per-item timeout, both-end validation
      # and loud failure all come with the runner instead of being
      # reimplemented here. The daemon loads swereg before executing, so the
      # target uses the real qs2_write_atomic() -- no hand-inlined temp+rename.
      #
      # Serial (n_workers = 1, the default) deliberately does NOT dispatch:
      # it calls qs2_write_atomic() directly in-process below (NOT
      # .rawbatch_write_worker() -- that worker's
      # .batch_where_to_write_output("rawbatch") only resolves inside an
      # active style = "staged_writer" run). No process boundary means no
      # dispatcher and no mirai requirement -- mirai stays a Suggests that
      # only a parallel save_rawbatch() needs.
      #
      # Declared-output commit (style = "staged_writer"): each item's
      # `outputs` entry names its ONE destination ("rawbatch" ->
      # outpaths[b]), aligned positionally to `ids`. The worker writes there
      # via .batch_where_to_write_output("rawbatch") instead of receiving
      # the path as an argument; batchit commits it atomically once the
      # target returns.
      ids <- sprintf("%05d_%s", seq_len(n_batches_local), group)
      .batch_stream(
        target = .batch_target("swereg", ".rawbatch_write_worker"),
        ids = ids,
        producer = function(id) {
          b <- match(id, ids)
          if (b %% 100L == 0L) {
            cat("  dispatched", b, "/", n_batches_local, "->", group, "\n")
          }
          return(list(
            slice = payload_for_batch(b),
            # One thread per daemon write: parallelism comes from the
            # daemons, matching the old inline `nthreads = 1L`.
            n_threads = 1L
          ))
        },
        outputs = lapply(seq_len(n_batches_local), function(b) {
          return(c(rawbatch = outpaths[b]))
        }),
        style = "staged_writer",
        n_workers = n_workers,
        dev_path = .swereg_dev_path(),
        # Drain-side completion reporting, matching the old block's periodic
        # "completed b / n" cats: .batch_stream calls p once per drained
        # item, and any function accepting `message` serves -- no progressr
        # session needed for a cat-style pipeline log.
        p = local({
          done <- 0L
          function(...) {
            done <<- done + 1L
            if (done %% 100L == 0L) {
              return(cat(
                "  completed",
                done,
                "/",
                n_batches_local,
                "->",
                group,
                "\n"
              ))
            }
          }
        })
      )
    } else {
      .rawbatch_write_serial(
        payload_for_batch,
        outpaths,
        self$batch_id_list,
        n_batches_local,
        group
      )
    }

    self$groups_saved <- sort(unique(c(self$groups_saved, group)))
    return(invisible(self))
  }
)

#' @description Load rawbatch files for a single batch.
#' @param batch_number Integer. 1-indexed batch number.
#' @return Named list of data.tables.
RegistryStudy$set("public", "load_rawbatch", function(batch_number) {
  .load_rawbatch_check_number(self, batch_number)

  n_threads <- data.table::getDTthreads()
  result <- list()

  for (g in self$group_names) {
    result <- .load_rawbatch_group(self, batch_number, g, n_threads, result)
  }

  if (!is.null(self$matched_set_roster)) {
    fpath <- .roster_rawbatch_path(self, batch_number)
    if (!file.exists(fpath)) {
      stop("Rawbatch file missing: ", fpath, call. = FALSE)
    }
    result[[.ROSTER_GROUP]] <- qs2_read(fpath, nthreads = n_threads)
  }

  return(result)
})

# Helpers of $load_rawbatch().

# Stops unless `batch_number` lies between 1 and `study$n_batches`.
.load_rawbatch_check_number <- function(study, batch_number) {
  if (batch_number < 1 || batch_number > study$n_batches) {
    stop(
      "batch_number must be between 1 and ",
      study$n_batches,
      " (got ",
      batch_number,
      ")",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# Returns `result` with the rawbatch file of group `g` added. A file that
# holds a list of tables adds each element under its own name. A file that
# holds one table adds it under the group name.
.load_rawbatch_group <- function(study, batch_number, g, n_threads, result) {
  fpath <- file.path(
    study$data_rawbatch_dir,
    sprintf("%05d_rawbatch_%s.qs2", batch_number, g)
  )
  if (!file.exists(fpath)) {
    stop("Rawbatch file missing: ", fpath, call. = FALSE)
  }
  obj <- qs2_read(fpath, nthreads = n_threads)

  if (is.list(obj) && !data.table::is.data.table(obj)) {
    for (nm in names(obj)) {
      result[[nm]] <- obj[[nm]]
    }
  } else {
    result[[g]] <- obj
  }
  return(result)
}

#' @description Load a skeleton file for `batch_number` as a
#'   [Skeleton] R6 object. Returns `NULL` if the file is missing
#'   (caller rebuilds from scratch). Errors if the file on disk is
#'   not a `Skeleton` R6 object (e.g. corrupted or from an
#'   incompatible version of swereg).
#' @param batch_number Integer batch index.
#' @return A [Skeleton], or `NULL` if the file is missing.
RegistryStudy$set("public", "load_skeleton", function(batch_number) {
  path <- file.path(
    self$data_skeleton_dir,
    sprintf("skeleton_%05d.qs2", as.integer(batch_number))
  )
  if (!file.exists(path)) {
    return(NULL)
  }

  # qs2_read() restores the data.table over-allocation that qs2 does not
  # keep. Without it the first `:=` inside a helper function writes to a
  # shallow copy and `obj$data` never receives the column. See the
  # "data.table over-allocation" section of `?qs2_read`. It restores 4096
  # free slots, which is `.DT_ALLOC_SPARE_SLOTS`.
  #
  # A study that needs more slots than that sets nothing. Phase 2 grows the
  # table itself: `Skeleton$apply_code_entry()` reserves the slots each
  # registry entry needs and assigns the grown table back to `$data`. The
  # count of free slots here is a performance figure, not a correctness one.
  # An `options(datatable.alloccol = ...)` call in a generator script would
  # not help either way, because a batchit worker is a separate R process and
  # does not inherit it.
  obj <- qs2_read(path)
  if (!inherits(obj, "Skeleton")) {
    stop(
      "Skeleton file is not a Skeleton R6 object: ",
      path,
      "\n",
      "Delete the file and re-run $process_skeletons() to rebuild.",
      call. = FALSE
    )
  }
  obj$check_version()
  return(obj)
})

#' @description Save a [Skeleton] to this study's skeleton directory,
#'   plus a small `meta_%05d.qs2` sidecar capturing provenance hashes
#'   and the per-batch code-check accumulator snapshot. Subsequent
#'   `$process_skeletons()` runs read the meta first and skip loading
#'   the heavy skeleton entirely when every hash still matches.
#'
#'   Skeleton is written first, then meta. A crash between the two
#'   leaves a stale meta on disk; the next run reads it, finds the
#'   hashes don't match the current pipeline, falls through to the
#'   slow path, and rewrites both.
#'
#'   This is the one site that computes the per-column code-entry
#'   counts. `sk$refresh_code_entry_counts()` runs before either
#'   file is written, so the skeleton file and the meta both carry
#'   counts that describe the data being written.
#' @param sk A [Skeleton] to persist.
#' @param framework_removals Optional `data.table` reporting what each
#'   framework step removed. `.process_one_batch()` passes the
#'   `framework_removals` attribute of the framework function's return on a
#'   rebuild. On a slow path that runs no framework, it passes the report
#'   the previous meta held. `NULL` when the caller holds no report. The
#'   table goes into the meta sidecar, which is where `$compute_summary()`
#'   reads it.
#' @return The full path the skeleton file was written to, invisibly.
RegistryStudy$set(
  "public",
  "save_skeleton",
  function(sk, framework_removals = NULL) {
    stopifnot(inherits(sk, "Skeleton"))
    sk$refresh_code_entry_counts()
    sk_path <- sk$save(self$data_skeleton_dir)
    .write_skeleton_meta(self, sk, framework_removals)
    return(invisible(sk_path))
  }
)

#' @description Delete all rawbatch files from disk.
RegistryStudy$set("public", "delete_rawbatches", function() {
  files <- list.files(
    self$data_rawbatch_dir,
    pattern = "\\d+_rawbatch_.*\\.qs2$",
    full.names = TRUE
  )
  if (length(files) > 0) {
    cat("Deleting", length(files), "rawbatch files\n")
    file.remove(files)
  }
  self$groups_saved <- character(0)
  return(invisible(self))
})

#' @description Delete all skeleton output files (and their meta
#'   sidecars, plus any cached `population_*.qs2` and
#'   `summary.qs2` artefacts) from disk.
RegistryStudy$set("public", "delete_skeletons", function() {
  files <- list.files(
    self$data_skeleton_dir,
    pattern = "^(skeleton|meta)_\\d+\\.qs2$",
    full.names = TRUE
  )
  if (length(files) > 0) {
    cat("Deleting", length(files), "skeleton/meta files\n")
    file.remove(files)
  }
  derived <- list.files(
    self$data_skeleton_dir,
    pattern = "^(population_.*|summary)\\.qs2$",
    full.names = TRUE
  )
  if (length(derived) > 0) {
    cat("Deleting", length(derived), "derived population/summary files\n")
    file.remove(derived)
  }
  return(invisible(self))
})

#' @description Delete the metadata file from disk.
RegistryStudy$set("public", "delete_meta_file", function() {
  if (file.exists(self$meta_file)) {
    cat("Deleting", self$meta_file, "\n")
    file.remove(self$meta_file)
  }
  return(invisible(self))
})

#' @description Save this study object as metadata. Captures the
#'   destination path first, then clears host-specific [CandidatePath]
#'   caches before writing, so the on-disk file never carries a resolved
#'   path from the saving host.
RegistryStudy$set("public", "save_meta", function() {
  dest <- self$meta_file # resolves dir_rawbatch before invalidation
  invalidate_candidate_paths(self)
  qs2_write_atomic(self, dest)
  cat("Saved", dest, "\n")
  return(invisible(self))
})

# Clear the skeleton commit record, on disk, before any batch is touched.
#
# This is the opening half of the commit protocol. From here until
# `.commit_skeleton_manifest()` succeeds there is, by definition, no
# trustworthy skeleton dataset -- and a kill, a crash or a failed batch
# must leave it that way. Clearing up-front is what makes that true: a
# manifest that survived an interrupted run would vouch for skeletons it
# no longer describes, which is worse than having no manifest at all.
# Do NOT gate on self$skeleton_manifest being non-NULL: callers routinely
# construct a FRESH study (whose field is NULL) and then
# $adopt_runtime_state_from(<study read from disk>), which deliberately copies
# only runtime state and NOT the manifest. The in-memory field therefore says
# nothing about what is on disk, and gating on it leaves the previous run's
# manifest in place for the whole rebuild -- defeating the protocol in exactly
# the caller it exists to protect.
#
# Read-modify-write the ON-DISK study rather than calling $save_meta(), which
# serialises the whole in-memory object. At this point that object may be LESS
# complete than the file: a caller that had not adopted runtime state would
# overwrite a good registrystudy.qs2 with an empty one, turning a no-op run
# into data loss. Deleting one field from the file cannot clobber anything,
# and skipping the write when there is nothing to clear keeps a first run from
# creating a meta file before set_ids() has ever populated one.
RegistryStudy$set("private", ".invalidate_skeleton_manifest", function() {
  self$skeleton_manifest <- NULL
  path <- self$meta_file
  if (!file.exists(path)) {
    return(invisible(NULL))
  }
  on_disk <- qs2_read(path)
  if (is.null(on_disk$skeleton_manifest)) {
    return(invisible(NULL))
  }
  on_disk$skeleton_manifest <- NULL
  invalidate_candidate_paths(on_disk)
  qs2_write_atomic(on_disk, path)
  cat("Cleared the previous skeleton manifest\n")
  return(invisible(NULL))
})

# Commit the skeleton manifest, but only if the dataset on disk earns it.
#
# Four ways to fail, each of which would otherwise let s1 run for 14 hours
# on data that cannot support it:
#   * unreadable provenance        -> no sidecar and the skeleton itself is
#                                     not a Skeleton object. NOTE this checks
#                                     the SIDECARS, not the skeletons: the
#                                     meta fast path in
#                                     $skeleton_pipeline_hashes() trusts a
#                                     readable sidecar without opening the
#                                     skeleton beside it. Opening 2,194
#                                     skeletons would mean reading GBs on
#                                     every run. The residual hole is a
#                                     skeleton replaced while its old sidecar
#                                     survives -- both writes are atomic
#                                     (qs2_write_atomic), so neither can be
#                                     torn, but they are separate writes and
#                                     a crash between them leaves a new
#                                     skeleton with a stale sidecar. Closing
#                                     that needs the pair written as one unit.
#   * >1 distinct pipeline hash    -> interrupted replay: a MIX of old and
#                                     new skeletons
#   * hash != study's current hash -> uniformly OBSOLETE. Internal agreement
#                                     is not currency; without this the
#                                     dataset looks perfect and is simply
#                                     out of date.
#   * batch IDs != seq_len(n)      -> incomplete. A count alone cannot tell
#                                     1..N from 2..N+1, and a *first* build
#                                     interrupted at batch 272 leaves 272
#                                     mutually-consistent skeletons that a
#                                     hash-only check waves through.
#
# `full_run` distinguishes "process everything" from a deliberate subset
# (`batches = 1:10`). It does NOT change what is validated -- that is always
# the whole directory, because that is what s1 reads, so a subset run still
# commits when the resulting dataset validates. It changes only what happens
# on FAILURE: a full run raises (otherwise the caller's file-count gate
# reports success for a dataset nothing will accept), a subset returns
# quietly, since a subset cannot be expected to complete the dataset.
RegistryStudy$set("private", ".commit_skeleton_manifest", function(full_run) {
  ph <- self$skeleton_pipeline_hashes()
  current <- self$pipeline_identity()

  fail <- function(msg) {
    # No write here, deliberately. .invalidate_skeleton_manifest() already
    # cleared the manifest ON DISK before any work started, so the file is
    # already in exactly the state this failure wants. Calling $save_meta()
    # would serialise the whole in-memory study over it -- the same clobber
    # hazard the surgical invalidation exists to avoid, on the one path where
    # the in-memory object is least trustworthy.
    self$skeleton_manifest <- NULL
    if (full_run) {
      stop(
        "Refusing to commit a skeleton manifest: ",
        msg,
        "\nThe skeleton dataset is NOT usable by s1. Re-run ",
        "$process_skeletons() to completion.",
        call. = FALSE
      )
    }
    cat(sprintf("Skeleton manifest NOT committed: %s\n", msg))
    return(invisible(NULL))
  }

  if (nrow(ph) == 0L) {
    return(fail("no skeleton files found"))
  }
  n_bad <- sum(is.na(ph$identity_hash))
  if (n_bad > 0L) {
    return(fail(sprintf(
      "%d of %d skeleton files are unreadable or are not Skeleton objects",
      n_bad,
      nrow(ph)
    )))
  }
  hashes <- sort(table(ph$identity_hash), decreasing = TRUE)
  if (length(hashes) > 1L) {
    return(fail(sprintf(
      "%d distinct pipeline identities across %d batches (%s) -- the run did not replay every batch",
      length(hashes),
      nrow(ph),
      paste(
        sprintf("%s x%d", names(hashes), as.integer(hashes)),
        collapse = ", "
      )
    )))
  }
  # Compare the identities COMPONENT BY COMPONENT and name the one that
  # differs. Two opaque digests told a reader only that something moved, and
  # the reader could not tell a real code change from a representation
  # difference. On 2026-09-21 a 9h40m run was rejected here because the code
  # fingerprints were compared in stored order on one side and registration
  # order on the other; `.pipeline_identity()` now sorts them.
  differing <- .first_identity_difference(ph$identity[[1]], current)
  if (!is.null(differing)) {
    return(fail(sprintf(
      paste0(
        "the skeletons are internally consistent but do not match the ",
        "study's current pipeline. %s"
      ),
      .describe_identity_difference(differing, ph$identity[[1]], current)
    )))
  }
  n_expected <- self$expected_skeleton_file_count
  expected_ids <- seq_len(n_expected)
  found_ids <- sort(ph$batch)
  if (!identical(as.integer(found_ids), as.integer(expected_ids))) {
    missing <- setdiff(expected_ids, found_ids)
    extra <- setdiff(found_ids, expected_ids)
    return(fail(sprintf(
      "batch inventory is wrong: found %d, expected %d (%d missing, %d unexpected)",
      length(found_ids),
      n_expected,
      length(missing),
      length(extra)
    )))
  }

  data.table::setorder(ph, batch)
  self$skeleton_manifest <- list(
    # 2L in swereg 26.11.0: `pipeline_hash` became `identity_hash` and
    # `pipeline_identity` was added. A consumer reading v1 keys off a v2
    # manifest gets NULL, so the version has to move with the schema.
    manifest_version = 2L,
    committed_at = Sys.time(),
    swereg_version = as.character(utils::packageVersion("swereg")),
    n_batches = nrow(ph),
    batches = as.integer(ph$batch),
    identity_hash = ph$identity_hash[[1]],
    pipeline_identity = current,
    # Identity of this GENERATION of the data, not of the code that made it.
    # identity_hash is derived from function hashes, so rebuilding from
    # changed raw data with unchanged code leaves it identical; built_at
    # moves on every save. Batch IDs and per-batch timestamps are kept
    # associated and numeric -- collapsing them to a sorted set of strings
    # would drop exactly the multiplicity and precision that make this an
    # identity.
    identity = digest::digest(
      list(
        batch = as.integer(ph$batch),
        identity_hash = ph$identity_hash,
        built_at = as.numeric(ph$saved_at)
      ),
      algo = "xxhash64"
    )
  )
  self$save_meta()
  cat(sprintf(
    "Skeleton manifest committed: %d batches, pipeline %s, identity %s\n",
    nrow(ph),
    ph$identity_hash[[1]],
    self$skeleton_manifest$identity
  ))
  return(invisible(NULL))
})

# The digest that identifies a batch composition. A study with no batch has no
# composition to protect, so it gets NULL, the value a 27.2.6 study holds.
#
# A roster is part of the composition: the same batch ids with another roster
# give other rawbatch rows. Without a roster the digest is that of
# `batch_id_list` alone, as in phase 1. The roster tables go in as plain lists,
# so a key or an index on them does not move the digest.
.batch_composition_digest <- function(batch_id_list, roster_by_batch = NULL) {
  if (length(batch_id_list) == 0L) {
    return(NULL)
  }
  if (is.null(roster_by_batch)) {
    return(digest::digest(batch_id_list))
  }
  return(digest::digest(list(
    batch_id_list,
    lapply(roster_by_batch, as.list)
  )))
}

# Set the batch composition of `study`, after the guard. $set_batches() and
# $set_matched_sets() share it. `roster_by_batch` is NULL for $set_batches(),
# which removes any roster.
.set_batch_composition <- function(study, batches, roster_by_batch, caller) {
  batch_id_list <- batches
  names(batch_id_list) <- as.character(seq_along(batch_id_list))
  study$batch_composition_digest <- .guard_batch_composition(
    study,
    batch_id_list,
    caller,
    roster_by_batch
  )

  study$n_ids <- as.integer(
    data.table::uniqueN(unlist(batch_id_list, use.names = FALSE))
  )
  study$n_batches <- as.integer(length(batch_id_list))
  study$batch_id_list <- batch_id_list
  study$matched_set_roster <- roster_by_batch
  study$batch_composition_source <- caller

  study$groups_saved <- .detect_rawbatch_groups(
    study$data_rawbatch_dir,
    study$group_names,
    study$n_batches
  )
  return(invisible(study))
}

# Return the digest to record for `batch_id_list`, or stop.
#
# The rawbatch and skeleton files on disk belong to the composition that wrote
# them, file by file: batch 3 holds the ids batch 3 held then. A new composition
# would read those files under the wrong ids, so it stops while any of them
# remains. The skeletons count as well as the rawbatches, because
# $delete_rawbatches() leaves the skeletons behind.
#
# A fresh study holds no digest. While files are on disk, it compares with the
# digest of the study in its meta file, `registrystudy.qs2`. A meta file saved
# by swereg 27.2.6 or earlier holds no digest, so the guard takes the digest of
# its composition, as $adopt_runtime_state_from() does. With files on disk and
# no composition in a meta file, the guard stops and names the files.
.guard_batch_composition <- function(
  study,
  batch_id_list,
  caller,
  roster_by_batch = NULL
) {
  new_digest <- .batch_composition_digest(batch_id_list, roster_by_batch)
  rawbatch <- list.files(
    study$data_rawbatch_dir,
    pattern = "^\\d+_rawbatch_.*\\.qs2$"
  )
  skeleton <- study$skeleton_files
  if (length(rawbatch) == 0L && length(skeleton) == 0L) {
    return(new_digest)
  }
  recorded <- study$batch_composition_digest %||%
    .meta_file_composition_digest(study)
  if (is.null(recorded)) {
    files <- c(rawbatch, basename(skeleton))
    stop(
      caller,
      ": the study records no batch composition, and its meta file ",
      study$meta_file,
      " holds none, but ",
      length(files),
      " rawbatch or skeleton files are on disk: ",
      paste(utils::head(files, 10L), collapse = ", "),
      if (length(files) > 10L) ", ...",
      ". Delete them with $delete_rawbatches() and $delete_skeletons() ",
      "first, or adopt the study that wrote them with ",
      "$adopt_runtime_state_from().",
      call. = FALSE
    )
  }
  if (identical(recorded, new_digest)) {
    return(new_digest)
  }
  stop(
    caller,
    ": the new batch composition differs from the one that wrote the ",
    length(rawbatch),
    " rawbatch and ",
    length(skeleton),
    " skeleton files on disk. Delete them with $delete_rawbatches() and ",
    "$delete_skeletons() first, or keep the recorded composition.",
    call. = FALSE
  )
}

# The composition digest of the study in the meta file of `study`. It is NULL
# when the file is absent, cannot be read or holds no composition.
.meta_file_composition_digest <- function(study) {
  path <- tryCatch(study$meta_file, error = function(e) NA_character_)
  if (is.na(path) || !file.exists(path)) {
    return(NULL)
  }
  saved <- tryCatch(qs2_read(path), error = function(e) NULL)
  if (!inherits(saved, "RegistryStudy")) {
    return(NULL)
  }
  return(
    saved$batch_composition_digest %||%
      .batch_composition_digest(saved$batch_id_list, saved$matched_set_roster)
  )
}

# The refusals of $save_rawbatch() that depend on the input tables and on the
# worker count.
.rawbatch_check_input <- function(data, group, id_col, n_workers) {
  # A bare data.table is split by person, so it MUST hold the ID column.
  # Every path stops without it. A list element without the column goes
  # whole into every batch.
  if (data.table::is.data.table(data) && !id_col %in% names(data)) {
    stop(
      "save_rawbatch(): the data.table of group '",
      group,
      "' has no column `",
      id_col,
      "`. Add the person ID, or pass the table as an element of a list.",
      call. = FALSE
    )
  }
  # The list paths loop over names(data), so an unnamed, empty, NA or repeated
  # name would write NULL in place of a table. Refuse it before any file.
  # any() of the four tests replaces a `||` chain: each test is defined on
  # NULL, so the result is the same, and the cyclomatic complexity of this
  # function stays under the CI limit of 15.
  if (!data.table::is.data.table(data) && is.list(data)) {
    nms <- names(data)
    if (any(is.null(nms), anyNA(nms), !nzchar(nms), anyDuplicated(nms) > 0L)) {
      stop(
        "save_rawbatch(): the list of group '",
        group,
        "' MUST give every element a unique, non-empty name. ",
        "An unnamed element would be written as NULL.",
        call. = FALSE
      )
    }
  }
  if (n_workers > 1L && !requireNamespace("mirai", quietly = TRUE)) {
    stop(
      "save_rawbatch(n_workers > 1) requires the 'mirai' package",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# Annotate a splittable data.table with BID and key it on BID. TRUE when `dt`
# is splittable. Both modifications are in-place; peak RAM stays ~1x the table.
.rawbatch_prepare_bid <- function(dt, id_to_batch, id_col) {
  if (!(data.table::is.data.table(dt) && id_col %in% names(dt))) {
    return(FALSE)
  }
  dt[id_to_batch, on = id_col, BID := i.BID]
  data.table::setkey(dt, BID)
  return(TRUE)
}

# The payload function of $save_rawbatch() on the BID path, and the function
# that removes BID from the caller's tables. The caller registers the second
# with on.exit().
.rawbatch_bid_payload <- function(data, batch_id_list, n_batches, id_col) {
  id_to_batch <- data.table::data.table(
    .id_ = unlist(batch_id_list, use.names = FALSE),
    BID = rep.int(seq_len(n_batches), lengths(batch_id_list))
  )
  data.table::setnames(id_to_batch, ".id_", id_col)
  data.table::setkeyv(id_to_batch, id_col)

  if (data.table::is.data.table(data)) {
    prepared <- .rawbatch_prepare_bid(data, id_to_batch, id_col)
    return(.rawbatch_bid_payload_table(data, prepared))
  }
  prepared <- vapply(
    data,
    .rawbatch_prepare_bid,
    logical(1),
    id_to_batch = id_to_batch,
    id_col = id_col
  )
  return(.rawbatch_bid_payload_list(data, prepared))
}

# The two functions of .rawbatch_bid_payload() for a bare data.table.
.rawbatch_bid_payload_table <- function(data, prepared) {
  payload_for_batch <- function(b) {
    sl <- data[.(b), nomatch = NULL]
    if (prepared) {
      sl[, BID := NULL]
    }
    return(sl)
  }
  cleanup_caller_state <- function() {
    if (prepared && "BID" %in% names(data)) return(data[, BID := NULL])
  }
  return(list(
    payload_for_batch = payload_for_batch,
    cleanup_caller_state = cleanup_caller_state
  ))
}

# The two functions of .rawbatch_bid_payload() for a list.
.rawbatch_bid_payload_list <- function(data, prepared) {
  payload_for_batch <- function(b) {
    out <- vector("list", length(data))
    names(out) <- names(data)
    for (nm in names(data)) {
      if (prepared[[nm]]) {
        sl <- data[[nm]][.(b), nomatch = NULL]
        sl[, BID := NULL]
        out[[nm]] <- sl
      } else {
        out[[nm]] <- data[[nm]]
      }
    }
    return(out)
  }
  cleanup_caller_state <- function() {
    for (nm in names(data)) {
      if (prepared[[nm]] && "BID" %in% names(data[[nm]])) {
        data[[nm]][, BID := NULL]
      }
    }
    return(invisible(NULL))
  }
  return(list(
    payload_for_batch = payload_for_batch,
    cleanup_caller_state = cleanup_caller_state
  ))
}

# The serial write of $save_rawbatch(): one file per batch, in this process.
.rawbatch_write_serial <- function(
  payload_for_batch,
  outpaths,
  batch_id_list,
  n_batches,
  group
) {
  n_threads <- .safe_n_cores()
  for (b in seq_len(n_batches)) {
    qs2_write_atomic(
      payload_for_batch(b),
      outpaths[b],
      nthreads = n_threads
    )
    cat(
      "  batch",
      b,
      "/",
      n_batches,
      "(",
      length(batch_id_list[[b]]),
      "IDs) ->",
      group,
      "\n"
    )
  }
  return(invisible(NULL))
}

# The payload function of $save_rawbatch() when an id is in more than one
# batch. Batch b gets the rows whose `id_col` is in batch b, in their input
# order and with their column types. A list element without `id_col` goes whole
# into every batch, as on the BID path. A slice has no key and no index, as a
# slice of the BID path has none. The caller's tables are not changed.
.rawbatch_subset_payload <- function(data, batch_id_list, id_col) {
  slice <- function(dt, b) {
    if (!(data.table::is.data.table(dt) && id_col %in% names(dt))) {
      return(dt)
    }
    # A bare symbol in `i` is read from this frame, never from a column, so
    # a column named `keep` or `b` cannot change the subset.
    keep <- dt[[id_col]] %in% batch_id_list[[b]]
    out <- dt[keep]
    data.table::setkeyv(out, NULL)
    data.table::setindexv(out, NULL)
    return(out)
  }
  if (data.table::is.data.table(data)) {
    return(function(b) {
      return(slice(data, b))
    })
  }
  return(function(b) {
    out <- vector("list", length(data))
    names(out) <- names(data)
    for (nm in names(data)) {
      out[[nm]] <- slice(data[[nm]], b)
    }
    return(out)
  })
}

# The rawbatch group that holds the roster rows of each batch, after
# $set_matched_sets(). No name in `group_names` may take it.
.ROSTER_GROUP <- "roster"

.roster_rawbatch_path <- function(study, batch_number) {
  return(file.path(
    normalizePath(study$data_rawbatch_dir, mustWork = FALSE),
    sprintf("%05d_rawbatch_%s.qs2", as.integer(batch_number), .ROSTER_GROUP)
  ))
}

# Write the "roster" rawbatch file of each batch that has none. The guard keeps
# the composition fixed while any rawbatch file is on disk, so a file that is
# there already holds the current roster rows.
.write_roster_rawbatch <- function(study) {
  roster_by_batch <- study$matched_set_roster
  for (b in seq_along(roster_by_batch)) {
    path <- .roster_rawbatch_path(study, b)
    if (!file.exists(path)) {
      qs2_write_atomic(roster_by_batch[[b]], path)
    }
  }
  return(invisible(NULL))
}

# Check a matched-set roster and pack its sets into batches. Returns one
# data.table per batch: the roster rows of that batch, in roster row order.
.pack_matched_sets <- function(roster, sets_per_batch, id_col, group_names) {
  .pack_check_roster(roster, id_col, group_names)
  .pack_check_sets_per_batch(sets_per_batch)
  .pack_check_one_person(roster, id_col)

  # Whole sets, in order of first appearance, `sets_per_batch` per batch.
  sets <- unique(roster[["set_id"]])
  set_batch <- ceiling(seq_along(sets) / sets_per_batch)
  row_batch <- set_batch[match(roster[["set_id"]], sets)]
  .pack_check_batch_repeats(roster, row_batch)

  rows <- split(seq_len(nrow(roster)), row_batch)
  out <- lapply(rows, function(i) {
    return(roster[i])
  })
  names(out) <- as.character(seq_along(out))
  return(out)
}

# Stop with the message of `$set_matched_sets()`.
.pack_fail <- function(...) {
  stop("set_matched_sets(): ", ..., call. = FALSE)
}

# Stop unless `roster` is a data.table with rows, the columns of a roster and
# no NA in its key columns, and `group_names` leaves the roster group free.
.pack_check_roster <- function(roster, id_col, group_names) {
  if (.ROSTER_GROUP %in% group_names) {
    .pack_fail(
      "`group_names` holds \"",
      .ROSTER_GROUP,
      "\", the rawbatch group that the roster rows use. Rename that group."
    )
  }
  if (!data.table::is.data.table(roster) || nrow(roster) == 0L) {
    .pack_fail("`roster` must be a data.table with at least one row.")
  }
  required <- c(id_col, "set_id", "role", "skeleton_id")
  absent <- setdiff(required, names(roster))
  if (length(absent) > 0L) {
    .pack_fail("`roster` has no column ", paste(absent, collapse = ", "), ".")
  }
  if (!is.character(roster[["role"]])) {
    .pack_fail("the `role` column must be character.")
  }
  for (col in c(id_col, "set_id", "skeleton_id")) {
    if (anyNA(roster[[col]])) {
      .pack_fail("the `", col, "` column holds NA.")
    }
  }
  return(invisible(NULL))
}

# Stop unless `sets_per_batch` is one positive whole number.
.pack_check_sets_per_batch <- function(sets_per_batch) {
  if (.pack_bad_sets_per_batch(sets_per_batch)) {
    .pack_fail("`sets_per_batch` must be one positive whole number.")
  }
  return(invisible(NULL))
}

# TRUE unless `sets_per_batch` is one positive whole number. The checks run in
# order and stop at the first TRUE.
.pack_bad_sets_per_batch <- function(sets_per_batch) {
  return(
    !is.numeric(sets_per_batch) ||
      length(sets_per_batch) != 1L ||
      is.na(sets_per_batch) ||
      sets_per_batch < 1 ||
      sets_per_batch != round(sets_per_batch)
  )
}

# Stop when one skeleton_id of `roster` maps to more than one person.
.pack_check_one_person <- function(roster, id_col) {
  pairs <- unique(data.table::data.table(
    skeleton_id = roster[["skeleton_id"]],
    id = roster[[id_col]]
  ))
  dup <- anyDuplicated(pairs[["skeleton_id"]])
  if (dup > 0L) {
    .pack_fail(
      "skeleton_id ",
      pairs[["skeleton_id"]][dup],
      " maps to more than one ",
      id_col,
      ". One skeleton_id MUST map to one person."
    )
  }
  return(invisible(NULL))
}

# Stop when a skeleton_id of `roster` repeats within one batch of `row_batch`.
.pack_check_batch_repeats <- function(roster, row_batch) {
  dup <- anyDuplicated(data.table::data.table(
    batch = row_batch,
    skeleton_id = roster[["skeleton_id"]]
  ))
  if (dup > 0L) {
    .pack_fail(
      "skeleton_id ",
      roster[["skeleton_id"]][dup],
      " is in batch ",
      row_batch[dup],
      " more than once. A skeleton_id MAY repeat across batches, not ",
      "within one."
    )
  }
  return(invisible(NULL))
}

# TRUE when every skeleton_id equals its person ID, and the ID column of every
# table of `data` has the class of skeleton_id. Re-keying then changes nothing,
# and $save_rawbatch() takes the path that $set_batches() takes. A class that
# differs takes the re-key path, so the ID column takes the class of
# skeleton_id with an identity roster too.
.roster_is_identity <- function(roster_by_batch, id_col, data = NULL) {
  sid_class <- NULL
  for (r in roster_by_batch) {
    if (!all(r[["skeleton_id"]] == r[[id_col]])) {
      return(FALSE)
    }
    sid_class <- class(r[["skeleton_id"]])
  }
  tables <- if (data.table::is.data.table(data)) list(data) else data
  for (dt in tables) {
    has_id <- data.table::is.data.table(dt) && id_col %in% names(dt)
    if (has_id && !identical(class(dt[[id_col]]), sid_class)) {
      return(FALSE)
    }
  }
  return(TRUE)
}

# The payload function of $save_rawbatch() after $set_matched_sets(). Batch b
# gets each row of a person once per skeleton_id of that person in batch b,
# with `id_col` set to the skeleton_id. The copies of one row are adjacent and
# follow the roster row order. The rows keep their input order. A list element
# without `id_col` goes whole into every batch. The caller's tables are not
# changed.
.rawbatch_rekey_payload <- function(data, roster_by_batch, id_col) {
  rekey <- function(dt, b) {
    if (!(data.table::is.data.table(dt) && id_col %in% names(dt))) {
      return(dt)
    }
    r <- roster_by_batch[[b]]
    ids <- unique(r[[id_col]])
    grp <- match(r[[id_col]], ids)
    n_per_id <- tabulate(grp, nbins = length(ids))
    # The skeleton_ids grouped by person. order() is stable, so each group
    # keeps the roster row order.
    sid_by_id <- r[["skeleton_id"]][order(grp)]
    first <- cumsum(n_per_id) - n_per_id + 1L

    g <- match(dt[[id_col]], ids)
    row <- which(!is.na(g))
    g <- g[row]
    times <- n_per_id[g]
    # A bare symbol in `i` is read from this frame, never from a column.
    idx <- rep.int(row, times)
    out <- dt[idx]
    data.table::set(
      out,
      j = id_col,
      value = sid_by_id[sequence(times, from = first[g])]
    )
    return(out)
  }
  if (data.table::is.data.table(data)) {
    return(function(b) {
      return(rekey(data, b))
    })
  }
  return(function(b) {
    out <- vector("list", length(data))
    names(out) <- names(data)
    for (nm in names(data)) {
      out[[nm]] <- rekey(data[[nm]], b)
    }
    return(out)
  })
}
