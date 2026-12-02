# Path resolution (first_existing_path / invalidate_candidate_paths) lives in
# R/path_resolution.R. Directory candidate state is held inside CandidatePath
# instances -- see R/r6_candidate_path.R.

# Bumped to 7L in swereg 26.11.0. An R6 object serializes its METHODS as well
# as its data, so a `registrystudy.qs2` written by an older swereg hands
# `registrystudy_load()` an object running that swereg's method bodies --
# including the order-sensitive consistency check this release replaces, and
# without `$pipeline_identity()` at all. A stale object would therefore reject
# exactly the stores this release exists to accept. The version gate refuses it
# with a migration message instead.
.REGISTRY_STUDY_SCHEMA_VERSION <- 7L

# =============================================================================
# RegistryStudy R6 Class
# =============================================================================
# Unified class managing the full skeleton pipeline lifecycle:
#   - Batch configuration
#   - Runtime state
#   - Declarative code registry (register_codes)
#   - Batch processing with parallel support
#
# Directory layout: the constructor takes data_rawbatch_dir and data_skeleton_dir
# as candidate paths. Each is the exact directory for rawbatch or skeleton files.
# The first existing candidate is used; if only one candidate is given and it
# does not exist, it is created.
#
# Directory resolution is portable across machines: the constructor stores
# candidate paths, and active bindings lazily resolve to the first existing
# directory. Resolved paths are cached but auto-invalidated when the cached
# path no longer exists.
#
# Code registry: each register_codes() call declares codes, the function to
# apply them, which data groups to use, and optional prefixing/combining.
# =============================================================================

#' RegistryStudy: Unified R6 class for skeleton pipeline
#'
#' Manages the full skeleton pipeline lifecycle: portable batch
#' directories, batch splitting, raw registry loading, the declarative
#' code registry, and the orchestrated per-batch processing
#' (framework -> trim -> codes -> randvars) that produces one [Skeleton]
#' file per batch with incremental invalidation.
#'
#' @section Portable Directory Resolution:
#' Directories are stored as candidate path vectors and resolved lazily via
#' [CandidatePath] active bindings. The first existing directory wins and is
#' cached. If the cached path becomes invalid (e.g. after moving to a
#' different machine), the binding automatically re-resolves from the
#' candidate list.
#'
#' @section Per-batch pipeline:
#' `$process_skeletons()` runs four phases per batch, with per-phase
#' incremental invalidation so editing one step only re-runs what it
#' affects:
#' \describe{
#'   \item{Phase 1 -- framework}{A single user function registered via
#'     `$register_framework(fn)`, signature `(batch_data, config)`, returns
#'     a fresh base `data.table` (time grid + structural censoring).
#'     Full rebuild on `body(fn)` / `formals(fn)` hash change.}
#'   \item{Phase 1b -- trim}{At most one user function registered via
#'     `$register_trim(fn)`, signature `(skeleton, batch_data, config)`,
#'     returning a `data.table`. It is the one declared place in the
#'     pipeline that MAY delete skeleton rows. It runs immediately after
#'     the framework and before the code registry, so every code entry
#'     sees the final row set. A change to the registered trim rebuilds
#'     the base, because a deletion cannot be rewound. It runs only on a
#'     rebuild, so it always reads a fresh base.}
#'   \item{Phase 2 -- codes}{The declarative code registry, built via
#'     `$register_codes()` (primary) and `$register_derived_codes()`
#'     (derived). Per-entry fingerprint diff: entries no longer present
#'     are dropped, new or modified entries are freshly applied. Derived
#'     entry fingerprints fold in their upstream primary fingerprints so
#'     upstream behavior edits cascade correctly.}
#'   \item{Phase 3 -- randvars}{An ordered named list of user functions
#'     registered via `$register_randvars(name, fn)`, each signature
#'     `(skeleton, batch_data, config)`. Divergence-point rewind-and-replay
#'     invalidation: the first step whose name or hash differs from the
#'     stored sequence triggers a drop of its columns and replay of it plus
#'     everything downstream of it. Add/remove/edit/reorder all handled
#'     uniformly.}
#' }
#' Phase 2 runs BEFORE phase 3, so a phase-3 step MAY read a phase-2
#' column. `$randvars_hashes()` folds the code registry fingerprints into
#' every step's hash, so a registry edit replays every step against the
#' new columns. See the [Skeleton] class for the on-disk provenance
#' format.
#'
#' The order is recorded on each [Skeleton] as `phase_order`. A skeleton
#' written under the old order carries `NULL` there, and
#' `$process_skeletons()` rebuilds it once.
#'
#' Only phase 1b may delete rows. A phase-3 step that filters rows breaks
#' the rewind-and-replay contract, because rewind drops columns and cannot
#' restore rows. Move any such filter into `$register_trim()`.
#'
#' @section Code Registry:
#' Primary entries are registered via `$register_codes()`, which declares
#' codes, the function to apply them (e.g. `add_diagnoses`, `add_cods`),
#' which rawbatch groups to use, and optional prefixing/combining.
#' Derived entries are registered via `$register_derived_codes()` and
#' OR together already-existing skeleton columns from upstream primary
#' entries -- useful when the combined column needs to draw from
#' registrations that use DIFFERENT `fn`s (something `combine_as` can't
#' express because it re-runs the same `fn` on rbound data).
#'
#' @examples
#' \dontrun{
#' study <- RegistryStudy$new(
#'   data_rawbatch_dir = c("/linux/.../rawbatch/", "C:/win/.../rawbatch/"),
#'   data_skeleton_dir = c("/linux/.../skeleton/", "C:/win/.../skeleton/"),
#'   data_raw_dir      = c("/linux/.../raw/",      "C:/win/.../raw/"),
#'   group_names = c("lmed", "inpatient", "outpatient", "cancer", "dors")
#' )
#'
#' # Phase 1: framework (structural time grid + censoring)
#' study$register_framework(my_framework_fn)
#'
#' # Phase 1b: trim (the only place rows may be deleted)
#' study$register_trim(my_trim_fn)
#'
#' # Phase 2: codes. Primary entries first, derived entries after.
#' study$register_codes(
#'   codes      = list(e11 = c("E11"), vte = c("I26", "I80")),
#'   fn         = swereg::add_diagnoses,
#'   groups     = list(ov = "outpatient", sv = "inpatient"),
#'   combine_as = "os"
#' )
#' study$register_codes(
#'   codes   = list(e11 = c("E11"), vte = c("I26", "I80")),
#'   fn      = swereg::add_cods,
#'   fn_args = list(cod_type = "underlying"),
#'   groups  = list(dorsu = "dors")
#' )
#' study$register_codes(
#'   codes   = list(e11 = c("E11"), vte = c("I26", "I80")),
#'   fn      = swereg::add_cods,
#'   fn_args = list(cod_type = "multiple"),
#'   groups  = list(dorsm = "dors")
#' )
#' # Build osd_e11 = os_e11 | dorsu_e11 | dorsm_e11 (same codes list
#' # shared by reference so an edit in one place cascades to all four)
#' study$register_derived_codes(
#'   codes = list(e11 = c("E11"), vte = c("I26", "I80")),
#'   from  = c("os", "dorsu", "dorsm"),
#'   as    = "osd"
#' )
#'
#' # Phase 3: randvars (ordered user steps; order = execution order).
#' # They run after the code registry, so they may read its columns.
#' study$register_randvars("demographics", my_demographics_fn)
#' study$register_randvars("exposure",     my_exposure_fn)
#'
#' study$set_ids(ids)
#' study$save_rawbatch("lmed", lmed_data)
#' study$describe_codes()
#' study$process_skeletons(n_workers = 4L)
#'
#' # Per-batch provenance and cross-batch consistency check
#' sk <- study$load_skeleton(1L)
#' identical(sk$pipeline_identity(), study$pipeline_identity())  # FALSE => stale
#' study$assert_skeletons_consistent()          # errors on mixed state
#' }
#'
#' @seealso [Skeleton] for the per-batch on-disk format and provenance
#'   fields; [CandidatePath] for the multi-host directory resolution
#'   mechanism; [add_diagnoses], [add_cods], [add_rx] for common `fn`
#'   choices in `$register_codes()`.
#' @family skeleton_pipeline
#' @keywords internal
#' @export
RegistryStudy <- R6::R6Class(
  "RegistryStudy",
  public = list(
    # --- Config fields (set at construction, rarely changed) ---

    #' @field group_names Character vector. Names of rawbatch groups.
    group_names = NULL,

    #' @field batch_size Integer. Number of IDs per batch.
    batch_size = NULL,

    #' @field seed Integer. Shuffle seed for reproducibility.
    seed = NULL,

    #' @field id_col Character. Person ID column name.
    id_col = NULL,

    # --- Runtime state ---

    #' @field n_ids Integer. The number of distinct IDs across all batches.
    #'   After `$set_matched_sets()` these are skeleton IDs, so a person
    #'   with two memberships counts twice.
    n_ids = NULL,

    #' @field n_batches Integer. Number of batches.
    n_batches = NULL,

    #' @field batch_id_list List of ID vectors, one per batch.
    batch_id_list = NULL,

    #' @field batch_composition_digest Character or NULL. The
    #'   `digest::digest()` of `batch_id_list`, and of `matched_set_roster`
    #'   when it is set. `$set_ids()`, `$set_batches()` and
    #'   `$set_matched_sets()` set it. A study saved by swereg 27.2.6 or
    #'   earlier has none.
    batch_composition_digest = NULL,

    #' @field batch_composition_source Character or NULL. The method that
    #'   set the batch composition: `"set_ids()"`, `"set_batches()"` or
    #'   `"set_matched_sets()"`. A study saved by swereg 27.3.8 or earlier
    #'   has none.
    batch_composition_source = NULL,

    #' @field matched_set_roster List of data.tables, one per batch, or
    #'   NULL. Each holds the roster rows of that batch, in roster row
    #'   order. `$set_matched_sets()` sets it. `$set_ids()` and
    #'   `$set_batches()` set it to NULL.
    matched_set_roster = NULL,

    #' @field groups_saved Character vector of rawbatch groups saved to disk.
    groups_saved = NULL,

    # --- Code registry ---

    #' @field code_registry List of code registration entries, appended
    #'   to by `$register_codes()` and `$register_derived_codes()`.
    #'   Primary entries (from `$register_codes()`) are plain lists
    #'   with: `codes, fn, fn_args, groups, combine_as, label`. Derived
    #'   entries (from `$register_derived_codes()`) are tagged with
    #'   `kind = "derived"` and hold `codes, from, as, label` instead
    #'   -- no `fn`, no `groups`, no raw data access. The dispatcher
    #'   `.apply_code_entry_impl()` branches on the entry's `kind`
    #'   field, defaulting to `"primary"` when absent.
    code_registry = NULL,

    #' @field created_at POSIXct. Timestamp when this study was created.
    created_at = NULL,

    # --- Directory candidates (CandidatePath instances) ---

    #' @field data_rawbatch_cp [CandidatePath] for the rawbatch directory.
    data_rawbatch_cp = NULL,

    #' @field data_skeleton_cp [CandidatePath] for the skeleton directory.
    data_skeleton_cp = NULL,

    #' @field data_meta_cp [CandidatePath] for the metadata directory
    #'   (holds `registrystudy.qs2`). Defaults to the rawbatch directory
    #'   for backward compatibility.
    data_meta_cp = NULL,

    #' @field data_raw_cp [CandidatePath] for the raw-registry directory,
    #'   or NULL if not configured.
    data_raw_cp = NULL,

    #' @field data_summaries_cp [CandidatePath] for the audit-track
    #'   summaries directory (git-tracked TSV per full run), or NULL if
    #'   the feature is not configured. When NULL, `$compute_summary()`
    #'   still writes the local `summary.qs2` and `status.txt` but skips
    #'   the TSV.
    data_summaries_cp = NULL,

    # --- Phase-1 and phase-3 registration ---

    #' @field framework_fn Function of signature `(batch_data, config)`
    #'   returning a fresh base skeleton `data.table` (phase 1). Set via
    #'   `$register_framework()`. `$process_skeletons()` re-runs this
    #'   function per batch when its body/formals hash changes.
    framework_fn = NULL,

    #' @field trim_fn Function of signature `(skeleton, batch_data, config)`
    #'   returning a `data.table` (phase 1b), or NULL. Set via
    #'   `$register_trim()`. It is the one place in the pipeline that may
    #'   delete skeleton rows.
    trim_fn = NULL,

    #' @field randvars_fns Named ordered list of phase-3 functions, each
    #'   with signature `(skeleton, batch_data, config)`. Populated via
    #'   `$register_randvars(name, fn)`. Registration order is execution
    #'   order. `$process_skeletons()` uses
    #'   `Skeleton$sync_randvars()`'s divergence-point rewind-and-replay
    #'   to apply changes incrementally.
    randvars_fns = NULL,

    #' @field skeleton_manifest List, or NULL. The commit record for the
    #'   skeleton dataset: proof that `$process_skeletons()` ran to completion
    #'   and produced a complete, uniformly-built set of batches, plus an
    #'   identity for exactly which batches those were and what built them.
    #'   Written to `registrystudy.qs2` by `$process_skeletons()`, atomically,
    #'   via `$save_meta()`.
    #'
    #'   NULL means "no trustworthy skeleton dataset". `$process_skeletons()`
    #'   clears it *before* doing any work and only re-commits it at the end if
    #'   the result validates, so a killed or partially-failed run leaves NULL
    #'   rather than a stale record vouching for skeletons it no longer
    #'   describes. Downstream stages that need to know what they are reading
    #'   (s1) must load this from disk rather than from an embedded study copy,
    #'   which is frozen at the time the plan was saved.
    #'
    #'   Fields: `committed_at`, `swereg_version`, `n_batches`, `batches` (the
    #'   exact sorted batch IDs -- a count alone cannot tell batches 1..N from
    #'   2..N+1), `identity_hash` (shared by every batch) and `identity` (a
    #'   digest over the ordered per-batch (batch, identity_hash, saved_at)
    #'   triples, so it moves when any batch is rebuilt even if the code did
    #'   not change).
    skeleton_manifest = NULL,

    #' @field population_by_specs List of character vectors. Each element
    #'   declares one `by` aggregation that will be pre-computed during
    #'   `$process_skeletons()` and stored in each batch's meta sidecar,
    #'   so that `$population(by = ...)` is a fast meta-only walk. Read
    #'   back with `$population(by = <one of the declared specs>)`.
    population_by_specs = list()
  ),

  active = list(
    #' @field data_rawbatch_dir Character (read-only). Resolved rawbatch
    #'   directory for the current host. Lazily resolved from
    #'   `self$data_rawbatch_cp`.
    data_rawbatch_dir = function(value) {
      if (!missing(value)) {
        stop(
          "data_rawbatch_dir is read-only; set via constructor",
          call. = FALSE
        )
      }
      return(self$data_rawbatch_cp$resolve())
    },

    #' @field data_skeleton_dir Character (read-only). Resolved skeleton
    #'   directory for the current host.
    data_skeleton_dir = function(value) {
      if (!missing(value)) {
        stop(
          "data_skeleton_dir is read-only; set via constructor",
          call. = FALSE
        )
      }
      return(self$data_skeleton_cp$resolve())
    },

    #' @field data_meta_dir Character (read-only). Resolved metadata
    #'   directory for the current host (where `registrystudy.qs2` lives).
    data_meta_dir = function(value) {
      if (!missing(value)) {
        stop("data_meta_dir is read-only; set via constructor", call. = FALSE)
      }
      return(self$data_meta_cp$resolve())
    },

    #' @field data_raw_dir Character or NULL (read-only). Resolved raw-registry
    #'   directory, or NULL if not configured.
    data_raw_dir = function(value) {
      if (!missing(value)) {
        stop("data_raw_dir is read-only; set via constructor", call. = FALSE)
      }
      if (is.null(self$data_raw_cp)) {
        return(NULL)
      }
      return(self$data_raw_cp$resolve())
    },

    #' @field data_summaries_dir Character or NULL (read-only). Resolved
    #'   audit-track summaries directory for the current host, or NULL if
    #'   not configured.
    data_summaries_dir = function(value) {
      if (!missing(value)) {
        stop(
          "data_summaries_dir is read-only; set via constructor",
          call. = FALSE
        )
      }
      if (is.null(self$data_summaries_cp)) {
        return(NULL)
      }
      return(self$data_summaries_cp$resolve())
    },

    #' @field skeleton_files Character vector (read-only). Skeleton output file
    #'   paths detected on disk. Scans `skeleton_dir` on each access.
    skeleton_files = function(value) {
      if (!missing(value)) {
        stop("skeleton_files is read-only; populated from disk", call. = FALSE)
      }
      return(.detect_skeleton_files(self$data_skeleton_dir))
    },

    #' @field expected_skeleton_file_count Integer (read-only). Expected number
    #'   of skeleton files (one per batch).
    expected_skeleton_file_count = function() {
      return(as.integer(self$n_batches))
    },

    #' @field meta_file Character. Path to the on-disk metadata file
    #'   (`registrystudy.qs2`) inside `data_meta_dir`.
    meta_file = function() {
      return(file.path(self$data_meta_dir, "registrystudy.qs2"))
    },

    #' @field summary List or NULL (read-only). The `summary.qs2`
    #'   payload written by `$process_skeletons()` (per-column counts,
    #'   registry-wide totals, build metadata). NULL with a one-line
    #'   message if the file is missing.
    summary = function(value) {
      if (!missing(value)) {
        stop(
          "summary is read-only; populated by $process_skeletons()",
          call. = FALSE
        )
      }
      path <- file.path(self$data_skeleton_dir, "summary.qs2")
      if (!file.exists(path)) {
        message(
          "summary.qs2 not found; run $process_skeletons() to produce it."
        )
        return(NULL)
      }
      return(qs2_read(path))
    }
  ),

  private = list(
    .schema_version = NULL
  )
)
