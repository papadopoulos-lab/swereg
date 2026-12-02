# RegistryStudy methods that construct the study, check the schema version of a
# loaded study, and copy the runtime state of another study.

# --- Constructor ---

#' @include r6_registrystudy.R
#' @description Create a new RegistryStudy object.
#' @param data_rawbatch_dir Character vector of candidate paths for
#'   rawbatch files. The first existing path is used; a single non-existing
#'   path is created automatically.
#' @param group_names Character vector of rawbatch group names.
#' @param data_skeleton_dir Character vector of candidate paths for
#'   skeleton output. Defaults to same candidates as `data_rawbatch_dir`.
#' @param data_meta_dir Character vector of candidate paths for the
#'   metadata directory holding `registrystudy.qs2`. Defaults to same
#'   candidates as `data_rawbatch_dir` (backward compatible). Pass an
#'   explicit value -- e.g. the parent of rawbatch -- to keep the
#'   singleton control file out of the per-batch data directory.
#' @param data_raw_dir Character vector of candidate paths for raw registry
#'   files (optional). NULL if raw data paths are managed externally.
#' @param data_summaries_dir Optional character vector of candidate
#'   paths for the audit-track summaries directory (typically inside
#'   the project git repo, e.g. `dev/summaries/`). When NULL
#'   (default), `$compute_summary()` still writes `summary.qs2` and
#'   `status.txt` to the skeleton directory but skips the
#'   git-tracked TSV.
#' @param batch_size Integer. Number of IDs per batch. Default: 1000L.
#' @param seed Integer. Shuffle seed.
#' @param id_col Character. Person ID column name.
#' @param population_by_specs Optional list of character vectors. Each
#'   element declares one `by` aggregation pre-computed during
#'   `$process_skeletons()` and stored in each batch's meta sidecar
#'   for fast `$population(by)` access. Example:
#'   `list(c("rd_age_continuous"), c("rd_age_continuous", "ri_is_amab"))`.
#'   Default: empty list.
RegistryStudy$set(
  "public",
  "initialize",
  function(
    data_rawbatch_dir,
    group_names = c(
      "lmed",
      "inpatient",
      "outpatient",
      "cancer",
      "dors",
      "other"
    ),
    data_skeleton_dir = data_rawbatch_dir,
    data_meta_dir = data_rawbatch_dir,
    data_raw_dir = NULL,
    data_summaries_dir = NULL,
    batch_size = 1000L,
    seed = 4L,
    id_col = "lopnr",
    population_by_specs = list()
  ) {
    self$data_rawbatch_cp <- CandidatePath$new(
      data_rawbatch_dir,
      "data_rawbatch_dir"
    )
    self$data_skeleton_cp <- CandidatePath$new(
      data_skeleton_dir,
      "data_skeleton_dir"
    )
    self$data_meta_cp <- CandidatePath$new(data_meta_dir, "data_meta_dir")
    if (!is.null(data_raw_dir)) {
      self$data_raw_cp <- CandidatePath$new(data_raw_dir, "data_raw_dir")
    }
    if (!is.null(data_summaries_dir)) {
      self$data_summaries_cp <- CandidatePath$new(
        data_summaries_dir,
        "data_summaries_dir"
      )
    }
    self$group_names <- group_names
    self$batch_size <- as.integer(batch_size)
    self$seed <- as.integer(seed)
    self$id_col <- id_col
    self$population_by_specs <- .validate_population_by_specs(
      population_by_specs
    )

    # Eagerly resolve (and auto-create if needed) rawbatch, skeleton, meta dirs
    self$data_rawbatch_cp$resolve()
    self$data_skeleton_cp$resolve()
    self$data_meta_cp$resolve()

    # Initialize empty state
    self$n_ids <- 0L
    self$n_batches <- 0L
    self$batch_id_list <- list()
    self$groups_saved <- character(0)

    # Initialize empty code registry and empty phase-3 registration list
    self$code_registry <- list()
    self$randvars_fns <- list()

    self$created_at <- Sys.time()

    private$.schema_version <- .REGISTRY_STUDY_SCHEMA_VERSION

    return(invisible(self))
  }
)

#' @description Check if this object's schema version matches the current
#' class version. Errors if the object was saved with an older schema.
#' @return `invisible(TRUE)` if versions match. Errors otherwise with an
#'   actionable migration message.
RegistryStudy$set(
  "public",
  "check_version",
  function() {
    current <- .REGISTRY_STUDY_SCHEMA_VERSION
    saved <- private$.schema_version %||% 0L
    if (saved < current) {
      stop(
        class(self)[1],
        " on disk has schema version ",
        saved,
        " but this swereg requires version ",
        current,
        ".\n",
        "Regenerate by re-running the upstream registrystudy generator ",
        "(e.g. run_generic_create_datasets_v2.R). Note: schema v4 also ",
        "changed the Skeleton file format; running $process_skeletons() ",
        "auto-migrates existing bare-data.table skeleton files on first ",
        "load but re-runs the full pipeline once to populate the new ",
        "provenance fields.",
        call. = FALSE
      )
    }
    return(invisible(TRUE))
  }
)

#' @description Copy runtime state (IDs, batch list, saved groups)
#'   from another `RegistryStudy` into this one, WITHOUT touching
#'   config fields (group_names, code_registry, directory candidates,
#'   framework/randvars registration, schema version, etc.).
#'
#'   Use case: in `run_generic_create_datasets_v2.R`, the generator
#'   script constructs a fresh study every run with the current
#'   in-memory config, then on re-runs calls
#'   `$adopt_runtime_state_from(qs2_read(self$meta_file))` to pick up
#'   batch ids and saved-group state without silently adopting a
#'   stale code registry or group name list.
#' @param other Another `RegistryStudy` to copy runtime state from.
#' @return `invisible(self)`.
RegistryStudy$set(
  "public",
  "adopt_runtime_state_from",
  function(other) {
    stopifnot(inherits(other, "RegistryStudy"))
    self$n_ids <- other$n_ids
    self$n_batches <- other$n_batches
    self$batch_id_list <- other$batch_id_list
    # A study saved by swereg 27.2.6 or earlier has no digest. Record the
    # digest of the composition it adopts, so the guard in $set_ids() and
    # $set_batches() protects its files from here on.
    self$batch_composition_digest <- other$batch_composition_digest %||%
      .batch_composition_digest(
        other$batch_id_list,
        other$matched_set_roster
      )
    self$batch_composition_source <- other$batch_composition_source
    self$matched_set_roster <- other$matched_set_roster
    self$groups_saved <- other$groups_saved
    return(invisible(self))
  }
)
