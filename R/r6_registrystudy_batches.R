# RegistryStudy methods that set the person IDs, the batches and the matched
# sets of the study.

# --- Batch pipeline methods ---

#' @include r6_registrystudy.R
#' @description Set IDs and split into batches. The guard of
#'   `$set_batches()` applies.
#' @param ids Vector of person IDs.
RegistryStudy$set(
  "public",
  "set_ids",
  function(ids) {
    ids <- unique(ids)
    set.seed(self$seed)
    ids <- sample(ids)

    batch_id_list <- split(ids, ceiling(seq_along(ids) / self$batch_size))
    self$batch_composition_digest <- .guard_batch_composition(
      self,
      batch_id_list,
      "set_ids()"
    )
    self$batch_composition_source <- "set_ids()"
    self$matched_set_roster <- NULL

    self$n_ids <- as.integer(length(ids))
    self$n_batches <- as.integer(length(batch_id_list))
    self$batch_id_list <- batch_id_list

    # Scan disk for existing rawbatch groups
    self$groups_saved <- .detect_rawbatch_groups(
      self$data_rawbatch_dir,
      self$group_names,
      self$n_batches
    )

    return(invisible(self))
  }
)

#' @description Set the batch composition directly, one ID vector per
#'   batch, in the given order. Use it to keep a matched set in one
#'   batch, which `$set_ids()` cannot do because it shuffles the IDs.
#'
#'   An ID MAY be in more than one batch. `$save_rawbatch()` then
#'   writes every row of that ID into each batch that holds it. The
#'   population and summary counts sum over the batches, so they count
#'   a person in two batches twice. A TTE reads one copy of the person,
#'   from the first batch that holds the ID. See
#'   `vignette("tte-matched-sets")`.
#'
#'   The method stops when rawbatch or skeleton files are on disk and
#'   the new composition differs from the recorded one. A study with
#'   no recorded composition, for example a fresh study, compares with
#'   the composition of the study in its meta file, `registrystudy.qs2`.
#'   It stops when that file is absent or holds no composition. With no
#'   rawbatch or skeleton file on disk, the method records the new
#'   composition and continues.
#' @param batches A non-empty list of non-empty vectors of person IDs.
#'   An ID MUST NOT repeat within one batch. The batches get the names
#'   `"1"` to `"n"`, as `$set_ids()` gives them. The method does not
#'   shuffle the IDs.
#' @return `invisible(self)`.
RegistryStudy$set(
  "public",
  "set_batches",
  function(batches) {
    if (!is.list(batches) || length(batches) == 0L) {
      stop(
        "set_batches(): `batches` must be a non-empty list of ID vectors.",
        call. = FALSE
      )
    }
    for (b in seq_along(batches)) {
      ids <- batches[[b]]
      if (!is.atomic(ids) || length(ids) == 0L) {
        stop(
          "set_batches(): batch ",
          b,
          " must be a non-empty vector of IDs.",
          call. = FALSE
        )
      }
      if (anyDuplicated(ids) > 0L) {
        stop(
          "set_batches(): batch ",
          b,
          " holds ID ",
          ids[anyDuplicated(ids)],
          " more than once. An ID MAY repeat across batches, not within one.",
          call. = FALSE
        )
      }
    }
    .set_batch_composition(self, batches, NULL, "set_batches()")
    return(invisible(self))
  }
)

#' @description Set the batch composition from a roster of matched
#'   sets. Each set stays whole in one batch. Each membership gets its
#'   own skeleton ID and its own copy of the person's rawbatch rows.
#'
#'   The method packs the sets into batches in order of first
#'   appearance of `set_id`, `sets_per_batch` sets per batch. The
#'   batches hold the `skeleton_id` values of their roster rows, as
#'   `$set_batches()` would set them. The guard of `$set_batches()`
#'   applies, and the roster is part of the recorded composition. So a
#'   changed roster stops while rawbatch or skeleton files are on disk.
#'
#'   `$save_rawbatch()` then writes each rawbatch row of a person once
#'   for each `skeleton_id` that person has in the batch. The copy
#'   carries that `skeleton_id` in the ID column, and its other columns
#'   do not change. `$save_rawbatch()` also writes the roster rows of
#'   each batch as the rawbatch group `"roster"`, with the person ID and
#'   the `skeleton_id` unchanged. Every phase function reads them as
#'   `batch_data[["roster"]]`.
#'
#'   A TTE built on the study reads one copy of each person: the first
#'   by (batch, `skeleton_id`) among the skeleton files it reads. s0
#'   stops when two copies of a person differ in a column the spec
#'   reads. See `vignette("tte-matched-sets")`.
#'
#'   A roster where every `skeleton_id` equals the person ID gives the
#'   same rawbatch files as `$set_batches()` on the same IDs, plus the
#'   `"roster"` files, when the person ID has the class of `skeleton_id`.
#'   Otherwise the ID column takes the class of `skeleton_id`, as with
#'   any other roster.
#' @param roster A data.table with one row per membership and the
#'   columns `id_col` (the person ID in the rawbatch data), `set_id`,
#'   `role` (character) and `skeleton_id`. One `skeleton_id` MUST map
#'   to one person ID. A `skeleton_id` MUST NOT repeat within one batch,
#'   and MAY repeat across batches. Other columns go into the `"roster"`
#'   files unchanged.
#' @param sets_per_batch A positive whole number. The number of sets in
#'   each batch. The last batch MAY hold fewer.
#' @return `invisible(self)`.
RegistryStudy$set(
  "public",
  "set_matched_sets",
  function(roster, sets_per_batch) {
    roster_by_batch <- .pack_matched_sets(
      roster,
      sets_per_batch,
      self$id_col,
      self$group_names
    )
    .set_batch_composition(
      self,
      lapply(roster_by_batch, function(r) {
        return(r[["skeleton_id"]])
      }),
      roster_by_batch,
      "set_matched_sets()"
    )
    return(invisible(self))
  }
)
