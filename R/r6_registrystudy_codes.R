# RegistryStudy methods that register the framework, trim, randvars and code
# functions, hash them, and apply the registered codes to a skeleton.

# --- Phase registration (framework + trim + randvars) ---

#' @include r6_registrystudy.R
#' @description Register the framework function (phase 1). Called once
#'   per batch at the start of `$process_skeletons()`, with signature
#'   `function(batch_data, config)`, returns a fresh `data.table`
#'   containing the base time grid + censoring. Everything downstream
#'   builds on this output. A change to the function body or formals
#'   triggers a full rebuild of every batch on the next
#'   `$process_skeletons()` run.
#' @param fn A function of signature `(batch_data, config)` returning
#'   a `data.table`.
#' @return `invisible(self)`.
RegistryStudy$set(
  "public",
  "register_framework",
  function(fn) {
    stopifnot(is.function(fn))
    self$framework_fn <- fn
    return(invisible(self))
  }
)

#' @description Register the trim function (phase 1b). A study may
#'   register at most one. It runs immediately after the framework
#'   and before the code registry, so every code entry sees the row
#'   set the trim leaves behind.
#'
#'   `$register_trim()` stops on a second call, naming the trim
#'   already registered. `$register_framework()` overwrites in the
#'   same situation. The two differ deliberately. A study has one
#'   framework by construction. A second `$register_trim()` call is a
#'   script that means to delete rows in two places.
#'
#'   This is the one declared place in the pipeline that MAY delete
#'   skeleton rows. Phase 3 MUST NOT: its rewind drops columns and
#'   cannot restore rows.
#'
#'   `fn` runs exactly once per rebuild, on a fresh base. It never
#'   sees data it already trimmed, so it MAY delete a fixed count or
#'   a fraction. An edit to a randvars step or to a code entry
#'   rebuilds nothing and therefore re-runs no trim.
#'
#'   A change to `body(fn)` or `formals(fn)` rebuilds the base
#'   skeleton of every batch. So does adding a trim to a study that
#'   had none, and so does removing one.
#' @param fn A function of signature `(skeleton, batch_data, config)`
#'   returning a `data.table`. `$process_skeletons()` rebinds the
#'   skeleton data to what it returns, and stops when it returns
#'   anything else.
#' @return `invisible(self)`.
RegistryStudy$set(
  "public",
  "register_trim",
  function(fn) {
    stopifnot(is.function(fn))
    if (!is.null(self$trim_fn)) {
      stop(
        "A trim function is already registered (hash ",
        .hash_function(self$trim_fn),
        "). A study may register at most one trim. ",
        "Edit the registered function instead of calling ",
        "$register_trim() again.",
        call. = FALSE
      )
    }
    self$trim_fn <- fn
    return(invisible(self))
  }
)

#' @description Register one phase-3 "random variables" step. Phase 3
#'   is an ordered sequence of user-supplied functions; each call to
#'   `$register_randvars()` appends one step to the end of the
#'   sequence. Registration order is execution order at
#'   `$process_skeletons()` time.
#'
#'   Signature of `fn`: `function(skeleton, batch_data, config)`. It
#'   mutates `skeleton` in place and must ONLY ADD columns (never
#'   modifying or deleting existing ones -- the drop-and-replay
#'   tracking depends on this invariant).
#'
#'   Phase 3 runs after phase 2, so `fn` MAY read a code registry
#'   column.
#'
#'   An edit to `fn`'s body, under the same `name`, changes the step's
#'   hash. It replays this step and every step after it. A change to
#'   the framework function, or to any code registry entry, replays
#'   the whole sequence: `$randvars_hashes()` folds both into every
#'   step's hash.
#'
#'   `fn` MUST NOT change the row count.
#'   `Skeleton$sync_randvars()` compares the row count before and
#'   after every replayed step. It stops the run when the count
#'   moves, and it names the step. Register a row filter with
#'   `$register_trim()` instead. The trim runs on a fresh base,
#'   before the code registry, so every later phase sees the rows it
#'   leaves.
#'
#'   Nothing checks the add-only contract. Rewind drops the columns a
#'   step recorded. It cannot restore a column the step overwrote.
#' @param name Character scalar. The user-facing step name. Used as
#'   the key in `Skeleton$randvars_state` and in the divergence-point
#'   comparison.
#' @param fn A function of signature `(skeleton, batch_data, config)`.
#' @return `invisible(self)`.
RegistryStudy$set(
  "public",
  "register_randvars",
  function(name, fn) {
    stopifnot(
      is.character(name),
      length(name) == 1L,
      nzchar(name),
      is.function(fn)
    )
    if (is.null(self$randvars_fns)) {
      self$randvars_fns <- list()
    }
    if (name %in% names(self$randvars_fns)) {
      stop(
        "A phase-3 step named '",
        name,
        "' is already registered. ",
        "Phase-3 step names must be unique.",
        call. = FALSE
      )
    }
    self$randvars_fns[[name]] <- fn
    return(invisible(self))
  }
)

# --- Code registry fingerprints + adopt runtime state ---

#' @description Return the xxhash64 fingerprint of every entry in
#'   `self$code_registry`, in registry order.
#'
#'   Primary entries: fingerprint depends on
#'   `(codes, groups, fn_args, combine_as)` and on the hash of the
#'   entry's `fn`. Two primary entries produce the same fingerprint,
#'   and are therefore treated as "the same entry" across runs, only
#'   when all five agree. An edit to a registered code function's body
#'   re-applies that entry. `label` is NOT included: it is
#'   presentation, and editing it replays nothing.
#'
#'   Derived entries: fingerprint depends on `(codes, from, as)` PLUS
#'   the fingerprints of every upstream primary entry whose output
#'   prefix is referenced in `from`. This cascades invalidation when
#'   an upstream primary's `fn_args` / `groups` / `codes` change,
#'   without requiring the user to touch the derived entry. Computed
#'   in a two-pass walk: primary fingerprints first, then derived
#'   fingerprints using the already-computed upstream fingerprints.
#'
#'   Used by `Skeleton$sync_with_registry()` for incremental
#'   per-entry add/drop.
#' @return Character vector of fingerprints.
RegistryStudy$set(
  "public",
  "code_registry_fingerprints",
  function() {
    return(.code_registry_fingerprints(self$code_registry))
  }
)

#' @description Return one hash per registered phase-3 step, named by
#'   step name and in registration order.
#'
#'   Each step's hash folds in four inputs. They are the step
#'   function's own body and formals, the framework function's hash,
#'   the trim function's identity, and the code registry fingerprint
#'   set. Every step takes the same framework, trim and code registry
#'   components. So a change to any of the three diverges at step 1,
#'   and `Skeleton$sync_randvars()` replays the whole sequence.
#'
#'   The framework component is `NA_character_` when no framework
#'   function is registered. The trim component is
#'   `"__swereg_no_trim__"` when no trim function is registered.
#'
#'   Two inputs are NOT covered. A change to either one replays
#'   nothing:
#'
#'   - Whatever a registered function calls or reads. Each hash
#'     covers that function's own body and formals. It does not
#'     follow a call into a helper, and it does not read a variable
#'     the function captured from its environment.
#'   - The rawbatch data. Nothing hashes raw content, so new raw data
#'     alone replays nothing.
#'
#'   `$pipeline_identity()` and `$process_skeletons()` both call this.
#'   `$process_skeletons()` passes the result to
#'   `Skeleton$sync_randvars()`, which stores each step's hash in
#'   `Skeleton$randvars_state` and compares it on the next run.
#' @return Named character vector of xxhash64 digests, parallel to
#'   `self$randvars_fns`. `character(0)` when no step is registered.
RegistryStudy$set(
  "public",
  "randvars_hashes",
  function() {
    return(.randvars_hashes(
      self$randvars_fns,
      self$framework_fn,
      self$trim_fn,
      self$code_registry_fingerprints()
    ))
  }
)

#' @description This study's current pipeline identity: the five
#'   components that decide what a freshly-built skeleton looks like,
#'   each normalized so that two representations of the same pipeline
#'   compare equal.
#'
#'   The components are `framework`, `trim`, `phase_order`, `randvars`
#'   and `codes`. `codes` is a SORTED SET of code-entry fingerprints,
#'   because `Skeleton$sync_with_registry()` applies entries by set
#'   difference: a re-applied entry moves to the end of the stored
#'   registry while naming an unchanged pipeline. The other four stay
#'   ordered, because for those the order is semantic.
#'
#'   `identical(sk$pipeline_identity(), study$pipeline_identity())` is
#'   necessary for a synced skeleton. It is not sufficient. Unequal
#'   components mean the skeleton is definitely stale. Equal ones mean
#'   only that nothing changed among those five inputs.
#'
#'   Two inputs sit outside the identity: the rawbatch data, and
#'   whatever a registered function calls or reads from its
#'   environment. A change to either one leaves the identity equal
#'   over a stale skeleton. `$randvars_hashes()` says why.
#'
#'   `.PHASE_ORDER` is a package constant, so it never discriminates
#'   between two studies. It discriminates on the SKELETON side, where
#'   an old skeleton reads `NULL`.
#' @return A named list with elements `framework`, `trim`,
#'   `phase_order`, `randvars` and `codes`.
RegistryStudy$set(
  "public",
  "pipeline_identity",
  function() {
    return(.pipeline_identity(
      framework_hash = if (is.null(self$framework_fn)) {
        NA_character_
      } else {
        .hash_function(self$framework_fn)
      },
      trim_hash = .trim_hash(self$trim_fn),
      phase_order = .PHASE_ORDER,
      randvars_hashes = self$randvars_hashes(),
      fingerprints = self$code_registry_fingerprints()
    ))
  }
)

# --- Code registry methods ---

#' @description Register code definitions for the code registry.
#'
#' Each call declares codes, the function to apply them, which batch data
#' groups to use, and optional prefixing/combining. Appends to
#' `self$code_registry`.
#'
#' @param codes Named list of code vectors (e.g. ICD-10, ATC, operation codes).
#' @param fn Function to call (e.g. `add_diagnoses`, `add_rx`).
#' @param groups Named list mapping prefixes to group names. Unnamed elements
#'   get no prefix. Each element is a character vector of group names to
#'   rbindlist before calling `fn`.
#' @param fn_args Named list of extra arguments to pass to `fn`
#'   (e.g. `list(source = "atc")`).
#' @param combine_as Character or NULL. If non-NULL, also run `fn` on all
#'   groups combined, using this as the prefix.
#' @param label Character. Human-readable label for describe_codes() output.
#'   Defaults to deparse(substitute(fn)). Presentation only: it is NOT
#'   part of the entry's fingerprint, so editing it replays nothing.
#'
#' The call STOPS on either of two conflicts. It stops when `groups`
#' names a group that is not in the study's `group_names`, because
#' `$load_rawbatch()` reads one file per name there. It stops when the
#' entry would generate a column an already-registered entry generates,
#' because `$drop_code_entry()` removes exactly the columns an entry
#' declares.
RegistryStudy$set(
  "public",
  "register_codes",
  function(
    codes,
    fn,
    groups,
    fn_args = list(),
    combine_as = NULL,
    label = NULL
  ) {
    if (is.null(label)) {
      label <- deparse(substitute(fn))
    }

    # Normalize groups: ensure it's a list
    if (!is.list(groups)) {
      groups <- as.list(groups)
    }

    entry <- list(
      codes = codes,
      fn = fn,
      fn_args = fn_args,
      groups = groups,
      combine_as = combine_as,
      label = label
    )
    .assert_entry_registrable(entry, self$code_registry, self$group_names)
    self$code_registry[[length(self$code_registry) + 1L]] <- entry
    return(invisible(self))
  }
)

#' @description Register a derived code entry: one that doesn't read
#'   rawbatch data, but instead ORs together already-existing
#'   skeleton columns from earlier primary entries.
#'
#'   For each name `<nm>` in `codes`, a new column `<as>_<nm>` is
#'   written as `Reduce("|", list(get("<from[1]>_<nm>"), ...))`. The
#'   `codes` list pattern values are ignored at apply time but DO
#'   participate in the fingerprint, so editing the code list
#'   triggers replay. The fingerprint also folds in the fingerprints
#'   of every upstream primary entry whose output prefix appears in
#'   `from`, so upstream behavior edits (e.g. `cod_type` on an
#'   `add_cods` primary) cascade into derived replay automatically.
#'
#'   The derived entry runs in registration order during phase-2
#'   sync, so any primary registrations whose output columns it
#'   references MUST be registered BEFORE this call.
#' @param codes Named list. Keys name the output columns' suffixes;
#'   the pattern values are ignored at apply time.
#' @param from Character vector of source prefixes (e.g.
#'   `c("os", "dorsu", "dorsm")`).
#' @param as Character scalar: the output column prefix.
#'
#' The call STOPS when the entry would generate a column an
#' already-registered entry generates. Every entry owns its output
#' columns alone.
RegistryStudy$set(
  "public",
  "register_derived_codes",
  function(codes, from, as) {
    stopifnot(
      is.list(codes),
      length(codes) > 0L,
      !is.null(names(codes)),
      all(nzchar(names(codes))),
      is.character(from),
      length(from) >= 1L,
      all(nzchar(from)),
      is.character(as),
      length(as) == 1L,
      nzchar(as)
    )
    entry <- list(
      kind = "derived",
      codes = codes,
      from = from,
      as = as,
      label = sprintf(
        "derived: %s_* = %s",
        as,
        paste(paste0(from, "_*"), collapse = " | ")
      )
    )
    .assert_entry_registrable(entry, self$code_registry, self$group_names)
    self$code_registry[[length(self$code_registry) + 1L]] <- entry
    return(invisible(self))
  }
)

# --- Apply codes to skeleton ---

#' @description Apply all registered codes to a skeleton data.table.
#'   Thin loop over `self$code_registry` that delegates per-entry work
#'   to the file-level `.apply_code_entry_impl()` helper. Kept for
#'   backwards-compatible "apply everything at once" callers; the
#'   incremental code-registry sync inside the Skeleton R6 class
#'   calls `.apply_code_entry_impl()` directly on one entry at a time.
#'
#'   The method reserves the column slots the whole registry needs, then
#'   applies each entry. It writes the result back to `skeleton` where
#'   the caller passed a variable. Where the caller passed an expression
#'   there is no binding to write to, so **use the return value**.
#' @param skeleton data.table. The person-week skeleton to write to.
#' @param batch_data Named list of data.tables from load_rawbatch().
#' @return The skeleton, invisibly. It is the same object the caller
#'   passed while that object had a free column slot for every new
#'   column, and a new object otherwise.
RegistryStudy$set(
  "public",
  "apply_codes_to_skeleton",
  function(skeleton, batch_data) {
    # Reserve the slots the whole registry needs, and write the grown
    # table back to the caller's binding where there is one. Then assign
    # each entry's return value: data.table cannot grow a column-pointer
    # vector in place, so an entry short of slots writes to a NEW table.
    skeleton <- .ensure_dt_alloc(
      skeleton,
      n_new = sum(
        !unlist(lapply(self$code_registry, .entry_columns)) %in%
          names(skeleton)
      ),
      x_expr = substitute(skeleton),
      env = parent.frame(),
      fn_name = "$apply_codes_to_skeleton()"
    )
    for (reg in self$code_registry) {
      skeleton <- .apply_code_entry_impl(
        skeleton,
        batch_data,
        reg,
        self$id_col
      )
    }
    return(invisible(skeleton))
  }
)
