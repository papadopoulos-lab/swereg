# =============================================================================
# tteplan_apply_exclusions
# =============================================================================

# --- internal: batched per-group eligibility evaluator -----------------------
#
# Collects an arbitrary set of eligibility specs and emits them all in ONE
# `dt[, c(...) := list(...), by = id]` call. Each spec is one of:
#
#   list(col_name, type = "lifetime",          source_var)
#   list(col_name, type = "windowed",          source_var, window_weeks,
#        negate_final = FALSE)
#   list(col_name, type = "windowed_no_obs",   source_var, value, window_weeks)
#   list(col_name, type = "windowed_only_obs", source_var, value, window_weeks)
#
# The per-criterion helpers (skeleton_eligible_*) each do their own by=id
# pass; with 12 exclusions in 003 that's 12 separate radix-walks + 12 column
# allocations. Batching shares the group identification across all specs.
# Each spec contributes one element to the `list(...)` j-expression below,
# so data.table compiles the j once and evaluates it per group.
.tte_apply_eligibility_batch <- function(skeleton, specs, id_col = "id") {
  if (length(specs) == 0L) {
    return(skeleton)
  }

  col_names <- vapply(specs, `[[`, character(1), "col_name")

  # Build the j-expression as a list() call of N typed sub-expressions.
  # Using bquote() so the function is named at compile time (no .C-style
  # dispatch through `get()` per group, and no R-level for-loop inside j).
  # A window counts ISO weeks. `.first` and `.last` are the week spans of the
  # group's rows, looked up from `isoyearweek` below and checked once per
  # group. The window passes through
  # unchanged: `as.integer()` of a lifetime window can overflow to NA.
  per_spec_call <- lapply(specs, function(sp) {
    src_sym <- as.name(sp$source_var)
    return(switch(
      sp$type,
      "lifetime" = bquote(!any(.(src_sym), na.rm = TRUE)),
      "windowed" = {
        inner <- bquote(.any_prior_in_spans(
          .(src_sym),
          .(sp$window_weeks),
          .first,
          .last
        ))
        if (isTRUE(sp$negate_final)) inner else bquote(!.(inner))
      },
      # `!is.na()` matches the `windowed_only_obs` guard below: a week with
      # no observation is not the value, so it MUST NOT count as one.
      "windowed_no_obs" = bquote(
        !.any_prior_in_spans(
          !is.na(.(src_sym)) & .(src_sym) == .(sp$value),
          .(sp$window_weeks),
          .first,
          .last
        )
      ),
      # `!is.na()` is load-bearing. A week with no observation is neither the
      # value nor another value, so it MUST NOT count as a violation. Without
      # the guard an NA week enters the window. A later week that sees it and
      # no violation then reads NA instead of TRUE.
      "windowed_only_obs" = bquote(
        !.any_prior_in_spans(
          !is.na(.(src_sym)) & .(src_sym) != .(sp$value),
          .(sp$window_weeks),
          .first,
          .last
        )
      ),
      stop("Unknown eligibility spec type: ", sp$type, call. = FALSE)
    ))
  })
  j_expr <- as.call(c(quote(list), per_spec_call))

  # One span lookup for the whole skeleton, and each group reads its own slice
  # through `.I`. A lookup inside every call would run once per spec per
  # person. A skeleton column named `.span_first` or `.span_last` would shadow
  # them inside `j`; no swereg skeleton column carries either name.
  windowed <- vapply(specs, function(sp) sp$type != "lifetime", logical(1))
  if (any(windowed)) {
    .stop_without_isoyearweek(skeleton)
    spans <- .isoyearweek_spans(skeleton[["isoyearweek"]])
    .span_first <- spans$first
    .span_last <- spans$last
    j_expr <- bquote({
      .first <- .span_first[.I]
      .last <- .span_last[.I]
      .check_span_order(.first, .last)
      .(j_expr)
    })
  }

  skeleton[,
    (col_names) := eval(j_expr),
    by = id_col
  ]
  return(skeleton)
}

# --- internal: collect exclusion grouped specs ------------------------------
#
# Mirrors tteplan_apply_exclusions but returns
#   list(skeleton = ..., eligible_cols = ..., grouped_specs = ...)
# instead of running the by=id batch. It writes columns to the skeleton
# (combined outcome columns, vectorized isoyears + age_range eligibles,
# .ensure_combined_column for list-valued source_variable), so the CALLER
# MUST take `skeleton` from the return value. A write into a table with no
# free column slot builds a new table, and the caller's own binding then
# holds none of those columns. Callers run the batch themselves -- standalone
# via tteplan_apply_exclusions(), or fused with .tte_build_confounder_specs()
# in .s1_prepare_skeleton() for a single combined batch across exclusions +
# computed confounders.
.tte_build_exclusion_specs <- function(skeleton, spec, enrollment_spec) {
  enrollment_id <- enrollment_spec$enrollment_id
  enrollment_def <- .tte_exclusion_enrollment_def(spec, enrollment_id)

  # 0. Create combined outcome columns (multi-source outcomes)
  skeleton <- .tte_combine_outcome_columns(skeleton, spec)

  # 1. Calendar years (vectorized, no by=id grouping)
  years <- seq(
    spec$inclusion_criteria$isoyears[1],
    spec$inclusion_criteria$isoyears[2]
  )
  skeleton <- skeleton_eligible_isoyears(skeleton, years)
  built <- list(
    skeleton = skeleton,
    eligible_cols = "eligible_isoyears",
    grouped_specs = list()
  )

  # 2. Global inclusion criteria (has_event, grouped). The fixed `criteria`
  #    container under `inclusion_criteria` applies to every enrollment. An
  #    `inclusion_criteria` block that holds only `isoyears` has no `criteria`
  #    key, so this step adds nothing and the eligibility columns are
  #    exactly what section 1 produced.
  built <- .tte_exclusion_add_rules(
    built,
    spec[["inclusion_criteria"]][["criteria"]] %||% list(),
    .tte_global_inclusion_rule
  )

  # 3. Enrollment-specific additional inclusion (age_range and isoyear_range
  #    are vectorized; has_event goes into the grouped batch)
  built <- .tte_exclusion_add_rules(
    built,
    enrollment_def$additional_inclusion,
    .tte_additional_inclusion_rule
  )

  # 4. Global exclusion criteria (all grouped)
  built <- .tte_exclusion_add_rules(
    built,
    spec$exclusion_criteria,
    .tte_exclusion_rule
  )

  # 5. Enrollment-specific additional exclusion criteria (all grouped)
  built <- .tte_exclusion_add_rules(
    built,
    enrollment_def$additional_exclusion,
    .tte_exclusion_rule
  )

  # `skeleton` is in the return value because this function writes columns to
  # it. `:=` on a table with no free column slot builds a NEW table, so a
  # caller that kept its own binding would lose every column written here.
  return(built)
}


#' The enrollment of the spec with one id
#'
#' @param spec A parsed study specification.
#' @param enrollment_id The id of the enrollment.
#' @return The first entry of `spec$enrollments` whose `id` equals
#'   `enrollment_id`. It stops when no entry has that id.
#' @noRd
.tte_exclusion_enrollment_def <- function(spec, enrollment_id) {
  for (enr in spec$enrollments) {
    if (enr$id == enrollment_id) {
      return(enr)
    }
  }
  stop(
    "Enrollment ID '",
    enrollment_id,
    "' not found in spec$enrollments",
    call. = FALSE
  )
}


#' Create the combined column of each multi-source outcome
#'
#' @param skeleton A data.table skeleton.
#' @param spec A parsed study specification.
#' @return The skeleton. The caller MUST take it from the return value.
#' @noRd
.tte_combine_outcome_columns <- function(skeleton, spec) {
  for (outcome in spec$outcomes) {
    v <- outcome$implementation$variable
    if (length(v) > 1L) {
      combined <- outcome$implementation$variable_combined
      if (!combined %in% names(skeleton)) {
        skeleton <- .grow_dt_alloc(skeleton, 1L)
        skeleton[, (combined) := Reduce(`|`, .SD), .SDcols = v]
      }
    }
  }
  return(skeleton)
}


#' Add the eligibility rules of one block of entries
#'
#' @param built A list with `skeleton`, `eligible_cols` and `grouped_specs`.
#' @param entries The entries of one rule block, or `NULL`.
#' @param rule A function of the skeleton and one entry. It returns a list
#'   with `skeleton`, `col_name` and `spec`. A `NULL` `spec` adds no grouped
#'   spec.
#' @return `built`, with the skeleton, the column and the spec of each entry.
#' @noRd
.tte_exclusion_add_rules <- function(built, entries, rule) {
  for (entry in entries) {
    r <- rule(built$skeleton, entry)
    built$skeleton <- r$skeleton
    built$grouped_specs[[length(built$grouped_specs) + 1L]] <- r$spec
    built$eligible_cols <- c(built$eligible_cols, r$col_name)
  }
  return(built)
}


#' The grouped spec of one inclusion rule
#'
#' @param skeleton A data.table skeleton.
#' @param type The rule type.
#' @param impl The implementation list of the rule.
#' @return A list with `skeleton`, `col_name` and `spec`.
#' @noRd
.tte_grouped_inclusion_rule <- function(skeleton, type, impl) {
  skeleton <- .ensure_combined_column(skeleton, impl)
  sp <- .tte_inclusion_batch_spec(type, impl)
  return(list(skeleton = skeleton, col_name = sp$col_name, spec = sp))
}


#' The grouped spec of one global inclusion criterion
#'
#' @param skeleton A data.table skeleton.
#' @param ic One entry of `inclusion_criteria$criteria`.
#' @return A list with `skeleton`, `col_name` and `spec`.
#' @noRd
.tte_global_inclusion_rule <- function(skeleton, ic) {
  impl <- ic$implementation
  return(.tte_grouped_inclusion_rule(skeleton, .tte_entry_type(ic), impl))
}


#' The eligibility of one additional inclusion criterion
#'
#' `age_range` and `isoyear_range` write their column at once and add no
#' grouped spec. Every other rule type of `.TTE_INCLUSION_RULE_TYPES` goes
#' into the grouped batch. Another type stops.
#'
#' @param skeleton A data.table skeleton.
#' @param ae One entry of an enrollment's `additional_inclusion`.
#' @return A list with `skeleton`, `col_name` and `spec`.
#' @noRd
.tte_additional_inclusion_rule <- function(skeleton, ae) {
  ae_type <- .tte_entry_type(ae)
  if (identical(ae_type, "age_range")) {
    skeleton <- skeleton_eligible_age_range(
      skeleton,
      age_var = ae$implementation$variable,
      min_age = ae$min,
      max_age = ae$max
    )
    return(list(skeleton = skeleton, col_name = "eligible_age", spec = NULL))
  }
  if (identical(ae_type, "isoyear_range")) {
    # A column of its own, so the global `eligible_isoyears` and the
    # enrollment's `eligible_age` both stay in the cascade.
    col_name <- .tte_isoyear_range_col_name(ae)
    skeleton <- skeleton_eligible_isoyears(
      skeleton,
      isoyears = ae$min:ae$max,
      col_name = col_name
    )
    return(list(skeleton = skeleton, col_name = col_name, spec = NULL))
  }
  if (isTRUE(ae_type %in% .TTE_INCLUSION_RULE_TYPES)) {
    impl <- ae$implementation
    return(.tte_grouped_inclusion_rule(skeleton, ae_type, impl))
  }
  stop(
    "Unknown additional_inclusion type: ",
    ae_type %||% "<missing>",
    call. = FALSE
  )
}


#' The eligibility column of one exclusion criterion
#'
#' The labels of the cohort flow find their criterion by this name.
#'
#' @param impl The `implementation` block of the criterion.
#' @return Character(1).
#' @noRd
.tte_exclusion_col_name <- function(impl) {
  if (identical(impl$window, "lifetime_before_and_after_baseline")) {
    return(paste0(
      "eligible_no_",
      impl$source_variable_combined,
      "_lifetime_before_and_after_baseline"
    ))
  }
  if (isTRUE(impl$type %in% .TTE_WASHOUT_TYPES)) {
    return(.tte_washout_col_name(impl))
  }
  return(paste0(
    "eligible_no_",
    impl$source_variable_combined,
    "_",
    .window_label(impl$window_weeks)
  ))
}


#' The grouped spec of one exclusion criterion
#'
#' The global `exclusion_criteria` and an enrollment's `additional_exclusion`
#' share it. The window `lifetime_before_and_after_baseline` gives a lifetime
#' spec, a washout type gives the washout spec, and every other window gives
#' a windowed spec.
#'
#' @param skeleton A data.table skeleton.
#' @param ec One exclusion criterion.
#' @return A list with `skeleton`, `col_name` and `spec`.
#' @noRd
.tte_exclusion_rule <- function(skeleton, ec) {
  impl <- ec$implementation
  sv <- impl$source_variable_combined
  skeleton <- .ensure_combined_column(skeleton, impl)
  col_name <- .tte_exclusion_col_name(impl)

  if (identical(impl$window, "lifetime_before_and_after_baseline")) {
    sp <- list(col_name = col_name, type = "lifetime", source_var = sv)
  } else if (isTRUE(impl$type %in% .TTE_WASHOUT_TYPES)) {
    sp <- .tte_washout_batch_spec(impl)
  } else {
    window <- impl$window_weeks
    sp <- list(
      col_name = col_name,
      type = "windowed",
      source_var = sv,
      window_weeks = if (window >= 99999) 99999L else as.integer(window),
      negate_final = FALSE
    )
  }
  return(list(skeleton = skeleton, col_name = col_name, spec = sp))
}

#' Apply exclusion criteria from a study spec to a skeleton
#'
#' Applies every eligibility criterion in the parsed study specification. Calls
#' [skeleton_eligible_combine()] at the end to AND them into one `eligible`
#' column.
#'
#' @details
#' The function applies five groups of criteria, in this order:
#' \itemize{
#'   \item calendar years, from `inclusion_criteria$isoyears`
#'   \item global inclusion criteria, from `inclusion_criteria$criteria`
#'   \item enrollment-specific additional inclusion, such as an age range
#'   \item global exclusion criteria
#'   \item enrollment-specific additional exclusion criteria
#' }
#'
#' A global inclusion criterion applies to every enrollment. It declares
#' `type: has_event`, and an `implementation` block that names a
#' `source_variable` and a `window`. It adds one
#' `eligible_has_<variable>_<window>` column to the skeleton.
#'
#' A washout declares `implementation$type`, a `source_variable`, a `value` and
#' a `window`. All four rule blocks accept one. `no_prior_value` keeps a
#' person-week when no prior week in the window holds `value`, and adds
#' `eligible_no_<variable>_<window>`. `only_prior_value` keeps a person-week
#' when every prior week in the window that holds an observation holds `value`,
#' and adds `eligible_only_<variable>_<window>`. A prior week with no
#' observation violates neither rule.
#'
#' @param skeleton A data.table skeleton (person-week panel).
#' @param spec Parsed study specification from [tteplan_read_spec()].
#' @param enrollment_spec Enrollment spec from the plan (must contain
#'   `enrollment_id`), as returned by `plan[[i]]`.
#' @return The skeleton (modified by reference), with eligibility columns
#'   added and a combined `eligible` column.
#'
#' @family tte_spec
#' @export
tteplan_apply_exclusions <- function(skeleton, spec, enrollment_spec) {
  built <- .tte_build_exclusion_specs(skeleton, spec, enrollment_spec)
  skeleton <- built$skeleton
  skeleton <- .tte_apply_eligibility_batch(
    skeleton,
    built$grouped_specs,
    id_col = "id"
  )
  skeleton <- skeleton_eligible_combine(skeleton, built$eligible_cols)
  data.table::setattr(skeleton, "eligible_cols", built$eligible_cols)
  return(skeleton)
}


#' Build the batch spec of one washout
#'
#' The one construction of a washout's eligibility column. The compiler builds
#' it for all four rule blocks. The prevalent-user guard in
#' [tteplan_validate_spec()] evaluates the same specification, so the guard
#' measures what the skeleton will hold.
#'
#' @param impl An implementation list, after `.normalize_source_variable()` and
#'   the `window_weeks` conversion.
#' @return One spec entry for `.tte_apply_eligibility_batch()`.
#' @noRd
.tte_washout_batch_spec <- function(impl) {
  window <- impl$window_weeks
  return(list(
    col_name = .tte_washout_col_name(impl),
    type = if (identical(impl[["type"]], "only_prior_value")) {
      "windowed_only_obs"
    } else {
      "windowed_no_obs"
    },
    source_var = impl$source_variable_combined,
    value = impl[["value"]],
    # `as.integer()` of Inf, or of a window above .Machine$integer.max, is NA.
    # Every lifetime window therefore takes the sentinel the batch evaluator
    # reads as "every prior week".
    window_weeks = if (window >= 99999) 99999L else as.integer(window)
  ))
}


#' Build the batch spec of one inclusion criterion
#'
#' @param type The entry's rule type, from `.tte_entry_type()`.
#' @param impl An implementation list, after `.normalize_source_variable()` and
#'   the `window_weeks` conversion.
#' @return One spec entry for `.tte_apply_eligibility_batch()`.
#' @noRd
.tte_inclusion_batch_spec <- function(type, impl) {
  if (!identical(type, "has_event")) {
    return(.tte_washout_batch_spec(impl))
  }
  window <- impl$window_weeks
  # negate_final = TRUE: the evaluator emits `.any_prior_in_spans(...)`
  # without the negation, which is has-event semantics, without the temp-col
  # round-trip.
  return(list(
    col_name = .tte_has_event_col_name(impl),
    type = "windowed",
    source_var = impl$source_variable_combined,
    window_weeks = if (window >= 99999) 99999L else as.integer(window),
    negate_final = TRUE
  ))
}


#' Format a window value as a label for column names
#'
#' @param window_weeks Numeric: weeks or Inf.
#' @return Character: "everbefore" for Inf, "{weeks}wk" otherwise.
#' @noRd
.window_label <- function(window_weeks) {
  return(
    if (is.infinite(window_weeks)) "everbefore" else paste0(window_weeks, "wk")
  )
}


#' Normalize source_variable to a character vector and derive a combined name
#'
#' YAML lists become R lists; this ensures we always work with character vectors.
#' If multiple variables, `source_variable_combined` is the `__`-joined name.
#' If single, `source_variable_combined` equals `source_variable`.
#'
#' @param impl The implementation list from a spec entry.
#' @return The implementation list with `source_variable` as character vector
#'   and `source_variable_combined` as a single string.
#' @noRd
.normalize_source_variable <- function(impl) {
  sv <- impl$source_variable
  if (is.list(sv)) {
    sv <- unlist(sv)
  }
  impl$source_variable <- as.character(sv)
  impl$source_variable_combined <- paste(impl$source_variable, collapse = "__")
  return(impl)
}


#' Ensure a combined source variable column exists on the skeleton
#'
#' If `source_variable` has multiple elements, creates (or overwrites) the
#' combined column as the row-wise OR. If single, does nothing.
#'
#' @param skeleton A data.table.
#' @param impl Implementation list (after `.normalize_source_variable()`).
#' @return The skeleton (modified by reference).
#' @noRd
# The caller MUST assign the return value. `:=` on a table with no free
# column slot builds a NEW table and rebinds this function's own local, so
# the caller's binding would otherwise keep a table without the column.
.ensure_combined_column <- function(skeleton, impl) {
  sv <- impl$source_variable
  if (length(sv) > 1L) {
    combined <- impl$source_variable_combined
    if (!combined %in% names(skeleton)) {
      skeleton <- .grow_dt_alloc(skeleton, 1L)
    }
    skeleton[, (combined) := Reduce(`|`, .SD), .SDcols = sv]
  }
  return(skeleton)
}
