# =============================================================================
# export_tables helpers (internal)
# =============================================================================

#' The clock that the Provenance sheet reads for "Exported at"
#'
#' One seam for the export time, so a test can pin it and compare two
#' workbooks cell by cell.
#'
#' @return `Sys.time()`.
#' @noRd
.export_timestamp <- function() {
  return(Sys.time())
}

#' @noRd
.write_provenance <- function(wb, plan) {
  openxlsx::addWorksheet(wb, "Provenance")
  spec <- plan$spec
  impl <- if (!is.null(spec)) spec$study$implementation else NULL

  rows <- list()
  add <- function(item, value) {
    return(
      rows[[length(rows) + 1L]] <<- data.table::data.table(
        Item = item,
        Value = as.character(value)
      )
    )
  }
  fmt_time <- .provenance_fmt_time

  add("Exported at", format(.export_timestamp(), "%Y-%m-%d %H:%M:%S"))
  add("Project", plan$project_prefix)
  if (!is.null(spec)) {
    .provenance_add_spec_rows(add, spec, impl)
  }
  add("", "")
  add("RegistryStudy created", fmt_time(plan$registry_study_created_at))
  add("Skeletons created", fmt_time(plan$skeleton_created_at))
  add("TTEPlan created", fmt_time(plan$created_at))
  add("", "")
  add("Skeleton files", as.character(length(plan$skeleton_files)))
  n_exp <- plan$expected_skeleton_file_count
  if (!is.null(n_exp)) {
    add("Expected skeleton files", as.character(n_exp))
  }
  if (!is.null(plan$expected_n_ids)) {
    add("Individuals", format(plan$expected_n_ids, big.mark = ","))
  }
  add("Admin censoring (isoyearweek)", plan$global_max_isoyearweek)
  add("Period width (weeks)", as.character(plan$period_width))
  reported <- .plan_ett_reported(plan)
  add("Enrollments", as.character(length(unique(reported$enrollment_id))))
  add("ETTs", as.character(nrow(reported)))
  add("", "")
  add("R version", R.version.string)
  add("swereg version (export)", as.character(utils::packageVersion("swereg")))
  computing <- .plan_computing_versions(plan)
  add("swereg version (s2)", .plan_format_versions(computing$s2))
  add("swereg version (s3)", .plan_format_versions(computing$s3))
  add("data.table version", as.character(utils::packageVersion("data.table")))

  if (!is.null(plan$spec_reloaded_at)) {
    .provenance_add_reload_rows(add, plan)
  }

  dt <- data.table::rbindlist(rows)
  openxlsx::writeData(
    wb,
    "Provenance",
    dt,
    headerStyle = openxlsx::createStyle(
      textDecoration = "bold"
    )
  )
  return(openxlsx::setColWidths(
    wb,
    "Provenance",
    cols = 1:2,
    widths = c(30, 60)
  ))
}

# A time stamp of the Provenance sheet. An absent timestamp prints as an empty
# cell. `format(NA, "%Y-%m-%d")` reads the format string as the `trim`
# argument of `format.default()` and stops with `invalid 'trim' argument`, so
# a plan built without a RegistryStudy could not export at all.
.provenance_fmt_time <- function(x) {
  if (is.null(x) || length(x) == 0L || !inherits(x, c("POSIXct", "Date"))) {
    return(NA_character_)
  }
  return(format(x, "%Y-%m-%d %H:%M:%S"))
}

# The spec rows of the Provenance sheet. `add` is the row writer of
# `.write_provenance()`. The version, date and status rows appear only when
# `impl` has them.
.provenance_add_spec_rows <- function(add, spec, impl) {
  add("Study title", spec$study$title)
  add("Principal investigator", spec$study$principal_investigator)
  if (!is.null(impl$version)) {
    add("Spec version", impl$version)
  }
  if (!is.null(impl$date)) {
    add("Spec date", impl$date)
  }
  if (!is.null(impl$status)) {
    add("Spec status", impl$status)
  }
  return(invisible(NULL))
}

# The spec reload rows of the Provenance sheet. `add` is the row writer of
# `.write_provenance()`. The skipped-changes row appears only when the reload
# skipped a structural change.
.provenance_add_reload_rows <- function(add, plan) {
  add("", "")
  add("Spec reloaded at", format(plan$spec_reloaded_at, "%Y-%m-%d %H:%M:%S"))
  if (length(plan$spec_reload_skipped_diffs) > 0L) {
    add(
      "Spec reload - skipped (structural)",
      paste(plan$spec_reload_skipped_diffs, collapse = "; ")
    )
  }
  return(invisible(NULL))
}

#' Render a global inclusion criterion's window for a human reader
#'
#' `.tte_normalize_global_inclusion()` derives `window_weeks` and leaves
#' `window` as the spec wrote it. A criterion that declares no `window` takes
#' the lifetime default, and `.format_window_human()` reads `window` alone. It
#' reports "(not specified)" for a window the spec does specify by default.
#' This falls back to `window_weeks`, which normalization always sets.
#'
#' @param impl A normalized `implementation` list.
#' @return A single string.
#' @noRd
.tte_inclusion_window_human <- function(impl) {
  w <- impl[["window"]] %||% impl[["window_weeks"]]
  if (is.numeric(w) && is.infinite(w)) {
    w <- "lifetime_before_baseline"
  }
  return(.format_window_human(list(window = w)))
}


#' Build a code lookup environment and variable formatter from a plan's
#' code_registry.
#'
#' @param plan A TTEPlan object with an optional `code_registry` field.
#' @param colorize Logical. If TRUE, wrap variable/code strings in ANSI
#'   color escapes (for terminal). If FALSE, return plain text (for Excel).
#' @return A list with `lookup` (environment or NULL) and `fmt_var` (function).
#' @noRd
.build_code_lookup <- function(plan, colorize = FALSE) {
  code_lookup <- .code_lookup_env(plan$code_registry)

  # Resolve combined variable names (e.g., "osd_c__can_c")
  .resolve_combined <- .code_lookup_resolver(code_lookup)

  if (colorize) {
    fmt_one <- .code_lookup_fmt_ansi(code_lookup, .resolve_combined)
  } else {
    fmt_one <- .code_lookup_fmt_plain(code_lookup, .resolve_combined)
  }
  fmt_var <- function(var) {
    return(paste(vapply(var, fmt_one, character(1)), collapse = " + "))
  }

  return(list(lookup = code_lookup, fmt_var = fmt_var))
}


#' The code lookup environment of a code registry
#'
#' @param st The `code_registry` of a plan, or `NULL`.
#' @return An environment that maps each generated column to
#'   `"<codes> (<label>)"`, or `NULL` when the registry has no row.
#' @noRd
.code_lookup_env <- function(st) {
  code_lookup <- NULL
  if (!is.null(st) && nrow(st) > 0) {
    code_lookup <- new.env(parent = emptyenv())
    for (i in seq_len(nrow(st))) {
      cols <- strsplit(st$generated_columns[i], ", ")[[1]]
      for (col in cols) {
        code_lookup[[col]] <- paste0(st$codes[i], " (", st$label[i], ")")
      }
    }
  }
  return(code_lookup)
}


#' The resolver of combined variable names, such as "osd_c__can_c"
#'
#' @param code_lookup The environment from `.code_lookup_env()`, or `NULL`.
#' @return A function of one name. It returns the codes of the parts joined
#'   with " + ", or `NULL` for a name with one part.
#' @noRd
.code_lookup_resolver <- function(code_lookup) {
  return(function(var) {
    if (is.null(code_lookup)) {
      return(NULL)
    }
    parts <- strsplit(var, "__", fixed = TRUE)[[1]]
    if (length(parts) <= 1L) {
      return(NULL)
    }
    infos <- vapply(
      parts,
      function(p) {
        return(code_lookup[[p]] %||% p)
      },
      character(1)
    )
    return(paste(infos, collapse = " + "))
  })
}


#' The formatter of one variable name, with ANSI colour escapes
#'
#' @param code_lookup The environment from `.code_lookup_env()`, or `NULL`.
#' @param resolve The resolver from `.code_lookup_resolver()`.
#' @return A function of one name.
#' @noRd
.code_lookup_fmt_ansi <- function(code_lookup, resolve) {
  cyan <- function(x) paste0("\033[36m", x, "\033[0m")
  magenta <- function(x) paste0("\033[95m", x, "\033[0m")
  green <- function(x) paste0("\033[92m", x, "\033[0m")
  return(function(v) {
    if (is.null(code_lookup)) {
      return(v)
    }
    info <- code_lookup[[v]]
    if (is.null(info)) {
      info <- resolve(v)
    }
    if (!is.null(info)) {
      return(paste0(cyan(v), " <- ", magenta(info)))
    } else {
      return(green(v))
    }
  })
}


#' The formatter of one variable name, as plain text
#'
#' @param code_lookup The environment from `.code_lookup_env()`, or `NULL`.
#' @param resolve The resolver from `.code_lookup_resolver()`.
#' @return A function of one name.
#' @noRd
.code_lookup_fmt_plain <- function(code_lookup, resolve) {
  return(function(v) {
    if (is.null(code_lookup)) {
      return(v)
    }
    info <- code_lookup[[v]]
    if (is.null(info)) {
      info <- resolve(v)
    }
    if (!is.null(info)) return(paste0(v, " <- ", info)) else return(v)
  })
}

#' @noRd
.write_spec_summary <- function(wb, plan) {
  sht <- "Study Specification"
  openxlsx::addWorksheet(wb, sht)
  spec <- plan$spec
  if (is.null(spec)) {
    openxlsx::writeData(wb, sht, "No spec available.")
    return(invisible(NULL))
  }

  cl <- .build_code_lookup(plan, colorize = FALSE)
  # The rows accumulate in `acc`, in two columns: a = label, b = value.
  acc <- .spec_sheet_acc(cl$lookup)
  .spec_sheet_legend(acc)
  .spec_sheet_study(acc, spec, plan)
  .spec_sheet_follow_up(acc, spec)
  .spec_sheet_global_inclusion(acc, spec)
  .spec_sheet_global_exclusion(acc, spec)
  .spec_sheet_confounders(acc, spec, plan)
  .spec_sheet_rules(acc, spec, plan)
  .spec_sheet_outcomes(acc, spec)
  .spec_sheet_enrollments(acc, spec)
  return(.spec_sheet_write(wb, sht, acc$rows))
}

#' The cell styles of the Study Specification sheet, by role.
#'
#' @return A named list of `openxlsx` styles. The names drop the `st_`
#'   prefix.
#' @noRd
.spec_sheet_styles <- function() {
  # -- styles (matching console ANSI colours) --------------------------------
  st_header <- openxlsx::createStyle(textDecoration = "bold", fontSize = 13)
  st_item <- openxlsx::createStyle(textDecoration = "bold", indent = 1)
  st_sub_item <- openxlsx::createStyle(textDecoration = "bold", indent = 3)
  st_label <- openxlsx::createStyle(indent = 3)
  st_sub_label <- openxlsx::createStyle(indent = 5)
  st_cyan <- openxlsx::createStyle(fontColour = "#008B8B")
  st_magenta <- openxlsx::createStyle(fontColour = "#8B008B")
  st_green <- openxlsx::createStyle(fontColour = "#006400")
  st_yellow <- openxlsx::createStyle(fontColour = "#B8860B")
  st_codes <- openxlsx::createStyle(fontColour = "#8B008B", indent = 5)
  # Inclusion (green) / exclusion (red) col-A styles
  st_incl_item <- openxlsx::createStyle(
    textDecoration = "bold",
    indent = 1,
    fontColour = "#006400"
  )
  st_incl_sub_item <- openxlsx::createStyle(
    textDecoration = "bold",
    indent = 3,
    fontColour = "#006400"
  )
  st_incl_label <- openxlsx::createStyle(indent = 3, fontColour = "#006400")
  st_incl_sub_label <- openxlsx::createStyle(indent = 5, fontColour = "#006400")
  st_excl_item <- openxlsx::createStyle(
    textDecoration = "bold",
    indent = 1,
    fontColour = "#8B0000"
  )
  st_excl_sub_item <- openxlsx::createStyle(
    textDecoration = "bold",
    indent = 3,
    fontColour = "#8B0000"
  )
  st_excl_label <- openxlsx::createStyle(indent = 3, fontColour = "#8B0000")
  st_excl_sub_label <- openxlsx::createStyle(indent = 5, fontColour = "#8B0000")
  # Sub-sub level (one indent deeper): used for named criteria nested under
  # additional_inclusion / additional_exclusion section headers, and their
  # child key-value rows. Without this level the criterion names render at
  # the same indent as their parent header.
  st_sub_sub_item <- openxlsx::createStyle(textDecoration = "bold", indent = 5)
  st_sub_sub_label <- openxlsx::createStyle(indent = 7)
  st_incl_sub_sub_item <- openxlsx::createStyle(
    textDecoration = "bold",
    indent = 5,
    fontColour = "#006400"
  )
  st_incl_sub_sub_label <- openxlsx::createStyle(
    indent = 7,
    fontColour = "#006400"
  )
  st_excl_sub_sub_item <- openxlsx::createStyle(
    textDecoration = "bold",
    indent = 5,
    fontColour = "#8B0000"
  )
  st_excl_sub_sub_label <- openxlsx::createStyle(
    indent = 7,
    fontColour = "#8B0000"
  )
  return(list(
    header = st_header,
    item = st_item,
    sub_item = st_sub_item,
    label = st_label,
    sub_label = st_sub_label,
    cyan = st_cyan,
    magenta = st_magenta,
    green = st_green,
    yellow = st_yellow,
    codes = st_codes,
    incl_item = st_incl_item,
    incl_sub_item = st_incl_sub_item,
    incl_label = st_incl_label,
    incl_sub_label = st_incl_sub_label,
    excl_item = st_excl_item,
    excl_sub_item = st_excl_sub_item,
    excl_label = st_excl_label,
    excl_sub_label = st_excl_sub_label,
    sub_sub_item = st_sub_sub_item,
    sub_sub_label = st_sub_sub_label,
    incl_sub_sub_item = st_incl_sub_sub_item,
    incl_sub_sub_label = st_incl_sub_sub_label,
    excl_sub_sub_item = st_excl_sub_sub_item,
    excl_sub_sub_label = st_excl_sub_sub_label
  ))
}

#' A new row accumulator for the Study Specification sheet.
#'
#' @param code_lookup The `lookup` element of `.build_code_lookup()`.
#' @return An environment: `rows`, the row count `r`, `code_lookup` and
#'   the styles `st`.
#' @noRd
.spec_sheet_acc <- function(code_lookup) {
  acc <- new.env(parent = emptyenv())
  acc$rows <- list()
  acc$r <- 0L
  acc$code_lookup <- code_lookup
  acc$st <- .spec_sheet_styles()
  return(acc)
}

#' Append one row, `list(a, b, sa, sb)`, to the accumulator.
#'
#' @param acc The accumulator from `.spec_sheet_acc()`.
#' @param a,b The cell values of columns A and B.
#' @param sa,sb The styles of the two cells, or NULL.
#' @return `invisible(NULL)`.
#' @noRd
.spec_sheet_push <- function(acc, a, b, sa, sb) {
  acc$r <- acc$r + 1L
  acc$rows[[acc$r]] <- list(a = a, b = b, sa = sa, sb = sb)
  return(invisible(NULL))
}

#' The codes of a combined variable `a__b`, joined with ` + `, or NULL.
#' @noRd
.spec_sheet_resolve_combined <- function(code_lookup, var) {
  if (is.null(code_lookup)) {
    return(NULL)
  }
  parts <- strsplit(var, "__", fixed = TRUE)[[1]]
  if (length(parts) <= 1L) {
    return(NULL)
  }
  infos <- vapply(
    parts,
    function(p) {
      return(code_lookup[[p]] %||% p)
    },
    character(1)
  )
  return(paste(infos, collapse = " + "))
}

#' One variable and its code annotation, or `NA` when it has none.
#' @noRd
.spec_sheet_resolve_one <- function(code_lookup, v) {
  if (is.null(code_lookup)) {
    return(list(var = v, codes = NA_character_))
  }
  info <- code_lookup[[v]]
  if (is.null(info)) {
    combined <- .spec_sheet_resolve_combined(code_lookup, v)
    if (!is.null(combined)) {
      return(list(var = v, codes = combined))
    }
    return(list(var = v, codes = NA_character_))
  }
  return(list(var = v, codes = info))
}

#' The column A style of a label row.
#'
#' tint: NULL (default), "incl" (green), "excl" (red)
#' sub_sub overrides sub. sub_sub = TRUE → indent 7. sub = TRUE → indent 5.
#' Neither → indent 3.
#' @noRd
.spec_sheet_pick_sa <- function(st, sub, tint, sub_sub = FALSE) {
  if (sub_sub) {
    if (identical(tint, "incl")) {
      return(st$incl_sub_sub_label)
    } else if (identical(tint, "excl")) {
      return(st$excl_sub_sub_label)
    } else {
      return(st$sub_sub_label)
    }
  } else if (identical(tint, "incl")) {
    if (sub) return(st$incl_sub_label) else return(st$incl_label)
  } else if (identical(tint, "excl")) {
    if (sub) return(st$excl_sub_label) else return(st$excl_label)
  } else {
    if (sub) return(st$sub_label) else return(st$label)
  }
}

#' The style that matches a tint: `incl`, `excl`, or neither.
#' @noRd
.spec_sheet_tinted <- function(tint, incl, excl, plain) {
  if (identical(tint, "incl")) {
    return(incl)
  } else if (identical(tint, "excl")) {
    return(excl)
  }
  return(plain)
}

#' Add a header row.
#' @noRd
.spec_sheet_add_header <- function(acc, text) {
  return(.spec_sheet_push(acc, text, NA_character_, acc$st$header, NULL))
}

#' Add a bold item row.
#' @noRd
.spec_sheet_add_item <- function(acc, text, tint = NULL) {
  sa <- .spec_sheet_tinted(
    tint,
    acc$st$incl_item,
    acc$st$excl_item,
    acc$st$item
  )
  return(.spec_sheet_push(acc, text, NA_character_, sa, NULL))
}

#' Add a bold sub-item row.
#' @noRd
.spec_sheet_add_sub_item <- function(acc, text, tint = NULL) {
  sa <- .spec_sheet_tinted(
    tint,
    acc$st$incl_sub_item,
    acc$st$excl_sub_item,
    acc$st$sub_item
  )
  return(.spec_sheet_push(acc, text, NA_character_, sa, NULL))
}

#' Add a bold criterion-name row, one indent deeper than a sub-item.
#'
#' It MAY carry an inline value in column B, as in "Age range: 54 - 60",
#' where the criterion has no child key-value rows.
#' @noRd
.spec_sheet_add_sub_sub_item <- function(
  acc,
  text,
  value = NA_character_,
  tint = NULL
) {
  sa <- .spec_sheet_tinted(
    tint,
    acc$st$incl_sub_sub_item,
    acc$st$excl_sub_sub_item,
    acc$st$sub_sub_item
  )
  return(.spec_sheet_push(acc, text, value, sa, NULL))
}

#' Add a blank row.
#' @noRd
.spec_sheet_add_blank <- function(acc) {
  return(.spec_sheet_push(acc, "", NA_character_, NULL, NULL))
}

#' Add a label and value row.
#' @noRd
.spec_sheet_add_kv <- function(
  acc,
  label,
  value,
  sub = FALSE,
  sub_sub = FALSE,
  tint = NULL
) {
  sa <- .spec_sheet_pick_sa(acc$st, sub, tint, sub_sub)
  return(.spec_sheet_push(acc, label, value, sa, NULL))
}

#' Add a label and value row with the value in yellow.
#' @noRd
.spec_sheet_add_yellow <- function(
  acc,
  label,
  value,
  sub = FALSE,
  sub_sub = FALSE,
  tint = NULL
) {
  sa <- .spec_sheet_pick_sa(acc$st, sub, tint, sub_sub)
  return(.spec_sheet_push(acc, label, value, sa, acc$st$yellow))
}

#' Add one variable row, and its code annotation row when it has one.
#'
#' @param p The list from `.spec_sheet_resolve_one()`.
#' @noRd
.spec_sheet_add_resolved <- function(acc, a, b, p, sa) {
  has_codes <- !is.na(p$codes)
  .spec_sheet_push(acc, a, b, sa, if (has_codes) acc$st$cyan else acc$st$green)
  if (has_codes) {
    .spec_sheet_push(
      acc,
      NA_character_,
      paste0("\u21b3 ", p$codes),
      NULL,
      acc$st$codes
    )
  }
  return(invisible(NULL))
}

#' Add the rows of every variable after the first, each on its own row.
#' @noRd
.spec_sheet_add_rest <- function(acc, var) {
  if (length(var) > 1L) {
    for (v in var[-1L]) {
      pv <- .spec_sheet_resolve_one(acc$code_lookup, v)
      .spec_sheet_add_resolved(acc, NA_character_, pv$var, pv, NULL)
    }
  }
  return(invisible(NULL))
}

#' Add the rows of one or more variables. The first row carries the label.
#' @noRd
.spec_sheet_add_var <- function(
  acc,
  label,
  var,
  sub = FALSE,
  sub_sub = FALSE,
  tint = NULL
) {
  p1 <- .spec_sheet_resolve_one(acc$code_lookup, var[1])
  sa <- .spec_sheet_pick_sa(acc$st, sub, tint, sub_sub)
  .spec_sheet_add_resolved(acc, label, p1$var, p1, sa)
  return(.spec_sheet_add_rest(acc, var))
}

#' Add the rows of a derived variable. The first row reads
#' `derived <- source`, and carries the label.
#' @noRd
.spec_sheet_add_derived_var <- function(
  acc,
  label,
  derived,
  source_var,
  sub = FALSE,
  sub_sub = FALSE,
  tint = NULL
) {
  p1 <- .spec_sheet_resolve_one(acc$code_lookup, source_var[1])
  sa <- .spec_sheet_pick_sa(acc$st, sub, tint, sub_sub)
  .spec_sheet_add_resolved(acc, label, paste0(derived, " <- ", p1$var), p1, sa)
  return(.spec_sheet_add_rest(acc, source_var))
}

#' Add one row as given.
#' @noRd
.spec_sheet_add_row <- function(acc, a, b, sa, sb) {
  return(.spec_sheet_push(acc, a, b, sa, sb))
}

#' The Colour legend section.
#'
#' @return `invisible(NULL)`.
#' @noRd
.spec_sheet_legend <- function(acc) {
  .spec_sheet_add_header(acc, "Colour legend")
  .spec_sheet_add_row(
    acc,
    "Variable name (resolved)",
    "e.g. osd_f64",
    NULL,
    acc$st$cyan
  )
  .spec_sheet_add_row(
    acc,
    "Code annotation",
    paste0("\u21b3 F64 (swereg::add_diagnoses)"),
    NULL,
    acc$st$codes
  )
  .spec_sheet_add_row(
    acc,
    "Variable name (unresolved)",
    "e.g. rd_age_continuous",
    NULL,
    acc$st$green
  )
  .spec_sheet_add_row(
    acc,
    "Categories / arm values",
    "e.g. drug_a",
    NULL,
    acc$st$yellow
  )
  .spec_sheet_add_row(
    acc,
    "Inclusion criterion",
    NA_character_,
    acc$st$incl_item,
    NULL
  )
  .spec_sheet_add_row(
    acc,
    "Exclusion criterion",
    NA_character_,
    acc$st$excl_item,
    NULL
  )
  .spec_sheet_add_blank(acc)
  return(invisible(NULL))
}

#' The Study section.
#'
#' @return `invisible(NULL)`.
#' @noRd
.spec_sheet_study <- function(acc, spec, plan) {
  .spec_sheet_add_header(acc, "Study")
  .spec_sheet_add_kv(acc, "Title:", spec$study$title)
  .spec_sheet_add_kv(acc, "PI:", spec$study$principal_investigator)
  if (!is.null(spec$study$design)) {
    .spec_sheet_add_kv(acc, "Design:", spec$study$design)
  }
  impl <- spec$study$implementation
  if (!is.null(impl$version)) {
    .spec_sheet_add_kv(acc, "Version:", impl$version)
  }
  if (!is.null(plan$global_max_isoyearweek)) {
    .spec_sheet_add_kv(acc, "Admin censoring:", plan$global_max_isoyearweek)
  }
  if (!is.null(spec[["death_var"]])) {
    .spec_sheet_add_kv(acc, "Death column:", spec[["death_var"]])
  }
  .spec_sheet_add_blank(acc)
  return(invisible(NULL))
}

#' The Follow-up section.
#'
#' @return `invisible(NULL)`.
#' @noRd
.spec_sheet_follow_up <- function(acc, spec) {
  .spec_sheet_add_header(acc, "Follow-up")
  invisible(lapply(
    .spec_sheet_follow_up_rows(spec, acc$st$label, acc$st$sub_label),
    function(rw) .spec_sheet_add_row(acc, rw$a, rw$b, rw$sa, rw$sb)
  ))
  # The three censoring models of `s6_ipcw_pp()`, in the order it fits them.
  .spec_sheet_add_kv(
    acc,
    "Per-protocol censoring weights:",
    paste(
      "Three models in each arm.",
      "An interval ends early where a confounder changes, so a deviation is",
      "modelled with the confounders up to the week before it.",
      "Loss: fitted on the intervals without an outcome or a competing death.",
      "Deviation: fitted on those intervals that were not lost.",
      "Deviation at time zero: a logistic model fitted on every person-trial,",
      "including those that deviate at time zero and have no follow-up."
    )
  )
  .spec_sheet_add_blank(acc)
  return(invisible(NULL))
}

#' The global Inclusion criteria section.
#'
#' @return `invisible(NULL)`.
#' @noRd
.spec_sheet_global_inclusion <- function(acc, spec) {
  # The `criteria` container applies to every enrollment, so it renders once
  # here and never inside the enrollment loop below. Same three rows as an
  # exclusion criterion: name, variable, window.
  .spec_sheet_add_header(acc, "Inclusion criteria (global)")
  iso <- spec$inclusion_criteria$isoyears
  .spec_sheet_add_kv(
    acc,
    "Isoyears:",
    paste0(iso[1], " - ", iso[2]),
    tint = "incl"
  )
  for (ic in spec[["inclusion_criteria"]][["criteria"]] %||% list()) {
    .spec_sheet_add_item(acc, ic$name, tint = "incl")
    .spec_sheet_add_var(
      acc,
      "Variable:",
      ic$implementation$source_variable_combined %||%
        ic$implementation$source_variable,
      tint = "incl"
    )
    .spec_sheet_add_kv(
      acc,
      "Window:",
      .tte_inclusion_window_human(ic$implementation),
      tint = "incl"
    )
  }
  .spec_sheet_add_blank(acc)
  return(invisible(NULL))
}

#' The global Exclusion criteria section.
#'
#' @return `invisible(NULL)`.
#' @noRd
.spec_sheet_global_exclusion <- function(acc, spec) {
  .spec_sheet_add_header(acc, "Exclusion criteria (global)")
  for (ec in spec$exclusion_criteria) {
    .spec_sheet_add_item(acc, ec$name, tint = "excl")
    .spec_sheet_add_var(
      acc,
      "Variable:",
      ec$implementation$source_variable_combined %||%
        ec$implementation$source_variable,
      tint = "excl"
    )
    .spec_sheet_add_kv(
      acc,
      "Window:",
      .format_window_human(ec$implementation),
      tint = "excl"
    )
  }
  .spec_sheet_add_blank(acc)
  return(invisible(NULL))
}

#' The Confounders section.
#'
#' @return `invisible(NULL)`.
#' @noRd
.spec_sheet_confounders <- function(acc, spec, plan) {
  .spec_sheet_add_header(acc, "Confounders")
  # standing_methods.calendar_time is the first confounder entry. The outcome
  # model adjusts for calendar time through a term in the trial
  # (`enrollment_period_id`, from `.tte_time_term()`). The denominators of the
  # loss and deviation censoring models adjust for it through a term in the
  # calendar period (`period_id`). The time-zero censoring model and the
  # treatment model hold the same trial term as the outcome model. An authored
  # `note` replaces this text.
  sm_ct <- spec$standing_methods$calendar_time
  if (!is.null(sm_ct) && identical(sm_ct$handling, "auto-adjusted")) {
    .spec_sheet_add_item(acc, "Calendar time at trial registration")
    .spec_sheet_add_kv(
      acc,
      "Handling:",
      sm_ct$note %||%
        paste(
          "Adjusted for in the outcome model, the treatment model and the",
          "time-zero censoring model through a term in the trial: a natural",
          "spline for 4 or more trials, a factor for 2 or 3 trials,",
          "and no term for 1 trial. Also adjusted for in the denominators of",
          "the loss and deviation censoring models, through a term in the",
          "calendar period of follow-up. In the treatment model and the",
          "time-zero censoring model, a factor or a linear term replaces a spline",
          "that cannot be fitted."
        )
    )
  }
  # The frozen rare-condition decision marks each confounder it excluded.
  sparse_excluded <- .tte_sparse_report(plan)$excluded_vars
  for (conf in spec$confounders) {
    cimpl <- conf$implementation
    # The spec reader accepts a confounder without a `name`. Such a row shows
    # its variable, so the sheet never gets an empty item.
    .spec_sheet_add_item(
      acc,
      paste0(
        conf$name %||% cimpl$variable,
        if (isTRUE(cimpl$variable %in% sparse_excluded)) {
          " (excluded by the rare-condition rule)"
        }
      )
    )
    if (isTRUE(cimpl$computed)) {
      sv_display <- cimpl$source_variable_combined %||% cimpl$source_variable
      derived <- cimpl$variable %||% sv_display
      .spec_sheet_add_derived_var(acc, "Variable:", derived, sv_display)
      .spec_sheet_add_kv(acc, "Window:", .format_window_human(cimpl))
    } else {
      .spec_sheet_add_var(acc, "Variable:", cimpl$variable)
    }
    if (!is.null(conf$categories)) {
      .spec_sheet_add_yellow(
        acc,
        "Categories:",
        paste(conf$categories, collapse = ", ")
      )
    }
  }
  .spec_sheet_add_blank(acc)
  return(invisible(NULL))
}

#' The Rare-condition rule and the Minimum-events rule sections.
#'
#' @return `invisible(NULL)`.
#' @noRd
.spec_sheet_rules <- function(acc, spec, plan) {
  # -- Rare-condition rule --------------------------------------------------
  # The rule, the excluded conditions and the final adjustment set, from the
  # frozen decision. A spec without a rare_condition_rule adds no row.
  invisible(lapply(
    .tte_sparse_spec_rows(plan, acc$st$header, acc$st$label),
    function(rw) .spec_sheet_add_row(acc, rw$a, rw$b, rw$sa, rw$sb)
  ))

  # -- Minimum-events rule --------------------------------------------------
  invisible(lapply(
    .spec_sheet_rule_rows(spec, acc$st$header, acc$st$label),
    function(rw) .spec_sheet_add_row(acc, rw$a, rw$b, rw$sa, rw$sb)
  ))
  return(invisible(NULL))
}

#' The Outcomes section.
#'
#' @return `invisible(NULL)`.
#' @noRd
.spec_sheet_outcomes <- function(acc, spec) {
  .spec_sheet_add_header(acc, "Outcomes")
  for (out in spec$outcomes) {
    .spec_sheet_add_item(acc, out$name)
    .spec_sheet_add_var(acc, "Variable:", out$implementation$variable)
  }
  .spec_sheet_add_blank(acc)
  return(invisible(NULL))
}

#' The Enrollments section.
#'
#' @return `invisible(NULL)`.
#' @noRd
.spec_sheet_enrollments <- function(acc, spec) {
  .spec_sheet_add_header(acc, "Enrollments")
  for (enr in spec$enrollments) {
    .spec_sheet_add_item(acc, paste0(enr$id, ": ", enr$name))

    # Treatment
    .spec_sheet_add_sub_item(acc, "Treatment:")
    tx <- enr$treatment
    .spec_sheet_add_var(
      acc,
      "Variable:",
      tx$implementation$variable,
      sub = TRUE
    )
    .spec_sheet_add_yellow(
      acc,
      "Intervention:",
      paste0(
        tx$arms$intervention,
        " <- ",
        tx$implementation$intervention_value
      ),
      sub = TRUE
    )
    .spec_sheet_add_yellow(
      acc,
      "Comparator:",
      paste0(tx$arms$comparator, " <- ", tx$implementation$comparator_value),
      sub = TRUE
    )
    .spec_sheet_add_kv(
      acc,
      "Comparator-to-intervention ratio:",
      paste0(tx$implementation$comparator_to_intervention_ratio, ":1"),
      sub = TRUE
    )

    # Additional inclusion
    # Each named criterion (age_range, has_event, no_prior_value,
    # only_prior_value) is rendered one indent deeper than its parent
    # "Additional inclusion:" header. Child key-value rows (Variable, Rule,
    # Window) drop another indent further so the tree reads cleanly.
    if (!is.null(enr$additional_inclusion)) {
      .spec_sheet_add_sub_item(acc, "Additional inclusion:", tint = "incl")
      for (ai in enr$additional_inclusion) {
        .spec_sheet_additional_inclusion(acc, ai)
      }
    }

    # Additional exclusion (same indent rule as additional_inclusion)
    if (!is.null(enr$additional_exclusion)) {
      .spec_sheet_add_sub_item(acc, "Additional exclusion:", tint = "excl")
      for (ae in enr$additional_exclusion) {
        .spec_sheet_add_sub_sub_item(acc, ae$name, tint = "excl")
        .spec_sheet_add_var(
          acc,
          "Variable:",
          ae$implementation$source_variable_combined %||%
            ae$implementation$source_variable,
          sub_sub = TRUE,
          tint = "excl"
        )
        .spec_sheet_add_kv(
          acc,
          "Window:",
          .format_window_human(ae$implementation),
          sub_sub = TRUE,
          tint = "excl"
        )
      }
    }
  }
  return(invisible(NULL))
}

#' The rows of one additional inclusion criterion of an enrollment.
#'
#' @param ai One entry of `additional_inclusion`.
#' @return `invisible(NULL)`.
#' @noRd
.spec_sheet_additional_inclusion <- function(acc, ai) {
  ai_type <- .tte_entry_type(ai)
  rule <- .tte_washout_prose(ai$implementation)
  if (identical(ai_type, "age_range")) {
    .spec_sheet_add_sub_sub_item(
      acc,
      "Age range:",
      paste0(ai$min, " - ", ai$max),
      tint = "incl"
    )
  } else if (identical(ai_type, "isoyear_range")) {
    .spec_sheet_add_sub_sub_item(
      acc,
      "Isoyears:",
      paste0(ai$min, " - ", ai$max),
      tint = "incl"
    )
  } else if (isTRUE(ai_type %in% .TTE_INCLUSION_RULE_TYPES)) {
    .spec_sheet_add_sub_sub_item(acc, ai$name %||% rule, tint = "incl")
    .spec_sheet_add_var(
      acc,
      "Variable:",
      ai$implementation$source_variable_combined %||%
        ai$implementation$source_variable,
      sub_sub = TRUE,
      tint = "incl"
    )
    if (!is.null(rule)) {
      .spec_sheet_add_kv(acc, "Rule:", rule, sub_sub = TRUE, tint = "incl")
    }
    .spec_sheet_add_kv(
      acc,
      "Window:",
      .format_window_human(ai$implementation),
      sub_sub = TRUE,
      tint = "incl"
    )
  } else {
    .spec_sheet_add_sub_sub_item(acc, ai$name, tint = "incl")
  }
  return(invisible(NULL))
}

#' Write the rows to the sheet, style each cell, and set the column widths.
#'
#' @param rows The `rows` of the accumulator.
#' @return The value of `openxlsx::setColWidths()`.
#' @noRd
.spec_sheet_write <- function(wb, sht, rows) {
  col_a <- vapply(rows, function(x) x$a %||% NA_character_, character(1))
  col_b <- vapply(rows, function(x) x$b %||% NA_character_, character(1))
  dt <- data.table::data.table(` ` = col_a, `  ` = col_b)
  openxlsx::writeData(wb, sht, dt, colNames = FALSE)

  for (i in seq_along(rows)) {
    rw <- rows[[i]]
    if (!is.null(rw$sa)) {
      openxlsx::addStyle(wb, sht, rw$sa, rows = i, cols = 1L)
    }
    if (!is.null(rw$sb)) openxlsx::addStyle(wb, sht, rw$sb, rows = i, cols = 2L)
  }
  return(openxlsx::setColWidths(wb, sht, cols = 1:2, widths = c(35, 70)))
}


#' The Follow-up rows of the Study Specification sheet
#'
#' One row for each `follow_up` entry of the spec, with its weeks and its
#' enrollments. A part-year horizon gets a second row, from
#' `.tte_part_year_verdict()`. The feasibility horizon of
#' `feasibility_follow_up_weeks` follows, as `$print_spec_summary()` shows it,
#' when it adds ETTs.
#'
#' @param spec The spec list.
#' @param st_label,st_sub_label The styles of a label and of an indented label.
#' @return A list of rows, each `list(a, b, sa, sb)`.
#' @noRd
.spec_sheet_follow_up_rows <- function(spec, st_label, st_sub_label) {
  row <- function(a, b, sa = st_label) {
    return(list(a = a, b = b, sa = sa, sb = NULL))
  }
  out <- list()
  for (fu in spec$follow_up) {
    out <- c(
      out,
      list(row(fu$label, paste0(fu$weeks, " weeks", .tte_follow_up_scope(fu))))
    )
    verdict <- .tte_part_year_verdict(spec, fu)
    if (!is.null(verdict)) {
      out <- c(out, list(row("Minimum-events verdict:", verdict, st_sub_label)))
    }
  }
  feas <- .tte_feasibility_enrollments(spec)
  if (!is.null(feas)) {
    all_ids <- vapply(spec$enrollments, function(e) as.character(e$id), "")
    scope <- if (setequal(feas$ids, all_ids)) {
      ""
    } else {
      .tte_follow_up_scope(list(only_enrollments = feas$ids))
    }
    out <- c(
      out,
      list(row(
        "Feasibility horizon:",
        paste0(feas$fu$weeks, " weeks, minimum-events rule only", scope)
      ))
    )
  }
  return(out)
}


#' The Minimum-events rule rows of the Study Specification sheet
#'
#' The threshold `min_expected_events_per_arm_per_year` and the exempt
#' enrollments, where the spec sets them. A name MAY hold a comma, so the
#' names are joined with "; ".
#'
#' @param spec The spec list.
#' @param st_header,st_label The styles of a header and of a label.
#' @return A list of rows, each `list(a, b, sa, sb)`. Empty when the spec sets
#'   neither.
#' @noRd
.spec_sheet_rule_rows <- function(spec, st_header, st_label) {
  row <- function(a, b, sa = st_label) {
    return(list(a = a, b = b, sa = sa, sb = NULL))
  }
  min_events <- spec[["min_expected_events_per_arm_per_year"]]
  exempt <- .tte_exempt_enrollment_names(spec)
  if (is.null(min_events) && length(exempt) == 0L) {
    return(list())
  }
  out <- list(row("Minimum-events rule", NA_character_, st_header))
  if (!is.null(min_events)) {
    out <- c(
      out,
      list(row(
        "Min expected events:",
        paste0(format(min_events), " per arm, per follow-up year")
      ))
    )
  }
  if (length(exempt) > 0L) {
    out <- c(out, list(row("Exempt:", paste(exempt, collapse = "; "))))
  }
  return(c(out, list(row("", NA_character_, NULL))))
}


#' Write the preregistration workbook
#'
#' The body of `TTEPlan$excel_spec_summary()`. It writes the Study
#' Specification sheet, the Rare conditions sheet when the plan holds a
#' sparse decision, and the Target trial protocol sheet. Each sheet comes
#' from the writer `$export_tables()` uses. No writer here reads an s2 or s3
#' result, or outcome data, so the workbook can be written after s0.
#'
#' @param plan A `TTEPlan`.
#' @param path Character(1) or NULL, the output `.xlsx` path.
#' @param protocol_ett_id Character(1) or NULL, the protocol sheet ETT. NULL
#'   takes the first ETT of the grid.
#' @return The plan, invisibly.
#' @noRd
.plan_excel_spec_summary <- function(
  plan,
  path = NULL,
  protocol_ett_id = NULL
) {
  if (!requireNamespace("openxlsx", quietly = TRUE)) {
    stop(
      "Package 'openxlsx' is required. Install with: install.packages('openxlsx')",
      call. = FALSE
    )
  }
  if (is.null(plan$spec)) {
    stop("Plan has no spec.", call. = FALSE)
  }
  protocol_ett_id <- .plan_protocol_ett_id(plan, protocol_ett_id)
  if (is.null(path)) {
    path <- plan$spec_xlsx
    dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  }
  wb <- openxlsx::createWorkbook()
  .write_spec_summary(wb, plan)
  .write_sparse_conditions_sheet(wb, plan)
  .write_protocol_table(wb, "Target trial protocol", plan, protocol_ett_id)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  message("Spec summary saved to: ", path)
  return(invisible(plan))
}


#' Normalise the requested protocol ETT to one id, or to NULL
#'
#' An id the plan does not hold falls back with a warning, exactly as an
#' absent argument does. `$export_tables()` and `$excel_spec_summary()` share
#' this rule.
#'
#' @param plan A `TTEPlan`.
#' @param protocol_ett_id The requested ETT id, or NULL.
#' @return Character(1), or NULL.
#' @noRd
.plan_protocol_ett_id <- function(plan, protocol_ett_id) {
  if (length(protocol_ett_id) == 0L) {
    return(NULL)
  }
  protocol_ett_id <- as.character(protocol_ett_id)[1L]
  if (!protocol_ett_id %in% .plan_ett_reported(plan)$ett_id) {
    warning(
      "protocol_ett_id is not an ETT id of this plan (ignored): ",
      protocol_ett_id,
      call. = FALSE
    )
    return(NULL)
  }
  return(protocol_ett_id)
}
