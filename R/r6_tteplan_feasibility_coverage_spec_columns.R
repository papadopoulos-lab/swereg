# The helpers of `.tte_spec_columns()` in R/r6_tteplan_feasibility_coverage.R.
# Each helper returns a list of one-row data.tables, one per item, column and
# level that the spec reads.

#' The rows of one spec item
#'
#' @param scope Character(1), `"All"` or an enrollment id.
#' @param role Character(1), the role of the item.
#' @param name The name of the item, or `NULL` to use `variable`.
#' @param impl The implementation list of the item.
#' @param levels The levels of a character column, or `NULL`.
#' @param variable The variable of the item, or `NULL` to take it from `impl`.
#' @return A list of one-row data.tables. The list is empty when `impl` names
#'   no column.
#' @noRd
.tte_spec_column_rows <- function(
  scope,
  role,
  name,
  impl,
  levels = NULL,
  variable = NULL
) {
  cols <- unlist(impl[["source_variable"]] %||% impl[["variable"]])
  cols <- as.character(cols)
  if (length(cols) == 0L) {
    return(list())
  }
  variable <- variable %||%
    as.character(
      impl[["variable_combined"]] %||%
        impl[["variable"]] %||%
        impl[["source_variable_combined"]] %||%
        cols[1L]
    )[1L]
  if (!is.null(impl[["value"]]) && is.null(levels)) {
    levels <- as.character(impl[["value"]])
  }
  levels <- if (length(levels) == 0L) NA_character_ else as.character(levels)
  rows <- list()
  for (col in cols) {
    for (lv in levels) {
      rows[[length(rows) + 1L]] <- data.table::data.table(
        scope = scope,
        role = role,
        name = as.character(name %||% variable),
        variable = variable,
        column = col,
        level = lv
      )
    }
  }
  return(rows)
}


#' The rows of a list of rules: outcomes, inclusion or exclusion criteria
#'
#' @param entries A list of spec entries, each with `name` and
#'   `implementation`.
#' @param scope,role Character(1), as in `.tte_spec_column_rows()`.
#' @return A list of one-row data.tables.
#' @noRd
.tte_spec_columns_rule_rows <- function(entries, scope, role) {
  rows <- list()
  for (x in entries) {
    rows <- c(
      rows,
      .tte_spec_column_rows(scope, role, x$name, x$implementation)
    )
  }
  return(rows)
}


#' The rows of the confounders
#'
#' A confounder whose variable is a candidate of the rare-condition rule gets
#' the role `"Confounder (rare-condition candidate)"`.
#'
#' @param spec A spec from `tteplan_read_spec()`.
#' @return A list of one-row data.tables.
#' @noRd
.tte_spec_columns_confounder_rows <- function(spec) {
  rows <- list()
  cand <- as.character(unlist(spec$rare_condition_rule$candidates))
  for (cf in spec$confounders) {
    v <- as.character(cf$implementation[["variable"]] %||% NA_character_)[1L]
    role <- if (!is.na(v) && v %in% cand) {
      "Confounder (rare-condition candidate)"
    } else {
      "Confounder"
    }
    rows <- c(
      rows,
      .tte_spec_column_rows(
        "All",
        role,
        cf$name,
        cf$implementation,
        cf$categories,
        variable = v
      )
    )
  }
  return(rows)
}


#' The rows of one enrollment
#'
#' The additional inclusion and exclusion criteria, then the treatment. A
#' logical treatment contrast has no levels.
#'
#' @param enr One entry of `spec$enrollments`.
#' @return A list of one-row data.tables.
#' @noRd
.tte_spec_columns_enrollment_rows <- function(enr) {
  rows <- c(
    .tte_spec_columns_rule_rows(enr$additional_inclusion, enr$id, "Inclusion"),
    .tte_spec_columns_rule_rows(enr$additional_exclusion, enr$id, "Exclusion")
  )
  tx <- enr$treatment$implementation
  if (is.null(tx[["variable"]])) {
    return(rows)
  }
  vals <- c(tx[["intervention_value"]], tx[["comparator_value"]])
  if (is.logical(vals)) {
    vals <- NULL
  }
  return(c(
    rows,
    .tte_spec_column_rows(
      enr$id,
      "Treatment",
      paste(
        enr$treatment$arms$intervention,
        "vs",
        enr$treatment$arms$comparator
      ),
      list(variable = tx[["variable"]]),
      vals
    )
  ))
}
