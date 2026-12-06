#' Add quality registry data to skeleton
#'
#' Creates boolean skeleton columns from filter expressions evaluated against
#' quality registry data (e.g., Riksstroke, NKBC). Unlike [add_diagnoses()]
#' which matches ICD code prefixes, this function evaluates arbitrary R
#' expressions against the dataset columns.
#'
#' Each entry in \code{codes} produces one boolean column on the skeleton:
#' \itemize{
#'   \item \code{TRUE}: event indicator, TRUE on any week with a registry event
#'   \item \code{quote(expr)}: filter expression evaluated against dataset columns.
#'     TRUE when the expression evaluates to TRUE, FALSE otherwise (including NA).
#' }
#'
#' Multiple events in the same person-week are aggregated with \code{any()}.
#'
#' @param skeleton A data.table containing the main skeleton structure created
#'   by \code{\link{create_skeleton}}.
#' @param dataset A data.table containing quality registry data with person ID
#'   and a date column.
#' @param id_name Character string specifying the name of the ID variable in
#'   the dataset.
#' @param date_col Character string specifying the name of the date column in
#'   the dataset (must be Date or IDate class).
#' @param codes Named list of filter definitions. Names become variable names
#'   in skeleton. Values are either \code{TRUE} (event flag) or \code{quote()}
#'   expressions evaluated against dataset columns.
#'   Example: \code{list("stroke_event" = TRUE, "stroke_tia" = quote(tia == 1))}
#'   A name MUST NOT be a column the skeleton already has; the function stops
#'   if it is.
#'
#' @return The skeleton data.table is modified by reference with boolean
#'   variables added. New columns are FALSE on non-event weeks, and
#'   FALSE when filter expressions evaluate to NA (missing data).
#'
#'   The function also returns the skeleton, invisibly. The return is the
#'   object the caller passed, while that object has a free column slot for
#'   every new column. Past that point data.table cannot grow the column list
#'   in place, so the new columns land on the returned table alone. A caller
#'   that passes an expression rather than a variable MUST use the return
#'   value.
#'
#'   Any other name that pointed at the same table before the call is stale
#'   afterwards. R cannot grow a list in place. A growth therefore leaves the
#'   caller's binding on a NEW object, and every other name on the old one.
#'   Take an alias after the call, never before it.
#'
#' @examples
#' # Create fake data
#' data("fake_person_ids", package = "swereg")
#' skeleton <- create_skeleton(fake_person_ids[1:5], 2020, "2020-53")
#'
#' fake_registry <- data.table::data.table(
#'   lopnr = c(fake_person_ids[1], fake_person_ids[2]),
#'   event_date = as.Date(c("2020-03-15", "2020-06-20")),
#'   severity = c(5, 18),
#'   treated = c(1, 2)
#' )
#'
#' add_quality_registry(skeleton, fake_registry, "lopnr",
#'   date_col = "event_date",
#'   codes = list(
#'     "reg_event" = TRUE,
#'     "reg_severe" = quote(severity >= 15),
#'     "reg_treated" = quote(treated == 1)
#'   )
#' )
#'
#' @seealso \code{\link{add_diagnoses}} for ICD code matching,
#'   \code{\link{add_rx}} for prescription data
#' @family data_integration
#' @export
add_quality_registry <- function(
    skeleton,
    dataset,
    id_name,
    date_col,
    codes = list()
) {
  # Declare variables for data.table non-standard evaluation
  isoyearweek <- is_isoyear <- NULL

  # The caller's own expression and frame. `.ensure_dt_alloc()` writes the
  # grown skeleton back to that binding. See R/dt_alloc.R.
  skeleton_expr <- substitute(skeleton)
  caller_env <- parent.frame()

  # Validate inputs
  validate_skeleton_structure(skeleton)
  validate_id_column(dataset, id_name)

  .aqr_check_date_col(dataset, date_col)

  if (length(codes) == 0) {
    return(invisible(skeleton))
  }
  .aqr_check_new_cols(skeleton, names(codes))

  # Convert date to isoyearweek
  dataset[, isoyearweek := cstime::date_to_isoyearweek_c(get(date_col))]
  min_isoyearweek <- skeleton[is_isoyear == FALSE, min(isoyearweek)]
  dataset[
    isoyearweek < min_isoyearweek,
    isoyearweek := paste0(cstime::date_to_isoyear_c(get(date_col)), "-**")
  ]

  # Evaluate each filter expression
  for (i in seq_along(codes)) {
    nam <- names(codes)[i]
    expr <- codes[[i]]

    if (isTRUE(expr)) {
      # Event flag: all rows are TRUE
      dataset[, (nam) := TRUE]
    } else {
      # Anything other than a quoted expression stops here.
      .aqr_check_code(nam, expr)
      # Quoted expression: evaluate and coerce to logical
      result <- tryCatch(
        eval(expr, envir = dataset, enclos = parent.frame()),
        error = function(e) {
          stop(
            "Error evaluating expression for '", nam, "': ", e$message,
            "\nExpression: ", deparse(expr),
            "\nAvailable columns: ", paste(names(dataset), collapse = ", "), call. = FALSE
          )
        }
      )
      # NA → FALSE (missing = no evidence)
      result[is.na(result)] <- FALSE
      dataset[, (nam) := result]
    }
  }

  # Aggregate by (id, isoyearweek): any() per variable
  nam <- names(codes)
  txt <- paste0(
    "reduced <- dataset[, .(",
    paste0(nam, "=as.logical(max(", nam, "))", collapse = ", "),
    "), keyby=.(", id_name, ", isoyearweek)]"
  )
  eval(parse(text = txt))

  # Guarantee the column-slot headroom the join needs, before it runs. See
  # R/dt_alloc.R for the defect this prevents.
  skeleton <- .ensure_dt_alloc(
    skeleton,
    n_new = sum(!nam %in% names(skeleton)),
    x_expr = skeleton_expr,
    env = caller_env,
    fn_name = "add_quality_registry()"
  )

  # Left-join to skeleton
  nam_left <- paste0('"', paste0(nam, collapse = '","'), '"')
  nam_right <- paste0(nam, collapse = ",")
  txt <- paste0(
    'skeleton[reduced, on = c("id==', id_name,
    '","isoyearweek"), c(', nam_left, '):=.(', nam_right, ')]'
  )
  eval(parse(text = txt))

  # Fill non-matched weeks with FALSE
  .aqr_fill_false(skeleton, nam)

  # Clean up temporary columns from dataset
  dataset[, isoyearweek := NULL]
  .aqr_drop_cols(dataset, nam)

  return(invisible(skeleton))
}


# Helpers of add_quality_registry(). None of them reads the caller's frame,
# so the calls that capture it stay in add_quality_registry().

#' Stop unless the dataset holds the date column
#'
#' @param dataset The quality registry data.table.
#' @param date_col The name of the date column.
#' @return `NULL`, invisibly.
#' @noRd
.aqr_check_date_col <- function(dataset, date_col) {
  if (!date_col %in% names(dataset)) {
    stop(
      "date_col '", date_col, "' not found in dataset.\n",
      "Available columns: ", paste(names(dataset), collapse = ", "), call. = FALSE
    )
  }
  return(invisible(NULL))
}


#' Stop if a name in `codes` is already a skeleton column
#'
#' The join would read the skeleton's own column instead of the new one, so
#' new events would be lost (#75).
#'
#' @param skeleton The skeleton data.table.
#' @param nam The names of `codes`.
#' @return `NULL`, invisibly.
#' @noRd
.aqr_check_new_cols <- function(skeleton, nam) {
  existing <- intersect(nam, names(skeleton))
  if (length(existing) > 0L) {
    stop(
      "codes names that are already skeleton columns: ",
      paste(existing, collapse = ", "),
      ". Drop or rename those columns first.", call. = FALSE
    )
  }
  return(invisible(NULL))
}


#' Stop unless one entry of `codes` is a quoted expression
#'
#' @param nam The name of the entry.
#' @param expr The value of the entry, which is not `TRUE`.
#' @return `NULL`, invisibly.
#' @noRd
.aqr_check_code <- function(nam, expr) {
  if (!(is.call(expr) || is.name(expr))) {
    stop(
      "codes[['", nam, "']] must be TRUE or a quote() expression, got: ",
      class(expr)[1], call. = FALSE
    )
  }
  return(invisible(NULL))
}


#' Set each new skeleton column to FALSE where the join left NA
#'
#' @param skeleton The skeleton data.table, changed by reference.
#' @param nam The names of the new columns.
#' @return `NULL`, invisibly.
#' @noRd
.aqr_fill_false <- function(skeleton, nam) {
  for (i in nam) {
    skeleton[is.na(get(i)), (i) := FALSE]
  }
  return(invisible(NULL))
}


#' Remove the temporary filter columns from the dataset
#'
#' @param dataset The quality registry data.table, changed by reference.
#' @param nam The names of the temporary columns.
#' @return `NULL`, invisibly.
#' @noRd
.aqr_drop_cols <- function(dataset, nam) {
  for (i in nam) {
    dataset[, (i) := NULL]
  }
  return(invisible(NULL))
}
