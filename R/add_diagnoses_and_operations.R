#' Add cause of death data to skeleton
#'
#' Searches for specific ICD-10 cause of death codes in Swedish death registry data
#' and adds corresponding boolean variables to the skeleton. Can search in underlying
#' cause of death, multiple causes, or both.
#'
#' @param skeleton A data.table containing the main skeleton structure created by \code{\link{create_skeleton}}
#' @param dataset A data.table containing death registry data with cause of death codes.
#'   Must have columns for person ID, death date (dodsdat), and cause codes (ulorsak, morsak variables)
#' @param id_name Character string specifying the name of the ID variable in the dataset
#' @param cod_type Character string specifying which cause types to search:
#'   \itemize{
#'     \item "both" (default) - Search in both underlying (ulorsak) and multiple (morsak) causes
#'     \item "underlying" - Search only in underlying cause of death (ulorsak)
#'     \item "multiple" - Search only in multiple/contributing causes (morsak variables)
#'   }
#' @param codes Named list of ICD-10 code patterns. Names become column
#'   names in the skeleton; values are character vectors of code prefixes.
#'   A name MUST NOT be a column the skeleton already has; the function
#'   stops if it is.
#'
#'   Matching is **prefix-only** via \code{startsWith()}. A pattern like
#'   \code{"I21"} matches \code{"I21"}, \code{"I210"}, \code{"I219"}, etc.
#'   This is not regex -- characters such as \code{^}, \code{$} and
#'   \code{*} are taken literally and will not match anything. A bracket
#'   group such as \code{"I2[0-5]"} expands to its literal prefixes before
#'   the match.
#'
#'   Prefixing a pattern with \code{"!"} turns it into a *row-level veto*:
#'   any source row whose code matches the (un-prefixed) pattern is masked
#'   out and does not contribute. The veto is applied per source row
#'   across all scanned columns (e.g. \code{ulorsak} + \code{morsak*}),
#'   and is reset between code names. Important: the veto operates on the
#'   raw source row, not on the (id, isoyearweek) bucket -- if a person
#'   has both a vetoed code and a non-vetoed code in the same week, the
#'   non-vetoed code still triggers TRUE for that week.
#'
#'   Examples:
#'   \itemize{
#'     \item \code{c("I21", "I22")} -- any acute MI code.
#'     \item \code{c("I", "!I21", "!I22")} -- any chapter-I code except
#'       acute MI.
#'   }
#' @param cods Deprecated alias for \code{codes}. If supplied, a warning is
#'   issued and the value is used as \code{codes}.
#' @return The skeleton data.table is modified by reference with cause of death variables added.
#'   New boolean variables are created for each cause pattern, TRUE when cause is present.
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
#' @examples
#' # Load fake data
#' data("fake_person_ids", package = "swereg")
#' data("fake_cod", package = "swereg")
#' swereg::make_lowercase_names(fake_cod, date_columns = "dodsdat")
#'
#' # Create skeleton
#' skeleton <- create_skeleton(fake_person_ids[1:10], 2020, "2020-53")
#'
#' # Add cause of death data
#' cod_patterns <- list(
#'   "cardiovascular_death" = c("I21", "I22"),
#'   "external_causes" = c("X60", "X70")
#' )
#' add_cods(skeleton, fake_cod, "lopnr", "both", cod_patterns)
#' @seealso \code{\link{create_skeleton}} for creating the skeleton structure,
#'   \code{\link{add_diagnoses}} for diagnosis codes,
#'   \code{\link{add_rx}} for prescription data,
#'   \code{\link{make_lowercase_names}} for data preprocessing
#' @family data_integration
#' @export
add_cods <- function(
  skeleton,
  dataset,
  id_name,
  cod_type = "both",
  codes = list(
    "icd10_F64_0" = c("F640"),
    "icd10_F64_89" = c("F6489"),
    "icd10_F64_089" = c("F640", "F648", "F649")
  ),
  cods = NULL
) {
  # Declare variables for data.table non-standard evaluation
  isoyearweek <- is_isoyear <- indatum <- dodsdat <- XXX_EXCLUDE <- NULL

  # The caller's own expression and frame. `.ensure_dt_alloc()` writes the
  # grown skeleton back to that binding. See R/dt_alloc.R.
  skeleton_expr <- substitute(skeleton)
  caller_env <- parent.frame()

  if (!is.null(cods)) {
    warning("'cods' is deprecated, use 'codes' instead.", call. = FALSE)
    codes <- cods
  }

  # Validate inputs
  validate_skeleton_structure(skeleton)
  validate_id_column(dataset, id_name)
  validate_death_data(dataset)
  validate_pattern_list(codes, "cause of death patterns")
  validate_date_columns(dataset, c("dodsdat"), "death registry data")

  if (!cod_type %in% c("both", "underlying", "multiple")) {
    stop(
      "cod_type must be 'both', 'underlying', or 'multiple', got: '",
      cod_type,
      "'",
      call. = FALSE
    )
  }

  codes <- expand_code_list(codes)

  # Guarantee the column-slot headroom the join needs, before it runs. See
  # R/dt_alloc.R for the defect this prevents.
  skeleton <- .ensure_dt_alloc(
    skeleton,
    n_new = sum(!names(codes) %in% names(skeleton)),
    x_expr = skeleton_expr,
    env = caller_env,
    fn_name = "add_cods()"
  )

  return(add_diagnoses_or_operations_or_cods_or_cancer(
    skeleton = skeleton,
    dataset = dataset,
    id_name = id_name,
    diagnoses_or_operations_or_cods_or_cancer = codes,
    type = "cods",
    cod_type = cod_type
  ))
}

#' Add diagnosis data to skeleton
#'
#' Searches for specific ICD diagnosis codes in Swedish hospital registry data
#' and adds corresponding boolean variables to the skeleton. Can search in main
#' diagnoses only or both main and secondary diagnoses.
#'
#' The function searches across different diagnosis code column types based on the
#' \code{diag_type} parameter:
#' \itemize{
#'   \item When \code{diag_type = "both"}: Searches in \code{hdia} (main diagnosis),
#'     \code{dia1, dia2, ...} (secondary diagnoses), \code{ekod1, ekod2, ...}
#'     (external cause codes), \code{icd7*} (ICD-7 codes), and \code{icd9*} (ICD-9 codes)
#'   \item When \code{diag_type = "main"}: Searches only in \code{hdia} (main diagnosis)
#' }
#'
#' @details
#' ## Filtering by source (inpatient/outpatient/cancer)
#'
#' The diagnosis dataset must contain a \code{source} column with valid values
#' ("inpatient", "outpatient", or "cancer"). To track diagnoses separately by source,
#' filter the dataset before calling this function:
#'
#' \preformatted{
#' # Inpatient diagnoses only
#' inpatient_data <- diagnoses[source == "inpatient"]
#' add_diagnoses(skeleton, inpatient_data, "lopnr", diags = list(
#'   "depression_inpatient" = c("F32", "F33")
#' ))
#'
#' # Outpatient diagnoses only
#' outpatient_data <- diagnoses[source == "outpatient"]
#' add_diagnoses(skeleton, outpatient_data, "lopnr", diags = list(
#'   "depression_outpatient" = c("F32", "F33")
#' ))
#'
#' # Combined (any source) - default behavior
#' add_diagnoses(skeleton, diagnoses, "lopnr", diags = list(
#'   "depression_any" = c("F32", "F33")
#' ))
#' }
#'
#' @param skeleton A data.table containing the main skeleton structure created by \code{\link{create_skeleton}}
#' @param dataset A data.table containing hospital registry data with diagnosis codes.
#'   Must have columns for person ID, admission date (\code{indatum}), and at least one
#'   diagnosis code column. Expected diagnosis columns after \code{make_lowercase_names()}:
#'   \code{hdia} (main), \code{dia1}/\code{dia2}/etc (secondary), \code{ekod1}/\code{ekod2}/etc
#'   (external causes), \code{icd7*}, \code{icd9*}
#' @param id_name Character string specifying the name of the ID variable in the dataset
#' @param diag_type Character string specifying which diagnosis types to search:
#'   \itemize{
#'     \item "both" (default) - Search in main (\code{hdia}), secondary (\code{dia*}),
#'       external cause (\code{ekod*}), and historical ICD version columns (\code{icd7*}, \code{icd9*})
#'     \item "main" - Search only in main diagnosis column (\code{hdia})
#'   }
#' @param codes Named list of ICD code patterns. Names become column
#'   names in the skeleton; values are character vectors of code prefixes.
#'   A name MUST NOT be a column the skeleton already has; the function
#'   stops if it is.
#'
#'   Matching is **prefix-only** via \code{startsWith()}. A pattern like
#'   \code{"F32"} matches \code{"F32"}, \code{"F320"}, \code{"F321"}, etc.
#'   This is not regex -- characters such as \code{^}, \code{$} and
#'   \code{*} are taken literally and will not match anything. A bracket
#'   group such as \code{"I2[0-5]"} expands to its literal prefixes before
#'   the match.
#'
#'   Prefixing a pattern with \code{"!"} turns it into a *row-level veto*:
#'   any source row whose code matches the (un-prefixed) pattern is masked
#'   out and does not contribute. The veto applies per source row across
#'   all scanned columns (\code{hdia} + \code{dia*} + \code{ekod*} + ...),
#'   and is reset between code names. Important: the veto operates on the
#'   raw source row, not on the (id, isoyearweek) bucket -- if a person
#'   has both a vetoed code and a non-vetoed code in the same week, the
#'   non-vetoed code still triggers TRUE for that week.
#'
#'   Examples:
#'   \itemize{
#'     \item \code{list(depression = c("F32", "F33"))} -- any depression code.
#'     \item \code{list(f64_minus_640 = c("F64", "!F640"))} -- any F64*
#'       code except literal F640.
#'   }
#' @param diags Deprecated. Use \code{codes} instead.
#' @return The skeleton data.table is modified by reference with diagnosis variables added.
#'   New boolean variables are created for each diagnosis pattern, TRUE when diagnosis is present.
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
#' @examples
#' # Load fake data
#' data("fake_person_ids", package = "swereg")
#' data("fake_diagnoses", package = "swereg")
#' swereg::make_lowercase_names(fake_diagnoses, date_columns = "indatum")
#'
#' # Create skeleton
#' skeleton <- create_skeleton(fake_person_ids[1:10], 2020, "2020-53")
#'
#' # Add diagnoses
#' diag_patterns <- list(
#'   "depression" = c("F32", "F33"),
#'   "anxiety" = c("F40", "F41")
#' )
#' add_diagnoses(skeleton, fake_diagnoses, "lopnr", "both", diag_patterns)
#' @seealso \code{\link{create_skeleton}} for creating the skeleton structure,
#'   \code{\link{add_operations}} for surgical procedures,
#'   \code{\link{add_rx}} for prescription data,
#'   \code{\link{make_lowercase_names}} for data preprocessing
#' @family data_integration
#' @export
add_diagnoses <- function(
  skeleton,
  dataset,
  id_name,
  diag_type = "both",
  codes = list(
    "icd10_F64_0" = c("F640"),
    "icd10_F64_89" = c("F6489"),
    "icd10_F64_089" = c("F640", "F648", "F649")
  ),
  diags = NULL
) {
  # Backwards compatibility: accept old parameter name
  if (!is.null(diags)) {
    warning("'diags' is deprecated, use 'codes' instead.", call. = FALSE)
    codes <- diags
  }

  # Declare variables for data.table non-standard evaluation
  isoyearweek <- is_isoyear <- indatum <- dodsdat <- XXX_EXCLUDE <- NULL

  # The caller's own expression and frame. `.ensure_dt_alloc()` writes the
  # grown skeleton back to that binding. See R/dt_alloc.R.
  skeleton_expr <- substitute(skeleton)
  caller_env <- parent.frame()

  # Validate inputs
  validate_skeleton_structure(skeleton)
  validate_id_column(dataset, id_name)
  validate_data_structure(dataset, data_type = "diagnosis data")
  validate_pattern_list(codes, "diagnosis patterns")
  validate_date_columns(dataset, c("indatum"), "diagnosis data")

  if (!diag_type %in% c("both", "main")) {
    stop(
      "diag_type must be 'both' or 'main', got: '",
      diag_type,
      "'",
      call. = FALSE
    )
  }

  # Check for diagnosis code columns
  diag_cols <- c(
    stringr::str_subset(names(dataset), "^HDIA"),
    stringr::str_subset(names(dataset), "^hdia"),
    stringr::str_subset(names(dataset), "^DIA"),
    stringr::str_subset(names(dataset), "^dia"),
    stringr::str_subset(names(dataset), "^EKOD"),
    stringr::str_subset(names(dataset), "^ekod"),
    stringr::str_subset(names(dataset), "^ICD7"),
    stringr::str_subset(names(dataset), "^icd7"),
    stringr::str_subset(names(dataset), "^ICD9"),
    stringr::str_subset(names(dataset), "^icd9")
  )

  if (length(diag_cols) == 0) {
    stop(
      "Diagnosis data must have diagnosis code columns (hdia, dia1, dia2, etc.).\n",
      "Available columns: ",
      paste(names(dataset), collapse = ", "),
      "\n",
      "Did you forget to run make_lowercase_names(diagnosis_data)?",
      call. = FALSE
    )
  }

  codes <- expand_code_list(codes)

  # Guarantee the column-slot headroom the join needs, before it runs. See
  # R/dt_alloc.R for the defect this prevents.
  skeleton <- .ensure_dt_alloc(
    skeleton,
    n_new = sum(!names(codes) %in% names(skeleton)),
    x_expr = skeleton_expr,
    env = caller_env,
    fn_name = "add_diagnoses()"
  )

  return(add_diagnoses_or_operations_or_cods_or_cancer(
    skeleton = skeleton,
    dataset = dataset,
    id_name = id_name,
    diagnoses_or_operations_or_cods_or_cancer = codes,
    type = "diags",
    diag_type = diag_type
  ))
}

#' Add surgical operation data to skeleton
#'
#' Searches for specific surgical operation codes in Swedish hospital registry data
#' and adds corresponding boolean variables to the skeleton. Includes predefined
#' operation codes relevant to gender-affirming procedures.
#'
#' @param skeleton A data.table containing the main skeleton structure created by \code{\link{create_skeleton}}
#' @param dataset A data.table containing hospital registry data with operation codes.
#'   Must have columns for person ID, date variables, and operation codes (op1, op2, etc.)
#' @param id_name Character string specifying the name of the ID variable in the dataset
#' @param codes Named list of operation code patterns. Names become column
#'   names in the skeleton; values are character vectors of code prefixes.
#'   Matching is prefix-only via \code{startsWith()}; \code{"!"}-prefixed
#'   patterns act as row-level vetoes. See \code{\link{add_diagnoses}} for
#'   the full pattern-syntax description (the same matcher is shared
#'   between \code{add_diagnoses}, \code{add_operations},
#'   \code{add_cods} and \code{add_cancer_without_morphology}).
#'   A name MUST NOT be a column the skeleton already has; the function
#'   stops if it is.
#'
#'   Default includes comprehensive gender-affirming surgery codes:
#'   \itemize{
#'     \item Mastectomy procedures (HAC10, HAC20, etc.)
#'     \item Breast reconstruction (HAD20, HAD30, etc.)
#'     \item Genital operations (various KFH, KGV, LCD, LED, LEE codes)
#'     \item Larynx operations (DQD40)
#'   }
#' @param ops Deprecated. Use \code{codes} instead.
#' @return The skeleton data.table is modified by reference with operation variables added.
#'   New boolean variables are created for each operation pattern, TRUE when operation is present.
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
#' @examples
#' # Load fake data
#' data("fake_person_ids", package = "swereg")
#' data("fake_diagnoses", package = "swereg")
#' swereg::make_lowercase_names(fake_diagnoses, date_columns = "indatum")
#'
#' # Create skeleton
#' skeleton <- create_skeleton(fake_person_ids[1:10], 2020, "2020-53")
#'
#' # Add operations (using default gender-affirming surgery codes)
#' add_operations(skeleton, fake_diagnoses, "lopnr")
#'
#' # Or specify custom operation codes
#' custom_ops <- list("mastectomy" = c("HAC10", "HAC20"))
#' add_operations(skeleton, fake_diagnoses, "lopnr", custom_ops)
#' @seealso \code{\link{create_skeleton}} for creating the skeleton structure,
#'   \code{\link{add_diagnoses}} for diagnosis codes,
#'   \code{\link{add_rx}} for prescription data,
#'   \code{\link{make_lowercase_names}} for data preprocessing
#' @family data_integration
#' @export
add_operations <- function(
  skeleton,
  dataset,
  id_name,
  codes = list(
    "op_afab_mastectomy" = c(
      "HAC10",
      "HAC20",
      "HAC99",
      "HAC15"
    ),
    "op_afab_breast_reconst_and_other_breast_ops" = c(
      "HAD20",
      "HAD30",
      "HAD35",
      "HAD99",
      "HAE99"
    ),
    "op_afab_penis_test_prosth" = c(
      "KFH50",
      "KGV30",
      "KGW96",
      "KGH96"
    ),
    "op_afab_internal_genital" = c(
      "LCD00",
      "LCD01",
      "LCD04",
      "LCD10",
      "LCD11",
      "LCD96",
      "LCD97"
    ),
    "op_afab_colpectomy" = c(
      "LED00"
    ),
    "op_amab_breast_reconst_and_other_breast_ops" = c(
      "HAD00",
      "HAD10",
      "HAD99",
      "HAE00",
      "HAE20",
      "HAE99"
    ),
    "op_amab_reconst_vag" = c(
      "LEE10",
      "LEE40",
      "LEE96",
      "LFE10",
      "LFE96"
    ),
    "op_amab_penis_amp" = c(
      "KGC10"
    ),
    "op_amab_larynx" = c(
      "DQD40"
    )
  ),
  ops = NULL
) {
  # Backwards compatibility: accept old parameter name
  if (!is.null(ops)) {
    warning("'ops' is deprecated, use 'codes' instead.", call. = FALSE)
    codes <- ops
  }

  # Declare variables for data.table non-standard evaluation
  isoyearweek <- is_isoyear <- indatum <- dodsdat <- XXX_EXCLUDE <- NULL

  # The caller's own expression and frame. `.ensure_dt_alloc()` writes the
  # grown skeleton back to that binding. See R/dt_alloc.R.
  skeleton_expr <- substitute(skeleton)
  caller_env <- parent.frame()

  # Validate inputs
  validate_skeleton_structure(skeleton)
  validate_id_column(dataset, id_name)
  validate_data_structure(dataset, data_type = "operation data")
  validate_pattern_list(codes, "operation patterns")
  validate_date_columns(dataset, c("indatum"), "operation data")

  # Check for operation code columns
  op_cols <- c(
    stringr::str_subset(names(dataset), "^op")
  )

  if (length(op_cols) == 0) {
    stop(
      "Operation data must have operation code columns (op1, op2, etc.).\n",
      "Available columns: ",
      paste(names(dataset), collapse = ", "),
      "\n",
      "Did you forget to run make_lowercase_names(operation_data)?",
      call. = FALSE
    )
  }

  codes <- expand_code_list(codes)

  # Guarantee the column-slot headroom the join needs, before it runs. See
  # R/dt_alloc.R for the defect this prevents.
  skeleton <- .ensure_dt_alloc(
    skeleton,
    n_new = sum(!names(codes) %in% names(skeleton)),
    x_expr = skeleton_expr,
    env = caller_env,
    fn_name = "add_operations()"
  )

  return(add_diagnoses_or_operations_or_cods_or_cancer(
    skeleton = skeleton,
    dataset = dataset,
    id_name = id_name,
    diagnoses_or_operations_or_cods_or_cancer = codes,
    type = "ops"
  ))
}

#' Add cancer diagnoses by topography (site only, ignoring morphology)
#'
#' Flags cancer from the Swedish Cancer Register by \emph{topography} (tumour
#' site) only, ignoring morphology/histology. Use this when the phenotype is
#' site-level -- "any breast cancer", "any endometrial cancer" -- which is the
#' granularity ICD-10 and the patient register encode cancer at. Morphology /
#' histology (cell type, behaviour) is out of scope for this function.
#'
#' Searches BOTH ICD-O topography columns and unions the result, giving complete
#' coverage:
#' \itemize{
#'   \item \code{icdo10} -- ICD-O/2 topography, populated back to register start
#'     (the complete column).
#'   \item \code{icdo3} -- ICD-O/3 topography, populated from ~2000 onward.
#' }
#' Despite its name, \code{icdo10} is \strong{not} "ICD-O edition 10" (ICD-O has
#' only editions 1-3). It is Socialstyrelsen's (confusingly named) column for
#' ICD-O/2 topography, whose codes ARE the ICD-10 neoplasm site codes (e.g.
#' \code{C50} = breast). That is why ICD-10 cancer patterns match it -- and why
#' it must not be mistaken for a stray ICD-O column and dropped.
#'
#' Note: in-situ tumours carry the malignant topography code (in-situ breast is
#' \code{C50} + morphology /2, never \code{D05}), so a \code{C50} pattern here
#' captures both invasive and in-situ breast.
#'
#' @param skeleton The skeleton data.table created by \code{create_skeleton()}
#' @param dataset Cancer register data.table containing \code{icdo10} and/or
#'   \code{icdo3} columns and an \code{indatum} date column.
#' @param id_name Character string specifying the name of the ID variable in the dataset
#' @param codes Named list of topography (C-code) patterns. Names become column
#'   names in the skeleton; values are character vectors of code prefixes.
#'   Matching is prefix-only via \code{startsWith()}; \code{"!"}-prefixed
#'   patterns act as row-level vetoes. See \code{\link{add_diagnoses}} for the
#'   full pattern-syntax description.
#'   A name MUST NOT be a column the skeleton already has; the function
#'   stops if it is.
#' @return The skeleton data.table is modified by reference; one boolean column
#'   per pattern, TRUE when the cancer topography code is present.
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
#' @examples
#' data("fake_person_ids", package = "swereg")
#' data("fake_diagnoses", package = "swereg")
#' swereg::make_lowercase_names(fake_diagnoses, date_columns = "indatum")
#' skeleton <- create_skeleton(fake_person_ids[1:10], 2020, "2020-53")
#' cancer_codes <- list("breast" = c("C50"), "endometrial" = c("C54", "C55"))
#' add_cancer_without_morphology(skeleton, fake_diagnoses, "lopnr", cancer_codes)
#' @seealso \code{\link{add_diagnoses}} for ICD-10 patient-register codes,
#'   \code{\link{make_lowercase_names}} for data preprocessing
#' @family data_integration
#' @export
add_cancer_without_morphology <- function(
  skeleton,
  dataset,
  id_name,
  codes = list()
) {
  # Declare variables for data.table non-standard evaluation
  isoyearweek <- is_isoyear <- indatum <- dodsdat <- XXX_EXCLUDE <- NULL

  # The caller's own expression and frame. `.ensure_dt_alloc()` writes the
  # grown skeleton back to that binding. See R/dt_alloc.R.
  skeleton_expr <- substitute(skeleton)
  caller_env <- parent.frame()

  # Validate inputs
  validate_skeleton_structure(skeleton)
  validate_id_column(dataset, id_name)
  validate_data_structure(dataset, data_type = "cancer (ICD-O topography) data")
  validate_pattern_list(codes, "cancer topography patterns")
  validate_date_columns(dataset, c("indatum"), "cancer (ICD-O topography) data")

  # Require at least one ICD-O topography column (icdo10 and/or icdo3)
  topography_cols <- c(
    stringr::str_subset(names(dataset), "^icdo10$"),
    stringr::str_subset(names(dataset), "^icdo3$")
  )

  if (length(topography_cols) == 0) {
    stop(
      "cancer topography data must have an icdo10 and/or icdo3 code column.\n",
      "Available columns: ",
      paste(names(dataset), collapse = ", "),
      "\n",
      "Did you forget to run make_lowercase_names()?",
      call. = FALSE
    )
  }

  codes <- expand_code_list(codes)

  # Guarantee the column-slot headroom the join needs, before it runs. See
  # R/dt_alloc.R for the defect this prevents.
  skeleton <- .ensure_dt_alloc(
    skeleton,
    n_new = sum(!names(codes) %in% names(skeleton)),
    x_expr = skeleton_expr,
    env = caller_env,
    fn_name = "add_cancer_without_morphology()"
  )

  return(add_diagnoses_or_operations_or_cods_or_cancer(
    skeleton = skeleton,
    dataset = dataset,
    id_name = id_name,
    diagnoses_or_operations_or_cods_or_cancer = codes,
    type = "cancer_without_morphology"
  ))
}

add_diagnoses_or_operations_or_cods_or_cancer <- function(
  skeleton,
  dataset,
  id_name,
  diagnoses_or_operations_or_cods_or_cancer,
  type,
  cod_type = NULL,
  diag_type = NULL
) {
  # Declare variables for data.table non-standard evaluation
  isoyearweek <- indatum <- is_isoyear <- dodsdat <- XXX_EXCLUDE <- NULL

  stopifnot(
    type %in%
      c(
        "diags",
        "ops",
        "cods",
        "cancer_without_morphology"
      )
  )
  validate_new_skeleton_columns(
    skeleton,
    names(diagnoses_or_operations_or_cods_or_cancer),
    "add_diagnoses_or_operations_or_cods_or_cancer()"
  )

  variables_containing_codes <- .adoc_code_columns(
    dataset,
    type,
    cod_type,
    diag_type
  )
  dataset <- .adoc_add_isoyearweek(dataset, skeleton, type)

  for (i in seq_along(diagnoses_or_operations_or_cods_or_cancer)) {
    dataset <- .adoc_flag_codes(
      dataset,
      names(diagnoses_or_operations_or_cods_or_cancer)[i],
      diagnoses_or_operations_or_cods_or_cancer[[i]],
      variables_containing_codes
    )
  }

  nam <- names(diagnoses_or_operations_or_cods_or_cancer)
  txt <- paste0(
    "reduced <- dataset[, .(",
    paste0(nam, "=as.logical(max(", nam, "))", collapse = ", "),
    "), keyby=.(",
    id_name,
    ", isoyearweek)]"
  )
  eval(parse(text = txt))

  nam_left <- paste0(nam, collapse = '","')
  nam_left <- paste0('"', nam_left, '"')
  nam_right <- paste0(nam, collapse = ',')
  txt <- paste0(
    'skeleton[reduced,on = c("id==',
    id_name,
    '","isoyearweek"),c(',
    nam_left,
    '):=.(',
    nam_right,
    ')]'
  )
  eval(parse(text = txt))

  for (i in nam) {
    skeleton[is.na(get(i)), (i) := FALSE]
  }
  # The four wrappers return this. `.ensure_dt_alloc()` may have replaced the
  # caller's table with a grown one, and the new columns are on the grown one.
  return(invisible(skeleton))
}

# The columns of `dataset` that hold the codes of `type`. It stops on an
# invalid `diag_type` or `cod_type`.
.adoc_code_columns <- function(dataset, type, cod_type, diag_type) {
  if (type == "diags") {
    return(.adoc_diag_columns(dataset, diag_type))
  } else if (type == "ops") {
    return(c(
      stringr::str_subset(names(dataset), "^OP"),
      stringr::str_subset(names(dataset), "^op")
    ))
  } else if (type == "cods") {
    return(.adoc_cod_columns(dataset, cod_type))
  } else if (type == "cancer_without_morphology") {
    # Cancer topography only (tumour SITE, C-codes), ignoring morphology.
    # Searches BOTH ICD-O topography columns and unions them:
    #   icdo10 = ICD-O/2 topography (complete back to register start)
    #   icdo3  = ICD-O/3 topography (populated from ~2000 onward)
    # These hold ICD-10 neoplasm site codes (e.g. C50 = breast) -- icdo10 is
    # NOT "ICD-O edition 10". Do not confuse it for a stray ICD-O column.
    return(c(
      stringr::str_subset(names(dataset), "^ICDO10$"),
      stringr::str_subset(names(dataset), "^icdo10$"),
      stringr::str_subset(names(dataset), "^ICDO3$"),
      stringr::str_subset(names(dataset), "^icdo3$")
    ))
  } else {
    stop("", call. = FALSE)
  }
}

# The diagnosis columns of `dataset` for `diag_type`, "both" or "main".
.adoc_diag_columns <- function(dataset, diag_type) {
  if (diag_type == "both") {
    return(c(
      stringr::str_subset(names(dataset), "^HDIA"),
      stringr::str_subset(names(dataset), "^hdia"),

      stringr::str_subset(names(dataset), "^DIA"),
      stringr::str_subset(names(dataset), "^dia"),

      stringr::str_subset(names(dataset), "^EKOD"),
      stringr::str_subset(names(dataset), "^ekod"),

      stringr::str_subset(names(dataset), "^ICD7"),
      stringr::str_subset(names(dataset), "^icd7"),

      stringr::str_subset(names(dataset), "^ICD9"),
      stringr::str_subset(names(dataset), "^icd9")
    ))
  } else if (diag_type == "main") {
    return(c(
      stringr::str_subset(names(dataset), "^HDIA"),
      stringr::str_subset(names(dataset), "^hdia")
    ))
  } else {
    stop("invalid diag_type", call. = FALSE)
  }
}

# The cause-of-death columns of `dataset` for `cod_type`, "both",
# "underlying" or "multiple".
.adoc_cod_columns <- function(dataset, cod_type) {
  variables_containing_codes_multiple <- c(
    stringr::str_subset(names(dataset), "^MORSAK"),
    stringr::str_subset(names(dataset), "^morsak")
  )
  variables_containing_codes_underlying <- c(
    stringr::str_subset(names(dataset), "^ULORSAK"),
    stringr::str_subset(names(dataset), "^ulorsak")
  )
  if (cod_type == "both") {
    return(c(
      variables_containing_codes_multiple,
      variables_containing_codes_underlying
    ))
  } else if (cod_type == "underlying") {
    return(c(variables_containing_codes_underlying))
  } else if (cod_type == "multiple") {
    return(c(variables_containing_codes_multiple))
  } else {
    stop("invalid cod_type", call. = FALSE)
  }
}

# Add the `isoyearweek` of each row of `dataset`: the date of death for
# "cods", the date of the visit for every other type. A row before the first
# week of `skeleton` gets its year and "-**". Returns `dataset`, because `:=`
# MAY replace the table with a grown one.
.adoc_add_isoyearweek <- function(dataset, skeleton, type) {
  isoyearweek <- indatum <- is_isoyear <- dodsdat <- NULL
  if (type == "cods") {
    dataset[, isoyearweek := cstime::date_to_isoyearweek_c(dodsdat)]
    min_isoyearweek <- skeleton[is_isoyear == FALSE, min(isoyearweek)]
    dataset[
      isoyearweek < min_isoyearweek,
      isoyearweek := paste0(cstime::date_to_isoyear_c(dodsdat), "-**")
    ]
  } else {
    dataset[, isoyearweek := cstime::date_to_isoyearweek_c(indatum)]
    min_isoyearweek <- skeleton[is_isoyear == FALSE, min(isoyearweek)]
    dataset[
      isoyearweek < min_isoyearweek,
      isoyearweek := paste0(cstime::date_to_isoyear_c(indatum), "-**")
    ]
  }
  return(dataset)
}

# Add the logical column `nam` to `dataset`: TRUE where a column of
# `variables_containing_codes` starts with a code of `codes`, and no column
# starts with an exclusion code, a code with a leading "!". Returns `dataset`,
# because `:=` MAY replace the table with a grown one.
.adoc_flag_codes <- function(dataset, nam, codes, variables_containing_codes) {
  XXX_EXCLUDE <- NULL
  dataset[, (nam) := FALSE]
  dataset[, XXX_EXCLUDE := FALSE]

  for (ii in variables_containing_codes) {
    col_vals <- dataset[[ii]]
    if (!is.character(col_vals)) {
      col_vals <- as.character(col_vals)
    }
    .adoc_set_code_rows(dataset, nam, codes, col_vals)
  }
  dataset[, (nam) := get(nam) == TRUE & XXX_EXCLUDE == FALSE]
  dataset[, XXX_EXCLUDE := NULL]
  return(dataset)
}

# Set `nam`, or `XXX_EXCLUDE` for an exclusion code, to TRUE on the rows where
# `col_vals` starts with a code of `codes`. Both columns exist, so `set()`
# changes `dataset` in place.
.adoc_set_code_rows <- function(dataset, nam, codes, col_vals) {
  for (iii in codes) {
    # check to see if it is an EXCLUSION factor or not
    if (startsWith(iii, "!")) {
      iii <- sub("!", "", iii, fixed = TRUE)
      rows <- which(startsWith(col_vals, iii))
      if (length(rows)) {
        data.table::set(dataset, i = rows, j = "XXX_EXCLUDE", value = TRUE)
      }
    } else {
      rows <- which(startsWith(col_vals, iii))
      if (length(rows)) {
        data.table::set(dataset, i = rows, j = nam, value = TRUE)
      }
    }
  }
  return(invisible(NULL))
}
