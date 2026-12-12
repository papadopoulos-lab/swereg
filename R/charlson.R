#' Charlson comorbidity code lists
#'
#' `charlson_codes()` returns the ICD-10 code lists of one Charlson comorbidity
#' index version, one list per condition. `drop` removes codes that your data
#' does not hold.
#'
#' The one version is `"ludvigsson_2021"`: Ludvigsson et al. 2021, Table 1,
#' ICD-10 column. It has 19 condition lists with 269 codes in total. Table 1
#' holds chronic obstructive pulmonary disease and other chronic pulmonary
#' disease as two rows, so they are two lists, `charlson_copd` and
#' `charlson_pulmonary_other`. [add_charlson()] scores them as one condition.
#' Table 1 puts R18 (ascites) in the row "Moderate or severe liver disease",
#' but R18 counts only together with a mild liver disease code. So R18 is its
#' own list, `charlson_r18`.
#'
#' Each code is a prefix, as in [add_diagnoses()]: `"I21"` matches I21 and
#' every subcode. Use the list as the `codes` argument of [add_diagnoses()],
#' or register it with a [RegistryStudy].
#'
#' @param version The Charlson version. The one version is `"ludvigsson_2021"`.
#' @param drop `NULL`, or a character vector of codes to remove from the
#'   lists. Each code MUST be a code of the version, written as the lists
#'   write it. The function stops on a code that is not in the lists. It also
#'   stops when `drop` removes every code of a condition.
#' @return A named list of character vectors. The names start with
#'   `charlson_`.
#' @references Ludvigsson JF, Appelros P, Askling J, et al. Adaptation of the
#'   Charlson Comorbidity Index for register-based research in Sweden.
#'   Clinical Epidemiology. 2021;13:21-41. \doi{10.2147/CLEP.S282475}
#' @seealso `vignette("charlson")` for the lists, the weights and a worked
#'   example.
#' @family charlson
#' @examples
#' codes <- charlson_codes("ludvigsson_2021")
#' lengths(codes)
#'
#' # A data set without the code Z711
#' codes <- charlson_codes("ludvigsson_2021", drop = "Z711")
#' codes$charlson_hiv
#' @export
charlson_codes <- function(version, drop = NULL) {
  codes <- .charlson_version(version)$codes()
  if (is.null(drop)) {
    return(codes)
  }
  if (!is.character(drop) || anyNA(drop)) {
    stop(
      "drop must be NULL or a character vector of ICD-10 codes.",
      call. = FALSE
    )
  }
  unknown <- setdiff(drop, unlist(codes, use.names = FALSE))
  if (length(unknown) > 0L) {
    stop(
      "drop names codes that are not in the ",
      version,
      " lists: ",
      paste(unknown, collapse = ", "),
      ". Write each code as charlson_codes(\"",
      version,
      "\") writes it.",
      call. = FALSE
    )
  }
  codes <- lapply(codes, function(x) return(x[!x %in% drop]))
  empty <- names(codes)[lengths(codes) == 0L]
  if (length(empty) > 0L) {
    stop(
      "drop removes every code of ",
      paste(empty, collapse = ", "),
      ". Each condition needs at least one code.",
      call. = FALSE
    )
  }
  return(codes)
}

#' Charlson codes that no observed diagnosis matches
#'
#' `charlson_codes_absent()` returns the codes of a Charlson version that no
#' observed diagnosis code starts with. Use it to find the codes that your data
#' does not hold, then decide which of them to pass to `drop`.
#'
#' The function does not drop a code itself. A code can be absent because the
#' condition is rare in your population, and then you keep it.
#'
#' @param codes A character vector of observed ICD-10 diagnosis codes, for
#'   example every code in the diagnosis columns of your data. `NA` values are
#'   ignored.
#' @inheritParams charlson_codes
#' @return A character vector of the version's codes that no element of
#'   `codes` starts with, in the order of [charlson_codes()]. When `drop` is
#'   given, the dropped codes are not in the result.
#' @seealso `vignette("charlson")`.
#' @family charlson
#' @examples
#' observed <- c("I219", "E110", "C509")
#' absent <- charlson_codes_absent(observed, "ludvigsson_2021")
#' length(absent)
#' "I21" %in% absent
#' @export
charlson_codes_absent <- function(codes, version, drop = NULL) {
  if (!is.character(codes)) {
    stop("codes must be a character vector of ICD-10 codes.", call. = FALSE)
  }
  wanted <- unique(unlist(charlson_codes(version, drop), use.names = FALSE))
  observed <- unique(codes[!is.na(codes)])
  present <- vapply(
    wanted,
    function(w) return(any(startsWith(observed, w))),
    logical(1)
  )
  return(wanted[!present])
}

#' Add a Charlson comorbidity score to a skeleton
#'
#' `add_charlson()` writes an integer Charlson comorbidity index on every row
#' of a skeleton. The score on a row uses only the diagnoses of earlier rows
#' of the same person.
#'
#' The function reads one logical column per condition, named
#' `<prefix><condition>`, for every condition of [charlson_codes()]. Build
#' these columns first, with [add_diagnoses()] or with a [RegistryStudy]
#' registration of [charlson_codes()]. A condition counts on a row when its
#' column is `TRUE` on an earlier row of the same person. A diagnosis on the
#' current row counts from the next row on. Annual rows come before weekly
#' rows, as [create_skeleton()] orders them.
#'
#' For `"ludvigsson_2021"`, the weights are those of the original Charlson
#' index as Ludvigsson et al. 2021 state them (p. 22), with no age points:
#'
#' * 1: myocardial infarction, congestive heart failure, peripheral vascular
#'   disease, cerebrovascular disease, dementia, chronic pulmonary disease,
#'   rheumatic disease, peptic ulcer disease, mild liver disease, diabetes.
#' * 2: hemiplegia, moderate or severe kidney disease, diabetes with end-organ
#'   damage, any malignancy.
#' * 3: moderate or severe liver disease.
#' * 6: metastatic cancer, HIV/AIDS.
#'
#' The function applies the standard hierarchy:
#'
#' * Chronic pulmonary disease gives 1 point when either `charlson_copd` or
#'   `charlson_pulmonary_other` is present.
#' * R18 (ascites) counts as moderate or severe liver disease only with a mild
#'   liver disease code (Ludvigsson et al. 2021, p. 39). Alone, R18 gives 0
#'   points.
#' * Moderate or severe liver disease replaces mild liver disease.
#' * Diabetes with end-organ damage replaces diabetes.
#' * Metastatic cancer replaces any malignancy.
#'
#' The function stops when a condition column is missing or an input column
#' holds `NA`. It also stops when the rows of a person are not unique and
#' chronological.
#'
#' @param skeleton A skeleton data.table with the columns `id`, `isoyear`,
#'   `isoyearweek`, `is_isoyear` and one logical column per condition.
#' @inheritParams charlson_codes
#' @param prefix The prefix of the condition columns. The default `"os_"`
#'   matches a [RegistryStudy] registration on outpatient and inpatient
#'   diagnoses.
#' @param name The name of the score column.
#' @return The skeleton, invisibly, with the integer column `name`. The
#'   function modifies the skeleton by reference. A caller that passes an
#'   expression rather than a variable MUST use the return value.
#' @references Ludvigsson JF, Appelros P, Askling J, et al. Adaptation of the
#'   Charlson Comorbidity Index for register-based research in Sweden.
#'   Clinical Epidemiology. 2021;13:21-41. \doi{10.2147/CLEP.S282475}
#' @seealso `vignette("charlson")` for a worked example.
#' @family charlson
#' @examples
#' data("fake_person_ids", package = "swereg")
#' data("fake_diagnoses", package = "swereg")
#' diagnoses <- data.table::copy(fake_diagnoses)
#' make_lowercase_names(diagnoses, date_columns = "indatum")
#' skeleton <- create_skeleton(fake_person_ids[1:10], 2015, "2016-52")
#' codes <- charlson_codes("ludvigsson_2021")
#' names(codes) <- paste0("os_", names(codes))
#' add_diagnoses(skeleton, diagnoses, "lopnr", "both", codes)
#' add_charlson(skeleton, "ludvigsson_2021")
#' table(skeleton$charlson)
#' @export
add_charlson <- function(
  skeleton,
  version,
  prefix = "os_",
  name = "charlson"
) {
  # The caller's own expression and frame. `.ensure_dt_alloc()` writes the
  # grown skeleton back to that binding. See R/dt_alloc.R.
  skeleton_expr <- substitute(skeleton)
  caller_env <- parent.frame()

  spec <- .charlson_version(version)
  if (!.is_string(prefix) || !.is_string(name)) {
    stop("prefix and name must each be one string.", call. = FALSE)
  }
  conditions <- names(spec$codes())
  columns <- paste0(prefix, conditions)
  needed <- c("id", "isoyear", "isoyearweek", "is_isoyear", columns)
  missing <- setdiff(needed, names(skeleton))
  if (length(missing) > 0L) {
    stop(
      "add_charlson() needs these columns, which the skeleton lacks: ",
      paste(missing, collapse = ", "),
      ". Build the condition columns from charlson_codes(\"",
      version,
      "\") first.",
      call. = FALSE
    )
  }
  has_na <- needed[vapply(
    needed,
    function(col) return(anyNA(skeleton[[col]])),
    logical(1)
  )]
  if (length(has_na) > 0L) {
    stop(
      "add_charlson() needs inputs without NA. These columns hold NA: ",
      paste(has_na, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  .charlson_check_order(skeleton)

  prior <- .charlson_prior(skeleton, columns)
  names(prior) <- conditions
  score <- spec$score(prior)

  skeleton <- .ensure_dt_alloc(
    skeleton,
    n_new = as.integer(!name %in% names(skeleton)),
    x_expr = skeleton_expr,
    env = caller_env,
    fn_name = "add_charlson()"
  )
  data.table::set(skeleton, j = name, value = score)
  return(invisible(skeleton))
}

#' @noRd
.is_string <- function(x) {
  return(is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x))
}

# The versions add_charlson() and charlson_codes() know. Each version holds a
# function that returns its code lists and a function that turns the
# strictly prior condition flags into the integer score.
#' @noRd
.charlson_versions <- function() {
  return(list(
    ludvigsson_2021 = list(
      codes = .charlson_codes_ludvigsson_2021,
      score = .charlson_score_ludvigsson_2021
    )
  ))
}

#' @noRd
.charlson_version <- function(version) {
  versions <- .charlson_versions()
  if (!.is_string(version) || !version %in% names(versions)) {
    stop(
      "version must be one of: ",
      paste0("\"", names(versions), "\"", collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  return(versions[[version]])
}

# Stops unless the rows of each person are unique and chronological, with
# annual rows (week 0) before weekly rows of later years.
#' @noRd
.charlson_check_order <- function(skeleton) {
  id <- order_key <- NULL
  week <- suppressWarnings(as.integer(substr(skeleton$isoyearweek, 6L, 7L)))
  week[skeleton$is_isoyear] <- 0L
  key <- skeleton$isoyear * 100L + week
  bad <- anyNA(key)
  if (!bad) {
    by_person <- data.table::data.table(id = skeleton$id, order_key = key)
    bad <- any(by_person[,
      list(bad = is.unsorted(order_key, strictly = TRUE)),
      by = id
    ][["bad"]])
  }
  if (bad) {
    stop(
      "add_charlson() needs unique, chronological rows per person: annual ",
      "rows first, then weekly rows, as create_skeleton() orders them.",
      call. = FALSE
    )
  }
  return(invisible(NULL))
}

# One logical vector per condition column: TRUE on a row when the column is
# TRUE on an earlier row of the same person. Rows of different persons may
# interleave; the grouped assignment keeps every value on its own row.
#' @noRd
.charlson_prior <- function(skeleton, columns) {
  id <- NULL
  x <- data.table::data.table(id = skeleton$id)
  for (col in columns) {
    data.table::set(x, j = col, value = as.integer(skeleton[[col]]))
  }
  x[,
    (columns) := lapply(.SD, function(v) {
      return(data.table::shift(cummax(v), fill = 0L))
    }),
    by = id,
    .SDcols = columns
  ]
  return(lapply(columns, function(col) return(x[[col]] > 0L)))
}

# The weights of Ludvigsson et al. 2021 (p. 22), no age points, with the
# standard hierarchy. `p` is a named list of strictly prior condition flags.
#' @noRd
.charlson_score_ludvigsson_2021 <- function(p) {
  liver_severe <- p[["charlson_liver_severe"]] |
    (p[["charlson_r18"]] & p[["charlson_liver_mild"]])
  liver_mild <- p[["charlson_liver_mild"]] & !liver_severe
  diabetes <- p[["charlson_diabetes"]] & !p[["charlson_diabetes_complicated"]]
  malignancy <- p[["charlson_malignancy"]] & !p[["charlson_metastatic"]]
  pulmonary <- p[["charlson_copd"]] | p[["charlson_pulmonary_other"]]

  score <- 1L *
    (p[["charlson_mi"]] +
      p[["charlson_heart_failure"]] +
      p[["charlson_peripheral_vascular"]] +
      p[["charlson_cerebrovascular"]] +
      p[["charlson_dementia"]] +
      pulmonary +
      p[["charlson_rheumatic"]] +
      p[["charlson_ulcer"]] +
      liver_mild +
      diabetes) +
    2L *
      (p[["charlson_hemiplegia"]] +
        p[["charlson_kidney"]] +
        p[["charlson_diabetes_complicated"]] +
        malignancy) +
    3L * liver_severe +
    6L * (p[["charlson_metastatic"]] + p[["charlson_hiv"]])
  return(as.integer(score))
}

# Ludvigsson et al. 2021, Table 1, ICD-10 column, as smrd commit ed75a57
# transcribed it. Each code is a prefix: "I21" matches I21 and every subcode,
# "I252" matches I25.2 and its subcodes. A Table 1 range such as
# "N03.2-N03.7" is written as one prefix per code in the range.
#' @noRd
.charlson_codes_ludvigsson_2021 <- function() {
  return(list(
    # Table 1, "Myocardial infarction".
    charlson_mi = c("I21", "I22", "I252"),
    # Table 1, "Congestive heart failure".
    charlson_heart_failure = c(
      "I110",
      "I130",
      "I132",
      "I255",
      "I420",
      "I426",
      "I427",
      "I428",
      "I429",
      "I43",
      "I50"
    ),
    # Table 1, "Peripheral vascular disease".
    charlson_peripheral_vascular = c(
      "I70",
      "I71",
      "I731",
      "I738",
      "I739",
      "I771",
      "I790",
      "I792",
      "K55"
    ),
    # Table 1, "Cerebrovascular disease".
    charlson_cerebrovascular = c(
      "G45",
      "I60",
      "I61",
      "I62",
      "I63",
      "I64",
      "I67",
      "I69"
    ),
    # Table 1, "Chronic obstructive pulmonary disease (COPD)".
    charlson_copd = c("J43", "J44"),
    # Table 1, "Other chronic pulmonary disease".
    charlson_pulmonary_other = c(
      "J41",
      "J42",
      "J45",
      "J46",
      "J47",
      "J60",
      "J61",
      "J62",
      "J63",
      "J64",
      "J65",
      "J66",
      "J67",
      "J68",
      "J69",
      "J70"
    ),
    # Table 1, "Rheumatic disease".
    charlson_rheumatic = c(
      "M05",
      "M06",
      "M070",
      "M071",
      "M072",
      "M073",
      "M08",
      "M123",
      "M13",
      "M30",
      "M313",
      "M314",
      "M315",
      "M316",
      "M32",
      "M33",
      "M34",
      "M350",
      "M351",
      "M353",
      "M45",
      "M46"
    ),
    # Table 1, "Dementia".
    charlson_dementia = c(
      "F00",
      "F01",
      "F02",
      "F03",
      "F051",
      "G30",
      "G311",
      "G319"
    ),
    # Table 1, "Hemiplegia, tetraplegia".
    charlson_hemiplegia = c(
      "G114",
      "G80",
      "G81",
      "G82",
      "G830",
      "G831",
      "G832",
      "G833",
      "G838"
    ),
    # Table 1, "Diabetes".
    charlson_diabetes = c(
      "E100",
      "E101",
      "E110",
      "E111",
      "E120",
      "E121",
      "E130",
      "E131",
      "E140",
      "E141"
    ),
    # Table 1, "Diabetes with end organ damage".
    charlson_diabetes_complicated = c(
      "E102",
      "E103",
      "E104",
      "E105",
      "E107",
      "E112",
      "E113",
      "E114",
      "E115",
      "E116",
      "E117",
      "E122",
      "E123",
      "E124",
      "E125",
      "E126",
      "E127",
      "E132",
      "E133",
      "E134",
      "E135",
      "E136",
      "E137",
      "E142",
      "E143",
      "E144",
      "E145",
      "E146",
      "E147"
    ),
    # Table 1, "Moderate or severe kidney disease".
    charlson_kidney = c(
      "N032",
      "N033",
      "N034",
      "N035",
      "N036",
      "N037",
      "N052",
      "N053",
      "N054",
      "N055",
      "N056",
      "N057",
      "N11",
      "N18",
      "N19",
      "N250",
      "I120",
      "I131",
      "Q611",
      "Q612",
      "Q613",
      "Q614",
      "Z49",
      "Z940",
      "Z992"
    ),
    # Table 1, "Mild liver disease". The row lists K70.3 twice, once as
    # alcoholic liver disease and once as alcoholic cirrhosis; it is entered
    # once.
    charlson_liver_mild = c(
      "B15",
      "B16",
      "B17",
      "B18",
      "B19",
      "K703",
      "K73",
      "K746",
      "K754"
    ),
    # Table 1, "Moderate or severe liver disease", without R18.
    charlson_liver_severe = c("I850", "I859", "I982", "I983"),
    # Table 1, "Moderate or severe liver disease": R18 counts only together
    # with a mild liver disease code.
    charlson_r18 = c("R18"),
    # Table 1, "(Peptic) Ulcer disease".
    charlson_ulcer = c("K25", "K26", "K27", "K28"),
    # Table 1, "Any malignancy, including leukemia and lymphoma": the codes
    # the row lists. They exclude C44 (non-melanoma skin cancer, Table 1
    # footnote) and C77-C80, which the row "Metastatic cancer" holds.
    charlson_malignancy = sprintf(
      "C%02d",
      c(0:26, 30:34, 37:41, 43, 45:58, 60:76, 81:86, 88, 90:97)
    ),
    # Table 1, "Metastatic cancer".
    charlson_metastatic = c("C77", "C78", "C79", "C80"),
    # Table 1, "HIV/AIDS".
    charlson_hiv = c(
      "B20",
      "B21",
      "B22",
      "B23",
      "B24",
      "F024",
      "O987",
      "R75",
      "Z114",
      "Z219",
      "Z711"
    )
  ))
}
