# Hand-built persons, no registry data. Each person has one annual row and two
# weekly rows. A code on a row counts from the next row on, so a code on the
# annual row gives the scores 0, s, s on the three rows.

charlson_rows <- function(codes_by_id) {
  x <- data.table::rbindlist(lapply(names(codes_by_id), function(id) {
    return(data.table::data.table(
      id = as.integer(id),
      isoyear = c(2005L, 2008L, 2008L),
      isoyearweek = c("2005-**", "2008-01", "2008-02"),
      is_isoyear = c(TRUE, FALSE, FALSE),
      code = codes_by_id[[id]]
    ))
  }))
  return(x)
}

# os_ columns by prefix match, as add_diagnoses() builds them. `code` holds
# the codes of one row, separated by ";".
charlson_columns <- function(x, codes) {
  split_codes <- strsplit(x$code, ";", fixed = TRUE)
  for (nm in names(codes)) {
    prefixes <- codes[[nm]]
    data.table::set(
      x,
      j = paste0("os_", nm),
      value = vapply(
        split_codes,
        function(cc) {
          return(any(startsWith(rep(cc, each = length(prefixes)), prefixes)))
        },
        logical(1)
      )
    )
  }
  x[, code := NULL]
  return(x)
}

charlson_score <- function(codes_by_id, drop = NULL) {
  x <- charlson_rows(codes_by_id)
  x <- charlson_columns(x, charlson_codes("ludvigsson_2021", drop = drop))
  x <- add_charlson(x, "ludvigsson_2021")
  return(split(x$charlson, x$id))
}

# Codes on the annual row only.
annual <- function(codes) {
  return(c(codes, "", ""))
}

test_that("ludvigsson_2021 has the 19 Table 1 lists and 269 codes", {
  codes <- charlson_codes("ludvigsson_2021")
  expected <- list(
    charlson_mi = "I21 I22 I252",
    charlson_heart_failure = "I110 I130 I132 I255 I420 I426 I427 I428 I429 I43 I50",
    charlson_peripheral_vascular = "I70 I71 I731 I738 I739 I771 I790 I792 K55",
    charlson_cerebrovascular = "G45 I60 I61 I62 I63 I64 I67 I69",
    charlson_copd = "J43 J44",
    charlson_pulmonary_other = "J41 J42 J45 J46 J47 J60 J61 J62 J63 J64 J65 J66 J67 J68 J69 J70",
    charlson_rheumatic = paste(
      "M05 M06 M070 M071 M072 M073 M08 M123 M13 M30 M313 M314 M315 M316",
      "M32 M33 M34 M350 M351 M353 M45 M46"
    ),
    charlson_dementia = "F00 F01 F02 F03 F051 G30 G311 G319",
    charlson_hemiplegia = "G114 G80 G81 G82 G830 G831 G832 G833 G838",
    charlson_diabetes = "E100 E101 E110 E111 E120 E121 E130 E131 E140 E141",
    charlson_diabetes_complicated = paste(
      "E102 E103 E104 E105 E107 E112 E113 E114 E115 E116 E117 E122 E123",
      "E124 E125 E126 E127 E132 E133 E134 E135 E136 E137 E142 E143 E144",
      "E145 E146 E147"
    ),
    charlson_kidney = paste(
      "N032 N033 N034 N035 N036 N037 N052 N053 N054 N055 N056 N057 N11",
      "N18 N19 N250 I120 I131 Q611 Q612 Q613 Q614 Z49 Z940 Z992"
    ),
    charlson_liver_mild = "B15 B16 B17 B18 B19 K703 K73 K746 K754",
    charlson_liver_severe = "I850 I859 I982 I983",
    charlson_r18 = "R18",
    charlson_ulcer = "K25 K26 K27 K28",
    charlson_malignancy = paste(
      sprintf(
        "C%02d",
        c(0:26, 30:34, 37:41, 43, 45:58, 60:76, 81:86, 88, 90:97)
      ),
      collapse = " "
    ),
    charlson_metastatic = "C77 C78 C79 C80",
    charlson_hiv = "B20 B21 B22 B23 B24 F024 O987 R75 Z114 Z219 Z711"
  )
  expected <- lapply(expected, function(s) {
    return(strsplit(s, " ", fixed = TRUE)[[1]])
  })
  expect_identical(codes, expected)
  expect_length(codes, 19L)
  expect_length(unlist(codes), 269L)
  expect_length(unique(unlist(codes)), 269L)
})

test_that("each condition carries its weight", {
  # One person per condition, with the first code of its list. R18 alone
  # gives 0 points; see the R18 test.
  weights <- c(
    charlson_mi = 1L,
    charlson_heart_failure = 1L,
    charlson_peripheral_vascular = 1L,
    charlson_cerebrovascular = 1L,
    charlson_copd = 1L,
    charlson_pulmonary_other = 1L,
    charlson_rheumatic = 1L,
    charlson_dementia = 1L,
    charlson_hemiplegia = 2L,
    charlson_diabetes = 1L,
    charlson_diabetes_complicated = 2L,
    charlson_kidney = 2L,
    charlson_liver_mild = 1L,
    charlson_liver_severe = 3L,
    charlson_r18 = 0L,
    charlson_ulcer = 1L,
    charlson_malignancy = 2L,
    charlson_metastatic = 6L,
    charlson_hiv = 6L
  )
  codes <- charlson_codes("ludvigsson_2021")
  expect_identical(names(weights), names(codes))
  first <- vapply(codes, function(v) return(v[[1]]), character(1))
  by_id <- lapply(unname(first), annual)
  names(by_id) <- seq_along(first)
  got <- charlson_score(by_id)
  for (i in seq_along(first)) {
    expect_identical(
      got[[as.character(i)]],
      c(0L, weights[[i]], weights[[i]]),
      info = names(first)[[i]]
    )
  }
})

test_that("diabetes with end-organ damage replaces diabetes", {
  # E101 (diabetes, 1) and E112 (end-organ damage, 2): 2, not 1 + 2 = 3.
  got <- charlson_score(list("1" = annual("E101;E112")))
  expect_identical(got[["1"]], c(0L, 2L, 2L))
})

test_that("metastatic cancer replaces any malignancy", {
  # C50 (malignancy, 2) and C78 (metastatic, 6): 6, not 2 + 6 = 8.
  got <- charlson_score(list("1" = annual("C50;C78")))
  expect_identical(got[["1"]], c(0L, 6L, 6L))
})

test_that("moderate or severe liver disease replaces mild liver disease", {
  # I850 (severe, 3) and K746 (mild, 1): 3, not 3 + 1 = 4.
  got <- charlson_score(list("1" = annual("I850;K746")))
  expect_identical(got[["1"]], c(0L, 3L, 3L))
})

test_that("R18 counts as severe liver disease only with mild liver disease", {
  got <- charlson_score(list(
    # R18 with B18 (mild): severe, 3, and severe replaces mild, so not 4.
    "1" = annual("R18;B18"),
    # R18 alone: 0.
    "2" = annual("R18"),
    # R18 with I850 (severe) and no mild code: 3 from I850 alone.
    "3" = annual("R18;I850"),
    # B18 alone: mild, 1.
    "4" = annual("B18"),
    # R18 on the annual row, B18 in week 2008-01: 0, 0, then 3 in 2008-02.
    "5" = c("R18", "B18", "")
  ))
  expect_identical(got[["1"]], c(0L, 3L, 3L))
  expect_identical(got[["2"]], c(0L, 0L, 0L))
  expect_identical(got[["3"]], c(0L, 3L, 3L))
  expect_identical(got[["4"]], c(0L, 1L, 1L))
  expect_identical(got[["5"]], c(0L, 0L, 3L))
})

test_that("COPD and other chronic pulmonary disease give one point", {
  # J43 (COPD) and J45 (other): 1, not 1 + 1 = 2.
  got <- charlson_score(list("1" = annual("J43;J45")))
  expect_identical(got[["1"]], c(0L, 1L, 1L))
})

test_that("a person with several conditions sums the weights", {
  # I21 (1) + E112 (2, replaces E101) + E101 + C78 (6, replaces C50) + C50 +
  # B18 with R18 (3, replaces mild) + Z711 (6) = 1 + 2 + 6 + 3 + 6 = 18.
  got <- charlson_score(list(
    "1" = annual("I21;E112;E101;C78;C50;B18;R18;Z711")
  ))
  expect_identical(got[["1"]], c(0L, 18L, 18L))
})

test_that("a diagnosis counts from the next row, never in its own row", {
  # I50 (1) in week 2008-01: 0 on the annual row, 0 in 2008-01, 1 in 2008-02.
  got <- charlson_score(list("1" = c("", "I50", "")))
  expect_identical(got[["1"]], c(0L, 0L, 1L))
})

test_that("persons do not share history, also with interleaved rows", {
  x <- charlson_rows(list("1" = annual("C78"), "2" = annual("")))
  # Interleave the rows of the two persons: 1, 2, 1, 2, 1, 2.
  x <- x[c(1L, 4L, 2L, 5L, 3L, 6L)]
  x <- charlson_columns(x, charlson_codes("ludvigsson_2021"))
  x <- add_charlson(x, "ludvigsson_2021")
  # Person 1 has C78 (6) on the annual row; person 2 has no code.
  expect_identical(x$charlson, c(0L, 0L, 6L, 0L, 6L, 0L))
})

test_that("drop removes a code and changes the score of a person with only that code", {
  # Z711 is HIV/AIDS (6). Without Z711 in the lists the person scores 0.
  expect_identical(
    charlson_score(list("1" = annual("Z711")))[["1"]],
    c(0L, 6L, 6L)
  )
  expect_identical(
    charlson_score(list("1" = annual("Z711")), drop = "Z711")[["1"]],
    c(0L, 0L, 0L)
  )
  codes <- charlson_codes("ludvigsson_2021", drop = c("Z711", "I21"))
  expect_false("Z711" %in% codes$charlson_hiv)
  expect_false("I21" %in% codes$charlson_mi)
  expect_length(unlist(codes), 267L)
})

test_that("drop refuses a code that is not in the lists", {
  # I219 is a subcode of the list code I21, not a list code itself.
  expect_error(
    charlson_codes("ludvigsson_2021", drop = c("Z711", "I219")),
    "not in the ludvigsson_2021 lists: I219"
  )
  expect_error(
    charlson_codes_absent("I21", "ludvigsson_2021", drop = "X99"),
    "not in the ludvigsson_2021 lists: X99"
  )
})

test_that("drop refuses to empty a condition", {
  expect_error(
    charlson_codes("ludvigsson_2021", drop = "R18"),
    "removes every code of charlson_r18"
  )
  expect_error(
    charlson_codes("ludvigsson_2021", drop = c("J43", "J44")),
    "removes every code of charlson_copd"
  )
})

test_that("charlson_codes_absent returns the codes no observed code starts with", {
  codes <- charlson_codes("ludvigsson_2021")
  all_codes <- unlist(codes, use.names = FALSE)
  # I219 matches I21; C509 matches C50; E110 matches E110; the NA and the
  # code R69 match nothing.
  observed <- c("I219", "C509", "E110", NA, "R69")
  absent <- charlson_codes_absent(observed, "ludvigsson_2021")
  expect_identical(absent, setdiff(all_codes, c("I21", "C50", "E110")))
  expect_length(absent, 266L)
  # A code shorter than the list code does not match it: I25 is not I252.
  expect_true("I252" %in% charlson_codes_absent("I25", "ludvigsson_2021"))
  # drop removes the dropped codes from the result, and nothing else.
  expect_identical(
    charlson_codes_absent(observed, "ludvigsson_2021", drop = "Z711"),
    setdiff(absent, "Z711")
  )
  expect_length(charlson_codes_absent(all_codes, "ludvigsson_2021"), 0L)
})

test_that("add_charlson refuses missing columns, NA and unordered rows", {
  base <- function() {
    x <- charlson_rows(list("1" = annual("I21"), "2" = annual("")))
    return(charlson_columns(x, charlson_codes("ludvigsson_2021")))
  }
  x <- base()
  x[, os_charlson_r18 := NULL]
  expect_error(add_charlson(x, "ludvigsson_2021"), "lacks: os_charlson_r18")

  x <- base()
  x[2L, os_charlson_mi := NA]
  expect_error(add_charlson(x, "ludvigsson_2021"), "hold NA: os_charlson_mi")

  x <- base()[c(2L, 1L, 3L, 4L, 5L, 6L)]
  expect_error(add_charlson(x, "ludvigsson_2021"), "unique, chronological rows")

  x <- base()[c(1L, 2L, 2L, 3L, 4L, 5L, 6L)]
  expect_error(add_charlson(x, "ludvigsson_2021"), "unique, chronological rows")

  expect_error(add_charlson(base(), "quan_2005"), "version must be one of")
  expect_error(charlson_codes("quan_2005"), "version must be one of")
})

test_that("add_charlson reads the prefix and writes the name", {
  x <- charlson_rows(list("1" = annual("I21")))
  x <- charlson_columns(x, charlson_codes("ludvigsson_2021"))
  old <- grep("^os_", names(x), value = TRUE)
  data.table::setnames(x, old, sub("^os_", "sv_", old))
  x <- add_charlson(x, "ludvigsson_2021", prefix = "sv_", name = "cci")
  expect_identical(x$cci, c(0L, 1L, 1L))
  expect_false("charlson" %in% names(x))
})
