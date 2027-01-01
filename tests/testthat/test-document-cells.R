# The table cells of the analysis plan hold at most 30 words. A list that swereg
# makes, of codes or of outcomes, gets shorter. A text of the study stops s0.

cell_words <- function(x) {
  return(lengths(strsplit(x, "\\s+")))
}

# The codes of the cells of `.doc_code_cells()`, in the form of the registry.
# Written without the code of the package.
cells_expand <- function(cells) {
  out <- character(0)
  for (cell in cells) {
    excluded <- FALSE
    for (item in strsplit(cell, ", ", fixed = TRUE)[[1L]]) {
      if (startsWith(item, "except ")) {
        excluded <- TRUE
        item <- sub("except ", "", item, fixed = TRUE)
      }
      ends <- strsplit(item, "-", fixed = TRUE)[[1L]]
      if (length(ends) == 2L) {
        ends <- cells_between(ends[1L], ends[2L])
      }
      out <- c(out, paste0(if (excluded) "!", ends))
    }
  }
  return(out)
}

cells_between <- function(from, to) {
  stopifnot(nchar(from) == nchar(to))
  if (grepl("[A-Z]$", from)) {
    start <- substr(from, 1L, nchar(from) - 1L)
    stopifnot(start == substr(to, 1L, nchar(to) - 1L))
    at <- match(substring(c(from, to), nchar(from)), LETTERS)
    return(paste0(start, LETTERS[at[1L]:at[2L]]))
  }
  digits <- regmatches(c(from, to), regexpr("[0-9]+$", c(from, to)))
  start <- substr(from, 1L, nchar(from) - nchar(digits[1L]))
  stopifnot(start == substr(to, 1L, nchar(to) - nchar(digits[2L])))
  number <- as.integer(digits)
  return(sprintf("%s%0*d", start, nchar(digits[1L]), number[1L]:number[2L]))
}

codes_cell <- function(...) {
  return(swereg:::.doc_code_cells(paste(c(...), collapse = ", ")))
}

icd <- function(letter, numbers) {
  return(sprintf("%s%02d", letter, numbers))
}

test_that("three or more consecutive codes are a range", {
  cancer <- c(icd("C", c(0:43, 45:97)), "!C440B")
  expect_identical(codes_cell(cancer), "C00-C43, C45-C97, except C440B")
  expect_identical(codes_cell(icd("I", 21:23)), "I21-I23")
  expect_identical(codes_cell(icd("C", 8:11)), "C08-C11")
  expect_identical(
    codes_cell("G03CA", "G03CB", "G03CC", "G03D"),
    "G03CA-G03CC, G03D"
  )
  expect_identical(codes_cell("302", "303", "304"), "302-304")
  expect_identical(
    codes_cell("C50", "!C500", "!C501", "!C502", "!C509"),
    "C50, except C500-C502, C509"
  )
})

test_that("a range has one prefix and one length, and no code that the list lacks", {
  same <- function(...) {
    return(expect_identical(codes_cell(...), paste(c(...), collapse = ", ")))
  }
  same("C98", "C99", "D00", "D01")
  same("C8", "C9", "C10", "C11")
  same("C00", "C01", "C03", "C04")
  same("C02", "C01", "C00")
  same("C00", "C00", "C00")
  same("C44X", "C44Y", "C45A")
  same("C440", "C44A", "C442")
  same("C50")
})

test_that("a pattern, a text and a missing list are as before", {
  for (x in c(
    "^X10, ^X11, ^X12",
    "X3[34], X3^5",
    "event flag",
    "age 10, age 11, age 12",
    NA
  )) {
    expect_identical(swereg:::.doc_code_cells(x), x)
  }
})

test_that("a long text of the study with commas is not divided", {
  x <- paste(rep("a code", 31L), collapse = ", ")
  expect_identical(cell_words(x), 62L)
  expect_identical(swereg:::.doc_code_cells(x), x)
})

test_that("a list with excluded codes only names them", {
  expect_identical(codes_cell("!C440B"), "except C440B")
  expect_identical(codes_cell("!C44", "!C45", "!C46"), "except C44-C46")
})

test_that("the cells of a random list give back exactly its codes", {
  pool <- c(
    icd("C", 0:99),
    icd("D", 0:12),
    sprintf("C%03d", 437:452),
    paste0("C44", LETTERS),
    paste0("G03C", LETTERS[1:6]),
    icd("G03CA", 0:12),
    "^X10",
    "X3[34]",
    as.character(300:312)
  )
  ranges <- 0L
  several <- 0L
  withr::local_seed(27)
  for (i in 1:400) {
    # Runs of the pool, in its order or not, with gaps.
    x <- pool[rep(runif(40) < runif(1), each = 5L)[seq_along(pool)]]
    x <- x[!is.na(x) & runif(length(x)) < sample(c(0.5, 0.95, 1), 1L)]
    if (i %% 5 == 0) {
      x <- sample(x)
    }
    out <- rep(runif(20) < 0.2, each = 10L, length.out = length(x))
    x <- c(x[!out], paste0("!", x[out], recycle0 = TRUE))
    if (!length(x)) {
      next
    }
    cells <- codes_cell(x)
    expect_identical(cells_expand(cells), x)
    expect_lte(max(cell_words(cells)), 30L)
    ranges <- ranges + any(grepl("-", cells, fixed = TRUE))
    several <- several + (length(cells) > 1L)
  }
  expect_gt(ranges, 100L)
  expect_gt(several, 50L)
})

# ---- in the analysis plan ----------------------------------------------------

# A plan in s0 whose registry and description give `codes` to osd_a.
cells_plan <- function(codes, change = identity, env = parent.frame()) {
  plan <- doc_plan(change, env = env)
  plan$enrollment_counts <- list()
  plan$feasibility <- NULL
  codes <- paste(codes, collapse = ", ")
  plan$code_registry$codes[1L] <- codes
  v <- plan$document_sources$variables
  plan$document_sources$variables$codes[
    v$variable %in% c("osd_a", "ov_a")
  ] <- codes
  return(plan)
}

cells_sap <- function(plan) {
  return(doc_lines(
    "sap_autogenerated",
    swereg:::.doc_stand_in(plan, FALSE),
    "feasibility"
  ))
}

cells_of <- function(line) {
  return(trimws(strsplit(gsub("^\\| | \\|$", "", line), " | ", fixed = TRUE)[[
    1L
  ]]))
}

test_that("a long list of codes goes to further rows of its variable", {
  skip_if(!nzchar(Sys.which("pandoc")), "pandoc is not on the PATH")
  # No two codes are consecutive.
  codes <- c(icd("C", seq(0, 98, 2)), paste0("!", icd("D", seq(0, 98, 2))))
  plan <- cells_plan(codes)
  expect_no_error(swereg::tteplan_check_documents(plan))
  x <- cells_sap(plan)
  label <- plan$document_sources$variables
  label <- label$label[label$variable == "osd_a"]
  rows <- lapply(
    grep(paste0("^\\| ", label, " \\|"), x, value = TRUE),
    cells_of
  )
  expect_length(rows, 4L)
  expect_identical(cells_expand(vapply(rows, `[`, "", 5L)), codes)
  expect_true(all(vapply(
    rows[-1L],
    function(r) return(all(r[2:4] == "-")),
    NA
  )))
  expect_true(any(grepl(
    "A code after \"except\" is excluded.",
    x,
    fixed = TRUE
  )))
  expect_false(any(grepl("after !", x, fixed = TRUE)))
})

test_that("the methods keep the codes and the mark of the registry", {
  plan <- swereg:::.doc_stand_in(
    cells_plan(c("C00", "C01", "C02", "!C020")),
    FALSE
  )
  x <- doc_lines("methods_autogenerated", plan, "feasibility")
  expect_true(any(grepl("C00, C01, C02, !C020", x, fixed = TRUE)))
  expect_true(any(grepl("A code after ! is excluded.", x, fixed = TRUE)))
})

# A change of the spec that gives it `n` outcomes with names of four words.
cells_outcomes <- function(n, omit = integer(0)) {
  return(function(s) {
    s$outcomes <- lapply(seq_len(n), function(i) {
      o <- s$outcomes[[if (i == 1L) 1L else 2L]]
      o$name <- paste("Invented event", LETTERS[i], "first")
      if (i > 2L) {
        o$implementation$variable <- paste0("osd_", letters[i])
      }
      return(o)
    })
    s <- doc_study(s)
    ids <- paste0("osd_", letters[seq_len(n)])
    s$study$reporting$outcomes <- ids
    s$study$reporting$omissions <- lapply(omit, function(i) {
      return(list(type = "outcome", id = ids[i], reason = "Invented reason."))
    })
    if (!length(omit)) {
      s$study$reporting$omissions <- NULL
    }
    return(s)
  })
}

cells_outcome_plan <- function(..., env = parent.frame()) {
  plan <- cells_plan("X10", cells_outcomes(...), env = env)
  v <- plan$document_sources$variables
  extra <- setdiff(
    vapply(
      plan$spec$outcomes,
      function(o) return(o$implementation$variable),
      ""
    ),
    v$variable
  )
  more <- v[rep(which(v$variable == "osd_b"), length(extra)), ]
  more$variable <- extra
  more$label <- paste("Event", extra, recycle0 = TRUE)
  more$codes <- rep(NA_character_, length(extra))
  plan$document_sources$variables <- rbind(v, more)
  return(plan)
}

test_that("many outcomes stand in the list and not in the protocol table", {
  skip_if(!nzchar(Sys.which("pandoc")), "pandoc is not on the PATH")
  outcomes <- function(plan) {
    return(cells_of(grep("^\\| Outcomes \\|", cells_sap(plan), value = TRUE))[
      2L
    ])
  }
  plan <- cells_outcome_plan(10L)
  expect_no_error(swereg::tteplan_check_documents(plan))
  expect_identical(outcomes(plan), "The 10 outcomes listed below")
  x <- cells_sap(plan)
  at <- grep("^\\| Outcomes \\|", x)
  for (o in plan$spec$outcomes) {
    expect_gt(match(paste0("- ", o$name, "."), x), at)
  }
  # Seven names and "and" are 29 words.
  expect_identical(cell_words(outcomes(cells_outcome_plan(7L))), 29L)
  expect_identical(
    outcomes(cells_outcome_plan(2L)),
    "Invented event A first and Invented event B first"
  )
})

test_that("many omitted outcomes stand in the background and not in the protocol table", {
  skip_if(!nzchar(Sys.which("pandoc")), "pandoc is not on the PATH")
  cell <- function(plan) {
    x <- grep("^\\| Eligibility criteria \\|", cells_sap(plan), value = TRUE)
    return(sub(".*enrollment period", "", cells_of(x)[3L]))
  }
  plan <- cells_outcome_plan(6L, omit = 3:5)
  expect_no_error(swereg::tteplan_check_documents(plan))
  expect_identical(
    cell(plan),
    ", including the 3 omitted outcomes listed above"
  )
  x <- cells_sap(plan)
  at <- grep("^\\| Eligibility criteria \\|", x)
  for (i in 3:5) {
    name <- plan$spec$outcomes[[i]]$name
    expect_lt(grep(paste0("This document omits ", name), x), at)
  }
  # One omitted outcome with a long name.
  one <- cells_outcome_plan(6L, omit = 3L)
  one$spec$outcomes[[3L]]$name <- trimws(strrep("word ", 10L))
  expect_no_error(swereg::tteplan_check_documents(one))
  expect_identical(cell(one), ", including the omitted outcome listed above")
  # Two names and "and" are 9 words, and the rest of the cell has 21.
  expect_identical(
    cell(cells_outcome_plan(4L, omit = 3:4)),
    ", including Invented event C first and Invented event D first"
  )
})

test_that("one outcome with a name of more than 30 words still stops s0", {
  skip_if(!nzchar(Sys.which("pandoc")), "pandoc is not on the PATH")
  long <- trimws(strrep("word ", 31L))
  plan <- cells_plan("X10", function(s) {
    s <- doc_study(s)
    s$outcomes <- s$outcomes[1L]
    s$outcomes[[1L]]$name <- long
    s$study$reporting$outcomes <- "osd_a"
    return(s)
  })
  expect_error(
    swereg::tteplan_check_documents(plan),
    "sap_autogenerated cannot be written: sap cell 31 words exceeds limit 30",
    fixed = TRUE
  )
})
