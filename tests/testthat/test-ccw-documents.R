# The study documents, the protocol table and the TARGET checklist of
# clone-censor-weight, for studies with two to four arms, both designs, a withheld
# arm, and entry periods that all allow the follow-up.

skip_if_not_installed("yaml")
skip_if_not_installed("withr")

CCD_DOCS <- c("osf", "sap", "methods", "results")

ccd_all <- local({
  texts <- NULL
  function() {
    if (is.null(texts)) {
      texts <<- lapply(ccd_studies(), function(plan) {
        before <- ccd_feasibility(plan)
        return(list(
          after = sapply(
            CCD_DOCS,
            function(doc) return(ccd_text(plan, doc)),
            simplify = FALSE
          ),
          before = sapply(
            CCD_DOCS[1:3],
            function(doc) return(ccd_text(before, doc, "feasibility")),
            simplify = FALSE
          )
        ))
      })
    }
    return(texts)
  }
})

# One text, on one line.
ccd_one <- function(study, doc, stage = "after") {
  return(paste(ccd_all()[[study]][[stage]][[doc]], collapse = " "))
}

ccd_expect <- function(text, phrases, info = NULL) {
  for (phrase in phrases) {
    expect_true(grepl(phrase, text, fixed = TRUE), info = paste(info, phrase))
  }
}

ccd_expect_none <- function(text, phrases, info = NULL) {
  for (phrase in phrases) {
    expect_false(grepl(phrase, text, fixed = TRUE), info = paste(info, phrase))
  }
}

# What only the sequential design does.
CCD_SEQUENTIAL <- c(
  "deviation at time zero is a",
  "beyond the tolerance",
  "Both analyses",
  "both analyses",
  "The NNT is",
  "The NNT was",
  "is divided into intervals",
  "was divided into intervals",
  "We assess adherence"
)

test_that("each planning document describes the design", {
  for (study in c("two_arms", "four_arms", "withheld", "no_second")) {
    for (stage in c("before", "after")) {
      for (doc in c("osf", "sap", "methods")) {
        info <- paste(study, stage, doc)
        text <- ccd_one(study, doc, stage)
        ccd_expect(
          text,
          c(
            "in every duration arm, until a stop",
            "For each week, we multipl",
            "in each arm and week, at the 1st and 99th percentiles",
            "no intention-to-treat analysis",
            "except for the longest arm with a rare outcome"
          ),
          info
        )
        ccd_expect_none(text, CCD_SEQUENTIAL, info)
        ccd_expect_none(text, c("Sequential design", "**", "`["), info)
        expect_match(
          text,
          "all enrolled people|Every entry period",
          info = info
        )
        # Two durations or more.
        several <- study != "two_arms"
        for (phrase in c(
          "Contrasts between durations",
          "until week 4"
        )) {
          expect_identical(
            grepl(phrase, text, fixed = TRUE),
            several,
            info = info
          )
        }
      }
    }
  }
})

test_that("the second analysis is described where it differs", {
  for (doc in c("sap", "methods")) {
    ccd_expect(ccd_one("four_arms", doc), "A second analysis k")
    text <- ccd_one("no_second", doc)
    ccd_expect_none(text, "A second analysis k")
    ccd_expect(text, "so no second analysis of such periods")
  }
  results <- ccd_one("no_second", "results")
  ccd_expect_none(results, "The next table keeps only the entry periods")
  results <- ccd_one("four_arms", "results")
  ccd_expect(results, "The next table keeps only the entry periods")
})

test_that("a mixed plan describes both designs, each under its name", {
  for (doc in CCD_DOCS) {
    text <- ccd_one("mixed", doc)
    ccd_expect(
      text,
      c(
        "used in comparison 1, and the clone-censor-weight design in comparisons 2 to 4",
        "Sequential design.",
        "Clone-censor-weight."
      ),
      doc
    )
  }
  # Each design has the text that a study with only that design has.
  own <- function(lines, label) {
    x <- lines[startsWith(lines, label)]
    return(trimws(substring(x, nchar(label) + 1L)))
  }
  for (doc in c("sap", "methods")) {
    lines <- ccd_all()$mixed$after[[doc]]
    pure <- ccd_one("four_arms", doc)
    ccw <- own(lines, "**Clone-censor-weight.**")
    ccw <- ccw[nzchar(ccw) & !grepl("[[0-9]|week 4", ccw)]
    expect_gt(length(ccw), 5L)
    ccd_expect(pure, ccw, doc)
    sequential <- own(lines, "**Sequential design.**")
    ccd_expect_none(pure, sequential[nzchar(sequential)], doc)
    # A shared sentence stands once.
    text <- paste(lines, collapse = " ")
    for (shared in c("Follow-up end", "No matched sets", "hot-deck")) {
      expect_length(gregexpr(shared, text, fixed = TRUE)[[1L]], 1L)
    }
  }
})

test_that("the results give the stored estimates of each contrast", {
  plan <- ccd_study("03")
  lines <- ccd_all()$four_arms$after$results
  est <- plan$get_estimates()
  id <- plan$ett$ett_id[
    plan$ett$outcome_var == "osd_a" & plan$ett$follow_up == 52
  ]
  # The section on sensitivity has the untruncated weights.
  sections <- cumsum(lines == "## Sensitivity analyses")
  for (weights in c("truncated", "untruncated")) {
    rows <- which(est$ett_id == id & est$weights == weights)
    d <- est[rows]
    expect_identical(nrow(d), 12L)
    shown <- lines[sections == (weights == "untruncated")]
    for (i in seq_len(nrow(d))) {
      start <- paste0(
        "| Stroke | 1 year | ",
        d$intervention_name[i],
        " versus ",
        d$comparator_name[i],
        if (d$secondary[i]) " (secondary)",
        " | ",
        formatC(1e4 * d$risk_int[i], format = "f", digits = 0, big.mark = ","),
        " and ",
        formatC(1e4 * d$risk_cmp[i], format = "f", digits = 0, big.mark = ","),
        " | ",
        sprintf("%+.2f (%+.2f to ", 1e4 * d$rd[i], 1e4 * d$rd_lo[i])
      )
      expect_length(grep(start, shown, fixed = TRUE), 1L)
    }
  }
  # The primary result has one sentence for each duration.
  primary <- grep("^The primary analysis", lines, value = TRUE)
  expect_length(gregexpr("For the arm", primary, fixed = TRUE)[[1L]], 3L)
  ccd_expect(
    primary,
    "At least 8 weeks, At least 20 weeks and At least 40 weeks with Never drug X"
  )
})

test_that("a withheld arm has no number, and the documents name it", {
  plan <- ccd_withheld()
  lines <- ccd_all()$withheld$after$results
  rows <- grep("At least 30 weeks", lines[startsWith(lines, "|")], value = TRUE)
  expect_gt(length(rows), 0L)
  expect_true(all(grepl("| NE | NE | NE | NE |", rows, fixed = TRUE)))
  text <- paste(lines, collapse = " ")
  ccd_expect_none(text, "in the arm At least 30 weeks")
  ccd_expect(
    text,
    "For the arm At least 30 weeks, the minimum-events rule withheld this estimate."
  )
  for (doc in CCD_DOCS) {
    ccd_expect(
      ccd_one("withheld", doc),
      c(
        "At least 30 weeks versus Never drug X",
        "its contrasts with other durations"
      ),
      doc
    )
  }
  # A comparison without a main estimate counts as not reported.
  expect_identical(
    .doc_main_estimates(plan$spec, "02"),
    c(
      min8 = "At least 8 weeks versus Never drug X",
      min30 = "At least 30 weeks versus Never drug X"
    )
  )
})

test_that("the checklist and the protocol table describe the design", {
  studies <- ccd_studies()
  for (study in names(studies)) {
    plan <- studies[[study]]
    checklist <- paste(
      utils::capture.output(plan$print_target_checklist()),
      collapse = " "
    )
    ccd_expect(
      checklist,
      c(
        "Each starter counted in every duration arm",
        "four logistic models gave these probabilities",
        "A second analysis kept only"
      ),
      study
    )
    has <- grepl("The third factor came from a logistic model", checklist)
    expect_identical(has, study == "mixed", info = study)
    # The settings of the sequential models belong to the sequential trials.
    ccd_expect_none(checklist, "was not recorded", study)
    ett <- .plan_ett_reported(plan)
    row <- which(.tte_ett_is_ccw(ett, plan$spec))[1L]
    protocol <- plan$get_protocol_table(ett$ett_id[row])
    text <- paste(unlist(protocol), collapse = " ")
    ccd_expect(
      text,
      c(
        "Duration arm: At least 8 weeks",
        "Each starter counts",
        "versus Never"
      ),
      study
    )
    ccd_expect_none(
      text,
      c("intention-to-treat", "deviation at time zero"),
      study
    )
    r <- .plan_results_object(plan)
    d <- tteplan_protocol_data(
      r,
      as.character(ett$enrollment_id[row]),
      "osd_a",
      ett$follow_up[row]
    )
    expect_identical(unlist(d$emulation), unlist(.exhibit_text(protocol[[3L]])))
  }
})

test_that("tteplan_osf_text() reads the design from the specification", {
  plan <- ccd_study("03")
  text <- .osf_fields(plan$spec)
  expect_length(text, length(.OSF_FIELDS))
  all <- paste(text, collapse = " ")
  ccd_expect(
    all,
    c(
      "At least 8 weeks, At least 20 weeks, At least 40 weeks and Never drug X",
      "The analysis is per protocol",
      "A second analysis keeps"
    )
  )
  ccd_expect_none(all, c("intention-to-treat effects", "**", "`["))
})

test_that("the documents are rehearsed and written for each study", {
  for (plan in ccd_studies()) {
    expect_no_error(suppressMessages(tteplan_check_documents(plan)))
  }
  skip_if(!nzchar(Sys.which("pandoc")))
  plan <- ccd_study(c("01", "03"))
  paths <- suppressMessages(plan$write_documents("results"))
  expect_true(all(file.exists(paths)))
  # The end of `$export_tables()` writes them too.
  unlink(paths)
  utils::capture.output(suppressMessages(.tte_documents_auto(plan, "results")))
  expect_true(all(file.exists(paths)))
})

test_that("a condition that the rare-condition rule excludes is no confounder", {
  for (study in names(ccd_studies())) {
    for (doc in c("sap", "methods")) {
      text <- ccd_one(study, doc)
      expect_match(text, "| Exclude Rare condition", fixed = TRUE, info = study)
      ccd_expect_none(text, "Adjust for Rare condition", paste(study, doc))
    }
    ccd_expect_none(ccd_one(study, "sap"), "confounder, at any time", study)
    checklist <- utils::capture.output(
      ccd_studies()[[study]]$print_target_checklist()
    )
    expect_false(any(grepl(
      "Rare condition (computed",
      checklist,
      fixed = TRUE
    )))
  }
})

test_that("the text has the facts of the engine on weeks and weights", {
  for (study in names(ccd_studies())) {
    for (doc in c("sap", "methods", "osf")) {
      # The methods text is in the past tense.
      text <- ccd_one(study, doc)
      for (verbs in list(
        c("was always", "is always"),
        c("included every", "includes every"),
        c("share was one", "share is one"),
        c("came before a stop", "comes before a stop"),
        c("a death counted", "a death counts"),
        c("tables counted", "tables count")
      )) {
        text <- gsub(verbs[1L], verbs[2L], text, fixed = TRUE)
      }
      ccd_expect(
        text,
        c(
          "which is always before time zero",
          "but the weight for loss to follow-up can still change",
          "includes every decision up to the one that set that week",
          "also those before time zero",
          "For continuing treatment, this share is one before time zero",
          "from the earliest possible completion of the arm's minimum",
          "before cloning",
          "the follow-up of the shortest arm",
          "loss comes before a stop",
          "either an outcome nor a death counts",
          "the arm-specific tables count each starter in every duration arm"
        ),
        paste(study, doc)
      )
    }
  }
})

test_that("the text on withheld results names no number needed to treat", {
  for (doc in CCD_DOCS) {
    text <- ccd_one("withheld", doc)
    ccd_expect_none(
      text,
      c(
        "contrasts and NNT",
        "contrasts and the NNT",
        "ratio and number needed"
      ),
      doc
    )
  }
  plan <- ccd_withheld()
  checklist <- function(plan) {
    x <- utils::capture.output(plan$print_target_checklist())
    return(paste(x, collapse = " "))
  }
  text <- c(
    checklist(plan),
    unlist(plan$get_protocol_table()[[3L]])
  )
  ccd_expect_none(
    paste(text, collapse = " "),
    "risk ratio and number needed to treat"
  )
  ccd_expect(
    text[1L],
    "500 bootstrap samples of persons, with the weights kept"
  )
  none <- checklist(ccd_study("02"))
  ccd_expect(none, "No minimum-events rule was applied.")
  ccd_expect_none(none, "at least 0 expected events")
})

test_that("one comparison and one year read as one", {
  text <- ccd_one("two_arms", "osf")
  ccd_expect(
    text,
    c("The study has 1 comparison. It compares", "in ISO year 2018")
  )
  ccd_expect_none(text, "2018 to")
  ccd_expect_none(ccd_one("two_arms", "sap"), "2018 to 2018")
})

test_that("the note of table 1 needs two duration arms", {
  note <- function(ids) {
    r <- .plan_results_object(ccd_study(ids))
    text <- unlist(lapply(tteplan_table1_data(r), as.character))
    return(any(grepl("share one column", text, fixed = TRUE)))
  }
  expect_true(note("02"))
  expect_false(note("04"))
})

test_that("the timeline names the arms and when a person leaves them", {
  spec <- .doc_spec(ccd_study(c("01", "03")))
  labels <- function(i) {
    q <- .tte_timeline(spec, i)
    x <- unlist(lapply(ggplot2::ggplot_build(q)$data, `[[`, "label"))
    return(gsub("\n", " ", paste(x, collapse = " "), fixed = TRUE))
  }
  ccd_expect(labels(2L), c("Leaves an arm", "At least 20 weeks"))
  ccd_expect_none(labels(2L), "Tolerance")
  ccd_expect(labels(1L), "Tolerance")
  ccd_expect_none(labels(1L), "Leaves an arm")
})

test_that("the specification workbook names the arms and the weights", {
  skip_if_not_installed("openxlsx")
  sheet <- function(ids) {
    path <- withr::local_tempfile(fileext = ".xlsx")
    utils::capture.output(ccd_study(ids)$excel_spec_summary(path = path))
    x <- openxlsx::read.xlsx(path, "Study Specification", colNames = FALSE)
    return(paste(unlist(x), collapse = " "))
  }
  ccw <- sheet("03")
  ccd_expect(
    ccw,
    c(
      "At least 8 weeks, At least 20 weeks, At least 40 weeks and Never drug X",
      "Clone-censor-weight weights:"
    )
  )
  ccd_expect_none(ccw, "Per-protocol censoring weights:")
  ccd_expect(
    sheet(c("01", "03")),
    c("Clone-censor-weight weights:", "Per-protocol censoring weights:")
  )
  ccd_expect_none(sheet("01"), "Clone-censor-weight")
})

test_that("the coverage in the documents is that of the evidence", {
  path <- file.path(val_package_root(), "vignettes", "tte-ccw-evidence.rds")
  skip_if(!file.exists(path))
  actual <- .tte_ccw_coverage(readRDS(path))
  expect_equal(.doc_ccw_coverage(), actual, ignore_attr = TRUE)
})

test_that("the evidence by the number of outcomes has what the article reads", {
  root <- file.path(val_package_root(), "vignettes")
  path <- file.path(root, "tte-ccw-evidence-scale.rds")
  skip_if(!file.exists(path))
  d <- readRDS(path)
  columns <- c("outcomes", "women_end", "weeks", "replicates", "coverage")
  expect_named(d, c("design", columns, "expected", "rule_met"))
  expect_setequal(d$design, c("A", "E", "G"))
  expect_true(all(d$expected > 0 & d$rule_met >= 0 & d$rule_met <= 1))
  expect_false(anyNA(d))
  expect_true(all(d$coverage > 0 & d$coverage <= 1))
  # Each run has the middle and the end of follow-up.
  expect_true(all(table(d$design, d$outcomes) %in% c(0L, 2L)))
  # The least common outcome of design E is that of the main evidence.
  main <- .tte_ccw_coverage_cells(readRDS(
    file.path(root, "tte-ccw-evidence.rds")
  ))
  rows <- which(
    main$cell == "E" &
      main$arm == "36" &
      main$reference == "never" &
      main$kind == "truncated"
  )
  rare <- d[d$design == "E" & d$outcomes == min(d$outcomes[d$design == "E"]), ]
  expect_equal(rare$coverage, main$coverage[rows], tolerance = 0.05)
})

test_that("the text on clone-censor-weight stays within its word limits", {
  skip_if(!nzchar(Sys.which("pandoc")))
  counts <- .doc_authored_words("ccw")
  expect_true(all(counts > 0 & counts <= .DOC_WORD_LIMITS$ccw))
  expect_identical(nrow(attr(counts, "long_cells")), 0L)
})
