doc_copy_text <- function(paths) {
  return(lapply(paths, function(path) {
    if (endsWith(path, ".md")) {
      return(readLines(path, encoding = "UTF-8"))
    }
    text <- system2(
      "pandoc",
      c(shQuote(path), "-t", "plain", "--wrap=none"),
      stdout = TRUE
    )
    expect_null(attr(text, "status"))
    return(doc_word_text(path))
  }))
}

doc_history <- function(word) {
  if (!word) {
    testthat::local_mocked_bindings(
      .tte_documents_pandoc = function(docs) "",
      .package = "swereg"
    )
  }
  p <- doc_plan(doc_study)
  paths <- p$write_documents()
  expect_identical(tools::file_ext(paths), rep(if (word) "docx" else "md", 3L))
  expect_identical(sub("_.*", "", basename(paths)), c("osf", "sap", "methods"))
  original <- tools::md5sum(paths[1:2])
  before <- doc_copy_text(paths)
  for (x in before) {
    for (value in c(
      "A fictional comparison.",
      "Which strategy has lower risk?",
      "The primary analysis compares Alpha with Beta in comparison 1 for the outcome Outcome A. It estimates the per-protocol risk difference at 1 year (52 weeks), with truncated weights.",
      "we analyse comparison 3 (Eps versus Zeta) with the same methods"
    )) {
      expect_true(any(grepl(value, x, fixed = TRUE)), info = value)
    }
    expect_false(any(grepl(
      "PI:|We estimated|we reported the risk|analyses were done",
      x
    )))
  }
  for (x in before[1:2]) {
    expect_equal(sum(x == "We did not register this study."), 1L)
  }
  expect_true("No prior decisions." %in% before[[1]])
  expect_true("No prior access." %in% before[[1]])
  expect_true(any(grepl("No effect was estimated.", before[[3]], fixed = TRUE)))
  p$results_ett <- doc_full_plan(doc_study)$results_ett
  p$results_enrollment <- list(
    "02" = list(
      table1_ipw_trunc_main = .xp_table1_main(1L),
      n_baseline = 120L,
      n_baseline_intervention = 60L,
      n_baseline_comparator = 60L
    )
  )
  s <- yaml::read_yaml(p$spec_path)
  s$study$research_question <- "What changed after enrollment?"
  s$study$reporting$comparisons[["02"]] <- "main"
  s$study$reporting$omissions <- list(list(
    type = "comparison",
    id = "01",
    reason = "Population outside scope."
  ))
  s$study$primary_result <- list(
    enrollment = "02",
    outcome = "osd_a",
    weeks = 156L,
    estimand = "itt"
  )
  yaml::write_yaml(s, p$spec_path)
  expect_warning(
    p$reload_spec(quiet = TRUE),
    "primary_result changed after the results were computed"
  )
  current <- p$write_documents("results")
  expect_identical(sub("_.*", "", basename(current)), c("results", "methods"))
  expect_identical(tools::md5sum(paths[1:2]), original)
  p$dir_results_cp <- swereg::CandidatePath$new(
    withr::local_tempdir(),
    "dir_results"
  )
  fresh <- p$write_documents("results")
  expect_identical(
    sub("_.*", "", basename(fresh)),
    c("results", "methods", "osf", "sap")
  )
  after <- c(doc_copy_text(current), doc_copy_text(fresh))
  names(after) <- c(
    paste("refresh", c("results", "methods")),
    paste("fresh", c("results", "methods", "osf", "sap"))
  )
  for (doc in names(after)) {
    x <- after[[doc]]
    for (value in c(
      "What changed after enrollment?",
      "Gamma with Delta in comparison 2 for the outcome Outcome A.",
      "the intention-to-treat risk difference at 3 years (156 weeks), with truncated weights.",
      "Population outside scope."
    )) {
      expect_true(any(grepl(value, x, fixed = TRUE)), info = paste(doc, value))
    }
    # The omission names the comparison. Nothing else does.
    expect_equal(
      sum(grepl("Alpha versus Beta", x, fixed = TRUE)),
      1L,
      info = doc
    )
    expect_true(
      any(grepl(
        "This document omits comparison 1 (Alpha versus Beta).",
        x,
        fixed = TRUE
      )),
      info = doc
    )
    expect_false(any(grepl("PI:|Which strategy has lower risk", x)))
  }
  for (doc in c("refresh results", "fresh results")) {
    x <- after[[doc]]
    expect_true(
      any(grepl(
        "risk difference per 10,000 persons was -6.30",
        x,
        fixed = TRUE
      )),
      info = doc
    )
    expect_true(any(grepl("risk ratio was 0.77", x, fixed = TRUE)), info = doc)
    expect_true(any(grepl("69.50 (17.46)", x, fixed = TRUE)))
    expect_true(any(grepl("Age", x, fixed = TRUE)))
    expect_true(any(grepl("Mean (SD)", x, fixed = TRUE)))
    expect_false(any(grepl("mean (SD)", x, fixed = TRUE)))
  }
  expect_false(any(grepl("No effect was estimated", after[[2]], fixed = TRUE)))
}

test_that("Word refresh preserves the registration and SAP and uses current choices", {
  doc_history(TRUE)
})

test_that("Markdown refresh preserves the registration and SAP and uses current choices", {
  doc_history(FALSE)
})

test_that("the prose selects one exact trial even when comparison labels repeat", {
  p <- doc_full_plan(doc_study)
  p$spec$enrollments[[2L]]$treatment$arms <- p$spec$enrollments[[
    1L
  ]]$treatment$arms
  p$spec$enrollments[[1L]]$name <- p$spec$enrollments[[2L]]$name <- "Same"
  p$spec$study$reporting$comparisons[["02"]] <- "main"
  p$spec$study$primary_result$enrollment <- "02"
  est <- p$get_estimates()
  testthat::local_mocked_bindings(
    .acc_estimates = function(...) est,
    .package = "swereg"
  )
  for (i in 1:2) {
    est <- est[rev(seq_len(nrow(est)))]
    x <- doc_lines("results_autogenerated", p, "results")
    expect_length(
      grep("risk difference per 10,000 persons was -5.10", x, fixed = TRUE),
      1L
    )
  }
  est <- rbind(
    est,
    est[ett_id == "ETT00005" & estimand == "pp" & weights == "truncated"]
  )
  expect_error(
    p$write_documents("results"),
    "Duplicate estimate for ETT00005, pp, truncated",
    fixed = TRUE
  )
})
